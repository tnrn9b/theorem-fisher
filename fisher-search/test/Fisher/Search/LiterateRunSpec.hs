module Fisher.Search.LiterateRunSpec (spec) where

import Control.Exception (bracket)
import Data.Aeson (ToJSON (..), Value (..))
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getPermissions
  , listDirectory
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Sha256 (sha256Hex)
import Fisher.Search.Literate
  ( BlockStatus (..)
  , LiterateBlock (..)
  , LiterateDoc (..)
  , VerificationTier (..)
  , buildLiterateDoc
  )
import Fisher.Search.LiterateRun

mustRight :: (Show e) => Either e a -> IO a
mustRight = \case
  Right a -> pure a
  Left e -> expectationFailure ("expected Right, got Left: " <> show e) >> fail "unreachable"

mustLeft :: (Show a) => Either Text a -> IO Text
mustLeft = \case
  Left e -> pure e
  Right a -> expectationFailure ("expected Left, got Right: " <> show a) >> fail "unreachable"

mustBlock :: Text -> LiterateDoc -> IO LiterateBlock
mustBlock shortNm doc =
  case [b | b <- ldBlocks doc, lbShortName b == shortNm] of
    (b : _) -> pure b
    [] ->
      expectationFailure
        ("missing block " <> T.unpack shortNm <> " in: " <> show (map lbShortName (ldBlocks doc)))
        >> fail "unreachable"

hasKey :: (ToJSON a) => Text -> a -> Bool
hasKey k v = case toJSON v of
  Object obj -> KM.member (AK.fromText k) obj
  _ -> False

withExactPath :: FilePath -> IO a -> IO a
withExactPath newPath act =
  bracket (lookupEnv "PATH") (maybe (unsetEnv "PATH") (setEnv "PATH")) $ \_ ->
    setEnv "PATH" newPath >> act

withoutBackendEnv :: IO a -> IO a
withoutBackendEnv act =
  bracket
    (lookupEnv "FISHER_AUTOFORMALIZE_BACKEND")
    (maybe (unsetEnv "FISHER_AUTOFORMALIZE_BACKEND") (setEnv "FISHER_AUTOFORMALIZE_BACKEND"))
    $ \_ -> unsetEnv "FISHER_AUTOFORMALIZE_BACKEND" >> act

withPrependedPath :: FilePath -> IO a -> IO a
withPrependedPath binDir act =
  bracket (lookupEnv "PATH") (maybe (unsetEnv "PATH") (setEnv "PATH")) $ \old -> do
    let combined = case old of
          Just p | not (null p) -> binDir <> ":" <> p
          _ -> binDir
    setEnv "PATH" combined
    act

writeExec :: FilePath -> Text -> IO ()
writeExec path body = do
  TIO.writeFile path body
  perms <- getPermissions path
  setPermissions path (setOwnerExecutable True perms)

spec :: Spec
spec = do
  describe "Fisher.Search.LiterateRun" $ do
    describe "tokenizeArgv" $ do
      it "splits quoted arguments cleanly" $ do
        tokenizeArgv "comparator --paranoid \"my file.lean\""
          `shouldBe` Right ["comparator", "--paranoid", "my file.lean"]
        tokenizeArgv "comparator '--paranoid' 'my file.lean'"
          `shouldBe` Right ["comparator", "--paranoid", "my file.lean"]
        tokenizeArgv "checker --flag=\"a b\" my\\ path.lean"
          `shouldBe` Right ["checker", "--flag=a b", "my path.lean"]

      it "rejects unclosed single or double quotes" $ do
        _ <- mustLeft (tokenizeArgv "comparator --paranoid \"unclosed")
        _ <- mustLeft (tokenizeArgv "comparator 'unclosed")
        pure ()

      it "keeps shell metacharacters as literal argv tokens" $ do
        tokenizeArgv "comparator --paranoid; rm -rf /"
          `shouldBe` Right ["comparator", "--paranoid;", "rm", "-rf", "/"]
        tokenizeArgv "cmd $(whoami) && echo ok | cat"
          `shouldBe` Right ["cmd", "$(whoami)", "&&", "echo", "ok", "|", "cat"]

    describe "expandTemplate" $ do
      it "substitutes {file}, {module}, and {root} without re-splitting spaces" $ do
        let expanded =
              expandTemplate
                "/tmp/my root"
                "/tmp/my root/My File.lean"
                "My.Module"
                ["comparator", "--root={root}", "--paranoid", "{file}", "--mod", "{module}"]
        expanded
          `shouldBe` [ "comparator"
                     , "--root=/tmp/my root"
                     , "--paranoid"
                     , "/tmp/my root/My File.lean"
                     , "--mod"
                     , "My.Module"
                     ]

    describe "parseLeanDiagnostics" $ do
      it "extracts error, warning, and info diagnostics with snake_case JSON keys" $ do
        let raw =
              T.unlines
                [ "Main.lean:12:4: error: type mismatch"
                , "  true"
                , "has type"
                , "  Bool"
                , "Sub/Helper.lean:7:2: warning: declaration uses 'sorry'"
                , "info: Main.lean:20:0: info: 42 : Nat"
                ]
            diags = parseLeanDiagnostics raw
        length diags `shouldBe` 3
        let d0 = head diags
            d1 = diags !! 1
            d2 = diags !! 2
        deFile d0 `shouldBe` "Main.lean"
        deLine d0 `shouldBe` 12
        deCol d0 `shouldBe` 4
        deSeverity d0 `shouldBe` "error"
        deMessage d0 `shouldBe` "type mismatch\n  true\nhas type\n  Bool"

        deFile d1 `shouldBe` "Sub/Helper.lean"
        deLine d1 `shouldBe` 7
        deCol d1 `shouldBe` 2
        deSeverity d1 `shouldBe` "warning"
        deMessage d1 `shouldBe` "declaration uses 'sorry'"

        deFile d2 `shouldBe` "Main.lean"
        deLine d2 `shouldBe` 20
        deCol d2 `shouldBe` 0
        deSeverity d2 `shouldBe` "info"
        deMessage d2 `shouldBe` "42 : Nat"

        mapM_ (\k -> d0 `shouldSatisfy` hasKey k) ["file", "line", "col", "severity", "message"]

    describe "verifyLiterateFile" $ do
      it "runs TierStatic honestly without claiming TierParanoid" $ do
        withSystemTempDirectory "fisher-litrun-static" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "Clean.lean"
              sorryPath = tmp </> "Open.lean"
          createDirectoryIfMissing True homeDir
          TIO.writeFile leanPath "theorem ok : True := trivial\n"
          TIO.writeFile sorryPath "theorem open_thm : 1 = 2 := by sorry\n"

          cleanDoc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          resClean <- verifyLiterateFile Nothing TierStatic cleanDoc >>= mustRight
          vrTier resClean `shouldBe` TierStatic
          vrPassed resClean `shouldBe` True
          vrCheckerCommand resClean `shouldBe` Nothing
          mapM_ (\k -> resClean `shouldSatisfy` hasKey k) ["tier", "checker_command", "passed", "diagnostics", "raw_output", "doc"]
          cleanBlk <- mustBlock "ok" (vrDoc resClean)
          lbStatus cleanBlk `shouldBe` StatusChecked

          sorryDoc <- buildLiterateDoc homeDir sorryPath Nothing >>= mustRight
          resSorry <- verifyLiterateFile Nothing TierStatic sorryDoc >>= mustRight
          vrPassed resSorry `shouldBe` False

      it "runs TierKernel via lake or lean and maps diagnostics to overlapping blocks" $ do
        withSystemTempDirectory "fisher-litrun-kernel" $ \tmp -> do
          let homeDir = tmp </> "home"
              projDir = tmp </> "proj"
              binDir = tmp </> "bin"
              logPath = tmp </> "lake.log"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True projDir
          createDirectoryIfMissing True binDir
          TIO.writeFile (projDir </> "lakefile.toml") "name = \"demo\"\n"
          TIO.writeFile
            (projDir </> "Main.lean")
            ( T.unlines
                [ "theorem good_thm : True := trivial"
                , ""
                , "theorem bad_thm : 1 = 2 := by"
                , "  rfl"
                ]
            )
          writeExec
            (binDir </> "lake")
            ( T.unlines
                [ "#!/bin/sh"
                , "printf '%s\\n' \"$*\" > " <> T.pack (show logPath)
                , "echo \"Main.lean:4:2: error: tactic 'rfl' failed\" >&2"
                , "exit 1"
                ]
            )

          doc <- buildLiterateDoc homeDir projDir (Just "Main.lean") >>= mustRight
          res <- withExactPath (binDir <> ":/usr/bin:/bin") (verifyLiterateFile Nothing TierKernel doc) >>= mustRight
          logged <- TIO.readFile logPath
          logged `shouldSatisfy` T.isInfixOf "env lean Main.lean"
          vrTier res `shouldBe` TierKernel
          vrPassed res `shouldBe` False
          length (vrDiagnostics res) `shouldBe` 1
          ldVerificationTier (vrDoc res) `shouldBe` TierStatic
          badBlk <- mustBlock "bad_thm" (vrDoc res)
          lbStatus badBlk `shouldBe` StatusUnproved
          goodBlk <- mustBlock "good_thm" (vrDoc res)
          lbStatus goodBlk `shouldNotBe` StatusParanoidClean

      it "runs TierKernel via bare lean when no lakefile exists and never upgrades to StatusParanoidClean" $ do
        withSystemTempDirectory "fisher-litrun-lean-only" $ \tmp -> do
          let homeDir = tmp </> "home"
              binDir = tmp </> "bin"
              leanPath = tmp </> "Standalone.lean"
              logPath = tmp </> "lean.log"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True binDir
          TIO.writeFile leanPath "theorem standalone_ok : True := trivial\n"
          writeExec
            (binDir </> "lean")
            ( T.unlines
                [ "#!/bin/sh"
                , "printf '%s\\n' \"$*\" > " <> T.pack (show logPath)
                , "exit 0"
                ]
            )
          doc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          res <- withExactPath (binDir <> ":/usr/bin:/bin") (verifyLiterateFile Nothing TierKernel doc) >>= mustRight
          logged <- TIO.readFile logPath
          logged `shouldSatisfy` T.isInfixOf "Standalone.lean"
          vrPassed res `shouldBe` True
          ldVerificationTier (vrDoc res) `shouldBe` TierKernel
          blk <- mustBlock "standalone_ok" (vrDoc res)
          lbStatus blk `shouldBe` StatusChecked
          lbVerificationTier blk `shouldBe` TierKernel
          lbStatus blk `shouldNotBe` StatusParanoidClean

      it "refuses missing paranoid checker honestly and upgrades only clean blocks when passing" $ do
        withSystemTempDirectory "fisher-litrun-paranoid" $ \tmp -> do
          let homeDir = tmp </> "home"
              emptyBin = tmp </> "empty-bin"
              leanPath = tmp </> "Mix.lean"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True emptyBin
          TIO.writeFile
            leanPath
            ( T.unlines
                [ "theorem clean_thm : True := trivial"
                , ""
                , "theorem open_thm : 1 = 2 := by"
                , "  sorry"
                ]
            )
          doc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight

          errMissing <-
            verifyLiterateFile (Just "nonexistent-paranoid-checker-xyz {file}") TierParanoid doc
              >>= mustLeft
          errMissing `shouldSatisfy` T.isInfixOf "nonexistent-paranoid-checker-xyz"

          errNoPath <- withExactPath emptyBin (verifyLiterateFile Nothing TierParanoid doc) >>= mustLeft
          errNoPath `shouldSatisfy` T.isInfixOf "No paranoid checker configured or found on PATH"

          res <- verifyLiterateFile (Just "true {file}") TierParanoid doc >>= mustRight
          vrTier res `shouldBe` TierParanoid
          ldVerificationTier (vrDoc res) `shouldBe` TierParanoid
          vrPassed res `shouldBe` False
          cleanBlk <- mustBlock "clean_thm" (vrDoc res)
          lbStatus cleanBlk `shouldBe` StatusParanoidClean
          lbVerificationTier cleanBlk `shouldBe` TierParanoid
          sorryBlk <- mustBlock "open_thm" (vrDoc res)
          lbStatus sorryBlk `shouldBe` StatusUnproved

      it "refuses TierParanoid upgrade when critical file flags (#exit) are present" $ do
        withSystemTempDirectory "fisher-litrun-exitflag" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "ExitFlag.lean"
          createDirectoryIfMissing True homeDir
          TIO.writeFile
            leanPath
            ( T.unlines
                [ "theorem clean_thm : True := trivial"
                , "#exit"
                ]
            )
          doc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          res <- verifyLiterateFile (Just "true {file}") TierParanoid doc >>= mustRight
          vrPassed res `shouldBe` False
          ldVerificationTier (vrDoc res) `shouldBe` TierStatic
          cleanBlk <- mustBlock "clean_thm" (vrDoc res)
          lbStatus cleanBlk `shouldNotBe` StatusParanoidClean

      it "auto-detects comparator and lean4checker on PATH when maybeParanoidCmd is Nothing" $ do
        withSystemTempDirectory "fisher-litrun-autodetect" $ \tmp -> do
          let homeDir = tmp </> "home"
              projDir = tmp </> "proj"
              binComp = tmp </> "bin-comp"
              binL4c = tmp </> "bin-l4c"
              compLog = tmp </> "comp.log"
              l4cLog = tmp </> "l4c.log"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True projDir
          createDirectoryIfMissing True binComp
          createDirectoryIfMissing True binL4c
          TIO.writeFile (projDir </> "lakefile.toml") "name = \"AutoDemo\"\n"
          TIO.writeFile (projDir </> "AutoDemo.lean") "theorem auto_ok : True := trivial\n"

          writeExec
            (binComp </> "comparator")
            ( T.unlines
                [ "#!/bin/sh"
                , "printf '%s\\n' \"$*\" > " <> T.pack (show compLog)
                , "exit 0"
                ]
            )
          writeExec
            (binL4c </> "lake")
            ( T.unlines
                [ "#!/bin/sh"
                , "printf '%s\\n' \"$*\" > " <> T.pack (show l4cLog)
                , "exit 0"
                ]
            )
          writeExec (binL4c </> "lean4checker") "#!/bin/sh\nexit 0\n"

          doc <- buildLiterateDoc homeDir projDir (Just "AutoDemo.lean") >>= mustRight
          resComp <- withExactPath (binComp <> ":/usr/bin:/bin") (verifyLiterateFile Nothing TierParanoid doc) >>= mustRight
          vrPassed resComp `shouldBe` True
          compArgs <- TIO.readFile compLog
          compArgs `shouldSatisfy` T.isInfixOf "--paranoid"
          compBlk <- mustBlock "auto_ok" (vrDoc resComp)
          lbStatus compBlk `shouldBe` StatusParanoidClean

          resL4c <- withExactPath (binL4c <> ":/usr/bin:/bin") (verifyLiterateFile Nothing TierParanoid doc) >>= mustRight
          vrPassed resL4c `shouldBe` True
          l4cArgs <- TIO.readFile l4cLog
          l4cArgs `shouldSatisfy` T.isInfixOf "env lean4checker AutoDemo"
          l4cBlk <- mustBlock "auto_ok" (vrDoc resL4c)
          lbStatus l4cBlk `shouldBe` StatusParanoidClean

      it "rejects unclosed quotes in paranoidCommand" $ do
        withSystemTempDirectory "fisher-litrun-badquote" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "Q.lean"
          createDirectoryIfMissing True homeDir
          TIO.writeFile leanPath "theorem q : True := trivial\n"
          doc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          err <- verifyLiterateFile (Just "comparator \"unclosed") TierParanoid doc >>= mustLeft
          err `shouldSatisfy` T.isInfixOf "Unclosed quote"

      it "does not execute shell metacharacters in paranoidCommand" $ do
        withSystemTempDirectory "fisher-litrun-noshell" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "Safe.lean"
              pwned = tmp </> "pwned"
          createDirectoryIfMissing True homeDir
          TIO.writeFile leanPath "theorem safe : True := trivial\n"
          doc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          _ <-
            verifyLiterateFile
              (Just ("echo ok; touch " <> T.pack pwned))
              TierParanoid
              doc
              >>= mustRight
          doesFileExist pwned `shouldReturn` False

    describe "applyStagedFile" $ do
      it "writes atomically when SHA-256 matches and rejects modified files without overwriting" $ do
        withSystemTempDirectory "fisher-litrun-apply" $ \tmp -> do
          let target = tmp </> "Target.lean"
              original = "theorem t : True := by sorry\n"
              baseSha = sha256Hex (TE.encodeUtf8 original)
              staged = "theorem t : True := trivial\n"
          TIO.writeFile target original

          applyStagedFile target baseSha staged >>= mustRight
          TIO.readFile target `shouldReturn` staged
          entries <- listDirectory tmp
          filter (".fisher-apply" `T.isPrefixOf`) (map T.pack entries) `shouldBe` []

          let staleSha = sha256Hex (TE.encodeUtf8 original)
              concurrentEdit = "theorem t : True := by exact True.intro\n"
          TIO.writeFile target concurrentEdit
          err <- applyStagedFile target staleSha staged >>= mustLeft
          err `shouldSatisfy` T.isInfixOf "modified"
          TIO.readFile target `shouldReturn` concurrentEdit

    describe "computeUnifiedDiff" $ do
      it "emits ---/+++ headers and -/+ lines and returns empty on identical text" $ do
        let oldT = "line1\nline2\nline3\n"
            newT = "line1\nline2_edited\nline3\n"
            diff = computeUnifiedDiff "Main.lean" oldT newT
        diff `shouldSatisfy` T.isInfixOf "--- a/Main.lean"
        diff `shouldSatisfy` T.isInfixOf "+++ b/Main.lean"
        diff `shouldSatisfy` T.isInfixOf "-line2"
        diff `shouldSatisfy` T.isInfixOf "+line2_edited"
        computeUnifiedDiff "Main.lean" oldT oldT `shouldBe` ""

    describe "prompt builders and parseSynthesisResponse" $ do
      it "builds ask and batch synthesis prompts grounded in block metadata" $ do
        withSystemTempDirectory "fisher-litrun-prompts" $ \tmp -> do
          let homeDir = tmp </> "home"
              leanPath = tmp </> "Ask.lean"
          createDirectoryIfMissing True homeDir
          TIO.writeFile leanPath "theorem demo_thm : True := trivial\n"
          doc <- buildLiterateDoc homeDir leanPath Nothing >>= mustRight
          blk <- mustBlock "demo_thm" doc

          let askP = buildAskPrompt blk "Why is this valid?"
          askP `shouldSatisfy` T.isInfixOf (lbId blk)
          askP `shouldSatisfy` T.isInfixOf "theorem demo_thm : True := trivial"
          askP `shouldSatisfy` T.isInfixOf (lbTrustSummary blk)
          askP `shouldSatisfy` T.isInfixOf "Why is this valid?"

          let synP = buildBatchSynthesisPrompt "Ask.lean" (ldBlocks doc)
          synP `shouldSatisfy` T.isInfixOf "Ask.lean"
          synP `shouldSatisfy` T.isInfixOf (lbId blk)
          synP `shouldSatisfy` T.isInfixOf "\"blocks\""

      it "extracts JSON even when wrapped in markdown code fences" $ do
        let fenced =
              T.unlines
                [ "Here is the literate synthesis:"
                , "```json"
                , "{"
                , "  \"abstract\": \"Module proving basic truth.\","
                , "  \"blocks\": {"
                , "    \"Demo.ok\": {"
                , "      \"english\": \"Trivially true theorem.\","
                , "      \"spec\": \"True holds unconditionally.\","
                , "      \"proof_summary\": \"By True.intro.\""
                , "    }"
                , "  }"
                , "}"
                , "```"
                ]
        (mAbs, mp) <- mustRight (parseSynthesisResponse fenced)
        mAbs `shouldBe` Just "Module proving basic truth."
        M.lookup "Demo.ok" mp
          `shouldBe` Just ("Trivially true theorem.", "True holds unconditionally.", Just "By True.intro.")

        _ <- mustLeft (parseSynthesisResponse "not json at all")
        pure ()

      it "skips non-JSON code blocks before fenced JSON and accepts array blocks" $ do
        let multi =
              T.unlines
                [ "```lean"
                , "theorem x : True := trivial"
                , "```"
                , "```json"
                , "{\"abstract\": \"\", \"blocks\": [{\"id\": \"A.b\", \"english\": \"Desc\", \"spec\": \"Spec\"}]}"
                , "```"
                ]
        (mAbs, mp) <- mustRight (parseSynthesisResponse multi)
        mAbs `shouldBe` Nothing
        M.lookup "A.b" mp `shouldBe` Just ("Desc", "Spec", Nothing)

    describe "runHeadlessPrompt" $ around_ withoutBackendEnv $ do
      it "guards null fisherHome without touching loadConfigAt and ignores ambient backend env when bracketed" $ do
        withSystemTempDirectory "fisher-litrun-nullhome" $ \tmp -> do
          let workDir = tmp </> "work"
              binDir = tmp </> "bin"
          createDirectoryIfMissing True workDir
          createDirectoryIfMissing True binDir
          writeExec
            (binDir </> "claude")
            ( T.unlines
                [ "#!/bin/sh"
                , "echo '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"Null-home ok.\"}'"
                ]
            )
          reply <-
            withExactPath (binDir <> ":/usr/bin:/bin") (runHeadlessPrompt "" workDir "Hello")
              >>= mustRight
          reply `shouldBe` "Null-home ok."
          doesFileExist (workDir </> "config.yaml") `shouldReturn` False

      it "resolves configured backend, builds headless argv, and extracts stream-json result" $ do
        withSystemTempDirectory "fisher-litrun-headless" $ \tmp -> do
          let homeDir = tmp </> "home"
              workDir = tmp </> "work"
              binDir = tmp </> "bin"
              argvLog = tmp </> "claude-argv.log"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True workDir
          createDirectoryIfMissing True binDir
          TIO.writeFile
            (homeDir </> "config.yaml")
            ( T.unlines
                [ "fisher:"
                , "  workflow:"
                , "    backend: claude-code"
                , "  agent:"
                , "    model: claude-sonnet-4-6"
                ]
            )
          writeExec
            (binDir </> "claude")
            ( T.unlines
                [ "#!/bin/sh"
                , "printf '%s\\n' \"$*\" > " <> T.pack (show argvLog)
                , "pwd > " <> T.pack (show (tmp </> "claude-cwd.log"))
                , "echo '{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Working...\"}]}}'"
                , "echo '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"Grounded answer.\"}'"
                ]
            )

          reply <-
            withPrependedPath binDir (runHeadlessPrompt homeDir workDir "Explain demo_thm")
              >>= mustRight
          reply `shouldBe` "Grounded answer."
          argsTxt <- TIO.readFile argvLog
          argsTxt `shouldSatisfy` T.isInfixOf "--output-format stream-json"
          argsTxt `shouldSatisfy` T.isInfixOf "--model claude-sonnet-4-6"
          argsTxt `shouldSatisfy` T.isInfixOf "Explain demo_thm"
          cwdTxt <- TIO.readFile (tmp </> "claude-cwd.log")
          T.strip cwdTxt `shouldSatisfy` T.isSuffixOf "work"

      it "supports native fisher backend and surfaces stream-json errors" $ do
        withSystemTempDirectory "fisher-litrun-fisher-backend" $ \tmp -> do
          let homeDir = tmp </> "home"
              workDir = tmp </> "work"
              binDir = tmp </> "bin"
              argvLog = tmp </> "fisher-argv.log"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True workDir
          createDirectoryIfMissing True binDir
          TIO.writeFile
            (homeDir </> "config.yaml")
            ( T.unlines
                [ "fisher:"
                , "  autoformalize:"
                , "    backend: fisher"
                ]
            )
          writeExec
            (binDir </> "fisher")
            ( T.unlines
                [ "#!/bin/sh"
                , "printf '%s\\n' \"$*\" > " <> T.pack (show argvLog)
                , "echo '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"Native reply.\"}'"
                ]
            )
          reply <-
            withExactPath (binDir <> ":/usr/bin:/bin") (runHeadlessPrompt homeDir workDir "Check block")
              >>= mustRight
          reply `shouldBe` "Native reply."
          argsTxt <- TIO.readFile argvLog
          argsTxt `shouldSatisfy` T.isInfixOf "chat -p Check block"
          argsTxt `shouldSatisfy` T.isInfixOf "--output-format stream-json"

          writeExec
            (binDir </> "fisher")
            ( T.unlines
                [ "#!/bin/sh"
                , "echo '{\"type\":\"result\",\"subtype\":\"error_during_execution\",\"is_error\":true,\"error\":\"rate limited\"}'"
                , "exit 1"
                ]
            )
          err <-
            withExactPath (binDir <> ":/usr/bin:/bin") (runHeadlessPrompt homeDir workDir "Check block")
              >>= mustLeft
          err `shouldSatisfy` T.isInfixOf "rate limited"

      it "supports codex stream-json agent_message and plain stdout fallback" $ do
        withSystemTempDirectory "fisher-litrun-codex" $ \tmp -> do
          let homeDir = tmp </> "home"
              workDir = tmp </> "work"
              binDir = tmp </> "bin"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True workDir
          createDirectoryIfMissing True binDir
          TIO.writeFile (homeDir </> "config.yaml") "fisher:\n  workflow:\n    backend: codex\n"
          writeExec
            (binDir </> "codex")
            ( T.unlines
                [ "#!/bin/sh"
                , "echo '{\"type\":\"item.completed\",\"item\":{\"id\":\"item_1\",\"type\":\"agent_message\",\"text\":\"Codex answer.\"}}'"
                ]
            )
          codexReply <-
            withExactPath (binDir <> ":/usr/bin:/bin") (runHeadlessPrompt homeDir workDir "Explain")
              >>= mustRight
          codexReply `shouldBe` "Codex answer."

          writeExec
            (binDir </> "codex")
            ( T.unlines
                [ "#!/bin/sh"
                , "echo 'Plain text fallback answer.'"
                ]
            )
          plainReply <-
            withExactPath (binDir <> ":/usr/bin:/bin") (runHeadlessPrompt homeDir workDir "Explain")
              >>= mustRight
          plainReply `shouldBe` "Plain text fallback answer."

      it "returns Left when configured backend executable is missing on PATH" $ do
        withSystemTempDirectory "fisher-litrun-nobackend" $ \tmp -> do
          let homeDir = tmp </> "home"
              workDir = tmp </> "work"
              emptyBin = tmp </> "empty-bin"
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True workDir
          createDirectoryIfMissing True emptyBin
          TIO.writeFile (homeDir </> "config.yaml") "fisher:\n  workflow:\n    backend: claude-code\n"
          err <-
            withExactPath emptyBin (runHeadlessPrompt homeDir workDir "Hello")
              >>= mustLeft
          err `shouldSatisfy` T.isInfixOf "claude"
