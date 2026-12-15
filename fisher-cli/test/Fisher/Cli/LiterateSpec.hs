module Fisher.Cli.LiterateSpec (spec) where

import Control.Exception (bracket)
import Data.Aeson (Value (..), eitherDecodeStrict)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getPermissions
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Literate
import Fisher.Search.Literate
  ( BlockStatus (..)
  , LiterateBlock (..)
  , LiterateDoc (..)
  , ProseSource (..)
  , VerificationTier (..)
  , buildLiterateDoc
  , literateAuthoringGuide
  , projectLiterateText
  )

parseLiterate :: [String] -> ParserResult LiterateOpts
parseLiterate = execParserPure defaultPrefs (info literateOptsParser mempty)

withPrependedPath :: FilePath -> IO a -> IO a
withPrependedPath binDir act =
  bracket (lookupEnv "PATH") (maybe (unsetEnv "PATH") (setEnv "PATH")) $ \old -> do
    let combined = case old of
          Just p | not (null p) -> binDir <> ":" <> p
          _ -> binDir
    setEnv "PATH" combined
    act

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

mustRight :: (Show e) => Either e a -> IO a
mustRight = \case
  Right a -> pure a
  Left e -> expectationFailure ("expected Right, got Left: " <> show e) >> fail "unreachable"

mustLeft :: (Show a) => Either T.Text a -> IO T.Text
mustLeft = \case
  Left e -> pure e
  Right a -> expectationFailure ("expected Left, got Right: " <> show a) >> fail "unreachable"

writeExec :: FilePath -> T.Text -> IO ()
writeExec path body = do
  TIO.writeFile path body
  perms <- getPermissions path
  setPermissions path (setOwnerExecutable True perms)

sampleLean :: T.Text
sampleLean =
  T.unlines
    [ "/-!"
    , "Sample module abstract for CLI tests."
    , "-/"
    , "namespace Sample"
    , ""
    , "/-- @english: Proves identity on natural numbers. @spec: ∀ n, idNat n = n @req: REQ-1 -/"
    , "theorem id_nat (n : Nat) : n = n := rfl"
    , ""
    , "private lemma helper_lem : True := trivial"
    , ""
    , "theorem todo_thm : 1 = 2 := by"
    , "  sorry"
    , ""
    , "end Sample"
    ]

spec :: Spec
spec = describe "Fisher.Cli.Literate" $ do
  describe "literateOptsParser" $ do
    it "parses all 5 subcommands cleanly" $ do
      case parseLiterate ["inspect", "Foo.lean", "--granularity", "1", "--prosaicness", "0", "--json"] of
        Success opts ->
          loCmd opts `shouldBe` LitInspect "Foo.lean" Nothing 1 0 True
        other -> expectationFailure ("unexpected inspect parse: " <> show other)

      case parseLiterate ["synthesize", "Foo.lean", "--stale-only", "--in-repo"] of
        Success opts ->
          loCmd opts `shouldBe` LitSynthesize "Foo.lean" Nothing True True
        other -> expectationFailure ("unexpected synthesize parse: " <> show other)

      case parseLiterate ["verify", "Foo.lean", "--paranoid"] of
        Success opts ->
          loCmd opts `shouldBe` LitVerify "Foo.lean" Nothing True False
        other -> expectationFailure ("unexpected verify parse: " <> show other)

      case parseLiterate ["init-macros", "./my-project"] of
        Success opts ->
          loCmd opts `shouldBe` LitInitMacros "./my-project"
        other -> expectationFailure ("unexpected init-macros parse: " <> show other)

      case parseLiterate ["guide"] of
        Success opts ->
          loCmd opts `shouldBe` LitGuide
        other -> expectationFailure ("unexpected guide parse: " <> show other)

    it "applies sensible defaults and rejects out-of-range axis values" $ do
      case parseLiterate ["inspect", "proj", "--file", "Core.lean"] of
        Success opts ->
          loCmd opts `shouldBe` LitInspect "proj" (Just "Core.lean") 1 0 False
        other -> expectationFailure ("unexpected inspect default parse: " <> show other)

      case parseLiterate ["init-macros"] of
        Success opts ->
          loCmd opts `shouldBe` LitInitMacros "."
        other -> expectationFailure ("unexpected init-macros default parse: " <> show other)

      case parseLiterate ["inspect", "Foo.lean", "--granularity", "3"] of
        Failure _ -> pure ()
        other -> expectationFailure ("expected granularity 3 to fail, got: " <> show other)

      case parseLiterate ["inspect", "Foo.lean", "--prosaicness", "-1"] of
        Failure _ -> pure ()
        other -> expectationFailure ("expected prosaicness -1 to fail, got: " <> show other)

  describe "offline inspect, guide, init-macros, and verify" $ do
    it "projects readable text offline via buildLiterateDoc + projectLiterateText and inspect --json" $ do
      withSystemTempDirectory "fisher-cli-literate-inspect" $ \tmp -> do
        let home = tmp </> "home"
            leanFile = tmp </> "Sample.lean"
        createDirectoryIfMissing True home
        TIO.writeFile leanFile sampleLean

        doc <- buildLiterateDoc home leanFile Nothing >>= mustRight
        let projected = projectLiterateText 1 0 doc
        projected `shouldSatisfy` T.isInfixOf "Sample module abstract for CLI tests."
        projected `shouldSatisfy` T.isInfixOf "Proves identity on natural numbers."
        projected `shouldSatisfy` (not . T.isInfixOf "helper_lem")

        (okTxt, cliTxt) <- runLiterateCli home (LiterateOpts (LitInspect leanFile Nothing 1 0 False)) >>= mustRight
        okTxt `shouldBe` True
        cliTxt `shouldSatisfy` T.isInfixOf "Proves identity on natural numbers."

        (okJson, cliJson) <- runLiterateCli home (LiterateOpts (LitInspect leanFile Nothing 1 0 True)) >>= mustRight
        okJson `shouldBe` True
        cliJson `shouldSatisfy` T.isInfixOf "∀"
        case eitherDecodeStrict (TE.encodeUtf8 cliJson) of
          Right (Object obj) -> KM.member "blocks" obj `shouldBe` True
          other -> expectationFailure ("expected valid LiterateDoc JSON, got: " <> show other)

    it "prints the 4-step guide and scaffolds FisherLiterate.lean via init-macros" $ do
      withSystemTempDirectory "fisher-cli-literate-macros" $ \tmp -> do
        let home = tmp </> "home"
            proj = tmp </> "proj"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True proj
        TIO.writeFile (proj </> "Main.lean") "theorem demo : True := trivial\n"

        (okG, guideOut) <- runLiterateCli home (LiterateOpts LitGuide) >>= mustRight
        okG `shouldBe` True
        guideOut `shouldBe` literateAuthoringGuide

        (okM, macroOut) <- runLiterateCli home (LiterateOpts (LitInitMacros proj)) >>= mustRight
        okM `shouldBe` True
        macroOut `shouldSatisfy` T.isInfixOf "FisherLiterate.lean"
        macroOut `shouldSatisfy` T.isInfixOf "import FisherLiterate"
        macroOut `shouldSatisfy` T.isInfixOf "literate_spec"
        doesFileExist (proj </> "FisherLiterate.lean") `shouldReturn` True

        errDup <- runLiterateCli home (LiterateOpts (LitInitMacros proj)) >>= mustLeft
        errDup `shouldSatisfy` T.isInfixOf "already exists"

    it "reads fisher.literate.paranoidCommand from config.yaml during verify --paranoid" $ do
      withSystemTempDirectory "fisher-cli-literate-verify" $ \tmp -> do
        let home = tmp </> "home"
            binDir = tmp </> "bin"
            leanFile = tmp </> "Clean.lean"
            checkerScript = binDir </> "fake-paranoid"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True binDir
        TIO.writeFile
          leanFile
          ( T.unlines
              [ "/-- @english: Clean theorem. -/"
              , "theorem clean_thm : True := trivial"
              ]
          )
        writeExec checkerScript "#!/bin/sh\nexit 0\n"
        TIO.writeFile
          (home </> "config.yaml")
          ( T.unlines
              [ "fisher:"
              , "  literate:"
              , "    paranoidCommand: \"" <> T.pack checkerScript <> " --strict {file}\""
              ]
          )

        (ok, report) <- runLiterateCli home (LiterateOpts (LitVerify leanFile Nothing True False)) >>= mustRight
        ok `shouldBe` True
        report `shouldSatisfy` T.isInfixOf "paranoid"
        report `shouldSatisfy` T.isInfixOf "paranoid_clean"

        -- Failing paranoid checker returns Right (False, ...) rather than claiming pass
        writeExec checkerScript "#!/bin/sh\necho 'Clean.lean:2:0: error: paranoid failed' >&2\nexit 1\n"
        (okFail, failReport) <- runLiterateCli home (LiterateOpts (LitVerify leanFile Nothing True False)) >>= mustRight
        okFail `shouldBe` False
        failReport `shouldSatisfy` T.isInfixOf "FAILED"
        failReport `shouldSatisfy` T.isInfixOf "unproved"

        -- Missing paranoid checker reports Left honestly when config is empty and PATH has no checker
        TIO.writeFile (home </> "config.yaml") "{}\n"
        withExactPath "/nonexistent-bin-dir" $ do
          err <- runLiterateCli home (LiterateOpts (LitVerify leanFile Nothing True False)) >>= mustLeft
          err `shouldSatisfy` T.isInfixOf "paranoid"

    it "writes hash-locked sidecar via synthesize and respects --stale-only" $ do
      withSystemTempDirectory "fisher-cli-literate-synth" $ \tmp -> do
        let home = tmp </> "home"
            binDir = tmp </> "bin"
            proj = tmp </> "proj"
            leanFile = proj </> "Demo.lean"
            fakeClaude = binDir </> "claude"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True binDir
        createDirectoryIfMissing True proj
        TIO.writeFile
          leanFile
          ( T.unlines
              [ "namespace Demo"
              , "theorem add_comm_demo (a b : Nat) : a + b = b + a := Nat.add_comm a b"
              , "end Demo"
              ]
          )
        TIO.writeFile (home </> "config.yaml") "fisher:\n  workflow:\n    backend: claude-code\n"
        writeExec
          fakeClaude
          ( T.unlines
              [ "#!/bin/sh"
              , "cat <<'EOF'"
              , "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"{\\\"abstract\\\":\\\"Demo module.\\\",\\\"blocks\\\":{\\\"Demo.add_comm_demo\\\":{\\\"english\\\":\\\"Addition commutes on natural numbers.\\\",\\\"spec\\\":\\\"a + b = b + a\\\",\\\"proof_summary\\\":\\\"Uses Nat.add_comm.\\\"}}}\"}"
              , "EOF"
              ]
          )

        withoutBackendEnv . withPrependedPath binDir $ do
          (okS, outS) <- runLiterateCli home (LiterateOpts (LitSynthesize leanFile Nothing False True)) >>= mustRight
          okS `shouldBe` True
          outS `shouldSatisfy` T.isInfixOf "literate.json"
          doesFileExist (proj </> ".fisher" </> "literate.json") `shouldReturn` True

          docFresh <- buildLiterateDoc home leanFile Nothing >>= mustRight
          ldAbstractSource docFresh `shouldBe` ProseSidecarFresh
          ldAbstract docFresh `shouldBe` "Demo module."
          case ldBlocks docFresh of
            [blk] -> do
              lbProseSource blk `shouldBe` ProseSidecarFresh
              lbEnglish blk `shouldBe` "Addition commutes on natural numbers."
              lbStatus blk `shouldBe` StatusChecked
              lbVerificationTier blk `shouldBe` TierStatic
            other -> expectationFailure ("expected 1 block, got: " <> show (length other))

          -- With --stale-only and everything fresh, no backend invocation is needed
          withExactPath "/nonexistent-bin-dir" $ do
            (okStale, outStale) <- runLiterateCli home (LiterateOpts (LitSynthesize leanFile Nothing True True)) >>= mustRight
            okStale `shouldBe` True
            outStale `shouldSatisfy` T.isInfixOf "up to date"

    it "passes block context when synthesizing only the abstract and replaces stale spec when LLM returns empty spec" $ do
      withSystemTempDirectory "fisher-cli-literate-synth-ctx" $ \tmp -> do
        let home = tmp </> "home"
            binDir = tmp </> "bin"
            proj = tmp </> "proj"
            leanFile = proj </> "InSource.lean"
            staleFile = proj </> "StaleSpec.lean"
            promptLog = tmp </> "prompt.log"
            fakeClaude = binDir </> "claude"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True binDir
        createDirectoryIfMissing True proj
        TIO.writeFile (home </> "config.yaml") "fisher:\n  workflow:\n    backend: claude-code\n"
        TIO.writeFile
          leanFile
          ( T.unlines
              [ "/-- @english: Proves reflexivity. @spec: x = x -/"
              , "theorem refl_demo (x : Nat) : x = x := rfl"
              ]
          )
        writeExec
          fakeClaude
          ( T.unlines
              [ "#!/bin/sh"
              , "printf '%s\\n' \"$*\" > " <> T.pack (show promptLog)
              , "cat <<'EOF'"
              , "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"{\\\"abstract\\\":\\\"Abstract using block context.\\\",\\\"blocks\\\":{}}\"}"
              , "EOF"
              ]
          )

        withoutBackendEnv . withPrependedPath binDir $ do
          (okAbs, _) <- runLiterateCli home (LiterateOpts (LitSynthesize leanFile Nothing False False)) >>= mustRight
          okAbs `shouldBe` True
          loggedPrompt <- TIO.readFile promptLog
          loggedPrompt `shouldSatisfy` T.isInfixOf "refl_demo"
          loggedPrompt `shouldSatisfy` T.isInfixOf "theorem refl_demo"
          docAbs <- buildLiterateDoc home leanFile Nothing >>= mustRight
          ldAbstractSource docAbs `shouldBe` ProseSidecarFresh
          ldAbstract docAbs `shouldBe` "Abstract using block context."

          -- Now test stale spec fallback when LLM returns empty spec ""
          TIO.writeFile staleFile "theorem stale_thm (n : Nat) : n + 0 = n := Nat.add_zero n\n"
          writeExec
            fakeClaude
            ( T.unlines
                [ "#!/bin/sh"
                , "cat <<'EOF'"
                , "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"{\\\"abstract\\\":\\\"Old abs.\\\",\\\"blocks\\\":{\\\"stale_thm\\\":{\\\"english\\\":\\\"Initial English.\\\",\\\"spec\\\":\\\"OLD_STALE_SPEC\\\",\\\"proof_summary\\\":null}}}\"}"
                , "EOF"
                ]
            )
          (ok1, _) <- runLiterateCli home (LiterateOpts (LitSynthesize staleFile Nothing False False)) >>= mustRight
          ok1 `shouldBe` True

          TIO.writeFile staleFile "theorem stale_thm (n : Nat) : 0 + n = n := Nat.zero_add n\n"
          writeExec
            fakeClaude
            ( T.unlines
                [ "#!/bin/sh"
                , "cat <<'EOF'"
                , "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"{\\\"abstract\\\":\\\"Fresh abs.\\\",\\\"blocks\\\":{\\\"stale_thm\\\":{\\\"english\\\":\\\"Updated English.\\\",\\\"spec\\\":\\\"\\\",\\\"proof_summary\\\":null}}}\"}"
                , "EOF"
                ]
            )
          (ok2, _) <- runLiterateCli home (LiterateOpts (LitSynthesize staleFile Nothing True False)) >>= mustRight
          ok2 `shouldBe` True
          docUpdated <- buildLiterateDoc home staleFile Nothing >>= mustRight
          case ldBlocks docUpdated of
            [b] -> do
              lbProseSource b `shouldBe` ProseSidecarFresh
              lbEnglish b `shouldBe` "Updated English."
              lbSpec b `shouldNotBe` "OLD_STALE_SPEC"
              lbSpec b `shouldSatisfy` T.isInfixOf "0 + n = n"
            other -> expectationFailure ("expected 1 block, got: " <> show (length other))
