module Fisher.UI.LiterateSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
import Network.HTTP.Types (methodGet, methodPost, statusCode, urlEncode)
import Network.Wai (Application, Request (..))
import Network.Wai.Test (SRequest (..), SResponse, defaultRequest, request, runSession, setPath, simpleBody, simpleStatus, srequest)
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

import Fisher.Knowledge
  ( ClaimId (..)
  , ClaimRecord (..)
  , ClaimSource (..)
  , KnowledgeType (..)
  , defaultKnowledgeDbPath
  , getClaimById
  , withKnowledgeStore
  )
import Fisher.Search.Literate
  ( StagedChange (..)
  , VerificationTier (..)
  )
import Fisher.Sha256 (sha256Hex)
import Fisher.Task.Dag (BatchSpec (..), TargetAssign (..))
import Fisher.Task.Store
  ( addTaskBatchStore
  , defaultTasksDbPath
  , startTaskStore
  , withTaskStore
  )
import Fisher.Task.Types (TaskKind (..))
import Fisher.UI.Access (Gate (..))
import Fisher.UI.Api.Literate
  ( literateApi
  , newLiterateEnv
  , seedStagedChangeForTest
  , stopLiterateRuns
  )
import Fisher.UI.Fixture (gate)
import Fisher.UI.Server (serve)

key :: Text -> A.Value -> A.Value
key k = \case
  A.Object o -> maybe A.Null id (KM.lookup (K.fromText k) o)
  _ -> A.Null

arr :: A.Value -> [A.Value]
arr = \case
  A.Array xs -> V.toList xs
  _ -> []

mkApp :: FilePath -> (Application -> IO a) -> IO a
mkApp home act =
  bracket (newLiterateEnv home) stopLiterateRuns $ \env ->
    act (serve gate [literateApi env])

doGet :: Application -> BS.ByteString -> IO SResponse
doGet app rawPath =
  runSession
    ( request
        ( setPath
            defaultRequest
              { requestMethod = methodGet
              , requestHeaderHost = Just "127.0.0.1:8732"
              , requestHeaders =
                  [ ("Host", "127.0.0.1:8732")
                  , ("Cookie", "fisher_ui_8732=" <> TE.encodeUtf8 (gToken gate))
                  ]
              }
            rawPath
        )
    )
    app

doPost :: Application -> BS.ByteString -> BL.ByteString -> IO SResponse
doPost app rawPath body =
  runSession
    ( srequest
        ( SRequest
            ( setPath
                defaultRequest
                  { requestMethod = methodPost
                  , requestHeaderHost = Just "127.0.0.1:8732"
                  , requestHeaders =
                      [ ("Host", "127.0.0.1:8732")
                      , ("Cookie", "fisher_ui_8732=" <> TE.encodeUtf8 (gToken gate))
                      , ("Origin", "http://127.0.0.1:8732")
                      , ("Content-Type", "application/json")
                      ]
                  }
                rawPath
            )
            body
        )
    )
    app

decodeJson :: BL.ByteString -> IO A.Value
decodeJson bs = case A.eitherDecode bs of
  Right v -> pure v
  Left e -> expectationFailure ("invalid JSON: " <> e <> "\nbody: " <> show bs) >> pure A.Null

findBlockByShort :: Text -> A.Value -> IO A.Value
findBlockByShort shortNm docVal =
  case [b | b <- arr (key "blocks" docVal), key "short_name" b == A.String shortNm] of
    (b : _) -> pure b
    [] -> expectationFailure ("missing block " <> T.unpack shortNm) >> pure A.Null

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

writeExec :: FilePath -> Text -> IO ()
writeExec path body = do
  TIO.writeFile path body
  perms <- getPermissions path
  setPermissions path (setOwnerExecutable True perms)

pollDocUntilReady :: Application -> BS.ByteString -> Text -> Int -> IO A.Value
pollDocUntilReady app docUrl blockShort retries = do
  r <- doGet app docUrl
  statusCode (simpleStatus r) `shouldBe` 200
  v <- decodeJson (simpleBody r)
  blk <- findBlockByShort blockShort v
  let sc = key "staged_change" blk
  case (key "state" sc, retries > 0) of
    (A.String "running", True) -> threadDelay 50000 >> pollDocUntilReady app docUrl blockShort (retries - 1)
    _ -> pure v

spec :: Spec
spec = describe "/api/literate/*" $ around_ withoutBackendEnv $ do
  it "loads a Lean project/file and overlays StatusAgentWorking from tasks.sqlite" $ do
    withSystemTempDirectory "fisher-ui-lit-load" $ \tmp -> do
      let home = tmp </> "home"
          proj = tmp </> "proj"
          leanA = proj </> "Main.lean"
          leanB = proj </> "Helper.lean"
      createDirectoryIfMissing True home
      createDirectoryIfMissing True proj
      TIO.writeFile (proj </> "lakefile.toml") "name = \"demo\"\n"
      TIO.writeFile
        leanA
        ( T.unlines
            [ "/-!"
            , "Demo module abstract."
            , "-/"
            , ""
            , "/-- @english: Proves true. @spec: True -/"
            , "theorem clean_thm : True := trivial"
            , ""
            , "theorem target_thm : 1 = 2 := by"
            , "  sorry"
            ]
        )
      TIO.writeFile leanB "def aux_val : Nat := 42\n"

      mkApp home $ \app -> do
        -- Guard check: unauthenticated request rejected with 401
        rNoAuth <-
          runSession
            ( request
                ( setPath
                    defaultRequest
                      { requestMethod = methodGet
                      , requestHeaderHost = Just "127.0.0.1:8732"
                      , requestHeaders = [("Host", "127.0.0.1:8732")]
                      }
                    "/api/literate/doc?path=foo"
                )
            )
            app
        statusCode (simpleStatus rNoAuth) `shouldBe` 401

        -- 1. POST /api/literate/load
        rLoad <- doPost app "/api/literate/load" (A.encode (A.object ["path" A..= proj, "file" A..= ("Main.lean" :: Text)]))
        statusCode (simpleStatus rLoad) `shouldBe` 200
        vLoad <- decodeJson (simpleBody rLoad)
        key "abstract" vLoad `shouldBe` A.String "Demo module abstract."
        key "active_file" vLoad `shouldBe` A.String "Main.lean"
        arr (key "project_files" vLoad) `shouldBe` [A.String "Helper.lean", A.String "Main.lean"]
        length (arr (key "blocks" vLoad)) `shouldBe` 2
        target0 <- findBlockByShort "target_thm" vLoad
        key "status" target0 `shouldBe` A.String "unproved"

        -- 2. Create an in_progress task mentioning target_thm in tasks.sqlite
        let sp =
              BatchSpec
                { bsTempKey = "work"
                , bsKind = WorkTask
                , bsTitle = "Prove target_thm"
                , bsDescription = "Replace sorry in Main.lean for target_thm"
                , bsDomain = "literate"
                , bsGroup = Nothing
                , bsTarget = AssignSelf
                , bsBlockedByExisting = []
                , bsBlockedByBatch = []
                , bsParentIdea = Nothing
                , bsComputeKey = Nothing
                }
        withTaskStore (defaultTasksDbPath home) $ \ts -> do
          resBatch <- addTaskBatchStore ts [sp] [("work", [])]
          case resBatch of
            Right [tid] -> do
              resStart <- startTaskStore ts tid
              case resStart of
                Right _ -> pure ()
                Left err -> expectationFailure (T.unpack err)
            other -> expectationFailure ("unexpected batch result: " <> show other)

        -- 3. GET /api/literate/doc overlays StatusAgentWorking only on target_thm
        let qPath = urlEncode True (TE.encodeUtf8 (T.pack proj))
        rDoc <- doGet app ("/api/literate/doc?path=" <> qPath <> "&file=Main.lean")
        statusCode (simpleStatus rDoc) `shouldBe` 200
        vDoc <- decodeJson (simpleBody rDoc)
        cleanAfter <- findBlockByShort "clean_thm" vDoc
        targetAfter <- findBlockByShort "target_thm" vDoc
        key "status" cleanAfter `shouldBe` A.String "checked"
        key "active_agent" cleanAfter `shouldBe` A.Null
        key "status" targetAfter `shouldBe` A.String "agent_working"
        key "active_agent" targetAfter `shouldSatisfy` \case
          A.String t -> "Prove target_thm" `T.isInfixOf` t
          _ -> False

  it "loads in-memory uploads and rejects action=change (400) without touching disk" $ do
    withSystemTempDirectory "fisher-ui-lit-upload" $ \home -> do
      mkApp home $ \app -> do
        let payload =
              A.object
                [ "name" A..= ("Uploaded.lean" :: Text)
                , "content" A..= ("theorem up_thm : True := trivial\n" :: Text)
                ]
        rLoad <- doPost app "/api/literate/load" (A.encode payload)
        statusCode (simpleStatus rLoad) `shouldBe` 200
        vLoad <- decodeJson (simpleBody rLoad)
        key "is_upload" vLoad `shouldBe` A.Bool True
        uploadRoot <- case key "root" vLoad of
          A.String t | "upload:" `T.isPrefixOf` t -> pure t
          other -> expectationFailure ("expected upload: root, got " <> show other) >> pure ""
        blk <- findBlockByShort "up_thm" vLoad
        let bid = case key "id" blk of
              A.String t -> t
              _ -> ""

        -- Rejects path traversal and NUL bytes in upload filename
        rBadName <-
          doPost
            app
            "/api/literate/load"
            (A.encode (A.object ["name" A..= ("../escape.lean" :: Text), "content" A..= ("def x := 1" :: Text)]))
        statusCode (simpleStatus rBadName) `shouldBe` 400

        rNulName <-
          doPost
            app
            "/api/literate/load"
            (A.encode (A.object ["name" A..= ("bad\0file.lean" :: Text), "content" A..= ("def x := 1" :: Text)]))
        statusCode (simpleStatus rNulName) `shouldBe` 400

        -- Review Focus: action == "change" on upload returns 400 without touching disk or creating tasks.sqlite
        rChange <-
          doPost
            app
            "/api/literate/interact"
            ( A.encode
                ( A.object
                    [ "path" A..= uploadRoot
                    , "block_id" A..= bid
                    , "action" A..= ("change" :: Text)
                    , "prompt" A..= ("Rewrite proof" :: Text)
                    ]
                )
            )
        statusCode (simpleStatus rChange) `shouldBe` 400
        doesFileExist (defaultTasksDbPath home) `shouldReturn` False

  it "enforces 409 Conflict on base-SHA drift, applies atomically when unmutated, and discards cleanly" $ do
    withSystemTempDirectory "fisher-ui-lit-staged" $ \tmp -> do
      let home = tmp </> "home"
          leanPath = tmp </> "Target.lean"
          stagedPath = tmp </> "staged.lean"
          origText = "theorem target_thm : True := by\n  sorry\n"
          stagedText = "theorem target_thm : True := trivial\n"
          concurrentText = "theorem target_thm : True := by\n  exact True.intro\n"
      createDirectoryIfMissing True home
      TIO.writeFile leanPath origText
      TIO.writeFile stagedPath stagedText
      let baseSha = sha256Hex (TE.encodeUtf8 origText)

      bracket (newLiterateEnv home) stopLiterateRuns $ \env -> do
        let app = serve gate [literateApi env]
        rLoad <- doPost app "/api/literate/load" (A.encode (A.object ["path" A..= leanPath]))
        statusCode (simpleStatus rLoad) `shouldBe` 200
        vLoad <- decodeJson (simpleBody rLoad)
        blk <- findBlockByShort "target_thm" vLoad
        bid <- case key "id" blk of
          A.String t -> pure t
          _ -> expectationFailure "missing block id" >> pure ""

        let sc =
              StagedChange
                { scChangeId = "chg-seed-1"
                , scBlockId = bid
                , scTaskId = "T-1"
                , scRunId = Nothing
                , scState = "ready"
                , scUnifiedDiff = "--- a/Target.lean\n+++ b/Target.lean\n@@ -1,2 +1,1 @@\n-theorem target_thm : True := by\n-  sorry\n+theorem target_thm : True := trivial\n"
                , scVerifiedTier = Just TierKernel
                , scVerifyPassed = Just True
                , scError = Nothing
                }
        seedStagedChangeForTest env leanPath "Target.lean" leanPath stagedPath baseSha sc

        -- GET /doc attaches staged_change to target_thm
        let qPath = urlEncode True (TE.encodeUtf8 (T.pack leanPath))
        rDoc <- doGet app ("/api/literate/doc?path=" <> qPath)
        statusCode (simpleStatus rDoc) `shouldBe` 200
        vDoc <- decodeJson (simpleBody rDoc)
        blkStaged <- findBlockByShort "target_thm" vDoc
        key "change_id" (key "staged_change" blkStaged) `shouldBe` A.String "chg-seed-1"

        -- 1. Mutate disk -> apply returns 409 Conflict and preserves disk contents
        TIO.writeFile leanPath concurrentText
        rDrift <- doPost app "/api/literate/apply" (A.encode (A.object ["change_id" A..= ("chg-seed-1" :: Text)]))
        statusCode (simpleStatus rDrift) `shouldBe` 409
        TIO.readFile leanPath `shouldReturn` concurrentText

        -- 2. Restore original content (unmutated relative to baseSha) -> apply succeeds 200 with refreshed doc
        TIO.writeFile leanPath origText
        rApply <- doPost app "/api/literate/apply" (A.encode (A.object ["change_id" A..= ("chg-seed-1" :: Text)]))
        statusCode (simpleStatus rApply) `shouldBe` 200
        vApply <- decodeJson (simpleBody rApply)
        key "applied" vApply `shouldBe` A.Bool True
        TIO.readFile leanPath `shouldReturn` stagedText
        blkAfter <- findBlockByShort "target_thm" (key "doc" vApply)
        key "staged_change" blkAfter `shouldBe` A.Null
        key "status" blkAfter `shouldBe` A.String "checked"

        -- 3. Discard removes a staged entry cleanly; unknown change_id returns 404
        let sc2 = sc {scChangeId = "chg-seed-2"}
        seedStagedChangeForTest env leanPath "Target.lean" leanPath stagedPath (sha256Hex (TE.encodeUtf8 stagedText)) sc2
        rDisc <- doPost app "/api/literate/discard" (A.encode (A.object ["change_id" A..= ("chg-seed-2" :: Text)]))
        statusCode (simpleStatus rDisc) `shouldBe` 200
        vDisc <- decodeJson (simpleBody rDisc)
        key "discarded" vDisc `shouldBe` A.Bool True

        rDiscMissing <- doPost app "/api/literate/discard" (A.encode (A.object ["change_id" A..= ("chg-seed-2" :: Text)]))
        statusCode (simpleStatus rDiscMissing) `shouldBe` 404

  it "persists formal_proof and backing finding in knowledge.sqlite on save-claim" $ do
    withSystemTempDirectory "fisher-ui-lit-claim" $ \tmp -> do
      let home = tmp </> "home"
          leanPath = tmp </> "Claims.lean"
      createDirectoryIfMissing True home
      TIO.writeFile
        leanPath
        ( T.unlines
            [ "namespace ClaimDemo"
            , "theorem add_zero (n : Nat) : n + 0 = n := Nat.add_zero n"
            , "end ClaimDemo"
            ]
        )

      mkApp home $ \app -> do
        rSave1 <-
          doPost
            app
            "/api/literate/save-claim"
            ( A.encode
                ( A.object
                    [ "path" A..= leanPath
                    , "block_id" A..= ("ClaimDemo.add_zero" :: Text)
                    , "question" A..= ("What does add_zero guarantee?" :: Text)
                    , "answer" A..= ("Adding zero on the right leaves any natural number unchanged." :: Text)
                    ]
                )
            )
        statusCode (simpleStatus rSave1) `shouldBe` 200
        vSave1 <- decodeJson (simpleBody rSave1)
        fpId1 <- case key "formal_proof_claim_id" vSave1 of
          A.String t | "C-" `T.isPrefixOf` t -> pure t
          other -> expectationFailure ("expected C-... formal_proof_claim_id, got " <> show other) >> pure ""
        findId1 <- case key "finding_claim_id" vSave1 of
          A.String t | "C-" `T.isPrefixOf` t -> pure t
          other -> expectationFailure ("expected C-... finding_claim_id, got " <> show other) >> pure ""

        withKnowledgeStore (defaultKnowledgeDbPath home) tmp $ \ks -> do
          mFp <- getClaimById ks (ClaimId fpId1)
          case mFp of
            Just fpRec -> crKind fpRec `shouldBe` KtFormalProof
            Nothing -> expectationFailure "missing formal proof claim"
          mFind <- getClaimById ks (ClaimId findId1)
          case mFind of
            Just findRec -> do
              crKind findRec `shouldBe` KtFinding
              crSources findRec `shouldContain` [CsClaim (ClaimId fpId1)]
            Nothing -> expectationFailure "missing finding claim"

        -- Saving a second Q&A for the unchanged declaration reuses formal_proof_claim_id
        rSave2 <-
          doPost
            app
            "/api/literate/save-claim"
            ( A.encode
                ( A.object
                    [ "path" A..= leanPath
                    , "block_id" A..= ("ClaimDemo.add_zero" :: Text)
                    , "question" A..= ("Does it use sorry?" :: Text)
                    , "answer" A..= ("No sorry or custom axioms are present." :: Text)
                    ]
                )
            )
        statusCode (simpleStatus rSave2) `shouldBe` 200
        vSave2 <- decodeJson (simpleBody rSave2)
        key "formal_proof_claim_id" vSave2 `shouldBe` A.String fpId1
        key "finding_claim_id" vSave2 `shouldNotBe` A.String findId1

  it "enforces init-macros safety: 200 on Lean dir, 409 on second call, 400 on non-Lean empty dir" $ do
    withSystemTempDirectory "fisher-ui-lit-macros" $ \tmp -> do
      let home = tmp </> "home"
          leanDir = tmp </> "lean-proj"
          emptyDir = tmp </> "empty"
      createDirectoryIfMissing True home
      createDirectoryIfMissing True leanDir
      createDirectoryIfMissing True emptyDir
      TIO.writeFile (leanDir </> "Demo.lean") "theorem ok : True := trivial\n"

      mkApp home $ \app -> do
        rEmpty <- doPost app "/api/literate/init-macros" (A.encode (A.object ["dir" A..= emptyDir]))
        statusCode (simpleStatus rEmpty) `shouldBe` 400

        rMissingWithSubstr <-
          doPost
            app
            "/api/literate/init-macros"
            (A.encode (A.object ["dir" A..= (tmp </> "already exists missing")]))
        statusCode (simpleStatus rMissingWithSubstr) `shouldBe` 400

        rOk <- doPost app "/api/literate/init-macros" (A.encode (A.object ["dir" A..= leanDir]))
        statusCode (simpleStatus rOk) `shouldBe` 200
        vOk <- decodeJson (simpleBody rOk)
        key "created_path" vOk `shouldSatisfy` \case
          A.String t -> "FisherLiterate.lean" `T.isSuffixOf` t
          _ -> False
        key "snippet" vOk `shouldSatisfy` \case
          A.String t -> "import FisherLiterate" `T.isInfixOf` t
          _ -> False
        key "guide_markdown" vOk `shouldSatisfy` \case
          A.String t -> "Code-First" `T.isInfixOf` t
          _ -> False
        doesFileExist (leanDir </> "FisherLiterate.lean") `shouldReturn` True

        rSecond <- doPost app "/api/literate/init-macros" (A.encode (A.object ["dir" A..= leanDir]))
        statusCode (simpleStatus rSecond) `shouldBe` 409

  it "handles verify, ask, synthesize, and live background change via headless stub" $ do
    withSystemTempDirectory "fisher-ui-lit-run" $ \tmp -> do
      let home = tmp </> "home"
          binDir = tmp </> "bin"
          emptyBin = tmp </> "empty-bin"
          leanPath = tmp </> "Run.lean"
      createDirectoryIfMissing True home
      createDirectoryIfMissing True binDir
      createDirectoryIfMissing True emptyBin
      TIO.writeFile
        leanPath
        ( T.unlines
            [ "theorem sample_thm : True := by"
            , "  sorry"
            ]
        )
      TIO.writeFile (home </> "config.yaml") "fisher:\n  workflow:\n    backend: claude-code\n"
      writeExec
        (binDir </> "claude")
        ( T.unlines
            [ "#!/bin/sh"
            , "if printf '%s' \"$*\" | grep -q 'Synthesize human-readable'; then"
            , "  printf '%s\\n' '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"{\\\"abstract\\\":\\\"Synthesized module abstract.\\\",\\\"blocks\\\":{\\\"sample_thm\\\":{\\\"english\\\":\\\"States True holds.\\\",\\\"spec\\\":\\\"True\\\",\\\"proof_summary\\\":\\\"Currently unproved (sorry).\\\"}}}\"}'"
            , "elif printf '%s' \"$*\" | grep -q 'EDIT_STAGED_COPY'; then"
            , "  printf '%s\\n' '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"```lean\\ntheorem sample_thm : True := trivial\\n```\"}'"
            , "else"
            , "  printf '%s\\n' '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"Grounded answer about sample_thm.\"}'"
            , "fi"
            ]
        )

      mkApp home $ \app -> do
        -- 1. Verify static returns 200
        rVerStatic <-
          doPost
            app
            "/api/literate/verify"
            (A.encode (A.object ["path" A..= leanPath, "tier" A..= ("static" :: Text)]))
        statusCode (simpleStatus rVerStatic) `shouldBe` 200
        vVerStatic <- decodeJson (simpleBody rVerStatic)
        key "tier" vVerStatic `shouldBe` A.String "static"
        key "passed" vVerStatic `shouldBe` A.Bool False

        -- 2. Verify paranoid without checker returns 422 (never claims paranoid_clean)
        rVerParanoid <-
          withExactPath emptyBin $
            doPost
              app
              "/api/literate/verify"
              (A.encode (A.object ["path" A..= leanPath, "tier" A..= ("paranoid" :: Text)]))
        statusCode (simpleStatus rVerParanoid) `shouldBe` 422

        -- 2b. Verify paranoid with configured fisher.literate.paranoidCommand upgrades clean blocks and caches in /doc
        let cleanLean = tmp </> "CleanParanoid.lean"
        TIO.writeFile cleanLean "theorem clean_p : True := trivial\n"
        TIO.writeFile
          (home </> "config.yaml")
          ( T.unlines
              [ "fisher:"
              , "  workflow:"
              , "    backend: claude-code"
              , "  literate:"
              , "    paranoidCommand: \"true {file}\""
              ]
          )
        rVerP2 <-
          doPost
            app
            "/api/literate/verify"
            (A.encode (A.object ["path" A..= cleanLean, "tier" A..= ("paranoid" :: Text)]))
        statusCode (simpleStatus rVerP2) `shouldBe` 200
        vVerP2 <- decodeJson (simpleBody rVerP2)
        key "tier" vVerP2 `shouldBe` A.String "paranoid"
        key "passed" vVerP2 `shouldBe` A.Bool True
        pBlk <- findBlockByShort "clean_p" (key "doc" vVerP2)
        key "status" pBlk `shouldBe` A.String "paranoid_clean"

        let qClean = urlEncode True (TE.encodeUtf8 (T.pack cleanLean))
        rDocCached <- doGet app ("/api/literate/doc?path=" <> qClean)
        statusCode (simpleStatus rDocCached) `shouldBe` 200
        vDocCached <- decodeJson (simpleBody rDocCached)
        key "verification_tier" vDocCached `shouldBe` A.String "paranoid"
        pBlkCached <- findBlockByShort "clean_p" vDocCached
        key "status" pBlkCached `shouldBe` A.String "paranoid_clean"

        -- 3. Ask when backend missing returns 503
        rAskNoBackend <-
          withExactPath emptyBin $
            doPost
              app
              "/api/literate/interact"
              ( A.encode
                  ( A.object
                      [ "path" A..= leanPath
                      , "block_id" A..= ("sample_thm" :: Text)
                      , "action" A..= ("ask" :: Text)
                      , "prompt" A..= ("Explain this theorem" :: Text)
                      ]
                  )
              )
        statusCode (simpleStatus rAskNoBackend) `shouldBe` 503

        -- 4. Ask with stub backend returns 200
        rAsk <-
          withExactPath (binDir <> ":/usr/bin:/bin") $
            doPost
              app
              "/api/literate/interact"
              ( A.encode
                  ( A.object
                      [ "path" A..= leanPath
                      , "block_id" A..= ("sample_thm" :: Text)
                      , "action" A..= ("ask" :: Text)
                      , "prompt" A..= ("Explain this theorem" :: Text)
                      ]
                  )
              )
        statusCode (simpleStatus rAsk) `shouldBe` 200
        vAsk <- decodeJson (simpleBody rAsk)
        key "answer" vAsk `shouldBe` A.String "Grounded answer about sample_thm."
        key "block_id" vAsk `shouldBe` A.String "sample_thm"

        -- 5. Synthesize writes sidecar and returns sidecar_fresh
        rSyn <-
          withExactPath (binDir <> ":/usr/bin:/bin") $
            doPost
              app
              "/api/literate/synthesize"
              (A.encode (A.object ["path" A..= leanPath]))
        statusCode (simpleStatus rSyn) `shouldBe` 200
        vSyn <- decodeJson (simpleBody rSyn)
        key "abstract" vSyn `shouldBe` A.String "Synthesized module abstract."
        synBlk <- findBlockByShort "sample_thm" vSyn
        key "prose_source" synBlk `shouldBe` A.String "sidecar_fresh"
        key "english" synBlk `shouldBe` A.String "States True holds."

        -- 6. Live background change writes staged diff without touching original file
        withExactPath (binDir <> ":/usr/bin:/bin") $ do
          rChg <-
            doPost
              app
              "/api/literate/interact"
              ( A.encode
                  ( A.object
                      [ "path" A..= leanPath
                      , "block_id" A..= ("sample_thm" :: Text)
                      , "action" A..= ("change" :: Text)
                      , "prompt" A..= ("Replace sorry with trivial" :: Text)
                      ]
                  )
              )
          statusCode (simpleStatus rChg) `shouldBe` 200
          vChg <- decodeJson (simpleBody rChg)
          key "status" vChg `shouldBe` A.String "running"
          let qPath = urlEncode True (TE.encodeUtf8 (T.pack leanPath))
          vSettled <- pollDocUntilReady app ("/api/literate/doc?path=" <> qPath) "sample_thm" 100
          settledBlk <- findBlockByShort "sample_thm" vSettled
          key "error" (key "staged_change" settledBlk) `shouldBe` A.Null
          key "state" (key "staged_change" settledBlk) `shouldBe` A.String "ready"
          key "status" settledBlk `shouldBe` A.String "unproved"
          key "unified_diff" (key "staged_change" settledBlk) `shouldSatisfy` \case
            A.String t -> "+theorem sample_thm : True := trivial" `T.isInfixOf` t
            _ -> False
          -- Original file on disk remains untouched until explicit apply
          origDisk <- TIO.readFile leanPath
          origDisk `shouldSatisfy` T.isInfixOf "sorry"
          -- Applying the live change writes atomically and clears staged_change
          cid <- case key "change_id" vChg of
            A.String t -> pure t
            _ -> expectationFailure "missing change_id" >> pure ""
          rApplyLive <- doPost app "/api/literate/apply" (A.encode (A.object ["change_id" A..= cid]))
          statusCode (simpleStatus rApplyLive) `shouldBe` 200
          vApplyLive <- decodeJson (simpleBody rApplyLive)
          key "applied" vApplyLive `shouldBe` A.Bool True
          TIO.readFile leanPath `shouldReturn` "theorem sample_thm : True := trivial\n"
          liveBlkAfter <- findBlockByShort "sample_thm" (key "doc" vApplyLive)
          key "status" liveBlkAfter `shouldBe` A.String "checked"
          key "staged_change" liveBlkAfter `shouldBe` A.Null
          -- Prior synthesized prose for sample_thm becomes stale after code edit
          key "prose_source" liveBlkAfter `shouldBe` A.String "sidecar_stale"

  it "invalidates leVerifyCache when #exit is added outside existing declarations" $ do
    withSystemTempDirectory "fisher-ui-lit-cache-exit" $ \tmp -> do
      let home = tmp </> "home"
          leanPath = tmp </> "Cached.lean"
      createDirectoryIfMissing True home
      TIO.writeFile leanPath "theorem stable_thm : True := trivial\n"
      TIO.writeFile
        (home </> "config.yaml")
        ( T.unlines
            [ "fisher:"
            , "  literate:"
            , "    paranoidCommand: \"true {file}\""
            ]
        )

      mkApp home $ \app -> do
        rVer <-
          doPost
            app
            "/api/literate/verify"
            (A.encode (A.object ["path" A..= leanPath, "tier" A..= ("paranoid" :: Text)]))
        statusCode (simpleStatus rVer) `shouldBe` 200
        vVer <- decodeJson (simpleBody rVer)
        key "passed" vVer `shouldBe` A.Bool True

        let qPath = urlEncode True (TE.encodeUtf8 (T.pack leanPath))
        rCached <- doGet app ("/api/literate/doc?path=" <> qPath)
        statusCode (simpleStatus rCached) `shouldBe` 200
        vCached <- decodeJson (simpleBody rCached)
        key "verification_tier" vCached `shouldBe` A.String "paranoid"
        blkCached <- findBlockByShort "stable_thm" vCached
        key "status" blkCached `shouldBe` A.String "paranoid_clean"

        -- Append #exit outside declarations; cached paranoid result must be invalidated
        TIO.writeFile leanPath "theorem stable_thm : True := trivial\n#exit\n"
        rAfter <- doGet app ("/api/literate/doc?path=" <> qPath)
        statusCode (simpleStatus rAfter) `shouldBe` 200
        vAfter <- decodeJson (simpleBody rAfter)
        key "verification_tier" vAfter `shouldBe` A.String "static"
        blkAfter <- findBlockByShort "stable_thm" vAfter
        key "status" blkAfter `shouldBe` A.String "checked"
        length (arr (key "file_flags" vAfter)) `shouldBe` 1

  it "verifies staged copies inside multi-file Lake projects at TierStatic honestly" $ do
    withSystemTempDirectory "fisher-ui-lit-lake-staged" $ \tmp -> do
      let home = tmp </> "home"
          binDir = tmp </> "bin"
          proj = tmp </> "proj"
          subDir = proj </> "Sub"
          mainLean = subDir </> "Main.lean"
      createDirectoryIfMissing True home
      createDirectoryIfMissing True binDir
      createDirectoryIfMissing True subDir
      TIO.writeFile (proj </> "lakefile.toml") "name = \"lake_demo\"\n"
      TIO.writeFile (proj </> "Helper.lean") "def helperVal : Nat := 1\n"
      TIO.writeFile
        mainLean
        ( T.unlines
            [ "import Helper"
            , "theorem lake_thm : True := by"
            , "  sorry"
            ]
        )
      TIO.writeFile (home </> "config.yaml") "fisher:\n  workflow:\n    backend: claude-code\n"
      writeExec
        (binDir </> "claude")
        ( T.unlines
            [ "#!/bin/sh"
            , "printf '%s\\n' '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"```lean\\nimport Helper\\ntheorem lake_thm : True := trivial\\n```\"}'"
            ]
        )
      -- Failing standalone lean executable proves verifyStagedCopy uses TierStatic for Lake projects
      writeExec (binDir </> "lean") "#!/bin/sh\necho 'Main.lean:1:0: error: unknown module Helper' >&2\nexit 1\n"

      mkApp home $ \app ->
        withExactPath (binDir <> ":/usr/bin:/bin") $ do
          rChg <-
            doPost
              app
              "/api/literate/interact"
              ( A.encode
                  ( A.object
                      [ "path" A..= proj
                      , "file" A..= ("Sub/Main.lean" :: Text)
                      , "block_id" A..= ("lake_thm" :: Text)
                      , "action" A..= ("change" :: Text)
                      , "prompt" A..= ("Finish proof" :: Text)
                      ]
                  )
              )
          statusCode (simpleStatus rChg) `shouldBe` 200
          let qProj = urlEncode True (TE.encodeUtf8 (T.pack proj))
          vSettled <- pollDocUntilReady app ("/api/literate/doc?path=" <> qProj <> "&file=Sub%2FMain.lean") "lake_thm" 100
          blk <- findBlockByShort "lake_thm" vSettled
          let sc = key "staged_change" blk
          key "state" sc `shouldBe` A.String "ready"
          key "verified_tier" sc `shouldBe` A.String "static"
          key "verify_passed" sc `shouldBe` A.Bool True

  it "cancels an in-flight staged worker cleanly on discard and shutdown" $ do
    withSystemTempDirectory "fisher-ui-lit-cancel" $ \tmp -> do
      let home = tmp </> "home"
          binDir = tmp </> "bin"
          leanPath = tmp </> "Slow.lean"
      createDirectoryIfMissing True home
      createDirectoryIfMissing True binDir
      TIO.writeFile leanPath "theorem slow_thm : True := by\n  sorry\n"
      TIO.writeFile (home </> "config.yaml") "fisher:\n  workflow:\n    backend: claude-code\n"
      writeExec
        (binDir </> "claude")
        ( T.unlines
            [ "#!/bin/sh"
            , "sleep 3"
            , "printf '%s\\n' '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"```lean\\ntheorem slow_thm : True := trivial\\n```\"}'"
            ]
        )
      mkApp home $ \app ->
        withExactPath (binDir <> ":/usr/bin:/bin") $ do
          rChg <-
            doPost
              app
              "/api/literate/interact"
              ( A.encode
                  ( A.object
                      [ "path" A..= leanPath
                      , "block_id" A..= ("slow_thm" :: Text)
                      , "action" A..= ("change" :: Text)
                      , "prompt" A..= ("Slow proof" :: Text)
                      ]
                  )
              )
          statusCode (simpleStatus rChg) `shouldBe` 200
          vChg <- decodeJson (simpleBody rChg)
          cid <- case key "change_id" vChg of
            A.String t -> pure t
            _ -> expectationFailure "missing change_id" >> pure ""
          rDisc <- doPost app "/api/literate/discard" (A.encode (A.object ["change_id" A..= cid]))
          statusCode (simpleStatus rDisc) `shouldBe` 200
          key "discarded" <$> decodeJson (simpleBody rDisc) `shouldReturn` A.Bool True

      -- Also verify stopLiterateRuns cancels an in-flight worker and rejects subsequent changes with 503
      withExactPath (binDir <> ":/usr/bin:/bin") $
        bracket (newLiterateEnv home) stopLiterateRuns $ \env -> do
          let app = serve gate [literateApi env]
          rChg2 <-
            doPost
              app
              "/api/literate/interact"
              ( A.encode
                  ( A.object
                      [ "path" A..= leanPath
                      , "block_id" A..= ("slow_thm" :: Text)
                      , "action" A..= ("change" :: Text)
                      , "prompt" A..= ("Slow proof 2" :: Text)
                      ]
                  )
              )
          statusCode (simpleStatus rChg2) `shouldBe` 200
          stopLiterateRuns env
          rPostShutdown <-
            doPost
              app
              "/api/literate/interact"
              ( A.encode
                  ( A.object
                      [ "path" A..= leanPath
                      , "block_id" A..= ("slow_thm" :: Text)
                      , "action" A..= ("change" :: Text)
                      , "prompt" A..= ("After shutdown" :: Text)
                      ]
                  )
              )
          statusCode (simpleStatus rPostShutdown) `shouldBe` 503
