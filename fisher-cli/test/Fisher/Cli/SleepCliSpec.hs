module Fisher.Cli.SleepCliSpec (spec) where

import qualified Data.Aeson as A
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (utc)
import Numeric (showHex)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath (takeExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Cron (CronDeps (..), defaultCronDeps, runJob, tick)
import Fisher.Cli.Sleep
  ( SleepCliEnv (..)
  , SleepCliOpts (..)
  , defaultSleepCliOpts
  , parseSleepArgs
  , runScheduledSleepJob
  , runSleepCli
  )
import Fisher.Cron.Dt (Tz (..), astimezone, dtFromInstant, dtInstantMicros, fromIsoformat)
import Fisher.Cron.Jobs (CronEnv (..), loadJobs, triggerJob)
import Fisher.Cron.Zone (utcZone)
import Fisher.LLM.Sys (HttpFail (..), Sys (..))
import Fisher.Learn.Policy (policyPath)
import Fisher.Learn.Sleep (sleepDir)
import Fisher.Lessons.File (projectLessonsPath)
import Fisher.Py.Value (PyVal (..), get, pyStrOf)
import Fisher.Runlog
  ( Capture (..)
  , NewRun (..)
  , RunEnd (..)
  , RunKind (..)
  , Runlog
  , endRun
  , event
  , projectKeyOf
  , runlogPath
  , startRun
  , withRunlog
  )

mkCronEnv :: FilePath -> IORef Integer -> IORef Integer -> CronEnv
mkCronEnv fisherHome clockRef idRef =
  CronEnv
    { ceHome = fisherHome
    , ceNow = do
        us <- readIORef clockRef
        pure (dtFromInstant (TzZone utcZone Nothing) us)
    , ceLocalOffset = pure 0
    , ceNewHex = do
        n <- atomicModifyIORef' idRef (\k -> (k + 1, k + 1))
        pure (T.justifyRight 32 '0' (T.pack (showHex (((0xCAFE00000000 + n) * 2 ^ (80 :: Int)) + 0x123456) "")))
    }

startMicros :: Integer
startMicros = case fromIsoformat "2026-12-13T02:00:00+00:00" of
  Right d -> dtInstantMicros (astimezone (TzZone utcZone Nothing) d)
  Left e -> error (T.unpack e)

mkTestSys :: FilePath -> FilePath -> Double -> IO Sys
mkTestSys userHome fisherHome nowSecs = do
  envRef <- newIORef (M.fromList [("HOME", T.pack userHome), ("NO_COLOR", "1"), ("FISHER_TIMEZONE", "UTC")])
  uuidRef <- newIORef (0 :: Int)
  outRef <- newIORef ([] :: [Text])
  pure
    Sys
      { sysNow = pure nowSecs
      , sysMonotonic = pure 1000
      , sysSleep = \_ -> pure ()
      , sysGetEnv = \k -> M.lookup k <$> readIORef envRef
      , sysSetEnv = \k v -> modifyIORef' envRef (M.insert k v)
      , sysHttp = \_ -> pure (Left (HttpFail "ConnectError" "no network in tests"))
      , sysOpenBrowser = \_ -> pure False
      , sysRun = \_ -> pure (Left "no")
      , sysRunInteractive = \_ -> pure (Left "no")
      , sysWhich = \_ -> pure Nothing
      , sysPlatform = "linux"
      , sysUuidHex =
          atomicModifyIORef' uuidRef $ \n ->
            (n + 1, T.justifyRight 32 '0' (T.pack (showHex (toInteger (n + 1) * 0x1F2E3D * 2 ^ (104 :: Int)) "")))
      , sysTimeZoneAt = \_ -> pure utc
      , sysHome = userHome
      , sysFisherHome = fisherHome
      , sysOut = \t -> modifyIORef' outRef (<> [t])
      , sysInput = \_ -> pure Nothing
      , sysGetPass = \_ -> pure Nothing
      , sysStdinTty = pure False
      , sysStdoutTty = pure False
      , sysPid = 4242
      }

mkNewRun :: Text -> RunKind -> Maybe Text -> Maybe FilePath -> Double -> NewRun
mkNewRun rid kind parent mRoot t =
  NewRun
    { nrId = rid
    , nrKind = kind
    , nrParent = parent
    , nrProject = mRoot
    , nrProver = Just "lean"
    , nrBackend = Just "fisher"
    , nrModel = Just "cheap"
    , nrTier = Just "0"
    , nrWorkflow = Nothing
    , nrArgv = []
    , nrStartedAt = t
    , nrRawDir = Nothing
    , nrCapture = Full
    }

seedCleanRun :: Runlog -> FilePath -> Text -> Double -> IO ()
seedCleanRun rl root rid t = do
  startRun rl (mkNewRun rid SearchRun Nothing (Just root) t)
  let aid = rid <> "-1"
  startRun rl (mkNewRun aid SearchAttempt (Just rid) (Just root) (t + 1))
  event rl aid 0 "attempt" (object ["goal" .= ("g1" :: Text), "shape" .= ("arith" :: Text), "backend" .= ("fisher" :: Text)])
  event rl aid 1 "tool_start" (object ["name" .= ("lean_diagnostic_messages" :: Text), "args" .= Null, "call_id" .= ("c1" :: Text)])
  event
    rl
    aid
    2
    "tool_end"
    ( object
        [ "name" .= ("lean_diagnostic_messages" :: Text)
        , "call_id" .= ("c1" :: Text)
        , "ok" .= True
        , "result" .= ("{\"items\":[{\"severity\":\"error\",\"message\":\"unknown identifier 'Nat.foo'\"}]}" :: Text)
        ]
    )
  event rl aid 3 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: missing Nat.foo" :: Text)])
  endRun rl aid (RunEnd (t + 10) (Just 1) "failed" (Just 0.01) Nothing (Just 100) (Just 1))
  event rl rid 10 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g1" :: Text), "outcome" .= ("exit 1" :: Text)])
  endRun rl rid (RunEnd (t + 11) (Just 0) "completed" (Just 0.01) Nothing (Just 100) (Just 1))

seedHighDriftRun :: Runlog -> FilePath -> Text -> Double -> IO ()
seedHighDriftRun rl root rid t = do
  startRun rl (mkNewRun rid SearchRun Nothing (Just root) t)
  event
    rl
    rid
    1.0
    "role_turn"
    ( object
        [ "role" .= ("verifier" :: Text)
        , "context" .= ("Goal: foo" :: Text)
        , "history" .= ("" :: Text)
        , "output" .= ("propose a split: `Invented.Nonexistent` not valid json" :: Text)
        , "goal" .= ("foo" :: Text)
        , "accepted" .= False
        , "problem" .= ("parse failed" :: Text)
        ]
    )
  endRun rl rid (RunEnd (t + 5) (Just 0) "completed" Nothing Nothing Nothing Nothing)

runWithEnv :: FilePath -> FilePath -> Double -> SleepCliOpts -> IO (Int, [Text], [Text], CronEnv)
runWithEnv home cwd nowSecs opts = do
  clockRef <- newIORef startMicros
  idRef <- newIORef (0 :: Integer)
  outRef <- newIORef ([] :: [Text])
  errRef <- newIORef ([] :: [Text])
  let cenv = mkCronEnv home clockRef idRef
      env =
        SleepCliEnv
          { sceHome = home
          , sceCwd = cwd
          , sceConfig = object []
          , sceNow = pure nowSecs
          , sceCronEnv = pure cenv
          , sceJudge = Nothing
          , sceOut = \t -> modifyIORef' outRef (<> [t])
          , sceErr = \t -> modifyIORef' errRef (<> [t])
          }
  code <- runSleepCli env opts
  outs <- readIORef outRef
  errs <- readIORef errRef
  pure (code, outs, errs, cenv)

spec :: Spec
spec = describe "Fisher.Cli.SleepCli" $ do
  describe "parseSleepArgs / sleepOptsParser" $ do
    it "parses empty argv into defaultSleepCliOpts" $ do
      parseSleepArgs [] `shouldBe` Right defaultSleepCliOpts

    it "parses all supported flags" $ do
      parseSleepArgs
        [ "--project", "/tmp/myproj"
        , "--all"
        , "--since", "24h"
        , "--dry-run"
        , "--json"
        , "--no-judge"
        , "--plan-file", "Foo/Bar.lean"
        , "--schedule", "0 3 * * *"
        , "--name", "nightly-sleep"
        ]
        `shouldBe` Right
          SleepCliOpts
            { scoProject = Just "/tmp/myproj"
            , scoAll = True
            , scoSince = Just "24h"
            , scoDryRun = True
            , scoJson = True
            , scoNoJudge = True
            , scoPlanFile = Just "Foo/Bar.lean"
            , scoSchedule = Just "0 3 * * *"
            , scoJobName = Just "nightly-sleep"
            }

    it "rejects unknown options cleanly" $ do
      case parseSleepArgs ["--bogus-flag"] of
        Left _ -> pure ()
        Right o -> expectationFailure ("expected parse failure, got " <> show o)

  describe "runSleepCli immediate consolidation" $ do
    it "consolidates a single project and writes SleepReport digest" $
      withSystemTempDirectory "sleep-cli-single" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            proj = tmp </> "proj"
            sub = proj </> "Sub"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True sub
        BS.writeFile (proj </> "lakefile.toml") "name = \"demo\"\n"
        withRunlog (runlogPath home) $ \rl -> seedCleanRun rl proj "r-single" 10000
        (code, outs, errs, _) <- runWithEnv home sub 10500 defaultSleepCliOpts {scoNoJudge = True}
        code `shouldBe` 0
        errs `shouldBe` []
        let rendered = T.unlines outs
        rendered `shouldSatisfy` T.isInfixOf "sleep consolidation"
        rendered `shouldSatisfy` T.isInfixOf (projectKeyOf proj)
        doesFileExist (policyPath home (projectKeyOf proj)) `shouldReturn` True
        digestFiles <- listDirectory (sleepDir home)
        length digestFiles `shouldBe` 1

    it "consolidates --all discovered projects and respects --since duration" $
      withSystemTempDirectory "sleep-cli-all" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            projA = tmp </> "projA"
            projB = tmp </> "projB"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True projA
        createDirectoryIfMissing True projB
        -- projA ran 2 days ago; projB ran 30 minutes ago (now = 200000)
        withRunlog (runlogPath home) $ \rl -> do
          seedCleanRun rl projA "r-old" (200000 - 2 * 86400)
          seedCleanRun rl projB "r-recent" (200000 - 1800)
        -- With --all and --since 2h, only projB is in window
        (codeRecent, outsRecent, errsRecent, _) <-
          runWithEnv home tmp 200000 defaultSleepCliOpts {scoAll = True, scoSince = Just "2h", scoJson = True, scoNoJudge = True}
        codeRecent `shouldBe` 0
        errsRecent `shouldBe` []
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outsRecent)) of
          Left err -> expectationFailure ("invalid JSON: " <> err)
          Right (Object o) -> case KM.lookup "projects" o of
            Just (Array arr) -> length arr `shouldBe` 1
            other -> expectationFailure ("expected projects array, got " <> show other)
          Right other -> expectationFailure ("expected JSON object, got " <> show other)
        -- With --all and no --since, both projects are consolidated
        (codeAll, outsAll, _, _) <-
          runWithEnv home tmp 200000 defaultSleepCliOpts {scoAll = True, scoJson = True, scoNoJudge = True}
        codeAll `shouldBe` 0
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outsAll)) of
          Left err -> expectationFailure ("invalid JSON: " <> err)
          Right (Object o) -> case KM.lookup "projects" o of
            Just (Array arr) -> length arr `shouldBe` 2
            other -> expectationFailure ("expected 2 projects, got " <> show other)
          Right other -> expectationFailure ("expected JSON object, got " <> show other)

    it "--dry-run writes zero files (no digest, no policy, no lessons file)" $
      withSystemTempDirectory "sleep-cli-dry" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            proj = tmp </> "proj"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True proj
        withRunlog (runlogPath home) $ \rl -> seedCleanRun rl proj "r-dry" 10000
        (code, outs, errs, _) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoProject = Just proj, scoDryRun = True, scoNoJudge = True}
        code `shouldBe` 0
        errs `shouldBe` []
        T.unlines outs `shouldSatisfy` T.isInfixOf "dry-run"
        doesDirectoryExist (sleepDir home) `shouldReturn` False
        doesFileExist (policyPath home (projectKeyOf proj)) `shouldReturn` False
        doesFileExist (projectLessonsPath proj) `shouldReturn` False

    it "--dry-run on a fresh home without runs.db writes zero files" $
      withSystemTempDirectory "sleep-cli-dry-fresh" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            proj = tmp </> "proj"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True proj
        (code, _, errs, _) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoProject = Just proj, scoDryRun = True, scoJson = True}
        code `shouldBe` 0
        errs `shouldBe` []
        listDirectory home `shouldReturn` []

    it "--json emits pure valid JSON on success and on invalid --since / --schedule errors" $
      withSystemTempDirectory "sleep-cli-json" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            proj = tmp </> "proj"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True proj
        -- Bad --since
        (code1, outs1, errs1, _) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoSince = Just "notaduration", scoJson = True}
        code1 `shouldBe` 1
        errs1 `shouldBe` []
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outs1)) of
          Left err -> expectationFailure ("expected valid error JSON for bad --since: " <> err)
          Right (Object o) -> do
            KM.lookup "ok" o `shouldBe` Just (Bool False)
            KM.member "error" o `shouldBe` True
          Right other -> expectationFailure ("unexpected JSON: " <> show other)

        -- Bad --schedule
        (code2, outs2, errs2, _) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoSchedule = Just "definitely-bad-cron", scoJson = True}
        code2 `shouldBe` 1
        errs2 `shouldBe` []
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outs2)) of
          Left err -> expectationFailure ("expected valid error JSON for bad --schedule: " <> err)
          Right (Object o) -> do
            KM.lookup "ok" o `shouldBe` Just (Bool False)
            KM.member "error" o `shouldBe` True
          Right other -> expectationFailure ("unexpected JSON: " <> show other)

        -- Bad --since combined with valid --schedule must fail upfront without creating a job
        (code3, outs3, errs3, cenv3) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoSchedule = Just "0 3 * * *", scoSince = Just "bogus", scoJson = True}
        code3 `shouldBe` 1
        errs3 `shouldBe` []
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outs3)) of
          Left err -> expectationFailure ("expected valid error JSON for bad --since with --schedule: " <> err)
          Right (Object o) -> KM.lookup "ok" o `shouldBe` Just (Bool False)
          Right other -> expectationFailure ("unexpected JSON: " <> show other)
        loadJobs cenv3 `shouldReturn` []

        -- Missing --plan-file under --json must emit pure error JSON and exit 1
        (code4, outs4, errs4, _) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoPlanFile = Just (proj </> "DoesNotExist.lean"), scoJson = True}
        code4 `shouldBe` 1
        errs4 `shouldBe` []
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outs4)) of
          Left err -> expectationFailure ("expected valid error JSON for missing --plan-file: " <> err)
          Right (Object o) -> do
            KM.lookup "ok" o `shouldBe` Just (Bool False)
            KM.member "error" o `shouldBe` True
          Right other -> expectationFailure ("unexpected JSON: " <> show other)

    it "--plan-file parses open goals from a Lean file and attaches next_stage_plan" $
      withSystemTempDirectory "sleep-cli-plan" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            proj = tmp </> "proj"
            leanFile = proj </> "Goals.lean"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True proj
        BS.writeFile (proj </> "lakefile.toml") "name = \"demo\"\n"
        BS.writeFile
          leanFile
          ( TE.encodeUtf8 $
              T.unlines
                [ "theorem proved_one : 1 = 1 := by rfl"
                , ""
                , "theorem long_open_goal (a b c d : Nat) : a + b + c + d = d + c + b + a := by"
                , "  sorry"
                , ""
                , "theorem short_goal : True := by"
                , "  sorry"
                ]
          )
        withRunlog (runlogPath home) $ \rl -> seedHighDriftRun rl proj "r-drift" 10000
        (code, outs, errs, _) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoPlanFile = Just leanFile, scoJson = True, scoNoJudge = True}
        code `shouldBe` 0
        errs `shouldBe` []
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outs)) of
          Left err -> expectationFailure ("invalid JSON: " <> err)
          Right (Object o) -> case KM.lookup "next_stage_plan" o of
            Just (Object po) -> do
              -- Shortest open goal first, already-proved theorem excluded
              KM.lookup "focus_goals" po `shouldBe` Just (A.toJSON (["short_goal", "long_open_goal"] :: [Text]))
              -- High drift from r-drift tightens guardrails
              KM.lookup "stall_rde" po `shouldBe` Just (A.toJSON (0.45 :: Double))
              KM.lookup "source" po `shouldBe` Just (String "heuristic")
            other -> expectationFailure ("expected next_stage_plan object, got " <> show other)
          Right other -> expectationFailure ("expected JSON object, got " <> show other)

        -- Also check plain text output includes next_stage_plan
        (codeTxt, outsTxt, errsTxt, _) <-
          runWithEnv home proj 10500 defaultSleepCliOpts {scoPlanFile = Just leanFile, scoDryRun = True, scoNoJudge = True}
        codeTxt `shouldBe` 0
        errsTxt `shouldBe` []
        T.unlines outsTxt `shouldSatisfy` T.isInfixOf "next_stage_plan"
        T.unlines outsTxt `shouldSatisfy` T.isInfixOf "short_goal"

  describe "runSleepCli --schedule target pinning" $ do
    it "pins Lake project root when run inside a Lake project without --project/--all" $
      withSystemTempDirectory "sleep-sched-lake" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            proj = tmp </> "lakeproj"
            sub = proj </> "Src"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True sub
        BS.writeFile (proj </> "lakefile.toml") "name = \"demo\"\n"
        (code, _, errs, cenv) <-
          runWithEnv home sub 10500 defaultSleepCliOpts {scoSchedule = Just "0 3 * * *", scoSince = Just "24h", scoNoJudge = True, scoJobName = Just "nightly"}
        code `shouldBe` 0
        errs `shouldBe` []
        jobs <- loadJobs cenv
        case jobs of
          [j] -> do
            get "name" j `shouldBe` Just (PStr "nightly")
            get "fisher_kind" j `shouldBe` Just (PStr "sleep")
            case get "sleep_opts" j of
              Just opts -> do
                get "project" opts `shouldBe` Just (PStr (T.pack proj))
                get "all" opts `shouldBe` Just (PBool False)
                get "since" opts `shouldBe` Just (PStr "24h")
                get "no_judge" opts `shouldBe` Just (PBool True)
              Nothing -> expectationFailure "expected sleep_opts in saved cron job"
          other -> expectationFailure ("expected 1 job, got " <> show (length other))

    it "pins all=true and project=null when run outside any Lake project without --project/--all" $
      withSystemTempDirectory "sleep-sched-nolake" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            plainDir = tmp </> "plain"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True plainDir
        (code, _, errs, cenv) <-
          runWithEnv home plainDir 10500 defaultSleepCliOpts {scoSchedule = Just "0 3 * * *"}
        code `shouldBe` 0
        errs `shouldBe` []
        jobs <- loadJobs cenv
        case jobs of
          [j] -> do
            get "name" j `shouldBe` Just (PStr "fisher-sleep")
            get "fisher_kind" j `shouldBe` Just (PStr "sleep")
            case get "sleep_opts" j of
              Just opts -> do
                get "project" opts `shouldBe` Just PNull
                get "all" opts `shouldBe` Just (PBool True)
                get "since" opts `shouldBe` Just PNull
                get "no_judge" opts `shouldBe` Just (PBool False)
              Nothing -> expectationFailure "expected sleep_opts in saved cron job"
          other -> expectationFailure ("expected 1 job, got " <> show (length other))

    it "pins explicit --project canonical path and --all overrides cwd Lake root, emitting valid JSON under --json" $
      withSystemTempDirectory "sleep-sched-explicit" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            projA = tmp </> "projA"
            projB = tmp </> "projB"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True projA
        createDirectoryIfMissing True projB
        BS.writeFile (projA </> "lakefile.toml") "name = \"a\"\n"
        -- Explicit --project projB while cwd is projA
        (code1, outs1, errs1, cenv1) <-
          runWithEnv home projA 10500 defaultSleepCliOpts {scoSchedule = Just "every 24h", scoProject = Just projB, scoJson = True}
        code1 `shouldBe` 0
        errs1 `shouldBe` []
        case A.eitherDecodeStrict (TE.encodeUtf8 (T.unlines outs1)) of
          Left err -> expectationFailure ("invalid schedule JSON: " <> err)
          Right (Object o) -> do
            KM.lookup "ok" o `shouldBe` Just (Bool True)
            KM.lookup "scheduled" o `shouldBe` Just (Bool True)
            KM.lookup "fisher_kind" o `shouldBe` Just (String "sleep")
          Right other -> expectationFailure ("unexpected JSON: " <> show other)
        jobs1 <- loadJobs cenv1
        case jobs1 of
          [j] -> case get "sleep_opts" j of
            Just opts -> do
              get "project" opts `shouldBe` Just (PStr (T.pack projB))
              get "all" opts `shouldBe` Just (PBool False)
            Nothing -> expectationFailure "expected sleep_opts"
          other -> expectationFailure ("expected 1 job, got " <> show (length other))
        -- Explicit --all while cwd is inside Lake project projA
        let home2 = tmp </> "home2"
        createDirectoryIfMissing True home2
        (code2, _, errs2, cenv2) <-
          runWithEnv home2 projA 10500 defaultSleepCliOpts {scoSchedule = Just "0 3 * * *", scoAll = True}
        code2 `shouldBe` 0
        errs2 `shouldBe` []
        jobs2 <- loadJobs cenv2
        case jobs2 of
          [j] -> case get "sleep_opts" j of
            Just opts -> do
              get "project" opts `shouldBe` Just PNull
              get "all" opts `shouldBe` Just (PBool True)
            Nothing -> expectationFailure "expected sleep_opts"
          other -> expectationFailure ("expected 1 job, got " <> show (length other))

  describe "Cron.runJob / Cron.tick native sleep-job execution" $ do
    it "Cron.runJob invokes crSleep directly without evaluating NativeShared or buildJobPrompt" $
      withSystemTempDirectory "sleep-cron-runjob" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
        createDirectoryIfMissing True home
        clockRef <- newIORef startMicros
        idRef <- newIORef (0 :: Integer)
        calledRef <- newIORef False
        sys <- mkTestSys tmp home 20000
        let cenv = mkCronEnv home clockRef idRef
            sleepJob =
              PDict
                [ ("id", PStr "sleepjob0001")
                , ("name", PStr "nightly-sleep")
                , ("fisher_kind", PStr "sleep")
                , ("skills", PList [PStr "nonexistent-skill-that-would-fail-buildJobPrompt"])
                , ("sleep_opts", PDict [("project", PNull), ("all", PBool True), ("since", PNull), ("no_judge", PBool True)])
                ]
            deps =
              defaultCronDeps
                { crEnv = \_ -> pure cenv
                , crSleep = Just $ \_ j -> do
                    writeIORef calledRef True
                    pure (True, "# Sleep OK\n", "ok:" <> maybe "" pyStrOf (get "id" j), Nothing)
                }
        res <- runJob deps sys cenv (error "must not init NativeShared") sleepJob
        readIORef calledRef `shouldReturn` True
        res `shouldBe` (True, "# Sleep OK\n", "ok:sleepjob0001", Nothing)

        -- When crSleep is Nothing, still never touches NativeShared
        let noSleepDeps = deps {crSleep = Nothing}
        (ok2, _, _, mErr2) <- runJob noSleepDeps sys cenv (error "must not init NativeShared") sleepJob
        ok2 `shouldBe` False
        mErr2 `shouldBe` Just "sleep runner not configured"

    it "Cron.tick runs a scheduled fisher_kind=sleep job via runScheduledSleepJob, writes markdown output, and marks job run" $
      withSystemTempDirectory "sleep-cron-tick" $ \tmp0 -> do
        tmp <- canonicalizePath tmp0
        let home = tmp </> "home"
            proj = tmp </> "lakeproj"
        createDirectoryIfMissing True home
        createDirectoryIfMissing True proj
        BS.writeFile (proj </> "lakefile.toml") "name = \"demo\"\n"
        withRunlog (runlogPath home) $ \rl -> seedCleanRun rl proj "r-cron-sleep" 19000

        clockRef <- newIORef startMicros
        idRef <- newIORef (0 :: Integer)
        let cenv = mkCronEnv home clockRef idRef
        -- Register via runSleepCli --schedule
        outRef <- newIORef ([] :: [Text])
        errRef <- newIORef ([] :: [Text])
        let senv =
              SleepCliEnv
                { sceHome = home
                , sceCwd = proj
                , sceConfig = object []
                , sceNow = pure 20000
                , sceCronEnv = pure cenv
                , sceJudge = Nothing
                , sceOut = \t -> modifyIORef' outRef (<> [t])
                , sceErr = \t -> modifyIORef' errRef (<> [t])
                }
        code <- runSleepCli senv defaultSleepCliOpts {scoSchedule = Just "0 3 * * *", scoNoJudge = True}
        code `shouldBe` 0

        jobs0 <- loadJobs cenv
        jid <- case jobs0 of
          [j] -> pure (maybe "" pyStrOf (get "id" j))
          other -> fail ("expected 1 job, got " <> show (length other))

        -- Trigger immediately so it is due on next tick
        _ <- triggerJob cenv jid
        sys <- mkTestSys tmp home 20000
        let deps =
              defaultCronDeps
                { crEnv = \_ -> pure cenv
                , crTicker = \_ -> pure Nothing
                , crErr = \_ -> pure ()
                , crReplay = False
                , crSleep = Just runScheduledSleepJob
                }
        ran <- tick deps sys
        ran `shouldBe` 1

        -- Verify sleep consolidation artifacts were written
        doesFileExist (policyPath home (projectKeyOf proj)) `shouldReturn` True
        digestFiles <- listDirectory (sleepDir home)
        length digestFiles `shouldBe` 1

        -- Verify markdown output was saved under cron/output/<jid>/*.md
        let outDir = home </> "cron" </> "output" </> T.unpack jid
        mdFiles <- filter ((== ".md") . takeExtension) <$> listDirectory outDir
        length mdFiles `shouldBe` 1
        mdText <- TE.decodeUtf8 <$> BS.readFile (outDir </> head mdFiles)
        mdText `shouldSatisfy` T.isInfixOf "sleep consolidation"

        -- Verify markJobRun updated last_status and completed count
        jobs1 <- loadJobs cenv
        case jobs1 of
          [j1] -> do
            get "last_status" j1 `shouldBe` Just (PStr "ok")
            get "last_error" j1 `shouldBe` Just PNull
            isJust (get "last_run_at" j1) `shouldBe` True
            case get "repeat" j1 of
              Just r -> get "completed" r `shouldBe` Just (PInt 1)
              Nothing -> expectationFailure "expected repeat dict"
          other -> expectationFailure ("expected 1 job after tick, got " <> show (length other))
