module Fisher.Learn.SleepSpec (spec) where

import Control.Monad (forM_)
import qualified Data.Aeson as A
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.LLM.Embed (BehaviorEncoder (..))
import Fisher.Learn.Mine (MineReport (..))
import Fisher.Learn.Policy (Defaults (..), policyPath)
import Fisher.Learn.Sleep
import Fisher.Lessons.File (projectLessonsPath)
import Fisher.Runlog

defaultTestDefaults :: Defaults
defaultTestDefaults =
  Defaults
    { dBackends = ["claude-code", "fisher"]
    , dTiers = ["cheap", "strong"]
    , dTactics = ["simp", "omega"]
    , dAttemptSecs = 600
    }

mkSleepEnv :: Runlog -> FilePath -> Double -> SleepEnv
mkSleepEnv rl home now =
  SleepEnv
    { seRunlog = rl
    , seHome = home
    , seConfig = object []
    , seNow = pure now
    , seDefaults = defaultTestDefaults
    , seJudge = Nothing
    , seAskGate = Nothing
    , seEncoder = NoEncoder
    , seRoleOps = Nothing
    }

newRun :: Text -> RunKind -> Maybe Text -> Maybe FilePath -> Double -> NewRun
newRun rid kind parent mRoot t =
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

-- | Insert a search run with a single high-drift Verifier role_turn (refused + ungrounded).
seedHighDriftRun :: Runlog -> FilePath -> Text -> Double -> IO ()
seedHighDriftRun rl root rid t = do
  startRun rl (newRun rid SearchRun Nothing (Just root) t)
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

-- | Insert a clean search run with one Worker attempt that has a rule-mineable
-- diagnostic (`unknown identifier`) and ends with a structured `NOTE:` so it
-- has 0 contract violations (RDE = 0.0, RC = 100.0).
seedCleanMineableRun :: Runlog -> FilePath -> Text -> Double -> IO ()
seedCleanMineableRun rl root rid t = do
  startRun rl (newRun rid SearchRun Nothing (Just root) t)
  let aid = rid <> "-1"
  startRun rl (newRun aid SearchAttempt (Just rid) (Just root) (t + 1))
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
  event rl aid 3 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: missing Nat.foo lemma" :: Text)])
  endRun rl aid (RunEnd (t + 10) (Just 1) "failed" (Just 0.01) Nothing (Just 100) (Just 1))
  event rl rid 10 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g1" :: Text), "outcome" .= ("exit 1" :: Text)])
  endRun rl rid (RunEnd (t + 11) (Just 0) "completed" (Just 0.01) Nothing (Just 100) (Just 1))

spec :: Spec
spec = describe "Fisher.Learn.Sleep" $ do
  it "single-run mode mines run rid, updates policy, scores drift for ONLY rid, and writes JSON digest" $
    withSystemTempDirectory "sleep-single" $ \tmp -> do
      let home = tmp </> "home"
          root = tmp </> "proj"
          key = projectKeyOf root
      createDirectoryIfMissing True home
      createDirectoryIfMissing True root
      withRunlog (runlogPath home) $ \rl -> do
        -- Earlier high-drift run in the same project MUST NOT skew single-run drift scoring
        seedHighDriftRun rl root "run-old" 1000
        seedCleanMineableRun rl root "run-cur" 2000
        let env = mkSleepEnv rl home 2500
            opts = defaultSleepOpts {slRunId = Just "run-cur"}
        rep <- runSleep env opts [(key, root)]
        srDryRun rep `shouldBe` False
        srTimestamp rep `shouldBe` 2500
        case srDigestPath rep of
          Nothing -> expectationFailure "expected srDigestPath to be Just"
          Just p -> do
            takeDirectory p `shouldBe` sleepDir home
            doesFileExist p `shouldReturn` True
            raw <- BS.readFile p
            case A.eitherDecodeStrict raw of
              Left err -> expectationFailure ("invalid digest JSON: " <> err)
              Right (Object o) -> do
                KM.member "timestamp" o `shouldBe` True
                KM.member "projects" o `shouldBe` True
              Right other -> expectationFailure ("unexpected JSON: " <> show other)
        case srProjects rep of
          [s] -> do
            pssProjectKey s `shouldBe` key
            pssProjectRoot s `shouldBe` Just root
            pssWarnings s `shouldBe` []
            case pssMineReport s of
              Nothing -> expectationFailure "expected MineReport"
              Just mr -> mrMined mr `shouldSatisfy` (>= 1)
            -- Policy file written & diff reported
            doesFileExist (policyPath home key) `shouldReturn` True
            pssPolicyChanges s `shouldSatisfy` (not . null)
            -- Drift scored ONLY for run-cur (1 clean worker turn -> RDE=0, RC=100), ignoring run-old!
            pssDriftTurns s `shouldBe` 1
            pssDriftRde s `shouldBe` Just 0.0
            pssDriftRc s `shouldBe` Just 100.0
          other -> expectationFailure ("expected 1 project summary, got " <> show other)

        -- Project-wide mode (slRunId = Nothing) scores BOTH runs so drift includes run-old
        repAll <- runSleep env defaultSleepOpts [(key, root)]
        case srProjects repAll of
          [sAll] -> do
            pssDriftTurns sAll `shouldBe` 2
            pssDriftRde sAll `shouldSatisfy` maybe False (> 0.0)
            pssDriftRc sAll `shouldSatisfy` maybe False (< 100.0)
          other -> expectationFailure ("expected 1 project summary, got " <> show other)

  it "zero-turn run yields Nothing for pssDriftRde and pssDriftRc" $
    withSystemTempDirectory "sleep-zero-turns" $ \tmp -> do
      let home = tmp </> "home"
          root = tmp </> "proj"
          key = projectKeyOf root
      createDirectoryIfMissing True home
      createDirectoryIfMissing True root
      withRunlog (runlogPath home) $ \rl -> do
        startRun rl (newRun "run-empty" SearchRun Nothing (Just root) 1000)
        endRun rl "run-empty" (RunEnd 1005 (Just 0) "completed" Nothing Nothing Nothing Nothing)
        let env = mkSleepEnv rl home 1100
            opts = defaultSleepOpts {slRunId = Just "run-empty"}
        rep <- runSleep env opts [(key, root)]
        case srProjects rep of
          [s] -> do
            pssDriftTurns s `shouldBe` 0
            pssDriftRde s `shouldBe` Nothing
            pssDriftRc s `shouldBe` Nothing
            pssWarnings s `shouldBe` []
          other -> expectationFailure ("expected 1 project summary, got " <> show other)

  it "--dry-run mutates zero files and sets srDryRun = True, srDigestPath = Nothing" $
    withSystemTempDirectory "sleep-dry" $ \tmp -> do
      let home = tmp </> "home"
          root = tmp </> "proj"
          key = projectKeyOf root
      createDirectoryIfMissing True home
      createDirectoryIfMissing True root
      withRunlog (runlogPath home) $ \rl -> do
        seedCleanMineableRun rl root "run-1" 1000
        let env = mkSleepEnv rl home 1500
            opts = defaultSleepOpts {slDryRun = True}
        rep <- runSleep env opts [(key, root)]
        srDryRun rep `shouldBe` True
        srDigestPath rep `shouldBe` Nothing
        doesFileExist (projectLessonsPath root) `shouldReturn` False
        doesFileExist (policyPath home key) `shouldReturn` False
        doesDirectoryExist (sleepDir home) `shouldReturn` False
        case srProjects rep of
          [s] -> do
            pssMineReport s `shouldBe` Nothing
            pssPolicyChanges s `shouldSatisfy` (not . null)
            pssDriftTurns s `shouldBe` 1
          other -> expectationFailure ("expected 1 project summary, got " <> show other)

  it "discoverProjectRoots finds distinct (projectKey, root) pairs across SearchRun and LaunchRun" $
    withSystemTempDirectory "sleep-discover" $ \tmp -> do
      let home = tmp </> "home"
          rootA = tmp </> "projA"
          rootB = tmp </> "projB"
      createDirectoryIfMissing True home
      withRunlog (runlogPath home) $ \rl -> do
        forM_
          [ ("s1", SearchRun, Just rootA, 100.0)
          , ("s2", SearchRun, Just rootA, 200.0)
          , ("l1", LaunchRun, Just rootB, 300.0)
          , ("c1", ChatRun, Just (tmp </> "projChat"), 400.0)
          , ("s3", SearchRun, Nothing, 500.0)
          ]
          $ \(rid, k, mr, ts) ->
            startRun rl (newRun rid k Nothing mr ts)
        allRoots <- discoverProjectRoots rl Nothing
        allRoots `shouldBe` [(projectKeyOf rootA, rootA), (projectKeyOf rootB, rootB)]
        sinceRoots <- discoverProjectRoots rl (Just 250.0)
        sinceRoots `shouldBe` [(projectKeyOf rootB, rootB)]

  it "slMineLessons = False and slUpdatePolicy = False skip their respective steps cleanly" $
    withSystemTempDirectory "sleep-flags" $ \tmp -> do
      let home = tmp </> "home"
          root = tmp </> "proj"
          key = projectKeyOf root
      createDirectoryIfMissing True home
      createDirectoryIfMissing True root
      withRunlog (runlogPath home) $ \rl -> do
        seedCleanMineableRun rl root "run-1" 1000
        let env = mkSleepEnv rl home 1500
        -- Skip mining, keep policy
        repNoMine <- runSleep env defaultSleepOpts {slMineLessons = False} [(key, root)]
        case srProjects repNoMine of
          [s] -> do
            pssMineReport s `shouldBe` Nothing
            doesFileExist (policyPath home key) `shouldReturn` True
            pssPolicyChanges s `shouldSatisfy` (not . null)
          other -> expectationFailure (show other)
        -- Skip policy (use a fresh home), keep mining
        let home2 = tmp </> "home2"
        createDirectoryIfMissing True home2
        let env2 = mkSleepEnv rl home2 1600
        repNoPol <- runSleep env2 defaultSleepOpts {slUpdatePolicy = False} [(key, root)]
        case srProjects repNoPol of
          [s] -> do
            pssMineReport s `shouldSatisfy` isJust
            pssPolicyChanges s `shouldBe` []
            doesFileExist (policyPath home2 key) `shouldReturn` False
          other -> expectationFailure (show other)

  it "writeSleepReport catches IOException on an unwritable path and returns Left" $
    withSystemTempDirectory "sleep-ioerr" $ \tmp -> do
      -- Create a regular file where home would be, so home/fisher/sleep cannot be created
      let blocker = tmp </> "not-a-dir"
      BS.writeFile blocker "blocked"
      let rep = SleepReport 1000 False [] Nothing
      res <- writeSleepReport blocker rep
      case res of
        Left err -> T.null err `shouldBe` False
        Right p -> expectationFailure ("expected Left IOException, got Right " <> p)

  it "writeSleepReport avoids filename collisions on identical timestamps" $
    withSystemTempDirectory "sleep-collision" $ \tmp -> do
      let rep = SleepReport 1700000000 False [] Nothing
      r1 <- writeSleepReport tmp rep
      r2 <- writeSleepReport tmp rep
      case (r1, r2) of
        (Right p1, Right p2) -> do
          p1 `shouldNotBe` p2
          doesFileExist p1 `shouldReturn` True
          doesFileExist p2 `shouldReturn` True
        other -> expectationFailure ("expected two Right paths, got " <> show other)

  it "isolates per-step failures into pssWarnings without crashing Sleep consolidation" $
    withSystemTempDirectory "sleep-warn" $ \tmp -> do
      let home = tmp </> "home"
          root = tmp </> "proj"
          key = projectKeyOf root
      createDirectoryIfMissing True home
      createDirectoryIfMissing True root
      withRunlog (runlogPath home) $ \rl -> do
        seedCleanMineableRun rl root "run-1" 1000
        -- Put a directory at the policy file path so readPolicy/writePolicy fail with IO error
        createDirectoryIfMissing True (policyPath home key)
        let env = mkSleepEnv rl home 1500
            opts = defaultSleepOpts {slRunId = Just "run-1"}
        rep <- runSleep env opts [(key, root)]
        case srProjects rep of
          [s] -> do
            pssWarnings s `shouldSatisfy` (not . null)
            -- Mining and drift still completed despite policy step error
            pssMineReport s `shouldSatisfy` isJust
            pssDriftTurns s `shouldBe` 1
            pssDriftRc s `shouldBe` Just 100.0
          other -> expectationFailure (show other)

  it "renderSleepReportLines renders readable lines including project, drift, and digest" $ do
    let summary =
          ProjectSleepSummary
            { pssProjectKey = "abc123"
            , pssProjectRoot = Just "/tmp/proj"
            , pssMineReport = Just (MineReport 2 1 0 [10] [])
            , pssPolicyChanges = ["* backends: [\"a\"] -> [\"b\"]"]
            , pssDriftRde = Just 0.125
            , pssDriftRc = Just 95.0
            , pssDriftTurns = 4
            , pssWarnings = []
            }
        rep = SleepReport 1700000000 False [summary] (Just "/tmp/home/fisher/sleep/20231114-221320.json")
        rendered = T.unlines (renderSleepReportLines rep)
    rendered `shouldSatisfy` ("abc123" `T.isInfixOf`)
    rendered `shouldSatisfy` ("0.125" `T.isInfixOf`)
    rendered `shouldSatisfy` ("95.0%" `T.isInfixOf`)
    rendered `shouldSatisfy` ("/tmp/home/fisher/sleep/20231114-221320.json" `T.isInfixOf`)
