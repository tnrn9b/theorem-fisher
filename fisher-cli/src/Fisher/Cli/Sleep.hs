-- | @fisher sleep@: standalone and scheduled Wake/Sleep consolidation over
-- @runs.db@ (lessons mining, learned policy refresh, ATC role-drift summary,
-- persistent JSON digest, optional @--plan-file@ next-stage preview, and
-- @--schedule@ native @fisher cron@ registration).
--
-- Architecture note: this module intentionally does NOT import
-- "Fisher.Cli.Cron"; @Cron.hs@ imports 'runScheduledSleepJob' one-way so the
-- module graph stays strictly acyclic.
module Fisher.Cli.Sleep
  ( SleepCliOpts (..)
  , defaultSleepCliOpts
  , sleepOptsParser
  , parseSleepArgs
  , SleepCliEnv (..)
  , runSleepCli
  , runScheduledSleepJob
  , sleepMain
  ) where

import Control.Exception
  ( IOException
  , SomeAsyncException
  , SomeException
  , displayException
  , fromException
  , throwIO
  , try
  )
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as TIO
import Data.Time.LocalTime (getCurrentTimeZone, timeZoneMinutes)
import Options.Applicative
  ( Parser
  , ParserResult (..)
  , defaultPrefs
  , execParserPure
  , help
  , info
  , long
  , metavar
  , optional
  , renderFailure
  , strOption
  , switch
  )
import System.Directory (canonicalizePath, doesFileExist, getCurrentDirectory, getHomeDirectory)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (isAbsolute, normalise, (</>))
import System.IO (hFlush, stderr, stdout)

import Fisher.Cli.Search (cascadeFor, defaultRunArgs, lakeRoot, liveJudge, savedDefaults, searchTiersConfig)
import Fisher.Config (loadConfigAt)
import Fisher.Cron.Dt (Tz (..), dtFromInstant)
import Fisher.Cron.Jobs
  ( CronEnv (..)
  , CreateArgs (..)
  , createArgs
  , createJob
  , loadJobs
  , parseDuration
  , parseSchedule
  , saveJobs
  )
import Fisher.Cron.Zone (loadZone)
import Fisher.LLM.Auth.PyYaml (parsePyYaml)
import Fisher.LLM.Embed (BehaviorEncoder (..))
import Fisher.LLM.Sys (Sys (..))
import Fisher.LLM.SysIO (newSysIO)
import Fisher.Learn.Sleep
  ( ProjectSleepSummary (..)
  , SleepEnv (..)
  , SleepOpts (..)
  , SleepReport (..)
  , defaultSleepOpts
  , discoverProjectRoots
  , renderSleepReportLines
  , runSleep
  )
import Fisher.Paths (ensureFisherHome)
import Fisher.Py.Value (PyVal (..), get, pyStrOf, set)
import Fisher.Role.AtcGate (renderAtcGateMode)
import Fisher.Runlog (projectKeyOf, runlogPath, withRunlog, withRunlogRo)
import Fisher.Search.GraphJobs (Ask)
import Fisher.Search.Lean (Decl (..), openGoals)
import Fisher.Search.StagePlan
  ( StageContext (..)
  , StageMode (..)
  , StagePlan (..)
  , heuristicStagePlan
  , renderStageMode
  )
import Fisher.Swarm (nowSeconds)
import Fisher.Task.Dials (BehaviorDials (..), defaultDials, renderDial)

-- | Parsed CLI options for @fisher sleep@.
data SleepCliOpts = SleepCliOpts
  { scoProject :: !(Maybe FilePath)
  , scoAll :: !Bool
  , scoSince :: !(Maybe Text)
  , scoDryRun :: !Bool
  , scoJson :: !Bool
  , scoNoJudge :: !Bool
  , scoPlanFile :: !(Maybe FilePath)
  , scoSchedule :: !(Maybe Text)
  , scoJobName :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | Default @fisher sleep@ options (consolidate current project, all runs,
-- write digest, human-readable output).
defaultSleepCliOpts :: SleepCliOpts
defaultSleepCliOpts =
  SleepCliOpts
    { scoProject = Nothing
    , scoAll = False
    , scoSince = Nothing
    , scoDryRun = False
    , scoJson = False
    , scoNoJudge = False
    , scoPlanFile = Nothing
    , scoSchedule = Nothing
    , scoJobName = Nothing
    }

-- | @optparse-applicative@ parser for @fisher sleep@.
sleepOptsParser :: Parser SleepCliOpts
sleepOptsParser =
  SleepCliOpts
    <$> optional (strOption (long "project" <> metavar "PATH" <> help "Consolidate a specific project directory"))
    <*> switch (long "all" <> help "Consolidate all projects discovered in runs.db")
    <*> optional (T.pack <$> strOption (long "since" <> metavar "DURATION" <> help "Only include runs within the given duration (e.g. 24h, 7d, 30m)"))
    <*> switch (long "dry-run" <> help "Preview consolidation without mutating lessons, policy, or sleep digest files")
    <*> switch (long "json" <> help "Emit pure machine-readable JSON on stdout")
    <*> switch (long "no-judge" <> help "Skip LLM Judge calls during lesson mining (rules only)")
    <*> optional (strOption (long "plan-file" <> metavar "FILE" <> help "Read open goals from a Lean file and attach a next-stage plan preview"))
    <*> optional (T.pack <$> strOption (long "schedule" <> metavar "CRON" <> help "Register a recurring fisher cron sleep job (e.g. \"0 3 * * *\" or \"every 24h\")"))
    <*> optional (T.pack <$> strOption (long "name" <> metavar "NAME" <> help "Name for the scheduled cron job (default: fisher-sleep)"))

-- | Pure argument parser for @fisher sleep@, backed by 'sleepOptsParser'.
parseSleepArgs :: [Text] -> Either Text SleepCliOpts
parseSleepArgs args =
  case execParserPure defaultPrefs (info sleepOptsParser mempty) (map T.unpack args) of
    Success opts -> Right opts
    Failure f ->
      let (msg, _) = renderFailure f "fisher sleep"
       in Left (T.pack msg)
    CompletionInvoked _ -> Left "Shell completion is not supported here."

-- | Injectable I/O environment for 'runSleepCli' so tests run 100% offline.
data SleepCliEnv = SleepCliEnv
  { sceHome :: !FilePath
  , sceCwd :: !FilePath
  , sceConfig :: !Value
  , sceNow :: !(IO Double)
  , sceCronEnv :: !(IO CronEnv)
  , sceJudge :: !(Maybe Ask)
  , sceOut :: !(Text -> IO ())
  , sceErr :: !(Text -> IO ())
  }

-- | Execute @fisher sleep@ (either registering a scheduled @fisher cron@ job
-- under @--schedule@, or running immediate Sleep consolidation) and return
-- the process exit code (@0@ on success, @1@ on error).
runSleepCli :: SleepCliEnv -> SleepCliOpts -> IO Int
runSleepCli env opts = case scoSchedule opts of
  Just sched -> runScheduleSleep env opts sched
  Nothing -> runImmediateSleep env opts

-- | Register a @"fisher_kind": "sleep"@ job in @cron/jobs.json@.
runScheduleSleep :: SleepCliEnv -> SleepCliOpts -> Text -> IO Int
runScheduleSleep env opts sched =
  -- Validate --since upfront so invalid durations are rejected at registration time.
  case traverse parseSinceDuration (scoSince opts) of
    Left err -> emitError env opts err
    Right _ -> do
      eRes <- try @SomeException $ do
        cenv <- sceCronEnv env
        parseSchedule cenv sched >>= \case
          Left err -> pure (Left err)
          Right _ -> do
            (pinnedProject, pinnedAll) <- resolveScheduledTarget (sceCwd env) opts
            let jobName = case scoJobName opts of
                  Just n | not (T.null (T.strip n)) -> T.strip n
                  _ -> "fisher-sleep"
                cargs =
                  (createArgs "Automated Fisher sleep consolidation" sched)
                    { caName = Just jobName
                    }
            createJob cenv cargs >>= \case
              Left err -> pure (Left err)
              Right job -> do
                let jid = maybe "" pyStrOf (get "id" job)
                    schedDisplay = maybe sched pyStrOf (get "schedule_display" job)
                    mNextRun = case get "next_run_at" job of
                      Just (PStr t) | not (T.null t) -> Just t
                      _ -> Nothing
                    sleepOptsVal =
                      PDict
                        [ ("project", maybe PNull (PStr . T.pack) pinnedProject)
                        , ("all", PBool pinnedAll)
                        , ("since", maybe PNull PStr (scoSince opts))
                        , ("no_judge", PBool (scoNoJudge opts))
                        ]
                    tagJob j =
                      if get "id" j == Just (PStr jid)
                        then set "sleep_opts" sleepOptsVal (set "fisher_kind" (PStr "sleep") j)
                        else j
                jobs <- loadJobs cenv
                saveJobs cenv (map tagJob jobs)
                pure (Right (jid, jobName, schedDisplay, mNextRun, pinnedProject, pinnedAll))
      case eRes of
        Left e
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> emitError env opts ("failed to schedule sleep job: " <> T.pack (displayException e))
        Right (Left err) -> emitError env opts err
        Right (Right (jid, jobName, schedDisplay, mNextRun, pinnedProject, pinnedAll)) -> do
          if scoJson opts
            then
              sceOut
                env
                ( jsonLine $
                    object
                      [ "ok" .= True
                      , "scheduled" .= True
                      , "job_id" .= jid
                      , "name" .= jobName
                      , "schedule" .= schedDisplay
                      , "next_run_at" .= mNextRun
                      , "fisher_kind" .= ("sleep" :: Text)
                      , "sleep_opts"
                          .= object
                            [ "project" .= pinnedProject
                            , "all" .= pinnedAll
                            , "since" .= scoSince opts
                            , "no_judge" .= scoNoJudge opts
                            ]
                      ]
                )
            else do
              let targetLabel = case pinnedProject of
                    Just p -> T.pack p
                    Nothing -> "all discovered projects"
              sceOut env ("Scheduled sleep job: " <> jid)
              sceOut env ("  Name: " <> jobName)
              sceOut env ("  Schedule: " <> schedDisplay)
              sceOut env ("  Target: " <> targetLabel)
              case scoSince opts of
                Just s -> sceOut env ("  Since: " <> s)
                Nothing -> pure ()
              case mNextRun of
                Just nr -> sceOut env ("  Next run: " <> nr)
                Nothing -> pure ()
          pure 0

-- | Run immediate Sleep consolidation over @runs.db@, optionally attaching a
-- deterministic 'StagePlan' preview from @--plan-file@.
runImmediateSleep :: SleepCliEnv -> SleepCliOpts -> IO Int
runImmediateSleep env opts = do
  now <- sceNow env
  case traverse parseSinceDuration (scoSince opts) of
    Left err -> emitError env opts err
    Right mMins -> do
      let mSince = fmap (\mins -> now - fromInteger mins * 60) mMins
      ePlanInput <- readPlanFileInput (sceCwd env) (scoPlanFile opts)
      case ePlanInput of
        Left err -> emitError env opts err
        Right mPlanInput -> do
          eRep <- try @SomeException $ runConsolidation env opts now mSince
          case eRep of
            Left e
              | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
              | otherwise -> emitError env opts ("sleep consolidation failed: " <> T.pack (displayException e))
            Right rep -> do
              let mPlan =
                    fmap
                      ( \(mPlanRoot, goals) ->
                          let mSummary = pickSleepSummary mPlanRoot (srProjects rep)
                           in previewStagePlan mSummary goals
                      )
                      mPlanInput
              if scoJson opts
                then sceOut env (jsonLine (sleepOutputJson rep mPlan))
                else do
                  mapM_ (sceOut env) (renderSleepReportLines rep)
                  case mPlan of
                    Just plan -> mapM_ (sceOut env) (renderStagePlanLines plan)
                    Nothing -> pure ()
              pure 0

runConsolidation :: SleepCliEnv -> SleepCliOpts -> Double -> Maybe Double -> IO SleepReport
runConsolidation env opts now mSince = do
  let dbPath = runlogPath (sceHome env)
      sleepOpts =
        defaultSleepOpts
          { slSince = mSince
          , slDryRun = scoDryRun opts
          , slUseJudge = not (scoNoJudge opts)
          }
      runWith rl = do
        targets <-
          if scoAll opts
            then discoverProjectRoots rl mSince
            else resolveSingleTarget (sceCwd env) (scoProject opts)
        let senv =
              SleepEnv
                { seRunlog = rl
                , seHome = sceHome env
                , seConfig = sceConfig env
                , seNow = pure now
                , seDefaults = savedDefaults (sceConfig env)
                , seJudge = if scoNoJudge opts then Nothing else sceJudge env
                , seAskGate = Nothing
                , seEncoder = NoEncoder
                , seRoleOps = Nothing
                }
        runSleep senv sleepOpts targets
  if scoDryRun opts
    then do
      exists <- doesFileExist dbPath
      if exists
        then withRunlogRo dbPath runWith
        else do
          targets <-
            if scoAll opts
              then pure []
              else resolveSingleTarget (sceCwd env) (scoProject opts)
          let emptySummaries =
                [ ProjectSleepSummary
                    { pssProjectKey = k
                    , pssProjectRoot = if null r then Nothing else Just r
                    , pssMineReport = Nothing
                    , pssPolicyChanges = []
                    , pssDriftRde = Nothing
                    , pssDriftRc = Nothing
                    , pssDriftTurns = 0
                    , pssWarnings = []
                    }
                | (k, r) <- targets
                ]
          pure
            SleepReport
              { srTimestamp = now
              , srDryRun = True
              , srProjects = emptySummaries
              , srDigestPath = Nothing
              }
    else withRunlog dbPath runWith

-- | Native @fisher cron@ runner for @"fisher_kind": "sleep"@ jobs.
-- Decodes @"sleep_opts"@ from the job dict and executes 'runSleepCli'
-- in-process without initializing 'NativeShared' or chat-agent tools.
runScheduledSleepJob :: Sys -> PyVal -> IO (Bool, Text, Text, Maybe Text)
runScheduledSleepJob sys job = do
  let jid = maybe "" pyStrOf (get "id" job)
      name = maybe "fisher-sleep" pyStrOf (get "name" job)
      display = maybe "N/A" pyStrOf (get "schedule_display" job)
      optsDict = case get "sleep_opts" job of
        Just d@(PDict _) -> d
        _ -> PDict []
      mProject = case get "project" optsDict of
        Just (PStr p) | not (T.null (T.strip p)) -> Just (T.unpack (T.strip p))
        _ -> Nothing
      allFlag = case get "all" optsDict of
        Just (PBool b) -> b
        _ -> False
      mSince = case get "since" optsDict of
        Just (PStr s) | not (T.null (T.strip s)) -> Just (T.strip s)
        _ -> Nothing
      noJudge = case get "no_judge" optsDict of
        Just (PBool b) -> b
        _ -> False
      sleepOpts =
        defaultSleepCliOpts
          { scoProject = if allFlag then Nothing else mProject
          , scoAll = allFlag || isNothing mProject
          , scoSince = mSince
          , scoNoJudge = noJudge
          }
  outRef <- newIORef ([] :: [Text])
  errRef <- newIORef ([] :: [Text])
  let home = sysFisherHome sys
      cwd = fromMaybe (sysHome sys) mProject
  eCode <- try @SomeException $ do
    (cfg, _) <- loadConfigAt home
    let env =
          SleepCliEnv
            { sceHome = home
            , sceCwd = cwd
            , sceConfig = cfg
            , sceNow = sysNow sys
            , sceCronEnv = sleepCronEnv sys
            , sceJudge = Nothing
            , sceOut = \line -> modifyIORef' outRef (<> [line])
            , sceErr = \line -> modifyIORef' errRef (<> [line])
            }
    runSleepCli env sleepOpts
  outLines <- readIORef outRef
  errLines <- readIORef errRef
  let outText = T.intercalate "\n" outLines
      errText = T.intercalate "\n" errLines
      header =
        "**Job ID:** " <> jid
          <> "\n**Schedule:** " <> display
          <> "\n**Kind:** sleep\n\n"
  case eCode of
    Left e
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise ->
          let msg = T.pack (displayException e)
              doc = "# Sleep Job: " <> name <> " (FAILED)\n\n" <> header <> "## Error\n\n```\n" <> msg <> "\n```\n"
           in pure (False, doc, "", Just msg)
    Right 0 ->
      let summary = if T.null outText then "Sleep consolidation completed." else outText
          doc = "# Sleep Job: " <> name <> "\n\n" <> header <> "## Summary\n\n```\n" <> summary <> "\n```\n"
       in pure (True, doc, summary, Nothing)
    Right code ->
      let msg = if T.null errText then "sleep exited with code " <> T.pack (show code) else errText
          doc = "# Sleep Job: " <> name <> " (FAILED)\n\n" <> header <> "## Error\n\n```\n" <> msg <> "\n```\n"
       in pure (False, doc, "", Just msg)

-- | Live CLI entry point for @fisher sleep@.
sleepMain :: SleepCliOpts -> IO ()
sleepMain opts = do
  fisherHome <- ensureFisherHome
  userHome <- getHomeDirectory
  sys <- newSysIO userHome fisherHome
  (cfg, _) <- loadConfigAt fisherHome
  cwd <- getCurrentDirectory
  mJudge <-
    if scoNoJudge opts || isJust (scoSchedule opts) || scoDryRun opts
      then pure Nothing
      else liveJudge (cascadeFor defaultRunArgs (searchTiersConfig cfg))
  let env =
        SleepCliEnv
          { sceHome = fisherHome
          , sceCwd = cwd
          , sceConfig = cfg
          , sceNow = nowSeconds
          , sceCronEnv = sleepCronEnv sys
          , sceJudge = mJudge
          , sceOut = \t -> TIO.putStrLn t >> hFlush stdout
          , sceErr = \t -> TIO.hPutStrLn stderr t >> hFlush stderr
          }
  code <- runSleepCli env opts
  if code == 0 then pure () else exitWith (ExitFailure code)

-- ---------------------------------------------------------------------------
-- Internal helpers

emitError :: SleepCliEnv -> SleepCliOpts -> Text -> IO Int
emitError env opts msg = do
  if scoJson opts
    then sceOut env (jsonLine (object ["ok" .= False, "error" .= msg]))
    else sceErr env ("fisher sleep: " <> msg)
  pure 1

parseSinceDuration :: Text -> Either Text Integer
parseSinceDuration raw = case parseDuration raw of
  Left err -> Left err
  Right mins
    | mins <= 0 -> Left ("Invalid duration: '" <> T.strip raw <> "'. Duration must be greater than 0")
    | otherwise -> Right mins

resolvePath :: FilePath -> FilePath -> IO FilePath
resolvePath cwd p = do
  let absP = normalise (if isAbsolute p then p else cwd </> p)
  res <- try @IOException (canonicalizePath absP)
  pure (either (const absP) id res)

detectLakeRoot :: FilePath -> IO (Maybe FilePath)
detectLakeRoot cwd = do
  cwd' <- resolvePath cwd "."
  mRoot <- lakeRoot (cwd' </> ".")
  traverse (resolvePath cwd') mRoot

-- | Resolve target pinning for @--schedule@: never returns @(Nothing, False)@
-- so scheduled ticks launched from @/@ under launchd/systemd always succeed.
resolveScheduledTarget :: FilePath -> SleepCliOpts -> IO (Maybe FilePath, Bool)
resolveScheduledTarget cwd opts
  | scoAll opts = pure (Nothing, True)
  | Just p <- scoProject opts = do
      cp <- resolvePath cwd p
      pure (Just cp, False)
  | otherwise =
      detectLakeRoot cwd >>= \case
        Just root -> pure (Just root, False)
        Nothing -> pure (Nothing, True)

resolveSingleTarget :: FilePath -> Maybe FilePath -> IO [(Text, FilePath)]
resolveSingleTarget cwd = \case
  Just p -> do
    cp <- resolvePath cwd p
    pure [(projectKeyOf cp, cp)]
  Nothing -> do
    cwd' <- resolvePath cwd "."
    root <- fromMaybe cwd' <$> detectLakeRoot cwd'
    pure [(projectKeyOf root, root)]

readPlanFileInput :: FilePath -> Maybe FilePath -> IO (Either Text (Maybe (Maybe FilePath, [(Text, Int)])))
readPlanFileInput _ Nothing = pure (Right Nothing)
readPlanFileInput cwd (Just pf) = do
  pf' <- resolvePath cwd pf
  eBytes <- try @IOException (BS.readFile pf')
  case eBytes of
    Left e -> pure (Left ("failed to read plan file " <> T.pack pf' <> ": " <> T.pack (displayException e)))
    Right bs -> do
      let src = TE.decodeUtf8With lenientDecode bs
          goals = [(dName d, T.length (dStatement d)) | d <- openGoals src]
      mRoot <- lakeRoot pf' >>= traverse (resolvePath cwd)
      pure (Right (Just (mRoot, goals)))

pickSleepSummary :: Maybe FilePath -> [ProjectSleepSummary] -> Maybe ProjectSleepSummary
pickSleepSummary mPlanRoot summaries = case mPlanRoot of
  Just pr ->
    case find (\s -> pssProjectRoot s == Just pr) summaries of
      Just matched -> Just matched
      Nothing -> listToMaybe (reverse summaries)
  Nothing -> listToMaybe (reverse summaries)

previewStagePlan :: Maybe ProjectSleepSummary -> [(Text, Int)] -> StagePlan
previewStagePlan mSleep goals =
  heuristicStagePlan
    StageContext
      { scNextCycle = 1
      , scMaxCycles = 3
      , scMaxIdleCycles = 2
      , scDefaultStageMinutes = 10
      , scRemainingSecs = 1800
      , scRemainingCapUsd = Nothing
      , scOpenGoals = goals
      , scHistory = []
      , scLastSleep = mSleep
      , scCurrentMode = StageFlat
      , scCurrentDials = defaultDials
      , scGraphAllowed = True
      }

sleepOutputJson :: SleepReport -> Maybe StagePlan -> Value
sleepOutputJson rep mPlan =
  object $
    [ "timestamp" .= srTimestamp rep
    , "dry_run" .= srDryRun rep
    , "projects" .= srProjects rep
    , "digest_path" .= srDigestPath rep
    ]
      <> ["next_stage_plan" .= plan | Just plan <- [mPlan]]

renderStagePlanLines :: StagePlan -> [Text]
renderStagePlanLines p =
  [ "next_stage_plan:"
  , "  mode: " <> renderStageMode (spMode p)
  , "  dials: curiosity=" <> renderDial (bdCuriosity (spDials p))
      <> " parallelism=" <> renderDial (bdParallelism (spDials p))
      <> " independence=" <> renderDial (bdIndependence (spDials p))
  , "  stage_minutes: " <> T.pack (show (spStageMinutes p))
  ]
    <> ["  atc_gate: " <> renderAtcGateMode g | Just g <- [spAtcGate p]]
    <> ["  stall_rde: " <> T.pack (show r) | Just r <- [spStallRde p]]
    <> [ "  focus_goals: "
          <> if null (spFocusGoals p)
            then "(none)"
            else T.intercalate ", " (spFocusGoals p)
       ]
    <> ["  stop: " <> s | Just s <- [spStop p]]
    <> ["  rationale: " <> spRationale p]

jsonLine :: Value -> Text
jsonLine = TE.decodeUtf8 . LBS.toStrict . A.encode

-- | Local 'CronEnv' construction mirroring @Fisher.Cli.Cron.realCronEnv@ so
-- @Fisher.Cli.Sleep@ never imports @Fisher.Cli.Cron@.
sleepCronEnv :: Sys -> IO CronEnv
sleepCronEnv sys = do
  fromEnv <- maybe "" T.strip <$> sysGetEnv sys "FISHER_TIMEZONE"
  name <-
    if not (T.null fromEnv)
      then pure fromEnv
      else do
        let p = sysFisherHome sys </> "config.yaml"
        ex <- doesFileExist p
        if not ex
          then pure ""
          else do
            r <- try @SomeException (BS.readFile p >>= parsePyYaml)
            pure $ case r of
              Right (Right v@(PDict _)) -> case get "timezone" v of
                Just (PStr t) | not (T.null (T.strip t)) -> T.strip t
                _ -> ""
              _ -> ""
  tzdir <- fromMaybe "/usr/share/zoneinfo" . fmap T.unpack <$> sysGetEnv sys "TZDIR"
  zone <- if T.null name then pure Nothing else loadZone tzdir name
  let localOffset = (* 60) . timeZoneMinutes <$> getCurrentTimeZone
  pure
    CronEnv
      { ceHome = sysFisherHome sys
      , ceNow = do
          t <- sysNow sys
          tz <- case zone of
            Just z -> pure (TzZone z Nothing)
            Nothing -> TzFixed <$> localOffset
          pure (dtFromInstant tz (round (t * 1000000)))
      , ceLocalOffset = localOffset
      , ceNewHex = sysUuidHex sys
      }
