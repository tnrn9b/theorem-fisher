-- | @fisher tasks@: CLI for Theorem Fisher's Idea Graph and Work DAG.
module Fisher.Cli.Tasks
  ( TasksOpts (..)
  , TasksCmd (..)
  , tasksOptsParser
  , tasksMain
  , parseRequireSlot
  ) where

import Data.Aeson (ToJSON, object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Options.Applicative
  ( Parser
  , command
  , eitherReader
  , help
  , hsubparser
  , info
  , long
  , many
  , metavar
  , option
  , optional
  , progDesc
  , short
  , strArgument
  , strOption
  , switch
  , value
  )
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import Fisher.Paths (ensureFisherHome)
import Fisher.Role (Role (..), parseRoleName, roleName)
import Fisher.Task.Dag (BatchSpec (..), TargetAssign (..), causalLineage)
import Fisher.Task.Store
import Fisher.Task.Types

data TasksOpts = TasksOpts
  { toDbPath :: !(Maybe FilePath)
  , toJson :: !Bool
  , toCmd :: !TasksCmd
  }
  deriving (Eq, Show)

data TasksCmd
  = TasksList (Maybe TaskKind) (Maybe Text) (Maybe AgentId) Bool
  | TasksShow TaskId Bool
  | TasksAddIdea Text Text Text (Maybe TaskId) [TaskId] (Maybe GroupId) [EvidenceSlotSpec]
  | TasksAddWork Text Text Text Text [TaskId] (Maybe GroupId) [EvidenceSlotSpec]
  | TasksStart TaskId
  | TasksComplete TaskId (Maybe Text)
  | TasksFail TaskId Text
  | TasksCancel TaskId Text
  | TasksFillEvidence TaskId Text Text
  | TasksSkipEvidence TaskId Text Text
  | TasksNote TaskId Text Text
  | TasksCreateAgent Role Text
  | TasksAgents
  | TasksCreateGroup Text [TaskId] (Maybe TaskId)
  deriving (Eq, Show)

parseKindOpt :: String -> Either String TaskKind
parseKindOpt raw = case T.toLower (T.strip (T.pack raw)) of
  "idea" -> Right IdeaTask
  "work" -> Right WorkTask
  other -> Left ("Invalid task kind: " <> T.unpack other <> " (expected idea or work)")

parseRoleOpt :: String -> Either String Role
parseRoleOpt raw = case parseRoleName (T.toLower (T.strip (T.pack raw))) of
  Just r | r `elem` [Helper, Retriever, Summarizer] -> Right r
  _ -> Left ("Invalid work agent role: " <> raw <> " (expected helper, retriever, or summarizer)")

-- | Parse @NAME:TYPE@ (e.g. @rmse:float@ or @proof_claim:str@).
parseRequireSlot :: String -> Either String EvidenceSlotSpec
parseRequireSlot raw =
  case T.breakOn ":" (T.pack raw) of
    (nm, rest)
      | T.null (T.strip nm) || T.null rest ->
          Left ("Invalid --require format (expected NAME:TYPE, e.g. accuracy:float): " <> raw)
      | otherwise ->
          case parseEvidenceSlotType (T.drop 1 rest) of
            Left err -> Left (T.unpack err)
            Right ty -> Right (EvidenceSlotSpec (T.strip nm) ty Nothing)

tasksOptsParser :: Parser TasksOpts
tasksOptsParser =
  TasksOpts
    <$> optional (strOption (long "db" <> metavar "PATH" <> help "Tasks SQLite DB path (default: <FISHER_HOME>/tasks.sqlite)"))
    <*> switch (long "json" <> help "Emit machine-readable JSON output")
    <*> tasksCmdParser

tasksCmdParser :: Parser TasksCmd
tasksCmdParser =
  hsubparser $
    command "list"
      ( info
          ( TasksList
              <$> optional (option (eitherReader parseKindOpt) (long "kind" <> metavar "KIND" <> help "Filter by kind: idea | work"))
              <*> optional (T.pack <$> strOption (long "status" <> metavar "STATUS" <> help "Filter by status: pending | in_progress | completed | failed | cancelled"))
              <*> optional (AgentId . T.pack <$> strOption (long "owner" <> metavar "AGENT" <> help "Filter by assigned agent ID"))
              <*> switch (long "ready" <> help "Show only currently unblocked tasks")
          )
          (progDesc "List tasks in the Idea Graph and Work DAG")
      )
      <> command "show"
        ( info
            ( TasksShow
                <$> (TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Task ID (e.g. T-1)"))
                <*> switch (long "lineage" <> help "Include upstream causal lineage")
            )
            (progDesc "Show details, evidence slots, notes, and lineage for a task")
        )
      <> command "add-idea"
        ( info
            ( TasksAddIdea
                <$> (T.pack <$> strOption (long "title" <> short 't' <> metavar "TITLE" <> help "Short hypothesis title"))
                <*> (T.pack <$> strOption (long "desc" <> short 'd' <> metavar "DESC" <> help "Hypothesis objective and success criteria"))
                <*> (T.pack <$> strOption (long "domain" <> metavar "DOMAIN" <> value "research" <> help "Research domain tag (default: research)"))
                <*> optional (TaskId . T.pack <$> strOption (long "parent" <> metavar "IDEA_ID" <> help "Parent idea task ID"))
                <*> many (TaskId . T.pack <$> strOption (long "blocked-by" <> metavar "IDEA_ID" <> help "Upstream idea task ID (repeatable)"))
                <*> optional (GroupId . T.pack <$> strOption (long "group" <> metavar "GROUP_ID" <> help "Visual group ID"))
                <*> many (option (eitherReader parseRequireSlot) (long "require" <> metavar "NAME:TYPE" <> help "Required evidence slot (repeatable, e.g. proof_claim:str)"))
            )
            (progDesc "Propose a new Idea hypothesis node (spawns a dedicated idea agent)")
        )
      <> command "add-work"
        ( info
            ( TasksAddWork
                <$> (T.pack <$> strOption (long "title" <> short 't' <> metavar "TITLE" <> help "Short work task title"))
                <*> (T.pack <$> strOption (long "desc" <> short 'd' <> metavar "DESC" <> help "Detailed work objective"))
                <*> (T.pack <$> strOption (long "domain" <> metavar "DOMAIN" <> value "research" <> help "Work domain tag (default: research)"))
                <*> (T.pack <$> strOption (long "assign" <> metavar "AGENT" <> value "self" <> help "Executor: 'self' or existing agent ID (default: self)"))
                <*> many (TaskId . T.pack <$> strOption (long "blocked-by" <> metavar "TASK_ID" <> help "Upstream task ID (repeatable)"))
                <*> optional (GroupId . T.pack <$> strOption (long "group" <> metavar "GROUP_ID" <> help "Visual group ID"))
                <*> many (option (eitherReader parseRequireSlot) (long "require" <> metavar "NAME:TYPE" <> help "Required evidence slot (repeatable)"))
            )
            (progDesc "Add a Work task assigned to 'self' or a specialist agent")
        )
      <> command "start"
        ( info
            (TasksStart . TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Unblocked pending task ID"))
            (progDesc "Start an unblocked task (pending -> in_progress)")
        )
      <> command "complete"
        ( info
            ( TasksComplete
                <$> (TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Task ID to complete"))
                <*> optional (T.pack <$> strOption (long "summary" <> short 's' <> metavar "TEXT" <> help "Concise outcome summary"))
            )
            (progDesc "Mark a task completed (verifies all required evidence is filled or skipped)")
        )
      <> command "fail"
        ( info
            ( TasksFail
                <$> (TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Task ID to mark failed"))
                <*> (T.pack <$> strOption (long "reason" <> short 'r' <> metavar "TEXT" <> help "Failure reason"))
            )
            (progDesc "Mark a task failed")
        )
      <> command "cancel"
        ( info
            ( TasksCancel
                <$> (TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Task ID to cancel"))
                <*> (T.pack <$> strOption (long "reason" <> short 'r' <> metavar "TEXT" <> help "Cancellation reason"))
            )
            (progDesc "Cancel a task (refuses if active downstream tasks depend on it)")
        )
      <> command "fill-evidence"
        ( info
            ( TasksFillEvidence
                <$> (TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Task ID"))
                <*> (T.pack <$> strOption (long "name" <> metavar "VAR" <> help "Required evidence slot name"))
                <*> (T.pack <$> strOption (long "claim" <> metavar "CLAIM_ID" <> help "Knowledge Graph claim ID (e.g. C-...)"))
            )
            (progDesc "Bind a verified Knowledge Graph claim ID to a task's required evidence slot")
        )
      <> command "skip-evidence"
        ( info
            ( TasksSkipEvidence
                <$> (TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Task ID"))
                <*> (T.pack <$> strOption (long "name" <> metavar "VAR" <> help "Required evidence slot name"))
                <*> (T.pack <$> strOption (long "reason" <> short 'r' <> metavar "TEXT" <> help "Reason for skipping this slot"))
            )
            (progDesc "Explicitly skip a required evidence slot with a recorded reason")
        )
      <> command "note"
        ( info
            ( TasksNote
                <$> (TaskId . T.pack <$> strArgument (metavar "TASK_ID" <> help "Task ID"))
                <*> (T.pack <$> strOption (long "author" <> metavar "AGENT" <> value "self" <> help "Note author (default: self)"))
                <*> (T.pack <$> strOption (long "body" <> short 'b' <> metavar "TEXT" <> help "Note text"))
            )
            (progDesc "Attach a shared note to a task")
        )
      <> command "create-agent"
        ( info
            ( TasksCreateAgent
                <$> option (eitherReader parseRoleOpt) (long "role" <> metavar "ROLE" <> help "Specialist role: helper | retriever | summarizer")
                <*> (T.pack <$> strOption (long "domain" <> metavar "DOMAIN" <> help "Ongoing domain scope (e.g. lean4, forensics, benchmarks)"))
            )
            (progDesc "Create a reusable specialist Work agent")
        )
      <> command "agents"
        ( info
            (pure TasksAgents)
            (progDesc "List all coordinator, idea, and specialist agents")
        )
      <> command "create-group"
        ( info
            ( TasksCreateGroup
                <$> (T.pack <$> strOption (long "label" <> short 'l' <> metavar "LABEL" <> help "Visual group folder label"))
                <*> many (TaskId . T.pack <$> strOption (long "member" <> short 'm' <> metavar "TASK_ID" <> help "Task ID to include (repeatable)"))
                <*> optional (TaskId . T.pack <$> strOption (long "summary-task" <> metavar "WORK_ID" <> help "Optional Work task summarizing the group"))
            )
            (progDesc "Create a visual task group without altering dependency edges")
        )

printJson :: ToJSON a => a -> IO ()
printJson = BLC.putStrLn . encodePretty

statusLabel :: TaskStatus -> Text
statusLabel = \case
  THeld -> "held"
  TPending -> "pending"
  TInProgress -> "in_progress"
  TCompleted -> "completed"
  TFailed r -> "failed(" <> r <> ")"
  TCancelled r -> "cancelled(" <> r <> ")"

statusTag :: TaskStatus -> Text
statusTag = \case
  THeld -> "held"
  TPending -> "pending"
  TInProgress -> "in_progress"
  TCompleted -> "completed"
  TFailed _ -> "failed"
  TCancelled _ -> "cancelled"

renderTaskLine :: Bool -> TaskNode -> Text
renderTaskLine isRdy tn =
  unTaskId (tnId tn)
    <> " ["
    <> (if tnKind tn == IdeaTask then "idea" else "work")
    <> " | "
    <> statusLabel (tnStatus tn)
    <> (if isRdy then " | READY" else "")
    <> "] ("
    <> unAgentId (tnOwner tn)
    <> ") "
    <> tnTitle tn
    <> maybe "" (\s -> " — " <> s) (tnSummary tn)

tasksMain :: TasksOpts -> IO ()
tasksMain opts = do
  fisherHome <- ensureFisherHome
  let dbPath = fromMaybe (defaultTasksDbPath fisherHome) (toDbPath opts)
  withTaskStore dbPath $ \ts ->
    case toCmd opts of
      TasksList mKind mStatus mOwner readyOnly -> do
        snap <- snapshotTaskStore ts
        let readySet = Set.fromList (tssReadyIds snap)
            allNodes = Map.elems (tdTasks (tssDag snap))
            filtered =
              [ tn
              | tn <- allNodes
              , maybe True (== tnKind tn) mKind
              , maybe True (\s -> statusTag (tnStatus tn) == T.toLower s) mStatus
              , maybe True (== tnOwner tn) mOwner
              , not readyOnly || Set.member (tnId tn) readySet
              ]
        if toJson opts
          then printJson filtered
          else
            if null filtered
              then TIO.putStrLn "No matching tasks."
              else mapM_ (\tn -> TIO.putStrLn (renderTaskLine (Set.member (tnId tn) readySet) tn)) filtered
      TasksShow tid showLin -> do
        snap <- snapshotTaskStore ts
        case Map.lookup tid (tdTasks (tssDag snap)) of
          Nothing -> failErr ("Unknown task: " <> unTaskId tid)
          Just tn -> do
            let slots = Map.findWithDefault [] tid (tssEvidence snap)
                notes = Map.findWithDefault [] tid (tssNotes snap)
                lin = if showLin then causalLineage (tssDag snap) tid else []
            if toJson opts
              then
                printJson
                  ( object
                      [ "task" .= tn
                      , "evidence_slots" .= slots
                      , "notes" .= notes
                      , "lineage" .= lin
                      ]
                  )
              else do
                TIO.putStrLn (renderTaskLine (tid `elem` tssReadyIds snap) tn)
                TIO.putStrLn ("  domain: " <> tnDomain tn <> " | owner: " <> unAgentId (tnOwner tn) <> " (" <> roleName (tnRole tn) <> ")")
                TIO.putStrLn ("  objective: " <> tnDescription tn)
                if not (Set.null (tnBlockedBy tn))
                  then TIO.putStrLn ("  blocked_by: " <> T.intercalate ", " (map unTaskId (Set.toAscList (tnBlockedBy tn))))
                  else pure ()
                if not (null slots)
                  then do
                    TIO.putStrLn "  required_evidence:"
                    mapM_
                      ( \s ->
                          TIO.putStrLn $
                            "    - " <> esName s <> " : " <> renderEvidenceSlotType (esType s) <> " -> " <> case esStatus s of
                              SlotPending -> "pending"
                              SlotFilled cid -> "filled (" <> cid <> ")"
                              SlotSkipped r -> "skipped (" <> r <> ")"
                      )
                      slots
                  else pure ()
                if not (null notes)
                  then do
                    TIO.putStrLn "  notes:"
                    mapM_ (\n -> TIO.putStrLn ("    - [" <> tnoteAuthor n <> "] " <> tnoteBody n)) notes
                  else pure ()
                if showLin && not (null lin)
                  then TIO.putStrLn ("  causal_lineage: " <> T.intercalate " <- " (map unTaskId lin))
                  else pure ()
      TasksAddIdea title desc dom mParent deps mGrp reqs -> do
        let sp =
              BatchSpec
                { bsTempKey = "idea"
                , bsKind = IdeaTask
                , bsTitle = title
                , bsDescription = desc
                , bsDomain = dom
                , bsGroup = mGrp
                , bsTarget = AssignAutoIdea
                , bsBlockedByExisting = deps
                , bsBlockedByBatch = []
                , bsParentIdea = mParent
                , bsComputeKey = Nothing
                }
        addTaskBatchStore ts [sp] [("idea", reqs)] >>= \case
          Left err -> failErr err
          Right [tid] -> emitTask ts tid
          Right tids -> if toJson opts then printJson tids else TIO.putStrLn ("Added: " <> T.intercalate ", " (map unTaskId tids))
      TasksAddWork title desc dom assignRaw deps mGrp reqs -> do
        let tgt = if T.toLower (T.strip assignRaw) == "self" then AssignSelf else AssignAgent (AgentId assignRaw)
            sp =
              BatchSpec
                { bsTempKey = "work"
                , bsKind = WorkTask
                , bsTitle = title
                , bsDescription = desc
                , bsDomain = dom
                , bsGroup = mGrp
                , bsTarget = tgt
                , bsBlockedByExisting = deps
                , bsBlockedByBatch = []
                , bsParentIdea = Nothing
                , bsComputeKey = Nothing
                }
        addTaskBatchStore ts [sp] [("work", reqs)] >>= \case
          Left err -> failErr err
          Right [tid] -> emitTask ts tid
          Right tids -> if toJson opts then printJson tids else TIO.putStrLn ("Added: " <> T.intercalate ", " (map unTaskId tids))
      TasksStart tid -> startTaskStore ts tid >>= handleNode
      TasksComplete tid mSum -> completeTaskStore ts tid mSum >>= handleNode
      TasksFail tid reason -> failTaskStore ts tid reason >>= handleNode
      TasksCancel tid reason -> cancelTaskStore ts tid reason >>= handleNode
      TasksFillEvidence tid var cid ->
        fillEvidenceSlotStore ts tid var cid >>= \case
          Left err -> failErr err
          Right s -> if toJson opts then printJson s else TIO.putStrLn ("Filled " <> esName s <> " on " <> unTaskId tid <> " -> " <> cid)
      TasksSkipEvidence tid var reason ->
        skipEvidenceSlotStore ts tid var reason >>= \case
          Left err -> failErr err
          Right s -> if toJson opts then printJson s else TIO.putStrLn ("Skipped " <> esName s <> " on " <> unTaskId tid <> " (" <> reason <> ")")
      TasksNote tid author body ->
        addTaskNoteStore ts tid author body >>= \case
          Left err -> failErr err
          Right n -> if toJson opts then printJson n else TIO.putStrLn ("Added note #" <> T.pack (show (tnoteId n)) <> " to " <> unTaskId tid)
      TasksCreateAgent role dom ->
        createWorkAgentStore ts role dom >>= \case
          Left err -> failErr err
          Right aid ->
            if toJson opts
              then printJson (object ["agent_id" .= aid, "role" .= roleName role, "domain" .= dom])
              else TIO.putStrLn ("Created agent " <> unAgentId aid <> " (" <> roleName role <> ", domain=" <> dom <> ")")
      TasksAgents -> do
        dag <- loadTaskDag ts
        let ags = Map.elems (tdAgents dag)
        if toJson opts
          then printJson ags
          else
            mapM_
              ( \ag ->
                  TIO.putStrLn $
                    unAgentId (agId ag)
                      <> " ["
                      <> roleName (agRole ag)
                      <> " | "
                      <> (if agLifecycle ag == IdeaTask then "idea" else "work")
                      <> " | domain="
                      <> agDomain ag
                      <> "] assigned="
                      <> T.pack (show (length (agAssigned ag)))
                      <> " history="
                      <> T.pack (show (length (agHistory ag)))
              )
              ags
      TasksCreateGroup label members mSummary ->
        createTaskGroupStore ts label members mSummary >>= \case
          Left err -> failErr err
          Right gid ->
            if toJson opts
              then printJson (object ["group_id" .= gid, "label" .= label, "members" .= members, "summary_task" .= mSummary])
              else TIO.putStrLn ("Created group " <> unGroupId gid <> " (" <> label <> ")")
  where
    failErr msg = TIO.hPutStrLn stderr ("fisher tasks: " <> msg) >> exitWith (ExitFailure 1)
    emitTask ts tid = do
      dag <- loadTaskDag ts
      case Map.lookup tid (tdTasks dag) of
        Just tn -> handleNode (Right tn)
        Nothing -> failErr ("Task not found after creation: " <> unTaskId tid)
    handleNode = \case
      Left err -> failErr err
      Right tn ->
        if toJson opts
          then printJson tn
          else TIO.putStrLn (renderTaskLine False tn)
