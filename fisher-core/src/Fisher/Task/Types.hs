-- | Core typed Tasking data model for Idea/Work DAGs, agents, and groups.
module Fisher.Task.Types
  ( TaskId (..)
  , AgentId (..)
  , GroupId (..)
  , coordinatorAgentId
  , TaskKind (..)
  , TaskStatus (..)
  , isTerminal
  , AgentState (..)
  , AgentRecord (..)
  , TaskNode (..)
  , TaskGroup (..)
  , TaskDag (..)
  , emptyDag
  ) where

import Data.Aeson (FromJSON (..), FromJSONKey (..), ToJSON (..), ToJSONKey (..), (.:), (.:?), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Role (Role (..), parseRoleName, roleName)

newtype TaskId = TaskId {unTaskId :: Text}
  deriving (Eq, Ord, Show)

instance ToJSON TaskId where
  toJSON = A.String . unTaskId
  toEncoding = toEncoding . unTaskId

instance FromJSON TaskId where
  parseJSON = A.withText "TaskId" (pure . TaskId)

instance ToJSONKey TaskId where
  toJSONKey = AT.toJSONKeyText unTaskId

instance FromJSONKey TaskId where
  fromJSONKey = AT.FromJSONKeyText TaskId

newtype AgentId = AgentId {unAgentId :: Text}
  deriving (Eq, Ord, Show)

instance ToJSON AgentId where
  toJSON = A.String . unAgentId
  toEncoding = toEncoding . unAgentId

instance FromJSON AgentId where
  parseJSON = A.withText "AgentId" (pure . AgentId)

instance ToJSONKey AgentId where
  toJSONKey = AT.toJSONKeyText unAgentId

instance FromJSONKey AgentId where
  fromJSONKey = AT.FromJSONKeyText AgentId

newtype GroupId = GroupId {unGroupId :: Text}
  deriving (Eq, Ord, Show)

instance ToJSON GroupId where
  toJSON = A.String . unGroupId
  toEncoding = toEncoding . unGroupId

instance FromJSON GroupId where
  parseJSON = A.withText "GroupId" (pure . GroupId)

instance ToJSONKey GroupId where
  toJSONKey = AT.toJSONKeyText unGroupId

instance FromJSONKey GroupId where
  fromJSONKey = AT.FromJSONKeyText GroupId

-- | Reserved agent identifier for the coordinator itself.
coordinatorAgentId :: AgentId
coordinatorAgentId = AgentId "self"

data TaskKind = IdeaTask | WorkTask
  deriving (Eq, Ord, Show, Enum, Bounded)

renderTaskKind :: TaskKind -> Text
renderTaskKind = \case
  IdeaTask -> "idea"
  WorkTask -> "work"

parseTaskKind :: Text -> AT.Parser TaskKind
parseTaskKind = \case
  "idea" -> pure IdeaTask
  "work" -> pure WorkTask
  other -> fail ("unknown TaskKind " <> T.unpack other)

instance ToJSON TaskKind where
  toJSON = A.String . renderTaskKind
  toEncoding = toEncoding . renderTaskKind

instance FromJSON TaskKind where
  parseJSON = A.withText "TaskKind" parseTaskKind

data TaskStatus
  = THeld -- Created inside batch before blocked_by edges are wired; never runnable
  | TPending -- Wired and delegated; runnable once all blocked_by are TCompleted
  | TInProgress
  | TCompleted
  | TFailed Text
  | TCancelled Text
  deriving (Eq, Show)

instance ToJSON TaskStatus where
  toJSON = \case
    THeld -> A.object ["tag" .= ("held" :: Text)]
    TPending -> A.object ["tag" .= ("pending" :: Text)]
    TInProgress -> A.object ["tag" .= ("in_progress" :: Text)]
    TCompleted -> A.object ["tag" .= ("completed" :: Text)]
    TFailed reason -> A.object ["tag" .= ("failed" :: Text), "reason" .= reason]
    TCancelled reason -> A.object ["tag" .= ("cancelled" :: Text), "reason" .= reason]
  toEncoding = \case
    THeld -> A.pairs ("tag" .= ("held" :: Text))
    TPending -> A.pairs ("tag" .= ("pending" :: Text))
    TInProgress -> A.pairs ("tag" .= ("in_progress" :: Text))
    TCompleted -> A.pairs ("tag" .= ("completed" :: Text))
    TFailed reason -> A.pairs ("tag" .= ("failed" :: Text) <> "reason" .= reason)
    TCancelled reason -> A.pairs ("tag" .= ("cancelled" :: Text) <> "reason" .= reason)

instance FromJSON TaskStatus where
  parseJSON = A.withObject "TaskStatus" $ \o ->
    (o .: "tag" :: AT.Parser Text) >>= \case
      "held" -> pure THeld
      "pending" -> pure TPending
      "in_progress" -> pure TInProgress
      "completed" -> pure TCompleted
      "failed" -> TFailed <$> o .: "reason"
      "cancelled" -> TCancelled <$> o .: "reason"
      other -> fail ("unknown TaskStatus " <> T.unpack other)

-- | Whether a 'TaskStatus' is terminal ('TCompleted', 'TFailed', or 'TCancelled').
isTerminal :: TaskStatus -> Bool
isTerminal = \case
  TCompleted -> True
  TFailed _ -> True
  TCancelled _ -> True
  _ -> False

data AgentState
  = AgIdle
  | AgRunning
  | AgPausedByUser
  | AgPendingConfirmation
  | AgIdleWithoutReply
  | AgTerminal -- Idea agent after its 1:1 IdeaTask ends: Q&A only, refuses new tasks
  deriving (Eq, Ord, Show, Enum, Bounded)

renderAgentState :: AgentState -> Text
renderAgentState = \case
  AgIdle -> "idle"
  AgRunning -> "running"
  AgPausedByUser -> "paused_by_user"
  AgPendingConfirmation -> "pending_confirmation"
  AgIdleWithoutReply -> "idle_without_reply"
  AgTerminal -> "terminal"

parseAgentState :: Text -> AT.Parser AgentState
parseAgentState = \case
  "idle" -> pure AgIdle
  "running" -> pure AgRunning
  "paused_by_user" -> pure AgPausedByUser
  "pending_confirmation" -> pure AgPendingConfirmation
  "idle_without_reply" -> pure AgIdleWithoutReply
  "terminal" -> pure AgTerminal
  other -> fail ("unknown AgentState " <> T.unpack other)

instance ToJSON AgentState where
  toJSON = A.String . renderAgentState
  toEncoding = toEncoding . renderAgentState

instance FromJSON AgentState where
  parseJSON = A.withText "AgentState" parseAgentState

parseRoleJson :: Text -> AT.Parser Role
parseRoleJson t =
  maybe (fail ("unknown role " <> T.unpack t)) pure (parseRoleName t)

data AgentRecord = AgentRecord
  { agId :: AgentId
  , agRole :: Role
  , agLifecycle :: TaskKind -- IdeaTask (ephemeral 1:1 Worker) | WorkTask (reusable Helper/Retriever/Summarizer)
  , agDomain :: Text -- Domain tag checked by max_hops=0 reuse rule
  , agState :: AgentState
  , agAssigned :: [TaskId] -- Currently assigned non-terminal tasks
  , agHistory :: [TaskId] -- Completed/failed/cancelled task IDs, newest first
  , agSeq :: Int -- Monotonic activity sequence ID (latest_seq), starts at 0
  , agFollowUpSent :: Int -- Follow-up nudges sent since last reply (reset to 0 on reply/activity)
  }
  deriving (Eq, Show)

instance ToJSON AgentRecord where
  toJSON ag =
    A.object
      [ "id" .= agId ag
      , "role" .= roleName (agRole ag)
      , "lifecycle" .= agLifecycle ag
      , "domain" .= agDomain ag
      , "state" .= agState ag
      , "assigned" .= agAssigned ag
      , "history" .= agHistory ag
      , "seq" .= agSeq ag
      , "follow_up_sent" .= agFollowUpSent ag
      ]
  toEncoding ag =
    A.pairs
      ( "id" .= agId ag
          <> "role" .= roleName (agRole ag)
          <> "lifecycle" .= agLifecycle ag
          <> "domain" .= agDomain ag
          <> "state" .= agState ag
          <> "assigned" .= agAssigned ag
          <> "history" .= agHistory ag
          <> "seq" .= agSeq ag
          <> "follow_up_sent" .= agFollowUpSent ag
      )

instance FromJSON AgentRecord where
  parseJSON = A.withObject "AgentRecord" $ \o -> do
    rTxt <- o .: "role"
    role <- parseRoleJson rTxt
    AgentRecord
      <$> o .: "id"
      <*> pure role
      <*> o .: "lifecycle"
      <*> o .: "domain"
      <*> o .: "state"
      <*> o .: "assigned"
      <*> o .: "history"
      <*> o .: "seq"
      <*> o .: "follow_up_sent"

data TaskNode = TaskNode
  { tnId :: TaskId
  , tnKind :: TaskKind
  , tnTitle :: Text
  , tnDescription :: Text
  , tnDomain :: Text
  , tnGroup :: Maybe GroupId
  , tnOwner :: AgentId
  , tnRole :: Role
  , tnStatus :: TaskStatus
  , tnBlockedBy :: Set TaskId -- Preserved past completion for causal lineage
  , tnParentIdea :: Maybe TaskId -- For child IdeaTasks proposed as follow-ups
  , tnReplacedBy :: Maybe TaskId -- Set when replaced via replaceActiveTask
  , tnCreatedAt :: Double
  , tnUpdatedAt :: Double
  , tnSummary :: Maybe Text -- Compact runtime-recorded outcome summary
  , tnComputeKey :: Maybe Text -- Optional shared compute/workspace key
  }
  deriving (Eq, Show)

instance ToJSON TaskNode where
  toJSON tn =
    A.object $
      [ "id" .= tnId tn
      , "kind" .= tnKind tn
      , "title" .= tnTitle tn
      , "description" .= tnDescription tn
      , "domain" .= tnDomain tn
      , "group" .= tnGroup tn
      , "owner" .= tnOwner tn
      , "role" .= roleName (tnRole tn)
      , "status" .= tnStatus tn
      , "blocked_by" .= tnBlockedBy tn
      , "parent_idea" .= tnParentIdea tn
      , "replaced_by" .= tnReplacedBy tn
      , "created_at" .= tnCreatedAt tn
      , "updated_at" .= tnUpdatedAt tn
      , "summary" .= tnSummary tn
      ]
        <> maybe [] (\k -> ["compute_key" .= k]) (tnComputeKey tn)
  toEncoding tn =
    A.pairs
      ( "id" .= tnId tn
          <> "kind" .= tnKind tn
          <> "title" .= tnTitle tn
          <> "description" .= tnDescription tn
          <> "domain" .= tnDomain tn
          <> "group" .= tnGroup tn
          <> "owner" .= tnOwner tn
          <> "role" .= roleName (tnRole tn)
          <> "status" .= tnStatus tn
          <> "blocked_by" .= tnBlockedBy tn
          <> "parent_idea" .= tnParentIdea tn
          <> "replaced_by" .= tnReplacedBy tn
          <> "created_at" .= tnCreatedAt tn
          <> "updated_at" .= tnUpdatedAt tn
          <> "summary" .= tnSummary tn
          <> maybe mempty ("compute_key" .=) (tnComputeKey tn)
      )

instance FromJSON TaskNode where
  parseJSON = A.withObject "TaskNode" $ \o -> do
    rTxt <- o .: "role"
    role <- parseRoleJson rTxt
    TaskNode
      <$> o .: "id"
      <*> o .: "kind"
      <*> o .: "title"
      <*> o .: "description"
      <*> o .: "domain"
      <*> o .:? "group"
      <*> o .: "owner"
      <*> pure role
      <*> o .: "status"
      <*> o .: "blocked_by"
      <*> o .:? "parent_idea"
      <*> o .:? "replaced_by"
      <*> o .: "created_at"
      <*> o .: "updated_at"
      <*> o .:? "summary"
      <*> o .:? "compute_key"

data TaskGroup = TaskGroup
  { tgId :: GroupId
  , tgLabel :: Text -- Visual grouping label only; never affects execution order
  , tgMembers :: [TaskId]
  , tgSummaryTask :: Maybe TaskId -- Optional WorkTask summarizing the group for downstream stages
  }
  deriving (Eq, Show)

instance ToJSON TaskGroup where
  toJSON tg =
    A.object
      [ "id" .= tgId tg
      , "label" .= tgLabel tg
      , "members" .= tgMembers tg
      , "summary_task" .= tgSummaryTask tg
      ]
  toEncoding tg =
    A.pairs
      ( "id" .= tgId tg
          <> "label" .= tgLabel tg
          <> "members" .= tgMembers tg
          <> "summary_task" .= tgSummaryTask tg
      )

instance FromJSON TaskGroup where
  parseJSON = A.withObject "TaskGroup" $ \o ->
    TaskGroup
      <$> o .: "id"
      <*> o .: "label"
      <*> o .: "members"
      <*> o .:? "summary_task"

data TaskDag = TaskDag
  { tdTasks :: Map TaskId TaskNode
  , tdAgents :: Map AgentId AgentRecord
  , tdGroups :: Map GroupId TaskGroup
  , tdNextTask :: Int -- starts at 1 ("T-1", "T-2", ...)
  , tdNextAgent :: Int -- starts at 1
  , tdNextGroup :: Int -- starts at 1 ("G-1", ...)
  }
  deriving (Eq, Show)

instance ToJSON TaskDag where
  toJSON td =
    A.object
      [ "tasks" .= tdTasks td
      , "agents" .= tdAgents td
      , "groups" .= tdGroups td
      , "next_task" .= tdNextTask td
      , "next_agent" .= tdNextAgent td
      , "next_group" .= tdNextGroup td
      ]
  toEncoding td =
    A.pairs
      ( "tasks" .= tdTasks td
          <> "agents" .= tdAgents td
          <> "groups" .= tdGroups td
          <> "next_task" .= tdNextTask td
          <> "next_agent" .= tdNextAgent td
          <> "next_group" .= tdNextGroup td
      )

instance FromJSON TaskDag where
  parseJSON = A.withObject "TaskDag" $ \o ->
    TaskDag
      <$> o .: "tasks"
      <*> o .: "agents"
      <*> o .: "groups"
      <*> o .: "next_task"
      <*> o .: "next_agent"
      <*> o .: "next_group"

-- | Empty DAG pre-populated with the reserved coordinator agent @"self"@.
emptyDag :: TaskDag
emptyDag =
  TaskDag
    { tdTasks = Map.empty
    , tdAgents =
        Map.singleton
          coordinatorAgentId
          AgentRecord
            { agId = coordinatorAgentId
            , agRole = Coordinator
            , agLifecycle = WorkTask
            , agDomain = "coordination"
            , agState = AgIdle
            , agAssigned = []
            , agHistory = []
            , agSeq = 0
            , agFollowUpSent = 0
            }
    , tdGroups = Map.empty
    , tdNextTask = 1
    , tdNextAgent = 1
    , tdNextGroup = 1
    }
