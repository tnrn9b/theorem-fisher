-- | Research Idea Graph & Work DAG HTTP API (@/api/tasks/*@).
--
-- Routes:
--
--   * @GET /api/tasks/graph@: full DAG snapshot (tasks, agents, groups, ready IDs, evidence slots, notes, counts).
--   * @POST /api/tasks/idea@: propose a new Idea hypothesis node.
--   * @POST /api/tasks/work@: create a Work task assigned to @self@ or a specialist agent.
--   * @POST /api/tasks/agents@: create a specialist Work agent (@helper@, @retriever@, @summarizer@).
--   * @POST /api/tasks/<id>/transition@: transition a task (@start@, @complete@, @fail@, @cancel@).
--   * @POST /api/tasks/<id>/evidence@: fill (with @claim_id@) or skip (with @reason@) a required evidence slot.
--   * @POST /api/tasks/<id>/note@: append a shared note to a task.
module Fisher.UI.Api.Tasks
  ( tasksApi
  ) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Network.HTTP.Types
  ( badRequest400
  , created201
  , methodNotAllowed405
  , ok200
  , unprocessableEntity422
  )
import Network.Wai (Request (..))

import Fisher.Role (parseRoleName, roleName)
import Fisher.Task.Dag (BatchSpec (..), TargetAssign (..))
import Fisher.Task.Store
import Fisher.Task.Types
import Fisher.UI.Api.Live (jsonBodyWith, textField)
import Fisher.UI.Response (Api, jsonResponse)

tasksApi :: FilePath -> Api
tasksApi fisherHome r = case pathInfo r of
  ["api", "tasks", "graph"] -> Just <$> handleGraph
  ["api", "tasks", "idea"] -> Just <$> handleAddIdea
  ["api", "tasks", "work"] -> Just <$> handleAddWork
  ["api", "tasks", "agents"] -> Just <$> handleCreateAgent
  ["api", "tasks", tid, "transition"] -> Just <$> handleTransition (TaskId tid)
  ["api", "tasks", tid, "evidence"] -> Just <$> handleEvidence (TaskId tid)
  ["api", "tasks", tid, "note"] -> Just <$> handleNote (TaskId tid)
  _ -> pure Nothing
  where
    dbPath = defaultTasksDbPath fisherHome

    errObj msg = object ["error" .= (msg :: Text)]

    strList k obj = case KM.lookup k obj of
      Just (Array arr) -> [s | String s <- V.toList arr]
      _ -> []

    parseSlots obj = case KM.lookup "required_evidence" obj of
      Just (Array arr) -> mapM parseOne (V.toList arr)
      _ -> Right []
      where
        parseOne (Object o) =
          case (textField "name" o, textField "type" o) of
            (Just nm, Just tyRaw) ->
              (\ty -> EvidenceSlotSpec nm ty (textField "description" o)) <$> parseEvidenceSlotType tyRaw
            _ -> Left "required_evidence entry needs string 'name' and 'type'"
        parseOne _ = Left "required_evidence entry must be a JSON object"

    handleGraph
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = withTaskStore dbPath $ \ts -> jsonResponse ok200 <$> snapshotTaskStore ts

    handleAddIdea
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj ->
              case (textField "title" obj, parseSlots obj) of
                (Nothing, _) -> pure (jsonResponse badRequest400 (errObj "missing 'title'"))
                (_, Left err) -> pure (jsonResponse badRequest400 (errObj err))
                (Just title, Right slots) -> do
                  let sp =
                        BatchSpec
                          { bsTempKey = "idea"
                          , bsKind = IdeaTask
                          , bsTitle = T.strip title
                          , bsDescription = fromMaybe "" (textField "description" obj)
                          , bsDomain = fromMaybe "research" (textField "domain" obj)
                          , bsGroup = GroupId <$> textField "group_id" obj
                          , bsTarget = AssignAutoIdea
                          , bsBlockedByExisting = map TaskId (strList "blocked_by" obj)
                          , bsBlockedByBatch = []
                          , bsParentIdea = TaskId <$> textField "parent_idea" obj
                          , bsComputeKey = Nothing
                          }
                  withTaskStore dbPath $ \ts ->
                    addTaskBatchStore ts [sp] [("idea", slots)] >>= \case
                      Left err -> pure (jsonResponse unprocessableEntity422 (errObj err))
                      Right [tid] -> do
                        dag <- loadTaskDag ts
                        pure (jsonResponse created201 (object ["task_id" .= tid, "task" .= Map.lookup tid (tdTasks dag)]))
                      Right tids -> pure (jsonResponse created201 (object ["task_ids" .= tids]))

    handleAddWork
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj ->
              case (textField "title" obj, parseSlots obj) of
                (Nothing, _) -> pure (jsonResponse badRequest400 (errObj "missing 'title'"))
                (_, Left err) -> pure (jsonResponse badRequest400 (errObj err))
                (Just title, Right slots) -> do
                  let assignRaw = fromMaybe "self" (textField "assigned_to" obj)
                      tgt = if T.toLower (T.strip assignRaw) == "self" then AssignSelf else AssignAgent (AgentId assignRaw)
                      sp =
                        BatchSpec
                          { bsTempKey = "work"
                          , bsKind = WorkTask
                          , bsTitle = T.strip title
                          , bsDescription = fromMaybe "" (textField "description" obj)
                          , bsDomain = fromMaybe "research" (textField "domain" obj)
                          , bsGroup = GroupId <$> textField "group_id" obj
                          , bsTarget = tgt
                          , bsBlockedByExisting = map TaskId (strList "blocked_by" obj)
                          , bsBlockedByBatch = []
                          , bsParentIdea = Nothing
                          , bsComputeKey = Nothing
                          }
                  withTaskStore dbPath $ \ts ->
                    addTaskBatchStore ts [sp] [("work", slots)] >>= \case
                      Left err -> pure (jsonResponse unprocessableEntity422 (errObj err))
                      Right [tid] -> do
                        dag <- loadTaskDag ts
                        pure (jsonResponse created201 (object ["task_id" .= tid, "task" .= Map.lookup tid (tdTasks dag)]))
                      Right tids -> pure (jsonResponse created201 (object ["task_ids" .= tids]))

    handleCreateAgent
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj -> do
              let rRaw = fromMaybe "helper" (textField "role" obj)
                  dom = fromMaybe "research" (textField "domain" obj)
              case parseRoleName (T.toLower (T.strip rRaw)) of
                Nothing -> pure (jsonResponse badRequest400 (errObj ("invalid role: " <> rRaw)))
                Just role ->
                  withTaskStore dbPath $ \ts ->
                    createWorkAgentStore ts role dom >>= \case
                      Left err -> pure (jsonResponse unprocessableEntity422 (errObj err))
                      Right aid ->
                        pure (jsonResponse created201 (object ["agent_id" .= aid, "role" .= roleName role, "domain" .= dom]))

    handleTransition tid
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj ->
              case textField "action" obj of
                Just "start" ->
                  withTaskStore dbPath $ \ts ->
                    startTaskStore ts tid >>= pure . either (jsonResponse unprocessableEntity422 . errObj) (jsonResponse ok200)
                Just "complete" ->
                  withTaskStore dbPath $ \ts ->
                    completeTaskStore ts tid (textField "summary" obj)
                      >>= pure . either (jsonResponse unprocessableEntity422 . errObj) (jsonResponse ok200)
                Just "fail" ->
                  withTaskStore dbPath $ \ts ->
                    failTaskStore ts tid (fromMaybe "failed" (textField "reason" obj))
                      >>= pure . either (jsonResponse unprocessableEntity422 . errObj) (jsonResponse ok200)
                Just "cancel" ->
                  withTaskStore dbPath $ \ts ->
                    cancelTaskStore ts tid (fromMaybe "cancelled" (textField "reason" obj))
                      >>= pure . either (jsonResponse unprocessableEntity422 . errObj) (jsonResponse ok200)
                other ->
                  pure (jsonResponse badRequest400 (errObj ("invalid transition action: " <> fromMaybe "<missing>" other)))

    handleEvidence tid
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj ->
              case textField "name" obj of
                Nothing -> pure (jsonResponse badRequest400 (errObj "missing 'name'"))
                Just varName ->
                  case (textField "claim_id" obj, textField "skip_reason" obj) of
                    (Just cid, _) ->
                      withTaskStore dbPath $ \ts ->
                        fillEvidenceSlotStore ts tid varName cid
                          >>= pure . either (jsonResponse unprocessableEntity422 . errObj) (jsonResponse ok200)
                    (_, Just reason) ->
                      withTaskStore dbPath $ \ts ->
                        skipEvidenceSlotStore ts tid varName reason
                          >>= pure . either (jsonResponse unprocessableEntity422 . errObj) (jsonResponse ok200)
                    _ -> pure (jsonResponse badRequest400 (errObj "provide either 'claim_id' or 'skip_reason'"))

    handleNote tid
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj ->
              case textField "body" obj of
                Nothing -> pure (jsonResponse badRequest400 (errObj "missing 'body'"))
                Just body ->
                  withTaskStore dbPath $ \ts ->
                    addTaskNoteStore ts tid (fromMaybe "user" (textField "author" obj)) body
                      >>= pure . either (jsonResponse unprocessableEntity422 . errObj) (jsonResponse created201)
