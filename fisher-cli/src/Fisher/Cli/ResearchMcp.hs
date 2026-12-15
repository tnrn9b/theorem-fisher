-- | @fisher research-mcp@: stdio JSON-RPC 2.0 MCP server exposing Theorem
-- Fisher's provenance-locked Knowledge Graph, forensic formal-proof claim
-- minting, and Idea Graph / Work DAG orchestration tools to Claude Code,
-- Antigravity, OpenCode, Codex, and native Fisher.
module Fisher.Cli.ResearchMcp
  ( ResearchMcpOpts (..)
  , researchMcpOptsParser
  , researchMcpTools
  , handleResearchMcpMessage
  , serveResearchMcp
  , researchMcpMain
  ) where

import Control.Exception (SomeException, try)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, fromJSON, object, toJSON, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Options.Applicative (Parser, help, long, metavar, optional, strOption)
import System.Directory (doesDirectoryExist, doesFileExist, getCurrentDirectory, listDirectory)
import System.FilePath (isRelative, takeBaseName, takeDirectory, takeFileName, (</>))
import System.IO (BufferMode (..), Handle, hIsEOF, hSetBinaryMode, hSetBuffering, stdin, stdout)

import Fisher.Knowledge
import Fisher.Paths (ensureFisherHome)
import Fisher.Role (parseRoleName, roleName)
import Fisher.Search.Forensics
  ( ForensicsGraph (..)
  , ForensicsNode (..)
  , TrustCone (..)
  , analyzePath
  , computeTrustCone
  , resolveNodeId
  )
import Fisher.Task.Dag (BatchSpec (..), TargetAssign (..), causalLineage)
import Fisher.Task.Guardrail
  ( GuardrailCheck (..)
  , GuardrailConfig (..)
  , GuardrailVerdict (..)
  , defaultGuardrailConfig
  , evaluateExitGuardrails
  , mkSkipReason
  , srText
  )
import Fisher.Task.Store
import Fisher.Task.Types

data ResearchMcpOpts = ResearchMcpOpts
  { rmoDbPath :: !(Maybe FilePath)
  , rmoTasksDbPath :: !(Maybe FilePath)
  , rmoWorkspace :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

researchMcpOptsParser :: Parser ResearchMcpOpts
researchMcpOptsParser =
  ResearchMcpOpts
    <$> optional (strOption (long "db" <> metavar "PATH" <> help "Knowledge Graph SQLite DB path (default: <FISHER_HOME>/knowledge.sqlite)"))
    <*> optional (strOption (long "tasks-db" <> metavar "PATH" <> help "Tasks SQLite DB path (default: <FISHER_HOME>/tasks.sqlite)"))
    <*> optional (strOption (long "workspace" <> metavar "DIR" <> help "Workspace root for file verification (default: current directory)"))

negotiateVersion :: Maybe Text -> Text
negotiateVersion = \case
  Just v | v `elem` ["2024-11-05", "2025-03-26", "2025-06-18", "2025-11-25"] -> v
  _ -> "2025-11-25"

researchMcpTools :: [Value]
researchMcpTools =
  [ toolDef
      "get_claims"
      "Query claims from the workspace Knowledge Graph. Pass either natural-language `query` (relevance-ranked) OR exact structural filters (`claim_ids`, `knowledge_type`, `task_id`, `session_id`, `content_pattern`, `minimum_recall_priority`, `degree`). Never combine `query` with structural filters."
      ( object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "query" .= object ["type" .= ("string" :: Text), "description" .= ("Natural-language search query (mutually exclusive with filters)" :: Text)]
                , "claim_ids" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "knowledge_type" .= object ["type" .= ("string" :: Text), "enum" .= (["evidence", "finding", "figure", "live_data", "formal_proof"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                , "session_id" .= object ["type" .= ("string" :: Text)]
                , "content_pattern" .= object ["type" .= ("string" :: Text)]
                , "minimum_recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "degree" .= object ["type" .= ("integer" :: Text), "description" .= ("DAG expansion hops: 0, 1, or -1 for full provenance cone" :: Text)]
                ]
          ]
      )
  , toolDef
      "capture_file_evidence"
      "Capture one or more exact verbatim spans from workspace text files as a verified `evidence` claim. Rejects any quote not appearing verbatim and uniquely in the file."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["title", "sources"] :: [Text])
          , "properties"
              .= object
                [ "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                , "sources"
                    .= object
                      [ "type" .= ("array" :: Text)
                      , "minItems" .= (1 :: Int)
                      , "items"
                          .= object
                            [ "type" .= ("object" :: Text)
                            , "required" .= (["file_path", "content"] :: [Text])
                            , "properties"
                                .= object
                                  [ "file_path" .= object ["type" .= ("string" :: Text)]
                                  , "content" .= object ["type" .= ("string" :: Text)]
                                  , "page" .= object ["type" .= ("integer" :: Text)]
                                  ]
                            ]
                      ]
                ]
          ]
      )
  , toolDef
      "capture_figure_file"
      "Capture a workspace image/SVG figure file as a `figure` claim. Pass `claim_id` to revise an existing figure claim in place while keeping its revision history and `[[figure:C-...]]` citations."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["title", "file_path"] :: [Text])
          , "properties"
              .= object
                [ "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "file_path" .= object ["type" .= ("string" :: Text)]
                , "description" .= object ["type" .= ("string" :: Text)]
                , "claim_id" .= object ["type" .= ("string" :: Text)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "capture_formal_proof"
      "Run Theorem Fisher's static Lean 4 proof forensics on `path` for `--target` `declaration` and mint a verified `formal_proof` claim recording file SHA-256, transitive axioms, sorries, and integrity flags."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["path", "declaration"] :: [Text])
          , "properties"
              .= object
                [ "path" .= object ["type" .= ("string" :: Text), "description" .= ("Lean 4 file or Lake project path" :: Text)]
                , "declaration" .= object ["type" .= ("string" :: Text), "description" .= ("Target theorem/declaration name" :: Text)]
                , "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "add_finding"
      "Add a synthesized `finding` claim backed by >=2 distinct existing claim IDs, or 1 canonical `live_data`/`formal_proof` claim ID. State what the evidence implies, not just raw values."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["title", "content", "sources"] :: [Text])
          , "properties"
              .= object
                [ "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "content" .= object ["type" .= ("string" :: Text)]
                , "sources" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)], "description" .= ("Backing claim IDs (e.g. ['C-...'])" :: Text)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "update_finding"
      "Revise an existing finding's text/title/priority, append additional backing sources (existing sources are never removed), or link non-causal `add_related_ids`."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["claim_id"] :: [Text])
          , "properties"
              .= object
                [ "claim_id" .= object ["type" .= ("string" :: Text)]
                , "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "content" .= object ["type" .= ("string" :: Text)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "add_sources" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "add_related_ids" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                ]
          ]
      )
  , toolDef
      "delete_finding"
      "Delete a finding from the Knowledge Graph. Fails if other findings depend on it unless `force: true`."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["claim_id"] :: [Text])
          , "properties"
              .= object
                [ "claim_id" .= object ["type" .= ("string" :: Text)]
                , "force" .= object ["type" .= ("boolean" :: Text)]
                ]
          ]
      )
  , toolDef
      "get_tasks"
      "Inspect the workspace Idea Graph and Work DAG. Returns tasks, ready IDs, required evidence slots, notes, and optional causal lineage."
      ( object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "task_id" .= object ["type" .= ("string" :: Text)]
                , "kind" .= object ["type" .= ("string" :: Text), "enum" .= (["idea", "work"] :: [Text])]
                , "assigned_to" .= object ["type" .= ("string" :: Text)]
                , "ready_only" .= object ["type" .= ("boolean" :: Text)]
                , "include_lineage" .= object ["type" .= ("boolean" :: Text)]
                ]
          ]
      )
  , toolDef
      "add_tasks"
      "Atomically add one or more Idea (`kind='idea'`, auto-spawns dedicated agent, may depend only on ideas) or Work (`kind='work'`, requires `assigned_to='self'` or existing agent ID) tasks to the workspace DAG."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["tasks"] :: [Text])
          , "properties"
              .= object
                [ "tasks"
                    .= object
                      [ "type" .= ("array" :: Text)
                      , "minItems" .= (1 :: Int)
                      , "items"
                          .= object
                            [ "type" .= ("object" :: Text)
                            , "required" .= (["kind", "title", "objective"] :: [Text])
                            , "properties"
                                .= object
                                  [ "temp_key" .= object ["type" .= ("string" :: Text)]
                                  , "kind" .= object ["type" .= ("string" :: Text), "enum" .= (["idea", "work"] :: [Text])]
                                  , "title" .= object ["type" .= ("string" :: Text)]
                                  , "objective" .= object ["type" .= ("string" :: Text)]
                                  , "domain" .= object ["type" .= ("string" :: Text)]
                                  , "assigned_to" .= object ["type" .= ("string" :: Text)]
                                  , "blocked_by" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                                  , "blocked_by_batch" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                                  , "parent_idea" .= object ["type" .= ("string" :: Text)]
                                  , "group_id" .= object ["type" .= ("string" :: Text)]
                                  , "required_evidence"
                                      .= object
                                        [ "type" .= ("array" :: Text)
                                        , "items"
                                            .= object
                                              [ "type" .= ("object" :: Text)
                                              , "required" .= (["name", "type"] :: [Text])
                                              , "properties"
                                                  .= object
                                                    [ "name" .= object ["type" .= ("string" :: Text)]
                                                    , "type" .= object ["type" .= ("string" :: Text)]
                                                    , "description" .= object ["type" .= ("string" :: Text)]
                                                    ]
                                              ]
                                        ]
                                  ]
                            ]
                      ]
                ]
          ]
      )
  , toolDef
      "update_task"
      "Transition a task's status (`in_progress`, `completed`, `failed`, `cancelled`), attach shared `notes`, fill required evidence with a Knowledge Graph `claim_id`, or explicitly skip evidence variables with reasons."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["task_id"] :: [Text])
          , "properties"
              .= object
                [ "task_id" .= object ["type" .= ("string" :: Text)]
                , "new_status" .= object ["type" .= ("string" :: Text), "enum" .= (["in_progress", "completed", "failed", "cancelled"] :: [Text])]
                , "result_summary" .= object ["type" .= ("string" :: Text)]
                , "reason" .= object ["type" .= ("string" :: Text)]
                , "notes" .= object ["type" .= ("string" :: Text)]
                , "fill_evidence"
                    .= object
                      [ "type" .= ("array" :: Text)
                      , "items"
                          .= object
                            [ "type" .= ("object" :: Text)
                            , "required" .= (["name", "claim_id"] :: [Text])
                            , "properties"
                                .= object
                                  [ "name" .= object ["type" .= ("string" :: Text)]
                                  , "claim_id" .= object ["type" .= ("string" :: Text)]
                                  ]
                            ]
                      ]
                , "skip_variables"
                    .= object
                      [ "type" .= ("array" :: Text)
                      , "items"
                          .= object
                            [ "type" .= ("object" :: Text)
                            , "required" .= (["name", "reason"] :: [Text])
                            , "properties"
                                .= object
                                  [ "name" .= object ["type" .= ("string" :: Text)]
                                  , "reason" .= object ["type" .= ("string" :: Text)]
                                  ]
                            ]
                      ]
                ]
          ]
      )
  , toolDef
      "edit_planned_tasks"
      "Revise a planned/pending task's title, objective, dependencies (`add_blocked_by`/`remove_blocked_by`), or required evidence slots."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["task_id"] :: [Text])
          , "properties"
              .= object
                [ "task_id" .= object ["type" .= ("string" :: Text)]
                , "new_title" .= object ["type" .= ("string" :: Text)]
                , "new_objective" .= object ["type" .= ("string" :: Text)]
                , "add_blocked_by" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "remove_blocked_by" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "remove_required_evidence" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                ]
          ]
      )
  , toolDef
      "create_agent"
      "Create a reusable specialist Work agent (`helper`, `retriever`, or `summarizer`) scoped to a research domain."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["role", "domain"] :: [Text])
          , "properties"
              .= object
                [ "role" .= object ["type" .= ("string" :: Text), "enum" .= (["helper", "retriever", "summarizer"] :: [Text])]
                , "domain" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "get_agents"
      "List all workspace agents (coordinator, idea workers, and specialist work agents) with their roles, states, assigned tasks, and history."
      (object ["type" .= ("object" :: Text), "properties" .= object []])
  , toolDef
      "update_task_group"
      "Create a visual task group folder clustering related tasks (such as a proof-strategy sweep or ablation group) without changing dependency edges."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["label", "member_ids"] :: [Text])
          , "properties"
              .= object
                [ "label" .= object ["type" .= ("string" :: Text)]
                , "member_ids" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "summary_task_id" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "read_table"
      "Read a shared canonical comparison table and its current rows (or list all tables if `table_name` is omitted)."
      ( object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "table_name" .= object ["type" .= ("string" :: Text), "description" .= ("Table name or claim ID; omit to list all canonical tables" :: Text)]
                ]
          ]
      )
  , toolDef
      "define_table_metric"
      "Define or revise a versioned MetricSpec or constrained ObjectiveSpec over a canonical comparison table. Never accepts observation values; enforces optimistic concurrency via `expected_revision`."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["spec"] :: [Text])
          , "properties"
              .= object
                [ "definition_id" .= object ["type" .= ("string" :: Text)]
                , "expected_revision" .= object ["type" .= ("integer" :: Text)]
                , "spec" .= object ["type" .= ("object" :: Text), "description" .= ("MetricSpec (table_name, name, value_column, population_label, unit, preference, ...) or ObjectiveSpec (name, primary, constraints)" :: Text)]
                ]
          ]
      )
  , toolDef
      "evaluate_leaderboard"
      "Evaluate a versioned metric (`M-...`) or constrained objective (`O-...`) over its canonical table, ranking unambiguous tasks and flagging ambiguous or constraint-violating tasks."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["definition_id"] :: [Text])
          , "properties"
              .= object
                [ "definition_id" .= object ["type" .= ("string" :: Text), "description" .= ("Metric ID (M-...) or Objective ID (O-...)" :: Text)]
                , "revision" .= object ["type" .= ("integer" :: Text)]
                ]
          ]
      )
  , toolDef
      "check_guardrails"
      "Evaluate turn-end agent guardrails (unfinished assigned tasks, unfilled required evidence slots, unmet leaderboard goals with no live work remaining, and unskippable verified formal goals). Pass optional `skip_reason` (>= 8 chars) to evaluate with an explicit auditable skip."
      ( object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "agent_id" .= object ["type" .= ("string" :: Text), "description" .= ("Agent ID to check (default: 'self')" :: Text)]
                , "strict" .= object ["type" .= ("boolean" :: Text)]
                , "objective_id" .= object ["type" .= ("string" :: Text), "description" .= ("Optional metric/objective ID whose goal_met state enforces tabular_threshold" :: Text)]
                , "target_goals" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)], "description" .= ("Unskippable target theorem/goal names that must have a verified formal_proof claim" :: Text)]
                , "skip_reason" .= object ["type" .= ("string" :: Text), "description" .= ("Optional explicit skip justification (>= 8 chars) for skippable guardrails" :: Text)]
                ]
          ]
      )
  , toolDef
      "skip_agent_guardrails"
      "Validate and record an explicit, auditable skip justification (>= 8 chars) for skippable turn-end guardrails (`incomplete_todos`, `explicit_task_completion`, `tabular_threshold`). Unskippable goal checks can never be skipped."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["guardrail_ids", "reason"] :: [Text])
          , "properties"
              .= object
                [ "guardrail_ids" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "reason" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "create_live_data"
      "Ingest local W&B run directories (`wandb-history.jsonl`) or generic JSONL metric logs (`metrics.jsonl` or a `.jsonl` file) into a shared canonical `live_data` comparison table in the Knowledge Graph."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["path", "table_name"] :: [Text])
          , "properties"
              .= object
                [ "path" .= object ["type" .= ("string" :: Text), "description" .= ("Path to a JSONL file or directory containing wandb-history.jsonl / metrics.jsonl runs" :: Text)]
                , "table_name" .= object ["type" .= ("string" :: Text), "description" .= ("Target canonical comparison table name" :: Text)]
                , "run_ids" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)], "description" .= ("Optional filter restricting ingestion to these run IDs" :: Text)]
                , "metrics" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)], "description" .= ("Optional filter restricting ingested scalar metric columns" :: Text)]
                ]
          ]
      )
  ]
  where
    toolDef name desc schema =
      object
        [ "name" .= (name :: Text)
        , "description" .= (desc :: Text)
        , "inputSchema" .= schema
        ]

-- | Handle a single decoded JSON-RPC 2.0 request against @KnowledgeStore@ and
-- @TaskStore@. Returns @Nothing@ for notifications that expect no reply.
handleResearchMcpMessage :: KnowledgeStore -> TaskStore -> Value -> IO (Maybe Value)
handleResearchMcpMessage ks ts (Object msg) =
  case (KM.lookup "id" msg, KM.lookup "method" msg) of
    (Just rid, Just (String method)) -> do
      let params = case KM.lookup "params" msg of
            Just (Object o) -> o
            _ -> KM.empty
      resp <- case method of
        "initialize" ->
          let offered = case KM.lookup "protocolVersion" params of
                Just (String v) -> Just v
                _ -> Nothing
           in pure $
                okResp
                  rid
                  ( object
                      [ "protocolVersion" .= negotiateVersion offered
                      , "capabilities" .= object ["tools" .= object []]
                      , "serverInfo" .= object ["name" .= ("fisher-research" :: Text), "version" .= ("0.2.0" :: Text)]
                      , "instructions" .= ("Theorem Fisher research framework MCP server: provenance-locked Knowledge Graph (C-<hex> claims, verbatim file evidence, formal proof trust cones, findings) and Idea Graph / Work DAG orchestration." :: Text)
                      ]
                  )
        "ping" -> pure (okResp rid (object []))
        "tools/list" -> pure (okResp rid (object ["tools" .= researchMcpTools]))
        "prompts/list" -> pure (okResp rid (object ["prompts" .= ([] :: [Value])]))
        "resources/list" -> pure (okResp rid (object ["resources" .= ([] :: [Value])]))
        "resources/templates/list" -> pure (okResp rid (object ["resourceTemplates" .= ([] :: [Value])]))
        "tools/call" -> do
          let tName = getStr "name" params
              tArgs = case KM.lookup "arguments" params of
                Just (Object o) -> o
                _ -> KM.empty
          res <- dispatchTool ks ts tName tArgs
          pure (okResp rid res)
        other ->
          pure $
            object
              [ "jsonrpc" .= ("2.0" :: Text)
              , "id" .= rid
              , "error" .= object ["code" .= (-32601 :: Int), "message" .= ("Method not found" :: Text), "data" .= other]
              ]
      pure (Just resp)
    _ -> pure Nothing
handleResearchMcpMessage _ _ _ = pure Nothing

okResp :: Value -> Value -> Value
okResp rid r = object ["jsonrpc" .= ("2.0" :: Text), "id" .= rid, "result" .= r]

toolOk :: Value -> Value
toolOk payload =
  object
    [ "content" .= [object ["type" .= ("text" :: Text), "text" .= TE.decodeUtf8 (BL.toStrict (encode payload))]]
    , "isError" .= False
    ]

toolErr :: Text -> Value
toolErr msg =
  object
    [ "content" .= [object ["type" .= ("text" :: Text), "text" .= msg]]
    , "isError" .= True
    ]

getStr :: KM.Key -> KM.KeyMap Value -> Text
getStr k o = case KM.lookup k o of
  Just (String s) -> s
  _ -> ""

getMaybeStr :: KM.Key -> KM.KeyMap Value -> Maybe Text
getMaybeStr k o = case KM.lookup k o of
  Just (String s) | not (T.null (T.strip s)) -> Just s
  _ -> Nothing

getStrList :: KM.Key -> KM.KeyMap Value -> [Text]
getStrList k o = case KM.lookup k o of
  Just (Array arr) -> [s | String s <- V.toList arr]
  _ -> []

getInt :: KM.Key -> Int -> KM.KeyMap Value -> Int
getInt k defVal o = case KM.lookup k o of
  Just (Number n) -> round n
  _ -> defVal

getBool :: KM.Key -> Bool -> KM.KeyMap Value -> Bool
getBool k defVal o = case KM.lookup k o of
  Just (Bool b) -> b
  _ -> defVal

parsePrioArg :: RecallPriority -> KM.KeyMap Value -> Either Text RecallPriority
parsePrioArg defP o = case getMaybeStr "recall_priority" o of
  Nothing -> Right defP
  Just p -> parseRecallPriority p

dispatchTool :: KnowledgeStore -> TaskStore -> Text -> KM.KeyMap Value -> IO Value
dispatchTool ks ts name args = case name of
  "get_claims" -> do
    let eKind = maybe (Right Nothing) (fmap Just . parseKnowledgeType) (getMaybeStr "knowledge_type" args)
        ePrio = maybe (Right Nothing) (fmap Just . parseRecallPriority) (getMaybeStr "minimum_recall_priority" args)
        mIds = case KM.lookup "claim_ids" args of
          Just (Array arr) -> Just [ClaimId s | String s <- V.toList arr]
          _ -> Nothing
    case (eKind, ePrio) of
      (Left e, _) -> pure (toolErr e)
      (_, Left e) -> pure (toolErr e)
      (Right mk, Right mp) -> do
        let q =
              ClaimQuery
                { cqQuery = getMaybeStr "query" args
                , cqClaimIds = mIds
                , cqKind = mk
                , cqTaskId = getMaybeStr "task_id" args
                , cqSessionId = getMaybeStr "session_id" args
                , cqContentPattern = getMaybeStr "content_pattern" args
                , cqMinPriority = mp
                , cqDegree = getInt "degree" 0 args
                }
        queryClaims ks q >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "capture_file_evidence" ->
    case parsePrioArg RpLow args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let title = getStr "title" args
            mTask = getMaybeStr "task_id" args
            srcs = case KM.lookup "sources" args of
              Just (Array arr) -> mapMaybe parseSpan (V.toList arr)
              _ -> []
        captureFileEvidence ks title srcs prio mTask Nothing >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "capture_figure_file" ->
    case parsePrioArg RpMedium args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let title = getStr "title" args
            fp = T.unpack (getStr "file_path" args)
            mDesc = getMaybeStr "description" args
            mCid = ClaimId <$> getMaybeStr "claim_id" args
            mTask = getMaybeStr "task_id" args
        captureFigureFile ks title fp mDesc prio mCid mTask Nothing >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "capture_formal_proof" ->
    case parsePrioArg RpHigh args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let path0 = T.unpack (getStr "path" args)
            resolvedPath = if isRelative path0 then ksWorkspace ks </> path0 else path0
            decl0 = getStr "declaration" args
            mTask = getMaybeStr "task_id" args
        eg <- analyzePath resolvedPath
        case eg of
          Left err -> pure (toolErr err)
          Right g ->
            case resolveNodeId g decl0 of
              Nothing -> pure (toolErr ("Declaration not found in " <> T.pack path0 <> ": " <> decl0))
              Just nid ->
                case computeTrustCone g nid of
                  Nothing -> pure (toolErr ("Could not compute trust cone for " <> nid))
                  Just tc -> do
                    isF <- doesFileExist resolvedPath
                    let proofFile =
                          if isF
                            then resolvedPath
                            else case Map.lookup nid (fgNodes g) of
                              Nothing -> resolvedPath
                              Just node ->
                                let rel = fnFile node
                                 in if isRelative rel then resolvedPath </> rel else rel
                        flags =
                          ["unsafe:" <> u | u <- tcUnsafes tc]
                            <> ["native_decide:" <> n | n <- tcNativeDecides tc]
                            <> ["classical:" <> c | c <- tcClassicals tc]
                            <> ["alias_def:" <> k | (k, _) <- tcAliasDefs tc]
                        title = fromMaybe (T.take 80 ("Lean 4 trust cone: " <> tcTarget tc)) (getMaybeStr "title" args)
                        summary =
                          "Lean 4 forensic trust cone for "
                            <> tcTarget tc
                            <> ": "
                            <> T.pack (show (tcReachableCount tc))
                            <> " reachable decls, "
                            <> T.pack (show (length (tcSorries tc)))
                            <> " sorries, "
                            <> T.pack (show (length (tcAxioms tc)))
                            <> " axioms, "
                            <> T.pack (show (length flags))
                            <> " flags."
                        inp =
                          FormalProofInput
                            { fpiProver = "lean4"
                            , fpiDeclaration = tcTarget tc
                            , fpiFilePath = proofFile
                            , fpiAxioms = tcAxioms tc
                            , fpiSorryCount = length (tcSorries tc)
                            , fpiFlags = flags
                            , fpiSummary = summary
                            }
                    captureFormalProof ks title inp prio mTask Nothing
                      >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "add_finding" ->
    case parsePrioArg RpMedium args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let title = getStr "title" args
            content = getStr "content" args
            srcs = map ClaimId (extractSourceIds args)
            mTask = getMaybeStr "task_id" args
        addFinding ks title content srcs prio mTask Nothing >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "update_finding" -> do
    let ePrio = maybe (Right Nothing) (fmap Just . parseRecallPriority) (getMaybeStr "recall_priority" args)
    case ePrio of
      Left e -> pure (toolErr e)
      Right mPrio -> do
        let cid = ClaimId (getStr "claim_id" args)
            mTitle = getMaybeStr "title" args
            mContent = getMaybeStr "content" args
            addSrcs = map ClaimId (getStrList "add_sources" args)
            addRel = map ClaimId (getStrList "add_related_ids" args)
        updateFinding ks cid mTitle mContent mPrio addSrcs addRel >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "delete_finding" -> do
    let cid = ClaimId (getStr "claim_id" args)
        force = getBool "force" False args
    deleteFinding ks cid force
      >>= pure . either (toolErr . unKnowledgeError) (\ok -> toolOk (object ["deleted" .= ok, "claim_id" .= cid]))
  "get_tasks" -> do
    snap <- snapshotTaskStore ts
    let readySet = Set.fromList (tssReadyIds snap)
        mTid = TaskId <$> getMaybeStr "task_id" args
        mKind = case getMaybeStr "kind" args of
          Just "idea" -> Just IdeaTask
          Just "work" -> Just WorkTask
          _ -> Nothing
        mOwner = AgentId <$> getMaybeStr "assigned_to" args
        readyOnly = getBool "ready_only" False args
        incLin = getBool "include_lineage" False args
        nodes =
          [ tn
          | tn <- Map.elems (tdTasks (tssDag snap))
          , maybe True (== tnId tn) mTid
          , maybe True (== tnKind tn) mKind
          , maybe True (== tnOwner tn) mOwner
          , not readyOnly || Set.member (tnId tn) readySet
          ]
        linObj = case (mTid, incLin) of
          (Just tid, True) -> ["lineage" .= causalLineage (tssDag snap) tid]
          _ -> []
    pure $
      toolOk $
        object $
          [ "tasks" .= nodes
          , "ready_ids" .= tssReadyIds snap
          , "evidence_slots" .= tssEvidence snap
          , "notes" .= tssNotes snap
          , "groups" .= Map.elems (tdGroups (tssDag snap))
          ]
            <> linObj
  "add_tasks" ->
    case KM.lookup "tasks" args of
      Just (Array arr) ->
        case mapM (uncurry parseBatchItem) (zip [1 :: Int ..] (V.toList arr)) of
          Left err -> pure (toolErr err)
          Right pairs -> do
            let specs = map fst pairs
                slots = [(bsTempKey sp, sl) | (sp, sl) <- pairs, not (null sl)]
            addTaskBatchStore ts specs slots >>= \case
              Left err -> pure (toolErr err)
              Right tids -> do
                dag <- loadTaskDag ts
                let created = mapMaybe (`Map.lookup` tdTasks dag) tids
                pure (toolOk (object ["task_ids" .= tids, "tasks" .= created]))
      _ -> pure (toolErr "add_tasks requires a `tasks` array.")
  "update_task" -> do
    let tid = TaskId (getStr "task_id" args)
        mNote = getMaybeStr "notes" args
        fills = case KM.lookup "fill_evidence" args of
          Just (Array arr) ->
            [ (getStr "name" o, getStr "claim_id" o)
            | Object o <- V.toList arr
            ]
          _ -> []
        skips = case KM.lookup "skip_variables" args of
          Just (Array arr) ->
            [ (getStr "name" o, getStr "reason" o)
            | Object o <- V.toList arr
            ]
          _ -> []
    -- Apply evidence fills, skips, notes first, then status transition
    fillErr <- runSeq (map (\(n, cid) -> fillEvidenceSlotStore ts tid n cid) fills)
    skipErr <- case fillErr of
      Left e -> pure (Left e)
      Right () -> runSeq (map (\(n, r) -> skipEvidenceSlotStore ts tid n r) skips)
    noteErr <- case (skipErr, mNote) of
      (Left e, _) -> pure (Left e)
      (Right (), Nothing) -> pure (Right ())
      (Right (), Just body) -> fmap (const ()) <$> addTaskNoteStore ts tid "agent" body
    case noteErr of
      Left e -> pure (toolErr e)
      Right () ->
        case getMaybeStr "new_status" args of
          Nothing -> do
            dag <- loadTaskDag ts
            pure $ maybe (toolErr ("Unknown task: " <> unTaskId tid)) (toolOk . toJSON) (Map.lookup tid (tdTasks dag))
          Just "in_progress" ->
            startTaskStore ts tid >>= pure . either toolErr (toolOk . toJSON)
          Just "completed" ->
            completeTaskStore ts tid (getMaybeStr "result_summary" args) >>= pure . either toolErr (toolOk . toJSON)
          Just "failed" ->
            failTaskStore ts tid (fromMaybe "failed" (getMaybeStr "reason" args <|> getMaybeStr "result_summary" args))
              >>= pure . either toolErr (toolOk . toJSON)
          Just "cancelled" ->
            cancelTaskStore ts tid (fromMaybe "cancelled" (getMaybeStr "reason" args))
              >>= pure . either toolErr (toolOk . toJSON)
          Just other ->
            pure (toolErr ("Unknown new_status: " <> other))
  "edit_planned_tasks" -> do
    let tid = TaskId (getStr "task_id" args)
        mTitle = getMaybeStr "new_title" args
        mObj = getMaybeStr "new_objective" args
        addB = map TaskId (getStrList "add_blocked_by" args)
        remB = map TaskId (getStrList "remove_blocked_by" args)
        remE = getStrList "remove_required_evidence" args
    editPlannedTaskStore ts tid mTitle mObj addB remB [] remE >>= pure . either toolErr (toolOk . toJSON)
  "create_agent" -> do
    let rRaw = getStr "role" args
        dom = fromMaybe "research" (getMaybeStr "domain" args)
    case parseRoleName (T.toLower (T.strip rRaw)) of
      Just r ->
        createWorkAgentStore ts r dom >>= \case
          Left err -> pure (toolErr err)
          Right aid -> pure (toolOk (object ["agent_id" .= aid, "role" .= roleName r, "domain" .= dom]))
      Nothing -> pure (toolErr ("Unknown role: " <> rRaw))
  "get_agents" -> do
    dag <- loadTaskDag ts
    pure (toolOk (object ["agents" .= Map.elems (tdAgents dag)]))
  "update_task_group" -> do
    let lbl = getStr "label" args
        members = map TaskId (getStrList "member_ids" args)
        mSum = TaskId <$> getMaybeStr "summary_task_id" args
    createTaskGroupStore ts lbl members mSum >>= \case
      Left err -> pure (toolErr err)
      Right gid -> pure (toolOk (object ["group_id" .= gid, "label" .= lbl, "members" .= members]))
  "read_table" ->
    case getMaybeStr "table_name" args of
      Nothing -> do
        tbls <- listTables ks
        pure (toolOk (object ["tables" .= tbls]))
      Just tn ->
        readTable ks tn >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "define_table_metric" ->
    case KM.lookup "spec" args of
      Just specVal@(Object specObj) -> do
        let mDefId = getMaybeStr "definition_id" args
            mExpRev = case KM.lookup "expected_revision" args of
              Just (Number n) -> Just (round n)
              _ -> Nothing
        if KM.member "primary" specObj
          then case fromJSON specVal of
            A.Error e -> pure (toolErr ("Invalid ObjectiveSpec: " <> T.pack e))
            A.Success ospec ->
              defineObjective ks mDefId mExpRev ospec >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
          else case fromJSON specVal of
            A.Error e -> pure (toolErr ("Invalid MetricSpec: " <> T.pack e))
            A.Success mspec ->
              defineMetric ks mDefId mExpRev mspec >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
      _ -> pure (toolErr "define_table_metric requires a `spec` JSON object.")
  "evaluate_leaderboard" -> do
    let did = getStr "definition_id" args
        mRev = case KM.lookup "revision" args of
          Just (Number n) -> Just (round n)
          _ -> Nothing
    if "O-" `T.isPrefixOf` did
      then evaluateObjective ks did mRev >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
      else evaluateMetric ks did mRev >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "check_guardrails" -> do
    let aid = AgentId (fromMaybe "self" (getMaybeStr "agent_id" args))
        strict = getBool "strict" True args
        targetGoals = Set.fromList (getStrList "target_goals" args)
        mSkipRaw = getMaybeStr "skip_reason" args
    case traverse mkSkipReason mSkipRaw of
      Left e -> pure (toolErr e)
      Right mSkip -> do
        dag <- loadTaskDag ts
        goalMet <- case getMaybeStr "objective_id" args of
          Nothing -> pure True
          Just oid ->
            if "O-" `T.isPrefixOf` oid
              then either (const False) olGoalMet <$> evaluateObjective ks oid Nothing
              else either (const False) mlGoalMet <$> evaluateMetric ks oid Nothing
        -- Check which target goals have a verified 0-sorry formal_proof claim in the Knowledge Graph
        qRes <- queryClaims ks defaultClaimQuery {cqKind = Just KtFormalProof}
        let verifiedDecls = case qRes of
              Right qr ->
                Set.fromList $
                  concat
                    [ [decl, T.takeWhileEnd (/= '.') decl]
                    | c <- qrClaims qr
                    , src@CsFormalProof {} <- crSources c
                    , csSorryCount src == 0
                    , let decl = csDeclaration src
                    ]
              Left _ -> Set.empty
            gCfg =
              defaultGuardrailConfig
                { gcGoalMet = goalMet
                , gcTargetGoals = targetGoals
                , gcKernelVerifiedGoals = verifiedDecls
                , gcStrict = strict
                }
            verdict = evaluateExitGuardrails gCfg aid dag [] mSkip
        pure (toolOk (renderGuardrailVerdict verdict))
  "skip_agent_guardrails" -> do
    let gids = getStrList "guardrail_ids" args
        reason = getStr "reason" args
        allowed = ["empty_cells", "erroring_cells", "incomplete_todos", "explicit_task_completion", "tabular_threshold"] :: [Text]
        disallowed = filter (`notElem` allowed) gids
    if not (null disallowed)
      then pure (toolErr ("Guardrail(s) cannot be skipped: " <> T.intercalate ", " disallowed))
      else case mkSkipReason reason of
        Left e -> pure (toolErr e)
        Right sr ->
          pure $
            toolOk $
              object
                [ "skipped" .= gids
                , "reason" .= srText sr
                , "turn_scoped" .= True
                ]
  "create_live_data" -> do
    let rawPath = T.unpack (getStr "path" args)
        tableName = T.strip (getStr "table_name" args)
        runFilter = case KM.lookup "run_ids" args of
          Just (Array arr) -> Just (Set.fromList [s | String s <- V.toList arr])
          _ -> Nothing
        metricFilter = case KM.lookup "metrics" args of
          Just (Array arr) -> Just (Set.fromList [s | String s <- V.toList arr])
          _ -> Nothing
        resolvedPath = if isRelative rawPath then ksWorkspace ks </> rawPath else rawPath
    if T.null tableName
      then pure (toolErr "create_live_data requires a non-empty `table_name`.")
      else do
        isF <- doesFileExist resolvedPath
        isD <- doesDirectoryExist resolvedPath
        if not isF && not isD
          then pure (toolErr ("Telemetry source path does not exist: " <> T.pack resolvedPath))
          else do
            sources <-
              if isF
                then pure [(T.pack (takeBaseName resolvedPath), resolvedPath)]
                else discoverTelemetryFiles resolvedPath
            let filteredSources =
                  [ (rid, fp)
                  | (rid, fp) <- sources
                  , maybe True (Set.member rid) runFilter
                  ]
            parsed <- mapM (\(rid, fp) -> parseJsonlTelemetry rid metricFilter fp) filteredSources
            let rows = concat parsed
                discoveredRuns = sort . Set.toList . Set.fromList $ map fst filteredSources
                discoveredMetrics =
                  sort . Set.toList . Set.fromList $
                    [ k
                    | (_, _, cells) <- rows
                    , k <- Map.keys cells
                    , k /= "run_id" && k /= "step"
                    ]
                protocol = "live telemetry from " <> T.pack (takeFileName resolvedPath)
            eTbl <- createOrGetTable ks tableName [] protocol
            case eTbl of
              Left err -> pure (toolErr (unKnowledgeError err))
              Right tbl -> do
                eSnap <- writeTableRows ks tableName rows
                case eSnap of
                  Left err -> pure (toolErr (unKnowledgeError err))
                  Right snap ->
                    pure $
                      toolOk $
                        object
                          [ "claim_id" .= unClaimId (ctClaimId tbl)
                          , "citation" .= ("[[claim:" <> unClaimId (ctClaimId tbl) <> "]]")
                          , "table_name" .= tableName
                          , "rows_written" .= length rows
                          , "total_rows" .= length (tsRows snap)
                          , "discovered_runs" .= discoveredRuns
                          , "discovered_metrics" .= discoveredMetrics
                          ]
  other -> pure (toolErr ("Unknown fisher-research tool: " <> other))
  where
    (<|>) :: Maybe a -> Maybe a -> Maybe a
    Just a <|> _ = Just a
    Nothing <|> b = b

    runSeq :: [IO (Either Text a)] -> IO (Either Text ())
    runSeq [] = pure (Right ())
    runSeq (act : rest) =
      act >>= \case
        Left e -> pure (Left e)
        Right _ -> runSeq rest

renderGuardrailCheck :: GuardrailCheck -> Value
renderGuardrailCheck = \case
  GrUnfinishedAssigned tids ->
    object ["id" .= ("explicit_task_completion" :: Text), "unfinished_tasks" .= map unTaskId tids]
  GrEmptyOrErroredCells tbl cols ->
    object ["id" .= ("empty_cells" :: Text), "table" .= tbl, "cells" .= [object ["task_id" .= unTaskId t, "column" .= c] | (t, c) <- cols]]
  GrNoLiveWorkForUnmetGoal ->
    object ["id" .= ("tabular_threshold" :: Text), "detail" .= ("Leaderboard goal unmet with no active or unblocked task remaining." :: Text)]
  GrKernelGoalUnverified gs ->
    object ["id" .= ("goal" :: Text), "unverified_goals" .= gs, "skippable" .= False]

renderGuardrailVerdict :: GuardrailVerdict -> Value
renderGuardrailVerdict = \case
  GuardrailPass ->
    object ["verdict" .= ("pass" :: Text), "blocking" .= ([] :: [Value]), "non_skippable" .= ([] :: [Value])]
  GuardrailSkipped gs sr ->
    object ["verdict" .= ("skipped" :: Text), "skipped" .= map renderGuardrailCheck gs, "reason" .= srText sr]
  GuardrailBlocked blk nonSk ->
    object
      [ "verdict" .= ("blocked" :: Text)
      , "blocking" .= map renderGuardrailCheck blk
      , "non_skippable" .= map renderGuardrailCheck nonSk
      ]

parseBatchItem :: Int -> Value -> Either Text (BatchSpec, [EvidenceSlotSpec])
parseBatchItem idx (Object o) = do
  kind <- case getMaybeStr "kind" o of
    Just "idea" -> Right IdeaTask
    Just "work" -> Right WorkTask
    other -> Left ("Task #" <> T.pack (show idx) <> ": invalid kind " <> maybe "<missing>" id other)
  let title = getStr "title" o
      obj = fromMaybe "" (getMaybeStr "objective" o)
      dom = fromMaybe "research" (getMaybeStr "domain" o)
      tkey = fromMaybe ("item-" <> T.pack (show idx)) (getMaybeStr "temp_key" o)
      tgt = case (kind, getMaybeStr "assigned_to" o) of
        (IdeaTask, Nothing) -> AssignAutoIdea
        (IdeaTask, Just _) -> AssignSelf -- will be cleanly rejected by createTaskBatch
        (WorkTask, Nothing) -> AssignSelf
        (WorkTask, Just a) | T.toLower (T.strip a) == "self" -> AssignSelf
        (WorkTask, Just a) -> AssignAgent (AgentId a)
      blockedEx = map TaskId (getStrList "blocked_by" o)
      blockedBatch = getStrList "blocked_by_batch" o
      mParent = TaskId <$> getMaybeStr "parent_idea" o
      mGroup = GroupId <$> getMaybeStr "group_id" o
  slots <- case KM.lookup "required_evidence" o of
    Just (Array arr) -> mapM parseSlotObj (V.toList arr)
    _ -> Right []
  if T.null (T.strip title)
    then Left ("Task #" <> T.pack (show idx) <> ": title must not be empty.")
    else
      Right
        ( BatchSpec
            { bsTempKey = tkey
            , bsKind = kind
            , bsTitle = T.strip title
            , bsDescription = obj
            , bsDomain = dom
            , bsGroup = mGroup
            , bsTarget = tgt
            , bsBlockedByExisting = blockedEx
            , bsBlockedByBatch = blockedBatch
            , bsParentIdea = mParent
            , bsComputeKey = Nothing
            }
        , slots
        )
parseBatchItem idx _ = Left ("Task #" <> T.pack (show idx) <> " must be a JSON object.")

parseSlotObj :: Value -> Either Text EvidenceSlotSpec
parseSlotObj (Object o) = do
  let nm = T.strip (getStr "name" o)
      tyRaw = getStr "type" o
      mDesc = getMaybeStr "description" o
  if T.null nm
    then Left "required_evidence item missing `name`"
    else do
      ty <- parseEvidenceSlotType tyRaw
      Right (EvidenceSlotSpec nm ty mDesc)
parseSlotObj _ = Left "required_evidence entry must be a JSON object."

parseSpan :: Value -> Maybe FileSpanInput
parseSpan (Object o) = do
  fp <- getMaybeStr "file_path" o
  q <- case KM.lookup "content" o of
    Just (String s) -> Just s
    _ -> Nothing
  let pg = case KM.lookup "page" o of
        Just (Number n) -> Just (round n)
        _ -> Nothing
  pure (FileSpanInput (T.unpack fp) q pg)
parseSpan _ = Nothing

-- | Accept either plain string IDs (@["C-..."]@) or objects
-- (@[{"source_type":"claim","source_claim_id":"C-..."}]@).
extractSourceIds :: KM.KeyMap Value -> [Text]
extractSourceIds o = case KM.lookup "sources" o of
  Just (Array arr) -> mapMaybe pick (V.toList arr)
  _ -> []
  where
    pick (String s) = Just s
    pick (Object so) = getMaybeStr "source_claim_id" so
    pick _ = Nothing

discoverTelemetryFiles :: FilePath -> IO [(Text, FilePath)]
discoverTelemetryFiles root = do
  entries <- sort <$> listDirectory root
  concat <$> mapM visit entries
  where
    visit name = do
      let full = root </> name
      isDir <- doesDirectoryExist full
      if isDir
        then discoverTelemetryFiles full
        else
          if name == "wandb-history.jsonl" || name == "metrics.jsonl"
            then do
              let parentDir = takeDirectory full
                  parentName = takeFileName parentDir
                  rid =
                    if parentName == "files"
                      then T.pack (takeFileName (takeDirectory parentDir))
                      else T.pack parentName
              pure [(rid, full)]
            else pure []

parseJsonlTelemetry
  :: Text
  -> Maybe (Set.Set Text)
  -> FilePath
  -> IO [(Text, Maybe Text, Map.Map Text Value)]
parseJsonlTelemetry runId metricFilter fp = do
  raw <- BS.readFile fp
  let rawLines = zip [0 :: Int ..] (BC.lines raw)
  pure (mapMaybe parseLine rawLines)
  where
    parseLine (idx, bs) =
      let trimmed = BC.strip bs
       in if BS.null trimmed
            then Nothing
            else case eitherDecodeStrict trimmed of
              Right (Object obj) ->
                let stepVal = case KM.lookup "_step" obj of
                      Just v | isScalarVal v -> v
                      _ -> case KM.lookup "step" obj of
                        Just v | isScalarVal v -> v
                        _ -> toJSON idx
                    stepTxt = scalarToText stepVal
                    base = Map.fromList [("run_id", String runId), ("step", stepVal)]
                    extras =
                      Map.fromList
                        [ (kTxt, v)
                        | (k, v) <- KM.toList obj
                        , let kTxt = Key.toText k
                        , not ("_" `T.isPrefixOf` kTxt)
                        , isScalarVal v
                        , maybe True (\mf -> Set.member kTxt mf || kTxt == "step" || kTxt == "run_id") metricFilter
                        ]
                    merged = Map.union extras base
                 in if Map.size merged > 2
                      then Just (runId <> ":step-" <> stepTxt, Nothing, merged)
                      else Nothing
              _ -> Nothing

    isScalarVal (Number _) = True
    isScalarVal (String _) = True
    isScalarVal (Bool _) = True
    isScalarVal _ = False

    scalarToText (String s) = s
    scalarToText (Bool b) = if b then "true" else "false"
    scalarToText (Number n) =
      let dbl = realToFrac n :: Double
          rounded = round dbl :: Integer
       in if fromIntegral rounded == dbl
            then T.pack (show rounded)
            else T.pack (show dbl)
    scalarToText _ = "0"

-- | Serve JSON-RPC 2.0 messages line-by-line until EOF on @hin@.
serveResearchMcp :: KnowledgeStore -> TaskStore -> Handle -> Handle -> IO ()
serveResearchMcp ks ts hin hout = do
  hSetBinaryMode hin True
  hSetBinaryMode hout True
  hSetBuffering hout NoBuffering
  loop
  where
    loop = do
      eof <- hIsEOF hin
      if eof
        then pure ()
        else do
          rLine <- try @SomeException (BS.hGetLine hin)
          case rLine of
            Left _ -> pure ()
            Right raw -> do
              let trimmed = BC.strip raw
              if BS.null trimmed
                then loop
                else do
                  case eitherDecodeStrict trimmed of
                    Left err ->
                      let errResp =
                            object
                              [ "jsonrpc" .= ("2.0" :: Text)
                              , "id" .= Null
                              , "error" .= object ["code" .= (-32700 :: Int), "message" .= ("Parse error" :: Text), "data" .= err]
                              ]
                       in BL.hPut hout (encode errResp <> "\n")
                    Right val -> do
                      mReply <- handleResearchMcpMessage ks ts val
                      case mReply of
                        Just rep -> BL.hPut hout (encode rep <> "\n")
                        Nothing -> pure ()
                  loop

researchMcpMain :: ResearchMcpOpts -> IO ()
researchMcpMain opts = do
  fisherHome <- ensureFisherHome
  cwd <- getCurrentDirectory
  let dbPath = fromMaybe (defaultKnowledgeDbPath fisherHome) (rmoDbPath opts)
      tasksDbPath = fromMaybe (defaultTasksDbPath fisherHome) (rmoTasksDbPath opts)
      wsRoot = fromMaybe cwd (rmoWorkspace opts)
  withKnowledgeStore dbPath wsRoot $ \ks ->
    withTaskStore tasksDbPath $ \ts ->
      serveResearchMcp ks ts stdin stdout
