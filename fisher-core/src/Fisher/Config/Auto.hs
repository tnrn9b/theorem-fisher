-- | Pure allow-list, redacted environment snapshot, prompt builder, and
-- defense-in-depth proposal validator for @fisher config auto@.
module Fisher.Config.Auto
  ( AllowedKind (..)
  , ConfigSpec (..)
  , CustomProviderInfo (..)
  , AutoSnapshot (..)
  , ProposedChange (..)
  , AutoProposal (..)
  , allowedConfigSpecs
  , autoConfigResponseSchema
  , isLocalBaseUrl
  , buildAutoSnapshot
  , buildAutoPrompt
  , parseAndValidateProposal
  , renderProposalLines
  , proposalToJson
  , errorToJson
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.List (foldl')
import Data.Maybe (mapMaybe)
import Data.Scientific (floatingOrInteger, fromFloatDigits)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Network.URI (URI (..), URIAuth (..), parseURI)

import Fisher.Config (getPath)
import Fisher.JsonSchema (validateSchema)
import Fisher.Py.Value (PyVal (..), dumpsIndent, fromAeson, loads, obj, str)

-- | Value constraints for an allow-listed @config.yaml@ key.
data AllowedKind
  = AkBool
  | AkInt !Integer !Integer
  | AkDouble !Double !Double
  | AkEnum ![Text]
  deriving (Eq, Show)

-- | Single authoritative specification for an allow-listed @config.yaml@ key.
data ConfigSpec = ConfigSpec
  { csKey :: !Text
  , csPath :: ![Text]
  , csKind :: !AllowedKind
  , csDefault :: !(Maybe Value)
  , csDefaultNote :: !Text
  , csDescription :: !Text
  }
  deriving (Eq, Show)

-- | Strictly redacted summary of a named @custom_providers@ entry.
-- Raw @base_url@ and @api_key@ values are never retained.
data CustomProviderInfo = CustomProviderInfo
  { cpiName :: !Text
  , cpiIsLocal :: !Bool
  }
  deriving (Eq, Show)

-- | Redacted environment snapshot passed to the model.
data AutoSnapshot = AutoSnapshot
  { asProvider :: !Text
  , asModel :: !Text
  , asApiMode :: !Text
  , asIsLocalEndpoint :: !Bool
  , asCustomProviders :: ![CustomProviderInfo]
  , asProvers :: ![Text]
  , asActiveProject :: !(Maybe Text)
  , asCurrentValues :: ![(Text, Maybe Value)]
  , asGoal :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | A single validated, non-no-op configuration update.
data ProposedChange = ProposedChange
  { pcKey :: !Text
  , pcPath :: ![Text]
  , pcOld :: !(Maybe Value)
  , pcDefaultNote :: !Text
  , pcNew :: !Value
  , pcReason :: !Text
  }
  deriving (Eq, Show)

-- | Parsed and validated model proposal. Any invalid, unknown, or disallowed
-- entries are quarantined in 'apRejected' and never appear in 'apChanges'.
data AutoProposal = AutoProposal
  { apSummary :: !Text
  , apChanges :: ![ProposedChange]
  , apRejected :: ![(Text, Text)]
  }
  deriving (Eq, Show)

-- | The exact 16 safe, allow-listed @config.yaml@ keys from spec §4.1.
allowedConfigSpecs :: [ConfigSpec]
allowedConfigSpecs =
  [ ConfigSpec
      { csKey = "agent.max_turns"
      , csPath = ["agent", "max_turns"]
      , csKind = AkInt 10 500
      , csDefault = Just (Number 90)
      , csDefaultNote = "90"
      , csDescription = "Max tool-calling turns per conversation"
      }
  , ConfigSpec
      { csKey = "compression.enabled"
      , csPath = ["compression", "enabled"]
      , csKind = AkBool
      , csDefault = Just (Bool True)
      , csDefaultNote = "true"
      , csDescription = "Enable automatic context compression"
      }
  , ConfigSpec
      { csKey = "compression.threshold"
      , csPath = ["compression", "threshold"]
      , csKind = AkDouble 0.30 0.95
      , csDefault = Just (Number 0.5)
      , csDefaultNote = "0.5"
      , csDescription = "Fraction of context window triggering compression"
      }
  , ConfigSpec
      { csKey = "fisher.context"
      , csPath = ["fisher", "context"]
      , csKind = AkEnum ["compress", "clm", "rlm"]
      , csDefault = Just (String "compress")
      , csDefaultNote = "compress"
      , csDescription = "Context management strategy"
      }
  , ConfigSpec
      { csKey = "fisher.loop_hygiene"
      , csPath = ["fisher", "loop_hygiene"]
      , csKind = AkBool
      , csDefault = Nothing
      , csDefaultNote = "chat: false, search: true"
      , csDescription = "Canonical repeat-call circuit breaker & leaked tool-JSON guard"
      }
  , ConfigSpec
      { csKey = "fisher.tools.deferred"
      , csPath = ["fisher", "tools", "deferred"]
      , csKind = AkBool
      , csDefault = Just (Bool False)
      , csDefaultNote = "false"
      , csDescription = "Deferred tool discovery + cache-friendly call_tool proxy"
      }
  , ConfigSpec
      { csKey = "fisher.spill_store"
      , csPath = ["fisher", "spill_store"]
      , csKind = AkBool
      , csDefault = Nothing
      , csDefaultNote = "chat: false, search: true"
      , csDescription = "Strategy-independent oversized output spill store + persistent process logs"
      }
  , ConfigSpec
      { csKey = "fisher.tool_calling"
      , csPath = ["fisher", "tool_calling"]
      , csKind = AkEnum ["monolithic", "two_stage"]
      , csDefault = Just (String "monolithic")
      , csDefaultNote = "monolithic"
      , csDescription = "Two-stage grammar-constrained tool calling for small/local models"
      }
  , ConfigSpec
      { csKey = "fisher.drift.enabled"
      , csPath = ["fisher", "drift", "enabled"]
      , csKind = AkBool
      , csDefault = Just (Bool False)
      , csDefaultNote = "false"
      , csDescription = "Attach ATC role-drift summary to search reports"
      }
  , ConfigSpec
      { csKey = "fisher.drift.gate.enabled"
      , csPath = ["fisher", "drift", "gate", "enabled"]
      , csKind = AkBool
      , csDefault = Just (Bool False)
      , csDefaultNote = "false"
      , csDescription = "Live message-boundary ATC drift gate"
      }
  , ConfigSpec
      { csKey = "fisher.drift.gate.tau"
      , csPath = ["fisher", "drift", "gate", "tau"]
      , csKind = AkDouble 0.05 2.00
      , csDefault = Just (Number 0.35)
      , csDefaultNote = "0.35"
      , csDescription = "ATC gate regeneration threshold"
      }
  , ConfigSpec
      { csKey = "fisher.search.stall_rde"
      , csPath = ["fisher", "search", "stall_rde"]
      , csKind = AkDouble 0.05 2.00
      , csDefault = Nothing
      , csDefaultNote = "unset (disabled)"
      , csDescription = "Live worker RDE stall threshold for Tier-0 -> Tier-1 escalation"
      }
  , ConfigSpec
      { csKey = "fisher.smt.enabled"
      , csPath = ["fisher", "smt", "enabled"]
      , csKind = AkBool
      , csDefault = Just (Bool True)
      , csDefaultNote = "true"
      , csDescription = "Enable SMT solver tools (z3/cvc5)"
      }
  , ConfigSpec
      { csKey = "fisher.smt.solver"
      , csPath = ["fisher", "smt", "solver"]
      , csKind = AkEnum ["auto", "z3", "cvc5"]
      , csDefault = Just (String "auto")
      , csDefaultNote = "auto"
      , csDescription = "Preferred SMT solver"
      }
  , ConfigSpec
      { csKey = "fisher.learn.enabled"
      , csPath = ["fisher", "learn", "enabled"]
      , csKind = AkBool
      , csDefault = Just (Bool True)
      , csDefaultNote = "true"
      , csDescription = "Enable learned search policy from runs.db"
      }
  , ConfigSpec
      { csKey = "fisher.lessons.enabled"
      , csPath = ["fisher", "lessons", "enabled"]
      , csKind = AkBool
      , csDefault = Just (Bool True)
      , csDefaultNote = "true"
      , csDescription = "Enable lesson mining and prompt injection"
      }
  ]

-- | JSON Schema sent via @response_format@ on OpenAI-compatible endpoints.
-- Generated directly from 'allowedConfigSpecs' so the enum can never drift.
autoConfigResponseSchema :: PyVal
autoConfigResponseSchema =
  obj
    [ ("type", str "object")
    , ( "properties"
      , obj
          [ ("summary", obj [("type", str "string"), ("minLength", PInt 1)])
          , ( "changes"
            , obj
                [ ("type", str "array")
                , ( "items"
                  , obj
                      [ ("type", str "object")
                      , ( "properties"
                        , obj
                            [ ("key", obj [("type", str "string"), ("enum", PList (map (str . csKey) allowedConfigSpecs))])
                            , ("value", obj [])
                            , ("reason", obj [("type", str "string"), ("minLength", PInt 1)])
                            ]
                        )
                      , ("required", PList [str "key", str "value", str "reason"])
                      , ("additionalProperties", PBool False)
                      ]
                  )
                ]
            )
          ]
      )
    , ("required", PList [str "summary", str "changes"])
    , ("additionalProperties", PBool False)
    ]

-- | Structural schema for parsing model responses before per-item allow-list
-- quarantine: allows arbitrary string keys and empty reasons at the structural
-- layer so unknown keys and empty reasons are recorded in 'apRejected'.
topLevelProposalSchema :: PyVal
topLevelProposalSchema =
  obj
    [ ("type", str "object")
    , ( "properties"
      , obj
          [ ("summary", obj [("type", str "string"), ("minLength", PInt 1)])
          , ( "changes"
            , obj
                [ ("type", str "array")
                , ( "items"
                  , obj
                      [ ("type", str "object")
                      , ( "properties"
                        , obj
                            [ ("key", obj [("type", str "string")])
                            , ("value", obj [])
                            , ("reason", obj [("type", str "string")])
                            ]
                        )
                      , ("required", PList [str "key", str "value", str "reason"])
                      ]
                  )
                ]
            )
          ]
      )
    , ("required", PList [str "summary", str "changes"])
    ]

-- | Classify whether a @base_url@ points at a local loopback endpoint.
-- Recognizes @localhost@, @127.0.0.1@, @::1@, @[::1]@, @0.0.0.0@, and
-- @*.localhost@ (case-insensitively), with or without an explicit URI scheme.
isLocalBaseUrl :: Text -> Bool
isLocalBaseUrl raw =
  let trimmed = T.strip raw
   in if T.null trimmed
        then False
        else case extractHost trimmed of
          Nothing -> False
          Just host -> isLocalHost (T.toLower host)
  where
    extractHost t
      | t == "::1" || t == "[::1]" = Just "::1"
      | otherwise =
          let candidate = if "://" `T.isInfixOf` t then t else "http://" <> t
           in case parseURI (T.unpack candidate) >>= uriAuthority of
                Just auth | not (null (uriRegName auth)) -> Just (T.pack (uriRegName auth))
                _ -> Nothing

    isLocalHost h =
      h `elem` ["localhost", "127.0.0.1", "::1", "[::1]", "0.0.0.0"]
        || (".localhost" `T.isSuffixOf` h && T.length h > T.length ".localhost")

-- | Build a strictly redacted 'AutoSnapshot' from runtime metadata and merged
-- @config.yaml@. Reads only the 16 allow-listed keys and the redacted names
-- plus local/remote flags of @custom_providers@; never retains API keys,
-- @.env@ values, or raw @base_url@ strings.
buildAutoSnapshot
  :: Text
  -> Text
  -> Text
  -> Text
  -> [Text]
  -> Maybe Text
  -> Value
  -> Maybe Text
  -> AutoSnapshot
buildAutoSnapshot provider model apiMode baseUrl provers activeProject cfg goal =
  AutoSnapshot
    { asProvider = T.strip provider
    , asModel = T.strip model
    , asApiMode = T.strip apiMode
    , asIsLocalEndpoint = isLocalBaseUrl baseUrl
    , asCustomProviders = extractCustomProviders cfg
    , asProvers = provers
    , asActiveProject = nonEmptyText activeProject
    , asCurrentValues = [(csKey spec, nonNull (getPath (csPath spec) cfg)) | spec <- allowedConfigSpecs]
    , asGoal = nonEmptyText goal
    }
  where
    nonEmptyText Nothing = Nothing
    nonEmptyText (Just t) =
      let s = T.strip t
       in if T.null s then Nothing else Just s

extractCustomProviders :: Value -> [CustomProviderInfo]
extractCustomProviders cfg = case getPath ["custom_providers"] cfg of
  Just (Array xs) -> mapMaybe toInfo (V.toList xs)
  _ -> []
  where
    toInfo (Object o) = case KM.lookup "name" o of
      Just (String name) ->
        let cleanName = T.strip name
            url = case KM.lookup "base_url" o of
              Just (String u) -> u
              _ -> ""
         in if T.null cleanName
              then Nothing
              else Just CustomProviderInfo {cpiName = cleanName, cpiIsLocal = isLocalBaseUrl url}
      _ -> Nothing
    toInfo _ = Nothing

nonNull :: Maybe Value -> Maybe Value
nonNull (Just Null) = Nothing
nonNull mv = mv

-- | Build @(systemPrompt, userPrompt)@ from a redacted 'AutoSnapshot'.
buildAutoPrompt :: AutoSnapshot -> (Text, Text)
buildAutoPrompt snap = (systemPrompt, userPrompt)
  where
    systemPrompt =
      T.unlines $
        [ "You are a configuration advisor for Fisher, an automated theorem proving and formalization agent."
        , "Inspect the user's redacted environment snapshot and optional goal, then recommend safe persistent config.yaml updates."
        , ""
        , "Respond ONLY with a single JSON object (no markdown fences, no commentary outside JSON) with this exact shape:"
        , "{"
        , "  \"summary\": \"<1-2 sentence rationale for the overall recommendation>\","
        , "  \"changes\": ["
        , "    {\"key\": \"<exact allow-listed key>\", \"value\": <typed JSON value>, \"reason\": \"<concise per-key rationale>\"}"
        , "  ]"
        , "}"
        , ""
        , "Strict rules:"
        , "- Propose ONLY keys from the allow-list below. Never propose credentials, .env keys, api_key, base_url, custom_providers, terminal.*, model, or provider."
        , "- Match each key's exact JSON type, bounds, or allowed enum values."
        , "- Omit any key whose current effective value already matches what you would recommend."
        , "- If the current configuration already fits well, return \"changes\": [] with a brief summary."
        , ""
        , "Tuning guidance:"
        , "- Small or local models (e.g. Ollama/vLLM/llama.cpp on loopback): prefer fisher.tool_calling=\"two_stage\", fisher.loop_hygiene=true, and fisher.tools.deferred=true when tool schemas crowd the context window."
        , "- Long multi-lemma proofs on frontier models: consider fisher.context=\"clm\" or \"rlm\", fisher.spill_store=true, higher agent.max_turns, and fisher.drift.enabled / fisher.drift.gate.enabled / fisher.search.stall_rde for drift/stall protection."
        , "- Tight token budgets: keep compression.enabled=true with a lower compression.threshold (e.g. 0.4-0.5), fisher.tools.deferred=true, and fisher.context=\"compress\" or \"clm\"."
        , "- SMT tools: keep fisher.smt.enabled=true when z3/cvc5 are useful, or disable if unwanted."
        , ""
        , "Allow-listed config.yaml keys:"
        ]
          <> map formatSpecLine allowedConfigSpecs

    formatSpecLine spec =
      "- "
        <> csKey spec
        <> " | type: "
        <> renderKind (csKind spec)
        <> " | default: "
        <> csDefaultNote spec
        <> " | "
        <> csDescription spec

    renderKind = \case
      AkBool -> "boolean"
      AkInt lo hi -> "integer (" <> T.pack (show lo) <> ".." <> T.pack (show hi) <> ")"
      AkDouble lo hi -> "number (" <> T.pack (show lo) <> ".." <> T.pack (show hi) <> ")"
      AkEnum opts -> "enum (" <> T.intercalate " | " (map (\o -> "\"" <> o <> "\"") opts) <> ")"

    snapshotPy :: PyVal
    snapshotPy =
      obj
        [ ("provider", str (asProvider snap))
        , ("model", str (asModel snap))
        , ("api_mode", str (asApiMode snap))
        , ("is_local_endpoint", PBool (asIsLocalEndpoint snap))
        , ( "custom_providers"
          , PList
              [ obj [("name", str (cpiName cp)), ("is_local", PBool (cpiIsLocal cp))]
              | cp <- asCustomProviders snap
              ]
          )
        , ("provers", PList (map str (asProvers snap)))
        , ("active_project", maybe PNull str (asActiveProject snap))
        , ("goal", maybe PNull str (asGoal snap))
        , ( "current_settings"
          , obj
              [ ( csKey spec
                , case lookup (csKey spec) (asCurrentValues snap) of
                    Just (Just v) -> fromAeson v
                    _ -> str ("default: " <> csDefaultNote spec)
                )
              | spec <- allowedConfigSpecs
              ]
          )
        ]

    userPrompt =
      T.unlines
        [ "Environment snapshot (redacted):"
        , dumpsIndent False 2 snapshotPy
        , ""
        , "Recommend safe config.yaml updates for this setup and goal."
        ]

-- | Parse a raw LLM text response and validate every proposed change against
-- 'allowedConfigSpecs' and the merged configuration @cfg@.
--
-- Returns 'Left' on malformed JSON or invalid top-level structure.
-- Otherwise returns 'Right' with valid non-no-op updates in 'apChanges' and
-- every rejected entry (unknown key, wrong type, fractional int, out of bounds,
-- non-finite number, empty reason) quarantined in 'apRejected'.
parseAndValidateProposal :: Value -> Text -> Either Text AutoProposal
parseAndValidateProposal cfg rawText = do
  let cleaned = stripEnvelope rawText
  pyVal <- case loads (TE.encodeUtf8 cleaned) of
    Left err -> Left ("Invalid JSON in model response: " <> T.pack err)
    Right v -> Right v
  case validateSchema topLevelProposalSchema pyVal of
    Just schemaErr -> Left ("Invalid proposal structure: " <> schemaErr)
    Nothing -> pure ()
  (summary, rawChanges) <- extractTopLevel pyVal
  let (validReversed, rejectedReversed) = foldl' step ([], []) rawChanges
      dedupedValid = dedupeValid (reverse validReversed)
      rejected = reverse rejectedReversed
      changes = mapMaybe toProposedChange dedupedValid
  Right
    AutoProposal
      { apSummary = summary
      , apChanges = changes
      , apRejected = rejected
      }
  where
    extractTopLevel (PDict kvs) = do
      summary <- case lookup "summary" kvs of
        Just (PStr s) ->
          let trimmed = T.strip s
           in if T.null trimmed
                then Left "Proposal summary must be non-empty."
                else Right trimmed
        _ -> Left "Proposal is missing string field \"summary\"."
      rawItems <- case lookup "changes" kvs of
        Just (PList xs) -> traverse extractItem xs
        _ -> Left "Proposal is missing array field \"changes\"."
      Right (summary, rawItems)
    extractTopLevel _ = Left "Model response must be a JSON object."

    extractItem (PDict ikvs) = do
      k <- case lookup "key" ikvs of
        Just (PStr s) -> Right s
        _ -> Left "Each change entry must have a string \"key\"."
      v <- case lookup "value" ikvs of
        Just val -> Right val
        Nothing -> Left "Each change entry must have a \"value\"."
      r <- case lookup "reason" ikvs of
        Just (PStr s) -> Right s
        _ -> Left "Each change entry must have a string \"reason\"."
      Right (k, v, r)
    extractItem _ = Left "Each entry in \"changes\" must be a JSON object."

    specByKey k = case filter ((== k) . csKey) allowedConfigSpecs of
      (s : _) -> Just s
      [] -> Nothing

    step (valids, rejects) (key, rawVal, reason) =
      case specByKey key of
        Nothing ->
          (valids, (key, "unknown or disallowed configuration key") : rejects)
        Just spec ->
          case validateValue (csKind spec) rawVal of
            Left why -> (valids, (key, why) : rejects)
            Right aesonVal ->
              let cleanReason = T.strip reason
               in if T.null cleanReason
                    then (valids, (key, "reason must be non-empty") : rejects)
                    else ((spec, aesonVal, cleanReason) : valids, rejects)

    dedupeValid :: [(ConfigSpec, Value, Text)] -> [(ConfigSpec, Value, Text)]
    dedupeValid = foldl' insertOrReplace []
      where
        insertOrReplace acc item@(spec, _, _)
          | any (\(s, _, _) -> csKey s == csKey spec) acc =
              [if csKey s == csKey spec then item else x | x@(s, _, _) <- acc]
          | otherwise = acc <> [item]

    toProposedChange (spec, newVal, reason) =
      let oldVal = nonNull (getPath (csPath spec) cfg)
          effectiveOld = oldVal <|> csDefault spec
       in if effectiveOld == Just newVal
            then Nothing
            else
              Just
                ProposedChange
                  { pcKey = csKey spec
                  , pcPath = csPath spec
                  , pcOld = oldVal
                  , pcDefaultNote = csDefaultNote spec
                  , pcNew = newVal
                  , pcReason = reason
                  }

-- | Strip leading @<think>...</think>@ blocks and optional outer markdown
-- code fences from a model response.
stripEnvelope :: Text -> Text
stripEnvelope = stripCodeFence . stripLeadingThinks
  where
    asciiLower = T.map (\c -> if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)

    stripLeadingThinks t =
      let s = T.strip t
          lower = asciiLower s
       in if "<think>" `T.isPrefixOf` lower
            then
              let afterOpen = T.drop (T.length "<think>") s
                  afterOpenLower = asciiLower afterOpen
                  (beforeClose, restLower) = T.breakOn "</think>" afterOpenLower
               in if T.null restLower
                    then s
                    else
                      let consumed = T.length beforeClose + T.length "</think>"
                       in stripLeadingThinks (T.drop consumed afterOpen)
            else s

    stripCodeFence t =
      let s = T.strip t
       in if "```" `T.isPrefixOf` s
            then
              let afterTicks = T.drop 3 s
                  (_, afterFirstNl) = T.breakOn "\n" afterTicks
               in if T.null afterFirstNl
                    then s
                    else
                      let body = T.drop 1 afterFirstNl
                          trimmedBody = T.stripEnd body
                       in if "```" `T.isSuffixOf` trimmedBody
                            then T.strip (T.dropEnd 3 trimmedBody)
                            else s
            else s

validateValue :: AllowedKind -> PyVal -> Either Text Value
validateValue kind val = case kind of
  AkBool -> case val of
    PBool b -> Right (Bool b)
    _ -> Left ("expected boolean, got " <> pyValTypeName val)
  AkInt lo hi -> case val of
    PInt n
      | n >= lo && n <= hi -> Right (Number (fromInteger n))
      | otherwise -> Left ("integer " <> T.pack (show n) <> " out of range [" <> T.pack (show lo) <> ", " <> T.pack (show hi) <> "]")
    PFloat d
      | isNaN d || isInfinite d -> Left "expected finite integer, got non-finite number"
      | d /= fromIntegral (truncate d :: Integer) ->
          Left ("expected integer, got fractional number " <> T.pack (show d))
      | otherwise ->
          let n = truncate d :: Integer
           in if n >= lo && n <= hi
                then Right (Number (fromInteger n))
                else Left ("integer " <> T.pack (show n) <> " out of range [" <> T.pack (show lo) <> ", " <> T.pack (show hi) <> "]")
    _ -> Left ("expected integer, got " <> pyValTypeName val)
  AkDouble lo hi -> case val of
    PInt n ->
      let r = toRational n
       in if r >= toRational lo && r <= toRational hi
            then Right (Number (fromFloatDigits (fromIntegral n :: Double)))
            else Left ("number " <> T.pack (show n) <> " out of range [" <> T.pack (show lo) <> ", " <> T.pack (show hi) <> "]")
    PFloat d
      | isNaN d || isInfinite d -> Left "expected finite number, got non-finite number"
      | d < lo || d > hi ->
          Left ("number " <> T.pack (show d) <> " out of range [" <> T.pack (show lo) <> ", " <> T.pack (show hi) <> "]")
      | otherwise -> Right (Number (fromFloatDigits d))
    _ -> Left ("expected number, got " <> pyValTypeName val)
  AkEnum opts -> case val of
    PStr s
      | s `elem` opts -> Right (String s)
      | otherwise -> Left ("value \"" <> s <> "\" is not one of: " <> T.intercalate ", " opts)
    _ -> Left ("expected string enum [" <> T.intercalate ", " opts <> "], got " <> pyValTypeName val)

pyValTypeName :: PyVal -> Text
pyValTypeName = \case
  PNull -> "null"
  PBool _ -> "boolean"
  PInt _ -> "integer"
  PFloat _ -> "number"
  PStr _ -> "string"
  PList _ -> "array"
  PDict _ -> "object"

-- | Render a human-readable summary, before -> after diff lines with reasons,
-- and any rejected entries.
renderProposalLines :: AutoProposal -> [Text]
renderProposalLines prop =
  ["Summary: " <> apSummary prop]
    <> changeLines
    <> rejectedLines
  where
    changeLines
      | null (apChanges prop) =
          if null (apRejected prop) then ["No changes proposed."] else []
      | otherwise =
          ""
            : "Proposed changes:"
            : concatMap renderChange (apChanges prop)

    renderChange c =
      let oldRendered = case pcOld c of
            Just v -> formatValue v
            Nothing -> "(default: " <> pcDefaultNote c <> ")"
          newRendered = formatValue (pcNew c)
       in [ "  " <> pcKey c <> ": " <> oldRendered <> " -> " <> newRendered
          , "    reason: " <> pcReason c
          ]

    rejectedLines
      | null (apRejected prop) = []
      | otherwise =
          ""
            : "Rejected entries:"
            : ["  " <> k <> ": " <> why | (k, why) <- apRejected prop]

formatValue :: Value -> Text
formatValue = \case
  Bool True -> "true"
  Bool False -> "false"
  String s -> s
  Null -> "null"
  Number n -> case floatingOrInteger n :: Either Double Integer of
    Right i -> T.pack (show i)
    Left d -> T.pack (show d)
  other -> TE.decodeUtf8 (BL.toStrict (A.encode other))

-- | Render a validated 'AutoProposal' as JSON for @--json@ output.
proposalToJson :: Bool -> AutoProposal -> Value
proposalToJson applied prop =
  A.object
    [ "ok" .= True
    , "summary" .= apSummary prop
    , "changes" .= map changeToJson (apChanges prop)
    , "rejected" .= map rejectedToJson (apRejected prop)
    , "applied" .= applied
    ]
  where
    changeToJson c =
      A.object
        [ "key" .= pcKey c
        , "old" .= pcOld c
        , "default" .= pcDefaultNote c
        , "new" .= pcNew c
        , "reason" .= pcReason c
        ]

-- | Render a fatal error or unrecovered validation rejection as JSON for @--json@.
errorToJson :: Text -> [(Text, Text)] -> Value
errorToJson err rejected =
  A.object
    [ "ok" .= False
    , "error" .= err
    , "applied" .= False
    , "rejected" .= map rejectedToJson rejected
    ]

rejectedToJson :: (Text, Text) -> Value
rejectedToJson (k, why) =
  A.object
    [ "key" .= k
    , "reason" .= why
    ]
