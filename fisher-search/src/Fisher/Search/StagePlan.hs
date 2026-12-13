-- | Typed, bounded between-stage planner for multi-stage Wake/Sleep proof
-- search campaigns ("Fisher.Search.StagePlan").
--
-- Produces a deterministic 'StagePlan' offline via 'heuristicStagePlan', or
-- optionally refines it via a single schema-validated, deterministically
-- clamped LLM call ('planNextStage' + 'parseAndClampStagePlan').
--
-- Hard stop conditions (all goals proved, max cycles reached, time budget
-- under 60s, USD cap exhausted, or trailing idle stagnation) are enforced
-- unconditionally by both 'heuristicStagePlan' and 'clampStagePlan', so an
-- LLM planner can never override campaign safety or budget bounds.
module Fisher.Search.StagePlan
  ( StageMode (..)
  , renderStageMode
  , parseStageMode
  , StageSummary (..)
  , StageContext (..)
  , StagePlan (..)
  , stagePlanResponseSchema
  , heuristicStagePlan
  , buildStagePlanPrompt
  , clampStagePlan
  , parseAndClampStagePlan
  , planNextStage
  ) where

import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Data.Aeson (ToJSON (..), object, (.=))
import qualified Data.Aeson as A
import Data.List (sortOn)
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Numeric (showFFloat)

import Fisher.JsonSchema (validateSchema)
import Fisher.Learn.Mine (MineReport (..))
import Fisher.Learn.Sleep (ProjectSleepSummary (..))
import Fisher.Py.Value (PyVal (..), dumpsIndent, loads, obj, str)
import Fisher.Redact (redactSensitiveText)
import Fisher.Role.AtcGate (AtcGateMode (..), parseAtcGateMode, renderAtcGateMode)
import Fisher.Task.Dials (BehaviorDials (..), DialLevel (..), parseDial, renderDial)

-- | Search orchestration mode for a Wake stage.
data StageMode
  = StageFlat
  | StageGraph
  deriving (Eq, Show)

-- | Canonical lowercase rendering of 'StageMode'.
renderStageMode :: StageMode -> Text
renderStageMode = \case
  StageFlat -> "flat"
  StageGraph -> "graph"

-- | Parse @"flat"@ or @"graph"@ case-insensitively.
parseStageMode :: Text -> Either Text StageMode
parseStageMode raw = case T.toLower (T.strip raw) of
  "flat" -> Right StageFlat
  "graph" -> Right StageGraph
  _ -> Left ("invalid stage mode " <> T.pack (show raw) <> " (expected flat or graph)")

instance ToJSON StageMode where
  toJSON = A.String . renderStageMode
  toEncoding = A.toEncoding . renderStageMode

-- | Compact outcome summary of one completed Wake stage.
data StageSummary = StageSummary
  { ssCycle :: !Int
  , ssMode :: !StageMode
  , ssAttemptedGoals :: !Int
  , ssClosedGoals :: ![Text]
  , ssRemainingGoals :: ![Text]
  , ssElapsedSecs :: !Double
  , ssSpentUsd :: !Double
  , ssDriftRde :: !(Maybe Double)
  , ssDriftRc :: !(Maybe Double)
  }
  deriving (Eq, Show)

instance ToJSON StageSummary where
  toJSON s =
    object
      [ "cycle" .= ssCycle s
      , "mode" .= ssMode s
      , "attempted_goals" .= ssAttemptedGoals s
      , "closed_goals" .= ssClosedGoals s
      , "remaining_goals" .= ssRemainingGoals s
      , "elapsed_secs" .= ssElapsedSecs s
      , "spent_usd" .= ssSpentUsd s
      , "drift_rde" .= ssDriftRde s
      , "drift_rc" .= ssDriftRc s
      ]

-- | Full planning context supplied between Sleep and the next Wake stage.
data StageContext = StageContext
  { scNextCycle :: !Int
  , scMaxCycles :: !Int
  , scMaxIdleCycles :: !Int
  , scDefaultStageMinutes :: !Int
  , scRemainingSecs :: !Double
  , scRemainingCapUsd :: !(Maybe Double)
  , scOpenGoals :: ![(Text, Int)]
  -- ^ @(goalName, statementCharLength)@ for deterministic shortest-first ordering
  , scHistory :: ![StageSummary]
  , scLastSleep :: !(Maybe ProjectSleepSummary)
  , scCurrentMode :: !StageMode
  , scCurrentDials :: !BehaviorDials
  , scGraphAllowed :: !Bool
  -- ^ 'False' when the user restricted backends to non-native only or passed @--one-per-goal@
  }
  deriving (Eq, Show)

instance ToJSON StageContext where
  toJSON c =
    object
      [ "next_cycle" .= scNextCycle c
      , "max_cycles" .= scMaxCycles c
      , "max_idle_cycles" .= scMaxIdleCycles c
      , "default_stage_minutes" .= scDefaultStageMinutes c
      , "remaining_secs" .= scRemainingSecs c
      , "remaining_cap_usd" .= scRemainingCapUsd c
      , "open_goals" .= [object ["name" .= g, "statement_chars" .= n] | (g, n) <- scOpenGoals c]
      , "history" .= scHistory c
      , "last_sleep" .= scLastSleep c
      , "current_mode" .= scCurrentMode c
      , "current_dials" .= scCurrentDials c
      , "graph_allowed" .= scGraphAllowed c
      ]

-- | Concrete plan for the next Wake stage (or early termination).
data StagePlan = StagePlan
  { spMode :: !StageMode
  , spDials :: !BehaviorDials
  , spAtcGate :: !(Maybe AtcGateMode)
  , spStallRde :: !(Maybe Double)
  , spStageMinutes :: !Int
  , spFocusGoals :: ![Text]
  , spStop :: !(Maybe Text)
  , spRationale :: !Text
  , spSource :: !Text
  -- ^ @"heuristic"@ | @"llm"@
  }
  deriving (Eq, Show)

instance ToJSON StagePlan where
  toJSON p =
    object
      [ "mode" .= spMode p
      , "dials" .= spDials p
      , "atc_gate" .= fmap renderAtcGateMode (spAtcGate p)
      , "stall_rde" .= spStallRde p
      , "stage_minutes" .= spStageMinutes p
      , "focus_goals" .= spFocusGoals p
      , "stop" .= spStop p
      , "rationale" .= spRationale p
      , "source" .= spSource p
      ]

-- | Strict JSON Schema validated via 'Fisher.JsonSchema.validateSchema' for
-- optional LLM-assisted between-stage planning (@--plan-llm@).
stagePlanResponseSchema :: PyVal
stagePlanResponseSchema =
  obj
    [ ("type", str "object")
    , ("additionalProperties", PBool False)
    , ( "properties"
      , obj
          [ ("mode", obj [("type", str "string"), ("enum", PList [str "flat", str "graph"])])
          , ( "dials"
            , obj
                [ ("type", str "object")
                , ("additionalProperties", PBool False)
                , ( "properties"
                  , obj
                      [ ("curiosity", dialSchema)
                      , ("parallelism", dialSchema)
                      , ("independence", dialSchema)
                      ]
                  )
                , ("required", PList [str "curiosity", str "parallelism", str "independence"])
                ]
            )
          , ("atc_gate", obj [("type", PList [str "string", str "number", str "null"])])
          , ("stall_rde", obj [("type", PList [str "number", str "null"])])
          , ("stage_minutes", obj [("type", str "integer"), ("minimum", PInt 1)])
          , ("focus_goals", obj [("type", str "array"), ("items", obj [("type", str "string")])])
          , ("stop", obj [("type", PList [str "string", str "null"])])
          , ("rationale", obj [("type", str "string"), ("minLength", PInt 1)])
          ]
      )
    , ("required", PList [str "mode", str "dials", str "stage_minutes", str "focus_goals", str "rationale"])
    ]
  where
    dialSchema = obj [("type", str "string"), ("enum", PList [str "low", str "medium", str "high"])]

-- | Deterministic, zero-LLM between-stage planner.
heuristicStagePlan :: StageContext -> StagePlan
heuristicStagePlan ctx =
  case hardStopReason ctx of
    Just (reason, why) ->
      StagePlan
        { spMode = if scGraphAllowed ctx then scCurrentMode ctx else StageFlat
        , spDials = scCurrentDials ctx
        , spAtcGate = Nothing
        , spStallRde = Nothing
        , spStageMinutes = defaultMinutes
        , spFocusGoals = focusGoals
        , spStop = Just reason
        , spRationale = why
        , spSource = "heuristic"
        }
    Nothing ->
      let nextMode
            | not (scGraphAllowed ctx) = StageFlat
            | scCurrentMode ctx == StageFlat && not (null (scHistory ctx)) = StageGraph
            | otherwise = scCurrentMode ctx
          escalated = scCurrentMode ctx == StageFlat && nextMode == StageGraph
          (mRde, mRc) = latestDrift ctx
          highDrift =
            maybe False (\r -> not (isNaN r) && r >= 0.45) mRde
              || maybe False (\c -> not (isNaN c) && c < 85.0) mRc
          prevStalledGraph = case lastMaybe (scHistory ctx) of
            Just st -> ssMode st == StageGraph && null (ssClosedGoals st)
            Nothing -> False
          (dials', mAtcGate, mStallRde, tuningNote)
            | highDrift =
                ( (scCurrentDials ctx) {bdIndependence = DialLow}
                , Just (AtcGateTau 0.20)
                , Just 0.45
                , "tightening guardrails (independence=low, atc_gate=0.20, stall_rde=0.45) due to elevated role drift"
                )
            | prevStalledGraph && nextMode == StageGraph =
                let cur' = stepUpDial (bdCuriosity (scCurrentDials ctx))
                 in ( (scCurrentDials ctx) {bdCuriosity = cur'}
                    , Just AtcGateAuto
                    , Nothing
                    , "raising curiosity to " <> renderDial cur' <> " after stalled graph stage with low drift"
                    )
            | otherwise =
                ( scCurrentDials ctx
                , Nothing
                , Nothing
                , "keeping current behavior dials"
                )
          modeNote =
            if escalated
              then "escalating flat -> graph to decompose remaining open goals"
              else "running in " <> renderStageMode nextMode <> " mode"
          rationale =
            "Cycle "
              <> tshow (scNextCycle ctx)
              <> "/"
              <> tshow (scMaxCycles ctx)
              <> ": "
              <> modeNote
              <> "; "
              <> tuningNote
              <> "; prioritizing "
              <> tshow (length focusGoals)
              <> " open goal(s) shortest-first for "
              <> tshow defaultMinutes
              <> "m."
       in StagePlan
            { spMode = nextMode
            , spDials = dials'
            , spAtcGate = mAtcGate
            , spStallRde = mStallRde
            , spStageMinutes = defaultMinutes
            , spFocusGoals = focusGoals
            , spStop = Nothing
            , spRationale = rationale
            , spSource = "heuristic"
            }
  where
    focusGoals = orderedOpenGoals ctx
    defaultMinutes = max 1 (min (scDefaultStageMinutes ctx) (maxBudgetMinutes ctx))

-- | Build strictly redacted @(systemPrompt, userPrompt)@ for optional
-- LLM-assisted between-stage planning (@--plan-llm@).
buildStagePlanPrompt :: StageContext -> (Text, Text)
buildStagePlanPrompt ctx = (systemPrompt, userPrompt)
  where
    systemPrompt =
      T.unlines
        [ "You are the between-stage campaign planner for Fisher, an automated Lean 4 proof search agent."
        , "Inspect the redacted campaign state below and plan the next Wake search stage."
        , ""
        , "Respond ONLY with a single JSON object (no markdown fences, no commentary outside JSON) with this exact shape:"
        , "{"
        , "  \"mode\": \"flat\" | \"graph\","
        , "  \"dials\": {\"curiosity\": \"low\"|\"medium\"|\"high\", \"parallelism\": \"low\"|\"medium\"|\"high\", \"independence\": \"low\"|\"medium\"|\"high\"},"
        , "  \"atc_gate\": \"off\" | \"auto\" | <positive number> | null,"
        , "  \"stall_rde\": <number in [0.05, 2.00]> | null,"
        , "  \"stage_minutes\": <integer >= 1>,"
        , "  \"focus_goals\": [\"<exact goal name from open_goals>\"],"
        , "  \"stop\": null | \"diminishing_returns\","
        , "  \"rationale\": \"<concise 1-2 sentence rationale>\""
        , "}"
        , ""
        , "Strict rules:"
        , "- Only choose goal names that appear verbatim in open_goals; list highest-priority (typically shortest) goals first."
        , "- If graph_allowed is false, mode MUST be \"flat\"."
        , "- Keep stage_minutes >= 1 and within floor(remaining_secs / 60)."
        , "- Tighten independence to \"low\", atc_gate to 0.20, and stall_rde to 0.45 when drift_rde >= 0.45 or drift_rc < 85.0 (0..100 scale)."
        , "- Do not treat null drift (0 turns) as high drift."
        ]

    contextPy :: PyVal
    contextPy =
      obj
        [ ("next_cycle", PInt (fromIntegral (scNextCycle ctx)))
        , ("max_cycles", PInt (fromIntegral (scMaxCycles ctx)))
        , ("max_idle_cycles", PInt (fromIntegral (scMaxIdleCycles ctx)))
        , ("default_stage_minutes", PInt (fromIntegral (scDefaultStageMinutes ctx)))
        , ("remaining_secs", PFloat (scRemainingSecs ctx))
        , ("remaining_cap_usd", maybe PNull PFloat (scRemainingCapUsd ctx))
        , ("current_mode", str (renderStageMode (scCurrentMode ctx)))
        , ( "current_dials"
          , obj
              [ ("curiosity", str (renderDial (bdCuriosity (scCurrentDials ctx))))
              , ("parallelism", str (renderDial (bdParallelism (scCurrentDials ctx))))
              , ("independence", str (renderDial (bdIndependence (scCurrentDials ctx))))
              ]
          )
        , ("graph_allowed", PBool (scGraphAllowed ctx))
        , ( "open_goals"
          , PList
              [ obj
                  [ ("name", str (redactSensitiveText g))
                  , ("statement_chars", PInt (fromIntegral len))
                  ]
              | (g, len) <- sortOn (\(name, n) -> (n, name)) (scOpenGoals ctx)
              ]
          )
        , ( "history"
          , PList
              [ obj
                  [ ("cycle", PInt (fromIntegral (ssCycle s)))
                  , ("mode", str (renderStageMode (ssMode s)))
                  , ("attempted_goals", PInt (fromIntegral (ssAttemptedGoals s)))
                  , ("closed_goals", PList (map (str . redactSensitiveText) (ssClosedGoals s)))
                  , ("remaining_count", PInt (fromIntegral (length (ssRemainingGoals s))))
                  , ("elapsed_secs", PFloat (ssElapsedSecs s))
                  , ("spent_usd", PFloat (ssSpentUsd s))
                  , ("drift_rde", maybe PNull PFloat (ssDriftRde s))
                  , ("drift_rc", maybe PNull PFloat (ssDriftRc s))
                  ]
              | s <- scHistory ctx
              ]
          )
        , ("last_sleep", maybe PNull sleepCountsPy (scLastSleep ctx))
        ]

    sleepCountsPy :: ProjectSleepSummary -> PyVal
    sleepCountsPy s =
      obj
        [ ("mined", maybe PNull (PInt . fromIntegral . mrMined) (pssMineReport s))
        , ("judged", maybe PNull (PInt . fromIntegral . mrJudged) (pssMineReport s))
        , ("unjudged", maybe PNull (PInt . fromIntegral . mrUnjudged) (pssMineReport s))
        , ("promoted", maybe PNull (PInt . fromIntegral . length . mrPromoted) (pssMineReport s))
        , ("retired", maybe PNull (PInt . fromIntegral . length . mrRetired) (pssMineReport s))
        , ("policy_change_count", PInt (fromIntegral (length (pssPolicyChanges s))))
        , ("drift_rde", maybe PNull PFloat (pssDriftRde s))
        , ("drift_rc", maybe PNull PFloat (pssDriftRc s))
        , ("drift_turns", PInt (fromIntegral (pssDriftTurns s)))
        , ("warning_count", PInt (fromIntegral (length (pssWarnings s))))
        ]

    userPrompt =
      T.unlines
        [ "Campaign state (redacted JSON):"
        , dumpsIndent False 2 contextPy
        , ""
        , "Return the StagePlan JSON object for the next stage."
        ]

-- | Deterministically enforce all safety invariants, budget bounds, valid
-- open-goal subsets, mode permissions, and hard stop rules on any 'StagePlan'.
clampStagePlan :: StageContext -> StagePlan -> StagePlan
clampStagePlan ctx plan =
  plan
    { spMode = if scGraphAllowed ctx then spMode plan else StageFlat
    , spAtcGate = sanitizeAtcGate (spAtcGate plan)
    , spStallRde = clampStallRde (spStallRde plan)
    , spStageMinutes = max 1 (min (maxBudgetMinutes ctx) (spStageMinutes plan))
    , spFocusGoals = focusGoals'
    , spStop = stop'
    }
  where
    openSet = Set.fromList (map fst (scOpenGoals ctx))
    validGoals = dedupText [g | g <- spFocusGoals plan, Set.member g openSet]
    focusGoals' =
      if null validGoals
        then orderedOpenGoals ctx
        else validGoals

    stop' = case hardStopReason ctx of
      Just (reason, _) -> Just reason
      Nothing -> case spStop plan of
        Just s ->
          let trimmed = T.strip s
           in if T.null trimmed then Nothing else Just trimmed
        Nothing -> Nothing

    sanitizeAtcGate = \case
      Just (AtcGateTau t) | isNaN t || isInfinite t || t <= 0 -> Nothing
      other -> other

    clampStallRde = \case
      Nothing -> Nothing
      Just d
        | isNaN d || isInfinite d -> Nothing
        | otherwise -> Just (max 0.05 (min 2.00 d))

-- | Strip optional leading @<think>...</think>@ blocks and markdown code
-- fences, parse JSON, validate against 'stagePlanResponseSchema', decode into
-- 'StagePlan' with @spSource = "llm"@, and enforce 'clampStagePlan'.
parseAndClampStagePlan :: StageContext -> Text -> Either Text StagePlan
parseAndClampStagePlan ctx rawText = do
  let cleaned = stripEnvelope rawText
  pyVal <- case loads (TE.encodeUtf8 cleaned) of
    Left err -> Left ("invalid JSON in stage plan response: " <> T.pack err)
    Right v -> Right v
  case validateSchema stagePlanResponseSchema pyVal of
    Just schemaErr -> Left ("invalid stage plan structure: " <> schemaErr)
    Nothing -> pure ()
  plan <- decodeStagePlan pyVal
  Right (clampStagePlan ctx plan)

-- | Plan the next Wake stage. When the LLM callback is 'Nothing' OR a
-- deterministic hard stop rule already holds, returns 'heuristicStagePlan'
-- immediately without invoking the LLM. Otherwise invokes the LLM once,
-- validates and clamps its reply via 'parseAndClampStagePlan', and falls back
-- cleanly to 'heuristicStagePlan' on any transport, exception, or parse error.
planNextStage :: Maybe (Text -> Text -> IO (Either Text Text)) -> StageContext -> IO StagePlan
planNextStage mCallLlm ctx =
  let heur = heuristicStagePlan ctx
   in if isJust (spStop heur)
        then pure heur
        else case mCallLlm of
          Nothing -> pure heur
          Just callLlm -> do
            let (sysPrompt, userPrompt) = buildStagePlanPrompt ctx
            eReply <- try @SomeException (callLlm sysPrompt userPrompt)
            case eReply of
              Left e
                | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
                | otherwise ->
                    pure (withFallback heur (T.pack (displayException e)))
              Right (Left err) ->
                pure (withFallback heur err)
              Right (Right raw) ->
                case parseAndClampStagePlan ctx raw of
                  Right plan -> pure plan
                  Left err -> pure (withFallback heur err)
  where
    withFallback heur why =
      heur
        { spRationale =
            spRationale heur <> " (LLM planner fallback: " <> T.take 200 why <> ")"
        }

-- ---------------------------------------------------------------------------
-- Internal helpers

hardStopReason :: StageContext -> Maybe (Text, Text)
hardStopReason ctx
  | null (scOpenGoals ctx) =
      Just ("all_goals_proved", "All open goals have been proved.")
  | scNextCycle ctx > scMaxCycles ctx =
      Just
        ( "max_cycles_reached"
        , "Reached maximum configured cycles (" <> tshow (scMaxCycles ctx) <> ")."
        )
  | isNaN (scRemainingSecs ctx) || scRemainingSecs ctx < 60 =
      Just
        ( "budget_exhausted"
        , "Remaining campaign time budget (" <> fmt1 (scRemainingSecs ctx) <> "s) is under 60s."
        )
  | Just cap <- scRemainingCapUsd ctx
  , isNaN cap || cap <= 0 =
      Just ("cap_usd_exhausted", "Remaining campaign USD cap is exhausted.")
  | trailingIdleCount (scHistory ctx) >= max 1 (scMaxIdleCycles ctx) =
      Just
        ( "idle_stagnation"
        , "Reached "
            <> tshow (trailingIdleCount (scHistory ctx))
            <> " consecutive zero-progress stages (max_idle_cycles="
            <> tshow (max 1 (scMaxIdleCycles ctx))
            <> ")."
        )
  | otherwise = Nothing

trailingIdleCount :: [StageSummary] -> Int
trailingIdleCount = length . takeWhile (null . ssClosedGoals) . reverse

latestDrift :: StageContext -> (Maybe Double, Maybe Double)
latestDrift ctx = case scLastSleep ctx of
  Just s
    | isJust (pssDriftRde s) || isJust (pssDriftRc s) -> (pssDriftRde s, pssDriftRc s)
    | pssDriftTurns s == 0 -> (Nothing, Nothing)
  _ -> case lastMaybe (scHistory ctx) of
    Just st -> (ssDriftRde st, ssDriftRc st)
    Nothing -> (Nothing, Nothing)

orderedOpenGoals :: StageContext -> [Text]
orderedOpenGoals =
  dedupText . map fst . sortOn (\(name, len) -> (len, name)) . scOpenGoals

dedupText :: [Text] -> [Text]
dedupText = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

maxBudgetMinutes :: StageContext -> Int
maxBudgetMinutes ctx =
  let secs = scRemainingSecs ctx
   in if isNaN secs || isInfinite secs || secs <= 0
        then 1
        else max 1 (floor (secs / 60))

stepUpDial :: DialLevel -> DialLevel
stepUpDial = \case
  DialLow -> DialMedium
  DialMedium -> DialHigh
  DialHigh -> DialHigh

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe [x] = Just x
lastMaybe (_ : xs) = lastMaybe xs

decodeStagePlan :: PyVal -> Either Text StagePlan
decodeStagePlan = \case
  PDict kvs -> do
    mode <- case lookup "mode" kvs of
      Just (PStr s) -> parseStageMode s
      _ -> Left "missing string field \"mode\""
    dials <- case lookup "dials" kvs of
      Just (PDict dkvs) -> decodeDials dkvs
      _ -> Left "missing object field \"dials\""
    mAtcGate <- case lookup "atc_gate" kvs of
      Nothing -> Right Nothing
      Just PNull -> Right Nothing
      Just (PStr s) -> Just <$> parseAtcGateMode s
      Just (PInt n)
        | n > 0 -> Right (Just (AtcGateTau (fromIntegral n)))
        | otherwise -> Left "atc_gate number must be positive"
      Just (PFloat d)
        | isNaN d || isInfinite d || d <= 0 -> Left "atc_gate number must be positive and finite"
        | otherwise -> Right (Just (AtcGateTau d))
      _ -> Left "invalid field \"atc_gate\""
    mStallRde <- case lookup "stall_rde" kvs of
      Nothing -> Right Nothing
      Just PNull -> Right Nothing
      Just (PInt n) -> Right (Just (fromIntegral n))
      Just (PFloat d)
        | isNaN d || isInfinite d -> Left "stall_rde must be a finite number"
        | otherwise -> Right (Just d)
      _ -> Left "invalid field \"stall_rde\""
    stageMins <- case lookup "stage_minutes" kvs of
      Just (PInt n)
        | n >= 1 -> Right (fromInteger (min (toInteger (maxBound :: Int)) n))
        | otherwise -> Left "stage_minutes must be >= 1"
      Just (PFloat d)
        | not (isNaN d) && not (isInfinite d) && d == fromIntegral (truncate d :: Integer) && d >= 1 ->
            let n = truncate d :: Integer
             in Right (fromInteger (min (toInteger (maxBound :: Int)) n))
        | otherwise -> Left "stage_minutes must be a finite integer >= 1"
      _ -> Left "missing integer field \"stage_minutes\""
    focusGoals <- case lookup "focus_goals" kvs of
      Just (PList xs) -> traverse decodeStringItem xs
      _ -> Left "missing array field \"focus_goals\""
    mStop <- case lookup "stop" kvs of
      Nothing -> Right Nothing
      Just PNull -> Right Nothing
      Just (PStr s) ->
        let trimmed = T.strip s
         in Right (if T.null trimmed then Nothing else Just trimmed)
      _ -> Left "invalid field \"stop\""
    rationale <- case lookup "rationale" kvs of
      Just (PStr s) ->
        let trimmed = T.strip s
         in if T.null trimmed
              then Left "rationale must be non-empty"
              else Right trimmed
      _ -> Left "missing string field \"rationale\""
    Right
      StagePlan
        { spMode = mode
        , spDials = dials
        , spAtcGate = mAtcGate
        , spStallRde = mStallRde
        , spStageMinutes = stageMins
        , spFocusGoals = focusGoals
        , spStop = mStop
        , spRationale = rationale
        , spSource = "llm"
        }
  _ -> Left "stage plan response must be a JSON object"
  where
    decodeDials dkvs = do
      cur <- decodeDialField "curiosity" dkvs
      par <- decodeDialField "parallelism" dkvs
      ind <- decodeDialField "independence" dkvs
      Right (BehaviorDials cur par ind)

    decodeDialField k dkvs = case lookup k dkvs of
      Just (PStr s) -> parseDial s
      _ -> Left ("missing dial string field " <> k)

    decodeStringItem = \case
      PStr s -> Right s
      _ -> Left "focus_goals entries must be strings"

-- | Strip leading @<think>...</think>@ blocks (using length-preserving ASCII
-- lowercasing so multi-byte/expanding Unicode characters cannot shift slice
-- offsets) and optional outer markdown code fences.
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

fmt1 :: Double -> Text
fmt1 x
  | isNaN x || isInfinite x = T.pack (show x)
  | otherwise = T.pack (showFFloat (Just 1) x "")

tshow :: Show a => a -> Text
tshow = T.pack . show
