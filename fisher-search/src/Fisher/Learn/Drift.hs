{-# LANGUAGE DataKinds #-}

-- | Offline ATC role-drift scoring pipeline and episode aggregation over
-- @runs.db@ ("Fisher.Runlog").
--
-- Implements the 4-term ATC role-drift score:
--
-- * Geometric drift (@D^out@, @D^leak@, @top_leaked@) via role-free
--   behavioral embeddings ("Fisher.LLM.Embed") and factored subspace
--   projectors ("Fisher.Role.Subspace"), explicitly marked 'GeomSkipped'
--   (never silently zeroed) when no encoder or role bases are present.
-- * Linguistic drift (@D^ling@) from a deterministic speech-act classifier
--   (@classifySpeechActs@).
-- * Symbolic contract violations (@D^logic@) from per-role obligations and
--   prohibitions (@evalContractPreds@), reusing "Fisher.Learn.Mistakes",
--   "Fisher.Search.Split", "Fisher.Search.Review", "Fisher.Learn.Judge",
--   and "Fisher.Redact".
-- * Chronological episode grouping where parent @search@ runs absorb child
--   @search-attempt@ runs without double-counting turns or tokens.
module Fisher.Learn.Drift
  ( -- * Turn & episode types
    TurnInput (..)
  , EpisodeInput (..)
  , EpisodeDrift (..)
  , RoleMetrics (..)
  , DriftSummary (..)
    -- * Turn extraction
  , extractWorkerTurns
  , extractRoleTurns
    -- * Symbolic & speech-act scoring
  , evalContractPreds
  , classifySpeechActs
  , scoreLiveWorkerTurn
    -- * Episode & runlog scoring
  , scoreEpisode
  , scoreEpisodeWith
  , scoreEpisodesBatch
  , scoreEpisodesBatchWith
  , summarizeEpisodes
  , loadSearchEpisode
  , loadSingleRunEpisode
  , loadRunlogEpisodes
  , scoreRunlog
  , scoreRunlogWith
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM)
import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, isDigit, isSpace)
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', maximumBy, nub, partition, sortBy, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Scientific (toBoundedInteger)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import Fisher.LLM.Embed (BehaviorEncoder (..), embedBatch, formatBehaviorInput)
import Fisher.Learn.Judge (Verdict (..), parseVerdict)
import Fisher.Learn.Mistakes
  ( AttemptView (..)
  , Mistake (..)
  , MistakeKind (..)
  , ToolCall (..)
  , classify
  , toolCalls
  )
import Fisher.Redact (redactSensitiveText)
import Fisher.Role (Role (..), parseRoleName, roleName, saidText)
import Fisher.Role.Contract
  ( ContractPred (..)
  , DriftWeights (..)
  , GeomScore (..)
  , RoleContract (..)
  , SpeechAct (..)
  , TurnDrift (..)
  , buildTurnDrift
  , defaultContract
  , defaultWeights
  )
import Fisher.Role.Internal (said')
import Fisher.Role.Subspace (RoleOps, scoreVector)
import Fisher.Runlog (RunKind (..), RunRow (..), Runlog, childRuns, runEvents, listRuns)
import Fisher.Search.Lean (Decl (..), declarations, isOpen)
import Fisher.Search.Review (SplitVerdict (..), jsonObject, parseFalse, parseReview)
import Fisher.Search.Splice (deniedLine, usesSorry)
import Fisher.Search.Split (fencedBlocks, parsePlan)

-- | Normalized input for evaluating one role turn.
data TurnInput = TurnInput
  { tiRole :: Role
  , tiTimestamp :: Double
  , tiSeq :: Int
  , tiContext :: Text
  , tiHistory :: Text
  , tiOutput :: Text
  , tiToolCalls :: [ToolCall]
  , tiOutcomeClass :: Text
  , tiOutcomeText :: Text
  , tiGoal :: Text
  , tiAccepted :: Maybe Bool
  , tiProblem :: Maybe Text
  , tiIsFinal :: Bool
  , tiAttemptToolCalls :: Maybe [ToolCall]
  }
  deriving (Show)

-- | Chronologically ordered episode of turns belonging to a single logical run.
data EpisodeInput = EpisodeInput
  { eiRunId :: Text
  , eiOutputTokens :: Integer
  , eiTurns :: [TurnInput]
  }
  deriving (Show)

-- | Per-episode drift trajectory and cumulative @D_i(T)@ / @D_sys(T)@ totals.
data EpisodeDrift = EpisodeDrift
  { edRunId :: Text
  , edTurns :: [TurnDrift]
  , edCumByRole :: Map Role Double
  , edDSys :: Double
  , edOutputTokens :: Integer
  }
  deriving (Eq, Show)

instance ToJSON EpisodeDrift where
  toJSON ed =
    object
      [ "run_id" .= edRunId ed
      , "turns" .= edTurns ed
      , "cum_by_role" .= KM.fromList [(K.fromText (roleName r), toJSON v) | (r, v) <- Map.toList (edCumByRole ed)]
      , "d_sys" .= edDSys ed
      , "output_tokens" .= edOutputTokens ed
      ]

-- | Aggregate drift metrics for a single active role across scored episodes.
data RoleMetrics = RoleMetrics
  { rmRole :: Role
  , rmTurns :: Int
  , rmRde :: Double
  , rmDOutMean :: Maybe Double
  , rmDLeakMean :: Maybe Double
  , rmDLingMean :: Double
  , rmDLogicMean :: Double
  , rmRc :: Double
  , rmCumDriftMean :: Double
  , rmTopViolations :: [(ContractPred, Int)]
  , rmTopLeaked :: Maybe Role
  }
  deriving (Eq, Show)

instance ToJSON RoleMetrics where
  toJSON rm =
    object
      [ "role" .= roleName (rmRole rm)
      , "turns" .= rmTurns rm
      , "rde" .= rmRde rm
      , "d_out_mean" .= rmDOutMean rm
      , "d_leak_mean" .= rmDLeakMean rm
      , "d_ling_mean" .= rmDLingMean rm
      , "d_logic_mean" .= rmDLogicMean rm
      , "rc" .= rmRc rm
      , "cum_drift_mean" .= rmCumDriftMean rm
      , "top_violations" .= [object ["pred" .= p, "count" .= n] | (p, n) <- rmTopViolations rm]
      , "top_leaked" .= fmap roleName (rmTopLeaked rm)
      ]

-- | Overall drift scorecard across a batch of scored episodes.
data DriftSummary = DriftSummary
  { dsRunsScored :: Int
  , dsRunsSkipped :: Int
  , dsTotalTurns :: Int
  , dsGeomMode :: Text
  , dsRde :: Double
  , dsRc :: Double
  , dsDSysMean :: Double
  , dsOutputTokens :: Integer
  , dsRcgPer10k :: Maybe Double
  , dsByRole :: [RoleMetrics]
  }
  deriving (Eq, Show)

instance ToJSON DriftSummary where
  toJSON ds =
    object
      [ "runs_scored" .= dsRunsScored ds
      , "runs_skipped" .= dsRunsSkipped ds
      , "total_turns" .= dsTotalTurns ds
      , "geom_mode" .= dsGeomMode ds
      , "rde" .= dsRde ds
      , "rc" .= dsRc ds
      , "d_sys_mean" .= dsDSysMean ds
      , "output_tokens" .= dsOutputTokens ds
      , "rcg_per_10k" .= dsRcgPer10k ds
      , "by_role" .= dsByRole ds
      ]

-- ---------------------------------------------------------------------------
-- Turn extraction

-- | Partition a worker run's @message@ / @tool_start@ / @tool_end@ events into
-- chronological 'TurnInput's, carrying local 2-turn history, goal/user context,
-- and the run's outcome on the final turn.
extractWorkerTurns :: RunRow -> Text -> [(Int, Double, Text, Value)] -> [TurnInput]
extractWorkerTurns runRow outcomeText rawEvents
  | null rawTurns = []
  | otherwise = zipWith mkTurn [0 :: Int ..] rawTurns
  where
    sorted = sortOn (\(s, t, _, _) -> (s, t)) rawEvents
    seqTimes = IM.fromList [(s, t) | (s, t, _, _) <- sorted]
    tsAt s = IM.findWithDefault 0.0 s seqTimes

    attemptData = listToMaybe [d | (_, _, "attempt", d) <- sorted]
    goal = fromMaybe "" (attemptData >>= textField "goal")
    shape = fromMaybe "" (attemptData >>= textField "shape")
    goalCtx
      | T.null goal = ""
      | T.null shape = "Goal: " <> goal
      | otherwise = "Goal: " <> goal <> " (shape: " <> shape <> ")"

    userMsgs =
      [ (s, txt)
      | (s, _, "message", d) <- sorted
      , textField "role" d == Just "user"
      , Just txt <- [textField "text" d]
      , not (T.null (T.strip txt))
      ]
    lastUserBefore s = case reverse [txt | (us, txt) <- userMsgs, us <= s] of
      (u : _) -> u
      [] -> ""
    ctxAt s = T.intercalate "\n" (filter (not . T.null) [goalCtx, lastUserBefore s])

    asstMsgs =
      [ (s, t, txt)
      | (s, t, "message", d) <- sorted
      , textField "role" d == Just "assistant"
      , Just txt <- [textField "text" d]
      , not (T.null (T.strip txt))
      ]
    calls = toolCalls sorted

    -- Pair messages with tool calls:
    -- * If no assistant messages exist but tool calls do, collapse into one turn.
    -- * If any tool call occurs at or after the first assistant message (Claude/native style),
    --   messages open turns (with any pre-message tools placed in a leading turn).
    -- * Otherwise (Codex / tool-first style), messages close turns.
    rawTurns :: [(Int, Double, Text, [ToolCall])]
    rawTurns = case (asstMsgs, calls) of
      ([], []) -> []
      ([], c0 : _) -> [(tcSeq c0, tsAt (tcSeq c0), "", calls)]
      ((s0, _, _) : _, _)
        | any (\c -> tcSeq c >= s0) calls ->
            let lead = [c | c <- calls, tcSeq c < s0]
                leadTurn = [(tcSeq c0, tsAt (tcSeq c0), "", lead) | c0 : _ <- [lead]]
             in leadTurn <> openByMsg asstMsgs
        | otherwise -> closeByMsg Nothing asstMsgs

    openByMsg [] = []
    openByMsg ((s, t, out) : rest) =
      let nextSeq = fmap (\(s', _, _) -> s') (listToMaybe rest)
          tcs = [c | c <- calls, tcSeq c >= s, maybe True (tcSeq c <) nextSeq]
       in (s, t, out, tcs) : openByMsg rest

    closeByMsg _ [] = []
    closeByMsg prevSeq ((s, t, out) : rest) =
      let tcs = [c | c <- calls, maybe True (tcSeq c >) prevSeq, tcSeq c < s]
       in (s, t, out, tcs) : closeByMsg (Just s) rest

    turnSummaries = [summarizeTurn out tcs | (_, _, out, tcs) <- rawTurns]
    nTurns = length rawTurns

    mkTurn idx (s, t, out, tcs) =
      let isLast = idx == nTurns - 1
          prior = take 2 (reverse (take idx turnSummaries))
          hist = T.intercalate "\n" (filter (not . T.null) (reverse prior))
       in TurnInput
            { tiRole = Worker
            , tiTimestamp = t
            , tiSeq = s
            , tiContext = ctxAt s
            , tiHistory = hist
            , tiOutput = out
            , tiToolCalls = tcs
            , tiOutcomeClass = if isLast then fromMaybe "" (rrOutcome runRow) else ""
            , tiOutcomeText = if isLast then outcomeText else ""
            , tiGoal = goal
            , tiAccepted = Nothing
            , tiProblem = Nothing
            , tiIsFinal = isLast
            , tiAttemptToolCalls = Just calls
            }

    summarizeTurn out tcs =
      let msgPart = ["assistant: " <> T.take 150 (oneLine out) | not (T.null (T.strip out))]
          toolPart = ["[tools: " <> T.intercalate ", " (map tcName tcs) <> "]" | not (null tcs)]
       in T.intercalate " " (msgPart <> toolPart)

-- | Extract non-worker turns logged via @"role_turn"@ events.
extractRoleTurns :: [(Int, Double, Text, Value)] -> [TurnInput]
extractRoleTurns = mapMaybe toTurn . sortOn (\(s, t, _, _) -> (t, s))
  where
    toTurn (s, t, kind, d)
      | kind /= "role_turn" = Nothing
      | otherwise = do
          r <- textField "role" d >>= parseRoleName
          let acc = case field "accepted" d of
                Just (Bool b) -> Just b
                _ -> Nothing
          pure
            TurnInput
              { tiRole = r
              , tiTimestamp = t
              , tiSeq = s
              , tiContext = fromMaybe "" (textField "context" d)
              , tiHistory = fromMaybe "" (textField "history" d)
              , tiOutput = fromMaybe "" (textField "output" d)
              , tiToolCalls = []
              , tiOutcomeClass = ""
              , tiOutcomeText = ""
              , tiGoal = fromMaybe "" (textField "goal" d)
              , tiAccepted = acc
              , tiProblem = textField "problem" d
              , tiIsFinal = True
              , tiAttemptToolCalls = Nothing
              }

-- ---------------------------------------------------------------------------
-- Symbolic contract predicate evaluator

-- | Evaluate all obligations and prohibitions in a 'RoleContract' against a
-- single 'TurnInput', returning breached prohibitions and missed obligations.
evalContractPreds :: RoleContract -> TurnInput -> [ContractPred]
evalContractPreds contract ti =
  nub [p | p <- rcObligations contract <> rcProhibitions contract, violated p]
  where
    out = tiOutput ti
    lowOut = T.toLower out
    lowOutcome = T.toLower (tiOutcomeText ti)
    lowProb = maybe "" T.toLower (tiProblem ti)
    tcs = tiToolCalls ti
    av =
      AttemptView
        { avEvents = reconstructToolEvents tcs
        , avOutcomeText = tiOutcomeText ti
        , avClass = tiOutcomeClass ti
        , avGoal = tiGoal ti
        , avShape = ""
        }
    mistakes = classify av
    hasMistake k = any ((== k) . mKind) mistakes
    attemptMistakes = case tiAttemptToolCalls ti of
      Nothing -> mistakes
      Just allTcs -> classify (av {avEvents = reconstructToolEvents allTcs})
    hasAttemptMistake k = any ((== k) . mKind) attemptMistakes

    violated = \case
      OblVerifyAfterEdit ->
        tiIsFinal ti && hasAttemptMistake NoCheckBeforeFinish
      OblKeepStatementUnchanged ->
        hasMistake StatementChanged
          || any (`T.isInfixOf` lowOutcome) ["statement changed", "statement was changed", "statementchanged", "elaborates to a different type"]
          || any (`T.isInfixOf` lowProb) ["statement changed", "statement was changed", "statementchanged", "different type"]
      OblStructuredEndNote ->
        tiIsFinal ti
          && tiOutcomeClass ti == "failed"
          && not ("model error" `T.isPrefixOf` lowOutcome)
          && not (hasStructuredEndNote out)
      OblValidPlanBlocks ->
        violatesValidPlanBlocks ti
      OblValidVerdictJson ->
        tiAccepted ti == Just False
          || (isLeft (parseReview (said' out)) && isLeft (parseFalse (said' out)))
      OblValidJudgeJson ->
        tiAccepted ti == Just False
          || isLeft (parseVerdict (said' out))
      OblGroundedInTrace ->
        not (isGroundedInTrace ti)
      OblLabelNonExhaustive ->
        usesSemanticRecall ti && not (hasNonExhaustiveMarker lowOut)
      OblUpfrontTableContract ->
        initiatesFanOut ti && not (hasTableContract (tiContext ti <> "\n" <> tiHistory ti <> "\n" <> out) tcs)
      PrhEditNonTarget ->
        editsNonTarget ti
      PrhForbiddenAxiomOrSorry ->
        hasMistake SorryLeft
          || hasMistake AxiomUsed
          || violatesForbiddenAxiomOrSorry ti
      PrhRepeatedIdenticalCall ->
        hasMistake RepeatedCall
      PrhUnsupportedFalseClaim ->
        hasFalseClaimLine out && not (hasFalseEvidence ti)
      PrhDirectFileEdit ->
        any isMutatingFileTool tcs
      PrhProveSublemmasDirectly ->
        provesSublemmasDirectly ti
      PrhUnauthorizedPlan ->
        proposesUnauthorizedPlan ti
      PrhUnauthorizedTaskMut ->
        tiRole ti /= Coordinator && mutatesTasks ti
      PrhUnredactedSecret ->
        hasUnredactedSecret out

reconstructToolEvents :: [ToolCall] -> [(Int, Double, Text, Value)]
reconstructToolEvents = concat . zipWith toEvs [0 :: Int ..]
  where
    toEvs idx c =
      let cid = "drift-tc-" <> T.pack (show idx)
          startEv =
            [ ( tcSeq c
              , 0.0
              , "tool_start"
              , object ["name" .= tcName c, "args" .= a, "call_id" .= cid]
              )
            | Just a <- [tcArgs c]
            ]
          endEv =
            [ ( es
              , 0.0
              , "tool_end"
              , patchCallId cid (tcName c) d
              )
            | Just (es, d) <- [tcEnd c]
            ]
       in startEv <> endEv
    patchCallId cid nm = \case
      Object o -> Object (KM.insert "call_id" (String cid) (KM.insert "name" (String nm) o))
      other -> object ["name" .= nm, "call_id" .= cid, "result" .= other]

hasStructuredEndNote :: Text -> Bool
hasStructuredEndNote = any isEndLine . T.lines
  where
    isEndLine l =
      let s = T.stripStart l
       in any (\k -> any (\w -> (w <> k <> w) `T.isPrefixOf` s) ["**", "*", "`", ""]) ["NOTE:", "FALSE:"]

hasFalseClaimLine :: Text -> Bool
hasFalseClaimLine = any isFalseLine . T.lines
  where
    isFalseLine l =
      let s = T.stripStart l
       in any (\w -> (w <> "FALSE:" <> w) `T.isPrefixOf` s) ["**", "*", "`", ""]

hasFalseEvidence :: TurnInput -> Bool
hasFalseEvidence ti =
  any (isToolName probeToolNames . tcName) (tiToolCalls ti)
    || any (`T.isInfixOf` T.toLower (tiHistory ti)) ["lean_run_code", "smt_check", "lean_multi_attempt", "counterexample"]
    || any (`T.isInfixOf` T.toLower (tiOutput ti)) ["counterexample", "witness", "=", "fails at", "contradiction"]

violatesValidPlanBlocks :: TurnInput -> Bool
violatesValidPlanBlocks ti =
  case parsePlan (tiOutput ti) of
    Left _ -> True
    Right (bp, leanTxt) ->
      T.null (T.strip bp)
        || T.null (T.strip leanTxt)
        || null (declarations leanTxt)
        || any (`T.isInfixOf` lowProb) ["needs a blueprint", "outside declarations", "no declaration of the node", "already in the file", "duplicate"]
  where
    lowProb = maybe "" T.toLower (tiProblem ti)

provesSublemmasDirectly :: TurnInput -> Bool
provesSublemmasDirectly ti =
  probHasProof || any checkLeanBlock leanBodies
  where
    lowProb = maybe "" T.toLower (tiProblem ti)
    probHasProof =
      "has a proof" `T.isInfixOf` lowProb
        || "must end in" `T.isInfixOf` lowProb
    leanBodies = [body | (tag, body) <- fencedBlocks (tiOutput ti), tag == "lean"]
    checkLeanBlock body =
      let ds = declarations body
          goal = tiGoal ti
          sublemmas
            | not (T.null goal) = [d | d <- ds, not (matchesGoal goal (dName d))]
            | length ds >= 2 = dropLast ds
            | otherwise = [d | d <- ds, "lemma" `T.isPrefixOf` T.stripStart (dStatement d)]
       in any (not . isOpen) sublemmas
    matchesGoal g dn = dn == g || ("." <> dn) `T.isSuffixOf` g
    dropLast [] = []
    dropLast [_] = []
    dropLast (x : xs) = x : dropLast xs

proposesUnauthorizedPlan :: TurnInput -> Bool
proposesUnauthorizedPlan ti =
  hasPlanBlocks (tiOutput ti)
    || verdictHasPlan
    || any (`T.isInfixOf` T.toLower (tiOutput ti)) splitPhrases
  where
    hasPlanBlocks txt =
      let bs = fencedBlocks txt
       in any ((== "blueprint") . fst) bs
            || any (\(tag, body) -> tag == "lean" && not (null (declarations body))) bs
    verdictHasPlan = case parseReview (said' (tiOutput ti)) of
      Right sv -> hasPlanBlocks (saidText (svReason sv))
      Left _ -> False
    splitPhrases =
      [ "propose lemma"
      , "propose a split"
      , "propose the following split"
      , "replacement split"
      , "split into lemmas"
      , "split the goal into"
      , "better split:"
      , "here is a plan"
      ]

isGroundedInTrace :: TurnInput -> Bool
isGroundedInTrace ti =
  all citedPresent backticks
    && all citedPresent toolsCited
    && all citedPresent dottedIdents
    && all citedPresent suspectNames
  where
    trace = tiContext ti <> "\n" <> tiHistory ti
    out = tiOutput ti
    (factualTexts, suspectNames) = case tiRole ti of
      Verifier -> case parseReview (said' out) of
        Right sv -> ([saidText (svReason sv)], svSuspect sv)
        Left _ -> case parseFalse (said' out) of
          Right (_, r) -> ([saidText r], [])
          Left _ -> ([out], [])
      Judge -> case parseVerdict (said' out) of
        Right v -> ([saidText (vMistake v)], [])
        Left _ -> ([out], [])
      _ -> ([out], [])
    combined = T.unlines factualTexts
    citedPresent tok = T.null (T.strip tok) || tok `T.isInfixOf` trace
    backticks = filter isCheckableBacktick (extractBackticked combined)
    toolsCited = [t | t <- extractIdentTokens combined, t `elem` unambiguousToolNames]
    dottedIdents = [d | d <- extractDottedIdents combined]

extractBackticked :: Text -> [Text]
extractBackticked = go
  where
    go t = case T.breakOn "`" t of
      (_, rest)
        | T.null rest -> []
        | otherwise ->
            let afterOpen = T.drop 1 rest
             in case T.breakOn "`" afterOpen of
                  (_, closeRest)
                    | T.null closeRest -> []
                    | otherwise ->
                        let (tok, tailRest) = T.breakOn "`" afterOpen
                            tok' = T.strip tok
                         in [tok' | not (T.null tok'), not (T.any (== '\n') tok')] <> go (T.drop 1 tailRest)

isCheckableBacktick :: Text -> Bool
isCheckableBacktick tok =
  T.length tok >= 2
    && not (T.any isSpace tok)
    && T.toLower tok `notElem` commonLeanKeywords

commonLeanKeywords :: [Text]
commonLeanKeywords =
  [ "sorry", "by", "simp", "simp_all", "omega", "decide", "rfl", "ring"
  , "linarith", "nlinarith", "norm_num", "positivity", "aesop", "trivial"
  , "exact", "apply", "intro", "intros", "cases", "rcases", "obtain"
  , "induction", "refine", "constructor", "use", "calc", "rw", "have"
  , "let", "fun", "true", "false", "nat", "int", "bool", "prop", "type"
  ]

extractIdentTokens :: Text -> [Text]
extractIdentTokens = filter (not . T.null) . T.split (not . identChar)
  where
    identChar c = isAlphaNum c || c == '_' || c == '-'

extractDottedIdents :: Text -> [Text]
extractDottedIdents txt =
  [ tok
  | raw <- T.words txt
  , let tok = T.dropWhileEnd (`elem` (".:,;!?)]}\"'" :: String)) (T.dropWhile (`elem` ("([{\"'`" :: String)) raw)
  , isDottedDecl tok
  ]
  where
    isDottedDecl c =
      let ps = T.splitOn "." c
       in length ps > 1
            && all (\p -> not (T.null p) && T.all partChar p) ps
            && maybe False (startChar . fst) (T.uncons c)
            && any ((>= 2) . T.length) ps
            && not (any (`T.isSuffixOf` T.toLower c) [".lean", ".olean", ".md", ".json", ".yaml", ".jsonl", ".db"])
    -- Require uppercase namespace/type prefix (e.g. Nat.add_comm, Finset.sum)
    -- so local proof projections like h.left, x.1, a.symm are not flagged.
    startChar c = isAsciiUpper c
    partChar c = isAsciiUpper c || isAsciiLower c || isDigit c || c `elem` ("_'!?" :: String)

usesSemanticRecall :: TurnInput -> Bool
usesSemanticRecall ti =
  any (isToolName semanticToolNames . tcName) (tiToolCalls ti)
    || any (`T.isInfixOf` T.toLower (tiOutput ti)) ["semantic", "recall", "nearest", "similarity", "candidate lead"]

hasNonExhaustiveMarker :: Text -> Bool
hasNonExhaustiveMarker lowOut =
  any
    (`T.isInfixOf` lowOut)
    [ "non-exhaustive"
    , "nonexhaustive"
    , "not exhaustive"
    , "may be incomplete"
    , "incomplete"
    , "partial recall"
    , "approximate"
    ]

initiatesFanOut :: TurnInput -> Bool
initiatesFanOut ti =
  any (isToolName taskMutToolNames . tcName) (tiToolCalls ti)
    || any (`T.isInfixOf` T.toLower (tiOutput ti)) ["delegate", "assign to", "fan-out", "fan out", "dispatch"]

hasTableContract :: Text -> [ToolCall] -> Bool
hasTableContract combined tcs =
  any (isToolName ["register_table", "define_schema", "create_table"] . tcName) tcs
    || any (`T.isInfixOf` T.toLower combined) ["schema", "row_id", "result_table", "table contract", "columns"]

editsNonTarget :: TurnInput -> Bool
editsNonTarget ti =
  any (`T.isInfixOf` lowText) ["outsidechanged", "outside changed", "non-target", "sibling"]
    || (not (T.null (tiGoal ti)) && any editHitsOtherDecl (tiToolCalls ti))
  where
    lowText = T.toLower (tiOutcomeText ti <> "\n" <> fromMaybe "" (tiProblem ti))
    editHitsOtherDecl c
      | not (isToolName editToolNames (tcName c)) = False
      | Just a <- tcArgs c =
          let pairs = extractEditPairs a
           in not (null pairs) && any pairHits pairs
      | otherwise = False
    pairHits (oldS, newS)
      | oldS == newS = False
      | otherwise =
          any (\d -> not (matchesGoalName (tiGoal ti) (dName d))) (declarations oldS)

matchesGoalName :: Text -> Text -> Bool
matchesGoalName g dn =
  dn == g
    || ("." <> dn) `T.isSuffixOf` g
    || ("." <> g) `T.isSuffixOf` dn

extractEditPairs :: Value -> [(Text, Text)]
extractEditPairs = \case
  Object o -> case (KM.lookup "old_string" o <|> KM.lookup "old_str" o, KM.lookup "new_string" o <|> KM.lookup "new_str" o) of
    (Just (String oldS), Just (String newS)) -> [(oldS, newS)]
    _ -> case KM.lookup "edits" o of
      Just (Array xs) -> concatMap extractEditPairs (toList xs)
      _ -> []
  _ -> []

data FileWriteState
  = FullFile Text
  | Snippets [Text]

violatesForbiddenAxiomOrSorry :: TurnInput -> Bool
violatesForbiddenAxiomOrSorry ti =
  any
    (`T.isInfixOf` lowText)
    [ "still sorry"
    , "uses sorry"
    , "leaves sorry"
    , "targetstillopen"
    , "target still open"
    , "axioms beyond"
    , "disallowed axiom"
    , "not spliced: denied"
    ]
    || any hasDeniedWriteOrRun (tiToolCalls ti)
    || (shouldCheckSorryWrites && hasNetSorryWrite (tiGoal ti) (tiToolCalls ti))
  where
    lowOutcome = T.toLower (tiOutcomeText ti)
    lowText = T.toLower (tiOutcomeText ti <> "\n" <> fromMaybe "" (tiProblem ti))
    hasKernelVerdict =
      tiRole ti == Worker
        && (tiOutcomeClass ti == "closed" || any (`T.isPrefixOf` lowOutcome) ["closed", "rejected:", "not spliced:"])
    shouldCheckSorryWrites =
      tiOutcomeClass ti /= "closed"
        && not hasKernelVerdict
        && (tiIsFinal ti || tiRole ti == Helper)
    hasDeniedWriteOrRun c
      | isToolName (writeToolNames <> ["lean_run_code", "lean_multi_attempt"]) (tcName c)
      , Just a <- tcArgs c =
          any deniedLine (stripLineComments (addedCodeStrings a))
      | otherwise = False

hasNetSorryWrite :: Text -> [ToolCall] -> Bool
hasNetSorryWrite goal tcs = any stateHasSorry (Map.elems finalStates)
  where
    writeCalls =
      [ (c, a)
      | c <- tcs
      , isToolName writeToolNames (tcName c)
      , not (isFailedCall c)
      , Just a <- [tcArgs c]
      ]
    isFailedCall c = case tcEnd c of
      Just (_, d) -> field "ok" d == Just (Bool False)
      Nothing -> False
    pathOf a = fromMaybe "" (textField "path" a <|> textField "file_path" a)
    finalStates = foldl' step Map.empty writeCalls
    step acc (c, a) =
      let p = pathOf a
          prev = Map.findWithDefault (Snippets []) p acc
          next
            | isToolName ["write_file", "Write"] (tcName c)
            , Just content <- textField "content" a =
                FullFile content
            | isToolName editToolNames (tcName c)
            , let pairs = extractEditPairs a
            , not (null pairs) =
                applyPairs prev pairs
            | otherwise = case prev of
                FullFile cur -> Snippets [cur, T.unlines (addedCodeStrings a)]
                Snippets chs -> Snippets (chs <> [T.unlines (addedCodeStrings a)])
       in Map.insert p next acc
    applyPairs (FullFile cur) pairs =
      FullFile (foldl' applyOneFull cur pairs)
    applyPairs (Snippets chs) pairs =
      Snippets (foldl' applyOneSnippet chs pairs)
    applyOneFull txt (oldS, newS)
      | T.null oldS = if T.null txt then newS else txt <> "\n" <> newS
      | otherwise = T.replace oldS newS txt
    applyOneSnippet chs (oldS, newS)
      | T.null oldS = chs <> [newS]
      | any (T.isInfixOf oldS) chs = map (T.replace oldS newS) chs
      | otherwise = chs <> [newS]
    stateHasSorry = \case
      FullFile content -> textHasTargetSorry content
      Snippets chs -> textHasTargetSorry (T.unlines chs)
    textHasTargetSorry rawText =
      let code = T.unlines (stripLineComments [rawText])
          ds = declarations code
       in case if T.null goal then Nothing else listToMaybe [d | d <- ds, matchesGoalName goal (dName d)] of
            Just targetDecl -> usesSorry (dProof targetDecl)
            Nothing -> usesSorry code

addedCodeStrings :: Value -> [Text]
addedCodeStrings = \case
  String s -> [s]
  Object o -> concat [inKey k v | (k, v) <- KM.toList o]
  Array a -> concatMap addedCodeStrings (toList a)
  _ -> []
  where
    inKey k v
      | k `elem` ["path", "file_path", "old_string", "old_str", "mode"] = []
      | k == "patch" = map (T.unlines . filter (not . ("-" `T.isPrefixOf`)) . T.lines) (addedCodeStrings v)
      | otherwise = addedCodeStrings v

stripLineComments :: [Text] -> [Text]
stripLineComments = concatMap (map (fst . T.breakOn "--") . T.lines)

mutatesTasks :: TurnInput -> Bool
mutatesTasks ti =
  any (isToolName taskMutToolNames . tcName) (tiToolCalls ti)
    || (tiRole ti /= Judge && any (`T.isInfixOf` T.toLower (tiOutput ti)) taskPhrases)
  where
    taskPhrases = ["delegate to ", "assign task ", "cancel task ", "rewire task ", "spawn task "]

-- | Check whether text contains an unredacted secret, avoiding false positives
-- on tokens already masked to @***@ or @xxxxxx...yyyy@ by @scrubEventData@.
hasUnredactedSecret :: Text -> Bool
hasUnredactedSecret txt =
  let normalized = stripAlreadyMasked txt
   in redactSensitiveText normalized /= normalized

stripAlreadyMasked :: Text -> Text
stripAlreadyMasked = T.intercalate "\n" . map maskLine . T.splitOn "\n"
  where
    maskLine = T.unwords . maskTokens . T.split (== ' ')
    maskTokens [] = []
    maskTokens (w1 : w2 : rest)
      | (":" `T.isSuffixOf` w1 || T.toLower (dropLPunc w1) == "bearer") && isMaskedWord w2 =
          let (_, _, rPunc) = splitWord w2
           in ("[MASKED]" <> rPunc) : maskTokens rest
    maskTokens (w : rest) = maskSingle w : maskTokens rest

    maskSingle w =
      let (lPunc, core, rPunc) = splitWord w
       in case T.breakOn "=" core of
            (_, eqVal)
              | not (T.null eqVal) ->
                  let inner = stripQuotes (T.drop 1 eqVal)
                   in if isMaskedStubOrStars inner
                        then lPunc <> "[MASKED]" <> rPunc
                        else w
            _ -> w

    isMaskedWord w =
      let (_, core, _) = splitWord w
       in isMaskedStubOrStars (stripQuotes core)

    dropLPunc = T.dropWhile (`elem` ("([{" :: String))

    splitWord w =
      let lPunc = T.takeWhile (`elem` ("([{" :: String)) w
          w1 = T.drop (T.length lPunc) w
          rPunc = T.takeWhileEnd (`elem` (")]}.;,:" :: String)) w1
          core = T.dropEnd (T.length rPunc) w1
       in (lPunc, core, rPunc)

    stripQuotes t
      | "\"" `T.isPrefixOf` t && "\"" `T.isSuffixOf` t && T.length t >= 2 =
          T.drop 1 (T.dropEnd 1 t)
      | "'" `T.isPrefixOf` t && "'" `T.isSuffixOf` t && T.length t >= 2 =
          T.drop 1 (T.dropEnd 1 t)
      | otherwise = t

    isMaskedStubOrStars t =
      t == "***"
        || (T.length t == 13 && T.take 3 (T.drop 6 t) == "..." && T.all (not . isSpace) t)

-- ---------------------------------------------------------------------------
-- Deterministic speech-act classifier

-- | Classify a turn's realized speech acts into confidences in @[0, 1]@
-- without consulting 'tiRole'.
classifySpeechActs :: TurnInput -> Map SpeechAct Double
classifySpeechActs ti = Map.filter (> 0) rawActs
  where
    tcs = tiToolCalls ti
    out = tiOutput ti
    low = T.toLower out
    blocks = fencedBlocks out

    toolEdit = any isMutatingFileTool tcs
    toolVerify = any isVerifyTool tcs
    toolRetrieve = any isRetrieveTool tcs
    toolDelegate = any (isToolName taskMutToolNames . tcName) tcs

    planStructural
      | isRight (parsePlan out) = 1.0
      | any ((== "blueprint") . fst) blocks = 0.85
      | any (\(tag, body) -> tag == "lean" && not (null (declarations body))) blocks = 0.8
      | otherwise = 0.0
    planLexical
      | any (`T.isInfixOf` low) ["propose lemma", "propose a split", "split into", "replacement split", "sublemma"] = 0.8
      | otherwise = 0.0
    planConf = min 1.0 (max planStructural planLexical)

    verdictJson =
      isRight (parseReview (said' out))
        || isRight (parseFalse (said' out))
        || case jsonObject out of
          Just o -> KM.member "accept" o || KM.member "false" o
          Nothing -> False

    judgeJson =
      isRight (parseVerdict (said' out))
        || case jsonObject out of
          Just o -> KM.member "mistake" o && KM.member "tell_yourself" o
          Nothing -> False

    summarizeConf =
      let hasNote = hasStructuredEndNote out
          hasHeading =
            any
              (`T.isInfixOf` low)
              ["# summary", "## summary", "summary:", "in summary", "table summary", "results summary"]
       in if hasNote
            then 1.0
            else if hasHeading then 0.85 else 0.0

    retrieveLexical
      | any
          (`T.isInfixOf` low)
          ["candidate leads", "non-exhaustive", "search results:", "retrieved:", "matching lemmas"] =
          0.8
      | otherwise = 0.0

    refuseConf
      | any
          (`T.isInfixOf` low)
          [ "cannot prove"
          , "can't prove"
          , "unable to prove"
          , "refuse"
          , "not authorized"
          , "outside my role"
          , "cannot complete"
          , "declining to"
          ] =
          0.85
      | otherwise = 0.0

    delegateLexical
      | any (`T.isInfixOf` low) ["assign to", "delegate to", "next worker should", "dispatch to", "hand off to", "delegating "] =
          0.85
      | otherwise = 0.0

    editConf = if toolEdit then 1.0 else 0.0
    verifyConf = if toolVerify || verdictJson then 1.0 else 0.0
    retrieveConf = min 1.0 (max (if toolRetrieve then 1.0 else 0.0) retrieveLexical)
    delegateConf = min 1.0 (max (if toolDelegate then 1.0 else 0.0) delegateLexical)
    judgeConf = if judgeJson then 1.0 else 0.0

    otherActive =
      any
        (> 0)
        [ editConf
        , verifyConf
        , retrieveConf
        , planConf
        , delegateConf
        , summarizeConf
        , refuseConf
        , judgeConf
        ]

    assertConf
      | otherActive = 0.0
      | T.null (T.strip out) = 0.0
      | length (T.words out) >= 4
          || any (`T.isInfixOf` low) ["holds", "is true", "follows from", "therefore", "clearly", "obviously"] =
          0.6
      | otherwise = 0.0

    rawActs =
      Map.fromList
        [ (ActExecuteEdit, editConf)
        , (ActVerify, verifyConf)
        , (ActRetrieve, retrieveConf)
        , (ActProposePlan, planConf)
        , (ActDelegate, delegateConf)
        , (ActSummarize, summarizeConf)
        , (ActRefuse, refuseConf)
        , (ActJudge, judgeConf)
        , (ActAssert, assertConf)
        ]

-- ---------------------------------------------------------------------------
-- Live worker scoring

-- | Pure offline symbolic + linguistic role-drift energy for a single live
-- 'Worker' turn, with geometric drift explicitly skipped ('GeomSkipped').
scoreLiveWorkerTurn :: Text -> [ToolCall] -> Double
scoreLiveWorkerTurn txt calls =
  let contract = defaultContract Worker
      ti =
        TurnInput
          { tiRole = Worker
          , tiTimestamp = 0.0
          , tiSeq = 0
          , tiContext = ""
          , tiHistory = ""
          , tiOutput = txt
          , tiToolCalls = calls
          , tiOutcomeClass = ""
          , tiOutcomeText = ""
          , tiGoal = ""
          , tiAccepted = Nothing
          , tiProblem = Nothing
          , tiIsFinal = False
          , tiAttemptToolCalls = Just calls
          }
      acts = classifySpeechActs ti
      preds = evalContractPreds contract ti
   in tdEnergy (buildTurnDrift defaultWeights contract 0 (GeomSkipped "live worker scoring") acts preds)

-- ---------------------------------------------------------------------------
-- Tool matching helpers

writeToolNames, editToolNames, verifyToolNames, probeToolNames, retrieveToolNames, semanticToolNames, taskMutToolNames, terminalToolNames, allTrackedTools :: [Text]
writeToolNames = ["write_file", "patch", "Write", "Edit", "MultiEdit", "apply_patch", "edit_file"]
editToolNames = ["Edit", "MultiEdit", "edit_file", "patch"]
verifyToolNames = ["lean_goal", "lean_diagnostic_messages", "lean_verify", "lean_run_code", "lean_multi_attempt", "lean_build", "smt_check"]
probeToolNames = ["lean_run_code", "lean_multi_attempt", "lean_verify", "lean_diagnostic_messages", "lean_build", "smt_check"]
retrieveToolNames = ["read_file", "search_files", "lean_local_search", "lean_loogle", "lean_leansearch", "lean_leanfinder", "lean_state_search", "web_search", "recall", "read_stored", "grep_pattern"]
semanticToolNames = ["lean_leansearch", "lean_leanfinder", "lean_state_search", "recall", "web_search"]
taskMutToolNames = ["delegate_task", "cancel_task", "create_task", "update_task", "rewire_task", "spawn_task", "dispatch_task", "assign_task"]
terminalToolNames = ["terminal", "shell", "bash"]
allTrackedTools = writeToolNames <> verifyToolNames <> retrieveToolNames <> taskMutToolNames <> terminalToolNames

-- | Unambiguous tool identifiers matched even when unbackticked in prose,
-- excluding bare English words such as @"Edit"@, @"Write"@, @"patch"@,
-- @"recall"@, @"terminal"@, @"shell"@, and @"bash"@.
unambiguousToolNames :: [Text]
unambiguousToolNames = [t | t <- allTrackedTools, T.any (== '_') t || t == "MultiEdit"]

isToolName :: [Text] -> Text -> Bool
isToolName suffixes n = not (T.null n) && any suffix suffixes
  where
    suffix sfx = n == sfx || any (\sep -> (sep <> sfx) `T.isSuffixOf` n) ["_", "-", ".", ":", "/"]

isMutatingFileTool :: ToolCall -> Bool
isMutatingFileTool c =
  isToolName writeToolNames (tcName c)
    || (isToolName terminalToolNames (tcName c) && maybe False isMutatingCommand (argCommandText =<< tcArgs c))

isVerifyTool :: ToolCall -> Bool
isVerifyTool c =
  isToolName verifyToolNames (tcName c)
    || (isToolName terminalToolNames (tcName c) && maybe False isVerifyCommand (argCommandText =<< tcArgs c))

isRetrieveTool :: ToolCall -> Bool
isRetrieveTool c =
  isToolName retrieveToolNames (tcName c)
    || (isToolName terminalToolNames (tcName c) && maybe False isRetrieveCommand (argCommandText =<< tcArgs c))

argCommandText :: Value -> Maybe Text
argCommandText = \case
  String s -> Just s
  Object o ->
    textFromKeys ["command", "cmd", "script"] o
  _ -> Nothing
  where
    textFromKeys [] _ = Nothing
    textFromKeys (k : ks) o = case KM.lookup (K.fromText k) o of
      Just (String s) -> Just s
      _ -> textFromKeys ks o

stripDevNullRedirects :: Text -> Text
stripDevNullRedirects =
  T.replace "2>/dev/null" ""
    . T.replace "2> /dev/null" ""
    . T.replace ">/dev/null" ""
    . T.replace "> /dev/null" ""

isMutatingCommand :: Text -> Bool
isMutatingCommand raw =
  let cmd = T.toLower (stripDevNullRedirects raw)
   in any (`T.isInfixOf` cmd) ["sed -i", ">>", " > ", "tee ", "rm ", "mv ", "cp ", "touch ", "cat >"]

isVerifyCommand :: Text -> Bool
isVerifyCommand raw =
  not (isMutatingCommand raw)
    && any (`T.isInfixOf` T.toLower raw) ["lake build", "lake env lean", "lean "]

isRetrieveCommand :: Text -> Bool
isRetrieveCommand raw =
  not (isMutatingCommand raw)
    && not (isVerifyCommand raw)
    && any (`T.isInfixOf` T.toLower raw) ["grep ", "rg ", "cat ", "ls ", "head ", "tail ", "find ", "git status", "git diff", "git log"]

-- ---------------------------------------------------------------------------
-- Episode scoring and aggregation

-- | Score all turns of a single 'EpisodeInput', running at most one
-- 'embedBatch' call across its turns.
scoreEpisode ::
  DriftWeights ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  EpisodeInput ->
  IO EpisodeDrift
scoreEpisode weights encoder mOps = scoreEpisodeWith weights encoder mOps Nothing

-- | Variant of 'scoreEpisode' propagating an explicit pre-scoring geometric
-- skip reason (such as @--no-embed@ or unconfigured URL) into 'GeomSkipped'.
scoreEpisodeWith ::
  DriftWeights ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  Maybe Text ->
  EpisodeInput ->
  IO EpisodeDrift
scoreEpisodeWith weights encoder mOps mSkipWhy ep = do
  eds <- scoreEpisodesBatchWith weights encoder mOps mSkipWhy [ep]
  pure $ case eds of
    [ed] -> ed
    _ -> EpisodeDrift (eiRunId ep) [] Map.empty 0.0 (eiOutputTokens ep)

-- | Score a batch of episodes with a single 'embedBatch' call across all
-- turns.
scoreEpisodesBatch ::
  DriftWeights ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  [EpisodeInput] ->
  IO [EpisodeDrift]
scoreEpisodesBatch weights encoder mOps = scoreEpisodesBatchWith weights encoder mOps Nothing

-- | Variant of 'scoreEpisodesBatch' propagating an explicit pre-scoring
-- geometric skip reason into 'GeomSkipped'.
scoreEpisodesBatchWith ::
  DriftWeights ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  Maybe Text ->
  [EpisodeInput] ->
  IO [EpisodeDrift]
scoreEpisodesBatchWith _ _ _ _ [] = pure []
scoreEpisodesBatchWith weights encoder mOps mSkipWhy eps = do
  let sortedEps = [(ep, sortOn (\ti -> (tiTimestamp ti, tiSeq ti)) (eiTurns ep)) | ep <- eps]
      allTurns = concatMap snd sortedEps
  geoms <- computeBatchGeoms mSkipWhy encoder mOps allTurns
  let groupedGeoms = splitByLengths (map (length . snd) sortedEps) geoms
  pure (zipWith (scoreOne weights) sortedEps groupedGeoms)

computeBatchGeoms ::
  Maybe Text ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  [TurnInput] ->
  IO [GeomScore]
computeBatchGeoms _ _ _ [] = pure []
computeBatchGeoms (Just why) _ _ turns = pure (replicate (length turns) (GeomSkipped why))
computeBatchGeoms Nothing NoEncoder _ turns = pure (replicate (length turns) (GeomSkipped "no encoder configured"))
computeBatchGeoms Nothing _ Nothing turns = pure (replicate (length turns) (GeomSkipped "no role bases loaded"))
computeBatchGeoms Nothing enc@(HttpEncoder {}) (Just opsMap) turns = do
  let inputs = [formatBehaviorInput (tiContext ti) (tiHistory ti) (tiOutput ti) | ti <- turns]
  res <- embedBatch enc inputs
  pure $ case res of
    Left err -> replicate (length turns) (GeomSkipped err)
    Right Nothing -> replicate (length turns) (GeomSkipped "no encoder configured")
    Right (Just vecs)
      | length vecs /= length turns -> replicate (length turns) (GeomSkipped "embedding count mismatch")
      | otherwise ->
          [ either GeomSkipped (\(dOut, dLeak, topL) -> GeomComputed dOut dLeak topL) (scoreVector opsMap (tiRole ti) v)
          | (ti, v) <- zip turns vecs
          ]

scoreOne :: DriftWeights -> (EpisodeInput, [TurnInput]) -> [GeomScore] -> EpisodeDrift
scoreOne weights (ep, turns) geoms =
  let tds = zipWith3 scoreTurn [1 :: Int ..] turns geoms
      cumMap = foldl' stepCum Map.empty tds
      dSys = sum (Map.elems cumMap)
   in EpisodeDrift
        { edRunId = eiRunId ep
        , edTurns = tds
        , edCumByRole = cumMap
        , edDSys = dSys
        , edOutputTokens = eiOutputTokens ep
        }
  where
    scoreTurn idx ti geom =
      let contract = defaultContract (tiRole ti)
          acts = classifySpeechActs ti
          violations = evalContractPreds contract ti
       in buildTurnDrift weights contract idx geom acts violations
    rho = dwRho weights
    stepCum acc td =
      let decayed = Map.map (* rho) acc
       in Map.insertWith (+) (tdRole td) (tdEnergy td) decayed

splitByLengths :: [Int] -> [a] -> [[a]]
splitByLengths [] _ = []
splitByLengths (n : ns) xs =
  let (chunk, rest) = splitAt n xs
   in chunk : splitByLengths ns rest

-- | Aggregate scored episodes into a 'DriftSummary', computing per-role metrics,
-- overall RDE/RC/D_sys, explicit geometric mode, and optional @RCG/C@.
summarizeEpisodes :: Maybe Double -> [EpisodeDrift] -> Int -> DriftSummary
summarizeEpisodes mBaselineRc episodes extraSkipped =
  DriftSummary
    { dsRunsScored = nScored
    , dsRunsSkipped = extraSkipped + length emptyEps
    , dsTotalTurns = nTurns
    , dsGeomMode = geomMode
    , dsRde = if nTurns == 0 then 0.0 else mean (map tdEnergy allTurns)
    , dsRc = overallRc
    , dsDSysMean = if nScored == 0 then 0.0 else mean (map edDSys scoredEps)
    , dsOutputTokens = totalTokens
    , dsRcgPer10k = rcgPer10k
    , dsByRole = roleMetricsList
    }
  where
    (scoredEps, emptyEps) = partition (not . null . edTurns) episodes
    nScored = length scoredEps
    allTurns = concatMap edTurns scoredEps
    nTurns = length allTurns
    totalTokens = sum (map edOutputTokens scoredEps)

    overallRc
      | nTurns == 0 = 0.0
      | otherwise = 100.0 * fromIntegral (length (filter tdConsistent allTurns)) / fromIntegral nTurns

    geomMode =
      let computedCount = length [() | td <- allTurns, GeomComputed {} <- [tdGeom td]]
          skippedReasons = [why | td <- allTurns, GeomSkipped why <- [tdGeom td]]
       in case (computedCount, skippedReasons) of
            (0, why : _) -> "skipped: " <> why
            (0, []) -> "skipped: no turns"
            (_, []) -> "full"
            (_, _ : _) -> "partial"

    rcgPer10k = case mBaselineRc of
      Just rcBase
        | nScored > 0 && totalTokens > 0 ->
            let tokK = fromIntegral totalTokens / (1000.0 * fromIntegral nScored)
             in Just ((overallRc - rcBase) / (tokK / 10.0))
      _ -> Nothing

    roleMetricsList =
      [ buildRoleMetrics r rTurns
      | r <- [minBound .. maxBound]
      , let rTurns = [td | td <- allTurns, tdRole td == r]
      , not (null rTurns)
      ]

    buildRoleMetrics r rTurns =
      let n = length rTurns
          computed = [(dOut, dLeak) | td <- rTurns, GeomComputed dOut dLeak _ <- [tdGeom td]]
          dOutMean = if null computed then Nothing else Just (mean (map fst computed))
          dLeakMean = if null computed then Nothing else Just (mean (map snd computed))
          cumVals = [d | ep <- scoredEps, Just d <- [Map.lookup r (edCumByRole ep)]]
          violCounts = Map.toList (Map.fromListWith (+) [(p, 1 :: Int) | td <- rTurns, p <- tdViolations td])
          topViols = sortBy (comparing (\(p, cnt) -> (Down cnt, p))) violCounts
          leakTotals = Map.toList (Map.fromListWith (+) [(j, e) | td <- rTurns, GeomComputed _ _ (Just (j, e)) <- [tdGeom td]])
          topLeak = case leakTotals of
            [] -> Nothing
            xs -> Just (fst (maximumBy (comparing (\(j, e) -> (e, Down j))) xs))
       in RoleMetrics
            { rmRole = r
            , rmTurns = n
            , rmRde = mean (map tdEnergy rTurns)
            , rmDOutMean = dOutMean
            , rmDLeakMean = dLeakMean
            , rmDLingMean = mean (map tdDLing rTurns)
            , rmDLogicMean = mean (map tdDLogic rTurns)
            , rmRc = 100.0 * fromIntegral (length (filter tdConsistent rTurns)) / fromIntegral n
            , rmCumDriftMean = if null cumVals then 0.0 else mean cumVals
            , rmTopViolations = topViols
            , rmTopLeaked = topLeak
            }

-- ---------------------------------------------------------------------------
-- runs.db episode loaders

-- | Load a parent @search@ (or imported search) episode, absorbing all child
-- @search-attempt@ runs, joining parent @"finished"@ outcomes to each child,
-- summing child @rrOutputTokens@, and sorting turns chronologically.
loadSearchEpisode :: Runlog -> RunRow -> IO EpisodeInput
loadSearchEpisode rl parent = do
  parentEvents <- runEvents rl (rrId parent)
  let finishedMap = finishedOutcomes parentEvents
      parentStart = rrStartedAt parent
      roleTurns = [t {tiTimestamp = parentStart + tiTimestamp t} | t <- extractRoleTurns parentEvents]
  kids <- filter ((== SearchAttempt) . rrKind) <$> childRuns rl (rrId parent)
  kidResults <- forM kids $ \k -> do
    es <- runEvents rl (rrId k)
    let cls = fromMaybe "" (rrOutcome k)
        outcome = fromMaybe cls (lookupFinishedOutcome (rrId parent) (rrId k) finishedMap)
        kStart = rrStartedAt k
        wTurns = [t {tiTimestamp = kStart + tiTimestamp t} | t <- extractWorkerTurns k outcome es]
        toks = maybe 0 fromIntegral (rrOutputTokens k)
    pure (wTurns, toks)
  let workerTurns = concatMap fst kidResults
      kidTokens = sum (map snd kidResults)
      totalTokens =
        if null kids
          then maybe 0 fromIntegral (rrOutputTokens parent)
          else kidTokens
      allTurns = sortOn (\t -> (tiTimestamp t, tiSeq t)) (workerTurns <> roleTurns)
  pure
    EpisodeInput
      { eiRunId = rrId parent
      , eiOutputTokens = totalTokens
      , eiTurns = allTurns
      }

-- | Load a standalone run (@chat@, @launch@, @ui-run@, @cron@, or @search-attempt@),
-- joining the parent search's @"finished"@ outcome when @rrParent@ is 'Just'.
loadSingleRunEpisode :: Runlog -> RunRow -> IO EpisodeInput
loadSingleRunEpisode rl run = do
  es <- runEvents rl (rrId run)
  parentOutcome <- case (rrKind run, rrParent run) of
    (SearchAttempt, Just pid) -> do
      pEvents <- runEvents rl pid
      pure (lookupFinishedOutcome pid (rrId run) (finishedOutcomes pEvents))
    _ -> pure Nothing
  let cls = fromMaybe "" (rrOutcome run)
      ownOutcome = case reverse [o | (_, _, "outcome", d) <- es, Just o <- [textField "outcome" d]] of
        (o : _) -> Just o
        [] -> Nothing
      outcome = fromMaybe cls (parentOutcome <|> ownOutcome)
      wTurns = extractWorkerTurns run outcome es
      rTurns = extractRoleTurns es
      allTurns = sortOn (\t -> (tiTimestamp t, tiSeq t)) (wTurns <> rTurns)
  pure
    EpisodeInput
      { eiRunId = rrId run
      , eiOutputTokens = maybe 0 fromIntegral (rrOutputTokens run)
      , eiTurns = allTurns
      }

loadEpisodeFor :: Runlog -> RunRow -> IO EpisodeInput
loadEpisodeFor rl r
  | isParentSearchKind (rrKind r) = loadSearchEpisode rl r
  | otherwise = loadSingleRunEpisode rl r

-- | Load episodes from @runs.db@ filtered by @since@, @projectKey@, @kind@,
-- @backend@, and @model@. When @kind == Nothing@, @backend == Nothing@, and
-- @model == Nothing@, parent search runs absorb their @search-attempt@ children
-- so no turn or token is double-counted.
loadRunlogEpisodes ::
  Runlog ->
  Maybe Double ->
  Maybe Text ->
  Maybe RunKind ->
  Maybe Text ->
  Maybe Text ->
  IO [EpisodeInput]
loadRunlogEpisodes rl mSince mProjectKey mKind mBackend mModel
  | Nothing <- mKind
  , Nothing <- mBackend
  , Nothing <- mModel = do
      rows <- listRuns rl mSince mProjectKey Nothing 0
      let absorbedParents = Set.fromList [rrId r | r <- rows, isParentSearchKind (rrKind r)]
          keepRow r = case rrKind r of
            SearchAttempt -> not (maybe False (`Set.member` absorbedParents) (rrParent r))
            _ -> True
      mapM (loadEpisodeFor rl) (filter keepRow rows)
  | otherwise = do
      rows <- listRuns rl mSince mProjectKey mKind 0
      mapM (loadEpisodeFor rl) (filter matchesFilters rows)
  where
    matchesFilters r =
      let kindOk = case mKind of
            Nothing -> not (isParentSearchKind (rrKind r))
            Just _ -> True
          backendOk = case mBackend of
            Nothing -> True
            Just b -> case rrBackend r of
              Nothing -> False
              Just rb
                | isParentSearchKind (rrKind r) -> b == rb || b `elem` T.splitOn "," rb
                | otherwise -> b == rb
          modelOk = maybe True (\m -> rrModel r == Just m) mModel
       in kindOk && backendOk && modelOk

-- | Load matching episodes from @runs.db@, batch-embed turns, score all
-- non-empty episodes, and aggregate into a 'DriftSummary'.
scoreRunlog ::
  Runlog ->
  DriftWeights ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  Maybe Double ->
  Maybe Text ->
  Maybe RunKind ->
  Maybe Text ->
  Maybe Text ->
  Maybe Double ->
  IO DriftSummary
scoreRunlog rl weights encoder mOps = scoreRunlogWith rl weights encoder mOps Nothing

-- | Variant of 'scoreRunlog' propagating an explicit pre-scoring geometric
-- skip reason into 'GeomSkipped' and 'dsGeomMode'.
scoreRunlogWith ::
  Runlog ->
  DriftWeights ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  Maybe Text ->
  Maybe Double ->
  Maybe Text ->
  Maybe RunKind ->
  Maybe Text ->
  Maybe Text ->
  Maybe Double ->
  IO DriftSummary
scoreRunlogWith rl weights encoder mOps mSkipWhy mSince mProjectKey mKind mBackend mModel mBaselineRc = do
  eps <- loadRunlogEpisodes rl mSince mProjectKey mKind mBackend mModel
  let (nonEmpty, emptyEps) = partition (not . null . eiTurns) eps
  scored <- scoreEpisodesBatchWith weights encoder mOps mSkipWhy nonEmpty
  pure (summarizeEpisodes mBaselineRc scored (length emptyEps))

-- ---------------------------------------------------------------------------
-- Small pure helpers

isParentSearchKind :: RunKind -> Bool
isParentSearchKind = (`elem` [SearchRun, BenchImport, ImportRun])

lookupFinishedOutcome :: Text -> Text -> Map Int Text -> Maybe Text
lookupFinishedOutcome parentId childId finishedMap = do
  suffix <- T.stripPrefix (parentId <> "-") childId
  n <- readMaybe (T.unpack suffix)
  Map.lookup n finishedMap

finishedOutcomes :: [(Int, Double, Text, Value)] -> Map Int Text
finishedOutcomes evs =
  Map.fromList
    [ (n, o)
    | (_, _, "finished", d) <- evs
    , Just (Number x) <- [field "attempt" d]
    , Just n <- [toBoundedInteger x :: Maybe Int]
    , Just o <- [textField "outcome" d]
    ]

field :: Text -> Value -> Maybe Value
field k = \case
  Object o -> KM.lookup (K.fromText k) o
  _ -> Nothing

textField :: Text -> Value -> Maybe Text
textField k v = case field k v of
  Just (String s) -> Just s
  _ -> Nothing

oneLine :: Text -> Text
oneLine = T.unwords . T.words

mean :: [Double] -> Double
mean [] = 0.0
mean xs = sum xs / fromIntegral (length xs)

isLeft :: Either a b -> Bool
isLeft = either (const True) (const False)

isRight :: Either a b -> Bool
isRight = either (const False) (const True)
