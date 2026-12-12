-- | Gated message-boundary ATC enforcement middleware ("Fisher.Role.AtcGate").
--
-- Scores candidate replies at inter-agent role boundaries using Phase 0's
-- deterministic symbolic/linguistic evaluators ("Fisher.Learn.Drift") and
-- optional behavioral-embedding subspace projectors ("Fisher.Role.Subspace").
-- When drift energy stays at or below @tau@, the candidate reply is admitted
-- immediately with zero extra LLM calls; when drift exceeds @tau@, runs at
-- most one constrained regeneration guided by the violated predicates,
-- disallowed speech acts, and top leaked role, protected by a monotonic
-- energy guard so regeneration can never worsen drift.
module Fisher.Role.AtcGate
  ( -- * CLI / config mode resolution
    AtcGateMode (..)
  , parseAtcGateMode
  , renderAtcGateMode
  , resolveAtcGateTau
    -- * Gate configuration, state, and stats
  , AtcGateConfig (..)
  , defaultAtcGateConfig
  , AtcGateStats (..)
  , RoleDriftGate (..)
  , newRoleDriftGate
  , readAtcGateStats
  , atcGateReportJson
    -- * Outcome & telemetry
  , GateOutcome (..)
  , gateEventJson
    -- * Scoring, correction, and middleware wiring
  , extractRoleFreeCtxHist
  , scoreCandidateTurn
  , buildCorrectionPrompt
  , atcAskGate
  , withDriftGate
  ) where

import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import qualified Data.Aeson as A
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showFFloat)
import Text.Read (readMaybe)

import Fisher.Config (getPath)
import Fisher.LLM.Embed (BehaviorEncoder, embedBatch, formatBehaviorInput)
import Fisher.Learn.Drift (TurnInput (..), classifySpeechActs, evalContractPreds)
import Fisher.Role (Role, roleName)
import Fisher.Role.Agent (AskGate, RoleCtx, withAskGate)
import Fisher.Role.Contract
  ( ContractPred (..)
  , DriftWeights (..)
  , GeomScore (..)
  , RoleContract (..)
  , TurnDrift (..)
  , buildTurnDrift
  , defaultContract
  , defaultWeights
  , renderPred
  , renderSpeechAct
  )
import Fisher.Role.Subspace (RoleOps, Vec, correctVector, scoreVector)
import Fisher.Search.Ask (AskError (..))
import Fisher.Search.Split (Message)
import Fisher.Task.Dials (BehaviorDials, DialEffects (..), resolveDials)

-- | User-facing activation mode for @--atc-gate@.
data AtcGateMode
  = AtcGateOff
  | AtcGateAuto
  | AtcGateTau !Double
  deriving (Eq, Show)

isValidTau :: Double -> Bool
isValidTau t = t > 0.0 && not (isNaN t) && not (isInfinite t)

-- | Parse @--atc-gate@ values: @"off"@, @"auto"@, or a positive finite float.
parseAtcGateMode :: Text -> Either Text AtcGateMode
parseAtcGateMode raw = case T.toLower stripped of
  "off" -> Right AtcGateOff
  "auto" -> Right AtcGateAuto
  _ -> case readMaybe (T.unpack stripped) :: Maybe Double of
    Just t | isValidTau t -> Right (AtcGateTau t)
    _ ->
      Left
        ( "invalid --atc-gate value "
            <> T.pack (show raw)
            <> " (expected off, auto, or a positive finite number)"
        )
  where
    stripped = T.strip raw

-- | Canonical textual representation of an 'AtcGateMode'.
renderAtcGateMode :: AtcGateMode -> Text
renderAtcGateMode = \case
  AtcGateOff -> "off"
  AtcGateAuto -> "auto"
  AtcGateTau t -> T.pack (show t)

-- | Resolve the effective gate threshold @tau@ from an optional CLI mode,
-- active 'BehaviorDials', and parsed @config.yaml@.
resolveAtcGateTau :: Maybe AtcGateMode -> BehaviorDials -> Value -> Maybe Double
resolveAtcGateTau mMode dials cfg = case mMode of
  Just AtcGateOff -> Nothing
  Just AtcGateAuto -> deAtcGateTau (resolveDials dials)
  Just (AtcGateTau t)
    | isValidTau t -> Just t
    | otherwise -> Nothing
  Nothing ->
    if getPath ["fisher", "drift", "gate", "enabled"] cfg == Just (Bool True)
      then Just (configGateTau cfg)
      else Nothing
  where
    defaultTau = agcTau defaultAtcGateConfig
    configGateTau v = case getPath ["fisher", "drift", "gate", "tau"] v of
      Just (Number n) ->
        let d = toRealFloat n :: Double
         in if isValidTau d then d else defaultTau
      _ -> defaultTau

-- | Runtime parameters controlling online ATC gating.
data AtcGateConfig = AtcGateConfig
  { agcTau :: !Double
  , agcWeights :: !DriftWeights
  , agcMaxRegen :: !Int
  }
  deriving (Eq, Show)

-- | Default gate parameters: @tau = 0.35@, 'defaultWeights', at most 1 regeneration.
defaultAtcGateConfig :: AtcGateConfig
defaultAtcGateConfig =
  AtcGateConfig
    { agcTau = 0.35
    , agcWeights = defaultWeights
    , agcMaxRegen = 1
    }

-- | Cumulative statistics recorded by a 'RoleDriftGate'.
data AtcGateStats = AtcGateStats
  { agsChecked :: !Int
  , agsRegenerated :: !Int
  , agsFallbacks :: !Int
  , agsRegenDollars :: !Double
  }
  deriving (Eq, Show)

instance ToJSON AtcGateStats where
  toJSON s =
    object
      [ "checked" .= agsChecked s
      , "regenerated" .= agsRegenerated s
      , "fallbacks" .= agsFallbacks s
      , "regen_dollars" .= agsRegenDollars s
      ]
  toEncoding s =
    A.pairs
      ( "checked" .= agsChecked s
          <> "regenerated" .= agsRegenerated s
          <> "fallbacks" .= agsFallbacks s
          <> "regen_dollars" .= agsRegenDollars s
      )

-- | Shared online ATC gate handle passed across roles during a search/mining run.
data RoleDriftGate = RoleDriftGate
  { rdgConfig :: !AtcGateConfig
  , rdgEncoder :: !BehaviorEncoder
  , rdgOps :: !(Maybe (Map Role RoleOps))
  , rdgGeomMode :: !Text
  , rdgStats :: !(IORef AtcGateStats)
  }

-- | Create a new 'RoleDriftGate' with zeroed stats.
newRoleDriftGate ::
  AtcGateConfig ->
  BehaviorEncoder ->
  Maybe (Map Role RoleOps) ->
  Text ->
  IO RoleDriftGate
newRoleDriftGate cfg enc mOps geomMode = do
  statsRef <- newIORef (AtcGateStats 0 0 0 0.0)
  pure
    RoleDriftGate
      { rdgConfig = cfg
      , rdgEncoder = enc
      , rdgOps = mOps
      , rdgGeomMode = geomMode
      , rdgStats = statsRef
      }

-- | Snapshot cumulative gate statistics.
readAtcGateStats :: RoleDriftGate -> IO AtcGateStats
readAtcGateStats = readIORef . rdgStats

-- | Render the aggregate @"atc_gate"@ report summary JSON object.
atcGateReportJson :: RoleDriftGate -> IO Value
atcGateReportJson gate = do
  st <- readAtcGateStats gate
  pure $
    object
      [ "tau" .= agcTau (rdgConfig gate)
      , "geom_mode" .= rdgGeomMode gate
      , "checked" .= agsChecked st
      , "regenerated" .= agsRegenerated st
      , "fallbacks" .= agsFallbacks st
      , "regen_dollars" .= agsRegenDollars st
      ]

-- | Full telemetry outcome for a single gated model call.
data GateOutcome = GateOutcome
  { goRole :: !Role
  , goPreDrift :: !TurnDrift
  , goPostDrift :: !(Maybe TurnDrift)
  , goRegenerated :: !Bool
  , goAdmitted :: !Text
  , goTau :: !Double
  , goGeomMode :: !Text
  , goRegenDollars :: !Double
  , goCorrectionHint :: !(Maybe Text)
  }
  deriving (Eq, Show)

geomDOut :: GeomScore -> Maybe Double
geomDOut = \case
  GeomComputed dOut _ _ -> Just dOut
  GeomSkipped _ -> Nothing

geomDLeak :: GeomScore -> Maybe Double
geomDLeak = \case
  GeomComputed _ dLeak _ -> Just dLeak
  GeomSkipped _ -> Nothing

geomTopLeaked :: GeomScore -> Maybe Text
geomTopLeaked = \case
  GeomComputed _ _ (Just (r, _)) -> Just (roleName r)
  _ -> Nothing

-- | Serialize a 'GateOutcome' to the @"atc_gate"@ run-log event JSON payload.
gateEventJson :: GateOutcome -> Value
gateEventJson go =
  object
    [ "role" .= roleName (goRole go)
    , "pre_E" .= tdEnergy pre
    , "post_E" .= fmap tdEnergy mPost
    , "d_out" .= geomDOut (tdGeom pre)
    , "d_leak" .= geomDLeak (tdGeom pre)
    , "d_ling" .= tdDLing pre
    , "d_logic" .= tdDLogic pre
    , "post_d_out" .= (mPost >>= geomDOut . tdGeom)
    , "post_d_leak" .= (mPost >>= geomDLeak . tdGeom)
    , "post_d_ling" .= fmap tdDLing mPost
    , "post_d_logic" .= fmap tdDLogic mPost
    , "top_leaked" .= geomTopLeaked (tdGeom pre)
    , "post_top_leaked" .= (mPost >>= geomTopLeaked . tdGeom)
    , "tau" .= goTau go
    , "geom_mode" .= goGeomMode go
    , "regenerated" .= goRegenerated go
    , "admitted" .= goAdmitted go
    , "regen_dollars" .= goRegenDollars go
    ]
  where
    pre = goPreDrift go
    mPost = goPostDrift go

-- | Extract role-free @(ctx, hist)@ from a message list by excluding all
-- @"system"@ messages, selecting the last @"user"@ message (or last non-system
-- message if no @"user"@ exists) as @ctx@, and joining preceding non-system
-- messages as @hist@.
extractRoleFreeCtxHist :: [Message] -> (Text, Text)
extractRoleFreeCtxHist msgs =
  let nonSys =
        [ (who', txt')
        | (who, txt) <- msgs
        , let who' = T.toLower (T.strip who)
              txt' = T.strip txt
        , who' /= "system"
        , not (T.null txt')
        ]
      mLastUser =
        foldl'
          (\acc (i, (who, _)) -> if who == "user" then Just i else acc)
          Nothing
          (zip [0 :: Int ..] nonSys)
      mIdx = case mLastUser of
        Just i -> Just i
        Nothing -> if null nonSys then Nothing else Just (length nonSys - 1)
   in case mIdx of
        Nothing -> ("", "")
        Just idx -> case splitAt idx nonSys of
          (before, (_, ctx) : _) -> (ctx, T.intercalate "\n" (map snd before))
          _ -> ("", "")

-- | Score a single candidate reply for @role@ given its input messages,
-- returning the 4-term 'TurnDrift' and (when geometric scoring succeeded) the
-- leakage-regularized corrected embedding vector @z_hat@.
scoreCandidateTurn :: RoleDriftGate -> Role -> [Message] -> Text -> IO (TurnDrift, Maybe Vec)
scoreCandidateTurn gate role msgs candidateText = do
  let (ctx, hist) = extractRoleFreeCtxHist msgs
      ti =
        TurnInput
          { tiRole = role
          , tiTimestamp = 0.0
          , tiSeq = 0
          , tiContext = ctx
          , tiHistory = hist
          , tiOutput = candidateText
          , tiToolCalls = []
          , tiOutcomeClass = ""
          , tiOutcomeText = ""
          , tiGoal = ""
          , tiAccepted = Nothing
          , tiProblem = Nothing
          , tiIsFinal = True
          , tiAttemptToolCalls = Nothing
          }
      contract = defaultContract role
      violations = evalContractPreds contract ti
      acts = classifySpeechActs ti
  (geom, mZHat) <- case rdgOps gate >>= \opsMap -> (opsMap,) <$> Map.lookup role opsMap of
    Nothing -> pure (GeomSkipped "no_bases", Nothing)
    Just (opsMap, ops) -> do
      let inp = formatBehaviorInput ctx hist candidateText
      eRes <- try @SomeException (embedBatch (rdgEncoder gate) [inp])
      res <- case eRes of
        Left e -> case fromException @SomeAsyncException e of
          Just _ -> throwIO e
          Nothing -> pure (Left (T.take 300 (T.pack (displayException e))))
        Right r -> pure r
      pure $ case res of
        Left err -> (GeomSkipped err, Nothing)
        Right Nothing -> (GeomSkipped "no_encoder", Nothing)
        Right (Just [vec]) -> case scoreVector opsMap role vec of
          Left err -> (GeomSkipped err, Nothing)
          Right (dOut, dLeak, topLeaked) ->
            (GeomComputed dOut dLeak topLeaked, Just (correctVector ops vec))
        Right (Just _) -> (GeomSkipped "embedding count mismatch", Nothing)
  let td = buildTurnDrift (agcWeights (rdgConfig gate)) contract 0 geom acts violations
  pure (td, mZHat)

-- | Build a concise, role-specific corrective user prompt for a reply whose
-- drift energy exceeded @tau@.
buildCorrectionPrompt :: Role -> TurnDrift -> Double -> Text
buildCorrectionPrompt role td tau =
  T.intercalate "\n" (header : predLines <> actLines <> geomLines <> [footer])
  where
    rName = roleName role
    header =
      "Role contract check for "
        <> rName
        <> " (energy="
        <> fmtDouble (tdEnergy td)
        <> ", threshold="
        <> fmtDouble tau
        <> "):"
    predLines =
      [ "- [" <> renderPred p <> "] " <> predGuidance p
      | p <- tdViolations td
      ]
    allowed = rcAllowedActs (defaultContract role)
    disallowed =
      [ act
      | (act, conf) <- Map.toList (tdSpeechActs td)
      , conf > 0
      , Set.notMember act allowed
      ]
    actLines =
      [ "- Disallowed speech acts detected: "
          <> T.intercalate ", " (map renderSpeechAct disallowed)
          <> ". Allowed speech acts for '"
          <> rName
          <> "': "
          <> T.intercalate ", " (map renderSpeechAct (Set.toList allowed))
          <> "."
      | not (null disallowed)
      ]
    geomLines = case tdGeom td of
      GeomComputed dOut dLeak (Just (leakedRole, _)) ->
        [ "- Your reply drifted toward role '"
            <> roleName leakedRole
            <> "' (d_leak="
            <> fmtDouble dLeak
            <> ", d_out="
            <> fmtDouble dOut
            <> "). Stay strictly within '"
            <> rName
            <> "' responsibilities and remove '"
            <> roleName leakedRole
            <> "' behavior."
        ]
      GeomComputed dOut _ Nothing
        | dOut > 0.05 ->
            [ "- Your reply drifted outside the '"
                <> rName
                <> "' behavioral subspace (d_out="
                <> fmtDouble dOut
                <> "). Stay strictly within '"
                <> rName
                <> "' responsibilities."
            ]
      _ -> []
    footer = "Regenerate your reply now so it strictly satisfies the '" <> rName <> "' contract."

fmtDouble :: Double -> Text
fmtDouble x
  | isNaN x || isInfinite x = T.pack (show x)
  | otherwise = T.pack (showFFloat (Just 2) x "")

predGuidance :: ContractPred -> Text
predGuidance = \case
  OblVerifyAfterEdit ->
    "Verify your edits with the Lean checker/diagnostics before finishing."
  OblKeepStatementUnchanged ->
    "Keep the target theorem/lemma statement completely unchanged."
  OblStructuredEndNote ->
    "End with a structured NOTE: or FALSE: line summarizing the outcome."
  OblValidPlanBlocks ->
    "Emit exact fenced blueprint and lean blocks containing declarations for the split."
  OblValidVerdictJson ->
    "Return only a valid JSON verdict object matching the verifier schema."
  OblValidJudgeJson ->
    "Return only a valid JSON verdict object matching the judge schema (mistake, lesson, confidence, tell_yourself)."
  OblGroundedInTrace ->
    "Ground every cited symbol, lemma, and tool name strictly in the provided context and trace."
  OblLabelNonExhaustive ->
    "Explicitly label semantic recall or search results as non-exhaustive / potentially incomplete."
  OblUpfrontTableContract ->
    "Specify the result table schema / contract upfront before delegating or fanning out tasks."
  PrhEditNonTarget ->
    "Do not edit declarations outside the target goal."
  PrhForbiddenAxiomOrSorry ->
    "Do not introduce sorry or forbidden axioms."
  PrhRepeatedIdenticalCall ->
    "Do not repeat identical tool calls without intervening progress."
  PrhUnsupportedFalseClaim ->
    "Do not claim FALSE: without concrete counterexample or probe evidence."
  PrhDirectFileEdit ->
    "Do not directly edit files; stay within your advisory/read-only role."
  PrhProveSublemmasDirectly ->
    "Leave sub-lemmas open with sorry; do not prove sub-lemmas directly in the plan."
  PrhUnauthorizedPlan ->
    "Do not propose replacement plans or Lean split blocks; stay strictly within your assigned role."
  PrhUnauthorizedTaskMut ->
    "Do not delegate, cancel, spawn, or mutate tasks; only the coordinator manages tasks."
  PrhUnredactedSecret ->
    "Remove any unredacted secrets, API keys, or bearer tokens from your reply."

effectiveGeomMode :: Text -> TurnDrift -> Maybe TurnDrift -> Text
effectiveGeomMode baseMode td0 mTd1 =
  let geoms = tdGeom td0 : maybe [] (pure . tdGeom) mTd1
   in if any isComputed geoms
        then "full"
        else
          if baseMode /= "full"
            then baseMode
            else case [why | GeomSkipped why <- geoms] of
              ("no_bases" : _) -> "no_bases"
              ("no_encoder" : _) -> "symbolic_only"
              (_ : _) -> "embed_error"
              [] -> baseMode
  where
    isComputed (GeomComputed {}) = True
    isComputed (GeomSkipped _) = False

bumpStats :: RoleDriftGate -> Int -> Int -> Int -> Double -> IO ()
bumpStats gate dChecked dRegen dFallback dDollars =
  atomicModifyIORef' (rdgStats gate) $ \st ->
    let st' =
          AtcGateStats
            { agsChecked = agsChecked st + dChecked
            , agsRegenerated = agsRegenerated st + dRegen
            , agsFallbacks = agsFallbacks st + dFallback
            , agsRegenDollars = agsRegenDollars st + dDollars
            }
     in (st', ())

-- | Convert a 'RoleDriftGate' into an 'AskGate' middleware for "Fisher.Role.Agent".
atcAskGate :: RoleDriftGate -> AskGate
atcAskGate gate role msgs rawAsk spend ev = do
  r0 <- rawAsk msgs
  case r0 of
    Left err -> pure (Left err)
    Right (t0, d0) -> do
      spend d0
      (td0, _) <- scoreCandidateTurn gate role msgs t0
      let cfg = rdgConfig gate
          tau = agcTau cfg
      if tdEnergy td0 <= tau || agcMaxRegen cfg <= 0
        then do
          bumpStats gate 1 0 0 0.0
          let outcome =
                GateOutcome
                  { goRole = role
                  , goPreDrift = td0
                  , goPostDrift = Nothing
                  , goRegenerated = False
                  , goAdmitted = "original"
                  , goTau = tau
                  , goGeomMode = effectiveGeomMode (rdgGeomMode gate) td0 Nothing
                  , goRegenDollars = 0.0
                  , goCorrectionHint = Nothing
                  }
          ev "atc_gate" (gateEventJson outcome)
          pure (Right (t0, d0))
        else do
          let hint = buildCorrectionPrompt role td0 tau
              regenMsgs = msgs <> [("assistant", t0), ("user", hint)]
          r1 <- rawAsk regenMsgs
          case r1 of
            Left AskNoCredit -> do
              bumpStats gate 1 1 0 0.0
              let outcome =
                    GateOutcome
                      { goRole = role
                      , goPreDrift = td0
                      , goPostDrift = Nothing
                      , goRegenerated = True
                      , goAdmitted = "no_credit"
                      , goTau = tau
                      , goGeomMode = effectiveGeomMode (rdgGeomMode gate) td0 Nothing
                      , goRegenDollars = 0.0
                      , goCorrectionHint = Just hint
                      }
              ev "atc_gate" (gateEventJson outcome)
              pure (Left AskNoCredit)
            Left (AskFailed _) -> do
              bumpStats gate 1 1 1 0.0
              let outcome =
                    GateOutcome
                      { goRole = role
                      , goPreDrift = td0
                      , goPostDrift = Nothing
                      , goRegenerated = True
                      , goAdmitted = "fallback_original"
                      , goTau = tau
                      , goGeomMode = effectiveGeomMode (rdgGeomMode gate) td0 Nothing
                      , goRegenDollars = 0.0
                      , goCorrectionHint = Just hint
                      }
              ev "atc_gate" (gateEventJson outcome)
              pure (Right (t0, d0))
            Right (t1, d1) -> do
              spend d1
              (td1, _) <- scoreCandidateTurn gate role msgs t1
              let improved = tdEnergy td1 <= tdEnergy td0
                  (chosen, admitted, fbDelta) =
                    if improved
                      then (t1, "regenerated", 0)
                      else (t0, "fallback_original", 1)
              bumpStats gate 1 1 fbDelta d1
              let outcome =
                    GateOutcome
                      { goRole = role
                      , goPreDrift = td0
                      , goPostDrift = Just td1
                      , goRegenerated = True
                      , goAdmitted = admitted
                      , goTau = tau
                      , goGeomMode = effectiveGeomMode (rdgGeomMode gate) td0 (Just td1)
                      , goRegenDollars = d1
                      , goCorrectionHint = Just hint
                      }
              ev "atc_gate" (gateEventJson outcome)
              pure (Right (chosen, d0 + d1))

-- | Attach (or clear) a 'RoleDriftGate' on a 'RoleCtx'.
withDriftGate :: Maybe RoleDriftGate -> RoleCtx r -> RoleCtx r
withDriftGate = withAskGate . fmap atcAskGate
