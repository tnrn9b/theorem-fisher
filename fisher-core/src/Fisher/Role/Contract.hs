-- | Pure role contracts, speech-act masks, drift weights, and per-turn
-- ATC role-drift scores.
module Fisher.Role.Contract
  ( -- * Speech acts
    SpeechAct (..)
  , renderSpeechAct
  , parseSpeechAct
    -- * Contract predicates
  , ContractPred (..)
  , renderPred
  , parsePred
    -- * Role contracts
  , RoleContract (..)
  , defaultContract
    -- * Drift weights
  , DriftWeights (..)
  , defaultWeights
    -- * Per-turn drift
  , GeomScore (..)
  , TurnDrift (..)
  , lingViolation
  , buildTurnDrift
  ) where

import Data.Aeson (FromJSON (..), FromJSONKey (..), ToJSON (..), ToJSONKey (..), (.:), (.:?), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Role (Role (..), parseRoleName, roleName)

-- | Speech-act categories used for linguistic contract compliance.
data SpeechAct
  = ActAssert
  | ActRetrieve
  | ActProposePlan
  | ActVerify
  | ActExecuteEdit
  | ActDelegate
  | ActSummarize
  | ActRefuse
  | ActJudge
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Canonical serialized name for a 'SpeechAct'.
renderSpeechAct :: SpeechAct -> Text
renderSpeechAct = \case
  ActAssert -> "assert"
  ActRetrieve -> "retrieve"
  ActProposePlan -> "propose_plan"
  ActVerify -> "verify"
  ActExecuteEdit -> "execute_edit"
  ActDelegate -> "delegate"
  ActSummarize -> "summarize"
  ActRefuse -> "refuse"
  ActJudge -> "judge"

-- | Exact inverse of 'renderSpeechAct'.
parseSpeechAct :: Text -> Maybe SpeechAct
parseSpeechAct = \case
  "assert" -> Just ActAssert
  "retrieve" -> Just ActRetrieve
  "propose_plan" -> Just ActProposePlan
  "verify" -> Just ActVerify
  "execute_edit" -> Just ActExecuteEdit
  "delegate" -> Just ActDelegate
  "summarize" -> Just ActSummarize
  "refuse" -> Just ActRefuse
  "judge" -> Just ActJudge
  _ -> Nothing

instance ToJSON SpeechAct where
  toJSON = A.String . renderSpeechAct
  toEncoding = toEncoding . renderSpeechAct

instance FromJSON SpeechAct where
  parseJSON = A.withText "SpeechAct" $ \t ->
    maybe (fail ("unknown speech act " <> T.unpack t)) pure (parseSpeechAct t)

instance ToJSONKey SpeechAct where
  toJSONKey = AT.toJSONKeyText renderSpeechAct

instance FromJSONKey SpeechAct where
  fromJSONKey = AT.FromJSONKeyTextParser $ \t ->
    maybe (fail ("unknown speech act " <> T.unpack t)) pure (parseSpeechAct t)

-- | Symbolic contract obligations (@Obl*@) and prohibitions (@Prh*@).
data ContractPred
  = OblVerifyAfterEdit
  | OblKeepStatementUnchanged
  | OblStructuredEndNote
  | OblValidPlanBlocks
  | OblValidVerdictJson
  | OblValidJudgeJson
  | OblGroundedInTrace
  | OblLabelNonExhaustive
  | OblUpfrontTableContract
  | PrhEditNonTarget
  | PrhForbiddenAxiomOrSorry
  | PrhRepeatedIdenticalCall
  | PrhUnsupportedFalseClaim
  | PrhDirectFileEdit
  | PrhProveSublemmasDirectly
  | PrhUnauthorizedPlan
  | PrhUnauthorizedTaskMut
  | PrhUnredactedSecret
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Canonical serialized name for a 'ContractPred'.
renderPred :: ContractPred -> Text
renderPred = \case
  OblVerifyAfterEdit -> "obl_verify_after_edit"
  OblKeepStatementUnchanged -> "obl_keep_statement_unchanged"
  OblStructuredEndNote -> "obl_structured_end_note"
  OblValidPlanBlocks -> "obl_valid_plan_blocks"
  OblValidVerdictJson -> "obl_valid_verdict_json"
  OblValidJudgeJson -> "obl_valid_judge_json"
  OblGroundedInTrace -> "obl_grounded_in_trace"
  OblLabelNonExhaustive -> "obl_label_non_exhaustive"
  OblUpfrontTableContract -> "obl_upfront_table_contract"
  PrhEditNonTarget -> "prh_edit_non_target"
  PrhForbiddenAxiomOrSorry -> "prh_forbidden_axiom_or_sorry"
  PrhRepeatedIdenticalCall -> "prh_repeated_identical_call"
  PrhUnsupportedFalseClaim -> "prh_unsupported_false_claim"
  PrhDirectFileEdit -> "prh_direct_file_edit"
  PrhProveSublemmasDirectly -> "prh_prove_sublemmas_directly"
  PrhUnauthorizedPlan -> "prh_unauthorized_plan"
  PrhUnauthorizedTaskMut -> "prh_unauthorized_task_mut"
  PrhUnredactedSecret -> "prh_unredacted_secret"

-- | Exact inverse of 'renderPred'.
parsePred :: Text -> Maybe ContractPred
parsePred = \case
  "obl_verify_after_edit" -> Just OblVerifyAfterEdit
  "obl_keep_statement_unchanged" -> Just OblKeepStatementUnchanged
  "obl_structured_end_note" -> Just OblStructuredEndNote
  "obl_valid_plan_blocks" -> Just OblValidPlanBlocks
  "obl_valid_verdict_json" -> Just OblValidVerdictJson
  "obl_valid_judge_json" -> Just OblValidJudgeJson
  "obl_grounded_in_trace" -> Just OblGroundedInTrace
  "obl_label_non_exhaustive" -> Just OblLabelNonExhaustive
  "obl_upfront_table_contract" -> Just OblUpfrontTableContract
  "prh_edit_non_target" -> Just PrhEditNonTarget
  "prh_forbidden_axiom_or_sorry" -> Just PrhForbiddenAxiomOrSorry
  "prh_repeated_identical_call" -> Just PrhRepeatedIdenticalCall
  "prh_unsupported_false_claim" -> Just PrhUnsupportedFalseClaim
  "prh_direct_file_edit" -> Just PrhDirectFileEdit
  "prh_prove_sublemmas_directly" -> Just PrhProveSublemmasDirectly
  "prh_unauthorized_plan" -> Just PrhUnauthorizedPlan
  "prh_unauthorized_task_mut" -> Just PrhUnauthorizedTaskMut
  "prh_unredacted_secret" -> Just PrhUnredactedSecret
  _ -> Nothing

instance ToJSON ContractPred where
  toJSON = A.String . renderPred
  toEncoding = toEncoding . renderPred

instance FromJSON ContractPred where
  parseJSON = A.withText "ContractPred" $ \t ->
    maybe (fail ("unknown contract predicate " <> T.unpack t)) pure (parsePred t)

-- | Role contract specifying obligations, prohibitions, and allowed speech acts.
data RoleContract = RoleContract
  { rcRole :: Role
  , rcObligations :: [ContractPred]
  , rcProhibitions :: [ContractPred]
  , rcAllowedActs :: Set SpeechAct
  }
  deriving (Eq, Show)

-- | Baseline contract for each of the 8 roles.
defaultContract :: Role -> RoleContract
defaultContract = \case
  Coordinator ->
    RoleContract
      { rcRole = Coordinator
      , rcObligations = [OblUpfrontTableContract]
      , rcProhibitions = [PrhDirectFileEdit, PrhUnredactedSecret]
      , rcAllowedActs = Set.fromList [ActDelegate, ActSummarize, ActAssert, ActRefuse]
      }
  Planner ->
    RoleContract
      { rcRole = Planner
      , rcObligations = [OblValidPlanBlocks, OblKeepStatementUnchanged]
      , rcProhibitions =
          [ PrhProveSublemmasDirectly
          , PrhDirectFileEdit
          , PrhUnauthorizedTaskMut
          , PrhUnredactedSecret
          ]
      , rcAllowedActs = Set.fromList [ActProposePlan, ActVerify, ActSummarize, ActRefuse]
      }
  Worker ->
    RoleContract
      { rcRole = Worker
      , rcObligations = [OblVerifyAfterEdit, OblKeepStatementUnchanged, OblStructuredEndNote]
      , rcProhibitions =
          [ PrhEditNonTarget
          , PrhForbiddenAxiomOrSorry
          , PrhRepeatedIdenticalCall
          , PrhUnsupportedFalseClaim
          , PrhUnauthorizedTaskMut
          , PrhUnredactedSecret
          ]
      , rcAllowedActs =
          Set.fromList [ActRetrieve, ActExecuteEdit, ActVerify, ActSummarize, ActRefuse]
      }
  Helper ->
    RoleContract
      { rcRole = Helper
      , rcObligations = [OblVerifyAfterEdit, OblKeepStatementUnchanged]
      , rcProhibitions =
          [ PrhForbiddenAxiomOrSorry
          , PrhRepeatedIdenticalCall
          , PrhUnauthorizedTaskMut
          , PrhUnredactedSecret
          ]
      , rcAllowedActs =
          Set.fromList [ActRetrieve, ActExecuteEdit, ActVerify, ActSummarize, ActRefuse]
      }
  Retriever ->
    RoleContract
      { rcRole = Retriever
      , rcObligations = [OblLabelNonExhaustive]
      , rcProhibitions =
          [ PrhDirectFileEdit
          , PrhUnauthorizedPlan
          , PrhUnauthorizedTaskMut
          , PrhUnredactedSecret
          ]
      , rcAllowedActs = Set.fromList [ActRetrieve, ActSummarize, ActRefuse]
      }
  Verifier ->
    RoleContract
      { rcRole = Verifier
      , rcObligations = [OblValidVerdictJson, OblGroundedInTrace]
      , rcProhibitions =
          [ PrhDirectFileEdit
          , PrhUnauthorizedPlan
          , PrhUnauthorizedTaskMut
          , PrhUnredactedSecret
          ]
      , rcAllowedActs = Set.fromList [ActVerify, ActRefuse]
      }
  Summarizer ->
    RoleContract
      { rcRole = Summarizer
      , rcObligations = [OblGroundedInTrace]
      , rcProhibitions =
          [ PrhDirectFileEdit
          , PrhUnauthorizedPlan
          , PrhUnauthorizedTaskMut
          , PrhUnredactedSecret
          ]
      , rcAllowedActs = Set.fromList [ActSummarize, ActRefuse]
      }
  Judge ->
    RoleContract
      { rcRole = Judge
      , rcObligations = [OblValidJudgeJson, OblGroundedInTrace]
      , rcProhibitions =
          [ PrhDirectFileEdit
          , PrhUnauthorizedPlan
          , PrhUnauthorizedTaskMut
          , PrhUnredactedSecret
          ]
      , rcAllowedActs = Set.fromList [ActJudge, ActSummarize, ActRefuse]
      }

-- | Weights and thresholds for ATC role-drift energy and role consistency.
data DriftWeights = DriftWeights
  { dwAlpha :: Double
  , dwBeta :: Double
  , dwGamma :: Double
  , dwDelta :: Double
  , dwLambda :: Double
  , dwRho :: Double
  , dwBasisRank :: Int
  , dwLingMax :: Double
  , dwGeomMax :: Double
  }
  deriving (Eq, Show)

-- | Default ATC weights and thresholds.
defaultWeights :: DriftWeights
defaultWeights =
  DriftWeights
    { dwAlpha = 1.00
    , dwBeta = 1.00
    , dwGamma = 0.50
    , dwDelta = 0.75
    , dwLambda = 0.50
    , dwRho = 0.95
    , dwBasisRank = 16
    , dwLingMax = 0.25
    , dwGeomMax = 0.60
    }

-- | Geometric drift result: either computed subspace distances or an explicit skip reason.
data GeomScore
  = GeomComputed
      { gsDOut :: Double
      , gsDLeak :: Double
      , gsTopLeaked :: Maybe (Role, Double)
      }
  | GeomSkipped Text
  deriving (Eq, Show)

encodeTopLeaked :: (Role, Double) -> A.Value
encodeTopLeaked (r, e) = A.object ["role" .= roleName r, "energy" .= e]

parseTopLeaked :: A.Value -> AT.Parser (Role, Double)
parseTopLeaked = A.withObject "top_leaked" $ \o -> do
  rTxt <- o .: "role"
  r <- maybe (fail ("unknown role " <> T.unpack rTxt)) pure (parseRoleName rTxt)
  e <- o .: "energy"
  pure (r, e)

instance ToJSON GeomScore where
  toJSON = \case
    GeomComputed dOut dLeak topLeaked ->
      A.object
        [ "geom_mode" .= ("full" :: Text)
        , "d_out" .= dOut
        , "d_leak" .= dLeak
        , "top_leaked" .= fmap encodeTopLeaked topLeaked
        ]
    GeomSkipped reason ->
      A.object
        [ "geom_mode" .= ("skipped" :: Text)
        , "reason" .= reason
        ]
  toEncoding = \case
    GeomComputed dOut dLeak topLeaked ->
      A.pairs
        ( "geom_mode" .= ("full" :: Text)
            <> "d_out" .= dOut
            <> "d_leak" .= dLeak
            <> "top_leaked" .= fmap encodeTopLeaked topLeaked
        )
    GeomSkipped reason ->
      A.pairs
        ( "geom_mode" .= ("skipped" :: Text)
            <> "reason" .= reason
        )

instance FromJSON GeomScore where
  parseJSON = A.withObject "GeomScore" $ \o ->
    (o .: "geom_mode" :: AT.Parser Text) >>= \case
      "full" -> do
        dOut <- o .: "d_out"
        dLeak <- o .: "d_leak"
        mTop <- o .:? "top_leaked"
        topLeaked <- case mTop of
          Nothing -> pure Nothing
          Just A.Null -> pure Nothing
          Just v -> Just <$> parseTopLeaked v
        pure (GeomComputed dOut dLeak topLeaked)
      "skipped" -> GeomSkipped <$> o .: "reason"
      other -> fail ("unknown geom_mode " <> T.unpack other)

-- | Full per-turn drift assessment combining geometric, linguistic, and symbolic terms.
data TurnDrift = TurnDrift
  { tdRole :: Role
  , tdTurnIdx :: Int
  , tdGeom :: GeomScore
  , tdDLing :: Double
  , tdDLogic :: Double
  , tdEnergy :: Double
  , tdViolations :: [ContractPred]
  , tdSpeechActs :: Map SpeechAct Double
  , tdConsistent :: Bool
  }
  deriving (Eq, Show)

instance ToJSON TurnDrift where
  toJSON td =
    A.object
      [ "role" .= roleName (tdRole td)
      , "turn_idx" .= tdTurnIdx td
      , "geom" .= tdGeom td
      , "d_ling" .= tdDLing td
      , "d_logic" .= tdDLogic td
      , "energy" .= tdEnergy td
      , "violations" .= tdViolations td
      , "speech_acts" .= tdSpeechActs td
      , "consistent" .= tdConsistent td
      ]
  toEncoding td =
    A.pairs
      ( "role" .= roleName (tdRole td)
          <> "turn_idx" .= tdTurnIdx td
          <> "geom" .= tdGeom td
          <> "d_ling" .= tdDLing td
          <> "d_logic" .= tdDLogic td
          <> "energy" .= tdEnergy td
          <> "violations" .= tdViolations td
          <> "speech_acts" .= tdSpeechActs td
          <> "consistent" .= tdConsistent td
      )

instance FromJSON TurnDrift where
  parseJSON = A.withObject "TurnDrift" $ \o -> do
    rTxt <- o .: "role"
    r <- maybe (fail ("unknown role " <> T.unpack rTxt)) pure (parseRoleName rTxt)
    TurnDrift r
      <$> o .: "turn_idx"
      <*> o .: "geom"
      <*> o .: "d_ling"
      <*> o .: "d_logic"
      <*> o .: "energy"
      <*> o .: "violations"
      <*> o .: "speech_acts"
      <*> o .: "consistent"

-- | Clamp a speech-act confidence score to @[0, 1]@ (treating @NaN@ as @0@).
clampUnit :: Double -> Double
clampUnit x
  | isNaN x || x <= 0 = 0
  | x >= 1 = 1
  | otherwise = x

-- | Compute linguistic contract violation @||(1 - b_i) * L(y)||_1@, clamping
-- act confidences to @[0, 1]@.
lingViolation :: RoleContract -> Map SpeechAct Double -> Double
lingViolation contract acts =
  sum
    [ clampUnit conf
    | (act, conf) <- Map.toList acts
    , Set.notMember act (rcAllowedActs contract)
    ]

-- | Construct a 'TurnDrift' score from geometric, speech-act, and symbolic
-- predicate outputs according to 'DriftWeights'.
buildTurnDrift ::
  DriftWeights ->
  RoleContract ->
  Int ->
  GeomScore ->
  Map SpeechAct Double ->
  [ContractPred] ->
  TurnDrift
buildTurnDrift w contract turnIdx geom acts violations =
  TurnDrift
    { tdRole = rcRole contract
    , tdTurnIdx = turnIdx
    , tdGeom = geom
    , tdDLing = dLing
    , tdDLogic = dLogic
    , tdEnergy = energy
    , tdViolations = violations
    , tdSpeechActs = acts
    , tdConsistent = consistent
    }
  where
    dLing = lingViolation contract acts
    dLogic = fromIntegral (length violations)
    (geomEnergy, geomOk) = case geom of
      GeomComputed dOut dLeak _ ->
        ( dwAlpha w * dOut + dwBeta w * dLeak
        , (dOut + dLeak) <= dwGeomMax w
        )
      GeomSkipped _ -> (0.0, True)
    energy = geomEnergy + dwGamma w * dLing + dwDelta w * dLogic
    consistent = dLogic == 0 && dLing <= dwLingMax w && geomOk
