-- | Turn-exit guardrails verifying assigned tasks, result table cells,
-- live-work deadlocks, and non-skippable kernel-verified target goals.
module Fisher.Task.Guardrail
  ( GuardrailCheck (..)
  , GuardrailConfig (..)
  , defaultGuardrailConfig
  , SkipReason
  , mkSkipReason
  , srText
  , GuardrailVerdict (..)
  , evaluateExitGuardrails
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Task.Dag (isUnblocked)
import Fisher.Task.Table (CellVal (..), ResultTable (..), TableRow (..), TableSchema (..))
import Fisher.Task.Types

-- | Individual exit guardrail failure detected when an agent attempts to yield.
data GuardrailCheck
  = GrUnfinishedAssigned [TaskId]
  | GrEmptyOrErroredCells Text [(TaskId, Text)]
  | GrNoLiveWorkForUnmetGoal
  | GrKernelGoalUnverified [Text]
  deriving (Eq, Show)

-- | Configuration governing turn-exit guardrail evaluation.
data GuardrailConfig = GuardrailConfig
  { gcRequiredCols :: Map Text [Text]
  , gcGoalMet :: Bool
  , gcTargetGoals :: Set Text
  , gcKernelVerifiedGoals :: Set Text
  , gcStrict :: Bool
  }
  deriving (Eq, Show)

-- | Default strict guardrail configuration with no required columns or goals.
defaultGuardrailConfig :: GuardrailConfig
defaultGuardrailConfig =
  GuardrailConfig
    { gcRequiredCols = Map.empty
    , gcGoalMet = False
    , gcTargetGoals = Set.empty
    , gcKernelVerifiedGoals = Set.empty
    , gcStrict = True
    }

-- | Validated non-trivial justification for skipping skippable exit guardrails.
-- Constructor is hidden; use 'mkSkipReason'.
newtype SkipReason = SkipReason {srText :: Text}
  deriving (Eq, Show)

-- | Construct a 'SkipReason' requiring at least 8 characters after trimming
-- leading and trailing whitespace.
mkSkipReason :: Text -> Either Text SkipReason
mkSkipReason raw =
  let trimmed = T.strip raw
   in if T.length trimmed >= 8
        then Right (SkipReason trimmed)
        else Left "skip reason must be at least 8 characters (excluding leading/trailing whitespace)"

-- | Result of evaluating all turn-exit guardrails.
data GuardrailVerdict
  = GuardrailPass
  | GuardrailSkipped
      { gvSkipped :: [GuardrailCheck]
      , gvReason :: SkipReason
      }
  | GuardrailBlocked
      { gvBlocking :: [GuardrailCheck]
      , gvNonSkippable :: [GuardrailCheck]
      }
  deriving (Eq, Show)

-- | Evaluate skippable and non-skippable exit guardrails for @agentId@.
evaluateExitGuardrails ::
  GuardrailConfig ->
  AgentId ->
  TaskDag ->
  [ResultTable] ->
  Maybe SkipReason ->
  GuardrailVerdict
evaluateExitGuardrails cfg agentId dag tables mSkip
  | not (null nonSkippable) =
      let blocking =
            case mSkip of
              Just _ -> []
              Nothing -> effectiveBlocking
       in GuardrailBlocked {gvBlocking = blocking, gvNonSkippable = nonSkippable}
  | null skippable = GuardrailPass
  | Just reason <- mSkip =
      GuardrailSkipped {gvSkipped = skippable, gvReason = reason}
  | null effectiveBlocking = GuardrailPass
  | otherwise =
      GuardrailBlocked {gvBlocking = effectiveBlocking, gvNonSkippable = []}
  where
    skippable :: [GuardrailCheck]
    skippable = unfinishedChecks <> emptyCellChecks <> noLiveWorkChecks

    effectiveBlocking :: [GuardrailCheck]
    effectiveBlocking
      | gcStrict cfg = skippable
      | otherwise = filter isHardSkippable skippable

    unfinished :: [TaskId]
    unfinished =
      [ tnId tn
      | tn <- Map.elems (tdTasks dag)
      , tnOwner tn == agentId
      , not (isTerminal (tnStatus tn))
      ]

    unfinishedChecks :: [GuardrailCheck]
    unfinishedChecks = [GrUnfinishedAssigned unfinished | not (null unfinished)]

    emptyCellChecks :: [GuardrailCheck]
    emptyCellChecks = mapMaybe checkTable tables

    checkTable :: ResultTable -> Maybe GuardrailCheck
    checkTable tbl =
      let tblName = tsName (rtSchema tbl)
       in case Map.lookup tblName (gcRequiredCols cfg) of
            Nothing -> Nothing
            Just reqCols ->
              let badCells =
                    [ (trRowId row, col)
                    | row <- Map.elems (rtRows tbl)
                    , fmap tnStatus (Map.lookup (trRowId row) (tdTasks dag)) == Just TCompleted
                    , col <- reqCols
                    , isBadCell (Map.lookup col (trCells row))
                    ]
               in if null badCells
                    then Nothing
                    else Just (GrEmptyOrErroredCells tblName badCells)

    hasLiveWork :: Bool
    hasLiveWork =
      any (\tn -> tnStatus tn == TInProgress || isUnblocked dag (tnId tn)) (Map.elems (tdTasks dag))
        || any (\ag -> agState ag == AgRunning) (Map.elems (tdAgents dag))

    noLiveWorkChecks :: [GuardrailCheck]
    noLiveWorkChecks =
      [ GrNoLiveWorkForUnmetGoal
      | not (gcGoalMet cfg)
      , not hasLiveWork
      ]

    missingKernelGoals :: [Text]
    missingKernelGoals =
      Set.toAscList (Set.difference (gcTargetGoals cfg) (gcKernelVerifiedGoals cfg))

    nonSkippable :: [GuardrailCheck]
    nonSkippable =
      [ GrKernelGoalUnverified missingKernelGoals
      | gcGoalMet cfg
      , not (null missingKernelGoals)
      ]

isBadCell :: Maybe CellVal -> Bool
isBadCell = \case
  Nothing -> True
  Just VNull -> True
  Just (VText t) ->
    let trimmed = T.strip t
     in T.null trimmed || "error:" `T.isPrefixOf` T.toLower trimmed
  Just _ -> False

isHardSkippable :: GuardrailCheck -> Bool
isHardSkippable = \case
  GrUnfinishedAssigned _ -> True
  _ -> False
