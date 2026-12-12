-- | Orthogonal behavior dials (curiosity, parallelism, independence) and
-- their deterministic mapping to search and guardrail settings.
module Fisher.Task.Dials
  ( DialLevel (..)
  , renderDial
  , parseDial
  , BehaviorDials (..)
  , defaultDials
  , DialEffects (..)
  , resolveDials
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as A
import Data.Text (Text)
import qualified Data.Text as T

-- | Three-level dial setting used across all orthogonal behavior dimensions.
data DialLevel
  = DialLow
  | DialMedium
  | DialHigh
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Render a 'DialLevel' in canonical CLI/JSON lowercase form.
renderDial :: DialLevel -> Text
renderDial = \case
  DialLow -> "low"
  DialMedium -> "medium"
  DialHigh -> "high"

-- | Parse a 'DialLevel' from text (@"low"@, @"medium"@, or @"high"@).
parseDial :: Text -> Either Text DialLevel
parseDial raw = case T.toLower (T.strip raw) of
  "low" -> Right DialLow
  "medium" -> Right DialMedium
  "high" -> Right DialHigh
  _ -> Left ("invalid dial level " <> T.pack (show raw) <> " (expected low, medium, or high)")

instance ToJSON DialLevel where
  toJSON = A.String . renderDial
  toEncoding = toEncoding . renderDial

instance FromJSON DialLevel where
  parseJSON = A.withText "DialLevel" $ \t ->
    either (fail . T.unpack) pure (parseDial t)

-- | Three orthogonal behavior dials controlling search and coordinator behavior.
data BehaviorDials = BehaviorDials
  { bdCuriosity :: DialLevel
  , bdParallelism :: DialLevel
  , bdIndependence :: DialLevel
  }
  deriving (Eq, Show)

-- | Balanced default dial settings matching @defaultGraphConfig@.
defaultDials :: BehaviorDials
defaultDials =
  BehaviorDials
    { bdCuriosity = DialMedium
    , bdParallelism = DialMedium
    , bdIndependence = DialMedium
    }

instance ToJSON BehaviorDials where
  toJSON d =
    A.object
      [ "curiosity" .= bdCuriosity d
      , "parallelism" .= bdParallelism d
      , "independence" .= bdIndependence d
      ]
  toEncoding d =
    A.pairs
      ( "curiosity" .= bdCuriosity d
          <> "parallelism" .= bdParallelism d
          <> "independence" .= bdIndependence d
      )

instance FromJSON BehaviorDials where
  parseJSON = A.withObject "BehaviorDials" $ \o ->
    BehaviorDials
      <$> o .: "curiosity"
      <*> o .: "parallelism"
      <*> o .: "independence"

-- | Concrete configuration knobs derived from 'BehaviorDials'.
data DialEffects = DialEffects
  { deMaxDepth :: Int
  , deMaxSplits :: Int
  , deSlots :: Int
  , deParallelPerGoal :: Bool
  , deGuardrailStrict :: Bool
  , deAtcGateTau :: Maybe Double
  , deEscalateAfterFailures :: Int
  }
  deriving (Eq, Show)

-- | Resolve each orthogonal dial dimension independently into 'DialEffects'.
resolveDials :: BehaviorDials -> DialEffects
resolveDials dials =
  DialEffects
    { deMaxDepth = maxDepth
    , deMaxSplits = maxSplits
    , deSlots = slots
    , deParallelPerGoal = parallelPerGoal
    , deGuardrailStrict = guardrailStrict
    , deAtcGateTau = atcGateTau
    , deEscalateAfterFailures = escalateAfter
    }
  where
    (maxDepth, maxSplits) = case bdCuriosity dials of
      DialLow -> (1, 1)
      DialMedium -> (3, 2)
      DialHigh -> (5, 4)

    (slots, parallelPerGoal) = case bdParallelism dials of
      DialLow -> (1, False)
      DialMedium -> (4, True)
      DialHigh -> (8, True)

    (guardrailStrict, atcGateTau, escalateAfter) = case bdIndependence dials of
      DialLow -> (True, Just 0.20, 1)
      DialMedium -> (True, Just 0.35, 2)
      DialHigh -> (False, Just 0.50, 3)
