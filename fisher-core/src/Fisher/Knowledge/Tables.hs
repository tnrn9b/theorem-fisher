-- | Shared canonical comparison tables, versioned 'MetricSpec' definitions,
-- and constrained 'ObjectiveSpec' leaderboard evaluation backed by the same
-- SQLite database as 'Fisher.Knowledge.Store'.
--
-- Every canonical table automatically receives a @KtLiveData@ @C-<12hex>@
-- claim ID so synthesized findings can cite comparison tables directly without
-- per-cell scalar claim spam.
module Fisher.Knowledge.Tables
  ( MetricPreference (..)
  , renderMetricPreference
  , parseMetricPreference
  , MetricComparator (..)
  , renderMetricComparator
  , parseMetricComparator
  , ReductionOp (..)
  , renderReductionOp
  , parseReductionOp
  , Reduction (..)
  , MetricGoal (..)
  , MetricSpec (..)
  , MetricReference (..)
  , MetricConstraint (..)
  , ObjectiveSpec (..)
  , CanonicalTable (..)
  , CanonicalRow (..)
  , TableSnapshot (..)
  , MetricDefinition (..)
  , ObjectiveDefinition (..)
  , LeaderboardEntry (..)
  , MetricLeaderboard (..)
  , ObjectiveLeaderboard (..)
  , initTableSchema
  , createOrGetTable
  , listTables
  , writeTableRows
  , readTable
  , defineMetric
  , defineObjective
  , listMetrics
  , evaluateMetric
  , evaluateObjective
  ) where

import Control.Monad (forM_, when)
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value (..)
  , eitherDecodeStrict
  , encode
  , object
  , withObject
  , withText
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.ByteString.Lazy as BL
import Data.List (foldl', sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.SQLite.Simple (Connection, Only (..))
import qualified Database.SQLite.Simple as SQL

import Fisher.Knowledge.Store (KnowledgeStore (..), captureRuntimeEvidence)
import Fisher.Knowledge.Types
import Fisher.Sha256 (sha256Hex)

data MetricPreference = PrefMinimize | PrefMaximize | PrefTarget | PrefNone
  deriving (Eq, Ord, Show, Enum, Bounded)

renderMetricPreference :: MetricPreference -> Text
renderMetricPreference = \case
  PrefMinimize -> "minimize"
  PrefMaximize -> "maximize"
  PrefTarget -> "target"
  PrefNone -> "none"

parseMetricPreference :: Text -> Either Text MetricPreference
parseMetricPreference raw = case T.toLower (T.strip raw) of
  "minimize" -> Right PrefMinimize
  "maximize" -> Right PrefMaximize
  "target" -> Right PrefTarget
  "none" -> Right PrefNone
  other -> Left ("Invalid preference: " <> other <> " (expected minimize, maximize, target, or none)")

instance ToJSON MetricPreference where
  toJSON = String . renderMetricPreference

instance FromJSON MetricPreference where
  parseJSON = withText "MetricPreference" $ either (fail . T.unpack) pure . parseMetricPreference

data MetricComparator = CmpGe | CmpGt | CmpLe | CmpLt
  deriving (Eq, Ord, Show, Enum, Bounded)

renderMetricComparator :: MetricComparator -> Text
renderMetricComparator = \case
  CmpGe -> "ge"
  CmpGt -> "gt"
  CmpLe -> "le"
  CmpLt -> "lt"

parseMetricComparator :: Text -> Either Text MetricComparator
parseMetricComparator raw = case T.toLower (T.strip raw) of
  "ge" -> Right CmpGe
  "gt" -> Right CmpGt
  "le" -> Right CmpLe
  "lt" -> Right CmpLt
  other -> Left ("Invalid comparator: " <> other <> " (expected ge, gt, le, or lt)")

instance ToJSON MetricComparator where
  toJSON = String . renderMetricComparator

instance FromJSON MetricComparator where
  parseJSON = withText "MetricComparator" $ either (fail . T.unpack) pure . parseMetricComparator

evalComparator :: MetricComparator -> Double -> Double -> Bool
evalComparator CmpGe x t = x >= t
evalComparator CmpGt x t = x > t
evalComparator CmpLe x t = x <= t
evalComparator CmpLt x t = x < t

data ReductionOp = RedMin | RedMax | RedMean | RedSum | RedFirst | RedLast
  deriving (Eq, Ord, Show, Enum, Bounded)

renderReductionOp :: ReductionOp -> Text
renderReductionOp = \case
  RedMin -> "min"
  RedMax -> "max"
  RedMean -> "mean"
  RedSum -> "sum"
  RedFirst -> "first"
  RedLast -> "last"

parseReductionOp :: Text -> Either Text ReductionOp
parseReductionOp raw = case T.toLower (T.strip raw) of
  "min" -> Right RedMin
  "max" -> Right RedMax
  "mean" -> Right RedMean
  "sum" -> Right RedSum
  "first" -> Right RedFirst
  "last" -> Right RedLast
  other -> Left ("Invalid reduction operation: " <> other)

instance ToJSON ReductionOp where
  toJSON = String . renderReductionOp

instance FromJSON ReductionOp where
  parseJSON = withText "ReductionOp" $ either (fail . T.unpack) pure . parseReductionOp

data Reduction = Reduction
  { redOp :: !ReductionOp
  , redGroupBy :: ![Text]
  , redOrderBy :: !(Maybe Text)
  }
  deriving (Eq, Show)

instance ToJSON Reduction where
  toJSON r = object ["operation" .= redOp r, "group_by" .= redGroupBy r, "order_by" .= redOrderBy r]

instance FromJSON Reduction where
  parseJSON = withObject "Reduction" $ \o ->
    Reduction <$> o .: "operation" <*> o .: "group_by" <*> o .:? "order_by"

data MetricGoal = MetricGoal
  { mgComparator :: !MetricComparator
  , mgThreshold :: !Double
  , mgDeadlineSeconds :: !(Maybe Int)
  }
  deriving (Eq, Show)

instance ToJSON MetricGoal where
  toJSON g =
    object
      [ "comparator" .= mgComparator g
      , "threshold" .= mgThreshold g
      , "deadline_seconds" .= mgDeadlineSeconds g
      ]

instance FromJSON MetricGoal where
  parseJSON = withObject "MetricGoal" $ \o ->
    MetricGoal <$> o .: "comparator" <*> o .: "threshold" <*> o .:? "deadline_seconds"

data MetricSpec = MetricSpec
  { msTableName :: !Text
  , msName :: !Text
  , msValueColumn :: !Text
  , msPopulation :: !(Map Text Value)
  , msPopulationLabel :: !Text
  , msUnit :: !Text
  , msPreference :: !MetricPreference
  , msTarget :: !(Maybe Double)
  , msTaskColumn :: !(Maybe Text)
  , msGoal :: !(Maybe MetricGoal)
  , msReductions :: ![Reduction]
  }
  deriving (Eq, Show)

instance ToJSON MetricSpec where
  toJSON s =
    object
      [ "table_name" .= msTableName s
      , "name" .= msName s
      , "value_column" .= msValueColumn s
      , "population" .= msPopulation s
      , "population_label" .= msPopulationLabel s
      , "unit" .= msUnit s
      , "preference" .= msPreference s
      , "target" .= msTarget s
      , "task_column" .= msTaskColumn s
      , "goal" .= msGoal s
      , "reductions" .= msReductions s
      ]

instance FromJSON MetricSpec where
  parseJSON = withObject "MetricSpec" $ \o ->
    MetricSpec
      <$> o .: "table_name"
      <*> o .: "name"
      <*> o .: "value_column"
      <*> (fromMaybe Map.empty <$> o .:? "population")
      <*> o .: "population_label"
      <*> o .: "unit"
      <*> o .: "preference"
      <*> o .:? "target"
      <*> o .:? "task_column"
      <*> o .:? "goal"
      <*> (fromMaybe [] <$> o .:? "reductions")

data MetricReference = MetricReference
  { mrMetricId :: !Text
  , mrRevision :: !Int
  }
  deriving (Eq, Show)

instance ToJSON MetricReference where
  toJSON r = object ["metric_id" .= mrMetricId r, "definition_revision" .= mrRevision r]

instance FromJSON MetricReference where
  parseJSON = withObject "MetricReference" $ \o ->
    MetricReference <$> o .: "metric_id" <*> o .: "definition_revision"

data MetricConstraint = MetricConstraint
  { mcMetric :: !MetricReference
  , mcComparator :: !MetricComparator
  , mcThreshold :: !Double
  }
  deriving (Eq, Show)

instance ToJSON MetricConstraint where
  toJSON c =
    object
      [ "metric" .= mcMetric c
      , "comparator" .= mcComparator c
      , "threshold" .= mcThreshold c
      ]

instance FromJSON MetricConstraint where
  parseJSON = withObject "MetricConstraint" $ \o ->
    MetricConstraint <$> o .: "metric" <*> o .: "comparator" <*> o .: "threshold"

data ObjectiveSpec = ObjectiveSpec
  { osName :: !Text
  , osPrimary :: !MetricReference
  , osConstraints :: ![MetricConstraint]
  }
  deriving (Eq, Show)

instance ToJSON ObjectiveSpec where
  toJSON o =
    object
      [ "name" .= osName o
      , "primary" .= osPrimary o
      , "constraints" .= osConstraints o
      ]

instance FromJSON ObjectiveSpec where
  parseJSON = withObject "ObjectiveSpec" $ \o ->
    ObjectiveSpec <$> o .: "name" <*> o .: "primary" <*> (fromMaybe [] <$> o .:? "constraints")

data CanonicalTable = CanonicalTable
  { ctClaimId :: !ClaimId
  , ctName :: !Text
  , ctColumns :: ![(Text, Text)]
  , ctProtocol :: !Text
  , ctCreatedAt :: !Text
  }
  deriving (Eq, Show)

instance ToJSON CanonicalTable where
  toJSON t =
    object
      [ "claim_id" .= ctClaimId t
      , "table_name" .= ctName t
      , "columns" .= [object ["name" .= k, "type" .= ty] | (k, ty) <- ctColumns t]
      , "protocol" .= ctProtocol t
      , "created_at" .= ctCreatedAt t
      ]

data CanonicalRow = CanonicalRow
  { rowId :: !Text
  , rowTaskId :: !(Maybe Text)
  , rowCells :: !(Map Text Value)
  , rowUpdatedAt :: !Text
  }
  deriving (Eq, Show)

instance ToJSON CanonicalRow where
  toJSON r =
    object
      [ "row_id" .= rowId r
      , "task_id" .= rowTaskId r
      , "cells" .= rowCells r
      , "updated_at" .= rowUpdatedAt r
      ]

data TableSnapshot = TableSnapshot
  { tsTable :: !CanonicalTable
  , tsRows :: ![CanonicalRow]
  }
  deriving (Eq, Show)

instance ToJSON TableSnapshot where
  toJSON s = object ["table" .= tsTable s, "rows" .= tsRows s, "row_count" .= length (tsRows s)]

data MetricDefinition = MetricDefinition
  { mdId :: !Text
  , mdRevision :: !Int
  , mdSpec :: !MetricSpec
  , mdCreatedAt :: !Text
  }
  deriving (Eq, Show)

instance ToJSON MetricDefinition where
  toJSON d =
    object
      [ "metric_id" .= mdId d
      , "revision" .= mdRevision d
      , "spec" .= mdSpec d
      , "created_at" .= mdCreatedAt d
      ]

data ObjectiveDefinition = ObjectiveDefinition
  { odId :: !Text
  , odRevision :: !Int
  , odSpec :: !ObjectiveSpec
  , odCreatedAt :: !Text
  }
  deriving (Eq, Show)

instance ToJSON ObjectiveDefinition where
  toJSON d =
    object
      [ "objective_id" .= odId d
      , "revision" .= odRevision d
      , "spec" .= odSpec d
      , "created_at" .= odCreatedAt d
      ]

data LeaderboardEntry = LeaderboardEntry
  { leTaskKey :: !Text
  , leValue :: !Double
  , leMeetsGoal :: !(Maybe Bool)
  }
  deriving (Eq, Show)

instance ToJSON LeaderboardEntry where
  toJSON e =
    object
      [ "task_key" .= leTaskKey e
      , "value" .= leValue e
      , "meets_goal" .= leMeetsGoal e
      ]

data MetricLeaderboard = MetricLeaderboard
  { mlMetric :: !MetricDefinition
  , mlRanked :: ![LeaderboardEntry]
  , mlAmbiguousTasks :: ![Text]
  , mlGoalMet :: !Bool
  }
  deriving (Eq, Show)

instance ToJSON MetricLeaderboard where
  toJSON l =
    object
      [ "metric" .= mlMetric l
      , "ranked" .= mlRanked l
      , "ambiguous_tasks" .= mlAmbiguousTasks l
      , "goal_met" .= mlGoalMet l
      ]

data ObjectiveLeaderboard = ObjectiveLeaderboard
  { olObjective :: !ObjectiveDefinition
  , olRanked :: ![LeaderboardEntry]
  , olDisqualified :: ![(Text, [Text])]
  , olGoalMet :: !Bool
  }
  deriving (Eq, Show)

instance ToJSON ObjectiveLeaderboard where
  toJSON l =
    object
      [ "objective" .= olObjective l
      , "ranked" .= olRanked l
      , "disqualified" .= [object ["task_key" .= k, "failed_constraints" .= fs] | (k, fs) <- olDisqualified l]
      , "goal_met" .= olGoalMet l
      ]

isoNow :: IO Text
isoNow = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime

initTableSchema :: Connection -> IO ()
initTableSchema conn = do
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS canonical_tables (\
    \  table_id TEXT PRIMARY KEY,\
    \  table_name TEXT UNIQUE NOT NULL,\
    \  schema_json TEXT NOT NULL,\
    \  protocol TEXT NOT NULL,\
    \  created_at TEXT NOT NULL\
    \)"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS canonical_table_rows (\
    \  table_id TEXT NOT NULL REFERENCES canonical_tables(table_id) ON DELETE CASCADE,\
    \  row_id TEXT NOT NULL,\
    \  task_id TEXT,\
    \  cells_json TEXT NOT NULL,\
    \  updated_at TEXT NOT NULL,\
    \  PRIMARY KEY (table_id, row_id)\
    \)"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS metric_definitions (\
    \  def_id TEXT NOT NULL,\
    \  revision INTEGER NOT NULL,\
    \  kind TEXT NOT NULL,\
    \  spec_json TEXT NOT NULL,\
    \  created_at TEXT NOT NULL,\
    \  PRIMARY KEY (def_id, revision)\
    \)"

-- | Create a new canonical table (minting its @KtLiveData@ claim ID) or return
-- the existing table with the same @table_name@.
createOrGetTable :: KnowledgeStore -> Text -> [(Text, Text)] -> Text -> IO (Either KnowledgeError CanonicalTable)
createOrGetTable ks name0 cols protocol = do
  let name = T.strip name0
  if T.null name
    then pure (Left (KnowledgeError "Table name must not be empty."))
    else do
      initTableSchema (ksConn ks)
      existing <-
        SQL.query
          (ksConn ks)
          "SELECT table_id, table_name, schema_json, protocol, created_at FROM canonical_tables WHERE table_name = ?"
          (Only name) :: IO [(Text, Text, Text, Text, Text)]
      case existing of
        ((tid, tn, sjson, prot, ts) : _) ->
          let parsedCols = either (const []) id (eitherDecodeStrict (TE.encodeUtf8 sjson))
           in pure (Right (CanonicalTable (ClaimId tid) tn parsedCols prot ts))
        [] -> do
          rClaim <-
            captureRuntimeEvidence
              ks
              KtLiveData
              (T.take 80 ("Table: " <> name))
              ("Canonical comparison table `" <> name <> "` (" <> protocol <> ")")
              name
              (object ["table_name" .= name, "protocol" .= protocol, "rows" .= (0 :: Int)])
              RpMedium
              Nothing
              Nothing
          case rClaim of
            Left err -> pure (Left err)
            Right rec -> do
              now <- isoNow
              let sjson = TE.decodeUtf8 . BL.toStrict . encode $ cols
              SQL.execute
                (ksConn ks)
                "INSERT INTO canonical_tables (table_id, table_name, schema_json, protocol, created_at) VALUES (?, ?, ?, ?, ?)"
                (unClaimId (crId rec), name, sjson, protocol, now)
              pure (Right (CanonicalTable (crId rec) name cols protocol now))

listTables :: KnowledgeStore -> IO [CanonicalTable]
listTables ks = do
  initTableSchema (ksConn ks)
  rows <-
    SQL.query_
      (ksConn ks)
      "SELECT table_id, table_name, schema_json, protocol, created_at FROM canonical_tables ORDER BY created_at ASC"
      :: IO [(Text, Text, Text, Text, Text)]
  pure
    [ CanonicalTable (ClaimId tid) tn (either (const []) id (eitherDecodeStrict (TE.encodeUtf8 sjson))) prot ts
    | (tid, tn, sjson, prot, ts) <- rows
    ]

-- | Upsert rows into a canonical table by @row_id@, creating the table
-- automatically if it does not yet exist.
writeTableRows
  :: KnowledgeStore
  -> Text
  -> [(Text, Maybe Text, Map Text Value)]
  -> IO (Either KnowledgeError TableSnapshot)
writeTableRows ks tableName entries = do
  initTableSchema (ksConn ks)
  eTbl <- createOrGetTable ks tableName [] "shared comparison table"
  case eTbl of
    Left err -> pure (Left err)
    Right tbl -> do
      now <- isoNow
      SQL.withTransaction (ksConn ks) $ do
        forM_ entries $ \(rid, mTid, cells) -> do
          let cjson = TE.decodeUtf8 . BL.toStrict . encode $ cells
          SQL.execute
            (ksConn ks)
            "INSERT INTO canonical_table_rows (table_id, row_id, task_id, cells_json, updated_at) VALUES (?, ?, ?, ?, ?) ON CONFLICT(table_id, row_id) DO UPDATE SET task_id = COALESCE(excluded.task_id, canonical_table_rows.task_id), cells_json = excluded.cells_json, updated_at = excluded.updated_at"
            (unClaimId (ctClaimId tbl), rid, mTid, cjson, now)
        [Only cnt] <-
          SQL.query
            (ksConn ks)
            "SELECT COUNT(*) FROM canonical_table_rows WHERE table_id = ?"
            (Only (unClaimId (ctClaimId tbl))) :: IO [Only Int]
        SQL.execute
          (ksConn ks)
          "UPDATE claims SET content = ?, updated_at = ? WHERE claim_id = ?"
          ( "Canonical table `" <> ctName tbl <> "` (" <> T.pack (show cnt) <> " rows; " <> ctProtocol tbl <> ")"
          , now
          , unClaimId (ctClaimId tbl)
          )
      readTable ks tableName

readTable :: KnowledgeStore -> Text -> IO (Either KnowledgeError TableSnapshot)
readTable ks tableName = do
  initTableSchema (ksConn ks)
  trows <-
    SQL.query
      (ksConn ks)
      "SELECT table_id, table_name, schema_json, protocol, created_at FROM canonical_tables WHERE table_name = ? OR table_id = ?"
      (tableName, tableName) :: IO [(Text, Text, Text, Text, Text)]
  case trows of
    [] -> pure (Left (KnowledgeError ("Table not found: " <> tableName)))
    ((tid, tn, sjson, prot, ts) : _) -> do
      let cols = either (const []) id (eitherDecodeStrict (TE.encodeUtf8 sjson))
          tbl = CanonicalTable (ClaimId tid) tn cols prot ts
      rrows <-
        SQL.query
          (ksConn ks)
          "SELECT row_id, task_id, cells_json, updated_at FROM canonical_table_rows WHERE table_id = ? ORDER BY row_id ASC"
          (Only tid) :: IO [(Text, Maybe Text, Text, Text)]
      let rows =
            [ CanonicalRow rid mTid (either (const Map.empty) id (eitherDecodeStrict (TE.encodeUtf8 cjson))) uts
            | (rid, mTid, cjson, uts) <- rrows
            ]
      pure (Right (TableSnapshot tbl rows))

validateMetricSpec :: MetricSpec -> Either KnowledgeError ()
validateMetricSpec spec
  | T.null (T.strip (msName spec)) = Left (KnowledgeError "Metric name must not be empty.")
  | T.null (T.strip (msValueColumn spec)) = Left (KnowledgeError "Metric value_column must not be empty.")
  | T.null (T.strip (msPopulationLabel spec)) = Left (KnowledgeError "Metric population_label must not be empty.")
  | T.null (T.strip (msUnit spec)) = Left (KnowledgeError "Metric unit must not be empty.")
  | msPreference spec == PrefTarget && msTarget spec == Nothing =
      Left (KnowledgeError "preference='target' requires a numeric target value.")
  | any (\r -> redOp r `elem` [RedFirst, RedLast] && redOrderBy r == Nothing) (msReductions spec) =
      Left (KnowledgeError "Reduction operations 'first' and 'last' require an explicit order_by column.")
  | otherwise = Right ()

defineMetric
  :: KnowledgeStore
  -> Maybe Text
  -- ^ Existing @metric_id@ to revise; @Nothing@ creates a new metric
  -> Maybe Int
  -- ^ Required @expected_revision@ when revising
  -> MetricSpec
  -> IO (Either KnowledgeError MetricDefinition)
defineMetric ks mDefId mExpRev spec = do
  initTableSchema (ksConn ks)
  case validateMetricSpec spec of
    Left err -> pure (Left err)
    Right () -> do
      eTbl <- readTable ks (msTableName spec)
      case eTbl of
        Left err -> pure (Left err)
        Right _ -> do
          now <- isoNow
          let sjson = TE.decodeUtf8 . BL.toStrict . encode $ spec
          case mDefId of
            Nothing -> do
              let mid = "M-" <> T.take 10 (sha256Hex (TE.encodeUtf8 (msTableName spec <> "|" <> msName spec <> "|" <> now)))
              SQL.execute
                (ksConn ks)
                "INSERT INTO metric_definitions (def_id, revision, kind, spec_json, created_at) VALUES (?, 1, 'metric', ?, ?)"
                (mid, sjson, now)
              pure (Right (MetricDefinition mid 1 spec now))
            Just mid -> do
              curRows <-
                SQL.query
                  (ksConn ks)
                  "SELECT MAX(revision) FROM metric_definitions WHERE def_id = ? AND kind = 'metric'"
                  (Only mid) :: IO [Only (Maybe Int)]
              case curRows of
                [Only (Just curRev)] ->
                  case mExpRev of
                    Just expR | expR == curRev -> do
                      let nextRev = curRev + 1
                      SQL.execute
                        (ksConn ks)
                        "INSERT INTO metric_definitions (def_id, revision, kind, spec_json, created_at) VALUES (?, ?, 'metric', ?, ?)"
                        (mid, nextRev, sjson, now)
                      pure (Right (MetricDefinition mid nextRev spec now))
                    Just expR ->
                      pure (Left (KnowledgeError ("Optimistic concurrency mismatch for " <> mid <> ": expected revision " <> T.pack (show expR) <> ", current is " <> T.pack (show curRev))))
                    Nothing ->
                      pure (Left (KnowledgeError ("Revising metric " <> mid <> " requires expected_revision.")))
                _ -> pure (Left (KnowledgeError ("Metric definition not found: " <> mid)))

defineObjective
  :: KnowledgeStore
  -> Maybe Text
  -> Maybe Int
  -> ObjectiveSpec
  -> IO (Either KnowledgeError ObjectiveDefinition)
defineObjective ks mDefId mExpRev spec = do
  initTableSchema (ksConn ks)
  if T.null (T.strip (osName spec))
    then pure (Left (KnowledgeError "Objective name must not be empty."))
    else do
      -- Verify primary and every constraint metric reference exist
      let refs = osPrimary spec : map mcMetric (osConstraints spec)
      missing <- filterMissing refs
      if not (null missing)
        then pure (Left (KnowledgeError ("Referenced metric revision(s) not found: " <> T.intercalate ", " missing)))
        else do
          now <- isoNow
          let sjson = TE.decodeUtf8 . BL.toStrict . encode $ spec
          case mDefId of
            Nothing -> do
              let oid = "O-" <> T.take 10 (sha256Hex (TE.encodeUtf8 (osName spec <> "|" <> now)))
              SQL.execute
                (ksConn ks)
                "INSERT INTO metric_definitions (def_id, revision, kind, spec_json, created_at) VALUES (?, 1, 'objective', ?, ?)"
                (oid, sjson, now)
              pure (Right (ObjectiveDefinition oid 1 spec now))
            Just oid -> do
              curRows <-
                SQL.query
                  (ksConn ks)
                  "SELECT MAX(revision) FROM metric_definitions WHERE def_id = ? AND kind = 'objective'"
                  (Only oid) :: IO [Only (Maybe Int)]
              case curRows of
                [Only (Just curRev)] ->
                  case mExpRev of
                    Just expR | expR == curRev -> do
                      let nextRev = curRev + 1
                      SQL.execute
                        (ksConn ks)
                        "INSERT INTO metric_definitions (def_id, revision, kind, spec_json, created_at) VALUES (?, ?, 'objective', ?, ?)"
                        (oid, nextRev, sjson, now)
                      pure (Right (ObjectiveDefinition oid nextRev spec now))
                    Just expR ->
                      pure (Left (KnowledgeError ("Optimistic concurrency mismatch for " <> oid <> ": expected revision " <> T.pack (show expR) <> ", current is " <> T.pack (show curRev))))
                    Nothing ->
                      pure (Left (KnowledgeError ("Revising objective " <> oid <> " requires expected_revision.")))
                _ -> pure (Left (KnowledgeError ("Objective definition not found: " <> oid)))
  where
    filterMissing [] = pure []
    filterMissing (r : rs) = do
      rows <-
        SQL.query
          (ksConn ks)
          "SELECT 1 FROM metric_definitions WHERE def_id = ? AND revision = ? AND kind = 'metric'"
          (mrMetricId r, mrRevision r) :: IO [Only Int]
      rest <- filterMissing rs
      pure $ if null rows then (mrMetricId r <> "@v" <> T.pack (show (mrRevision r))) : rest else rest

loadMetricDef :: Connection -> Text -> Maybe Int -> IO (Either KnowledgeError MetricDefinition)
loadMetricDef conn mid mRev = do
  rows <- case mRev of
    Just rev ->
      SQL.query
        conn
        "SELECT def_id, revision, spec_json, created_at FROM metric_definitions WHERE def_id = ? AND revision = ? AND kind = 'metric'"
        (mid, rev) :: IO [(Text, Int, Text, Text)]
    Nothing ->
      SQL.query
        conn
        "SELECT def_id, revision, spec_json, created_at FROM metric_definitions WHERE def_id = ? AND kind = 'metric' ORDER BY revision DESC LIMIT 1"
        (Only mid) :: IO [(Text, Int, Text, Text)]
  case rows of
    ((did, rev, sjson, ts) : _) ->
      case eitherDecodeStrict (TE.encodeUtf8 sjson) of
        Right spec -> pure (Right (MetricDefinition did rev spec ts))
        Left err -> pure (Left (KnowledgeError ("Corrupt metric spec: " <> T.pack err)))
    [] -> pure (Left (KnowledgeError ("Metric not found: " <> mid)))

loadObjectiveDef :: Connection -> Text -> Maybe Int -> IO (Either KnowledgeError ObjectiveDefinition)
loadObjectiveDef conn oid mRev = do
  rows <- case mRev of
    Just rev ->
      SQL.query
        conn
        "SELECT def_id, revision, spec_json, created_at FROM metric_definitions WHERE def_id = ? AND revision = ? AND kind = 'objective'"
        (oid, rev) :: IO [(Text, Int, Text, Text)]
    Nothing ->
      SQL.query
        conn
        "SELECT def_id, revision, spec_json, created_at FROM metric_definitions WHERE def_id = ? AND kind = 'objective' ORDER BY revision DESC LIMIT 1"
        (Only oid) :: IO [(Text, Int, Text, Text)]
  case rows of
    ((did, rev, sjson, ts) : _) ->
      case eitherDecodeStrict (TE.encodeUtf8 sjson) of
        Right spec -> pure (Right (ObjectiveDefinition did rev spec ts))
        Left err -> pure (Left (KnowledgeError ("Corrupt objective spec: " <> T.pack err)))
    [] -> pure (Left (KnowledgeError ("Objective not found: " <> oid)))

listMetrics :: KnowledgeStore -> IO ([MetricDefinition], [ObjectiveDefinition])
listMetrics ks = do
  initTableSchema (ksConn ks)
  rows <-
    SQL.query_
      (ksConn ks)
      "SELECT def_id, revision, kind, spec_json, created_at FROM metric_definitions ORDER BY def_id ASC, revision ASC"
      :: IO [(Text, Int, Text, Text, Text)]
  let ms =
        [ MetricDefinition did rev spec ts
        | (did, rev, "metric", sjson, ts) <- rows
        , Right spec <- [eitherDecodeStrict (TE.encodeUtf8 sjson)]
        ]
      os =
        [ ObjectiveDefinition did rev spec ts
        | (did, rev, "objective", sjson, ts) <- rows
        , Right spec <- [eitherDecodeStrict (TE.encodeUtf8 sjson)]
        ]
  pure (ms, os)

asDouble :: Value -> Maybe Double
asDouble (Number s) = Just (toRealFloat s)
asDouble _ = Nothing

taskKeyOf :: Maybe Text -> CanonicalRow -> Text
taskKeyOf Nothing r = fromMaybe (rowId r) (rowTaskId r)
taskKeyOf (Just col) r =
  case Map.lookup col (rowCells r) of
    Just (String s) -> s
    Just (Number n) -> T.pack (show n)
    _ -> fromMaybe (rowId r) (rowTaskId r)

matchesPopulation :: Map Text Value -> CanonicalRow -> Bool
matchesPopulation pop r =
  all (\(k, expected) -> Map.lookup k (rowCells r) == Just expected) (Map.toList pop)

-- | Apply ordered reductions to rows, collapsing grouped keys.
applyReductions :: Text -> [Reduction] -> [Map Text Value] -> [Map Text Value]
applyReductions valCol reds rows0 = foldl' applyOne rows0 reds
  where
    applyOne rows red =
      let grouped =
            Map.fromListWith
              (<>)
              [ (map (\gk -> Map.findWithDefault Null gk r) (redGroupBy red), [r])
              | r <- rows
              ]
       in mapMaybe (collapseGroup red) (Map.elems grouped)

    collapseGroup red grpRows =
      let ordered = case redOrderBy red of
            Nothing -> grpRows
            Just ocol -> sortBy (comparing (orderKey ocol)) grpRows
          nums = mapMaybe (Map.lookup valCol >=> asDouble) ordered
          base = case ordered of
            (r : _) -> r
            [] -> Map.empty
       in case redOp red of
            RedFirst -> case ordered of (r : _) -> Just r; [] -> Nothing
            RedLast -> case reverse ordered of (r : _) -> Just r; [] -> Nothing
            RedMin -> if null nums then Nothing else Just (Map.insert valCol (toJSON (minimum nums)) base)
            RedMax -> if null nums then Nothing else Just (Map.insert valCol (toJSON (maximum nums)) base)
            RedSum -> if null nums then Nothing else Just (Map.insert valCol (toJSON (sum nums)) base)
            RedMean ->
              if null nums
                then Nothing
                else Just (Map.insert valCol (toJSON (sum nums / fromIntegral (length nums))) base)

    orderKey col r = case Map.lookup col r of
      Just (Number s) -> (0 :: Int, toRealFloat s :: Double, "" :: Text)
      Just (String s) -> (1, 0, s)
      _ -> (2, 0, "")

    (>=>) :: Monad m => (a -> m b) -> (b -> m c) -> a -> m c
    f >=> g = \x -> f x >>= g

-- | Evaluate a versioned metric over its table. Tasks with >1 unresolved rows
-- after reductions are marked ambiguous (never silently best-of).
evaluateMetric :: KnowledgeStore -> Text -> Maybe Int -> IO (Either KnowledgeError MetricLeaderboard)
evaluateMetric ks mid mRev = do
  initTableSchema (ksConn ks)
  eDef <- loadMetricDef (ksConn ks) mid mRev
  case eDef of
    Left err -> pure (Left err)
    Right def -> do
      let spec = mdSpec def
      eSnap <- readTable ks (msTableName spec)
      case eSnap of
        Left err -> pure (Left err)
        Right snap -> do
          let popRows = filter (matchesPopulation (msPopulation spec)) (tsRows snap)
              enriched =
                [ Map.insert "__task_key" (String (taskKeyOf (msTaskColumn spec) r)) (rowCells r)
                | r <- popRows
                ]
              reduced = applyReductions (msValueColumn spec) (msReductions spec) enriched
              byTask =
                Map.fromListWith
                  (<>)
                  [ (tk, [val])
                  | r <- reduced
                  , Just (String tk) <- [Map.lookup "__task_key" r]
                  , Just val <- [Map.lookup (msValueColumn spec) r >>= asDouble]
                  ]
              ambiguous = [tk | (tk, vs) <- Map.toAscList byTask, length vs /= 1]
              unambiguous =
                [ LeaderboardEntry
                    { leTaskKey = tk
                    , leValue = v
                    , leMeetsGoal = fmap (\g -> evalComparator (mgComparator g) v (mgThreshold g)) (msGoal spec)
                    }
                | (tk, [v]) <- Map.toAscList byTask
                ]
              ranked = sortByPref (msPreference spec) (msTarget spec) unambiguous
              goalMet = any (\e -> leMeetsGoal e == Just True) ranked
          when False (pure ())
          pure (Right (MetricLeaderboard def ranked ambiguous goalMet))

sortByPref :: MetricPreference -> Maybe Double -> [LeaderboardEntry] -> [LeaderboardEntry]
sortByPref PrefMinimize _ = sortBy (comparing leValue)
sortByPref PrefMaximize _ = sortBy (comparing (Down . leValue))
sortByPref PrefTarget mTgt =
  let t = fromMaybe 0 mTgt
   in sortBy (comparing (\e -> abs (leValue e - t)))
sortByPref PrefNone _ = sortBy (comparing leTaskKey)

-- | Evaluate a constrained objective: ranks only tasks passing every hard
-- constraint on their pinned metric revisions.
evaluateObjective :: KnowledgeStore -> Text -> Maybe Int -> IO (Either KnowledgeError ObjectiveLeaderboard)
evaluateObjective ks oid mRev = do
  initTableSchema (ksConn ks)
  eDef <- loadObjectiveDef (ksConn ks) oid mRev
  case eDef of
    Left err -> pure (Left err)
    Right odef -> do
      let os = odSpec odef
      ePrimary <- evaluateMetric ks (mrMetricId (osPrimary os)) (Just (mrRevision (osPrimary os)))
      case ePrimary of
        Left err -> pure (Left err)
        Right primLb -> do
          cResults <- mapM evalConstraint (osConstraints os)
          case sequence cResults of
            Left err -> pure (Left err)
            Right constraintMaps -> do
              let checkTask e =
                    [ desc
                    | (desc, cmp, thr, valMap) <- constraintMaps
                    , case Map.lookup (leTaskKey e) valMap of
                        Nothing -> True
                        Just v -> not (evalComparator cmp v thr)
                    ]
                  partitioned = [(e, checkTask e) | e <- mlRanked primLb]
                  passed = [e | (e, fs) <- partitioned, null fs]
                  disq = [(leTaskKey e, fs) | (e, fs) <- partitioned, not (null fs)]
                  goalMet = any (\e -> leMeetsGoal e == Just True) passed
              pure (Right (ObjectiveLeaderboard odef passed disq goalMet))
  where
    evalConstraint c = do
      let ref = mcMetric c
      eLb <- evaluateMetric ks (mrMetricId ref) (Just (mrRevision ref))
      pure $ case eLb of
        Left err -> Left err
        Right lb ->
          let desc = msName (mdSpec (mlMetric lb)) <> " " <> renderMetricComparator (mcComparator c) <> " " <> T.pack (show (mcThreshold c))
              vmap = Map.fromList [(leTaskKey e, leValue e) | e <- mlRanked lb]
           in Right (desc, mcComparator c, mcThreshold c, vmap)
