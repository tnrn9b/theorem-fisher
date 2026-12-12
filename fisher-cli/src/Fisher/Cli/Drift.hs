-- | Shared CLI helpers for resolving behavioral embeddings, loading
-- role-subspace bases, and formatting ATC role-drift summaries and
-- per-turn trajectories across @fisher learn@, @fisher runs@, and
-- @fisher search@.
module Fisher.Cli.Drift
  ( withDriftScorer
  , openCacheSafely
  , lookupEnvOrDotenv
  , driftGeomLine
  , showDriftSummaryLines
  , showEpisodeDriftLines
  ) where

import Control.Exception (SomeAsyncException, SomeException, finally, fromException, throwIO, try)
import Data.Aeson (Value)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showFFloat)
import System.Environment (lookupEnv)

import Fisher.EmbedCache (EmbedCache, closeEmbedCache, embedCachePath, openEmbedCache)
import Fisher.EnvVars (getEnvValueAt)
import Fisher.LLM.Embed (BehaviorEncoder (..), EmbedConfig (..), parseEmbedConfig)
import Fisher.LLM.Http (Transport)
import Fisher.Learn.Bases (loadBasesForModel)
import Fisher.Learn.Drift (DriftSummary (..), EpisodeDrift (..), RoleMetrics (..))
import Fisher.Role (Role, roleName)
import Fisher.Role.Contract (DriftWeights (..), GeomScore (..), TurnDrift (..), defaultWeights, renderPred)
import Fisher.Role.Subspace (RoleBases (..), RoleOps, precomputeAll)

-- | Open the SQLite embedding cache when possible, running the continuation
-- with 'Just cache' (closed on exit) or falling back to 'Nothing' on IO/SQLite
-- errors while rethrowing async exceptions.
openCacheSafely :: FilePath -> (Maybe EmbedCache -> IO a) -> IO a
openCacheSafely home k = do
  cacheRes <- try @SomeException (openEmbedCache (embedCachePath home))
  case cacheRes of
    Left e
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> k Nothing
    Right cache -> k (Just cache) `finally` closeEmbedCache cache

-- | Look up an environment variable from the process environment first, falling
-- back to @$FISHER_HOME/.env@.
lookupEnvOrDotenv :: FilePath -> Text -> IO (Maybe Text)
lookupEnvOrDotenv home k = lookupEnv (T.unpack k) >>= \case
  Just v -> pure (Just (T.pack v))
  Nothing -> getEnvValueAt home k

-- | Resolve embedding encoder, SQLite cache, and precomputed role-subspace
-- operators for drift scoring. Falls back cleanly to 'NoEncoder' with an
-- explicit reason string when @--no-embed@ is set, no URL is configured,
-- or role bases are absent/invalid, without invoking @mkTransport@ or creating
-- @embed.db@.
withDriftScorer ::
  FilePath ->
  Value ->
  Bool ->
  IO Transport ->
  (Text -> IO (Maybe Text)) ->
  (BehaviorEncoder -> Maybe (Map Role RoleOps) -> Maybe Text -> IO a) ->
  IO a
withDriftScorer home cfg noEmbed mkTransport lookupEnvFn k
  | noEmbed = k NoEncoder Nothing (Just "--no-embed")
  | T.null (T.strip (ecUrl ec)) =
      k NoEncoder Nothing (Just "no embedding URL configured (set fisher.drift.embedding.url in config.yaml)")
  | otherwise =
      loadBasesForModel home (ecModel ec) >>= \case
        Left err ->
          k NoEncoder Nothing (Just ("failed to load role bases: " <> err))
        Right Nothing ->
          k NoEncoder Nothing (Just "no role bases found; run 'fisher learn bases build'")
        Right (Just rb) -> case precomputeAll (dwLambda defaultWeights) (rbBases rb) of
          Left err ->
            k NoEncoder Nothing (Just ("invalid role bases: " <> err))
          Right ops -> do
            tr <- mkTransport
            openCacheSafely home $ \mCache ->
              k (HttpEncoder ec tr mCache lookupEnvFn) (Just ops) Nothing
  where
    ec = parseEmbedConfig cfg

-- | Render an explicit @geom: ...@ status line from an optional pre-scoring
-- fallback reason and the scored @geom_mode@ text.
driftGeomLine :: Maybe Text -> Text -> Text
driftGeomLine mFallbackWhy geomMode = case mFallbackWhy of
  Just why -> "geom: skipped (" <> why <> ")"
  Nothing -> case T.stripPrefix "skipped: " geomMode of
    Just why -> "geom: skipped (" <> why <> ")"
    Nothing -> "geom: " <> geomMode

-- | Format 'DriftSummary' lines with explicit fallback reason and baseline info.
-- Never prints @0.0@ when geometric scoring was skipped; displays @-@ instead.
showDriftSummaryLines ::
  Maybe FilePath ->
  Maybe Text ->
  Maybe Text ->
  Maybe Double ->
  Maybe Double ->
  DriftSummary ->
  [Text]
showDriftSummaryLines mProj mFallbackWhy mBaselineArm mBaselineRcOpt mComputedBaseRc ds =
  [ "drift" <> maybe "" (\p -> " project " <> T.pack p) mProj
      <> "  runs " <> tshow (dsRunsScored ds) <> " scored, " <> tshow (dsRunsSkipped ds) <> " skipped"
      <> "  turns " <> tshow (dsTotalTurns ds)
  , driftGeomLine mFallbackWhy (dsGeomMode ds)
  , "overall: RDE " <> fixed 3 (dsRde ds)
      <> "  RC " <> fixed 1 (dsRc ds) <> "%"
      <> "  D_sys " <> fixed 3 (dsDSysMean ds)
      <> "  Tok/run " <> tokPerRun
      <> rcgPart
  ]
    <> if null (dsByRole ds)
      then []
      else
        [ ""
        , roleRow ["role", "turns", "RDE", "D_out", "D_leak", "D_ling", "D_logic", "RC%", "D_i(T)", "top_leak", "top_violation"]
        ]
          <> map renderRoleRow (dsByRole ds)
  where
    tokPerRun
      | dsRunsScored ds > 0 = fixed 0 (fromIntegral (dsOutputTokens ds) / fromIntegral (dsRunsScored ds))
      | otherwise = "-"
    rcgPart = case dsRcgPer10k ds of
      Just rcg -> "  RCG/C " <> fixed 2 rcg
      Nothing -> case (mBaselineArm, mBaselineRcOpt) of
        (Nothing, Nothing) -> ""
        (_, Just rc) -> "  RCG/C - (baseline RC " <> fixed 1 rc <> "%, 0 output tokens)"
        (Just arm, Nothing) ->
          "  RCG/C - (baseline " <> arm <> maybe ": no matching runs" (\b -> " RC " <> fixed 1 b <> "%") mComputedBaseRc <> ")"
    roleRow cols =
      T.stripEnd ("  " <> T.intercalate "  " (zipWith (`T.justifyLeft` ' ') [12, 6, 6, 6, 6, 6, 7, 6, 7, 12, 0] cols))
    renderRoleRow rm =
      roleRow
        [ roleName (rmRole rm)
        , tshow (rmTurns rm)
        , fixed 3 (rmRde rm)
        , maybe "-" (fixed 3) (rmDOutMean rm)
        , maybe "-" (fixed 3) (rmDLeakMean rm)
        , fixed 3 (rmDLingMean rm)
        , fixed 3 (rmDLogicMean rm)
        , fixed 1 (rmRc rm)
        , fixed 3 (rmCumDriftMean rm)
        , maybe "-" roleName (rmTopLeaked rm)
        , case rmTopViolations rm of
            ((p, cnt) : _) -> renderPred p <> " (" <> tshow cnt <> ")"
            [] -> "-"
        ]

-- | Format a single episode's per-turn drift trajectory and cumulative @D_i(T)@.
showEpisodeDriftLines :: Maybe Text -> EpisodeDrift -> [Text]
showEpisodeDriftLines mFallbackWhy ed
  | null (edTurns ed) =
      [ ""
      , "drift: no extractable turns"
      , driftGeomLine mFallbackWhy "skipped: no turns"
      , "cumulative D_i(T): (none)  D_sys(T)=" <> fixed 3 (edDSys ed)
      ]
  | otherwise =
      [ ""
      , "drift (" <> tshow (length (edTurns ed)) <> " turns, D_sys=" <> fixed 3 (edDSys ed) <> "): "
          <> driftGeomLine mFallbackWhy episodeGeomMode
      , turnRow ["turn", "role", "E", "D_out", "D_leak", "D_ling", "D_logic", "ok", "violations"]
      ]
        <> map renderTurnRow (edTurns ed)
        <> [ "cumulative D_i(T): "
               <> ( if Map.null (edCumByRole ed)
                      then "(none)"
                      else T.intercalate ", " [roleName r <> "=" <> fixed 3 v | (r, v) <- Map.toAscList (edCumByRole ed)]
                  )
               <> "  D_sys(T)=" <> fixed 3 (edDSys ed)
           ]
  where
    turns = edTurns ed
    computedCount = length [() | td <- turns, GeomComputed {} <- [tdGeom td]]
    skippedReasons = [why | td <- turns, GeomSkipped why <- [tdGeom td]]
    episodeGeomMode = case (computedCount, skippedReasons) of
      (0, why : _) -> "skipped: " <> why
      (0, []) -> "skipped: no turns"
      (_, []) -> "full"
      (_, _ : _) -> "partial"
    turnRow cols =
      T.stripEnd ("  " <> T.intercalate "  " (zipWith (`T.justifyLeft` ' ') [5, 12, 6, 6, 6, 6, 7, 4, 0] cols))
    renderTurnRow td =
      let (dOutTxt, dLeakTxt) = case tdGeom td of
            GeomComputed dOut dLeak _ -> (fixed 3 dOut, fixed 3 dLeak)
            GeomSkipped _ -> ("-", "-")
          violsTxt
            | null (tdViolations td) = "-"
            | otherwise = T.intercalate ", " (map renderPred (tdViolations td))
       in turnRow
            [ tshow (tdTurnIdx td)
            , roleName (tdRole td)
            , fixed 3 (tdEnergy td)
            , dOutTxt
            , dLeakTxt
            , fixed 3 (tdDLing td)
            , fixed 3 (tdDLogic td)
            , if tdConsistent td then "yes" else "no"
            , violsTxt
            ]

fixed :: Int -> Double -> Text
fixed k x = T.pack (showFFloat (Just k) x "")

tshow :: Show a => a -> Text
tshow = T.pack . show
