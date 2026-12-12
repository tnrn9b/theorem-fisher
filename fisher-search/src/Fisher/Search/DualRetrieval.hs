-- | Dual-mode retrieval (exact structured filters vs. non-exhaustive
-- semantic BM25 recall), cycle-safe hop-bounded BFS over 'eUses',
-- separated static 'ImportancePrior', and asymmetric verbosity rendering.
module Fisher.Search.DualRetrieval
  ( ImportancePrior (..)
  , HopLimit (..)
  , ExactSpec (..)
  , defaultExactSpec
  , SemanticSpec (..)
  , defaultSemanticSpec
  , RetrievalQuery (..)
  , MatchVerbosity (..)
  , RetrievalHit (..)
  , RetrievalResponse (..)
  , parseRetrievalQuery
  , classifyPrior
  , runDualRetrieval
  , renderDualRetrieval
  ) where

import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Scientific as Sci
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import System.FilePath (normalise)

import qualified Fisher.Py.Re as Re
import Fisher.Search.Bm25 (corpus, rank, tokens)
import Fisher.Search.Facts (goalModule)
import Fisher.Search.Index

data ImportancePrior = PriorHigh | PriorMedium | PriorLow
  deriving (Eq, Ord, Show, Enum, Bounded)

instance ToJSON ImportancePrior where
  toJSON = \case
    PriorHigh -> String "high"
    PriorMedium -> String "medium"
    PriorLow -> String "low"

data HopLimit
  = HopsZero
  | HopsOne
  | HopsUnlimited
  deriving (Eq, Show)

data ExactSpec = ExactSpec
  { esIds :: ![Text]
  , esRegex :: !(Maybe Text)
  , esKinds :: ![Kind]
  , esModule :: !(Maybe Text)
  , esOwner :: !(Maybe Text)
  , esMaxHops :: !HopLimit
  , esLimit :: !Int
  }
  deriving (Eq, Show)

defaultExactSpec :: ExactSpec
defaultExactSpec =
  ExactSpec
    { esIds = []
    , esRegex = Nothing
    , esKinds = []
    , esModule = Nothing
    , esOwner = Nothing
    , esMaxHops = HopsZero
    , esLimit = 20
    }

data SemanticSpec = SemanticSpec
  { ssQuery :: !Text
  , ssLimit :: !Int
  , ssMinRatio :: !Double
  }
  deriving (Eq, Show)

defaultSemanticSpec :: Text -> SemanticSpec
defaultSemanticSpec q =
  SemanticSpec
    { ssQuery = q
    , ssLimit = 10
    , ssMinRatio = 0.35
    }

data RetrievalQuery
  = QueryExact !ExactSpec
  | QuerySemantic !SemanticSpec
  deriving (Eq, Show)

data MatchVerbosity = FullDirect | CompactNeighbor !Int
  deriving (Eq, Show)

data RetrievalHit = RetrievalHit
  { rhEntry :: !Entry
  , rhVerbosity :: !MatchVerbosity
  , rhRelevance :: !Double
  , rhPrior :: !ImportancePrior
  }
  deriving (Eq, Show)

instance ToJSON RetrievalHit where
  toJSON h =
    let e = rhEntry h
        base =
          [ "name" .= eName e
          , "kind" .= kindText (eKind e)
          , "file" .= eFile e
          , "line" .= eLine e
          , "module" .= eModule e
          , "private" .= ePrivate e
          , "relevance" .= rhRelevance h
          , "prior" .= rhPrior h
          ]
     in case rhVerbosity h of
          FullDirect ->
            object
              ( base
                  <> [ "verbosity" .= ("full" :: Text)
                     , "hop" .= (0 :: Int)
                     , "statement" .= eStatement e
                     , "uses" .= eUses e
                     ]
              )
          CompactNeighbor hop ->
            object
              ( base
                  <> [ "verbosity" .= ("compact" :: Text)
                     , "hop" .= hop
                     ]
              )

data RetrievalResponse = RetrievalResponse
  { rrMode :: !Text
  , rrExhaustive :: !Bool
  , rrNotice :: !(Maybe Text)
  , rrHits :: ![RetrievalHit]
  }
  deriving (Eq, Show)

instance ToJSON RetrievalResponse where
  toJSON r =
    object
      [ "mode" .= rrMode r
      , "exhaustive" .= rrExhaustive r
      , "notice" .= rrNotice r
      , "hits" .= rrHits r
      ]

mutualExclusivityErr :: Text
mutualExclusivityErr =
  "Mutual exclusivity error: 'query' (semantic recall) cannot be combined with exact filters (ids, regex, kind, module, owner, max_hops). Issue separate calls."

nonExhaustiveNotice :: Text
nonExhaustiveNotice =
  "Semantic recall results are non-exhaustive leads; use exact filters (ids/regex/module/kind) for complete verification."

-- | Parse a retrieval request JSON object, enforcing strict mutual exclusivity
-- between semantic @query@ and exact filters.
parseRetrievalQuery :: Value -> Either Text RetrievalQuery
parseRetrievalQuery = \case
  Object km -> do
    mQuery <- optNonEmptyText "query" km
    let hasExactKey = any (`nonEmptyExactKey` km) ["ids", "regex", "kind", "module", "owner", "max_hops"]
    case (mQuery, hasExactKey) of
      (Just _, True) -> Left mutualExclusivityErr
      (Just q, False) -> do
        mLim <- optPosInt "limit" km
        mRatio <- optRatio "min_ratio" km
        Right
          ( QuerySemantic
              SemanticSpec
                { ssQuery = q
                , ssLimit = fromMaybe (ssLimit (defaultSemanticSpec q)) mLim
                , ssMinRatio = fromMaybe (ssMinRatio (defaultSemanticSpec q)) mRatio
                }
          )
      (Nothing, _) -> do
        ids <- optTextList "ids" km
        mRegex <- optNonEmptyRawText "regex" km
        kinds <- optKinds "kind" km
        mModule <- optNonEmptyText "module" km
        mOwner <- optNonEmptyText "owner" km
        mHops <- optHopLimit "max_hops" km
        mLim <- optPosInt "limit" km
        let hasExactFilter =
              not (null ids)
                || isJust mRegex
                || not (null kinds)
                || isJust mModule
                || isJust mOwner
        if not hasExactFilter
          then
            Left
              "Empty retrieval query: provide either 'query' (semantic recall) or at least one exact filter (ids, regex, kind, module, owner)."
          else
            Right
              ( QueryExact
                  ExactSpec
                    { esIds = ids
                    , esRegex = mRegex
                    , esKinds = kinds
                    , esModule = mModule
                    , esOwner = mOwner
                    , esMaxHops = fromMaybe (esMaxHops defaultExactSpec) mHops
                    , esLimit = fromMaybe (esLimit defaultExactSpec) mLim
                    }
              )
  _ -> Left "Expected a JSON object for retrieval query."

nonEmptyExactKey :: Text -> KM.KeyMap Value -> Bool
nonEmptyExactKey k km = case KM.lookup (K.fromText k) km of
  Nothing -> False
  Just Null -> False
  Just (String s) -> not (T.null (T.strip s))
  Just (Array a) -> not (V.null a)
  Just _ -> True

optNonEmptyText :: Text -> KM.KeyMap Value -> Either Text (Maybe Text)
optNonEmptyText k km = case KM.lookup (K.fromText k) km of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just (String s) ->
    let t = T.strip s
     in Right (if T.null t then Nothing else Just t)
  Just _ -> Left ("Invalid '" <> k <> "': expected a string.")

optNonEmptyRawText :: Text -> KM.KeyMap Value -> Either Text (Maybe Text)
optNonEmptyRawText k km = case KM.lookup (K.fromText k) km of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just (String s) -> Right (if T.null (T.strip s) then Nothing else Just s)
  Just _ -> Left ("Invalid '" <> k <> "': expected a string.")

optTextList :: Text -> KM.KeyMap Value -> Either Text [Text]
optTextList k km = case KM.lookup (K.fromText k) km of
  Nothing -> Right []
  Just Null -> Right []
  Just (Array arr) -> mapM parseItem (V.toList arr)
  Just _ -> Left ("Invalid '" <> k <> "': expected an array of strings.")
  where
    parseItem = \case
      String s ->
        let t = T.strip s
         in if T.null t
              then Left ("Invalid '" <> k <> "': entries must be non-empty strings.")
              else Right t
      _ -> Left ("Invalid '" <> k <> "': expected an array of strings.")

optKinds :: Text -> KM.KeyMap Value -> Either Text [Kind]
optKinds k km = case KM.lookup (K.fromText k) km of
  Nothing -> Right []
  Just Null -> Right []
  Just (String s) ->
    let t = T.strip s
     in if T.null t then Right [] else (: []) <$> parseKind t
  Just (Array arr) -> mapM parseElem (V.toList arr)
  Just _ -> Left "Invalid 'kind': expected a kind string or array of kind strings."
  where
    parseElem = \case
      String s -> parseKind (T.strip s)
      _ -> Left "Invalid 'kind': expected kind strings."
    parseKind t =
      case lookup (T.toLower t) [(kindText kd, kd) | kd <- [minBound .. maxBound]] of
        Just kd -> Right kd
        Nothing -> Left ("Unknown declaration kind: " <> t)

optHopLimit :: Text -> KM.KeyMap Value -> Either Text (Maybe HopLimit)
optHopLimit k km = case KM.lookup (K.fromText k) km of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just (Number sci) -> case Sci.toBoundedInteger sci :: Maybe Int of
    Just 0 -> Right (Just HopsZero)
    Just 1 -> Right (Just HopsOne)
    Just (-1) -> Right (Just HopsUnlimited)
    _ -> Left "Invalid 'max_hops': expected 0, 1, or -1."
  Just _ -> Left "Invalid 'max_hops': expected 0, 1, or -1."

optPosInt :: Text -> KM.KeyMap Value -> Either Text (Maybe Int)
optPosInt k km = case KM.lookup (K.fromText k) km of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just (Number sci) -> case Sci.toBoundedInteger sci :: Maybe Int of
    Just n | n >= 1 -> Right (Just n)
    _ -> Left ("Invalid '" <> k <> "': expected a positive integer.")
  Just _ -> Left ("Invalid '" <> k <> "': expected a positive integer.")

optRatio :: Text -> KM.KeyMap Value -> Either Text (Maybe Double)
optRatio k km = case KM.lookup (K.fromText k) km of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just (Number sci) ->
    let d = Sci.toRealFloat sci :: Double
     in if d >= 0 && d <= 1
          then Right (Just d)
          else Left ("Invalid '" <> k <> "': expected a number between 0 and 1.")
  Just _ -> Left ("Invalid '" <> k <> "': expected a number between 0 and 1.")

-- | Static structural importance prior, independent of any query.
classifyPrior :: Entry -> ImportancePrior
classifyPrior e = case eKind e of
  KTheorem -> PriorHigh
  KLemma -> PriorHigh
  KDef -> PriorMedium
  KAbbrev -> PriorMedium
  KStructure -> PriorMedium
  KClass -> PriorMedium
  KInductive -> PriorMedium
  KInstance -> PriorLow
  KAxiom -> PriorLow
  KOpaque -> PriorLow

-- | Execute either an exact structured query (with cycle-safe hop-bounded BFS)
-- or a semantic BM25 recall query over declarations visible from @(file, line)@.
runDualRetrieval :: Index -> FilePath -> Int -> RetrievalQuery -> Either Text RetrievalResponse
runDualRetrieval ix file line = \case
  QueryExact es -> runExact ix file line es
  QuerySemantic ss -> runSemantic ix file line ss

visibleEntries :: Index -> FilePath -> Int -> [(Int, Entry)]
visibleEntries ix file line = case goalModule ix file of
  Nothing -> []
  Just gm ->
    let closure = importClosure ix gm
        visible e
          | eModule e == gm = eLine e < line
          | otherwise = not (ePrivate e) && Set.member (eModule e) closure
     in [(i, e) | (i, e) <- zip [0 ..] (ixEntries ix), visible e]

runExact :: Index -> FilePath -> Int -> ExactSpec -> Either Text RetrievalResponse
runExact ix file line es = do
  let hasFilter =
        not (null (esIds es))
          || isJust (esRegex es)
          || not (null (esKinds es))
          || isJust (esModule es)
          || isJust (esOwner es)
  if not hasFilter
    then Left "Exact retrieval requires at least one filter (ids, regex, kind, module, or owner)."
    else do
      mRx <- traverse compilePat (esRegex es)
      let vis = visibleEntries ix file line
          visMap = M.fromList vis
          idSet = Set.fromList (esIds es)
          kindSet = Set.fromList (esKinds es)
          matches e =
            (Set.null idSet || Set.member (eName e) idSet || Set.member (entryKey e) idSet)
              && maybe True (\rx -> isJust (Re.search rx (eName e)) || isJust (Re.search rx (eStatement e))) mRx
              && (Set.null kindSet || Set.member (eKind e) kindSet)
              && maybe True (`matchesModule` e) (esModule es)
              && maybe True (`matchesOwner` e) (esOwner es)
          direct = [(i, e) | (i, e) <- vis, matches e]
          neighbors = expandBfs (esMaxHops es) (ixByName ix) visMap direct
          directTagged = [(0 :: Int, classifyPrior e, i, RetrievalHit e FullDirect 1.0 (classifyPrior e)) | (i, e) <- direct]
          neighborTagged =
            [ (hop, classifyPrior e, i, RetrievalHit e (CompactNeighbor hop) 1.0 (classifyPrior e))
            | (i, e, hop) <- neighbors
            ]
          ordered = map (\(_, _, _, h) -> h) (sortOn (\(hop, pri, idx, _) -> (hop, pri, idx)) (directTagged <> neighborTagged))
          capped = take (max 0 (esLimit es)) ordered
      Right
        RetrievalResponse
          { rrMode = "exact"
          , rrExhaustive = True
          , rrNotice = Nothing
          , rrHits = capped
          }
  where
    compilePat pat = case Re.compile [] pat of
      Left err -> Left ("Invalid regex pattern: " <> T.pack err)
      Right rx -> Right rx

matchesModule :: Text -> Entry -> Bool
matchesModule m e =
  let em = eModule e
   in em == m || (m <> ".") `T.isPrefixOf` em

matchesOwner :: Text -> Entry -> Bool
matchesOwner owner e =
  let o = T.strip owner
      oNorm = T.pack (normalise (T.unpack o))
      oSlash = if "/" `T.isSuffixOf` oNorm then oNorm else oNorm <> "/"
      fNorm = T.pack (normalise (eFile e))
      fileMatch = fNorm == oNorm || oSlash `T.isPrefixOf` fNorm
      nsMatch = eName e == o || (o <> ".") `T.isPrefixOf` eName e
   in fileMatch || nsMatch

expandBfs :: HopLimit -> M.Map Text Int -> M.Map Int Entry -> [(Int, Entry)] -> [(Int, Entry, Int)]
expandBfs hopLim byName visMap direct = case hopLim of
  HopsZero -> []
  _ -> go (Set.fromList (map fst direct)) (Seq.fromList [(i, e, 0 :: Int) | (i, e) <- direct]) []
  where
    maxHop = case hopLim of
      HopsZero -> Just 0
      HopsOne -> Just 1
      HopsUnlimited -> Nothing
    go _ Seq.Empty acc = reverse acc
    go seen ((_, e, h) Seq.:<| q) acc
      | maybe False (h >=) maxHop = go seen q acc
      | otherwise =
          let nextHop = h + 1
              cands =
                [ (ni, ne)
                | k <- eUses e
                , Just ni <- [M.lookup k byName]
                , Just ne <- [M.lookup ni visMap]
                , Set.notMember ni seen
                ]
              (seen', added) = foldl' step (seen, []) cands
              step (s, xs) (ni, ne)
                | Set.member ni s = (s, xs)
                | otherwise = (Set.insert ni s, (ni, ne) : xs)
              addedOrd = reverse added
              q' = q <> Seq.fromList [(ni, ne, nextHop) | (ni, ne) <- addedOrd]
              acc' = foldl' (\a (ni, ne) -> (ni, ne, nextHop) : a) acc addedOrd
           in go seen' q' acc'

runSemantic :: Index -> FilePath -> Int -> SemanticSpec -> Either Text RetrievalResponse
runSemantic ix file line ss
  | T.null (T.strip (ssQuery ss)) = Left "Semantic query cannot be empty."
  | otherwise =
      let vis = visibleEntries ix file line
          visMap = M.fromList vis
          corp = corpus [(i, tokens (eName e <> " " <> eStatement e)) | (i, e) <- vis]
          ranked = rank corp (tokens (ssQuery ss))
          filtered = case ranked of
            [] -> []
            ((_, best) : _) ->
              let cutoff = best * ssMinRatio ss
               in mapMaybe
                    ( \(i, sc) ->
                        if sc >= cutoff
                          then (\e -> (i, sc, e)) <$> M.lookup i visMap
                          else Nothing
                    )
                    ranked
          hits = take (max 0 (ssLimit ss)) (clusterAndSort filtered)
       in Right
            RetrievalResponse
              { rrMode = "semantic"
              , rrExhaustive = False
              , rrNotice = Just nonExhaustiveNotice
              , rrHits = hits
              }

-- | 'ranked' is sorted descending by BM25 score. Group adjacent scores within
-- 1e-9 of the cluster head and break ties strictly inside that cluster using
-- static 'ImportancePrior' (then index position).
clusterAndSort :: [(Int, Double, Entry)] -> [RetrievalHit]
clusterAndSort [] = []
clusterAndSort ((i0, sc0, e0) : rest) =
  let (same, later) = span (\(_, sc, _) -> sc0 - sc <= 1e-9) rest
      grp = (i0, sc0, e0) : same
      sortedGrp = sortOn (\(idx, _, ent) -> (classifyPrior ent, idx)) grp
      mkHit (_, sc, ent) = RetrievalHit ent FullDirect sc (classifyPrior ent)
   in map mkHit sortedGrp <> clusterAndSort later

-- | Render a 'RetrievalResponse' with asymmetric verbosity ('FullDirect' vs.
-- compact 1-line 'CompactNeighbor'), prepending 'rrNotice' when present and
-- capping cleanly at @maxChars@.
renderDualRetrieval :: Int -> RetrievalResponse -> Text
renderDualRetrieval maxChars resp
  | maxChars <= 0 = ""
  | otherwise =
      let prefix = maybe [] (: []) (rrNotice resp)
          body = case rrHits resp of
            [] -> ["(no matches)"]
            hs -> map renderHit hs
       in joinWithin maxChars (prefix <> body)

renderHit :: RetrievalHit -> Text
renderHit h = case rhVerbosity h of
  FullDirect ->
    let e = rhEntry h
     in "["
          <> kindText (eKind e)
          <> " | "
          <> priorText (rhPrior h)
          <> "] "
          <> eName e
          <> " ("
          <> T.pack (eFile e)
          <> ":"
          <> T.pack (show (eLine e))
          <> ")\n  "
          <> eStatement e
  CompactNeighbor hop ->
    let e = rhEntry h
        raw =
          "[hop "
            <> T.pack (show hop)
            <> "] "
            <> kindText (eKind e)
            <> " "
            <> collapseWs (eName e)
            <> " ("
            <> collapseWs (eModule e)
            <> ")"
     in capLine 120 raw

priorText :: ImportancePrior -> Text
priorText = \case
  PriorHigh -> "high"
  PriorMedium -> "medium"
  PriorLow -> "low"

collapseWs :: Text -> Text
collapseWs = T.unwords . T.words

capLine :: Int -> Text -> Text
capLine n t
  | T.length t <= n = t
  | n <= 3 = T.take n t
  | otherwise = T.take (n - 3) t <> "..."

joinWithin :: Int -> [Text] -> Text
joinWithin cap = \case
  [] -> ""
  (b0 : bs)
    | T.length b0 > cap -> T.take cap b0
    | otherwise -> go b0 bs
  where
    go acc [] = acc
    go acc (b : rest) =
      let next = acc <> "\n" <> b
       in if T.length next <= cap
            then go next rest
            else
              let trunc = acc <> "\n... (truncated)"
               in if T.length trunc <= cap then trunc else acc
