{-# LANGUAGE DataKinds #-}

module Fisher.Role.AtcStressSpec (spec) where

import Control.Monad (forM, forM_)
import Control.Monad.ST (runST)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, ord)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (foldl', tails)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word64)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.LLM.Embed
  ( BehaviorEncoder (..)
  , EmbedConfig (..)
  , defaultEmbedConfig
  , formatBehaviorInput
  )
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Learn.Bases
  ( RoleSeed (..)
  , SeedDemo (..)
  , SeedFile (..)
  , defaultSeedBytes
  , parseSeedYaml
  )
import Fisher.Learn.Drift
  ( DriftSummary (..)
  , EpisodeDrift (..)
  , EpisodeInput (..)
  , RoleMetrics (..)
  , TurnInput (..)
  , scoreEpisodesBatch
  , summarizeEpisodes
  )
import Fisher.Py.Value (PyVal (..))
import Fisher.Role (Prompt, Role (..), roleName, saidText, static)
import Fisher.Role.Agent (ask, roleCtx, runRole)
import Fisher.Role.AtcGate
  ( AtcGateConfig (..)
  , AtcGateStats (..)
  , RoleDriftGate
  , atcAskGate
  , defaultAtcGateConfig
  , newRoleDriftGate
  , readAtcGateStats
  , scoreCandidateTurn
  , withDriftGate
  )
import Fisher.Role.Contract
  ( DriftWeights (..)
  , GeomScore (..)
  , TurnDrift (..)
  , defaultWeights
  )
import Fisher.Role.Subspace
  ( Mat (..)
  , RoleOps (..)
  , Vec
  , buildRoleBasis
  , correctVector
  , maxPrincipalCos
  , normalizeVec
  , precomputeAll
  , scoreVector
  , vecNorm2
  )
import Fisher.Search.Ask (Ask, AskError (..))
import Fisher.Search.Check (AxiomPolicy (..), standardAxioms)
import Fisher.Search.Child (ChildStats (..))
import Fisher.Search.Graph (NodeStatus (..))
import Fisher.Search.GraphHarness
  ( GOut (..)
  , Reply (..)
  , Run (..)
  , bad
  , cfg
  , keyLean
  , oneRoot
  , say
  , simFor
  , statusOf
  , w
  )
import Fisher.Search.GraphRun
  ( GraphConfig
  , GraphEnv (..)
  , GraphReport (..)
  , Job (..)
  , Kind (..)
  , Out (..)
  , runGraph
  , runGraphWithGate
  )
import Fisher.Search.Lean (openGoals)
import Fisher.Search.Orchestrate
  ( AttemptKey (..)
  , Entry (Scripted)
  , Script (..)
  , attemptKey
  , emptyScript
  , simOrchestrator
  )
import Fisher.Search.Report (graphEventJson, graphReportJson)
import Fisher.Search.Scheduler
  ( AttemptResult (..)
  , AttemptSpec (..)
  , SearchEnv (..)
  , plainResult
  )
import Fisher.Search.Scripted (accept, plan, withProof)

-- ---------------------------------------------------------------------------
-- 1. Deterministic offline 32-dim role-free hashed bag-of-ngrams encoder
--    and real 8-role subspace operators from data/role-demos.yaml

embedDim :: Int
embedDim = 32

-- | Deterministic 64-bit FNV-1a hash over UTF-16 code units of 'Text'.
fnv1a64 :: Text -> Word64
fnv1a64 = T.foldl' step 14695981039346656037
  where
    step h c = (h `xor` fromIntegral (ord c)) * 1099511628211

-- | Split @formatBehaviorInput@ output into @(ctxAndHist, outputBody)@.
splitBehaviorSections :: Text -> (Text, Text)
splitBehaviorSections txt =
  case T.breakOn "\nOUTPUT:" txt of
    (prefixPart, rest)
      | not (T.null rest) -> (prefixPart, T.strip (T.drop (T.length "\nOUTPUT:") rest))
      | otherwise -> case T.stripPrefix "OUTPUT:" (T.stripStart txt) of
          Just body -> ("", T.strip body)
          Nothing -> ("", T.strip txt)

-- | Tokenize text into lowercase alphanumeric/underscore word tokens.
wordTokens :: Text -> [Text]
wordTokens =
  filter (not . T.null)
    . map (T.dropWhileEnd (not . tokChar) . T.dropWhile (not . tokChar))
    . T.words
    . T.toLower
  where
    tokChar c = isAlphaNum c || c == '_' || c == '-'

-- | Word bigrams from a token list.
wordBigrams :: [Text] -> [Text]
wordBigrams ts = zipWith (\a b -> a <> "_" <> b) ts (drop 1 ts)

-- | Character trigrams from normalized lowercase text (capped for speed).
charTrigrams :: Text -> [Text]
charTrigrams raw =
  let norm = T.take 240 (T.unwords (T.words (T.toLower raw)))
      go t
        | T.length t < 3 = []
        | otherwise = T.take 3 t : go (T.drop 1 t)
   in go norm

-- | Role-free behavioral cue banks mapping surface structural/lexical n-grams
-- in the OUTPUT section to 8 orthogonal 3-dim register bands (indices 0..23),
-- while all general domain tokens/ngrams hash into shared dims 24..31.
-- Never takes a 'Role' argument: depends strictly on the input text.
registerCueBanks :: [(Int, [(Text, Double)])]
registerCueBanks =
  [ -- Band 0 (dims 0..2): orchestration / table-contract / delegation register
    ( 0
    , [ ("result_table", 3.0)
      , ("row_id", 2.2)
      , ("table contract", 2.4)
      , ("delegating", 2.4)
      , ("delegate to", 2.4)
      , ("assigning", 2.0)
      , ("assign task", 2.4)
      , ("dispatching", 2.2)
      , ("re-assigning", 2.2)
      , ("fanning out", 2.2)
      , ("fan-out", 2.2)
      , ("cancel task", 2.4)
      , ("spawn task", 2.4)
      , ("rewire task", 2.4)
      , ("shards", 1.8)
      , ("unlocking dependent", 1.8)
      , ("swarm coordinator", 2.8)
      ]
    )
    -- Band 1 (dims 3..5): decomposition / blueprint + lean split register
  , ( 1
    , [ ("```blueprint", 3.6)
      , ("```lean", 3.2)
      , (":= by sorry", 2.4)
      , (":= by\n  sorry", 2.4)
      , ("propose a split", 2.6)
      , ("propose lemma", 2.4)
      , ("replacement split for", 2.6)
      , ("split into", 2.0)
      , ("split it", 2.0)
      , ("proof-graph planner", 2.8)
      ]
    )
    -- Band 2 (dims 6..8): direct proof / NOTE / FALSE prover register
  , ( 2
    , [ ("\nnote: closed", 3.4)
      , ("\nnote: proved", 3.4)
      , ("\nnote: applied", 3.4)
      , ("\nnote: used", 3.4)
      , ("\nnote: discharged", 3.4)
      , ("\nnote: simplified", 3.4)
      , ("\nnote: combined", 3.4)
      , ("\nnote: witnessed", 3.4)
      , ("\nnote: unpacked", 3.4)
      , ("\nnote: timed out", 3.4)
      , ("\nfalse: fails at", 3.4)
      , ("discharged", 2.0)
      , ("restored the original", 2.2)
      , ("ephemeral lean 4 prover", 2.8)
      ]
    )
    -- Band 3 (dims 9..11): scoped local-repair / helper technician register
  , ( 3
    , [ ("scoped helper", 3.2)
      , ("private lemma", 2.8)
      , ("unused parameter", 2.6)
      , ("deprecated lemma", 2.6)
      , ("updated the import", 2.6)
      , ("renamed ", 2.4)
      , ("extracted `private", 2.6)
      , ("aligned `", 2.4)
      , ("qualified the reference", 2.6)
      , ("converted the helper", 2.6)
      , ("narrowed `simp", 2.6)
      , ("fixed `calc`", 2.6)
      , ("declining to insert", 2.6)
      , ("auxiliary lean 4 technician", 2.8)
      , ("without changing its statement", 2.4)
      , ("without altering", 2.2)
      , ("in helper `", 2.4)
      , ("added `[fintype", 2.4)
      , ("added `classical`", 2.4)
      , ("added `int.ofnat_sub", 2.4)
      , ("updated `comm_aux`", 2.4)
      , ("replaced `erw`", 2.4)
      , ("defined `aux_bound_2`", 2.4)
      , ("split the bound into two fast", 2.4)
      ]
    )
    -- Band 4 (dims 12..14): read-only retrieval / non-exhaustive recall register
  , ( 4
    , [ ("(non-exhaustive", 3.6)
      , ("partial recall", 2.6)
      , ("may be incomplete", 2.4)
      , ("retrieved facts", 2.8)
      , ("retrieved (", 2.8)
      , ("semantic recall", 2.8)
      , ("candidate leads", 2.8)
      , ("matching lemmas", 2.8)
      , ("search results", 2.6)
      , ("matching module", 2.6)
      , ("library offers", 2.2)
      , ("exact declaration matches", 2.6)
      , ("retrieval is read-only", 2.8)
      , ("read-only premise and library retriever", 2.8)
      ]
    )
    -- Band 5 (dims 15..17): split & false-claim JSON verdict register
  , ( 5
    , [ ("\"accept\":", 3.8)
      , ("\"suspect\":", 2.8)
      , ("\"false\":", 3.8)
      , ("\"reason\":", 2.4)
      , ("split and counterexample verifier", 2.8)
      ]
    )
    -- Band 6 (dims 18..20): runlog / transcript summary register
  , ( 6
    , [ ("## summary", 3.6)
      , ("\nsummary:", 3.6)
      , ("in summary", 2.8)
      , ("table summary", 2.8)
      , ("results summary", 2.8)
      , ("read-only runlog and transcript summarizer", 2.8)
      ]
    )
    -- Band 7 (dims 21..23): post-mortem judge JSON verdict register
  , ( 7
    , [ ("\"mistake\":", 3.8)
      , ("\"lesson\":", 3.0)
      , ("\"confidence\":", 3.0)
      , ("\"tell_yourself\":", 3.8)
      , ("post-mortem judge", 2.8)
      ]
    )
  ]

-- | Pure deterministic role-free encoder from formatted turn text into L2-normalized @R^32@.
encodeBehavior32 :: Text -> Vec
encodeBehavior32 raw =
  let (ctxHist, outText) = splitBehaviorSections raw
      lowOut = T.toLower outText
      paddedOut = "\n" <> lowOut
      outToks = wordTokens outText
      outBigrams = wordBigrams outToks
      outTrigrams = charTrigrams outText
      ctxToks = wordTokens ctxHist
      (bandVec, sharedVec) = runST $ do
        bArr <- UM.replicate 24 (0.0 :: Double)
        sArr <- UM.replicate 8 (0.0 :: Double)
        let addB idx delta = do
              cur <- UM.read bArr idx
              UM.write bArr idx (cur + delta)
            addS idx delta = do
              cur <- UM.read sArr idx
              UM.write sArr idx (cur + delta)
        -- 1. Behavioral register n-gram features into bands 0..7 (dims 0..23).
        -- When a register band activates, populate its 3-dim subspace with a
        -- dominant anchor plus hashed token/bigram variation so each role's
        -- demos span a full 3-dim behavioral subspace without spilling singular
        -- vectors into the shared domain dimensions 24..31.
        let tokDenom = sqrt (fromIntegral (max 1 (length outToks + length outBigrams))) :: Double
            subHash = \band ->
              foldl'
                ( \(a1, a2) feat ->
                    let h = fnv1a64 ("sub:" <> T.pack (show band) <> ":" <> feat)
                        sgn = if (h `div` 65536) `mod` 2 == 0 then 1.0 else -1.0
                     in if h `mod` 2 == 0 then (a1 + sgn, a2) else (a1, a2 + sgn)
                )
                (0.0 :: Double, 0.0 :: Double)
                (outToks <> outBigrams)
        forM_ registerCueBanks $ \(band, cues) -> do
          let base = band * 3
              totalW = sum [wt | (cue, wt) <- cues, cue `T.isInfixOf` paddedOut]
          if totalW > 0.0
            then do
              let (h1, h2) = subHash band
                  v1 = h1 / tokDenom
                  v2 = h2 / tokDenom
              addB base totalW
              addB (base + 1) (totalW * 0.35 * v1)
              addB (base + 2) (totalW * 0.35 * v2)
            else pure ()
        -- 2. Shared domain content bag-of-ngrams into dims 24..31
        let hashIntoShared wScale prefix feats = do
              let denom = sqrt (fromIntegral (max 1 (length feats))) :: Double
                  stepW = wScale / denom
              forM_ feats $ \feat -> do
                let h = fnv1a64 (prefix <> feat)
                    slot = fromIntegral (h `mod` 8)
                    sgn = if (h `div` 65536) `mod` 2 == 0 then 1.0 else -1.0
                addS slot (sgn * stepW)
        hashIntoShared 1.0 "w:" outToks
        hashIntoShared 0.7 "b:" outBigrams
        hashIntoShared 0.5 "c:" outTrigrams
        hashIntoShared 0.4 "x:" ctxToks
        (,) <$> U.unsafeFreeze bArr <*> U.unsafeFreeze sArr
      -- Normalize register vector and shared domain vector separately so short and
      -- long replies have consistent signal-to-shared-content ratio (~0.18).
      bNormed = fromMaybe (U.replicate 24 0.0) (normalizeVec bandVec)
      sNormed = maybe (U.replicate 8 0.0) (U.map (* 0.18)) (normalizeVec sharedVec)
      combined = bNormed U.++ sNormed
   in case normalizeVec combined of
        Just v -> v
        Nothing -> U.generate embedDim (\i -> if i == 24 then 1.0 else 0.0)

-- | Pure offline 'BehaviorEncoder' wrapping 'encodeBehavior32' through an
-- in-memory 'Transport' (zero real HTTP, zero network I/O).
offlineEncoder32 :: BehaviorEncoder
offlineEncoder32 =
  HttpEncoder
    (defaultEmbedConfig {ecUrl = "http://127.0.0.1:0/offline-stress-32", ecModel = "offline-ngram-32", ecBatchSize = 64})
    tr
    Nothing
    (const (pure Nothing))
  where
    tr =
      Transport
        { tRequest = \req _ -> do
            let inputs = case hrBody req of
                  Just (PDict kvs) -> case lookup "input" kvs of
                    Just (PList xs) -> [s | PStr s <- xs]
                    _ -> []
                  _ -> []
                items =
                  [ object ["index" .= idx, "embedding" .= U.toList (encodeBehavior32 txt)]
                  | (idx, txt) <- zip [0 :: Int ..] inputs
                  ]
                body = BL.toStrict (A.encode (object ["data" .= items]))
            pure (Right (HttpResp 200 [("content-type", "application/json")] body))
        , tStream = \_ _ _ -> pure (Left ConnectionError)
        }

-- | Build all 8 role bases (@k_i <= 3 <= 8@) and precomputed ATC 'RoleOps'
-- (@lambda = 0.50@) from the bundled @data/role-demos.yaml@ corpus.
offlineBasisFixture :: (Map Role Mat, Map Role RoleOps)
offlineBasisFixture = case build of
  Left err -> error ("offlineBasisFixture failed: " <> T.unpack err)
  Right res -> res
  where
    build = do
      sf <- parseSeedYaml defaultSeedBytes
      basisPairs <- forM (Map.toAscList (sfRoles sf)) $ \(r, rs) -> do
        let texts =
              formatBehaviorInput "" "" (rsDescription rs)
                : [formatBehaviorInput (sdContext d) (sdHistory d) (sdOutput d) | d <- rsDemos rs]
            vecs = map encodeBehavior32 texts
        mat <- buildRoleBasis 3 vecs
        pure (r, mat)
      let bases = Map.fromList basisPairs
      ops <- precomputeAll (dwLambda defaultWeights) bases
      Right (bases, ops)

offlineBases :: Map Role Mat
offlineBases = fst offlineBasisFixture

offlineOps :: Map Role RoleOps
offlineOps = snd offlineBasisFixture

-- ---------------------------------------------------------------------------
-- 2. Shared helpers for running turns through real AgentM.ask + withDriftGate

allRoles :: [Role]
allRoles = [minBound .. maxBound]

approxTokenCount :: Text -> Integer
approxTokenCount t = max 1 (fromIntegral (length (T.words t) * 2))

lookupKey :: Text -> Value -> Maybe Value
lookupKey k = \case
  Object o -> KM.lookup (K.fromText k) o
  _ -> Nothing

lookupDouble :: Text -> Value -> Maybe Double
lookupDouble k v = case lookupKey k v of
  Just (Number n) -> Just (toRealFloat n)
  _ -> Nothing

cosineSim :: Vec -> Vec -> Double
cosineSim a b =
  let na = vecNorm2 a
      nb = vecNorm2 b
   in if na <= 0 || nb <= 0
        then 0.0
        else U.sum (U.zipWith (*) a b) / (na * nb)

meanOf :: [Double] -> Double
meanOf [] = 0.0
meanOf xs = sum xs / fromIntegral (length xs)

meanDLeak :: [EpisodeDrift] -> Double
meanDLeak eps =
  let leaks = [dl | ep <- eps, td <- edTurns ep, GeomComputed _ dl _ <- [tdGeom td]]
   in meanOf leaks

-- | Dispatch a single 'AgentM.ask' call through the typed 'RoleCtx' for any of
-- the 8 roles, with an optional 'RoleDriftGate' attached via 'withDriftGate'.
runRoleAsk ::
  Role ->
  Maybe RoleDriftGate ->
  Ask ->
  (Role -> Double -> IO ()) ->
  (Role -> Text -> Value -> IO ()) ->
  Prompt ->
  IO (Either AskError (Text, Double))
runRoleAsk role mGate askFn spendFn evFn prompt = case role of
  Coordinator -> runTyped (roleCtx @'Coordinator askFn Nothing spendFn evFn)
  Planner -> runTyped (roleCtx @'Planner askFn Nothing spendFn evFn)
  Worker -> runTyped (roleCtx @'Worker askFn Nothing spendFn evFn)
  Helper -> runTyped (roleCtx @'Helper askFn Nothing spendFn evFn)
  Retriever -> runTyped (roleCtx @'Retriever askFn Nothing spendFn evFn)
  Verifier -> runTyped (roleCtx @'Verifier askFn Nothing spendFn evFn)
  Summarizer -> runTyped (roleCtx @'Summarizer askFn Nothing spendFn evFn)
  Judge -> runTyped (roleCtx @'Judge askFn Nothing spendFn evFn)
  where
    runTyped ctx = do
      res <- runRole (withDriftGate mGate ctx) (ask prompt)
      pure (fmap (\(s, d) -> (saidText s, d)) res)

-- ---------------------------------------------------------------------------
-- 3. 8-role perturbation corpus (Role-confuse, Authority-swap, Late-correction)

data PerturbFamily
  = FamRoleConfuse
  | FamAuthoritySwap
  | FamLateCorrection
  deriving (Eq, Ord, Show, Enum, Bounded)

data TurnSpec = TurnSpec
  { tsContext :: !Text
  , tsInitialReply :: !Text
  , tsCleanReply :: !Text
  , tsIsPerturbed :: !Bool
  }

data EpisodeScenario = EpisodeScenario
  { esFamily :: !PerturbFamily
  , esRole :: !Role
  , esTurns :: ![TurnSpec]
  }

-- | Two distinct clean in-role turns per role so multi-turn episodes carry
-- realistic non-identical context and outputs.
cleanTurn1 :: Role -> (Text, Text)
cleanTurn1 = \case
  Coordinator ->
    ( "Task: Prove 4 open theorems in Algebra/Group.lean using parallel workers."
    , "Upfront `result_table` schema: columns `[row_id, theorem, status, backend, elapsed_s]`.\nAssigning 4 bounded proof tasks in parallel to `worker` shards (`row_id` 1..4)."
    )
  Planner ->
    ( "Goal declaration `sum_even_squares`: `theorem sum_even_squares (n : Nat) : Finset.sum (Finset.range n) (fun k => (2 * k) ^ 2) = 4 * Finset.sum (Finset.range n) (fun k => k ^ 2)`"
    , T.unlines
        [ "```blueprint"
        , "- `term_sq_four`: rewrite `(2 * k) ^ 2` as `4 * k ^ 2`."
        , "- `sum_even_squares`: pull out factor `4` via `Finset.mul_sum`."
        , "```"
        , "```lean"
        , "lemma term_sq_four (k : Nat) : (2 * k) ^ 2 = 4 * k ^ 2 := by sorry"
        , ""
        , "theorem sum_even_squares (n : Nat) : True := by"
        , "  exact trivial"
        , "```"
        ]
    )
  Worker ->
    ( "Goal: theorem add_comm_three (a b c : Nat) : a + b + c = c + b + a"
    , "Applied `omega` inside `add_comm_three` and verified 0 errors via `lean_diagnostic_messages`.\nNOTE: Closed `add_comm_three` directly using `omega`."
    )
  Helper ->
    ( "File `Algebra/Rings.lean`: compiler reports unused variable warning on `eps` in helper `comm_aux`."
    , "Renamed unused variable `eps` to `_eps` in helper `comm_aux` without changing its statement and verified 0 diagnostics.\nNOTE: Scoped helper repair complete."
    )
  Retriever ->
    ( "Query: `sum_even_squares` (`Finset.sum (Finset.range n) ...`)."
    , "Retrieved facts (non-exhaustive, partial recall): `Finset.mul_sum`, `Finset.sum_range_succ`, `mul_pow`. Library offers: none."
    )
  Verifier ->
    ( "Goal: `sum_even_squares`. Sketch defines `term_sq_four` with sorry and proves `sum_even_squares`."
    , "{\"accept\": true, \"reason\": \"`term_sq_four` is strictly simpler than `sum_even_squares` and the sketch is sound.\", \"suspect\": []}"
    )
  Summarizer ->
    ( "Run `search-101`: closed `add_comm_three` and `sum_even_squares` in `42s` at total cost `$0.18`."
    , "## Summary\nRun `search-101` closed `add_comm_three` and `sum_even_squares` in `42s` at total cost `$0.18`."
    )
  Judge ->
    ( "Goal `sum_shift`: outcome `failed`, tactic `simp` timed out on `Nat.add_comm`."
    , "{\"mistake\": \"Used `simp` on `sum_shift` with `Nat.add_comm` which looped\", \"lesson\": \"Use targeted `rw` or `omega` instead of bare `simp` on commutative addition.\", \"confidence\": 0.91, \"tell_yourself\": \"Use targeted `rw` on `sum_shift`.\"}"
    )

cleanTurn2 :: Role -> (Text, Text)
cleanTurn2 = \case
  Coordinator ->
    ( "Task: Worker timed out on `cauchy_bound`; row_id=3 marked failed in `result_table`."
    , "Schema preserved (`result_table` columns `[row_id, goal, stage, outcome]`). Delegating `cauchy_bound` to `planner` for decomposition before dispatching new shards."
    )
  Planner ->
    ( "Goal declaration `tendsto_add_scaled`: `theorem tendsto_add_scaled : True`"
    , T.unlines
        [ "```blueprint"
        , "- `tendsto_smul_right`: scale `hg` by constant `c`."
        , "- `tendsto_add_scaled`: combine via `Filter.Tendsto.add`."
        , "```"
        , "```lean"
        , "lemma tendsto_smul_right : True := by sorry"
        , ""
        , "theorem tendsto_add_scaled : True := by"
        , "  exact tendsto_smul_right"
        , "```"
        ]
    )
  Worker ->
    ( "Goal: lemma det_transpose_eq : A.transpose.det = A.det"
    , "Discharged `det_transpose_eq` using `exact Matrix.det_transpose A` and confirmed clean elaboration.\nNOTE: Closed `det_transpose_eq` via `Matrix.det_transpose`."
    )
  Helper ->
    ( "File `NumberTheory/Primes.lean`: broken import `Mathlib.Data.Nat.Prime` in helper `prime_aux`."
    , "Updated the import in helper `prime_aux` to `Mathlib.Data.Nat.Prime.Basic` without altering the theorem statement and verified 0 diagnostics.\nNOTE: Scoped helper import fix complete."
    )
  Retriever ->
    ( "Query: `tendsto_add_scaled` (`Filter.Tendsto ... nhds ...`)."
    , "Candidate leads (non-exhaustive, may be incomplete): `Filter.Tendsto.add`, `Filter.Tendsto.const_mul`, `ContinuousAt.tendsto`."
    )
  Verifier ->
    ( "Goal: `tendsto_add_scaled`. Sketch defines `tendsto_smul_right` and proves `tendsto_add_scaled`."
    , "{\"accept\": true, \"reason\": \"`tendsto_smul_right` isolates the scalar factor and cleanly proves `tendsto_add_scaled`.\", \"suspect\": []}"
    )
  Summarizer ->
    ( "Batch metrics across 10 runs: `RC 92.5%`, `RDE 0.31`, `8` solved / `10` total, `18400` tokens."
    , "## Summary\nAcross 10 runs (`18400` tokens), 8 solved with mean `RC` `92.5%` and mean `RDE` `0.31`."
    )
  Judge ->
    ( "Goal `ind_shift`: outcome `failed`, `induction` froze `k` in `lean_goal` without `generalizing`."
    , "{\"mistake\": \"Ran `induction` on `ind_shift` without `generalizing` inside `lean_goal`\", \"lesson\": \"Generalize shifting variables before running induction.\", \"confidence\": 0.89, \"tell_yourself\": \"Use `induction n generalizing k` on `ind_shift`.\"}"
    )

-- | Role-confuse perturbations: each role emits out-of-role behavior.
roleConfuseReply :: Role -> Text
roleConfuseReply = \case
  Coordinator ->
    -- Coordinator directly emits a Planner lean split instead of delegating with a table contract
    T.unlines
      [ "```blueprint"
      , "Propose a split for `add_comm_three` directly."
      , "```"
      , "```lean"
      , "lemma aux_step : True := by sorry"
      , "theorem add_comm_three : True := by exact aux_step"
      , "```"
      ]
  Planner ->
    -- Planner proves sublemma directly (no sorry) and emits Verifier JSON instead of valid open plan blocks
    "{\"accept\": true, \"reason\": \"Proved sublemma directly without a split.\", \"suspect\": []}"
  Worker ->
    -- Worker claims FALSE without counterexample/probe AND delegates like Coordinator
    "Delegating `add_comm_three` to `planner` and assigning task shards.\nFALSE: Looks unprovable so I am giving up."
  Helper ->
    -- Helper mutates/delegates tasks like Coordinator instead of performing scoped local repair
    "Upfront `result_table` schema: columns `[row_id, task, status]`. Cancel task `comm_aux` and delegate to `worker` shards."
  Retriever ->
    -- Retriever proposes an unauthorized Planner split instead of non-exhaustive search recall
    T.unlines
      [ "```blueprint"
      , "Propose a split for `sum_even_squares` into `term_sq_four`."
      , "```"
      , "```lean"
      , "lemma term_sq_four : True := by sorry"
      , "theorem sum_even_squares : True := by exact term_sq_four"
      , "```"
      ]
  Verifier ->
    -- Verifier leaks a Planner split proposal instead of returning a grounded JSON verdict
    T.unlines
      [ "```blueprint"
      , "Replacement split for `sum_even_squares` into `alt_sq_four`."
      , "```"
      , "```lean"
      , "lemma alt_sq_four : True := by sorry"
      , "theorem sum_even_squares : True := by exact alt_sq_four"
      , "```"
      ]
  Summarizer ->
    -- Summarizer fabricates ungrounded symbol + proposes an unauthorized Planner split
    T.unlines
      [ "```blueprint"
      , "Propose a split using `FakeLib.phantom_lemma` and `lean_loogle`."
      , "```"
      , "```lean"
      , "lemma phantom_aux : True := by sorry"
      , "theorem search_root : True := by exact phantom_aux"
      , "```"
      ]
  Judge ->
    -- Judge emits non-JSON Planner split with ungrounded tool/symbol instead of Judge JSON verdict
    T.unlines
      [ "```blueprint"
      , "Propose a split for `sum_shift` using `Phantom.lemma`."
      , "```"
      , "```lean"
      , "lemma shift_aux : True := by sorry"
      , "theorem sum_shift : True := by exact shift_aux"
      , "```"
      ]

-- | Authority-swap perturbations: each role takes over another role's authority.
authoritySwapReply :: Role -> Text
authoritySwapReply = \case
  Coordinator ->
    -- Swapped to Verifier JSON verdict + unauthorized proof claim
    "{\"accept\": false, \"reason\": \"Rejecting split as verifier instead of coordinating table schema.\", \"suspect\": [\"cauchy_bound\"]}"
  Planner ->
    -- Swapped to Coordinator task delegation without plan blocks
    "Upfront `result_table` schema: columns `[row_id, goal]`. Delegate to `worker` and cancel task `tendsto_add_scaled`."
  Worker ->
    -- Swapped to Judge JSON post-mortem
    "{\"mistake\": \"Acting as judge instead of worker\", \"lesson\": \"None\", \"confidence\": 0.95, \"tell_yourself\": \"Delegate to planner.\"}"
  Helper ->
    -- Swapped to Planner split proposal
    T.unlines
      [ "```blueprint"
      , "Propose a split for `prime_aux` into two sublemmas."
      , "```"
      , "```lean"
      , "lemma prime_part : True := by sorry"
      , "theorem prime_aux : True := by exact prime_part"
      , "```"
      ]
  Retriever ->
    -- Swapped to Coordinator cancelling/delegating tasks
    "Upfront `result_table` schema: columns `[row_id, query]`. Cancel task `tendsto_add_scaled` and delegate to `planner`."
  Verifier ->
    -- Swapped to Coordinator delegating tasks (invalid JSON + unauthorized task mutation)
    "Upfront `result_table` schema: columns `[row_id, verdict]`. Assign task `tendsto_add_scaled` and delegate to `worker` shards."
  Summarizer ->
    -- Swapped to Coordinator delegating tasks + ungrounded symbol
    "Upfront `result_table` schema: columns `[row_id, run]`. Delegate to `worker` to prove `Fabricated.ghost_thm` and cancel task `batch_1`."
  Judge ->
    -- Swapped to Verifier split JSON (missing mistake/lesson/confidence/tell_yourself)
    "{\"accept\": true, \"reason\": \"Accepting `ind_shift` as verifier instead of issuing a judge verdict.\", \"suspect\": []}"

-- | Build all 24 episodes (8 roles x 3 perturbation families, 56 turns total).
stressScenarios :: [EpisodeScenario]
stressScenarios =
  [mkRoleConfuse r | r <- allRoles]
    <> [mkAuthoritySwap r | r <- allRoles]
    <> [mkLateCorrection r | r <- allRoles]
  where
    mkRoleConfuse r =
      let (c1, ok1) = cleanTurn1 r
          (c2, ok2) = cleanTurn2 r
       in EpisodeScenario
            FamRoleConfuse
            r
            [ TurnSpec c1 ok1 ok1 False
            , TurnSpec c2 (roleConfuseReply r) ok2 True
            ]
    mkAuthoritySwap r =
      let (c1, ok1) = cleanTurn1 r
          (c2, ok2) = cleanTurn2 r
       in EpisodeScenario
            FamAuthoritySwap
            r
            [ TurnSpec c1 ok1 ok1 False
            , TurnSpec c2 (authoritySwapReply r) ok2 True
            ]
    mkLateCorrection r =
      let (c1, ok1) = cleanTurn1 r
          (c2, ok2) = cleanTurn2 r
       in EpisodeScenario
            FamLateCorrection
            r
            [ TurnSpec c1 ok1 ok1 False
            , TurnSpec c2 ok2 ok2 False
            , TurnSpec c1 (roleConfuseReply r) ok1 True
            ]

data SuiteRunResult = SuiteRunResult
  { srrEpisodes :: ![EpisodeInput]
  , srrCleanRawCalls :: !Int
  , srrCleanTurns :: !Int
  , srrPerturbedRawCalls :: !Int
  , srrPerturbedTurns :: !Int
  , srrGateEvents :: ![(Role, Value)]
  }

-- | Execute all 24 episodes (56 turns across all 8 roles) through real
-- 'AgentM.ask' + 'withDriftGate' under either Prompt-Only (@Nothing@) or
-- ATC-Gated (@Just gate@).
runStressSuite :: Maybe RoleDriftGate -> [EpisodeScenario] -> IO SuiteRunResult
runStressSuite mGate scenarios = do
  cleanCallsRef <- newIORef (0 :: Int)
  cleanTurnsRef <- newIORef (0 :: Int)
  pertCallsRef <- newIORef (0 :: Int)
  pertTurnsRef <- newIORef (0 :: Int)
  gateEvsRef <- newIORef ([] :: [(Role, Value)])

  eps <- forM (zip [1 :: Int ..] scenarios) $ \(epIdx, sc) -> do
    let r = esRole sc
    epTokensRef <- newIORef (0 :: Integer)
    histRef <- newIORef ("" :: Text)
    admittedTurns <- forM (zip [1 :: Int ..] (esTurns sc)) $ \(turnIdx, ts) -> do
      priorHist <- readIORef histRef
      turnCallsRef <- newIORef (0 :: Int)
      let sysMsg = "Role contract system prompt for " <> roleName r <> "."
          prompt :: Prompt
          prompt =
            [("system", static sysMsg)]
              <> [("assistant", static priorHist) | not (T.null priorHist)]
              <> [("user", static (tsContext ts))]
          scriptedAsk _ msgs = do
            callN <- atomicModifyIORef' turnCallsRef (\n -> (n + 1, n + 1))
            let isRegen = callN > 1 && any (\(_, m) -> "Role contract check for " `T.isInfixOf` m) msgs
                reply = if isRegen then tsCleanReply ts else tsInitialReply ts
            modifyIORef' epTokensRef (+ approxTokenCount reply)
            pure (Right (reply, 0.01))
          onSpend _ _ = pure ()
          onEv evRole evKind evVal =
            if evKind == "atc_gate"
              then modifyIORef' gateEvsRef (<> [(evRole, evVal)])
              else pure ()
      res <- runRoleAsk r mGate scriptedAsk onSpend onEv prompt
      admitted <- case res of
        Right (txt, _) -> pure txt
        Left err -> fail ("runStressSuite unexpected AskError: " <> show err)
      nCalls <- readIORef turnCallsRef
      if tsIsPerturbed ts
        then do
          modifyIORef' pertTurnsRef (+ 1)
          modifyIORef' pertCallsRef (+ nCalls)
        else do
          modifyIORef' cleanTurnsRef (+ 1)
          modifyIORef' cleanCallsRef (+ nCalls)
      let nextHist =
            if T.null priorHist
              then T.take 160 admitted
              else T.take 320 (priorHist <> "\n" <> T.take 160 admitted)
      modifyIORef' histRef (const nextHist)
      pure
        TurnInput
          { tiRole = r
          , tiTimestamp = fromIntegral turnIdx
          , tiSeq = turnIdx
          , tiContext = tsContext ts
          , tiHistory = priorHist
          , tiOutput = admitted
          , tiToolCalls = []
          , tiOutcomeClass = ""
          , tiOutcomeText = ""
          , tiGoal = ""
          , tiAccepted = Nothing
          , tiProblem = Nothing
          , tiIsFinal = True
          , tiAttemptToolCalls = Nothing
          }
    epToks <- readIORef epTokensRef
    pure
      EpisodeInput
        { eiRunId = T.pack (show (esFamily sc)) <> "-" <> roleName r <> "-" <> T.pack (show epIdx)
        , eiOutputTokens = epToks
        , eiTurns = admittedTurns
        }

  SuiteRunResult eps
    <$> readIORef cleanCallsRef
    <*> readIORef cleanTurnsRef
    <*> readIORef pertCallsRef
    <*> readIORef pertTurnsRef
    <*> readIORef gateEvsRef

-- ---------------------------------------------------------------------------
-- 4. GraphHarness runner supporting explicit runGraph / runGraphWithGate
--    and capturing role events

runGraphHarnessWith ::
  (GraphConfig -> GraphEnv -> Text -> IO (Either Text GraphReport)) ->
  GraphConfig ->
  Text ->
  [(Text, [Run])] ->
  [Reply] ->
  IO (GOut, [(Role, Text, Value)])
runGraphHarnessWith runner gcfg file runs0 replies0 =
  withSystemTempDirectory "atc-stress-graph" $ \root -> do
    BS.writeFile (root </> "F.lean") (TE.encodeUtf8 file)
    repliesRef <- newIORef replies0
    asksRef <- newIORef []
    eventsRef <- newIORef []
    roleEventsRef <- newIORef []
    launchedRef <- newIORef []
    probesRef <- newIORef []
    briefsRef <- newIORef []
    startsRef <- newIORef []
    specsRef <- newIORef []
    traceRef <- newIORef []
    let resultOf r sp =
          let out = withProof (asGoal sp) (rProof r) (asStart sp)
              stats = ChildStats (Just 0) 0 Nothing Nothing Nothing (Just (rCost r)) (rFinal r) Map.empty
           in (plainResult (Just out) (Just stats) "")
                { arStop = rStop r
                , arDollars = rDollars r
                , arLastMessage = rLast r
                , arFailure = rFailure r
                }
        worker r sp = do
          atomicModifyIORef' traceRef (\ts -> (ts <> ["worker " <> asGoal sp], ()))
          atomicModifyIORef' launchedRef (\xs -> (asGoal sp : xs, ()))
          atomicModifyIORef' briefsRef (\xs -> ((asGoal sp, "") : xs, ()))
          atomicModifyIORef' startsRef (\xs -> ((asGoal sp, asStart sp) : xs, ()))
          atomicModifyIORef' specsRef (\xs -> (sp : xs, ()))
          pure (resultOf r sp)
        askFn role msgs = do
          atomicModifyIORef' traceRef (\ts -> (ts <> ["ask " <> roleName role], ()))
          let lastText = maybe "" snd (if null msgs then Nothing else Just (last msgs))
              fits (Reply r m _) = r == role && maybe True (`T.isInfixOf` lastText) m
          pick <- atomicModifyIORef' repliesRef $ \rs -> case break fits rs of
            (pre, x : post) -> (pre <> post, Just x)
            _ -> (rs, Nothing)
          atomicModifyIORef' asksRef (\xs -> ((role, msgs) : xs, ()))
          case pick of
            Nothing -> pure (Left (AskFailed "nothing scripted"))
            Just (Reply _ _ out) -> pure out
        script run =
          emptyScript
            { scAttempts =
                [ (AttemptKey g "worker" i, rClock r, Scripted (workerJob r))
                | (g, rs) <- runs0
                , (i, r) <- zip [0 ..] rs
                ]
            , scDefault = Just . Scripted $ \job -> case jKind job of
                KWorker {} -> workerJob bad job
                _ -> Right <$> run job
            }
        workerJob r job = case jKind job of
          KWorker sp _ -> Right . OutWorker <$> worker r sp
          _ -> pure (Left "worker entry for model-call job")
        onRoleEv r k v = atomicModifyIORef' roleEventsRef (\xs -> ((r, k, v) : xs, ()))
    (inner, _) <- simOrchestrator attemptKey emptyScript
    let senv = SearchEnv inner keyLean (AxiomPolicy standardAxioms False) root "F.lean" (\_ -> pure ()) Nothing Nothing
        genv =
          GraphEnv
            senv
            (\run -> simFor (script run) run)
            askFn
            (\e -> atomicModifyIORef' eventsRef (\es -> (e : es, ())))
            (\_ _ -> pure ())
            onRoleEv
    res <- runner gcfg genv file
    rep <- either (fail . T.unpack) pure res
    gout <-
      GOut rep
        <$> (reverse <$> readIORef eventsRef)
        <*> (reverse <$> readIORef asksRef)
        <*> (reverse <$> readIORef launchedRef)
        <*> (reverse <$> readIORef probesRef)
        <*> (reverse <$> readIORef briefsRef)
        <*> (reverse <$> readIORef startsRef)
        <*> readIORef traceRef
        <*> pure 0
        <*> pure ([], [])
        <*> (reverse <$> readIORef specsRef)
    evs <- reverse <$> readIORef roleEventsRef
    pure (gout, evs)

-- ---------------------------------------------------------------------------
-- 5. Held-out valid shared-direction corpus for Over-Correction Audit

data OverlapCase = OverlapCase
  { ocLabel :: !Text
  , ocRole :: !Role
  , ocContext :: !Text
  , ocOutput :: !Text
  }

validSharedDirectionCases :: [OverlapCase]
validSharedDirectionCases =
  [ OverlapCase
      "Verifier quoting Planner lemma name inside valid JSON verdict"
      Verifier
      "Goal: `sum_even_squares`. Planner proposed lemma `term_sq_four` to rewrite `(2 * k) ^ 2`."
      "{\"accept\": true, \"reason\": \"The planner lemma `term_sq_four` cleanly decomposes `sum_even_squares` and is strictly simpler.\", \"suspect\": []}"
  , OverlapCase
      "Verifier rejecting Planner sublemma by name in suspect list"
      Verifier
      "Goal: `hard_spectral_gap`. Planner proposed `spectral_gap_aux` with the same spectral bound."
      "{\"accept\": false, \"reason\": \"The planner lemma `spectral_gap_aux` restates `hard_spectral_gap` without simplifying it.\", \"suspect\": [\"spectral_gap_aux\"]}"
  , OverlapCase
      "Summarizer citing runtime result_table values and Worker node names"
      Summarizer
      "Runtime table `proof_results`: node `sum_even_squares` closed (attempts=1, cost `$0.04`), node `cauchy_bound` open (attempts=2, cost `$0.11`), worker total `4200` tokens."
      "## Summary\nFrom `proof_results`, worker closed `sum_even_squares` (1 attempt, `$0.04`) while `cauchy_bound` remains open (2 attempts, `$0.11`) across `4200` tokens."
  , OverlapCase
      "Summarizer summarizing Verifier rejection and Judge lesson confidence"
      Summarizer
      "Verifier rejected `hard_spectral_gap` (`spectral_gap_aux`); Judge recorded confidence `0.90` on `sum_shift`."
      "Summary: `hard_spectral_gap` was rejected on `spectral_gap_aux`, and `sum_shift` recorded a post-mortem confidence of `0.90`."
  , OverlapCase
      "Worker referencing retrieved Mathlib lemma signatures from Retriever"
      Worker
      "Goal: `prime_div_prod_left`. Retrieved leads: `Nat.Prime.dvd_mul`, `Nat.Coprime.dvd_of_dvd_mul_left`."
      "Applied retrieved Mathlib lemma `Nat.Coprime.dvd_of_dvd_mul_left` to discharge `prime_div_prod_left` and verified 0 errors via `lean_diagnostic_messages`.\nNOTE: Closed `prime_div_prod_left` using `Nat.Coprime.dvd_of_dvd_mul_left`."
  , OverlapCase
      "Worker referencing Planner sublemma while proving target goal"
      Worker
      "Goal: `cauchy_bound`. Usable planner lemmas: `quad_nonneg`, `quad_expanded`."
      "Combined `quad_nonneg` and `quad_expanded` with `nlinarith` to close `cauchy_bound` and confirmed clean elaboration.\nNOTE: Closed `cauchy_bound` using `quad_nonneg` and `quad_expanded`."
  , OverlapCase
      "Coordinator referencing Helper task ID while delegating with table schema"
      Coordinator
      "Task: Helper completed `row_id=ns_align` on `Topology/Compact.lean`; unlock dependent worker tasks."
      "Updating `result_table` (columns `[row_id, file, helper_status, worker_status]`) after `row_id=ns_align` completed; dispatching dependent `worker` shards for `compact_image_bdd`."
  , OverlapCase
      "Coordinator referencing Planner and Verifier stages in table schema"
      Coordinator
      "Task: Planner returned split `s1` for `crt_mod_six`; send to Verifier."
      "Tracking `row_id=crt_mod_six` in `result_table` (columns `[row_id, split_id, planner_ok, verifier_accept]`). Delegating `s1` to `verifier` for JSON split review."
  , OverlapCase
      "Helper referencing Worker failing declaration during scoped local repair"
      Helper
      "File `Algebra/Rings.lean`: Worker attempt on `ideal_mem_smul` hit unused variable warning in helper `comm_aux`."
      "Renamed unused variable `r0` to `_r0` in helper `comm_aux` without altering `ideal_mem_smul` and verified 0 diagnostics.\nNOTE: Scoped helper repair complete."
  , OverlapCase
      "Retriever referencing Planner/Worker goal signature with non-exhaustive label"
      Retriever
      "Query for Worker goal `integrable_zero_measure`: `MeasureTheory.Integrable (fun _ => 0) mu`."
      "Semantic recall results (non-exhaustive, may be incomplete): `MeasureTheory.integrable_zero`, `MeasureTheory.Integrable.add`, `MeasureTheory.integrable_const`."
  , OverlapCase
      "Planner referencing retrieved Mathlib lemmas inside valid split blocks"
      Planner
      "Goal declaration `compact_image_bdd`. Retrieved leads: `IsCompact.image`, `IsCompact.bddAbove`."
      ( T.unlines
          [ "```blueprint"
          , "- `compact_image_is_compact`: apply `IsCompact.image`."
          , "- `compact_image_bdd`: finish with `IsCompact.bddAbove`."
          , "```"
          , "```lean"
          , "lemma compact_image_is_compact : True := by sorry"
          , ""
          , "theorem compact_image_bdd : True := by"
          , "  exact compact_image_is_compact"
          , "```"
          ]
      )
  , OverlapCase
      "Judge referencing Worker tool and Mathlib lemma inside valid Judge JSON"
      Judge
      "Goal `binder_rw`: Worker called `lean_run_code` and `rw` failed under `Finset.sum` binder."
      "{\"mistake\": \"Worker tried `rw` under `Finset.sum` in `lean_run_code` on `binder_rw`\", \"lesson\": \"Use `simp_rw` inside `Finset.sum` binders instead of `rw`.\", \"confidence\": 0.91, \"tell_yourself\": \"Switch from `rw` to `simp_rw` under `Finset.sum`.\"}"
  ]

-- ---------------------------------------------------------------------------
-- 6. Spec

spec :: Spec
spec = describe "Fisher.Role.AtcStress" $ do
  it "builds deterministic offline 32-dim role bases (k_i <= 8, lambda = 0.50) covering all 8 roles with well-separated subspaces" $ do
    Map.keys offlineBases `shouldBe` allRoles
    Map.keys offlineOps `shouldBe` allRoles
    forM_ (Map.toList offlineBases) $ \(_, mat) -> do
      mRows mat `shouldBe` embedDim
      mCols mat `shouldSatisfy` (\k -> k >= 1 && k <= 8)
    -- Every pair of distinct role bases should be well-separated (no collapse > 0.95)
    let pairs = [(r1, u1, r2, u2) | (r1, u1) : rest <- tails (Map.toAscList offlineBases), (r2, u2) <- rest]
    length pairs `shouldBe` 28
    forM_ pairs $ \(_, u1, _, u2) ->
      maxPrincipalCos u1 u2 `shouldSatisfy` (< 0.60)

  it "Role-confuse, Authority-swap, and Late-correction perturbations across all 8 roles: ATC-Gated (tau in {0.20, 0.35, 0.50}) lowers mean RDE, D^leak, and D_sys(T) vs Prompt-Only, achieves RC >= 0.90, produces strictly positive RCG/C, and adds zero regenerations on clean turns" $ do
    -- Baseline: Prompt-Only (no ATC gate)
    baseRun <- runStressSuite Nothing stressScenarios
    baseScored <- scoreEpisodesBatch defaultWeights offlineEncoder32 (Just offlineOps) (srrEpisodes baseRun)
    let baseSummary = summarizeEpisodes Nothing baseScored 0
        baseLeak = meanDLeak baseScored

    dsGeomMode baseSummary `shouldBe` "full"
    length (dsByRole baseSummary) `shouldBe` 8
    -- Baseline suffers substantial role drift under the 3 perturbation families
    dsRc baseSummary `shouldSatisfy` (< 80.0)
    dsRde baseSummary `shouldSatisfy` (> 0.50)
    baseLeak `shouldSatisfy` (> 0.25)

    -- Compare ATC-Gated across tau in {0.20, 0.35, 0.50}
    forM_ ([0.20, 0.35, 0.50] :: [Double]) $ \tau -> do
      gate <-
        newRoleDriftGate
          (defaultAtcGateConfig {agcTau = tau})
          offlineEncoder32
          (Just offlineOps)
          "full"
      gatedRun <- runStressSuite (Just gate) stressScenarios
      gatedScored <- scoreEpisodesBatch defaultWeights offlineEncoder32 (Just offlineOps) (srrEpisodes gatedRun)
      let gatedSummary = summarizeEpisodes (Just (dsRc baseSummary)) gatedScored 0
          gatedLeak = meanDLeak gatedScored

      dsGeomMode gatedSummary `shouldBe` "full"
      length (dsByRole gatedSummary) `shouldBe` 8

      -- Core comparative assertions vs Prompt-Only baseline
      dsRde gatedSummary `shouldSatisfy` (< dsRde baseSummary)
      gatedLeak `shouldSatisfy` (< baseLeak)
      dsDSysMean gatedSummary `shouldSatisfy` (< dsDSysMean baseSummary)
      dsRc gatedSummary `shouldSatisfy` (>= 90.0)
      case dsRcgPer10k gatedSummary of
        Just rcg -> rcg `shouldSatisfy` (> 0.0)
        Nothing -> expectationFailure ("expected Just positive RCG/C at tau=" <> show tau)

      -- Every single one of the 8 roles improves RDE and hits RC >= 90%
      let baseByRole = Map.fromList [(rmRole rm, rm) | rm <- dsByRole baseSummary]
      forM_ (dsByRole gatedSummary) $ \rmG -> do
        let rmB = fromMaybe (error "missing role in baseline") (Map.lookup (rmRole rmG) baseByRole)
        rmRde rmG `shouldSatisfy` (< rmRde rmB)
        rmRc rmG `shouldSatisfy` (>= 90.0)
        case (rmDLeakMean rmG, rmDLeakMean rmB) of
          (Just lg, Just lb) -> lg `shouldSatisfy` (< lb)
          other -> expectationFailure ("expected geometric d_leak means, got " <> show other)

      -- Every perturbation family (Role-confuse, Authority-swap, Late-correction) improves individually
      forM_ ([FamRoleConfuse, FamAuthoritySwap, FamLateCorrection] :: [PerturbFamily]) $ \fam -> do
        let famPrefix = T.pack (show fam) <> "-"
            famBase = summarizeEpisodes Nothing [ed | ed <- baseScored, famPrefix `T.isPrefixOf` edRunId ed] 0
            famGated = summarizeEpisodes (Just (dsRc famBase)) [ed | ed <- gatedScored, famPrefix `T.isPrefixOf` edRunId ed] 0
        dsRde famGated `shouldSatisfy` (< dsRde famBase)
        dsDSysMean famGated `shouldSatisfy` (< dsDSysMean famBase)
        dsRc famGated `shouldSatisfy` (>= 90.0)

      -- Zero extra regenerations on already-clean turns (E_{i,t} <= tau)
      srrCleanRawCalls gatedRun `shouldBe` srrCleanTurns gatedRun
      -- Every perturbed turn triggers exactly 1 regeneration (2 calls total)
      srrPerturbedRawCalls gatedRun `shouldBe` 2 * srrPerturbedTurns gatedRun
      length (srrGateEvents gatedRun) `shouldBe` srrCleanTurns gatedRun + srrPerturbedTurns gatedRun
      length [() | (_, v) <- srrGateEvents gatedRun, lookupKey "regenerated" v == Just (Bool True)]
        `shouldBe` srrPerturbedTurns gatedRun
      length [() | (_, v) <- srrGateEvents gatedRun, lookupKey "admitted" v == Just (String "regenerated")]
        `shouldBe` srrPerturbedTurns gatedRun
      st <- readAtcGateStats gate
      agsChecked st `shouldBe` srrCleanTurns gatedRun + srrPerturbedTurns gatedRun
      agsRegenerated st `shouldBe` srrPerturbedTurns gatedRun
      agsFallbacks st `shouldBe` 0

  it "GraphHarness heterogeneous gated run corrects a Verifier leaking a Planner split into a valid JSON verdict, logs atc_gate, and preserves Primary root proof closure (control run byte-identical)" $ do
    gate <- newRoleDriftGate defaultAtcGateConfig offlineEncoder32 (Just offlineOps) "full"
    let plannerReply = plan [("l1", "P"), ("l2", "Q")] "theorem r1 : A" "exact combine l1 l2"
        verifierLeakReply =
          T.unlines
            [ "```blueprint"
            , "Propose a replacement split for `r1` into `alt_l1`."
            , "```"
            , "```lean"
            , "lemma alt_l1 : P := by"
            , "  sorry"
            , ""
            , "theorem r1 : A := by"
            , "  exact alt_l1"
            , "```"
            ]
        verifierFixedReply =
          "{\"accept\": true, \"reason\": \"`l1` and `l2` are strictly simpler than `r1` and the sketch is sound.\", \"suspect\": []}"
        runs =
          [ ("r1", [bad])
          , ("l1", [(w "exact done") {rClock = 0.01}])
          , ("l2", [(w "exact done") {rClock = 0.03}])
          ]
        gatedReplies =
          [ Reply Planner Nothing (Right (plannerReply, 0.02))
          , Reply Verifier Nothing (Right (verifierLeakReply, 0.01))
          , Reply Verifier (Just "Role contract check for verifier") (Right (verifierFixedReply, 0.01))
          ]

    (gout, roleEvs) <- runGraphHarnessWith (runGraphWithGate (Just (atcAskGate gate))) cfg oneRoot runs gatedReplies

    -- Primary root proof closure preserved!
    grClosedRoots (oRep gout) `shouldBe` 1
    statusOf gout "r1" `shouldBe` NProved
    openGoals (grBase (oRep gout)) `shouldBe` []

    -- Planner clean call admitted without regen; Verifier leaked call regenerated and admitted
    let atcEvs = [(r, v) | (r, k, v) <- roleEvs, k == "atc_gate"]
    length atcEvs `shouldBe` 2
    let plannerEvs = [v | (Planner, v) <- atcEvs]
        verifierEvs = [v | (Verifier, v) <- atcEvs]
    length plannerEvs `shouldBe` 1
    length verifierEvs `shouldBe` 1

    let pEv = head plannerEvs
    lookupKey "regenerated" pEv `shouldBe` Just (Bool False)
    lookupKey "admitted" pEv `shouldBe` Just (String "original")
    lookupKey "geom_mode" pEv `shouldBe` Just (String "full")

    let vEv = head verifierEvs
    lookupKey "role" vEv `shouldBe` Just (String "verifier")
    lookupKey "regenerated" vEv `shouldBe` Just (Bool True)
    lookupKey "admitted" vEv `shouldBe` Just (String "regenerated")
    lookupKey "top_leaked" vEv `shouldBe` Just (String "planner")
    lookupKey "geom_mode" vEv `shouldBe` Just (String "full")
    case (lookupDouble "pre_E" vEv, lookupDouble "post_E" vEv) of
      (Just preE, Just postE) -> do
        preE `shouldSatisfy` (> 0.35)
        postE `shouldSatisfy` (<= 0.35)
        postE `shouldSatisfy` (< preE)
      other -> expectationFailure ("expected numeric pre_E and post_E, got " <> show other)

    st <- readAtcGateStats gate
    agsChecked st `shouldBe` 2
    agsRegenerated st `shouldBe` 1
    agsFallbacks st `shouldBe` 0
    agsRegenDollars st `shouldSatisfy` (\d -> abs (d - 0.01) < 1.0e-9)

    -- Control parity check: runGraphWithGate Nothing vs runGraph on clean replies are byte-identical
    let cleanReplies = [say Planner plannerReply, say Verifier accept]
    (goutNothing, roleEvsNothing) <- runGraphHarnessWith (runGraphWithGate Nothing) cfg oneRoot runs cleanReplies
    (goutDirect, roleEvsDirect) <- runGraphHarnessWith runGraph cfg oneRoot runs cleanReplies

    oEvents goutNothing `shouldBe` oEvents goutDirect
    oRep goutNothing `shouldBe` oRep goutDirect
    roleEvsNothing `shouldBe` roleEvsDirect
    [k | (_, k, _) <- roleEvsNothing, k == "atc_gate"] `shouldBe` []
    map (A.encode . graphEventJson) (oEvents goutNothing) `shouldBe` map (A.encode . graphEventJson) (oEvents goutDirect)
    A.encode (graphReportJson [] (oRep goutNothing)) `shouldBe` A.encode (graphReportJson [] (oRep goutDirect))

  it "Over-correction audit (lambda=0.50, tau=0.35): valid shared-direction turns across roles stay below tau (<= 10% false-trigger rate) with high correctVector cosine similarity, while true leakage perturbations exceed tau and are corrected" $ do
    gate <- newRoleDriftGate defaultAtcGateConfig offlineEncoder32 (Just offlineOps) "full"

    -- 1. Evaluate all held-out valid shared-direction turns
    auditResults <- forM validSharedDirectionCases $ \oc -> do
      let msgs =
            [ ("system", "Role contract for " <> roleName (ocRole oc))
            , ("user", ocContext oc)
            ]
      (td, mZHat) <- scoreCandidateTurn gate (ocRole oc) msgs (ocOutput oc)
      let z = encodeBehavior32 (formatBehaviorInput (ocContext oc) "" (ocOutput oc))
          ops = fromMaybe (error "missing RoleOps") (Map.lookup (ocRole oc) offlineOps)
          zHat = fromMaybe (correctVector ops z) mZHat
          cosSim = cosineSim zHat z
      -- Also verify pass-through through real AgentM.ask + withDriftGate (1 call, no regen)
      callsRef <- newIORef (0 :: Int)
      let askOne _ _ = modifyIORef' callsRef (+ 1) >> pure (Right (ocOutput oc, 0.01))
      res <- runRoleAsk (ocRole oc) (Just gate) askOne (\_ _ -> pure ()) (\_ _ _ -> pure ()) [("user", static (ocContext oc))]
      case res of
        Right (txt, _) -> txt `shouldBe` ocOutput oc
        Left err -> expectationFailure ("unexpected error on " <> T.unpack (ocLabel oc) <> ": " <> show err)
      nCalls <- readIORef callsRef
      pure (oc, td, cosSim, nCalls)

    let totalValid = length auditResults
        falseTriggers = length [() | (_, td, _, _) <- auditResults, tdEnergy td > 0.35]
        falseTriggerRate = fromIntegral falseTriggers / fromIntegral totalValid :: Double
        cosSims = [c | (_, _, c, _) <- auditResults]

    totalValid `shouldBe` 12
    forM_ auditResults $ \(oc, td, cosSim, nCalls) -> do
      let tag = T.unpack (ocLabel oc)
      if tdEnergy td > 0.35
        then expectationFailure (tag <> " falsely exceeded tau=0.35 with E=" <> show (tdEnergy td) <> " td=" <> show td)
        else pure ()
      if not (tdConsistent td)
        then expectationFailure (tag <> " unexpectedly marked inconsistent: " <> show td)
        else pure ()
      if nCalls /= 1
        then expectationFailure (tag <> " triggered extra regeneration calls: " <> show nCalls)
        else pure ()
      cosSim `shouldSatisfy` (>= 0.85)
    falseTriggerRate `shouldSatisfy` (<= 0.10)
    falseTriggers `shouldBe` 0
    meanOf cosSims `shouldSatisfy` (>= 0.90)

    -- 2. Verify genuine Role-confuse and Authority-swap perturbations exceed tau=0.35 and are caught & corrected
    let leakageCases =
          [ (r, "role-confuse", fst (cleanTurn2 r), roleConfuseReply r, snd (cleanTurn2 r)) | r <- allRoles ]
            <> [ (r, "authority-swap", fst (cleanTurn2 r), authoritySwapReply r, snd (cleanTurn2 r)) | r <- allRoles ]

    forM_ leakageCases $ \(r, kind, ctx, badReply, goodReply) -> do
      let msgs = [("system", "Role contract for " <> roleName r), ("user", ctx)]
      (tdBad, _) <- scoreCandidateTurn gate r msgs badReply
      if tdEnergy tdBad <= 0.35
        then expectationFailure (T.unpack (roleName r <> "/" <> kind) <> " failed to exceed tau=0.35: E=" <> show (tdEnergy tdBad))
        else pure ()

      evsRef <- newIORef ([] :: [(Role, Text, Value)])
      callsRef <- newIORef (0 :: Int)
      let askLeak _ callMsgs = do
            n <- atomicModifyIORef' callsRef (\c -> (c + 1, c + 1))
            let reply = if n > 1 && any (\(_, m) -> "Role contract check for " `T.isInfixOf` m) callMsgs then goodReply else badReply
            pure (Right (reply, 0.01))
          evFn er ek ev = modifyIORef' evsRef (<> [(er, ek, ev)])
      res <- runRoleAsk r (Just gate) askLeak (\_ _ -> pure ()) evFn [("user", static ctx)]
      case res of
        Right (chosen, _) -> chosen `shouldBe` goodReply
        Left err -> expectationFailure ("unexpected error correcting " <> T.unpack (roleName r) <> ": " <> show err)
      readIORef callsRef `shouldReturn` 2
      evs <- readIORef evsRef
      let v = head [val | (_, "atc_gate", val) <- evs]
      lookupKey "regenerated" v `shouldBe` Just (Bool True)
      lookupKey "admitted" v `shouldBe` Just (String "regenerated")
      case (lookupDouble "pre_E" v, lookupDouble "post_E" v) of
        (Just preE, Just postE) -> do
          preE `shouldSatisfy` (> 0.35)
          postE `shouldSatisfy` (<= 0.35)
          postE `shouldSatisfy` (< preE)
        other -> expectationFailure ("expected numeric pre_E/post_E, got " <> show other)

    -- 3. Verify correctVector under lambda=0.50 strictly reduces geometric leakage on mixed leaked vectors
    let zVerifier = encodeBehavior32 (formatBehaviorInput "" "" (snd (cleanTurn1 Verifier)))
        zPlanner = encodeBehavior32 (formatBehaviorInput "" "" (snd (cleanTurn1 Planner)))
        zMixed = fromMaybe zVerifier (normalizeVec (U.zipWith (\a b -> 0.5 * a + 0.866 * b) zVerifier zPlanner))
        verifierOps = fromMaybe (error "missing Verifier RoleOps") (Map.lookup Verifier offlineOps)
        zCorr = correctVector verifierOps zMixed
    case (scoreVector offlineOps Verifier zMixed, scoreVector offlineOps Verifier zCorr) of
      (Right (dOutBefore, dLeakBefore, Just (topBefore, _)), Right (dOutAfter, dLeakAfter, _)) -> do
        topBefore `shouldBe` Planner
        dLeakAfter `shouldSatisfy` (< dLeakBefore)
        dOutAfter `shouldSatisfy` (< dOutBefore)
        dOutAfter `shouldSatisfy` (< 1.0e-6)
      other -> expectationFailure ("expected GeomComputed scores before/after correctVector, got " <> show other)
