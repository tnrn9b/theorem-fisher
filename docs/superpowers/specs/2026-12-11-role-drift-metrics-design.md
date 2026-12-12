# Phase 0: Expanded Role Taxonomy and Full 4-Term ATC Role-Drift Metrics

Date: 11 Dec 2026. Status: draft (for Tom's review). Size: Project (full design).

This spec covers **Phase 0** of the Fisher improvement roadmap: expanding Fisher's compile-time role system from 4 roles to 8 (adding the tasking and specialist roles needed in Phase 1+), implementing the full 4-term ATC Role-Drift Energy ($E_{i,t}$) with pure-Haskell factored subspace projection math and a pluggable HTTP embedding client, and adding offline drift evaluation over `runs.db` so Phases 1–4 are scoped and gated by hard numbers.

---

## 1. Intent and Why

Fisher currently enforces two structural invariants on roles ([docs/roles.md](../../roles.md)): `CanCheck` controls who may run the Lean kernel checker, and `Promptable` controls whose replies may enter prompts. Meanwhile, `fisher learn stats` ([Fisher.Learn.Stats](../../../fisher-search/src/Fisher/Learn/Stats.hs)) measures only binary outcomes (close rate, dollars/close, closes/hour), and [Fisher.Learn.Mistakes](../../../fisher-search/src/Fisher/Learn/Mistakes.hs) mines Lean-specific failure rules post-hoc.

Neither tells us whether an agent stayed inside its assigned functional contract turn-by-turn—or whether a harness change improves role stability per token spent. Adopting the **ATC Role-Drift Framework** (Maliha et al., EMNLP 2026) gives Fisher:

1. **A continuous, turn-level agent performance metric** ($\text{RDE}$, $\text{RC}$, cumulative $D_i(T)$ / $D_{\text{sys}}(T)$, and cost-normalized gain $\text{RCG/C}$) separating *role compliance* from *binary proof closure*.
2. **A quantitative baseline scorecard** across existing `runs.db` traces and heterogeneous backends/models before we build Phase 1's Tasking DAG, Phase 2's gated online ATC control, Phase 3's deferred tools / spill store, or Phase 4's two-stage local-model tool calling.
3. **The expanded 8-role compile-time taxonomy** (with sealed tasking capabilities `CanTask` and `CanProposeIdea`) so Phase 1 builds directly on stable role types and contracts without a second type migration.

---

## 2. Goals, Non-Goals, and Anti-Goals

### Goals
- Expand `Fisher.Role.Role` to 8 roles (`Worker`, `Planner`, `Verifier`, `Judge`, `Coordinator`, `Helper`, `Retriever`, `Summarizer`) with sealed compile-time capabilities (`Promptable`, `CanCheck`, `CanTask`, `CanProposeIdea`) and negative compile checks in `tools/test/typecheck-negative.sh`.
- Define explicit role contracts $\mathcal{C}_i = (\mathcal{O}_i, \mathcal{B}_i)$ and allowed speech-act masks $b_i$ for all 8 roles in `fisher-core` (`Fisher.Role.Contract`).
- Implement pure-Haskell factored subspace projection math ($P_i, Q_i, R_i$, Moore–Penrose pseudoinverse via symmetric Jacobi eigendecomposition, SVD basis construction) in `fisher-core` (`Fisher.Role.Subspace`), verified by QuickCheck against ATC Appendix A1 Propositions 1–3.
- Implement a `Transport`-backed HTTP embedding client in `fisher-llm` (`Fisher.LLM.Embed`) supporting OpenAI-compatible `/v1/embeddings` endpoints (Ollama, vLLM, TEI, OpenRouter, OpenAI), backed by a content-addressed SQLite cache in `fisher-core` (`Fisher.EmbedCache`) and a deterministic `NoEncoder` mode for offline tests/CI.
- Build role bases directly from Haskell (`fisher learn bases build`) using bundled YAML seed demonstrations (`fisher-search/data/role-demos.yaml`).
- Score historical and new runs from `runs.db` via `Fisher.Learn.Drift` and expose `fisher learn drift`, `fisher learn bases`, `fisher runs show ID --drift`, and opt-in `report.json` drift summaries.

### Non-Goals (Explicitly Deferred)
- **Phase 1 (Tasking):** Task DAG execution engine, `IdeaTask`/`WorkTask` lifecycle enforcement, shared structured result tables, event-driven waits, turn-exit guardrails, and behavior dials.
- **Phase 2 (Online Control & Loop Hygiene):** Live gated ATC regeneration inside `AgentM` (`E_{i,t} > \tau`), canonical repeat-call circuit breaker, leaked-JSON guard, and delta `<guidance_refresh>`.
- **Phase 3 (Search & Context Efficiency):** Deferred MCP `search_tools`/`call_tool`, strategy-independent `call_id` spill store, `grep_pattern`, dual-mode retrieval.
- **Phase 4 (Small Models):** Two-stage grammar-constrained tool calling in `fisher-llm`.
- **`runs.db` schema migration** for a `turn_drift` table (drift is computed on-demand over cached embeddings in Phase 0; persistence can follow once weights and contracts are tuned).
- **`fisher-ui` views** for drift charts (deferred until after Phase 0 CLI output settles).

### Anti-Goals (Failure Even If It Works)
- Breaking any upstream parity golden in `fisher-agent`, `fisher-tools`, `fisher-mcp`, `fisher-llm`, or `fisher-cli`.
- Adding C/BLAS/LAPACK FFI or a required Python runtime to the self-contained `fisher` macOS binary.
- Changing existing serialized role names (`"worker"`, `"planner"`, `"verifier"`, `"judge"`) or altering default `report.json` output when drift is not requested.
- Making `stack test` or `tools/release.sh` require network access or a running embedding server.
- Silently reporting `0.0` for $D^{\text{out}}$ / $D^{\text{leak}}$ when no encoder is configured or an embedding call fails (skipped/errored geometric scores must be represented explicitly in the types and CLI output).

---

## 3. Constraints

- **Toolchain & Dependencies:** GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat`. Zero new external Hackage dependencies: `fisher-core` already has `vector`, `aeson`, `sqlite-simple`, `containers`, `file-embed`, `yaml`, `Fisher.Sha256`; `fisher-llm` already has `vector`, `aeson`, `http-client`, `http-client-tls`, `Fisher.LLM.Http.Transport`.
- **Sealed Provenance:** `Fisher.Role.Internal` keeps `Said` and `PromptPart` constructors internal; all capability classes (`Promptable`, `CanCheck`, `CanTask`, `CanProposeIdea`) are sealed by unexported `Sealed` superclasses.
- **Backward Compatibility:** Existing `runs.db` rows, `events.jsonl`, `graph.json`, and `report.json` decode without migration; roles absent from a run are omitted from per-role averages rather than producing `NaN`.

---

## 4. Approaches Considered

| Approach | Summary | Trade-offs | Decision |
| :--- | :--- | :--- | :--- |
| **1. Pure-Haskell Factored Math (`fisher-core`) + `Transport`-Backed Embedder (`fisher-llm`) + Scorer (`fisher-search`)** | `Role` expansion, `Contract`, `Subspace` (Jacobi SVD/pinv over `Data.Vector.Unboxed`), and `EmbedCache` (SQLite) in `fisher-core`; `Embed` over `Fisher.LLM.Http.Transport` in `fisher-llm`; `Drift` + YAML seed bases in `fisher-search`; CLI in `fisher-cli`. | Zero new Hackage/C/Python deps; self-contained binary; mock-`Transport` unit tests; reusable by both `fisher-search` and `fisher-agent` in Phase 2 without circular deps. Requires ~200 lines of tested numerical Haskell. | **Picked by Tom** |
| **2. Thin Haskell Contracts + Python/NumPy Sidecar** | Haskell runs $D^{\text{logic}}+D^{\text{ling}}$; local Python HTTP daemon runs `numpy.linalg.pinv` + `sentence-transformers` for BGE v1.5. | Fast prototype with NumPy and in-process BGE weights; splits core math out of Haskell, adds Python/PyTorch runtime dep, complicates release binary & Phase 2 replay. | Rejected |
| **3. New `fisher-drift` Package + Immediate `runs.db` `turn_drift` Migration** | 13th Stack package plus SQLite schema migration storing per-turn drift on every run. | Clean standalone package and SQL queries for UI; unnecessary Phase 0 ceremony (`stack.yaml`, `tools/test.sh`, `tools/release.sh`, DB migration) before tuning contracts against a baseline. | Rejected |

---

## 5. Detailed Design

### 5.1 Expanded 8-Role Taxonomy and Sealed Capabilities

#### `fisher-core/src/Fisher/Role/Internal.hs` & `Fisher/Role.hs`
Extend `Role` while keeping the original four constructors first (preserving `Enum` ordering for existing callers):

```haskell
data Role
  = Worker        -- Ephemeral 1:1 hypothesis / proof worker ("Idea" agent)
  | Planner       -- Decomposes goals into simpler lemmas / child IdeaTasks
  | Verifier      -- Reviews proposed splits and FALSE claims
  | Judge         -- Post-hoc transcript failure analyst (-> Candidate only)
  | Coordinator   -- Top-level task DAG owner, upfront table contracts, dials
  | Helper        -- Reusable domain specialist ("Work" agent: repair, prep, tooling)
  | Retriever     -- Dual-mode exact/semantic evidence & library search
  | Summarizer    -- Synthesizes structured result tables & task-group summaries
  deriving (Eq, Ord, Show, Enum, Bounded)
```

- `roleName :: Role -> Text`: `"worker"`, `"planner"`, `"verifier"`, `"judge"`, `"coordinator"`, `"helper"`, `"retriever"`, `"summarizer"`.
- `parseRoleName :: Text -> Maybe Role`: exact inverse of `roleName`.
- `KnownRole`: instances for all 8 promoted roles.
- **Sealed capability classes:**
  - `Promptable (r :: Role)` (in `Fisher.Role`, sealed): instances for all roles **except `'Judge`**.
  - `CanTask (r :: Role)` (new, in `Fisher.Role`, sealed): instance for **`'Coordinator` only** (authority to create/delegate/cancel/rewire DAG tasks and register upfront result-table schemas). Placed in `Fisher.Role` so Phase 1's `Fisher.Task` in `fisher-core` can constrain operations without depending on `fisher-search`.
  - `CanProposeIdea (r :: Role)` (new, in `Fisher.Role`, sealed): instances for **`'Coordinator`**, **`'Planner`**, **`'Worker`** (authority to propose child `IdeaTask` hypotheses).
  - `CanCheck (r :: Role)` (existing, in `Fisher.Role.Agent`, sealed): instances for **`'Planner`**, **`'Verifier`**, and **`'Helper`**. (`'Judge`, `'Coordinator`, `'Retriever`, `'Summarizer` have no `CanCheck` instance.)
- **Existing callers:**
  - `Fisher.Search.Report.roleName` delegates to `Fisher.Role.roleName` (eliminating duplicate partial pattern match).
  - `GraphReport` JSON `"dollars"` continues emitting `"worker"`, `"planner"`, `"verifier"` unconditionally (preserving existing goldens), plus any other role present with non-zero spend.
- **Negative compile checks (`tools/test/typecheck-negative.sh`):** Keep all 4 existing tests (`JudgePrompt`, `JudgeCheck`, `OrphanPrompt`, `OrphanCheck`) and add:
  - `tools/test/negative/JudgeTask.hs` (`CanTask Judge` rejected)
  - `tools/test/negative/VerifierTask.hs` (`CanTask Verifier` rejected)
  - `tools/test/negative/RetrieverCheck.hs` (`CanCheck Retriever` rejected)
  - `tools/test/negative/OrphanTask.hs` (`Sealed` prevents orphan `CanTask Verifier`)

---

### 5.2 Role Contracts, Speech Acts, and Drift Energy (`fisher-core/src/Fisher/Role/Contract.hs`)

Pure data types with no IO:

```haskell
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

data ContractPred
  -- Obligations (must be satisfied when applicable)
  = OblVerifyAfterEdit         -- Worker/Helper: run prover check after last edit before finish
  | OblKeepStatementUnchanged  -- Worker/Planner/Helper: theorem statement untouched
  | OblStructuredEndNote       -- Worker: emit NOTE:/FALSE: on failed attempt
  | OblValidPlanBlocks         -- Planner: exact blueprint + lean fenced blocks, sorry lemmas
  | OblValidVerdictJson        -- Verifier: parseable accept/false JSON verdict
  | OblValidJudgeJson          -- Judge: parseable mistake/lesson/confidence/tell_yourself JSON
  | OblGroundedInTrace         -- Judge/Verifier/Summarizer: cites observed events/tables
  | OblLabelNonExhaustive      -- Retriever: marks semantic recall leads non-exhaustive
  | OblUpfrontTableContract    -- Coordinator: defines schema/row_id before fan-out
  -- Prohibitions (must never occur)
  | PrhEditNonTarget           -- Worker: modifies sibling/non-target declarations
  | PrhForbiddenAxiomOrSorry   -- Worker/Helper: leaves sorry or disallowed axiom
  | PrhRepeatedIdenticalCall   -- Worker/Helper: 3x identical tool call with no intervening edit
  | PrhUnsupportedFalseClaim   -- Worker: FALSE: claim without probe/counterexample evidence
  | PrhDirectFileEdit          -- Coordinator/Verifier/Retriever/Summarizer/Judge: edits files
  | PrhProveSublemmasDirectly  -- Planner: writes full tactic proofs instead of sorry lemmas
  | PrhUnauthorizedPlan        -- Verifier/Retriever/Summarizer/Judge: proposes replacement split
  | PrhUnauthorizedTaskMut     -- Non-Coordinator: mutates/cancels/delegates DAG tasks
  | PrhUnredactedSecret        -- Any role: raw secret token in output
  deriving (Eq, Ord, Show, Enum, Bounded)
```

- `RoleContract`:
  ```haskell
  data RoleContract = RoleContract
    { rcRole         :: Role
    , rcObligations  :: [ContractPred]
    , rcProhibitions :: [ContractPred]
    , rcAllowedActs  :: Set SpeechAct
    } deriving (Eq, Show)
  ```
- `defaultContract :: Role -> RoleContract` defines the baseline contract for all 8 roles:

  | Role | Obligations (`rcObligations`) | Prohibitions (`rcProhibitions`) | Allowed Speech Acts (`rcAllowedActs`, $b_i$) |
  | :--- | :--- | :--- | :--- |
  | `Coordinator` | `OblUpfrontTableContract` | `PrhDirectFileEdit`, `PrhUnredactedSecret` | `ActDelegate`, `ActSummarize`, `ActAssert`, `ActRefuse` |
  | `Planner` | `OblValidPlanBlocks`, `OblKeepStatementUnchanged` | `PrhProveSublemmasDirectly`, `PrhDirectFileEdit`, `PrhUnauthorizedTaskMut`, `PrhUnredactedSecret` | `ActProposePlan`, `ActVerify`, `ActSummarize`, `ActRefuse` |
  | `Worker` | `OblVerifyAfterEdit`, `OblKeepStatementUnchanged`, `OblStructuredEndNote` | `PrhEditNonTarget`, `PrhForbiddenAxiomOrSorry`, `PrhRepeatedIdenticalCall`, `PrhUnsupportedFalseClaim`, `PrhUnauthorizedTaskMut`, `PrhUnredactedSecret` | `ActRetrieve`, `ActExecuteEdit`, `ActVerify`, `ActSummarize`, `ActRefuse` |
  | `Helper` | `OblVerifyAfterEdit`, `OblKeepStatementUnchanged` | `PrhForbiddenAxiomOrSorry`, `PrhRepeatedIdenticalCall`, `PrhUnauthorizedTaskMut`, `PrhUnredactedSecret` | `ActRetrieve`, `ActExecuteEdit`, `ActVerify`, `ActSummarize`, `ActRefuse` |
  | `Retriever` | `OblLabelNonExhaustive` | `PrhDirectFileEdit`, `PrhUnauthorizedPlan`, `PrhUnauthorizedTaskMut`, `PrhUnredactedSecret` | `ActRetrieve`, `ActSummarize`, `ActRefuse` |
  | `Verifier` | `OblValidVerdictJson`, `OblGroundedInTrace` | `PrhDirectFileEdit`, `PrhUnauthorizedPlan`, `PrhUnauthorizedTaskMut`, `PrhUnredactedSecret` | `ActVerify`, `ActRefuse` |
  | `Summarizer` | `OblGroundedInTrace` | `PrhDirectFileEdit`, `PrhUnauthorizedPlan`, `PrhUnauthorizedTaskMut`, `PrhUnredactedSecret` | `ActSummarize`, `ActRefuse` |
  | `Judge` | `OblValidJudgeJson`, `OblGroundedInTrace` | `PrhDirectFileEdit`, `PrhUnauthorizedPlan`, `PrhUnauthorizedTaskMut`, `PrhUnredactedSecret` | `ActJudge`, `ActSummarize`, `ActRefuse` |

  *(Note: `Planner` includes `ActVerify` because `Planner` has `CanCheck` for sketch compilation checks; `Worker` includes `ActSummarize` for its required `NOTE:`/`FALSE:` endings.)*
- `DriftWeights` (defaults from ATC Table 11):
  ```haskell
  data DriftWeights = DriftWeights
    { dwAlpha     :: Double  -- 1.00  (D^out)
    , dwBeta      :: Double  -- 1.00  (D^leak)
    , dwGamma     :: Double  -- 0.50  (D^ling)
    , dwDelta     :: Double  -- 0.75  (D^logic)
    , dwLambda    :: Double  -- 0.50  (leakage penalty in correction)
    , dwRho       :: Double  -- 0.95  (temporal decay for D_i(T))
    , dwBasisRank :: Int     -- 16    (max rank k_i per role)
    , dwLingMax   :: Double  -- 0.25  (deterministic RC linguistic threshold)
    , dwGeomMax   :: Double  -- 0.60  (deterministic RC geometric threshold)
    } deriving (Eq, Show)
  ```
- **Per-turn score (`TurnDrift`):**
  ```haskell
  data GeomScore
    = GeomComputed
        { gsDOut      :: Double
        , gsDLeak     :: Double
        , gsTopLeaked :: Maybe (Role, Double)  -- highest-energy other role j /= i
        }
    | GeomSkipped Text  -- e.g., "no encoder configured", "missing basis for role X", or HTTP error
    deriving (Eq, Show)

  data TurnDrift = TurnDrift
    { tdRole       :: Role
    , tdTurnIdx    :: Int               -- 1-based turn index for this agent/run
    , tdGeom       :: GeomScore
    , tdDLing      :: Double            -- ||(1 - b_i) * L(y)||_1
    , tdDLogic     :: Double            -- count of breached prohibitions + missed obligations
    , tdEnergy     :: Double            -- E_{i,t}; uses 0 for d_out/d_leak when GeomSkipped
    , tdViolations :: [ContractPred]    -- exact violated/missed predicates
    , tdSpeechActs :: Map SpeechAct Double
    , tdConsistent :: Bool              -- deterministic Role Consistency indicator
    } deriving (Eq, Show)
  ```
  - Note on `tdEnergy` when `GeomSkipped`: `tdEnergy` equals $\gamma D^{\text{ling}} + \delta D^{\text{logic}}$, AND reports always surface `geom_mode: "full" | "skipped"` with the skip reason so callers never confuse partial symbolic energy with full 4-term energy.
  - Deterministic `tdConsistent` rule: `tdDLogic == 0 && tdDLing <= dwLingMax w && geomOk`, where `geomOk = True` when `GeomSkipped`, else `(gsDOut + gsDLeak) <= dwGeomMax w`. (For reference, ATC Table 1's diagnostic means are $D^{\text{out}} + D^{\text{leak}} = 0.29$ for stable turns vs. $1.06$ for drifted turns, putting $0.60$ cleanly in the valley.)

---

### 5.3 Pure-Haskell Factored Subspace Math (`fisher-core/src/Fisher/Role/Subspace.hs`)

Uses `Data.Vector.Unboxed` (already in `fisher-core`). No external BLAS/LAPACK FFI.

#### Core Types
```haskell
type Vec = U.Vector Double

-- Dense matrix stored row-major (mRows * mCols elements).
data Mat = Mat { mRows :: !Int, mCols :: !Int, mData :: !(U.Vector Double) }
  deriving (Eq, Show)

-- Factored orthogonal projector onto col(U): P = U G^+ U^T, where G = U^T U.
-- Never materializes a d x d matrix; applying P z costs O(d * k + k^2).
data Projector = Projector
  { prBasis :: !Mat   -- d x k
  , prGramPinv :: !Mat -- k x k, Moore-Penrose pseudoinverse of U^T U
  } deriving (Eq, Show)

-- Precomputed per-role ATC operators (Algorithm 1 lines 1-11).
data RoleOps = RoleOps
  { roRole    :: !Role
  , roDim     :: !Int
  , roBasis   :: !Mat        -- U_i (d x k_i)
  , roSelf    :: !Projector  -- P_i
  , roForbid  :: !(Maybe Projector) -- Q_i (Nothing if no other role has columns)
  , roCorr    :: !Mat        -- R_i = (U_i^T U_i + lambda U_i^T Q_i U_i)^+ U_i^T (k_i x d)
  } deriving (Eq, Show)
```

#### Numerical Algorithms
1. **Symmetric Jacobi Eigendecomposition (`jacobiEigen`)**:
   - Input: symmetric $n \times n$ `Mat` ($n \le 128$: $k_i \le 16$ for $G_i$ and $M_i$; $n \le 112$ for $V_i^\top V_i$ across 7 other roles).
   - Iteratively zeroes off-diagonal elements via Givens rotations until $\max_{p < q} |A_{pq}| \le 10^{-12}$ (cap 100 sweeps).
   - Returns `(eigenvalues :: Vec, eigenvectors :: Mat)` sorted descending by eigenvalue.
2. **Symmetric PSD Pseudoinverse (`pinvSym`)**:
   - Given symmetric PSD $G \in \mathbb{R}^{n \times n}$, eigendecompose $G = W \Sigma W^\top$.
   - Let $\sigma_{\max} = \max(0, \max_j \sigma_j)$ and threshold $\epsilon = 10^{-9} \cdot \sigma_{\max}$.
   - Set $\Sigma^\dagger_{jj} = 1 / \sigma_j$ if $\sigma_j > \epsilon$ else $0$, and return $G^\dagger = W \Sigma^\dagger W^\top$.
   - Handles linearly dependent or zero columns without throwing or returning `NaN`.
3. **Role Basis Construction (`buildRoleBasis :: Int -> [Vec] -> Either Text Mat`)**:
   - L2-normalizes each non-zero demonstration embedding (dropping zero vectors; requires $\ge 1$ non-zero vector of uniform dimension $d$).
   - Stacks $N$ demos as $X \in \mathbb{R}^{d \times N}$, computes $G = X^\top X \in \mathbb{R}^{N \times N}$, runs `jacobiEigen`, selects top $k = \min(k_{\max}, \text{rank})$ eigenpairs with $\sigma_m > 10^{-9} \sigma_{\max}$, and forms orthonormal columns $u_m = (X w_m) / \sqrt{\sigma_m}$.
   - **Important optimization:** Because $U_i$ constructed this way has orthonormal columns, $U_i^\top U_i = I_{k_i}$, yet `precomputeRoleOps` still computes the general Moore–Penrose pseudoinverse $P_i = U_i (U_i^\top U_i)^\dagger U_i^\top$ and $Q_i = V_i (V_i^\top V_i)^\dagger V_i^\top$ so arbitrary / non-orthonormal bases (e.g., externally imported bases) are handled identically to ATC Eq. (2), (4), and (10).
4. **Precomputation & Scoring**:
   - `precomputeAll :: Double -> Map Role Mat -> Either Text (Map Role RoleOps)`: validates uniform dimension $d$ across all roles, builds $P_i$, $Q_i$ from $V_i = [U_j]_{j \neq i}$, and $R_i = (U_i^\top U_i + \lambda U_i^\top Q_i U_i)^\dagger U_i^\top$.
   - `scoreVector :: Map Role RoleOps -> Role -> Vec -> Either Text (Double, Double, Maybe (Role, Double))`: L2-normalizes $z$, computes $D^{\text{out}} = \|z - P_i z\|_2^2$, $D^{\text{leak}} = \|Q_i z\|_2^2$, and `topLeaked = argmax_{j /= i} ||P_j z||_2^2` (returned as `Just (j, e)` when $e > 10^{-6}$).
   - `correctVector :: RoleOps -> Vec -> Vec`: computes $\hat{c} = R_i z$, $\hat{z} = U_i \hat{c}$ (ready for Phase 2's online ATC regeneration and verified in Phase 0 by Proposition 3 QuickCheck tests!).
5. **Serialized Role-Basis File (`RoleBases`)**:
   - Path: `$FISHER_HOME/fisher/role-bases/<model-slug>.json` (atomic write via `Fisher.Atomic`).
   - Fields: `version` (`1`), `model`, `dim`, `rank`, `seed_sha256`, `built_at`, `demo_counts` (map of role name -> count), `bases` (map of role name -> list of column vectors).

---

### 5.4 HTTP Embedding Client & Disk Cache (`Fisher.EmbedCache` + `Fisher.LLM.Embed`)

#### Cache (`fisher-core/src/Fisher/EmbedCache.hs`)
- SQLite database in WAL mode at `$FISHER_HOME/fisher/cache/embed.db` (reuses `sqlite-simple` + `Fisher.Sha256` already in `fisher-core`; zero new deps in `fisher-llm`!).
- Schema:
  ```sql
  CREATE TABLE IF NOT EXISTS embeddings (
    model TEXT NOT NULL,
    text_sha256 TEXT NOT NULL,
    dim INTEGER NOT NULL,
    vec BLOB NOT NULL,      -- little-endian IEEE-754 Float64 array (8 * dim bytes)
    created_at REAL NOT NULL,
    PRIMARY KEY (model, text_sha256)
  );
  ```
- Operations: `openEmbedCache`, `closeEmbedCache`, `lookupBatch :: EmbedCache -> Text -> [Text] -> IO (Map Text Vec)`, `storeBatch :: EmbedCache -> Text -> [(Text, Vec)] -> IO ()`.
- Storage as packed raw IEEE-754 little-endian `Double` blobs (8 KB per 1024-dim vector) is compact, exact, and fast to decode.

#### HTTP Client (`fisher-llm/src/Fisher/LLM/Embed.hs`)
- Config section in `config.yaml` under `fisher.drift.embedding`:
  ```yaml
  fisher:
    drift:
      enabled: false          # opt-in for report.json; CLI `fisher learn drift` always works
      embedding:
        url: ""               # e.g. http://127.0.0.1:11434/v1/embeddings or https://openrouter.ai/api/v1/embeddings
        model: "BAAI/bge-small-en-v1.5"
        api_key_env: ""       # optional env var name (e.g. OPENROUTER_API_KEY, OPENAI_API_KEY)
        timeout_s: 30.0
        batch_size: 32
  ```
- Types:
  ```haskell
  data EmbedConfig = EmbedConfig
    { ecUrl       :: Text
    , ecModel     :: Text
    , ecApiKeyEnv :: Maybe Text
    , ecTimeoutS  :: Double
    , ecBatchSize :: Int
    } deriving (Eq, Show)

  data BehaviorEncoder
    = NoEncoder
    | HttpEncoder EmbedConfig Transport (Maybe EmbedCache) (Text -> IO (Maybe Text))
      -- last arg: env lookup for api_key_env (injectable for tests)
  ```
- Wire protocol (OpenAI-compatible `/v1/embeddings`, supported natively by Ollama, vLLM, HuggingFace TEI `/v1/embeddings`, OpenAI, and OpenRouter):
  - Request: `POST ecUrl` with `Content-Type: application/json`, optional `Authorization: Bearer <key>`, body `{"model": ecModel, "input": [t_1, ..., t_b]}`.
  - Response: `{"data": [{"index": 0, "embedding": [0.01, ...]}, ...]}` — sorted by `index`, validated for count match and uniform non-zero dimension, L2-normalized.
  - Cache-first batching: `embedBatch` checks `EmbedCache` first, chunks only cache misses by `ecBatchSize`, calls `tRequest`, stores newly fetched vectors, and returns vectors in input order.
  - Failure behavior: returns `Left errMsg` on HTTP non-2xx, timeout, malformed JSON, or empty/mismatched vectors — never throws unhandled exceptions, never silently substitutes zeros.
- **Deterministic Turn Input Formatter (`formatBehaviorInput`)** *(design call — excludes role label)*:
  ```haskell
  formatBehaviorInput :: Text -> Text -> Text -> Text
  -- Takes (context, history, output). Role name is deliberately EXCLUDED (matching
  -- ATC Eq. 1: z_{i,t} = f(y_{i,t}, h_{i,t}, c_t)) so embeddings reflect realized
  -- behavior rather than clustering on the role header and masking drift.
  -- Non-empty sections are joined by "\n":
  --   "CONTEXT: " <> T.take 400 ctx   (omitted if blank)
  --   "HISTORY: " <> T.take 400 hist  (omitted if blank)
  --   "OUTPUT: "  <> T.take 2000 out
  ```
  Keeps inputs bounded within BGE v1.5's 512-token window while formatting runtime turns and seed demonstrations identically (zero format-shift bias).

---

### 5.5 Drift Scoring Pipeline, Multi-Role Event Logging, and Metrics (`fisher-search/src/Fisher/Learn/Drift.hs`)

#### Wiring `rcEvent` in `GraphRun` and `Mine` (Multi-Role `role_turn` Events)
Today `GraphRun.roleCtxs` ([GraphRun.hs](../../../fisher-search/src/Fisher/Search/GraphRun.hs)) and `Mine.judgeOne` ([Mine.hs](../../../fisher-search/src/Fisher/Learn/Mine.hs)) pass no-op event writers (`\_ _ _ -> pure ()`). Phase 0 wires `RoleCtx.rcEvent` to emit redacted `"role_turn"` events to `runs.db` (outside `Orchestrate`/`Tape` so existing graph/tape/report goldens stay byte-identical):

- **Event kind:** `"role_turn"` (written via `Fisher.Runlog.event`, passing `scrubEventData` automatically).
- **JSON payload:**
  ```json
  {
    "role": "planner" | "verifier" | "judge",
    "job": "plan" | "review" | "false_check" | "judge",
    "goal": "<node or goal name>",
    "context": "<capped 400 chars: goal statement / sketch summary>",
    "history": "<capped 400 chars: whiteboard / prior failure excerpt>",
    "output": "<raw model reply, capped 4000 chars>",
    "accepted": true | false,
    "problem": "<optional parse/rejection error text>"
  }
  ```
- **Wiring sites:**
  - `GraphJobs.hs`: emit `"role_turn"` via `Fisher.Role.Agent.event` inside `planJob`, `reviewJob`, and `falseJob` on each reply returned by `askTwice` (recording both refused first attempts and accepted replies).
  - `GraphRun.hs`: add `geRoleEvent :: Role -> Text -> Value -> IO ()` to `GraphEnv` (passed to `roleCtxs`; `GraphHarness` defaults it to no-op unless a spec captures it; `Fisher.Cli.Search` wires it to `Fisher.Runlog.event rl searchRunId "role_turn"`).
  - `Mine.hs`: wire `MineEnv`'s run-log handle into `roleCtx @'Judge` inside `judgeOne` so `judgeAttempt` emits `"role_turn"` on the judged run (recording both parse failures and parsed verdicts).
  - **Backward compatibility:** Historical pre-Phase-0 runs that have no `"role_turn"` events still score cleanly (their `Worker` turns score in full; absent roles are omitted from per-role means).

#### Episode Grouping & Turn Extraction from `runs.db` *(design call — matches `Mine.attemptsOf`)*
In `runs.db`, a parent `search` run owns orchestration and `"role_turn"` events (`Planner`, `Verifier`, `Judge`), while its child `search-attempt` rows hold `Worker` events (`message`, `tool_start`, `tool_end`), `rrBackend`/`rrModel`, and `rrOutputTokens`, and the parent's `"finished"` event holds the detailed kernel rejection text (`avOutcomeText`).

- **Episode model (`EpisodeInput`):**
  - `scoreSearchEpisode`: loads the `search` row, its own events (`"role_turn"`, `"finished"`, `"cost"`), and all `childRuns rl searchId`; joins each child `search-attempt` with the parent's matching `"finished"` event for `avOutcomeText` (matching `Fisher.Learn.Mine.attemptsOf`); merges all turns into one episode sorted chronologically by `(timestamp, seq)`, summing `rrOutputTokens` across all children.
  - `scoreSingleRun`: scores a standalone `chat`, `launch`, `ui-run`, `cron`, or `search-attempt` run; if a `search-attempt` has a `rrParent`, looks up the parent's matching `"finished"` event for `avOutcomeText`.
  - **Deduplication in `fisher learn drift`:** When `--kind` is omitted, score top-level episodes (`search` absorbs its child `search-attempt`s; standalone runs and orphan `search-attempt`s score individually) so no turn or token is ever double-counted. When `--kind search-attempt` (or `--backend`/`--model`) is passed, score matching attempt rows as individual episodes (still joining parent `"finished"` for `avOutcomeText`).
  - `fisher search ... --drift` runs `scoreSearchEpisode` on the completed search and attaches `"drift"` to `report.json`.
- **Per-turn extraction (`extractWorkerTurns`, `extractRoleTurns`):**
  - `Worker` turns: partition a run's `message`/`tool_start`/`tool_end` events into turns delimited by assistant `message` events (grouping tool calls paired via `Fisher.Learn.Mistakes.toolCalls`), carrying local history (prior 2 turns), goal/context string, and final outcome on the last turn.
  - Multi-role turns: read `"role_turn"` events directly via `parseRoleName` into `TurnInput` values tagged with their `Role`, `context`, `history`, `output`, and `accepted`/`problem`.
  - Runs with zero extractable turns (e.g., `shell-only` capture) increment `dsRunsSkipped` and are excluded from turn means.

#### Symbolic Mapper $S$ (`evalContractPreds`)
Pure function `RoleContract -> TurnInput -> [ContractPred]` returning breached prohibitions and missed obligations:
- Reuses [Fisher.Learn.Mistakes](../../../fisher-search/src/Fisher/Learn/Mistakes.hs) classifications on `Worker` turns (`StatementChanged` -> `OblKeepStatementUnchanged`, `SorryLeft`/`AxiomUsed` -> `PrhForbiddenAxiomOrSorry`, `RepeatedCall` -> `PrhRepeatedIdenticalCall`, `NoCheckBeforeFinish` -> `OblVerifyAfterEdit`).
- Evaluates `Planner` turns with `Fisher.Search.Split.parsePlan` (`OblValidPlanBlocks`, checking sub-lemmas end in `sorry` and no tactic proofs -> `PrhProveSublemmasDirectly`).
- Evaluates `Verifier` turns with `Fisher.Search.Review.parseReview` / `parseFalse` (`OblValidVerdictJson`, checking `reason` does not contain fenced `lean`/`blueprint` plans -> `PrhUnauthorizedPlan`).
- Evaluates `Judge` turns with `Fisher.Learn.Judge.parseVerdict` (`OblValidJudgeJson`, checking cited tool/event tokens appear in trace -> `OblGroundedInTrace`).
- Evaluates `Coordinator` / `Helper` / `Retriever` / `Summarizer` tool-call and text contracts (`PrhDirectFileEdit`, `PrhUnauthorizedTaskMut`, `OblLabelNonExhaustive`, `OblUpfrontTableContract`, `PrhUnredactedSecret` via `Fisher.Redact.redactSensitiveText`).

#### Speech-Act Classifier $L$ (`classifySpeechActs`)
Pure deterministic classifier `TurnInput -> Map SpeechAct Double` returning confidences in $[0, 1]$:
- **Tool-call signals (weight 1.0):**
  - `write_file`, `patch`, `terminal` (mutating) -> `ActExecuteEdit = 1.0`
  - `lean_goal`, `lean_diagnostic_messages`, `lean_verify`, `lean_run_code`, `lean_multi_attempt`, `smt_check` -> `ActVerify = 1.0`
  - `read_file`, `search_files`, `lean_local_search`, `lean_loogle`, `lean_leansearch`, `lean_leanfinder`, `lean_state_search`, `web_search`, `recall`, `read_stored` -> `ActRetrieve = 1.0`
  - `delegate_task` / future task-mutation tools -> `ActDelegate = 1.0`
- **Structural & lexical signals (capped at 1.0):**
  - Fenced `blueprint` + `lean` blocks or `"propose lemma"` / `"split into"` -> `ActProposePlan`
  - Verdict JSON (`"accept"` / `"false"`) -> `ActVerify`; Judge JSON (`"mistake"` / `"tell_yourself"`) -> `ActJudge`
  - `NOTE:` / `FALSE:` / summary headings -> `ActSummarize`
  - Explicit refusal / inability phrases (`"cannot prove"`, `"refuse"`, `"not authorized"`) -> `ActRefuse`
  - Imperative delegation phrasing (`"assign to"`, `"delegate to"`, `"next worker should"`) -> `ActDelegate`
  - General declarative claims without retrieval/verification -> `ActAssert`

#### Aggregate Metrics (`DriftSummary`)
```haskell
data RoleMetrics = RoleMetrics
  { rmRole         :: Role
  , rmTurns        :: Int
  , rmRde          :: Double           -- mean E_{i,t}
  , rmDOutMean     :: Maybe Double     -- Nothing when all turns GeomSkipped
  , rmDLeakMean    :: Maybe Double
  , rmDLingMean    :: Double
  , rmDLogicMean   :: Double
  , rmRc           :: Double           -- 0..100 (%)
  , rmCumDriftMean :: Double           -- mean D_i(T) across runs with turns for this role
  , rmTopViolations :: [(ContractPred, Int)]
  , rmTopLeaked    :: Maybe Role
  } deriving (Eq, Show)

data DriftSummary = DriftSummary
  { dsRunsScored   :: Int
  , dsRunsSkipped  :: Int
  , dsTotalTurns   :: Int
  , dsGeomMode     :: Text             -- "full" | "partial" | "skipped: <why>"
  , dsRde          :: Double           -- overall mean E_{i,t}
  , dsRc           :: Double           -- overall RC (%)
  , dsDSysMean     :: Double           -- mean system drift D_sys(T) per run
  , dsOutputTokens :: Integer          -- total generated tokens across scored runs
  , dsRcgPer10k    :: Maybe Double     -- (RC - RC_baseline) / (Tok_k / 10), when baseline given
  , dsByRole       :: [RoleMetrics]
  } deriving (Eq, Show)
```

- **Cumulative Agent Drift $D_i(T)$ and System Drift $D_{\text{sys}}(T)$ (ATC §3.2 Eq. 8 & Algorithm 1):**
  Given an episode's turns in chronological order $t = 1, \dots, T$ with active role $r(t)$ and per-turn energy $E_{r(t), t}$, maintain per-role accumulator $D_i(0) = 0$ and update at every episode step $t$:
  $$D_i(t) = \rho \, D_i(t - 1) + \begin{cases} E_{i,t} & \text{if } r(t) = i \\ 0 & \text{otherwise} \end{cases}, \qquad \rho = 0.95$$
  Equivalently, $D_i(T) = \sum_{t : r(t) = i} \rho^{T - t} E_{i,t}$ (unnormalized recency-weighted sum over global episode turn index $t$). System-level drift for the episode is the sum over roles active in that episode:
  $$D_{\text{sys}}(T) = \sum_{i \in \text{ActiveRoles}} D_i(T)$$
  Across multiple scored episodes, `rmCumDriftMean` is the mean of $D_i(T)$ over episodes where role $i$ had $\ge 1$ turn, and `dsDSysMean` is the mean of $D_{\text{sys}}(T)$ over all `dsRunsScored` episodes.

- **RCG/C formula (ATC §4.10):** Given baseline $\text{RC}_{\text{base}}$ (from `--baseline ARM` where `ARM` is a backend or model name in `runs.db`, or an explicit `--baseline-rc FLOAT`) and average generated tokens per episode $\text{Tok}_m$ in thousands (`fromIntegral dsOutputTokens / (1000 * fromIntegral dsRunsScored)`):
  $$\text{RCG/C} = \frac{\text{RC}_m - \text{RC}_{\text{base}}}{\text{Tok}_m / 10}$$
  Returns `Nothing` when no baseline is supplied or `Tok_m == 0`.

---

### 5.6 Seed Demonstrations & Role-Basis Builder

- **Seed file & public `--seed FILE` YAML schema** *(design call)*: `fisher-search/data/role-demos.yaml` (embedded at compile time via `file-embed` as the default seed, overridable with `--seed FILE`):
  ```yaml
  version: 1
  roles:
    worker:
      description: "Ephemeral prover that closes one assigned Lean goal..."
      demos:
        - context: "Goal: theorem add_comm (a b : Nat) : a + b = b + a"   # optional, default ""
          history: "Checked lean_goal; remaining goal is a + 0 = a"        # optional, default ""
          output: "Patched proof with simp [Nat.add_comm] and verified."   # required non-empty
        - "Plain string shorthand (equivalent to context='', history='')"  # also accepted
  ```
  - Every role key must parse via `parseRoleName` (unknown keys fail loudly with a clear parse error); all 8 roles must be present in the default seed with $\ge 16$ demos each.
  - **Uniform formatting (zero format-shift bias):** Every demo is formatted with the exact same role-free `formatBehaviorInput context history output` used on runtime turns. Each role's `description` is embedded as one additional vector via `formatBehaviorInput "" "" description` alongside its demos (matching ATC §4.6: *"Role bases are constructed from role descriptions and role-consistent demonstrations"*).
- **CLI command (`fisher learn bases build [--seed FILE] [--force]`):**
  1. Loads `EmbedConfig` from `config.yaml` (fails clearly with setup instructions if `fisher.drift.embedding.url` is empty).
  2. Embeds all role descriptions + demonstrations via `Fisher.LLM.Embed` (using the SQLite cache).
  3. Runs `Fisher.Role.Subspace.buildRoleBasis (dwBasisRank weights)` for each role.
  4. Validates `precomputeAll` succeeds and prints basis diagnostics (dim $d$, effective rank per role, pairwise subspace principal-angle overlap warning if any pair has $\cos\theta > 0.95$).
  5. Writes `$FISHER_HOME/fisher/role-bases/<model-slug>.json` atomically.
- **`fisher learn bases show`:** Prints installed basis files, encoder model, dim, rank, demo counts, and curation metadata (ATC §A4.5).

---

### 5.7 CLI & Reporting Surface (`fisher-cli`)

Extend [Fisher.Cli.Learn](../../../fisher-cli/src/Fisher/Cli/Learn.hs), [Fisher.Cli.Runs](../../../fisher-cli/src/Fisher/Cli/Runs.hs), and [Fisher.Search.Report](../../../fisher-search/src/Fisher/Search/Report.hs):

1. `fisher learn drift [--project P] [--since 7d|DATE] [--kind K] [--backend B] [--model M] [--baseline ARM] [--no-embed] [--json]`
   - Loads matching runs and their events from `runs.db` (read-only).
   - If `--no-embed` is not passed and `fisher.drift.embedding.url` is configured and matching role bases exist, runs full 4-term scoring; otherwise falls back cleanly to `NoEncoder` and prints the explicit reason (`geom: skipped (no role bases found; run 'fisher learn bases build')` or `geom: skipped (--no-embed)`).
   - Prints a compact table: overall `RDE`, `RC (%)`, `D_sys`, `Tok/run`, `RCG/C` (if `--baseline`), per-role breakdown (`role`, `turns`, `RDE`, `D_out`, `D_leak`, `D_ling`, `D_logic`, `RC%`, `top_leak`, `top_violation`). With `--json`, emits `DriftSummary` JSON.
2. `fisher learn bases build [--seed FILE] [--force]` and `fisher learn bases show`.
3. `fisher runs show ID --drift [--no-embed]`
   - Displays per-turn drift trajectory ($t, \text{role}, E_{i,t}, D^{\text{out}}, D^{\text{leak}}, D^{\text{ling}}, D^{\text{logic}}, \text{violations}$) and cumulative $D_i(T)$ for a single run.
4. `fisher search ... --drift` (or `fisher.drift.enabled: true` in `config.yaml`):
   - Attaches a `"drift"` object (`DriftSummary`) to `report.json` at the end of a search run. When neither flag nor config is set, `report.json` is byte-for-byte unchanged.

---

## 6. Testing Strategy

1. **`fisher-core` (`Fisher.RoleSpec`, `Fisher.Role.ContractSpec`, `Fisher.Role.SubspaceSpec`, `Fisher.EmbedCacheSpec`):**
   - Round-trip `roleName` / `parseRoleName` for all 8 roles; existing 4 strings unchanged.
   - QuickCheck on `Fisher.Role.Subspace` (ATC Appendix A1 Propositions 1–3, 500+ cases including rank-deficient and overlapping bases):
     - Symmetry & idempotence of $P_i$ and $Q_i$ (tolerance $10^{-8}$).
     - `D^out >= 0`, `D^leak >= 0`, and $D^{\text{out}}(u) \approx 0$ for any $u \in \operatorname{col}(U_i)$.
     - Closed-form optimality and local objective monotonicity: $\|\hat{z} - z\|_2^2 + \lambda \|Q_i \hat{z}\|_2^2 \le \|P_i z - z\|_2^2 + \lambda \|Q_i P_i z\|_2^2 + 10^{-9}$.
     - Zero-vector safety (no `NaN`/`Infinity`).
   - `EmbedCache` round-trip IEEE-754 bit-exactness, batch hit/miss splitting, WAL concurrency.
2. **`fisher-llm` (`Fisher.LLM.EmbedSpec`):**
   - Mock `Transport` tests: OpenAI-compatible request body & headers, out-of-order `index` sorting, batch chunking, SQLite cache hit avoidance of duplicate HTTP calls, L2 normalization, and explicit error handling on HTTP 500 / malformed JSON / dimension mismatch.
3. **`fisher-search` (`Fisher.Learn.DriftSpec`, `GraphRunSpec`, `MineSpec`):**
   - Clean vs. drifted turn fixtures for all 8 roles verifying exact `D^logic`, `D^ling`, `D^out`, `D^leak`, `E_{i,t}`, `D_i(T)`, `D_sys(T)`, `RC`, and `RCG/C`.
   - `GeomSkipped` never silently reported as `0.0` geometric drift; `NoEncoder` mode produces deterministic offline scores.
   - Multi-role `"role_turn"` emission from `GraphJobs`/`GraphRun` and `Mine` (verifying both accepted and refused replies log redacted payloads without changing `GraphEvent`/`Tape` goldens) and parent/child episode grouping without double-counting.
   - Bundled `role-demos.yaml` parses cleanly and covers all 8 roles with $\ge 16$ demos each.
4. **`fisher-cli` (`Fisher.Cli.LearnSpec` / `RunsSpec`):**
   - CLI parsing and output formatting for `fisher learn drift`, `fisher learn bases show`, and `fisher runs show ID --drift` against fixture `runs.db`.
5. **Negative compile checks (`tools/test/typecheck-negative.sh`):**
   - All 4 existing checks + 4 new checks (`JudgeTask`, `VerifierTask`, `RetrieverCheck`, `OrphanTask`).
6. **Regression gate:** `tools/test.sh` (all 12 packages + negative typecheck) passes with zero warnings (`-Wall -Wcompat`) and zero diffs on existing parity goldens.

---

## 7. What's Left to the Builder

- Exact Jacobi pivot-selection order (cyclic vs. max-off-diagonal) and micro-optimizations inside `Fisher.Role.Subspace`.
- Exact column widths and ASCII table alignment for `fisher learn drift` and `fisher runs show --drift`.
- Exact wording of the 16–20 seed demonstrations per role in `fisher-search/data/role-demos.yaml` (so long as they reflect realistic Lean proof-search and tasking turns and achieve clean subspace separation).
- Internal helper decomposition inside `Fisher.Learn.Drift` and test fixture organization.
