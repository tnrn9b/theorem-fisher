# Phase 0: Expanded Role Taxonomy and Full 4-Term ATC Role-Drift Metrics Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Expand Fisher's compile-time role system from 4 roles to 8 with sealed tasking capabilities, implement the full 4-term ATC Role-Drift Energy ($E_{i,t}$) using pure-Haskell factored subspace projection math and a `Transport`-backed HTTP embedding client, emit multi-role `"role_turn"` events from `GraphRun` and `Mine`, and add offline drift scoring + role-basis building to `fisher learn`, `fisher runs`, and opt-in `fisher search --drift`.

**Architecture:** `fisher-core` owns the 8-role sum type (`Fisher.Role.Internal`/`Fisher.Role`), role contracts (`Fisher.Role.Contract`), pure-Haskell Jacobi-SVD factored projectors (`Fisher.Role.Subspace`), and the WAL SQLite embedding cache (`Fisher.EmbedCache`). `fisher-llm` owns the OpenAI-compatible HTTP embedding client (`Fisher.LLM.Embed`) built over its existing mockable `Transport`. `fisher-search` wires `"role_turn"` logging into `GraphJobs`/`GraphRun`/`Mine`, scores `runs.db` episodes (`Fisher.Learn.Drift`), and builds role bases from bundled YAML seeds (`Fisher.Learn.Bases`), while `fisher-cli` exposes `fisher learn drift`, `fisher learn bases build|show`, `fisher runs show ID --drift`, and `fisher search --drift`.

**Tech Stack:** Haskell (Stack LTS 22.44, GHC 9.6.7, `-Wall -Wcompat`, `hspec`, `QuickCheck`), `Data.Vector.Unboxed`, `aeson`, `sqlite-simple`, `yaml`, `file-embed`, `Fisher.LLM.Http.Transport`.

**Spec:** `docs/superpowers/specs/2026-12-11-role-drift-metrics-design.md`

## Global Constraints

- GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat` clean (zero warnings).
- Zero new external Hackage dependencies, zero C/BLAS/LAPACK FFI, zero required Python runtime. (`fisher-search/package.yaml` may add `vector`, `yaml`, `file-embed` which are already in the snapshot and used by `fisher-core`/`fisher-llm`; `fisher-core/package.yaml` and `fisher-llm/package.yaml` add zero new dependencies.)
- Upstream parity goldens in `fisher-agent`, `fisher-tools`, `fisher-mcp`, `fisher-llm`, and `fisher-cli` MUST remain byte-identical. Default `report.json` output without `--drift` or `fisher.drift.enabled: true` MUST remain byte-identical.
- Existing serialized role spellings (`"worker"`, `"planner"`, `"verifier"`, `"judge"`) MUST NOT change; `Promptable`, `CanCheck`, `CanTask`, and `CanProposeIdea` MUST stay sealed via unexported `Sealed` superclasses.
- `stack test` and `tools/test.sh` MUST run completely offline (no network access or live embedding server required).
- `GeomSkipped` MUST never silently report `0.0` for $D^{\text{out}}$ or $D^{\text{leak}}$ in types, JSON, or CLI tables.
- Run commands from repo root `/Users/thomas.reynolds/dev/theorem-fisher`: `stack test fisher-core`, `stack test fisher-llm`, `stack test fisher-search`, `stack test fisher-cli`, `zsh tools/test/typecheck-negative.sh`, and `tools/test.sh` for the final regression gate.

## Review Focus

1. **Rank-deficient or zero-vector inputs in `Fisher.Role.Subspace`:** Collinear demonstration vectors or a zero/wrong-dim candidate vector must never produce `NaN`/`Infinity`; `pinvSym` drops eigenvalues below $10^{-9} \sigma_{\max}$ and `scoreVector` returns `Left` on zero vector or dimension mismatch (pinned in Task 3 tests).
2. **Out-of-order or failing HTTP embedding responses in `Fisher.LLM.Embed`:** Responses whose `data[].index` is shuffled must be reordered to match input order, and HTTP errors or dimension mismatches must return `Left` without polluting `EmbedCache` (pinned in Task 4 tests).
3. **Explicit `GeomSkipped` semantics in `Fisher.Learn.Drift`:** Under `NoEncoder`, missing role bases, or encoder failure, `rmDOutMean`/`rmDLeakMean` must be `Nothing`, `dsGeomMode` must state `"skipped: ..."`, and `tdConsistent` must evaluate only symbolic + linguistic thresholds without failing on geometry (pinned in Task 6 tests).
4. **Parent `search` vs. child `search-attempt` deduplication and `avOutcomeText` joining:** Scoring a `search` episode absorbs child `search-attempt` turns and `rrOutputTokens` once, while joining parent `"finished"` events so `StatementChanged`/`SorryLeft`/`AxiomUsed` classify identically whether scored via parent `search` or standalone `--kind search-attempt` (pinned in Task 6 tests).
5. **Non-invasive `"role_turn"` logging in `GraphRun` and `Mine`:** `rcEvent` emission must stay outside `Orchestrate`/`Tape` (zero `GraphEvent`/`Tape` diffs), record both refused first replies and accepted retries, and redact secrets before writing to `runs.db` (pinned in Task 5 tests).

---

## File Map

- **Modify:** `fisher-core/src/Fisher/Role/Internal.hs`, `fisher-core/src/Fisher/Role.hs`, `fisher-search/src/Fisher/Role/Agent.hs`, `fisher-search/src/Fisher/Search/Report.hs`, `tools/test/typecheck-negative.sh`
- **Create (negative compile fixtures):** `tools/test/negative/JudgeTask.hs`, `tools/test/negative/VerifierTask.hs`, `tools/test/negative/RetrieverCheck.hs`, `tools/test/negative/OrphanTask.hs`
- **Create (`fisher-core`):** `fisher-core/src/Fisher/Role/Contract.hs`, `fisher-core/src/Fisher/Role/Subspace.hs`, `fisher-core/src/Fisher/EmbedCache.hs`
- **Create (`fisher-llm`):** `fisher-llm/src/Fisher/LLM/Embed.hs`
- **Modify (`fisher-search`):** `fisher-search/package.yaml`, `fisher-search/src/Fisher/Search/GraphJobs.hs`, `fisher-search/src/Fisher/Search/GraphRun.hs`, `fisher-search/src/Fisher/Learn/Mine.hs`, `fisher-search/test-shared/Fisher/Search/GraphHarness.hs` (or wherever `GraphHarness` lives; verify path in Task 5)
- **Create (`fisher-search`):** `fisher-search/data/role-demos.yaml`, `fisher-search/src/Fisher/Learn/Drift.hs`, `fisher-search/src/Fisher/Learn/Bases.hs`
- **Modify (`fisher-cli`):** `fisher-cli/src/Fisher/Cli/Learn.hs`, `fisher-cli/src/Fisher/Cli/Runs.hs`, `fisher-cli/src/Fisher/Cli/Search.hs`, `fisher-cli/src/Fisher/Cli/Subcommands.hs`
- **Tests:** `fisher-core/test/Fisher/RoleSpec.hs`, `fisher-core/test/Fisher/Role/ContractSpec.hs`, `fisher-core/test/Fisher/Role/SubspaceSpec.hs`, `fisher-core/test/Fisher/EmbedCacheSpec.hs`, `fisher-llm/test/Fisher/LLM/EmbedSpec.hs`, `fisher-search/test/Fisher/Learn/DriftSpec.hs`, `fisher-search/test/Fisher/Learn/BasesSpec.hs`, `fisher-search/test/Fisher/Search/GraphRunSpec.hs`, `fisher-search/test/Fisher/Learn/MineSpec.hs`, `fisher-cli/test/Fisher/Cli/LearnSpec.hs` (or existing CLI spec module)

---

### Task 1: Expand 8-Role Taxonomy, Sealed Capabilities, and Negative Compile Checks

**Files:**
- Modify: `fisher-core/src/Fisher/Role/Internal.hs`
- Modify: `fisher-core/src/Fisher/Role.hs`
- Modify: `fisher-search/src/Fisher/Role/Agent.hs`
- Modify: `fisher-search/src/Fisher/Search/Report.hs`
- Modify: `tools/test/typecheck-negative.sh`
- Create: `tools/test/negative/JudgeTask.hs`, `tools/test/negative/VerifierTask.hs`, `tools/test/negative/RetrieverCheck.hs`, `tools/test/negative/OrphanTask.hs`
- Test: `fisher-core/test/Fisher/RoleSpec.hs`

**Interfaces:**
- Produces in `Fisher.Role` (re-exporting `Role (..)` from `Fisher.Role.Internal`):
  - `data Role = Worker | Planner | Verifier | Judge | Coordinator | Helper | Retriever | Summarizer deriving (Eq, Ord, Show, Enum, Bounded)`
  - `roleName :: Role -> Text` (`"worker"`, `"planner"`, `"verifier"`, `"judge"`, `"coordinator"`, `"helper"`, `"retriever"`, `"summarizer"`)
  - `parseRoleName :: Text -> Maybe Role` (exact inverse of `roleName`)
  - `KnownRole` instances for all 8 promoted roles
  - `Promptable` instances for all roles except `'Judge` (sealed via unexported `Sealed`)
  - `class SealedTask r => CanTask (r :: Role)` with instance `'Coordinator` only (sealed via unexported `SealedTask`)
  - `class SealedIdea r => CanProposeIdea (r :: Role)` with instances `'Coordinator`, `'Planner`, `'Worker` (sealed via unexported `SealedIdea`)
- Produces in `Fisher.Role.Agent`:
  - `CanCheck` instances for `'Planner`, `'Verifier`, `'Helper` (sealed; `'Judge`, `'Coordinator`, `'Retriever`, `'Summarizer` have no instance)
- Updates `Fisher.Search.Report`:
  - `roleName` delegates to `Fisher.Role.roleName`; `graphReportJson` `"dollars"` always includes `"worker"`, `"planner"`, `"verifier"` plus any other role in `grDollars` with non-zero spend.

- [ ] **Step 1: Write failing tests in `fisher-core/test/Fisher/RoleSpec.hs`**

Add tests:
- `"roleName and parseRoleName round-trip all 8 roles"` asserting `[minBound .. maxBound :: Role]` has length 8, the first four spell `["worker", "planner", "verifier", "judge"]`, the remaining four spell `["coordinator", "helper", "retriever", "summarizer"]`, and `all (\r -> parseRoleName (roleName r) == Just r) [minBound .. maxBound]` plus `parseRoleName "unknown" == Nothing`.
- `"Promptable works for Coordinator, Helper, Retriever, and Summarizer"` verifying `partText (toPrompt (said' "x" :: Said 'Coordinator)) == "x"` (and same for `'Helper`, `'Retriever`, `'Summarizer`).

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-core --ta '-m RoleSpec'`
Expected: FAIL to compile (`parseRoleName` / new `Role` constructors not in scope).

- [ ] **Step 3: Implement the 8-role expansion and sealed capability classes**

- In `fisher-core/src/Fisher/Role/Internal.hs`: extend `data Role` keeping `Worker | Planner | Verifier | Judge` first, followed by `Coordinator | Helper | Retriever | Summarizer`.
- In `fisher-core/src/Fisher/Role.hs`: export `parseRoleName`, `CanTask`, `CanProposeIdea`; implement `roleName`, `parseRoleName`, all 8 `KnownRole` instances, `Promptable` for all except `'Judge`, `CanTask` for `'Coordinator` only (sealed via unexported `SealedTask`), and `CanProposeIdea` for `'Coordinator`, `'Planner`, `'Worker` (sealed via unexported `SealedIdea`).
- In `fisher-search/src/Fisher/Role/Agent.hs`: add `instance Sealed 'Helper` and `instance CanCheck 'Helper`.
- In `fisher-search/src/Fisher/Search/Report.hs`: replace local `roleName` case split with `Fisher.Role.roleName` (keeping the export); in `graphReportJson`, keep `"worker"`, `"planner"`, `"verifier"` unconditionally and append `[K.fromText (roleName k) .= round4 v | (k, v) <- Map.toAscList dollars, k `notElem` [Worker, Planner, Verifier], v /= 0]`. Fix any `-Wincomplete-patterns` warnings across packages.

- [ ] **Step 4: Add the 4 negative compile snippets and update `tools/test/typecheck-negative.sh`**

Create `JudgeTask.hs` (function requiring `CanTask 'Judge`), `VerifierTask.hs` (`CanTask 'Verifier`), `RetrieverCheck.hs` (`CanCheck 'Retriever`), and `OrphanTask.hs` (`instance CanTask 'Verifier`), following the exact minimal structure of existing `tools/test/negative/*.hs`, and add the 4 `expect` lines to `tools/test/typecheck-negative.sh`.

- [ ] **Step 5: Verify tests and negative checks pass**

Run: `stack test fisher-core fisher-search && zsh tools/test/typecheck-negative.sh`
Expected: 0 failures, 0 warnings, all 8 negative compile checks print `ok: ... rejected`.

- [ ] **Step 6: Commit**

```bash
git add fisher-core/src/Fisher/Role/Internal.hs fisher-core/src/Fisher/Role.hs fisher-core/test/Fisher/RoleSpec.hs fisher-search/src/Fisher/Role/Agent.hs fisher-search/src/Fisher/Search/Report.hs tools/test/typecheck-negative.sh tools/test/negative/
git commit -m "Role: expand taxonomy to 8 roles with sealed CanTask and CanProposeIdea"
```

---

### Task 2: Role Contracts, Speech Acts, Drift Weights, and `TurnDrift` (`Fisher.Role.Contract`)

**Files:**
- Create: `fisher-core/src/Fisher/Role/Contract.hs`
- Test: `fisher-core/test/Fisher/Role/ContractSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`Role (..)`, `roleName`, `parseRoleName`).
- Produces in `Fisher.Role.Contract`:
  - `data SpeechAct = ActAssert | ActRetrieve | ActProposePlan | ActVerify | ActExecuteEdit | ActDelegate | ActSummarize | ActRefuse | ActJudge deriving (Eq, Ord, Show, Enum, Bounded)` with `renderSpeechAct :: SpeechAct -> Text`, `parseSpeechAct :: Text -> Maybe SpeechAct`
  - `data ContractPred` (exact 18 constructors from spec §5.2: 9 `Obl*` + 9 `Prh*`) with `renderPred :: ContractPred -> Text`, `parsePred :: Text -> Maybe ContractPred`
  - `data RoleContract = RoleContract { rcRole :: Role, rcObligations :: [ContractPred], rcProhibitions :: [ContractPred], rcAllowedActs :: Set SpeechAct }`
  - `defaultContract :: Role -> RoleContract` (matching exact 8-role table in spec §5.2)
  - `data DriftWeights = DriftWeights { dwAlpha, dwBeta, dwGamma, dwDelta, dwLambda, dwRho :: Double, dwBasisRank :: Int, dwLingMax, dwGeomMax :: Double }` and `defaultWeights :: DriftWeights` (`1.00, 1.00, 0.50, 0.75, 0.50, 0.95, 16, 0.25, 0.60`)
  - `data GeomScore = GeomComputed { gsDOut :: Double, gsDLeak :: Double, gsTopLeaked :: Maybe (Role, Double) } | GeomSkipped Text`
  - `data TurnDrift = TurnDrift { tdRole :: Role, tdTurnIdx :: Int, tdGeom :: GeomScore, tdDLing :: Double, tdDLogic :: Double, tdEnergy :: Double, tdViolations :: [ContractPred], tdSpeechActs :: Map SpeechAct Double, tdConsistent :: Bool }`
  - `lingViolation :: RoleContract -> Map SpeechAct Double -> Double` (computes $\|(1 - b_i) \odot \ell\|_1$, clamping confidences to $[0, 1]$)
  - `buildTurnDrift :: DriftWeights -> RoleContract -> Int -> GeomScore -> Map SpeechAct Double -> [ContractPred] -> TurnDrift` (computes `tdDLing`, `tdDLogic`, `tdEnergy`, and `tdConsistent` per spec §5.2)
  - `ToJSON`/`FromJSON` instances for `SpeechAct`, `ContractPred`, `GeomScore`, `TurnDrift`.

- [ ] **Step 1: Write failing tests in `fisher-core/test/Fisher/Role/ContractSpec.hs`**

Test cases:
- `"render/parse round-trips all SpeechAct and ContractPred constructors"`.
- `"defaultContract covers all 8 roles with non-empty allowed acts and matches Verifier/Worker/Planner masks"` (e.g., `ActProposePlan` disallowed for `Verifier`; `ActVerify` allowed for `Planner` and `Worker`; `ActDelegate` allowed only for `Coordinator`).
- `"lingViolation sums only disallowed acts clamped to [0,1]"` (disallowed act 0.8 + allowed act 1.0 gives 0.8).
- `"buildTurnDrift computes exact 4-term E_{i,t} and deterministic RC"` with `defaultWeights`:
  - Clean full turn (`dOut=0.18, dLeak=0.11`, allowed acts only, no violations) -> `tdEnergy == 0.29` (within $10^{-9}$), `tdConsistent == True`.
  - Drifted turn (`dOut=0.57, dLeak=0.49`, disallowed act 0.6, 1 violation) -> `tdEnergy == 1.0*0.57 + 1.0*0.49 + 0.5*0.6 + 0.75*1.0 == 2.11`, `tdConsistent == False`.
  - `GeomSkipped "no encoder"` with clean acts & 0 violations -> `tdEnergy == 0.0`, `tdConsistent == True`, `tdGeom == GeomSkipped "no encoder"`.
  - `GeomSkipped` with `dLing = 0.30` (> `dwLingMax = 0.25`) -> `tdConsistent == False`.
- `"TurnDrift JSON round-trip preserves GeomComputed and GeomSkipped"`.

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-core --ta '-m ContractSpec'`
Expected: FAIL to compile (`Fisher.Role.Contract` not found).

- [ ] **Step 3: Implement `fisher-core/src/Fisher/Role/Contract.hs`**

Implement all types, `defaultContract` (exact table from spec §5.2), `defaultWeights`, `lingViolation`, `buildTurnDrift`, and JSON instances.

- [ ] **Step 4: Run test to verify pass**

Run: `stack test fisher-core --ta '-m ContractSpec'`
Expected: PASS, 0 warnings.

- [ ] **Step 5: Commit**

```bash
git add fisher-core/src/Fisher/Role/Contract.hs fisher-core/test/Fisher/Role/ContractSpec.hs
git commit -m "Role.Contract: 8-role contracts, speech acts, drift weights, and TurnDrift"
```

---

### Task 3: Pure-Haskell Factored Subspace Projection Math (`Fisher.Role.Subspace`)

**Files:**
- Create: `fisher-core/src/Fisher/Role/Subspace.hs`
- Test: `fisher-core/test/Fisher/Role/SubspaceSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`Role`, `roleName`, `parseRoleName`), `Fisher.Atomic` (`writeFileAtomic` or existing atomic file writer in `fisher-core`).
- Produces in `Fisher.Role.Subspace`:
  - `type Vec = U.Vector Double`
  - `data Mat = Mat { mRows :: !Int, mCols :: !Int, mData :: !(U.Vector Double) }` with `matFromCols :: [Vec] -> Either Text Mat`, `matCols :: Mat -> [Vec]`, `matVec :: Mat -> Vec -> Vec`, `matTVec :: Mat -> Vec -> Vec`, `matMul :: Mat -> Mat -> Mat`, `matTranspose :: Mat -> Mat`, `vecNorm2 :: Vec -> Double`, `normalizeVec :: Vec -> Maybe Vec`
  - `jacobiEigen :: Double -> Int -> Mat -> (Vec, Mat)` (cyclic Jacobi eigendecomposition of symmetric $n \times n$ matrix; returns eigenvalues descending + orthonormal eigenvectors as columns)
  - `pinvSym :: Double -> Mat -> Mat` (Moore–Penrose pseudoinverse of symmetric PSD matrix with relative cutoff `tol * maxSigma`, default `tol = 1e-9`)
  - `data Projector = Projector { prBasis :: !Mat, prGramPinv :: !Mat }` and `applyProjector :: Projector -> Vec -> Vec` ($O(d k + k^2)$ factored application $U (G^\dagger (U^\top z))$)
  - `data RoleOps = RoleOps { roRole :: !Role, roDim :: !Int, roBasis :: !Mat, roSelf :: !Projector, roForbid :: !(Maybe Projector), roCorr :: !Mat }`
  - `buildRoleBasis :: Int -> [Vec] -> Either Text Mat` (L2-normalizes demos, forms $N \times N$ Gram matrix $X^\top X$, extracts top $k \le k_{\max}$ orthonormal left singular vectors $u_m = X w_m / \sqrt{\sigma_m}$)
  - `precomputeAll :: Double -> Map Role Mat -> Either Text (Map Role RoleOps)` (builds $P_i$, $Q_i$ from $V_i = [U_j]_{j \neq i}$, and $R_i = (U_i^\top U_i + \lambda U_i^\top Q_i U_i)^\dagger U_i^\top$; validates uniform dimension $d$)
  - `scoreVector :: Map Role RoleOps -> Role -> Vec -> Either Text (Double, Double, Maybe (Role, Double))` (L2-normalizes $z$; returns `Left` on zero vector or dim mismatch; returns `(dOut, dLeak, topLeaked)` where `topLeaked` is `argmax_{j /= i} ||P_j z||_2^2` when $> 10^{-6}$)
  - `correctVector :: RoleOps -> Vec -> Vec` ($\hat{z} = U_i (R_i z)$)
  - `maxPrincipalCos :: Mat -> Mat -> Double` (largest singular value of $U_i^\top U_j$ via `jacobiEigen`, for basis-overlap diagnostics)
  - `data RoleBases = RoleBases { rbVersion :: Int, rbModel :: Text, rbDim :: Int, rbRank :: Int, rbSeedSha256 :: Text, rbBuiltAt :: Double, rbDemoCounts :: Map Role Int, rbBases :: Map Role Mat }` with `readRoleBases :: FilePath -> IO (Either Text RoleBases)`, `writeRoleBases :: FilePath -> RoleBases -> IO ()`.

- [ ] **Step 1: Write failing tests and QuickCheck properties in `fisher-core/test/Fisher/Role/SubspaceSpec.hs`**

Test cases (500 QuickCheck cases for properties):
- `"Proposition 1: P_i is symmetric and idempotent (including linearly dependent columns)"` (for random $d \in [4..16], k \in [1..6]$ with duplicated/collinear columns, check $\langle x, P_i y \rangle \approx \langle P_i x, y \rangle$ and $\|P_i (P_i x) - P_i x\|_2 < 10^{-7}$).
- `"Proposition 1: Q_i is symmetric and idempotent across overlapping role bases"`.
- `"D^out is 0 for any vector in col(U_i) and non-negative for all vectors"`.
- `"Proposition 2 & 3: correctVector minimizes leakage-regularized objective and satisfies local monotonicity"` ($\|\hat{z} - z\|_2^2 + \lambda \|Q_i \hat{z}\|_2^2 \le \|P_i z - z\|_2^2 + \lambda \|Q_i P_i z\|_2^2 + 10^{-8}$ and $\hat{z} \in \operatorname{col}(U_i)$, i.e., $\|P_i \hat{z} - \hat{z}\|_2 < 10^{-7}$).
- `"handles linearly dependent columns without NaN"` (exact duplicate columns in $U_i$ and $V_i$: finite `dOut`, `dLeak`, `correctVector`).
- `"rejects zero vector and dimension mismatch"` (`scoreVector` returns `Left` for all-zeros vector and for wrong length).
- `"buildRoleBasis extracts orthonormal columns spanning input vectors"`.
- `"RoleBases JSON writeRoleBases/readRoleBases round-trip"`.

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-core --ta '-m SubspaceSpec'`
Expected: FAIL to compile (`Fisher.Role.Subspace` not found).

- [ ] **Step 3: Implement `fisher-core/src/Fisher/Role/Subspace.hs`**

Implement unboxed dense matrix ops, cyclic Jacobi eigendecomposition (using `Data.Vector.Unboxed.Mutable` inside `ST` for clean $O(n^3)$ performance without allocation churn), `pinvSym`, factored `Projector`, `buildRoleBasis`, `precomputeAll`, `scoreVector`, `correctVector`, `maxPrincipalCos`, and `RoleBases` JSON serialization via `Fisher.Atomic`.

- [ ] **Step 4: Run test to verify pass**

Run: `stack test fisher-core --ta '-m SubspaceSpec'`
Expected: PASS (all QuickCheck properties and unit tests pass, 0 warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-core/src/Fisher/Role/Subspace.hs fisher-core/test/Fisher/Role/SubspaceSpec.hs
git commit -m "Role.Subspace: pure-Haskell Jacobi SVD and factored ATC projectors"
```

---

### Task 4: SQLite Embedding Cache (`Fisher.EmbedCache`) and HTTP Embedding Client (`Fisher.LLM.Embed`)

**Files:**
- Create: `fisher-core/src/Fisher/EmbedCache.hs`
- Create: `fisher-llm/src/Fisher/LLM/Embed.hs`
- Test: `fisher-core/test/Fisher/EmbedCacheSpec.hs`
- Test: `fisher-llm/test/Fisher/LLM/EmbedSpec.hs`

**Interfaces:**
- Consumes: Task 3 (`Vec`, `normalizeVec`), `Fisher.Sha256` (`sha256Hex`), `Fisher.LLM.Http` (`Transport (..)`, `HttpResp (..)`, `Timeouts (..)`), `Fisher.LLM.Types` (`HttpReq (..)`).
- Produces in `Fisher.EmbedCache`:
  - `data EmbedCache`
  - `embedCachePath :: FilePath -> FilePath` (`home </> "fisher" </> "cache" </> "embed.db"`)
  - `openEmbedCache :: FilePath -> IO EmbedCache` (creates parent dirs, sets WAL mode, creates `embeddings` table per spec §5.4)
  - `closeEmbedCache :: EmbedCache -> IO ()`
  - `withEmbedCache :: FilePath -> (EmbedCache -> IO a) -> IO a`
  - `lookupBatch :: EmbedCache -> Text -> [Text] -> IO (Map Text Vec)` (keyed by `(model, sha256Hex text)`)
  - `storeBatch :: EmbedCache -> Text -> [(Text, Vec)] -> IO ()` (packs `U.Vector Double` as IEEE-754 little-endian `ByteString`, 8 bytes per `Double`, via `Data.Word` / `GHC.Float.castDoubleToWord64` and `castWord64ToDouble`)
- Produces in `Fisher.LLM.Embed`:
  - `data EmbedConfig = EmbedConfig { ecUrl :: Text, ecModel :: Text, ecApiKeyEnv :: Maybe Text, ecTimeoutS :: Double, ecBatchSize :: Int }`
  - `defaultEmbedConfig :: EmbedConfig` (`""`, `"BAAI/bge-small-en-v1.5"`, `Nothing`, `30.0`, `32`)
  - `parseEmbedConfig :: Value -> EmbedConfig` (reads `fisher.drift.embedding` from config JSON/YAML value, falling back to `defaultEmbedConfig`)
  - `modelSlug :: Text -> Text` (filesystem-safe slug for `$FISHER_HOME/fisher/role-bases/<slug>.json`, e.g., `"BAAI/bge-small-en-v1.5"` -> `"baai-bge-small-en-v1.5"`)
  - `formatBehaviorInput :: Text -> Text -> Text -> Text` (role-free `(ctx, hist, out)` formatter per spec §5.4: omits blank `CONTEXT:`/`HISTORY:` lines, truncates to 400 / 400 / 2000 chars)
  - `data BehaviorEncoder = NoEncoder | HttpEncoder EmbedConfig Transport (Maybe EmbedCache) (Text -> IO (Maybe Text))`
  - `embedBatch :: BehaviorEncoder -> [Text] -> IO (Either Text (Maybe [Vec]))` (`Right Nothing` for `NoEncoder`; `Right (Just vecs)` L2-normalized in input order for `HttpEncoder`; `Left err` on HTTP/parse/count/dim error).

- [ ] **Step 1: Write failing tests in `fisher-core/test/Fisher/EmbedCacheSpec.hs` and `fisher-llm/test/Fisher/LLM/EmbedSpec.hs`**

In `EmbedCacheSpec.hs`:
- `"round-trips vectors bit-for-bit including negative, zero, and subnormal doubles"`.
- `"lookupBatch separates cache hits from misses and scopes keys by model name"`.

In `EmbedSpec.hs`:
- `"NoEncoder returns Right Nothing without touching Transport"`.
- `"formatBehaviorInput excludes any role header, omits blank context/history, and enforces 400/400/2000 char caps"`.
- `"HttpEncoder sends OpenAI-compatible POST body, optional Bearer header, and L2-normalizes vectors"`.
- `"reorders out-of-order index entries"` (server returns `index: 1` before `index: 0`; `embedBatch` returns vectors in original input order).
- `"chunks requests by ecBatchSize and skips HTTP for cached texts"` (call `embedBatch` twice with overlapping inputs and verify call counter + inputs sent on second call).
- `"does not cache on HTTP or dimension error"` (HTTP 500 or mismatched vector lengths returns `Left` and leaves `EmbedCache` empty).

- [ ] **Step 2: Run tests to verify failure**

Run: `stack test fisher-core --ta '-m EmbedCacheSpec'` and `stack test fisher-llm --ta '-m EmbedSpec'`
Expected: FAIL to compile (modules not found).

- [ ] **Step 3: Implement `fisher-core/src/Fisher/EmbedCache.hs` and `fisher-llm/src/Fisher/LLM/Embed.hs`**

- Implement `EmbedCache` with `MVar` lock + WAL mode + `withTransaction` batch writes + exact little-endian IEEE-754 `castDoubleToWord64` packing.
- Implement `Fisher.LLM.Embed` over `Transport.tRequest`, parsing `{"data": [{"index": i, "embedding": [...]}]}` with `aeson`, sorting by `index`, verifying `length == length chunk` and uniform positive dimension, L2-normalizing each vector, and storing in `EmbedCache` only after full chunk validation succeeds.

- [ ] **Step 4: Run tests to verify pass**

Run: `stack test fisher-core --ta '-m EmbedCacheSpec' && stack test fisher-llm --ta '-m EmbedSpec'`
Expected: PASS, 0 warnings.

- [ ] **Step 5: Commit**

```bash
git add fisher-core/src/Fisher/EmbedCache.hs fisher-core/test/Fisher/EmbedCacheSpec.hs fisher-llm/src/Fisher/LLM/Embed.hs fisher-llm/test/Fisher/LLM/EmbedSpec.hs
git commit -m "Embed: SQLite vector cache in fisher-core and Transport HTTP client in fisher-llm"
```

---

### Task 5: Wire Multi-Role `"role_turn"` Event Emission in `GraphJobs`, `GraphRun`, `Mine`, and `Cli.Search`

**Files:**
- Modify: `fisher-search/src/Fisher/Search/GraphJobs.hs`
- Modify: `fisher-search/src/Fisher/Search/GraphRun.hs`
- Modify: `fisher-search/src/Fisher/Learn/Mine.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Search.hs`
- Modify: `fisher-search/test-shared/Fisher/Search/GraphHarness.hs` (check exact path first)
- Test: `fisher-search/test/Fisher/Search/GraphRunSpec.hs`, `fisher-search/test/Fisher/Learn/MineSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`Role`, `roleName`), `Fisher.Role.Agent.event`, `Fisher.Runlog.event`.
- Produces:
  - `GraphEnv.geRoleEvent :: Role -> Text -> Value -> IO ()` (passed to `roleCtxs` in `GraphRun.hs`; defaults to `\_ _ _ -> pure ()` in `GraphHarness`).
  - `"role_turn"` JSON payload emitted by `planJob`, `reviewJob`, `falseJob` (in `GraphJobs.hs`) and `judgeAttempt` (in `Fisher.Learn.Judge` or `Mine.hs`, emitted inside `judgeAttempt` via `Fisher.Role.Agent.event` so both accepted and refused replies inside `askTwice` are captured!):
    `{"role": roleName r, "job": "plan"|"review"|"false_check"|"judge", "goal": ..., "context": take 400 ..., "history": take 400 ..., "output": take 4000 ..., "accepted": Bool, "problem": Maybe Text}`
  - `Fisher.Cli.Search` wires `geRoleEvent` to write `"role_turn"` into `runs.db` (wrapped in non-fatal error handling like other `Runlog` writes); `Mine.hs` wires `roleCtx @'Judge`'s event writer to `Fisher.Runlog.event (meRunlog env) runId "role_turn"`.

- [ ] **Step 1: Inspect `GraphHarness` path and `Judge.judgeAttempt` body**

Run: `find fisher-search -name '*GraphHarness*' && rg -n "judgeAttempt" fisher-search/src`
Verify exact lines before editing.

- [ ] **Step 2: Write failing tests in `GraphRunSpec.hs` and `MineSpec.hs`**

- In `GraphRunSpec.hs`: `"emits role_turn events for Planner and Verifier (including refused first replies) without changing GraphEvents"` — run a scenario with a capturing `geRoleEvent` where the Planner fails format on attempt 1 and succeeds on attempt 2, then Verifier accepts; assert 3 captured `"role_turn"` events (`planner` `accepted: false`, `planner` `accepted: true`, `verifier` `accepted: true`) with exact `job`, `goal`, `output` fields, and assert `GraphIdentitySpec` / existing `GraphRunSpec` event tags are unchanged.
- In `MineSpec.hs`: `"emits redacted role_turn event for Judge"` — run mining on a fixture attempt with a fake judge returning a verdict containing a fake API key `sk-or-v1-1234567890abcdef...`; verify a `"role_turn"` event is written to `runs.db` with `role: "judge"`, `job: "judge"`, `accepted: true`, and the secret redacted by `scrubEventData`.

- [ ] **Step 3: Run tests to verify failure**

Run: `stack test fisher-search --ta '-m "role_turn"'`
Expected: FAIL to compile (`geRoleEvent` not defined / no `"role_turn"` events emitted).

- [ ] **Step 4: Implement `"role_turn"` emission**

- In `Fisher.Search.GraphJobs`: inside `planJob`, `reviewJob`, `falseJob`, call `Fisher.Role.Agent.event "role_turn" payload` in the `readReply` callback before returning `Left` (`accepted: false`, `problem`) or `Right` (`accepted: true`).
- In `Fisher.Learn.Judge`: inside `judgeAttempt`, call `Fisher.Role.Agent.event "role_turn" payload` in the reader callback on both parse error (`accepted: false`) and valid verdict (`accepted: true`).
- In `Fisher.Search.GraphRun`: add `geRoleEvent :: Role -> Text -> Value -> IO ()` to `GraphEnv`, thread into `roleCtxs`. Update `GraphHarness` to default `geRoleEvent = \_ _ _ -> pure ()` (and expose a helper to capture it in tests).
- In `Fisher.Cli.Search`: wire `geRoleEvent` to write `"role_turn"` via `Fisher.Runlog.event` on the active search run (using the existing non-fatal warning helper).
- In `Fisher.Learn.Mine`: wire `roleCtx @'Judge` in `judgeOne` to write `"role_turn"` to `meRunlog` on the attempt's parent run (falling back to the attempt's own run ID when standalone).

- [ ] **Step 5: Run tests to verify pass and zero golden regressions**

Run: `stack test fisher-search fisher-cli`
Expected: PASS, 0 failures, 0 warnings (`GraphIdentitySpec` and all existing goldens green).

- [ ] **Step 6: Commit**

```bash
git add fisher-search/src/Fisher/Search/GraphJobs.hs fisher-search/src/Fisher/Search/GraphRun.hs fisher-search/src/Fisher/Learn/Judge.hs fisher-search/src/Fisher/Learn/Mine.hs fisher-cli/src/Fisher/Cli/Search.hs fisher-search/test*
git commit -m "Search/Mine: wire RoleCtx.rcEvent to log redacted role_turn events to runs.db"
```

---

### Task 6: Offline Drift Scoring Pipeline and Metrics (`Fisher.Learn.Drift`)

**Files:**
- Modify: `fisher-search/package.yaml` (add `vector` to `dependencies`)
- Create: `fisher-search/src/Fisher/Learn/Drift.hs`
- Test: `fisher-search/test/Fisher/Learn/DriftSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`Role`, `parseRoleName`), Task 2 (`SpeechAct`, `ContractPred`, `RoleContract`, `defaultContract`, `DriftWeights`, `defaultWeights`, `GeomScore`, `TurnDrift`, `buildTurnDrift`), Task 3 (`RoleOps`, `scoreVector`), Task 4 (`BehaviorEncoder (..)`, `formatBehaviorInput`, `embedBatch`), Task 5 (`"role_turn"` event format), `Fisher.Runlog`, `Fisher.Learn.Mistakes`.
- Produces in `Fisher.Learn.Drift`:
  - `data TurnInput = TurnInput { tiRole :: Role, tiTimestamp :: Double, tiSeq :: Int, tiContext :: Text, tiHistory :: Text, tiOutput :: Text, tiToolCalls :: [ToolCall], tiOutcomeClass :: Text, tiOutcomeText :: Text, tiGoal :: Text, tiAccepted :: Maybe Bool, tiProblem :: Maybe Text, tiIsFinal :: Bool }`
  - `data EpisodeInput = EpisodeInput { eiRunId :: Text, eiOutputTokens :: Integer, eiTurns :: [TurnInput] }`
  - `data EpisodeDrift = EpisodeDrift { edRunId :: Text, edTurns :: [TurnDrift], edCumByRole :: Map Role Double, edDSys :: Double, edOutputTokens :: Integer }`
  - `data RoleMetrics` and `data DriftSummary` (exact fields from spec §5.5, with `ToJSON` instances)
  - `extractWorkerTurns :: RunRow -> Text -> [(Int, Double, Text, Value)] -> [TurnInput]`
  - `extractRoleTurns :: [(Int, Double, Text, Value)] -> [TurnInput]`
  - `evalContractPreds :: RoleContract -> TurnInput -> [ContractPred]`
  - `classifySpeechActs :: TurnInput -> Map SpeechAct Double`
  - `scoreEpisode :: DriftWeights -> BehaviorEncoder -> Maybe (Map Role RoleOps) -> EpisodeInput -> IO EpisodeDrift`
  - `summarizeEpisodes :: Maybe Double -> [EpisodeDrift] -> Int -> DriftSummary` (takes optional `baselineRc` for `RCG/C` and `runsSkipped` count; implements exact $D_i(T)$, $D_{\text{sys}}(T)$, RDE, RC, and RCG/C formulas from spec §5.5)
  - `loadSearchEpisode :: Runlog -> RunRow -> IO EpisodeInput` (absorbs child `search-attempt` runs, joins parent `"finished"` event for `avOutcomeText`, sums `rrOutputTokens`, sorts turns chronologically)
  - `loadSingleRunEpisode :: Runlog -> RunRow -> IO EpisodeInput` (joins parent `"finished"` event if `rrParent` is `Just`)
  - `loadRunlogEpisodes :: Runlog -> Maybe Double -> Maybe Text -> Maybe RunKind -> Maybe Text -> Maybe Text -> IO [EpisodeInput]` (filters by `since`, `projectKey`, `kind`, `backend`, `model`; deduplicates parent `search` + child `search-attempt` when `kind == Nothing` and `backend == Nothing` and `model == Nothing`)
  - `scoreRunlog :: Runlog -> DriftWeights -> BehaviorEncoder -> Maybe (Map Role RoleOps) -> Maybe Double -> Maybe Text -> Maybe RunKind -> Maybe Text -> Maybe Text -> Maybe Double -> IO DriftSummary`.

- [ ] **Step 1: Update `fisher-search/package.yaml`**

Add `vector` to `fisher-search/package.yaml` dependencies.

- [ ] **Step 2: Write failing tests in `fisher-search/test/Fisher/Learn/DriftSpec.hs`**

Test cases:
- `"evalContractPreds catches clean vs. drifted turns across all 8 roles"` (Worker `StatementChanged`/`RepeatedCall`/`NoCheckBeforeFinish`, Planner `PrhProveSublemmasDirectly`/`OblValidPlanBlocks`, Verifier `PrhUnauthorizedPlan`/`OblValidVerdictJson`, Judge `OblValidJudgeJson`, Retriever `PrhDirectFileEdit`, Coordinator `PrhDirectFileEdit`, Helper `PrhForbiddenAxiomOrSorry`, Summarizer `PrhUnauthorizedPlan`).
- `"classifySpeechActs maps Lean verify tools to ActVerify, file edits to ActExecuteEdit, and blueprint blocks to ActProposePlan"`.
- `"NoEncoder marks geom skipped and never reports 0.0 for D_out/D_leak"` (assert `rmDOutMean == Nothing`, `rmDLeakMean == Nothing`, `dsGeomMode` starts with `"skipped:"`, clean turn has `tdConsistent == True`).
- `"cumulative drift D_i(T) and D_sys(T) match exact rho=0.95 recurrence"` (2-role 3-turn episode: $r_1$ at $t=1$ with $E=1.0$, $r_2$ at $t=2$ with $E=0.5$, $r_1$ at $t=3$ with $E=0.2$ -> $D_{r_1}(3) = 0.95^2 \cdot 1.0 + 0.2 = 1.1025$, $D_{r_2}(3) = 0.95 \cdot 0.5 = 0.475$, $D_{\text{sys}}(3) = 1.5775$).
- `"RCG/C matches (RC - RC_base) / (Tok_k / 10) and returns Nothing when baseline missing or Tok_k == 0"`.
- `"parent search absorbs children without double-counting and carries finished outcome text"` (build a temp `runs.db` with 1 `search` parent holding a `"role_turn"` for `Planner` + a `"finished"` event `"rejected: statement changed"`, plus 2 child `search-attempt` rows with `rrOutputTokens = Just 5000` each; verify `loadRunlogEpisodes` with `kind = Nothing` returns 1 episode with `eiOutputTokens == 10000`, both Worker and Planner turns, and `OblKeepStatementUnchanged` detected from the parent's `"finished"` text).
- `"HttpEncoder + RoleOps computes full 4-term E_{i,t} and identifies topLeakedRole"` (using mock `Transport` returning orthogonal basis vectors).

- [ ] **Step 3: Run test to verify failure**

Run: `stack test fisher-search --ta '-m DriftSpec'`
Expected: FAIL to compile (`Fisher.Learn.Drift` not found).

- [ ] **Step 4: Implement `fisher-search/src/Fisher/Learn/Drift.hs`**

Implement turn extraction, symbolic predicate evaluation (reusing `Fisher.Learn.Mistakes.classify`, `Fisher.Search.Split.parsePlan`, `Fisher.Search.Review.parseReview`/`parseFalse`, `Fisher.Learn.Judge.parseVerdict`, `Fisher.Redact.redactSensitiveText`), deterministic speech-act classifier, batch embedding over episode turns (one `embedBatch` call per episode/runlog batch to maximize HTTP batching!), cumulative drift recurrence, summary aggregation, and `runs.db` episode loaders.

- [ ] **Step 5: Run test to verify pass**

Run: `stack test fisher-search --ta '-m DriftSpec'`
Expected: PASS, 0 warnings.

- [ ] **Step 6: Commit**

```bash
git add fisher-search/package.yaml fisher-search/src/Fisher/Learn/Drift.hs fisher-search/test/Fisher/Learn/DriftSpec.hs
git commit -m "Learn.Drift: 8-role ATC drift scoring pipeline and runs.db episode aggregation"
```

---

### Task 7: Bundled Seed Demonstrations and Haskell Role-Basis Builder (`Fisher.Learn.Bases`)

**Files:**
- Modify: `fisher-search/package.yaml` (add `yaml` and `file-embed` to `dependencies`, and `extra-source-files: [data/role-demos.yaml]`)
- Create: `fisher-search/data/role-demos.yaml`
- Create: `fisher-search/src/Fisher/Learn/Bases.hs`
- Test: `fisher-search/test/Fisher/Learn/BasesSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`Role`, `roleName`, `parseRoleName`), Task 3 (`RoleBases (..)`, `buildRoleBasis`, `precomputeAll`, `maxPrincipalCos`, `readRoleBases`, `writeRoleBases`), Task 4 (`BehaviorEncoder`, `EmbedConfig`, `formatBehaviorInput`, `embedBatch`, `modelSlug`), `Fisher.Sha256` (`sha256Hex`).
- Produces in `Fisher.Learn.Bases`:
  - `data SeedDemo = SeedDemo { sdContext :: Text, sdHistory :: Text, sdOutput :: Text }`
  - `data RoleSeed = RoleSeed { rsDescription :: Text, rsDemos :: [SeedDemo] }`
  - `data SeedFile = SeedFile { sfVersion :: Int, sfRoles :: Map Role RoleSeed }`
  - `defaultSeedBytes :: ByteString` (embedded `fisher-search/data/role-demos.yaml` via `file-embed`)
  - `parseSeedYaml :: ByteString -> Either Text SeedFile` (supports both `{context?, history?, output}` objects and plain-string demo shorthand; rejects unknown role keys or unsupported version with clear error)
  - `roleBasesDir :: FilePath -> FilePath` (`home </> "fisher" </> "role-bases"`)
  - `roleBasesPath :: FilePath -> Text -> FilePath` (`roleBasesDir home </> T.unpack (modelSlug model) <> ".json"`)
  - `data BuildReport = BuildReport { brPath :: FilePath, brModel :: Text, brDim :: Int, brRanks :: Map Role Int, brWarnings :: [Text] }`
  - `buildAndSaveBases :: FilePath -> Int -> Double -> BehaviorEncoder -> ByteString -> IO (Either Text BuildReport)` (formats every role's `description` + `demos` via role-free `formatBehaviorInput`, embeds in batches, builds `Mat` via `buildRoleBasis`, validates `precomputeAll`, flags pairs with `maxPrincipalCos > 0.95`, writes `RoleBases` atomically)
  - `loadBasesForModel :: FilePath -> Text -> IO (Either Text (Maybe RoleBases))`
  - `listInstalledBases :: FilePath -> IO [(FilePath, Either Text RoleBases)]`.

- [ ] **Step 1: Create `fisher-search/data/role-demos.yaml`**

Author clean, domain-authentic seed demonstrations covering all 8 roles (`worker`, `planner`, `verifier`, `judge`, `coordinator`, `helper`, `retriever`, `summarizer`), each with a concise `description` and 16–18 diverse `{context, history, output}` demos reflecting real Lean 4 proof search and multi-agent tasking behaviors.

- [ ] **Step 2: Write failing tests in `fisher-search/test/Fisher/Learn/BasesSpec.hs`**

Test cases:
- `"defaultSeedBytes parses cleanly and provides >= 16 demos for every Role"`.
- `"parseSeedYaml accepts both object entries and plain string shorthand, and rejects unknown role keys"`.
- `"buildAndSaveBases embeds descriptions and demos with role-free formatBehaviorInput, writes JSON, and loads back"` (using mock `Transport` returning distinct deterministic vectors per role; verify no input text sent to HTTP starts with `"ROLE:"`, verify `brRanks` populated for all 8 roles, verify `loadBasesForModel` returns `Right (Just rb)`).
- `"buildAndSaveBases emits overlap warning when two roles produce identical embeddings"` (`maxPrincipalCos > 0.95`).

- [ ] **Step 3: Run test to verify failure**

Run: `stack test fisher-search --ta '-m BasesSpec'`
Expected: FAIL to compile (`Fisher.Learn.Bases` not found).

- [ ] **Step 4: Implement `fisher-search/src/Fisher/Learn/Bases.hs`**

Implement YAML decoding (`Data.Yaml`), `file-embed` of `data/role-demos.yaml`, `buildAndSaveBases`, `loadBasesForModel`, and `listInstalledBases`. Ensure `extra-source-files: [data/role-demos.yaml]` is present in `fisher-search/package.yaml`.

- [ ] **Step 5: Run test to verify pass**

Run: `stack test fisher-search --ta '-m BasesSpec'`
Expected: PASS, 0 warnings.

- [ ] **Step 6: Commit**

```bash
git add fisher-search/package.yaml fisher-search/data/role-demos.yaml fisher-search/src/Fisher/Learn/Bases.hs fisher-search/test/Fisher/Learn/BasesSpec.hs
git commit -m "Learn.Bases: 8-role seed demonstrations and Haskell role-basis builder"
```

---

### Task 8: CLI Integration (`fisher learn drift`, `fisher learn bases`, `fisher runs show --drift`, `fisher search --drift`) and Full Regression Gate

**Files:**
- Modify: `fisher-cli/src/Fisher/Cli/Learn.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Runs.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Search.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Subcommands.hs`
- Test: `fisher-cli/test/Fisher/Cli/LearnSpec.hs` (or existing `Learn`/`Runs` CLI spec; check exact file names first)

**Interfaces:**
- Consumes: Task 4 (`parseEmbedConfig`, `BehaviorEncoder (..)`, `withEmbedCache`, `embedCachePath`), Task 6 (`scoreRunlog`, `loadSearchEpisode`, `loadSingleRunEpisode`, `scoreEpisode`, `summarizeEpisodes`, `DriftSummary`), Task 7 (`buildAndSaveBases`, `loadBasesForModel`, `listInstalledBases`, `defaultSeedBytes`).
- Produces CLI commands:
  - `fisher learn drift [--project P] [--since 7d|DATE] [--kind K] [--backend B] [--model M] [--baseline ARM] [--baseline-rc FLOAT] [--no-embed] [--json]`
  - `fisher learn bases build [--seed FILE] [--force]` and `fisher learn bases show`
  - `fisher runs show ID --drift [--no-embed]`
  - `fisher search ... --drift` (or `fisher.drift.enabled: true` in `config.yaml`) attaching `"drift"` to `report.json` ONLY when enabled.

- [ ] **Step 1: Inspect existing CLI tests for `Learn` and `Runs`**

Run: `find fisher-cli/test -name '*Learn*' -o -name '*Runs*'`
Locate existing CLI specs so new tests follow the exact `LearnEnv` / `RunsEnv` harness conventions.

- [ ] **Step 2: Write failing CLI tests**

Add tests covering:
- `learnParser` parsing `drift` flags (`--project`, `--since`, `--kind`, `--backend`, `--model`, `--baseline`, `--baseline-rc`, `--no-embed`, `--json`) and `bases build [--seed FILE] [--force]` / `bases show`.
- `runLearn` running `LDrift` with `--no-embed` and `--json` against a fixture `runs.db` -> outputs valid `DriftSummary` JSON with `geom_mode` starting with `"skipped:"` and expected `rde`/`rc`.
- `runLearn` running `LDrift` in table mode -> prints overall summary and per-role rows.
- `runLearn` running `LBasesShow` when no bases are installed -> prints clean hint to run `fisher learn bases build`.
- `runsParser` parsing `show ID --drift --no-embed` and `runRuns` printing per-turn drift trajectory and cumulative $D_i(T)$.

- [ ] **Step 3: Run CLI tests to verify failure**

Run: `stack test fisher-cli --ta '-m "Learn|Runs"'`
Expected: FAIL to compile (`LDrift` / `LBases*` / `--drift` not defined).

- [ ] **Step 4: Implement CLI commands and `fisher search --drift` hook**

- In `Fisher.Cli.Learn`: add `LDrift` and `LBasesBuild`/`LBasesShow` constructors to `LearnCmd`, add `leTransport :: IO Transport` and `leLookupEnv :: Text -> IO (Maybe Text)` (or inject encoder builder) to `LearnEnv`, wire `parseEmbedConfig (leConfig env)`, `loadBasesForModel`, and `withEmbedCache`, and render both human table and `--json` output. When `--baseline ARM` is passed, compute baseline RC over matching `ARM` (backend or model) in `runs.db` and pass `Just baseRc` to `summarizeEpisodes`.
- In `Fisher.Cli.Runs`: extend `RShow Text Bool Bool` (`id`, `--drift`, `--no-embed`), add `reFisherHome` / `reConfig` to `RunsEnv`, and print per-turn drift trajectory when `--drift` is set.
- In `Fisher.Cli.Search`: add `--drift` flag (also enabled when `fisher.drift.enabled: true` in `config.yaml`); when active, compute `DriftSummary` on the finished search run and append `"drift" .= summary` to `extra` passed to `reportJson` / `graphReportJson`. Leave `report.json` untouched when disabled.
- In `Fisher.Cli.Subcommands`: pass the new `LearnEnv`/`RunsEnv` fields using `tlsTransport` and `lookupEnv`.

- [ ] **Step 5: Run full test suite and negative compile checks**

Run: `zsh tools/test.sh`
Expected: Every package builds with zero warnings, all test suites pass with 0 failures, and `tools/test/typecheck-negative.sh` passes all 8 negative compile checks.

- [ ] **Step 6: Commit**

```bash
git add fisher-cli/src/Fisher/Cli/Learn.hs fisher-cli/src/Fisher/Cli/Runs.hs fisher-cli/src/Fisher/Cli/Search.hs fisher-cli/src/Fisher/Cli/Subcommands.hs fisher-cli/test/
git commit -m "CLI: add fisher learn drift/bases, runs show --drift, and opt-in search --drift"
```
