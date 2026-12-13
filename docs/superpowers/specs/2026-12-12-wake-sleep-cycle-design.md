# Design: Wake/Sleep Consolidation & Between-Stage Planning Cycle

**Date:** 2026-12-12  
**Branch / Worktree:** `wake-sleep` (forked from `main` at `44b1375`)  
**Scope:** Approach 1 — Shared `Fisher.Learn.Sleep` + `Fisher.Search.StagePlan` engine powering **both** multi-stage `fisher search FILE --wake-sleep` campaigns **and** standalone/scheduled `fisher sleep` (with native `fisher cron` sleep-job execution).

---

## 1. Intent & Why

Currently, Fisher runs proof search as a single monolithic Wake pass (`fisher search`) and only mines lessons or updates learned policies once at the end (or manually via `fisher lessons mine` / `fisher learn show`). Two major opportunities are missed:

1. **Between stages of a hard proof campaign:** When a search stalls or only closes some lemmas, pausing to **Sleep** — mining lessons from the just-finished stage, promoting/retiring `.fisher/lessons.md`, updating the per-shape `Policy` and lemma `Library`, computing the stage's ATC drift scorecard, and planning the next stage's strategy (`flat` vs `--graph`, dials, ATC gate, drift threshold, goal focus) — lets the next **Wake** stage immediately capitalize on everything learned while carrying forward the kernel-verified `base.lean`.
2. **Between sessions (overnight / background):** Users working across one or more projects need a single command (`fisher sleep`) that runs the same consolidation pipeline on demand or on a `fisher cron` schedule (`--schedule "0 3 * * *"`) without wasting chat-agent tokens or shell calls.

---

## 2. Goals, Non-Goals, Anti-Goals & Constraints

### Goals
1. **Shared Sleep Consolidation Engine (`Fisher.Learn.Sleep` in `fisher-search`):**
   - Consolidates one project or `--all` projects found in `runs.db` (respecting `--since`, `--dry-run`, `--no-judge`):
     - Runs lesson mining (`Fisher.Learn.Mine.mineRun` for a specific campaign stage run, or `mineSince` for standalone/scheduled sleep) -> promotes/retires lessons -> regenerates `.fisher/lessons.md` and global lessons (preserving `Judge -> Candidate -> lessons.md` compile-time provenance and `lessons.lock`).
     - Recomputes per-shape `Policy` (`Fisher.Learn.Policy.computePolicy` + `writePolicy`) from fresh `runs.db` stats and records policy diffs.
     - Computes per-role ATC drift summary (`Fisher.Learn.Drift.scoreRunlog` in offline `NoEncoder` mode by default, or configured embedding encoder when available).
     - Writes a persistent `SleepReport` JSON digest under `$FISHER_HOME/fisher/sleep/<timestamp>.json` (atomic write, omitted on `--dry-run`).
2. **Typed, Bounded Between-Stage Planner (`Fisher.Search.StagePlan` in `fisher-search`):**
   - Given `StageContext` (cycle index, max cycles, remaining open goals, prior `StageSummary` list, latest `SleepReport`, remaining time budget in seconds, remaining USD cap, configured `maxIdleCycles`, and prior stage mode/dials):
   - Produces a typed **`StagePlan`**:
     - `spMode :: StageMode` (`StageFlat | StageGraph`)
     - `spDials :: BehaviorDials` (`curiosity`, `parallelism`, `independence`)
     - `spAtcGate :: Maybe AtcGateMode` (`off | auto | tau`)
     - `spStallRde :: Maybe Double` (`0.05..2.00`)
     - `spStageMinutes :: Int` (clamped strictly to `>= 1` and `<= remainingMinutes`)
     - `spFocusGoals :: [Text]` (subset/priority ordering of currently open goals; validated to be a subset of `scOpenGoals`)
     - `spStop :: Maybe Text` (early stop reason: `"all_goals_proved"`, `"budget_exhausted"`, `"idle_stagnation"`, or LLM-proposed `"diminishing_returns"`)
     - `spRationale :: Text`
   - **Deterministic heuristic by default (`heuristicStagePlan`):** Zero extra LLM calls, 100% offline deterministic:
     - Stops immediately if `scOpenGoals` is empty (`"all_goals_proved"`), `scRemainingSecs < 60` (`"budget_exhausted"`), `scRemainingCapUsd` exhausted (`"cap_usd_exhausted"`), `scNextCycle > scMaxCycles` (`"max_cycles_reached"`), or trailing zero-close stages reach `scMaxIdleCycles` (`"idle_stagnation"`).
     - Escalates `StageFlat -> StageGraph` when a flat stage leaves open goals unclosed and `scGraphAllowed` is True (enabling lemma decomposition).
     - Tightens `bdIndependence` (towards `DialLow` -> stricter guardrails + `atc_gate = 0.20`) and sets `spStallRde = Just 0.45` when prior stage `RDE >= 0.45` or `RC < 85.0` (canonical `0..100` percentage scale matching `DriftSummary.dsRc`; zero-turn stages yield `Nothing` so they never falsely trigger drift tightening — settled builder-check call #2); raises `bdCuriosity` when goals stall in `StageGraph` with low drift.
     - Prioritizes smaller/shorter open goals first in `spFocusGoals` (easiest lemmas first to feed the `Library`).
   - **Optional LLM-assisted planning (`--plan-llm`):** Calls the configured model once with a strict JSON Schema (`Fisher.JsonSchema.validateSchema`) + `clampStagePlan` (which ALWAYS enforces deterministic stop guards, budget/cap bounds, valid open-goal subset, and bounds on `stall_rde`/`tau`), falling back cleanly to `heuristicStagePlan` on any LLM/parse/schema error.
3. **Multi-Stage Wake/Sleep Campaign Loop (`fisher search FILE --wake-sleep`):**
   - CLI flags on `fisher search`:
     - `--wake-sleep` (enables multi-stage Wake -> Sleep -> Plan loop; refused with `--single`, `--replay`, `--record`, or `--print-facts`).
     - `--cycles N` (default `3`, positive integer `>= 1`; requires `--wake-sleep`).
     - `--stage-minutes M` (default: `max 5 (budgetMinutes / cycles)` clamped to `budgetMinutes`; requires `--wake-sleep`).
     - `--max-idle-cycles K` (default `2`, positive integer `>= 1`; stops after `K` consecutive Wake stages with 0 newly closed sorries; requires `--wake-sleep`).
     - `--plan-llm` (opt-in LLM stage planner over the heuristic; requires `--wake-sleep`).
     - **Flag compatibility (`checkGraph`, settled builder-check call #4):** `--wake-sleep` allows graph-capable flags (`--cap-usd`, `--max-depth`, `--max-splits`, `--curiosity`, `--planner-model`, `--verifier-model`, `--structured-board`) even when `--graph` is omitted (so escalated stages inherit them). `scGraphAllowed` is `True` only when the user did NOT pass `--one-per-goal` and did NOT explicitly pass non-native backends (`not raBackendsGiven || raBackends == [nativeBackend]`), guaranteeing explicit user CLI flags are never silently overridden. `scRemainingCapUsd` tracks cumulative spend across all stages when `--cap-usd` or `--graph` is set (`Nothing` when starting flat without `--cap-usd`).
   - Campaign directory layout (`--out DIR` or `~/.cache/fisher/search/<stamp>`):
     - `campaign.json` (persistent JSON report of all Wake stages, Sleep reports, `StagePlan`s, cumulative goals closed, original-goal progress, total cost, stop reason).
     - `stage-01/`, `stage-02/`, ... (each Wake stage's full run directory with `events.jsonl`, `report.json`, `base.lean`).
     - `base.lean` (at campaign root, updated atomically after each Wake stage from that stage's kernel-verified `base.lean`).
   - **Carry-forward, split progress & `--apply` safety (settled builder-check call #1):**
     - Each Wake stage `k` carries Stage `k-1`'s kernel-verified `base.lean` forward verbatim (so any unproved split sublemmas `L := by sorry` created in Stage `k-1` become open goals proved in Stage `k`).
     - Closing *any* open `sorry` (including a split sublemma) counts as progress in `ssClosedGoals` (resetting `idle_stagnation`), while `CampaignReport` records both original-file open/closed goal counts and total remaining sorries.
     - With `--apply`: write final campaign `base.lean` back over `FILE` ONLY when no declaration absent from the original `FILE` still contains `sorry` (preventing synthetic split `sorry` lemmas from ever being written back to `FILE` across stages!).
   - Each Wake stage `k`:
     - Automatically loads freshly regenerated `.fisher/lessons.md`, updated lemma `Library`, and updated `Policy` from `Sleep_{k-1}`.
     - Skips its own trailing `mineAfter` under `--wake-sleep` so in-campaign `Sleep` is the sole owner of lesson mining, passing `AskGate` and `--judge-model` into `SleepEnv` (settled builder-check call #3).
     - Applies `StagePlan` knobs (mode, dials, `atc_gate`, `stall_rde`, stage time budget, and **priority ordering** of `spFocusGoals` via `scGoalOrder`/`gcGoalOrder` — prioritizing focus goals first while still allowing idle slots to work remaining open goals, settled builder-check call #5), with **explicit user CLI flags always winning**.
4. **Standalone & Scheduled Sleep (`fisher sleep` + native `fisher cron` support):**
   - New top-level subcommand `fisher sleep [--project PATH | --all] [--since DURATION] [--dry-run] [--json] [--no-judge] [--plan-file FILE] [--schedule CRON] [--name NAME]`:
     - Default: consolidates the active/cwd project (or `--all` projects discovered in `runs.db`), prints concise summary (or pure JSON under `--json`), and saves `SleepReport` digest under `$FISHER_HOME/fisher/sleep/<timestamp>.json`.
     - `--plan-file FILE`: also reads open goals from `FILE` and includes a `StagePlan` recommendation in the output/JSON (useful for inspecting what the next Wake stage would do without launching workers).
     - `--schedule CRON` (e.g. `"0 3 * * *"` or `"24h"`): registers a cron job in `cron/jobs.json` via `Fisher.Cron.Jobs.createJob` tagged with `"fisher_kind": "sleep"` and `"sleep_opts"` (preserving upstream cron job schema compatibility!). **Scheduled target resolution (settled builder-check call #7):** when neither `--project` nor `--all` is passed with `--schedule`, pins the resolved `cwd` Lake project root at registration time if inside a Lake project, otherwise persists `"all": true` (never `"project": null` + `"all": false`, so `launchd`/`systemd` cron ticks running from `/` always succeed).
   - In `Fisher.Cli.Cron.runJob`: when `get "fisher_kind" job == Just (PStr "sleep")`, bypass `buildJobPrompt` and `newNativeShared` completely and invoke `crSleep deps sys job` directly (wired by default to run `Fisher.Cli.Sleep` with zero chat-agent overhead!).

### Non-Goals
- No `fisher-ui` Goal Board redesign or live cross-process `--resume-campaign` in this phase (`campaign.json` provides the structured artifact for future UI/resume support).
- No modification to `Judge`'s sealed compile-time provenance (`Judge` STILL has no `Promptable` or `CanTask` instance; all lessons flow through `Candidate` -> `Fisher.Learn.Lessons` -> `.fisher/lessons.md`).
- No breaking changes to existing single-stage `fisher search` behavior (when `--wake-sleep` is absent, `fisher search` runs identically to today) or existing `fisher cron` jobs (jobs without `"fisher_kind": "sleep"` run identically to today).

### Anti-Goals
- Never inject raw unvalidated `Judge` output or raw `Sleep` notes into worker prompts outside `.fisher/lessons.md` / `PromptPart` provenance.
- Never allow an LLM `StagePlan` to exceed total campaign `--budget` / `--cap-usd`, invent non-existent goal names, or override explicit user CLI flags.
- Never silently drop proofs closed in Stage `k` when transitioning to Stage `k+1`.

---

## 3. Approaches Considered

1. **Approach 1 (Selected): Shared `Fisher.Learn.Sleep` + `StagePlan` Engine powering `fisher search --wake-sleep` and `fisher sleep` (with native `fisher cron` hook)**
   - One deterministic-by-default consolidation + stage-planning engine shared by both in-search campaigns and standalone/scheduled overnight sleep.
   - *Pros:* Zero duplication, preserves sealed provenance, 100% offline-testable, zero chat-agent token waste on scheduled sleep ticks.
2. **Approach 2 (Rejected): Prompt-driven `fisher cron` job + separate campaign wrapper**
   - *Why rejected:* Wastes chat-agent tokens on every overnight sleep tick, produces unstructured markdown instead of typed `SleepReport` JSON, and duplicates logic.
3. **Approach 3 (Rejected): Full persistent `Task.Dag` campaign state machine + `fisher-ui` changes**
   - *Why rejected:* Much larger cross-package scope for a first iteration; `campaign.json` leaves the door open cleanly.

---

## 4. Detailed Architecture & Module Specifications

### 4.1 Sleep Consolidation Engine (`fisher-search`: `Fisher.Learn.Sleep`)

- **New module `fisher-search/src/Fisher/Learn/Sleep.hs`** (exposed in `fisher-search/fisher-search.cabal`):
  - **Types:**
    ```haskell
    data SleepOpts = SleepOpts
      { slSince :: !(Maybe Double)
      -- ^ POSIX timestamp cutoff (Nothing = all unmined/recent runs)
      , slRunId :: !(Maybe Text)
      -- ^ When Just rid (in-campaign Sleep), mine & drift-score that specific run;
      --   when Nothing (standalone/scheduled Sleep), mine via mineSince & score via scoreRunlog
      , slDryRun :: !Bool
      -- ^ When True, report what would be consolidated without mutating lessons/policy/sleep-digest files
      , slUseJudge :: !Bool
      -- ^ Allow LLM Judge during mining (False under --no-judge or when judge Ask is Nothing)
      , slMineLessons :: !Bool
      -- ^ False under --no-lessons
      , slUpdatePolicy :: !Bool
      -- ^ False under --no-learn
      }
      deriving (Eq, Show)

    data ProjectSleepSummary = ProjectSleepSummary
      { pssProjectKey :: !Text
      , pssProjectRoot :: !(Maybe FilePath)
      , pssMineReport :: !(Maybe MineReport)
      , pssPolicyChanges :: ![Text]
      -- ^ Human-readable policy diff lines from Fisher.Learn.Policy.policyDiff
      , pssDriftRde :: !(Maybe Double)
      -- ^ Nothing when dsTotalTurns == 0
      , pssDriftRc :: !(Maybe Double)
      -- ^ Canonical 0..100 percentage (matching DriftSummary.dsRc); Nothing when dsTotalTurns == 0
      , pssDriftTurns :: !Int
      , pssWarnings :: ![Text]
      }
      deriving (Eq, Show)

    data SleepReport = SleepReport
      { srTimestamp :: !Double
      , srDryRun :: !Bool
      , srProjects :: ![ProjectSleepSummary]
      , srDigestPath :: !(Maybe FilePath)
      }
      deriving (Eq, Show)
    ```
  - **Pure & IO Functions:**
    - `defaultSleepOpts :: SleepOpts` (`slMineLessons = True`, `slUpdatePolicy = True`, `slUseJudge = True`, `slDryRun = False`)
    - `sleepDir :: FilePath -> FilePath` (`home </> "fisher" </> "sleep"`)
    - `writeSleepReport :: FilePath -> SleepReport -> IO (Either Text FilePath)` (atomic write to `$FISHER_HOME/fisher/sleep/<iso-stamp>.json`, catching `IOException` cleanly)
    - `discoverProjectRoots :: Runlog -> Maybe Double -> IO [(Text, FilePath)]` (scans `SearchRun`/`LaunchRun` rows in `runs.db` for distinct `(projectKeyOf root, root)` pairs where `rrProject == Just root`)
    - `runProjectSleep :: SleepEnv -> SleepOpts -> (Text, FilePath) -> IO ProjectSleepSummary`:
      - Injectable `SleepEnv` (holding `seRunlog`, `seHome`, `seConfig`, `seNow`, `seDefaults :: Defaults`, `seJudge :: Maybe Ask`, `seAskGate :: Maybe AskGate`, `seEncoder :: BehaviorEncoder`, `seRoleOps :: Maybe RoleOps`) so `SleepSpec` tests every branch 100% offline!
      - Step 1 (Lessons): when `slMineLessons && not slDryRun`, run `mineRunWithGate` (when `slRunId == Just rid`) or `mineSince` (when `slRunId == Nothing`) using `seJudge` only when `slUseJudge == True` and gating Judge calls via `seAskGate` when present.
      - Step 2 (Policy): when `slUpdatePolicy`, compute fresh `Stats` (`loadStats` for project key) -> `computePolicy` against `seDefaults` -> compare against `readPolicy` via `policyDiff` -> unless `slDryRun`, `writePolicy` atomically.
      - Step 3 (Drift, settled builder-check call #6): when `slRunId == Just rid`, load & score **only** run `rid` via `loadSearchEpisode` + `scoreEpisodeWith` + `summarizeEpisodes`; when `slRunId == Nothing`, call `scoreRunlog` for `(projectKey, slSince)`. Set `pssDriftRde = if dsTotalTurns ds > 0 then Just (dsRde ds) else Nothing` and `pssDriftRc = if dsTotalTurns ds > 0 then Just (dsRc ds) else Nothing` (`0..100` percentage).
      - Errors in any single step are caught as warnings in `pssWarnings` so one broken step never crashes Sleep consolidation.
    - `runSleep :: SleepEnv -> SleepOpts -> [(Text, FilePath)] -> IO SleepReport`:
      - Runs `runProjectSleep` over each target project, writes `SleepReport` digest unless `slDryRun`, returns `SleepReport`.
    - `renderSleepReportLines :: SleepReport -> [Text]` & `ToJSON SleepReport`.

### 4.2 Between-Stage Planner (`fisher-search`: `Fisher.Search.StagePlan`)

- **New module `fisher-search/src/Fisher/Search/StagePlan.hs`** (exposed in `fisher-search/fisher-search.cabal`):
  - **Types:**
    ```haskell
    data StageMode = StageFlat | StageGraph
      deriving (Eq, Show)

    data StageSummary = StageSummary
      { ssCycle :: !Int
      , ssMode :: !StageMode
      , ssAttemptedGoals :: !Int
      , ssClosedGoals :: ![Text]
      , ssRemainingGoals :: ![Text]
      , ssElapsedSecs :: !Double
      , ssSpentUsd :: !Double
      , ssDriftRde :: !(Maybe Double)
      , ssDriftRc :: !(Maybe Double)
      }
      deriving (Eq, Show)

    data StageContext = StageContext
      { scNextCycle :: !Int
      , scMaxCycles :: !Int
      , scMaxIdleCycles :: !Int
      , scDefaultStageMinutes :: !Int
      , scRemainingSecs :: !Double
      , scRemainingCapUsd :: !(Maybe Double)
      , scOpenGoals :: ![(Text, Int)]
      -- ^ (goalName, statementCharLength) for deterministic shortest-first ordering
      , scHistory :: ![StageSummary]
      , scLastSleep :: !(Maybe ProjectSleepSummary)
      , scCurrentMode :: !StageMode
      , scCurrentDials :: !BehaviorDials
      , scGraphAllowed :: !Bool
      -- ^ False when user restricted backends to non-native only
      }
      deriving (Eq, Show)

    data StagePlan = StagePlan
      { spMode :: !StageMode
      , spDials :: !BehaviorDials
      , spAtcGate :: !(Maybe AtcGateMode)
      , spStallRde :: !(Maybe Double)
      , spStageMinutes :: !Int
      , spFocusGoals :: ![Text]
      , spStop :: !(Maybe Text)
      , spRationale :: !Text
      , spSource :: !Text
      -- ^ "heuristic" | "llm"
      }
      deriving (Eq, Show)
    ```
  - **Pure Functions:**
    - `stagePlanResponseSchema :: PyVal` (JSON Schema for optional `--plan-llm`)
    - `heuristicStagePlan :: StageContext -> StagePlan`:
      - Hard stop checks (in order):
        1. `null (scOpenGoals ctx)` -> `spStop = Just "all_goals_proved"`
        2. `scNextCycle ctx > scMaxCycles ctx` -> `spStop = Just "max_cycles_reached"`
        3. `scRemainingSecs ctx < 60` -> `spStop = Just "budget_exhausted"`
        4. `Just cap <- scRemainingCapUsd ctx, cap <= 0` -> `spStop = Just "cap_usd_exhausted"`
        5. Trailing consecutive stages in `scHistory ctx` with `null (ssClosedGoals s)` has length `>= scMaxIdleCycles ctx` -> `spStop = Just "idle_stagnation"`
      - Mode escalation: if `scCurrentMode ctx == StageFlat && scGraphAllowed ctx && not (null (scHistory ctx))` -> switch to `StageGraph` to decompose stubborn lemmas; otherwise keep `scCurrentMode ctx`.
      - Drift-aware tuning: inspect latest stage / sleep `(mRde, mRc)` (where `mRc` is canonical `0..100` percentage, `Nothing` on zero-turn runs):
        - If `maybe False (>= 0.45) mRde || maybe False (< 85.0) mRc`: tighten `bdIndependence = DialLow`, set `spAtcGate = Just (AtcGateTau 0.20)`, `spStallRde = Just 0.45`.
        - Else if previous stage closed 0 goals in `StageGraph`: step `bdCuriosity` up one level (`DialLow -> DialMedium -> DialHigh`) to explore deeper/broader lemma splits, keep `spAtcGate = Just AtcGateAuto`.
        - Else keep `scCurrentDials ctx`.
      - Focus ordering: sort `scOpenGoals ctx` ascending by statement length (tiebreak alphabetically) -> `spFocusGoals`.
      - Budget clamping: `spStageMinutes = max 1 (min (scDefaultStageMinutes ctx) (floor (scRemainingSecs ctx / 60)))`.
    - `buildStagePlanPrompt :: StageContext -> (Text, Text)` (strictly redacted, non-secret JSON summary of open goals, stage history, sleep consolidation counts, and remaining budget).
    - `parseAndClampStagePlan :: StageContext -> Text -> Either Text StagePlan`:
      - Strips optional `<think>` / code fences, parses JSON, validates with `Fisher.JsonSchema.validateSchema stagePlanResponseSchema`, then passes through `clampStagePlan ctx`:
        - Re-enforces all 5 deterministic hard stop rules (LLM cannot override `"all_goals_proved"` / `"budget_exhausted"` / `"idle_stagnation"`).
        - Clamps `spStageMinutes` to `[1, max 1 (floor (scRemainingSecs ctx / 60))]`.
        - Forces `StageFlat` if `not (scGraphAllowed ctx)`.
        - Filters `spFocusGoals` to valid members of `map fst (scOpenGoals ctx)` (falling back to shortest-first all open goals if empty).
        - Clamps `spStallRde` to `[0.05, 2.00]` (rejecting non-finite values).
    - `planNextStage :: Maybe (Text -> Text -> IO (Either Text Text)) -> StageContext -> IO StagePlan`:
      - If `Nothing` (default heuristic mode) OR hard stop already triggered by `heuristicStagePlan`: return `heuristicStagePlan ctx` immediately without calling the LLM!
      - If `Just callLlm`: invoke LLM once with `buildStagePlanPrompt ctx`, validate via `parseAndClampStagePlan ctx`, and on any error fall back cleanly to `heuristicStagePlan ctx` (recording fallback note in `spRationale`).

### 4.3 Multi-Stage Wake/Sleep Campaign Orchestrator (`fisher-cli`: `Search.hs` + `WakeSleep.hs`)

- **New module `fisher-cli/src/Fisher/Cli/WakeSleep.hs`** (keeps `Search.hs` clean and focused! Exposed in `fisher-cli/fisher-cli.cabal`):
  - **Types:**
    - `WakeSleepOpts { wsCycles :: !Int, wsStageMinutes :: !(Maybe Int), wsMaxIdleCycles :: !Int, wsPlanLlm :: !Bool }`
    - `CampaignStageRecord { csrCycle :: !Int, csrPlan :: !StagePlan, csrOutcome :: !StageSummary, csrSleep :: !(Maybe ProjectSleepSummary), csrStageDir :: !FilePath }`
    - `CampaignReport { crFile :: !FilePath, crCampaignDir :: !FilePath, crStages :: ![CampaignStageRecord], crInitialOpen :: !Int, crFinalOpen :: !Int, crTotalClosed :: ![Text], crTotalSpentUsd :: !Double, crTotalElapsedSecs :: !Double, crStopReason :: !Text }`
  - **Pure helper `applyStagePlanToRunArgs :: RunArgs -> StagePlan -> RunArgs`:**
    - Applies `StagePlan` onto base `RunArgs` while **strictly respecting explicit user CLI overrides**:
      - `raBudget` = `spStageMinutes plan * 60`
      - `raGraph` = `spMode plan == StageGraph` (and when switching to `StageGraph`, switches backends to `[nativeBackend]` matching `checkGraph`)
      - `raCuriosity` = `raCuriosity base <|> Just (bdCuriosity (spDials plan))` (only when `raGraph` is True!)
      - `raParallelism` = `raParallelism base <|> Just (bdParallelism (spDials plan))` (respecting `raSlotsGiven`!)
      - `raIndependence` = `raIndependence base <|> Just (bdIndependence (spDials plan))`
      - `raAtcGate` = `raAtcGate base <|> spAtcGate plan`
      - `raStallRde` = `raStallRde base <|> spStallRde plan`
      - `raFocusGoals` = `if null (spFocusGoals plan) then Nothing else Just (spFocusGoals plan)`
  - **Priority goal ordering in `Scheduler.hs` & `GraphRun.hs` (settled builder-check call #5):**
    - Add `scGoalOrder :: [Text]` (default `[]`) to `SearchConfig` in `Fisher.Search.Scheduler` and `gcGoalOrder :: [Text]` (default `[]`) to `GraphConfig` in `Fisher.Search.GraphRun`.
    - When non-empty, prioritize listed open goals first (preserving their order) followed by any remaining open goals in file order — never excluding remaining goals when worker slots free up.
  - **Campaign driver `runWakeSleepCampaign`:**
    - Takes injectable callbacks (`runWakeStage`, `runSleepStage`, `planStage`, `writeCampaignReport`, `clockNow`) so `WakeSleepSpec` tests full multi-cycle Wake -> Sleep -> Plan -> Wake escalation, `base.lean` carry-forward, budget exhaustion, early stop on all-goals-proved, multi-stage `--apply` safety (`campaignApplyAllowed`), and `maxIdleCycles` stagnation 100% offline!
    - Export pure `campaignApplyAllowed :: T.Text -> T.Text -> Bool`: compares original file declarations against final `base.lean` declarations and returns `True` iff NO declaration absent from the original file still contains `sorry` (protecting `FILE` from unproved synthetic split lemmas across stages).
    - Live wiring in `Search.hs`:
      - Add `--wake-sleep`, `--cycles N`, `--stage-minutes M`, `--max-idle-cycles K`, `--plan-llm`, `raCapUsdGiven :: Bool`, and `raFocusGoals :: Maybe [Text]` to `RunArgs` + `parseRun` + `checkGraph` (refusing `--wake-sleep` with `--single`, `--replay`, `--record`, `--print-facts`; refusing `--cycles`/`--stage-minutes`/`--max-idle-cycles`/`--plan-llm` without `--wake-sleep`; allowing graph-capable flags with `--wake-sleep`).
      - Extract `runSingleSearchStage :: Bool -> RunArgs -> FilePath -> FilePath -> T.Text -> FilePath -> IO StageRunResult` (first `Bool` = `runTrailingMine`, `True` for normal `fisher search`, `False` under `--wake-sleep` so in-campaign `Sleep` owns mining exclusively) from `runMain` so both normal `fisher search` and each Wake stage execute the exact same search/merge/library/runlog pipeline!
      - Write evolving `base.lean` and `campaign.json` atomically after every cycle; if `raApply ra` is set, apply final campaign `base.lean` over `FILE` only when `campaignApplyAllowed original finalBase` holds.

### 4.4 Standalone & Scheduled `fisher sleep` (`fisher-cli`: `Sleep.hs`, `Cron.hs`, `Main.hs`)

- **New module `fisher-cli/src/Fisher/Cli/Sleep.hs`** (exposed in `fisher-cli/fisher-cli.cabal`):
  - `SleepCliOpts { scoProject :: !(Maybe FilePath), scoAll :: !Bool, scoSince :: !(Maybe Text), scoDryRun :: !Bool, scoJson :: !Bool, scoNoJudge :: !Bool, scoPlanFile :: !(Maybe FilePath), scoSchedule :: !(Maybe Text), scoJobName :: !(Maybe Text) }`
  - `sleepOptsParser :: Parser SleepCliOpts` & `parseSleepArgs :: [Text] -> Either Text SleepCliOpts`
  - `runSleepCli :: SleepCliEnv -> SleepCliOpts -> IO Int`:
    - If `Just sched <- scoSchedule opts`:
      - Resolve scheduled target (settled builder-check call #7): if `scoAll opts` -> `(Nothing, True)`; else if `Just p <- scoProject opts` -> `(Just canonicalP, False)`; else check `lakeRoot cwd` -> if `Just root` then `(Just root, False)` else `(Nothing, True)` (never storing `(Nothing, False)` so `launchd`/`systemd` cron ticks running from `/` always work).
      - Parse schedule via `Fisher.Cron.Jobs.parseSchedule`, create job via `createJob` with `name = fromMaybe "fisher-sleep" (scoJobName opts)`, `prompt = "Automated Fisher sleep consolidation"`, and inject `"fisher_kind": "sleep"` + `"sleep_opts"` (`project`, `all`, `since`, `no_judge`) into the saved job dict in `cron/jobs.json`! Print confirmation (or JSON under `--json`) and return `0`.
    - Otherwise:
      - Resolve target project(s): `--all` discovers all projects in `runs.db`; `--project P` uses canonicalized `P`; default uses `cwd` project root (`lakeRoot cwd` fallback `cwd`).
      - Parse `--since DURATION` (e.g. `"24h"`, `"7d"`, `"30m"`, via `parseDuration`) -> POSIX cutoff `now - seconds`.
      - Run `Fisher.Learn.Sleep.runSleep` -> optionally if `Just file <- scoPlanFile opts`, read open goals from `file` and run `heuristicStagePlan` to attach a `next_stage_plan` preview.
      - Print `renderSleepReportLines` (or `A.encode` pure JSON under `--json`) and return `0`.
  - `runScheduledSleepJob :: Sys -> PyVal -> IO (Bool, Text, Text, Maybe Text)`:
    - Reads `"sleep_opts"` from the cron job `PyVal`, runs `runSleepCli` in-process (capturing rendered summary lines), returns `(ok, markdownOutput, summaryText, mErr)` so `Fisher.Cli.Cron.tick` saves the report to `cron/output/<job-id>/<timestamp>.md` and calls `markJobRun` cleanly!
- **Modify `fisher-cli/src/Fisher/Cli/Cron.hs`:**
  - Add `crSleep :: Maybe (Sys -> PyVal -> IO (Bool, Text, Text, Maybe Text))` to `CronDeps` (`defaultCronDeps` wires `Just runScheduledSleepJob`).
  - At the top of `runJob`: if `get "fisher_kind" job == Just (PStr "sleep")`, dispatch directly to `crSleep deps` (never calling `buildJobPrompt` or `newNativeShared`!).
- **Modify `fisher-cli/app/Main.hs`:**
  - Add `Sleep SleepCliOpts` to `data Command`, register `command "sleep"` in `subcommands` with `sleepOptsParser`, and dispatch `Sleep opts -> sleepMain opts`.

---

## 5. Verification Plan (100% Offline)

1. **`fisher-search` (`SleepSpec`, `StagePlanSpec`):**
   - `runSleep`: mines runs via `Mine`, updates policy & computes `policyDiff`, scores drift (`NoEncoder`), writes `SleepReport` JSON atomically; `--dry-run` mutates zero files and writes no digest; error in one step becomes a warning without crashing consolidation.
   - `heuristicStagePlan`: verifies all 5 hard stop rules (`all_goals_proved`, `max_cycles_reached`, `budget_exhausted`, `cap_usd_exhausted`, `idle_stagnation`), flat -> graph escalation, drift-triggered tightening of `bdIndependence`/`atc_gate`/`stall_rde`, curiosity bump on stalled graph, and shortest-first `spFocusGoals`.
   - `parseAndClampStagePlan`: validates JSON Schema, rejects/clamps over-budget minutes, invalid goal names, non-finite `stall_rde`, forbidden `StageGraph` when `scGraphAllowed == False`, and enforces hard stop rules even if the LLM tries to continue; `planNextStage` falls back cleanly to heuristic on LLM failure.
2. **`fisher-cli` (`WakeSleepSpec`, `SleepCliSpec`, `CronSpec`, `SearchSpec`):**
   - `applyStagePlanToRunArgs`: respects explicit user flags (`--parallel`, `--atc-gate`, `--stall-rde`) while applying planner recommendations.
   - `runWakeSleepCampaign`: tests multi-cycle Wake -> Sleep -> Plan -> Wake carrying `base.lean` forward, escalating flat -> graph, stopping early when all goals close, stopping on `maxIdleCycles` stagnation, and writing `campaign.json`.
   - `runSleepCli`: tests single project, `--all`, `--since`, `--dry-run`, `--json`, `--plan-file`, and `--schedule "0 3 * * *"` registering a `"fisher_kind": "sleep"` job.
   - `Cron.runJob` / `tick`: tests a `"fisher_kind": "sleep"` job executing `crSleep` directly without initializing `NativeShared`, saving output markdown and marking job run, while all existing upstream cron goldens remain 100% unchanged!
   - `Search.parseRun` / `checkGraph`: validates `--wake-sleep`, `--cycles`, `--stage-minutes`, `--max-idle-cycles`, `--plan-llm` flag rules.
3. **Full Offline Regression Gate:** `fisher-core`, `fisher-search` (offline), `fisher-cli`, and `tools/test/typecheck-negative.sh` (10/10 — confirming `Judge` remains sealed!).

---

## 6. Left to the Builder

- Exact wording of `buildStagePlanPrompt` and `renderSleepReportLines`.
- Exact filename timestamp format under `$FISHER_HOME/fisher/sleep/` (e.g., `YYYYMMDD-HHMMSS.json` with collision-safe suffix if needed).
- Exact helper extraction boundaries inside `Search.hs` for `runSingleSearchStage`.
