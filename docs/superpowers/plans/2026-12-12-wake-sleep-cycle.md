# Wake/Sleep Consolidation & Between-Stage Planning Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Build a shared `Fisher.Learn.Sleep` + `Fisher.Search.StagePlan` engine that powers both multi-stage `fisher search FILE --wake-sleep` campaigns (carrying `base.lean`, lessons, library, policy, and stage plans across stages) and standalone/scheduled `fisher sleep` (with direct `fisher cron` execution).

**Architecture:** Add priority goal ordering (`scGoalOrder`/`gcGoalOrder`) plus `Fisher.Learn.Sleep` and `Fisher.Search.StagePlan` in `fisher-search`, then wire standalone/scheduled `fisher sleep` + `Cron.runJob` dispatch in `Fisher.Cli.Sleep` / `Cron.hs` / `Main.hs` and multi-stage Wake/Sleep campaign orchestration in `Fisher.Cli.WakeSleep` / `Search.hs`.

**Tech Stack:** Haskell (GHC 9.6.7, Stack LTS 22.44, `-Wall -Wcompat`), `aeson`, `text`, `containers`, `optparse-applicative`, `hspec`. All tests run 100% offline.

**Spec:** `docs/superpowers/specs/2026-12-12-wake-sleep-cycle-design.md`

## Global Constraints

- **Sealed provenance preserved:** `Judge` remains un-`Promptable` and un-`CanTask` (`tools/test/typecheck-negative.sh` must reject 10/10); all lessons flow strictly through `Candidate` -> `Fisher.Learn.Lessons` -> `.fisher/lessons.md`.
- **Canonical `0..100` `RC` scale:** `pssDriftRc` and `ssDriftRc` keep `DriftSummary.dsRc`'s `0..100` percentage scale (drift tightening at `RC < 85.0` or `RDE >= 0.45`); both are `Nothing` when `dsTotalTurns == 0`.
- **Zero upstream parity breakage:** Single-stage `fisher search` (without `--wake-sleep`), `Scheduler`/`GraphRun` (`GoalOrder == []`), and upstream `fisher cron` jobs (without `"fisher_kind": "sleep"`) behave identically to today.
- **Compiler hygiene:** `-Wall -Wcompat` clean (zero new warnings). Never commit `stack.yaml.lock`.
- **Offline `fisher-search` test invocation:** `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`.

## Review Focus

1. **Zero-turn stages (`dsTotalTurns == 0`) must never falsely trigger drift tightening:** `runProjectSleep` must map `dsTotalTurns == 0` to `pssDriftRde = Nothing, pssDriftRc = Nothing` so empty stages do not satisfy `RC < 85.0` (pinned in Tasks 1 & 2).
2. **In-campaign `Sleep` (`slRunId == Just rid`) must score ONLY run `rid`:** Must use `loadSearchEpisode` + `scoreEpisodeWith` (not project-wide `scoreRunlog`) so historical runs in `runs.db` cannot skew stage-to-stage planning (pinned in Task 1 `SleepSpec`).
3. **Multi-stage `StageGraph` unproved split safety on `--apply`:** `campaignApplyAllowed original finalBase` must return `False` whenever *any* declaration absent from `original` still contains `sorry` in `finalBase` (pinned in Task 4 `WakeSleepSpec`).
4. **Explicit user CLI flags always win over `StagePlan`:** `applyStagePlanToRunArgs` must preserve explicit `--parallel`, `--atc-gate`, `--stall-rde`, `--backends`, and `--one-per-goal`, and `scGraphAllowed` must be `False` if the user passed `--one-per-goal` or explicit non-native `--backends` (pinned in Task 4 `WakeSleepSpec` & `SearchSpec`).
5. **Overnight `fisher sleep --schedule` target pinning & zero-agent cron dispatch:** `--schedule` without `--project`/`--all` must pin `cwd`'s Lake project root (or `"all": true` outside a Lake project, never `(Nothing, False)`), and `Cron.runJob` must execute `"fisher_kind": "sleep"` jobs without invoking `NativeShared` (pinned in Task 3 `SleepCliSpec`).

---

### Task 1: Priority Goal Ordering (`Scheduler.hs`, `GraphRun.hs`) & Sleep Consolidation Engine (`Fisher.Learn.Sleep`)

**Files:**
- Modify: `fisher-search/src/Fisher/Search/Scheduler.hs` (add `scGoalOrder :: [Text]`, `orderGoalsBy`)
- Modify: `fisher-search/src/Fisher/Search/GraphRun.hs` (add `gcGoalOrder :: [Text]`, apply `orderGoalsBy` to initial root open goals)
- Create: `fisher-search/src/Fisher/Learn/Sleep.hs`
- Modify: `fisher-search/fisher-search.cabal` (expose `Fisher.Learn.Sleep`, register `Fisher.Learn.SleepSpec`)
- Test: `fisher-search/test/Fisher/Learn/SleepSpec.hs`, `fisher-search/test/Fisher/Search/GraphRunSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Learn.Mine (MineEnv (..), MineReport (..), mineRunWithGate, mineSince)`, `Fisher.Learn.Stats (loadStats)`, `Fisher.Learn.Policy (Defaults (..), computePolicy, policyDiff, policyPath, readPolicy, writePolicy)`, `Fisher.Learn.Drift (DriftSummary (..), loadSearchEpisode, scoreEpisodeWith, scoreRunlog, summarizeEpisodes)`, `Fisher.Role.Contract (defaultWeights)`, `Fisher.Role.Agent (AskGate)`, `Fisher.Runlog (RunKind (..), RunRow (..), Runlog, getRun, listRuns, projectKeyOf)`.
- Produces:
  - `SearchConfig.scGoalOrder :: [Text]` (`defaultSearchConfig` sets `[]`), `orderGoalsBy :: [Text] -> [Decl] -> [Decl]` exported from `Fisher.Search.Scheduler`.
  - `GraphConfig.gcGoalOrder :: [Text]` (`defaultGraphConfig` sets `[]`).
  - `Fisher.Learn.Sleep`: `SleepOpts (..)`, `defaultSleepOpts`, `SleepEnv (..)`, `ProjectSleepSummary (..)`, `SleepReport (..)`, `sleepDir :: FilePath -> FilePath`, `writeSleepReport :: FilePath -> SleepReport -> IO (Either Text FilePath)`, `discoverProjectRoots :: Runlog -> Maybe Double -> IO [(Text, FilePath)]`, `runProjectSleep :: SleepEnv -> SleepOpts -> (Text, FilePath) -> IO ProjectSleepSummary`, `runSleep :: SleepEnv -> SleepOpts -> [(Text, FilePath)] -> IO SleepReport`, `renderSleepReportLines :: SleepReport -> [Text]`.

- [ ] **Step 1: Write failing tests in `fisher-search/test/Fisher/Learn/SleepSpec.hs` and `GraphRunSpec.hs`**

Pin:
1. `orderGoalsBy ["b", "z"] [Decl "a", Decl "b", Decl "c"]` returns `[Decl "b", Decl "a", Decl "c"]` (prioritizes listed goals first, preserves remaining goals in file order, ignores unknown names).
2. `runSleep` over a temporary `runs.db` + project root:
   - Single-run mode (`slRunId = Just rid`): mines run `rid`, updates policy file + reports `policyDiff`, scores drift for **only** run `rid` (ignoring an earlier high-drift run in `runs.db` — Review Focus #2), writes `SleepReport` JSON digest under `$FISHER_HOME/fisher/sleep/`.
   - Zero-turn run produces `pssDriftRde == Nothing` and `pssDriftRc == Nothing` (Review Focus #1).
   - `--dry-run` (`slDryRun = True`) mutates zero files (no lessons file, no policy file, no sleep digest) and sets `srDryRun = True, srDigestPath = Nothing`.
   - `discoverProjectRoots` finds distinct `(projectKey, root)` pairs across `SearchRun`/`LaunchRun` rows.
   - `slMineLessons = False` / `slUpdatePolicy = False` skip their respective steps cleanly.
   - `writeSleepReport` catches `IOException` on an unwritable path and returns `Left`.

- [ ] **Step 2: Run tests to verify failure**

Run: `stack test fisher-search --ta '-m "Sleep"'`
Expected: FAIL (`Could not find module 'Fisher.Learn.Sleep'`).

- [ ] **Step 3: Implement `scGoalOrder`/`gcGoalOrder` and `Fisher.Learn.Sleep`**

1. Export `orderGoalsBy :: [Text] -> [Decl] -> [Decl]` in `Scheduler.hs`, add `scGoalOrder :: [Text]` (default `[]`) to `SearchConfig`, and apply `orderGoalsBy (scGoalOrder cfg)` to `openGoals base0` in `runSearch`.
2. Add `gcGoalOrder :: [Text]` (default `[]`) to `GraphConfig` in `GraphRun.hs` and apply `orderGoalsBy (gcGoalOrder cfg)` to `openGoals base0` in `runGraphWithGate`.
3. Implement `Fisher.Learn.Sleep` per spec §4.1 (checking `slMineLessons`/`slUpdatePolicy`/`slDryRun`/`slUseJudge`, catching per-step exceptions into `pssWarnings`, using `loadSearchEpisode` + `scoreEpisodeWith` + `summarizeEpisodes` when `slRunId == Just rid` and `scoreRunlog` when `Nothing`, setting `pssDriftRde`/`pssDriftRc` to `Nothing` when `dsTotalTurns == 0`, and atomic `writeSleepReport` catching `IOException`).

- [ ] **Step 4: Run `fisher-search` tests**

Run: `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
Expected: PASS (0 failures, 0 new `-Wall -Wcompat` warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-search/fisher-search.cabal fisher-search/src/Fisher/Search/Scheduler.hs fisher-search/src/Fisher/Search/GraphRun.hs fisher-search/src/Fisher/Learn/Sleep.hs fisher-search/test/Fisher/Learn/SleepSpec.hs fisher-search/test/Fisher/Search/GraphRunSpec.hs
git commit -m "Search: add priority goal ordering and Fisher.Learn.Sleep consolidation engine"
```

---

### Task 2: Between-Stage Planner (`Fisher.Search.StagePlan`)

**Files:**
- Create: `fisher-search/src/Fisher/Search/StagePlan.hs`
- Modify: `fisher-search/fisher-search.cabal` (expose `Fisher.Search.StagePlan`, register `Fisher.Search.StagePlanSpec`)
- Test: `fisher-search/test/Fisher/Search/StagePlanSpec.hs`

**Interfaces:**
- Consumes: `Fisher.JsonSchema (validateSchema)`, `Fisher.Learn.Sleep (ProjectSleepSummary (..))`, `Fisher.Role.AtcGate (AtcGateMode (..), parseAtcGateMode, renderAtcGateMode)`, `Fisher.Task.Dials (BehaviorDials (..), DialLevel (..), defaultDials, parseDial, renderDial)`.
- Produces (`Fisher.Search.StagePlan`):
  - `StageMode (StageFlat | StageGraph)`, `renderStageMode`, `parseStageMode`
  - `StageSummary (..)`, `StageContext (..)`, `StagePlan (..)`
  - `stagePlanResponseSchema :: PyVal`
  - `heuristicStagePlan :: StageContext -> StagePlan`
  - `buildStagePlanPrompt :: StageContext -> (Text, Text)`
  - `clampStagePlan :: StageContext -> StagePlan -> StagePlan`
  - `parseAndClampStagePlan :: StageContext -> Text -> Either Text StagePlan`
  - `planNextStage :: Maybe (Text -> Text -> IO (Either Text Text)) -> StageContext -> IO StagePlan`

- [ ] **Step 1: Write failing tests in `fisher-search/test/Fisher/Search/StagePlanSpec.hs`**

Pin:
1. All 5 hard stop rules in `heuristicStagePlan`: `all_goals_proved`, `max_cycles_reached`, `budget_exhausted` (`< 60s`), `cap_usd_exhausted` (`<= 0`), `idle_stagnation` (trailing 0-close stages >= `scMaxIdleCycles`, and reset when an earlier idle streak is followed by a stage that closed a goal).
2. Flat -> Graph escalation when `scCurrentMode == StageFlat && scGraphAllowed && not (null scHistory)`, and staying `StageFlat` when `scGraphAllowed == False`.
3. Drift-aware tightening: `RDE >= 0.45` or `RC < 85.0` (canonical `0..100` scale) tightens `bdIndependence = DialLow`, `spAtcGate = Just (AtcGateTau 0.20)`, `spStallRde = Just 0.45`; `Nothing` drift (`dsTotalTurns == 0`) does NOT trigger tightening (Review Focus #1); stalled `StageGraph` with low drift bumps `bdCuriosity` up one level.
4. `spFocusGoals` sorts `scOpenGoals` shortest-statement-first (alphabetical tiebreak); `spStageMinutes` clamps to `[1, floor (remainingSecs / 60)]`.
5. `parseAndClampStagePlan` handles `<think>` / fenced JSON, validates schema, clamps over-budget `stage_minutes`, strips hallucinated goal names not in `scOpenGoals`, rejects/clamps non-finite/out-of-range `stall_rde`, forces `StageFlat` when `not scGraphAllowed`, and enforces hard stop rules even when the LLM asks to continue.
6. `planNextStage`: skips LLM when `Nothing` or when hard stop already holds; uses LLM plan on valid reply (`spSource == "llm"`); falls back cleanly to `heuristicStagePlan` on LLM/parse error.

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-search --ta '-m "StagePlan"'`
Expected: FAIL (`Could not find module 'Fisher.Search.StagePlan'`).

- [ ] **Step 3: Implement `Fisher.Search.StagePlan` and register in `fisher-search.cabal`**

Implement all types, `ToJSON` instances, `stagePlanResponseSchema`, `heuristicStagePlan`, `buildStagePlanPrompt`, `clampStagePlan`, `parseAndClampStagePlan` (using ASCII-only length-preserving lowercasing for `<think>` stripping!), and `planNextStage`. Zero warnings under `-Wall -Wcompat`.

- [ ] **Step 4: Run `StagePlanSpec`**

Run: `stack test fisher-search --ta '-m "StagePlan"'`
Expected: PASS (0 failures, 0 new warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-search/fisher-search.cabal fisher-search/src/Fisher/Search/StagePlan.hs fisher-search/test/Fisher/Search/StagePlanSpec.hs
git commit -m "Search: add Fisher.Search.StagePlan heuristic and schema-clamped LLM planner"
```

---

### Task 3: Standalone & Scheduled `fisher sleep` (`Sleep.hs`, `Cron.hs`, `Main.hs`)

**Files:**
- Create: `fisher-cli/src/Fisher/Cli/Sleep.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Cron.hs` (add `crSleep` to `CronDeps`, intercept `"fisher_kind": "sleep"` at top of `runJob`)
- Modify: `fisher-cli/app/Main.hs` (add `Sleep SleepCliOpts` subcommand)
- Modify: `fisher-cli/fisher-cli.cabal` (expose `Fisher.Cli.Sleep`, register `Fisher.Cli.SleepCliSpec`)
- Test: `fisher-cli/test/Fisher/Cli/SleepCliSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Learn.Sleep`, `Fisher.Search.StagePlan (StageContext (..), heuristicStagePlan)`, `Fisher.Cron.Jobs (CronEnv, CreateArgs (..), createArgs, createJob, loadJobs, parseDuration, saveJobs)` (from `fisher-core`), `Fisher.Search.Lean (Decl (..), openGoals)`. (`Sleep.hs` MUST NOT import `Fisher.Cli.Cron` — strictly acyclic: `Cron.hs` imports `Sleep.hs` to wire `defaultCronDeps`!)
- Produces (`Fisher.Cli.Sleep`):
  - `SleepCliOpts (..)`, `defaultSleepCliOpts`, `sleepOptsParser :: Parser SleepCliOpts`, `parseSleepArgs :: [Text] -> Either Text SleepCliOpts`
  - `SleepCliEnv (..)`, `runSleepCli :: SleepCliEnv -> SleepCliOpts -> IO Int`
  - `runScheduledSleepJob :: Sys -> PyVal -> IO (Bool, Text, Text, Maybe Text)`
  - `sleepMain :: SleepCliOpts -> IO ()`

- [ ] **Step 1: Write failing tests in `fisher-cli/test/Fisher/Cli/SleepCliSpec.hs`**

Pin:
1. `parseSleepArgs` / `sleepOptsParser`: `--project`, `--all`, `--since`, `--dry-run`, `--json`, `--no-judge`, `--plan-file`, `--schedule`, `--name`.
2. `runSleepCli`:
   - Single project & `--all` projects consolidation over temp `runs.db`, writing `SleepReport` digest; `--dry-run` writes zero files; `--json` outputs valid pure JSON to `aeOut` (including error JSON on bad `--since` or bad `--schedule`).
   - `--plan-file FILE` parses open goals from a temp `.lean` file and attaches `next_stage_plan` to output / JSON.
   - `--schedule "0 3 * * *"` registers a job in `cron/jobs.json` with `"fisher_kind": "sleep"` and `"sleep_opts"`:
     - Inside a Lake project without `--project`/`--all`: pins `"project": <lakeRoot>, "all": false` (Review Focus #5).
     - Outside a Lake project without `--project`/`--all`: pins `"project": null, "all": true` (Review Focus #5).
3. `Cron.runJob` / `Cron.tick` with a `"fisher_kind": "sleep"` job: invokes `crSleep` directly WITHOUT calling `newNativeShared` (pin by passing an `error "must not init NativeShared"` thunk as `shared` in `runJob`!), saves markdown output, and marks the job run (Review Focus #5).

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-cli --ta '-m "SleepCli"'`
Expected: FAIL (`Could not find module 'Fisher.Cli.Sleep'`).

- [ ] **Step 3: Implement `Fisher.Cli.Sleep`, update `Cron.hs` and `Main.hs`**

1. Implement `Fisher.Cli.Sleep` per spec §4.4 (ensuring `--json` errors emit pure JSON and exit `1`, `--since` uses `parseDuration` turning minutes into `seconds = fromInteger mins * 60`, `--schedule` pins Lake root or `"all": true` cleanly, and `runScheduledSleepJob` decodes `"sleep_opts"` and runs `runSleepCli` in-process).
2. In `Fisher.Cli.Cron`: add `crSleep :: Maybe (Sys -> PyVal -> IO (Bool, Text, Text, Maybe Text))` to `CronDeps` (`defaultCronDeps` sets `Just runScheduledSleepJob`; keep `Cron.hs` tests passing cleanly). At the very top of `runJob`, if `get "fisher_kind" job == Just (PStr "sleep")`, call `crSleep` immediately (returning `(False, ..., ..., Just "sleep runner not configured")` if `Nothing`) before touching `buildJobPrompt` or `shared`.
3. Wire `Sleep SleepCliOpts` in `fisher-cli/app/Main.hs` and register modules in `fisher-cli/fisher-cli.cabal`.

- [ ] **Step 4: Run `fisher-cli` Sleep & Cron tests**

Run: `stack test fisher-cli --ta '-m "SleepCli"' && stack test fisher-cli --ta '-m "Cron"'`
Expected: PASS (0 failures, 0 new warnings, all upstream cron goldens green!).

- [ ] **Step 5: Commit**

```bash
git add fisher-cli/fisher-cli.cabal fisher-cli/app/Main.hs fisher-cli/src/Fisher/Cli/Sleep.hs fisher-cli/src/Fisher/Cli/Cron.hs fisher-cli/test/Fisher/Cli/SleepCliSpec.hs
git commit -m "CLI: add fisher sleep command and native fisher cron sleep-job execution"
```

---

### Task 4: Multi-Stage Wake/Sleep Campaign Loop (`WakeSleep.hs` & `Search.hs`)

**Files:**
- Create: `fisher-cli/src/Fisher/Cli/WakeSleep.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Search.hs` (`RunArgs`, `parseRun`, `checkGraph`, `runUsageText`, `scGoalOrder`/`gcGoalOrder`, `runSingleSearchStage`, `--wake-sleep` dispatch)
- Modify: `fisher-cli/fisher-cli.cabal` (expose `Fisher.Cli.WakeSleep`, register `Fisher.Cli.WakeSleepSpec`)
- Test: `fisher-cli/test/Fisher/Cli/WakeSleepSpec.hs`, `fisher-cli/test/Fisher/Cli/SearchSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Learn.Sleep`, `Fisher.Search.StagePlan`, `Fisher.Search.Lean (Decl (..), declarations, openGoals)`. (`WakeSleep.hs` MUST NOT import `Search.hs` — strictly acyclic: `Search.hs` imports `WakeSleep.hs`!)
- Produces:
  - In `Fisher.Cli.WakeSleep`: `WakeSleepOpts (..)`, `defaultWakeSleepOpts`, `CampaignStageRecord (..)`, `CampaignReport (..)`, `WakeStageResult (..)`, `WakeSleepHooks (..)` (where `wshRunWake :: Int -> StagePlan -> FilePath -> Text -> IO WakeStageResult`), `campaignApplyAllowed :: Text -> Text -> Bool`, `runWakeSleepCampaign :: WakeSleepHooks -> WakeSleepOpts -> FilePath -> FilePath -> Text -> IO CampaignReport`, `renderCampaignLines :: CampaignReport -> [Text]`.
  - In `Fisher.Cli.Search`: `applyStagePlanToRunArgs :: RunArgs -> StagePlan -> RunArgs`, `graphAllowedFor :: RunArgs -> Bool`, `RunArgs` wake/sleep fields, `runSingleSearchStage`.

- [ ] **Step 1: Write failing tests in `WakeSleepSpec.hs` and `SearchSpec.hs`**

Pin:
1. `SearchSpec.hs`:
   - `parseRun` parses `--wake-sleep`, `--cycles 4`, `--stage-minutes 15`, `--max-idle-cycles 2`, `--plan-llm`, rejects invalid/non-positive values.
   - `checkGraph` refuses `--wake-sleep` with `--single`/`--replay`/`--record`/`--print-facts`; refuses `--cycles`/`--stage-minutes`/`--max-idle-cycles`/`--plan-llm` without `--wake-sleep`; ALLOWS `--cap-usd`, `--max-depth`, `--max-splits`, `--curiosity`, `--planner-model`, `--verifier-model`, `--structured-board` with `--wake-sleep` even when `--graph` is omitted!
2. `WakeSleepSpec.hs`:
   - `campaignApplyAllowed`: returns `True` when all remaining sorries belong to original declarations or all sorries are closed; returns `False` when a synthetic split lemma absent from the original file still contains `sorry` (Review Focus #3).
   - `applyStagePlanToRunArgs`: applies mode, dials, `atc_gate`, `stall_rde`, stage budget, and `raFocusGoals`; preserves explicit user CLI overrides (`--parallel`, `--atc-gate`, `--stall-rde`, `--backends`, `--one-per-goal`) (Review Focus #4).
   - `runWakeSleepCampaign` (injectable mock hooks, 100% offline):
     - Multi-cycle Wake_1 (flat, closes 1 of 2 goals, updates `base.lean`) -> Sleep_1 -> Plan_2 (escalates to `StageGraph`, prioritizes remaining goal) -> Wake_2 (receives Stage 1's `base.lean`, closes remaining goal) -> Sleep_2 -> stops with `"all_goals_proved"` and writes `campaign.json` + final `base.lean`.
     - Stops with `"idle_stagnation"` after `maxIdleCycles` consecutive zero-close stages.
     - Stops with `"budget_exhausted"` / `"cap_usd_exhausted"` when remaining time or USD cap runs out.
     - Respects `scGraphAllowed == False` when user passed `--one-per-goal` or explicit non-native `--backends` (stays `StageFlat` across all cycles).

- [ ] **Step 2: Run tests to verify failure**

Run: `stack test fisher-cli --ta '-m "WakeSleep"'`
Expected: FAIL (`Could not find module 'Fisher.Cli.WakeSleep'`).

- [ ] **Step 3: Implement `WakeSleep.hs` and wire into `Search.hs`**

1. Update `RunArgs` in `Search.hs` with `raWakeSleep :: Bool`, `raCycles :: Int`, `raStageMinutes :: Maybe Int`, `raMaxIdleCycles :: Int`, `raPlanLlm :: Bool`, `raWakeSleepFlags :: Bool`, `raCapUsdGiven :: Bool`, `raFocusGoals :: Maybe [Text]`; update `defaultRunArgs`, `parseRun`, `checkGraph`, `runUsageText`.
2. Wire `scGoalOrder = fromMaybe [] (raFocusGoals ra)` into `SearchConfig` and `gcGoalOrder = fromMaybe [] (raFocusGoals ra)` into `GraphConfig`.
3. Implement `Fisher.Cli.WakeSleep` (`campaignApplyAllowed`, `applyStagePlanToRunArgs`, `runWakeSleepCampaign`, `renderCampaignLines`, `ToJSON CampaignReport`).
4. Extract `runSingleSearchStage :: Bool -> RunArgs -> FilePath -> FilePath -> Text -> FilePath -> IO WakeStageResult` from `runMain` in `Search.hs`:
   - Normal `fisher search` calls `runSingleSearchStage True` (exact existing behavior).
   - `fisher search --wake-sleep` creates the campaign directory, builds `WakeSleepHooks` (with `runSingleSearchStage False`, in-campaign `Fisher.Learn.Sleep.runSleep` passing `AskGate` + `liveJudge`, and `planNextStage` with optional `--plan-llm`), runs `runWakeSleepCampaign`, writes `campaign.json` + campaign `base.lean`, and if `raApply ra` checks `campaignApplyAllowed original finalBase` before writing back over `FILE`!
5. Register `Fisher.Cli.WakeSleep` and `Fisher.Cli.WakeSleepSpec` in `fisher-cli/fisher-cli.cabal`.

- [ ] **Step 4: Run `fisher-cli` WakeSleep & Search tests**

Run: `stack test fisher-cli --ta '-m "WakeSleep"' && stack test fisher-cli --ta '-m "Search"' && stack build fisher-cli`
Expected: PASS (0 failures, 0 new warnings, `exe:fisher` compiles cleanly).

- [ ] **Step 5: Commit**

```bash
git add fisher-cli/fisher-cli.cabal fisher-cli/src/Fisher/Cli/WakeSleep.hs fisher-cli/src/Fisher/Cli/Search.hs fisher-cli/test/Fisher/Cli/WakeSleepSpec.hs fisher-cli/test/Fisher/Cli/SearchSpec.hs
git commit -m "CLI: add fisher search --wake-sleep multi-stage campaign orchestrator"
```

---

## Final Offline Regression Gate

After all 4 tasks pass individual reviews and the whole-branch final review (+ any fix wave):
1. `stack test fisher-core fisher-cli`
2. `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
3. `zsh tools/test/typecheck-negative.sh` (must reject 10/10 — verifying `Judge` remains sealed)
