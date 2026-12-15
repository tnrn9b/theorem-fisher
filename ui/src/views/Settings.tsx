import { useState, type FormEvent } from "react";
import { api, type DialLevel, type ResearchDials, type RoleModels, type Settings as SettingsData, type SettingsWrite } from "../api";
import { Loaded, useLoad } from "../useLoad";
import ClaudePanel from "./ClaudePanel";
import css from "./settings.module.css";

const strategyNotes: Record<string, string> = {
  compress: "summarize older turns when the context fills",
  clm: "the context as a file the model edits",
  rlm: "a recursive model over the context",
};

const providers = ["auto", "openrouter", "anthropic", "openai-codex", "custom"];

/**
 * The settings a run started from this page uses: config.yaml's model,
 * provider, autoformalize model and context strategy, and the credentials
 * in .env (shown by their last 4 characters only; a new value replaces
 * the old one and is never shown back).
 */
export default function Settings() {
  const load = useLoad(() => api.settings(), "settings");
  return (
    <main>
      <h1>Settings</h1>
      <p className="muted">
        Read from and written to config.yaml and .env in the Fisher home, as <code>fisher config set</code> does. Runs
        started after a save use the new values.
      </p>
      <Loaded load={load}>{(s) => <Form initial={s} />}</Loaded>
      <div className={css.panel}>
        <ClaudePanel />
      </div>
    </main>
  );
}

function Form({ initial }: { initial: SettingsData }) {
  const [base, setBase] = useState(initial);
  const [provider, setProvider] = useState(initial.provider);
  const [model, setModel] = useState(initial.model);
  const [autoModel, setAutoModel] = useState(initial.autoformalizeModel);
  const [literateParanoidCmd, setLiterateParanoidCmd] = useState(initial.literateParanoidCommand ?? "");
  const [roleModels, setRoleModels] = useState<RoleModels>(initial.roleModels ?? {});
  const [dials, setDials] = useState<ResearchDials>(
    initial.researchDials ?? { curiosity: "medium", parallelism: "medium", independence: "medium" },
  );
  const [strategy, setStrategy] = useState(initial.contextStrategy);
  const [keys, setKeys] = useState<Record<string, string>>({});
  const plainOf = (x: SettingsData) => Object.fromEntries((x.plain ?? []).map((p) => [p.name, p.value]));
  const [plain, setPlain] = useState<Record<string, string>>(plainOf(initial));
  const [busy, setBusy] = useState(false);
  const [status, setStatus] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);

  const submit = (e: FormEvent) => {
    e.preventDefault();
    const w: SettingsWrite = {};
    if (provider !== base.provider) w.provider = provider;
    if (model !== base.model) w.model = model;
    if (autoModel !== base.autoformalizeModel) w.autoformalizeModel = autoModel;
    if (literateParanoidCmd.trim() !== (base.literateParanoidCommand ?? "").trim()) {
      w.literateParanoidCommand = literateParanoidCmd.trim();
    }
    if (strategy !== base.contextStrategy) w.contextStrategy = strategy;
    const baseRoles = base.roleModels ?? {};
    const rolePatch: RoleModels = {};
    for (const rk of ["coordinator", "planner", "worker", "helper", "verifier", "retriever", "summarizer", "judge"] as const) {
      const nextVal = (roleModels[rk] ?? "").trim();
      const prevVal = (baseRoles[rk] ?? "").trim();
      if (nextVal !== prevVal) rolePatch[rk] = nextVal;
    }
    if (Object.keys(rolePatch).length > 0) w.roleModels = rolePatch;
    const baseDials = base.researchDials ?? { curiosity: "medium", parallelism: "medium", independence: "medium" };
    const dialPatch: ResearchDials = {};
    for (const dk of ["curiosity", "parallelism", "independence"] as const) {
      const nextVal = dials[dk] ?? "medium";
      const prevVal = baseDials[dk] ?? "medium";
      if (nextVal !== prevVal) dialPatch[dk] = nextVal;
    }
    if (Object.keys(dialPatch).length > 0) w.researchDials = dialPatch;
    const basePlain = plainOf(base);
    const ks = [
      ...Object.entries(keys).filter(([, v]) => v.trim() !== ""),
      ...Object.entries(plain).filter(([n, v]) => v.trim() !== "" && v.trim() !== (basePlain[n] ?? "")),
    ].map(([name, value]) => ({ name, value }));
    if (ks.length) w.keys = ks;
    setStatus(null);
    setError(null);
    if (!Object.keys(w).length) {
      setStatus("Nothing changed.");
      return;
    }
    setBusy(true);
    api.saveSettings(w).then(
      (s) => {
        setBase(s);
        setProvider(s.provider);
        setModel(s.model);
        setAutoModel(s.autoformalizeModel);
        setLiterateParanoidCmd(s.literateParanoidCommand ?? "");
        setRoleModels(s.roleModels ?? {});
        setDials(s.researchDials ?? { curiosity: "medium", parallelism: "medium", independence: "medium" });
        setStrategy(s.contextStrategy);
        setKeys({});
        setPlain(plainOf(s));
        setBusy(false);
        setStatus("Saved.");
      },
      (err: Error) => {
        setBusy(false);
        setError(`Could not save: ${err.message}`);
      },
    );
  };

  return (
    <form className={css.form} onSubmit={submit} aria-label="Settings">
      {base.warnings.length > 0 && (
        <p className={css.warn}>
          {base.warnings.join(" ")}
        </p>
      )}
      <fieldset className={css.group}>
        <legend>Native agent</legend>
        <label>
          Provider
          <input list="providers" value={provider} onChange={(e) => setProvider(e.target.value)} spellCheck={false} />
        </label>
        <datalist id="providers">
          {providers.map((p) => (
            <option key={p} value={p} />
          ))}
        </datalist>
        <label>
          Model
          <input value={model} onChange={(e) => setModel(e.target.value)} spellCheck={false} />
        </label>
        <label>
          Context strategy
          <select value={strategy} onChange={(e) => setStrategy(e.target.value)}>
            {base.strategies.map((s) => (
              <option key={s} value={s}>
                {s}: {strategyNotes[s] ?? s}
              </option>
            ))}
          </select>
        </label>
      </fieldset>

      <fieldset className={css.group}>
        <legend>Managed workflows</legend>
        <label>
          Autoformalize model
          <input
            value={autoModel}
            onChange={(e) => setAutoModel(e.target.value)}
            placeholder="each backend's own default"
            spellCheck={false}
          />
        </label>
        <label htmlFor="literate-paranoid-command">
          Paranoid checker command
          <input
            id="literate-paranoid-command"
            name="literateParanoidCommand"
            aria-label="Paranoid checker command"
            value={literateParanoidCmd}
            onChange={(e) => setLiterateParanoidCmd(e.target.value)}
            placeholder="comparator --paranoid {file}"
            spellCheck={false}
            style={{ boxSizing: "border-box" }}
          />
        </label>
      </fieldset>

      <fieldset className={css.group} data-testid="role-models">
        <legend>Orchestration vs. execution models</legend>
        <p className="muted">
          Saved under <code>fisher.search.roles.*</code>. Leave blank to fall back to <code>fisher.search.tiers</code>{" "}
          or the default model.
        </p>
        <label>
          Orchestration / Planner
          <input
            value={roleModels.planner ?? ""}
            onChange={(e) => setRoleModels({ ...roleModels, planner: e.target.value })}
            placeholder="e.g. anthropic/claude-opus-4.6 (decomposes goals & plans splits)"
            spellCheck={false}
          />
        </label>
        <label>
          Coordinator
          <input
            value={roleModels.coordinator ?? ""}
            onChange={(e) => setRoleModels({ ...roleModels, coordinator: e.target.value })}
            placeholder="e.g. anthropic/claude-opus-4.6 (orchestrates campaigns)"
            spellCheck={false}
          />
        </label>
        <label>
          Execution / Worker
          <input
            value={roleModels.worker ?? ""}
            onChange={(e) => setRoleModels({ ...roleModels, worker: e.target.value })}
            placeholder="e.g. anthropic/claude-sonnet-4.5 (implements proofs & tactics)"
            spellCheck={false}
          />
        </label>
        <label>
          Verifier
          <input
            value={roleModels.verifier ?? ""}
            onChange={(e) => setRoleModels({ ...roleModels, verifier: e.target.value })}
            placeholder="e.g. anthropic/claude-opus-4.6 (checks splits & proofs)"
            spellCheck={false}
          />
        </label>
        <details style={{ marginTop: "0.4rem" }}>
          <summary className="muted" style={{ cursor: "pointer", fontSize: "0.85rem" }}>
            Support roles (helper, judge, retriever, summarizer)
          </summary>
          <div style={{ display: "flex", flexDirection: "column", gap: "0.5rem", marginTop: "0.5rem" }}>
            <label>
              Helper
              <input
                value={roleModels.helper ?? ""}
                onChange={(e) => setRoleModels({ ...roleModels, helper: e.target.value })}
                placeholder="falls back to planner / default"
                spellCheck={false}
              />
            </label>
            <label>
              Judge
              <input
                value={roleModels.judge ?? ""}
                onChange={(e) => setRoleModels({ ...roleModels, judge: e.target.value })}
                placeholder="falls back to planner / default"
                spellCheck={false}
              />
            </label>
            <label>
              Retriever
              <input
                value={roleModels.retriever ?? ""}
                onChange={(e) => setRoleModels({ ...roleModels, retriever: e.target.value })}
                placeholder="falls back to planner / default"
                spellCheck={false}
              />
            </label>
            <label>
              Summarizer
              <input
                value={roleModels.summarizer ?? ""}
                onChange={(e) => setRoleModels({ ...roleModels, summarizer: e.target.value })}
                placeholder="falls back to planner / default"
                spellCheck={false}
              />
            </label>
          </div>
        </details>
      </fieldset>

      <fieldset className={css.group}>
        <legend>Research Behavior Dials</legend>
        <p className="muted" style={{ margin: "0 0 0.6rem", fontSize: "0.85rem" }}>
          Orthogonal autonomy controls saved under <code>fisher.research.*</code> in <code>config.yaml</code>.
        </p>
        {(
          [
            ["curiosity", "Curiosity", "How broadly agents explore adjacent hypotheses and lemma splits"],
            ["parallelism", "Parallelism", "How aggressively independent work fans out across parallel agents"],
            ["independence", "Independence", "Autonomous execution and strict guardrails vs. frequent user check-ins"],
          ] as const
        ).map(([key, label, hint]) => (
          <label key={key}>
            {label}
            <select
              value={dials[key] ?? "medium"}
              onChange={(e) => setDials({ ...dials, [key]: e.target.value as DialLevel })}
            >
              <option value="low">low</option>
              <option value="medium">medium</option>
              <option value="high">high</option>
            </select>
            <span className="muted" style={{ fontSize: "0.8rem" }}>
              {hint}
            </span>
          </label>
        ))}
      </fieldset>

      <fieldset className={css.group}>
        <legend>Keys</legend>
        <table className={css.keys}>
          <tbody>
            {base.keys.map((k) => (
              <tr key={k.name} data-testid={`key-${k.name}`}>
                <th scope="row" className={css.mono}>
                  {k.name}
                </th>
                <td className={css.mono}>
                  {!k.set ? "not set" : k.last4 ? `set, ends in ${k.last4}` : "set (too short to show its end)"}
                </td>
                <td>
                  <input
                    type="password"
                    autoComplete="off"
                    aria-label={`New value for ${k.name}`}
                    placeholder="new value"
                    value={keys[k.name] ?? ""}
                    onChange={(e) => setKeys({ ...keys, [k.name]: e.target.value })}
                  />
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      </fieldset>

      {(base.plain ?? []).length > 0 && (
        <fieldset className={css.group} data-testid="plain">
          <legend>Other variables</legend>
          <p className="muted">In .env too, but no secrets: shown as they are.</p>
          {(base.plain ?? []).map((p) => (
            <label key={p.name} className={css.mono}>
              {p.name}
              <input
                aria-label={p.name}
                value={plain[p.name] ?? ""}
                placeholder="not set"
                onChange={(e) => setPlain({ ...plain, [p.name]: e.target.value })}
                spellCheck={false}
              />
            </label>
          ))}
        </fieldset>
      )}

      <fieldset className={css.group} data-testid="auto">
        <legend>Search pre-pass</legend>
        <p className="muted">
          Not in config.yaml: these are the defaults of <code>fisher search</code>, changed per run with{" "}
          <code>--auto-tactics</code>, <code>--auto-seconds</code>, <code>--no-repair</code>, <code>--no-disprove</code>{" "}
          and <code>--no-auto</code>.
        </p>
        <dl className={css.auto}>
          <dt>Tactics</dt>
          <dd className={css.mono}>{base.auto.tactics.join(", ")}</dd>
          <dt>Seconds per hole</dt>
          <dd>{base.auto.seconds}</dd>
          <dt>Repair</dt>
          <dd>{base.auto.repair ? "on" : "off"}</dd>
          <dt>Disprove</dt>
          <dd>{base.auto.disprove ? "on" : "off"}</dd>
        </dl>
      </fieldset>

      <div className={css.actions}>
        <button type="submit" disabled={busy}>
          Save
        </button>
        {status && <span role="status">{status}</span>}
        {error && (
          <span role="alert" className={css.error}>
            {error}
          </span>
        )}
      </div>
    </form>
  );
}
