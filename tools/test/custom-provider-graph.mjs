// Offline integration test. Requires a built fisher on PATH, git, rg and an
// installed Lean toolchain (e.g. ELAN_TOOLCHAIN=leanprover/lean4:v4.33.0).
import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { once } from "node:events";
import { mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { createServer } from "node:http";
import { homedir, tmpdir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";

const exec = promisify(execFile);
const root = await mkdtemp(join(tmpdir(), "fisher-custom-"));
const home = join(root, "home");
const project = join(root, "proj");
const toolchain = process.env.ELAN_TOOLCHAIN;
const env = { PATH: process.env.PATH, HOME: home, FISHER_HOME: join(home, ".fisher"),
  ELAN_HOME: process.env.ELAN_HOME || join(homedir(), ".elan"), LANG: "en_US.UTF-8" };
if (toolchain) env.ELAN_TOOLCHAIN = toolchain;
const target = "theorem pair_check (a b : Nat) : (a + 0 = a) ∧ (b + 0 = b)";
const helper = "theorem left_check (a : Nat) : a + 0 = a";
const sketch = `${helper} := by sorry\n\n${target} := by exact ⟨left_check a, left_check b⟩`;
const counts = { worker: 0, planner: 0, verifier: 0, patch: 0 };
const server = createServer(async (req, res) => {
  try {
    assert.equal(req.url, "/v1/chat/completions");
    assert.equal(req.headers.authorization, "Bearer fixture-key");
    let raw = "";
    for await (const chunk of req) raw += chunk;
    const { model, messages, tools } = JSON.parse(raw);
    assert.equal(model, "fixture-small");
    let message = { role: "assistant", content: "Done." };
    const system = messages[0].content;
    if (system.includes("You plan Lean 4 proofs.")) {
      counts.planner++;
      message.content = "```blueprint\nProve addition by zero once, then apply twice.\n```\n```lean\n" + sketch + "\n```";
    } else if (system.includes("You check a proposed split")) {
      counts.verifier++;
      message.content = JSON.stringify({ accept: true, reason: "Two instances of one simpler lemma.", suspect: [] });
    } else {
      counts.worker++;
      const request = messages.find(m => m.role === "user").content;
      if (request.includes("Work only on the theorem left_check") && !messages.some(m => m.role === "tool")) {
        assert(tools.some(t => t.function.name === "patch"));
        counts.patch++;
        message = { role: "assistant", content: null, tool_calls: [{ id: "fixture-patch", type: "function",
          function: { name: "patch", arguments: JSON.stringify({ mode: "replace", path: "Goal.lean",
            old_string: `${helper} := by sorry`, new_string: `${helper} := by rfl` }) } }] };
      } else if (request.includes("Work only on the theorem pair_check")) {
        message.content = "NOTE: split the goal into an addition lemma and its two uses.";
      }
    }
    res.writeHead(200, { "content-type": "application/json" });
    res.end(JSON.stringify({ model, choices: [{ index: 0, message, finish_reason: message.tool_calls ? "tool_calls" : "stop" }],
      usage: { prompt_tokens: 40, completion_tokens: 10, total_tokens: 50 } }));
  } catch (e) {
    res.writeHead(400); res.end(String(e));
  }
});

try {
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  await mkdir(project);
  const assets = join(env.FISHER_HOME, "autoformalize/assets/lean4-skills");
  for (const dir of ["plugins/lean4/lib/scripts", "plugins/lean4/skills/lean4/references", "plugins/lean4/commands"])
    await mkdir(join(assets, dir), { recursive: true });
  await writeFile(join(assets, ".fisher-managed-revision"), "fixture\n");
  await writeFile(join(assets, "plugins/lean4/skills/lean4/SKILL.md"), "Use Lean to check proofs.\n");
  await writeFile(join(assets, "plugins/lean4/commands/prove.md"), "Prove the indicated theorem.\n");
  await writeFile(join(env.FISHER_HOME, ".env"), "OPENAI_API_KEY=fixture-key\n", { mode: 0o600 });
  await writeFile(join(env.FISHER_HOME, "config.yaml"), JSON.stringify({
    model: { provider: "custom", default: "fixture-small", base_url: `http://127.0.0.1:${server.address().port}/v1` },
    fisher: { autoformalize: { backend: "fisher", native_provider: "custom" } }
  }));
  await writeFile(join(project, "lakefile.toml"), 'name = "Fixture"\n');
  if (toolchain) await writeFile(join(project, "lean-toolchain"), toolchain + "\n");
  await writeFile(join(project, "Goal.lean"), `${target} := by sorry\n`);
  const run = (bin, args) => exec(bin, args, { cwd: project, env, timeout: 180_000 });
  await run("fisher", ["project", "init"]);
  const out = join(root, "out");
  const result = await run("fisher", ["search", "Goal.lean", "--graph", "--no-auto", "--no-lessons",
    "--parallel", "1", "--no-retrieval", "--no-library", "--max-turns", "4", "--max-splits", "1",
    "--attempt-minutes", "1", "--budget", "2m", "--out", out, "--apply"]);
  const report = JSON.parse(await readFile(join(out, "report.json")));
  assert.equal(report.goals_closed, 1, result.stdout);
  assert.deepEqual(report.backends, ["fisher"]);
  assert(counts.planner && counts.verifier && counts.patch);
  const proof = await readFile(join(project, "Goal.lean"), "utf8");
  assert(!proof.includes("sorry") && proof.includes(target));
  await run("lake", ["lean", "Goal.lean"]);
  console.log("Kernel-checked custom-provider graph proof:", counts);
} finally {
  server.close();
  await rm(root, { recursive: true, force: true });
}
