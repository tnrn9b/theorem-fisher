import dagre from "@dagrejs/dagre";
import {
  Background,
  Controls,
  MarkerType,
  MiniMap,
  ReactFlow,
  type Edge,
  type Node,
} from "@xyflow/react";
import "@xyflow/react/dist/style.css";
import { useCallback, useEffect, useMemo, useState } from "react";
import css from "./knowledge.module.css";

type TaskKind = "idea" | "work";

interface TaskStatusObj {
  tag: "held" | "pending" | "in_progress" | "completed" | "failed" | "cancelled";
  reason?: string;
}

interface TaskNode {
  id: string;
  kind: TaskKind;
  title: string;
  description: string;
  domain: string;
  group?: string | null;
  owner: string;
  role: string;
  status: TaskStatusObj;
  blocked_by: string[];
  parent_idea?: string | null;
  summary?: string | null;
}

interface AgentRecord {
  id: string;
  role: string;
  lifecycle: TaskKind;
  domain: string;
  state: string;
  assigned: string[];
  history: string[];
}

interface TaskGroup {
  id: string;
  label: string;
  members: string[];
  summary_task?: string | null;
}

interface EvidenceSlot {
  task_id: string;
  name: string;
  type: string;
  description?: string | null;
  status: "pending" | "filled" | "skipped";
  claim_id?: string;
  skip_reason?: string;
}

interface TaskNote {
  id: number;
  task_id: string;
  author: string;
  body: string;
  created_at: string;
}

interface TaskSnapshot {
  tasks: TaskNode[];
  agents: AgentRecord[];
  groups: TaskGroup[];
  ready_ids: string[];
  evidence_slots: Record<string, EvidenceSlot[]>;
  notes: Record<string, TaskNote[]>;
  counts_by_status: Record<string, number>;
  counts_by_kind: Record<string, number>;
}

const STATUS_COLOR: Record<string, string> = {
  pending: "#64748b",
  held: "#475569",
  in_progress: "#3b82f6",
  completed: "#10b981",
  failed: "#ef4444",
  cancelled: "#94a3b8",
};

function layoutTasks(
  tasks: TaskNode[],
  readySet: Set<string>,
  selectedId: string | null,
): { nodes: Node[]; rfEdges: Edge[] } {
  const g = new dagre.graphlib.Graph();
  g.setDefaultEdgeLabel(() => ({}));
  g.setGraph({ rankdir: "LR", nodesep: 42, ranksep: 92, marginx: 24, marginy: 24 });

  const idSet = new Set(tasks.map((t) => t.id));
  for (const t of tasks) {
    g.setNode(t.id, { width: 230, height: 82 });
  }
  const edgesRaw: Array<{ from: string; to: string }> = [];
  for (const t of tasks) {
    for (const dep of t.blocked_by) {
      if (idSet.has(dep)) {
        g.setEdge(dep, t.id);
        edgesRaw.push({ from: dep, to: t.id });
      }
    }
  }
  dagre.layout(g);

  const nodes: Node[] = tasks.map((t) => {
    const pos = g.node(t.id) ?? { x: 0, y: 0 };
    const stCol = STATUS_COLOR[t.status.tag] ?? "#64748b";
    const isSel = t.id === selectedId;
    const isReady = readySet.has(t.id);
    const kindCol = t.kind === "idea" ? "#a855f7" : "#0ea5e9";
    return {
      id: t.id,
      position: { x: pos.x - 115, y: pos.y - 41 },
      data: {
        label: (
          <div style={{ textAlign: "left", lineHeight: 1.25 }}>
            <div style={{ display: "flex", justifyContent: "space-between", fontSize: 10, fontWeight: 700, textTransform: "uppercase" }}>
              <span style={{ color: kindCol }}>{t.kind}</span>
              <span style={{ color: stCol }}>
                {t.status.tag}
                {isReady ? " · READY" : ""}
              </span>
            </div>
            <div style={{ fontSize: 12, fontWeight: 600, marginTop: 3, overflow: "hidden", textOverflow: "ellipsis", whiteSpace: "nowrap" }}>
              {t.title}
            </div>
            <div style={{ fontSize: 10, opacity: 0.72, fontFamily: "monospace", marginTop: 2 }}>
              {t.id} · {t.owner}
            </div>
          </div>
        ),
      },
      style: {
        width: 230,
        padding: "8px 10px",
        borderRadius: t.kind === "idea" ? 12 : 6,
        border: `${isSel ? 2.5 : 1.5}px solid ${stCol}`,
        background: isSel ? "rgba(168, 85, 247, 0.16)" : "#0f172a",
        color: "#f8fafc",
        boxShadow: isSel ? `0 0 0 3px ${stCol}44` : "none",
      },
    };
  });

  const rfEdges: Edge[] = edgesRaw.map((e, i) => ({
    id: `dep-${e.from}-${e.to}-${i}`,
    source: e.from,
    target: e.to,
    animated: false,
    style: { stroke: "#94a3b8", strokeWidth: 1.7 },
    markerEnd: { type: MarkerType.ArrowClosed, color: "#94a3b8" },
  }));

  return { nodes, rfEdges };
}

export default function Ideas() {
  const [snap, setSnap] = useState<TaskSnapshot | null>(null);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string | null>(null);
  const [filter, setFilter] = useState<"all" | "idea" | "work" | "ready">("all");
  const [selectedId, setSelectedId] = useState<string | null>(null);

  // Composer state
  const [composer, setComposer] = useState<"none" | "idea" | "work">("none");
  const [title, setTitle] = useState("");
  const [desc, setDesc] = useState("");
  const [domain, setDomain] = useState("lean4");
  const [blockedBy, setBlockedBy] = useState("");
  const [assignedTo, setAssignedTo] = useState("self");
  const [formErr, setFormErr] = useState<string | null>(null);
  const [summaryInput, setSummaryInput] = useState("");

  const load = useCallback(async () => {
    setLoading(true);
    setError(null);
    try {
      const r = await fetch("/api/tasks/graph", { credentials: "same-origin" });
      if (!r.ok) throw new Error(`HTTP ${r.status}`);
      const d: TaskSnapshot = await r.json();
      setSnap(d);
      if (d.tasks.length > 0 && !selectedId) {
        setSelectedId(d.tasks[d.tasks.length - 1].id);
      }
    } catch (e) {
      setError(e instanceof Error ? e.message : String(e));
    } finally {
      setLoading(false);
    }
  }, [selectedId]);

  useEffect(() => {
    void load();
  }, [load]);

  const readySet = useMemo(() => new Set(snap?.ready_ids ?? []), [snap]);

  const filteredTasks = useMemo(() => {
    if (!snap) return [];
    return snap.tasks.filter((t) => {
      if (filter === "idea") return t.kind === "idea";
      if (filter === "work") return t.kind === "work";
      if (filter === "ready") return readySet.has(t.id);
      return true;
    });
  }, [snap, filter, readySet]);

  const { nodes, rfEdges } = useMemo(
    () => layoutTasks(filteredTasks, readySet, selectedId),
    [filteredTasks, readySet, selectedId],
  );

  const selectedTask = useMemo(
    () => snap?.tasks.find((t) => t.id === selectedId) ?? null,
    [snap, selectedId],
  );

  async function submitNewTask() {
    setFormErr(null);
    const deps = blockedBy
      .split(/[\s,]+/)
      .map((s) => s.trim())
      .filter(Boolean);
    const endpoint = composer === "idea" ? "/api/tasks/idea" : "/api/tasks/work";
    const body =
      composer === "idea"
        ? { title, description: desc, domain, blocked_by: deps }
        : { title, description: desc, domain, assigned_to: assignedTo, blocked_by: deps };
    try {
      const r = await fetch(endpoint, {
        method: "POST",
        credentials: "same-origin",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify(body),
      });
      const d = await r.json();
      if (!r.ok) {
        setFormErr(d?.error ?? `HTTP ${r.status}`);
        return;
      }
      setTitle("");
      setDesc("");
      setBlockedBy("");
      setComposer("none");
      if (d.task_id) setSelectedId(d.task_id);
      await load();
    } catch (e) {
      setFormErr(e instanceof Error ? e.message : String(e));
    }
  }

  async function transition(tid: string, action: "start" | "complete" | "fail" | "cancel") {
    setError(null);
    const body: Record<string, string> = { action };
    if (action === "complete" && summaryInput.trim()) body.summary = summaryInput.trim();
    if (action === "fail") body.reason = summaryInput.trim() || "Marked failed from UI";
    if (action === "cancel") body.reason = summaryInput.trim() || "Cancelled from UI";
    const r = await fetch(`/api/tasks/${encodeURIComponent(tid)}/transition`, {
      method: "POST",
      credentials: "same-origin",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(body),
    });
    const d = await r.json().catch(() => ({}));
    if (!r.ok) {
      setError(d?.error ?? `Transition failed (HTTP ${r.status})`);
      return;
    }
    setSummaryInput("");
    await load();
  }

  const selectedSlots = selectedTask ? snap?.evidence_slots[selectedTask.id] ?? [] : [];
  const selectedNotes = selectedTask ? snap?.notes[selectedTask.id] ?? [] : [];

  return (
    <main className={css.wrap}>
      <div className={css.header}>
        <div className={css.titleGroup}>
          <h1>Idea Graph &amp; Work DAG</h1>
          <p className={css.subtitle}>
            Hypothesis-driven Idea nodes (dedicated workers) and reusable Work agents with causal lineage and required evidence gates
          </p>
        </div>
        <div className={css.controls}>
          <button
            className={`${css.pillBtn} ${composer === "idea" ? css.pillBtnActive : ""}`}
            onClick={() => setComposer((c) => (c === "idea" ? "none" : "idea"))}
          >
            + Propose Idea
          </button>
          <button
            className={`${css.pillBtn} ${composer === "work" ? css.pillBtnActive : ""}`}
            onClick={() => setComposer((c) => (c === "work" ? "none" : "work"))}
          >
            + Add Work
          </button>
          <button className={css.pillBtn} onClick={() => void load()}>
            Refresh
          </button>
        </div>
      </div>

      {snap && (
        <div className={css.statsRow}>
          <button className={`${css.pillBtn} ${filter === "all" ? css.pillBtnActive : ""}`} onClick={() => setFilter("all")}>
            All ({snap.tasks.length})
          </button>
          <button className={`${css.pillBtn} ${filter === "idea" ? css.pillBtnActive : ""}`} onClick={() => setFilter("idea")}>
            Ideas ({snap.counts_by_kind.idea ?? 0})
          </button>
          <button className={`${css.pillBtn} ${filter === "work" ? css.pillBtnActive : ""}`} onClick={() => setFilter("work")}>
            Work ({snap.counts_by_kind.work ?? 0})
          </button>
          <button className={`${css.pillBtn} ${filter === "ready" ? css.pillBtnActive : ""}`} onClick={() => setFilter("ready")}>
            Ready ({snap.ready_ids.length})
          </button>
          <span className={css.statCard}>
            Agents: <span className={css.statNum}>{snap.agents.length}</span>
          </span>
          <span className={css.statCard}>
            Groups: <span className={css.statNum}>{snap.groups.length}</span>
          </span>
        </div>
      )}

      {composer !== "none" && (
        <div className={css.formBox}>
          <strong>{composer === "idea" ? "Propose Hypothesis Idea (auto-spawns dedicated worker)" : "Add Work Task"}</strong>
          <div className={css.formRow}>
            <input
              className={css.input}
              style={{ flex: 2 }}
              placeholder="Short title"
              value={title}
              onChange={(e) => setTitle(e.target.value)}
            />
            <input
              className={css.input}
              style={{ flex: 1 }}
              placeholder="Domain (e.g. lean4)"
              value={domain}
              onChange={(e) => setDomain(e.target.value)}
            />
            <input
              className={css.input}
              style={{ flex: 1.5 }}
              placeholder="Blocked by IDs (optional, e.g. T-1)"
              value={blockedBy}
              onChange={(e) => setBlockedBy(e.target.value)}
            />
            {composer === "work" && (
              <input
                className={css.input}
                style={{ flex: 1 }}
                placeholder="Assign to (self or agent ID)"
                value={assignedTo}
                onChange={(e) => setAssignedTo(e.target.value)}
              />
            )}
          </div>
          <textarea
            className={css.textarea}
            placeholder="Objective and success criteria..."
            value={desc}
            onChange={(e) => setDesc(e.target.value)}
          />
          {formErr && <div className={css.err}>{formErr}</div>}
          <div>
            <button className={`${css.pillBtn} ${css.pillBtnActive}`} onClick={() => void submitNewTask()}>
              Create {composer === "idea" ? "Idea" : "Work Task"}
            </button>
          </div>
        </div>
      )}

      {error && <div className={css.err}>Error: {error}</div>}

      <div className={css.grid}>
        <div className={css.canvasBox}>
          {loading ? (
            <div className={css.emptyState}>Loading Idea Graph...</div>
          ) : filteredTasks.length === 0 ? (
            <div className={css.emptyState}>
              <p>No tasks in this view yet.</p>
              <p style={{ fontSize: "0.84rem" }}>
                Propose an Idea above, run <code>fisher tasks add-idea</code>, or call <code>add_tasks</code> via{" "}
                <code>fisher research-mcp</code>.
              </p>
            </div>
          ) : (
            <div style={{ width: "100%", height: "100%", minHeight: 520 }}>
              <ReactFlow nodes={nodes} edges={rfEdges} fitView onNodeClick={(_, n) => setSelectedId(n.id)}>
                <Background />
                <Controls />
                <MiniMap />
              </ReactFlow>
            </div>
          )}
        </div>

        <aside className={css.inspector}>
          {!selectedTask ? (
            <div className={css.emptyState}>Select a task node to inspect its dependencies, required evidence, and controls.</div>
          ) : (
            <>
              <div className={css.claimMeta}>
                <span
                  className={css.badge}
                  style={{ background: selectedTask.kind === "idea" ? "#a855f7" : "#0ea5e9", color: "#fff" }}
                >
                  {selectedTask.kind}
                </span>
                <span
                  className={css.badge}
                  style={{ background: STATUS_COLOR[selectedTask.status.tag] ?? "#64748b", color: "#fff" }}
                >
                  {selectedTask.status.tag}
                </span>
                <span>{selectedTask.id}</span>
                <span>· owner: {selectedTask.owner}</span>
              </div>

              <h2 style={{ margin: 0, fontSize: "1.1rem" }}>{selectedTask.title}</h2>
              <p style={{ margin: 0, lineHeight: 1.5 }}>{selectedTask.description || "(no description)"}</p>
              {selectedTask.summary && (
                <div className={css.citeBar}>
                  <span>Outcome: {selectedTask.summary}</span>
                </div>
              )}

              {selectedTask.blocked_by.length > 0 && (
                <div>
                  <strong>Blocked By (Causal Upstream)</strong>
                  <div style={{ display: "flex", flexWrap: "wrap", gap: 6, marginTop: 6 }}>
                    {selectedTask.blocked_by.map((dep) => (
                      <button key={dep} className={css.pillBtn} onClick={() => setSelectedId(dep)}>
                        {dep}
                      </button>
                    ))}
                  </div>
                </div>
              )}

              {selectedSlots.length > 0 && (
                <div>
                  <strong>Required Evidence ({selectedSlots.length})</strong>
                  <div style={{ display: "flex", flexDirection: "column", gap: 6, marginTop: 6 }}>
                    {selectedSlots.map((s) => (
                      <div key={s.name} className={css.sourceCard}>
                        <div>
                          <code>{s.name}</code> : <code>{s.type}</code> — <strong>{s.status}</strong>
                        </div>
                        {s.claim_id && <div style={{ fontSize: "0.78rem" }}>Backing claim: {s.claim_id}</div>}
                        {s.skip_reason && <div style={{ fontSize: "0.78rem", opacity: 0.8 }}>Skipped: {s.skip_reason}</div>}
                      </div>
                    ))}
                  </div>
                </div>
              )}

              {selectedNotes.length > 0 && (
                <div>
                  <strong>Shared Notes ({selectedNotes.length})</strong>
                  <div style={{ display: "flex", flexDirection: "column", gap: 6, marginTop: 6 }}>
                    {selectedNotes.map((n) => (
                      <div key={n.id} className={css.sourceCard}>
                        <div style={{ fontSize: "0.74rem", opacity: 0.7 }}>
                          {n.author} · {n.created_at}
                        </div>
                        <div>{n.body}</div>
                      </div>
                    ))}
                  </div>
                </div>
              )}

              {!["completed", "failed", "cancelled"].includes(selectedTask.status.tag) && (
                <div className={css.formBox}>
                  <input
                    className={css.input}
                    placeholder="Outcome summary or failure/cancel reason..."
                    value={summaryInput}
                    onChange={(e) => setSummaryInput(e.target.value)}
                  />
                  <div className={css.formRow}>
                    {selectedTask.status.tag === "pending" && readySet.has(selectedTask.id) && (
                      <button
                        className={`${css.pillBtn} ${css.pillBtnActive}`}
                        onClick={() => void transition(selectedTask.id, "start")}
                      >
                        Start
                      </button>
                    )}
                    <button className={css.pillBtn} onClick={() => void transition(selectedTask.id, "complete")}>
                      Complete
                    </button>
                    <button
                      className={css.pillBtn}
                      style={{ borderColor: "#ef4444", color: "#f87171" }}
                      onClick={() => void transition(selectedTask.id, "fail")}
                    >
                      Fail
                    </button>
                    <button className={css.pillBtn} onClick={() => void transition(selectedTask.id, "cancel")}>
                      Cancel
                    </button>
                  </div>
                </div>
              )}
            </>
          )}
        </aside>
      </div>
    </main>
  );
}
