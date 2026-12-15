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

type KnowledgeType = "evidence" | "finding" | "figure" | "live_data" | "formal_proof";
type RecallPriority = "low" | "medium" | "high";

interface ClaimSource {
  source_type: string;
  source_claim_id?: string;
  file_path?: string;
  content?: string;
  start_line?: number | null;
  end_line?: number | null;
  page?: number | null;
  sha256?: string;
  prover?: string;
  declaration?: string;
  file_sha256?: string;
  axioms?: string[];
  sorry_count?: number;
  flags?: string[];
  kind?: string;
  label?: string;
}

interface ClaimRecord {
  claim_id: string;
  knowledge_type: KnowledgeType;
  title: string;
  content: string;
  recall_priority: RecallPriority;
  task_id?: string | null;
  session_id?: string | null;
  revision: number;
  created_at: string;
  updated_at: string;
  sources: ClaimSource[];
  related_ids: string[];
  citation: string;
}

interface ClaimRevision {
  revision: number;
  title: string;
  content: string;
  recall_priority: RecallPriority;
  recorded_at: string;
}

interface KnowledgeEdge {
  from: string;
  to: string;
  kind: "supports" | "related";
}

interface GraphSnapshot {
  claims: ClaimRecord[];
  edges: KnowledgeEdge[];
  counts_by_kind: Record<string, number>;
  counts_by_priority: Record<string, number>;
}

const KIND_COLOR: Record<KnowledgeType, string> = {
  formal_proof: "#10b981",
  finding: "#6366f1",
  evidence: "#0ea5e9",
  figure: "#f59e0b",
  live_data: "#ec4899",
};

const KIND_LABEL: Record<KnowledgeType, string> = {
  formal_proof: "Formal Proof",
  finding: "Finding",
  evidence: "Evidence",
  figure: "Figure",
  live_data: "Live Data",
};

function layoutGraph(claims: ClaimRecord[], edges: KnowledgeEdge[], selectedId: string | null): { nodes: Node[]; rfEdges: Edge[] } {
  const g = new dagre.graphlib.Graph();
  g.setDefaultEdgeLabel(() => ({}));
  g.setGraph({ rankdir: "LR", nodesep: 42, ranksep: 88, marginx: 24, marginy: 24 });

  const idSet = new Set(claims.map((c) => c.claim_id));
  for (const c of claims) {
    g.setNode(c.claim_id, { width: 220, height: 74 });
  }
  const visibleEdges = edges.filter((e) => idSet.has(e.from) && idSet.has(e.to));
  for (const e of visibleEdges) {
    if (e.kind === "supports") {
      g.setEdge(e.from, e.to);
    }
  }
  dagre.layout(g);

  const nodes: Node[] = claims.map((c) => {
    const pos = g.node(c.claim_id) ?? { x: 0, y: 0 };
    const col = KIND_COLOR[c.knowledge_type] ?? "#64748b";
    const isSel = c.claim_id === selectedId;
    return {
      id: c.claim_id,
      position: { x: pos.x - 110, y: pos.y - 37 },
      data: {
        label: (
          <div style={{ textAlign: "left", lineHeight: 1.25 }}>
            <div style={{ fontSize: 10, fontWeight: 700, color: col, textTransform: "uppercase" }}>
              {KIND_LABEL[c.knowledge_type]} · {c.recall_priority}
            </div>
            <div style={{ fontSize: 12, fontWeight: 600, marginTop: 2, overflow: "hidden", textOverflow: "ellipsis", whiteSpace: "nowrap" }}>
              {c.title}
            </div>
            <div style={{ fontSize: 10, opacity: 0.7, fontFamily: "monospace", marginTop: 2 }}>{c.claim_id}</div>
          </div>
        ),
      },
      style: {
        width: 220,
        padding: "8px 10px",
        borderRadius: 8,
        border: `${isSel ? 2.5 : 1.5}px solid ${col}`,
        background: isSel ? "rgba(99, 102, 241, 0.2)" : "#0f172a",
        color: "#f8fafc",
        boxShadow: isSel ? `0 0 0 3px ${col}44` : "none",
      },
    };
  });

  const rfEdges: Edge[] = visibleEdges.map((e, i) => ({
    id: `${e.kind}-${e.from}-${e.to}-${i}`,
    source: e.from,
    target: e.to,
    animated: e.kind === "supports",
    style: {
      stroke: e.kind === "supports" ? "#94a3b8" : "#64748b",
      strokeWidth: e.kind === "supports" ? 1.8 : 1.3,
      strokeDasharray: e.kind === "related" ? "5 4" : undefined,
    },
    markerEnd: e.kind === "supports" ? { type: MarkerType.ArrowClosed, color: "#94a3b8" } : undefined,
  }));

  return { nodes, rfEdges };
}

export default function Knowledge() {
  const [snap, setSnap] = useState<GraphSnapshot | null>(null);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string | null>(null);
  const [viewMode, setViewMode] = useState<"graph" | "list">("graph");
  const [kindFilter, setKindFilter] = useState<KnowledgeType | "all">("all");
  const [search, setSearch] = useState("");
  const [selectedId, setSelectedId] = useState<string | null>(null);
  const [revisions, setRevisions] = useState<ClaimRevision[]>([]);
  const [copiedId, setCopiedId] = useState<string | null>(null);

  // Quick finding composer
  const [showAddFinding, setShowAddFinding] = useState(false);
  const [fTitle, setFTitle] = useState("");
  const [fContent, setFContent] = useState("");
  const [fSources, setFSources] = useState("");
  const [fPriority, setFPriority] = useState<RecallPriority>("medium");
  const [fErr, setFErr] = useState<string | null>(null);

  const loadGraph = useCallback(async () => {
    setLoading(true);
    setError(null);
    try {
      const r = await fetch("/api/knowledge/graph", { credentials: "same-origin" });
      if (!r.ok) throw new Error(`HTTP ${r.status}`);
      const data: GraphSnapshot = await r.json();
      setSnap(data);
      if (data.claims.length > 0 && !selectedId) {
        setSelectedId(data.claims[data.claims.length - 1].claim_id);
      }
    } catch (e) {
      setError(e instanceof Error ? e.message : String(e));
    } finally {
      setLoading(false);
    }
  }, [selectedId]);

  useEffect(() => {
    void loadGraph();
  }, [loadGraph]);

  useEffect(() => {
    if (!selectedId) {
      setRevisions([]);
      return;
    }
    fetch(`/api/knowledge/claims/${encodeURIComponent(selectedId)}`, { credentials: "same-origin" })
      .then((r) => (r.ok ? r.json() : null))
      .then((d) => setRevisions(d?.revisions ?? []))
      .catch(() => setRevisions([]));
  }, [selectedId]);

  const filteredClaims = useMemo(() => {
    if (!snap) return [];
    const q = search.trim().toLowerCase();
    return snap.claims.filter((c) => {
      if (kindFilter !== "all" && c.knowledge_type !== kindFilter) return false;
      if (!q) return true;
      return (
        c.claim_id.toLowerCase().includes(q) ||
        c.title.toLowerCase().includes(q) ||
        c.content.toLowerCase().includes(q)
      );
    });
  }, [snap, kindFilter, search]);

  const { nodes, rfEdges } = useMemo(
    () => layoutGraph(filteredClaims, snap?.edges ?? [], selectedId),
    [filteredClaims, snap?.edges, selectedId],
  );

  const selectedClaim = useMemo(
    () => snap?.claims.find((c) => c.claim_id === selectedId) ?? null,
    [snap, selectedId],
  );

  async function createFinding() {
    setFErr(null);
    const sources = fSources
      .split(/[\s,]+/)
      .map((s) => s.trim())
      .filter(Boolean);
    try {
      const r = await fetch("/api/knowledge/findings", {
        method: "POST",
        credentials: "same-origin",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({
          title: fTitle,
          content: fContent,
          sources,
          recall_priority: fPriority,
        }),
      });
      const data = await r.json();
      if (!r.ok) {
        setFErr(data?.error ?? `HTTP ${r.status}`);
        return;
      }
      setFTitle("");
      setFContent("");
      setFSources("");
      setShowAddFinding(false);
      setSelectedId(data.claim_id);
      await loadGraph();
    } catch (e) {
      setFErr(e instanceof Error ? e.message : String(e));
    }
  }

  async function removeFinding(cid: string) {
    const r = await fetch(`/api/knowledge/findings/${encodeURIComponent(cid)}`, {
      method: "DELETE",
      credentials: "same-origin",
    });
    if (!r.ok) {
      const d = await r.json().catch(() => ({}));
      setError(d?.error ?? `Delete failed (HTTP ${r.status})`);
      return;
    }
    setSelectedId(null);
    await loadGraph();
  }

  return (
    <main className={css.wrap}>
      <div className={css.header}>
        <div className={css.titleGroup}>
          <h1>Knowledge Graph</h1>
          <p className={css.subtitle}>
            Provenance-locked claims, verbatim file/PDF spans, formal-proof trust cones, and synthesized findings
          </p>
        </div>
        <div className={css.controls}>
          <input
            className={css.searchInput}
            placeholder="Filter claims, IDs, or text..."
            value={search}
            onChange={(e) => setSearch(e.target.value)}
          />
          <button
            className={`${css.pillBtn} ${viewMode === "graph" ? css.pillBtnActive : ""}`}
            onClick={() => setViewMode("graph")}
          >
            Graph
          </button>
          <button
            className={`${css.pillBtn} ${viewMode === "list" ? css.pillBtnActive : ""}`}
            onClick={() => setViewMode("list")}
          >
            List
          </button>
          <button className={css.pillBtn} onClick={() => setShowAddFinding((v) => !v)}>
            {showAddFinding ? "Cancel" : "+ Add Finding"}
          </button>
          <button className={css.pillBtn} onClick={() => void loadGraph()}>
            Refresh
          </button>
        </div>
      </div>

      {snap && (
        <div className={css.statsRow}>
          <button
            className={`${css.pillBtn} ${kindFilter === "all" ? css.pillBtnActive : ""}`}
            onClick={() => setKindFilter("all")}
          >
            All ({snap.claims.length})
          </button>
          {(Object.keys(KIND_LABEL) as KnowledgeType[]).map((k) => (
            <button
              key={k}
              className={`${css.pillBtn} ${kindFilter === k ? css.pillBtnActive : ""}`}
              onClick={() => setKindFilter(k)}
              style={{ borderColor: KIND_COLOR[k] }}
            >
              {KIND_LABEL[k]} ({snap.counts_by_kind[k] ?? 0})
            </button>
          ))}
        </div>
      )}

      {showAddFinding && (
        <div className={css.formBox}>
          <strong>Synthesize a Finding</strong>
          <div className={css.formRow}>
            <input
              className={css.input}
              style={{ flex: 2 }}
              placeholder="Finding headline (<= 80 chars)"
              value={fTitle}
              onChange={(e) => setFTitle(e.target.value)}
            />
            <input
              className={css.input}
              style={{ flex: 2 }}
              placeholder="Source claim IDs (comma/space separated, e.g. C-aaa, C-bbb)"
              value={fSources}
              onChange={(e) => setFSources(e.target.value)}
            />
            <select
              className={css.select}
              value={fPriority}
              onChange={(e) => setFPriority(e.target.value as RecallPriority)}
            >
              <option value="high">High priority</option>
              <option value="medium">Medium priority</option>
              <option value="low">Low priority</option>
            </select>
          </div>
          <textarea
            className={css.textarea}
            placeholder="State what the backing evidence implies (not just raw values)..."
            value={fContent}
            onChange={(e) => setFContent(e.target.value)}
          />
          {fErr && <div className={css.err}>{fErr}</div>}
          <div>
            <button className={`${css.pillBtn} ${css.pillBtnActive}`} onClick={() => void createFinding()}>
              Save Finding
            </button>
          </div>
        </div>
      )}

      {error && <div className={css.err}>Error: {error}</div>}

      <div className={css.grid}>
        <div className={css.canvasBox}>
          {loading ? (
            <div className={css.emptyState}>Loading Knowledge Graph...</div>
          ) : filteredClaims.length === 0 ? (
            <div className={css.emptyState}>
              <p>No claims recorded yet.</p>
              <p style={{ fontSize: "0.84rem" }}>
                Record one with <code>fisher forensics File.lean --target MyThm --record-claim</code>,{" "}
                <code>fisher claims capture-file</code>, or connect <code>fisher research-mcp</code>.
              </p>
            </div>
          ) : viewMode === "graph" ? (
            <div style={{ width: "100%", height: "100%", minHeight: 520 }}>
              <ReactFlow
                nodes={nodes}
                edges={rfEdges}
                fitView
                onNodeClick={(_, node) => setSelectedId(node.id)}
              >
                <Background />
                <Controls />
                <MiniMap />
              </ReactFlow>
            </div>
          ) : (
            <div className={css.listBox}>
              {filteredClaims.map((c) => (
                <button
                  key={c.claim_id}
                  className={`${css.claimRow} ${c.claim_id === selectedId ? css.claimRowSelected : ""}`}
                  onClick={() => setSelectedId(c.claim_id)}
                >
                  <div className={css.claimMeta}>
                    <span className={css.badge} style={{ background: KIND_COLOR[c.knowledge_type], color: "#fff" }}>
                      {KIND_LABEL[c.knowledge_type]}
                    </span>
                    <span>{c.claim_id}</span>
                    <span>· priority: {c.recall_priority}</span>
                    <span>· rev {c.revision}</span>
                  </div>
                  <div style={{ fontWeight: 600 }}>{c.title}</div>
                  <div style={{ fontSize: "0.82rem", opacity: 0.8, marginTop: 3 }}>{c.content}</div>
                </button>
              ))}
            </div>
          )}
        </div>

        <aside className={css.inspector}>
          {!selectedClaim ? (
            <div className={css.emptyState}>Select a claim node to inspect its verified provenance.</div>
          ) : (
            <>
              <div className={css.claimMeta}>
                <span
                  className={css.badge}
                  style={{ background: KIND_COLOR[selectedClaim.knowledge_type], color: "#fff" }}
                >
                  {KIND_LABEL[selectedClaim.knowledge_type]}
                </span>
                <span>priority: {selectedClaim.recall_priority}</span>
                <span>rev {selectedClaim.revision}</span>
              </div>
              <h2 style={{ margin: 0, fontSize: "1.1rem" }}>{selectedClaim.title}</h2>
              <div className={css.citeBar}>
                <span>{selectedClaim.citation}</span>
                <button
                  className={css.pillBtn}
                  onClick={() => {
                    void navigator.clipboard?.writeText(selectedClaim.citation);
                    setCopiedId(selectedClaim.claim_id);
                    setTimeout(() => setCopiedId(null), 1500);
                  }}
                >
                  {copiedId === selectedClaim.claim_id ? "Copied" : "Copy pill"}
                </button>
              </div>
              <p style={{ margin: 0, lineHeight: 1.5 }}>{selectedClaim.content}</p>

              <div>
                <strong>Provenance Sources ({selectedClaim.sources.length})</strong>
                <div style={{ display: "flex", flexDirection: "column", gap: 8, marginTop: 6 }}>
                  {selectedClaim.sources.map((s, idx) => (
                    <div key={idx} className={css.sourceCard}>
                      {s.source_type === "claim" && s.source_claim_id && (
                        <button className={css.pillBtn} onClick={() => setSelectedId(s.source_claim_id!)}>
                          Supports via {s.source_claim_id}
                        </button>
                      )}
                      {s.source_type === "file_span" && (
                        <>
                          <div style={{ fontWeight: 600, marginBottom: 4 }}>
                            {s.file_path}
                            {s.start_line ? `:${s.start_line}${s.end_line && s.end_line !== s.start_line ? `-${s.end_line}` : ""}` : ""}
                            {s.page ? ` (p. ${s.page})` : ""}
                          </div>
                          <pre className={css.quoteBlock}>{s.content}</pre>
                        </>
                      )}
                      {s.source_type === "figure_file" && (
                        <div>
                          Figure: <code>{s.file_path}</code> (sha256: <code>{s.sha256?.slice(0, 12)}</code>)
                        </div>
                      )}
                      {s.source_type === "formal_proof" && (
                        <div style={{ display: "flex", flexDirection: "column", gap: 4 }}>
                          <div>
                            <strong>{s.prover}</strong>: <code>{s.declaration}</code> in <code>{s.file_path}</code>
                          </div>
                          <div>
                            Sorries: <strong>{s.sorry_count ?? 0}</strong> · Axioms:{" "}
                            <strong>{s.axioms?.length ?? 0}</strong> · Flags: <strong>{s.flags?.length ?? 0}</strong>
                          </div>
                          {s.axioms && s.axioms.length > 0 && (
                            <div style={{ fontSize: "0.78rem", opacity: 0.85 }}>Axioms: {s.axioms.join(", ")}</div>
                          )}
                          {s.flags && s.flags.length > 0 && (
                            <div style={{ fontSize: "0.78rem", color: "#fbbf24" }}>Flags: {s.flags.join(", ")}</div>
                          )}
                        </div>
                      )}
                      {s.source_type === "runtime" && (
                        <div>
                          Runtime {s.kind}: <code>{s.label}</code>
                        </div>
                      )}
                    </div>
                  ))}
                </div>
              </div>

              {selectedClaim.related_ids.length > 0 && (
                <div>
                  <strong>Related Claims</strong>
                  <div style={{ display: "flex", flexWrap: "wrap", gap: 6, marginTop: 6 }}>
                    {selectedClaim.related_ids.map((rid) => (
                      <button key={rid} className={css.pillBtn} onClick={() => setSelectedId(rid)}>
                        {rid}
                      </button>
                    ))}
                  </div>
                </div>
              )}

              {revisions.length > 0 && (
                <div>
                  <strong>Revision History ({revisions.length} prior)</strong>
                  <div style={{ display: "flex", flexDirection: "column", gap: 6, marginTop: 6 }}>
                    {revisions.map((rv) => (
                      <div key={rv.revision} className={css.sourceCard}>
                        <div style={{ fontSize: "0.75rem", opacity: 0.7 }}>
                          rev {rv.revision} · {rv.recorded_at}
                        </div>
                        <div style={{ fontWeight: 600 }}>{rv.title}</div>
                        <div style={{ fontSize: "0.8rem" }}>{rv.content}</div>
                      </div>
                    ))}
                  </div>
                </div>
              )}

              {selectedClaim.knowledge_type === "finding" && (
                <div>
                  <button
                    className={css.pillBtn}
                    style={{ borderColor: "#ef4444", color: "#f87171" }}
                    onClick={() => void removeFinding(selectedClaim.claim_id)}
                  >
                    Delete Finding
                  </button>
                </div>
              )}
            </>
          )}
        </aside>
      </div>
    </main>
  );
}
