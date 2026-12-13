import { useEffect, useRef, useState, type DragEvent } from "react";
import { useSearchParams } from "react-router-dom";
import {
  api,
  type ForensicsLoadResponse,
  type ForensicsNode,
  type ForensicsNodeDetail,
  type ForensicsPathResult,
  type ForensicsSubgraph,
} from "../api";
import { DeclarationGraph, NamespaceGraph } from "../components/ForensicsGraph";
import css from "./forensics.module.css";

type ViewMode = "cone" | "namespaces" | "path";
type SliceDir = "backward" | "forward" | "both";
type EdgeFilter = "all" | "statement" | "body";

function flagExplanation(flag: string, aliasTargets: string[]): string {
  switch (flag) {
    case "sorry":
      return "Contains `sorry` or `admit` in proof body — proof is incomplete.";
    case "axiom":
      return "Declared as an `axiom` — unproved trust assumption.";
    case "native_decide":
      return "Uses `native_decide` — trusts compiled code / Lean runtime outside kernel.";
    case "unsafe":
      return "Uses `unsafe`, `partial`, `implemented_by`, or `extern`.";
    case "classical":
      return "Relies on classical choice (`Classical.*`).";
    case "alias_def":
      return aliasTargets.length
        ? `Thin alias definition — directly unfolds to: ${aliasTargets.join(", ")}.`
        : "Thin alias definition — inspect what it unfolds to.";
    default:
      return flag;
  }
}

export default function Forensics() {
  const [params, setParams] = useSearchParams();
  const [pathInput, setPathInput] = useState(params.get("path") ?? "");
  const [loadedPath, setLoadedPath] = useState<string | null>(null);
  const [uploadLabel, setUploadLabel] = useState<string | null>(null);
  const [loaded, setLoaded] = useState<ForensicsLoadResponse | null>(null);
  const [loading, setLoading] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [dragging, setDragging] = useState(false);
  const dragDepth = useRef(0);
  const fileInputRef = useRef<HTMLInputElement | null>(null);

  // View mode & slice controls
  const [mode, setMode] = useState<ViewMode>("cone");
  const [focusId, setFocusId] = useState<string | null>(params.get("focus"));
  const [dir, setDir] = useState<SliceDir>("backward");
  const [depth, setDepth] = useState<number>(2);
  const [edgeKind, setEdgeKind] = useState<EdgeFilter>("all");
  const [limit, setLimit] = useState<number>(80);

  // Graph & inspector state
  const [subgraph, setSubgraph] = useState<ForensicsSubgraph | null>(null);
  const [selectedId, setSelectedId] = useState<string | null>(null);
  const [detail, setDetail] = useState<ForensicsNodeDetail | null>(null);
  const [selectedNs, setSelectedNs] = useState<string | null>(null);

  // Search / sidebar filters
  const [searchQ, setSearchQ] = useState("");
  const [kindFilter, setKindFilter] = useState("");
  const [flagFilter, setFlagFilter] = useState("");
  const [nsFilter, setNsFilter] = useState("");
  const [searchHits, setSearchHits] = useState<ForensicsNode[]>([]);

  // Path finder
  const [pathFrom, setPathFrom] = useState("");
  const [pathTo, setPathTo] = useState("");
  const [undirected, setUndirected] = useState(false);
  const [pathResult, setPathResult] = useState<ForensicsPathResult | null>(null);

  // Export feedback
  const [copyMsg, setCopyMsg] = useState<string | null>(null);

  async function doLoad(targetPath: string, reload = false, initialFocus?: string | null) {
    const trimmed = targetPath.trim();
    if (!trimmed) return;
    setLoading(true);
    setError(null);
    try {
      const res = await api.forensicsLoad(trimmed, reload);
      setLoaded(res);
      setLoadedPath(res.summary.root);
      setUploadLabel(null);
      setPathInput(res.summary.root);
      setParams((prev) => {
        const next = new URLSearchParams(prev);
        next.set("path", res.summary.root);
        return next;
      });
      setSearchHits(res.summary.headlines);
      const firstFocus = initialFocus ?? res.summary.headlines[0]?.id ?? null;
      setFocusId(firstFocus);
      setSelectedId(firstFocus);
      setPathResult(null);
    } catch (e) {
      setError(e instanceof Error ? e.message : String(e));
    } finally {
      setLoading(false);
    }
  }

  async function doUploadFiles(fileList: FileList | File[]) {
    const all = Array.from(fileList);
    if (all.length === 0) return;
    const leanFiles = all.filter((f) => f.name.endsWith(".lean"));
    if (leanFiles.length === 0) {
      setError("Please select or drop at least one .lean file.");
      return;
    }
    setLoading(true);
    setError(null);
    try {
      const payload = await Promise.all(
        leanFiles.map(async (f) => ({
          path: (f.webkitRelativePath && f.webkitRelativePath.endsWith(".lean") ? f.webkitRelativePath : f.name),
          content: await f.text(),
        })),
      );
      const label = leanFiles.length === 1 ? leanFiles[0].name : `${leanFiles.length} uploaded .lean files`;
      const res = await api.forensicsUpload(payload, label);
      setLoaded(res);
      setLoadedPath(res.summary.root);
      setUploadLabel(label);
      setParams((prev) => {
        const next = new URLSearchParams(prev);
        next.delete("path");
        next.delete("focus");
        return next;
      });
      setSearchHits(res.summary.headlines);
      const firstFocus = res.summary.headlines[0]?.id ?? null;
      setFocusId(firstFocus);
      setSelectedId(firstFocus);
      setPathResult(null);
    } catch (e) {
      setError(e instanceof Error ? e.message : String(e));
    } finally {
      setLoading(false);
      if (fileInputRef.current) fileInputRef.current.value = "";
    }
  }

  function onDragEnter(e: DragEvent<HTMLDivElement>) {
    if (!e.dataTransfer.types.includes("Files")) return;
    e.preventDefault();
    dragDepth.current += 1;
    setDragging(true);
  }

  function onDragOver(e: DragEvent<HTMLDivElement>) {
    if (!e.dataTransfer.types.includes("Files")) return;
    e.preventDefault();
    e.dataTransfer.dropEffect = "copy";
  }

  function onDragLeave(e: DragEvent<HTMLDivElement>) {
    if (!e.dataTransfer.types.includes("Files")) return;
    e.preventDefault();
    dragDepth.current = Math.max(0, dragDepth.current - 1);
    if (dragDepth.current === 0) setDragging(false);
  }

  function onDrop(e: DragEvent<HTMLDivElement>) {
    e.preventDefault();
    dragDepth.current = 0;
    setDragging(false);
    if (e.dataTransfer.files && e.dataTransfer.files.length > 0) {
      void doUploadFiles(e.dataTransfer.files);
    }
  }

  // Auto-load if ?path=... is present in URL
  useEffect(() => {
    const initialPath = params.get("path");
    if (initialPath && !loadedPath) {
      void doLoad(initialPath, false, params.get("focus"));
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  // Fetch focused subgraph whenever cone controls change
  useEffect(() => {
    if (!loadedPath || !focusId || mode !== "cone") return;
    let cancelled = false;
    api
      .forensicsSubgraph(loadedPath, [focusId], { dir, depth, edgeKind, limit })
      .then((res) => {
        if (!cancelled) setSubgraph(res);
      })
      .catch((e) => {
        if (!cancelled) setError(e instanceof Error ? e.message : String(e));
      });
    return () => {
      cancelled = true;
    };
  }, [loadedPath, focusId, dir, depth, edgeKind, limit, mode]);

  // Fetch node dossier when selectedId changes
  useEffect(() => {
    if (!loadedPath || !selectedId) {
      setDetail(null);
      return;
    }
    let cancelled = false;
    api
      .forensicsNode(loadedPath, selectedId)
      .then((res) => {
        if (!cancelled) setDetail(res);
      })
      .catch(() => {
        if (!cancelled) setDetail(null);
      });
    return () => {
      cancelled = true;
    };
  }, [loadedPath, selectedId]);

  // Live sidebar search
  useEffect(() => {
    if (!loadedPath) return;
    if (!searchQ.trim() && !kindFilter && !flagFilter && !nsFilter) {
      setSearchHits(loaded?.summary.headlines ?? []);
      return;
    }
    let cancelled = false;
    const timer = window.setTimeout(() => {
      api
        .forensicsSearch(loadedPath, {
          q: searchQ.trim() || undefined,
          kind: kindFilter || undefined,
          flag: flagFilter || undefined,
          namespace: nsFilter || undefined,
          limit: 60,
        })
        .then((res) => {
          if (!cancelled) setSearchHits(res.results);
        })
        .catch(() => {});
    }, 150);
    return () => {
      cancelled = true;
      window.clearTimeout(timer);
    };
  }, [loadedPath, searchQ, kindFilter, flagFilter, nsFilter, loaded]);

  async function runPathSearch() {
    if (!loadedPath || !pathFrom.trim() || !pathTo.trim()) return;
    setError(null);
    try {
      const res = await api.forensicsPath(loadedPath, pathFrom.trim(), pathTo.trim(), {
        edgeKind,
        undirected,
      });
      setPathResult(res);
      if (res.nodes.length > 0) {
        setSelectedId(res.nodes[0].id);
      }
    } catch (e) {
      setError(e instanceof Error ? e.message : String(e));
    }
  }

  async function copyExport(format: "mermaid" | "dot") {
    if (!loadedPath || !focusId) return;
    try {
      const res = await api.forensicsExport(loadedPath, [focusId], format, {
        dir,
        depth,
        edgeKind,
        limit,
      });
      await navigator.clipboard.writeText(res.content);
      setCopyMsg(`Copied ${format.toUpperCase()}!`);
      window.setTimeout(() => setCopyMsg(null), 2000);
    } catch (e) {
      setCopyMsg(e instanceof Error ? e.message : "Copy failed");
    }
  }

  function focusDeclaration(id: string) {
    setMode("cone");
    setFocusId(id);
    setSelectedId(id);
    setParams((prev) => {
      const next = new URLSearchParams(prev);
      if (loadedPath && !loadedPath.startsWith("upload:")) {
        next.set("path", loadedPath);
        next.set("focus", id);
      }
      return next;
    });
  }

  const summary = loaded?.summary;
  const isUploaded = Boolean(loadedPath?.startsWith("upload:"));

  return (
    <div
      className={css.page}
      onDragEnter={onDragEnter}
      onDragOver={onDragOver}
      onDragLeave={onDragLeave}
      onDrop={onDrop}
    >
      {dragging && (
        <div className={css.dropOverlay} data-testid="forensics-drop-overlay">
          <div className={css.dropOverlayCard}>Drop .lean file(s) to analyze</div>
        </div>
      )}

      <h1>Proof Forensics</h1>
      <p className="muted" style={{ marginTop: 0 }}>
        Inspect how Lean 4 definitions, lemmas, and theorems actually connect — separating{" "}
        <strong>statement</strong> claims from <strong>body/proof</strong> dependencies and surfacing
        integrity flags offline.
      </p>

      <input
        ref={fileInputRef}
        type="file"
        accept=".lean"
        multiple
        className={css.hiddenInput}
        data-testid="forensics-file-input"
        onChange={(e) => {
          if (e.target.files) void doUploadFiles(e.target.files);
        }}
      />

      <form
        className={css.loaderBar}
        onSubmit={(e) => {
          e.preventDefault();
          void doLoad(pathInput, false);
        }}
      >
        <input
          type="text"
          className={css.pathInput}
          placeholder="/path/to/Proof.lean or /path/to/lake-project"
          value={pathInput}
          onChange={(e) => setPathInput(e.target.value)}
          aria-label="Lean file or project directory path"
        />
        <button type="submit" className={`${css.btn} ${css.btnPrimary}`} disabled={loading}>
          {loading ? "Analyzing…" : "Analyze path"}
        </button>
        <button
          type="button"
          className={css.btn}
          disabled={loading}
          data-testid="forensics-upload-btn"
          onClick={() => fileInputRef.current?.click()}
        >
          Upload .lean
        </button>
        {loadedPath && !isUploaded && (
          <button
            type="button"
            className={css.btn}
            disabled={loading}
            onClick={() => void doLoad(loadedPath, true, focusId)}
          >
            Reload
          </button>
        )}
      </form>

      {error && <div className={css.error}>{error}</div>}

      {!summary && !loading && (
        <div
          className={`${css.dropZone} ${dragging ? css.dropZoneActive : ""}`}
          role="button"
          tabIndex={0}
          data-testid="forensics-dropzone"
          onClick={() => fileInputRef.current?.click()}
          onKeyDown={(e) => {
            if (e.key === "Enter" || e.key === " ") {
              e.preventDefault();
              fileInputRef.current?.click();
            }
          }}
        >
          <div className={css.dropZoneTitle}>Drag &amp; drop Lean 4 file(s) here, or click to upload</div>
          <div className={css.dropZoneHint}>
            Supports single standalone <code>.lean</code> files or multiple <code>.lean</code> files at once — analyzed
            in memory without needing a Lean toolchain.
          </div>
        </div>
      )}

      {summary && (
        <>
          <div className={css.summaryStrip} data-testid="forensics-summary">
            {uploadLabel && <span className={css.uploadBadge}>Uploaded: {uploadLabel}</span>}
            <span>
              <strong>{summary.nodeCount.toLocaleString()}</strong> declarations across{" "}
              <strong>{summary.fileCount}</strong> file{summary.fileCount === 1 ? "" : "s"}
            </span>
            <span>
              <strong>{summary.statementEdgeCount.toLocaleString()}</strong> statement edges
            </span>
            <span>
              <strong>{summary.bodyEdgeCount.toLocaleString()}</strong> body edges
            </span>
            {Object.entries(summary.flagCounts).map(([fl, cnt]) => (
              <button
                key={fl}
                type="button"
                className={css.linkChip}
                onClick={() => {
                  setFlagFilter(flagFilter === fl ? "" : fl);
                  setSearchQ("");
                }}
              >
                {fl}: {cnt}
              </button>
            ))}
          </div>

          {summary.fileFlags.length > 0 && (
            <div className={css.fileFlagsBanner} data-testid="forensics-file-flags">
              <strong>File-level forensic signals ({summary.fileFlags.length}):</strong>
              <ul>
                {summary.fileFlags.slice(0, 8).map((ff, idx) => (
                  <li key={`${ff.file}-${ff.line}-${idx}`}>
                    <strong>[{ff.kind}]</strong> <code>{ff.file}:{ff.line}</code> — <code>{ff.text}</code>
                  </li>
                ))}
              </ul>
            </div>
          )}

          <div className={css.workbench}>
            {/* Left sidebar: mode tabs + search/filter + declaration list */}
            <aside className={css.panel}>
              <div className={css.modeTabs}>
                <button
                  type="button"
                  className={`${css.modeTab} ${mode === "cone" ? css.modeTabActive : ""}`}
                  onClick={() => setMode("cone")}
                >
                  Cone
                </button>
                <button
                  type="button"
                  className={`${css.modeTab} ${mode === "namespaces" ? css.modeTabActive : ""}`}
                  onClick={() => setMode("namespaces")}
                >
                  Namespaces
                </button>
                <button
                  type="button"
                  className={`${css.modeTab} ${mode === "path" ? css.modeTabActive : ""}`}
                  onClick={() => setMode("path")}
                >
                  Path
                </button>
              </div>

              <div className={css.filterRow}>
                <input
                  type="text"
                  className={css.input}
                  placeholder="Search declarations or statements…"
                  value={searchQ}
                  onChange={(e) => setSearchQ(e.target.value)}
                />
                <div className={css.filterInline}>
                  <select className={css.select} value={kindFilter} onChange={(e) => setKindFilter(e.target.value)}>
                    <option value="">All kinds</option>
                    <option value="theorem">theorem</option>
                    <option value="lemma">lemma</option>
                    <option value="def">def</option>
                    <option value="abbrev">abbrev</option>
                    <option value="structure">structure</option>
                    <option value="inductive">inductive</option>
                    <option value="axiom">axiom</option>
                  </select>
                  <select className={css.select} value={flagFilter} onChange={(e) => setFlagFilter(e.target.value)}>
                    <option value="">All flags</option>
                    <option value="alias_def">alias_def</option>
                    <option value="sorry">sorry</option>
                    <option value="axiom">axiom</option>
                    <option value="unsafe">unsafe</option>
                    <option value="native_decide">native_decide</option>
                    <option value="classical">classical</option>
                  </select>
                </div>
                {nsFilter && (
                  <div className={css.filterInline}>
                    <span className="muted" style={{ fontSize: "0.74rem", flex: 1 }}>
                      NS: <code>{nsFilter}</code>
                    </span>
                    <button type="button" className={css.linkChip} onClick={() => setNsFilter("")}>
                      clear
                    </button>
                  </div>
                )}
              </div>

              <ul className={css.declList} data-testid="forensics-decl-list">
                {searchHits.map((n) => (
                  <li
                    key={n.id}
                    className={`${css.declItem} ${selectedId === n.id ? css.declItemActive : ""}`}
                    onClick={() => focusDeclaration(n.id)}
                  >
                    <div className={css.declItemTitle} title={n.name}>
                      {n.shortName}
                    </div>
                    <div className={css.declItemMeta}>
                      <span>
                        {n.kind} · L{n.startLine}
                      </span>
                      <span>
                        {n.outDegree}→ / ←{n.inDegree}
                      </span>
                    </div>
                    {n.flags.length > 0 && (
                      <div className={css.flagRow}>
                        {n.flags.map((f) => (
                          <span key={f} className={`${css.flagChip} ${f === "alias_def" ? css.flagWarn : css.flagCritical}`}>
                            {f}
                          </span>
                        ))}
                      </div>
                    )}
                  </li>
                ))}
              </ul>
            </aside>

            {/* Center canvas */}
            <section>
              {mode === "cone" && (
                <>
                  <div className={css.controlsBar}>
                    <label>
                      Direction
                      <select
                        className={css.select}
                        value={dir}
                        onChange={(e) => setDir(e.target.value as SliceDir)}
                      >
                        <option value="backward">Depends on (↓)</option>
                        <option value="forward">Used by (↑)</option>
                        <option value="both">Both (↕)</option>
                      </select>
                    </label>
                    <label>
                      Depth
                      <select
                        className={css.select}
                        value={depth}
                        onChange={(e) => setDepth(Number(e.target.value))}
                      >
                        {[1, 2, 3, 4, 5].map((d) => (
                          <option key={d} value={d}>
                            {d} hop{d === 1 ? "" : "s"}
                          </option>
                        ))}
                      </select>
                    </label>
                    <label>
                      Edges
                      <select
                        className={css.select}
                        value={edgeKind}
                        onChange={(e) => setEdgeKind(e.target.value as EdgeFilter)}
                      >
                        <option value="all">Statement + Body</option>
                        <option value="statement">Statement only</option>
                        <option value="body">Body / Proof only</option>
                      </select>
                    </label>
                    <label>
                      Max nodes
                      <select
                        className={css.select}
                        value={limit}
                        onChange={(e) => setLimit(Number(e.target.value))}
                      >
                        {[40, 80, 150, 250].map((n) => (
                          <option key={n} value={n}>
                            {n}
                          </option>
                        ))}
                      </select>
                    </label>
                    <button type="button" className={css.btn} onClick={() => void copyExport("mermaid")}>
                      Copy Mermaid
                    </button>
                    <button type="button" className={css.btn} onClick={() => void copyExport("dot")}>
                      Copy DOT
                    </button>
                    {copyMsg && <span className="muted">{copyMsg}</span>}
                    {subgraph?.truncated && (
                      <span className={css.error}>
                        Showing {subgraph.nodes.length} of {subgraph.totalReachable} reachable nodes
                      </span>
                    )}
                  </div>
                  <DeclarationGraph
                    decls={subgraph?.nodes ?? []}
                    edges={subgraph?.edges ?? []}
                    focusIds={subgraph?.focus ?? []}
                    selectedId={selectedId}
                    onSelect={(id) => setSelectedId(id)}
                    onFocus={(id) => focusDeclaration(id)}
                  />
                </>
              )}

              {mode === "namespaces" && loaded && (
                <>
                  <div className={css.controlsBar}>
                    <span className="muted">
                      Namespace macro map ({loaded.overview.nodes.length} namespaces). Click any namespace to
                      filter declarations on the left.
                    </span>
                  </div>
                  <NamespaceGraph
                    overview={loaded.overview}
                    selectedNs={selectedNs}
                    onSelectNs={(ns) => {
                      setSelectedNs(ns);
                      setNsFilter(ns);
                    }}
                  />
                </>
              )}

              {mode === "path" && (
                <>
                  <div className={css.controlsBar}>
                    <input
                      type="text"
                      className={css.input}
                      placeholder="From declaration (e.g. main_theorem)"
                      value={pathFrom}
                      onChange={(e) => setPathFrom(e.target.value)}
                    />
                    <span>→</span>
                    <input
                      type="text"
                      className={css.input}
                      placeholder="To declaration (e.g. Core.Target)"
                      value={pathTo}
                      onChange={(e) => setPathTo(e.target.value)}
                    />
                    <label>
                      <input
                        type="checkbox"
                        checked={undirected}
                        onChange={(e) => setUndirected(e.target.checked)}
                      />
                      Undirected fallback
                    </label>
                    <button type="button" className={`${css.btn} ${css.btnPrimary}`} onClick={() => void runPathSearch()}>
                      Find path
                    </button>
                  </div>

                  {pathResult && (
                    <div className={css.pathBox} data-testid="forensics-path-result">
                      {!pathResult.found ? (
                        <strong>
                          No dependency path found from <code>{pathResult.from}</code> to{" "}
                          <code>{pathResult.to}</code>.
                        </strong>
                      ) : (
                        <>
                          <strong>
                            Shortest {pathResult.directed ? "directed" : "undirected"} path (
                            {pathResult.steps.length} hop{pathResult.steps.length === 1 ? "" : "s"}):
                          </strong>
                          {pathResult.steps.map((s, idx) => (
                            <div key={idx} className={css.pathStep}>
                              {s.from} {s.reverse ? `<-[${s.kind}]-` : `-[${s.kind}]->`} {s.to}
                            </div>
                          ))}
                        </>
                      )}
                    </div>
                  )}

                  <DeclarationGraph
                    decls={pathResult?.found ? pathResult.nodes : []}
                    edges={
                      pathResult?.found
                        ? pathResult.steps.map((s) => ({ from: s.from, to: s.to, kind: s.kind }))
                        : []
                    }
                    focusIds={pathResult?.found ? [pathResult.from, pathResult.to] : []}
                    selectedId={selectedId}
                    onSelect={(id) => setSelectedId(id)}
                    onFocus={(id) => focusDeclaration(id)}
                  />
                </>
              )}

              <div className={css.legend}>
                <span>
                  <span className={css.legendSwatchStmt} />
                  Statement edge (in type / claim)
                </span>
                <span>
                  <span className={css.legendSwatchBody} />
                  Body edge (in def RHS / proof body)
                </span>
                <span>Double-click any node to re-center the cone.</span>
              </div>
            </section>

            {/* Right Forensic Inspector */}
            <aside className={`${css.panel} ${css.inspector}`} data-testid="forensics-inspector">
              {!detail ? (
                <p className="muted">Click any node in the graph to inspect its dependencies, trust cone, and source.</p>
              ) : (
                <>
                  <div className={css.inspectorTitle}>{detail.node.name}</div>
                  <div className="muted" style={{ fontSize: "0.75rem" }}>
                    {detail.node.kind} · {detail.node.file}:L{detail.node.startLine}–{detail.node.endLine}
                  </div>

                  <div className={css.actionRow}>
                    <button
                      type="button"
                      className={css.btn}
                      onClick={() => focusDeclaration(detail.node.id)}
                    >
                      Focus cone
                    </button>
                    <button
                      type="button"
                      className={css.btn}
                      onClick={() => {
                        setPathFrom(detail.node.id);
                        setMode("path");
                      }}
                    >
                      Path from here
                    </button>
                    <button
                      type="button"
                      className={css.btn}
                      onClick={() => {
                        setPathTo(detail.node.id);
                        setMode("path");
                      }}
                    >
                      Path to here
                    </button>
                  </div>

                  {detail.node.flags.length > 0 && (
                    <>
                      <h3>Forensic Flags</h3>
                      <div className={css.trustCard}>
                        {detail.node.flags.map((fl) => (
                          <div key={fl} className={css.trustLine}>
                            <strong>[{fl}]</strong> {flagExplanation(fl, detail.node.aliasTargets)}
                          </div>
                        ))}
                      </div>
                    </>
                  )}

                  <h3>Transitive Trust Cone ({detail.trust.reachableCount} reachable)</h3>
                  <div className={css.trustCard}>
                    <div className={css.trustLine}>
                      <strong>Axioms:</strong> {detail.trust.axioms.length ? detail.trust.axioms.join(", ") : "none"}
                    </div>
                    <div className={css.trustLine}>
                      <strong>Sorries:</strong> {detail.trust.sorries.length ? detail.trust.sorries.join(", ") : "none"}
                    </div>
                    <div className={css.trustLine}>
                      <strong>Unsafe / native:</strong>{" "}
                      {detail.trust.unsafes.length + detail.trust.nativeDecides.length > 0
                        ? [...detail.trust.unsafes, ...detail.trust.nativeDecides].join(", ")
                        : "none"}
                    </div>
                    <div className={css.trustLine}>
                      <strong>Alias defs ({detail.trust.aliasDefs.length}):</strong>
                      {detail.trust.aliasDefs.length === 0 ? (
                        " none"
                      ) : (
                        <div className={css.chipList} style={{ marginTop: "0.25rem" }}>
                          {detail.trust.aliasDefs.slice(0, 15).map((a) => (
                            <button
                              key={a.id}
                              type="button"
                              className={css.linkChip}
                              title={`${a.id} := ${a.targets.join(", ")}`}
                              onClick={() => focusDeclaration(a.id)}
                            >
                              {a.id.split(".").pop()} → {a.targets.map((t) => t.split(".").pop()).join(", ")}
                            </button>
                          ))}
                        </div>
                      )}
                    </div>
                  </div>

                  <h3>Statement Uses ({detail.statementTargets.length})</h3>
                  <div className={css.chipList}>
                    {detail.statementTargets.length === 0 ? (
                      <span className="muted">none</span>
                    ) : (
                      detail.statementTargets.map((t) => (
                        <button key={t.id} type="button" className={css.linkChip} onClick={() => focusDeclaration(t.id)}>
                          {t.shortName}
                        </button>
                      ))
                    )}
                  </div>

                  <h3>Body / Proof Uses ({detail.bodyTargets.length})</h3>
                  <div className={css.chipList}>
                    {detail.bodyTargets.length === 0 ? (
                      <span className="muted">none</span>
                    ) : (
                      detail.bodyTargets.slice(0, 40).map((t) => (
                        <button key={t.id} type="button" className={css.linkChip} onClick={() => focusDeclaration(t.id)}>
                          {t.shortName}
                        </button>
                      ))
                    )}
                  </div>

                  <h3>Used By ({detail.callers.length})</h3>
                  <div className={css.chipList}>
                    {detail.callers.length === 0 ? (
                      <span className="muted">none (top-level / sink)</span>
                    ) : (
                      detail.callers.slice(0, 30).map((t) => (
                        <button key={t.id} type="button" className={css.linkChip} onClick={() => focusDeclaration(t.id)}>
                          {t.shortName}
                        </button>
                      ))
                    )}
                  </div>

                  <h3>Source</h3>
                  <div className={css.sourceBox}>
                    {detail.source.map((s) => (
                      <div key={s.line} className={css.sourceLine}>
                        <span className={css.sourceLn}>{s.line}</span>
                        <span>{s.text}</span>
                      </div>
                    ))}
                  </div>
                </>
              )}
            </aside>
          </div>
        </>
      )}
    </div>
  );
}
