import { useCallback, useEffect, useMemo, useState, type ReactNode } from "react";
import css from "./knowledge.module.css";

interface WriteupItem {
  slug: string;
  file: string;
  claim_count: number;
}

interface ResolvedClaim {
  claim_id: string;
  knowledge_type: string;
  title: string;
  content: string;
  recall_priority: string;
  revision: number;
}

interface WriteupDoc {
  slug: string;
  content: string;
  referenced_ids: string[];
  resolved_claims: Record<string, ResolvedClaim>;
  unresolved_ids: string[];
}

const TOKEN_RE = /\[\[(claim|figure):(C-[A-Za-z0-9_-]+)(?::([^\]]+))?\]\]/g;

export default function Writeups() {
  const [items, setItems] = useState<WriteupItem[]>([]);
  const [slug, setSlug] = useState("research-summary");
  const [content, setContent] = useState(
    "---\nfisher: writeup\ntitle: Research Summary\n---\n\n# Research Summary\n\nCite verified Knowledge Graph claims inline with `[[claim:C-...]]` pills.\n",
  );
  const [resolved, setResolved] = useState<Record<string, ResolvedClaim>>({});
  const [unresolved, setUnresolved] = useState<string[]>([]);
  const [activeClaim, setActiveClaim] = useState<ResolvedClaim | null>(null);
  const [status, setStatus] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);

  const loadList = useCallback(async () => {
    try {
      const r = await fetch("/api/writeups", { credentials: "same-origin" });
      if (!r.ok) return;
      const d = await r.json();
      setItems(d.writeups ?? []);
    } catch {
      // ignore
    }
  }, []);

  useEffect(() => {
    void loadList();
  }, [loadList]);

  async function openWriteup(targetSlug: string) {
    setError(null);
    setStatus(null);
    try {
      const r = await fetch(`/api/writeups/read?slug=${encodeURIComponent(targetSlug)}`, { credentials: "same-origin" });
      const d: WriteupDoc = await r.json();
      if (!r.ok) {
        setError((d as unknown as { error?: string })?.error ?? `HTTP ${r.status}`);
        return;
      }
      setSlug(d.slug);
      setContent(d.content);
      setResolved(d.resolved_claims ?? {});
      setUnresolved(d.unresolved_ids ?? []);
      setActiveClaim(null);
    } catch (e) {
      setError(e instanceof Error ? e.message : String(e));
    }
  }

  async function saveWriteup() {
    setError(null);
    setStatus(null);
    try {
      const r = await fetch("/api/writeups/save", {
        method: "POST",
        credentials: "same-origin",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({ slug, content }),
      });
      const d = await r.json();
      if (!r.ok) {
        setError(d?.error ?? `HTTP ${r.status}`);
        return;
      }
      setSlug(d.slug);
      setResolved(d.resolved_claims ?? {});
      setUnresolved(d.unresolved_ids ?? []);
      setStatus(`Saved ${d.slug}.md`);
      await loadList();
    } catch (e) {
      setError(e instanceof Error ? e.message : String(e));
    }
  }

  const renderedPreview = useMemo(() => {
    const lines = content.split("\n");
    return lines.map((line, li) => {
      const parts: ReactNode[] = [];
      let lastIdx = 0;
      let m: RegExpExecArray | null;
      TOKEN_RE.lastIndex = 0;
      while ((m = TOKEN_RE.exec(line)) !== null) {
        if (m.index > lastIdx) parts.push(line.slice(lastIdx, m.index));
        const kind = m[1];
        const cid = m[2];
        const label = m[3];
        const claim = resolved[cid];
        const isUnresolved = !claim;
        parts.push(
          <button
            key={`${li}-${m.index}`}
            type="button"
            className={css.pillBtn}
            style={{
              margin: "0 3px",
              padding: "1px 8px",
              fontSize: "0.76rem",
              borderColor: isUnresolved ? "#ef4444" : "#10b981",
              background: isUnresolved ? "rgba(239, 68, 68, 0.16)" : "rgba(16, 185, 129, 0.16)",
              color: isUnresolved ? "#fca5a5" : "#6ee7b7",
            }}
            onClick={() => claim && setActiveClaim(claim)}
            title={claim ? `${claim.title} (${claim.knowledge_type})` : `Unresolved claim ID: ${cid}`}
          >
            {kind === "figure" ? "fig: " : ""}
            {label ?? claim?.title ?? cid} {isUnresolved ? "⚠" : "✓"}
          </button>,
        );
        lastIdx = m.index + m[0].length;
      }
      if (lastIdx < line.length) parts.push(line.slice(lastIdx));

      if (line.startsWith("# ")) return <h2 key={li} style={{ margin: "10px 0 6px" }}>{parts}</h2>;
      if (line.startsWith("## ")) return <h3 key={li} style={{ margin: "10px 0 4px" }}>{parts}</h3>;
      if (line.trim() === "") return <div key={li} style={{ height: 8 }} />;
      return (
        <p key={li} style={{ margin: "4px 0", lineHeight: 1.55 }}>
          {parts}
        </p>
      );
    });
  }, [content, resolved]);

  return (
    <main className={css.wrap}>
      <div className={css.header}>
        <div className={css.titleGroup}>
          <h1>Claim-Backed Writeups</h1>
          <p className={css.subtitle}>
            Author research reports with verified <code>[[claim:C-...]]</code> citation pills and instant unresolved-citation auditing
          </p>
        </div>
        <div className={css.controls}>
          <input
            className={css.input}
            value={slug}
            onChange={(e) => setSlug(e.target.value)}
            placeholder="writeup-slug"
          />
          <button className={`${css.pillBtn} ${css.pillBtnActive}`} onClick={() => void saveWriteup()}>
            Save &amp; Verify Citations
          </button>
        </div>
      </div>

      {items.length > 0 && (
        <div className={css.statsRow}>
          {items.map((it) => (
            <button
              key={it.slug}
              className={`${css.pillBtn} ${it.slug === slug ? css.pillBtnActive : ""}`}
              onClick={() => void openWriteup(it.slug)}
            >
              {it.slug}.md ({it.claim_count} cites)
            </button>
          ))}
        </div>
      )}

      {status && <div style={{ color: "#34d399", fontSize: "0.86rem" }}>{status}</div>}
      {error && <div className={css.err}>{error}</div>}
      {unresolved.length > 0 && (
        <div className={css.err}>
          Unresolved / unverified claim IDs: {unresolved.join(", ")}
        </div>
      )}

      <div className={css.grid}>
        <div className={css.formBox}>
          <strong>Markdown Source</strong>
          <textarea
            className={css.textarea}
            style={{ minHeight: 460, fontFamily: "ui-monospace, SFMono-Regular, Menlo, monospace" }}
            value={content}
            onChange={(e) => setContent(e.target.value)}
          />
        </div>

        <aside className={css.inspector}>
          <strong>Verified Preview ({Object.keys(resolved).length} verified, {unresolved.length} unresolved)</strong>
          <div>{renderedPreview}</div>
          {activeClaim && (
            <div className={css.sourceCard} style={{ marginTop: 12, borderColor: "#10b981" }}>
              <div style={{ fontSize: "0.75rem", opacity: 0.8 }}>
                {activeClaim.claim_id} · {activeClaim.knowledge_type} · priority: {activeClaim.recall_priority}
              </div>
              <div style={{ fontWeight: 700, marginTop: 2 }}>{activeClaim.title}</div>
              <div style={{ marginTop: 4 }}>{activeClaim.content}</div>
            </div>
          )}
        </aside>
      </div>
    </main>
  );
}
