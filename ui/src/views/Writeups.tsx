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
const INLINE_RE = /(\*\*[^*]+\*\*|`[^`]+`)/g;

function splitFrontmatter(raw: string): { meta: Record<string, string>; body: string } {
  const m = raw.match(/^---\r?\n([\s\S]*?)\r?\n---\r?\n?/);
  if (!m) return { meta: {}, body: raw };
  const meta: Record<string, string> = {};
  for (const row of m[1].split(/\r?\n/)) {
    const idx = row.indexOf(":");
    if (idx > 0) {
      const k = row.slice(0, idx).trim();
      const v = row.slice(idx + 1).trim();
      if (k) meta[k] = v;
    }
  }
  return { meta, body: raw.slice(m[0].length) };
}

function renderInlineFormatting(text: string, keyPrefix: string): ReactNode[] {
  const out: ReactNode[] = [];
  let last = 0;
  let m: RegExpExecArray | null;
  INLINE_RE.lastIndex = 0;
  while ((m = INLINE_RE.exec(text)) !== null) {
    if (m.index > last) out.push(text.slice(last, m.index));
    const tok = m[0];
    if (tok.startsWith("**") && tok.endsWith("**")) {
      out.push(<strong key={`${keyPrefix}-b-${m.index}`}>{tok.slice(2, -2)}</strong>);
    } else if (tok.startsWith("`") && tok.endsWith("`")) {
      out.push(
        <code
          key={`${keyPrefix}-c-${m.index}`}
          style={{
            padding: "1px 4px",
            borderRadius: 4,
            background: "rgba(148, 163, 184, 0.14)",
            fontSize: "0.86em",
          }}
        >
          {tok.slice(1, -1)}
        </code>,
      );
    }
    last = m.index + tok.length;
  }
  if (last < text.length) out.push(text.slice(last));
  return out;
}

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
    const renderLineWithPills = (text: string, keyPrefix: string): ReactNode[] => {
      const parts: ReactNode[] = [];
      let lastIdx = 0;
      let m: RegExpExecArray | null;
      TOKEN_RE.lastIndex = 0;
      while ((m = TOKEN_RE.exec(text)) !== null) {
        if (m.index > lastIdx) {
          parts.push(...renderInlineFormatting(text.slice(lastIdx, m.index), `${keyPrefix}-t-${lastIdx}`));
        }
        const kind = m[1];
        const cid = m[2];
        const label = m[3];
        const claim = resolved[cid];
        const isUnresolved = !claim;
        parts.push(
          <button
            key={`${keyPrefix}-p-${m.index}`}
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
      if (lastIdx < text.length) {
        parts.push(...renderInlineFormatting(text.slice(lastIdx), `${keyPrefix}-e-${lastIdx}`));
      }
      return parts;
    };

    const { meta, body } = splitFrontmatter(content);
    const metaEntries = Object.entries(meta);
    const nodes: ReactNode[] = [];

    if (metaEntries.length > 0) {
      nodes.push(
        <div key="frontmatter" className={css.frontmatterPill}>
          {metaEntries.map(([k, v]) => (
            <span key={k}>
              <strong>{k}:</strong> {v}
            </span>
          ))}
        </div>,
      );
    }

    const lines = body.split(/\r?\n/);
    let i = 0;
    while (i < lines.length) {
      const line = lines[i];

      // Markdown table block
      if (
        line.trim().startsWith("|") &&
        i + 1 < lines.length &&
        /^\s*\|?[\s:-]+\|[\s|:-]*$/.test(lines[i + 1])
      ) {
        const parseRow = (row: string) =>
          row
            .trim()
            .replace(/^\|/, "")
            .replace(/\|$/, "")
            .split("|")
            .map((c) => c.trim());
        const headers = parseRow(line);
        const bodyRows: string[][] = [];
        const startIdx = i;
        i += 2;
        while (i < lines.length && lines[i].trim().startsWith("|")) {
          bodyRows.push(parseRow(lines[i]));
          i += 1;
        }
        nodes.push(
          <table key={`tbl-${startIdx}`} className={css.writeupTable}>
            <thead>
              <tr>
                {headers.map((h, hi) => (
                  <th key={hi}>{renderLineWithPills(h, `th-${startIdx}-${hi}`)}</th>
                ))}
              </tr>
            </thead>
            <tbody>
              {bodyRows.map((row, ri) => (
                <tr key={ri}>
                  {row.map((cell, ci) => (
                    <td key={ci}>{renderLineWithPills(cell, `td-${startIdx}-${ri}-${ci}`)}</td>
                  ))}
                </tr>
              ))}
            </tbody>
          </table>,
        );
        continue;
      }

      // Headings (strip leading # markers)
      if (line.startsWith("### ")) {
        nodes.push(
          <h4 key={i} style={{ margin: "10px 0 4px" }}>
            {renderLineWithPills(line.slice(4), `h4-${i}`)}
          </h4>,
        );
      } else if (line.startsWith("## ")) {
        nodes.push(
          <h3 key={i} style={{ margin: "12px 0 4px" }}>
            {renderLineWithPills(line.slice(3), `h3-${i}`)}
          </h3>,
        );
      } else if (line.startsWith("# ")) {
        nodes.push(
          <h2 key={i} style={{ margin: "10px 0 6px" }}>
            {renderLineWithPills(line.slice(2), `h2-${i}`)}
          </h2>,
        );
      } else if (/^[-*]\s+/.test(line)) {
        nodes.push(
          <div key={i} style={{ margin: "3px 0 3px 14px", lineHeight: 1.55 }}>
            • {renderLineWithPills(line.replace(/^[-*]\s+/, ""), `ul-${i}`)}
          </div>,
        );
      } else if (/^\d+\.\s+/.test(line)) {
        const numMatch = line.match(/^(\d+\.)\s+(.*)$/);
        nodes.push(
          <div key={i} style={{ margin: "4px 0 4px 12px", lineHeight: 1.55 }}>
            <strong>{numMatch?.[1]}</strong> {renderLineWithPills(numMatch?.[2] ?? line, `ol-${i}`)}
          </div>,
        );
      } else if (line.trim() === "") {
        nodes.push(<div key={i} style={{ height: 6 }} />);
      } else {
        nodes.push(
          <p key={i} style={{ margin: "4px 0", lineHeight: 1.55 }}>
            {renderLineWithPills(line, `p-${i}`)}
          </p>,
        );
      }
      i += 1;
    }

    return nodes;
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
            id="writeup-slug"
            name="writeup-slug"
            aria-label="Writeup slug"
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
          <label htmlFor="writeup-markdown-source">
            <strong>Markdown Source</strong>
          </label>
          <textarea
            id="writeup-markdown-source"
            name="writeup-markdown-source"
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
