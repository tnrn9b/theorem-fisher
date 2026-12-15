import {
  useCallback,
  useEffect,
  useRef,
  useState,
  type DragEvent,
  type FormEvent,
  type MouseEvent as ReactMouseEvent,
} from "react";
import { Link, useLocation, useNavigate, useSearchParams } from "react-router-dom";
import {
  api,
  ApiError,
  type LiterateBlock,
  type LiterateBlockStatus,
  type LiterateDoc,
  type LiterateInitMacrosResponse,
  type LiterateSaveClaimResponse,
  type LiterateStagedChange,
  type LiterateVerifyResult,
} from "../api";
import css from "./reader.module.css";

type Granularity = 0 | 1 | 2;
type Prosaicness = 0 | 1 | 2;
type VerifyChoice = "kernel" | "paranoid";

const GRANULARITY_STOPS = ["Abstract", "Outline", "Full"] as const;
const PROSAICNESS_STOPS = ["English", "Spec", "Lean"] as const;

interface AskEntry {
  question: string;
  answer: string;
  trust_summary: string;
  savedClaim?: LiterateSaveClaimResponse;
}

function statusMarginClass(status: LiterateBlockStatus): string {
  switch (status) {
    case "paranoid_clean":
      return css.statusParanoidClean;
    case "checked":
      return css.statusChecked;
    case "agent_working":
      return css.statusAgentWorking;
    case "flagged":
      return css.statusFlagged;
    case "unproved":
    default:
      return css.statusUnproved;
  }
}

function tierSummaryLabel(tier: LiterateDoc["verification_tier"]): string {
  switch (tier) {
    case "paranoid":
      return "Paranoid verified";
    case "kernel":
      return "Kernel checked";
    case "static":
    default:
      return "Static check";
  }
}

function deriveProjectDir(doc: LiterateDoc | null): string {
  if (!doc || doc.is_upload) return "";
  if (doc.root.toLowerCase().endsWith(".lean")) {
    const stripped = doc.root.replace(/[/\\][^/\\]+$/, "");
    return stripped === doc.root ? "." : stripped || "/";
  }
  return doc.root;
}

function isEditableFocus(target: EventTarget | null): boolean {
  if (!(target instanceof HTMLElement)) return false;
  const tag = target.tagName;
  return tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT" || target.isContentEditable;
}

export default function Reader() {
  const location = useLocation();
  const navigate = useNavigate();
  const [params, setParams] = useSearchParams();

  const [pathInput, setPathInput] = useState(params.get("path") ?? "");
  const [doc, setDoc] = useState<LiterateDoc | null>(null);
  const [loading, setLoading] = useState(false);
  const [pageError, setPageError] = useState<string | null>(null);
  const [statusNote, setStatusNote] = useState<string | null>(null);
  const [recentProjects, setRecentProjects] = useState<string[]>([]);

  // Two orthogonal axes: Granularity (0..2) x Prosaicness (0..2)
  const [granularity, setGranularity] = useState<Granularity>(1);
  const [prosaicness, setProsaicness] = useState<Prosaicness>(0);
  const [blockProsaicness, setBlockProsaicness] = useState<Record<string, Prosaicness>>({});

  // Verification & synthesis state
  const [verifyChoice, setVerifyChoice] = useState<VerifyChoice>("kernel");
  const [verifying, setVerifying] = useState(false);
  const [verifyResult, setVerifyResult] = useState<LiterateVerifyResult | null>(null);
  const [synthesizing, setSynthesizing] = useState(false);

  // Overflow menu & macros modal
  const [overflowOpen, setOverflowOpen] = useState(false);
  const [overflowAlignLeft, setOverflowAlignLeft] = useState(false);
  const overflowRef = useRef<HTMLDivElement | null>(null);
  const [macrosOpen, setMacrosOpen] = useState(false);
  const [macrosDir, setMacrosDir] = useState("");
  const [macrosBusy, setMacrosBusy] = useState(false);
  const [macrosResult, setMacrosResult] = useState<LiterateInitMacrosResponse | null>(null);
  const [macrosError, setMacrosError] = useState<string | null>(null);

  // Block popover & per-block interaction state
  const [openBlockId, setOpenBlockId] = useState<string | null>(null);
  const [promptDrafts, setPromptDrafts] = useState<Record<string, string>>({});
  const [askAnswers, setAskAnswers] = useState<Record<string, AskEntry>>({});
  const [blockBusy, setBlockBusy] = useState<Record<string, string>>({});
  const [blockErrors, setBlockErrors] = useState<Record<string, string>>({});
  const [trustConeOpen, setTrustConeOpen] = useState<Record<string, boolean>>({});

  // Drag-and-drop upload state
  const [dragging, setDragging] = useState(false);
  const dragDepth = useRef(0);
  const fileInputRef = useRef<HTMLInputElement | null>(null);
  const columnRef = useRef<HTMLDivElement | null>(null);
  const docRef = useRef<LiterateDoc | null>(null);
  docRef.current = doc;
  const locationKeyRef = useRef(location.key);
  locationKeyRef.current = location.key;
  const uploadLocKeyRef = useRef<string | null>(null);
  const pendingUploadClearUrlRef = useRef(false);
  const prevUrlPathRef = useRef<string | null>(params.get("path")?.trim() || null);
  const loadSeqRef = useRef(0);

  const syncDocUrl = useCallback(
    (loaded: LiterateDoc) => {
      if (loaded.is_upload) {
        if (params.has("path") || params.has("file")) {
          pendingUploadClearUrlRef.current = true;
          setParams(
            (prev) => {
              const next = new URLSearchParams(prev);
              next.delete("path");
              next.delete("file");
              return next;
            },
            { replace: true },
          );
        } else {
          uploadLocKeyRef.current = locationKeyRef.current;
        }
        return;
      }
      setParams(
        (prev) => {
          const next = new URLSearchParams(prev);
          next.set("path", loaded.root);
          if (loaded.project_files.length > 1) {
            next.set("file", loaded.active_file);
          } else {
            next.delete("file");
          }
          return next;
        },
        { replace: true },
      );
    },
    [params, setParams],
  );

  const resetDocumentInteractions = useCallback((loaded: LiterateDoc) => {
    setOpenBlockId(null);
    setBlockProsaicness({});
    setPromptDrafts({});
    setAskAnswers({});
    setBlockBusy({});
    setBlockErrors({});
    setTrustConeOpen({});
    setVerifyResult(null);
    setStatusNote(null);
    if (loaded.verification_tier === "paranoid") {
      setVerifyChoice("paranoid");
    } else {
      setVerifyChoice("kernel");
    }
  }, []);

  const clearLoadedDoc = useCallback(() => {
    loadSeqRef.current += 1;
    setDoc(null);
    setPathInput("");
    setLoading(false);
    setPageError(null);
    setStatusNote(null);
    setVerifyResult(null);
    setOpenBlockId(null);
    setBlockProsaicness({});
    setPromptDrafts({});
    setAskAnswers({});
    setBlockBusy({});
    setBlockErrors({});
    setTrustConeOpen({});
    setVerifyChoice("kernel");
  }, []);

  const loadFromPath = useCallback(
    async (targetPath: string, file?: string, keepInteractions = false) => {
      const trimmed = targetPath.trim();
      if (!trimmed) return;
      const reqSeq = ++loadSeqRef.current;
      setLoading(true);
      setPageError(null);
      try {
        const res = await api.literateLoad(file ? { path: trimmed, file } : { path: trimmed });
        if (reqSeq !== loadSeqRef.current) return;
        setDoc(res);
        setPathInput(res.is_upload ? "" : res.root);
        syncDocUrl(res);
        if (!keepInteractions) {
          resetDocumentInteractions(res);
        }
      } catch (err) {
        if (reqSeq === loadSeqRef.current) {
          setPageError(err instanceof Error ? err.message : String(err));
        }
      } finally {
        if (reqSeq === loadSeqRef.current) {
          setLoading(false);
        }
      }
    },
    [resetDocumentInteractions, syncDocUrl],
  );

  const handleUploadFiles = useCallback(
    async (fileList: FileList | File[]) => {
      const leanFiles = Array.from(fileList).filter((f) => f.name.toLowerCase().endsWith(".lean"));
      if (leanFiles.length === 0) {
        setPageError("Drop or choose one or more .lean files to read.");
        return;
      }
      const reqSeq = ++loadSeqRef.current;
      setLoading(true);
      setPageError(null);
      try {
        let res: LiterateDoc;
        if (leanFiles.length === 1 && !leanFiles[0].webkitRelativePath) {
          const content = await leanFiles[0].text();
          res = await api.literateLoad({ name: leanFiles[0].name, content });
        } else {
          const payload = await Promise.all(
            leanFiles.map(async (f) => ({
              path: f.webkitRelativePath && f.webkitRelativePath.endsWith(".lean") ? f.webkitRelativePath : f.name,
              content: await f.text(),
            })),
          );
          const label = leanFiles.length === 1 ? leanFiles[0].name : `${leanFiles.length}-files`;
          res = await api.literateLoad({ name: label, files: payload });
        }
        if (reqSeq !== loadSeqRef.current) return;
        setDoc(res);
        setPathInput("");
        syncDocUrl(res);
        resetDocumentInteractions(res);
      } catch (err) {
        if (reqSeq === loadSeqRef.current) {
          setPageError(err instanceof Error ? err.message : String(err));
        }
      } finally {
        if (reqSeq === loadSeqRef.current) {
          setLoading(false);
        }
        if (fileInputRef.current) fileInputRef.current.value = "";
      }
    },
    [resetDocumentInteractions, syncDocUrl],
  );

  // Initial load and URL navigation sync for ?path=...&file=...
  const urlPath = params.get("path")?.trim() || null;
  const urlFile = params.get("file")?.trim() || undefined;
  useEffect(() => {
    const prevUrlPath = prevUrlPathRef.current;
    prevUrlPathRef.current = urlPath;
    const cur = docRef.current;

    if (!urlPath) {
      if (pendingUploadClearUrlRef.current) {
        pendingUploadClearUrlRef.current = false;
        uploadLocKeyRef.current = location.key;
        return;
      }
      if (cur && !cur.is_upload) {
        clearLoadedDoc();
        return;
      }
      if (cur && cur.is_upload && uploadLocKeyRef.current !== null && location.key !== uploadLocKeyRef.current) {
        uploadLocKeyRef.current = null;
        clearLoadedDoc();
        return;
      }
      if (!cur && prevUrlPath) {
        clearLoadedDoc();
      }
      return;
    }

    uploadLocKeyRef.current = null;
    pendingUploadClearUrlRef.current = false;

    const fileMatches = urlFile ? cur?.active_file === urlFile : cur !== null && cur.project_files.length <= 1;
    if (cur && !cur.is_upload && cur.root === urlPath && fileMatches) {
      return;
    }
    void loadFromPath(urlPath, urlFile);
  }, [urlPath, urlFile, location.key, loadFromPath, clearLoadedDoc]);

  // Recent project discovery for calm empty state
  useEffect(() => {
    api
      .sessions()
      .then((rows) => {
        const uniq = [...new Set(rows.map((r) => r.project).filter((p): p is string => Boolean(p)))].sort();
        setRecentProjects(uniq.slice(0, 6));
      })
      .catch(() => {});
  }, []);

  // Poll /api/literate/doc every 2s while any block has a running staged_change
  const hasRunningStaged = Boolean(
    doc?.blocks.some((b) => b.staged_change && (b.staged_change.state === "running" || b.staged_change.state === "applying")),
  );

  useEffect(() => {
    if (!doc || !hasRunningStaged) return;
    const root = doc.root;
    const activeFile = doc.active_file;
    let cancelled = false;
    let timer: number | undefined;

    const poll = () => {
      timer = window.setTimeout(async () => {
        if (cancelled) return;
        try {
          const updated = await api.literateDoc(root, activeFile);
          if (!cancelled) {
            setDoc((cur) => (cur && cur.root === root && cur.active_file === activeFile ? updated : cur));
          }
        } catch {
          // keep polling gently if a transient error occurs while running
        }
        if (!cancelled) poll();
      }, 2000);
    };

    poll();
    return () => {
      cancelled = true;
      if (timer !== undefined) window.clearTimeout(timer);
    };
  }, [doc?.root, doc?.active_file, hasRunningStaged]);

  // Global keyboard shortcuts: [ / ] Granularity, - / = Prosaicness, Esc close popover/modal
  const stepProsaicness = useCallback((delta: -1 | 1) => {
    setBlockProsaicness({});
    setProsaicness((p) => {
      const next = Math.max(0, Math.min(2, p + delta)) as Prosaicness;
      return next;
    });
  }, []);

  useEffect(() => {
    const onKeyDown = (e: KeyboardEvent) => {
      if (e.metaKey || e.ctrlKey || e.altKey) return;

      if (e.key === "Escape") {
        if (macrosOpen) {
          e.preventDefault();
          setMacrosOpen(false);
        } else if (overflowOpen) {
          e.preventDefault();
          setOverflowOpen(false);
        } else if (openBlockId !== null) {
          e.preventDefault();
          setOpenBlockId(null);
        }
        return;
      }

      if (isEditableFocus(e.target)) return;

      if (e.key === "[") {
        e.preventDefault();
        setGranularity((g) => Math.max(0, g - 1) as Granularity);
      } else if (e.key === "]") {
        e.preventDefault();
        setGranularity((g) => Math.min(2, g + 1) as Granularity);
      } else if (e.key === "-") {
        e.preventDefault();
        stepProsaicness(-1);
      } else if (e.key === "=") {
        e.preventDefault();
        stepProsaicness(1);
      }
    };
    window.addEventListener("keydown", onKeyDown);
    return () => window.removeEventListener("keydown", onKeyDown);
  }, [macrosOpen, openBlockId, overflowOpen, stepProsaicness]);

  // Dismiss overflow menu on outside click
  useEffect(() => {
    if (!overflowOpen) return;
    const onMouseDown = (e: globalThis.MouseEvent) => {
      if (overflowRef.current && !overflowRef.current.contains(e.target as Node)) {
        setOverflowOpen(false);
      }
    };
    window.addEventListener("mousedown", onMouseDown);
    return () => window.removeEventListener("mousedown", onMouseDown);
  }, [overflowOpen]);

  // Dismiss active block popover when clicking elsewhere in the reading column without Cmd/Ctrl or text selection
  useEffect(() => {
    if (!openBlockId) return;
    const onMouseDown = (e: globalThis.MouseEvent) => {
      if (e.metaKey || e.ctrlKey) return;
      if (window.getSelection()?.toString()) return;
      const target = e.target as HTMLElement | null;
      if (!target || !columnRef.current?.contains(target)) return;
      const activeRow = columnRef.current.querySelector(`[data-block-row-active="true"]`);
      if (activeRow && !activeRow.contains(target)) {
        setOpenBlockId(null);
      }
    };
    window.addEventListener("mousedown", onMouseDown);
    return () => window.removeEventListener("mousedown", onMouseDown);
  }, [openBlockId]);

  function handlePathSubmit(e: FormEvent) {
    e.preventDefault();
    void loadFromPath(pathInput);
  }

  function handleProjectFileChange(nextFile: string) {
    if (!doc || !nextFile || nextFile === doc.active_file) return;
    void loadFromPath(doc.root, nextFile);
  }

  async function handleVerify() {
    if (!doc || verifying) return;
    setVerifying(true);
    setPageError(null);
    setStatusNote(null);
    try {
      const res = await api.literateVerify({
        path: doc.root,
        file: doc.active_file,
        tier: verifyChoice,
      });
      setDoc(res.doc);
      setVerifyResult(res);
      if (res.passed) {
        setStatusNote(`${res.tier === "paranoid" ? "Paranoid" : "Kernel"} check passed.`);
      }
    } catch (err) {
      setVerifyResult(null);
      setPageError(err instanceof Error ? err.message : String(err));
    } finally {
      setVerifying(false);
    }
  }

  async function handleSynthesizeAll() {
    if (!doc || synthesizing) return;
    setOverflowOpen(false);
    setSynthesizing(true);
    setPageError(null);
    setStatusNote(null);
    try {
      const updated = await api.literateSynthesize({
        path: doc.root,
        file: doc.active_file,
      });
      setDoc(updated);
      setStatusNote("Prose synthesized and cached.");
    } catch (err) {
      setPageError(err instanceof Error ? err.message : String(err));
    } finally {
      setSynthesizing(false);
    }
  }

  async function handleRefreshAbstract() {
    if (!doc || synthesizing) return;
    setSynthesizing(true);
    setPageError(null);
    try {
      const updated = await api.literateSynthesize({
        path: doc.root,
        file: doc.active_file,
        stale_only: true,
      });
      setDoc(updated);
      setStatusNote("Refreshed stale prose.");
    } catch (err) {
      setPageError(err instanceof Error ? err.message : String(err));
    } finally {
      setSynthesizing(false);
    }
  }

  function openMacrosModal() {
    setOverflowOpen(false);
    setMacrosDir(deriveProjectDir(doc));
    setMacrosResult(null);
    setMacrosError(null);
    setMacrosOpen(true);
  }

  async function handleInitMacros(e: FormEvent) {
    e.preventDefault();
    const dir = macrosDir.trim();
    if (!dir || macrosBusy) return;
    setMacrosBusy(true);
    setMacrosError(null);
    try {
      const res = await api.literateInitMacros(dir);
      setMacrosResult(res);
      if (doc && !doc.is_upload) {
        const refreshed = await api.literateDoc(doc.root, doc.active_file);
        setDoc(refreshed);
      }
    } catch (err) {
      setMacrosError(err instanceof Error ? err.message : String(err));
    } finally {
      setMacrosBusy(false);
    }
  }

  function openForensics() {
    if (!doc || doc.is_upload) return;
    setOverflowOpen(false);
    navigate(`/forensics?path=${encodeURIComponent(doc.root)}`);
  }

  function handleBlockSurfaceClick(e: ReactMouseEvent<HTMLDivElement>, block: LiterateBlock) {
    if (e.metaKey || e.ctrlKey) {
      e.preventDefault();
      e.stopPropagation();
      setOpenBlockId((cur) => (cur === block.id ? null : block.id));
    }
  }

  async function handleAskBlock(block: LiterateBlock) {
    if (!doc) return;
    const prompt = (promptDrafts[block.id] ?? "").trim();
    if (!prompt) return;
    setBlockBusy((prev) => ({ ...prev, [block.id]: "ask" }));
    setBlockErrors((prev) => {
      const next = { ...prev };
      delete next[block.id];
      return next;
    });
    try {
      const res = await api.literateAsk({
        path: doc.root,
        file: doc.active_file,
        block_id: block.id,
        prompt,
      });
      setAskAnswers((prev) => ({
        ...prev,
        [block.id]: {
          question: prompt,
          answer: res.answer,
          trust_summary: res.trust_summary,
        },
      }));
    } catch (err) {
      setBlockErrors((prev) => ({
        ...prev,
        [block.id]: err instanceof Error ? err.message : String(err),
      }));
    } finally {
      setBlockBusy((prev) => {
        const next = { ...prev };
        delete next[block.id];
        return next;
      });
    }
  }

  async function handleChangeBlock(block: LiterateBlock) {
    if (!doc || doc.is_upload) return;
    const prompt = (promptDrafts[block.id] ?? "").trim();
    if (!prompt) return;
    setBlockBusy((prev) => ({ ...prev, [block.id]: "change" }));
    setBlockErrors((prev) => {
      const next = { ...prev };
      delete next[block.id];
      return next;
    });
    try {
      await api.literateChange({
        path: doc.root,
        file: doc.active_file,
        block_id: block.id,
        prompt,
      });
      setPromptDrafts((prev) => ({ ...prev, [block.id]: "" }));
      const fresh = await api.literateDoc(doc.root, doc.active_file);
      setDoc(fresh);
    } catch (err) {
      setBlockErrors((prev) => ({
        ...prev,
        [block.id]: err instanceof Error ? err.message : String(err),
      }));
    } finally {
      setBlockBusy((prev) => {
        const next = { ...prev };
        delete next[block.id];
        return next;
      });
    }
  }

  async function handleSaveClaim(block: LiterateBlock) {
    if (!doc || doc.is_upload) return;
    const qa = askAnswers[block.id];
    if (!qa) return;
    setBlockBusy((prev) => ({ ...prev, [block.id]: "save-claim" }));
    setBlockErrors((prev) => {
      const next = { ...prev };
      delete next[block.id];
      return next;
    });
    try {
      const res = await api.literateSaveClaim({
        path: doc.root,
        file: doc.active_file,
        block_id: block.id,
        question: qa.question,
        answer: qa.answer,
      });
      setAskAnswers((prev) => ({
        ...prev,
        [block.id]: { ...qa, savedClaim: res },
      }));
    } catch (err) {
      setBlockErrors((prev) => ({
        ...prev,
        [block.id]: err instanceof Error ? err.message : String(err),
      }));
    } finally {
      setBlockBusy((prev) => {
        const next = { ...prev };
        delete next[block.id];
        return next;
      });
    }
  }

  async function handleApplyStaged(sc: LiterateStagedChange) {
    if (!doc) return;
    setBlockBusy((prev) => ({ ...prev, [sc.block_id]: "apply" }));
    setBlockErrors((prev) => {
      const next = { ...prev };
      delete next[sc.block_id];
      return next;
    });
    try {
      const res = await api.literateApply(sc.change_id);
      setDoc(res.doc);
      setAskAnswers((prev) => {
        const next = { ...prev };
        delete next[sc.block_id];
        return next;
      });
      setVerifyResult(null);
      setStatusNote("Applied staged edit cleanly.");
    } catch (err) {
      const msg =
        err instanceof ApiError && err.status === 409
          ? `Conflict: ${err.message}`
          : err instanceof Error
            ? err.message
            : String(err);
      setBlockErrors((prev) => ({ ...prev, [sc.block_id]: msg }));
    } finally {
      setBlockBusy((prev) => {
        const next = { ...prev };
        delete next[sc.block_id];
        return next;
      });
    }
  }

  async function handleDiscardStaged(sc: LiterateStagedChange) {
    if (!doc) return;
    setBlockBusy((prev) => ({ ...prev, [sc.block_id]: "discard" }));
    setBlockErrors((prev) => {
      const next = { ...prev };
      delete next[sc.block_id];
      return next;
    });
    try {
      await api.literateDiscard(sc.change_id);
      const fresh = await api.literateDoc(doc.root, doc.active_file);
      setDoc(fresh);
    } catch (err) {
      setBlockErrors((prev) => ({
        ...prev,
        [sc.block_id]: err instanceof Error ? err.message : String(err),
      }));
    } finally {
      setBlockBusy((prev) => {
        const next = { ...prev };
        delete next[sc.block_id];
        return next;
      });
    }
  }

  async function handleRefreshBlockProse(block: LiterateBlock) {
    if (!doc) return;
    setBlockBusy((prev) => ({ ...prev, [block.id]: "refresh" }));
    setBlockErrors((prev) => {
      const next = { ...prev };
      delete next[block.id];
      return next;
    });
    try {
      const updated = await api.literateSynthesize({
        path: doc.root,
        file: doc.active_file,
        stale_only: true,
        block_ids: [block.id],
      });
      setDoc(updated);
    } catch (err) {
      setBlockErrors((prev) => ({
        ...prev,
        [block.id]: err instanceof Error ? err.message : String(err),
      }));
    } finally {
      setBlockBusy((prev) => {
        const next = { ...prev };
        delete next[block.id];
        return next;
      });
    }
  }

  function toggleBlockLeanEnglish(blockId: string) {
    const current = blockProsaicness[blockId] ?? prosaicness;
    const next: Prosaicness = current === 2 ? 0 : 2;
    setBlockProsaicness((prev) => ({ ...prev, [blockId]: next }));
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
      void handleUploadFiles(e.dataTransfer.files);
    }
  }

  const visibleBlocks = doc
    ? granularity === 0
      ? []
      : granularity === 1
        ? doc.blocks.filter((b) => b.role === "headline")
        : doc.blocks
    : [];

  const checkedCount = doc
    ? doc.blocks.filter((b) => b.status === "checked" || b.status === "paranoid_clean").length
    : 0;

  const showParanoidHint =
    pageError !== null &&
    (pageError.toLowerCase().includes("paranoid") ||
      pageError.includes("comparator") ||
      pageError.includes("lean4checker"));

  return (
    <div
      className={css.readerPage}
      onDragEnter={onDragEnter}
      onDragOver={onDragOver}
      onDragLeave={onDragLeave}
      onDrop={onDrop}
    >
      <input
        ref={fileInputRef}
        id="reader-file-upload"
        name="uploadFiles"
        aria-label="Upload Lean files"
        type="file"
        accept=".lean"
        multiple
        className={css.hiddenInput}
        onChange={(e) => {
          if (e.target.files) void handleUploadFiles(e.target.files);
        }}
      />

      {dragging && (
        <div className={css.dropOverlay} aria-hidden="true">
          <div className={css.dropOverlayCard}>Drop .lean files to read</div>
        </div>
      )}

      <header className={css.microBar}>
        <div className={css.microBarInner}>
          <form className={css.pathForm} onSubmit={handlePathSubmit}>
            <input
              id="reader-path-input"
              name="path"
              aria-label="Lean file or project path"
              className={css.pathInput}
              value={pathInput}
              onChange={(e) => setPathInput(e.target.value)}
              placeholder="/path/to/File.lean or Lake project"
              spellCheck={false}
            />
            <button type="submit" className={css.microBtn} disabled={loading || !pathInput.trim()}>
              {loading ? "Opening…" : "Open"}
            </button>
            <button
              type="button"
              className={css.microBtn}
              onClick={() => fileInputRef.current?.click()}
              disabled={loading}
              title="Upload .lean file(s) from disk"
            >
              Upload
            </button>
          </form>

          {doc && doc.project_files.length > 1 && (
            <select
              id="reader-project-file"
              name="activeFile"
              aria-label="Project file"
              className={css.microSelect}
              value={doc.active_file}
              onChange={(e) => handleProjectFileChange(e.target.value)}
              disabled={loading}
            >
              {doc.project_files.map((f) => (
                <option key={f} value={f}>
                  {f}
                </option>
              ))}
            </select>
          )}

          <div className={css.axisGroup}>
            <div className={css.axisControl}>
              <div className={css.axisTop}>
                <label htmlFor="reader-granularity" className={css.axisLabel}>
                  Granularity
                </label>
                <input
                  id="reader-granularity"
                  name="granularity"
                  aria-label="Granularity"
                  aria-valuetext={GRANULARITY_STOPS[granularity]}
                  type="range"
                  min={0}
                  max={2}
                  step={1}
                  value={granularity}
                  onChange={(e) => setGranularity(Number(e.target.value) as Granularity)}
                  className={css.axisRange}
                  title="Keyboard shortcuts: [ and ]"
                />
              </div>
              <div className={css.axisStops} role="group" aria-label="Granularity presets">
                {GRANULARITY_STOPS.map((label, idx) => (
                  <button
                    key={label}
                    type="button"
                    className={`${css.axisStopBtn} ${granularity === idx ? css.axisStopActive : ""}`}
                    onClick={() => setGranularity(idx as Granularity)}
                  >
                    {label}
                  </button>
                ))}
              </div>
            </div>

            <div className={css.axisControl}>
              <div className={css.axisTop}>
                <label htmlFor="reader-prosaicness" className={css.axisLabel}>
                  Prosaicness
                </label>
                <input
                  id="reader-prosaicness"
                  name="prosaicness"
                  aria-label="Prosaicness"
                  aria-valuetext={PROSAICNESS_STOPS[prosaicness]}
                  type="range"
                  min={0}
                  max={2}
                  step={1}
                  value={prosaicness}
                  onChange={(e) => {
                    setBlockProsaicness({});
                    setProsaicness(Number(e.target.value) as Prosaicness);
                  }}
                  className={css.axisRange}
                  title="Keyboard shortcuts: - and ="
                />
              </div>
              <div className={css.axisStops} role="group" aria-label="Prosaicness presets">
                {PROSAICNESS_STOPS.map((label, idx) => (
                  <button
                    key={label}
                    type="button"
                    className={`${css.axisStopBtn} ${prosaicness === idx ? css.axisStopActive : ""}`}
                    onClick={() => {
                      setBlockProsaicness({});
                      setProsaicness(idx as Prosaicness);
                    }}
                  >
                    {label}
                  </button>
                ))}
              </div>
            </div>
          </div>

          <div className={css.verifyGroup}>
            <select
              id="reader-verify-tier"
              name="verifyTier"
              aria-label="Verification tier"
              className={css.microSelect}
              value={verifyChoice}
              onChange={(e) => setVerifyChoice(e.target.value as VerifyChoice)}
              disabled={!doc || verifying}
            >
              <option value="kernel">Kernel</option>
              <option value="paranoid" disabled={Boolean(doc?.is_upload)}>
                --paranoid
              </option>
            </select>
            <button
              type="button"
              className={css.microBtn}
              onClick={() => void handleVerify()}
              disabled={!doc || verifying}
            >
              {verifying ? "Verifying…" : "Verify"}
            </button>
            {statusNote && (
              <span className={`${css.verifyState} ${css.verifyStateGood}`} role="status">
                {statusNote}
              </span>
            )}
          </div>

          <div className={css.overflowWrap} ref={overflowRef}>
            <button
              type="button"
              className={`${css.overflowBtn} ${overflowOpen ? css.overflowBtnOpen : ""}`}
              aria-label="More reader actions"
              aria-expanded={overflowOpen}
              onClick={() => {
                setOverflowOpen((v) => {
                  const next = !v;
                  if (next && overflowRef.current) {
                    const rect = overflowRef.current.getBoundingClientRect();
                    setOverflowAlignLeft(rect.right < 270);
                  }
                  return next;
                });
              }}
            >
              ⋯
            </button>
            {overflowOpen && (
              <div className={`${css.overflowMenu} ${overflowAlignLeft ? css.overflowMenuLeft : ""}`} role="menu">
                <button
                  type="button"
                  role="menuitem"
                  className={css.overflowItem}
                  onClick={() => void handleSynthesizeAll()}
                  disabled={!doc || synthesizing}
                >
                  {synthesizing ? "Synthesizing prose…" : "Synthesize prose"}
                </button>
                <button type="button" role="menuitem" className={css.overflowItem} onClick={openMacrosModal}>
                  Upgrade to code-first spec macros…
                </button>
                <button
                  type="button"
                  role="menuitem"
                  className={css.overflowItem}
                  onClick={openForensics}
                  disabled={!doc || doc.is_upload}
                  title={doc?.is_upload ? "Available for files on disk" : undefined}
                >
                  Open in Forensics
                </button>
              </div>
            )}
          </div>
        </div>
      </header>

      <main className={css.column} ref={columnRef}>
        {pageError && (
          <div className={`${css.notice} ${css.noticeError}`} role="alert">
            <div className={css.noticeHead}>
              <span>
                {pageError}{" "}
                {showParanoidHint && (
                  <Link to="/settings">Configure paranoid checker command in Settings</Link>
                )}
              </span>
              <button
                type="button"
                className={css.noticeDismiss}
                aria-label="Dismiss error"
                onClick={() => setPageError(null)}
              >
                ×
              </button>
            </div>
          </div>
        )}

        {verifyResult && (!verifyResult.passed || verifyResult.diagnostics.length > 0) && (
          <div className={`${css.notice} ${verifyResult.passed ? "" : css.noticeError}`} role="status">
            <div className={css.noticeHead}>
              <span>
                {verifyResult.tier === "paranoid" ? "Paranoid" : "Kernel"} check{" "}
                {verifyResult.passed ? "passed with notices" : "failed"}
                {verifyResult.checker_command ? ` (${verifyResult.checker_command})` : ""}
              </span>
              <button
                type="button"
                className={css.noticeDismiss}
                aria-label="Dismiss verification output"
                onClick={() => setVerifyResult(null)}
              >
                ×
              </button>
            </div>
            {verifyResult.diagnostics.length > 0 && (
              <ul className={css.noticeList}>
                {verifyResult.diagnostics.slice(0, 12).map((d, i) => (
                  <li key={`${d.file}:${d.line}:${i}`}>
                    {d.file}:{d.line}
                    {d.col > 0 ? `:${d.col}` : ""} {d.severity}: {d.message}
                  </li>
                ))}
              </ul>
            )}
            {!verifyResult.passed && verifyResult.raw_output && verifyResult.diagnostics.length === 0 && (
              <pre className={css.noticePre}>{verifyResult.raw_output}</pre>
            )}
          </div>
        )}

        {doc && doc.file_flags.length > 0 && (
          <div className={`${css.notice} ${css.noticeWarn}`}>
            <div>File-level flags detected in {doc.active_file}:</div>
            <ul className={css.noticeList}>
              {doc.file_flags.map((ff, i) => (
                <li key={`${ff.file}:${ff.line}:${i}`}>
                  L{ff.line} [{ff.kind}] {ff.text}
                </li>
              ))}
            </ul>
          </div>
        )}

        {!doc ? (
          <section className={css.emptyState}>
            <h1 className={css.emptyTitle}>Literate Proof Reader</h1>
            <p className={css.emptyLead}>
              Read Lean 4 proofs at your chosen depth—abstract, outline, or full declaration—in English, readable spec,
              or source.
            </p>
            <div
              className={`${css.dropCard} ${dragging ? css.dropCardActive : ""}`}
              role="button"
              tabIndex={0}
              onClick={() => fileInputRef.current?.click()}
              onKeyDown={(e) => {
                if (e.key === "Enter" || e.key === " ") {
                  e.preventDefault();
                  fileInputRef.current?.click();
                }
              }}
            >
              <p className={css.dropTitle}>Drop a .lean file or project folder here, or choose files</p>
              <p className={css.dropHint}>
                Or enter a file or Lake directory path above. Cmd/Ctrl-click any declaration to ask or stage edits.
              </p>
            </div>
            {recentProjects.length > 0 && (
              <div className={css.recentWrap}>
                <div>Recent projects</div>
                <ul className={css.recentList}>
                  {recentProjects.map((proj) => (
                    <li key={proj}>
                      <button type="button" className={css.recentBtn} onClick={() => void loadFromPath(proj)}>
                        {proj}
                      </button>
                    </li>
                  ))}
                </ul>
              </div>
            )}
          </section>
        ) : (
          <div className={css.docArticle}>
            <header className={css.docHeader}>
              <h1 className={css.docTitle}>{doc.title}</h1>
              <p className={css.docMeta}>
                <span className={css.docMetaMono}>{doc.active_file}</span>
                {doc.is_upload && <span>· in-memory upload</span>}
                <span>· {tierSummaryLabel(doc.verification_tier)}</span>
                {doc.checker_command && <span className={css.docMetaMono}>({doc.checker_command})</span>}
              </p>
            </header>

            <section
              className={`${css.abstractBlock} ${doc.abstract_source === "sidecar_stale" ? css.abstractStale : ""}`}
            >
              <p className={css.abstractText}>{doc.abstract}</p>
              {doc.abstract_source === "sidecar_stale" && (
                <p className={css.abstractNote}>
                  Cached abstract is stale.{" "}
                  <button
                    type="button"
                    className={css.inlineLinkBtn}
                    onClick={() => void handleRefreshAbstract()}
                    disabled={synthesizing}
                  >
                    Refresh stale prose
                  </button>
                </p>
              )}
              {granularity === 0 && (
                <p className={css.abstractNote}>
                  <strong>
                    {checkedCount}/{doc.blocks.length} checked
                  </strong>{" "}
                  ({tierSummaryLabel(doc.verification_tier)}) — press <code>]</code> or slide Granularity to Outline to
                  inspect theorems.
                </p>
              )}
            </section>

            {granularity >= 1 && visibleBlocks.length === 0 && (
              <p className="muted">
                No headline declarations in this file. Press <code>]</code> or switch Granularity to Full to inspect all{" "}
                {doc.blocks.length} declarations.
              </p>
            )}

            {granularity >= 1 && visibleBlocks.length > 0 && (
              <div className={css.blocksList}>
                {visibleBlocks.map((block) => {
                  const isOpen = openBlockId === block.id;
                  const effectiveProse = blockProsaicness[block.id] ?? prosaicness;
                  const isOverridden = blockProsaicness[block.id] !== undefined;
                  const qa = askAnswers[block.id];
                  const busyKind = blockBusy[block.id];
                  const blockErr = blockErrors[block.id];
                  const sc = block.staged_change;
                  const showTrust = Boolean(trustConeOpen[block.id]);

                  return (
                    <article
                      key={block.id}
                      className={`${css.blockRow} ${isOpen ? css.blockRowActive : ""}`}
                      data-block-id={block.id}
                      data-block-row-active={isOpen ? "true" : undefined}
                      data-status={block.status}
                      data-prose-source={block.prose_source}
                    >
                      <div
                        className={`${css.blockSurface} ${statusMarginClass(block.status)} ${
                          block.prose_source === "sidecar_stale" ? css.proseStale : ""
                        }`}
                        onClick={(e) => handleBlockSurfaceClick(e, block)}
                      >
                        <div className={css.blockHead}>
                          <div className={css.blockIdentity}>
                            <span className={css.blockKind}>{block.kind}</span>
                            <span className={css.blockName}>{block.short_name}</span>
                            {block.requirement_ids.length > 0 && (
                              <span className={css.blockReqs}>{block.requirement_ids.join(" · ")}</span>
                            )}
                          </div>
                          <div className={css.blockHeadRight}>
                            {isOverridden && (
                              <span className={css.blockLines}>({PROSAICNESS_STOPS[effectiveProse]})</span>
                            )}
                            <span className={css.blockLines}>
                              L{block.start_line}–{block.end_line}
                            </span>
                            <button
                              type="button"
                              className={css.marginAnchor}
                              aria-label={`Interact with ${block.short_name}`}
                              aria-expanded={isOpen}
                              onClick={(e) => {
                                e.stopPropagation();
                                setOpenBlockId((cur) => (cur === block.id ? null : block.id));
                              }}
                            >
                              {isOpen ? "Close" : "Ask · Edit"}
                            </button>
                          </div>
                        </div>

                        {effectiveProse === 0 && <p className={css.proseBody}>{block.english}</p>}
                        {effectiveProse === 1 && <pre className={css.specBody}>{block.spec}</pre>}
                        {effectiveProse === 2 && (
                          <pre className={css.leanBody}>
                            <code>{block.lean}</code>
                          </pre>
                        )}

                        {granularity === 2 && effectiveProse < 2 && block.proof_summary && (
                          <p className={css.proofSummary}>
                            <span className={css.proofLabel}>Proof idea:</span> {block.proof_summary}
                          </p>
                        )}

                        {(block.status === "agent_working" ||
                          (sc && !isOpen) ||
                          block.flags.length > 0 ||
                          block.prose_source === "sidecar_stale") && (
                          <div className={css.blockWhisper}>
                            {block.status === "agent_working" && (
                              <span className={css.agentWhisper}>{block.active_agent ?? "Agent working…"}</span>
                            )}
                            {sc && !isOpen && (
                              <button
                                type="button"
                                className={css.inlineLinkBtn}
                                onClick={(e) => {
                                  e.stopPropagation();
                                  setOpenBlockId(block.id);
                                }}
                              >
                                Staged change {sc.state} — review
                              </button>
                            )}
                            {block.flags.length > 0 && <span>Flags: {block.flags.join(", ")}</span>}
                            {block.prose_source === "sidecar_stale" && <span>Stale prose</span>}
                          </div>
                        )}
                      </div>

                      {isOpen && (
                        <aside className={css.popover} aria-label={`Actions for ${block.short_name}`}>
                          <div className={css.popoverHead}>
                            <div>
                              <span className={css.popoverTitle}>{block.short_name}</span>
                              <span className={css.popoverSub}>
                                {block.kind} · L{block.start_line}–{block.end_line}
                              </span>
                            </div>
                            <button
                              type="button"
                              className={css.popoverClose}
                              aria-label="Close popover"
                              onClick={() => setOpenBlockId(null)}
                            >
                              ×
                            </button>
                          </div>

                          <textarea
                            id="reader-popover-prompt"
                            name="prompt"
                            aria-label="Ask a question or describe a change"
                            className={css.popoverInput}
                            value={promptDrafts[block.id] ?? ""}
                            onChange={(e) =>
                              setPromptDrafts((prev) => ({ ...prev, [block.id]: e.target.value }))
                            }
                            placeholder="Ask a question or describe an edit…"
                            rows={3}
                          />

                          <div className={css.popoverActions}>
                            <button
                              type="button"
                              className={`${css.microBtn} ${css.microBtnPrimary}`}
                              onClick={() => void handleAskBlock(block)}
                              disabled={Boolean(busyKind) || !(promptDrafts[block.id] ?? "").trim()}
                            >
                              {busyKind === "ask" ? "Asking…" : "Ask"}
                            </button>
                            <button
                              type="button"
                              className={css.microBtn}
                              onClick={() => void handleChangeBlock(block)}
                              disabled={
                                doc.is_upload ||
                                Boolean(busyKind) ||
                                !(promptDrafts[block.id] ?? "").trim() ||
                                sc?.state === "running" ||
                                sc?.state === "applying"
                              }
                              title={
                                doc.is_upload
                                  ? "Cannot request file edits on in-memory uploads; open a file on disk instead"
                                  : undefined
                              }
                            >
                              {busyKind === "change" ? "Starting…" : "Request change"}
                            </button>
                          </div>

                          {blockErr && (
                            <p className={css.popoverErr} role="alert">
                              {blockErr}
                            </p>
                          )}

                          {qa && (
                            <div className={css.qaBox}>
                              <p className={css.qaAnswer}>{qa.answer}</p>
                              <div className={css.qaFooter}>
                                <button
                                  type="button"
                                  className={css.microBtn}
                                  onClick={() => void handleSaveClaim(block)}
                                  disabled={doc.is_upload || Boolean(busyKind) || Boolean(qa.savedClaim)}
                                  title={
                                    doc.is_upload
                                      ? "Saving Knowledge claims requires a file on disk"
                                      : undefined
                                  }
                                >
                                  {busyKind === "save-claim"
                                    ? "Saving…"
                                    : qa.savedClaim
                                      ? "Saved to Knowledge"
                                      : "Save as Knowledge claim"}
                                </button>
                                {qa.savedClaim && (
                                  <span className={css.claimSaved}>
                                    {qa.savedClaim.finding_claim_id} · <Link to="/knowledge">View</Link>
                                  </span>
                                )}
                              </div>
                            </div>
                          )}

                          {sc && (
                            <div className={css.stagedBox}>
                              <div className={css.stagedStatus}>
                                <span
                                  className={
                                    sc.state === "running" || sc.state === "applying"
                                      ? css.stagedRunning
                                      : sc.verify_passed === true
                                        ? css.stagedPass
                                        : sc.state === "failed" || sc.verify_passed === false
                                          ? css.stagedFail
                                          : undefined
                                  }
                                >
                                  {sc.state === "running"
                                    ? `Agent working (${sc.task_id})…`
                                    : sc.state === "applying"
                                      ? "Applying staged change…"
                                      : sc.state === "failed"
                                        ? "Staged edit failed"
                                        : sc.verified_tier
                                          ? `Verified (${sc.verified_tier}): ${sc.verify_passed ? "passed" : "failed"}`
                                          : "Staged diff ready"}
                                </span>
                              </div>

                              {sc.error && (
                                <p className={css.popoverErr} role="alert">
                                  {sc.error}
                                </p>
                              )}

                              {sc.unified_diff && (
                                <div className={css.diffBox} aria-label="Staged unified diff">
                                  {sc.unified_diff.split("\n").map((line, idx, arr) => {
                                    if (idx === arr.length - 1 && line === "") return null;
                                    const cls =
                                      line.startsWith("+") && !line.startsWith("+++")
                                        ? css.diffAdd
                                        : line.startsWith("-") && !line.startsWith("---")
                                          ? css.diffDel
                                          : line.startsWith("@@") || line.startsWith("---") || line.startsWith("+++")
                                            ? css.diffHunk
                                            : "";
                                    return (
                                      <div key={idx} className={`${css.diffLine} ${cls}`}>
                                        {line || " "}
                                      </div>
                                    );
                                  })}
                                </div>
                              )}

                              <div className={css.popoverActions}>
                                {sc.state === "ready" && (
                                  <button
                                    type="button"
                                    className={`${css.microBtn} ${css.microBtnPrimary}`}
                                    onClick={() => void handleApplyStaged(sc)}
                                    disabled={Boolean(busyKind)}
                                  >
                                    {busyKind === "apply" ? "Applying…" : "Apply"}
                                  </button>
                                )}
                                <button
                                  type="button"
                                  className={css.microBtn}
                                  onClick={() => void handleDiscardStaged(sc)}
                                  disabled={Boolean(busyKind)}
                                >
                                  {busyKind === "discard" ? "Discarding…" : "Discard"}
                                </button>
                              </div>
                            </div>
                          )}

                          {showTrust && (
                            <div className={css.trustPanel}>
                              <div>{block.trust_summary}</div>
                              {block.flags.length > 0 && <div>Flags: {block.flags.join(", ")}</div>}
                              {!doc.is_upload && (
                                <div style={{ marginTop: "0.3rem" }}>
                                  <Link
                                    to={`/forensics?path=${encodeURIComponent(doc.root)}&focus=${encodeURIComponent(
                                      block.id,
                                    )}`}
                                  >
                                    Inspect in Forensics
                                  </Link>
                                </div>
                              )}
                            </div>
                          )}

                          <div className={css.popoverFooterLinks}>
                            <button
                              type="button"
                              className={css.inlineLinkBtn}
                              onClick={() => toggleBlockLeanEnglish(block.id)}
                            >
                              Toggle Lean/English for this block
                            </button>
                            <button
                              type="button"
                              className={css.inlineLinkBtn}
                              onClick={() =>
                                setTrustConeOpen((prev) => ({ ...prev, [block.id]: !prev[block.id] }))
                              }
                            >
                              {showTrust ? "Hide trust cone" : "Trust cone summary"}
                            </button>
                            {block.prose_source === "sidecar_stale" && (
                              <button
                                type="button"
                                className={css.inlineLinkBtn}
                                onClick={() => void handleRefreshBlockProse(block)}
                                disabled={Boolean(busyKind)}
                              >
                                {busyKind === "refresh" ? "Refreshing…" : "Refresh stale prose"}
                              </button>
                            )}
                          </div>
                        </aside>
                      )}
                    </article>
                  );
                })}
              </div>
            )}
          </div>
        )}
      </main>

      {macrosOpen && (
        <div
          className={css.modalBackdrop}
          role="dialog"
          aria-modal="true"
          aria-labelledby="reader-macros-title"
          onClick={() => setMacrosOpen(false)}
        >
          <div className={css.modalCard} onClick={(e) => e.stopPropagation()}>
            <div className={css.modalHead}>
              <h2 id="reader-macros-title" className={css.modalTitle}>
                Upgrade to code-first spec macros
              </h2>
              <button
                type="button"
                className={css.popoverClose}
                aria-label="Close modal"
                onClick={() => setMacrosOpen(false)}
              >
                ×
              </button>
            </div>
            <p className="muted" style={{ margin: 0, fontSize: "0.84rem" }}>
              Embed structured English summaries, specifications, and requirement IDs directly in Lean 4 with zero extra
              axioms.
            </p>
            <ol className={css.guideSteps}>
              <li>
                <strong>State requirements in English first:</strong> Add a <code>/-! ... -/</code> module abstract and{" "}
                <code>/-- @english: ... @spec: ... @req: ID -/</code> doc-spec comments above headline theorems before
                writing tactics.
              </li>
              <li>
                <strong>Verify iteratively and audit against cheating:</strong> Run{" "}
                <code>fisher literate verify &lt;path&gt; --paranoid</code> (or <code>fisher forensics</code>) to
                confirm replayable checking with zero <code>sorry</code>, unexpected axioms, <code>native_decide</code>, or
                thin alias definitions.
              </li>
              <li>
                <strong>Refactor dense statements into readable combinators and macros in code:</strong> Scaffold{" "}
                <code>FisherLiterate.lean</code> and annotate headline declarations with <code>literate_spec</code>{" "}
                blocks checked directly by Lean.
              </li>
              <li>
                <strong>Inspect and steer in /read:</strong> Sweep Granularity and Prosaicness, and Cmd/Ctrl-click any
                block to ask grounded questions or launch a staged background edit.
              </li>
            </ol>

            <form className={css.modalForm} onSubmit={(e) => void handleInitMacros(e)}>
              <input
                id="reader-macros-dir"
                name="macrosDir"
                aria-label="Lean project directory"
                className={css.modalInput}
                value={macrosDir}
                onChange={(e) => setMacrosDir(e.target.value)}
                placeholder="/path/to/lean-project"
                spellCheck={false}
              />
              <button
                type="submit"
                className={`${css.microBtn} ${css.microBtnPrimary}`}
                disabled={macrosBusy || !macrosDir.trim()}
              >
                {macrosBusy ? "Scaffolding…" : "Scaffold FisherLiterate.lean"}
              </button>
            </form>

            {macrosError && (
              <p className={css.popoverErr} role="alert">
                {macrosError}
              </p>
            )}

            {macrosResult && (
              <div style={{ marginTop: "0.8rem" }}>
                <div style={{ fontSize: "0.8rem", color: "var(--good)" }}>
                  Created <code>{macrosResult.created_path}</code>
                </div>
                <pre className={css.noticePre}>{macrosResult.snippet}</pre>
              </div>
            )}
          </div>
        </div>
      )}
    </div>
  );
}
