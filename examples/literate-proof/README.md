# Literate Proof Reader Example

[`SafetyMonitor.lean`](./SafetyMonitor.lean) is a self-contained Lean 4 module annotated with Fisher's zero-dependency doc-spec markers (`@abstract`, `@english`, `@spec`, `@req`, `@proof`), including two proved theorems, a `private lemma`, and one open `sorry` goal.

## 1. Inspect from the terminal (offline)

```bash
# Abstract only (Granularity 0, Prosaicness 0)
fisher literate inspect examples/literate-proof/SafetyMonitor.lean --granularity 0 --prosaicness 0

# Theorem outline in English (Granularity 1, Prosaicness 0)
fisher literate inspect examples/literate-proof/SafetyMonitor.lean --granularity 1 --prosaicness 0

# Full declarations in Readable Spec format (Granularity 2, Prosaicness 1)
fisher literate inspect examples/literate-proof/SafetyMonitor.lean --granularity 2 --prosaicness 1
```

## 2. Open in the `/read` web canvas

```bash
fisher ui
```

Open the printed URL, click **Read**, and enter the path to `examples/literate-proof/SafetyMonitor.lean` (or drag and drop the file onto the page):
- Slide **Granularity** (`[` / `]`) across `Abstract` · `Outline` · `Full`.
- Slide **Prosaicness** (`-` / `=`) across `English` · `Spec` · `Lean`.
- **Cmd/Ctrl-click** any block (or click its subtle hover margin dot) to open the floating **Ask / Request change** popover and inspect its trust cone.

## 3. Opt in to code-first Lean 4 spec macros (Approach 2)

```bash
fisher literate guide
fisher literate init-macros /path/to/your/lean-project
```
