---
name: fisher-autoformalize
description: Stage and run Theorem Fisher managed workflows (`/autoformalize`, `/formalize`, `/draft`, `/prove`, `/review`) from informal math documents (`.pdf`, `.tex`, `.md`, `.txt`, `.rst`) or Lean projects. Use when autoformalizing a paper or running a structured proving workflow.
---

# Fisher Autoformalization & Managed Workflows

## Running via CLI

1. Ensure your project is initialized or selected:
   ```bash
   fisher project status
   ```
2. Preview or launch a managed workflow (supports `opencode`, `claude-code`, `antigravity`, `fisher`, and `codex` backends):
   ```bash
   fisher plan "/autoformalize /path/to/paper.pdf"
   fisher launch "/autoformalize /path/to/paper.pdf"
   ```
   Use `--print` for headless execution:
   ```bash
   fisher launch --print "/prove src/Main.lean"
   ```

## Running via Web UI (`fisher ui`)

1. Start `fisher ui` and open the **Forensics** tab (`/forensics`) or **Sessions** tab (`/sessions`).
2. Drag and drop a `.pdf`, `.tex`, `.md`, `.txt`, or `.rst` document onto `/forensics` (or click **Attach doc** in `StartRun` on `/sessions`).
3. Pick your target Lean project directory and workflow (`/autoformalize`, `/formalize`, or `/draft`), add optional theorem-focus notes, and click **Start Autoformalization** to monitor the live session.
4. Once `.lean` files are generated, open them in `/forensics` (or run `fisher forensics <file>`) to verify there are no unintended axioms, `sorry`s, or definitional aliases.
