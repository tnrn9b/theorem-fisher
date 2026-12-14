---
description: Stage and run Theorem Fisher's /autoformalize workflow from an informal math document
argument-hint: "<PATH_TO_DOC_OR_PROMPT>"
---

# /theorem-fisher:autoformalize

Arguments: `$ARGUMENTS`.

Read the `fisher-autoformalize` skill first.

1. Check `fisher project status` to confirm an active Lean project is selected (or initialize one with `fisher project init` / `fisher project use <dir>`).
2. Preview the staged launch plan first with `fisher plan "/autoformalize $ARGUMENTS"`.
3. Run the workflow with `fisher launch "/autoformalize $ARGUMENTS"` (or `--print` if running non-interactively).
4. Once `.lean` files are produced, run `fisher forensics` on the generated output to check declaration dependencies, axioms, `sorry` holes, and definitional fidelity against the source document.
