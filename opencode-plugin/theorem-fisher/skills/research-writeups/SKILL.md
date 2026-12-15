---
name: research-writeups
description: Author claim-backed scientific Markdown writeups with `fisher: writeup` frontmatter, inline `[[claim:C-...]]` citation pills, `[live]` comparison tables, and `[[figure:C-...]]` embeds.
---

# Claim-Backed Research Writeups

## Format

Start every writeup Markdown file with YAML frontmatter:

```yaml
---
fisher: writeup
title: Experiment & Proof Summary
---
```

## Citation & Prose Rules

1. **Every data-derived or proof assertion must cite a Knowledge Graph claim** using inline pill syntax right after the phrase it supports:
   - `Regularization reduced holdout RMSE to 0.31 [[claim:C-0123456789ab]] while main_thm compiled with 0 sorries [[claim:C-fedcba987654]].`
2. **Never fabricate or guess a claim ID**: discover IDs with `get_claims` first, or mint them via `capture_file_evidence`, `capture_formal_proof`, `fisher_sdk`, or `add_finding`.
3. **Figures**: embed captured figures on their own paragraph via `[[figure:C-0123456789ab]]` followed by a `Figure: ...` caption.
4. **Scientific prose**: lead with results, state populations/splits explicitly (validation vs. test), avoid hype filler, and verify the rendered writeup in `fisher ui` under the **Writeups** tab to confirm zero unresolved citation pills.
