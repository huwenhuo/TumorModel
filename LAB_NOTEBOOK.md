---
title: "Lab Notebook — TumorModel package"
repo: tumor_model_claude
owner: Wenhuo Hu (wh523)
---

# Lab Notebook — TumorModel package

Running record for this repo. One dated entry per working day, newest last.
This repo is software (R6 + SQLite + Shiny package for animal tumor-model
studies), so entries log package work rather than bench protocols; bench
experiments run through the package and are logged in the study repos.
Plan: `PLAN.md` (revision plan). Downstream reference copy + real study data:
`tumorModel/` (data files gitignored).

**Conventions**

- The notebook is a log, not a protocol.
- Entry format: `# YYYY-MM-DD — short title`. Written or completed by the
  assistant after each working session, from actual results.
- Record raw values first, interpretation second. Never rewrite history —
  corrections go in a new dated entry referencing the old one.
- All repos use this filename; `~/repos/utils/collect_lab_notes.sh` gathers
  every repo's notebook into `~/repos/lab_notes/collected/` for review.

---

# 2026-12-01 — Full package revision (merged to main)

- Completed the revision plan (`PLAN.md`): finished the central-catalog
  refactor (`treatment_groups` migrated to nullable `experiment_id` +
  `UNIQUE(group_name)`, duplicate groups merged, versioned via
  `PRAGMA user_version`); fixed `create_experiment()` NULL-date crash,
  orphan `add_drug_lot()`, volume-formula inconsistency, per-experiment kill
  status; transactions around multi-row imports; repo hygiene (removed
  `Rbak/`, stale tarball, checkpoints; real LICENSE; DESCRIPTION fixes;
  roxygen-generated NAMESPACE/man; README rewrite); Shiny custom-code panel
  gated behind `allow_custom_code = FALSE`.
- New capability: optional statistics on plots — `plot_survival(show_logrank)`
  (Mantel–Haenszel vs control) and `plot_tumor_groups(show_pvalues)` (Welch
  t-tests at last common day), plus `data_logrank()` / `data_tumor_ttests()`;
  both default off, existing plots unchanged.
- Outcome: 9 commits merged fast-forward to `main` (`d5ed5a5`); testthat
  suite added (69 tests); `R CMD check` 0 errors / 0 warnings / 0 notes;
  end-to-end + CSV-import smokes pass; real study DB copy migrates and
  plots. Verification scripts kept in `/tmp` (ephemeral).

# 2026-12-17 — Spider / aligned plots + measurement correction (user)

- User added `R/09_spider_plot.R`, `R/10_aligned_plot.R`,
  `R/11_measurement_correction.R` (commit `4bf6497`): spider plots
  (individual / faceted / median), aligned-grid plots per the spider-plot
  convention (first injection = day 10, day 6 synthetic 0, alternating
  +3/+4 dose grid), and transcription-error correction for tumor
  measurements.

# 2026-12-18 — Commit working tree; verify new modules

- Added `tests/testthat/test-spider-plots.R` and `test-aligned-plots.R` for
  the 12-17 modules; full suite passes: 145 passed, 0 failed, 0 errors,
  0 warnings.
- Regenerated `man/TumorModelProject.Rd` with roxygen2 8.1.0 (py310 env) so
  the new methods are documented (+179 lines, no other doc changes);
  dropped the stray `RoxygenNote: 7.3.2` a 7.3.2 run had added.
- `.gitignore`: added `*.rdata` (a workspace export in `tumorModel/` was
  slipping past the `.RData` rule).
- Tracked: `notebooks/` (relocated `00_add_database.ipynb`) and this
  notebook.
- First `R CMD check` (no-manual) over the tree including the 12-17 modules:
  0 errors / 0 warnings / 1 note — undefined global `.data` (tidy-eval
  pronoun in the new plot modules). Fixed with
  `#' @importFrom ggplot2 .data` in `R/00_globals.R`. Re-check then flagged
  only `LAB_NOTEBOOK.md` as an unrecognized top-level file; excluded it via
  `.Rbuildignore` (like `PLAN.md`) — final check 0 errors / 0 warnings /
  0 notes.
- Pushed `main` to `origin` (`4bf6497..8a0128f`).
- Correction (same day): per user request the `tumorModel/` reference copy
  was removed from GitHub — commit `65707af` was dropped from history
  (rebase; the two later commits did not touch it) and `main` force-pushed.
  `tumorModel/` is now fully gitignored; the on-disk reference copy is
  unchanged (restored from a pre-rebase backup, listing + sizes verified).
- Next steps: consider `experiments/` + Makefile scaffolding only if bench
  logs start landing in this repo.
