# TumorModel package revision plan

## Context

`TumorModel` (this repo) is the user's R6+SQLite package for managing preclinical
cancer-immunotherapy tumor studies; downstream notebooks/scripts live in
`tumorModel/tumorModel/` (copied in) and call ~55 `study$...` methods.
The user authorized a full revision (bug fixes, hygiene, refactor, tests, new
capabilities) and has a backup.

Verified findings (hands-on smoke tests with `conda run -n py310 Rscript`,
R 4.5.3 + devtools/testthat/roxygen2 installed in that env):

- **The working tree is broken**: uncommitted edits to `R/05_drug_2ndpart.R` /
  `R/06_treatment.R` removed `experiment_id` from the `treatment_groups` INSERT
  (column is `NOT NULL`) → `add_treatment_group()` fails on any fresh DB
  (`NOT NULL constraint failed`). Committed HEAD passes the full end-to-end
  workflow (animals → tumors → measurements → groups → assign → doses → plots →
  kills) and the CSV import paths.
- `create_experiment()` crashes with cryptic `Parameter 4 does not have length 1`
  when `study_start_date`/`inoculation_date` are left NULL (NULL not converted to
  `NA_character_`) — `R/01_database.R:1024-1048,1082-1091`.
- `add_drug_lot()` silently creates an orphan lot (NULL `drug_product_pk`) when
  the product doesn't exist — `R/05_drug.R:820`.
- `add_tumor_measurement` normalizes length/width (max/min) but
  `load_tumor_measurements` and the Excel importer use raw `L*W²/2` — inconsistent.
- Day convention clash: importer Day 1 = inoculation, plots Day 0 = start.
- No transactions in import/dose loops (partial writes on mid-loop failure);
  per-row schema re-ensuring (~40 DDL per row).
- `set_animal_killed_date` mutates the *global* `animals.killed_date` (affects
  other experiments) and never resets status when cleared.
- Packaging: `R/00_add_database.ipynb` + `R/.ipynb_checkpoints/` + `R/.gitkeep`
  inside `R/`; stale `Rbak/` (md5-identical to `R/` for 11/14 files); committed
  `TumorModel_0.1.0.tar.gz`; 0-byte `LICENSE`; NAMESPACE hand-edited and missing
  exports that have `@export` tags (drug/treatment/plotting module UIs);
  `readxl`/`utils`/`tools`/`stats` used via `::` but not in DESCRIPTION;
  `man/` stale (no `plotting_*.Rd`); zero tests; README stale.
- Shiny layer: `eval(parse(text=...))` custom-plot panel + `host="0.0.0.0"`
  default = remote R code execution; `shiny::stopApp()` can't stop a `shinyApp`
  server; eager DB reads at session start can crash the whole app.
- Security note: `R/00_add_database.ipynb` cell 26 reaches into
  `study$.__enclos_env__$private$connect()` and runs raw DELETEs.

**Hard constraint**: keep all ~55 `study$...` method names/signatures used by
`tumorModel/tumorModel/IL4_YUMMER1_7.r`, `create_new_study.R`, and the 4
notebooks backward compatible (extracted list available; includes
`create/open_tumor_project`, `set_model_setup`, `add_animal`, `add_tumor`,
`add_tumor_measurement`, `load_tumor_measurements`, `read_tumor_measurements_excel`,
`add_drug/product/lot`, `add_treatment(_group/_to_group)`,
`assign_animal_to_treatment_group`, `import_treatment_allocation`,
`prepare_scheduled_doses`, `record_prepared_doses`, `record_killed_animals`,
`animals_over_tumor_threshold`, `plot_*`, `data_*`, …).

## Step 0 — Safety net first

- Commit the current working tree as-is (WIP) on a new branch
  `revise-tumormodel` so nothing is lost before edits (user has an external
  backup, but git-level safety is cheap).

## Step 1 — Finish the central-catalog refactor (user confirmed direction)

User intent (confirmed): drugs, treatments, treatment groups, and regimens are a
**central catalog** shared across experiments; `experiment_id` on those rows is
provenance only ("when/where I added it"). `drugs`/`drug_products`/`drug_lots`/
`treatments` are already global tables; only `treatment_groups` still enforces
`experiment_id TEXT NOT NULL` + `UNIQUE(experiment_id, group_name)`
(`R/01_database.R:547-560`) — that's what breaks the working-tree code.

- Schema migration in `.tm_initialize_schema`, versioned via
  `PRAGMA user_version` (none exists today; introduce it): rebuild
  `treatment_groups` with `experiment_id TEXT NULL` (provenance) and
  `UNIQUE(group_name)`. Data migration: if the same `group_name` exists in
  multiple experiments, keep the lowest `treatment_group_pk`, repoint
  `treatment_group_regimens` and `animal_treatment_assignments` to it, delete
  duplicates. Run against a copy of the user's real `study.sqlite` first.
- `R/05_drug_2ndpart.R`: keep name-only `.tm_group_pk` (correct for central
  catalog); write `experiment_id` as nullable provenance on insert; fix roxygen
  that documents a nonexistent `user_id` param; fix the broken indentation
  (function bodies at column 0).
- `R/06_treatment.R`: keep the active-experiment derivation for
  assignments/doses (those ARE per-experiment via animals ⋈ experiment_animals);
  finish indentation cleanup.
- Verify `treatment_groups()` / `treatment_group_regimens()` list the central
  catalog consistently (no leftover experiment filters claiming "active
  experiment" in docs).

## Step 2 — Core bug fixes

- `create_experiment`: NULL dates → `NA_character_` before binding
  (`R/01_database.R:1024-1048`).
- `add_drug_lot`: error when product not found instead of silent NULL FK
  (`R/05_drug.R:820`).
- Volume formula: single helper `.tm_tumor_volume(length, width)` =
  `max*min²/2` used by `add_tumor_measurement`, `load_tumor_measurements`,
  Excel importer (`R/04_tumor_2ndpart.R`, `R/07_import.R:712`).
- Day convention: keep stored dates; make plots and importer both derive day
  from the same helper (document Day 0 = start; importer gains `day_zero` arg
  defaulting to current behavior so old CSVs still match).
- `set_animal_killed_date`/`record_killed_animals`: per-experiment status via
  `experiment_animals`, global `animals.killed_date` only set when the animal is
  killed in its active experiment; reset status when cleared
  (`R/02_animal.R:613-626`).
- Wrap multi-row operations (`import_treatment_allocation`,
  `record_prepared_doses`, `import_doses`, `load_tumor_measurements`) in
  `DBI::dbWithTransaction`; hoist `.tm_ensure_treatment_schema` out of per-row
  loops.
- Replace `stop(e)` re-raises with `stop(call. = FALSE)` messages; match SQLite
  errors on `conditionMessage` without language assumptions where feasible.
- Remove dead code: `.tm_active_experiment_for_user` alias (R/02_animal.R:17),
  `.tm_require_treatment_columns` (R/01_database.R:124), duplicate CREATE INDEX
  (R/01_database.R:660-674), dead commented module block (R/95:138-148).

## Step 3 — Repo hygiene

- `git rm -r Rbak/ TumorModel_0.1.0.tar.gz R/.ipynb_checkpoints/ R/.gitkeep`;
  move `R/00_add_database.ipynb` → `notebooks/`; add `.Rbuildignore` entries
  (`Rbak`, `notebooks`, `scripts`, `examples`, `tumorModel`, `example_vars.csv`,
  `.*\.tar\.gz`, unanchored `\.ipynb_checkpoints`); move `example_vars.csv` →
  `data-raw/` (referenced by nothing; keep as template).
- Write real MIT `LICENSE` (holder: Wenhuo Hu, 2026).
- DESCRIPTION: add `readxl`, `stats`, `tools`, `utils` to Imports; add
  `readxl` to README install list.
- Regenerate NAMESPACE + man/ via `roxygen2::roxygenise()` (py310 env) instead
  of hand edits; keep the 6 existing exports plus the module UI/server exports
  that carry `@export` tags.
- Rewrite README to match the actual API (it currently advertises features and
  omits the R6 workflow).

## Step 4 — Shiny layer fixes (targeted, not a rewrite)

- Custom-plot `eval(parse(...))` panel: gate behind an explicit
  `allow_custom_code = FALSE` parameter in `run_study_app()`/`plotting_server`,
  default off with a UI notice; keep `host` default but document it.
- Replace `shiny::stopApp()` button with a session-exit message (can't stop a
  shared server) or remove it.
- Wrap the four module servers' startup DB reads in `tryCatch` + `showNotification`
  so one broken tab doesn't kill the app.
- Measurement save loop → single transaction (mirrors Step 2).

## Step 5 — Tests (tests/testthat/)

- Add `tests/testthat.R` runner + `helper.R` fixture: fresh temp study with
  experiment/animals/tumors/groups (mirrors the /tmp/smoke3.R script that now
  passes on HEAD).
- Core suites: project lifecycle, animals/kills, tumors/measurements (volume
  normalization), drugs/products/lots (orphan-lot error), treatments/groups
  (the Step-1 regression + central-catalog migration on a copy of the real
  `study.sqlite`), dose prepare/record, CSV import round-trip using
  `data-raw/example_vars.csv` and the user's `animal_sheet.csv`/`tx_sheet.csv`
  (copied into `tests/testthat/fixtures/`), plot methods return ggplot objects,
  log-rank helper validated against a hand-computed example.
- Target: every method in the user's 55-call surface exercised at least once.

## Step 6 — New capability: statistics on plots (user-selected)

- `plot_survival(..., control_group = NULL, show_logrank = FALSE)`: pairwise
  log-rank (Mantel–Haenszel) of each treatment group vs `control_group`,
  annotated in the plot caption/legend. Implemented in base R (expected
  observed/minus-expected over event times, `stats::pchisq`) — no new deps.
- `plot_tumor_groups(..., control_group = NULL, show_pvalues = FALSE)`:
  Welch t-tests vs control at the last common measurement day, annotated at
  the top of the panel.
- Both default OFF → existing plots unchanged; expose the raw p-value tables
  via matching `data_*` helpers for papers.

## Verification

- `conda run -n py310 Rscript -e 'devtools::load_all("."); testthat::test_local()'`
- `conda run -n py310 Rscript -e 'devtools::check()'` — target: 0 errors, 0 warnings.
- Re-run the end-to-end smoke script (currently passing on HEAD copy in
  /tmp/tm_head) against the revised tree, including the CSV import paths with
  the user's real `animal_sheet.csv`/`tx_sheet.csv`.
- `shiny::testServer`-style smoke: `run_study_app()` launches (headless check
  via `shiny::shinyAppDir` not needed; just `R CMD check` + manual note).
- Open the user's real study DB copy (`tumorModel/tumorModel/study/study.sqlite`,
  read-only copy) with the revised package and confirm `study$animals()`,
  `tumor_measurements()`, `treatment_assignments()`, and plots render.

## Out of scope

- No changes to downstream `tumorModel/tumorModel/` code (reference only).
- No DB schema migration beyond additive columns; existing `study.sqlite` files
  must keep opening via `open_tumor_project()`.
