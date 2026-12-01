# TumorModel

An R package for managing preclinical tumor-model (animal) study data in a
per-study SQLite database, with analysis-ready plots for tumor growth and
survival outcomes, dose-administration records, and a Shiny data-entry app.

Everything for one study lives in a single folder containing `study.sqlite`.
All access goes through the `TumorModelProject` R6 object, so the same data
can be used from scripts, notebooks, and the Shiny app without CSV round-trips.

## Installation

```r
install.packages(c(
  "DBI", "R6", "RSQLite", "shiny", "DT", "rhandsontable",
  "ggplot2", "readxl", "devtools"
))

devtools::install_github("YOUR/REPO")   # or:
devtools::install_local("path/to/TumorModel")
```

## Quick start

```r
library(TumorModel)

# Create (or open) a study project folder with its SQLite database.
study <- create_tumor_project("~/studies/my_study", title = "IL4 YUMMER1.7")
# study <- open_tumor_project("~/studies/my_study")

# Optional study-level model metadata.
study$set_model_setup(
  cell_line = "YUMMER1.7",
  inoculation_date = "2026-10-14",
  species = "Mouse", strain = "BALB/c", sex = "F"
)

# Experiments: one project can hold several; one is active at a time.
study$create_experiment(
  experiment_id = "exp1", experiment_name = "anti-IL4",
  study_start_date = "2026-10-14", inoculation_date = "2026-10-14"
)
study$set_active_experiment("exp1")

# Animals and tumors (animals are enrolled in the active experiment).
study$add_animal(animal_id = "1", sex = "F")
study$add_tumor(animal_pk = 1, tumor_label = "RF", site = "Right flank")

# Tumor measurements; volume is stored as longest x shortest^2 / 2.
study$add_tumor_measurement(
  tumor_pk = 1, measurement_date = "2026-10-19", length_mm = 5.2, width_mm = 4.1
)

# Central catalog: drugs, products, lots, treatments, and treatment groups
# are shared across experiments (experiment_id on them is provenance only).
study$add_drug("aIL4", drug_type = "antibody")
study$add_drug_product("aIL4", company_name = "BioXCell", catalog_number = "BE0049")
study$add_drug_lot("aIL4", company_name = "BioXCell", catalog_number = "BE0049",
                   lot_number = "908324N1")
study$add_treatment("aIL4_100ug_IP", drug = "aIL4", company_name = "BioXCell",
                    catalog_number = "BE0049", treatment_dose = 100,
                    dose_unit = "ug", route = "IP")
study$add_treatment_group("treated", description = "anti-IL4")
study$add_treatment_to_group("treated", "aIL4_100ug_IP")

# Assign animals (per experiment) and record doses.
study$assign_animal_to_treatment_group(
  animal_id = "1", treatment_group = "treated", treatment_start_date = "2026-10-19"
)
sched <- study$prepare_scheduled_doses(
  dates = "2026-10-22", lot_numbers = c(aIL4 = "908324N1"),
  route = "IP", injection_volume_ul = 100
)
study$record_prepared_doses(doses_to_record = sched, confirm = TRUE)

# Euthanasia dates drive the survival analysis.
study$record_killed_animals(animal_id = "1", killed_date = "2026-11-02",
                           reason = "endpoint", confirm = TRUE)
```

## Plots

Study Day 0 is the `study_start_date` passed to the plotting functions
(typically the inoculation date).

```r
study$plot_individual_tumors(study_start_date = "2026-10-14")
study$plot_tumor_groups(study_start_date = "2026-10-14",
                        summary = "mean", error_bar = "sem")
study$plot_survival(study_start_date = "2026-10-14", censor_date = "2026-11-10")
```

Optional statistics (default off, so existing plots are unchanged):

```r
# Pairwise log-rank (Mantel-Cox) versus a control group, in the caption.
study$plot_survival(study_start_date = "2026-10-14", censor_date = "2026-11-10",
                    control_group = "control", show_logrank = TRUE)
study$data_logrank(study_start_date = "2026-10-14", censor_date = "2026-11-10",
                   control_group = "control")   # p-value table

# Welch t-tests versus control at the last common measurement day.
study$plot_tumor_groups(study_start_date = "2026-10-14",
                        control_group = "control", show_pvalues = TRUE)
study$data_tumor_ttests(study_start_date = "2026-10-14",
                        control_group = "control")
```

`control_group` refers to the treatment label shown in the plot legend:
the treatment group's description (or group name if it has no description).

## Import

- `load_tumor_measurements()` / `read_tumor_measurements_excel()`: bulk
  tumor-measurement import from CSV/Excel.
- `import_treatment_allocation()`: treatment-group allocation from a sheet.
- `import_doses()`: dose records from a sheet.

Bulk imports run inside a single transaction: a mid-file error leaves the
database unchanged.

## Shiny data-entry app

```r
run_study_app(study, host = "127.0.0.1", port = 3838)
```

Tabs for animals/tumors, drugs/products, treatments/doses, and plots.
`host = "0.0.0.0"` (the default) exposes the app on all network interfaces,
which is what Open OnDemand proxying needs; use `127.0.0.1` for private
sessions. The plotting tab's custom R-code editor executes code on the
server and is therefore disabled unless you pass `allow_custom_code = TRUE`
to `run_study_app()`; enable it only when every user who can reach the app
is trusted.

## Development

```r
devtools::load_all()
devtools::test()
devtools::document()   # regenerates NAMESPACE/ and man/ from roxygen blocks
```
