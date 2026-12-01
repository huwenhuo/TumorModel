test_that("add_drug_lot rejects unknown products", {
  study <- tm_make_study(animals = 1L, tumors = FALSE, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  study$add_drug("ghost", drug_type = "antibody")

  expect_error(
    study$add_drug_lot(
      drug = "ghost",
      company_name = "Nowhere",
      catalog_number = "NOPE-1",
      lot_number = "L1"
    )
  )
})

test_that("treatment groups form a central catalog across experiments", {
  study <- tm_make_study(animals = 2L, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  # Groups can be created with no active experiment requirement: they are
  # shared catalog entries, experiment_id is provenance only.
  study$add_treatment_group("shared_group", description = "shared")

  study$create_experiment(
    experiment_id = "exp2",
    experiment_name = "exp2",
    study_start_date = as.Date("2026-12-01"),
    inoculation_date = as.Date("2026-12-01")
  )
  study$set_active_experiment("exp2")

  groups <- study$treatment_groups()
  expect_true("shared_group" %in% groups$group_name)

  # A second experiment sees the same catalog entry, not a copy.
  study$add_treatment_group("exp2_group", description = "second")
  groups <- study$treatment_groups()
  expect_true(all(c("shared_group", "exp2_group") %in% groups$group_name))
})

test_that("duplicate group names are rejected", {
  study <- tm_make_study(animals = 1L, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  study$add_treatment_group("only_once")
  expect_error(study$add_treatment_group("only_once"))
})
