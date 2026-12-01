test_that("load_tumor_measurements rolls back a bad file entirely", {
  study <- tm_make_study(animals = 2L)
  on.exit(unlink(study$path, recursive = TRUE))

  csv <- tempfile(fileext = ".csv")
  writeLines(
    c(
      "animal_id,tumor_label,observation_date,length_mm,width_mm,notes",
      "1,RF,2026-10-17,4,3,",
      "1,RF,2026-10-20,6,4,",
      # Bad row: unknown animal id.
      "999,RF,2026-10-23,7,5,"
    ),
    csv
  )

  expect_error(study$load_tumor_measurements(file = csv))

  # Transactional: nothing from the failed file should be stored.
  expect_equal(nrow(study$tumor_measurements()), 0L)
})

test_that("import_treatment_allocation assigns from a sheet", {
  study <- tm_make_study(animals = 3L, tumors = FALSE, assignments = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  csv <- tempfile(fileext = ".csv")
  writeLines(
    c(
      "Cage,id,treatment",
      "1,1,control",
      "1,2,treated",
      "2,3,treated"
    ),
    csv
  )

  study$import_treatment_allocation(
    csv_file = csv,
    assignment_date = "2026-10-19",
    treatment_start_date = "2026-10-19",
    validate_cages = FALSE
  )

  assignments <- study$treatment_assignments()
  expect_equal(nrow(assignments), 3L)
  expect_true(all(c("g1", "g2") %in% assignments$treatment_group))
})
