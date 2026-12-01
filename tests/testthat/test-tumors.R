test_that("tumor volume is longest x shortest^2 / 2 regardless of order", {
  study <- tm_make_study(animals = 1L)
  on.exit(unlink(study$path, recursive = TRUE))

  study$add_tumor_measurement(
    tumor_pk = 1L,
    measurement_date = "2026-10-17",
    length_mm = 7,
    width_mm = 3
  )
  study$add_tumor_measurement(
    tumor_pk = 1L,
    measurement_date = "2026-10-20",
    length_mm = 3,
    width_mm = 7
  )

  measurements <- study$tumor_measurements()
  expect_equal(nrow(measurements), 2L)
  expect_equal(unique(measurements$volume_mm3), 31.5)
})

test_that("load_tumor_measurements imports CSV rows", {
  study <- tm_make_study(animals = 2L)
  on.exit(unlink(study$path, recursive = TRUE))

  csv <- tempfile(fileext = ".csv")
  write.csv(
    data.frame(
      animal_id = c(1, 1, 2, 2),
      tumor_label = "RF",
      observation_date = c("2026-10-17", "2026-10-20", "2026-10-17", "2026-10-20"),
      length_mm = c(4, 6, 5, 7),
      width_mm = c(3, 4, 3, 4),
      notes = "",
      check.names = FALSE
    ),
    csv,
    row.names = FALSE
  )

  study$load_tumor_measurements(file = csv)

  measurements <- study$tumor_measurements()
  expect_equal(nrow(measurements), 4L)

  # Volumes must use the same normalized formula as add_tumor_measurement.
  expect_equal(
    measurements$volume_mm3,
    pmax(measurements$length_mm, measurements$width_mm) *
      pmin(measurements$length_mm, measurements$width_mm)^2 / 2
  )
})

test_that("animals_over_tumor_threshold flags large tumors", {
  study <- tm_make_study(animals = 2L)
  on.exit(unlink(study$path, recursive = TRUE))

  study$add_tumor_measurement(
    tumor_pk = 1L,
    measurement_date = "2026-10-17",
    length_mm = 20,
    width_mm = 15
  )
  study$add_tumor_measurement(
    tumor_pk = 2L,
    measurement_date = "2026-10-17",
    length_mm = 4,
    width_mm = 3
  )

  flagged <- study$animals_over_tumor_threshold(volume_threshold_mm3 = 1000)
  expect_true("1" %in% as.character(flagged$animal_id))
  expect_false("2" %in% as.character(flagged$animal_id))
})
