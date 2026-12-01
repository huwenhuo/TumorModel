test_that("plot methods return ggplot objects", {
  study <- tm_make_study(animals = 6L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3, 6, 10), animals = 6L)
  study$record_killed_animals(
    animal_id = "1",
    killed_date = "2026-10-27",
    reason = "endpoint",
    confirm = TRUE
  )

  expect_s3_class(
    study$plot_individual_tumors(study_start_date = "2026-10-14"),
    "ggplot"
  )
  expect_s3_class(
    study$plot_tumor_groups(study_start_date = "2026-10-14"),
    "ggplot"
  )
  expect_s3_class(
    study$plot_tumor_groups_locf(study_start_date = "2026-10-14"),
    "ggplot"
  )
  expect_s3_class(
    study$plot_survival(
      study_start_date = "2026-10-14",
      censor_date = as.Date("2026-11-10")
    ),
    "ggplot"
  )
})

test_that("plot attributes expose the underlying data", {
  study <- tm_make_study(animals = 4L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3, 6), animals = 4L)

  p <- study$plot_tumor_groups(study_start_date = "2026-10-14")
  expect_true(is.data.frame(attr(p, "plot_data")))
  expect_true(is.data.frame(attr(p, "individual_data")))
  expect_true(nrow(attr(p, "plot_data")) > 0L)
})
