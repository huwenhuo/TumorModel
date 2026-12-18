test_that("spider plot methods return ggplot objects", {
  study <- tm_make_study(animals = 8L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3, 6, 10, 14), animals = 8L)

  expect_s3_class(
    study$plot_spider_tumors(
      study_start_date = "2026-10-14",
      cap_volume_mm3 = 2000
    ),
    "ggplot"
  )
  expect_s3_class(
    study$plot_spider_tumors_faceted(
      study_start_date = "2026-10-14",
      cap_volume_mm3 = 2000
    ),
    "ggplot"
  )
  expect_s3_class(
    study$plot_spider_median(
      study_start_date = "2026-10-14",
      cap_volume_mm3 = 2000
    ),
    "ggplot"
  )
  expect_s3_class(
    study$plot_spider_median(
      study_start_date = "2026-10-14",
      cap_volume_mm3 = 2000,
      facet_by_treatment = FALSE
    ),
    "ggplot"
  )
})


test_that("spider plots expose their data and honor the cap", {
  study <- tm_make_study(animals = 6L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3, 6), animals = 6L)

  p <- study$plot_spider_tumors(
    study_start_date = "2026-10-14",
    cap_volume_mm3 = 500
  )

  plot_data <- attr(p, "plot_data")
  expect_true(is.data.frame(plot_data))
  expect_true(nrow(plot_data) > 0L)
  expect_true(all(plot_data$plot_volume_mm3 <= 500))
  # fixture assigns half the animals; unassigned ones are excluded
  expect_true(all(!is.na(plot_data$treatment_group)))
  # treatment start day attached (fixture starts day 5)
  expect_true(all(plot_data$treatment_start_day == 5))
})


test_that("median summary keeps every mouse in the counts", {
  study <- tm_make_study(animals = 6L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3, 6), animals = 6L)

  p <- study$plot_spider_median(study_start_date = "2026-10-14")
  summary <- attr(p, "plot_data")

  expect_true(is.data.frame(summary))
  expect_true(all(c("median_volume_mm3", "q25", "q75", "n_mice") %in%
                    names(summary)))
  # 3 mice per group in the fixture, both days
  expect_true(all(summary$n_mice == 3))
  expect_true(all(summary$q25 <= summary$median_volume_mm3))
  expect_true(all(summary$median_volume_mm3 <= summary$q75))
})


test_that("spider plots validate arguments", {
  study <- tm_make_study(animals = 4L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3), animals = 4L)

  expect_error(
    study$plot_spider_tumors(study_start_date = "2026-10-14",
                             require_treatment = "yes"),
    "require_treatment"
  )
  expect_error(
    study$plot_spider_tumors_faceted(study_start_date = "2026-10-14",
                                     ncol = 1.5),
    "ncol"
  )
})
