test_that("log-rank matches a hand-computed example", {
  # Treatment events at days 2 and 4; control events at days 6 and 8.
  # O-E = (1 - 1/2) + (1 - 1/3) = 7/6
  # V   = 1*3/3 * (2*2/16) + 1*2/2 * (1*2/9) = 17/36
  # chi2 = (7/6)^2 / (17/36) = 49/17; p = pchisq(49/17, 1, lower = FALSE)
  d <- data.frame(
    survival_day = c(2, 4, 6, 8),
    event = c(1, 1, 1, 1)
  )
  group <- c(TRUE, TRUE, FALSE, FALSE)

  p <- TumorModel:::.tm_logrank_two_sample(d, group)
  expected <- stats::pchisq((7 / 6)^2 / (17 / 36), df = 1, lower.tail = FALSE)
  expect_equal(p, expected, tolerance = 1e-10)

  # No events -> no information.
  d0 <- data.frame(survival_day = c(3, 5, 3, 5), event = c(0, 0, 0, 0))
  expect_true(is.na(TumorModel:::.tm_logrank_two_sample(d0, group)))
})

test_that("p-value formatting is compact", {
  expect_equal(TumorModel:::.tm_format_pvalue(NA), "p=NA")
  expect_equal(TumorModel:::.tm_format_pvalue(0.0001), "p<0.001")
  expect_equal(TumorModel:::.tm_format_pvalue(0.1234), "p=0.123")
})

test_that("data_logrank and plot_survival annotation work", {
  study <- tm_make_study(animals = 8L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3, 6, 10), animals = 8L)
  study$record_killed_animals(
    animal_id = c("1", "2"),
    killed_date = "2026-10-27",
    reason = "endpoint",
    confirm = TRUE
  )

  lr <- study$data_logrank(
    study_start_date = "2026-10-14",
    censor_date = as.Date("2026-11-10"),
    control_group = "control"
  )

  expect_equal(nrow(lr), 1L)
  expect_equal(lr$treatment, "treated")
  expect_false(is.na(lr$p_value))

  p <- study$plot_survival(
    study_start_date = "2026-10-14",
    censor_date = as.Date("2026-11-10"),
    control_group = "control",
    show_logrank = TRUE
  )
  caption <- ggplot2::ggplot_build(p)$plot$labels$caption
  expect_match(caption, "Log-rank vs control")
  expect_false(is.null(attr(p, "logrank")))

  # Default plots stay unannotated.
  p_plain <- study$plot_survival(
    study_start_date = "2026-10-14",
    censor_date = as.Date("2026-11-10")
  )
  expect_null(ggplot2::ggplot_build(p_plain)$plot$labels$caption)
})

test_that("show_logrank requires control_group", {
  study <- tm_make_study(animals = 4L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3), animals = 4L)

  expect_error(
    study$plot_survival(
      study_start_date = "2026-10-14",
      censor_date = as.Date("2026-11-10"),
      show_logrank = TRUE
    ),
    "control_group"
  )
})

test_that("data_tumor_ttests tests at the last common day", {
  study <- tm_make_study(animals = 8L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3, 6, 10), animals = 8L)

  tt <- study$data_tumor_ttests(
    study_start_date = "2026-10-14",
    control_group = "control"
  )

  expect_equal(nrow(tt), 1L)
  expect_equal(tt$test_day, 10)
  expect_equal(tt$n_treated, 4L)
  expect_equal(tt$n_control, 4L)
  expect_true(tt$p_value < 0.05)

  p <- study$plot_tumor_groups(
    study_start_date = "2026-10-14",
    control_group = "control",
    show_pvalues = TRUE
  )
  caption <- ggplot2::ggplot_build(p)$plot$labels$caption
  expect_match(caption, "Welch t-test vs control at day 10")

  p_plain <- study$plot_tumor_groups(study_start_date = "2026-10-14")
  expect_null(ggplot2::ggplot_build(p_plain)$plot$labels$caption)
})

test_that("unknown control_group gives a helpful error", {
  study <- tm_make_study(animals = 4L)
  on.exit(unlink(study$path, recursive = TRUE))

  tm_add_measurements(study, days = c(3), animals = 4L)

  expect_error(
    study$data_tumor_ttests(
      study_start_date = "2026-10-14",
      control_group = "does_not_exist"
    ),
    "must be one of"
  )
})
