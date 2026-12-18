# Fixtures: a study with measurements AND recorded doses, which the aligned
# figure family needs (dose dates drive the grid alignment).
tm_make_aligned_study <- function(animals = 8L, dose_days = c(10, 13, 17)) {
  study <- tm_make_study(animals = animals)
  tm_add_measurements(study, days = c(3, 6, 10, 13, 17, 20), animals = animals)

  for (day in dose_days) {
    sched <- study$prepare_scheduled_doses(
      dates = format(as.Date("2026-10-14") + day, "%Y-%m-%d"),
      lot_numbers = c(PBS = "PBSLOT", aTest = "ABLOT"),
      route = "IP",
      injection_volume_ul = 100
    )
    study$record_prepared_doses(doses_to_record = sched, confirm = TRUE)
  }

  study
}

test_that("the aligned grid alternates +3/+4 from first_dose_day", {
  grid <- TumorModel:::.tm_aligned_grid(first_dose_day = 10,
                                                zero_day = 6)
  expect_equal(unname(grid$grid[1:7]), c(10, 13, 17, 20, 24, 27, 31))
  expect_equal(unname(grid$days[1:8]), c(6, 10, 13, 17, 20, 24, 27, 31))
  expect_equal(names(grid$grid)[1:3], c("1", "2", "3"))

  shifted <- TumorModel:::.tm_aligned_grid(first_dose_day = 12,
                                                   zero_day = 8,
                                                   n_slots = 4L)
  expect_equal(unname(shifted$grid), c(12, 15, 19, 22))
  expect_length(shifted$grid, 4L)

  expect_error(
    TumorModel:::.tm_aligned_grid(first_dose_day = 5, zero_day = 6),
    "earlier"
  )
})

test_that("aligned_tumor_points places every mouse on the grid", {
  study <- tm_make_aligned_study()
  on.exit(unlink(study$path, recursive = TRUE))

  pts <- study$aligned_tumor_points(
    study_start_date = "2026-10-14",
    cap_volume_mm3 = 2000
  )

  grid <- attr(pts, "grid")
  expect_true(all(pts$day_aligned %in% grid$days))
  expect_equal(anyDuplicated(paste(pts$animal_id, pts$day_aligned)), 0L)

  # one synthetic zero per mouse, at zero_day
  zeros <- pts[pts$point_type == "zero", ]
  expect_equal(nrow(zeros), 8L)
  expect_true(all(zeros$day_aligned == 6))
  expect_true(all(zeros$volume_mm3_plotted == 0))
  expect_true(all(is.na(zeros$length_mm)))

  # every dose gets exactly one point per mouse
  dosed <- pts[pts$point_type == "injection_day", ]
  expect_setequal(unique(dosed$dose_number), c(1L, 2L, 3L))
  expect_equal(nrow(dosed), 8L * 3L)

  # real readings carry calipers, and the volume formula holds
  real <- pts[pts$point_type %in% c("injection_day", "post_injection"), ]
  expect_false(any(is.na(real$length_mm)))
  expect_equal(
    real$volume_mm3_raw,
    pmax(real$length_mm, real$width_mm) *
      pmin(real$length_mm, real$width_mm)^2 / 2,
    tolerance = 1e-8
  )

  # point_type vocabulary + the cap is honored for display
  # (this fixture ends all arms on the same day, so it may have no locf rows;
  # the LOCF test below covers that point type)
  expect_true(all(unique(pts$point_type) %in%
                    c("zero", "injection_day", "post_injection", "locf")))
  expect_true(all(pts$volume_mm3_plotted <= 2000))
})

test_that("LOCF rows fill the grid up to each arm's furthest real day", {
  study <- tm_make_aligned_study()
  on.exit(unlink(study$path, recursive = TRUE))

  # cull the last mouse of each arm: drop its later measurements
  for (pk in c(1L, 8L)) {
    all_m <- study$tumor_measurements()
    late <- all_m[
      all_m$animal_pk == pk &
        as.Date(all_m$measurement_date) > as.Date("2026-10-14") + 13,
    ]
    for (i in seq_len(nrow(late))) {
      study$delete_tumor_measurement(measurement_pk = late$measurement_pk[i])
    }
  }

  pts <- study$aligned_tumor_points(
    study_start_date = "2026-10-14", cap_volume_mm3 = 2000
  )
  locf <- pts[pts$point_type == "locf", ]

  expect_true(nrow(locf) > 0L)
  # LOCF carries the last real volume forward, never a new one
  for (id in unique(locf$animal_id)) {
    real <- pts[pts$animal_id == id &
                  pts$point_type %in% c("injection_day", "post_injection"), ]
    last_real <- real[order(real$day_aligned), ][nrow(real), ]
    carried <- locf[locf$animal_id == id, ]
    expect_true(all(carried$volume_mm3_plotted == last_real$volume_mm3_plotted))
    expect_true(all(carried$day_aligned > last_real$day_aligned))
    # bounded to the arm's furthest real grid day
    arm <- last_real$treatment[1]
    arm_max <- max(pts$day_aligned[pts$treatment == arm &
                                     pts$point_type != "locf"])
    expect_true(all(carried$day_aligned <= arm_max))
  }
})

test_that("exclude_animal_ids removes a mouse from every point type", {
  study <- tm_make_aligned_study()
  on.exit(unlink(study$path, recursive = TRUE))

  pts <- study$aligned_tumor_points(
    study_start_date = "2026-10-14",
    cap_volume_mm3 = 2000,
    exclude_animal_ids = c("1", "8")
  )

  expect_false(any(pts$animal_id %in% c("1", "8")))
  expect_equal(length(unique(pts$animal_id)), 6L)
})

test_that("aligned plot methods return ggplots and expose their data", {
  study <- tm_make_aligned_study()
  on.exit(unlink(study$path, recursive = TRUE))

  args <- list(study_start_date = "2026-10-14", cap_volume_mm3 = 2000)

  p_spider <- do.call(study$plot_spider_aligned, args)
  expect_s3_class(p_spider, "ggplot")
  expect_s3_class(do.call(study$plot_spider_aligned,
                          c(args, label_animals = TRUE)), "ggplot")
  expect_s3_class(do.call(study$plot_median_aligned, args), "ggplot")
  expect_s3_class(do.call(study$plot_median_fit,
                          c(args, n_fit_doses = 3L)), "ggplot")

  expect_false(is.null(attr(p_spider, "plot_data")))
  med <- attr(do.call(study$plot_median_aligned, args), "plot_data")
  expect_true(all(c("treatment", "day_aligned", "median_mm3", "n") %in%
                    names(med)))

  fit <- do.call(study$plot_median_fit, c(args, n_fit_doses = 3L))
  k_tab <- attr(fit, "plot_data")
  expect_true(all(c("treatment", "k", "Td_days") %in% names(k_tab)))
  expect_true(all(k_tab$Td_days > 0 | is.na(k_tab$Td_days)))
})

test_that("plot_median_fit uses only the first n_fit_doses time points", {
  study <- tm_make_aligned_study()
  on.exit(unlink(study$path, recursive = TRUE))

  pts <- study$aligned_tumor_points(
    study_start_date = "2026-10-14", cap_volume_mm3 = 2000
  )
  med <- TumorModel:::.tm_aligned_median_data(pts)
  grid <- attr(pts, "grid")

  fit3 <- TumorModel:::.tm_aligned_fit_data(
    med, grid, first_dose_day = 10, n_fit_doses = 3L, cap_volume_mm3 = 2000
  )
  expect_equal(fit3$fit_day_max, grid$grid[[3]])
  expect_true(all(fit3$points$day_aligned <= fit3$fit_day_max))
  expect_true(all(fit3$points$median_mm3 > 0))

  expect_error(
    TumorModel:::.tm_aligned_fit_data(
      med, grid, first_dose_day = 10, n_fit_doses = 1L, cap_volume_mm3 = 2000
    ),
    "n_fit_doses"
  )
})

test_that("plot_arm_compare fits the two arms separately", {
  study <- tm_make_aligned_study()
  on.exit(unlink(study$path, recursive = TRUE))

  arms <- unique(study$aligned_tumor_points(
    study_start_date = "2026-10-14", cap_volume_mm3 = 2000
  )$treatment)
  expect_length(arms, 2L)

  cmp <- study$plot_arm_compare(
    arms = arms, study_start_date = "2026-10-14", cap_volume_mm3 = 2000
  )

  expect_named(cmp, c("spider", "medianfit"))
  expect_s3_class(cmp$spider, "ggplot")
  expect_s3_class(cmp$medianfit, "ggplot")

  k_tab <- attr(cmp$medianfit, "plot_data")
  expect_equal(k_tab$treatment, arms)
  expect_false(anyNA(k_tab$k))
  # the two arms are fitted independently, so their rates differ
  expect_false(isTRUE(all.equal(k_tab$k[1], k_tab$k[2])))

  expect_error(
    study$plot_arm_compare(arms = arms[1], study_start_date = "2026-10-14"),
    "exactly two"
  )
})

test_that("correct_tumor_measurements dry-runs then writes, idempotently", {
  study <- tm_make_study(animals = 4L)
  on.exit(unlink(study$path, recursive = TRUE))
  tm_add_measurements(study, days = c(3, 10), animals = 4L)

  before <- study$tumor_measurements()
  target <- before[
    before$animal_id == "2" &
      as.Date(before$measurement_date) == as.Date("2026-10-14") + 10,
  ]
  expect_equal(nrow(target), 1L)

  corrections <- list(list(
    animal = "2",
    fixes = list("2026-10-24" = c(length = 0, width = 9.5))
  ))

  plan <- study$correct_tumor_measurements(corrections)
  after_dry <- study$tumor_measurements()
  expect_equal(nrow(after_dry), nrow(before))
  expect_equal(
    after_dry$width_mm[after_dry$measurement_pk == target$measurement_pk],
    target$width_mm
  )

  expect_equal(plan$width_new, 9.5)
  expect_equal(
    plan$volume_new,
    max(plan$length_new, 9.5) * min(plan$length_new, 9.5)^2 / 2
  )

  study$correct_tumor_measurements(corrections, confirm_write = TRUE)
  written <- study$tumor_measurements()
  row <- written[written$measurement_pk == target$measurement_pk, ]
  expect_equal(row$width_mm, 9.5)
  expect_equal(row$length_mm, target$length_mm)  # 0 kept the stored length
  expect_equal(
    row$volume_mm3,
    max(row$length_mm, row$width_mm) * min(row$length_mm, row$width_mm)^2 / 2
  )

  # idempotent: re-running changes nothing
  again <- study$correct_tumor_measurements(corrections, confirm_write = TRUE)
  expect_equal(again$volume_new, again$volume_old)
})

test_that("correct_tumor_measurements rejects malformed corrections", {
  study <- tm_make_study(animals = 2L)
  on.exit(unlink(study$path, recursive = TRUE))
  tm_add_measurements(study, days = c(3), animals = 2L)

  expect_error(
    study$correct_tumor_measurements(list(list(animal = "1"))),
    "fixes"
  )
  expect_error(
    study$correct_tumor_measurements(list(list(
      animal = "1",
      fixes = list("2026-10-17" = c(length = 0, width = 0))
    ))),
    "both length and width"
  )
  expect_error(
    study$correct_tumor_measurements(list(list(
      animal = "1",
      fixes = list("2026-10-17" = c(length = 5))
    ))),
    "length"
  )
  # a date with no measurement row is refused, not silently skipped
  expect_error(
    study$correct_tumor_measurements(list(list(
      animal = "1",
      fixes = list("2027-01-01" = c(length = 0, width = 5))
    ))),
    "exactly one"
  )
})
