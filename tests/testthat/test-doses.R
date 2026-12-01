test_that("prepare_scheduled_doses + record_prepared_doses record doses", {
  study <- tm_make_study(animals = 4L)
  on.exit(unlink(study$path, recursive = TRUE))

  sched <- study$prepare_scheduled_doses(
    dates = "2026-10-22",
    lot_numbers = c(PBS = "PBSLOT", aTest = "ABLOT"),
    route = "IP",
    injection_volume_ul = 100
  )

  expect_true(nrow(sched) > 0L)

  study$record_prepared_doses(doses_to_record = sched, confirm = TRUE)

  doses <- study$doses()
  expect_true(nrow(doses) > 0L)
})
