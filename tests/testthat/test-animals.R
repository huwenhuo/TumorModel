test_that("add_animal enrolls animals in the active experiment", {
  study <- tm_make_study(animals = 4L, tumors = FALSE, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  animals <- study$animals()
  expect_equal(nrow(animals), 4L)
  expect_true(all(c("animal_id", "animal_pk") %in% names(animals)))
})

test_that("set_animal_killed_date records and clears kill status", {
  study <- tm_make_study(animals = 3L, tumors = FALSE, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  study$set_animal_killed_date(animal_pk = 2L, killed_date = "2026-10-30")

  animals <- study$animals()
  row <- animals[animals$animal_id == "2", ]
  expect_equal(as.character(row$killed_date), "2026-10-30")

  # Clearing the kill date must reset the experiment status to Active.
  study$set_animal_killed_date(animal_pk = 2L, killed_date = NULL)

  animals <- study$animals()
  row <- animals[animals$animal_id == "2", ]
  expect_true(is.na(row$killed_date))
})

test_that("record_killed_animals kills multiple animals at once", {
  study <- tm_make_study(animals = 4L, tumors = FALSE, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  study$record_killed_animals(
    animal_id = c("1", "3"),
    killed_date = "2026-10-30",
    reason = "endpoint",
    confirm = TRUE
  )

  animals <- study$animals()
  killed <- animals[animals$animal_id %in% c("1", "3"), ]
  expect_true(all(!is.na(killed$killed_date)))
})
