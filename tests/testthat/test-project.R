test_that("create_tumor_project builds a usable project", {
  path <- tempfile("tmproj_")
  study <- create_tumor_project(path, "my study")
  on.exit(unlink(study$path, recursive = TRUE))

  info <- study$project_info()
  expect_equal(nrow(info), 1L)
  expect_equal(info$title, "my study")
  expect_true(file.exists(study$db_path))
})

test_that("create_tumor_project refuses to clobber without overwrite", {
  path <- tempfile("tmproj_")
  study <- create_tumor_project(path, "first")
  on.exit(unlink(study$path, recursive = TRUE))

  expect_error(create_tumor_project(path, "second"))

  again <- create_tumor_project(path, "second", overwrite = TRUE)
  expect_equal(again$project_info()$title, "second")
})

test_that("open_tumor_project reopens an existing study", {
  path <- tempfile("tmproj_")
  study <- create_tumor_project(path, "reopen me")
  on.exit(unlink(study$path, recursive = TRUE))

  reopened <- open_tumor_project(path)
  expect_equal(reopened$project_info()$title, "reopen me")

  empty <- tempfile("tmempty_")
  dir.create(empty)
  expect_error(open_tumor_project(empty))
})

test_that("set_model_setup round-trips and accepts NULL dates", {
  study <- tm_make_study(animals = 2L, tumors = FALSE, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  study$set_model_setup(
    cell_line = "YUMMER",
    species = "Mouse",
    experiment_start_date = NULL,
    inoculation_date = "2026-10-14"
  )

  setup <- study$model_setup()
  expect_equal(setup$cell_line, "YUMMER")
  expect_equal(setup$species, "Mouse")
  expect_true(is.na(setup$experiment_start_date) ||
                is.null(setup$experiment_start_date))
})

test_that("create_experiment accepts NULL dates", {
  study <- tm_make_study(animals = 1L, tumors = FALSE, groups = FALSE)
  on.exit(unlink(study$path, recursive = TRUE))

  expect_no_error(
    study$create_experiment(
      experiment_id = "exp_null_dates",
      experiment_name = "null dates",
      study_start_date = NULL,
      inoculation_date = NULL
    )
  )

  experiments <- study$list_experiments()
  expect_true("exp_null_dates" %in% experiments$experiment_id)
})
