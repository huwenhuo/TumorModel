test_that("assignments are scoped to the experiment the animal is in", {
  study <- tm_make_study(animals = 4L)
  on.exit(unlink(study$path, recursive = TRUE))

  expect_equal(nrow(study$treatment_assignments()), 4L)

  # A second experiment with its own animals must not see exp1 assignments,
  # even though the treatment groups themselves are shared.
  study$create_experiment(
    experiment_id = "exp2",
    experiment_name = "exp2",
    study_start_date = as.Date("2026-12-01"),
    inoculation_date = as.Date("2026-12-01")
  )
  study$set_active_experiment("exp2")
  study$add_animal(animal_id = "exp2_a", sex = "F")
  study$assign_animal_to_treatment_group(
    animal_id = "exp2_a",
    treatment_group = "g2",
    treatment_start_date = "2026-12-05"
  )

  assignments <- study$treatment_assignments()
  expect_setequal(as.character(assignments$animal_id), "exp2_a")
})

test_that("treatment group regimens list catalog entries", {
  study <- tm_make_study(animals = 1L)
  on.exit(unlink(study$path, recursive = TRUE))

  regimens <- study$treatment_group_regimens(treatment_group = "g1")
  expect_true(nrow(regimens) >= 1L)
  expect_true("PBS_IP" %in% regimens$treatment_name)
})
