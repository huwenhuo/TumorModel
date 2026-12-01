# Shared fixtures for TumorModel tests.

# Create a throwaway study project with an active experiment.
#
# animals:      number of animals to enroll (IDs "1".."n").
# tumors:       add one subcutaneous tumor per animal.
# groups:       create the central catalog (drugs, products, lots,
#               treatments) plus two treatment groups "g1" (control) and
#               "g2" (treated), with group descriptions "control" and
#               "treated".
# assignments:  assign the first half of the animals to g1 and the second
#               half to g2.
tm_make_study <- function(
  animals = 8L,
  tumors = TRUE,
  groups = TRUE,
  assignments = TRUE
) {
  study <- create_tumor_project(tempfile("tmstudy_"), "test study")

  study$set_model_setup(
    cell_line = "TESTLINE",
    inoculation_date = "2026-10-14"
  )

  study$create_experiment(
    experiment_id = "exp1",
    experiment_name = "exp1",
    study_start_date = as.Date("2026-10-14"),
    inoculation_date = as.Date("2026-10-14")
  )
  study$set_active_experiment("exp1")

  for (i in seq_len(animals)) {
    study$add_animal(animal_id = as.character(i), sex = "M")
  }

  if (isTRUE(tumors)) {
    for (pk in seq_len(animals)) {
      study$add_tumor(
        animal_pk = pk,
        tumor_label = "RF",
        site = "Right flank"
      )
    }
  }

  if (isTRUE(groups)) {
    tm_make_catalog(study)
  }

  if (isTRUE(assignments) && isTRUE(groups)) {
    half <- animals %/% 2

    for (i in seq_len(half)) {
      study$assign_animal_to_treatment_group(
        animal_id = as.character(i),
        treatment_group = "g1",
        treatment_start_date = "2026-10-19"
      )
    }

    for (i in (half + 1):animals) {
      study$assign_animal_to_treatment_group(
        animal_id = as.character(i),
        treatment_group = "g2",
        treatment_start_date = "2026-10-19"
      )
    }
  }

  study
}

# Central catalog: two drugs with product+lot and one treatment each,
# grouped into g1 ("control") and g2 ("treated").
tm_make_catalog <- function(study) {
  study$add_drug("PBS", drug_type = "PBS")
  study$add_drug("aTest", formal_name = "anti-Test", drug_type = "antibody")

  study$add_drug_product(
    drug = "PBS",
    company_name = "Sigma",
    catalog_number = "PBS-1"
  )
  study$add_drug_lot(
    drug = "PBS",
    company_name = "Sigma",
    catalog_number = "PBS-1",
    lot_number = "PBSLOT"
  )

  study$add_drug_product(
    drug = "aTest",
    company_name = "BioXCell",
    catalog_number = "BE0000"
  )
  study$add_drug_lot(
    drug = "aTest",
    company_name = "BioXCell",
    catalog_number = "BE0000",
    lot_number = "ABLOT"
  )

  study$add_treatment(
    treatment_name = "PBS_IP",
    drug = "PBS",
    company_name = "Sigma",
    catalog_number = "PBS-1",
    treatment_dose = 100,
    dose_unit = "ul",
    route = "IP"
  )
  study$add_treatment(
    treatment_name = "aTest_IP",
    drug = "aTest",
    company_name = "BioXCell",
    catalog_number = "BE0000",
    treatment_dose = 100,
    dose_unit = "ug",
    route = "IP"
  )

  study$add_treatment_group("g1", description = "control")
  study$add_treatment_group("g2", description = "treated")
  study$add_treatment_to_group("g1", "PBS_IP")
  study$add_treatment_to_group("g2", "aTest_IP")

  invisible(study)
}

# Add measurements for every tumor on the given study days. Volumes grow
# faster for animals in the first half (the g1/control animals).
tm_add_measurements <- function(study, days = c(3, 6, 10, 13), animals = 8L) {
  for (day in days) {
    for (pk in seq_len(animals)) {
      fast <- pk <= animals %/% 2
      length_mm <- if (fast) 3 + pk * day * 0.4 else 3 + day * 0.1

      study$add_tumor_measurement(
        tumor_pk = pk,
        measurement_date = as.Date("2026-10-14") + day,
        length_mm = length_mm,
        width_mm = 3
      )
    }
  }

  invisible(study)
}
