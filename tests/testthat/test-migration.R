test_that("old per-experiment treatment_groups migrate to the central catalog", {
  study <- tm_make_study(animals = 2L)
  on.exit(unlink(study$path, recursive = TRUE))

  # Assign animal 1 to g1 so an assignment row must survive the migration.
  # (tm_make_study already assigned both animals; keep as-is.)

  con <- DBI::dbConnect(RSQLite::SQLite(), study$db_path)
  on.exit(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con), add = TRUE)

  # ---------------------------------------------------------------------
  # Rebuild treatment_groups in the OLD per-experiment shape and duplicate
  # group names across two experiments, with regimens and an assignment
  # pointing at the duplicate.
  # ---------------------------------------------------------------------
  DBI::dbExecute(con, "PRAGMA foreign_keys = OFF")

  DBI::dbExecute(
    con,
    paste(
      "CREATE TABLE treatment_groups_legacy (",
      "treatment_group_pk INTEGER PRIMARY KEY,",
      "experiment_id TEXT NOT NULL,",
      "group_name TEXT NOT NULL,",
      "description TEXT,",
      "notes TEXT,",
      "created_at_utc TEXT NOT NULL,",
      "updated_at_utc TEXT NOT NULL,",
      "UNIQUE (experiment_id, group_name),",
      "FOREIGN KEY (experiment_id) REFERENCES experiments(experiment_id)",
      ")"
    )
  )

  DBI::dbExecute(
    con,
    paste(
      "INSERT INTO treatment_groups_legacy",
      "SELECT treatment_group_pk, COALESCE(experiment_id, 'exp1'),",
      "group_name, description, notes, created_at_utc, updated_at_utc",
      "FROM treatment_groups"
    )
  )

  DBI::dbExecute(
    con,
    paste(
      "INSERT OR IGNORE INTO experiments",
      "(experiment_id, experiment_name, created_by_user_id,",
      "created_at_utc, updated_at_utc)",
      "SELECT 'exp9', 'exp9', created_by_user_id, created_at_utc, updated_at_utc",
      "FROM experiments WHERE experiment_id = 'exp1'"
    )
  )

  # Duplicate copy of g1 under exp9.
  DBI::dbExecute(
    con,
    paste(
      "INSERT INTO treatment_groups_legacy",
      "(experiment_id, group_name, description, created_at_utc, updated_at_utc)",
      "SELECT 'exp9', group_name, description, created_at_utc, updated_at_utc",
      "FROM treatment_groups WHERE group_name = 'g1'"
    )
  )

  dup_pk <- DBI::dbGetQuery(
    con,
    "SELECT treatment_group_pk FROM treatment_groups_legacy WHERE experiment_id = 'exp9'"
  )$treatment_group_pk[1]

  # Give the duplicate its own copy of the g1 regimen, then repoint one
  # assignment at the duplicate so the migration must repoint it back.
  DBI::dbExecute(
    con,
    paste(
      "INSERT INTO treatment_group_regimens",
      "(treatment_group_pk, treatment_pk, display_order, created_at_utc, updated_at_utc)",
      "SELECT ", dup_pk, ", treatment_pk, display_order, created_at_utc, updated_at_utc",
      "FROM treatment_group_regimens",
      "WHERE treatment_group_pk = (",
      "SELECT treatment_group_pk FROM treatment_groups WHERE group_name = 'g1')"
    )
  )

  DBI::dbExecute(
    con,
    paste(
      "UPDATE animal_treatment_assignments",
      "SET treatment_group_pk =", dup_pk,
      "WHERE assignment_pk = (SELECT MIN(assignment_pk) FROM animal_treatment_assignments)"
    )
  )

  DBI::dbExecute(con, "DROP TABLE treatment_groups")
  DBI::dbExecute(con, "ALTER TABLE treatment_groups_legacy RENAME TO treatment_groups")
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  DBI::dbDisconnect(con)

  # ---------------------------------------------------------------------
  # Reopening runs the migration.
  # ---------------------------------------------------------------------
  migrated <- open_tumor_project(study$path)

  groups <- migrated$treatment_groups()
  expect_equal(sum(groups$group_name == "g1"), 1L)

  con2 <- DBI::dbConnect(RSQLite::SQLite(), migrated$db_path)
  on.exit(DBI::dbDisconnect(con2), add = TRUE)

  # experiment_id is now nullable provenance, and group names are unique.
  cols <- DBI::dbGetQuery(con2, "PRAGMA table_info(treatment_groups)")
  expect_identical(as.logical(cols$notnull[cols$name == "experiment_id"]), FALSE)

  # No duplicate regimens, no dangling references.
  expect_equal(
    DBI::dbGetQuery(
      con2,
      paste(
        "SELECT COUNT(*) AS n FROM treatment_group_regimens AS r",
        "INNER JOIN treatment_group_regimens AS s",
        "ON r.treatment_group_pk = s.treatment_group_pk",
        "AND r.treatment_pk = s.treatment_pk AND r.regimen_pk > s.regimen_pk"
      )
    )$n,
    0L
  )
  expect_equal(nrow(DBI::dbGetQuery(con2, "PRAGMA foreign_key_check")), 0L)

  # All assignments still resolve to a group.
  resolved <- DBI::dbGetQuery(
    con2,
    paste(
      "SELECT COUNT(*) AS n FROM animal_treatment_assignments AS a",
      "LEFT JOIN treatment_groups AS g",
      "ON a.treatment_group_pk = g.treatment_group_pk WHERE g.treatment_group_pk IS NULL"
    )
  )$n
  expect_equal(resolved, 0L)
})
