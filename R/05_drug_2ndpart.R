# Active-experiment treatment groups and treatment-group regimen links.
#
# This file must load after 05_drug.R.
#
# It extends `.tm_drug_public_methods`; do not add a second public-methods
# object to the TumorModelProject R6 class.

.tm_group_pk <- function(
  con,
  treatment_group
) {
  treatment_group <- .tm_text(
    treatment_group,
    "treatment_group",
    required = TRUE
  )

  record <- .tm_one_row(
    con = con,
    query = paste(
      "SELECT treatment_group_pk",
      "FROM treatment_groups",
      "WHERE group_name = ?"
    ),
    params = list(treatment_group),
    description = paste0(
      "central treatment group `",
      treatment_group,
      "`"
    )
  )

  record$treatment_group_pk[[1L]]
}

.tm_regimen_row <- function(
  con,
  treatment_group,
  treatment_name
) {
  group_pk <- .tm_group_pk(
    con = con,
    treatment_group = treatment_group
  )

  treatment_pk <- .tm_treatment_pk(
    con = con,
    treatment_name = treatment_name
  )

  .tm_one_row(
    con = con,
    query = paste(
      "SELECT",
      "r.regimen_pk,",
      "r.treatment_group_pk,",
      "r.treatment_pk,",
      "r.display_order,",
      "r.schedule_description,",
      "r.start_day,",
      "r.end_day,",
      "r.notes",
      "FROM treatment_group_regimens AS r",
      "WHERE r.treatment_group_pk = ?",
      "AND r.treatment_pk = ?"
    ),
    params = list(group_pk, treatment_pk),
    description = paste0(
      "regimen for central treatment group `",
      treatment_group,
      "` and treatment `",
      treatment_name,
      "`"
    )
  )
}

.tm_drug_public_methods <- c(
  .tm_drug_public_methods,

  list(

    #' @description Return the Central Treatment Group Catalog
    #'
    #' Treatment groups are shared by all experiments in the study.
    #'
    #' @param user_id Accepted for backward compatibility; ignored.
    #'
    #' @return A data frame of treatment groups.
    treatment_groups = function(user_id = .tm_default_user_id()) {
      con <- private$connect()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      .tm_ensure_treatment_schema(con)

      DBI::dbGetQuery(
        con,
        paste(
          "SELECT",
          "treatment_group_pk,",
          "group_name,",
          "description,",
          "notes,",
          "created_at_utc,",
          "updated_at_utc",
          "FROM treatment_groups",
          "ORDER BY group_name"
        )
      )
    },

    #' @description Add a Treatment Group to the Central Catalog
    #'
    #' Treatment groups are shared by all experiments in the study. The
    #' current active experiment, when one is set, is recorded as
    #' provenance only.
    #'
    #' @param treatment_group Group name, for example `"g1"` or `"Vehicle"`.
    #'   Group names are unique across the whole study.
    #' @param description Optional descriptive label, for example `"PBS"`.
    #' @param notes Optional notes.
    #'
    #' @return Invisibly, the current TumorModelProject object.
    add_treatment_group = function(
      treatment_group,
      description = NULL,
      notes = NULL
    ) {
      treatment_group <- .tm_text(
        treatment_group,
        "treatment_group",
        required = TRUE
      )

      con <- private$connect()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      .tm_ensure_treatment_schema(con)

      now <- .tm_now_utc()

      # Provenance only: record which experiment created the group when one
      # is active, but never require an active experiment for catalog rows.
      provenance_experiment_id <- tryCatch(
        .tm_get_active_experiment_id(
          con = con,
          minimum_role = "viewer"
        ),
        error = function(e) NA_character_
      )

      tryCatch(
        {
          DBI::dbExecute(
            con,
            paste(
              "INSERT INTO treatment_groups (",
              "experiment_id,",
              "group_name,",
              "description,",
              "notes,",
              "created_at_utc,",
              "updated_at_utc",
              ") VALUES (?, ?, ?, ?, ?, ?)"
            ),
            params = list(
              provenance_experiment_id,
              treatment_group,
              .tm_text(description, "description"),
              .tm_text(notes, "notes"),
              now,
              now
            )
          )
        },
        error = function(e) {
          if (grepl(
            "UNIQUE constraint failed",
            conditionMessage(e),
            fixed = TRUE
          )) {
            stop(
              "A central treatment group named `",
              treatment_group,
              "` already exists.",
              call. = FALSE
            )
          }

          stop(e)
        }
      )

      private$touch_project()
      invisible(self)
    },


    #' @description Return Regimens for the Central Treatment Group Catalog
    #'
    #' @param treatment_group Optional treatment-group name.
    #' @param user_id Accepted for backward compatibility; ignored.
    #'
    #' @return A data frame of treatment group regimen records.
    treatment_group_regimens = function(
      treatment_group = NULL,
      user_id = .tm_default_user_id()
    ) {
      con <- private$connect()
      on.exit(DBI::dbDisconnect(con), add = TRUE)
    
      .tm_ensure_treatment_schema(con)
    
      query <- paste(
        "SELECT",
        "r.regimen_pk,",
        "tg.treatment_group_pk,",
        "tg.group_name AS treatment_group,",
        "tg.description AS treatment_group_description,",
        "t.treatment_pk,",
        "t.treatment_name,",
        "d.drug,",
        "d.drug_name,",
        "dp.company_name,",
        "dp.catalog_number,",
        "dp.product_name,",
        "t.treatment_dose,",
        "t.dose_unit,",
        "t.route,",
        "t.component_volume_ul,",
        "t.vehicle,",
        "t.final_injection_volume_ul,",
        "r.display_order,",
        "r.schedule_description,",
        "r.start_day,",
        "r.end_day,",
        "r.notes,",
        "r.created_at_utc,",
        "r.updated_at_utc",
        "FROM treatment_group_regimens AS r",
        "INNER JOIN treatment_groups AS tg",
        "ON tg.treatment_group_pk = r.treatment_group_pk",
        "INNER JOIN treatments AS t",
        "ON t.treatment_pk = r.treatment_pk",
        "INNER JOIN drug_products AS dp",
        "ON dp.drug_product_pk = t.drug_product_pk",
        "INNER JOIN drugs AS d",
        "ON d.drug_pk = dp.drug_pk"
      )
    
      if (!is.null(treatment_group)) {
        treatment_group <- .tm_text(
          treatment_group,
          "treatment_group",
          required = TRUE
        )
    
        query <- paste(
          query,
          "WHERE tg.group_name = ?"
        )
    
        query <- paste(
          query,
          "ORDER BY tg.group_name, r.display_order, t.treatment_name"
        )
    
        return(
          DBI::dbGetQuery(
            con,
            query,
            params = list(treatment_group)
          )
        )
      }
    
      query <- paste(
        query,
        "ORDER BY tg.group_name, r.display_order, t.treatment_name"
      )
    
      DBI::dbGetQuery(con, query)
    },
    #' @description Add a Reusable Treatment to a Central Treatment Group
    #'
    #' @param treatment_group Group name in the central catalog.
    #' @param treatment_name Existing global treatment definition.
    #' @param display_order Positive integer controlling display order.
    #' @param schedule_description Optional schedule text.
    #' @param start_day Optional study day at which the regimen begins.
    #' @param end_day Optional study day at which the regimen ends.
    #' @param notes Optional regimen notes.
    #' @param user_id Accepted for backward compatibility; ignored.
    #'
    #' @return Invisibly, the current TumorModelProject object.
    add_treatment_to_group = function(
      treatment_group,
      treatment_name,
      display_order = 1L,
      schedule_description = NULL,
      start_day = NULL,
      end_day = NULL,
      notes = NULL,
      user_id = .tm_default_user_id()
    ) {
      treatment_group <- .tm_text(
        treatment_group,
        "treatment_group",
        required = TRUE
      )

      treatment_name <- .tm_text(
        treatment_name,
        "treatment_name",
        required = TRUE
      )

      display_order <- .tm_optional_integer(
        display_order,
        "display_order"
      )

      if (is.na(display_order) || display_order < 1L) {
        stop(
          "`display_order` must be a positive integer.",
          call. = FALSE
        )
      }

      start_day <- .tm_optional_integer(
        start_day,
        "start_day"
      )

      end_day <- .tm_optional_integer(
        end_day,
        "end_day"
      )

      if (
        !is.na(start_day) &&
          !is.na(end_day) &&
          end_day < start_day
      ) {
        stop(
          "`end_day` cannot be before `start_day`.",
          call. = FALSE
        )
      }

      con <- private$connect()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      .tm_ensure_treatment_schema(con)

      group_pk <- .tm_group_pk(
        con = con,
        treatment_group = treatment_group
      )

      treatment_pk <- .tm_treatment_pk(
        con = con,
        treatment_name = treatment_name
      )

      now <- .tm_now_utc()

      tryCatch(
        {
          DBI::dbExecute(
            con,
            paste(
              "INSERT INTO treatment_group_regimens (",
              "treatment_group_pk,",
              "treatment_pk,",
              "display_order,",
              "schedule_description,",
              "start_day,",
              "end_day,",
              "notes,",
              "created_at_utc,",
              "updated_at_utc",
              ") VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
            ),
            params = list(
              group_pk,
              treatment_pk,
              display_order,
              .tm_text(
                schedule_description,
                "schedule_description"
              ),
              start_day,
              end_day,
              .tm_text(notes, "notes"),
              now,
              now
            )
          )
        },
        error = function(e) {
          if (grepl(
            "UNIQUE constraint failed",
            conditionMessage(e),
            fixed = TRUE
          )) {
            stop(
              "Treatment `",
              treatment_name,
              "` is already assigned to treatment group `",
              treatment_group,
              "` in the central catalog.",
              call. = FALSE
            )
          }

          stop(e)
        }
      )

      private$touch_project()

      invisible(self)
    },


    #' @description Remove a Treatment from a Central Treatment Group
    remove_treatment_from_group = function(
      treatment_group,
      treatment_name,
      user_id = .tm_default_user_id()
    ) {
      con <- private$connect()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      .tm_ensure_treatment_schema(con)

      group_pk <- .tm_group_pk(
        con = con,
        treatment_group = treatment_group
      )
        
      treatment_pk <- .tm_treatment_pk(
        con = con,
        treatment_name = treatment_name
      )

      rows_deleted <- DBI::dbExecute(
        con,
        paste(
          "DELETE FROM treatment_group_regimens",
          "WHERE treatment_group_pk = ?",
          "AND treatment_pk = ?"
        ),
        params = list(
          group_pk,
          treatment_pk
        )
      )

      if (rows_deleted != 1L) {
        stop(
          "Treatment `",
          treatment_name,
          "` is not assigned to treatment group `",
          treatment_group,
          "` in the central catalog.",
          call. = FALSE
        )
      }

      private$touch_project()

      invisible(self)
    },


    #' @description Update a Central Treatment Group Regimen
    update_treatment_group_regimen = function(
      treatment_group,
      treatment_name,
      display_order = NULL,
      schedule_description = NULL,
      start_day = NULL,
      end_day = NULL,
      notes = NULL,
      user_id = .tm_default_user_id()
    ) {
      con <- private$connect()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      .tm_ensure_treatment_schema(con)

      regimen <- .tm_regimen_row(
        con = con,
        treatment_group = treatment_group,
        treatment_name = treatment_name
      )

      set_clauses <- character(0)
      params <- list()

      if (!is.null(display_order)) {
        display_order <- .tm_optional_integer(
          display_order,
          "display_order"
        )

        if (is.na(display_order) || display_order < 1L) {
          stop(
            "`display_order` must be a positive integer.",
            call. = FALSE
          )
        }

        set_clauses <- c(
          set_clauses,
          "display_order = ?"
        )

        params <- c(
          params,
          list(display_order)
        )
      }

      if (!is.null(schedule_description)) {
        set_clauses <- c(
          set_clauses,
          "schedule_description = ?"
        )

        params <- c(
          params,
          list(
            .tm_text(
              schedule_description,
              "schedule_description"
            )
          )
        )
      }

      if (!is.null(start_day)) {
        set_clauses <- c(
          set_clauses,
          "start_day = ?"
        )

        params <- c(
          params,
          list(
            .tm_optional_integer(
              start_day,
              "start_day"
            )
          )
        )
      }

      if (!is.null(end_day)) {
        set_clauses <- c(
          set_clauses,
          "end_day = ?"
        )

        params <- c(
          params,
          list(
            .tm_optional_integer(
              end_day,
              "end_day"
            )
          )
        )
      }

      if (!is.null(notes)) {
        set_clauses <- c(
          set_clauses,
          "notes = ?"
        )

        params <- c(
          params,
          list(.tm_text(notes, "notes"))
        )
      }

      if (length(set_clauses) == 0L) {
        stop(
          "Provide at least one regimen field to update.",
          call. = FALSE
        )
      }

      updated_start_day <- if (is.null(start_day)) {
        regimen$start_day[[1L]]
      } else {
        .tm_optional_integer(start_day, "start_day")
      }

      updated_end_day <- if (is.null(end_day)) {
        regimen$end_day[[1L]]
      } else {
        .tm_optional_integer(end_day, "end_day")
      }

      if (
        !is.na(updated_start_day) &&
          !is.na(updated_end_day) &&
          updated_end_day < updated_start_day
      ) {
        stop(
          "`end_day` cannot be before `start_day`.",
          call. = FALSE
        )
      }

      set_clauses <- c(
        set_clauses,
        "updated_at_utc = ?"
      )

      params <- c(
        params,
        list(
          .tm_now_utc(),
          regimen$regimen_pk[[1L]]
        )
      )

      DBI::dbExecute(
        con,
        paste(
          "UPDATE treatment_group_regimens",
          "SET",
          paste(set_clauses, collapse = ", "),
          "WHERE regimen_pk = ?"
        ),
        params = params
      )

      private$touch_project()

      invisible(self)
    },

    prepare_treatment_dose_table = function(
        tx_batch,
        administration_date,
        notes = NA_character_
      ) {
        # ------------------------------------------------------------
        # Validate inputs
        # ------------------------------------------------------------
      
        if (!is.data.frame(tx_batch)) {
          stop("`tx_batch` must be a data frame.", call. = FALSE)
        }
      
        required_columns <- c("animal_id", "group")
      
        missing_columns <- setdiff(required_columns, colnames(tx_batch))
      
        if (length(missing_columns) > 0L) {
          stop(
            "`tx_batch` is missing required column(s): ",
            paste(missing_columns, collapse = ", "),
            ".",
            call. = FALSE
          )
        }
      
        administration_date <- .tm_treatment_date(
          administration_date,
          "administration_date"
        )
      
        # ------------------------------------------------------------
        # Keep one assignment row per animal and treatment group.
        #
        # tx_batch1 may have multiple tumor/measurement rows per animal.
        # Those must not create duplicate planned dose records.
        # ------------------------------------------------------------
      
        batch_assignments <- unique(
          data.frame(
            animal_id = as.character(tx_batch$animal_id),
            treatment_group = trimws(as.character(tx_batch$group)),
            stringsAsFactors = FALSE
          )
        )
      
        batch_assignments <- batch_assignments[
          !is.na(batch_assignments$animal_id) &
            batch_assignments$animal_id != "" &
            !is.na(batch_assignments$treatment_group) &
            batch_assignments$treatment_group != "",
          ,
          drop = FALSE
        ]
      
        if (nrow(batch_assignments) == 0L) {
          stop(
            "No usable `animal_id` and `group` values were found in `tx_batch`.",
            call. = FALSE
          )
        }
      
        # ------------------------------------------------------------
        # Retrieve all central regimen components.
        # ------------------------------------------------------------
      
        central_regimens <- self$treatment_group_regimens()
      
        if (nrow(central_regimens) == 0L) {
          stop(
            "No central treatment-group regimens are defined.",
            call. = FALSE
          )
        }
      
        # Keep only groups represented in this treatment batch.
        central_regimens <- central_regimens[
          central_regimens$treatment_group %in%
            batch_assignments$treatment_group,
          ,
          drop = FALSE
        ]
      
        # Identify batch groups that do not have a central regimen.
        groups_without_regimen <- setdiff(
          unique(batch_assignments$treatment_group),
          unique(central_regimens$treatment_group)
        )
      
        if (length(groups_without_regimen) > 0L) {
          stop(
            "No central regimen is defined for treatment group(s): ",
            paste(groups_without_regimen, collapse = ", "),
            ".",
            call. = FALSE
          )
        }
      
        # ------------------------------------------------------------
        # Join animals/groups to their regimen components.
        # A combination treatment group creates one row per component.
        # ------------------------------------------------------------
      
        dose_table <- merge(
          batch_assignments,
          central_regimens,
          by = "treatment_group",
          all.x = TRUE,
          sort = FALSE
        )
      
        # ------------------------------------------------------------
        # Retrieve lots and join the lot information by product.
        # ------------------------------------------------------------
      
        drug_lots <- self$drug_lots()
      
        lot_lookup <- unique(
          drug_lots[
            ,
            c(
              "drug_lot_pk",
              "drug",
              "company_name",
              "catalog_number",
              "lot_number",
              "expiration_date",
              "storage_location"
            )
          ]
        )
      
        dose_table <- merge(
          dose_table,
          lot_lookup,
          by = c("drug", "company_name", "catalog_number"),
          all.x = TRUE,
          sort = FALSE
        )
      
        # ------------------------------------------------------------
        # Make the exact arguments required by record_dose().
        # Also retain useful review/audit columns.
        # ------------------------------------------------------------
      
        dose_table$administration_date <- administration_date
        dose_table$dose <- dose_table$treatment_dose
        dose_table$volume_ul <- dose_table$component_volume_ul
        dose_table$notes <- notes
      
        # Count lots available for every animal/regimen component.
        lot_key <- paste(
          dose_table$animal_id,
          dose_table$regimen_pk,
          sep = "__"
        )
      
        dose_table$matching_lot_count <- as.integer(
          ave(
            dose_table$lot_number,
            lot_key,
            FUN = function(x) {
              sum(!is.na(x) & x != "")
            }
          )
        )
      
        dose_table$lot_check <- ifelse(
          dose_table$matching_lot_count == 0L,
          "MISSING LOT",
          ifelse(
            dose_table$matching_lot_count == 1L,
            "OK",
            "MULTIPLE LOTS: SELECT THE LOT ACTUALLY USED"
          )
        )
      
        # Order in administration/regimen order.
        dose_table <- dose_table[
          order(
            dose_table$animal_id,
            dose_table$treatment_group,
            dose_table$display_order,
            dose_table$treatment_name,
            dose_table$lot_number,
            na.last = TRUE
          ),
          ,
          drop = FALSE
        ]
      
        rownames(dose_table) <- NULL
      
        # Put the exact record_dose() fields first.
        record_dose_columns <- c(
          "animal_id",
          "treatment_group",
          "drug",
          "company_name",
          "catalog_number",
          "lot_number",
          "administration_date",
          "dose",
          "dose_unit",
          "route",
          "volume_ul",
          "notes"
        )
      
        other_columns <- setdiff(
          colnames(dose_table),
          record_dose_columns
        )
      
        dose_table <- dose_table[
          ,
          c(record_dose_columns, other_columns),
          drop = FALSE
        ]
      
        dose_table
      }
  )
)