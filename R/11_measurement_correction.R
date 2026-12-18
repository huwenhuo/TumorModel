# =========================================================================
# MEASUREMENT CORRECTIONS
# =========================================================================
#
# Ported from the frozen correction tool
#   tumorModel/il4_yummer_nov19/code_r/update_database_2026dec18.R
# (frozen 2026-12-18; its filename date records the backup the writes were
# based on - keep that convention for the standalone scripts).
#
# Fixes transcription errors in tumor_measurements: one block per animal,
# each corrected date gives c(length = ..., width = ...); a 0 means "keep the
# stored value". volume_mm3 is ALWAYS recomputed from the final L/W with the
# package formula max(L,W) * min(L,W)^2 / 2. Idempotent: re-running writes
# the same values. Dry run by default - nothing is written unless
# confirm_write = TRUE, mirroring the day-script protocol.

# --- internal helpers --------------------------------------------------------

# Normalize the corrections list into one row per (animal, date):
#   animal_id, measurement_date, new_length_mm, new_width_mm
# Accepts the script's block format:
#   list(list(animal = "803", fixes = list(
#          "2026-12-03" = c(length = 0, width = 10.41))), ...)
.tm_correction_table <- function(corrections) {
  if (!is.list(corrections) || !length(corrections)) {
    stop("`corrections` must be a non-empty list of animal blocks.",
         call. = FALSE)
  }

  rows <- lapply(corrections, function(blk) {
    if (
      !is.list(blk) || is.null(blk$animal) || !is.list(blk$fixes) ||
        !length(blk$fixes) || is.null(names(blk$fixes))
    ) {
      stop(
        "Each correction block must be list(animal = \"id\", fixes = ",
        "list(\"YYYY-MM-DD\" = c(length = x, width = y))).",
        call. = FALSE
      )
    }
    lapply(names(blk$fixes), function(dte) {
      fix <- blk$fixes[[dte]]
      if (
        !is.numeric(fix) || !all(c("length", "width") %in% names(fix)) ||
        any(is.na(fix[c("length", "width")])) ||
        any(fix[c("length", "width")] < 0)
      ) {
        stop(
          "Correction ", blk$animal, " ", dte,
          " must be c(length = >=0, width = >=0); 0 keeps the stored value.",
          call. = FALSE
        )
      }
      data.frame(
        animal_id = as.character(blk$animal),
        measurement_date = dte,
        new_length_mm = as.numeric(fix[["length"]]),
        new_width_mm = as.numeric(fix[["width"]]),
        stringsAsFactors = FALSE
      )
    })
  })

  out <- do.call(rbind, unlist(rows, recursive = FALSE))
  if (anyDuplicated(paste(out$animal_id, out$measurement_date))) {
    stop("Duplicate (animal_id, measurement_date) in corrections.",
         call. = FALSE)
  }
  if (any(out$new_length_mm == 0 & out$new_width_mm == 0)) {
    stop("A correction sets both length and width to 0 (nothing to change).",
         call. = FALSE)
  }
  out
}

# =========================================================================
# PUBLIC R6 METHODS
# =========================================================================

.tm_correction_public_methods <- list(

  #' @description Correct Tumor Measurement Transcription Errors
  #'
  #' Fixes length/width transcription errors in the active experiment and
  #' recomputes `volume_mm3` from the corrected values with the package
  #' formula `max(L,W) * min(L,W)^2 / 2`. A length or width of 0 keeps the
  #' stored value. Dry run by default: prints the L | W | V before -> after
  #' table without writing unless `confirm_write = TRUE`. Idempotent.
  #' Take a fresh database backup first (the standalone-script convention:
  #' the backup taken before the writes is the rollback point).
  #'
  #' @param corrections List of animal blocks, one per animal:
  #'   `list(animal = "803", fixes = list("2026-12-03" = c(length = 0,
  #'   width = 10.41)))`. Each date must match exactly one measurement row
  #'   of one mouse in the active experiment.
  #' @param confirm_write Logical; if `FALSE` (default) only prints the
  #'   planned changes. If `TRUE`, executes the UPDATEs.
  #' @param user_id Optional user id for the permission check.
  #'
  #' @return Invisibly, a data frame of the planned (and, when confirmed,
  #'   written) changes: `animal_id`, `measurement_date`, `measurement_pk`,
  #'   `length_old`, `length_new`, `width_old`, `width_new`, `volume_old`,
  #'   `volume_new`.
  #'
  #' @examples
  #' \dontrun{
  #' plan <- study$correct_tumor_measurements(list(
  #'   list(animal = "803", fixes = list(
  #'     "2026-12-03" = c(length = 0, width = 10.41),
  #'     "2026-12-06" = c(length = 0, width = 12.55)
  #'   ))
  #' ))
  #' # check the printed table, then:
  #' study$correct_tumor_measurements(corrections, confirm_write = TRUE)
  #' }
  correct_tumor_measurements = function(
    corrections,
    confirm_write = FALSE,
    user_id = .tm_default_user_id()
  ) {
    confirm_write <- .tm_spider_validate_logical(confirm_write, "confirm_write")
    table_in <- .tm_correction_table(corrections)

    con <- private$connect()
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    experiment_id <- .tm_get_active_experiment_id(
      con = con,
      user_id = user_id,
      minimum_role = "editor"
    )

    changes <- lapply(seq_len(nrow(table_in)), function(i) {
      existing <- DBI::dbGetQuery(con, paste0(
        "SELECT m.measurement_pk AS pk, m.length_mm AS L, m.width_mm AS W, ",
        "       m.volume_mm3 AS V ",
        "FROM tumor_measurements AS m ",
        "INNER JOIN tumors AS t ON t.tumor_pk = m.tumor_pk ",
        "INNER JOIN animals AS a ON a.animal_pk = t.animal_pk ",
        "INNER JOIN experiment_animals AS ea ",
        "  ON ea.animal_pk = t.animal_pk ",
        "  AND ea.experiment_id = t.experiment_id ",
        "WHERE ea.experiment_id = ? AND a.animal_id = ? ",
        "  AND m.measurement_date = ?"
      ), params = list(
        experiment_id,
        table_in$animal_id[i],
        table_in$measurement_date[i]
      ))

      if (nrow(existing) != 1L) {
        stop(
          "Correction ", table_in$animal_id[i], " ",
          table_in$measurement_date[i],
          ": expected exactly one measurement row, found ", nrow(existing),
          ".",
          call. = FALSE
        )
      }

      new_length <- if (table_in$new_length_mm[i] > 0) {
        table_in$new_length_mm[i]
      } else {
        existing$L
      }
      new_width <- if (table_in$new_width_mm[i] > 0) {
        table_in$new_width_mm[i]
      } else {
        existing$W
      }
      new_volume <- max(new_length, new_width) *
        min(new_length, new_width)^2 / 2

      change <- data.frame(
        animal_id = table_in$animal_id[i],
        measurement_date = table_in$measurement_date[i],
        measurement_pk = existing$pk,
        length_old = existing$L,
        length_new = new_length,
        width_old = existing$W,
        width_new = new_width,
        volume_old = existing$V,
        volume_new = new_volume,
        stringsAsFactors = FALSE
      )

      cat(sprintf(
        "%s %s (pk %d): L %.2f -> %.2f | W %.2f -> %.2f | V %.4f -> %.4f\n",
        change$animal_id, change$measurement_date, change$measurement_pk,
        change$length_old, change$length_new,
        change$width_old, change$width_new,
        change$volume_old, change$volume_new
      ))

      if (isTRUE(confirm_write)) {
        DBI::dbExecute(con, paste0(
          "UPDATE tumor_measurements ",
          "SET length_mm = ?, width_mm = ?, volume_mm3 = ?, ",
          "    updated_at_utc = strftime('%Y-%m-%d %H:%M:%S UTC','now') ",
          "WHERE measurement_pk = ?"
        ), params = list(
          new_length, new_width, new_volume, existing$pk
        ))
      }

      change
    })

    out <- do.call(rbind, changes)
    cat("confirm_write =", confirm_write,
        if (!confirm_write) " (DRY RUN - no rows written)" else " (WRITTEN)",
        "\n")
    invisible(out)
  }
)
