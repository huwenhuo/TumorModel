# =========================================================================
# ALIGNED TUMOR-GROWTH FIGURE FAMILY
# =========================================================================
#
# Ported from the frozen analysis script
#   tumorModel/il4_yummer_nov19/code_r/analysis_spiderplot_aligned.R
# (frozen 2026-12-18, read-only, sha256 recorded in that repo's
# LAB_NOTEBOOK.md). The script stays the audited record for TM-2026-002;
# these methods are the reusable version for any experiment.
#
# METHOD (conventions the user specified Dec 15-18 2026 - do NOT silently
# change; ask first):
#  * Day 0 = `study_start_date` (the TRUE inoculation date, which may differ
#    from what the database recorded).
#  * Synthetic (`zero_day`, 0 mm3) start point for every mouse; not in the DB.
#  * FIXED ALTERNATING GRID: the k-th plotted reading of every mouse lands on
#    g_k = first_dose_day, +3, +4, +3, +4, ... (10, 13, 17, 20, 24, 27, 31, ...
#    for first_dose_day = 10). Doses 1-5 -> 10/13/17/20/24 and follow-up
#    readings after the last injection CONTINUE the grid (6th -> 27, 7th -> 31)
#    so every point sits on a common column and a single terminal reading
#    cannot invent a phantom median spike.
#  * Each dose day uses the same-day measurement, else the NEAREST unused one,
#    plotted at that dose's grid day.
#  * LOCF: a mouse whose curve ends before its arm's furthest real grid day
#    carries its last volume forward on grid days. Applies to ANY early-ending
#    mouse, alive OR culled.
#  * Spider = segments only, no dots. Median = median of `volume_mm3_plotted`
#    per arm x grid day, computed from the exported data (LOCF included).
#  * Growth-rate fit = 2-parameter exponential V = V0 * exp(k * (day -
#    first_dose_day)), fit by least squares of log(volume) on
#    (day - first_dose_day), using ONLY the first `n_fit_doses` injection time
#    points: the LOCF tail is biased LOW (a mouse culled for passing the
#    endpoint cap is carried forward at its last, smaller volume), so the
#    growth rate must come from the early phase.
#
# GOTCHAS (these caused real bugs - keep them):
#  * `for (v in date_vec)` and `tapply` on Dates STRIP the Date class (they
#    give the numeric epoch). Iterate with seq_along + [ ], and keep the
#    first-dose vector numeric on purpose.
#  * Kill status is `experiment_animals.status` / `removal_date`
#    (per-experiment), NOT `animals.status`, which stays "Active"; only
#    `animals.killed_date` is set. LOCF therefore applies to a LARGER set than
#    the culled set, which is intended.

# --- internal helpers --------------------------------------------------------

# The fixed alternating grid: named numeric (names = measurement slot "1".."n").
.tm_aligned_grid <- function(first_dose_day = 10, zero_day = 6, n_slots = 12L) {
  first_dose_day <- .tm_aligned_validate_day(first_dose_day, "first_dose_day")
  zero_day <- .tm_aligned_validate_day(zero_day, "zero_day")
  n_slots <- as.integer(n_slots)
  if (is.na(n_slots) || n_slots < 2L) {
    stop("`n_slots` must be an integer >= 2.", call. = FALSE)
  }
  if (zero_day >= first_dose_day) {
    stop("`zero_day` must be earlier than `first_dose_day`.", call. = FALSE)
  }

  grid <- c(
    first_dose_day,
    first_dose_day + cumsum(rep(c(3, 4), ceiling(n_slots)))
  )[seq_len(n_slots)]
  names(grid) <- as.character(seq_len(n_slots))

  list(grid = grid, days = c(zero_day, grid))
}

.tm_aligned_validate_day <- function(value, name) {
  value <- suppressWarnings(as.numeric(value))
  if (length(value) != 1L || is.na(value) || value < 0) {
    stop("`", name, "` must be a single non-negative number.", call. = FALSE)
  }
  value
}

# Dose dates per mouse (one row per dose administration).
.tm_aligned_dose_dates <- function(project) {
  doses <- as.data.frame(project$doses(), stringsAsFactors = FALSE)

  if (nrow(doses) == 0L || !"administration_date" %in% names(doses)) {
    return(data.frame(
      animal_id = character(0),
      adate = as.Date(character(0)),
      stringsAsFactors = FALSE
    ))
  }

  data.frame(
    animal_id = as.character(doses$animal_id),
    adate = as.Date(doses$administration_date),
    stringsAsFactors = FALSE
  )
}

# Raw calipers per (mouse, date). One measurement per mouse per date makes this
# lookup unambiguous; the guard says so loudly if a study has several tumors.
.tm_aligned_calipers <- function(project) {
  measurements <- as.data.frame(
    project$tumor_measurements(),
    stringsAsFactors = FALSE
  )

  if (nrow(measurements) == 0L) {
    return(data.frame(
      animal_id = character(0),
      mdate = as.character(character(0)),
      length_mm = numeric(0),
      width_mm = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  calipers <- data.frame(
    animal_id = as.character(measurements$animal_id),
    mdate = format(as.Date(measurements$measurement_date), "%Y-%m-%d"),
    length_mm = as.numeric(measurements$length_mm),
    width_mm = as.numeric(measurements$width_mm),
    stringsAsFactors = FALSE
  )

  if (anyDuplicated(paste(calipers$animal_id, calipers$mdate))) {
    stop(
      "Aligned plots assume ONE measurement per mouse per date; this study ",
      "has multiple tumors per mouse. Aggregate before plotting.",
      call. = FALSE
    )
  }

  calipers
}

# Assign each mouse's measurements to grid slots: dose 1..n get the same-day
# reading, else the nearest unused one; unclaimed readings AFTER the last dose
# continue the grid. Returns the plotted real rows with `rel_day`,
# `point_type`, `dose_number`, `injection_date`, `length_mm`, `width_mm`, and a
# `first_dose` attribute (named numeric epoch, see GOTCHAS).
.tm_aligned_slot_rows <- function(data, dose_dates, calipers, grid) {
  data <- data[order(data$animal_id, data$measurement_date), ]
  dose_dates <- dose_dates[dose_dates$animal_id %in% data$animal_id, ]

  # Named numeric-epoch vector on purpose: tapply on Dates returns a plain
  # numeric array.
  first_dose <- tapply(
    as.numeric(dose_dates$adate),
    dose_dates$animal_id,
    min
  )

  rows <- list()

  for (mouse_doses in split(dose_dates, dose_dates$animal_id)) {
    mouse <- mouse_doses$animal_id[1]
    mm <- sort(unique(data$measurement_date[data$animal_id == mouse]))
    if (!length(mm)) next

    claimed <- rep(FALSE, length(mm))
    ddates <- sort(unique(mouse_doses$adate))
    assigned <- list()

    # Pass 1: exact same-day readings, claimed first.
    for (k in seq_along(ddates)) {
      dd <- ddates[k]
      i <- which(mm == dd & !claimed)
      if (length(i)) {
        claimed[i[1]] <- TRUE
        assigned[[format(dd, "%Y-%m-%d")]] <-
          list(meas = mm[i[1]], inj = dd, k = k)
      }
    }

    # Pass 2: nearest unused reading for the doses left over.
    for (k in seq_along(ddates)) {
      dd <- ddates[k]
      key <- format(dd, "%Y-%m-%d")
      if (!is.null(assigned[[key]])) next
      avail <- which(!claimed)
      if (!length(avail)) next
      i <- avail[which.min(abs(
        as.numeric(mm[avail]) - as.numeric(dd)
      ))]
      claimed[i] <- TRUE
      assigned[[key]] <- list(meas = mm[i], inj = dd, k = k)
    }

    for (a in assigned) {
      row <- data[
        data$animal_id == mouse & data$measurement_date == a$meas,
        ,
        drop = FALSE
      ][1, ]
      row$injection_date <- a$inj
      row$dose_number <- a$k
      row$point_type <- "injection_day"
      row$rel_day <- grid$grid[[as.character(a$k)]]
      rows[[length(rows) + 1L]] <- row
    }

    # Unclaimed readings after the last dose continue the grid.
    n_doses <- length(ddates)
    j <- 0L
    for (k in seq_along(mm)) {
      if (claimed[k] || mm[k] <= ddates[length(ddates)]) next
      j <- j + 1L
      slot <- n_doses + j
      if (slot > length(grid$grid)) {
        stop(
          "Mouse ", mouse, " needs grid slot ", slot, " but the grid has ",
          length(grid$grid), " slots; raise `n_grid_slots`.",
          call. = FALSE
        )
      }
      row <- data[
        data$animal_id == mouse & data$measurement_date == mm[k],
        ,
        drop = FALSE
      ][1, ]
      row$injection_date <- as.Date(NA)
      row$dose_number <- NA_integer_
      row$point_type <- "post_injection"
      row$rel_day <- grid$grid[[as.character(slot)]]
      rows[[length(rows) + 1L]] <- row
    }
  }

  if (!length(rows)) {
    stop(
      "No dose-linked measurements found. Are doses recorded for the active ",
      "experiment, and are `study_start_date` / `first_dose_day` sensible?",
      call. = FALSE
    )
  }

  out <- do.call(rbind, rows)
  if (anyDuplicated(paste(out$animal_id, out$rel_day))) {
    stop("Aligned slots collided (two readings on one mouse x grid day).",
         call. = FALSE)
  }

  cal_index <- match(
    paste(out$animal_id, format(out$measurement_date, "%Y-%m-%d")),
    paste(calipers$animal_id, calipers$mdate)
  )
  out$length_mm <- calipers$length_mm[cal_index]
  out$width_mm <- calipers$width_mm[cal_index]
  if (any(is.na(out$length_mm))) {
    stop("A plotted reading has no caliper measurement.", call. = FALSE)
  }

  attr(out, "first_dose") <- first_dose
  out
}

# LOCF rows: each mouse's last plotted volume carried forward on grid days up
# to its arm's furthest real grid day.
.tm_aligned_locf_rows <- function(slots, grid) {
  last <- slots[order(slots$plot_series, slots$rel_day), ]
  last <- last[!duplicated(last$plot_series, fromLast = TRUE), ]

  arm_max <- tapply(last$rel_day, last$treatment, max)

  do.call(rbind, lapply(
    split(last, last$plot_series),
    function(s) {
      amax <- arm_max[[as.character(s$treatment[1])]]
      fill <- grid$days[grid$days > s$rel_day & grid$days <= amax]
      if (!length(fill)) return(NULL)
      data.frame(
        animal_id = s$animal_id,
        treatment_group = s$treatment_group,
        treatment = as.character(s$treatment),
        measurement_date = NA_character_,
        injection_date = NA_character_,
        day_aligned = fill,
        volume_mm3_raw = s$tumor_volume_mm3,
        volume_mm3_plotted = s$plot_volume_mm3,
        length_mm = s$length_mm,
        width_mm = s$width_mm,
        point_type = "locf",
        dose_number = NA_integer_,
        stringsAsFactors = FALSE
      )
    }
  ))
}

# The one-row-per-plotted-point table the whole family is built from (and the
# table the user audits). LOCF rows are included, exactly as in the frozen
# script, so the median is computed from the exported data.
.tm_aligned_point_table <- function(
  project,
  study_start_date,
  cap_volume_mm3 = NULL,
  first_dose_day = 10,
  zero_day = 6,
  n_grid_slots = 12L,
  exclude_animal_ids = NULL
) {
  grid <- .tm_aligned_grid(first_dose_day, zero_day, n_grid_slots)

  data <- .tm_spider_measurement_data(
    project = project,
    study_start_date = study_start_date,
    cap_volume_mm3 = cap_volume_mm3
  )

  dose_dates <- .tm_aligned_dose_dates(project)
  calipers <- .tm_aligned_calipers(project)

  if (!is.null(exclude_animal_ids) && length(exclude_animal_ids)) {
    drop <- as.character(exclude_animal_ids)
    data <- data[!(data$animal_id %in% drop), ]
    dose_dates <- dose_dates[!(dose_dates$animal_id %in% drop), ]
  }

  if (!nrow(data) || !nrow(dose_dates)) {
    stop(
      "Nothing to align: no treated mice with both measurements and dose ",
      "records in the active experiment.",
      call. = FALSE
    )
  }

  slots <- .tm_aligned_slot_rows(data, dose_dates, calipers, grid)
  first_dose <- attr(slots, "first_dose")

  first_dose_date <- as.Date(
    first_dose[as.character(slots$animal_id)],
    origin = "1970-01-01"
  )
  if (any(is.na(first_dose_date))) {
    stop("A plotted mouse has no dose record.", call. = FALSE)
  }

  mice <- unique(slots[
    ,
    c("animal_id", "treatment_group", "treatment", "plot_series"),
    drop = FALSE
  ])

  real <- data.frame(
    animal_id = slots$animal_id,
    treatment_group = slots$treatment_group,
    treatment = as.character(slots$treatment),
    measurement_date = format(slots$measurement_date, "%Y-%m-%d"),
    injection_date = format(slots$injection_date, "%Y-%m-%d"),
    first_dose_date = format(first_dose_date, "%Y-%m-%d"),
    day_aligned = slots$rel_day,
    volume_mm3_raw = slots$tumor_volume_mm3,
    volume_mm3_plotted = slots$plot_volume_mm3,
    length_mm = slots$length_mm,
    width_mm = slots$width_mm,
    point_type = slots$point_type,
    dose_number = slots$dose_number,
    stringsAsFactors = FALSE
  )

  zeros <- data.frame(
    animal_id = mice$animal_id,
    treatment_group = mice$treatment_group,
    treatment = as.character(mice$treatment),
    measurement_date = NA_character_,
    injection_date = NA_character_,
    first_dose_date = format(
      as.Date(first_dose[as.character(mice$animal_id)], origin = "1970-01-01"),
      "%Y-%m-%d"
    ),
    day_aligned = zero_day,
    volume_mm3_raw = 0,
    volume_mm3_plotted = 0,
    length_mm = NA_real_,
    width_mm = NA_real_,
    point_type = "zero",
    dose_number = NA_integer_,
    stringsAsFactors = FALSE
  )

  locf <- .tm_aligned_locf_rows(slots, grid)
  if (!is.null(locf) && nrow(locf)) {
    locf$first_dose_date <- format(
      as.Date(first_dose[as.character(locf$animal_id)], origin = "1970-01-01"),
      "%Y-%m-%d"
    )
    locf <- locf[, names(real), drop = FALSE]
  }

  out <- rbind(real, zeros, if (is.null(locf)) NULL else locf)
  if (anyDuplicated(paste(out$animal_id, out$day_aligned))) {
    stop("Point table collided: a mouse has two rows on one aligned day.",
         call. = FALSE)
  }
  out <- out[order(out$treatment_group, out$animal_id, out$day_aligned), ]

  attr(out, "grid") <- grid
  attr(out, "treatment_levels") <- levels(data$treatment)
  out
}

# Per-arm median per aligned day, from the point table (LOCF included).
.tm_aligned_median_data <- function(points) {
  grid <- attr(points, "grid")
  keep <- points[points$day_aligned %in% grid$days, ]

  med <- do.call(rbind, lapply(
    split(keep, list(keep$treatment, keep$day_aligned), drop = TRUE),
    function(d) data.frame(
      treatment = d$treatment[1],
      day_aligned = d$day_aligned[1],
      median_mm3 = stats::median(d$volume_mm3_plotted),
      n = length(unique(d$animal_id)),
      stringsAsFactors = FALSE
    )
  ))

  med$treatment <- factor(
    med$treatment,
    levels = intersect(attr(points, "treatment_levels"), unique(med$treatment))
  )
  med[order(med$treatment, med$day_aligned), ]
}

# Individual-mouse curves on the aligned axis (day-`zero_day` zeros included,
# LOCF excluded - the spider never draws carry-forward rows).
.tm_aligned_curve_data <- function(points) {
  keep <- points[
    points$point_type %in% c("zero", "injection_day", "post_injection"),
  ]
  keep <- keep[order(keep$animal_id, keep$day_aligned), ]
  keep$treatment <- factor(
    keep$treatment,
    levels = intersect(attr(points, "treatment_levels"), unique(keep$treatment))
  )
  keep$plot_series <- keep$animal_id
  names(keep)[names(keep) == "day_aligned"] <- "rel_day"
  names(keep)[names(keep) == "volume_mm3_plotted"] <- "plot_volume_mm3"
  keep
}

# n per arm, in treatment level order.
.tm_aligned_arm_n <- function(curves) {
  table(curves$treatment[!duplicated(curves$plot_series)])
}

# Endpoint labels: animal id just right of each curve's last point, spread
# apart within a panel so overlapping endpoints stay readable.
.tm_aligned_label_data <- function(curves, cap_volume_mm3, gap = 150) {
  lbl <- curves[
    !duplicated(curves$plot_series, fromLast = TRUE),
    c("animal_id", "treatment", "rel_day", "plot_volume_mm3"),
    drop = FALSE
  ]
  lbl$y_lab <- NA_real_

  for (tr in levels(curves$treatment)) {
    i <- which(lbl$treatment == tr)
    if (!length(i)) next
    o <- i[order(lbl$plot_volume_mm3[i])]
    y <- pmax(lbl$plot_volume_mm3[o], 130)
    for (k in seq_along(y)[-1]) {
      if (y[k] - y[k - 1] < gap) y[k] <- y[k - 1] + gap
    }
    if (!is.null(cap_volume_mm3)) {
      over <- max(y) - cap_volume_mm3 * 1.01
      if (over > 0) y <- y - over
    }
    lbl$y_lab[o] <- y
  }

  lbl$x_lab <- lbl$rel_day + 0.5
  lbl
}

# Exponential fit to the EARLY phase of one arm's median.
.tm_aligned_fit_arm <- function(d, first_dose_day, cap_volume_mm3) {
  d <- d[order(d$day_aligned), ]
  if (nrow(d) < 2L) return(NULL)

  tm <- d$day_aligned - first_dose_day
  co <- stats::coef(stats::lm(log(d$median_mm3) ~ tm))
  k <- as.numeric(co[2])

  gg <- seq(min(d$day_aligned), max(d$day_aligned), length.out = 80)
  fitted <- exp(co[1] + co[2] * (gg - first_dose_day))

  y_lab <- if (is.null(cap_volume_mm3)) {
    max(fitted) * 0.9
  } else {
    0.9 * cap_volume_mm3
  }

  list(
    line = data.frame(
      treatment = d$treatment[1],
      day_aligned = gg,
      fit_mm3 = fitted,
      stringsAsFactors = FALSE
    ),
    lab = data.frame(
      treatment = d$treatment[1],
      x = first_dose_day,
      y = y_lab,
      lab = if (k > 0) {
        sprintf("k = %.3f /d   Td = %.1f d", k, log(2) / k)
      } else {
        sprintf("k = %.3f /d   (regressing)", k)
      },
      stringsAsFactors = FALSE
    )
  )
}

# Per-arm early-phase fits over the first `n_fit_doses` grid slots.
.tm_aligned_fit_data <- function(
  med,
  grid,
  first_dose_day,
  n_fit_doses,
  cap_volume_mm3
) {
  n_fit_doses <- as.integer(n_fit_doses)
  if (is.na(n_fit_doses) || n_fit_doses < 2L) {
    stop("`n_fit_doses` must be an integer >= 2.", call. = FALSE)
  }
  if (n_fit_doses > length(grid$grid)) {
    stop("`n_fit_doses` exceeds the aligned grid length.", call. = FALSE)
  }

  fit_day_max <- grid$grid[[n_fit_doses]]
  pts <- med[
    med$day_aligned >= first_dose_day &
      med$day_aligned <= fit_day_max &
      med$median_mm3 > 0,
  ]

  fits <- Filter(Negate(is.null), lapply(
    split(pts, pts$treatment),
    .tm_aligned_fit_arm,
    first_dose_day = first_dose_day,
    cap_volume_mm3 = cap_volume_mm3
  ))

  if (!length(fits)) {
    pts$treatment <- factor(pts$treatment, levels = levels(med$treatment))
    return(list(points = pts, lines = NULL, labels = NULL,
                fit_day_max = fit_day_max))
  }

  levels_now <- levels(med$treatment)
  lines <- do.call(rbind, lapply(fits, `[[`, "line"))
  labels <- do.call(rbind, lapply(fits, `[[`, "lab"))
  lines$treatment <- factor(lines$treatment, levels = levels_now)
  labels$treatment <- factor(labels$treatment, levels = levels_now)
  pts$treatment <- factor(pts$treatment, levels = levels_now)

  list(
    points = pts,
    lines = lines,
    labels = labels,
    fit_day_max = fit_day_max
  )
}

# Exponential growth rate of one arm, from its own real measurements
# (fit_mode = "individual") or its per-day medians ("median").
.tm_aligned_growth_fit <- function(
  points,
  arm,
  med,
  first_dose_day,
  fit_mode = "individual"
) {
  fit_mode <- match.arg(fit_mode, c("individual", "median"))

  if (identical(fit_mode, "individual")) {
    d <- points[
      points$treatment == arm &
        points$point_type %in% c("injection_day", "post_injection") &
        points$volume_mm3_plotted > 0,
    ]
    y <- log(d$volume_mm3_plotted)
    x <- d$day_aligned
  } else {
    d <- med[
      med$treatment == arm &
        med$day_aligned >= first_dose_day &
        med$median_mm3 > 0,
    ]
    y <- log(d$median_mm3)
    x <- d$day_aligned
  }

  if (nrow(d) < 2L) return(NULL)

  co <- stats::coef(stats::lm(y ~ I(x - first_dose_day)))
  k <- as.numeric(co[2])
  gg <- seq(min(x), max(x), length.out = 100)

  data.frame(
    treatment = arm,
    day_aligned = gg,
    fit_mm3 = exp(co[1] + co[2] * (gg - first_dose_day)),
    k = k,
    stringsAsFactors = FALSE
  )
}

# =========================================================================
# PUBLIC R6 METHODS
# =========================================================================

.tm_aligned_public_methods <- list(

  #' @description Aligned Tumor-Growth Point Table (spider / median / fit data)
  #'
  #' Builds the one-row-per-plotted-point table that the aligned figure family
  #' is computed from: each mouse's readings are placed on a FIXED ALTERNATING
  #' GRID (dose k -> day 10, 13, 17, 20, 24, ... = +3/+4 alternating from
  #' `first_dose_day`), a dose day uses the same-day measurement or the nearest
  #' unused one, unclaimed readings after the last dose continue the grid, every
  #' mouse gets a synthetic `zero_day` start point at 0 mm3, and early-ending
  #' mice (alive or culled) get LOCF rows. Writing this table to CSV reproduces
  #' the audited export of the frozen analysis script.
  #'
  #' @param study_start_date Study Day 0 date (the TRUE inoculation date),
  #'   YYYY-MM-DD.
  #' @param cap_volume_mm3 Optional endpoint volume cap: volumes are clamped at
  #'   it for display and the endpoint line is drawn there. `NULL` omits both.
  #' @param first_dose_day Aligned day of the first dose (grid slot 1).
  #' @param zero_day Aligned day of the synthetic 0 mm3 start point.
  #' @param n_grid_slots Number of grid slots to allow (default 12).
  #' @param exclude_animal_ids Animal IDs dropped from the table entirely (no
  #'   curve, no zero, no LOCF, no median contribution).
  #'
  #' @return A data frame with one row per plotted point: `animal_id`,
  #'   `treatment_group`, `treatment`, `measurement_date`, `injection_date`,
  #'   `first_dose_date`, `day_aligned`, `volume_mm3_raw`,
  #'   `volume_mm3_plotted`, `length_mm`, `width_mm`, `point_type`
  #'   (`injection_day` / `post_injection` / `zero` / `locf`), `dose_number`.
  #'   The grid is in `attr(x, "grid")`.
  #'
  #' @examples
  #' \dontrun{
  #' pts <- study$aligned_tumor_points(
  #'   study_start_date = "2026-11-19",
  #'   cap_volume_mm3 = 5500,
  #'   exclude_animal_ids = c("175", "400", "302", "648")
  #' )
  #' write.csv(pts, "nov19_aligned_points.csv", row.names = FALSE, na = "")
  #' }
  aligned_tumor_points = function(
    study_start_date,
    cap_volume_mm3 = NULL,
    first_dose_day = 10,
    zero_day = 6,
    n_grid_slots = 12L,
    exclude_animal_ids = NULL
  ) {
    .tm_aligned_point_table(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      first_dose_day = first_dose_day,
      zero_day = zero_day,
      n_grid_slots = n_grid_slots,
      exclude_animal_ids = exclude_animal_ids
    )
  },

  #' @description Aligned Spider Plot (per-mouse curves, faceted by arm)
  #'
  #' One panel per treatment arm; one thin line per mouse on the aligned grid
  #' (segments only, no dots), with dotted endpoint-cap and first-dose lines.
  #'
  #' @inheritParams aligned_tumor_points
  #' @param label_animals Logical; if `TRUE`, print each animal's id just right
  #'   of its curve's last point (nudged apart where endpoints overlap).
  #'
  #' @return A ggplot object; the plotted rows are in `attr(plot, "plot_data")`.
  #'
  #' @examples
  #' \dontrun{
  #' p <- study$plot_spider_aligned(
  #'   study_start_date = "2026-11-19", cap_volume_mm3 = 5500,
  #'   label_animals = TRUE
  #' )
  #' ggplot2::ggsave("spider_aligned.pdf", p, width = 11.5, height = 7.5)
  #' }
  plot_spider_aligned = function(
    study_start_date,
    cap_volume_mm3 = NULL,
    first_dose_day = 10,
    zero_day = 6,
    n_grid_slots = 12L,
    exclude_animal_ids = NULL,
    label_animals = FALSE
  ) {
    points <- .tm_aligned_point_table(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      first_dose_day = first_dose_day,
      zero_day = zero_day,
      n_grid_slots = n_grid_slots,
      exclude_animal_ids = exclude_animal_ids
    )
    curves <- .tm_aligned_curve_data(points)
    colors <- .tm_spider_colors(levels(curves$treatment))

    p <- ggplot2::ggplot(
      curves,
      ggplot2::aes(
        x = .data$rel_day, y = .data$plot_volume_mm3,
        color = .data$treatment, group = .data$plot_series
      )
    ) +
      ggplot2::geom_hline(
        yintercept = cap_volume_mm3, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::geom_vline(
        xintercept = first_dose_day, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::geom_line(linewidth = 0.45, alpha = 0.85) +
      ggplot2::facet_wrap(
        "treatment", ncol = 4L,
        labeller = ggplot2::labeller(
          treatment = .tm_spider_strip_labels(curves)
        )
      ) +
      ggplot2::scale_x_continuous(
        name = paste0(
          "Day (aligned: first dose = day ", first_dose_day, ")"
        ),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::scale_y_continuous(
        name = "Tumor Volume (mm3)",
        limits = if (!is.null(cap_volume_mm3)) {
          c(0, cap_volume_mm3 * 1.025)
        },
        expand = ggplot2::expansion(mult = c(0, 0.02))
      ) +
      ggplot2::scale_color_manual(values = colors, name = "Treatment") +
      ggplot2::labs(
        title = "Tumor growth spider plots by treatment (aligned to first dose)",
        subtitle = paste0(
          length(unique(curves$animal_id)),
          " mice; day-", zero_day, " zeros synthetic; points sit on the ",
          "alternating +3/+4 grid (dose day = same-day reading, else nearest; ",
          "post-last-dose readings continue the grid).",
          if (!is.null(cap_volume_mm3)) {
            paste0(" Dotted lines = ", cap_volume_mm3, " mm3 endpoint / first dose.")
          }
        )
      ) +
      .tm_spider_theme("Helvetica") +
      ggplot2::theme(legend.position = "none")

    if (isTRUE(label_animals)) {
      lbl <- .tm_aligned_label_data(curves, cap_volume_mm3)
      p <- p +
        ggplot2::geom_text(
          data = lbl,
          ggplot2::aes(
            x = .data$x_lab, y = .data$y_lab,
            label = .data$animal_id, color = .data$treatment
          ),
          size = 2.6, hjust = 0, inherit.aes = FALSE
        ) +
        ggplot2::scale_x_continuous(
          name = paste0(
            "Day (aligned: first dose = day ", first_dose_day, ")"
          ),
          limits = c(zero_day - 1, max(curves$rel_day) + 7),
          expand = ggplot2::expansion(mult = c(0, 0))
        ) +
        ggplot2::labs(
          caption = paste(
            "Labels = animal id at each curve's last plotted point;",
            "labels may be nudged vertically where endpoints overlap."
          )
        )
    }

    attr(p, "plot_data") <- curves
    p
  },

  #' @description Aligned Median Tumor Volume by Arm
  #'
  #' One line per treatment arm: the median of `volume_mm3_plotted` per arm x
  #' grid day, computed from the aligned point table (LOCF rows included), so
  #' the median's time points are exactly the spider's aligned days.
  #'
  #' @inheritParams aligned_tumor_points
  #'
  #' @return A ggplot object; the median table is in `attr(plot, "plot_data")`.
  #'
  #' @examples
  #' \dontrun{
  #' study$plot_median_aligned(
  #'   study_start_date = "2026-11-19", cap_volume_mm3 = 5500
  #' )
  #' }
  plot_median_aligned = function(
    study_start_date,
    cap_volume_mm3 = NULL,
    first_dose_day = 10,
    zero_day = 6,
    n_grid_slots = 12L,
    exclude_animal_ids = NULL
  ) {
    points <- .tm_aligned_point_table(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      first_dose_day = first_dose_day,
      zero_day = zero_day,
      n_grid_slots = n_grid_slots,
      exclude_animal_ids = exclude_animal_ids
    )
    med <- .tm_aligned_median_data(points)
    curves <- .tm_aligned_curve_data(points)
    n_arm <- .tm_aligned_arm_n(curves)
    colors <- .tm_spider_colors(levels(med$treatment))

    p <- ggplot2::ggplot(
      med,
      ggplot2::aes(
        x = .data$day_aligned, y = .data$median_mm3,
        color = .data$treatment
      )
    ) +
      ggplot2::geom_hline(
        yintercept = cap_volume_mm3, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::geom_vline(
        xintercept = first_dose_day, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::geom_line(linewidth = 0.7) +
      ggplot2::geom_point(size = 1.6) +
      ggplot2::scale_x_continuous(
        name = paste0(
          "Day (aligned: first dose = day ", first_dose_day, ")"
        ),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::scale_y_continuous(
        name = "Median tumor volume (mm3)",
        limits = if (!is.null(cap_volume_mm3)) {
          c(0, cap_volume_mm3 * 1.025)
        },
        expand = ggplot2::expansion(mult = c(0, 0.02))
      ) +
      ggplot2::scale_color_manual(
        values = colors, name = "Treatment",
        labels = paste0(names(n_arm), " (n = ", n_arm, ")")
      ) +
      ggplot2::labs(
        title = "Median tumor volume by treatment (aligned to first dose)",
        subtitle = paste0(
          "Median of the aligned point table on the +3/+4 alternating grid ",
          "(day ", zero_day, " start + day ", first_dose_day, ", 13, 17, 20, ",
          "24, 27, 31, ...); a measurement with no same-day reading uses the ",
          "nearest one; early-ending mice carried forward (LOCF)."
        )
      ) +
      .tm_spider_theme("Helvetica") +
      ggplot2::theme(legend.position = "right")

    attr(p, "plot_data") <- med
    p
  },

  #' @description Per-Arm Median with Early-Phase Exponential Fit
  #'
  #' One panel per arm (shared axes): faint individual-mouse curves, the arm
  #' median dots (all grid days), and a bold 2-parameter exponential fit
  #' V = V0 * exp(k * (day - first_dose_day)) to the FIRST `n_fit_doses`
  #' INJECTION TIME POINTS ONLY. The late median is LOCF-biased low (a mouse
  #' culled for passing the endpoint cap is carried forward at its last,
  #' smaller volume), so the growth rate must come from the early phase.
  #' k = growth rate (1/day), Td = ln2/k doubling time, printed per panel.
  #'
  #' @inheritParams aligned_tumor_points
  #' @param n_fit_doses Number of leading injection time points used by the
  #'   fit (default 3; must be >= 2).
  #'
  #' @return A ggplot object; the fit table is in `attr(plot, "plot_data")`
  #'   (one row per arm with its k and Td).
  #'
  #' @examples
  #' \dontrun{
  #' study$plot_median_fit(
  #'   study_start_date = "2026-11-19", cap_volume_mm3 = 5500,
  #'   n_fit_doses = 3
  #' )
  #' }
  plot_median_fit = function(
    study_start_date,
    cap_volume_mm3 = NULL,
    first_dose_day = 10,
    zero_day = 6,
    n_grid_slots = 12L,
    exclude_animal_ids = NULL,
    n_fit_doses = 3L
  ) {
    points <- .tm_aligned_point_table(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      first_dose_day = first_dose_day,
      zero_day = zero_day,
      n_grid_slots = n_grid_slots,
      exclude_animal_ids = exclude_animal_ids
    )
    grid <- attr(points, "grid")
    med <- .tm_aligned_median_data(points)
    curves <- .tm_aligned_curve_data(points)
    n_arm <- .tm_aligned_arm_n(curves)
    colors <- .tm_spider_colors(levels(med$treatment))

    fits <- .tm_aligned_fit_data(
      med = med, grid = grid, first_dose_day = first_dose_day,
      n_fit_doses = n_fit_doses, cap_volume_mm3 = cap_volume_mm3
    )

    p <- ggplot2::ggplot() +
      ggplot2::geom_line(
        data = curves,
        ggplot2::aes(
          x = .data$rel_day, y = .data$plot_volume_mm3,
          group = .data$plot_series, color = .data$treatment
        ),
        linewidth = 0.35, alpha = 0.35
      )
    if (!is.null(fits$lines)) {
      p <- p +
        ggplot2::geom_line(
          data = fits$lines,
          ggplot2::aes(
            x = .data$day_aligned, y = .data$fit_mm3,
            color = .data$treatment
          ),
          linewidth = 0.9
        ) +
        ggplot2::geom_point(
          data = fits$points,
          ggplot2::aes(
            x = .data$day_aligned, y = .data$median_mm3,
            color = .data$treatment
          ),
          size = 1.8
        ) +
        ggplot2::geom_text(
          data = fits$labels,
          ggplot2::aes(x = .data$x, y = .data$y, label = .data$lab),
          inherit.aes = FALSE, hjust = 0, vjust = 1.3, size = 2.8,
          color = "grey30"
        )
    }
    p <- p +
      ggplot2::geom_vline(
        xintercept = first_dose_day, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::facet_wrap(~ treatment, ncol = 4) +
      ggplot2::scale_color_manual(
        values = colors, name = "Treatment",
        labels = paste0(names(n_arm), " (n = ", n_arm, ")")
      ) +
      ggplot2::scale_x_continuous(
        name = paste0(
          "Day (aligned: first dose = day ", first_dose_day, ")"
        ),
        limits = c(zero_day, max(med$day_aligned)),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::scale_y_continuous(
        name = "Median tumor volume (mm3)",
        limits = if (!is.null(cap_volume_mm3)) {
          c(0, cap_volume_mm3 * 1.025)
        },
        expand = ggplot2::expansion(mult = c(0, 0.02))
      ) +
      ggplot2::labs(
        title = "Median tumor volume per arm with exponential fit",
        subtitle = paste0(
          "One panel per arm. Faint lines = individual animals; dots = arm ",
          "median (all days); bold line = fit V = V0*exp(k*(day-",
          first_dose_day, ")) to the FIRST ", n_fit_doses,
          " INJECTION TIME POINTS ONLY (day ", first_dose_day, "-",
          fits$fit_day_max, "; late days are LOCF-biased low). ",
          "k = growth rate (1/day), Td = ln2/k doubling time."
        )
      ) +
      .tm_spider_theme("Helvetica") +
      ggplot2::theme(legend.position = "none")

    k_tab <- if (is.null(fits$labels)) {
      data.frame(treatment = character(0), k = numeric(0),
                 Td_days = numeric(0))
    } else {
      k <- stats::setNames(
        vapply(
          split(fits$points, fits$points$treatment),
          function(d) {
            co <- stats::coef(stats::lm(
              log(d$median_mm3) ~ I(d$day_aligned - first_dose_day)
            ))
            as.numeric(co[2])
          },
          numeric(1)
        ),
        as.character(levels(fits$points$treatment))
      )
      data.frame(
        treatment = names(k), k = as.numeric(k),
        Td_days = ifelse(k > 0, log(2) / k, NA_real_),
        stringsAsFactors = FALSE
      )
    }
    attr(p, "plot_data") <- k_tab
    p
  },

  #' @description Head-to-Head Arm Comparison (aligned spider + per-arm fits)
  #'
  #' Two figures for one pair of arms, both overlaid in a single panel and
  #' colored by arm: (1) the individual-mouse spider, (2) per-arm median dots
  #' plus a PER-ARM exponential fit (one line each; k and Td in the legend) so
  #' growth rates are directly comparable. Intended for the with-aIL4 vs
  #' without-aIL4 design: each checkpoint combination against the same
  #' combination + aIL4.
  #'
  #' @inheritParams aligned_tumor_points
  #' @param arms Character vector of exactly two treatment descriptions.
  #' @param fit_mode `"individual"` fits each arm's real measurements (zeros
  #'   and LOCF excluded); `"median"` fits each arm's per-day medians.
  #'   Uses ALL timepoints (the day-`zero_day` zero is excluded).
  #'
  #' @return A list with two ggplot objects, `spider` and `medianfit`; the
  #'   per-arm k values are in `attr(fit, "plot_data")`.
  #'
  #' @examples
  #' \dontrun{
  #' cmp <- study$plot_arm_compare(
  #'   arms = c("aPD1+aCTLA4", "aIL4+aPD1+aCTLA4"),
  #'   study_start_date = "2026-11-19", cap_volume_mm3 = 5500
  #' )
  #' ggplot2::ggsave("pair_spider.pdf", cmp$spider, width = 7.5, height = 6)
  #' ggplot2::ggsave("pair_fit.pdf", cmp$medianfit, width = 7.5, height = 6)
  #' }
  plot_arm_compare = function(
    arms,
    study_start_date,
    cap_volume_mm3 = NULL,
    first_dose_day = 10,
    zero_day = 6,
    n_grid_slots = 12L,
    exclude_animal_ids = NULL,
    fit_mode = "individual"
  ) {
    fit_mode <- match.arg(fit_mode, c("individual", "median"))
    if (!is.character(arms) || length(arms) != 2L) {
      stop("`arms` must be exactly two treatment descriptions.", call. = FALSE)
    }

    points <- .tm_aligned_point_table(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      first_dose_day = first_dose_day,
      zero_day = zero_day,
      n_grid_slots = n_grid_slots,
      exclude_animal_ids = exclude_animal_ids
    )
    if (!all(arms %in% unique(points$treatment))) {
      stop(
        "Unknown arm(s): ", paste(setdiff(arms, unique(points$treatment)),
                                  collapse = ", "),
        call. = FALSE
      )
    }

    keep <- points[points$treatment %in% arms, ]
    keep$treatment <- factor(keep$treatment, levels = arms)
    attr(keep, "treatment_levels") <- arms
    curves <- .tm_aligned_curve_data(keep)
    med <- .tm_aligned_median_data(keep)
    n_arm <- .tm_aligned_arm_n(curves)
    colors <- .tm_spider_colors(arms)
    label <- paste(arms, collapse = " vs ")

    spider <- ggplot2::ggplot(
      curves,
      ggplot2::aes(
        x = .data$rel_day, y = .data$plot_volume_mm3,
        group = .data$plot_series, color = .data$treatment
      )
    ) +
      ggplot2::geom_hline(
        yintercept = cap_volume_mm3, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::geom_vline(
        xintercept = first_dose_day, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::geom_line(linewidth = 0.5) +
      ggplot2::scale_x_continuous(
        name = paste0(
          "Day (aligned: first dose = day ", first_dose_day, ")"
        ),
        limits = c(zero_day, max(curves$rel_day)),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::scale_y_continuous(
        name = "Tumor volume (mm3)",
        limits = if (!is.null(cap_volume_mm3)) {
          c(0, cap_volume_mm3 * 1.025)
        },
        expand = ggplot2::expansion(mult = c(0, 0.02))
      ) +
      ggplot2::scale_color_manual(
        values = colors, name = "Arm",
        labels = paste0(arms, " (n = ", n_arm, ")")
      ) +
      ggplot2::labs(
        title = paste("Spider plot:", label),
        subtitle = paste0(
          length(unique(curves$animal_id)),
          " mice; segments only; day-", zero_day, " zeros synthetic; ",
          "aligned to the +3/+4 grid."
        )
      ) +
      .tm_spider_theme("Helvetica") +
      ggplot2::theme(legend.position = "right")

    fit_lines <- do.call(rbind, lapply(arms, function(arm) {
      .tm_aligned_growth_fit(
        points = keep, arm = arm, med = med,
        first_dose_day = first_dose_day, fit_mode = fit_mode
      )
    }))
    if (is.null(fit_lines)) {
      stop("Neither arm has enough points to fit.", call. = FALSE)
    }
    fit_lines$treatment <- factor(fit_lines$treatment, levels = arms)
    k_arm <- tapply(fit_lines$k, fit_lines$treatment,
                           function(v) v[1])[arms]
    td_lab <- ifelse(
      k_arm > 0, sprintf("Td %.1fd", log(2) / k_arm), "regressing"
    )

    medianfit <- ggplot2::ggplot() +
      ggplot2::geom_line(
        data = curves,
        ggplot2::aes(
          x = .data$rel_day, y = .data$plot_volume_mm3,
          group = .data$plot_series, color = .data$treatment
        ),
        linewidth = 0.35, alpha = 0.35
      ) +
      ggplot2::geom_point(
        data = med,
        ggplot2::aes(
          x = .data$day_aligned, y = .data$median_mm3,
          color = .data$treatment
        ),
        size = 2.4
      ) +
      ggplot2::geom_line(
        data = fit_lines,
        ggplot2::aes(
          x = .data$day_aligned, y = .data$fit_mm3,
          color = .data$treatment
        ),
        linewidth = 0.9
      ) +
      ggplot2::geom_vline(
        xintercept = first_dose_day, linetype = "dotted",
        color = "grey40", linewidth = 0.5
      ) +
      ggplot2::scale_x_continuous(
        name = paste0(
          "Day (aligned: first dose = day ", first_dose_day, ")"
        ),
        limits = c(zero_day, max(curves$rel_day)),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      ) +
      ggplot2::scale_y_continuous(
        name = "Tumor volume (mm3)",
        limits = if (!is.null(cap_volume_mm3)) {
          c(0, cap_volume_mm3 * 1.025)
        },
        expand = ggplot2::expansion(mult = c(0, 0.02))
      ) +
      ggplot2::scale_color_manual(
        values = colors, name = "Arm",
        labels = paste0(
          arms, " (n = ", n_arm, ", k = ", sprintf("%.3f", k_arm),
          ", ", td_lab, ")"
        )
      ) +
      ggplot2::labs(
        title = paste("Per-arm median + exponential fit:", label),
        subtitle = paste0(
          "Faint lines = individual mice; dots = per-arm median (LOCF ",
          "included); bold line = per-arm exponential fit to each arm's ",
          if (identical(fit_mode, "individual")) {
            "individual measurements"
          } else {
            "per-day medians"
          },
          " (V = V0*exp(k*(day-", first_dose_day, ")), day-", zero_day,
          " zero excluded)."
        )
      ) +
      .tm_spider_theme("Helvetica") +
      ggplot2::theme(legend.position = "right")

    attr(medianfit, "plot_data") <- data.frame(
      treatment = arms, k = as.numeric(k_arm),
      Td_days = ifelse(k_arm > 0, log(2) / k_arm, NA_real_),
      stringsAsFactors = FALSE
    )

    list(spider = spider, medianfit = medianfit)
  }
)
