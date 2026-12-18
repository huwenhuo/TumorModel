# R/09_spider_plot.R
#
# Spider plots in the "Picture1" publication style (see
# tumorModel/il4_yummer_nov19/raw_il4_yummer_nov19/Picture1.png):
# clean axes (no grid, left/bottom lines only), one thin line per tumor,
# a dotted horizontal endpoint line, and dotted verticals at the
# (possibly staggered) treatment start days.
#
# Three public methods are provided:
#   plot_spider_tumors()          one panel, every mouse, colored by treatment
#   plot_spider_tumors_faceted()  one panel per treatment
#   plot_spider_median()          per-treatment median +/- IQR curves
#
# Day 0 = study_start_date (ordinarily the inoculation date). No mouse is
# ever dropped by the median plot: it summarizes every measurement, and the
# non-responders live inside the IQR band.
#
# The categorical palette is the dataviz-skill validated 8-slot set
# (checked for colorblind separation and light-mode contrast on 2026-12-14).
# Studies with more than 8 treatments fall back to the ggplot2 defaults.


# =========================================================================
# INTERNAL HELPERS
# =========================================================================

.tm_spider_palette <- c(
  "#2a78d6", "#eb6834", "#1baf7a", "#eda100",
  "#e87ba4", "#008300", "#6250d6", "#e34948"
)


# Named color vector for the treatment display levels, or NULL (use the
# ggplot2 default palette) when there are more than 8 treatments.
.tm_spider_colors <- function(levels) {
  levels <- as.character(levels)

  if (length(levels) > length(.tm_spider_palette)) {
    return(NULL)
  }

  stats::setNames(.tm_spider_palette[seq_along(levels)], levels)
}


.tm_spider_validate_logical <- function(value, name) {
  if (!is.logical(value) || length(value) != 1L || is.na(value)) {
    stop("`", name, "` must be either TRUE or FALSE.", call. = FALSE)
  }

  value
}


# -------------------------------------------------------------------------
# Spider plotting data: measurement rows prepared by
# .tm_plot_measurement_data() plus one treatment_start_day per animal.
#
# require_treatment = TRUE (the default) keeps only animals that have a
# treatment assignment, matching how the bench spider plots are drawn.
# -------------------------------------------------------------------------
.tm_spider_measurement_data <- function(
  project,
  study_start_date,
  cap_volume_mm3 = NULL,
  treatment_order = NULL,
  exclude_animal_ids = NULL,
  require_treatment = TRUE
) {
  require_treatment <- .tm_spider_validate_logical(
    require_treatment,
    "require_treatment"
  )

  data <- .tm_plot_measurement_data(
    project = project,
    study_start_date = study_start_date,
    treatment_order = treatment_order,
    exclude_animal_ids = exclude_animal_ids,
    cap_volume_mm3 = cap_volume_mm3
  )

  data$treatment_start_day <- NA_real_

  assignments <- as.data.frame(
    project$treatment_assignments(),
    stringsAsFactors = FALSE
  )

  if (
    nrow(assignments) > 0L &&
      all(c("animal_id", "treatment_start_date") %in% names(assignments))
  ) {
    assignments <- assignments[
      !duplicated(as.character(assignments$animal_id)),
      ,
      drop = FALSE
    ]

    start_index <- match(
      as.character(data$animal_id),
      as.character(assignments$animal_id)
    )

    data$treatment_start_day <- as.numeric(
      as.Date(assignments$treatment_start_date[start_index]) -
        .tm_plot_validate_study_start_date(study_start_date)
    )
  }

  if (isTRUE(require_treatment)) {
    data <- data[
      !is.na(data$treatment_group) & nzchar(data$treatment_group),
      ,
      drop = FALSE
    ]
  }

  # Stable treatment display order: supplied order first; otherwise by
  # treatment-group name (g1, g2, ... b16_g1, ...), which is more useful
  # than the alphabetical order of the descriptions.
  if (!is.null(treatment_order)) {
    levels_now <- unique(
      c(as.character(treatment_order), as.character(data$treatment))
    )
  } else {
    grp <- as.character(data$treatment_group)
    trt <- as.character(data$treatment)
    first_row <- !duplicated(grp)
    levels_now <- trt[first_row][order(grp[first_row])]
  }

  data$treatment <- factor(
    data$treatment,
    levels = intersect(levels_now, as.character(data$treatment))
  )

  data
}


# Per-treatment start days for the dotted verticals (one row per
# treatment x distinct start day).
.tm_spider_start_days <- function(measurement_data) {
  keep <- !is.na(measurement_data$treatment_start_day)

  starts <- unique(
    measurement_data[keep, c("treatment", "treatment_start_day"),
                     drop = FALSE]
  )

  # Keep the facet variable's factor levels: the facet layout combines the
  # facet column across ALL layers, so a character here would silently
  # re-sort the panels alphabetically.
  starts$treatment <- factor(as.character(starts$treatment),
                             levels = levels(measurement_data$treatment))
  starts
}


# Median + IQR per treatment x day. Every measurement contributes; nothing
# is excluded.
.tm_spider_median_data <- function(measurement_data) {
  pieces <- lapply(
    split(measurement_data,
          list(measurement_data$treatment, measurement_data$day),
          drop = TRUE),
    function(d) {
      data.frame(
        treatment = as.character(d$treatment[1]),
        day = d$day[1],
        median_volume_mm3 = stats::median(d$plot_volume_mm3),
        q25 = as.numeric(stats::quantile(d$plot_volume_mm3, 0.25)),
        q75 = as.numeric(stats::quantile(d$plot_volume_mm3, 0.75)),
        n_mice = length(unique(d$animal_id)),
        stringsAsFactors = FALSE
      )
    }
  )

  out <- do.call(rbind, pieces)
  out[order(out$treatment, out$day), , drop = FALSE]
}


# The Picture1 theme: no grid, black left/bottom axis lines only.
.tm_spider_theme <- function(font_family = "Helvetica") {
  if (!is.character(font_family) || length(font_family) != 1L) {
    stop("`font_family` must be one font name string.", call. = FALSE)
  }

  ggplot2::theme_bw(base_family = font_family) +
    ggplot2::theme(
      panel.grid        = ggplot2::element_blank(),
      panel.border      = ggplot2::element_blank(),
      axis.line         = ggplot2::element_line(color = "black",
                                                linewidth = 0.6),
      axis.ticks        = ggplot2::element_line(color = "black",
                                                linewidth = 0.5),
      axis.ticks.length = ggplot2::unit(2.5, "mm"),
      axis.text         = ggplot2::element_text(color = "black", size = 9),
      axis.title        = ggplot2::element_text(color = "black", size = 10),
      strip.background  = ggplot2::element_blank(),
      strip.text        = ggplot2::element_text(face = "bold", size = 10,
                                                color = "black"),
      legend.key        = ggplot2::element_blank(),
      legend.title      = ggplot2::element_text(face = "bold", size = 9.5),
      legend.text       = ggplot2::element_text(size = 9),
      plot.title        = ggplot2::element_text(face = "bold", size = 12),
      plot.subtitle     = ggplot2::element_text(size = 8, color = "grey30")
    )
}


# Shared scales: x in days, y linear with the cap as the top limit when set.
.tm_spider_scales <- function(measurement_data, colors, cap_volume_mm3) {
  y_limits <- if (!is.null(cap_volume_mm3)) {
    c(0, cap_volume_mm3 * 1.025)
  } else {
    NULL
  }

  out <- list(
    ggplot2::scale_x_continuous(
      name = "Day post tumor injection",
      expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ),
    ggplot2::scale_y_continuous(
      name = "Tumor Volume (mm3)",
      limits = y_limits,
      expand = ggplot2::expansion(mult = c(0, 0.02))
    )
  )

  if (!is.null(colors)) {
    out <- c(out, list(
      ggplot2::scale_color_manual(values = colors, name = "Treatment")
    ))
  }

  out
}


# Dotted endpoint line + treatment-start verticals.
.tm_spider_reference_layers <- function(cap_volume_mm3, start_days) {
  layers <- list()

  if (!is.null(cap_volume_mm3)) {
    layers <- c(layers, list(
      ggplot2::geom_hline(
        yintercept = cap_volume_mm3,
        linetype = "dotted",
        color = "grey40",
        linewidth = 0.5
      )
    ))
  }

  if (!is.null(start_days) && nrow(start_days) > 0L) {
    layers <- c(layers, list(
      ggplot2::geom_vline(
        data = start_days,
        ggplot2::aes(xintercept = .data$treatment_start_day),
        linetype = "dotted",
        color = "grey40",
        linewidth = 0.5
      )
    ))
  }

  layers
}


# Strip labels "treatment (n = k)" with names re-attached (paste0 drops
# them, and an unnamed vector silently breaks labeller()).
.tm_spider_strip_labels <- function(measurement_data) {
  n_by_treatment <- tapply(
    measurement_data$animal_id,
    measurement_data$treatment,
    function(v) length(unique(v))
  )

  levels_now <- levels(measurement_data$treatment)

  stats::setNames(
    paste0(levels_now, "  (n = ", n_by_treatment[levels_now], ")"),
    levels_now
  )
}


# =========================================================================
# PUBLIC R6 METHODS
# =========================================================================

.tm_spider_public_methods <- list(

  #' @description Spider Plot of Individual Tumors, All Treatments
  #'
  #' One panel: one thin line per tumor trajectory, colored by treatment,
  #' with a dotted horizontal endpoint line at `cap_volume_mm3` and dotted
  #' verticals at the (possibly staggered) treatment start days. Publication
  #' ("Picture1") style: no grid, left/bottom axis lines only.
  #'
  #' @param study_start_date Study Day 0 date (ordinarily the inoculation
  #'   date), in YYYY-MM-DD format.
  #' @param cap_volume_mm3 Optional tumor-volume cap. When set, volumes are
  #'   clamped at it for display and a dotted endpoint line is drawn there.
  #'   `NULL` omits both.
  #' @param treatment_order Optional character vector of treatment
  #'   descriptions (the displayed labels) defining display order. When
  #'   `NULL`, treatments are ordered by group name (g1, g2, ...).
  #' @param exclude_animal_ids Optional animal IDs to exclude.
  #' @param require_treatment Logical; if `TRUE` (default), only animals with
  #'   a treatment assignment are plotted.
  #' @param show_treatment_start Logical; if `TRUE` (default), draw dotted
  #'   verticals at treatment start days.
  #' @param font_family Base font family for the plot.
  #'
  #' @return A ggplot object; the plotting data are in
  #'   `attr(plot, "plot_data")`.
  #'
  #' @examples
  #' \dontrun{
  #' study$plot_spider_tumors(
  #'   study_start_date = "2026-11-19",
  #'   cap_volume_mm3 = 2000
  #' )
  #' }
  plot_spider_tumors = function(
    study_start_date,
    cap_volume_mm3 = NULL,
    treatment_order = NULL,
    exclude_animal_ids = NULL,
    require_treatment = TRUE,
    show_treatment_start = TRUE,
    font_family = "Helvetica"
  ) {
    .tm_plot_require_ggplot2()
    show_treatment_start <- .tm_spider_validate_logical(
      show_treatment_start,
      "show_treatment_start"
    )

    data <- .tm_spider_measurement_data(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      treatment_order = treatment_order,
      exclude_animal_ids = exclude_animal_ids,
      require_treatment = require_treatment
    )

    colors <- .tm_spider_colors(levels(data$treatment))
    starts <- if (isTRUE(show_treatment_start)) {
      .tm_spider_start_days(data)
    } else {
      NULL
    }

    plot <- ggplot2::ggplot(
      data,
      ggplot2::aes(
        x = .data$day,
        y = .data$plot_volume_mm3,
        color = .data$treatment,
        group = .data$plot_series
      )
    ) +
      .tm_spider_reference_layers(cap_volume_mm3, starts) +
      ggplot2::geom_line(linewidth = 0.45, alpha = 0.85) +
      .tm_spider_scales(data, colors, cap_volume_mm3) +
      ggplot2::labs(
        title = "Tumor growth spider plot",
        subtitle = paste0(
          length(unique(data$animal_id)), " mice, one line per tumor; ",
          "dotted horizontal = ",
          if (is.null(cap_volume_mm3)) "none" else
            paste0(cap_volume_mm3, " mm3 endpoint"),
          "; dotted vertical = treatment start."
        )
      ) +
      .tm_spider_theme(font_family) +
      ggplot2::theme(legend.position = "right")

    attr(plot, "plot_data") <- data
    plot
  },


  #' @description Spider Plot Faceted by Treatment
  #'
  #' The same spider plot split into one panel per treatment (Picture1
  #' multi-panel style). Each strip names the treatment and its mouse count;
  #' lines within a panel use that treatment's palette color.
  #'
  #' @inheritParams plot_spider_tumors
  #' @param ncol Number of facet columns.
  #'
  #' @return A ggplot object; the plotting data are in
  #'   `attr(plot, "plot_data")`.
  #'
  #' @examples
  #' \dontrun{
  #' study$plot_spider_tumors_faceted(
  #'   study_start_date = "2026-11-19",
  #'   cap_volume_mm3 = 2000
  #' )
  #' }
  plot_spider_tumors_faceted = function(
    study_start_date,
    cap_volume_mm3 = NULL,
    treatment_order = NULL,
    exclude_animal_ids = NULL,
    require_treatment = TRUE,
    show_treatment_start = TRUE,
    ncol = 4L,
    font_family = "Helvetica"
  ) {
    .tm_plot_require_ggplot2()
    show_treatment_start <- .tm_spider_validate_logical(
      show_treatment_start,
      "show_treatment_start"
    )

    if (
      length(ncol) != 1L ||
        is.na(ncol) ||
        !is.finite(ncol) ||
        ncol < 1 ||
        ncol != as.integer(ncol)
    ) {
      stop("`ncol` must be one positive integer.", call. = FALSE)
    }

    data <- .tm_spider_measurement_data(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      treatment_order = treatment_order,
      exclude_animal_ids = exclude_animal_ids,
      require_treatment = require_treatment
    )

    colors <- .tm_spider_colors(levels(data$treatment))
    starts <- if (isTRUE(show_treatment_start)) {
      .tm_spider_start_days(data)
    } else {
      NULL
    }

    plot <- ggplot2::ggplot(
      data,
      ggplot2::aes(
        x = .data$day,
        y = .data$plot_volume_mm3,
        color = .data$treatment,
        group = .data$plot_series
      )
    ) +
      .tm_spider_reference_layers(cap_volume_mm3, starts) +
      ggplot2::geom_line(linewidth = 0.45, alpha = 0.85) +
      ggplot2::facet_wrap(
        "treatment",
        labeller = ggplot2::labeller(
          treatment = .tm_spider_strip_labels(data)
        ),
        ncol = as.integer(ncol)
      ) +
      .tm_spider_scales(data, colors, cap_volume_mm3) +
      ggplot2::labs(
        title = "Tumor growth spider plots by treatment",
        subtitle = paste0(
          length(unique(data$animal_id)),
          " mice; dotted horizontal = ",
          if (is.null(cap_volume_mm3)) "none" else
            paste0(cap_volume_mm3, " mm3 endpoint"),
          "; dotted vertical = treatment start."
        )
      ) +
      .tm_spider_theme(font_family) +
      ggplot2::theme(legend.position = "none")

    attr(plot, "plot_data") <- data
    plot
  },


  #' @description Median Tumor Growth Curves per Treatment
  #'
  #' Per-treatment median tumor volume per measurement day with an IQR band
  #' (Picture1 style). A summary, not an exclusion: every mouse contributes
  #' to every point, and non-responders remain visible inside the IQR.
  #' Set `facet_by_treatment = FALSE` for one panel with all treatment
  #' median lines and a legend.
  #'
  #' @inheritParams plot_spider_tumors
  #' @param ncol Number of facet columns (used when faceting).
  #' @param facet_by_treatment Logical; if `TRUE` (default), one panel per
  #'   treatment; if `FALSE`, all median lines in a single panel.
  #' @param show_iqr Logical; if `TRUE` (default), draw the IQR band
  #'   (single-panel view only).
  #'
  #' @return A ggplot object; the summary is in `attr(plot, "plot_data")`
  #'   and the underlying measurements in `attr(plot, "individual_data")`.
  #'
  #' @examples
  #' \dontrun{
  #' study$plot_spider_median(
  #'   study_start_date = "2026-11-19",
  #'   cap_volume_mm3 = 2000
  #' )
  #'
  #' study$plot_spider_median(
  #'   study_start_date = "2026-11-19",
  #'   cap_volume_mm3 = 2000,
  #'   facet_by_treatment = FALSE
  #' )
  #' }
  plot_spider_median = function(
    study_start_date,
    cap_volume_mm3 = NULL,
    treatment_order = NULL,
    exclude_animal_ids = NULL,
    require_treatment = TRUE,
    show_treatment_start = TRUE,
    ncol = 4L,
    facet_by_treatment = TRUE,
    show_iqr = TRUE,
    font_family = "Helvetica"
  ) {
    .tm_plot_require_ggplot2()
    show_treatment_start <- .tm_spider_validate_logical(
      show_treatment_start,
      "show_treatment_start"
    )
    facet_by_treatment <- .tm_spider_validate_logical(
      facet_by_treatment,
      "facet_by_treatment"
    )
    show_iqr <- .tm_spider_validate_logical(show_iqr, "show_iqr")

    if (
      length(ncol) != 1L ||
        is.na(ncol) ||
        !is.finite(ncol) ||
        ncol < 1 ||
        ncol != as.integer(ncol)
    ) {
      stop("`ncol` must be one positive integer.", call. = FALSE)
    }

    data <- .tm_spider_measurement_data(
      project = self,
      study_start_date = study_start_date,
      cap_volume_mm3 = cap_volume_mm3,
      treatment_order = treatment_order,
      exclude_animal_ids = exclude_animal_ids,
      require_treatment = require_treatment
    )

    summary <- .tm_spider_median_data(data)
    summary$treatment <- factor(summary$treatment,
                                levels = levels(data$treatment))

    colors <- .tm_spider_colors(levels(summary$treatment))
    starts <- if (isTRUE(show_treatment_start)) {
      .tm_spider_start_days(data)
    } else {
      NULL
    }

    plot <- ggplot2::ggplot(
      summary,
      ggplot2::aes(
        x = .data$day,
        y = .data$median_volume_mm3,
        color = .data$treatment,
        group = .data$treatment
      )
    ) +
      .tm_spider_reference_layers(cap_volume_mm3, starts)

    if (isTRUE(show_iqr) && !isTRUE(facet_by_treatment)) {
      plot <- plot + ggplot2::geom_ribbon(
        ggplot2::aes(ymin = .data$q25, ymax = .data$q75,
                     fill = .data$treatment),
        alpha = 0.15,
        color = NA
      )
    }

    plot <- plot +
      ggplot2::geom_line(linewidth = 0.9)

    if (isTRUE(facet_by_treatment)) {
      plot <- plot + ggplot2::facet_wrap(
        "treatment",
        labeller = ggplot2::labeller(
          treatment = .tm_spider_strip_labels(data)
        ),
        ncol = as.integer(ncol)
      ) + ggplot2::theme(legend.position = "none")
    } else {
      plot <- plot + ggplot2::theme(legend.position = "right")

      if (!is.null(colors)) {
        plot <- plot + ggplot2::scale_fill_manual(values = colors,
                                                  guide = "none")
      }
    }

    plot <- plot +
      .tm_spider_scales(data, colors, cap_volume_mm3) +
      ggplot2::labs(
        y = "Tumor Volume (mm3, median)",
        title = "Median tumor growth per treatment",
        subtitle = paste0(
          "median",
          if (isTRUE(show_iqr) && !isTRUE(facet_by_treatment))
            " with IQR band" else "",
          ", all ", length(unique(data$animal_id)),
          " treated mice included (nothing excluded)."
        )
      ) +
      .tm_spider_theme(font_family)

    attr(plot, "plot_data") <- summary
    attr(plot, "individual_data") <- data
    plot
  }

)
