#' Plotting Shiny Module UI
#'
#' Interactive tumor-growth and survival visualizations for the active
#' experiment. Includes access to plot-ready data and an optional custom
#' ggplot panel for trusted users.
#'
#' @param id Shiny module identifier.
#' @param allow_custom_code Logical. If `TRUE`, show the custom R/ggplot
#'   code editor. The code runs **on the server with the server's
#'   permissions**, so only enable this when everyone who can reach the app
#'   is trusted. Default `FALSE`.
#'
#' @return A Shiny tag list.
#' @export
plotting_ui <- function(id, allow_custom_code = FALSE) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        width = 3,

        shiny::wellPanel(
          shiny::h4("Plot settings"),

          shiny::tags$p(
            shiny::tags$strong("Active experiment: "),
            shiny::textOutput(
              outputId = ns("active_experiment_id"),
              inline = TRUE
            )
          ),

          shiny::hr(),

          shiny::h5("Treatment groups in this experiment"),

          DT::DTOutput(ns("treatment_groups_table")),

          shiny::hr(),

          shiny::dateInput(
            inputId = ns("study_start_date"),
            label = "Study Day 0 / inoculation date",
            value = Sys.Date(),
            format = "yyyy-mm-dd"
          ),

          shiny::checkboxInput(
            inputId = ns("use_cap_volume"),
            label = "Show tumor-volume cap",
            value = TRUE
          ),

          shiny::conditionalPanel(
            condition = paste0(
              "input['", ns("use_cap_volume"), "']"
            ),

            shiny::numericInput(
              inputId = ns("cap_volume_mm3"),
              label = "Tumor-volume cap (mm\u00b3)",
              value = 1000,
              min = 1,
              step = 50
            )
          ),

          shiny::hr(),

          shiny::selectizeInput(
            inputId = ns("treatment_order"),
            label = "Treatment groups to include and plot order",
            choices = character(0),
            multiple = TRUE,
            options = list(
              plugins = list("remove_button"),
              placeholder = "Leave empty to include all treatments"
            )
          ),

          shiny::tags$p(
            class = "text-muted small",
            "Selected treatment groups are used in the displayed order ",
            "for filtering, facets, legends, and summaries."
          ),

          shiny::actionButton(
            inputId = ns("select_all_treatments"),
            label = "Select all treatment groups",
            icon = shiny::icon("check")
          ),

          shiny::hr(),

          shiny::selectizeInput(
            inputId = ns("exclude_animal_ids"),
            label = "Exclude animal IDs (optional)",
            choices = character(0),
            multiple = TRUE,
            options = list(
              plugins = list("remove_button"),
              placeholder = "No animals excluded"
            )
          ),

          shiny::hr(),

          shiny::actionButton(
            inputId = ns("refresh_plot_choices"),
            label = "Refresh data and choices",
            icon = shiny::icon("rotate")
          ),

          shiny::br(),
          shiny::br(),

          shiny::p(
            class = "text-muted small",
            "All plots use records from the currently active experiment. ",
            "Study Day 0 is ordinarily the experiment inoculation date."
          )
        )
      ),

      shiny::column(
        width = 9,

        shiny::tabsetPanel(
          id = ns("plot_tabs"),

          # ================================================================
          # Individual tumors
          # ================================================================
          shiny::tabPanel(
            title = "Individual tumors",

            shiny::br(),

            shiny::fluidRow(
              shiny::column(
                width = 4,

                shiny::selectInput(
                  inputId = ns("individual_facet_by"),
                  label = "Facet by",
                  choices = c(
                    "Treatment" = "treatment",
                    "Treatment group code" = "treatment_group",
                    "Animal ID" = "animal_id",
                    "Cage ID" = "cage_id",
                    "Sex" = "sex",
                    "Species" = "species"
                  ),
                  selected = "treatment"
                )
              ),

              shiny::column(
                width = 4,

                shiny::numericInput(
                  inputId = ns("individual_ncol"),
                  label = "Facet columns",
                  value = 4,
                  min = 1,
                  max = 12,
                  step = 1
                )
              ),

              shiny::column(
                width = 4,

                shiny::checkboxInput(
                  inputId = ns("individual_free_y"),
                  label = "Use independent y-axis per facet",
                  value = FALSE
                ),

                shiny::checkboxInput(
                  inputId = ns("individual_show_points"),
                  label = "Show measurement points",
                  value = TRUE
                ),

                shiny::checkboxInput(
                  inputId = ns("individual_show_animal_ids"),
                  label = "Label final animal measurements",
                  value = TRUE
                )
              )
            ),

            shiny::hr(),

            shiny::plotOutput(
              outputId = ns("individual_plot"),
              height = "750px"
            ),

            shiny::hr(),

            shiny::downloadButton(
              outputId = ns("download_individual_data"),
              label = "Download individual plot data (CSV)"
            )
          ),

          # ================================================================
          # Treatment-level growth curves
          # ================================================================
          shiny::tabPanel(
            title = "Tumor growth by treatment",

            shiny::br(),

            shiny::fluidRow(
              shiny::column(
                width = 4,

                shiny::selectInput(
                  inputId = ns("group_summary"),
                  label = "Group summary",
                  choices = c(
                    "Mean" = "mean",
                    "Median" = "median"
                  ),
                  selected = "mean"
                )
              ),

              shiny::column(
                width = 4,

                shiny::selectInput(
                  inputId = ns("group_error_bar"),
                  label = "Error bars",
                  choices = c(
                    "SEM" = "sem",
                    "Standard deviation" = "sd",
                    "None" = "none"
                  ),
                  selected = "sem"
                )
              ),

              shiny::column(
                width = 4,

                shiny::checkboxInput(
                  inputId = ns("group_show_individuals"),
                  label = "Show faint individual trajectories",
                  value = FALSE
                )
              )
            ),

            shiny::hr(),

            shiny::plotOutput(
              outputId = ns("group_plot"),
              height = "700px"
            ),

            shiny::hr(),

            shiny::h4("Treatment-level summary data"),

            DT::DTOutput(ns("group_summary_table")),

            shiny::br(),

            shiny::downloadButton(
              outputId = ns("download_group_summary"),
              label = "Download group summary (CSV)"
            )
          ),

          # ================================================================
          # LOCF
          # ================================================================
          shiny::tabPanel(
            title = "LOCF sensitivity",

            shiny::br(),

            shiny::tags$p(
              class = "text-warning",
              shiny::tags$strong("Sensitivity analysis only. "),
              "LOCF carries a final observed tumor volume forward to later ",
              "scheduled study days and should not replace observed-data plots."
            ),

            shiny::fluidRow(
              shiny::column(
                width = 4,

                shiny::selectInput(
                  inputId = ns("locf_summary"),
                  label = "Group summary",
                  choices = c(
                    "Mean" = "mean",
                    "Median" = "median"
                  ),
                  selected = "mean"
                ),

                shiny::selectInput(
                  inputId = ns("locf_error_bar"),
                  label = "Error bars",
                  choices = c(
                    "SEM" = "sem",
                    "Standard deviation" = "sd",
                    "None" = "none"
                  ),
                  selected = "sem"
                )
              ),

              shiny::column(
                width = 4,

                shiny::checkboxInput(
                  inputId = ns("locf_use_observed_days"),
                  label = "Use observed measurement days",
                  value = TRUE
                ),

                shiny::conditionalPanel(
                  condition = paste0(
                    "!input['", ns("locf_use_observed_days"), "']"
                  ),

                  shiny::textInput(
                    inputId = ns("locf_schedule_days"),
                    label = "Scheduled study days",
                    value = "0, 4, 7, 11, 14",
                    placeholder = "For example: 0, 3, 7, 10, 14"
                  )
                ),

                shiny::numericInput(
                  inputId = ns("locf_end_day"),
                  label = "Final study day for LOCF",
                  value = 14,
                  min = 0,
                  step = 1
                )
              ),

              shiny::column(
                width = 4,

                shiny::selectizeInput(
                  inputId = ns("locf_animal_ids"),
                  label = "Carry forward selected animals",
                  choices = character(0),
                  multiple = TRUE,
                  options = list(
                    plugins = list("remove_button"),
                    placeholder = "Leave empty to carry forward all animals"
                  )
                ),

                shiny::checkboxInput(
                  inputId = ns("locf_show_individuals"),
                  label = "Show observed and LOCF trajectories",
                  value = FALSE
                )
              )
            ),

            shiny::hr(),

            shiny::plotOutput(
              outputId = ns("locf_plot"),
              height = "700px"
            ),

            shiny::hr(),

            shiny::h4("LOCF summary data"),

            DT::DTOutput(ns("locf_summary_table")),

            shiny::br(),

            shiny::downloadButton(
              outputId = ns("download_locf_summary"),
              label = "Download LOCF summary (CSV)"
            )
          ),

          # ================================================================
          # Survival
          # ================================================================
          shiny::tabPanel(
            title = "Survival",

            shiny::br(),

            shiny::tags$p(
              "A killed/euthanasia date on or before the censor date is an ",
              "event. Other animals are right-censored at the censor date."
            ),

            shiny::fluidRow(
              shiny::column(
                width = 4,

                shiny::dateInput(
                  inputId = ns("survival_censor_date"),
                  label = "Administrative censor date",
                  value = Sys.Date(),
                  format = "yyyy-mm-dd"
                )
              ),

              shiny::column(
                width = 4,

                shiny::checkboxInput(
                  inputId = ns("survival_show_censor_marks"),
                  label = "Show censor marks",
                  value = TRUE
                )
              ),

              shiny::column(
                width = 4,

                shiny::checkboxInput(
                  inputId = ns("survival_show_end_labels"),
                  label = "Label curve endpoints",
                  value = TRUE
                )
              )
            ),

            shiny::hr(),

            shiny::plotOutput(
              outputId = ns("survival_plot"),
              height = "700px"
            ),

            shiny::hr(),

            shiny::h4("Survival analysis data"),

            DT::DTOutput(ns("survival_data_table")),

            shiny::br(),

            shiny::downloadButton(
              outputId = ns("download_survival_data"),
              label = "Download survival data (CSV)"
            )
          ),

          # ================================================================
          # Data and custom plots
          # ================================================================
          shiny::tabPanel(
            title = "Data and custom plot",

            shiny::br(),

            shiny::fluidRow(
              shiny::column(
                width = 5,

                shiny::wellPanel(
                  shiny::h4("Plot-ready data"),

                  shiny::selectInput(
                    inputId = ns("custom_data_source"),
                    label = "Data source",
                    choices = c(
                      "Individual tumor measurements" = "individual",
                      "Treatment-level tumor summary" = "group_summary",
                      "LOCF treatment-level summary" = "locf_summary",
                      "Survival analysis data" = "survival"
                    ),
                    selected = "individual"
                  ),

                  shiny::tags$p(
                    class = "text-muted small",
                    "The displayed data are available to custom plotting ",
                    "code as a data frame named ",
                    shiny::tags$code("dat"),
                    "."
                  ),

                  shiny::downloadButton(
                    outputId = ns("download_custom_data"),
                    label = "Download displayed data (CSV)"
                  )
                )
              ),

              shiny::column(
                width = 7,

                if (isTRUE(allow_custom_code)) {
                  shiny::wellPanel(
                    shiny::h4("Custom R / ggplot code"),

                    shiny::tags$p(
                      class = "text-danger small",
                      "Warning: this code runs on the server with the ",
                      "server's permissions. Enable only for trusted users."
                    ),

                    shiny::tags$p(
                      "Enter R code that returns a ",
                      shiny::tags$code("ggplot"),
                      " object. The selected data are available as ",
                      shiny::tags$code("dat"),
                      "."
                    ),

                    shiny::textAreaInput(
                      inputId = ns("custom_plot_code"),
                      label = "Custom plot code",
                      rows = 14,
                      width = "100%",
                      value = paste(
                        "ggplot2::ggplot(",
                        "  dat,",
                        "  ggplot2::aes(",
                        "    x = day,",
                        "    y = plot_volume_mm3,",
                        "    color = treatment,",
                        "    group = plot_series",
                        "  )",
                        ") +",
                        "  ggplot2::geom_line() +",
                        "  ggplot2::geom_point() +",
                        "  ggplot2::theme_classic() +",
                        "  ggplot2::labs(",
                        "    title = 'Custom tumor-growth plot',",
                        "    x = 'Study day',",
                        "    y = 'Tumor volume (mm\u00b3)',",
                        "    color = 'Treatment'",
                        "  )",
                        sep = "\n"
                      )
                    ),

                    shiny::actionButton(
                      inputId = ns("run_custom_plot"),
                      label = "Run custom plot",
                      icon = shiny::icon("play"),
                      class = "btn-primary"
                    )
                  )
                } else {
                  shiny::wellPanel(
                    shiny::h4("Custom R / ggplot code"),

                    shiny::tags$p(
                      "The custom-code panel is disabled. The code would ",
                      "run on the server with the server's permissions, so ",
                      "it is only offered when the app is started with ",
                      shiny::tags$code("allow_custom_code = TRUE"),
                      " (see ",
                      shiny::tags$code("run_study_app()"),
                      ")."
                    )
                  )
                }
              )
            ),

            shiny::h4("Selected plot-ready data"),

            DT::DTOutput(ns("custom_data_table")),

            shiny::hr(),

            shiny::h4("Custom plot"),

            shiny::plotOutput(
              outputId = ns("custom_plot"),
              height = "750px"
            )
          )
        )
      )
    )
  )
}


#' Plotting Shiny Module Server
#'
#' @param id Shiny module identifier.
#' @param study A TumorModelProject object.
#' @param allow_custom_code Logical. Must match `plotting_ui()`. When
#'   `FALSE` (the default), submitting custom R code is refused server-side
#'   even if a client sends it.
#'
#' @return Invisibly, NULL.
#' @export
plotting_server <- function(id, study, allow_custom_code = FALSE) {
  shiny::moduleServer(
    id,
    function(input, output, session) {
      if (!inherits(study, "TumorModelProject")) {
        stop(
          "`study` must be a TumorModelProject object.",
          call. = FALSE
        )
      }

      # ---------------------------------------------------------------------
      # Helpers
      # ---------------------------------------------------------------------

      get_active_experiment_id <- function() {
        public_names <- names(study)

        if ("active_experiment_id" %in% public_names) {
          value <- study$active_experiment_id

          if (is.function(value)) {
            value <- value()
          }

          return(as.character(value))
        }

        if ("active_experiment" %in% public_names) {
          value <- study$active_experiment

          if (is.function(value)) {
            value <- value()
          }

          if (is.data.frame(value) && "experiment_id" %in% names(value)) {
            return(as.character(value$experiment_id[[1L]]))
          }

          if (is.list(value) && "experiment_id" %in% names(value)) {
            return(as.character(value$experiment_id))
          }

          return(as.character(value))
        }

        NA_character_
      }

      parse_schedule_days <- function(x) {
        x <- trimws(as.character(x))

        if (length(x) != 1L || is.na(x) || !nzchar(x)) {
          stop(
            "Enter one or more comma-separated numeric study days.",
            call. = FALSE
          )
        }

        days <- unlist(
          strsplit(x, "[,;[:space:]]+"),
          use.names = FALSE
        )

        days <- sort(unique(suppressWarnings(as.numeric(days))))

        if (
          length(days) == 0L ||
            any(is.na(days)) ||
            any(!is.finite(days))
        ) {
          stop(
            "Scheduled study days must be numbers, for example: 0, 4, 7, 11, 14.",
            call. = FALSE
          )
        }

        days
      }

      get_cap_volume <- function() {
        if (!isTRUE(input$use_cap_volume)) {
          return(NULL)
        }

        cap <- suppressWarnings(as.numeric(input$cap_volume_mm3))

        if (
          length(cap) != 1L ||
            is.na(cap) ||
            !is.finite(cap) ||
            cap <= 0
        ) {
          stop(
            "Tumor-volume cap must be a positive number.",
            call. = FALSE
          )
        }

        cap
      }

      get_treatment_order <- function() {
        value <- input$treatment_order

        if (is.null(value) || length(value) == 0L) {
          return(NULL)
        }

        as.character(value)
      }

      get_excluded_animals <- function() {
        value <- input$exclude_animal_ids

        if (is.null(value) || length(value) == 0L) {
          return(NULL)
        }

        as.character(value)
      }

      get_locf_animal_ids <- function() {
        value <- input$locf_animal_ids

        if (is.null(value) || length(value) == 0L) {
          return(NULL)
        }

        as.character(value)
      }

      get_locf_schedule_days <- function() {
        if (isTRUE(input$locf_use_observed_days)) {
          return(NULL)
        }

        parse_schedule_days(input$locf_schedule_days)
      }

      # ---------------------------------------------------------------------
      # Experiment and treatment-group displays
      # ---------------------------------------------------------------------

      output$active_experiment_id <- shiny::renderText({
        experiment_id <- tryCatch(
          get_active_experiment_id(),
          error = function(e) NA_character_
        )

        if (
          length(experiment_id) != 1L ||
            is.na(experiment_id) ||
            !nzchar(trimws(experiment_id))
        ) {
          "No active experiment selected"
        } else {
          experiment_id
        }
      })

      output$treatment_groups_table <- DT::renderDT({
        groups <- study$treatment_groups()

        if (nrow(groups) == 0L) {
          groups <- data.frame(
            message = "No treatment groups are defined for this experiment.",
            stringsAsFactors = FALSE
          )
        } else {
          preferred_columns <- c(
            "group_name",
            "description",
            "notes"
          )

          columns <- intersect(preferred_columns, names(groups))

          if (length(columns) > 0L) {
            groups <- groups[, columns, drop = FALSE]
          }
        }

        DT::datatable(
          groups,
          rownames = FALSE,
          selection = "none",
          options = list(
            dom = "t",
            pageLength = 10,
            scrollX = TRUE,
            autoWidth = TRUE
          )
        )
      })

      # ---------------------------------------------------------------------
      # Refresh selection choices for the active experiment
      # ---------------------------------------------------------------------

      refresh_plot_choices <- function() {
        animals <- study$animals()
        groups <- study$treatment_groups()
        measurements <- study$tumor_measurements()

        animal_ids <- character(0)

        if (
          is.data.frame(animals) &&
          nrow(animals) > 0L &&
          "animal_id" %in% names(animals)
        ) {
          animal_ids <- sort(unique(as.character(animals$animal_id)))

          animal_ids <- animal_ids[
            !is.na(animal_ids) & nzchar(animal_ids)
          ]
        }

        # Values are treatment descriptions because those are what the
        # existing plotting API uses in treatment_order. Names display both
        # the treatment-group code and its readable description.
        treatment_choices <- character(0)

        if (
          is.data.frame(groups) &&
          nrow(groups) > 0L &&
          "group_name" %in% names(groups)
        ) {
          group_codes <- trimws(as.character(groups$group_name))

          if ("description" %in% names(groups)) {
            treatment_values <- trimws(as.character(groups$description))
          } else {
            treatment_values <- group_codes
          }

          missing_description <- is.na(treatment_values) |
            !nzchar(treatment_values)

          treatment_values[missing_description] <- group_codes[
            missing_description
          ]

          keep <- !is.na(group_codes) &
            nzchar(group_codes) &
            !is.na(treatment_values) &
            nzchar(treatment_values)

          group_codes <- group_codes[keep]
          treatment_values <- treatment_values[keep]

          treatment_choices <- stats::setNames(
            treatment_values,
            paste0(group_codes, ": ", treatment_values)
          )

          treatment_choices <- treatment_choices[
            !duplicated(unname(treatment_choices))
          ]
        }

        current_treatments <- input$treatment_order
        current_treatments <- current_treatments[
          current_treatments %in% unname(treatment_choices)
        ]

        current_excluded <- input$exclude_animal_ids
        current_excluded <- current_excluded[
          current_excluded %in% animal_ids
        ]

        current_locf <- input$locf_animal_ids
        current_locf <- current_locf[
          current_locf %in% animal_ids
        ]

        shiny::updateSelectizeInput(
          session = session,
          inputId = "treatment_order",
          choices = treatment_choices,
          selected = current_treatments,
          server = TRUE
        )

        shiny::updateSelectizeInput(
          session = session,
          inputId = "exclude_animal_ids",
          choices = animal_ids,
          selected = current_excluded,
          server = TRUE
        )

        shiny::updateSelectizeInput(
          session = session,
          inputId = "locf_animal_ids",
          choices = animal_ids,
          selected = current_locf,
          server = TRUE
        )

        # Measurement dates provide convenient initial defaults.
        if (!is.data.frame(measurements) || nrow(measurements) == 0L) {
          return(invisible(NULL))
        }

        measurement_dates <- NULL

        if ("measurement_date" %in% names(measurements)) {
          measurement_dates <- suppressWarnings(
            as.Date(measurements$measurement_date)
          )
        } else if ("observation_date" %in% names(measurements)) {
          measurement_dates <- suppressWarnings(
            as.Date(measurements$observation_date)
          )
        }

        if (is.null(measurement_dates)) {
          return(invisible(NULL))
        }

        measurement_dates <- measurement_dates[!is.na(measurement_dates)]

        if (length(measurement_dates) == 0L) {
          return(invisible(NULL))
        }

        first_date <- min(measurement_dates)
        last_date <- max(measurement_dates)

        observed_days <- sort(unique(as.integer(
          measurement_dates - first_date
        )))

        shiny::updateDateInput(
          session,
          "study_start_date",
          value = first_date
        )

        shiny::updateDateInput(
          session,
          "survival_censor_date",
          value = last_date
        )

        shiny::updateNumericInput(
          session,
          "locf_end_day",
          value = max(observed_days)
        )

        shiny::updateTextInput(
          session,
          "locf_schedule_days",
          value = paste(observed_days, collapse = ", ")
        )

        invisible(NULL)
      }

      shiny::observeEvent(
        input$refresh_plot_choices,
        refresh_plot_choices(),
        ignoreInit = FALSE
      )

      shiny::observeEvent(input$select_all_treatments, {
        groups <- study$treatment_groups()

        if (
          nrow(groups) == 0L ||
          !"group_name" %in% names(groups)
        ) {
          return()
        }

        group_codes <- trimws(as.character(groups$group_name))

        if ("description" %in% names(groups)) {
          treatments <- trimws(as.character(groups$description))
        } else {
          treatments <- group_codes
        }

        missing_description <- is.na(treatments) |
          !nzchar(treatments)

        treatments[missing_description] <- group_codes[
          missing_description
        ]

        treatments <- unique(treatments[
          !is.na(treatments) & nzchar(treatments)
        ])

        shiny::updateSelectizeInput(
          session,
          "treatment_order",
          selected = treatments,
          server = TRUE
        )
      })

      # ---------------------------------------------------------------------
      # Plot-ready data
      # ---------------------------------------------------------------------

      tumor_plot_data <- shiny::reactive({
        shiny::req(input$study_start_date)

        study$data_tumor_plot(
          study_start_date = as.character(input$study_start_date),
          treatment_order = get_treatment_order(),
          exclude_animal_ids = get_excluded_animals(),
          cap_volume_mm3 = get_cap_volume()
        )
      })

      survival_plot_data <- shiny::reactive({
        shiny::req(
          input$study_start_date,
          input$survival_censor_date
        )

        study$data_survival(
          study_start_date = as.character(input$study_start_date),
          censor_date = as.character(input$survival_censor_date),
          treatment_order = get_treatment_order(),
          exclude_animal_ids = get_excluded_animals()
        )
      })

      # ---------------------------------------------------------------------
      # Individual tumors
      # ---------------------------------------------------------------------

      output$individual_plot <- shiny::renderPlot({
        tryCatch(
          {
            study$plot_individual_tumors(
              study_start_date = as.character(input$study_start_date),
              treatment_order = get_treatment_order(),
              exclude_animal_ids = get_excluded_animals(),
              cap_volume_mm3 = get_cap_volume(),
              ncol = input$individual_ncol,
              facet_by = input$individual_facet_by,
              show_points = isTRUE(input$individual_show_points),
              show_animal_ids = isTRUE(
                input$individual_show_animal_ids
              ),
              free_y = isTRUE(input$individual_free_y)
            )
          },
          error = function(e) {
            shiny::validate(shiny::need(FALSE, conditionMessage(e)))
          }
        )
      })

      output$download_individual_data <- shiny::downloadHandler(
        filename = function() {
          paste0("individual_tumor_plot_data_", Sys.Date(), ".csv")
        },
        content = function(file) {
          utils::write.csv(
            tumor_plot_data(),
            file,
            row.names = FALSE,
            na = ""
          )
        }
      )

      # ---------------------------------------------------------------------
      # Group tumor-growth plot
      # ---------------------------------------------------------------------

      group_plot <- shiny::reactive({
        study$plot_tumor_groups(
          study_start_date = as.character(input$study_start_date),
          treatment_order = get_treatment_order(),
          exclude_animal_ids = get_excluded_animals(),
          cap_volume_mm3 = get_cap_volume(),
          summary = input$group_summary,
          error_bar = input$group_error_bar,
          show_individuals = isTRUE(input$group_show_individuals)
        )
      })

      group_summary_data <- shiny::reactive({
        attr(group_plot(), "plot_data")
      })

      output$group_plot <- shiny::renderPlot({
        tryCatch(
          group_plot(),
          error = function(e) {
            shiny::validate(shiny::need(FALSE, conditionMessage(e)))
          }
        )
      })

      output$group_summary_table <- DT::renderDT({
        DT::datatable(
          group_summary_data(),
          rownames = FALSE,
          options = list(pageLength = 25, scrollX = TRUE)
        )
      })

      output$download_group_summary <- shiny::downloadHandler(
        filename = function() {
          paste0("tumor_growth_group_summary_", Sys.Date(), ".csv")
        },
        content = function(file) {
          utils::write.csv(
            group_summary_data(),
            file,
            row.names = FALSE,
            na = ""
          )
        }
      )

      # ---------------------------------------------------------------------
      # LOCF plot
      # ---------------------------------------------------------------------

      locf_plot <- shiny::reactive({
        study$plot_tumor_groups_locf(
          study_start_date = as.character(input$study_start_date),
          treatment_order = get_treatment_order(),
          exclude_animal_ids = get_excluded_animals(),
          cap_volume_mm3 = get_cap_volume(),
          summary = input$locf_summary,
          error_bar = input$locf_error_bar,
          show_individuals = isTRUE(input$locf_show_individuals),
          schedule_days = get_locf_schedule_days(),
          end_day = input$locf_end_day,
          carry_forward_animal_ids = get_locf_animal_ids()
        )
      })

      locf_summary_data <- shiny::reactive({
        attr(locf_plot(), "plot_data")
      })

      output$locf_plot <- shiny::renderPlot({
        tryCatch(
          locf_plot(),
          error = function(e) {
            shiny::validate(shiny::need(FALSE, conditionMessage(e)))
          }
        )
      })

      output$locf_summary_table <- DT::renderDT({
        DT::datatable(
          locf_summary_data(),
          rownames = FALSE,
          options = list(pageLength = 25, scrollX = TRUE)
        )
      })

      output$download_locf_summary <- shiny::downloadHandler(
        filename = function() {
          paste0("tumor_growth_locf_summary_", Sys.Date(), ".csv")
        },
        content = function(file) {
          utils::write.csv(
            locf_summary_data(),
            file,
            row.names = FALSE,
            na = ""
          )
        }
      )

      # ---------------------------------------------------------------------
      # Survival plot
      # ---------------------------------------------------------------------

      output$survival_plot <- shiny::renderPlot({
        tryCatch(
          {
            study$plot_survival(
              study_start_date = as.character(input$study_start_date),
              censor_date = as.character(input$survival_censor_date),
              treatment_order = get_treatment_order(),
              exclude_animal_ids = get_excluded_animals(),
              show_censor_marks = isTRUE(
                input$survival_show_censor_marks
              ),
              show_end_labels = isTRUE(
                input$survival_show_end_labels
              )
            )
          },
          error = function(e) {
            shiny::validate(shiny::need(FALSE, conditionMessage(e)))
          }
        )
      })

      output$survival_data_table <- DT::renderDT({
        DT::datatable(
          survival_plot_data(),
          rownames = FALSE,
          options = list(pageLength = 25, scrollX = TRUE)
        )
      })

      output$download_survival_data <- shiny::downloadHandler(
        filename = function() {
          paste0("survival_analysis_data_", Sys.Date(), ".csv")
        },
        content = function(file) {
          utils::write.csv(
            survival_plot_data(),
            file,
            row.names = FALSE,
            na = ""
          )
        }
      )

      # ---------------------------------------------------------------------
      # Data and custom plot tab
      # ---------------------------------------------------------------------

      custom_data <- shiny::reactive({
        switch(
          input$custom_data_source,

          individual = tumor_plot_data(),

          group_summary = group_summary_data(),

          locf_summary = locf_summary_data(),

          survival = survival_plot_data(),

          stop("Unknown custom data source.", call. = FALSE)
        )
      })

      output$custom_data_table <- DT::renderDT({
        DT::datatable(
          custom_data(),
          rownames = FALSE,
          options = list(
            pageLength = 25,
            lengthMenu = c(10, 25, 50, 100),
            scrollX = TRUE,
            autoWidth = TRUE
          )
        )
      })

      output$download_custom_data <- shiny::downloadHandler(
        filename = function() {
          paste0(
            "tumor_model_",
            input$custom_data_source,
            "_",
            Sys.Date(),
            ".csv"
          )
        },
        content = function(file) {
          utils::write.csv(
            custom_data(),
            file,
            row.names = FALSE,
            na = ""
          )
        }
      )

      # This intentionally permits interactive R code for trusted users,
      # but only when the app was explicitly started with
      # allow_custom_code = TRUE. The final expression must return a ggplot
      # object.
      custom_plot_object <- shiny::eventReactive(
        input$run_custom_plot,
        {
          shiny::validate(
            shiny::need(
              isTRUE(allow_custom_code),
              paste(
                "Custom R code is disabled. Start the app with",
                "`run_study_app(study, allow_custom_code = TRUE)`",
                "to enable it for trusted users."
              )
            )
          )

          dat <- custom_data()

          if (nrow(dat) == 0L) {
            stop(
              "The selected data source has no rows after filtering.",
              call. = FALSE
            )
          }

          code <- input$custom_plot_code

          if (
            length(code) != 1L ||
            is.na(code) ||
            !nzchar(trimws(code))
          ) {
            stop(
              "Enter R code that returns a ggplot object.",
              call. = FALSE
            )
          }

          plot_environment <- new.env(parent = globalenv())

          plot_environment$dat <- dat

          result <- eval(
            parse(text = code),
            envir = plot_environment
          )

          if (!inherits(result, "ggplot")) {
            stop(
              paste(
                "The custom code must return a ggplot object.",
                "Ensure the final expression is the plot to display."
              ),
              call. = FALSE
            )
          }

          result
        },
        ignoreInit = TRUE
      )

      output$custom_plot <- shiny::renderPlot({
        tryCatch(
          {
            shiny::req(custom_plot_object())
            custom_plot_object()
          },
          error = function(e) {
            shiny::validate(shiny::need(FALSE, conditionMessage(e)))
          }
        )
      })

      invisible(NULL)
    }
  )
}