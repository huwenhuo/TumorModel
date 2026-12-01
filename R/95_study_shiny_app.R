#' Tumor Model Study Shiny Application UI
#'
#' @param allow_custom_code Logical passed to the plotting module.
#'
#' @return A Shiny UI object.
#' @keywords internal
study_app_ui <- function(allow_custom_code = FALSE) {
  shiny::tagList(
    shiny::tags$head(
      shiny::tags$style(
        shiny::HTML(
          "
          .study-app-stop-button {
            position: fixed;
            top: 8px;
            right: 16px;
            z-index: 2000;
          }

          .study-app-stop-button .btn {
            color: #ffffff;
          }
          "
        )
      )
    ),

    shiny::div(
      class = "study-app-stop-button",

      shiny::actionButton(
        inputId = "stop_app",
        label = "Stop app",
        icon = shiny::icon("power-off"),
        class = "btn-danger"
      )
    ),

    shiny::navbarPage(
      title = "Tumor Model Study",
      id = "study_navigation",

      shiny::tabPanel(
        title = "Animals and tumors",
        value = "animals",

        animal_roster_ui("animal_roster")
      ),

      shiny::tabPanel(
        title = "Drugs and products",
        value = "drugs",

        drug_catalog_ui("drug_catalog")
      ),

      shiny::tabPanel(
        title = "Animal treatments",
        value = "treatments",

        treatment_admin_ui("treatment_admin")
      ),

      shiny::tabPanel(
        title = "Plots and analysis",
        value = "plots",
      
        plotting_ui("plotting", allow_custom_code = allow_custom_code)
      )
        
    )
  )
}
#' Tumor Model Study Shiny Application Server
#'
#' @param input Shiny input object.
#' @param output Shiny output object.
#' @param session Shiny session object.
#' @param study A TumorModelProject object.
#' @param allow_custom_code Logical passed to the plotting module.
#'
#' @return Invisibly, NULL.
#' @keywords internal
study_app_server <- function(
  input,
  output,
  session,
  study,
  allow_custom_code = FALSE
) {
  if (!inherits(study, "TumorModelProject")) {
    stop(
      "`study` must be a TumorModelProject object.",
      call. = FALSE
    )
  }

  # Existing animal/tumor/measurement module.
  animal_roster_server(
    id = "animal_roster",
    study = study
  )

  drug_catalog_server(
    id = "drug_catalog",
    study = study
  )

  treatment_admin_server(
    id = "treatment_admin",
    study = study
  )

  plotting_server(
    id = "plotting",
    study = study,
    allow_custom_code = allow_custom_code
  )
    
  shiny::observeEvent(input$stop_app, {
    shiny::showModal(
      shiny::modalDialog(
        title = "Close this app session?",

        shiny::tags$p(
          "This closes your current Tumor Model Study session."
        ),

        shiny::tags$p(
          class = "text-muted small",
          "The R process serving the app keeps running for other sessions; ",
          "to stop it for everyone, interrupt the R session that called ",
          shiny::tags$code("run_study_app()"),
          " (Esc) or kill its job."
        ),

        footer = shiny::tagList(
          shiny::modalButton("Cancel"),

          shiny::actionButton(
            inputId = "confirm_stop_app",
            label = "Close session",
            icon = shiny::icon("power-off"),
            class = "btn-danger"
          )
        )
      )
    )
  })

  # shiny::stopApp() cannot stop an app bound with shinyApp() to a
  # host/port: it only ends the current session. Close the session and say
  # so instead of pretending to shut the server down.
  shiny::observeEvent(input$confirm_stop_app, {
    shiny::removeModal()

    shiny::showNotification(
      "Session closed. The R process still serves the app; interrupt the ",
      "R session that called run_study_app() to stop it for everyone.",
      type = "message",
      duration = 10
    )

    session$close()
  })

  invisible(NULL)
}


#' Run the Tumor Model Study Shiny Application
#'
#' Opens the Shiny application for entering and reviewing tumor-model study
#' data. The current application includes animal, tumor, and tumor-measurement
#' entry. Drug/product and animal-treatment modules will be added separately.
#'
#' @param study A TumorModelProject object.
#' @param host Host interface on which Shiny should listen. The default
#'   `"0.0.0.0"` exposes the app on every network interface (for example for
#'   Open OnDemand proxying); use `"127.0.0.1"` for a private session.
#' @param port Port on which Shiny should listen.
#' @param proxy_base_url Optional Open OnDemand/Jupyter URL, excluding the
#'   `/proxy/<port>/` portion.
#' @param allow_custom_code Logical. If `TRUE`, the plotting tab offers a
#'   custom R/ggplot code editor. The code executes on the server with the
#'   server's permissions: enable only when every user who can reach the app
#'   is trusted. Default `FALSE`.
#'
#' @return Invisibly, the result of [shiny::runApp()].
#' @export
run_study_app <- function(
  study,
  host = "0.0.0.0",
  port = 3838,
  proxy_base_url = NULL,
  allow_custom_code = FALSE
) {
  if (!inherits(study, "TumorModelProject")) {
    stop(
      "`study` must be a TumorModelProject object.",
      call. = FALSE
    )
  }

  if (
    length(port) != 1L ||
      is.na(port) ||
      !is.numeric(port) ||
      !is.finite(port) ||
      port < 1 ||
      port > 65535
  ) {
    stop(
      "`port` must be one number between 1 and 65535.",
      call. = FALSE
    )
  }

  port <- as.integer(port)

  app <- shiny::shinyApp(
    ui = study_app_ui(allow_custom_code = allow_custom_code),

    server = function(input, output, session) {
      study_app_server(
        input = input,
        output = output,
        session = session,
        study = study,
        allow_custom_code = allow_custom_code
      )
    }
  )

  if (!is.null(proxy_base_url)) {
    proxy_base_url <- sub("/+$", "", proxy_base_url)

    shiny_url <- paste0(
      proxy_base_url,
      "/proxy/",
      port,
      "/"
    )

    cat(
      "\nShiny server is starting.\n",
      "Open the tumor-model study app at:\n",
      shiny_url,
      "\n\n",
      sep = ""
    )
  }

  shiny::runApp(
    app = app,
    host = host,
    port = port,
    launch.browser = FALSE
  )
}
