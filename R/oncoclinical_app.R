#' @title Explore Patient Treatments in a Shiny Viewer
#' @description
#'   Opens a Shiny app with a selector of the patients (`dem_sap`) of a
#'   project. Choosing a patient draws its treatment timeline with
#'   [plot_oncoclinical_treatments()].
#'
#' @details
#'   The list of patients is queried once, when the app starts, so it does not
#'   change while the app is open. Each plot opens its own connections to
#'   OncoClinical and OncoPharma and closes them afterwards.
#'
#'   Requires the `shiny` and `bslib` packages.
#'
#' @param project A single string with the project. It must be one of
#'   [oncoclinical_projects()].
#' @inheritParams verify_oncoclinical_data
#'
#' @return Invisibly, `NULL`. It is called for its side effect of running the
#'   app, which blocks the R session until the app is stopped.
#'
#' @seealso [plot_oncoclinical_treatments()], [oncoclinical_projects()]
#' @export
explore_oncoclinical_treatments <- function(
  project,
  user = NULL,
  password = NULL,
  server = NULL
) {
  rlang::check_installed(c("shiny", "bslib"))
  rlang::check_required(project)
  project <- rlang::arg_match0(project, oncoclinical_projects())
  credentials <- vhio_credentials(user, password, server)

  connection <- connect_to_vhio_database(
    credentials$server,
    credentials$user,
    credentials$password,
    "OncoClinical"
  )
  # Close it before the app starts: on.exit() would keep it open until the
  # app stops
  saps <- tryCatch(
    list_project_patients(project, connection),
    finally = DBI::dbDisconnect(connection)
  )

  if (length(saps) == 0) {
    cli::cli_abort("Project {.val {project}} has no patients.")
  }

  shiny::runApp(
    shiny::shinyApp(
      treatments_app_ui(project),
      treatments_app_server(
        project,
        saps,
        credentials$user,
        credentials$password,
        credentials$server
      )
    )
  )

  invisible(NULL)
}

# UI of the treatments viewer: a patient selector and the timeline plot
treatments_app_ui <- function(project) {
  bslib::page_sidebar(
    title = paste("OncoClinical treatments:", project),
    sidebar = bslib::sidebar(
      shiny::selectizeInput(
        "sap",
        "Patient (dem_sap)",
        choices = NULL,
        options = list(
          placeholder = "Type or select a dem_sap",
          onInitialize = I('function() { this.setValue(""); }')
        )
      )
    ),
    shiny::plotOutput("plot")
  )
}

# Server of the treatments viewer. Credentials are resolved by the caller.
treatments_app_server <- function(project, saps, user, password, server) {
  function(input, output, session) {
    # Server-side selectize: the browser never receives all the choices
    shiny::updateSelectizeInput(
      session,
      "sap",
      choices = saps,
      selected = NA,
      server = TRUE
    )

    plot_obj <- shiny::reactive({
      shiny::req(input$sap)
      tryCatch(
        plot_oncoclinical_treatments(
          # The selector returns a string and dem_sap is numeric
          as.numeric(input$sap),
          project = project,
          user = user,
          password = password,
          server = server,
          plot_title = FALSE
        ),
        error = function(e) {
          shiny::validate(
            shiny::need(FALSE, cli::ansi_strip(conditionMessage(e)))
          )
        }
      )
    })

    output$plot <- shiny::renderPlot(plot_obj())
  }
}
