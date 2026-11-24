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
      ),
      shiny::actionButton("draw", "Draw plot", class = "btn-primary")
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
      server = TRUE
    )

    plot_obj <- shiny::eventReactive(input$draw, {
      shiny::req(input$sap)
      tryCatch(
        plot_oncoclinical_treatments(
          # The selector returns a string and dem_sap is numeric
          as.numeric(input$sap),
          project = project,
          user = user,
          password = password,
          server = server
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
