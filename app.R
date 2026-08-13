suppressPackageStartupMessages(library(shiny))

options(shiny.maxRequestSize = 4 * 1024^3)

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (!dir.exists(file.path(project_dir, "modules"))) {
  project_dir <- normalizePath(dirname(sys.frame(1)$ofile), winslash = "/", mustWork = TRUE)
}

source(file.path(project_dir, "R", "router.R"), local = TRUE)

apps <- list(
  scrna = load_subapp(file.path(project_dir, "modules", "scrna")),
  scatac = load_subapp(file.path(project_dir, "modules", "scatac"))
)

ui <- function(request) {
  mode <- requested_mode(request$QUERY_STRING)

  if (is.null(mode)) {
    return(landing_ui(apps))
  }

  selected_app_ui(mode, apps[[mode]])
}

server <- function(input, output, session) {
  # The rendered page carries its assay choice as a regular Shiny input.
  # This avoids relying on the WebSocket request to retain the page query.
  observeEvent(input$scmulti_mode, {
    mode <- tolower(input$scmulti_mode %||% "")
    if (!(mode %in% names(apps))) {
      return(invisible(NULL))
    }

    app <- apps[[mode]]
    if (!isTRUE(app$available)) {
      return(invisible(NULL))
    }

    app$server(input, output, session)
  }, ignoreNULL = TRUE, once = TRUE)
}

shinyApp(ui, server)
