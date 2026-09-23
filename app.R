suppressPackageStartupMessages(library(shiny))

options(shiny.maxRequestSize = 4 * 1024^3)

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (!dir.exists(file.path(project_dir, "modules"))) {
  project_dir <- normalizePath(dirname(sys.frame(1)$ofile), winslash = "/", mustWork = TRUE)
}

source(file.path(project_dir, "R", "router.R"), local = TRUE)

scrna_dir <- file.path(project_dir, "modules", "scrna")
scatac_dir <- file.path(project_dir, "modules", "scatac")
scatac_bundle_file <- file.path(scatac_dir, "data", "archr_shiny_bundle.rds")
scatac_upload_sce_file <- file.path(scatac_dir, "data", "scatac_sce.rds")

empty_scatac_app <- function(directory) {
  list(
    available = TRUE,
    ui = fluidPage(
      div(
        style = "max-width: 760px; margin: 60px auto; padding: 32px; border: 1px solid #dce3e7; border-radius: 18px; background: white;",
        h2("scATAC-seq data not added yet"),
        p("The scRNA-seq viewer is ready. Prepare the scATAC-seq inputs later and restart the application."),
        tags$code("modules/scatac/data/archr_shiny_bundle.rds"),
        tags$br(),
        tags$code("modules/scatac/data/scatac_sce.rds")
      )
    ),
    server = function(input, output, session) invisible(NULL),
    directory = directory,
    error = NULL
  )
}

scatac_inputs_ready <- file.exists(scatac_bundle_file) && file.exists(scatac_upload_sce_file)

apps <- list(
  scrna = load_subapp(scrna_dir),
  scatac = if (scatac_inputs_ready) load_subapp(scatac_dir) else empty_scatac_app(scatac_dir)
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
