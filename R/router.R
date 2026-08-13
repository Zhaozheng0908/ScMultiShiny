requested_mode <- function(query_string = "") {
  query <- shiny::parseQueryString(query_string %||% "")
  mode <- tolower(query$mode %||% "")
  if (mode %in% c("scrna", "scatac")) mode else NULL
}

`%||%` <- function(x, fallback) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) fallback else x[[1]]
}

load_subapp <- function(directory) {
  app_file <- file.path(directory, "app.R")
  app_env <- new.env(parent = globalenv())

  result <- tryCatch(
    {
      sys.source(app_file, envir = app_env, chdir = TRUE)
      if (!exists("ui", envir = app_env, inherits = FALSE) ||
          !exists("server", envir = app_env, inherits = FALSE)) {
        stop("The module did not define both ui and server.")
      }
      list(
        available = TRUE,
        ui = get("ui", envir = app_env, inherits = FALSE),
        server = get("server", envir = app_env, inherits = FALSE),
        error = NULL
      )
    },
    error = function(error) {
      list(
        available = FALSE,
        ui = NULL,
        server = NULL,
        error = conditionMessage(error)
      )
    }
  )

  result$directory <- directory
  result
}

shell_head <- function() {
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$title("ScMultiShiny"),
    tags$style(HTML("
      :root {
        --ink: #17212b;
        --muted: #617080;
        --paper: #f5f7f8;
        --line: #dce3e7;
        --rna: #087f8c;
        --rna-dark: #075f69;
        --atac: #a44824;
        --atac-dark: #7f351b;
      }
      body { background: var(--paper); color: var(--ink); }
      .multi-topbar {
        min-height: 62px; padding: 10px 22px; background: #fff;
        border-bottom: 1px solid var(--line); display: flex;
        align-items: center; justify-content: space-between; gap: 18px;
        position: relative; z-index: 4000;
      }
      .multi-brand { color: #000000 !important; font-size: 22px; font-weight: 750; text-decoration: none !important; }
      .multi-nav { display: flex; align-items: center; flex-wrap: wrap; gap: 8px; }
      .multi-nav a {
        color: #33414d; background: #f4f6f7; border: 1px solid var(--line);
        border-radius: 999px; padding: 8px 14px; font-weight: 650;
        text-decoration: none !important;
      }
      .multi-nav a:hover { background: #e9eef0; }
      .multi-app-shell > .container-fluid { background: #fff; padding-top: 1px; }
      .multi-landing {
        min-height: calc(100vh - 1px); padding: 42px 20px 64px;
        background:
          radial-gradient(circle at 8% 8%, rgba(8,127,140,.13), transparent 30%),
          radial-gradient(circle at 92% 78%, rgba(164,72,36,.12), transparent 34%),
          var(--paper);
      }
      .multi-hero { max-width: 1040px; margin: 0 auto; }
      .multi-kicker { color: var(--rna); font-weight: 750; letter-spacing: .12em; text-transform: uppercase; }
      .multi-lead { max-width: 700px; color: var(--muted); font-size: 19px; line-height: 1.55; }
      .multi-grid { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 22px; margin-top: 40px; }
      .multi-card { background: rgba(255,255,255,.94); border: 1px solid var(--line); border-radius: 22px; padding: 28px; box-shadow: 0 14px 38px rgba(20,38,49,.08); }
      .multi-card h2 { margin: 10px 0 8px; font-size: 29px; }
      .multi-card p { min-height: 72px; color: var(--muted); font-size: 16px; line-height: 1.5; }
      .multi-icon { width: 48px; height: 48px; border-radius: 14px; display: grid; place-items: center; color: #fff; font-size: 22px; font-weight: 800; }
      .multi-card-rna .multi-icon, .multi-card-rna .multi-open { background: var(--rna); }
      .multi-card-atac .multi-icon, .multi-card-atac .multi-open { background: var(--atac); }
      .multi-open { display: inline-block; color: #fff !important; border-radius: 10px; padding: 11px 17px; font-weight: 750; text-decoration: none !important; }
      .multi-open:hover { filter: brightness(.9); }
      .multi-unavailable { margin-top: 12px; color: #9a3412; font-weight: 650; }
      .multi-error { max-width: 800px; margin: 60px auto; padding: 28px; background: #fff; border: 1px solid #e5c2b5; border-radius: 18px; }
      .multi-error pre { margin-top: 16px; white-space: pre-wrap; color: #7f1d1d; background: #fff7f4; padding: 14px; }
      @media (max-width: 760px) {
        .multi-grid { grid-template-columns: 1fr; }
        .multi-card p { min-height: 0; }
        .multi-topbar { align-items: flex-start; flex-direction: column; }
      }
    "))
  )
}

module_card <- function(mode, title, icon, description, app, class) {
  enabled <- isTRUE(app$available)
  div(
    class = paste("multi-card", class),
    div(class = "multi-icon", icon),
    h2(title),
    p(description),
    if (enabled) {
      tags$a(class = "multi-open", href = paste0("?mode=", mode), paste("Open", title))
    } else {
      div(class = "multi-unavailable", "Module unavailable — see its startup error from the launcher.")
    }
  )
}

landing_ui <- function(apps) {
  fluidPage(
    shell_head(),
    topbar(NULL),
    div(
      class = "multi-landing",
      div(
        class = "multi-hero",
        div(class = "multi-kicker", "Single-cell exploration workspace"),
        p(class = "multi-lead", "ScMultiShiny brings the RNA and chromatin-accessibility viewers into one project while keeping their analysis workflows independent."),
        div(
          class = "multi-grid",
          module_card(
            "scrna", "scRNA-seq", "R",
            "Explore expression, metadata, embeddings, differential patterns, and downloadable figures.",
            apps$scrna, "multi-card-rna"
          ),
          module_card(
            "scatac", "scATAC-seq", "A",
            "Explore accessibility, gene scores, motifs, peaks, links, and genomic signal tracks.",
            apps$scatac, "multi-card-atac"
          )
        )
      )
    )
  )
}

topbar <- function(mode) {
  div(
    class = "multi-topbar",
    tags$a(class = "multi-brand", href = "?", "ScMultiShiny"),
    div(
      class = "multi-nav",
      tags$a(href = "?", "Home"),
      if (!identical(mode, "scrna")) tags$a(href = "?mode=scrna", "scRNA-seq"),
      if (!identical(mode, "scatac")) tags$a(href = "?mode=scatac", "scATAC-seq")
    )
  )
}

selected_app_ui <- function(mode, app) {
  if (!isTRUE(app$available)) {
    return(fluidPage(
      shell_head(),
      topbar(mode),
      div(
        class = "multi-error",
        h2("This module could not start"),
        p("The other viewer and the landing page are still available."),
        tags$pre(app$error)
      )
    ))
  }

  tagList(
    shell_head(),
    topbar(mode),
    div(
      style = "display:none;",
      textInput("scmulti_mode", NULL, value = mode)
    ),
    div(class = "multi-app-shell", app$ui)
  )
}
