library(shiny)
library(ggplot2)
library(Matrix)
library(SingleCellExperiment)
library(SummarizedExperiment)
library(DT)
library(plotly)
library(grid)

options(shiny.maxRequestSize = 4 * 1024^3)

source(file.path("R", "helpers.R"))

default_dataset_path <- if (file.exists(file.path("data", "sce.rds"))) {
  file.path("data", "sce.rds")
} else {
  file.path("data", "example_sce.rds")
}
seurat_obj <- NULL

is_seurat_object <- function(x) inherits(x, "Seurat")

seurat_to_sce <- function(obj) {
  if (!requireNamespace("Seurat", quietly = TRUE)) {
    stop("Seurat is required to load Seurat objects.")
  }
  Seurat::as.SingleCellExperiment(obj)
}

load_dataset_rds <- function(path) {
  obj <- readRDS(path)
  if (inherits(obj, "SingleCellExperiment")) {
    return(list(sce = obj, seurat = NULL, type = "SingleCellExperiment"))
  }
  if (is_seurat_object(obj)) {
    return(list(sce = seurat_to_sce(obj), seurat = obj, type = "Seurat"))
  }
  stop("RDS must contain a Seurat or SingleCellExperiment object.")
}

initial_dataset <- load_dataset_rds(default_dataset_path)

sce <- initial_dataset$sce
seurat_obj <- initial_dataset$seurat
default_assay_name <- default_assay(sce)
default_reduction_name <- default_reduction(sce)
all_features <- feature_names(sce, default_assay_name)
meta_cols <- metadata_columns(sce)
cat_cols <- categorical_columns(sce)
num_cols <- numeric_columns(sce)

default_group <- c("Anno", "celltype", "State", "Identity", "type", "seurat_clusters", cat_cols)[
  c("Anno", "celltype", "State", "Identity", "type", "seurat_clusters", cat_cols) %in% cat_cols
][1] %||% cat_cols[1]
default_split <- c("orig.ident", "Site", "Grade", cat_cols)[c("orig.ident", "Site", "Grade", cat_cols) %in% cat_cols][1] %||% default_group
default_feature <- c("ACTA2", "MYH11", "COL1A1", "MKI67", all_features)[
  c("ACTA2", "MYH11", "COL1A1", "MKI67", all_features) %in% all_features
][1] %||% all_features[1]
default_group_values <- sort(unique(as.character(stats::na.omit(metadata_frame(sce)[[default_group]]))))

refresh_dataset_globals <- function(new_sce, new_seurat = NULL) {
  sce <<- new_sce
  seurat_obj <<- new_seurat
  default_assay_name <<- default_assay(sce)
  default_reduction_name <<- tryCatch(default_reduction(sce), error = function(e) NA_character_)
  all_features <<- feature_names(sce, default_assay_name)
  meta_cols <<- metadata_columns(sce)
  cat_cols <<- categorical_columns(sce)
  num_cols <<- numeric_columns(sce)
  default_group <<- c("Anno", "celltype", "State", "Identity", "type", "seurat_clusters", cat_cols)[
    c("Anno", "celltype", "State", "Identity", "type", "seurat_clusters", cat_cols) %in% cat_cols
  ][1] %||% cat_cols[1]
  default_split <<- c("orig.ident", "Site", "Grade", cat_cols)[c("orig.ident", "Site", "Grade", cat_cols) %in% cat_cols][1] %||% default_group
  default_feature <<- c("ACTA2", "MYH11", "COL1A1", "MKI67", all_features)[
    c("ACTA2", "MYH11", "COL1A1", "MKI67", all_features) %in% all_features
  ][1] %||% all_features[1]
  default_group_values <<- if (!is.null(default_group) && default_group %in% names(metadata_frame(sce))) {
    sort(unique(as.character(stats::na.omit(metadata_frame(sce)[[default_group]]))))
  } else {
    character(0)
  }
}

uploaded_extension <- function(name) {
  tolower(tools::file_ext(name %||% ""))
}

read_upload_table <- function(path, name) {
  ext <- uploaded_extension(name)
  if (identical(ext, "tsv")) {
    utils::read.delim(path, check.names = FALSE, stringsAsFactors = FALSE)
  } else {
    utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  }
}

read_expression_upload <- function(path, name) {
  ext <- uploaded_extension(name)
  if (identical(ext, "rds")) {
    mat <- readRDS(path)
    if (inherits(mat, "SingleCellExperiment")) {
      stop("Use the sce.rds upload field for a complete SingleCellExperiment object.")
    }
  } else if (identical(ext, "mtx")) {
    mat <- Matrix::readMM(path)
  } else if (ext %in% c("csv", "tsv")) {
    df <- read_upload_table(path, name)
    if (ncol(df) < 2) {
      stop("Expression table must include feature names plus at least one sample/cell column.")
    }
    first_col <- df[[1]]
    if (!is.numeric(first_col) && length(unique(first_col)) == length(first_col)) {
      row_names <- as.character(first_col)
      df <- df[, -1, drop = FALSE]
    } else {
      row_names <- rownames(df)
    }
    mat <- as.matrix(df)
    suppressWarnings(storage.mode(mat) <- "numeric")
    if (anyNA(mat)) {
      stop("Expression matrix contains non-numeric values after parsing.")
    }
    rownames(mat) <- row_names
  } else {
    stop("Expression matrix must be .rds, .csv, .tsv, or .mtx.")
  }
  if (!is.matrix(mat) && !inherits(mat, "Matrix")) {
    mat <- as.matrix(mat)
  }
  if (is.null(rownames(mat))) rownames(mat) <- paste0("Gene", seq_len(nrow(mat)))
  if (is.null(colnames(mat))) colnames(mat) <- paste0("Cell", seq_len(ncol(mat)))
  mat
}

read_metadata_upload <- function(path, name) {
  meta <- read_upload_table(path, name)
  if (nrow(meta) == 0) {
    stop("Metadata file has no rows.")
  }
  first_col <- meta[[1]]
  if (length(unique(first_col)) == length(first_col)) {
    rownames(meta) <- as.character(first_col)
  }
  meta
}

build_sce_from_uploads <- function(matrix_file, metadata_file) {
  if (is.null(matrix_file) || is.null(metadata_file)) {
    stop("Upload both an expression matrix and metadata, or upload a complete sce.rds.")
  }
  mat <- read_expression_upload(matrix_file$datapath, matrix_file$name)
  meta <- read_metadata_upload(metadata_file$datapath, metadata_file$name)
  if (!is.null(colnames(mat)) && "cell" %in% names(meta)) {
    rownames(meta) <- as.character(meta$cell)
  }
  if (!is.null(colnames(mat)) && all(colnames(mat) %in% rownames(meta))) {
    meta <- meta[colnames(mat), , drop = FALSE]
  } else if (nrow(meta) == ncol(mat)) {
    if (is.null(colnames(mat)) || all(grepl("^Cell[0-9]+$", colnames(mat)))) {
      colnames(mat) <- rownames(meta)
    }
  } else {
    stop("Metadata rows must match expression matrix columns by row names/cell column, or have the same number of rows as matrix columns.")
  }
  SingleCellExperiment::SingleCellExperiment(assays = list(exprs = mat), colData = S4Vectors::DataFrame(meta))
}

format_plot_p_value <- function(p) {
  if (!is.finite(p)) {
    return(NA_character_)
  }
  if (p < 0.001) {
    return(format.pval(p, digits = 3, eps = 1e-300))
  }
  as.character(signif(p, 3))
}

pairwise_p_value_annotations <- function(df, group_levels, max_comparisons = 15) {
  groups <- split(df$value, df$group)
  groups <- groups[group_levels]
  groups <- groups[vapply(groups, function(x) sum(is.finite(x)) >= 2, logical(1))]
  if (length(groups) < 2) {
    return(data.frame())
  }

  tests <- utils::combn(names(groups), 2, simplify = FALSE)
  tests <- lapply(tests, function(pair) {
    p_value <- tryCatch(
      stats::wilcox.test(groups[[pair[1]]], groups[[pair[2]]], exact = FALSE)$p.value,
      error = function(e) NA_real_
    )
    data.frame(group1 = pair[1], group2 = pair[2], p_value = p_value, stringsAsFactors = FALSE)
  })
  tests <- do.call(rbind, tests)
  tests <- tests[is.finite(tests$p_value), , drop = FALSE]
  if (nrow(tests) == 0) {
    return(data.frame())
  }

  tests <- tests[tests$p_value < 0.05, , drop = FALSE]
  if (nrow(tests) == 0) {
    return(data.frame())
  }
  tests <- tests[order(tests$p_value), , drop = FALSE]
  tests <- head(tests, max_comparisons)

  x_lookup <- stats::setNames(seq_along(group_levels), group_levels)
  y_range <- range(df$value, na.rm = TRUE)
  span <- diff(y_range)
  if (!is.finite(span) || span == 0) {
    span <- max(abs(y_range), 1, na.rm = TRUE)
  }
  y_start <- y_range[2] + span * 0.08
  y_step <- span * 0.08
  tick <- span * 0.025

  tests$x <- unname(x_lookup[tests$group1])
  tests$xend <- unname(x_lookup[tests$group2])
  tests$y <- y_start + (seq_len(nrow(tests)) - 1) * y_step
  tests$label_y <- tests$y + tick * 0.55
  tests$tick_y <- tests$y - tick
  tests$label <- vapply(tests$p_value, format_plot_p_value, character(1))
  tests
}

palette_choices <- c("color1", "color2", "color3", "color4")
custom_continuous_palettes <- list(
  "White-Red" = c("grey85", "#FFF7EC", "#FEE8C8", "#FDD49E", "#FDBB84", "#FC8D59", "#EF6548", "#D7301F", "#B30000", "#7F0000"),
  "Blue-Yellow-Red" = c("#4575B4", "#4575B4", "#74ADD1", "#ABD9E9", "#E0F3F8", "#FFFFBF", "#FEE090", "#FDAE61", "#F46D43", "#D73027", "#D73027"),
  "Yellow-Green-Purple" = c("#FDE725", "#AADC32", "#5DC863", "#27AD81", "#21908C", "#2C728E", "#3B528B", "#472D7B", "#440154")
)
archr_continuous_palettes <- if (requireNamespace("ArchR", quietly = TRUE)) {
  get("ArchRPalettes", envir = asNamespace("ArchR"))
} else {
  list()
}
continuous_palettes <- c(
  custom_continuous_palettes,
  archr_continuous_palettes,
  list(
  "color1" = c("#d9d9d9", "#fee8c8", "#fdbb84", "#e34a33", "#990000"),
  "color2" = c("grey85", "#FFF7EC", "#FEE8C8", "#FDBB84", "#FC8D59", "#D7301F", "#7F0000"),
  "color3" = c("#4575B4", "#ABD9E9", "#FFFFBF", "#FDAE61", "#D73027"),
  "color4" = c("#FDE725", "#5DC863", "#21908C", "#3B528B", "#440154"),
  "Original" = c("#d9d9d9", "#fee8c8", "#fdbb84", "#e34a33", "#990000"),
  "Magma" = viridisLite::magma(9)
  )
)
continuous_palette_choices <- stats::setNames(names(continuous_palettes), names(continuous_palettes))
expression_palettes <- list(
  "High contrast" = c("#D8D8D8", "#FFE66D", "#FFB347", "#F4511E", "#B71C1C"),
  "Viridis" = viridisLite::viridis(9),
  "Magma" = viridisLite::magma(9)
)

css <- "
body { color: #2f2f2f; font-family: Arial, Helvetica, sans-serif; font-size: 16px; }
.container-fluid { padding-left: 12px; padding-right: 12px; }
h1 { font-size: 42px; font-weight: 700; margin: 24px 0 18px; }
h3 { font-size: 28px; font-weight: 700; margin-top: 22px; }
.tabbable > .nav > li > a { color: #000 !important; font-size: 18px; font-weight: 700; }
.sidebar-compact { padding-right: 12px; }
.sidebar-compact .form-group { margin-bottom: 8px; }
.sidebar-compact .control-label { font-size: 15px; margin-bottom: 5px; font-weight: 600; }
.sidebar-compact .form-control { height: 38px; padding: 6px 10px; font-size: 15px; }
.sidebar-compact .selectize-input { min-height: 38px; padding: 6px 10px; font-size: 15px; }
.sidebar-compact .selectize-control.multi .selectize-input { height: auto !important; min-height: 44px; overflow: visible !important; }
.sidebar-compact .selectize-dropdown,
.sidebar-compact .selectize-dropdown-content,
.sidebar-compact .selectize-dropdown .option,
.sidebar-compact .selectize-dropdown [data-selectable],
.selectize-dropdown,
.selectize-dropdown-content,
.selectize-dropdown .option,
.selectize-dropdown [data-selectable] { background: #ffffff !important; opacity: 1 !important; color: #222222 !important; }
.sidebar-compact .selectize-dropdown,
.selectize-dropdown { z-index: 5000 !important; border: 1px solid #cfcfcf; box-shadow: 0 8px 18px rgba(0, 0, 0, 0.16); }
.sidebar-compact .selectize-dropdown .active,
.sidebar-compact .selectize-dropdown .selected,
.selectize-dropdown .active,
.selectize-dropdown .selected { background: #eef4ff !important; color: #111111 !important; }
.download-details[open] > .download-panel { background: #ffffff !important; opacity: 1 !important; position: relative; z-index: 20; box-shadow: 0 8px 18px rgba(0, 0, 0, 0.08); border-radius: 8px; padding: 8px; }
.sidebar-compact .btn { padding: 7px 12px; font-size: 14px; }
.subset-toggle { width: 100%; margin-bottom: 8px; min-height: 38px; border: 2px solid #222; border-radius: 10px; background: #fff !important; color: #333; font-weight: 700; white-space: normal; text-align: center; display: flex; align-items: center; justify-content: center; }
.download-details > summary { list-style: none; }
.download-details > summary::-webkit-details-marker { display: none; }
.download-panel { margin-top: 10px; }
.group-order-panel { margin-top: 8px; margin-bottom: 10px; }
.group-order-helper { margin-bottom: 6px; font-size: 13px; color: #666; }
.group-order-buttons { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 6px; margin-top: 6px; }
.group-order-buttons .btn { width: 100%; }
.panel-footnote { margin-top: 18px; padding-top: 8px; font-size: 18px; color: #333; line-height: 1.25; font-style: italic; }
.plot-title { font-size: 20px; font-weight: 700; margin: 8px 0; }
.inline-controls { display: flex; gap: 10px; align-items: center; justify-content: flex-end; flex-wrap: wrap; }
.color-scheme-panel { max-width: 420px; margin-left: auto; margin-bottom: 10px; }
.color-scheme-panel .download-panel { font-size: 20px; line-height: 1.4; }
.color-scheme-panel .form-control, .color-scheme-panel .selectize-input { font-size: 18px; min-height: 48px; }
.color-scheme-help { margin: 14px 0; font-size: 20px; }
.hex-row { display: grid; grid-template-columns: 110px minmax(160px, 1fr); gap: 14px; align-items: end; }
.hex-row input[type='color'] { width: 96px; height: 58px; padding: 0; border: 1px solid #888; background: #fff; }
.hex-row .form-group { margin-bottom: 0; }
"

download_options <- function(prefix, label, width = 10, height = 7, selected = "pdf") {
  tags$details(
    class = "download-details",
    tags$summary(class = "subset-toggle", "Download options"),
    div(
      class = "sidebar-compact download-panel",
      selectInput(paste0("dl_format_", prefix), "Format:", choices = c("PDF" = "pdf", "PNG" = "png"), selected = selected),
      numericInput(paste0("dl_width_", prefix), "Width", value = width, min = 3, max = 30, step = 0.5),
      numericInput(paste0("dl_height_", prefix), "Height", value = height, min = 3, max = 30, step = 0.5),
      numericInput(paste0("dl_dpi_", prefix), "DPI", value = 300, min = 72, max = 600, step = 50),
      downloadButton(paste0("download_", prefix), label)
    )
  )
}

color_scheme_controls <- function(prefix) {
  tags$details(
    class = "download-details color-scheme-panel",
    tags$summary(class = "subset-toggle", "Color scheme"),
    div(
      class = "download-panel",
      selectInput(paste0(prefix, "_palette"), NULL, choices = palette_choices, selected = "color1"),
      div(class = "color-scheme-help", "Advanced colors: choose a group, then set its color."),
      selectizeInput(paste0(prefix, "_color_group"), "Group:", choices = NULL),
      div(
        class = "hex-row",
        tags$input(
          id = paste0(prefix, "_color_picker"),
          type = "color",
          value = "#7D54A6",
          oninput = sprintf("Shiny.setInputValue('%s', this.value, {priority: 'event'});", paste0(prefix, "_color_picker"))
        ),
        textInput(paste0(prefix, "_hex"), "Hex color:", value = "#7D54A6")
      )
    )
  )
}

subset_controls <- function(prefix, selected = default_group) {
  tagList(
    selectInput(paste0("subset_by_", prefix), "Subset by:", choices = cat_cols, selected = selected),
    uiOutput(paste0("subset_groups_", prefix)),
    actionButton(paste0("subset_deselect_all_", prefix), "Deselect all cells")
  )
}

plot_size_controls <- function(prefix, height = 800, width = 1200) {
  fluidRow(
    column(6, numericInput(paste0(prefix, "_plot_height_input"), "plot height\n(pixels):", value = height, min = 250, max = 2400, step = 25)),
    column(6, numericInput(paste0(prefix, "_plot_width_input"), "plot width\n(pixels):", value = width, min = 300, max = 3600, step = 25))
  )
}

apply_custom_group_order <- function(default_levels, custom_levels) {
  default_levels <- unique(as.character(default_levels))
  default_levels <- default_levels[!is.na(default_levels) & nzchar(default_levels)]
  custom_levels <- unique(as.character(custom_levels %||% character(0)))
  custom_levels <- custom_levels[custom_levels %in% default_levels]
  c(custom_levels, setdiff(default_levels, custom_levels))
}

move_group_order_item <- function(order_values, selected_value, direction = c("top", "up", "down", "bottom")) {
  direction <- match.arg(direction)
  order_values <- unique(as.character(order_values))
  if (is.null(selected_value) || length(selected_value) != 1 ||
      !nzchar(selected_value) || !(selected_value %in% order_values)) {
    return(order_values)
  }

  idx <- match(selected_value, order_values)
  if (identical(direction, "top") && idx > 1) {
    order_values <- c(selected_value, order_values[-idx])
  } else if (identical(direction, "up") && idx > 1) {
    order_values[c(idx - 1, idx)] <- order_values[c(idx, idx - 1)]
  } else if (identical(direction, "down") && idx < length(order_values)) {
    order_values[c(idx, idx + 1)] <- order_values[c(idx + 1, idx)]
  } else if (identical(direction, "bottom") && idx < length(order_values)) {
    order_values <- c(order_values[-idx], selected_value)
  }
  order_values
}

group_order_controls <- function(base_id, values, selected_value = NULL) {
  values <- unique(as.character(values))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) == 0) return(NULL)
  if (is.null(selected_value) || !(selected_value %in% values)) selected_value <- values[1]

  tags$div(
    class = "group-order-panel",
    tags$label(class = "control-label", "Group order:"),
    tags$div(class = "group-order-helper", "Choose a group, then use the buttons to change plot order."),
    selectInput(paste0(base_id, "_select"), NULL, choices = values, selected = selected_value),
    div(
      class = "group-order-buttons",
      actionButton(paste0(base_id, "_top"), "Top"),
      actionButton(paste0(base_id, "_up"), "Up"),
      actionButton(paste0(base_id, "_down"), "Down"),
      actionButton(paste0(base_id, "_bottom"), "Bottom"),
      actionButton(paste0(base_id, "_reset"), "Reset")
    )
  )
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML(css)),
    tags$script(HTML("
Shiny.addCustomMessageHandler('setColorInputValue', function(message) {
  var input = document.getElementById(message.id);
  if (input) {
    input.value = message.value;
    input.setAttribute('value', message.value);
  }
});
Shiny.addCustomMessageHandler('setInputDisplayValue', function(message) {
  var input = document.getElementById(message.id);
  if (input) {
    input.value = message.value;
    input.setAttribute('value', message.value);
  }
});
"))
  ),
  tabsetPanel(
    tabPanel(
      "Upload inputs",
      div(class = "sidebar-compact", h3("Upload input data")),
      fluidRow(
        column(
          4, class = "sidebar-compact",
          h4("Option 1: SCE object"),
          fileInput("upload_sce_rds", "SingleCellExperiment (.rds):", accept = ".rds"),
          actionButton("load_sce_upload", "Load SCE object", class = "subset-toggle"),
          hr(),
          h4("Option 2: Seurat object"),
          fileInput("upload_seurat_rds", "Seurat (.rds):", accept = ".rds"),
          actionButton("load_seurat_upload", "Load Seurat object", class = "subset-toggle")
        ),
        column(
          8,
          h4("Loaded data"),
          verbatimTextOutput("upload_status"),
          tableOutput("upload_summary")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "CellInfo vs GeneExpr",
      div(class = "sidebar-compact", h3("Cell information vs Gene Expression on reduced dimensions")),
      fluidRow(
        column(
          2, class = "sidebar-compact",
          selectInput("reduction", "Reduced dimension:", choices = reduction_choices(sce), selected = default_reduction_name),
          selectInput("color_by", "Cell Information:", choices = meta_cols, selected = default_group),
          selectizeInput("feature", "Gene:", choices = NULL, selected = default_feature),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Subset cells"), div(class = "download-panel", subset_controls("cellfeature"))),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle", "Graphic controls"),
            div(
              class = "download-panel",
              checkboxInput("cellfeature_label_clusters", "Show labels on the plot", FALSE),
              sliderInput("cellfeature_font_size", "Font size", min = 10, max = 42, value = 24, step = 1),
              sliderInput("pt_size", "Point size", min = 0.2, max = 6, value = 2, step = 0.1),
              sliderInput("cellfeature_legend_text_size", "Legend text size", min = 8, max = 34, value = 18, step = 1),
              selectInput("cellfeature_expr_palette", "Gene expression color scheme", choices = names(expression_palettes), selected = "High contrast"),
              radioButtons("cellfeature_expr_transform", "Expression color scaling", choices = c("Enhanced contrast" = "pseudo_log", "Linear" = "linear"), selected = "pseudo_log", inline = TRUE),
              sliderInput("cellfeature_expr_quantile", "Upper clip percentile (expressing cells)", min = 80, max = 100, value = 95, step = 1)
            )
          ),
          numericInput("cellfeature_plot_height_input", "plot height\n(pixels):", value = 650, min = 250, max = 2400, step = 25),
          numericInput("cellfeature_plot_width_input", "plot width\n(pixels):", value = 620, min = 250, max = 2400, step = 25),
          download_options("cellfeature", "Download side-by-side plot", width = 12, height = 6)
        ),
        column(
          10,
          fluidRow(
            column(
              6,
              div(class = "inline-controls", div(class = "plot-title", "CellInfo"), color_scheme_controls("cellfeature")),
              plotOutput("umap_cellinfo", height = "650px"),
              plotOutput("umap_cellinfo_legend", height = "260px")
            ),
            column(
              6,
              div(class = "plot-title", "GeneExpr"),
              plotOutput("umap_feature", height = "650px"),
              plotOutput("umap_feature_legend", height = "120px")
            )
          )
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "CellInfo by CellInfo",
      div(class = "sidebar-compact", h3("Cell information vs cell information on dimension reduction")),
      fluidRow(
        column(
          2, class = "sidebar-compact",
          selectInput("color_by_1", "Cell information 1:", choices = meta_cols, selected = default_group),
          selectInput("color_by_2", "Cell information 2:", choices = meta_cols, selected = c("State", "Identity", meta_cols)[c("State", "Identity", meta_cols) %in% meta_cols][1]),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Highlight cells"), div(class = "download-panel", selectInput("highlight_by_cellinfo", "Cell information:", choices = cat_cols, selected = default_group), uiOutput("highlight_groups_cellinfo"))),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Subset cells"), div(class = "download-panel", subset_controls("cellinfo"))),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Graphic controls"), div(class = "download-panel", checkboxInput("cellinfo_label_clusters", "Show labels on the plot", FALSE), sliderInput("cellinfo_font_size", "Font size", min = 10, max = 42, value = 24, step = 1), sliderInput("pt_size_cellinfo", "Point size", min = 0.2, max = 6, value = 2, step = 0.1), sliderInput("cellinfo_legend_text_size", "Legend text size", min = 8, max = 34, value = 18, step = 1))),
          numericInput("cellinfo_plot_height_input", "plot height\n(pixels):", value = 650, min = 250, max = 2400, step = 25),
          numericInput("cellinfo_plot_width_input", "plot width\n(pixels):", value = 620, min = 250, max = 2400, step = 25),
          download_options("cellinfo", "Download side-by-side plot", width = 12, height = 6)
        ),
        column(
          10,
          fluidRow(
            column(
              6,
              div(class = "inline-controls", div(class = "plot-title", "Cell information 1"), color_scheme_controls("cellinfo1")),
              plotOutput("umap_cellinfo_1", height = "650px")
            ),
            column(
              6,
              div(class = "inline-controls", div(class = "plot-title", "Cell information 2"), color_scheme_controls("cellinfo2")),
              plotOutput("umap_cellinfo_2", height = "650px")
            )
          ),
          fluidRow(
            column(
              6,
              plotOutput("umap_cellinfo_1_legend", height = "240px")
            ),
            column(
              6,
              plotOutput("umap_cellinfo_2_legend", height = "240px")
            )
          )
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Gene Coexpression",
      div(class = "sidebar-compact", h3("Coexpression of two genes on reduced dimensions"), p("Visualise coexpression of two genes on the UMAP embedding using blended colors.")),
      fluidRow(
        column(
          2, class = "sidebar-compact",
          h4("Gene Expression"),
          selectizeInput("feature_x", "Gene 1:", choices = NULL, selected = default_feature),
          selectizeInput("feature_y", "Gene 2:", choices = NULL, selected = all_features[2] %||% default_feature),
          sliderInput("pt_size_coexpr", "Point size", min = 0.2, max = 2.5, value = 0.7, step = 0.1),
          numericInput("coexpr_plot_height_input", "plot height\n(pixels):", value = 600, min = 250, max = 2400, step = 25),
          numericInput("coexpr_plot_width_input", "plot width\n(pixels):", value = 800, min = 250, max = 2400, step = 25),
          download_options("coexpr", "Download Coexpression Plot", width = 8, height = 8, selected = "png")
        ),
        column(7, div(style = "max-width: 320px; margin-left: auto;", tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Subset cells"), div(class = "download-panel", subset_controls("coexpr")))), plotOutput("coexpression_plot", height = "600px")),
        column(3, class = "sidebar-compact", plotOutput("coexpression_legend", height = 280), hr(), h3("Cell numbers"), tableOutput("coexpression_summary_table"))
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Violinplot / Boxplot",
      div(class = "sidebar-compact", h3("Cell information / gene expression violin plot / box plot")),
      fluidRow(
        column(
          2, class = "sidebar-compact",
          selectInput("violin_x_by", "Group by", choices = cat_cols, selected = default_group),
          selectInput("violin_y_type", "Types of Data", choices = c("Cell Information" = "cellinfo", "Gene Expression" = "feature"), selected = "feature"),
          uiOutput("violin_y_selector_ui"),
          radioButtons("violin_plot_type", "Plot type:", choices = c("violin", "boxplot", "violin + boxplot" = "violin_boxplot"), selected = "violin", inline = TRUE),
          checkboxInput("violin_show_points", "Show data points", FALSE),
          checkboxInput("violin_show_p_values", "Show pairwise p-values", FALSE),
          checkboxInput("violin_flip", "Swap x/y axis", FALSE),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Subset cells"), div(class = "download-panel", subset_controls("violin"))),
          plot_size_controls("violin", 800, 1200),
          download_options("violin", "Download Violin / Boxplot", width = 10, height = 7)
        ),
        column(10, plotOutput("violin_plot", height = "800px"))
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Proportion plot",
      div(class = "sidebar-compact", h3("Proportion / cell numbers across different cell information")),
      fluidRow(
        column(
          2, class = "sidebar-compact",
          selectInput("prop_x_by", "Cell information to plot (X-axis):", choices = cat_cols, selected = default_split),
          selectInput("prop_fill_by", "Cell information to group / colour by:", choices = cat_cols, selected = default_group),
          radioButtons("prop_value_type", "Plot value:", choices = c("Proportion" = "proportion", "CellNumbers" = "count"), selected = "proportion"),
          checkboxInput("prop_flip", "Swap x/y axis", FALSE),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Group order"), div(class = "download-panel", uiOutput("prop_group_order_ui"))),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Subset cells"), div(class = "download-panel", subset_controls("prop"))),
          plot_size_controls("prop", 800, 1200),
          download_options("prop", "Download Proportion Plot", width = 10, height = 7)
        ),
        column(10, plotOutput("prop_plot", height = "800px"))
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Bubbleplot / Heatmap",
      div(class = "sidebar-compact", h3("Gene expression bubbleplot / heatmap")),
      fluidRow(
        column(
          2, class = "sidebar-compact",
          selectizeInput("motif_gene_search", "Gene:", choices = NULL, selected = default_feature, options = list(maxOptions = 2000, dropdownParent = "body")),
          actionButton("add_motif_gene", "Add gene to list", class = "subset-toggle"),
          textAreaInput("motif_list", "List of gene names (max 50; separate by comma, semicolon, or newline):", value = paste(head(all_features, 8), collapse = ", "), rows = 5, placeholder = "Gene1, Gene2, Gene3"),
          selectInput("group_by_motif", "Group by:", choices = cat_cols, selected = default_group),
          selectInput("motif_palette", "Color scheme:", choices = continuous_palette_choices, selected = "coolwarm"),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Group order"), div(class = "download-panel", uiOutput("motif_group_order_ui"))),
          radioButtons("motif_plot_type", "Plot type:", choices = c("Bubbleplot" = "bubble", "Heatmap" = "heatmap"), selected = "bubble", inline = TRUE),
          sliderInput("motif_point_max", "Bubble size", min = 2, max = 14, value = 8, step = 1),
          checkboxInput("scale_motif_expr", "Scale expression", TRUE),
          checkboxInput("motif_cluster_x_tree", "Add x axis cluster tree", FALSE),
          checkboxInput("motif_cluster_y_tree", "Add y axis cluster tree", FALSE),
          checkboxInput("swap_motif_axes", "Swap x/y axis", FALSE),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Subset cells"), div(class = "download-panel", subset_controls("motif"))),
          numericInput("motif_plot_height_input", "plot height\n(pixels):", value = 800, min = 250, max = 2400, step = 25),
          numericInput("motif_plot_width_input", "plot width\n(pixels):", value = 1200, min = 300, max = 3200, step = 25),
          download_options("motif", "Download gene summary plot", width = 10, height = 7)
        ),
        column(10, plotOutput("motif_summary_plot", height = "800px"))
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Volcano Plot",
      div(class = "sidebar-compact", h3("Volcano plot")),
      fluidRow(
        column(
          2, class = "sidebar-compact",
          selectInput("group_by_volcano", "Group by:", choices = cat_cols, selected = default_group),
          selectizeInput("volcano_group_1", "Group 1:", choices = default_group_values, selected = default_group_values[1], multiple = TRUE, options = list(plugins = list("remove_button"), dropdownParent = "body")),
          selectizeInput("volcano_group_2", "Group 2:", choices = default_group_values, selected = default_group_values[min(2, length(default_group_values))], multiple = TRUE, options = list(plugins = list("remove_button"), dropdownParent = "body")),
          tags$details(class = "download-details", tags$summary(class = "subset-toggle", "Subset cells"), div(class = "download-panel", subset_controls("volcano"))),
          numericInput("volcano_fc_cutoff", "log2 fold-change cutoff", value = 0.5, min = 0, max = 5, step = 0.1),
          numericInput("volcano_fdr_cutoff", "Adjusted p-value cutoff", value = 0.05, min = 0.0001, max = 1, step = 0.01),
          numericInput("volcano_label_top_n", "Label top N genes per side", value = 5, min = 0, max = 50, step = 1),
          checkboxInput("volcano_enable_memory_saving", "Enable downsample mode", TRUE),
          conditionalPanel(
            condition = "input.volcano_enable_memory_saving",
            numericInput("volcano_max_cells_per_group", "Max cells per group (0 = all)", value = 2000, min = 0, max = 50000, step = 100),
            numericInput("volcano_min_pct_diff", "Min detection fraction in either group", value = 0.02, min = 0, max = 1, step = 0.01),
            numericInput("volcano_min_abs_log2_fc_prefilter", "Min abs log2FC prefilter", value = 0.1, min = 0, max = 5, step = 0.05),
            numericInput("volcano_test_chunk_size", "Max genes to test", value = 1000, min = 100, max = 10000, step = 100)
          ),
          plot_size_controls("volcano", 800, 1200),
          download_options("volcano", "Download Volcano Plot", width = 10, height = 8)
        ),
        column(10, plotlyOutput("volcano_plot", height = "800px"), DTOutput("volcano_table"))
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    )
  )
)

server <- function(input, output, session) {
  data_version <- reactiveVal(0)
  upload_status <- reactiveVal(paste0("Using ", initial_dataset$type, ": ", default_dataset_path))
  dataset_type <- reactiveVal(initial_dataset$type)
  prop_group_order_state <- reactiveVal(character(0))
  motif_group_order_state <- reactiveVal(character(0))

  refresh_ui_choices <- function() {
    reduction_vals <- tryCatch(reduction_choices(sce), error = function(e) character(0))
    selected_reduction <- if (length(reduction_vals) > 0) default_reduction_name else character(0)
    selected_group <- default_group %||% cat_cols[1] %||% ""
    selected_split <- default_split %||% selected_group
    selected_feature <- default_feature %||% all_features[1] %||% ""
    selected_feature_2 <- all_features[2] %||% selected_feature
    selected_meta_2 <- c("State", "Identity", meta_cols)[c("State", "Identity", meta_cols) %in% meta_cols][1] %||% meta_cols[1] %||% ""

    updateSelectInput(session, "reduction", choices = reduction_vals, selected = selected_reduction)
    updateSelectInput(session, "color_by", choices = meta_cols, selected = selected_group)
    updateSelectInput(session, "color_by_1", choices = meta_cols, selected = selected_group)
    updateSelectInput(session, "color_by_2", choices = meta_cols, selected = selected_meta_2)
    updateSelectInput(session, "highlight_by_cellinfo", choices = cat_cols, selected = selected_group)
    updateSelectInput(session, "violin_x_by", choices = cat_cols, selected = selected_group)
    updateSelectInput(session, "prop_x_by", choices = cat_cols, selected = selected_split)
    updateSelectInput(session, "prop_fill_by", choices = cat_cols, selected = selected_group)
    updateSelectInput(session, "group_by_motif", choices = cat_cols, selected = selected_group)
    updateSelectInput(session, "group_by_volcano", choices = cat_cols, selected = selected_group)

    updateSelectizeInput(session, "feature", choices = all_features, selected = selected_feature, server = TRUE)
    updateSelectizeInput(session, "feature_x", choices = all_features, selected = selected_feature, server = TRUE)
    updateSelectizeInput(session, "feature_y", choices = all_features, selected = selected_feature_2, server = TRUE)
    updateSelectizeInput(session, "motif_gene_search", choices = all_features, selected = selected_feature, server = TRUE)
    updateTextAreaInput(session, "motif_list", value = paste(head(all_features, 8), collapse = ", "))

    lapply(c("cellfeature", "cellinfo", "coexpr", "violin", "prop", "motif", "volcano"), function(prefix) {
      updateSelectInput(session, paste0("subset_by_", prefix), choices = cat_cols, selected = selected_group)
    })

    vals <- group_values(selected_group)
    updateSelectizeInput(session, "volcano_group_1", choices = vals, selected = vals[1], server = TRUE)
    updateSelectizeInput(session, "volcano_group_2", choices = vals, selected = vals[min(2, length(vals))], server = TRUE)
  }

  updateSelectizeInput(session, "feature", choices = all_features, selected = default_feature, server = TRUE)
  updateSelectizeInput(session, "feature_x", choices = all_features, selected = default_feature, server = TRUE)
  updateSelectizeInput(session, "feature_y", choices = all_features, selected = all_features[2] %||% default_feature, server = TRUE)
  updateSelectizeInput(session, "motif_gene_search", choices = all_features, selected = default_feature, server = TRUE)
  custom_group_colors <- reactiveValues(cellfeature = list(), cellinfo1 = list(), cellinfo2 = list())
  active_color_palettes <- reactiveValues(cellfeature = "color1", cellinfo1 = "color1", cellinfo2 = "color1")

  output$upload_status <- renderText({
    data_version()
    upload_status()
  })

  output$upload_summary <- renderTable({
    data_version()
    data.frame(
      field = c("source type", "cells", "features", "assay", "reduced dimensions", "metadata columns"),
      value = c(
        dataset_type(),
        ncol(sce),
        nrow(sce),
        default_assay_name %||% "",
        paste(tryCatch(reduction_choices(sce), error = function(e) character(0)), collapse = ", "),
        paste(head(meta_cols, 12), collapse = ", ")
      ),
      check.names = FALSE
    )
  })

  observeEvent(input$load_sce_upload, {
    req(input$upload_sce_rds)
    tryCatch({
      uploaded_sce <- readRDS(input$upload_sce_rds$datapath)
      if (!inherits(uploaded_sce, "SingleCellExperiment")) {
        stop("Uploaded .rds is not a SingleCellExperiment object.")
      }
      refresh_dataset_globals(uploaded_sce, NULL)
      dataset_type("SingleCellExperiment")
      data_version(data_version() + 1)
      refresh_ui_choices()
      upload_status(paste0("Loaded SingleCellExperiment: ", input$upload_sce_rds$name))
    }, error = function(e) {
      upload_status(paste("Upload failed:", conditionMessage(e)))
    })
  }, ignoreInit = TRUE)

  observeEvent(input$load_seurat_upload, {
    req(input$upload_seurat_rds)
    tryCatch({
      uploaded_seurat <- readRDS(input$upload_seurat_rds$datapath)
      if (!is_seurat_object(uploaded_seurat)) {
        stop("Uploaded .rds is not a Seurat object.")
      }
      uploaded_sce <- seurat_to_sce(uploaded_seurat)
      refresh_dataset_globals(uploaded_sce, uploaded_seurat)
      dataset_type("Seurat")
      data_version(data_version() + 1)
      refresh_ui_choices()
      upload_status(paste0("Loaded Seurat: ", input$upload_seurat_rds$name))
    }, error = function(e) {
      upload_status(paste("Upload failed:", conditionMessage(e)))
    })
  }, ignoreInit = TRUE)

  group_values <- function(col) {
    data_version()
    if (is.null(col) || !nzchar(col) || base::match(col, names(metadata_frame(sce)), nomatch = 0L) == 0L) {
      return(character(0))
    }
    sort(unique(as.character(stats::na.omit(metadata_frame(sce)[[col]]))))
  }

  palette_discrete_colors <- function(groups, palette_name = "color1", custom_colors = list()) {
    groups <- groups[!is.na(groups) & nzchar(groups)]
    if (length(groups) == 0) return(character(0))
    palette_name <- palette_name %||% "color1"
    if (identical(palette_name, "color1")) {
      cols <- metadata_palette(length(groups))
    } else {
      palette_values <- continuous_palettes[[palette_name]]
      if (is.null(palette_values)) palette_values <- continuous_palettes$color1
      cols <- grDevices::colorRampPalette(palette_values)(length(groups))
    }
    cols <- stats::setNames(cols, groups)
    if (length(custom_colors) > 0) {
      for (nm in intersect(names(custom_colors), names(cols))) {
        if (grepl("^#[0-9A-Fa-f]{6}$", custom_colors[[nm]])) cols[[nm]] <- toupper(custom_colors[[nm]])
      }
    }
    cols
  }

  setup_color_scheme <- function(prefix, color_by_input) {
    palette_id <- paste0(prefix, "_palette")
    group_id <- paste0(prefix, "_color_group")
    picker_id <- paste0(prefix, "_color_picker")
    hex_id <- paste0(prefix, "_hex")
    syncing_hex <- reactiveVal(FALSE)

    valid_hex <- function(hex) {
      !is.null(hex) && length(hex) == 1 && grepl("^#[0-9A-Fa-f]{6}$", hex)
    }

    selected_color <- function(groups, selected_group, palette_name, custom_colors = NULL) {
      custom_colors <- custom_colors %||% list()
      cols <- palette_discrete_colors(groups, palette_name, custom_colors)
      if (length(selected_group) == 1 && nzchar(selected_group) && selected_group %in% names(cols)) {
        return(toupper(cols[[selected_group]]))
      }
      "#7D54A6"
    }

    sync_color_inputs <- function(groups, selected_group, palette_name, custom_colors = NULL) {
      hex <- selected_color(groups, selected_group, palette_name, custom_colors)
      syncing_hex(TRUE)
      updateTextInput(session, hex_id, value = hex)
      session$sendCustomMessage("setInputDisplayValue", list(id = hex_id, value = hex))
      session$sendCustomMessage("setColorInputValue", list(id = picker_id, value = hex))
      session$onFlushed(function() syncing_hex(FALSE), once = TRUE)
    }

    observeEvent(input[[palette_id]], {
      active_color_palettes[[prefix]] <- input[[palette_id]] %||% "color1"
      custom_group_colors[[prefix]] <- list()
      color_by <- input[[color_by_input]] %||% default_group
      groups <- group_values(color_by)
      selected_group <- input[[group_id]] %||% groups[1] %||% ""
      if (!length(selected_group) || !selected_group %in% groups) selected_group <- groups[1] %||% ""
      sync_color_inputs(groups, selected_group, active_color_palettes[[prefix]] %||% "color1", list())
    }, ignoreInit = FALSE)

    observeEvent(input[[group_id]], {
      color_by <- input[[color_by_input]] %||% default_group
      groups <- group_values(color_by)
      selected_group <- input[[group_id]] %||% groups[1] %||% ""
      if (!length(selected_group) || !selected_group %in% groups) selected_group <- groups[1] %||% ""
      sync_color_inputs(groups, selected_group, active_color_palettes[[prefix]] %||% "color1", isolate(custom_group_colors[[prefix]]))
    }, ignoreInit = TRUE)

    observeEvent(input[[color_by_input]], {
      custom_group_colors[[prefix]] <- list()
      groups <- group_values(input[[color_by_input]] %||% default_group)
      selected_group <- groups[1] %||% ""
      updateSelectizeInput(session, group_id, choices = groups, selected = selected_group, server = TRUE)
      sync_color_inputs(groups, selected_group, active_color_palettes[[prefix]] %||% "color1", list())
    }, ignoreInit = FALSE)

    observeEvent(input[[picker_id]], {
      selected_group <- input[[group_id]]
      hex <- input[[picker_id]]
      if (is.null(selected_group) || length(selected_group) != 1 || !nzchar(selected_group) || !valid_hex(hex)) return()
      vals <- custom_group_colors[[prefix]]
      vals[[selected_group]] <- toupper(hex)
      custom_group_colors[[prefix]] <- vals
      updateTextInput(session, hex_id, value = toupper(hex))
    }, ignoreInit = TRUE)
    observeEvent(input[[hex_id]], {
      if (isTRUE(syncing_hex())) return()
      selected_group <- input[[group_id]]
      hex <- input[[hex_id]]
      if (is.null(selected_group) || length(selected_group) != 1 || !nzchar(selected_group) || !valid_hex(hex)) return()
      vals <- custom_group_colors[[prefix]]
      vals[[selected_group]] <- toupper(hex)
      custom_group_colors[[prefix]] <- vals
      session$sendCustomMessage("setColorInputValue", list(id = picker_id, value = toupper(hex)))
    }, ignoreInit = TRUE)
  }

  setup_color_scheme("cellfeature", "color_by")
  setup_color_scheme("cellinfo1", "color_by_1")
  setup_color_scheme("cellinfo2", "color_by_2")

  palette_values <- function(palette_name, default = "Original") {
    palette_name <- palette_name %||% default
    vals <- continuous_palettes[[palette_name]]
    if (is.null(vals)) vals <- continuous_palettes[[default]]
    if (is.null(vals)) vals <- continuous_palettes$Original
    vals
  }

  finite_range <- function(values, fallback = c(0, 1)) {
    values <- as.numeric(values)
    values <- values[is.finite(values)]
    if (length(values) == 0) return(fallback)
    range(values)
  }

  expression_scale_info <- function(values, upper_percentile = 95) {
    values <- as.numeric(values)
    finite_values <- values[is.finite(values)]
    if (length(finite_values) == 0) {
      return(list(values = rep(NA_real_, length(values)), limits = c(0, 1), available = FALSE))
    }

    lower <- min(finite_values)
    nonzero_values <- finite_values[finite_values > 0]
    scale_values <- if (length(nonzero_values) > 0) nonzero_values else finite_values
    probability <- min(max(as.numeric(upper_percentile %||% 95) / 100, 0.8), 1)
    upper <- as.numeric(stats::quantile(scale_values, probability, na.rm = TRUE, names = FALSE, type = 8))
    if (!is.finite(upper)) upper <- max(finite_values)
    if (upper <= lower) upper <- lower + max(abs(lower) * 0.01, 1)

    list(
      values = pmin(pmax(values, lower), upper),
      limits = c(lower, upper),
      available = TRUE
    )
  }

  expression_palette_values <- function(palette_name) {
    expression_palettes[[palette_name %||% "High contrast"]] %||% expression_palettes[["High contrast"]]
  }

  expression_color_transform <- function(transform_name) {
    if (identical(transform_name, "linear")) scales::identity_trans() else scales::pseudo_log_trans(sigma = 0.25)
  }

  observeEvent(input$group_by_volcano, {
    vals <- group_values(input$group_by_volcano)
    updateSelectizeInput(session, "volcano_group_1", choices = vals, selected = vals[1] %||% character(0), server = TRUE)
    updateSelectizeInput(session, "volcano_group_2", choices = vals, selected = vals[min(2, length(vals))] %||% vals[1] %||% character(0), server = TRUE)
  }, ignoreInit = FALSE)

  output$violin_y_selector_ui <- renderUI({
    data_version()
    if (identical(input$violin_y_type, "cellinfo")) {
      selectInput("violin_y_cellinfo", "Cell Info / Gene name (Y-axis):", choices = num_cols, selected = num_cols[1] %||% meta_cols[1])
    } else {
      selectizeInput("feature_name_violin", "Gene:", choices = NULL, selected = default_feature, options = list(maxOptions = 2000))
    }
  })

  observeEvent(list(input$violin_y_type, data_version()), {
    if (identical(input$violin_y_type, "feature")) {
      session$onFlushed(function() {
        updateSelectizeInput(session, "feature_name_violin", choices = all_features, selected = default_feature, server = TRUE)
      }, once = TRUE)
    }
  }, ignoreInit = FALSE)

  subset_selections <- reactiveValues()

  make_subset_ui <- function(prefix) {
    keep_input_id <- paste0("subset_keep_", prefix)

    output[[paste0("subset_groups_", prefix)]] <- renderUI({
      col <- input[[paste0("subset_by_", prefix)]]
      vals <- group_values(col)
      current <- isolate(subset_selections[[prefix]])
      if (is.null(current)) current <- isolate(input[[keep_input_id]])
      selected <- if (is.null(current)) vals else intersect(as.character(current), vals)
      checkboxGroupInput(keep_input_id, "Groups:", choices = vals, selected = selected)
    })

    observeEvent(input[[keep_input_id]], {
      subset_selections[[prefix]] <- as.character(input[[keep_input_id]] %||% character(0))
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    observeEvent(input[[paste0("subset_by_", prefix)]], {
      current <- subset_selections[[prefix]]
      if (!is.null(current)) {
        subset_selections[[prefix]] <- intersect(
          as.character(current),
          group_values(input[[paste0("subset_by_", prefix)]])
        )
      }
    })

    observeEvent(input[[paste0("subset_deselect_all_", prefix)]], {
      subset_selections[[prefix]] <- character(0)
      updateCheckboxGroupInput(
        session,
        keep_input_id,
        selected = character(0)
      )
    }, ignoreInit = TRUE)
  }
  lapply(c("cellfeature", "cellinfo", "coexpr", "violin", "prop", "motif", "volcano"), make_subset_ui)

  filtered_cells <- function(prefix) {
    data_version()
    meta <- metadata_frame(sce)
    col <- input[[paste0("subset_by_", prefix)]]
    keep <- subset_selections[[prefix]]
    if (is.null(keep)) keep <- input[[paste0("subset_keep_", prefix)]]
    if (is.null(col) || base::match(col, names(meta), nomatch = 0L) == 0L || is.null(keep)) return(meta$cell)
    if (length(keep) == 0) return(character(0))
    cells <- meta$cell[base::match(as.character(meta[[col]]), as.character(keep), nomatch = 0L) > 0L]
    cells
  }

  keep_rows_by_cell <- function(df, cells) {
    cells <- as.character(cells %||% character(0))
    if (base::match("cell", names(df), nomatch = 0L) == 0L) return(df)
    if (length(cells) == 0) return(df[0, , drop = FALSE])
    df[base::match(as.character(df$cell), cells, nomatch = 0L) > 0L, , drop = FALSE]
  }

  subset_sce_by_cells <- function(prefix) {
    data_version()
    cells <- as.character(filtered_cells(prefix) %||% character(0))
    if (length(cells) == 0) return(sce[, integer(0), drop = FALSE])
    idx <- base::match(cells, colnames(sce), nomatch = 0L)
    idx <- idx[idx > 0L]
    if (length(idx) == 0) return(sce[, integer(0), drop = FALSE])
    sce[, idx, drop = FALSE]
  }

  setup_group_order <- function(output_id, base_id, column_input_id, subset_prefix, order_state) {
    available_groups <- reactive({
      column_name <- input[[column_input_id]]
      req(column_name)
      meta <- metadata_frame(sce)
      meta <- keep_rows_by_cell(meta, filtered_cells(subset_prefix))
      values <- as.character(meta[[column_name]])
      sort(unique(values[!is.na(values) & nzchar(values)]))
    })

    output[[output_id]] <- renderUI({
      groups <- apply_custom_group_order(available_groups(), order_state())
      group_order_controls(base_id, groups, input[[paste0(base_id, "_select")]])
    })

    observe({
      groups <- available_groups()
      order_state(apply_custom_group_order(groups, order_state()))
    })

    observeEvent(input[[paste0(base_id, "_top")]], {
      order_state(move_group_order_item(order_state(), input[[paste0(base_id, "_select")]], "top"))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0(base_id, "_up")]], {
      order_state(move_group_order_item(order_state(), input[[paste0(base_id, "_select")]], "up"))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0(base_id, "_down")]], {
      order_state(move_group_order_item(order_state(), input[[paste0(base_id, "_select")]], "down"))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0(base_id, "_bottom")]], {
      order_state(move_group_order_item(order_state(), input[[paste0(base_id, "_select")]], "bottom"))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0(base_id, "_reset")]], {
      order_state(available_groups())
    }, ignoreInit = TRUE)

    available_groups
  }

  prop_group_levels <- setup_group_order(
    "prop_group_order_ui", "prop_group_order", "prop_x_by", "prop", prop_group_order_state
  )
  motif_group_levels <- setup_group_order(
    "motif_group_order_ui", "motif_group_order", "group_by_motif", "motif", motif_group_order_state
  )

  plot_data <- function(prefix = NULL) {
    data_version()
    df <- plot_frame(sce, input$reduction %||% default_reduction_name)
    if (!is.null(prefix)) {
      df <- keep_rows_by_cell(df, filtered_cells(prefix))
    }
    sample_cells(df, max_points = 60000)
  }

  umap_limits <- function(df) {
    if (nrow(df) == 0 || !all(is.finite(c(df$dim1, df$dim2)))) {
      full_df <- plot_frame(sce, input$reduction %||% default_reduction_name)
      return(list(x = range(full_df$dim1, na.rm = TRUE), y = range(full_df$dim2, na.rm = TRUE)))
    }
    list(
      x = range(df$dim1, na.rm = TRUE),
      y = range(df$dim2, na.rm = TRUE)
    )
  }

  empty_umap_plot <- function(limits) {
    ggplot(data.frame(dim1 = numeric(0), dim2 = numeric(0)), aes(dim1, dim2)) +
      coord_equal(xlim = limits$x, ylim = limits$y, expand = TRUE) +
      labs(x = paste0(toupper(input$reduction %||% default_reduction_name), "1"), y = paste0(toupper(input$reduction %||% default_reduction_name), "2")) +
      annotate("text", x = mean(limits$x), y = mean(limits$y), label = "No cells selected", size = 8, fontface = "bold") +
      umap_theme() +
      theme(legend.position = "none")
  }

  add_labels <- function(p, df, color_by, enabled, size) {
    if (!isTRUE(enabled)) return(p)
    centers <- aggregate(cbind(dim1, dim2) ~ group, transform(df, group = as.character(df[[color_by]])), median, na.rm = TRUE)
    p + geom_text(data = centers, aes(dim1, dim2, label = group), inherit.aes = FALSE, size = size / 3.5, fontface = "bold")
  }

  is_categorical_cellinfo <- function(values, color_by) {
    base::match(color_by, c(cat_cols, "Grade"), nomatch = 0L) > 0L || !is.numeric(values)
  }

  metadata_plot <- function(df, color_by, palette_name, point_size, label_clusters = FALSE, font_size = 18, custom_colors = list(), limits = NULL, show_legend = TRUE) {
    limits <- limits %||% umap_limits(df)
    if (nrow(df) == 0) return(empty_umap_plot(limits))
    color_by <- color_by %||% default_group
    if (base::match(color_by, names(df), nomatch = 0L) == 0L) color_by <- default_group
    values <- df[[color_by]]
    if (is_categorical_cellinfo(values, color_by)) df[[color_by]] <- factor(as.character(values))
    p <- ggplot(df, aes(dim1, dim2, color = .data[[color_by]])) +
      geom_point(size = point_size, alpha = 0.85, stroke = 0) +
      labs(x = paste0(toupper(input$reduction %||% default_reduction_name), "1"), y = paste0(toupper(input$reduction %||% default_reduction_name), "2"), color = color_by) +
      coord_equal(xlim = limits$x, ylim = limits$y, expand = TRUE) +
      umap_theme()
    if (!is_categorical_cellinfo(values, color_by)) {
      p <- p + scale_color_gradientn(
        colors = palette_values(palette_name),
        na.value = "#d9d9d9",
        guide = guide_colorbar(direction = "horizontal", title.position = "top", barwidth = unit(8, "cm"), barheight = unit(0.45, "cm"))
      )
    } else {
      groups <- sort(unique(as.character(stats::na.omit(values))))
      legend_labels <- stats::setNames(vapply(groups, function(x) paste(strwrap(x, width = 22), collapse = "\n"), character(1)), groups)
      p <- p + scale_color_manual(
        values = palette_discrete_colors(groups, palette_name, custom_colors),
        labels = legend_labels,
        na.value = "#d9d9d9",
        guide = guide_legend(nrow = 5, byrow = TRUE, title.position = "top", override.aes = list(size = 3, alpha = 1))
      )
    }
    p <- add_labels(p, df, color_by, label_clusters, font_size) +
      theme(plot.margin = margin(10, 18, 18, 18))
    if (!isTRUE(show_legend)) p <- p + theme(legend.position = "none")
    p
  }

  metadata_legend_plot <- function(df, color_by, palette_name, custom_colors = list(), nrow = 5, dot_size = 6, text_size = 16, title_size = 18) {
    color_by <- color_by %||% default_group
    if (base::match(color_by, names(df), nomatch = 0L) == 0L) color_by <- default_group
    values <- df[[color_by]]
    if (!is_categorical_cellinfo(values, color_by)) {
      rng <- finite_range(values)
      legend_df <- data.frame(x = seq(rng[1], rng[2], length.out = 20), y = 1, value = seq(rng[1], rng[2], length.out = 20))
      return(
        ggplot(legend_df, aes(x, y, fill = value)) +
          geom_tile() +
          scale_fill_gradientn(
            colors = palette_values(palette_name),
            name = color_by,
            guide = guide_colorbar(direction = "horizontal", title.position = "top", barwidth = unit(8, "cm"), barheight = unit(0.55, "cm"))
          ) +
          theme_void(base_size = 16) +
          theme(
            legend.position = "bottom",
            legend.title = element_text(face = "bold", size = title_size),
            legend.text = element_text(size = text_size),
            plot.margin = margin(0, 0, 0, 0)
          )
      )
    }
    groups <- sort(unique(as.character(stats::na.omit(values))))
    legend_labels <- stats::setNames(vapply(groups, function(x) paste(strwrap(x, width = 22), collapse = "\n"), character(1)), groups)
    legend_df <- data.frame(group = factor(groups, levels = groups), x = seq_along(groups), y = 1)
    ggplot(legend_df, aes(x, y, color = group)) +
      geom_point(alpha = 0, size = 0.1) +
      scale_color_manual(
        values = palette_discrete_colors(groups, palette_name, custom_colors),
        labels = legend_labels,
        name = color_by,
        guide = guide_legend(nrow = nrow, byrow = TRUE, title.position = "top", override.aes = list(size = dot_size, alpha = 1))
      ) +
      theme_void(base_size = 16) +
      theme(
        legend.position = "bottom",
        legend.title = element_text(face = "bold", size = title_size),
        legend.text = element_text(size = text_size, lineheight = 0.92),
        legend.key.width = unit(0.55, "cm"),
        legend.key.height = unit(0.42, "cm"),
        plot.margin = margin(0, 0, 0, 0)
      )
  }

  expression_plot <- function(df, feature, point_size, palette_name, limits = NULL, show_legend = TRUE) {
    limits <- limits %||% umap_limits(df)
    if (nrow(df) == 0) return(empty_umap_plot(limits))
    feature <- feature %||% default_feature
    expression_values <- expr_values(sce, feature, default_assay_name)[base::match(df$cell, colnames(sce))]
    scale_info <- expression_scale_info(expression_values, input$cellfeature_expr_quantile %||% 95)
    if (!scale_info$available) {
      return(
        ggplot(df, aes(dim1, dim2)) +
          geom_point(color = "#d9d9d9", size = point_size, alpha = 0.7, stroke = 0) +
          annotate("text", x = mean(limits$x), y = mean(limits$y), label = paste0(feature, " has no finite expression values"), size = 6, fontface = "bold") +
          labs(x = paste0(toupper(input$reduction %||% default_reduction_name), "1"), y = paste0(toupper(input$reduction %||% default_reduction_name), "2")) +
          coord_equal(xlim = limits$x, ylim = limits$y, expand = TRUE) +
          umap_theme() +
          theme(legend.position = "none")
      )
    }
    df$expression_value <- scale_info$values
    p <- ggplot(df, aes(dim1, dim2, color = expression_value)) +
      geom_point(size = point_size, alpha = 0.85, stroke = 0) +
      scale_color_gradientn(
        colors = expression_palette_values(input$cellfeature_expr_palette),
        name = feature,
        limits = scale_info$limits,
        trans = expression_color_transform(input$cellfeature_expr_transform),
        oob = scales::squish,
        na.value = "#d9d9d9",
        guide = guide_colorbar(direction = "horizontal", title.position = "top", barwidth = unit(8, "cm"), barheight = unit(0.45, "cm"))
      ) +
      labs(x = paste0(toupper(input$reduction %||% default_reduction_name), "1"), y = paste0(toupper(input$reduction %||% default_reduction_name), "2")) +
      coord_equal(xlim = limits$x, ylim = limits$y, expand = TRUE) +
      umap_theme()
    if (!isTRUE(show_legend)) p <- p + theme(legend.position = "none")
    p
  }

  expression_legend_plot <- function(df, feature, palette_name = "Original") {
    feature <- feature %||% default_feature
    values <- expr_values(sce, feature, default_assay_name)[base::match(df$cell, colnames(sce))]
    scale_info <- expression_scale_info(values, input$cellfeature_expr_quantile %||% 95)
    rng <- scale_info$limits
    legend_df <- data.frame(x = seq(rng[1], rng[2], length.out = 100), y = 1, value = seq(rng[1], rng[2], length.out = 100))
    ggplot(legend_df, aes(x, y, fill = value)) +
      geom_tile(alpha = 0) +
      scale_fill_gradientn(
        colors = expression_palette_values(input$cellfeature_expr_palette),
        name = feature,
        limits = rng,
        trans = expression_color_transform(input$cellfeature_expr_transform),
        oob = scales::squish,
        guide = guide_colorbar(direction = "horizontal", title.position = "top", barwidth = unit(7.5, "cm"), barheight = unit(0.5, "cm"))
      ) +
      theme_void(base_size = 16) +
      theme(
        legend.position = "bottom",
        legend.title = element_text(face = "bold", size = 18),
        legend.text = element_text(size = 16),
        plot.margin = margin(0, 0, 0, 0)
      )
  }

  save_plot <- function(plot_obj, file, format, width, height, dpi = 300) {
    format <- tolower(format %||% "pdf")
    if (identical(format, "pdf")) {
      ggsave(file, plot = plot_obj, device = grDevices::pdf, width = width, height = height, units = "in", useDingbats = FALSE)
    } else {
      ggsave(file, plot = plot_obj, device = "png", width = width, height = height, units = "in", dpi = dpi)
    }
  }

  download_filename <- function(base, format) {
    format <- tolower(format %||% "pdf")
    if (base::match(format, c("pdf", "png"), nomatch = 0L) == 0L) format <- "pdf"
    paste0(base, ".", format)
  }

  download_content_type <- function(format) {
    if (identical(format, "png")) "image/png" else "application/pdf"
  }

  cellfeature_data <- reactive(plot_data("cellfeature"))
  cellinfo_data <- reactive(plot_data("cellinfo"))
  coexpr_data <- reactive(plot_data("coexpr"))

  cellfeature_limits <- reactive(umap_limits(cellfeature_data()))
  cellinfo_limits <- reactive(umap_limits(cellinfo_data()))
  cellinfo_plot_obj <- reactive(metadata_plot(cellfeature_data(), input$color_by, active_color_palettes$cellfeature, input$pt_size, input$cellfeature_label_clusters, input$cellfeature_font_size, custom_group_colors$cellfeature, cellfeature_limits(), show_legend = FALSE))
  feature_plot_obj <- reactive(expression_plot(cellfeature_data(), input$feature, input$pt_size, "Original", cellfeature_limits(), show_legend = FALSE))
  cellinfo_legend_obj <- reactive(metadata_legend_plot(cellfeature_data(), input$color_by, active_color_palettes$cellfeature, custom_group_colors$cellfeature, dot_size = 4))
  feature_legend_obj <- reactive(expression_legend_plot(cellfeature_data(), input$feature, "Original"))
  output$umap_cellinfo <- renderPlot(cellinfo_plot_obj(), height = function() input$cellfeature_plot_height_input %||% 650, width = function() input$cellfeature_plot_width_input %||% 620)
  output$umap_feature <- renderPlot(feature_plot_obj(), height = function() input$cellfeature_plot_height_input %||% 650, width = function() input$cellfeature_plot_width_input %||% 620)
  output$umap_cellinfo_legend <- renderPlot(cellinfo_legend_obj(), height = 260, width = function() input$cellfeature_plot_width_input %||% 620)
  output$umap_feature_legend <- renderPlot(feature_legend_obj(), height = 120, width = function() input$cellfeature_plot_width_input %||% 620)

  output$download_cellfeature <- downloadHandler(
    filename = function() download_filename("lms_scrna_cellfeature", input$dl_format_cellfeature),
    content = function(file) {
      p <- gridExtra::arrangeGrob(cellinfo_plot_obj(), feature_plot_obj(), ncol = 2)
      save_plot(p, file, input$dl_format_cellfeature, input$dl_width_cellfeature, input$dl_height_cellfeature, input$dl_dpi_cellfeature)
    }
  )

  output$highlight_groups_cellinfo <- renderUI({
    vals <- group_values(input$highlight_by_cellinfo)
    checkboxGroupInput("highlight_keep_cellinfo", "Groups:", choices = vals, selected = vals)
  })

  highlight_df <- function(df) {
    col <- input$highlight_by_cellinfo
    keep <- input$highlight_keep_cellinfo
    if (is.null(col) || base::match(col, names(df), nomatch = 0L) == 0L || is.null(keep)) return(df)
    df$highlight_selected <- base::match(as.character(df[[col]]), as.character(keep), nomatch = 0L) > 0L
    df
  }

  selected_highlight_data <- function(df) {
    df <- highlight_df(df)
    if (base::match("highlight_selected", names(df), nomatch = 0L) == 0L) return(df)
    df[df$highlight_selected, , drop = FALSE]
  }

  highlighted_metadata_plot <- function(df, color_by, palette_name, point_size, label_clusters = FALSE, font_size = 18, custom_colors = list(), limits = NULL) {
    limits <- limits %||% umap_limits(df)
    if (nrow(df) == 0) return(empty_umap_plot(limits))
    if (base::match("highlight_selected", names(df), nomatch = 0L) == 0L || all(df$highlight_selected)) {
      return(metadata_plot(df, color_by, palette_name, point_size, label_clusters, font_size, custom_colors, limits, show_legend = FALSE))
    }
    color_by <- color_by %||% default_group
    if (base::match(color_by, names(df), nomatch = 0L) == 0L) color_by <- default_group
    bg <- df[!df$highlight_selected, , drop = FALSE]
    fg <- df[df$highlight_selected, , drop = FALSE]
    if (is_categorical_cellinfo(fg[[color_by]], color_by)) fg[[color_by]] <- factor(as.character(fg[[color_by]]))
    p <- ggplot() +
      geom_point(data = bg, aes(dim1, dim2), color = "#cfcfcf", size = point_size, alpha = 0.45, stroke = 0) +
      labs(x = paste0(toupper(input$reduction %||% default_reduction_name), "1"), y = paste0(toupper(input$reduction %||% default_reduction_name), "2"), color = color_by) +
      coord_equal(xlim = limits$x, ylim = limits$y, expand = TRUE) +
      umap_theme()
    if (nrow(fg) > 0) {
      p <- p + geom_point(data = fg, aes(dim1, dim2, color = .data[[color_by]]), size = point_size, alpha = 0.95, stroke = 0)
      if (!is_categorical_cellinfo(fg[[color_by]], color_by)) {
        p <- p + scale_color_gradientn(colors = palette_values(palette_name), na.value = "#d9d9d9")
      } else {
        groups <- sort(unique(as.character(stats::na.omit(fg[[color_by]]))))
        p <- p + scale_color_manual(values = palette_discrete_colors(groups, palette_name, custom_colors), na.value = "#d9d9d9")
      }
      p <- add_labels(p, fg, color_by, label_clusters, font_size)
    }
    p + theme(legend.position = "none", plot.margin = margin(10, 18, 18, 18))
  }

  cellinfo_left_obj <- reactive({
    highlighted_metadata_plot(highlight_df(cellinfo_data()), input$color_by_1, active_color_palettes$cellinfo1, input$pt_size_cellinfo, input$cellinfo_label_clusters, input$cellinfo_font_size, custom_group_colors$cellinfo1, cellinfo_limits())
  })
  cellinfo_right_obj <- reactive({
    highlighted_metadata_plot(highlight_df(cellinfo_data()), input$color_by_2, active_color_palettes$cellinfo2, input$pt_size_cellinfo, input$cellinfo_label_clusters, input$cellinfo_font_size, custom_group_colors$cellinfo2, cellinfo_limits())
  })
  cellinfo_left_legend_obj <- reactive(metadata_legend_plot(selected_highlight_data(cellinfo_data()), input$color_by_1, active_color_palettes$cellinfo1, custom_group_colors$cellinfo1, dot_size = 6, text_size = input$cellinfo_legend_text_size %||% 18, title_size = input$cellinfo_legend_text_size %||% 18))
  cellinfo_right_legend_obj <- reactive(metadata_legend_plot(selected_highlight_data(cellinfo_data()), input$color_by_2, active_color_palettes$cellinfo2, custom_group_colors$cellinfo2, dot_size = 6, text_size = input$cellinfo_legend_text_size %||% 18, title_size = input$cellinfo_legend_text_size %||% 18))
  output$umap_cellinfo_1 <- renderPlot(cellinfo_left_obj(), height = function() input$cellinfo_plot_height_input %||% 650, width = function() input$cellinfo_plot_width_input %||% 620)
  output$umap_cellinfo_2 <- renderPlot(cellinfo_right_obj(), height = function() input$cellinfo_plot_height_input %||% 650, width = function() input$cellinfo_plot_width_input %||% 620)
  output$umap_cellinfo_1_legend <- renderPlot(cellinfo_left_legend_obj(), height = 240, width = function() input$cellinfo_plot_width_input %||% 620)
  output$umap_cellinfo_2_legend <- renderPlot(cellinfo_right_legend_obj(), height = 240, width = function() input$cellinfo_plot_width_input %||% 620)
  output$download_cellinfo <- downloadHandler(
    filename = function() download_filename("lms_scrna_cellinfo", input$dl_format_cellinfo),
    content = function(file) {
      p <- gridExtra::arrangeGrob(cellinfo_left_obj(), cellinfo_right_obj(), ncol = 2)
      save_plot(p, file, input$dl_format_cellinfo, input$dl_width_cellinfo, input$dl_height_cellinfo, input$dl_dpi_cellinfo)
    }
  )

  coexpr_frame <- reactive({
    df <- coexpr_data()
    x <- expr_values(sce, input$feature_x %||% default_feature, default_assay_name)[base::match(df$cell, colnames(sce))]
    y <- expr_values(sce, input$feature_y %||% default_feature, default_assay_name)[base::match(df$cell, colnames(sce))]
    df$feature_x <- x
    df$feature_y <- y
    df$feature_x_scaled <- rescale01(x)
    df$feature_y_scaled <- rescale01(y)
    df$coexpr_color <- blend_coexpr_colors(df$feature_x_scaled, df$feature_y_scaled)
    df$coexpr_rank <- df$feature_x_scaled + df$feature_y_scaled
    df <- df[order(df$coexpr_rank), , drop = FALSE]
    df
  })

  rescale01 <- function(x) {
    x <- pmax(as.numeric(x), 0)
    finite_x <- x[is.finite(x)]
    if (length(finite_x) == 0) return(rep(0, length(x)))
    hi <- stats::quantile(finite_x, 0.99, na.rm = TRUE, names = FALSE)
    if (!is.finite(hi) || hi <= 0) return(rep(0, length(x)))
    pmin(x / hi, 1)
  }

  blend_coexpr_colors <- function(x, y) {
    x <- pmin(pmax(x, 0), 1)
    y <- pmin(pmax(y, 0), 1)
    signal <- pmax(x, y)
    base <- 0.82 * (1 - signal)
    red <- pmin(base + 0.98 * x + 0.18 * y, 1)
    green <- pmin(base + 0.18 * x + 0.18 * y, 1)
    blue <- pmin(base + 0.98 * y + 0.18 * x, 1)
    grDevices::rgb(red, green, blue)
  }

  coexpr_plot_obj <- reactive({
    ggplot(coexpr_frame(), aes(dim1, dim2, color = coexpr_color)) +
      geom_point(size = input$pt_size_coexpr, alpha = 0.9, stroke = 0) +
      scale_color_identity() +
      labs(x = paste0(toupper(input$reduction %||% default_reduction_name), "1"), y = paste0(toupper(input$reduction %||% default_reduction_name), "2")) +
      umap_theme()
  })
  output$coexpression_plot <- renderPlot(coexpr_plot_obj(), height = function() input$coexpr_plot_height_input %||% 600, width = function() input$coexpr_plot_width_input %||% 800)
  output$coexpression_legend <- renderPlot({
    coexpr <- coexpr_frame()
    feature_x_max <- finite_range(coexpr$feature_x, fallback = c(0, 0))[2]
    feature_y_max <- finite_range(coexpr$feature_y, fallback = c(0, 0))[2]
    grid <- expand.grid(x = seq(0, 1, length.out = 60), y = seq(0, 1, length.out = 60))
    grid$color <- blend_coexpr_colors(grid$x, grid$y)
    ggplot(grid, aes(x, y, fill = color)) +
      geom_raster() +
      scale_fill_identity() +
      scale_x_continuous(
        breaks = c(0, 1),
        labels = c("low (0)", paste0("high (", signif(feature_x_max, 3), ")")),
        expand = c(0, 0)
      ) +
      scale_y_continuous(
        breaks = c(0, 1),
        labels = c("low (0)", paste0("high (", signif(feature_y_max, 3), ")")),
        expand = c(0, 0)
      ) +
      labs(x = input$feature_x %||% default_feature, y = input$feature_y %||% default_feature) +
      coord_fixed() +
      theme_classic(base_size = 15) +
      theme(axis.title = element_text(face = "bold", size = 18), axis.text = element_text(size = 14), plot.margin = margin(5, 5, 5, 5))
  })
  output$coexpression_summary_table <- renderTable({
    df <- coexpr_frame()
    gene1 <- input$feature_x %||% default_feature
    gene2 <- input$feature_y %||% default_feature
    groups <- c(
      sum(df$feature_x > 0 & df$feature_y > 0, na.rm = TRUE),
      sum(df$feature_x > 0 & df$feature_y <= 0, na.rm = TRUE),
      sum(df$feature_x <= 0 & df$feature_y > 0, na.rm = TRUE),
      sum(df$feature_x <= 0 & df$feature_y <= 0, na.rm = TRUE)
    )
    names(groups) <- c("both", gene1, gene2, "none")
    data.frame(
      expression = names(groups),
      nCells = as.integer(groups),
      percent = round(100 * as.numeric(groups) / max(nrow(df), 1), 2),
      check.names = FALSE
    )
  })
  output$download_coexpr <- downloadHandler(filename = function() download_filename("lms_scrna_coexpression", input$dl_format_coexpr), content = function(file) save_plot(coexpr_plot_obj(), file, input$dl_format_coexpr, input$dl_width_coexpr, input$dl_height_coexpr, input$dl_dpi_coexpr))

  violin_plot_obj <- reactive({
    data_version()
    meta <- metadata_frame(sce)
    meta <- keep_rows_by_cell(meta, filtered_cells("violin"))
    y_label <- if (identical(input$violin_y_type, "cellinfo")) input$violin_y_cellinfo else input$feature_name_violin
    y <- if (identical(input$violin_y_type, "cellinfo")) as.numeric(meta[[y_label]]) else expr_values(sce, y_label, default_assay_name)[base::match(meta$cell, colnames(sce))]
    df <- data.frame(group = as.character(meta[[input$violin_x_by]]), value = y)
    df <- df[!is.na(df$group) & !is.na(df$value), , drop = FALSE]
    group_order <- names(sort(base::tapply(df$value, df$group, stats::median, na.rm = TRUE)))
    df$group <- factor(df$group, levels = group_order)
    p <- ggplot(df, aes(group, value, fill = group))
    plot_type <- input$violin_plot_type %||% "violin"
    if (base::match(plot_type, c("violin", "violin_boxplot"), nomatch = 0L) > 0L) p <- p + geom_violin(scale = "width", linewidth = 0.2)
    if (base::match(plot_type, c("boxplot", "violin_boxplot"), nomatch = 0L) > 0L) p <- p + geom_boxplot(width = 0.16, outlier.size = 0.35)
    if (isTRUE(input$violin_show_points)) p <- p + geom_jitter(width = 0.15, size = 0.25, alpha = 0.35)
    if (isTRUE(input$violin_show_p_values)) {
      pvals <- pairwise_p_value_annotations(df, group_order)
      if (nrow(pvals) > 0) {
        p <- p +
          geom_segment(data = pvals, aes(x = x, xend = xend, y = y, yend = y), inherit.aes = FALSE, linewidth = 0.45) +
          geom_segment(data = pvals, aes(x = x, xend = x, y = tick_y, yend = y), inherit.aes = FALSE, linewidth = 0.45) +
          geom_segment(data = pvals, aes(x = xend, xend = xend, y = tick_y, yend = y), inherit.aes = FALSE, linewidth = 0.45) +
          geom_text(data = pvals, aes(x = (x + xend) / 2, y = label_y, label = label), inherit.aes = FALSE, size = 4.2)
      }
    }
    p <- p + labs(x = input$violin_x_by, y = y_label) + scale_fill_manual(values = metadata_palette(length(group_order))) + theme_classic(base_size = 16) + theme(axis.title = element_text(face = "bold", size = 20), axis.text = element_text(size = 15), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
    if (isTRUE(input$violin_flip)) p <- p + coord_flip()
    p
  })
  output$violin_plot <- renderPlot(violin_plot_obj(), height = function() input$violin_plot_height_input %||% 800, width = function() input$violin_plot_width_input %||% 1200)
  output$download_violin <- downloadHandler(filename = function() download_filename("lms_scrna_violin", input$dl_format_violin), content = function(file) save_plot(violin_plot_obj(), file, input$dl_format_violin, input$dl_width_violin, input$dl_height_violin, input$dl_dpi_violin))

  prop_plot_obj <- reactive({
    data_version()
    meta <- metadata_frame(sce)
    meta <- keep_rows_by_cell(meta, filtered_cells("prop"))
    x_values <- as.character(meta[[input$prop_x_by]])
    x_levels <- apply_custom_group_order(prop_group_levels(), prop_group_order_state())
    tab <- as.data.frame(table(x = factor(x_values, levels = x_levels), fill = meta[[input$prop_fill_by]]), stringsAsFactors = FALSE)
    tab <- tab[tab$Freq > 0, , drop = FALSE]
    tab$x <- factor(as.character(tab$x), levels = x_levels)
    tab$value <- if (identical(input$prop_value_type, "count")) tab$Freq else ave(tab$Freq, tab$x, FUN = function(z) z / sum(z))
    p <- ggplot(tab, aes(x, value, fill = fill)) + geom_col(width = 0.78) + scale_fill_manual(values = metadata_palette(length(unique(tab$fill)))) + labs(x = input$prop_x_by, y = if (identical(input$prop_value_type, "count")) "CellNumbers" else "Proportion", fill = input$prop_fill_by) + theme_classic(base_size = 16) + theme(axis.title = element_text(face = "bold", size = 20), axis.text = element_text(size = 15), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom", legend.title = element_text(face = "bold", size = 17), legend.text = element_text(size = 16))
    if (identical(input$prop_value_type, "proportion")) p <- p + scale_y_continuous(labels = scales::percent_format())
    if (isTRUE(input$prop_flip)) p <- p + coord_flip()
    p
  })
  output$prop_plot <- renderPlot(prop_plot_obj(), height = function() input$prop_plot_height_input %||% 800, width = function() input$prop_plot_width_input %||% 1200)
  output$download_prop <- downloadHandler(filename = function() download_filename("lms_scrna_proportion", input$dl_format_prop), content = function(file) save_plot(prop_plot_obj(), file, input$dl_format_prop, input$dl_width_prop, input$dl_height_prop, input$dl_dpi_prop))

  parse_feature_list <- function(text, max_n = 50) {
    data_version()
    vals <- unlist(strsplit(text %||% "", "[,;\\n\\r\\t]+"))
    vals <- trimws(vals)
    head(intersect(vals[nzchar(vals)], all_features), max_n)
  }

  observeEvent(input$add_motif_gene, {
    gene <- input$motif_gene_search %||% ""
    if (!nzchar(gene) || !gene %in% all_features) {
      return()
    }

    current <- parse_feature_list(input$motif_list)
    updated <- head(unique(c(current, gene)), 50)
    updateTextAreaInput(session, "motif_list", value = paste(updated, collapse = ", "))
  })

  summary_for_plot <- reactive({
    req(input$motif_list)
    features <- parse_feature_list(input$motif_list)
    req(length(features) > 0)
    df <- group_summary_expression(subset_sce_by_cells("motif"), features, input$group_by_motif, default_assay_name)
    group_levels <- apply_custom_group_order(motif_group_levels(), motif_group_order_state())
    df$group <- factor(as.character(df$group), levels = group_levels)
    df
  })

  scale_values <- function(x) {
    z <- as.numeric(scale(x))
    ifelse(is.finite(z), z, 0)
  }

  apply_cluster_order <- function(df, cluster_x = FALSE, cluster_y = FALSE, swap_axes = FALSE) {
    if ((!isTRUE(cluster_x) && !isTRUE(cluster_y)) || nrow(df) == 0) {
      df$feature <- factor(df$feature, levels = unique(df$feature))
      group_levels <- if (is.factor(df$group)) levels(df$group) else unique(df$group)
      df$group <- factor(df$group, levels = group_levels)
      return(df)
    }
    mat <- stats::xtabs(plot_expr ~ feature + group, data = df)
    mat[!is.finite(mat)] <- 0
    feature_levels <- rownames(mat)
    group_levels <- colnames(mat)
    cluster_feature <- if (isTRUE(swap_axes)) isTRUE(cluster_x) else isTRUE(cluster_y)
    cluster_group <- if (isTRUE(swap_axes)) isTRUE(cluster_y) else isTRUE(cluster_x)
    if (cluster_feature && nrow(mat) > 1) {
      feature_levels <- tryCatch(rownames(mat)[stats::hclust(stats::dist(mat))$order], error = function(e) feature_levels)
    }
    if (cluster_group && ncol(mat) > 1) {
      group_levels <- tryCatch(colnames(mat)[stats::hclust(stats::dist(t(mat)))$order], error = function(e) group_levels)
    }
    df$feature <- factor(df$feature, levels = feature_levels)
    df$group <- factor(df$group, levels = group_levels)
    df
  }

  motif_plot_obj <- reactive({
    df <- summary_for_plot()
    if (isTRUE(input$scale_motif_expr)) df$plot_expr <- ave(df$avg_expr, df$feature, FUN = scale_values) else df$plot_expr <- df$avg_expr
    df <- apply_cluster_order(df, input$motif_cluster_x_tree, input$motif_cluster_y_tree, input$swap_motif_axes)
    xvar <- if (isTRUE(input$swap_motif_axes)) "feature" else "group"
    yvar <- if (isTRUE(input$swap_motif_axes)) "group" else "feature"
    if (identical(input$motif_plot_type, "heatmap")) {
      display_mat <- stats::xtabs(plot_expr ~ feature + group, data = df)
      display_mat <- as.matrix(display_mat)
      display_mat[!is.finite(display_mat)] <- 0
      if (isTRUE(input$swap_motif_axes)) display_mat <- t(display_mat)

      show_trees <- requireNamespace("ggdendro", quietly = TRUE)
      row_hclust <- if (show_trees && isTRUE(input$motif_cluster_y_tree) && nrow(display_mat) > 1) tryCatch(stats::hclust(stats::dist(display_mat)), error = function(e) NULL) else NULL
      col_hclust <- if (show_trees && isTRUE(input$motif_cluster_x_tree) && ncol(display_mat) > 1) tryCatch(stats::hclust(stats::dist(t(display_mat))), error = function(e) NULL) else NULL
      if (!is.null(row_hclust)) display_mat <- display_mat[row_hclust$order, , drop = FALSE]
      if (!is.null(col_hclust)) display_mat <- display_mat[, col_hclust$order, drop = FALSE]

      heatmap_df <- expand.grid(row_index = seq_len(nrow(display_mat)), col_index = seq_len(ncol(display_mat)))
      heatmap_df$plot_expr <- as.vector(display_mat[cbind(heatmap_df$row_index, heatmap_df$col_index)])
      heatmap_df$plot_y <- nrow(display_mat) - heatmap_df$row_index + 1

      heatmap_plot <- ggplot(heatmap_df, aes(col_index, plot_y, fill = plot_expr)) +
        geom_tile(color = "white", linewidth = 0.2, width = 1, height = 1) +
        scale_x_continuous(breaks = seq_len(ncol(display_mat)), labels = colnames(display_mat), limits = c(0.5, ncol(display_mat) + 0.5), expand = c(0, 0)) +
        scale_y_continuous(breaks = rev(seq_len(nrow(display_mat))), labels = rownames(display_mat), limits = c(0.5, nrow(display_mat) + 0.5), expand = c(0, 0)) +
        scale_fill_gradientn(colors = continuous_palettes[[input$motif_palette]] %||% continuous_palettes$Magma) +
        labs(x = NULL, y = NULL, fill = "Avg expr") +
        theme_minimal(base_size = 16) +
        theme(axis.text = element_text(size = 15), axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank(), legend.position = "bottom", legend.title = element_text(face = "bold", size = 17), legend.text = element_text(size = 16), plot.margin = margin(5.5, 0, 5.5, 5.5))

      row_tree_plot <- if (!is.null(row_hclust)) {
        row_segments <- ggdendro::segment(ggdendro::dendro_data(as.dendrogram(row_hclust)))
        ggplot(row_segments, aes(x = y, y = nrow(display_mat) - x + 1, xend = yend, yend = nrow(display_mat) - xend + 1)) +
          geom_segment(linewidth = 0.4, color = "black") +
          scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.06))) +
          scale_y_continuous(limits = c(0.5, nrow(display_mat) + 0.5), expand = c(0, 0)) +
          theme_void() +
          theme(plot.margin = margin(5.5, 5.5, 5.5, 4))
      } else {
        grid::nullGrob()
      }

      col_tree_plot <- if (!is.null(col_hclust)) {
        col_segments <- ggdendro::segment(ggdendro::dendro_data(as.dendrogram(col_hclust)))
        ggplot(col_segments, aes(x = x, y = y, xend = xend, yend = yend)) +
          geom_segment(linewidth = 0.4, color = "black") +
          scale_x_continuous(limits = c(0.5, ncol(display_mat) + 0.5), expand = c(0, 0)) +
          scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.06))) +
          theme_void() +
          theme(plot.margin = margin(5.5, 0, 0, 5.5))
      } else {
        grid::nullGrob()
      }

      if (!is.null(row_hclust) || !is.null(col_hclust)) {
        if (requireNamespace("cowplot", quietly = TRUE)) {
          if (!is.null(col_hclust)) {
            aligned_v <- cowplot::align_plots(col_tree_plot, heatmap_plot, align = "v", axis = "l")
            col_tree_plot <- aligned_v[[1]]
            heatmap_plot <- aligned_v[[2]]
          }
          if (!is.null(row_hclust)) {
            aligned_h <- cowplot::align_plots(heatmap_plot, row_tree_plot, align = "h", axis = "tb")
            heatmap_plot <- aligned_h[[1]]
            row_tree_plot <- aligned_h[[2]]
          }
          top_row <- cowplot::plot_grid(col_tree_plot, grid::nullGrob(), nrow = 1, rel_widths = c(1, 0.16), align = "h", axis = "tb")
          bottom_row <- cowplot::plot_grid(heatmap_plot, row_tree_plot, nrow = 1, rel_widths = c(1, 0.16), align = "h", axis = "tb")
          cowplot::plot_grid(top_row, bottom_row, ncol = 1, rel_heights = c(0.18, 1), align = "v", axis = "l")
        } else {
          top_row <- gridExtra::arrangeGrob(col_tree_plot, grid::nullGrob(), ncol = 2, widths = c(1, 0.16))
          bottom_row <- gridExtra::arrangeGrob(heatmap_plot, row_tree_plot, ncol = 2, widths = c(1, 0.16))
          gridExtra::arrangeGrob(top_row, bottom_row, nrow = 2, heights = c(0.18, 1))
        }
      } else {
        heatmap_plot
      }
    } else {
      ggplot(df, aes(.data[[xvar]], .data[[yvar]], size = pct_expr, color = plot_expr)) + geom_point(alpha = 0.9) + scale_color_gradientn(colors = continuous_palettes[[input$motif_palette]] %||% continuous_palettes$Magma) + scale_size(range = c(2, input$motif_point_max)) + labs(x = NULL, y = NULL, size = "% expressing", color = "Avg expr") + theme_classic(base_size = 16) + theme(axis.text = element_text(size = 15), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom", legend.title = element_text(face = "bold", size = 17), legend.text = element_text(size = 16))
    }
  })
  output$motif_summary_plot <- renderPlot({
    p <- motif_plot_obj()
    if (inherits(p, "grob") || inherits(p, "gtable")) {
      grid::grid.draw(p)
    } else {
      print(p)
    }
  }, height = function() input$motif_plot_height_input %||% 800, width = function() input$motif_plot_width_input %||% 1200)
  output$download_motif <- downloadHandler(filename = function() download_filename("lms_scrna_gene_summary", input$dl_format_motif), content = function(file) save_plot(motif_plot_obj(), file, input$dl_format_motif, input$dl_width_motif, input$dl_height_motif, input$dl_dpi_motif))

  seurat_from_sce <- function(current_sce = sce) {
    validate(need(requireNamespace("Seurat", quietly = TRUE), "Seurat is required for differential expression."))
    mat <- SummarizedExperiment::assay(current_sce, default_assay_name)
    meta <- metadata_frame(current_sce)
    rownames(meta) <- colnames(mat)
    obj <- SeuratObject::CreateSeuratObject(counts = mat, meta.data = meta)
    SeuratObject::SetAssayData(obj, assay = SeuratObject::DefaultAssay(obj), layer = "data", new.data = mat)
  }

  seurat_de_object <- function(cells = NULL) {
    data_version()
    obj <- seurat_obj
    if (is.null(obj)) obj <- seurat_from_sce(sce)
    if (!is.null(cells)) {
      cells <- intersect(as.character(cells), colnames(obj))
      validate(need(length(cells) > 1, "Select at least two cells."))
      obj <- subset(obj, cells = cells)
    }
    obj
  }

  volcano_results <- reactive({
    data_version()
    meta <- metadata_frame(sce)
    meta <- keep_rows_by_cell(meta, filtered_cells("volcano"))
    req(nrow(meta) > 0)
    groups <- as.character(meta[[input$group_by_volcano]])
    vals <- group_values(input$group_by_volcano)
    group_1 <- as.character(input$volcano_group_1 %||% vals[1] %||% character(0))
    group_2 <- as.character(input$volcano_group_2 %||% vals[min(2, length(vals))] %||% vals[1] %||% character(0))
    req(length(group_1) > 0, length(group_2) > 0)
    cells_a <- as.character(meta$cell[base::match(groups, group_1, nomatch = 0L) > 0L])
    cells_b <- as.character(meta$cell[base::match(groups, group_2, nomatch = 0L) > 0L])
    validate(need(length(cells_a) > 0 && length(cells_b) > 0, "Select at least one cell in each volcano group."))
    if (isTRUE(input$volcano_enable_memory_saving) && input$volcano_max_cells_per_group > 0) {
      if (length(cells_a) > input$volcano_max_cells_per_group) cells_a <- sample(cells_a, input$volcano_max_cells_per_group)
      if (length(cells_b) > input$volcano_max_cells_per_group) cells_b <- sample(cells_b, input$volcano_max_cells_per_group)
    }

    obj <- seurat_de_object(unique(c(cells_a, cells_b)))
    cells_a <- intersect(cells_a, colnames(obj))
    cells_b <- intersect(cells_b, colnames(obj))
    validate(need(length(cells_a) > 0 && length(cells_b) > 0, "Selected volcano groups are not present in the Seurat object."))
    features <- NULL
    if (isTRUE(input$volcano_enable_memory_saving) && input$volcano_test_chunk_size > 0) {
      features <- top_variable_features(sce, default_assay_name, input$volcano_test_chunk_size, max_candidates = max(input$volcano_test_chunk_size, 500))
      features <- intersect(features, rownames(obj))
    }
    markers <- tryCatch(
      Seurat::FindMarkers(
        obj[[SeuratObject::DefaultAssay(obj)]],
        cells.1 = cells_a,
        cells.2 = cells_b,
        features = features,
        only.pos = FALSE,
        test.use = "wilcox",
        min.pct = if (isTRUE(input$volcano_enable_memory_saving)) input$volcano_min_pct_diff %||% 0.01 else 0,
        logfc.threshold = if (isTRUE(input$volcano_enable_memory_saving)) input$volcano_min_abs_log2_fc_prefilter %||% 0 else 0,
        slot = "data"
      ),
      error = function(e) validate(need(FALSE, paste("FindMarkers failed:", conditionMessage(e)))))
    validate(need(!is.null(markers) && nrow(markers) > 0, "No differentially expressed genes found with the current volcano settings."))
    logfc_col <- c("avg_log2FC", "avg_logFC", "avg_diff")[c("avg_log2FC", "avg_logFC", "avg_diff") %in% names(markers)][1]
    validate(need(!is.null(logfc_col), "FindMarkers did not return a log fold-change column."))
    out <- data.frame(
      feature = rownames(markers),
      log2fc = markers[[logfc_col]],
      pct_detected = pmax(markers$pct.1 %||% NA_real_, markers$pct.2 %||% NA_real_),
      p_value = markers$p_val %||% NA_real_,
      adj_p_value = markers$p_val_adj %||% stats::p.adjust(markers$p_val, method = "BH"),
      stringsAsFactors = FALSE
    )
    out$neg_log10_adj_p <- -log10(pmax(out$adj_p_value, .Machine$double.xmin))
    out$significant <- !is.na(out$adj_p_value) & out$adj_p_value < input$volcano_fdr_cutoff & abs(out$log2fc) >= input$volcano_fc_cutoff
    out[order(out$adj_p_value), , drop = FALSE]
  })

  volcano_label_data <- function(df, top_n = 5) {
    top_n <- max(0, as.integer(top_n %||% 5))
    if (top_n == 0 || nrow(df) == 0) return(df[0, , drop = FALSE])

    df <- df[is.finite(df$log2fc) & is.finite(df$neg_log10_adj_p), , drop = FALSE]
    df <- df[!is.na(df$adj_p_value), , drop = FALSE]
    if (nrow(df) == 0) return(df[0, , drop = FALSE])

    pick_side <- function(side_df) {
      side_df <- side_df[order(side_df$adj_p_value, -abs(side_df$log2fc)), , drop = FALSE]
      head(side_df, top_n)
    }

    rbind(
      pick_side(df[df$log2fc < 0, , drop = FALSE]),
      pick_side(df[df$log2fc > 0, , drop = FALSE])
    )
  }

  add_volcano_labels <- function(p, label_df) {
    if (nrow(label_df) == 0) return(p)
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      p + ggrepel::geom_text_repel(
        data = label_df,
        aes(x = log2fc, y = neg_log10_adj_p, label = feature),
        inherit.aes = FALSE,
        size = 4.2,
        fontface = "bold",
        box.padding = 0.45,
        point.padding = 0.25,
        min.segment.length = 0,
        max.overlaps = Inf,
        segment.color = "#777777",
        segment.linewidth = 0.35,
        show.legend = FALSE
      )
    } else {
      p + geom_text(data = label_df, aes(x = log2fc, y = neg_log10_adj_p, label = feature), inherit.aes = FALSE, size = 4.2, fontface = "bold", check_overlap = TRUE, vjust = -0.7)
    }
  }

  volcano_plot_obj <- reactive({
    df <- volcano_results()
    df$hover_text <- paste0(
      "Gene: ", df$feature,
      "<br>log2FC: ", signif(df$log2fc, 4),
      "<br>adjusted p-value: ", format.pval(df$adj_p_value, digits = 3, eps = 1e-300),
      "<br>p-value: ", format.pval(df$p_value, digits = 3, eps = 1e-300),
      "<br>max pct detected: ", scales::percent(df$pct_detected, accuracy = 0.1)
    )
    label_df <- volcano_label_data(df, input$volcano_label_top_n)
    p <- ggplot(df, aes(log2fc, neg_log10_adj_p)) +
      geom_point(aes(color = significant, text = hover_text), alpha = 0.78, size = 2.4) +
      scale_color_manual(values = c("FALSE" = "#9e9e9e", "TRUE" = "#d7301f"), guide = "none") +
      geom_vline(xintercept = c(-input$volcano_fc_cutoff, input$volcano_fc_cutoff), linetype = 2, color = "#555") +
      geom_hline(yintercept = -log10(input$volcano_fdr_cutoff), linetype = 2, color = "#555") +
      labs(x = "log2 fold-change", y = "-log10 adjusted p-value") +
      theme_classic(base_size = 16) +
      theme(axis.title = element_text(face = "bold", size = 20), axis.text = element_text(size = 15), legend.position = "bottom")
    add_volcano_labels(p, label_df)
  })
  output$volcano_plot <- renderPlotly({
    df <- volcano_results()
    df <- df[is.finite(df$log2fc) & is.finite(df$neg_log10_adj_p), , drop = FALSE]
    df$point_color <- ifelse(df$significant, "#d7301f", "#9e9e9e")
    df$hover_text <- paste0(
      "Gene: ", df$feature,
      "<br>log2FC: ", signif(df$log2fc, 4),
      "<br>adjusted p-value: ", format.pval(df$adj_p_value, digits = 3, eps = 1e-300),
      "<br>p-value: ", format.pval(df$p_value, digits = 3, eps = 1e-300),
      "<br>max pct detected: ", scales::percent(df$pct_detected, accuracy = 0.1)
    )
    label_df <- volcano_label_data(df, input$volcano_label_top_n)
    plot_ly(
      data = df,
      x = ~log2fc,
      y = ~neg_log10_adj_p,
      type = "scattergl",
      mode = "markers",
      text = ~hover_text,
      hoverinfo = "text",
      marker = list(color = ~point_color, size = 7, opacity = 0.78),
      height = input$volcano_plot_height_input %||% 800,
      width = input$volcano_plot_width_input %||% 1200
    ) %>%
      add_segments(
        x = -input$volcano_fc_cutoff, xend = -input$volcano_fc_cutoff,
        y = 0, yend = max(df$neg_log10_adj_p, na.rm = TRUE),
        inherit = FALSE, line = list(color = "#555", dash = "dash"), hoverinfo = "none", showlegend = FALSE
      ) %>%
      add_segments(
        x = input$volcano_fc_cutoff, xend = input$volcano_fc_cutoff,
        y = 0, yend = max(df$neg_log10_adj_p, na.rm = TRUE),
        inherit = FALSE, line = list(color = "#555", dash = "dash"), hoverinfo = "none", showlegend = FALSE
      ) %>%
      add_segments(
        x = min(df$log2fc, na.rm = TRUE), xend = max(df$log2fc, na.rm = TRUE),
        y = -log10(input$volcano_fdr_cutoff), yend = -log10(input$volcano_fdr_cutoff),
        inherit = FALSE, line = list(color = "#555", dash = "dash"), hoverinfo = "none", showlegend = FALSE
      ) %>%
      add_text(
        data = label_df,
        x = ~log2fc,
        y = ~neg_log10_adj_p,
        text = ~feature,
        inherit = FALSE,
        textposition = "top center",
        textfont = list(size = 12, color = "#111111"),
        hoverinfo = "none",
        showlegend = FALSE
      ) %>%
      layout(
        dragmode = "zoom",
        hovermode = "closest",
        xaxis = list(title = "log2 fold-change", zeroline = FALSE),
        yaxis = list(title = "-log10 adjusted p-value", zeroline = FALSE),
        showlegend = FALSE
      ) %>%
      config(displaylogo = FALSE, responsive = TRUE)
  })
  output$volcano_table <- renderDT(datatable(head(volcano_results(), 100), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)))
  output$download_volcano <- downloadHandler(
    filename = function() download_filename("lms_scrna_volcano", input$dl_format_volcano),
    content = function(file) {
      df <- volcano_results()
      label_df <- volcano_label_data(df, input$volcano_label_top_n)
      p <- ggplot(df, aes(log2fc, neg_log10_adj_p)) + geom_point(aes(color = significant), alpha = 0.78, size = 2.4) + scale_color_manual(values = c("FALSE" = "#9e9e9e", "TRUE" = "#d7301f"), guide = "none") + theme_classic(base_size = 16)
      p <- add_volcano_labels(p, label_df)
      save_plot(p, file, input$dl_format_volcano, input$dl_width_volcano, input$dl_height_volcano, input$dl_dpi_volcano)
    }
  )
}

shinyApp(ui, server)
