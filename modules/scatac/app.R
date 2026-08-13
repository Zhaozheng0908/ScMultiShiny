suppressPackageStartupMessages({
  library(ArchR)
  library(shiny)
  library(ggplot2)
  library(dplyr)
  library(Matrix)
  library(RColorBrewer)
  library(scico)
  library(grid)
})
mem.maxVSize(Inf)
app_dir <- getwd()
data_dir <- if (dir.exists(file.path(app_dir, "data"))) {
  file.path(app_dir, "data")
} else {
  app_dir
}
code_dir <- if (dir.exists(file.path(app_dir, "R"))) {
  file.path(app_dir, "R")
} else {
  file.path(app_dir, "source")
}

archr_palettes <- get("ArchRPalettes", envir = asNamespace("ArchR"))
custom_continuous_palettes <- list(
  "White-Red" = c("grey85", "#FFF7EC", "#FEE8C8", "#FDD49E", "#FDBB84",
                  "#FC8D59", "#EF6548", "#D7301F", "#B30000", "#7F0000"),
  "Blue-Yellow-Red" = c("#4575B4", "#4575B4", "#74ADD1", "#ABD9E9", "#E0F3F8",
                        "#FFFFBF", "#FEE090", "#FDAE61", "#F46D43", "#D73027", "#D73027"),
  "Yellow-Green-Purple" = c("#FDE725", "#AADC32", "#5DC863", "#27AD81", "#21908C",
                            "#2C728E", "#3B528B", "#472D7B", "#440154")
)
archr_palettes <- c(custom_continuous_palettes, archr_palettes)
archr_palette_choices <- setNames(names(archr_palettes), names(archr_palettes))

natural_sort_values <- function(values) {
  values <- unique(as.character(values))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) <= 1) {
    return(values)
  }

  matches <- regexec("^([^0-9]*?)([0-9]+)$", values, perl = TRUE)
  parts <- regmatches(values, matches)
  if (!all(lengths(parts) == 3L)) {
    return(sort(values))
  }

  prefixes <- vapply(parts, `[`, character(1), 2)
  numbers <- suppressWarnings(as.numeric(vapply(parts, `[`, character(1), 3)))
  values[order(tolower(prefixes), numbers, tolower(values))]
}

make_discrete_colors <- function(values) {
  lv <- natural_sort_values(values)
  cols <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(12, "Paired"))(length(lv))
  setNames(cols, lv)
}

`%||%` <- function(a, b) {
  if (!is.null(a) && length(a) > 0 && !all(is.na(a))) {
    a
  } else {
    b
  }
}

stopifnot(requireNamespace("ArchR", quietly = TRUE))
stopifnot(requireNamespace("rtracklayer", quietly = TRUE))
stopifnot(requireNamespace("GenomicRanges", quietly = TRUE))
stopifnot(requireNamespace("IRanges", quietly = TRUE))
stopifnot(requireNamespace("patchwork", quietly = TRUE))
stopifnot(requireNamespace("cowplot", quietly = TRUE))
stopifnot(requireNamespace("ggdendro", quietly = TRUE))
stopifnot(requireNamespace("plotly", quietly = TRUE))
stopifnot(requireNamespace("S4Vectors", quietly = TRUE))
stopifnot(requireNamespace("RColorBrewer", quietly = TRUE))

empty_feature_matrix <- function(cell_names) {
  Matrix::Matrix(
    0,
    nrow = 0,
    ncol = length(cell_names),
    sparse = TRUE,
    dimnames = list(character(0), cell_names)
  )
}

ensure_sparse_feature_matrix <- function(mat, cell_names) {
  if (is.null(mat)) {
    return(empty_feature_matrix(cell_names))
  }

  mat <- methods::as(mat, "dgCMatrix")
  current_names <- colnames(mat)
  if (is.null(current_names)) {
    colnames(mat) <- cell_names
    return(mat)
  }

  if (!all(cell_names %in% current_names)) {
    stop("Feature matrix columns must include all cells from the metadata.")
  }

  mat[, match(cell_names, current_names), drop = FALSE]
}

normalize_mat_list <- function(mat_list, cell_names) {
  if (!is.list(mat_list)) {
    stop("The uploaded matrix object must be a named list.")
  }

  gene_score_mat <- mat_list[["GeneScore"]] %||% mat_list[["Gene"]]
  normalized <- list(
    GeneScore = ensure_sparse_feature_matrix(gene_score_mat, cell_names),
    Motif = ensure_sparse_feature_matrix(mat_list[["Motif"]], cell_names),
    Peak = ensure_sparse_feature_matrix(mat_list[["Peak"]], cell_names)
  )

  normalized
}

extract_sce_components <- function(sce) {
  if (!methods::is(sce, "SingleCellExperiment") && !methods::is(sce, "SummarizedExperiment")) {
    stop("The uploaded object is not a SingleCellExperiment/SummarizedExperiment.")
  }

  if (!requireNamespace("SummarizedExperiment", quietly = TRUE)) {
    stop("Package 'SummarizedExperiment' is required to parse the uploaded sce object.")
  }

  cell_names <- colnames(sce) %||% paste0("cell_", seq_len(ncol(sce)))
  cell_tbl <- as.data.frame(SummarizedExperiment::colData(sce))
  rownames(cell_tbl) <- NULL
  cell_tbl$cell <- cell_names

  reduced_dim_names <- if (requireNamespace("SingleCellExperiment", quietly = TRUE) &&
    methods::is(sce, "SingleCellExperiment")) {
    SingleCellExperiment::reducedDimNames(sce)
  } else {
    character(0)
  }

  preferred_dim <- reduced_dim_names[tolower(reduced_dim_names) %in% c("umap", "umap_1", "x_umap")]
  reduced_name <- preferred_dim[1] %||% reduced_dim_names[1]
  reduced_mat <- if (length(reduced_name) > 0) {
    SingleCellExperiment::reducedDim(sce, reduced_name)
  } else {
    NULL
  }

  if (is.null(reduced_mat) || ncol(reduced_mat) < 2) {
    stop("The uploaded sce object must contain a reduced dimension with at least two columns for UMAP.")
  }

  cell_tbl$umap1 <- as.numeric(reduced_mat[, 1])
  cell_tbl$umap2 <- as.numeric(reduced_mat[, 2])

  cluster_candidates <- c("cluster", "Cluster", "celltype", "cell_type", "group", "Group")
  cluster_col <- cluster_candidates[cluster_candidates %in% colnames(cell_tbl)][1]
  cell_tbl$cluster <- if (!is.na(cluster_col)) {
    as.character(cell_tbl[[cluster_col]])
  } else {
    rep("All Cells", nrow(cell_tbl))
  }

  assays_available <- SummarizedExperiment::assays(sce)
  assay_names <- names(assays_available)
  meta_mat_list <- tryCatch(S4Vectors::metadata(sce)$mat_list, error = function(...) NULL)
  raw_mat_list <- if (is.list(meta_mat_list)) {
    meta_mat_list
  } else {
    list(
      GeneScore = assays_available[["GeneScore"]] %||% assays_available[["gene_score"]],
      Motif = assays_available[["Motif"]] %||% assays_available[["motif"]],
      Peak = assays_available[["Peak"]] %||% assays_available[["peak"]]
    )
  }

  if (length(assay_names) == 1 && is.null(raw_mat_list[["GeneScore"]])) {
    raw_mat_list[["GeneScore"]] <- assays_available[[1]]
  }

  list(
    cell_tbl = cell_tbl,
    mat_list = normalize_mat_list(raw_mat_list, cell_names)
  )
}

read_track_support_table <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (identical(ext, "rds")) {
    return(readRDS(path))
  }
  if (identical(ext, "csv")) {
    return(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
  }
  if (ext %in% c("tsv", "txt")) {
    return(utils::read.delim(path, stringsAsFactors = FALSE, check.names = FALSE))
  }
  stop("Unsupported track metadata file: ", basename(path))
}

match_bigwig_paths <- function(track_info, bw_paths) {
  if (length(bw_paths) == 0) {
    return(track_info)
  }

  bw_by_name <- stats::setNames(normalizePath(bw_paths, winslash = "/", mustWork = FALSE), basename(bw_paths))
  bw_by_stem <- stats::setNames(unname(bw_by_name), tools::file_path_sans_ext(names(bw_by_name)))

  candidate_names <- c(
    as.character(track_info$bw_file %||% character(0)),
    basename(as.character(track_info$bw_file %||% character(0))),
    paste0(as.character(track_info$track), ".bw"),
    paste0(as.character(track_info$track), ".bigWig"),
    as.character(track_info$track)
  )

  matched_paths <- rep(NA_character_, nrow(track_info))
  for (i in seq_len(nrow(track_info))) {
    choices <- unique(candidate_names[c(i, i + nrow(track_info), i + 2 * nrow(track_info), i + 3 * nrow(track_info), i + 4 * nrow(track_info))])
    choices <- choices[!is.na(choices) & nzchar(choices)]
    exact_hit <- choices[choices %in% names(bw_by_name)][1]
    stem_hit <- choices[choices %in% names(bw_by_stem)][1]
    matched_paths[i] <- if (!is.na(exact_hit)) {
      bw_by_name[[exact_hit]]
    } else if (!is.na(stem_hit)) {
      bw_by_stem[[stem_hit]]
    } else {
      NA_character_
    }
  }

  track_info$bw_path <- matched_paths
  track_info
}

normalize_track_info <- function(track_info, data_dir = NULL, bw_paths = character(0)) {
  if (!is.data.frame(track_info)) {
    stop("track_info must be a data frame.")
  }
  if (!("track" %in% colnames(track_info))) {
    stop("track_info must contain a 'track' column.")
  }
  if (!("bw_file" %in% colnames(track_info))) {
    track_info$bw_file <- paste0(track_info$track, ".bw")
  }

  if (!is.null(data_dir)) {
    rel_paths <- file.path(data_dir, as.character(track_info$bw_file))
    track_info$bw_path <- normalizePath(rel_paths, winslash = "/", mustWork = FALSE)
  }

  track_info <- match_bigwig_paths(track_info, bw_paths)

  if (!("bw_path" %in% colnames(track_info))) {
    track_info$bw_path <- rep(NA_character_, nrow(track_info))
  }

  track_info
}

validate_app_bundle <- function(bundle) {
  stopifnot(is.list(bundle))
  stopifnot(is.data.frame(bundle$cell_tbl))
  stopifnot(all(c("cell", "umap1", "umap2", "cluster") %in% colnames(bundle$cell_tbl)))
  stopifnot(is.list(bundle$mat_list))
  stopifnot(all(c("GeneScore", "Motif", "Peak") %in% names(bundle$mat_list)))
  stopifnot(is.data.frame(bundle$gene_coords))
  stopifnot(all(c("symbol", "seqnames", "start", "end") %in% colnames(bundle$gene_coords)))
  stopifnot(is.list(bundle$gene_model_anno))
  stopifnot(all(c("genes", "exons", "TSS") %in% names(bundle$gene_model_anno)))
  stopifnot(methods::is(bundle$gene_model_anno$genes, "GenomicRanges"))
  stopifnot(methods::is(bundle$gene_model_anno$exons, "GenomicRanges"))
  stopifnot(methods::is(bundle$peak_set, "GenomicRanges"))
  stopifnot(is.data.frame(bundle$track_info))
  stopifnot(all(c("track", "bw_file", "bw_path") %in% colnames(bundle$track_info)))
  bundle
}

resolve_bundle_file <- function(data_dir, candidates) {
  hit <- candidates[file.exists(file.path(data_dir, candidates))][1]
  if (is.na(hit) || !nzchar(hit)) {
    stop(
      "Could not find any of these files in ", data_dir, ": ",
      paste(candidates, collapse = ", ")
    )
  }
  file.path(data_dir, hit)
}

resolve_bundle_file <- function(data_dir, candidates) {
  hit <- candidates[file.exists(file.path(data_dir, candidates))][1]
  if (is.na(hit) || !nzchar(hit)) {
    stop(
      "Could not find any of these files in ", data_dir, ": ",
      paste(candidates, collapse = ", ")
    )
  }
  file.path(data_dir, hit)
}

load_demo_bundle <- function(data_dir) {
  bundle_file <- file.path(data_dir, "archr_shiny_bundle.rds")
  if (file.exists(bundle_file)) {
    bundle <- tryCatch(
      readRDS(bundle_file),
      error = function(e) {
        stop("Could not read ", bundle_file, ". Regenerate it with the updated prepare_archr_shiny_inputs.R so the large bundle is saved uncompressed. Original error: ", conditionMessage(e), call. = FALSE)
      }
    )
  } else {
    bundle <- list(
      cell_tbl = readRDS(resolve_bundle_file(data_dir, c("LPS_cell_tbl.rds", "cell_tbl.rds", "DCT_cell_tbl.rds"))),
      mat_list = readRDS(resolve_bundle_file(data_dir, c("LPS_mat_list_gene_peaks_motif.rds", "mat_list_gene_peaks_motif.rds", "DCT_mat_list_gene_peaks_motif.rds"))),
      gene_coords = readRDS(resolve_bundle_file(data_dir, c("gene_coords.rds"))),
      gene_model_anno = readRDS(resolve_bundle_file(data_dir, c("gene_model_anno.rds"))),
      peak_set = readRDS(resolve_bundle_file(data_dir, c("peak_set.rds"))),
      peak2gene_links = readRDS(resolve_bundle_file(data_dir, c("peak2gene_links.rds"))),
      coaccessibility_links = if (file.exists(file.path(data_dir, "coaccessibility_links.rds"))) readRDS(file.path(data_dir, "coaccessibility_links.rds")) else NULL,
      track_info = readRDS(resolve_bundle_file(data_dir, c("track_info.rds")))
    )
  }

  bundle$mat_list <- normalize_mat_list(bundle$mat_list, as.character(bundle$cell_tbl$cell))
  bundle$track_info <- normalize_track_info(bundle$track_info, data_dir = data_dir)
  validate_app_bundle(bundle)
}

build_bundle_from_uploads <- function(base_bundle, sce_path = NULL, track_support_paths = NULL, bigwig_paths = NULL) {
  bundle <- base_bundle

  if (!is.null(sce_path) && nzchar(sce_path)) {
    sce_obj <- readRDS(sce_path)
    sce_components <- extract_sce_components(sce_obj)
    bundle$cell_tbl <- sce_components$cell_tbl
    bundle$mat_list <- sce_components$mat_list
  }

  support_paths <- character(0)
  if (length(track_support_paths %||% character(0)) > 0) {
    for (path in track_support_paths) {
      ext <- tolower(tools::file_ext(path))
      if (identical(ext, "zip")) {
        unzip_dir <- tempfile("track_support_")
        dir.create(unzip_dir, recursive = TRUE, showWarnings = FALSE)
        utils::unzip(path, exdir = unzip_dir)
        support_paths <- c(support_paths, list.files(unzip_dir, recursive = TRUE, full.names = TRUE))
      } else {
        support_paths <- c(support_paths, path)
      }
    }
  }

  support_paths <- support_paths[file.exists(support_paths)]
  if (length(support_paths) > 0) {
    support_lookup <- stats::setNames(support_paths, basename(support_paths))

    if ("gene_coords.rds" %in% names(support_lookup)) {
      bundle$gene_coords <- readRDS(support_lookup[["gene_coords.rds"]])
    }
    if ("gene_model_anno.rds" %in% names(support_lookup)) {
      bundle$gene_model_anno <- readRDS(support_lookup[["gene_model_anno.rds"]])
    }
    if ("peak_set.rds" %in% names(support_lookup)) {
      bundle$peak_set <- readRDS(support_lookup[["peak_set.rds"]])
    }
    if ("peak2gene_links.rds" %in% names(support_lookup)) {
      bundle$peak2gene_links <- readRDS(support_lookup[["peak2gene_links.rds"]])
    }
    if ("coaccessibility_links.rds" %in% names(support_lookup)) {
      bundle$coaccessibility_links <- readRDS(support_lookup[["coaccessibility_links.rds"]])
    }

    track_info_path <- names(support_lookup)[grepl("^track_info\\.(rds|csv|tsv|txt)$", names(support_lookup), ignore.case = TRUE)][1]
    if (!is.na(track_info_path)) {
      bundle$track_info <- read_track_support_table(support_lookup[[track_info_path]])
    }
  }

  if (length(bigwig_paths %||% character(0)) > 0) {
    bw_paths <- normalizePath(bigwig_paths, winslash = "/", mustWork = FALSE)
    if (is.null(bundle$track_info) || nrow(bundle$track_info) == 0) {
      bundle$track_info <- data.frame(
        track = tools::file_path_sans_ext(basename(bw_paths)),
        bw_file = basename(bw_paths),
        stringsAsFactors = FALSE
      )
    }
    bundle$track_info <- normalize_track_info(bundle$track_info, bw_paths = bw_paths)
  } else {
    bundle$track_info <- normalize_track_info(bundle$track_info, bw_paths = character(0))
  }

  bundle$mat_list <- normalize_mat_list(bundle$mat_list, as.character(bundle$cell_tbl$cell))
  validate_app_bundle(bundle)
}

initial_app_data <- load_demo_bundle(data_dir)
cell_tbl <- initial_app_data$cell_tbl
mat_list <- initial_app_data$mat_list
gene_coords <- initial_app_data$gene_coords
gene_model_anno <- initial_app_data$gene_model_anno
peak_set <- initial_app_data$peak_set
peak2gene_links <- initial_app_data$peak2gene_links
track_info <- initial_app_data$track_info
cluster_cols <- make_discrete_colors(cell_tbl$cluster)

get_feature_values <- function(mat, feature) {
  rn <- rownames(mat)

  if (!is.null(rn) && feature %in% rn) {
    return(as.numeric(mat[feature, , drop = TRUE]))
  }

  if (is.character(feature) && startsWith(feature, "idx:")) {
    idx <- suppressWarnings(as.integer(sub("^idx:", "", feature)))
    if (!is.na(idx) && idx >= 1 && idx <= nrow(mat)) {
      return(as.numeric(mat[idx, , drop = TRUE]))
    }
  }

  rep(NA_real_, ncol(mat))
}

save_plot_file <- function(plot_obj, filename_base, format, width, height, dpi) {
  ext <- format
  fname <- tempfile(pattern = paste0(filename_base, "_"), fileext = paste0(".", ext))

  if (identical(format, "pdf")) {
    ggsave(fname, plot = plot_obj, device = grDevices::pdf, width = width, height = height, units = "in")
  } else {
    ggsave(fname, plot = plot_obj, device = "png", width = width, height = height, units = "in", dpi = dpi)
  }

  if (!file.exists(fname) || is.na(file.info(fname)$size) || file.info(fname)$size == 0) {
    stop("Failed to create ", toupper(format), " download file.", call. = FALSE)
  }

  fname
}

logic_candidates <- c(
  file.path(code_dir, "app_viewer_logic.R"),
  file.path(code_dir, "app1_viewer_logic.R")
)
logic_file <- logic_candidates[file.exists(logic_candidates)][1]
stopifnot(!is.na(logic_file), file.exists(logic_file))

app_env <- environment()
app_env$archr_palettes <- archr_palettes
app_env$archr_palette_choices <- archr_palette_choices
source(logic_file, local = app_env)

shinyApp(ui, server)
