#!/usr/bin/env Rscript

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- if (length(script_arg)) sub("^--file=", "", script_arg[[1]]) else "scripts/check_project.R"
project_dir <- normalizePath(file.path(dirname(script_path), ".."), mustWork = TRUE)

required_files <- file.path(
  project_dir,
  c(
    "app.R",
    "R/router.R",
    "modules/scrna/app.R",
    "modules/scrna/data/example_sce.rds",
    "modules/scatac/app.R",
    "modules/scatac/R/app_viewer_logic.R",
    "modules/scatac/data/archr_shiny_bundle.rds"
  )
)

missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files)) {
  stop("Missing required files:\n", paste("-", missing_files, collapse = "\n"))
}

rna <- readRDS(file.path(project_dir, "modules/scrna/data/example_sce.rds"))
if (!inherits(rna, "SingleCellExperiment")) {
  stop("The RNA example must contain a SingleCellExperiment object.")
}
if (nrow(rna) < 1 || ncol(rna) < 1) {
  stop("The RNA example contains no features or cells.")
}

atac <- readRDS(file.path(project_dir, "modules/scatac/data/archr_shiny_bundle.rds"))
required_atac <- c(
  "cell_tbl", "mat_list", "gene_coords", "gene_model_anno", "peak_set",
  "peak2gene_links", "track_info"
)
missing_atac <- setdiff(required_atac, names(atac))
if (length(missing_atac)) {
  stop("The ATAC bundle is missing: ", paste(missing_atac, collapse = ", "))
}

stopifnot(
  all(c("cell", "umap1", "umap2", "cluster") %in% names(atac$cell_tbl)),
  all(c("GeneScore", "Motif", "Peak") %in% names(atac$mat_list)),
  nrow(atac$cell_tbl) > 0
)

message("Project check passed.")
message("RNA: ", nrow(rna), " features x ", ncol(rna), " cells")
message(
  "ATAC: ", nrow(atac$cell_tbl), " cells; ",
  nrow(atac$mat_list$GeneScore), " GeneScore features; ",
  nrow(atac$track_info), " tracks"
)
