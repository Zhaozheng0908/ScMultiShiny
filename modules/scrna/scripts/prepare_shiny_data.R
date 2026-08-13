#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(Seurat)
  library(SingleCellExperiment)
  library(SummarizedExperiment)
  library(Matrix)
  library(S4Vectors)
})

usage <- function() {
  cat(
    "Usage:\n",
    "  Rscript scripts/prepare_shiny_data.R --seurat input.rds --out data/sce.rds [--assay RNA] [--layer data] [--fallback counts]\n",
    "\n",
    "Arguments:\n",
    "  --seurat    Path to a Seurat .rds object.\n",
    "  --out       Output path for the app-ready SingleCellExperiment .rds.\n",
    "  --assay     Seurat assay to extract. Default: RNA.\n",
    "  --layer     Assay layer to extract. Default: data.\n",
    "  --fallback  Layer to use if --layer is missing. Default: counts.\n",
    sep = ""
  )
}

parse_args <- function(args) {
  values <- list(assay = "RNA", layer = "data", fallback = "counts")
  i <- 1
  while (i <= length(args)) {
    key <- args[[i]]
    if (!startsWith(key, "--")) {
      stop("Unexpected argument: ", key)
    }
    name <- sub("^--", "", key)
    if (name %in% c("help", "h")) {
      values$help <- TRUE
      i <- i + 1
      next
    }
    if (i == length(args) || startsWith(args[[i + 1]], "--")) {
      stop("Missing value for ", key)
    }
    values[[name]] <- args[[i + 1]]
    i <- i + 2
  }
  values
}

args <- tryCatch(parse_args(commandArgs(trailingOnly = TRUE)), error = function(e) {
  usage()
  stop(conditionMessage(e), call. = FALSE)
})

if (isTRUE(args$help)) {
  usage()
  quit(status = 0)
}

if (is.null(args$seurat) || is.null(args$out)) {
  usage()
  stop("--seurat and --out are required.", call. = FALSE)
}

message("Reading Seurat object: ", args$seurat)
obj <- readRDS(args$seurat)

if (!inherits(obj, "Seurat")) {
  stop("Input object is not a Seurat object: ", args$seurat)
}
if (!args$assay %in% names(obj@assays)) {
  stop(
    "Assay '", args$assay, "' was not found. Available assays: ",
    paste(names(obj@assays), collapse = ", ")
  )
}

available_layers <- Layers(obj[[args$assay]])
expression_layer <- args$layer
if (!expression_layer %in% available_layers) {
  warning(
    "Layer '", expression_layer, "' was not found in assay '", args$assay,
    "'. Falling back to layer '", args$fallback, "'."
  )
  expression_layer <- args$fallback
}
if (!expression_layer %in% available_layers) {
  stop(
    "Layer '", expression_layer, "' was not found. Available layers in assay '",
    args$assay, "': ", paste(available_layers, collapse = ", ")
  )
}

message("Extracting metadata")
meta <- obj@meta.data
meta$cell <- rownames(meta)
meta <- meta[, c("cell", setdiff(colnames(meta), "cell")), drop = FALSE]

message("Extracting expression matrix from assay '", args$assay, "', layer '", expression_layer, "'")
gene_expr <- LayerData(object = obj, assay = args$assay, layer = expression_layer)
gene_expr <- as(gene_expr, "dgCMatrix")

if (is.null(rownames(gene_expr)) || any(!nzchar(rownames(gene_expr)))) {
  stop("Expression matrix is missing gene names as rownames.")
}
if (is.null(colnames(gene_expr)) || any(!nzchar(colnames(gene_expr)))) {
  stop("Expression matrix is missing cell names as colnames.")
}

if (!identical(colnames(gene_expr), rownames(obj@meta.data))) {
  common_cells <- intersect(colnames(gene_expr), rownames(obj@meta.data))
  if (length(common_cells) == 0) {
    stop("Expression matrix cell names do not overlap metadata rownames.")
  }
  warning(
    "Expression matrix columns and metadata rows were not in identical order. ",
    "Keeping ", length(common_cells), " shared cells and reordering metadata."
  )
  gene_expr <- gene_expr[, common_cells, drop = FALSE]
  meta <- meta[match(common_cells, meta$cell), , drop = FALSE]
}

message("Adding reduced dimensions")
reduced_dim_list <- SimpleList()
for (reduction_name in names(obj@reductions)) {
  emb <- Embeddings(obj, reduction = reduction_name)
  emb <- emb[colnames(gene_expr), , drop = FALSE]
  reduced_dim_list[[reduction_name]] <- emb
}

if (!"umap" %in% tolower(names(reduced_dim_list)) &&
    all(c("UMAP_1", "UMAP_2") %in% colnames(meta))) {
  reduced_dim_list[["UMAP"]] <- as.matrix(meta[, c("UMAP_1", "UMAP_2")])
  rownames(reduced_dim_list[["UMAP"]]) <- meta$cell
}

message("Building SingleCellExperiment")
sce <- SingleCellExperiment(
  assays = list(exprs = gene_expr),
  colData = DataFrame(meta, row.names = meta$cell)
)
reducedDims(sce) <- reduced_dim_list
metadata(sce)$source_seurat_rds <- basename(args$seurat)
metadata(sce)$expression_assay <- args$assay
metadata(sce)$expression_layer <- expression_layer

dir.create(dirname(args$out), showWarnings = FALSE, recursive = TRUE)
saveRDS(sce, args$out)

message("Done: ", args$out)
