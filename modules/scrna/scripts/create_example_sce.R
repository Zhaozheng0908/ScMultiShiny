#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(SingleCellExperiment)
  library(SummarizedExperiment)
})

usage <- function() {
  cat(
    "Usage:\n",
    "  Rscript scripts/create_example_sce.R --input full_sce.rds --out data/example_sce.rds [--cells 500] [--group celltype] [--seed 1]\n",
    "\n",
    "Creates a small, stratified SingleCellExperiment example file for GitHub demos.\n",
    sep = ""
  )
}

parse_args <- function(args) {
  values <- list(cells = "500", group = "celltype", seed = "1")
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

if (is.null(args$input) || is.null(args$out)) {
  usage()
  stop("--input and --out are required.", call. = FALSE)
}

target_cells <- as.integer(args$cells)
seed <- as.integer(args$seed)
if (!is.finite(target_cells) || target_cells < 1) {
  stop("--cells must be a positive integer.")
}

message("Reading SCE: ", args$input)
sce <- readRDS(args$input)
if (!inherits(sce, "SingleCellExperiment")) {
  stop("--input must contain a SingleCellExperiment object.")
}

set.seed(seed)
meta <- as.data.frame(colData(sce), stringsAsFactors = FALSE)
group_col <- args$group

if (!group_col %in% names(meta)) {
  warning("Column '", group_col, "' not found. Sampling cells without stratification.")
  keep <- sample(seq_len(ncol(sce)), min(target_cells, ncol(sce)))
} else {
  groups <- as.character(meta[[group_col]])
  groups[is.na(groups) | groups == ""] <- "Missing"
  by_group <- split(seq_len(ncol(sce)), groups)
  sizes <- lengths(by_group)
  desired <- pmax(1, round(target_cells * sizes / sum(sizes)))
  desired <- pmin(desired, sizes)

  keep <- unlist(Map(function(idx, n) sample(idx, n), by_group, desired), use.names = FALSE)
  if (length(keep) > target_cells) {
    keep <- sample(keep, target_cells)
  }
  if (length(keep) < min(target_cells, ncol(sce))) {
    remaining <- setdiff(seq_len(ncol(sce)), keep)
    add_n <- min(length(remaining), min(target_cells, ncol(sce)) - length(keep))
    keep <- c(keep, sample(remaining, add_n))
  }
}

keep <- sort(unique(keep))
example_sce <- sce[, keep]
metadata(example_sce)$example_source <- basename(args$input)
metadata(example_sce)$example_cells <- ncol(example_sce)
metadata(example_sce)$example_seed <- seed
metadata(example_sce)$example_group <- group_col

dir.create(dirname(args$out), showWarnings = FALSE, recursive = TRUE)
saveRDS(example_sce, args$out)

message("Saved: ", args$out)
message("Dimensions: ", paste(dim(example_sce), collapse = " x "))
