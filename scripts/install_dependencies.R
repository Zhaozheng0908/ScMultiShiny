#!/usr/bin/env Rscript

cran_packages <- c(
  "cowplot", "dplyr", "DT", "ggdendro", "ggplot2", "ggrepel",
  "gridExtra", "Matrix", "patchwork", "plotly", "RColorBrewer",
  "remotes", "scales", "scico", "Seurat", "SeuratObject", "shiny",
  "viridisLite"
)

bioconductor_packages <- c(
  "GenomicRanges", "IRanges", "rtracklayer", "SingleCellExperiment",
  "S4Vectors", "SummarizedExperiment"
)

missing_cran <- cran_packages[
  !vapply(cran_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_cran)) {
  install.packages(missing_cran, repos = "https://cloud.r-project.org")
}

if (!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager", repos = "https://cloud.r-project.org")
}

missing_bioc <- bioconductor_packages[
  !vapply(bioconductor_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_bioc)) {
  BiocManager::install(missing_bioc, ask = FALSE, update = FALSE)
}

if (!requireNamespace("ArchR", quietly = TRUE)) {
  remotes::install_github("GreenleafLab/ArchR", ref = "master")
}

all_packages <- c(cran_packages, bioconductor_packages, "ArchR")
still_missing <- all_packages[
  !vapply(all_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(still_missing)) {
  stop("Installation did not complete for: ", paste(still_missing, collapse = ", "))
}

message("All ScMultiShiny dependencies are installed.")
