# LPS scATAC-seq Shiny Browser

This repository contains the lightweight Shiny app code for the LPS scATAC-seq browser. Large processed data files are intentionally excluded from GitHub and should be distributed separately through a GitHub Release, Zenodo, Figshare, institutional storage, or Git LFS.

## Repository layout

```text
app.R
R/app_viewer_logic.R
data/README.md
scripts/download_data.R
DESCRIPTION
```

## Data files expected by the app

Place the prepared app data in `data/` before running:

```text
data/archr_shiny_bundle.rds
data/GroupBigWigs/Anno/*.bw
```

The app can also fall back to separate RDS files if `archr_shiny_bundle.rds` is absent:

```text
data/cell_tbl.rds
data/mat_list_gene_peaks_motif.rds
data/gene_coords.rds
data/gene_model_anno.rds
data/peak_set.rds
data/peak2gene_links.rds
data/coaccessibility_links.rds
data/track_info.rds
```

These files are extracted representations of the objects stored in
`archr_shiny_bundle.rds`:

| File | Bundle element | Description |
|---|---|---|
| `cell_tbl.rds` | `cell_tbl` | Data frame with one row per cell. Required columns are `cell`, `umap1`, `umap2`, and `cluster`; additional sample, condition, cell-type, or QC columns can be used for coloring and filtering. |
| `mat_list_gene_peaks_motif.rds` | `mat_list` | Named list of feature-by-cell matrices: `GeneScore`, `Motif`, and `Peak`. Matrix column names must match `cell_tbl$cell`; row names provide the gene, motif, or genomic peak identifiers shown in the app. Sparse `dgCMatrix` objects are recommended. |
| `gene_coords.rds` | `gene_coords` | Data frame used for gene search and locus selection. It must contain `symbol`, `seqnames`, `start`, and `end`. |
| `gene_model_anno.rds` | `gene_model_anno` | List of gene-model annotations containing `genes`, `exons`, and `TSS`, each represented as a `GRanges` object. These annotations are drawn in genomic track views. |
| `peak_set.rds` | `peak_set` | `GRanges` object containing the called accessible peaks. It is used to display peaks and map link endpoints to genomic intervals. |
| `peak2gene_links.rds` | `peak2gene_links` | ArchR peak-to-gene link object, commonly a `GRanges` or loop-like object, with genomic link coordinates and correlation/score metadata. It is used to draw regulatory links between peaks and candidate target genes. |
| `coaccessibility_links.rds` | `coaccessibility_links` | Optional ArchR co-accessibility link object describing correlated accessible regions. Link coordinates and scores are used to draw peak-to-peak regulatory connections. |
| `track_info.rds` | `track_info` | Data frame describing grouped coverage tracks. Required columns are `track`, the displayed group name, and `bw_file`, the path to its BigWig file relative to `data/`. The app creates or updates `bw_path` when loading the data. |

See [`data/README.md`](data/README.md) for the complete bundle structure and
inspection examples.

For GitHub submission, do not commit these large files directly. Upload them to an external archive and add the download URLs to `scripts/download_data.R`.

## Generate a Small Example Bundle

For testing without the full dataset, generate a tiny synthetic bundle:

```bash
Rscript scripts/create_example_bundle.R data/example
```

To run the app against the example bundle, generate it into `data/`:

```bash
Rscript scripts/create_example_bundle.R data
```

## Install dependencies

```r
install.packages(c(
  "shiny", "ggplot2", "dplyr", "Matrix", "RColorBrewer", "scico",
  "patchwork", "cowplot", "ggdendro", "plotly", "remotes",
  "BiocManager"
))

BiocManager::install(c(
  "rtracklayer", "GenomicRanges", "IRanges", "S4Vectors",
  "SummarizedExperiment", "SingleCellExperiment"
))

remotes::install_github("GreenleafLab/ArchR")
```

For a fully reproducible submission, run `renv::init()` after confirming the app works and commit `renv.lock`.

## Run locally

```r
shiny::runApp(".")
```

## Recommended GitHub submission workflow

1. Commit only app code, documentation, dependency files, and small metadata.
2. Put large `.rds` and `.bw` files in a release/archive, not the repository history.
3. Update `scripts/download_data.R` with stable URLs for the processed data bundle.
4. Test from a clean clone by running `source("scripts/download_data.R")`, then `shiny::runApp(".")`.
5. Add a citation or data-availability section once the manuscript/archive DOI is final.

## Generate the app from ArchR

See [docs/generate_scatac_shiny_tutorial.md](docs/generate_scatac_shiny_tutorial.md) for the full workflow used to generate the Shiny app from an ArchR project.
