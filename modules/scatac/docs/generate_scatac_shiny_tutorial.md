# Tutorial: Generate a scATAC-seq Shiny App from an ArchR Project

This tutorial describes how to generate the LPS scATAC-seq Shiny app starting from a completed ArchR project. The same workflow can be reused for another scATAC dataset by changing the project paths, grouping column, genome, and reduced-dimension names.

## 1. What the generator creates

The Shiny app has two parts:

```text
LPS_scatac_shiny/
├── app.R
├── R/
│   └── app_viewer_logic.R
└── data/
    ├── archr_shiny_bundle.rds
    └── GroupBigWigs/
        └── Anno/
            ├── CellType1.bw
            ├── CellType2.bw
            └── ...
```

The most important output is `archr_shiny_bundle.rds`. It contains:

- `cell_tbl`: cell metadata, UMAP coordinates, and the main cluster/cell-type column.
- `mat_list$GeneScore`: gene score or gene accessibility matrix.
- `mat_list$Motif`: motif deviation matrix.
- `mat_list$Peak`: peak matrix with genomic peak names.
- `gene_coords`: gene coordinates for gene search.
- `gene_model_anno`: gene/exon/TSS annotations for track plots.
- `peak_set`: ArchR peak set.
- `peak2gene_links`: peak-to-gene links.
- `coaccessibility_links`: optional co-accessibility links.
- `track_info`: table linking display names to BigWig files.

The BigWig files in `data/GroupBigWigs/<group_by_track>/` are used for genome-track visualization.

## 2. Required input

Start from an ArchR project that already has the analyses you want to expose in Shiny:

- A saved ArchR project directory, for example `ArchROutput`.
- A UMAP embedding, usually named `UMAP`.
- A cell annotation column for grouping, for example `Anno`.
- A matrix for gene scores, usually `GeneScoreMatrix`.
- Optional `PeakMatrix` and `MotifMatrix`.
- Reduced dimensions for peak-to-gene and co-accessibility analysis, for example `IterativeLSI_peak`.
- Peak set added to the project.

For the LPS app, the driver script uses:

```r
archr_project_dir <- file.path(project_dir, "ArchROutput")
cluster_col <- "Anno"
group_by_track <- "Anno"
embedding_name <- "UMAP"
reduced_dims_peak2gene <- "IterativeLSI_peak"
reduced_dims_coaccessibility <- "IterativeLSI_peak"
```

## 3. Install R packages

Install the packages in an R environment that can load your ArchR project:

```r
install.packages(c(
  "Matrix", "dplyr", "base64enc", "shiny", "ggplot2",
  "RColorBrewer", "scico", "patchwork", "cowplot",
  "ggdendro", "plotly", "remotes", "BiocManager"
))

BiocManager::install(c(
  "SummarizedExperiment", "GenomicRanges", "IRanges",
  "S4Vectors", "rtracklayer", "SingleCellExperiment",
  "BSgenome.Hsapiens.UCSC.hg38"
))

remotes::install_github("GreenleafLab/ArchR")
```

Use the matching `BSgenome` package for your dataset genome. For mouse, replace `BSgenome.Hsapiens.UCSC.hg38` with the appropriate mouse genome package and use `genome = "mm10"` or the correct ArchR genome name.

## 4. Edit the driver script

Use `scripts/prepare_archr_shiny.R` as the project-specific driver. For a new dataset, edit these paths first:

```r
project_dir <- "/path/to/project"
archr_project_dir <- file.path(project_dir, "ArchROutput")
output_dir <- file.path(project_dir, "shiny_outputs")
source("/path/to/shiny_repo/scripts/prepare_archr_shiny_inputs.R")
```

Then edit the main call:

```r
prepare_archr_shiny_inputs(
  project = proj,
  output_dir = output_dir,
  dataset_prefix = "LPS",
  genome = "hg38",
  threads = 8,
  embedding_name = "UMAP",
  cluster_col = "Anno",
  group_by_track = "Anno",
  export_gene_score_matrix = TRUE,
  export_peak_matrix = TRUE,
  export_motif_matrix = TRUE,
  gene_assay = "GeneScoreMatrix",
  motif_assay = "deviations",
  peak_binarize = FALSE,
  motif_binarize = FALSE,
  add_group_coverages = TRUE,
  add_peak2gene = TRUE,
  reduced_dims_peak2gene = "IterativeLSI_peak",
  add_coaccessibility = TRUE,
  reduced_dims_coaccessibility = "IterativeLSI_peak",
  coaccessibility_cor_cutoff = 0.5,
  coaccessibility_resolution = 1,
  coaccessibility_return_loops = TRUE,
  create_shiny_app = TRUE,
  app_dir = "/path/to/LPS_scatac_shiny",
  reuse_existing = TRUE,
  save_updated_project = TRUE,
  verbose = TRUE
)
```

The most common fields to change are:

- `dataset_prefix`: prefix used for legacy fallback file names.
- `genome`: ArchR genome name, such as `hg38` or `mm10`.
- `cluster_col`: cell metadata column used as the default UMAP label.
- `group_by_track`: cell metadata column used to make grouped BigWig tracks.
- `gene_assay`: usually `GeneScoreMatrix`; use another matrix only if the app should expose it as the main gene feature matrix.
- `motif_assay`: often `deviations` for chromVAR-like motif deviations.
- `reduced_dims_peak2gene`: reduced dimensions available in `names(proj@reducedDims)`.
- `reduced_dims_coaccessibility`: reduced dimensions available in `names(proj@reducedDims)`.
- `app_dir`: final Shiny app folder.

## 5. Run the generator

Run the driver from the command line:

```bash
Rscript scripts/prepare_archr_shiny.R
```

On a cluster, run it as a batch job with enough memory and time. Matrix export and BigWig generation can be large. For the LPS app, the generated data were tens of GB, so this should be treated as an HPC job rather than a laptop job.

If the run is interrupted, keep `reuse_existing = TRUE`. The function will reuse existing RDS and BigWig outputs when possible.

## 6. Expected outputs

After a successful run, `output_dir` should contain:

```text
archr_shiny_bundle.rds
GroupBigWigs/
  Anno/
    *.bw
```

If `write_legacy_aliases = TRUE`, it can also write separate files:

```text
cell_tbl.rds
mat_list_gene_peaks_motif.rds
gene_coords.rds
gene_model_anno.rds
peak_set.rds
peak2gene_links.rds
coaccessibility_links.rds
track_info.rds
```

Each separate file corresponds directly to an element of the combined bundle:
`cell_tbl.rds` stores cell metadata and UMAP coordinates;
`mat_list_gene_peaks_motif.rds` stores the feature-by-cell gene score, motif,
and peak matrices; `gene_coords.rds` and `gene_model_anno.rds` provide gene
locations and gene models; `peak_set.rds` stores called peaks;
`peak2gene_links.rds` and `coaccessibility_links.rds` store regulatory links;
and `track_info.rds` maps displayed track names to grouped BigWig files. See
[`data/README.md`](../data/README.md) for required classes, columns, and an R
validation example.

When `create_shiny_app = TRUE`, the app folder should contain:

```text
app.R
R/app_viewer_logic.R
data/archr_shiny_bundle.rds
data/GroupBigWigs/<group_by_track>/*.bw
```

## 7. Test the Shiny app locally

From the app folder:

```r
shiny::runApp(".")
```

Check these views before sharing:

- UMAP colored by cell type or metadata.
- Feature plots for gene score, motif, and peak features.
- Co-expression or pairwise feature plots.
- Motif summary/heatmap plots.
- Track plot for a known marker gene.
- Peak-to-gene and co-accessibility links on a known locus.
- Download buttons for plots.

If the track plot is blank, check `data/track_info.rds` or `bundle$track_info` and confirm that each `bw_file` path points to a real file under `data/GroupBigWigs/<group_by_track>/`.

## 8. Prepare the GitHub submission

Do not commit the large runtime files directly to GitHub. Keep the repository lightweight:

```text
app.R
R/app_viewer_logic.R
scripts/prepare_archr_shiny_inputs.R
scripts/prepare_archr_shiny.R
scripts/download_data.R
docs/generate_scatac_shiny_tutorial.md
README.md
DESCRIPTION
```

Upload these large files separately:

```text
data/archr_shiny_bundle.rds
data/GroupBigWigs/<group_by_track>/*.bw
```

Good places for large files are Zenodo, Figshare, institutional object storage, or GitHub Release assets. After upload, edit `scripts/download_data.R` with the stable URLs so users can run:

```r
source("scripts/download_data.R")
shiny::runApp(".")
```

## 9. Troubleshooting

If `Embedding UMAP not found` appears, inspect available embeddings:

```r
names(proj@embeddings)
```

If `reducedDims not found` appears, inspect:

```r
names(proj@reducedDims)
```

If motif export fails, confirm that the project has a `MotifMatrix` and that the assay is named `deviations`:

```r
se <- ArchR::getMatrixFromProject(proj, useMatrix = "MotifMatrix")
SummarizedExperiment::assayNames(se)
```

If peak export fails, confirm that the project has a `PeakMatrix`:

```r
ArchR::getAvailableMatrices(proj)
```

If BigWigs are missing, rerun with:

```r
add_group_coverages = TRUE
reuse_existing = FALSE
```

If output files are extremely large, that is expected for full scATAC matrices. Use an external data archive for the Shiny data and keep GitHub focused on code and documentation.
