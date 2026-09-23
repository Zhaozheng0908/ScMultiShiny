# General scRNA-seq Shiny App

This repository contains a Shiny app for exploring single-cell RNA-seq data prepared from a Seurat object.

## What to Upload to GitHub

Upload these files:

```text
app.R
R/helpers.R
scripts/prepare_shiny_data.R
scripts/create_example_sce.R
README.md
DESCRIPTION
LICENSE
.gitignore
data/README.md
data/example_sce.rds
```

Do not upload large or private data files such as:

```text
data/sce.rds
*.h5seurat
*.h5ad
*.loom
*.mtx
*.zip
```

The `.gitignore` file already excludes these files.

## Prepare Data from a Seurat Object

To generate a complete, directly runnable Shiny app from a Seurat object:

```bash
Rscript scripts/prepare_shiny_data.R \
  --seurat path/to/seurat_object.rds \
  --app-dir path/to/generated_scRNA_shiny \
  --assay RNA \
  --layer data
```

The generated directory contains `app.R`, `R/helpers.R`, and
`data/sce.rds`. Run it with `shiny::runApp("path/to/generated_scRNA_shiny")`.

To prepare only the data file for an existing copy of the app:

```bash
Rscript scripts/prepare_shiny_data.R \
  --seurat path/to/seurat_object.rds \
  --out data/sce.rds \
  --assay RNA \
  --layer data
```

The app expects:

```text
data/sce.rds
```

If `data/sce.rds` is not present, the app will try to load the small demo file:

```text
data/example_sce.rds
```

This file should contain a `SingleCellExperiment` object with:

- an expression assay named `exprs`
- cell metadata in `colData`
- at least one reduced dimension, preferably UMAP

## Run the App

In R:

```r
shiny::runApp()
```

Or from the shell:

```bash
Rscript -e "shiny::runApp('.', host = '127.0.0.1', port = 8767)"
```

## Create Example Data

To make a small GitHub-friendly example from a full `SingleCellExperiment`:

```bash
Rscript scripts/create_example_sce.R \
  --input path/to/full_sce.rds \
  --out data/example_sce.rds \
  --cells 500 \
  --group celltype
```

The included `data/example_sce.rds` is a 500-cell downsampled demo.
