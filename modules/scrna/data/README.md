# Data directory

Place the app-ready SingleCellExperiment file here as:

```text
data/sce.rds
```

Generate it from a Seurat object with:

```bash
Rscript scripts/prepare_shiny_data.R \
  --seurat path/to/seurat_object.rds \
  --out data/sce.rds \
  --assay RNA \
  --layer data
```

To create a complete runnable app instead of only this data file, use:

```bash
Rscript scripts/prepare_shiny_data.R \
  --seurat path/to/seurat_object.rds \
  --app-dir path/to/generated_scRNA_shiny \
  --assay RNA \
  --layer data
```

Large `.rds`, `.h5ad`, `.h5seurat`, `.loom`, and matrix files are ignored by Git so private or oversized data is not accidentally uploaded.

A small public demo file can be committed as:

```text
data/example_sce.rds
```
