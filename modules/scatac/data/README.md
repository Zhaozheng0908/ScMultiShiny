# App data

Large runtime files are not tracked in Git.

Download or generate the processed scATAC-seq Shiny data here before running the app. The preferred layout is:

```text
data/archr_shiny_bundle.rds
data/GroupBigWigs/Anno/*.bw
```

## Bundle contents

`archr_shiny_bundle.rds` is a single RDS file containing a named R list:

```r
bundle <- list(
  cell_tbl = cell_tbl,
  mat_list = mat_list,
  gene_coords = gene_coords,
  gene_model_anno = gene_model_anno,
  peak_set = peak_set,
  peak2gene_links = peak2gene_links,
  coaccessibility_links = coaccessibility_links,
  track_info = track_info
)
```

The same objects can be supplied as separate files when the combined bundle is
not present:

| Extracted file | Expected object and purpose |
|---|---|
| `cell_tbl.rds` | A `data.frame` with one row per cell. `cell` is the unique cell identifier, `umap1` and `umap2` are embedding coordinates, and `cluster` is the default annotation. Other metadata columns are retained for interactive grouping, coloring, and filtering. |
| `mat_list_gene_peaks_motif.rds` | A named `list` containing `GeneScore`, `Motif`, and `Peak` feature-by-cell matrices. Columns must use the same cell identifiers as `cell_tbl$cell`. Rows are named with gene symbols, motif identifiers, or peak coordinates such as `chr1:1000-1500`. Sparse `Matrix::dgCMatrix` objects reduce memory use. |
| `gene_coords.rds` | A `data.frame` with `symbol`, `seqnames`, `start`, and `end`. The app uses it to translate a selected gene into a genomic viewing region. Coordinates must use the same genome build and chromosome naming style as the peaks and BigWigs. |
| `gene_model_anno.rds` | A named `list` containing `genes`, `exons`, and `TSS` as `GenomicRanges::GRanges` objects. Gene symbols should be present in the range metadata, normally as `symbol` or `name`, so gene models can be labeled in track plots. |
| `peak_set.rds` | A `GenomicRanges::GRanges` object containing all called peaks. Its genome build must match `gene_coords`, gene annotations, links, and BigWig tracks. |
| `peak2gene_links.rds` | Peak-to-gene relationships returned by ArchR, usually from `getPeak2GeneLinks()`. The object stores the two genomic endpoints and a correlation or link score, allowing the app to draw arcs from regulatory peaks to candidate gene TSS positions. |
| `coaccessibility_links.rds` | Optional co-accessibility relationships returned by ArchR, usually from `getCoAccessibility(..., returnLoops = TRUE)`. The object stores linked genomic regions and a co-accessibility score for peak-to-peak arcs. Use `NULL` when these links are unavailable. |
| `track_info.rds` | A `data.frame` with one row per coverage track. `track` is the label displayed in Shiny and `bw_file` is the BigWig path relative to `data/`, for example `GroupBigWigs/Anno/Macrophages.bw`. A resolved `bw_path` column may also be included but is rebuilt by the app. |

`peak2gene_links` and `coaccessibility_links` may retain the native ArchR
loop-like representation. The app normalizes common ArchR and `GRanges`
formats during plotting.

## Inspect a generated bundle

```r
bundle <- readRDS("data/archr_shiny_bundle.rds")

names(bundle)
str(bundle$cell_tbl)
lapply(bundle$mat_list, dim)
bundle$gene_model_anno
bundle$peak_set
head(bundle$track_info)

stopifnot(
  all(c("cell", "umap1", "umap2", "cluster") %in% names(bundle$cell_tbl)),
  all(c("GeneScore", "Motif", "Peak") %in% names(bundle$mat_list)),
  all(vapply(
    bundle$mat_list,
    function(x) all(colnames(x) %in% bundle$cell_tbl$cell),
    logical(1)
  ))
)
```

See `../README.md` and `../scripts/download_data.R`.

For a tiny synthetic test dataset, run:

```bash
Rscript ../scripts/create_example_bundle.R .
```
