suppressPackageStartupMessages({
  library(ArchR)
  library(BSgenome.Hsapiens.UCSC.hg38)
})

# Edit these paths before running.
project_dir <- "/path/to/archr/project"
archr_project_dir <- file.path(project_dir, "ArchROutput")
output_dir <- file.path(project_dir, "LPS_shiny_outputs")
app_dir <- "/path/to/LPS_scatac_shiny"

source(file.path(app_dir, "scripts", "prepare_archr_shiny_inputs.R"))

proj <- loadArchRProject(archr_project_dir)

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
  app_dir = app_dir,
  reuse_existing = TRUE,
  save_updated_project = TRUE,
  verbose = TRUE
)
