suppressPackageStartupMessages({
  library(ArchR)
  library(Matrix)
  library(dplyr)
  library(SummarizedExperiment)
  library(GenomicRanges)
  library(BSgenome.Hsapiens.UCSC.hg38)
  library(base64enc)
})

`%||%` <- function(a, b) {
  if (!is.null(a) && length(a) > 0 && !all(is.na(a))) {
    a
  } else {
    b
  }
}

clean_archr_cell_names <- function(x, strip_sample_prefix = TRUE) {
  x <- as.character(x)
  if (!strip_sample_prefix) {
    return(x)
  }

  has_prefix <- grepl("#", x, fixed = TRUE)
  x[has_prefix] <- sub("^[^#]+#", "", x[has_prefix])
  x
}

resolve_archr_project <- function(project, genome = NULL, threads = 8, verbose = TRUE) {
  if (!is.null(genome)) {
    addArchRGenome(genome)
  }
  addArchRThreads(threads)
  addArchRLocking(locking = TRUE)

  if (inherits(project, "ArchRProject")) {
    if (verbose) {
      message("Using supplied ArchRProject object.")
    }
    return(project)
  }

  if (!is.character(project) || length(project) != 1 || !dir.exists(project)) {
    stop("`project` must be an ArchRProject or a valid ArchR project directory.")
  }

  if (verbose) {
    message("Loading ArchR project from: ", project)
  }
  loadArchRProject(path = project)
}

resolve_embedding_name <- function(proj, embedding_name = "UMAP") {
  available_embeddings <- names(proj@embeddings)
  matched_embedding <- available_embeddings[tolower(available_embeddings) == tolower(embedding_name)][1]

  if (is.na(matched_embedding)) {
    stop(
      "Embedding `", embedding_name, "` not found. Available embeddings: ",
      paste(available_embeddings, collapse = ", ")
    )
  }

  matched_embedding
}

extract_embedding_df <- function(proj, embedding_name = "UMAP", strip_sample_prefix = TRUE) {
  embedding_name <- resolve_embedding_name(proj, embedding_name = embedding_name)
  embedding_df <- as.data.frame(
    getEmbedding(ArchRProj = proj, embedding = embedding_name, returnDF = TRUE)
  )

  if (ncol(embedding_df) < 2) {
    stop("Embedding `", embedding_name, "` must contain at least two dimensions.")
  }

  dim_cols <- match(tolower(c("UMAP1", "UMAP2")), tolower(colnames(embedding_df)))
  if (any(is.na(dim_cols))) {
    dim_cols <- seq_len(2)
  }

  embedding_df$cell <- clean_archr_cell_names(rownames(embedding_df), strip_sample_prefix = strip_sample_prefix)
  embedding_df$umap1 <- embedding_df[[dim_cols[1]]]
  embedding_df$umap2 <- embedding_df[[dim_cols[2]]]
  embedding_df[, c("cell", "umap1", "umap2"), drop = FALSE]
}

extract_archr_metadata <- function(proj, strip_sample_prefix = TRUE) {
  meta <- as.data.frame(getCellColData(proj))
  meta$cell <- clean_archr_cell_names(rownames(meta), strip_sample_prefix = strip_sample_prefix)
  meta <- meta %>% dplyr::select(cell, everything())
  rownames(meta) <- NULL
  meta
}

extract_archr_matrix <- function(
  proj,
  use_matrix,
  assay_name = NULL,
  binarize = FALSE,
  feature_name_fn = NULL,
  strip_sample_prefix = TRUE
) {
  se <- getMatrixFromProject(
    ArchRProj = proj,
    useMatrix = use_matrix,
    binarize = binarize
  )

  assay_to_use <- assay_name %||% use_matrix
  if (!assay_to_use %in% assayNames(se)) {
    stop(
      "Assay `", assay_to_use, "` not found in `", use_matrix, "`. Available assays: ",
      paste(assayNames(se), collapse = ", ")
    )
  }

  mat <- assay(se, assay_to_use)
  colnames(mat) <- clean_archr_cell_names(colnames(se), strip_sample_prefix = strip_sample_prefix)

  if (!is.null(feature_name_fn)) {
    rownames(mat) <- feature_name_fn(se)
  } else if ("name" %in% colnames(as.data.frame(rowData(se)))) {
    rownames(mat) <- as.character(rowData(se)$name)
  }

  methods::as(mat, "dgCMatrix")
}

align_matrix_to_cells <- function(mat, cell_names) {
  keep <- intersect(cell_names, colnames(mat))
  if (length(keep) == 0) {
    stop("No overlapping cell names were found between metadata and matrix columns.")
  }
  mat[, keep, drop = FALSE]
}

build_archr_cell_tbl <- function(meta, embedding_df, cluster_col = NULL, default_cluster = "All Cells") {
  cell_tbl <- dplyr::left_join(embedding_df, meta, by = "cell")

  if (!is.null(cluster_col) && cluster_col %in% colnames(cell_tbl)) {
    cell_tbl$cluster <- as.character(cell_tbl[[cluster_col]])
  } else {
    candidates <- c("cluster", "Cluster", "Clusters", "celltype", "CellType", "cell_type", "group", "Group")
    picked <- candidates[candidates %in% colnames(cell_tbl)][1]
    if (!is.na(picked)) {
      cell_tbl$cluster <- as.character(cell_tbl[[picked]])
    } else {
      cell_tbl$cluster <- rep(default_cluster, nrow(cell_tbl))
    }
  }

  cell_tbl <- cell_tbl %>%
    dplyr::select(cell, umap1, umap2, cluster, everything())
  cell_tbl <- cell_tbl[!duplicated(cell_tbl$cell), , drop = FALSE]
  rownames(cell_tbl) <- NULL
  cell_tbl
}

extract_archr_track_bundle <- function(
  proj,
  output_dir,
  group_by_track = "group_by_track",
  add_group_coverages = TRUE,
  add_peak2gene = TRUE,
  add_coaccessibility = FALSE,
  gene_assay = "GeneExpressionMatrix",
  reduced_dims_peak2gene = "LSI_Combined",
  reduced_dims_coaccessibility = "LSI_Combined",
  coaccessibility_cor_cutoff = 0.5,
  coaccessibility_resolution = 1,
  coaccessibility_return_loops = TRUE,
  track_tile_size = 100,
  track_max_cells = 5000,
  track_ceiling = 4,
  write_component_files = FALSE,
  save_updated_project = FALSE,
  reuse_existing = TRUE,
  verbose = TRUE
) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  track_dir <- file.path(output_dir, "tracks")
  dir.create(track_dir, recursive = TRUE, showWarnings = FALSE)
  bw_output_dir <- file.path(output_dir, "GroupBigWigs", group_by_track)
  dir.create(bw_output_dir, recursive = TRUE, showWarnings = FALSE)

  read_existing_rds <- function(filename) {
    path <- file.path(output_dir, filename)
    if (!isTRUE(reuse_existing) || !file.exists(path)) {
      return(NULL)
    }

    tryCatch(
      {
        if (verbose) {
          message("Reusing existing ", filename, ".")
        }
        readRDS(path)
      },
      error = function(e) {
        warning("Could not read existing ", filename, "; regenerating it. ", conditionMessage(e), call. = FALSE)
        NULL
      }
    )
  }

  write_component_if_needed <- function(object, filename) {
    path <- file.path(output_dir, filename)
    if (isTRUE(reuse_existing) && file.exists(path)) {
      if (verbose) {
        message("Keeping existing ", filename, ".")
      }
      return(invisible(path))
    }

    write_shiny_rds(object, output_dir, filename)
    invisible(path)
  }

  track_info <- read_existing_rds("track_info.rds")
  existing_bigwig_files <- list.files(bw_output_dir, pattern = "\\.(bw|bigWig)$", full.names = FALSE)
  if (is.null(track_info) && length(existing_bigwig_files) > 0) {
    track_info <- data.frame(
      track = tools::file_path_sans_ext(existing_bigwig_files),
      bw_file = file.path("GroupBigWigs", group_by_track, existing_bigwig_files),
      stringsAsFactors = FALSE
    )
    if (verbose) {
      message("Reusing existing BigWig files in: ", bw_output_dir)
    }
  }
  reusable_bigwigs <- isTRUE(reuse_existing) &&
    is.data.frame(track_info) &&
    all(c("track", "bw_file") %in% colnames(track_info)) &&
    nrow(track_info) > 0 &&
    all(file.exists(file.path(output_dir, as.character(track_info$bw_file))))

  if (add_group_coverages && !reusable_bigwigs) {
    if (verbose) {
      message("Generating group coverages by `", group_by_track, "`.")
    }
    proj <- addGroupCoverages(ArchRProj = proj, groupBy = group_by_track, force = !isTRUE(reuse_existing))

    getGroupBW(
      ArchRProj = proj,
      groupBy = group_by_track,
      normMethod = "ReadsInTSS",
      tileSize = track_tile_size,
      maxCells = track_max_cells,
      ceiling = track_ceiling,
      verbose = verbose,
      threads = getArchRThreads(),
      logFile = createLogFile("getGroupBW")
    )
  } else if (add_group_coverages && verbose) {
    message("Reusing existing BigWig files; skipping addGroupCoverages() and getGroupBW().")
  }

  peak2gene_links <- read_existing_rds("peak2gene_links.rds")
  if (add_peak2gene && is.null(peak2gene_links)) {
    reduced_dims_names <- names(proj@reducedDims)
    if (reduced_dims_peak2gene %in% reduced_dims_names) {
      if (verbose) {
        message("Computing peak-to-gene links with `", reduced_dims_peak2gene, "`.")
      }
      proj <- addPeak2GeneLinks(
        ArchRProj = proj,
        reducedDims = reduced_dims_peak2gene,
        useMatrix = gene_assay
      )
    } else if (verbose) {
      warning(
        "`", reduced_dims_peak2gene, "` not found. Skipping addPeak2GeneLinks(). Available reducedDims: ",
        paste(reduced_dims_names, collapse = ", ")
      )
    }
  } else if (add_peak2gene && verbose) {
    message("Reusing existing peak-to-gene links; skipping addPeak2GeneLinks().")
  }

  coaccessibility_links <- read_existing_rds("coaccessibility_links.rds")
  if (add_coaccessibility && is.null(coaccessibility_links)) {
    reduced_dims_names <- names(proj@reducedDims)
    if (reduced_dims_coaccessibility %in% reduced_dims_names) {
      if (verbose) {
        message("Computing co-accessibility links with `", reduced_dims_coaccessibility, "`.")
      }
      proj <- addCoAccessibility(
        ArchRProj = proj,
        reducedDims = reduced_dims_coaccessibility,
        corCutOff = coaccessibility_cor_cutoff
      )
    } else if (verbose) {
      warning(
        "`", reduced_dims_coaccessibility, "` not found. Skipping addCoAccessibility(). Available reducedDims: ",
        paste(reduced_dims_names, collapse = ", ")
      )
    }
  } else if (add_coaccessibility && verbose) {
    message("Reusing existing co-accessibility links; skipping addCoAccessibility().")
  }

  gene_coords <- read_existing_rds("gene_coords.rds")
  gene_model_anno <- read_existing_rds("gene_model_anno.rds")
  if (is.null(gene_coords) || is.null(gene_model_anno)) {
    gene_anno <- getGeneAnnotation(proj)
    gene_coords <- gene_coords %||% as.data.frame(gene_anno$genes)[, c("symbol", "seqnames", "start", "end"), drop = FALSE]
    gene_model_anno <- gene_model_anno %||% list(
      genes = gene_anno$genes,
      exons = gene_anno$exons,
      TSS = gene_anno$TSS
    )
  }

  peak_set <- read_existing_rds("peak_set.rds")
  if (is.null(peak_set)) {
    peak_set <- getPeakSet(proj)
  }
  if (is.null(peak2gene_links)) {
    peak2gene_links <- tryCatch(getPeak2GeneLinks(proj), error = function(...) NULL)
  }
  if (is.null(coaccessibility_links)) {
    coaccessibility_links <- tryCatch(
      getCoAccessibility(
        ArchRProj = proj,
        corCutOff = coaccessibility_cor_cutoff,
        resolution = coaccessibility_resolution,
        returnLoops = coaccessibility_return_loops
      ),
      error = function(...) NULL
    )
  }

  bw_dir <- file.path(getOutputDirectory(proj), "GroupBigWigs", group_by_track)
  if (!reusable_bigwigs) {
    track_info <- data.frame(track = character(0), bw_file = character(0), stringsAsFactors = FALSE)
  }
  if (!reusable_bigwigs && dir.exists(bw_dir)) {
    bw_files <- list.files(bw_dir, pattern = "\\.(bw|bigWig)$", full.names = FALSE)
    if (length(bw_files) > 0) {
      strip_archr_bigwig_suffix <- function(x) {
        sub("-TileSize-.*-ArchR$", "", x)
      }

      safe_track_filename <- function(x) {
        x <- gsub("[^A-Za-z0-9._-]+", "_", x)
        x <- gsub("_+", "_", x)
        x <- sub("^_", "", x)
        x <- sub("_$", "", x)
        ifelse(nzchar(x), x, "track")
      }

      track_labels <- strip_archr_bigwig_suffix(tools::file_path_sans_ext(bw_files))
      alias_stems <- make.unique(safe_track_filename(track_labels), sep = "_")

      for (i in seq_along(bw_files)) {
        dest_bw <- file.path(bw_output_dir, paste0(alias_stems[i], ".bw"))
        if (isTRUE(reuse_existing) && file.exists(dest_bw)) {
          if (verbose) {
            message("Keeping existing BigWig: ", dest_bw)
          }
        } else {
          file.copy(
            from = file.path(bw_dir, bw_files[i]),
            to = dest_bw,
            overwrite = TRUE,
            copy.mode = TRUE,
            copy.date = TRUE
          )
        }
      }

      track_info <- data.frame(
        track = track_labels,
        bw_file = file.path("GroupBigWigs", group_by_track, paste0(alias_stems, ".bw")),
        stringsAsFactors = FALSE
      )
    }
  }

  if (isTRUE(write_component_files)) {
    write_component_if_needed(gene_coords, "gene_coords.rds")
    write_component_if_needed(gene_model_anno, "gene_model_anno.rds")
    write_component_if_needed(peak_set, "peak_set.rds")
    write_component_if_needed(peak2gene_links, "peak2gene_links.rds")
    write_component_if_needed(coaccessibility_links, "coaccessibility_links.rds")
    write_component_if_needed(track_info, "track_info.rds")
  }

  if (save_updated_project) {
    if (verbose) {
      message("Saving updated ArchR project back to disk.")
    }
    saveArchRProject(
      ArchRProj = proj,
      outputDirectory = getOutputDirectory(proj),
      load = FALSE
    )
  }

  list(
    project = proj,
    gene_coords = gene_coords,
    gene_model_anno = gene_model_anno,
    peak_set = peak_set,
    peak2gene_links = peak2gene_links,
    coaccessibility_links = coaccessibility_links,
    track_info = track_info
  )
}

write_shiny_rds <- function(object, output_dir, filename) {
  saveRDS(object, file.path(output_dir, filename), compress = FALSE)
}


decode_embedded_text <- function(x) {
  raw <- base64enc::base64decode(x)
  mem <- gzcon(rawConnection(raw, open = "rb"))
  on.exit(close(mem), add = TRUE)
  paste(readLines(mem, warn = FALSE), collapse = "\n")
}

create_archr_shiny_template <- function(app_dir, overwrite = FALSE, verbose = TRUE) {
  app_file <- file.path(app_dir, "app.R")
  logic_dir <- file.path(app_dir, "R")
  logic_file <- file.path(logic_dir, "app_viewer_logic.R")

  if (!overwrite && file.exists(app_file) && file.exists(logic_file)) {
    if (verbose) {
      message("Shiny template already exists at: ", app_dir)
    }
    return(normalizePath(app_dir, winslash = "/", mustWork = TRUE))
  }

  dir.create(app_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(logic_dir, recursive = TRUE, showWarnings = FALSE)

  writeLines(decode_embedded_text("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"), app_file)
  writeLines(decode_embedded_text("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"), logic_file)

  if (verbose) {
    message("Created Shiny template at: ", app_dir)
  }

  normalizePath(app_dir, winslash = "/", mustWork = TRUE)
}

resolve_shiny_template_dir <- function(app_template_dir = NULL, app_dir = NULL, output_dir = NULL) {
  calling_file <- NULL
  for (i in rev(seq_len(sys.nframe()))) {
    ofile <- tryCatch(sys.frame(i)$ofile, error = function(...) NULL)
    if (!is.null(ofile)) {
      calling_file <- normalizePath(ofile, winslash = "/", mustWork = FALSE)
      break
    }
  }
  calling_dir <- if (!is.null(calling_file)) dirname(calling_file) else normalizePath(getwd(), winslash = "/", mustWork = FALSE)

  candidates <- unique(c(
    app_template_dir,
    app_dir,
    if (!is.null(app_dir)) file.path(app_dir, "pbmc_shiny_app") else NULL,
    if (!is.null(output_dir)) file.path(output_dir, "pbmc_shiny_app") else NULL,
    file.path(calling_dir, "LPS_scatac_shiny"),
    file.path(calling_dir, "pbmc_shiny_app"),
    file.path(calling_dir, "PbmcArchRShiny", "pbmc_shiny_app"),
    Sys.getenv("ARCHR_SHINY_TEMPLATE_DIR", unset = "")
  ))
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]

  for (candidate in candidates) {
    app_file <- file.path(candidate, "app.R")
    logic_file <- file.path(candidate, "R", "app_viewer_logic.R")
    if (dir.exists(candidate) && file.exists(app_file) && file.exists(logic_file)) {
      return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
    }
  }

  if (!is.null(app_dir) && nzchar(app_dir)) {
    return(create_archr_shiny_template(app_dir = app_dir, overwrite = FALSE, verbose = TRUE))
  }

  stop(
    "Could not find a Shiny template directory. Set `app_template_dir` or the ARCHR_SHINY_TEMPLATE_DIR environment variable to a directory containing app.R and R/app_viewer_logic.R."
  )
}

patch_archr_shiny_app <- function(app_file, dataset_prefix = NULL) {
  app_text <- paste(readLines(app_file, warn = FALSE), collapse = "\n")
  dataset_prefix <- dataset_prefix %||% "dataset"

  if (!grepl("library\\(ArchR\\)", app_text)) {
    app_text <- sub(
      "suppressPackageStartupMessages\\(\\{",
      "suppressPackageStartupMessages({\n  library(ArchR)",
      app_text
    )
  }

  app_text <- sub(
    "app_dir <- getwd\\(\\)\\ndata_dir <- file\\.path\\(app_dir, \"data\"\\)",
    paste(
      "app_dir <- getwd()",
      "data_dir <- if (dir.exists(file.path(app_dir, \"data\"))) {",
      "  file.path(app_dir, \"data\")",
      "} else {",
      "  app_dir",
      "}",
      sep = "\n"
    ),
    app_text
  )

  replacement_block <- paste(
    "resolve_bundle_file <- function(data_dir, candidates) {",
    "  hit <- candidates[file.exists(file.path(data_dir, candidates))][1]",
    "  if (is.na(hit) || !nzchar(hit)) {",
    "    stop(",
    "      \"Could not find any of these files in \", data_dir, \": \",",
    "      paste(candidates, collapse = \", \")",
    "    )",
    "  }",
    "  file.path(data_dir, hit)",
    "}",
    "",
    "load_demo_bundle <- function(data_dir) {",
    "  bundle_file <- file.path(data_dir, \"archr_shiny_bundle.rds\")",
    "  if (file.exists(bundle_file)) {",
    "    bundle <- tryCatch(",
    "      readRDS(bundle_file),",
    "      error = function(e) {",
    "        stop(\"Could not read \", bundle_file, \". Regenerate it with the updated prepare_archr_shiny_inputs.R so the large bundle is saved uncompressed. Original error: \", conditionMessage(e), call. = FALSE)",
    "      }",
    "    )",
    "  } else {",
    "    bundle <- list(",
    sprintf("      cell_tbl = readRDS(resolve_bundle_file(data_dir, c(\"%s_cell_tbl.rds\", \"cell_tbl.rds\", \"DCT_cell_tbl.rds\"))),", dataset_prefix),
    sprintf("      mat_list = readRDS(resolve_bundle_file(data_dir, c(\"%s_mat_list_gene_peaks_motif.rds\", \"mat_list_gene_peaks_motif.rds\", \"DCT_mat_list_gene_peaks_motif.rds\"))),", dataset_prefix),
    "      gene_coords = readRDS(resolve_bundle_file(data_dir, c(\"gene_coords.rds\"))),",
    "      gene_model_anno = readRDS(resolve_bundle_file(data_dir, c(\"gene_model_anno.rds\"))),",
    "      peak_set = readRDS(resolve_bundle_file(data_dir, c(\"peak_set.rds\"))),",
    "      peak2gene_links = readRDS(resolve_bundle_file(data_dir, c(\"peak2gene_links.rds\"))),",
    "      coaccessibility_links = if (file.exists(file.path(data_dir, \"coaccessibility_links.rds\"))) readRDS(file.path(data_dir, \"coaccessibility_links.rds\")) else NULL,",
    "      track_info = readRDS(resolve_bundle_file(data_dir, c(\"track_info.rds\")))",
    "    )",
    "  }",
    "",
    "  bundle$mat_list <- normalize_mat_list(bundle$mat_list, as.character(bundle$cell_tbl$cell))",
    "  bundle$track_info <- normalize_track_info(bundle$track_info, data_dir = data_dir)",
    "  validate_app_bundle(bundle)",
    "}",
    "",
    "build_bundle_from_uploads <- function(base_bundle, sce_path = NULL, track_support_paths = NULL, bigwig_paths = NULL) {",
    sep = "\n"
  )

  app_text <- sub(
    "(?s)load_demo_bundle <- function\\(data_dir\\) \\{.*?\\n\\}\\n\\nbuild_bundle_from_uploads <- function\\(base_bundle, sce_path = NULL, track_support_paths = NULL, bigwig_paths = NULL\\) \\{",
    replacement_block,
    app_text,
    perl = TRUE
  )

  app_text <- sub(
    "source\\(logic_file, local = TRUE\\)",
    paste(
      "app_env <- environment()",
      "app_env$archr_palettes <- archr_palettes",
      "app_env$archr_palette_choices <- archr_palette_choices",
      "source(logic_file, local = app_env)",
      sep = "\n"
    ),
    app_text
  )

  app_text <- gsub(
    "device = cairo_pdf",
    "device = grDevices::pdf",
    app_text,
    fixed = TRUE
  )

  if (!grepl("\"coaccessibility_links.rds\" %in% names\\(support_lookup\\)", app_text)) {
    app_text <- sub(
      "    if \\(\"peak2gene_links\\.rds\" %in% names\\(support_lookup\\)\\) \\{\n      bundle\\$peak2gene_links <- readRDS\\(support_lookup\\[\\[\"peak2gene_links\\.rds\"\\]\\]\\)\n    \\}",
      paste(
        "    if (\"peak2gene_links.rds\" %in% names(support_lookup)) {",
        "      bundle$peak2gene_links <- readRDS(support_lookup[[\"peak2gene_links.rds\"]])",
        "    }",
        "    if (\"coaccessibility_links.rds\" %in% names(support_lookup)) {",
        "      bundle$coaccessibility_links <- readRDS(support_lookup[[\"coaccessibility_links.rds\"]])",
        "    }",
        sep = "\n"
      ),
      app_text,
      perl = TRUE
    )
  }

  if (!grepl("Failed to create \", toupper\\(format\\), \" download file", app_text)) {
    app_text <- sub(
      "(\\n\\s*\\}\\n\\n\\s*fname\\n\\})",
      paste(
        "",
        "  if (!file.exists(fname) || is.na(file.info(fname)$size) || file.info(fname)$size == 0) {",
        "    stop(\"Failed to create \", toupper(format), \" download file.\", call. = FALSE)",
        "  }",
        "\\1",
        sep = "\n"
      ),
      app_text,
      perl = TRUE
    )
  }

  writeLines(app_text, app_file)
  invisible(app_file)
}

patch_archr_shiny_logic <- function(logic_file) {
  logic_text <- paste(readLines(logic_file, warn = FALSE), collapse = "\n")
  if (!grepl("exists\\(\"archr_palette_choices\"", logic_text, fixed = FALSE)) {
    prefix <- paste(
      'if (!exists("archr_palettes", inherits = TRUE)) {',
      '  archr_palettes <- get("ArchRPalettes", envir = asNamespace("ArchR"))',
      '}',
      'if (!exists("archr_palette_choices", inherits = TRUE)) {',
      '  archr_palette_choices <- setNames(names(archr_palettes), names(archr_palettes))',
      '}',
      "",
      sep = "\n"
    )
    logic_text <- paste0(prefix, logic_text)
    writeLines(logic_text, logic_file)
  }
  invisible(logic_file)
}

copy_shiny_support_files <- function(src_dir, dest_dir, overwrite = TRUE) {
  if (!dir.exists(src_dir)) {
    return(invisible(character(0)))
  }

  rel_paths <- list.files(src_dir, recursive = TRUE, full.names = FALSE, include.dirs = FALSE)
  rel_paths <- rel_paths[file.exists(file.path(src_dir, rel_paths))]
  if (length(rel_paths) == 0) {
    return(invisible(character(0)))
  }

  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  copied <- character(0)
  for (rel_path in rel_paths) {
    src_file <- file.path(src_dir, rel_path)
    dest_file <- file.path(dest_dir, rel_path)
    dir.create(dirname(dest_file), recursive = TRUE, showWarnings = FALSE)
    ok <- file.copy(src_file, dest_file, overwrite = overwrite, recursive = FALSE, copy.mode = TRUE, copy.date = TRUE)
    if (isTRUE(ok)) {
      copied <- c(copied, dest_file)
    }
  }

  invisible(copied)
}

scaffold_archr_shiny_app <- function(
  bundle_dir,
  project_dir,
  group_by_track,
  dataset_prefix = NULL,
  app_dir = file.path(bundle_dir, "shiny_app"),
  app_template_dir = NULL,
  overwrite_app = TRUE,
  write_legacy_aliases = FALSE,
  reuse_existing = TRUE,
  verbose = TRUE
) {
  data_dir <- file.path(app_dir, "data")
  app_file <- file.path(app_dir, "app.R")
  logic_file <- file.path(app_dir, "R", "app_viewer_logic.R")

  support_files <- "archr_shiny_bundle.rds"
  if (isTRUE(write_legacy_aliases)) {
    support_files <- c(
      support_files,
      "cell_tbl.rds",
      "mat_list_gene_peaks_motif.rds",
      "gene_coords.rds",
      "gene_model_anno.rds",
      "peak_set.rds",
      "peak2gene_links.rds",
      "coaccessibility_links.rds",
      "track_info.rds"
    )
  }
  available_support_files <- unique(support_files[file.exists(file.path(bundle_dir, support_files))])

  group_bw_dir <- file.path(bundle_dir, "GroupBigWigs", group_by_track)
  if (!dir.exists(group_bw_dir)) {
    group_bw_dir <- file.path(project_dir, "GroupBigWigs", group_by_track)
  }

  existing_app_files <- c(app_file, logic_file)
  existing_data_files <- file.path(data_dir, available_support_files)
  existing_bw_dir <- file.path(data_dir, "GroupBigWigs", group_by_track)
  can_reuse_app <- isTRUE(reuse_existing) &&
    all(file.exists(existing_app_files)) &&
    all(file.exists(existing_data_files)) &&
    (!dir.exists(group_bw_dir) || dir.exists(existing_bw_dir))

  if (all(file.exists(existing_app_files))) {
    patch_archr_shiny_app(app_file, dataset_prefix = dataset_prefix)
    patch_archr_shiny_logic(logic_file)
  }

  if (can_reuse_app) {
    if (verbose) {
      message("Reusing existing Shiny app at: ", app_dir)
    }
    return(normalizePath(app_dir, winslash = "/", mustWork = TRUE))
  }

  template_dir <- resolve_shiny_template_dir(
    app_template_dir = app_template_dir,
    app_dir = app_dir,
    output_dir = bundle_dir
  )
  dir.create(app_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(app_dir, "R"), recursive = TRUE, showWarnings = FALSE)
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

  same_template_dir <- identical(
    normalizePath(template_dir, winslash = "/", mustWork = FALSE),
    normalizePath(app_dir, winslash = "/", mustWork = FALSE)
  )

  if (!same_template_dir) {
    file.copy(file.path(template_dir, "app.R"), app_file, overwrite = overwrite_app, copy.mode = TRUE, copy.date = TRUE)
    file.copy(file.path(template_dir, "R", "app_viewer_logic.R"), logic_file, overwrite = overwrite_app, copy.mode = TRUE, copy.date = TRUE)
  }
  patch_archr_shiny_app(app_file, dataset_prefix = dataset_prefix)
  patch_archr_shiny_logic(logic_file)

  if (length(available_support_files) > 0) {
    file.copy(
      file.path(bundle_dir, available_support_files),
      file.path(data_dir, available_support_files),
      overwrite = TRUE,
      copy.mode = TRUE,
      copy.date = TRUE
    )
  }

  if (dir.exists(group_bw_dir)) {
    copy_shiny_support_files(
      group_bw_dir,
      existing_bw_dir,
      overwrite = TRUE
    )
  }

  if (verbose) {
    message("Scaffolded Shiny app at: ", app_dir)
  }

  normalizePath(app_dir, winslash = "/", mustWork = TRUE)
}

prepare_archr_shiny_inputs <- function(

  project,
  output_dir = NULL,
  dataset_prefix = NULL,
  genome = NULL,
  threads = 8,
  embedding_name = "UMAP",
  cluster_col = NULL,
  group_by_track = "celltype",
  strip_sample_prefix = TRUE,
  export_gene_score_matrix = TRUE,
  export_peak_matrix = TRUE,
  export_motif_matrix = TRUE,
  gene_assay = "GeneExpressionMatrix",
  motif_assay = "deviations",
  peak_binarize = FALSE,
  motif_binarize = FALSE,
  add_group_coverages = TRUE,
  add_peak2gene = TRUE,
  add_coaccessibility = FALSE,
  reduced_dims_peak2gene = "LSI_Combined",
  reduced_dims_coaccessibility = "LSI_Combined",
  coaccessibility_cor_cutoff = 0.5,
  coaccessibility_resolution = 1,
  coaccessibility_return_loops = TRUE,
  track_tile_size = 100,
  track_max_cells = 5000,
  track_ceiling = 4,
  write_legacy_aliases = FALSE,
  create_shiny_app = FALSE,
  app_dir = NULL,
  app_template_dir = NULL,
  overwrite_app = TRUE,
  reuse_existing = TRUE,
  save_updated_project = FALSE,
  verbose = TRUE
) {
  proj <- resolve_archr_project(
    project = project,
    genome = genome,
    threads = threads,
    verbose = verbose
  )

  project_dir <- getOutputDirectory(proj)
  output_dir <- output_dir %||% file.path(project_dir, "shiny_inputs")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  default_app_dir <- app_dir %||% file.path(output_dir, paste0(dataset_prefix %||% "dataset", "_shiny"))
  required_bundle_files <- file.path(output_dir, "archr_shiny_bundle.rds")
  if (isTRUE(write_legacy_aliases)) {
    required_bundle_files <- c(
      required_bundle_files,
      file.path(output_dir, "cell_tbl.rds"),
      file.path(output_dir, "mat_list_gene_peaks_motif.rds"),
      file.path(output_dir, "gene_coords.rds"),
      file.path(output_dir, "gene_model_anno.rds"),
      file.path(output_dir, "peak_set.rds"),
      file.path(output_dir, "peak2gene_links.rds"),
      if (isTRUE(add_coaccessibility)) file.path(output_dir, "coaccessibility_links.rds"),
      file.path(output_dir, "track_info.rds")
    )
  }
  can_reuse_bundle <- isTRUE(reuse_existing) && all(file.exists(required_bundle_files))

  if (can_reuse_bundle) {
    bundle <- tryCatch(
      readRDS(file.path(output_dir, "archr_shiny_bundle.rds")),
      error = function(e) {
        warning(
          "Existing archr_shiny_bundle.rds could not be read and will be regenerated: ",
          conditionMessage(e),
          call. = FALSE
        )
        can_reuse_bundle <<- FALSE
        NULL
      }
    )
  }

  if (can_reuse_bundle) {
    if (verbose) {
      message("Reusing existing Shiny inputs from: ", output_dir)
    }
  } else {
    read_existing_output_rds <- function(filename) {
      path <- file.path(output_dir, filename)
      if (!isTRUE(reuse_existing) || !file.exists(path)) {
        return(NULL)
      }

      tryCatch(
        {
          if (verbose) {
            message("Reusing existing ", filename, ".")
          }
          readRDS(path)
        },
        error = function(e) {
          warning("Could not read existing ", filename, "; regenerating it. ", conditionMessage(e), call. = FALSE)
          NULL
        }
      )
    }

    cell_tbl <- read_existing_output_rds("cell_tbl.rds")
    mat_list <- read_existing_output_rds("mat_list_gene_peaks_motif.rds")

    if (is.null(cell_tbl)) {
      meta <- extract_archr_metadata(proj, strip_sample_prefix = strip_sample_prefix)
      embedding_df <- extract_embedding_df(
        proj,
        embedding_name = embedding_name,
        strip_sample_prefix = strip_sample_prefix
      )
      cell_tbl <- build_archr_cell_tbl(meta, embedding_df, cluster_col = cluster_col)
    }

    target_cells <- as.character(cell_tbl$cell)

    if (is.null(mat_list)) {
      mat_list <- list()

      if (export_gene_score_matrix) {
        if (verbose) {
          message("Extracting gene expression matrix.")
        }
        gene_mat <- extract_archr_matrix(
          proj = proj,
          use_matrix = gene_assay,
          assay_name = gene_assay,
          strip_sample_prefix = strip_sample_prefix
        )
        gene_mat <- align_matrix_to_cells(gene_mat, target_cells)
        mat_list$GeneScore <- gene_mat
      }

      if (export_motif_matrix) {
        if (verbose) {
          message("Extracting Motif matrix.")
        }
        motif_mat <- extract_archr_matrix(
          proj = proj,
          use_matrix = "MotifMatrix",
          assay_name = motif_assay,
          binarize = motif_binarize,
          strip_sample_prefix = strip_sample_prefix
        )
        motif_mat <- align_matrix_to_cells(motif_mat, target_cells)
        mat_list$Motif <- motif_mat
      }

      if (export_peak_matrix) {
        if (verbose) {
          message("Extracting Peak matrix.")
        }
        peak_mat <- extract_archr_matrix(
          proj = proj,
          use_matrix = "PeakMatrix",
          assay_name = "PeakMatrix",
          binarize = peak_binarize,
          feature_name_fn = function(se) {
            peak_gr <- rowRanges(se)
            paste0(seqnames(peak_gr), ":", start(peak_gr), "-", end(peak_gr))
          },
          strip_sample_prefix = strip_sample_prefix
        )
        peak_mat <- align_matrix_to_cells(peak_mat, target_cells)
        mat_list$Peak <- peak_mat
      }
    } else if (verbose) {
      message("Reusing existing feature matrices; skipping matrix extraction.")
    }

    if (length(mat_list) == 0) {
      stop("At least one matrix export must be enabled.")
    }

    common_cells <- Reduce(intersect, c(list(target_cells), lapply(mat_list, colnames)))
    if (length(common_cells) == 0) {
      stop("No cells were shared across cell metadata and exported matrices.")
    }

    cell_tbl <- cell_tbl[match(common_cells, cell_tbl$cell), , drop = FALSE]
    mat_list <- lapply(mat_list, function(mat) mat[, common_cells, drop = FALSE])

    track_bundle <- extract_archr_track_bundle(
      proj = proj,
      output_dir = output_dir,
      group_by_track = group_by_track,
      add_group_coverages = add_group_coverages,
      add_peak2gene = add_peak2gene,
      add_coaccessibility = add_coaccessibility,
      gene_assay = gene_assay,
      reduced_dims_peak2gene = reduced_dims_peak2gene,
      reduced_dims_coaccessibility = reduced_dims_coaccessibility,
      coaccessibility_cor_cutoff = coaccessibility_cor_cutoff,
      coaccessibility_resolution = coaccessibility_resolution,
      coaccessibility_return_loops = coaccessibility_return_loops,
      track_tile_size = track_tile_size,
      track_max_cells = track_max_cells,
      track_ceiling = track_ceiling,
      write_component_files = write_legacy_aliases,
      save_updated_project = save_updated_project,
      reuse_existing = reuse_existing,
      verbose = verbose
    )

    bundle <- list(
      cell_tbl = cell_tbl,
      mat_list = mat_list,
      gene_coords = track_bundle$gene_coords,
      gene_model_anno = track_bundle$gene_model_anno,
      peak_set = track_bundle$peak_set,
      peak2gene_links = track_bundle$peak2gene_links,
      coaccessibility_links = track_bundle$coaccessibility_links,
      track_info = track_bundle$track_info
    )

    write_shiny_rds(bundle, output_dir, "archr_shiny_bundle.rds")

    if (isTRUE(write_legacy_aliases)) {
      write_shiny_rds(cell_tbl, output_dir, "cell_tbl.rds")
      write_shiny_rds(mat_list, output_dir, "mat_list_gene_peaks_motif.rds")
    }
  }

  if (isTRUE(create_shiny_app)) {
    app_dir <- scaffold_archr_shiny_app(
      bundle_dir = output_dir,
      project_dir = project_dir,
      group_by_track = group_by_track,
      dataset_prefix = dataset_prefix,
      app_dir = default_app_dir,
      app_template_dir = app_template_dir,
      overwrite_app = overwrite_app,
      write_legacy_aliases = write_legacy_aliases,
      reuse_existing = reuse_existing,
      verbose = verbose
    )
    attr(bundle, "app_dir") <- app_dir
  }

  if (verbose) {
    message("Saved Shiny inputs to: ", output_dir)
  }

  invisible(bundle)
}
