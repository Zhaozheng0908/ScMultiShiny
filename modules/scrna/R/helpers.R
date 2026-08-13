`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

load_sce <- function(path = file.path("data", "sce.rds")) {
  if (!file.exists(path)) {
    stop("Could not find ", path, ". Place the SingleCellExperiment object at data/sce.rds.")
  }

  sce <- readRDS(path)
  if (!inherits(sce, "SingleCellExperiment")) {
    stop("data/sce.rds must contain a SingleCellExperiment object.")
  }
  sce
}

metadata_frame <- function(sce) {
  meta <- as.data.frame(SummarizedExperiment::colData(sce), stringsAsFactors = FALSE)
  if (!"cell" %in% names(meta)) {
    meta$cell <- colnames(sce)
  }
  meta
}

assay_choices <- function(sce) {
  SummarizedExperiment::assayNames(sce)
}

default_assay <- function(sce) {
  assays <- assay_choices(sce)
  preferred <- c("exprs", "logcounts", "data", "counts")
  preferred[preferred %in% assays][1] %||% assays[1]
}

feature_names <- function(sce, assay_name = default_assay(sce)) {
  rn <- rownames(SummarizedExperiment::assay(sce, assay_name))
  rn[!is.na(rn) & nzchar(rn)]
}

reduction_choices <- function(sce) {
  SingleCellExperiment::reducedDimNames(sce)
}

default_reduction <- function(sce) {
  reductions <- reduction_choices(sce)
  preferred <- c("umap", "UMAP", "tsne", "TSNE", "pca", "PCA")
  preferred[preferred %in% reductions][1] %||% reductions[1]
}

reduction_frame <- function(sce, reduction_name = default_reduction(sce)) {
  rd <- as.data.frame(SingleCellExperiment::reducedDim(sce, reduction_name))
  if (ncol(rd) < 2) {
    stop("The selected reduced dimension needs at least two columns.")
  }

  names(rd)[1:2] <- c("dim1", "dim2")
  rd$cell <- rownames(rd) %||% colnames(sce)
  rd
}

plot_frame <- function(sce, reduction_name = default_reduction(sce)) {
  merge(reduction_frame(sce, reduction_name), metadata_frame(sce), by = "cell", all.x = TRUE, sort = FALSE)
}

metadata_columns <- function(sce) {
  meta <- metadata_frame(sce)
  names(meta)[vapply(meta, function(x) length(unique(stats::na.omit(x))) > 1, logical(1))]
}

categorical_columns <- function(sce, max_levels = 80) {
  meta <- metadata_frame(sce)
  cols <- names(meta)[vapply(meta, function(x) {
    n <- length(unique(stats::na.omit(x)))
    n > 1 && n <= max_levels
  }, logical(1))]
  setdiff(cols, "cell")
}

numeric_columns <- function(sce) {
  meta <- metadata_frame(sce)
  names(meta)[vapply(meta, is.numeric, logical(1))]
}

expr_values <- function(sce, feature, assay_name = default_assay(sce)) {
  mat <- SummarizedExperiment::assay(sce, assay_name)
  if (is.null(feature) || length(feature) == 0 || is.na(feature[1]) || !nzchar(as.character(feature[1]))) {
    return(rep(NA_real_, ncol(mat)))
  }
  feature <- as.character(feature[1])
  if (!feature %in% rownames(mat)) {
    return(rep(NA_real_, ncol(mat)))
  }
  as.numeric(mat[feature, , drop = TRUE])
}

sample_cells <- function(df, max_points = 60000) {
  if (nrow(df) <= max_points) return(df)
  df[sample.int(nrow(df), max_points), , drop = FALSE]
}

metadata_palette <- function(n) {
  if (n <= 8) {
    c("#4e79a7", "#f28e2b", "#59a14f", "#e15759", "#76b7b2", "#b07aa1", "#edc948", "#9c755f")[seq_len(n)]
  } else {
    grDevices::hcl.colors(n, palette = "Dynamic")
  }
}

umap_theme <- function(base_size = 20) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.direction = "horizontal",
      legend.title.position = "top",
      legend.justification = "center",
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 2),
      legend.text = ggplot2::element_text(size = base_size - 4, lineheight = 0.9),
      legend.key.width = grid::unit(0.45, "cm"),
      legend.key.height = grid::unit(0.34, "cm"),
      legend.spacing.x = grid::unit(0.22, "cm"),
      legend.spacing.y = grid::unit(0.05, "cm"),
      axis.title = ggplot2::element_text(face = "bold", size = base_size + 8),
      axis.text = ggplot2::element_text(size = base_size + 4),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 4),
      aspect.ratio = 1
    )
}

plot_reduction_metadata <- function(df, color_by, reduction_label, point_size = 0.45, alpha = 0.85) {
  values <- df[[color_by]]
  p <- ggplot2::ggplot(df, ggplot2::aes(dim1, dim2, color = .data[[color_by]])) +
    ggplot2::geom_point(size = point_size, alpha = alpha, stroke = 0) +
    ggplot2::labs(x = paste0(toupper(reduction_label), "1"), y = paste0(toupper(reduction_label), "2"), color = color_by) +
    umap_theme()

  if (is.numeric(values)) {
    p + ggplot2::scale_color_viridis_c(option = "plasma", na.value = "#d9d9d9")
  } else {
    n <- length(unique(stats::na.omit(values)))
    p + ggplot2::scale_color_manual(values = metadata_palette(n), na.value = "#d9d9d9")
  }
}

plot_reduction_expression <- function(df, feature, reduction_label, point_size = 0.45, alpha = 0.85) {
  ggplot2::ggplot(df, ggplot2::aes(dim1, dim2, color = expression_value)) +
    ggplot2::geom_point(size = point_size, alpha = alpha, stroke = 0) +
    ggplot2::scale_color_gradientn(
      colors = c("#d9d9d9", "#fee8c8", "#fdbb84", "#e34a33", "#990000"),
      name = feature,
      na.value = "#d9d9d9"
    ) +
    ggplot2::labs(x = paste0(toupper(reduction_label), "1"), y = paste0(toupper(reduction_label), "2")) +
    umap_theme()
}

group_summary_expression <- function(sce, features, group_col, assay_name = default_assay(sce)) {
  meta <- metadata_frame(sce)
  groups <- as.character(meta[[group_col]])
  groups[is.na(groups) | groups == ""] <- "Missing"
  mat <- SummarizedExperiment::assay(sce, assay_name)
  features <- intersect(features, rownames(mat))
  if (length(features) == 0 || length(groups) != ncol(mat)) {
    return(data.frame(feature = character(0), group = character(0), avg_expr = numeric(0), pct_expr = numeric(0)))
  }

  group_levels <- unique(groups)
  feature_mat <- mat[features, , drop = FALSE]
  out <- lapply(group_levels, function(group_name) {
    idx <- which(groups == group_name)
    if (length(idx) == 0) {
      avg_expr <- rep(NA_real_, length(features))
      pct_expr <- rep(NA_real_, length(features))
    } else if (inherits(feature_mat, "Matrix")) {
      group_mat <- feature_mat[, idx, drop = FALSE]
      avg_expr <- Matrix::rowMeans(group_mat, na.rm = TRUE)
      pct_expr <- Matrix::rowMeans(group_mat > 0, na.rm = TRUE) * 100
    } else {
      group_mat <- feature_mat[, idx, drop = FALSE]
      avg_expr <- rowMeans(group_mat, na.rm = TRUE)
      pct_expr <- rowMeans(group_mat > 0, na.rm = TRUE) * 100
    }

    data.frame(
      feature = features,
      group = group_name,
      avg_expr = as.numeric(avg_expr),
      pct_expr = as.numeric(pct_expr),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, out)
}

top_variable_features <- function(sce, assay_name = default_assay(sce), n = 30, max_candidates = 2500) {
  mat <- SummarizedExperiment::assay(sce, assay_name)
  if (nrow(mat) == 0 || ncol(mat) == 0 || is.null(rownames(mat))) {
    return(character(0))
  }
  n <- min(n, nrow(mat))
  candidates <- seq_len(min(nrow(mat), max_candidates))
  candidate_mat <- mat[candidates, , drop = FALSE]

  if (inherits(candidate_mat, "Matrix")) {
    means <- Matrix::rowMeans(candidate_mat)
    means_sq <- Matrix::rowMeans(candidate_mat^2)
  } else {
    means <- rowMeans(candidate_mat, na.rm = TRUE)
    means_sq <- rowMeans(candidate_mat^2, na.rm = TRUE)
  }

  vars <- means_sq - means^2
  vars[!is.finite(vars)] <- -Inf
  keep <- order(vars, decreasing = TRUE)[seq_len(min(n, length(vars)))]
  rownames(mat)[candidates[keep]]
}
