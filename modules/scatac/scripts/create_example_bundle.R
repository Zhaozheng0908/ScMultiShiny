suppressPackageStartupMessages({
  library(Matrix)
  library(GenomicRanges)
  library(IRanges)
  library(S4Vectors)
  library(rtracklayer)
})

args <- commandArgs(trailingOnly = TRUE)
output_dir <- if (length(args) >= 1 && nzchar(args[[1]])) args[[1]] else file.path("data", "example")
group_by_track <- if (length(args) >= 2 && nzchar(args[[2]])) args[[2]] else "Anno"

set.seed(1001)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
bw_dir <- file.path(output_dir, "GroupBigWigs", group_by_track)
dir.create(bw_dir, recursive = TRUE, showWarnings = FALSE)

cells <- paste0("cell_", sprintf("%03d", seq_len(72)))
cluster <- rep(c("Macrophages", "Fibroblast", "Endothelial"), each = 24)
condition <- rep(rep(c("Control", "LPS"), each = 12), 3)

theta <- seq(0, 2 * pi, length.out = length(cells) + 1)[-1]
radius <- rep(c(1.1, 1.6, 2.1), each = 24) + rnorm(length(cells), sd = 0.08)
cell_tbl <- data.frame(
  cell = cells,
  umap1 = radius * cos(theta) + rnorm(length(cells), sd = 0.08),
  umap2 = radius * sin(theta) + rnorm(length(cells), sd = 0.08),
  cluster = cluster,
  Anno = cluster,
  condition = condition,
  sample = rep(paste0("sample_", 1:6), each = 12),
  stringsAsFactors = FALSE
)

gene_names <- c("IL1B", "CXCL8", "COL1A1", "PECAM1", "NFKB1", "JUN")
motif_names <- c("RELA_1", "JUN_FOS", "CEBPB", "SPI1", "TEAD1")
peak_names <- c(
  "chr1:101000-101550",
  "chr1:118000-118650",
  "chr1:205000-205700",
  "chr1:261000-261600",
  "chr1:310000-310700",
  "chr1:348000-348550",
  "chr1:420000-420750",
  "chr1:470000-470650"
)

make_sparse <- function(features, base_rate = 0.15) {
  mat <- matrix(rpois(length(features) * length(cells), lambda = base_rate), nrow = length(features))
  rownames(mat) <- features
  colnames(mat) <- cells
  methods::as(mat, "dgCMatrix")
}

gene_mat <- make_sparse(gene_names, base_rate = 0.08)
motif_mat <- make_sparse(motif_names, base_rate = 0.05)
peak_mat <- make_sparse(peak_names, base_rate = 0.03)

mac <- cluster == "Macrophages"
fib <- cluster == "Fibroblast"
endo <- cluster == "Endothelial"
lps <- condition == "LPS"

gene_mat["IL1B", mac & lps] <- gene_mat["IL1B", mac & lps] + rpois(sum(mac & lps), 5)
gene_mat["CXCL8", mac & lps] <- gene_mat["CXCL8", mac & lps] + rpois(sum(mac & lps), 4)
gene_mat["COL1A1", fib] <- gene_mat["COL1A1", fib] + rpois(sum(fib), 4)
gene_mat["PECAM1", endo] <- gene_mat["PECAM1", endo] + rpois(sum(endo), 4)
gene_mat["NFKB1", lps] <- gene_mat["NFKB1", lps] + rpois(sum(lps), 3)
gene_mat["JUN", lps] <- gene_mat["JUN", lps] + rpois(sum(lps), 2)

motif_mat["RELA_1", mac & lps] <- motif_mat["RELA_1", mac & lps] + rpois(sum(mac & lps), 5)
motif_mat["JUN_FOS", lps] <- motif_mat["JUN_FOS", lps] + rpois(sum(lps), 4)
motif_mat["SPI1", mac] <- motif_mat["SPI1", mac] + rpois(sum(mac), 3)
motif_mat["TEAD1", fib] <- motif_mat["TEAD1", fib] + rpois(sum(fib), 3)

peak_mat[1:2, mac & lps] <- peak_mat[1:2, mac & lps] + rpois(2 * sum(mac & lps), 4)
peak_mat[3:4, fib] <- peak_mat[3:4, fib] + rpois(2 * sum(fib), 3)
peak_mat[5:6, endo] <- peak_mat[5:6, endo] + rpois(2 * sum(endo), 3)

mat_list <- list(
  GeneScore = methods::as(gene_mat, "dgCMatrix"),
  Motif = methods::as(motif_mat, "dgCMatrix"),
  Peak = methods::as(peak_mat, "dgCMatrix")
)

gene_coords <- data.frame(
  symbol = gene_names,
  seqnames = "chr1",
  start = c(100000, 117500, 204500, 260500, 309500, 419500),
  end = c(106000, 123500, 210500, 266500, 315500, 425500),
  stringsAsFactors = FALSE
)

seqinfo <- Seqinfo(seqnames = "chr1", seqlengths = 500000, genome = "toy")
genes <- GRanges(
  seqnames = gene_coords$seqnames,
  ranges = IRanges(start = gene_coords$start, end = gene_coords$end),
  strand = c("+", "+", "-", "+", "-", "+"),
  seqinfo = seqinfo
)
mcols(genes)$symbol <- gene_coords$symbol
mcols(genes)$name <- gene_coords$symbol

exon_starts <- as.vector(rbind(gene_coords$start, gene_coords$start + 1800))
exon_ends <- exon_starts + 450
exons <- GRanges(
  seqnames = rep("chr1", length(exon_starts)),
  ranges = IRanges(start = exon_starts, end = exon_ends),
  strand = rep(strand(genes), each = 2),
  seqinfo = seqinfo
)
mcols(exons)$symbol <- rep(gene_coords$symbol, each = 2)
mcols(exons)$name <- paste0(rep(gene_coords$symbol, each = 2), "_exon", rep(1:2, times = nrow(gene_coords)))

tss_pos <- ifelse(as.character(strand(genes)) == "-", end(genes), start(genes))
tss <- GRanges(
  seqnames = seqnames(genes),
  ranges = IRanges(start = tss_pos, end = tss_pos),
  strand = strand(genes),
  seqinfo = seqinfo
)
mcols(tss)$symbol <- gene_coords$symbol
mcols(tss)$name <- paste0(gene_coords$symbol, "_TSS")

peak_df <- do.call(rbind, strsplit(sub("^chr1:", "", peak_names), "[-:]"))
peak_set <- GRanges(
  seqnames = "chr1",
  ranges = IRanges(start = as.integer(peak_df[, 1]), end = as.integer(peak_df[, 2])),
  seqinfo = seqinfo
)
mcols(peak_set)$name <- peak_names

peak_mid <- round((start(peak_set) + end(peak_set)) / 2)
peak2gene_start <- c(tss_pos[1], tss_pos[2], peak_mid[3], peak_mid[5])
peak2gene_end <- c(peak_mid[1], peak_mid[2], tss_pos[3], tss_pos[4])
peak2gene_links <- GRanges(
  seqnames = "chr1",
  ranges = IRanges(
    start = pmin(peak2gene_start, peak2gene_end),
    end = pmax(peak2gene_start, peak2gene_end)
  ),
  seqinfo = seqinfo
)
mcols(peak2gene_links)$value <- c(0.75, 0.62, 0.58, 0.66)

coaccessibility_links <- GRanges(
  seqnames = "chr1",
  ranges = IRanges(start = peak_mid[c(1, 3, 5)], end = peak_mid[c(2, 4, 6)]),
  seqinfo = seqinfo
)
mcols(coaccessibility_links)$value <- c(0.71, 0.54, 0.49)

make_bigwig <- function(track_name, centers, amplitudes) {
  bins <- GRanges(
    seqnames = "chr1",
    ranges = IRanges(start = seq(1, 499001, by = 1000), width = 1000),
    seqinfo = seqinfo
  )
  midpoint <- start(bins) + 499
  signal <- rep(0.05, length(bins))
  for (i in seq_along(centers)) {
    signal <- signal + amplitudes[i] * exp(-((midpoint - centers[i]) ^ 2) / (2 * 4500 ^ 2))
  }
  mcols(bins)$score <- signal
  bw_path <- file.path(bw_dir, paste0(track_name, ".bw"))
  rtracklayer::export(bins, bw_path, format = "BigWig")
  bw_path
}

invisible(make_bigwig("Macrophages", centers = c(101250, 118300, 310200, 420400), amplitudes = c(5, 4, 2, 2)))
invisible(make_bigwig("Fibroblast", centers = c(205300, 261300, 348200), amplitudes = c(4, 3, 2)))
invisible(make_bigwig("Endothelial", centers = c(261300, 310400, 470200), amplitudes = c(2, 4, 3)))

track_info <- data.frame(
  track = c("Macrophages", "Fibroblast", "Endothelial"),
  bw_file = file.path("GroupBigWigs", group_by_track, c("Macrophages.bw", "Fibroblast.bw", "Endothelial.bw")),
  stringsAsFactors = FALSE
)
track_info$bw_path <- normalizePath(file.path(output_dir, track_info$bw_file), winslash = "/", mustWork = FALSE)

bundle <- list(
  cell_tbl = cell_tbl,
  mat_list = mat_list,
  gene_coords = gene_coords,
  gene_model_anno = list(genes = genes, exons = exons, TSS = tss),
  peak_set = peak_set,
  peak2gene_links = peak2gene_links,
  coaccessibility_links = coaccessibility_links,
  track_info = track_info
)

saveRDS(bundle, file.path(output_dir, "archr_shiny_bundle.rds"), compress = "xz")

message("Wrote example bundle to: ", normalizePath(output_dir, winslash = "/", mustWork = TRUE))
message("Bundle file: ", normalizePath(file.path(output_dir, "archr_shiny_bundle.rds"), winslash = "/", mustWork = TRUE))
