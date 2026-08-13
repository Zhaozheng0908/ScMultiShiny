# Fill these URLs after uploading the processed data to a stable archive.
# Examples: GitHub Release assets, Zenodo, Figshare, or institutional storage.

data_dir <- file.path(getwd(), "data")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(data_dir, "GroupBigWigs", "Anno"), recursive = TRUE, showWarnings = FALSE)

downloads <- c(
  # "data/archr_shiny_bundle.rds" = "https://example.org/archr_shiny_bundle.rds",
  # "data/GroupBigWigs/Anno/Macrophages.bw" = "https://example.org/Macrophages.bw"
)

if (length(downloads) == 0) {
  stop(
    "No data URLs are configured yet. Upload the processed data files, ",
    "then edit scripts/download_data.R with stable download links.",
    call. = FALSE
  )
}

for (dest in names(downloads)) {
  url <- downloads[[dest]]
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(dest)) {
    message("Downloading ", dest)
    utils::download.file(url, destfile = dest, mode = "wb")
  } else {
    message("Already exists: ", dest)
  }
}
