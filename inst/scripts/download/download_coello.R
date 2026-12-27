# -----------------------------------------------------------------------
# download_coello.R
#
# Downloads the Coello et al. (2025) global crop-specific fertilization
# dataset from the companion GitHub repo.
#
# Reference:
#   Coello et al. (2025) doi:10.1038/s41597-024-04215-x
#
# Licence: GPL-3.0 for the GitHub repository holding Prediction_corrected.csv
#   (https://github.com/STAN-UAntwerp/fertilizers_use_by_crop/blob/main/LICENSE)
#   Companion Scientific Data article is CC BY-NC-ND 4.0; Figshare raster maps
#   (doi:10.6084/m9.figshare.25435432) are CC0 1.0.

download_coello <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  coello_dir <- file.path(dest_dir, "Coello2025")
  dir.create(coello_dir, recursive = TRUE, showWarnings = FALSE)

  csv_url <- paste0(
    "https://raw.githubusercontent.com/STAN-UAntwerp/",
    "fertilizers_use_by_crop/main/",
    "prediction_corrected_byTotals/Prediction_corrected.csv"
  )
  dest_file <- file.path(coello_dir, "Prediction_corrected.csv")

  if (file.exists(dest_file) && file.size(dest_file) > 0) {
    cli::cli_alert_info(
      "Coello: already exists ({round(file.size(dest_file) / 1024 / 1024, 1)} MB)"
    )
    return(invisible(dest_file))
  }

  cli::cli_alert("Downloading Coello et al. 2025 predictions...")
  tmp_file <- paste0(dest_file, ".tmp")
  on.exit(unlink(tmp_file), add = TRUE)
  status <- utils::download.file(csv_url, tmp_file, mode = "wb", quiet = FALSE)
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_file) ||
      file.size(tmp_file) <= 0
  ) {
    cli::cli_abort(
      "Coello download failed (status {.val {status}}) from {.url {csv_url}}."
    )
  }
  if (!isTRUE(file.rename(tmp_file, dest_file))) {
    cli::cli_abort("Could not move Coello download into {.path {dest_file}}.")
  }
  sz <- round(file.size(dest_file) / 1024 / 1024, 1)
  cli::cli_alert_success("Coello: {sz} MB")
  invisible(dest_file)
}
