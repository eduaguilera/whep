# -----------------------------------------------------------------------
# download_earthstat_fertilizer.R
#
# Downloads EarthStat Crop Specific Fertilizer GeoTIFFs (Mueller et al.
# 2012) from Google Cloud Storage.
#
# Reference:
#   Mueller, N. D. et al. (2012) doi:10.1038/nature11420
#
# Licence: CC BY 4.0, with an EarthStat notice restricting re-release or
#   incorporation into commercial products without explicit permission
#   (http://www.earthstat.org/nutrient-application-major-crops/).

download_earthstat_fertilizer <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)

  gcs_url <- "https://storage.googleapis.com/earthstat/FertilizerCropSpecific_Geotiff.zip"
  target_dir <- file.path(dest_dir, "EarthStat - Crop Specific Fertilizers")

  actual_dir <- file.path(dest_dir, "FertilizerCropSpecific_Geotiff")
  # Handle previous incomplete extraction
  if (dir.exists(actual_dir) && !dir.exists(target_dir)) {
    file.rename(actual_dir, target_dir)
  }
  if (
    dir.exists(target_dir) &&
      length(list.dirs(target_dir, recursive = FALSE)) >= 15L
  ) {
    n_crops <- length(list.dirs(target_dir, recursive = FALSE))
    cli::cli_alert_info(
      "EarthStat fertilizer: already extracted ({n_crops} crops)"
    )
    return(invisible(target_dir))
  }

  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  if (
    !is.numeric(old_timeout) ||
      length(old_timeout) != 1L ||
      is.na(old_timeout) ||
      (old_timeout > 0 && old_timeout < 3600)
  ) {
    options(timeout = 3600)
  }

  zip_path <- file.path(dest_dir, "FertilizerCropSpecific_Geotiff.zip")
  if (!file.exists(zip_path) || file.size(zip_path) <= 0) {
    cli::cli_alert("Downloading EarthStat fertilizer (~585 MB)...")
    tmp_zip <- paste0(zip_path, ".tmp")
    on.exit(unlink(tmp_zip), add = TRUE)
    status <- utils::download.file(gcs_url, tmp_zip, mode = "wb")
    if (
      !identical(as.integer(status), 0L) ||
        !file.exists(tmp_zip) ||
        file.size(tmp_zip) <= 0
    ) {
      cli::cli_abort(
        "EarthStat fertilizer download failed (status {.val {status}})."
      )
    }
    if (!isTRUE(file.rename(tmp_zip, zip_path))) {
      cli::cli_abort(
        "Could not move EarthStat fertilizer archive into {.path {zip_path}}."
      )
    }
  }

  staging <- tempfile("earthstat_fert_", tmpdir = dest_dir)
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  cli::cli_alert("Extracting...")
  utils::unzip(zip_path, exdir = staging)
  unlink(file.path(staging, "__MACOSX"), recursive = TRUE)

  staged_root <- file.path(staging, "FertilizerCropSpecific_Geotiff")
  if (!dir.exists(staged_root)) {
    staged_root <- staging
  }
  n_tifs <- length(list.files(
    staged_root,
    pattern = "\\.tif$",
    recursive = TRUE
  ))
  if (n_tifs == 0L) {
    cli::cli_abort(
      "EarthStat fertilizer archive extracted no {.file .tif} files."
    )
  }
  if (dir.exists(target_dir)) {
    unlink(target_dir, recursive = TRUE)
  }
  if (!isTRUE(file.rename(staged_root, target_dir))) {
    cli::cli_abort(
      "Could not move extracted EarthStat fertilizer into {.path {target_dir}}."
    )
  }
  unlink(zip_path)

  n_crops <- length(list.dirs(target_dir, recursive = FALSE))
  cli::cli_alert_success(
    "EarthStat fertilizer: {n_crops} crops, {n_tifs} GeoTIFFs"
  )
  invisible(target_dir)
}
