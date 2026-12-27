# -----------------------------------------------------------------------
# download_mirca.R
#
# Downloads MIRCA2000 monthly crop area grids from Zenodo.
# The data was originally hosted at Goethe University Frankfurt but has
# been moved to Zenodo (record 7422506).
#
# Reference:
#   Portmann, F. T. et al. (2010) doi:10.1029/2008GB003435
#
# Licence: CC BY 4.0 (https://zenodo.org/records/7422506;
#   doi:10.5281/zenodo.7422506).

download_mirca <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  mirca_dir <- file.path(dest_dir, "Irrigation maps_CIRCA-2000")
  dir.create(mirca_dir, recursive = TRUE, showWarnings = FALSE)

  # Check if files already exist
  expected_files <- sprintf(
    "crop_%02d_%s_12.flt.gz",
    rep(1:26, each = 2),
    rep(c("irrigated", "rainfed"), 26)
  )
  expected_paths <- file.path(mirca_dir, expected_files)
  existing <- file.exists(expected_paths) & file.size(expected_paths) > 0
  if (all(existing)) {
    cli::cli_alert_info("MIRCA: all files already exist")
    return(invisible(mirca_dir))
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

  # Download from Zenodo
  zip_url <- "https://zenodo.org/records/7422506/files/monthly_growing_area_grids.zip?download=1"
  zip_path <- file.path(dest_dir, "mirca_monthly_growing_area_grids.zip")

  if (!file.exists(zip_path) || file.size(zip_path) <= 0) {
    cli::cli_alert("Downloading MIRCA2000 from Zenodo (~210 MB)...")
    tmp_zip <- paste0(zip_path, ".tmp")
    on.exit(unlink(tmp_zip), add = TRUE)
    status <- utils::download.file(zip_url, tmp_zip, mode = "wb", quiet = FALSE)
    if (
      !identical(as.integer(status), 0L) ||
        !file.exists(tmp_zip) ||
        file.size(tmp_zip) <= 0
    ) {
      cli::cli_abort("MIRCA2000 download failed (status {.val {status}}).")
    }
    if (!isTRUE(file.rename(tmp_zip, zip_path))) {
      cli::cli_abort("Could not move MIRCA archive into {.path {zip_path}}.")
    }
  }

  # Extract to temporary directory (always cleaned up on exit)
  tmp_dir <- file.path(dest_dir, "mirca_tmp")
  if (dir.exists(tmp_dir)) {
    unlink(tmp_dir, recursive = TRUE)
  }
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  cli::cli_alert_info("Extracting MIRCA2000 files...")
  utils::unzip(zip_path, exdir = tmp_dir)

  # Find and move .flt.gz files to target directory
  flt_files <- list.files(
    tmp_dir,
    pattern = "crop_\\d{2}_(irrigated|rainfed)_12\\.flt\\.gz$",
    recursive = TRUE,
    full.names = TRUE
  )

  if (length(flt_files) == 0L) {
    cli::cli_abort("No MIRCA .flt.gz files found in downloaded archive")
  }

  for (src in flt_files) {
    fname <- basename(src)
    dst <- file.path(mirca_dir, fname)
    if (!file.exists(dst) || file.size(dst) <= 0) {
      tmp_dst <- paste0(dst, ".tmp")
      ok <- isTRUE(file.copy(src, tmp_dst, overwrite = TRUE)) &&
        file.exists(tmp_dst) &&
        file.size(tmp_dst) > 0 &&
        isTRUE(file.rename(tmp_dst, dst))
      if (!ok) {
        unlink(tmp_dst)
        cli::cli_abort(
          "Could not copy MIRCA file {.file {fname}} into {.path {dst}}."
        )
      }
    }
  }

  # Clean up archive only after extraction succeeded
  unlink(zip_path)

  cli::cli_alert_success("MIRCA: {length(flt_files)} files extracted")
  invisible(mirca_dir)
}
