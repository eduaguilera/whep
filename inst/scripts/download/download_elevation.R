# -----------------------------------------------------------------------
# download_elevation.R
#
# Downloads WorldClim 2.1 global elevation (10 arcmin).
#
# Reference:
#   Fick & Hijmans (2017) WorldClim 2, Int. J. Climatology 37(12).
#
# Licence: Free for academic and other non-commercial use only; redistribution
#   or commercial use is not allowed without prior permission
#   (https://www.worldclim.org/about.html).

download_elevation <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  elev_dir <- file.path(dest_dir, "WorldClim", "elevation")
  elev_path <- file.path(elev_dir, "wc2.1_10m_elev.tif")
  if (file.exists(elev_path) && file.size(elev_path) > 0) {
    cli::cli_alert_info("Elevation: already exists")
    return(invisible(elev_path))
  }
  dir.create(elev_dir, recursive = TRUE, showWarnings = FALSE)
  tmp_zip <- tempfile("wc2_1_elev_", tmpdir = elev_dir, fileext = ".zip")
  staging <- tempfile("wc2_1_elev_", tmpdir = elev_dir)
  on.exit(unlink(tmp_zip), add = TRUE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  cli::cli_alert("Downloading WorldClim elevation (~8 MB)...")
  status <- utils::download.file(
    "https://geodata.ucdavis.edu/climate/worldclim/2_1/base/wc2.1_10m_elev.zip",
    tmp_zip,
    mode = "wb",
    quiet = FALSE
  )
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_zip) ||
      file.size(tmp_zip) <= 0
  ) {
    cli::cli_abort(
      "WorldClim elevation download failed (status {.val {status}})."
    )
  }
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  utils::unzip(tmp_zip, exdir = staging)
  staged_tif <- file.path(staging, "wc2.1_10m_elev.tif")
  if (!file.exists(staged_tif) || file.size(staged_tif) <= 0) {
    cli::cli_abort(
      "WorldClim elevation archive did not contain {.file wc2.1_10m_elev.tif}."
    )
  }
  if (!isTRUE(file.rename(staged_tif, elev_path))) {
    cli::cli_abort(
      "Could not move WorldClim elevation into {.path {elev_path}}."
    )
  }
  cli::cli_alert_success("Elevation: saved to {elev_path}")
  invisible(elev_path)
}
