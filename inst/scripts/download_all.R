# -----------------------------------------------------------------------
# download_all.R
#
# Unified download script for all WHEP spatialization pipeline inputs.
#
# Sources each download function and runs them in the correct order.
# All data is downloaded into `dest_dir`, which mirrors the L_files
# layout expected by prepare_spatialize_all.R.
#
# Usage:
#   source("inst/scripts/download_all.R")
#   download_all("~/MyData")       # download everything
#   download_all("~/MyData", c("naturalearth", "luh2"))  # specific datasets
#
# Available datasets:
#   naturalearth, luh2, monfreda, earthstat_fertilizer, mirca, hydrology,
#   elevation, coello, nitrogen, west_manure, global_dams, hwsd, climate,
#   population, hyde, nass, glw3, spam, emep, image_gnm
#
# Every downloader skips files that already exist, so re-running is cheap.
# `climate` is by far the largest (CRU TS is ~2.3 GB compressed, and the
# ISIMIP wind chunk ~2.5 GB); it is safe to interrupt and resume.
# -----------------------------------------------------------------------

download_all <- function(dest_dir, datasets = NULL, download_dir = NULL) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dest_dir)) {
    cli::cli_abort("Could not create destination directory {.path {dest_dir}}.")
  }
  dest_dir <- normalizePath(dest_dir, mustWork = TRUE)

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

  all_datasets <- c(
    "naturalearth",
    "luh2",
    "monfreda",
    "earthstat_fertilizer",
    "mirca",
    "hydrology",
    "elevation",
    "coello",
    "nitrogen",
    "west_manure",
    "global_dams",
    "hwsd",
    "climate",
    "population",
    "hyde",
    "nass",
    "glw3",
    "spam",
    "emep",
    "image_gnm"
  )

  if (is.null(datasets)) {
    datasets <- all_datasets
  }
  datasets <- match.arg(datasets, all_datasets, several.ok = TRUE)

  # Source all download functions
  if (is.null(download_dir)) {
    download_dir <- file.path("inst", "scripts", "download")
    if (!dir.exists(download_dir)) {
      download_dir <- system.file("scripts", "download", package = "whep")
    }
  }
  if (
    !is.character(download_dir) ||
      length(download_dir) != 1L ||
      is.na(download_dir) ||
      !nzchar(download_dir) ||
      !dir.exists(download_dir)
  ) {
    cli::cli_abort(
      "Could not locate download scripts directory {.path {download_dir}}."
    )
  }
  scripts <- sort(list.files(
    download_dir,
    pattern = "\\.R$",
    full.names = TRUE
  ))
  if (length(scripts) == 0L) {
    cli::cli_abort("No download scripts found in {.path {download_dir}}.")
  }
  for (f in scripts) {
    source(f, local = TRUE)
  }

  cli::cli_h1("WHEP Data Download Pipeline")
  cli::cli_alert_info("Destination: {dest_dir}")

  for (ds in datasets) {
    cli::cli_h2("Downloading {ds}")
    res <- switch(
      ds,
      naturalearth = download_naturalearth(dest_dir),
      luh2 = download_luh2(dest_dir),
      monfreda = download_monfreda(dest_dir),
      earthstat_fertilizer = download_earthstat_fertilizer(dest_dir),
      mirca = download_mirca(dest_dir),
      hydrology = download_hydrology(dest_dir),
      elevation = download_elevation(dest_dir),
      coello = download_coello(dest_dir),
      nitrogen = download_nitrogen(dest_dir),
      west_manure = download_west_manure(dest_dir),
      global_dams = download_global_dams(dest_dir),
      hwsd = download_hwsd(dest_dir),
      climate = download_climate(dest_dir),
      population = download_population(dest_dir),
      hyde = download_hyde(dest_dir),
      nass = download_nass(dest_dir),
      glw3 = download_glw3(dest_dir),
      spam = download_spam(dest_dir),
      emep = download_emep(dest_dir),
      image_gnm = download_image_gnm(dest_dir)
    )
    if (isFALSE(res)) {
      cli::cli_abort("Download failed for dataset {.val {ds}}.")
    }
  }

  cli::cli_h1("Done!")
  cli::cli_alert_success("All data downloaded to {dest_dir}")
  cli::cli_alert_info("Next: run prepare_spatialize_all.R")
  invisible()
}
