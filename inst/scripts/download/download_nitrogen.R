# -----------------------------------------------------------------------
# download_nitrogen.R
#
# Downloads HaNi atmospheric N deposition zips from PANGAEA and
# delegates Coello 2025 download to download_coello().
#
# References:
#   Tian et al. (2022) doi:10.5194/essd-14-4551-2022
#   Coello et al. (2025) doi:10.1038/s41597-024-04215-x
#
# Licence:
#   HaNi (PANGAEA 942069): CC BY 4.0
#     (https://doi.pangaea.de/10.1594/PANGAEA.942069).
#   Coello (2025): delegated to download_coello.R (see its licence header).

download_nitrogen <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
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

  .hani_download_all(dest_dir)
  .hani_run_coello(dest_dir)
  invisible()
}

.hani_download_all <- function(dest_dir) {
  hani_dir <- file.path(dest_dir, "HaNi")
  dir.create(hani_dir, recursive = TRUE, showWarnings = FALSE)
  base_url <- "https://download.pangaea.de/dataset/942069/files"
  files <- c(ndep_nhx = "ndep_nhx.zip", ndep_noy = "ndep_noy.zip")

  for (nm in names(files)) {
    fname <- files[[nm]]
    .hani_download_one(
      url = paste0(base_url, "/", fname),
      out_path = file.path(hani_dir, fname),
      fname = fname
    )
  }
  for (fname in files) {
    .hani_extract_one(hani_dir, fname)
  }
  invisible(hani_dir)
}

.hani_download_one <- function(url, out_path, fname) {
  if (file.exists(out_path) && file.size(out_path) > 0) {
    cli::cli_alert_info("HaNi {fname}: already exists")
    return(invisible(out_path))
  }
  cli::cli_alert("Downloading {fname}...")
  tmp_path <- paste0(out_path, ".tmp")
  on.exit(unlink(tmp_path), add = TRUE)
  status <- utils::download.file(url, tmp_path, mode = "wb")
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_path) ||
      file.size(tmp_path) <= 0
  ) {
    cli::cli_abort(
      "HaNi {.file {fname}} download failed (status {.val {status}})."
    )
  }
  if (!isTRUE(file.rename(tmp_path, out_path))) {
    cli::cli_abort(
      "Could not move HaNi {.file {fname}} into {.path {out_path}}."
    )
  }
  cli::cli_alert_success("HaNi {fname}: saved")
  invisible(out_path)
}

# PANGAEA ships the two deposition grids zipped, but read_n_deposition()
# reads NetCDF, so downloading is only half the job: without this the
# directory this script fills cannot be used as WHEP_HANI_DIR. Each archive
# holds one ~12 GB .nc, so extract only when that .nc is absent.
.hani_extract_one <- function(hani_dir, fname) {
  nc_name <- sub("[.]zip$", ".nc", fname)
  out_nc <- file.path(hani_dir, nc_name)
  if (file.exists(out_nc) && file.size(out_nc) > 0) {
    cli::cli_alert_info("HaNi {nc_name}: already extracted")
    return(invisible(out_nc))
  }
  zip_path <- file.path(hani_dir, fname)
  staging <- tempfile("hani_extract_", tmpdir = hani_dir)
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  cli::cli_alert("Extracting {nc_name} (~12 GB)...")
  utils::unzip(zip_path, exdir = staging)
  hits <- list.files(
    staging,
    pattern = paste0("^", gsub("\\.", "\\\\.", nc_name), "$"),
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(hits) == 0L || file.size(hits[[1L]]) <= 0) {
    cli::cli_abort(
      "HaNi archive {.file {fname}} did not contain {.file {nc_name}}."
    )
  }
  if (!isTRUE(file.rename(hits[[1L]], out_nc))) {
    cli::cli_abort(
      "Could not move HaNi {.file {nc_name}} into {.path {out_nc}}."
    )
  }
  cli::cli_alert_success("HaNi {nc_name}: extracted")
  invisible(out_nc)
}

.hani_run_coello <- function(dest_dir) {
  if (exists("download_coello", mode = "function")) {
    return(download_coello(dest_dir))
  }
  coello_script <- file.path("inst", "scripts", "download", "download_coello.R")
  if (!file.exists(coello_script)) {
    coello_script <- system.file(
      "scripts",
      "download",
      "download_coello.R",
      package = "whep"
    )
  }
  if (!nzchar(coello_script) || !file.exists(coello_script)) {
    cli::cli_abort(
      "Could not find {.fn download_coello} or {.file download_coello.R}."
    )
  }
  coello_env <- new.env(parent = globalenv())
  sys.source(coello_script, envir = coello_env)
  coello_env$download_coello(dest_dir)
}
