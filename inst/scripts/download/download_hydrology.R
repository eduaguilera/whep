# -----------------------------------------------------------------------
# download_hydrology.R
#
# Downloads GLWD v2 and DRT 0.5-degree flow direction.
#
# References:
#   Lehner et al. (2025) GLWD v2, doi:10.6084/m9.figshare.28519994.v1
#   Wu et al. (2012) DRT, http://files.ntsg.umt.edu/data/DRT/
#
# Licence:
#   GLWD v2.0: CC BY 4.0 (https://doi.org/10.6084/m9.figshare.28519994.v1).
#   DRT: unverified (no licence stated on files.ntsg.umt.edu/data/DRT/ or
#     in its Readme.pdf).

download_hydrology <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  .hydro_download_drt(dest_dir)
  .hydro_download_glwd(dest_dir)
  invisible()
}

.hydro_download_drt <- function(dest_dir) {
  drt_dir <- file.path(dest_dir, "DRT")
  drt_path <- file.path(drt_dir, "DRT_half_FDR_globe.asc")
  if (file.exists(drt_path) && file.size(drt_path) > 0) {
    cli::cli_alert_info("DRT: already exists")
    return(invisible(drt_path))
  }
  dir.create(drt_dir, recursive = TRUE, showWarnings = FALSE)
  url <- paste0(
    "http://files.ntsg.umt.edu/data/DRT/upscaled_global_hydrography/",
    "by_HydroSHEDS_Hydro1k/flow_direction/DRT_half_FDR_globe.asc"
  )
  cli::cli_alert("Downloading DRT flow direction (~1 MB)...")
  tmp_path <- paste0(drt_path, ".tmp")
  on.exit(unlink(tmp_path), add = TRUE)
  status <- utils::download.file(url, tmp_path, mode = "wb", quiet = FALSE)
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_path) ||
      file.size(tmp_path) <= 0
  ) {
    cli::cli_abort("DRT download failed (status {.val {status}}).")
  }
  if (!isTRUE(file.rename(tmp_path, drt_path))) {
    cli::cli_abort("Could not move DRT file into {.path {drt_path}}.")
  }
  cli::cli_alert_success("DRT: saved")
  invisible(drt_path)
}

.hydro_download_glwd <- function(dest_dir) {
  glwd_dir <- file.path(dest_dir, "GLWD")
  extracted_dir <- file.path(glwd_dir, "GLWD_v2")
  if (
    dir.exists(extracted_dir) &&
      length(list.files(
        extracted_dir,
        pattern = "\\.tif$",
        recursive = TRUE
      )) >
        0L
  ) {
    cli::cli_alert_info("GLWD v2: already extracted")
    return(invisible(extracted_dir))
  }
  dir.create(glwd_dir, recursive = TRUE, showWarnings = FALSE)
  zip_path <- file.path(glwd_dir, "GLWD_v2_0_combined_classes_tif.zip")
  if (!file.exists(zip_path) || file.size(zip_path) <= 0) {
    cli::cli_alert("Downloading GLWD v2 (~925 MB)...")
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
    tmp_zip <- paste0(zip_path, ".tmp")
    on.exit(unlink(tmp_zip), add = TRUE)
    status <- utils::download.file(
      "https://ndownloader.figshare.com/files/54001814",
      tmp_zip,
      mode = "wb"
    )
    if (
      !identical(as.integer(status), 0L) ||
        !file.exists(tmp_zip) ||
        file.size(tmp_zip) <= 0
    ) {
      cli::cli_abort("GLWD v2 download failed (status {.val {status}}).")
    }
    if (!isTRUE(file.rename(tmp_zip, zip_path))) {
      cli::cli_abort("Could not move GLWD v2 archive into {.path {zip_path}}.")
    }
  }
  staging <- tempfile("glwd_v2_", tmpdir = glwd_dir)
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  cli::cli_alert("Extracting GLWD v2...")
  utils::unzip(zip_path, exdir = staging)
  unlink(file.path(staging, "__MACOSX"), recursive = TRUE)
  n_tif <- length(list.files(
    staging,
    pattern = "\\.tif$",
    recursive = TRUE
  ))
  if (n_tif == 0L) {
    cli::cli_abort(
      "GLWD v2 archive extracted no {.file .tif} files from {.path {zip_path}}."
    )
  }
  if (dir.exists(extracted_dir)) {
    unlink(extracted_dir, recursive = TRUE)
  }
  if (!isTRUE(file.rename(staging, extracted_dir))) {
    cli::cli_abort(
      "Could not move extracted GLWD v2 into {.path {extracted_dir}}."
    )
  }
  cli::cli_alert_success("GLWD v2: {n_tif} GeoTIFFs")
  invisible(extracted_dir)
}
