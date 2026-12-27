# -----------------------------------------------------------------------
# download_luh2.R
#
# Downloads the LUH2-GCB2022 land-use grids, the vintage read_luh2_landuse()
# treats as the reference.
#
# states.nc and management.nc come from Zenodo record 15556812 (CC-BY-4.0),
# where they are published with MD5 checksums, and are verified against them.
# luh.umd.edu serves byte-identical copies at LUH2/LUH2_GCB_2022/, but its TLS
# chain does not verify (see the -k workaround below), so it is not the source
# of record.
#
# staticData_quarterdeg.nc is NOT part of the GCB record -- it is the
# vintage-independent static grid (cell areas, land mask), published only under
# luh.umd.edu/LUH2/LUH2_v2h/, so that one file is still fetched from there.
#
# References:
#   Hurtt, G. C. et al. (2020) doi:10.5194/gmd-13-5425-2020   (LUH2 v2h)
#   Chini, L. et al. (2021)   doi:10.5194/essd-13-4175-2021   (GCB variants)
#   Data:                     doi:10.5281/zenodo.15556812     (LUH2-GCB2022)
#
# Licence:
#   LUH2-GCB2022 (states.nc, management.nc): CC BY 4.0
#     (https://zenodo.org/records/15556812).
#   LUH2 v2h staticData_quarterdeg.nc: unverified (no licence stated on
#     https://luh.umd.edu/data.shtml).

# Zenodo assets, with the byte size and MD5 published on the record. The local
# name is what the WHEP readers and prepare_spatialize_all.R expect to find.
.luh2_zenodo_assets <- function() {
  tibble::tribble(
    ~asset, ~local_name, ~bytes, ~md5,
    "states4.nc",
    "states.nc",
    6657587367,
    "411ef3d657c3108942954c895f658a17",
    "management4.nc",
    "management.nc",
    2172626928,
    "4b8a2090876f410c6573e47f441566dc"
  )
}

download_luh2 <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  target_dir <- file.path(dest_dir, "LUH2", "LUH2-GCB2022")
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  # 6.7 GB over the default 60 s timeout never finishes, and any finite budget is
  # a guess about someone else's bandwidth. 0 disables the timeout in libcurl.
  # download_all() raises it too, but this script is also run on its own.
  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  options(timeout = 0L)

  assets <- .luh2_zenodo_assets()
  purrr::pwalk(assets, \(asset, local_name, bytes, md5) {
    .luh2_fetch_zenodo(target_dir, asset, local_name, bytes, md5)
  })
  .luh2_fetch_static_grid(target_dir)

  cli::cli_alert_success("LUH2-GCB2022 ready in {.path {target_dir}}")
  cli::cli_alert_info(
    "Point {.envvar WHEP_LUH2_DIR} at that directory. Note the path changed
     from {.path LUH2/LUH2 v2h}: that held the base v2h release (850-2015),
     a different product from GCB2022 (850-2022)."
  )
  invisible(target_dir)
}

# Fetch one Zenodo asset and verify it against the published MD5. An existing
# file of the right size is left alone rather than re-hashed, so re-running is
# cheap; a wrong-sized file is re-downloaded.
.luh2_fetch_zenodo <- function(target_dir, asset, local_name, bytes, md5) {
  fpath <- file.path(target_dir, local_name)
  if (file.exists(fpath) && file.size(fpath) == bytes) {
    cli::cli_alert_info(
      "LUH2 {local_name}: already present ({round(bytes / 1e9, 1)} GB)"
    )
    return(invisible(fpath))
  }
  url <- paste0(
    "https://zenodo.org/api/records/15556812/files/",
    asset,
    "/content"
  )
  cli::cli_alert(
    "Downloading LUH2-GCB2022 {asset} ({round(bytes / 1e9, 1)} GB)..."
  )
  tmp_path <- paste0(fpath, ".tmp")
  on.exit(unlink(tmp_path), add = TRUE)
  status <- utils::download.file(url, tmp_path, mode = "wb")
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_path) ||
      file.size(tmp_path) <= 0
  ) {
    cli::cli_abort(
      "LUH2 {asset} download failed (status {.val {status}})."
    )
  }
  .luh2_check_md5(tmp_path, md5, label = local_name)
  if (!isTRUE(file.rename(tmp_path, fpath))) {
    cli::cli_abort("Could not move LUH2 {local_name} into {.path {fpath}}.")
  }
  invisible(fpath)
}

.luh2_check_md5 <- function(fpath, md5, label = basename(fpath)) {
  cli::cli_alert("Verifying {label} against its published MD5...")
  if (!identical(unname(tools::md5sum(fpath)), md5)) {
    unlink(fpath)
    cli::cli_abort(c(
      "{.file {label}} does not match the MD5 published on Zenodo.",
      x = "The partial or corrupt file was removed.",
      i = "Re-run to download it again."
    ))
  }
  cli::cli_alert_success("{label}: MD5 verified")
}

# The static grid is only published under luh.umd.edu/LUH2/LUH2_v2h/, whose TLS
# chain has intermittently failed verification. Try verified TLS first, then
# fall back to curl -k when available (libcurl ignores `extra`). It is
# vintage-independent, so taking it from the v2h path is correct for GCB2022.
.luh2_fetch_static_grid <- function(target_dir) {
  fname <- "staticData_quarterdeg.nc"
  fpath <- file.path(target_dir, fname)
  if (file.exists(fpath) && file.size(fpath) > 0) {
    cli::cli_alert_info(
      "LUH2 {fname}: already present ({round(file.size(fpath) / 1024)} KB)"
    )
    return(invisible(fpath))
  }
  url <- paste0("https://luh.umd.edu/LUH2/LUH2_v2h/", fname)
  cli::cli_alert("Downloading LUH2 {fname} from luh.umd.edu...")
  tmp_path <- paste0(fpath, ".tmp")
  on.exit(unlink(tmp_path), add = TRUE)
  dl_result <- tryCatch(
    utils::download.file(url, tmp_path, mode = "wb"),
    error = function(e) 1L
  )
  if (
    (!identical(as.integer(dl_result), 0L) ||
      !file.exists(tmp_path) ||
      file.size(tmp_path) <= 0) &&
      nzchar(Sys.which("curl"))
  ) {
    unlink(tmp_path)
    dl_result <- tryCatch(
      utils::download.file(
        url,
        tmp_path,
        mode = "wb",
        method = "curl",
        extra = c("-k", "-L", "-f")
      ),
      error = function(e) 1L
    )
  }
  if (
    !identical(as.integer(dl_result), 0L) ||
      !file.exists(tmp_path) ||
      file.size(tmp_path) <= 0
  ) {
    cli::cli_abort(
      "LUH2 {fname} download failed (status {.val {dl_result}})."
    )
  }
  if (!isTRUE(file.rename(tmp_path, fpath))) {
    cli::cli_abort("Could not move LUH2 {fname} into {.path {fpath}}.")
  }
  cli::cli_alert_success("LUH2 {fname}: saved")
  invisible(fpath)
}
