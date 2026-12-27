# -----------------------------------------------------------------------
# download_hwsd.R
#
# Downloads HWSD v2 raster from FAO S3 and SQLite database from ISRIC,
# extracting topsoil attributes to CSV.
#
# Reference:
#   FAO/IIASA/ISRIC/ISSCAS/JRC (2012) "Harmonized World Soil Database"
#   FAO & IIASA (2023) HWSD v2.0, doi:10.4060/cc3823en
#
# Licence: CC BY-NC-SA 3.0 IGO (HWSD v2.0, FAO & IIASA 2023;
#   https://openknowledge.fao.org/handle/20.500.14283/cc3823en).

download_hwsd <- function(dest_dir) {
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

  hwsd_dir <- file.path(dest_dir, "HWSD")
  dir.create(hwsd_dir, recursive = TRUE, showWarnings = FALSE)
  base_url <- "https://s3.eu-west-1.amazonaws.com/data.gaezdev.aws.fao.org/HWSD"

  # Raster (HWSD2 zip extracts as HWSD2.bil, rename to hwsd.bil)
  bil_path <- file.path(hwsd_dir, "hwsd.bil")
  if (!file.exists(bil_path) || file.size(bil_path) <= 0) {
    .hwsd_fetch_raster(base_url, hwsd_dir, bil_path)
  } else {
    cli::cli_alert_info("HWSD raster: already exists")
  }

  # Database -> CSV (from SQLite, no mdb-export needed)
  csv_path <- file.path(hwsd_dir, "hwsd_data.csv")
  if (file.exists(csv_path) && file.size(csv_path) > 0) {
    cli::cli_alert_info("HWSD CSV: already exists")
    return(invisible())
  }

  sqlite_path <- file.path(hwsd_dir, "HWSD2.sqlite")
  if (!file.exists(sqlite_path) || file.size(sqlite_path) <= 0) {
    cli::cli_alert("Downloading HWSD2 SQLite database (~64 MB)...")
    .hwsd_download_file(
      "https://www.isric.org/sites/default/files/HWSD2.sqlite",
      sqlite_path,
      "HWSD2 SQLite database"
    )
  }

  cli::cli_alert("Extracting topsoil attributes from SQLite...")
  if (!requireNamespace("RSQLite", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg RSQLite} is required to extract HWSD2 topsoil attributes.",
      i = "Install it with {.code install.packages(\"RSQLite\")}."
    ))
  }
  if (!requireNamespace("DBI", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg DBI} is required to extract HWSD2 topsoil attributes.",
      i = "Install it with {.code install.packages(\"DBI\")}."
    ))
  }
  db <- DBI::dbConnect(
    RSQLite::SQLite(),
    sqlite_path,
    flags = RSQLite::SQLITE_RO
  )
  on.exit(DBI::dbDisconnect(db), add = TRUE)

  layers <- DBI::dbGetQuery(
    db,
    "SELECT HWSD2_SMU_ID, LAYER, SHARE, WRB2, SAND, SILT, CLAY, TEXTURE_USDA,
            PH_WATER, ORG_CARBON, BULK, REF_BULK, COARSE
     FROM HWSD2_LAYERS
     WHERE LAYER = 'D1'"
  ) |>
    tibble::as_tibble()

  hwsd <- extract_hwsd2_topsoil(layers)

  tmp_csv <- paste0(csv_path, ".tmp")
  on.exit(unlink(tmp_csv), add = TRUE)
  readr::write_csv(hwsd, tmp_csv)
  if (!isTRUE(file.rename(tmp_csv, csv_path))) {
    cli::cli_abort("Could not move HWSD CSV into {.path {csv_path}}.")
  }
  cli::cli_alert_success("HWSD CSV: {nrow(hwsd)} rows")
  invisible()
}

.hwsd_download_file <- function(url, dest_path, label) {
  tmp_path <- paste0(dest_path, ".tmp")
  on.exit(unlink(tmp_path), add = TRUE)
  status <- utils::download.file(url, tmp_path, mode = "wb")
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_path) ||
      file.size(tmp_path) <= 0
  ) {
    cli::cli_abort("{label} download failed (status {.val {status}}).")
  }
  if (!isTRUE(file.rename(tmp_path, dest_path))) {
    cli::cli_abort("Could not move {label} into {.path {dest_path}}.")
  }
  invisible(dest_path)
}

.hwsd_fetch_raster <- function(base_url, hwsd_dir, bil_path) {
  zip_path <- file.path(hwsd_dir, "HWSD2_RASTER.zip")
  if (!file.exists(zip_path) || file.size(zip_path) <= 0) {
    cli::cli_alert("Downloading HWSD2 raster (~22 MB)...")
    .hwsd_download_file(
      paste0(base_url, "/HWSD2_RASTER.zip"),
      zip_path,
      "HWSD2 raster"
    )
  }
  staging <- tempfile("hwsd_raster_", tmpdir = hwsd_dir)
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  utils::unzip(zip_path, exdir = staging)

  # Rename HWSD2.* to hwsd.* inside staging so pre-existing files in hwsd_dir
  # (such as HWSD2.sqlite) are never touched.
  extracted <- list.files(
    staging,
    pattern = "^HWSD2\\.",
    full.names = TRUE,
    recursive = TRUE
  )
  for (f in extracted) {
    target_name <- sub("^HWSD2", "hwsd", basename(f))
    dst <- file.path(hwsd_dir, target_name)
    tmp_dst <- paste0(dst, ".tmp")
    if (
      !isTRUE(file.copy(f, tmp_dst, overwrite = TRUE)) ||
        !isTRUE(file.rename(tmp_dst, dst))
    ) {
      unlink(tmp_dst)
      cli::cli_abort("Could not move HWSD raster file into {.path {dst}}.")
    }
  }
  if (!file.exists(bil_path) || file.size(bil_path) <= 0) {
    cli::cli_abort(
      "HWSD2 raster archive did not contain {.file HWSD2.bil}."
    )
  }
  unlink(zip_path)
  cli::cli_alert_success("HWSD raster: saved")
  invisible(bil_path)
}

# HWSD2_LAYERS encodes missing attributes on non-soil units as negative
# sentinel codes (-9 to -1). Recode them to NA on export so readers cannot
# mistake sentinels for measured values (whep#1922).
recode_hwsd2_sentinel <- function(x) {
  val <- as.numeric(x)
  val[!is.na(val) & val < 0] <- NA_real_
  val
}

recode_hwsd2_texture <- function(x) {
  val <- as.integer(x)
  val[!is.na(val) & val <= 0L] <- NA_integer_
  val
}

extract_hwsd2_topsoil <- function(layers) {
  layers |>
    dplyr::filter(.data$LAYER == "D1") |>
    dplyr::transmute(
      mu_global = as.integer(.data$HWSD2_SMU_ID),
      share = recode_hwsd2_sentinel(.data$SHARE),
      t_sand = recode_hwsd2_sentinel(.data$SAND),
      t_silt = recode_hwsd2_sentinel(.data$SILT),
      t_clay = recode_hwsd2_sentinel(.data$CLAY),
      t_usda_tex = recode_hwsd2_texture(.data$TEXTURE_USDA),
      t_ph_h2o = recode_hwsd2_sentinel(.data$PH_WATER),
      t_oc = recode_hwsd2_sentinel(.data$ORG_CARBON),
      t_bulk_density = recode_hwsd2_sentinel(.data$BULK),
      t_ref_bulk_density = recode_hwsd2_sentinel(.data$REF_BULK),
      t_gravel = recode_hwsd2_sentinel(.data$COARSE),
      wrb2 = as.character(.data$WRB2),
      # Stamp the provenance INTO the artifact: inst/scripts/
      # export_hwsd_attributes.R writes this same filename from HWSD v1.2,
      # whose topsoil is 0-30 cm, while D1 here is 0-20 cm. Without this a
      # reader cannot tell which depth it holds (whep#851).
      source = "hwsd2",
      topsoil_depth_cm = 20
    )
}
