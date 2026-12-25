# -----------------------------------------------------------------------
# download_hwsd.R
#
# Downloads HWSD v2 raster from FAO S3 and SQLite database from ISRIC,
# extracting topsoil attributes to CSV.
#
# Reference:
#   FAO/IIASA/ISRIC/ISSCAS/JRC (2012) "Harmonized World Soil Database"

download_hwsd <- function(dest_dir) {
  hwsd_dir <- file.path(dest_dir, "HWSD")
  if (!dir.exists(hwsd_dir)) {
    dir.create(hwsd_dir, recursive = TRUE)
  }
  base_url <- "https://s3.eu-west-1.amazonaws.com/data.gaezdev.aws.fao.org/HWSD"

  # Raster (HWSD2 zip extracts as HWSD2.bil, rename to hwsd.bil)
  bil_path <- file.path(hwsd_dir, "hwsd.bil")
  if (!file.exists(bil_path)) {
    zip_path <- file.path(hwsd_dir, "HWSD2_RASTER.zip")
    if (!file.exists(zip_path) || file.size(zip_path) == 0) {
      cli::cli_alert("Downloading HWSD2 raster (~22 MB)...")
      download.file(
        paste0(base_url, "/HWSD2_RASTER.zip"),
        zip_path,
        mode = "wb"
      )
    }
    utils::unzip(zip_path, exdir = hwsd_dir)
    file.remove(zip_path)
    # Rename HWSD2.* to hwsd.*
    for (f in list.files(hwsd_dir, pattern = "^HWSD2\\.", full.names = TRUE)) {
      file.rename(f, file.path(hwsd_dir, sub("^HWSD2", "hwsd", basename(f))))
    }
    cli::cli_alert_success("HWSD raster: saved")
  } else {
    cli::cli_alert_info("HWSD raster: already exists")
  }

  # Database → CSV (from SQLite, no mdb-export needed)
  csv_path <- file.path(hwsd_dir, "hwsd_data.csv")
  if (file.exists(csv_path)) {
    cli::cli_alert_info("HWSD CSV: already exists")
    return(invisible())
  }

  sqlite_path <- file.path(hwsd_dir, "HWSD2.sqlite")
  if (!file.exists(sqlite_path) || file.size(sqlite_path) == 0) {
    cli::cli_alert("Downloading HWSD2 SQLite database (~64 MB)...")
    download.file(
      "https://www.isric.org/sites/default/files/HWSD2.sqlite",
      sqlite_path,
      mode = "wb"
    )
  }

  cli::cli_alert("Extracting topsoil attributes from SQLite...")
  if (!requireNamespace("RSQLite", quietly = TRUE)) {
    install.packages("RSQLite")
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

  readr::write_csv(hwsd, csv_path)
  cli::cli_alert_success("HWSD CSV: {nrow(hwsd)} rows")
  invisible()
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
