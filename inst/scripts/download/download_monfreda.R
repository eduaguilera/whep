# -----------------------------------------------------------------------
# download_monfreda.R
#
# Downloads Monfreda et al. (2008) harvested area and yield GeoTIFFs
# for 175 crops from Google Cloud Storage.
#
# Reference:
#   Monfreda, C. et al. (2008) doi:10.1029/2007GB002947
#
# Licence: CC BY 4.0
#   (http://www.earthstat.org/harvested-area-yield-175-crops/).

download_monfreda <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)

  gcs_url <- "https://storage.googleapis.com/earthstat/HarvestedAreaYield175Crops_Geotiff.zip"
  root_dir <- file.path(dest_dir, "HarvestedAreaYield175Crops_Geotiff")
  target_dir <- file.path(root_dir, "GeoTiff")

  if (
    dir.exists(target_dir) &&
      length(list.dirs(target_dir, recursive = FALSE)) > 0L &&
      length(.monfreda_missing(target_dir)) == 0L
  ) {
    n_crops <- length(list.dirs(target_dir, recursive = FALSE))
    cli::cli_alert_info("Monfreda: already extracted ({n_crops} crops)")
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

  zip_path <- file.path(dest_dir, "HarvestedAreaYield175Crops_Geotiff.zip")
  if (!file.exists(zip_path) || file.size(zip_path) <= 0) {
    cli::cli_alert("Downloading Monfreda yields (~902 MB)...")
    tmp_zip <- paste0(zip_path, ".tmp")
    on.exit(unlink(tmp_zip), add = TRUE)
    status <- utils::download.file(gcs_url, tmp_zip, mode = "wb")
    if (
      !identical(as.integer(status), 0L) ||
        !file.exists(tmp_zip) ||
        file.size(tmp_zip) <= 0
    ) {
      cli::cli_abort("Monfreda download failed (status {.val {status}}).")
    }
    if (!isTRUE(file.rename(tmp_zip, zip_path))) {
      cli::cli_abort("Could not move Monfreda archive into {.path {zip_path}}.")
    }
  }

  staging <- tempfile("monfreda_", tmpdir = dest_dir)
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  cli::cli_alert("Extracting...")
  utils::unzip(zip_path, exdir = staging)
  unlink(file.path(staging, "__MACOSX"), recursive = TRUE)

  staged_root <- file.path(staging, "HarvestedAreaYield175Crops_Geotiff")
  staged_target <- file.path(staged_root, "GeoTiff")
  n_tifs <- if (dir.exists(staged_target)) {
    length(list.files(staged_target, pattern = "\\.tif$", recursive = TRUE))
  } else {
    0L
  }
  if (n_tifs == 0L) {
    cli::cli_abort(
      "Monfreda archive extracted no {.file .tif} files under {.path GeoTiff}."
    )
  }
  if (dir.exists(root_dir)) {
    unlink(root_dir, recursive = TRUE)
  }
  if (!isTRUE(file.rename(staged_root, root_dir))) {
    cli::cli_abort("Could not move Monfreda data into {.path {root_dir}}.")
  }
  unlink(zip_path)

  n_crops <- length(list.dirs(target_dir, recursive = FALSE))
  .monfreda_check_complete(target_dir)
  cli::cli_alert_success("Monfreda: {n_crops} crops, {n_tifs} GeoTIFFs")
  invisible(target_dir)
}

# The crop layers a complete extraction should contain.
#
# `earthstat_mapping.csv` carries one row per name in the archive's metadata
# table (175), and `in_raster_archive` says which of those actually ship as a
# raster directory. Three do not -- coir, gums and popcorn -- verified by a
# fresh download on 2026-08-19 that extracted 172. Expecting 175 here would
# make this warn on every correct download, which is how a guard gets ignored.
#
# Counting directories is not enough and was not enough. The old guard passed
# any extraction with 170, and a local copy sat at 169 for long enough that
# `earthstat_mapping.csv` was built from it -- which is how barley, a major
# cereal, came to have no crosswalk row at all. A count cannot say WHICH layer
# is absent, and that is the only thing worth knowing here.
.monfreda_expected_crops <- function() {
  path <- system.file("extdata", "earthstat_mapping.csv", package = "whep")
  if (!nzchar(path)) {
    path <- file.path("inst", "extdata", "earthstat_mapping.csv")
  }
  if (!file.exists(path)) {
    return(character())
  }
  crosswalk <- utils::read.csv(path, stringsAsFactors = FALSE)
  crosswalk$earthstat_name[crosswalk$in_raster_archive]
}

.monfreda_missing <- function(target_dir) {
  expected <- .monfreda_expected_crops()
  if (length(expected) == 0L) {
    return(character())
  }
  setdiff(expected, basename(list.dirs(target_dir, recursive = FALSE)))
}

# Warn rather than abort: a partial archive is still usable, and the crops
# that did arrive should not be thrown away over the ones that did not. But
# it has to be said out loud, because the consumer is silent about it --
# `prepare_crop_patterns()` only reaches a layer that has a crosswalk row,
# and `.read_one_earthstat_crop()` returns an empty tibble for a missing tif.
.monfreda_check_complete <- function(target_dir) {
  missing <- .monfreda_missing(target_dir)
  if (length(missing) == 0L) {
    return(invisible())
  }
  cli::cli_alert_warning(
    "Monfreda: {length(missing)} crop layer{?s} absent from
     {.path {target_dir}}: {.val {missing}}. Every one of them will be
     silently missing from crop_patterns."
  )
  invisible()
}
