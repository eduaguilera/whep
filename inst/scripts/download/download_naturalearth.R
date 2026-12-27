# -----------------------------------------------------------------------
# download_naturalearth.R
#
# Downloads the Natural Earth 10m layers WHEP reads:
#   * admin-0 countries  (cultural) -- country outlines
#   * glaciated areas    (physical) -- the ice source for
#                                      build_polycell_support()
#
# Source: https://www.naturalearthdata.com (public domain)
#
# Licence: Public Domain
#   (https://www.naturalearthdata.com/about/terms-of-use/).

# One layer, fetched only when its shapefile is absent. `category` is Natural
# Earth's own split of the 10m collection into "cultural" and "physical", which
# is part of the URL and not a WHEP choice.
.download_ne_layer <- function(ne_dir, layer, category, sub_dir, size) {
  layer_dir <- file.path(ne_dir, sub_dir)
  shp_path <- file.path(layer_dir, paste0(layer, ".shp"))

  if (file.exists(shp_path) && file.size(shp_path) > 0) {
    cli::cli_alert_info("NaturalEarth {layer}: already exists")
    return(invisible(shp_path))
  }

  dir.create(layer_dir, recursive = TRUE, showWarnings = FALSE)
  url <- paste0(
    "https://naciscdn.org/naturalearth/10m/",
    category,
    "/",
    layer,
    ".zip"
  )
  tmp_zip <- tempfile(paste0(layer, "_"), tmpdir = layer_dir, fileext = ".zip")
  staging <- tempfile(paste0(layer, "_"), tmpdir = layer_dir)
  on.exit(unlink(tmp_zip), add = TRUE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  cli::cli_alert("Downloading Natural Earth {layer} (~{size})...")
  status <- utils::download.file(url, tmp_zip, mode = "wb", quiet = FALSE)
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_zip) ||
      file.size(tmp_zip) <= 0
  ) {
    cli::cli_abort(
      "Natural Earth {layer} download failed (status {.val {status}})."
    )
  }
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  utils::unzip(tmp_zip, exdir = staging)
  staged_shp <- file.path(staging, paste0(layer, ".shp"))
  if (!file.exists(staged_shp) || file.size(staged_shp) <= 0) {
    cli::cli_abort(
      "Natural Earth archive did not contain {.file {paste0(layer, '.shp')}}."
    )
  }
  for (f in list.files(staging, full.names = TRUE)) {
    dst <- file.path(layer_dir, basename(f))
    if (file.exists(dst)) {
      unlink(dst, recursive = TRUE)
    }
    if (!isTRUE(file.rename(f, dst))) {
      cli::cli_abort(
        "Could not move {.file {basename(f)}} into {.path {layer_dir}}."
      )
    }
  }
  cli::cli_alert_success("NaturalEarth {layer}: saved")
  invisible(shp_path)
}

download_naturalearth <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  ne_dir <- file.path(dest_dir, "NaturalEarth")

  # Kept in `Countries_shape/` because that is where it already lives on every
  # machine that has run this script before.
  .download_ne_layer(
    ne_dir,
    "ne_10m_admin_0_countries",
    "cultural",
    "Countries_shape",
    "5 MB"
  )

  # `read_glaciated_areas()` expects `<layer>/<layer>.shp` under
  # `WHEP_NATURALEARTH_DIR`, so the directory is named for the layer.
  .download_ne_layer(
    ne_dir,
    "ne_10m_glaciated_areas",
    "physical",
    "ne_10m_glaciated_areas",
    "1 MB"
  )

  invisible()
}
