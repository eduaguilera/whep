# Natural Earth administrative boundaries.
#
# Source: https://www.naturalearthdata.com (public domain, no attribution
# required, but please credit Natural Earth when reusing the maps).
#
# The shapefiles are downloaded on demand from the official Natural Earth
# CDN rather than redistributed with this package, so users always get the
# upstream data straight from the source.

.check_ne_layer <- function(layer) {
  bad <- !rlang::is_string(layer) ||
    !nzchar(layer) ||
    grepl("[/\\\\]|\\.\\.", layer)
  if (bad) {
    cli::cli_abort(
      "{.arg layer} must be a single non-empty Natural Earth layer name."
    )
  }
  invisible(layer)
}

.natural_earth_url <- function(layer) {
  .check_ne_layer(layer)
  paste0("https://naciscdn.org/naturalearth/10m/cultural/", layer, ".zip")
}

.natural_earth_cache_dir <- function() {
  file.path(rappdirs::user_cache_dir("whep"), "naturalearth")
}

# Resolve the path to the Natural Earth 10m admin-1 (states/provinces)
# shapefile, downloading it on first use.
#
# Resolution order:
#   1. `path`, if given (an explicit user-supplied shapefile);
#   2. `getOption("whep.provinces_shapefile")`, for a session-wide override;
#   3. the local cache, populated by downloading from Natural Earth.
.provinces_shapefile <- function(path = NULL) {
  path <- path %||% getOption("whep.provinces_shapefile")

  if (!is.null(path)) {
    if (!rlang::is_string(path) || !nzchar(path)) {
      cli::cli_abort(c(
        "Provinces shapefile path must be a single non-empty file path.",
        i = "Pass a valid {.arg shapefile_path}, or leave it {.code NULL} to
             download the layer from Natural Earth."
      ))
    }
    if (dir.exists(path)) {
      cli::cli_abort(c(
        "Provinces shapefile path is a directory, not a file: {.path {path}}.",
        i = "Pass the {.file .shp} file path via {.arg shapefile_path}, or
             leave it {.code NULL} to download the layer from Natural Earth."
      ))
    }
    if (!file.exists(path)) {
      cli::cli_abort(c(
        "Provinces shapefile not found at {.path {path}}.",
        i = "Pass a valid {.arg shapefile_path}, or leave it {.code NULL} to
             download the layer from Natural Earth."
      ))
    }
    return(path)
  }

  .download_natural_earth("ne_10m_admin_1_states_provinces")
}

# Download and unzip a Natural Earth layer into the cache, returning the
# path to its .shp. Re-uses the cached copy when already present.
.download_natural_earth <- function(layer) {
  .check_ne_layer(layer)
  dir <- .natural_earth_cache_dir()
  if (!rlang::is_string(dir) || !nzchar(dir)) {
    cli::cli_abort("Natural Earth cache directory must be a non-empty path.")
  }
  if (file.exists(dir) && !dir.exists(dir)) {
    cli::cli_abort(
      "Natural Earth cache path exists as a file, not a directory:
       {.path {dir}}."
    )
  }
  shp <- file.path(dir, paste0(layer, ".shp"))

  if (dir.exists(shp)) {
    cli::cli_abort(
      "Cached Natural Earth shapefile path is a directory: {.path {shp}}."
    )
  }
  if (file.exists(shp)) {
    return(shp)
  }

  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(dir)) {
      cli::cli_abort(
        "Could not create Natural Earth cache directory: {.path {dir}}."
      )
    }
  }

  zip <- file.path(dir, paste0(layer, ".zip"))
  on.exit(
    if (file.exists(zip) && !dir.exists(zip)) unlink(zip),
    add = TRUE
  )
  # Resolved into a local rather than interpolated inline: cli >= 3.4.0 reads
  # a `{}` expression starting with a dot as a style name, so
  # `{.url {.natural_earth_url(layer)}}` aborted with "Invalid cli literal"
  # instead of showing this function's own recovery instructions.
  url <- .natural_earth_url(layer)
  cli::cli_alert_info("Downloading {layer} from Natural Earth...")

  ok <- tryCatch(
    {
      status <- utils::download.file(
        url,
        zip,
        mode = "wb",
        quiet = TRUE
      )
      if (!identical(as.integer(status), 0L)) {
        cli::cli_abort("Download failed with status {status}.")
      }
      utils::unzip(zip, exdir = dir)
      TRUE
    },
    error = function(e) e
  )

  if (file.exists(zip) && !dir.exists(zip)) {
    file.remove(zip)
  }

  if (inherits(ok, "error") || !file.exists(shp) || dir.exists(shp)) {
    err_msg <- if (inherits(ok, "error")) conditionMessage(ok)
    cli::cli_abort(c(
      "Could not download the Natural Earth layer {.val {layer}}.",
      x = if (!is.null(err_msg)) "{err_msg}",
      i = "Download {.url {url}} manually and pass the
           unzipped {.file .shp} via {.arg shapefile_path}, or set
           {.code options(whep.provinces_shapefile = \"<path>\")}."
    ))
  }

  cli::cli_alert_success("Cached {layer} in {.path {dir}}")
  shp
}
