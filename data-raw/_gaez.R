# Helper for grid_aez.R: download a GAEZ v4 (FAO/IIASA) GeoTIFF layer and return
# its local path. GAEZ v4 is open access (CC BY 4.0); the full-resolution
# 5-arc-min layers are served as individual public objects from the FAO Google
# Cloud Storage bucket, even though bucket listing is restricted. Layers are
# cached under WHEP_DATARAW_CACHE. Set WHEP_GAEZ_DIR to a directory of
# pre-downloaded layers (by bucket basename) to override the download.

gaez_layer <- function(key) {
  if (
    !is.character(key) ||
      length(key) != 1L ||
      is.na(key) ||
      !nzchar(trimws(key))
  ) {
    cli::cli_abort(
      "{.arg key} must be a single non-empty character string."
    )
  }

  override <- Sys.getenv("WHEP_GAEZ_DIR", unset = "")
  if (nzchar(override)) {
    if (!dir.exists(override)) {
      cli::cli_abort(c(
        "{.envvar WHEP_GAEZ_DIR} directory does not exist.",
        "x" = "Got {.path {override}}."
      ))
    }
    local <- file.path(override, basename(key))
    if (file.exists(local)) {
      return(local)
    }
  }

  cache_dir <- Sys.getenv("WHEP_DATARAW_CACHE", unset = "")
  if (!nzchar(cache_dir)) {
    cache_dir <- rappdirs::user_cache_dir("whep")
  }
  out <- file.path(cache_dir, "gaez")
  dir.create(out, showWarnings = FALSE, recursive = TRUE)

  dest <- file.path(out, basename(key))
  if (!file.exists(dest)) {
    url <- paste0("https://storage.googleapis.com/gaez-v4-data/", key)
    tmp <- tempfile(pattern = ".gaez_", tmpdir = out)
    on.exit(unlink(tmp), add = TRUE)
    message("Downloading GAEZ v4 layer ", basename(key))
    status <- utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
    if (!identical(as.integer(status), 0L) || !file.exists(tmp)) {
      cli::cli_abort(c(
        "Failed to download GAEZ v4 layer {.val {basename(key)}}.",
        "x" = "URL: {.url {url}} (exit status {.val {status}})."
      ))
    }
    if (!file.rename(tmp, dest)) {
      cli::cli_abort(
        "Failed to move downloaded GAEZ layer into {.path {dest}}."
      )
    }
  }
  dest
}
