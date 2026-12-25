# Helper for mirca_season.R: returns the directory holding the MIRCA2000
# condensed cropping calendars (cropping_calendar_rainfed.txt /
# cropping_calendar_irrigated.txt). By default it downloads the official Zenodo
# archive (Portmann et al. 2010, MIRCA2000 v1.1, record 7422506) and
# decompresses the two calendar files, so the data-prep is reproducible without
# a local copy. Set WHEP_MIRCA_DIR to a local directory to override; set
# WHEP_DATARAW_CACHE to change the cache directory.

.decompress_gz_lines <- function(gz, txt) {
  con <- gzfile(gz, open = "rt")
  on.exit(close(con), add = TRUE)
  writeLines(readLines(con), txt)
}

mirca_calendar_dir <- function() {
  override <- Sys.getenv("WHEP_MIRCA_DIR", unset = "")
  if (nzchar(override)) {
    if (!dir.exists(override)) {
      cli::cli_abort(c(
        "{.envvar WHEP_MIRCA_DIR} directory does not exist.",
        "x" = "Got {.path {override}}."
      ))
    }
    return(override)
  }

  cache_dir <- Sys.getenv("WHEP_DATARAW_CACHE", unset = "")
  if (!nzchar(cache_dir)) {
    cache_dir <- rappdirs::user_cache_dir("whep")
  }
  out <- file.path(cache_dir, "condensed_cropping_calendars")
  kinds <- c("rainfed", "irrigated")
  txts <- file.path(out, paste0("cropping_calendar_", kinds, ".txt"))
  if (all(file.exists(txts))) {
    return(out)
  }

  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  url <- paste0(
    "https://zenodo.org/records/7422506/files/",
    "condensed_cropping_calendars.zip?download=1"
  )
  zip <- file.path(cache_dir, "condensed_cropping_calendars.zip")
  tmp_zip <- tempfile(pattern = ".mirca_", tmpdir = cache_dir, fileext = ".zip")
  on.exit(unlink(tmp_zip), add = TRUE)
  message("Downloading MIRCA2000 condensed cropping calendars from Zenodo")
  status <- utils::download.file(url, tmp_zip, mode = "wb", quiet = TRUE)
  if (!identical(as.integer(status), 0L) || !file.exists(tmp_zip)) {
    cli::cli_abort(c(
      "Failed to download MIRCA2000 cropping calendars.",
      "x" = "URL: {.url {url}} (exit status {.val {status}})."
    ))
  }
  if (!file.rename(tmp_zip, zip)) {
    cli::cli_abort("Failed to move downloaded archive to {.path {zip}}.")
  }
  utils::unzip(zip, exdir = cache_dir)

  # Zenodo ships the calendars gzipped; the parser reads plain text.
  for (kind in kinds) {
    gz <- file.path(out, paste0("cropping_calendar_", kind, ".txt.gz"))
    txt <- file.path(out, paste0("cropping_calendar_", kind, ".txt"))
    if (!file.exists(txt) && file.exists(gz)) {
      .decompress_gz_lines(gz, txt)
    }
  }
  missing_txts <- txts[!file.exists(txts)]
  if (length(missing_txts) > 0L) {
    cli::cli_abort(c(
      "Expected MIRCA2000 calendar file{?s} missing after extraction.",
      "x" = "Missing: {.path {missing_txts}}."
    ))
  }
  out
}
