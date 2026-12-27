# -----------------------------------------------------------------------
# download_hyde.R
#
# Downloads the HYDE 3.2.1 baseline archive, which carries the gridded
# total, urban and rural population counts read_hyde_population() reads,
# among others for the human-population nitrogen term (build_human_n()).
#
# HYDE is distributed as one 5 GB baseline archive containing per-year ZIPs
# ("2010AD_pop.zip"), which is the granularity read_hyde_population() wants:
# it opens one year's archive at a time rather than holding the series. So
# this extracts the outer archive and leaves the per-year ZIPs alone.
#
# Point WHEP_HYDE_DIR at the directory holding the per-year ZIPs, reported
# at the end of the run.
#
# Not to be confused with download_population.R, which fetches the ISIMIP3a
# gridded TOTAL population for LPJmL's popdens forcing. HYDE supplies the
# urban/rural split that ISIMIP's total does not carry, so the two are
# different quantities for different consumers, not duplicates.
#
# Source: DANS Data Station Archaeology, doi:10.17026/DANS-25G-GEZ3
#   (Dataverse; file ids resolved from the dataset's own metadata).
# Licence: CC BY 3.0 per readme_release_HYDE3.2.1.txt; CC0 1.0 in DANS
#   Dataverse metadata (https://doi.org/10.17026/DANS-25G-GEZ3).
#
# References:
#   Klein Goldewijk, K., Beusen, A., Doelman, J. & Stehfest, E. (2017).
#   Anthropogenic land use estimates for the Holocene - HYDE 3.2.
#   Earth System Science Data 9, 927-953. doi:10.5194/essd-9-927-2017
# -----------------------------------------------------------------------

HYDE_DOI <- "doi:10.17026/DANS-25G-GEZ3"
HYDE_BASE <- "https://archaeology.datastations.nl/api/access/datafile"

# Dataverse file ids for HYDE 3.2.1, from the dataset metadata endpoint
# (api/datasets/export?exporter=dataverse_json). Ids are stable per file
# version; .hyde_check_ids() re-resolves them so a silent republication
# surfaces as an error rather than a wrong download.
HYDE_FILES <- list(
  baseline = list(id = 5490328L, name = "HYDE3_2_1-baseline.zip"),
  readme = list(id = 5396388L, name = "readme_release_HYDE3.2.1.txt")
)

download_hyde <- function(dest_dir, years = NULL, timeout = 7200) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  hyde_dir <- file.path(dest_dir, "HYDE")
  dir.create(hyde_dir, recursive = TRUE, showWarnings = FALSE)

  .hyde_check_ids()
  for (entry in HYDE_FILES) {
    .hyde_download_file(entry, hyde_dir, timeout)
  }
  zip_dir <- .hyde_extract_baseline(hyde_dir, years)

  cli::cli_alert_success("HYDE 3.2.1 ready.")
  cli::cli_inform(c(i = "Set {.envvar WHEP_HYDE_DIR} to {.file {zip_dir}}."))
  invisible(zip_dir)
}

# -- Private helpers ----------------------------------------------------

# Confirm the recorded file ids still name the files we expect. A Dataverse
# id points at one file version, so if the archive is republished the id
# either 404s or serves something else; either way we want to know before
# spending an hour on a 5 GB download.
.hyde_check_ids <- function() {
  url <- paste0(
    "https://archaeology.datastations.nl/api/datasets/export",
    "?exporter=dataverse_json&persistentId=",
    HYDE_DOI
  )
  meta <- try(jsonlite::fromJSON(url, simplifyVector = FALSE), silent = TRUE)
  if (inherits(meta, "try-error")) {
    cli::cli_warn(
      "Could not reach DANS to verify file ids; downloading anyway."
    )
    return(invisible(NULL))
  }
  published <- .hyde_published_names(meta)
  for (entry in HYDE_FILES) {
    name <- published[[as.character(entry$id)]]
    if (is.null(name)) {
      cli::cli_abort(c(
        "HYDE file id {entry$id} is no longer in {.val {HYDE_DOI}}.",
        i = "The archive was probably republished; re-resolve the ids from
             the dataset metadata and update {.code HYDE_FILES}."
      ))
    }
    if (!identical(name, entry$name)) {
      cli::cli_abort(
        "HYDE file id {entry$id} now names {.file {name}}, not
         {.file {entry$name}}."
      )
    }
  }
  invisible(NULL)
}

.hyde_published_names <- function(meta) {
  files <- meta$datasetVersion$files
  ids <- vapply(files, \(f) as.character(f$dataFile$id), character(1))
  names <- vapply(files, \(f) f$dataFile$filename, character(1))
  stats::setNames(as.list(names), ids)
}

.hyde_download_file <- function(entry, hyde_dir, timeout) {
  out_path <- file.path(hyde_dir, entry$name)
  if (file.exists(out_path) && file.size(out_path) > 0) {
    cli::cli_alert_info("HYDE {entry$name}: already exists")
    return(invisible(out_path))
  }
  cli::cli_alert("Downloading {entry$name}...")
  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  if (
    !is.numeric(old_timeout) ||
      length(old_timeout) != 1L ||
      is.na(old_timeout) ||
      (old_timeout > 0 && old_timeout < timeout)
  ) {
    options(timeout = timeout)
  }
  tmp_path <- paste0(out_path, ".tmp")
  on.exit(unlink(tmp_path), add = TRUE)
  status <- utils::download.file(
    paste0(HYDE_BASE, "/", entry$id),
    tmp_path,
    mode = "wb",
    quiet = TRUE
  )
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp_path) ||
      file.size(tmp_path) <= 0
  ) {
    cli::cli_abort(
      "HYDE {.file {entry$name}} download failed (status {.val {status}})."
    )
  }
  if (!isTRUE(file.rename(tmp_path, out_path))) {
    cli::cli_abort(
      "Could not move HYDE {.file {entry$name}} into {.path {out_path}}."
    )
  }
  cli::cli_alert_success("HYDE {entry$name}: saved")
  invisible(out_path)
}

# Turn the downloaded archive into the per-year ZIPs read_hyde_population()
# opens, and return the directory holding them (the value for WHEP_HYDE_DIR).
#
# Two things make this more than an unzip. The archive is 4.97 GB, i.e. zip64,
# which R's internal unzip cannot even list -- so an external unzip is required.
# And DANS packages the data differently from the PBL portal the reader was
# written against: it ships baseline/asc/<year>AD_pop/<count>_<year>AD.asc
# loose, not "<year>AD_pop.zip". Of the 78 GB and 2738 entries inside, the
# reader wants the three population counts per year (HYDE_COUNTS), so extract
# only those and repackage them under the names it opens.
.hyde_extract_baseline <- function(hyde_dir, years = NULL) {
  archive <- file.path(hyde_dir, HYDE_FILES$baseline$name)
  zip_dir <- file.path(hyde_dir, "pop_zip")
  dir.create(zip_dir, recursive = TRUE, showWarnings = FALSE)
  unzip_bin <- .hyde_unzip_bin()

  by_year <- .hyde_count_members(archive, unzip_bin, years)
  if (length(by_year) == 0L) {
    cli::cli_abort(c(
      "No {.file popc/urbc/rurc_<year>AD.asc} entries in {.file {archive}}.",
      i = "The HYDE packaging has changed; {.fn read_hyde_population} reads
           the population counts from one per-year archive."
    ))
  }
  cli::cli_alert(
    "Repackaging {length(by_year)} year{?s} of population counts..."
  )
  purrr::iwalk(by_year, \(members, year) {
    .hyde_repackage_year(archive, members, year, zip_dir, unzip_bin)
  })
  zip_dir
}

# R's internal unzip is limited to the classic (non-zip64) format, so it fails
# on this 4.97 GB archive. Require a real unzip rather than silently producing
# an empty directory.
.hyde_unzip_bin <- function() {
  bin <- Sys.which("unzip")
  if (!nzchar(bin)) {
    cli::cli_abort(c(
      "No {.command unzip} on PATH.",
      i = "The HYDE archive is zip64 (4.97 GB); R's internal unzip cannot
           read it. Install {.command unzip} (or extract by hand and point
           {.envvar WHEP_HYDE_DIR} at the per-year ZIPs)."
    ))
  }
  unname(bin)
}

# The counts read_hyde_population() selects by `variable`: total (its
# default, and build_human_n()'s default basis), urban and rural.
HYDE_COUNTS <- c("popc", "urbc", "rurc")

# Archive members holding HYDE_COUNTS, split by year. A year missing any of
# the three is an abort, not a partial archive: the reader would fail on it
# later, far from the cause.
.hyde_count_members <- function(archive, unzip_bin, years) {
  listing <- suppressWarnings(
    system2(
      unzip_bin,
      c("-Z1", shQuote(archive)),
      stdout = TRUE,
      stderr = FALSE
    )
  )
  status <- attr(listing, "status")
  if (!is.null(status) && !identical(as.integer(status), 0L)) {
    cli::cli_abort(
      "Failed to list HYDE archive {.path {archive}} (unzip status {.val {status}})."
    )
  }
  pattern <- paste0(
    "(",
    paste(HYDE_COUNTS, collapse = "|"),
    ")_[0-9]+AD[.]asc$"
  )
  members <- grep(pattern, listing, value = TRUE)
  year <- sub("^[a-z]+_([0-9]+)AD[.]asc$", "\\1", basename(members))
  if (!is.null(years)) {
    keep <- year %in% as.character(years)
    members <- members[keep]
    year <- year[keep]
  }
  by_year <- split(members, year)
  short <- names(by_year)[lengths(by_year) != length(HYDE_COUNTS)]
  if (length(short) > 0L) {
    cli::cli_abort(c(
      "HYDE year{?s} {.val {short}} lack{?s/} one of {.val {HYDE_COUNTS}}.",
      i = "Every per-year archive must hold all three counts."
    ))
  }
  by_year
}

# An existing ZIP is reused only if it already holds every count: earlier
# versions of this script packed urbc alone, and such a ZIP must be rebuilt
# rather than kept, or the total-population default fails on it.
.hyde_zip_complete <- function(out_zip, year) {
  if (!file.exists(out_zip) || file.size(out_zip) <= 0) {
    return(FALSE)
  }
  held <- tryCatch(
    utils::unzip(out_zip, list = TRUE)$Name,
    error = function(e) character(),
    warning = function(w) character()
  )
  all(paste0(HYDE_COUNTS, "_", year, "AD.asc") %in% held)
}

.hyde_repackage_year <- function(archive, members, year, zip_dir, unzip_bin) {
  out_zip <- file.path(zip_dir, paste0(year, "AD_pop.zip"))
  if (.hyde_zip_complete(out_zip, year)) {
    return(invisible(out_zip))
  }
  staging <- tempfile(paste0("hyde_", year, "_"))
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  tmp_zip <- paste0(out_zip, ".tmp")
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  on.exit(unlink(tmp_zip), add = TRUE)
  unzip_status <- system2(
    unzip_bin,
    c(
      "-o",
      "-j",
      "-q",
      shQuote(archive),
      shQuote(members),
      "-d",
      shQuote(staging)
    )
  )
  if (!identical(as.integer(unzip_status), 0L)) {
    cli::cli_abort(
      "Failed to extract HYDE year {year} (unzip status {.val {unzip_status}})."
    )
  }
  staged_files <- file.path(staging, basename(members))
  zip_status <- utils::zip(
    zipfile = tmp_zip,
    files = staged_files,
    flags = "-q -j"
  )
  if (
    !identical(as.integer(zip_status), 0L) ||
      !.hyde_zip_complete(tmp_zip, year)
  ) {
    cli::cli_abort(
      "Failed to repackage HYDE year {year} into {.path {out_zip}}."
    )
  }
  if (!isTRUE(file.rename(tmp_zip, out_zip))) {
    cli::cli_abort("Could not move HYDE archive into {.path {out_zip}}.")
  }
  invisible(out_zip)
}
