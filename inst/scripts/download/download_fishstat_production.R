# Obtain FAO FishStat Global Production (1950-present, Capture + Aquaculture).
# Usage:
#   source("inst/scripts/download/download_fishstat_production.R")
#   download_fishstat_production("/path/to/raw-data")
# Returns /path/to/raw-data/FISHSTAT_PROD, the directory expected by
# read_fishstat_production() via WHEP_FISHSTAT_PROD_DIR.
#
# Official FAO Fisheries and Aquaculture Division bulk archive:
#   https://www.fao.org/fishery/static/Data/GlobalProduction_2026.1.0.zip
#   (GlobalProduction_2026.1.0, published 2026-03-30, covers 1950-2024).
# This checksum fingerprints the verified official download bytes; it is not a
# publisher-supplied checksum.
# SHA256: 90aee535410b3e6c7e9456073564d08c6ca5e2e204632d922e571de29c5e3045.
download_fishstat_production <- function(dest_dir, overwrite = FALSE) {
  output_dir <- file.path(dest_dir, "FISHSTAT_PROD")
  if (dir.exists(output_dir) && !isTRUE(overwrite)) {
    cli::cli_abort(c(
      "Refusing to overwrite existing {.path {output_dir}}.",
      "i" = "Pass {.code overwrite = TRUE} to replace the extracted archive."
    ))
  }
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  archive <- tempfile("fishstat-prod-", tmpdir = dest_dir, fileext = ".zip")
  on.exit(unlink(archive), add = TRUE)
  url <- paste0(
    "https://www.fao.org/fishery/static/Data/",
    "GlobalProduction_2026.1.0.zip"
  )
  cli::cli_alert("Downloading FAO FishStat Global Production (2026.1.0)...")
  utils::download.file(url, archive, mode = "wb")
  .fsp_extract_archive(
    archive = archive,
    output_dir = output_dir,
    expected_md5 = "201e6f8ba6a996741a9171b8c4b31d5c",
    overwrite = overwrite
  )
  cli::cli_alert_success(
    "Extracted FAO FishStat Global Production to {.path {output_dir}}."
  )
  invisible(output_dir)
}

.fsp_extract_archive <- function(
  archive,
  output_dir,
  expected_md5,
  overwrite = FALSE
) {
  if (dir.exists(output_dir) && !isTRUE(overwrite)) {
    cli::cli_abort("Refusing to overwrite {.path {output_dir}}.")
  }
  actual_md5 <- unname(tools::md5sum(archive))
  if (!identical(actual_md5, expected_md5)) {
    cli::cli_abort(c(
      "FishStat Global Production archive checksum mismatch.",
      "x" = "Expected MD5 {.val {expected_md5}}, got {.val {actual_md5}}."
    ))
  }
  required_files <- c(
    "Global_production_quantity.csv",
    "CL_FI_SPECIES_GROUPS.csv",
    "CL_FI_COUNTRY_GROUPS.csv",
    "CL_FI_PRODUCTION_SOURCE_DET.csv",
    "CL_FI_SYMBOL_SDMX.csv",
    "FSJ_UNIT.csv",
    "ReadMe.txt",
    "ISSCAAP.pdf",
    "META_GLOBAL_PRODUCTION_EN.pdf",
    "NOTES_CAPTURE_COUNTRY_En.html",
    "NOTES_AQUACULTURE_COUNTRY_En.html"
  )
  entries <- utils::unzip(archive, list = TRUE)$Name
  missing_files <- setdiff(required_files, entries)
  if (length(missing_files) > 0L) {
    cli::cli_abort(c(
      "FishStat Global Production archive is missing required files.",
      "x" = "Missing: {.val {missing_files}}."
    ))
  }
  if (dir.exists(output_dir) && isTRUE(overwrite)) {
    unlink(output_dir, recursive = TRUE)
  }
  dir.create(output_dir, recursive = TRUE)
  utils::unzip(archive, files = required_files, exdir = output_dir)
  invisible(output_dir)
}
