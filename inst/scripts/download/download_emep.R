# -----------------------------------------------------------------------
# download_emep.R
#
# Downloads the yearly EMEP MSC-W model results (EMEP01 rv5.6, 2025
# reporting round, ~78 MB per year) from the Norwegian Meteorological
# Institute THREDDS server into <dest_dir>/EMEP/, the form
# read_emep_deposition() reads. Point WHEP_EMEP_DIR at that directory.
#
# The default years are 1990-2020, the overlap with HaNi that
# correct_n_deposition() works on (EMEP rv5.6 starts in 1990; HaNi spans
# 1850-2020, with 2015-2020 from SSP5-8.5). Files from 2023 onwards belong to
# a different naming round.
#
# Reference:
#   Simpson et al. (2012) doi:10.5194/acp-12-7825-2012
#   Data: https://www.emep.int/mscw/mscw_moddata.html
#
# Licence: Norwegian Licence for Open Government Data (NLOD 2.0) and
#   CC BY 4.0 (https://www.emep.int/mscw/mscw_moddata.html;
#   https://www.met.no/en/free-meteorological-data/Licensing-and-crediting).

download_emep <- function(dest_dir, years = 1990:2020) {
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

  emep_dir <- file.path(dest_dir, "EMEP")
  dir.create(emep_dir, recursive = TRUE, showWarnings = FALSE)
  base_url <- paste0(
    "https://thredds.met.no/thredds/fileServer/data/EMEP/2025_Reporting"
  )
  for (year in years) {
    fname <- sprintf("EMEP01_rv5.6_year.%dmet_%demis_rep2025.nc", year, year)
    .emep_download_one(
      url = paste0(base_url, "/", fname),
      out_path = file.path(emep_dir, fname),
      year = year
    )
  }
  invisible(emep_dir)
}

.emep_download_one <- function(url, out_path, year) {
  if (file.exists(out_path) && file.size(out_path) > 0) {
    cli::cli_alert_info("EMEP {year}: already exists")
    return(invisible(out_path))
  }
  cli::cli_alert("Downloading EMEP {year} (~78 MB)...")
  # Download beside the target and rename, so an interrupted transfer never
  # leaves a truncated file under the name the reader looks for.
  part_path <- paste0(out_path, ".part")
  on.exit(unlink(part_path), add = TRUE)
  status <- utils::download.file(url, part_path, mode = "wb")
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(part_path) ||
      file.size(part_path) <= 0
  ) {
    cli::cli_abort("EMEP {year} download failed (status {.val {status}}).")
  }
  if (!isTRUE(file.rename(part_path, out_path))) {
    cli::cli_abort("Could not move EMEP {year} into {.path {out_path}}.")
  }
  cli::cli_alert_success("EMEP {year}: saved")
  invisible(out_path)
}
