# -----------------------------------------------------------------------
# download_west_manure.R
#
# Fetches West et al. (2014) gridded manure N and P NetCDFs from the
# WHEP pins board and extracts them.
#
# Reference:
#   West, P. C. et al. (2014) doi:10.1126/science.1246067
#
# Licence: unverified for the standalone manure NetCDFs fetched via WHEP pin
#   `manure-west-et-al-2014`. Companion EarthStat nutrient-balance dataset
#   (http://www.earthstat.org/total-nutrient-balance-140-crops/) restricts
#   re-release and commercial use without explicit permission.

download_west_manure <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  target_dir <- file.path(dest_dir, "Manure_Westetal2014")
  n_dir <- file.path(target_dir, "N")
  p_dir <- file.path(target_dir, "P")

  n_n <- if (dir.exists(n_dir)) {
    length(list.files(n_dir, pattern = "\\.nc(\\.gz)?$"))
  } else {
    0L
  }
  n_p <- if (dir.exists(p_dir)) {
    length(list.files(p_dir, pattern = "\\.nc(\\.gz)?$"))
  } else {
    0L
  }
  if (n_n >= 170L && n_p > 0L) {
    cli::cli_alert_info("West manure: already exists ({n_n} N, {n_p} P)")
    return(invisible(target_dir))
  }

  cli::cli_alert("Fetching West manure from pins board...")
  extracted <- whep::whep_read_file("manure-west-et-al-2014", type = "tar.gz")
  manure_root <- .find_manure_root(extracted)
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)

  for (nutrient in c("N", "P")) {
    src_nut <- file.path(manure_root, nutrient)
    dst_nut <- file.path(target_dir, nutrient)
    if (
      dir.exists(src_nut) &&
        (!dir.exists(dst_nut) ||
          length(list.files(dst_nut, pattern = "\\.nc(\\.gz)?$")) == 0L)
    ) {
      .west_copy_dir(src_nut, dst_nut, target_dir, nutrient)
    }
  }

  n_n <- length(list.files(n_dir, pattern = "\\.nc(\\.gz)?$"))
  n_p <- length(list.files(p_dir, pattern = "\\.nc(\\.gz)?$"))
  cli::cli_alert_success("West manure: {n_n} N, {n_p} P NetCDFs")
  invisible(target_dir)
}

.find_manure_root <- function(paths) {
  for (p in paths) {
    candidates <- unique(c(dirname(p), dirname(dirname(p))))
    for (cand in candidates) {
      if (
        dir.exists(file.path(cand, "N")) && dir.exists(file.path(cand, "P"))
      ) {
        return(cand)
      }
    }
  }
  n_matches <- grep("/N(/|$)", paths, value = TRUE)
  if (length(n_matches) > 0L) {
    first <- n_matches[[1L]]
    if (identical(basename(first), "N")) {
      return(dirname(first))
    }
    return(dirname(dirname(first)))
  }
  cli::cli_abort(
    "Could not find {.path N/} and {.path P/} directories in extracted archive."
  )
}

.west_copy_dir <- function(src_nut, dst_nut, target_dir, nutrient) {
  staging <- tempfile(paste0("west_", nutrient, "_"), tmpdir = target_dir)
  dir.create(staging, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  if (!isTRUE(file.copy(src_nut, staging, recursive = TRUE))) {
    cli::cli_abort("Could not copy West manure {.val {nutrient}} directory.")
  }
  staged_nut <- file.path(staging, nutrient)
  if (!dir.exists(staged_nut)) {
    cli::cli_abort("Staged West manure {.val {nutrient}} directory missing.")
  }
  if (dir.exists(dst_nut)) {
    unlink(dst_nut, recursive = TRUE)
  }
  if (!isTRUE(file.rename(staged_nut, dst_nut))) {
    cli::cli_abort("Could not move West manure into {.path {dst_nut}}.")
  }
  invisible(dst_nut)
}
