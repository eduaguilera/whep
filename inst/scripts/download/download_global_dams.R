# -----------------------------------------------------------------------
# download_global_dams.R
#
# Fetches GRanD v1.1 shapefiles from the WHEP pins board.
#
# Reference:
#   Lehner, B. et al. (2011) doi:10.1890/100125
#
# Licence: GRanD v1.1 (GWSP Technical Documentation v1.1) is free for
#   non-commercial use only; redistribution requires written permission.
#   Superseded by GDW v1 under CC BY (https://www.globaldamwatch.org/grand/,
#   https://www.globaldamwatch.org/database/).

download_global_dams <- function(dest_dir) {
  if (
    !is.character(dest_dir) ||
      length(dest_dir) != 1L ||
      is.na(dest_dir) ||
      !nzchar(dest_dir)
  ) {
    cli::cli_abort("{.arg dest_dir} must be a single non-empty path.")
  }
  target_dir <- file.path(dest_dir, "GIS", "Global dams")

  if (
    dir.exists(target_dir) &&
      length(list.files(target_dir, pattern = "GRanD_dams.*\\.shp$")) > 0L
  ) {
    cli::cli_alert_info("GRanD: already exists")
    return(invisible(target_dir))
  }

  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)

  cli::cli_alert("Fetching GRanD v1.1 from pins board...")
  extracted <- whep::whep_read_file("global-dams", type = "tar.gz")

  shp_files <- grep("\\.shp$", extracted, value = TRUE)
  if (length(shp_files) == 0L) {
    cli::cli_abort("No {.file .shp} files found in GRanD archive.")
  }

  shp_bases <- unique(tools::file_path_sans_ext(shp_files))
  for (base in shp_bases) {
    prefix <- paste0(basename(base), ".")
    components <- extracted[
      dirname(extracted) == dirname(base) &
        startsWith(basename(extracted), prefix)
    ]
    for (f in components) {
      dst <- file.path(target_dir, basename(f))
      if (!file.exists(dst) || file.size(dst) <= 0) {
        tmp_dst <- paste0(dst, ".tmp")
        ok <- isTRUE(file.copy(f, tmp_dst, overwrite = TRUE)) &&
          file.exists(tmp_dst) &&
          isTRUE(file.rename(tmp_dst, dst))
        if (!ok) {
          unlink(tmp_dst)
          cli::cli_abort(
            "Could not copy GRanD component {.file {basename(f)}} into {.path {dst}}."
          )
        }
      }
    }
  }

  n_shp <- length(list.files(target_dir, pattern = "\\.shp$"))
  cli::cli_alert_success("GRanD: {n_shp} shapefiles")
  invisible(target_dir)
}
