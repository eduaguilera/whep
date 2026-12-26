# -----------------------------------------------------------------------
# update_country_areas_mirca.R
#
# Re-generates country_areas.parquet with MIRCA2000 irrigation fractions.
# This is a lightweight alternative to re-running the full
# prepare_spatialize_all.R — it only regenerates the country_areas
# output, using the existing MIRCA, LUH2, and FAOSTAT data.
#
# Prerequisites:
#   - mirca_irrigation_country.parquet (from prepare_mirca_inputs.R)
#   - country_grid.parquet (from prepare_spatialize_all.R)
# -----------------------------------------------------------------------

library(dplyr, warn.conflicts = FALSE)

l_files_dir <- Sys.getenv("WHEP_L_FILES_DIR", unset = "")
stopifnot(nzchar(l_files_dir), dir.exists(l_files_dir))
output_dir <- file.path(l_files_dir, "whep", "inputs")
year_range <- 1850L:2022L
target_res <- 0.5

.ucam_extract_helpers <- function(prepare_script) {
  if (!file.exists(prepare_script)) {
    cli::cli_abort(
      "{.file {prepare_script}} not found. Run this script from the package root."
    )
  }
  lines <- readLines(prepare_script, warn = FALSE)
  main_line <- grep("^# ==== Main execution", lines)
  if (length(main_line) == 0L || main_line[1L] <= 1L) {
    cli::cli_abort(
      "Could not find {.val # ==== Main execution} marker in {.file {prepare_script}}."
    )
  }
  lines[seq_len(main_line[1L] - 1L)]
}

.ucam_irrig_stats <- function(country_areas) {
  country_areas |>
    dplyr::summarize(
      n = dplyr::n(),
      pct_irrigated = if (dplyr::n() > 0L) {
        mean(.data$irrigated_area_ha > 0, na.rm = TRUE) * 100
      } else {
        NA_real_
      },
      total_irrig_mha = sum(.data$irrigated_area_ha, na.rm = TRUE) / 1e6,
      total_harvest_mha = sum(.data$harvested_area_ha, na.rm = TRUE) / 1e6,
      global_irrig_pct = dplyr::if_else(
        .data$total_harvest_mha > 0,
        .data$total_irrig_mha / .data$total_harvest_mha * 100,
        NA_real_
      )
    )
}

# Source the prepare functions (but not the main execution block)
# We extract just what we need: prepare_country_areas and its helpers
local({
  lines <- .ucam_extract_helpers("inst/scripts/prepare_spatialize_all.R")
  tmp <- tempfile(fileext = ".R")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(lines, tmp)
  source(tmp, local = globalenv())
})

cli::cli_h1("Updating country_areas with MIRCA2000 irrigation")

# Load existing country_grid
country_grid_path <- file.path(output_dir, "country_grid.parquet")
if (!file.exists(country_grid_path)) {
  cli::cli_abort(
    "{.file {country_grid_path}} not found. Run prepare_spatialize_all.R first."
  )
}
country_grid <- nanoparquet::read_parquet(country_grid_path)
cli::cli_alert_info("country_grid: {nrow(country_grid)} cells")

# Check MIRCA is available
mirca_path <- file.path(output_dir, "mirca_irrigation_country.parquet")
if (!file.exists(mirca_path)) {
  cli::cli_abort(
    "mirca_irrigation_country.parquet not found. Run prepare_mirca_inputs.R first."
  )
}
cli::cli_alert_success("MIRCA irrigation fractions available")

# Re-generate country_areas with MIRCA
country_areas <- prepare_country_areas(
  l_files_dir,
  year_range,
  country_grid,
  target_res
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
out_path <- file.path(output_dir, "country_areas.parquet")
local({
  tmp <- tempfile(
    pattern = ".country_areas_",
    tmpdir = output_dir,
    fileext = ".parquet"
  )
  on.exit(unlink(tmp), add = TRUE)
  nanoparquet::write_parquet(country_areas, tmp)
  if (!file.rename(tmp, out_path)) {
    cli::cli_abort("Failed to move {.file {tmp}} to {.file {out_path}}.")
  }
})

# Quick stats
irrig_stats <- .ucam_irrig_stats(country_areas)

cli::cli_alert_success(
  "country_areas: {irrig_stats$n} rows saved"
)
cli::cli_alert_info(
  "{round(irrig_stats$pct_irrigated, 1)}% of crop-country-year records have irrigation > 0"
)
cli::cli_alert_info(
  "Global irrigation: {round(irrig_stats$total_irrig_mha, 1)} Mha / {round(irrig_stats$total_harvest_mha, 1)} Mha = {round(irrig_stats$global_irrig_pct, 1)}%"
)
