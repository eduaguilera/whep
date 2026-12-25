# -----------------------------------------------------------------------
# run_pipeline.R
#
# Full WHEP pipeline: download raw data → prepare inputs + spatialize
# → run LPJmL. Each step can be skipped by setting the corresponding
# flag to FALSE.
#
# Usage:
#   source("inst/scripts/run_pipeline.R")
#
#   # Full run (1851–2023, 24 cores)
#   run_pipeline(
#     l_files_dir  = "/path/to/LPJmL_inputs",
#     model_path   = "/path/to/lpjml",
#     use_cores    = 24
#   )
#
#   # Quick test run (2 years, skip download if data already present)
#   run_pipeline(
#     l_files_dir  = "/path/to/LPJmL_inputs",
#     model_path   = "/path/to/lpjml",
#     year_range   = 2000:2001,
#     run_download = FALSE
#   )
#
#   # Redo only the LPJmL step with a different spinup length
#   run_pipeline(
#     l_files_dir  = "/path/to/LPJmL_inputs",
#     model_path   = "/path/to/lpjml",
#     nspinup      = 500,
#     run_download = FALSE,
#     run_prepare  = FALSE
#   )
# -----------------------------------------------------------------------

.pipeline_script_dir <- function() {
  frames <- sys.frames()
  for (i in rev(seq_along(frames))) {
    ofile <- frames[[i]]$ofile
    if (is.character(ofile) && length(ofile) == 1L && nzchar(ofile)) {
      cand <- dirname(normalizePath(ofile, mustWork = FALSE))
      if (file.exists(file.path(cand, "download_all.R"))) {
        return(cand)
      }
    }
  }
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", cmd_args, value = TRUE)
  if (length(file_arg) > 0L) {
    cand <- dirname(normalizePath(
      sub("^--file=", "", file_arg[[1L]]),
      mustWork = FALSE
    ))
    if (file.exists(file.path(cand, "download_all.R"))) {
      return(cand)
    }
  }
  file.path("inst", "scripts")
}

.pipeline_dir <- .pipeline_script_dir()
source(file.path(.pipeline_dir, "download_all.R"), local = TRUE)
source(file.path(.pipeline_dir, "prepare_spatialize_all.R"), local = TRUE)
source(file.path(.pipeline_dir, "run_lpjml.R"), local = TRUE)

run_pipeline <- function(
  l_files_dir,
  model_path,
  datasets = NULL,
  year_range = 1851:2023,
  target_res = 0.5,
  # CRU TS release to derive the climate forcing from; NULL takes the newest
  # present under <l_files_dir>/CRU. Climate used to be symlinked in from a
  # prepared `climate_dir`; it is now derived like every other input, so that
  # argument is gone (Section 9d of prepare_spatialize_all.R).
  cru_version = NULL,
  sim_path = file.path(model_path, "simulation"),
  export_start = min(year_range),
  export_end = max(year_range),
  dep_start = export_start,
  # N deposition is only exported to 2021 and lags the other WHEP inputs.
  dep_end = 2021,
  simulation_start_year = 1901,
  # See run_lpjml.R for the forcing-ceiling table behind this: 2023 is the
  # last year every *hard* LPJmL input covers.
  simulation_end_year = 2023,
  nspinup = 200,
  use_cores = 24,
  run_download = TRUE,
  run_prepare = TRUE,
  run_lpjml = TRUE
) {
  if (
    missing(l_files_dir) ||
      !rlang::is_string(l_files_dir) ||
      !nzchar(trimws(l_files_dir))
  ) {
    cli::cli_abort(
      "{.arg l_files_dir} must be a single non-empty directory path."
    )
  }
  if (
    !is.numeric(year_range) ||
      length(year_range) == 0L ||
      any(!is.finite(year_range))
  ) {
    cli::cli_abort(
      "{.arg year_range} must be a non-empty finite numeric vector."
    )
  }
  if (
    isTRUE(run_lpjml) &&
      (missing(model_path) ||
        !rlang::is_string(model_path) ||
        !nzchar(trimws(model_path)))
  ) {
    cli::cli_abort(
      "{.arg model_path} must be a single non-empty directory path when {.arg run_lpjml} is TRUE."
    )
  }

  if (run_download) {
    cli::cli_h1("Step 1 / 3 — Download raw data")
    download_all(l_files_dir, datasets)
  }

  if (run_prepare) {
    cli::cli_h1("Step 2 / 3 — Prepare inputs and spatialize")
    prepare_spatialize_all(
      l_files_dir = l_files_dir,
      year_range = year_range,
      target_res = target_res,
      cru_version = cru_version
    )
  }

  if (run_lpjml) {
    cli::cli_h1("Step 3 / 3 — Run LPJmL")
    run_lpjml(
      model_path = model_path,
      l_files_dir = l_files_dir,
      sim_path = sim_path,
      export_start = export_start,
      export_end = export_end,
      dep_start = dep_start,
      dep_end = dep_end,
      simulation_start_year = simulation_start_year,
      simulation_end_year = simulation_end_year,
      nspinup = nspinup,
      use_cores = use_cores
    )
  }

  invisible(NULL)
}

if (sys.nframe() == 0L) {
  stop(
    "Call run_pipeline() with required arguments, e.g.:\n",
    "  run_pipeline(\n",
    "    l_files_dir = \"/data/L_files\",\n",
    "    model_path  = \"/path/to/LPJmL\"\n",
    "  )"
  )
}
