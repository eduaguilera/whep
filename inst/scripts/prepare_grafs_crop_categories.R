# Reproducible curated pin builder for `grafs_crop_categories` (whep#1620).
#
# Builds the 2-column `grafs_crop_categories` pin (`Name_biomass`, `crop_type`)
# for the `nitrogen_spain` board from the versioned curated source table
# `inst/extdata/grafs_crop_categories.csv`, validates full coverage of every
# positive Cropland source parent across the active Spain GRAFS nitrogen inputs,
# and verifies that none of the 136 explicit legacy pin entries are dropped or
# remapped.
#
# Curated addition evidenced in whep#1620:
#   Chicory roots -> non_permanent
#   Source: EC DG AGRI FADN Farm Return Data Definitions 2014 (March 2015,
#   RI/CC 1680 v1.3), Table I printed p. 53 (code 10690 industrial crops
#   includes chicory) and printed p. 57 (industrial plants excluded from
#   permanent crops even when botanically perennial). Agricultural reporting
#   category, not a botanical annual claim.
#   Archive/checker card: `ec-fadn-2015-chicory-industrial-crop`.
#
# This script uploads nothing. To publish a new pin version:
#   1. Run `Rscript inst/scripts/prepare_grafs_crop_categories.R <out_dir>`.
#   2. Pass `<out_dir>/grafs_crop_categories.csv` to
#      `inst/scripts/prepare_upload.R` (or `whep_inputs` upload helper) to
#      publish `grafs_crop_categories` on `nitrogen_spain/_pins.yaml`.
#   3. Update the `grafs_crop_categories` version in
#      `inst/extdata/whep_inputs.csv` and rebuild `data/whep_inputs.rda` with
#      `Rscript data-raw/whep_inputs.R`.
#   4. Keep `.complete_grafs_crop_types()` in `R/grafs_plot_df.R` until the new
#      pin version is published and registered in `whep_inputs.csv`.

.grafs_source_specs <- function() {
  list(
    n_balance_ygpit_all = list(
      value_cols = c(
        "Area_ygpit_ha",
        "Prod_MgN",
        "UsedResidue_MgN",
        "GrazedWeeds_MgN"
      ),
      land_use_col = "LandUse"
    ),
    npp_ygpit = list(
      value_cols = c(
        "Area_ygpit_ha",
        "Prod_MgN",
        "Residue_MgN",
        "GrazedWeeds_MgN"
      ),
      land_use_col = "LandUse"
    ),
    crop_area_npp_ygpitr_no_fallow = list(
      value_cols = c("Prod_ygpit_Mg", "Area_ygpit_ha"),
      land_use_col = NULL
    ),
    processed_prov_fixed = list(
      value_cols = c("Processed_amount_total", "ProcessedItem_amount"),
      land_use_col = NULL
    )
  )
}

.extract_grafs_source_parents <- function(source_tables = NULL) {
  specs <- .grafs_source_specs()
  if (is.null(source_tables)) {
    source_tables <- purrr::map(
      stats::setNames(names(specs), names(specs)),
      whep::whep_read_file
    )
  }

  missing_sources <- setdiff(names(specs), names(source_tables))
  if (length(missing_sources) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(missing_sources))}Missing source table{?s} for \\
       coverage check: {.val {missing_sources}}.",
      class = "whep_grafs_crop_coverage_error"
    )
  }

  purrr::imap(specs, function(spec, nm) {
    whep:::.positive_crop_parents(
      source_tables[[nm]],
      value_cols = spec$value_cols,
      land_use_col = spec$land_use_col,
      source_name = nm
    )
  })
}

.prepare_grafs_crop_categories <- function(
  output_dir,
  curated_path = whep:::.grafs_crop_categories_path(),
  source_tables = NULL,
  legacy_pin = NULL
) {
  if (!rlang::is_string(output_dir) || !nzchar(trimws(output_dir))) {
    cli::cli_abort("{.arg output_dir} must be a single non-empty path.")
  }
  curated <- whep:::.read_grafs_crop_categories(curated_path) |>
    whep:::.check_grafs_crop_categories()
  pin_tbl <- whep:::.build_grafs_crop_categories(curated_path)

  if (is.null(legacy_pin)) {
    legacy_pin <- whep::whep_read_file("grafs_crop_categories")
  }
  parents <- .extract_grafs_source_parents(source_tables)
  coverage <- whep:::.check_grafs_crop_coverage(
    pin_tbl,
    sources = parents,
    legacy_pin = legacy_pin
  )

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  csv_path <- file.path(output_dir, "grafs_crop_categories.csv")
  pq_path <- file.path(output_dir, "grafs_crop_categories.parquet")
  manifest_path <- file.path(
    output_dir,
    "grafs_crop_categories_manifest.json"
  )

  tmp_csv <- tempfile(
    pattern = ".grafs.",
    tmpdir = output_dir,
    fileext = ".csv"
  )
  tmp_pq <- tempfile(
    pattern = ".grafs.",
    tmpdir = output_dir,
    fileext = ".parquet"
  )
  tmp_json <- tempfile(
    pattern = ".grafs.",
    tmpdir = output_dir,
    fileext = ".json"
  )
  on.exit(
    {
      if (file.exists(tmp_csv)) {
        unlink(tmp_csv)
      }
      if (file.exists(tmp_pq)) {
        unlink(tmp_pq)
      }
      if (file.exists(tmp_json)) unlink(tmp_json)
    },
    add = TRUE
  )

  readr::write_csv(pin_tbl, tmp_csv, na = "")
  nanoparquet::write_parquet(pin_tbl, tmp_pq)
  if (!file.rename(tmp_csv, csv_path) || !file.rename(tmp_pq, pq_path)) {
    cli::cli_abort(
      "Failed to write grafs_crop_categories files in {.path {output_dir}}."
    )
  }

  csv_back <- readr::read_csv(
    csv_path,
    col_types = readr::cols(.default = readr::col_character()),
    na = "",
    progress = FALSE
  )
  csv_back <- tibble::as_tibble(lapply(csv_back, identity))
  pq_back <- tibble::as_tibble(lapply(
    nanoparquet::read_parquet(pq_path),
    identity
  ))
  if (!identical(pin_tbl, csv_back) || !identical(pin_tbl, pq_back)) {
    cli::cli_abort("Prepared grafs_crop_categories readback mismatch.")
  }

  added <- curated[
    !curated[["Name_biomass"]] %in% legacy_pin[["Name_biomass"]],
    ,
    drop = FALSE
  ]
  counts <- dplyr::count(pin_tbl, dplyr::across("crop_type"), name = "n")

  manifest <- list(
    alias = "grafs_crop_categories",
    board = "Model inputs/nitrogen_spain/_pins.yaml",
    issue = "eduaguilera/whep#1620",
    curated_source = basename(curated_path),
    curated_source_md5 = unname(tools::md5sum(curated_path)),
    rows = nrow(pin_tbl),
    legacy_rows_preserved = nrow(legacy_pin),
    counts_by_crop_type = counts,
    added_entries = added,
    source_coverage = coverage,
    outputs = list(
      csv = list(
        file = basename(csv_path),
        bytes = file.size(csv_path),
        md5 = unname(tools::md5sum(csv_path))
      ),
      parquet = list(
        file = basename(pq_path),
        bytes = file.size(pq_path),
        md5 = unname(tools::md5sum(pq_path))
      )
    )
  )
  jsonlite::write_json(
    manifest,
    tmp_json,
    auto_unbox = TRUE,
    pretty = TRUE,
    na = "null"
  )
  if (!file.rename(tmp_json, manifest_path)) {
    cli::cli_abort("Failed to write {.path {manifest_path}}.")
  }

  invisible(list(
    data = pin_tbl,
    coverage = coverage,
    manifest = manifest,
    paths = c(csv = csv_path, parquet = pq_path, manifest = manifest_path)
  ))
}

.grafs_crop_builder_main <- function() {
  if (requireNamespace("here", quietly = TRUE)) {
    devtools::load_all(here::here(), quiet = TRUE)
  }
  args <- commandArgs(trailingOnly = TRUE)
  out_dir <- if (length(args) > 0L && nzchar(trimws(args[[1L]]))) {
    args[[1L]]
  } else {
    tempdir()
  }
  res <- .prepare_grafs_crop_categories(out_dir)

  cli::cli_alert_success(
    "Prepared grafs_crop_categories ({nrow(res$data)} rows) in {.path {out_dir}}."
  )
  cli::cli_alert_info(
    "Validated coverage across {nrow(res$coverage)} active Spain GRAFS sources \\
     (0 missing parents; {res$manifest$legacy_rows_preserved} legacy entries preserved)."
  )
  cli::cli_alert_info(
    "Nothing uploaded. Publish with inst/scripts/prepare_upload.R, then update \\
     inst/extdata/whep_inputs.csv and run Rscript data-raw/whep_inputs.R."
  )
  invisible(res)
}

if (sys.nframe() == 0L) {
  .grafs_crop_builder_main()
}
