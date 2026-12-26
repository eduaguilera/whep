.spm_valid_config <- function() {
  list(
    geographic_key = "polity",
    level = 0L,
    output_level = 0L,
    area_key = "grid",
    country_grid = "polycell",
    grid_vintage = "year_aware",
    use_type_constraint = TRUE
  )
}

.spm_valid_manifest <- function(method = "luh2") {
  revs <- list(
    production = "rev-prod",
    mapping = "rev-map",
    support = "rev-sup",
    luh2 = "rev-luh2",
    crop_patterns = "rev-pat"
  )
  if (identical(method, "mirca")) {
    revs$mirca <- "rev-mirca"
  }
  files <- as.list(stats::setNames(
    rep("0123456789abcdef0123456789abcdef", 5L),
    unname(whep:::.polity_input_files())
  ))
  list(
    schema_version = 1L,
    geographic_key = "polity",
    territorial_basis = "source_reported",
    method_irrigation = method,
    input_revisions = revs,
    files = files
  )
}

.spm_write_fixture_dir <- function(dir, method = "luh2") {
  whep::prepare_polity_crop_inputs(
    .polity_preparation_data(),
    method = method,
    output_dir = dir
  )
  dir
}

.spm_rewrite_parquet <- function(dir, filename, data) {
  path <- file.path(dir, filename)
  nanoparquet::write_parquet(data, path)
  mpath <- file.path(dir, "polity_input_manifest.json")
  manifest <- jsonlite::read_json(mpath, simplifyVector = FALSE)
  manifest$files[[filename]] <- unname(tools::md5sum(path))
  whep:::.write_polity_run_manifest(manifest, dir)
  manifest
}

.spm_water_inputs <- function() {
  list(
    country_areas = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
      1900L, "AAA-1800-1950", 15L,             50,                 10,
      1901L, "AAA-1800-1950", 15L,             50,                 10
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
      0.25, 0.25, "AAA-1800-1950", 1800L,       1950L,     100,           100,           1
    ),
    gridded_cropland = tibble::tribble(
      ~year, ~lon, ~lat, ~cropland_ha, ~irrigated_ha,
      1900L, 0.25, 0.25, 80,           20,
      1901L, 0.25, 0.25, 80,           0
    )
  )
}

testthat::test_that(".check_polity_run_mode validates every polity constraint and ignores legacy mode", {
  cfg <- .spm_valid_config()
  testthat::expect_no_error(whep:::.check_polity_run_mode(cfg, "landuse"))

  # Non-polity geographic_key exits early without checking polity constraints.
  legacy_cfg <- utils::modifyList(
    cfg,
    list(geographic_key = "area_code", level = 2L)
  )
  testthat::expect_null(
    whep:::.check_polity_run_mode(legacy_cfg, c("landuse", "livestock"))
  )

  # Each single polity invariant violation aborts with whep_polity_run_mode.
  testthat::expect_error(
    whep:::.check_polity_run_mode(cfg, "livestock"),
    class = "whep_polity_run_mode"
  )
  testthat::expect_error(
    whep:::.check_polity_run_mode(cfg, c("landuse", "livestock")),
    class = "whep_polity_run_mode"
  )

  bad_cfgs <- list(
    level = utils::modifyList(cfg, list(level = 1L)),
    output_level = utils::modifyList(cfg, list(output_level = 1L)),
    area_key = utils::modifyList(cfg, list(area_key = "polity")),
    country_grid = utils::modifyList(cfg, list(country_grid = "centroid")),
    grid_vintage = utils::modifyList(cfg, list(grid_vintage = "snapshot_2015"))
  )
  purrr::iwalk(bad_cfgs, function(bad, nm) {
    testthat::expect_error(
      whep:::.check_polity_run_mode(bad, "landuse"),
      class = "whep_polity_run_mode",
      label = nm
    )
  })
})

testthat::test_that(".check_polity_run_dir requires an existing directory in polity mode only", {
  cfg <- .spm_valid_config()
  dir <- withr::local_tempdir()
  regular_file <- file.path(dir, "not_a_dir.txt")
  writeLines("x", regular_file)

  testthat::expect_no_error(whep:::.check_polity_run_dir(cfg, dir))

  testthat::expect_error(
    whep:::.check_polity_run_dir(cfg, NULL),
    class = "whep_polity_run_mode"
  )
  testthat::expect_error(
    whep:::.check_polity_run_dir(cfg, file.path(dir, "missing")),
    class = "whep_polity_run_mode"
  )
  testthat::expect_error(
    whep:::.check_polity_run_dir(cfg, regular_file),
    class = "whep_polity_run_mode"
  )

  # Legacy mode does not require input_dir.
  legacy_cfg <- utils::modifyList(cfg, list(geographic_key = "area_code"))
  testthat::expect_no_error(whep:::.check_polity_run_dir(legacy_cfg, NULL))
})

testthat::test_that(".polity_input_files and .polity_manifest_strings enforce exact contracts", {
  files <- whep:::.polity_input_files()
  testthat::expect_named(
    files,
    c(
      "country_areas",
      "country_grid",
      "crop_patterns",
      "gridded_cropland",
      "type_cropland"
    )
  )
  testthat::expect_true(all(endsWith(files, ".parquet")))

  req <- c("a", "b")
  testthat::expect_true(
    whep:::.polity_manifest_strings(list(a = "ok", b = "ok", extra = 1L), req)
  )
  testthat::expect_false(
    whep:::.polity_manifest_strings(c(a = "ok", b = "ok"), req)
  )
  testthat::expect_false(whep:::.polity_manifest_strings(NULL, req))
  testthat::expect_false(
    whep:::.polity_manifest_strings(list(a = "x", a = "y", b = "z"), req)
  )
  testthat::expect_false(whep:::.polity_manifest_strings(list(a = "ok"), req))
  testthat::expect_false(
    whep:::.polity_manifest_strings(list(a = "ok", b = ""), req)
  )
  testthat::expect_false(
    whep:::.polity_manifest_strings(list(a = "ok", b = "   "), req)
  )
  testthat::expect_false(
    whep:::.polity_manifest_strings(list(a = "ok", b = NA_character_), req)
  )
  testthat::expect_false(
    whep:::.polity_manifest_strings(list(a = "ok", b = c("x", "y")), req)
  )
  testthat::expect_false(
    whep:::.polity_manifest_strings(list(a = "ok", b = 123), req)
  )
})

testthat::test_that(".check_polity_manifest enforces schema, revisions, and exact file set", {
  testthat::expect_no_error(
    whep:::.check_polity_manifest(.spm_valid_manifest("luh2"))
  )
  testthat::expect_no_error(
    whep:::.check_polity_manifest(.spm_valid_manifest("mirca"))
  )

  base <- .spm_valid_manifest("luh2")
  dup_top <- c(base, list(schema_version = 1L))
  extra_file <- base
  extra_file$files$bonus.parquet <- "0123456789abcdef0123456789abcdef"
  missing_file <- base
  missing_file$files <- missing_file$files[-1L]
  mirca_no_rev <- .spm_valid_manifest("mirca")
  mirca_no_rev$input_revisions$mirca <- NULL

  bad_manifests <- list(
    not_a_list = "manifest",
    dup_top_names = dup_top,
    schema_v2 = utils::modifyList(base, list(schema_version = 2L)),
    schema_double = utils::modifyList(base, list(schema_version = 1)),
    wrong_geo = utils::modifyList(base, list(geographic_key = "area_code")),
    wrong_basis = utils::modifyList(
      base,
      list(territorial_basis = "relabelled")
    ),
    wrong_method = utils::modifyList(base, list(method_irrigation = "other")),
    mirca_missing_rev = mirca_no_rev,
    extra_file = extra_file,
    missing_file = missing_file
  )

  purrr::iwalk(bad_manifests, function(m, nm) {
    testthat::expect_error(
      whep:::.check_polity_manifest(m),
      class = "whep_polity_input_manifest",
      label = nm
    )
  })
})

testthat::test_that(".write_polity_run_manifest and .read_polity_input_manifest verify JSON and MD5s", {
  dir <- withr::local_tempdir()
  .spm_write_fixture_dir(dir, method = "luh2")

  # Round-trip valid manifest read.
  manifest <- whep:::.read_polity_input_manifest(dir)
  testthat::expect_identical(manifest$schema_version, 1L)
  testthat::expect_identical(manifest$geographic_key, "polity")

  # Write manifest to a fresh directory with copied files and re-read.
  copy_dir <- withr::local_tempdir()
  fnames <- unname(whep:::.polity_input_files())
  file.copy(file.path(dir, fnames), file.path(copy_dir, fnames))
  whep:::.write_polity_run_manifest(manifest, copy_dir)
  testthat::expect_identical(
    whep:::.read_polity_input_manifest(copy_dir),
    manifest
  )

  # NULL or missing manifest file aborts with whep_polity_input_manifest.
  testthat::expect_error(
    whep:::.read_polity_input_manifest(NULL),
    class = "whep_polity_input_manifest"
  )
  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep:::.read_polity_input_manifest(empty_dir),
    class = "whep_polity_input_manifest"
  )

  # Malformed JSON aborts with whep_polity_input_manifest and a parent error.
  bad_json_dir <- withr::local_tempdir()
  writeLines(
    "{not valid json",
    file.path(bad_json_dir, "polity_input_manifest.json")
  )
  cnd <- testthat::expect_error(
    whep:::.read_polity_input_manifest(bad_json_dir),
    class = "whep_polity_input_manifest"
  )
  testthat::expect_false(is.null(cnd$parent))

  # Directory at a listed file path aborts with whep_polity_input_checksum.
  dir_mask <- file.path(copy_dir, "crop_patterns.parquet")
  unlink(dir_mask)
  dir.create(dir_mask)
  testthat::expect_error(
    whep:::.read_polity_input_manifest(copy_dir),
    class = "whep_polity_input_checksum"
  )

  # Missing listed file aborts with whep_polity_input_checksum.
  unlink(dir_mask, recursive = TRUE)
  testthat::expect_error(
    whep:::.read_polity_input_manifest(copy_dir),
    class = "whep_polity_input_checksum"
  )

  # Tampered file contents abort with whep_polity_input_checksum.
  writeLines("tampered", dir_mask)
  testthat::expect_error(
    whep:::.read_polity_input_manifest(copy_dir),
    class = "whep_polity_input_checksum"
  )
})

testthat::test_that(".attach_polity_input_source joins metadata without duplicating areas or existing cols", {
  out <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~lon, ~lat, ~source,
    1900L, "AAA-1800-1950", 15L,             0.25, 0.25, "existing",
    1900L, "AAA-1800-1950", 15L,             0.75, 0.25, "existing",
    1900L, "BBB-1800-1950", 56L,             1.25, 0.25, "existing"
  )
  targets <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha, ~source,   ~source_area_code, ~method_irrigation,
    1900L, "AAA-1800-1950", 15L,             30,                 10,                 "fixture", "reg_a",           "luh2_proportional"
  )

  attached <- whep:::.attach_polity_input_source(out, targets)
  testthat::expect_identical(nrow(attached), nrow(out))
  testthat::expect_identical(attached$source, rep("existing", 3L))
  testthat::expect_false("harvested_area_ha" %in% names(attached))
  testthat::expect_false("irrigated_area_ha" %in% names(attached))
  testthat::expect_identical(
    attached$source_area_code,
    c("reg_a", "reg_a", NA_character_)
  )
  testthat::expect_identical(
    attached$method_irrigation,
    c("luh2_proportional", "luh2_proportional", NA_character_)
  )

  # Duplicate target keys fail the many-to-one contract.
  dup_targets <- dplyr::bind_rows(targets, targets)
  testthat::expect_error(whep:::.attach_polity_input_source(out, dup_targets))
})

testthat::test_that(".check_polity_target_amounts and .check_polity_target_basis enforce bounds and intervals", {
  good <- tibble::tribble(
    ~year, ~start_year, ~end_year, ~harvested_area_ha, ~irrigated_area_ha, ~method_irrigation,
    1900L, 1900L,       1950L,     0,                  0,                  "luh2_proportional",
    1949L, 1900L,       1950L,     25,                 25,                 "luh2_proportional"
  )
  manifest_luh2 <- .spm_valid_manifest("luh2")
  manifest_mirca <- .spm_valid_manifest("mirca")

  testthat::expect_no_error(whep:::.check_polity_target_amounts(good))
  testthat::expect_no_error(
    whep:::.check_polity_target_basis(good, manifest_luh2)
  )
  testthat::expect_no_error(
    whep:::.check_polity_target_basis(
      dplyr::mutate(good, method_irrigation = "mirca_scaled_luh2"),
      manifest_mirca
    )
  )

  bad_amounts <- list(
    char_col = dplyr::mutate(
      good,
      harvested_area_ha = as.character(.data$harvested_area_ha)
    ),
    neg_harv = dplyr::mutate(good, harvested_area_ha = c(-1, 25)),
    nan_irrig = dplyr::mutate(good, irrigated_area_ha = c(NaN, 25)),
    inf_harv = dplyr::mutate(good, harvested_area_ha = c(Inf, 25)),
    irrig_gt_harv = dplyr::mutate(good, irrigated_area_ha = c(0, 25.1))
  )
  purrr::iwalk(bad_amounts, function(df, nm) {
    testthat::expect_error(
      whep:::.check_polity_target_amounts(df),
      class = "whep_polity_input_schema",
      label = nm
    )
  })

  # Half-open interval [start_year, end_year): year == start_year - 1 and
  # year == end_year must both fail, as must fractional years or wrong method.
  bad_basis <- list(
    missing_start = dplyr::select(good, -"start_year"),
    missing_end = dplyr::select(good, -"end_year"),
    frac_start = dplyr::mutate(good, start_year = c(1899.5, 1900)),
    reversed = dplyr::mutate(good, start_year = c(1950L, 1900L)),
    before_start = dplyr::mutate(good, year = c(1899L, 1949L)),
    at_end = dplyr::mutate(good, year = c(1900L, 1950L)),
    na_method = dplyr::mutate(good, method_irrigation = NA_character_),
    wrong_method = dplyr::mutate(good, method_irrigation = "mirca_scaled_luh2")
  )
  purrr::iwalk(bad_basis, function(df, nm) {
    testthat::expect_error(
      whep:::.check_polity_target_basis(df, manifest_luh2),
      class = "whep_polity_input_schema",
      label = nm
    )
  })
})

testthat::test_that(".check_polity_prepared_water respects year filtering, zero targets, and cell ownership", {
  inputs <- .spm_water_inputs()

  # Year 1900 has positive irrigation capacity, while 1901 has zero capacity.
  testthat::expect_null(
    whep:::.check_polity_prepared_water(inputs, years = 1900L)
  )
  testthat::expect_error(
    whep:::.check_polity_prepared_water(inputs, years = 1901L),
    class = "whep_polity_input_irrigation"
  )
  testthat::expect_error(
    whep:::.check_polity_prepared_water(inputs, years = NULL),
    class = "whep_polity_input_irrigation"
  )

  # Zero irrigated targets pass even when gridded irrigated_ha is zero.
  zero_targets <- inputs
  zero_targets$country_areas$irrigated_area_ha <- 0
  testthat::expect_null(whep:::.check_polity_prepared_water(zero_targets))

  # Filtering to a year absent from gridded_cropland fails the physical cells
  # check (0 rows), while keeping 1900 cells with a positive target only in
  # 1901 hits the empty target_years irrigation-capacity branch.
  missing_yr <- inputs
  missing_yr$gridded_cropland <- dplyr::filter(
    missing_yr$gridded_cropland,
    .data$year == 1900L
  )
  testthat::expect_error(
    whep:::.check_polity_prepared_water(missing_yr, years = 1901L),
    class = "whep_polity_input_measure"
  )
  disjoint_yr <- missing_yr
  disjoint_yr$country_areas <- dplyr::filter(
    inputs$country_areas,
    .data$year == 1901L
  )
  testthat::expect_error(
    whep:::.check_polity_prepared_water(disjoint_yr, years = NULL),
    class = "whep_polity_input_irrigation"
  )

  # Irrigation supplied only on polity A does not satisfy polity B's target.
  wrong_polity <- inputs
  wrong_polity$country_areas <- dplyr::filter(
    inputs$country_areas,
    .data$year == 1900L
  ) |>
    dplyr::mutate(polity_code = "BBB-1800-1950")
  testthat::expect_error(
    whep:::.check_polity_prepared_water(wrong_polity, years = 1900L),
    class = "whep_polity_input_irrigation"
  )
})

testthat::test_that(".load_polity_crop_inputs handles type constraints and rejects schema defects", {
  dir <- withr::local_tempdir()
  .spm_write_fixture_dir(dir, method = "luh2")

  cfg_with <- .spm_valid_config()
  loaded_with <- whep:::.load_polity_crop_inputs(dir, cfg_with)
  testthat::expect_s3_class(loaded_with$type_mapping, "tbl_df")
  testthat::expect_s3_class(loaded_with$type_cropland, "tbl_df")
  testthat::expect_s3_class(loaded_with$cft_mapping, "tbl_df")
  testthat::expect_null(loaded_with$multicropping)
  testthat::expect_null(loaded_with$polity_support)
  testthat::expect_identical(loaded_with$manifest$schema_version, 1L)

  # Disabling use_type_constraint drops type_mapping and type_cropland to NULL.
  cfg_without <- utils::modifyList(cfg_with, list(use_type_constraint = FALSE))
  loaded_without <- whep:::.load_polity_crop_inputs(dir, cfg_without)
  testthat::expect_null(loaded_without$type_mapping)
  testthat::expect_null(loaded_without$type_cropland)

  # Legacy area_code column in country_areas or country_grid is forbidden.
  areas <- nanoparquet::read_parquet(file.path(
    dir,
    "polity_country_areas.parquet"
  ))
  grid <- nanoparquet::read_parquet(file.path(
    dir,
    "polity_country_grid.parquet"
  ))

  .spm_rewrite_parquet(
    dir,
    "polity_country_areas.parquet",
    dplyr::mutate(areas, area_code = 1L)
  )
  testthat::expect_error(
    whep:::.load_polity_crop_inputs(dir, cfg_with),
    class = "whep_polity_input_schema"
  )
  .spm_rewrite_parquet(dir, "polity_country_areas.parquet", areas)

  .spm_rewrite_parquet(
    dir,
    "polity_country_grid.parquet",
    dplyr::mutate(grid, area_code = 1L)
  )
  testthat::expect_error(
    whep:::.load_polity_crop_inputs(dir, cfg_with),
    class = "whep_polity_input_schema"
  )
  .spm_rewrite_parquet(dir, "polity_country_grid.parquet", grid)

  # Duplicate (year, polity_code, item_prod_code) rows abort.
  .spm_rewrite_parquet(
    dir,
    "polity_country_areas.parquet",
    dplyr::bind_rows(areas, areas[1L, ])
  )
  testthat::expect_error(
    whep:::.load_polity_crop_inputs(dir, cfg_with),
    class = "whep_polity_input_schema"
  )

  # Non-source_reported territorial_basis aborts.
  .spm_rewrite_parquet(
    dir,
    "polity_country_areas.parquet",
    dplyr::mutate(areas, territorial_basis = "relabelled")
  )
  testthat::expect_error(
    whep:::.load_polity_crop_inputs(dir, cfg_with),
    class = "whep_polity_input_schema"
  )

  # Crop absent from packaged CFT mapping aborts.
  .spm_rewrite_parquet(
    dir,
    "polity_country_areas.parquet",
    dplyr::mutate(areas, item_prod_code = c(999999L, 56L))
  )
  pats <- nanoparquet::read_parquet(file.path(dir, "crop_patterns.parquet"))
  .spm_rewrite_parquet(
    dir,
    "crop_patterns.parquet",
    dplyr::mutate(pats, item_prod_code = c(999999L, 56L))
  )
  testthat::expect_error(
    whep:::.load_polity_crop_inputs(dir, cfg_with),
    class = "whep_polity_input_schema"
  )
  .spm_rewrite_parquet(dir, "crop_patterns.parquet", pats)

  # Ambiguous luh2_type for the same item_prod_code across years aborts.
  ambig_areas <- dplyr::bind_rows(
    areas,
    dplyr::mutate(
      areas[1L, ],
      year = 1901L,
      harvested_area_ha = 0,
      irrigated_area_ha = 0,
      luh2_type = "c4ann"
    )
  )
  .spm_rewrite_parquet(dir, "polity_country_areas.parquet", ambig_areas)
  testthat::expect_error(
    whep:::.load_polity_crop_inputs(dir, cfg_with),
    class = "whep_polity_input_schema"
  )
})

testthat::test_that(".check_polity_run_mode and .check_polity_run_dir reject coerced and non-scalar values", {
  cfg <- .spm_valid_config()
  bad_modes <- list(
    vec_level = utils::modifyList(cfg, list(level = c(0L, 1L))),
    char_level = utils::modifyList(cfg, list(level = "0")),
    lgl_level = utils::modifyList(cfg, list(level = FALSE)),
    vec_out = utils::modifyList(cfg, list(output_level = c(0L, 0L))),
    char_out = utils::modifyList(cfg, list(output_level = "0")),
    lgl_out = utils::modifyList(cfg, list(output_level = FALSE))
  )
  purrr::iwalk(bad_modes, function(bad, nm) {
    testthat::expect_error(
      whep:::.check_polity_run_mode(bad, "landuse"),
      class = "whep_polity_run_mode",
      label = nm
    )
  })

  dir <- withr::local_tempdir()
  purrr::walk(list(character(0), c(dir, dir), 123), function(bad_dir) {
    testthat::expect_error(
      whep:::.check_polity_run_dir(cfg, bad_dir),
      class = "whep_polity_run_mode"
    )
  })
})

testthat::test_that("manifest read, write, and schema checks reject bad paths and containers", {
  dir <- withr::local_tempdir()
  man <- .spm_valid_manifest("luh2")

  purrr::walk(list(character(0), c(dir, dir), 123), function(bad_dir) {
    testthat::expect_error(
      whep:::.read_polity_input_manifest(bad_dir),
      class = "whep_polity_input_manifest"
    )
  })

  # A directory sitting at polity_input_manifest.json aborts before JSON parse.
  dir_manifest <- withr::local_tempdir()
  dir.create(file.path(dir_manifest, "polity_input_manifest.json"))
  cnd <- testthat::expect_error(
    whep:::.read_polity_input_manifest(dir_manifest),
    class = "whep_polity_input_manifest"
  )
  testthat::expect_null(cnd$parent)

  reg_file <- file.path(dir, "not_a_dir.txt")
  writeLines("x", reg_file)
  bad_out_dirs <- list(
    NULL,
    character(0),
    c(dir, dir),
    NA_character_,
    123,
    file.path(dir, "missing"),
    reg_file
  )
  purrr::walk(bad_out_dirs, function(bad_dir) {
    testthat::expect_error(
      whep:::.write_polity_run_manifest(man, bad_dir),
      class = "whep_polity_input_manifest"
    )
  })

  # data.frame and lists with unnamed or NA-named entries are rejected.
  req <- c("a", "b")
  testthat::expect_false(
    whep:::.polity_manifest_strings(data.frame(a = "ok", b = "ok"), req)
  )
  testthat::expect_false(
    whep:::.polity_manifest_strings(list(a = "ok", b = "ok", "stray"), req)
  )
  na_named <- stats::setNames(list("ok", "ok", "x"), c("a", "b", NA_character_))
  testthat::expect_false(whep:::.polity_manifest_strings(na_named, req))

  unnamed_man <- c(man, list("stray"))
  testthat::expect_error(
    whep:::.check_polity_manifest(unnamed_man),
    class = "whep_polity_input_manifest"
  )
})

testthat::test_that(".check_polity_target_amounts and basis handle data.table and missing fields", {
  good <- tibble::tribble(
    ~year, ~start_year, ~end_year, ~harvested_area_ha, ~irrigated_area_ha, ~method_irrigation,
    1900L, 1900L,       1950L,     25,                 10,                 "luh2_proportional"
  )
  man <- .spm_valid_manifest("luh2")

  dt_good <- data.table::as.data.table(good)
  testthat::expect_no_error(whep:::.check_polity_target_amounts(dt_good))
  testthat::expect_no_error(whep:::.check_polity_target_basis(dt_good, man))

  testthat::expect_error(
    whep:::.check_polity_target_amounts(dplyr::select(
      good,
      -"harvested_area_ha"
    )),
    class = "whep_polity_input_schema"
  )
  testthat::expect_error(
    whep:::.check_polity_target_amounts(dplyr::select(
      good,
      -"irrigated_area_ha"
    )),
    class = "whep_polity_input_schema"
  )

  bad_basis_tbl <- list(
    missing_method = dplyr::select(good, -"method_irrigation"),
    missing_year = dplyr::select(good, -"year"),
    na_year = dplyr::mutate(good, year = NA_integer_),
    frac_year = dplyr::mutate(good, year = 1900.5),
    char_year = dplyr::mutate(good, year = "1900"),
    factor_method = dplyr::mutate(
      good,
      method_irrigation = factor(.data$method_irrigation)
    )
  )
  purrr::iwalk(bad_basis_tbl, function(df, nm) {
    testthat::expect_error(
      whep:::.check_polity_target_basis(df, man),
      class = "whep_polity_input_schema",
      label = nm
    )
  })

  bad_manifests <- list(
    unknown = list(method_irrigation = "bogus"),
    null_method = list(method_irrigation = NULL),
    vec_method = list(method_irrigation = c("luh2", "mirca")),
    not_list = "luh2"
  )
  purrr::iwalk(bad_manifests, function(m, nm) {
    testthat::expect_error(
      whep:::.check_polity_target_basis(good, m),
      class = "whep_polity_input_schema",
      label = nm
    )
  })
})

testthat::test_that(".check_native_prepared_tables handles data.table and checks item_prod_code type", {
  prep <- whep::prepare_polity_crop_inputs(
    .polity_preparation_data(),
    method = "luh2"
  )
  dt_inputs <- prep
  dt_inputs$country_areas <- data.table::as.data.table(prep$country_areas)
  dt_inputs$country_grid <- data.table::as.data.table(prep$country_grid)
  dt_inputs$gridded_cropland <- data.table::as.data.table(prep$gridded_cropland)
  dt_inputs$crop_patterns <- data.table::as.data.table(prep$crop_patterns)
  testthat::expect_no_error(
    whep:::.check_native_prepared_tables(dt_inputs, prep$manifest)
  )

  bad_char_item <- prep
  bad_char_item$country_areas <- dplyr::mutate(
    prep$country_areas,
    item_prod_code = as.character(.data$item_prod_code)
  )
  testthat::expect_error(
    whep:::.check_native_prepared_tables(bad_char_item, prep$manifest),
    class = "whep_polity_input_schema"
  )

  bad_na_item <- prep
  bad_na_item$country_areas <- dplyr::mutate(
    prep$country_areas,
    item_prod_code = NA_integer_,
    harvested_area_ha = 0,
    irrigated_area_ha = 0
  )
  testthat::expect_error(
    whep:::.check_native_prepared_tables(bad_na_item, prep$manifest),
    class = "whep_polity_input_schema"
  )

  bad_factor_basis <- prep
  bad_factor_basis$country_areas <- dplyr::mutate(
    prep$country_areas,
    territorial_basis = factor(.data$territorial_basis)
  )
  testthat::expect_error(
    whep:::.check_native_prepared_tables(bad_factor_basis, prep$manifest),
    class = "whep_polity_input_schema"
  )
})

testthat::test_that(".attach_polity_input_source handles grouped/dt inputs, provenance, and NA keys", {
  out <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~lon, ~lat, ~source,
    1900L, "AAA-1800-1950", 15L,             0.25, 0.25, "existing",
    1900L, NA_character_,   15L,             0.75, 0.25, "existing"
  )
  targets <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha, ~source,   ~source_area_code,
    1900L, "AAA-1800-1950", 15L,             30,                 10,                 "fixture", "reg_a",
    1900L, NA_character_,   15L,             10,                 0,                  "fixture", "bad_na"
  )

  # Grouped targets must not re-add excluded columns (source or harvested_area_ha).
  g_src <- dplyr::group_by(targets, .data$source)
  res_g1 <- whep:::.attach_polity_input_source(out, g_src)
  testthat::expect_identical(res_g1$source, c("existing", "existing"))
  testthat::expect_false("source.x" %in% names(res_g1))
  testthat::expect_identical(res_g1$source_area_code, c("reg_a", NA_character_))

  g_harv <- dplyr::group_by(targets, .data$harvested_area_ha)
  res_g2 <- whep:::.attach_polity_input_source(out, g_harv)
  testthat::expect_false("harvested_area_ha" %in% names(res_g2))

  # data.table out returns a clean tibble with no .internal.selfref attribute.
  dt_out <- data.table::as.data.table(out)
  res_dt <- whep:::.attach_polity_input_source(dt_out, targets)
  testthat::expect_s3_class(res_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(res_dt))
  testthat::expect_null(attr(res_dt, ".internal.selfref", exact = TRUE))

  # Restricted provenance on targets without a data_access column propagates.
  marker <- structure(
    tibble::tibble(x = 1L),
    whep_access = "restricted",
    class = c("whep_restricted_tbl", "tbl_df", "tbl", "data.frame")
  )
  r_targets <- whep::whep_carry_access(targets, marker)
  res_r <- whep:::.attach_polity_input_source(out, r_targets)
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")
  testthat::expect_s3_class(res_r, "whep_restricted_tbl")
})

testthat::test_that(".check_polity_prepared_water handles grouped/dt inputs, years validation, and NA keys", {
  inputs <- .spm_water_inputs()
  inputs$country_areas <- dplyr::filter(
    inputs$country_areas,
    .data$year == 1900L
  )
  inputs$gridded_cropland <- dplyr::filter(
    inputs$gridded_cropland,
    .data$year == 1900L
  )

  # Grouped cells and grouped grid (with colliding column) must pass.
  grp_cells <- inputs
  grp_cells$gridded_cropland <- dplyr::group_by(
    inputs$gridded_cropland,
    .data$year
  )
  testthat::expect_null(whep:::.check_polity_prepared_water(grp_cells))

  grp_grid <- inputs
  grp_grid$country_grid <- dplyr::mutate(
    inputs$country_grid,
    irrigated_ha = 999
  ) |>
    dplyr::group_by(.data$irrigated_ha)
  testthat::expect_null(whep:::.check_polity_prepared_water(grp_grid))

  # data.table inputs must pass cleanly.
  dt_inputs <- list(
    country_areas = data.table::as.data.table(inputs$country_areas),
    country_grid = data.table::as.data.table(inputs$country_grid),
    gridded_cropland = data.table::as.data.table(inputs$gridded_cropland)
  )
  testthat::expect_null(whep:::.check_polity_prepared_water(dt_inputs))

  # Fractional, NA, empty, or non-numeric years abort with whep_polity_input_year.
  bad_years <- list(1900.5, c(1900L, NA_integer_), integer(0), "1900", Inf)
  purrr::walk(bad_years, function(yrs) {
    testthat::expect_error(
      whep:::.check_polity_prepared_water(inputs, years = yrs),
      class = "whep_polity_input_year"
    )
  })

  # NA polity_code must not match NA polity_code in country_grid.
  na_pol <- inputs
  na_pol$country_areas <- dplyr::mutate(
    inputs$country_areas,
    polity_code = NA_character_
  )
  na_pol$country_grid <- dplyr::mutate(
    inputs$country_grid,
    polity_code = NA_character_
  )
  testthat::expect_error(
    whep:::.check_polity_prepared_water(na_pol),
    class = "whep_polity_input_irrigation"
  )
})
