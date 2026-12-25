testthat::test_that("curated grafs_crop_categories includes evidenced Chicory roots", {
  curated <- whep:::.read_grafs_crop_categories()
  testthat::expect_identical(
    names(curated),
    c("Name_biomass", "crop_type", "provenance", "citation")
  )
  testthat::expect_invisible(whep:::.check_grafs_crop_categories(curated))

  chicory <- curated[
    curated[["Name_biomass"]] == "Chicory roots",
    ,
    drop = FALSE
  ]
  testthat::expect_equal(nrow(chicory), 1L)
  testthat::expect_identical(chicory[["crop_type"]], "non_permanent")
  testthat::expect_identical(
    chicory[["provenance"]],
    "ec-fadn-2015-chicory-industrial-crop"
  )
  testthat::expect_match(chicory[["citation"]], "RI/CC 1680 v1\\.3")
  testthat::expect_match(chicory[["citation"]], "10690")
  testthat::expect_match(chicory[["citation"]], "53")
  testthat::expect_match(chicory[["citation"]], "57")
  testthat::expect_match(chicory[["citation"]], "reporting category")
})

testthat::test_that("built pin preserves all 136 legacy entries and exact schema", {
  built <- whep:::.build_grafs_crop_categories()
  testthat::expect_identical(names(built), c("Name_biomass", "crop_type"))
  testthat::expect_equal(nrow(built), 137L)

  counts <- dplyr::count(built, .data$crop_type)
  expected_counts <- tibble::tribble(
    ~crop_type,      ~n,
    "horticulture",  31L,
    "non_permanent", 72L,
    "permanent",     34L
  )
  testthat::expect_equal(counts, expected_counts)

  # Removing the single evidenced addition reproduces the exact 136 legacy rows
  # from pin version 20260127T114257Z-afabb with zero edits or remappings.
  legacy_rows <- built[
    built[["Name_biomass"]] != "Chicory roots",
    ,
    drop = FALSE
  ]
  testthat::expect_equal(nrow(legacy_rows), 136L)
  legacy_txt <- paste(
    paste(legacy_rows$Name_biomass, legacy_rows$crop_type, sep = "\t"),
    collapse = "\n"
  )
  tmp_md5 <- withr::local_tempfile()
  writeBin(charToRaw(enc2utf8(legacy_txt)), tmp_md5)
  testthat::expect_identical(
    unname(tools::md5sum(tmp_md5)),
    "3a4a0ce0b71e815145d32d008e54dadf"
  )

  # Retained consumer adapter in R/grafs_plot_df.R is a no-op once the curated
  # pin carries Chicory roots (zero duplicate rows).
  testthat::expect_identical(
    whep:::.complete_grafs_crop_types(built),
    built
  )
})

testthat::test_that("coverage check fails without Chicory roots and passes with it", {
  built <- whep:::.build_grafs_crop_categories()
  legacy_only <- built[
    built[["Name_biomass"]] != "Chicory roots",
    ,
    drop = FALSE
  ]

  n_balance <- tibble::tribble(
    ~LandUse,   ~Name_biomass,    ~Area_ygpit_ha, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
    "Cropland", "Wheat",          100,            10,        2,                0,
    "Cropland", "Chicory roots",  50,             1.5,       0.2,              0,
    "Cropland", "Olive",          0,              0,         0,                0,
    "Dehesa",   "Holm oak",       500,            12,        0,                0
  )
  no_fallow <- tibble::tribble(
    ~Name_biomass,    ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    "Chicory roots",  400,            50,
    "Chicory roots",  15,             0,
    "Wheat",          200,            100
  )

  sources <- list(
    n_balance_ygpit_all = whep:::.positive_crop_parents(
      n_balance,
      value_cols = c(
        "Area_ygpit_ha",
        "Prod_MgN",
        "UsedResidue_MgN",
        "GrazedWeeds_MgN"
      ),
      land_use_col = "LandUse",
      source_name = "n_balance_ygpit_all"
    ),
    crop_area_npp_ygpitr_no_fallow = whep:::.positive_crop_parents(
      no_fallow,
      value_cols = c("Prod_ygpit_Mg", "Area_ygpit_ha"),
      source_name = "crop_area_npp_ygpitr_no_fallow"
    )
  )

  testthat::expect_identical(
    sources$n_balance_ygpit_all,
    c("Chicory roots", "Wheat")
  )
  testthat::expect_identical(
    sources$crop_area_npp_ygpitr_no_fallow,
    c("Chicory roots", "Wheat")
  )

  # Pre-fix table fails coverage and reports both sources missing Chicory roots.
  cnd <- testthat::expect_error(
    whep:::.check_grafs_crop_coverage(legacy_only, sources),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_equal(nrow(cnd$missing), 2L)
  testthat::expect_identical(
    unique(cnd$missing[["Name_biomass"]]),
    "Chicory roots"
  )

  # Curated 137-row table passes both coverage and non-remapping checks.
  summary_tbl <- whep:::.check_grafs_crop_coverage(
    built,
    sources,
    legacy_pin = legacy_only
  )
  testthat::expect_equal(summary_tbl[["n_missing"]], c(0L, 0L))
  testthat::expect_equal(summary_tbl[["n_covered"]], c(2L, 2L))
})

testthat::test_that("curated table validator rejects schema, value and citation errors", {
  valid <- tibble::tribble(
    ~Name_biomass,    ~crop_type,      ~provenance,                            ~citation,
    "Olive",          "permanent",     "legacy_pin_20260127T114257Z-afabb",    NA_character_,
    "Chicory roots",  "non_permanent", "ec-fadn-2015-chicory-industrial-crop", "FADN RI/CC 1680 v1.3"
  )
  testthat::expect_invisible(whep:::.check_grafs_crop_categories(valid))

  # Missing file and bad CSV header
  testthat::expect_error(
    whep:::.read_grafs_crop_categories(file.path(
      tempdir(),
      "missing_file.csv"
    )),
    class = "whep_grafs_crop_categories_invalid"
  )
  bad_csv <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(
    tibble::tibble(Name_biomass = "Olive", crop_type = "permanent"),
    bad_csv
  )
  testthat::expect_error(
    whep:::.read_grafs_crop_categories(bad_csv),
    class = "whep_grafs_crop_categories_invalid"
  )

  # Empty table
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(valid[0L, ]),
    class = "whep_grafs_crop_categories_invalid"
  )

  # Missing/blank and untrimmed Name_biomass
  blank_name <- valid
  blank_name$Name_biomass[1L] <- "   "
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(blank_name),
    class = "whep_grafs_crop_categories_invalid"
  )
  untrimmed <- valid
  untrimmed$Name_biomass[1L] <- " Olive"
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(untrimmed),
    class = "whep_grafs_crop_categories_invalid"
  )

  # Multiple duplicates name every repeated crop without cli formatting errors
  dups <- dplyr::bind_rows(valid, valid)
  cnd_dup <- testthat::expect_error(
    whep:::.check_grafs_crop_categories(dups),
    class = "whep_grafs_crop_categories_invalid"
  )
  testthat::expect_match(conditionMessage(cnd_dup), "Olive")
  testthat::expect_match(conditionMessage(cnd_dup), "Chicory roots")

  # No invented unknown-category fallback
  bad_type <- valid
  bad_type$crop_type[2L] <- "unknown"
  cnd_type <- testthat::expect_error(
    whep:::.check_grafs_crop_categories(bad_type),
    class = "whep_grafs_crop_categories_invalid"
  )
  testthat::expect_match(conditionMessage(cnd_type), "unknown")
  testthat::expect_match(conditionMessage(cnd_type), "non_permanent")

  # Blank provenance and non-legacy row without citation
  bad_prov <- valid
  bad_prov$provenance[1L] <- ""
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(bad_prov),
    class = "whep_grafs_crop_categories_invalid"
  )
  missing_cit <- valid
  missing_cit$citation[2L] <- NA_character_
  cnd_cit <- testthat::expect_error(
    whep:::.check_grafs_crop_categories(missing_cit),
    class = "whep_grafs_crop_categories_invalid"
  )
  testthat::expect_match(conditionMessage(cnd_cit), "Chicory roots")
})

testthat::test_that("coverage and legacy checks forbid vacuous inputs and remapping", {
  built <- whep:::.build_grafs_crop_categories()
  legacy_sub <- tibble::tribble(
    ~Name_biomass, ~crop_type,
    "Olive",       "permanent",
    "Wheat",       "non_permanent"
  )

  # Empty / zero-parent sources cannot vacuously pass
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(built, list()),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(built, list(empty = character())),
    class = "whep_grafs_crop_coverage_error"
  )

  # Positive row with NA Name_biomass fails explicitly
  bad_src <- tibble::tibble(Name_biomass = NA_character_, Prod_MgN = 5)
  testthat::expect_error(
    whep:::.positive_crop_parents(bad_src, "Prod_MgN"),
    class = "whep_grafs_crop_coverage_error"
  )

  # Missing column in source fails explicitly
  testthat::expect_error(
    whep:::.positive_crop_parents(
      tibble::tibble(Name_biomass = "Wheat"),
      "Prod_MgN"
    ),
    class = "whep_grafs_crop_coverage_error"
  )

  # Empty legacy pin cannot vacuously pass
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(
      built,
      list(s = "Wheat"),
      legacy_pin = legacy_sub[0L, ]
    ),
    class = "whep_grafs_crop_remap_error"
  )

  # Dropped legacy entry aborts
  dropped_tbl <- built[built[["Name_biomass"]] != "Olive", , drop = FALSE]
  cnd_drop <- testthat::expect_error(
    whep:::.check_grafs_crop_coverage(
      dropped_tbl,
      list(s = "Wheat"),
      legacy_pin = legacy_sub
    ),
    class = "whep_grafs_crop_remap_error"
  )
  testthat::expect_identical(cnd_drop$dropped, "Olive")

  # Remapped explicit legacy entry aborts
  remapped_tbl <- built
  remapped_tbl$crop_type[
    remapped_tbl$Name_biomass == "Olive"
  ] <- "non_permanent"
  cnd_remap <- testthat::expect_error(
    whep:::.check_grafs_crop_coverage(
      remapped_tbl,
      list(s = c("Olive", "Wheat")),
      legacy_pin = legacy_sub
    ),
    class = "whep_grafs_crop_remap_error"
  )
  testthat::expect_identical(cnd_remap$remapped$Name_biomass, "Olive")
})

testthat::test_that("prepare_grafs_crop_categories.R builds validated pin artifacts offline", {
  script <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "prepare_grafs_crop_categories.R"
  )
  testthat::skip_if_not(
    file.exists(script),
    "inst/scripts is not in this build (^inst/scripts$ is .Rbuildignore'd)."
  )

  env <- new.env(parent = globalenv())
  source(script, local = env)

  built <- whep:::.build_grafs_crop_categories()
  legacy_pin <- built[
    built[["Name_biomass"]] != "Chicory roots",
    ,
    drop = FALSE
  ]

  mock_sources <- list(
    n_balance_ygpit_all = tibble::tribble(
      ~LandUse,   ~Name_biomass,   ~Area_ygpit_ha, ~Prod_MgN, ~UsedResidue_MgN, ~GrazedWeeds_MgN,
      "Cropland", "Chicory roots", 10,             1.2,       0.1,              0,
      "Cropland", "Wheat",         100,            5.0,       1.0,              0,
      "Dehesa",   "Holm oak",      500,            10.0,      0,                0
    ),
    npp_ygpit = tibble::tribble(
      ~LandUse,   ~Name_biomass,   ~Area_ygpit_ha, ~Prod_MgN, ~Residue_MgN, ~GrazedWeeds_MgN,
      "Cropland", "Chicory roots", 10,             1.2,       0.8,          0,
      "Cropland", "Fallow",        25,             0,         0,            0.5
    ),
    crop_area_npp_ygpitr_no_fallow = tibble::tribble(
      ~Name_biomass,   ~Prod_ygpit_Mg, ~Area_ygpit_ha,
      "Chicory roots", 200,            10,
      "Wheat",         500,            100
    ),
    processed_prov_fixed = tibble::tribble(
      ~Name_biomass, ~Processed_amount_total, ~ProcessedItem_amount,
      "Wheat",       50,                      40
    )
  )

  out_dir <- withr::local_tempdir()
  res <- env$.prepare_grafs_crop_categories(
    output_dir = out_dir,
    source_tables = mock_sources,
    legacy_pin = legacy_pin
  )

  testthat::expect_true(all(file.exists(res$paths)))
  testthat::expect_equal(nrow(res$data), 137L)
  testthat::expect_equal(res$manifest$legacy_rows_preserved, 136L)
  testthat::expect_equal(
    res$manifest$added_entries$Name_biomass,
    "Chicory roots"
  )
  testthat::expect_true(all(res$coverage$n_missing == 0L))

  pq <- tibble::as_tibble(lapply(
    nanoparquet::read_parquet(res$paths[["parquet"]]),
    identity
  ))
  testthat::expect_identical(pq, built)
})
