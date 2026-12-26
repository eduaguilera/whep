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

# ---- Mechanical invariant hardening -----------------------------------------

testthat::test_that(".read_grafs_crop_categories rejects dirs, bad paths, malformed CSV", {
  testthat::expect_error(
    testthat::expect_no_warning(
      whep:::.read_grafs_crop_categories(tempdir())
    ),
    class = "whep_grafs_crop_categories_invalid"
  )

  for (bad_path in list(NULL, list(a = 1), NA_character_, "", c("a", "b"))) {
    testthat::expect_error(
      whep:::.read_grafs_crop_categories(bad_path),
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  malformed <- withr::local_tempfile(fileext = ".csv")
  writeLines(
    c(
      "Name_biomass,crop_type,provenance,citation",
      "Olive,permanent,legacy_pin_20260127T114257Z-afabb,,EXTRA"
    ),
    malformed
  )
  testthat::expect_error(
    testthat::expect_no_warning(
      whep:::.read_grafs_crop_categories(malformed)
    ),
    class = "whep_grafs_crop_categories_invalid"
  )

  rest_path <- whep:::.grafs_crop_categories_path()
  attr(rest_path, "whep_access") <- "restricted"
  attr(rest_path, "data_access") <- "restricted"
  read_rest <- whep:::.read_grafs_crop_categories(rest_path)
  testthat::expect_identical(whep::whep_data_access(read_rest), "restricted")
  testthat::expect_s3_class(read_rest, "whep_restricted_tbl")
  built_rest <- whep:::.build_grafs_crop_categories(rest_path)
  testthat::expect_identical(whep::whep_data_access(built_rest), "restricted")
})

testthat::test_that(".check_grafs_crop_categories rejects bad types, dup cols, untrimmed prov", {
  named_list <- list(
    Name_biomass = "Olive",
    crop_type = "permanent",
    provenance = "legacy_pin_20260127T114257Z-afabb",
    citation = NA_character_
  )
  cnd_list <- testthat::expect_error(
    whep:::.check_grafs_crop_categories(named_list),
    class = "whep_grafs_crop_categories_invalid"
  )
  testthat::expect_match(conditionMessage(cnd_list), "data frame")

  dup_col <- data.frame(
    Name_biomass = "Olive",
    crop_type = "permanent",
    crop_type = "bogus",
    provenance = "legacy_pin_20260127T114257Z-afabb",
    citation = NA_character_,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(dup_col),
    class = "whep_grafs_crop_categories_invalid"
  )

  num_name <- tibble::tibble(
    Name_biomass = 1L,
    crop_type = "permanent",
    provenance = "legacy_pin_20260127T114257Z-afabb",
    citation = NA_character_
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(num_name),
    class = "whep_grafs_crop_categories_invalid"
  )

  num_prov <- tibble::tibble(
    Name_biomass = "Olive",
    crop_type = "permanent",
    provenance = 123,
    citation = 456
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(num_prov),
    class = "whep_grafs_crop_categories_invalid"
  )

  pad_prov <- tibble::tibble(
    Name_biomass = "Olive",
    crop_type = "permanent",
    provenance = " custom ",
    citation = "ref"
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_categories(pad_prov),
    class = "whep_grafs_crop_categories_invalid"
  )
})

testthat::test_that(".positive_crop_parents validates numeric/finite/scalar/dup cols and provenance", {
  chr_val <- tibble::tibble(Name_biomass = "Wheat", Prod_MgN = "100")
  testthat::expect_error(
    whep:::.positive_crop_parents(chr_val, "Prod_MgN"),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_error(
    whep:::.positive_crop_parents(chr_val[0L, ], "Prod_MgN"),
    class = "whep_grafs_crop_coverage_error"
  )

  lgl_val <- tibble::tibble(Name_biomass = "Wheat", Prod_MgN = TRUE)
  testthat::expect_error(
    whep:::.positive_crop_parents(lgl_val, "Prod_MgN"),
    class = "whep_grafs_crop_coverage_error"
  )

  for (bad_v in c(Inf, -Inf, NaN)) {
    df_bad <- tibble::tibble(Name_biomass = "Wheat", Prod_MgN = bad_v)
    testthat::expect_error(
      whep:::.positive_crop_parents(df_bad, "Prod_MgN"),
      class = "whep_grafs_crop_coverage_error"
    )
  }

  df_ok <- tibble::tibble(
    LandUse = c("Cropland", "Dehesa"),
    Name_biomass = c("Wheat", "Holm oak"),
    Prod_MgN = c(10, 5)
  )
  testthat::expect_error(
    whep:::.positive_crop_parents(df_ok, NA_character_),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_error(
    whep:::.positive_crop_parents(
      df_ok,
      "Prod_MgN",
      land_use_col = c("LandUse", "LandUse")
    ),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_error(
    whep:::.positive_crop_parents(
      df_ok,
      "Prod_MgN",
      land_use_col = "LandUse",
      cropland_value = c("Cropland", "Dehesa")
    ),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_error(
    whep:::.positive_crop_parents(
      df_ok,
      "Prod_MgN",
      land_use_col = "LandUse",
      cropland_value = NA_character_
    ),
    class = "whep_grafs_crop_coverage_error"
  )

  df_dup <- data.frame(
    Name_biomass = "Wheat",
    Prod_MgN = 0,
    Prod_MgN = 10,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  testthat::expect_error(
    whep:::.positive_crop_parents(df_dup, "Prod_MgN"),
    class = "whep_grafs_crop_coverage_error"
  )

  df_list_nm <- tibble::tibble(Name_biomass = list("Wheat"), Prod_MgN = 5)
  testthat::expect_error(
    whep:::.positive_crop_parents(df_list_nm, "Prod_MgN"),
    class = "whep_grafs_crop_coverage_error"
  )

  df_dt <- data.table::as.data.table(df_ok)
  df_dt_snap <- data.table::copy(df_dt)
  testthat::expect_identical(
    whep:::.positive_crop_parents(df_dt, "Prod_MgN", land_use_col = "LandUse"),
    "Wheat"
  )
  testthat::expect_identical(df_dt, df_dt_snap)

  df_rest <- whep::whep_carry_access(
    dplyr::mutate(df_ok, data_access = "restricted")
  )
  p_rest <- whep:::.positive_crop_parents(
    df_rest,
    "Prod_MgN",
    land_use_col = "LandUse"
  )
  testthat::expect_identical(whep::whep_data_access(p_rest), "restricted")
  cat_pub <- tibble::tibble(Name_biomass = "Wheat", crop_type = "non_permanent")
  sum_rest <- whep:::.check_grafs_crop_coverage(cat_pub, list(s = p_rest))
  testthat::expect_identical(whep::whep_data_access(sum_rest), "restricted")
  testthat::expect_s3_class(sum_rest, "whep_restricted_tbl")
})

testthat::test_that("coverage and legacy checks reject duplicate/invalid tables and carry provenance", {
  leg <- tibble::tibble(Name_biomass = "Olive", crop_type = "permanent")
  dup_cat <- tibble::tribble(
    ~Name_biomass, ~crop_type,
    "Olive",       "permanent",
    "Olive",       "non_permanent"
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(
      dup_cat,
      list(s = "Olive"),
      legacy_pin = leg
    ),
    class = "whep_grafs_crop_categories_invalid"
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_legacy(dup_cat, leg),
    class = "whep_grafs_crop_categories_invalid"
  )

  bad_type_cat <- tibble::tibble(Name_biomass = "Olive", crop_type = "bogus")
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(bad_type_cat, list(s = "Olive")),
    class = "whep_grafs_crop_categories_invalid"
  )

  pad_cat <- tibble::tibble(Name_biomass = " Olive ", crop_type = "permanent")
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(pad_cat, list(s = " Olive ")),
    class = "whep_grafs_crop_categories_invalid"
  )

  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(leg, tibble::tibble(s = "Olive")),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_coverage(
      leg,
      list(s = "Olive", s = "Olive")
    ),
    class = "whep_grafs_crop_coverage_error"
  )

  leg_dup <- tibble::tribble(
    ~Name_biomass, ~crop_type,
    "Olive",       "permanent",
    "Olive",       "permanent"
  )
  testthat::expect_error(
    whep:::.check_grafs_crop_legacy(leg, leg_dup),
    class = "whep_grafs_crop_remap_error"
  )

  cat_rest <- whep::whep_carry_access(
    dplyr::mutate(leg, data_access = "restricted")
  )
  sum_c <- whep:::.check_grafs_crop_coverage(cat_rest, list(s = "Olive"))
  testthat::expect_identical(whep::whep_data_access(sum_c), "restricted")

  leg_rest <- whep::whep_carry_access(
    dplyr::mutate(leg, data_access = "restricted")
  )
  out_l <- whep:::.check_grafs_crop_legacy(leg, leg_rest)
  testthat::expect_identical(whep::whep_data_access(out_l), "restricted")

  cnd_brace <- testthat::expect_error(
    whep:::.check_grafs_crop_coverage(leg, list("{s}" = "{1+1}")),
    class = "whep_grafs_crop_coverage_error"
  )
  testthat::expect_match(conditionMessage(cnd_brace), "\\{1\\+1\\}")
})
