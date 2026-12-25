# Offline unit & regression tests for Spain GRAFS coherence diagnostics (#1621)

test_that("coherent co-products derived from one parent pass coherence check", {
  coherent <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Sevilla",      "Cotton fiber", "Product",         39239,          26300,
    2020L, "Cadiz",        "Cotton fiber", "Product",         11200,           7500,
    2020L, "Cordoba",      "Cotton fiber", "Product",          5766,           3860,
    2020L, "Sevilla",      "Cottonseed",   "Product",         58029,          38890,
    2020L, "Cadiz",        "Cottonseed",   "Product",         16563,          11091,
    2020L, "Cordoba",      "Cottonseed",   "Product",          8527,           5708,
    # Residue rows must be ignored so they do not pollute primary product checks
    2020L, "Cuenca",       "Cotton fiber", "Residue",         99999,          99999
  )

  res <- whep:::.spain_coprod_coherence(coherent)
  expect_equal(nrow(res), 1L)
  expect_false(res$flag_incoherent)
  expect_false(res$missing_coprod)
  expect_lt(res$tvd_prod, 0.001)
  expect_lt(res$tvd_area, 0.001)
  expect_equal(res$top_prov_a, "Sevilla")
  expect_equal(res$top_prov_b, "Sevilla")
  expect_lt(res$ratio_spread, 1.01)
})

test_that("geographic permutation with unchanged national totals is flagged", {
  # Mirrors pinned 2020 cotton totals: national fibre (55,911 t) matches MAPA
  # within 0.5%, but Cuenca carries 73.5% of lint while Sevilla carries seed.
  permuted <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Cuenca",       "Cotton fiber", "Product",         41116.0,        24693,
    2020L, "Barcelona",    "Cotton fiber", "Product",         14709.6,        46998,
    2020L, "Sevilla",      "Cotton fiber", "Product",            85.4,          220,
    2020L, "Sevilla",      "Cottonseed",   "Product",         32939.0,        16999,
    2020L, "Cadiz",        "Cottonseed",   "Product",         10477.0,         5827,
    2020L, "Cordoba",      "Cottonseed",   "Product",          6209.0,         5200
  )

  res <- whep:::.spain_coprod_coherence(permuted)
  expect_true(res$flag_incoherent)
  expect_false(res$missing_coprod)
  expect_gt(res$tvd_prod, 0.95)
  expect_gt(res$tvd_area, 0.95)
  expect_equal(res$top_prov_a, "Cuenca")
  expect_equal(res$top_prov_b, "Sevilla")
  expect_equal(res$prod_a_t, 55911.0)
  expect_equal(res$prod_b_t, 49625.0)
})

test_that("missing co-product coverage fails loudly instead of passing vacuously", {
  # Simulates items_prod_full Name = NA dropping Cottonseed completely
  missing_seed <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Sevilla",      "Cotton fiber", "Product",         40000,          35000,
    2020L, "Cadiz",        "Cotton fiber", "Product",         15000,          15000
  )

  res <- whep:::.spain_coprod_coherence(missing_seed)
  expect_true(res$missing_coprod)
  expect_true(res$flag_incoherent)
  expect_true(is.na(res$tvd_prod))
  expect_equal(res$prod_b_t, 0)
})

test_that("area double-counting flags excess area and missing reference years", {
  crops <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Area_ygpit_ha,
    2019L, "Sevilla",      "Cotton fiber", "Product",         30000,
    2019L, "Sevilla",      "Cottonseed",   "Product",         35000,
    2020L, "Cuenca",       "Cotton fiber", "Product",         71911,
    2020L, "Sevilla",      "Cottonseed",   "Product",         28026,
    2021L, "Sevilla",      "Cotton fiber", "Product",         25000,
    2021L, "Sevilla",      "Cottonseed",   "Product",         30000
  )
  parent_ref <- tibble::tribble(
    ~year, ~parent_area_ha,
    2019L,  62000,
    2020L,  61568
    # 2021 intentionally absent to verify missing-reference flagging
  )

  res <- whep:::.spain_area_double_count(crops, parent_ref, max_ratio = 1.35)
  expect_equal(res$year, c(2019L, 2020L, 2021L))
  expect_equal(res$flag_double_counted, c(FALSE, TRUE, TRUE))
  expect_equal(res$missing_ref, c(FALSE, FALSE, TRUE))
  expect_gt(res$area_ratio[res$year == 2020L], 1.6)
})

test_that("clone fallback scan flags category-cloned crops and ignores distinct ones", {
  # Cotton fiber inherits Crack willow's 99% Cuenca share; Olive stays in Jaen.
  crops <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Area_ygpit_ha,
    2015L, "Cuenca",       "Cotton fiber", "Product",         69300,
    2015L, "Albacete",     "Cotton fiber", "Product",           700,
    2015L, "Cuenca",       "Crack willow", "Product",           703,
    2015L, "Albacete",     "Crack willow", "Product",             7,
    2015L, "Jaen",         "Olive",        "Product",        580000,
    2015L, "Cordoba",      "Olive",        "Product",        350000
  )

  res <- whep:::.spain_clone_fallback_scan(
    crops,
    year_target = 2015L,
    max_tvd = 0.05,
    min_area_ha = 500
  )
  expect_equal(nrow(res), 1L)
  expect_equal(res$crop_a, "Cotton fiber")
  expect_equal(res$crop_b, "Crack willow")
  expect_lt(res$tvd_area, 0.01)
  expect_equal(res$top_prov_a, "Cuenca")
})

test_that("carryover flatline scan flags stale plateaus and ignores varying crops", {
  series <- tibble::tibble(
    Year = rep(2014L:2020L, 2L),
    Province_name = "Sevilla",
    Name_biomass = rep(c("Cottonseed", "Wheat"), each = 7L),
    Product_residue = "Product",
    Prod_ygpit_Mg = c(
      # Stale MissingLab carryover plateau (7 consecutive years)
      49615,
      49619,
      49621,
      49622,
      49623,
      49624,
      49625,
      # Normal inter-annual crop variation
      620000,
      710000,
      580000,
      650000,
      790000,
      540000,
      730000
    )
  )

  res <- whep:::.spain_carryover_flatlines(series, min_run = 5L)
  expect_equal(nrow(res), 1L)
  expect_equal(res$Name_biomass, "Cottonseed")
  expect_equal(res$max_flat_run, 7L)
  expect_equal(res$run_start_year, 2014L)
  expect_equal(res$run_end_year, 2020L)
  expect_true(res$flag_flatline)
})

test_that("pin family parity detects cross-pin divergence and missing rows", {
  crop_df <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Prod_ygpit_Mg,
    2020L, "Sevilla",      "Cotton fiber", "Product",         39239,
    2020L, "Cadiz",        "Cotton fiber", "Product",         11200
  )
  npp_ok <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha, ~Prod_ygpit_Mg, ~Prod_MgN,
    2020L, "Sevilla",      "Cotton fiber",  26300,          39239,          34.9,
    2020L, "Cadiz",        "Cotton fiber",   7500,          11200,          10.0
  )
  nbal_ok <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha, ~Prod_MgN,
    2020L, "Sevilla",      "Cotton fiber",  26300,          34.9,
    2020L, "Cadiz",        "Cotton fiber",   7500,          10.0
  )

  ok <- whep:::.spain_pin_family_parity(crop_df, npp_ok, nbal_ok)
  expect_false(any(ok$flag_mismatch))

  # Stale npp/nbal from an incompatible run (Sevilla still 85.4 t, Cadiz missing)
  npp_stale <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha, ~Prod_ygpit_Mg, ~Prod_MgN,
    2020L, "Sevilla",      "Cotton fiber",    203,             85.4,        0.076
  )
  bad <- whep:::.spain_pin_family_parity(crop_df, npp_stale, nbal_ok)
  expect_true(all(bad$flag_mismatch))
  expect_true(bad$missing_in_npp[bad$Province_name == "Cadiz"])
  expect_gt(bad$diff_prod_t[bad$Province_name == "Sevilla"], 39000)
  expect_gt(bad$diff_prod_n[bad$Province_name == "Sevilla"], 34)
})

test_that("diagnostics validate schemas, arguments, and handle empty inputs", {
  expect_error(
    whep:::.spain_coprod_coherence(tibble::tibble(Year = 2020L)),
    class = "whep_spain_diag_schema"
  )
  expect_error(
    whep:::.spain_coprod_coherence("not_a_df"),
    class = "whep_spain_diag_schema"
  )
  expect_error(
    whep:::.spain_coprod_coherence(
      tibble::tibble(
        Year = integer(),
        Province_name = character(),
        Name_biomass = character(),
        Prod_ygpit_Mg = double(),
        Area_ygpit_ha = double()
      ),
      max_tvd = -0.1
    ),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_area_double_count(
      tibble::tibble(
        Year = integer(),
        Province_name = character(),
        Name_biomass = character(),
        Area_ygpit_ha = double()
      ),
      tibble::tibble(year = integer(), parent_area_ha = double()),
      max_ratio = 0
    ),
    class = "whep_spain_diag_arg"
  )

  empty_crops <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    Prod_ygpit_Mg = double(),
    Area_ygpit_ha = double()
  )
  expect_equal(nrow(whep:::.spain_coprod_coherence(empty_crops)), 0L)
  expect_equal(nrow(whep:::.spain_clone_fallback_scan(empty_crops, 2020L)), 0L)
  expect_equal(nrow(whep:::.spain_carryover_flatlines(empty_crops)), 0L)
})

test_that("coprod coherence supports missing Product_residue, aggregation, multi-year, and symmetry", {
  # No Product_residue column; duplicate rows per (Year, Province, Crop) sum;
  # unsorted years; custom crop_a/crop_b.
  df <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2021L, "Sevilla",      "Fiber",       300,            150,
    2021L, "Sevilla",      "Fiber",       100,             50,
    2021L, "Cadiz",        "Fiber",       100,             50,
    2021L, "Sevilla",      "Seed",        800,            400,
    2021L, "Cadiz",        "Seed",        200,            100,
    2019L, "Sevilla",      "Fiber",       400,            200,
    2019L, "Cadiz",        "Fiber",       100,             50,
    2019L, "Sevilla",      "Seed",        200,            100,
    2019L, "Cadiz",        "Seed",        800,            400
  )

  fwd <- whep:::.spain_coprod_coherence(
    df,
    crop_a = "Fiber",
    crop_b = "Seed"
  )
  rev <- whep:::.spain_coprod_coherence(
    df,
    crop_a = "Seed",
    crop_b = "Fiber"
  )

  expect_identical(fwd$year, c(2019L, 2021L))
  expect_equal(fwd$flag_incoherent, c(TRUE, FALSE))
  # 2019: Fiber shares (0.8, 0.2), Seed shares (0.2, 0.8) -> TVD = 0.6
  expect_equal(fwd$tvd_prod[1L], 0.6, tolerance = 1e-12)
  expect_equal(fwd$tvd_area[1L], 0.6, tolerance = 1e-12)
  expect_equal(fwd$tvd_prod[2L], 0, tolerance = 1e-12)
  expect_equal(fwd$tvd_area[2L], 0, tolerance = 1e-12)
  expect_true(all(fwd$tvd_prod >= 0 & fwd$tvd_prod <= 1))
  expect_true(all(fwd$tvd_area >= 0 & fwd$tvd_area <= 1))

  # Symmetry: swapping crop_a and crop_b preserves TVD, ratio_spread, and flags
  # while inverting min/max production ratios.
  expect_equal(rev$tvd_prod, fwd$tvd_prod, tolerance = 1e-12)
  expect_equal(rev$tvd_area, fwd$tvd_area, tolerance = 1e-12)
  expect_equal(rev$ratio_spread, fwd$ratio_spread, tolerance = 1e-12)
  expect_identical(rev$flag_incoherent, fwd$flag_incoherent)
  expect_equal(rev$min_prod_ratio, 1 / fwd$max_prod_ratio, tolerance = 1e-12)
  expect_equal(rev$max_prod_ratio, 1 / fwd$min_prod_ratio, tolerance = 1e-12)
})

test_that("coprod coherence covers ratio-spread-only, disjoint, area-missing, and zero-total branches", {
  # 1. ratio_spread-only trigger: TVD stays <= 0.05, yet Cadiz ratio (10x) vs
  #    Sevilla ratio (1x) produces spread = 10 > max_ratio_spread = 2.
  spread_only <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Sevilla",      "Cotton fiber", 990,            990,
    2020L, "Cadiz",        "Cotton fiber",  10,             10,
    2020L, "Sevilla",      "Cottonseed",   990,            990,
    2020L, "Cadiz",        "Cottonseed",    40,             10
  )
  r_spread <- whep:::.spain_coprod_coherence(
    spread_only,
    max_tvd = 0.05,
    max_ratio_spread = 2.0
  )
  expect_lte(r_spread$tvd_prod, 0.05)
  expect_lte(r_spread$tvd_area, 0.05)
  expect_equal(r_spread$min_prod_ratio, 1)
  expect_equal(r_spread$max_prod_ratio, 4)
  expect_equal(r_spread$ratio_spread, 4)
  expect_false(r_spread$missing_coprod)
  expect_true(r_spread$flag_incoherent)

  # 2. Disjoint provinces (no overlapping positive province): TVD == 1, ratios NA.
  disjoint <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Sevilla",      "Cotton fiber", 100,            50,
    2020L, "Cadiz",        "Cottonseed",   150,            75
  )
  r_disj <- whep:::.spain_coprod_coherence(disjoint)
  expect_equal(r_disj$tvd_prod, 1)
  expect_equal(r_disj$tvd_area, 1)
  expect_true(is.na(r_disj$min_prod_ratio))
  expect_true(is.na(r_disj$max_prod_ratio))
  expect_true(is.na(r_disj$ratio_spread))
  expect_true(r_disj$flag_incoherent)

  # 3. Area-only missing co-product (both productions > 0, seed area == 0).
  area_miss <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Sevilla",      "Cotton fiber", 100,            50,
    2020L, "Sevilla",      "Cottonseed",   150,             0
  )
  r_am <- whep:::.spain_coprod_coherence(area_miss)
  expect_true(r_am$missing_coprod)
  expect_true(r_am$flag_incoherent)
  expect_equal(r_am$tvd_prod, 0)
  expect_true(is.na(r_am$tvd_area))

  # 4. Both co-products present with all-zero / NA values -> no crash, NA metrics.
  all_zero <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Sevilla",      "Cotton fiber", 0,              NA_real_,
    2020L, "Sevilla",      "Cottonseed",   NA_real_,       0
  )
  r_zero <- whep:::.spain_coprod_coherence(all_zero)
  expect_false(r_zero$missing_coprod)
  expect_false(r_zero$flag_incoherent)
  expect_true(is.na(r_zero$tvd_prod))
  expect_true(is.na(r_zero$tvd_area))
  expect_true(is.na(r_zero$top_prov_a))
  expect_true(is.na(r_zero$top_share_a))

  # 5. Non-matching crops only return typed 0-row schema.
  other_crop <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2020L, "Sevilla",      "Wheat",       500,            200
  )
  r_none <- whep:::.spain_coprod_coherence(other_crop)
  expect_equal(nrow(r_none), 0L)
  expect_identical(
    names(r_none),
    c(
      "year",
      "crop_a",
      "crop_b",
      "prod_a_t",
      "prod_b_t",
      "area_a_ha",
      "area_b_ha",
      "tvd_prod",
      "tvd_area",
      "top_prov_a",
      "top_share_a",
      "top_prov_b",
      "top_share_b",
      "min_prod_ratio",
      "max_prod_ratio",
      "ratio_spread",
      "missing_coprod",
      "flag_incoherent"
    )
  )
})

test_that("area double-count covers empty, zero/neg/NA ref, multi-row ref, and boundary", {
  empty_crops <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    Area_ygpit_ha = double()
  )
  ref_empty <- tibble::tibble(year = integer(), parent_area_ha = double())
  r_empty <- whep:::.spain_area_double_count(empty_crops, ref_empty)
  expect_equal(nrow(r_empty), 0L)
  expect_identical(
    names(r_empty),
    c(
      "year",
      "combined_area_ha",
      "parent_area_ha",
      "area_ratio",
      "n_crops_present",
      "missing_ref",
      "flag_double_counted"
    )
  )

  # Boundary ratio == max_ratio stays FALSE; multi-row ref sums; zero/neg/NA
  # refs trigger missing_ref; n_crops_present ignores zero-area crops.
  crops <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha,
    2018L, "Sevilla",      "Cotton fiber", 135,
    2018L, "Sevilla",      "Cottonseed",     0,
    2019L, "Sevilla",      "Cotton fiber", 100,
    2019L, "Sevilla",      "Cottonseed",   100,
    2020L, "Sevilla",      "Cotton fiber",  50,
    2021L, "Sevilla",      "Cotton fiber",  50,
    2022L, "Sevilla",      "Cotton fiber",  50
  )
  parent_ref <- tibble::tribble(
    ~year, ~parent_area_ha,
    2018L,  60,
    2018L,  40,
    2019L, 100,
    2020L,   0,
    2021L, -10,
    2022L, NA_real_
  )

  res <- whep:::.spain_area_double_count(crops, parent_ref, max_ratio = 1.35)
  expect_identical(res$year, 2018L:2022L)
  expect_equal(res$parent_area_ha, c(100, 100, 0, -10, 0))
  expect_equal(res$n_crops_present, c(1L, 2L, 1L, 1L, 1L))
  expect_equal(res$missing_ref, c(FALSE, FALSE, TRUE, TRUE, TRUE))
  expect_equal(res$flag_double_counted, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(res$area_ratio[1L], 1.35)
  expect_equal(res$area_ratio[2L], 2.0)
  expect_true(all(is.na(res$area_ratio[3L:5L])))

  expect_error(
    whep:::.spain_area_double_count(crops, tibble::tibble(year = 2018L)),
    class = "whep_spain_diag_schema"
  )
  expect_error(
    whep:::.spain_area_double_count(crops, "not_a_df"),
    class = "whep_spain_diag_schema"
  )
})

test_that("clone fallback scan covers single-crop, no-match, sorting, single-province, and zero area", {
  # Fewer than 2 crops meeting min_area_ha returns exact 9-col empty schema.
  one_crop <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha,
    2015L, "Cuenca",       "Cotton fiber", 1000,
    2015L, "Cuenca",       "Crack willow",  100
  )
  r_one <- whep:::.spain_clone_fallback_scan(
    one_crop,
    year_target = 2015L,
    min_area_ha = 500
  )
  expect_equal(nrow(r_one), 0L)
  expect_identical(
    names(r_one),
    c(
      "year",
      "crop_a",
      "crop_b",
      "area_a_ha",
      "area_b_ha",
      "tvd_area",
      "cor_area",
      "top_prov_a",
      "top_share_a"
    )
  )

  # Multiple distinct crops with tvd > max_tvd return 0-row typed tibble.
  distinct_crops <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~Area_ygpit_ha,
    2015L, "Cuenca",       "CropA",       1000,
    2015L, "Jaen",         "CropB",       1000
  )
  expect_equal(
    nrow(whep:::.spain_clone_fallback_scan(
      distinct_crops,
      2015L,
      max_tvd = 0.05
    )),
    0L
  )

  # Single-province degenerate case: tvd_area == 0, cor_area is NA (no warning),
  # and zero-area crop is excluded even when min_area_ha = 0.
  single_prov <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~Area_ygpit_ha,
    2015L, "Cuenca",       "CropA",       1000,
    2015L, "Cuenca",       "CropB",       2000,
    2015L, "Cuenca",       "CropZero",       0
  )
  r_sp <- whep:::.spain_clone_fallback_scan(
    single_prov,
    year_target = 2015L,
    min_area_ha = 0
  )
  expect_equal(nrow(r_sp), 1L)
  expect_equal(r_sp$tvd_area, 0)
  expect_true(is.na(r_sp$cor_area))
  expect_equal(r_sp$top_share_a, 1)

  # Multiple cloned pairs sort by ascending (tvd_area, crop_a, crop_b).
  multi_clone <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~Area_ygpit_ha,
    2015L, "Cuenca",       "CropA",        900,
    2015L, "Albacete",     "CropA",        100,
    2015L, "Cuenca",       "CropB",        900,
    2015L, "Albacete",     "CropB",        100,
    2015L, "Cuenca",       "CropC",        880,
    2015L, "Albacete",     "CropC",        120
  )
  r_mc <- whep:::.spain_clone_fallback_scan(
    multi_clone,
    year_target = 2015L,
    max_tvd = 0.05,
    min_area_ha = 500
  )
  expect_equal(nrow(r_mc), 3L)
  expect_identical(r_mc$crop_a, c("CropA", "CropA", "CropB"))
  expect_identical(r_mc$crop_b, c("CropB", "CropC", "CropC"))
  expect_equal(r_mc$tvd_area, c(0, 0.02, 0.02), tolerance = 1e-12)
  expect_true(all(r_mc$cor_area > 0.99))

  expect_error(
    whep:::.spain_clone_fallback_scan(multi_clone, 2015L, min_area_ha = -1),
    class = "whep_spain_diag_arg"
  )
})

test_that("carryover flatlines handles year gaps, min_prod_t, single-year, and multi-run sorting", {
  # - GapCrop: 2010-2012 flat (3 yrs), 2013 missing, 2014-2016 flat (3 yrs) ->
  #   must NOT merge into a 6-year flatline under min_run = 4L.
  # - TinyCrop: 6 flat years at 5 t (< min_prod_t = 10) -> ignored.
  # - SingleYear: 1 year -> ignored cleanly.
  # - MultiRun: 2-year flat run (2010-2011) then 5-year flat run (2015-2019) ->
  #   reports longest run (5 yrs, 2015-2019, median = 500).
  # - LongFlat: 6-year flat run split across two provinces -> sorted first.
  df <- dplyr::bind_rows(
    tibble::tibble(
      Year = c(2010L, 2011L, 2012L, 2014L, 2015L, 2016L),
      Province_name = "Sevilla",
      Name_biomass = "GapCrop",
      Prod_ygpit_Mg = rep(200, 6L)
    ),
    tibble::tibble(
      Year = 2010L:2015L,
      Province_name = "Sevilla",
      Name_biomass = "TinyCrop",
      Prod_ygpit_Mg = rep(5, 6L)
    ),
    tibble::tibble(
      Year = 2015L,
      Province_name = "Sevilla",
      Name_biomass = "SingleYear",
      Prod_ygpit_Mg = 1000
    ),
    tibble::tibble(
      Year = c(2010L, 2011L, 2012L, 2015L, 2016L, 2017L, 2018L, 2019L),
      Province_name = "Sevilla",
      Name_biomass = "MultiRun",
      Prod_ygpit_Mg = c(100, 100, 300, 500, 500.1, 500.0, 499.9, 500.0)
    ),
    tibble::tibble(
      Year = rep(2010L:2015L, each = 2L),
      Province_name = rep(c("Sevilla", "Cadiz"), 6L),
      Name_biomass = "LongFlat",
      Prod_ygpit_Mg = rep(c(60, 40), 6L)
    )
  )

  res <- whep:::.spain_carryover_flatlines(
    df,
    min_run = 4L,
    rel_tol = 0.002,
    min_prod_t = 10
  )

  expect_identical(res$Name_biomass, c("LongFlat", "MultiRun"))
  expect_identical(res$max_flat_run, c(6L, 5L))
  expect_identical(res$run_start_year, c(2010L, 2015L))
  expect_identical(res$run_end_year, c(2015L, 2019L))
  expect_equal(res$plateau_prod_t, c(100, 500))
  expect_true(all(res$flag_flatline))

  # High min_run threshold yields 0-row typed tibble.
  none <- whep:::.spain_carryover_flatlines(df, min_run = 10L)
  expect_equal(nrow(none), 0L)
  expect_identical(
    names(none),
    c(
      "Name_biomass",
      "max_flat_run",
      "run_start_year",
      "run_end_year",
      "plateau_prod_t",
      "flag_flatline"
    )
  )

  expect_error(
    whep:::.spain_carryover_flatlines(df, min_run = 0L),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_carryover_flatlines(df, rel_tol = -0.01),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_carryover_flatlines(df, min_prod_t = NA_real_),
    class = "whep_spain_diag_arg"
  )
})

test_that("pin family parity covers empty, all missing directions, tolerances, and pointblank", {
  empty_c <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    Prod_ygpit_Mg = double()
  )
  empty_n <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    Area_ygpit_ha = double(),
    Prod_ygpit_Mg = double(),
    Prod_MgN = double()
  )
  empty_b <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    Area_ygpit_ha = double(),
    Prod_MgN = double()
  )
  r_empty <- whep:::.spain_pin_family_parity(empty_c, empty_n, empty_b)
  expect_equal(nrow(r_empty), 0L)
  expect_identical(
    names(r_empty),
    c(
      "year",
      "Province_name",
      "Name_biomass",
      "crop_prod_t",
      "npp_area_ha",
      "npp_prod_t",
      "npp_prod_n",
      "nbal_area_ha",
      "nbal_prod_n",
      "missing_in_crop",
      "missing_in_npp",
      "missing_in_nbal",
      "diff_prod_t",
      "diff_prod_n",
      "diff_area_ha",
      "flag_mismatch"
    )
  )

  # Five provinces isolate each parity branch:
  # P1 within tolerance, P2 area diff, P3 N diff, P4 absent in crop, P5 absent in nbal.
  crop_df <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Prod_ygpit_Mg,
    2020L, "P1",           "Cotton fiber", "Product",        60,
    2020L, "P1",           "Cotton fiber", "Product",        40,
    2020L, "P1",           "Cotton fiber", "Residue",       999,
    2020L, "P2",           "Cotton fiber", "Product",       100,
    2020L, "P3",           "Cotton fiber", "Product",       100,
    2020L, "P5",           "Cotton fiber", "Product",       100
  )
  npp_df <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha, ~Prod_ygpit_Mg, ~Prod_MgN,
    2020L, "P1",           "Cotton fiber",  50.0,           100.00005,      1.20005,
    2020L, "P2",           "Cotton fiber",  50.0,           100.0,          1.2,
    2020L, "P3",           "Cotton fiber",  50.0,           100.0,          1.2,
    2020L, "P4",           "Cotton fiber",  20.0,            40.0,          0.5,
    2020L, "P5",           "Cotton fiber",  50.0,           100.0,          1.2
  )
  nbal_df <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Area_ygpit_ha, ~Prod_MgN,
    2020L, "P1",           "Cotton fiber",  50.00005,        1.2,
    2020L, "P2",           "Cotton fiber",  55.0,            1.2,
    2020L, "P3",           "Cotton fiber",  50.0,            1.5,
    2020L, "P4",           "Cotton fiber",  20.0,            0.5
  )

  res <- whep:::.spain_pin_family_parity(crop_df, npp_df, nbal_df, tol = 1e-4)
  expect_identical(res$Province_name, c("P1", "P2", "P3", "P4", "P5"))
  expect_identical(res$flag_mismatch, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_identical(res$missing_in_crop, c(FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(res$missing_in_npp, c(FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(res$missing_in_nbal, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(res$diff_area_ha[2L], 5)
  expect_equal(res$diff_prod_n[3L], 0.3, tolerance = 1e-12)

  expect_error(
    whep:::.spain_pin_family_parity(
      crop_df,
      dplyr::select(npp_df, -"Prod_MgN"),
      nbal_df
    ),
    class = "whep_spain_diag_schema"
  )
  expect_error(
    whep:::.spain_pin_family_parity(
      crop_df,
      npp_df,
      dplyr::select(nbal_df, -"Area_ygpit_ha")
    ),
    class = "whep_spain_diag_schema"
  )
  expect_error(
    whep:::.spain_pin_family_parity(crop_df, npp_df, nbal_df, tol = -1e-6),
    class = "whep_spain_diag_arg"
  )

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_gte(res, "diff_prod_t", 0)
  pointblank::expect_col_vals_gte(res, "diff_prod_n", 0)
  pointblank::expect_col_vals_gte(res, "diff_area_ha", 0)
})

test_that("numeric argument validators reject Inf, -Inf, and NaN", {
  expect_error(
    whep:::.spain_check_nonneg_num(Inf, "max_tvd"),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_check_nonneg_num(-Inf, "max_tvd"),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_check_nonneg_num(NaN, "max_tvd"),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_check_pos_num(Inf, "max_ratio"),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_check_pos_num(-Inf, "max_ratio"),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_check_pos_num(NaN, "max_ratio"),
    class = "whep_spain_diag_arg"
  )

  empty_crops <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    Prod_ygpit_Mg = double(),
    Area_ygpit_ha = double()
  )
  expect_error(
    whep:::.spain_coprod_coherence(empty_crops, max_tvd = Inf),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_coprod_coherence(empty_crops, max_ratio_spread = Inf),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_area_double_count(
      empty_crops,
      tibble::tibble(year = integer(), parent_area_ha = double()),
      max_ratio = Inf
    ),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_clone_fallback_scan(empty_crops, 2020L, max_tvd = Inf),
    class = "whep_spain_diag_arg"
  )
  expect_error(
    whep:::.spain_carryover_flatlines(empty_crops, min_run = Inf),
    class = "whep_spain_diag_arg"
  )
})

test_that("NA_character_ Province_name is handled without crash or vector-recycling corruption", {
  na_prov <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2015L, "Cuenca",       "Cotton fiber",  900,            900,
    2015L, "Albacete",     "Cotton fiber",  100,            100,
    2015L, NA_character_,  "Cotton fiber",  500,            500,
    2015L, "Cuenca",       "Cottonseed",    900,            900,
    2015L, "Albacete",     "Cottonseed",    100,            100
  )

  # Clone scan excludes NA Province_name before matrix indexing and normalizes
  # shares cleanly across named provinces (TVD == 0 between identical shares).
  cl <- expect_no_warning(
    whep:::.spain_clone_fallback_scan(
      na_prov,
      year_target = 2015L,
      max_tvd = 0.05,
      min_area_ha = 500
    )
  )
  expect_equal(nrow(cl), 1L)
  expect_equal(cl$tvd_area, 0, tolerance = 1e-12)
  expect_equal(cl$area_a_ha, 1000)
  expect_equal(cl$area_b_ha, 1000)

  # Co-product coherence excludes NA Province_name without recycling warning or
  # length-mismatch corruption in sa - sb.
  cp <- expect_no_warning(whep:::.spain_coprod_coherence(na_prov))
  expect_equal(nrow(cp), 1L)
  expect_equal(cp$prod_a_t, 1000)
  expect_equal(cp$prod_b_t, 1000)
  expect_equal(cp$tvd_prod, 0, tolerance = 1e-12)
  expect_equal(cp$tvd_area, 0, tolerance = 1e-12)
  expect_false(cp$flag_incoherent)

  # All-NA Province_name rows return clean empty/zero results without crashing.
  all_na_prov <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2015L, NA_character_,  "Cotton fiber", 1000,           1000,
    2015L, NA_character_,  "Cottonseed",   1000,           1000
  )
  cl_na <- whep:::.spain_clone_fallback_scan(
    all_na_prov,
    year_target = 2015L,
    min_area_ha = 100
  )
  expect_equal(nrow(cl_na), 0L)
  expect_identical(names(cl_na), names(whep:::.spain_empty_clone_tbl()))

  cp_na <- expect_no_warning(whep:::.spain_coprod_coherence(all_na_prov))
  expect_equal(nrow(cp_na), 1L)
  expect_identical(names(cp_na), names(whep:::.spain_empty_coprod_tbl()))
  expect_equal(cp_na$prod_a_t, 0)
  expect_true(is.na(cp_na$tvd_prod))
})

test_that("all-NA and mixed-NA Year rows return typed prototypes without crashing", {
  # All-NA Year in coprod coherence returns 18-column typed 0-row prototype.
  all_na_yr <- tibble::tribble(
    ~Year,       ~Province_name, ~Name_biomass,  ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    NA_integer_, "Sevilla",      "Cotton fiber", 100,            50,
    NA_integer_, "Sevilla",      "Cottonseed",   150,            75
  )
  r_na_yr <- whep:::.spain_coprod_coherence(all_na_yr)
  expect_equal(nrow(r_na_yr), 0L)
  expect_identical(names(r_na_yr), names(whep:::.spain_empty_coprod_tbl()))
  expect_identical(ncol(r_na_yr), 18L)

  # Mixed valid + NA_integer_ Year where the NA row matches the previous year's
  # production previously produced NA in rle(is_flat)$values and crashed.
  mix_na_yr <- tibble::tribble(
    ~Year,       ~Province_name, ~Name_biomass, ~Prod_ygpit_Mg,
    2015L,       "Sevilla",      "Wheat",       100,
    2016L,       "Sevilla",      "Wheat",       200,
    NA_integer_, "Sevilla",      "Wheat",       200
  )
  r_mix <- whep:::.spain_carryover_flatlines(mix_na_yr, min_run = 3L)
  expect_equal(nrow(r_mix), 0L)
  expect_identical(names(r_mix), names(whep:::.spain_empty_flatline_tbl()))

  # Genuine flatline still detected even alongside an NA_integer_ Year row.
  mix_flat <- dplyr::bind_rows(
    tibble::tibble(
      Year = 2015L:2019L,
      Province_name = "Sevilla",
      Name_biomass = "Cottonseed",
      Prod_ygpit_Mg = rep(500, 5L)
    ),
    tibble::tibble(
      Year = NA_integer_,
      Province_name = "Sevilla",
      Name_biomass = "Cottonseed",
      Prod_ygpit_Mg = 500
    )
  )
  r_flat <- whep:::.spain_carryover_flatlines(mix_flat, min_run = 5L)
  expect_equal(nrow(r_flat), 1L)
  expect_equal(r_flat$max_flat_run, 5L)
  expect_equal(r_flat$run_start_year, 2015L)
  expect_equal(r_flat$run_end_year, 2019L)

  # All-NA Name_biomass in carryover flatlines returns typed 0-row prototype.
  na_crop <- tibble::tibble(
    Year = 2015L:2016L,
    Province_name = "Sevilla",
    Name_biomass = NA_character_,
    Prod_ygpit_Mg = c(100, 100)
  )
  r_na_crop <- whep:::.spain_carryover_flatlines(na_crop)
  expect_equal(nrow(r_na_crop), 0L)
  expect_identical(names(r_na_crop), names(whep:::.spain_empty_flatline_tbl()))
})

test_that("all Spain GRAFS diagnostic helpers preserve whep_carry_access provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  crop_pub <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass,  ~Product_residue, ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    2015L, "Sevilla",      "Cotton fiber", "Product",        500,            600,
    2015L, "Sevilla",      "Cottonseed",   "Product",        500,            600,
    2016L, "Sevilla",      "Cotton fiber", "Product",        500,            600,
    2017L, "Sevilla",      "Cotton fiber", "Product",        500,            600
  )
  ref_pub <- tibble::tibble(year = 2015L:2017L, parent_area_ha = 1000)
  npp_pub <- tibble::tibble(
    Year = 2015L,
    Province_name = "Sevilla",
    Name_biomass = "Cotton fiber",
    Area_ygpit_ha = 600,
    Prod_ygpit_Mg = 500,
    Prod_MgN = 10
  )
  nbal_pub <- tibble::tibble(
    Year = 2015L,
    Province_name = "Sevilla",
    Name_biomass = "Cotton fiber",
    Area_ygpit_ha = 600,
    Prod_MgN = 10
  )

  # Public inputs stay unmarked.
  expect_equal(
    whep::whep_data_access(whep:::.spain_coprod_coherence(crop_pub)),
    "unknown"
  )
  expect_equal(
    whep::whep_data_access(whep:::.spain_area_double_count(crop_pub, ref_pub)),
    "unknown"
  )
  expect_equal(
    whep::whep_data_access(whep:::.spain_clone_fallback_scan(crop_pub, 2015L)),
    "unknown"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_carryover_flatlines(crop_pub, min_run = 3L)
    ),
    "unknown"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_pin_family_parity(crop_pub, npp_pub, nbal_pub)
    ),
    "unknown"
  )

  # Restricted inputs propagate provenance on non-empty AND empty returns.
  crop_res <- whep::whep_carry_access(crop_pub, tag)
  crop_res_empty <- whep::whep_carry_access(crop_pub[0L, ], tag)
  ref_res <- whep::whep_carry_access(ref_pub, tag)
  nbal_res <- whep::whep_carry_access(nbal_pub, tag)

  expect_equal(
    whep::whep_data_access(whep:::.spain_coprod_coherence(crop_res)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.spain_coprod_coherence(crop_res_empty)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.spain_area_double_count(crop_pub, ref_res)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_area_double_count(crop_res_empty, ref_pub)
    ),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.spain_clone_fallback_scan(crop_res, 2015L)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_clone_fallback_scan(crop_res_empty, 2015L)
    ),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_carryover_flatlines(crop_res, min_run = 3L)
    ),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_carryover_flatlines(crop_res_empty, min_run = 3L)
    ),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_pin_family_parity(crop_pub, npp_pub, nbal_res)
    ),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(
      whep:::.spain_pin_family_parity(
        crop_res_empty,
        npp_pub[0L, ],
        nbal_pub[0L, ]
      )
    ),
    "restricted"
  )
})
