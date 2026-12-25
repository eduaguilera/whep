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
