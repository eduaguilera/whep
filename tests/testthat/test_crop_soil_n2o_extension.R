.soil_n2o_fixture <- function() {
  fertilizer <- tibble::tribble(
    ~Element, ~Item, ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2010, 10, 100000,
    "Agricultural Use", "Nutrient phosphate P2O5 (total)", 2010, 10, 5000
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 2511L, "ha", 7000,
    2010L, "AUS-1901-2025", 2513L, "ha", 3000,
    2010L, "AUS-1901-2025", 3000L, "ha", 9999,
    2010L, "AUS-1901-2025", 2511L, "tonnes", 42
  )
  # empty residues + manure by default, so the synthetic split is isolated
  primary_residues <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = numeric(),
    value_dm = numeric()
  )
  manure <- tibble::tibble(
    Item = character(),
    Element = character(),
    Year = integer(),
    `Area Code` = integer(),
    Value = numeric()
  )
  list(
    fertilizer = fertilizer,
    primary_prod = primary_prod,
    primary_residues = primary_residues,
    manure = manure
  )
}

testthat::test_that("crop/soil N2O example has expected structure", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_crop_soil_n2o_extension(example = TRUE)

  pointblank::expect_col_exists(
    result,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_soil_n2o",
      "method_synthetic"
    )
  )
  pointblank::expect_col_vals_gt(result, "impact_u", 0)
})

testthat::test_that("synthetic N is split across crops by harvested area", {
  # Coello is the default crop split; this test pins the old uniform
  # behaviour, which is now the explicitly-selected "area_share" method
  # (REGRESSION requirement (c): area_share reproduces the harvested-area
  # split). The area_code here exists in whep::coello_synthetic_n, so the
  # default would rate-weight; forcing area_share isolates the 0.7 split.
  f <- .soil_n2o_fixture()
  f$synthetic_method <- "area_share"
  result <- whep::build_crop_soil_n2o_extension(
    data = f
  )

  testthat::expect_setequal(result$item_cbs_code, c(2511L, 2513L))
  testthat::expect_true(all(result$method_soil_n2o == "IPCC_2019_Tier1_AR6"))
  testthat::expect_true(all(result$method_synthetic == "area_share"))

  # synthetic factor: (EF1 + FracGASF*EF4 + FracLEACH*EF5) * 44/28 * 1000 * GWP
  per_t_n <- (0.010 + 0.11 * 0.010 + 0.24 * 0.011) * (44 / 28) * 1000 * 273
  testthat::expect_equal(sum(result$impact_u), 100000 * per_t_n)
  wheat <- result$impact_u[result$item_cbs_code == 2511L]
  barley <- result$impact_u[result$item_cbs_code == 2513L]
  testthat::expect_equal(wheat / (wheat + barley), 0.7)
})

testthat::test_that("soil-N2O synthetic split follows Coello rates", {
  primary_prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 2511L, "ha", 100, # wheat
    2010L, "AUS-1901-2025", 2514L, "ha", 100 # maize
  )
  fertilizer <- tibble::tribble(
    ~Element, ~Item, ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2010L, 10L, 1000
  )
  coello <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~kg_n_ha,
    2010L, "AUS-1901-2025", 2511L, 150,
    2010L, "AUS-1901-2025", 2514L, 50
  )
  res <- whep::build_crop_soil_n2o_extension(
    data = list(
      primary_prod = primary_prod,
      fertilizer = fertilizer,
      coello_rates = coello,
      synthetic_method = "coello",
      manure = tibble::tibble(
        Item = character(),
        Element = character(),
        Year = integer(),
        `Area Code` = integer(),
        Value = double()
      ),
      primary_residues = tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code_crop = integer(),
        value = double(),
        value_dm = double()
      )
    )
  )
  wheat <- res$impact_u[res$item_cbs_code == 2511L]
  maize <- res$impact_u[res$item_cbs_code == 2514L]
  testthat::expect_gt(wheat, maize) # Coello wheat rate 3x maize
  testthat::expect_equal(wheat / (wheat + maize), 0.75, tolerance = 1e-8)
})

testthat::test_that("residue N adds via the leaching-only factor", {
  f <- .soil_n2o_fixture()
  f$fertilizer$Value <- 0 # isolate the residue contribution
  # 1000 t of fresh straw at wheat's residue dry-matter content of 0.866.
  f$primary_residues <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
    ~value_dm,
    2010L, "AUS-1901-2025", 2511L, 2105L, 1000, 866
  )
  result <- whep::build_crop_soil_n2o_extension(
    residue_removed_frac = 0.45,
    data = f
  )

  # residue factor excludes volatilisation (Eq 11.9): EF1 + FracLEACH*EF5
  # N_AG is per kg of residue DRY matter (IPCC 2019 Table 11.1a), so it
  # multiplies `value_dm`, not the fresh `value` (whep#1215).
  n_t <- 866 * 0.006 * (1 - 0.45) # residue DM * N_AG(wheat) * (1 - removed)
  expected <- n_t * (0.010 + 0.24 * 0.011) * (44 / 28) * 1000 * 273
  testthat::expect_equal(
    result$impact_u[result$item_cbs_code == 2511L],
    expected
  )
})

testthat::test_that("residue N refuses residues with no dry-matter column", {
  # The fresh `value` used to be read as dry matter, overstating residue N by
  # the inverse of the residue's dry-matter content -- 7.6x for tomato haulm.
  # A table without `value_dm` must not fall back to that silently.
  f <- .soil_n2o_fixture()
  f$primary_residues <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
    2010L, "AUS-1901-2025", 2511L, 2105L, 1000
  )
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(data = f),
    class = "whep_residue_no_dry_matter"
  )
})

testthat::test_that("applied manure adds via the FracGASM volatilisation factor", {
  f <- .soil_n2o_fixture()
  f$fertilizer$Value <- 0 # isolate the manure contribution
  f$manure <- tibble::tribble(
    ~Item, ~Element, ~Year, ~`Area Code`, ~Value,
    "All Animals", "Manure applied to soils (N content)", 2010, 10, 1e7
  )
  result <- whep::build_crop_soil_n2o_extension(data = f)

  # FAOSTAT value is kg N -> /1000 = tonnes N, split 70/30 by area
  # manure factor: EF1 + FracGASM*EF4 + FracLEACH*EF5
  per_t_n <- (0.010 + 0.21 * 0.010 + 0.24 * 0.011) * (44 / 28) * 1000 * 273
  testthat::expect_equal(sum(result$impact_u), (1e7 / 1000) * per_t_n)
  wheat <- result$impact_u[result$item_cbs_code == 2511L]
  testthat::expect_equal(wheat / sum(result$impact_u), 0.7)
})

testthat::test_that("grazing deposition is left to the livestock chain", {
  # F_PRP is priced by build_livestock_ghg_extension() (EF3PRP, FracGASM,
  # FracLEACH-(H)) and the two extensions are summed in the GHG footprint, so
  # pasture manure here would count it twice (whep#1524).
  f <- .soil_n2o_fixture()
  f$manure <- tibble::tribble(
    ~Item, ~Element, ~Year, ~`Area Code`, ~Value,
    "All Animals", "Manure applied to soils (N content)", 2010, 10, 1e7
  )
  applied_only <- whep::build_crop_soil_n2o_extension(data = f)
  f$manure <- dplyr::bind_rows(
    f$manure,
    tibble::tribble(
      ~Item, ~Element, ~Year, ~`Area Code`, ~Value,
      "All Animals", "Manure left on pasture (N content)", 2010, 10, 5e7,
      "Cattle", "Manure left on pasture (N content)", 2010, 10, 4e7
    )
  )
  with_grazing <- whep::build_crop_soil_n2o_extension(data = f)
  testthat::expect_equal(with_grazing$impact_u, applied_only$impact_u)
})

testthat::test_that("GWP standard rescales soil N2O proportionally", {
  f <- .soil_n2o_fixture()
  ar6 <- whep::build_crop_soil_n2o_extension(gwp = "ar6", data = f)
  ar5 <- whep::build_crop_soil_n2o_extension(gwp = "ar5", data = f)
  testthat::expect_equal(sum(ar5$impact_u) / sum(ar6$impact_u), 265 / 273)
})

# Polity vocabulary of the two country totals (#464) -------------------------

testthat::test_that("country N totals are re-keyed onto the polity vocabulary", {
  # Both pins are read under raw FAOSTAT `Area Code` at Boundary 1 and resolved
  # onto native `polity_code` via `add_polity_code()`. Rollups (5000 "World",
  # 351 "China") carry no polity and are dropped.
  fertilizer <- tibble::tribble(
    ~Element, ~Item, ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 276L, 900,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 277L, 100,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 22L, 3,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 209L, 7,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 10L, 50,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 5000L, 1e6,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 351L, 1e5
  )
  synthetic <- whep:::.synthetic_n_polity(fertilizer)

  expected_pol <- c(
    "SDN-2011-2025",
    "SSD-2011-2025",
    "ABW-1800-2025",
    "SWZ-1894-2025",
    "AUS-1901-2025"
  )
  testthat::expect_named(synthetic, c("year", "polity_code", "synthetic_n_t"))
  testthat::expect_setequal(synthetic$polity_code, expected_pol)
  testthat::expect_equal(
    synthetic$synthetic_n_t[match(expected_pol, synthetic$polity_code)],
    c(900, 100, 3, 7, 50)
  )

  manure <- tibble::tribble(
    ~Item, ~Element, ~Year, ~`Area Code`, ~Value,
    "All Animals", "Manure applied to soils (N content)", 2015L, 276L, 9000,
    "All Animals", "Manure applied to soils (N content)", 2015L, 277L, 1000,
    "All Animals", "Manure applied to soils (N content)", 2015L, 5000L, 1e9
  )
  applied <- whep:::.manure_applied_n_polity(manure)

  testthat::expect_named(
    applied,
    c("year", "polity_code", "manure_applied_n_t")
  )
  testthat::expect_setequal(
    applied$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_equal(sum(applied$manure_applied_n_t), 10) # kg N -> tonnes N
})

# whep#1034. Both pins have already moved a label in a shipped revision, and
# nothing in this chain could see it: an unmatched filter drops the stream
# through a bind_rows() and a sum(na.rm = TRUE) in .soil_n2o_co2e().

testthat::test_that("a renamed emissions Element is refused, not dropped", {
  manure <- tibble::tribble(
    ~Item, ~Element, ~Year, ~`Area Code`, ~Value,
    "All Animals", "Manure applied to soils", 2015L, 276L, 9000
  )
  condition <- tryCatch(
    whep:::.manure_applied_n_polity(manure),
    whep_absent_label = function(e) e
  )
  testthat::expect_identical(
    condition$absent,
    "Manure applied to soils (N content)"
  )
  testthat::expect_identical(condition$observed, "Manure applied to soils")
})

testthat::test_that("a recased fertiliser Element is refused, not dropped", {
  fertilizer <- tibble::tribble(
    ~Element, ~Item, ~Year, ~`Area Code`, ~Value,
    "Agricultural use", "Nutrient nitrogen N (total)", 2015L, 276L, 900
  )
  condition <- tryCatch(
    whep:::.synthetic_n_polity(fertilizer),
    whep_absent_label = function(e) e
  )
  testthat::expect_identical(condition$absent, "Agricultural Use")
})

testthat::test_that("a deliberately empty stream carries no vocabulary", {
  f <- .soil_n2o_fixture()
  testthat::expect_equal(nrow(f$manure), 0L)
  testthat::expect_no_error(whep::build_crop_soil_n2o_extension(data = f))
})

testthat::test_that("post-split Sudan fertiliser reaches each successor's crops", {
  f <- .soil_n2o_fixture()
  f$primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "SDN-2011-2025", 2511L,          "ha",  6000,
    2015L, "SDN-2011-2025", 2513L,          "ha",  4000,
    2015L, "SSD-2011-2025", 2511L,          "ha",  1000
  )
  f$fertilizer <- tibble::tribble(
    ~Element,           ~Item,                         ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 276L,         900,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 277L,         100,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 5000L,        1e6
  )
  f$synthetic_method <- "area_share"
  result <- whep::build_crop_soil_n2o_extension(data = f)

  testthat::expect_setequal(
    result$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_false("area_code" %in% names(result))
  testthat::expect_setequal(result$item_cbs_code, c(2511L, 2513L))
  per_t_n <- (0.010 + 0.11 * 0.010 + 0.24 * 0.011) * (44 / 28) * 1000 * 273
  testthat::expect_equal(sum(result$impact_u), 1000 * per_t_n)
  sudan <- result[result$polity_code == "SDN-2011-2025", ]
  testthat::expect_equal(
    sudan$impact_u[sudan$item_cbs_code == 2511L] / sum(sudan$impact_u),
    0.6
  )
})

testthat::test_that("residue_removed_frac is validated", {
  f <- .soil_n2o_fixture()
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(residue_removed_frac = 1, data = f),
    "residue_removed_frac"
  )
})

# whep#716: promoted Rest-of-World members resolve to their own native polities
# rather than folding into ROW-1850-2025.
testthat::test_that(".synthetic_n_polity resolves promoted RoW members to native polities", {
  expected <- .promoted_row_members()
  fertilizer <- tibble::tibble(
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Year = 2010L,
    `Area Code` = expected$area_code,
    Value = 1
  )

  bridged <- whep:::.synthetic_n_polity(fertilizer)

  testthat::expect_equal(nrow(bridged), nrow(expected))
  testthat::expect_false("ROW-1850-2025" %in% bridged$polity_code)
  testthat::expect_true("SYR-1967-2025" %in% bridged$polity_code)
})

# FAOSTAT reporting sources (#1098) --------------------------------------------

.manure_two_source_fixture <- function() {
  tibble::tribble(
    ~`Area Code`, ~Year, ~Item,         ~Element,                                 ~Source,      ~Value,
    10L,          2020L, "All Animals", "Manure applied to soils (N content)",    "FAO TIER 1", 1000000,
    10L,          2020L, "All Animals", "Manure applied to soils (N content)",    "UNFCCC",      900000,
    20L,          2020L, "All Animals", "Manure applied to soils (N content)",    "FAO TIER 1", 2000000
  )
}

testthat::test_that("only FAO TIER 1 manure N is kept when both sources ship", {
  # The restored pin (#1098) carries a `Source` column the previous one lacked,
  # and FAOSTAT reports the same country-year under both systems wherever a
  # country submits an inventory. Summing them counts the same manure twice.
  result <- whep:::.manure_applied_n_polity(.manure_two_source_fixture())

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_equal(
    sort(result$manure_applied_n_t),
    c(1000, 2000)
  )
})

testthat::test_that("a pin with no Source column is read unchanged", {
  # Backwards compatibility with the pre-#1098 pin, which had one row per
  # area-year and no column to filter on.
  no_source <- .manure_two_source_fixture() |>
    dplyr::filter(.data$Source == "FAO TIER 1") |>
    dplyr::select(-"Source")

  result <- whep:::.manure_applied_n_polity(no_source)

  testthat::expect_equal(nrow(result), 2L)
})

testthat::test_that("a duplicated area-year aborts rather than summing", {
  # The assertion that does not depend on today's source vocabulary: a third
  # source, or a renamed one, must not silently re-open the double count.
  third_source <- .manure_two_source_fixture() |>
    dplyr::mutate(Source = "FAO TIER 1")

  testthat::expect_error(
    whep:::.manure_applied_n_polity(third_source),
    "more than once"
  )
})

testthat::test_that("residue N stamps which N content source each row used", {
  # Wheat (2511) is in IPCC Table 11.1a; 2601 is not, so it takes the generic
  # 0.008. Both used to be indistinguishable in the output (whep#1034).
  f <- .soil_n2o_fixture()
  f$fertilizer$Value <- 0
  f$primary_residues <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
    ~value_dm,
    2010L, "AUS-1901-2025", 2511L, 2105L, 1000, 866,
    2010L, "AUS-1901-2025", 2601L, 2105L, 1000, 500
  )
  result <- whep::build_crop_soil_n2o_extension(data = f)

  testthat::expect_equal(
    result$method_residue_n[result$item_cbs_code == 2511L],
    "ipcc_2019_table_11_1a"
  )
  testthat::expect_equal(
    result$method_residue_n[result$item_cbs_code == 2601L],
    "generic_default_0.008"
  )
})

testthat::test_that("build_crop_soil_n2o_extension supports polity_code without area_code", {
  # Area 10 = AUS-1901-2025. Polity-native fertilizer/manure inputs must match
  # Boundary-1 FAOSTAT Area Code inputs exactly with no area_code column.
  f <- .soil_n2o_fixture()
  ext_fao <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = f
  )

  f_pol <- list(
    primary_prod = f$primary_prod,
    fertilizer = f$fertilizer |>
      dplyr::mutate(polity_code = "AUS-1901-2025") |>
      dplyr::select(-"Area Code"),
    manure = f$manure |>
      dplyr::mutate(polity_code = "AUS-1901-2025") |>
      dplyr::select(-"Area Code"),
    primary_residues = f$primary_residues
  )
  ext_pol <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = f_pol
  )

  testthat::expect_false("area_code" %in% names(ext_fao))
  testthat::expect_false("area_code" %in% names(ext_pol))
  testthat::expect_true("polity_code" %in% names(ext_pol))
  testthat::expect_equal(
    dplyr::arrange(ext_pol, .data$item_cbs_code)$impact_u,
    dplyr::arrange(ext_fao, .data$item_cbs_code)$impact_u,
    tolerance = 1e-6
  )
})

testthat::test_that("build_crop_soil_n2o_extension runs polity_code-only across all streams with exact parity", {
  # Multi-polity (SDN-2011-2025, SSD-2011-2025) exercising Coello synthetic
  # rates, applied manure (with UNFCCC duplicate filtered), and crop residues
  # (IPCC Table 11.1a + generic default) with zero area_code column.
  code_map <- c("276" = "SDN-2011-2025", "277" = "SSD-2011-2025")
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "SDN-2011-2025", 2511L,          "ha",  6000,
    2015L, "SDN-2011-2025", 2514L,          "ha",  4000,
    2015L, "SSD-2011-2025", 2511L,          "ha",  2000
  )
  coello_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~kg_n_ha,
    2015L, 276L,       2511L,          120,
    2015L, 276L,       2514L,          40,
    2015L, 277L,       2511L,          60
  )
  fert_fao <- tibble::tribble(
    ~Element,           ~Item,                         ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 276L,         900,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 277L,         100
  )
  manure_fao <- tibble::tribble(
    ~Item,         ~Element,                              ~Year, ~`Area Code`, ~Source,      ~Value,
    "All Animals", "Manure applied to soils (N content)", 2015L, 276L,         "FAO TIER 1", 500000,
    "All Animals", "Manure applied to soils (N content)", 2015L, 276L,         "UNFCCC",     450000,
    "All Animals", "Manure applied to soils (N content)", 2015L, 277L,         "FAO TIER 1", 100000
  )
  res_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2015L, "SDN-2011-2025", 2511L,               2105L,                  1000,   866,
    2015L, "SSD-2011-2025", 2601L,               2105L,                  500,    400
  )

  to_pol <- function(df, col = "area_code") {
    df |>
      dplyr::mutate(
        polity_code = unname(code_map[as.character(.data[[col]])])
      ) |>
      dplyr::select(-dplyr::all_of(col))
  }

  ext_fao <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "coello",
    data = list(
      primary_prod = primary_prod,
      fertilizer = fert_fao,
      manure = manure_fao,
      primary_residues = res_pol,
      coello_rates = coello_area
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  ext_pol <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "coello",
    data = list(
      primary_prod = primary_prod,
      fertilizer = to_pol(fert_fao, "Area Code"),
      manure = to_pol(manure_fao, "Area Code"),
      primary_residues = res_pol,
      coello_rates = to_pol(coello_area)
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  testthat::expect_true("polity_code" %in% names(ext_pol))
  testthat::expect_false("area_code" %in% names(ext_pol))
  testthat::expect_false("area_code" %in% names(ext_fao))
  testthat::expect_equal(ext_pol$polity_code, ext_fao$polity_code)
  testthat::expect_equal(ext_pol$item_cbs_code, ext_fao$item_cbs_code)
  testthat::expect_equal(ext_pol$impact_u, ext_fao$impact_u, tolerance = 1e-10)
  testthat::expect_equal(ext_pol$method_synthetic, ext_fao$method_synthetic)
  testthat::expect_equal(ext_pol$method_residue_n, ext_fao$method_residue_n)

  # Missing territorial key aborts cleanly
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(
      data = list(
        primary_prod = dplyr::select(primary_prod, -"polity_code"),
        fertilizer = fert_fao,
        manure = manure_fao,
        primary_residues = res_pol
      )
    ),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that("soil N2O preserves national totals, Coello fallback, empty inputs, and multi-label collapse", {
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "SDN-2011-2025", 2511L,          "ha",  300,
    2015L, "SDN-2011-2025", 2514L,          "ha",  700,
    2015L, "SSD-2011-2025", 2511L,          "ha",  400,
    2015L, "SSD-2011-2025", 2513L,          "ha",  600
  )
  # Partial Coello coverage for SDN (2514 unobserved -> gets SDN mean rate 120)
  # and zero positive rates for SSD -> falls back to area_share.
  coello <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2015L, "SDN-2011-2025", 2511L,          120,
    2015L, "SSD-2011-2025", 2511L,          0
  )
  fert <- tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t,
    2015L, "SDN-2011-2025", 500,
    2015L, "SSD-2011-2025", 200
  )
  empty_manure <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    manure_applied_n_t = numeric()
  )
  empty_res <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_crop = integer(),
    value_dm = numeric()
  )

  out <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "coello",
    data = list(
      primary_prod = primary_prod,
      fertilizer = fert,
      manure = empty_manure,
      primary_residues = empty_res,
      coello_rates = coello
    )
  )
  per_t_n <- (0.010 + 0.11 * 0.010 + 0.24 * 0.011) * (44 / 28) * 1000 * 273
  testthat::expect_equal(
    sum(out$impact_u[out$polity_code == "SDN-2011-2025"]),
    500 * per_t_n,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(out$impact_u[out$polity_code == "SSD-2011-2025"]),
    200 * per_t_n,
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    out$method_synthetic[out$polity_code == "SDN-2011-2025"] == "coello"
  ))
  testthat::expect_true(all(
    out$method_synthetic[out$polity_code == "SSD-2011-2025"] == "area_share"
  ))

  # Multi-label collapse in .soil_n2o_co2e() joins sorted distinct labels.
  dup_synth <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~n_t, ~method_synthetic,
    2015L, "SDN-2011-2025", 2511L,          10,   "coello",
    2015L, "SDN-2011-2025", 2511L,          5,    "area_share"
  )
  empty_m <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    n_t = numeric()
  )
  empty_r <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    n_t = numeric(),
    method_residue_n = character()
  )
  collapsed <- whep:::.soil_n2o_co2e(dup_synth, empty_m, empty_r, "ar6")
  testthat::expect_identical(collapsed$method_synthetic, "area_share|coello")
  testthat::expect_equal(collapsed$impact_u, 15 * per_t_n, tolerance = 1e-12)

  # All-empty streams return valid zero-row tibble with expected schema.
  empty_co2e <- whep:::.soil_n2o_co2e(dup_synth[0L, ], empty_m, empty_r, "ar6")
  testthat::expect_identical(nrow(empty_co2e), 0L)
  testthat::expect_named(empty_co2e, names(collapsed))
})

# Mathematical invariants: additivity, ordering, GWP, monotonicity, shares -----

testthat::test_that("soil N2O satisfies three-stream additivity, factor ordering, GWP scaling, and removal linearity", {
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "AUS-1901-2025", 2511L,          "ha",  600,
    2015L, "AUS-1901-2025", 2514L,          "ha",  400
  )
  fert <- tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t,
    2015L, "AUS-1901-2025", 500
  )
  manure <- tibble::tribble(
    ~year, ~polity_code,    ~manure_applied_n_t,
    2015L, "AUS-1901-2025", 250
  )
  residues <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~value, ~value_dm,
    2015L, "AUS-1901-2025", 2511L,               1000,   866,
    2015L, "AUS-1901-2025", 2514L,               1200,   900
  )
  empty_f <- fert[0L, , drop = FALSE]
  empty_m <- manure[0L, , drop = FALSE]
  empty_r <- residues[0L, , drop = FALSE]

  # Three-stream exact additivity
  all_3 <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = primary_prod,
      fertilizer = fert,
      manure = manure,
      primary_residues = residues
    )
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  only_s <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = primary_prod,
      fertilizer = fert,
      manure = empty_m,
      primary_residues = empty_r
    )
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  only_m <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = primary_prod,
      fertilizer = empty_f,
      manure = manure,
      primary_residues = empty_r
    )
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  only_r <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = primary_prod,
      fertilizer = empty_f,
      manure = empty_m,
      primary_residues = residues
    )
  ) |>
    dplyr::arrange(.data$item_cbs_code)

  testthat::expect_equal(
    all_3$impact_u,
    only_s$impact_u + only_m$impact_u + only_r$impact_u,
    tolerance = 1e-10
  )

  # Emission-factor ordering per tonne N: manure > synthetic > residue > 0
  one_t <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    n_t = 1
  )
  empty_stream <- one_t[0L, , drop = FALSE]
  imp_s <- whep:::.soil_n2o_co2e(
    one_t,
    empty_stream,
    empty_stream,
    "ar6"
  )$impact_u
  imp_m <- whep:::.soil_n2o_co2e(
    empty_stream,
    one_t,
    empty_stream,
    "ar6"
  )$impact_u
  imp_r <- whep:::.soil_n2o_co2e(
    empty_stream,
    empty_stream,
    one_t,
    "ar6"
  )$impact_u
  testthat::expect_gt(imp_m, imp_s)
  testthat::expect_gt(imp_s, imp_r)
  testthat::expect_gt(imp_r, 0)

  # GWP proportionality and strict ordering across AR5 (265) < AR6 (273) < AR4 (298)
  d_all <- list(
    primary_prod = primary_prod,
    fertilizer = fert,
    manure = manure,
    primary_residues = residues
  )
  out_ar4 <- whep::build_crop_soil_n2o_extension(
    gwp = "ar4",
    synthetic_method = "area_share",
    data = d_all
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  out_ar5 <- whep::build_crop_soil_n2o_extension(
    gwp = "ar5",
    synthetic_method = "area_share",
    data = d_all
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_true(all(out_ar4$method_soil_n2o == "IPCC_2019_Tier1_AR4"))
  testthat::expect_true(all(out_ar5$method_soil_n2o == "IPCC_2019_Tier1_AR5"))
  testthat::expect_equal(out_ar4$impact_u / all_3$impact_u, rep(298 / 273, 2))
  testthat::expect_equal(out_ar5$impact_u / all_3$impact_u, rep(265 / 273, 2))
  testthat::expect_true(all(out_ar5$impact_u < all_3$impact_u))
  testthat::expect_true(all(all_3$impact_u < out_ar4$impact_u))

  # Linear monotonicity in residue_removed_frac, including lower bound 0
  r_zero <- whep::build_crop_soil_n2o_extension(
    residue_removed_frac = 0,
    synthetic_method = "area_share",
    data = list(
      primary_prod = primary_prod,
      fertilizer = empty_f,
      manure = empty_m,
      primary_residues = residues
    )
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  for (frac in c(0.25, 0.45, 0.9)) {
    r_frac <- whep::build_crop_soil_n2o_extension(
      residue_removed_frac = frac,
      synthetic_method = "area_share",
      data = list(
        primary_prod = primary_prod,
        fertilizer = empty_f,
        manure = empty_m,
        primary_residues = residues
      )
    ) |>
      dplyr::arrange(.data$item_cbs_code)
    testthat::expect_equal(
      r_frac$impact_u,
      r_zero$impact_u * (1 - frac),
      tolerance = 1e-10
    )
  }

  # Scale homogeneity (k = 2.5) and row-permutation invariance
  k <- 2.5
  scaled <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = primary_prod,
      fertilizer = dplyr::mutate(fert, synthetic_n_t = .data$synthetic_n_t * k),
      manure = dplyr::mutate(
        manure,
        manure_applied_n_t = .data$manure_applied_n_t * k
      ),
      primary_residues = dplyr::mutate(residues, value_dm = .data$value_dm * k)
    )
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_equal(scaled$impact_u, all_3$impact_u * k, tolerance = 1e-10)

  perm <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = primary_prod[c(2L, 1L), , drop = FALSE],
      fertilizer = fert,
      manure = manure,
      primary_residues = residues[c(2L, 1L), , drop = FALSE]
    )
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_equal(perm$impact_u, all_3$impact_u, tolerance = 1e-12)
})

testthat::test_that("crop shares, Coello rate fallbacks, grass exclusion, and IPCC Table 11.1a cover all branches", {
  # Grass exclusion, non-ha filtering, <=0/NA drops, and duplicate area summing
  grass_codes <- whep:::.grass_item_cbs()
  prod <- tibble::tibble(
    year = rep(2015L, 7L),
    polity_code = rep("AUS-1901-2025", 7L),
    item_cbs_code = c(
      2511L,
      2511L,
      2514L,
      grass_codes[1L],
      2513L,
      2515L,
      2511L
    ),
    unit = c("ha", "ha", "ha", "ha", "ha", "ha", "tonnes"),
    value = c(300, 100, 600, 9999, 0, NA_real_, 5000)
  )
  area_ha <- whep:::.crop_area_ha_polity(prod)
  testthat::expect_setequal(area_ha$item_cbs_code, c(2511L, 2514L))
  testthat::expect_equal(
    area_ha$area_ha[match(c(2511L, 2514L), area_ha$item_cbs_code)],
    c(400, 600)
  )
  shares <- whep:::.cnwp_area_shares_from_ha(area_ha)
  testthat::expect_equal(sum(shares$area_share), 1, tolerance = 1e-12)
  testthat::expect_true(all(shares$area_share > 0))
  testthat::expect_null(attr(area_ha, ".internal.selfref"))

  # Coello edge cases: zero-rate crop alongside positive crop, negative/NaN rates
  # treated as unobserved (receiving polity mean rate), and exact sum-to-1
  ah3 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~area_ha,
    2015L, "AUS-1901-2025", 2511L,          100,
    2015L, "AUS-1901-2025", 2513L,          100,
    2015L, "AUS-1901-2025", 2514L,          100
  )
  co_edge <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2015L, "AUS-1901-2025", 2511L,          100,
    2015L, "AUS-1901-2025", 2513L,          0,
    2015L, "AUS-1901-2025", 2514L,          -5
  )
  sh_co <- whep:::.cnwp_synth_shares_from_ha(ah3, "coello", co_edge)
  # Observed rates: 100 and 0 -> mean_rate = 50 assigned to 2514; weights 100,0,50
  testthat::expect_equal(sum(sh_co$area_share), 1, tolerance = 1e-12)
  testthat::expect_equal(
    sh_co$area_share[match(c(2511L, 2513L, 2514L), sh_co$item_cbs_code)],
    c(100, 0, 50) / 150,
    tolerance = 1e-12
  )
  testthat::expect_true(all(sh_co$method_synthetic == "coello"))

  # .cnwp_resolve_coello_polity handles reporting_polity_code and area_code mean
  co_rep <- tibble::tibble(
    year = 2015L,
    reporting_polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    kg_n_ha = 80
  )
  res_rep <- whep:::.cnwp_resolve_coello_polity(co_rep, ah3)
  testthat::expect_identical(res_rep$polity_code, "AUS-1901-2025")
  testthat::expect_equal(res_rep$kg_n_ha, 80)

  co_dup_area <- tibble::tibble(
    year = c(2015L, 2015L),
    area_code = c(10L, 10L),
    item_cbs_code = c(2511L, 2511L),
    kg_n_ha = c(80, 120)
  )
  res_dup_area <- whep:::.cnwp_resolve_coello_polity(co_dup_area, ah3)
  testthat::expect_identical(nrow(res_dup_area), 1L)
  testthat::expect_equal(res_dup_area$kg_n_ha, 100)
  testthat::expect_null(attr(res_dup_area, ".internal.selfref"))

  # All 17 IPCC Table 11.1a crops stamp ipcc_2019_table_11_1a; unlisted gets 0.008
  tbl_11_1a <- whep:::.crop_residue_n_content()
  testthat::expect_identical(nrow(tbl_11_1a), 17L)
  res_in <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    item_cbs_code_crop = c(tbl_11_1a$item_cbs_code, 2511L, 2601L),
    value_dm = rep(100, nrow(tbl_11_1a) + 2L)
  )
  res_n <- whep:::.residue_n_inputs(res_in, removed_frac = 0.5)
  testthat::expect_true(all(
    res_n$method_residue_n[res_n$item_cbs_code %in% tbl_11_1a$item_cbs_code] ==
      "ipcc_2019_table_11_1a"
  ))
  testthat::expect_identical(
    res_n$method_residue_n[res_n$item_cbs_code == 2601L],
    "generic_default_0.008"
  )
  # Duplicate wheat rows (100 + 100 = 200 DM) summed before multiplying n_ag
  testthat::expect_equal(
    res_n$n_t[res_n$item_cbs_code == 2511L],
    200 * 0.006 * 0.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res_n$n_t[res_n$item_cbs_code == 2601L],
    100 * 0.008 * 0.5,
    tolerance = 1e-12
  )
})

# Mocked readers, data.table parity, 0-row outputs, and abort paths ------------

testthat::test_that("build_crop_soil_n2o_extension default readers work offline via mocked bindings and match data.table inputs", {
  f <- .soil_n2o_fixture()
  ref <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = f
  )

  # Stub all three default readers offline
  calls <- new.env(parent = emptyenv())
  calls$pins <- character(0)
  testthat::local_mocked_bindings(
    get_primary_production = function(...) f$primary_prod,
    whep_read_file = function(alias, ...) {
      calls$pins <- c(calls$pins, alias)
      if (identical(alias, "faostat-fertilizer-nutrients")) {
        f$fertilizer
      } else {
        f$manure
      }
    },
    get_primary_residues = function(...) f$primary_residues,
    .package = "whep"
  )
  via_readers <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share"
  )
  testthat::expect_identical(
    calls$pins,
    c("faostat-fertilizer-nutrients", "faostat-emissions-livestock")
  )
  testthat::expect_equal(via_readers, ref, tolerance = 1e-12)

  # data.table input parity with zero .internal.selfref attribute leaks
  f_dt <- lapply(f, data.table::as.data.table)
  out_dt <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = f_dt
  )
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_equal(out_dt, ref, tolerance = 1e-12)
})

testthat::test_that("soil N2O handles 0-row/zero-impact streams, validation aborts, and polity/country helpers", {
  f <- .soil_n2o_fixture()

  # All-empty inputs return a typed 0-row tibble matching non-empty columns
  ref <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = f
  )
  empty_data <- list(
    primary_prod = f$primary_prod[0L, , drop = FALSE],
    fertilizer = f$fertilizer[0L, , drop = FALSE],
    manure = f$manure[0L, , drop = FALSE],
    primary_residues = f$primary_residues[0L, , drop = FALSE]
  )
  out_empty <- whep::build_crop_soil_n2o_extension(data = empty_data)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(names(out_empty), names(ref))

  # Zero-only N inputs also produce a typed 0-row tibble (no zero rows emitted)
  zero_f <- f
  zero_f$fertilizer$Value <- 0
  out_zero <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = zero_f
  )
  testthat::expect_identical(nrow(out_zero), 0L)
  testthat::expect_identical(names(out_zero), names(ref))

  # Validation aborts: residue_removed_frac, gwp, synthetic_method, absent labels
  for (bad_frac in list(
    -0.01,
    1,
    1.5,
    NA_real_,
    NaN,
    Inf,
    "0.45",
    c(0.1, 0.2)
  )) {
    testthat::expect_error(
      whep::build_crop_soil_n2o_extension(
        residue_removed_frac = bad_frac,
        data = f
      ),
      "residue_removed_frac"
    )
  }
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(gwp = "ar7", data = f)
  )
  testthat::expect_error(
    whep::build_crop_soil_n2o_extension(synthetic_method = "bogus", data = f),
    class = "rlang_error"
  )

  bad_unit <- dplyr::mutate(f$primary_prod, unit = "tonnes")
  testthat::expect_error(
    whep:::.crop_area_ha_polity(bad_unit),
    class = "whep_absent_label"
  )
  bad_fert_item <- tibble::tribble(
    ~Element,           ~Item,          ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Wrong N item", 2010L, 10L,          100
  )
  testthat::expect_error(
    whep:::.synthetic_n_polity(bad_fert_item),
    class = "whep_absent_label"
  )
  bad_man_item <- tibble::tribble(
    ~Item,     ~Element,                              ~Year, ~`Area Code`, ~Value,
    "Cattle",  "Manure applied to soils (N content)", 2010L, 10L,          1000
  )
  testthat::expect_error(
    whep:::.manure_applied_n_polity(bad_man_item),
    class = "whep_absent_label"
  )

  # Polity-native shortcut unit parity: manure_applied_n_t (tonnes) vs Value (kg)
  m_tonnes <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    manure_applied_n_t = 10
  )
  m_kg <- tibble::tibble(
    Year = 2015L,
    polity_code = "AUS-1901-2025",
    Value = 10000
  )
  testthat::expect_equal(
    whep:::.manure_applied_n_polity(m_tonnes),
    whep:::.manure_applied_n_polity(m_kg),
    tolerance = 1e-12
  )

  # Polity-native synthetic_n_t skips negative/NA values and sums duplicates
  s_pol <- tibble::tribble(
    ~Year, ~polity_code,    ~synthetic_n_t,
    2015L, "AUS-1901-2025", 40,
    2015L, "AUS-1901-2025", 60,
    2015L, "AUS-1901-2025", -10,
    2015L, "AUS-1901-2025", NA_real_
  )
  s_out <- whep:::.synthetic_n_polity(s_pol)
  testthat::expect_equal(s_out$synthetic_n_t, 100)
  testthat::expect_null(attr(s_out, ".internal.selfref"))

  # Legacy Boundary-1 .synthetic_n_country drops rollups, negative, and NA
  fert_c <- tibble::tribble(
    ~Element,           ~Item,                         ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 10L,          100,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 10L,          50,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 5000L,        1e6,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 351L,         1e5,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 20L,          -5,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 20L,          NA_real_
  )
  c_out <- whep:::.synthetic_n_country(fert_c)
  testthat::expect_identical(c_out$area_code, 10L)
  testthat::expect_equal(c_out$synthetic_n_t, 150)

  # Multi-label collapse on method_residue_n and NA when synthetic is absent
  dup_res <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~n_t, ~method_residue_n,
    2015L, "AUS-1901-2025", 2511L,          10,   "ipcc_2019_table_11_1a",
    2015L, "AUS-1901-2025", 2511L,          5,    "generic_default_0.008"
  )
  empty_s <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    n_t = numeric(),
    method_synthetic = character()
  )
  empty_m <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    n_t = numeric()
  )
  res_col <- whep:::.soil_n2o_co2e(empty_s, empty_m, dup_res, "ar6")
  testthat::expect_identical(
    res_col$method_residue_n,
    "generic_default_0.008|ipcc_2019_table_11_1a"
  )
  testthat::expect_true(is.na(res_col$method_synthetic))
})

# Regression guards: provenance, validation, dedup, non-finite/negative --------

testthat::test_that("build_crop_soil_n2o_extension propagates restricted provenance across all inputs and 0-row outputs", {
  r_tag <- tibble::tibble(data_access = "restricted")
  base_data <- list(
    primary_prod = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
      2015L, "AUS-1901-2025", 2511L,          "ha",  600,
      2015L, "AUS-1901-2025", 2514L,          "ha",  400
    ),
    fertilizer = tibble::tibble(
      year = 2015L,
      polity_code = "AUS-1901-2025",
      synthetic_n_t = 100
    ),
    manure = tibble::tibble(
      year = 2015L,
      polity_code = "AUS-1901-2025",
      manure_applied_n_t = 50
    ),
    primary_residues = tibble::tibble(
      year = 2015L,
      polity_code = "AUS-1901-2025",
      item_cbs_code_crop = 2511L,
      value_dm = 200
    ),
    coello_rates = tibble::tibble(
      year = 2015L,
      polity_code = "AUS-1901-2025",
      item_cbs_code = 2511L,
      kg_n_ha = 80
    )
  )

  for (nm in c(
    "primary_prod",
    "fertilizer",
    "manure",
    "primary_residues",
    "coello_rates"
  )) {
    d <- base_data
    d[[nm]] <- whep::whep_carry_access(d[[nm]], r_tag)
    out <- whep::build_crop_soil_n2o_extension(data = d)
    testthat::expect_s3_class(out, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out), "restricted")

    # 0-row output also preserves restricted provenance
    d0 <- list(
      primary_prod = base_data$primary_prod[0L, , drop = FALSE],
      fertilizer = base_data$fertilizer[0L, , drop = FALSE],
      manure = base_data$manure[0L, , drop = FALSE],
      primary_residues = base_data$primary_residues[0L, , drop = FALSE],
      coello_rates = base_data$coello_rates[0L, , drop = FALSE]
    )
    d0[[nm]] <- whep::whep_carry_access(d0[[nm]], r_tag)
    out0 <- whep::build_crop_soil_n2o_extension(data = d0)
    testthat::expect_identical(nrow(out0), 0L)
    testthat::expect_s3_class(out0, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out0), "restricted")
  }
})

testthat::test_that("invalid data$synthetic_method aborts instead of falling back to coello", {
  f <- .soil_n2o_fixture()
  for (bad_m in list("bogus_method", NA_character_, 123)) {
    d <- f
    d$synthetic_method <- bad_m
    testthat::expect_error(
      whep::build_crop_soil_n2o_extension(data = d),
      class = "rlang_error"
    )
  }

  ah <- whep:::.crop_area_ha_polity(f$primary_prod)
  testthat::expect_error(
    whep:::.cnwp_synth_shares_from_ha(ah, "bogus_method"),
    class = "rlang_error"
  )
})

testthat::test_that("duplicate polity-keyed coello_rates aggregate by mean without distorting crop shares", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "AUS-1901-2025", 2511L,          "ha",  600,
    2015L, "AUS-1901-2025", 2514L,          "ha",  400
  )
  ah <- whep:::.crop_area_ha_polity(prod)

  co_uniq <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2015L, "AUS-1901-2025", 2511L,          70,
    2015L, "AUS-1901-2025", 2514L,          45
  )
  co_dup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2015L, "AUS-1901-2025", 2511L,          70,
    2015L, "AUS-1901-2025", 2511L,          70,
    2015L, "AUS-1901-2025", 2514L,          45
  )
  ref_sh <- whep:::.cnwp_synth_shares_from_ha(ah, "coello", co_uniq)
  got_sh <- whep:::.cnwp_synth_shares_from_ha(ah, "coello", co_dup)

  testthat::expect_identical(nrow(got_sh), 2L)
  testthat::expect_equal(sum(got_sh$area_share), 1, tolerance = 1e-12)
  testthat::expect_equal(got_sh, ref_sh, tolerance = 1e-12)
  testthat::expect_equal(
    got_sh$area_share[got_sh$item_cbs_code == 2511L],
    0.7,
    tolerance = 1e-12
  )

  # Different duplicate rates average via mean (matching area_code branch)
  co_avg <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2015L, "AUS-1901-2025", 2511L,          60,
    2015L, "AUS-1901-2025", 2511L,          80,
    2015L, "AUS-1901-2025", 2514L,          45
  )
  avg_sh <- whep:::.cnwp_synth_shares_from_ha(ah, "coello", co_avg)
  testthat::expect_equal(avg_sh, ref_sh, tolerance = 1e-12)
})

testthat::test_that("polity-keyed .manure_applied_n_polity aborts on duplicate (year, polity_code) rows", {
  # Two FAO TIER 1 rows for the same polity-year must abort
  m_dup_tier1 <- tibble::tribble(
    ~Year, ~polity_code,    ~Source,      ~Item,         ~Element,                              ~Value,
    2015L, "AUS-1901-2025", "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 1000000,
    2015L, "AUS-1901-2025", "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 1000000
  )
  testthat::expect_error(
    whep:::.manure_applied_n_polity(m_dup_tier1),
    "more than once"
  )

  # Duplicate without Source column also aborts
  m_dup_nosrc <- dplyr::select(m_dup_tier1, -"Source")
  testthat::expect_error(
    whep:::.manure_applied_n_polity(m_dup_nosrc),
    "more than once"
  )

  # Duplicate pre-converted manure_applied_n_t also aborts
  m_dup_t <- tibble::tribble(
    ~year, ~polity_code,    ~manure_applied_n_t,
    2015L, "AUS-1901-2025", 1000,
    2015L, "AUS-1901-2025", 1000
  )
  testthat::expect_error(
    whep:::.manure_applied_n_polity(m_dup_t),
    "more than once"
  )

  # Distinct FAO TIER 1 + UNFCCC still selects FAO TIER 1 cleanly
  m_two_src <- tibble::tribble(
    ~Year, ~polity_code,    ~Source,      ~Item,         ~Element,                              ~Value,
    2015L, "AUS-1901-2025", "FAO TIER 1", "All Animals", "Manure applied to soils (N content)", 1000000,
    2015L, "AUS-1901-2025", "UNFCCC",     "All Animals", "Manure applied to soils (N content)",  900000
  )
  ok_m <- whep:::.manure_applied_n_polity(m_two_src)
  testthat::expect_equal(ok_m$manure_applied_n_t, 1000)
})

testthat::test_that("soil N2O filters negative value_dm and non-finite Inf values across all streams", {
  # Negative / Inf / -Inf / NaN value_dm in .residue_n_inputs never subtracts
  res_bad <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~value_dm,
    2015L, "AUS-1901-2025", 2511L,               -500,
    2015L, "AUS-1901-2025", 2511L,               Inf,
    2015L, "AUS-1901-2025", 2511L,               -Inf,
    2015L, "AUS-1901-2025", 2511L,               NaN
  )
  res_n <- whep:::.residue_n_inputs(res_bad, removed_frac = 0.45)
  testthat::expect_identical(nrow(res_n), 0L)

  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "AUS-1901-2025", 2511L,          "ha",  600,
    2015L, "AUS-1901-2025", 2514L,          "ha",  400
  )
  fert <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    synthetic_n_t = 100
  )
  empty_m <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    manure_applied_n_t = numeric()
  )
  empty_r <- res_bad[0L, , drop = FALSE]

  ref_no_res <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = prod,
      fertilizer = fert,
      manure = empty_m,
      primary_residues = empty_r
    )
  )
  with_neg_res <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = prod,
      fertilizer = fert,
      manure = empty_m,
      primary_residues = res_bad
    )
  )
  testthat::expect_equal(with_neg_res, ref_no_res, tolerance = 1e-12)

  # Inf in primary_prod$value is filtered instead of dropping the polity
  prod_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "AUS-1901-2025", 2511L,          "ha",  600,
    2015L, "AUS-1901-2025", 2514L,          "ha",  Inf
  )
  out_inf_p <- whep::build_crop_soil_n2o_extension(
    synthetic_method = "area_share",
    data = list(
      primary_prod = prod_inf,
      fertilizer = fert,
      manure = empty_m,
      primary_residues = empty_r
    )
  )
  testthat::expect_identical(out_inf_p$item_cbs_code, 2511L)
  testthat::expect_equal(
    out_inf_p$impact_u,
    sum(ref_no_res$impact_u),
    tolerance = 1e-12
  )

  # Inf in fertilizer and manure (polity, Area Code, and country paths) filtered
  fert_pol_inf <- tibble::tribble(
    ~year, ~polity_code,    ~synthetic_n_t,
    2015L, "AUS-1901-2025", 100,
    2015L, "AUS-1901-2025", Inf
  )
  testthat::expect_equal(
    whep:::.synthetic_n_polity(fert_pol_inf)$synthetic_n_t,
    100
  )

  fert_ac_inf <- tibble::tribble(
    ~Element,           ~Item,                         ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 10L,          100,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 10L,          Inf
  )
  testthat::expect_equal(
    whep:::.synthetic_n_polity(fert_ac_inf)$synthetic_n_t,
    100
  )
  testthat::expect_equal(
    whep:::.synthetic_n_country(fert_ac_inf)$synthetic_n_t,
    100
  )

  man_ac_inf <- tibble::tribble(
    ~Item,         ~Element,                              ~Year, ~`Area Code`, ~Value,
    "All Animals", "Manure applied to soils (N content)", 2015L, 10L,          Inf
  )
  testthat::expect_identical(
    nrow(whep:::.manure_applied_n_polity(man_ac_inf)),
    0L
  )
  man_pol_inf <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    manure_applied_n_t = Inf
  )
  testthat::expect_identical(
    nrow(whep:::.manure_applied_n_polity(man_pol_inf)),
    0L
  )
})

testthat::test_that("polity-keyed .synthetic_n_polity and .manure_applied_n_polity abort when value or year column is absent", {
  bad_synth_val <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    n_applied = 100
  )
  testthat::expect_error(
    whep:::.synthetic_n_polity(bad_synth_val),
    class = "whep_missing_column"
  )
  bad_synth_yr <- tibble::tibble(
    polity_code = "AUS-1901-2025",
    synthetic_n_t = 100
  )
  testthat::expect_error(
    whep:::.synthetic_n_polity(bad_synth_yr),
    class = "whep_missing_column"
  )

  bad_man_val <- tibble::tibble(
    year = 2015L,
    polity_code = "AUS-1901-2025",
    n_applied = 100
  )
  testthat::expect_error(
    whep:::.manure_applied_n_polity(bad_man_val),
    class = "whep_missing_column"
  )
  bad_man_yr <- tibble::tibble(
    polity_code = "AUS-1901-2025",
    manure_applied_n_t = 100
  )
  testthat::expect_error(
    whep:::.manure_applied_n_polity(bad_man_yr),
    class = "whep_missing_column"
  )
})
