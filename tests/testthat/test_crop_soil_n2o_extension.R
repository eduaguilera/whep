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
