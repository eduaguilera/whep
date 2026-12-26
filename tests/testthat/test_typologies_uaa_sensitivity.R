# .calculate_uaa_area ---------------------------------------------------------

test_that(".calculate_uaa_area sums cropland, pasture/shrubland and dehesa only", {
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "Huesca", "Cropland", 100,
    2000, "Huesca", "Pasture_Shrubland", 50,
    2000, "Huesca", "Dehesa", 25,
    2000, "Huesca", "Forest_high", 1000,
    2000, "Huesca", "Forest_low", 1000,
    2000, "Huesca", "Other", 500
  )

  out <- .calculate_uaa_area(npp_ygpit)

  expect_equal(nrow(out), 1)
  expect_equal(out$Area_ha_uaa, 175)
})

test_that(".calculate_uaa_area keeps Year/Province_name groups separate", {
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "Huesca", "Cropland", 100,
    2010, "Huesca", "Cropland", 200,
    2000, "Zaragoza", "Cropland", 300
  )

  out <- .calculate_uaa_area(npp_ygpit)

  expect_equal(nrow(out), 3)
  expect_equal(
    sort(out$Area_ha_uaa[out$Year == 2000]),
    c(100, 300)
  )
})


# .literature_livestock_sources ------------------------------------------------

test_that(".literature_livestock_sources returns Julia's and Josette's published thresholds", {
  out <- .literature_livestock_sources()

  expect_named(out, c("source", "uaa_threshold"))
  expect_equal(nrow(out), 2)
  expect_equal(out$uaa_threshold[out$source == "Julia"], 0.5)
  expect_equal(out$uaa_threshold[out$source == "Josette"], 1)
})


# .compute_uaa_agreement -------------------------------------------------------

test_that(".compute_uaa_agreement reports 100% for an unchanged classification", {
  baseline <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    2000, "Huesca", "Specialized cropping systems (intensive)",
    2000, "Zaragoza", "Specialized livestock systems (extensive)"
  )

  out <- .compute_uaa_agreement(baseline, baseline, "Julia", 0.5, "uaa")

  expect_equal(out$agreement_pct, 100)
  expect_equal(out$n_specialized_livestock, 1)
  expect_equal(out$source, "Julia")
  expect_equal(out$uaa_threshold, 0.5)
  expect_equal(out$area_basis, "uaa")
})

test_that(".compute_uaa_agreement counts specialized-livestock province-years in the reclassified result, not the baseline", {
  baseline <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    2000, "Huesca", "Specialized cropping systems (intensive)",
    2000, "Zaragoza", "Specialized cropping systems (intensive)"
  )
  reclassified <- baseline |>
    dplyr::mutate(
      Typology_base = c(
        "Specialized livestock systems (intensive)",
        "Specialized cropping systems (intensive)"
      )
    )

  out <- .compute_uaa_agreement(
    baseline,
    reclassified,
    "Josette",
    1,
    "whole_province"
  )

  expect_equal(out$agreement_pct, 50)
  expect_equal(out$n_specialized_livestock, 1)
  expect_equal(out$area_basis, "whole_province")
})


# run_typology_area_sensitivity ------------------------------------------------

test_that("run_typology_area_sensitivity returns one row per source/area-basis combination", {
  baseline <- tibble::tribble(
    ~year, ~province_name, ~production_seminatural, ~production_crops,
    ~animal_ingestion, ~synthetic_share, ~crop_productivity, ~LU_total,
    ~Livestock_density, ~imported_feed_share, ~feed_from_seminatural_share,
    ~local_feed_share, ~Manure_share, ~Typology_base,
    2000, "Huesca", 1, 100, 5, 0.8, 40, 500,
    0.1, 0.1, 0.1, 0.1, 0.1,
    "Specialized cropping systems (intensive)",
    2000, "Zaragoza", 1, 10, 50, 0.1, 40, 6000,
    0.4, 0.8, 0.1, 0.1, 0.1,
    "Specialized livestock systems (extensive)"
  )
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "Huesca", "Cropland", 8000,
    2000, "Huesca", "Forest_high", 2000,
    2000, "Zaragoza", "Cropland", 4000,
    2000, "Zaragoza", "Pasture_Shrubland", 2000,
    2000, "Zaragoza", "Forest_high", 9000
  )

  out <- run_typology_area_sensitivity(
    npp_ygpit = npp_ygpit,
    baseline = baseline
  )

  expect_equal(nrow(out), 4)
  expect_setequal(out$source, c("Julia", "Josette"))
  expect_setequal(out$area_basis, c("whole_province", "uaa"))
  expect_named(
    out,
    c(
      "source",
      "uaa_threshold",
      "area_basis",
      "agreement_pct",
      "n_specialized_livestock"
    )
  )
})

test_that("run_typology_area_sensitivity's whole-province basis under-counts specialized livestock relative to UAA", {
  # Province B: LU_total 6000, whole-province Livestock_density 0.4 (given),
  # but UAA area (Cropland 4000 + Pasture_Shrubland 2000 = 6000, excluding
  # the 9000 ha of Forest_high) gives a UAA density of 1.0. Julia's
  # threshold (0.5) sits between the two: cleared by the UAA density but not
  # by the whole-province one, so this is exactly the case the two bases are
  # expected to disagree on.
  baseline <- tibble::tribble(
    ~year, ~province_name, ~production_seminatural, ~production_crops,
    ~animal_ingestion, ~synthetic_share, ~crop_productivity, ~LU_total,
    ~Livestock_density, ~imported_feed_share, ~feed_from_seminatural_share,
    ~local_feed_share, ~Manure_share, ~Typology_base,
    2000, "Zaragoza", 1, 10, 50, 0.1, 40, 6000,
    0.4, 0.8, 0.1, 0.1, 0.1,
    "Specialized livestock systems (extensive)"
  )
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "Zaragoza", "Cropland", 4000,
    2000, "Zaragoza", "Pasture_Shrubland", 2000,
    2000, "Zaragoza", "Forest_high", 9000
  )

  out <- run_typology_area_sensitivity(
    npp_ygpit = npp_ygpit,
    baseline = baseline
  )

  julia_uaa <- out[out$source == "Julia" & out$area_basis == "uaa", ]
  julia_whole <- out[
    out$source == "Julia" & out$area_basis == "whole_province",
  ]
  # UAA density 1.0 clears Julia's 0.5; whole-province density 0.4 does not.
  expect_equal(julia_uaa$n_specialized_livestock, 1)
  expect_equal(julia_whole$n_specialized_livestock, 0)
})

.uaa_alias_fixture <- function() {
  list(
    baseline = tibble::tribble(
      ~year, ~province_name, ~production_seminatural, ~production_crops,
      ~animal_ingestion, ~synthetic_share, ~crop_productivity, ~LU_total,
      ~Livestock_density, ~imported_feed_share, ~feed_from_seminatural_share,
      ~local_feed_share, ~Manure_share, ~Typology_base,
      2020, "Alicante", 1, 10, 50, 0.1, 40, 6000,
      0.4, 0.8, 0.1, 0.1, 0.1,
      "Specialized livestock systems (extensive)"
    ),
    npp = tibble::tribble(
      ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
      2020, "Alicante", "Cropland", 4000,
      2020, "Alicante", "Pasture_Shrubland", 2000,
      2020, "Alicante", "Forest_high", 9000
    )
  )
}

test_that("area sensitivity is invariant to equivalent province labels", {
  x <- .uaa_alias_fixture()
  expected <- whep::run_typology_area_sensitivity(
    baseline = x$baseline,
    npp_ygpit = x$npp
  )
  alias <- x$npp |>
    dplyr::mutate(Province_name = "Alicante/Alacant (province of Spain)")
  actual <- whep::run_typology_area_sensitivity(
    baseline = x$baseline,
    npp_ygpit = alias
  )
  expect_equal(actual, expected)
  expect_equal(
    actual |>
      dplyr::filter(source == "Julia", area_basis == "uaa") |>
      dplyr::pull(n_specialized_livestock),
    1
  )
  result <- x$baseline |>
    dplyr::mutate(province_name = "Alicante/Alacant (province of Spain)")
  agreement <- .compute_uaa_agreement(
    x$baseline,
    result,
    "Julia",
    0.5,
    "uaa"
  )
  expect_equal(agreement$agreement_pct, 100)
  expect_equal(agreement$n_specialized_livestock, 1)
})

test_that("area sensitivity rejects duplicate dated identities", {
  x <- .uaa_alias_fixture()
  alias <- x$baseline |>
    dplyr::mutate(province_name = "Alicante/Alacant (province of Spain)")
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = dplyr::bind_rows(x$baseline, alias),
      npp_ygpit = x$npp
    ),
    class = "whep_uaa_duplicate_identity"
  )
  duplicate_area <- dplyr::bind_rows(
    x$npp,
    x$npp |>
      dplyr::mutate(Province_name = "Alicante/Alacant (province of Spain)")
  )
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = duplicate_area
    ),
    class = "whep_uaa_duplicate_identity"
  )
  expect_error(
    .compute_uaa_agreement(
      x$baseline,
      dplyr::bind_rows(x$baseline, alias),
      "Julia",
      0.5,
      "uaa"
    ),
    class = "whep_uaa_duplicate_identity"
  )
})

test_that("area sensitivity refuses incomplete or invalid UAA support", {
  x <- .uaa_alias_fixture()
  missing <- x$npp |> dplyr::filter(LandUse == "Forest_high")
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = missing
    ),
    class = "whep_uaa_missing_support"
  )
  purrr::walk(c(NA_real_, Inf, -1, 0), function(value) {
    invalid <- x$npp |> dplyr::mutate(Area_ygpit_ha = value)
    expect_error(
      whep::run_typology_area_sensitivity(
        baseline = x$baseline,
        npp_ygpit = invalid
      ),
      class = "whep_uaa_missing_support"
    )
  })
  wrong_year <- x$npp |> dplyr::mutate(Year = 2019)
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = wrong_year
    ),
    class = "whep_uaa_missing_support"
  )
  expect_error(
    .compute_uaa_agreement(
      x$baseline,
      x$baseline[0, ],
      "Julia",
      0.5,
      "uaa"
    ),
    class = "whep_uaa_missing_support"
  )
})

test_that("area sensitivity exposes unresolved historical identity", {
  x <- .uaa_alias_fixture()
  x$baseline <- x$baseline |>
    dplyr::mutate(year = 1859, province_name = "Tenerife")
  x$npp <- x$npp |>
    dplyr::mutate(Year = 1859, Province_name = "Tenerife")
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = x$npp
    ),
    class = "whep_uaa_unresolved_identity"
  )
})

test_that("UAA panels cannot silently classify empty or unlabelled support", {
  x <- .uaa_alias_fixture()
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = x$baseline[0, ],
      npp_ygpit = x$npp
    ),
    class = "whep_uaa_missing_support"
  )
  unlabelled <- x$npp |> dplyr::mutate(LandUse = NA_character_)
  expect_error(
    .calculate_uaa_area(unlabelled),
    class = "whep_uaa_missing_support"
  )
  invalid <- x$baseline |> dplyr::mutate(Typology_base = "")
  expect_error(
    .compute_uaa_agreement(invalid, invalid, "Julia", 0.5, "uaa"),
    class = "whep_uaa_missing_support"
  )
})

test_that("UAA classification retains dated coverage and input errors", {
  x <- .uaa_alias_fixture()
  invalid_year <- x$npp |> dplyr::mutate(Year = 2020.5)
  expect_error(
    .calculate_uaa_area(invalid_year),
    class = "whep_grafs_geography"
  )
  expect_error(
    .calculate_uaa_area(dplyr::select(x$npp, -LandUse)),
    class = "whep_uaa_missing_support"
  )
  invalid <- x$baseline |> dplyr::mutate(LU_total = Inf)
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = invalid,
      npp_ygpit = x$npp
    ),
    class = "whep_uaa_missing_support"
  )
  result <- x$baseline |> dplyr::mutate(Typology_base = NA_character_)
  expect_error(
    .compute_uaa_agreement(x$baseline, result, "Julia", 0.5, "uaa"),
    class = "whep_uaa_missing_support"
  )
})

test_that("UAA ingestion does not overwrite contradictory supplied codes", {
  x <- .uaa_alias_fixture()
  invalid <- x$baseline |>
    dplyr::mutate(reporting_polity_code = "ESP-28-1833-2025")
  expect_error(
    whep::run_typology_area_sensitivity(
      baseline = invalid,
      npp_ygpit = x$npp
    ),
    class = "whep_uaa_unresolved_identity"
  )
})

test_that("UAA sensitivity resolves only the requested panel years", {
  x <- .uaa_alias_fixture()
  historical <- x$npp |>
    dplyr::mutate(Year = 1900, Province_name = "Tenerife")
  expect_equal(
    whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = dplyr::bind_rows(x$npp, historical)
    ),
    whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = x$npp
    )
  )
})

test_that("UAA helpers handle empty UAA subset, caller DT immutability, and provenance", {
  x <- .uaa_alias_fixture()
  # Empty UAA land-use rows return 0-row tibble with exact schema.
  forest_only <- x$npp |> dplyr::filter(LandUse == "Forest_high")
  empty_area <- whep:::.calculate_uaa_area(forest_only)
  expect_equal(nrow(empty_area), 0L)
  expect_named(empty_area, c("Year", "reporting_polity_code", "Area_ha_uaa"))

  # Caller data.table immutability and post-call setorderv isolation.
  dt_base <- data.table::as.data.table(x$baseline)
  dt_npp <- data.table::as.data.table(x$npp)
  snap_b <- serialize(dt_base, NULL)
  snap_n <- serialize(dt_npp, NULL)
  res <- whep::run_typology_area_sensitivity(
    baseline = dt_base,
    npp_ygpit = dt_npp
  )
  expect_identical(serialize(dt_base, NULL), snap_b)
  expect_identical(serialize(dt_npp, NULL), snap_n)
  expect_null(attr(res, ".internal.selfref"))
  res_snap <- serialize(res, NULL)
  data.table::setorderv(dt_npp, "Area_ygpit_ha")
  expect_identical(serialize(res, NULL), res_snap)

  # Restricted provenance propagates through UAA area and sensitivity outputs.
  restr_npp <- whep::whep_carry_access(
    x$npp |> dplyr::mutate(data_access = "restricted")
  )
  expect_equal(
    whep::whep_data_access(whep:::.calculate_uaa_area(restr_npp)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = restr_npp
    )),
    "restricted"
  )
})

test_that("UAA sensitivity satisfies threshold monotonicity, area dominance, and bounds", {
  # Four province-years spanning the threshold regions:
  # - Huesca 2000: cropping-specialized (low density under both bases).
  # - Zaragoza 2000: whole-province 0.4 (< 0.5), UAA 1.0 (in (0.5, 1.0]).
  # - Teruel 2000: whole-province 0.6 (in (0.5, 1.0]), UAA 1.5 (> 1.0).
  # - Lugo 2010: whole-province 1.2 (> 1.0), UAA 2.0 (> 1.0).
  baseline <- tibble::tribble(
    ~year, ~province_name, ~production_seminatural, ~production_crops,
    ~animal_ingestion, ~synthetic_share, ~crop_productivity, ~LU_total,
    ~Livestock_density, ~imported_feed_share, ~feed_from_seminatural_share,
    ~local_feed_share, ~Manure_share, ~Typology_base,
    2000, "Huesca", 1, 100, 5, 0.8, 40, 500,
    0.1, 0.1, 0.1, 0.1, 0.1, "Specialized cropping systems (intensive)",
    2000, "Zaragoza", 1, 10, 50, 0.1, 40, 6000,
    0.4, 0.8, 0.1, 0.1, 0.1, "Specialized livestock systems (extensive)",
    2000, "Teruel", 1, 10, 50, 0.1, 40, 6000,
    0.6, 0.8, 0.1, 0.1, 0.1, "Specialized livestock systems (intensive)",
    2010, "Lugo", 1, 10, 50, 0.1, 40, 8000,
    1.2, 0.8, 0.1, 0.1, 0.1, "Specialized livestock systems (intensive)"
  )
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "Huesca", "Cropland", 4000,
    2000, "Huesca", "Forest_high", 1000,
    2000, "Zaragoza", "Cropland", 4000,
    2000, "Zaragoza", "Pasture_Shrubland", 2000,
    2000, "Zaragoza", "Forest_high", 9000,
    2000, "Teruel", "Cropland", 2500,
    2000, "Teruel", "Dehesa", 1500,
    2000, "Teruel", "Forest_high", 6000,
    2010, "Lugo", "Pasture_Shrubland", 4000,
    2010, "Lugo", "Forest_high", 2666.67
  )

  out <- whep::run_typology_area_sensitivity(
    baseline = baseline,
    npp_ygpit = npp_ygpit
  )

  n_obs <- nrow(baseline)
  # Bounds and exact discrete granularity on agreement_pct and counts.
  expect_true(all(out$agreement_pct >= 0 & out$agreement_pct <= 100))
  expect_true(all(
    out$n_specialized_livestock >= 0L & out$n_specialized_livestock <= n_obs
  ))
  agree_counts <- out$agreement_pct * n_obs / 100
  expect_equal(agree_counts, round(agree_counts))

  # Monotonicity: Josette (1.0) <= Julia (0.5) on each area basis.
  for (basis in c("whole_province", "uaa")) {
    n_julia <- out$n_specialized_livestock[
      out$source == "Julia" & out$area_basis == basis
    ]
    n_josette <- out$n_specialized_livestock[
      out$source == "Josette" & out$area_basis == basis
    ]
    expect_lte(n_josette, n_julia)
  }

  # Area-basis dominance: UAA <= whole-province area => density_uaa >= density_wp
  # => n_specialized_livestock(uaa) >= n_specialized_livestock(whole_province).
  for (src in c("Julia", "Josette")) {
    n_wp <- out$n_specialized_livestock[
      out$source == src & out$area_basis == "whole_province"
    ]
    n_uaa <- out$n_specialized_livestock[
      out$source == src & out$area_basis == "uaa"
    ]
    expect_gte(n_uaa, n_wp)
  }

  # Exact expected counts:
  # whole_province: densities (0.1, 0.4, 0.6, 1.2) -> Julia: 2, Josette: 1.
  # uaa:            densities (0.125, 1.0, 1.5, 2.0) -> Julia: 3, Josette: 2.
  expect_equal(
    out$n_specialized_livestock[
      out$source == "Julia" & out$area_basis == "whole_province"
    ],
    2L
  )
  expect_equal(
    out$n_specialized_livestock[
      out$source == "Josette" & out$area_basis == "whole_province"
    ],
    1L
  )
  expect_equal(
    out$n_specialized_livestock[
      out$source == "Julia" & out$area_basis == "uaa"
    ],
    3L
  )
  expect_equal(
    out$n_specialized_livestock[
      out$source == "Josette" & out$area_basis == "uaa"
    ],
    2L
  )

  # Row-order permutation invariance and grouped tibble invariance.
  perm_out <- whep::run_typology_area_sensitivity(
    baseline = baseline[rev(seq_len(n_obs)), ],
    npp_ygpit = npp_ygpit[rev(seq_len(nrow(npp_ygpit))), ]
  )
  expect_identical(perm_out, out)

  grp_out <- whep::run_typology_area_sensitivity(
    baseline = dplyr::group_by(baseline, .data$year),
    npp_ygpit = npp_ygpit
  )
  expect_identical(grp_out, out)
})

test_that("UAA sensitivity matches whole_province when non-UAA area is zero and honors strict threshold cuts", {
  x <- .uaa_alias_fixture()
  # Exact UAA == whole-province area (LU_total = 6000, density = 0.4 -> 15000 ha).
  npp_eq <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2020, "Alicante", "Cropland", 10000,
    2020, "Alicante", "Dehesa", 5000
  )
  out_eq <- whep::run_typology_area_sensitivity(
    baseline = x$baseline,
    npp_ygpit = npp_eq
  )
  for (src in c("Julia", "Josette")) {
    wp <- out_eq[out_eq$source == src & out_eq$area_basis == "whole_province", ]
    uaa <- out_eq[out_eq$source == src & out_eq$area_basis == "uaa", ]
    expect_equal(uaa$agreement_pct, wp$agreement_pct)
    expect_equal(uaa$n_specialized_livestock, wp$n_specialized_livestock)
  }

  # Strict inequality boundary (> threshold): UAA = 6000 ha.
  # LU_total = 3000 -> UAA density = 0.5 exactly -> does NOT clear Julia (0.5).
  b_at_half <- x$baseline |> dplyr::mutate(LU_total = 3000)
  out_at_half <- whep::run_typology_area_sensitivity(
    baseline = b_at_half,
    npp_ygpit = x$npp
  )
  expect_equal(
    out_at_half$n_specialized_livestock[
      out_at_half$source == "Julia" & out_at_half$area_basis == "uaa"
    ],
    0L
  )

  # LU_total = 3000.01 -> UAA density > 0.5 -> clears Julia, not Josette.
  b_over_half <- x$baseline |> dplyr::mutate(LU_total = 3000.01)
  out_over_half <- whep::run_typology_area_sensitivity(
    baseline = b_over_half,
    npp_ygpit = x$npp
  )
  expect_equal(
    out_over_half$n_specialized_livestock[
      out_over_half$source == "Julia" & out_over_half$area_basis == "uaa"
    ],
    1L
  )
  expect_equal(
    out_over_half$n_specialized_livestock[
      out_over_half$source == "Josette" & out_over_half$area_basis == "uaa"
    ],
    0L
  )

  # LU_total = 6000 -> UAA density = 1.0 exactly -> does NOT clear Josette (1.0).
  out_at_one <- whep::run_typology_area_sensitivity(
    baseline = x$baseline,
    npp_ygpit = x$npp
  )
  expect_equal(
    out_at_one$n_specialized_livestock[
      out_at_one$source == "Josette" & out_at_one$area_basis == "uaa"
    ],
    0L
  )

  # LU_total = 6000.01 -> UAA density > 1.0 -> clears both Julia and Josette.
  b_over_one <- x$baseline |> dplyr::mutate(LU_total = 6000.01)
  out_over_one <- whep::run_typology_area_sensitivity(
    baseline = b_over_one,
    npp_ygpit = x$npp
  )
  expect_equal(
    out_over_one$n_specialized_livestock[
      out_over_one$source == "Josette" & out_over_one$area_basis == "uaa"
    ],
    1L
  )
})

test_that("UAA handles additive sub-rows, zero livestock, zero partial UAA, and NA classifier indicators", {
  x <- .uaa_alias_fixture()

  # Multiple rows of the same LandUse sum additively per polity-year.
  multi_lu <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2020, "Alicante", "Cropland", 1500,
    2020, "Alicante", "Cropland", 2500,
    2020, "Alicante", "Pasture_Shrubland", 0,
    2020, "Alicante", "Dehesa", 2000,
    2020, "Alicante", "Forest_high", 9000
  )
  uaa_sum <- whep:::.calculate_uaa_area(multi_lu)
  expect_equal(nrow(uaa_sum), 1L)
  expect_equal(uaa_sum$Area_ha_uaa, 6000)

  # Zero livestock (LU_total = 0, Livestock_density = 0) stays finite and 0.
  b_zero <- x$baseline |>
    dplyr::mutate(LU_total = 0, Livestock_density = 0)
  out_zero <- whep::run_typology_area_sensitivity(
    baseline = b_zero,
    npp_ygpit = multi_lu
  )
  expect_true(all(is.finite(out_zero$agreement_pct)))
  expect_true(all(out_zero$n_specialized_livestock == 0L))

  # NA in a non-density classifier column falls through cleanly without crash.
  b_na <- x$baseline |> dplyr::mutate(imported_feed_share = NA_real_)
  out_na <- whep::run_typology_area_sensitivity(
    baseline = b_na,
    npp_ygpit = x$npp
  )
  expect_equal(nrow(out_na), 4L)
  expect_true(all(out_na$n_specialized_livestock == 0L))
})

test_that("UAA agreement, density attachment, and polity helpers cover edge cases and abort paths", {
  x <- .uaa_alias_fixture()
  b2 <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    2000, "Huesca", "Specialized livestock systems (intensive)",
    2000, "Zaragoza", "Specialized livestock systems (extensive)"
  )

  # Reversed row order produces identical 100% agreement and counts both
  # specialized-livestock categories.
  agr_rev <- whep:::.compute_uaa_agreement(
    b2,
    b2[c(2L, 1L), ],
    "Julia",
    0.5,
    "uaa"
  )
  expect_equal(agr_rev$agreement_pct, 100)
  expect_equal(agr_rev$n_specialized_livestock, 2L)

  # Extra row in result or missing row from result aborts.
  b3 <- dplyr::bind_rows(
    b2,
    tibble::tibble(
      year = 2000,
      province_name = "Teruel",
      Typology_base = "Semi-natural agroecosystems"
    )
  )
  expect_error(
    whep:::.compute_uaa_agreement(b2, b3, "Julia", 0.5, "uaa"),
    class = "whep_uaa_missing_support"
  )
  expect_error(
    whep:::.compute_uaa_agreement(b3, b2, "Julia", 0.5, "uaa"),
    class = "whep_uaa_missing_support"
  )

  # Restricted provenance propagates from either baseline or result.
  b2_r <- whep::whep_carry_access(
    b2,
    tibble::tibble(data_access = "restricted")
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.compute_uaa_agreement(b2_r, b2, "Julia", 0.5, "uaa")
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.compute_uaa_agreement(b2, b2_r, "Julia", 0.5, "uaa")
    ),
    "restricted"
  )

  # Missing required columns and non-finite/negative livestock indicators abort.
  for (col in c(
    "year",
    "province_name",
    "Typology_base",
    "LU_total",
    "Livestock_density"
  )) {
    expect_error(
      whep::run_typology_area_sensitivity(
        baseline = dplyr::select(x$baseline, -dplyr::all_of(col)),
        npp_ygpit = x$npp
      ),
      class = "whep_uaa_missing_support"
    )
  }
  for (bad in c(NA_real_, NaN, -1, -Inf, Inf)) {
    expect_error(
      whep::run_typology_area_sensitivity(
        baseline = dplyr::mutate(x$baseline, LU_total = bad),
        npp_ygpit = x$npp
      ),
      class = "whep_uaa_missing_support"
    )
    expect_error(
      whep::run_typology_area_sensitivity(
        baseline = dplyr::mutate(x$baseline, Livestock_density = bad),
        npp_ygpit = x$npp
      ),
      class = "whep_uaa_missing_support"
    )
  }
  for (bad_yr in list(NA_real_, Inf, 2020.5, "2020")) {
    expect_error(
      whep::run_typology_area_sensitivity(
        baseline = x$baseline,
        npp_ygpit = dplyr::mutate(x$npp, Year = bad_yr)
      ),
      class = "whep_grafs_geography"
    )
  }

  # .uaa_polity_rows validates supplied codes, empty strings, NA, and 0-row frames.
  resolved <- whep:::.uaa_polity_rows(
    tibble::tibble(Year = 2020, Province_name = "Alicante")
  )
  valid_sup <- tibble::tibble(
    Year = 2020,
    Province_name = "Alicante",
    reporting_polity_code = resolved$reporting_polity_code,
    grafs_geography_key = "stale"
  )
  checked <- whep:::.uaa_polity_rows(valid_sup)
  expect_identical(
    checked$reporting_polity_code,
    resolved$reporting_polity_code
  )
  expect_false("grafs_geography_key" %in% names(checked))

  expect_error(
    whep:::.uaa_polity_rows(
      tibble::tibble(
        Year = 2020,
        Province_name = "Alicante",
        reporting_polity_code = NA_character_
      )
    ),
    class = "whep_uaa_unresolved_identity"
  )
  expect_error(
    whep:::.uaa_polity_rows(
      tibble::tibble(Year = 2020, Province_name = NA_character_)
    ),
    class = "whep_grafs_geography"
  )
  expect_error(
    whep:::.uaa_polity_rows(tibble::tibble(Year = 2020, Province_name = "")),
    class = "whep_grafs_geography"
  )

  empty_in <- whep::whep_carry_access(
    tibble::tibble(Year = numeric(0L), Province_name = character(0L)),
    tibble::tibble(data_access = "restricted")
  )
  empty_out <- whep:::.uaa_polity_rows(empty_in)
  expect_identical(nrow(empty_out), 0L)
  expect_identical(whep::whep_data_access(empty_out), "restricted")

  # Restricted provenance propagates from baseline (tbl, data.table, raw column).
  b_tbl_r <- whep::whep_carry_access(
    x$baseline,
    tibble::tibble(data_access = "restricted")
  )
  b_dt_r <- whep::whep_carry_access(
    data.table::as.data.table(x$baseline),
    tibble::tibble(data_access = "restricted")
  )
  b_col_r <- dplyr::mutate(x$baseline, data_access = "restricted")
  for (cand in list(b_tbl_r, b_dt_r, b_col_r)) {
    res <- whep::run_typology_area_sensitivity(
      baseline = cand,
      npp_ygpit = x$npp
    )
    expect_identical(whep::whep_data_access(res), "restricted")
  }
})

test_that("run_typology_area_sensitivity wires default readers offline when inputs are NULL", {
  x <- .uaa_alias_fixture()
  seen <- new.env(parent = emptyenv())
  seen$make_map <- NULL
  seen$alias <- NULL
  testthat::local_mocked_bindings(
    create_typologies_spain = function(n_prov_destiny = NULL, make_map = TRUE) {
      seen$make_map <- make_map
      x$baseline
    },
    whep_read_file = function(alias) {
      seen$alias <- alias
      x$npp
    },
    .package = "whep"
  )

  out <- whep::run_typology_area_sensitivity()
  expect_false(seen$make_map)
  expect_identical(seen$alias, "npp_ygpit")
  expect_identical(
    out,
    whep::run_typology_area_sensitivity(
      baseline = x$baseline,
      npp_ygpit = x$npp
    )
  )
})

test_that("run_typology_area_sensitivity aborts upfront when classifier columns are missing", {
  x <- .uaa_alias_fixture()
  classifier_cols <- c(
    "production_seminatural",
    "production_crops",
    "animal_ingestion",
    "synthetic_share",
    "crop_productivity",
    "imported_feed_share",
    "feed_from_seminatural_share",
    "local_feed_share",
    "Manure_share"
  )
  for (col in classifier_cols) {
    expect_error(
      whep::run_typology_area_sensitivity(
        baseline = dplyr::select(x$baseline, -dplyr::all_of(col)),
        npp_ygpit = x$npp
      ),
      class = "whep_uaa_missing_support"
    )
  }
})

test_that("UAA helpers handle factor columns and validate numeric LandUse and forest-only years", {
  x <- .uaa_alias_fixture()
  ref_area <- whep:::.calculate_uaa_area(x$npp)
  ref_sens <- whep::run_typology_area_sensitivity(
    baseline = x$baseline,
    npp_ygpit = x$npp
  )

  # Factor LandUse and Province_name resolve cleanly to identical output.
  npp_fac <- x$npp |>
    dplyr::mutate(
      LandUse = factor(.data$LandUse),
      Province_name = factor(.data$Province_name)
    )
  base_fac <- x$baseline |>
    dplyr::mutate(province_name = factor(.data$province_name))
  expect_identical(whep:::.calculate_uaa_area(npp_fac), ref_area)
  expect_identical(
    whep::run_typology_area_sensitivity(
      baseline = base_fac,
      npp_ygpit = npp_fac
    ),
    ref_sens
  )

  # Numeric LandUse or blank factor LandUse aborts cleanly.
  expect_error(
    whep:::.calculate_uaa_area(dplyr::mutate(x$npp, LandUse = 1)),
    class = "whep_uaa_missing_support"
  )
  expect_error(
    whep:::.calculate_uaa_area(dplyr::mutate(x$npp, LandUse = factor(""))),
    class = "whep_uaa_missing_support"
  )

  # Numeric or blank factor Province_name aborts with whep_grafs_geography.
  expect_error(
    whep:::.uaa_polity_rows(tibble::tibble(Year = 2020, Province_name = 1)),
    class = "whep_grafs_geography"
  )
  expect_error(
    whep:::.uaa_polity_rows(
      tibble::tibble(Year = 2020, Province_name = factor(""))
    ),
    class = "whep_grafs_geography"
  )

  # Forest-only npp_ygpit with fractional or missing Year must abort before UAA filter.
  forest_bad_yr <- x$npp |>
    dplyr::filter(.data$LandUse == "Forest_high") |>
    dplyr::mutate(Year = 2020.5)
  expect_error(
    whep:::.calculate_uaa_area(forest_bad_yr),
    class = "whep_grafs_geography"
  )
  forest_na_yr <- x$npp |>
    dplyr::filter(.data$LandUse == "Forest_high") |>
    dplyr::mutate(Year = NA_real_)
  expect_error(
    whep:::.calculate_uaa_area(forest_na_yr),
    class = "whep_grafs_geography"
  )
})
