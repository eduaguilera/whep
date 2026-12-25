test_that("recovery_regional split is mass-conserving and feeds livestock", {
  x <- tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = "West Europe",
    region_un_sub = "Western Europe"
  )
  out <- whep::calculate_residue_destinies(x)
  testthat::expect_equal(
    out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t,
    100
  )
  testthat::expect_gt(out$residue_feed_dm_t, 0)
  testthat::expect_equal(out$method_residue_destiny, "recovery_regional")
})

test_that("shares method splits use/burn/soil and flags provisional", {
  x <- tibble::tibble(item_prod_code = "15", residue_dm_t = 100, year = 1950)
  out <- suppressWarnings(
    whep::calculate_residue_destinies(x, method = "shares")
  )
  sh <- whep::whep_coef_table("residue_shares")
  r <- sh[sh$item_prod_code == "15" & sh$year == 1950, ]
  testthat::expect_equal(out$residue_feed_dm_t, 100 * r$use_share)
  testthat::expect_true(out$residue_destiny_to_be_revised)
})

# whep#1138: residue feed availability has one derivation, the commodity
# balance's `feed` element for items 2105 and 2106, converted by the feed
# allocator. build_residue_feed_avail() was a second, unwired route with a
# different loss factor; it was added after v0.3.0 and never released, so it is
# removed rather than carried through a deprecation cycle.
test_that("residue feed availability has no second exported route", {
  testthat::expect_false(
    "build_residue_feed_avail" %in% getNamespaceExports("whep")
  )
  testthat::expect_false(
    exists("build_residue_feed_avail", envir = asNamespace("whep"))
  )
})

test_that("calculate_residue_destinies conserves mass with an unmatched region", {
  out <- suppressWarnings(
    whep::calculate_residue_destinies(tibble::tibble(
      item_prod_code = "15",
      residue_dm_t = 100,
      region_krausmann = "Nowhere",
      region_un_sub = "Nowhere"
    ))
  )
  testthat::expect_equal(
    out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t,
    100
  )
  testthat::expect_equal(out$residue_soil_dm_t, 100)
})

test_that("an unmatched recovery rate is reported, not passed off as zero", {
  # whep#1175. The mass balance is the check that CANNOT see this: the failed
  # lookup books every tonne to soil, so feed + burn + soil still equals the
  # residue exactly, no total moves, and 16.65 Gt left the commodity balance in
  # silence. The guard has to fire on the input the identity is happy with.
  unmatched <- tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = "Nowhere",
    region_un_sub = "Nowhere"
  )
  out <- suppressWarnings(whep::calculate_residue_destinies(unmatched))

  expect_supplied_guard(
    identity = isTRUE(all.equal(
      out$residue_feed_dm_t +
        out$residue_bedding_dm_t +
        out$residue_burn_dm_t +
        out$residue_soil_dm_t,
      100
    )),
    guard = whep::calculate_residue_destinies(unmatched),
    class = "whep_unmatched_recovery",
    condition = "warning"
  )
  testthat::expect_false(out$residue_recovery_matched)
})

test_that("a recovery rate the table gives as zero is not an unmatched one", {
  # 18 of the recovery table's 160 rows really are zero -- fodder crops in West
  # Europe is one -- and before whep#1175 that was the same value, through the
  # same `replace_na()`, as a lookup that found nothing. Item 638 is "Forage and
  # silage, rye grass", whose Krausmann category is "Fodder crops".
  out <- whep::calculate_residue_destinies(tibble::tibble(
    item_prod_code = "638",
    residue_dm_t = 100,
    region_krausmann = "West Europe",
    region_un_sub = "Western Europe"
  ))

  testthat::expect_true(out$residue_recovery_matched)
  testthat::expect_equal(out$residue_soil_dm_t, 100)
})

test_that("unmatched_recovery = 'abort' refuses to continue", {
  testthat::expect_error(
    whep::calculate_residue_destinies(
      tibble::tibble(
        item_prod_code = "15",
        residue_dm_t = 100,
        region_krausmann = "Nowhere",
        region_un_sub = "Nowhere"
      ),
      unmatched_recovery = "abort"
    ),
    class = "whep_unmatched_recovery"
  )
})

test_that("region-map guard rejects a krausmann label with two HANPP regions", {
  # The real regions_full map is 1:1, so calculate_residue_destinies works; the
  # guard exists so a future fan-out (one Krausmann label -> several HANPP
  # regions) aborts loudly instead of silently keeping the first (relates #170).
  fan_out <- tibble::tibble(
    input_region = c("Western Europe", "Western Europe"),
    recovery_region = c("West Europe", "North America and Oceania")
  )
  testthat::expect_error(
    whep:::.assert_unique_region_map(fan_out),
    "region_HANPP"
  )
  one_to_one <- tibble::tibble(
    input_region = c("Western Europe", "Eastern Asia"),
    recovery_region = c("West Europe", "East Asia")
  )
  testthat::expect_no_error(whep:::.assert_unique_region_map(one_to_one))
})

test_that("krausmann split accepts regions_full recovery labels", {
  out <- whep::calculate_residue_destinies(tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = "Western Europe",
    region_un_sub = "Western Europe"
  ))
  testthat::expect_gt(out$residue_feed_dm_t, 0)
  testthat::expect_gt(out$residue_burn_dm_t, 0)
  testthat::expect_equal(
    out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t,
    100
  )
})

## ---- The bedding destiny (whep#1005) --------------------------------------

.rd_bedding_input <- function() {
  tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = "Western Europe",
    region_un_sub = "Western Europe"
  )
}

test_that("bedding_fraction 0 under the fraction rule changes nothing", {
  bare <- whep::calculate_residue_destinies(
    .rd_bedding_input(),
    bedding = "fraction"
  )
  testthat::expect_equal(bare$residue_bedding_dm_t, 0)
  testthat::expect_equal(bare$residue_bedding_fraction, 0)
  testthat::expect_equal(bare$method_residue_bedding, "fraction")
})

test_that("bedding is carved out of the non-feed removed share only", {
  bare <- whep::calculate_residue_destinies(
    .rd_bedding_input(),
    bedding = "fraction"
  )
  bedded <- whep::calculate_residue_destinies(
    .rd_bedding_input(),
    bedding = "fraction",
    bedding_fraction = 0.3
  )
  # Feed and the on-field share are untouched: bedding never comes out of the
  # residue that stayed on the field (IPCC 2019 Vol. 4 Ch. 10 p. 10.95).
  testthat::expect_equal(bedded$residue_feed_dm_t, bare$residue_feed_dm_t)
  testthat::expect_equal(bedded$residue_soil_dm_t, bare$residue_soil_dm_t)
  testthat::expect_equal(
    bedded$residue_bedding_dm_t,
    0.3 * bare$residue_burn_dm_t
  )
  testthat::expect_equal(bedded$residue_burn_dm_t, 0.7 * bare$residue_burn_dm_t)
})

test_that("the four destinies still sum to the whole residue", {
  for (frac in c(0, 0.14, 0.5, 1)) {
    out <- whep::calculate_residue_destinies(
      .rd_bedding_input(),
      bedding = "fraction",
      bedding_fraction = frac
    )
    testthat::expect_equal(
      out$residue_feed_dm_t +
        out$residue_bedding_dm_t +
        out$residue_burn_dm_t +
        out$residue_soil_dm_t,
      100
    )
  }
})

test_that("the shares method carves bedding the same way", {
  x <- tibble::tibble(item_prod_code = "15", residue_dm_t = 100, year = 1950)
  for (rule in c("fraction", "wirsenius")) {
    out <- suppressWarnings(whep::calculate_residue_destinies(
      x,
      method = "shares",
      bedding = rule,
      bedding_fraction = if (rule == "fraction") 0.25 else 0
    ))
    testthat::expect_equal(
      out$residue_feed_dm_t +
        out$residue_bedding_dm_t +
        out$residue_burn_dm_t +
        out$residue_soil_dm_t,
      100
    )
  }
})

test_that("an out-of-range bedding fraction is refused", {
  bad_values <- list(-0.1, 1.5, NA_real_, c(0.1, 0.2), "0.1")
  for (bad in bad_values) {
    testthat::expect_error(
      whep::calculate_residue_destinies(
        .rd_bedding_input(),
        bedding = "fraction",
        bedding_fraction = bad
      ),
      "bedding_fraction"
    )
  }
})

## ---- The sourced bedding share (whep#1005) --------------------------------

test_that("bedding defaults to Wirsenius Table 3.21 on recovered straw", {
  bare <- whep::calculate_residue_destinies(
    .rd_bedding_input(),
    bedding = "fraction"
  )
  out <- whep::calculate_residue_destinies(.rd_bedding_input())
  recovered <- bare$residue_feed_dm_t + bare$residue_burn_dm_t
  # 270 Tg DM litter of 2700 generated - 530 not recovered (p. 126).
  testthat::expect_equal(out$residue_bedding_dm_t, recovered * 270 / 2170)
  testthat::expect_equal(out$residue_bedding_fraction, 270 / 2170)
  testthat::expect_equal(out$method_residue_bedding, "wirsenius")
  # The carve moves mass from the non-feed share only.
  testthat::expect_equal(out$residue_feed_dm_t, bare$residue_feed_dm_t)
  testthat::expect_equal(out$residue_soil_dm_t, bare$residue_soil_dm_t)
  testthat::expect_equal(
    out$residue_bedding_dm_t + out$residue_burn_dm_t,
    bare$residue_burn_dm_t
  )
})

test_that("the Wirsenius share sits on the printed distributed share", {
  # Table 3.21 prints litter as 14% of DISTRIBUTED straw; on the recovered
  # denominator with the thesis' 10% distribution loss that is 0.126. The
  # world totals give 0.124. A transcription slip would land far from both.
  share <- whep:::.wirsenius_bedding_share()
  testthat::expect_equal(share, 0.14 * 0.90, tolerance = 0.02)
  testthat::expect_equal(share, 270 / 1940 * 1940 / 2170)
})

test_that("only cereal straw beds under the Wirsenius rule", {
  # Cereals straw and stover is the only bedding material Wirsenius models.
  x <- tibble::tibble(
    item_prod_code = c("15", "27", "56", "79", "83", "236", "157"),
    residue_dm_t = 100,
    region_krausmann = "Western Europe",
    region_un_sub = "Western Europe"
  )
  out <- whep::calculate_residue_destinies(x)
  cereal <- out$item_prod_code %in% c("15", "27", "56", "79", "83")
  testthat::expect_true(all(out$residue_bedding_dm_t[cereal] > 0))
  testthat::expect_true(all(out$residue_bedding_dm_t[!cereal] == 0))
  testthat::expect_true(all(out$residue_bedding_fraction[!cereal] == 0))
})

test_that("bedding beyond the non-feed residue is capped, out loud", {
  out <- tibble::tibble(
    item_prod_code = "15",
    residue_feed_dm_t = 95,
    residue_burn_dm_t = 5,
    residue_soil_dm_t = 0
  )
  testthat::expect_warning(
    capped <- whep:::.residue_carve_bedding(out, "wirsenius", 0),
    class = "whep_bedding_capped"
  )
  testthat::expect_equal(capped$residue_bedding_dm_t, 5)
  testthat::expect_equal(capped$residue_burn_dm_t, 0)
})

test_that("a fraction passed with the Wirsenius rule is refused", {
  testthat::expect_error(
    whep::calculate_residue_destinies(
      .rd_bedding_input(),
      bedding_fraction = 0.3
    ),
    class = "whep_bedding_rule_conflict"
  )
})

test_that("recovery = selects the rate column and is recorded (whep#1163)", {
  # Item 157 is sugar beet: Wirsenius Table 3.17 gives 0.90 in every region,
  # the legacy table 0 in West Europe.
  beet <- tibble::tibble(
    item_prod_code = "157",
    residue_dm_t = 100,
    region_krausmann = "West Europe",
    region_un_sub = "Western Europe"
  )
  # The default is "wirsenius" since whep#1330 found the gross base inside
  # the dry-matter literature band; "legacy" stays selectable.
  wirsenius <- whep::calculate_residue_destinies(beet)
  legacy <- whep::calculate_residue_destinies(beet, recovery = "legacy")
  testthat::expect_equal(legacy$method_residue_recovery, "legacy")
  testthat::expect_equal(wirsenius$method_residue_recovery, "wirsenius")
  testthat::expect_equal(wirsenius$residue_soil_dm_t, 10)
  testthat::expect_equal(legacy$residue_soil_dm_t, 100)
  for (out in list(wirsenius, legacy)) {
    testthat::expect_equal(
      out$residue_feed_dm_t +
        out$residue_bedding_dm_t +
        out$residue_burn_dm_t +
        out$residue_soil_dm_t,
      100
    )
  }
  testthat::expect_error(
    whep::calculate_residue_destinies(beet, recovery = "krausmann"),
    class = "rlang_error"
  )
})

test_that("a category the source is silent on is the same in both variants", {
  # Item 176 is dry beans: Wirsenius models no residue for pulses, so the
  # Wirsenius variant keeps the legacy rate rather than inventing one.
  beans <- tibble::tibble(
    item_prod_code = "176",
    residue_dm_t = 100,
    region_krausmann = "East Asia",
    region_un_sub = "Eastern Asia"
  )
  testthat::expect_equal(
    whep::calculate_residue_destinies(beans)$residue_soil_dm_t,
    whep::calculate_residue_destinies(
      beans,
      recovery = "wirsenius"
    )$residue_soil_dm_t
  )
})

test_that("the shares method records no recovery variant", {
  x <- tibble::tibble(item_prod_code = "15", residue_dm_t = 100, year = 1950)
  out <- suppressWarnings(
    whep::calculate_residue_destinies(x, method = "shares")
  )
  testthat::expect_true(is.na(out$method_residue_recovery))
})

test_that("recovery rates follow Wirsenius's region membership (whep#1430)", {
  # The rates are Wirsenius (2000) Table 3.17, keyed on his eight regions.
  # The HANPP label files Russia and Southeast Asia under South & Central
  # Asia (cereal rate 0.90); Wirsenius Table 3.1 has them in East Europe
  # (0.75) and East Asia (0.80).
  wheat <- tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = c(
      "Central Asia and Russian Federation",
      "Southeastern Asia",
      "Southern Asia"
    ),
    region_un_sub = c("Eastern Europe", "South-eastern Asia", "Southern Asia")
  )
  rates <- whep::whep_coef_table("residue_recovery")
  rate <- function(region) {
    rates$recovery_rates_wirsenius[
      rates$cat_krausmann == "Wheat, other cereals" &
        rates$region_krausmann == region
    ]
  }

  out <- whep::calculate_residue_destinies(wheat)

  testthat::expect_equal(
    out$residue_soil_dm_t,
    100 *
      (1 -
        c(
          rate("East Europe"),
          rate("East Asia"),
          rate("South and Central Asia")
        ))
  )
  testthat::expect_equal(
    out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t,
    rep(100, 3)
  )
})

# Since whep#1005 bedding is carved out of the recovered residue too, so the
# recovered residue is all three of feed, bedding and burn.
feed_share_of_recovered <- function(out) {
  out$residue_feed_dm_t /
    (out$residue_feed_dm_t + out$residue_bedding_dm_t + out$residue_burn_dm_t)
}

test_that("feed_share = 'wirsenius' reads Table 3.20 on Wirsenius's regions", {
  # Wheat straw. Indonesia is East Asia in Wirsenius Table 3.1 (feed 0.30 of
  # the distributed straw), India is South & Central Asia (0.80), France is
  # West Europe (0.05). Distributed is 90% of recovered, so the share of
  # recovered residue fed is 0.27, 0.72 and 0.045. HANPP files Indonesia
  # with India: keyed on HANPP, Indonesia would read 0.72.
  wheat <- tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = c(
      "Southeastern Asia",
      "Southern Asia",
      "Western Europe"
    ),
    region_un_sub = c("South-eastern Asia", "Southern Asia", "Western Europe")
  )
  out <- whep::calculate_residue_destinies(wheat, feed_share = "wirsenius")
  testthat::expect_equal(feed_share_of_recovered(out), c(0.27, 0.72, 0.045))
  testthat::expect_equal(out$method_residue_feed, rep("wirsenius", 3))
  testthat::expect_equal(
    out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t,
    rep(100, 3)
  )
  testthat::expect_false("region_wirsenius" %in% names(out))
})

test_that("feed_share moves feed against burn, never the soil return", {
  wheat <- tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = "Southern Asia",
    region_un_sub = "Southern Asia"
  )
  legacy <- whep::calculate_residue_destinies(wheat, feed_share = "legacy")
  wirsenius <- whep::calculate_residue_destinies(
    wheat,
    feed_share = "wirsenius"
  )
  testthat::expect_equal(legacy$residue_soil_dm_t, wirsenius$residue_soil_dm_t)
  testthat::expect_equal(
    legacy$residue_feed_dm_t + legacy$residue_burn_dm_t,
    wirsenius$residue_feed_dm_t + wirsenius$residue_burn_dm_t
  )
  # The legacy Southern Asia fraction is 0.45; Table 3.20 gives 0.72.
  testthat::expect_equal(feed_share_of_recovered(legacy), 0.45)
  testthat::expect_equal(legacy$method_residue_feed, "legacy")
  testthat::expect_error(
    whep::calculate_residue_destinies(wheat, feed_share = "smil"),
    class = "rlang_error"
  )
})

test_that("a category Table 3.20 omits keeps the legacy fraction, stamped", {
  # Item 176 is dry beans: Wirsenius models no pulse residue, so there is no
  # Table 3.20 row and the legacy Eastern Asia fraction (0.3) stays. The row
  # must say so rather than pass the legacy number off as Wirsenius's.
  beans <- tibble::tibble(
    item_prod_code = "176",
    residue_dm_t = 100,
    region_krausmann = "Eastern Asia",
    region_un_sub = "Eastern Asia"
  )
  out <- whep::calculate_residue_destinies(beans, feed_share = "wirsenius")
  testthat::expect_equal(feed_share_of_recovered(out), 0.3)
  testthat::expect_equal(out$method_residue_feed, "legacy")
})

test_that("the shares method records no feed-share variant", {
  x <- tibble::tibble(item_prod_code = "15", residue_dm_t = 100, year = 1950)
  out <- suppressWarnings(
    whep::calculate_residue_destinies(x, method = "shares")
  )
  testthat::expect_true(is.na(out$method_residue_feed))
})

test_that("calculate_residue_destinies resolves polity_code via polity_regions", {
  pol_in <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~residue_dm_t,
    "ESP-1800-2025", "15",            100,
    "IND-1949-2025", "15",            200,
    "BRA-1909-2025", "56",            150
  )
  pr <- whep::polity_regions
  idx <- match(pol_in$polity_code, pr$polity_code)
  reg_in <- tibble::tibble(
    item_prod_code = pol_in$item_prod_code,
    residue_dm_t = pol_in$residue_dm_t,
    region_krausmann = pr$region_krausmann[idx],
    region_un_sub = pr$region_un_sub[idx]
  )

  out_pol <- whep::calculate_residue_destinies(pol_in)
  out_reg <- whep::calculate_residue_destinies(reg_in)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_equal(out_pol$residue_feed_dm_t, out_reg$residue_feed_dm_t)
  testthat::expect_equal(
    out_pol$residue_bedding_dm_t,
    out_reg$residue_bedding_dm_t
  )
  testthat::expect_equal(out_pol$residue_burn_dm_t, out_reg$residue_burn_dm_t)
  testthat::expect_equal(out_pol$residue_soil_dm_t, out_reg$residue_soil_dm_t)
  testthat::expect_equal(
    out_pol$residue_feed_dm_t +
      out_pol$residue_bedding_dm_t +
      out_pol$residue_burn_dm_t +
      out_pol$residue_soil_dm_t,
    pol_in$residue_dm_t
  )
})

test_that("calculate_residue_destinies matches across polity_code, reporting_polity_code, and legacy area_code", {
  pol_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~residue_dm_t,
    2010L, "ESP-1800-2025", "15",            100,
    2010L, "IND-1949-2025", "15",            200,
    2000L, "RUS-1991-2014", "15",            150
  )
  rep_in <- dplyr::rename(pol_in, reporting_polity_code = "polity_code")
  area_in <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~residue_dm_t,
    2010L, 203L,       "15",            100,
    2010L, 100L,       "15",            200,
    2000L, 185L,       "15",            150
  )

  out_pol <- whep::calculate_residue_destinies(pol_in)
  out_rep <- whep::calculate_residue_destinies(rep_in)
  out_area <- whep::calculate_residue_destinies(area_in)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_rep))
  for (col in c(
    "residue_feed_dm_t",
    "residue_bedding_dm_t",
    "residue_burn_dm_t",
    "residue_soil_dm_t"
  )) {
    testthat::expect_equal(out_pol[[col]], out_rep[[col]])
    testthat::expect_equal(out_pol[[col]], out_area[[col]])
  }

  # All-NA unresolved polity_code rows stay visible via unmatched warning
  na_pol <- tibble::tibble(
    year = 2010L,
    polity_code = NA_character_,
    item_prod_code = "15",
    residue_dm_t = 50
  )
  testthat::expect_warning(
    out_na <- whep::calculate_residue_destinies(na_pol),
    class = "whep_unmatched_recovery"
  )
  testthat::expect_equal(out_na$residue_soil_dm_t, 50)
  testthat::expect_false(out_na$residue_recovery_matched)
})

test_that("calculate_residue_destinies handles empty frames and multi-row mixed inputs cleanly", {
  empty_reg <- whep::calculate_residue_destinies(tibble::tibble(
    item_prod_code = character(),
    residue_dm_t = double(),
    region_krausmann = character(),
    region_un_sub = character()
  ))
  testthat::expect_identical(nrow(empty_reg), 0L)
  testthat::expect_true(is.null(attr(empty_reg, ".internal.selfref")))
  testthat::expect_identical(typeof(empty_reg$residue_feed_dm_t), "double")
  testthat::expect_identical(
    typeof(empty_reg$residue_recovery_matched),
    "logical"
  )
  testthat::expect_identical(
    typeof(empty_reg$method_residue_feed),
    "character"
  )

  # Mixed cereal, pulse (legacy feed fallback), USSR NA sub-region override,
  # and unmatched region conserve mass on every row without losing attributes.
  mixed <- tibble::tribble(
    ~item_prod_code, ~residue_dm_t, ~region_krausmann,       ~region_un_sub,
    "15",            100,           "Western Europe",        "Western Europe",
    "176",           200,           "Eastern Asia",          "Eastern Asia",
    "15",            300,           "South and Central Asia", NA_character_,
    "15",            50,            "Nowhere",               "Nowhere"
  )
  out <- suppressWarnings(whep::calculate_residue_destinies(mixed))
  testthat::expect_true(is.null(attr(out, ".internal.selfref")))
  testthat::expect_equal(
    out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t,
    mixed$residue_dm_t
  )
  testthat::expect_identical(
    out$region_krausmann,
    c("West Europe", "East Asia", "East Europe", "Nowhere")
  )
  testthat::expect_identical(
    out$method_residue_feed,
    c("wirsenius", "legacy", "wirsenius", "legacy")
  )
  testthat::expect_identical(
    out$residue_recovery_matched,
    c(TRUE, TRUE, TRUE, FALSE)
  )
})

# ---- Additional offline invariants and edge cases ----

test_that("all mapped Krausmann categories x Wirsenius regions conserve mass and stay non-negative", {
  rec <- whep::whep_coef_table("residue_recovery")
  ipf <- whep::items_prod_full
  cats <- unique(rec$cat_krausmann)
  regs <- unique(rec$region_krausmann)
  cat_items <- vapply(
    cats,
    function(ct) {
      m <- ipf$item_prod_code[
        !is.na(ipf$Cat_Krausmann) & ipf$Cat_Krausmann == ct
      ]
      if (length(m) == 0L) NA_character_ else as.character(m[[1L]])
    },
    character(1L)
  )
  mapped <- !is.na(cat_items)
  testthat::expect_gte(sum(mapped), 18L)

  grid <- tidyr::expand_grid(
    cat = cats[mapped],
    region_krausmann = regs
  ) |>
    dplyr::mutate(
      item_prod_code = unname(cat_items[.data$cat]),
      region_un_sub = "Western Europe",
      residue_dm_t = 100
    )

  for (rv in c("wirsenius", "legacy")) {
    for (fs in c("wirsenius", "legacy")) {
      for (bd in c("wirsenius", "fraction")) {
        bf <- if (bd == "fraction") 0.3 else 0
        out <- suppressWarnings(whep::calculate_residue_destinies(
          grid,
          recovery = rv,
          feed_share = fs,
          bedding = bd,
          bedding_fraction = bf
        ))
        total <- out$residue_feed_dm_t +
          out$residue_bedding_dm_t +
          out$residue_burn_dm_t +
          out$residue_soil_dm_t
        testthat::expect_equal(total, grid$residue_dm_t, tolerance = 1e-12)
        testthat::expect_true(all(out$residue_feed_dm_t >= 0))
        testthat::expect_true(all(out$residue_bedding_dm_t >= 0))
        testthat::expect_true(all(out$residue_burn_dm_t >= 0))
        testthat::expect_true(all(out$residue_soil_dm_t >= 0))
        testthat::expect_true(all(out$residue_recovery_matched))
      }
    }
  }

  # Scaling linearity and zero-residue identity (no spurious bedding warning).
  out_1x <- whep::calculate_residue_destinies(grid)
  out_2x <- whep::calculate_residue_destinies(
    dplyr::mutate(grid, residue_dm_t = .data$residue_dm_t * 2)
  )
  for (col in c(
    "residue_feed_dm_t",
    "residue_bedding_dm_t",
    "residue_burn_dm_t",
    "residue_soil_dm_t"
  )) {
    testthat::expect_equal(out_2x[[col]], 2 * out_1x[[col]], tolerance = 1e-12)
  }

  testthat::expect_no_warning(
    out_0 <- whep::calculate_residue_destinies(
      dplyr::mutate(grid, residue_dm_t = 0)
    )
  )
  testthat::expect_true(all(out_0$residue_feed_dm_t == 0))
  testthat::expect_true(all(out_0$residue_bedding_dm_t == 0))
  testthat::expect_true(all(out_0$residue_burn_dm_t == 0))
  testthat::expect_true(all(out_0$residue_soil_dm_t == 0))
})

test_that("bedding_fraction sweep is monotone and transfers only burn to bedding", {
  fracs <- c(0, 0.1, 0.25, 0.5, 0.75, 1)
  runs <- lapply(fracs, function(f) {
    whep::calculate_residue_destinies(
      .rd_bedding_input(),
      bedding = "fraction",
      bedding_fraction = f
    )
  })
  beds <- vapply(runs, function(r) r$residue_bedding_dm_t, numeric(1L))
  burns <- vapply(runs, function(r) r$residue_burn_dm_t, numeric(1L))
  feeds <- vapply(runs, function(r) r$residue_feed_dm_t, numeric(1L))
  soils <- vapply(runs, function(r) r$residue_soil_dm_t, numeric(1L))

  testthat::expect_true(all(diff(beds) > 0))
  testthat::expect_true(all(diff(burns) < 0))
  testthat::expect_equal(diff(beds), -diff(burns), tolerance = 1e-12)
  testthat::expect_equal(feeds, rep(feeds[[1L]], length(fracs)))
  testthat::expect_equal(soils, rep(soils[[1L]], length(fracs)))
  testthat::expect_equal(burns[[length(fracs)]], 0, tolerance = 1e-12)

  # Integer 0L is accepted with wirsenius; non-finite and empty are refused.
  testthat::expect_no_error(
    whep::calculate_residue_destinies(
      .rd_bedding_input(),
      bedding = "wirsenius",
      bedding_fraction = 0L
    )
  )
  for (bad in list(Inf, -Inf, NaN, numeric(0L), TRUE)) {
    testthat::expect_error(
      whep::calculate_residue_destinies(
        .rd_bedding_input(),
        bedding = "fraction",
        bedding_fraction = bad
      ),
      "bedding_fraction"
    )
  }
})

test_that("shares method conserves mass across full table, rescaling, unmatched, and 0 rows", {
  sh <- whep::whep_coef_table("residue_shares")
  full_in <- tibble::tibble(
    item_prod_code = sh$item_prod_code,
    year = sh$year,
    residue_dm_t = 100
  )
  for (bd in c("wirsenius", "fraction")) {
    out <- suppressWarnings(whep::calculate_residue_destinies(
      full_in,
      method = "shares",
      bedding = bd,
      bedding_fraction = if (bd == "fraction") 0.2 else 0
    ))
    tot <- out$residue_feed_dm_t +
      out$residue_bedding_dm_t +
      out$residue_burn_dm_t +
      out$residue_soil_dm_t
    testthat::expect_equal(tot, full_in$residue_dm_t, tolerance = 1e-12)
    testthat::expect_true(all(out$residue_feed_dm_t >= 0))
    testthat::expect_true(all(out$residue_bedding_dm_t >= 0))
    testthat::expect_true(all(out$residue_burn_dm_t >= 0))
    testthat::expect_true(all(out$residue_soil_dm_t >= 0))
  }

  # Out-of-range use_share + burn_share > 1 rescales proportionally to sum to 1.
  scaled <- testthat::with_mocked_bindings(
    suppressWarnings(whep::calculate_residue_destinies(
      tibble::tibble(item_prod_code = 15L, residue_dm_t = 100, year = 1950L),
      method = "shares",
      bedding = "fraction",
      bedding_fraction = 0
    )),
    whep_coef_table = function(name) {
      tibble::tibble(
        item_prod_code = "15",
        year = 1950L,
        use_share = 0.75,
        burn_share = 0.75
      )
    },
    .package = "whep"
  )
  testthat::expect_identical(scaled$item_prod_code, "15")
  testthat::expect_equal(scaled$residue_feed_dm_t, 50, tolerance = 1e-12)
  testthat::expect_equal(scaled$residue_burn_dm_t, 50, tolerance = 1e-12)
  testthat::expect_equal(scaled$residue_soil_dm_t, 0, tolerance = 1e-12)

  # Unmatched (item_prod_code, year) books 100% to soil.
  unm <- suppressWarnings(whep::calculate_residue_destinies(
    tibble::tibble(item_prod_code = "999999", residue_dm_t = 80, year = 1850L),
    method = "shares"
  ))
  testthat::expect_equal(unm$residue_feed_dm_t, 0)
  testthat::expect_equal(unm$residue_bedding_dm_t, 0)
  testthat::expect_equal(unm$residue_burn_dm_t, 0)
  testthat::expect_equal(unm$residue_soil_dm_t, 80)

  # 0-row shares input returns a typed 0-row tibble.
  x0 <- tibble::tibble(
    item_prod_code = character(),
    residue_dm_t = numeric(),
    year = integer()
  )
  out0 <- suppressWarnings(whep::calculate_residue_destinies(
    x0,
    method = "shares"
  ))
  testthat::expect_equal(nrow(out0), 0L)
  testthat::expect_identical(typeof(out0$residue_feed_dm_t), "double")
  testthat::expect_identical(
    typeof(out0$residue_destiny_to_be_revised),
    "logical"
  )
  testthat::expect_identical(typeof(out0$method_residue_destiny), "character")
})

test_that("validation guards, partial regions, NA/NaN, duplicates, and restricted provenance hold", {
  # Missing required columns and invalid arguments abort cleanly.
  testthat::expect_error(
    whep::calculate_residue_destinies(tibble::tibble(residue_dm_t = 100)),
    "item_prod_code"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(tibble::tibble(item_prod_code = "15")),
    "residue_dm_t"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      tibble::tibble(item_prod_code = "15", residue_dm_t = 100),
      method = "shares"
    ),
    "year"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      tibble::tibble(item_prod_code = "15", residue_dm_t = 100)
    ),
    "region_krausmann"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(.rd_bedding_input(), method = "other"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(
      .rd_bedding_input(),
      unmatched_recovery = "ignore"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_residue_destinies(.rd_bedding_input(), bedding = "other"),
    class = "rlang_error"
  )

  # Unknown item_prod_code with a valid region triggers unmatched_recovery.
  unk_item <- tibble::tibble(
    item_prod_code = "999999",
    residue_dm_t = 100,
    region_krausmann = "Western Europe",
    region_un_sub = "Western Europe"
  )
  testthat::expect_warning(
    out_unk <- whep::calculate_residue_destinies(unk_item),
    class = "whep_unmatched_recovery"
  )
  testthat::expect_false(out_unk$residue_recovery_matched)
  testthat::expect_equal(out_unk$residue_soil_dm_t, 100)
  testthat::expect_error(
    whep::calculate_residue_destinies(unk_item, unmatched_recovery = "abort"),
    class = "whep_unmatched_recovery"
  )

  # Partial region column + polity_code fills only the missing region column.
  partial <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    residue_dm_t = 100,
    region_krausmann = "Western Europe"
  )
  out_part <- whep::calculate_residue_destinies(partial)
  testthat::expect_true(out_part$residue_recovery_matched)
  testthat::expect_identical(out_part$region_un_sub, "Southern Europe")

  # Duplicate rows preserve row count and exact values; NA/NaN propagate.
  dup_in <- dplyr::bind_rows(.rd_bedding_input(), .rd_bedding_input())
  out_dup <- whep::calculate_residue_destinies(dup_in)
  testthat::expect_equal(nrow(out_dup), 2L)
  testthat::expect_equal(out_dup[1L, ], out_dup[2L, ])

  na_in <- tibble::tibble(
    item_prod_code = c("15", "15"),
    residue_dm_t = c(NA_real_, NaN),
    region_krausmann = c("Western Europe", "Western Europe"),
    region_un_sub = c("Western Europe", "Western Europe")
  )
  out_na <- whep::calculate_residue_destinies(na_in)
  testthat::expect_true(all(is.na(out_na$residue_feed_dm_t)))
  testthat::expect_true(all(is.na(out_na$residue_bedding_dm_t)))
  testthat::expect_true(all(is.na(out_na$residue_burn_dm_t)))
  testthat::expect_true(all(is.na(out_na$residue_soil_dm_t)))

  # Empty region helper returns length-0 character.
  testthat::expect_identical(
    whep:::.residue_recovery_region(character(0L)),
    character(0L)
  )

  # Restricted provenance propagates through recovery_regional and shares.
  rec_r <- .rd_bedding_input()
  attr(rec_r, "whep_access") <- "restricted"
  rec_r <- whep::whep_carry_access(rec_r)
  out_rec_r <- whep::calculate_residue_destinies(rec_r)
  testthat::expect_identical(whep::whep_data_access(out_rec_r), "restricted")
  testthat::expect_s3_class(out_rec_r, "whep_restricted_tbl")

  sh_r <- tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    year = 1950L
  )
  attr(sh_r, "whep_access") <- "restricted"
  sh_r <- whep::whep_carry_access(sh_r)
  out_sh_r <- suppressWarnings(whep::calculate_residue_destinies(
    sh_r,
    method = "shares"
  ))
  testthat::expect_identical(whep::whep_data_access(out_sh_r), "restricted")
  testthat::expect_s3_class(out_sh_r, "whep_restricted_tbl")
})

# ---- Regression tests for W666 mechanical bugs (Bugs 11, 12, 13) ----

test_that("calculate_residue_destinies strips data.table selfref without mutating input", {
  dt_rec <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    residue_dm_t = 100
  )
  attr(dt_rec, "whep_access") <- "restricted"
  dt_rec <- whep::whep_carry_access(dt_rec)
  out_rec <- whep::calculate_residue_destinies(dt_rec)
  testthat::expect_s3_class(out_rec, "tbl_df")
  testthat::expect_null(attr(out_rec, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(out_rec), "restricted")
  testthat::expect_false("region_krausmann" %in% names(dt_rec))

  dt_sh <- data.table::data.table(
    item_prod_code = "15",
    residue_dm_t = 100,
    year = 1950L
  )
  attr(dt_sh, "whep_access") <- "restricted"
  dt_sh <- whep::whep_carry_access(dt_sh)
  out_sh <- suppressWarnings(
    whep::calculate_residue_destinies(dt_sh, method = "shares")
  )
  testthat::expect_s3_class(out_sh, "tbl_df")
  testthat::expect_null(attr(out_sh, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(out_sh), "restricted")
})

test_that("shares method preserves caller share columns and keeps soil non-negative", {
  caller <- tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = 100,
    year = 1950L,
    use_share = 0.5,
    burn_share = 0.25,
    removed_scale = 99
  )
  out_col <- suppressWarnings(
    whep::calculate_residue_destinies(caller, method = "shares")
  )
  testthat::expect_identical(out_col$use_share, 0.5)
  testthat::expect_identical(out_col$burn_share, 0.25)
  testthat::expect_identical(out_col$removed_scale, 99)
  testthat::expect_equal(
    out_col$residue_feed_dm_t +
      out_col$residue_bedding_dm_t +
      out_col$residue_burn_dm_t +
      out_col$residue_soil_dm_t,
    100,
    tolerance = 1e-12
  )

  # Non-dyadic use_share + burn_share > 1 must never yield negative soil dust.
  out_nd <- testthat::with_mocked_bindings(
    suppressWarnings(whep::calculate_residue_destinies(
      tibble::tibble(item_prod_code = "15", residue_dm_t = 100, year = 1950L),
      method = "shares",
      bedding = "fraction",
      bedding_fraction = 0
    )),
    whep_coef_table = function(name) {
      tibble::tibble(
        item_prod_code = "15",
        year = 1950L,
        use_share = 0.8,
        burn_share = 0.6
      )
    },
    .package = "whep"
  )
  testthat::expect_gte(out_nd$residue_soil_dm_t, 0)
  testthat::expect_identical(out_nd$residue_soil_dm_t, 0)
  testthat::expect_equal(
    out_nd$residue_feed_dm_t +
      out_nd$residue_bedding_dm_t +
      out_nd$residue_burn_dm_t +
      out_nd$residue_soil_dm_t,
    100,
    tolerance = 1e-12
  )
})

test_that("negative and infinite residue_dm_t abort cleanly without NaN or spurious warning", {
  base_x <- .rd_bedding_input()
  for (bad_dm in c(-100, Inf, -Inf)) {
    bad_x <- dplyr::mutate(base_x, residue_dm_t = bad_dm)
    testthat::expect_error(
      whep::calculate_residue_destinies(bad_x, bedding = "wirsenius"),
      class = "whep_invalid_residue_dm"
    )
    testthat::expect_error(
      whep::calculate_residue_destinies(
        bad_x,
        bedding = "fraction",
        bedding_fraction = 0
      ),
      class = "whep_invalid_residue_dm"
    )
    testthat::expect_error(
      suppressWarnings(whep::calculate_residue_destinies(
        tibble::tibble(
          item_prod_code = "15",
          residue_dm_t = bad_dm,
          year = 1950L
        ),
        method = "shares"
      )),
      class = "whep_invalid_residue_dm"
    )
  }
})
