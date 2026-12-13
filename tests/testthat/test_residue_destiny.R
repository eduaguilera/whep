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
