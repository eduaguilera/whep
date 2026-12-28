# Muffle only the unconditional crosswalk gap warning ("GLEAM cannot classify")
# so unexpected warnings still fail loudly in tests.
.muffle_gleam_gap_warn <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl("GLEAM cannot classify", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# USA (USA-1959-2025) production: carcass tonnes per meat group plus the
# slaughtered head counts used to attribute each group to its live-animal
# sectors. iso3 USA resolves to GLEAM energy factors for every meat species.
.energy_prod_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes",            1e7,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", 3e7,
    2000L, "USA-1959-2025", 946L,           "slaughtered_heads", 1e6,
    2000L, "USA-1959-2025", 2732L,          "tonnes",            2e5,
    2000L, "USA-1959-2025", 976L,           "slaughtered_heads", 5e6,
    2000L, "USA-1959-2025", 1016L,          "slaughtered_heads", 1e6,
    2000L, "USA-1959-2025", 2733L,          "tonnes",            7e6,
    2000L, "USA-1959-2025", 1049L,          "slaughtered_heads", 9e7,
    2000L, "USA-1959-2025", 1051L,          "slaughtered_heads", 1e7,
    2000L, "USA-1959-2025", 2734L,          "tonnes",            1.5e7,
    2000L, "USA-1959-2025", 1053L,          "slaughtered_heads", 8e9
  )
}

testthat::test_that("example has the expected structure", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_energy_co2_extension(example = TRUE)

  pointblank::expect_col_exists(
    result,
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_energy")
  )
  pointblank::expect_col_vals_gt(result, "impact_u", 0)
  testthat::expect_true(all(result$method_energy == "GLEAM_3.0_energy_meat"))
})

testthat::test_that("output is keyed by the meat live-animal sectors", {
  testthat::skip_if_not_installed("pointblank")
  result <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_prod_fixture())
    )
  )

  pointblank::expect_col_exists(
    result,
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_energy")
  )
  testthat::expect_false("area_code" %in% names(result))
  testthat::expect_setequal(
    result$item_cbs_code,
    c(961L, 946L, 976L, 1016L, 1049L, 1051L, 1053L)
  )
  testthat::expect_true(all(result$impact_u > 0))
  testthat::expect_false(any(is.na(result$impact_u)))
  testthat::expect_true(all(result$method_energy == "GLEAM_3.0_energy_meat"))
})

testthat::test_that("milk and egg sectors get no energy CO2 (meat only)", {
  prod <- .energy_prod_fixture() |>
    dplyr::bind_rows(
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
        2000L, "USA-1959-2025", 960L,           "slaughtered_heads", 5e6,
        2000L, "USA-1959-2025", 1052L,          "slaughtered_heads", 1e8
      )
    )
  result <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = prod)
    )
  )

  testthat::expect_false(any(result$item_cbs_code %in% c(960L, 1052L)))
})

testthat::test_that("emissions scale linearly with carcass production", {
  base <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_prod_fixture())
    )
  )
  doubled <- .energy_prod_fixture() |>
    dplyr::mutate(
      value = dplyr::if_else(unit == "tonnes", value * 2, value)
    )
  result <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = doubled)
    )
  )

  joined <- dplyr::inner_join(
    base,
    result,
    by = c("year", "polity_code", "item_cbs_code"),
    suffix = c("_base", "_double")
  )
  testthat::expect_equal(joined$impact_u_double, joined$impact_u_base * 2)
})

testthat::test_that("a group is split across its sectors by slaughtered heads", {
  result <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_prod_fixture())
    )
  )

  cattle <- result$impact_u[result$item_cbs_code == 961L]
  buffalo <- result$impact_u[result$item_cbs_code == 946L]
  # Same group factor and dressing, so the ratio is the head-count ratio (30:1).
  testthat::expect_equal(cattle / buffalo, 30)
})

# Spain (ESP-1800-2025) alongside the USA (USA-1959-2025), in two years, so
# every meat group recurs on both sides of the group -> sector fan-out. Both
# polities are classified by GLEAM, so neither is reported as unpriced meat.
.energy_multi_area_fixture <- function() {
  both <- .energy_prod_fixture() |>
    dplyr::bind_rows(
      dplyr::mutate(.energy_prod_fixture(), polity_code = "ESP-1800-2025")
    )
  dplyr::bind_rows(both, dplyr::mutate(both, year = 2001L))
}

testthat::test_that("the sector fan-out is not reported as unexpected", {
  # The join is many-to-many by design, so only the extension's own warnings
  # (unpriced meat, missing slaughter shares) should ever reach a caller.
  .muffle_gleam_gap_warn(
    testthat::expect_no_warning(
      result <- whep::build_energy_co2_extension(
        data = list(primary_prod = .energy_multi_area_fixture())
      ),
      class = "dplyr_warning_join_relationship_many_to_many"
    )
  )

  # The fan-out spreads each group without duplicating an output key...
  testthat::expect_equal(
    nrow(dplyr::distinct(result, year, polity_code, item_cbs_code)),
    nrow(result)
  )
  # ...and it leaves each country-year exactly where it was on its own.
  single <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_prod_fixture())
    )
  )
  usa_2000 <- dplyr::filter(
    result,
    year == 2000L,
    polity_code == "USA-1959-2025"
  )
  testthat::expect_equal(nrow(usa_2000), nrow(single))
  testthat::expect_equal(sum(usa_2000$impact_u), sum(single$impact_u))
})

testthat::test_that("areas GLEAM cannot classify are named, not dropped mutely", {
  # `gleam_geographic_hierarchy` is the country universe of the whole extension,
  # so an area with no row there gets no grouping, hence no `ef_total`, and the
  # intensity join in `.energy_co2e_by_group()` used to discard its production
  # without a word: a Tuvalu-only (area 227) build returned zero rows and raised
  # nothing. Tuvalu is the sharpest case because `.energy_ldc_iso3()` asserts TUV
  # is least-developed, i.e. the file claims a GLEAM grouping for a country the
  # table it joins against cannot represent. The two names are asserted rather
  # than only the count: whep#415 needs to know WHICH areas to resolve, and the
  # list moves with the crosswalk (Bermuda, Guam and Palau were in it until they
  # were folded into FABIO bucket 999, so they no longer report as themselves).
  testthat::expect_warning(
    hierarchy <- .energy_hierarchy(),
    "GLEAM cannot classify"
  )
  # The warning is a statement about the crosswalk, not about any one build, so
  # under the default it must not change what the country universe contains.
  testthat::expect_setequal(hierarchy$iso3, gleam_geographic_hierarchy$iso3)

  areas <- testthat::capture_warnings(.energy_hierarchy())
  gaps <- .areas_gleam_cannot_group()
  testthat::expect_true(all(c("Nauru", "Tuvalu") %in% gaps$polity_name))
  testthat::expect_match(areas, "Tuvalu", all = FALSE)
})

testthat::test_that("former RoW members carry their own polity in gap detection", {
  gaps <- .energy_self_reporting_gaps()
  testthat::expect_true(all(c("BMU", "GUM", "PLW") %in% gaps$iso3))
})

testthat::test_that("Bermuda, Guam and Palau are grouped like their peers", {
  rows <- .energy_self_reporting_gaps() |>
    dplyr::filter(.data$iso3 %in% c("BMU", "GUM", "PLW"))

  testthat::expect_equal(nrow(rows), 5L)
  testthat::expect_setequal(rows$iso3, c("BMU", "GUM", "PLW"))
  testthat::expect_false(any(rows$polity_type == "aggregate"))
  testthat::expect_false(any(rows$continent == "World"))
  testthat::expect_true(all(
    .energy_gleam_continent(rows$continent) %in% .energy_scheme_continents()
  ))

  live <- .areas_gleam_cannot_group()$iso3
  testthat::expect_true(all(c("BMU", "GUM", "PLW") %in% live))
  testthat::expect_false("GUM" %in% .energy_dissolved_areas()$iso3)

  grouped <- suppressMessages(.energy_hierarchy("polity_region"))
  testthat::expect_true(all(c("BMU", "GUM", "PLW") %in% grouped$iso3))

  historical <- suppressMessages(.energy_hierarchy("historical_region"))
  testthat::expect_false("PCI" %in% historical$iso3)
  testthat::expect_equal(nrow(.energy_dissolved_rows()), 6L)
})

testthat::test_that("unfolded former RoW territories appear in energy grouping gaps", {
  gaps <- .areas_gleam_cannot_group()
  dissolved <- .energy_dissolved_areas()
  testthat::expect_true(all(
    c(
      "ASM",
      "AND",
      "BMU",
      "ABW",
      "CYM",
      "CXR",
      "FLK",
      "GIB",
      "GRL",
      "GUM",
      "VAT",
      "LIE",
      "PLW"
    ) %in%
      gaps$iso3
  ))
  testthat::expect_true("PCI" %in% dissolved$iso3)
})

testthat::test_that("polity_region groups an omitted area like its GLEAM peers", {
  # The point of deriving rather than tabulating: no grouping label is typed in
  # here. Each derived area goes through the same `case_when()` as the 204
  # published countries, on the continent its polity carries, so every label it
  # gets must already be one GLEAM's own non-OECD countries of that continent
  # carry.
  #
  # It used to be two areas on one continent, which whep#717 took to 16 across
  # four -- so the peer comparison is made PER CONTINENT rather than against
  # Oceania's labels. Comparing the pooled sets would pass on a derivation that
  # gave Greenland the Pacific's labels.
  extended <- suppressMessages(
    .energy_country_grouping(.energy_hierarchy("polity_region"))
  )
  derived <- dplyr::filter(extended, .data$ef_scope == "polity_region")
  gaps <- .areas_gleam_cannot_group()
  groupable <- gaps[
    .energy_gleam_continent(gaps$continent) %in% .energy_scheme_continents(),
  ]
  testthat::expect_setequal(derived$iso3, groupable$iso3)
  testthat::expect_equal(nrow(derived), nrow(groupable))

  # The peer set is taken on GLEAM's OWN continent vocabulary, which is what the
  # scheme rules are written against: the crosswalk splits the Americas in two
  # and `.energy_gleam_continent()` merges them back.
  hierarchy <- tibble::as_tibble(whep::gleam_geographic_hierarchy)
  polity_rows <- .energy_polity_hierarchy_rows()
  continent <- polity_rows$continent[match(derived$iso3, polity_rows$iso3)]
  testthat::expect_false(any(is.na(continent)))
  for (cont in unique(continent)) {
    peers <- extended |>
      dplyr::filter(
        .data$ef_scope == "country",
        .data$iso3 %in%
          hierarchy$iso3[
            hierarchy$continent == cont &
              hierarchy$oecd == 0 &
              hierarchy$eu27 == 0
          ]
      )
    # SUBSET, not setequal. `detailed15` carves the Russian Federation out of
    # Europe as its own group, so Europe's non-OECD peers do not share ONE
    # label and demanding the derived areas exhaust the peer set would assert
    # that some derived area must be Russia. What must hold is the other
    # direction: no derived area may carry a label its continent's peers do not
    # already carry, which is what "derived, not typed in" means.
    testthat::expect_gt(nrow(peers), 0L)
    testthat::expect_true(all(
      derived$region5[continent == cont] %in% peers$region5
    ))
    testthat::expect_true(all(
      derived$detailed15[continent == cont] %in% peers$detailed15
    ))
  }
  # Oceania is still the case the original whep#415 pair sat in, and there the
  # stronger equality holds.
  testthat::expect_equal(
    unique(derived$detailed15[continent == "Oceania"]),
    "Non-OECD Pacific"
  )

  # `development3` is a property of the country, not the continent, and comes
  # from `.energy_ldc_iso3()`. That resolves the contradiction whep#415 named:
  # this file asserted TUV was least-developed while joining against a table
  # that had no row for it at all.
  testthat::expect_equal(
    derived$development3[derived$iso3 == "TUV"],
    "Least developed countries"
  )
  testthat::expect_equal(derived$development3[derived$iso3 == "NRU"], "Others")

  # The GLEAM region comes from the merged whep#465 override table rather than a
  # second copy of that decision, and only feeds the dressing fraction. That
  # table covers eight areas, and the 14 whep#717 added to this treatment are
  # not among them -- so they carry `NA` and take the GLOBAL-MEAN dressing
  # fraction, which `.energy_join_dressing()` documents as the fallback for a
  # row with no region. Filling those 14 in here would be inventing a regional
  # assignment; leaving them NA is the honest answer and it is asserted, not
  # left to chance.
  polity_rows <- .energy_polity_hierarchy_rows()
  named <- polity_rows$gleam_region[!is.na(polity_rows$gleam_region)]
  testthat::expect_true(all(
    named %in% whep::gleam_geographic_hierarchy$gleam_region
  ))
  testthat::expect_equal(
    polity_rows$gleam_region[polity_rows$iso3 %in% c("NRU", "TUV")],
    c("Oceania", "Oceania")
  )
  testthat::expect_setequal(
    polity_rows$iso3[is.na(polity_rows$gleam_region)],
    setdiff(polity_rows$iso3, c("NRU", "TUV"))
  )
})

testthat::test_that("only continents that settle every scheme are derived", {
  # `detailed15` splits Asia into "Middle East" and "Asia" on `faostat_region`,
  # which `polity_area_crosswalk` does not carry, so an Asian area would have to
  # be guessed onto one side. It stays unpriced and keeps being reported instead.
  testthat::expect_false("Asia" %in% .energy_scheme_continents())
  testthat::expect_setequal(
    .energy_scheme_continents(),
    c("Africa", "Americas", "Europe", "Oceania")
  )
})

testthat::test_that("an area GLEAM omits can be neither OECD nor EU27", {
  # This is what lets the derived rows set `oecd = 0` and `eu27 = 0` rather than
  # look a flag up somewhere: both memberships are complete in GLEAM's own table,
  # so an iso3 absent from it belongs to neither. Pinned because a coefficient
  # refresh that dropped a member would make the assumption false silently.
  hierarchy <- tibble::as_tibble(whep::gleam_geographic_hierarchy)
  # One copy of the membership list, in helper_oecd_membership.R, shared with
  # test_datasets.R -- which asserts SET EQUALITY, the direction this test never
  # covered and the direction whep#574's Comoros flag broke.
  oecd_members <- oecd_members_iso3()
  testthat::expect_length(setdiff(oecd_members, hierarchy$iso3), 0L)
  testthat::expect_setequal(
    hierarchy$iso3[hierarchy$oecd == 1],
    oecd_members
  )
  testthat::expect_equal(sum(hierarchy$eu27), 27L)

  testthat::expect_true(all(.energy_polity_hierarchy_rows()$eu27 == 0L))
  testthat::expect_true(all(.energy_polity_hierarchy_rows()$oecd == 0L))
  testthat::expect_length(
    intersect(.energy_polity_hierarchy_rows()$iso3, hierarchy$iso3),
    0L
  )
})

# Tuvalu (TUV-1800-2025) is one of the live areas GLEAM omits, and its
# production is real: 4,448 t of pig and 2,120 t of poultry carcass over
# 1961-2023 in the FAOSTAT input.
.energy_omitted_area_fixture <- function() {
  .energy_prod_fixture() |>
    dplyr::bind_rows(
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
        2000L, "TUV-1800-2025", 2733L,          "tonnes",            70,
        2000L, "TUV-1800-2025", 1049L,          "slaughtered_heads", 2000,
        2000L, "TUV-1800-2025", 1051L,          "slaughtered_heads", 200
      )
    )
}

testthat::test_that("polity_region recovers a live omitted area, and says so", {
  # whep#415's option 1, opt-in so nothing moves without consent. It must
  # recover Tuvalu, label those rows, and leave every GLEAM-classified area
  # bit-identical -- structure included, not just the totals.
  base <- suppressWarnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_omitted_area_fixture())
    )
  )
  result <- suppressMessages(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_omitted_area_fixture()),
      unclassified = "polity_region"
    )
  )

  testthat::expect_false("TUV-1800-2025" %in% base$polity_code)
  tuvalu <- dplyr::filter(result, .data$polity_code == "TUV-1800-2025")
  testthat::expect_setequal(tuvalu$item_cbs_code, c(1049L, 1051L))
  testthat::expect_true(all(tuvalu$impact_u > 0))
  testthat::expect_true(
    all(tuvalu$method_energy == "GLEAM_3.0_energy_meat_polity_region")
  )

  # Structure, not only values: rows are added and none removed or re-keyed.
  usa <- dplyr::filter(result, .data$polity_code == "USA-1959-2025")
  testthat::expect_equal(
    usa,
    dplyr::filter(base, .data$polity_code == "USA-1959-2025")
  )
  testthat::expect_equal(nrow(result), nrow(base) + nrow(tuvalu))
  testthat::expect_setequal(
    setdiff(result$polity_code, base$polity_code),
    "TUV-1800-2025"
  )
  testthat::expect_length(setdiff(base$polity_code, result$polity_code), 0L)
})


testthat::test_that("polity -> iso3 resolves cleanly from whep::polity_regions", {
  pr <- whep::polity_regions
  testthat::expect_equal(
    whep:::.polity_iso3_vec(c(
      "USA-1959-2025",
      "ESP-1800-2025",
      "TUV-1800-2025"
    )),
    c("USA", "ESP", "TUV")
  )
  testthat::expect_equal(
    whep:::.polity_iso3_vec(pr$polity_code),
    pr$iso3c
  )
})

testthat::test_that("carcass with no slaughter heads is not dropped", {
  # Bovine carcass output but zero slaughtered-head rows for the group.
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes", 1e7
  )
  .muffle_gleam_gap_warn(
    testthat::expect_warning(
      result <- whep::build_energy_co2_extension(
        data = list(primary_prod = prod)
      ),
      "slaughtered-head"
    )
  )

  # The group's CO2e survives and is split equally across both sectors.
  testthat::expect_setequal(result$item_cbs_code, c(961L, 946L))
  testthat::expect_true(all(result$impact_u > 0))
  testthat::expect_false(any(is.na(result$impact_u)))
  testthat::expect_equal(
    result$impact_u[result$item_cbs_code == 961L],
    result$impact_u[result$item_cbs_code == 946L]
  )
})

testthat::test_that("only the gleam method is available", {
  testthat::expect_error(
    whep::build_energy_co2_extension(method = "fao"),
    "should be"
  )
})

# ROW-1850-2025 is the Rest of World aggregate: it has no row in
# `gleam_geographic_hierarchy`, so it gets no energy intensity. Its carcass
# tonnage here is a fifth of the USA's 32.2 Mt, which makes the reported share
# exactly one sixth of the input.
.energy_unpriced_fixture <- function() {
  .energy_prod_fixture() |>
    dplyr::bind_rows(
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
        2000L, "ROW-1850-2025", 2731L,          "tonnes",            6.44e6,
        2000L, "ROW-1850-2025", 961L,           "slaughtered_heads", 3e6,
        2000L, "ROW-1850-2025", 946L,           "slaughtered_heads", 1e6
      )
    )
}

testthat::test_that("unpriceable meat production is reported with its size", {
  msgs <- testthat::capture_warnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_unpriced_fixture())
    )
  )
  reported <- msgs[grepl("has no row for", msgs)]

  testthat::expect_length(reported, 1L)
  testthat::expect_match(reported, "Rest of World")
  # Size published, not just the fact: 6.44 Mt of 32.44 Mt of carcass tonnage.
  testthat::expect_match(reported, "6.4 Mt", fixed = TRUE)
  testthat::expect_match(reported, "16.67%", fixed = TRUE)
  testthat::expect_match(reported, "unclassified", fixed = TRUE)
})

testthat::test_that("the default still drops it, and taints nothing else", {
  base <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_prod_fixture())
    )
  )
  with_bucket <- suppressWarnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_unpriced_fixture())
    )
  )

  testthat::expect_false("ROW-1850-2025" %in% with_bucket$polity_code)
  testthat::expect_equal(with_bucket, base)
})

testthat::test_that("global_mean prices the bucket and says so per row", {
  base <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_prod_fixture())
    )
  )
  result <- suppressMessages(
    .muffle_gleam_gap_warn(
      whep::build_energy_co2_extension(
        data = list(primary_prod = .energy_unpriced_fixture()),
        unclassified = "global_mean"
      )
    )
  )

  bucket <- dplyr::filter(result, polity_code == "ROW-1850-2025")
  testthat::expect_setequal(bucket$item_cbs_code, c(961L, 946L))
  testthat::expect_true(all(bucket$impact_u > 0))
  testthat::expect_true(
    all(bucket$method_energy == "GLEAM_3.0_energy_meat_global_mean")
  )

  usa <- dplyr::filter(result, polity_code == "USA-1959-2025")
  testthat::expect_true(all(usa$method_energy == "GLEAM_3.0_energy_meat"))
  testthat::expect_equal(usa, base)
})

testthat::test_that("the world-mean intensity is the mean of GLEAM's factors", {
  # No new coefficient enters the package: the world mean is the unweighted mean
  # of `gleam_energy_use_ef` over the groupings of the same scheme the country
  # factors use, recomputed here straight from the dataset.
  expected_bovine <- mean(
    whep::gleam_energy_use_ef$emission_factor[
      whep::gleam_energy_use_ef$species == "cattle" &
        whep::gleam_energy_use_ef$energy_type == "embedded" &
        whep::gleam_energy_use_ef$denominator == "lw" &
        whep::gleam_energy_use_ef$herd == "non_dairy"
    ]
  ) +
    mean(
      whep::gleam_energy_use_ef$emission_factor[
        whep::gleam_energy_use_ef$species == "large_ruminants" &
          whep::gleam_energy_use_ef$energy_type == "direct" &
          whep::gleam_energy_use_ef$denominator == "lw" &
          whep::gleam_energy_use_ef$herd == "non_dairy"
      ]
    )
  global <- .energy_global_intensity()

  testthat::expect_setequal(
    global$grp,
    c("bovine", "mutton_goat", "pig", "poultry")
  )
  testthat::expect_equal(
    global$ef_global[global$grp == "bovine"],
    expected_bovine
  )
  # A world mean must sit inside the spread of the country factors it averages,
  # otherwise the collapse is wrong rather than merely coarse.
  country <- suppressWarnings(.energy_intensity_by_country()) |>
    dplyr::summarise(
      lo = min(ef_total),
      hi = max(ef_total),
      .by = "grp"
    ) |>
    dplyr::inner_join(global, by = "grp")
  testthat::expect_true(all(country$ef_global >= country$lo))
  testthat::expect_true(all(country$ef_global <= country$hi))
})

testthat::test_that("polity_region leaves the aggregate buckets alone", {
  # Its scope is the live self-reporting areas only. Bucket 999 is not one, so
  # it must still drop and still be reported -- that is whep#492's decision, and
  # this treatment must not quietly pre-empt it.
  msgs <- testthat::capture_warnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_unpriced_fixture()),
      unclassified = "polity_region"
    )
  )
  result <- suppressMessages(suppressWarnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_unpriced_fixture()),
      unclassified = "polity_region"
    )
  ))

  testthat::expect_false("ROW-1850-2025" %in% result$polity_code)
  testthat::expect_match(msgs, "has no row for", all = FALSE)
  testthat::expect_match(msgs, "Rest of World", all = FALSE)
})

testthat::test_that("unclassified only takes the documented values", {
  testthat::expect_error(
    whep::build_energy_co2_extension(unclassified = "zero"),
    class = "rlang_error"
  )
})

# ---- whep#553: the dissolved entities --------------------------------------

# The USSR (area 228) is 437 Mt of the 569 Mt of carcass production that no
# GLEAM grouping can price, measured on the real `get_primary_production()`
# output. Belgium-Luxembourg (area 15) is the one dissolved entity that was
# itself OECD and EU while it reported, so the two are fixtured together.
.energy_dissolved_fixture <- function() {
  .energy_prod_fixture() |>
    dplyr::bind_rows(
      tibble::tribble(
        ~year, ~polity_code,     ~item_cbs_code, ~unit,               ~value,
        1980L, "F228-1945-1991", 2731L,          "tonnes",            6.5e6,
        1980L, "F228-1945-1991", 961L,           "slaughtered_heads", 3e7,
        1980L, "F228-1945-1991", 946L,           "slaughtered_heads", 1e6,
        1980L, "BLX-1850-1999",  2733L,          "tonnes",            7e5,
        1980L, "BLX-1850-1999",  1049L,          "slaughtered_heads", 8e6,
        1980L, "BLX-1850-1999",  1051L,          "slaughtered_heads", 1e5
      )
    )
}

testthat::test_that("the dissolved set is derived, not typed in", {
  dissolved <- .energy_dissolved_areas()

  testthat::expect_true(all(
    c("BLX", "CSK", "ANT", "PCI", "SCG", "SUN", "YUG") %in% dissolved$iso3
  ))
  testthat::expect_false(any(c("NRU", "TUV") %in% dissolved$iso3))
  testthat::expect_false(
    any(
      c("RAFR", "RASI", "REUR", "RLAM", "RNAM", "ROCE", "ROW") %in%
        dissolved$iso3
    )
  )
  open_end <- max(whep::polities$end_year, na.rm = TRUE)
  testthat::expect_true(all(dissolved$last_year < open_end))
  testthat::expect_equal(anyDuplicated(dissolved$iso3), 0L)
  testthat::expect_equal(
    anyDuplicated(.energy_dissolved_rows()$iso3),
    0L
  )
  hierarchy <- suppressMessages(suppressWarnings(
    .energy_hierarchy("historical_region")
  ))
  testthat::expect_equal(anyDuplicated(hierarchy$iso3), 0L)
})

testthat::test_that("a dissolved entity is grouped as it was, not as now", {
  # The whep#553 decision, made visible: memberships are taken as of the
  # entity's own existence. Belgium and Luxembourg both signed the OECD
  # Convention in 1960 and both are EEC founders, so Belgium-Luxembourg reports
  # its whole 1961-1999 span as an OECD/EU member and must land exactly where
  # Belgium and Luxembourg do. Czechoslovakia's successors joined the OECD in
  # 1995 and 2000 and the EU in 2004 -- all after the 1992 dissolution -- so it
  # must NOT inherit their present-day groupings.
  grouping <- suppressMessages(suppressWarnings(
    .energy_country_grouping(.energy_hierarchy("historical_region"))
  ))
  at <- function(code) {
    as.list(dplyr::filter(grouping, .data$iso3 == code))
  }

  testthat::expect_equal(at("BLX")$development3, at("BEL")$development3)
  testthat::expect_equal(at("BLX")$region5, at("BEL")$region5)
  testthat::expect_equal(at("BLX")$detailed15, at("BEL")$detailed15)
  testthat::expect_equal(at("BLX")$detailed15, at("LUX")$detailed15)
  testthat::expect_equal(at("BLX")$detailed15, "EU 27")

  testthat::expect_equal(at("CSK")$development3, "Others")
  testthat::expect_equal(at("CSK")$detailed15, "Non-OECD Europe")
  testthat::expect_false(identical(at("CSK")$detailed15, at("CZE")$detailed15))
  testthat::expect_false(identical(at("CSK")$detailed15, at("SVK")$detailed15))
  # The Yugoslav successors were outside both bodies while the federation
  # existed and Serbia still is, so there the two readings agree.
  testthat::expect_equal(at("YUG")$detailed15, at("SRB")$detailed15)
  testthat::expect_equal(at("SCG")$detailed15, at("SRB")$detailed15)
  # The Netherlands Antilles is the reason the crosswalk's continent has to be
  # translated: it says "North America" where GLEAM's rules say "Americas".
  testthat::expect_equal(.energy_gleam_continent("North America"), "Americas")
  testthat::expect_equal(.energy_gleam_continent("South America"), "Americas")
  testthat::expect_equal(.energy_gleam_continent("Europe"), "Europe")
  # Everything else, NA and the empty build included, comes back untouched:
  # the translation must not turn an unclassifiable continent into a match.
  testthat::expect_equal(.energy_gleam_continent(NA_character_), NA_character_)
  testthat::expect_equal(.energy_gleam_continent("bogus"), "bogus")
  testthat::expect_equal(.energy_gleam_continent(character()), character())
  testthat::expect_equal(at("ANT")$region5, at("CUB")$region5)
})

testthat::test_that("the method label names the scope that produced a row", {
  # Pinned because whep#850 rewrote the label off the deprecated
  # dplyr::case_match(): these strings are published in method_energy.
  label <- "GLEAM_3.0_energy_meat"

  testthat::expect_equal(
    .energy_method_label(
      "gleam",
      c("global", "polity_region", "historical_region", "country")
    ),
    c(
      paste0(label, "_global_mean"),
      paste0(label, "_polity_region"),
      paste0(label, "_historical_region"),
      label
    )
  )
  # The default scope, an unknown scope and NA all read as the plain country
  # factor, which is what a row with no derived treatment carries.
  testthat::expect_equal(.energy_method_label("gleam"), label)
  testthat::expect_equal(.energy_method_label("gleam", NA_character_), label)
  testthat::expect_equal(
    .energy_method_label("gleam", character()),
    character()
  )
})

testthat::test_that("historical_region recovers the dissolved entities", {
  # whep#553's fix, opt-in so nothing moves without consent: the areas must come
  # back with their own factors, be labelled as such, and leave every
  # GLEAM-classified area bit-identical -- structure included.
  base <- suppressWarnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_dissolved_fixture())
    )
  )
  result <- suppressWarnings(suppressMessages(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_dissolved_fixture()),
      unclassified = "historical_region"
    )
  ))

  testthat::expect_false(
    any(c("BLX-1850-1999", "F228-1945-1991") %in% base$polity_code)
  )
  recovered <- dplyr::filter(
    result,
    .data$polity_code %in% c("BLX-1850-1999", "F228-1945-1991")
  )
  testthat::expect_setequal(
    recovered$item_cbs_code,
    c(961L, 946L, 1049L, 1051L)
  )
  testthat::expect_true(all(recovered$impact_u > 0))
  testthat::expect_true(all(
    recovered$method_energy == "GLEAM_3.0_energy_meat_historical_region"
  ))

  usa <- dplyr::filter(result, .data$polity_code == "USA-1959-2025")
  testthat::expect_equal(
    usa,
    dplyr::filter(base, .data$polity_code == "USA-1959-2025")
  )
  testthat::expect_equal(nrow(result), nrow(base) + nrow(recovered))
  testthat::expect_setequal(
    setdiff(result$polity_code, base$polity_code),
    c("BLX-1850-1999", "F228-1945-1991")
  )
  testthat::expect_length(setdiff(base$polity_code, result$polity_code), 0L)
})

testthat::test_that("the default still drops the dissolved entities", {
  base <- suppressWarnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_prod_fixture())
    )
  )
  with_dissolved <- suppressWarnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_dissolved_fixture())
    )
  )

  testthat::expect_equal(with_dissolved, base)
  reported <- testthat::capture_warnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_dissolved_fixture())
    )
  )
  testthat::expect_match(reported, "USSR", all = FALSE)
})

testthat::test_that("historical_region keeps the live areas on whep#415", {
  prod <- dplyr::bind_rows(
    .energy_omitted_area_fixture(),
    dplyr::filter(
      .energy_dissolved_fixture(),
      .data$polity_code == "F228-1945-1991"
    )
  )
  result <- suppressWarnings(suppressMessages(
    whep::build_energy_co2_extension(
      data = list(primary_prod = prod),
      unclassified = "historical_region"
    )
  ))

  testthat::expect_true(all(
    result$method_energy[result$polity_code == "TUV-1800-2025"] ==
      "GLEAM_3.0_energy_meat_polity_region"
  ))
  testthat::expect_true(all(
    result$method_energy[result$polity_code == "F228-1945-1991"] ==
      "GLEAM_3.0_energy_meat_historical_region"
  ))
  testthat::expect_true(all(
    result$method_energy[result$polity_code == "USA-1959-2025"] ==
      "GLEAM_3.0_energy_meat"
  ))
})

testthat::test_that("an uncovered dissolved entity stays unpriced", {
  testthat::local_mocked_bindings(
    .energy_dissolved_membership = function() {
      tibble::tibble(
        iso3 = "CSK",
        oecd = 0L,
        eu27 = 0L
      )
    }
  )
  rows <- .energy_dissolved_rows()
  testthat::expect_setequal(rows$iso3, "CSK")

  msgs <- testthat::capture_warnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_dissolved_fixture()),
      unclassified = "historical_region"
    )
  )
  result <- suppressMessages(suppressWarnings(
    whep::build_energy_co2_extension(
      data = list(primary_prod = .energy_dissolved_fixture()),
      unclassified = "historical_region"
    )
  ))
  testthat::expect_false(
    any(c("BLX-1850-1999", "F228-1945-1991") %in% result$polity_code)
  )
  testthat::expect_match(msgs, "has no row for", all = FALSE)
  testthat::expect_match(msgs, "USSR", all = FALSE)
})

testthat::test_that("a fully missing dressing region aborts, not NaN", {
  # whep#972. `gleam_dressing_percentages` already ships missing
  # `dressing_percent` values; they are absorbed today only because sibling
  # rows cover the same (grp, reg). Give a region nothing but the missing row and the
  # group mean over it becomes NaN, which `.energy_join_dressing()` would then
  # average into the global fallback used by every country GLEAM cannot place,
  # silently blanking their emissions. It must abort instead.
  percentages <- tibble::tribble(
    ~species, ~production_system, ~gleam_region, ~dressing_percent,
    "Pigs",   "Industrial",       "WE",          NA_real_,
    "Pigs",   "Industrial",       "NA",          71.0
  )
  testthat::expect_error(
    .energy_dressing_by_group(percentages),
    class = "whep_energy_missing_coef"
  )
  testthat::expect_error(
    .energy_dressing_by_group(percentages),
    "pig / Western Europe"
  )
})

testthat::test_that("a missing GLEAM emission factor aborts", {
  # whep#972, the same shape one table over. A grouping whose only published
  # factor is missing would hand `.energy_global_intensity()` an NA, blanking
  # the world-mean intensity `unclassified = "global_mean"` relies on.
  factors <- tibble::tribble(
    ~species, ~energy_type, ~denominator, ~herd, ~grouping, ~emission_factor,
    "cattle", "embedded", "lw", "non_dairy", "OECD", NA_real_,
    "cattle", "embedded", "lw", "non_dairy", "non_OECD", 1.5
  )
  testthat::expect_error(
    .energy_mean_factor("cattle", "non_dairy", "embedded", factors),
    class = "whep_energy_missing_coef"
  )
})

testthat::test_that("the shipped GLEAM coefficient tables pass the guard", {
  # The guard must be inert on the data the package ships today, so this
  # change moves no published value: all 40 (grp, reg) dressing fractions and
  # every species/herd/stage energy grouping resolve finite.
  dressing <- .energy_dressing_by_group()
  testthat::expect_true(all(is.finite(dressing$dressing)))
  testthat::expect_equal(nrow(dressing), 40L)

  purrr::pwalk(
    .energy_meat_groups(),
    function(emb_species, dir_species, herd, ...) {
      testthat::expect_true(all(is.finite(
        .energy_mean_factor(emb_species, herd, "embedded")$ef
      )))
      testthat::expect_true(all(is.finite(
        .energy_mean_factor(dir_species, herd, "direct")$ef
      )))
    }
  )
})

# ---- whep#1034: a carcass unit vocabulary that moved -----------------------

testthat::test_that("a moved carcass unit cannot ship as no energy CO2", {
  # Same production, the unit spelled the way build_production.R's own
  # intermediates spell it. Unguarded, the extension comes back with no rows,
  # and an empty extension satisfies every property a footprint checks.
  relabelled <- dplyr::mutate(
    .energy_prod_fixture(),
    unit = dplyr::if_else(.data$unit == "tonnes", "t", .data$unit)
  )
  unguarded <- .muffle_gleam_gap_warn(
    testthat::with_mocked_bindings(
      whep::build_energy_co2_extension(data = list(primary_prod = relabelled)),
      check_labels_supplied = function(data, ...) invisible(data)
    )
  )

  .muffle_gleam_gap_warn(
    expect_supplied_guard(
      identity = nrow(unguarded) == 0L &&
        all(unguarded$impact_u >= 0) &&
        sum(unguarded$impact_u) == 0,
      guard = whep::build_energy_co2_extension(
        data = list(primary_prod = relabelled)
      ),
      class = "whep_absent_label"
    )
  )
})

testthat::test_that("legacy area_code input normalizes at Boundary 1 to identical polity_code output", {
  # Area 231 = USA-1959-2025. Legacy area_code input normalizes once via
  # .ensure_polity_key() and emits sole polity_code with bit-identical impact_u.
  pol_prod <- .energy_prod_fixture()
  area_prod <- pol_prod |>
    dplyr::mutate(area_code = 231L) |>
    dplyr::select(-"polity_code")

  ext_pol <- suppressWarnings(
    whep::build_energy_co2_extension(data = list(primary_prod = pol_prod))
  )
  ext_area <- suppressWarnings(
    whep::build_energy_co2_extension(data = list(primary_prod = area_prod))
  )

  testthat::expect_false("area_code" %in% names(ext_pol))
  testthat::expect_false("area_code" %in% names(ext_area))
  testthat::expect_equal(ext_area, ext_pol)
})

# ---- whep#1034: an absent embedded or direct GLEAM energy stage --------------

testthat::test_that("an absent embedded or direct energy stage cannot coalesce to zero", {
  hierarchy <- suppressWarnings(.energy_hierarchy())

  # Rename energy_type = "embedded" so no embedded factor matches any grouping.
  # Unguarded, coalesce(ef_embedded, 0) + coalesce(ef_direct, 0) returns
  # positive ef_total from the direct stage alone while all embedded CO2 vanishes.
  drifted_emb <- dplyr::mutate(
    whep::gleam_energy_use_ef,
    energy_type = dplyr::if_else(
      .data$energy_type == "embedded",
      "feed_embedded",
      .data$energy_type
    )
  )
  unguarded_emb <- testthat::with_mocked_bindings(
    .energy_intensity_by_country(hierarchy, factors = drifted_emb),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded_emb) > 0L &&
      all(is.finite(unguarded_emb$ef_total)) &&
      any(unguarded_emb$ef_total > 0),
    guard = .energy_intensity_by_country(hierarchy, factors = drifted_emb)
  )

  # Same shape for the direct stage: zeroed everywhere for bovine.
  zero_dir <- dplyr::mutate(
    whep::gleam_energy_use_ef,
    emission_factor = dplyr::if_else(
      .data$species == "large_ruminants" & .data$energy_type == "direct",
      0,
      .data$emission_factor
    )
  )
  testthat::expect_error(
    .energy_intensity_by_country(hierarchy, factors = zero_dir),
    class = "whep_absent_input"
  )
  cnd <- rlang::catch_cnd(
    .energy_intensity_by_country(hierarchy, factors = drifted_emb),
    classes = "whep_absent_input"
  )
  testthat::expect_s3_class(cnd, "whep_absent_input")
  testthat::expect_identical(cnd$absent, "ef_embedded")
})

testthat::test_that("build_energy_co2_extension handles empty meat rows and partial missing heads", {
  no_meat <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2000L, "USA-1959-2025", 2511L, "tonnes", 1000
  )
  empty_out <- suppressWarnings(
    whep::build_energy_co2_extension(data = list(primary_prod = no_meat))
  )
  testthat::expect_equal(nrow(empty_out), 0L)
  testthat::expect_true(all(
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_energy") %in%
      names(empty_out)
  ))

  partial <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2000L, "USA-1959-2025", 2731L, "tonnes", 1000,
    2000L, "USA-1959-2025", 2732L, "tonnes", 400,
    2000L, "USA-1959-2025", 961L, "slaughtered_heads", 300,
    2000L, "USA-1959-2025", 946L, "slaughtered_heads", 100
  )
  res_warned <- testthat::capture_warnings(
    res2 <- whep::build_energy_co2_extension(
      data = list(primary_prod = partial)
    )
  )
  testthat::expect_true(any(grepl("lacks slaughtered-head counts", res_warned)))
  bov <- res2$impact_u[res2$item_cbs_code == 961L] /
    res2$impact_u[res2$item_cbs_code == 946L]
  testthat::expect_equal(bov, 3, tolerance = 1e-12)
  # Mutton/goat lacked heads so sectors 976 and 1016 split equally (1:1).
  testthat::expect_equal(
    res2$impact_u[res2$item_cbs_code == 976L],
    res2$impact_u[res2$item_cbs_code == 1016L],
    tolerance = 1e-12
  )
})

# ---- Offline mathematical invariants, edge cases & provenance ---------------

testthat::test_that("group CO2e satisfies exact conservation, linearity, and head-scale invariance", {
  prod <- .energy_multi_area_fixture()
  hierarchy <- .muffle_gleam_gap_warn(whep:::.energy_hierarchy("drop"))
  intensity <- whep:::.energy_intensity_by_country(hierarchy)
  by_grp <- whep:::.energy_co2e_by_group(prod, intensity, "drop", hierarchy)

  ext <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = prod))
  )

  # Sector allocation strictly conserves each (year, polity_code, grp) total.
  sec_map <- whep:::.energy_sector_map()
  by_sec <- ext |>
    dplyr::left_join(sec_map, by = "item_cbs_code") |>
    dplyr::summarise(
      alloc_kg = sum(.data$impact_u),
      .by = c("year", "polity_code", "grp")
    ) |>
    dplyr::inner_join(by_grp, by = c("year", "polity_code", "grp"))

  testthat::expect_equal(nrow(by_sec), nrow(by_grp))
  testthat::expect_equal(by_sec$alloc_kg, by_sec$co2e_kg, tolerance = 1e-10)

  # Analytical formula check: carcass_t * 1000 / dressing * ef_total.
  dressing <- whep:::.energy_dressing_by_group()
  usa_reg <- hierarchy$gleam_region[hierarchy$iso3 == "USA"]
  bov_d <- dressing$dressing[
    dressing$grp == "bovine" & dressing$reg == usa_reg
  ]
  bov_ef <- intensity$ef_total[
    intensity$iso3 == "USA" & intensity$grp == "bovine"
  ]
  usa_bov_2000 <- sum(ext$impact_u[
    ext$year == 2000L &
      ext$polity_code == "USA-1959-2025" &
      ext$item_cbs_code %in% c(961L, 946L)
  ])
  testthat::expect_equal(
    usa_bov_2000,
    1e7 * 1000 / bov_d * bov_ef,
    tolerance = 1e-10
  )

  # Scaling slaughtered_heads uniformly (degree 0) leaves every sector unchanged.
  scaled_h <- dplyr::mutate(
    prod,
    value = dplyr::if_else(
      .data$unit == "slaughtered_heads",
      .data$value * 7,
      .data$value
    )
  )
  ext_sh <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = scaled_h))
  )
  testthat::expect_equal(
    dplyr::arrange(ext_sh, .data$year, .data$polity_code, .data$item_cbs_code),
    dplyr::arrange(ext, .data$year, .data$polity_code, .data$item_cbs_code),
    tolerance = 1e-12
  )

  # Homogeneity of degree 1 in carcass tonnes (0.25x and 3.5x).
  for (k in c(0.25, 3.5)) {
    scaled_t <- dplyr::mutate(
      prod,
      value = dplyr::if_else(
        .data$unit == "tonnes",
        .data$value * k,
        .data$value
      )
    )
    ext_k <- .muffle_gleam_gap_warn(
      whep::build_energy_co2_extension(data = list(primary_prod = scaled_t))
    ) |>
      dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
    ext_ord <- dplyr::arrange(
      ext,
      .data$year,
      .data$polity_code,
      .data$item_cbs_code
    )
    testthat::expect_equal(
      ext_k$impact_u,
      ext_ord$impact_u * k,
      tolerance = 1e-10
    )
  }

  # Row-order invariance, duplicate-row additivity, and idempotency.
  rev_prod <- prod[rev(seq_len(nrow(prod))), ]
  ext_rev <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = rev_prod))
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  ext_ord <- dplyr::arrange(
    ext,
    .data$year,
    .data$polity_code,
    .data$item_cbs_code
  )
  testthat::expect_equal(ext_rev, ext_ord)

  split_prod <- dplyr::bind_rows(
    dplyr::mutate(prod, value = .data$value * 0.35),
    dplyr::mutate(prod, value = .data$value * 0.65)
  )
  ext_dup <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = split_prod))
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(ext_dup, ext_ord, tolerance = 1e-10)

  ext_again <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = prod))
  )
  testthat::expect_identical(ext_again, ext)
})

testthat::test_that("build_energy_co2_extension handles 0-row, single-row, zero/NA/NaN/negative values", {
  # 0-row input preserves exact output schema and column types and binds cleanly.
  empty_prod <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    unit = character(),
    value = numeric()
  )
  out0 <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = empty_prod))
  )
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_named(
    out0,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_energy",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    )
  )
  testthat::expect_type(out0$year, "integer")
  testthat::expect_type(out0$polity_code, "character")
  testthat::expect_type(out0$item_cbs_code, "integer")
  testthat::expect_type(out0$impact_u, "double")
  testthat::expect_type(out0$method_energy, "character")

  # Single-row poultry carcass without heads splits 100% onto sector 1053.
  single_row <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2005L, "ESP-1800-2025", 2734L,          "tonnes", 500
  )
  .muffle_gleam_gap_warn(
    testthat::expect_warning(
      out1 <- whep::build_energy_co2_extension(
        data = list(primary_prod = single_row)
      ),
      "slaughtered-head"
    )
  )
  testthat::expect_identical(nrow(out1), 1L)
  testthat::expect_identical(out1$item_cbs_code, 1053L)
  testthat::expect_gt(out1$impact_u, 0)
  testthat::expect_no_error(dplyr::bind_rows(out0, out1))

  # Zero, NA, NaN, and negative carcass tonnes are dropped without tainting
  # valid groups; zero/NA slaughtered_heads trigger equal-split conservation.
  mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes",            1000,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", 0,
    2000L, "USA-1959-2025", 946L,           "slaughtered_heads", NA_real_,
    2000L, "USA-1959-2025", 2732L,          "tonnes",            0,
    2000L, "USA-1959-2025", 2733L,          "tonnes",            NA_real_,
    2000L, "USA-1959-2025", 2734L,          "tonnes",            NaN,
    2001L, "USA-1959-2025", 2731L,          "tonnes",            -500,
    2000L, "USA-1959-2025", 2511L,          "tonnes",            9999,
    2000L, "USA-1959-2025", 961L,           "heads",             5000
  )
  .muffle_gleam_gap_warn(
    testthat::expect_warning(
      out_mix <- whep::build_energy_co2_extension(
        data = list(primary_prod = mixed)
      ),
      "slaughtered-head"
    )
  )
  testthat::expect_identical(nrow(out_mix), 2L)
  testthat::expect_setequal(out_mix$item_cbs_code, c(961L, 946L))
  testthat::expect_equal(out_mix$impact_u[1L], out_mix$impact_u[2L])

  # Heads-only table and missing unit column abort with whep_absent_label.
  heads_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", 100
  )
  .muffle_gleam_gap_warn(
    testthat::expect_error(
      whep::build_energy_co2_extension(data = list(primary_prod = heads_only)),
      class = "whep_absent_label"
    )
  )
  no_unit <- dplyr::select(single_row, -"unit")
  .muffle_gleam_gap_warn(
    testthat::expect_error(
      whep::build_energy_co2_extension(data = list(primary_prod = no_unit)),
      class = "whep_absent_label"
    )
  )
})

testthat::test_that("build_energy_co2_extension uses mocked reader, preserves provenance, and keeps data.table immutable", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  base_prod <- .energy_prod_fixture()
  restr_prod <- whep::whep_carry_access(base_prod, tag)

  # Mocked get_primary_production() when data = list() (no network/pins).
  testthat::local_mocked_bindings(
    get_primary_production = function(...) restr_prod
  )
  via_reader <- .muffle_gleam_gap_warn(whep::build_energy_co2_extension())
  direct <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = restr_prod))
  )
  testthat::expect_equal(via_reader, direct)
  testthat::expect_identical(whep::whep_data_access(via_reader), "restricted")
  testthat::expect_s3_class(via_reader, "whep_restricted_tbl")

  # Restricted provenance carries across all unclassified modes and 0-row inputs.
  for (mode in c("drop", "polity_region", "historical_region", "global_mean")) {
    res_m <- suppressMessages(
      .muffle_gleam_gap_warn(
        whep::build_energy_co2_extension(
          data = list(primary_prod = restr_prod),
          unclassified = mode
        )
      )
    )
    testthat::expect_identical(whep::whep_data_access(res_m), "restricted")
  }
  empty_r <- whep::whep_carry_access(base_prod[0L, ], tag)
  out0_r <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = empty_r))
  )
  testthat::expect_identical(nrow(out0_r), 0L)
  testthat::expect_identical(whep::whep_data_access(out0_r), "restricted")

  # data.table input: zero mutation, tibble output, no .internal.selfref leak.
  prod_dt <- data.table::as.data.table(base_prod)
  snap <- serialize(prod_dt, NULL)
  out_dt <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = prod_dt))
  )
  testthat::expect_identical(serialize(prod_dt, NULL), snap)
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  prod_dt_r <- whep::whep_carry_access(
    data.table::as.data.table(base_prod),
    tag
  )
  out_dt_r <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = prod_dt_r))
  )
  testthat::expect_identical(whep::whep_data_access(out_dt_r), "restricted")
  testthat::expect_null(attr(out_dt_r, ".internal.selfref"))
})

testthat::test_that("energy helper formatting, override schemas, and empty-gap branches work", {
  # Override schema adapters: iso3, polity_code, and legacy polity_area_code.
  ov_iso <- testthat::with_mocked_bindings(
    whep:::.energy_gleam_overrides(),
    .gleam_region_overrides = function() {
      tibble::tibble(iso3 = "TUV", gleam_region = "Oceania")
    }
  )
  ov_pol <- testthat::with_mocked_bindings(
    whep:::.energy_gleam_overrides(),
    .gleam_region_overrides = function() {
      tibble::tibble(
        polity_code = c("TUV-1800-2025", "UNKNOWN-2000-2025"),
        gleam_region = c("Oceania", "Oceania")
      )
    }
  )
  ov_pac <- testthat::with_mocked_bindings(
    whep:::.energy_gleam_overrides(),
    .gleam_region_overrides = function() {
      tibble::tibble(
        polity_area_code = c(227L, -999L),
        gleam_region = c("Oceania", "Oceania")
      )
    }
  )
  testthat::expect_identical(ov_iso$iso3, "TUV")
  testthat::expect_identical(ov_pol$iso3, "TUV")
  testthat::expect_identical(ov_pac$iso3, "TUV")

  # Unpriced label truncation (> 6 areas) and share formatting (positive & zero).
  many <- tibble::tibble(
    area_name = paste0("Area", seq_len(8L)),
    carcass_t = seq(8e6, 1e6, by = -1e6)
  )
  lbl_many <- whep:::.energy_unpriced_labels(many)
  testthat::expect_match(lbl_many, "Area1 \\(8 Mt\\)")
  testthat::expect_match(lbl_many, "; and 2 smaller$")
  lbl_few <- whep:::.energy_unpriced_labels(many[seq_len(3L), ])
  testthat::expect_false(grepl("smaller", lbl_few, fixed = TRUE))
  testthat::expect_identical(
    whep:::.energy_share_label(2.5e6, 1e7),
    "2.5 Mt (25%)"
  )
  testthat::expect_identical(whep:::.energy_share_label(0, 0), "0 Mt (NA%)")

  # Zero-row gap/dissolved informers are quiet no-ops.
  testthat::expect_no_warning(
    whep:::.warn_areas_gleam_cannot_group(
      "drop",
      gaps = whep:::.areas_gleam_cannot_group()[0L, ]
    )
  )
  testthat::expect_no_message(
    whep:::.inform_dissolved_grouped(
      rows = whep:::.energy_dissolved_rows()[0L, ]
    )
  )

  # Global-mean dressing fallback applies when a polity carries NA gleam_region.
  dressing <- whep:::.energy_dressing_by_group()
  global_bov <- mean(dressing$dressing[dressing$grp == "bovine"])
  hierarchy <- suppressMessages(whep:::.energy_hierarchy("polity_region"))
  na_reg_iso <- hierarchy$iso3[is.na(hierarchy$gleam_region)][1L]
  joined_d <- whep:::.energy_join_dressing(
    tibble::tibble(iso3 = na_reg_iso, grp = "bovine"),
    dressing,
    hierarchy
  )
  testthat::expect_equal(joined_d$dressing, global_bov)
})

# ---- Regression tests for verified mechanical bugs (W669) -----------------

testthat::test_that("polities with NA iso3c or unknown code report under drop and price under global_mean", {
  # Bug 1: 304 polities in whep::polity_regions carry iso3c = NA (e.g.
  # ADC-1937-1967) and unknown polities also resolve to NA iso3. They must
  # reach .energy_price_unclassified() and .report_unpriced_meat() instead of
  # vanishing silently.
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes",            1000,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", 100
  )
  prod <- dplyr::bind_rows(
    base,
    tibble::tribble(
      ~year, ~polity_code,        ~item_cbs_code, ~unit,               ~value,
      2000L, "ADC-1937-1967",     2731L,          "tonnes",            5000,
      2000L, "ADC-1937-1967",     961L,           "slaughtered_heads", 500,
      2000L, "UNKNOWN-2000-2025", 2731L,          "tonnes",            2000,
      2000L, "UNKNOWN-2000-2025", 961L,           "slaughtered_heads", 200
    )
  )

  # Default drop keeps USA numeric output bit-identical and warns on unpriced.
  usa_only <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = base))
  )
  warns_drop <- testthat::capture_warnings(
    out_drop <- whep::build_energy_co2_extension(
      data = list(primary_prod = prod)
    )
  )
  unpriced_w <- warns_drop[grepl("has no row for", warns_drop)]
  testthat::expect_length(unpriced_w, 1L)
  testthat::expect_match(unpriced_w, "2 reporting areas", fixed = TRUE)
  testthat::expect_identical(out_drop, usa_only)

  # Opt-in global_mean prices both polities at world-mean intensity & dressing.
  out_gm <- suppressMessages(
    .muffle_gleam_gap_warn(
      whep::build_energy_co2_extension(
        data = list(primary_prod = prod),
        unclassified = "global_mean"
      )
    )
  )
  testthat::expect_true("ADC-1937-1967" %in% out_gm$polity_code)
  testthat::expect_true("UNKNOWN-2000-2025" %in% out_gm$polity_code)
  gm_rows <- dplyr::filter(out_gm, .data$polity_code != "USA-1959-2025")
  testthat::expect_true(all(
    gm_rows$method_energy == "GLEAM_3.0_energy_meat_global_mean"
  ))
  testthat::expect_true(all(is.finite(gm_rows$impact_u) & gm_rows$impact_u > 0))
  # Exact analytical global-mean check: 5000 t * 1000 / global_d * global_ef.
  global_d <- mean(
    whep:::.energy_dressing_by_group()$dressing[
      whep:::.energy_dressing_by_group()$grp == "bovine"
    ]
  )
  global_ef <- whep:::.energy_global_intensity()$ef_global[
    whep:::.energy_global_intensity()$grp == "bovine"
  ]
  adc_imp <- sum(out_gm$impact_u[out_gm$polity_code == "ADC-1937-1967"])
  testthat::expect_equal(
    adc_imp,
    5000 * 1000 / global_d * global_ef,
    tolerance = 1e-10
  )
})

testthat::test_that("negative or non-finite slaughtered_heads abort cleanly", {
  # Bug 2: mixed +20 / -10 heads inflated CO2e to 200%, and Inf heads dropped
  # 100% of group CO2e via Inf / Inf = NaN.
  p_mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes",            1000,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", 20,
    2000L, "USA-1959-2025", 946L,           "slaughtered_heads", -10
  )
  p_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes",            1000,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", Inf,
    2000L, "USA-1959-2025", 946L,           "slaughtered_heads", 100
  )
  p_ninf <- dplyr::mutate(
    p_inf,
    value = dplyr::if_else(is.infinite(.data$value), -Inf, .data$value)
  )
  p_nan <- dplyr::mutate(
    p_inf,
    value = dplyr::if_else(is.infinite(.data$value), NaN, .data$value)
  )

  for (bad in list(p_mixed, p_inf, p_ninf, p_nan)) {
    .muffle_gleam_gap_warn(
      testthat::expect_error(
        whep::build_energy_co2_extension(data = list(primary_prod = bad)),
        class = "whep_energy_invalid_values"
      )
    )
  }

  # Genuine NA slaughtered_heads still aggregates without triggering the NaN
  # validation error.
  p_na <- dplyr::mutate(
    p_inf,
    value = dplyr::if_else(is.infinite(.data$value), NA_real_, .data$value)
  )
  out_na <- .muffle_gleam_gap_warn(
    whep::build_energy_co2_extension(data = list(primary_prod = p_na))
  )
  testthat::expect_true(all(is.finite(out_na$impact_u)))
})

testthat::test_that("non-positive dressing and non-finite carcass or impact_u abort cleanly", {
  # Bug 3: dressing_percent == 0 passed .energy_check_coef_mean() -> Inf CO2e,
  # and Inf carcass tonnes survived .energy_finalise_extension().
  pct_zero <- tibble::tribble(
    ~species, ~production_system, ~gleam_region, ~dressing_percent,
    "Pigs",   "Industrial",       "WE",          0,
    "Pigs",   "Industrial",       "NA",          71
  )
  pct_neg <- dplyr::mutate(
    pct_zero,
    dressing_percent = dplyr::if_else(.data$gleam_region == "WE", -5, 71)
  )
  testthat::expect_error(
    whep:::.energy_dressing_by_group(pct_zero),
    class = "whep_energy_missing_coef"
  )
  testthat::expect_error(
    whep:::.energy_dressing_by_group(pct_neg),
    class = "whep_energy_missing_coef"
  )

  p_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes",            Inf,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", 100
  )
  .muffle_gleam_gap_warn(
    testthat::expect_error(
      whep::build_energy_co2_extension(data = list(primary_prod = p_inf)),
      class = "whep_energy_invalid_values"
    )
  )

  ext_inf <- tibble::tibble(
    year = 2000L,
    polity_code = "USA-1959-2025",
    item_cbs_code = 961L,
    ef_scope = "country",
    impact_u = Inf
  )
  testthat::expect_error(
    whep:::.energy_finalise_extension(ext_inf, "gleam"),
    class = "whep_energy_invalid_values"
  )
})

testthat::test_that("missing required columns in primary_prod abort cleanly", {
  # Bug 4: omitting item_cbs_code returned 0 rows silently; omitting year or
  # value crashed with raw object-not-found errors.
  valid <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes", 100
  )
  for (col in c("item_cbs_code", "year", "value")) {
    bad <- dplyr::select(valid, -dplyr::all_of(col))
    .muffle_gleam_gap_warn(
      testthat::expect_error(
        whep::build_energy_co2_extension(data = list(primary_prod = bad)),
        paste0("Missing columns.*", col)
      )
    )
  }
})

testthat::test_that("dropped unpriced polities do not emit missing-head warnings and grammar pluralises", {
  # Bug 5: unpriced rows with NA co2e_kg used to trigger a spurious
  # "lack slaughtered-head counts" warning under unclassified = "drop", and
  # singular n_miss == 1 printed "1 country-year meat group lack".
  p_drop <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,               ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes",            1000,
    2000L, "USA-1959-2025", 961L,           "slaughtered_heads", 100,
    2000L, "ROW-1850-2025", 2731L,          "tonnes",            500,
    2000L, "ADC-1937-1967", 2731L,          "tonnes",            250
  )
  w_drop <- testthat::capture_warnings(
    whep::build_energy_co2_extension(data = list(primary_prod = p_drop))
  )
  testthat::expect_false(any(grepl("slaughtered-head", w_drop)))

  p_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes", 1000
  )
  w_one <- testthat::capture_warnings(
    whep::build_energy_co2_extension(data = list(primary_prod = p_one))
  )
  testthat::expect_true(any(grepl(
    "1 country-year meat group lacks slaughtered-head counts\\.",
    w_one
  )))

  p_two <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2000L, "USA-1959-2025", 2731L,          "tonnes", 1000,
    2000L, "USA-1959-2025", 2732L,          "tonnes", 500
  )
  w_two <- testthat::capture_warnings(
    whep::build_energy_co2_extension(data = list(primary_prod = p_two))
  )
  testthat::expect_true(any(grepl(
    "2 country-year meat groups lack slaughtered-head counts\\.",
    w_two
  )))
})
