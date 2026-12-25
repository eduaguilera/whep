testthat::test_that(".normalise_feed_cbs accepts raw long CBS pins", {
  raw <- tibble::tribble(
    ~Year, ~polity_code,    ~item_code, ~Element, ~Value,
    2000,  "ARM-1991-2025", 2514,       "Feed",   10,
    2000,  "ARM-1991-2025", 2514,       "Food",    5,
    2000,  "ARM-1991-2025", 2514,       "Feed",    2
  )

  out <- whep:::.normalise_feed_cbs(raw)

  testthat::expect_equal(
    names(out),
    c("year", "polity_code", "item_cbs_code", "feed")
  )
  testthat::expect_equal(out$feed, 12)
  testthat::expect_null(attr(out, ".internal.selfref"))
})

testthat::test_that("get_feed_intake builds internally instead of reading feed_intake pin", {
  testthat::local_mocked_bindings(
    get_wide_cbs = function(...) whep:::.example_get_wide_cbs(),
    get_primary_production = function(...) whep:::.ex_get_primary_prod(),
    # The residue crop mix that converts CBS residue feed to dry matter
    # (whep#1215).
    get_primary_residues = function(...) {
      whep:::.example_get_primary_residues()
    },
    whep_read_file = function(name, ...) {
      if (identical(name, "feed_intake")) {
        stop("feed_intake pin should not be read", call. = FALSE)
      }
      tibble::tibble()
    }
  )

  # Builds from cbs / production via redistribute_feed, never a feed_intake pin
  # (the mock errors if that pin is read). The toy fixture is a minimal, not a
  # coherent feed system, so the allocator can legitimately return no rows; the
  # contract shape is what this guards.
  out <- whep::get_feed_intake()

  testthat::expect_s3_class(out, "tbl_df")
  redist_cols <- c(
    "year",
    "polity_code",
    "territory",
    "sub_territory",
    "livestock_category",
    "item_cbs_code",
    "feed_group",
    "feed_quality",
    "demand_dm_t",
    "intake_dm_t",
    "scaling_factor",
    "hierarchy_level",
    "requested_item",
    "source_compartment",
    "fixed_demand",
    "method_feed_eligibility"
  )
  testthat::expect_true(all(redist_cols %in% names(out)))

  cbs_out <- whep::get_feed_intake(format = "cbs")
  testthat::expect_s3_class(cbs_out, "tbl_df")
  cbs_cols <- c(
    "year",
    "polity_code",
    "live_anim_code",
    "item_cbs_code",
    "feed_type",
    "supply",
    "intake",
    "intake_dry_matter",
    "loss",
    "loss_share"
  )
  testthat::expect_true(all(cbs_cols %in% names(cbs_out)))
})

testthat::test_that("buffalo dairy products use dairy Bouwman demand in builder", {
  regs <- tibble::tibble(
    polity_code = "CHN-1950-2025",
    region_bouwman = "East Asia"
  )
  fcr <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)

  buffalo_demand <- function(item_prod_code) {
    primary <- tibble::tibble(
      year = 1995L,
      polity_code = "CHN-1950-2025",
      item_prod_code = item_prod_code,
      unit = "tonnes",
      value = 1
    )

    whep:::.build_feed_demand_fcr(
      primary,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr
    ) |>
      dplyr::filter(.data$feed_type == "grass") |>
      dplyr::pull(.data$demand_aft)
  }

  meat_grass <- buffalo_demand(947)
  milk_grass <- buffalo_demand(951)

  testthat::expect_gt(meat_grass, 40)
  testthat::expect_lt(milk_grass, 1.1)
  testthat::expect_lt(milk_grass, meat_grass / 20)
})

# whep#467 --------------------------------------------------------------------
#
# Reporting bucket ROW-1850-2025 (Rest of World) folds 62 FAOSTAT areas, 58 of
# which have a Bouwman feed region of their own. The fold keeps none of them,
# so the bucket row carried region = NA and every join keyed on the region
# missed. Measured on a full get_primary_production() at the parent commit:
# bucket 999's 808,638,528 t of dry-matter demand (0.131% of world demand,
# demand_tier = "ipcc") was dropped in full by .build_feed_mix(), and with
# demand_tier = "fcr" the bucket produced no demand at all -- 191 areas instead
# of 194. The continent residuals 901-905 have the same gap but carry no
# production row at all.

testthat::test_that(".feed_region_lookup gives Rest of World a weighted mix", {
  lookup <- whep:::.feed_region_lookup()
  row <- dplyr::filter(lookup, .data$polity_code == "ROW-1850-2025")

  testthat::expect_false("area_code" %in% names(lookup))
  testthat::expect_gt(nrow(row), 1L)
  testthat::expect_equal(sum(row$region_weight), 1)
  testthat::expect_true(all(!is.na(row$region_bouwman)))
  # The mix must be expressible in the coefficient table it keys.
  testthat::expect_true(all(
    row$region_bouwman %in% whep::conv_bouwman$region_bouwman
  ))
})

testthat::test_that("region_fallback 'none' is the pre-467 status quo", {
  status_quo <- whep:::.feed_region_lookup(fallback = "none")

  testthat::expect_false("ROW-1850-2025" %in% status_quo$polity_code)
  testthat::expect_true(all(status_quo$region_weight == 1))
  # One polity_code, one region: the fallback must not disturb resolved polities.
  testthat::expect_equal(
    nrow(status_quo),
    dplyr::n_distinct(status_quo$polity_code)
  )
  resolved <- whep:::.feed_region_lookup() |>
    dplyr::filter(.data$polity_code != "ROW-1850-2025")
  testthat::expect_equal(
    dplyr::arrange(resolved, .data$polity_code),
    dplyr::arrange(status_quo, .data$polity_code)
  )
})

testthat::test_that("the Rest-of-World weights come from FABIO RoW members", {
  members <- whep::polity_area_crosswalk |>
    tibble::as_tibble() |>
    dplyr::filter(
      !is.na(.data$area_code),
      .data$fabio_code %in% 999L,
      .data$area_code != 999L
    )
  herds <- whep:::.row_member_herds()

  testthat::expect_true(all(herds$member_area_code %in% members$area_code))
  testthat::expect_true(all(herds$livestock_units > 0))
  # Each member's region is the one the crosswalk itself publishes for it, so a
  # polities re-sync that moves a member shows up here rather than silently.
  published <- whep::polity_area_crosswalk |>
    tibble::as_tibble() |>
    dplyr::distinct(
      member_area_code = as.integer(.data$area_code),
      region_bouwman = .data$region
    ) |>
    dplyr::filter(.data$member_area_code %in% herds$member_area_code)
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(herds, "member_area_code", "region_bouwman"),
      .data$member_area_code
    ),
    dplyr::arrange(published, .data$member_area_code)
  )
})

testthat::test_that("continent residuals stay unmapped, deliberately", {
  # RAFR/RASI/REUR/RLAM/RNAM (901-905) span several Bouwman regions each and
  # carry no production row at all, so no weight can be measured for them.
  # Pinned so it reads as a decision, not an oversight.
  unmapped <- c(
    "RAFR-1850-2025",
    "RASI-1850-2025",
    "REUR-1850-2025",
    "RLAM-1850-2025",
    "RNAM-1850-2025"
  )
  lookup <- whep:::.feed_region_lookup()
  testthat::expect_equal(sum(lookup$polity_code %in% unmapped), 0L)
  # ROCE-1850-2025 (906, Oceania Other) resolves directly from the crosswalk.
  cw_lookup <- whep:::.feed_region_lookup(whep::polity_area_crosswalk)
  testthat::expect_equal(
    dplyr::filter(
      cw_lookup,
      .data$polity_code == "ROCE-1850-2025"
    )$region_bouwman,
    "Oceania"
  )
})

testthat::test_that("a weighted region lookup averages the regions it mixes", {
  fcr <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)
  primary <- tibble::tibble(
    year = 1995L,
    polity_code = "ROW-1850-2025",
    item_prod_code = 867,
    unit = "tonnes",
    value = 100
  )
  demand_of <- function(regs) {
    whep:::.build_feed_demand_fcr(
      primary,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr
    ) |>
      dplyr::summarise(demand_aft = sum(.data$demand_aft), .by = "feed_type") |>
      dplyr::arrange(.data$feed_type)
  }

  halves <- tibble::tibble(
    polity_code = "ROW-1850-2025",
    region_bouwman = c("Middle East", "OECD Europe"),
    region_weight = c(0.5, 0.5)
  )
  mixed <- demand_of(halves)
  expected <- halves$region_bouwman |>
    purrr::map(\(r) {
      demand_of(tibble::tibble(
        polity_code = "ROW-1850-2025",
        region_bouwman = r
      ))
    }) |>
    dplyr::bind_rows() |>
    dplyr::summarise(
      demand_aft = sum(.data$demand_aft) / 2,
      .by = "feed_type"
    ) |>
    dplyr::arrange(.data$feed_type)

  testthat::expect_gt(nrow(mixed), 0L)
  testthat::expect_equal(mixed, expected)
})

# whep#222 --------------------------------------------------------------------
#
# `.build_feed_demand` used to compute `demand_tot` / `demand_share` and join
# in `graniv_grazers` from `.feed_animal_type_lookup`, none of which the sole
# caller (`.build_feed_demand_codes`) reads -- it immediately summarises down
# to `demand_aft`. Guard the contract: those columns stay gone, and the
# columns that remain carry the same values as before the columns existed.

testthat::test_that(".build_feed_demand drops the dead columns", {
  regs <- tibble::tibble(
    polity_code = "CHN-1950-2025",
    region_bouwman = "East Asia"
  )
  fcr <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)
  primary <- tibble::tibble(
    year = 1995L,
    polity_code = "CHN-1950-2025",
    item_prod_code = 947,
    unit = "tonnes",
    value = 1200
  )

  out <- whep:::.build_feed_demand(
    primary,
    whep::items_prod_full,
    whep::animals_codes,
    whep::conv_krausmann,
    regs,
    fcr
  )

  testthat::expect_false(any(
    c("demand_tot", "demand_share", "graniv_grazers") %in% names(out)
  ))
  testthat::expect_true(all(
    c("year", "polity_code", "live_anim_code", "feed_type", "demand_aft") %in%
      names(out)
  ))
  testthat::expect_gt(sum(out$demand_aft, na.rm = TRUE), 0)
  testthat::expect_null(attr(out, ".internal.selfref"))
})

# whep#1151 --------------------------------------------------------------------
#
# The per-head path books `heads * conv_krausmann$conversion` in `demand_aft`,
# which `.build_feed_demand_codes()` names `demand_dm_t`. One head must
# therefore demand exactly its `conversion` in tonnes DM, summed over feed
# types (the grazer DM shares sum to one), for the unit to hold end to end.

testthat::test_that("per head demand is conversion tonnes DM per head", {
  regs <- tibble::tibble(
    polity_code = "CHN-1950-2025",
    region_bouwman = "East Asia"
  )
  fcr <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)
  primary <- tibble::tibble(
    year = 1995L,
    polity_code = "CHN-1950-2025",
    item_prod_code = c(1096, 1126),
    unit = "heads",
    value = c(1, 250)
  )

  out <- whep:::.build_feed_demand_head(
    primary,
    whep::conv_krausmann,
    regs,
    fcr
  ) |>
    dplyr::summarise(
      demand_aft = sum(.data$demand_aft),
      .by = "live_anim_code"
    ) |>
    dplyr::arrange(.data$live_anim_code)

  per_head <- whep::conv_krausmann |>
    dplyr::filter(.data$item_cbs_code %in% c(1096, 1126)) |>
    dplyr::arrange(.data$item_cbs_code) |>
    dplyr::pull(conversion)

  testthat::expect_equal(out$live_anim_code, c(1096L, 1126L))
  testthat::expect_equal(out$demand_aft, per_head * c(1, 250))
})

testthat::test_that(".normalise_feed_cbs aborts on feed carried in non-tonnes rows", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~feed,
    2000L, "ARM-1991-2025", 2514L,          "tonnes", 10,
    2000L, "ARM-1991-2025", 866L,           "heads",   0,
    2000L, "ARM-1991-2025", 867L,           NA,        5
  )
  # Heads rows with zero feed and unlabelled rows are the normal shape: no
  # change to the output.
  out <- whep:::.normalise_feed_cbs(cbs)
  testthat::expect_equal(out$feed, c(10, 0, 5))
  cbs$feed[[2]] <- 3
  testthat::expect_error(
    whep:::.normalise_feed_cbs(cbs),
    class = "whep_feed_cbs_units"
  )
})

# Policy 11: pure polity_code-only execution and numerical parity --------------

testthat::test_that(".normalise_feed_cbs and .normalise_feed_primary run on polity_code", {
  raw_cbs <- tibble::tribble(
    ~Year, ~polity_code,    ~item_code, ~Element, ~Value,
    2000,  "ESP-1800-2025", 2514L,      "Feed",   10,
    2000,  "ESP-1800-2025", 2514L,      "Food",    5,
    2000,  "ESP-1800-2025", 2514L,      "Feed",    2
  )
  out_cbs <- whep:::.normalise_feed_cbs(raw_cbs)
  testthat::expect_equal(
    names(out_cbs),
    c("year", "polity_code", "item_cbs_code", "feed")
  )
  testthat::expect_false("area_code" %in% names(out_cbs))
  testthat::expect_equal(out_cbs$polity_code, "ESP-1800-2025")
  testthat::expect_equal(out_cbs$feed, 12)

  # reporting_polity_code promotes cleanly without area_code.
  rep_cbs <- dplyr::rename(raw_cbs, reporting_polity_code = polity_code)
  testthat::expect_equal(whep:::.normalise_feed_cbs(rep_cbs), out_cbs)

  raw_prod <- tibble::tibble(
    Year = 1995,
    polity_code = "CHN-1950-2025",
    item_code = 947L,
    unit = "tonnes",
    value = 1200
  )
  out_prod <- whep:::.normalise_feed_primary(raw_prod)
  testthat::expect_false("area_code" %in% names(out_prod))
  testthat::expect_type(out_prod$polity_code, "character")
  testthat::expect_equal(out_prod$polity_code, "CHN-1950-2025")
})

testthat::test_that(".feed_region_lookup supports pure polity_regions with RoW parity", {
  cw_row <- whep:::.feed_region_lookup(whep::polity_area_crosswalk) |>
    dplyr::filter(.data$polity_code == "ROW-1850-2025") |>
    dplyr::arrange(.data$region_bouwman)

  polity_lut <- whep:::.feed_region_lookup(whep::polity_regions)
  testthat::expect_false("area_code" %in% names(polity_lut))
  testthat::expect_true("polity_code" %in% names(polity_lut))

  polity_row <- polity_lut |>
    dplyr::filter(.data$polity_code == "ROW-1850-2025") |>
    dplyr::arrange(.data$region_bouwman)
  testthat::expect_equal(sum(polity_row$region_weight), 1)
  testthat::expect_equal(polity_row$region_bouwman, cw_row$region_bouwman)
  testthat::expect_equal(polity_row$region_weight, cw_row$region_weight)

  none_lut <- whep:::.feed_region_lookup(
    whep::polity_regions,
    fallback = "none"
  )
  testthat::expect_false("ROW-1850-2025" %in% none_lut$polity_code)
})

testthat::test_that("feed demand builders run on pure polity_code with exact parity", {
  fcr <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)
  regs_polity <- whep:::.feed_region_lookup(whep::polity_regions)

  prod_legacy <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit,    ~value,
    1995L, 41L,        947L,            "tonnes", 1200,
    1995L, 41L,        951L,            "tonnes",  500,
    1995L, 41L,       1096L,            "heads",   250,
    1995L, 203L,       867L,            "tonnes",  300,
    1995L, 999L,       867L,            "tonnes",  100
  )
  prod_polity <- prod_legacy |>
    dplyr::mutate(
      polity_code = dplyr::case_when(
        area_code == 41L ~ "CHN-1950-2025",
        area_code == 203L ~ "ESP-1800-2025",
        area_code == 999L ~ "ROW-1850-2025"
      )
    ) |>
    dplyr::select(-area_code)

  dem_from_legacy <- whep:::.build_feed_demand(
    prod_legacy,
    whep::items_prod_full,
    whep::animals_codes,
    whep::conv_krausmann,
    regs_polity,
    fcr
  ) |>
    dplyr::arrange(year, polity_code, live_anim_code, feed_type)

  dem_polity <- whep:::.build_feed_demand(
    prod_polity,
    whep::items_prod_full,
    whep::animals_codes,
    whep::conv_krausmann,
    regs_polity,
    fcr
  ) |>
    dplyr::arrange(year, polity_code, live_anim_code, feed_type)

  testthat::expect_false("area_code" %in% names(dem_polity))
  testthat::expect_true("polity_code" %in% names(dem_polity))
  testthat::expect_equal(dem_polity, dem_from_legacy, tolerance = 1e-12)
  testthat::expect_null(attr(dem_polity, ".internal.selfref"))

  # Weighted custom polity_code region mix averages the regions cleanly.
  halves <- tibble::tibble(
    polity_code = "ROW-1850-2025",
    region_bouwman = c("Middle East", "OECD Europe"),
    region_weight = c(0.5, 0.5)
  )
  row_only <- dplyr::filter(prod_polity, polity_code == "ROW-1850-2025")
  mixed <- whep:::.build_feed_demand_fcr(
    row_only,
    whep::items_prod_full,
    whep::animals_codes,
    halves,
    fcr
  ) |>
    dplyr::arrange(feed_type)
  expected <- halves$region_bouwman |>
    purrr::map(\(r) {
      whep:::.build_feed_demand_fcr(
        row_only,
        whep::items_prod_full,
        whep::animals_codes,
        tibble::tibble(polity_code = "ROW-1850-2025", region_bouwman = r),
        fcr
      )
    }) |>
    dplyr::bind_rows() |>
    dplyr::summarise(
      demand_aft = sum(.data$demand_aft) / 2,
      .by = c("year", "polity_code", "live_anim", "live_anim_code", "feed_type")
    ) |>
    dplyr::arrange(feed_type)
  testthat::expect_equal(mixed, expected, tolerance = 1e-12)

  # Empty feed intake defaults to polity_code.
  empty_fi <- whep:::.empty_feed_intake()
  testthat::expect_true("polity_code" %in% names(empty_fi))
  testthat::expect_false("area_code" %in% names(empty_fi))
  testthat::expect_type(empty_fi$polity_code, "character")
})

testthat::test_that(".build_bouwman_fcr interpolates anchors, boundaries, and sparse fixtures", {
  # Full span check: pre-1950 carry-back, 1950-1970, 1970-1995, 1995-2030,
  # and post-2030 carry-forward.
  yrs <- c(1850L, 1950L, 1960L, 1970L, 1982L, 1995L, 2010L, 2030L, 2040L)
  fcr <- whep:::.build_bouwman_fcr(whep::conv_bouwman, yrs)
  testthat::expect_null(attr(fcr, ".internal.selfref"))
  testthat::expect_identical(
    names(fcr),
    c("year", "region_bouwman", "item_bouwman", "feed_type", "fcr")
  )
  testthat::expect_false(anyNA(fcr$region_bouwman))

  # Carry-backward before 1950 equals 1950; carry-forward after 2030 equals 2030.
  y1850 <- dplyr::filter(fcr, .data$year == 1850L) |>
    dplyr::arrange(.data$region_bouwman, .data$item_bouwman, .data$feed_type)
  y1950 <- dplyr::filter(fcr, .data$year == 1950L) |>
    dplyr::arrange(.data$region_bouwman, .data$item_bouwman, .data$feed_type)
  testthat::expect_equal(y1850$fcr, y1950$fcr, tolerance = 1e-12)

  y2030 <- dplyr::filter(fcr, .data$year == 2030L) |>
    dplyr::arrange(.data$region_bouwman, .data$item_bouwman, .data$feed_type)
  y2040 <- dplyr::filter(fcr, .data$year == 2040L) |>
    dplyr::arrange(.data$region_bouwman, .data$item_bouwman, .data$feed_type)
  testthat::expect_equal(y2040$fcr, y2030$fcr, tolerance = 1e-12)

  # Single-year call matches exact slice of multi-year call.
  fcr_1982 <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1982L)
  y1982 <- dplyr::filter(fcr, .data$year == 1982L)
  testthat::expect_equal(fcr_1982, y1982, tolerance = 1e-12)

  # Sparse-anchor fixture (one series has only 1970 & 2030, another only 1995).
  sparse <- tibble::tribble(
    ~year, ~region,       ~item_bouwman,  ~feedtype,    ~conversion,
    1970L, "OECD Europe", "Beef cattle",  "grass",      10,
    1970L, "OECD Europe", "Beef cattle",  "scavenging",  2,
    2030L, "OECD Europe", "Beef cattle",  "grass",      22,
    2030L, "OECD Europe", "Beef cattle",  "scavenging",  2,
    1995L, "East Asia",   "Beef cattle",  "grass",      15,
    1995L, "East Asia",   "Beef cattle",  "scavenging",  5
  )
  out_sp <- whep:::.build_bouwman_fcr(sparse, c(1970L, 2000L, 2030L))
  eu_2000 <- dplyr::filter(
    out_sp,
    .data$region_bouwman == "OECD Europe",
    .data$feed_type == "grass",
    .data$year == 2000L
  )$fcr
  ea_all <- dplyr::filter(
    out_sp,
    .data$region_bouwman == "East Asia",
    .data$feed_type == "grass"
  )$fcr
  testthat::expect_equal(eu_2000, 16, tolerance = 1e-12)
  testthat::expect_equal(ea_all, c(15, 15, 15), tolerance = 1e-12)
})

testthat::test_that("feed_intake_build helpers preserve whep_restricted_tbl provenance", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  cbs_wide <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "ESP-1800-2025", 2514L,          100
  )
  cbs_long <- tibble::tribble(
    ~Year, ~polity_code,    ~item_code, ~Element, ~Value,
    2000L, "ESP-1800-2025", 2514L,      "Feed",   100
  )
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    1995L, "CHN-1950-2025", 947L,            "tonnes", 1200,
    1995L, "CHN-1950-2025", 1096L,           "heads",   250
  )
  regs <- whep:::.feed_region_lookup(whep::polity_regions)
  fcr <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)

  out_w <- whep:::.normalise_feed_cbs(mark_res(cbs_wide))
  out_l <- whep:::.normalise_feed_cbs(mark_res(cbs_long))
  out_p <- whep:::.normalise_feed_primary(mark_res(prod))
  out_fcr <- whep:::.build_bouwman_fcr(mark_res(whep::conv_bouwman), 1995L)
  out_dem <- whep:::.build_feed_demand(
    mark_res(prod),
    whep::items_prod_full,
    whep::animals_codes,
    whep::conv_krausmann,
    regs,
    fcr
  )

  for (res in list(out_w, out_l, out_p, out_fcr, out_dem)) {
    testthat::expect_s3_class(res, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
    testthat::expect_null(attr(res, ".internal.selfref"))
  }
})

# --- Expanded offline invariants, edge cases, and branch coverage -------------

testthat::test_that(".normalise_feed_cbs handles empty, no-feed, messy labels, units, and legacy keys", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  # Long CBS with no Feed rows returns typed 0-row tibble keeping provenance.
  no_feed <- tibble::tribble(
    ~Year, ~polity_code,    ~item_code, ~Element, ~Value,
    2000L, "ESP-1800-2025", 2514L,      "Food",   10,
    2000L, "ESP-1800-2025", 2514L,      "Export",  4
  )
  out_nf <- whep:::.normalise_feed_cbs(mark_res(no_feed))
  testthat::expect_equal(nrow(out_nf), 0L)
  testthat::expect_named(
    out_nf,
    c("year", "polity_code", "item_cbs_code", "feed")
  )
  testthat::expect_identical(whep::whep_data_access(out_nf), "restricted")

  # Messy Element casing/trailing punctuation and NA Value aggregate cleanly.
  messy <- tibble::tribble(
    ~YEAR, ~polity_code,    ~Item_Code, ~ELEMENT,  ~VALUE,
    2000L, "ESP-1800-2025", 2514L,      "FEED",    10,
    2000L, "ESP-1800-2025", 2514L,      "Feed ",    5,
    2000L, "ESP-1800-2025", 2514L,      "feed!",   NA_real_,
    2000L, "ESP-1800-2025", 2514L,      "Feed (t)", 99
  )
  out_messy <- whep:::.normalise_feed_cbs(messy)
  testthat::expect_equal(nrow(out_messy), 1L)
  testthat::expect_equal(out_messy$feed, 15)

  # 0-row wide CBS preserves schema and restricted provenance.
  wide0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    feed = numeric()
  )
  out_w0 <- whep:::.normalise_feed_cbs(mark_res(wide0))
  testthat::expect_equal(nrow(out_w0), 0L)
  testthat::expect_identical(whep::whep_data_access(out_w0), "restricted")

  # Non-tonnes unit with NA feed is tolerated; negative feed and multiple bad
  # units abort with whep_feed_cbs_units naming every bad unit.
  ok_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,   ~feed,
    2000L, "ESP-1800-2025", 866L,           "heads", NA_real_
  )
  testthat::expect_equal(whep:::.normalise_feed_cbs(ok_na)$feed, NA_real_)

  bad_units <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,     ~feed,
    2000L, "ESP-1800-2025", 866L,           "heads",   -2,
    2000L, "ESP-1800-2025", 1057L,          "1000 No",  4
  )
  err <- testthat::expect_error(
    whep:::.normalise_feed_cbs(bad_units),
    class = "whep_feed_cbs_units"
  )
  testthat::expect_match(conditionMessage(err), "heads")
  testthat::expect_match(conditionMessage(err), "1000 No")

  # Missing required column aborts cleanly.
  testthat::expect_error(
    whep:::.normalise_feed_cbs(tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2514L
    ))
  )

  # Legacy area_code promotes to polity_code and drops area_code.
  leg_wide <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    2000L, 203L,       2514L,          25
  )
  out_leg <- whep:::.normalise_feed_cbs(leg_wide)
  testthat::expect_false("area_code" %in% names(out_leg))
  testthat::expect_equal(out_leg$polity_code, "ESP-1800-2025")
  testthat::expect_equal(out_leg$feed, 25)
})

testthat::test_that(".normalise_feed_primary renames aliases, drops area_code, and guards missing cols", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  raw <- tibble::tibble(
    Year = 1995,
    area_code = 203L,
    Item_Code = 867L,
    Item_Code_CBS = 2731L,
    live_anim_code = 866L,
    unit = "tonnes",
    value = 400
  )
  out <- whep:::.normalise_feed_primary(raw)
  testthat::expect_identical(
    names(out),
    c(
      "year",
      "polity_code",
      "item_prod_code",
      "item_cbs_code",
      "live_anim_code",
      "unit",
      "value"
    )
  )
  testthat::expect_true(is.integer(out$year))
  testthat::expect_equal(out$polity_code, "ESP-1800-2025")
  testthat::expect_equal(out$item_prod_code, 867L)
  testthat::expect_equal(out$item_cbs_code, 2731L)
  testthat::expect_equal(out$live_anim_code, 866L)

  # 0-row primary keeps schema and restricted provenance.
  p0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    unit = character(),
    value = numeric()
  )
  out0 <- whep:::.normalise_feed_primary(mark_res(p0))
  testthat::expect_equal(nrow(out0), 0L)
  testthat::expect_identical(whep::whep_data_access(out0), "restricted")

  # Missing required column aborts cleanly.
  testthat::expect_error(
    whep:::.normalise_feed_primary(tibble::tibble(
      year = 1995L,
      polity_code = "ESP-1800-2025",
      item_prod_code = 867L,
      unit = "tonnes"
    ))
  )

  # Non-data-frame input passes through .feed_ensure_polity unchanged.
  testthat::expect_identical(whep:::.feed_ensure_polity("not_a_df"), "not_a_df")
})

testthat::test_that(".build_bouwman_fcr conserves monogastric FCR, applies 1950 floor, and matches fallback", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  # Empty years or 0-row conv_bouwman return empty schema with provenance.
  cb_res <- mark_res(whep::conv_bouwman)
  empty_yrs <- whep:::.build_bouwman_fcr(cb_res, integer())
  empty_cb <- whep:::.build_bouwman_fcr(cb_res[0, ], 1995L)
  for (res in list(empty_yrs, empty_cb)) {
    testthat::expect_equal(nrow(res), 0L)
    testthat::expect_identical(
      names(res),
      c("year", "region_bouwman", "item_bouwman", "feed_type", "fcr")
    )
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
  }

  # Fast path and fallback path match to machine precision across full span.
  yrs <- c(1850L, 1950L, 1960L, 1970L, 1982L, 1995L, 2010L, 2030L, 2040L)
  fast <- whep:::.build_bouwman_fcr(whep::conv_bouwman, yrs) |>
    dplyr::arrange(year, region_bouwman, item_bouwman, feed_type)
  slow <- whep:::.build_bouwman_fcr_fallback(whep::conv_bouwman, yrs) |>
    dplyr::arrange(year, region_bouwman, item_bouwman, feed_type)
  testthat::expect_equal(fast, slow, tolerance = 1e-12)

  # Synthetic fixture: grazer scavenging share is 0.02 in RegionLow (< 0.1
  # floor in 1950) and 0.25 in RegionHigh (>= 0.1 floor). Pigs have no own
  # scavenging row -> synthetic scavenging added and total FCR conserved.
  synth <- tibble::tribble(
    ~year, ~region,      ~item_bouwman, ~feedtype,    ~conversion,
    1970L, "RegionLow",  "Beef cattle", "grass",      9.8,
    1970L, "RegionLow",  "Beef cattle", "scavenging", 0.2,
    1970L, "RegionLow",  "Pigs",        "crops",      4.0,
    1970L, "RegionLow",  "Pigs",        "residues",   1.0,
    1970L, "RegionHigh", "Beef cattle", "grass",      7.5,
    1970L, "RegionHigh", "Beef cattle", "scavenging", 2.5,
    1970L, "RegionHigh", "Pigs",        "crops",      4.0,
    1970L, "RegionHigh", "Pigs",        "residues",   1.0
  )
  out_s <- whep:::.build_bouwman_fcr(synth, c(1880L, 1950L, 1960L, 1970L))

  # Total Pigs FCR sums to 5.0 (= 4.0 + 1.0) in every region and year.
  pig_tot <- out_s |>
    dplyr::filter(.data$item_bouwman == "Pigs") |>
    dplyr::summarise(tot = sum(.data$fcr), .by = c("year", "region_bouwman"))
  testthat::expect_equal(
    pig_tot$tot,
    rep(5.0, nrow(pig_tot)),
    tolerance = 1e-12
  )

  # RegionLow 1950 scavenging floored to 0.1 -> Pigs scavenging = 5.0 * 0.1 = 0.5,
  # 1970 = 5.0 * 0.02 = 0.1, 1960 midpoint = 0.3, 1880 carried back = 0.5.
  low_scav <- out_s |>
    dplyr::filter(
      .data$region_bouwman == "RegionLow",
      .data$item_bouwman == "Pigs",
      .data$feed_type == "scavenging"
    ) |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(
    low_scav$fcr,
    c(0.5, 0.5, 0.3, 0.1),
    tolerance = 1e-12
  )

  # RegionHigh 1970 scavenging is 0.25 (>= 0.1) -> unchanged at 1.25 in 1950.
  high_scav <- out_s |>
    dplyr::filter(
      .data$region_bouwman == "RegionHigh",
      .data$item_bouwman == "Pigs",
      .data$feed_type == "scavenging"
    ) |>
    dplyr::pull(.data$fcr)
  testthat::expect_equal(high_scav, rep(1.25, 4L), tolerance = 1e-12)
})

testthat::test_that(".interp_bouwman_series tracks source tags for empty, complete, single-anchor, and sparse series", {
  # Empty input with include_source = TRUE includes source_<val_col>.
  empty_src <- whep:::.interp_bouwman_series(
    integer(),
    character(),
    character(),
    character(),
    numeric(),
    "fcr",
    1990:1995,
    include_source = TRUE
  )
  testthat::expect_equal(nrow(empty_src), 0L)
  testthat::expect_identical(
    names(empty_src),
    c(
      "year",
      "region_bouwman",
      "item_bouwman",
      "feed_type",
      "fcr",
      "source_fcr"
    )
  )

  # Single-anchor complete series (n_a == 1L).
  one <- whep:::.interp_bouwman_series(
    1995L,
    "OECD Europe",
    "Beef cattle",
    "grass",
    12,
    "fcr",
    c(1990L, 1995L, 2000L),
    include_source = TRUE
  )
  testthat::expect_equal(one$fcr, c(12, 12, 12))
  testthat::expect_equal(
    one$source_fcr,
    c(
      "First value carried backwards",
      "Original",
      "Last value carried forward"
    )
  )

  # Mixed complete + sparse (1 anchor, 2 anchors, and all-NA series).
  yr <- c(1970L, 1990L, 2010L, 1970L, 2010L, 1990L, 1970L)
  reg <- c(
    rep("Complete", 3L),
    rep("TwoAnchor", 2L),
    "OneAnchor",
    "AllNA"
  )
  item <- rep("Beef cattle", length(yr))
  ft <- rep("grass", length(yr))
  vals <- c(10, 20, 30, 10, 50, 7, NA_real_)
  out <- whep:::.interp_bouwman_series(
    yr,
    reg,
    item,
    ft,
    vals,
    "fcr",
    c(1960L, 1970L, 1980L, 1990L, 2010L, 2020L),
    include_source = TRUE
  )

  comp <- dplyr::filter(out, .data$region_bouwman == "Complete")
  testthat::expect_equal(comp$fcr, c(10, 10, 15, 20, 30, 30))
  testthat::expect_equal(
    comp$source_fcr,
    c(
      "First value carried backwards",
      "Original",
      "Linear interpolation",
      "Original",
      "Original",
      "Last value carried forward"
    )
  )

  two <- dplyr::filter(out, .data$region_bouwman == "TwoAnchor")
  testthat::expect_equal(two$fcr, c(10, 10, 20, 30, 50, 50))
  testthat::expect_equal(
    two$source_fcr,
    c(
      "First value carried backwards",
      "Original",
      "Linear interpolation",
      "Linear interpolation",
      "Original",
      "Last value carried forward"
    )
  )

  single <- dplyr::filter(out, .data$region_bouwman == "OneAnchor")
  testthat::expect_equal(single$fcr, rep(7, 6L))
  testthat::expect_equal(
    single$source_fcr,
    c(
      "First value carried backwards",
      "First value carried backwards",
      "First value carried backwards",
      "Original",
      "Last value carried forward",
      "Last value carried forward"
    )
  )

  all_na <- dplyr::filter(out, .data$region_bouwman == "AllNA")
  testthat::expect_true(all(is.na(all_na$fcr)))
  testthat::expect_equal(all_na$source_fcr, rep("Gap not filled", 6L))
})

testthat::test_that("feed demand builders conserve head mass under weighted regions and handle edge cases", {
  fcr95 <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)
  regs <- whep:::.feed_region_lookup(whep::polity_regions)

  # Head-demand mass conservation under ROW-1850-2025's 13-member weighted mix
  # and a custom 0.3 / 0.7 mix: sum(demand_aft) == heads * conversion.
  per_head_horse <- whep::conv_krausmann |>
    dplyr::filter(.data$item_cbs_code == 1096L) |>
    dplyr::pull(.data$conversion)
  p_row <- tibble::tibble(
    year = 1995L,
    polity_code = "ROW-1850-2025",
    item_prod_code = 1096L,
    unit = "heads",
    value = 40
  )
  dem_row <- whep:::.build_feed_demand_head(
    p_row,
    whep::conv_krausmann,
    regs,
    fcr95
  )
  testthat::expect_equal(
    sum(dem_row$demand_aft),
    40 * per_head_horse,
    tolerance = 1e-12
  )

  mix_30_70 <- tibble::tibble(
    polity_code = "ROW-1850-2025",
    region_bouwman = c("Middle East", "East Asia"),
    region_weight = c(0.3, 0.7)
  )
  dem_mix <- whep:::.build_feed_demand_head(
    p_row,
    whep::conv_krausmann,
    mix_30_70,
    fcr95
  )
  testthat::expect_equal(
    sum(dem_mix$demand_aft),
    40 * per_head_horse,
    tolerance = 1e-12
  )

  # Linearity invariant on FCR demand: scaling tonnage by 3 scales demand by 3.
  p_ton <- tibble::tibble(
    year = 1995L,
    polity_code = "ESP-1800-2025",
    item_prod_code = 867L,
    unit = "tonnes",
    value = 100
  )
  d1 <- whep:::.build_feed_demand_fcr(
    p_ton,
    whep::items_prod_full,
    whep::animals_codes,
    regs,
    fcr95
  ) |>
    dplyr::arrange(.data$feed_type)
  d3 <- whep:::.build_feed_demand_fcr(
    dplyr::mutate(p_ton, value = value * 3),
    whep::items_prod_full,
    whep::animals_codes,
    regs,
    fcr95
  ) |>
    dplyr::arrange(.data$feed_type)
  testthat::expect_equal(d3$demand_aft, d1$demand_aft * 3, tolerance = 1e-12)

  # Duplicate conv_krausmann code path sums across matching conversion rows.
  ck_dup <- tibble::tribble(
    ~item_cbs_code, ~species, ~conversion,
    1096L,          "Horses", 1.5,
    1096L,          "Horses", 2.5
  )
  p_chn_hd <- tibble::tibble(
    year = 1995L,
    polity_code = "CHN-1950-2025",
    item_prod_code = 1096L,
    unit = "heads",
    value = 10
  )
  dem_dup <- whep:::.build_feed_demand_head(p_chn_hd, ck_dup, regs, fcr95)
  testthat::expect_equal(
    sum(dem_dup$demand_aft),
    10 * (1.5 + 2.5),
    tolerance = 1e-12
  )

  # Edge cases returning 0 rows cleanly.
  p0 <- p_ton[0, ]
  p_na <- dplyr::mutate(p_ton, value = NA_real_)
  p_crop <- dplyr::mutate(p_ton, item_prod_code = 15L)
  p_unknown_pol <- dplyr::mutate(p_ton, polity_code = "ZZZ-1900-2025")
  fcr_na <- dplyr::mutate(fcr95, fcr = NA_real_)
  fcr_nograzer <- dplyr::filter(fcr95, .data$item_bouwman == "Pigs")

  for (res in list(
    whep:::.build_feed_demand_fcr(
      p0,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_fcr(
      p_ton,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95[0, ]
    ),
    whep:::.build_feed_demand_fcr(
      p_na,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_fcr(
      p_crop,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_fcr(
      p_ton,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr_na
    ),
    whep:::.build_feed_demand_fcr(
      p_unknown_pol,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_head(p0, whep::conv_krausmann, regs, fcr95),
    whep:::.build_feed_demand_head(p_ton, whep::conv_krausmann, regs, fcr95),
    whep:::.build_feed_demand_head(
      dplyr::mutate(p_chn_hd, value = NA_real_),
      whep::conv_krausmann,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_head(
      dplyr::mutate(p_chn_hd, item_prod_code = 999999L),
      whep::conv_krausmann,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand(
      p_unknown_pol,
      whep::items_prod_full,
      whep::animals_codes,
      whep::conv_krausmann,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand(
      p_chn_hd,
      whep::items_prod_full,
      whep::animals_codes,
      whep::conv_krausmann,
      regs,
      fcr_nograzer
    )
  )) {
    testthat::expect_equal(nrow(res), 0L)
    testthat::expect_identical(
      names(res),
      c(
        "year",
        "polity_code",
        "live_anim",
        "live_anim_code",
        "feed_type",
        "demand_aft"
      )
    )
  }

  # .build_feed_demand preserves restricted provenance even on 0-row inputs.
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  dem0_res <- whep:::.build_feed_demand(
    mark_res(p0),
    whep::items_prod_full,
    whep::animals_codes,
    whep::conv_krausmann,
    regs,
    fcr95
  )
  testthat::expect_equal(nrow(dem0_res), 0L)
  testthat::expect_identical(whep::whep_data_access(dem0_res), "restricted")
})

testthat::test_that("lookup, region-attachment, and empty-intake helpers cover all branches", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  # .feed_items_lookup deduplicates on item_cbs_code and carries provenance.
  it_raw <- tibble::tribble(
    ~item_cbs, ~item_cbs_code, ~feedtype_graniv, ~feedtype_grazers, ~Name_biomass,
    "Maize",   2514L,          "crops",          "crops",           "Maize",
    "Maize 2", 2514L,          "residues",       "residues",        "Other",
    "Wheat",   2511L,          "crops",          "crops",           "Wheat"
  )
  it_lut <- whep:::.feed_items_lookup(mark_res(it_raw))
  testthat::expect_equal(it_lut$item_cbs_code, c(2514L, 2511L))
  testthat::expect_equal(it_lut$item_cbs, c("Maize", "Wheat"))
  testthat::expect_identical(whep::whep_data_access(it_lut), "restricted")

  # .feed_prod_lookup drops NA item_prod_code and deduplicates.
  pr_raw <- tibble::tribble(
    ~item_prod_code, ~group,               ~live_anim, ~live_anim_code,
    867L,            "Livestock products", "Cattle",   866L,
    867L,            "Livestock products", "Duplicate", 866L,
    NA_integer_,     "Livestock products", "Missing",  999L
  )
  pr_lut <- whep:::.feed_prod_lookup(mark_res(pr_raw))
  testthat::expect_equal(nrow(pr_lut), 1L)
  testthat::expect_equal(pr_lut$live_anim, "Cattle")
  testthat::expect_identical(whep::whep_data_access(pr_lut), "restricted")

  # .feed_biomass_lookup deduplicates on Name_biomass and carries provenance.
  bm_raw <- tibble::tribble(
    ~Name_biomass, ~Product_kgDM_kgFM,
    "Maize",       0.86,
    "Maize",       0.50,
    "Wheat",       0.88
  )
  bm_lut <- whep:::.feed_biomass_lookup(mark_res(bm_raw))
  testthat::expect_equal(bm_lut$product_kgdm_kgfm, c(0.86, 0.88))
  testthat::expect_identical(whep::whep_data_access(bm_lut), "restricted")

  # .polity_feed_region_lookup keeps custom weights, area_code, and avoids
  # duplicating an explicit ROW-1850-2025 row.
  cw_wt <- tibble::tribble(
    ~polity_code,    ~region_bouwman, ~region_weight, ~area_code,
    "ESP-1800-2025", "OECD Europe",   1.0,            203L,
    "ROW-1850-2025", "Middle East",   0.6,            999L,
    "ROW-1850-2025", "East Asia",     0.4,            999L,
    NA_character_,   "Oceania",       1.0,            906L
  )
  lut_wt <- whep:::.feed_region_lookup(cw_wt, fallback = "member_mix")
  testthat::expect_equal(nrow(lut_wt), 3L)
  testthat::expect_true("area_code" %in% names(lut_wt))
  testthat::expect_equal(
    dplyr::filter(lut_wt, .data$polity_code == "ROW-1850-2025")$region_weight,
    c(0.6, 0.4)
  )

  # Crosswalk with area_code and no RoW gets RoW rows with area_code = 999L.
  cw_area <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    region = "OECD Europe",
    area_code = 203L
  )
  lut_area <- whep:::.feed_region_lookup(cw_area, fallback = "member_mix")
  row_area <- dplyr::filter(lut_area, .data$polity_code == "ROW-1850-2025")
  testthat::expect_true(all(row_area$area_code == 999L))
  testthat::expect_equal(sum(row_area$region_weight), 1, tolerance = 1e-12)

  testthat::expect_error(whep:::.feed_region_lookup(fallback = "bogus"))

  # .with_region_weight adds default weight = 1 only when absent.
  plain <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    region_bouwman = "OECD Europe"
  )
  testthat::expect_equal(whep:::.with_region_weight(plain)$region_weight, 1)
  weighted <- dplyr::mutate(plain, region_weight = 0.4)
  testthat::expect_equal(
    whep:::.with_region_weight(weighted)$region_weight,
    0.4
  )

  # .attach_polity_feed_region: 0-row, NULL regs_codes, and polity-only RoW
  # expansion via whep::polity_regions.
  df_base <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ROW-1850-2025"),
    v = c(1, 2)
  )
  att0 <- whep:::.attach_polity_feed_region(df_base[0, ], NULL)
  testthat::expect_equal(nrow(att0), 0L)
  testthat::expect_true(all(
    c("region_bouwman", "region_weight") %in% names(att0)
  ))

  att_null <- whep:::.attach_polity_feed_region(df_base, NULL)
  testthat::expect_equal(
    att_null$region_bouwman,
    c("OECD Europe", NA_character_)
  )
  testthat::expect_equal(att_null$region_weight, c(1, 1))

  att_row <- whep:::.attach_polity_feed_region(
    df_base,
    tibble::tibble(polity_code = "ROW-1850-2025")
  )
  row_exp <- dplyr::filter(att_row, .data$polity_code == "ROW-1850-2025")
  testthat::expect_gt(nrow(row_exp), 1L)
  testthat::expect_equal(sum(row_exp$region_weight), 1, tolerance = 1e-12)

  # .match_polity_feed_region mixed single + multi-row polity preserves rows
  # and propagates restricted provenance from regs_codes.
  df_mix <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ROW-1850-2025", "ZZZ-1900-2025"),
    v = c(10, 20, 30)
  )
  regs_mix <- mark_res(tibble::tribble(
    ~polity_code,    ~region_bouwman, ~region_weight,
    "ESP-1800-2025", "OECD Europe",   1.0,
    "ROW-1850-2025", "Middle East",   0.7,
    "ROW-1850-2025", "East Asia",     0.3
  ))
  matched <- whep:::.match_polity_feed_region(df_mix, regs_mix)
  testthat::expect_equal(nrow(matched), 4L)
  testthat::expect_identical(whep::whep_data_access(matched), "restricted")
  testthat::expect_true(is.na(
    dplyr::filter(matched, .data$polity_code == "ZZZ-1900-2025")$region_bouwman
  ))
  testthat::expect_equal(
    dplyr::filter(matched, .data$polity_code == "ZZZ-1900-2025")$region_weight,
    1
  )

  # .empty_feed_intake(local = TRUE) inserts sub_territory after polity_code.
  fi_loc <- whep:::.empty_feed_intake(local = TRUE)
  testthat::expect_equal(nrow(fi_loc), 0L)
  testthat::expect_identical(
    names(fi_loc)[1:3],
    c("year", "polity_code", "sub_territory")
  )
  testthat::expect_true(is.character(fi_loc$sub_territory))
})

testthat::test_that("Bouwman feed-class helpers resolve aliases, buffalo dairy, empty inputs, and long vectors", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  # Lowercase columns + buffalo dairy codes (951, 952, 953) vs meat (947),
  # including float-formatted "951.0" and numeric 952.0.
  dem_low <- tibble::tribble(
    ~live_anim, ~live_anim_code, ~item_prod_code,
    "Buffalo",  "946.0",         "951.0",
    "Buffalo",  "946",           "952",
    "Buffalo",  "946",           "953",
    "Buffalo",  "946",           "947",
    "Pigs",     "1049",          "1035"
  )
  out_low <- whep:::.assign_bouwman_feed_class(mark_res(dem_low))
  testthat::expect_equal(
    out_low$item_bouwman,
    c("Dairy cattle", "Dairy cattle", "Dairy cattle", "Beef cattle", "Pigs")
  )
  testthat::expect_identical(whep::whep_data_access(out_low), "restricted")

  # Legacy capitalized column aliases work identically.
  dem_cap <- tibble::tibble(
    Live_anim = "Buffalo",
    Live_anim_code = 946L,
    item_code_prod = 953L
  )
  testthat::expect_equal(
    whep:::.assign_bouwman_feed_class(dem_cap)$item_bouwman,
    "Dairy cattle"
  )

  # Empty demand and empty animals_codes return clean typed outputs.
  out_empty <- whep:::.assign_bouwman_feed_class(dem_low[0, ])
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_true(is.character(out_empty$item_bouwman))

  out_no_anim <- whep:::.assign_bouwman_feed_class(
    dem_low,
    animals_codes = whep::animals_codes[0, ]
  )
  testthat::expect_true(all(is.na(out_no_anim$item_bouwman)))

  # Missing required column aborts naming candidate columns.
  testthat::expect_error(
    whep:::.assign_bouwman_feed_class(tibble::tibble(live_anim = "Pigs")),
    "live_anim_code"
  )

  # .normalise_feed_class_code handles integer, small float strings, and the
  # >1000-element vectorised unique path identically.
  testthat::expect_identical(
    whep:::.normalise_feed_class_code(c(946L, 951L)),
    c("946", "951")
  )
  testthat::expect_identical(
    whep:::.normalise_feed_class_code(c("951.0", "952.00", "953")),
    c("951", "952", "953")
  )
  big <- rep(c("946.0", "951.00", "1034", NA_character_), times = 300L)
  testthat::expect_identical(
    whep:::.normalise_feed_class_code(big),
    rep(c("946", "951", "1034", NA_character_), times = 300L)
  )
})

testthat::test_that("get_feed_intake examples, enum guards, and dry-matter conservation hold offline", {
  # Offline example outputs work for both formats with positive DM intake.
  ex_red <- whep::get_feed_intake(example = TRUE)
  ex_cbs <- whep::get_feed_intake(example = TRUE, format = "cbs")
  testthat::expect_gt(nrow(ex_red), 0L)
  testthat::expect_gt(nrow(ex_cbs), 0L)
  testthat::expect_gt(sum(ex_red$intake_dm_t, na.rm = TRUE), 0)
  testthat::expect_gt(sum(ex_cbs$intake_dry_matter, na.rm = TRUE), 0)

  # Invalid enum arguments abort via rlang::arg_match.
  testthat::expect_error(whep::get_feed_intake(grain = "regional"))
  testthat::expect_error(whep::get_feed_intake(demand_tier = "tier3"))
  testthat::expect_error(whep::get_feed_intake(feed_mode = "future"))
  testthat::expect_error(whep::get_feed_intake(feed_eligibility = "all"))
  testthat::expect_error(whep::get_feed_intake(feed_loss = "custom"))
  testthat::expect_error(whep::get_feed_intake(format = "wide"))

  # Coherent 1-country, 1-year offline mock: exact DM conservation between
  # format = "redistribute" and format = "cbs", zero warnings, zero pin reads.
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~feed,
    2000L, "ESP-1800-2025", 2514L,          "tonnes", 1000,
    2000L, "ESP-1800-2025", 2511L,          "tonnes",  500
  )
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000L, "ESP-1800-2025", 867L,            2731L,          866L,            "tonnes", 200,
    2000L, "ESP-1800-2025", 1035L,           2733L,          1034L,           "tonnes", 300,
    2000L, "ESP-1800-2025", 1096L,           NA_integer_,    1096L,           "heads",  50
  )
  res0 <- whep:::.example_get_primary_residues()[0, ]

  testthat::local_mocked_bindings(
    get_wide_cbs = function(...) cbs,
    get_primary_production = function(...) prod,
    get_primary_residues = function(...) res0,
    whep_read_file = function(name, ...) {
      stop("unexpected pin read: ", name, call. = FALSE)
    }
  )

  red_out <- testthat::expect_no_warning(
    whep::get_feed_intake(
      years = 2000L,
      demand_tier = "fcr",
      feed_loss = "none",
      format = "redistribute"
    )
  )
  cbs_out <- testthat::expect_no_warning(
    whep::get_feed_intake(
      years = 2000L,
      demand_tier = "fcr",
      feed_loss = "none",
      format = "cbs"
    )
  )

  testthat::expect_gt(nrow(red_out), 0L)
  testthat::expect_gt(nrow(cbs_out), 0L)
  testthat::expect_equal(
    sum(red_out$intake_dm_t, na.rm = TRUE),
    sum(cbs_out$intake_dry_matter, na.rm = TRUE),
    tolerance = 1e-10
  )
  testthat::expect_true(all(red_out$intake_dm_t >= 0, na.rm = TRUE))
  testthat::expect_true(all(cbs_out$intake_dry_matter >= 0, na.rm = TRUE))
})

# --- Regression tests for edge-case and provenance bugs -----------------------

testthat::test_that(".interp_bouwman_fallback never emits spurious NA-region rows", {
  dt_dup <- data.table::data.table(
    year = c(1970L, 1970L, 1990L),
    region_bouwman = c("OECD Europe", "OECD Europe", "OECD Europe"),
    item_bouwman = c("Beef cattle", "Beef cattle", "Beef cattle"),
    feed_type = c("grass", "grass", "grass"),
    fcr = c(10, 10, 30)
  )
  out_fb <- NULL
  testthat::expect_warning(
    out_fb <- whep:::.interp_bouwman_fallback(
      dt_dup,
      "fcr",
      c(1970L, 1980L, 1990L),
      include_source = TRUE
    ),
    "Duplicate year"
  )
  testthat::expect_s3_class(out_fb, "tbl_df")
  testthat::expect_equal(nrow(out_fb), 4L)
  testthat::expect_false(anyNA(out_fb$region_bouwman))
  testthat::expect_false(anyNA(out_fb$item_bouwman))
  testthat::expect_false(anyNA(out_fb$feed_type))
  testthat::expect_equal(
    dplyr::filter(out_fb, .data$year == 1980L)$fcr,
    20,
    tolerance = 1e-12
  )

  # Same path triggered through .interp_bouwman_series() on duplicate keys.
  out_ser <- NULL
  testthat::expect_warning(
    out_ser <- whep:::.interp_bouwman_series(
      yr = c(1970L, 1970L, 1990L),
      reg = rep("OECD Europe", 3L),
      item = rep("Beef cattle", 3L),
      ft = rep("grass", 3L),
      vals = c(10, 10, 30),
      val_col = "fcr",
      years = c(1970L, 1980L, 1990L)
    ),
    "Duplicate year"
  )
  testthat::expect_s3_class(out_ser, "tbl_df")
  testthat::expect_equal(nrow(out_ser), 4L)
  testthat::expect_false(anyNA(out_ser$region_bouwman))
  testthat::expect_false(anyNA(out_ser$fcr))
  testthat::expect_equal(
    dplyr::filter(out_ser, .data$year == 1980L)$fcr,
    20,
    tolerance = 1e-12
  )
})

testthat::test_that(".match_polity_feed_region and .attach_polity_feed_region preserve NA polities and restricted provenance", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  # NA polity row in df must never be dropped when regs_codes has 2+ NA rows,
  # and must keep region_bouwman = NA (never borrowing an NA row's region).
  df_na <- tibble::tibble(
    polity_code = c("ESP-1800-2025", NA_character_, "ROW-1850-2025"),
    v = c(1, 2, 3)
  )
  regs_dup_na <- tibble::tribble(
    ~polity_code,    ~region_bouwman, ~region_weight,
    "ESP-1800-2025", "OECD Europe",   1.0,
    NA_character_,   "East Asia",     0.5,
    NA_character_,   "Oceania",       0.5,
    "ROW-1850-2025", "Middle East",   0.7,
    "ROW-1850-2025", "East Asia",     0.3
  )
  out_dup_na <- whep:::.match_polity_feed_region(df_na, regs_dup_na)
  testthat::expect_equal(nrow(out_dup_na), 4L)
  na_rows <- dplyr::filter(out_dup_na, is.na(.data$polity_code))
  testthat::expect_equal(nrow(na_rows), 1L)
  testthat::expect_true(is.na(na_rows$region_bouwman))
  testthat::expect_equal(na_rows$region_weight, 1)

  # Single-NA regs_codes (no duplicate non-NA polities) also leaves NA polity
  # unmatched with region_bouwman = NA.
  df_na_single <- tibble::tibble(
    polity_code = c("ESP-1800-2025", NA_character_),
    v = c(1, 2)
  )
  regs_one_na <- tibble::tribble(
    ~polity_code,    ~region_bouwman, ~region_weight,
    "ESP-1800-2025", "OECD Europe",   1.0,
    NA_character_,   "East Asia",     1.0
  )
  out_one_na <- whep:::.match_polity_feed_region(df_na_single, regs_one_na)
  testthat::expect_equal(nrow(out_one_na), 2L)
  testthat::expect_true(is.na(
    out_one_na$region_bouwman[is.na(out_one_na$polity_code)]
  ))

  # Fallback path in .attach_polity_feed_region tolerates NA polity with RoW mix.
  out_fb_na <- whep:::.attach_polity_feed_region(
    df_na,
    tibble::tibble(polity_code = "ROW-1850-2025")
  )
  fb_na_row <- dplyr::filter(out_fb_na, is.na(.data$polity_code))
  testthat::expect_equal(nrow(fb_na_row), 1L)
  testthat::expect_true(is.na(fb_na_row$region_bouwman))

  # Restricted provenance propagates from regs_codes on EVERY fast and fallback
  # return path of .match_polity_feed_region() and .attach_polity_feed_region().
  df_esp <- tibble::tibble(polity_code = "ESP-1800-2025", v = 1)
  regs_single_res <- mark_res(tibble::tibble(
    polity_code = "ESP-1800-2025",
    region_bouwman = "OECD Europe"
  ))
  regs_dup_unused_res <- mark_res(tibble::tribble(
    ~polity_code,    ~region_bouwman, ~region_weight,
    "ESP-1800-2025", "OECD Europe",   1.0,
    "ROW-1850-2025", "Middle East",   0.6,
    "ROW-1850-2025", "East Asia",     0.4
  ))
  regs_pol_only_res <- mark_res(tibble::tibble(polity_code = "ESP-1800-2025"))
  regs_row_only_res <- mark_res(tibble::tibble(polity_code = "ROW-1850-2025"))
  df_esp_row <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ROW-1850-2025"),
    v = c(1, 2)
  )

  for (res in list(
    whep:::.match_polity_feed_region(df_esp, regs_single_res),
    whep:::.match_polity_feed_region(df_esp, regs_dup_unused_res),
    whep:::.attach_polity_feed_region(df_esp[0, ], regs_single_res),
    whep:::.attach_polity_feed_region(mark_res(df_esp[0, ]), NULL),
    whep:::.attach_polity_feed_region(df_esp, regs_pol_only_res),
    whep:::.attach_polity_feed_region(df_esp_row, regs_row_only_res),
    whep:::.attach_polity_feed_region(
      mark_res(df_esp_row),
      tibble::tibble(polity_code = "ROW-1850-2025")
    )
  )) {
    testthat::expect_s3_class(res, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
  }
})

testthat::test_that(".build_feed_demand_fcr and .build_feed_demand_head preserve restricted provenance on all early returns", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  fcr95 <- whep:::.build_bouwman_fcr(whep::conv_bouwman, 1995L)
  regs <- whep:::.feed_region_lookup(whep::polity_regions)
  p_ton <- tibble::tibble(
    year = 1995L,
    polity_code = "ESP-1800-2025",
    item_prod_code = 867L,
    unit = "tonnes",
    value = 100
  )
  p_hd <- tibble::tibble(
    year = 1995L,
    polity_code = "CHN-1950-2025",
    item_prod_code = 1096L,
    unit = "heads",
    value = 10
  )
  ck_dup <- tibble::tribble(
    ~item_cbs_code, ~species, ~conversion,
    1096L,          "Horses", 1.5,
    1096L,          "Horses", 2.5
  )

  # Every early-return branch of .build_feed_demand_fcr() carries access.
  fcr_early <- list(
    whep:::.build_feed_demand_fcr(
      mark_res(p_ton[0, ]),
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_fcr(
      p_ton,
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      mark_res(fcr95[0, ])
    ),
    whep:::.build_feed_demand_fcr(
      mark_res(p_hd),
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_fcr(
      mark_res(dplyr::mutate(p_ton, value = NA_real_)),
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_fcr(
      mark_res(dplyr::mutate(p_ton, item_prod_code = 15L)),
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_fcr(
      p_ton,
      whep::items_prod_full,
      whep::animals_codes,
      mark_res(regs),
      dplyr::mutate(fcr95, fcr = NA_real_)
    ),
    whep:::.build_feed_demand_fcr(
      mark_res(dplyr::mutate(p_ton, polity_code = "ZZZ-1900-2025")),
      whep::items_prod_full,
      whep::animals_codes,
      regs,
      fcr95
    )
  )

  # Every early-return branch of .build_feed_demand_head() carries access.
  head_early <- list(
    whep:::.build_feed_demand_head(
      mark_res(p_hd[0, ]),
      whep::conv_krausmann,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_head(
      p_ton,
      whep::conv_krausmann,
      regs,
      mark_res(fcr95)
    ),
    whep:::.build_feed_demand_head(
      mark_res(dplyr::mutate(p_hd, value = NA_real_)),
      whep::conv_krausmann,
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_head(
      dplyr::mutate(p_hd, item_prod_code = 999999L),
      mark_res(whep::conv_krausmann),
      regs,
      fcr95
    ),
    whep:::.build_feed_demand_head(
      dplyr::mutate(p_hd, item_prod_code = 999999L),
      ck_dup,
      mark_res(regs),
      fcr95
    )
  )

  for (res in c(fcr_early, head_early)) {
    testthat::expect_equal(nrow(res), 0L)
    testthat::expect_s3_class(res, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
  }

  # Non-empty paths also preserve restricted provenance from regs_codes.
  dem_fcr_reg <- whep:::.build_feed_demand_fcr(
    p_ton,
    whep::items_prod_full,
    whep::animals_codes,
    mark_res(regs),
    fcr95
  )
  dem_hd_reg <- whep:::.build_feed_demand_head(
    p_hd,
    whep::conv_krausmann,
    mark_res(regs),
    fcr95
  )
  dem_all_reg <- whep:::.build_feed_demand(
    dplyr::bind_rows(p_ton, p_hd),
    whep::items_prod_full,
    whep::animals_codes,
    whep::conv_krausmann,
    mark_res(regs),
    fcr95
  )
  for (res in list(dem_fcr_reg, dem_hd_reg, dem_all_reg)) {
    testthat::expect_gt(nrow(res), 0L)
    testthat::expect_s3_class(res, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
  }
})
