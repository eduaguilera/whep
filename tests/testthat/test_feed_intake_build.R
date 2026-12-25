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
