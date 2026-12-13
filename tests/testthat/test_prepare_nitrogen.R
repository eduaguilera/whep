# Smoke tests for the country-level N-totals helpers added in
# inst/scripts/prepare_spatialize_all.R. Helpers live at script scope
# (not package R/) so we source the script once and exercise the
# offline-safe ones with fixture data. The pin-backed helpers
# (`.faostat_synth_country_total`, `.faostat_manure_country_long`) need
# whep_read_file() over the network and are not covered here.

.source_prepare_spatialize()


# One up-front census of the sourcing, so the file states its own precondition
# instead of leaving it implicit in 22 per-test guards: where the script ships,
# sourcing must succeed and define every helper the file uses; where it does
# not, this skips once with the reason named. `.need_spatialize_helper()` then
# carries that same reason into each test below (#402).
test_that("sourcing the script defines the helpers the tests need", {
  if (!nzchar(.prepare_spatialize_path())) {
    .skip_no_prepare_spatialize()
  }
  # ncdf4 is Suggests and the script attaches it at top level, so where it is
  # absent the script legitimately cannot load.
  skip_if_not_installed("ncdf4")
  expect_true(.source_prepare_spatialize())
  needed <- c(
    ".smil_global_yearly",
    ".smil_synth_pre_1961",
    ".faostat_manure_shares_const",
    ".livestock_manure_split",
    ".fill_n_inputs_to_target_year",
    ".aggregate_nitrogen_pft",
    ".spatialize_label_area_code",
    ".crops_manure_label_year",
    ".grass_share_area_code",
    ".dedup_grass_share",
    ".hani_deposition_rate",
    ".extract_hani_deposition"
  )
  # The script is sourced into `topenv()`, which this frame's enclosing chain
  # reaches -- so `exists()` needs that env named, not `vapply()`'s own frame.
  here <- environment()
  found <- vapply(
    needed,
    function(nm) exists(nm, envir = here, mode = "function"),
    logical(1)
  )
  expect_equal(needed[!found], character(0))
})


test_that("the guard fails on a helper the script does not define", {
  # The failure branch of `.need_spatialize_helper()`: with the script present
  # and loadable, a missing helper is a defect, not a reason to skip.
  if (!nzchar(.prepare_spatialize_path())) {
    .skip_no_prepare_spatialize()
  }
  skip_if_not_installed("ncdf4")
  expect_failure(.need_spatialize_helper(".not_a_prepare_spatialize_helper"))
})


test_that(".smil_global_yearly interpolates linearly between anchors", {
  .need_spatialize_helper(".smil_global_yearly")
  out <- .smil_global_yearly(first_year = 1950L, last_year = 1965L)
  expect_true(all(out$year >= 1950L & out$year <= 1965L))
  expect_equal(nrow(out), 16L)
  # 1955 + 1960 + 1965 are Smil anchors; reproduce them exactly
  smil <- whep::smil_2001_synthetic_n_global
  for (anchor in c(1955L, 1960L, 1965L)) {
    expect_equal(
      out$global_mg_n[out$year == anchor],
      smil$global_kt_n[smil$year == anchor] * 1000
    )
  }
  # Midpoint between 1955 (6300 kt) and 1960 (10500 kt) is at 1957.5;
  # linear interpolation gives 8400 kt at 1957 (3/5 of the way).
  v_1957 <- out$global_mg_n[out$year == 1957L]
  expect_equal(v_1957, (6300 + (10500 - 6300) * 2 / 5) * 1000, tolerance = 1)
})


test_that(".smil_synth_pre_1961 backcasts country synth using shares", {
  .need_spatialize_helper(".smil_synth_pre_1961")
  synth_faostat <- tibble::tribble(
    ~area_code, ~area_name, ~year, ~mg_n,
    1L,         "A",        1961L, 60000,
    1L,         "A",        1962L, 60000,
    1L,         "A",        1963L, 60000,
    1L,         "A",        1964L, 60000,
    1L,         "A",        1965L, 60000,
    2L,         "B",        1961L, 40000,
    2L,         "B",        1962L, 40000,
    2L,         "B",        1963L, 40000,
    2L,         "B",        1964L, 40000,
    2L,         "B",        1965L, 40000
  )
  out <- .smil_synth_pre_1961(synth_faostat)
  expect_true(all(out$year >= 1913L & out$year <= 1960L))
  expect_true(all(out$mg_n > 0))
  # Global pre-1961 should grow over time (Smil temporal shape).
  global_1920 <- sum(out$mg_n[out$year == 1920L])
  global_1950 <- sum(out$mg_n[out$year == 1950L])
  expect_true(global_1950 > global_1920)
  # Country A holds 60 % of the calibration-window global total, so its
  # share of any pre-1961 year should also be ~60 %.
  share_a_1950 <- out$mg_n[out$area_code == 1L & out$year == 1950L] /
    sum(out$mg_n[out$year == 1950L])
  expect_equal(share_a_1950, 0.6, tolerance = 0.01)
})


test_that(".smil_synth_pre_1961 meets the Smil 1960 anchor (#1303)", {
  .need_spatialize_helper(".smil_synth_pre_1961")
  # FAOSTAT that equals the Smil series year by year over 1961-1965 must give
  # shares summing to 1 and a back-cast that reproduces the 1960 anchor. The
  # window has only one anchor (1965) of its own, so a divisor interpolated
  # over the window alone is the 1965 value, and the shares sum to 0.82 here.
  smil <- .smil_global_yearly(first_year = 1913L, last_year = 1965L)
  window <- dplyr::filter(smil, year >= 1961L)
  expect_equal(window$global_mg_n[window$year == 1961L], 12.2e6)
  synth_faostat <- tibble::tibble(
    area_code = rep(c(1L, 2L), each = 5),
    area_name = rep(c("A", "B"), each = 5),
    year = rep(window$year, 2),
    mg_n = c(window$global_mg_n * 0.7, window$global_mg_n * 0.3)
  )
  shares <- .smil_country_share(synth_faostat)
  expect_equal(sum(shares$country_share), 1, tolerance = 1e-12)
  out <- .smil_synth_pre_1961(synth_faostat)
  smil_1960 <- whep::smil_2001_synthetic_n_global |>
    dplyr::filter(year == 1960L) |>
    dplyr::pull(global_kt_n)
  expect_equal(sum(out$mg_n[out$year == 1960L]), smil_1960 * 1000)
})


test_that(".faostat_manure_shares_const averages shares over 1961-65", {
  .need_spatialize_helper(".faostat_manure_shares_const")
  manure_long <- tibble::tribble(
    ~area_code, ~area_name, ~year, ~element,   ~mg_n,
    1L,         "A",        1961L, "excreted", 1000,
    1L,         "A",        1961L, "applied",  300,
    1L,         "A",        1961L, "pasture",  500,
    1L,         "A",        1962L, "excreted", 1100,
    1L,         "A",        1962L, "applied",  330,
    1L,         "A",        1962L, "pasture",  550,
    1L,         "A",        1980L, "excreted", 5000, # outside calibration window
    1L,         "A",        1980L, "applied",  100,  # should be ignored
    1L,         "A",        1980L, "pasture",  100
  )
  out <- .faostat_manure_shares_const(manure_long, share_window = 1961L:1962L)
  expect_equal(nrow(out), 1L)
  expect_equal(out$applied_share, 0.3, tolerance = 1e-6)
  expect_equal(out$pasture_share, 0.5, tolerance = 1e-6)
})


test_that(".livestock_manure_split applies per-country shares", {
  .need_spatialize_helper(".livestock_manure_split")
  excreted <- tibble::tribble(
    ~year, ~area_code, ~area_name, ~mg_n_excreted,
    1851L, 1L,         "A",        1000,
    1900L, 1L,         "A",        2000,
    1961L, 1L,         "A",        4000
  )
  shares <- tibble::tribble(
    ~area_code, ~area_name, ~applied_share, ~pasture_share,
    1L,         "A",        0.3,            0.5
  )
  out <- .livestock_manure_split(excreted, shares)
  expect_true(all(c("Manure", "Grassland_excretion") %in% out$fert_type))
  applied_1851 <- out$mg_n[
    out$year == 1851L & out$fert_type == "Manure"
  ]
  pasture_1851 <- out$mg_n[
    out$year == 1851L & out$fert_type == "Grassland_excretion"
  ]
  expect_equal(applied_1851, 300, tolerance = 1e-6)
  expect_equal(pasture_1851, 500, tolerance = 1e-6)
})


test_that(".fill_n_inputs_to_target_year carry-forwards beyond last obs", {
  .need_spatialize_helper(".fill_n_inputs_to_target_year")
  n_in <- tibble::tribble(
    ~year, ~area_code, ~area_name, ~crop_name, ~land_use, ~fert_type, ~area_ha, ~mg_n, ~kg_n_ha,
    2019L, 1L,         "A",        "wheat",    "Cropland", "Synthetic", 1000,    150,   150,
    2020L, 1L,         "A",        "wheat",    "Cropland", "Synthetic", 1000,    155,   155,
    2021L, 1L,         "A",        "wheat",    "Cropland", "Synthetic", 1000,    160,   160
  )
  out <- .fill_n_inputs_to_target_year(n_in, target_year = 2023L)
  expect_equal(max(out$year), 2023L)
  expect_true(all(2019:2023 %in% out$year))
  # whep::fill_linear carries the last observation forward as a constant;
  # 2022 and 2023 take the 2021 mg_n value (160).
  expect_equal(out$mg_n[out$year == 2022L], 160, tolerance = 1e-6)
  expect_equal(out$mg_n[out$year == 2023L], 160, tolerance = 1e-6)
})


test_that(".fill_n_inputs_to_target_year leaves pre-first-obs as NA", {
  .need_spatialize_helper(".fill_n_inputs_to_target_year")
  n_in <- tibble::tribble(
    ~year, ~area_code, ~area_name, ~crop_name, ~land_use, ~fert_type, ~area_ha, ~mg_n, ~kg_n_ha,
    1920L, 1L,         "A",        "wheat",    "Cropland", "Synthetic", 1000,    50,    50,
    1921L, 1L,         "A",        "wheat",    "Cropland", "Synthetic", 1000,    55,    55
  )
  out <- .fill_n_inputs_to_target_year(n_in, target_year = 1925L)
  # 1920 is the first observed year; backward fill is disabled.
  expect_false(any(out$year < 1920L))
})


test_that(".aggregate_nitrogen_pft area-weights N rates by crop area", {
  .need_spatialize_helper(".aggregate_nitrogen_pft")
  # Two crops share PFT band 1 in the same cell: a 100-ha crop at 200 kgN/ha and
  # a 1-ha crop at 10 kgN/ha. An unweighted mean gives 105; the area-weighted
  # mean must stay close to the dominant crop's rate.
  ng <- tibble::tribble(
    ~year, ~pft, ~fert_type, ~row, ~col, ~kg_n_ha, ~rainfed_ha, ~irrigated_ha,
    2000L, 1L, "Synthetic", 5L, 7L, 200, 100, 0,
    2000L, 1L, "Synthetic", 5L, 7L, 10, 1, 0
  )
  out <- tibble::as_tibble(.aggregate_nitrogen_pft(ng))
  expect_equal(nrow(out), 1L)
  # Area-weighted: 200 over 100 ha and 10 over 1 ha gives 20010 over 101.
  expect_equal(out$value, 20010 / 101, tolerance = 1e-9)
  expect_false(isTRUE(all.equal(out$value, 105)))
})

test_that(".aggregate_nitrogen_pft conserves total applied N mass", {
  .need_spatialize_helper(".aggregate_nitrogen_pft")
  ng <- tibble::tribble(
    ~year, ~pft, ~fert_type, ~row, ~col, ~kg_n_ha, ~rainfed_ha, ~irrigated_ha,
    2000L, 1L, "Synthetic", 5L, 7L, 200, 80, 20,
    2000L, 1L, "Synthetic", 5L, 7L, 10, 1, 0
  )
  out <- tibble::as_tibble(.aggregate_nitrogen_pft(ng))
  total_area <- sum(ng$rainfed_ha + ng$irrigated_ha)
  mass_in <- sum(ng$kg_n_ha * (ng$rainfed_ha + ng$irrigated_ha))
  # band rate x band area must reproduce the input applied-N mass
  expect_equal(out$value * total_area, mass_in, tolerance = 1e-6)
})

test_that(".aggregate_nitrogen_pft drops zero-area bands and NaN", {
  .need_spatialize_helper(".aggregate_nitrogen_pft")
  ng <- tibble::tribble(
    ~year, ~pft, ~fert_type, ~row, ~col, ~kg_n_ha, ~rainfed_ha, ~irrigated_ha,
    2000L, 1L, "Synthetic", 5L, 7L, 200, 0, 0
  )
  out <- .aggregate_nitrogen_pft(ng)
  expect_equal(nrow(out), 0L)
})


# ---- label -> area_code resolution (#494) --------------------------------
#
# `.read_crop_base_rates_local()` used to repair mueller_synthetic_n's FAO-style
# legacy ISO codes with a hand-maintained 14-entry `recode()` list before
# joining on iso3c. The list is gone; the mapping now comes from
# `whep::polity_label_aliases`. These tests are the lock that the substitution
# stays value-for-value identical, and that the bridge back to a numeric code
# stays in the grid's area space.

# The retired list, kept here as the expectation the replacement must reproduce.
.retired_mueller_recode <- function() {
  tibble::tribble(
    ~legacy, ~iso3c,
    "SRM",   "SCG",
    "GUA",   "GTM",
    "BZE",   "BLZ",
    "COS",   "CRI",
    "ELS",   "SLV",
    "HAI",   "HTI",
    "HON",   "HND",
    "ROM",   "ROU",
    "TRI",   "TTO",
    "ZAR",   "COD",
    "BHA",   "BHS",
    "BAR",   "BRB",
    "DMI",   "DMA",
    "STL",   "LCA"
  )
}


test_that(".spatialize_label_area_code reproduces the retired recode list", {
  .need_spatialize_helper(".spatialize_label_area_code")
  regions <- .spatialize_area_lookup()
  recode_list <- .retired_mueller_recode()
  present <- recode_list$legacy %in% whep::mueller_synthetic_n$iso3c
  # 10 of the 14 entries name a code the dataset actually uses; the other 4
  # (BHA, BAR, DMI, STL) never occur in it and were dead weight.
  expect_equal(sum(present), 10L)
  expect_setequal(
    recode_list$legacy[!present],
    c("BHA", "BAR", "DMI", "STL")
  )
  live <- recode_list[present, ]
  got <- .spatialize_label_area_code(
    live$legacy,
    source = "mueller-synthetic-n",
    year = .mueller_base_year(),
    area_lookup = regions
  )
  want <- regions$area_code[match(live$iso3c, regions$iso3c)]
  expect_equal(got, want)
})


test_that("mueller synthetic rates are unchanged by dropping the list", {
  .need_spatialize_helper(".spatialize_label_area_code")
  regions <- .spatialize_area_lookup()
  mueller <- whep::mueller_synthetic_n
  recode_list <- .retired_mueller_recode()
  legacy_iso <- dplyr::coalesce(
    recode_list$iso3c[match(mueller$iso3c, recode_list$legacy)],
    mueller$iso3c
  )
  before <- regions$area_code[match(legacy_iso, regions$iso3c)]
  after <- .spatialize_label_area_code(
    mueller$iso3c,
    source = "mueller-synthetic-n",
    year = .mueller_base_year(),
    area_lookup = regions
  )
  # Row-for-row identity over all 5,043 rows, not just a matching total.
  expect_equal(after, before)
  expect_equal(sum(!is.na(after)), nrow(mueller))
  expect_equal(dplyr::n_distinct(after), dplyr::n_distinct(before))
})


test_that(".spatialize_label_area_code stays in the grid's area space", {
  .need_spatialize_helper(".spatialize_label_area_code")
  regions <- .spatialize_area_lookup()
  got <- .spatialize_label_area_code(
    c("SDN", "ETH"),
    source = "mueller-synthetic-n",
    year = .mueller_base_year(),
    area_lookup = regions
  )
  # `polity_area_crosswalk` would answer 206 "Sudan (former)" and 238 for both
  # of Ethiopia's FAOSTAT areas. regions.csv -- the table the country grid is
  # rasterised from -- carries 276 and 238 and has no 206 and no 62 at all, so
  # a bridge through `polity_area_code` would attach rates to absent cells.
  expect_equal(got, c(276L, 238L))
  expect_false(any(c(206L, 62L) %in% regions$area_code))
  expect_true(all(got %in% regions$area_code))
})


test_that(".spatialize_label_area_code honours the alias year scope", {
  .need_spatialize_helper(".spatialize_label_area_code")
  regions <- .spatialize_area_lookup()
  # The published alias is `SRM -> SCG-1992-2006`. Outside that window nothing
  # claims the label, so the honest answer is NA rather than a nearest guess.
  got <- .spatialize_label_area_code(
    c("SRM", "SRM"),
    source = "mueller-synthetic-n",
    year = c(2000L, 2020L),
    area_lookup = regions
  )
  expect_equal(got[[1]], regions$area_code[match("SCG", regions$iso3c)])
  expect_true(is.na(got[[2]]))
})


test_that(".spatialize_label_area_code returns NA for unknown labels", {
  .need_spatialize_helper(".spatialize_label_area_code")
  regions <- .spatialize_area_lookup()
  got <- .spatialize_label_area_code(
    c("ZZZ", "not a country"),
    source = "mueller-synthetic-n",
    year = .mueller_base_year(),
    area_lookup = regions
  )
  expect_true(all(is.na(got)))
})


# ---- the other two label readers (#576) ----------------------------------
#
# `crops_manure_n` and `lassaletta_grassland_share` were the two sites #494
# deliberately left on ad-hoc matching. They are not one question: the manure
# reader's labels are a modern ISO vocabulary and the alias route reproduces
# its join exactly once read at that vintage, while the grassland reader's
# labels are genuinely year-scoped and the two routes disagree on real rows.
# These tests pin both, and the duplicate-key rule that the alias route needs.

# The full regions.csv, not `.spatialize_area_lookup()`: the grassland reader's
# status-quo route joins on `area_name`, which the two-column lookup drops.
.regions_full_for_spatialize <- function() {
  .spatialize_regions_table()
}


test_that("crops_manure_n names countries in a post-2011 ISO vocabulary", {
  .need_spatialize_helper(".crops_manure_label_year")
  iso <- unique(whep::crops_manure_n$ISO)
  # It separates the successors...
  expect_true(all(c("SRB", "MNE", "SSD", "CZE", "SVK", "COD", "TLS") %in% iso))
  # ...and never names the predecessors. SSD alone dates the vocabulary to
  # 2011 or later, which is why the labels must not be read at Mueller's
  # circa-2000 base year even though West et al.'s rates are circa 2000.
  expect_false(any(c("SCG", "SUD", "CSK", "YUG", "ZAR", "TMP") %in% iso))
  expect_gte(.crops_manure_label_year(), 2011L)
})


test_that("the manure alias route reproduces the retired iso3c join", {
  .need_spatialize_helper(".crops_manure_label_year")
  regions <- .regions_full_for_spatialize()
  labels <- sort(unique(whep::crops_manure_n$ISO))
  # The retired join: straight onto regions.csv's iso3c.
  before <- regions$area_code[match(labels, regions$iso3c)]
  after <- .spatialize_label_area_code(
    labels,
    source = "crops-manure-n",
    year = .crops_manure_label_year(),
    area_lookup = regions
  )
  same <- !is.na(before) & !is.na(after) & before == after
  moved <- labels[!same]
  # `RoW` is the only label whose answer changes, and the reader drops it.
  expect_equal(moved, "RoW")
  expect_true(is.na(before[labels == "RoW"]))
  expect_equal(after[labels == "RoW"], .rest_of_world_area_code())
  kept <- labels != "RoW"
  expect_equal(after[kept], before[kept])
  expect_equal(sum(!is.na(after)), length(labels))
})


test_that("the manure label year is not load-bearing from 2011 on", {
  .need_spatialize_helper(".crops_manure_label_year")
  regions <- .regions_full_for_spatialize()
  labels <- sort(unique(whep::crops_manure_n$ISO))
  years <- 2011L:2023L
  grid <- expand.grid(
    label = labels,
    year = years,
    stringsAsFactors = FALSE
  )
  got <- .spatialize_label_area_code(
    grid$label,
    source = "crops-manure-n",
    year = grid$year,
    area_lookup = regions
  )
  by_year <- split(got, grid$year)
  expect_true(all(vapply(by_year, identical, logical(1), by_year[[1]])))
  expect_equal(
    by_year[[1]],
    by_year[[as.character(
      .crops_manure_label_year()
    )]]
  )
})


test_that("reading the manure labels in 2000 would move three countries", {
  .need_spatialize_helper(".crops_manure_label_year")
  regions <- .regions_full_for_spatialize()
  labels <- c("SRB", "MNE", "SSD")
  at_2000 <- .spatialize_label_area_code(
    labels,
    source = "crops-manure-n",
    year = .mueller_base_year(),
    area_lookup = regions
  )
  scg <- regions$area_code[match("SCG", regions$iso3c)]
  sdn <- regions$area_code[match("SDN", regions$iso3c)]
  # Serbia and Montenegro fold together and South Sudan disappears into
  # Sudan -- distinctions the source itself makes, so 2000 is the wrong
  # vintage for these labels even though it is the right one for Mueller's.
  expect_equal(at_2000, c(scg, scg, sdn))
  at_vintage <- .spatialize_label_area_code(
    labels,
    source = "crops-manure-n",
    year = .crops_manure_label_year(),
    area_lookup = regions
  )
  expect_equal(at_vintage, regions$area_code[match(labels, regions$iso3c)])
  expect_equal(dplyr::n_distinct(at_vintage), 3L)
})


test_that("the grassland area_name route reproduces the name join", {
  .need_spatialize_helper(".grass_share_area_code")
  regions <- .regions_full_for_spatialize()
  lass <- whep::lassaletta_grassland_share
  before <- regions$area_code[match(lass$Country, regions$area_name)]
  after <- .grass_share_area_code(
    lass$Country,
    year = as.integer(lass$year),
    area_lookup = regions,
    route = "area_name"
  )
  # Row-for-row over all 6,909 rows, not a matching total.
  # Under polity_area_crosswalk's canonical FAOSTAT area_name vocabulary
  # ("Netherlands (Kingdom of the)", "Türkiye", "United Kingdom of Great Britain
  # and Northern Ireland"), the bare name join drops 3 x 49 = 147 rows vs the
  # retired regions.csv spellings (6370 -> 6223).
  expect_equal(after, before)
  expect_equal(sum(!is.na(after)), 6223L)
  expect_equal(nrow(lass), 6909L)
})


test_that("the grassland alias route gains and loses the labels #576 named", {
  .need_spatialize_helper(".grass_share_area_code")
  regions <- .regions_full_for_spatialize()
  lass <- whep::lassaletta_grassland_share
  before <- regions$area_code[match(lass$Country, regions$area_name)]
  after <- .grass_share_area_code(
    lass$Country,
    year = as.integer(lass$year),
    area_lookup = regions,
    route = "alias_map"
  )
  # Unfolding Réunion (area 182, 49 rows) in polity_area_crosswalk raises
  # alias_map coverage from 6713 to 6762 rows; the 4 extra labels gained over
  # the canonical FAOSTAT area_name join are Netherlands, Reunion, Turkey and
  # United Kingdom (445 + 196 = 641 rows).
  expect_equal(sum(!is.na(after)), 6762L)
  expect_setequal(
    unique(lass$Country[is.na(before) & !is.na(after)]),
    c(
      "China",
      "Cote d'Ivoire",
      "DPRepublic of Korea",
      "Cape Verde",
      "Swaziland",
      "Sudan (former)",
      "Ethiopia PDR",
      "Belgium-Luxemburg",
      "FSU",
      "Occupied Palestinian Territory",
      "Netherlands",
      "Reunion",
      "Turkey",
      "United Kingdom"
    )
  )
  expect_setequal(
    unique(lass$Country[!is.na(before) & is.na(after)]),
    c(
      "South Sudan",
      "Yugoslav SFR",
      "Czechoslovakia",
      "Viet Nam",
      "Botswana"
    )
  )
  expect_equal(sum(is.na(before) & !is.na(after)), 641L)
  expect_equal(sum(!is.na(before) & is.na(after)), 102L)
})


test_that("both nitrogen entry points default to the alias route (#649)", {
  .need_spatialize_helper(".grass_share_area_code")
  default_route <- function(fn) eval(formals(fn)$grass_share_route)[[1]]
  expect_equal(default_route(prepare_nitrogen_inputs), "alias_map")
  expect_equal(default_route(prepare_spatialize_all), "alias_map")
})


test_that("the rows the alias route refuses carry no grassland share", {
  # The default rests on this: every row the name route keeps and the alias
  # route refuses is either a zero share or a year with no national N total
  # to split, so dropping it moves nothing -- except Viet Nam 1961-1974,
  # which loses shares of at most 0.003 (#649).
  .need_spatialize_helper(".grass_share_area_code")
  regions <- .regions_full_for_spatialize()
  lass <- whep::lassaletta_grassland_share
  year <- as.integer(lass$year)
  by_name <- .grass_share_area_code(lass$Country, year, regions, "area_name")
  by_alias <- .grass_share_area_code(lass$Country, year, regions, "alias_map")
  lost <- lass[!is.na(by_name) & is.na(by_alias), ]
  zero <- c("South Sudan", "Botswana")
  expect_true(all(lost$grass_share[lost$Country %in% zero] == 0))
  # Czechoslovakia and Yugoslav SFR are refused only after they dissolved,
  # when FAOSTAT books no N total under their area codes (51, 248).
  expect_gte(min(lost$year[lost$Country == "Czechoslovakia"]), 1993)
  expect_gte(min(lost$year[lost$Country == "Yugoslav SFR"]), 1992)
  expect_lte(max(lost$grass_share[lost$Country == "Viet Nam"]), 0.003)
  # China, the substantive gain, resolves under the alias route only.
  china <- lass$Country == "China"
  expect_true(all(is.na(by_name[china])))
  expect_equal(
    unique(by_alias[china]),
    regions$area_code[match("CHN", regions$iso3c)]
  )
})


test_that(".dedup_grass_share collapses only the alias route's Sudan pair", {
  .need_spatialize_helper(".dedup_grass_share")
  regions <- .regions_full_for_spatialize()
  resolved <- function(route) {
    whep::lassaletta_grassland_share |>
      dplyr::mutate(
        area_code = .grass_share_area_code(
          Country,
          year = as.integer(year),
          area_lookup = regions,
          route = route
        )
      ) |>
      dplyr::filter(!is.na(area_code))
  }
  by_name <- resolved("area_name")
  by_alias <- resolved("alias_map")
  # The name route has no duplicate key, so the rule is a no-op there.
  expect_equal(sum(duplicated(by_name[c("year", "area_code")])), 0L)
  expect_equal(nrow(.dedup_grass_share(by_name)), nrow(by_name))
  # The alias route has 49, all Sudan, all on one area code.
  dup <- by_alias[duplicated(by_alias[c("year", "area_code")]), ]
  expect_equal(nrow(dup), 49L)
  expect_equal(
    unique(dup$area_code),
    regions$area_code[match("SDN", regions$iso3c)]
  )
  expect_setequal(
    unique(by_alias$Country[
      by_alias$area_code == regions$area_code[match("SDN", regions$iso3c)]
    ]),
    c("Sudan", "Sudan (former)")
  )
  expect_equal(nrow(.dedup_grass_share(by_alias)), nrow(by_alias) - 49L)
  expect_equal(
    sum(duplicated(
      .dedup_grass_share(by_alias)[c("year", "area_code")]
    )),
    0L
  )
})


test_that(".dedup_grass_share aborts when two labels disagree", {
  .need_spatialize_helper(".dedup_grass_share")
  clash <- tibble::tribble(
    ~year, ~area_code, ~grass_share,
    1961L, 276L,       0.00,
    1961L, 276L,       0.20
  )
  expect_error(.dedup_grass_share(clash), "methodological choice")
  agree <- tibble::tribble(
    ~year, ~area_code, ~grass_share,
    1961L, 276L,       0.05,
    1961L, 276L,       0.05
  )
  expect_equal(nrow(.dedup_grass_share(agree)), 1L)
})


# ---- HaNi N deposition (whep#259) ---------------------------------------
#
# HaNi's NetCDF declares `units = "g N"`, `long_name = "NHX-N deposition to
# land within the grid cell"` -- an extensive mass per 5-arcmin cell, so the
# conversion to kg N/ha is exactly `value_g / 1000 / cell_area_ha` and the
# mass must survive the round trip. The bug these tests lock out divided by a
# fixed 1e7 (1000 g/kg times an assumed 1e4 ha per native cell), which is
# latitude-blind: it gave two cells carrying the same grams the same rate, and
# lost 29% of HaNi's 2014 mass globally.

.hani_mass_fixture <- function() {
  # Same 1e9 g N in every cell, at latitudes whose true 0.5-degree areas
  # differ by a factor of three, so a latitude-blind divisor is detectable.
  tibble::tribble(
    ~lon,  ~lat,  ~year, ~value_g,
    10.25,  0.25, 2014L, 1e9,
    10.25, 40.25, 2014L, 1e9,
    10.25, 70.25, 2014L, 1e9
  )
}


test_that(".hani_deposition_rate conserves the HaNi source mass", {
  .need_spatialize_helper(".hani_deposition_rate")
  nhx <- .hani_mass_fixture()
  noy <- dplyr::mutate(.hani_mass_fixture(), value_g = 4e8)
  out <- .hani_deposition_rate(nhx, noy)
  expect_equal(nrow(out), 3L)
  # rate x whole-cell area x 1000 g/kg == the two species' summed grams.
  recovered <- out$deposit_kg_n_ha * cell_area_ha_by_lat(out$lat) * 1000
  expect_equal(recovered, rep(1.4e9, 3L))
  # Per species too, so a mix-up between the two cannot hide in the total.
  expect_equal(
    out$nhx * cell_area_ha_by_lat(out$lat) * 1000,
    rep(1e9, 3L)
  )
  expect_equal(out$deposit_kg_n_ha, out$nhx + out$noy)
  expect_equal(unique(out$method_deposition), "hani")
})


test_that(".hani_deposition_rate scales the rate with the cell area", {
  .need_spatialize_helper(".hani_deposition_rate")
  out <- .hani_deposition_rate(
    .hani_mass_fixture(),
    dplyr::mutate(.hani_mass_fixture(), value_g = 0)
  )
  # The whole point: equal grams at unequal latitudes are unequal rates. A
  # fixed divisor makes these three identical.
  expect_gt(dplyr::n_distinct(round(out$deposit_kg_n_ha, 6)), 1L)
  # And the ordering is forced: the poleward cell is smaller, so its rate is
  # higher, in the exact ratio of the two cell areas.
  areas <- cell_area_ha_by_lat(out$lat)
  expect_equal(
    out$deposit_kg_n_ha[out$lat == 70.25] /
      out$deposit_kg_n_ha[out$lat == 0.25],
    areas[out$lat == 0.25] / areas[out$lat == 70.25]
  )
})


test_that(".hani_deposition_rate drops the land-masked ocean", {
  .need_spatialize_helper(".hani_deposition_rate")
  zeros <- dplyr::mutate(.hani_mass_fixture(), value_g = 0)
  expect_equal(nrow(.hani_deposition_rate(zeros, zeros)), 0L)
  # A cell present in one species only still keeps its own mass.
  one <- .hani_deposition_rate(
    .hani_mass_fixture()[1, ],
    .hani_mass_fixture()[2, ]
  )
  expect_equal(nrow(one), 2L)
  expect_equal(sum(one$noy == 0), 1L)
})


test_that(".extract_hani_deposition returns NULL with no NetCDFs", {
  .need_spatialize_helper(".extract_hani_deposition")
  dir <- withr::local_tempdir()
  expect_null(.extract_hani_deposition(dir))
  dir.create(file.path(dir, "HaNi"))
  expect_null(.extract_hani_deposition(dir))
  # One of the two present is not enough: a half-extracted archive must not
  # look like a usable directory.
  file.create(file.path(dir, "HaNi", "ndep_nhx.nc"))
  expect_null(.extract_hani_deposition(dir))
})


test_that(".extract_hani_deposition reads both species offline", {
  .need_spatialize_helper(".extract_hani_deposition")
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "HaNi"))
  file.create(file.path(dir, "HaNi", c("ndep_nhx.nc", "ndep_noy.nc")))
  seen <- character()
  testthat::local_mocked_bindings(
    read_n_deposition = function(species, hani_dir = NULL, ...) {
      seen <<- c(seen, species)
      expect_equal(hani_dir, file.path(dir, "HaNi"))
      dplyr::mutate(
        .hani_mass_fixture(),
        value_g = if (species == "nhx") value_g else value_g / 2
      )
    },
    .package = "whep"
  )
  out <- .extract_hani_deposition(dir)
  expect_setequal(seen, c("nhx", "noy"))
  expect_equal(nrow(out), 3L)
  expect_equal(
    out$deposit_kg_n_ha * cell_area_ha_by_lat(out$lat) * 1000,
    rep(1.5e9, 3L)
  )
})


test_that(".resolve_n_excretion names the columns it is missing (#621)", {
  .need_spatialize_helper(".resolve_n_excretion")
  # Each bullet of a cli message is its own format string, so the plural
  # marker in the first bullet had no quantity at all -- the column names sit
  # in the second -- and cli aborted with "Cannot pluralize without a
  # quantity" on every call, whatever the input. Two missing columns, so the
  # plural branch is the one exercised.
  bad <- tibble::tibble(year = 2000L, area_code = 41L)
  cnd <- expect_error(
    .resolve_n_excretion(bad, keys = NULL),
    class = "rlang_error"
  )
  expect_match(conditionMessage(cnd), "species_group")
  expect_match(conditionMessage(cnd), "nex_kg_n_head")
  expect_match(conditionMessage(cnd), "missing required columns")
  # One missing column takes the singular branch.
  cnd1 <- expect_error(
    .resolve_n_excretion(
      dplyr::mutate(bad, species_group = "cattle"),
      keys = NULL
    ),
    class = "rlang_error"
  )
  expect_match(conditionMessage(cnd1), "missing required column:")
})

test_that("spatial Nex defaults reject unpriced rows unless opted in", {
  .need_spatialize_helper(".compute_default_n_excretion")
  keys <- tibble::tribble(
    ~year, ~area_code, ~species_group,
    2020L, 231L, "buffalo",
    2020L, 231L, "other"
  )
  err <- rlang::catch_cnd(.compute_default_n_excretion(keys))
  expect_s3_class(err, "whep_missing_nex")
  if (inherits(err, "whep_missing_nex")) {
    expect_equal(err$missing_coefficients$species_group, keys$species_group)
  }
  explicit <- .compute_default_n_excretion(keys, nex_missing = "as_shipped")
  expect_equal(explicit$nex_kg_n_head, c(55, 2))
  expect_equal(explicit$source, c("as_shipped_global", "fallback_other_2kg"))
})
