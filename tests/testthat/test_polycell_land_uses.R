# Two polities share cell A; polity X also holds cell B. Every input is injected
# so the suite never reaches the network or a WHEP_* path.

.plu_fx_support <- function() {
  tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code,    ~year, ~land_area_ha,
    "A-X",        0.25, 0.25, "AUS-1901-2025", 2000L, 60,
    "A-Y",        0.25, 0.25, "BWA-1966-2025", 2000L, 40,
    "B-X",        0.75, 0.25, "AUS-1901-2025", 2000L, 100
  )
}

# `fraction` is LUH2's share of the WHOLE cell and is repeated identically on
# every polycell of a border cell, which is why the producer takes shares from
# it rather than from area_ha.
.plu_fx_pattern <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.30,
    0.25, 0.25, 2000L, "grassland", 0.10,
    0.25, 0.25, 2000L, "urban", 0.05,
    0.25, 0.25, 2000L, "natural", 0.55,
    0.75, 0.25, 2000L, "cropland", 0.20,
    0.75, 0.25, 2000L, "grassland", 0.20,
    0.75, 0.25, 2000L, "natural", 0.60
  )
}

# Injected empty rather than left NULL: an absent input falls back to its reader,
# and the suite must never reach the network (AGENTS.md).
.plu_fx_no_meadows <- function() {
  tibble::tibble(
    polity_code = character(0),
    year = integer(0),
    meadow_ha = numeric(0)
  )
}

.plu_fx_no_trend <- function() {
  tibble::tibble(
    polity_code = character(0),
    year = integer(0),
    luh2_ha = numeric(0)
  )
}

# Spillover derives the forest split from the raw LUH2 states when it is not
# supplied, which is a download. Injected empty here so the suite stays offline;
# the test that actually exercises the preference supplies a real split.
.plu_fx_no_split <- function() {
  tibble::tibble(
    lon = numeric(0),
    lat = numeric(0),
    nonforest_share = numeric(0)
  )
}

# X: cropland level is 2x its pattern, grassland level 0.5x.
# Y: cropland 0.5x, grassland 2x.
.plu_fx_cropland <- function() {
  tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 76,           "fao",
    "BWA-1966-2025", 2000L, 6,            "fao"
  )
}

.plu_fx_grassland <- function() {
  tibble::tribble(
    ~polity_code,    ~year, ~impact_u,
    "AUS-1901-2025", 2000L, 13,
    "BWA-1966-2025", 2000L, 8
  )
}

.plu_fx_data <- function(...) {
  # Replaced wholesale, never merged: utils::modifyList() recurses into a
  # tibble (a tibble is a list) and would splice columns of different lengths.
  base <- list(
    polycell_support = .plu_fx_support(),
    pattern = .plu_fx_pattern(),
    cropland_level = .plu_fx_cropland(),
    grassland_level = .plu_fx_grassland(),
    temporary_meadows = .plu_fx_no_meadows(),
    luh2_grassland = .plu_fx_no_trend(),
    natural_split = .plu_fx_no_split()
  )
  over <- list(...)
  base[names(over)] <- over
  base
}

.plu_run <- function(...) {
  whep::build_polycell_land_uses(data = .plu_fx_data(...))
}

test_that("classes partition the polycell's land exactly", {
  out <- .plu_run()
  totals <- out |>
    dplyr::summarise(total = sum(.data$area_ha), .by = c("polycell_id", "year"))
  expect_equal(
    totals$total[match(c("A-X", "A-Y", "B-X"), totals$polycell_id)],
    c(60, 40, 100)
  )
})

test_that("inland water and ice never become a land use", {
  out <- .plu_run()
  expect_false(any(c("inland_water", "ice") %in% out$land_use))
  expect_setequal(
    unique(out$land_use),
    c("cropland", "grassland", "urban", "natural")
  )
})

test_that("national class totals reproduce the statistical level", {
  out <- .plu_run()
  expect_false("area_code" %in% names(out))
  totals <- out |>
    dplyr::filter(.data$area_source == "anchored") |>
    dplyr::summarise(
      total = sum(.data$area_ha),
      .by = c("polity_code", "land_use")
    )
  expect_equal(
    totals$total[
      totals$polity_code == "AUS-1901-2025" & totals$land_use == "cropland"
    ],
    76
  )
  expect_equal(
    totals$total[
      totals$polity_code == "AUS-1901-2025" & totals$land_use == "grassland"
    ],
    13
  )
  expect_equal(
    totals$total[
      totals$polity_code == "BWA-1966-2025" & totals$land_use == "cropland"
    ],
    6
  )
  expect_equal(
    totals$total[
      totals$polity_code == "BWA-1966-2025" & totals$land_use == "grassland"
    ],
    8
  )
})

test_that("the pattern comes from fraction, not from a per-polity area", {
  # Both polycells of cell A see the same `fraction`; their cropland must be in
  # proportion to their own land (60:40), not to anything the pattern says about
  # territory.
  out <- .plu_run() |>
    dplyr::filter(.data$land_use == "urban")
  urban <- out$area_ha[match(c("A-X", "A-Y"), out$polycell_id)]
  expect_equal(urban, c(0.05 * 60, 0.05 * 40))
})

test_that("the statistical-versus-pattern disagreement is named, not absorbed", {
  out <- .plu_run()
  ax_crop <- out |>
    dplyr::filter(.data$polycell_id == "A-X", .data$land_use == "cropland")
  # pattern 0.30 * 60 = 18; anchored to 2x the national pattern -> 36
  expect_equal(ax_crop$area_ha, 36)
  expect_equal(ax_crop$statistical_pattern_disagreement_ha, 18)
  # natural is the residual and carries no disagreement of its own
  nat <- out |> dplyr::filter(.data$land_use == "natural")
  expect_true(all(is.na(nat$statistical_pattern_disagreement_ha)))
})

test_that("a backcast level is excluded from the disagreement diagnostic", {
  crop <- .plu_fx_cropland()
  crop$source <- "luh2"
  out <- .plu_run(cropland_level = crop) |>
    dplyr::filter(.data$land_use == "cropland")
  expect_true(all(out$level_source == "luh2_backcast_cropland"))
  expect_true(all(is.na(out$statistical_pattern_disagreement_ha)))
  # the level still binds; only the diagnostic is withheld
  expect_equal(sum(out$area_ha[out$polity_code == "AUS-1901-2025"]), 76)
})

test_that("urban is pattern-only and says so", {
  out <- .plu_run() |> dplyr::filter(.data$land_use == "urban")
  expect_true(all(out$area_source == "pattern_only"))
  expect_true(all(out$allocation_status == "no_level_source"))
})

test_that("a polycell with no pattern is unclassified, never natural", {
  support <- dplyr::bind_rows(
    .plu_fx_support(),
    tibble::tibble(
      polycell_id = "C-X",
      lon = 5.25,
      lat = 0.25,
      polity_code = "AUS-1901-2025",
      year = 2000L,
      land_area_ha = 20
    )
  )
  out <- .plu_run(polycell_support = support) |>
    dplyr::filter(.data$polycell_id == "C-X")
  expect_equal(out$land_use, "unclassified")
  expect_equal(out$area_ha, 20)
  expect_equal(out$coverage_status, "unavailable")
})

test_that("a cell whose LUH2 states sum to zero is unclassified, not natural", {
  # #548: a land row of exactly 0 is PRESENT in the pattern, so an absence test
  # misses it and the residual would book the whole cell as natural.
  pattern <- dplyr::bind_rows(
    .plu_fx_pattern(),
    tibble::tibble(
      lon = 5.25,
      lat = 0.25,
      year = 2000L,
      land_use = c("cropland", "natural"),
      fraction = c(0, 0)
    )
  )
  support <- dplyr::bind_rows(
    .plu_fx_support(),
    tibble::tibble(
      polycell_id = "C-X",
      lon = 5.25,
      lat = 0.25,
      polity_code = "AUS-1901-2025",
      year = 2000L,
      land_area_ha = 20
    )
  )
  out <- .plu_run(polycell_support = support, pattern = pattern) |>
    dplyr::filter(.data$polycell_id == "C-X")
  expect_equal(out$land_use, "unclassified")
  expect_equal(out$area_ha, 20)
})

test_that("temporary meadows keep the FAO class but ride the grass pattern", {
  meadows <- tibble::tribble(
    ~polity_code,    ~year, ~meadow_ha,
    "AUS-1901-2025", 2000L, 38
  )
  out <- .plu_run(temporary_meadows = meadows)
  crop <- out |> dplyr::filter(.data$land_use == "cropland")
  # the level is unchanged in total: it is still FAO cropland
  expect_equal(sum(crop$area_ha[crop$polity_code == "AUS-1901-2025"]), 76)
  # but half of it now follows grassland's 6:20 split, not cropland's 18:20
  ax <- crop$area_ha[crop$polycell_id == "A-X"]
  expect_equal(ax, 38 * (18 / 38) + 38 * (6 / 26))
  expect_equal(sum(out$area_ha[out$polycell_id == "A-X"]), 60)
})

test_that("the pasture backcast splices onto the FAO 1961 level", {
  base_1961 <- tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code,    ~year, ~land_area_ha,
    "A-X",        0.25, 0.25, "AUS-1901-2025", 1961L, 60,
    "A-Y",        0.25, 0.25, "BEC-1885-1966", 1961L, 40,
    "B-X",        0.75, 0.25, "AUS-1901-2025", 1961L, 100
  )
  support <- base_1961 |>
    dplyr::mutate(year = 1960L) |>
    dplyr::bind_rows(base_1961)
  pattern <- dplyr::bind_rows(
    dplyr::mutate(.plu_fx_pattern(), year = 1960L),
    dplyr::mutate(.plu_fx_pattern(), year = 1961L)
  )
  crop <- tidyr::expand_grid(
    polity_code = c("AUS-1901-2025", "BEC-1885-1966"),
    year = c(1960L, 1961L)
  ) |>
    dplyr::mutate(cropland_ha = 10, source = "fao")
  grass <- tibble::tribble(
    ~polity_code,    ~year, ~impact_u,
    "AUS-1901-2025", 1961L, 26,
    "BEC-1885-1966", 1961L, 4
  )
  # LUH2's own national grass trend: half as much in 1960 as in 1961
  luh2 <- tibble::tribble(
    ~polity_code,    ~year, ~luh2_ha,
    "AUS-1901-2025", 1960L, 50,
    "AUS-1901-2025", 1961L, 100,
    "BEC-1885-1966", 1960L, 50,
    "BEC-1885-1966", 1961L, 100
  )
  out <- suppressWarnings(whep::build_polycell_land_uses(
    data = .plu_fx_data(
      polycell_support = support,
      pattern = pattern,
      cropland_level = crop,
      grassland_level = grass,
      luh2_grassland = luh2
    )
  )) |>
    dplyr::filter(
      .data$land_use == "grassland",
      .data$polity_code == "AUS-1901-2025"
    ) |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "year")

  expect_equal(out$total[out$year == 1961L], 26)
  expect_equal(out$total[out$year == 1960L], 13)
  expect_true(all(
    suppressWarnings(whep::build_polycell_land_uses(
      years = 1960L,
      data = .plu_fx_data(
        polycell_support = support,
        pattern = pattern,
        cropland_level = crop,
        grassland_level = grass,
        luh2_grassland = luh2
      )
    )) |>
      dplyr::filter(.data$land_use == "grassland") |>
      dplyr::pull("level_source") ==
      "luh2_backcast_pasture"
  ))
})

# ---- overfull reconciliation -------------------------------------------------

# X's cropland level is far beyond what its two polycells can hold.
.plu_fx_overfull <- function() {
  .plu_fx_data(
    cropland_level = tibble::tribble(
      ~polity_code,    ~year, ~cropland_ha, ~source,
      "AUS-1901-2025", 2000L, 200,          "fao",
      "BWA-1966-2025", 2000L, 6,            "fao"
    )
  )
}

test_that("overfull_method is validated and recorded", {
  expect_error(
    whep::build_polycell_land_uses(overfull_method = "nope"),
    class = "rlang_error"
  )
  out <- whep::build_polycell_land_uses(
    data = .plu_fx_overfull(),
    overfull_method = "cap"
  )
  expect_true(all(out$method_overfull == "cap"))
})

test_that("cap holds the partition and names the shortfall", {
  out <- whep::build_polycell_land_uses(
    data = .plu_fx_overfull(),
    overfull_method = "cap"
  )
  totals <- out |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "polycell_id")
  expect_equal(
    totals$total[match(c("A-X", "A-Y", "B-X"), totals$polycell_id)],
    c(60, 40, 100)
  )
  # X asked for 200 + 13 of agriculture across 160 ha of land, minus 3 urban
  expect_gt(sum(out$unplaceable_statistical_ha), 0)
  expect_equal(
    sum(out$area_ha[out$area_source == "anchored"]) +
      sum(out$unplaceable_statistical_ha),
    200 + 13 + 6 + 8
  )
})

test_that("spillover conserves: anchored in equals placed plus unplaceable", {
  # The fixture country is genuinely full (220 ha of level over 160 ha of land),
  # so the unplaceable warning is the documented behaviour, asserted below.
  out <- suppressWarnings(whep::build_polycell_land_uses(
    data = .plu_fx_overfull(),
    overfull_method = "spillover"
  ))
  totals <- out |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "polycell_id")
  expect_equal(
    totals$total[match(c("A-X", "A-Y", "B-X"), totals$polycell_id)],
    c(60, 40, 100)
  )
  expect_equal(
    sum(out$area_ha[out$area_source == "anchored"]) +
      sum(out$unplaceable_statistical_ha),
    200 + 13 + 6 + 8
  )
})

# A neighbour with spare land that holds ONE of the classes in excess but not
# the other. Cell C carries a grassland fraction and no cropland, so C-X has a
# grassland row to be credited and no cropland row -- while
# `.plu_receiver_capacity()`, built off the SUPPORT rather than off the
# allocation, offers its spare land to either class. That is the shape that
# defeats the polycell-level prune and reaches `.plu_ring_pairs()`: country 10
# is over on both classes, so C-X is a live receiver, and the CROPLAND excess
# sent there had no (polycell_id, year, land_use) row for
# `.plu_apply_received()` to credit. The hectare was dropped, the donor stayed
# debited, the residual rebooked the land as natural and
# `unplaceable_statistical_ha` still read 0 -- the quiet cap the method contract
# forbids, and 0.35 Mha of it on the real 2020 build.
.plu_fx_orphan_receiver <- function() {
  .plu_fx_data(
    polycell_support = dplyr::bind_rows(
      .plu_fx_support(),
      tibble::tibble(
        polycell_id = "C-X",
        lon = 0.75,
        lat = 0.75,
        polity_code = "AUS-1901-2025",
        year = 2000L,
        land_area_ha = 100
      )
    ),
    pattern = dplyr::bind_rows(
      .plu_fx_pattern(),
      tibble::tribble(
        ~lon, ~lat, ~year, ~land_use, ~fraction,
        0.75, 0.75, 2000L, "grassland", 0.4,
        0.75, 0.75, 2000L, "natural", 0.6
      )
    ),
    cropland_level = tibble::tribble(
      ~polity_code,    ~year, ~cropland_ha, ~source,
      "AUS-1901-2025", 2000L, 200,          "fao",
      "BWA-1966-2025", 2000L, 6,            "fao"
    ),
    grassland_level = tibble::tribble(
      ~polity_code,    ~year, ~impact_u,
      "AUS-1901-2025", 2000L, 100,
      "BWA-1966-2025", 2000L, 8
    )
  )
}

test_that("spillover never credits a class a receiver has no row for", {
  args <- .plu_fx_orphan_receiver()
  out <- suppressWarnings(whep::build_polycell_land_uses(
    data = args,
    overfull_method = "spillover"
  ))
  # The identity the silent drop broke: every anchored hectare is either
  # published in a class row or named as unplaceable. Measured against `cap`,
  # which reconciles the same input without moving anything, rather than written
  # down twice.
  capped <- whep::build_polycell_land_uses(data = args, overfull_method = "cap")
  expect_equal(
    sum(out$area_ha[out$area_source == "anchored"]) +
      sum(out$unplaceable_statistical_ha),
    sum(capped$area_ha[capped$area_source == "anchored"]) +
      sum(capped$unplaceable_statistical_ha)
  )
  # And it is still a partition: what cannot be credited stays with the donor as
  # unplaceable instead of quietly becoming the receiver's natural land.
  totals <- out |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "polycell_id")
  expect_equal(
    totals$total[match(c("A-X", "A-Y", "B-X", "C-X"), totals$polycell_id)],
    c(60, 40, 100, 100)
  )
  expect_false("cropland" %in% out$land_use[out$polycell_id == "C-X"])
})

test_that("spillover places more than cap discards", {
  args <- .plu_fx_overfull()
  capped <- whep::build_polycell_land_uses(
    data = args,
    overfull_method = "cap"
  )
  spilled <- suppressWarnings(whep::build_polycell_land_uses(
    data = args,
    overfull_method = "spillover"
  ))
  expect_lte(
    sum(spilled$unplaceable_statistical_ha),
    sum(capped$unplaceable_statistical_ha)
  )
})

# ---- input contracts ---------------------------------------------------------

test_that("a support repeating (polycell_id, year) is refused", {
  support <- dplyr::bind_rows(.plu_fx_support(), .plu_fx_support()[1, ])
  expect_error(
    whep::build_polycell_land_uses(
      data = .plu_fx_data(polycell_support = support)
    ),
    "repeats"
  )
})

test_that("a support missing a required column is named in the abort", {
  support <- dplyr::select(.plu_fx_support(), -"land_area_ha")
  expect_error(
    whep::build_polycell_land_uses(
      data = .plu_fx_data(polycell_support = support)
    ),
    "land_area_ha"
  )
})

test_that("an unplaceable statistical level warns rather than passing", {
  # polity Y has a grassland level but cell A carries grass everywhere, so give
  # Y a level for a class with no pattern at all by removing grass from the cell
  pattern <- .plu_fx_pattern() |>
    dplyr::filter(.data$land_use != "grassland")
  expect_warning(
    whep::build_polycell_land_uses(data = .plu_fx_data(pattern = pattern)),
    "could not be placed"
  )
})

test_that("the toy fixture matches the producer's own schema", {
  ex <- whep::build_polycell_land_uses(example = TRUE)
  expect_identical(
    names(ex),
    whep:::.plu_output_cols()
  )
  expect_false("area_code" %in% names(ex))
  expect_false("polity_area_code" %in% names(ex))
})

test_that("the ledger names its grassland source rather than inheriting it", {
  # whep#759: the grassland extension's own default is "luh2", which is a
  # different class definition, not a different source. A refactor must not let
  # the ledger pick that up silently.
  src <- deparse(body(whep:::.plu_grassland_level))
  expect_true(any(grepl('source = "faostat_pasture"', src, fixed = TRUE)))
})

# ---- revision pass: the failure branches S-B7 exists to protect --------------

test_that("an NA land area is refused, not silently treated as zero", {
  # Every balance-critical sum uses na.rm = TRUE, so an NA land_area_ha would
  # propagate to an NA `natural` that the overfull guard cannot see and nothing
  # warns about. S-B7: missing stays missing, and it never becomes a zero.
  support <- .plu_fx_support()
  support$land_area_ha[2] <- NA_real_
  expect_error(
    whep::build_polycell_land_uses(
      data = .plu_fx_data(polycell_support = support)
    ),
    class = "rlang_error"
  )
})

test_that("a duplicated statistical level is refused, not fanned out", {
  # Without an explicit relationship the level join would silently double the
  # anchored area, which reads downstream as a country with twice its cropland.
  crop <- dplyr::bind_rows(.plu_fx_cropland(), .plu_fx_cropland()[1, ])
  expect_error(
    whep::build_polycell_land_uses(
      data = .plu_fx_data(cropland_level = crop)
    ),
    class = "rlang_error"
  )
})

test_that("a zero-land polycell survives as a partition of nothing", {
  support <- dplyr::bind_rows(
    .plu_fx_support(),
    tibble::tibble(
      polycell_id = "D-X",
      lon = 0.25,
      lat = 0.25,
      polity_code = "AUS-1901-2025",
      year = 2000L,
      land_area_ha = 0
    )
  )
  out <- whep::build_polycell_land_uses(
    data = .plu_fx_data(polycell_support = support)
  ) |>
    dplyr::filter(.data$polycell_id == "D-X")
  expect_equal(sum(out$area_ha), 0)
  expect_false(any(is.na(out$area_ha)))
})

test_that("spillover consumes non-forested natural land before forest", {
  # SP-2. WHEP's LUH2 reader collapses primf/secdf/primn/secdn into `natural`,
  # so without a split every hectare counts as non-forested and this preference
  # goes inert. Two receivers with equal spare land, one all forest and one all
  # non-forested: the non-forested one must absorb the excess first.
  support <- tibble::tribble(
    ~polycell_id, ~lon,  ~lat, ~polity_code,    ~year, ~land_area_ha,
    "SRC",         0.25, 0.25, "AUS-1901-2025", 2000L, 100,
    "FOR",         0.75, 0.25, "AUS-1901-2025", 2000L, 100,
    "OPEN",       -0.25, 0.25, "AUS-1901-2025", 2000L, 100
  )
  pattern <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.90,
    0.25, 0.25, 2000L, "natural", 0.10,
    0.75, 0.25, 2000L, "cropland", 0.10,
    0.75, 0.25, 2000L, "natural", 0.90,
    -0.25, 0.25, 2000L, "cropland", 0.10,
    -0.25, 0.25, 2000L, "natural", 0.90
  )
  # FOR is entirely forest, OPEN entirely non-forested.
  split <- tibble::tribble(
    ~lon, ~lat, ~nonforest_share,
    0.25, 0.25, 1,
    0.75, 0.25, 0,
    -0.25, 0.25, 1
  )
  crop <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 220,          "fao"
  )
  out <- whep::build_polycell_land_uses(
    data = .plu_fx_data(
      polycell_support = support,
      pattern = pattern,
      cropland_level = crop,
      grassland_level = .plu_fx_grassland()[0, ],
      natural_split = split
    )
  )
  got <- out |>
    dplyr::filter(.data$land_use == "cropland") |>
    dplyr::select("polycell_id", "area_ha")
  open_ha <- got$area_ha[got$polycell_id == "OPEN"]
  forest_ha <- got$area_ha[got$polycell_id == "FOR"]
  # both start at 22 ha of pattern cropland; the open cell must end up with more
  expect_gt(open_ha, forest_ha)
  # and the partition still holds everywhere
  expect_equal(
    out |>
      dplyr::summarise(t = sum(.data$area_ha), .by = "polycell_id") |>
      dplyr::pull("t"),
    c(100, 100, 100)
  )
})

test_that("spillover says so when it cannot place, instead of capping", {
  # The methods are alternatives, never fallbacks: spillover that runs out of
  # room reports the remainder rather than quietly behaving like `cap`.
  expect_warning(
    out <- whep::build_polycell_land_uses(
      data = .plu_fx_overfull(),
      overfull_method = "spillover"
    ),
    "could not place"
  )
  expect_gt(sum(out$unplaceable_statistical_ha), 0)
  expect_true(all(out$method_overfull == "spillover"))
})

# whep#1178: the registered faostat-landuse pin carries `Note` as an all-NA
# logical (readr's type guess on an empty column). The meadow read never
# selects it, so its type must not move the result.
.plu_meadows_with_note <- function(note) {
  raw <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~`Element Code`, ~Year, ~Value,
    10,           6633,         5110,            2000,  2,
    10,           6620,         5110,            2000,  9
  ) |>
    dplyr::mutate(Note = note)
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::as.data.table(raw)
    }
  )
  whep:::.plu_read_landuse_item(6633L, years = 2000L)
}

test_that("a logical Note in the landuse pin does not move the meadow read", {
  as_logical <- .plu_meadows_with_note(NA)
  expect_identical(as_logical, .plu_meadows_with_note(NA_character_))
  expect_equal(as_logical$meadow_ha, 2000)
})

# whep#1034: the meadow split reads its item and element by code. A pin whose
# codes have moved matches no rows, and the split is then silently off -- every
# meadow hectare rides the cropland pattern, while the classes still tile every
# polycell exactly, because the partition holds whichever pattern the land is
# put on.
.plu_landuse_pin <- function(item_code = 6633, element_code = 5110) {
  tibble::tibble(
    `Area Code` = 10,
    `Item Code` = item_code,
    `Element Code` = element_code,
    Year = 2000,
    Value = 0.038
  )
}

.plu_run_on_pin <- function(pin) {
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::as.data.table(pin)
    }
  )
  .plu_run(temporary_meadows = NULL)
}

.plu_run_unguarded <- function(pin) {
  testthat::with_mocked_bindings(
    .plu_run_on_pin(pin),
    .plu_check_landuse_labels = function(landuse, item_code) invisible(NULL)
  )
}

.plu_polycell_totals <- function(out) {
  out |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "polycell_id") |>
    dplyr::arrange(.data$polycell_id) |>
    dplyr::pull(.data$total)
}

test_that("the landuse pin's meadow codes are read as supplied", {
  out <- .plu_run_on_pin(.plu_landuse_pin())
  ax <- out$area_ha[out$land_use == "cropland" & out$polycell_id == "A-X"]
  expect_equal(ax, 38 * (18 / 38) + 38 * (6 / 26))
})

test_that("a moved element code in the landuse pin is refused", {
  pin <- .plu_landuse_pin(element_code = 5111)
  unguarded <- .plu_run_unguarded(pin)
  ax <- unguarded$area_ha[
    unguarded$land_use == "cropland" & unguarded$polycell_id == "A-X"
  ]
  # The split is gone -- all 76 ha ride the cropland pattern -- and the
  # partition cannot tell.
  expect_equal(ax, 76 * 18 / 38)
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      .plu_polycell_totals(unguarded),
      c(60, 40, 100)
    )),
    guard = .plu_run_on_pin(pin),
    class = "whep_absent_label"
  )
})

test_that("a moved item code in the landuse pin is refused", {
  pin <- .plu_landuse_pin(item_code = 6632)
  unguarded <- .plu_run_unguarded(pin)
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      .plu_polycell_totals(unguarded),
      c(60, 40, 100)
    )),
    guard = .plu_run_on_pin(pin),
    class = "whep_absent_label"
  )
})

testthat::test_that("the pasture trend read refuses a moved state label", {
  # A read that fails is still skipped (no trend, no backcast), but a pin
  # whose `pastr`/`range` labels moved is a contract break, not a failed
  # read: it must not be swallowed into "no pre-1961 pasture" (whep#1034).
  renamed <- tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "ESP", 1950L, "Pasture", 5,
    "ESP", 1950L, "c3ann",   8
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) renamed,
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.plu_luh2_grassland(),
    class = "whep_absent_label"
  )
})

testthat::test_that("a failed pasture trend read still yields no trend", {
  testthat::local_mocked_bindings(
    .read_input = function(...) cli::cli_abort("pin board unreachable"),
    .package = "whep"
  )
  testthat::expect_null(whep:::.plu_luh2_grassland())
})

# ---- native polity_code & legacy parity (#1674) ------------------------------

test_that("pure polity_code matches legacy area_code inputs bit-for-bit", {
  legacy_crop <- tibble::tribble(
    ~area_code, ~year, ~cropland_ha, ~source,
    10L,        2000L, 76,           "fao",
    20L,        2000L, 6,            "fao"
  )
  legacy_grass <- tibble::tribble(
    ~area_code, ~year, ~impact_u,
    10L,        2000L, 13,
    20L,        2000L, 8
  )
  legacy_meadows <- tibble::tribble(
    ~area_code, ~year, ~meadow_ha,
    10L,        2000L, 38
  )
  native_meadows <- tibble::tribble(
    ~polity_code,    ~year, ~meadow_ha,
    "AUS-1901-2025", 2000L, 38
  )

  native_out <- .plu_run(temporary_meadows = native_meadows)
  legacy_out <- .plu_run(
    cropland_level = legacy_crop,
    grassland_level = legacy_grass,
    temporary_meadows = legacy_meadows
  )

  expect_false("area_code" %in% names(native_out))
  expect_identical(legacy_out, native_out)

  # Same parity under overfull spillover and cap
  overfull_legacy <- dplyr::mutate(
    legacy_crop,
    cropland_ha = c(200, 6)
  )
  native_cap <- whep::build_polycell_land_uses(
    data = .plu_fx_overfull(),
    overfull_method = "cap"
  )
  legacy_cap <- whep::build_polycell_land_uses(
    data = .plu_fx_data(
      cropland_level = overfull_legacy,
      grassland_level = legacy_grass
    ),
    overfull_method = "cap"
  )
  expect_identical(legacy_cap, native_cap)

  native_spill <- suppressWarnings(whep::build_polycell_land_uses(
    data = .plu_fx_overfull(),
    overfull_method = "spillover"
  ))
  legacy_spill <- suppressWarnings(whep::build_polycell_land_uses(
    data = .plu_fx_data(
      cropland_level = overfull_legacy,
      grassland_level = legacy_grass
    ),
    overfull_method = "spillover"
  ))
  expect_identical(legacy_spill, native_spill)
})

test_that("spillover never crosses a polity border sharing metadata area_code", {
  # Two distinct polities in adjacent cells carrying the same legacy area_code
  # metadata must never spill agricultural excess across their polity border.
  support <- tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code,    ~area_code, ~year, ~land_area_ha,
    "P1",         0.25, 0.25, "AAA-1900-2025", 999L,       2000L, 100,
    "P2",         0.75, 0.25, "BBB-1900-2025", 999L,       2000L, 100
  )
  pattern <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use,  ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.50,
    0.25, 0.25, 2000L, "natural",  0.50,
    0.75, 0.25, 2000L, "cropland", 0.10,
    0.75, 0.25, 2000L, "natural",  0.90
  )
  crop <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AAA-1900-2025", 2000L, 150,          "fao",
    "BBB-1900-2025", 2000L, 10,           "fao"
  )
  out <- suppressWarnings(whep::build_polycell_land_uses(
    data = .plu_fx_data(
      polycell_support = support,
      pattern = pattern,
      cropland_level = crop,
      grassland_level = .plu_fx_grassland()[0, ]
    ),
    overfull_method = "spillover"
  ))
  p2_crop <- out$area_ha[
    out$polycell_id == "P2" & out$land_use == "cropland"
  ]
  p1_unplaceable <- out$unplaceable_statistical_ha[
    out$polycell_id == "P1" & out$land_use == "cropland"
  ]
  expect_false("area_code" %in% names(out))
  expect_false("polity_area_code" %in% names(out))
  expect_equal(p2_crop, 10)
  expect_equal(p1_unplaceable, 50)
})

test_that("luh2 grassland source and reporting_polity_code work without area_code", {
  out_luh2 <- whep::build_polycell_land_uses(
    grassland_level_source = "luh2",
    data = .plu_fx_data(
      cropland_level = dplyr::rename(
        .plu_fx_cropland(),
        reporting_polity_code = "polity_code"
      )
    )
  )
  expect_false("area_code" %in% names(out_luh2))
  grass_rows <- dplyr::filter(out_luh2, .data$land_use == "grassland")
  expect_true(all(grass_rows$level_source == "luh2"))
  expect_equal(
    sum(out_luh2$area_ha[out_luh2$polycell_id == "A-X"]),
    60
  )

  # Missing both polity_code and area_code aborts cleanly
  expect_error(
    .plu_run(
      cropland_level = dplyr::select(.plu_fx_cropland(), -"polity_code")
    ),
    "Cannot determine polity key"
  )
})

test_that("build_polycell_land_uses preserves restricted provenance and drops selfref", {
  r_crop <- whep::whep_carry_access(
    dplyr::mutate(.plu_fx_cropland(), data_access = "restricted")
  )
  out_cap <- whep::build_polycell_land_uses(
    overfull_method = "cap",
    data = .plu_fx_data(
      cropland_level = dplyr::mutate(r_crop, cropland_ha = c(120, 6))
    )
  )
  expect_identical(whep::whep_data_access(out_cap), "restricted")
  expect_s3_class(out_cap, "whep_restricted_tbl")
  expect_null(attr(out_cap, ".internal.selfref"))

  out_spill <- whep::build_polycell_land_uses(
    overfull_method = "spillover",
    data = .plu_fx_data(
      cropland_level = dplyr::mutate(r_crop, cropland_ha = c(120, 6))
    )
  )
  expect_identical(whep::whep_data_access(out_spill), "restricted")
  expect_s3_class(out_spill, "whep_restricted_tbl")
  expect_null(attr(out_spill, ".internal.selfref"))

  # Unmarked inputs stay clean tbl_df without .internal.selfref
  pub <- .plu_run()
  expect_identical(whep::whep_data_access(pub), "unknown")
  expect_null(attr(pub, ".internal.selfref"))
})

test_that("spillover fast path handles multi-ring nonforest then forest pools", {
  support <- tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code,    ~year, ~land_area_ha,
    "C0",         0.25, 0.25, "AUS-1901-2025", 2000L, 100,
    "C1",         0.75, 0.25, "AUS-1901-2025", 2000L, 100,
    "C2",         1.75, 0.25, "AUS-1901-2025", 2000L, 100
  )
  pattern <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use, ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.90,
    0.25, 0.25, 2000L, "natural",  0.10,
    0.75, 0.25, 2000L, "cropland", 0.10,
    0.75, 0.25, 2000L, "natural",  0.90,
    1.75, 0.25, 2000L, "cropland", 0.10,
    1.75, 0.25, 2000L, "natural",  0.90
  )
  nsplit <- tibble::tribble(
    ~lon, ~lat, ~nonforest_share,
    0.25, 0.25, 0.5,
    0.75, 0.25, 0.2,
    1.75, 0.25, 1.0
  )
  crop <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 250,          "fao"
  )
  out <- whep::build_polycell_land_uses(
    overfull_method = "spillover",
    data = .plu_fx_data(
      polycell_support = support,
      pattern = pattern,
      cropland_level = crop,
      grassland_level = .plu_fx_grassland()[0L, ],
      natural_split = nsplit
    )
  )
  # Every polycell partitions its 100 ha exactly and reaches ring 3 (C2)
  totals <- out |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "polycell_id")
  expect_equal(totals$total, c(100, 100, 100), tolerance = 1e-9)
  c2_crop <- dplyr::filter(
    out,
    .data$polycell_id == "C2",
    .data$land_use == "cropland"
  )
  expect_equal(c2_crop$spillover_max_ring, 3L)
  expect_equal(
    sum(out$area_ha[out$land_use == "cropland"]),
    250,
    tolerance = 1e-9
  )
})

# ---- expanded offline coverage: invariants, edge inputs, and branches -------

test_that("land plus water plus ice equals territory with normalized shares and metadata", {
  support <- tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code,    ~year, ~territory_area_ha,
    ~land_area_ha, ~water_area_ha, ~ice_area_ha, ~reporting_polity_code,
    ~reporting_polity_name, ~reporting_polity_has_geometry,
    "A-X",        0.25, 0.25, "AUS-1901-2025", 2000L, 100,
    60,            30,             10,           "AUS-1901-2025",
    "Australia",            TRUE,
    "A-Y",        0.25, 0.25, "BWA-1966-2025", 2000L, 50,
    40,            10,             0,            "BWA-1966-2025",
    "Botswana",             TRUE,
    "B-X",        0.75, 0.25, "AUS-1901-2025", 2000L, 125,
    100,           20,             5,            "AUS-1901-2025",
    "Australia",            TRUE,
    "U-X",        2.25, 0.25, "AUS-1901-2025", 2000L, 45,
    30,            10,             5,            "AUS-1901-2025",
    "Australia",            TRUE
  )
  # Unnormalized fractions: cell A sums to 0.80 and cell B sums to 1.25.
  pattern <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use,  ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.24,
    0.25, 0.25, 2000L, "grassland", 0.08,
    0.25, 0.25, 2000L, "urban",    0.04,
    0.25, 0.25, 2000L, "natural",  0.44,
    0.75, 0.25, 2000L, "cropland", 0.25,
    0.75, 0.25, 2000L, "grassland", 0.25,
    0.75, 0.25, 2000L, "natural",  0.75
  )

  out <- .plu_run(polycell_support = support, pattern = pattern)

  expect_true(all(!is.na(out$area_ha)))
  expect_true(all(out$area_ha >= 0))
  expect_false(any(c("inland_water", "ice", "water") %in% out$land_use))

  recon <- out |>
    dplyr::summarise(
      land_sum = sum(.data$area_ha),
      .by = c("polycell_id", "year")
    ) |>
    dplyr::left_join(support, by = c("polycell_id", "year"))

  expect_equal(recon$land_sum, recon$land_area_ha, tolerance = 1e-10)
  expect_equal(
    recon$land_sum + recon$water_area_ha + recon$ice_area_ha,
    recon$territory_area_ha,
    tolerance = 1e-10
  )
  expect_equal(
    recon$land_sum / recon$land_area_ha,
    rep(1, nrow(recon)),
    tolerance = 1e-10
  )

  # Reporting polity metadata is carried across allocated, residual, and
  # unclassified rows.
  expect_true(all(
    c(
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    ) %in%
      names(out)
  ))
  ux <- dplyr::filter(out, .data$polycell_id == "U-X")
  expect_equal(ux$land_use, "unclassified")
  expect_equal(ux$reporting_polity_name, "Australia")
  expect_true(ux$reporting_polity_has_geometry)
})

test_that("interval-keyed support expands via years and scopes injected levels", {
  interval_sup <- tibble::tribble(
    ~polycell_id, ~cell_id, ~lon, ~lat, ~polity_code,    ~start_year,
    ~end_year, ~land_area_ha,
    "A-1",        1L,       0.25, 0.25, "AUS-1901-2025", 1999L,
    2002L,     60,
    "B-1",        2L,       0.75, 0.25, "AUS-1901-2025", 1999L,
    2002L,     100
  )
  pattern <- dplyr::bind_rows(
    dplyr::mutate(.plu_fx_pattern(), year = 1999L),
    dplyr::mutate(.plu_fx_pattern(), year = 2000L),
    dplyr::mutate(.plu_fx_pattern(), year = 2001L)
  )
  # Extra out-of-window year (1998) must be filtered out without warning.
  crop <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 1998L, 50,           "fao",
    "AUS-1901-2025", 2000L, 40,           "fao",
    "AUS-1901-2025", 2001L, 44,           "fao"
  )
  grass <- tibble::tribble(
    ~polity_code,    ~year, ~impact_u,
    "AUS-1901-2025", 1998L, 15,
    "AUS-1901-2025", 2000L, 20,
    "AUS-1901-2025", 2001L, 22
  )

  out <- expect_no_warning(whep::build_polycell_land_uses(
    years = 2000L:2001L,
    data = .plu_fx_data(
      polycell_support = interval_sup,
      pattern = pattern,
      cropland_level = crop,
      grassland_level = grass
    )
  ))

  expect_setequal(unique(out$year), c(2000L, 2001L))
  totals <- out |>
    dplyr::summarise(
      total = sum(.data$area_ha),
      .by = c("polycell_id", "year")
    )
  expect_equal(
    totals$total[totals$polycell_id == "A-1"],
    c(60, 60)
  )
  expect_equal(
    totals$total[totals$polycell_id == "B-1"],
    c(100, 100)
  )
  crop_yr <- out |>
    dplyr::filter(.data$land_use == "cropland") |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "year")
  expect_equal(crop_yr$total[match(c(2000L, 2001L), crop_yr$year)], c(40, 44))
})

test_that("duplicate pattern rows deduplicate and missing levels stay pattern_only", {
  dup_pattern <- dplyr::bind_rows(.plu_fx_pattern(), .plu_fx_pattern()[1L:3L, ])
  expect_identical(.plu_run(pattern = dup_pattern), .plu_run())

  # Drop polity Y's statistical cropland (NA) and grassland (absent).
  crop <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 76,           "fao",
    "BWA-1966-2025", 2000L, NA_real_,     "fao"
  )
  grass <- tibble::tribble(
    ~polity_code,    ~year, ~impact_u,
    "AUS-1901-2025", 2000L, 13
  )
  out <- .plu_run(cropland_level = crop, grassland_level = grass)
  bwa <- dplyr::filter(
    out,
    .data$polity_code == "BWA-1966-2025",
    .data$land_use %in% c("cropland", "grassland")
  )
  expect_true(all(bwa$area_source == "pattern_only"))
  expect_true(all(bwa$level_source == "luh2"))
  expect_true(all(bwa$allocation_status == "level_missing"))
  expect_true(all(is.na(bwa$statistical_pattern_disagreement_ha)))
  expect_equal(
    bwa$area_ha[match(c("cropland", "grassland"), bwa$land_use)],
    c(0.30 * 40, 0.10 * 40)
  )

  # luh2 grassland source with no grassland rows in pattern still partitions.
  no_grass_pat <- dplyr::filter(
    .plu_fx_pattern(),
    .data$land_use != "grassland"
  )
  out_ng <- whep::build_polycell_land_uses(
    grassland_level_source = "luh2",
    data = .plu_fx_data(pattern = no_grass_pat)
  )
  expect_false("grassland" %in% out_ng$land_use)
  expect_equal(
    out_ng |>
      dplyr::summarise(t = sum(.data$area_ha), .by = "polycell_id") |>
      dplyr::arrange(.data$polycell_id) |>
      dplyr::pull("t"),
    c(60, 40, 100)
  )

  # luh2 grassland source leaves disagreement NA on grassland rows.
  out_luh2 <- whep::build_polycell_land_uses(
    grassland_level_source = "luh2",
    data = .plu_fx_data()
  )
  g_rows <- dplyr::filter(out_luh2, .data$land_use == "grassland")
  expect_true(all(is.na(g_rows$statistical_pattern_disagreement_ha)))
})

test_that("temporary meadows handle aggregation, clamping, NA rows, empty cropland, and read failure", {
  # Multiple rows per polity-year sum; NA rows are ignored.
  meadows_multi <- tibble::tribble(
    ~polity_code,    ~year, ~meadow_ha,
    "AUS-1901-2025", 2000L, 18,
    "AUS-1901-2025", 2000L, 20,
    "AUS-1901-2025", 2000L, NA_real_
  )
  out_multi <- .plu_run(temporary_meadows = meadows_multi)
  ax_crop <- out_multi$area_ha[
    out_multi$polycell_id == "A-X" & out_multi$land_use == "cropland"
  ]
  expect_equal(ax_crop, 38 * (18 / 38) + 38 * (6 / 26))

  # All-NA temporary meadows collapse to zero meadows (no shift).
  meadows_na <- tibble::tribble(
    ~polity_code,    ~year, ~meadow_ha,
    "AUS-1901-2025", 2000L, NA_real_
  )
  expect_identical(.plu_run(temporary_meadows = meadows_na), .plu_run())

  # Meadow area exceeding cropland level clamps meadow_ha to level_ha while
  # keeping the 0-ha core cropland anchor so LUH2 cropland stays anchored.
  crop_in <- tibble::tribble(
    ~polity_code,    ~year, ~land_use,  ~level_ha, ~level_source,
    "AUS-1901-2025", 2000L, "cropland", 76,        "fao_cropland"
  )
  clamped <- whep:::.plu_split_meadows(
    crop_in,
    tibble::tribble(
      ~polity_code,    ~year, ~meadow_ha,
      "AUS-1901-2025", 2000L, 500
    )
  )
  expect_equal(clamped$level_ha, c(0, 76))
  expect_equal(clamped$pattern_class, c("cropland", "grassland"))

  # Empty cropland table with non-empty meadows hits .plu_split_meadows n == 0L.
  empty_split <- whep:::.plu_split_meadows(crop_in[0L, ], meadows_multi)
  expect_equal(nrow(empty_split), 0L)
  expect_true("pattern_class" %in% names(empty_split))

  # All-duplicated split rows in .plu_collapse_split_dt (only cropland +
  # grassland patterns with meadow split and no grassland level).
  sup_one <- .plu_fx_support()[1L, ]
  pat_two <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use,   ~fraction,
    0.25, 0.25, 2000L, "cropland",  0.30,
    0.25, 0.25, 2000L, "grassland", 0.20,
    0.25, 0.25, 2000L, "natural",   0.50
  )
  out_all_dup <- .plu_run(
    polycell_support = sup_one,
    pattern = pat_two,
    cropland_level = tibble::tribble(
      ~polity_code,    ~year, ~cropland_ha, ~source,
      "AUS-1901-2025", 2000L, 30,           "fao"
    ),
    grassland_level = .plu_fx_grassland()[0L, ],
    temporary_meadows = tibble::tribble(
      ~polity_code,    ~year, ~meadow_ha,
      "AUS-1901-2025", 2000L, 10
    )
  )
  expect_equal(
    out_all_dup$area_ha[out_all_dup$land_use == "cropland"],
    30
  )
  expect_equal(sum(out_all_dup$area_ha), 60)

  # Failed faostat-landuse read returns NULL cleanly without breaking build.
  testthat::local_mocked_bindings(
    .read_input = function(...) cli::cli_abort("offline"),
    .package = "whep"
  )
  expect_null(whep:::.plu_read_landuse_item(6633L, years = 2000L))
})

test_that("empty and all-zero inputs preserve partition invariants and schema", {
  # 0-row support with zero statistical levels returns a clean 0-row schema.
  zero_crop <- dplyr::mutate(.plu_fx_cropland(), cropland_ha = 0)
  zero_grass <- dplyr::mutate(.plu_fx_grassland(), impact_u = 0)
  out_empty_sup <- .plu_run(
    polycell_support = .plu_fx_support()[0L, ],
    cropland_level = zero_crop,
    grassland_level = zero_grass
  )
  expect_equal(nrow(out_empty_sup), 0L)
  expect_true(all(
    c("polycell_id", "land_use", "area_ha") %in% names(out_empty_sup)
  ))

  # 1-row support with 1-class pattern hits <= 1L fast paths cleanly.
  sup_one <- .plu_fx_support()[1L, ]
  pat_one <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use,  ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.40,
    0.25, 0.25, 2000L, "natural",  0.60
  )
  out_one <- .plu_run(
    polycell_support = sup_one,
    pattern = pat_one,
    cropland_level = tibble::tribble(
      ~polity_code,    ~year, ~cropland_ha, ~source,
      "AUS-1901-2025", 2000L, 25,           "fao"
    ),
    grassland_level = .plu_fx_grassland()[0L, ]
  )
  expect_equal(sum(out_one$area_ha), 60)
  expect_equal(out_one$area_ha[out_one$land_use == "cropland"], 25)
  expect_equal(out_one$area_ha[out_one$land_use == "natural"], 35)

  # 0-row pattern with support reporting metadata and positive levels warns
  # unplaced and classifies all land as unclassified.
  sup_meta <- dplyr::mutate(
    .plu_fx_support(),
    reporting_polity_code = .data$polity_code,
    reporting_polity_name = c("Australia", "Botswana", "Australia"),
    reporting_polity_has_geometry = TRUE
  )
  expect_warning(
    out_no_pat <- .plu_run(
      polycell_support = sup_meta,
      pattern = .plu_fx_pattern()[0L, ]
    ),
    "could not be placed"
  )
  expect_true(all(out_no_pat$land_use == "unclassified"))
  expect_equal(sum(out_no_pat$area_ha), sum(sup_meta$land_area_ha))
  expect_true("reporting_polity_name" %in% names(out_no_pat))

  # All-zero pattern across every cell with zero levels produces no warning and
  # routes every polycell to unclassified.
  zero_pat <- dplyr::mutate(.plu_fx_pattern(), fraction = 0)
  out_zero_pat <- expect_no_warning(.plu_run(
    pattern = zero_pat,
    cropland_level = zero_crop,
    grassland_level = zero_grass
  ))
  expect_true(all(out_zero_pat$land_use == "unclassified"))
  expect_equal(sum(out_zero_pat$area_ha), 200)
})

test_that("pasture backcast skips modern builds and handles missing or unmatched anchors", {
  # Modern-only build must never invoke .plu_luh2_grassland().
  testthat::local_mocked_bindings(
    .plu_luh2_grassland = function() {
      cli::cli_abort("should not read trend for modern build")
    },
    .package = "whep"
  )
  out_mod <- .plu_run(luh2_grassland = NULL)
  expect_equal(sum(out_mod$area_ha), 200)

  # Pre-1961 build with NULL trend read returns grassland without backcast.
  testthat::local_mocked_bindings(
    .plu_luh2_grassland = function() NULL,
    .package = "whep"
  )
  sup_1960 <- dplyr::mutate(.plu_fx_support(), year = 1960L)
  pat_1960 <- dplyr::mutate(.plu_fx_pattern(), year = 1960L)
  crop_1960 <- dplyr::mutate(.plu_fx_cropland(), year = 1960L)
  out_null_trend <- expect_no_warning(whep::build_polycell_land_uses(
    years = 1960L,
    data = .plu_fx_data(
      polycell_support = sup_1960,
      pattern = pat_1960,
      cropland_level = crop_1960,
      grassland_level = tibble::tribble(
        ~polity_code,    ~year, ~impact_u,
        "AUS-1901-2025", 1961L, 26
      ),
      luh2_grassland = NULL
    )
  ))
  g_1960 <- dplyr::filter(out_null_trend, .data$land_use == "grassland")
  expect_true(all(g_1960$allocation_status == "level_missing"))

  # Edge branches in .plu_backcast_polity().
  grass_1961 <- tibble::tribble(
    ~polity_code,    ~year, ~land_use,   ~level_ha, ~level_source,
    "AUS-1901-2025", 1961L, "grassland", 26,        "faostat_pasture"
  )
  # Empty grassland or empty luh2
  expect_identical(
    whep:::.plu_backcast_polity(grass_1961[0L, ], .plu_fx_no_trend(), 1961L),
    grass_1961[0L, ]
  )
  # No 1961 anchor in luh2
  expect_identical(
    whep:::.plu_backcast_polity(
      grass_1961,
      tibble::tibble(polity_code = "AUS-1901-2025", year = 1960L, luh2_ha = 50),
      1961L
    ),
    grass_1961
  )
  # Non-overlapping polity in 1961
  expect_identical(
    whep:::.plu_backcast_polity(
      grass_1961,
      tibble::tibble(
        polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
        year = c(1960L, 1961L),
        luh2_ha = c(50, 100)
      ),
      1961L
    ),
    grass_1961
  )
  # No pre-1961 rows in luh2
  expect_identical(
    whep:::.plu_backcast_polity(
      grass_1961,
      tibble::tibble(
        polity_code = "AUS-1901-2025",
        year = 1961L,
        luh2_ha = 100
      ),
      1961L
    ),
    grass_1961
  )
  # Pre-1961 rows only for an unanchored polity
  expect_identical(
    whep:::.plu_backcast_polity(
      grass_1961,
      tibble::tribble(
        ~polity_code,    ~year, ~luh2_ha,
        "AUS-1901-2025", 1961L, 100,
        "ESP-1800-2025", 1960L, 50
      ),
      1961L
    ),
    grass_1961
  )
  # Pre-1961 luh2_ha == 0 produces no positive backcast row
  expect_identical(
    whep:::.plu_backcast_polity(
      grass_1961,
      tibble::tribble(
        ~polity_code,    ~year, ~luh2_ha,
        "AUS-1901-2025", 1961L, 100,
        "AUS-1901-2025", 1960L, 0
      ),
      1961L
    ),
    grass_1961
  )
})

test_that("natural split reader computes nonforest share from raw LUH2 states", {
  # Normal raw states: cell 1 is 25% nonforest, cell 2 has 0 natural total -> 1.
  raw_states <- tibble::tribble(
    ~lon, ~lat, ~land_use, ~fraction,
    0.25, 0.25, "primf",   0.45,
    0.25, 0.25, "secdf",   0.15,
    0.25, 0.25, "primn",   0.15,
    0.25, 0.25, "secdn",   0.05,
    0.25, 0.25, "c3ann",   0.20,
    0.75, 0.25, "primf",   0,
    0.75, 0.25, "primn",   0
  )
  testthat::local_mocked_bindings(
    .luh2_read_states_source = function(years = NULL) raw_states,
    .package = "whep"
  )
  split <- whep:::.plu_natural_split(NULL, years = 2000L)
  expect_equal(
    split$nonforest_share[match(c(0.25, 0.75), split$lon)],
    c(0.20 / 0.80, 1),
    tolerance = 1e-12
  )

  # States without any natural classes return empty tibble.
  testthat::local_mocked_bindings(
    .luh2_read_states_source = function(years = NULL) {
      tibble::tibble(lon = 0.25, lat = 0.25, land_use = "c3ann", fraction = 1)
    },
    .package = "whep"
  )
  expect_equal(nrow(whep:::.plu_read_natural_split(2000L)), 0L)

  # Failed raw-state read falls back to empty split cleanly.
  testthat::local_mocked_bindings(
    .luh2_read_states_source = function(years = NULL) {
      cli::cli_abort("states unavailable")
    },
    .package = "whep"
  )
  expect_equal(nrow(whep:::.plu_read_natural_split(2000L)), 0L)
})

test_that("spillover probe path handles unique keys, duplicate cell keys, multi-polity pools, and max ring", {
  # 1 donor + 10 receivers at ring 2 (none at ring 1): n_probe = 8 <= n_cart = 10
  # exercises both ring-1 probe miss and ring-2 fast match() hit.
  rec_lons <- c(1.25, 1.25, 1.25, 1.25, 1.25, -0.75, -0.75, -0.75, -0.75, -0.75)
  rec_lats <- c(-0.75, -0.25, 0.25, 0.75, 1.25, -0.75, -0.25, 0.25, 0.75, 1.25)
  n_rec <- length(rec_lons)
  sup_grid <- dplyr::bind_rows(
    tibble::tibble(
      polycell_id = "D0",
      lon = 0.25,
      lat = 0.25,
      polity_code = "AUS-1901-2025",
      year = 2000L,
      land_area_ha = 100
    ),
    tibble::tibble(
      polycell_id = paste0("R", seq_len(n_rec)),
      lon = rec_lons,
      lat = rec_lats,
      polity_code = "AUS-1901-2025",
      year = 2000L,
      land_area_ha = 20
    )
  )
  pat_grid <- dplyr::bind_rows(
    tibble::tribble(
      ~lon, ~lat, ~year, ~land_use,  ~fraction,
      0.25, 0.25, 2000L, "cropland", 0.90,
      0.25, 0.25, 2000L, "natural",  0.10
    ),
    tibble::tibble(
      lon = rep(rec_lons, each = 2L),
      lat = rep(rec_lats, each = 2L),
      year = 2000L,
      land_use = rep(c("cropland", "natural"), times = n_rec),
      fraction = rep(c(0.05, 0.95), times = n_rec)
    )
  )
  crop_grid <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 180,          "fao"
  )

  out_probe <- whep::build_polycell_land_uses(
    overfull_method = "spillover",
    data = .plu_fx_data(
      polycell_support = sup_grid,
      pattern = pat_grid,
      cropland_level = crop_grid,
      grassland_level = .plu_fx_grassland()[0L, ]
    )
  )
  expect_equal(
    sum(out_probe$area_ha[out_probe$land_use == "cropland"]),
    180,
    tolerance = 1e-9
  )
  expect_equal(sum(out_probe$unplaceable_statistical_ha), 0)
  expect_equal(
    unique(stats::na.omit(out_probe$spillover_max_ring)),
    2L
  )

  # Placing one of the 10 receivers at ring 1 exercises the fast match() hit
  # branch (n_probe = 8 <= n_cart = 10, unique receiver keys).
  sup_ring1 <- sup_grid
  sup_ring1$lon[2L] <- 0.75
  sup_ring1$lat[2L] <- 0.25
  pat_ring1 <- dplyr::bind_rows(
    pat_grid,
    tibble::tribble(
      ~lon, ~lat, ~year, ~land_use,  ~fraction,
      0.75, 0.25, 2000L, "cropland", 0.05,
      0.75, 0.25, 2000L, "natural",  0.95
    )
  )
  out_ring1 <- whep::build_polycell_land_uses(
    overfull_method = "spillover",
    data = .plu_fx_data(
      polycell_support = sup_ring1,
      pattern = pat_ring1,
      cropland_level = crop_grid,
      grassland_level = .plu_fx_grassland()[0L, ]
    )
  )
  expect_equal(
    sum(out_ring1$area_ha[out_ring1$land_use == "cropland"]),
    180,
    tolerance = 1e-9
  )
  expect_equal(
    out_ring1$spillover_max_ring[
      out_ring1$polycell_id == "R1" & out_ring1$land_use == "cropland"
    ],
    1L
  )

  # Duplicate (polity, lon, lat) receiver key triggers non-unique probe branch.
  sup_dup_cell <- dplyr::bind_rows(
    sup_grid,
    tibble::tibble(
      polycell_id = "R1_dup",
      lon = rec_lons[[1L]],
      lat = rec_lats[[1L]],
      polity_code = "AUS-1901-2025",
      year = 2000L,
      land_area_ha = 20
    )
  )
  out_dup_key <- whep::build_polycell_land_uses(
    overfull_method = "spillover",
    data = .plu_fx_data(
      polycell_support = sup_dup_cell,
      pattern = pat_grid,
      cropland_level = crop_grid,
      grassland_level = .plu_fx_grassland()[0L, ]
    )
  )
  expect_equal(
    sum(out_dup_key$area_ha[out_dup_key$land_use == "cropland"]),
    180,
    tolerance = 1e-9
  )
  expect_equal(
    out_dup_key |>
      dplyr::summarise(t = sum(.data$area_ha), .by = "polycell_id") |>
      dplyr::left_join(sup_dup_cell, by = "polycell_id") |>
      dplyr::summarise(err = max(abs(.data$t - .data$land_area_ha))) |>
      dplyr::pull("err"),
    0,
    tolerance = 1e-9
  )

  # Max-ring ceiling stops spillover before reaching ring 2 and warns.
  testthat::local_mocked_bindings(
    .plu_max_ring = function() 1L,
    .package = "whep"
  )
  expect_warning(
    out_capped_ring <- whep::build_polycell_land_uses(
      overfull_method = "spillover",
      data = .plu_fx_data(
        polycell_support = sup_grid,
        pattern = pat_grid,
        cropland_level = crop_grid,
        grassland_level = .plu_fx_grassland()[0L, ]
      )
    ),
    "could not place"
  )
  expect_gt(sum(out_capped_ring$unplaceable_statistical_ha), 0)
  expect_equal(
    sum(out_capped_ring$area_ha[out_capped_ring$area_source == "anchored"]) +
      sum(out_capped_ring$unplaceable_statistical_ha),
    180,
    tolerance = 1e-9
  )
})

test_that("spillover handles all-full polities, cross-polity pool mismatch, and empty helper inputs", {
  # Every polycell in the polity is overfull -> zero spare receiver capacity.
  sup_full <- tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code,    ~year, ~land_area_ha,
    "F1",         0.25, 0.25, "AUS-1901-2025", 2000L, 50,
    "F2",         0.75, 0.25, "AUS-1901-2025", 2000L, 50
  )
  pat_full <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use,  ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.50,
    0.25, 0.25, 2000L, "natural",  0.50,
    0.75, 0.25, 2000L, "cropland", 0.50,
    0.75, 0.25, 2000L, "natural",  0.50
  )
  crop_full <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 200,          "fao"
  )
  expect_warning(
    out_full <- whep::build_polycell_land_uses(
      overfull_method = "spillover",
      data = .plu_fx_data(
        polycell_support = sup_full,
        pattern = pat_full,
        cropland_level = crop_full,
        grassland_level = .plu_fx_grassland()[0L, ]
      )
    ),
    "could not place"
  )
  expect_equal(sum(out_full$unplaceable_statistical_ha), 100)
  expect_equal(sum(out_full$area_ha), 100)

  # Two polities where polity A has a donor and only forested spare land, while
  # polity B has non-forested spare land and no donor (hits empty u_d in
  # non-forest pool, then falls back to forest pool for polity A).
  sup_mix <- tibble::tribble(
    ~polycell_id, ~lon, ~lat, ~polity_code,    ~year, ~land_area_ha,
    "A1",         0.25, 0.25, "AUS-1901-2025", 2000L, 100,
    "A2",         0.75, 0.25, "AUS-1901-2025", 2000L, 100,
    "B1",         2.25, 0.25, "BWA-1966-2025", 2000L, 100
  )
  pat_mix <- tibble::tribble(
    ~lon, ~lat, ~year, ~land_use,  ~fraction,
    0.25, 0.25, 2000L, "cropland", 0.90,
    0.25, 0.25, 2000L, "natural",  0.10,
    0.75, 0.25, 2000L, "cropland", 0.10,
    0.75, 0.25, 2000L, "natural",  0.90,
    2.25, 0.25, 2000L, "cropland", 0.10,
    2.25, 0.25, 2000L, "natural",  0.90
  )
  split_mix <- tibble::tribble(
    ~lon, ~lat, ~nonforest_share,
    0.25, 0.25, 0,
    0.75, 0.25, 0,
    2.25, 0.25, 1
  )
  crop_mix <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 160,          "fao",
    "BWA-1966-2025", 2000L, 10,           "fao"
  )
  out_mix <- whep::build_polycell_land_uses(
    overfull_method = "spillover",
    data = .plu_fx_data(
      polycell_support = sup_mix,
      pattern = pat_mix,
      cropland_level = crop_mix,
      grassland_level = .plu_fx_grassland()[0L, ],
      natural_split = split_mix
    )
  )
  expect_equal(
    sum(out_mix$area_ha[
      out_mix$polity_code == "AUS-1901-2025" & out_mix$land_use == "cropland"
    ]),
    160,
    tolerance = 1e-9
  )
  expect_equal(
    out_mix$area_ha[
      out_mix$polycell_id == "B1" & out_mix$land_use == "cropland"
    ],
    10
  )

  # Cap keeps pattern-only urban intact when scaling anchored classes.
  out_cap <- whep::build_polycell_land_uses(
    data = .plu_fx_overfull(),
    overfull_method = "cap"
  )
  ax_urb <- out_cap$area_ha[
    out_cap$polycell_id == "A-X" & out_cap$land_use == "urban"
  ]
  expect_equal(ax_urb, 0.05 * 60)

  # Direct edge guards on spillover helpers.
  empty_alloc <- tibble::tibble(
    polycell_id = character(0L),
    year = integer(0L),
    land_use = character(0L),
    polity_code = character(0L),
    lon = numeric(0L),
    lat = numeric(0L),
    area_ha = numeric(0L),
    area_source = character(0L)
  )
  empty_ov <- tibble::tibble(
    polycell_id = "NONE",
    year = 2000L,
    excess_ha = 10
  )
  expect_equal(nrow(whep:::.plu_donor_excess(empty_alloc, empty_ov)), 0L)
  rec_empty_alloc <- whep:::.plu_receiver_capacity(
    empty_alloc,
    .plu_fx_support(),
    list(natural_split = .plu_fx_no_split()),
    2000L
  )
  expect_equal(rec_empty_alloc$free_nonforest, c(60, 40, 100))
  empty_don <- whep:::.plu_donor_excess(empty_alloc, empty_ov)
  res_zero_don <- whep:::.plu_spill_rings(
    empty_don,
    rec_empty_alloc,
    empty_alloc[, c("polycell_id", "year", "land_use")]
  )
  expect_equal(nrow(res_zero_don$received), 0L)
  expect_equal(nrow(res_zero_don$unplaced), 0L)
  expect_identical(
    whep:::.plu_apply_donor_excess(empty_alloc, empty_don),
    empty_alloc
  )
  expect_equal(
    whep:::.plu_reachable_idx(1L, c(0, 0), list(n_lu = 1L)),
    integer(0L)
  )
})

test_that("default reader wiring via mocked readers matches injected data", {
  testthat::local_mocked_bindings(
    read_polycell_support = function() .plu_fx_support(),
    read_luh2_landuse = function(resolution = "grid", years = NULL) {
      .plu_fx_pattern()
    },
    get_arable_permanent_land = function(years = NULL) .plu_fx_cropland(),
    build_grassland_land_extension = function(source = "faostat_pasture") {
      .plu_fx_grassland()
    },
    .plu_read_landuse_item = function(item_code, years) NULL,
    .luh2_read_states_source = function(years = NULL) NULL,
    .package = "whep"
  )

  from_readers <- whep::build_polycell_land_uses(years = 2000L)
  expect_identical(from_readers, .plu_run())
})

test_that("input validation aborts on invalid args, negative land, and missing columns", {
  expect_error(
    whep::build_polycell_land_uses(grassland_level_source = "invalid"),
    class = "rlang_error"
  )

  neg_sup <- .plu_fx_support()
  neg_sup$land_area_ha[1L] <- -10
  expect_error(
    .plu_run(polycell_support = neg_sup),
    "missing or negative"
  )

  expect_error(
    .plu_run(pattern = dplyr::select(.plu_fx_pattern(), -"fraction")),
    "fraction"
  )
  expect_error(
    .plu_run(
      cropland_level = dplyr::select(.plu_fx_cropland(), -"cropland_ha")
    ),
    "cropland_ha"
  )
  expect_error(
    .plu_run(grassland_level = dplyr::select(.plu_fx_grassland(), -"impact_u")),
    "impact_u"
  )
  expect_error(
    whep::build_polycell_land_uses(
      data = .plu_fx_data(
        cropland_level = dplyr::mutate(
          .plu_fx_cropland(),
          cropland_ha = c(200, 6)
        ),
        natural_split = tibble::tibble(lon = 0.25, lat = 0.25)
      ),
      overfull_method = "spillover"
    ),
    "nonforest_share"
  )
})

test_that("0-row and all-NA cropland_level stay pattern_only without crashing", {
  empty_crop <- .plu_fx_cropland()[0L, ]
  all_na_crop <- dplyr::mutate(.plu_fx_cropland(), cropland_ha = NA_real_)
  out_of_span_crop <- dplyr::mutate(.plu_fx_cropland(), year = 1999L)

  expect_type(
    whep:::.plu_cropland_level(empty_crop, NULL, years = 2000L)$level_source,
    "character"
  )

  for (crop_in in list(empty_crop, all_na_crop, out_of_span_crop)) {
    out <- whep::build_polycell_land_uses(
      years = 2000L,
      data = .plu_fx_data(cropland_level = crop_in)
    )
    crop_rows <- dplyr::filter(out, .data$land_use == "cropland")
    expect_true(nrow(crop_rows) > 0L)
    expect_true(all(crop_rows$area_source == "pattern_only"))
    expect_true(all(crop_rows$level_source == "luh2"))
    expect_true(all(crop_rows$allocation_status == "level_missing"))

    grass_tot <- out |>
      dplyr::filter(.data$land_use == "grassland") |>
      dplyr::summarise(total = sum(.data$area_ha), .by = "polity_code")
    expect_equal(
      grass_tot$total[match(
        c("AUS-1901-2025", "BWA-1966-2025"),
        grass_tot$polity_code
      )],
      c(13, 8)
    )

    expect_equal(.plu_polycell_totals(out), c(60, 40, 100))
  }
})

test_that("meadow_ha >= cropland_ha and zero cropland_ha conserve area without duplicates", {
  meadows_full <- tibble::tribble(
    ~polity_code,    ~year, ~meadow_ha,
    "AUS-1901-2025", 2000L, 100,
    "BWA-1966-2025", 2000L, 6
  )
  out_full <- .plu_run(temporary_meadows = meadows_full)

  # Exactly one row per (polycell_id, year, land_use).
  dup_keys <- out_full |>
    dplyr::count(.data$polycell_id, .data$year, .data$land_use) |>
    dplyr::filter(.data$n > 1L)
  expect_equal(nrow(dup_keys), 0L)

  crop_full <- dplyr::filter(out_full, .data$land_use == "cropland")
  expect_true(all(crop_full$area_source == "anchored"))
  expect_true(all(crop_full$level_source == "fao_cropland"))
  expect_true(all(crop_full$allocation_status == "ok"))

  crop_tot <- crop_full |>
    dplyr::summarise(total = sum(.data$area_ha), .by = "polity_code")
  expect_equal(
    crop_tot$total[match(
      c("AUS-1901-2025", "BWA-1966-2025"),
      crop_tot$polity_code
    )],
    c(76, 6),
    tolerance = 1e-10
  )
  expect_equal(
    crop_full$area_ha[crop_full$polycell_id == "A-X"],
    76 * (6 / 26),
    tolerance = 1e-10
  )
  expect_equal(.plu_polycell_totals(out_full), c(60, 40, 100))

  # Zero-fraction cropland pattern with meadow_ha >= cropland_ha still emits
  # one anchored cropland row without splitting into pattern_only + anchored.
  pat_zero_crop <- dplyr::mutate(
    .plu_fx_pattern(),
    fraction = dplyr::if_else(.data$land_use == "cropland", 0, .data$fraction)
  )
  out_zc <- .plu_run(
    pattern = pat_zero_crop,
    temporary_meadows = meadows_full
  )
  dup_zc <- out_zc |>
    dplyr::count(.data$polycell_id, .data$year, .data$land_use) |>
    dplyr::filter(.data$n > 1L)
  expect_equal(nrow(dup_zc), 0L)
  expect_equal(
    sum(out_zc$area_ha[
      out_zc$polity_code == "AUS-1901-2025" & out_zc$land_use == "cropland"
    ]),
    76,
    tolerance = 1e-10
  )
  expect_equal(.plu_polycell_totals(out_zc), c(60, 40, 100))

  # Explicit cropland_ha == 0 stays anchored at 0 regardless of temporary_meadows.
  crop_zero_bwa <- tibble::tribble(
    ~polity_code,    ~year, ~cropland_ha, ~source,
    "AUS-1901-2025", 2000L, 76,           "fao",
    "BWA-1966-2025", 2000L, 0,            "fao"
  )
  ref_null <- .plu_run(
    cropland_level = crop_zero_bwa,
    temporary_meadows = .plu_fx_no_meadows()
  )
  with_other_mead <- .plu_run(
    cropland_level = crop_zero_bwa,
    temporary_meadows = tibble::tribble(
      ~polity_code,    ~year, ~meadow_ha,
      "AUS-1901-2025", 2000L, 38
    )
  )
  with_bwa_mead <- .plu_run(
    cropland_level = crop_zero_bwa,
    temporary_meadows = tibble::tribble(
      ~polity_code,    ~year, ~meadow_ha,
      "BWA-1966-2025", 2000L, 10
    )
  )
  with_na_mead <- .plu_run(
    cropland_level = crop_zero_bwa,
    temporary_meadows = tibble::tribble(
      ~polity_code,    ~year, ~meadow_ha,
      "AUS-1901-2025", 2000L, NA_real_
    )
  )

  for (res in list(ref_null, with_other_mead, with_bwa_mead, with_na_mead)) {
    bwa_crop <- dplyr::filter(
      res,
      .data$polity_code == "BWA-1966-2025",
      .data$land_use == "cropland"
    )
    expect_equal(nrow(bwa_crop), 1L)
    expect_equal(bwa_crop$area_ha, 0)
    expect_equal(bwa_crop$area_source, "anchored")
    expect_equal(bwa_crop$level_source, "fao_cropland")
    expect_equal(bwa_crop$allocation_status, "ok")
  }
  expect_identical(with_na_mead, ref_null)
  expect_identical(with_bwa_mead, ref_null)
})

test_that("all-NA grassland impact_u stays level_missing instead of anchoring to zero", {
  grass_mixed <- tibble::tribble(
    ~polity_code,    ~year, ~impact_u,
    "AUS-1901-2025", 2000L, 5,
    "AUS-1901-2025", 2000L, NA_real_,
    "AUS-1901-2025", 2000L, 8,
    "BWA-1966-2025", 2000L, NA_real_,
    "BWA-1966-2025", 2000L, NA_real_
  )
  out_mixed <- .plu_run(grassland_level = grass_mixed)

  bwa_g <- dplyr::filter(
    out_mixed,
    .data$polity_code == "BWA-1966-2025",
    .data$land_use == "grassland"
  )
  expect_equal(bwa_g$area_ha, 0.10 * 40)
  expect_equal(bwa_g$area_source, "pattern_only")
  expect_equal(bwa_g$level_source, "luh2")
  expect_equal(bwa_g$allocation_status, "level_missing")

  aus_g <- dplyr::filter(
    out_mixed,
    .data$polity_code == "AUS-1901-2025",
    .data$land_use == "grassland"
  )
  expect_true(all(aus_g$area_source == "anchored"))
  expect_equal(sum(aus_g$area_ha), 13)
  expect_equal(.plu_polycell_totals(out_mixed), c(60, 40, 100))

  # All-NA grassland table leaves every polity level_missing.
  grass_all_na <- dplyr::mutate(.plu_fx_grassland(), impact_u = NA_real_)
  out_all_na <- .plu_run(grassland_level = grass_all_na)
  g_all <- dplyr::filter(out_all_na, .data$land_use == "grassland")
  expect_true(all(g_all$area_source == "pattern_only"))
  expect_true(all(g_all$allocation_status == "level_missing"))

  # Explicit zero alongside NA still anchors at zero.
  grass_zero_na <- tibble::tribble(
    ~polity_code,    ~year, ~impact_u,
    "AUS-1901-2025", 2000L, 13,
    "BWA-1966-2025", 2000L, 0,
    "BWA-1966-2025", 2000L, NA_real_
  )
  out_zero <- .plu_run(grassland_level = grass_zero_na)
  bwa_zero <- dplyr::filter(
    out_zero,
    .data$polity_code == "BWA-1966-2025",
    .data$land_use == "grassland"
  )
  expect_equal(bwa_zero$area_ha, 0)
  expect_equal(bwa_zero$area_source, "anchored")
  expect_equal(bwa_zero$allocation_status, "ok")
})
