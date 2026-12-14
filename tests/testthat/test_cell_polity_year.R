# The year-aware cell support (`build_cell_polity(year = )`, whep#1196).
#
# The fixture is a polycell support on made-up cells but with REAL polity
# codes, so the recorded mapping (inst/extdata/polity_cell_support_map.csv) and
# the shipped polity_area_crosswalk are exercised, not stand-ins for them. Every
# cell has an area of 100 ha, so a territory sum above 100 is an overlap.

.cpy_row <- function(lon, lat, polity, start, end, land, terr = land) {
  tibble::tibble(
    lon = lon,
    lat = lat,
    polity_code = polity,
    area_code = NA_integer_,
    start_year = as.integer(start),
    end_year = as.integer(end),
    cell_area_ha = 100,
    polity_area_ha = terr,
    land_area_ha = land
  )
}

.cpy_support <- function() {
  dplyr::bind_rows(
    # A: the USSR alone.
    .cpy_row(30.25, 55.25, "F228-1945-1991", 1945, 1991, 100),
    # B: the USSR and the Estonian SSR label the same land twice.
    .cpy_row(24.25, 57.25, "F228-1945-1991", 1945, 1991, 60),
    .cpy_row(24.25, 57.25, "EST-1945-1991", 1945, 1991, 60),
    # C: the Estonian SSR alone, then Estonia.
    .cpy_row(24.75, 57.25, "EST-1945-1991", 1945, 1991, 50),
    .cpy_row(24.75, 57.25, "EST-1991-2025", 1991, 2025, 50),
    # D: Belgium and Luxembourg share a cell without overlapping.
    .cpy_row(4.25, 50.75, "BEL-1831-2025", 1831, 2025, 70),
    .cpy_row(4.25, 50.75, "LUX-1839-2025", 1839, 2025, 30),
    # E: Germany over West Germany, the whole cell twice (90 ha of land).
    .cpy_row(10.25, 51.25, "DEU-1949-1990", 1949, 1990, 90, terr = 100),
    .cpy_row(10.25, 51.25, "F78-1949-1990", 1949, 1990, 90, terr = 100),
    # F: Russia, from 1991.
    .cpy_row(37.25, 55.75, "RUS-1991-2014", 1991, 2014, 100),
    # G: two claimants that both report.
    .cpy_row(78.25, 34.25, "IND-1949-2025", 1949, 2025, 80),
    .cpy_row(78.25, 34.25, "CHN-1950-2025", 1950, 2025, 80),
    # H: Spain and the Canary Islands (no area code), not overlapping.
    .cpy_row(-15.25, 28.25, "ESP-1800-2025", 1800, 2025, 60),
    .cpy_row(-15.25, 28.25, "ICN-1800-2025", 1800, 2025, 40),
    # I: the United States and a polity no row of the mapping keys.
    .cpy_row(-99.25, 31.25, "USA-1959-2025", 1959, 2025, 60),
    .cpy_row(-99.25, 31.25, "USA-TX-1845-2025", 1845, 2025, 40),
    # North and South Vietnam, then Viet Nam.
    .cpy_row(105.75, 21.25, "DRV-1954-1975", 1954, 1975, 100),
    .cpy_row(106.75, 10.75, "RVN-1954-1975", 1954, 1975, 100),
    .cpy_row(105.75, 21.25, "VNM-1975-2025", 1975, 2025, 100),
    .cpy_row(106.75, 10.75, "VNM-1975-2025", 1975, 2025, 100),
    # Yemen: the Kingdom and Aden, then unified Yemen (1990-2000) on both cells.
    .cpy_row(44.25, 15.25, "MKY-1918-1962", 1918, 1962, 100),
    .cpy_row(45.25, 13.25, "ADE-1839-1967", 1839, 1967, 100),
    .cpy_row(44.25, 15.25, "YEM-1990-2000", 1990, 2000, 100),
    .cpy_row(45.25, 13.25, "YEM-1990-2000", 1990, 2000, 100),
    # A border cell of unified Yemen whose polycell the support splits at 1993,
    # shared with Saudi Arabia.
    .cpy_row(46.25, 16.25, "YEM-1990-2000", 1990, 1993, 60),
    .cpy_row(46.25, 16.25, "YEM-1990-2000", 1993, 2000, 60),
    .cpy_row(46.25, 16.25, "SAU-1924-2000", 1924, 2000, 40)
  )
}

.cpy_reporting <- function() {
  c(228L, 15L, 79L, 185L, 237L, 249L, 100L, 41L, 203L, 255L, 256L, 63L, 194L)
}

.cpy_build <- function(year, reporting = .cpy_reporting(), key = "grid") {
  suppressMessages(
    whep:::.cell_polity_year_support(.cpy_support(), year, reporting, key)
  )
}

.cpy_cell <- function(out, lon, lat) {
  dplyr::filter(out, .data$lon == !!lon, .data$lat == !!lat)
}

testthat::test_that("every mapping row names a real polity and a live code", {
  map <- whep:::.cell_polity_support_map()
  testthat::expect_true(all(map$polity_code %in% whep::polities$polity_code))
  testthat::expect_true(all(
    map$target_polity_code %in% whep::polities$polity_code
  ))
  testthat::expect_true(all(map$rule %in% whep:::.cpy_rules()))
  testthat::expect_true(all(map$start_year < map$end_year))
  testthat::expect_false(anyDuplicated(map$polity_code) > 0)

  xw <- tibble::as_tibble(whep::polity_area_crosswalk)
  matched <- vapply(
    seq_len(nrow(map)),
    function(i) {
      rows <- dplyr::filter(
        xw,
        .data$polity_code == map$target_polity_code[[i]]
      )
      any(
        rows$area_code == map$area_code[[i]] |
          rows$polity_area_code == map$area_code[[i]],
        na.rm = TRUE
      )
    },
    logical(1)
  )
  testthat::expect_true(all(matched))
})

testthat::test_that("Viet Nam and Yemen are placed without a gap", {
  # whep#1317: 237 and 249 report as aggregates (F237-1954-1975,
  # F249-1918-1990) that hold no cell, so the recorded rows are all that
  # places them until the modern polity starts. The windows must tile the
  # span from the aggregate's start to the modern polity's start; a window
  # opening at 1961 left 1954-1960 and 1918-1960 with no cell at all.
  map <- whep:::.cell_polity_support_map()
  starts <- stats::setNames(
    as.integer(whep::polities$start_year),
    whep::polities$polity_code
  )
  span <- function(code) unname(starts[[code]])
  windows <- function(area) {
    map |>
      dplyr::filter(.data$area_code == area) |>
      dplyr::distinct(.data$start_year, .data$end_year) |>
      dplyr::arrange(.data$start_year)
  }
  for (case in list(
    list(area = 237L, from = "F237-1954-1975", to = "VNM-1975-2025"),
    list(area = 249L, from = "F249-1918-1990", to = "YEM-1990-2000")
  )) {
    w <- windows(case$area)
    testthat::expect_identical(w$start_year[[1]], span(case$from))
    testthat::expect_identical(utils::tail(w$end_year, 1), span(case$to))
    testthat::expect_identical(w$start_year[-1], w$end_year[-nrow(w)])
  }
})

testthat::test_that("a union's cells carry the union in its years", {
  out <- .cpy_build(1970L)
  testthat::expect_equal(.cpy_cell(out, 30.25, 55.25)$area_code, 228L)
  # The Estonian SSR folds into the USSR where it is alone ...
  cell_c <- .cpy_cell(out, 24.75, 57.25)
  testthat::expect_equal(cell_c$area_code, 228L)
  testthat::expect_equal(cell_c$polity_rule, "contained_fold")
  testthat::expect_equal(cell_c$polity_frac, 1)
  # ... and is removed where it duplicates the USSR, which keeps the cell.
  cell_b <- .cpy_cell(out, 24.25, 57.25)
  testthat::expect_equal(cell_b$area_code, 228L)
  testthat::expect_equal(cell_b$polity_frac, 1)
  removed <- attr(out, "deduplicated")
  testthat::expect_equal(
    removed$removed_reason[removed$polity_code == "EST-1945-1991"],
    "duplicates_container"
  )
})

testthat::test_that("successors carry their own codes once they report", {
  out <- .cpy_build(1995L)
  testthat::expect_equal(.cpy_cell(out, 37.25, 55.75)$area_code, 185L)
  testthat::expect_equal(.cpy_cell(out, 24.75, 57.25)$area_code, 63L)
  testthat::expect_equal(nrow(.cpy_cell(out, 30.25, 55.25)), 0L)
})

testthat::test_that("the USSR's successors fold into it in 1991", {
  out <- .cpy_build(1991L)
  testthat::expect_equal(.cpy_cell(out, 37.25, 55.75)$area_code, 228L)
  testthat::expect_equal(.cpy_cell(out, 24.75, 57.25)$area_code, 228L)
})

testthat::test_that("an aggregate takes the union of its members' cells", {
  in_union <- .cpy_build(1990L)
  cell_d <- .cpy_cell(in_union, 4.25, 50.75)
  testthat::expect_equal(cell_d$area_code, 15L)
  testthat::expect_equal(cell_d$polity_frac, 1)
  testthat::expect_equal(cell_d$polity_rule, "aggregate_member")

  after <- .cpy_build(2005L)
  cell_d <- .cpy_cell(after, 4.25, 50.75)
  testthat::expect_equal(sort(cell_d$area_code), c(255L, 256L))
  testthat::expect_equal(
    cell_d$polity_frac[cell_d$area_code == 255L],
    0.7
  )

  vietnam <- .cpy_build(1970L) |> dplyr::filter(.data$area_code == 237L)
  testthat::expect_equal(nrow(vietnam), 2L)
  testthat::expect_equal(unique(vietnam$polity_rule), "aggregate_member")
})

testthat::test_that("Yemen is its predecessors in 1961 and modern Yemen after", {
  in_1961 <- .cpy_build(1961L) |> dplyr::filter(.data$area_code == 249L)
  testthat::expect_equal(nrow(in_1961), 2L)
  testthat::expect_equal(unique(in_1961$polity_rule), "aggregate_member")

  for (yr in c(1962L, 1970L)) {
    later <- .cpy_build(yr) |>
      dplyr::filter(.data$area_code == 249L) |>
      dplyr::arrange(.data$lon)
    testthat::expect_equal(nrow(later), 3L)
    testthat::expect_equal(unique(later$polity_rule), "constant_territory")
    # The split polycell is taken once: 60 of the cell's 100 ha, not 120.
    testthat::expect_equal(later$polity_frac, c(1, 1, 0.6))
  }
  # In 1962 Aden (no area code) overlaps the modern cells and is removed.
  removed <- attr(.cpy_build(1962L), "deduplicated")
  testthat::expect_equal(
    removed$removed_reason[removed$polity_code == "ADE-1839-1967"],
    "no_area_code"
  )
})

testthat::test_that("an overlapping cell drops a polity with no area code", {
  out <- .cpy_build(1970L)
  cell_e <- .cpy_cell(out, 10.25, 51.25)
  testthat::expect_equal(cell_e$area_code, 79L)
  testthat::expect_equal(cell_e$polity_frac, 1)
  removed <- attr(out, "deduplicated")
  testthat::expect_equal(
    removed$removed_reason[removed$polity_code == "F78-1949-1990"],
    "no_area_code"
  )
})

testthat::test_that("an overlap removes no more of a claim than it proves", {
  # Kosovo's border cell at 2015 (whep#1405), scaled to a 100 ha cell: the
  # four claims sum to 100.3 ha, so 0.3 ha is counted twice. Kosovo folds into
  # Serbia (its contained_fold row, whep#1008), so only that 0.3 ha of its
  # claim leaves and the rest is Serbia's. Removing the whole claim would hand
  # Kosovo's land to all three neighbours.
  support <- dplyr::bind_rows(
    .cpy_row(20.25, 42.75, "ALB-1913-2025", 1913, 2025, 3),
    .cpy_row(20.25, 42.75, "MNE-2006-2025", 2006, 2025, 33.5),
    .cpy_row(20.25, 42.75, "SRB-2008-2025", 2008, 2025, 12.2),
    .cpy_row(20.25, 42.75, "KOS-2008-2025", 2008, 2025, 51.6)
  )
  out <- suppressMessages(
    whep:::.cell_polity_year_support(support, 2015L, c(3L, 272L, 273L), "grid")
  ) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_equal(out$area_code, c(3L, 272L, 273L))
  testthat::expect_equal(out$polity_frac, c(3, 12.2 + 51.3, 33.5) / 100)
  removed <- attr(out, "deduplicated")
  testthat::expect_equal(removed$polity_code, "KOS-2008-2025")
  testthat::expect_equal(removed$removed_reason, "duplicates_container")
  testthat::expect_equal(removed$land_area_ha, 0.3)
})

testthat::test_that("a layer copying a claim leaves in full on the coast", {
  # A coastal cell: Germany and West Germany each hold the same 60 ha, and
  # the sea is nobody's. The cell's area proves only 20 ha twice, but the
  # layer's claim equals Germany's, so it is a copy and leaves whole.
  coast <- dplyr::bind_rows(
    .cpy_row(8.25, 54.25, "DEU-1949-1990", 1949, 1990, 55, terr = 60),
    .cpy_row(8.25, 54.25, "F78-1949-1990", 1949, 1990, 55, terr = 60)
  )
  out <- suppressMessages(
    whep:::.cell_polity_year_support(coast, 1970L, 79L, "grid")
  )
  testthat::expect_equal(out$area_code, 79L)
  testthat::expect_equal(out$polity_frac, 1)
  testthat::expect_equal(attr(out, "deduplicated")$land_area_ha, 55)
  # A layer over Germany and Denmark together is a copy of both claims.
  both <- dplyr::bind_rows(
    .cpy_row(8.25, 54.25, "DEU-1949-1990", 1949, 1990, 55, terr = 60),
    .cpy_row(8.25, 54.25, "DNK-1920-2025", 1920, 2025, 10, terr = 15),
    .cpy_row(8.25, 54.25, "F78-1949-1990", 1949, 1990, 65, terr = 75)
  )
  out <- suppressMessages(
    whep:::.cell_polity_year_support(both, 1970L, c(54L, 79L), "grid")
  ) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_equal(out$polity_frac, c(10, 55) / 65)
})

testthat::test_that("a partial overlap keeps the claimant's own land", {
  # India claims 80 ha and China 70 ha of a 100 ha cell: 50 ha is contested
  # and 20 ha is China's alone. China without data loses the 50 ha counted
  # twice, not its own 20 ha, which stays out of India's share.
  support <- dplyr::bind_rows(
    .cpy_row(78.25, 34.25, "IND-1949-2025", 1949, 2025, 80),
    .cpy_row(78.25, 34.25, "CHN-1950-2025", 1950, 2025, 70)
  )
  out <- suppressMessages(
    whep:::.cell_polity_year_support(support, 1970L, 100L, "grid")
  ) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_equal(out$area_code, c(41L, 100L))
  testthat::expect_equal(out$polity_frac, c(0.2, 0.8))
  removed <- attr(out, "deduplicated")
  testthat::expect_equal(removed$land_area_ha, 50)
  testthat::expect_equal(removed$removed_reason, "no_national_data")
})

testthat::test_that("an equal claim without national data is a copy", {
  out <- .cpy_build(1970L, reporting = setdiff(.cpy_reporting(), 41L))
  cell_g <- .cpy_cell(out, 78.25, 34.25)
  testthat::expect_equal(cell_g$area_code, 100L)
  testthat::expect_equal(cell_g$polity_frac, 1)
})

testthat::test_that("two reporting claimants keep their halves and are listed", {
  out <- .cpy_build(1970L)
  cell_g <- .cpy_cell(out, 78.25, 34.25)
  testthat::expect_equal(sort(cell_g$area_code), c(41L, 100L))
  testthat::expect_equal(cell_g$polity_frac, c(0.5, 0.5))
  kept <- attr(out, "overlap_kept")
  testthat::expect_setequal(kept$area_code, c(41L, 100L))
})

testthat::test_that("an unkeyed polity keeps its land in a clean cell", {
  cell_i <- .cpy_cell(.cpy_build(1970L), -99.25, 31.25)
  testthat::expect_equal(cell_i$area_code, 231L)
  testthat::expect_equal(cell_i$polity_frac, 0.6)
})

testthat::test_that("the Canary Islands fold into Spain, which reports them", {
  # whep#1008: the islands have no reporting code at any vintage, and Spain's
  # FAOSTAT territory includes them, so the recorded row hands Spain the cell.
  cell_h <- .cpy_cell(.cpy_build(1970L), -15.25, 28.25)
  testthat::expect_equal(cell_h$area_code, 203L)
  testthat::expect_equal(cell_h$polity_frac, 1)
  testthat::expect_equal(cell_h$polity_rule, "contained_fold+reporting")
})

testthat::test_that("shares never exceed the cell and equal cell_area_frac", {
  testthat::skip_if_not_installed("pointblank")
  for (yr in c(1961L, 1970L, 1990L, 1991L, 2005L)) {
    out <- .cpy_build(yr)
    per_cell <- dplyr::summarise(
      out,
      total = sum(.data$polity_frac),
      .by = c("lon", "lat")
    )
    testthat::expect_true(all(per_cell$total <= 1 + 1e-12))
    testthat::expect_equal(out$polity_frac, out$cell_area_frac)
    pointblank::expect_col_vals_not_null(out, "area_code")
  }
})

testthat::test_that("the union's fertiliser lands on its cells, conserved", {
  crop_patterns <- .cpy_support() |>
    dplyr::distinct(.data$lon, .data$lat) |>
    dplyr::mutate(item_prod_code = 15L, harvest_fraction = 1)
  cropland <- function(yr) {
    dplyr::distinct(.cpy_support(), .data$lon, .data$lat) |>
      dplyr::mutate(
        year = yr,
        luh2_type = "c3ann",
        type_ha = 10,
        type_irrig_ha = 0
      )
  }
  spread <- function(yr, code) {
    whep::spatialize_country_n_to_crops(
      country_totals = tibble::tibble(year = yr, area_code = code, n_t = 1000),
      crop_shares = tibble::tibble(
        year = yr,
        area_code = code,
        item_cbs_code = 2511L,
        area_share = 1
      ),
      cell_polity = .cpy_build(yr),
      resolution = "grid",
      data = list(
        crop_allocation = .ca_static_allocation(
          .cpy_build(yr),
          crop_patterns,
          cropland(yr)
        )
      )
    )
  }
  union <- spread(1970L, 228L)
  testthat::expect_equal(sum(union$n_t), 1000)
  testthat::expect_setequal(union$lon, c(30.25, 24.25, 24.75))

  successor <- spread(1995L, 185L)
  testthat::expect_equal(sum(successor$n_t), 1000)
  testthat::expect_equal(unique(successor$lon), 37.25)

  # The removal record: 228 has a cell in 1970, and would have none on the
  # year-invariant crosswalk, whose Russia is 185.
  fert <- tibble::tibble(
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Year = 1970L,
    `Area Code` = 228L,
    Value = 1000
  )
  supported <- dplyr::distinct(.cpy_build(1970L), year = 1970L, .data$area_code)
  testthat::expect_equal(
    nrow(whep:::.n_uncelled_fertilizer(fert, supported)),
    0L
  )
  invariant <- tibble::tibble(year = 1970L, area_code = 185L)
  removed <- whep:::.n_uncelled_fertilizer(fert, invariant)
  testthat::expect_equal(removed$area_code, 228L)
  testthat::expect_equal(removed$synthetic_n_t, 1000)
})

testthat::test_that("build_cell_polity reads the polycell support with year", {
  testthat::skip_if_not_installed("pointblank")
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) .cpy_support(),
    whep_read_file = function(...) {
      testthat::fail("the year-aware path must not read the crosswalk pin")
    },
    .package = "whep"
  )
  out <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 1970L,
    reporting_areas = .cpy_reporting()
  ))
  testthat::expect_true(228L %in% out$area_code)
  pointblank::expect_col_vals_in_set(out, "method_cell_polity", "year_aware")
  pointblank::expect_col_exists(out, c("grid_area_code", "cell_area_frac"))
})

testthat::test_that("the year-aware path refuses missing or malformed input", {
  testthat::expect_error(
    whep::build_cell_polity(year = 1970L),
    class = "whep_cell_polity_reporting_areas"
  )
  testthat::expect_error(
    whep::build_cell_polity(year = c(1970L, 1971L), reporting_areas = 1L),
    class = "whep_cell_polity_year"
  )
  testthat::expect_error(
    whep::build_cell_polity(
      polity_fraction_path = "x.parquet",
      year = 1970L,
      reporting_areas = 1L
    ),
    "year-invariant"
  )
})

testthat::test_that("without year the crosswalk path is unchanged", {
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = "")
  payload <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~polity_frac,
    0.25, 50.25,       114L,          1.0
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) payload,
    read_polycell_support = function(...) {
      testthat::fail("the year-invariant path must not read the polycell pin")
    },
    .package = "whep"
  )
  out <- whep::build_cell_polity()
  testthat::expect_equal(
    out,
    dplyr::mutate(payload, cell_area_ha = whep:::.cell_area_ha_lat(.data$lat))
  )
})

testthat::test_that("a malformed mapping row is refused", {
  bad <- tibble::tibble(
    polity_code = "X",
    target_polity_code = "Y",
    area_code = 1L,
    start_year = 1990L,
    end_year = 1990L,
    rule = "guess"
  )
  testthat::expect_error(whep:::.cpy_check_map(bad), "invalid row")
  bad_target <- tibble::tibble(
    polity_code = "X",
    target_polity_code = "",
    area_code = 1L,
    start_year = 1990L,
    end_year = 1995L,
    rule = "contained_fold"
  )
  testthat::expect_error(whep:::.cpy_check_map(bad_target), "invalid row")
})

testthat::test_that("polity-native support resolves all three rules without area_code", {
  testthat::local_mocked_bindings(
    .polity_reporting_area_code = function(...) {
      cli::cli_abort("area_code lookup must not run in polity-native mode")
    },
    .package = "whep"
  )
  support <- dplyr::select(.cpy_support(), -"area_code")
  reporting_1970 <- c(
    "F228-1945-1991",
    "BLX-1850-1999",
    "DEU-1949-1990",
    "F237-1954-1975",
    "F249-1918-1990",
    "IND-1949-2025",
    "CHN-1950-2025",
    "ESP-1800-2025",
    "USA-1959-2025",
    "SAU-1924-2000"
  )
  out_1970 <- suppressMessages(
    whep:::.cell_polity_support_polity(support, 1970L, reporting_1970)
  )
  testthat::expect_false("area_code" %in% names(out_1970))
  testthat::expect_identical(unique(out_1970$year), 1970L)
  # aggregate_member: Belgium + Luxembourg -> BLX-1850-1999, DRV + RVN -> F237
  cell_d <- .cpy_cell(out_1970, 4.25, 50.75)
  testthat::expect_identical(cell_d$polity_code, "BLX-1850-1999")
  testthat::expect_equal(cell_d$polity_frac, 1)
  testthat::expect_identical(cell_d$polity_rule, "aggregate_member")
  vnm <- dplyr::filter(out_1970, .data$polity_code == "F237-1954-1975")
  testthat::expect_equal(nrow(vnm), 2L)
  # contained_fold: EST-1945-1991 -> F228-1945-1991, ICN -> ESP-1800-2025
  cell_c <- .cpy_cell(out_1970, 24.75, 57.25)
  testthat::expect_identical(cell_c$polity_code, "F228-1945-1991")
  testthat::expect_identical(cell_c$polity_rule, "contained_fold")
  cell_b <- .cpy_cell(out_1970, 24.25, 57.25)
  testthat::expect_identical(cell_b$polity_code, "F228-1945-1991")
  testthat::expect_equal(cell_b$polity_frac, 1)
  cell_h <- .cpy_cell(out_1970, -15.25, 28.25)
  testthat::expect_identical(cell_h$polity_code, "ESP-1800-2025")
  testthat::expect_equal(cell_h$polity_frac, 1)
  # constant_territory: Yemen in 1970 uses YEM-1990-2000 -> F249-1918-1990
  yem <- dplyr::filter(out_1970, .data$polity_code == "F249-1918-1990") |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(nrow(yem), 3L)
  testthat::expect_equal(yem$polity_frac, c(1, 1, 0.6))
  testthat::expect_identical(unique(yem$polity_rule), "constant_territory")
  # Overlap without national data drops F78-1949-1990, keeps DEU-1949-1990
  cell_e <- .cpy_cell(out_1970, 10.25, 51.25)
  testthat::expect_identical(cell_e$polity_code, "DEU-1949-1990")
  testthat::expect_equal(cell_e$polity_frac, 1)
  # Invariant: cell shares never exceed 1 and match cell_area_frac
  per_cell <- dplyr::summarise(
    out_1970,
    total = sum(.data$polity_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_true(all(per_cell$total <= 1 + 1e-12))
  testthat::expect_equal(out_1970$polity_frac, out_1970$cell_area_frac)

  # Direct recorded polity lookup
  testthat::expect_identical(
    whep:::.cpy_recorded_polity(
      c("BEL-1831-2025", "ICN-1800-2025", "YEM-1990-2000", "USA-1959-2025"),
      c(1970L, 2015L, 1970L, 1970L),
      c(1971L, 2016L, 1971L, 1971L)
    ),
    c("BLX-1850-1999", "ESP-1800-2025", "F249-1918-1990", NA_character_)
  )

  # Failure branches
  testthat::expect_error(
    whep:::.cell_polity_support_polity(support, c(1970L, 1971L)),
    class = "whep_cell_polity_year"
  )
  testthat::expect_error(
    whep:::.cell_polity_support_polity(support, 1970L, character()),
    class = "whep_cell_polity_reporting_polities"
  )
})

testthat::test_that("build_cell_polity accepts character polity codes without area_code", {
  support <- dplyr::select(.cpy_support(), -"area_code")
  reporting_1970 <- c(
    "F228-1945-1991",
    "BLX-1850-1999",
    "DEU-1949-1990",
    "F237-1954-1975",
    "F249-1918-1990",
    "IND-1949-2025",
    "CHN-1950-2025",
    "ESP-1800-2025",
    "USA-1959-2025",
    "SAU-1924-2000"
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) support,
    .polity_reporting_area_code = function(...) {
      cli::cli_abort("area_code lookup must not run in polity-native mode")
    },
    .package = "whep"
  )
  out <- suppressMessages(whep::build_cell_polity(
    year = 1970L,
    reporting_areas = reporting_1970
  ))
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_identical(unique(out$year), 1970L)
  testthat::expect_equal(
    out,
    suppressMessages(whep:::.cell_polity_year_support(
      support,
      1970L,
      reporting_1970
    ))
  )
})

testthat::test_that("polity-native support matches legacy area_code shares identically", {
  support_no_area <- dplyr::select(.cpy_support(), -"area_code")
  reporting_polities_1970 <- c(
    "F228-1945-1991",
    "BLX-1850-1999",
    "DEU-1949-1990",
    "F237-1954-1975",
    "F249-1918-1990",
    "IND-1949-2025",
    "CHN-1950-2025",
    "ESP-1800-2025",
    "USA-1959-2025",
    "SAU-1924-2000"
  )
  native <- suppressMessages(whep:::.cell_polity_support_polity(
    support_no_area,
    1970L,
    reporting_polities_1970
  ))
  # Legacy path also works on polycell_support with no area_code column.
  legacy <- suppressMessages(whep:::.cell_polity_year_support(
    support_no_area,
    1970L,
    c(.cpy_reporting(), 231L),
    "grid"
  ))
  native_keyed <- native |>
    dplyr::mutate(
      area_code = whep:::.polity_reporting_area_code(.data$polity_code)
    ) |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::arrange(.data$lon, .data$lat, .data$area_code)
  legacy_sorted <- dplyr::arrange(legacy, .data$lon, .data$lat, .data$area_code)
  testthat::expect_equal(
    native_keyed[, c("lon", "lat", "area_code", "polity_rule")],
    legacy_sorted[, c("lon", "lat", "area_code", "polity_rule")],
    ignore_attr = TRUE
  )
  testthat::expect_equal(
    native_keyed$polity_frac,
    legacy_sorted$polity_frac,
    tolerance = 0
  )
  testthat::expect_equal(
    native_keyed$cell_area_ha,
    legacy_sorted$cell_area_ha,
    tolerance = 0
  )

  # Pure polity-only support map (no area_code column) passes validation.
  polity_map <- dplyr::select(whep:::.cell_polity_support_map(), -"area_code")
  testthat::expect_false("area_code" %in% names(polity_map))
  testthat::expect_identical(whep:::.cpy_check_map(polity_map), polity_map)
})

testthat::test_that(".cell_polity_support_polity enforces active-set and containment guard", {
  # Coastal cell where DEU + F78 sum to 60 <= 100 (below cell_area_ha) plus
  # interior cell where DEU + F78 sum to 180 > 100.
  sup <- dplyr::bind_rows(
    .cpy_row(10.25, 51.25, "DEU-1949-1990", 1949, 1990, 90, terr = 100),
    .cpy_row(10.25, 51.25, "F78-1949-1990", 1949, 1990, 90, terr = 100),
    .cpy_row(8.25, 54.25, "DEU-1949-1990", 1949, 1990, 30, terr = 30),
    .cpy_row(8.25, 54.25, "F78-1949-1990", 1949, 1990, 30, terr = 30)
  ) |>
    dplyr::select(-"area_code")

  out <- suppressMessages(whep:::.cell_polity_support_polity(
    sup,
    1970L,
    active_polities = "DEU-1949-1990"
  ))
  testthat::expect_identical(unique(out$polity_code), "DEU-1949-1990")
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_equal(out$cell_area_frac, c(1, 1))

  # Containment conflicts abort loudly on both reporting_polities and
  # active_polities (1-hop and 2-hop transitive).
  testthat::expect_error(
    whep:::.cell_polity_support_polity(
      sup,
      1970L,
      reporting_polities = c("FRA-1919-2025", "FRA-67-1919-2025")
    ),
    class = "whep_error_containment_overlap"
  )
  testthat::expect_error(
    whep:::.cell_polity_support_polity(
      sup,
      2000L,
      active_polities = c("CHL-1902-2025", "CHL-BI-1976-2025")
    ),
    class = "whep_error_containment_overlap"
  )
})
