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
  suppressWarnings(
    suppressMessages(
      whep:::.cell_polity_year_support(.cpy_support(), year, reporting, key)
    ),
    classes = "whep_cell_polity_unplaced"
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

# --- Overlap-layer resolution and unplaced-area warning (whep#1816) ----------

.cpy_role_row <- function(
  lon,
  lat,
  polity,
  start,
  end,
  land,
  role = "partition",
  terr = land
) {
  .cpy_row(lon, lat, polity, start, end, land, terr = terr) |>
    dplyr::mutate(support_role = role)
}

.cpy_overlap_fixture <- function() {
  dplyr::bind_rows(
    # Morocco (overlap MAR-XESH + partition container MAR-1979/MAR-1975) + ESH
    # Interior Morocco cell
    .cpy_role_row(-5.25, 33.75, "MAR-1979-2025", 1979, 2025, 100),
    .cpy_role_row(
      -5.25,
      33.75,
      "MAR-XESH-1975-2025",
      1975,
      2025,
      100,
      "overlap"
    ),
    .cpy_role_row(-5.25, 33.75, "MAR-1975-1979", 1975, 1979, 100),
    # Border cell shared by Morocco proper (60) and Western Sahara (40)
    .cpy_role_row(-11.25, 27.75, "MAR-1979-2025", 1979, 2025, 100),
    .cpy_role_row(-11.25, 27.75, "MAR-1975-1979", 1975, 1979, 100),
    .cpy_role_row(
      -11.25,
      27.75,
      "MAR-XESH-1975-2025",
      1975,
      2025,
      60,
      "overlap"
    ),
    .cpy_role_row(-11.25, 27.75, "ESH-1975-2025", 1975, 2025, 40),
    # Interior Western Sahara cell (only ESH + container MAR-1979)
    .cpy_role_row(-13.25, 24.25, "MAR-1979-2025", 1979, 2025, 80),
    .cpy_role_row(-13.25, 24.25, "ESH-1975-2025", 1975, 2025, 80),
    # Indonesia (overlap IDN-XTL) + Timor-Leste (TLS) under IDN-1976-2002
    .cpy_role_row(110.25, -7.25, "IDN-1976-2002", 1976, 2002, 100),
    .cpy_role_row(
      110.25,
      -7.25,
      "IDN-XTL-1976-2002",
      1976,
      2002,
      100,
      "overlap"
    ),
    .cpy_role_row(125.25, -8.75, "IDN-1976-2002", 1976, 2002, 100),
    .cpy_role_row(
      125.25,
      -8.75,
      "IDN-XTL-1976-2002",
      1976,
      2002,
      40,
      "overlap"
    ),
    .cpy_role_row(125.25, -8.75, "TLS-1800-2025", 1800, 2025, 60),
    # Israel (overlap ISR-RA) + Palestine (PSE) under ISR-1967-1979 / ISR-1979-2025
    .cpy_role_row(34.75, 31.75, "ISR-1967-1979", 1967, 1979, 100),
    .cpy_role_row(34.75, 31.75, "ISR-1979-2025", 1979, 2025, 100),
    .cpy_role_row(34.75, 31.75, "ISR-RA-1967-2025", 1967, 2025, 70, "overlap"),
    .cpy_role_row(34.75, 31.75, "PSE-1948-2025", 1948, 2025, 30),
    # West Pakistan (overlap PAK-WP) + Bangladesh (BGD) under PAK-1949-1971
    .cpy_role_row(70.25, 30.25, "PAK-1949-1971", 1949, 1971, 100),
    .cpy_role_row(70.25, 30.25, "PAK-WP-1949-1971", 1949, 1971, 100, "overlap"),
    .cpy_role_row(90.25, 23.75, "PAK-1949-1971", 1949, 1971, 100),
    .cpy_role_row(90.25, 23.75, "BGD-1947-1971", 1947, 1971, 100),
    # Cyprus: CYP-RA (overlap, from 1975) inside CYP-1879-2025 (partition)
    .cpy_role_row(33.25, 34.75, "CYP-1879-2025", 1879, 2025, 80),
    .cpy_role_row(33.25, 34.75, "CYP-RA-1975-2025", 1975, 2025, 60, "overlap"),
    .cpy_role_row(33.75, 35.25, "CYP-1879-2025", 1879, 2025, 50),
    # Rwanda + Burundi (overlap) under Ruanda-Urundi (RWB-1922-1962, partition)
    .cpy_role_row(29.75, -2.25, "RWB-1922-1962", 1922, 1962, 100),
    .cpy_role_row(29.75, -2.25, "RWA-1922-1962", 1922, 1962, 55, "overlap"),
    .cpy_role_row(29.75, -2.25, "BDI-1922-1962", 1922, 1962, 45, "overlap"),
    # Tanzania aggregate (overlap F215) containing TZA-1961-1964 + ZNZ-1890-1963
    .cpy_role_row(35.25, -6.25, "TZA-1961-1964", 1961, 1964, 100),
    .cpy_role_row(35.25, -6.25, "F215-1961-1964", 1961, 1964, 100, "overlap"),
    .cpy_role_row(39.25, -6.25, "ZNZ-1890-1963", 1890, 1963, 40),
    .cpy_role_row(39.25, -6.25, "F215-1961-1964", 1961, 1964, 40, "overlap"),
    # Malaysia (131, partition) + Singapore (200, overlap) in 1963
    .cpy_role_row(102.25, 3.25, "MYS-1963-1965", 1963, 1965, 100),
    .cpy_role_row(103.75, 1.25, "MYS-1963-1965", 1963, 1965, 60),
    .cpy_role_row(103.75, 1.25, "SGP-1963-1965", 1963, 1965, 30, "overlap"),
    # Unrequested overlap polity that must never leak into output
    .cpy_role_row(135.25, -25.25, "AUS-1901-2025", 1901, 2025, 100),
    .cpy_role_row(
      135.25,
      -25.25,
      "AUS-XVIC-1901-2025",
      1901,
      2025,
      90,
      "overlap"
    )
  )
}

testthat::test_that("build_cell_polity resolves MAR-XESH + ESH without double-claiming (#1816)", {
  sup <- .cpy_overlap_fixture()
  seen_role <- NULL
  testthat::local_mocked_bindings(
    read_polycell_support = function(..., role = "partition") {
      seen_role <<- role
      if (identical(role, "all")) {
        sup
      } else {
        dplyr::filter(sup, .data$support_role != "overlap")
      }
    },
    .package = "whep"
  )

  # Numeric polity_area mode (2020): Morocco (143) + Western Sahara (205)
  out_num <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 2020L,
    reporting_areas = c(143L, 205L)
  ))
  testthat::expect_identical(seen_role, "all")
  testthat::expect_true(all(c(143L, 205L) %in% out_num$area_code))
  # Interior Morocco cell -> 143 only, frac = 1
  mar_in <- .cpy_cell(out_num, -5.25, 33.75)
  testthat::expect_identical(mar_in$area_code, 143L)
  testthat::expect_equal(mar_in$cell_area_frac, 1)
  # Border cell -> MAR-XESH (0.6) and ESH (0.4), zero MAR-1979 dilution
  border <- .cpy_cell(out_num, -11.25, 27.75) |> dplyr::arrange(.data$area_code)
  testthat::expect_identical(border$area_code, c(143L, 205L))
  testthat::expect_equal(border$cell_area_frac, c(0.6, 0.4))
  testthat::expect_equal(sum(border$cell_area_frac), 1)
  # Interior Western Sahara cell -> ESH (205) only, zero Morocco double-claim
  esh_in <- .cpy_cell(out_num, -13.25, 24.25)
  testthat::expect_identical(esh_in$area_code, 205L)
  testthat::expect_equal(esh_in$cell_area_frac, 1)

  # Polity-native mode (2020): all active 2020 reporting polities in fixture
  # pass .assert_no_containment_overlap() across the entire output table.
  reporting_2020 <- c(
    "MAR-XESH-1975-2025",
    "ESH-1975-2025",
    "ISR-RA-1967-2025",
    "PSE-1948-2025",
    "CYP-RA-1975-2025",
    "AUS-1901-2025"
  )
  out_pol <- suppressMessages(whep::build_cell_polity(
    year = 2020L,
    reporting_areas = reporting_2020
  ))
  testthat::expect_true(all(reporting_2020 %in% out_pol$polity_code))
  testthat::expect_false(any(
    c(
      "MAR-1979-2025",
      "ISR-1979-2025",
      "CYP-1879-2025",
      "AUS-XVIC-1901-2025"
    ) %in%
      out_pol$polity_code
  ))
  testthat::expect_no_error(
    whep:::.assert_no_containment_overlap(
      unique(out_pol$polity_code),
      year = 2020L
    )
  )
  per_cell <- dplyr::summarise(
    out_pol,
    total = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_true(all(per_cell$total <= 1 + 1e-12))
  border_pol <- .cpy_cell(out_pol, -11.25, 27.75) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    border_pol$polity_code,
    c("ESH-1975-2025", "MAR-XESH-1975-2025")
  )
  testthat::expect_equal(border_pol$cell_area_frac, c(0.4, 0.6))
  testthat::expect_equal(sum(border_pol$cell_area_frac), 1)
})

testthat::test_that("overlap-layer polities resolve across IDN, ISR, PAK, CYP, RWA/BDI, F215 (#1816)", {
  sup <- .cpy_overlap_fixture()
  testthat::local_mocked_bindings(
    read_polycell_support = function(..., role = "partition") {
      if (identical(role, "all")) {
        sup
      } else {
        dplyr::filter(sup, .data$support_role != "overlap")
      }
    },
    .package = "whep"
  )

  # Indonesia (101) + Timor-Leste (176) in 1990
  out_1990 <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 1990L,
    reporting_areas = c(101L, 176L)
  ))
  testthat::expect_equal(.cpy_cell(out_1990, 110.25, -7.25)$area_code, 101L)
  testthat::expect_equal(.cpy_cell(out_1990, 110.25, -7.25)$cell_area_frac, 1)
  tl_cell <- .cpy_cell(out_1990, 125.25, -8.75) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_identical(tl_cell$area_code, c(101L, 176L))
  testthat::expect_equal(tl_cell$cell_area_frac, c(0.4, 0.6))

  # Israel (105) + Palestine (299) in 1977 and 2020
  for (yr in c(1977L, 2020L)) {
    out_isr <- suppressMessages(whep::build_cell_polity(
      area_key = "polity_area",
      year = yr,
      reporting_areas = c(105L, 299L)
    ))
    isr_cell <- .cpy_cell(out_isr, 34.75, 31.75) |>
      dplyr::arrange(.data$area_code)
    testthat::expect_identical(isr_cell$area_code, c(105L, 299L))
    testthat::expect_equal(isr_cell$cell_area_frac, c(0.7, 0.3))
  }

  # West Pakistan (165) + Bangladesh (16) in 1965
  out_pak <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 1965L,
    reporting_areas = c(165L, 16L)
  ))
  testthat::expect_identical(.cpy_cell(out_pak, 70.25, 30.25)$area_code, 165L)
  testthat::expect_equal(.cpy_cell(out_pak, 70.25, 30.25)$cell_area_frac, 1)
  testthat::expect_identical(.cpy_cell(out_pak, 90.25, 23.75)$area_code, 16L)
  testthat::expect_equal(.cpy_cell(out_pak, 90.25, 23.75)$cell_area_frac, 1)

  # Cyprus (50): CYP-RA replaces CYP-1879 in 2020, while 1970 keeps CYP-1879
  out_cyp_2020 <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 2020L,
    reporting_areas = 50L
  ))
  cyp_2020 <- dplyr::filter(out_cyp_2020, .data$area_code == 50L)
  testthat::expect_equal(nrow(cyp_2020), 1L)
  testthat::expect_equal(cyp_2020$lon, 33.25)
  testthat::expect_equal(cyp_2020$cell_area_frac, 1)
  out_cyp_1970 <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 1970L,
    reporting_areas = 50L
  ))
  cyp_1970 <- dplyr::filter(out_cyp_1970, .data$area_code == 50L)
  testthat::expect_equal(nrow(cyp_1970), 2L)

  # Rwanda (184) + Burundi (29) replace RWB-1922-1962 in 1961, and
  # Tanzania (215, F215-1961-1964) drops partition members TZA-1961-1964 & ZNZ
  out_1961 <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 1961L,
    reporting_areas = c(29L, 184L, 215L)
  ))
  rwb_cell <- .cpy_cell(out_1961, 29.75, -2.25) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_identical(rwb_cell$area_code, c(29L, 184L))
  testthat::expect_equal(rwb_cell$cell_area_frac, c(0.45, 0.55))
  tza_cells <- dplyr::filter(out_1961, .data$area_code == 215L) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(nrow(tza_cells), 2L)
  testthat::expect_equal(tza_cells$cell_area_frac, c(1, 1))

  # Polity-native mode: F215 drops TZA/ZNZ, RWA+BDI drop RWB, CYP-RA drops CYP
  out_pol_1961 <- suppressMessages(whep::build_cell_polity(
    year = 1961L,
    reporting_areas = c("RWA-1922-1962", "BDI-1922-1962", "F215-1961-1964")
  ))
  testthat::expect_false(any(
    c("RWB-1922-1962", "TZA-1961-1964", "ZNZ-1890-1963") %in%
      out_pol_1961$polity_code
  ))
  testthat::expect_equal(
    dplyr::filter(
      out_pol_1961,
      .data$polity_code == "F215-1961-1964"
    )$cell_area_frac,
    c(1, 1)
  )
  out_pol_2020 <- suppressMessages(whep::build_cell_polity(
    year = 2020L,
    reporting_areas = c("ISR-RA-1967-2025", "PSE-1948-2025", "CYP-RA-1975-2025")
  ))
  testthat::expect_false(any(
    c("ISR-1979-2025", "CYP-1879-2025") %in% out_pol_2020$polity_code
  ))
  testthat::expect_true(all(
    c("ISR-RA-1967-2025", "PSE-1948-2025", "CYP-RA-1975-2025") %in%
      out_pol_2020$polity_code
  ))

  # Malaysia (131) + Singapore (200) in 1963: SGP overlap must not drop MYS (131)
  out_1963 <- suppressMessages(whep::build_cell_polity(
    area_key = "polity_area",
    year = 1963L,
    reporting_areas = c(131L, 200L)
  ))
  testthat::expect_true(all(c(131L, 200L) %in% out_1963$area_code))
  testthat::expect_identical(.cpy_cell(out_1963, 102.25, 3.25)$area_code, 131L)
  sgp_cell <- .cpy_cell(out_1963, 103.75, 1.25) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_identical(sgp_cell$area_code, c(131L, 200L))
  testthat::expect_equal(sum(sgp_cell$cell_area_frac), 1)
})

testthat::test_that("build_cell_polity warns on unplaced non-island reporting areas (#1816)", {
  sup <- dplyr::filter(
    .cpy_overlap_fixture(),
    .data$support_role == "partition"
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) sup,
    .package = "whep"
  )

  # Non-island area (Morocco 143) missing -> emits whep_cell_polity_unplaced
  testthat::expect_warning(
    suppressMessages(whep::build_cell_polity(
      area_key = "polity_area",
      year = 2020L,
      reporting_areas = c(143L, 205L)
    )),
    class = "whep_cell_polity_unplaced"
  )

  # Micro-island (Tokelau 218) missing -> exempt, no warning
  testthat::expect_no_warning(
    suppressMessages(whep::build_cell_polity(
      area_key = "polity_area",
      year = 2020L,
      reporting_areas = c(205L, 218L)
    ))
  )

  # Polity-native mode: non-island polity missing -> emits warning; micro-island exempt
  testthat::expect_warning(
    suppressMessages(whep::build_cell_polity(
      year = 2020L,
      reporting_areas = c("MAR-XESH-1975-2025", "ESH-1975-2025")
    )),
    class = "whep_cell_polity_unplaced"
  )
  testthat::expect_no_warning(
    suppressMessages(whep::build_cell_polity(
      year = 2020L,
      reporting_areas = c("ESH-1975-2025", "TKL-1800-2025")
    ))
  )
})

testthat::test_that("overlap resolution avoids constant_territory duplication and enforces containment (#1816)", {
  # F249-1918-1990 (overlap) alongside YEM-1990-2000 (partition) must not
  # double-inject YEM-1990-2000 in 1970.
  yem_sup <- dplyr::bind_rows(
    .cpy_role_row(44.25, 15.25, "F249-1918-1990", 1918, 1990, 60, "overlap"),
    .cpy_role_row(44.25, 15.25, "YEM-1990-2000", 1990, 2000, 60, "partition"),
    .cpy_role_row(44.25, 15.25, "SAU-1924-2000", 1924, 2000, 40, "partition")
  )
  out_yem <- suppressMessages(
    whep:::.cell_polity_year_support(yem_sup, 1970L, c(249L, 194L), "grid")
  ) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_identical(out_yem$area_code, c(194L, 249L))
  testthat::expect_equal(out_yem$cell_area_frac, c(0.4, 0.6))

  # Passing both an overlap container and its partition member aborts loudly
  tza_sup <- dplyr::filter(
    .cpy_overlap_fixture(),
    .data$polity_code %in% c("F215-1961-1964", "TZA-1961-1964", "ZNZ-1890-1963")
  )
  testthat::expect_error(
    whep:::.cell_polity_support_polity(
      tza_sup,
      1961L,
      reporting_polities = c("F215-1961-1964", "TZA-1961-1964")
    ),
    class = "whep_error_containment_overlap"
  )
  # Requesting partition members only excludes the overlap container cleanly
  out_members <- suppressMessages(whep:::.cell_polity_support_polity(
    tza_sup,
    1961L,
    reporting_polities = c("TZA-1961-1964", "ZNZ-1890-1963")
  ))
  testthat::expect_setequal(
    out_members$polity_code,
    c("TZA-1961-1964", "ZNZ-1890-1963")
  )
  testthat::expect_equal(out_members$cell_area_frac, c(1, 1))

  # Default reporting_polities = NULL never leaks unrequested overlap rows
  out_default <- suppressMessages(whep:::.cell_polity_support_polity(
    tza_sup,
    1961L
  ))
  testthat::expect_false("F215-1961-1964" %in% out_default$polity_code)
  testthat::expect_setequal(
    out_default$polity_code,
    c("TZA-1961-1964", "ZNZ-1890-1963")
  )
})

testthat::test_that("cell_polity_year fast paths preserve restricted provenance and avoid selfref leaks", {
  sup <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    -3.75, 40.25, "ESP-1800-2025", 1950L,       2025L,     240000,        240000,          220000,        "partition",
    -0.25, 42.75, "ESP-1800-2025", 1950L,       2025L,     240000,        150000,          140000,        "partition",
    -0.25, 42.75, "FRA-1919-2025", 1950L,       2025L,     240000,        150000,          140000,        "partition",
    -0.25, 42.75, "PRT-1975-2025", 1950L,       2025L,     240000,        60000,           55000,         "partition"
  ) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()

  out_pol <- suppressMessages(whep:::.cell_polity_support_polity(
    sup,
    year = 1980L,
    reporting_polities = c("ESP-1800-2025", "FRA-1919-2025")
  ))
  testthat::expect_identical(whep::whep_data_access(out_pol), "restricted")
  testthat::expect_null(attr(out_pol, ".internal.selfref", exact = TRUE))
  testthat::expect_null(
    attr(attr(out_pol, "deduplicated"), ".internal.selfref", exact = TRUE)
  )
  testthat::expect_null(
    attr(attr(out_pol, "overlap_kept"), ".internal.selfref", exact = TRUE)
  )

  out_area <- suppressMessages(whep:::.cell_polity_year_support(
    sup,
    year = 1980L,
    reporting_areas = c(203L, 68L)
  ))
  testthat::expect_identical(whep::whep_data_access(out_area), "restricted")
  testthat::expect_null(attr(out_area, ".internal.selfref", exact = TRUE))
})

# --- Offline invariants and edge cases ---------------------------------------

testthat::test_that("half-open [start_year, end_year) bounds govern support intervals and mapping rules", {
  # Support interval handover: DEU-1949-1990 [1949, 1990) -> DEU-1990-2025 [1990, 2025).
  sup_deu <- dplyr::bind_rows(
    .cpy_role_row(10.25, 51.25, "DEU-1949-1990", 1949, 1990, 100),
    .cpy_role_row(10.25, 51.25, "DEU-1990-2025", 1990, 2025, 100)
  )
  # 1948: before start_year -> no valid rows.
  testthat::expect_error(
    whep:::.cell_polity_support_polity(sup_deu, 1948L, "DEU-1949-1990"),
    "valid at 1948"
  )
  # 1949 (start_year inclusive) and 1989 (end_year - 1) select DEU-1949-1990.
  for (yr in c(1949L, 1989L)) {
    out <- suppressMessages(whep:::.cell_polity_support_polity(
      sup_deu,
      yr,
      "DEU-1949-1990"
    ))
    testthat::expect_identical(out$polity_code, "DEU-1949-1990")
    testthat::expect_equal(out$polity_frac, 1)
  }
  # 1990 (end_year exclusive for old, start_year inclusive for new) selects DEU-1990-2025.
  out_1990 <- suppressMessages(whep:::.cell_polity_support_polity(
    sup_deu,
    1990L,
    "DEU-1990-2025"
  ))
  testthat::expect_identical(out_1990$polity_code, "DEU-1990-2025")
  testthat::expect_equal(out_1990$polity_frac, 1)

  # Mapping rule half-open bounds: BEL/LUX -> BLX-1850-1999 is [1961, 2000).
  sup_blx <- dplyr::bind_rows(
    .cpy_role_row(4.25, 50.75, "BEL-1831-2025", 1831, 2025, 70),
    .cpy_role_row(4.25, 50.75, "LUX-1839-2025", 1839, 2025, 30)
  )
  out_1960 <- suppressMessages(whep:::.cell_polity_support_polity(
    sup_blx,
    1960L,
    c("BEL-1831-2025", "LUX-1839-2025")
  )) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    out_1960$polity_code,
    c("BEL-1831-2025", "LUX-1839-2025")
  )
  testthat::expect_equal(out_1960$polity_frac, c(0.7, 0.3))

  for (yr in c(1961L, 1999L)) {
    out_u <- suppressMessages(whep:::.cell_polity_support_polity(
      sup_blx,
      yr,
      "BLX-1850-1999"
    ))
    testthat::expect_identical(out_u$polity_code, "BLX-1850-1999")
    testthat::expect_equal(out_u$polity_frac, 1)
  }
  out_2000 <- suppressMessages(whep:::.cell_polity_support_polity(
    sup_blx,
    2000L,
    c("BEL-1831-2025", "LUX-1839-2025")
  )) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    out_2000$polity_code,
    c("BEL-1831-2025", "LUX-1839-2025")
  )
  testthat::expect_equal(out_2000$polity_frac, c(0.7, 0.3))
  testthat::expect_equal(sum(out_2000$polity_frac), 1)

  # .cpy_recorded_code and .cpy_recorded_polity exact bounds, empty, and dup abort.
  testthat::expect_identical(
    whep:::.cpy_recorded_code(character(), integer(), integer()),
    integer()
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_polity(character(), integer(), integer()),
    character()
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_code(
      c("BEL-1831-2025", "BEL-1831-2025", "BEL-1831-2025"),
      c(1961L, 1960L, 1961L),
      c(2000L, 2000L, 2001L)
    ),
    c(15L, NA_integer_, NA_integer_)
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_polity(
      c("BEL-1831-2025", "BEL-1831-2025", "BEL-1831-2025"),
      c(1961L, 1960L, 1961L),
      c(2000L, 2000L, 2001L)
    ),
    c("BLX-1850-1999", NA_character_, NA_character_)
  )
  dup_map <- tibble::tribble(
    ~polity_code, ~target_polity_code, ~area_code, ~start_year, ~end_year, ~rule,
    "P1",         "T1",                10L,        1950L,       1980L,     "contained_fold",
    "P1",         "T2",                20L,        1960L,       1990L,     "contained_fold"
  )
  testthat::expect_error(
    whep:::.cpy_recorded_code("P1", 1965L, 1970L, map = dup_map),
    "Two rows"
  )
  testthat::expect_error(
    whep:::.cpy_recorded_polity("P1", 1965L, 1970L, map = dup_map),
    "Two rows"
  )
})

testthat::test_that("containment_overlap = 'carve_children' conserves cell fractions in polity and area modes", {
  # Polity-native mode: FRA-1919-2025 contains FRA-67-1919-2025.
  sup_fr <- dplyr::bind_rows(
    .cpy_role_row(7.75, 48.5, "FRA-1919-2025", 1919, 2025, 100, "partition"),
    .cpy_role_row(7.75, 48.5, "FRA-67-1919-2025", 1919, 2025, 40, "overlap"),
    .cpy_role_row(2.25, 48.75, "FRA-1919-2025", 1919, 2025, 100, "partition")
  )
  w_pol <- testthat::expect_warning(
    out_pol <- suppressMessages(whep:::.cell_polity_support_polity(
      sup_fr,
      1980L,
      reporting_polities = c("FRA-1919-2025", "FRA-67-1919-2025"),
      containment_overlap = "carve_children"
    )),
    class = "whep_containment_overlap_carved"
  )
  testthat::expect_match(
    conditionMessage(w_pol),
    "FRA-1919-2025 > FRA-67-1919-2025"
  )
  testthat::expect_identical(
    unique(out_pol$method_containment_overlap),
    "carve_children"
  )
  carved_pol <- attr(out_pol, "containment_carved")
  testthat::expect_equal(nrow(carved_pol), 1L)
  testthat::expect_equal(carved_pol$carved_land_ha, 40)
  shared_fr <- .cpy_cell(out_pol, 7.75, 48.5) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    shared_fr$polity_code,
    c("FRA-1919-2025", "FRA-67-1919-2025")
  )
  testthat::expect_equal(shared_fr$polity_frac, c(0.6, 0.4), tolerance = 1e-12)
  testthat::expect_equal(sum(shared_fr$polity_frac), 1, tolerance = 1e-12)
  testthat::expect_equal(.cpy_cell(out_pol, 2.25, 48.75)$polity_frac, 1)

  # Legacy numeric area mode: MYS-1963-1965 (131) > SGP-1963-1965 (200) in 1963.
  sup_mys <- dplyr::bind_rows(
    .cpy_role_row(102.25, 3.25, "MYS-1963-1965", 1963, 1965, 100, "partition"),
    .cpy_role_row(103.75, 1.25, "MYS-1963-1965", 1963, 1965, 100, "partition"),
    .cpy_role_row(103.75, 1.25, "SGP-1963-1965", 1963, 1965, 30, "overlap")
  )
  testthat::expect_warning(
    out_area <- suppressMessages(whep:::.cell_polity_year_support(
      sup_mys,
      1963L,
      reporting_areas = c(131L, 200L),
      containment_overlap = "carve_children"
    )),
    class = "whep_containment_overlap_carved"
  )
  testthat::expect_identical(
    unique(out_area$method_containment_overlap),
    "carve_children"
  )
  shared_mys <- .cpy_cell(out_area, 103.75, 1.25) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_identical(shared_mys$area_code, c(131L, 200L))
  testthat::expect_equal(
    shared_mys$polity_frac,
    c(0.7, 0.3),
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(shared_mys$polity_frac), 1, tolerance = 1e-12)

  # build_cell_polity forwards containment_overlap via mocked read_polycell_support.
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) sup_fr,
    .package = "whep"
  )
  via_pub <- suppressWarnings(suppressMessages(whep::build_cell_polity(
    year = 1980L,
    reporting_areas = c("FRA-1919-2025", "FRA-67-1919-2025"),
    containment_overlap = "carve_children"
  )))
  testthat::expect_identical(via_pub, out_pol)

  testthat::expect_error(
    whep::build_cell_polity(
      year = 1980L,
      reporting_areas = "FRA-1919-2025",
      containment_overlap = "bad_mode"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("tolerance threshold, row-order invariance, inactive filtering, and unplaced truncation work cleanly", {
  # .cpy_cell_overlaps exact tolerance boundary (1e-4).
  testthat::expect_false(whep:::.cpy_cell_overlaps(c(50, 50.005), c(100, 100)))
  testthat::expect_false(whep:::.cpy_cell_overlaps(c(50, 50.01), c(100, 100)))
  testthat::expect_true(whep:::.cpy_cell_overlaps(c(50, 50.02), c(100, 100)))

  # Row-order invariance and idempotency.
  sup <- dplyr::select(.cpy_support(), -"area_code")
  rep_1970 <- c(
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
  out_a <- suppressMessages(whep:::.cell_polity_support_polity(
    sup,
    1970L,
    rep_1970
  )) |>
    dplyr::arrange(.data$lon, .data$lat, .data$polity_code)
  out_b <- suppressMessages(whep:::.cell_polity_support_polity(
    sup[rev(seq_len(nrow(sup))), ],
    1970L,
    rep_1970
  )) |>
    dplyr::arrange(.data$lon, .data$lat, .data$polity_code)
  testthat::expect_equal(
    out_a$polity_frac,
    out_b$polity_frac,
    tolerance = 1e-12
  )
  testthat::expect_identical(out_a$polity_code, out_b$polity_code)
  testthat::expect_true(all(out_a$polity_frac > 0 & out_a$polity_frac <= 1))

  # Inactive historical polity (USSR F228 / 228) at 2020 does not warn unplaced.
  sup_2020 <- .cpy_role_row(-3.75, 40.25, "ESP-1800-2025", 1800, 2025, 100)
  testthat::expect_no_warning(suppressMessages(
    whep:::.cell_polity_support_polity(
      sup_2020,
      2020L,
      reporting_polities = c("ESP-1800-2025", "F228-1945-1991")
    )
  ))
  testthat::expect_no_warning(suppressMessages(
    whep:::.cell_polity_year_support(
      sup_2020,
      2020L,
      reporting_areas = c(203L, 228L)
    )
  ))

  # > 20 unplaced polities triggers truncated "(and N more)" summary while
  # preserving all missing codes in w$unplaced.
  many_missing <- paste0("FAKE-", seq_len(25L), "-1900-2025")
  w_many <- testthat::expect_warning(
    suppressMessages(whep:::.cell_polity_support_polity(
      sup_2020,
      2020L,
      reporting_polities = c("ESP-1800-2025", many_missing)
    )),
    class = "whep_cell_polity_unplaced"
  )
  testthat::expect_match(conditionMessage(w_many), "and 5 more")
  testthat::expect_equal(length(w_many$unplaced), 25L)
})

testthat::test_that("edge cases: zero land, missing columns, invalid args, bad land_area_ha, and containment graph safety", {
  sup <- .cpy_role_row(-3.75, 40.25, "ESP-1800-2025", 1950, 2025, 100)

  # Missing required column aborts in both polity and legacy area modes.
  bad_col <- dplyr::select(sup, -"land_area_ha")
  testthat::expect_error(
    whep:::.cell_polity_support_polity(bad_col, 1980L, "ESP-1800-2025"),
    "land_area_ha"
  )
  testthat::expect_error(
    whep:::.cell_polity_year_support(bad_col, 1980L, 203L),
    "land_area_ha"
  )

  # NA or negative land_area_ha aborts loudly.
  na_land <- sup
  na_land$land_area_ha <- NA_real_
  testthat::expect_error(
    whep:::.cell_polity_support_polity(na_land, 1980L, "ESP-1800-2025"),
    "non-negative and non-missing"
  )
  neg_land <- sup
  neg_land$land_area_ha <- -5
  testthat::expect_error(
    whep:::.cell_polity_support_polity(neg_land, 1980L, "ESP-1800-2025"),
    "non-negative and non-missing"
  )

  # All-zero land_area_ha produces clean typed 0-row output (no NaN / div-by-0).
  zero_land <- sup
  zero_land$land_area_ha <- 0
  z_pol <- suppressWarnings(suppressMessages(
    whep:::.cell_polity_support_polity(zero_land, 1980L, "ESP-1800-2025")
  ))
  testthat::expect_s3_class(z_pol, "tbl_df")
  testthat::expect_equal(nrow(z_pol), 0L)
  testthat::expect_named(
    z_pol,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "polity_frac",
      "cell_area_ha",
      "cell_area_frac",
      "polity_rule",
      "method_cell_polity"
    )
  )
  z_area <- suppressWarnings(suppressMessages(
    whep:::.cell_polity_year_support(zero_land, 1980L, 203L, "polity_area")
  ))
  testthat::expect_s3_class(z_area, "tbl_df")
  testthat::expect_equal(nrow(z_area), 0L)
  testthat::expect_true("grid_area_code" %in% names(z_area))

  # 0-row .cpy_mark_removed_by returns all 6 diagnostic columns typed.
  empty_marked <- whep:::.cpy_mark_removed_by(
    sup[0L, ],
    "polity_code",
    "ESP-1800-2025",
    "no_polity_code"
  )
  testthat::expect_equal(nrow(empty_marked), 0L)
  testthat::expect_true(all(
    c(
      "no_data",
      "overlap",
      "container",
      "removed_frac",
      "removed",
      "removed_reason"
    ) %in%
      names(empty_marked)
  ))

  # Argument validation branches on year, reporting_polities, reporting_areas, and map.
  for (bad_yr in list(NA_integer_, NaN, 1970.5, "1970", integer(0))) {
    testthat::expect_error(
      whep:::.cpy_check_polity_args(bad_yr, "ESP-1800-2025"),
      class = "whep_cell_polity_year"
    )
    testthat::expect_error(
      whep:::.cpy_check_args(bad_yr, 203L),
      class = "whep_cell_polity_year"
    )
  }
  for (bad_rp in list(NA_character_, c("ESP-1800-2025", NA), "", "   ", 123L)) {
    testthat::expect_error(
      whep:::.cpy_check_polity_args(1980L, bad_rp),
      class = "whep_cell_polity_reporting_polities"
    )
  }
  testthat::expect_error(
    whep:::.cpy_check_args(1980L, numeric(0)),
    class = "whep_cell_polity_reporting_areas"
  )
  testthat::expect_error(
    whep:::.cpy_check_map(tibble::tibble(polity_code = "X")),
    "target_polity_code"
  )
  testthat::expect_error(
    whep:::.cpy_check_map(tibble::tibble(
      polity_code = "X",
      target_polity_code = "Y",
      area_code = NA_integer_,
      start_year = 1950L,
      end_year = 1960L,
      rule = "contained_fold"
    )),
    "invalid row"
  )

  # .cpy_containment_relatives handles cycles, multi-hop chains, empty/NA seeds,
  # missing columns, and half-open [start_year, end_year) edges cleanly.
  cyc <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "A",          "B",             1900L,       2000L,
    "B",          "C",             1900L,       2000L,
    "C",          "A",             1900L,       2000L
  )
  testthat::expect_setequal(
    whep:::.cpy_containment_relatives("A", 1900L, "ancestors", cyc),
    c("B", "C")
  )
  testthat::expect_setequal(
    whep:::.cpy_containment_relatives("A", 1950L, "descendants", cyc),
    c("B", "C")
  )
  testthat::expect_identical(
    whep:::.cpy_containment_relatives("A", 2000L, "ancestors", cyc),
    character()
  )
  testthat::expect_identical(
    whep:::.cpy_containment_relatives(
      c(NA_character_),
      1950L,
      "ancestors",
      cyc
    ),
    character()
  )
  testthat::expect_identical(
    whep:::.cpy_containment_relatives("A", 1950L, "ancestors", cyc[0L, ]),
    character()
  )
  testthat::expect_identical(
    whep:::.cpy_containment_relatives(
      "A",
      1950L,
      "ancestors",
      tibble::tibble(x = 1L)
    ),
    character()
  )
})

testthat::test_that("cell_polity_year handles data.table support and propagates attribute-only restricted provenance across all paths", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  sup_mix <- dplyr::bind_rows(
    .cpy_role_row(-3.75, 40.25, "ESP-1800-2025", 1950, 2025, 100, "partition"),
    .cpy_role_row(-0.25, 42.75, "ESP-1800-2025", 1950, 2025, 60, "partition"),
    .cpy_role_row(-0.25, 42.75, "FRA-1919-2025", 1950, 2025, 60, "partition"),
    .cpy_role_row(-5.25, 33.75, "MAR-1979-2025", 1979, 2025, 100, "partition"),
    .cpy_role_row(
      -5.25,
      33.75,
      "MAR-XESH-1975-2025",
      1975,
      2025,
      100,
      "overlap"
    ),
    .cpy_role_row(44.25, 15.25, "YEM-1990-2000", 1990, 2000, 100, "partition")
  ) |>
    dplyr::select(-"area_code")

  # data.table support matches tibble output identically with no leaks.
  rep_1980 <- c(
    "ESP-1800-2025",
    "FRA-1919-2025",
    "MAR-XESH-1975-2025",
    "F249-1918-1990"
  )
  out_tbl <- suppressMessages(whep:::.cell_polity_support_polity(
    sup_mix,
    1980L,
    rep_1980
  ))
  out_dt <- suppressMessages(whep:::.cell_polity_support_polity(
    data.table::as.data.table(sup_mix),
    1980L,
    rep_1980
  ))
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(inherits(out_dt, "data.table"))
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(out_dt, out_tbl)

  # Attribute-only restricted tibble propagates through overlap + constant_territory
  # + area mode + carve_children + 0-row active_polities filter.
  sup_res <- mark_res(sup_mix)
  o_pol <- suppressMessages(whep:::.cell_polity_support_polity(
    sup_res,
    1980L,
    rep_1980
  ))
  testthat::expect_identical(whep::whep_data_access(o_pol), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(attr(o_pol, "deduplicated")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(attr(o_pol, "overlap_kept")),
    "restricted"
  )

  o_area <- suppressMessages(whep:::.cell_polity_year_support(
    sup_res,
    1980L,
    c(203L, 68L, 143L, 249L),
    area_key = "polity_area"
  ))
  testthat::expect_identical(whep::whep_data_access(o_area), "restricted")

  o_empty <- suppressWarnings(suppressMessages(
    whep:::.cell_polity_support_polity(
      sup_res,
      1980L,
      active_polities = "USA-1959-2025"
    )
  ))
  testthat::expect_equal(nrow(o_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(o_empty), "restricted")

  # Restricted data.table support propagates restricted provenance cleanly.
  sup_dt_res <- data.table::as.data.table(sup_mix) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  sup_dt_res[, data_access := NULL]
  o_dt_res <- suppressMessages(whep:::.cell_polity_support_polity(
    sup_dt_res,
    1980L,
    rep_1980
  ))
  testthat::expect_identical(whep::whep_data_access(o_dt_res), "restricted")
  testthat::expect_false(inherits(o_dt_res, "data.table"))
  testthat::expect_null(attr(o_dt_res, ".internal.selfref", exact = TRUE))
})

# --- Mechanical bug regressions (W672 bugs 19-23) ----------------------------

testthat::test_that(".cpy_check_args and .cpy_check_polity_args reject Inf, -Inf, 1e20, and non-finite reporting_areas", {
  for (bad_yr in list(Inf, -Inf, 1e20, -1e20)) {
    testthat::expect_error(
      whep:::.cpy_check_args(bad_yr, 203L),
      class = "whep_cell_polity_year"
    )
    testthat::expect_error(
      whep:::.cpy_check_polity_args(bad_yr, "ESP-1800-2025"),
      class = "whep_cell_polity_year"
    )
  }
  for (bad_ra in list(NA_real_, NA_integer_, Inf, -Inf, 1e20, 203.5)) {
    testthat::expect_error(
      whep:::.cpy_check_args(1980L, bad_ra),
      class = "whep_cell_polity_reporting_areas"
    )
  }
})

testthat::test_that(".cpy_check_map rejects NA start_year or end_year with structured invalid-row error", {
  bad_start <- tibble::tibble(
    polity_code = "X",
    target_polity_code = "Y",
    area_code = 1L,
    start_year = NA_integer_,
    end_year = 1995L,
    rule = "contained_fold"
  )
  bad_end <- tibble::tibble(
    polity_code = "X",
    target_polity_code = "Y",
    area_code = 1L,
    start_year = 1950L,
    end_year = NA_integer_,
    rule = "contained_fold"
  )
  testthat::expect_error(whep:::.cpy_check_map(bad_start), "invalid row")
  testthat::expect_error(whep:::.cpy_check_map(bad_end), "invalid row")
})

testthat::test_that(".cpy_recorded_polity and .cpy_recorded_code handle NA bounds and reject inverted intervals", {
  multi_map <- tibble::tribble(
    ~polity_code, ~target_polity_code, ~area_code, ~start_year, ~end_year, ~rule,
    "P1",         "T1",                10L,        1950L,       1960L,     "contained_fold",
    "P1",         "T2",                20L,        1960L,       1970L,     "contained_fold"
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_polity("P1", NA_integer_, 1955L, map = multi_map),
    NA_character_
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_polity("P1", 1965L, NA_integer_, map = multi_map),
    NA_character_
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_code("P1", NA_integer_, 1955L, map = multi_map),
    NA_integer_
  )

  single_map <- tibble::tribble(
    ~polity_code, ~target_polity_code, ~area_code, ~start_year, ~end_year, ~rule,
    "P1",         "T1",                10L,        1950L,       1990L,     "contained_fold"
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_polity("P1", 1970L, 1960L, map = single_map),
    NA_character_
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_code("P1", 1970L, 1960L, map = single_map),
    NA_integer_
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_polity("P1", 1970L, 1970L, map = single_map),
    NA_character_
  )
  testthat::expect_identical(
    whep:::.cpy_recorded_code("P1", 1970L, 1970L, map = single_map),
    NA_integer_
  )
})

testthat::test_that(".cpy_mark_removed_by rejects infinite land_area_ha instead of emitting NaN fractions", {
  sup <- .cpy_role_row(-3.75, 40.25, "ESP-1800-2025", 1950, 2025, 100)
  for (bad_land in c(Inf, -Inf)) {
    bad_sup <- sup
    bad_sup$land_area_ha <- bad_land
    testthat::expect_error(
      whep:::.cell_polity_support_polity(bad_sup, 1980L, "ESP-1800-2025"),
      "non-negative and non-missing"
    )
  }
})

testthat::test_that("open modern polities stay active at 2025 and containment_carved carries restricted provenance", {
  testthat::expect_identical(
    whep:::.cpy_inactive_in_year("ESP-1800-2025", 2025L, "polity_code"),
    character(0L)
  )
  sup_fra_2026 <- .cpy_role_row(2.25, 48.75, "FRA-1919-2025", 1919, 2026, 100)
  w <- testthat::expect_warning(
    suppressMessages(whep:::.cell_polity_support_polity(
      sup_fra_2026,
      2025L,
      c("FRA-1919-2025", "ESP-1800-2025")
    )),
    class = "whep_cell_polity_unplaced"
  )
  testthat::expect_identical(w$unplaced, "ESP-1800-2025")

  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  sup_fr <- mark_res(dplyr::bind_rows(
    .cpy_role_row(7.75, 48.5, "FRA-1919-2025", 1919, 2025, 100, "partition"),
    .cpy_role_row(7.75, 48.5, "FRA-67-1919-2025", 1919, 2025, 40, "overlap")
  ))
  out_carve_pol <- suppressWarnings(suppressMessages(
    whep:::.cell_polity_support_polity(
      sup_fr,
      1980L,
      reporting_polities = c("FRA-1919-2025", "FRA-67-1919-2025"),
      containment_overlap = "carve_children"
    )
  ))
  testthat::expect_identical(
    whep::whep_data_access(attr(out_carve_pol, "containment_carved")),
    "restricted"
  )

  sup_mys <- mark_res(dplyr::bind_rows(
    .cpy_role_row(103.75, 1.25, "MYS-1963-1965", 1963, 1965, 100, "partition"),
    .cpy_role_row(103.75, 1.25, "SGP-1963-1965", 1963, 1965, 30, "overlap")
  ))
  out_carve_area <- suppressWarnings(suppressMessages(
    whep:::.cell_polity_year_support(
      sup_mys,
      1963L,
      reporting_areas = c(131L, 200L),
      containment_overlap = "carve_children"
    )
  ))
  testthat::expect_identical(
    whep::whep_data_access(attr(out_carve_area, "containment_carved")),
    "restricted"
  )
})
