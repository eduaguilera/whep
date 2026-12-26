test_that("resolve_polity_lineage leaves a modern row on its anchor", {
  national <- tibble::tribble(
    ~area_code, ~year, ~harvested_area_ha,
           185, 2015L,           50000000
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "RUS-2014-2025",      2014L,     2025L
  )
  out <- whep::resolve_polity_lineage(national, support)
  expect_equal(out$lineage_polity_code, "RUS-2014-2025")
  expect_equal(out$method_polity_lineage, "anchor")
  expect_equal(nrow(out), nrow(national))
})

test_that("a successor row in a predecessor year lands on the predecessor", {
  national <- tibble::tribble(
    ~area_code, ~year, ~harvested_area_ha,
           185, 1961L,           85049155
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L
  )
  out <- whep::resolve_polity_lineage(national, support)
  expect_equal(out$lineage_polity_code, "F228-1945-1991")
  expect_equal(out$method_polity_lineage, "predecessor")
})

test_that("the walk prefers the interval the support actually carries", {
  # `polities` carries two overlapping Yugoslav intervals, F248-1920-1991 and
  # F248-1947-1991; the published support emitted only the second. A lineage
  # resolved against `polities` alone answers with the first and still finds
  # no cell.
  national <- tibble::tribble(
    ~area_code, ~year,
            98, 1961L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F248-1947-1991",      1947L,     1991L
  )
  out <- whep::resolve_polity_lineage(national, support)
  expect_equal(out$lineage_polity_code, "F248-1947-1991")
  expect_equal(out$method_polity_lineage, "sibling_interval")
})

test_that("constant_territory keeps the anchor and is recorded as such", {
  national <- tibble::tribble(
    ~area_code, ~year,
           185, 1961L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L
  )
  out <- whep::resolve_polity_lineage(
    national,
    support,
    basis = "constant_territory"
  )
  expect_equal(out$lineage_polity_code, "RUS-1991-2014")
  expect_equal(out$method_polity_lineage, "constant_territory")
})

test_that("an unresolvable row keeps NA and is warned about, not dropped", {
  national <- tibble::tribble(
    ~area_code, ~year,
           185, 1961L,
           249, 1961L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L
  )
  expect_warning(
    out <- whep::resolve_polity_lineage(national, support),
    class = "whep_lineage_unresolved"
  )
  expect_equal(nrow(out), 2L)
  expect_true(is.na(out$lineage_polity_code[out$area_code == 249]))
  expect_equal(out$method_polity_lineage[out$area_code == 249], "unresolved")
})

test_that("an empty support is refused rather than answered from polities", {
  national <- tibble::tribble(
    ~area_code, ~year,
           185, 1961L
  )
  empty <- tibble::tibble(
    polity_code = character(0),
    start_year = integer(0),
    end_year = integer(0)
  )
  expect_error(
    whep::resolve_polity_lineage(national, empty),
    class = "whep_lineage_support_empty"
  )
})

test_that("a support covering none of the requested years is refused", {
  national <- tibble::tribble(
    ~area_code, ~year,
           185, 1961L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "RUS-2014-2025",      2014L,     2025L
  )
  expect_error(
    whep::resolve_polity_lineage(national, support),
    class = "whep_lineage_support_year"
  )
})

test_that("a missing column is named rather than silently tolerated", {
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L
  )
  expect_error(
    whep::resolve_polity_lineage(tibble::tibble(year = 1961L), support)
  )
  expect_error(
    whep::resolve_polity_lineage(
      tibble::tibble(area_code = 185L, year = 1961L),
      dplyr::select(support, -"end_year")
    )
  )
})

test_that("an unknown basis is refused by arg_match", {
  national <- tibble::tribble(
    ~area_code, ~year,
           185, 1961L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L
  )
  expect_error(
    whep::resolve_polity_lineage(national, support, basis = "modern"),
    class = "rlang_error"
  )
})

test_that("a polities table with no predecessor edge cannot claim success", {
  # The edges are the lineage's only input. A `polities` table that carries
  # none of them still satisfies every totals check -- the anchor is returned
  # and every row is accounted for -- so the supply of the edges is asserted
  # rather than inferred from the output reconciling.
  national <- tibble::tribble(
    ~area_code, ~year,
           185, 1961L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L
  )
  edgeless <- dplyr::mutate(whep::polities, predecessor = NA_character_)
  expect_error(
    whep::resolve_polity_lineage(national, support, polities = edgeless),
    class = "whep_lineage_no_edges"
  )
})

test_that("the lineage is joined on codes and adds no row", {
  national <- tibble::tribble(
    ~area_code, ~year, ~item_prod_code, ~harvested_area_ha,
           185, 1961L,             15L,           20000000,
           185, 1961L,             27L,           10000000,
           108, 1961L,             15L,           22511306
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L
  )
  out <- whep::resolve_polity_lineage(national, support)
  expect_equal(nrow(out), nrow(national))
  expect_equal(
    sum(out$harvested_area_ha),
    sum(national$harvested_area_ha)
  )
  expect_true(all(out$lineage_polity_code == "F228-1945-1991"))
})

test_that("the 1961 areas a year-aware support cannot place resolve", {
  # The 27 reporting areas measured as unplaceable at 1961 on the live
  # `polycell_support` pin (20260907T111653Z-e654d), carrying 164.2 Mha of
  # harvested area, 17.2% of the world. The support here is the handful of
  # predecessor intervals that pin really holds at 1961, hand-built so the
  # test is offline; the verdicts are the ones the pin produces.
  codes <- c(
    1L,
    52L,
    57L,
    73L,
    80L,
    98L,
    108L,
    113L,
    146L,
    154L,
    167L,
    185L,
    198L,
    199L,
    208L,
    213L,
    230L,
    235L,
    237L,
    249L,
    272L,
    273L,
    276L,
    901L,
    903L,
    904L,
    906L
  )
  support <- tibble::tribble(
    ~polity_code,        ~start_year, ~end_year,
    "F228-1945-1991",          1945L,     1991L,
    "AZE-SSR-1920-1991",       1920L,     1991L,
    "F51-1947-1993",           1947L,     1993L,
    "F248-1947-1991",          1947L,     1991L,
    "SUD-1956-2011",           1956L,     2011L,
    "DRV-1954-1975",           1954L,     1975L,
    "RVN-1954-1975",           1954L,     1975L
  )
  national <- tibble::tibble(area_code = codes, year = 1961L)

  out <- suppressWarnings(whep::resolve_polity_lineage(national, support))

  expect_equal(nrow(out), length(codes))
  expect_equal(sum(out$method_polity_lineage != "unresolved"), 21L)
  expect_equal(
    out$lineage_polity_code[out$area_code == 185],
    "F228-1945-1991"
  )
  expect_equal(
    out$lineage_polity_code[out$area_code == 98],
    "F248-1947-1991"
  )
  expect_equal(
    out$lineage_polity_code[out$area_code == 52],
    "AZE-SSR-1920-1991"
  )
  # The residue is exactly the reporting areas whose polity is an aggregate:
  # Viet Nam and Yemen, whose members the support carries separately, and the
  # four Rest-of-region buckets, which no vintage of the support carries. What
  # is missing there is a share rule, not a lineage edge.
  expect_setequal(
    out$area_code[out$method_polity_lineage == "unresolved"],
    c(237L, 249L, 901L, 903L, 904L, 906L)
  )
})

test_that("constant_territory leaves those rows on modern polities", {
  codes <- c(185L, 108L, 230L, 98L, 272L, 276L)
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",    1945L,     1991L
  )
  national <- tibble::tibble(area_code = codes, year = 1961L)

  out <- whep::resolve_polity_lineage(
    national,
    support,
    basis = "constant_territory"
  )

  expect_true(all(out$method_polity_lineage == "constant_territory"))
  # Every one of them is a polity the 1961 support holds no cell for, which is
  # the attribution error this basis keeps.
  expect_false(any(out$lineage_polity_code %in% support$polity_code))
})

test_that("the walk never compares polity geometries, even with sf loaded", {
  # `polities` is an sf data frame. Once sf is loaded, dplyr verbs on it
  # dispatch to sf's methods, and `distinct.sf()` tests rows for equality by
  # comparing their polygons on the sphere. That made every lineage call cost
  # seconds instead of milliseconds, and the test suite 20-100 times slower
  # in any file run after one that loads sf. The lineage only reads
  # attributes, so it must never reach sf's geometry predicates.
  skip_if_not_installed("sf")
  loadNamespace("sf")
  local_mocked_bindings(
    st_equals = function(...) stop("polity geometries were compared"),
    .package = "sf"
  )
  national <- tibble::tribble(
    ~area_code, ~year,
           185, 1961L,
           185, 2015L
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "F228-1945-1991",      1945L,     1991L,
    "RUS-2014-2025",       2014L,     2025L
  )
  out <- whep::resolve_polity_lineage(national, support)
  expect_equal(out$lineage_polity_code, c("F228-1945-1991", "RUS-2014-2025"))
})

test_that("a sibling of a predecessor that succeeded it is not an answer", {
  # whep#1298: present-day Belgium walks to NLD-1800-1830 (the United Kingdom
  # of the Netherlands), whose family also holds NLD-1830-2025. That interval
  # is the Netherlands -- a co-successor that coexists with Belgium -- not an
  # earlier interval of the polity the walk reached.
  national <- tibble::tibble(area_code = c(255L, 256L), year = 1961L)
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "BLX-1850-1999",      1850L,     1999L,
    "BLX-1921-1999",      1921L,     1999L,
    "NLD-1830-2025",      1830L,     2025L
  )
  out <- whep::resolve_polity_lineage(national, support)
  expect_false(any(out$lineage_polity_code %in% "NLD-1830-2025"))
  expect_false(any(out$method_polity_lineage == "sibling_interval"))
})

test_that("a member reaches the aggregate union that reported for it", {
  # whep#1298: Belgium-Luxembourg reported for both countries in 1961. It lists
  # them as successors, but neither names it as a predecessor.
  national <- tibble::tibble(area_code = c(255L, 256L), year = 1961L)
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "BLX-1850-1999",      1850L,     1999L,
    "BLX-1921-1999",      1921L,     1999L,
    "NLD-1830-2025",      1830L,     2025L
  )
  out <- whep::resolve_polity_lineage(national, support)
  expect_equal(out$lineage_polity_code, rep("BLX-1850-1999", 2))
  expect_equal(out$method_polity_lineage, rep("aggregate", 2))
})

test_that("a listed predecessor is preferred to an aggregate union", {
  polities <- tibble::tribble(
    ~polity_code, ~polity_name, ~polity_type, ~start_year, ~end_year,
    ~predecessor, ~successor,
    "AAA-1900-2025", "A", "national", 1900L, 2025L, "OLD-1800-1950", NA,
    "OLD-1800-1950", "Old", "national", 1800L, 1950L, NA, NA,
    "UNI-1800-1999", "Union", "aggregate", 1800L, 1999L, NA, "AAA-1900-2025"
  )
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "OLD-1800-1950",      1800L,     1950L,
    "UNI-1800-1999",      1800L,     1999L
  )
  testthat::local_mocked_bindings(
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1:2,
        area_code = 1L,
        year = c(1940L, 1961L),
        code = "AAA-1900-2025"
      )
    }
  )
  out <- whep::resolve_polity_lineage(
    tibble::tibble(area_code = 1L, year = c(1940L, 1961L)),
    support,
    polities = polities
  )
  expect_equal(out$lineage_polity_code, c("OLD-1800-1950", "UNI-1800-1999"))
  expect_equal(out$method_polity_lineage, c("predecessor", "aggregate"))
})

test_that("a row's own later interval still answers as a sibling", {
  # The exclusion of whep#1298 applies past the anchor only: at depth 0 the
  # family interval that succeeds the row's polity is the same country.
  polities <- tibble::tribble(
    ~polity_code, ~polity_name, ~start_year, ~end_year, ~predecessor,
    "AAA-1900-1950", "A (old)",       1900L,     1950L, NA,
    "AAA-1950-2025", "A",             1950L,     2025L, "AAA-1900-1950"
  )
  national <- tibble::tibble(area_code = 1L, year = 1961L)
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "AAA-1950-2025",      1950L,     2025L
  )
  testthat::local_mocked_bindings(
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1L,
        area_code = 1L,
        year = 1961L,
        code = "AAA-1900-1950"
      )
    }
  )
  out <- whep::resolve_polity_lineage(national, support, polities = polities)
  expect_equal(out$lineage_polity_code, "AAA-1950-2025")
  expect_equal(out$method_polity_lineage, "sibling_interval")
})

test_that("a co-successor reached through a successor edge is refused", {
  # `polities` does not keep the edges symmetric, so a successor listed only
  # on the predecessor's own row must be refused as well.
  polities <- tibble::tribble(
    ~polity_code, ~polity_name, ~start_year, ~end_year, ~predecessor,
    ~successor,
    "BBB-1800-1900", "B union", 1800L, 1900L, NA, "BBB-1900-2025",
    "BBB-1900-2025", "B",       1900L, 2025L, NA, NA,
    "CCC-1900-2025", "C",       1900L, 2025L, "BBB-1800-1900", NA
  )
  national <- tibble::tibble(area_code = 1L, year = 1961L)
  support <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "BBB-1900-2025",      1900L,     2025L
  )
  testthat::local_mocked_bindings(
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1L,
        area_code = 1L,
        year = 1961L,
        code = "CCC-1900-2025"
      )
    }
  )
  expect_warning(
    out <- whep::resolve_polity_lineage(
      national,
      support,
      polities = polities
    ),
    class = "whep_lineage_unresolved"
  )
  expect_true(is.na(out$lineage_polity_code))
})

test_that("excluding-Kosovo polities carry upstream edges and walk cleanly (#1570)", {
  cols <- as.list(whep::polities)
  is_geom <- purrr::map_lgl(cols, \(col) inherits(col, "sfc")) |
    names(cols) %in% attr(whep::polities, "sf_column")
  pol <- tibble::as_tibble(cols[!is_geom])

  scg_xk <- dplyr::filter(pol, .data$polity_code == "SCG-XK-1999-2006")
  srb_xk <- dplyr::filter(pol, .data$polity_code == "SRB-XK-2006-2008")
  expect_equal(scg_xk$predecessor, "SCG-1992-2006")
  expect_equal(scg_xk$successor, "SRB-XK-2006-2008; MNE-2006-2025")
  expect_equal(srb_xk$predecessor, "SCG-XK-1999-2006")
  expect_equal(srb_xk$successor, "SRB-2008-2025")

  national <- tibble::tribble(
    ~area_code, ~year,
          186L, 1995L,
          186L, 2002L,
          272L, 2002L,
          272L, 2007L,
          272L, 2010L,
          273L, 2002L,
          273L, 2007L
  )

  # When the support carries the -XK polities, the walk resolves the full chain
  # from SRB-XK-2006-2008 and MNE-2006-2025 through SCG-XK-1999-2006 to
  # SCG-1992-2006.
  support_xk <- tibble::tribble(
    ~polity_code,        ~start_year, ~end_year,
    "SCG-1992-2006",           1992L,     1999L,
    "SCG-XK-1999-2006",        1999L,     2006L,
    "SRB-XK-2006-2008",        2006L,     2008L,
    "SRB-2008-2025",           2008L,     2025L,
    "MNE-2006-2025",           2006L,     2025L
  )
  out_xk <- whep::resolve_polity_lineage(national, support_xk)
  expect_equal(
    out_xk$lineage_polity_code,
    c(
      "SCG-1992-2006",
      "SCG-XK-1999-2006",
      "SCG-XK-1999-2006",
      "SRB-XK-2006-2008",
      "SRB-2008-2025",
      "SCG-XK-1999-2006",
      "MNE-2006-2025"
    )
  )
  expect_equal(
    out_xk$method_polity_lineage,
    c(
      "anchor",
      "anchor",
      "predecessor",
      "anchor",
      "anchor",
      "predecessor",
      "anchor"
    )
  )

  # Walking backward directly from SRB-2008-2025 reaches SRB-XK-2006-2008,
  # SCG-XK-1999-2006, SCG-1992-2006, and Yugoslav SFR without dropping rows.
  support_chain <- dplyr::bind_rows(
    tibble::tibble(
      polity_code = "F248-1947-1991",
      start_year = 1947L,
      end_year = 1991L
    ),
    support_xk
  )
  testthat::local_mocked_bindings(
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = seq_len(nrow(national)),
        area_code = as.integer(national$area_code),
        year = as.integer(national$year),
        code = "SRB-2008-2025"
      )
    }
  )
  walk_out <- whep::resolve_polity_lineage(
    tibble::tibble(area_code = 272L, year = c(2007L, 2002L, 1995L, 1961L)),
    support_chain
  )
  expect_equal(
    walk_out$lineage_polity_code,
    c("SRB-XK-2006-2008", "SCG-XK-1999-2006", "SCG-1992-2006", "F248-1947-1991")
  )
  expect_equal(
    walk_out$method_polity_lineage,
    c("predecessor", "predecessor", "predecessor", "sibling_interval")
  )
})

test_that("resolve_polity_lineage handles repeated cell support, preserves restricted provenance, and leaks no selfref", {
  national <- tibble::tribble(
    ~area_code, ~year, ~harvested_area_ha,
    185L,       1961L, 85049155,
    185L,       2015L, 45000000
  )
  support_dup <- tibble::tribble(
    ~polity_code,     ~start_year, ~end_year,
    "F228-1945-1991", 1945L,       1991L,
    "F228-1945-1991", 1945L,       1991L,
    "RUS-2014-2025",  2014L,       2025L,
    "RUS-2014-2025",  2014L,       2025L
  )
  nat_r <- national
  nat_r$data_access <- "restricted"
  nat_r <- whep::whep_carry_access(nat_r)
  nat_r$data_access <- NULL

  out_hist <- whep::resolve_polity_lineage(nat_r, support_dup)
  out_const <- whep::resolve_polity_lineage(
    nat_r,
    support_dup,
    basis = "constant_territory"
  )
  expect_identical(
    out_hist$lineage_polity_code,
    c("F228-1945-1991", "RUS-2014-2025")
  )
  expect_identical(whep::whep_data_access(out_hist), "restricted")
  expect_identical(whep::whep_data_access(out_const), "restricted")
  expect_null(attr(out_hist, ".internal.selfref"))
  expect_null(attr(out_const, ".internal.selfref"))
})

# ---- Offline invariants & edge cases ----------------------------------------

testthat::test_that("resolve_polity_lineage enforces half-open [start_year, end_year) boundaries", {
  support <- tibble::tribble(
    ~polity_code,     ~start_year, ~end_year,
    "F228-1945-1991", 1945L,       1991L,
    "RUS-1991-2014",  1991L,       2014L,
    "RUS-2014-2025",  2014L,       2025L
  )

  # Inclusive start_year and end_year - 1 resolve cleanly to each epoch.
  nat_bounds <- tibble::tribble(
    ~area_code, ~year,
    185L,       1945L,
    185L,       1990L,
    185L,       1991L,
    185L,       2013L,
    185L,       2014L,
    185L,       2024L
  )
  out <- whep::resolve_polity_lineage(nat_bounds, support)
  testthat::expect_identical(
    out$lineage_polity_code,
    c(
      "F228-1945-1991",
      "F228-1945-1991",
      "RUS-1991-2014",
      "RUS-1991-2014",
      "RUS-2014-2025",
      "RUS-2014-2025"
    )
  )

  # Exclusive end_year (2025) and year before start_year (1944) are uncovered.
  testthat::expect_error(
    whep::resolve_polity_lineage(
      tibble::tibble(area_code = 185L, year = 2025L),
      support
    ),
    class = "whep_lineage_support_year"
  )
  testthat::expect_error(
    whep::resolve_polity_lineage(
      tibble::tibble(area_code = 185L, year = 1944L),
      support
    ),
    class = "whep_lineage_support_year"
  )
})

testthat::test_that("resolve_polity_lineage obeys BFS shortest path, edge-rank ties, sibling order, and 12-hop cap", {
  # BFS shortest path beats earlier-listed deeper path:
  # A lists "B; C". B -> D (depth 2 in support), C is directly in support (depth 1).
  pol_bfs <- tibble::tribble(
    ~polity_code,    ~polity_name, ~start_year, ~end_year, ~predecessor,
    "AAA-1900-2025", "A",          1900L,       2025L,     " BBB-1900-2025 ; ; CCC-1900-2025 ",
    "BBB-1900-2025", "B",          1900L,       2025L,     "DDD-1900-2025",
    "CCC-1900-2025", "C",          1900L,       2025L,     NA_character_,
    "DDD-1900-2025", "D",          1900L,       2025L,     NA_character_
  )
  sup_bfs <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year,
    "DDD-1900-2025", 1900L,       2025L,
    "CCC-1900-2025", 1900L,       2025L
  )
  nat_one <- tibble::tibble(area_code = 1L, year = 1961L)

  testthat::with_mocked_bindings(
    {
      out_bfs <- whep::resolve_polity_lineage(
        nat_one,
        sup_bfs,
        polities = pol_bfs
      )
      testthat::expect_identical(out_bfs$lineage_polity_code, "CCC-1900-2025")
      testthat::expect_identical(out_bfs$lineage_polity_name, "C")
      testthat::expect_identical(out_bfs$method_polity_lineage, "predecessor")

      # Same-depth tie-break: earlier listed predecessor ("ZZZ" before "BBB")
      # wins even when "BBB" sorts alphabetically earlier.
      pol_tie <- tibble::tribble(
        ~polity_code,    ~polity_name, ~start_year, ~end_year, ~predecessor,
        "AAA-1900-2025", "A",          1900L,       2025L,     "ZZZ-1900-2025; BBB-1900-2025",
        "ZZZ-1900-2025", "Z",          1900L,       2025L,     NA_character_,
        "BBB-1900-2025", "B",          1900L,       2025L,     NA_character_
      )
      sup_tie <- tibble::tribble(
        ~polity_code,    ~start_year, ~end_year,
        "BBB-1900-2025", 1900L,       2025L,
        "ZZZ-1900-2025", 1900L,       2025L
      )
      out_tie <- whep::resolve_polity_lineage(
        nat_one,
        sup_tie,
        polities = pol_tie
      )
      testthat::expect_identical(out_tie$lineage_polity_code, "ZZZ-1900-2025")

      # Multiple live sibling intervals pick lowest-sorting code regardless of
      # support row order.
      sup_sib1 <- tibble::tribble(
        ~polity_code,    ~start_year, ~end_year,
        "AAA-1950-2025", 1950L,       2025L,
        "AAA-1920-2025", 1920L,       2025L
      )
      sup_sib2 <- sup_sib1[c(2L, 1L), ]
      out_s1 <- whep::resolve_polity_lineage(
        nat_one,
        sup_sib1,
        polities = pol_bfs
      )
      out_s2 <- whep::resolve_polity_lineage(
        nat_one,
        sup_sib2,
        polities = pol_bfs
      )
      testthat::expect_identical(out_s1$lineage_polity_code, "AAA-1920-2025")
      testthat::expect_identical(
        out_s1$method_polity_lineage,
        "sibling_interval"
      )
      testthat::expect_identical(out_s1, out_s2)
    },
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1L,
        area_code = 1L,
        year = 1961L,
        code = "AAA-1900-2025"
      )
    },
    .package = "whep"
  )

  # Depth cap: 12-hop chain resolves; 13-hop chain terminates as unresolved.
  chain_codes <- sprintf("P%02d-1900-2025", seq.int(0L, 13L))
  pol_chain <- tibble::tibble(
    polity_code = chain_codes,
    polity_name = chain_codes,
    start_year = 1900L,
    end_year = 2025L,
    predecessor = c(chain_codes[-1L], NA_character_)
  )
  sup_12 <- tibble::tibble(
    polity_code = "P12-1900-2025",
    start_year = 1900L,
    end_year = 2025L
  )
  sup_13 <- tibble::tibble(
    polity_code = "P13-1900-2025",
    start_year = 1900L,
    end_year = 2025L
  )
  testthat::with_mocked_bindings(
    {
      out_12 <- whep::resolve_polity_lineage(
        nat_one,
        sup_12,
        polities = pol_chain
      )
      testthat::expect_identical(out_12$lineage_polity_code, "P12-1900-2025")
      testthat::expect_identical(out_12$method_polity_lineage, "predecessor")

      testthat::expect_warning(
        out_13 <- whep::resolve_polity_lineage(
          nat_one,
          sup_13,
          polities = pol_chain
        ),
        class = "whep_lineage_unresolved"
      )
      testthat::expect_true(is.na(out_13$lineage_polity_code))
      testthat::expect_identical(out_13$method_polity_lineage, "unresolved")
    },
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1L,
        area_code = 1L,
        year = 1961L,
        code = "P00-1900-2025"
      )
    },
    .package = "whep"
  )
})

testthat::test_that("resolve_polity_lineage terminates cleanly on cycles and self-loops", {
  nat_one <- tibble::tibble(area_code = 1L, year = 1961L)
  sup_other <- tibble::tibble(
    polity_code = "ESC-1900-2025",
    start_year = 1900L,
    end_year = 2025L
  )

  # Pure 2-cycle terminates as unresolved with warning.
  pol_2cyc <- tibble::tribble(
    ~polity_code,    ~polity_name, ~start_year, ~end_year, ~predecessor,
    "AAA-1900-2025", "A",          1900L,       2025L,     "BBB-1900-2025",
    "BBB-1900-2025", "B",          1900L,       2025L,     "AAA-1900-2025"
  )
  # Self-loop terminates as unresolved with warning.
  pol_self <- tibble::tribble(
    ~polity_code,    ~polity_name, ~start_year, ~end_year, ~predecessor,
    "AAA-1900-2025", "A",          1900L,       2025L,     "AAA-1900-2025"
  )
  # Cycle with escape branch resolves to the escape node without looping forever.
  pol_esc <- tibble::tribble(
    ~polity_code,    ~polity_name, ~start_year, ~end_year, ~predecessor,
    "AAA-1900-2025", "A",          1900L,       2025L,     "BBB-1900-2025; ESC-1900-2025",
    "BBB-1900-2025", "B",          1900L,       2025L,     "AAA-1900-2025",
    "ESC-1900-2025", "Escape",     1900L,       2025L,     NA_character_
  )

  testthat::with_mocked_bindings(
    {
      testthat::expect_warning(
        out_2 <- whep::resolve_polity_lineage(
          nat_one,
          sup_other,
          polities = pol_2cyc
        ),
        class = "whep_lineage_unresolved"
      )
      testthat::expect_true(is.na(out_2$lineage_polity_code))
      testthat::expect_identical(out_2$method_polity_lineage, "unresolved")

      testthat::expect_warning(
        out_s <- whep::resolve_polity_lineage(
          nat_one,
          sup_other,
          polities = pol_self
        ),
        class = "whep_lineage_unresolved"
      )
      testthat::expect_true(is.na(out_s$lineage_polity_code))

      out_e <- whep::resolve_polity_lineage(
        nat_one,
        sup_other,
        polities = pol_esc
      )
      testthat::expect_identical(out_e$lineage_polity_code, "ESC-1900-2025")
      testthat::expect_identical(out_e$lineage_polity_name, "Escape")
      testthat::expect_identical(out_e$method_polity_lineage, "predecessor")
    },
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1L,
        area_code = 1L,
        year = 1961L,
        code = "AAA-1900-2025"
      )
    },
    .package = "whep"
  )
})

testthat::test_that("resolve_polity_lineage satisfies permutation invariance, 0-row, NA, routed-part, and provenance contracts", {
  support <- tibble::tribble(
    ~polity_code,     ~start_year, ~end_year,
    "F228-1945-1991", 1945L,       1991L,
    "RUS-2014-2025",  2014L,       2025L,
    "PAK-1949-1971",  1949L,       1971L
  )

  # Permutation invariance: shuffling input rows permutes outputs identically.
  nat_multi <- tibble::tribble(
    ~row_id, ~area_code, ~year, ~val,
    1L,      185L,       1961L, 10,
    2L,      185L,       2015L, 20,
    3L,      185L,       1961L, 30,
    4L,      108L,       1961L, 40
  )
  perm <- c(3L, 4L, 1L, 2L)
  out_orig <- whep::resolve_polity_lineage(nat_multi, support)
  out_perm <- whep::resolve_polity_lineage(nat_multi[perm, ], support)
  testthat::expect_identical(out_perm, out_orig[perm, ])
  testthat::expect_equal(sum(out_orig$val), sum(nat_multi$val))
  testthat::expect_false(anyNA(out_orig$lineage_polity_name))

  # 0-row national succeeds cleanly under both bases with expected schema.
  nat_empty <- tibble::tibble(area_code = integer(), year = integer())
  for (b in c("historical_polity", "constant_territory")) {
    out_0 <- whep::resolve_polity_lineage(nat_empty, support, basis = b)
    testthat::expect_identical(nrow(out_0), 0L)
    testthat::expect_true(all(
      c(
        "area_code",
        "year",
        "lineage_polity_code",
        "method_polity_lineage",
        "lineage_polity_name"
      ) %in%
        names(out_0)
    ))
  }

  # constant_territory permits edgeless polities and warns on unknown/NA areas.
  edgeless <- dplyr::mutate(whep::polities, predecessor = NA_character_)
  nat_ct <- tibble::tribble(
    ~area_code, ~year,
    185L,       1961L,
    99999L,     1961L
  )
  testthat::expect_warning(
    out_ct <- whep::resolve_polity_lineage(
      nat_ct,
      support,
      basis = "constant_territory",
      polities = edgeless
    ),
    class = "whep_lineage_unresolved"
  )
  testthat::expect_identical(
    out_ct$method_polity_lineage,
    c("constant_territory", "unresolved")
  )
  testthat::expect_true(is.na(out_ct$lineage_polity_name[[2L]]))

  # NA area_code and NA year stay in output as unresolved with warning.
  nat_na <- tibble::tribble(
    ~area_code,  ~year,
    185L,        1961L,
    NA_integer_, 1961L,
    185L,        NA_integer_
  )
  testthat::expect_warning(
    out_na <- whep::resolve_polity_lineage(nat_na, support),
    class = "whep_lineage_unresolved"
  )
  testthat::expect_identical(nrow(out_na), 3L)
  testthat::expect_identical(
    out_na$method_polity_lineage,
    c("predecessor", "unresolved", "unresolved")
  )
  testthat::expect_true(all(is.na(out_na$lineage_polity_code[c(2L, 3L)])))

  # Missing required column in polities aborts cleanly.
  pol_bad <- tibble::tibble(
    polity_code = "F228-1945-1991",
    polity_name = "USSR",
    start_year = 1945L,
    end_year = 1991L
  )
  testthat::expect_error(
    whep::resolve_polity_lineage(nat_multi[1L, ], support, polities = pol_bad),
    "predecessor"
  )

  # Routed part (PAK-WP-1949-1971) walks to its container (PAK-1949-1971).
  testthat::with_mocked_bindings(
    {
      out_pak <- whep::resolve_polity_lineage(
        tibble::tibble(area_code = 165L, year = 1961L),
        support
      )
      testthat::expect_identical(out_pak$lineage_polity_code, "PAK-1949-1971")
      testthat::expect_identical(out_pak$method_polity_lineage, "predecessor")
    },
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1L,
        area_code = 165L,
        year = 1961L,
        code = "PAK-WP-1949-1971"
      )
    },
    .package = "whep"
  )

  # Restricted provenance on support propagates under both bases; data.table
  # support is not mutated and leaks no .internal.selfref.
  sup_res <- whep::whep_carry_access(
    support,
    tibble::tibble(data_access = "restricted")
  )
  out_sr_h <- whep::resolve_polity_lineage(nat_multi[1L, ], sup_res)
  out_sr_c <- whep::resolve_polity_lineage(
    nat_multi[1L, ],
    sup_res,
    basis = "constant_territory"
  )
  testthat::expect_identical(whep::whep_data_access(out_sr_h), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_sr_c), "restricted")

  sup_dt <- data.table::as.data.table(support)
  sup_snap <- data.table::copy(sup_dt)
  out_dt_sup <- whep::resolve_polity_lineage(nat_multi[1L, ], sup_dt)
  testthat::expect_identical(sup_dt, sup_snap)
  testthat::expect_null(attr(out_dt_sup, ".internal.selfref", exact = TRUE))
})

# ---- Regression tests for mechanical fixes ----------------------------------

testthat::test_that(".check_lineage_support aborts cleanly when support has NA year bounds", {
  sup_na <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year,
    "BAD-1900-2000", NA_integer_, NA_integer_,
    "RUS-2014-2025", 2014L,       2025L
  )
  nat <- tibble::tibble(area_code = 185L, year = 1961L)

  testthat::expect_error(
    whep::resolve_polity_lineage(nat, sup_na),
    class = "whep_lineage_support_year"
  )

  # Half-NA bound also raises whep_lineage_support_year, never base if(NA).
  sup_half <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year,
    "BAD-1900-2000", 1900L,       NA_integer_,
    "RUS-2014-2025", 2014L,       2025L
  )
  testthat::expect_error(
    whep::resolve_polity_lineage(nat, sup_half),
    class = "whep_lineage_support_year"
  )

  # When another valid row covers the year, an NA-bound row does not break it.
  sup_ok <- dplyr::bind_rows(
    sup_na,
    tibble::tibble(
      polity_code = "F228-1945-1991",
      start_year = 1945L,
      end_year = 1991L
    )
  )
  out_ok <- whep::resolve_polity_lineage(nat, sup_ok)
  testthat::expect_identical(out_ok$lineage_polity_code, "F228-1945-1991")
})

testthat::test_that("resolve_polity_lineage propagates restricted provenance supplied via polities", {
  testthat::skip_if_not_installed("sf")
  pol_r <- whep::whep_carry_access(
    sf::st_drop_geometry(whep::polities),
    tibble::tibble(data_access = "restricted")
  )
  pol_sf_r <- whep::whep_carry_access(
    whep::polities,
    tibble::tibble(data_access = "restricted")
  )
  sup <- tibble::tibble(
    polity_code = "F228-1945-1991",
    start_year = 1945L,
    end_year = 1991L
  )
  nat <- tibble::tibble(area_code = 185L, year = 1961L)

  out_hist <- whep::resolve_polity_lineage(nat, sup, polities = pol_r)
  out_const <- whep::resolve_polity_lineage(
    nat,
    sup,
    basis = "constant_territory",
    polities = pol_r
  )
  out_sf <- whep::resolve_polity_lineage(nat, sup, polities = pol_sf_r)

  testthat::expect_identical(whep::whep_data_access(out_hist), "restricted")
  testthat::expect_s3_class(out_hist, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_const), "restricted")
  testthat::expect_s3_class(out_const, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_sf), "restricted")
})

testthat::test_that("resolve_polity_lineage strips .internal.selfref and avoids aliasing on data.table national", {
  nat_dt <- data.table::data.table(area_code = 185L, year = 1961L, val = 10)
  nat_snap <- data.table::copy(nat_dt)
  sup <- tibble::tibble(
    polity_code = "F228-1945-1991",
    start_year = 1945L,
    end_year = 1991L
  )

  out_h <- whep::resolve_polity_lineage(nat_dt, sup)
  out_c <- whep::resolve_polity_lineage(
    nat_dt,
    sup,
    basis = "constant_territory"
  )

  testthat::expect_identical(nat_dt, nat_snap)
  testthat::expect_s3_class(out_h, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_h))
  testthat::expect_null(attr(out_h, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(out_c, ".internal.selfref", exact = TRUE))

  # Post-call in-place mutation of caller DT must not alias returned tibbles.
  data.table::set(nat_dt, i = 1L, j = "val", value = -999)
  testthat::expect_equal(out_h$val, 10)
  testthat::expect_equal(out_c$val, 10)
})

testthat::test_that("resolve_polity_lineage never matches an NA anchor to an NA polity_code edge", {
  pol <- tibble::tribble(
    ~polity_code,    ~polity_name, ~start_year, ~end_year, ~predecessor,
    NA_character_,   "Bad",        1900L,       2025L,     "GOOD-1900-2025",
    "GOOD-1900-2025", "Good",      1900L,       2025L,     NA_character_
  )
  sup <- tibble::tibble(
    polity_code = "GOOD-1900-2025",
    start_year = 1900L,
    end_year = 2025L
  )

  edges <- whep:::.lineage_edges(pol)
  testthat::expect_false(anyNA(edges$code))
  testthat::expect_false(anyNA(edges$predecessor))

  # Direct .lineage_expand() guard even when given synthetic NA edges.
  pend_na <- tibble::tibble(
    pair_id = 1L,
    year = 1961L,
    code = NA_character_,
    depth = 0L,
    path = "0",
    via_aggregate = FALSE
  )
  edges_na <- tibble::tibble(
    code = NA_character_,
    predecessor = "GOOD-1900-2025",
    edge_rank = 1L,
    is_aggregate = FALSE
  )
  testthat::expect_identical(
    nrow(whep:::.lineage_expand(pend_na, edges_na)),
    0L
  )

  testthat::with_mocked_bindings(
    {
      testthat::expect_warning(
        out <- whep::resolve_polity_lineage(
          tibble::tibble(area_code = 1L, year = 1961L),
          sup,
          polities = pol
        ),
        class = "whep_lineage_unresolved"
      )
      testthat::expect_true(is.na(out$lineage_polity_code))
      testthat::expect_identical(out$method_polity_lineage, "unresolved")
    },
    .lineage_anchor_pairs = function(national) {
      tibble::tibble(
        pair_id = 1L,
        area_code = 1L,
        year = 1961L,
        code = NA_character_
      )
    },
    .package = "whep"
  )
})
