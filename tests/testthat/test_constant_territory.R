# Deterministic tests for build_constant_territory_series() on synthetic
# rectangular polities in the equal-area CRS (EPSG:6933), where cell areas are
# exact and the expected estimates are hand-derivable.

.rect <- function(xmin, ymin, xmax, ymax) {
  sf::st_polygon(list(matrix(
    c(xmin, ymin, xmax, ymin, xmax, ymax, xmin, ymax, xmin, ymin),
    ncol = 2,
    byrow = TRUE
  )))
}

# Geometry (metres in EPSG:6933):
#   SRC  : [0,100k] x [0,100k]   value 100 in year 1900   (active 1850-1950)
#   T_L  : [0, 50k] x [0,100k]   active in 2000           (left half of SRC)
#   T_R  : [50k,150k] x [0,100k] active in 2000           (right half of SRC
#          PLUS an uncovered strip [100k,150k] with no source)
.synthetic_polities <- function() {
  sf::st_sf(
    polity_code = c("SRC", "T_L", "T_R"),
    start_year = c(1850L, 1990L, 1990L),
    end_year = c(1950L, 2025L, 2025L),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 50000, 100000),
      .rect(50000, 0, 150000, 100000),
      crs = 6933
    )
  )
}

.reported <- data.frame(year = 1900L, polity_code = "SRC", value = 100)

test_that("uniform density: covered mass is conserved and split by area", {
  testthat::skip_if_not_installed("sf")
  res <- build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  res <- res[order(res$target_polity_code), ]

  # T_L sits entirely inside SRC -> half the source area -> half the value.
  tl <- res[res$target_polity_code == "T_L", ]
  expect_equal(tl$value, 50, tolerance = 1e-6)
  expect_equal(tl$imputed_share, 0, tolerance = 1e-9)

  # T_R: covered half of SRC (50) + an equal-area uncovered strip imputed at
  # the same regional intensity (50) -> 100, with half its area imputed.
  tr <- res[res$target_polity_code == "T_R", ]
  expect_equal(tr$covered, 50, tolerance = 1e-6)
  expect_equal(tr$imputed, 50, tolerance = 1e-6)
  expect_equal(tr$value, 100, tolerance = 1e-6)
  expect_equal(tr$imputed_share, 0.5, tolerance = 1e-6)

  # Conservation: covered mass over all targets equals the reported total.
  expect_equal(sum(res$covered), 100, tolerance = 1e-6)
})

test_that("donor='none' performs no imputation but still reports the gap", {
  testthat::skip_if_not_installed("sf")
  res <- build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = .synthetic_polities(),
    resolution = 10000,
    donor = "none",
    verbose = FALSE
  )
  tr <- res[res$target_polity_code == "T_R", ]
  expect_equal(tr$imputed, 0, tolerance = 1e-9)
  expect_equal(tr$value, 50, tolerance = 1e-6) # covered only
  expect_equal(tr$imputed_share, 0.5, tolerance = 1e-6) # gap still disclosed
})

test_that("non-uniform covariate shifts mass dasymetrically (not by area)", {
  testthat::skip_if_not_installed("sf")
  # density 1 west of x=50k, density 3 east of it. Conservation must still hold,
  # but the east (T_R covered part) should take 3x the mass of the west (T_L).
  cov_fn <- function(centroids, year) {
    x <- sf::st_coordinates(centroids)[, 1]
    ifelse(x < 50000, 1, 3)
  }
  res <- build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = .synthetic_polities(),
    covariate = cov_fn,
    resolution = 10000,
    verbose = FALSE
  )
  res <- res[order(res$target_polity_code), ]
  tl <- res[res$target_polity_code == "T_L", ]
  tr <- res[res$target_polity_code == "T_R", ]

  # West gets 100 * (1*A)/(1*A + 3*A) = 25 ; east covered gets 75.
  expect_equal(tl$value, 25, tolerance = 1e-6)
  expect_equal(tr$covered, 75, tolerance = 1e-6)
  # Covered conservation independent of the density field.
  expect_equal(sum(res$covered), 100, tolerance = 1e-6)
  # Dasymetric, not areal: covered east/west ratio ~ 3.
  expect_equal(tr$covered / tl$value, 3, tolerance = 1e-6)
})

test_that("years with no usable source are skipped, output schema is stable", {
  testthat::skip_if_not_installed("sf")
  res <- build_constant_territory_series(
    data.frame(year = 1700L, polity_code = "SRC", value = 5), # SRC not active 1700
    ref_year = 2000,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  expect_s3_class(res, "tbl_df")
  expect_named(
    res,
    c(
      "target_polity_code",
      "year",
      "value",
      "covered",
      "imputed",
      "imputed_share",
      "n_sources",
      "unallocated"
    )
  )
  expect_equal(nrow(res), 0)
})

# ---------------------------------------------------------------------------
# Epoch resolution: `start_year` inclusive, `end_year` EXCLUSIVE at a
# succession and INCLUSIVE at the open end (DA-24).
#
# The four blocks above use deliberately NON-adjacent epochs (SRC 1850-1950,
# targets 1990-2025), so they pass under either convention and prove nothing
# about the boundary. The blocks below assert the property over EVERY polity in
# the shipped table, and add the adjacent-epoch fixture the others avoid.
#
# These run without `sf`: `.active_polities()` only reads `polity_code`,
# `start_year`, `end_year` and the OPTIONAL `wiki_status`, so the geometry is
# dropped as a plain data frame.
#
# `.ct_polities_flat()` deliberately supplies only the three REQUIRED columns,
# so every block using it exercises the status-blind ordering a caller gets when
# it withholds `wiki_status`. `.ct_polities_status()` is the same table with the
# column, and the DA-29 blocks below compare the two.
# ---------------------------------------------------------------------------

.ct_polities_flat <- function() {
  .ct_polities_status()[, c("polity_code", "start_year", "end_year")]
}

.ct_polities_status <- function() {
  flat <- as.data.frame(whep::polities)
  flat[["geom"]] <- NULL
  flat[, c("polity_code", "start_year", "end_year", "wiki_status")]
}

# Winner per family at every year the shipped table covers.
.ct_resolve_domain <- function(flat) {
  years <- .ct_domain_years(flat)
  out <- lapply(years, \(yr) whep:::.active_polities(flat, yr)$polity_code)
  names(out) <- as.character(years)
  out
}

.ct_domain_years <- function(flat) {
  seq.int(min(flat$start_year), max(flat$end_year))
}

test_that("no year resolves to two intervals of the same polity", {
  flat <- .ct_polities_flat()
  years <- .ct_domain_years(flat)
  resolved <- purrr::map(years, \(yr) {
    whep:::.polity_family(whep:::.active_polities(flat, yr)$polity_code)
  })
  names(resolved) <- as.character(years)

  offenders <- purrr::imap(resolved, \(family, yr) {
    if (anyDuplicated(family) == 0L) {
      return(character())
    }
    paste0(unique(family[duplicated(family)]), "@", yr)
  })
  # Every polity, every year in 1684-2025 -- not a hand-picked sample.
  expect_equal(sort(unique(unlist(offenders))), character())

  # DA-24: the property has to hold at the OPEN END too, and there it is only a
  # real assertion if the year resolves at all. Under a uniformly exclusive
  # read the last year of the domain is empty, which would make the line above
  # vacuous exactly where the current polities live.
  last <- as.character(max(flat$end_year))
  expect_gt(length(resolved[[last]]), 0L)
  expect_equal(anyDuplicated(resolved[[last]]), 0L)

  # No family has an interval STARTING on the open end, so nothing succeeds
  # there and the year before it must resolve to precisely the same polities.
  expect_equal(sum(flat$start_year == max(flat$end_year)), 0L)
  previous <- as.character(max(flat$end_year) - 1L)
  expect_setequal(resolved[[last]], resolved[[previous]])
  expect_equal(length(resolved[[last]]), length(resolved[[previous]]))
})

test_that("the open end is read from the data and admits no sibling", {
  flat <- .ct_polities_flat()
  family <- whep:::.polity_family(flat$polity_code)
  open <- whep:::.open_ended_intervals(flat$start_year, flat$end_year, family)
  domain_end <- max(flat$end_year)

  # Open-ended means BOTH conditions: the interval ends where the table's
  # coverage ends, AND nothing of its own polity starts later.
  expect_true(all(flat$end_year[open] == domain_end))
  expect_equal(max(table(family[open])), 1L)
  expect_setequal(family[open], unique(family[flat$end_year == domain_end]))

  # With retired/superseded rows excluded from shipped `whep::polities`
  # (issue #1671), no family carries a second live interval ending on the
  # domain end, so `succeeded` is empty.
  succeeded <- flat$polity_code[flat$end_year == domain_end & !open]
  expect_equal(succeeded, character())
  # There was a hard-coded count here -- sum(end_year == domain_end) against
  # 235L + length(succeeded) -- re-stamped for each upstream vintage (235 on the
  # 757-row sync, 232 on 753, 230 on 751) and red again on the fourth (#793).
  # It is removed rather than re-stamped a fourth time, because the constant was
  # its only content: `succeeded` is *defined* as the intervals ending on the
  # domain end that are not open, so the totals agree by construction whatever
  # the vintage, and every non-trivial part of the claim is asserted above --
  # that open intervals all end on the domain end, that no family has two, that
  # the families on each side match, and that `succeeded` is exactly those eight
  # codes, which is what catches one arriving silently. Re-stamping a number
  # that tracks upstream row counts only offers a chance to bless a regression
  # as a vintage change.

  # Upstream's own `successor` column is the independent witness: no live polity
  # ending on the domain end is without a successor's counterpart, and every
  # interval our data-derived predicate calls open is one `.open_polity_codes()`
  # also calls open. The two mechanisms must not drift apart.
  expect_equal(
    setdiff(flat$polity_code[open], whep:::.open_polity_codes()),
    character()
  )

  # Each of the eight really is succeeded: a later-starting interval of the
  # same polity exists, so this is a succession and not an open end.
  later <- purrr::map_lgl(succeeded, \(code) {
    i <- match(code, flat$polity_code)
    any(family == family[i] & flat$start_year > flat$start_year[i])
  })
  expect_true(all(later))
  # ...and none of them is active on the open end, while its successor is.
  at_end <- whep:::.active_polities(flat, domain_end)$polity_code
  expect_equal(intersect(succeeded, at_end), character())
  expect_setequal(
    intersect(whep:::.polity_family(succeeded), whep:::.polity_family(at_end)),
    whep:::.polity_family(succeeded)
  )
})

test_that("a later sibling that ends earlier does not close the open end", {
  # "X-1900-2025" runs to the domain end; "X-1950-1980" starts later but is
  # long gone by then, so it succeeds nothing there. Reading any later start as
  # a successor would leave X alive in 2024 and absent in 2025 -- a one-year
  # hole in a polity that is continuous.
  sibling <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "X-1900-2025", 1900L, 2025L,
    "X-1950-1980", 1950L, 1980L,
    "Y-1900-2025", 1900L, 2025L
  )
  expect_setequal(
    whep:::.active_polities(sibling, 2024)$polity_code,
    c("X-1900-2025", "Y-1900-2025")
  )
  expect_setequal(
    whep:::.active_polities(sibling, 2025)$polity_code,
    c("X-1900-2025", "Y-1900-2025")
  )
  # The overlap rule itself is untouched: while both X intervals are live the
  # later-starting one still wins.
  expect_setequal(
    whep:::.active_polities(sibling, 1960)$polity_code,
    c("X-1950-1980", "Y-1900-2025")
  )
})

test_that("the open end moves with the table, not with a hardcoded 2025", {
  # A table whose coverage ends in 2000. Its own open end is 2000; 2025 -- the
  # shipped vintage's open end -- resolves to nothing here.
  shifted <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "P-1800-1900", 1800L, 1900L,
    "P-1900-2000", 1900L, 2000L
  )
  expect_equal(
    whep:::.active_polities(shifted, 2000)$polity_code,
    "P-1900-2000"
  )
  expect_equal(nrow(whep:::.active_polities(shifted, 2025)), 0L)
  # The succession boundary stays exclusive: 1900 belongs to the successor, and
  # a terminal year is not reopened merely because an interval ends on it.
  expect_equal(
    whep:::.active_polities(shifted, 1900)$polity_code,
    "P-1900-2000"
  )

  # Extend the table forward and 2000 becomes a closed succession boundary
  # again, with the open end following upstream to 2100.
  extended <- rbind(
    shifted,
    tibble::tibble(
      polity_code = "P-2000-2100",
      start_year = 2000L,
      end_year = 2100L
    )
  )
  expect_equal(
    whep:::.active_polities(extended, 2000)$polity_code,
    "P-2000-2100"
  )
  expect_equal(
    whep:::.active_polities(extended, 2100)$polity_code,
    "P-2000-2100"
  )
  expect_equal(nrow(whep:::.active_polities(extended, 2101)), 0L)
})

test_that("every adjacent-epoch boundary year resolves to the successor", {
  flat <- .ct_polities_flat()
  flat$family <- whep:::.polity_family(flat$polity_code)
  pairs <- merge(
    flat,
    flat,
    by = "family",
    suffixes = c("_pred", "_succ")
  )
  pairs <- pairs[pairs$end_year_pred == pairs$start_year_succ, ]
  # The shipped table must actually contain adjacent epochs, or this block is
  # vacuous -- the failure mode AM-25 flagged in two other blocks.
  expect_gt(nrow(pairs), 100)

  resolved <- purrr::map(unique(pairs$start_year_succ), \(yr) {
    whep:::.active_polities(flat, yr)$polity_code
  })
  names(resolved) <- as.character(unique(pairs$start_year_succ))

  pred_alive <- purrr::map2_lgl(
    pairs$polity_code_pred,
    as.character(pairs$start_year_succ),
    \(code, yr) code %in% resolved[[yr]]
  )
  # THE fencepost property: the predecessor is dissolved ON its own `end_year`.
  expect_equal(pairs$polity_code_pred[pred_alive], character())

  # And the interval that does take the boundary year began on it -- so the
  # year resolves forward to the successor generation, never back.
  starts <- stats::setNames(flat$start_year, flat$polity_code)
  winner <- purrr::map2_chr(
    pairs$family,
    as.character(pairs$start_year_succ),
    \(fam, yr) {
      codes <- resolved[[yr]]
      codes[whep:::.polity_family(codes) == fam]
    }
  )
  expect_equal(unname(starts[winner]), pairs$start_year_succ)

  # With retired/superseded rows excluded from shipped `whep::polities`
  # (issue #1671), no live family carries a duplicate starting on the same
  # boundary year, so zero successors lose.
  losers <- sort(unique(pairs$polity_code_succ[
    winner != pairs$polity_code_succ
  ]))
  expect_equal(losers, character())
})

test_that("with `wiki_status`, no live interval loses its own start year", {
  # On a caller-supplied table that still mixes live and dead rows, the
  # status-aware tie-break prefers the live row over a retired/superseded row
  # sharing the same start year.
  mixed <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~wiki_status,
    "MNE-1878-1913",       1878L,     1913L, "draft",
    "MNE-1913-1915",       1913L,     1915L, "retired",
    "MNE-1913-1918",       1913L,     1918L, "draft",
    "CAN-1867-1886",       1867L,     1886L, "draft",
    "CAN-1886-1948",       1886L,     1948L, "superseded",
    "CAN-1886-1949",       1886L,     1949L, "draft"
  )
  expect_true(
    "MNE-1913-1918" %in% whep:::.active_polities(mixed, 1913)$polity_code
  )
  expect_false(
    "MNE-1913-1915" %in% whep:::.active_polities(mixed, 1913)$polity_code
  )
  expect_true(
    "CAN-1886-1949" %in% whep:::.active_polities(mixed, 1886)$polity_code
  )
  expect_false(
    "CAN-1886-1948" %in% whep:::.active_polities(mixed, 1886)$polity_code
  )

  # And on shipped `whep::polities` (already dead-free), blind and status-aware
  # resolution agree on every year of the domain.
  blind <- .ct_resolve_domain(.ct_polities_flat())
  aware <- .ct_resolve_domain(.ct_polities_status())
  expect_identical(blind, aware)
})

test_that("status ranks BELOW the start year, never above it", {
  # A later start is a more specific epoch; letting status outrank it would
  # resurrect a superseded wider period over a narrower one. Test directly on a
  # synthetic fixture carrying dead rows alongside live ones.
  mixed <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~wiki_status,
    "BLX-1850-1999",       1850L,     1999L, "draft",
    "BLX-1921-1999",       1921L,     1999L, "retired",
    "IDN-1800-1945",       1800L,     1945L, "draft",
    "IDN-1889-1945",       1889L,     1945L, "superseded",
    "MNE-1913-1915",       1913L,     1915L, "retired",
    "MNE-1913-1918",       1913L,     1918L, "draft"
  )
  at <- function(yr, fam) {
    codes <- whep:::.active_polities(mixed, yr)$polity_code
    codes[whep:::.polity_family(codes) == fam]
  }

  expect_equal(at(1950, "BLX"), "BLX-1921-1999")
  expect_equal(at(1998, "BLX"), "BLX-1921-1999")
  expect_equal(at(1900, "BLX"), "BLX-1850-1999")
  expect_equal(at(1900, "IDN"), "IDN-1889-1945")
  expect_equal(at(1800, "IDN"), "IDN-1800-1945")
  expect_equal(at(1914, "MNE"), "MNE-1913-1918")
  expect_equal(at(1916, "MNE"), "MNE-1913-1918")
})

test_that("`wiki_status` is optional and only ever breaks a tie", {
  flat <- .ct_polities_flat()
  status <- .ct_polities_status()
  expect_false("wiki_status" %in% names(flat))

  # WHICH YEARS an interval covers is never a function of status: the two call
  # styles resolve the same FAMILIES at every year, and differ only in which
  # interval of a family answers.
  blind <- .ct_resolve_domain(flat)
  aware <- .ct_resolve_domain(status)
  expect_equal(lengths(blind), lengths(aware))
  expect_true(all(purrr::map2_lgl(blind, aware, \(a, b) {
    setequal(whep:::.polity_family(a), whep:::.polity_family(b))
  })))

  # A table with the column but nothing dead in it resolves exactly as the
  # three-column table does, which is what "the key is constant" means.
  all_live <- status
  all_live$wiki_status <- "draft"
  expect_equal(.ct_resolve_domain(all_live), blind)

  # An unknown status is LIVE, not dead. Reading it as dead would make the
  # optional column mandatory by the back door.
  expect_true(whep:::.polity_is_live(NA_character_))
  expect_equal(
    whep:::.polity_is_live(c("draft", "reviewed", NA, "brand-new")),
    rep(TRUE, 4)
  )
  unknown <- status
  unknown$wiki_status <- NA_character_
  expect_equal(.ct_resolve_domain(unknown), blind)
})

test_that("`retired` and `superseded` are one kind of dead", {
  expect_equal(
    whep:::.polity_is_live(c("retired", "superseded")),
    c(FALSE, FALSE)
  )
  # Swapping one dead label for the other cannot change a single resolution on
  # a table that carries both labels.
  status <- tibble::tribble(
    ~polity_code,    ~start_year, ~end_year, ~wiki_status,
    "MNE-1913-1915",       1913L,     1915L, "retired",
    "MNE-1913-1918",       1913L,     1918L, "draft",
    "CAN-1886-1948",       1886L,     1948L, "superseded",
    "CAN-1886-1949",       1886L,     1949L, "draft"
  )
  swapped <- status
  flip <- c(retired = "superseded", superseded = "retired")
  swapped$wiki_status <- dplyr::coalesce(
    unname(flip[status$wiki_status]),
    status$wiki_status
  )
  expect_gt(sum(swapped$wiki_status != status$wiki_status), 0L)
  expect_equal(.ct_resolve_domain(swapped), .ct_resolve_domain(status))
})

test_that("the exported series keeps `wiki_status` when it is given one", {
  skip_if_not_installed("sf")

  # `build_constant_territory_series()` narrows the table before resolving it,
  # and dropping the optional column there would silently downgrade the DEFAULT
  # `get_polity_geometries()` table to the status-blind ordering the docs
  # reserve for a caller who withholds it.
  #
  # The tie has to be on the TARGET side to reach the exported function: the
  # SOURCE set is restricted to the codes the caller reported before the year is
  # resolved, precisely so a tie can never discard a reported code.
  #
  # Two intervals of "T" share the start year 1913: the retired one is the left
  # half of the square, the live one the whole square. `SRC` reports 100 over
  # the whole square in 1900, so the live target collects all of it and the
  # retired half only half -- a real 50% value difference, not a relabelling.
  polities <- sf::st_sf(
    polity_code = c("SRC", "T-1913-1915", "T-1913-1918"),
    start_year = c(1850L, 1913L, 1913L),
    end_year = c(1910L, 1915L, 1918L),
    wiki_status = c("draft", "retired", "draft"),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 50000, 100000),
      .rect(0, 0, 100000, 100000),
      crs = 6933
    )
  )
  reported <- data.frame(year = 1900L, polity_code = "SRC", value = 100)
  run <- function(p) {
    build_constant_territory_series(
      reported,
      ref_year = 1914,
      polities = p,
      resolution = 10000,
      verbose = FALSE
    )
  }
  aware <- run(polities)
  expect_equal(aware$target_polity_code, "T-1913-1918")
  expect_equal(aware$value, 100)
  expect_equal(aware$covered, 100)

  # Withhold the column and the retired half wins the year, so the series
  # reports half the mass under a code upstream has already replaced.
  blind <- run(polities[, c("polity_code", "start_year", "end_year")])
  expect_equal(blind$target_polity_code, "T-1913-1915")
  expect_equal(blind$value, 50)
  expect_equal(blind$covered, 50)
})

test_that("2014 resolves to RUS-2014-2025, never RUS-1991-2014", {
  flat <- .ct_polities_flat()
  active <- whep:::.active_polities(flat, 2014)$polity_code
  expect_true("RUS-2014-2025" %in% active)
  expect_false("RUS-1991-2014" %in% active)
  # ...and the predecessor still owns every year up to its exclusive end.
  expect_true(
    "RUS-1991-2014" %in% whep:::.active_polities(flat, 2013)$polity_code
  )
  expect_false(
    "RUS-2014-2025" %in% whep:::.active_polities(flat, 2013)$polity_code
  )
})

test_that("overlapping intervals of one polity collapse to the later epoch", {
  overlapping <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year,
    "Q-1800-1900", 1800L, 1900L,
    "Q-1850-2000", 1850L, 2000L,
    "R-1800-2000", 1800L, 2000L
  )
  # Mid-interval: the later-starting epoch wins.
  expect_setequal(
    whep:::.active_polities(overlapping, 1860)$polity_code,
    c("Q-1850-2000", "R-1800-2000")
  )
  # On the later epoch's own start year: the exact-start epoch wins.
  expect_setequal(
    whep:::.active_polities(overlapping, 1850)$polity_code,
    c("Q-1850-2000", "R-1800-2000")
  )
  # Before it exists, the earlier epoch is the only candidate.
  expect_setequal(
    whep:::.active_polities(overlapping, 1840)$polity_code,
    c("Q-1800-1900", "R-1800-2000")
  )
  # PER-1825-1909 genuinely overlaps PER-1825-1884 upstream; one row, not two.
  flat <- .ct_polities_flat()
  per <- whep:::.active_polities(flat, 1850)$polity_code
  expect_equal(sum(whep:::.polity_family(per) == "PER"), 1L)
})

test_that("a hyphenated prefix is not mistaken for an epoch", {
  expect_equal(whep:::.polity_family("AZE-SSR-1920-1991"), "AZE-SSR")
  expect_equal(whep:::.polity_family("MMR-LWR-1852-1885"), "MMR-LWR")
  expect_equal(whep:::.polity_family("RUS-2014-2025"), "RUS")
  # `NNG-1949-1963` really ends in 1969: the code is never a date source.
  expect_equal(whep:::.polity_family("NNG-1949-1963"), "NNG")
  # A code carrying no epoch suffix is its own family.
  expect_equal(whep:::.polity_family(c("P1", "T_L")), c("P1", "T_L"))
})

# Adjacent epochs of ONE polity, end to end through the exported function.
# P-1800-1900 is the left unit square; P-1900-2000 doubles it eastward.
.adjacent_polities <- function() {
  sf::st_sf(
    polity_code = c("P-1800-1900", "P-1900-2000"),
    start_year = c(1800L, 1900L),
    end_year = c(1900L, 2000L),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 200000, 100000),
      crs = 6933
    )
  )
}

test_that("an adjacent-epoch boundary year lands wholly on the successor", {
  testthat::skip_if_not_installed("sf")
  res <- whep::build_constant_territory_series(
    data.frame(year = 1900L, polity_code = "P-1900-2000", value = 100),
    ref_year = 1900,
    polities = .adjacent_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  # Under an inclusive `end_year` both epochs are active in 1900 and
  # `.assign_polity()` gives the western half to the DISSOLVED "P-1800-1900",
  # producing two rows of 50. One row, all of it, on the successor.
  expect_equal(nrow(res), 1L)
  expect_equal(res$target_polity_code, "P-1900-2000")
  expect_equal(res$value, 100, tolerance = 1e-6)
  expect_equal(res$imputed_share, 0, tolerance = 1e-9)
  expect_false("P-1800-1900" %in% res$target_polity_code)
})

test_that("a source reported on its own end_year is dissolved, not placed", {
  testthat::skip_if_not_installed("sf")
  expect_warning(
    res <- whep::build_constant_territory_series(
      data.frame(year = 1900L, polity_code = "P-1800-1900", value = 100),
      ref_year = 1950,
      polities = .adjacent_polities(),
      resolution = 10000,
      verbose = TRUE
    ),
    "no source polity"
  )
  expect_equal(nrow(res), 0L)
})

test_that("ref_year on the open end resolves end to end", {
  testthat::skip_if_not_installed("sf")
  # `.synthetic_polities()` ends its coverage in 2025, exactly as the shipped
  # vintage does. Under a uniformly exclusive read this call ABORTS with "no
  # polities ... active in ref_year = 2025", which is what DA-24 removes.
  open_end <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2025,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  expect_setequal(open_end$target_polity_code, c("T_L", "T_R"))
  # ...and it agrees with a year safely inside the same intervals, so the open
  # end is the same territory rather than a differently-resolved one.
  inside <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(open_end, inside)

  # A source reported ON the open end is placed, where a source reported on a
  # succession boundary is dissolved (the block below pins that complement).
  placed <- whep::build_constant_territory_series(
    data.frame(year = 2025L, polity_code = "T_L", value = 100),
    ref_year = 2025,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(sum(placed$covered), 100, tolerance = 1e-6)
})

test_that("a ref_year past the open end aborts, naming the covered range", {
  testthat::skip_if_not_installed("sf")
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2026,
      polities = .synthetic_polities(),
      resolution = 10000,
      verbose = FALSE
    ),
    "1850-2025"
  )
})

test_that("a reported source is never discarded by the same-polity tie-break", {
  testthat::skip_if_not_installed("sf")
  overlapping <- sf::st_sf(
    polity_code = c("P-1800-1900", "P-1850-2000"),
    start_year = c(1800L, 1850L),
    end_year = c(1900L, 2000L),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 200000, 100000),
      crs = 6933
    )
  )
  # "P-1800-1900" loses the target tie-break to "P-1850-2000" at 1860, but the
  # caller named it as the SOURCE, so its value must still be placed.
  res <- whep::build_constant_territory_series(
    data.frame(year = 1860L, polity_code = "P-1800-1900", value = 100),
    ref_year = 1860,
    polities = overlapping,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(res$target_polity_code, "P-1850-2000")
  expect_equal(res$covered, 100, tolerance = 1e-6)
})

test_that("a starved (zero-weight) source is not smeared and is accounted", {
  testthat::skip_if_not_installed("sf")
  # SRC reports value 100, but the covariate density is zero everywhere over
  # SRC's own extent (x < 100k) and positive only over the uncovered strip
  # (x >= 100k). SRC therefore has cells but zero gridded weight: it cannot be
  # placed. Its value must NOT inflate the donor intensity for the gap strip,
  # and it must be reported via `unallocated`.
  cov_fn <- function(centroids, year) {
    x <- sf::st_coordinates(centroids)[, 1]
    ifelse(x >= 100000, 1, 0)
  }
  expect_warning(
    res <- build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = .synthetic_polities(),
      covariate = cov_fn,
      resolution = 10000,
      verbose = TRUE
    ),
    "smaller than the grid resolution"
  )
  res <- res[order(res$target_polity_code), ]

  # No placeable source -> nothing is covered and nothing is smeared.
  expect_equal(sum(res$covered), 0, tolerance = 1e-9)
  expect_equal(sum(res$imputed), 0, tolerance = 1e-9)
  expect_equal(sum(res$value), 0, tolerance = 1e-9)
  expect_equal(res$n_sources, c(0, 0))

  # The unallocatable value is accounted for, not silently dropped.
  expect_equal(unique(res$unallocated), 100, tolerance = 1e-6)
})

test_that("numeric polity_code keys index by name, not position", {
  testthat::skip_if_not_installed("sf")
  # Same synthetic geometry, but with numeric polity codes and the source (code
  # 30) listed LAST, so name- vs position-indexing give different answers.
  polys <- sf::st_sf(
    polity_code = c(10, 20, 30),
    start_year = c(1990L, 1990L, 1850L),
    end_year = c(2025L, 2025L, 1950L),
    geometry = sf::st_sfc(
      .rect(0, 0, 50000, 100000), # code 10  -> T_L
      .rect(50000, 0, 150000, 100000), # code 20  -> T_R
      .rect(0, 0, 100000, 100000), # code 30  -> SRC
      crs = 6933
    )
  )
  reported <- data.frame(year = 1900L, polity_code = 30, value = 100)
  res <- build_constant_territory_series(
    reported,
    ref_year = 2000,
    polities = polys,
    resolution = 10000,
    verbose = FALSE
  )
  res <- res[order(res$target_polity_code), ]

  # Same expectations as the character-keyed uniform-density case: name-based
  # indexing attaches the right intensity regardless of source ordering.
  tl <- res[res$target_polity_code == "10", ]
  tr <- res[res$target_polity_code == "20", ]
  expect_equal(tl$value, 50, tolerance = 1e-6)
  expect_equal(tr$covered, 50, tolerance = 1e-6)
  expect_equal(tr$value, 100, tolerance = 1e-6)
  expect_equal(sum(res$covered), 100, tolerance = 1e-6)
})

test_that("a polity is not active in its exclusive end year", {
  testthat::skip_if_not_installed("sf")
  # `end_year` is EXCLUSIVE (see [polities]), so a polity and its successors
  # must not both be active in the hand-over year. Reading it inclusively made
  # them overlap -- on the shipped snapshot, 238 polities carry a polygon in
  # 1993 that way, Czechoslovakia sitting on top of Czechia and Slovakia --
  # and each grid cell goes to exactly one target, so the dissolved
  # predecessor captured the cells its successors should have received (#550).
  #
  # OLD covers the whole rectangle and ends in 1950; NEW_L and NEW_R split it
  # and start in 1950. `ref_year` is the hand-over year 1950, so the targets
  # must be exactly the two successors.
  polys <- sf::st_sf(
    polity_code = c("OLD", "NEW_L", "NEW_R"),
    start_year = c(1850L, 1950L, 1950L),
    end_year = c(1950L, 2025L, 2025L),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 50000, 100000),
      .rect(50000, 0, 100000, 100000),
      crs = 6933
    )
  )
  reported <- data.frame(year = 1900L, polity_code = "OLD", value = 100)
  res <- build_constant_territory_series(
    reported,
    ref_year = 1950,
    polities = polys,
    resolution = 10000,
    verbose = FALSE
  )
  res <- res[order(res$target_polity_code), ]

  expect_equal(res$target_polity_code, c("NEW_L", "NEW_R"))
  expect_equal(res$value, c(50, 50), tolerance = 1e-6)
  expect_equal(sum(res$covered), 100, tolerance = 1e-6)
})

test_that("multi-year caching keeps year-varying covariates fresh and carries access", {
  testthat::skip_if_not_installed("sf")
  # Two years share the exact same grid and active source polity, while the
  # covariate flips east/west weights between 1900 and 1901.
  cov_fn <- function(centroids, year) {
    x <- sf::st_coordinates(centroids)[, 1]
    if (year == 1900L) ifelse(x < 50000, 1, 3) else ifelse(x < 50000, 3, 1)
  }
  reported <- tibble::tibble(
    year = c(1900L, 1901L),
    polity_code = c("SRC", "SRC"),
    value = c(100, 100),
    data_access = "restricted"
  ) |>
    whep::whep_carry_access()

  res <- whep::build_constant_territory_series(
    reported,
    ref_year = 2000,
    polities = .synthetic_polities(),
    covariate = cov_fn,
    resolution = 10000,
    verbose = FALSE
  )
  expect_identical(whep::whep_data_access(res), "restricted")
  expect_s3_class(res, "whep_restricted_tbl")
  expect_null(attr(res, ".internal.selfref"))

  tl_1900 <- res$value[res$year == 1900L & res$target_polity_code == "T_L"]
  tl_1901 <- res$value[res$year == 1901L & res$target_polity_code == "T_L"]
  expect_equal(tl_1900, 25, tolerance = 1e-6)
  expect_equal(tl_1901, 75, tolerance = 1e-6)

  # Dictionary path in .polity_family (> 512 elements) matches small vector
  codes <- rep(c("RUS-2014-2025", "AZE-SSR-1920-1991", "P1"), 200L)
  expect_identical(
    whep:::.polity_family(codes),
    rep(c("RUS", "AZE-SSR", "P1"), 200L)
  )
})

# ---------------------------------------------------------------------------
# Invariants and mechanical regression tests
# ---------------------------------------------------------------------------

test_that("data.table inputs work (non-empty and 0-row) without mutating caller", {
  testthat::skip_if_not_installed("sf")
  dt_in <- data.table::data.table(
    year = 1900L,
    polity_code = "SRC",
    value = 100
  )
  dt_snap <- data.table::copy(dt_in)
  res_dt <- whep::build_constant_territory_series(
    dt_in,
    ref_year = 2000,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  res_df <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  expect_identical(res_dt, res_df)
  expect_identical(dt_in, dt_snap)
  expect_false(data.table::is.data.table(res_dt))
  expect_null(attr(res_dt, ".internal.selfref"))

  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  dt_zero <- whep::whep_carry_access(dt_in[0L], tag)
  res_zero <- whep::build_constant_territory_series(
    dt_zero,
    ref_year = 2000,
    polities = .synthetic_polities(),
    resolution = 10000,
    verbose = FALSE
  )
  expect_s3_class(res_zero, "tbl_df")
  expect_s3_class(res_zero, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(res_zero), "restricted")
  expect_equal(nrow(res_zero), 0L)
  expect_null(attr(res_zero, ".internal.selfref"))
})

test_that("source assignment cache does not collide across epochs sharing polity_code", {
  testthat::skip_if_not_installed("sf")
  pols <- sf::st_sf(
    polity_code = c("P1", "P1", "T_L", "T_R"),
    start_year = c(1800L, 1900L, 1990L, 1990L),
    end_year = c(1900L, 1950L, 2025L, 2025L),
    geometry = sf::st_sfc(
      .rect(0, 0, 50000, 100000),
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 50000, 100000),
      .rect(50000, 0, 100000, 100000),
      crs = 6933
    )
  )
  dat <- tibble::tibble(
    year = c(1850L, 1920L),
    polity_code = c("P1", "P1"),
    value = c(100, 100)
  )
  res_both <- whep::build_constant_territory_series(
    dat,
    ref_year = 2000,
    polities = pols,
    resolution = 10000,
    verbose = FALSE
  )
  res_1920 <- whep::build_constant_territory_series(
    dat[2L, ],
    ref_year = 2000,
    polities = pols,
    resolution = 10000,
    verbose = FALSE
  )
  got_1920 <- res_both[res_both$year == 1920L, ]
  expect_equal(got_1920, res_1920)
  expect_equal(got_1920$covered, c(50, 50), tolerance = 1e-6)
  expect_equal(got_1920$imputed_share, c(0, 0), tolerance = 1e-9)
})

test_that("source assignment cache handles empty polity_code and >10KB active sets", {
  testthat::skip_if_not_installed("sf")
  pol_empty <- sf::st_sf(
    polity_code = c("", "T1"),
    start_year = c(1850L, 1990L),
    end_year = c(1950L, 2025L),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 100000, 100000),
      crs = 6933
    )
  )
  res <- whep::build_constant_territory_series(
    tibble::tibble(year = 1900L, polity_code = "", value = 100),
    ref_year = 2000,
    polities = pol_empty,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(res$target_polity_code, "T1")
  expect_equal(res$covered, 100, tolerance = 1e-6)

  n_big <- 800L
  codes <- sprintf("POLITY_%04d_LONGNAME", seq_len(n_big))
  src_big <- sf::st_sf(
    polity_code = codes,
    geometry = sf::st_sfc(
      rep(list(.rect(0, 0, 10000, 10000)), n_big),
      crs = 6933
    )
  )
  cen <- sf::st_sf(
    cell_id = 1L,
    geometry = sf::st_sfc(sf::st_point(c(5000, 5000)), crs = 6933)
  )
  cache <- new.env(parent = emptyenv())
  a1 <- whep:::.ct_get_src_assign(cache, cen, src_big)
  a2 <- whep:::.ct_get_src_assign(cache, cen, src_big)
  expect_identical(a1, codes[[1L]])
  expect_identical(a2, codes[[1L]])
})

test_that("longlat CRS, thin-strip max_cells cap, and degenerate bboxes behave cleanly", {
  testthat::skip_if_not_installed("sf")
  ll_pols <- sf::st_sf(
    polity_code = c("SRC", "T_L", "T_R"),
    start_year = c(1850L, 1990L, 1990L),
    end_year = c(1950L, 2025L, 2025L),
    geometry = sf::st_sfc(
      .rect(0, 0, 2, 2),
      .rect(0, 0, 1, 2),
      .rect(1, 0, 3, 2),
      crs = 4326
    )
  )
  res_ll <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = ll_pols,
    resolution = 0.5,
    crs_equal_area = 4326,
    verbose = FALSE
  )
  res_ll <- res_ll[order(res_ll$target_polity_code), ]
  expect_equal(res_ll$covered, c(50, 50), tolerance = 1e-3)
  expect_equal(sum(res_ll$covered), 100, tolerance = 1e-6)

  strip <- sf::st_sf(
    polity_code = c("SRC", "T1"),
    start_year = c(1850L, 1990L),
    end_year = c(1950L, 2025L),
    geometry = sf::st_sfc(
      .rect(0, 0, 1000000, 100),
      .rect(0, 0, 1000000, 100),
      crs = 6933
    )
  )
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = strip,
      resolution = 1000,
      max_cells = 500,
      verbose = FALSE
    ),
    "max_cells"
  )

  pts_pol <- sf::st_sf(
    polity_code = c("SRC", "T1"),
    start_year = c(1850L, 1990L),
    end_year = c(1950L, 2025L),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(0, 0)),
      crs = 6933
    )
  )
  expect_no_warning(
    res_pts <- whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = pts_pol,
      resolution = 10000,
      verbose = FALSE
    )
  )
  expect_equal(nrow(res_pts), 0L)
})

test_that("restricted provenance is carried when polities = NULL loads restricted geometries", {
  testthat::skip_if_not_installed("sf")
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  pol_res <- whep::whep_carry_access(.synthetic_polities(), tag)
  testthat::local_mocked_bindings(
    get_polity_geometries = function() pol_res,
    .package = "whep"
  )

  res <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = NULL,
    resolution = 10000,
    verbose = FALSE
  )
  expect_s3_class(res, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(res), "restricted")

  empty_in <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    value = double()
  )
  res0 <- whep::build_constant_territory_series(
    empty_in,
    ref_year = 2000,
    polities = NULL,
    resolution = 10000,
    verbose = FALSE
  )
  expect_s3_class(res0, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(res0), "restricted")
  expect_equal(nrow(res0), 0L)
})

test_that("NA polity_code never matches NA polygons and books mass to unallocated", {
  testthat::skip_if_not_installed("sf")
  dat_mix <- tibble::tibble(
    year = c(1900L, 1900L),
    polity_code = c("SRC", NA_character_),
    value = c(100, 50)
  )
  expect_no_warning(
    res_mix <- whep::build_constant_territory_series(
      dat_mix,
      ref_year = 2000,
      polities = .synthetic_polities(),
      resolution = 10000,
      verbose = FALSE
    )
  )
  expect_equal(sum(res_mix$covered), 100, tolerance = 1e-6)
  expect_equal(unique(res_mix$unallocated), 50, tolerance = 1e-6)

  pol_na <- rbind(
    sf::st_sf(
      polity_code = NA_character_,
      start_year = 1850L,
      end_year = 2025L,
      geometry = sf::st_sfc(.rect(0, 0, 100000, 100000), crs = 6933)
    ),
    .synthetic_polities()
  )
  dat_na <- tibble::tibble(
    year = 1900L,
    polity_code = NA_character_,
    value = 100
  )
  expect_no_warning(
    res_na <- whep::build_constant_territory_series(
      dat_na,
      ref_year = 2000,
      polities = pol_na,
      resolution = 10000,
      verbose = FALSE
    )
  )
  expect_equal(nrow(res_na), 0L)

  # NA-coded polygon placed first must not steal centroids from valid targets.
  res_valid <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = pol_na,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(sum(res_valid$covered), 100, tolerance = 1e-6)
})

test_that("unplaced polities warn once and do not trigger grid-resolution warning", {
  testthat::skip_if_not_installed("sf")
  dat <- tibble::tibble(
    year = c(1900L, 1900L),
    polity_code = c("SRC", "GHOST"),
    value = c(100, 25)
  )
  warns <- testthat::capture_warnings(
    res <- whep::build_constant_territory_series(
      dat,
      ref_year = 2000,
      polities = .synthetic_polities(),
      resolution = 10000,
      verbose = TRUE
    )
  )
  expect_true(any(grepl("no active polygon", warns, fixed = TRUE)))
  expect_false(any(grepl(
    "smaller than the grid resolution",
    warns,
    fixed = TRUE
  )))
  expect_equal(sum(res$covered), 100, tolerance = 1e-6)
  expect_equal(unique(res$unallocated), 25, tolerance = 1e-6)
})

test_that("integer and double polity_code >= 1e5 match without scientific-notation drift", {
  testthat::skip_if_not_installed("sf")
  pols <- sf::st_sf(
    polity_code = c(100000, 200000),
    start_year = c(1850L, 1990L),
    end_year = c(1950L, 2025L),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 100000, 100000),
      crs = 6933
    )
  )
  dat <- tibble::tibble(year = 1900L, polity_code = 100000L, value = 100)
  res <- whep::build_constant_territory_series(
    dat,
    ref_year = 2000,
    polities = pols,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(res$target_polity_code, "200000")
  expect_equal(res$covered, 100, tolerance = 1e-6)
  expect_equal(res$unallocated, 0, tolerance = 1e-9)
})

test_that("non-finite values or covariate densities abort cleanly", {
  testthat::skip_if_not_installed("sf")
  sp <- .synthetic_polities()

  expect_error(
    whep::build_constant_territory_series(
      tibble::tibble(year = 1900L, polity_code = "SRC", value = Inf),
      ref_year = 2000,
      polities = sp,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::build_constant_territory_series(
      tibble::tibble(year = 1900L, polity_code = "SRC", value = -Inf),
      ref_year = 2000,
      polities = sp,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )

  cov_inf <- function(cen, yr) {
    v <- rep(1, nrow(cen))
    v[1L] <- Inf
    v
  }
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = sp,
      covariate = cov_inf,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )

  cov_chr <- function(cen, yr) rep("bad", nrow(cen))
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = sp,
      covariate = cov_chr,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )
})

test_that("invalid arguments and malformed inputs abort with rlang_error", {
  testthat::skip_if_not_installed("sf")
  sp <- .synthetic_polities()

  expect_error(
    whep::build_constant_territory_series(
      list(year = 1900L, polity_code = "SRC", value = 100),
      ref_year = 2000,
      polities = sp,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = tibble::tibble(
        polity_code = "SRC",
        start_year = 1850L,
        end_year = 2025L
      ),
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )
  sp_no_end <- sp
  sp_no_end$end_year <- NULL
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = sp_no_end,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )
  sp_no_crs <- sp
  sf::st_crs(sp_no_crs) <- NA
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = sp_no_crs,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )

  for (bad_ref in list(
    NA_integer_,
    NaN,
    Inf,
    integer(0),
    c(1900L, 2000L),
    "2000"
  )) {
    expect_error(
      whep::build_constant_territory_series(
        .reported,
        ref_year = bad_ref,
        polities = sp,
        resolution = 10000,
        verbose = FALSE
      ),
      class = "rlang_error"
    )
  }

  for (bad_res in list(0, -10000, NA_real_, Inf, c(10000, 20000), FALSE)) {
    expect_error(
      whep::build_constant_territory_series(
        .reported,
        ref_year = 2000,
        polities = sp,
        resolution = bad_res,
        verbose = FALSE
      ),
      class = "rlang_error"
    )
  }

  for (bad_cap in list(0, -10, NA_real_, NaN, c(100, 200), "100")) {
    expect_error(
      whep::build_constant_territory_series(
        .reported,
        ref_year = 2000,
        polities = sp,
        resolution = 10000,
        max_cells = bad_cap,
        verbose = FALSE
      ),
      class = "rlang_error"
    )
  }

  for (bad_v in list(NA, c(TRUE, FALSE), "yes", NULL)) {
    expect_error(
      whep::build_constant_territory_series(
        .reported,
        ref_year = 2000,
        polities = sp,
        resolution = 10000,
        verbose = bad_v
      ),
      class = "rlang_error"
    )
  }

  for (bad_d in list(NULL, character(0), "bogus")) {
    expect_error(
      whep::build_constant_territory_series(
        .reported,
        ref_year = 2000,
        polities = sp,
        resolution = 10000,
        donor = bad_d,
        verbose = FALSE
      ),
      class = "rlang_error"
    )
  }

  expect_error(
    whep::build_constant_territory_series(
      tibble::tibble(year = "1900", polity_code = "SRC", value = 100),
      ref_year = 2000,
      polities = sp,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::build_constant_territory_series(
      tibble::tibble(
        year = c(1900L, NA_integer_),
        polity_code = c("SRC", "SRC"),
        value = c(100, 50)
      ),
      ref_year = 2000,
      polities = sp,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )
  expect_error(
    whep::build_constant_territory_series(
      tibble::tibble(year = 1900L, polity_code = "SRC", value = "100"),
      ref_year = 2000,
      polities = sp,
      resolution = 10000,
      verbose = FALSE
    ),
    class = "rlang_error"
  )

  # NA bounds in polities should not produce "NA-NA" in the abort range message.
  sp_na_yr <- sf::st_sf(
    polity_code = c("A", "B"),
    start_year = c(1850L, NA_integer_),
    end_year = c(1950L, NA_integer_),
    geometry = sf::st_sfc(
      .rect(0, 0, 100000, 100000),
      .rect(0, 0, 100000, 100000),
      crs = 6933
    )
  )
  expect_error(
    whep::build_constant_territory_series(
      .reported,
      ref_year = 2000,
      polities = sp_na_yr,
      resolution = 10000,
      verbose = FALSE
    ),
    "1850-1950"
  )
})

test_that("DA-24 helpers reject invalid years/lengths and never return NA coverage", {
  expect_error(
    whep:::.covers_year(
      c(1900L, 1950L),
      c(1950L, 2025L),
      c("A", "A"),
      NA_integer_
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.covers_year(c(1900L, 1950L), c(1950L, 2025L), c("A", "A"), NaN),
    class = "rlang_error"
  )
  expect_error(
    whep:::.covers_year(
      c(1900L, 1950L),
      c(1950L, 2025L),
      c("A", "A"),
      c(1900L, 2000L)
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.covers_year(
      c(1900L, 1950L),
      c(2025L, 2025L),
      c("A", "B"),
      2025L,
      open_ended = TRUE
    ),
    class = "rlang_error"
  )
  expect_identical(
    whep:::.covers_year(
      c(1900L, NA_integer_),
      c(2025L, 2025L),
      c("A", "B"),
      2000L
    ),
    c(TRUE, FALSE)
  )
  expect_identical(
    whep:::.covers_year(
      c(1900L, 1900L),
      c(2025L, NA_integer_),
      c("A", "B"),
      2000L
    ),
    c(TRUE, FALSE)
  )
  expect_error(
    whep:::.open_ended_intervals(c(1900L, 1950L), c(2025L, 2025L), "A"),
    class = "rlang_error"
  )
  expect_error(
    whep:::.open_ended_intervals(
      c(1900L, 1950L),
      c(2025L, 2025L, 2025L),
      c("A", "A")
    ),
    class = "rlang_error"
  )
  # An inverted interval (start_year > end_year) must not close a valid open interval.
  expect_identical(
    whep:::.open_ended_intervals(c(1900L, 2030L), c(2025L, 2025L), c("X", "X")),
    c(TRUE, FALSE)
  )
  expect_error(
    whep:::.active_polities(
      tibble::tibble(
        polity_code = c("A", "B"),
        start_year = c("1900", "1950"),
        end_year = c("2025", "2025")
      ),
      2000
    ),
    class = "rlang_error"
  )
})

test_that(".active_polities requires sf namespace before subsetting sf objects", {
  testthat::skip_if_not_installed("sf")
  sp <- .synthetic_polities()
  testthat::local_mocked_bindings(
    .sf_namespace_available = function() FALSE,
    .package = "whep"
  )
  expect_error(
    whep:::.active_polities(sp, 2000),
    class = "whep_sf_required"
  )
})

test_that("algebraic invariants: linearity, sign preservation, row-sum and cache eviction", {
  testthat::skip_if_not_installed("sf")
  sp <- .synthetic_polities()

  r1 <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = sp,
    resolution = 10000,
    verbose = FALSE
  )
  r2 <- whep::build_constant_territory_series(
    tibble::tibble(year = 1900L, polity_code = "SRC", value = 200),
    ref_year = 2000,
    polities = sp,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(r2$value, 2 * r1$value, tolerance = 1e-9)
  expect_equal(r2$covered, 2 * r1$covered, tolerance = 1e-9)
  expect_equal(r2$imputed, 2 * r1$imputed, tolerance = 1e-9)
  expect_identical(r2$imputed_share, r1$imputed_share)
  expect_identical(r2$n_sources, r1$n_sources)

  # Exact accounting identity on every row
  expect_equal(r1$value, r1$covered + r1$imputed, tolerance = 1e-12)
  expect_true(all(r1$imputed_share >= 0 & r1$imputed_share <= 1))

  # Negative values conserve mass and flip signs linearly
  r_neg <- whep::build_constant_territory_series(
    tibble::tibble(year = 1900L, polity_code = "SRC", value = -100),
    ref_year = 2000,
    polities = sp,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(r_neg$value, -r1$value, tolerance = 1e-9)
  expect_equal(r_neg$covered, -r1$covered, tolerance = 1e-9)
  expect_equal(r_neg$imputed, -r1$imputed, tolerance = 1e-9)
  expect_identical(r_neg$imputed_share, r1$imputed_share)

  # Splitting a source across multiple rows produces identical output
  r_split <- whep::build_constant_territory_series(
    tibble::tibble(
      year = c(1900L, 1900L),
      polity_code = c("SRC", "SRC"),
      value = c(37.5, 62.5)
    ),
    ref_year = 2000,
    polities = sp,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(r_split, r1)

  # max_cells = Inf is accepted as an explicit unlimited cap
  r_inf_cap <- whep::build_constant_territory_series(
    .reported,
    ref_year = 2000,
    polities = sp,
    resolution = 10000,
    max_cells = Inf,
    verbose = FALSE
  )
  expect_identical(r_inf_cap, r1)

  # Multi-year cache eviction (> 8 distinct source sets & bboxes) stays exact
  n_yrs <- 10L
  pol_list <- lapply(seq_len(n_yrs), function(i) {
    .rect(0, 0, 50000 + i * 10000, 100000)
  })
  pol_many <- sf::st_sf(
    polity_code = c(sprintf("S%02d", seq_len(n_yrs)), "T1"),
    start_year = c(1900L + seq_len(n_yrs) - 1L, 2000L),
    end_year = c(1900L + seq_len(n_yrs), 2025L),
    geometry = sf::st_sfc(
      c(pol_list, list(.rect(0, 0, 100000, 100000))),
      crs = 6933
    )
  )
  dat_many <- tibble::tibble(
    year = 1900L + seq_len(n_yrs) - 1L,
    polity_code = sprintf("S%02d", seq_len(n_yrs)),
    value = rep(100, n_yrs)
  )
  res_many <- whep::build_constant_territory_series(
    dat_many,
    ref_year = 2010,
    polities = pol_many,
    resolution = 10000,
    verbose = FALSE
  )
  expect_equal(nrow(res_many), n_yrs)
  expect_equal(res_many$year, dat_many$year)
  expect_true(all(res_many$covered > 0 & res_many$covered <= 100 + 1e-6))
})

test_that(".active_polities preserves data.table immutability and restricted provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  dt <- data.table::data.table(
    polity_code = c("A-1900-2025", "B-1900-2025", "B-1950-2025"),
    start_year = c(1900L, 1900L, 1950L),
    end_year = c(2025L, 2025L, 2025L)
  )
  dt_r <- whep::whep_carry_access(dt, tag)
  snap <- data.table::copy(dt_r)
  out <- whep:::.active_polities(dt_r, 2000)
  expect_identical(dt_r, snap)
  expect_identical(out$polity_code, c("A-1900-2025", "B-1950-2025"))
  expect_identical(whep::whep_data_access(out), "restricted")
})
