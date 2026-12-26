# Tests for the USDA NASS admin-statistics reader (#1000, T08).
#
# Nothing here reaches the network or a `WHEP_*` path: every test that reads
# a dump stubs the private `.fetch_nass_dump()` with
# `fixtures/nass_qs_sample.txt`. That fixture is 181 rows taken verbatim
# (bytes, tab separators, CRLF line endings and the CV_% NUL bytes included)
# from the real 2026-09-02 dumps `qs.crops_20260902.txt.gz` and
# `qs.animals_products_20260902.txt.gz`; only the selection of rows is ours.
# It deliberately carries, besides the rows the reader keeps:
#
# - a CORN, GRAIN / CORN, SILAGE pair, so the series filter is load-bearing;
# - IRRIGATED production-practice rows;
# - FIRST OF JUL inventory rows, and HOGS - INVENTORY at its real FIRST OF
#   DEC reference period;
# - CENSUS rows and DOMAIN_DESC breakdown rows of the wanted series;
# - in-season forecast rows ("YEAR - AUG FORECAST");
# - COUNTY, AGRICULTURAL DISTRICT, ZIP CODE and NATIONAL (US TOTAL) rows;
# - a suppressed `(D)` value and two OTHER STATES (FIPS 98) residual rows;
# - PRODUCTION in bushels, YIELD in bushels per acre and a PRICE RECEIVED
#   row, which the reader must refuse rather than convert.

nass_fixture <- function() {
  testthat::test_path("fixtures", "nass_qs_sample.txt")
}

# Stub the one file-system entry point. `source_version` is the stamp
# `.fetch_nass_dump()` would have read off the real dump's name.
nass_local_dump <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .fetch_nass_dump = function(domain, nass_dir) {
      list(path = nass_fixture(), source_version = "20260902")
    },
    .package = "whep",
    .env = env
  )
}

nass_crops <- function(...) {
  suppressWarnings(whep::read_admin_stats_nass("crops", ...))
}

nass_animals <- function(...) {
  suppressWarnings(whep::read_admin_stats_nass("animals", ...))
}

# ---- Fixture parsing ---------------------------------------------------

testthat::test_that("the fixture parses whole, NUL bytes and all", {
  raw <- whep:::.nass_scan_dump(
    nass_fixture(),
    series = NULL,
    agg_levels = c(
      "STATE",
      "COUNTY",
      "NATIONAL",
      "AGRICULTURAL DISTRICT",
      "ZIP CODE"
    )
  )
  # Pinned deliberately: readr::read_tsv_chunked(quote = "") silently
  # returns 88 of these 181 rows on a file with NUL bytes, which is why the
  # reader streams with readLines(skipNul = TRUE) instead.
  testthat::expect_equal(nrow(raw), 181L)
  testthat::expect_equal(ncol(raw), 15L)
  testthat::expect_true(all(
    c("SHORT_DESC", "AGG_LEVEL_DESC", "STATE_FIPS_CODE", "VALUE") %in%
      names(raw)
  ))
  # Leading zeros in a FIPS code are significant, so it stays character.
  testthat::expect_type(raw$STATE_FIPS_CODE, "character")
  testthat::expect_true("06" %in% raw$STATE_FIPS_CODE)
  testthat::expect_type(raw$YEAR, "integer")
})

# ---- Output contract ---------------------------------------------------

testthat::test_that("crop rows carry the reader's column contract", {
  nass_local_dump()
  out <- nass_crops()

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(
    out,
    c(
      "source",
      "source_native_unit_id",
      "source_native_unit_name",
      "source_native_item_code",
      "source_native_item_name",
      "indicator_used",
      "quantity",
      "year",
      "value",
      "value_unit",
      "value_flag",
      "grain",
      "nuts_version",
      "source_version",
      "recorded_at",
      "treatment_value"
    )
  )
  testthat::expect_equal(nrow(out), 60L)
  testthat::expect_equal(unique(out$source), "USDA_NASS")
  testthat::expect_equal(unique(out$indicator_used), "area_harvested")
  testthat::expect_equal(unique(out$quantity), "area")
  testthat::expect_equal(unique(out$value_unit), "ha")
  testthat::expect_equal(unique(out$grain), "admin1")
  testthat::expect_equal(unique(out$source_version), "20260902")
  testthat::expect_true(all(is.na(out$nuts_version)))
  testthat::expect_true(all(is.na(out$source_native_item_code)))
  testthat::expect_type(out$year, "integer")
  testthat::expect_type(out$value, "double")
  testthat::expect_match(
    unique(out$recorded_at),
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$"
  )
})

testthat::test_that("keys are the state FIPS code and the verbatim name", {
  nass_local_dump()
  out <- nass_crops()

  testthat::expect_type(out$source_native_unit_id, "character")
  testthat::expect_true(all(nchar(out$source_native_unit_id) == 2))
  # US TOTAL is FIPS 99 at NATIONAL level and must never reach state grain.
  testthat::expect_false("99" %in% out$source_native_unit_id)
  testthat::expect_equal(
    unique(out$source_native_unit_name[out$source_native_unit_id == "19"]),
    "IOWA"
  )
  # The series string is the item name; NASS publishes no item code.
  testthat::expect_setequal(
    unique(out$source_native_item_name),
    whep:::.nass_default_series("crops")
  )
})

testthat::test_that("animal inventories are head counts with no indicator", {
  nass_local_dump()
  out <- nass_animals()

  testthat::expect_equal(nrow(out), 46L)
  testthat::expect_true(all(is.na(out$indicator_used)))
  testthat::expect_equal(unique(out$quantity), "heads")
  testthat::expect_equal(unique(out$value_unit), "heads")
  testthat::expect_equal(unique(out$grain), "admin1")
})

# ---- Unit conversion ---------------------------------------------------

testthat::test_that("acres convert to hectares and head pass through", {
  nass_local_dump()

  # WISCONSIN, OATS - ACRES HARVESTED, 1876: 835,000 acres in the dump.
  crops <- nass_crops()
  wisconsin <- crops[
    crops$source_native_unit_id == "55" &
      crops$year == 1876L,
  ]
  testthat::expect_equal(nrow(wisconsin), 1L)
  testthat::expect_equal(wisconsin$value, 835000 * 0.40468564224)

  # OTHER STATES, SHEEP, LAMBS, MARKET - INVENTORY, 2020: 25,000 head.
  sheep <- nass_animals(short_desc = "SHEEP, LAMBS, MARKET - INVENTORY")
  testthat::expect_equal(sheep$value, 25000)
  testthat::expect_equal(sheep$value_unit, "heads")
})

testthat::test_that("a planted-area series maps to its own indicator", {
  nass_local_dump()
  out <- nass_crops(short_desc = "CORN - ACRES PLANTED")

  testthat::expect_equal(unique(out$indicator_used), "area_planted_or_sown")
  testthat::expect_equal(unique(out$quantity), "area")
  testthat::expect_equal(unique(out$value_unit), "ha")
})

testthat::test_that("an unconvertible unit aborts instead of guessing", {
  nass_local_dump()

  testthat::expect_error(
    nass_crops(short_desc = "CORN, GRAIN - PRODUCTION, MEASURED IN BU"),
    "BU"
  )
  testthat::expect_error(
    nass_crops(short_desc = "CORN, GRAIN - YIELD, MEASURED IN BU / ACRE"),
    "cannot be converted"
  )
})

testthat::test_that("an unmapped statistic category aborts", {
  nass_local_dump()

  testthat::expect_error(
    nass_crops(
      short_desc = paste(
        "CABBAGE, FRESH MARKET - PRICE RECEIVED,",
        "MEASURED IN $ / CWT"
      )
    ),
    "PRICE RECEIVED"
  )
})

# ---- Exclusions --------------------------------------------------------

testthat::test_that("only the requested series survive", {
  nass_local_dump()
  out <- nass_crops()

  # The fixture holds CORN, SILAGE rows beside the CORN, GRAIN ones.
  testthat::expect_false(
    "CORN, SILAGE - ACRES HARVESTED" %in% out$source_native_item_name
  )
  testthat::expect_true(
    "CORN, GRAIN - ACRES HARVESTED" %in% out$source_native_item_name
  )
})

testthat::test_that("census, breakdown, practice and forecast rows drop", {
  nass_local_dump()
  raw <- whep:::.nass_scan_dump(
    nass_fixture(),
    whep:::.nass_default_series("crops"),
    "STATE"
  )
  kept <- whep:::.nass_common_filters(
    raw,
    whep:::.nass_default_series("crops"),
    "YEAR",
    "ANNUAL"
  )

  testthat::expect_equal(nrow(raw), 74L)
  testthat::expect_equal(nrow(kept), 60L)
  testthat::expect_equal(unique(kept$SOURCE_DESC), "SURVEY")
  testthat::expect_equal(unique(kept$DOMAIN_DESC), "TOTAL")
  testthat::expect_equal(
    unique(kept$PRODN_PRACTICE_DESC),
    "ALL PRODUCTION PRACTICES"
  )
  testthat::expect_equal(unique(kept$REFERENCE_PERIOD_DESC), "YEAR")
  # The dropped rows are exactly census, breakdown and forecast rows.
  testthat::expect_true(any(raw$SOURCE_DESC == "CENSUS"))
  testthat::expect_true(any(raw$DOMAIN_DESC != "TOTAL"))
  testthat::expect_true(any(grepl("FORECAST", raw$REFERENCE_PERIOD_DESC)))
})

testthat::test_that("an irrigated-practice row never reaches the output", {
  nass_local_dump()
  out <- nass_crops(
    short_desc = c(
      "CORN, GRAIN - ACRES HARVESTED",
      "CORN, GRAIN, IRRIGATED - ACRES HARVESTED"
    )
  )

  testthat::expect_false(
    "CORN, GRAIN, IRRIGATED - ACRES HARVESTED" %in%
      out$source_native_item_name
  )
})

testthat::test_that("an off-season inventory date never reaches the output", {
  nass_local_dump()
  out <- nass_animals()
  july <- nass_animals(reference_period = "FIRST OF JUL")

  testthat::expect_equal(nrow(july), 4L)
  testthat::expect_equal(
    nrow(dplyr::semi_join(
      out,
      july,
      by = c("source_native_unit_id", "source_native_item_name", "year")
    )),
    0L
  )
})

testthat::test_that("other aggregation levels never reach state grain", {
  nass_local_dump()
  out <- nass_crops()
  raw <- whep:::.nass_scan_dump(
    nass_fixture(),
    series = NULL,
    agg_levels = c("NATIONAL", "COUNTY", "AGRICULTURAL DISTRICT", "ZIP CODE")
  )

  testthat::expect_gt(nrow(raw), 0L)
  testthat::expect_false("US TOTAL" %in% out$source_native_unit_name)
  testthat::expect_true(all(nchar(out$source_native_unit_id) == 2))
})

testthat::test_that("a FIPS 99 row at state level aborts the read", {
  # A hand-built row: the dump has never published one, and the assertion
  # exists so a change in NASS's aggregation semantics cannot pass silently.
  intruder <- tibble::tibble(
    AGG_LEVEL_DESC = c("STATE", "STATE"),
    STATE_FIPS_CODE = c("19", "99")
  )

  testthat::expect_error(
    whep:::.nass_assert_agg_level(intruder, "STATE"),
    "US TOTAL"
  )
})

# ---- Residual and suppression flags ------------------------------------

testthat::test_that("OTHER STATES is kept and flagged as the residual", {
  nass_local_dump()
  out <- nass_crops(
    short_desc = "BEANS, DRY EDIBLE, GREAT NORTHERN - ACRES HARVESTED"
  )

  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$source_native_unit_id, "98")
  testthat::expect_equal(out$source_native_unit_name, "OTHER STATES")
  testthat::expect_equal(out$value_flag, "residual")
  testthat::expect_equal(out$value, 1300 * 0.40468564224)
})

testthat::test_that("a suppressed value becomes NA with its code kept", {
  nass_local_dump()
  out <- nass_animals(
    short_desc = "FOOD FISH, CATFISH, BROODSTOCK - INVENTORY"
  )

  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_true(is.na(out$value))
  testthat::expect_equal(out$value_flag, "(D)")
  # The row is kept, not dropped: a withheld unit still reports.
  testthat::expect_equal(out$source_native_unit_id, "37")
})

testthat::test_that("residual and suppression flags compose", {
  testthat::expect_equal(
    whep:::.nass_join_flags("residual", "(D)"),
    "residual; (D)"
  )
  testthat::expect_equal(whep:::.nass_join_flags(NA, "(S)"), "(S)")
  testthat::expect_equal(whep:::.nass_join_flags("residual", NA), "residual")
  testthat::expect_true(is.na(whep:::.nass_join_flags(NA, NA)))
})

testthat::test_that("every documented NASS value code is preserved", {
  codes <- c("(D)", "(S)", "(Z)", "(NA)", "(X)", "(H)", "(L)", "1,234", "")

  testthat::expect_equal(
    whep:::.nass_parse_number(codes),
    c(rep(NA_real_, 7), 1234, NA)
  )
  testthat::expect_equal(
    whep:::.nass_value_code(codes),
    c("(D)", "(S)", "(Z)", "(NA)", "(X)", "(H)", "(L)", NA, NA)
  )
})

# ---- The species the default reference period misses --------------------

testthat::test_that("a series matching no row warns by name", {
  nass_local_dump()

  # NASS publishes the annual hog inventory on 1 December, so the January
  # default matches nothing. The warning is what keeps that visible.
  testthat::expect_warning(
    whep::read_admin_stats_nass("animals"),
    "HOGS - INVENTORY"
  )
  testthat::expect_no_warning(
    whep::read_admin_stats_nass(
      "animals",
      short_desc = "CATTLE, INCL CALVES - INVENTORY"
    )
  )
})

testthat::test_that("reference_period reaches the hog inventory", {
  nass_local_dump()
  out <- nass_animals(
    short_desc = "HOGS - INVENTORY",
    reference_period = "FIRST OF DEC"
  )

  testthat::expect_equal(nrow(out), 4L)
  testthat::expect_equal(unique(out$quantity), "heads")
})

# ---- County grain ------------------------------------------------------

testthat::test_that("county rows return at admin2 grain with 5-digit ids", {
  nass_local_dump()
  out <- nass_crops(agg_level = "COUNTY")

  testthat::expect_equal(nrow(out), 12L)
  testthat::expect_equal(unique(out$grain), "admin2")
  testthat::expect_true(all(nchar(out$source_native_unit_id) == 5))
  testthat::expect_match(out$source_native_unit_name[[1]], ", ")
  # The state read of the same fixture returns different units entirely.
  testthat::expect_length(
    intersect(out$source_native_unit_id, nass_crops()$source_native_unit_id),
    0L
  )
})

# ---- The in-file national check ----------------------------------------

testthat::test_that("the national check compares states with US TOTAL", {
  nass_local_dump()
  check <- suppressWarnings(whep:::.nass_national_check("animals"))

  testthat::expect_true(all(
    c(
      "source_native_item_name",
      "year",
      "national_value",
      "n_national",
      "state_sum",
      "n_states",
      "n_suppressed",
      "n_residual",
      "ratio"
    ) %in%
      names(check)
  ))

  # SHEEP, INCL LAMBS - INVENTORY 1 January 2010: the fixture holds the
  # US TOTAL row (5,620,000 head) and one state row (Wyoming, 375,000).
  paired <- check[
    check$source_native_item_name == "SHEEP, INCL LAMBS - INVENTORY" &
      check$year == 2010L,
  ]
  testthat::expect_equal(nrow(paired), 1L)
  testthat::expect_equal(paired$national_value, 5620000)
  testthat::expect_equal(paired$n_national, 1L)
  testthat::expect_equal(paired$state_sum, 375000)
  testthat::expect_equal(paired$n_states, 1L)
  testthat::expect_equal(paired$ratio, 375000 / 5620000)
})

# ---- Locating a dump ---------------------------------------------------

testthat::test_that("the newest date-stamped dump wins", {
  dir <- withr::local_tempdir()
  file.create(file.path(
    dir,
    c(
      "qs.crops_20260101.txt.gz",
      "qs.crops_20260902.txt.gz",
      "qs.animals_products_20260902.txt.gz",
      "qs.census2022.txt.gz",
      "Readme.txt"
    )
  ))

  crops <- whep:::.fetch_nass_dump("crops", dir)
  testthat::expect_equal(basename(crops$path), "qs.crops_20260902.txt.gz")
  testthat::expect_equal(crops$source_version, "20260902")

  animals <- whep:::.fetch_nass_dump("animals", dir)
  testthat::expect_equal(
    basename(animals$path),
    "qs.animals_products_20260902.txt.gz"
  )
})

testthat::test_that("an already-extracted dump is accepted", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "qs.crops_20250801.txt"))

  testthat::expect_equal(
    whep:::.fetch_nass_dump("crops", dir)$source_version,
    "20250801"
  )
})

testthat::test_that("a directory with no dump aborts naming the script", {
  dir <- withr::local_tempdir()

  testthat::expect_error(
    whep:::.fetch_nass_dump("crops", dir),
    "download_nass\\.R"
  )
})

testthat::test_that("an unset WHEP_NASS_DIR aborts naming the script", {
  withr::local_envvar(WHEP_NASS_DIR = "")

  testthat::expect_error(
    whep::read_admin_stats_nass("crops"),
    "WHEP_NASS_DIR"
  )
  testthat::expect_error(
    whep::read_admin_stats_nass("crops"),
    "download_nass\\.R"
  )
})

# ---- Argument validation and the example fixture ------------------------

testthat::test_that("domain and agg_level are closed vocabularies", {
  testthat::expect_error(whep::read_admin_stats_nass("livestock"))
  testthat::expect_error(
    whep::read_admin_stats_nass("crops", agg_level = "STATE OR COUNTY")
  )
})

testthat::test_that("example = TRUE returns the documented shape", {
  example <- whep::read_admin_stats_nass(example = TRUE)
  nass_local_dump()
  real <- nass_crops()

  testthat::expect_s3_class(example, "tbl_df")
  testthat::expect_equal(nrow(example), 10L)
  testthat::expect_named(example, names(real))
  testthat::expect_equal(
    vapply(example, class, character(1)),
    vapply(real, class, character(1))
  )
  testthat::expect_equal(unique(example$source), "USDA_NASS")
  testthat::expect_true("residual" %in% example$value_flag)
  testthat::expect_true(all(example$treatment_value == "observed"))
})

testthat::test_that("treatment_value is observed for numbers and NA for codes", {
  nass_local_dump()
  out <- nass_crops()

  valued <- dplyr::filter(out, !is.na(.data$value))
  suppressed <- dplyr::filter(out, is.na(.data$value))
  testthat::expect_gt(nrow(valued), 0L)
  testthat::expect_true(all(valued$treatment_value == "observed"))
  testthat::expect_true(all(is.na(suppressed$treatment_value)))
})

testthat::test_that("NASS fast-path prefilter, flags and restricted provenance hold", {
  # Vectorized .nass_row_flag() matches scalar .nass_join_flags() on all 4 arms
  fx <- tibble::tibble(
    STATE_FIPS_CODE = c("98", "98", "06", "06"),
    value_flag = c("(D)", NA_character_, "(S)", NA_character_)
  )
  expected_flags <- purrr::map2_chr(
    ifelse(fx$STATE_FIPS_CODE == "98", "residual", NA_character_),
    fx$value_flag,
    whep:::.nass_join_flags
  )
  testthat::expect_identical(whep:::.nass_row_flag(fx), expected_flags)

  # Fixed-string prefilter handles regex metacharacters safely
  hdr <- c("SOURCE_DESC", "SHORT_DESC", "AGG_LEVEL_DESC", "VALUE")
  needles <- whep:::.nass_line_needles(
    hdr,
    "SHORT_DESC",
    c("CROP (A+B) - ACRES [1.0]")
  )
  lines <- c(
    "SURVEY\tCROP (A+B) - ACRES [1.0]\tSTATE\t100",
    "SURVEY\tCROP X - ACRES\tSTATE\t200"
  )
  testthat::expect_identical(
    whep:::.nass_prefilter_lines(lines, needles),
    lines[[1L]]
  )

  # Restricted provenance propagates through .nass_convert() and .nass_shape_rows()
  raw <- whep:::.nass_scan_dump(
    nass_fixture(),
    whep:::.nass_default_series("crops"),
    "STATE"
  ) |>
    whep:::.nass_common_filters(
      whep:::.nass_default_series("crops"),
      "YEAR",
      "ANNUAL"
    ) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  shaped <- whep:::.nass_shape_rows(
    whep:::.nass_convert(raw),
    "20260902",
    "STATE"
  )
  testthat::expect_identical(whep::whep_data_access(shaped), "restricted")
  testthat::expect_s3_class(shaped, "whep_restricted_tbl")
  testthat::expect_null(attr(shaped, ".internal.selfref"))
})

# ---- Additional offline invariants and edge cases ----------------------

nass_write_tsv <- function(rows, header = NULL) {
  hdr <- header %||%
    paste(
      c(
        "SOURCE_DESC",
        "PRODN_PRACTICE_DESC",
        "STATISTICCAT_DESC",
        "UNIT_DESC",
        "SHORT_DESC",
        "DOMAIN_DESC",
        "AGG_LEVEL_DESC",
        "STATE_FIPS_CODE",
        "STATE_NAME",
        "COUNTY_CODE",
        "COUNTY_NAME",
        "YEAR",
        "FREQ_DESC",
        "REFERENCE_PERIOD_DESC",
        "VALUE"
      ),
      collapse = "\t"
    )
  path <- withr::local_tempfile(fileext = ".txt", .local_envir = parent.frame())
  writeLines(c(hdr, rows), path)
  path
}

testthat::test_that("TONS conversion, whitespace, zero, empty, and residual+(D) flags work end-to-end", {
  s_hay <- "HAY - PRODUCTION, MEASURED IN TONS"
  rows <- c(
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "PRODUCTION",
      "TONS",
      s_hay,
      "TOTAL",
      "STATE",
      "19",
      "IOWA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "1,000",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "PRODUCTION",
      "TONS",
      s_hay,
      "TOTAL",
      "STATE",
      "17",
      "ILLINOIS",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "  2,500.5  ",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "PRODUCTION",
      "TONS",
      s_hay,
      "TOTAL",
      "STATE",
      "06",
      "CALIFORNIA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "0",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "PRODUCTION",
      "TONS",
      s_hay,
      "TOTAL",
      "STATE",
      "08",
      "COLORADO",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "PRODUCTION",
      "TONS",
      s_hay,
      "TOTAL",
      "STATE",
      "98",
      "OTHER STATES",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "  (D)  ",
      sep = "\t"
    )
  )
  tsv <- nass_write_tsv(rows)
  testthat::local_mocked_bindings(
    .fetch_nass_dump = function(domain, nass_dir) {
      list(path = tsv, source_version = "20260902")
    },
    .package = "whep"
  )

  out <- whep::read_admin_stats_nass("crops", short_desc = s_hay)

  testthat::expect_equal(nrow(out), 5L)
  # Deterministically sorted by year, item, unit_id.
  testthat::expect_identical(
    out$source_native_unit_id,
    c("06", "08", "17", "19", "98")
  )
  testthat::expect_equal(unique(out$indicator_used), "production")
  testthat::expect_equal(unique(out$quantity), "production")
  testthat::expect_equal(unique(out$value_unit), "tonnes")

  # Exact NIST SP 811 short-ton conversion (0.90718474 t / short ton).
  testthat::expect_equal(
    out$value[out$source_native_unit_id == "19"],
    1000 * 0.90718474,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$value[out$source_native_unit_id == "17"],
    2500.5 * 0.90718474,
    tolerance = 1e-12
  )
  testthat::expect_equal(out$value[out$source_native_unit_id == "06"], 0)
  testthat::expect_true(is.na(out$value[out$source_native_unit_id == "08"]))
  testthat::expect_true(is.na(out$value_flag[
    out$source_native_unit_id == "08"
  ]))
  testthat::expect_true(is.na(out$value[out$source_native_unit_id == "98"]))
  testthat::expect_identical(
    out$value_flag[out$source_native_unit_id == "98"],
    "residual; (D)"
  )
  testthat::expect_identical(
    out$treatment_value,
    c("observed", NA_character_, "observed", "observed", NA_character_)
  )
})

testthat::test_that("multi-chunk streaming and gzipped dumps match plain single-chunk reads", {
  nass_local_dump()
  full <- nass_crops()

  chunked <- testthat::with_mocked_bindings(
    nass_crops(),
    .nass_chunk_size = function() 7L,
    .package = "whep"
  )
  testthat::expect_identical(
    dplyr::select(chunked, -"recorded_at"),
    dplyr::select(full, -"recorded_at")
  )

  gz_path <- withr::local_tempfile(fileext = ".txt.gz")
  raw_bytes <- readBin(nass_fixture(), "raw", file.info(nass_fixture())$size)
  gz_con <- gzfile(gz_path, "wb")
  writeBin(raw_bytes, gz_con)
  close(gz_con)

  gz_out <- testthat::with_mocked_bindings(
    suppressWarnings(whep::read_admin_stats_nass("crops")),
    .fetch_nass_dump = function(domain, nass_dir) {
      list(path = gz_path, source_version = "20260902")
    },
    .package = "whep"
  )
  testthat::expect_identical(
    dplyr::select(gz_out, -"recorded_at"),
    dplyr::select(full, -"recorded_at")
  )
})

testthat::test_that("lone quotes, boundary columns, non-integer years, single row, and duplicates work", {
  # SHORT_DESC first and AGG_LEVEL_DESC last disables prefilter needles cleanly;
  # embedded lone double-quote must not swallow the following row.
  hdr_bnd <- paste(
    c(
      "SHORT_DESC",
      "SOURCE_DESC",
      "PRODN_PRACTICE_DESC",
      "STATISTICCAT_DESC",
      "UNIT_DESC",
      "DOMAIN_DESC",
      "STATE_FIPS_CODE",
      "STATE_NAME",
      "COUNTY_CODE",
      "COUNTY_NAME",
      "YEAR",
      "FREQ_DESC",
      "REFERENCE_PERIOD_DESC",
      "VALUE",
      "AGG_LEVEL_DESC"
    ),
    collapse = "\t"
  )
  s_w <- "WHEAT - ACRES HARVESTED"
  rows <- c(
    paste(
      s_w,
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      "TOTAL",
      "19",
      "IOWA \"TEST",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "100",
      "STATE",
      sep = "\t"
    ),
    paste(
      s_w,
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      "TOTAL",
      "06",
      "CALIFORNIA",
      "",
      "",
      "bad_yr",
      "ANNUAL",
      "YEAR",
      "200",
      "STATE",
      sep = "\t"
    ),
    paste(
      s_w,
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      "TOTAL",
      "19",
      "IOWA \"TEST",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "100",
      "STATE",
      sep = "\t"
    )
  )
  tsv <- nass_write_tsv(rows, header = hdr_bnd)
  out <- testthat::with_mocked_bindings(
    whep::read_admin_stats_nass("crops", short_desc = s_w),
    .fetch_nass_dump = function(domain, nass_dir) {
      list(path = tsv, source_version = "20260902")
    },
    .package = "whep"
  )
  testthat::expect_equal(nrow(out), 3L)
  # Duplicate 2020 rows stay first; NA year sorts last via na.last = TRUE.
  testthat::expect_identical(out$year, c(2020L, 2020L, NA_integer_))
  testthat::expect_identical(
    out$source_native_unit_name,
    c("IOWA \"TEST", "IOWA \"TEST", "CALIFORNIA")
  )
  testthat::expect_null(attr(out, ".internal.selfref"))

  # Single-row dump skips multi-row sort and returns clean 1-row tibble.
  tsv_one <- nass_write_tsv(rows[[1L]], header = hdr_bnd)
  one <- testthat::with_mocked_bindings(
    whep::read_admin_stats_nass("crops", short_desc = s_w),
    .fetch_nass_dump = function(domain, nass_dir) {
      list(path = tsv_one, source_version = "20260902")
    },
    .package = "whep"
  )
  testthat::expect_equal(nrow(one), 1L)
  testthat::expect_null(attr(one, ".internal.selfref"))

  # Empty 0-byte file and non-existent explicit nass_dir abort clearly.
  empty_f <- withr::local_tempfile(fileext = ".txt")
  file.create(empty_f)
  testthat::expect_error(
    whep:::.nass_scan_dump(empty_f, NULL, "STATE"),
    "is empty"
  )
  testthat::expect_error(
    whep::read_admin_stats_nass("crops", nass_dir = "/no/such/nass/dir"),
    "does not exist"
  )
})

testthat::test_that("national check conserves state sums, counts flags, and preserves one-sided rows", {
  s_w <- "WHEAT - ACRES HARVESTED"
  s_b <- "BARLEY - ACRES HARVESTED"
  rows <- c(
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_w,
      "TOTAL",
      "NATIONAL",
      "99",
      "US TOTAL",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "1,000",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_w,
      "TOTAL",
      "STATE",
      "19",
      "IOWA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "600",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_w,
      "TOTAL",
      "STATE",
      "98",
      "OTHER STATES",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "400",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_w,
      "TOTAL",
      "STATE",
      "06",
      "CALIFORNIA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "(D)",
      sep = "\t"
    ),
    # One-sided series: STATE only, no NATIONAL row.
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_b,
      "TOTAL",
      "STATE",
      "19",
      "IOWA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "250",
      sep = "\t"
    )
  )
  tsv <- nass_write_tsv(rows)
  testthat::local_mocked_bindings(
    .fetch_nass_dump = function(domain, nass_dir) {
      list(path = tsv, source_version = "20260902")
    },
    .package = "whep"
  )

  chk <- whep:::.nass_national_check("crops", short_desc = c(s_w, s_b))
  w_row <- chk[chk$source_native_item_name == s_w, ]
  b_row <- chk[chk$source_native_item_name == s_b, ]

  testthat::expect_equal(w_row$ratio, 1, tolerance = 1e-12)
  testthat::expect_equal(w_row$n_states, 3L)
  testthat::expect_equal(w_row$n_suppressed, 1L)
  testthat::expect_equal(w_row$n_residual, 1L)
  testthat::expect_equal(nrow(b_row), 1L)
  testthat::expect_true(is.na(b_row$national_value))
  testthat::expect_true(is.na(b_row$ratio))
})

testthat::test_that("NASS conversion and shaping strip selfref and keep restricted provenance on data.table", {
  raw <- whep:::.nass_scan_dump(
    nass_fixture(),
    "WHEAT - ACRES HARVESTED",
    "STATE"
  ) |>
    whep:::.nass_common_filters("WHEAT - ACRES HARVESTED", "YEAR", "ANNUAL")
  dt_r <- data.table::as.data.table(raw)
  attr(dt_r, "whep_access") <- "restricted"
  dt_r <- whep::whep_carry_access(dt_r)

  conv <- whep:::.nass_convert(dt_r)
  shaped <- whep:::.nass_shape_rows(conv, "20260902", "STATE")
  testthat::expect_identical(whep::whep_data_access(conv), "restricted")
  testthat::expect_identical(whep::whep_data_access(shaped), "restricted")
  testthat::expect_s3_class(shaped, "whep_restricted_tbl")
  testthat::expect_null(attr(conv, ".internal.selfref"))
  testthat::expect_null(attr(shaped, ".internal.selfref"))
})

# ---- Regression tests for W666 mechanical bugs (Bugs 2, 3, 4, 5) -------

testthat::test_that("0-row NASS outputs preserve character types and empty COUNTY labels", {
  nass_local_dump()
  empty_hogs <- suppressWarnings(
    whep::read_admin_stats_nass("animals", short_desc = "HOGS - INVENTORY")
  )
  testthat::expect_equal(nrow(empty_hogs), 0L)
  testthat::expect_identical(typeof(empty_hogs$treatment_value), "character")
  testthat::expect_identical(typeof(empty_hogs$value_flag), "character")

  empty_county <- suppressWarnings(whep::read_admin_stats_nass(
    "animals",
    short_desc = "HOGS - INVENTORY",
    agg_level = "COUNTY"
  ))
  testthat::expect_equal(nrow(empty_county), 0L)
  testthat::expect_identical(typeof(empty_county$treatment_value), "character")
  testthat::expect_identical(typeof(empty_county$value_flag), "character")

  raw0 <- whep:::.nass_empty_raw(names(whep:::.nass_col_types()$cols))
  conv0 <- whep:::.nass_convert(raw0)
  testthat::expect_identical(typeof(conv0$value_flag), "character")
  testthat::expect_identical(
    whep:::.nass_value_code(character(0L)),
    character(0L)
  )
  testthat::expect_identical(
    whep:::.nass_unit_name(raw0, "COUNTY"),
    character(0L)
  )
  testthat::expect_identical(
    whep:::.nass_unit_id(raw0, "COUNTY"),
    character(0L)
  )
})

testthat::test_that("missing required TSV columns abort loudly in scan and convert", {
  hdr_no_val <- paste(
    c(
      "SOURCE_DESC",
      "PRODN_PRACTICE_DESC",
      "STATISTICCAT_DESC",
      "UNIT_DESC",
      "SHORT_DESC",
      "DOMAIN_DESC",
      "AGG_LEVEL_DESC",
      "STATE_FIPS_CODE",
      "STATE_NAME",
      "COUNTY_CODE",
      "COUNTY_NAME",
      "YEAR",
      "FREQ_DESC",
      "REFERENCE_PERIOD_DESC"
    ),
    collapse = "\t"
  )
  row_no_val <- paste(
    "SURVEY",
    "ALL PRODUCTION PRACTICES",
    "AREA HARVESTED",
    "ACRES",
    "WHEAT - ACRES HARVESTED",
    "TOTAL",
    "STATE",
    "19",
    "IOWA",
    "",
    "",
    "2020",
    "ANNUAL",
    "YEAR",
    sep = "\t"
  )
  tsv_bad <- nass_write_tsv(row_no_val, header = hdr_no_val)

  testthat::expect_error(
    whep:::.nass_scan_dump(tsv_bad, "WHEAT - ACRES HARVESTED", "STATE"),
    class = "whep_nass_missing_columns"
  )
  testthat::expect_error(
    testthat::with_mocked_bindings(
      whep::read_admin_stats_nass(
        "crops",
        short_desc = "WHEAT - ACRES HARVESTED"
      ),
      .fetch_nass_dump = function(domain, nass_dir) {
        list(path = tsv_bad, source_version = "20260902")
      },
      .package = "whep"
    ),
    class = "whep_nass_missing_columns"
  )
  testthat::expect_error(
    whep:::.nass_convert(tibble::tibble(
      STATISTICCAT_DESC = "AREA HARVESTED",
      UNIT_DESC = "ACRES"
    )),
    "VALUE"
  )
})

testthat::test_that("national check keeps NA on suppressed sums, NA FIPS, and Inf/NaN VALUE", {
  s_sup <- "WHEAT - ACRES HARVESTED"
  s_all_na <- "BARLEY - ACRES HARVESTED"
  s_nonfin <- "OATS - ACRES HARVESTED"
  rows <- c(
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_sup,
      "TOTAL",
      "NATIONAL",
      "99",
      "US TOTAL",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "(D)",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_sup,
      "TOTAL",
      "STATE",
      "19",
      "IOWA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "500",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_all_na,
      "TOTAL",
      "NATIONAL",
      "99",
      "US TOTAL",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "1,000",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_all_na,
      "TOTAL",
      "STATE",
      "19",
      "IOWA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "(D)",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_nonfin,
      "TOTAL",
      "STATE",
      "19",
      "IOWA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "Inf",
      sep = "\t"
    ),
    paste(
      "SURVEY",
      "ALL PRODUCTION PRACTICES",
      "AREA HARVESTED",
      "ACRES",
      s_nonfin,
      "TOTAL",
      "STATE",
      "06",
      "CALIFORNIA",
      "",
      "",
      "2020",
      "ANNUAL",
      "YEAR",
      "NaN",
      sep = "\t"
    )
  )
  tsv <- nass_write_tsv(rows)
  testthat::local_mocked_bindings(
    .fetch_nass_dump = function(domain, nass_dir) {
      list(path = tsv, source_version = "20260902")
    },
    .package = "whep"
  )

  chk <- whep:::.nass_national_check("crops", short_desc = c(s_sup, s_all_na))
  sup_row <- chk[chk$source_native_item_name == s_sup, ]
  all_na_row <- chk[chk$source_native_item_name == s_all_na, ]
  testthat::expect_true(is.na(sup_row$national_value))
  testthat::expect_true(is.na(sup_row$ratio))
  testthat::expect_true(is.na(all_na_row$state_sum))
  testthat::expect_true(is.na(all_na_row$ratio))

  # NA STATE_FIPS_CODE must not poison n_residual to NA.
  st_na <- whep:::.nass_state_side(tibble::tibble(
    AGG_LEVEL_DESC = c("STATE", "STATE"),
    SHORT_DESC = c("W", "W"),
    YEAR = c(2020L, 2020L),
    STATE_FIPS_CODE = c("19", NA_character_),
    quantity = c("area", "area"),
    value_unit = c("ha", "ha"),
    value = c(100, 50)
  ))
  testthat::expect_identical(st_na$n_residual, 0L)

  # Inf/-Inf/NaN parse as NA_real_, never as observed finite values or NaN.
  parsed <- whep:::.nass_parse_number(c("Inf", "-Inf", "NaN", "1,200"))
  testthat::expect_identical(parsed, c(NA_real_, NA_real_, NA_real_, 1200))
  testthat::expect_false(is.nan(parsed[[3L]]))
  testthat::expect_identical(
    whep:::.nass_value_code(c("Inf", "-Inf", "NaN", "1,200")),
    c("Inf", "-Inf", "NaN", NA_character_)
  )

  out_nf <- whep::read_admin_stats_nass("crops", short_desc = s_nonfin)
  testthat::expect_true(all(is.na(out_nf$value)))
  testthat::expect_false(any(is.nan(out_nf$value)))
  testthat::expect_true(all(is.na(out_nf$treatment_value)))
  testthat::expect_identical(out_nf$value_flag, c("NaN", "Inf"))
})
