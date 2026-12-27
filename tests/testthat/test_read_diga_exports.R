# Offline fixtures modelled on real dig-a exports (zero network / external I/O)

.diga_write_csv <- function(df, path) {
  readr::write_csv(df, path, na = "")
  invisible(path)
}

.diga_fixture_long_iia <- function() {
  tibble::tribble(
    ~crop,    ~region,   ~line_fr,           ~line_en,            ~variable,    ~unit,             ~period,              ~value_printed, ~keys_on_figure, ~ref,
    "maize",  "EUROPE.", "Albanie",          "Albania",           "area",       "1000 ha",         "1938",               "93",           "",              "iia-1938-39/p318/crops@81/r003/c07",
    "maize",  "EUROPE.", "Albanie",          "Albania",           "production", "1000 quintals",   "1934",               "1.476",        "",              "iia-1938-39/p318/crops@81/r003/c10",
    "maize",  "EUROPE.", "Allemagne",        "Germany 1)",        "area",       "1000 ha",         "1938",               "66",           "",              "iia-1938-39/p318/crops@81/r004/c07",
    "maize",  "EUROPE.", "Allemagne",        "Germany 1)",        "area",       "1000 ha",         "1928-\n1932",        "2",            "",              "iia-1938-39/p318/crops@81/r004/c01",
    "maize",  "EUROPE.", "Allemagne",        "Germany 1)",        "production", "1000 quintals",   "1933",               "-",            "",              "iia-1938-39/p318/crops@81/r004/c09",
    "coffee", "AM. C.",  "Costa-Rica 1) a)", "Costa-Rica a) 1)",  "area",       "1000 ha",         "1928-29/\n1932-33",  "52",           "",              "iia-1938-39/p372/crops@2/r003/c01",
    "coffee", "AM. C.",  "Costa-Rica 1) a)", "Costa-Rica a) 1)",  "area",       "1000 ha",         "1933-34",            "...",          "",              "iia-1938-39/p372/crops@2/r003/c02",
    "hops",   "EUROPE.", "a) Hongrie",       "a) Hungary",        "yield",      "kg per ha",       "1938",               "1.114,9",      "2)",            "iia-1938-39/p380/crops@1/r005/c11",
    "maize",  "EUROPE.", "b)",               "b)",                "yield",      "quintals per ha", "1938",               "9,6",          "",              "iia-1938-39/p319/crops@81/r012/c04",
    "maize",  "AM. N.",  "Etats-Unis",       "United States",     "area",       "1000 ha",         "1938",               "(35.834)",     "",              "iia-1938-39/p318/crops@81/r030/c07",
    "maize",  "EUROPE.", "Totaux",           "Totals",            "production", "1000 quintals",   "1938",               "25,100",       "",              "iia-1938-39/p318/crops@81/r040/c10",
    "maize",  "AFRIQUE", "Atlantis",         "Atlantis",          "yield",      "quintals per ha", "1938",               "(15, )",       "",              "iia-1938-39/p319/crops@81/r050/c01",
    "oats",   "ASIE",    "Syrie",            "Syria and Lebanon", "yield",      "quintals per ha", "1937",               "9 9",          "",              "iia-1938-39/p313/crops@1/r020/c06",
    "maize",  "ASIE",    "Formose",          "Taiwan (Formosa)",  "area",       "1000 ha",         "1938",               "\u2014",       "",              "iia-1938-39/p318/crops@81/r045/c07"
  )
}

.diga_fixture_wide_fao <- function() {
  tibble::tribble(
    ~`_ref`,                           ~label,                         ~area_1934_38, ~area_1948, ~yield_1948, ~prod_1948, ~label_fr,
    "fao-crops-1949/p56/crops@18/r001", "AFRICA",                      "",            "",         "",          "",         "AFRIQUE",
    "fao-crops-1949/p56/crops@18/r002", "Algeria",                     "12) 7",       "9",        "5.0",       "4",        "Alg\u00e9rie",
    "fao-crops-1949/p56/crops@18/r004", "Belgian Congo 4)",            "27",          "...",      "7.5",       "(* 120)",  "Congo belge 4)",
    "fao-crops-1949/p56/crops@18/r009", "Spanish Morocco",             "5) * 1",      "2",        "6.8",       "1",        "Maroc espagnol",
    "fao-crops-1949/p56/crops@18/r011", "U. of S. Africa 13)",         "14) 4",       "...",      "...",       "(0.6)",    "Union Sud-Afr. 13)",
    "fao-crops-1949/p56/crops@18/r014", "Australia",                   "18",          "3",        "12.8",      "4",        "Australie",
    "fao-crops-1949/p56/crops@18/r017", "WORLD TOTAL (excl. U.S.S.R.)", "4 800",      "4 600",    "9.5",       "4 400",    "TOTAL MONDIAL"
  )
}

.diga_fixture_head_fao <- function() {
  tibble::tribble(
    ~`_ref`,                      ~text,
    "fao-crops-1949/p56/head@1/r001", "67",
    "fao-crops-1949/p56/head@1/r002", "CROPS \u2014 RECOLTES",
    "fao-crops-1949/p56/head@1/r003", "TABLE 21. - DRY PEAS (concluded)",
    "fao-crops-1949/p56/head@1/r007", "( . . . 1 000 hectares . . . ) | ( : . 100 kg/hectare . . ) | ( . . 1 000 metric tons . . )"
  )
}

# -- Long format (IIA-style) tests ---------------------------------------------

testthat::test_that("read_diga_crop_export parses long IIA CSV and preserves provenance", {
  td <- withr::local_tempdir()
  fp <- file.path(td, "iia-1938-39_maize.csv")
  .diga_write_csv(.diga_fixture_long_iia(), fp)

  res <- whep::read_diga_crop_export(fp)
  res_no_pol <- whep::read_diga_crop_export(fp, resolve_polity = FALSE)

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), nrow(.diga_fixture_long_iia()))
  testthat::expect_equal(nrow(res), nrow(res_no_pol))
  testthat::expect_equal(names(res)[[1L]], "polity_code")
  testthat::expect_false(rlang::has_name(res_no_pol, "polity_code"))

  # Provenance preserved verbatim (R52)
  testthat::expect_true(all(res$source_slug == "iia-1938-39"))
  testthat::expect_true(all(res$source_file == "iia-1938-39_maize.csv"))
  testthat::expect_equal(
    res$diga_ref[[1L]],
    "iia-1938-39/p318/crops@81/r003/c07"
  )

  # Territory cleaning strips footnote keys while keeping qualifiers & bare marks
  testthat::expect_equal(res$territory[[3L]], "Germany")
  testthat::expect_equal(res$territory_raw[[3L]], "Germany 1)")
  testthat::expect_equal(res$territory[[6L]], "Costa-Rica")
  testthat::expect_equal(res$territory[[8L]], "Hungary")
  testthat::expect_equal(res$territory[[9L]], "b)")
  testthat::expect_equal(res$territory[[14L]], "Taiwan (Formosa)")

  # Period parsing
  testthat::expect_equal(res$year[[1L]], 1938L)
  testthat::expect_equal(res$period_type[[1L]], "single_year")
  testthat::expect_true(is.na(res$year[[4L]]))
  testthat::expect_equal(res$period[[4L]], "1928-1932")
  testthat::expect_equal(
    c(res$year_start[[4L]], res$year_end[[4L]]),
    c(1928L, 1932L)
  )
  testthat::expect_equal(res$period_type[[4L]], "multi_year")
  testthat::expect_equal(res$period[[6L]], "1928-29/1932-33")
  testthat::expect_equal(
    c(res$year_start[[6L]], res$year_end[[6L]]),
    c(1928L, 1933L)
  )
  testthat::expect_equal(res$period_type[[6L]], "multi_year")
  testthat::expect_true(is.na(res$year[[7L]]))
  testthat::expect_equal(
    c(res$year_start[[7L]], res$year_end[[7L]]),
    c(1933L, 1934L)
  )
  testthat::expect_equal(res$period_type[[7L]], "split_year")

  # Numeric parsing & explicit status without silent zero-fill or unit conversion
  testthat::expect_equal(res$value[[1L]], 93)
  testthat::expect_equal(res$value[[2L]], 1476)
  testthat::expect_true(is.na(res$value[[5L]]))
  testthat::expect_equal(res$value_status[[5L]], "nil")
  testthat::expect_true(is.na(res$value[[7L]]))
  testthat::expect_equal(res$value_status[[7L]], "missing")
  testthat::expect_equal(res$value[[8L]], 1114.9)
  testthat::expect_equal(res$footnote_keys[[8L]], "2)")
  testthat::expect_equal(res$value[[9L]], 9.6)
  testthat::expect_equal(res$value[[10L]], 35834)
  testthat::expect_equal(res$value_status[[10L]], "parenthesized")
  testthat::expect_equal(res$value[[11L]], 25100)
  testthat::expect_true(is.na(res$value[[12L]]))
  testthat::expect_equal(res$value_status[[12L]], "uncertain")
  testthat::expect_true(is.na(res$value[[13L]]))
  testthat::expect_equal(res$value_status[[13L]], "unparsed")
  testthat::expect_true(is.na(res$value[[14L]]))
  testthat::expect_equal(res$value_status[[14L]], "nil")

  # Units preserved verbatim
  testthat::expect_equal(
    res$unit[1:2],
    c("1000 ha", "1000 quintals")
  )

  # Year-aware polity resolution keeps unmatched rows with NA
  testthat::expect_equal(res$polity_code[[1L]], "ALB-1913-2025")
  testthat::expect_equal(res$polity_code[[3L]], "DEU-1938-1945")
  testthat::expect_true(is.na(res$polity_code[[4L]]))
  testthat::expect_true(is.na(res$polity_code[[11L]]))
  testthat::expect_true(is.na(res$polity_code[[12L]]))

  # Value vs status invariant across every row
  has_num_status <- res$value_status %in%
    c("reported", "provisional", "parenthesized")
  testthat::expect_true(all(!is.na(res$value[has_num_status])))
  testthat::expect_true(all(is.na(res$value[!has_num_status])))
})

testthat::test_that("read_diga_crop_export satisfies pointblank column expectations", {
  testthat::skip_if_not_installed("pointblank")

  td <- withr::local_tempdir()
  fp <- file.path(td, "iia-1938-39_maize.csv")
  .diga_write_csv(.diga_fixture_long_iia(), fp)
  res <- whep::read_diga_crop_export(fp)

  pointblank::expect_col_exists(
    res,
    columns = c(
      "polity_code",
      "territory",
      "territory_raw",
      "item",
      "period",
      "year",
      "year_start",
      "year_end",
      "period_type",
      "variable",
      "value",
      "value_raw",
      "value_status",
      "unit",
      "source_slug",
      "source_file",
      "diga_ref"
    )
  )
  pointblank::expect_col_vals_not_null(
    res,
    columns = c(
      "variable",
      "value_status",
      "source_slug",
      "source_file",
      "diga_ref"
    )
  )
  pointblank::expect_col_vals_in_set(
    res,
    columns = "value_status",
    set = c(
      "reported",
      "provisional",
      "parenthesized",
      "nil",
      "missing",
      "blank",
      "braced",
      "uncertain",
      "unparsed"
    )
  )
  pointblank::expect_col_vals_in_set(
    res,
    columns = "period_type",
    set = c("single_year", "split_year", "multi_year", NA_character_)
  )
})

# -- Wide format (FAO 1949-style) tests ----------------------------------------

testthat::test_that("read_diga_crop_export parses wide FAO CSV, head metadata, and R52 cell refs", {
  td <- withr::local_tempdir()
  fp <- file.path(td, "p56_crops.csv")
  .diga_write_csv(.diga_fixture_wide_fao(), fp)
  .diga_write_csv(.diga_fixture_head_fao(), file.path(td, "p56_head.csv"))

  res <- whep::read_diga_crop_export(fp)

  testthat::expect_equal(nrow(res), nrow(.diga_fixture_wide_fao()) * 4L)
  testthat::expect_true(all(res$source_slug == "fao-crops-1949"))
  testthat::expect_true(all(res$source_file == "p56_crops.csv"))
  testthat::expect_true(all(res$item == "dry peas"))

  # Variable normalization & units extracted from single-table p56_head.csv
  testthat::expect_setequal(
    unique(res$variable),
    c("area", "yield", "production")
  )
  area_units <- unique(res$unit[res$variable == "area"])
  yield_units <- unique(res$unit[res$variable == "yield"])
  prod_units <- unique(res$unit[res$variable == "production"])
  testthat::expect_equal(area_units, "1 000 hectares")
  testthat::expect_equal(yield_units, "100 kg/hectare")
  testthat::expect_equal(prod_units, "1 000 metric tons")

  # Cell-level R52 provenance <_ref>/<column>
  alg_34 <- res |>
    dplyr::filter(.data$territory == "Algeria", .data$period == "1934-38")
  testthat::expect_equal(nrow(alg_34), 1L)
  testthat::expect_equal(
    alg_34$diga_ref,
    "fao-crops-1949/p56/crops@18/r002/area_1934_38"
  )
  testthat::expect_equal(alg_34$value, 7)
  testthat::expect_equal(alg_34$footnote_keys, "12)")
  testthat::expect_equal(alg_34$value_status, "reported")

  # Provisional values: both "5) * 1" and "(* 120)"
  sm_34 <- res |>
    dplyr::filter(
      .data$territory == "Spanish Morocco",
      .data$period == "1934-38"
    )
  testthat::expect_equal(sm_34$value, 1)
  testthat::expect_equal(sm_34$footnote_keys, "5)")
  testthat::expect_equal(sm_34$value_status, "provisional")

  bc_prod <- res |>
    dplyr::filter(
      .data$territory == "Belgian Congo",
      .data$variable == "production"
    )
  testthat::expect_equal(bc_prod$value, 120)
  testthat::expect_equal(bc_prod$value_status, "provisional")

  # Parenthesized decimal "(0.6)" and space-thousands "4 800"
  za_prod <- res |>
    dplyr::filter(
      .data$territory == "U. of S. Africa",
      .data$variable == "production"
    )
  testthat::expect_equal(za_prod$value, 0.6)
  testthat::expect_equal(za_prod$value_status, "parenthesized")
  # Default polity_source = NULL does not assume fao1952 alias equivalence
  testthat::expect_true(is.na(za_prod$polity_code))

  world_34 <- res |>
    dplyr::filter(
      .data$territory == "WORLD TOTAL (excl. U.S.S.R.)",
      .data$period == "1934-38"
    )
  testthat::expect_equal(world_34$value, 4800)
  testthat::expect_true(is.na(world_34$polity_code))

  # Blank heading row kept visibly with value_status == "blank"
  afr <- res |>
    dplyr::filter(.data$territory == "AFRICA")
  testthat::expect_true(all(afr$value_status == "blank"))
  testthat::expect_true(all(is.na(afr$polity_code)))

  # Explicit polity_source = "fao1952" resolves source-scoped alias
  res_fao <- whep::read_diga_crop_export(fp, polity_source = "fao1952")
  za_1948 <- res_fao |>
    dplyr::filter(.data$territory == "U. of S. Africa", .data$year == 1948L)
  testthat::expect_true(all(za_1948$polity_code == "ZAF-1910-2025"))
})

testthat::test_that("wide parser handles braced cells, unit suffixes, inline crop, and multi-table heads", {
  td <- withr::local_tempdir()

  # Braced figures + inline crop + multi-table head (must not guess crop/units)
  wide_braced <- tibble::tribble(
    ~`_ref`,                            ~label,       ~crop, ~planted_1948, ~harvested_1948, ~prod_1948_1000q,
    "fao-crops-1949/p100/t49@1/r002",   "Pakistan",   "M",   "{ 1 372",     "1,114.9",       "595 }",
    "fao-crops-1949/p100/t49@1/r003",   "Australia",  "S",   "10",          "9",             "12"
  )
  multi_head <- tibble::tribble(
    ~`_ref`,                           ~text,
    "fao-crops-1949/p100/head@1/r001", "TABLE 49. - JUTE",
    "fao-crops-1949/p100/head@1/r002", "TABLE 50. - ABACA"
  )
  fp <- file.path(td, "p100_t49.csv")
  .diga_write_csv(wide_braced, fp)
  .diga_write_csv(multi_head, file.path(td, "p100_head.csv"))

  res <- whep::read_diga_crop_export(fp)
  testthat::expect_setequal(
    unique(res$variable),
    c("area_planted", "area_harvested", "production")
  )
  testthat::expect_equal(
    res$value_status[res$value_raw == "{ 1 372"],
    "braced"
  )
  testthat::expect_true(is.na(res$value[res$value_raw == "{ 1 372"]))
  testthat::expect_equal(res$value[res$value_raw == "1,114.9"], 1114.9)
  testthat::expect_equal(
    unique(res$unit[res$variable == "production"]),
    "1000q"
  )
  testthat::expect_true(all(is.na(res$unit[res$variable == "area_planted"])))
  testthat::expect_setequal(unique(res$item), c("M", "S"))

  # Explicit crop and source_slug override works, and missing _ref yields NA
  no_ref_fp <- file.path(td, "custom_book.csv")
  .diga_write_csv(
    tibble::tribble(
      ~label,      ~area_1899_00,
      "Australia", "10"
    ),
    no_ref_fp
  )
  res_override <- whep::read_diga_crop_export(
    no_ref_fp,
    source_slug = "custom-slug",
    crop = "wheat",
    resolve_polity = FALSE
  )
  testthat::expect_equal(res_override$source_slug, "custom-slug")
  testthat::expect_equal(res_override$item, "wheat")
  testthat::expect_true(is.na(res_override$diga_ref))
  testthat::expect_equal(res_override$year_start, 1899L)
  testthat::expect_equal(res_override$year_end, 1900L)
  testthat::expect_equal(res_override$period_type, "split_year")
})

# -- Directory reader tests ----------------------------------------------------

testthat::test_that("read_diga_exports_dir binds multiple crop files and skips dig-a sidecars", {
  td <- withr::local_tempdir()
  book_dir <- file.path(td, "fao-crops-1949")
  dir.create(book_dir)

  .diga_write_csv(
    .diga_fixture_wide_fao(),
    file.path(book_dir, "p56_crops.csv")
  )
  .diga_write_csv(.diga_fixture_head_fao(), file.path(book_dir, "p56_head.csv"))
  .diga_write_csv(
    tibble::tibble(
      `_ref` = "fao-crops-1949/p56/crops@18/r002",
      column = "area_1948",
      status = "as read"
    ),
    file.path(book_dir, "p56_crops.csv.status.csv")
  )
  .diga_write_csv(
    tibble::tibble(
      `_ref` = "fao-crops-1949/p56/footnotes@1/r001",
      key = "1)",
      text = "note"
    ),
    file.path(book_dir, "p56_footnotes.csv")
  )
  .diga_write_csv(
    tibble::tibble(
      `_ref` = "fao-crops-1949/p100/fn49@1/r001",
      key = "1)",
      text = "note"
    ),
    file.path(book_dir, "p100_fn49.csv")
  )
  .diga_write_csv(
    tibble::tibble(
      `_ref` = "fao-crops-1949/p2/contents@1/r001",
      title = "Wheat",
      page = "21"
    ),
    file.path(book_dir, "p2_contents.csv")
  )
  .diga_write_csv(
    tibble::tibble(`_ref` = "fao-crops-1949/p21/text@1/r001", text = "prose"),
    file.path(book_dir, "p21_text.csv")
  )
  .diga_write_csv(
    .diga_fixture_long_iia()[1:2, ],
    file.path(book_dir, "iia-1938-39_maize.csv")
  )

  out <- whep::read_diga_exports_dir(book_dir)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_setequal(
    unique(out$source_file),
    c("iia-1938-39_maize.csv", "p56_crops.csv")
  )
  testthat::expect_equal(nrow(out), 2L + nrow(.diga_fixture_wide_fao()) * 4L)
  testthat::expect_true(rlang::has_name(out, "polity_code"))

  # Recursive discovery finds nested subdirectories
  nested <- file.path(book_dir, "sub")
  dir.create(nested)
  .diga_write_csv(
    .diga_fixture_long_iia()[1L, ],
    file.path(nested, "extra.csv")
  )
  out_rec <- whep::read_diga_exports_dir(book_dir, recursive = TRUE)
  testthat::expect_equal(nrow(out_rec), nrow(out) + 1L)
  testthat::expect_true("extra.csv" %in% out_rec$source_file)
})

# -- Empty inputs & failure branches -------------------------------------------

testthat::test_that("read_diga_crop_export returns typed 0-row tibble for header-only CSVs", {
  td <- withr::local_tempdir()

  long_empty <- file.path(td, "empty_long.csv")
  .diga_write_csv(.diga_fixture_long_iia()[0L, ], long_empty)
  out_long <- whep::read_diga_crop_export(long_empty)
  testthat::expect_equal(nrow(out_long), 0L)
  testthat::expect_true(rlang::has_name(out_long, "polity_code"))
  testthat::expect_type(out_long$value, "double")
  testthat::expect_type(out_long$year, "integer")
  testthat::expect_type(out_long$diga_ref, "character")

  wide_empty <- file.path(td, "empty_wide.csv")
  .diga_write_csv(.diga_fixture_wide_fao()[0L, ], wide_empty)
  out_wide <- whep::read_diga_crop_export(wide_empty, resolve_polity = FALSE)
  testthat::expect_equal(nrow(out_wide), 0L)
  testthat::expect_false(rlang::has_name(out_wide, "polity_code"))
  testthat::expect_type(out_wide$value, "double")
})

testthat::test_that("read_diga_crop_export and read_diga_exports_dir abort cleanly on invalid inputs", {
  td <- withr::local_tempdir()

  # Invalid / missing paths
  testthat::expect_error(
    whep::read_diga_crop_export(""),
    class = "whep_diga_invalid_path"
  )
  testthat::expect_error(
    whep::read_diga_crop_export(NA_character_),
    class = "whep_diga_invalid_path"
  )
  testthat::expect_error(
    whep::read_diga_crop_export(file.path(td, "missing.csv")),
    class = "whep_diga_missing_file"
  )
  testthat::expect_error(
    whep::read_diga_crop_export(td),
    class = "whep_diga_missing_file"
  )
  testthat::expect_error(
    whep::read_diga_exports_dir(""),
    class = "whep_diga_invalid_path"
  )
  testthat::expect_error(
    whep::read_diga_exports_dir(file.path(td, "no-such-dir")),
    class = "whep_diga_missing_dir"
  )

  # Empty directory or sidecar-only directory
  sidecar_only <- file.path(td, "sidecars")
  dir.create(sidecar_only)
  .diga_write_csv(
    tibble::tibble(`_ref` = "a", text = "b"),
    file.path(sidecar_only, "p1_head.csv")
  )
  testthat::expect_error(
    whep::read_diga_exports_dir(sidecar_only),
    class = "whep_diga_empty_dir"
  )

  # Unrecognized format & missing required columns
  bad_fp <- file.path(td, "malformed.csv")
  .diga_write_csv(tibble::tibble(foo = "a", bar = "b"), bad_fp)
  testthat::expect_error(
    whep::read_diga_crop_export(bad_fp),
    class = "whep_diga_unknown_format"
  )
  testthat::expect_error(
    whep::read_diga_crop_export(bad_fp, format = "long"),
    class = "whep_diga_missing_columns"
  )
  testthat::expect_error(
    whep::read_diga_crop_export(bad_fp, format = "wide"),
    class = "whep_diga_missing_columns"
  )

  # Invalid optional arguments
  ok_fp <- file.path(td, "ok.csv")
  .diga_write_csv(.diga_fixture_long_iia()[1L, ], ok_fp)
  testthat::expect_error(
    whep::read_diga_crop_export(ok_fp, resolve_polity = NA),
    class = "whep_diga_invalid_arg"
  )
  testthat::expect_error(
    whep::read_diga_crop_export(ok_fp, source_slug = ""),
    class = "whep_diga_invalid_arg"
  )
  testthat::expect_error(
    whep::read_diga_exports_dir(td, pattern = NULL),
    class = "whep_diga_invalid_arg"
  )
  testthat::expect_error(
    whep::read_diga_exports_dir(td, recursive = "yes"),
    class = "whep_diga_invalid_arg"
  )
})
