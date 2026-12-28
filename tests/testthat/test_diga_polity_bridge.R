# Offline tests for resolve_diga_polities() (zero network / external I/O)

.dpb_write_csv <- function(df, path) {
  readr::write_csv(df, path, na = "")
  invisible(path)
}

.dpb_check_invariants <- function(res, n_expected) {
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), n_expected)
  testthat::expect_type(res$polity_code, "character")
  testthat::expect_type(res$polity_resolution_status, "character")
  testthat::expect_false(anyNA(res$polity_resolution_status))
  testthat::expect_true(all(
    res$polity_resolution_status %in%
      c("preserved", "resolved", "unmapped", "non_polity_aggregate")
  ))

  # Bijection invariant: status <-> NA-ness of polity_code
  has_code <- !is.na(res$polity_code)
  expect_code <- res$polity_resolution_status %in% c("preserved", "resolved")
  testthat::expect_identical(has_code, expect_code)

  # Every newly resolved code must be a live WHEP polity in whep::polities
  new_codes <- res$polity_code[res$polity_resolution_status == "resolved"]
  if (length(new_codes) > 0L) {
    testthat::expect_no_error(
      whep::validate_polity_keys(
        new_codes,
        allow_na = FALSE,
        check_registry = TRUE
      )
    )
  }
  invisible(res)
}

# -- Integration with read_diga_crop_export() and read_diga_exports_dir() ------

testthat::test_that("resolve_diga_polities integrates cleanly with read_diga_crop_export() long & wide", {
  td <- withr::local_tempdir()

  iia_fp <- file.path(td, "iia-1938-39_maize.csv")
  .dpb_write_csv(
    tibble::tribble(
      ~crop,   ~region,   ~line_fr,     ~line_en,                        ~variable, ~unit,     ~period,      ~value_printed, ~ref,
      "maize", "EUROPE.", "Albanie",    "Albania",                       "area",    "1000 ha", "1938",       "93",           "iia-1938-39/p318/crops@81/r003/c07",
      "maize", "EUROPE.", "Allemagne",  "Germany 1)",                    "area",    "1000 ha", "1928-1932",  "2",            "iia-1938-39/p318/crops@81/r004/c01",
      "maize", "AFRIQUE", "Somalie",    "Somalia",                       "area",    "1000 ha", "1938",       "12",           "iia-1938-39/p318/crops@81/r020/c07",
      "maize", "EUROPE.", "France",     "France",                        "area",    "1000 ha", "1933-34",    "90",           "iia-1938-39/p318/crops@81/r003/c02",
      "maize", "EUROPE.", "Totaux",     "Totals",                        "area",    "1000 ha", "1938",       "500",          "iia-1938-39/p318/crops@81/r040/c07",
      "maize", "EUROPE.", "b)",         "b)",                            "area",    "1000 ha", "1938",       "9",            "iia-1938-39/p318/crops@81/r012/c07",
      "maize", "AFRIQUE", "Atlantis",   "Atlantis",                      "area",    "1000 ha", "1938",       "1",            "iia-1938-39/p318/crops@81/r050/c07"
    ),
    iia_fp
  )

  # Path 1: read_diga_crop_export(resolve_polity = FALSE) |> resolve_diga_polities()
  raw_iia <- whep::read_diga_crop_export(iia_fp, resolve_polity = FALSE)
  res_fresh <- whep::resolve_diga_polities(raw_iia)
  .dpb_check_invariants(res_fresh, nrow(raw_iia))
  testthat::expect_identical(
    names(res_fresh)[1:2],
    c("polity_code", "polity_resolution_status")
  )
  testthat::expect_identical(
    res_fresh$polity_code,
    c(
      "ALB-1913-2025",
      "DEU-1920-1938",
      "ITS-1908-1960",
      "FRA-1919-2025",
      NA_character_,
      NA_character_,
      NA_character_
    )
  )
  testthat::expect_identical(
    res_fresh$polity_resolution_status,
    c(
      "resolved",
      "resolved",
      "resolved",
      "resolved",
      "non_polity_aggregate",
      "unmapped",
      "unmapped"
    )
  )

  # Path 2: read_diga_crop_export(resolve_polity = TRUE) |> resolve_diga_polities()
  pre_iia <- whep::read_diga_crop_export(iia_fp, resolve_polity = TRUE)
  res_fill <- whep::resolve_diga_polities(pre_iia, overwrite = FALSE)
  .dpb_check_invariants(res_fill, nrow(pre_iia))
  # Identical column layout regardless of resolve_polity = TRUE/FALSE upstream
  testthat::expect_identical(names(res_fill), names(res_fresh))
  testthat::expect_identical(res_fill$polity_code, res_fresh$polity_code)
  # Row 1 (Albania 1938) was already resolved upstream -> "preserved";
  # Rows 2-4 (Germany 1928-1932, Somalia 1938, France 1933-34) were NA -> "resolved"
  testthat::expect_identical(
    res_fill$polity_resolution_status,
    c(
      "preserved",
      "resolved",
      "resolved",
      "resolved",
      "non_polity_aggregate",
      "unmapped",
      "unmapped"
    )
  )

  # Wide FAO 1949 directory via read_diga_exports_dir()
  fao_dir <- file.path(td, "fao-crops-1949")
  dir.create(fao_dir)
  .dpb_write_csv(
    tibble::tribble(
      ~`_ref`,                           ~label,                         ~area_1934_38, ~area_1948,
      "fao-crops-1949/p56/crops@1/r001", "AFRICA",                       "",            "",
      "fao-crops-1949/p56/crops@1/r002", "U. of S. Africa 13)",          "14",          "16",
      "fao-crops-1949/p56/crops@1/r003", "Germany",                      "200",         "180",
      "fao-crops-1949/p56/crops@1/r004", "Australia",                    "50",          "60",
      "fao-crops-1949/p56/crops@1/r005", "WORLD TOTAL (excl. U.S.S.R.)", "5000",        "5100"
    ),
    file.path(fao_dir, "p56_crops.csv")
  )

  fao_tbl <- whep::read_diga_exports_dir(fao_dir, resolve_polity = FALSE)
  res_fao <- whep::resolve_diga_polities(fao_tbl)
  .dpb_check_invariants(res_fao, nrow(fao_tbl))

  # Germany 1934-38 crosses 1938 boundary change -> NA/unmapped; 1948 -> DEU-1945-1949
  deu_34 <- dplyr::filter(
    res_fao,
    .data$territory == "Germany",
    .data$period == "1934-38"
  )
  deu_48 <- dplyr::filter(
    res_fao,
    .data$territory == "Germany",
    .data$year == 1948L
  )
  testthat::expect_true(is.na(deu_34$polity_code))
  testthat::expect_identical(deu_34$polity_resolution_status, "unmapped")
  testthat::expect_identical(deu_48$polity_code, "DEU-1945-1949")
  testthat::expect_identical(deu_48$polity_resolution_status, "resolved")

  # U. of S. Africa resolves via inferred fao1952 in both 1934-38 and 1948
  zaf <- dplyr::filter(res_fao, .data$territory == "U. of S. Africa")
  testthat::expect_true(all(zaf$polity_code == "ZAF-1910-2025"))
  testthat::expect_true(all(zaf$polity_resolution_status == "resolved"))

  # Aggregates classified explicitly
  aggs <- dplyr::filter(
    res_fao,
    .data$territory %in% c("AFRICA", "WORLD TOTAL (excl. U.S.S.R.)")
  )
  testthat::expect_true(all(is.na(aggs$polity_code)))
  testthat::expect_true(all(
    aggs$polity_resolution_status == "non_polity_aggregate"
  ))
})

# -- overwrite = FALSE vs overwrite = TRUE and idempotency ---------------------

testthat::test_that("overwrite controls preservation of existing polity_code and re-runs are idempotent", {
  obs <- tibble::tribble(
    ~polity_code,    ~territory,        ~year, ~source_slug,
    "REU-1816-1946", "R\u00e9union",    1946L, "fao-crops-1949",
    "CUSTOM-CODE",   "Albania",         1938L, "iia-1938-39",
    "",              "Somalia",         1938L, "iia-1938-39",
    NA_character_,   "U. of S. Africa", 1948L, "fao-crops-1949",
    NA_character_,   "WORLD TOTAL",     1948L, "fao-crops-1949"
  )

  kept <- whep::resolve_diga_polities(obs, overwrite = FALSE)
  .dpb_check_invariants(kept, nrow(obs))
  testthat::expect_identical(
    kept$polity_code,
    c(
      "REU-1816-1946",
      "CUSTOM-CODE",
      "ITS-1908-1960",
      "ZAF-1910-2025",
      NA_character_
    )
  )
  testthat::expect_identical(
    kept$polity_resolution_status,
    c("preserved", "preserved", "resolved", "resolved", "non_polity_aggregate")
  )

  # overwrite = TRUE re-resolves every row (updating Reunion 1946 under fao1952)
  over <- whep::resolve_diga_polities(obs, overwrite = TRUE)
  .dpb_check_invariants(over, nrow(obs))
  testthat::expect_identical(
    over$polity_code,
    c(
      "REU-1946-2025",
      "ALB-1913-2025",
      "ITS-1908-1960",
      "ZAF-1910-2025",
      NA_character_
    )
  )
  testthat::expect_identical(
    over$polity_resolution_status,
    c("resolved", "resolved", "resolved", "resolved", "non_polity_aggregate")
  )

  # Calling again with overwrite = FALSE is idempotent and keeps column schema
  again <- whep::resolve_diga_polities(over, overwrite = FALSE)
  .dpb_check_invariants(again, nrow(obs))
  testthat::expect_identical(names(again), names(over))
  testthat::expect_identical(again$polity_code, over$polity_code)
  testthat::expect_identical(
    again$polity_resolution_status,
    c(
      "preserved",
      "preserved",
      "preserved",
      "preserved",
      "non_polity_aggregate"
    )
  )
})

# -- Source namespace inference and explicit source override -------------------

testthat::test_that("source inference handles source_slug, source_book, source, ref, and mixed books", {
  # Mixed books via source_book column
  mixed <- tibble::tribble(
    ~country,               ~year, ~source_book,
    "Somalia",              1938L, "iia-1938-39",
    "U. of S. Africa",      1948L, "fao-crops-1949",
    "China (22 provinces)", 1948L, "fao-crops-1949",
    "U. of S. Africa",      1948L, "custom-book-1948",
    "Albania",              1938L, NA_character_
  )
  res <- whep::resolve_diga_polities(mixed)
  .dpb_check_invariants(res, nrow(mixed))
  testthat::expect_identical(
    res$polity_code,
    c(
      "ITS-1908-1960",
      "ZAF-1910-2025",
      "CHN-P22-1939-1953",
      NA_character_,
      "ALB-1913-2025"
    )
  )
  testthat::expect_identical(
    res$polity_resolution_status,
    c("resolved", "resolved", "resolved", "unmapped", "resolved")
  )

  # Explicit scalar source overrides inferred source_book
  res_override <- whep::resolve_diga_polities(
    mixed,
    source = "unrecognized-explicit-ns"
  )
  .dpb_check_invariants(res_override, nrow(mixed))
  testthat::expect_true(all(is.na(res_override$polity_code[1:4])))
  testthat::expect_identical(res_override$polity_code[[5L]], "ALB-1913-2025")

  # Explicit per-row vector source (including NA for unscoped rows)
  res_vec <- whep::resolve_diga_polities(
    dplyr::select(mixed, -source_book),
    source = c("iia", "fao1952", "fao1952", NA_character_, NA_character_)
  )
  testthat::expect_identical(res_vec$polity_code, res$polity_code)

  # Raw dig-a table carrying `source` column or `ref` / `_ref` prefix
  from_source_col <- tibble::tibble(
    area = c("North Borneo", "Somalia"),
    year = c(1948L, 1938L),
    source = c("fao1952", "iia")
  )
  res_src <- whep::resolve_diga_polities(from_source_col)
  testthat::expect_identical(
    res_src$polity_code,
    c("BNB-1881-1963", "ITS-1908-1960")
  )

  from_ref <- tibble::tibble(
    line_en = c("Somalia", "U. of S. Africa 13)"),
    period = c("1938", "1948"),
    ref = c(
      "iia-1938-39/p318/crops@1/r1/c1",
      "fao-crops-1949/p56/crops@1/r1/area_1948"
    )
  )
  res_ref <- whep::resolve_diga_polities(from_ref)
  testthat::expect_identical(
    res_ref$polity_code,
    c("ITS-1908-1960", "ZAF-1910-2025")
  )

  # Exact known alias namespaces (e.g. "iia-cotton") pass through without
  # being collapsed onto "iia"
  testthat::expect_identical(
    whep:::.dpb_infer_source_ns(c(
      "iia-1938-39",
      "IIA-1927-28",
      "iia-cotton",
      "fao-crops-1949",
      "fao1952",
      "unknown-slug",
      NA_character_
    )),
    c(
      "iia",
      "iia",
      "iia-cotton",
      "fao1952",
      "fao1952",
      NA_character_,
      NA_character_
    )
  )
})

# -- Multi-year ranges, character period columns, yearless mode, back_cast -----

testthat::test_that("multi-year ranges require unanimous polity agreement and support period / yearless modes", {
  rng <- tibble::tribble(
    ~territory,  ~year_start, ~year_end, ~source_slug,
    "Germany",   1928L,       1932L,     "iia-1938-39",
    "Germany",   1934L,       1938L,     "fao-crops-1949",
    "Pakistan",  1934L,       1938L,     "fao-crops-1949",
    "France",    1933L,       1934L,     "iia-1938-39",
    "Australia", 1948L,       1948L,     "fao-crops-1949",
    "Germany",   1934L,       NA,        "iia-1938-39"
  )
  res <- whep::resolve_diga_polities(rng)
  .dpb_check_invariants(res, nrow(rng))
  testthat::expect_identical(
    res$polity_code,
    c(
      "DEU-1920-1938",
      NA_character_,
      NA_character_,
      "FRA-1919-2025",
      "AUS-1901-2025",
      NA_character_
    )
  )
  testthat::expect_identical(
    res$polity_resolution_status,
    c("resolved", "unmapped", "unmapped", "resolved", "resolved", "unmapped")
  )

  # Explicit character period column via year_col = "period"
  per_tbl <- tibble::tribble(
    ~territory,  ~period,           ~source_slug,
    "Germany",   "1928-1932",       "iia-1938-39",
    "Germany",   "1934-38",         "fao-crops-1949",
    "France",    "1928-29/1932-33", "iia-1938-39",
    "Albania",   "1938",            "iia-1938-39",
    "Germany",   "not-a-period",    "iia-1938-39"
  )
  res_per <- whep::resolve_diga_polities(per_tbl, year_col = "period")
  .dpb_check_invariants(res_per, nrow(per_tbl))
  testthat::expect_identical(
    res_per$polity_code,
    c(
      "DEU-1920-1938",
      NA_character_,
      "FRA-1919-2025",
      "ALB-1913-2025",
      NA_character_
    )
  )

  # year_col = NULL forces yearless resolution (ignores year and year_start/end)
  yr_tbl <- tibble::tribble(
    ~territory, ~year, ~year_start, ~year_end, ~source_slug,
    "Germany",  1938L, 1938L,       1938L,     "iia-1938-39",
    "Belgium",  1938L, 1938L,       1938L,     "iia-1938-39"
  )
  res_yl <- whep::resolve_diga_polities(yr_tbl, year_col = NULL)
  .dpb_check_invariants(res_yl, nrow(yr_tbl))
  testthat::expect_true(is.na(res_yl$polity_code[[1L]]))
  testthat::expect_identical(res_yl$polity_code[[2L]], "BEL-1831-2025")

  # Observation-only guard: back_cast = FALSE never uses back_cast aliases
  bc <- whep::polity_label_aliases |>
    dplyr::filter(
      !is.na(.data$disposition),
      .data$disposition == "back_cast",
      !is.na(.data$year_start),
      !is.na(.data$source)
    )
  if (nrow(bc) > 0L) {
    ex <- bc[1L, ]
    bc_tbl <- tibble::tibble(
      territory = ex$source_label,
      year = as.integer(ex$year_start)
    )
    res_bc <- whep::resolve_diga_polities(bc_tbl, source = ex$source)
    expected_bc <- whep::resolve_polity_label(
      ex$source_label,
      source = ex$source,
      year = as.integer(ex$year_start),
      back_cast = FALSE
    )
    testthat::expect_identical(res_bc$polity_code, expected_bc)
  }
})

# -- Non-polity aggregate detection & registry collision safety ----------------

testthat::test_that("non-polity aggregate detector handles yearbook headings without colliding with polities", {
  # Invariant: zero collisions with live whep::polities or polity_label_aliases
  live_pol <- whep::polities[
    whep:::.polity_is_live(whep::polities$wiki_status),
  ]
  testthat::expect_false(any(
    whep:::.dpb_is_non_polity_agg(live_pol$polity_name)
  ))
  testthat::expect_false(any(
    whep:::.dpb_is_non_polity_agg(whep::polity_label_aliases$source_label)
  ))

  labels <- tibble::tribble(
    ~territory,                                          ~expected_status,
    "AFRICA",                                            "non_polity_aggregate",
    "AFRICA (concl.)",                                   "non_polity_aggregate",
    "ASIA (concluded)",                                  "non_polity_aggregate",
    "N. & CENT. AMERICA",                                "non_polity_aggregate",
    "Totals",                                            "non_polity_aggregate",
    "Totals $)",                                         "non_polity_aggregate",
    "General totals \u00a7): excluding U. S. S. R.",     "non_polity_aggregate",
    "NORTH. HEMIS. \u2014 Totals",                       "non_polity_aggregate",
    "WORLD TOTAL (excl. U.S.S.R.)",                      "non_polity_aggregate",
    "Excl. U.S.S.R.",                                    "non_polity_aggregate",
    "excluding the U. S. S. R.",                         "non_polity_aggregate",
    "Total area",                                        "unmapped",
    "\u00bb : total crop",                               "unmapped",
    "b)",                                                "unmapped",
    "",                                                  "unmapped",
    NA_character_,                                       "unmapped"
  )
  obs <- dplyr::mutate(labels, year = 1938L)
  res <- whep::resolve_diga_polities(obs)
  .dpb_check_invariants(res, nrow(obs))
  testthat::expect_true(all(is.na(res$polity_code)))
  testthat::expect_identical(
    res$polity_resolution_status,
    labels$expected_status
  )
})

# -- Territory column selection, zero-row tables, pointblank, error branches ---

testthat::test_that("territory_col auto-resolution, zero-row tables, and pointblank expectations pass", {
  # Custom territory_col and disambiguation when two candidates exist
  both <- tibble::tibble(
    territory = c("Albania", "Totals"),
    country = c("Atlantis", "Atlantis"),
    year = c(1938L, 1938L)
  )
  res_t <- whep::resolve_diga_polities(both, territory_col = "territory")
  testthat::expect_identical(res_t$polity_code, c("ALB-1913-2025", NA))
  testthat::expect_identical(
    res_t$polity_resolution_status,
    c("resolved", "non_polity_aggregate")
  )

  # Zero-row input preserves empty typed schema
  empty_no_pol <- tibble::tibble(territory = character(0L), year = integer(0L))
  res_e1 <- whep::resolve_diga_polities(empty_no_pol)
  .dpb_check_invariants(res_e1, 0L)
  testthat::expect_identical(
    names(res_e1),
    c("polity_code", "polity_resolution_status", "territory", "year")
  )

  empty_with_pol <- tibble::tibble(
    polity_code = character(0L),
    territory = character(0L),
    year = integer(0L)
  )
  res_e2 <- whep::resolve_diga_polities(empty_with_pol)
  .dpb_check_invariants(res_e2, 0L)
  testthat::expect_identical(names(res_e2), names(res_e1))

  # Pointblank schema assertions
  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(
    res_t,
    columns = c("polity_code", "polity_resolution_status")
  )
  pointblank::expect_col_vals_not_null(
    res_t,
    columns = "polity_resolution_status"
  )
  pointblank::expect_col_vals_in_set(
    res_t,
    columns = "polity_resolution_status",
    set = c("preserved", "resolved", "unmapped", "non_polity_aggregate")
  )
})

testthat::test_that("resolve_diga_polities aborts loudly on invalid inputs, ambiguous columns, and bad years", {
  base <- tibble::tibble(territory = "Albania", year = 1938L)

  # Non-data-frame input
  testthat::expect_error(
    whep::resolve_diga_polities("not a df"),
    class = "whep_diga_polity_invalid_data"
  )

  # Invalid overwrite flag
  testthat::expect_error(
    whep::resolve_diga_polities(base, overwrite = NA),
    class = "whep_diga_polity_invalid_arg"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(base, overwrite = c(TRUE, FALSE)),
    class = "whep_diga_polity_invalid_arg"
  )

  # Invalid source argument
  testthat::expect_error(
    whep::resolve_diga_polities(base, source = 123),
    class = "whep_diga_polity_invalid_arg"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(base, source = ""),
    class = "whep_diga_polity_invalid_arg"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(base, source = NA_character_),
    class = "whep_diga_polity_invalid_arg"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(base, source = c("iia", "fao1952")),
    class = "whep_diga_polity_invalid_arg"
  )

  # Ambiguous or missing territory_col
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(
      territory = "Albania",
      country = "Albania",
      year = 1938L
    )),
    class = "whep_diga_polity_ambiguous_col"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(nation = "Albania")),
    class = "whep_diga_polity_missing_col"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(base, territory_col = "missing_col"),
    class = "whep_diga_polity_missing_col"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(base, territory_col = ""),
    class = "whep_diga_polity_invalid_arg"
  )

  # Non-text territory_col or non-character existing polity_code
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(area = 231L, year = 1938L)),
    class = "whep_diga_polity_invalid_col"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(
      polity_code = 1L,
      territory = "Albania",
      year = 1938L
    )),
    class = "whep_diga_polity_invalid_col"
  )

  # Invalid or missing explicit year_col and bad year values/ranges
  testthat::expect_error(
    whep::resolve_diga_polities(base, year_col = ""),
    class = "whep_diga_polity_invalid_arg"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(base, year_col = "missing_yr"),
    class = "whep_diga_polity_missing_col"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(
      territory = "Albania",
      year = 1938.5
    )),
    class = "whep_diga_polity_invalid_year"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(
      territory = "Albania",
      year = as.Date("1938-01-01")
    )),
    class = "whep_diga_polity_invalid_year"
  )
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(
      territory = "Albania",
      year_start = 1938L,
      year_end = 1934L
    )),
    class = "whep_diga_polity_invalid_year"
  )

  # Even 0-row inputs validate missing columns loudly
  testthat::expect_error(
    whep::resolve_diga_polities(tibble::tibble(x = character(0L))),
    class = "whep_diga_polity_missing_col"
  )
})
