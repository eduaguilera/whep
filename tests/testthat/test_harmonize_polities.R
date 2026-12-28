testthat::test_that("harmonize_polity_keys resolves case, accent, punctuation, ISO3, and canonical codes", {
  raw <- tibble::tribble(
    ~country,                      ~year, ~val,
    "AFGHANISTAN",                 2000L,  1,
    "Afghanistan",                 2000L,  2,
    "C\u00f4te d'Ivoire",          2000L,  3,
    "Cote d'Ivoire",               2000L,  4,
    "C\u00f4te d\u2019Ivoire",     2000L,  5,
    "T\u00fcrkiye",                2000L,  6,
    "R\u00e9union",                2000L,  7,
    "S\u00e3o Tom\u00e9 and Pr\u00edncipe", 2000L, 8,
    "United States of America",    2000L,  9,
    "USA",                         2000L, 10,
    "  usa  ",                     2000L, 11,
    "  The Netherlands  ",         2000L, 12,
    "ESP",                         2000L, 13,
    "ESP-1800-2025",               2000L, 14,
    "  esp-1800-2025  ",           2000L, 15
  )

  out <- whep::harmonize_polity_keys(raw, label_col = "country")
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(
    out$polity_code,
    c(
      "AFG-1919-2025",
      "AFG-1919-2025",
      "CIV-1960-2025",
      "CIV-1960-2025",
      "CIV-1960-2025",
      "TUR-1920-2025",
      "REU-1946-2025",
      "STP-1800-2025",
      "USA-1959-2025",
      "USA-1959-2025",
      "USA-1959-2025",
      "NLD-1830-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025"
    )
  )
  testthat::expect_equal(nrow(attr(out, "polity_drop_log")), 0L)
  testthat::expect_invisible(whep::validate_polity_keys(out))

  # Idempotent when run again on the canonical polity_code column.
  out2 <- whep::harmonize_polity_keys(out, label_col = polity_code)
  testthat::expect_equal(out2$polity_code, out$polity_code)

  # Unquoted label_col, string-variable column names, factor input, and custom
  # output column name work.
  fac <- raw |>
    dplyr::mutate(country = factor(country))
  out_custom <- whep::harmonize_polity_keys(
    fac,
    label_col = country,
    polity_col = "reporting_polity_code"
  )
  testthat::expect_equal(out_custom$reporting_polity_code, out$polity_code)

  lbl_var <- "country"
  pcol_var <- "reporting_polity_code"
  out_var <- whep::harmonize_polity_keys(
    raw,
    label_col = lbl_var,
    polity_col = pcol_var
  )
  testthat::expect_equal(out_var[[pcol_var]], out$polity_code)
  testthat::expect_invisible(
    whep::validate_polity_keys(out_var, polity_col = pcol_var)
  )
})

testthat::test_that("harmonize_polity_keys disambiguates historical entities by year and source", {
  hist_tbl <- tibble::tribble(
    ~area,          ~year,
    "USSR",         1930L,
    "USSR",         1980L,
    "Yugoslavia",   1930L,
    "Yugoslavia",   1980L,
    "Germany",      1930L,
    "Germany",      1940L,
    "Germany",      1970L,
    "Germany",      2000L,
    "West Germany", 1970L,
    "East Germany", 1970L
  )

  out <- whep::harmonize_polity_keys(hist_tbl)
  testthat::expect_equal(
    out$polity_code,
    c(
      "F228-1921-1940",
      "F228-1945-1991",
      "F248-1920-1947",
      "F248-1947-1991",
      "DEU-1920-1938",
      "DEU-1938-1945",
      "DEU-1949-1990",
      "DEU-1990-2025",
      "F78-1949-1990",
      "F77-1949-1990"
    )
  )

  # Dissolved historical entities reported after dissolution do not fabricate a
  # successor polity and must trip the unmatched gate.
  dissolved <- tibble::tibble(
    area = c("USSR", "Yugoslavia"),
    year = c(2000L, 2000L)
  )
  err <- testthat::expect_error(
    whep::harmonize_polity_keys(dissolved),
    class = "whep_error_unmatched_polity"
  )
  testthat::expect_setequal(err$unmatched_labels, c("USSR", "Yugoslavia"))

  # Source-scoped aliases propagate cleanly through resolve_polity_label().
  scoped <- tibble::tibble(
    area = c("Cape Verde", "Cape Verde"),
    year = c(1970L, 1990L)
  )
  out_scoped <- whep::harmonize_polity_keys(
    scoped,
    source = "lassaletta-grassland-share"
  )
  testthat::expect_equal(
    out_scoped$polity_code,
    c("CPV-1886-1975", "CPV-1975-2025")
  )
})

testthat::test_that("yearless tables require explicit reference_year for multi-period polities", {
  single_period <- tibble::tibble(
    area = c("Spain", "United States of America", "ESP-1800-2025")
  )
  out_single <- whep::harmonize_polity_keys(single_period)
  testthat::expect_equal(
    out_single$polity_code,
    c("ESP-1800-2025", "USA-1959-2025", "ESP-1800-2025")
  )

  multi_period <- tibble::tibble(
    area = c("AFGHANISTAN", "France", "Germany")
  )
  err <- testthat::expect_error(
    whep::harmonize_polity_keys(multi_period),
    class = "whep_error_unmatched_polity"
  )
  testthat::expect_match(conditionMessage(err), "reference_year")
  testthat::expect_setequal(
    err$unmatched_labels,
    c("AFGHANISTAN", "France", "Germany")
  )

  out_ref <- whep::harmonize_polity_keys(multi_period, reference_year = 2000L)
  testthat::expect_equal(
    out_ref$polity_code,
    c("AFG-1919-2025", "FRA-1919-2025", "DEU-1990-2025")
  )

  # Combining a present year_col with reference_year aborts; year_col = NULL
  # overrides explicitly.
  with_yr <- tibble::tibble(area = "Germany", year = 1970L)
  testthat::expect_error(
    whep::harmonize_polity_keys(with_yr, reference_year = 2000L),
    "cannot be combined"
  )
  out_override <- whep::harmonize_polity_keys(
    with_yr,
    year_col = NULL,
    reference_year = 2000L
  )
  testthat::expect_equal(out_override$polity_code, "DEU-1990-2025")

  # Explicitly naming a missing year_col aborts with whep_missing_column.
  testthat::expect_error(
    whep::harmonize_polity_keys(single_period, year_col = "yr"),
    class = "whep_missing_column"
  )
})

testthat::test_that("aggregates, bunkers, and blanks are dropped with logged provenance and never mapped to countries", {
  raw <- tibble::tribble(
    ~country,                ~year, ~value,
    "Spain",                 2000L,  10,
    "Africa",                2000L,  20,
    "Africa",                2001L,  21,
    "Oceania",               2000L,  30,
    "South America",         2000L,  40,
    "World",                 2000L,  50,
    "Annex I countries",     2000L,  60,
    "ANTARCTIC FISHERIES",   2000L,  70,
    "International Bunkers", 2000L,  80,
    "EU-27",                 2000L,  85,
    "",                      2000L,  90,
    "   ",                   2000L,  91,
    NA_character_,           2000L,  92,
    "USA",                   2000L, 100
  )

  log_file <- file.path(withr::local_tempdir(), "logs", "drops.csv")
  out <- NULL
  msg <- testthat::expect_message(
    out <- whep::harmonize_polity_keys(
      raw,
      label_col = "country",
      drop_log_path = log_file
    ),
    class = "whep_inform_polity_drops"
  )
  testthat::expect_equal(sum(msg$drop_log$n_rows), 12L)

  # Only the two real countries survive; no continent or bunker becomes CRI,
  # ROU, ZAF, or any other country.
  testthat::expect_equal(out$polity_code, c("ESP-1800-2025", "USA-1959-2025"))
  testthat::expect_equal(out$value, c(10, 100))

  drop_log <- attr(out, "polity_drop_log")
  testthat::expect_s3_class(drop_log, "tbl_df")
  testthat::expect_equal(sum(drop_log$n_rows), 12L)
  testthat::expect_equal(
    drop_log$n_rows[
      drop_log$raw_label == "Africa" & !is.na(drop_log$raw_label)
    ],
    2L
  )
  testthat::expect_equal(
    drop_log$reason[
      drop_log$raw_label == "ANTARCTIC FISHERIES" & !is.na(drop_log$raw_label)
    ],
    "bunker_non_territorial"
  )
  testthat::expect_true(file.exists(log_file))
  csv_log <- readr::read_csv(log_file, show_col_types = FALSE)
  testthat::expect_equal(sum(csv_log$n_rows), 12L)
  testthat::expect_equal(names(csv_log), names(drop_log))

  # Flag mode keeps every row, sets NA polity_code on aggregates, and records
  # explicit status and drop_reason.
  flagged <- whep::harmonize_polity_keys(
    raw,
    label_col = "country",
    aggregates = "flag"
  )
  testthat::expect_equal(nrow(flagged), nrow(raw))
  agg_rows <- flagged$harmonize_status == "aggregate"
  testthat::expect_equal(sum(agg_rows), 12L)
  testthat::expect_true(all(is.na(flagged$polity_code[agg_rows])))
  testthat::expect_false(anyNA(flagged$drop_reason[agg_rows]))
  testthat::expect_equal(
    flagged$polity_code[!agg_rows],
    c("ESP-1800-2025", "USA-1959-2025")
  )
  testthat::expect_true(all(is.na(flagged$drop_reason[!agg_rows])))
})

testthat::test_that("polity_aggregate_drop_list never collides with live polities or aliases", {
  drops <- whep::polity_aggregate_drop_list()
  testthat::expect_s3_class(drops, "tbl_df")
  testthat::expect_equal(names(drops), c("label", "reason", "source"))

  non_blank <- drops[!is.na(drops$label) & nzchar(drops$label), ]
  norm_drops <- whep:::.norm_polity_label(non_blank$label)
  testthat::expect_equal(anyDuplicated(norm_drops), 0L)

  pol <- whep::polities
  alive <- whep:::.polity_is_live(pol$wiki_status)
  pol_name_norm <- whep:::.norm_polity_name(pol$polity_name[alive])
  pol_full_norm <- whep:::.norm_polity_label(pol$polity_name[alive])
  pol_iso_norm <- tolower(trimws(stats::na.omit(pol$iso3_code[alive])))
  al_norm <- whep:::.norm_polity_label(whep::polity_label_aliases$source_label)

  testthat::expect_equal(intersect(norm_drops, pol_name_norm), character(0))
  testthat::expect_equal(intersect(norm_drops, pol_full_norm), character(0))
  testthat::expect_equal(intersect(norm_drops, pol_iso_norm), character(0))
  testthat::expect_equal(intersect(norm_drops, al_norm), character(0))

  # Namibia's ISO3 code ("NAM") must resolve to Namibia, never be dropped.
  nam <- whep::harmonize_polity_keys(tibble::tibble(area = "NAM", year = 2000L))
  testthat::expect_equal(nam$polity_code, "NAM-1990-2025")

  # Caller can extend the default drop-list or disable it completely.
  extended <- whep::polity_aggregate_drop_list(
    extra = c("My Regional Bloc" = "custom_bloc")
  )
  tbl <- tibble::tibble(
    area = c("Spain", "My Regional Bloc"),
    year = c(2000L, 2000L)
  )
  out_ext <- suppressMessages(whep::harmonize_polity_keys(
    tbl,
    drop_aggregates = extended
  ))
  testthat::expect_equal(out_ext$polity_code, "ESP-1800-2025")
  testthat::expect_equal(
    attr(out_ext, "polity_drop_log")$reason,
    "custom_bloc"
  )

  # Disabling drop_aggregates forces aggregates into the unmatched gate.
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = "Africa", year = 2000L),
      drop_aggregates = NULL
    ),
    class = "whep_error_unmatched_polity"
  )
})

testthat::test_that("unmatched gate enforces abort, warn, and keep modes with zero fuzzy guessing", {
  raw <- tibble::tibble(
    area = c("Spain", "Africa", "Narnia", "Span", "Atlantis"),
    year = rep(2000L, 5L)
  )
  log_file <- file.path(withr::local_tempdir(), "should_not_exist.csv")

  # Abort mode lists every unmatched non-aggregate label (never guesses "Span"
  # -> Spain!) and excludes properly dropped aggregates.
  err <- testthat::expect_error(
    whep::harmonize_polity_keys(raw, drop_log_path = log_file),
    class = "whep_error_unmatched_polity"
  )
  testthat::expect_setequal(
    err$unmatched_labels,
    c("Atlantis", "Narnia", "Span")
  )
  testthat::expect_false("Africa" %in% err$unmatched_labels)
  testthat::expect_false(file.exists(log_file))

  # Warn mode warns and preserves NA_character_ for unmatched labels.
  warned <- NULL
  w <- testthat::expect_warning(
    warned <- suppressMessages(
      whep::harmonize_polity_keys(raw, unmatched = "warn")
    ),
    class = "whep_warn_unmatched_polity"
  )
  testthat::expect_setequal(
    w$unmatched_labels,
    c("Atlantis", "Narnia", "Span")
  )
  testthat::expect_equal(
    warned$polity_code,
    c("ESP-1800-2025", NA_character_, NA_character_, NA_character_)
  )

  # Keep mode stays silent about unmatched labels and retains NA_character_.
  kept <- suppressMessages(whep::harmonize_polity_keys(raw, unmatched = "keep"))
  testthat::expect_equal(kept$polity_code, warned$polity_code)
})

testthat::test_that("custom aliases accept named vectors and year/source-scoped data frames", {
  raw <- tibble::tibble(
    area = c("Soviet Union", "United States", "Spain"),
    year = c(1980L, 2000L, 2000L)
  )
  out_vec <- whep::harmonize_polity_keys(
    raw,
    aliases = c(
      "Soviet Union" = "F228-1945-1991",
      "United States" = "USA-1959-2025"
    )
  )
  testthat::expect_equal(
    out_vec$polity_code,
    c("F228-1945-1991", "USA-1959-2025", "ESP-1800-2025")
  )

  # Data-frame aliases respect year bounds and source specificity.
  al_df <- tibble::tribble(
    ~source_label,  ~source,      ~year_start, ~year_end, ~polity_code,
    "Soviet Union", NA_character_, 1921L,      1940L,     "F228-1921-1940",
    "Soviet Union", NA_character_, 1945L,      1991L,     "F228-1945-1991",
    "Custom Land",  "src_a",       NA_integer_, NA_integer_, "ESP-1800-2025"
  )
  df_in <- tibble::tibble(
    area = c("Soviet Union", "Soviet Union", "Custom Land"),
    year = c(1930L, 1980L, 2000L)
  )
  out_df <- whep::harmonize_polity_keys(
    df_in,
    source = "src_a",
    aliases = al_df
  )
  testthat::expect_equal(
    out_df$polity_code,
    c("F228-1921-1940", "F228-1945-1991", "ESP-1800-2025")
  )

  # Wrong source does not match a source-scoped custom alias.
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = "Custom Land", year = 2000L),
      source = "src_b",
      aliases = al_df
    ),
    class = "whep_error_unmatched_polity"
  )

  # Invalid target polity_code in aliases aborts at the boundary.
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = "Nowhere", year = 2000L),
      aliases = c("Nowhere" = "ZZZ-1900-2025")
    ),
    class = "whep_error_invalid_polity_key"
  )

  # Conflicting normalised alias names abort.
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = "Spain", year = 2000L),
      aliases = c("Foo!" = "ESP-1800-2025", "foo" = "FRA-1919-2025")
    ),
    "Conflicting"
  )
})

testthat::test_that("0-row and all-aggregate inputs preserve schema cleanly", {
  empty <- tibble::tibble(
    area = character(0),
    year = integer(0),
    v = numeric(0)
  )
  log_file <- file.path(withr::local_tempdir(), "empty_drops.csv")

  out_drop <- whep::harmonize_polity_keys(empty, drop_log_path = log_file)
  testthat::expect_equal(nrow(out_drop), 0L)
  testthat::expect_true("polity_code" %in% names(out_drop))
  testthat::expect_type(out_drop$polity_code, "character")
  testthat::expect_equal(nrow(attr(out_drop, "polity_drop_log")), 0L)
  testthat::expect_true(file.exists(log_file))

  out_flag <- whep::harmonize_polity_keys(empty, aggregates = "flag")
  testthat::expect_equal(nrow(out_flag), 0L)
  testthat::expect_true(
    all(
      c("polity_code", "harmonize_status", "drop_reason") %in% names(out_flag)
    )
  )

  all_agg <- tibble::tibble(
    area = c("Africa", "World"),
    year = c(2000L, 2000L)
  )
  out_all <- suppressMessages(whep::harmonize_polity_keys(all_agg))
  testthat::expect_equal(nrow(out_all), 0L)
  testthat::expect_equal(sum(attr(out_all, "polity_drop_log")$n_rows), 2L)
})

testthat::test_that("input boundary validation rejects malformed arguments", {
  testthat::expect_error(whep::harmonize_polity_keys(list(a = 1)), "data frame")
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(x = "Spain"),
      label_col = "area"
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(tibble::tibble(area = 203L, year = 2000L)),
    "add_polity_code"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(tibble::tibble(area = "Spain", year = 2000.5)),
    "whole-number"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = c("Spain", "USA"), year = c(2000L, 2000L)),
      source = c("a", "b", "c")
    ),
    "length 1"
  )
})

testthat::test_that("validate_polity_keys enforces canonical format, registry, NA, and aggregate rules", {
  valid_vec <- c("ESP-1800-2025", "FRA-1919-2025", "USA-1959-2025")
  testthat::expect_invisible(whep::validate_polity_keys(valid_vec))
  testthat::expect_invisible(whep::validate_polity_keys(character(0)))

  valid_df <- tibble::tibble(polity_code = valid_vec, year = 2000L)
  testthat::expect_identical(whep::validate_polity_keys(valid_df), valid_df)
  testthat::expect_identical(
    whep::validate_polity_keys(
      dplyr::rename(valid_df, pcode = polity_code),
      polity_col = pcode
    ),
    dplyr::rename(valid_df, pcode = polity_code)
  )

  # Raw names, bare ISO3, lowercase, whitespace, and numeric codes fail.
  err_fmt <- testthat::expect_error(
    whep::validate_polity_keys(c(
      "ESP-1800-2025",
      "Africa",
      "USA",
      "esp-1800-2025"
    )),
    class = "whep_error_invalid_polity_key"
  )
  testthat::expect_setequal(
    err_fmt$invalid_keys,
    c("Africa", "USA", "esp-1800-2025")
  )
  testthat::expect_error(
    whep::validate_polity_keys(c(203L, 68L)),
    class = "whep_error_invalid_polity_key"
  )

  # NA handling: forbidden by default, allowed when allow_na = TRUE (blank still
  # fails format validation).
  testthat::expect_error(
    whep::validate_polity_keys(c("ESP-1800-2025", NA_character_)),
    class = "whep_error_invalid_polity_key"
  )
  testthat::expect_invisible(
    whep::validate_polity_keys(
      c("ESP-1800-2025", NA_character_),
      allow_na = TRUE
    )
  )
  testthat::expect_error(
    whep::validate_polity_keys(c("ESP-1800-2025", ""), allow_na = TRUE),
    class = "whep_error_invalid_polity_key"
  )

  # Registry check catches syntactically valid but nonexistent codes.
  testthat::expect_error(
    whep::validate_polity_keys("ZZZ-1900-2025"),
    class = "whep_error_invalid_polity_key"
  )
  testthat::expect_invisible(
    whep::validate_polity_keys("ZZZ-1900-2025", check_registry = FALSE)
  )

  # Aggregate polity check rejects ROW-1850-2025 when allow_aggregate = FALSE.
  testthat::expect_invisible(whep::validate_polity_keys("ROW-1850-2025"))
  testthat::expect_error(
    whep::validate_polity_keys("ROW-1850-2025", allow_aggregate = FALSE),
    class = "whep_error_invalid_polity_key"
  )
})

testthat::test_that("harmonize_polity_keys deduplicated path matches scalar and keeps restricted provenance", {
  base_rows <- tibble::tibble(
    country = c(
      "Spain",
      "Cote d'Ivoire",
      "ESP-1800-2025",
      "World",
      "CustomLand"
    ),
    year = c(2000L, 2000L, 2000L, 2000L, 2000L),
    value = seq_len(5L)
  )
  big_rows <- base_rows[rep(seq_len(5L), times = 20L), ] |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()

  al <- tibble::tibble(
    source_label = c("CustomLand", "CustomLand"),
    source = c(NA_character_, "src_a"),
    year_start = c(NA_integer_, 1990L),
    year_end = c(NA_integer_, 2010L),
    polity_code = c("FRA-1919-2025", "USA-1959-2025")
  )

  out_small <- suppressMessages(whep::harmonize_polity_keys(
    base_rows,
    label_col = "country",
    source = "src_a",
    aliases = al
  ))
  out_big <- suppressMessages(whep::harmonize_polity_keys(
    big_rows,
    label_col = "country",
    source = "src_a",
    aliases = al
  ))

  testthat::expect_identical(whep::whep_data_access(out_big), "restricted")
  testthat::expect_null(attr(out_big, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(
    out_big$polity_code,
    rep(out_small$polity_code, times = 20L)
  )
  testthat::expect_invisible(whep::validate_polity_keys(out_big$polity_code))
})

# ---- expanded offline coverage: split/merge, precedence, branches -----------

testthat::test_that("historical split and merge harmonization conserves mass and retains unmapped NA", {
  panel <- tibble::tribble(
    ~area,            ~year, ~mass_kt,
    "West Germany",   1989L,  60,
    "East Germany",   1989L,  40,
    "Germany",        1991L, 100,
    "Sudan",          2010L,  80,
    "Sudan",          2012L,  55,
    "South Sudan",    2012L,  25,
    "Czechoslovakia", 1990L,  50,
    "Czechia",        1994L,  32,
    "Slovakia",       1994L,  18,
    "World",          2010L, 999,
    "Atlantis",       2010L,   7
  )

  # Flag mode + keep retains every row and conserves 100% of total mass per
  # year across resolved, aggregate, and unmatched partitions.
  flagged <- whep::harmonize_polity_keys(
    panel,
    unmatched = "keep",
    aggregates = "flag"
  )
  testthat::expect_equal(nrow(flagged), nrow(panel))
  testthat::expect_equal(
    flagged$polity_code,
    c(
      "F78-1949-1990",
      "F77-1949-1990",
      "DEU-1990-2025",
      "SUD-1956-2011",
      "SDN-2011-2025",
      "SSD-2011-2025",
      "F51-1947-1993",
      "CZE-1993-2025",
      "SVK-1993-2025",
      NA_character_,
      NA_character_
    )
  )
  testthat::expect_equal(
    flagged$harmonize_status,
    c(rep("resolved", 9L), "aggregate", "unmatched")
  )
  testthat::expect_true(all(is.na(flagged$drop_reason[seq_len(9L)])))
  testthat::expect_equal(flagged$drop_reason[10L], "world_total")
  testthat::expect_true(is.na(flagged$drop_reason[11L]))

  # Per-year mass conservation across split/merge transitions.
  by_yr_in <- panel |>
    dplyr::summarise(tot = sum(.data$mass_kt), .by = "year")
  by_yr_out <- flagged |>
    dplyr::summarise(tot = sum(.data$mass_kt), .by = "year")
  testthat::expect_equal(by_yr_out, by_yr_in)
  testthat::expect_equal(
    sum(flagged$mass_kt[
      flagged$polity_code %in% c("F78-1949-1990", "F77-1949-1990")
    ]),
    sum(flagged$mass_kt[flagged$polity_code %in% "DEU-1990-2025"])
  )
  testthat::expect_equal(
    sum(flagged$mass_kt[flagged$polity_code %in% "SUD-1956-2011"]),
    sum(flagged$mass_kt[
      flagged$polity_code %in% c("SDN-2011-2025", "SSD-2011-2025")
    ])
  )
  testthat::expect_equal(
    sum(flagged$mass_kt[flagged$polity_code %in% "F51-1947-1993"]),
    sum(flagged$mass_kt[
      flagged$polity_code %in% c("CZE-1993-2025", "SVK-1993-2025")
    ])
  )

  # Drop mode + warn drops only aggregates, retains unmapped NA with its mass,
  # and warns with whep_warn_unmatched_polity.
  dropped <- NULL
  testthat::expect_warning(
    dropped <- suppressMessages(whep::harmonize_polity_keys(
      panel,
      unmatched = "warn",
      aggregates = "drop"
    )),
    class = "whep_warn_unmatched_polity"
  )
  testthat::expect_equal(nrow(dropped), nrow(panel) - 1L)
  testthat::expect_equal(
    sum(dropped$mass_kt),
    sum(panel$mass_kt) - 999
  )
  testthat::expect_true(is.na(dropped$polity_code[dropped$area == "Atlantis"]))
  testthat::expect_equal(dropped$mass_kt[dropped$area == "Atlantis"], 7)
})

testthat::test_that("alias precedence, span ranking, minimal schemas, and per-row source work", {
  # Step 2 (custom aliases) runs BEFORE Step 3 (drop_aggregates).
  override_agg <- tibble::tibble(
    area = c("Other", "World"),
    year = c(2000L, 2000L)
  )
  out_ov <- suppressMessages(whep::harmonize_polity_keys(
    override_agg,
    aliases = c("Other" = "ESP-1800-2025")
  ))
  testthat::expect_equal(out_ov$polity_code, "ESP-1800-2025")
  testthat::expect_equal(attr(out_ov, "polity_drop_log")$raw_label, "World")

  # Priority & span ranking in .harm_match_aliases():
  # narrow year span beats wide span; year+source > year > source > unscoped;
  # open-ended year bounds work; per-row source vector slices per row.
  al_rank <- tibble::tribble(
    ~source_label, ~source,      ~year_start, ~year_end,   ~polity_code,
    "Realm",       NA_character_, NA_integer_, NA_integer_, "FRA-1919-2025",
    "Realm",       "src_a",       NA_integer_, NA_integer_, "USA-1959-2025",
    "Realm",       NA_character_, 1980L,       2020L,       "ESP-1800-2025",
    "Realm",       NA_character_, 1995L,       2005L,       "AUS-1901-2025",
    "Realm",       "src_a",       1995L,       2005L,       "BWA-1966-2025",
    "OpenLo",      NA_character_, 1990L,       NA_integer_, "ESP-1800-2025",
    "OpenHi",      NA_character_, NA_integer_, 2010L,       "FRA-1919-2025"
  )
  tbl_rank <- tibble::tribble(
    ~area,    ~year,
    "Realm",  2000L,
    "Realm",  2000L,
    "Realm",  2015L,
    "Realm",  1970L,
    "Realm",  1970L,
    "OpenLo", 2000L,
    "OpenHi", 2000L
  )
  src_vec <- c(
    "src_a",
    "src_b",
    "src_b",
    "src_a",
    "src_b",
    NA_character_,
    NA_character_
  )
  out_rank <- whep::harmonize_polity_keys(
    tbl_rank,
    source = src_vec,
    aliases = al_rank
  )
  testthat::expect_equal(
    out_rank$polity_code,
    c(
      "BWA-1966-2025",
      "AUS-1901-2025",
      "ESP-1800-2025",
      "USA-1959-2025",
      "FRA-1919-2025",
      "ESP-1800-2025",
      "FRA-1919-2025"
    )
  )

  # Minimal 2-column data-frame aliases (no source/year_start/year_end).
  al_min <- tibble::tibble(
    source_label = "TinyLand",
    polity_code = "ESP-1800-2025"
  )
  out_min <- whep::harmonize_polity_keys(
    tibble::tibble(area = "TinyLand", year = 2000L),
    aliases = al_min
  )
  testthat::expect_equal(out_min$polity_code, "ESP-1800-2025")

  # Agreeing duplicate normalised keys in vector aliases deduplicate cleanly.
  out_dup_ok <- whep::harmonize_polity_keys(
    tibble::tibble(area = "Foo", year = 2000L),
    aliases = c("Foo!" = "ESP-1800-2025", "foo" = "ESP-1800-2025")
  )
  testthat::expect_equal(out_dup_ok$polity_code, "ESP-1800-2025")

  # Empty vector and 0-row data-frame aliases are accepted cleanly.
  spain_tbl <- tibble::tibble(area = "Spain", year = 2000L)
  testthat::expect_equal(
    whep::harmonize_polity_keys(spain_tbl, aliases = character(0L))$polity_code,
    "ESP-1800-2025"
  )
  testthat::expect_equal(
    whep::harmonize_polity_keys(
      spain_tbl,
      aliases = tibble::tibble(
        source_label = character(0L),
        polity_code = character(0L)
      )
    )$polity_code,
    "ESP-1800-2025"
  )
})

testthat::test_that("deduplicated packaged path (>64 rows) matches scalar across source and year modes", {
  # All rows must reach .harm_step_packaged() (> 64 rows), so avoid canonical
  # codes, aggregates, and custom aliases.
  base <- tibble::tribble(
    ~area,        ~year, ~src,
    "Spain",      2000L, "lassaletta-grassland-share",
    "Cape Verde", 1970L, "lassaletta-grassland-share",
    "Cape Verde", 1990L, "lassaletta-grassland-share",
    "Germany",    1970L, "other_src",
    "Germany",    2000L, "other_src"
  )
  big <- base[rep(seq_len(nrow(base)), times = 15L), ] # 75 rows > 64

  # 1. Per-row source vector
  s_vec <- whep::harmonize_polity_keys(base, source = base$src)
  b_vec <- whep::harmonize_polity_keys(big, source = big$src)
  testthat::expect_identical(
    b_vec$polity_code,
    rep(s_vec$polity_code, times = 15L)
  )

  # 2. Scalar source
  s_one <- whep::harmonize_polity_keys(
    base,
    source = "lassaletta-grassland-share"
  )
  b_one <- whep::harmonize_polity_keys(
    big,
    source = "lassaletta-grassland-share"
  )
  testthat::expect_identical(
    b_one$polity_code,
    rep(s_one$polity_code, times = 15L)
  )

  # 3. NULL source
  base_no_src <- tibble::tibble(
    area = c("Spain", "Germany", "Germany"),
    year = c(2000L, 1970L, 2000L)
  )
  big_no_src <- base_no_src[rep(seq_len(nrow(base_no_src)), times = 25L), ] # 75
  s_null <- whep::harmonize_polity_keys(base_no_src)
  b_null <- whep::harmonize_polity_keys(big_no_src)
  testthat::expect_identical(
    b_null$polity_code,
    rep(s_null$polity_code, times = 25L)
  )

  # 4. Yearless (> 64 rows, years = NULL)
  base_yl <- tibble::tibble(area = c("Spain", "United States of America"))
  big_yl <- base_yl[rep(seq_len(2L), times = 35L), , drop = FALSE] # 70
  s_yl <- whep::harmonize_polity_keys(base_yl)
  b_yl <- whep::harmonize_polity_keys(big_yl)
  testthat::expect_identical(
    b_yl$polity_code,
    rep(s_yl$polity_code, times = 35L)
  )

  # Restricted provenance propagates through flag, 0-row, and all-aggregate outputs.
  r_empty <- tibble::tibble(
    area = character(0L),
    year = integer(0L),
    data_access = character(0L)
  ) |>
    whep::whep_carry_access(
      whep::whep_carry_access(tibble::tibble(x = 1, data_access = "restricted"))
    )
  out_r_empty <- whep::harmonize_polity_keys(r_empty)
  testthat::expect_identical(whep::whep_data_access(out_r_empty), "restricted")

  r_agg <- tibble::tibble(
    area = c("World", "Spain"),
    year = c(2000L, 2000L),
    data_access = "restricted"
  ) |>
    whep::whep_carry_access()
  out_r_flag <- whep::harmonize_polity_keys(r_agg, aggregates = "flag")
  testthat::expect_identical(whep::whep_data_access(out_r_flag), "restricted")
})

testthat::test_that("drop-list edge forms, missing blank rules, and all-NA logical columns behave cleanly", {
  # Empty extra returns default unchanged.
  base_drops <- whep::polity_aggregate_drop_list()
  testthat::expect_identical(
    whep::polity_aggregate_drop_list(extra = character(0L)),
    base_drops
  )
  testthat::expect_identical(
    whep::polity_aggregate_drop_list(
      extra = tibble::tibble(label = character(0L))
    ),
    base_drops
  )

  # Unnamed character vector and blank/NA reasons default to "user_aggregate";
  # overriding a default entry replaces it without duplication.
  ext_un <- whep::polity_aggregate_drop_list(extra = c("My Bloc", "Other Bloc"))
  testthat::expect_equal(
    ext_un$reason[ext_un$label %in% c("My Bloc", "Other Bloc")],
    c("user_aggregate", "user_aggregate")
  )
  ext_ov <- whep::polity_aggregate_drop_list(
    extra = c(
      "Africa" = "custom_continent",
      "AFRICA" = "custom_override",
      "BlankReason" = ""
    )
  )
  testthat::expect_equal(
    sum(whep:::.norm_polity_label(ext_ov$label) == "africa", na.rm = TRUE),
    1L
  )
  testthat::expect_equal(
    ext_ov$reason[ext_ov$label == "AFRICA" & !is.na(ext_ov$label)],
    "custom_override"
  )
  testthat::expect_equal(
    ext_ov$reason[ext_ov$label == "BlankReason" & !is.na(ext_ov$label)],
    "user_aggregate"
  )

  # 1-column df drop_aggregates fills default reason/source; 0-row disables drops.
  out_1col <- suppressMessages(whep::harmonize_polity_keys(
    tibble::tibble(area = c("Spain", "CustomAgg"), year = c(2000L, 2000L)),
    drop_aggregates = tibble::tibble(label = "CustomAgg")
  ))
  testthat::expect_equal(out_1col$polity_code, "ESP-1800-2025")
  testthat::expect_equal(attr(out_1col, "polity_drop_log")$reason, "aggregate")
  testthat::expect_equal(attr(out_1col, "polity_drop_log")$source, "user")

  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = "Africa", year = 2000L),
      drop_aggregates = tibble::tibble(label = character(0L))
    ),
    class = "whep_error_unmatched_polity"
  )

  # drop_aggregates without a blank/NA entry sends NA and "" to unmatched gate.
  err_na <- testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(
        area = c("Spain", NA_character_, ""),
        year = rep(2000L, 3L)
      ),
      drop_aggregates = c("Africa")
    ),
    class = "whep_error_unmatched_polity"
  )
  testthat::expect_setequal(err_na$unmatched_labels, c("", "<NA>"))

  # All-NA logical label_col and all-NA logical year_col coerce cleanly.
  na_lbl_tbl <- tibble::tibble(area = c(NA, NA), year = c(2000L, 2000L))
  out_na_lbl <- suppressMessages(whep::harmonize_polity_keys(na_lbl_tbl))
  testthat::expect_equal(nrow(out_na_lbl), 0L)
  testthat::expect_equal(
    attr(out_na_lbl, "polity_drop_log")$reason,
    "missing_or_blank"
  )

  na_yr_tbl <- tibble::tibble(
    area = c("Spain", "ESP-1800-2025"),
    year = c(NA, NA)
  )
  out_na_yr <- whep::harmonize_polity_keys(na_yr_tbl)
  testthat::expect_equal(
    out_na_yr$polity_code,
    c("ESP-1800-2025", "ESP-1800-2025")
  )
})

testthat::test_that("validation guards reject malformed arguments in harmonize_polity_keys and validate_polity_keys", {
  spain <- tibble::tibble(area = "Spain", year = 2000L)

  # harmonize_polity_keys string/arg checks
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, unmatched = "nope"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, aggregates = "nope"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, polity_col = ""),
    "non-empty single character string"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, drop_log_path = 123),
    "non-empty single character string"
  )

  # Column-name evaluation branches (NULL, bad type, erroring expr, unbound sym,
  # symbol bound to non-string, symbol bound to NULL, expr returning NULL).
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, label_col = NULL),
    "must be a column name"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, label_col = 123),
    "must be a column name"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, label_col = stop("boom")),
    "must be a column name"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, label_col = no_such_col_xyz),
    class = "whep_missing_column"
  )
  bad_var <- 123
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, label_col = bad_var),
    class = "whep_missing_column"
  )
  null_yr <- NULL
  testthat::expect_equal(
    whep::harmonize_polity_keys(spain, year_col = null_yr)$polity_code,
    "ESP-1800-2025"
  )
  testthat::expect_equal(
    whep::harmonize_polity_keys(
      spain,
      year_col = (function() NULL)()
    )$polity_code,
    "ESP-1800-2025"
  )

  # reference_year, year_col type, source type
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = "Spain"),
      reference_year = 2000.5
    ),
    "single finite integer"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(
      tibble::tibble(area = "Spain"),
      reference_year = NA_integer_
    ),
    "single finite integer"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(tibble::tibble(area = "Spain", year = "2000")),
    "must contain integer years"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, source = 123),
    "character vector"
  )

  # aliases validation branches
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, aliases = 123),
    "named character vector"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, aliases = c("ESP-1800-2025")),
    "named vector"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, aliases = c("!!!" = "ESP-1800-2025")),
    "non-empty label"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(
      spain,
      aliases = tibble::tibble(source_label = "X")
    ),
    "missing required column"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(
      spain,
      aliases = tibble::tibble(
        source_label = "!!!",
        polity_code = "ESP-1800-2025"
      )
    ),
    "non-missing and"
  )

  # drop_aggregates validation branches
  testthat::expect_error(
    whep::harmonize_polity_keys(spain, drop_aggregates = 123),
    "data frame, a character vector"
  )
  testthat::expect_error(
    whep::harmonize_polity_keys(
      spain,
      drop_aggregates = tibble::tibble(reason = "continent")
    ),
    "label"
  )

  # validate_polity_keys flag, missing column, and all-NA character vector
  testthat::expect_error(
    whep::validate_polity_keys("ESP-1800-2025", allow_na = NA),
    "TRUE"
  )
  testthat::expect_error(
    whep::validate_polity_keys("ESP-1800-2025", check_registry = "yes"),
    "TRUE"
  )
  testthat::expect_error(
    whep::validate_polity_keys(spain, polity_col = "missing_col"),
    class = "whep_missing_column"
  )
  testthat::expect_invisible(
    whep::validate_polity_keys(c(NA_character_, NA_character_), allow_na = TRUE)
  )
})

testthat::test_that("harmonize_polity_keys rejects NaN and 32-bit overflow years", {
  for (bad_yr in c(NaN, 3e9, -3e9)) {
    testthat::expect_no_warning(testthat::expect_error(
      whep::harmonize_polity_keys(
        tibble::tibble(country = "Spain", year = bad_yr),
        label_col = "country"
      ),
      "finite whole-number years"
    ))
  }
  for (bad_ref in c(3e9, -3e9)) {
    testthat::expect_no_warning(testthat::expect_error(
      whep::harmonize_polity_keys(
        tibble::tibble(country = "Spain"),
        label_col = "country",
        reference_year = bad_ref
      ),
      "single finite integer"
    ))
  }
})
