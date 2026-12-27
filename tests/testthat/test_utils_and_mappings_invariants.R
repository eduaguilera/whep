# Offline invariant and edge-case tests for core utilities (R/utils.R and
# supporting schema, measurement, validation, and polity helpers), mapping
# tables and lookups (R/table_mappings.R, R/code_names.R,
# R/polity_label_match.R), and the input registry metadata layer
# (R/whep_inputs.R, inst/extdata/whep_inputs.csv, R/input_files.R,
# R/restricted_inputs.R).
#
# Every test is 100% self-contained and offline: zero network calls and zero
# WHEP_* environment variables are read or required.

# Shared offline helpers -------------------------------------------------------

.umi_polities_attrs <- function() {
  raw <- unclass(whep::polities)
  geom_col <- attr(whep::polities, "sf_column")
  tibble::as_tibble(raw[setdiff(names(raw), geom_col)])
}

.umi_utils_source_path <- function() {
  path <- testthat::test_path("..", "..", "R", "utils.R")
  if (!file.exists(path)) {
    testthat::skip("R/utils.R source is absent in built package checks")
  }
  path
}

.umi_split_codes <- function(codes, rel) {
  keep <- !is.na(rel) & nzchar(trimws(rel))
  if (!any(keep)) {
    return(tibble::tibble(from = character(), to = character()))
  }
  tibble::tibble(from = codes[keep], to = rel[keep]) |>
    tidyr::separate_longer_delim("to", delim = ";") |>
    dplyr::mutate(to = trimws(.data$to)) |>
    dplyr::filter(nzchar(.data$to))
}

.umi_kahn_acyclic <- function(from, to) {
  edges <- dplyr::distinct(tibble::tibble(from = from, to = to))
  nodes <- unique(c(edges$from, edges$to))
  indeg <- stats::setNames(integer(length(nodes)), nodes)
  counts <- table(edges$to)
  indeg[names(counts)] <- as.integer(counts)
  adj <- split(edges$to, edges$from)
  queue <- names(indeg)[indeg == 0L]
  head_idx <- 1L
  while (head_idx <= length(queue)) {
    cur <- queue[[head_idx]]
    head_idx <- head_idx + 1L
    nbrs <- adj[[cur]]
    if (length(nbrs) > 0L) {
      indeg[nbrs] <- indeg[nbrs] - 1L
      ready <- nbrs[indeg[nbrs] == 0L]
      if (length(ready) > 0L) {
        queue <- c(queue, ready)
      }
    }
  }
  length(queue) == length(nodes)
}

.umi_write_csv <- function(dir, name, df) {
  path <- file.path(dir, name)
  readr::write_csv(df, path, na = "")
  path
}

.umi_sample_pub_url <- function() {
  paste0(
    "https://saco.csic.es/public.php/dav/files/TOKEN123/world/_pins.yaml"
  )
}

.umi_sample_registry <- function() {
  pub_url <- .umi_sample_pub_url()
  tibble::tribble(
    ~alias,  ~board_url,                   ~version,
    ~access,      ~public_alternative,
    "pin_a", pub_url,                      "20260101T000000Z-abc12",
    "public",     NA_character_,
    "pin_b", pub_url,                      "latest",
    "public",     NA_character_,
    "pin_c", pub_url,                      NA_character_,
    "public",     NA_character_,
    "pin_r", "restricted:priv/_pins.yaml", "20260102T000000Z-def34",
    "restricted", "pin_a"
  )
}

# 1. Core utility invariants (R/utils.R & core helpers) ------------------------

testthat::test_that("globalVariables allowlist is well-formed and non-empty", {
  globals <- utils::globalVariables(package = "whep")

  testthat::expect_type(globals, "character")
  testthat::expect_gt(length(globals), 100L)
  testthat::expect_false(anyNA(globals))
  testthat::expect_true(all(nzchar(globals)))
  testthat::expect_false(any(grepl("\\s", globals, perl = TRUE)))
  testthat::expect_identical(anyDuplicated(globals), 0L)
})

testthat::test_that("R/utils.R source preserves union-merge and chunk bounds", {
  path <- .umi_utils_source_path()
  exprs <- as.list(parse(path))

  testthat::expect_gt(length(exprs), 1L)
  is_gv <- purrr::map_lgl(
    exprs,
    rlang::is_call,
    name = "globalVariables",
    ns = "utils"
  )
  testthat::expect_true(all(is_gv))

  chunks <- purrr::map(exprs, function(cl) {
    args <- as.list(rlang::call_args(cl)[[1L]])
    testthat::expect_identical(as.character(args[[1L]]), "c")
    entries <- args[-1L]
    testthat::expect_null(entries[[length(entries)]])
    syms <- entries[-length(entries)]
    testthat::expect_true(all(purrr::map_lgl(syms, is.character)))
    unlist(syms, use.names = FALSE)
  })

  # Each c(...) stays bounded so lintr's XML AST linters stay responsive.
  chunk_lens <- lengths(chunks)
  testthat::expect_true(all(chunk_lens > 0L))
  testthat::expect_true(all(chunk_lens <= 300L))

  all_syms <- unlist(chunks, use.names = FALSE)
  testthat::expect_identical(anyDuplicated(all_syms), 0L)
  testthat::expect_false(anyNA(all_syms))
  testthat::expect_true(all(nzchar(all_syms)))
  testthat::expect_false(any(grepl("\\s", all_syms, perl = TRUE)))
})

testthat::test_that("ensure_columns is idempotent and preserves present NAs", {
  proto <- tibble::tibble(
    year = integer(),
    value = double(),
    flag = logical(),
    label = character()
  )
  defaults <- list(flag = FALSE, label = "fallback")
  raw <- tibble::tibble(
    label = c("obs", NA_character_, "obs2"),
    year = c(2000, 2001, 2002),
    extra_z = c("z1", "z2", "z3"),
    extra_a = c(10L, 20L, 30L)
  )

  for (mode in c("keep", "drop")) {
    once <- whep::ensure_columns(raw, proto, defaults = defaults, extra = mode)
    twice <- whep::ensure_columns(
      once,
      proto,
      defaults = defaults,
      extra = mode
    )
    testthat::expect_identical(twice, once)
    testthat::expect_identical(nrow(once), nrow(raw))
    testthat::expect_type(once$year, "integer")
    testthat::expect_type(once$value, "double")
    testthat::expect_identical(once$flag, rep(FALSE, 3L))
    # Defaults never overwrite NA values in columns already present.
    testthat::expect_identical(once$label, c("obs", NA_character_, "obs2"))
    testthat::expect_true(all(is.na(once$value)))
    expected_names <- if (mode == "keep") {
      c(names(proto), "extra_z", "extra_a")
    } else {
      names(proto)
    }
    testthat::expect_identical(names(once), expected_names)
  }

  # Zero-row and grouped inputs return plain ungrouped tibbles with exact types.
  empty_out <- whep::ensure_columns(
    tibble::tibble(extra = character()),
    proto,
    defaults = defaults,
    extra = "drop"
  )
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_identical(empty_out, proto)

  grouped_in <- dplyr::group_by(raw, .data$extra_z)
  ungrouped_out <- whep::ensure_columns(grouped_in, proto, extra = "drop")
  testthat::expect_false(dplyr::is_grouped_df(ungrouped_out))
})

testthat::test_that("ensure_columns enforces input, default, and cast guards", {
  proto <- tibble::tibble(year = integer(), value = double())

  testthat::expect_error(
    whep::ensure_columns(data.frame(year = 2000L), proto),
    class = "whep_error_columns_input"
  )
  testthat::expect_error(
    whep::ensure_columns(
      tibble::tibble(year = 2000L),
      tibble::tibble(year = 1L)
    ),
    class = "whep_error_columns_input"
  )
  testthat::expect_error(
    whep::ensure_columns(tibble::tibble(year = 2000.5), proto),
    class = "whep_error_columns_cast"
  )
  testthat::expect_error(
    whep::ensure_columns(
      tibble::tibble(year = 2000L),
      proto,
      defaults = list(missing_col = 1)
    ),
    class = "whep_error_columns_default"
  )
  testthat::expect_error(
    whep::ensure_columns(
      tibble::tibble(year = 2000L),
      proto,
      defaults = list(value = c(1, 2))
    ),
    class = "whep_error_columns_default"
  )
  testthat::expect_error(
    whep::ensure_columns(
      tibble::tibble(year = 2000L),
      proto,
      defaults = list(year = 2000.25)
    ),
    class = "whep_error_columns_default"
  )
  testthat::expect_error(
    whep::ensure_columns(tibble::tibble(year = 2000L), proto, extra = "bad"),
    class = "rlang_error"
  )
})

testthat::test_that("table schema prototype, YAML round-trip, and assertions", {
  schema <- list(
    columns = list(
      list(
        name = "year",
        type = "integer",
        min = 1900L,
        max = 2025L,
        allow_missing = FALSE
      ),
      list(
        name = "code",
        type = "character",
        allowed = c("A", "B"),
        allow_missing = FALSE
      ),
      list(name = "val", type = "double", min = 0, severity = "warning"),
      list(name = "dt", type = "Date")
    ),
    key = c("year", "code"),
    extra_columns = "forbid",
    column_order = "strict",
    allow_empty = TRUE
  )

  # Prototype from schema conforms to schema by construction.
  proto <- whep::empty_table_from_schema(schema)
  testthat::expect_identical(nrow(proto), 0L)
  testthat::expect_identical(
    nrow(whep::check_table_schema(proto, schema)),
    0L
  )

  # Composing ensure_columns() with empty_table_from_schema() conforms.
  partial <- tibble::tibble(
    code = c("A", "B"),
    year = c(2000, 2001),
    extra_ignored = c(1, 2)
  )
  coerced <- whep::ensure_columns(
    partial,
    proto,
    defaults = list(val = 1.5),
    extra = "drop"
  )
  testthat::expect_identical(
    whep::assert_table_schema(coerced, schema),
    coerced
  )

  # Schema survives YAML round-trip with identical diagnostics on bad data.
  bad <- tibble::tibble(
    year = c(2000L, 2000L, 1800L),
    code = c("A", "A", "Z"),
    val = c(-1, 2, 3),
    dt = as.Date(c("2020-01-01", "2020-01-02", NA))
  )
  schema_yaml <- yaml::yaml.load(yaml::as.yaml(schema))
  testthat::expect_identical(
    whep::check_table_schema(bad, schema_yaml),
    whep::check_table_schema(bad, schema)
  )

  # Warning-only violation warns and returns data; mixed warns then aborts.
  warn_only <- tibble::tibble(
    year = 2000L,
    code = "A",
    val = -0.5,
    dt = as.Date("2020-01-01")
  )
  testthat::expect_warning(
    res_w <- whep::assert_table_schema(warn_only, schema),
    "schema warning"
  )
  testthat::expect_identical(res_w, warn_only)
  testthat::expect_warning(
    testthat::expect_error(
      whep::assert_table_schema(bad, schema),
      class = "whep_error_schema_violation"
    ),
    "schema warning"
  )

  # allow_empty = FALSE rejects empty_table_from_schema().
  non_empty_schema <- list(
    columns = list(list(name = "id", type = "integer")),
    allow_empty = FALSE
  )
  testthat::expect_error(
    whep::empty_table_from_schema(non_empty_schema),
    class = "whep_error_schema_no_empty"
  )
  # Unknown schema field aborts rather than silently disabling bounds.
  testthat::expect_error(
    whep::check_table_schema(
      tibble::tibble(id = 1L),
      list(columns = list(list(name = "id", type = "integer", minimum = 0)))
    ),
    class = "whep_error_schema_spec"
  )
})

testthat::test_that("area and share unit conversions obey exact identities", {
  # Exact SI and statutory cross-unit identities.
  testthat::expect_equal(whep::convert_area_to_kha(1e7, "m2"), 1)
  testthat::expect_equal(whep::convert_area_to_kha(1000, "ha"), 1)
  testthat::expect_equal(whep::convert_area_to_kha(10, "km2"), 1)
  testthat::expect_equal(whep::convert_area_to_kha(1, "kha"), 1)
  testthat::expect_equal(whep::convert_area_to_kha(0.001, "Mha"), 1)
  testthat::expect_equal(
    whep::convert_area_to_kha(1000, "acre"),
    whep::convert_area_to_kha(1, "kacre"),
    tolerance = 1e-15
  )
  testthat::expect_equal(
    whep::convert_area_to_kha(15, "mu"),
    whep::convert_area_to_kha(1, "ha"),
    tolerance = 1e-15
  )
  testthat::expect_equal(
    whep::convert_area_to_kha(10000, "mu"),
    whep::convert_area_to_kha(1, "wan_mu"),
    tolerance = 1e-15
  )
  testthat::expect_equal(
    whep::convert_area_to_kha(6e7, "feddan"),
    25205,
    tolerance = 1e-12
  )

  # Homogeneity and additivity across all 10 area units.
  all_area_units <- c(
    "m2",
    "ha",
    "km2",
    "kha",
    "Mha",
    "acre",
    "kacre",
    "mu",
    "wan_mu",
    "feddan"
  )
  x <- seq_along(all_area_units) * 2.5
  y <- seq_along(all_area_units) * 1.25
  testthat::expect_equal(
    whep::convert_area_to_kha(3 * x, all_area_units),
    3 * whep::convert_area_to_kha(x, all_area_units),
    tolerance = 1e-14
  )
  testthat::expect_equal(
    whep::convert_area_to_kha(x + y, all_area_units),
    whep::convert_area_to_kha(x, all_area_units) +
      whep::convert_area_to_kha(y, all_area_units),
    tolerance = 1e-14
  )

  # Share conversion across all 6 canonical codes, non-clipping, special values.
  all_share_units <- c(
    "percent",
    "%",
    "fraction",
    "share",
    "ratio",
    "proportion"
  )
  share_in <- c(50, 125, -0.2, 0, 1, 0.75)
  testthat::expect_equal(
    whep::convert_to_share(share_in, all_share_units),
    c(0.5, 1.25, -0.2, 0, 1, 0.75),
    tolerance = 1e-15
  )

  # Non-clipping of negatives, zeros, NA, NaN, Inf, -Inf, and empty vectors.
  specials <- c(-10, 0, NA_real_, NaN, Inf, -Inf)
  a_spec <- whep::convert_area_to_kha(specials, "ha")
  s_spec <- whep::convert_to_share(specials, "%")
  testthat::expect_identical(a_spec[1:2], c(-0.01, 0))
  testthat::expect_true(is.na(a_spec[[3L]]) && !is.nan(a_spec[[3L]]))
  testthat::expect_true(is.nan(a_spec[[4L]]))
  testthat::expect_identical(a_spec[5:6], c(Inf, -Inf))
  testthat::expect_identical(s_spec[1:2], c(-0.1, 0))
  testthat::expect_true(is.na(s_spec[[3L]]) && !is.nan(s_spec[[3L]]))
  testthat::expect_true(is.nan(s_spec[[4L]]))
  testthat::expect_identical(s_spec[5:6], c(Inf, -Inf))

  # Empty vector and scalar-value recycling over vector units.
  testthat::expect_identical(
    whep::convert_area_to_kha(numeric(0), "ha"),
    double(0)
  )
  testthat::expect_identical(
    whep::convert_to_share(numeric(0), character(0)),
    double(0)
  )
  testthat::expect_equal(
    whep::convert_area_to_kha(1000, c("ha", "kha")),
    c(1, 1000)
  )
  testthat::expect_equal(
    whep::convert_to_share(50, c("%", "share")),
    c(0.5, 50)
  )
})

testthat::test_that("unit conversion helpers abort cleanly on invalid inputs", {
  testthat::expect_error(
    whep::convert_area_to_kha(unit = "ha"),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(1),
    class = "whep_error_measurement_unit"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(1, "hectares"),
    class = "whep_error_measurement_unit"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(c(1, 2), c("ha", NA_character_)),
    class = "whep_error_measurement_unit"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(matrix(1:4, 2, 2), "ha"),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(c(1, 2, 3), c("ha", "km2")),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_area_to_kha(c(TRUE, FALSE), "ha"),
    class = "whep_error_measurement_input"
  )
  testthat::expect_error(
    whep::convert_to_share(10, "pct"),
    class = "whep_error_measurement_unit"
  )
  testthat::expect_error(
    whep::convert_to_share(10, character(0)),
    class = "whep_error_measurement_shape"
  )
  testthat::expect_error(
    whep::convert_to_share(as.Date("2020-01-01"), "share"),
    class = "whep_error_measurement_input"
  )
})

testthat::test_that("check_numeric_bounds and bound helpers are non-mutating", {
  # Exact SI identity constants.
  testthat::expect_identical(whep:::.kg_per_tonne(), 1000)
  testthat::expect_identical(whep:::.kg_per_teragram(), 1e9)
  testthat::expect_identical(whep:::.persons_per_thousand(), 1000)
  testthat::expect_identical(
    1e6 * whep:::.kg_per_tonne(),
    whep:::.kg_per_teragram()
  )

  # .bound_violations() exact partition across special values.
  vec <- c(-2, 0, 0.5, 1, 2, NA_real_, NaN, Inf, -Inf)
  vec_copy <- vec
  bv <- whep:::.bound_violations(vec, lower = 0, upper = 1)
  testthat::expect_identical(vec, vec_copy)
  in_range <- sum(is.finite(vec) & vec >= 0 & vec <= 1)
  testthat::expect_identical(
    bv$n_values,
    bv$n_missing + bv$n_non_finite + bv$n_below + bv$n_above + in_range
  )

  # check_numeric_bounds() enforces strict/inclusive bounds, NA, and Inf.
  df <- tibble::tibble(
    share = c(-0.1, 0, 0.5, 1, 1.2, NA_real_, NaN, Inf),
    pos = c(0, 1, 2, 3, 4, NA_real_, 5, -Inf)
  )
  df_before <- df
  rules <- tibble::tribble(
    ~column, ~lower, ~upper, ~lower_inclusive, ~upper_inclusive,
    ~allow_na, ~allow_nonfinite, ~severity,
    "share", 0,      1,      TRUE,             TRUE,
    FALSE,     FALSE,            "error",
    "pos",   0,      NA,     FALSE,            TRUE,
    TRUE,      TRUE,             "warning"
  )
  diags <- whep::check_numeric_bounds(df, rules)
  testthat::expect_identical(df, df_before)

  share_diags <- dplyr::filter(diags, .data$column == "share")
  testthat::expect_identical(share_diags$row, c(1L, 5L, 6L, 7L, 8L))
  testthat::expect_identical(
    share_diags$rule,
    c(
      "below_lower",
      "above_upper",
      "missing_value",
      "nan_value",
      "nonfinite_value"
    )
  )
  testthat::expect_true(all(share_diags$severity == "error"))

  # With lower_inclusive = FALSE and allow_nonfinite = TRUE, 0 and -Inf fail.
  pos_diags <- dplyr::filter(diags, .data$column == "pos")
  testthat::expect_identical(pos_diags$row, c(1L, 8L))
  testthat::expect_identical(pos_diags$rule, c("below_lower", "below_lower"))
  testthat::expect_true(all(pos_diags$severity == "warning"))

  # Empty data and empty rules return typed 0-row diagnostics cleanly.
  testthat::expect_identical(
    nrow(whep::check_numeric_bounds(df[0L, ], rules)),
    0L
  )
  testthat::expect_identical(
    nrow(whep::check_numeric_bounds(df, rules[0L, ])),
    0L
  )

  # Malformed rule and missing column errors.
  testthat::expect_error(
    whep::check_numeric_bounds(
      df,
      tibble::tibble(column = "share", lower = 2, upper = 1)
    ),
    class = "whep_error_bounds_rule"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(
      df,
      tibble::tibble(
        column = "share",
        lower = 1,
        upper = 1,
        lower_inclusive = FALSE
      )
    ),
    class = "whep_error_bounds_rule"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(
      df,
      tibble::tibble(column = "share", min = 0)
    ),
    class = "whep_error_bounds_rule"
  )
  testthat::expect_error(
    whep::check_numeric_bounds(
      df,
      tibble::tibble(column = "missing_col", lower = 0)
    ),
    class = "whep_error_bounds_column"
  )
})

testthat::test_that("conservation error, outer-join, and parquet filters", {
  # Scale invariance, exact 0-vs-0, and Inf for zero-reference mass leaks.
  g <- c(100, 0, 5, NA_real_)
  r <- c(80, 0, 0, 10)
  err_1x <- whep:::.conservation_rel_error(g, r)
  err_7x <- whep:::.conservation_rel_error(7 * g, 7 * r)
  testthat::expect_equal(err_1x[1:3], c(25, 0, Inf))
  testthat::expect_true(is.na(err_1x[[4L]]))
  testthat::expect_equal(err_7x[1:3], err_1x[1:3], tolerance = 1e-12)
  testthat::expect_error(
    whep:::.conservation_rel_error("bad", 1),
    "numeric"
  )

  # .join_conservation() keeps unmatched rows from BOTH sides and fills NA
  # without clobbering NaN.
  gridded <- tibble::tibble(
    code = c(1L, 2L, 4L),
    g_val = c(10, NaN, 5)
  )
  ref <- tibble::tibble(
    code = c(1L, 2L, 3L),
    r_val = c(10, 20, 30)
  )
  joined <- whep:::.join_conservation(
    gridded,
    ref,
    by = "code",
    fill = c("g_val", "r_val")
  ) |>
    dplyr::arrange(.data$code)
  testthat::expect_identical(joined$code, 1L:4L)
  testthat::expect_identical(joined$g_val[c(1L, 3L, 4L)], c(10, 0, 5))
  testthat::expect_true(is.nan(joined$g_val[[2L]]))
  testthat::expect_identical(joined$r_val, c(10, 20, 30, 0))
  testthat::expect_error(
    whep:::.join_conservation(gridded, ref, by = "code", fill = NA_character_),
    "fill"
  )

  # Offline parquet year/column/row-filter pushdown matches in-memory filtering.
  pq_path <- withr::local_tempfile(fileext = ".parquet")
  raw <- tibble::tribble(
    ~Year, ~Element,     ~Unit, ~Value,
    2001L, "Production", "t",   10,
    2002L, "Production", "t",   20,
    2002L, "Stocks",     "An",  30,
    2003L, "Area",       "ha",  40,
    2004L, "Stocks",     "An",  50
  )
  nanoparquet::write_parquet(raw, pq_path)

  # Non-contiguous years + AND-of-OR row_filter + column projection.
  filt <- list(
    list(Element = c("Production", "Stocks")),
    list(Unit = "t", Element = "Stocks")
  )
  pq_out <- whep:::.read_parquet_years(
    pq_path,
    years = c(2001L, 2004L),
    year_col = "Year",
    col_select = c("Element", "Value"),
    row_filter = filt
  )
  mem_out <- raw |>
    whep:::.apply_df_row_filter(filt) |>
    whep:::.filter_years_if_present(c(2001L, 2004L), "Year") |>
    dplyr::select("Element", "Value")
  testthat::expect_identical(pq_out, mem_out)

  # Empty and all-NA year vectors return 0 rows with requested schema.
  pq_empty <- whep:::.read_parquet_years(
    pq_path,
    years = integer(0),
    year_col = "Year",
    col_select = c("Year", "Value")
  )
  pq_na <- whep:::.read_parquet_years(
    pq_path,
    years = c(NA_integer_, NA_integer_),
    year_col = "Year",
    col_select = c("Year", "Value")
  )
  testthat::expect_identical(nrow(pq_empty), 0L)
  testthat::expect_identical(names(pq_empty), c("Year", "Value"))
  testthat::expect_identical(pq_na, pq_empty)

  # Missing year column aborts with whep_year_filter_error.
  testthat::expect_error(
    whep:::.read_parquet_years(pq_path, years = 2001L, year_col = "vintage"),
    class = "whep_year_filter_error"
  )
})

testthat::test_that("add_polity_code is deterministic and idempotent", {
  sample_in <- tibble::tribble(
    ~area_code,  ~year, ~val,
    16L,         1965L, 1,
    16L,         2000L, 2,
    51L,         1990L, 3,
    51L,         2015L, 4,
    16L,         1850L, 5,
    351L,        2000L, 6,
    99999L,      2000L, 7,
    NA_integer_, 2000L, 8
  )

  res_fwd <- whep::add_polity_code(sample_in)
  res_rev <- whep::add_polity_code(sample_in[rev(seq_len(nrow(sample_in))), ])
  testthat::expect_identical(
    res_rev[rev(seq_len(nrow(res_rev))), ],
    res_fwd
  )

  # Re-running add_polity_code() on its own output is idempotent.
  testthat::expect_identical(whep::add_polity_code(res_fwd), res_fwd)

  # Known transitions and unmapped / missing rows.
  testthat::expect_false(
    identical(res_fwd$polity_code[[1L]], res_fwd$polity_code[[2L]])
  )
  testthat::expect_identical(res_fwd$mapping_status[[4L]], "out_of_span")
  testthat::expect_identical(res_fwd$polity_code[[5L]], "BGD-1947-1971")
  testthat::expect_identical(res_fwd$mapping_status[[5L]], "backcast_anchor")
  testthat::expect_true(is.na(res_fwd$polity_code[[6L]]))
  testthat::expect_identical(res_fwd$mapping_status[[6L]], "unmapped")
  testthat::expect_true(is.na(res_fwd$polity_code[[7L]]))
  testthat::expect_true(is.na(res_fwd$polity_code[[8L]]))

  # backcast_polity = "present_day" relabels area 16 in 1850 to BGD-1971-2025.
  res_pd <- whep::add_polity_code(
    tibble::tibble(area_code = 16L, year = 1850L),
    backcast_polity = "present_day"
  )
  testthat::expect_identical(res_pd$polity_code, "BGD-1971-2025")
  testthat::expect_identical(res_pd$mapping_status, "backcast_anchor")

  # Yearless mode resolves to the current polity cleanly.
  res_cur <- whep::add_polity_code(
    tibble::tibble(area_code = c(16L, 203L)),
    year_column = NULL
  )
  testthat::expect_identical(
    res_cur$polity_code,
    c("BGD-1971-2025", "ESP-1800-2025")
  )

  # Empty tibble preserves zero rows and attaches typed polity columns.
  empty_res <- whep::add_polity_code(
    tibble::tibble(area_code = integer(), year = integer())
  )
  testthat::expect_identical(nrow(empty_res), 0L)
  testthat::expect_true("polity_code" %in% names(empty_res))
  testthat::expect_type(empty_res$polity_code, "character")

  # Missing area_code column and invalid backcast_polity abort.
  testthat::expect_error(
    whep::add_polity_code(tibble::tibble(year = 2000L)),
    "area_code"
  )
  testthat::expect_error(
    whep::add_polity_code(sample_in, backcast_polity = "invalid_mode"),
    class = "rlang_error"
  )
})

testthat::test_that("polity key, interval, and validity helpers hold", {
  # .ensure_polity_key(): trusts populated key, promotes reporting_polity_code,
  # backfills partial NA from area_code/year, and aborts on missing/invalid key.
  populated <- tibble::tibble(polity_code = c("ESP-1800-2025", "FRA-1919-2025"))
  testthat::expect_identical(whep:::.ensure_polity_key(populated), populated)

  promoted <- whep:::.ensure_polity_key(
    tibble::tibble(reporting_polity_code = c("ESP-1800-2025", "FRA-1919-2025"))
  )
  testthat::expect_identical(
    promoted$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )

  partial_na <- whep:::.ensure_polity_key(
    tibble::tibble(
      polity_code = c("ESP-1800-2025", NA_character_),
      area_code = c(203L, 68L),
      year = c(2000L, 2000L)
    )
  )
  testthat::expect_identical(
    partial_na$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )

  testthat::expect_error(
    whep:::.ensure_polity_key(tibble::tibble(polity_code = 1L:2L)),
    class = "whep_invalid_polity_key"
  )
  testthat::expect_error(
    whep:::.ensure_polity_key(tibble::tibble(
      polity_code = c("ESP-1800-2025", " ")
    )),
    class = "whep_invalid_polity_key"
  )
  testthat::expect_error(
    whep:::.ensure_polity_key(tibble::tibble(value = 1:2)),
    class = "whep_missing_polity_key"
  )

  # Half-open interval math: exclusive at succession, inclusive at open end.
  testthat::expect_identical(
    whep:::.polity_join_end_year(
      c(1993L, 2025L, 1991L),
      c(NA_integer_, NA_integer_, 1991L),
      c(FALSE, TRUE, FALSE)
    ),
    c(1993, 2026, 1992)
  )
  testthat::expect_identical(
    whep:::.polity_join_start_year(
      c(1956L, 2011L, NA_integer_),
      c(NA, 2012L, NA)
    ),
    c(1956, 2012, -Inf)
  )
  testthat::expect_identical(
    whep:::.polity_map_handover(
      c(50L, 50L, 10L),
      c(1961L, 1975L, 1961L),
      c(1974L, 2025L, 2025L)
    ),
    c(1975, Inf, Inf)
  )

  # polity_validity modes: keep vs flag vs drop exact row counts.
  pv_in <- tibble::tibble(
    area_code = c(51L, 51L, 203L),
    year = c(1990L, 2015L, 2000L),
    val = c(10, 20, 30)
  )
  testthat::expect_warning(
    kept <- whep:::.apply_polity_validity(pv_in, "keep"),
    class = "whep_report"
  )
  testthat::expect_warning(
    flagged <- whep:::.apply_polity_validity(pv_in, "flag", attach_flag = TRUE),
    class = "whep_report"
  )
  testthat::expect_warning(
    dropped <- whep:::.apply_polity_validity(pv_in, "drop"),
    class = "whep_report"
  )
  testthat::expect_identical(nrow(kept), 3L)
  testthat::expect_identical(
    flagged$reporting_polity_out_of_span,
    c(FALSE, TRUE, FALSE)
  )
  testthat::expect_identical(nrow(dropped), 2L)
  testthat::expect_identical(dropped$val, c(10, 30))

  # .combine_polity_validity() sums row counts and rejects mixed modes.
  s1 <- list(
    gaps = tibble::tibble(area_code = 51L, year = 2015L),
    n_rows = 2L,
    polity_validity = "keep"
  )
  s2 <- list(
    gaps = tibble::tibble(area_code = 51L, year = 2016L),
    n_rows = 3L,
    polity_validity = "keep"
  )
  comb <- whep:::.combine_polity_validity(list(s1, s2))
  testthat::expect_identical(comb$n_rows, 5L)
  testthat::expect_identical(nrow(comb$gaps), 2L)
  testthat::expect_error(
    whep:::.combine_polity_validity(list(
      s1,
      list(gaps = s2$gaps, n_rows = 1L, polity_validity = "drop")
    )),
    "different modes"
  )
  # polity_coverage_gaps() counts duplicate rows and validates arguments.
  gap_in <- tibble::tibble(
    area_code = c(51L, 51L, 16L, 203L),
    year = c(2015L, 2015L, 1850L, 2000L)
  )
  gaps <- whep::polity_coverage_gaps(gap_in)
  testthat::expect_identical(nrow(gaps), 2L)
  testthat::expect_identical(gaps$area_code, c(16L, 51L))
  testthat::expect_identical(gaps$n_rows, c(1L, 2L))
  testthat::expect_identical(
    gaps$gap_kind,
    c("backcast_anchor", "polity_ended")
  )
  testthat::expect_identical(
    nrow(whep::polity_coverage_gaps(gap_in, year_column = NULL)),
    0L
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(
      gap_in,
      code_column = "year",
      year_column = "year"
    ),
    "different columns"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(gap_in, backcast_anchor = NA_real_),
    "backcast_anchor"
  )
})

# 2. Mapping tables and referential integrity (R/table_mappings.R) -------------

testthat::test_that("polities and polity_regions form an aligned bijection", {
  pol <- .umi_polities_attrs()
  pr <- whep::polity_regions

  testthat::expect_s3_class(pr, "tbl_df")
  testthat::expect_identical(nrow(pr), nrow(pol))
  testthat::expect_identical(anyDuplicated(pol$polity_code), 0L)
  testthat::expect_identical(anyDuplicated(pr$polity_code), 0L)
  testthat::expect_setequal(pr$polity_code, pol$polity_code)

  idx <- match(pol$polity_code, pr$polity_code)
  testthat::expect_identical(pr$polity_name[idx], pol$polity_name)
  testthat::expect_identical(pr$iso3c[idx], pol$iso3_code)
  testthat::expect_identical(pr$continent[idx], pol$continent)

  # Upstream identity SHA256 digest and FAOSTAT unmapped-area metadata exist.
  sha <- attr(whep::polities, "upstream_identity_sha256")
  testthat::expect_true(rlang::is_string(sha))
  testthat::expect_true(grepl("^[0-9a-f]{64}$", sha))

  unmapped_meta <- attr(whep::polities, "faostat_unmapped_areas")
  testthat::expect_type(unmapped_meta, "list")
  testthat::expect_true(all(
    c(
      "group_code_min",
      "deliberate_area_codes",
      "subthreshold_group_codes"
    ) %in%
      names(unmapped_meta)
  ))
  testthat::expect_gt(unmapped_meta$group_code_min, 0L)
  testthat::expect_true(351L %in% unmapped_meta$deliberate_area_codes)
})

testthat::test_that("polities succession graph has live endpoints only", {
  pol <- .umi_polities_attrs()
  live <- pol$polity_code

  succ_edges <- .umi_split_codes(pol$polity_code, pol$successor)
  pred_edges <- .umi_split_codes(pol$polity_code, pol$predecessor)

  testthat::expect_gt(nrow(succ_edges), 0L)
  testthat::expect_gt(nrow(pred_edges), 0L)
  testthat::expect_true(all(succ_edges$to %in% live))
  testthat::expect_true(all(pred_edges$to %in% live))
  testthat::expect_false(any(succ_edges$from == succ_edges$to))
  testthat::expect_false(any(pred_edges$from == pred_edges$to))

  # Open polities never overlap handed-over predecessors.
  open_codes <- whep:::.open_polity_codes(pol)
  handed_over <- whep:::.handed_over_polity_codes(pol)
  testthat::expect_gt(length(open_codes), 0L)
  testthat::expect_identical(intersect(open_codes, handed_over), character(0))
  testthat::expect_true(all(open_codes %in% live))
})

testthat::test_that("polity_area_crosswalk matches polities and unique keys", {
  cw <- whep::polity_area_crosswalk
  pol <- .umi_polities_attrs()

  # Every carried polity attribute matches polities identically on matched rows.
  matched <- cw[!is.na(cw$polity_code), ]
  idx <- match(matched$polity_code, pol$polity_code)
  testthat::expect_false(anyNA(idx))
  carried_pairs <- c(
    polity_name = "polity_name",
    polity_start_year = "start_year",
    polity_end_year = "end_year",
    polity_type = "polity_type",
    iso3_code = "iso3_code",
    cow_code = "cow_code",
    continent = "continent",
    wiki_status = "wiki_status",
    polygon_status = "polygon_status",
    has_geometry = "has_geometry"
  )
  purrr::iwalk(carried_pairs, function(pol_col, cw_col) {
    testthat::expect_identical(matched[[cw_col]], pol[[pol_col]][idx])
  })

  # Every unmapped row keeps NA in all carried polity columns.
  unmapped <- cw[is.na(cw$polity_code), ]
  testthat::expect_gt(nrow(unmapped), 0L)
  purrr::walk(names(carried_pairs), function(cw_col) {
    testthat::expect_true(all(is.na(unmapped[[cw_col]])))
  })

  # Deliberate unmapped FAOSTAT codes from polities metadata stay unmapped.
  delib <- attr(whep::polities, "faostat_unmapped_areas")$deliberate_area_codes
  delib_rows <- cw[!is.na(cw$area_code) & cw$area_code %in% delib, ]
  testthat::expect_gt(nrow(delib_rows), 0L)
  testthat::expect_true(all(delib_rows$mapping_status == "unmapped"))
  testthat::expect_true(all(is.na(delib_rows$polity_code)))

  # Every (area_code, year) over 1961-2025 resolves to exactly one row.
  areas <- sort(unique(stats::na.omit(cw$area_code)))
  grid <- tidyr::expand_grid(area_code = areas, year = 1961L:2025L)
  resolved <- whep::add_polity_code(grid)
  testthat::expect_identical(nrow(resolved), nrow(grid))
  testthat::expect_identical(resolved$area_code, grid$area_code)
  testthat::expect_identical(resolved$year, grid$year)
  # Every non-NA resolved polity exists in polities.
  resolved_codes <- stats::na.omit(resolved$polity_code)
  testthat::expect_true(all(resolved_codes %in% pol$polity_code))
})

testthat::test_that("polity_containment is a bounded global DAG", {
  edges <- whep::polity_containment
  pol <- .umi_polities_attrs()

  testthat::expect_gt(nrow(edges), 0L)
  testthat::expect_true(all(edges$member_code %in% pol$polity_code))
  testthat::expect_true(all(edges$container_code %in% pol$polity_code))
  testthat::expect_false(any(edges$member_code == edges$container_code))
  testthat::expect_true(all(edges$start_year < edges$end_year))

  # Global cycle-freeness (no cycles of ANY length, not only 2-cycles).
  testthat::expect_true(
    .umi_kahn_acyclic(edges$member_code, edges$container_code)
  )

  # Every edge validity span lies inside both endpoint polity spans.
  m_idx <- match(edges$member_code, pol$polity_code)
  c_idx <- match(edges$container_code, pol$polity_code)
  testthat::expect_true(all(edges$start_year >= pol$start_year[m_idx]))
  testthat::expect_true(all(edges$end_year <= pol$end_year[m_idx]))
  testthat::expect_true(all(edges$start_year >= pol$start_year[c_idx]))
  testthat::expect_true(all(edges$end_year <= pol$end_year[c_idx]))
})

testthat::test_that("polity_code_renames is unchained and never leaks", {
  ren <- whep::polity_code_renames
  pol <- .umi_polities_attrs()
  old_codes <- ren$old_code

  testthat::expect_gt(nrow(ren), 0L)
  testthat::expect_identical(anyDuplicated(old_codes), 0L)
  testthat::expect_true(all(ren$old_code != ren$new_code))
  testthat::expect_true(all(ren$new_code %in% pol$polity_code))
  # Non-chaining: no replacement code is itself a retired old_code.
  testthat::expect_identical(intersect(old_codes, ren$new_code), character(0))

  # No retired old_code leaks into any live mapping dataset.
  testthat::expect_false(any(pol$polity_code %in% old_codes))
  testthat::expect_false(any(whep::polity_regions$polity_code %in% old_codes))
  testthat::expect_false(
    any(whep::polity_area_crosswalk$polity_code %in% old_codes, na.rm = TRUE)
  )
  testthat::expect_false(
    any(whep::polity_label_aliases$polity_code %in% old_codes)
  )
  testthat::expect_false(
    any(whep::polity_containment$member_code %in% old_codes)
  )
  testthat::expect_false(
    any(whep::polity_containment$container_code %in% old_codes)
  )
  testthat::expect_false(
    any(whep::polity_label_item_corrections$polity_code %in% old_codes)
  )
})

testthat::test_that("label aliases and item corrections have unique keys", {
  al <- whep::polity_label_aliases
  co <- whep::polity_label_item_corrections
  pol <- .umi_polities_attrs()

  testthat::expect_identical(
    anyDuplicated(al[, c(
      "source_label",
      "source",
      "year_start",
      "year_end",
      "indicator"
    )]),
    0L
  )
  testthat::expect_true(all(al$confidence %in% c("high", "medium", "low")))
  testthat::expect_identical(attr(al, "label_key"), "qualifiers_kept")
  testthat::expect_true(all(al$polity_code %in% pol$polity_code))

  testthat::expect_gt(nrow(co), 0L)
  testthat::expect_true(all(co$year_start <= co$year_end))
  testthat::expect_true(
    all(co$polity_code %in% c(pol$polity_code, "UNROUTED"))
  )
  testthat::expect_true(all(nzchar(trimws(co$correct_label))))
})

# 3. Lookup function round-trip and missing-key invariants ---------------------

testthat::test_that("catalog lookups round-trip with order and NAs", {
  # Reversed + duplicated + NA/unknown rows never drop or fan out rows.
  cbs_all <- whep::items_cbs
  cbs_in <- tibble::tibble(
    item_cbs_code = c(
      rev(cbs_all$item_cbs_code),
      cbs_all$item_cbs_code[[1L]],
      NA_real_,
      -999,
      999999
    )
  )
  cbs_out <- cbs_in |>
    whep::add_item_cbs_name() |>
    whep::add_item_cbs_code(code_column = "code_rt")
  testthat::expect_identical(nrow(cbs_out), nrow(cbs_in))
  n_cbs <- nrow(cbs_all)
  testthat::expect_identical(
    cbs_out$code_rt[seq_len(n_cbs)],
    rev(cbs_all$item_cbs_code)
  )
  testthat::expect_identical(
    cbs_out$code_rt[[n_cbs + 1L]],
    cbs_all$item_cbs_code[[1L]]
  )
  testthat::expect_true(all(is.na(cbs_out$item_cbs_name[
    (n_cbs + 2L):nrow(cbs_out)
  ])))
  testthat::expect_true(all(is.na(cbs_out$code_rt[(n_cbs + 2L):nrow(cbs_out)])))

  # Same full-catalog + missing-key round-trip for items_prod.
  prod_all <- whep::items_prod
  prod_in <- tibble::tibble(
    item_prod_code = c(
      rev(prod_all$item_prod_code),
      NA_real_,
      -1,
      888888
    )
  )
  prod_out <- prod_in |>
    whep::add_item_prod_name() |>
    whep::add_item_prod_code(code_column = "code_rt")
  testthat::expect_identical(nrow(prod_out), nrow(prod_in))
  n_prod <- nrow(prod_all)
  testthat::expect_identical(
    prod_out$code_rt[seq_len(n_prod)],
    rev(prod_all$item_prod_code)
  )
  testthat::expect_true(all(is.na(prod_out$code_rt[
    (n_prod + 1L):nrow(prod_out)
  ])))

  # Full polities name and polity_regions lookups preserve order and NAs.
  pol_codes <- c(
    rev(whep::polities$polity_code),
    NA_character_,
    "FAKE-1900-2000"
  )
  pol_in <- tibble::tibble(polity_code = pol_codes)
  pol_out <- pol_in |>
    whep::add_polity_name() |>
    whep::add_polity_region(cols = whep:::.polity_region_cols())
  n_pol <- nrow(whep::polities)
  testthat::expect_identical(nrow(pol_out), length(pol_codes))
  testthat::expect_identical(
    pol_out$polity_name[seq_len(n_pol)],
    rev(whep::polities$polity_name)
  )
  testthat::expect_true(all(is.na(pol_out$polity_name[
    (n_pol + 1L):nrow(pol_out)
  ])))
  testthat::expect_true(all(is.na(pol_out$continent[
    (n_pol + 1L):nrow(pol_out)
  ])))

  # Area lookups handle numeric codes, digit strings, ISO3, and missing keys.
  area_num <- tibble::tibble(area_code = c(203L, 68L, NA_integer_, 99999L)) |>
    whep::add_area_name() |>
    whep::add_area_code(code_column = "code_rt")
  testthat::expect_identical(
    area_num$area_name,
    c("Spain", "France", NA_character_, NA_character_)
  )
  testthat::expect_identical(
    area_num$code_rt,
    c(203L, 68L, NA_integer_, NA_integer_)
  )

  area_iso <- tibble::tibble(
    area_code = c("ESP", "FRA", "ZZZ", NA_character_)
  ) |>
    whep::add_area_name()
  testthat::expect_identical(
    area_iso$area_name,
    c("Spain", "France", NA_character_, NA_character_)
  )
})

testthat::test_that("resolve_polity_label honours qualifiers and rules", {
  # Normalisation is idempotent and preserves bracketed qualifiers.
  raw_labels <- c(
    "The Netherlands",
    "British India (excl. Burma)",
    "C\u00f4te d'Ivoire",
    "  T\u00fcrkiye  ",
    NA_character_
  )
  norm1 <- whep:::.norm_polity_label(raw_labels)
  norm2 <- whep:::.norm_polity_label(norm1)
  testthat::expect_identical(norm2, norm1)
  testthat::expect_identical(norm1[[1L]], "netherlands")
  testthat::expect_true(grepl("excl burma", norm1[[2L]], fixed = TRUE))
  testthat::expect_true(is.na(norm1[[5L]]))

  # Empty and unknown/NA inputs return typed character vectors without error.
  testthat::expect_identical(
    whep::resolve_polity_label(character(0)),
    character(0)
  )
  unk <- whep::resolve_polity_label(
    c(NA_character_, "Not A Real Polity XYZ"),
    year = 2000L
  )
  testthat::expect_identical(unk, c(NA_character_, NA_character_))

  # back_cast = TRUE resolves a back_cast alias; back_cast = FALSE drops it.
  al <- whep::polity_label_aliases
  bc_row <- al[!is.na(al$disposition) & al$disposition == "back_cast", ][1L, ]
  testthat::expect_identical(
    whep::resolve_polity_label(
      bc_row$source_label,
      source = bc_row$source,
      year = bc_row$year_start,
      back_cast = TRUE
    ),
    bc_row$polity_code
  )
  testthat::expect_identical(
    whep::resolve_polity_label(
      bc_row$source_label,
      source = bc_row$source,
      year = bc_row$year_start,
      back_cast = FALSE
    ),
    NA_character_
  )

  # Ambiguous subnational name warns without country and resolves with country.
  testthat::expect_warning(
    amb <- whep::resolve_polity_label("Santa Cruz", year = 2000L),
    class = "whep_warn_ambiguous_polity_name"
  )
  testthat::expect_true(is.na(amb))
  sc_arg <- whep::resolve_polity_label(
    "Santa Cruz",
    year = 2000L,
    country = "ARG"
  )
  sc_bol <- whep::resolve_polity_label(
    "Santa Cruz",
    year = 2000L,
    country = "BOL"
  )
  testthat::expect_true(sc_arg %in% whep::polities$polity_code)
  testthat::expect_true(sc_bol %in% whep::polities$polity_code)
  testthat::expect_false(identical(sc_arg, sc_bol))

  # Item corrections: UNROUTED resolves to NA; unit-scoped rule requires unit.
  co <- whep::polity_label_item_corrections
  u_row <- co[co$polity_code == "UNROUTED", ][1L, ]
  testthat::expect_true(is.na(whep::resolve_polity_label(
    u_row$source_label,
    source = u_row$source,
    year = u_row$year_start,
    item = u_row$item,
    unit = if (is.na(u_row$unit)) NULL else u_row$unit
  )))

  s_row <- co[!is.na(co$unit), ][1L, ]
  testthat::expect_error(
    whep::resolve_polity_label(
      s_row$source_label,
      source = s_row$source,
      year = s_row$year_start,
      item = s_row$item
    ),
    class = "whep_error_unscoped_label_item_correction"
  )
  testthat::expect_identical(
    whep::resolve_polity_label(
      s_row$source_label,
      source = s_row$source,
      year = s_row$year_start,
      item = s_row$item,
      unit = s_row$unit
    ),
    s_row$polity_code
  )
})

# 4. Input registry metadata & offline helpers (R/whep_inputs.R) ---------------

testthat::test_that("whep_inputs.csv and whep_inputs obey invariants", {
  csv_path <- system.file("extdata", "whep_inputs.csv", package = "whep")
  testthat::expect_true(nzchar(csv_path) && file.exists(csv_path))

  from_csv <- whep::whep_registry(csv_path)
  reg <- whep::whep_inputs
  testthat::expect_identical(
    tibble::as_tibble(from_csv),
    tibble::as_tibble(reg)
  )

  expected_cols <- c(
    "alias",
    "board_url",
    "version",
    "access",
    "public_alternative"
  )
  testthat::expect_named(reg, expected_cols)
  testthat::expect_true(all(vapply(reg, is.character, logical(1L))))
  testthat::expect_gt(nrow(reg), 50L)

  # Unique, trimmed, non-missing aliases that never shadow a package dataset.
  testthat::expect_false(anyNA(reg$alias))
  testthat::expect_true(all(nzchar(trimws(reg$alias))))
  testthat::expect_identical(reg$alias, trimws(reg$alias))
  testthat::expect_identical(anyDuplicated(reg$alias), 0L)
  pkg_datasets <- utils::data(package = "whep")$results[, "Item"]
  testthat::expect_identical(intersect(reg$alias, pkg_datasets), character(0))

  # Valid access, board_url, version, and public_alternative invariants.
  testthat::expect_false(anyNA(reg$access))
  testthat::expect_true(all(reg$access %in% c("public", "restricted")))
  is_pub <- reg$access == "public"
  testthat::expect_true(all(
    stringr::str_detect(reg$board_url[is_pub], whep:::.registry_board_regex())
  ))
  testthat::expect_true(all(is.na(reg$public_alternative[is_pub])))
  if (any(!is_pub)) {
    testthat::expect_true(all(
      whep:::.valid_restricted_path(reg$board_url[!is_pub])
    ))
    alts <- stats::na.omit(reg$public_alternative[!is_pub])
    testthat::expect_true(all(alts %in% reg$alias[is_pub]))
    testthat::expect_false(any(alts %in% reg$alias[!is_pub]))
  }
  testthat::expect_false(anyNA(reg$version))
  testthat::expect_true(all(
    stringr::str_detect(reg$version, whep:::.pins_version_regex())
  ))

  # Every internal alias census stays a subset of whep_inputs$alias.
  testthat::expect_true(all(whep:::.legacy_reference_aliases() %in% reg$alias))
  testthat::expect_true(all(whep:::.predecessor_batch_aliases() %in% reg$alias))
  testthat::expect_true(all(
    whep:::.predecessor_batch_build_path() %in% reg$alias
  ))
  testthat::expect_true(all(whep:::.polity_keyed_pin_aliases() %in% reg$alias))
})

testthat::test_that("whep_registry and validator reject malformed inputs", {
  dir <- withr::local_tempdir()
  valid <- .umi_sample_registry()
  valid_csv <- .umi_write_csv(dir, "valid.csv", valid)

  loaded <- whep::whep_registry(valid_csv)
  testthat::expect_identical(nrow(loaded), nrow(valid))
  testthat::expect_true(all(vapply(loaded, is.character, logical(1L))))

  # Optional access / public_alternative columns may be omitted.
  minimal <- dplyr::select(valid[1L:3L, ], "alias", "board_url", "version")
  min_out <- whep:::.validate_registry(minimal)
  testthat::expect_identical(nrow(min_out), 3L)

  # All-NA logical version / public_alternative columns are coerced to text.
  all_na_ver <- tibble::tibble(
    alias = "pin_x",
    board_url = .umi_sample_pub_url(),
    version = NA,
    access = "public",
    public_alternative = NA
  )
  coerced <- whep:::.validate_registry(all_na_ver)
  testthat::expect_type(coerced$version, "character")

  # Invalid path arguments.
  testthat::expect_error(
    whep::whep_registry(123),
    class = "whep_registry_error"
  )
  testthat::expect_error(
    whep::whep_registry(""),
    class = "whep_registry_error"
  )
  testthat::expect_error(
    whep::whep_registry(file.path(dir, "does_not_exist.csv")),
    class = "whep_registry_error"
  )

  # Malformed registry data frames all abort with whep_registry_error.
  bad_dfs <- list(
    not_df = list(alias = "a"),
    zero_rows = valid[0L, ],
    no_alias_col = dplyr::select(valid, -"alias"),
    no_board_col = dplyr::select(valid, -"board_url"),
    no_ver_col = dplyr::select(valid, -"version"),
    non_chr_alias = dplyr::mutate(valid[1L, ], alias = 1L),
    non_chr_board = dplyr::mutate(valid[1L, ], board_url = 1L),
    non_chr_ver = dplyr::mutate(valid[1L, ], version = 20260101L),
    non_chr_alt = dplyr::mutate(valid[1L, ], public_alternative = 99L),
    na_alias = dplyr::mutate(valid[1L, ], alias = NA_character_),
    blank_alias = dplyr::mutate(valid[1L, ], alias = "   "),
    dup_alias = dplyr::bind_rows(valid[1L, ], valid[1L, ]),
    bad_access = dplyr::mutate(valid[1L, ], access = "private"),
    na_access = dplyr::mutate(valid[1L, ], access = NA_character_),
    pub_on_restricted = dplyr::mutate(
      valid[4L, ],
      board_url = .umi_sample_pub_url()
    ),
    restricted_on_pub = dplyr::mutate(
      valid[1L, ],
      board_url = "restricted:priv/_pins.yaml"
    ),
    traversal_url = dplyr::mutate(
      valid[4L, ],
      board_url = "restricted:a/../b/_pins.yaml"
    ),
    encoded_traversal = dplyr::mutate(
      valid[4L, ],
      board_url = "restricted:%2e%2e/_pins.yaml"
    ),
    bad_version = dplyr::mutate(valid[1L, ], version = "2026-01-01")
  )
  purrr::iwalk(bad_dfs, function(df, nm) {
    testthat::expect_error(
      whep:::.validate_registry(df),
      class = "whep_registry_error",
      label = nm
    )
  })
})

testthat::test_that("version selection, path security, and vintage guards", {
  # .choose_version() complete truth table.
  frozen <- "20260101T000000Z-abc12"
  testthat::expect_identical(whep:::.choose_version(frozen, NULL), frozen)
  testthat::expect_identical(whep:::.choose_version(frozen, ""), frozen)
  testthat::expect_identical(whep:::.choose_version(frozen, "   "), frozen)
  testthat::expect_identical(
    whep:::.choose_version(frozen, NA_character_),
    frozen
  )
  testthat::expect_null(whep:::.choose_version(frozen, "latest"))
  testthat::expect_null(whep:::.choose_version(NA_character_, NULL))
  testthat::expect_null(whep:::.choose_version("", NULL))
  testthat::expect_null(whep:::.choose_version("latest", NULL))
  testthat::expect_identical(
    whep:::.choose_version(frozen, "20260202T000000Z-def34"),
    "20260202T000000Z-def34"
  )

  # .valid_restricted_path() rejects traversal, query, fragment, backslash.
  testthat::expect_true(
    whep:::.valid_restricted_path("restricted:sub/dir/_pins.yaml")
  )
  testthat::expect_true(whep:::.valid_restricted_path("restricted:_pins.yaml"))
  bad_paths <- c(
    "restricted:../_pins.yaml",
    "restricted:a/./_pins.yaml",
    "restricted:%2e%2e/_pins.yaml",
    "restricted:a\\b/_pins.yaml",
    "restricted:a/_pins.yaml?x=1",
    "restricted:a/_pins.yaml#frag",
    "https://saco.csic.es/public.php/dav/files/x/_pins.yaml",
    "restricted:a/other.yaml"
  )
  testthat::expect_true(all(!whep:::.valid_restricted_path(bad_paths)))
  testthat::expect_identical(
    whep:::.restricted_board_url(
      "restricted:priv/_pins.yaml",
      "https://saco.csic.es/remote.php/dav/files/u/root/"
    ),
    "https://saco.csic.es/remote.php/dav/files/u/root/priv/_pins.yaml"
  )
  testthat::expect_error(
    whep:::.restricted_board_url("restricted:../_pins.yaml", "https://h/"),
    class = "whep_registry_error"
  )

  # .fetch_file_info() is immune to a registry column named `file_alias`.
  reg_masked <- dplyr::mutate(
    .umi_sample_registry(),
    file_alias = "pin_b"
  )
  info <- whep:::.fetch_file_info("pin_a", reg_masked)
  testthat::expect_identical(info$alias, "pin_a")
  testthat::expect_error(
    whep:::.fetch_file_info("missing_pin", reg_masked),
    "no file entry"
  )
  testthat::expect_error(
    whep:::.fetch_file_info(
      "pin_a",
      dplyr::bind_rows(reg_masked[1L, ], reg_masked[1L, ])
    ),
    "only one"
  )

  # .resolve_whep_path() with a synthetic non-WHEP env var.
  tmp_dir <- withr::local_tempdir()
  env_nm <- "TEST_SYNTHETIC_PATH_GUARD"
  withr::local_envvar(stats::setNames(list(NA_character_), env_nm))
  testthat::expect_null(
    whep:::.resolve_whep_path(NULL, env_nm, required = FALSE)
  )
  testthat::expect_error(
    whep:::.resolve_whep_path(NULL, env_nm, required = TRUE),
    env_nm
  )
  testthat::expect_identical(
    whep:::.resolve_whep_path(tmp_dir, env_nm, must_exist = TRUE),
    tmp_dir
  )
  testthat::expect_error(
    whep:::.resolve_whep_path(
      file.path(tmp_dir, "absent"),
      env_nm,
      must_exist = TRUE
    ),
    "does not exist"
  )

  # .check_pin_polities_sha256() matches, warns on missing/corrupt/mismatch.
  sha_now <- whep:::.current_polities_sha256()
  pin_dir <- withr::local_tempdir()
  pin_file <- file.path(pin_dir, "data.parquet")
  writeLines("dummy", pin_file)

  # Missing data.txt warns missing.
  testthat::expect_warning(
    ok_miss <- whep:::.check_pin_polities_sha256("admin-shares", pin_file),
    class = "whep_warn_pin_polities_sha256_missing"
  )
  testthat::expect_false(ok_miss)

  # Matching SHA passes silently.
  yaml::write_yaml(
    list(user = list(polities_sha256 = sha_now)),
    file.path(pin_dir, "data.txt")
  )
  testthat::expect_no_warning(
    ok_match <- whep:::.check_pin_polities_sha256("admin-shares", pin_file)
  )
  testthat::expect_true(ok_match)

  # Mismatched SHA warns mismatch.
  yaml::write_yaml(
    list(user = list(polities_sha256 = strrep("0", 64L))),
    file.path(pin_dir, "data.txt")
  )
  testthat::expect_warning(
    ok_bad <- whep:::.check_pin_polities_sha256("admin-shares", pin_file),
    class = "whep_warn_pin_polities_sha256_mismatch"
  )
  testthat::expect_false(ok_bad)

  # Non-polity-keyed alias stays silent even with mismatched SHA.
  testthat::expect_no_warning(
    whep:::.check_pin_polities_sha256("faostat-production", pin_file)
  )
})

testthat::test_that("offline restricted-access metadata and provenance hold", {
  # URL parsing and HTTP status classification are pure offline functions.
  testthat::expect_identical(
    whep:::.share_link_dav("https://saco.csic.es/s/AbC123"),
    "https://saco.csic.es/public.php/dav/files/AbC123/"
  )
  testthat::expect_identical(
    whep:::.share_link_dav("https://saco.csic.es/index.php/s/AbC123/"),
    "https://saco.csic.es/public.php/dav/files/AbC123/"
  )
  testthat::expect_null(
    whep:::.share_link_dav("https://saco.csic.es/remote.php/dav/files/u/f/")
  )
  testthat::expect_identical(
    whep:::.dav_login("https://saco.csic.es/remote.php/dav/files/alice%20b/f/"),
    "alice b"
  )
  testthat::expect_identical(whep:::.status_from_code(200L), "available")
  testthat::expect_identical(whep:::.status_from_code(401L), "unauthorised")
  testthat::expect_identical(whep:::.status_from_code(403L), "unauthorised")
  testthat::expect_identical(whep:::.status_from_code(404L), "missing")
  testthat::expect_identical(whep:::.status_from_code(503L), "unreachable")

  # whep_data_access_status(check = FALSE) offline with mocked credentials.
  testthat::local_mocked_bindings(
    .restricted_credentials = function() NULL,
    .package = "whep"
  )
  st_unconf <- whep::whep_data_access_status(check = FALSE)
  testthat::expect_s3_class(st_unconf, "tbl_df")
  testthat::expect_named(
    st_unconf,
    c(
      "input",
      "public_alternative",
      "configured",
      "credential_type",
      "host",
      "status"
    )
  )
  testthat::expect_true(all(!st_unconf$configured))
  testthat::expect_true(all(st_unconf$status == "not_configured"))

  testthat::local_mocked_bindings(
    .restricted_credentials = function() {
      list(
        base = "https://saco.csic.es/remote.php/dav/files/alice/restricted/",
        user = "alice",
        secret = "dummy",
        type = "account"
      )
    },
    .package = "whep"
  )
  st_conf <- whep::whep_data_access_status(check = FALSE)
  testthat::expect_true(all(st_conf$configured))
  testthat::expect_true(all(st_conf$credential_type == "account"))
  testthat::expect_true(all(st_conf$host == "saco.csic.es"))
  testthat::expect_true(all(st_conf$status == "not_checked"))

  # Provenance propagation and publish refusal.
  pub <- tibble::tibble(x = 1:3)
  testthat::expect_identical(whep::whep_data_access(pub), "unknown")
  testthat::expect_identical(whep::whep_assert_publishable(pub), pub)

  restr <- whep::whep_carry_access(
    tibble::tibble(x = 1:3, data_access = "restricted")
  )
  derived <- restr |>
    dplyr::select("x") |>
    dplyr::summarise(total = sum(.data$x))
  testthat::expect_identical(whep::whep_data_access(derived), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(derived),
    class = "whep_restricted_publish"
  )
  carried <- whep::whep_carry_access(pub, derived)
  testthat::expect_identical(whep::whep_data_access(carried), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(carried),
    class = "whep_restricted_publish"
  )

  # .arg_match_access() accepts valid choices and labels restricted on error.
  testthat::expect_identical(
    whep:::.arg_match_access("pub", c("pub", "priv"), restricted = "priv"),
    "pub"
  )
  testthat::expect_error(
    whep:::.arg_match_access("other", c("pub", "priv"), restricted = "priv"),
    "Restricted access"
  )
})

# 5. Pointblank schema expectations --------------------------------------------

testthat::test_that("mapping tables and whep_inputs pass pointblank", {
  testthat::skip_if_not_installed("pointblank")

  pol <- .umi_polities_attrs()
  pointblank::expect_col_exists(
    pol,
    c("polity_code", "polity_name", "start_year", "end_year", "has_geometry")
  )
  pointblank::expect_col_vals_not_null(
    pol,
    c("polity_code", "polity_name", "start_year", "end_year", "has_geometry")
  )
  pointblank::expect_col_vals_not_null(
    whep::polity_regions,
    c("polity_code", "polity_name")
  )
  pointblank::expect_col_vals_in_set(
    whep::polity_area_crosswalk,
    "mapping_source",
    c("upstream_map", "prefix_fallback")
  )
  pointblank::expect_col_vals_in_set(
    whep::polity_area_crosswalk,
    "mapping_status",
    c("matched", "manual", "unmapped", "not_a_reporting_area")
  )
  pointblank::expect_col_vals_in_set(
    whep::polity_label_aliases,
    "confidence",
    c("high", "medium", "low")
  )
  pointblank::expect_col_vals_not_null(
    whep::whep_inputs,
    c("alias", "board_url", "version", "access")
  )
  pointblank::expect_col_vals_in_set(
    whep::whep_inputs,
    "access",
    c("public", "restricted")
  )
})
