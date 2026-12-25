schema_fixture <- function() {
  list(
    columns = list(
      list(name = "year", type = "integer", min = 1961L, max = 2023L),
      list(name = "area_code", type = "integer", allow_missing = FALSE),
      list(
        name = "source",
        type = "character",
        allowed = c("FAOSTAT_prod", "LUH2")
      ),
      list(name = "value", type = "double", min = 0)
    ),
    key = c("year", "area_code")
  )
}

data_fixture <- function() {
  tibble::tribble(
    ~year, ~area_code, ~source,        ~value,
    2000L, 4L,         "FAOSTAT_prod", 1,
    2001L, 4L,         "LUH2",         2
  )
}

test_that("a conforming table yields zero diagnostics", {
  diagnostics <- whep::check_table_schema(data_fixture(), schema_fixture())

  expect_s3_class(diagnostics, "tbl_df")
  expect_equal(nrow(diagnostics), 0)
  expect_named(
    diagnostics,
    c("row", "column", "rule", "value", "severity", "detail")
  )
  expect_type(diagnostics$row, "integer")
})

test_that("validation never changes the input table", {
  data <- data_fixture() |>
    dplyr::group_by(area_code)
  before <- data

  whep::check_table_schema(data, schema_fixture())
  returned <- whep::assert_table_schema(data, schema_fixture())

  expect_identical(data, before)
  expect_identical(returned, before)
})

test_that("out-of-bounds and out-of-vocabulary values are reported", {
  data <- tibble::tribble(
    ~year, ~area_code, ~source,        ~value,
    1900L, 4L,         "FAOSTAT_prod", 1,
    2000L, 8L,         "guess",        -2
  )

  diagnostics <- whep::check_table_schema(data, schema_fixture())

  expect_equal(
    diagnostics$rule,
    c("below_min", "not_allowed", "below_min")
  )
  expect_equal(diagnostics$column, c("year", "source", "value"))
  expect_equal(diagnostics$row, c(1L, 2L, 2L))
  expect_equal(diagnostics$value, c("1900", "guess", "-2"))
  expect_true(all(diagnostics$severity == "error"))
})

test_that("an above-max value is reported", {
  data <- dplyr::mutate(data_fixture(), year = c(2024L, 2025L))

  diagnostics <- whep::check_table_schema(data, schema_fixture())

  expect_equal(diagnostics$rule, c("above_max", "above_max"))
  expect_equal(diagnostics$row, c(1L, 2L))
})

test_that("a type mismatch is reported once, not once per row", {
  data <- dplyr::mutate(data_fixture(), year = as.double(year))

  diagnostics <- whep::check_table_schema(data, schema_fixture())

  expect_equal(nrow(diagnostics), 1)
  expect_equal(diagnostics$rule, "type_mismatch")
  expect_equal(diagnostics$column, "year")
  expect_equal(diagnostics$value, "double")
  expect_true(is.na(diagnostics$row))
})

test_that("missing values are reported only where forbidden", {
  data <- dplyr::mutate(
    data_fixture(),
    year = c(NA_integer_, 2001L),
    area_code = c(NA_integer_, 4L)
  )

  diagnostics <- whep::check_table_schema(data, schema_fixture())

  expect_equal(diagnostics$rule, "missing_value")
  expect_equal(diagnostics$column, "area_code")
  expect_equal(diagnostics$row, 1L)
})

test_that("a missing required column is reported, an optional one is not", {
  schema <- schema_fixture()
  schema$columns[[4]]$required <- FALSE
  data <- dplyr::select(data_fixture(), -source, -value)

  diagnostics <- whep::check_table_schema(data, schema)

  expect_equal(diagnostics$rule, "missing_column")
  expect_equal(diagnostics$column, "source")
  expect_match(diagnostics$detail, "character column")
})

test_that("duplicate keys and duplicate column values are reported", {
  schema <- schema_fixture()
  schema$columns[[3]]$unique <- TRUE
  data <- tibble::tribble(
    ~year, ~area_code, ~source, ~value,
    2000L, 4L,         "LUH2",  1,
    2000L, 4L,         "LUH2",  2
  )

  diagnostics <- whep::check_table_schema(data, schema)

  expect_equal(
    diagnostics$rule,
    c("duplicate_value", "duplicate_value", "duplicate_key", "duplicate_key")
  )
  expect_equal(diagnostics$row, c(1L, 2L, 1L, 2L))
  expect_equal(diagnostics$value[3:4], c("2000 | 4", "2000 | 4"))
})

test_that("an empty table triggers only table- and column-scope rules", {
  empty <- dplyr::filter(data_fixture(), FALSE)

  expect_equal(nrow(whep::check_table_schema(empty, schema_fixture())), 0)

  schema <- schema_fixture()
  schema$allow_empty <- FALSE
  diagnostics <- whep::check_table_schema(empty, schema)

  expect_equal(diagnostics$rule, "empty_table")
  expect_true(is.na(diagnostics$column))
  expect_true(is.na(diagnostics$row))
})

test_that("a zero-column schema accepts any table", {
  schema <- list(columns = list())

  expect_equal(nrow(whep::check_table_schema(data_fixture(), schema)), 0)
})

test_that("undeclared columns are reported only when forbidden", {
  data <- dplyr::mutate(data_fixture(), note = "extra")

  expect_equal(nrow(whep::check_table_schema(data, schema_fixture())), 0)

  schema <- schema_fixture()
  schema$extra_columns <- "forbid"
  diagnostics <- whep::check_table_schema(data, schema)

  expect_equal(diagnostics$rule, "unexpected_column")
  expect_equal(diagnostics$column, "note")
})

test_that("strict column order is enforced only when requested", {
  data <- dplyr::relocate(data_fixture(), value)

  expect_equal(nrow(whep::check_table_schema(data, schema_fixture())), 0)

  schema <- schema_fixture()
  schema$column_order <- "strict"
  diagnostics <- whep::check_table_schema(data, schema)

  expect_equal(diagnostics$rule, "column_order")
  expect_match(diagnostics$detail, "found value, year")
})

test_that("severity comes from the column specification", {
  schema <- schema_fixture()
  schema$columns[[3]]$severity <- "warning"
  data <- dplyr::mutate(data_fixture(), source = c("guess", "LUH2"))

  diagnostics <- whep::check_table_schema(data, schema)

  expect_equal(diagnostics$severity, "warning")
  expect_warning(
    whep::assert_table_schema(data, schema),
    "not_allowed"
  )
})

test_that("diagnostics follow schema column order, not input order", {
  schema <- schema_fixture()
  data <- tibble::tribble(
    ~value, ~source,  ~area_code, ~year,
    -1,     "guess",  4L,         1900L
  )

  diagnostics <- whep::check_table_schema(data, schema)

  expect_equal(diagnostics$column, c("year", "source", "value"))
  expect_identical(
    diagnostics,
    whep::check_table_schema(data, schema)
  )
})

test_that("diagnostics within a column are ordered by row, then rule", {
  # The rules are evaluated missing-value first, so an unsorted result would
  # list row 3's missing value before row 1's bound violation. Single-row and
  # empty results skip the sort, which must not leak into this case.
  schema <- list(
    columns = list(
      list(
        name = "value",
        type = "double",
        allow_missing = FALSE,
        min = 0,
        max = 10
      )
    )
  )
  data <- tibble::tibble(value = c(-1, 5, NA, 20))

  diagnostics <- whep::check_table_schema(data, schema)

  expect_equal(diagnostics$row, c(1L, 3L, 4L))
  expect_equal(
    diagnostics$rule,
    c("below_min", "missing_value", "above_max")
  )
})

test_that("every documented rule is reachable", {
  documented <- c(
    "empty_table",
    "column_order",
    "missing_column",
    "unexpected_column",
    "type_mismatch",
    "missing_value",
    "below_min",
    "above_max",
    "not_allowed",
    "duplicate_value",
    "duplicate_key"
  )
  schema <- list(
    columns = list(
      list(name = "code", type = "integer", min = 0, max = 10),
      list(name = "label", type = "character", allowed = "ok", unique = TRUE),
      list(name = "flag", type = "logical", allow_missing = FALSE),
      list(name = "gone", type = "double")
    ),
    key = "code",
    extra_columns = "forbid",
    column_order = "strict",
    allow_empty = FALSE
  )
  populated <- tibble::tribble(
    ~label, ~code, ~flag,        ~extra,
    "bad",  -1L,   NA,           1,
    "bad",  -1L,   TRUE,         2,
    "bad",  99L,   FALSE,        3
  )
  wrong_type <- dplyr::mutate(populated, code = as.character(code))

  reachable <- c(
    whep::check_table_schema(populated, schema)$rule,
    whep::check_table_schema(wrong_type, schema)$rule,
    whep::check_table_schema(populated[0, ], schema)$rule
  )

  expect_setequal(unique(reachable), documented)
})

test_that("the schema survives a YAML round trip", {
  schema <- schema_fixture()
  data <- dplyr::mutate(data_fixture(), value = c(-1, 2))

  expect_identical(
    whep::check_table_schema(
      data,
      yaml::yaml.load(yaml::as.yaml(schema))
    ),
    whep::check_table_schema(data, schema)
  )
})

test_that("malformed input tables abort", {
  expect_error(
    whep::check_table_schema(1:3, schema_fixture()),
    class = "whep_error_schema_input"
  )
  duplicated_names <- data.frame(x = 1, x = 2, check.names = FALSE)
  expect_error(
    whep::check_table_schema(duplicated_names, list(columns = list())),
    class = "whep_error_schema_input"
  )
})

test_that("malformed schemas abort with an actionable error", {
  malformed <- list(
    not_a_list = "columns",
    missing_columns = list(key = "year"),
    named_columns = list(columns = list(year = list(type = "integer"))),
    unknown_field = list(columns = list(list(name = "a", kind = "integer"))),
    unknown_top_field = list(columns = list(), extra = TRUE),
    no_type = list(columns = list(list(name = "a"))),
    bad_type = list(columns = list(list(name = "a", type = "int"))),
    empty_name = list(columns = list(list(name = "", type = "integer"))),
    duplicate_name = list(
      columns = list(
        list(name = "a", type = "integer"),
        list(name = "a", type = "double")
      )
    ),
    bound_on_character = list(
      columns = list(list(name = "a", type = "character", min = 1))
    ),
    vocabulary_on_list = list(
      columns = list(list(name = "a", type = "list", allowed = 1))
    ),
    uncastable_bound = list(
      columns = list(list(name = "a", type = "integer", min = "low"))
    ),
    vector_bound = list(
      columns = list(list(name = "a", type = "integer", min = c(1L, 2L)))
    ),
    empty_vocabulary = list(
      columns = list(
        list(name = "a", type = "character", allowed = character())
      )
    ),
    bad_flag = list(
      columns = list(list(name = "a", type = "integer", required = "yes"))
    ),
    bad_severity = list(
      columns = list(list(name = "a", type = "integer", severity = "fatal"))
    ),
    undeclared_key = list(columns = list(), key = "year"),
    bad_key = list(columns = list(), key = 1),
    bad_choice = list(columns = list(), extra_columns = "maybe")
  )

  purrr::iwalk(malformed, function(schema, label) {
    expect_error(
      whep::check_table_schema(data_fixture(), schema),
      class = "whep_error_schema_spec",
      label = label
    )
  })
})

test_that("assert_table_schema aborts on error diagnostics", {
  data <- dplyr::mutate(data_fixture(), value = c(-1, 2))

  expect_error(
    whep::assert_table_schema(data, schema_fixture()),
    class = "whep_error_schema_violation"
  )
  expect_error(
    whep::assert_table_schema(data, schema_fixture(), arg = "production"),
    "production"
  )
  expect_silent(
    whep::assert_table_schema(data_fixture(), schema_fixture())
  )
})

test_that("the constructor preserves declared names, order and types", {
  prototype <- whep::empty_table_from_schema(schema_fixture())

  expect_s3_class(prototype, "tbl_df")
  expect_equal(nrow(prototype), 0)
  expect_named(prototype, c("year", "area_code", "source", "value"))
  expect_identical(
    purrr::map_chr(prototype, ~ class(.x)[[1]]),
    c(
      year = "integer",
      area_code = "integer",
      source = "character",
      value = "numeric"
    )
  )
})

test_that("the constructor covers every supported type exactly", {
  schema <- list(
    columns = list(
      list(name = "flag", type = "logical"),
      list(name = "year", type = "integer"),
      list(name = "value", type = "double"),
      list(name = "source", type = "character"),
      list(name = "built_at", type = "Date"),
      list(name = "inputs", type = "list"),
      list(name = "whatever", type = "any")
    )
  )
  prototype <- whep::empty_table_from_schema(schema)

  expect_equal(nrow(prototype), 0)
  expect_true(vctrs::vec_is(prototype$flag, logical()))
  expect_true(vctrs::vec_is(prototype$year, integer()))
  expect_true(vctrs::vec_is(prototype$value, double()))
  expect_true(vctrs::vec_is(prototype$source, character()))
  expect_true(vctrs::vec_is(prototype$built_at, as.Date(character())))
  expect_true(vctrs::vec_is(prototype$inputs, list()))
  expect_true(vctrs::vec_is(prototype$whatever, logical()))
  expect_identical(names(prototype), purrr::map_chr(schema$columns, "name"))
})

test_that("the constructed table passes its own schema validation", {
  schemas <- list(
    keyed = schema_fixture(),
    strict = list(
      columns = list(
        list(name = "built_at", type = "Date"),
        list(name = "inputs", type = "list")
      ),
      extra_columns = "forbid",
      column_order = "strict"
    ),
    optional_and_required = list(
      columns = list(
        list(name = "area_code", type = "integer", allow_missing = FALSE),
        list(name = "note", type = "character", required = FALSE),
        list(name = "value", type = "double", min = 0, unique = TRUE)
      ),
      key = "area_code"
    ),
    zero_column = list(columns = list())
  )

  purrr::iwalk(schemas, function(schema, label) {
    prototype <- whep::empty_table_from_schema(schema)
    expect_equal(
      nrow(whep::check_table_schema(prototype, schema)),
      0,
      label = label
    )
    expect_equal(nrow(prototype), 0, label = label)
  })
})

test_that("a zero-column schema yields a 0x0 tibble", {
  prototype <- whep::empty_table_from_schema(list(columns = list()))

  expect_s3_class(prototype, "tbl_df")
  expect_equal(dim(prototype), c(0L, 0L))
})

test_that("the constructor round-trips a serialized schema", {
  skip_if_not_installed("yaml")
  schema <- schema_fixture()

  expect_identical(
    whep::empty_table_from_schema(yaml::yaml.load(yaml::as.yaml(schema))),
    whep::empty_table_from_schema(schema)
  )
})

test_that("the constructor is a prototype ensure_columns() accepts", {
  prototype <- whep::empty_table_from_schema(schema_fixture())
  completed <- whep::ensure_columns(
    tibble::tibble(year = 2020L, value = 1.5),
    prototype
  )

  expect_named(completed, names(prototype))
  expect_identical(
    purrr::map_chr(completed, ~ class(.x)[[1]]),
    purrr::map_chr(prototype, ~ class(.x)[[1]])
  )
})

test_that("the constructor rejects malformed and unsupported schemas", {
  malformed <- list(
    not_a_list = "year",
    named_columns = list(columns = list(year = list(type = "integer"))),
    unsupported_type = list(columns = list(list(name = "x", type = "factor"))),
    missing_type = list(columns = list(list(name = "x"))),
    missing_name = list(columns = list(list(type = "integer"))),
    unknown_field = list(
      columns = list(list(name = "x", type = "integer", minimum = 0))
    ),
    bound_on_character = list(
      columns = list(list(name = "x", type = "character", min = 0))
    ),
    duplicate_column = list(
      columns = list(
        list(name = "x", type = "integer"),
        list(name = "x", type = "double")
      )
    ),
    undeclared_key = list(
      columns = list(list(name = "x", type = "integer")),
      key = "y"
    )
  )

  purrr::iwalk(malformed, function(schema, label) {
    expect_error(
      whep::empty_table_from_schema(schema),
      class = "whep_error_schema_spec",
      label = label
    )
  })
})

test_that("the constructor refuses a schema forbidding empty tables", {
  schema <- list(
    columns = list(list(name = "year", type = "integer")),
    allow_empty = FALSE
  )

  expect_error(
    whep::empty_table_from_schema(schema),
    class = "whep_error_schema_no_empty"
  )
  expect_error(
    whep::empty_table_from_schema(schema),
    class = "whep_error_table_schema"
  )
})

# whep#181: the seam schema judges presence and NA keys, never code types.

test_that("a seam schema accepts integer or double codes alike", {
  as_int <- tibble::tibble(area_code = 1L, value = 2)
  as_dbl <- tibble::tibble(area_code = 1, value = 2L)
  purrr::walk(list(as_int, as_dbl), function(data) {
    schema <- whep:::.seam_schema(data, c("area_code", "value"), "area_code")
    expect_equal(nrow(whep::check_table_schema(data, schema)), 0L)
  })
})

test_that("a seam schema flags a missing column and a NA key", {
  data <- tibble::tibble(area_code = c(1L, NA), value = c(NA, 2))
  schema <- whep:::.seam_schema(
    data,
    c("area_code", "value", "year"),
    "area_code"
  )
  rules <- whep::check_table_schema(data, schema) |>
    dplyr::select(column, rule, row)
  expected <- tibble::tribble(
    ~column,     ~rule,            ~row,
    "area_code", "missing_value",  2L,
    "year",      "missing_column", NA_integer_
  )
  expect_equal(rules, expected)
})

test_that("a seam schema skips the NA rule on an untyped key", {
  data <- tibble::tibble(area_code = factor(c("a", NA)))
  schema <- whep:::.seam_schema(data, "area_code", "area_code")
  expect_equal(schema$columns[[1]]$type, "any")
  expect_equal(nrow(whep::check_table_schema(data, schema)), 0L)
})

test_that("fast schema checks match edge cases and preserve restricted class", {
  schema <- list(
    columns = list(
      list(
        name = "id",
        type = "character",
        allow_missing = FALSE,
        unique = TRUE
      ),
      list(name = "d", type = "double", min = 0, max = 10),
      list(name = "dt", type = "Date", min = as.Date("2020-01-01")),
      list(name = "cat", type = "character", allowed = c("a", "b")),
      list(name = "code", type = "integer", allowed = c(1L, 2L))
    ),
    key = c("id", "code")
  )

  # All-NA bounded columns produce no spurious min/max warnings or violations.
  all_na <- tibble::tibble(
    id = c("x", "y"),
    d = c(NA_real_, NaN),
    dt = as.Date(c(NA, NA)),
    cat = c("a", NA_character_),
    code = c(1L, NA_integer_)
  )
  expect_no_warning(
    diags_clean <- whep::check_table_schema(all_na, schema)
  )
  expect_equal(nrow(diags_clean), 0L)
  expect_null(attr(diags_clean, ".internal.selfref"))

  # Multi-copy duplicates, Inf/-Inf, Date bounds, and allowed violations.
  dirty <- tibble::tibble(
    id = c("k1", "k1", "k1", "k2"),
    d = c(-Inf, 5, Inf, NaN),
    dt = as.Date(c("2019-12-31", "2020-01-01", NA, "2021-01-01")),
    cat = c("a", "bad", NA_character_, "b"),
    code = c(1L, 1L, 1L, 99L)
  )
  diags <- whep::check_table_schema(dirty, schema)
  expect_null(attr(diags, ".internal.selfref"))
  expect_equal(
    diags$row[diags$rule == "duplicate_value"],
    c(1L, 2L, 3L)
  )
  expect_equal(
    diags$row[diags$rule == "duplicate_key"],
    c(1L, 2L, 3L)
  )
  expect_equal(diags$row[diags$rule == "below_min"], c(1L, 1L))
  expect_equal(diags$row[diags$rule == "above_max"], 3L)
  expect_equal(diags$row[diags$rule == "not_allowed"], c(2L, 4L))

  # Factor/non-atomic key column falls back cleanly without error.
  fac_schema <- list(
    columns = list(list(name = "f", type = "any")),
    key = "f"
  )
  fac_tbl <- tibble::tibble(f = factor(c("a", "b", "a")))
  fac_diags <- whep::check_table_schema(fac_tbl, fac_schema)
  expect_equal(fac_diags$rule, c("duplicate_key", "duplicate_key"))
  expect_equal(fac_diags$row, c(1L, 3L))

  # assert_table_schema() preserves whep_restricted_tbl class untouched.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  r_tbl <- whep::whep_carry_access(all_na, tag)
  out <- whep::assert_table_schema(r_tbl, schema)
  expect_true(inherits(out, "whep_restricted_tbl"))
  expect_identical(out, r_tbl)
})

test_that("assert_table_schema warns then aborts on mixed severities and formats tallies and long values", {
  schema <- list(
    columns = list(
      list(
        name = "src",
        type = "character",
        allowed = "ok",
        severity = "warning"
      ),
      list(name = "val", type = "double", min = 0)
    ),
    allow_empty = FALSE
  )
  long_bad <- paste(rep("x", 60L), collapse = "")
  data <- tibble::tibble(
    src = c(long_bad, "ok", "ok", "ok", "ok"),
    val = c(-1, -2, -3, -4, -5)
  )

  # Long value is truncated cleanly to 40 characters in diagnostics.
  diags <- whep::check_table_schema(data, schema)
  expect_lte(nchar(diags$value[diags$column == "src"]), 40L)

  # Mixed warning + error emits the warning and then aborts with exact tally.
  expect_warning(
    expect_error(
      whep::assert_table_schema(data, schema, arg = "tbl_mix"),
      class = "whep_error_schema_violation",
      regexp = "below_min x5"
    ),
    "not_allowed x1"
  )

  # Table-scope violation formats column as <table> without row suffix.
  empty_err <- tryCatch(
    whep::assert_table_schema(data[0L, ], schema, arg = "tbl_empty"),
    error = identity
  )
  expect_s3_class(empty_err, "whep_error_schema_violation")
  expect_match(conditionMessage(empty_err), "<table>: empty_table")
})

test_that("type-specific rules cover Date, logical, double, integer, list, any, optional strict order, and keys", {
  # Date: below_min, above_max, allowed (with NA allowed), unique, type_mismatch.
  date_schema <- list(
    columns = list(
      list(
        name = "d",
        type = "Date",
        min = as.Date("2020-01-01"),
        max = as.Date("2020-12-31"),
        allowed = as.Date(c("2020-01-01", "2020-06-01")),
        unique = TRUE
      )
    )
  )
  date_tbl <- tibble::tibble(
    d = as.Date(c(
      "2019-12-31",
      "2020-01-01",
      "2020-01-01",
      "2021-01-01",
      NA,
      NA
    ))
  )
  d_diags <- whep::check_table_schema(date_tbl, date_schema)
  expect_equal(d_diags$row[d_diags$rule == "below_min"], 1L)
  expect_equal(d_diags$row[d_diags$rule == "above_max"], 4L)
  expect_equal(d_diags$row[d_diags$rule == "not_allowed"], c(1L, 4L))
  expect_equal(
    d_diags$row[d_diags$rule == "duplicate_value"],
    c(2L, 3L, 5L, 6L)
  )
  expect_equal(
    whep::check_table_schema(
      tibble::tibble(d = "2020-01-01"),
      date_schema
    )$rule,
    "type_mismatch"
  )

  # logical: allowed, unique, allow_missing, type_mismatch.
  lgl_schema <- list(
    columns = list(
      list(
        name = "ok",
        type = "logical",
        allowed = TRUE,
        unique = TRUE,
        allow_missing = FALSE
      )
    )
  )
  lgl_diags <- whep::check_table_schema(
    tibble::tibble(ok = c(TRUE, FALSE, NA, TRUE)),
    lgl_schema
  )
  expect_equal(lgl_diags$row[lgl_diags$rule == "not_allowed"], 2L)
  expect_equal(lgl_diags$row[lgl_diags$rule == "missing_value"], 3L)
  expect_equal(lgl_diags$row[lgl_diags$rule == "duplicate_value"], c(1L, 4L))
  expect_equal(
    whep::check_table_schema(tibble::tibble(ok = 1L), lgl_schema)$rule,
    "type_mismatch"
  )

  # double: unique (vctrs branch), allowed with NaN/NA, allow_missing catches NaN,
  # inclusive bounds, and min = -Inf / max = Inf with all-NA.
  dbl_schema <- list(
    columns = list(
      list(
        name = "x",
        type = "double",
        min = 0,
        max = 10,
        allowed = c(0, 5, 10),
        unique = TRUE,
        allow_missing = FALSE
      )
    )
  )
  expect_equal(
    nrow(whep::check_table_schema(tibble::tibble(x = c(0, 10)), dbl_schema)),
    0L
  )
  dbl_diags <- whep::check_table_schema(
    tibble::tibble(x = c(5, 5, NaN, 3)),
    dbl_schema
  )
  expect_equal(dbl_diags$row[dbl_diags$rule == "duplicate_value"], c(1L, 2L))
  expect_equal(dbl_diags$row[dbl_diags$rule == "missing_value"], 3L)
  expect_equal(dbl_diags$row[dbl_diags$rule == "not_allowed"], 4L)

  inf_schema <- list(
    columns = list(list(name = "x", type = "double", min = -Inf, max = Inf))
  )
  expect_no_warning(
    inf_diags <- whep::check_table_schema(
      tibble::tibble(x = c(NA_real_, NaN)),
      inf_schema
    )
  )
  expect_equal(nrow(inf_diags), 0L)

  # integer single-row unique skips duplicate scan; duplicate NAs are flagged.
  int_u_sch <- list(
    columns = list(list(name = "id", type = "integer", unique = TRUE))
  )
  expect_equal(
    nrow(whep::check_table_schema(tibble::tibble(id = 1L), int_u_sch)),
    0L
  )
  expect_equal(
    whep::check_table_schema(
      tibble::tibble(id = c(NA_integer_, NA_integer_)),
      int_u_sch
    )$rule,
    c("duplicate_value", "duplicate_value")
  )

  # list and any columns.
  la_schema <- list(
    columns = list(
      list(name = "items", type = "list"),
      list(name = "free", type = "any")
    )
  )
  expect_equal(
    nrow(whep::check_table_schema(
      tibble::tibble(items = list(1:2, "a"), free = factor(c("x", "y"))),
      la_schema
    )),
    0L
  )
  expect_equal(
    whep::check_table_schema(
      tibble::tibble(items = 1:2, free = list(1, 2)),
      la_schema
    )$rule,
    "type_mismatch"
  )

  # Strict column order with absent optional column; missing key column;
  # zero-length key; single-column key label; contradictory min > max ordering.
  opt_order <- list(
    columns = list(
      list(name = "a", type = "integer"),
      list(name = "b", type = "integer", required = FALSE),
      list(name = "c", type = "integer")
    ),
    column_order = "strict",
    key = c("a", "b")
  )
  expect_equal(
    nrow(whep::check_table_schema(
      tibble::tibble(a = c(1L, 1L), c = c(2L, 3L)),
      opt_order
    )),
    0L
  )
  expect_equal(
    whep::check_table_schema(
      tibble::tibble(c = 2L, a = 1L),
      opt_order
    )$rule,
    "column_order"
  )

  zero_key_sch <- list(
    columns = list(list(name = "a", type = "integer")),
    key = character(0L)
  )
  expect_equal(
    nrow(whep::check_table_schema(tibble::tibble(a = c(1L, 1L)), zero_key_sch)),
    0L
  )

  one_key_sch <- list(
    columns = list(list(name = "a", type = "integer")),
    key = "a"
  )
  one_k_diags <- whep::check_table_schema(
    tibble::tibble(a = c(7L, 7L)),
    one_key_sch
  )
  expect_identical(one_k_diags$value, c("7", "7"))

  inv_bounds <- list(
    columns = list(list(name = "x", type = "double", min = 10, max = 5))
  )
  inv_diags <- whep::check_table_schema(tibble::tibble(x = 7), inv_bounds)
  expect_identical(inv_diags$rule, c("above_max", "below_min"))
})

test_that("additional malformed schema specs abort with whep_error_schema_spec", {
  malformed <- list(
    df_as_schema = tibble::tibble(columns = 1L),
    unnamed_top = list(list(), columns = list()),
    unnamed_col_field = list(
      columns = list(list("a", name = "a", type = "integer"))
    ),
    non_list_col = list(columns = list("a")),
    na_name = list(
      columns = list(list(name = NA_character_, type = "integer"))
    ),
    num_name = list(columns = list(list(name = 1, type = "integer"))),
    no_missing_on_list = list(
      columns = list(list(name = "x", type = "list", allow_missing = FALSE))
    ),
    no_missing_on_any = list(
      columns = list(list(name = "x", type = "any", allow_missing = FALSE))
    ),
    unique_on_list = list(
      columns = list(list(name = "x", type = "list", unique = TRUE))
    ),
    unique_on_any = list(
      columns = list(list(name = "x", type = "any", unique = TRUE))
    ),
    min_on_logical = list(
      columns = list(list(name = "x", type = "logical", min = FALSE))
    ),
    uncastable_allowed = list(
      columns = list(list(name = "x", type = "integer", allowed = "bad"))
    ),
    na_in_key = list(
      columns = list(list(name = "a", type = "integer")),
      key = c("a", NA_character_)
    ),
    bad_col_order = list(columns = list(), column_order = "loose"),
    bad_allow_empty = list(columns = list(), allow_empty = NA)
  )

  purrr::iwalk(malformed, function(schema, label) {
    expect_error(
      whep::check_table_schema(data_fixture(), schema),
      class = "whep_error_schema_spec",
      label = label
    )
  })
})

test_that("data.table immutability, .seam_schema() types, and empty_table_from_schema() round-trip hold", {
  # data.table input is never mutated by check_table_schema or assert_table_schema.
  dt_clean <- data.table::data.table(
    year = c(2000L, 2001L),
    area_code = c(4L, 4L),
    source = c("FAOSTAT_prod", "LUH2"),
    value = c(1, 2)
  )
  snap_clean <- serialize(dt_clean, NULL)
  d_clean <- whep::check_table_schema(dt_clean, schema_fixture())
  ret_dt <- whep::assert_table_schema(dt_clean, schema_fixture())
  expect_identical(serialize(dt_clean, NULL), snap_clean)
  expect_equal(nrow(d_clean), 0L)
  expect_true(data.table::is.data.table(ret_dt))
  expect_identical(ret_dt, dt_clean)

  dt_dirty <- data.table::data.table(
    year = c(2000L, 2000L),
    area_code = c(4L, 4L),
    source = c("FAOSTAT_prod", "LUH2"),
    value = c(-1, 2)
  )
  snap_dirty <- serialize(dt_dirty, NULL)
  d_dirty <- whep::check_table_schema(dt_dirty, schema_fixture())
  expect_identical(serialize(dt_dirty, NULL), snap_dirty)
  expect_null(attr(d_dirty, ".internal.selfref", exact = TRUE))
  expect_equal(
    d_dirty$rule,
    c("below_min", "duplicate_key", "duplicate_key")
  )

  # .seam_schema() handles Date, atomic, list, and absent columns.
  seam_df <- tibble::tibble(
    d = as.Date(c("2020-01-01", NA)),
    s = c("ok", NA_character_),
    l = c(TRUE, FALSE),
    lst = list(1L, NULL)
  )
  seam_sch <- whep:::.seam_schema(
    seam_df,
    required = c("d", "s", "l", "lst", "gone"),
    complete = c("d", "s", "l", "lst", "gone")
  )
  expect_identical(
    purrr::map_chr(seam_sch$columns, "type"),
    c("Date", "character", "logical", "any", "any")
  )
  seam_diags <- whep::check_table_schema(seam_df, seam_sch)
  expect_equal(seam_diags$column, c("d", "s", "gone"))
  expect_equal(
    seam_diags$rule,
    c("missing_value", "missing_value", "missing_column")
  )

  # End-to-end invariant: empty_table_from_schema -> ensure_columns ->
  # assert_table_schema across all 7 types with strict order & no extras.
  full_schema <- list(
    columns = list(
      list(name = "flag", type = "logical"),
      list(name = "year", type = "integer", min = 1900L),
      list(name = "value", type = "double", min = 0),
      list(name = "label", type = "character"),
      list(name = "built_at", type = "Date"),
      list(name = "meta", type = "list"),
      list(name = "flex", type = "any")
    ),
    extra_columns = "forbid",
    column_order = "strict"
  )
  proto <- whep::empty_table_from_schema(full_schema)
  filled <- whep::ensure_columns(
    tibble::tibble(year = 2020L, value = 42.5),
    proto
  )
  expect_silent(whep::assert_table_schema(filled, full_schema))
})

test_that("NA, NaN, and non-finite Date min/max bounds abort with whep_error_schema_spec", {
  bad_bounds <- list(
    dbl_min_na = list(
      columns = list(list(name = "x", type = "double", min = NA))
    ),
    dbl_max_na = list(
      columns = list(list(name = "x", type = "double", max = NA_real_))
    ),
    dbl_min_nan = list(
      columns = list(list(name = "x", type = "double", min = NaN))
    ),
    dbl_max_nan = list(
      columns = list(list(name = "x", type = "double", max = NaN))
    ),
    int_min_na = list(
      columns = list(list(name = "x", type = "integer", min = NA_integer_))
    ),
    int_max_na = list(
      columns = list(list(name = "x", type = "integer", max = NA))
    ),
    date_min_na = list(
      columns = list(list(name = "x", type = "Date", min = as.Date(NA)))
    ),
    date_max_na = list(
      columns = list(list(name = "x", type = "Date", max = NA))
    ),
    date_min_inf = list(
      columns = list(list(
        name = "x",
        type = "Date",
        min = as.Date(Inf, origin = "1970-01-01")
      ))
    )
  )
  tbl <- tibble::tibble(x = 1)
  purrr::iwalk(bad_bounds, function(sch, lbl) {
    expect_error(
      whep::check_table_schema(tbl, sch),
      class = "whep_error_schema_spec",
      label = lbl
    )
    expect_error(
      whep::empty_table_from_schema(sch),
      class = "whep_error_schema_spec",
      label = paste0(lbl, "_empty")
    )
  })
})

test_that("Date bounds and allowed values round-trip through YAML and JSON and reject bad Date specs", {
  date_schema <- list(
    columns = list(
      list(
        name = "d",
        type = "Date",
        min = as.Date("2020-01-01"),
        max = as.Date("2020-12-31"),
        allowed = as.Date(c("2020-01-01", "2020-06-01"))
      ),
      list(
        name = "hist",
        type = "Date",
        min = as.Date("1960-01-01")
      )
    )
  )
  date_data <- tibble::tibble(
    d = as.Date(c("2019-12-31", "2020-01-01", "2020-03-15", "2021-01-01", NA)),
    hist = as.Date(c(
      "1959-12-31",
      "1960-01-01",
      "2000-01-01",
      NA,
      "1970-01-01"
    ))
  )
  expected_diags <- whep::check_table_schema(date_data, date_schema)

  yaml_rt <- yaml::yaml.load(yaml::as.yaml(date_schema))
  expect_identical(
    whep::check_table_schema(date_data, yaml_rt),
    expected_diags
  )
  expect_identical(
    whep::empty_table_from_schema(yaml_rt),
    whep::empty_table_from_schema(date_schema)
  )

  json_rt <- jsonlite::fromJSON(
    jsonlite::toJSON(date_schema, auto_unbox = TRUE),
    simplifyDataFrame = FALSE
  )
  expect_identical(
    whep::check_table_schema(date_data, json_rt),
    expected_diags
  )

  # Hand-written YAML with ISO date strings works identically.
  hand_yaml <- yaml::yaml.load(paste(
    "columns:",
    "- name: d",
    "  type: Date",
    "  min: 2020-01-01",
    "  max: 2020-12-31",
    "  allowed:",
    "  - 2020-01-01",
    "  - 2020-06-01",
    "- name: hist",
    "  type: Date",
    "  min: 1960-01-01",
    sep = "\n"
  ))
  expect_identical(
    whep::check_table_schema(date_data, hand_yaml),
    expected_diags
  )

  # Malformed serialized Date values still abort with whep_error_schema_spec.
  bad_dates <- list(
    bad_str = list(
      columns = list(list(name = "d", type = "Date", min = "not-a-date"))
    ),
    bad_cal = list(
      columns = list(list(name = "d", type = "Date", min = "2020-02-30"))
    ),
    trailing_str = list(
      columns = list(list(name = "d", type = "Date", min = "2020-01-01 extra"))
    ),
    frac_day = list(
      columns = list(list(name = "d", type = "Date", min = 18262.5))
    ),
    inf_day = list(
      columns = list(list(name = "d", type = "Date", min = Inf))
    ),
    nan_day = list(
      columns = list(list(name = "d", type = "Date", min = NaN))
    ),
    lgl_day = list(
      columns = list(list(name = "d", type = "Date", min = TRUE))
    ),
    bad_allowed = list(
      columns = list(list(
        name = "d",
        type = "Date",
        allowed = c("2020-01-01", "2020-99-99")
      ))
    )
  )
  purrr::iwalk(bad_dates, function(sch, lbl) {
    expect_error(
      whep::check_table_schema(date_data, sch),
      class = "whep_error_schema_spec",
      label = lbl
    )
  })
})
