stamp <- function() {
  as.POSIXct("2026-01-01 12:00:00", tz = "UTC")
}

evidence_rows <- function() {
  tibble::tribble(
    ~area_code, ~year, ~fao_flag,
    724L,       2020L, "A",
    724L,       2021L, "E",
    76L,        2020L, NA_character_
  )
}

sample_evidence <- function(source_id = "FAOSTAT_prod", ...) {
  whep::row_evidence(
    evidence_rows(),
    source_id = source_id,
    key = c("area_code", "year"),
    fields = "fao_flag",
    recorded_at = stamp(),
    ...
  )
}

test_that("the producer emits the documented format", {
  evidence <- sample_evidence(source_version = "2024-03-14")

  expect_s3_class(evidence, "tbl_df")
  expect_named(
    evidence,
    c(
      "row_key",
      "key_columns",
      "source_id",
      "source_version",
      "recorded_at",
      "field",
      "value"
    )
  )
  expect_true(all(purrr::map_lgl(evidence, is.character)))
  expect_equal(nrow(evidence), 3)
  expect_equal(unique(evidence$key_columns), "area_code,year")
  expect_equal(unique(evidence$source_id), "FAOSTAT_prod")
  expect_equal(unique(evidence$source_version), "2024-03-14")
  expect_equal(unique(evidence$recorded_at), "2026-01-01T12:00:00Z")
  expect_equal(unique(evidence$field), "fao_flag")
  expect_setequal(evidence$value, c("A", "E", NA))
})

test_that("the producer's own schema accepts its output", {
  expect_silent(
    whep::assert_table_schema(sample_evidence(), whep::row_evidence_schema())
  )
  expect_equal(
    nrow(whep::check_table_schema(
      sample_evidence(),
      whep::row_evidence_schema()
    )),
    0
  )
})

test_that("the schema is serializable data", {
  schema <- whep::row_evidence_schema()

  expect_identical(yaml::yaml.load(yaml::as.yaml(schema)), schema)
})

test_that("row keys are injective across key columns", {
  # Plain concatenation would map both rows to "abc"; the separator is
  # what keeps a two-column key injective.
  ambiguous <- tibble::tibble(
    left = c("a", "ab"),
    right = c("bc", "c"),
    flag = "x"
  )
  evidence <- whep::row_evidence(
    ambiguous,
    source_id = "S",
    key = c("left", "right"),
    fields = "flag",
    recorded_at = stamp()
  )

  expect_equal(dplyr::n_distinct(evidence$row_key), 2)
})

test_that("a key value holding the separator aborts", {
  colliding <- tibble::tibble(
    left = c("a\u001fbc", "x"),
    right = c("d", "y"),
    flag = "x"
  )
  expect_error(
    whep::row_evidence(
      colliding,
      source_id = "S",
      key = c("left", "right"),
      fields = "flag",
      recorded_at = stamp()
    ),
    class = "whep_error_evidence_key"
  )
})

test_that("output is deterministic and independent of row order", {
  shuffled <- evidence_rows()[c(3, 1, 2), ]
  straight <- sample_evidence()
  reordered <- whep::row_evidence(
    shuffled,
    source_id = "FAOSTAT_prod",
    key = c("area_code", "year"),
    fields = "fao_flag",
    recorded_at = stamp()
  )

  expect_identical(reordered, straight)
  expect_identical(sample_evidence(), straight)
})

test_that("fields may be given as columns or as values", {
  from_columns <- sample_evidence()
  from_values <- whep::row_evidence(
    evidence_rows(),
    source_id = "FAOSTAT_prod",
    key = c("area_code", "year"),
    fields = list(fao_flag = evidence_rows()$fao_flag),
    recorded_at = stamp()
  )

  expect_identical(from_values, from_columns)
})

test_that("a scalar field is recycled and typed values are formatted", {
  evidence <- whep::row_evidence(
    evidence_rows(),
    source_id = "S",
    key = c("area_code", "year"),
    fields = list(
      method_land = "reported",
      revised = c(TRUE, FALSE, TRUE),
      share = c(0.5, 1, 2)
    ),
    recorded_at = stamp()
  )

  expect_equal(nrow(evidence), 9)
  expect_equal(
    unique(evidence$value[evidence$field == "method_land"]),
    "reported"
  )
  expect_setequal(
    evidence$value[evidence$field == "revised"],
    c("TRUE", "FALSE")
  )
  expect_setequal(
    evidence$value[evidence$field == "share"],
    c("0.5", "1", "2")
  )
})

test_that("a zero-row table yields a zero-row evidence table", {
  evidence <- whep::row_evidence(
    evidence_rows()[0, ],
    source_id = "S",
    key = c("area_code", "year"),
    fields = "fao_flag",
    recorded_at = stamp()
  )

  expect_equal(nrow(evidence), 0)
  expect_silent(
    whep::assert_table_schema(evidence, whep::row_evidence_schema())
  )
})

test_that("the evidence table round-trips through Parquet and CSV", {
  evidence <- sample_evidence(source_version = "v1")

  parquet_path <- withr::local_tempfile(fileext = ".parquet")
  whep::write_table_checked(evidence, parquet_path)
  expect_identical(
    tibble::as_tibble(nanoparquet::read_parquet(parquet_path)),
    evidence
  )

  csv_path <- withr::local_tempfile(fileext = ".csv")
  whep::write_table_checked(evidence, csv_path)
  back <- readr::read_csv(
    csv_path,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  expect_identical(back, evidence)
})

test_that("malformed input aborts rather than producing evidence", {
  rows <- evidence_rows()
  expect_error(
    whep::row_evidence(
      "not a table",
      "S",
      "area_code",
      "fao_flag",
      recorded_at = stamp()
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(rows, "", c("area_code", "year"), "fao_flag"),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      "fao_flag",
      recorded_at = "2026-01-01"
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(rows, "S", "no_such_column", "fao_flag"),
    class = "whep_error_evidence_key"
  )
  expect_error(
    whep::row_evidence(rows, "S", "area_code", "fao_flag"),
    class = "whep_error_evidence_key"
  )
  expect_error(
    whep::row_evidence(rows, "S", "fao_flag", "area_code"),
    class = "whep_error_evidence_key"
  )
  expect_error(
    whep::row_evidence(rows, "S", c("area_code", "year"), character()),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(rows, "S", c("area_code", "year"), "nope"),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(rows, "S", c("area_code", "year"), list("unnamed")),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      list(flag = c("a", "b"))
    ),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      list(flag = list(1, 2, 3))
    ),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(rows, "S", c("area_code", "year"), 42),
    class = "whep_error_evidence_field"
  )
})

test_that("combining is order-independent and collapses duplicates", {
  first <- sample_evidence("A")
  second <- sample_evidence("B")

  combined <- whep::combine_row_evidence(first, second)
  expect_identical(whep::combine_row_evidence(second, first), combined)
  expect_equal(nrow(combined), 6)

  # An identical claim recorded twice is one claim.
  expect_identical(whep::combine_row_evidence(first, first), first)
  expect_identical(whep::combine_row_evidence(list(first, second)), combined)
})

test_that("combining keeps both claims instead of overwriting", {
  rows <- evidence_rows()[1, ]
  key <- c("area_code", "year")
  faostat <- whep::row_evidence(
    rows,
    "FAOSTAT_prod",
    key,
    list(method_land = "reported"),
    recorded_at = stamp()
  )
  luh2 <- whep::row_evidence(
    rows,
    "LUH2",
    key,
    list(method_land = "back-cast"),
    recorded_at = stamp()
  )
  combined <- whep::combine_row_evidence(faostat, luh2)

  expect_equal(nrow(combined), 2)
  expect_setequal(combined$value, c("reported", "back-cast"))
  # Source identity is preserved, not merged away.
  expect_setequal(combined$source_id, c("FAOSTAT_prod", "LUH2"))

  conflicts <- whep::evidence_conflicts(combined)
  expect_equal(nrow(conflicts), 1)
  expect_equal(conflicts$field, "method_land")
  expect_equal(conflicts$n_values, 2)
  expect_equal(conflicts$values, "back-cast | reported")
  expect_equal(conflicts$source_ids, "FAOSTAT_prod, LUH2")
})

test_that("agreement and repetition are not conflicts", {
  agreeing <- whep::combine_row_evidence(
    sample_evidence("A"),
    sample_evidence("B")
  )

  expect_equal(nrow(whep::evidence_conflicts(agreeing)), 0)
  expect_named(
    whep::evidence_conflicts(agreeing),
    c("row_key", "field", "n_values", "values", "source_ids")
  )
})

test_that("a missing value is a claim of its own", {
  rows <- evidence_rows()[1, ]
  key <- c("area_code", "year")
  known <- whep::row_evidence(
    rows,
    "A",
    key,
    list(flag = "E"),
    recorded_at = stamp()
  )
  unknown <- whep::row_evidence(
    rows,
    "B",
    key,
    list(flag = NA_character_),
    recorded_at = stamp()
  )
  conflicts <- whep::evidence_conflicts(
    whep::combine_row_evidence(known, unknown)
  )

  expect_equal(nrow(conflicts), 1)
  expect_equal(conflicts$n_values, 2)
  expect_equal(conflicts$values, "E | NA")
})

test_that("evidence keyed differently cannot be combined", {
  rows <- evidence_rows()
  by_pair <- sample_evidence()
  by_year <- whep::row_evidence(
    dplyr::distinct(rows, year),
    "S",
    "year",
    list(flag = "x"),
    recorded_at = stamp()
  )

  expect_error(
    whep::combine_row_evidence(by_pair, by_year),
    class = "whep_error_evidence_key"
  )
  expect_error(
    whep::combine_row_evidence(),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::combine_row_evidence(42),
    class = "whep_error_evidence_input"
  )
})

test_that("combining rejects a table that is not evidence", {
  expect_error(
    whep::combine_row_evidence(tibble::tibble(row_key = 1)),
    class = "whep_error_schema_violation"
  )
  expect_error(
    whep::evidence_conflicts(dplyr::mutate(sample_evidence(), extra = 1)),
    class = "whep_error_schema_violation"
  )
})

test_that("evidence survives a join and a filter unchanged", {
  evidence <- sample_evidence()
  values <- tibble::tibble(
    area_code = c(724L, 724L, 76L),
    year = c(2020L, 2021L, 2020L),
    value = c(1, 2, 3)
  )
  names <- tibble::tibble(area_code = c(724L, 76L), area = c("Spain", "Chile"))
  joined <- dplyr::left_join(values, names, by = "area_code")

  expect_identical(whep::evidence_for(joined, evidence), evidence)
  expect_identical(
    whep::evidence_for(dplyr::filter(joined, area_code == 76L), evidence),
    dplyr::filter(evidence, source_id == "FAOSTAT_prod" & is.na(value))
  )
})

test_that("a fan-out join does not duplicate or re-attribute evidence", {
  evidence <- sample_evidence()
  fanned <- tibble::tibble(
    area_code = c(724L, 724L, 724L),
    year = c(2020L, 2020L, 2021L),
    item = c("a", "b", "a")
  )
  carried <- whep::evidence_for(fanned, evidence)

  expect_equal(nrow(carried), 2)
  expect_setequal(carried$value, c("A", "E"))
})

test_that("rows without evidence warn instead of passing silently", {
  evidence <- sample_evidence()
  extended <- dplyr::bind_rows(
    evidence_rows(),
    tibble::tibble(area_code = 231L, year = 2020L)
  )

  expect_warning(
    carried <- whep::evidence_for(extended, evidence),
    class = "whep_warn_evidence_gap"
  )
  expect_identical(carried, evidence)
})

test_that("an aggregation that drops the key aborts", {
  evidence <- sample_evidence()
  aggregated <- dplyr::distinct(evidence_rows(), area_code)

  expect_error(
    whep::evidence_for(aggregated, evidence),
    class = "whep_error_evidence_key"
  )
  expect_error(
    whep::evidence_for("not a table", evidence),
    class = "whep_error_evidence_input"
  )
})

test_that("empty evidence is carried without complaint", {
  empty <- whep::row_evidence(
    evidence_rows()[0, ],
    "S",
    c("area_code", "year"),
    "fao_flag",
    recorded_at = stamp()
  )

  expect_identical(whep::evidence_for(evidence_rows(), empty), empty)
})

test_that("row evidence composes with the dataset-level provenance", {
  provenance <- whep::record_provenance(
    aliases = "bilateral_trade",
    recorded_at = stamp()
  )
  evidence <- whep::row_evidence(
    evidence_rows(),
    source_id = provenance$input_alias[[1]],
    key = c("area_code", "year"),
    fields = "fao_flag",
    source_version = provenance$input_version[[1]],
    recorded_at = stamp()
  )
  carried <- whep::attach_provenance(evidence, provenance)

  expect_equal(unique(evidence$source_id), "bilateral_trade")
  expect_equal(
    unique(evidence$source_version),
    provenance$input_version[[1]]
  )
  expect_identical(whep::get_provenance(carried), provenance)
  # The scope record composes the same way.
  scope <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")
  expect_identical(
    whep::get_scope(whep::attach_scope(evidence, scope)),
    scope
  )
})

test_that("row evidence operates natively on pure (polity_code, year) keys", {
  polity_rows <- tibble::tribble(
    ~polity_code,    ~year, ~fao_flag,
    "ESP-1800-2025", 2020L, "A",
    "ESP-1800-2025", 2021L, "E",
    "BRA-1909-2025", 2020L, NA_character_
  )
  ev_a <- whep::row_evidence(
    polity_rows,
    source_id = "FAOSTAT_prod",
    key = c("polity_code", "year"),
    fields = "fao_flag",
    recorded_at = stamp()
  )
  ev_b <- whep::row_evidence(
    polity_rows[1, ],
    source_id = "LUH2",
    key = c("polity_code", "year"),
    fields = list(fao_flag = "I"),
    recorded_at = stamp()
  )

  expect_silent(whep::assert_table_schema(ev_a, whep::row_evidence_schema()))
  expect_equal(unique(ev_a$key_columns), "polity_code,year")
  expect_equal(nrow(ev_a), 3L)

  combined <- whep::combine_row_evidence(ev_a, ev_b)
  conflicts <- whep::evidence_conflicts(combined)
  expect_equal(nrow(conflicts), 1L)
  expect_equal(conflicts$values, "A | I")

  esp_only <- whep::evidence_for(
    dplyr::filter(polity_rows, polity_code == "ESP-1800-2025"),
    ev_a
  )
  expect_equal(nrow(esp_only), 2L)
  expect_setequal(esp_only$value, c("A", "E"))

  extended <- dplyr::bind_rows(
    polity_rows,
    tibble::tibble(polity_code = "ETH-1993-2025", year = 2020L)
  )
  expect_warning(
    carried <- whep::evidence_for(extended, ev_a),
    class = "whep_warn_evidence_gap"
  )
  expect_identical(carried, ev_a)

  # Mixing polity_code and legacy area_code key spaces aborts cleanly.
  expect_error(
    whep::combine_row_evidence(ev_a, sample_evidence()),
    class = "whep_error_evidence_key"
  )
})

test_that("fast row_evidence handles NA vs literal 'NA' conflicts and preserves restricted provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  rows <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "BRA-1909-2025"),
    year = c(2020L, 2020L),
    flag = c(NA_character_, "A"),
    method = c("m1", "m2")
  )
  r_rows <- whep::whep_carry_access(rows, tag)

  ev_a <- whep::row_evidence(
    r_rows,
    source_id = "S1",
    key = c("polity_code", "year"),
    fields = c("flag", "method"),
    recorded_at = stamp()
  )
  ev_b <- whep::row_evidence(
    dplyr::mutate(rows, flag = c("NA", "A")),
    source_id = "S2",
    key = c("polity_code", "year"),
    fields = c("flag", "method"),
    recorded_at = stamp()
  )

  expect_true(inherits(ev_a, "whep_restricted_tbl"))
  expect_null(attr(ev_a, ".internal.selfref"))

  comb <- whep::combine_row_evidence(ev_a, ev_b)
  expect_true(inherits(comb, "whep_restricted_tbl"))
  expect_null(attr(comb, ".internal.selfref"))

  # NA_character_ vs literal "NA" is a 2-value conflict whose formatted display collapses to "NA".
  conf <- whep::evidence_conflicts(comb)
  expect_true(inherits(conf, "whep_restricted_tbl"))
  expect_null(attr(conf, ".internal.selfref"))
  expect_equal(nrow(conf), 1L)
  expect_identical(conf$n_values, 2L)
  expect_identical(conf$values, "NA")
  expect_identical(conf$source_ids, "S1, S2")

  carried <- whep::evidence_for(rows[1L, ], comb)
  expect_true(inherits(carried, "whep_restricted_tbl"))
  expect_null(attr(carried, ".internal.selfref"))
})

test_that("row_evidence handles single keys, typed keys, POSIXt fields, and source_version coercion", {
  # Single-column key takes the separator-free fast path.
  single_tbl <- tibble::tribble(
    ~polity_code,    ~flag,
    "ESP-1800-2025", "A",
    "BRA-1909-2025", "E"
  )
  ev_single <- whep::row_evidence(
    single_tbl,
    source_id = "S1",
    key = "polity_code",
    fields = "flag",
    source_version = NA,
    recorded_at = as.POSIXct("2026-01-01 07:00:00", tz = "America/New_York")
  )
  expect_silent(
    whep::assert_table_schema(ev_single, whep::row_evidence_schema())
  )
  expect_identical(ev_single$row_key, c("BRA-1909-2025", "ESP-1800-2025"))
  expect_identical(unique(ev_single$key_columns), "polity_code")
  expect_identical(unique(ev_single$source_version), NA_character_)
  expect_identical(unique(ev_single$recorded_at), "2026-01-01T12:00:00Z")

  # POSIXlt recorded_at in UTC formats cleanly to ISO-8601.
  ev_lt <- whep::row_evidence(
    single_tbl,
    source_id = "S1",
    key = "polity_code",
    fields = "flag",
    recorded_at = as.POSIXlt("2026-01-01 12:00:00", tz = "UTC")
  )
  expect_identical(unique(ev_lt$recorded_at), "2026-01-01T12:00:00Z")

  # Typed key columns (Date, POSIXct, factor, logical) and POSIXt field w/ NA.
  t1 <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  t2 <- as.POSIXct("2026-01-02 00:00:00", tz = "UTC")
  typed <- tibble::tibble(
    d = as.Date(c("2020-01-01", "2020-01-02")),
    ts = c(t1, t2),
    grp = factor(c("b", "a")),
    ok = c(TRUE, FALSE),
    obs_ts = c(t1, as.POSIXct(NA, tz = "UTC"))
  )
  ev_typed <- whep::row_evidence(
    typed,
    source_id = "S_typed",
    key = c("d", "ts", "grp", "ok"),
    fields = "obs_ts",
    recorded_at = stamp()
  )
  expect_silent(
    whep::assert_table_schema(ev_typed, whep::row_evidence_schema())
  )
  expect_identical(ev_typed$value, c("2026-01-01T00:00:00Z", NA_character_))
  expect_identical(whep::evidence_for(typed, ev_typed), ev_typed)

  # Factor key holding the unit separator aborts; list key aborts.
  bad_fac <- tibble::tibble(k = factor("a\u001fb"), flag = "x")
  expect_error(
    whep::row_evidence(bad_fac, "S", "k", "flag", recorded_at = stamp()),
    class = "whep_error_evidence_key"
  )
  bad_list_key <- tibble::tibble(k = list(1L, 2L), flag = c("x", "y"))
  expect_error(
    whep::row_evidence(bad_list_key, "S", "k", "flag", recorded_at = stamp()),
    class = "whep_error_evidence_field"
  )
})

test_that("row_evidence validates all malformed key, field, version, and zero-row branches", {
  rows <- evidence_rows()

  # source_id, source_version, recorded_at NA checks
  expect_error(
    whep::row_evidence(rows, NA_character_, c("area_code", "year"), "fao_flag"),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(rows, c("A", "B"), c("area_code", "year"), "fao_flag"),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      "fao_flag",
      source_version = ""
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      "fao_flag",
      source_version = c("v1", "v2")
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      "fao_flag",
      recorded_at = as.POSIXct(NA, tz = "UTC")
    ),
    class = "whep_error_evidence_input"
  )

  # key validation: non-character, empty, NA, duplicates, comma in column name
  expect_error(
    whep::row_evidence(rows, "S", 1L, "fao_flag"),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(rows, "S", character(), "fao_flag"),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(rows, "S", c("area_code", NA_character_), "fao_flag"),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(rows, "S", c("area_code", "area_code"), "fao_flag"),
    class = "whep_error_evidence_input"
  )
  comma_df <- tibble::tibble("a,b" = 1L, flag = "x")
  expect_error(
    whep::row_evidence(comma_df, "S", "a,b", "flag"),
    class = "whep_error_evidence_input"
  )

  # fields validation: empty list, data.frame, NA col, duplicate names, partial
  # unnamed list, list column in data
  expect_error(
    whep::row_evidence(rows, "S", c("area_code", "year"), list()),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      data.frame(fao_flag = "A")
    ),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      c("fao_flag", NA_character_)
    ),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      c("fao_flag", "fao_flag")
    ),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      list(a = "x", a = "y")
    ),
    class = "whep_error_evidence_field"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("area_code", "year"),
      list(a = "x", "y")
    ),
    class = "whep_error_evidence_field"
  )
  list_col_df <- tibble::tibble(
    id = 1:2,
    nested = list(1L, 2L)
  )
  expect_error(
    whep::row_evidence(list_col_df, "S", "id", "nested"),
    class = "whep_error_evidence_field"
  )

  # Zero-row data accepts length-1 or length-0 list fields, rejects length-2.
  zero_df <- rows[0L, ]
  ev_z1 <- whep::row_evidence(
    zero_df,
    "S",
    c("area_code", "year"),
    list(method = "reported", flag = character()),
    recorded_at = stamp()
  )
  expect_identical(nrow(ev_z1), 0L)
  expect_error(
    whep::row_evidence(
      zero_df,
      "S",
      c("area_code", "year"),
      list(flag = c("a", "b")),
      recorded_at = stamp()
    ),
    class = "whep_error_evidence_field"
  )
})

test_that("row_evidence preserves exact multi-field bijection in strict C-locale order", {
  # Unsorted mixed-case keys and fields verify radix C-locale ordering and
  # exact (row_key, field) -> value alignment across permutations.
  tbl <- tibble::tribble(
    ~k,  ~z_field, ~A_field, ~a_field,
    "b", "zb",     "Ab",     "ab",
    "A", "zA",     "AA",     "aA",
    "a", "za",     "Aa",     "aa",
    "B", "zB",     "AB",     "aB"
  )
  ev <- whep::row_evidence(
    tbl,
    source_id = "S",
    key = "k",
    fields = c("z_field", "A_field", "a_field"),
    recorded_at = stamp()
  )
  expect_identical(
    ev$row_key,
    rep(c("A", "B", "a", "b"), each = 3L)
  )
  expect_identical(
    ev$field,
    rep(c("A_field", "a_field", "z_field"), times = 4L)
  )
  expect_identical(
    ev$value,
    c(
      "AA",
      "aA",
      "zA",
      "AB",
      "aB",
      "zB",
      "Aa",
      "aa",
      "za",
      "Ab",
      "ab",
      "zb"
    )
  )
  expect_identical(whep::combine_row_evidence(ev), ev)
  expect_identical(whep::evidence_for(tbl, ev), ev)
})

test_that("combine_row_evidence satisfies algebraic invariants, empty-table rules, and access propagation", {
  rows <- tibble::tribble(
    ~polity_code,    ~year, ~flag,
    "ESP-1800-2025", 2020L, "A",
    "BRA-1909-2025", 2020L, NA_character_
  )
  key <- c("polity_code", "year")
  t1 <- stamp()
  t2 <- t1 + 3600

  ev_a <- whep::row_evidence(rows, "A", key, "flag", recorded_at = t1)
  ev_b <- whep::row_evidence(
    dplyr::mutate(rows, flag = c("E", "I")),
    "B",
    key,
    "flag",
    recorded_at = t1
  )
  ev_c <- whep::row_evidence(
    dplyr::mutate(rows, flag = c("A", "M")),
    "A",
    key,
    "flag",
    recorded_at = t2
  )

  # Associativity and commutativity across 3 parts including multi-timestamp
  # claims from the same producer.
  lhs <- whep::combine_row_evidence(
    whep::combine_row_evidence(ev_a, ev_b),
    ev_c
  )
  rhs <- whep::combine_row_evidence(
    ev_a,
    whep::combine_row_evidence(ev_b, ev_c)
  )
  expect_identical(lhs, rhs)
  expect_identical(whep::combine_row_evidence(ev_c, ev_a, ev_b), lhs)
  expect_identical(
    whep::combine_row_evidence(list(ev_a), ev_b, list(ev_c)),
    lhs
  )

  # NA values sort last within (row_key, field, source_id, recorded_at).
  ev_na <- whep::row_evidence(
    rows[1L, ],
    "A",
    key,
    list(flag = NA_character_),
    recorded_at = t1
  )
  with_na <- whep::combine_row_evidence(ev_na, ev_a[2L, ])
  expect_identical(with_na$value, c("A", NA_character_))

  # Zero-row tables impose no key constraint and propagate restricted access.
  empty_pub <- whep::row_evidence(
    rows[0L, ],
    "E",
    "polity_code",
    "flag",
    recorded_at = t1
  )
  tag_r <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  empty_r <- whep::whep_carry_access(empty_pub, tag_r)

  comb_empty <- whep::combine_row_evidence(empty_pub, empty_r)
  expect_identical(nrow(comb_empty), 0L)
  expect_true(inherits(comb_empty, "whep_restricted_tbl"))
  expect_identical(whep::whep_data_access(comb_empty), "restricted")

  comb_mix <- whep::combine_row_evidence(empty_r, ev_a)
  expect_identical(nrow(comb_mix), nrow(ev_a))
  expect_identical(whep::whep_data_access(comb_mix), "restricted")
  expect_identical(comb_mix$row_key, ev_a$row_key)

  # Empty list aborts; malformed list element aborts with schema violation.
  expect_error(
    whep::combine_row_evidence(list()),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::combine_row_evidence(list(ev_a, tibble::tibble(x = 1L))),
    class = "whep_error_schema_violation"
  )
})

test_that("evidence_conflicts handles 0-row, 1-row, self-conflict, and multi-conflict sorting", {
  rows <- tibble::tribble(
    ~polity_code,    ~year, ~flag,
    "ESP-1800-2025", 2020L, "A",
    "BRA-1909-2025", 2020L, "E"
  )
  key <- c("polity_code", "year")
  tag_r <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )

  # 0-row and 1-row fast paths preserve schema and restricted access.
  ev0 <- whep::row_evidence(rows[0L, ], "A", key, "flag", recorded_at = stamp())
  ev0_r <- whep::whep_carry_access(ev0, tag_r)
  c0 <- whep::evidence_conflicts(ev0_r)
  expect_identical(nrow(c0), 0L)
  expect_identical(whep::whep_data_access(c0), "restricted")
  expect_null(attr(c0, ".internal.selfref"))

  ev1 <- whep::row_evidence(rows[1L, ], "A", key, "flag", recorded_at = stamp())
  ev1_r <- whep::whep_carry_access(ev1, tag_r)
  c1 <- whep::evidence_conflicts(ev1_r)
  expect_identical(nrow(c1), 0L)
  expect_identical(whep::whep_data_access(c1), "restricted")

  # Same producer disagreeing with itself across runs deduplicates source_ids.
  ev_self <- whep::combine_row_evidence(
    whep::row_evidence(
      rows[1L, ],
      "S1",
      key,
      list(flag = "A"),
      recorded_at = stamp()
    ),
    whep::row_evidence(
      rows[1L, ],
      "S1",
      key,
      list(flag = "E"),
      recorded_at = stamp() + 60
    )
  )
  c_self <- whep::evidence_conflicts(ev_self)
  expect_identical(nrow(c_self), 1L)
  expect_identical(c_self$n_values, 2L)
  expect_identical(c_self$values, "A | E")
  expect_identical(c_self$source_ids, "S1")

  # Multiple conflicts across keys and fields, passed in reversed row order.
  multi <- whep::combine_row_evidence(
    whep::row_evidence(
      rows,
      "S3",
      key,
      list(f2 = c("z", "y"), f1 = c("1", "1")),
      recorded_at = stamp()
    ),
    whep::row_evidence(
      rows,
      "S1",
      key,
      list(f2 = c("a", "y"), f1 = c("2", "3")),
      recorded_at = stamp()
    ),
    whep::row_evidence(
      rows,
      "S2",
      key,
      list(f2 = c(NA_character_, "y"), f1 = c("1", "4")),
      recorded_at = stamp()
    )
  )
  conf <- whep::evidence_conflicts(multi[rev(seq_len(nrow(multi))), ])
  expect_identical(nrow(conf), 3L)
  expect_identical(
    conf$field,
    c("f1", "f1", "f2")
  )
  expect_identical(conf$n_values, c(3L, 2L, 3L))
  expect_identical(conf$values, c("1 | 3 | 4", "1 | 2", "NA | a | z"))
  expect_identical(
    conf$source_ids,
    c("S1, S2, S3", "S1, S2, S3", "S1, S2, S3")
  )
})

test_that("evidence_for handles zero-row, disjoint, unsorted, mixed-key, and idempotency cases", {
  ev <- sample_evidence()
  tag_r <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  ev_r <- whep::whep_carry_access(ev, tag_r)
  rows <- evidence_rows()

  # Zero-row data against non-empty evidence: silent, 0 rows, restricted carried.
  expect_no_warning(
    out_z <- whep::evidence_for(rows[0L, ], ev_r)
  )
  expect_identical(nrow(out_z), 0L)
  expect_identical(whep::whep_data_access(out_z), "restricted")

  # Disjoint data: warns and returns 0-row prototype carrying restricted access.
  disjoint <- tibble::tibble(area_code = 999L, year = 2020L)
  expect_warning(
    out_d <- whep::evidence_for(disjoint, ev_r),
    class = "whep_warn_evidence_gap"
  )
  expect_identical(nrow(out_d), 0L)
  expect_identical(whep::whep_data_access(out_d), "restricted")

  # Zero-row evidence carries restricted access from either data or evidence.
  empty_ev <- whep::row_evidence(
    rows[0L, ],
    "S",
    c("area_code", "year"),
    "fao_flag",
    recorded_at = stamp()
  )
  expect_identical(
    whep::whep_data_access(
      whep::evidence_for(whep::whep_carry_access(rows, tag_r), empty_ev)
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep::evidence_for(rows, whep::whep_carry_access(empty_ev, tag_r))
    ),
    "restricted"
  )

  # Unsorted evidence is canonicalised and evidence_for is idempotent.
  unsorted_ev <- ev[rev(seq_len(nrow(ev))), ]
  realigned <- whep::evidence_for(rows, unsorted_ev)
  expect_identical(realigned, ev)
  expect_identical(whep::evidence_for(rows, realigned), realigned)

  # Evidence mixing two key_columns values aborts cleanly.
  mixed_ev <- ev
  mixed_ev$key_columns[1L] <- "year"
  expect_error(
    whep::evidence_for(rows, mixed_ev),
    class = "whep_error_evidence_key"
  )

  # Missing or separator-bearing key values in data abort; bad evidence aborts.
  na_key_data <- tibble::tibble(area_code = c(724L, NA_integer_), year = 2020L)
  expect_error(
    whep::evidence_for(na_key_data, ev),
    class = "whep_error_evidence_key"
  )
  expect_error(
    whep::evidence_for(rows, tibble::tibble(x = 1L)),
    class = "whep_error_schema_violation"
  )
})

test_that("row_evidence validates length-1 recorded_at and converts non-UTC POSIXlt to UTC", {
  rows <- tibble::tribble(
    ~polity_code,    ~year, ~flag,
    "ESP-1800-2025", 2020L, "A",
    "BRA-1909-2025", 2020L, "E"
  )
  t1 <- as.POSIXct("2026-01-01 12:00:00", tz = "UTC")
  t2 <- as.POSIXct("2026-01-02 12:00:00", tz = "UTC")

  # Length != 1 recorded_at (POSIXct and POSIXlt) must abort cleanly.
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("polity_code", "year"),
      "flag",
      recorded_at = c(t1, t2)
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("polity_code", "year"),
      "flag",
      recorded_at = as.POSIXct(character(), tz = "UTC")
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("polity_code", "year"),
      "flag",
      recorded_at = as.POSIXlt(c(t1, t2))
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("polity_code", "year"),
      "flag",
      recorded_at = as.POSIXlt(character(), tz = "UTC")
    ),
    class = "whep_error_evidence_input"
  )
  expect_error(
    whep::row_evidence(
      rows,
      "S",
      c("polity_code", "year"),
      "flag",
      recorded_at = as.POSIXlt(NA, tz = "UTC")
    ),
    class = "whep_error_evidence_input"
  )

  # Non-UTC POSIXlt must convert to true UTC (not keep local wall-clock hour).
  ny_ct <- as.POSIXct("2026-01-01 07:00:00", tz = "America/New_York")
  ny_lt <- as.POSIXlt("2026-01-01 07:00:00", tz = "America/New_York")
  ev_ct <- whep::row_evidence(
    rows,
    "S",
    c("polity_code", "year"),
    "flag",
    recorded_at = ny_ct
  )
  ev_lt <- whep::row_evidence(
    rows,
    "S",
    c("polity_code", "year"),
    "flag",
    recorded_at = ny_lt
  )
  expect_identical(ev_lt, ev_ct)
  expect_identical(unique(ev_lt$recorded_at), "2026-01-01T12:00:00Z")

  # Date rollover and DST offsets on POSIXlt match POSIXct UTC formatting.
  tyo_lt <- as.POSIXlt("2026-01-01 02:30:00", tz = "Asia/Tokyo")
  ev_tyo <- whep::row_evidence(
    rows[1L, ],
    "S",
    c("polity_code", "year"),
    "flag",
    recorded_at = tyo_lt
  )
  expect_identical(ev_tyo$recorded_at, "2025-12-31T17:30:00Z")

  ny_dst_lt <- as.POSIXlt("2026-07-01 08:00:00", tz = "America/New_York")
  ev_dst <- whep::row_evidence(
    rows[1L, ],
    "S",
    c("polity_code", "year"),
    "flag",
    recorded_at = ny_dst_lt
  )
  expect_identical(ev_dst$recorded_at, "2026-07-01T12:00:00Z")

  # POSIXlt field vector converts non-UTC values to UTC and preserves NA.
  lt_field <- as.POSIXlt(
    c("2026-01-01 07:00:00", NA),
    tz = "America/New_York"
  )
  ev_lt_f <- whep::row_evidence(
    rows,
    "S",
    c("polity_code", "year"),
    list(obs_ts = lt_field),
    recorded_at = t1
  )
  expect_silent(whep::assert_table_schema(ev_lt_f, whep::row_evidence_schema()))
  # BRA sorts before ESP in C locale, so NA (row 2) comes before row 1.
  expect_identical(ev_lt_f$value, c(NA_character_, "2026-01-01T12:00:00Z"))
})
