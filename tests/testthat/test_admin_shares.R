valid_admin_shares_rows <- function() {
  tibble::tibble(
    area_code = c(840L, 840L),
    level_polity_code = c("USA-IOWA", "USA-ILLINOIS"),
    level = c(1L, 1L),
    item_prod_code = c(44L, 44L),
    species_group = NA_character_,
    indicator_used = c("area_harvested", "area_harvested"),
    year = c(2020L, 2020L),
    value = c(1000000, 800000),
    share = c(0.42, 0.34),
    source = c("USDA_NASS", "USDA_NASS"),
    tier = c(1L, 1L),
    grain = c("admin1", "admin1"),
    concept_break = c(FALSE, FALSE),
    nuts_version = NA_character_,
    source_native_id = c("19", "17"),
    source_native_name = c("Iowa", "Illinois"),
    source_id = c("USDA_NASS", "USDA_NASS"),
    source_version = c("2021-05", "2021-05"),
    recorded_at = "2026-01-01T00:00:00Z",
    treatment_year = c("observed", "observed"),
    treatment_value = NA_character_,
    value_flag = NA_character_
  )
}

test_that("the prototype has exactly the contract columns and types", {
  proto <- whep::admin_shares_prototype()

  expect_s3_class(proto, "tbl_df")
  expect_equal(nrow(proto), 0)
  expect_named(
    proto,
    c(
      "area_code",
      "level_polity_code",
      "level",
      "item_prod_code",
      "species_group",
      "indicator_used",
      "year",
      "value",
      "share",
      "source",
      "tier",
      "grain",
      "concept_break",
      "nuts_version",
      "source_native_id",
      "source_native_name",
      "source_id",
      "source_version",
      "recorded_at",
      "treatment_year",
      "treatment_value",
      "value_flag"
    )
  )
  expect_true(is.integer(proto$area_code))
  expect_true(is.character(proto$level_polity_code))
  expect_true(is.integer(proto$level))
  expect_true(is.integer(proto$item_prod_code))
  expect_true(is.character(proto$species_group))
  expect_true(is.character(proto$indicator_used))
  expect_true(is.integer(proto$year))
  expect_true(is.double(proto$value))
  expect_true(is.double(proto$share))
  expect_true(is.character(proto$source))
  expect_true(is.integer(proto$tier))
  expect_true(is.character(proto$grain))
  expect_true(is.logical(proto$concept_break))
  expect_true(is.character(proto$nuts_version))
  expect_true(is.character(proto$source_native_id))
  expect_true(is.character(proto$source_native_name))
  expect_true(is.character(proto$source_id))
  expect_true(is.character(proto$source_version))
  expect_true(is.character(proto$recorded_at))
  expect_true(is.character(proto$treatment_year))
  expect_true(is.character(proto$treatment_value))
  expect_true(is.character(proto$value_flag))

  # Built from the schema, so it conforms by construction.
  expect_equal(
    nrow(whep::check_table_schema(proto, whep::admin_shares_schema())),
    0
  )
})

test_that("the schema declares the documented key and closes extra columns", {
  schema <- whep::admin_shares_schema()

  expect_equal(
    schema$key,
    c(
      "area_code",
      "level_polity_code",
      "level",
      "item_prod_code",
      "species_group",
      "indicator_used",
      "year"
    )
  )
  expect_equal(schema$extra_columns, "forbid")
})

test_that("the schema accepts a valid two-row tibble", {
  expect_equal(
    nrow(whep::check_table_schema(
      valid_admin_shares_rows(),
      whep::admin_shares_schema()
    )),
    0
  )
})

test_that("the schema rejects an extra column", {
  rows <- dplyr::mutate(valid_admin_shares_rows(), bogus = 1)
  diagnostics <- whep::check_table_schema(rows, whep::admin_shares_schema())

  expect_true("unexpected_column" %in% diagnostics$rule)
  expect_true("bogus" %in% diagnostics$column)
})

test_that("the schema rejects a bad indicator_used", {
  rows <- valid_admin_shares_rows()
  rows$indicator_used[1] <- "nonsense"
  diagnostics <- whep::check_table_schema(rows, whep::admin_shares_schema())

  expect_true(any(
    diagnostics$rule == "not_allowed" &
      diagnostics$column == "indicator_used"
  ))
})

test_that("the schema rejects a share outside [0, 1]", {
  rows <- valid_admin_shares_rows()
  rows$share[1] <- 1.5
  diagnostics <- whep::check_table_schema(rows, whep::admin_shares_schema())

  expect_true(any(
    diagnostics$rule == "above_max" & diagnostics$column == "share"
  ))
})

test_that("the schema rejects a non-ordered (out-of-vocabulary) grain", {
  rows <- valid_admin_shares_rows()
  rows$grain[1] <- "county"
  diagnostics <- whep::check_table_schema(rows, whep::admin_shares_schema())

  expect_true(any(
    diagnostics$rule == "not_allowed" & diagnostics$column == "grain"
  ))
})

test_that("ensure_admin_shares completes a partial tibble to the contract", {
  # Omits only the columns the contract allows missing. `level_polity_code`
  # stays present and distinct per row even though the contract allows it
  # to be `NA`, because it is part of the key: two rows that both fall back
  # to `NA` there would collide on every other key column.
  partial <- tibble::tibble(
    area_code = c(840L, 840L),
    level_polity_code = c("USA-IOWA", "USA-ILLINOIS"),
    level = c(1L, 1L),
    item_prod_code = c(44L, 44L),
    indicator_used = c("area_harvested", "area_harvested"),
    year = c(2020L, 2020L),
    value = c(1000000, 800000),
    source = c("USDA_NASS", "USDA_NASS"),
    tier = c(1L, 1L),
    grain = c("admin1", "admin1"),
    concept_break = c(FALSE, FALSE),
    source_id = c("USDA_NASS", "USDA_NASS"),
    recorded_at = "2026-01-01T00:00:00Z",
    treatment_year = c("observed", "observed")
  )

  completed <- whep::ensure_admin_shares(partial)

  expect_named(completed, names(whep::admin_shares_prototype()))
  expect_equal(nrow(completed), 2)
  expect_true(all(is.na(completed$share)))
  expect_true(all(is.na(completed$nuts_version)))
  expect_equal(
    nrow(whep::check_table_schema(completed, whep::admin_shares_schema())),
    0
  )
})

test_that("ensure_admin_shares aborts, naming the offending column", {
  partial <- tibble::tibble(
    area_code = c(840L, 840L),
    level_polity_code = c("USA-IOWA", "USA-ILLINOIS"),
    level = c(1L, 1L),
    item_prod_code = c(44L, 44L),
    year = c(2020L, 2020L),
    value = c(1000000, 800000),
    source = c("USDA_NASS", "USDA_NASS"),
    tier = c(1L, 1L),
    grain = c("admin1", "admin1"),
    concept_break = c(FALSE, FALSE),
    source_id = c("USDA_NASS", "USDA_NASS"),
    recorded_at = "2026-01-01T00:00:00Z",
    treatment_year = c("observed", "observed")
  )

  err <- expect_error(
    whep::ensure_admin_shares(partial),
    class = "whep_error_schema_violation"
  )
  expect_match(conditionMessage(err), "indicator_used")
})

# --- T38: value is allow-missing where share is present ----------------------
#
# The Latin American panel is consented as DERIVED SHARES ONLY (T23,
# 2026-09-02), so a row carrying `share` and no `value` is a first-class
# case the contract has to admit. What stays refused is a row carrying
# NEITHER measurement, and any synthetic value invented to satisfy the old
# rule.

# One shares-only container-item-year, in the shape the Latin American
# family ships: `share` present, `value` absent, everything else as the
# contract requires.
shares_only_rows <- function() {
  tibble::tibble(
    area_code = c(19L, 19L),
    level_polity_code = c("BOL-LAPAZ", "BOL-SANTACRUZ"),
    level = c(1L, 1L),
    item_prod_code = c(661L, 661L),
    species_group = NA_character_,
    indicator_used = c("area_harvested", "area_harvested"),
    year = c(2020L, 2020L),
    value = NA_real_,
    share = c(0.79, 0.21),
    source = "admin-stats-latam",
    tier = 3L,
    grain = "admin1",
    concept_break = FALSE,
    nuts_version = NA_character_,
    source_native_id = c("BOL-LAPAZ", "BOL-SANTACRUZ"),
    source_native_name = c("La Paz", "Santa Cruz"),
    source_id = "admin-stats-latam",
    source_version = "2026-05-21",
    recorded_at = "2026-09-03T06:21:54Z",
    treatment_year = "observed",
    treatment_value = NA_character_,
    value_flag = NA_character_
  )
}

test_that("the schema accepts a shares-only row with no value", {
  expect_equal(
    nrow(whep::check_table_schema(
      shares_only_rows(),
      whep::admin_shares_schema()
    )),
    0
  )
})

test_that("a share out of bounds is still refused where value is absent", {
  # Relaxing `value` must not relax `share`'s own bounds: it is still
  # checked wherever it is present. A *missing* share is allowed, and the
  # valued fixtures above rely on that.
  rows <- shares_only_rows()
  rows$share[1] <- -0.1
  diagnostics <- whep::check_table_schema(rows, whep::admin_shares_schema())

  expect_true(any(
    diagnostics$rule == "below_min" & diagnostics$column == "share"
  ))
})

# --- T38 repair: a non-finite measurement is not a missing one ---------------
#
# `is.na(NaN)` is TRUE, so with `value` allow-missing every downstream
# `is.na(value)` branch reads a 0/0 artefact as "this row ships no value"
# -- laundering computed garbage into the consented shares-only case. The
# schema's own bounds cannot catch it either: `.schema_bound_rows()` guards
# with `!is.na(values)`, and `value` has no maximum, so `Inf` clears
# `min = 0` as well.

test_that("a NaN value is refused rather than read as a missing one", {
  rows <- shares_only_rows()
  rows$value <- c(NaN, 12)

  err <- expect_error(
    whep::ensure_admin_shares(rows),
    class = "whep_error_admin_nonfinite"
  )
  expect_match(conditionMessage(err), "BOL-LAPAZ")
  expect_match(conditionMessage(err), "value")
})

test_that("an infinite value is refused, which no schema bound catches", {
  rows <- valid_admin_shares_rows()
  rows$value[2] <- Inf

  expect_equal(
    nrow(whep::check_table_schema(rows, whep::admin_shares_schema())),
    0
  )
  expect_error(
    whep::ensure_admin_shares(rows),
    class = "whep_error_admin_nonfinite"
  )
})

test_that("a NaN share is refused on the same rule", {
  rows <- valid_admin_shares_rows()
  rows$share[1] <- NaN

  err <- expect_error(
    whep::ensure_admin_shares(rows),
    class = "whep_error_admin_nonfinite"
  )
  expect_match(conditionMessage(err), "share")
})

test_that("a genuinely missing value is still accepted", {
  # The repair must not re-close what T23 opened: `NA_real_` is the
  # consented shares-only case and stays legal.
  completed <- whep::ensure_admin_shares(shares_only_rows())

  expect_true(all(is.na(completed$value)))
  expect_false(any(is.nan(completed$value)))
})

test_that("ensure_admin_shares carries a shares-only tibble unchanged", {
  completed <- whep::ensure_admin_shares(shares_only_rows())

  expect_equal(nrow(completed), 2)
  expect_true(all(is.na(completed$value)))
  expect_equal(completed$share, c(0.79, 0.21))
})

test_that("ensure_admin_shares aborts on a row with neither measurement", {
  rows <- shares_only_rows()
  rows$share[2] <- NA_real_

  err <- expect_error(
    whep::ensure_admin_shares(rows),
    class = "whep_error_admin_no_measure"
  )
  expect_match(conditionMessage(err), "BOL-SANTACRUZ")
})

test_that("a row with neither measurement is refused even in bulk", {
  # The abort names how many rows and one offender, not a wall of rows.
  rows <- dplyr::bind_rows(shares_only_rows(), valid_admin_shares_rows())
  rows$share[1:2] <- NA_real_

  err <- expect_error(
    whep::ensure_admin_shares(rows),
    class = "whep_error_admin_no_measure"
  )
  expect_match(conditionMessage(err), "2")
})


# --- Livestock rows and value provenance ------------------------------------
#
# The contract carried crops only: `item_prod_code` was required and
# `indicator_used` knew no head count, so every livestock row a family shipped
# -- France's 58,740 among them -- was dropped at the door. A livestock row
# keys on `species_group` and measures `head_count`, the vocabulary
# `build_gridded_livestock()` already allocates in.

livestock_rows <- function() {
  rows <- valid_admin_shares_rows()
  rows$item_prod_code <- NA_integer_
  rows$species_group <- c("cattle_dairy", "cattle_dairy")
  rows$indicator_used <- "head_count"
  rows$value <- c(5153, 4120)
  rows
}

test_that("a livestock row is a valid row", {
  expect_equal(
    nrow(whep::check_table_schema(
      livestock_rows(),
      whep::admin_shares_schema()
    )),
    0
  )
  expect_no_error(whep::ensure_admin_shares(livestock_rows()))
})

test_that("a species outside the livestock vocabulary is refused", {
  rows <- livestock_rows()
  rows$species_group[1] <- "cows"
  diagnostics <- whep::check_table_schema(rows, whep::admin_shares_schema())

  expect_true(any(diagnostics$column == "species_group"))
})

test_that("a row naming both vocabularies, or neither, is refused", {
  both <- livestock_rows()
  both$item_prod_code <- 44L
  err <- expect_error(
    whep::ensure_admin_shares(both),
    class = "whep_error_admin_no_item"
  )
  expect_match(conditionMessage(err), "both")

  neither <- livestock_rows()
  neither$species_group <- NA_character_
  err <- expect_error(
    whep::ensure_admin_shares(neither),
    class = "whep_error_admin_no_item"
  )
  expect_match(conditionMessage(err), "neither")
})

test_that("a crop row and a livestock row of one unit-year are two keys", {
  rows <- dplyr::bind_rows(valid_admin_shares_rows(), livestock_rows())

  expect_equal(
    nrow(whep::check_table_schema(rows, whep::admin_shares_schema())),
    0
  )
})

test_that("treatment_value admits only its vocabulary, and missing", {
  rows <- valid_admin_shares_rows()
  rows$treatment_value <- c("observed", "reconstructed")
  expect_equal(
    nrow(whep::check_table_schema(rows, whep::admin_shares_schema())),
    0
  )
  rows$treatment_value <- c("observed", NA)
  expect_equal(
    nrow(whep::check_table_schema(rows, whep::admin_shares_schema())),
    0
  )
  rows$treatment_value <- c("estimated", "observed")
  diagnostics <- whep::check_table_schema(rows, whep::admin_shares_schema())
  expect_true(any(diagnostics$column == "treatment_value"))
})

test_that("a table written before the widening is completed, not refused", {
  # Only the two added columns are filled: an older producer makes no claim
  # about a species or about how its values were obtained, so NA is the
  # honest completion. Every other absent column is still a broken producer.
  old <- valid_admin_shares_rows()
  old$species_group <- NULL
  old$treatment_value <- NULL

  filled <- whep:::.admin_fill_added_columns(old)
  expect_named(filled, names(whep::admin_shares_prototype()))
  expect_true(all(is.na(filled$species_group)))
  expect_true(all(is.na(filled$treatment_value)))

  lost <- old
  lost$value <- NULL
  expect_false("value" %in% names(whep:::.admin_fill_added_columns(lost)))
})

# --- Full schema vocabularies, bounds, keys, and edge cases ------------------

test_that("the schema accepts every declared crop vocabulary and boundary", {
  indicators <- c(
    "area_harvested",
    "area_planted_or_sown",
    "area_main",
    "area_cultivated",
    "production",
    "yield"
  )
  n <- length(indicators)
  rows <- tibble::tibble(
    area_code = rep(840L, n),
    level_polity_code = c(NA_character_, paste0("USA-S", seq_len(n - 1L))),
    level = rep(1L, n),
    item_prod_code = rep(44L, n),
    species_group = NA_character_,
    indicator_used = indicators,
    year = rep(2020L, n),
    value = c(0, rep(100, n - 1L)),
    share = c(0, 1, rep(0.25, n - 2L)),
    source = rep("USDA_NASS", n),
    tier = rep(c(1L, 2L, 3L), length.out = n),
    grain = rep(c("admin1", "admin2", "admin3"), length.out = n),
    concept_break = rep(c(FALSE, TRUE), length.out = n),
    nuts_version = NA_character_,
    source_native_id = as.character(seq_len(n)),
    source_native_name = paste0("State ", seq_len(n)),
    source_id = rep("USDA_NASS", n),
    source_version = NA_character_,
    recorded_at = rep("2026-01-01T00:00:00Z", n),
    treatment_year = rep(
      c("observed", "interpolated", "carried"),
      length.out = n
    ),
    treatment_value = rep(
      c("observed", "reconstructed", NA_character_),
      length.out = n
    ),
    value_flag = NA_character_
  )

  expect_equal(
    nrow(whep::check_table_schema(rows, whep::admin_shares_schema())),
    0L
  )
  expect_no_error(whep::ensure_admin_shares(rows))
})

test_that("the schema accepts every livestock species and shares-only heads", {
  species <- c(
    "buffalo",
    "camels",
    "cattle_dairy",
    "cattle_non_dairy",
    "chickens_broilers",
    "chickens_layers",
    "equines",
    "other",
    "pigs",
    "poultry",
    "sheep_goats"
  )
  n <- length(species)
  rows <- tibble::tibble(
    area_code = rep(250L, n),
    level_polity_code = rep("FRA-BRETAGNE", n),
    level = rep(1L, n),
    item_prod_code = NA_integer_,
    species_group = species,
    indicator_used = rep("head_count", n),
    year = rep(2020L, n),
    value = c(NA_real_, rep(500, n - 1L)),
    share = c(0.5, rep(NA_real_, n - 1L)),
    source = rep("Eurostat_apro_mt_ls_r", n),
    tier = rep(1L, n),
    grain = rep("admin2", n),
    concept_break = rep(FALSE, n),
    nuts_version = rep("NUTS2021", n),
    source_native_id = rep("FRH0", n),
    source_native_name = rep("Bretagne", n),
    source_id = rep("Eurostat_apro_mt_ls_r", n),
    source_version = rep("2025-01", n),
    recorded_at = rep("2026-01-01T00:00:00Z", n),
    treatment_year = rep("observed", n),
    treatment_value = rep("observed", n),
    value_flag = NA_character_
  )

  expect_equal(
    nrow(whep::check_table_schema(rows, whep::admin_shares_schema())),
    0L
  )
  expect_no_error(whep::ensure_admin_shares(rows))
})

test_that("the schema rejects out-of-range bounds, bad vocab, and duplicates", {
  check <- function(df) {
    whep::check_table_schema(df, whep::admin_shares_schema())
  }

  bad_lvl <- valid_admin_shares_rows()
  bad_lvl$level[1] <- 0L
  expect_true(any(
    check(bad_lvl)$rule == "below_min" & check(bad_lvl)$column == "level"
  ))

  bad_tier_lo <- valid_admin_shares_rows()
  bad_tier_lo$tier[1] <- 0L
  expect_true(any(
    check(bad_tier_lo)$rule == "below_min" &
      check(bad_tier_lo)$column == "tier"
  ))

  bad_tier_hi <- valid_admin_shares_rows()
  bad_tier_hi$tier[1] <- 4L
  expect_true(any(
    check(bad_tier_hi)$rule == "above_max" &
      check(bad_tier_hi)$column == "tier"
  ))

  neg_val <- valid_admin_shares_rows()
  neg_val$value[1] <- -1e-6
  expect_true(any(
    check(neg_val)$rule == "below_min" & check(neg_val)$column == "value"
  ))

  bad_ty <- valid_admin_shares_rows()
  bad_ty$treatment_year[1] <- "backcast"
  expect_true(any(
    check(bad_ty)$rule == "not_allowed" &
      check(bad_ty)$column == "treatment_year"
  ))

  miss_req <- valid_admin_shares_rows()
  miss_req$area_code[1] <- NA_integer_
  miss_req$year[2] <- NA_integer_
  miss_req$source[1] <- NA_character_
  miss_req$concept_break[2] <- NA
  miss_req$source_id[1] <- NA_character_
  miss_req$recorded_at[2] <- NA_character_
  miss_diag <- check(miss_req)
  expect_true(all(
    c(
      "area_code",
      "year",
      "source",
      "concept_break",
      "source_id",
      "recorded_at"
    ) %in%
      miss_diag$column[miss_diag$rule == "missing_value"]
  ))

  # Duplicate 7-column key, both resolved and unresolved (NA level_polity_code).
  dup <- valid_admin_shares_rows()
  dup$level_polity_code[2] <- dup$level_polity_code[1]
  expect_true("duplicate_key" %in% check(dup)$rule)

  dup_na <- valid_admin_shares_rows()
  dup_na$level_polity_code <- NA_character_
  expect_true("duplicate_key" %in% check(dup_na)$rule)

  # Differing on level, indicator_used, or year keeps keys distinct.
  diff_ind <- valid_admin_shares_rows()
  diff_ind$level_polity_code[2] <- diff_ind$level_polity_code[1]
  diff_ind$indicator_used[2] <- "production"
  expect_equal(nrow(check(diff_ind)), 0L)
})

test_that("ensure_admin_shares handles 0-row, coercion, visibility, and extra cols", {
  proto <- whep::admin_shares_prototype()
  res_proto <- withVisible(whep::ensure_admin_shares(proto))
  expect_false(res_proto$visible)
  expect_identical(res_proto$value, proto)

  res_empty <- whep::ensure_admin_shares(tibble::tibble())
  expect_identical(res_empty, proto)

  # Numeric doubles cast cleanly to integer contract columns, and integer
  # value casts cleanly to double.
  coercible <- valid_admin_shares_rows() |>
    dplyr::mutate(
      area_code = as.double(area_code),
      level = as.double(level),
      item_prod_code = as.double(item_prod_code),
      year = as.double(year),
      tier = as.double(tier),
      value = as.integer(value)
    )
  coerced <- whep::ensure_admin_shares(coercible)
  expect_true(is.integer(coerced$area_code))
  expect_true(is.integer(coerced$level))
  expect_true(is.integer(coerced$item_prod_code))
  expect_true(is.integer(coerced$year))
  expect_true(is.integer(coerced$tier))
  expect_true(is.double(coerced$value))

  # Extra undeclared column is rejected even on 0-row input.
  with_extra <- dplyr::mutate(proto, bogus = character())
  expect_error(
    whep::ensure_admin_shares(with_extra),
    class = "whep_error_schema_violation"
  )

  # Livestock partial without item_prod_code completes cleanly.
  liv_part <- livestock_rows() |>
    dplyr::select(-item_prod_code, -share, -treatment_value)
  liv_done <- whep::ensure_admin_shares(liv_part)
  expect_true(all(is.na(liv_done$item_prod_code)))
  expect_true(is.integer(liv_done$item_prod_code))
})

test_that("ensure_admin_shares accepts zeros and enforces nonfinite precedence", {
  # Zero is a real measurement, distinct from missing.
  zero_val <- valid_admin_shares_rows()
  zero_val$value <- c(0, 100)
  zero_val$share <- NA_real_
  expect_no_error(whep::ensure_admin_shares(zero_val))

  zero_sh <- shares_only_rows()
  zero_sh$share <- c(0, 1)
  expect_no_error(whep::ensure_admin_shares(zero_sh))

  # -Inf on value, +Inf and -Inf on share all abort as non-finite.
  for (bad in list(
    dplyr::mutate(valid_admin_shares_rows(), value = c(-Inf, 10)),
    dplyr::mutate(valid_admin_shares_rows(), share = c(Inf, 0.5)),
    dplyr::mutate(valid_admin_shares_rows(), share = c(-Inf, 0.5))
  )) {
    expect_error(
      whep::ensure_admin_shares(bad),
      class = "whep_error_admin_nonfinite"
    )
  }

  # NaN value with NA share must raise non-finite (NOT no_measure), proving
  # non-finite runs before measureless despite is.na(NaN) == TRUE.
  nan_only <- shares_only_rows()
  nan_only$value <- c(NaN, NA_real_)
  nan_only$share <- c(NA_real_, 1)
  expect_error(
    whep::ensure_admin_shares(nan_only),
    class = "whep_error_admin_nonfinite"
  )
})

test_that("ensure_admin_shares and .admin_fill_added_columns keep restricted provenance", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  res_ens <- whep::ensure_admin_shares(mark_res(valid_admin_shares_rows()))
  expect_s3_class(res_ens, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(res_ens), "restricted")

  old <- valid_admin_shares_rows() |>
    dplyr::select(-species_group, -treatment_value)
  res_fill <- whep:::.admin_fill_added_columns(mark_res(old))
  expect_s3_class(res_fill, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(res_fill), "restricted")
})

test_that(".admin_fill_added_columns handles no-op, partial, 0-row, and extra cols", {
  full <- valid_admin_shares_rows()
  expect_identical(whep:::.admin_fill_added_columns(full), full)

  # Only one of the two added columns missing.
  no_sp <- dplyr::select(full, -species_group)
  fill_sp <- whep:::.admin_fill_added_columns(no_sp)
  expect_named(fill_sp, names(whep::admin_shares_prototype()))
  expect_true(all(is.na(fill_sp$species_group)))
  expect_true(is.character(fill_sp$species_group))

  no_tv <- dplyr::select(full, -treatment_value)
  fill_tv <- whep:::.admin_fill_added_columns(no_tv)
  expect_named(fill_tv, names(whep::admin_shares_prototype()))
  expect_true(all(is.na(fill_tv$treatment_value)))

  # 0-row legacy table gains typed zero-length columns in contract order.
  old0 <- full[0, ] |>
    dplyr::select(-species_group, -treatment_value)
  fill0 <- whep:::.admin_fill_added_columns(old0)
  expect_identical(fill0, whep::admin_shares_prototype())

  # Extra undeclared column is retained so downstream schema validation flags it.
  with_extra <- old0 |>
    dplyr::mutate(extra_col = character())
  fill_extra <- whep:::.admin_fill_added_columns(with_extra)
  expect_true("extra_col" %in% names(fill_extra))
  expect_equal(
    names(fill_extra)[seq_along(names(whep::admin_shares_prototype()))],
    names(whep::admin_shares_prototype())
  )
})

test_that("admin row-check helpers guard absent columns without warnings", {
  bare <- tibble::tibble(other = 1L)
  expect_no_warning(expect_null(whep:::.abort_itemless_admin_rows(bare)))
  expect_no_warning(expect_null(whep:::.abort_measureless_admin_rows(bare)))
  expect_no_warning(expect_null(whep:::.abort_nonfinite_admin_rows(bare)))
  expect_identical(whep:::.admin_row_field(bare, "missing_col", 1L), NA)

  # Minimal tables missing source_native_id / year / source still raise the
  # classed error without emitting tibble's unknown-column warning.
  min_item <- tibble::tibble(
    item_prod_code = NA_integer_,
    species_group = NA_character_
  )
  expect_no_warning(
    expect_error(
      whep:::.abort_itemless_admin_rows(min_item),
      class = "whep_error_admin_no_item"
    )
  )

  min_meas <- tibble::tibble(value = NA_real_, share = NA_real_)
  expect_no_warning(
    expect_error(
      whep:::.abort_measureless_admin_rows(min_meas),
      class = "whep_error_admin_no_measure"
    )
  )

  min_nf <- tibble::tibble(value = NaN)
  expect_no_warning(
    expect_error(
      whep:::.abort_nonfinite_admin_rows(min_nf),
      class = "whep_error_admin_nonfinite"
    )
  )
})

test_that("admin row-check aborts count unique offending rows and pluralise accurately", {
  # Itemless: 1 row (singular) vs 2 rows (plural).
  one_item <- tibble::tibble(
    item_prod_code = c(44L, NA_integer_),
    species_group = c(NA_character_, NA_character_)
  )
  err_item_1 <- expect_error(
    whep:::.abort_itemless_admin_rows(one_item),
    class = "whep_error_admin_no_item"
  )
  expect_match(conditionMessage(err_item_1), "1 `x` row names neither")

  two_item <- tibble::tibble(
    item_prod_code = c(44L, 44L),
    species_group = c("pigs", "pigs")
  )
  err_item_2 <- expect_error(
    whep:::.abort_itemless_admin_rows(two_item, arg = "shares"),
    class = "whep_error_admin_no_item"
  )
  expect_match(conditionMessage(err_item_2), "2 `shares` rows name both")

  # Measureless: 1 row (singular) vs 2 rows (plural).
  one_meas <- tibble::tibble(value = c(10, NA_real_), share = c(0.5, NA_real_))
  err_meas_1 <- expect_error(
    whep:::.abort_measureless_admin_rows(one_meas),
    class = "whep_error_admin_no_measure"
  )
  expect_match(conditionMessage(err_meas_1), "1 `x` row carries neither")

  two_meas <- tibble::tibble(
    value = c(NA_real_, NA_real_),
    share = c(NA_real_, NA_real_)
  )
  err_meas_2 <- expect_error(
    whep:::.abort_measureless_admin_rows(two_meas),
    class = "whep_error_admin_no_measure"
  )
  expect_match(conditionMessage(err_meas_2), "2 `x` rows carry neither")

  # Non-finite: 1 row with BOTH value and share non-finite counts as 1 row,
  # not 2 cells; 3 non-finite cells across 2 rows counts as 2 rows (plural).
  one_row_two_cells <- tibble::tibble(
    value = c(NaN, 10),
    share = c(Inf, 0.5)
  )
  err_nf_1 <- expect_error(
    whep:::.abort_nonfinite_admin_rows(one_row_two_cells),
    class = "whep_error_admin_nonfinite"
  )
  expect_match(
    conditionMessage(err_nf_1),
    "1 `x` row carries a non-finite measurement"
  )

  two_rows_three_cells <- tibble::tibble(
    value = c(NaN, 10),
    share = c(Inf, -Inf)
  )
  err_nf_2 <- expect_error(
    whep:::.abort_nonfinite_admin_rows(two_rows_three_cells, arg = "shares"),
    class = "whep_error_admin_nonfinite"
  )
  expect_match(
    conditionMessage(err_nf_2),
    "2 `shares` rows carry a non-finite measurement"
  )
})
