# Offline unit tests for diagnose_admin_treatment() (whep#1341)

atd_fixture <- function() {
  tibble::tribble(
    ~area_code, ~level_polity_code, ~source_native_id, ~year, ~tier,
    ~source,                        ~species_group,  ~indicator_used,
    ~value,  ~share, ~treatment_value, ~value_flag,
    110L,       NA_character_,      "JPN-HOKKAIDO",    2000L, 2L,
    "admin-stats-japan",            NA_character_,   "area_harvested",
    134900,  NA,     NA_character_,    NA_character_,
    203L,       NA_character_,      "ESP-ES111",       2001L, 2L,
    "admin-stats-spain-provinces",  NA_character_,   "production",
    42000,   NA,     NA_character_,    NA_character_,
    10L,        NA_character_,      "AUS-NSW",         2002L, 2L,
    "admin-stats-australia",        "sheep_goats",   "head_count",
    12000,   NA,     NA_character_,    "zero_observed",
    68L,        NA_character_,      "FRA-FR102",       2000L, 2L,
    "admin-stats-france-livestock", "cattle_dairy",  "head_count",
    5153,    NA,     NA_character_,    NA_character_,
    19L,        NA_character_,      "BOL-LAPAZ",       2023L, 3L,
    "admin-stats-latam",            NA_character_,   "area_harvested",
    NA,      0.79,   NA_character_,    NA_character_,
    19L,        NA_character_,      "BOL-SANTACRUZ",   2023L, 3L,
    "admin-stats-latam",            NA_character_,   "production",
    NA,      0.21,   NA_character_,    NA_character_,
    19L,        NA_character_,      "BOL-LAPAZ",       2020L, 3L,
    "admin-stats-latam",            "cattle_dairy",  "head_count",
    NA,      0.45,   NA_character_,    NA_character_,
    21L,        NA_character_,      "BRA-SP",          2019L, 3L,
    "admin-stats-latam",            "pigs",          "head_count",
    NA,      0.30,   NA_character_,    NA_character_
  )
}

assert_atd_conserved <- function(res) {
  testthat::expect_named(
    res,
    c("overall", "by_source", "by_polity", "unclassified_sources", "rules")
  )
  ov <- res$overall
  bs <- res$by_source
  bp <- res$by_polity
  uc <- res$unclassified_sources

  testthat::expect_s3_class(ov, "tbl_df")
  testthat::expect_s3_class(bs, "tbl_df")
  testthat::expect_s3_class(bp, "tbl_df")
  testthat::expect_s3_class(uc, "tbl_df")
  testthat::expect_s3_class(res$rules, "tbl_df")
  testthat::expect_equal(nrow(ov), 1L)
  testthat::expect_true(isTRUE(ov$rows_conserved))

  testthat::expect_equal(
    ov$n_stamped_observed +
      ov$n_stamped_reconstructed +
      ov$n_stamped_na +
      ov$n_stamped_invalid,
    ov$n_rows
  )
  testthat::expect_equal(
    ov$n_classified_observed +
      ov$n_classified_reconstructed +
      ov$n_classified_unknown,
    ov$n_rows
  )
  testthat::expect_equal(
    ov$n_stamp_agrees +
      ov$n_stamp_conflicts +
      ov$n_stamp_only +
      ov$n_stamp_missing_classified +
      ov$n_both_unknown +
      ov$n_stamped_invalid,
    ov$n_rows
  )

  testthat::expect_equal(as.integer(sum(bs$n_rows)), ov$n_rows)
  testthat::expect_equal(
    as.integer(sum(bs$n_stamped_observed)),
    ov$n_stamped_observed
  )
  testthat::expect_equal(
    as.integer(sum(bs$n_stamped_reconstructed)),
    ov$n_stamped_reconstructed
  )
  testthat::expect_equal(as.integer(sum(bs$n_stamped_na)), ov$n_stamped_na)
  testthat::expect_equal(
    as.integer(sum(bs$n_stamped_invalid)),
    ov$n_stamped_invalid
  )
  testthat::expect_equal(
    as.integer(sum(bs$n_classified_observed)),
    ov$n_classified_observed
  )
  testthat::expect_equal(
    as.integer(sum(bs$n_classified_reconstructed)),
    ov$n_classified_reconstructed
  )
  testthat::expect_equal(
    as.integer(sum(bs$n_classified_unknown)),
    ov$n_classified_unknown
  )
  testthat::expect_equal(
    bs$n_classified_observed +
      bs$n_classified_reconstructed +
      bs$n_classified_unknown,
    bs$n_rows
  )
  testthat::expect_equal(
    bs$n_crop_rows + bs$n_livestock_rows,
    bs$n_rows
  )

  testthat::expect_equal(as.integer(sum(bp$n_rows)), ov$n_rows)
  testthat::expect_equal(
    as.integer(sum(bp$n_classified_observed)),
    ov$n_classified_observed
  )
  testthat::expect_equal(
    as.integer(sum(bp$n_classified_reconstructed)),
    ov$n_classified_reconstructed
  )
  testthat::expect_equal(
    as.integer(sum(bp$n_classified_unknown)),
    ov$n_classified_unknown
  )
  testthat::expect_equal(
    bp$n_stamped_observed +
      bp$n_stamped_reconstructed +
      bp$n_stamped_na +
      bp$n_stamped_invalid,
    bp$n_rows
  )

  testthat::expect_equal(
    as.integer(sum(uc$n_rows)),
    ov$n_classified_unknown
  )
}

testthat::test_that("default audit detects all-NA channel and separates LatAm", {
  df <- atd_fixture()
  res <- whep::diagnose_admin_treatment(df)
  assert_atd_conserved(res)

  ov <- res$overall
  testthat::expect_equal(ov$n_rows, 8L)
  testthat::expect_equal(ov$n_sources, 5L)
  testthat::expect_equal(ov$n_polities, 6L)
  testthat::expect_equal(ov$n_units, 7L)
  testthat::expect_equal(ov$year_min, 2000L)
  testthat::expect_equal(ov$year_max, 2023L)
  testthat::expect_equal(ov$n_polity_years, 7L)
  testthat::expect_equal(ov$n_polity_years_reconstructed, 1L)
  testthat::expect_true(ov$has_treatment_col)
  testthat::expect_equal(ov$treatment_status, "all_na")
  testthat::expect_equal(ov$n_stamped_na, 8L)
  testthat::expect_equal(ov$prop_stamped_non_na, 0)
  testthat::expect_equal(ov$n_classified_observed, 4L)
  testthat::expect_equal(ov$n_classified_reconstructed, 2L)
  testthat::expect_equal(ov$n_classified_unknown, 2L)
  testthat::expect_equal(ov$n_stamp_missing_classified, 6L)
  testthat::expect_equal(ov$n_both_unknown, 2L)
  testthat::expect_equal(ov$n_rows_shares_only, 4L)
  testthat::expect_equal(ov$polity_key_col, "area_code")

  latam_row <- dplyr::filter(res$by_source, .data$source == "admin-stats-latam")
  testthat::expect_equal(latam_row$n_rows, 4L)
  testthat::expect_equal(latam_row$n_crop_rows, 2L)
  testthat::expect_equal(latam_row$n_livestock_rows, 2L)
  testthat::expect_equal(latam_row$n_classified_reconstructed, 2L)
  testthat::expect_equal(latam_row$n_classified_unknown, 2L)
  testthat::expect_equal(latam_row$n_rows_shares_only, 4L)

  testthat::expect_equal(nrow(res$unclassified_sources), 1L)
  testthat::expect_equal(res$unclassified_sources$source, "admin-stats-latam")
  testthat::expect_equal(res$unclassified_sources$domain, "livestock")
  testthat::expect_equal(
    res$unclassified_sources$unclassified_reason,
    "rule_marked_unknown"
  )
  testthat::expect_equal(res$unclassified_sources$n_rows, 2L)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_in_set(
    res$rules,
    columns = "treatment_class",
    set = c("observed", "reconstructed", "unknown")
  )
  pointblank::expect_col_vals_equal(
    res$overall,
    columns = "rows_conserved",
    value = TRUE
  )
})

testthat::test_that("works directly on read_admin_shares(example = TRUE)", {
  ex <- whep::read_admin_shares(example = TRUE)$shares
  res <- whep::diagnose_admin_treatment(ex)
  assert_atd_conserved(res)

  testthat::expect_equal(res$overall$n_rows, nrow(ex))
  testthat::expect_equal(res$overall$treatment_status, "populated")
  testthat::expect_equal(res$overall$n_stamp_agrees, nrow(ex))
  testthat::expect_equal(res$overall$n_stamp_conflicts, 0L)
  testthat::expect_equal(nrow(res$unclassified_sources), 0L)
})

testthat::test_that("handles missing, partial, populated, and invalid stamps", {
  base_df <- atd_fixture()

  no_tv <- dplyr::select(base_df, -"treatment_value")
  res_no_tv <- whep::diagnose_admin_treatment(no_tv)
  assert_atd_conserved(res_no_tv)
  testthat::expect_false(res_no_tv$overall$has_treatment_col)
  testthat::expect_equal(res_no_tv$overall$treatment_status, "missing_column")
  testthat::expect_true(all(
    res_no_tv$by_source$treatment_status == "missing_column"
  ))

  part_df <- base_df
  part_df$treatment_value <- c(
    "observed",
    "reconstructed",
    NA_character_,
    "estimated",
    "observed",
    NA_character_,
    "reconstructed",
    NA_character_
  )
  res_part <- whep::diagnose_admin_treatment(part_df)
  assert_atd_conserved(res_part)
  ov <- res_part$overall
  testthat::expect_equal(ov$treatment_status, "partial_na")
  testthat::expect_equal(ov$n_stamped_observed, 2L)
  testthat::expect_equal(ov$n_stamped_reconstructed, 2L)
  testthat::expect_equal(ov$n_stamped_na, 3L)
  testthat::expect_equal(ov$n_stamped_invalid, 1L)
  testthat::expect_equal(ov$prop_stamped_non_na, 5 / 8)
  # Row 1 (Japan observed==observed): agrees (1)
  # Row 2 (Spain reconstructed!=observed) + Row 5 (LatAm crop observed!=rec): conflicts (2)
  # Row 7 (LatAm lsk reconstructed vs rule unknown): stamp_only (1)
  # Row 3 (Aus NA vs observed) + Row 6 (LatAm crop NA vs rec): missing_cl (2)
  # Row 8 (LatAm lsk NA vs unknown): both_unknown (1)
  # Row 4 (France "estimated"): invalid (1)
  testthat::expect_equal(ov$n_stamp_agrees, 1L)
  testthat::expect_equal(ov$n_stamp_conflicts, 2L)
  testthat::expect_equal(ov$n_stamp_only, 1L)
  testthat::expect_equal(ov$n_stamp_missing_classified, 2L)
  testthat::expect_equal(ov$n_both_unknown, 1L)

  src_status <- stats::setNames(
    res_part$by_source$treatment_status,
    res_part$by_source$source
  )
  testthat::expect_equal(unname(src_status["admin-stats-japan"]), "populated")
  testthat::expect_equal(unname(src_status["admin-stats-australia"]), "all_na")
  testthat::expect_equal(unname(src_status["admin-stats-latam"]), "partial_na")
})

testthat::test_that("handles empty inputs with exact schemas and conservation", {
  proto <- whep::admin_shares_prototype()
  res_proto <- whep::diagnose_admin_treatment(proto)
  assert_atd_conserved(res_proto)
  testthat::expect_equal(res_proto$overall$n_rows, 0L)
  testthat::expect_equal(res_proto$overall$treatment_status, "empty")
  testthat::expect_true(res_proto$overall$has_treatment_col)
  testthat::expect_equal(res_proto$overall$n_units, 0L)
  testthat::expect_equal(res_proto$overall$n_rows_shares_only, 0L)
  testthat::expect_true(is.na(res_proto$overall$prop_stamped_non_na))
  testthat::expect_equal(nrow(res_proto$by_source), 0L)
  testthat::expect_equal(nrow(res_proto$by_polity), 0L)
  testthat::expect_equal(nrow(res_proto$unclassified_sources), 0L)

  min_empty <- tibble::tibble(source = character(), year = integer())
  res_min <- whep::diagnose_admin_treatment(min_empty)
  assert_atd_conserved(res_min)
  testthat::expect_false(res_min$overall$has_treatment_col)
  testthat::expect_equal(res_min$overall$polity_key_col, "none")
  testthat::expect_true(is.na(res_min$overall$n_units))
  testthat::expect_true(is.na(res_min$overall$n_rows_shares_only))
})

testthat::test_that("Eurostat and JRC flags refine observed baseline when enabled", {
  tier1 <- tibble::tribble(
    ~polity_code,     ~year, ~source,                 ~value, ~value_flag,
    ~calculated_value, ~calculated_region, ~calculated_crop,
    "FRA-1919-2025",  2020L, "Eurostat_apro_cpshr",   100,    NA_character_,
    NA,                NA,                 NA,
    "FRA-1919-2025",  2020L, "Eurostat_apro_cpshr",   120,    "e",
    NA,                NA,                 NA,
    "FRA-1919-2025",  2020L, "Eurostat_apro_cpshr",   130,    "fp|C",
    NA,                NA,                 NA,
    "FRA-1919-2025",  2020L, "Eurostat_apro_cpshr",   140,    "p|e",
    NA,                NA,                 NA,
    "DEU-1990-2025",  2021L, "JRC_subnational_crops", 500,    NA_character_,
    FALSE,             FALSE,              FALSE,
    "DEU-1990-2025",  2021L, "JRC_subnational_crops", 510,    NA_character_,
    TRUE,              FALSE,              FALSE,
    "DEU-1990-2025",  2021L, "JRC_subnational_crops", 520,    "calculated_crop|coherence_apy_failed",
    FALSE,             FALSE,              FALSE,
    "USA-1959-2025",  2022L, "USDA_NASS",             900,    NA_character_,
    NA,                NA,                 NA
  )

  with_flags <- whep::diagnose_admin_treatment(tier1, use_value_flags = TRUE)
  assert_atd_conserved(with_flags)
  testthat::expect_equal(with_flags$overall$polity_key_col, "polity_code")
  # Eurostat: NA & "p|e" observed (2), "e" & "fp|C" reconstructed (2)
  # JRC: clean observed (1), calculated_value TRUE & calculated_crop flag reconstructed (2)
  # USDA_NASS: observed (1)
  testthat::expect_equal(with_flags$overall$n_classified_observed, 4L)
  testthat::expect_equal(with_flags$overall$n_classified_reconstructed, 4L)
  testthat::expect_equal(with_flags$overall$n_classified_unknown, 0L)

  no_flags <- whep::diagnose_admin_treatment(tier1, use_value_flags = FALSE)
  assert_atd_conserved(no_flags)
  testthat::expect_equal(no_flags$overall$n_classified_observed, 8L)
  testthat::expect_equal(no_flags$overall$n_classified_reconstructed, 0L)
})

testthat::test_that("row-level lane resolves mixed LatAm livestock and flags unknown lanes", {
  lane_df <- tibble::tribble(
    ~area_code, ~year, ~source,             ~species_group, ~lane,
    19L,        2000L, "admin-stats-latam", "cattle_dairy", "observational",
    19L,        2001L, "admin-stats-latam", "cattle_dairy", "legacy_balanced",
    19L,        2002L, "admin-stats-latam", "cattle_dairy", "custom_experimental",
    19L,        2003L, "admin-stats-latam", "cattle_dairy", NA_character_
  )
  res <- whep::diagnose_admin_treatment(lane_df)
  assert_atd_conserved(res)

  testthat::expect_equal(res$overall$n_classified_observed, 1L)
  testthat::expect_equal(res$overall$n_classified_reconstructed, 1L)
  testthat::expect_equal(res$overall$n_classified_unknown, 2L)
  testthat::expect_setequal(
    res$unclassified_sources$unclassified_reason,
    c("unrecognised_lane", "rule_marked_unknown")
  )
})

testthat::test_that("custom rules override defaults, domain slices, and unknown sources", {
  df <- dplyr::bind_rows(
    atd_fixture(),
    tibble::tibble(
      area_code = c(99L, 110L, NA_integer_),
      level_polity_code = NA_character_,
      source_native_id = c("X-1", "JPN-01", "UNK-1"),
      year = c(2010L, 2011L, 2012L),
      tier = c(3L, 2L, 3L),
      source = c("CUSTOM_TIER3_PANEL", "  ADMIN-STATS-JAPAN  ", NA_character_),
      species_group = NA_character_,
      indicator_used = "area_harvested",
      value = c(100, 200, 300),
      share = NA_real_,
      treatment_value = NA_character_,
      value_flag = NA_character_
    )
  )

  # Default: CUSTOM_TIER3_PANEL -> not_in_rules; NA source -> missing_source;
  # LatAm livestock -> rule_marked_unknown; padded Japan matches default.
  def_res <- whep::diagnose_admin_treatment(df)
  assert_atd_conserved(def_res)
  testthat::expect_equal(def_res$overall$n_classified_observed, 5L)
  testthat::expect_equal(def_res$overall$n_classified_reconstructed, 2L)
  testthat::expect_equal(def_res$overall$n_classified_unknown, 4L)
  testthat::expect_setequal(
    def_res$unclassified_sources$unclassified_reason,
    c("rule_marked_unknown", "not_in_rules", "missing_source")
  )

  # 2-column override: LatAm -> all reconstructed, CUSTOM_TIER3_PANEL -> observed
  ov_rules <- tibble::tribble(
    ~source,               ~treatment_class,
    "admin-stats-latam",   "reconstructed",
    "CUSTOM_TIER3_PANEL",  "observed"
  )
  ov_res <- whep::diagnose_admin_treatment(df, rules = ov_rules)
  assert_atd_conserved(ov_res)
  testthat::expect_equal(ov_res$overall$n_classified_observed, 6L)
  testthat::expect_equal(ov_res$overall$n_classified_reconstructed, 4L)
  testthat::expect_equal(ov_res$overall$n_classified_unknown, 1L)
  testthat::expect_equal(
    ov_res$unclassified_sources$unclassified_reason,
    "missing_source"
  )
  latam_rule <- dplyr::filter(ov_res$rules, .data$source == "admin-stats-latam")
  testthat::expect_equal(nrow(latam_rule), 1L)
  testthat::expect_equal(latam_rule$domain, "all")
  testthat::expect_equal(latam_rule$rule_origin, "user_override")

  # Domain-specific override: only Australia livestock -> unknown; LatAm livestock -> observed
  dom_rules <- tibble::tribble(
    ~source,                 ~domain,     ~treatment_class, ~rule_basis,
    "admin-stats-australia", "livestock", "unknown",        "Audit check",
    "admin-stats-latam",     "livestock", "observed",       "Supplied observational"
  )
  dom_res <- whep::diagnose_admin_treatment(atd_fixture(), rules = dom_rules)
  assert_atd_conserved(dom_res)
  testthat::expect_equal(dom_res$overall$n_classified_observed, 5L)
  testthat::expect_equal(dom_res$overall$n_classified_reconstructed, 2L)
  testthat::expect_equal(dom_res$overall$n_classified_unknown, 1L)
  testthat::expect_equal(
    dom_res$unclassified_sources$source,
    "admin-stats-australia"
  )
  testthat::expect_equal(dom_res$unclassified_sources$rule_basis, "Audit check")

  # 0-row valid rules table keeps defaults intact
  empty_rules <- tibble::tibble(
    source = character(),
    treatment_class = character()
  )
  eq_res <- whep::diagnose_admin_treatment(atd_fixture(), rules = empty_rules)
  testthat::expect_identical(
    eq_res$overall,
    whep::diagnose_admin_treatment(atd_fixture())$overall
  )
})

testthat::test_that("handles missing polity columns, NA polities, and all-NA years", {
  min_df <- tibble::tibble(
    source = c("admin-stats-japan", "admin-stats-latam"),
    year = c(NA_integer_, NA_integer_)
  )
  res <- whep::diagnose_admin_treatment(min_df)
  assert_atd_conserved(res)
  testthat::expect_equal(res$overall$polity_key_col, "none")
  testthat::expect_equal(res$overall$n_polities, 0L)
  testthat::expect_equal(res$overall$n_polity_years, 0L)
  testthat::expect_true(is.na(res$overall$year_min))
  testthat::expect_true(is.na(res$overall$year_max))
  testthat::expect_equal(nrow(res$by_polity), 1L)
  testthat::expect_true(is.na(res$by_polity$polity_key))
  testthat::expect_equal(res$by_polity$n_rows, 2L)

  # All-NA polity_code falls through to populated area_code; partial NA kept
  mix_pol <- tibble::tibble(
    polity_code = c(NA_character_, NA_character_),
    area_code = c(110L, NA_integer_),
    source = c("admin-stats-japan", "admin-stats-japan"),
    year = c(2000L, 2001L)
  )
  res_mix <- whep::diagnose_admin_treatment(mix_pol)
  assert_atd_conserved(res_mix)
  testthat::expect_equal(res_mix$overall$polity_key_col, "area_code")
  testthat::expect_equal(res_mix$overall$n_polities, 1L)
  testthat::expect_equal(nrow(res_mix$by_polity), 2L)
})

testthat::test_that("aborts with explicit error classes on invalid inputs", {
  testthat::expect_error(
    whep::diagnose_admin_treatment(list(source = "a", year = 2000L)),
    class = "whep_error_admin_treat_input"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(atd_fixture(), use_value_flags = NA),
    class = "whep_error_admin_treat_arg"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(atd_fixture(), use_value_flags = "yes"),
    class = "whep_error_admin_treat_arg"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(tibble::tibble(year = 2000L)),
    class = "whep_error_admin_treat_schema"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(tibble::tibble(source = 1L, year = 2000L)),
    class = "whep_error_admin_treat_schema"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(tibble::tibble(source = "a", year = "2000")),
    class = "whep_error_admin_treat_schema"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      tibble::tibble(source = "a", year = 2000L, treatment_value = 1L)
    ),
    class = "whep_error_admin_treat_schema"
  )

  testthat::expect_error(
    whep::diagnose_admin_treatment(atd_fixture(), rules = "bad"),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      atd_fixture(),
      rules = tibble::tibble(source = "x")
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      atd_fixture(),
      rules = tibble::tibble(source = "", treatment_class = "observed")
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      atd_fixture(),
      rules = tibble::tibble(source = "x", treatment_class = "estimated")
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      atd_fixture(),
      rules = tibble::tibble(
        source = "x",
        domain = "fish",
        treatment_class = "observed"
      )
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      atd_fixture(),
      rules = tibble::tibble(
        source = c("admin-stats-latam", " ADMIN-STATS-LATAM "),
        treatment_class = c("observed", "reconstructed")
      )
    ),
    class = "whep_error_admin_treat_rules"
  )
})

testthat::test_that("caller data.table inputs are never mutated in place", {
  dt_in <- data.table::as.data.table(atd_fixture())
  dt_snap <- data.table::copy(dt_in)
  dt_addr <- data.table::address(dt_in)

  rules_dt <- data.table::data.table(
    source = "admin-stats-latam",
    treatment_class = "reconstructed"
  )
  rules_snap <- data.table::copy(rules_dt)
  rules_addr <- data.table::address(rules_dt)

  res <- whep::diagnose_admin_treatment(dt_in, rules = rules_dt)
  assert_atd_conserved(res)

  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_identical(data.table::address(dt_in), dt_addr)
  testthat::expect_identical(rules_dt, rules_snap)
  testthat::expect_identical(data.table::address(rules_dt), rules_addr)
})

testthat::test_that("preserves whep_carry_access provenance across all outputs", {
  pub_df <- atd_fixture()
  pub_res <- whep::diagnose_admin_treatment(pub_df)
  testthat::expect_equal(whep::whep_data_access(pub_res), "unknown")
  for (el in pub_res) {
    testthat::expect_equal(whep::whep_data_access(el), "unknown")
    testthat::expect_false(inherits(el, "whep_restricted_tbl"))
  }

  res_df <- whep::whep_carry_access(
    dplyr::mutate(pub_df, data_access = "restricted")
  )
  res_out <- whep::diagnose_admin_treatment(res_df)
  testthat::expect_equal(whep::whep_data_access(res_out), "restricted")
  for (el in res_out) {
    testthat::expect_equal(whep::whep_data_access(el), "restricted")
    testthat::expect_s3_class(el, "whep_restricted_tbl")
  }

  # Restricted empty input also carries provenance on all tables
  res_empty <- whep::whep_carry_access(
    whep::admin_shares_prototype(),
    res_df
  )
  testthat::expect_equal(whep::whep_data_access(res_empty), "restricted")
  res_empty_out <- whep::diagnose_admin_treatment(res_empty)
  testthat::expect_equal(whep::whep_data_access(res_empty_out), "restricted")
  for (el in res_empty_out) {
    testthat::expect_equal(whep::whep_data_access(el), "restricted")
  }

  # Restricted rules table with public admin_shares propagates provenance
  res_rules <- whep::whep_carry_access(
    tibble::tibble(
      source = "admin-stats-latam",
      treatment_class = "reconstructed",
      data_access = "restricted"
    )
  )
  res_from_rules <- whep::diagnose_admin_treatment(pub_df, rules = res_rules)
  testthat::expect_equal(whep::whep_data_access(res_from_rules), "restricted")
  for (el in res_from_rules) {
    testthat::expect_equal(whep::whep_data_access(el), "restricted")
  }
})

testthat::test_that("classification precedence enforces missing_source > rules > lane > defaults", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~source,              ~lane,
    "ESP-1800-2025", 2000L, "",                   "observational",
    "ESP-1800-2025", 2001L, "   ",                "observational",
    "ESP-1800-2025", 2002L, NA_character_,        "legacy_balanced",
    "BOL-1900-2025", 2003L, "admin-stats-latam",  "observational",
    "BOL-1900-2025", 2004L, "UNLISTED_SRC",       "  Observational  ",
    "BOL-1900-2025", 2005L, "UNLISTED_SRC",       "balanced",
    "BOL-1900-2025", 2006L, "UNLISTED_SRC",       "interpolated",
    "BOL-1900-2025", 2007L, "UNLISTED_SRC",       "RECONSTRUCTED",
    "JPN-1952-2025", 2008L, "admin-stats-japan",  "   ",
    "JPN-1952-2025", 2009L, "admin-stats-japan",  "unlisted_lane"
  )

  # User rule overrides admin-stats-latam even when row carries lane == "observational".
  ov <- tibble::tribble(
    ~source,             ~treatment_class, ~rule_basis,
    "admin-stats-latam", "reconstructed",  ""
  )
  res <- whep::diagnose_admin_treatment(df, rules = ov)
  assert_atd_conserved(res)

  # Missing/empty/whitespace source (3 rows) + unlisted_lane on Japan (1 row) -> 4 unknown.
  # UNLISTED_SRC observational (1) + Japan blank lane falling to default (1) -> 2 observed.
  # LatAm user override beating lane (1) + UNLISTED_SRC 3 reconstructed lanes (3) -> 4 reconstructed.
  testthat::expect_equal(res$overall$n_classified_observed, 2L)
  testthat::expect_equal(res$overall$n_classified_reconstructed, 4L)
  testthat::expect_equal(res$overall$n_classified_unknown, 4L)
  testthat::expect_equal(res$overall$n_sources, 3L)

  # Empty rule_basis string in user override falls back to "user_override".
  latam_rule <- dplyr::filter(res$rules, .data$source == "admin-stats-latam")
  testthat::expect_equal(latam_rule$rule_basis, "user_override")

  # Unclassified breakdown distinguishes missing_source from unrecognised_lane.
  miss_n <- sum(
    res$unclassified_sources$n_rows[
      res$unclassified_sources$unclassified_reason == "missing_source"
    ]
  )
  lane_n <- sum(
    res$unclassified_sources$n_rows[
      res$unclassified_sources$unclassified_reason == "unrecognised_lane"
    ]
  )
  testthat::expect_equal(miss_n, 3L)
  testthat::expect_equal(lane_n, 1L)
})

testthat::test_that("Eurostat and JRC flag refinement covers all feeds, columns, and non-observed guard", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~source,                   ~value_flag,
    ~calculated_value, ~calculated_region, ~calculated_crop,
    "FRA-1919-2025", 2020L, "Eurostat_apro_cpnhr_h",   "f",
    NA,                NA,                 NA,
    "FRA-1919-2025", 2020L, "Eurostat_apro_mt_ls_r",   "be|C",
    NA,                NA,                 NA,
    "FRA-1919-2025", 2020L, "Eurostat_ef_lsk_poultry", "p|f",
    NA,                NA,                 NA,
    "FRA-1919-2025", 2020L, "Eurostat_apro_cpshr",     "bu",
    NA,                NA,                 NA,
    "DEU-1990-2025", 2021L, "JRC_subnational_crops",   NA_character_,
    FALSE,             TRUE,               FALSE,
    "DEU-1990-2025", 2021L, "JRC_subnational_crops",   NA_character_,
    FALSE,             FALSE,              TRUE,
    "DEU-1990-2025", 2021L, "JRC_subnational_crops",   "foo|calculated_region|bar",
    FALSE,             FALSE,              FALSE,
    "DEU-1990-2025", 2021L, "JRC_subnational_crops",   "calculated_value",
    FALSE,             FALSE,              FALSE,
    "DEU-1990-2025", 2021L, "JRC_subnational_crops",   "not_calculated_value|calculated_crop_v2",
    FALSE,             FALSE,              FALSE,
    "BRA-1889-2025", 2020L, "IBGE_PAM",                "e",
    NA,                NA,                 NA,
    "BRA-1889-2025", 2020L, "IBGE_PPM",                "f",
    NA,                NA,                 NA
  )

  res <- whep::diagnose_admin_treatment(df, use_value_flags = TRUE)
  assert_atd_conserved(res)

  # Reconstructed (6): Eurostat cpnhr "f", mt_ls_r "be|C", JRC calc_region TRUE,
  # JRC calc_crop TRUE, JRC flag "foo|calculated_region|bar", JRC "calculated_value".
  # Observed (5): Eurostat poultry "p|f" (after pipe), cpshr "bu", JRC lookalike,
  # IBGE_PAM (not Eurostat), IBGE_PPM (not Eurostat).
  testthat::expect_equal(res$overall$n_classified_reconstructed, 6L)
  testthat::expect_equal(res$overall$n_classified_observed, 5L)
  testthat::expect_equal(res$overall$n_classified_unknown, 0L)

  # User rule marking a Eurostat source "unknown" must NOT be refined by e/f flags.
  unk_rule <- tibble::tribble(
    ~source,                 ~treatment_class,
    "Eurostat_apro_cpnhr_h", "unknown"
  )
  res_unk <- whep::diagnose_admin_treatment(
    df,
    rules = unk_rule,
    use_value_flags = TRUE
  )
  assert_atd_conserved(res_unk)
  testthat::expect_equal(res_unk$overall$n_classified_unknown, 1L)
  testthat::expect_equal(res_unk$overall$n_classified_reconstructed, 5L)
})

testthat::test_that("domain detection, shares-only modes, and polity/unit fallback chains work", {
  # Domain detection via quantity == "heads", indicator_used == "head_count",
  # and whitespace-only species_group staying "crop".
  dom_df <- tibble::tribble(
    ~reporting_polity_code, ~area_code, ~source_native_unit_id, ~year,
    ~source,             ~species_group, ~indicator_used, ~quantity, ~share,
    "BOL-1900-2025",        19L,        "U1",                   2020L,
    "admin-stats-latam", "   ",          "production",    "tonnes",  0.5,
    "BOL-1900-2025",        19L,        "U2",                   2020L,
    "admin-stats-latam", NA_character_,  "production",    "heads",   0.4,
    "BOL-1900-2025",        19L,        "U2",                   2021L,
    "admin-stats-latam", NA_character_,  "head_count",    NA,        NA_real_
  )
  res_dom <- whep::diagnose_admin_treatment(dom_df)
  assert_atd_conserved(res_dom)

  testthat::expect_equal(
    res_dom$overall$polity_key_col,
    "reporting_polity_code"
  )
  testthat::expect_equal(res_dom$overall$n_units, 2L)
  # Share-only schema (no `value` column): counts non-NA share rows (2 of 3).
  testthat::expect_equal(res_dom$overall$n_rows_shares_only, 2L)
  # 1 crop row (reconstructed), 2 livestock rows (unknown under LatAm defaults).
  testthat::expect_equal(res_dom$by_source$n_crop_rows, 1L)
  testthat::expect_equal(res_dom$by_source$n_livestock_rows, 2L)
  testthat::expect_equal(res_dom$overall$n_classified_reconstructed, 1L)
  testthat::expect_equal(res_dom$overall$n_classified_unknown, 2L)

  # Value-only schema (no `share` column) reports 0 shares-only rows.
  val_only <- tibble::tibble(
    level_polity_code = c("ESP-ES111", "ESP-ES112"),
    year = c(2000L, 2001L),
    source = c("admin-stats-spain-provinces", "admin-stats-spain-provinces"),
    value = c(100, NA_real_)
  )
  res_val <- whep::diagnose_admin_treatment(val_only)
  assert_atd_conserved(res_val)
  testthat::expect_equal(res_val$overall$polity_key_col, "level_polity_code")
  testthat::expect_equal(res_val$overall$n_units, 2L)
  testthat::expect_equal(res_val$overall$n_rows_shares_only, 0L)

  # All present polity & unit columns all-NA keep first present column name and 0 counts.
  all_na_keys <- tibble::tibble(
    polity_code = c(NA_character_, NA_character_),
    area_code = c(NA_integer_, NA_integer_),
    source_native_id = c(NA_character_, NA_character_),
    source_native_unit_id = c(NA_character_, NA_character_),
    year = c(NA, NA),
    source = c(NA, NA),
    treatment_value = c(NA, NA)
  )
  res_na <- whep::diagnose_admin_treatment(all_na_keys)
  assert_atd_conserved(res_na)
  testthat::expect_equal(res_na$overall$polity_key_col, "polity_code")
  testthat::expect_equal(res_na$overall$n_polities, 0L)
  testthat::expect_equal(res_na$overall$n_units, 0L)
  testthat::expect_equal(res_na$overall$n_sources, 0L)
  testthat::expect_true(is.na(res_na$by_polity$sources))
})

testthat::test_that("domain-specific and all-domain overrides compose cleanly", {
  # User supplies BOTH (CUSTOM, "all") and (CUSTOM, "crop") plus a crop-only
  # override on default-all admin-stats-japan.
  df <- tibble::tribble(
    ~polity_code,    ~year, ~source,             ~species_group, ~tier,
    "JPN-1952-2025", 2000L, "admin-stats-japan", NA_character_,  2L,
    "JPN-1952-2025", 2001L, "admin-stats-japan", "cattle_dairy", 3L,
    "ESP-1800-2025", 2000L, "CUSTOM_SRC",        NA_character_,  3L,
    "ESP-1800-2025", 2001L, "CUSTOM_SRC",        "pigs",         3L
  )
  rules <- tibble::tribble(
    ~source,             ~domain, ~treatment_class, ~rule_basis,
    "CUSTOM_SRC",        "all",   "observed",       NA_character_,
    "CUSTOM_SRC",        "crop",  "reconstructed",  "Crop slice reconstructed",
    "admin-stats-japan", "crop",  "reconstructed",  "Japan crop test override"
  )

  res <- whep::diagnose_admin_treatment(df, rules = rules)
  assert_atd_conserved(res)

  # Japan crop -> reconstructed (override), Japan livestock -> observed (default all).
  # CUSTOM crop -> reconstructed (specific), CUSTOM livestock -> observed (user all).
  testthat::expect_equal(res$overall$n_classified_observed, 2L)
  testthat::expect_equal(res$overall$n_classified_reconstructed, 2L)
  testthat::expect_equal(res$overall$n_classified_unknown, 0L)

  # Effective rules retain default (admin-stats-japan, all) alongside user crop override.
  jpn_rules <- dplyr::filter(res$rules, .data$source == "admin-stats-japan")
  testthat::expect_equal(nrow(jpn_rules), 2L)
  testthat::expect_setequal(jpn_rules$domain, c("all", "crop"))

  # by_source tier takes minimum non-NA tier; by_polity collapses sources alphabetically.
  jpn_src <- dplyr::filter(res$by_source, .data$source == "admin-stats-japan")
  testthat::expect_equal(jpn_src$tier, 2L)

  # Proportions sum strictly to 1 and stamp buckets conserve across by_source/by_polity.
  testthat::expect_equal(
    res$overall$prop_classified_observed +
      res$overall$prop_classified_reconstructed +
      res$overall$prop_classified_unknown,
    1,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(res$by_source$prop_total_rows),
    1,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(res$by_polity$prop_total_rows),
    1,
    tolerance = 1e-12
  )
})

testthat::test_that("by_polity source collapsing, populated invalid stamps, and remaining error arms", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~source,                        ~treatment_value,
    "FRA-1919-2025", 2000L, "Eurostat_apro_cpshr",          "observed",
    "FRA-1919-2025", 2001L, "admin-stats-france-livestock", "bogus_stamp"
  )
  res <- whep::diagnose_admin_treatment(df)
  assert_atd_conserved(res)

  # Zero NA stamps -> status "populated" even when an invalid stamp is present.
  testthat::expect_equal(res$overall$treatment_status, "populated")
  testthat::expect_equal(res$overall$n_stamped_invalid, 1L)
  testthat::expect_equal(res$overall$prop_stamped_non_na, 1)
  testthat::expect_equal(
    res$by_polity$sources,
    "Eurostat_apro_cpshr; admin-stats-france-livestock"
  )
  testthat::expect_equal(res$by_polity$n_sources, 2L)
  testthat::expect_equal(res$by_polity$n_years, 2L)

  # Full reconciliation conservation across by_source and by_polity.
  testthat::expect_equal(
    as.integer(sum(res$by_source$n_stamp_agrees)),
    res$overall$n_stamp_agrees
  )
  testthat::expect_equal(
    as.integer(sum(res$by_polity$n_stamp_agrees)),
    res$overall$n_stamp_agrees
  )
  testthat::expect_equal(
    as.integer(sum(res$by_polity$n_stamped_invalid)),
    res$overall$n_stamped_invalid
  )

  # Additional validation error arms.
  testthat::expect_error(
    whep::diagnose_admin_treatment(df, use_value_flags = c(TRUE, FALSE)),
    class = "whep_error_admin_treat_arg"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(tibble::tibble(source = "a")),
    class = "whep_error_admin_treat_schema"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      df,
      rules = tibble::tibble(treatment_class = "observed")
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      df,
      rules = tibble::tibble(source = "   ", treatment_class = "observed")
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      df,
      rules = tibble::tibble(
        source = NA_character_,
        treatment_class = "observed"
      )
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      df,
      rules = tibble::tibble(source = "x", treatment_class = NA_character_)
    ),
    class = "whep_error_admin_treat_rules"
  )
  testthat::expect_error(
    whep::diagnose_admin_treatment(
      df,
      rules = tibble::tibble(
        source = "x",
        domain = NA_character_,
        treatment_class = "observed"
      )
    ),
    class = "whep_error_admin_treat_rules"
  )
})

testthat::test_that(".atd_flag_reconstructed handles character, factor, and numeric JRC flags without crashing", {
  # Single-row unparseable string previously poisoned `flagged` with NA and
  # crashed `if (any(flagged))` with "missing value where TRUE/FALSE needed".
  single_bogus <- tibble::tibble(
    polity_code = "DEU-1990-2025",
    year = 2021L,
    source = "JRC_subnational_crops",
    calculated_value = "bogus"
  )
  res_bogus <- whep::diagnose_admin_treatment(
    single_bogus,
    use_value_flags = TRUE
  )
  assert_atd_conserved(res_bogus)
  testthat::expect_equal(res_bogus$overall$n_classified_observed, 1L)
  testthat::expect_equal(res_bogus$overall$n_classified_reconstructed, 0L)

  # Mixed character tokens across all three JRC calculated_* columns.
  jrc_chr <- tibble::tribble(
    ~polity_code,    ~year, ~source,                 ~calculated_value, ~calculated_region, ~calculated_crop,
    "DEU-1990-2025", 2021L, "JRC_subnational_crops", "Yes",             "No",               "",
    "DEU-1990-2025", 2021L, "JRC_subnational_crops", "  true  ",        "false",            NA_character_,
    "DEU-1990-2025", 2021L, "JRC_subnational_crops", "0",               "1",                "no",
    "DEU-1990-2025", 2021L, "JRC_subnational_crops", "No",              "bogus",            "T",
    "DEU-1990-2025", 2021L, "JRC_subnational_crops", "No",              "false",            "0",
    "DEU-1990-2025", 2021L, "JRC_subnational_crops", "bogus",           "",                 NA_character_
  )
  res_chr <- testthat::expect_no_warning(
    whep::diagnose_admin_treatment(jrc_chr, use_value_flags = TRUE)
  )
  assert_atd_conserved(res_chr)
  # Rows 1-4 flagged reconstructed ("Yes", "true", "1", "T"); rows 5-6 observed.
  testthat::expect_equal(res_chr$overall$n_classified_reconstructed, 4L)
  testthat::expect_equal(res_chr$overall$n_classified_observed, 2L)

  # Factor and integer/numeric flag columns also work cleanly.
  jrc_num <- tibble::tibble(
    polity_code = rep("DEU-1990-2025", 3L),
    year = 2020L:2022L,
    source = rep("JRC_subnational_crops", 3L),
    calculated_value = factor(c("Yes", "No", "maybe")),
    calculated_region = c(0L, 1L, NA_integer_)
  )
  res_num <- testthat::expect_no_warning(
    whep::diagnose_admin_treatment(jrc_num, use_value_flags = TRUE)
  )
  assert_atd_conserved(res_num)
  testthat::expect_equal(res_num$overall$n_classified_reconstructed, 2L)
  testthat::expect_equal(res_num$overall$n_classified_observed, 1L)
})

testthat::test_that(".atd_count_pairs rejects blank and whitespace character keys consistently with .atd_count_non_na", {
  # Direct helper checks on character-int and character-character pairs.
  testthat::expect_identical(
    whep:::.atd_count_pairs(
      c("", "   ", NA_character_),
      c(2000L, 2001L, 2002L)
    ),
    0L
  )
  testthat::expect_identical(
    whep:::.atd_count_pairs(
      c("JPN-1952-2025", "JPN-1952-2025", "   "),
      c("2000", "   ", "2001")
    ),
    1L
  )

  # End-to-end invariant: n_polities == 0 => n_polity_years == 0 (and reconstructed == 0).
  blank_pol <- tibble::tribble(
    ~polity_code, ~year, ~source,
    "",           2000L, "admin-stats-latam",
    "   ",        2001L, "admin-stats-latam",
    NA_character_,2002L, "admin-stats-japan"
  )
  res_blank <- whep::diagnose_admin_treatment(blank_pol)
  assert_atd_conserved(res_blank)
  testthat::expect_identical(res_blank$overall$n_polities, 0L)
  testthat::expect_identical(res_blank$overall$n_polity_years, 0L)
  testthat::expect_identical(res_blank$overall$n_polity_years_reconstructed, 0L)
  testthat::expect_true(all(res_blank$by_source$n_polities == 0L))
  testthat::expect_true(all(res_blank$by_source$n_polity_years == 0L))

  # Mixed real and blank polity_code counts only the real polity-year pair.
  mix_pol <- tibble::tribble(
    ~polity_code,    ~year, ~source,
    "JPN-1952-2025", 2000L, "admin-stats-japan",
    "",              2000L, "admin-stats-japan",
    "   ",           2001L, "admin-stats-japan"
  )
  res_mix <- whep::diagnose_admin_treatment(mix_pol)
  assert_atd_conserved(res_mix)
  testthat::expect_identical(res_mix$overall$n_polities, 1L)
  testthat::expect_identical(res_mix$overall$n_polity_years, 1L)
  testthat::expect_identical(res_mix$by_source$n_polities, 1L)
  testthat::expect_identical(res_mix$by_source$n_polity_years, 1L)
})
