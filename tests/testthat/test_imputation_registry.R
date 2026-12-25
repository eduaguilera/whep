# Offline tests for WHEP imputation registries (inst/extdata/*.csv)

testthat::test_that("imputation_methods maps every label in source_flags.csv", {
  src_flags <- readr::read_csv(
    system.file("extdata", "source_flags.csv", package = "whep"),
    show_col_types = FALSE,
    progress = FALSE
  )
  methods <- read_imputation_methods()

  testthat::expect_s3_class(methods, "tbl_df")
  testthat::expect_named(
    methods,
    c(
      "source",
      "method_id",
      "method_class",
      "estimation_method",
      "data_tier",
      "is_observed",
      "reliability_class",
      "notes"
    )
  )
  testthat::expect_equal(nrow(src_flags), 27L)
  testthat::expect_equal(anyDuplicated(methods$source), 0L)
  testthat::expect_equal(
    setdiff(src_flags$source, methods$source),
    character(0)
  )
  testthat::expect_setequal(methods$source, src_flags$source)
  testthat::expect_equal(methods$is_observed, methods$data_tier == "Observed")

  obs_sources <- c(
    "FAOSTAT_prod",
    "EuropeAgriDB",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_CBS",
    "FAOSTAT_trade",
    "fishstat_trade"
  )
  testthat::expect_setequal(
    methods$source[methods$is_observed],
    obs_sources
  )
  testthat::expect_true(all(
    !methods$is_observed[!methods$source %in% obs_sources]
  ))

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_vals_not_null(methods, "source")
    pointblank::expect_col_vals_in_set(
      methods,
      "data_tier",
      c("Observed", "Imputed")
    )
    pointblank::expect_col_vals_in_set(
      methods,
      "method_class",
      c("observed", "derived", "spliced", "interpolated", "proxy", "ratio")
    )
  }
})

testthat::test_that("imputation_catalogue covers core methods and filters status", {
  cat_all <- read_imputation_catalogue()
  cat_avail <- read_imputation_catalogue(only_available = TRUE)

  testthat::expect_s3_class(cat_all, "tbl_df")
  required_ids <- c(
    "linear",
    "proxy_growth",
    "ssm_proxy",
    "ssm_peer",
    "ssm_local",
    "donor_share",
    "leave_open",
    "monotone_cubic",
    "kalman_llt",
    "temporal_disagg",
    "interp_log",
    "carry_last"
  )
  testthat::expect_true(all(required_ids %in% cat_all$method_id))
  testthat::expect_equal(anyDuplicated(cat_all$method_id), 0L)
  testthat::expect_true(all(diff(cat_all$default_priority) > 0))
  testthat::expect_true(all(cat_all$polity_aware))

  testthat::expect_true(all(cat_avail$implementation_status == "available"))
  testthat::expect_false("temporal_disagg" %in% cat_avail$method_id)
  testthat::expect_true(
    all(
      c(
        "linear",
        "proxy_growth",
        "ssm_proxy",
        "donor_share",
        "leave_open",
        "monotone_cubic",
        "kalman_llt"
      ) %in%
        cat_avail$method_id
    )
  )
})

testthat::test_that("flag_reliability.csv matches default_flag_reliability()", {
  rel <- read_flag_reliability()
  ref <- default_flag_reliability()

  testthat::expect_s3_class(rel, "tbl_df")
  testthat::expect_named(
    rel,
    c("flag", "obs_sd_log", "tier", "basis", "precision_weight")
  )
  testthat::expect_equal(nrow(rel), nrow(ref))
  testthat::expect_false(anyNA(rel$flag))
  testthat::expect_true("" %in% rel$flag)

  core <- rel[, c("flag", "obs_sd_log", "tier", "basis")]
  testthat::expect_equal(core, ref)

  finite_mask <- is.finite(rel$obs_sd_log) & rel$obs_sd_log > 0
  testthat::expect_equal(
    rel$precision_weight[finite_mask],
    1 / (rel$obs_sd_log[finite_mask]^2),
    tolerance = 1e-12
  )
  testthat::expect_true(all(is.na(rel$precision_weight[!finite_mask])))
})

testthat::test_that("structural_zeros.csv resolves polities, items, and filters", {
  sz_all <- read_structural_zeros()
  sz_prod <- read_structural_zeros(domain = "production")
  sz_na <- read_structural_zeros(decision = "not_applicable")

  testthat::expect_s3_class(sz_all, "tbl_df")
  testthat::expect_gt(nrow(sz_all), 0L)
  testthat::expect_true(all(sz_prod$domain == "production"))
  testthat::expect_true(all(sz_na$decision == "not_applicable"))
  testthat::expect_true(all(sz_all$start_year <= sz_all$end_year))

  # Verify real landlocked marine fish and sub-arctic tropical crop rules exist
  testthat::expect_true(
    any(
      sz_all$polity_code == "CHE-1800-2025" &
        sz_all$item_code == "2762" &
        sz_all$element == "production" &
        sz_all$decision == "structural_zero"
    )
  )
  testthat::expect_true(
    any(
      sz_all$polity_code == "ISL-1800-2025" &
        sz_all$item_code == "254" &
        sz_all$element == "production" &
        sz_all$decision == "structural_zero"
    )
  )

  # All non-wildcard polities exist in whep::polities
  non_wild <- setdiff(sz_all$polity_code, "*")
  testthat::expect_true(all(non_wild %in% whep::polities$polity_code))
})

testthat::test_that("validate_imputation_registries passes bundled registries", {
  report <- validate_imputation_registries()

  testthat::expect_s3_class(report, "tbl_df")
  testthat::expect_named(report, c("registry", "check", "status", "detail"))
  testthat::expect_equal(nrow(report), 10L)
  testthat::expect_true(all(report$status == "pass"))
})

testthat::test_that("validate_imputation_registries catches broken invariants", {
  methods_ok <- read_imputation_methods()
  cat_ok <- read_imputation_catalogue()
  rel_ok <- read_flag_reliability()
  sz_ok <- read_structural_zeros()

  # 1. Missing source_flags.csv label
  bad_methods <- methods_ok[-1L, ]
  testthat::expect_error(
    validate_imputation_registries(methods = bad_methods, strict = TRUE),
    class = "whep_registry_validation_error"
  )
  rep_m <- validate_imputation_registries(methods = bad_methods, strict = FALSE)
  testthat::expect_equal(
    rep_m$status[rep_m$check == "source_flags_coverage"],
    "fail"
  )

  # 2. Inconsistent is_observed and unknown reliability_class FK
  bad_vocab <- methods_ok
  bad_vocab$is_observed[[1L]] <- FALSE
  bad_vocab$reliability_class[[1L]] <- "nonexistent_tier"
  rep_v <- validate_imputation_registries(methods = bad_vocab, strict = FALSE)
  testthat::expect_equal(
    rep_v$status[rep_v$check == "methods_vocab_consistency"],
    "fail"
  )
  testthat::expect_equal(
    rep_v$status[rep_v$check == "methods_reliability_fk"],
    "fail"
  )

  # 3. Divergent flag_reliability SD
  bad_rel <- rel_ok
  bad_rel$obs_sd_log[[1L]] <- 0.99
  rep_r <- validate_imputation_registries(reliability = bad_rel, strict = FALSE)
  testthat::expect_equal(
    rep_r$status[rep_r$check == "reliability_matches_default"],
    "fail"
  )
  testthat::expect_equal(
    rep_r$status[rep_r$check == "reliability_sd_monotonic"],
    "fail"
  )

  # 4. Duplicate catalogue ID and invalid gap regime
  bad_cat <- cat_ok
  bad_cat$method_id[[2L]] <- bad_cat$method_id[[1L]]
  bad_cat$gap_regimes[[1L]] <- "bogus_regime"
  rep_c <- validate_imputation_registries(catalogue = bad_cat, strict = FALSE)
  testthat::expect_equal(
    rep_c$status[rep_c$check == "catalogue_unique_keys"],
    "fail"
  )
  testthat::expect_equal(
    rep_c$status[rep_c$check == "catalogue_vocab_valid"],
    "fail"
  )

  # 5. Unknown polity_code and inverted year span in structural_zeros
  bad_sz <- sz_ok
  bad_sz$polity_code[[1L]] <- "ZZZ-9999-9999"
  bad_sz$start_year[[1L]] <- 2030L
  bad_sz$end_year[[1L]] <- 2020L
  rep_s <- validate_imputation_registries(
    structural_zeros = bad_sz,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_s$status[rep_s$check == "structural_zeros_unique"],
    "fail"
  )
  testthat::expect_equal(
    rep_s$status[rep_s$check == "structural_zeros_refs"],
    "fail"
  )
})

testthat::test_that("registry readers validate paths and arguments cleanly", {
  wrong_csv <- system.file("extdata", "flag_reliability.csv", package = "whep")
  testthat::expect_error(
    read_imputation_methods(path = wrong_csv),
    class = "whep_registry_schema_error"
  )
  testthat::expect_error(
    read_imputation_catalogue(path = "definitely_does_not_exist_999.csv")
  )
  testthat::expect_error(read_imputation_catalogue(only_available = "yes"))
  testthat::expect_error(read_structural_zeros(domain = character(0)))
  testthat::expect_error(read_structural_zeros(decision = "invalid_decision"))
  testthat::expect_error(validate_imputation_registries(strict = "yes"))
  testthat::expect_error(validate_imputation_registries(methods = "not_a_df"))
})

testthat::test_that("registry readers handle 0-row CSVs, fresh custom paths, and DT inputs", {
  tf <- tempfile(fileext = ".csv")
  on.exit(unlink(tf), add = TRUE)

  # 0-row header-only flag_reliability CSV preserves typed empty columns.
  writeLines("flag,obs_sd_log,tier,basis", tf)
  rel0 <- read_flag_reliability(path = tf)
  testthat::expect_s3_class(rel0, "tbl_df")
  testthat::expect_equal(nrow(rel0), 0L)
  testthat::expect_type(rel0$flag, "character")
  testthat::expect_type(rel0$obs_sd_log, "double")
  testthat::expect_type(rel0$precision_weight, "double")

  # Overwriting a custom path is never served stale from cache.
  writeLines(c("flag,obs_sd_log,tier,basis", "A,0.05,official,test1"), tf)
  rel1 <- read_flag_reliability(path = tf)
  testthat::expect_equal(rel1$obs_sd_log, 0.05)

  writeLines(c("flag,obs_sd_log,tier,basis", "A,0.20,estimated,test2"), tf)
  rel2 <- read_flag_reliability(path = tf)
  testthat::expect_equal(rel2$obs_sd_log, 0.20)

  # 0-row imputation_catalogue CSV keeps exact column types.
  writeLines(
    paste(
      "method_id,method_family,whep_function,implementation_status,domains,",
      "gap_regimes,required_covariates,native_uncertainty,",
      "preserves_nonnegativity,polity_aware,default_priority,reference",
      sep = ""
    ),
    tf
  )
  cat0 <- read_imputation_catalogue(path = tf)
  testthat::expect_equal(nrow(cat0), 0L)
  testthat::expect_type(cat0$native_uncertainty, "logical")
  testthat::expect_type(cat0$default_priority, "integer")

  # validate_imputation_registries preserves caller data.table immutability.
  dt_m <- data.table::as.data.table(read_imputation_methods())
  snap_m <- serialize(dt_m, NULL)
  rep <- validate_imputation_registries(methods = dt_m)
  testthat::expect_identical(serialize(dt_m, NULL), snap_m)
  testthat::expect_true(all(rep$status == "pass"))
})
