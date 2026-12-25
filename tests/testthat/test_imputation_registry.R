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

testthat::test_that("custom CSV readers sort, filter, parse flags, and keep zeros", {
  tf <- tempfile(fileext = ".csv")
  on.exit(unlink(tf), add = TRUE)

  # .reg_parse_logical() handles empty, case-insensitive, numeric, and NA inputs
  testthat::expect_identical(
    whep:::.reg_parse_logical(character(0L)),
    logical(0L)
  )
  testthat::expect_identical(
    whep:::.reg_parse_logical(
      c("TRUE", "t", "1", "FALSE", "f", "0", "yes", NA_character_)
    ),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, NA, NA)
  )

  # read_imputation_methods() parses custom logical flags and 0-row CSVs
  writeLines(
    c(
      paste(
        "source,method_id,method_class,estimation_method,",
        "data_tier,is_observed,reliability_class,notes",
        sep = ""
      ),
      "src_a,m1,observed,observed,Observed,1,official,note a",
      "src_b,m2,proxy,proxy_backcast,Imputed,0,imputed,note b",
      "src_c,m3,derived,derived,Imputed,F,estimated,note c"
    ),
    tf
  )
  m_custom <- read_imputation_methods(path = tf)
  testthat::expect_identical(m_custom$is_observed, c(TRUE, FALSE, FALSE))
  testthat::expect_equal(nrow(m_custom), 3L)

  writeLines(
    paste(
      "source,method_id,method_class,estimation_method,",
      "data_tier,is_observed,reliability_class,notes",
      sep = ""
    ),
    tf
  )
  m_zero <- read_imputation_methods(path = tf)
  testthat::expect_equal(nrow(m_zero), 0L)
  testthat::expect_type(m_zero$is_observed, "logical")

  # read_imputation_catalogue() sorts by priority, then method_id, NA last
  writeLines(
    c(
      paste(
        "method_id,method_family,whep_function,implementation_status,",
        "domains,gap_regimes,required_covariates,native_uncertainty,",
        "preserves_nonnegativity,polity_aware,default_priority,reference",
        sep = ""
      ),
      "z_meth,proxy,fn_z,available,cbs,interior,none,T,1,TRUE,2,ref z",
      "a_meth,proxy,fn_a,planned,cbs,interior,none,F,0,FALSE,2,ref a",
      "na_prio,baseline,fn_n,NA,cbs,interior,none,FALSE,TRUE,TRUE,NA,ref n",
      "first_m,donor,fn_1,available,cbs,interior,none,TRUE,TRUE,TRUE,1,ref 1"
    ),
    tf
  )
  c_all <- read_imputation_catalogue(path = tf)
  testthat::expect_identical(
    c_all$method_id,
    c("first_m", "a_meth", "z_meth", "na_prio")
  )
  testthat::expect_identical(
    c_all$native_uncertainty,
    c(TRUE, FALSE, TRUE, FALSE)
  )
  c_avail <- read_imputation_catalogue(path = tf, only_available = TRUE)
  testthat::expect_identical(c_avail$method_id, c("first_m", "z_meth"))

  # read_flag_reliability() handles 0, negative, Inf, NA, non-numeric, blank ""
  writeLines(
    c(
      "flag,obs_sd_log,tier,basis",
      '"",0.05,official,blank official',
      "Z,0,official,zero sd",
      "N,-0.1,estimated,neg sd",
      "I,Inf,imputed,inf sd",
      "B,not_a_num,imputed,bad sd",
      "M,NA,missing,missing flag"
    ),
    tf
  )
  r_custom <- read_flag_reliability(path = tf)
  testthat::expect_identical(r_custom$flag[[1L]], "")
  testthat::expect_equal(
    r_custom$precision_weight[[1L]],
    400,
    tolerance = 1e-12
  )
  testthat::expect_true(all(is.na(r_custom$precision_weight[-1L])))

  # read_structural_zeros() preserves leading zeros and combines filters
  writeLines(
    c(
      paste(
        "rule_id,domain,polity_code,item_code_type,item_code,element,",
        "start_year,end_year,decision,rule_type,reason,",
        "evidence_source,verification_status",
        sep = ""
      ),
      paste(
        "R1,cbs,*,item_cbs_code,0075,seed,1900,2025,not_applicable,",
        "element_inapplicable,reason1,src1,verified_source",
        sep = ""
      ),
      paste(
        "R2,production,ISL-1800-2025,item_prod_code,0254,production,",
        "1900,2025,structural_zero,climate_impossible,reason2,src2,seed_rule",
        sep = ""
      )
    ),
    tf
  )
  sz_all <- read_structural_zeros(path = tf)
  testthat::expect_identical(sz_all$item_code, c("0075", "0254"))
  sz_both <- read_structural_zeros(
    path = tf,
    domain = c("cbs", "production"),
    decision = c("structural_zero", "structural_zero")
  )
  testthat::expect_identical(sz_both$rule_id, "R2")
  sz_none <- read_structural_zeros(path = tf, domain = "nonexistent")
  testthat::expect_equal(nrow(sz_none), 0L)
  testthat::expect_identical(names(sz_none), names(sz_all))
})

testthat::test_that("registry helpers reject invalid paths, filters, and types", {
  testthat::expect_error(whep:::.reg_resolve_path("", "flag_reliability.csv"))
  testthat::expect_error(
    whep:::.reg_resolve_path(c("a.csv", "b.csv"), "flag_reliability.csv")
  )
  testthat::expect_error(whep:::.reg_resolve_path(123, "flag_reliability.csv"))
  testthat::expect_error(
    whep:::.reg_resolve_path(NULL, "does_not_exist_registry_999.csv")
  )

  testthat::expect_error(read_imputation_catalogue(only_available = NA))
  testthat::expect_error(
    read_imputation_catalogue(only_available = c(TRUE, FALSE))
  )
  testthat::expect_error(read_structural_zeros(domain = NA_character_))
  testthat::expect_error(read_structural_zeros(domain = ""))
  testthat::expect_error(read_structural_zeros(domain = 1L))
  testthat::expect_error(read_structural_zeros(decision = character(0L)))
  testthat::expect_error(read_structural_zeros(decision = 1L))

  testthat::expect_error(validate_imputation_registries(strict = NA))
  testthat::expect_error(validate_imputation_registries(catalogue = 1L))
  testthat::expect_error(validate_imputation_registries(reliability = list()))
  testthat::expect_error(
    validate_imputation_registries(structural_zeros = "bad")
  )
})

testthat::test_that("validate_imputation_registries detects every method and catalogue defect", {
  m_ok <- read_imputation_methods()
  c_ok <- read_imputation_catalogue()
  r_ok <- read_flag_reliability()

  # Missing `source` column triggers both coverage and keys failures
  rep_no_src <- validate_imputation_registries(
    methods = dplyr::select(m_ok, -"source"),
    strict = FALSE
  )
  testthat::expect_equal(
    rep_no_src$status[rep_no_src$check == "source_flags_coverage"],
    "fail"
  )
  testthat::expect_equal(
    rep_no_src$status[rep_no_src$check == "methods_unique_keys"],
    "fail"
  )

  # Empty and duplicate source keys fail methods_unique_keys
  m_dup <- dplyr::bind_rows(m_ok, m_ok[1L, ])
  m_dup$source[[2L]] <- ""
  rep_dup <- validate_imputation_registries(methods = m_dup, strict = FALSE)
  testthat::expect_equal(
    rep_dup$status[rep_dup$check == "methods_unique_keys"],
    "fail"
  )

  # Missing vocab columns and invalid vocab entries fail methods_vocab_consistency
  rep_no_voc <- validate_imputation_registries(
    methods = dplyr::select(m_ok, -"method_class"),
    strict = FALSE
  )
  testthat::expect_equal(
    rep_no_voc$status[rep_no_voc$check == "methods_vocab_consistency"],
    "fail"
  )

  m_bad_voc <- m_ok
  m_bad_voc$method_class[[1L]] <- "bogus_class"
  m_bad_voc$estimation_method[[1L]] <- "bogus_est"
  m_bad_voc$data_tier[[1L]] <- "Unknown"
  m_bad_voc$is_observed[[1L]] <- NA
  rep_bvoc <- validate_imputation_registries(
    methods = m_bad_voc,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_bvoc$status[rep_bvoc$check == "methods_vocab_consistency"],
    "fail"
  )
  testthat::expect_match(
    rep_bvoc$detail[rep_bvoc$check == "methods_vocab_consistency"],
    "invalid method_class"
  )
  testthat::expect_match(
    rep_bvoc$detail[rep_bvoc$check == "methods_vocab_consistency"],
    "invalid estimation_method"
  )
  testthat::expect_match(
    rep_bvoc$detail[rep_bvoc$check == "methods_vocab_consistency"],
    "invalid data_tier"
  )

  # Reliability FK rejects "missing" tier and missing columns
  m_miss_fk <- m_ok
  m_miss_fk$reliability_class[[1L]] <- "missing"
  rep_mfk <- validate_imputation_registries(methods = m_miss_fk, strict = FALSE)
  testthat::expect_equal(
    rep_mfk$status[rep_mfk$check == "methods_reliability_fk"],
    "fail"
  )
  rep_no_tier <- validate_imputation_registries(
    reliability = dplyr::select(r_ok, -"tier"),
    strict = FALSE
  )
  testthat::expect_equal(
    rep_no_tier$status[rep_no_tier$check == "methods_reliability_fk"],
    "fail"
  )

  # Catalogue missing columns, non-integer/duplicate priority, invalid vocab
  rep_c_col <- validate_imputation_registries(
    catalogue = dplyr::select(c_ok, -"reference"),
    strict = FALSE
  )
  testthat::expect_equal(
    rep_c_col$status[rep_c_col$check == "catalogue_unique_keys"],
    "fail"
  )
  testthat::expect_equal(
    rep_c_col$status[rep_c_col$check == "catalogue_vocab_valid"],
    "fail"
  )

  c_bad_prio <- c_ok
  c_bad_prio$default_priority <- as.numeric(c_bad_prio$default_priority)
  c_bad_prio$default_priority[[1L]] <- 1.5
  rep_cp <- validate_imputation_registries(
    catalogue = c_bad_prio,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_cp$status[rep_cp$check == "catalogue_unique_keys"],
    "fail"
  )

  c_bad_voc <- c_ok
  c_bad_voc$method_family[[1L]] <- "bogus_family"
  c_bad_voc$implementation_status[[1L]] <- "retired"
  c_bad_voc$gap_regimes[[1L]] <- "interior;bad_regime"
  c_bad_voc$native_uncertainty[[1L]] <- NA
  c_bad_voc$reference[[1L]] <- ""
  rep_cv <- validate_imputation_registries(
    catalogue = c_bad_voc,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_cv$status[rep_cv$check == "catalogue_vocab_valid"],
    "fail"
  )
  det_cv <- rep_cv$detail[rep_cv$check == "catalogue_vocab_valid"]
  testthat::expect_match(det_cv, "invalid method_family")
  testthat::expect_match(det_cv, "invalid implementation_status")
  testthat::expect_match(det_cv, "invalid gap_regimes")
  testthat::expect_match(det_cv, "missing logical capability flags")
  testthat::expect_match(det_cv, "missing or empty reference field")
})

testthat::test_that("validate_imputation_registries detects every reliability and sz defect", {
  r_ok <- read_flag_reliability()
  sz_ok <- read_structural_zeros()

  # Reliability missing columns, NA/dup flag, extra flag, tier/basis divergence
  rep_r_col <- validate_imputation_registries(
    reliability = dplyr::select(r_ok, -"obs_sd_log"),
    strict = FALSE
  )
  testthat::expect_equal(
    rep_r_col$status[rep_r_col$check == "reliability_matches_default"],
    "fail"
  )
  testthat::expect_equal(
    rep_r_col$status[rep_r_col$check == "reliability_sd_monotonic"],
    "fail"
  )

  r_dup <- dplyr::bind_rows(r_ok, r_ok[1L, ])
  rep_r_dup <- validate_imputation_registries(
    reliability = r_dup,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_r_dup$status[rep_r_dup$check == "reliability_matches_default"],
    "fail"
  )

  r_extra <- dplyr::bind_rows(
    r_ok,
    tibble::tibble(
      flag = "EXTRA_Z",
      obs_sd_log = 0.03,
      tier = "official",
      basis = "extra",
      precision_weight = 1 / (0.03^2)
    )
  )
  rep_r_ext <- validate_imputation_registries(
    reliability = r_extra,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_r_ext$status[rep_r_ext$check == "reliability_matches_default"],
    "fail"
  )

  r_basis <- r_ok
  r_basis$basis[[1L]] <- "changed basis"
  rep_r_bas <- validate_imputation_registries(
    reliability = r_basis,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_r_bas$status[rep_r_bas$check == "reliability_matches_default"],
    "fail"
  )
  testthat::expect_equal(
    rep_r_bas$status[rep_r_bas$check == "reliability_sd_monotonic"],
    "pass"
  )

  # Reliability monotonicity: missing tier with finite SD, wrong weight, no weight
  r_miss_sd <- r_ok
  miss_idx <- which(r_miss_sd$tier == "missing")
  r_miss_sd$obs_sd_log[miss_idx] <- 0.5
  rep_rm <- validate_imputation_registries(
    reliability = r_miss_sd,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_rm$status[rep_rm$check == "reliability_sd_monotonic"],
    "fail"
  )

  r_bad_w <- r_ok
  r_bad_w$precision_weight[[1L]] <- 12345
  rep_rw <- validate_imputation_registries(
    reliability = r_bad_w,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_rw$status[rep_rw$check == "reliability_sd_monotonic"],
    "fail"
  )

  rep_no_w <- validate_imputation_registries(
    reliability = dplyr::select(r_ok, -"precision_weight"),
    strict = FALSE
  )
  testthat::expect_true(all(rep_no_w$status == "pass"))

  # Structural zeros: missing columns, duplicate composite key, bad status/text
  rep_sz_col <- validate_imputation_registries(
    structural_zeros = dplyr::select(sz_ok, -"polity_code"),
    strict = FALSE
  )
  testthat::expect_equal(
    rep_sz_col$status[rep_sz_col$check == "structural_zeros_unique"],
    "fail"
  )
  testthat::expect_equal(
    rep_sz_col$status[rep_sz_col$check == "structural_zeros_refs"],
    "fail"
  )

  sz_dup_key <- dplyr::bind_rows(
    sz_ok,
    dplyr::mutate(sz_ok[1L, ], rule_id = "SZ_DUP_999")
  )
  sz_dup_key$decision[[2L]] <- "bad_decision"
  sz_dup_key$verification_status[[3L]] <- "unverified"
  sz_dup_key$reason[[4L]] <- ""
  rep_sz_u <- validate_imputation_registries(
    structural_zeros = sz_dup_key,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_sz_u$status[rep_sz_u$check == "structural_zeros_unique"],
    "fail"
  )
  det_sz_u <- rep_sz_u$detail[rep_sz_u$check == "structural_zeros_unique"]
  testthat::expect_match(det_sz_u, "duplicate polity-item-element-year")
  testthat::expect_match(det_sz_u, "invalid decision")
  testthat::expect_match(det_sz_u, "invalid verification_status")
  testthat::expect_match(det_sz_u, "empty reason")

  # Structural zeros refs: invalid item_code_type, bad prod code, bad cbs code
  sz_bad_ref <- sz_ok
  prod_i <- which(sz_bad_ref$item_code_type == "item_prod_code")[[1L]]
  cbs_i <- which(sz_bad_ref$item_code_type == "item_cbs_code")[[1L]]
  other_i <- setdiff(seq_len(nrow(sz_bad_ref)), c(prod_i, cbs_i))[[1L]]
  sz_bad_ref$item_code[[prod_i]] <- "999999"
  sz_bad_ref$item_code[[cbs_i]] <- "888888"
  sz_bad_ref$item_code_type[[other_i]] <- "item_bogus_code"
  rep_sz_r <- validate_imputation_registries(
    structural_zeros = sz_bad_ref,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_sz_r$status[rep_sz_r$check == "structural_zeros_refs"],
    "fail"
  )
  det_sz_r <- rep_sz_r$detail[rep_sz_r$check == "structural_zeros_refs"]
  testthat::expect_match(det_sz_r, "invalid item_code_type")
  testthat::expect_match(det_sz_r, "unknown item_prod_code")
  testthat::expect_match(det_sz_r, "unknown item_cbs_code")

  # Strict mode aggregates failures across multiple registries and DT inputs stay intact
  dt_c <- data.table::as.data.table(read_imputation_catalogue())
  dt_r <- data.table::as.data.table(r_ok)
  dt_s <- data.table::as.data.table(sz_ok)
  snap_c <- serialize(dt_c, NULL)
  snap_r <- serialize(dt_r, NULL)
  snap_s <- serialize(dt_s, NULL)
  rep_dt <- validate_imputation_registries(
    catalogue = dt_c,
    reliability = dt_r,
    structural_zeros = dt_s
  )
  testthat::expect_true(all(rep_dt$status == "pass"))
  testthat::expect_identical(serialize(dt_c, NULL), snap_c)
  testthat::expect_identical(serialize(dt_r, NULL), snap_r)
  testthat::expect_identical(serialize(dt_s, NULL), snap_s)

  testthat::expect_error(
    validate_imputation_registries(
      reliability = r_bad_w,
      structural_zeros = sz_bad_ref,
      strict = TRUE
    ),
    class = "whep_registry_validation_error"
  )
})

testthat::test_that("validate_imputation_registries handles NA data_tier cleanly without crashing", {
  m_ok <- whep::read_imputation_methods()

  # NA data_tier on an observed row must record a validation failure, not crash
  m_na_obs <- m_ok
  obs_i <- which(m_na_obs$is_observed)[[1L]]
  m_na_obs$data_tier[[obs_i]] <- NA_character_
  rep_obs <- whep::validate_imputation_registries(
    methods = m_na_obs,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_obs$status[rep_obs$check == "methods_vocab_consistency"],
    "fail"
  )
  det_obs <- rep_obs$detail[rep_obs$check == "methods_vocab_consistency"]
  testthat::expect_match(det_obs, "invalid data_tier")
  testthat::expect_match(det_obs, "is_observed disagrees")

  testthat::expect_error(
    whep::validate_imputation_registries(methods = m_na_obs, strict = TRUE),
    class = "whep_registry_validation_error"
  )

  # NA data_tier on an imputed row (is_observed == FALSE) must also fail cleanly
  m_na_imp <- m_ok
  imp_i <- which(!m_na_imp$is_observed)[[1L]]
  m_na_imp$data_tier[[imp_i]] <- NA_character_
  rep_imp <- whep::validate_imputation_registries(
    methods = m_na_imp,
    strict = FALSE
  )
  testthat::expect_equal(
    rep_imp$status[rep_imp$check == "methods_vocab_consistency"],
    "fail"
  )
  det_imp <- rep_imp$detail[rep_imp$check == "methods_vocab_consistency"]
  testthat::expect_match(det_imp, "invalid data_tier")
  testthat::expect_match(det_imp, "is_observed disagrees")
})
