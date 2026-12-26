# Offline regression tests for the core ground-truth validation scripts under
# `validation/`. `validation/` is `.Rbuildignore`d, so every test locates its
# script via `testthat::test_path("..", "..", "validation", ...)` and skips
# cleanly when run against an installed tarball.

.val_script_path <- function(name) {
  p <- testthat::test_path("..", "..", "validation", name)
  testthat::skip_if_not(
    file.exists(p),
    "validation/ is excluded from built package"
  )
  p
}

.has_unguarded_driver <- function(path) {
  exprs <- parse(file = path)
  is_safe_top <- function(e) {
    if (!is.call(e)) {
      return(TRUE)
    }
    op <- paste(deparse(e[[1]]), collapse = "")
    if (identical(op, "if")) {
      cond <- paste(deparse(e[[2]]), collapse = "")
      return(grepl("sys\\.nframe\\(\\)\\s*==\\s*0L?", cond))
    }
    if (op %in% c("<-", "=")) {
      rhs <- e[[3]]
      if (!is.call(rhs)) {
        return(TRUE)
      }
      rhs_op <- paste(deparse(rhs[[1]]), collapse = "")
      return(
        rhs_op %in% c("function", "c", "list", "new.env", "tibble::tribble")
      )
    }
    if (identical(op, "stopifnot")) {
      return(TRUE)
    }
    if (identical(op, "suppressPackageStartupMessages")) {
      body_txt <- paste(deparse(e), collapse = "\n")
      return(!grepl("load_all|source|readRDS|system2", body_txt))
    }
    FALSE
  }
  !all(vapply(as.list(exprs), is_safe_top, logical(1)))
}

.load_val_env <- function(name, deps = character()) {
  env <- new.env(parent = globalenv())
  for (dep in deps) {
    source(.val_script_path(dep), local = env)
  }
  path <- .val_script_path(name)
  if (.has_unguarded_driver(path)) {
    cli::cli_abort(
      "{.file {name}} executes top-level driver code without a \\
       {.code sys.nframe() == 0L} guard."
    )
  }
  source(path, local = env)
  env
}

# --- validation/validate.R ---------------------------------------------------

testthat::test_that("whep_validation_lookups includes non-NA polity_name and year bounds", {
  env <- .load_val_env("validate.R")
  lkp <- env$whep_validation_lookups()

  testthat::expect_true("polity_name" %in% names(lkp$regions))
  testthat::expect_false(anyNA(lkp$regions$polity_name))
  testthat::expect_true(all(
    c("year_start", "year_end") %in% names(lkp$regions)
  ))
  testthat::expect_equal(nrow(lkp$regions), dplyr::n_distinct(lkp$regions$code))
})

testthat::test_that("resolve_probes guards NA item_name and resolves multi-code ISO3 by year", {
  env <- .load_val_env("validate.R")
  lkp <- env$whep_validation_lookups()

  probes <- tibble::tribble(
    ~probe_id, ~pool,  ~layer,       ~area_iso3,    ~item_name,    ~year, ~element,      ~unit,
    "p-na-it", "test", "production", "USA",         NA_character_, 2000L, NA_character_, "tonnes",
    "p-na-ar", "test", "production", NA_character_, "Wheat",       2000L, NA_character_, "tonnes",
    "p-eth90", "test", "production", "ETH",         "Wheat",       1990L, NA_character_, "tonnes",
    "p-eth00", "test", "production", "ETH",         "Wheat",       2000L, NA_character_, "tonnes",
    "p-sdn10", "test", "production", "SDN",         "Wheat",       2010L, NA_character_, "tonnes",
    "p-sdn15", "test", "production", "SDN",         "Wheat",       2015L, NA_character_, "tonnes"
  )

  res <- env$resolve_probes(probes, lkp)
  testthat::expect_equal(nrow(res), 6L)
  testthat::expect_equal(
    res$resolve_status[res$probe_id == "p-na-it"],
    "unknown_item"
  )
  testthat::expect_true(is.na(res$item_prod_code[res$probe_id == "p-na-it"]))
  testthat::expect_equal(
    res$resolve_status[res$probe_id == "p-na-ar"],
    "unknown_area"
  )
  testthat::expect_equal(res$area_code[res$probe_id == "p-eth90"], 62L)
  testthat::expect_equal(res$area_code[res$probe_id == "p-eth00"], 238L)
  testthat::expect_equal(res$area_code[res$probe_id == "p-sdn10"], 206L)
  testthat::expect_equal(res$area_code[res$probe_id == "p-sdn15"], 276L)
})

testthat::test_that("extract_whep_values handles 0 rows, NA layer, NA keys, and polity_code CBS", {
  env <- .load_val_env("validate.R")
  lkp <- env$whep_validation_lookups()

  empty_probes <- tibble::tibble(
    probe_id = character(),
    pool = character(),
    layer = character(),
    area_iso3 = character(),
    item_name = character(),
    year = integer(),
    element = character(),
    unit = character()
  )
  empty_corpus <- tibble::tibble(
    probe_id = character(),
    gt_value = numeric(),
    gt_unit = character(),
    tolerance_pct = numeric(),
    source = character(),
    url = character(),
    definition = character(),
    confidence = character()
  )
  out_empty <- env$run_validation(
    empty_probes,
    list(production = NULL),
    empty_corpus,
    lkp
  )
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_true(
    all(c("probe_id", "verdict", "whep_value", "ratio") %in% names(out_empty))
  )

  # NA layer must not be dropped; NA area_code must not match NA in prod
  probes <- tibble::tribble(
    ~probe_id, ~layer,       ~area_code,  ~item_prod_code, ~item_cbs_code, ~year, ~element,     ~unit,
    "p-na-ly", NA_character_, 231L,       15L,             2511L,          2000L, NA_character_, "tonnes",
    "p-unk",   "production",  NA_integer_, 15L,            2511L,          2000L, NA_character_, "tonnes",
    "p-cbs",   "cbs",         231L,       15L,             2511L,          2000L, "production",  "tonnes"
  )
  prod <- tibble::tribble(
    ~area_code,  ~item_prod_code, ~year, ~unit,    ~value,
    NA_integer_, 15L,             2000L, "tonnes", 999
  )
  cbs <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~element,     ~value,
    "USA-1959-2025", 2511L,          2000L, "production", 60000
  )
  ex <- env$extract_whep_values(probes, list(production = prod, cbs = cbs))
  testthat::expect_equal(nrow(ex), 3L)
  testthat::expect_true("p-na-ly" %in% ex$probe_id)
  testthat::expect_true(is.na(ex$whep_value[ex$probe_id == "p-unk"]))
  testthat::expect_equal(ex$whep_value[ex$probe_id == "p-cbs"], 60000)
})

testthat::test_that("judge_probes handles 0/0, Inf, negative GT, NA tolerance, and omitted resolve_status", {
  env <- .load_val_env("validate.R")

  checks <- tibble::tribble(
    ~whep_value, ~whep_unit, ~gt_value, ~gt_unit, ~tolerance_pct,
    0,           "tonnes",   0,         "tonnes", NA,
    5,           "tonnes",   0,         "tonnes", NA,
    10,          "tonnes",   -10,       "tonnes", NA,
    Inf,         "tonnes",   Inf,       "tonnes", NA,
    10,          "tonnes",   Inf,       "tonnes", NA,
    Inf,         "tonnes",   10,        "tonnes", NA
  )

  judged <- env$judge_probes(checks)
  testthat::expect_equal(
    judged$verdict,
    c("pass", "flag_high", "flag_high", "non_finite", "non_finite", "flag_high")
  )
  testthat::expect_equal(judged$ratio[[1]], 1)
  testthat::expect_equal(judged$deviation_pct[[1]], 0)
})

testthat::test_that("append_ground_truth keeps latest probe_id and handles empty CSV columns", {
  env <- .load_val_env("validate.R")
  tmp <- withr::local_tempfile(fileext = ".csv")

  row1 <- tibble::tibble(
    probe_id = "sub-USA-wheat-2000",
    gt_value = 100,
    gt_unit = "tonnes",
    source = "NASS",
    url = NA_character_,
    definition = "raw",
    tolerance_pct = 10,
    confidence = "medium",
    retrieved_on = "2026-01-01",
    researcher = "a",
    notes = NA_character_
  )
  env$append_ground_truth(tmp, row1)

  row2 <- dplyr::mutate(
    row1,
    gt_value = 250,
    url = "https://example.org",
    retrieved_on = "2026-02-01",
    notes = "updated"
  )
  env$append_ground_truth(tmp, row2)

  got <- env$read_ground_truth(tmp)
  testthat::expect_equal(nrow(got), 1L)
  testthat::expect_equal(got$gt_value, 250)
  testthat::expect_equal(got$notes, "updated")
  testthat::expect_equal(got$retrieved_on, "2026-02-01")
})

testthat::test_that("harness_build_or_cache writes atomically without leaving temp files", {
  env <- .load_val_env("validate.R")
  dir <- withr::local_tempdir()
  path <- file.path(dir, "sub", "obj.rds")

  val <- env$harness_build_or_cache(path, function() tibble::tibble(a = 1L))
  testthat::expect_equal(val$a, 1L)
  testthat::expect_true(file.exists(path))
  testthat::expect_equal(list.files(dirname(path)), "obj.rds")

  # Failed build must not corrupt an existing cache file
  testthat::expect_error(
    env$harness_build_or_cache(
      path,
      function() stop("boom"),
      refresh = TRUE
    ),
    "boom"
  )
  testthat::expect_equal(readRDS(path)$a, 1L)
})

# --- validation/variables.R --------------------------------------------------

testthat::test_that("variables.R extractors work with Policy 11 polity_code extensions and 0 rows", {
  env <- .load_val_env("variables.R")

  testthat::local_mocked_bindings(
    build_hayr_land_extension = function(harvested = NULL, ...) {
      tibble::tibble(
        year = harvested$year,
        polity_code = harvested$polity_code,
        item_cbs_code = harvested$item_cbs_code,
        impact_u = harvested$harvested_ha * 0.5,
        method_land = "cropgrids_fallow_hayr"
      )
    },
    build_cropgrids_land_extension = function(harvested = NULL, ...) {
      tibble::tibble(
        year = harvested$year,
        polity_code = harvested$polity_code,
        item_cbs_code = harvested$item_cbs_code,
        impact_u = harvested$harvested_ha * 0.8,
        method_land = "cropgrids"
      )
    },
    .package = "whep"
  )

  # Production carrying only polity_code (Policy 11 schema) plus an Inf row
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2000L, "USA-1959-2025", 2511L,          "ha",     100,
    2000L, "USA-1959-2025", 2511L,          "tonnes", 200,
    2000L, "USA-1959-2025", 2511L,          "tonnes", Inf
  )

  occ <- env$extract_occupation_intensity(prod, years = 2000L)
  testthat::expect_equal(nrow(occ), 1L)
  testthat::expect_equal(occ$area_code, 231L)
  testthat::expect_equal(occ$whep_value, 50 / 200)

  lpt <- env$extract_land_per_tonne(prod, years = 2000L)
  testthat::expect_equal(nrow(lpt), 1L)
  testthat::expect_equal(lpt$area_code, 231L)
  testthat::expect_equal(lpt$whep_value, 80 / 200)

  ci <- env$extract_cropping_intensity(prod, years = 2000L)
  testthat::expect_equal(nrow(ci), 1L)
  testthat::expect_equal(ci$area_code, 231L)
  testthat::expect_equal(ci$whep_value, 100 / 80)

  # Zero-row production returns typed 0-row outputs without calling extensions
  empty_prod <- prod[0L, ]
  testthat::expect_equal(nrow(env$extract_occupation_intensity(empty_prod)), 0L)
  testthat::expect_equal(nrow(env$extract_land_per_tonne(empty_prod)), 0L)
  testthat::expect_equal(nrow(env$extract_cropping_intensity(empty_prod)), 0L)

  # Non-integer year aborts loudly instead of coercing to NA
  testthat::expect_error(env$.filter_years(occ, c("2000", "bad")))
})

# --- validation/compare_findings.R -------------------------------------------

testthat::test_that("compare_findings.R handles missing paths, mixed types, nulls, and dup probe_ids", {
  env <- .load_val_env("compare_findings.R", deps = "validate.R")
  dir <- withr::local_tempdir()

  # Missing file aborts cleanly instead of jsonlite lexical parse error
  testthat::expect_error(
    env$read_findings(file.path(dir, "nope.json")),
    "not found"
  )

  # File 1: single JSON object with null url and string value, missing basis
  writeLines(
    paste0(
      '{"country_iso3":"USA","crop":"Wheat","year":"2000",',
      '"value":"100","unit":"tonnes","url":null}'
    ),
    file.path(dir, "f1.json")
  )
  # File 2: array with numeric value, same (country, crop, year), plus Inf row
  writeLines(
    paste0(
      '[{"country_iso3":"USA","crop":"Wheat","year":2000,',
      '"value":102,"unit":"tonnes","source":"S2","basis":"milled"},',
      '{"country_iso3":"USA","crop":"Wheat","year":2001,',
      '"value":"Inf","unit":"tonnes"}]'
    ),
    file.path(dir, "f2.json")
  )

  fin <- env$read_findings(dir)
  testthat::expect_equal(nrow(fin), 2L)
  testthat::expect_true(all(is.finite(fin$value)))
  testthat::expect_true(all(c("source", "url", "basis") %in% names(fin)))

  # Duplicate (USA, Wheat, 2000) must NOT fan out 2 -> 4 rows
  prod <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~unit,    ~value,
    231L,       15L,             2000L, "tonnes", 101
  )
  verdicts <- env$compare_findings_to_whep(
    fin,
    prod,
    env$whep_validation_lookups()
  )
  testthat::expect_equal(nrow(verdicts), 2L)
  testthat::expect_equal(verdicts$verdict, c("pass", "pass"))
})

# --- validation/compare_variable.R -------------------------------------------

testthat::test_that("compare_variable.R validates mode, canonicalizes bound units, and guards NA/missing source", {
  env <- .load_val_env(
    "compare_variable.R",
    deps = c("validate.R", "variables.R")
  )
  lkp <- env$whep_validation_lookups()

  whep <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~year, ~whep_value,
    231L,       2511L,          2000L, 1.0,
    231L,       2807L,          2000L, -Inf,
    231L,       2514L,          2000L, 1.5
  )
  # Notice: no `source` column, incompatible unit on 2514, NA crop row
  gt <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~gt_value, ~gt_unit,
    231L,       2511L,          1.0,       "ratio",
    231L,       2807L,          2.0,       "ratio",
    231L,       2514L,          2.0,       "months"
  )

  # Invalid mode must abort instead of silently falling into ratio mode
  testthat::expect_error(
    env$compare_variable_checks("cropping_intensity", whep, gt, lkp, "bounds")
  )

  # Bound mode must check units, reject -Inf, and tolerate missing `source`
  res <- env$compare_variable_checks(
    "cropping_intensity",
    whep,
    gt,
    lkp,
    "bound"
  )
  testthat::expect_equal(nrow(res), 3L)
  testthat::expect_equal(
    res$verdict[res$item_cbs_code == 2511L],
    "within_potential"
  )
  testthat::expect_equal(
    res$verdict[res$item_cbs_code == 2807L],
    "non_finite"
  )
  testthat::expect_equal(
    res$verdict[res$item_cbs_code == 2514L],
    "unit_mismatch"
  )
  testthat::expect_true("source" %in% names(res))

  # NA crop must NOT resolve to item_cbs_code 2105
  gt_na <- tibble::tibble(
    crop = NA_character_,
    gt_value = 5,
    gt_unit = "months"
  )
  resolved <- env$.resolve_gt_keys(gt_na, lkp)
  testthat::expect_true(is.na(resolved$item_cbs_code))

  # Non-integer years string aborts
  testthat::expect_error(env$.parse_years_csv("2000,nope"))
})

# --- validation/stability.R --------------------------------------------------

testthat::test_that("stability.R aggregates duplicate country-years, trims crops, and handles 0 rows", {
  env <- .load_val_env("stability.R", deps = "validate.R")
  lkp <- env$whep_validation_lookups()

  # Split year-2000 USA wheat into two 50-tonne sub-rows (total 100 = smooth)
  prod <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~unit,    ~value,
    231L,       15L,             1999L, "tonnes", 100,
    231L,       15L,             2000L, "tonnes", 50,
    231L,       15L,             2000L, "tonnes", 50,
    231L,       15L,             2001L, "tonnes", 100
  )

  # Leading/trailing space in crop list must still match "Wheat"
  crops <- env$.parse_crop_list(" Wheat , ")
  testthat::expect_equal(crops, "Wheat")

  res <- env$detect_stability_spikes(
    prod,
    lkp,
    crops,
    n_countries = 5L,
    thresh = 0.4
  )
  testthat::expect_equal(nrow(res), 0L)

  # Real spike (160 in 2000 vs 100 neighbors) IS caught and only 2000 flags
  prod_spike <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~unit,    ~value,
    "USA-1959-2025", 15L,             1998L, "tonnes", 100,
    "USA-1959-2025", 15L,             1999L, "tonnes", 100,
    "USA-1959-2025", 15L,             2000L, "tonnes", 160,
    "USA-1959-2025", 15L,             2001L, "tonnes", 100,
    "USA-1959-2025", 15L,             2002L, "tonnes", 100
  )
  res_spike <- env$detect_stability_spikes(
    prod_spike,
    lkp,
    "Wheat",
    n_countries = 5L,
    thresh = 0.4
  )
  testthat::expect_equal(nrow(res_spike), 1L)
  testthat::expect_equal(res_spike$year, 2000L)

  # Zero-row production and invalid arguments
  testthat::expect_equal(
    nrow(env$detect_stability_spikes(prod[0L, ], lkp, "Wheat")),
    0L
  )
  testthat::expect_error(env$detect_stability_spikes(
    prod,
    lkp,
    "Wheat",
    n_countries = 0L
  ))
  testthat::expect_error(env$detect_stability_spikes(
    prod,
    lkp,
    "Wheat",
    thresh = -0.1
  ))

  # Edge cases in .neighbor_median
  testthat::expect_equal(env$.neighbor_median(numeric(0)), numeric(0))
  testthat::expect_true(is.na(env$.neighbor_median(42)))
})

# --- validation/year_scoping.R -----------------------------------------------

testthat::test_that("year_scoping.R uses polity_code for wide_cbs, catches Inf/NaN, and validates CLI", {
  env <- .load_val_env("year_scoping.R", deps = "validate.R")

  # Policy 11: wide_cbs keys on polity_code, not retired area_code
  testthat::expect_true("polity_code" %in% env$.scoping_cbs_keys)
  testthat::expect_false("area_code" %in% env$.scoping_cbs_keys)

  # Inf and NaN regressions must FAIL, never erase to 0 or NA
  full <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2010L, "USA-1959-2025", 2511L,          "food",   100,
    2010L, "FRA-1962-2025", 2511L,          "food",   0,
    2010L, "USA-1959-2025", 2511L,          "feed",   Inf
  )
  scoped <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2010L, "USA-1959-2025", 2511L,          "food",   Inf,
    2010L, "FRA-1962-2025", 2511L,          "food",   NaN,
    2010L, "USA-1959-2025", 2511L,          "feed",   Inf
  )

  comp <- env$scoping_compare(scoped, full, env$.scoping_cbs_keys)
  testthat::expect_true(all(is.infinite(comp$max_rel_key)))
  testthat::expect_true(all(is.infinite(comp$rel_total)))

  ver <- env$scoping_verdict(comp, list())
  testthat::expect_false(anyNA(ver$fail))
  testthat::expect_true(all(ver$fail))

  # Single NaN vs 0 must not be hidden by sum(..., na.rm = TRUE)
  comp_nan <- env$scoping_compare(
    tibble::tibble(
      year = 2010L,
      polity_code = "FRA-1962-2025",
      item_cbs_code = 2511L,
      unit = "seed",
      value = NaN
    ),
    tibble::tibble(
      year = 2010L,
      polity_code = "FRA-1962-2025",
      item_cbs_code = 2511L,
      unit = "seed",
      value = 0
    ),
    env$.scoping_cbs_keys
  )
  ver_nan <- env$scoping_verdict(comp_nan, list())
  testthat::expect_true(isTRUE(ver_nan$fail))

  # CLI arg parser rejects bad year and unknown flags
  testthat::expect_error(env$.parse_scoping_args(c("production", "abc")))
  testthat::expect_error(env$.parse_scoping_args(c(
    "production",
    "2010",
    "--recrod"
  )))

  # Zero-row comparison returns properly typed empty tibble
  empty_cbs <- full[0L, ]
  comp_empty <- env$scoping_compare(empty_cbs, empty_cbs, env$.scoping_cbs_keys)
  testthat::expect_equal(nrow(comp_empty), 0L)
  testthat::expect_true(all(
    c("unit", "rel_total", "max_rel_key") %in% names(comp_empty)
  ))
  ver_empty <- env$scoping_verdict(comp_empty, list())
  testthat::expect_equal(nrow(ver_empty), 0L)

  # Atomic write helper persists lines cleanly without leftover temp files
  tmp_dir <- withr::local_tempdir()
  out_json <- file.path(tmp_dir, "gt.json")
  env$.write_lines_atomic('{"ok":true}', out_json)
  testthat::expect_equal(readLines(out_json), '{"ok":true}')
  testthat::expect_equal(
    list.files(tmp_dir, all.files = TRUE, no.. = TRUE),
    "gt.json"
  )
})

# --- validation/rank_countries.R ---------------------------------------------

testthat::test_that("rank_countries.R survives NA rows, trims crops, and keeps crops JSON array", {
  env <- .load_val_env("rank_countries.R", deps = "validate.R")
  lkp <- env$whep_validation_lookups()

  prod <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~unit,    ~value,
    231L,       15L,             2010L, "tonnes", 500,
    231L,       27L,             2010L, "tonnes", NA_real_,
    68L,        15L,             2010L, "tonnes", 200
  )

  ranked <- env$rank_top_countries(
    prod,
    lkp,
    crops = c("Wheat", "Rice"),
    rank_year = 2010L,
    n_countries = 2L
  )
  # USA must rank #1 (500 > 200), not be dropped because Rice was NA
  testthat::expect_equal(ranked$iso3, c("USA", "FRA"))
  testthat::expect_false(anyNA(ranked$name))

  # Single-crop payload must serialize `crops` as a JSON array ["Wheat"]
  payload <- env$.build_countries_payload(
    crops = "Wheat",
    year_min = 1970L,
    year_max = 2010L,
    rank_year = 2010L,
    top = ranked
  )
  txt <- jsonlite::toJSON(
    payload,
    dataframe = "rows",
    auto_unbox = TRUE
  )
  testthat::expect_match(txt, '"crops":\\["Wheat"\\]')

  # Invalid rank_year outside [year_min, year_max] must abort
  testthat::expect_error(
    env$.parse_rank_config("Wheat", "5", "1970", "2010", "2020")
  )
})

# --- validation/citation_dois.R ----------------------------------------------

testthat::test_that("citation_dois.R strips trailing ):, handles NA, encodes ?/#, and guards report()", {
  env <- .load_val_env("citation_dois.R")

  # Real live repo failure: trailing "):" left unstripped
  stripped <- env$strip_trailing(c(
    "10.1038/s41467-017-01321-w):",
    "10.4060/cc9523en):",
    "10.1890/1051-0761(1997)007[1226:ITICBM]2.0.CO;2",
    NA_character_
  ))
  testthat::expect_equal(
    stripped,
    c(
      "10.1038/s41467-017-01321-w",
      "10.4060/cc9523en",
      "10.1890/1051-0761(1997)007[1226:ITICBM]2.0.CO;2",
      NA_character_
    )
  )

  # URL builder encodes ? and # without truncating the DOI suffix
  url <- env$.doi_handle_url("10.1000/a?b#c")
  testthat::expect_match(url, "10\\.1000/a%3Fb%23c$")

  # Atomic (non-list) JSON response must return FALSE cleanly, not crash
  testthat::expect_false(
    env$doi_is_registered("10.1000/ok", fetcher = function(u) "error")
  )

  # Empty dir collect_dois must not crash and must carry `files` list column
  dir <- withr::local_tempdir()
  self_f <- file.path(dir, "self.R")
  writeLines("# self", self_f)
  empty_d <- env$collect_dois(search_dirs = dir, self_path = self_f)
  testthat::expect_equal(nrow(empty_d), 0L)
  testthat::expect_true("files" %in% names(empty_d))

  # Bare prefix after punctuation strip ("10.1234/)") is skipped
  writeLines(
    "see 10.1234/) and 10.1038/s41467-017-01321-w):",
    file.path(dir, "a.R")
  )
  d2 <- env$collect_dois(search_dirs = dir, self_path = self_f)
  testthat::expect_equal(d2$doi, "10.1038/s41467-017-01321-w")

  # NA in found$registered must fail cleanly (return FALSE), not crash
  found_na <- data.frame(
    doi = "10.1000/maybe",
    registered = NA,
    stringsAsFactors = FALSE
  )
  found_na$files <- list("R/foo.R")
  testthat::expect_false(
    suppressMessages(env$report(found_na, known_unregistered = character()))
  )

  # Passing report returns TRUE cleanly
  found_ok <- data.frame(
    doi = "10.1000/ok",
    registered = TRUE,
    stringsAsFactors = FALSE
  )
  found_ok$files <- list("R/foo.R")
  testthat::expect_true(
    suppressMessages(env$report(found_ok, known_unregistered = character()))
  )
})

# --- validation/memory_floor.R -----------------------------------------------

testthat::test_that("memory_floor.R reports NA reclaimable_gb when untrimmed and validates years", {
  env <- .load_val_env("memory_floor.R")

  # Reversed or NA year window must abort
  testthat::expect_error(env$.parse_mem_window("2015", "2005"))
  testthat::expect_error(env$.parse_mem_window("bad", "2015"))

  # Untrimmed (VAL_MEM_TRIM=0 or no shim) must report NA, NOT 0.00
  gc_row <- tibble::tibble(resident_gb = 10, live_gb = 3)
  trim_row <- tibble::tibble(resident_gb = 6, live_gb = 3)
  untrimmed <- env$.summarize_mem_floor(gc_row, gc_row, 0, did_trim = FALSE)
  testthat::expect_equal(untrimmed$floor_gb, 7)
  testthat::expect_true(is.na(untrimmed$reclaimable_gb))
  testthat::expect_true(is.na(untrimmed$trim_seconds))

  trimmed <- env$.summarize_mem_floor(gc_row, trim_row, 0.25, did_trim = TRUE)
  testthat::expect_equal(trimmed$reclaimable_gb, 4)
  testthat::expect_equal(trimmed$trim_seconds, 0.25)

  # .proc_gb parses synthetic /proc/self/status cleanly
  st <- withr::local_tempfile()
  writeLines(
    c("Name:\tR", "VmRSS:\t   2097152 kB", "VmHWM:\t   4194304 kB"),
    st
  )
  testthat::expect_equal(env$.proc_gb("VmRSS", status_path = st), 2)
  testthat::expect_true(is.na(env$.proc_gb("MissingField", status_path = st)))
})

# --- validation/validate_all.R -----------------------------------------------

testthat::test_that("validate_all.R anchors metric parsing, guards NA flags, and formats NA safely", {
  env <- .load_val_env("validate_all.R")

  # Anchored key parsing: n_groups must NOT match inside n_prescan_groups,
  # scientific notation must not truncate, missing key must return NA silently
  line <- paste(
    "METRIC status=run n_prescan_groups=42 n_groups=6",
    "cancellation=1.5e+02 anchor_ha=NA"
  )
  testthat::expect_equal(env$.parse_metric_num(line, "n_groups"), 6)
  testthat::expect_equal(env$.parse_metric_num(line, "n_prescan_groups"), 42)
  testthat::expect_equal(env$.parse_metric_num(line, "cancellation"), 150)
  testthat::expect_true(is.na(env$.parse_metric_num(line, "anchor_ha")))
  testthat::expect_true(is.na(env$.parse_metric_num(line, "absent_key")))
  testthat::expect_true(is.na(env$.parse_metric_num(character(0), "n_groups")))

  # Seam-gate and Japan pilot flag unions must not be erased by NA
  testthat::expect_equal(env$.asg_scorecard_flag(2, NA_real_), 2)
  testthat::expect_equal(env$.asg_scorecard_flag(0, 3), 3)
  testthat::expect_equal(env$.jp_scorecard_flag(0, NA_real_, 0L), 1)
  testthat::expect_equal(env$.asg_ok_count(2, 5), 0)

  # Formatting admin_seam_gate note with NA_real_ must not crash sprintf("%d")
  note <- env$.format_asg_note(3, 2, 1, NA_real_)
  testthat::expect_type(note, "character")
  testthat::expect_match(note, "NA")

  # Range / ceiling / ratio scorers must not turn ok & flag to NA on NA or 0/0
  occ_df <- tibble::tibble(
    whep_value = c(0.5, NA_real_, 5),
    lo = c(1, 1, 1),
    hi = c(10, 10, 10)
  )
  s_occ <- env$.score_occ_range(occ_df)
  testthat::expect_equal(s_occ$ok, 1L)
  testthat::expect_equal(s_occ$flag, 2L)

  bnd_df <- tibble::tibble(
    whep_value = c(1.0, NA_real_, -Inf),
    ceiling = c(1.0, 1.0, 1.0)
  )
  s_bnd <- env$.score_bound_ceiling(bnd_df, mult = 1.2)
  testthat::expect_equal(s_bnd$ok, 1L)
  testthat::expect_equal(s_bnd$flag, 2L)

  rat_df <- tibble::tibble(
    whep_value = c(1.0, 0, NA_real_, 1.0),
    gt = c(1.0, 0, 1.0, 0)
  )
  s_rat <- env$.score_ratio_tol(rat_df, tol = 0.25)
  testthat::expect_equal(s_rat$ok, 2L)
  testthat::expect_equal(s_rat$flag, 2L)

  # Empty JSON array [] must return NULL rather than a 0-col tibble that crashes
  empty_json <- withr::local_tempfile(fileext = ".json")
  writeLines("[]", empty_json)
  testthat::expect_null(env$.read_json_tibble(empty_json))
})
