# The upstream-coefficient tripwire, `validation/upstream_coefs.R` (#524).
#
# What is exercised is the COMPARISON, driven by hand-built frames. Reading the
# workbook is what `Rscript validation/upstream_coefs.R` does, and it lives in
# another repository, which is precisely what the test suite may not touch
# (#490).
#
# `validation/` is in `.Rbuildignore`, so these skip under `R CMD check` and run
# for real in `offline-tests.yaml`, which checks the repository out and calls
# `devtools::test()` against the source tree.

.upstream_coefs_env <- function() {
  path <- testthat::test_path("..", "..", "validation", "upstream_coefs.R")
  testthat::skip_if_not(
    file.exists(path),
    "validation/ is .Rbuildignore'd, so it is absent from a built package"
  )
  env <- new.env(parent = globalenv())
  # Sourcing runs nothing: the package load at the head and the `main()` call
  # at the foot are both guarded on `sys.nframe() == 0L`.
  source(path, local = env)
  env
}

test_that("identical columns report no differences", {
  env <- .upstream_coefs_env()

  expect_equal(env$cell_differences(c(1, 2, 3), c(1, 2, 3)), 0L)
  expect_equal(env$cell_differences(c("a", "b"), c("a", "b")), 0L)
  expect_equal(env$cell_differences(c(1, NA), c(1, NA)), 0L)
})

test_that("a changed coefficient is counted", {
  env <- .upstream_coefs_env()

  expect_equal(env$cell_differences(c(1, 2, 3), c(1, 2.5, 3)), 1L)
  expect_equal(env$cell_differences(c("a", "b"), c("a", "c")), 1L)
  # One side missing where the other is not is a difference, not a match.
  expect_equal(env$cell_differences(c(1, NA), c(1, 2)), 1L)
})

# The headline reason this compares numerically. #524's own caveat: a string
# comparison reports ~190 phantom differences on this workbook, which drowns
# the five real columns in noise.
test_that("a double round-trip is not mistaken for an edit", {
  env <- .upstream_coefs_env()

  expect_equal(
    env$cell_differences("0.56000000000000005", "0.56"),
    0L
  )
  expect_equal(env$cell_differences(0.1 + 0.2, 0.3), 0L)
})

# `Equiv` is a crop name in most rows and a bare number in two of them. A
# column-level "is this numeric" test falls through to text for the whole
# column, and then the two numeric rows read as differences forever.
test_that("a mixed text-and-number column compares per cell", {
  env <- .upstream_coefs_env()
  upstream <- c("Wheat", "Maize", "0.56000000000000005", NA)
  packaged <- c("Wheat", "Maize", "0.56", NA)

  expect_equal(env$cell_differences(upstream, packaged), 0L)
  # ... while a real edit in the same column still counts.
  expect_equal(
    env$cell_differences(upstream, c("Wheat", "Barley", "0.56", NA)),
    1L
  )
})

test_that("the tolerance is what it says it is", {
  env <- .upstream_coefs_env()

  expect_equal(env$CELL_TOL, 1e-6)
  expect_equal(env$cell_differences(1, 1 + 1e-7), 0L)
  expect_equal(env$cell_differences(1, 1 + 1e-5), 1L)
})

test_that("changed_columns names only the columns that moved", {
  env <- .upstream_coefs_env()
  upstream <- tibble::tibble(
    key = c("a", "b", "c"),
    stable = c(1, 2, 3),
    moved = c(1, 2, 3),
    upstream_only = c(9, 9, 9)
  )
  packaged <- tibble::tibble(
    key = c("a", "b", "c"),
    stable = c(1, 2, 3),
    moved = c(1, 2, 4)
  )

  changed <- env$changed_columns(upstream, packaged)

  expect_named(changed, "moved")
  expect_equal(unname(changed[["moved"]]), 1L)
})

test_that("a workbook that cannot be found is reported, not passed", {
  env <- .upstream_coefs_env()
  spec <- list(
    name = "bogus",
    workbook = "inst/extdata/DoesNotExist.xlsx",
    sheet = "Coefs",
    skip = 1,
    packaged = function() whep::biomass_coefs,
    rows = 421L
  )

  observed <- env$measure_source(spec)
  row <- env$check_one(observed, list(md5 = "irrelevant"))

  # The failure mode this whole script exists to remove is a quiet pass.
  expect_equal(row$verdict, "UNAVAILABLE")
  expect_match(row$detail, "DoesNotExist")
})

.upstream_observed <- function(...) {
  utils::modifyList(
    list(
      name = "biomass_coefs",
      unavailable = NULL,
      path = "somewhere/Biomass_coefs.xlsx",
      md5 = "3f0c4f2270ad103608fc7429c7cab741",
      upstream_rows = 418L,
      packaged_rows = 418L,
      matched_rows = 418L,
      only_upstream_rows = character(),
      only_packaged_rows = character(),
      key_errors = character(),
      only_upstream = character(),
      only_packaged = character(),
      changed = integer()
    ),
    list(...)
  )
}

.upstream_expected <- function(...) {
  utils::modifyList(
    list(
      md5 = "3f0c4f2270ad103608fc7429c7cab741",
      upstream_rows = 418L,
      packaged_rows = 418L,
      matched_rows = 418L,
      only_upstream_rows = list(),
      only_packaged_rows = list(),
      only_upstream = list(),
      only_packaged = list(),
      changed = list()
    ),
    list(...)
  )
}

test_that("a workbook matching its baseline passes", {
  env <- .upstream_coefs_env()

  row <- env$check_one(.upstream_observed(), .upstream_expected())

  expect_equal(row$verdict, "ok")
})

# The earliest available signal: the workbook's own checksum moves on any edit,
# including one that touches no shared column.
test_that("an edited workbook is flagged by its checksum alone", {
  env <- .upstream_coefs_env()

  row <- env$check_one(
    .upstream_observed(md5 = strrep("0", 32)),
    .upstream_expected()
  )

  expect_equal(row$verdict, "DRIFTED")
  expect_match(row$detail, "workbook md5")
})

test_that("a newly differing column is named", {
  env <- .upstream_coefs_env()

  row <- env$check_one(
    .upstream_observed(changed = c(Root_kgC_kgDM = 23L)),
    .upstream_expected()
  )

  expect_equal(row$verdict, "DRIFTED")
  expect_match(row$detail, "Root_kgC_kgDM \\(23 cells\\)")
})

# Drift back into agreement is still drift: it means someone changed something
# without re-recording, and the baseline no longer describes the repository.
test_that("a column that agrees again is flagged too", {
  env <- .upstream_coefs_env()

  row <- env$check_one(
    .upstream_observed(),
    .upstream_expected(changed = list(Root_kgC_kgDM = 23L))
  )

  expect_equal(row$verdict, "DRIFTED")
  expect_match(row$detail, "agree again")
})

# A changed row count breaks the row-aligned comparison, so it has to be said
# on its own rather than surfacing as a pile of meaningless column diffs.
test_that("a changed row count is reported as invalidating, not as diffs", {
  env <- .upstream_coefs_env()

  row <- env$check_one(
    .upstream_observed(upstream_rows = 430L),
    .upstream_expected()
  )

  expect_equal(row$verdict, "DRIFTED")
  expect_match(row$detail, "ROW COUNT")
})

test_that("a column appearing or vanishing upstream is flagged", {
  env <- .upstream_coefs_env()

  row <- env$check_one(
    .upstream_observed(only_upstream = "New_Column"),
    .upstream_expected()
  )

  expect_equal(row$verdict, "DRIFTED")
  expect_match(row$detail, "upstream-only columns: New_Column")
})

# The contract with validate_all.R, which folds this in by parsing one line.
test_that("the METRIC line is the one validate_all.R parses", {
  env <- .upstream_coefs_env()
  table <- tibble::tibble(
    source = c("a", "b", "c", "d"),
    verdict = c("ok", "DRIFTED", "UNAVAILABLE", "UNAVAILABLE"),
    detail = c("", "", "", "")
  )

  metric <- grep(
    "^METRIC",
    capture.output(env$emit_metric(table)),
    value = TRUE
  )
  coef_num <- function(key) {
    as.numeric(sub(paste0(".*", key, "=([0-9]+).*"), "\\1", metric))
  }

  expect_length(metric, 1L)
  expect_equal(coef_num("sources_checked"), 4)
  expect_equal(coef_num("sources_ok"), 1)
  expect_equal(coef_num("drifted"), 1)
  expect_equal(coef_num("unavailable"), 2)
})

# ---- Key-based alignment and header filtering (#524, DL-MECH-03) -----------

test_that("SOURCES uses key-based alignment and header filter without hardcoded 421L", {
  env <- .upstream_coefs_env()
  spec <- env$SOURCES[[1L]]

  expect_null(spec$rows)
  expect_identical(spec$key, c("Name_biomass", "Category"))
  expect_true(is.function(spec$filter_upstream))

  # The composite key uniquely identifies every packaged biomass_coefs row
  # (Name_biomass alone repeats across Solid/Liquid/Excreta manure categories).
  bc <- spec$packaged()
  aligned_self <- env$align_by_key(bc, bc, spec$key)
  expect_length(aligned_self$key_errors, 0L)
  expect_identical(aligned_self$matched_rows, nrow(bc))
  expect_length(aligned_self$only_upstream_rows, 0L)
  expect_length(aligned_self$only_packaged_rows, 0L)
})

test_that("compare_source_tables strips spreadsheet headers and key-matches added rows", {
  env <- .upstream_coefs_env()
  spec <- env$SOURCES[[1L]]

  # Synthetic upstream mimicking Biomass_coefs.xlsx: includes the 3 all-caps
  # section headers (with ANIMAL PRODUCTS carrying the VLOOKUP index numbers
  # from #752), duplicate-Name_biomass manure rows distinguished by Category,
  # an upstream-only column, and shuffled order.
  upstream <- tibble::tribble(
    ~Code, ~Name_biomass,              ~Category,  ~Product_kgDM_kgFM, ~Edible_portion, ~N_kgN_kgFM, ~BG_Biomass_kgDM_ha,
    "75",  "Oats",                     "Cereals",  0.867,              1.0,             0.017,       1200,
    NA,    "TRANSFORMED PRODUCTS",     NA,         NA,                 NA,              NA,          NA,
    NA,    "Cattle",                   "Solid",    0.250,              NA,              0.005,       NA,
    NA,    "AGRO-INDUSTRY BYPRODUCTS", NA,         NA,                 NA,              NA,          NA,
    NA,    "Cattle",                   "Liquid",   0.080,              NA,              0.003,       NA,
    NA,    "ANIMAL PRODUCTS",          NA,         NA,                 4.0,             3.0,         NA,
    NA,    "Calcium carbonate",        NA,         0.980,              NA,              0.000,       NA
  )
  # Synthetic packaged table: headers stripped, rows in different order,
  # WHEP-added Aquatic Plants row (#1553), and one real edit on Cattle [Solid].
  packaged <- tibble::tribble(
    ~Code, ~Name_biomass,       ~Category,  ~Product_kgDM_kgFM, ~Edible_portion, ~N_kgN_kgFM,
    NA,    "Calcium carbonate", NA,         0.980,              NA,              0.000,
    NA,    "Aquatic Plants",    "Seafood",  0.154,              1.0,             0.0024,
    NA,    "Cattle",            "Liquid",   0.080,              NA,              0.003,
    "75",  "Oats",              "Cereals",  0.867,              1.0,             0.017,
    NA,    "Cattle",            "Solid",    0.290,              NA,              0.005
  )

  cmp <- env$compare_source_tables(upstream, packaged, spec)

  expect_length(cmp$key_errors, 0L)
  expect_identical(cmp$upstream_rows, 4L)
  expect_identical(cmp$packaged_rows, 5L)
  expect_identical(cmp$matched_rows, 4L)
  expect_identical(cmp$only_upstream_rows, character())
  expect_identical(cmp$only_packaged_rows, "Aquatic Plants [Seafood]")
  expect_identical(cmp$only_upstream, "BG_Biomass_kgDM_ha")
  expect_identical(cmp$only_packaged, character())
  # Only the 1 genuine coefficient edit is reported; header removal, row
  # addition, and row reordering cause zero positional shift noise.
  expect_named(cmp$changed, "Product_kgDM_kgFM")
  expect_identical(unname(cmp$changed[["Product_kgDM_kgFM"]]), 1L)
})

test_that("compare_source_tables reconciles full packaged biomass_coefs against 421-row upstream shape", {
  env <- .upstream_coefs_env()
  spec <- env$SOURCES[[1L]]
  packaged <- whep::biomass_coefs

  # Reconstruct the 421-row upstream shape: 418 shared rows (without Aquatic
  # Plants) + the 3 spreadsheet section headers stripped by data-raw/.
  shared_418 <- dplyr::filter(
    packaged,
    !(.data$Name_biomass == "Aquatic Plants" & .data$Category == "Seafood")
  )
  header_rows <- packaged[1:3, ]
  header_rows[] <- lapply(header_rows, function(col) {
    vctrs::vec_init(col, 3L)
  })
  header_rows$Name_biomass <- c(
    "TRANSFORMED PRODUCTS",
    "AGRO-INDUSTRY BYPRODUCTS",
    "ANIMAL PRODUCTS"
  )
  header_rows$Edible_portion[[3L]] <- 4
  header_rows$N_kgN_kgFM[[3L]] <- 3
  upstream_421 <- dplyr::bind_rows(
    shared_418[1:226, ],
    header_rows[1L, ],
    shared_418[227:255, ],
    header_rows[2L, ],
    shared_418[256:287, ],
    header_rows[3L, ],
    shared_418[288:nrow(shared_418), ]
  )
  expect_identical(nrow(upstream_421), 421L)
  expect_identical(nrow(packaged), 419L)

  cmp <- env$compare_source_tables(upstream_421, packaged, spec)

  expect_length(cmp$key_errors, 0L)
  expect_identical(cmp$upstream_rows, 418L)
  expect_identical(cmp$packaged_rows, 419L)
  expect_identical(cmp$matched_rows, 418L)
  expect_identical(cmp$only_upstream_rows, character())
  expect_identical(cmp$only_packaged_rows, "Aquatic Plants [Seafood]")
  expect_length(cmp$changed, 0L)
})

test_that("check_one accepts recorded asymmetric row counts and flags key errors or new rows", {
  env <- .upstream_coefs_env()

  obs_asym <- list(
    name = "biomass_coefs",
    unavailable = NULL,
    path = "somewhere/Biomass_coefs.xlsx",
    md5 = "3f0c4f2270ad103608fc7429c7cab741",
    upstream_rows = 418L,
    packaged_rows = 419L,
    matched_rows = 418L,
    only_upstream_rows = character(),
    only_packaged_rows = "Aquatic Plants [Seafood]",
    key_errors = character(),
    only_upstream = character(),
    only_packaged = character(),
    changed = integer()
  )
  exp_asym <- list(
    md5 = "3f0c4f2270ad103608fc7429c7cab741",
    upstream_rows = 418L,
    packaged_rows = 419L,
    matched_rows = 418L,
    only_upstream_rows = list(),
    only_packaged_rows = list("Aquatic Plants [Seafood]"),
    only_upstream = list(),
    only_packaged = list(),
    changed = list()
  )

  # Recorded 418 vs 419 split passes cleanly instead of permanently drifting.
  ok_row <- env$check_one(obs_asym, exp_asym)
  expect_identical(ok_row$verdict, "ok")

  # An unrecorded upstream-only row is named explicitly.
  added_up <- utils::modifyList(
    obs_asym,
    list(upstream_rows = 419L, only_upstream_rows = "Quinoa [Cereals]")
  )
  drift_row <- env$check_one(added_up, exp_asym)
  expect_identical(drift_row$verdict, "DRIFTED")
  expect_match(drift_row$detail, "upstream-only rows: Quinoa \\[Cereals\\]")

  # Duplicate keys or missing key columns surface a KEY ERROR.
  dup_tbl <- tibble::tribble(
    ~Name_biomass, ~Category, ~x,
    "Cattle",      "Solid",   1,
    "Cattle",      "Solid",   2
  )
  ok_tbl <- tibble::tribble(
    ~Name_biomass, ~Category, ~x,
    "Cattle",      "Solid",   1
  )
  dup_cmp <- env$compare_source_tables(
    dup_tbl,
    ok_tbl,
    list(key = c("Name_biomass", "Category"))
  )
  expect_true(length(dup_cmp$key_errors) > 0L)
  expect_match(dup_cmp$key_errors[[1L]], "duplicate")
  dup_check <- env$check_one(
    utils::modifyList(obs_asym, list(key_errors = dup_cmp$key_errors)),
    exp_asym
  )
  expect_identical(dup_check$verdict, "DRIFTED")
  expect_match(dup_check$detail, "KEY ERROR")

  missing_key_cmp <- env$compare_source_tables(
    tibble::tibble(Name_biomass = "Oats", x = 1),
    ok_tbl,
    list(key = c("Name_biomass", "Category"))
  )
  expect_true(length(missing_key_cmp$key_errors) > 0L)
  expect_match(missing_key_cmp$key_errors[[1L]], "missing key")
})
