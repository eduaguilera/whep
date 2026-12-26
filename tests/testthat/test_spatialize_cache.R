.fake_production <- function(
  years = 2000:2001,
  polity_codes = c("ESP-1800-2025", "FRA-1871-2025")
) {
  tidyr::expand_grid(year = years, polity_code = polity_codes) |>
    dplyr::mutate(item_prod_code = 15L, value = 1)
}

test_that("the data payload is discovered and every file exists", {
  files <- whep:::.whep_data_files()
  expect_gt(length(files), 0)
  expect_true(all(file.exists(files)))
  expect_false(anyDuplicated(files) > 0)
})

test_that("the digest set covers every dataset the package ships", {
  digests <- whep:::.whep_data_digests()
  expect_gt(length(digests), 0)
  expect_false(anyNA(digests))
  expect_true(all(nchar(digests) > 16))
  expect_named(digests, basename(whep:::.whep_data_files()))
  # Nothing may be silently missed: either the source layout, where every
  # dataset is its own `<name>.rda`, or the installed lazy-load database,
  # which holds all of them (whep#657 -- an earlier version keyed on object
  # names and dropped the 45 objects inside multi-object archives).
  shipped <- unique(stringr::str_remove(
    utils::data(package = "whep")$results[, "Item"],
    " .*$"
  ))
  covered <- "Rdata.rdb" %in%
    names(digests) ||
    all(paste0(shipped, ".rda") %in% names(digests))
  expect_true(covered)
})

test_that("the digest set is identical across calls", {
  expect_identical(
    whep:::.whep_data_digests(),
    whep:::.whep_data_digests()
  )
})

test_that("digests are a pure function of file bytes", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "fake.rda")
  writeBin(as.raw(1:10), path)
  before <- whep:::.whep_data_digests(path)
  expect_identical(before, whep:::.whep_data_digests(path))
  writeBin(as.raw(c(99L, 2:10)), path)
  expect_false(identical(before, whep:::.whep_data_digests(path)))
})

test_that("digesting a missing file aborts", {
  expect_error(
    whep:::.whep_data_digests(file.path(tempdir(), "absent.rda")),
    "missing file"
  )
})

test_that("the fingerprint is order-independent and stable", {
  digests <- c(a = "aaa", b = "bbb")
  expect_identical(
    whep:::.prod_cache_fingerprint(digests),
    whep:::.prod_cache_fingerprint(rev(digests))
  )
  fingerprint <- whep:::.prod_cache_fingerprint()
  expect_type(fingerprint, "character")
  expect_gt(nchar(fingerprint), 16)
  expect_identical(fingerprint, whep:::.prod_cache_fingerprint())
  expect_identical(fingerprint, whep:::.prod_cache_fingerprint())
})

test_that("the fingerprint moves when any one dataset changes", {
  digests <- c(regions_full.rda = "aaa", items_cbs.rda = "bbb")
  moved <- c(regions_full.rda = "ccc", items_cbs.rda = "bbb")
  expect_false(identical(
    whep:::.prod_cache_fingerprint(digests),
    whep:::.prod_cache_fingerprint(moved)
  ))
})

test_that("the fingerprint refuses an empty or NA digest set", {
  expect_error(whep:::.prod_cache_fingerprint(character(0)), "empty digest")
  expect_error(
    whep:::.prod_cache_fingerprint(c(a = NA_character_)),
    "empty digest"
  )
})

test_that("the table digest tracks columns and the polity_code domain", {
  base <- .fake_production()
  expect_identical(
    whep:::.prod_cache_table_digest(base),
    whep:::.prod_cache_table_digest(dplyr::arrange(base, dplyr::desc(year)))
  )
  # The whep#628 case: split Sudan/South Sudan instead of combined bucket.
  old_model <- .fake_production(
    polity_codes = c("SDN-2011-2025", "SSD-2011-2025")
  )
  expect_false(identical(
    whep:::.prod_cache_table_digest(base),
    whep:::.prod_cache_table_digest(old_model)
  ))
  expect_false(identical(
    whep:::.prod_cache_table_digest(base),
    whep:::.prod_cache_table_digest(dplyr::mutate(base, extra = 1))
  ))
})

test_that("the table digest aborts without a polity_code column", {
  expect_error(
    whep:::.prod_cache_table_digest(tibble::tibble(year = 2000L)),
    "polity_code"
  )
  expect_error(
    whep:::.prod_cache_table_digest(tibble::tibble(
      year = 2000L,
      area_code = 203L
    )),
    "polity_code"
  )
})

test_that("a matching cache is reusable", {
  prod <- .fake_production(years = 1999:2005)
  meta <- whep:::.prod_cache_meta(prod, "fp1")
  expect_null(
    whep:::.prod_cache_stale_reason(meta, 2000:2001, "fp1", prod)
  )
})

test_that("a cache with no sidecar is stale", {
  prod <- .fake_production()
  expect_match(
    whep:::.prod_cache_stale_reason(NULL, 2000:2001, "fp1", prod),
    "no fingerprint sidecar"
  )
  expect_match(
    whep:::.prod_cache_stale_reason(
      list(min_year = 1999L, max_year = 2005L),
      2000:2001,
      "fp1",
      prod
    ),
    "no fingerprint sidecar"
  )
})

test_that("a cache not covering the requested years is stale", {
  prod <- .fake_production(years = 2000:2001)
  meta <- whep:::.prod_cache_meta(prod, "fp1")
  expect_match(
    whep:::.prod_cache_stale_reason(meta, 1995:2001, "fp1", prod),
    "covers 2000-2001, request is 1995-2001"
  )
  expect_match(
    whep:::.prod_cache_stale_reason(meta, 2000:2010, "fp1", prod),
    "covers 2000-2001, request is 2000-2010"
  )
})

test_that("a polity-model change invalidates a year-covering cache", {
  # The whep#657 defect: same year span, older polity vocabulary.
  old <- .fake_production(
    years = 1961:2020,
    polity_codes = c("SDN-2011-2025", "SSD-2011-2025")
  )
  meta <- whep:::.prod_cache_meta(old, "fp-june")
  expect_null(
    whep:::.prod_cache_stale_reason(meta, 2020, "fp-june", old)
  )
  expect_match(
    whep:::.prod_cache_stale_reason(meta, 2020, "fp-after-628", old),
    "package data changed"
  )
})

test_that("a cache whose table no longer matches its sidecar is stale", {
  prod <- .fake_production(years = 2000:2001)
  meta <- whep:::.prod_cache_meta(prod, "fp1")
  swapped <- .fake_production(
    years = 2000:2001,
    polity_codes = c("SDN-2011-2025", "SSD-2011-2025")
  )
  expect_match(
    whep:::.prod_cache_stale_reason(meta, 2000:2001, "fp1", swapped),
    "no longer matches its recorded schema"
  )
})

# Policy 11: pure polity_code operation (#1674) ------------------------------

test_that("cache digest supports reporting_polity_code without area_code", {
  base <- .fake_production(years = 1999:2005)
  rpc <- dplyr::rename(base, reporting_polity_code = "polity_code")
  expect_type(whep:::.prod_cache_table_digest(rpc), "character")
})

test_that(".whep_data_digests rejects dirs, empty, non-char, dup basenames", {
  dir <- withr::local_tempdir()
  expect_error(whep:::.whep_data_digests(dir), "director")
  expect_error(whep:::.whep_data_digests(character(0)), "character|empty")
  expect_error(whep:::.whep_data_digests(123), "character")
  expect_error(whep:::.whep_data_digests(NA_character_), "character|NA|missing")

  sub1 <- file.path(dir, "a")
  sub2 <- file.path(dir, "b")
  dir.create(sub1)
  dir.create(sub2)
  f1 <- file.path(sub1, "dup.rda")
  f2 <- file.path(sub2, "dup.rda")
  writeBin(as.raw(1:3), f1)
  writeBin(as.raw(4:6), f2)
  expect_error(whep:::.whep_data_digests(c(f1, f2)), "duplicate|Duplicate")

  empty_file <- file.path(dir, "zero.rda")
  file.create(empty_file)
  d0 <- whep:::.whep_data_digests(empty_file)
  expect_named(d0, "zero.rda")
  expect_gt(nchar(d0[["zero.rda"]]), 16L)
})

test_that(".prod_cache_fingerprint rejects unnamed, dup-named, invalid sets", {
  expect_error(whep:::.prod_cache_fingerprint(c("aaa", "bbb")), "name")
  expect_error(
    whep:::.prod_cache_fingerprint(c(a = "aaa", "bbb")),
    "name"
  )
  expect_error(
    whep:::.prod_cache_fingerprint(c(a = "aaa", a = "bbb")),
    "duplicate|Duplicate"
  )
  expect_error(
    whep:::.prod_cache_fingerprint(c(a = 1, b = 2)),
    "character"
  )
  expect_error(
    whep:::.prod_cache_fingerprint(c(a = "")),
    "empty"
  )
})

test_that(".prod_cache_table_digest tracks NA polity_codes and rejects lists", {
  base <- .fake_production()
  with_na <- dplyr::bind_rows(
    base,
    tibble::tibble(
      year = 2000L,
      polity_code = NA_character_,
      item_prod_code = 15L,
      value = 1
    )
  )
  expect_false(identical(
    whep:::.prod_cache_table_digest(base),
    whep:::.prod_cache_table_digest(with_na)
  ))
  expect_identical(
    whep:::.prod_cache_table_digest(base),
    whep:::.prod_cache_table_digest(data.table::as.data.table(base))
  )
  expect_error(
    whep:::.prod_cache_table_digest(list(polity_code = "ESP-1800-2025")),
    "data frame"
  )
})

test_that(".prod_cache_meta validates prod table, years, and fingerprint", {
  base <- .fake_production()
  expect_error(
    whep:::.prod_cache_meta(list(year = 2000L, polity_code = "ESP"), "fp1"),
    "data frame"
  )
  expect_error(
    whep:::.prod_cache_meta(base[0L, ], "fp1"),
    "empty|row"
  )
  expect_error(
    whep:::.prod_cache_meta(dplyr::select(base, -"year"), "fp1"),
    "year"
  )
  expect_error(
    whep:::.prod_cache_meta(
      dplyr::mutate(base, year = c(2000L, NA_integer_, 2001L, 2001L)),
      "fp1"
    ),
    "year"
  )
  expect_error(
    whep:::.prod_cache_meta(base, NULL),
    "fingerprint"
  )
  expect_error(
    whep:::.prod_cache_meta(base, NA_character_),
    "fingerprint"
  )
  expect_error(
    whep:::.prod_cache_meta(base, ""),
    "fingerprint"
  )
})

test_that(".prod_cache_stale_reason handles corrupt sidecars and cached tbls", {
  prod <- .fake_production(years = 2000:2001)
  meta <- whep:::.prod_cache_meta(prod, "fp1")

  corrupt_na <- utils::modifyList(meta, list(min_year = NA_integer_))
  expect_match(
    whep:::.prod_cache_stale_reason(corrupt_na, 2000:2001, "fp1", prod),
    "corrupt|sidecar"
  )
  corrupt_null <- meta
  corrupt_null["min_year"] <- list(NULL)
  expect_match(
    whep:::.prod_cache_stale_reason(corrupt_null, 2000:2001, "fp1", prod),
    "corrupt|sidecar"
  )
  corrupt_vec <- utils::modifyList(meta, list(min_year = c(1999L, 2000L)))
  expect_match(
    whep:::.prod_cache_stale_reason(corrupt_vec, 2000:2001, "fp1", prod),
    "corrupt|sidecar"
  )
  corrupt_str <- utils::modifyList(meta, list(min_year = "bad"))
  expect_match(
    whep:::.prod_cache_stale_reason(corrupt_str, 2000:2001, "fp1", prod),
    "corrupt|sidecar"
  )
  corrupt_inv <- utils::modifyList(
    meta,
    list(min_year = 2005L, max_year = 1995L)
  )
  expect_match(
    whep:::.prod_cache_stale_reason(corrupt_inv, 2000:2001, "fp1", prod),
    "corrupt|sidecar"
  )
  corrupt_df <- data.frame(
    min_year = 2000L,
    max_year = 2001L,
    data_fingerprint = "fp1",
    table_digest = meta$table_digest
  )
  expect_match(
    whep:::.prod_cache_stale_reason(corrupt_df, 2000:2001, "fp1", prod),
    "sidecar"
  )

  # Corrupt cached tables return a stale reason instead of crashing
  expect_match(
    whep:::.prod_cache_stale_reason(
      meta,
      2000:2001,
      "fp1",
      tibble::tibble(year = 2000L)
    ),
    "recorded schema"
  )
  expect_match(
    whep:::.prod_cache_stale_reason(meta, 2000:2001, "fp1", NULL),
    "recorded schema"
  )
  # Truncated/duplicated row count detected via sidecar n_rows
  expect_match(
    whep:::.prod_cache_stale_reason(
      meta,
      2000:2001,
      "fp1",
      dplyr::bind_rows(prod, prod)
    ),
    "row count"
  )

  # Invalid caller arguments abort cleanly
  expect_error(
    whep:::.prod_cache_stale_reason(meta, integer(0), "fp1", prod),
    "year_range"
  )
  expect_error(
    whep:::.prod_cache_stale_reason(meta, c(2000L, NA_integer_), "fp1", prod),
    "year_range"
  )
  expect_error(
    whep:::.prod_cache_stale_reason(meta, c(2000, Inf), "fp1", prod),
    "year_range"
  )
  expect_error(
    whep:::.prod_cache_stale_reason(meta, 2000:2001, NA_character_, prod),
    "fingerprint"
  )
})
