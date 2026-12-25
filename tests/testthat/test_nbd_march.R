# The gridded balance root written by inst/scripts/run_nitrogen_balance.R under
# WHEP_NBD_MARCH_ROOT (R/nbd_march.R): one parquet partition per year and a
# run manifest, the layout the SJOS-N driver reads (whep#1411). The round trip
# through the driver itself is in test_run_sjos_nitrogen.R.

.nbd_march_balance <- function(year, rows = 3L) {
  tibble::tibble(
    lon = seq_len(rows) * 0.5,
    lat = 0.25,
    area_code = 1L,
    item_cbs_code = 2511L,
    year = as.integer(year),
    n_input_std_t = 10
  )
}

.nbd_march_report <- function() {
  .nbd_march_test_report(list(
    cell_polity = rlang::quo(1),
    n_inputs = rlang::quo({
      message("Reallocated 3 rows (120 t N).")
      warning("a warning")
      2
    })
  ))
}

.nbd_march_write <- function(root, year, rows = 3L, identity = NULL) {
  whep:::.nbd_write_march_year(
    root,
    year,
    .nbd_march_balance(year, rows),
    .nbd_march_report(),
    identity %||% .nbd_march_test_identity()
  )
}

.nbd_march_manifest <- function(root) {
  jsonlite::read_json(
    file.path(root, "whep_n_balance_run_manifest.json"),
    simplifyVector = FALSE
  )
}

testthat::test_that("a year writes its partition and its manifest record", {
  root <- withr::local_tempdir()
  .nbd_march_write(root, 2010L)
  part <- file.path(root, "whep_n_balance_grid", "year=2010", "part.parquet")
  testthat::expect_true(file.exists(part))
  testthat::expect_equal(nrow(arrow::read_parquet(part)), 3L)
  manifest <- .nbd_march_manifest(root)
  testthat::expect_equal(manifest$schema_version, 1L)
  testthat::expect_equal(manifest$whep_commit, strrep("c", 40))
  testthat::expect_equal(manifest$partitions[[1]]$resolution, "grid")
  testthat::expect_equal(manifest$partitions[[1]]$year, 2010L)
  testthat::expect_equal(manifest$partitions[[1]]$rows, 3L)
  testthat::expect_equal(
    manifest$partitions[[1]]$sha256,
    unname(tools::sha256sum(part))
  )
  report <- manifest$driver_report[["2010"]]
  testthat::expect_equal(report$resolution, "grid")
  testthat::expect_equal(
    purrr::map_chr(report$stages, "input"),
    c("cell_polity", "n_inputs")
  )
  n_inputs <- report$stages[[2]]
  testthat::expect_equal(n_inputs$warnings, 1L)
  testthat::expect_equal(n_inputs$messages, 1L)
  testthat::expect_equal(
    purrr::map_chr(n_inputs$conditions, "class"),
    c("message", "warning")
  )
  # An empty record (`{}`), not a missing one: the reader requires the key.
  testthat::expect_equal(
    report$second_resolution_conditions,
    stats::setNames(list(), character())
  )
  testthat::expect_false(file.exists(paste0(part, ".tmp")))
})

testthat::test_that("years accumulate, and a rewritten year replaces itself", {
  root <- withr::local_tempdir()
  .nbd_march_write(root, 2011L)
  .nbd_march_write(root, 2010L)
  .nbd_march_write(root, 2011L, rows = 5L)
  manifest <- .nbd_march_manifest(root)
  testthat::expect_equal(purrr::map_int(manifest$partitions, "year"), 2010:2011)
  testthat::expect_equal(purrr::map_int(manifest$partitions, "rows"), c(3L, 5L))
  testthat::expect_equal(names(manifest$driver_report), c("2010", "2011"))
  testthat::expect_equal(unlist(manifest$years), 2010:2011)
})

testthat::test_that("an interrupted year leaves the finished years intact", {
  root <- withr::local_tempdir()
  .nbd_march_write(root, 2010L)
  before <- readLines(file.path(root, "whep_n_balance_run_manifest.json"))
  testthat::local_mocked_bindings(
    .nbd_march_write_partition = \(...) cli::cli_abort("disk full")
  )
  testthat::expect_error(.nbd_march_write(root, 2011L), "disk full")
  testthat::expect_identical(
    readLines(file.path(root, "whep_n_balance_run_manifest.json")),
    before
  )
})

testthat::test_that("another commit or option set is refused", {
  root <- withr::local_tempdir()
  .nbd_march_write(root, 2010L)
  other_commit <- .nbd_march_test_identity(sha = strrep("d", 40))
  testthat::expect_error(
    .nbd_march_write(root, 2011L, identity = other_commit),
    class = "whep_nbd_march_incompatible"
  )
  other_regime <- .nbd_march_test_identity(regime = "none")
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, 2011L, other_regime),
    class = "whep_nbd_march_incompatible"
  )
  testthat::expect_equal(
    purrr::map_int(.nbd_march_manifest(root)$partitions, "year"),
    2010L
  )
})

testthat::test_that("a finished year is known, a missing partition is not", {
  root <- withr::local_tempdir()
  identity <- .nbd_march_test_identity()
  testthat::expect_false(whep:::.nbd_march_has_year(root, 2010L, identity))
  .nbd_march_write(root, 2010L)
  testthat::expect_true(whep:::.nbd_march_has_year(root, 2010L, identity))
  testthat::expect_false(whep:::.nbd_march_has_year(root, 2011L, identity))
  unlink(file.path(root, "whep_n_balance_grid", "year=2010", "part.parquet"))
  testthat::expect_false(whep:::.nbd_march_has_year(root, 2010L, identity))
})

testthat::test_that("no balance, another year or another resolution aborts", {
  root <- withr::local_tempdir()
  identity <- .nbd_march_test_identity()
  write <- \(balance, identity) {
    whep:::.nbd_write_march_year(
      root,
      2010L,
      balance,
      .nbd_march_report(),
      identity
    )
  }
  testthat::expect_error(
    write(NULL, identity),
    class = "whep_nbd_march_no_balance"
  )
  testthat::expect_error(
    write(.nbd_march_balance(2010L, 0L), identity),
    class = "whep_nbd_march_no_balance"
  )
  testthat::expect_error(
    write(.nbd_march_balance(2011L), identity),
    class = "whep_nbd_march_no_balance"
  )
  polity <- identity
  polity$options$resolution <- "polity"
  testthat::expect_error(
    write(.nbd_march_balance(2010L), polity),
    class = "whep_nbd_march_resolution"
  )
  testthat::expect_length(list.files(root, recursive = TRUE), 0L)
})

testthat::test_that("a run at another resolution is refused before building", {
  testthat::expect_error(
    whep:::.nbd_march_identity(
      list(sha = strrep("c", 40), clean = TRUE),
      list(resolution = "polity")
    ),
    class = "whep_nbd_march_resolution"
  )
})

testthat::test_that("invalid or vectorized year aborts cleanly", {
  root <- withr::local_tempdir()
  identity <- .nbd_march_test_identity()
  bal_two <- dplyr::bind_rows(
    .nbd_march_balance(2010L, 1L),
    .nbd_march_balance(2011L, 1L)
  )
  # Vectorized year would recycle across balance$year == year if unguarded.
  testthat::expect_error(
    whep:::.nbd_write_march_year(
      root,
      c(2010L, 2011L),
      bal_two,
      .nbd_march_report(),
      identity
    ),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_write_march_year(
      root,
      2010.5,
      .nbd_march_balance(2010L),
      .nbd_march_report(),
      identity
    ),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_write_march_year(
      root,
      NA_integer_,
      .nbd_march_balance(2010L),
      .nbd_march_report(),
      identity
    ),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, NA_integer_, identity),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, c(2010L, 2011L), identity),
    "year"
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(root, 2010.5, identity),
    "year"
  )
  testthat::expect_length(list.files(root, recursive = TRUE), 0L)
})

testthat::test_that("invalid root paths abort without creating NA folders", {
  sandbox <- withr::local_tempdir()
  withr::local_dir(sandbox)
  identity <- .nbd_march_test_identity()
  reg_file <- file.path(sandbox, "not_a_dir")
  writeLines("x", reg_file)

  testthat::expect_error(
    whep:::.nbd_write_march_year(
      NA_character_,
      2010L,
      .nbd_march_balance(2010L),
      .nbd_march_report(),
      identity
    ),
    "root"
  )
  testthat::expect_false(dir.exists(file.path(sandbox, "NA")))
  testthat::expect_error(
    whep:::.nbd_march_has_year("", 2010L, identity),
    "root"
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(character(0), 2010L, identity),
    "root"
  )
  testthat::expect_error(
    whep:::.nbd_march_has_year(c("a", "b"), 2010L, identity),
    "root"
  )
  testthat::expect_error(
    whep:::.nbd_march_read(reg_file, identity),
    "root|directory"
  )
})

testthat::test_that("invalid report aborts before touching partition", {
  root <- withr::local_tempdir()
  identity <- .nbd_march_test_identity()
  .nbd_march_write(root, 2010L, rows = 3L, identity = identity)
  part_2010 <- file.path(
    root,
    "whep_n_balance_grid",
    "year=2010",
    "part.parquet"
  )
  before_bytes <- readBin(part_2010, "raw", n = file.size(part_2010))
  bad_report <- tibble::tibble(wrong = 1L)

  testthat::expect_error(
    whep:::.nbd_write_march_year(
      root,
      2010L,
      .nbd_march_balance(2010L, 5L),
      bad_report,
      identity
    )
  )
  after_bytes <- readBin(part_2010, "raw", n = file.size(part_2010))
  testthat::expect_identical(after_bytes, before_bytes)

  part_2011 <- file.path(
    root,
    "whep_n_balance_grid",
    "year=2011",
    "part.parquet"
  )
  testthat::expect_error(
    whep:::.nbd_write_march_year(
      root,
      2011L,
      .nbd_march_balance(2011L, 3L),
      bad_report,
      identity
    )
  )
  testthat::expect_false(file.exists(part_2011))
})

testthat::test_that("driver_report and years sort numerically", {
  root <- withr::local_tempdir()
  .nbd_march_write(root, 1000L)
  .nbd_march_write(root, 999L)
  manifest <- .nbd_march_manifest(root)
  testthat::expect_equal(
    purrr::map_int(manifest$partitions, "year"),
    c(999L, 1000L)
  )
  testthat::expect_equal(names(manifest$driver_report), c("999", "1000"))
  testthat::expect_equal(unlist(manifest$years), c(999L, 1000L))
})

testthat::test_that(".nbd_march_install keeps existing target when tmp fails", {
  root <- withr::local_tempdir()
  dest <- file.path(root, "manifest.json")
  writeLines("existing-good", dest)
  missing_tmp <- file.path(root, "does-not-exist.tmp")

  testthat::expect_error(whep:::.nbd_march_install(missing_tmp, dest))
  testthat::expect_true(file.exists(dest))
  testthat::expect_identical(readLines(dest), "existing-good")

  sub_dir <- file.path(root, "adir")
  dir.create(sub_dir)
  valid_tmp <- file.path(root, "ok.tmp")
  writeLines("payload", valid_tmp)
  testthat::expect_error(whep:::.nbd_march_install(valid_tmp, sub_dir))
  testthat::expect_true(dir.exists(sub_dir))
  testthat::expect_false(file.exists(valid_tmp))

  # A failed partition write must not leave a stale .tmp artifact behind.
  part_tmp <- file.path(
    root,
    "whep_n_balance_grid",
    "year=2010",
    "part.parquet.tmp"
  )
  testthat::local_mocked_bindings(
    write_parquet = function(x, sink, ...) {
      writeLines("partial", sink)
      cli::cli_abort("write interrupted")
    },
    .package = "arrow"
  )
  testthat::expect_error(
    whep:::.nbd_march_write_partition(root, 2010L, .nbd_march_balance(2010L)),
    "write interrupted"
  )
  testthat::expect_false(file.exists(part_tmp))
})

testthat::test_that(".nbd_stage_record handles grouped conditions", {
  gcond <- dplyr::group_by(
    tibble::tibble(class = "warning", message = "hi", extra = 1L),
    extra
  )
  rec <- whep:::.nbd_stage_record(
    input = "n_inputs",
    status = "ok",
    seconds = 0.5,
    rows = 1L,
    detail = NA_character_,
    warnings = 1L,
    messages = 0L,
    conditions = gcond
  )
  testthat::expect_equal(
    rec$conditions,
    list(list(class = "warning", message = "hi"))
  )
  testthat::expect_error(
    whep:::.nbd_stage_record(
      "s",
      "ok",
      0.5,
      1L,
      NA_character_,
      0L,
      0L,
      NULL
    ),
    "conditions"
  )
})

testthat::test_that("bad balance$year and non-list identity abort", {
  root <- withr::local_tempdir()
  identity <- .nbd_march_test_identity()
  chr_bal <- .nbd_march_balance(2010L) |>
    dplyr::mutate(year = as.character(year))
  testthat::expect_error(
    whep:::.nbd_write_march_year(
      root,
      2010L,
      chr_bal,
      .nbd_march_report(),
      identity
    ),
    class = "whep_nbd_march_no_balance"
  )
  testthat::expect_error(
    whep:::.nbd_march_identity("not-a-list", list(resolution = "grid")),
    "whep"
  )
  testthat::expect_error(
    whep:::.nbd_march_identity(list(sha = "a", clean = TRUE), "grid"),
    "options"
  )
})

testthat::test_that("directory partition and bad manifest abort", {
  root <- withr::local_tempdir()
  identity <- .nbd_march_test_identity()
  .nbd_march_write(root, 2010L, identity = identity)
  part <- file.path(root, "whep_n_balance_grid", "year=2010", "part.parquet")
  unlink(part)
  dir.create(part)
  testthat::expect_false(whep:::.nbd_march_has_year(root, 2010L, identity))

  root_bad <- withr::local_tempdir()
  writeLines("null", file.path(root_bad, "whep_n_balance_run_manifest.json"))
  testthat::expect_error(
    whep:::.nbd_march_read(root_bad, identity),
    "manifest"
  )

  root_dir <- withr::local_tempdir()
  dir.create(file.path(root_dir, "whep_n_balance_run_manifest.json"))
  testthat::expect_error(
    whep:::.nbd_march_read(root_dir, identity),
    "directory|manifest"
  )
})
