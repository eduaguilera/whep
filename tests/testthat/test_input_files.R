testthat::test_that(".find_cache_dir returns NULL for uncached version", {
  file_info <- .fetch_file_info(
    "commodity_balance_sheet",
    whep::whep_inputs
  )
  result <- .find_cache_dir(
    file_info,
    "commodity_balance_sheet",
    "99999999T999999Z-fake0"
  )

  testthat::expect_null(result)
})

testthat::test_that(".read_file matches the extension literally, not as a
  regex (a '.' does not stand in for any character)", {
  tmpdir <- withr::local_tempdir()

  # A decoy that would match the *regex* "tar.gz" (the "." standing in for
  # "X"), but is not actually a tar.gz file at all.
  decoy <- file.path(tmpdir, "decoy_tarXgz")
  writeLines("not a tarball", decoy)

  # The real tar.gz, containing one known file.
  member_dir <- withr::local_tempdir()
  member_file <- file.path(member_dir, "member.txt")
  writeLines("hello", member_file)
  archive <- file.path(tmpdir, "archive.tar.gz")
  utils::tar(archive, files = member_file, compression = "gzip")

  result <- .read_file(c(decoy, archive), "tar.gz")

  testthat::expect_true(any(fs::path_file(result) == "member.txt"))
})

testthat::test_that("whep_read_file produces valid tibble", {
  testthat::expect_message(
    result <- whep_read_file("read_example"),
    "Fetching files"
  )

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_true(nrow(result) > 0)
  testthat::expect_true(ncol(result) > 0)
})

testthat::test_that("whep_read_file reads both csv and parquet formats", {
  result_csv <- whep_read_file("read_example", type = "csv")
  result_parquet <- whep_read_file("read_example", type = "parquet")

  testthat::expect_s3_class(result_csv, "tbl_df")
  testthat::expect_s3_class(result_parquet, "tbl_df")
  testthat::expect_equal(nrow(result_csv), nrow(result_parquet))
  testthat::expect_equal(ncol(result_csv), ncol(result_parquet))
})

testthat::test_that("whep_read_file errors with invalid file alias", {
  testthat::expect_error(
    whep_read_file("nonexistent_alias_xyz"),
    "There is no file entry"
  )
})

testthat::test_that("whep_read_file errors with invalid file type", {
  testthat::expect_error(
    whep_read_file("read_example", type = "invalid_type"),
    "Unknown file type"
  )
})

testthat::test_that("a missing NetCDF member errors instead of returning NULL", {
  # Issue #457: the nc and nc4 types hand back a path rather than contents, and
  # were missing from the known-formats list, so a pin with no NetCDF member
  # returned NULL and the caller failed later and somewhere else.
  testthat::expect_error(
    whep_read_file("read_example", type = "nc"),
    "no .*nc.* file"
  )
})

testthat::test_that("whep_read_file errors when remote down and no cache", {
  local_mocked_bindings(
    .check_remote_reachable = function(...) {
      cli::cli_abort("Remote host is not reachable.")
    },
    .find_cache_dir = function(...) NULL
  )

  # The alias is one of the frozen predecessor-pipeline references, so the read
  # flags its provenance before it gets as far as the cache.
  testthat::expect_warning(
    testthat::expect_error(
      whep_read_file("commodity_balance_sheet"),
      "No local cached copy"
    ),
    "predecessor"
  )
})

# .choose_version -----------------------------------------------------------

testthat::test_that(".choose_version returns frozen when user is NULL", {
  result <- .choose_version("20240101T000000Z-abc", NULL)
  testthat::expect_equal(
    result,
    "20240101T000000Z-abc"
  )
})

testthat::test_that(".choose_version returns NULL for blank registry version", {
  testthat::expect_null(.choose_version(NA_character_, NULL))
  testthat::expect_null(.choose_version("", NULL))
})

testthat::test_that(".choose_version returns NULL for 'latest'", {
  result <- .choose_version(
    "20240101T000000Z-abc",
    "latest"
  )
  testthat::expect_null(result)
})

testthat::test_that(".choose_version returns user version when specified", {
  result <- .choose_version(
    "20240101T000000Z-abc",
    "custom-version"
  )
  testthat::expect_equal(result, "custom-version")
})

# .fetch_file_info ----------------------------------------------------------

testthat::test_that(".fetch_file_info returns correct entry", {
  result <- .fetch_file_info(
    "read_example",
    whep::whep_inputs
  )
  testthat::expect_type(result, "list")
  testthat::expect_equal(result$alias, "read_example")
})

testthat::test_that(".fetch_file_info errors on unknown alias", {
  testthat::expect_error(
    .fetch_file_info(
      "nonexistent_xyz",
      whep::whep_inputs
    ),
    "There is no file entry"
  )
})

testthat::test_that(".fetch_file_info errors on duplicate alias", {
  duped_inputs <- dplyr::bind_rows(
    whep::whep_inputs,
    whep::whep_inputs |> dplyr::slice(1)
  )
  alias <- whep::whep_inputs$alias[[1]]

  testthat::expect_error(
    .fetch_file_info(alias, duped_inputs),
    "there should be only one"
  )
})

# whep_list_file_versions ---------------------------------------------------

testthat::test_that("whep_list_file_versions works for local example", {
  result <- whep_list_file_versions("read_example")
  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_true(nrow(result) >= 1)
})

# One name, one table -------------------------------------------------------

testthat::test_that("no pin alias shadows a packaged dataset name", {
  # #489: `biomass_coefs` was reachable two ways -- `whep::biomass_coefs`,
  # built from `inst/extdata/harmonization/biomass_coefs.csv`, and a
  # `whep_read_file("biomass_coefs")` pin frozen at 20250728T082553Z. The two
  # disagreed on 12 of their 36 shared columns, so `build_food_supply()` and
  # `create_n_prov_destiny()` ran on different nitrogen coefficients for the
  # same commodity with nothing declaring which was authoritative. The defect
  # is one name serving two tables, so the guard is on the name space, not on
  # any single coefficient: no alias may shadow a packaged dataset.
  aliases <- whep::whep_inputs$alias
  datasets <- utils::data(package = "whep")$results[, "Item"]

  testthat::expect_setequal(intersect(aliases, datasets), character(0))
  # Not vacuous: both vocabularies are populated.
  testthat::expect_gt(length(aliases), 50L)
  testthat::expect_gt(length(datasets), 50L)
})

# Offline cache fallback ----------------------------------------------------

# Builds a pins url-board cache on disk exactly as `pins::pin_download()`
# leaves it: one directory per version, named after the hash of that version's
# URL, holding the pinned files, the pin metadata (`data.txt`) and the
# download bookkeeping (`download-cache.yaml`) naming the URLs they came from.
.write_fake_pin_cache <- function(cache_root, pin_url, created, hash_prefix) {
  version <- paste0(created, "-", hash_prefix)
  version_url <- paste0(pin_url, version, "/")
  dir <- fs::dir_create(
    fs::path(cache_root, "url", rlang::hash(version_url))
  )
  file_name <- "pinned.parquet"
  nanoparquet::write_parquet(
    tibble::tibble(version = version, value = 1),
    fs::path(dir, file_name)
  )
  yaml::write_yaml(
    list(
      file = file_name,
      pin_hash = paste0(hash_prefix, strrep("0", 27L)),
      type = "file",
      created = created,
      api_version = 1L
    ),
    fs::path(dir, "data.txt")
  )
  readr::write_lines(
    c(
      paste0("? ", version_url, "data.txt"),
      ": expires: ~",
      paste0("? ", version_url, file_name),
      ": expires: ~"
    ),
    fs::path(dir, "download-cache.yaml")
  )

  dir
}

.local_pin_cache_root <- function(env = parent.frame()) {
  cache_root <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(
    c(
      PINS_CACHE_DIR = cache_root,
      R_CONFIG_ACTIVE = NA,
      PINS_USE_CACHE = NA
    ),
    .local_envir = env
  )

  cache_root
}

.pin_url_for <- function(file_alias) {
  file_alias |>
    .fetch_file_info(whep::whep_inputs) |>
    purrr::pluck("board_url") |>
    stringr::str_replace("_pins\\.yaml$", "") |>
    paste0(file_alias, "/")
}

testthat::test_that(".pins_cache_base honours PINS_CACHE_DIR", {
  # pins resolves its own cache through `PINS_CACHE_DIR`, so a base that
  # ignores it looks in a directory the download never wrote to (#245).
  cache_root <- withr::local_tempdir()
  withr::local_envvar(
    c(
      PINS_CACHE_DIR = cache_root,
      R_CONFIG_ACTIVE = NA,
      PINS_USE_CACHE = NA
    )
  )

  testthat::expect_equal(
    fs::path(.pins_cache_base()),
    fs::path(cache_root)
  )
})

testthat::test_that(".find_cache_dir resolves a NULL version from cache", {
  # #245: a request for the latest version, and a blank frozen version, both
  # reach `.find_cache_dir()` as NULL. That NULL used to be pasted into the URL
  # as nothing at all, hashing `.../alias//`, which never matches the directory
  # the download actually wrote.
  cache_root <- .local_pin_cache_root()
  alias <- "commodity_balance_sheet"
  pin_url <- .pin_url_for(alias)
  .write_fake_pin_cache(cache_root, pin_url, "20240101T000000Z", "aaaaa")
  newest <- .write_fake_pin_cache(
    cache_root,
    pin_url,
    "20250101T000000Z",
    "bbbbb"
  )
  file_info <- .fetch_file_info(alias, whep::whep_inputs)

  result <- .find_cache_dir(file_info, alias, NULL)

  # The newest cached version is what a `"latest"` request must resolve to.
  testthat::expect_equal(fs::path(result), fs::path(newest))
})

testthat::test_that(".find_cache_dir still finds a concrete version", {
  cache_root <- .local_pin_cache_root()
  alias <- "commodity_balance_sheet"
  pin_url <- .pin_url_for(alias)
  wanted <- .write_fake_pin_cache(
    cache_root,
    pin_url,
    "20240101T000000Z",
    "aaaaa"
  )
  .write_fake_pin_cache(cache_root, pin_url, "20250101T000000Z", "bbbbb")
  file_info <- .fetch_file_info(alias, whep::whep_inputs)

  result <- .find_cache_dir(file_info, alias, "20240101T000000Z-aaaaa")

  testthat::expect_equal(fs::path(result), fs::path(wanted))
})

testthat::test_that(".find_cache_dir returns NULL when nothing is cached", {
  .local_pin_cache_root()
  file_info <- .fetch_file_info(
    "commodity_balance_sheet",
    whep::whep_inputs
  )

  testthat::expect_null(
    .find_cache_dir(file_info, "commodity_balance_sheet", NULL)
  )
  testthat::expect_null(
    .find_cache_dir(
      file_info,
      "commodity_balance_sheet",
      "99999999T999999Z-fake0"
    )
  )
})

testthat::test_that(".find_cache_dir ignores another pin's cache", {
  cache_root <- .local_pin_cache_root()
  .write_fake_pin_cache(
    cache_root,
    .pin_url_for("faostat-fertilizer-nutrients"),
    "20250101T000000Z",
    "bbbbb"
  )
  file_info <- .fetch_file_info(
    "commodity_balance_sheet",
    whep::whep_inputs
  )

  testthat::expect_null(
    .find_cache_dir(file_info, "commodity_balance_sheet", NULL)
  )
})

testthat::test_that("whep_read_file falls back to cache for 'latest'", {
  cache_root <- .local_pin_cache_root()
  alias <- "commodity_balance_sheet"
  .write_fake_pin_cache(
    cache_root,
    .pin_url_for(alias),
    "20250101T000000Z",
    "bbbbb"
  )
  local_mocked_bindings(
    .check_remote_reachable = function(...) {
      cli::cli_abort("Remote host is not reachable.")
    }
  )

  # Two warnings, in this order: the provenance flag on a predecessor-pipeline
  # alias, then the cache fallback. The inner expectation takes the first.
  testthat::expect_warning(
    testthat::expect_warning(
      result <- whep_read_file(alias, version = "latest"),
      "predecessor"
    ),
    "Using cached local copy"
  )

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_equal(result$version, "20250101T000000Z-bbbbb")
})

testthat::test_that(".find_cache_dir survives an unreadable neighbour", {
  # An interrupted download leaves a half-written `data.txt`. Scanning happens
  # only once the remote is already unreachable, so one unparseable directory
  # must not stop a good cached copy from being found.
  cache_root <- .local_pin_cache_root()
  alias <- "commodity_balance_sheet"
  pin_url <- .pin_url_for(alias)
  wanted <- .write_fake_pin_cache(
    cache_root,
    pin_url,
    "20250101T000000Z",
    "bbbbb"
  )
  broken <- fs::dir_create(fs::path(cache_root, "url", "broken0000"))
  readr::write_lines("file:\n  - a: [", fs::path(broken, "data.txt"))
  empty <- fs::dir_create(fs::path(cache_root, "url", "empty00000"))
  file_info <- .fetch_file_info(alias, whep::whep_inputs)

  result <- .find_cache_dir(file_info, alias, NULL)

  testthat::expect_true(fs::dir_exists(empty))
  testthat::expect_equal(fs::path(result), fs::path(wanted))
})

# -- the year filter is pushed into the parquet -------------------------------

# `lpjml-soc-hydrology` holds 193,317,960 monthly rows over 1901-2022. Reading
# it whole and filtering afterwards is what made a one-year gridded carbon
# balance unrunnable -- two hours of CPU without ever leaving the input stage.
# The pushdown is only worth having if it returns exactly what the whole-file
# read returned, so that is what these pin.

.year_pin_fixture <- function(path) {
  full <- tibble::tibble(
    lon = rep(c(0.25, 0.75), times = 5L),
    lat = rep(c(10.25, 10.75), times = 5L),
    year = rep(2001:2005, each = 2L),
    value = (1:10) * 1.5
  )
  nanoparquet::write_parquet(full, path)
  full
}

testthat::test_that(".read_parquet_years agrees with the whole-file read", {
  path <- withr::local_tempfile(fileext = ".parquet")
  .year_pin_fixture(path)

  fast <- whep:::.read_parquet_years(path, 2003L)
  slow <- nanoparquet::read_parquet(path) |>
    tibble::as_tibble() |>
    whep:::.filter_years_if_present(2003L)

  testthat::expect_equal(fast, slow)
  testthat::expect_equal(nrow(fast), 2L)
})

testthat::test_that(".read_parquet_years honours non-contiguous years", {
  path <- withr::local_tempfile(fileext = ".parquet")
  .year_pin_fixture(path)

  out <- whep:::.read_parquet_years(path, c(2001L, 2003L))

  # The pushdown can only express a RANGE, so 2002 is read off the disk and
  # has to be dropped afterwards. Without that second filter this returns a
  # year the caller did not ask for.
  testthat::expect_equal(sort(unique(out$year)), c(2001L, 2003L))
})

testthat::test_that(".read_parquet_years reads it all when years is NULL", {
  path <- withr::local_tempfile(fileext = ".parquet")
  full <- .year_pin_fixture(path)

  testthat::expect_equal(whep:::.read_parquet_years(path, NULL), full)
})

testthat::test_that(".read_parquet_years aborts with no year column", {
  path <- withr::local_tempfile(fileext = ".parquet")
  yearless <- tibble::tibble(lon = c(0.25, 0.75), value = c(1.5, 3))
  nanoparquet::write_parquet(yearless, path)

  # Both ways of absorbing this are worse than stopping: returning the whole
  # file hands back every year when one was asked for, and dropping the filter
  # silently reinstates the read the pushdown exists to avoid.
  testthat::expect_error(
    whep:::.read_parquet_years(path, 2003L, year_col = "vintage"),
    "no .*vintage.* column"
  )
})

testthat::test_that("whep_read_file forwards years to the parquet read", {
  path <- withr::local_tempfile(fileext = ".parquet")
  .year_pin_fixture(path)

  # `.read_file()` is the wiring point: it is what `whep_read_file()` hands
  # the downloaded paths to, so this pins that `years` actually reaches it.
  out <- whep:::.read_file(path, "parquet", years = 2004L)

  testthat::expect_equal(unique(out$year), 2004L)
})

testthat::test_that("whep_read_file refuses years on a path-returning type", {
  # Silently ignoring the filter would hand the caller every year it asked to
  # exclude, which is the failure the argument exists to prevent.
  testthat::expect_error(
    whep:::.read_file("some.nc", "nc", years = 2004L),
    class = "rlang_error"
  )
})

testthat::test_that(".read_parquet_years does not push down a text year", {
  path <- withr::local_tempfile(fileext = ".parquet")
  # Arrow does not refuse this: it coerces silently, so a text column whose
  # order differs from its numeric order would quietly drop requested years.
  # The whole-file path coerces in R instead, which is why it is taken here.
  textual <- tibble::tibble(
    year = as.character(c(998, 1000, 1002)),
    value = c(1, 2, 3)
  )
  nanoparquet::write_parquet(textual, path)

  out <- whep:::.read_parquet_years(path, c(998L, 1000L, 1002L))

  testthat::expect_equal(nrow(out), 3L)
})

testthat::test_that(".read_parquet_years honours a non-default year_col", {
  path <- withr::local_tempfile(fileext = ".parquet")
  # Both a `Year` and a `year` column, which is the shape that used to fail
  # silently: the range was pushed down on one and the exact set applied to
  # the other, returning a subset the caller never asked for.
  nanoparquet::write_parquet(
    tibble::tibble(
      Year = c(2001L, 2002L, 2003L),
      year = c(2003L, 2002L, 2001L),
      value = c(1, 2, 3)
    ),
    path
  )

  out <- whep:::.read_parquet_years(path, 2003L, year_col = "Year")

  testthat::expect_equal(out$Year, 2003L)
  testthat::expect_equal(out$value, 3)
})

testthat::test_that(".read_parquet_years asks the file for nothing", {
  path <- withr::local_tempfile(fileext = ".parquet")
  .year_pin_fixture(path)

  # An empty request used to fall through to the whole-file read -- about
  # 12 GB for `lpjml-soc-hydrology` -- and then discard every row of it.
  out <- whep:::.read_parquet_years(path, integer(0))

  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_setequal(names(out), c("lon", "lat", "year", "value"))
})

testthat::test_that(".filter_years_if_present honours year_col", {
  d <- tibble::tibble(vintage = c(2001L, 2002L), value = c(1, 2))

  testthat::expect_equal(
    whep:::.filter_years_if_present(d, 2002L, "vintage")$value,
    2
  )
  testthat::expect_error(
    whep:::.filter_years_if_present(d, 2002L),
    class = "whep_year_filter_error"
  )
})

testthat::test_that(".read_parquet_years supports col_select and row_filter pushdown", {
  path <- withr::local_tempfile(fileext = ".parquet")
  raw <- tibble::tribble(
    ~Year, ~Element,         ~Unit,   ~Source,       ~Value, ~Extra,
    2001L, "Production",     "t",     "FAO TIER 1",  10,     "x",
    2001L, "Yield",          "kg/ha", "FAO TIER 1",  20,     "x",
    2002L, "Stocks",         "An",    "FAO TIER 1",  30,     "x",
    2002L, "Stocks",         "An",    "OTHER",       40,     "x",
    2003L, "Area harvested", "ha",    "FAO TIER 1",  50,     "x",
    2004L, "Production",     "t",     "FAO TIER 1",  60,     "x"
  )
  nanoparquet::write_parquet(raw, path)

  # AND-clauses + column projection (including year_col absent from col_select).
  and_out <- whep:::.read_parquet_years(
    path,
    years = 2001L:2003L,
    year_col = "Year",
    col_select = c("Element", "Value"),
    row_filter = list(
      list(Element = "Stocks"),
      list(Source = "FAO TIER 1")
    )
  )
  testthat::expect_identical(names(and_out), c("Element", "Value"))
  testthat::expect_equal(and_out$Value, 30)

  # OR-clause inside a clause (Unit in ha/t OR Element == Stocks).
  or_out <- whep:::.read_parquet_years(
    path,
    years = 2001L:2003L,
    year_col = "Year",
    col_select = c("Year", "Element", "Unit", "Value"),
    row_filter = list(list(Unit = c("ha", "t"), Element = "Stocks"))
  )
  testthat::expect_equal(sort(or_out$Value), c(10, 30, 40, 50))

  # Clause referencing an absent column is skipped conservatively.
  skip_out <- whep:::.read_parquet_years(
    path,
    years = NULL,
    col_select = c("Year", "Value"),
    row_filter = list(
      list(Element = "Production"),
      list(MissingCol = "ignored")
    )
  )
  testthat::expect_equal(sort(skip_out$Value), c(10, 60))

  # Text-year fallback honours both row_filter and col_select.
  path_txt <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(
    dplyr::mutate(raw, Year = as.character(.data$Year)),
    path_txt
  )
  txt_out <- whep:::.read_parquet_years(
    path_txt,
    years = 2001L:2003L,
    year_col = "Year",
    col_select = c("Element", "Value"),
    row_filter = list(list(Element = "Production"))
  )
  testthat::expect_identical(names(txt_out), c("Element", "Value"))
  testthat::expect_equal(txt_out$Value, 10)
})

# Frozen predecessor-pipeline references ------------------------------------

testthat::test_that("reading a predecessor-pipeline pin says so", {
  # #1030: the `primary_prod` pin is the 2025-07-14 snapshot of the pipeline
  # that preceded this package, kept only as a benchmark. Its 2020-2021 fodder
  # harvested area is carried forward from 2019 -- 85.93 Mha a year over 468
  # country-item series, equal to 2019 to the last digit -- where current code
  # emits no fodder row after 2019, because `eu-agridb-fodder` stops in 2019,
  # `faostat-production-old` in 2013, and `faostat-production` carries none of
  # the 16 fodder item codes at all. Same schema, plausible magnitude and no
  # flag was the whole defect, so the flag is what is tested.
  testthat::expect_warning(
    .warn_legacy_reference("primary_prod"),
    "predecessor"
  )
  testthat::expect_warning(
    .warn_legacy_reference("primary_prod"),
    "fodder"
  )
})

testthat::test_that("the predecessor flag skips aliases code reads", {
  purrr::walk(
    .legacy_reference_aliases(),
    ~ testthat::expect_warning(.warn_legacy_reference(.x), "predecessor")
  )
  # Aliases current code reads on its default build path must stay silent,
  # `crop_residues` included even though it comes from the same 2025-07-14
  # batch, and `bilateral_trade`, which did until #1122 regenerated it.
  purrr::walk(
    c("faostat-production", "bilateral_trade", "crop_residues", "luh2-areas"),
    ~ testthat::expect_no_warning(.warn_legacy_reference(.x))
  )
})

testthat::test_that("every flagged predecessor alias is a real alias", {
  # A typo here would disable the flag silently, which is the failure mode the
  # flag exists to prevent.
  testthat::expect_setequal(
    setdiff(.legacy_reference_aliases(), whep::whep_inputs$alias),
    character(0)
  )
  testthat::expect_length(.legacy_reference_aliases(), 4L)
})

# The 2025-07-14 predecessor pin batch --------------------------------------

testthat::test_that("the predecessor batch census matches the registry", {
  # #1054: six aliases were published together on 2025-07-14, and the roxygen
  # section on `whep_read_file()` says, per alias, what produced it and what
  # reads it. Nothing keeps prose in step with the registry, so the census is
  # asserted here instead. A seventh artifact from that batch, or a refresh of
  # one of the six, then has to come with a rewrite of that section rather than
  # leaving it quietly wrong.
  registered <- whep::whep_inputs |>
    dplyr::filter(stringr::str_starts(version, "20250714")) |>
    dplyr::pull(alias)

  testthat::expect_setequal(registered, .predecessor_batch_aliases())
  testthat::expect_true(
    all(.predecessor_batch_aliases() %in% whep::whep_inputs$alias)
  )
})

testthat::test_that("the build-path subset is part of the batch", {
  # `crop_residues` is why the issue existed: it is read by package functions
  # rather than only by `inst/scripts/compare_global_whep.R`, so its
  # provenance had to be established separately, and it turned out to be
  # predecessor output. `bilateral_trade` was the second such alias until it
  # was regenerated from `build_detailed_trade()` (#1122).
  testthat::expect_true(
    all(.predecessor_batch_build_path() %in% .predecessor_batch_aliases())
  )
  testthat::expect_setequal(.predecessor_batch_build_path(), "crop_residues")
})

testthat::test_that("bilateral_trade is registered at a package-built pin", {
  # #1122: the 2025-07-14 version is the predecessor pipeline's, which dropped
  # FAOSTAT's `1000 Head` rows -- 76.1 bn head of live poultry and rabbit
  # trade. Re-registering it would silently undo the regeneration.
  version <- whep::whep_inputs |>
    dplyr::filter(alias == "bilateral_trade") |>
    dplyr::pull(version)

  testthat::expect_length(version, 1L)
  testthat::expect_false(stringr::str_starts(version, "20250714"))
  testthat::expect_false("bilateral_trade" %in% .predecessor_batch_aliases())
})

testthat::test_that("the documented readers read the documented aliases", {
  # The census is only worth asserting if it tracks the code, so this pins the
  # two call sites the roxygen section names. Both readers are stubbed, so
  # nothing reaches the network.
  seen <- character()
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      seen <<- c(seen, file_alias)
      rlang::abort("stubbed", class = "whep_test_stub")
    }
  )

  testthat::expect_error(
    get_primary_residues(source = "pin"),
    class = "whep_test_stub"
  )
  testthat::expect_error(
    get_bilateral_trade(cbs = .example_get_wide_cbs()),
    class = "whep_test_stub"
  )

  testthat::expect_setequal(
    seen,
    c(.predecessor_batch_build_path(), "bilateral_trade")
  )
})

# Reading from another registry ---------------------------------------------

.test_board_url <- function() {
  "https://saco.csic.es/public.php/dav/files/TestShare0/inputs/_pins.yaml"
}

.test_registry <- function(alias = "crop_yields", version = NA_character_) {
  tibble::tibble(
    alias = alias,
    board_url = .test_board_url(),
    version = version
  )
}

# A versioned pins board on local disk, standing in for the remote board a
# registry names, with one version per table pinned as csv and parquet the way
# `inst/scripts/prepare_upload.R` pins them. Versions are a second apart so
# their creation times, which is what pins orders them by, are distinct.
.local_test_board <- function(alias, tables, env = parent.frame()) {
  withr::local_options(pins.quiet = TRUE, .local_envir = env)
  board <- pins::board_folder(
    withr::local_tempdir(.local_envir = env),
    versioned = TRUE
  )
  file_dir <- withr::local_tempdir(.local_envir = env)
  purrr::iwalk(tables, function(table, i) {
    if (i > 1L) {
      Sys.sleep(1.1)
    }
    csv <- fs::path(file_dir, paste0(alias, ".csv"))
    parquet <- fs::path(file_dir, paste0(alias, ".parquet"))
    readr::write_csv(table, csv)
    nanoparquet::write_parquet(table, parquet)
    pins::pin_upload(board, c(csv, parquet), alias)
  })

  board
}

# Stands the local board in for the remote one and records every board URL the
# reader asked for, so a test can assert which registry row was used.
.serve_test_board <- function(board, env = parent.frame()) {
  asked <- new.env()
  asked$urls <- character()
  testthat::local_mocked_bindings(
    .check_remote_reachable = function(...) invisible(NULL),
    .build_board_with_progress = function(board_url) {
      asked$urls <- c(asked$urls, board_url)
      board
    },
    .env = env
  )

  asked
}

.oldest_version <- function(board, alias) {
  board |>
    pins::pin_versions(alias) |>
    dplyr::arrange(created) |>
    dplyr::pull(version) |>
    dplyr::first()
}

testthat::test_that("whep_read_file reads through another registry", {
  expected <- tibble::tibble(year = 2001:2003, value = c(1.5, 2.5, 3.5))
  board <- .local_test_board("crop_yields", list(expected))
  asked <- .serve_test_board(board)

  result <- whep_read_file("crop_yields", registry = .test_registry())

  testthat::expect_equal(result, expected)
  testthat::expect_equal(asked$urls, .test_board_url())
  testthat::expect_equal(
    whep_read_file("crop_yields", type = "csv", registry = .test_registry()),
    expected,
    ignore_attr = TRUE
  )
  testthat::expect_equal(
    whep_read_file("crop_yields", years = 2002, registry = .test_registry()),
    dplyr::filter(expected, year == 2002)
  )
})

testthat::test_that("another registry's frozen version is the default", {
  board <- .local_test_board(
    "crop_yields",
    list(
      tibble::tibble(year = 2001L, value = 1),
      tibble::tibble(year = 2001L, value = 2)
    )
  )
  .serve_test_board(board)
  registry <- .test_registry(version = .oldest_version(board, "crop_yields"))

  testthat::expect_equal(
    dplyr::pull(whep_read_file("crop_yields", registry = registry), value),
    1
  )
  testthat::expect_equal(
    whep_read_file("crop_yields", version = "latest", registry = registry) |>
      dplyr::pull(value),
    2
  )
  # A blank version reads the newest one, as for `whep_inputs`.
  testthat::expect_equal(
    whep_read_file("crop_yields", registry = .test_registry()) |>
      dplyr::pull(value),
    2
  )
})

testthat::test_that("another registry never reads the bundled example", {
  # `read_example` exists on this package's example board. Another registry
  # is authoritative for its own aliases, so the same name must resolve to its
  # board and not silently to the bundled file.
  board <- .local_test_board(
    "read_example",
    list(tibble::tibble(year = 1999L, value = 42))
  )
  asked <- .serve_test_board(board)
  registry <- .test_registry("read_example")

  testthat::expect_equal(
    dplyr::pull(whep_read_file("read_example", registry = registry), value),
    42
  )
  testthat::expect_equal(asked$urls, .test_board_url())
  testthat::expect_equal(
    nrow(whep_list_file_versions("read_example", registry = registry)),
    1L
  )
})

testthat::test_that("predecessor warnings are for whep_inputs only", {
  board <- .local_test_board(
    "primary_prod",
    list(tibble::tibble(year = 2001L, value = 1))
  )
  .serve_test_board(board)

  testthat::expect_no_warning(
    whep_read_file("primary_prod", registry = .test_registry("primary_prod"))
  )
})

testthat::test_that("another registry falls back to its cached copy", {
  cache_root <- .local_pin_cache_root()
  pin_url <- .test_board_url() |>
    stringr::str_replace("_pins\\.yaml$", "") |>
    paste0("crop_yields/")
  .write_fake_pin_cache(cache_root, pin_url, "20250101T000000Z", "ccccc")
  testthat::local_mocked_bindings(
    .check_remote_reachable = function(...) {
      cli::cli_abort("Remote host is not reachable.")
    }
  )

  testthat::expect_warning(
    result <- whep_read_file(
      "crop_yields",
      registry = .test_registry(version = "20250101T000000Z-ccccc")
    ),
    "Using cached local copy"
  )
  testthat::expect_equal(result$version, "20250101T000000Z-ccccc")

  testthat::expect_error(
    whep_read_file(
      "crop_yields",
      registry = .test_registry(version = "20990101T000000Z-ddddd")
    ),
    "No local cached copy"
  )
})

testthat::test_that("whep_list_file_versions lists another registry's pin", {
  board <- .local_test_board(
    "crop_yields",
    list(
      tibble::tibble(year = 2001L, value = 1),
      tibble::tibble(year = 2001L, value = 2)
    )
  )
  asked <- .serve_test_board(board)

  result <- whep_list_file_versions("crop_yields", registry = .test_registry())

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_equal(asked$urls, .test_board_url())
  testthat::expect_error(
    whep_list_file_versions("absent_alias", registry = .test_registry()),
    "There is no file entry"
  )
})

testthat::test_that("an unknown alias in another registry is refused", {
  testthat::expect_error(
    whep_read_file("absent_alias", registry = .test_registry()),
    "There is no file entry"
  )
})

testthat::test_that("a registry column named file_alias does not mask", {
  registry <- dplyr::bind_rows(
    .test_registry("a"),
    .test_registry("b")
  ) |>
    dplyr::mutate(file_alias = c("b", "a"))

  testthat::expect_equal(.fetch_file_info("a", registry)$alias, "a")
})

# The default registry is unchanged -----------------------------------------

testthat::test_that("registry = NULL resolves exactly as whep_inputs did", {
  testthat::expect_identical(.resolve_registry(NULL), whep::whep_inputs)
  aliases <- c(
    "commodity_balance_sheet",
    "bilateral_trade",
    "crop_residues",
    "read_example"
  )
  purrr::walk(aliases, function(alias) {
    testthat::expect_identical(
      .fetch_file_info(alias, .resolve_registry(NULL)),
      c(dplyr::filter(whep::whep_inputs, .data$alias == .env$alias))
    )
  })
})

testthat::test_that("whep_read_file passes whep_inputs when no registry", {
  received <- NULL
  testthat::local_mocked_bindings(
    .fetch_file_info = function(file_alias, input_files) {
      received <<- input_files
      rlang::abort("stubbed", class = "whep_test_stub")
    }
  )

  testthat::expect_error(
    whep_read_file("commodity_balance_sheet"),
    class = "whep_test_stub"
  )
  testthat::expect_identical(received, whep::whep_inputs)
})

testthat::test_that("whep_inputs itself satisfies the registry contract", {
  # Every rule `whep_registry()` enforces was read off the rows of
  # `whep_inputs`, so the package's own registry must pass all of them.
  registry <- whep_registry(
    system.file("extdata", "whep_inputs.csv", package = "whep")
  )

  testthat::expect_equal(
    dplyr::select(registry, alias, board_url, version),
    dplyr::select(whep::whep_inputs, alias, board_url, version),
    ignore_attr = TRUE
  )
  testthat::expect_identical(
    .validate_registry(whep::whep_inputs)$alias,
    whep::whep_inputs$alias
  )
})

# whep_registry validation --------------------------------------------------

.write_registry_csv <- function(lines, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  readr::write_lines(lines, path)
  path
}

testthat::test_that("whep_registry reads a valid registry", {
  path <- .write_registry_csv(c(
    "alias,board_url,version,description",
    paste0("a,", .test_board_url(), ",20250714T123343Z-114b5,frozen"),
    paste0("b,", .test_board_url(), ",,blank"),
    paste0(
      "NA,",
      "https://saco.csic.es/public.php/dav/files/Tok/_pins.yaml,latest,"
    )
  ))

  registry <- whep_registry(path)

  testthat::expect_s3_class(registry, "tbl_df")
  testthat::expect_equal(registry$alias, c("a", "b", "NA"))
  testthat::expect_equal(
    registry$version,
    c("20250714T123343Z-114b5", NA, "latest")
  )
  testthat::expect_equal(registry$description, c("frozen", "blank", NA))
})

testthat::test_that("whep_registry refuses a missing file", {
  testthat::expect_error(
    whep_registry(fs::path(withr::local_tempdir(), "absent.csv")),
    class = "whep_registry_error"
  )
  testthat::expect_error(
    whep_registry(c("a.csv", "b.csv")),
    class = "whep_registry_error"
  )
})

testthat::test_that("whep_registry names the file it refuses", {
  path <- .write_registry_csv(c("alias,board_url", "a,b"))

  testthat::expect_error(whep_registry(path), "version")
  testthat::expect_error(
    whep_registry(path),
    fs::path_file(path),
    fixed = TRUE
  )
})

testthat::test_that("a registry missing columns is refused", {
  testthat::expect_error(
    .validate_registry(dplyr::select(.test_registry(), alias)),
    class = "whep_registry_error"
  )
  testthat::expect_error(
    .validate_registry(dplyr::select(.test_registry(), alias, board_url)),
    "version"
  )
})

testthat::test_that("a registry that is not a data frame is refused", {
  testthat::expect_error(
    .validate_registry(list(alias = "a")),
    class = "whep_registry_error"
  )
  testthat::expect_error(
    whep_read_file("a", registry = "a.csv"),
    class = "whep_registry_error"
  )
})

testthat::test_that("an empty registry is refused", {
  testthat::expect_error(
    .validate_registry(.test_registry()[0, ]),
    "no rows"
  )
})

testthat::test_that("an empty alias is refused", {
  purrr::walk(c(NA_character_, "", "  "), function(bad) {
    testthat::expect_error(
      .validate_registry(.test_registry(c("a", bad))),
      "empty"
    )
  })
  testthat::expect_error(
    .validate_registry(.test_registry(1)),
    class = "whep_registry_error"
  )
})

testthat::test_that("a duplicated alias is refused", {
  testthat::expect_error(
    .validate_registry(.test_registry(c("a", "b", "a"))),
    "more than once"
  )
  testthat::expect_error(
    whep_read_file("a", registry = .test_registry(c("a", "a"))),
    class = "whep_registry_error"
  )
})

testthat::test_that("a board_url that is not a saco pins board is refused", {
  bad_urls <- c(
    # plain http
    "http://saco.csic.es/public.php/dav/files/Tok/_pins.yaml",
    # another host
    "https://example.org/public.php/dav/files/Tok/_pins.yaml",
    "https://saco.csic.es.example.org/public.php/dav/files/Tok/_pins.yaml",
    # not a public share link
    "https://saco.csic.es/remote.php/dav/files/user/_pins.yaml",
    # not the pins manifest
    "https://saco.csic.es/public.php/dav/files/Tok/data.csv",
    "https://saco.csic.es/public.php/dav/files/Tok/my_pins.yaml",
    "https://saco.csic.es/public.php/dav/files/Tok/_pins.yaml?x=1",
    # no share token
    "https://saco.csic.es/public.php/dav/files/_pins.yaml",
    NA_character_
  )
  purrr::walk(bad_urls, function(url) {
    registry <- dplyr::mutate(.test_registry(), board_url = url)
    testthat::expect_error(
      .validate_registry(registry),
      "board_url",
      info = url
    )
  })
  testthat::expect_error(
    .validate_registry(dplyr::mutate(.test_registry(), board_url = 1)),
    class = "whep_registry_error"
  )
})

testthat::test_that("an invalid version is refused", {
  purrr::walk(
    c("v1", "2025-07-14", "20250714T123343Z", "20250714T123343Z-114B5"),
    function(bad) {
      testthat::expect_error(
        .validate_registry(.test_registry(version = bad)),
        "version",
        info = bad
      )
    }
  )
  testthat::expect_error(
    .validate_registry(.test_registry(version = 20250714)),
    class = "whep_registry_error"
  )
})

testthat::test_that("blank, latest and pins versions are accepted", {
  registry <- .test_registry(
    c("a", "b", "c", "d"),
    c(NA, "", "latest", "20250714T123343Z-114b5")
  )
  testthat::expect_identical(.validate_registry(registry), registry)
  # A data frame built in code gives an all-blank column NA logicals.
  testthat::expect_identical(
    .validate_registry(.test_registry(version = NA))$version,
    NA_character_
  )
})

# .check_pin_polities_sha256 (#1671) ----------------------------------------

testthat::test_that(".check_pin_polities_sha256 passes silently on match and non-polity pins", {
  board <- pins::board_temp(versioned = TRUE)
  sha <- whep:::.current_polities_sha256()
  testthat::expect_true(rlang::is_string(sha) && nzchar(sha))

  csv_path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(x = 1L), csv_path)
  pins::pin_upload(
    board,
    csv_path,
    "admin-shares",
    metadata = list(polities_sha256 = sha)
  )
  paths <- pins::pin_download(board, "admin-shares")

  testthat::expect_no_warning(
    ok <- whep:::.check_pin_polities_sha256("admin-shares", paths)
  )
  testthat::expect_true(ok)

  # Non-polity pins are never warned on, even without metadata.
  testthat::expect_no_warning(
    non_polity <- whep:::.check_pin_polities_sha256("read_example", character())
  )
  testthat::expect_true(non_polity)
})

testthat::test_that(".check_pin_polities_sha256 warns on missing or mismatched SHA", {
  board <- pins::board_temp(versioned = TRUE)
  csv_path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(x = 1L), csv_path)

  # Missing polities_sha256 metadata (legacy pin)
  pins::pin_upload(board, csv_path, "polycell_support")
  legacy_paths <- pins::pin_download(board, "polycell_support")
  testthat::expect_warning(
    ok_missing <- whep:::.check_pin_polities_sha256(
      "polycell_support",
      legacy_paths
    ),
    class = "whep_warn_pin_polities_sha256_missing"
  )
  testthat::expect_false(ok_missing)

  # Mismatched polities_sha256 metadata
  pins::pin_upload(
    board,
    csv_path,
    "admin-shares",
    metadata = list(polities_sha256 = "0000deadbeef")
  )
  stale_paths <- pins::pin_download(board, "admin-shares")
  testthat::expect_warning(
    ok_mismatch <- whep:::.check_pin_polities_sha256(
      "admin-shares",
      stale_paths
    ),
    class = "whep_warn_pin_polities_sha256_mismatch"
  )
  testthat::expect_false(ok_mismatch)
})

testthat::test_that(".create_pin_version stamps polities_sha256 on polity-keyed pins only", {
  board <- pins::board_temp(versioned = TRUE)
  sample_df <- tibble::tibble(polity_code = "ESP-1975-2025", value = 1)

  ver <- whep:::.create_pin_version(sample_df, board, "admin-shares")
  testthat::expect_true(rlang::is_string(ver) && nzchar(ver))
  meta_polity <- pins::pin_meta(board, "admin-shares")
  testthat::expect_identical(
    meta_polity$user$polities_sha256,
    attr(whep::polities, "upstream_identity_sha256")
  )
  polity_paths <- pins::pin_download(board, "admin-shares")
  testthat::expect_no_warning(
    ok_stamped <- whep:::.check_pin_polities_sha256(
      "admin-shares",
      polity_paths
    )
  )
  testthat::expect_true(ok_stamped)

  # Caller-supplied polities_sha256 metadata is preserved.
  whep:::.create_pin_version(
    sample_df,
    board,
    "polycell_support",
    metadata = list(polities_sha256 = "explicit-sha")
  )
  meta_custom <- pins::pin_meta(board, "polycell_support")
  testthat::expect_identical(meta_custom$user$polities_sha256, "explicit-sha")

  whep:::.create_pin_version(sample_df, board, "unrelated-pin")
  meta_other <- pins::pin_meta(board, "unrelated-pin")
  testthat::expect_null(meta_other$user$polities_sha256)
})

testthat::test_that("prepare_upload.R delegates pin metadata stamping", {
  script <- system.file("scripts", "prepare_upload.R", package = "whep")
  testthat::skip_if_not(
    nzchar(script) && file.exists(script),
    "inst/scripts is not in this build (^inst/scripts$ is .Rbuildignore'd)."
  )
  env <- new.env(parent = globalenv())
  source(script, local = env)

  testthat::expect_identical(
    env$polity_keyed_pin_names(),
    whep:::.polity_keyed_pin_aliases()
  )

  board <- pins::board_temp(versioned = TRUE)
  sample_df <- tibble::tibble(polity_code = "ESP-1975-2025", value = 1)
  env$create_version(sample_df, board, "admin-shares")
  meta_polity <- pins::pin_meta(board, "admin-shares")
  testthat::expect_identical(
    meta_polity$user$polities_sha256,
    attr(whep::polities, "upstream_identity_sha256")
  )
})

testthat::test_that(".resolve_whep_path honours explicit path over env var", {
  withr::local_envvar(WHEP_TEST_PATH_DIR = "/from/env")

  testthat::expect_identical(
    whep:::.resolve_whep_path("/from/arg", "WHEP_TEST_PATH_DIR"),
    "/from/arg"
  )
  testthat::expect_identical(
    whep:::.resolve_whep_path(NULL, "WHEP_TEST_PATH_DIR"),
    "/from/env"
  )
})

testthat::test_that(".resolve_whep_path handles unset paths and error metadata", {
  withr::local_envvar(WHEP_TEST_PATH_DIR = "")

  testthat::expect_null(
    whep:::.resolve_whep_path(NULL, "WHEP_TEST_PATH_DIR", required = FALSE)
  )
  testthat::expect_error(
    whep:::.resolve_whep_path(
      NULL,
      "WHEP_TEST_PATH_DIR",
      label = "test raster directory",
      arg = "test_dir",
      hint = c(i = "See {.file download_test.R}."),
      class = "whep_test_missing_dir"
    ),
    "No test raster directory available.*test_dir.*WHEP_TEST_PATH_DIR.*download_test\\.R",
    class = "whep_test_missing_dir"
  )

  # Empty explicit path does not fall back to a populated env var
  withr::local_envvar(WHEP_TEST_PATH_DIR = "/from/env")
  testthat::expect_null(
    whep:::.resolve_whep_path("", "WHEP_TEST_PATH_DIR", required = FALSE)
  )
})

testthat::test_that(".resolve_whep_path checks directory existence when requested", {
  existing <- withr::local_tempdir()
  missing <- file.path(existing, "does-not-exist")

  testthat::expect_identical(
    whep:::.resolve_whep_path(
      existing,
      "WHEP_TEST_PATH_DIR",
      must_exist = TRUE
    ),
    existing
  )
  testthat::expect_error(
    whep:::.resolve_whep_path(
      missing,
      "WHEP_TEST_PATH_DIR",
      must_exist = TRUE,
      label = "test raster directory",
      class = "whep_test_missing_dir"
    ),
    "does not exist",
    class = "whep_test_missing_dir"
  )
})

# ---- Hardened offline invariants and edge cases ------------------------------

testthat::test_that("whep_inputs and whep_registry uphold uniqueness, completeness, and restricted rules", {
  # 1. Shipped whep_inputs uniqueness, trimming, and cross-subsystem completeness
  inp <- whep::whep_inputs
  testthat::expect_identical(anyDuplicated(inp$alias), 0L)
  testthat::expect_false(anyNA(inp$alias))
  testthat::expect_identical(inp$alias, stringr::str_trim(inp$alias))
  testthat::expect_true(all(nzchar(inp$alias)))

  expected_aliases <- unique(c(
    whep:::.polity_keyed_pin_aliases(),
    whep:::.legacy_reference_aliases(),
    whep:::.predecessor_batch_aliases(),
    unname(whep:::.spatial_input_aliases())
  ))
  testthat::expect_true(all(expected_aliases %in% inp$alias))

  # 2. Invalid character/empty path arguments to whep_registry abort cleanly
  for (bad_path in list(NA_character_, NULL, character(0L))) {
    testthat::expect_error(
      whep::whep_registry(bad_path),
      class = "whep_registry_error"
    )
  }

  # 3. Restricted registry rows: valid relative paths pass, traversals & wrong
  #    URLs / access values / non-text public_alternative are refused
  valid_res <- tibble::tribble(
    ~alias,  ~board_url,                                                   ~version,                  ~access,      ~public_alternative,
    "pub_a", "https://saco.csic.es/public.php/dav/files/Tok/a/b/_pins.yaml", "20250714T123343Z-114b5", "public",     NA_character_,
    "res_a", "restricted:sub/dir/_pins.yaml",                                 "",                      "restricted", "pub_a",
    "res_b", "restricted:_pins.yaml",                                         "latest",                "restricted", NA_character_
  )
  checked_res <- whep:::.validate_registry(valid_res)
  testthat::expect_identical(nrow(checked_res), 3L)

  bad_res_urls <- c(
    "restricted:../secret/_pins.yaml",
    "restricted:dir/%2e%2e/_pins.yaml",
    "restricted:dir\\sub/_pins.yaml",
    "restricted:dir/_pins.yaml?x=1",
    "https://saco.csic.es/public.php/dav/files/Tok/_pins.yaml"
  )
  for (u in bad_res_urls) {
    bad_tbl <- tibble::tibble(
      alias = "r1",
      board_url = u,
      version = "",
      access = "restricted"
    )
    testthat::expect_error(
      whep:::.validate_registry(bad_tbl),
      class = "whep_registry_error",
      info = u
    )
  }
  # Public row with restricted: URL is refused
  testthat::expect_error(
    whep:::.validate_registry(tibble::tibble(
      alias = "p1",
      board_url = "restricted:folder/_pins.yaml",
      version = "",
      access = "public"
    )),
    class = "whep_registry_error"
  )
  # Invalid access value & non-text public_alternative are refused
  for (bad_acc in list("private", NA_character_, 1L)) {
    testthat::expect_error(
      whep:::.validate_registry(tibble::tibble(
        alias = "a",
        board_url = .test_board_url(),
        version = "",
        access = bad_acc
      )),
      class = "whep_registry_error"
    )
  }
  testthat::expect_error(
    whep:::.validate_registry(tibble::tibble(
      alias = "a",
      board_url = .test_board_url(),
      version = "",
      public_alternative = 42
    )),
    class = "whep_registry_error"
  )

  # 4. Version regex boundary rejections (4/6 hex chars, trailing space)
  for (bad_v in c(
    "20250714T123343Z-114b",
    "20250714T123343Z-114b56",
    "20250714T123343Z-114b5 "
  )) {
    testthat::expect_error(
      whep:::.validate_registry(.test_registry(version = bad_v)),
      class = "whep_registry_error",
      info = bad_v
    )
  }

  # 5. data.table input to .validate_registry is immutable and returns tbl_df
  reg_dt <- data.table::data.table(
    alias = "a",
    board_url = .test_board_url(),
    version = NA,
    notes = "keep_me"
  )
  dt_snap <- serialize(reg_dt, NULL)
  reg_out <- whep:::.validate_registry(reg_dt)
  testthat::expect_identical(serialize(reg_dt, NULL), dt_snap)
  testthat::expect_s3_class(reg_out, "tbl_df")
  testthat::expect_identical(reg_out$version, NA_character_)
  testthat::expect_identical(reg_out$notes, "keep_me")
})

testthat::test_that(".choose_version, .pins_cache_base, and cache lookup helpers uphold precedence", {
  # 1. .choose_version remaining edge combinations
  testthat::expect_null(whep:::.choose_version("latest", NULL))
  testthat::expect_null(whep:::.choose_version(character(0L), NULL))
  testthat::expect_null(whep:::.choose_version("", "latest"))
  testthat::expect_identical(
    whep:::.choose_version(NA_character_, "20250101T000000Z-abcde"),
    "20250101T000000Z-abcde"
  )

  # 2. .pins_cache_base env-var precedence:
  #    R_CONFIG_ACTIVE / PINS_USE_CACHE > PINS_CACHE_DIR > rappdirs default
  custom_dir <- withr::local_tempdir()
  withr::with_envvar(
    c(
      R_CONFIG_ACTIVE = "test",
      PINS_USE_CACHE = NA,
      PINS_CACHE_DIR = custom_dir
    ),
    testthat::expect_equal(
      fs::path(whep:::.pins_cache_base()),
      fs::path(tempdir(), "pins")
    )
  )
  withr::with_envvar(
    c(
      R_CONFIG_ACTIVE = NA,
      PINS_USE_CACHE = "1",
      PINS_CACHE_DIR = custom_dir
    ),
    testthat::expect_equal(
      fs::path(whep:::.pins_cache_base()),
      fs::path(tempdir(), "pins")
    )
  )
  withr::with_envvar(
    c(R_CONFIG_ACTIVE = NA, PINS_USE_CACHE = NA, PINS_CACHE_DIR = NA),
    testthat::expect_equal(
      fs::path(whep:::.pins_cache_base()),
      fs::path(rappdirs::user_cache_dir("pins"))
    )
  )

  # 3. .cached_version_of edge cases & .latest_cached_version 3-version order
  cache_root <- .local_pin_cache_root()
  pin_url <- .pin_url_for("commodity_balance_sheet")
  # Non-existent url subdir -> NULL
  testthat::expect_null(whep:::.latest_cached_version(pin_url))

  d1 <- .write_fake_pin_cache(cache_root, pin_url, "20230101T000000Z", "11111")
  d2 <- .write_fake_pin_cache(cache_root, pin_url, "20250601T120000Z", "22222")
  d3 <- .write_fake_pin_cache(cache_root, pin_url, "20240601T120000Z", "33333")
  testthat::expect_identical(
    whep:::.latest_cached_version(pin_url),
    "20250601T120000Z-22222"
  )
  testthat::expect_identical(
    whep:::.cached_version_of(d1, pin_url),
    "20230101T000000Z-11111"
  )
  # Wrong pin URL hash -> NA_character_
  testthat::expect_true(is.na(
    whep:::.cached_version_of(d2, "https://example.org/other/")
  ))
  # Missing required YAML field -> NA_character_
  partial_dir <- fs::dir_create(fs::path(cache_root, "url", "partial000"))
  yaml::write_yaml(
    list(created = "20250101T000000Z"),
    fs::path(partial_dir, "data.txt")
  )
  testthat::expect_true(is.na(whep:::.cached_version_of(partial_dir, pin_url)))
  testthat::expect_true(fs::dir_exists(d3))

  # 4. .get_cache_paths hit vs miss preserves original_error message
  fi <- whep:::.fetch_file_info("commodity_balance_sheet", whep::whep_inputs)
  testthat::expect_warning(
    hit_paths <- whep:::.get_cache_paths(
      fi,
      "commodity_balance_sheet",
      "20250601T120000Z-22222",
      simpleError("dns timeout")
    ),
    "Using cached local copy"
  )
  testthat::expect_true(any(stringr::str_ends(hit_paths, "pinned.parquet")))
  err_miss <- testthat::expect_error(
    whep:::.get_cache_paths(
      fi,
      "commodity_balance_sheet",
      "99990101T000000Z-00000",
      simpleError("dns timeout")
    ),
    "No local cached copy"
  )
  testthat::expect_match(conditionMessage(err_miss), "dns timeout")
})

testthat::test_that(".read_file handles csv, tgz, nc, nc4, raw, pushdown, and year guards offline", {
  tmpdir <- withr::local_tempdir()
  csv_df <- tibble::tibble(
    vintage = c(2001L, 2002L, 2003L, 2004L),
    val = c(10, 20, 30, 40)
  )
  csv_path <- fs::path(tmpdir, "sample.csv")
  readr::write_csv(csv_df, csv_path)

  # 1. CSV year filtering honours custom year_col and non-contiguous years
  csv_sub <- whep:::.read_file(
    csv_path,
    "csv",
    years = c(2001L, 2004L),
    year_col = "vintage"
  )
  testthat::expect_identical(as.integer(csv_sub$vintage), c(2001L, 2004L))
  testthat::expect_equal(csv_sub$val, c(10, 40))
  testthat::expect_error(
    whep:::.read_file(csv_path, "csv", years = 2001L, year_col = "missing_yr"),
    class = "whep_year_filter_error"
  )

  # 2. tgz extraction and refusal of years on archives & path-returning formats
  mem_dir <- withr::local_tempdir()
  mem_file <- fs::path(mem_dir, "inner.txt")
  readr::write_lines("payload", mem_file)
  tgz_path <- fs::path(tmpdir, "bundle.tgz")
  utils::tar(tgz_path, files = mem_file, compression = "gzip")
  extracted <- whep:::.read_file(tgz_path, "tgz")
  testthat::expect_true(any(fs::path_file(extracted) == "inner.txt"))
  testthat::expect_error(
    whep:::.read_file(tgz_path, "tgz", years = 2001L),
    "cannot be applied"
  )

  nc_path <- fs::path(tmpdir, "grid.nc")
  nc4_path <- fs::path(tmpdir, "grid.nc4")
  raw_path <- fs::path(tmpdir, "blob.raw")
  readr::write_lines("x", nc_path)
  readr::write_lines("x", nc4_path)
  readr::write_lines("x", raw_path)
  testthat::expect_identical(whep:::.read_file(nc_path, "nc"), nc_path)
  testthat::expect_identical(whep:::.read_file(nc4_path, "nc4"), nc4_path)
  testthat::expect_identical(whep:::.read_file(raw_path, "raw"), raw_path)
  for (ext in c("nc", "nc4", "raw")) {
    p <- switch(ext, nc = nc_path, nc4 = nc4_path, raw = raw_path)
    testthat::expect_error(
      whep:::.read_file(p, ext, years = 2001L),
      "cannot be applied"
    )
  }

  # Missing known format lists non-bookkeeping formats only (not txt/yaml)
  err_fmt <- testthat::expect_error(
    whep:::.read_file(
      c(csv_path, fs::path(tmpdir, "data.txt"), fs::path(tmpdir, "_pins.yaml")),
      "parquet"
    ),
    "no \"parquet\" file"
  )
  testthat::expect_match(conditionMessage(err_fmt), "csv")
  testthat::expect_false(grepl("yaml", conditionMessage(err_fmt), fixed = TRUE))

  # 3. .read_file("parquet") honours active .with_read_pushdown() spec
  pq_path <- fs::path(tmpdir, "push.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(year = 2001L:2003L, grp = c("a", "b", "a"), v = 1:3),
    pq_path
  )
  pushed <- whep:::.with_read_pushdown(
    whep:::.read_file(pq_path, "parquet", years = c(2001L, 2003L)),
    col_select = c("grp", "v"),
    row_filter = list(list(grp = "a"))
  )
  testthat::expect_identical(names(pushed), c("grp", "v"))
  testthat::expect_equal(pushed$v, c(1L, 3L))
})

testthat::test_that(".read_parquet_years matches in-memory filtering across types, clauses, and empty tables", {
  base_df <- tibble::tribble(
    ~Year, ~Element,     ~Unit, ~Value, ~Extra,
    2001L, "Production", "t",   10,     "a",
    2002L, "Production", "t",   20,     "b",
    2002L, "Food",       "kg",  25,     "c",
    2003L, "Feed",       "t",   30,     "d",
    2004L, "Food",       "t",   40,     "e"
  )
  pq_int <- withr::local_tempfile(fileext = ".parquet")
  pq_dbl <- withr::local_tempfile(fileext = ".parquet")
  pq_chr <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(base_df, pq_int)
  nanoparquet::write_parquet(
    dplyr::mutate(base_df, Year = as.double(.data$Year)),
    pq_dbl
  )
  nanoparquet::write_parquet(
    dplyr::mutate(base_df, Year = as.character(.data$Year)),
    pq_chr
  )

  # Parity check across year storage types, year requests, col_select & filters
  filter_cases <- list(
    list(years = c(2001L, 2003L), cols = c("Year", "Value"), rf = NULL),
    list(
      years = c(2002L, 2002L, 2004L),
      cols = c("Element", "Value"),
      rf = list(list(Unit = "t"))
    ),
    list(
      years = 2001L:2004L,
      cols = NULL,
      rf = list(list(Element = c("Production", "Feed"), Unit = "kg"))
    ),
    list(years = 2001L:2004L, cols = c("Year", "Value"), rf = list(list())),
    list(
      years = 2001L:2004L,
      cols = c("Year", "Value"),
      rf = list(list(Element = character(0L)))
    ),
    list(years = 1990L, cols = c("Year", "Value"), rf = NULL)
  )
  for (pq in c(pq_int, pq_dbl, pq_chr)) {
    full_mem <- tibble::as_tibble(nanoparquet::read_parquet(pq))
    for (tc in filter_cases) {
      got <- whep:::.read_parquet_years(
        pq,
        years = tc$years,
        year_col = "Year",
        col_select = tc$cols,
        row_filter = tc$rf
      )
      ref <- full_mem |>
        whep:::.apply_df_row_filter(tc$rf) |>
        whep:::.filter_years_if_present(tc$years, year_col = "Year")
      if (!is.null(tc$cols)) {
        ref <- dplyr::select(ref, dplyr::all_of(tc$cols))
      }
      testthat::expect_equal(got, ref)
    }
  }

  # All-NA years uses fast empty path and honours col_select
  na_out <- whep:::.read_parquet_years(
    pq_int,
    years = c(NA_integer_, NA_integer_),
    year_col = "Year",
    col_select = c("Element", "Value")
  )
  testthat::expect_identical(nrow(na_out), 0L)
  testthat::expect_identical(names(na_out), c("Element", "Value"))

  # Zero-row parquet (integer and character year) returns typed 0-row tibble
  pq0_int <- withr::local_tempfile(fileext = ".parquet")
  pq0_chr <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(base_df[0L, ], pq0_int)
  nanoparquet::write_parquet(
    dplyr::mutate(base_df[0L, ], Year = as.character(.data$Year)),
    pq0_chr
  )
  testthat::expect_identical(
    nrow(whep:::.read_parquet_years(pq0_int, 2001L, year_col = "Year")),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.read_parquet_years(pq0_chr, 2001L, year_col = "Year")),
    0L
  )

  # .apply_df_row_filter on 0-row tibble is a clean no-op
  testthat::expect_identical(
    whep:::.apply_df_row_filter(base_df[0L, ], list(list(Unit = "t"))),
    base_df[0L, ]
  )
})

testthat::test_that("polity SHA256 guards, restricted upload refusals, and error classification work offline", {
  # 1. .read_pin_polities_sha256 edge cases
  testthat::expect_null(whep:::.read_pin_polities_sha256(character(0L)))
  testthat::expect_null(whep:::.read_pin_polities_sha256(123))

  meta_dir <- withr::local_tempdir()
  pq_stub <- fs::path(meta_dir, "stub.parquet")
  testthat::expect_null(whep:::.read_pin_polities_sha256(pq_stub))

  readr::write_lines(
    "user:\n  polities_sha256: [",
    fs::path(meta_dir, "data.txt")
  )
  testthat::expect_null(whep:::.read_pin_polities_sha256(pq_stub))

  yaml::write_yaml(
    list(user = list(polities_sha256 = "")),
    fs::path(meta_dir, "data.txt")
  )
  testthat::expect_null(whep:::.read_pin_polities_sha256(pq_stub))

  yaml::write_yaml(
    list(user = list(polities_sha256 = 123L)),
    fs::path(meta_dir, "data.txt")
  )
  testthat::expect_null(whep:::.read_pin_polities_sha256(pq_stub))

  # 2. .check_pin_polities_sha256 skips when expected_sha is NULL or empty
  testthat::expect_no_warning(
    testthat::expect_true(
      whep:::.check_pin_polities_sha256(
        "admin-shares",
        pq_stub,
        expected_sha = NULL
      )
    )
  )
  testthat::expect_no_warning(
    testthat::expect_true(
      whep:::.check_pin_polities_sha256(
        "admin-shares",
        pq_stub,
        expected_sha = ""
      )
    )
  )

  # 3. whep_read_file skips SHA256 guard for custom registry even on polity alias,
  #    and runs SHA256 guard for default registry (registry = NULL)
  board <- .local_test_board("admin-shares", list(tibble::tibble(x = 1L)))
  .serve_test_board(board)
  testthat::expect_no_warning(
    suppressMessages(
      whep::whep_read_file(
        "admin-shares",
        registry = .test_registry("admin-shares")
      )
    )
  )

  pq_dir <- withr::local_tempdir()
  pq_file <- fs::path(pq_dir, "admin-shares.parquet")
  nanoparquet::write_parquet(tibble::tibble(x = 1L), pq_file)
  testthat::with_mocked_bindings(
    testthat::expect_warning(
      suppressMessages(whep::whep_read_file("admin-shares")),
      class = "whep_warn_pin_polities_sha256_missing"
    ),
    .download_input = function(...) pq_file,
    .package = "whep"
  )

  # 4. .create_pin_version refuses restricted data before touching the board
  board_tmp <- pins::board_temp(versioned = TRUE)
  res_tbl <- whep::whep_carry_access(
    tibble::tibble(x = 1L),
    tibble::tibble(data_access = "restricted")
  )
  res_dt <- whep::whep_carry_access(
    data.table::data.table(x = 1L),
    tibble::tibble(data_access = "restricted")
  )
  res_col <- tibble::tibble(x = 1L, data_access = "restricted")
  for (obj in list(res_tbl, res_dt, res_col)) {
    testthat::expect_error(
      whep:::.create_pin_version(obj, board_tmp, "should-not-upload"),
      class = "whep_restricted_publish"
    )
  }
  testthat::expect_length(pins::pin_list(board_tmp), 0L)

  # 5. Restricted provenance propagates on path-returning whep_read_file types
  nc_file <- fs::path(pq_dir, "secret.nc")
  readr::write_lines("nc", nc_file)
  attr(nc_file, "data_access") <- "restricted"
  testthat::with_mocked_bindings(
    {
      got_nc <- suppressMessages(whep::whep_read_file(
        "read_example",
        type = "nc"
      ))
      testthat::expect_identical(whep::whep_data_access(got_nc), "restricted")
      testthat::expect_identical(attr(got_nc, "data_access"), "restricted")
    },
    .download_input = function(...) nc_file,
    .package = "whep"
  )

  # 6. .download_restricted & .input_versions classify HTTP errors cleanly
  fake_access <- list(
    board = board_tmp,
    file_info = list(
      alias = "secret_pin",
      public_alternative = "read_example"
    ),
    data_access = "restricted"
  )
  err_cases <- list(
    list(cls = "http_401", reason = "unauthorised"),
    list(cls = "http_404", reason = "missing"),
    list(cls = "simpleError", reason = "unreachable")
  )
  for (ec in err_cases) {
    testthat::with_mocked_bindings(
      {
        e1 <- testthat::expect_error(
          whep:::.download_restricted(fake_access, NULL),
          class = "whep_restricted_unavailable"
        )
        testthat::expect_identical(e1$reason, ec$reason)
        e2 <- testthat::expect_error(
          whep:::.input_versions(board_tmp, fake_access),
          class = "whep_restricted_unavailable"
        )
        testthat::expect_identical(e2$reason, ec$reason)
      },
      pin_download = function(...) rlang::abort("fail", class = ec$cls),
      pin_versions = function(...) rlang::abort("fail", class = ec$cls),
      .package = "pins"
    )
  }

  # 7. .resolve_whep_path rejects regular file when must_exist = TRUE and
  #    returns NULL on NA_character_ when required = FALSE
  reg_file <- withr::local_tempfile()
  readr::write_lines("not a dir", reg_file)
  testthat::expect_error(
    whep:::.resolve_whep_path(
      reg_file,
      "WHEP_TEST_PATH_DIR",
      must_exist = TRUE,
      class = "whep_test_not_dir"
    ),
    "does not exist",
    class = "whep_test_not_dir"
  )
  withr::local_envvar(WHEP_TEST_PATH_DIR = "/from/env")
  testthat::expect_null(
    whep:::.resolve_whep_path(
      NA_character_,
      "WHEP_TEST_PATH_DIR",
      required = FALSE
    )
  )
})

# ---- Bugfix regression tests (whep#2168 bugs 15-20) --------------------------

testthat::test_that(".choose_version handles NA, length-0, and blank user_version cleanly", {
  frozen <- "20250101T000000Z-aaaaa"
  testthat::expect_identical(
    whep:::.choose_version(frozen, NA_character_),
    frozen
  )
  testthat::expect_identical(
    whep:::.choose_version(frozen, character(0L)),
    frozen
  )
  testthat::expect_identical(
    whep:::.choose_version(frozen, ""),
    frozen
  )
  testthat::expect_identical(
    whep:::.choose_version(frozen, "   "),
    frozen
  )
  testthat::expect_null(whep:::.choose_version("", ""))
  testthat::expect_null(whep:::.choose_version(NA_character_, NA_character_))
  testthat::expect_null(whep:::.choose_version("latest", character(0L)))
  testthat::expect_null(whep:::.choose_version(c(a = "latest"), NULL))
  testthat::expect_null(whep:::.choose_version(frozen, c(u = "latest")))
})

testthat::test_that(".read_pin_polities_sha256 handles scalar user YAML without crashing", {
  d <- withr::local_tempdir()
  readr::write_lines("user: plain_string", fs::path(d, "data.txt"))
  pq <- fs::path(d, "data.parquet")
  testthat::expect_null(whep:::.read_pin_polities_sha256(pq))
  testthat::expect_warning(
    whep:::.check_pin_polities_sha256(
      "polycell_support",
      pq,
      expected_sha = "abc123"
    ),
    class = "whep_warn_pin_polities_sha256_missing"
  )

  d2 <- withr::local_tempdir()
  readr::write_lines("plain_root_scalar", fs::path(d2, "data.txt"))
  testthat::expect_null(
    whep:::.read_pin_polities_sha256(fs::path(d2, "data.parquet"))
  )
})

testthat::test_that("whep_registry raises whep_registry_error on non-character and directory paths", {
  testthat::local_reproducible_output()
  testthat::expect_error(
    whep::whep_registry(123),
    class = "whep_registry_error"
  )
  testthat::expect_error(
    whep::whep_registry(c("a.csv", "b.csv")),
    class = "whep_registry_error"
  )
  d <- withr::local_tempdir()
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::whep_registry(d),
      class = "whep_registry_error"
    )
  )
})

testthat::test_that(".read_file supports type = 'raw' on non-.raw paths and omits NA format hint", {
  tmpdir <- withr::local_tempdir()
  csv_p <- fs::path(tmpdir, "a.csv")
  pq_p <- fs::path(tmpdir, "a.parquet")
  meta_p <- fs::path(tmpdir, "data.txt")
  yaml_p <- fs::path(tmpdir, "_pins.yaml")

  # type = "raw" returns non-bookkeeping file paths without requiring .raw suffix
  raw_out <- whep:::.read_file(c(csv_p, pq_p, meta_p, yaml_p), "raw")
  testthat::expect_identical(raw_out, c(csv_p, pq_p))
  testthat::expect_error(
    whep:::.read_file(c(csv_p, pq_p), "raw", years = 2001L),
    "cannot be applied"
  )

  # Missing known format when only bookkeeping files exist does not print NA
  err <- testthat::expect_error(
    whep:::.read_file(c(meta_p, yaml_p), "csv"),
    "no \"csv\" file"
  )
  testthat::expect_false(grepl(
    "type = \"NA\"",
    conditionMessage(err),
    fixed = TRUE
  ))
  testthat::expect_error(
    whep:::.read_file(c(meta_p, yaml_p), "raw"),
    "no \"raw\" file"
  )
})

testthat::test_that(".resolve_whep_path guards length-0, length->1, and whitespace-only paths", {
  withr::local_envvar(WHEP_TEST_PATH_DIR = "/from/env")
  for (bad in list(character(0L), c("a", "b"), "   ", "\t\n")) {
    testthat::expect_null(
      whep:::.resolve_whep_path(
        bad,
        "WHEP_TEST_PATH_DIR",
        required = FALSE
      )
    )
    testthat::expect_error(
      whep:::.resolve_whep_path(
        bad,
        "WHEP_TEST_PATH_DIR",
        required = TRUE,
        class = "whep_test_bad_path"
      ),
      class = "whep_test_bad_path"
    )
  }
})

testthat::test_that(".validate_registry strips .internal.selfref from data.table inputs", {
  dt <- data.table::data.table(
    alias = "a",
    board_url = "https://saco.csic.es/public.php/dav/files/Tok/_pins.yaml",
    version = NA
  )
  out <- whep:::.validate_registry(dt)
  testthat::expect_identical(class(out), c("tbl_df", "tbl", "data.frame"))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
})

testthat::test_that(".read_parquet_years combines year pushdown, col_select, and row_filter (#140)", {
  testthat::skip_if_not_installed("arrow")
  pq <- withr::local_tempfile(fileext = ".parquet")
  tbl <- tibble::tibble(
    Year = rep(2010L:2015L, each = 4L),
    Item = rep(c("Wheat", "Maize", "Rice", "Soy"), times = 6L),
    Element = rep(c("Production", "Area"), times = 12L),
    Value = seq_len(24L) * 1.5
  )
  arrow::write_parquet(tbl, pq, chunk_size = 8L)

  # Non-contiguous years + row_filter + col_select excluding Year column.
  sub_no_yr <- whep:::.read_parquet_years(
    pq,
    years = c(2011L, 2014L),
    year_col = "Year",
    col_select = c("Item", "Value"),
    row_filter = list(
      list(Item = c("Wheat", "Rice")),
      list(Element = "Production")
    )
  )
  expected <- tbl |>
    dplyr::filter(
      .data$Year %in% c(2011L, 2014L),
      .data$Item %in% c("Wheat", "Rice"),
      .data$Element == "Production"
    ) |>
    dplyr::select("Item", "Value")
  testthat::expect_identical(sub_no_yr, expected)
  testthat::expect_false("Year" %in% names(sub_no_yr))

  # Contiguous year range with Year included in col_select.
  sub_yr <- whep:::.read_parquet_years(
    pq,
    years = 2012L:2013L,
    year_col = "Year",
    col_select = c("Year", "Item", "Value")
  )
  testthat::expect_identical(
    sub_yr,
    tbl |>
      dplyr::filter(.data$Year %in% 2012L:2013L) |>
      dplyr::select("Year", "Item", "Value")
  )
})
