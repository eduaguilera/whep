testthat::test_that(".pins_has_expired returns TRUE for NULL", {
  testthat::expect_true(.pins_has_expired(NULL))
})

testthat::test_that(".pins_has_expired returns TRUE for past times", {
  past <- unclass(Sys.time()) - 1000
  testthat::expect_true(.pins_has_expired(past))
})

testthat::test_that(".pins_has_expired returns FALSE for future times", {
  future <- unclass(Sys.time()) + 100000
  testthat::expect_false(.pins_has_expired(future))
})

testthat::test_that(".pins_http_date returns NULL for NULL input", {
  testthat::expect_null(.pins_http_date(NULL))
})

testthat::test_that(".pins_http_date returns formatted date string", {
  t <- as.POSIXct("2024-01-15 10:30:00", tz = "UTC")
  result <- .pins_http_date(t)

  testthat::expect_type(result, "character")
  testthat::expect_true(
    stringr::str_detect(result, "Mon, 15 Jan 2024")
  )
  testthat::expect_true(
    stringr::str_detect(result, "UTC")
  )
})

testthat::test_that(".pins_to_utf8 handles character vectors", {
  result <- .pins_to_utf8(c("hello", "world"))
  testthat::expect_equal(result, c("hello", "world"))
})

testthat::test_that(".pins_to_utf8 handles nested lists", {
  input <- list(a = "text", b = list(c = "nested"))
  result <- .pins_to_utf8(input)

  testthat::expect_equal(result$a, "text")
  testthat::expect_equal(result$b$c, "nested")
})

testthat::test_that(".pins_to_utf8 returns non-char non-list as-is", {
  testthat::expect_equal(.pins_to_utf8(42), 42)
  testthat::expect_equal(.pins_to_utf8(TRUE), TRUE)
})

testthat::test_that(".pins_read_cache returns empty list for missing file", {
  result <- .pins_read_cache(
    tempfile(fileext = ".yaml")
  )
  testthat::expect_equal(result, list())
})

testthat::test_that(".pins_read_cache reads existing yaml cache", {
  path <- tempfile(fileext = ".yaml")
  yaml::write_yaml(
    list("https://example.com" = list(etag = "abc")),
    path
  )
  result <- .pins_read_cache(path)

  testthat::expect_true(
    "https://example.com" %in% names(result)
  )
  testthat::expect_equal(
    result[["https://example.com"]]$etag,
    "abc"
  )
})

testthat::test_that(".pins_update_cache writes and returns value", {
  path <- tempfile(fileext = ".yaml")
  value <- list(expires = 999, etag = "test")
  result <- .pins_update_cache(
    path,
    "my_key",
    value
  )

  testthat::expect_equal(result, value)
  cache <- .pins_read_cache(path)
  testthat::expect_equal(cache$my_key$etag, "test")
})

testthat::test_that(".pins_is_success_status accepts the whole 2xx range", {
  # Upstream pins-r only accepted status 200 exactly; 201 (Created) and 206
  # (Partial Content) are real successes that must not be treated as
  # download failures (whep#172).
  testthat::expect_true(.pins_is_success_status(200L))
  testthat::expect_true(.pins_is_success_status(201L))
  testthat::expect_true(.pins_is_success_status(206L))
  testthat::expect_false(.pins_is_success_status(199L))
  testthat::expect_false(.pins_is_success_status(300L))
  testthat::expect_false(.pins_is_success_status(304L))
  testthat::expect_false(.pins_is_success_status(404L))
})

testthat::test_that(".pins_show_progress returns FALSE in non-interactive", {
  testthat::local_mocked_bindings(
    .pins_is_interactive = function() FALSE,
    .package = "whep"
  )
  testthat::expect_false(whep:::.pins_show_progress())
  testthat::expect_false(whep:::.pins_show_progress(size = 10^8))
})

testthat::test_that(".pins_show_progress handles >2 GiB string sizes", {
  testthat::local_mocked_bindings(
    .pins_is_interactive = function() TRUE,
    .package = "whep"
  )
  withr::local_options(list(pins.progress = NULL, pins.progress.size = 10^7))
  testthat::expect_no_warning(
    res_big <- whep:::.pins_show_progress(size = "3000000000")
  )
  testthat::expect_true(res_big)
  testthat::expect_no_warning(
    res_bad <- whep:::.pins_show_progress(size = "unknown")
  )
  testthat::expect_false(res_bad)
  testthat::expect_no_warning(
    res_na <- whep:::.pins_show_progress(size = NA_real_)
  )
  testthat::expect_false(res_na)
})

testthat::test_that("pins time/status helpers handle NA and bad input", {
  testthat::expect_true(whep:::.pins_has_expired(NA_real_))
  testthat::expect_true(whep:::.pins_has_expired(NaN))
  testthat::expect_true(whep:::.pins_has_expired(list()))
  testthat::expect_true(whep:::.pins_has_expired(numeric(0)))
  testthat::expect_true(whep:::.pins_has_expired("2024-01-01"))
  testthat::expect_true(whep:::.pins_has_expired(c(1, 2)))

  testthat::expect_identical(whep:::.pins_is_success_status(NA_integer_), FALSE)
  testthat::expect_identical(whep:::.pins_is_success_status(NaN), FALSE)
  testthat::expect_identical(whep:::.pins_is_success_status(Inf), FALSE)
  testthat::expect_identical(whep:::.pins_is_success_status(NULL), FALSE)
  testthat::expect_identical(
    whep:::.pins_is_success_status(c(200L, NA_integer_, 404L)),
    c(TRUE, FALSE, FALSE)
  )

  testthat::expect_null(whep:::.pins_http_date(NA_real_))
  testthat::expect_null(whep:::.pins_http_date(NaN))
  testthat::expect_null(whep:::.pins_http_date(numeric(0)))
  testthat::expect_null(whep:::.pins_http_date("not-a-time"))
})

testthat::test_that(".pins_read_cache handles empty/corrupt/dir YAML", {
  empty_file <- withr::local_tempfile(fileext = ".yaml")
  file.create(empty_file)
  testthat::expect_identical(whep:::.pins_read_cache(empty_file), list())

  corrupt_file <- withr::local_tempfile(fileext = ".yaml")
  writeLines("a: [unclosed", corrupt_file)
  testthat::expect_warning(
    res_corrupt <- whep:::.pins_read_cache(corrupt_file),
    "cache"
  )
  testthat::expect_identical(res_corrupt, list())

  scalar_file <- withr::local_tempfile(fileext = ".yaml")
  writeLines("just-a-string", scalar_file)
  testthat::expect_warning(
    res_scalar <- whep:::.pins_read_cache(scalar_file),
    "cache"
  )
  testthat::expect_identical(res_scalar, list())

  testthat::expect_error(
    whep:::.pins_read_cache(withr::local_tempdir()),
    "directory"
  )

  nested <- file.path(withr::local_tempdir(), "sub", "cache.yaml")
  whep:::.pins_write_yaml(list(k = "v"), nested)
  testthat::expect_identical(whep:::.pins_read_cache(nested)$k, "v")
})

testthat::test_that(".pins_cache_touch validates dir and honors time", {
  testthat::expect_error(
    whep:::.pins_cache_touch(NULL, list(local = list(dir = NULL))),
    "dir"
  )
  testthat::expect_error(
    whep:::.pins_cache_touch(NULL, list(local = list(dir = NA_character_))),
    "dir"
  )
  missing_dir <- file.path(withr::local_tempdir(), "nested_cache")
  t_custom <- as.POSIXct("2024-01-15 10:30:00", tz = "UTC")
  whep:::.pins_cache_touch(
    NULL,
    list(local = list(dir = missing_dir)),
    time = t_custom
  )
  data_txt <- file.path(missing_dir, "data.txt")
  testthat::expect_true(file.exists(data_txt))
  info <- fs::file_info(data_txt)
  testthat::expect_equal(
    as.numeric(info$access_time),
    as.numeric(t_custom),
    tolerance = 2
  )
})

testthat::test_that(".pins_http_download cleans tmp and bad cache", {
  td <- withr::local_tempdir()
  url <- "https://example.com/item.rds"
  state <- new.env(parent = emptyenv())
  state$tmp_paths <- character()
  state$calls <- 0L

  mock_get_200 <- function(url, ...) {
    state$calls <- state$calls + 1L
    dots <- list(...)
    for (el in dots) {
      if (inherits(el, "request") && !is.null(el$output$path)) {
        state$tmp_paths <- c(state$tmp_paths, el$output$path)
        writeLines("fresh-payload", el$output$path)
      }
    }
    structure(
      list(
        url = url,
        status_code = 200L,
        headers = structure(list(), class = c("insensitive", "list"))
      ),
      class = "response"
    )
  }

  # Stale cache pointing at deleted file must re-download and remove tmp_path.
  cache_path <- fs::path(td, "download-cache.yaml")
  whep:::.pins_update_cache(
    cache_path,
    url,
    list(expires = 9e9, path = fs::path(td, "deleted.rds"))
  )
  testthat::local_mocked_bindings(
    GET = mock_get_200,
    cache_info = function(req) {
      list(cacheable = NA, expires = integer(0), etag = NULL, modified = NULL)
    },
    .package = "httr"
  )
  got <- suppressMessages(whep:::.pins_http_download(url, td, "item.rds"))
  testthat::expect_true(file.exists(got))
  testthat::expect_identical(readLines(got), "fresh-payload")
  testthat::expect_equal(state$calls, 1L)
  testthat::expect_false(any(file.exists(state$tmp_paths)))

  # Missing path_dir must be created cleanly on download.
  new_dir <- fs::path(td, "created_on_demand")
  got_new <- suppressMessages(
    whep:::.pins_http_download(url, new_dir, "item.rds")
  )
  testthat::expect_true(file.exists(got_new))
  testthat::expect_identical(readLines(got_new), "fresh-payload")

  # Corrupt scalar cache entry must be treated as miss, not crash.
  td_bad <- withr::local_tempdir()
  yaml::write_yaml(
    stats::setNames(list("corrupt"), url),
    fs::path(td_bad, "download-cache.yaml")
  )
  got_bad <- suppressMessages(
    whep:::.pins_http_download(url, td_bad, "item.rds")
  )
  testthat::expect_identical(readLines(got_bad), "fresh-payload")

  # HTTP 304 without a valid local cache must fail, not return NULL.
  td_304 <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    GET = function(url, ...) {
      structure(list(url = url, status_code = 304L), class = "response")
    },
    .package = "httr"
  )
  testthat::expect_error(
    whep:::.pins_http_download(
      url,
      td_304,
      "item.rds",
      on_failure = function(req) cli::cli_abort("http failure")
    ),
    "http failure"
  )

  # use_cache_on_failure = NA with expired cache must re-throw error.
  td_na <- withr::local_tempdir()
  cached_f <- fs::path(td_na, "item.rds")
  writeLines("old", cached_f)
  whep:::.pins_update_cache(
    fs::path(td_na, "download-cache.yaml"),
    url,
    list(expires = 1000, path = cached_f)
  )
  testthat::local_mocked_bindings(
    GET = function(url, ...) stop("network down"),
    .package = "httr"
  )
  testthat::expect_error(
    whep:::.pins_http_download(
      url,
      td_na,
      "item.rds",
      use_cache_on_failure = NA
    ),
    "network down"
  )
})
