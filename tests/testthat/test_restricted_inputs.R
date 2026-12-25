# Restricted input datasets (#1386). Everything here is offline: the registry,
# the board and the HTTP probe are stubbed. The one real read is the smoke
# test at the bottom, which runs only when WHEP_RESTRICTED_BOARD is set.

.mock_available_board <- function(board, env = parent.frame()) {
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(...) "available",
    .build_board_with_progress = function(...) board,
    .env = env
  )
}

# Explicit choice: public stays public --------------------------------------

testthat::test_that("a public input is read unchanged, with no marks", {
  result <- suppressMessages(whep_read_file("read_example"))

  testthat::expect_false("data_access" %in% names(result))
  testthat::expect_null(attr(result, "whep_access"))
})

testthat::test_that("every registry row is public on main", {
  testthat::expect_true(all(whep::whep_inputs$access == "public"))
  testthat::expect_true(all(is.na(whep::whep_inputs$public_alternative)))
})

# Restricted chosen and available --------------------------------------------

testthat::test_that("a restricted alias reads the board and records it", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  result <- suppressMessages(whep_read_file("restricted_toy"))

  testthat::expect_equal(nrow(result), 3L)
  testthat::expect_equal(unique(result$data_access), "restricted")
  testthat::expect_identical(attr(result, "whep_access"), "restricted")
})

testthat::test_that("the csv read is marked too", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  result <- suppressMessages(whep_read_file("restricted_toy", type = "csv"))

  testthat::expect_equal(result$data_access, rep("restricted", 3L))
})

testthat::test_that("a returned path carries the mark as attributes", {
  path <- .mark_access("pins/restricted_toy.nc", "restricted")

  testthat::expect_identical(attr(path, "data_access"), "restricted")
  testthat::expect_error(
    whep_assert_publishable(path),
    class = "whep_restricted_publish"
  )
  testthat::expect_identical(.mark_access("x.nc", NULL), "x.nc")
})

testthat::test_that(".read_input marks a restricted data.table", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  dt <- suppressMessages(.read_input("restricted_toy"))

  testthat::expect_true(data.table::is.data.table(dt))
  testthat::expect_equal(unique(dt$data_access), "restricted")
  testthat::expect_identical(attr(dt, "whep_access"), "restricted")
})

testthat::test_that("versions of a restricted alias come from its board", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  versions <- whep_list_file_versions("restricted_toy")

  testthat::expect_equal(nrow(versions), 1L)
})

testthat::test_that("the board is opened with the credentials as headers", {
  board <- .toy_restricted_board()
  .local_restricted_env(secret = "s3cret", user = "alice")
  seen <- new.env()
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(url, headers, verb) {
      seen$probe <- list(url = url, headers = headers, verb = verb)
      "available"
    },
    .build_board_with_progress = function(url, headers) {
      seen$board <- list(url = url, headers = headers)
      board
    }
  )

  suppressMessages(whep_read_file("restricted_toy"))

  expected_url <- paste0(
    "https://saco.example/remote.php/dav/files/someone/restricted/",
    "toy/_pins.yaml"
  )
  testthat::expect_equal(seen$board$url, expected_url)
  testthat::expect_equal(seen$probe$url, expected_url)
  testthat::expect_equal(seen$probe$verb, "GET")
  testthat::expect_equal(
    seen$board$headers[["Authorization"]],
    paste("Basic", jsonlite::base64_enc("alice:s3cret"))
  )
  testthat::expect_equal(
    seen$board$headers[["X-Requested-With"]],
    "XMLHttpRequest"
  )
})

# Restricted chosen and unavailable: loud, classed, no fallback --------------

.expect_unavailable <- function(expr, reason) {
  err <- testthat::expect_error(expr, class = "whep_restricted_unavailable")
  testthat::expect_equal(err$reason, reason)
  testthat::expect_equal(err$input, "restricted_toy")
  testthat::expect_equal(err$public_alternative, "read_example")
  message <- conditionMessage(err)
  testthat::expect_match(message, "needs restricted access")
  testthat::expect_match(message, "read_example")
  testthat::expect_match(message, "WHEP_RESTRICTED_BOARD")
  testthat::expect_false(grepl("s3cret", message, fixed = TRUE))
  invisible(err)
}

testthat::test_that("an unconfigured restricted read aborts", {
  withr::local_envvar(
    WHEP_RESTRICTED_BOARD = NA,
    WHEP_RESTRICTED_SECRET = NA,
    WHEP_RESTRICTED_USER = NA
  )
  testthat::local_mocked_bindings(.whep_registry = .toy_registry)

  err <- .expect_unavailable(
    suppressMessages(whep_read_file("restricted_toy")),
    "not_configured"
  )
  testthat::expect_match(conditionMessage(err), "not configured")
})

testthat::test_that("a secret without a board counts as unconfigured", {
  withr::local_envvar(
    WHEP_RESTRICTED_BOARD = NA,
    WHEP_RESTRICTED_SECRET = "s3cret"
  )
  testthat::local_mocked_bindings(.whep_registry = .toy_registry)

  .expect_unavailable(
    suppressMessages(whep_read_file("restricted_toy")),
    "not_configured"
  )
})

testthat::test_that("refused credentials abort as unauthorised", {
  .local_restricted_env(secret = "s3cret")
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(...) "unauthorised"
  )

  err <- .expect_unavailable(
    suppressMessages(whep_read_file("restricted_toy")),
    "unauthorised"
  )
  testthat::expect_match(conditionMessage(err), "refused the credentials")
})

testthat::test_that("an unreachable board aborts as unreachable", {
  .local_restricted_env(secret = "s3cret")
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(...) "unreachable"
  )

  .expect_unavailable(
    suppressMessages(whep_read_file("restricted_toy")),
    "unreachable"
  )
})

testthat::test_that("a board without the pin aborts as missing", {
  .local_restricted_env(secret = "s3cret")
  empty <- pins::board_folder(withr::local_tempdir())
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(...) "available",
    .build_board_with_progress = function(...) empty
  )

  .expect_unavailable(
    suppressMessages(whep_read_file("restricted_toy")),
    "missing"
  )
})

testthat::test_that("the public alternative is never read in its place", {
  withr::local_envvar(WHEP_RESTRICTED_BOARD = NA)
  read <- new.env()
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .download_public = function(file_info, ...) {
      read$alias <- file_info$alias
      character()
    }
  )

  testthat::expect_error(
    suppressMessages(whep_read_file("restricted_toy")),
    class = "whep_restricted_unavailable"
  )
  testthat::expect_null(read$alias)
})

testthat::test_that("an input with no alternative says so", {
  withr::local_envvar(WHEP_RESTRICTED_BOARD = NA)
  testthat::local_mocked_bindings(.whep_registry = .toy_registry)

  err <- testthat::expect_error(
    suppressMessages(whep_read_file("restricted_only")),
    class = "whep_restricted_unavailable"
  )
  testthat::expect_true(is.na(err$public_alternative))
  testthat::expect_match(conditionMessage(err), "No public alternative")
})

testthat::test_that("a restricted row with an absolute board_url is refused", {
  .local_restricted_env()
  registry <- .toy_registry() |>
    dplyr::mutate(
      board_url = dplyr::if_else(
        alias == "restricted_toy",
        "https://saco.example/remote.php/dav/files/x/_pins.yaml",
        board_url
      )
    )
  testthat::local_mocked_bindings(.whep_registry = function() registry)

  testthat::expect_error(
    suppressMessages(whep_read_file("restricted_toy")),
    class = "whep_registry_error"
  )
})

# Credentials -----------------------------------------------------------------

testthat::test_that("a share link becomes its public WebDAV root", {
  testthat::expect_equal(
    .share_link_dav("https://saco.csic.es/s/AbC123xyz"),
    "https://saco.csic.es/public.php/dav/files/AbC123xyz/"
  )
  testthat::expect_equal(
    .share_link_dav("https://saco.csic.es/index.php/s/AbC123xyz/"),
    "https://saco.csic.es/public.php/dav/files/AbC123xyz/"
  )
  testthat::expect_null(
    .share_link_dav("https://saco.csic.es/remote.php/dav/files/me/x/")
  )
})

testthat::test_that("a share link authenticates as anonymous", {
  .local_restricted_env(board = "https://saco.csic.es/s/AbC123xyz")

  creds <- .restricted_credentials()

  testthat::expect_equal(creds$type, "share_link")
  testthat::expect_equal(creds$user, "anonymous")
  testthat::expect_equal(
    creds$base,
    "https://saco.csic.es/public.php/dav/files/AbC123xyz/"
  )
})

testthat::test_that("an account path takes the login from the URL", {
  .local_restricted_env(
    board = "https://saco.example/remote.php/dav/files/someone/restricted"
  )

  creds <- .restricted_credentials()

  testthat::expect_equal(creds$type, "account")
  testthat::expect_equal(creds$user, "someone")
  testthat::expect_true(endsWith(creds$base, "/restricted/"))
})

testthat::test_that("WHEP_RESTRICTED_USER overrides the derived login", {
  .local_restricted_env(user = "other")

  testthat::expect_equal(.restricted_credentials()$user, "other")
})

testthat::test_that("an account path with no login is unconfigured", {
  .local_restricted_env(board = "https://saco.example/some/folder/")

  testthat::expect_null(.restricted_credentials())
})

testthat::test_that("the auth header is unwrapped base64 plus the DAV header", {
  long <- strrep("x", 80)
  headers <- .restricted_headers(list(user = "u", secret = long))

  testthat::expect_false(grepl("\\s", sub("^Basic ", "", headers[[1]])))
  testthat::expect_equal(
    rawToChar(jsonlite::base64_dec(sub("^Basic ", "", headers[[1]]))),
    paste0("u:", long)
  )
  testthat::expect_equal(headers[["X-Requested-With"]], "XMLHttpRequest")
})

testthat::test_that("HTTP codes map onto access reasons", {
  testthat::expect_equal(.status_from_code(200L), "available")
  testthat::expect_equal(.status_from_code(207L), "available")
  testthat::expect_equal(.status_from_code(401L), "unauthorised")
  testthat::expect_equal(.status_from_code(403L), "unauthorised")
  testthat::expect_equal(.status_from_code(404L), "missing")
  testthat::expect_equal(.status_from_code(503L), "unreachable")
})

testthat::test_that("a failed request reads as unreachable", {
  testthat::local_mocked_bindings(
    VERB = function(...) stop("could not resolve host"),
    .package = "httr"
  )

  testthat::expect_equal(
    .probe_restricted("https://saco.example/x", c(a = "b"), "GET"),
    "unreachable"
  )
})

testthat::test_that("PROPFIND probes ask for depth 0", {
  seen <- new.env()
  testthat::local_mocked_bindings(
    VERB = function(verb, url, config, ..., handle = NULL) {
      seen$verb <- verb
      seen$headers <- config$headers
      seen$handle <- handle
      structure(list(status_code = 207L), class = "response")
    },
    .package = "httr"
  )

  status <- .probe_restricted("https://saco.example/", c(a = "b"), "PROPFIND")

  testthat::expect_equal(status, "available")
  testthat::expect_equal(seen$verb, "PROPFIND")
  testthat::expect_equal(seen$headers[["Depth"]], "0")
  # A fresh handle: a pooled one would let an earlier session cookie answer
  # for a wrong password, which the real smoke test caught.
  testthat::expect_s3_class(seen$handle, "handle")
})

# Status report ---------------------------------------------------------------

testthat::test_that("the status lists restricted inputs, unconfigured", {
  withr::local_envvar(WHEP_RESTRICTED_BOARD = NA, WHEP_RESTRICTED_SECRET = NA)
  testthat::local_mocked_bindings(.whep_registry = .toy_registry)

  status <- whep_data_access_status()

  testthat::expect_equal(status$input, c("restricted_toy", "restricted_only"))
  testthat::expect_equal(status$public_alternative, c("read_example", NA))
  testthat::expect_false(any(status$configured))
  testthat::expect_equal(unique(status$status), "not_configured")
})

testthat::test_that("the status reports usability without the secret", {
  board <- .toy_restricted_board()
  .local_restricted_env(secret = "s3cret")
  .mock_available_board(board)

  status <- whep_data_access_status()

  # `restricted_only` is registered but the board does not hold it.
  testthat::expect_equal(status$status, c("available", "missing"))
  testthat::expect_equal(unique(status$credential_type), "account")
  testthat::expect_equal(unique(status$host), "saco.example")
  values <- unlist(lapply(status, as.character))
  testthat::expect_false(any(grepl("s3cret|someone", values)))
})

testthat::test_that("check = FALSE never contacts the board", {
  .local_restricted_env()
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(...) stop("must not be called")
  )

  status <- whep_data_access_status(check = FALSE)

  testthat::expect_equal(unique(status$status), "not_checked")
})

testthat::test_that("with no restricted input the board itself is probed", {
  .local_restricted_env()
  testthat::local_mocked_bindings(
    .whep_registry = function() dplyr::slice(.toy_registry(), 1L),
    .probe_restricted = function(url, headers, verb) {
      if (verb == "PROPFIND") "unauthorised" else "available"
    }
  )

  status <- whep_data_access_status()

  testthat::expect_equal(nrow(status), 1L)
  testthat::expect_true(is.na(status$input))
  testthat::expect_equal(status$status, "unauthorised")
})

# Labels ----------------------------------------------------------------------

testthat::test_that("the restricted label names the access level", {
  testthat::expect_match(.restricted_label(), "restricted access")
  testthat::expect_match(.restricted_label(), "whep_data_access_status")
})

testthat::test_that("the label renders in the whep_read_file docs", {
  # The source man/ under load_all(), the installed Rd database otherwise.
  source_rd <- system.file("man", "whep_read_file.Rd", package = "whep")
  rd <- if (nzchar(source_rd)) {
    readLines(source_rd)
  } else {
    tryCatch(
      as.character(tools::Rd_db("whep")[["whep_read_file.Rd"]]),
      error = function(e) NULL
    )
  }
  testthat::skip_if(is.null(rd), "Rd database not available")

  text <- paste(rd, collapse = " ")
  testthat::expect_match(text, "restricted access")
  testthat::expect_match(text, "Restricted access")
})

testthat::test_that("an invalid choice names the restricted values", {
  pick <- function(source = c("public_db", "licensed_db")) {
    .arg_match_access(source, c("public_db", "licensed_db"), "licensed_db")
  }

  testthat::expect_equal(pick(), "public_db")
  testthat::expect_equal(pick("licensed_db"), "licensed_db")
  err <- testthat::expect_error(pick("nope"))
  message <- conditionMessage(err)
  testthat::expect_match(message, "Restricted access")
  testthat::expect_match(message, "licensed_db")
  testthat::expect_match(message, "source")
})

# Leak guard ------------------------------------------------------------------

testthat::test_that("restricted data cannot be published", {
  marked_column <- tibble::tibble(x = 1, data_access = "restricted")
  marked_attr <- structure(tibble::tibble(x = 1), whep_access = "restricted")

  testthat::expect_error(
    whep_assert_publishable(marked_column),
    class = "whep_restricted_publish"
  )
  testthat::expect_error(
    whep_assert_publishable(marked_attr),
    class = "whep_restricted_publish"
  )
})

testthat::test_that("the mark survives filter and mutate", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  derived <- suppressMessages(whep_read_file("restricted_toy")) |>
    dplyr::filter(year > 2001) |>
    dplyr::mutate(value = value * 2) |>
    dplyr::select(-data_access)

  testthat::expect_error(
    whep_assert_publishable(derived),
    class = "whep_restricted_publish"
  )
})

testthat::test_that("public data passes the guard unchanged", {
  data <- tibble::tibble(x = 1:2)

  testthat::expect_identical(whep_assert_publishable(data), data)
  testthat::expect_silent(whep_assert_publishable(data))
})

# Real smoke test -------------------------------------------------------------

# Reads a real restricted board. It runs only where WHEP_RESTRICTED_BOARD,
# WHEP_RESTRICTED_SECRET (and WHEP_RESTRICTED_USER for an account path) point
# at a board holding the `restricted_smoke` pin, a 3-row tibble; never on CRAN,
# r-universe or CI, where the variables are unset.
testthat::test_that("smoke: a real restricted board is read and marked", {
  testthat::skip_on_cran()
  testthat::skip_if(Sys.getenv("WHEP_RESTRICTED_BOARD") == "")

  registry <- tibble::tribble(
    ~alias,             ~board_url,          ~version, ~access,      ~public_alternative,
    "read_example",     "unused",            NA,       "public",     NA,
    "restricted_smoke", "restricted:_pins.yaml", NA,   "restricted", "read_example"
  )
  testthat::local_mocked_bindings(.whep_registry = function() registry)

  result <- suppressMessages(whep_read_file("restricted_smoke"))
  testthat::expect_equal(nrow(result), 3L)
  testthat::expect_equal(unique(result$data_access), "restricted")

  withr::local_envvar(WHEP_RESTRICTED_SECRET = "deliberately-wrong")
  err <- testthat::expect_error(
    suppressMessages(whep_read_file("restricted_smoke")),
    class = "whep_restricted_unavailable"
  )
  testthat::expect_equal(err$reason, "unauthorised")
})

testthat::test_that("external restricted registries drive reads and versions", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  registry <- dplyr::filter(.toy_registry(), access == "restricted")
  testthat::local_mocked_bindings(
    .probe_restricted = function(...) "available",
    .build_board_with_progress = function(...) board,
    .get_local_board = function(...) stop("must not use the bundled board"),
    .get_cache_paths = function(...) stop("must not use public cache fallback")
  )
  out <- whep::whep_read_file("restricted_toy", registry = registry)
  testthat::expect_equal(out$value, c(1.5, 2.5, 3.5))
  testthat::expect_identical(attr(out, "whep_access"), "restricted")
  testthat::expect_equal(
    nrow(whep::whep_list_file_versions("restricted_toy", registry = registry)),
    1L
  )
})

testthat::test_that("board construction forwards auth and disables fallback", {
  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    board_url = function(urls, headers = NULL, use_cache_on_failure = TRUE) {
      seen$headers <- headers
      seen$fallback <- use_cache_on_failure
      structure(list(), class = "pins_board_url")
    },
    .package = "pins"
  )
  headers <- c(
    Authorization = "Basic dummy",
    `X-Requested-With` = "XMLHttpRequest"
  )
  whep:::.build_board_with_progress(
    "https://example.invalid/_pins.yaml",
    headers
  )
  testthat::expect_identical(seen$headers, headers)
  testthat::expect_false(seen$fallback)
})

testthat::test_that("explicit invalid access cannot silently become public", {
  registry <- dplyr::filter(.toy_registry(), access == "restricted")
  registry$access <- "restrictd"
  testthat::expect_error(
    whep::whep_read_file("restricted_toy", registry = registry),
    class = "whep_registry_error"
  )
})

testthat::test_that("restricted metadata failures are structured and redacted", {
  .local_restricted_env(secret = "dummy-sensitive-password")
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(...) "available",
    .build_board_with_progress = function(...) {
      stop("https://private-account/dummy-sensitive-password failed")
    }
  )
  err <- testthat::expect_error(
    whep::whep_read_file("restricted_toy"),
    class = "whep_restricted_unavailable"
  )
  testthat::expect_false(grepl("dummy-sensitive", conditionMessage(err)))
  testthat::expect_false(grepl("private-account", conditionMessage(err)))
})

testthat::test_that("restricted download failure cannot return a public cache", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)
  testthat::local_mocked_bindings(
    .get_cache_paths = function(...) stop("public cache must not be consulted")
  )
  testthat::local_mocked_bindings(
    pin_download = function(...) stop("dummy-sensitive transport failure"),
    .package = "pins"
  )
  err <- testthat::expect_error(
    whep::whep_read_file("restricted_toy"),
    class = "whep_restricted_unavailable"
  )
  testthat::expect_identical(err$reason, "unreachable")
  testthat::expect_false(grepl("dummy-sensitive", conditionMessage(err)))
})

testthat::test_that("restricted registry paths cannot escape their board", {
  registry <- dplyr::filter(.toy_registry(), alias == "restricted_toy")
  purrr::walk(
    c(
      "restricted:../_pins.yaml",
      "restricted:%2e%2e/_pins.yaml",
      "restricted:/_pins.yaml",
      "restricted:folder/data.csv",
      "restricted:folder/_pins.yaml?secret=value"
    ),
    \(path) {
      registry$board_url <- path
      testthat::expect_error(
        .validate_registry(registry),
        class = "whep_registry_error"
      )
    }
  )
})

testthat::test_that("invalid access in the package registry is not public", {
  registry <- .toy_registry()
  registry$access[registry$alias == "read_example"] <- "restrictd"
  testthat::local_mocked_bindings(.whep_registry = function() registry)
  testthat::expect_error(
    whep::whep_read_file("read_example"),
    class = "whep_registry_error"
  )
})

testthat::test_that("restricted download preserves HTTP refusal reasons", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)
  testthat::local_mocked_bindings(
    pin_download = function(...) {
      rlang::abort("dummy-private-address", class = "http_403")
    },
    .package = "pins"
  )
  err <- testthat::expect_error(
    whep::whep_read_file("restricted_toy"),
    class = "whep_restricted_unavailable"
  )
  testthat::expect_identical(err$reason, "unauthorised")
  testthat::expect_false(grepl("dummy-private", conditionMessage(err)))
})

testthat::test_that("restricted version failures preserve missing status", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)
  testthat::local_mocked_bindings(
    pin_versions = function(...) {
      rlang::abort("dummy-private-address", class = "http_404")
    },
    .package = "pins"
  )
  err <- testthat::expect_error(
    whep::whep_list_file_versions("restricted_toy"),
    class = "whep_restricted_unavailable"
  )
  testthat::expect_identical(err$reason, "missing")
  testthat::expect_false(grepl("dummy-private", conditionMessage(err)))
})

testthat::test_that("restricted dispatch uses values rather than attributes", {
  withr::local_envvar(WHEP_RESTRICTED_BOARD = NA, WHEP_RESTRICTED_SECRET = NA)
  purrr::walk(
    list(
      "restricted",
      c(named = "restricted"),
      structure("restricted", note = "annotation"),
      I("restricted")
    ),
    \(access) {
      registry <- tibble::tibble(
        alias = "read_example",
        board_url = "restricted:_pins.yaml",
        version = NA_character_,
        access = access
      )
      err <- testthat::with_mocked_bindings(
        testthat::expect_error(
          whep::whep_read_file("read_example"),
          class = "whep_restricted_unavailable"
        ),
        .whep_registry = function() registry,
        .package = "whep"
      )
      testthat::expect_identical(err$reason, "not_configured")
    }
  )
})

testthat::test_that("selected own-registry rows cannot contradict access", {
  withr::local_envvar(WHEP_RESTRICTED_BOARD = NA, WHEP_RESTRICTED_SECRET = NA)
  registry <- tibble::tibble(
    alias = "read_example",
    board_url = "restricted:_pins.yaml",
    version = NA_character_
  )
  invalid <- list(registry, dplyr::mutate(registry, access = "public"))
  invalid[[3]] <- dplyr::mutate(
    registry,
    access = "restricted",
    board_url = "https://saco.csic.es/public.php/dav/files/Tok/_pins.yaml"
  )
  invalid[[4]] <- dplyr::select(invalid[[3]], -version)
  purrr::walk(invalid, \(entry) {
    testthat::with_mocked_bindings(
      testthat::expect_error(
        whep::whep_read_file("read_example"),
        class = "whep_registry_error"
      ),
      .whep_registry = function() entry,
      .package = "whep"
    )
  })
})

testthat::test_that("legacy and named public values keep public output", {
  expected <- whep::whep_read_file("read_example")
  registry <- whep::whep_inputs |>
    dplyr::filter(.data$alias == "read_example") |>
    dplyr::select(alias, board_url, version)
  entries <- list(
    registry,
    dplyr::mutate(registry, access = c(named = "public"))
  )
  purrr::walk(entries, \(entry) {
    testthat::with_mocked_bindings(
      testthat::expect_identical(
        whep::whep_read_file("read_example"),
        expected
      ),
      .whep_registry = function() entry,
      .package = "whep"
    )
  })
})

testthat::test_that("named latest resolves a restricted pin's actual version", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)
  registry <- .toy_registry()
  registry$version <- stats::setNames(
    rep("latest", nrow(registry)),
    registry$alias
  )
  testthat::local_mocked_bindings(.whep_registry = function() registry)
  out <- whep::whep_read_file("restricted_toy")
  testthat::expect_equal(out$value, c(1.5, 2.5, 3.5))
  testthat::expect_identical(attr(out, "whep_access"), "restricted")
})

testthat::test_that("attributes on restricted marks do not permit publication", {
  path <- structure(
    "example.nc",
    whep_access = c(named = "restricted"),
    data_access = c(named = "restricted")
  )
  testthat::expect_error(
    whep::whep_assert_publishable(path),
    class = "whep_restricted_publish"
  )
})

# Derived-data provenance (#1615) ---------------------------------------------

.expect_restricted_blocked <- function(x) {
  testthat::expect_identical(whep::whep_data_access(x), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(x),
    class = "whep_restricted_publish"
  )
}

testthat::test_that("issue #1615: summarise preserves restricted provenance", {
  board <- .toy_restricted_board(
    data = tibble::tibble(year = c(2001L, 2002L), value = c(1, 2))
  )
  .local_restricted_env()
  .mock_available_board(board)

  x <- suppressMessages(whep::whep_read_file("restricted_toy"))
  y <- dplyr::summarise(x, value = sum(value))
  y_us <- dplyr::summarize(x, value = sum(value))
  y_by <- dplyr::summarise(x, value = sum(value), .by = year)
  y_ref <- dplyr::reframe(x, value = range(value))
  y_cnt <- dplyr::count(x, year)
  y_tal <- dplyr::tally(x)

  testthat::expect_identical(names(y), "value")
  testthat::expect_equal(y$value, 3)
  purrr::walk(
    list(y, y_us, y_by, y_ref, y_cnt, y_tal),
    .expect_restricted_blocked
  )

  # A manually marked plain tibble upgraded via whep_carry_access() also
  # survives aggregation.
  manual <- tibble::tibble(value = c(1, 2), data_access = "restricted")
  attr(manual, "whep_access") <- "restricted"
  y_manual <- manual |>
    whep::whep_carry_access() |>
    dplyr::summarise(value = sum(value))
  testthat::expect_equal(y_manual$value, 3)
  .expect_restricted_blocked(y_manual)
})

testthat::test_that("row, column, subset and zero-row transforms keep provenance", {
  board <- .toy_restricted_board(
    data = tibble::tibble(
      grp = c("a", "a", "b"),
      year = c(2001L, 2002L, 2002L),
      value = c(1, 2, 3)
    )
  )
  .local_restricted_env()
  .mock_available_board(board)

  r <- suppressMessages(whep::whep_read_file("restricted_toy")) |>
    dplyr::select(-data_access)

  derived <- list(
    dplyr::filter(r, year == 2002L),
    dplyr::mutate(r, doubled = value * 2),
    dplyr::transmute(r, doubled = value * 2),
    dplyr::select(r, value),
    dplyr::rename(r, val = value),
    dplyr::rename_with(r, toupper),
    dplyr::relocate(r, value),
    dplyr::arrange(r, dplyr::desc(value)),
    dplyr::slice_head(r, n = 1L),
    dplyr::distinct(r, grp),
    dplyr::filter(r, year > 9999L) |> dplyr::summarise(total = sum(value)),
    r[1L, ],
    r[, "value"],
    as.data.frame(r),
    tibble::as_tibble(r)
  )
  purrr::walk(derived, .expect_restricted_blocked)

  # Base replacement operators preserve restricted provenance too.
  r_mod <- r
  r_mod$extra <- 1
  r_mod[["extra2"]] <- 2
  names(r_mod)[1L] <- "group_id"
  .expect_restricted_blocked(r_mod)
})

testthat::test_that("group_by and rowwise pipelines keep restricted provenance", {
  board <- .toy_restricted_board(
    data = tibble::tibble(
      g1 = c("a", "a", "b"),
      g2 = c(1L, 2L, 1L),
      value = c(1, 2, 3)
    )
  )
  .local_restricted_env()
  .mock_available_board(board)

  r <- suppressMessages(whep::whep_read_file("restricted_toy")) |>
    dplyr::select(-data_access)

  g1_sum <- r |>
    dplyr::group_by(g1) |>
    dplyr::summarise(total = sum(value), .groups = "drop")
  g2_drop_last <- r |>
    dplyr::group_by(g1, g2) |>
    dplyr::summarise(total = sum(value), .groups = "drop_last")
  g2_then_sum <- g2_drop_last |>
    dplyr::summarise(total = sum(total))
  g_ops <- r |>
    dplyr::group_by(g1) |>
    dplyr::filter(value > 0) |>
    dplyr::mutate(share = value / sum(value)) |>
    dplyr::select(g1, share) |>
    dplyr::rename(group = g1) |>
    dplyr::relocate(share) |>
    dplyr::ungroup()
  rw_sum <- r |>
    dplyr::rowwise() |>
    dplyr::summarise(shifted = value + 1)

  testthat::expect_identical(dplyr::group_vars(g2_drop_last), "g1")
  testthat::expect_equal(g1_sum$total, c(3, 3))
  purrr::walk(
    list(g1_sum, g2_drop_last, g2_then_sum, g_ops, rw_sum),
    .expect_restricted_blocked
  )
})

testthat::test_that("joins preserve provenance for restricted LHS and RHS", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  r <- suppressMessages(whep::whep_read_file("restricted_toy"))
  r_sum <- dplyr::summarise(r, total = sum(value), .by = year)
  pub <- tibble::tibble(year = 2001:2003, weight = c(10, 20, 30))
  pub_with_col <- dplyr::mutate(pub, data_access = "public")

  # Restricted on LHS propagates automatically even after data_access was
  # dropped and through a subsequent summary.
  lhs_joins <- list(
    dplyr::left_join(r_sum, pub, by = "year"),
    dplyr::right_join(r_sum, pub, by = "year"),
    dplyr::inner_join(r_sum, pub, by = "year"),
    dplyr::full_join(r_sum, pub, by = "year"),
    dplyr::semi_join(r_sum, pub, by = "year"),
    dplyr::anti_join(r_sum, dplyr::slice(pub, 1L), by = "year"),
    dplyr::left_join(r_sum, pub, by = "year") |>
      dplyr::summarise(grand = sum(total * weight))
  )
  purrr::walk(lhs_joins, .expect_restricted_blocked)

  # Restricted on RHS with data_access column propagates automatically,
  # including when both tables carry a data_access column (data_access.y).
  rhs_raw <- dplyr::left_join(pub, r, by = "year")
  rhs_suffixed <- dplyr::left_join(pub_with_col, r, by = "year")
  testthat::expect_true("data_access.y" %in% names(rhs_suffixed))
  .expect_restricted_blocked(rhs_raw)
  .expect_restricted_blocked(rhs_suffixed)

  # Restricted on RHS after dropping data_access uses whep_carry_access() and
  # then propagates through downstream summaries automatically.
  rhs_carried <- dplyr::left_join(pub, r_sum, by = "year") |>
    whep::whep_carry_access(pub, r_sum)
  rhs_carried_sum <- dplyr::summarise(rhs_carried, grand = sum(total * weight))
  .expect_restricted_blocked(rhs_carried)
  .expect_restricted_blocked(rhs_carried_sum)
})

testthat::test_that("row and column binding preserve mixed restricted provenance", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  r <- suppressMessages(whep::whep_read_file("restricted_toy"))
  r_sum <- dplyr::summarise(r, value = sum(value), .by = year)
  pub <- tibble::tibble(year = 2004L, value = 4.5)

  # Restricted first: automatic even without data_access.
  b_lhs <- dplyr::bind_rows(r_sum, pub)
  # Public first with raw restricted: automatic via data_access column.
  b_rhs_raw <- dplyr::bind_rows(pub, r)
  # Public first with summarised restricted: vctrs::vec_rbind is automatic and
  # dplyr::bind_rows |> whep_carry_access() carries provenance cleanly.
  b_vctrs_rhs <- vctrs::vec_rbind(pub, r_sum)
  b_vctrs_lhs <- vctrs::vec_rbind(r_sum, pub)
  b_rhs_carried <- dplyr::bind_rows(pub, r_sum) |>
    whep::whep_carry_access(pub, r_sum) |>
    dplyr::summarise(total = sum(value))
  # Column binding with duplicate data_access columns (data_access...4).
  b_cols <- dplyr::bind_cols(
    tibble::tibble(k = 1:3, data_access = "public"),
    r
  )

  purrr::walk(
    list(b_lhs, b_rhs_raw, b_vctrs_rhs, b_vctrs_lhs, b_rhs_carried, b_cols),
    .expect_restricted_blocked
  )
})

testthat::test_that("tidyr reshaping and nested containers keep provenance", {
  board <- .toy_restricted_board(
    data = tibble::tibble(
      grp = c("a", "a", "b"),
      var = c("x", "y", "x"),
      value = c(1, NA, 3),
      pair = c("u_1", "u_2", "v_1")
    )
  )
  .local_restricted_env()
  .mock_available_board(board)

  r <- suppressMessages(whep::whep_read_file("restricted_toy")) |>
    dplyr::select(-data_access)

  wide <- tidyr::pivot_wider(
    dplyr::select(r, grp, var, value),
    names_from = var,
    values_from = value
  )
  long <- tidyr::pivot_longer(wide, cols = c("x", "y"))
  comp <- tidyr::complete(r, grp, var)
  expd <- tidyr::expand(r, grp, var)
  nst <- tidyr::nest(r, data = -grp)
  unnst <- tidyr::unnest(nst, cols = data)
  filled <- tidyr::fill(r, value)
  dropped <- tidyr::drop_na(r, value)
  replaced <- tidyr::replace_na(r, list(value = 0))
  sepd <- tidyr::separate(r, pair, into = c("lhs", "rhs"), sep = "_")
  untd <- tidyr::unite(r, combined, grp, var)

  # Restricted table embedded inside an unmarked tibble list-column or list.
  nested_in_public <- tibble::tibble(id = 1L, payload = list(wide))
  bundle_list <- list(pub = tibble::tibble(x = 1), res = wide)

  purrr::walk(
    list(
      wide,
      long,
      comp,
      expd,
      nst,
      unnst,
      filled,
      dropped,
      replaced,
      sepd,
      untd,
      nested_in_public,
      bundle_list
    ),
    .expect_restricted_blocked
  )
})

testthat::test_that("data.table aggregations keep provenance without mutating inputs", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  dt <- suppressMessages(.read_input("restricted_toy"))
  testthat::expect_s3_class(dt, "whep_restricted_dt")

  dt_sub <- dt[year > 2001L]
  dt_agg <- dt[, .(total = sum(value)), by = year]
  tbl_back <- tibble::as_tibble(dt_agg)
  tbl_sum <- dplyr::summarise(tbl_back, grand = sum(total))
  dt_via_dplyr <- dplyr::summarise(dt, grand = sum(value))
  dt_from_tbl <- data.table::as.data.table(tbl_sum)

  purrr::walk(
    list(dt_sub, dt_agg, tbl_back, tbl_sum, dt_via_dplyr, dt_from_tbl),
    .expect_restricted_blocked
  )

  # Original restricted data.table was not stripped by reference.
  testthat::expect_s3_class(dt, "whep_restricted_dt")
  testthat::expect_identical(attr(dt, "whep_access"), "restricted")

  # Carrying access onto a public data.table does not mutate it in place.
  pub_dt <- data.table::data.table(year = 2001L, value = 1)
  carried_dt <- whep::whep_carry_access(pub_dt, dt_agg)
  testthat::expect_identical(whep::whep_data_access(pub_dt), "unknown")
  .expect_restricted_blocked(carried_dt)
})

testthat::test_that("RDS serialization and pin publication guard reject derived restricted data", {
  board <- .toy_restricted_board()
  .local_restricted_env()
  .mock_available_board(board)

  agg <- suppressMessages(whep::whep_read_file("restricted_toy")) |>
    dplyr::summarise(total = sum(value))

  rds_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(agg, rds_path)
  reloaded <- readRDS(rds_path)
  reloaded_tbl <- tibble::as_tibble(reloaded)

  .expect_restricted_blocked(reloaded)
  .expect_restricted_blocked(reloaded_tbl)

  pub_board <- pins::board_temp(versioned = TRUE)
  testthat::expect_error(
    whep:::.create_pin_version(reloaded_tbl, pub_board, "derived_restricted"),
    class = "whep_restricted_publish"
  )
  testthat::expect_length(pins::pin_list(pub_board), 0L)

  # Exercise inst/scripts/prepare_upload.R when available in a source checkout.
  script <- system.file("scripts", "prepare_upload.R", package = "whep")
  if (nzchar(script) && file.exists(script)) {
    env <- new.env(parent = globalenv())
    source(script, local = env)
    from_script <- env$read_input(rds_path)
    .expect_restricted_blocked(from_script)
    testthat::expect_error(
      env$create_version(from_script, pub_board, "derived_restricted"),
      class = "whep_restricted_publish"
    )
    testthat::expect_length(pins::pin_list(pub_board), 0L)
  }
})

testthat::test_that("unknown provenance is never misreported as verified public", {
  unmarked <- tibble::tibble(year = 2001:2002, value = c(1, 2))
  pub_pin <- suppressMessages(whep::whep_read_file("read_example"))

  testthat::expect_identical(whep::whep_data_access(unmarked), "unknown")
  testthat::expect_identical(whep::whep_data_access(pub_pin), "unknown")
  testthat::expect_identical(
    class(pub_pin),
    c("tbl_df", "tbl", "data.frame")
  )
  testthat::expect_identical(
    whep::whep_carry_access(unmarked, pub_pin),
    unmarked
  )

  # Contradictory marks fail closed: restricted always dominates.
  contradictory <- structure(
    tibble::tibble(x = 1, data_access = "restricted"),
    whep_access = "public"
  )
  .expect_restricted_blocked(contradictory)

  # Plain CSV/Parquet round-trip without data_access yields unknown provenance;
  # retaining data_access = "restricted" remains blocked.
  csv_plain <- withr::local_tempfile(fileext = ".csv")
  pq_plain <- withr::local_tempfile(fileext = ".parquet")
  readr::write_csv(unmarked, csv_plain)
  nanoparquet::write_parquet(unmarked, pq_plain)
  testthat::expect_identical(
    whep::whep_data_access(readr::read_csv(csv_plain, show_col_types = FALSE)),
    "unknown"
  )
  testthat::expect_identical(
    whep::whep_data_access(nanoparquet::read_parquet(pq_plain)),
    "unknown"
  )

  marked <- tibble::tibble(year = 2001L, value = 1, data_access = "restricted")
  csv_marked <- withr::local_tempfile(fileext = ".csv")
  pq_marked <- withr::local_tempfile(fileext = ".parquet")
  readr::write_csv(marked, csv_marked)
  nanoparquet::write_parquet(marked, pq_marked)
  .expect_restricted_blocked(
    readr::read_csv(csv_marked, show_col_types = FALSE)
  )
  .expect_restricted_blocked(nanoparquet::read_parquet(pq_marked))
})

testthat::test_that("real pipelines preserve restricted provenance with numeric parity", {
  # 1. build_residue_bedding_supply(): joins bio_coefs + grouped summarise.
  bed_fixture <- tibble::tribble(
    ~year, ~territory, ~item_prod_code, ~residue_bedding_dm_t,
    2020L, "203",      "15",            1000,
    2020L, "203",      "44",            500
  )
  bed_board <- .toy_restricted_board(data = bed_fixture)
  .local_restricted_env()
  .mock_available_board(bed_board)

  bed_restricted <- suppressMessages(whep::whep_read_file("restricted_toy")) |>
    whep::build_residue_bedding_supply()
  bed_public <- whep::build_residue_bedding_supply(bed_fixture)

  .expect_restricted_blocked(bed_restricted)
  testthat::expect_identical(
    whep:::.strip_restricted_class(bed_restricted),
    bed_public
  )

  pub_board <- pins::board_temp(versioned = TRUE)
  testthat::expect_error(
    whep:::.create_pin_version(bed_restricted, pub_board, "bedding_supply"),
    class = "whep_restricted_publish"
  )
  testthat::expect_length(pins::pin_list(pub_board), 0L)

  ver_bed <- whep:::.create_pin_version(bed_public, pub_board, "bedding_supply")
  testthat::expect_true(rlang::is_string(ver_bed) && nzchar(ver_bed))

  # 2. build_hayr_land_extension(): transmute + filter + left_join + select.
  harv_fixture <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L,          1000,
    2000L, "ARM-1991-2025", 2805L,          400
  )
  fallow_fixture <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~fallow_ha,
    2000L, "ARM-1991-2025", 2511L,          200,
    2000L, "ARM-1991-2025", 2805L,          50
  )
  season_fixture <- tibble::tribble(
    ~item_cbs_code, ~season_months,
    2511L,          6,
    2805L,          9
  )
  harv_board <- .toy_restricted_board(data = harv_fixture)
  .mock_available_board(harv_board)

  hayr_restricted <- whep::build_hayr_land_extension(
    harvested = suppressMessages(whep::whep_read_file("restricted_toy")),
    fallow = fallow_fixture,
    season = season_fixture
  )
  hayr_public <- whep::build_hayr_land_extension(
    harvested = harv_fixture,
    fallow = fallow_fixture,
    season = season_fixture
  )

  .expect_restricted_blocked(hayr_restricted)
  testthat::expect_identical(
    whep:::.strip_restricted_class(hayr_restricted),
    hayr_public
  )
  testthat::expect_error(
    whep:::.create_pin_version(hayr_restricted, pub_board, "hayr_ext"),
    class = "whep_restricted_publish"
  )
  ver_hayr <- whep:::.create_pin_version(hayr_public, pub_board, "hayr_ext")
  testthat::expect_true(rlang::is_string(ver_hayr) && nzchar(ver_hayr))
})

testthat::test_that("public-only pipelines remain publishable and unchanged", {
  pub1 <- suppressMessages(whep::whep_read_file("read_example"))
  pub2 <- tibble::tibble(year = 2001:2002, k = c(2, 3))
  derived <- tibble::tibble(year = 2001:2002, value = c(10, 20)) |>
    dplyr::filter(year >= 2001L) |>
    dplyr::mutate(scaled = value * 2) |>
    dplyr::left_join(pub2, by = "year") |>
    dplyr::group_by(year) |>
    dplyr::summarise(total = sum(scaled * k), .groups = "drop") |>
    dplyr::bind_rows(tibble::tibble(year = 2003L, total = 5)) |>
    tidyr::pivot_wider(names_from = year, values_from = total)

  testthat::expect_identical(whep::whep_data_access(pub1), "unknown")
  testthat::expect_identical(whep::whep_data_access(derived), "unknown")
  testthat::expect_identical(whep::whep_assert_publishable(derived), derived)

  pub_board <- pins::board_temp(versioned = TRUE)
  ver <- whep:::.create_pin_version(derived, pub_board, "public_derived")
  testthat::expect_true(rlang::is_string(ver) && nzchar(ver))
})

testthat::test_that("whep_carry_access handles factors, sfc lists, class precedence, and dt immutability", {
  # Factor data_access with "restricted" level absent vs present in values.
  fac_absent <- tibble::tibble(
    x = 1:3,
    data_access = factor(
      c("public", "public", NA),
      levels = c("public", "restricted")
    )
  )
  fac_present <- tibble::tibble(
    x = 1:3,
    data_access = factor(
      c("public", "restricted", "public"),
      levels = c("public", "restricted")
    )
  )
  testthat::expect_identical(whep::whep_data_access(fac_absent), "unknown")
  testthat::expect_identical(whep::whep_data_access(fac_present), "restricted")

  # Character column with "restricted" at first element, last element, or absent.
  chr_last <- tibble::tibble(
    x = 1:4,
    data_access = c("public", NA, "public", "restricted")
  )
  chr_named <- tibble::tibble(
    x = 1:2,
    data_access = stats::setNames(c("public", "restricted"), c("a", "b"))
  )
  testthat::expect_identical(whep::whep_data_access(chr_last), "restricted")
  testthat::expect_identical(whep::whep_data_access(chr_named), "restricted")

  # sfc list-column does not recurse into sfg elements, but still honors top-level attr.
  sfc_plain <- structure(
    list(structure(c(0, 0), class = c("XY", "POINT", "sfg"))),
    class = c("sfc_POINT", "sfc")
  )
  sfc_res <- sfc_plain
  attr(sfc_res, "whep_access") <- "restricted"
  tbl_sfc_pub <- tibble::new_tibble(
    list(id = 1L, geometry = sfc_plain),
    nrow = 1L
  )
  tbl_sfc_res <- tibble::new_tibble(
    list(id = 1L, geometry = sfc_res),
    nrow = 1L
  )
  testthat::expect_identical(whep::whep_data_access(tbl_sfc_pub), "unknown")
  testthat::expect_identical(whep::whep_data_access(tbl_sfc_res), "restricted")

  # Class precedence: whep_restricted_tbl not first is promoted to front.
  misordered <- tibble::tibble(x = 1:2)
  attr(misordered, "whep_access") <- "restricted"
  class(misordered) <- c("tbl_df", "whep_restricted_tbl", "tbl", "data.frame")
  promoted <- whep::whep_carry_access(misordered)
  testthat::expect_identical(class(promoted)[[1L]], "whep_restricted_tbl")

  # Plain data.table caller is not mutated in place when marked via whep_carry_access.
  caller_dt <- data.table::data.table(x = c(3L, 1L, 2L))
  marked_dt <- whep::whep_carry_access(caller_dt, fac_present)
  testthat::expect_identical(whep::whep_data_access(caller_dt), "unknown")
  testthat::expect_false(inherits(caller_dt, "whep_restricted_dt"))
  testthat::expect_identical(whep::whep_data_access(marked_dt), "restricted")
  testthat::expect_identical(class(marked_dt)[[1L]], "whep_restricted_dt")
  data.table::setorderv(caller_dt, "x")
  testthat::expect_identical(marked_dt$x, c(3L, 1L, 2L))
})
