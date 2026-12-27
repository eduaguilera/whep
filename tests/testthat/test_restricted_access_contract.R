# Offline contract tests for restricted SACO access, explicit public fallback,
# provenance propagation, publish guards, and shipped registry invariants
# (#1386, #1615). All tests are self-contained and never contact the network.

.contract_public_url <- function(subpath = "world/_pins.yaml") {
  paste0("https://saco.csic.es/public.php/dav/files/TestShareTok/", subpath)
}

.contract_write_csv <- function(lines, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  readr::write_lines(lines, path)
  path
}

.contract_assert_blocked <- function(x) {
  testthat::expect_identical(whep::whep_data_access(x), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(x),
    class = "whep_restricted_publish"
  )
}

.contract_valid_alternatives <- function(reg) {
  pub_aliases <- reg$alias[reg$access == "public"]
  res_rows <- dplyr::filter(reg, .data$access == "restricted")
  alts <- stats::na.omit(res_rows$public_alternative)
  if (length(alts) == 0L) {
    return(TRUE)
  }
  all(nzchar(alts)) &&
    identical(as.character(alts), stringr::str_trim(alts)) &&
    all(alts %in% pub_aliases)
}

.contract_check_registry <- function(reg) {
  testthat::expect_true(all(
    c("alias", "board_url", "version", "access", "public_alternative") %in%
      names(reg)
  ))
  testthat::expect_false(anyNA(reg$access))
  testthat::expect_true(all(reg$access %in% c("public", "restricted")))

  pub_rows <- dplyr::filter(reg, .data$access == "public")
  if (nrow(pub_rows) > 0L) {
    testthat::expect_true(all(
      stringr::str_detect(pub_rows$board_url, whep:::.registry_board_regex())
    ))
  }

  res_rows <- dplyr::filter(reg, .data$access == "restricted")
  if (nrow(res_rows) > 0L) {
    testthat::expect_true(all(
      whep:::.valid_restricted_path(res_rows$board_url)
    ))
  }
  testthat::expect_true(.contract_valid_alternatives(reg))
}

# -- 1. Restricted registry CSV parsing & path invariants ---------------------

testthat::test_that("whep_registry parses restricted CSV rows, public_alternative, and legacy schemas", {
  csv_path <- .contract_write_csv(c(
    "alias,board_url,version,access,public_alternative,notes",
    paste0(
      "pub_base,",
      .contract_public_url(),
      ",20250714T123343Z-114b5,public,,baseline"
    ),
    "res_sub,restricted:sub/dir/_pins.yaml,,restricted,pub_base,licensed",
    "res_root,restricted:_pins.yaml,latest,restricted,,no_alt",
    "res_ver,restricted:v1.2/sub_dir-a/_pins.yaml,,restricted,pub_base,dots_ok"
  ))

  reg <- whep::whep_registry(csv_path)

  testthat::expect_s3_class(reg, "tbl_df")
  testthat::expect_identical(nrow(reg), 4L)
  testthat::expect_identical(
    names(reg),
    c("alias", "board_url", "version", "access", "public_alternative", "notes")
  )
  testthat::expect_true(all(vapply(reg, is.character, logical(1L))))
  testthat::expect_identical(
    reg$access,
    c("public", "restricted", "restricted", "restricted")
  )
  testthat::expect_identical(
    reg$public_alternative,
    c(NA_character_, "pub_base", NA_character_, "pub_base")
  )
  testthat::expect_identical(
    reg$version,
    c("20250714T123343Z-114b5", NA_character_, "latest", NA_character_)
  )
  testthat::expect_identical(
    reg$notes,
    c("baseline", "licensed", "no_alt", "dots_ok")
  )

  # .restricted_board_url resolves root and nested relative paths cleanly and
  # rejects missing or non-scalar inputs.
  base_url <- "https://saco.example/public.php/dav/files/Tok/"
  testthat::expect_identical(
    whep:::.restricted_board_url("restricted:_pins.yaml", base_url),
    paste0(base_url, "_pins.yaml")
  )
  testthat::expect_identical(
    whep:::.restricted_board_url(
      "restricted:v1.2/sub_dir-a/_pins.yaml",
      base_url
    ),
    paste0(base_url, "v1.2/sub_dir-a/_pins.yaml")
  )
  testthat::expect_error(
    whep:::.restricted_board_url(NA_character_, base_url),
    class = "whep_registry_error"
  )
  testthat::expect_error(
    whep:::.restricted_board_url(
      c("restricted:_pins.yaml", "restricted:a/_pins.yaml"),
      base_url
    ),
    class = "whep_registry_error"
  )

  # Legacy 3-column CSV (no access/public_alternative) resolves as public
  # without inspecting restricted credentials.
  legacy_csv <- .contract_write_csv(c(
    "alias,board_url,version",
    paste0("legacy_pub,", .contract_public_url(), ",")
  ))
  legacy_reg <- whep::whep_registry(legacy_csv)
  testthat::expect_false("access" %in% names(legacy_reg))
  testthat::local_mocked_bindings(
    .open_restricted_board = function(...) {
      stop("must not open restricted board for legacy public row")
    },
    .package = "whep"
  )
  resolved <- whep:::.resolve_access(c(legacy_reg))
  testthat::expect_null(resolved$board)
  testthat::expect_null(resolved$data_access)

  # All-NA logical public_alternative is allowed; mixed logical is refused.
  na_alt_reg <- tibble::tibble(
    alias = c("p1", "r1"),
    board_url = c(.contract_public_url(), "restricted:a/_pins.yaml"),
    version = c("", ""),
    access = c("public", "restricted"),
    public_alternative = c(NA, NA)
  )
  testthat::expect_identical(nrow(whep:::.validate_registry(na_alt_reg)), 2L)

  bad_alt_reg <- dplyr::mutate(na_alt_reg, public_alternative = c(NA, TRUE))
  testthat::expect_error(
    whep:::.validate_registry(bad_alt_reg),
    class = "whep_registry_error"
  )

  # .validate_registry preserves restricted provenance on a restricted registry.
  res_marked_reg <- whep::whep_carry_access(
    na_alt_reg,
    tibble::tibble(data_access = "restricted")
  )
  checked_marked <- whep:::.validate_registry(res_marked_reg)
  .contract_assert_blocked(checked_marked)
})

testthat::test_that("whep_registry rejects malformed restricted CSV rows and path escapes naming the file", {
  bad_csv_cases <- list(
    blank_access = c(
      "alias,board_url,version,access,public_alternative",
      paste0("a,", .contract_public_url(), ",,,")
    ),
    unknown_access = c(
      "alias,board_url,version,access,public_alternative",
      "a,restricted:sub/_pins.yaml,,internal,"
    ),
    restricted_with_public_url = c(
      "alias,board_url,version,access,public_alternative",
      paste0("a,", .contract_public_url(), ",,restricted,")
    ),
    public_with_restricted_url = c(
      "alias,board_url,version,access,public_alternative",
      "a,restricted:sub/_pins.yaml,,public,"
    )
  )

  purrr::walk(bad_csv_cases, \(lines) {
    csv_path <- .contract_write_csv(lines)
    err <- testthat::expect_error(
      whep::whep_registry(csv_path),
      class = "whep_registry_error"
    )
    testthat::expect_match(
      conditionMessage(err),
      basename(csv_path),
      fixed = TRUE
    )
  })

  # Additional path-escape and delimiter edge cases for .valid_restricted_path.
  bad_paths <- c(
    "restricted:./_pins.yaml",
    "restricted:a/./_pins.yaml",
    "restricted:a/%2E%2E/_pins.yaml",
    "restricted:a/_pins.yaml#frag",
    "restricted:a%23b/_pins.yaml",
    "restricted:a%3Fb/_pins.yaml",
    "restricted:a%5Cb/_pins.yaml",
    "restricted:a b/_pins.yaml",
    "restricted:a//_pins.yaml",
    "restricted://a/_pins.yaml"
  )
  testthat::expect_true(all(!whep:::.valid_restricted_path(bad_paths)))

  good_paths <- c(
    "restricted:_pins.yaml",
    "restricted:v1.2/sub_dir-a/_pins.yaml",
    "restricted:a/b/c/_pins.yaml"
  )
  testthat::expect_true(all(whep:::.valid_restricted_path(good_paths)))
})

# -- 2. Credentials, status reporting, abort guidance, and explicit fallback --

testthat::test_that("restricted credentials decode logins, accept share-link WebDAV URLs, and uphold status precedence", {
  # Percent-encoded account login is decoded and trailing slash is appended.
  .local_restricted_env(
    board = "https://saco.example/remote.php/dav/files/user%40csic.es/folder",
    secret = "tok-secret",
    user = ""
  )
  creds_acct <- whep:::.restricted_credentials()
  testthat::expect_identical(creds_acct$type, "account")
  testthat::expect_identical(creds_acct$user, "user@csic.es")
  testthat::expect_identical(
    creds_acct$base,
    "https://saco.example/remote.php/dav/files/user%40csic.es/folder/"
  )

  # Share link already in WebDAV form stays share_link and honours user override.
  dav_share <- "https://saco.csic.es/public.php/dav/files/ShareTok99"
  testthat::expect_identical(whep:::.share_link_dav(dav_share), dav_share)
  .local_restricted_env(board = dav_share, secret = "share-pw", user = "")
  creds_share <- whep:::.restricted_credentials()
  testthat::expect_identical(creds_share$type, "share_link")
  testthat::expect_identical(creds_share$user, "anonymous")
  testthat::expect_identical(creds_share$base, paste0(dav_share, "/"))

  .local_restricted_env(board = dav_share, secret = "share-pw", user = "alice")
  testthat::expect_identical(whep:::.restricted_credentials()$user, "alice")

  # Board set without secret counts as unconfigured.
  withr::local_envvar(
    WHEP_RESTRICTED_BOARD = "https://saco.csic.es/s/ShareTok99",
    WHEP_RESTRICTED_SECRET = NA,
    WHEP_RESTRICTED_USER = NA
  )
  testthat::expect_null(whep:::.restricted_credentials())
  testthat::expect_identical(whep:::.url_host(NULL), NA_character_)

  # whep_data_access_status() schema and unconfigured-vs-unchecked precedence:
  # unconfigured + check = FALSE must report "not_configured", not "not_checked".
  testthat::local_mocked_bindings(
    .whep_registry = .toy_registry,
    .probe_restricted = function(...) stop("must not probe when unconfigured"),
    .package = "whep"
  )
  st_unconf <- whep::whep_data_access_status(check = FALSE)
  testthat::expect_identical(
    names(st_unconf),
    c(
      "input",
      "public_alternative",
      "configured",
      "credential_type",
      "host",
      "status"
    )
  )
  testthat::expect_true(is.logical(st_unconf$configured))
  testthat::expect_identical(
    st_unconf$status,
    c("not_configured", "not_configured")
  )
  testthat::expect_true(all(is.na(st_unconf$credential_type)))
  testthat::expect_true(all(is.na(st_unconf$host)))

  # Share link configured + check = FALSE reports "not_checked" without leaking
  # token or password and without probing.
  .local_restricted_env(
    board = "https://saco.csic.es/s/SecretShareTok42",
    secret = "SuperSecretPw99"
  )
  st_share <- whep::whep_data_access_status(check = FALSE)
  testthat::expect_true(all(st_share$configured))
  testthat::expect_identical(
    st_share$credential_type,
    c("share_link", "share_link")
  )
  testthat::expect_identical(st_share$host, c("saco.csic.es", "saco.csic.es"))
  testthat::expect_identical(st_share$status, c("not_checked", "not_checked"))
  flat_vals <- unlist(lapply(st_share, as.character))
  testthat::expect_false(any(grepl(
    "SecretShareTok42|SuperSecretPw99",
    flat_vals
  )))

  # Zero restricted rows: unconfigured vs configured with check = FALSE.
  pub_only <- dplyr::filter(.toy_registry(), .data$access == "public")
  testthat::local_mocked_bindings(
    .whep_registry = function() pub_only,
    .probe_restricted = function(...) stop("must not probe"),
    .package = "whep"
  )
  st_empty_nocheck <- whep::whep_data_access_status(check = FALSE)
  testthat::expect_identical(nrow(st_empty_nocheck), 1L)
  testthat::expect_true(is.na(st_empty_nocheck$input))
  testthat::expect_identical(st_empty_nocheck$status, "not_checked")

  withr::local_envvar(WHEP_RESTRICTED_BOARD = NA, WHEP_RESTRICTED_SECRET = NA)
  st_empty_unconf <- whep::whep_data_access_status(check = TRUE)
  testthat::expect_identical(nrow(st_empty_unconf), 1L)
  testthat::expect_true(is.na(st_empty_unconf$input))
  testthat::expect_identical(st_empty_unconf$status, "not_configured")

  # Heterogeneous per-row statuses across 4 restricted pins without aborting.
  multi_reg <- tibble::tribble(
    ~alias,    ~board_url,                     ~version, ~access,      ~public_alternative,
    "pin_ok",  "restricted:ok/_pins.yaml",     NA,       "restricted", "read_example",
    "pin_401", "restricted:auth/_pins.yaml",   NA,       "restricted", "read_example",
    "pin_net", "restricted:down/_pins.yaml",   NA,       "restricted", NA_character_,
    "pin_404", "restricted:miss/_pins.yaml",   NA,       "restricted", NA_character_
  )
  ok_board <- .toy_restricted_board(alias = "pin_ok")
  .local_restricted_env()
  testthat::local_mocked_bindings(
    .whep_registry = function() multi_reg,
    .probe_restricted = function(url, headers, verb) {
      if (grepl("/ok/", url, fixed = TRUE)) {
        "available"
      } else if (grepl("/auth/", url, fixed = TRUE)) {
        "unauthorised"
      } else if (grepl("/down/", url, fixed = TRUE)) {
        "unreachable"
      } else {
        "missing"
      }
    },
    .build_board_with_progress = function(...) ok_board,
    .package = "whep"
  )
  st_multi <- whep::whep_data_access_status(check = TRUE)
  testthat::expect_identical(
    st_multi$status,
    c("available", "unauthorised", "unreachable", "missing")
  )
})

testthat::test_that("unavailable restricted reads and version listings abort with guidance and permit explicit fallback", {
  reg_csv <- .contract_write_csv(c(
    "alias,board_url,version,access,public_alternative",
    paste0("public_alt,", .contract_public_url(), ",,public,"),
    "restricted_main,restricted:main/_pins.yaml,,restricted,public_alt"
  ))
  reg <- whep::whep_registry(reg_csv)

  pub_data <- tibble::tibble(year = 2001L:2003L, value = c(10, 20, 30))
  pub_board <- .toy_restricted_board(data = pub_data, alias = "public_alt")
  res_data <- tibble::tibble(year = 2001L:2003L, value = c(100, 200, 300))
  res_board <- .toy_restricted_board(data = res_data, alias = "restricted_main")
  empty_board <- pins::board_folder(withr::local_tempdir())

  # Helper checks both whep_read_file() and whep_list_file_versions() fail loud
  # with structured fields and public_alternative advice, never touching public.
  assert_both_unavailable <- function(expected_reason) {
    for (expr_fn in list(
      function() {
        suppressMessages(whep::whep_read_file(
          "restricted_main",
          registry = reg
        ))
      },
      function() {
        whep::whep_list_file_versions("restricted_main", registry = reg)
      }
    )) {
      err <- testthat::expect_error(
        expr_fn(),
        class = "whep_restricted_unavailable"
      )
      testthat::expect_identical(err$input, "restricted_main")
      testthat::expect_identical(err$reason, expected_reason)
      testthat::expect_identical(err$public_alternative, "public_alt")
      msg <- conditionMessage(err)
      testthat::expect_match(msg, "public_alt", fixed = TRUE)
      testthat::expect_match(msg, "Public alternative you can use instead")
      testthat::expect_match(msg, "results can differ")
      testthat::expect_match(msg, "WHEP_RESTRICTED_BOARD", fixed = TRUE)
      testthat::expect_match(msg, "WHEP_RESTRICTED_SECRET", fixed = TRUE)
      testthat::expect_match(msg, "whep_data_access_status", fixed = TRUE)
      testthat::expect_false(grepl("TopSecretPw", msg, fixed = TRUE))
    }
  }

  testthat::local_mocked_bindings(
    .download_public = function(...) stop("must never auto-fallback to public"),
    .get_remote_board = function(...) stop("must not open public remote board"),
    .package = "whep"
  )

  # 1. not_configured
  withr::with_envvar(
    c(
      WHEP_RESTRICTED_BOARD = NA,
      WHEP_RESTRICTED_SECRET = NA,
      WHEP_RESTRICTED_USER = NA
    ),
    assert_both_unavailable("not_configured")
  )

  # 2. unauthorised, 3. unreachable, 4. missing
  .local_restricted_env(secret = "TopSecretPw")
  for (probe_reason in c("unauthorised", "unreachable")) {
    testthat::with_mocked_bindings(
      assert_both_unavailable(probe_reason),
      .probe_restricted = function(...) probe_reason,
      .package = "whep"
    )
  }
  testthat::with_mocked_bindings(
    assert_both_unavailable("missing"),
    .probe_restricted = function(...) "available",
    .build_board_with_progress = function(...) empty_board,
    .package = "whep"
  )

  # httr2 error classes and unknown reason formatting.
  testthat::expect_identical(
    whep:::.restricted_error_reason(rlang::error_cnd("httr2_http_401")),
    "unauthorised"
  )
  testthat::expect_identical(
    whep:::.restricted_error_reason(rlang::error_cnd("httr2_http_403")),
    "unauthorised"
  )
  testthat::expect_identical(
    whep:::.restricted_error_reason(rlang::error_cnd("httr2_http_404")),
    "missing"
  )
  testthat::expect_match(
    whep:::.restricted_reason("unexpected_code"),
    "Unknown reason"
  )

  # .arg_match_access lists both restricted and public values and keeps parent.
  choose_src <- function(source = c("pub_a", "pub_b", "res_a", "res_b")) {
    whep:::.arg_match_access(
      source,
      c("pub_a", "pub_b", "res_a", "res_b"),
      c("res_a", "res_b")
    )
  }
  err_arg <- testthat::expect_error(choose_src("invalid_src"))
  testthat::expect_s3_class(err_arg$parent, "error")
  testthat::expect_match(conditionMessage(err_arg), "Restricted access:")
  testthat::expect_match(conditionMessage(err_arg), "res_a")
  testthat::expect_match(conditionMessage(err_arg), "res_b")
  testthat::expect_match(conditionMessage(err_arg), "Public:")
  testthat::expect_match(conditionMessage(err_arg), "pub_a")
  testthat::expect_match(conditionMessage(err_arg), "pub_b")

  # End-to-end explicit fallback: catch unavailable error and read
  # err$public_alternative explicitly from the same registry.
  caught <- withr::with_envvar(
    c(WHEP_RESTRICTED_BOARD = NA, WHEP_RESTRICTED_SECRET = NA),
    rlang::catch_cnd(
      suppressMessages(whep::whep_read_file("restricted_main", registry = reg)),
      classes = "error"
    )
  )
  testthat::expect_s3_class(caught, "whep_restricted_unavailable")
  testthat::expect_identical(caught$public_alternative, "public_alt")

  pub_out <- testthat::with_mocked_bindings(
    suppressMessages(
      whep::whep_read_file(caught$public_alternative, registry = reg)
    ),
    .download_public = function(file_info, version, own_inputs) {
      pins::pin_download(pub_board, file_info$alias, version = version)
    },
    .package = "whep"
  )
  testthat::expect_equal(pub_out, pub_data)
  testthat::expect_false("data_access" %in% names(pub_out))
  testthat::expect_null(attr(pub_out, "whep_access"))
  testthat::expect_identical(whep::whep_data_access(pub_out), "unknown")
  testthat::expect_identical(whep::whep_assert_publishable(pub_out), pub_out)

  # Restricted reads with Arrow year pushdown (matching and zero-row) and raw
  # path mode preserve restricted provenance.
  testthat::with_mocked_bindings(
    {
      yr_hit <- suppressMessages(
        whep::whep_read_file("restricted_main", years = 2002L, registry = reg)
      )
      testthat::expect_identical(nrow(yr_hit), 1L)
      testthat::expect_identical(yr_hit$data_access, "restricted")
      .contract_assert_blocked(yr_hit)

      yr_empty <- suppressMessages(
        whep::whep_read_file("restricted_main", years = 1999L, registry = reg)
      )
      testthat::expect_identical(nrow(yr_empty), 0L)
      testthat::expect_identical(attr(yr_empty, "whep_access"), "restricted")
      .contract_assert_blocked(yr_empty)

      raw_paths <- suppressMessages(
        whep::whep_read_file("restricted_main", type = "raw", registry = reg)
      )
      testthat::expect_true(length(raw_paths) >= 1L)
      testthat::expect_identical(attr(raw_paths, "data_access"), "restricted")
      testthat::expect_identical(attr(raw_paths, "whep_access"), "restricted")
      .contract_assert_blocked(raw_paths)
    },
    .probe_restricted = function(...) "available",
    .build_board_with_progress = function(...) res_board,
    .package = "whep"
  )
})

# -- 3. whep_data_access() & whep_carry_access() propagation contracts --------

testthat::test_that("whep_data_access classifies NULL, atomics, tibbles, lists, and edge marks", {
  clean_objects <- list(
    null_obj = NULL,
    empty_list = list(),
    int_vec = 1L:3L,
    bare_string = "restricted",
    plain_tbl = tibble::tibble(x = 1L:2L),
    zero_row_col = tibble::tibble(x = integer(), data_access = character()),
    public_na_col = tibble::tibble(x = 1L:2L, data_access = c("public", NA)),
    num_col = tibble::tibble(x = 1L:2L, data_access = c(1, 2)),
    lgl_col = tibble::tibble(x = 1L:2L, data_access = c(TRUE, FALSE)),
    raw_col = tibble::tibble(x = 1L, data_access = as.raw(1L)),
    other_name_col = tibble::tibble(x = 1L, data_access_note = "restricted"),
    posix_lt = as.POSIXlt("2025-01-01", tz = "UTC"),
    plain_dt = data.table::data.table(x = 1L:2L),
    nested_pub = list(a = NULL, b = list(c = tibble::tibble(x = 1L)))
  )
  purrr::walk(clean_objects, \(obj) {
    testthat::expect_identical(whep::whep_data_access(obj), "unknown")
  })

  res_tbl <- whep::whep_carry_access(
    tibble::tibble(x = 1L),
    tibble::tibble(data_access = "restricted")
  )
  res_dt <- whep::whep_carry_access(
    data.table::data.table(x = 1L),
    tibble::tibble(data_access = "restricted")
  )
  res_path <- structure("grid.nc", data_access = "restricted")
  cls_only_tbl <- structure(
    tibble::tibble(x = 1L),
    class = c("whep_restricted_tbl", "tbl_df", "tbl", "data.frame")
  )
  cls_only_dt <- data.table::data.table(x = 1L)
  data.table::setattr(
    cls_only_dt,
    "class",
    c("whep_restricted_dt", class(cls_only_dt))
  )
  res_posix <- as.POSIXlt("2025-01-01", tz = "UTC")
  attr(res_posix, "whep_access") <- "restricted"

  restricted_objects <- list(
    col_x = tibble::tibble(x = 1L, data_access.x = "restricted"),
    col_y = tibble::tibble(x = 1L, data_access.y = "restricted"),
    col_dots = tibble::tibble(x = 1L, data_access...4 = "restricted"),
    attr_da = structure(tibble::tibble(x = 1L), data_access = "restricted"),
    attr_vec = structure(
      tibble::tibble(x = 1L),
      whep_access = c("public", "restricted")
    ),
    attr_list = structure(
      tibble::tibble(x = 1L),
      whep_access = list("public", "restricted")
    ),
    cls_tbl = cls_only_tbl,
    cls_dt = cls_only_dt,
    deep_tbl = list(a = NULL, b = list(c = list(d = res_tbl))),
    deep_dt = list(a = tibble::tibble(k = 1L), b = list(res_dt)),
    deep_path = list(a = NULL, b = list(path = res_path)),
    attr_list_obj = structure(list(a = 1L), whep_access = "restricted"),
    nested_list_col = tibble::tibble(id = 1L, items = list(list(res_tbl))),
    marked_posix = res_posix
  )
  purrr::walk(restricted_objects, .contract_assert_blocked)
})

testthat::test_that("whep_carry_access propagates taint across tibbles, lists, data.tables, paths, and NULL/public inputs", {
  pub_tbl <- tibble::tibble(year = 2001L:2002L, value = c(10, 20))
  pub_tbl2 <- tibble::tibble(year = 2001L:2002L, weight = c(1, 2))
  pub_list <- list(summary = pub_tbl, count = 2L)
  res_src <- tibble::tibble(year = 2001L, data_access = "restricted")
  res_list <- list(meta = NULL, inner = list(res_src))

  # NULL and public inputs remain completely untouched.
  testthat::expect_null(whep::whep_carry_access(NULL))
  testthat::expect_null(whep::whep_carry_access(NULL, NULL, pub_tbl))

  unchanged_tbl <- whep::whep_carry_access(
    pub_tbl,
    NULL,
    list(a = NULL, b = pub_tbl2)
  )
  testthat::expect_identical(unchanged_tbl, pub_tbl)
  testthat::expect_identical(whep::whep_data_access(unchanged_tbl), "unknown")

  unchanged_list <- whep::whep_carry_access(pub_list, NULL, pub_tbl2)
  testthat::expect_identical(unchanged_list, pub_list)
  testthat::expect_identical(whep::whep_data_access(unchanged_list), "unknown")

  # Restricted upstream in any position taints tibbles without adding columns.
  tainted_tbl <- whep::whep_carry_access(pub_tbl, NULL, pub_tbl2, res_list)
  testthat::expect_identical(class(tainted_tbl)[[1L]], "whep_restricted_tbl")
  testthat::expect_identical(attr(tainted_tbl, "whep_access"), "restricted")
  testthat::expect_identical(names(tainted_tbl), names(pub_tbl))
  testthat::expect_identical(whep::whep_data_access(pub_tbl), "unknown")
  .contract_assert_blocked(tainted_tbl)

  # Plain data.frame target becomes whep_restricted_tbl without extra columns.
  plain_df <- data.frame(year = 2001L:2002L, value = c(10, 20))
  tainted_df <- whep::whep_carry_access(plain_df, res_src)
  testthat::expect_identical(class(tainted_df)[[1L]], "whep_restricted_tbl")
  testthat::expect_identical(names(tainted_df), names(plain_df))
  .contract_assert_blocked(tainted_df)

  # List and path targets receive data_access and whep_access attributes.
  tainted_list <- whep::whep_carry_access(pub_list, NULL, res_src)
  testthat::expect_identical(attr(tainted_list, "whep_access"), "restricted")
  testthat::expect_identical(attr(tainted_list, "data_access"), "restricted")
  testthat::expect_identical(whep::whep_data_access(pub_list), "unknown")
  .contract_assert_blocked(tainted_list)

  tainted_path <- whep::whep_carry_access("outputs/grid.nc", NULL, res_src)
  testthat::expect_identical(attr(tainted_path, "whep_access"), "restricted")
  testthat::expect_identical(attr(tainted_path, "data_access"), "restricted")
  .contract_assert_blocked(tainted_path)

  # Idempotency and fast-path on already-marked tibble and data.table.
  tainted_twice <- whep::whep_carry_access(tainted_tbl, pub_tbl, res_src)
  testthat::expect_identical(tainted_twice, tainted_tbl)
  testthat::expect_identical(
    sum(class(tainted_twice) == "whep_restricted_tbl"),
    1L
  )

  pub_dt <- data.table::data.table(year = 2001L:2002L, value = c(10, 20))
  tainted_dt <- whep::whep_carry_access(pub_dt, NULL, res_src)
  tainted_dt_twice <- whep::whep_carry_access(tainted_dt, res_src)
  testthat::expect_identical(tainted_dt_twice, tainted_dt)
  testthat::expect_identical(names(tainted_dt), names(pub_dt))
  testthat::expect_identical(whep::whep_data_access(pub_dt), "unknown")
  .contract_assert_blocked(tainted_dt)

  # Remaining S3 propagation paths on whep_restricted_dt & whep_restricted_tbl.
  df_from_dt <- as.data.frame(tainted_dt)
  testthat::expect_false(data.table::is.data.table(df_from_dt))
  testthat::expect_identical(attr(df_from_dt, "whep_access"), "restricted")
  .contract_assert_blocked(df_from_dt)

  dt_ops <- list(
    dplyr::group_by(tainted_dt, year),
    dplyr::filter(tainted_dt, value > 10),
    dplyr::mutate(tainted_dt, doubled = value * 2),
    dplyr::reframe(tainted_dt, bounds = range(value))
  )
  purrr::walk(dt_ops, .contract_assert_blocked)

  # Base `[<-` replacement and vctrs plain data.frame coercion preserve taint.
  r_mod <- tainted_tbl
  r_mod[1L, "value"] <- 99
  .contract_assert_blocked(r_mod)

  df_other <- data.frame(year = 2003L, value = 30)
  .contract_assert_blocked(vctrs::vec_rbind(df_other, tainted_tbl))
  .contract_assert_blocked(vctrs::vec_rbind(tainted_tbl, df_other))
})

# -- 4. Pin-publish / upload safety guard contracts ---------------------------

testthat::test_that("publish guards block all restricted shapes before board I/O and return clean inputs invisibly", {
  clean_inputs <- list(
    NULL,
    tibble::tibble(x = 1L:2L),
    tibble::tibble(x = 1L:2L, data_access = c("public", NA_character_)),
    data.table::data.table(x = 1L:2L),
    list(a = tibble::tibble(x = 1L)),
    "outputs/public.nc"
  )
  purrr::walk(clean_inputs, \(obj) {
    vis <- withVisible(whep::whep_assert_publishable(obj))
    testthat::expect_false(vis$visible)
    testthat::expect_identical(vis$value, obj)
  })

  # .create_pin_version must abort BEFORE touching pins::pin_upload() across
  # every restricted representation, including polity-keyed pin aliases.
  res_tbl <- whep::whep_carry_access(
    tibble::tibble(x = 1L),
    tibble::tibble(data_access = "restricted")
  )
  res_dt <- whep::whep_carry_access(
    data.table::data.table(x = 1L),
    tibble::tibble(data_access = "restricted")
  )
  blocked_payloads <- list(
    restricted_tbl = res_tbl,
    restricted_dt = res_dt,
    col_exact = tibble::tibble(x = 1L, data_access = "restricted"),
    col_join_x = tibble::tibble(x = 1L, data_access.x = "restricted"),
    col_join_y = tibble::tibble(x = 1L, data_access.y = "restricted"),
    attr_whep = structure(tibble::tibble(x = 1L), whep_access = "restricted"),
    attr_da = structure(tibble::tibble(x = 1L), data_access = "restricted"),
    list_col = tibble::tibble(id = 1L, nested = list(res_tbl))
  )

  pub_board <- pins::board_temp(versioned = TRUE)
  testthat::with_mocked_bindings(
    {
      purrr::walk(blocked_payloads, \(payload) {
        testthat::expect_error(
          whep:::.create_pin_version(payload, pub_board, "blocked_pin"),
          class = "whep_restricted_publish"
        )
      })
      testthat::expect_error(
        whep:::.create_pin_version(res_tbl, pub_board, "admin-shares"),
        class = "whep_restricted_publish"
      )
    },
    pin_upload = function(...) stop("pin_upload must never be called"),
    .package = "pins"
  )
  testthat::expect_length(pins::pin_list(pub_board), 0L)

  # inst/scripts/prepare_upload.R refuses restricted RDS, CSV, and Parquet
  # before uploading or touching clipboard, while allowing clean Parquet.
  script <- system.file("scripts", "prepare_upload.R", package = "whep")
  if (nzchar(script) && file.exists(script)) {
    env <- new.env(parent = globalenv())
    source(script, local = env)

    res_rds <- withr::local_tempfile(fileext = ".rds")
    res_csv <- withr::local_tempfile(fileext = ".csv")
    res_pq <- withr::local_tempfile(fileext = ".parquet")
    clean_pq <- withr::local_tempfile(fileext = ".parquet")

    saveRDS(res_tbl, res_rds)
    res_col_df <- tibble::tibble(x = 1L:2L, data_access = "restricted")
    readr::write_csv(res_col_df, res_csv)
    nanoparquet::write_parquet(res_col_df, res_pq)
    nanoparquet::write_parquet(tibble::tibble(x = 1L:2L), clean_pq)

    for (bad_file in c(res_rds, res_csv, res_pq)) {
      testthat::expect_error(
        suppressMessages(env$prepare_for_upload(bad_file, "blocked_upload")),
        class = "whep_restricted_publish"
      )
    }

    clean_ver <- suppressMessages(
      env$create_version(
        env$read_input(clean_pq),
        pub_board,
        "clean_upload"
      )
    )
    testthat::expect_true(rlang::is_string(clean_ver) && nzchar(clean_ver))
    testthat::expect_identical(pins::pin_list(pub_board), "clean_upload")
  }
})

# -- 5. Shipped inst/extdata/whep_inputs.csv registry invariants --------------

testthat::test_that("shipped inst/extdata/whep_inputs.csv satisfies access, public_alternative, and whep_inputs parity invariants", {
  csv_path <- system.file("extdata", "whep_inputs.csv", package = "whep")
  testthat::expect_true(nzchar(csv_path) && fs::file_exists(csv_path))

  shipped_csv <- whep::whep_registry(csv_path)
  testthat::expect_gt(nrow(shipped_csv), 0L)
  .contract_check_registry(shipped_csv)

  # Full 5-column parity between inst/extdata/whep_inputs.csv and data/whep_inputs.rda.
  testthat::expect_equal(
    tibble::as_tibble(shipped_csv),
    tibble::as_tibble(whep::whep_inputs),
    ignore_attr = TRUE
  )

  # Non-vacuous proof that the restricted-row registry invariant checker works
  # when restricted rows with and without public_alternative are present.
  mixed_csv <- .contract_write_csv(c(
    "alias,board_url,version,access,public_alternative",
    paste0("pub_ref,", .contract_public_url(), ",,public,"),
    "res_with_alt,restricted:a/_pins.yaml,,restricted,pub_ref",
    "res_no_alt,restricted:b/_pins.yaml,,restricted,"
  ))
  .contract_check_registry(whep::whep_registry(mixed_csv))

  # Restricted rows pointing to a missing alias, another restricted alias, or a
  # whitespace-only alternative are caught by the contract predicate.
  broken_alt_csv <- .contract_write_csv(c(
    "alias,board_url,version,access,public_alternative",
    paste0("pub_ref,", .contract_public_url(), ",,public,"),
    "res_bad_alt,restricted:a/_pins.yaml,,restricted,missing_alias"
  ))
  testthat::expect_false(
    .contract_valid_alternatives(whep::whep_registry(broken_alt_csv))
  )

  res_to_res_csv <- .contract_write_csv(c(
    "alias,board_url,version,access,public_alternative",
    "res_a,restricted:a/_pins.yaml,,restricted,",
    "res_b,restricted:b/_pins.yaml,,restricted,res_a"
  ))
  testthat::expect_false(
    .contract_valid_alternatives(whep::whep_registry(res_to_res_csv))
  )

  ws_alt_reg <- tibble::tibble(
    alias = c("pub_ref", "res_ws"),
    board_url = c(.contract_public_url(), "restricted:a/_pins.yaml"),
    version = c("", ""),
    access = c("public", "restricted"),
    public_alternative = c(NA_character_, "   ")
  )
  testthat::expect_false(.contract_valid_alternatives(ws_alt_reg))
})

testthat::test_that("shipped inst/extdata/whep_inputs.csv passes pointblank column expectations", {
  testthat::skip_if_not_installed("pointblank")

  csv_path <- system.file("extdata", "whep_inputs.csv", package = "whep")
  shipped_csv <- whep::whep_registry(csv_path)

  pointblank::expect_col_exists(
    shipped_csv,
    columns = c("alias", "board_url", "version", "access", "public_alternative")
  )
  pointblank::expect_col_vals_not_null(
    shipped_csv,
    columns = c("alias", "board_url", "access")
  )
  pointblank::expect_col_vals_in_set(
    shipped_csv,
    columns = "access",
    set = c("public", "restricted")
  )
})
