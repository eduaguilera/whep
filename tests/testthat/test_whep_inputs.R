.wi_write_csv <- function(dir, name, df) {
  path <- file.path(dir, name)
  readr::write_csv(df, path, na = "")
  path
}

testthat::test_that("whep_inputs satisfies schema, text-column, and registry contracts", {
  reg <- whep::whep_inputs

  testthat::expect_s3_class(reg, "tbl_df")
  testthat::expect_gt(nrow(reg), 0L)
  testthat::expect_named(
    reg,
    c("alias", "board_url", "version", "access", "public_alternative")
  )

  # Every column stays character (including all-NA public_alternative, #1386).
  testthat::expect_true(all(vapply(reg, is.character, logical(1L))))

  # Registry passes the package's own validator unchanged.
  validated <- whep:::.validate_registry(reg)
  testthat::expect_identical(
    tibble::as_tibble(validated),
    tibble::as_tibble(reg)
  )
})

testthat::test_that("whep_inputs aliases, URLs, versions, and access fields are well-formed", {
  reg <- whep::whep_inputs

  testthat::expect_false(anyNA(reg$alias))
  testthat::expect_true(all(nzchar(trimws(reg$alias))))
  testthat::expect_identical(reg$alias, trimws(reg$alias))
  testthat::expect_identical(anyDuplicated(reg$alias), 0L)

  testthat::expect_false(anyNA(reg$access))
  testthat::expect_true(all(reg$access %in% c("public", "restricted")))

  pub <- reg$access == "public"
  testthat::expect_true(all(stringr::str_detect(
    reg$board_url[pub],
    whep:::.registry_board_regex()
  )))
  testthat::expect_true(all(is.na(reg$public_alternative[pub])))

  if (any(!pub)) {
    testthat::expect_true(all(whep:::.valid_restricted_path(
      reg$board_url[!pub]
    )))
    alts <- stats::na.omit(reg$public_alternative[!pub])
    testthat::expect_true(all(alts %in% reg$alias[pub]))
  }

  # Every shipped pin carries an explicit frozen UTC pins version string.
  testthat::expect_false(anyNA(reg$version))
  testthat::expect_true(all(stringr::str_detect(
    reg$version,
    whep:::.pins_version_regex()
  )))
})

testthat::test_that("whep_inputs matches inst/extdata/whep_inputs.csv via whep_registry()", {
  csv_path <- system.file("extdata", "whep_inputs.csv", package = "whep")
  testthat::expect_true(nzchar(csv_path) && file.exists(csv_path))

  from_csv <- whep::whep_registry(csv_path)
  testthat::expect_identical(
    tibble::as_tibble(from_csv),
    tibble::as_tibble(whep::whep_inputs)
  )
})

testthat::test_that("whep_inputs resolves every alias via lookup and version helpers offline", {
  reg <- whep::whep_inputs

  for (alias in reg$alias) {
    info <- whep:::.fetch_file_info(alias, reg)
    row <- reg[reg$alias == alias, ]
    testthat::expect_identical(info$alias, row$alias)
    testthat::expect_identical(info$board_url, row$board_url)
    testthat::expect_identical(info$version, row$version)
    testthat::expect_identical(info$access, row$access)
    testthat::expect_identical(
      whep:::.choose_version(info$version, NULL),
      row$version
    )
    testthat::expect_null(whep:::.choose_version(info$version, "latest"))
  }

  testthat::expect_error(
    whep:::.fetch_file_info("nonexistent_alias_999", reg),
    "There is no file entry"
  )
  testthat::expect_error(
    whep:::.fetch_file_info("", reg),
    "There is no file entry"
  )
})

testthat::test_that("whep_inputs registers documented historical trade, legacy, and regional boards", {
  reg <- whep::whep_inputs

  # Documented historical trade pins (R/whep_inputs.R section).
  hist_exp <- reg[reg$alias == "historical-trade-exports", ]
  hist_imp <- reg[reg$alias == "historical-trade-imports", ]
  testthat::expect_identical(nrow(hist_exp), 1L)
  testthat::expect_identical(nrow(hist_imp), 1L)
  testthat::expect_identical(hist_exp$version, "20260325T121518Z-d548c")
  testthat::expect_identical(hist_imp$version, "20260325T121523Z-72a63")
  testthat::expect_identical(hist_exp$access, "public")
  testthat::expect_identical(hist_imp$access, "public")

  # Legacy reference and predecessor batch aliases remain registered.
  testthat::expect_true(all(
    whep:::.legacy_reference_aliases() %in% reg$alias
  ))
  testthat::expect_true(all(
    whep:::.predecessor_batch_aliases() %in% reg$alias
  ))

  # Core world and Spain nitrogen pins sit on their expected boards.
  world_aliases <- c(
    "faostat-production",
    "polycell_support",
    "luh2-areas",
    "gdp-population"
  )
  spain_aliases <- c("stock_prod_ygps", "npp_ygpit", "livestock_prod_ygps")
  testthat::expect_true(all(grepl(
    "/world/_pins\\.yaml$",
    reg$board_url[match(world_aliases, reg$alias)]
  )))
  testthat::expect_true(all(grepl(
    "/nitrogen_spain/_pins\\.yaml$",
    reg$board_url[match(spain_aliases, reg$alias)]
  )))
})

testthat::test_that("whep_registry validates custom CSV registries offline and rejects malformed ones", {
  dir <- withr::local_tempdir()
  pub_url <- paste0(
    "https://saco.csic.es/public.php/dav/files/TOKEN123/world/_pins.yaml"
  )

  valid_df <- tibble::tribble(
    ~alias,  ~board_url,                ~version,                 ~access,      ~public_alternative, ~note,
    "pin_a", pub_url,                   "20260101T000000Z-abc12", "public",     NA_character_,       "frozen",
    "pin_b", pub_url,                   "latest",                 "public",     NA_character_,       "latest",
    "pin_c", pub_url,                   NA_character_,            "public",     NA_character_,       "blank",
    "pin_r", "restricted:priv/_pins.yaml", "20260102T000000Z-def34", "restricted", "pin_a",          "private"
  )
  valid_csv <- .wi_write_csv(dir, "valid.csv", valid_df)
  loaded <- whep::whep_registry(valid_csv)
  testthat::expect_identical(nrow(loaded), 4L)
  testthat::expect_identical(
    loaded$note,
    c("frozen", "latest", "blank", "private")
  )
  testthat::expect_true(is.na(loaded$version[loaded$alias == "pin_c"]))

  # Missing file aborts with whep_registry_error.
  testthat::expect_error(
    whep::whep_registry(file.path(dir, "missing.csv")),
    class = "whep_registry_error"
  )

  # Malformed custom CSVs abort with whep_registry_error.
  bad_cases <- list(
    empty = valid_df[0L, ],
    missing_col = dplyr::select(valid_df, -"version"),
    dup_alias = dplyr::bind_rows(valid_df[1L, ], valid_df[1L, ]),
    blank_alias = dplyr::mutate(valid_df[1L, ], alias = "   "),
    bad_pub_url = dplyr::mutate(
      valid_df[1L, ],
      board_url = "https://example.org/pins/_pins.yaml"
    ),
    bad_restr_url = dplyr::mutate(
      valid_df[4L, ],
      board_url = "restricted:../escape/_pins.yaml"
    ),
    bad_version = dplyr::mutate(valid_df[1L, ], version = "v1.0.0"),
    bad_access = dplyr::mutate(valid_df[1L, ], access = "internal")
  )
  purrr::iwalk(bad_cases, function(df, nm) {
    path <- .wi_write_csv(dir, paste0(nm, ".csv"), df)
    testthat::expect_error(
      whep::whep_registry(path),
      class = "whep_registry_error",
      label = nm
    )
  })
})

testthat::test_that("whep_inputs passes pointblank schema expectations", {
  testthat::skip_if_not_installed("pointblank")

  pointblank::expect_col_exists(
    whep::whep_inputs,
    c("alias", "board_url", "version", "access", "public_alternative")
  )
  pointblank::expect_col_vals_not_null(
    whep::whep_inputs,
    c("alias", "board_url", "version", "access")
  )
  pointblank::expect_col_vals_in_set(
    whep::whep_inputs,
    "access",
    c("public", "restricted")
  )
})
