testthat::test_that("polity_regions has exact 1:1 key with polities and clean values", {
  pr <- whep::polity_regions
  pol <- whep::polities

  testthat::expect_true(tibble::is_tibble(pr))
  testthat::expect_identical(pr$polity_code, .subset2(pol, "polity_code"))
  testthat::expect_identical(pr$polity_name, .subset2(pol, "polity_name"))
  testthat::expect_false(anyNA(pr$polity_code))
  testthat::expect_identical(anyDuplicated(pr$polity_code), 0L)

  expected_cols <- c(
    "polity_code",
    "polity_name",
    "iso3c",
    "continent",
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "adb_region",
    "eu27",
    "food_loss_region",
    "gleam_region",
    "emep_core"
  )
  testthat::expect_identical(names(pr), expected_cols)
  testthat::expect_type(pr$eu27, "logical")
  testthat::expect_type(pr$emep_core, "logical")
  testthat::expect_false(anyNA(pr$emep_core))

  sentinels <- c("", "NA", "N/A", "#N/A", "#DIV/0!", "#REF!")
  char_cols <- names(pr)[vapply(pr, is.character, logical(1))]
  for (col in char_cols) {
    vals <- pr[[col]]
    testthat::expect_false(
      any(vals %in% sentinels, na.rm = TRUE),
      info = paste("sentinel string in polity_regions$", col, sep = "")
    )
    testthat::expect_false(
      any(grepl("\u00c3", vals, fixed = TRUE), na.rm = TRUE),
      info = paste("mojibake in polity_regions$", col, sep = "")
    )
  }
})

testthat::test_that("polity_regions matches regions_full on all non-ROW polities", {
  pr <- whep::polity_regions
  rf <- whep::regions_full |>
    dplyr::filter(
      !is.na(.data$reporting_polity_code),
      .data$reporting_polity_code != "ROW-1850-2025"
    )

  joined <- dplyr::left_join(
    rf,
    pr,
    by = c("reporting_polity_code" = "polity_code"),
    suffix = c("_rf", "_pr")
  )
  testthat::expect_gt(nrow(joined), 200L)
  testthat::expect_identical(joined$region_pr, joined$region_rf)
  testthat::expect_identical(
    joined$region_krausmann_pr,
    joined$region_krausmann_rf
  )
  testthat::expect_identical(joined$region_hanpp, joined$region_HANPP)
  testthat::expect_identical(joined$region_un_sub, joined$region_UN_sub)
  testthat::expect_identical(joined$adb_region, joined$ADB_Region)
  testthat::expect_identical(joined$eu27, joined$EU27)

  # Canonical ROW-1850-2025 takes code == 999L row.
  row_rf <- whep::regions_full |> dplyr::filter(.data$code == 999L)
  row_pr <- pr |> dplyr::filter(.data$polity_code == "ROW-1850-2025")
  testthat::expect_identical(nrow(row_pr), 1L)
  testthat::expect_identical(row_pr$region_un_sub, row_rf$region_UN_sub)
  testthat::expect_identical(row_pr$region_krausmann, row_rf$region_krausmann)
  testthat::expect_identical(row_pr$region_hanpp, row_rf$region_HANPP)
  testthat::expect_identical(row_pr$eu27, row_rf$EU27)

  # Historical federations carry regional labels directly on polity_code.
  feds <- pr |>
    dplyr::filter(
      .data$polity_code %in%
        c(
          "BLX-1850-1999",
          "F51-1947-1993",
          "F206-2011-2025",
          "F228-1945-1991",
          "F237-1954-1975",
          "F248-1947-1991",
          "F249-1918-1990",
          "SCG-1992-2006"
        )
    )
  testthat::expect_identical(nrow(feds), 8L)
  testthat::expect_false(anyNA(feds$region))
  testthat::expect_false(anyNA(feds$region_krausmann))
  testthat::expect_false(anyNA(feds$region_hanpp))
})

testthat::test_that("polity_regions matches food_loss_regions, GLEAM, and EMEP", {
  pr <- whep::polity_regions

  flr_path <- system.file(
    "extdata",
    "coefs",
    "food_loss_regions.csv",
    package = "whep"
  )
  flr <- readr::read_csv(flr_path, show_col_types = FALSE) |>
    dplyr::filter(!is.na(.data$iso3c))
  flr_joined <- pr |>
    dplyr::inner_join(
      flr |> dplyr::select("iso3c", expected_flr = "region"),
      by = "iso3c"
    )
  testthat::expect_gt(nrow(flr_joined), 150L)
  testthat::expect_identical(
    flr_joined$food_loss_region,
    flr_joined$expected_flr
  )

  ggh <- whep::gleam_geographic_hierarchy |>
    dplyr::select(
      polity_code = "reporting_polity_code",
      expected_gleam = "gleam_region"
    )
  gleam_joined <- dplyr::left_join(ggh, pr, by = "polity_code")
  testthat::expect_identical(
    gleam_joined$gleam_region,
    gleam_joined$expected_gleam
  )

  emep_iso <- whep:::.emep_core_iso3()
  emep_polities <- pr |> dplyr::filter(.data$iso3c %in% emep_iso)
  testthat::expect_gt(nrow(emep_polities), 39L)
  testthat::expect_true(all(emep_polities$emep_core))
  testthat::expect_false(
    pr$emep_core[pr$polity_code == "BRA-1909-2025"]
  )
})

testthat::test_that("iso3_successor_map has valid schema and live polity targets", {
  sm <- whep::iso3_successor_map

  testthat::expect_true(tibble::is_tibble(sm))
  testthat::expect_gt(nrow(sm), 5000L)
  testthat::expect_identical(
    names(sm),
    c(
      "modern_iso3",
      "year",
      "polity_code",
      "polity_iso3",
      "polity_name",
      "hop_depth"
    )
  )
  testthat::expect_type(sm$modern_iso3, "character")
  testthat::expect_type(sm$year, "integer")
  testthat::expect_type(sm$polity_code, "character")
  testthat::expect_type(sm$polity_iso3, "character")
  testthat::expect_type(sm$polity_name, "character")
  testthat::expect_type(sm$hop_depth, "integer")

  testthat::expect_false(anyNA(sm$modern_iso3))
  testthat::expect_false(anyNA(sm$year))
  testthat::expect_false(anyNA(sm$polity_code))
  testthat::expect_false(anyNA(sm$polity_name))
  testthat::expect_false(anyNA(sm$hop_depth))
  testthat::expect_true(all(sm$hop_depth >= 1L))
  testthat::expect_true(
    all(sm$polity_code %in% .subset2(whep::polities, "polity_code"))
  )
})

testthat::test_that("add_polity_name attaches names and validates inputs", {
  df <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025", "UNKNOWN-1900-2000")
  )

  out <- add_polity_name(df)
  testthat::expect_identical(nrow(out), nrow(df))
  testthat::expect_identical(names(out), c("polity_code", "polity_name"))
  testthat::expect_identical(out$polity_name[1:2], c("Spain", "France"))
  testthat::expect_true(is.na(out$polity_name[3]))

  # Custom unquoted and quoted polity_col + custom name_col.
  renamed <- dplyr::rename(df, reporting_polity_code = "polity_code")
  out_unquoted <- add_polity_name(
    renamed,
    polity_col = reporting_polity_code,
    name_col = "custom_name"
  )
  out_quoted <- add_polity_name(
    renamed,
    polity_col = "reporting_polity_code",
    name_col = "custom_name"
  )
  testthat::expect_identical(out_unquoted, out_quoted)
  testthat::expect_identical(
    names(out_unquoted),
    c("reporting_polity_code", "custom_name")
  )
  testthat::expect_identical(out_unquoted$custom_name, out$polity_name)

  # Empty input preserves schema.
  empty_out <- add_polity_name(tibble::tibble(polity_code = character()))
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_identical(names(empty_out), c("polity_code", "polity_name"))

  # Error branches.
  testthat::expect_error(
    add_polity_name(renamed),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    add_polity_name(df, name_col = ""),
    class = "rlang_error"
  )
  testthat::expect_error(
    add_polity_name("not_a_df"),
    class = "rlang_error"
  )
})

testthat::test_that("add_polity_region attaches requested columns and validates inputs", {
  df <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "BRA-1909-2025", "UNKNOWN-1900-2000")
  )

  out <- add_polity_region(df)
  testthat::expect_identical(nrow(out), nrow(df))
  testthat::expect_identical(
    names(out),
    c(
      "polity_code",
      "region",
      "region_krausmann",
      "region_hanpp",
      "region_un_sub",
      "eu27"
    )
  )
  testthat::expect_identical(out$eu27, c(TRUE, FALSE, NA))
  testthat::expect_false(is.na(out$region[1]))
  testthat::expect_false(is.na(out$region[2]))
  testthat::expect_true(is.na(out$region[3]))

  # Custom cols including food_loss_region, gleam_region, emep_core, continent.
  all_cols <- c(
    "continent",
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "adb_region",
    "eu27",
    "food_loss_region",
    "gleam_region",
    "emep_core"
  )
  out_all <- df |>
    dplyr::rename(my_polity = "polity_code") |>
    add_polity_region(cols = all_cols, polity_col = my_polity)
  testthat::expect_identical(names(out_all), c("my_polity", all_cols))
  testthat::expect_identical(
    out_all$continent,
    c("Europe", "South America", NA)
  )
  testthat::expect_identical(out_all$emep_core, c(TRUE, FALSE, NA))
  testthat::expect_identical(
    out_all$food_loss_region,
    c("europe", "latin_america", NA)
  )

  # Quoted polity_col works identically.
  out_quoted <- df |>
    dplyr::rename(my_polity = "polity_code") |>
    add_polity_region(cols = c("region", "emep_core"), polity_col = "my_polity")
  testthat::expect_identical(
    out_quoted,
    dplyr::select(out_all, "my_polity", "region", "emep_core")
  )

  # Error branches.
  testthat::expect_error(
    add_polity_region(df, cols = "not_a_region_col"),
    class = "rlang_error"
  )
  testthat::expect_error(
    add_polity_region(
      dplyr::rename(df, other_col = "polity_code")
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    add_polity_region(list(polity_code = "ESP-1800-2025")),
    class = "rlang_error"
  )
})
