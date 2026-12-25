# Every parsing test builds a small zip holding only the "TI"/"TR" member
# CSVs it needs, in SPAM2010's real column layout (verified 2026-09-24
# against a live Harvard Dataverse download -- see the header of
# R/spam_yields.R), so the tests exercise the real
# zip-find-member -> verify -> extract -> parse path without downloading or
# committing the ~485 MB real source. The network is never reached: every
# download/fetch function is exercised only through an injected fake, the
# same pattern test_wpp_population.R uses.

# Two SPAM pixels (Madrid, Toledo), two crops (whea, maiz), values chosen so
# irrigated and rainfed differ and one crop-cell pair is legitimately all
# zero (the overwhelmingly common real case).
.spam_write_member <- function(dir, letter, tech, unit, whea, maiz) {
  suffix <- if (identical(tech, "I")) "_i" else "_r"
  df <- data.frame(
    iso3 = c("ESP", "ESP"),
    prod_level = c("ES001", "ES002"),
    alloc_key = c("AK001", "AK002"),
    cell5m = c(1001L, 1002L),
    x = c(-3.5, -3.0),
    y = c(40.5, 40.0),
    rec_type = letter,
    tech_type = tech,
    unit = unit,
    name_cntr = c("Spain", "Spain"),
    name_adm1 = c("Madrid", "Toledo"),
    name_adm2 = c("Madrid", "Toledo"),
    check.names = FALSE
  )
  df[[paste0("whea", suffix)]] <- whea
  df[[paste0("maiz", suffix)]] <- maiz
  df <- df[, c(
    "iso3",
    "prod_level",
    "alloc_key",
    "cell5m",
    "x",
    "y",
    "rec_type",
    "tech_type",
    "unit",
    paste0("whea", suffix),
    paste0("maiz", suffix),
    "name_cntr",
    "name_adm1",
    "name_adm2"
  )]
  fname <- sprintf("spam2010V2r0_global_%s_T%s.csv", letter, tech)
  path <- file.path(dir, fname)
  utils::write.csv(df, path, row.names = FALSE)
  path
}

# Builds `<base>/<vintage>/<the three verified zips>`, matching what
# `read_spam_yields(dir = base)` / `WHEP_SPAM_DIR = base` resolves to. The
# fixture zips are a few hundred bytes, not the real ~150 MB files, so their
# true bytes/MD5 never match the published manifest -- `.spam_manifest()` is
# mocked (scoped to the calling test, via `.local_envir`) to the fixture's
# own computed values, the same technique test_critical_n.R uses for
# `.critn_manifest()`.
.spam_fixture_dir <- function(vintage = "2010") {
  testthat::skip_if_not_installed("zip")
  base <- withr::local_tempdir(.local_envir = parent.frame())
  vdir <- file.path(base, vintage)
  dir.create(vdir, recursive = TRUE)

  zip_one <- function(zip_name, letter, unit, whea_i, maiz_i, whea_r, maiz_r) {
    fi <- .spam_write_member(vdir, letter, "I", unit, whea_i, maiz_i)
    fr <- .spam_write_member(vdir, letter, "R", unit, whea_r, maiz_r)
    withr::with_dir(
      vdir,
      zip::zip(zip_name, c(basename(fi), basename(fr)))
    )
    file.remove(fi, fr)
  }

  # harvested area (ha): cell 1001 whea is irrigated-only (10 ha I, 0 R);
  # cell 1002 maiz is rainfed-only (0 I, 5 ha R); cell 1002 whea is the
  # all-zero pair.
  zip_one(
    .spam_zip_name(vintage, "harvested_area"),
    "H",
    "ha",
    whea_i = c(10, 0),
    maiz_i = c(0, 0),
    whea_r = c(0, 0),
    maiz_r = c(0, 5)
  )
  zip_one(
    .spam_zip_name(vintage, "production"),
    "P",
    "mt",
    whea_i = c(40, 0),
    maiz_i = c(0, 0),
    whea_r = c(0, 0),
    maiz_r = c(20, 5)
  )
  zip_one(
    .spam_zip_name(vintage, "yield"),
    "Y",
    "kg/ha",
    whea_i = c(4000, 0),
    maiz_i = c(0, 0),
    whea_r = c(0, 0),
    maiz_r = c(4000, 3800)
  )

  manifest <- whep:::.spam_manifest()
  for (v in c("harvested_area", "production", "yield")) {
    zpath <- file.path(vdir, .spam_zip_name(vintage, v))
    manifest$bytes[manifest$vintage == vintage & manifest$var == v] <-
      file.size(zpath)
    manifest$md5[manifest$vintage == vintage & manifest$var == v] <-
      unname(tools::md5sum(zpath))
  }
  testthat::local_mocked_bindings(
    .spam_manifest = function() manifest,
    .package = "whep",
    .env = parent.frame()
  )

  base
}

.spam_zip_name <- function(vintage, var) {
  whep:::.spam_manifest_row(vintage, var)$zip_name
}

testthat::test_that("read_spam_yields parses the real column layout end to end", {
  testthat::skip_if_not_installed("pointblank")
  dir <- .spam_fixture_dir()
  out <- whep::read_spam_yields(vintage = "2010", dir = dir)

  testthat::expect_s3_class(out, "tbl_df")
  # 2 cells x 2 crops x 2 technologies.
  testthat::expect_equal(nrow(out), 8L)
  pointblank::expect_col_exists(
    out,
    c(
      "cell5m",
      "lon",
      "lat",
      "iso3",
      "name_cntr",
      "name_adm1",
      "name_adm2",
      "alloc_key",
      "spam_crop",
      "technology",
      "harvested_area_ha",
      "production_t",
      "yield_kg_ha",
      "vintage",
      "method_spam_source"
    )
  )
  testthat::expect_setequal(out$spam_crop, c("whea", "maiz"))
  testthat::expect_true(all(out$vintage == "2010"))
  testthat::expect_true(all(out$method_spam_source == "user_supplied"))

  whea_i_1001 <- dplyr::filter(
    out,
    .data$cell5m == 1001L,
    .data$spam_crop == "whea",
    .data$technology == "I"
  )
  testthat::expect_equal(whea_i_1001$harvested_area_ha, 10)
  testthat::expect_equal(whea_i_1001$production_t, 40)
  testthat::expect_equal(whea_i_1001$yield_kg_ha, 4000)
  testthat::expect_equal(whea_i_1001$lon, -3.5)
  testthat::expect_equal(whea_i_1001$lat, 40.5)
  testthat::expect_equal(whea_i_1001$iso3, "ESP")
  testthat::expect_equal(whea_i_1001$name_adm1, "Madrid")
})

testthat::test_that("the technology filter keeps I and R only, correctly split", {
  dir <- .spam_fixture_dir()
  out <- whep::read_spam_yields(vintage = "2010", dir = dir)

  testthat::expect_setequal(out$technology, c("I", "R"))
  testthat::expect_equal(sum(out$technology == "I"), 4L)
  testthat::expect_equal(sum(out$technology == "R"), 4L)

  maiz_r_1002 <- dplyr::filter(
    out,
    .data$cell5m == 1002L,
    .data$spam_crop == "maiz",
    .data$technology == "R"
  )
  testthat::expect_equal(maiz_r_1002$harvested_area_ha, 5)
  testthat::expect_equal(maiz_r_1002$production_t, 5)

  # cell 1002 x whea is the all-zero pair on both technologies.
  whea_1002 <- dplyr::filter(
    out,
    .data$cell5m == 1002L,
    .data$spam_crop == "whea"
  )
  testthat::expect_true(all(whea_1002$harvested_area_ha == 0))
  testthat::expect_true(all(whea_1002$production_t == 0))
})

testthat::test_that("a populated normalized cache is reused without opening the zip", {
  dir <- withr::local_tempdir()
  extracted <- file.path(dir, "2010", "extracted")
  dir.create(extracted, recursive = TRUE)
  path <- .spam_write_member(extracted, "H", "I", "ha", c(3, 0), c(0, 0))
  file.rename(path, file.path(extracted, "spam_2010_harvested_area_i.csv"))
  path_r <- .spam_write_member(extracted, "H", "R", "ha", c(0, 0), c(0, 7))
  file.rename(path_r, file.path(extracted, "spam_2010_harvested_area_r.csv"))

  resolved <- list(dir = file.path(dir, "2010"), origin = "user_supplied")
  boom <- function(...) testthat::fail("must not touch the network")
  out <- whep:::.spam_read_variable(
    "2010",
    "harvested_area",
    resolved,
    download = boom
  )
  # 2 cells x 2 crops (whea, maiz) x 2 technologies.
  testthat::expect_equal(nrow(out), 8L)
  maiz_r_1002 <- dplyr::filter(
    out,
    .data$cell5m == 1002L,
    .data$spam_crop == "maiz",
    .data$technology == "R"
  )
  testthat::expect_equal(maiz_r_1002$harvested_area_ha, 7)
  whea_i_1001 <- dplyr::filter(
    out,
    .data$cell5m == 1001L,
    .data$spam_crop == "whea",
    .data$technology == "I"
  )
  testthat::expect_equal(whea_i_1001$harvested_area_ha, 3)
})

testthat::test_that("an on-demand-cache MD5 mismatch aborts and discards the file", {
  dir <- withr::local_tempdir()
  manifest_row <- whep:::.spam_manifest_row("2010", "harvested_area")
  fake_fetch <- function(file_id, path) writeLines("not the real zip", path)
  testthat::expect_error(
    whep:::.spam_download_zip(dir, manifest_row, fetch = fake_fetch),
    "MD5"
  )
  testthat::expect_false(file.exists(file.path(dir, manifest_row$zip_name)))
})

testthat::test_that("a user-supplied zip with a bad MD5 aborts without deleting it", {
  dir <- withr::local_tempdir()
  manifest_row <- whep:::.spam_manifest_row("2010", "harvested_area")
  zip_path <- file.path(dir, manifest_row$zip_name)
  writeLines("not the real zip", zip_path)
  testthat::expect_error(
    whep:::.spam_verify_zip(zip_path, manifest_row, unlink_on_fail = FALSE),
    "MD5"
  )
  # It is the caller's file, not WHEP's cache download: never deleted.
  testthat::expect_true(file.exists(zip_path))
})

testthat::test_that("vintage 2020 is never fetched -- it aborts naming the guestbook", {
  withr::local_envvar(WHEP_SPAM_DIR = "")
  testthat::expect_error(
    whep::read_spam_yields(vintage = "2020"),
    "guestbook"
  )
})

testthat::test_that("2020 reads from a user-supplied dir through the same parser", {
  # The fixture's zip names match the real SPAM2020 manifest rows, but its
  # bytes/md5 do not (nothing here was downloaded: SPAM2020 is gated);
  # `.spam_fixture_dir()` mocks `.spam_manifest()` to the fixture's own
  # computed values, scoped to this test.
  dir <- .spam_fixture_dir(vintage = "2020")

  out <- whep::read_spam_yields(vintage = "2020", dir = dir)
  testthat::expect_equal(nrow(out), 8L)
  testthat::expect_true(all(out$vintage == "2020"))
  testthat::expect_true(all(out$method_spam_source == "user_supplied"))
})

testthat::test_that("a header missing an identifying column aborts, naming it", {
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(iso3 = "ESP", cell5m = 1L, x = 1, y = 1, whea_i = 1),
    path,
    row.names = FALSE
  )
  testthat::expect_error(
    whep:::.spam_check_member_columns(names(utils::read.csv(path)), path),
    "alloc_key|name_cntr|Missing column"
  )
})

testthat::test_that("a header with no crop column aborts", {
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(
      iso3 = "ESP",
      alloc_key = "A1",
      cell5m = 1L,
      x = 1,
      y = 1,
      name_cntr = "Spain",
      name_adm1 = "M",
      name_adm2 = "M"
    ),
    path,
    row.names = FALSE
  )
  testthat::expect_error(
    whep:::.spam_check_member_columns(names(utils::read.csv(path)), path),
    "crop column"
  )
})

testthat::test_that("the zip member finder aborts on zero or multiple matches", {
  dir <- withr::local_tempdir()
  testthat::skip_if_not_installed("zip")
  f1 <- file.path(dir, "spamV_global_H_TI.csv")
  writeLines("x", f1)
  zip_path <- file.path(dir, "one_match.zip")
  withr::with_dir(dir, zip::zip(basename(zip_path), basename(f1)))
  testthat::expect_equal(
    whep:::.spam_zip_find_member(zip_path, "harvested_area", "I"),
    basename(f1)
  )
  testthat::expect_error(
    whep:::.spam_zip_find_member(zip_path, "harvested_area", "R"),
    "Could not find a single"
  )

  f2 <- file.path(dir, "spamV_global_H_TI_dup.csv")
  writeLines("x", f2)
  zip_path2 <- file.path(dir, "two_match.zip")
  # Both entries end in "_TI.csv"-shaped names is not achievable with two
  # different basenames under this pattern, so instead check the abort
  # message names every entry found.
  withr::with_dir(
    dir,
    zip::zip(basename(zip_path2), c(basename(f1), basename(f2)))
  )
  testthat::expect_error(
    whep:::.spam_zip_find_member(zip_path2, "harvested_area", "R"),
    "Archive entries"
  )
})

testthat::test_that("dir resolves per-vintage, dir wins over WHEP_SPAM_DIR", {
  withr::local_envvar(WHEP_SPAM_DIR = "/env-dir")
  resolved <- whep:::.resolve_spam_dir("2010", dir = "/explicit-dir")
  testthat::expect_equal(resolved$dir, file.path("/explicit-dir", "2010"))
  testthat::expect_equal(resolved$origin, "user_supplied")

  resolved_env <- whep:::.resolve_spam_dir("2010", dir = NULL)
  testthat::expect_equal(resolved_env$dir, file.path("/env-dir", "2010"))
})

testthat::test_that("with nothing configured, 2010 resolves to the on-demand cache", {
  withr::local_envvar(WHEP_SPAM_DIR = "")
  resolved <- whep:::.resolve_spam_dir("2010", dir = NULL)
  testthat::expect_equal(resolved$origin, "cache")
  testthat::expect_match(resolved$dir, "spam.*2010$")
})

testthat::test_that("an unknown vintage is rejected", {
  testthat::expect_error(
    whep::read_spam_yields(vintage = "1999"),
    "arg_match|must be one of|1999"
  )
})

testthat::test_that("read_spam_yields(example = TRUE) returns the real schema", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_spam_yields(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_gt(nrow(out), 0L)
  pointblank::expect_col_exists(
    out,
    c(
      "cell5m",
      "lon",
      "lat",
      "iso3",
      "name_cntr",
      "name_adm1",
      "name_adm2",
      "alloc_key",
      "spam_crop",
      "technology",
      "harvested_area_ha",
      "production_t",
      "yield_kg_ha",
      "vintage",
      "method_spam_source"
    )
  )
  testthat::expect_true(all(out$technology %in% c("I", "R")))
})

testthat::test_that("the manifest carries a row per vintage x variable", {
  manifest <- whep:::.spam_manifest()
  testthat::expect_equal(nrow(manifest), 6L)
  testthat::expect_setequal(manifest$vintage, c("2010", "2020"))
  testthat::expect_setequal(
    manifest$var,
    c("harvested_area", "production", "yield")
  )
  testthat::expect_true(all(grepl("^[0-9a-f]{32}$", manifest$md5)))
  # SPAM2020 is never downloaded: no file id to fetch it with.
  testthat::expect_true(all(is.na(
    manifest$dataverse_file_id[manifest$vintage == "2020"]
  )))
  testthat::expect_true(all(
    !is.na(
      manifest$dataverse_file_id[manifest$vintage == "2010"]
    )
  ))
})

testthat::test_that("the healed-quote warning is muffled and nothing else is", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(
    c(
      "iso3,name_adm2,whea_r",
      "\"YEM\",\"Ok, with comma\",1.5",
      "\"YEM\",\"Jabal \"Iyal Yazi\",2.5"
    ),
    path
  )
  out <- testthat::expect_no_warning(whep:::.spam_fread_quiet(path))
  testthat::expect_equal(out$whea_r, c(1.5, 2.5))
  testthat::expect_equal(out$name_adm2[[1]], "Ok, with comma")
  testthat::expect_warning(
    whep:::.spam_fread_quiet(path, select = "no_such_column"),
    "no_such_column"
  )
})

# The download script keeps its own copy of the SPAM2010 manifest so it runs
# without whep installed. `^inst/scripts$` is in `.Rbuildignore`, so the
# script is absent from the built tarball and this only runs from a checkout.
testthat::test_that("download_spam.R's manifest matches the package's", {
  path <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "download",
    "download_spam.R"
  )
  testthat::skip_if_not(file.exists(path), "download_spam.R not available")
  env <- new.env()
  sys.source(path, envir = env)
  script <- env$.spam_download_manifest_2010()
  pkg <- whep:::.spam_manifest() |>
    dplyr::filter(.data$vintage == "2010")
  cols <- c("var", "zip_name", "bytes", "md5", "dataverse_file_id")
  testthat::expect_equal(
    dplyr::arrange(script[cols], .data$var),
    dplyr::arrange(tibble::as_tibble(pkg[cols]), .data$var),
    ignore_attr = TRUE
  )
})

# ---- Streaming SPAM country totals (#1825) -----------------------------------

.spam_write_custom_member <- function(path, df) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(df, path, row.names = FALSE)
  path
}

.spam_rich_member_df <- function(
  iso3,
  cell5m,
  letter,
  tech,
  unit,
  crops
) {
  n <- length(cell5m)
  df <- data.frame(
    iso3 = iso3,
    alloc_key = sprintf("AK%04d", seq_len(n)),
    cell5m = cell5m,
    x = seq(-10, length.out = n, by = 0.5),
    y = seq(40, length.out = n, by = 0.25),
    rec_type = rep(letter, n),
    tech_type = rep(tech, n),
    unit = rep(unit, n),
    name_cntr = iso3,
    name_adm1 = rep("Adm1", n),
    name_adm2 = rep("Adm2", n),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  for (nm in names(crops)) {
    df[[nm]] <- crops[[nm]]
  }
  df
}

testthat::test_that(".read_spam_country_totals matches legacy path identically on fixture", {
  dir <- .spam_fixture_dir()
  legacy <- whep:::.ryr_spam_totals(
    whep::read_spam_yields(vintage = "2010", dir = dir)
  )
  streamed <- whep:::.read_spam_country_totals(vintage = "2010", dir = dir)
  testthat::expect_identical(streamed, legacy)
})

testthat::test_that(".read_spam_country_totals matches legacy across floats, quirks and shuffled cells", {
  base <- withr::local_tempdir()
  ext <- file.path(base, "2010", "extracted")

  # Irrigated: ESP, CHN (2 cells, one whose production CSV carries the real
  # SPAM2010 iso3="ind" quirk), and IRR (present in I only).
  h_i <- .spam_rich_member_df(
    iso3 = c("ESP", "CHN", "CHN", "IRR"),
    cell5m = c(101L, 201L, 202L, 301L),
    letter = "H",
    tech = "I",
    unit = "ha",
    crops = list(
      whea_i = c(10.25, 0.0, 4.75, 2.5),
      maiz_i = c(0.0, 0.0, 0.0, 0.0),
      pota_i = c(1.1, 3.3, 5.5, 0.0)
    )
  )
  # Production I: shuffled cell5m order, cell 202 carries iso3="ind" instead
  # of "CHN", plus an extra cell 999 not in harvested_area (ignored by left
  # join) and an extra crop column `barl_i` not in harvested_area.
  p_i <- .spam_rich_member_df(
    iso3 = c("IRR", "ind", "ESP", "CHN", "EXT"),
    cell5m = c(301L, 202L, 101L, 201L, 999L),
    letter = "P",
    tech = "I",
    unit = "mt",
    crops = list(
      whea_i = c(7.5, 19.25, 41.5, 0.0, 999.0),
      maiz_i = c(0.0, 0.0, 0.0, 0.0, 50.0),
      pota_i = c(0.0, 438.3, 12.1, 33.3, NA_real_),
      barl_i = c(1.0, 2.0, 3.0, 4.0, 5.0)
    )
  )
  y_i <- .spam_rich_member_df(
    iso3 = c("ESP", "CHN", "CHN", "IRR"),
    cell5m = c(101L, 201L, 202L, 301L),
    letter = "Y",
    tech = "I",
    unit = "kg/ha",
    crops = list(
      whea_i = c(4048.8, 0.0, 4052.6, 3000.0),
      maiz_i = c(0.0, 0.0, 0.0, 0.0),
      pota_i = c(11000.0, 10090.9, 79690.9, 0.0)
    )
  )

  # Rainfed: ESP, CHN (cell 202 also carries iso3="ind" in production), and
  # RNF (present in R only).
  h_r <- .spam_rich_member_df(
    iso3 = c("ESP", "CHN", "CHN", "RNF"),
    cell5m = c(101L, 201L, 202L, 401L),
    letter = "H",
    tech = "R",
    unit = "ha",
    crops = list(
      whea_r = c(20.5, 10.0, 8.25, 15.0),
      maiz_r = c(0.0, 1.5, 2.5, 0.0),
      pota_r = c(0.0, 4.0, 6.0, 0.0)
    )
  )
  p_r <- .spam_rich_member_df(
    iso3 = c("ESP", "CHN", "ind", "RNF"),
    cell5m = c(101L, 201L, 202L, 401L),
    letter = "P",
    tech = "R",
    unit = "mt",
    crops = list(
      whea_r = c(61.5, 30.0, 24.75, 45.0),
      maiz_r = c(0.0, 4.5, 4.3, 0.0),
      pota_r = c(0.0, 40.0, 438.3, 0.0)
    )
  )
  y_r <- .spam_rich_member_df(
    iso3 = c("ESP", "CHN", "CHN", "RNF"),
    cell5m = c(101L, 201L, 202L, 401L),
    letter = "Y",
    tech = "R",
    unit = "kg/ha",
    crops = list(
      whea_r = c(3000.0, 3000.0, 3000.0, 3000.0),
      maiz_r = c(0.0, 3000.0, 1720.0, 0.0),
      pota_r = c(0.0, 10000.0, 73050.0, 0.0)
    )
  )

  .spam_write_custom_member(
    file.path(ext, "spam_2010_harvested_area_i.csv"),
    h_i
  )
  .spam_write_custom_member(
    file.path(ext, "spam_2010_harvested_area_r.csv"),
    h_r
  )
  .spam_write_custom_member(file.path(ext, "spam_2010_production_i.csv"), p_i)
  .spam_write_custom_member(file.path(ext, "spam_2010_production_r.csv"), p_r)
  .spam_write_custom_member(file.path(ext, "spam_2010_yield_i.csv"), y_i)
  .spam_write_custom_member(file.path(ext, "spam_2010_yield_r.csv"), y_r)

  legacy <- whep:::.ryr_spam_totals(
    whep::read_spam_yields(vintage = "2010", dir = base)
  )
  streamed <- whep:::.read_spam_country_totals(vintage = "2010", dir = base)

  testthat::expect_identical(streamed, legacy)
  # The quirk cell (iso3 = "ind" in production) is attributed to CHN, not "ind".
  testthat::expect_false("ind" %in% streamed$country$iso3)
  chn_pota <- dplyr::filter(
    streamed$country,
    .data$iso3 == "CHN",
    .data$spam_crop == "pota"
  )
  testthat::expect_equal(chn_pota$p_i, 33.3 + 438.3)
  testthat::expect_equal(chn_pota$p_r, 40.0 + 438.3)
  # One-regime countries zero-fill the missing regime identically.
  irr_whea <- dplyr::filter(
    streamed$country,
    .data$iso3 == "IRR",
    .data$spam_crop == "whea"
  )
  testthat::expect_identical(irr_whea$h_r, 0)
  testthat::expect_identical(irr_whea$p_r, 0)

  # Removing yield files completely still succeeds without touching network.
  unlink(c(
    file.path(ext, "spam_2010_yield_i.csv"),
    file.path(ext, "spam_2010_yield_r.csv")
  ))
  boom <- function(...) testthat::fail("must not download or touch yield")
  no_yield <- whep:::.read_spam_country_totals(
    vintage = "2010",
    dir = base,
    download = boom
  )
  testthat::expect_identical(no_yield, legacy)
})

testthat::test_that(".read_spam_country_totals aborts on NAs, missing cells/crops, empty and duplicate inputs", {
  make_extracted <- function(h_i, h_r, p_i, p_r) {
    base <- withr::local_tempdir(.local_envir = parent.frame())
    ext <- file.path(base, "2010", "extracted")
    .spam_write_custom_member(
      file.path(ext, "spam_2010_harvested_area_i.csv"),
      h_i
    )
    .spam_write_custom_member(
      file.path(ext, "spam_2010_harvested_area_r.csv"),
      h_r
    )
    .spam_write_custom_member(file.path(ext, "spam_2010_production_i.csv"), p_i)
    .spam_write_custom_member(file.path(ext, "spam_2010_production_r.csv"), p_r)
    base
  }

  ok_i <- .spam_rich_member_df(
    c("ESP", "FRA"),
    c(1L, 2L),
    "H",
    "I",
    "ha",
    list(whea_i = c(10, 5), maiz_i = c(0, 2))
  )
  ok_r <- .spam_rich_member_df(
    c("ESP", "FRA"),
    c(1L, 2L),
    "H",
    "R",
    "ha",
    list(whea_r = c(20, 10), maiz_r = c(1, 3))
  )
  ok_pi <- .spam_rich_member_df(
    c("ESP", "FRA"),
    c(1L, 2L),
    "P",
    "I",
    "mt",
    list(whea_i = c(40, 20), maiz_i = c(0, 8))
  )
  ok_pr <- .spam_rich_member_df(
    c("ESP", "FRA"),
    c(1L, 2L),
    "P",
    "R",
    "mt",
    list(whea_r = c(60, 30), maiz_r = c(3, 9))
  )

  # NA in harvested area.
  na_hi <- ok_i
  na_hi$whea_i[1] <- NA_real_
  testthat::expect_error(
    whep:::.read_spam_country_totals(
      "2010",
      dir = make_extracted(na_hi, ok_r, ok_pi, ok_pr)
    ),
    class = "whep_regime_yield_spam"
  )

  # NA in production.
  na_pi <- ok_pi
  na_pi$maiz_i[2] <- NA_real_
  testthat::expect_error(
    whep:::.read_spam_country_totals(
      "2010",
      dir = make_extracted(ok_i, ok_r, na_pi, ok_pr)
    ),
    class = "whep_regime_yield_spam"
  )

  # Missing cell5m in production.
  testthat::expect_error(
    whep:::.read_spam_country_totals(
      "2010",
      dir = make_extracted(ok_i, ok_r, ok_pi[1, ], ok_pr)
    ),
    class = "whep_regime_yield_spam"
  )

  # Missing crop column in production.
  drop_crop <- ok_pi[, setdiff(names(ok_pi), "maiz_i")]
  testthat::expect_error(
    whep:::.read_spam_country_totals(
      "2010",
      dir = make_extracted(ok_i, ok_r, drop_crop, ok_pr)
    ),
    class = "whep_regime_yield_spam"
  )

  # Empty (0-row) CSVs.
  testthat::expect_error(
    whep:::.read_spam_country_totals(
      "2010",
      dir = make_extracted(ok_i[0, ], ok_r[0, ], ok_pi[0, ], ok_pr[0, ])
    ),
    class = "whep_regime_yield_spam"
  )

  # Duplicated cell5m in harvested_area.
  dup_hi <- ok_i
  dup_hi$cell5m <- c(1L, 1L)
  testthat::expect_error(
    whep:::.read_spam_country_totals(
      "2010",
      dir = make_extracted(dup_hi, ok_r, ok_pi, ok_pr)
    ),
    "duplicated"
  )

  # SPAM2020 without dir still aborts naming the guestbook.
  withr::local_envvar(WHEP_SPAM_DIR = "")
  testthat::expect_error(
    whep:::.read_spam_country_totals(vintage = "2020"),
    "guestbook"
  )
})

testthat::test_that("read_spam_yields matches .spam_combine_variables on shuffled cells and carries no selfref", {
  base <- withr::local_tempdir()
  ext <- file.path(base, "2010", "extracted")
  dir.create(ext, recursive = TRUE)
  mk_tbl <- function(cells, v1, v2, suf) {
    out <- tibble::tibble(
      iso3 = rep("ESP", length(cells)),
      alloc_key = sprintf("%08d", cells),
      cell5m = cells,
      x = -3.75 + cells * 0.5,
      y = rep(40.25, length(cells)),
      name_cntr = rep("Spain", length(cells)),
      name_adm1 = rep("Madrid", length(cells)),
      name_adm2 = rep("Center", length(cells))
    )
    out[[paste0("whea", suf)]] <- v1
    out[[paste0("maiz", suf)]] <- v2
    out
  }
  utils::write.csv(
    mk_tbl(c(10L, 20L, 30L), c(1, 2, 3), c(4, 5, 6), "_i"),
    file.path(ext, "spam_2010_harvested_area_i.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    mk_tbl(c(10L, 20L, 30L), c(7, 8, 9), c(10, 11, 12), "_r"),
    file.path(ext, "spam_2010_harvested_area_r.csv"),
    row.names = FALSE
  )
  # Shuffled cell order and missing cell 30 in production.
  utils::write.csv(
    mk_tbl(c(20L, 10L), c(200, 100), c(500, 400), "_i"),
    file.path(ext, "spam_2010_production_i.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    mk_tbl(c(30L, 10L, 20L), c(900, 700, 800), c(1200, 1000, 1100), "_r"),
    file.path(ext, "spam_2010_production_r.csv"),
    row.names = FALSE
  )
  # Missing crop column (maiz_i) in irrigated yield.
  yi <- mk_tbl(c(30L, 20L, 10L), c(30, 20, 10), c(0, 0, 0), "_i")
  yi$maiz_i <- NULL
  utils::write.csv(
    yi,
    file.path(ext, "spam_2010_yield_i.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    mk_tbl(c(10L, 20L, 30L), c(70, 80, 90), c(100, 110, 120), "_r"),
    file.path(ext, "spam_2010_yield_r.csv"),
    row.names = FALSE
  )

  got <- whep::read_spam_yields("2010", dir = base)
  resolved <- whep:::.resolve_spam_dir("2010", base)
  ref_tables <- list(
    harvested_area = whep:::.spam_read_variable(
      "2010",
      "harvested_area",
      resolved
    ),
    production = whep:::.spam_read_variable("2010", "production", resolved),
    yield = whep:::.spam_read_variable("2010", "yield", resolved)
  )
  ref <- whep:::.spam_combine_variables(ref_tables)

  testthat::expect_null(attr(got, ".internal.selfref"))
  testthat::expect_identical(got$cell5m, ref$cell5m)
  testthat::expect_identical(got$spam_crop, ref$spam_crop)
  testthat::expect_identical(got$technology, ref$technology)
  testthat::expect_identical(got$harvested_area_ha, ref$harvested_area_ha)
  testthat::expect_identical(got$production_t, ref$production_t)
  testthat::expect_identical(got$yield_kg_ha, ref$yield_kg_ha)

  # Restricted provenance carries through .spam_combine_variables().
  ref_tables$production <- whep::whep_carry_access(
    dplyr::mutate(ref_tables$production, data_access = "restricted")
  )
  comb_res <- whep:::.spam_combine_variables(ref_tables)
  testthat::expect_identical(whep::whep_data_access(comb_res), "restricted")
  testthat::expect_null(attr(comb_res, ".internal.selfref"))

  # Identically ordered duplicate keys still abort.
  dup <- tibble::tibble(
    cell5m = c(1L, 1L),
    technology = c("I", "I"),
    spam_crop = c("whea", "whea"),
    harvested_area_ha = c(1, 2),
    production_t = c(3, 4),
    yield_kg_ha = c(5, 6)
  )
  testthat::expect_error(
    whep:::.spam_combine_variables(list(
      harvested_area = dup,
      production = dup,
      yield = dup
    )),
    "Duplicate"
  )
})
