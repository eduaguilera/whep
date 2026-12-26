# Offline regression tests for mechanical bugs in data-raw/*.R scripts.
#
# Every test skips cleanly when data-raw/ is absent (it is .Rbuildignore'd in
# built tarballs). No test touches the network, pins, WHEP_* directories, or
# committed data/*.rda / inst/extdata/* files.

.data_raw_path <- function(file) {
  p <- testthat::test_path("..", "..", "data-raw", file)
  testthat::skip_if_not(
    file.exists(p),
    "data-raw/ is excluded from built package"
  )
  p
}

.script_exprs <- function(path) {
  as.list(parse(file = path))
}

.is_assign_named <- function(expr, target) {
  rlang::is_call(expr, c("<-", "=")) &&
    identical(rlang::expr_text(expr[[2L]]), target)
}

.eval_named_bindings <- function(
  path,
  names,
  parent = globalenv(),
  first_only = FALSE
) {
  exprs <- .script_exprs(path)
  env <- new.env(parent = parent)
  for (nm in names) {
    matches <- Filter(function(e) .is_assign_named(e, nm), exprs)
    if (isTRUE(first_only)) {
      testthat::expect_gte(length(matches), 1L)
    } else {
      testthat::expect_length(matches, 1L)
    }
    eval(matches[[1L]], envir = env)
  }
  env
}

.is_skipped_setup_expr <- function(expr) {
  if (!is.call(expr)) {
    return(FALSE)
  }
  head_txt <- rlang::expr_text(expr[[1L]])
  head_txt %in%
    c(
      "library",
      "require",
      "devtools::load_all",
      "pkgload::load_all",
      "usethis::use_data"
    )
}

.pkg_shim_env <- function(parent = globalenv()) {
  env <- new.env(parent = parent)
  env$as.data.table <- data.table::as.data.table
  env$data.table <- data.table::data.table
  env$fread <- data.table::fread
  env$setnames <- data.table::setnames
  env$transmute <- dplyr::transmute
  env$filter <- dplyr::filter
  env$distinct <- dplyr::distinct
  env$arrange <- dplyr::arrange
  env$mutate <- dplyr::mutate
  env$select <- dplyr::select
  env$summarise <- dplyr::summarise
  env$left_join <- dplyr::left_join
  env$inner_join <- dplyr::inner_join
  env$full_join <- dplyr::full_join
  env$bind_rows <- dplyr::bind_rows
  env$write_csv <- readr::write_csv
  env$read_csv <- readr::read_csv
  env$gridded_fallow_weights <- whep::gridded_fallow_weights
  env$attribute_fallow_to_crops <- whep::attribute_fallow_to_crops
  env$build_gridded_landuse <- whep::build_gridded_landuse
  env
}

# data-raw/_gaez.R ------------------------------------------------------------

testthat::test_that("_gaez.R rejects empty, NA, and non-scalar keys", {
  p <- .data_raw_path("_gaez.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  tmp <- withr::local_tempdir()
  state <- new.env(parent = emptyenv())
  state$dl_calls <- 0L
  testthat::local_mocked_bindings(
    download.file = function(...) {
      state$dl_calls <- state$dl_calls + 1L
      stop("unexpected_network_download")
    },
    .package = "utils"
  )
  withr::local_envvar(WHEP_GAEZ_DIR = "", WHEP_DATARAW_CACHE = tmp)

  testthat::expect_error(env$gaez_layer(""), regexp = "key")
  testthat::expect_error(env$gaez_layer(NA_character_), regexp = "key")
  testthat::expect_error(env$gaez_layer(c("a.tif", "b.tif")), regexp = "key")
  testthat::expect_identical(state$dl_calls, 0L)
})

testthat::test_that("_gaez.R falls back when WHEP_DATARAW_CACHE is empty", {
  p <- .data_raw_path("_gaez.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  fake_cache <- withr::local_tempdir()
  cached_file <- file.path(fake_cache, "gaez", "layer.tif")
  dir.create(dirname(cached_file), recursive = TRUE, showWarnings = FALSE)
  writeLines("stub", cached_file)

  testthat::local_mocked_bindings(
    user_cache_dir = function(...) fake_cache,
    .package = "rappdirs"
  )
  testthat::local_mocked_bindings(
    download.file = function(...) stop("unexpected_network_download"),
    .package = "utils"
  )
  withr::local_envvar(WHEP_GAEZ_DIR = "", WHEP_DATARAW_CACHE = "")

  testthat::expect_identical(env$gaez_layer("sub/layer.tif"), cached_file)
})

testthat::test_that("_gaez.R aborts on nonexistent WHEP_GAEZ_DIR", {
  p <- .data_raw_path("_gaez.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  tmp <- withr::local_tempdir()
  missing_dir <- file.path(tmp, "no_such_gaez_dir")
  testthat::local_mocked_bindings(
    download.file = function(...) stop("unexpected_network_download"),
    .package = "utils"
  )
  withr::local_envvar(WHEP_GAEZ_DIR = missing_dir, WHEP_DATARAW_CACHE = tmp)

  testthat::expect_error(
    env$gaez_layer("sub/layer.tif"),
    regexp = "WHEP_GAEZ_DIR"
  )
})

testthat::test_that("_gaez.R aborts on failed download without poisoning cache", {
  p <- .data_raw_path("_gaez.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      writeLines("partial", destfile)
      1L
    },
    .package = "utils"
  )
  withr::local_envvar(WHEP_GAEZ_DIR = "", WHEP_DATARAW_CACHE = tmp)

  testthat::expect_error(
    suppressMessages(env$gaez_layer("sub/bad.tif")),
    regexp = "download|GAEZ"
  )
  testthat::expect_false(file.exists(file.path(tmp, "gaez", "bad.tif")))
})

# data-raw/_mirca.R -----------------------------------------------------------

testthat::test_that("_mirca.R falls back when WHEP_DATARAW_CACHE is empty", {
  p <- .data_raw_path("_mirca.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  fake_cache <- withr::local_tempdir()
  cal_dir <- file.path(fake_cache, "condensed_cropping_calendars")
  dir.create(cal_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines("rf", file.path(cal_dir, "cropping_calendar_rainfed.txt"))
  writeLines("ir", file.path(cal_dir, "cropping_calendar_irrigated.txt"))

  testthat::local_mocked_bindings(
    user_cache_dir = function(...) fake_cache,
    .package = "rappdirs"
  )
  testthat::local_mocked_bindings(
    download.file = function(...) stop("unexpected_network_download"),
    .package = "utils"
  )
  withr::local_envvar(WHEP_MIRCA_DIR = "", WHEP_DATARAW_CACHE = "")

  testthat::expect_identical(env$mirca_calendar_dir(), cal_dir)
})

testthat::test_that("_mirca.R aborts on nonexistent WHEP_MIRCA_DIR", {
  p <- .data_raw_path("_mirca.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  missing_dir <- file.path(withr::local_tempdir(), "missing_mirca")
  withr::local_envvar(WHEP_MIRCA_DIR = missing_dir)

  testthat::expect_error(
    env$mirca_calendar_dir(),
    regexp = "WHEP_MIRCA_DIR"
  )
})

testthat::test_that("_mirca.R closes gzfile connections and checks download", {
  testthat::skip_if_not_installed("zip")
  p <- .data_raw_path("_mirca.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  src_root <- withr::local_tempdir()
  src_cal <- file.path(src_root, "condensed_cropping_calendars")
  dir.create(src_cal, recursive = TRUE)
  for (kind in c("rainfed", "irrigated")) {
    gz_path <- file.path(src_cal, paste0("cropping_calendar_", kind, ".txt.gz"))
    con <- gzfile(gz_path, open = "wt")
    writeLines(c("h1", "h2", "h3", "h4", "1 1 1 10 3 7"), con)
    close(con)
  }
  fixture_zip <- file.path(withr::local_tempdir(), "mirca.zip")
  zip::zipr(fixture_zip, files = src_cal)

  cache_ok <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      file.copy(fixture_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  withr::local_envvar(WHEP_MIRCA_DIR = "", WHEP_DATARAW_CACHE = cache_ok)

  conns_before <- nrow(showConnections(all = FALSE))
  out_dir <- suppressMessages(env$mirca_calendar_dir())
  conns_after <- nrow(showConnections(all = FALSE))

  testthat::expect_identical(conns_after, conns_before)
  testthat::expect_true(file.exists(
    file.path(out_dir, "cropping_calendar_rainfed.txt")
  ))
  testthat::expect_true(file.exists(
    file.path(out_dir, "cropping_calendar_irrigated.txt")
  ))

  cache_fail <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, ...) 1L,
    .package = "utils"
  )
  withr::local_envvar(WHEP_MIRCA_DIR = "", WHEP_DATARAW_CACHE = cache_fail)
  testthat::expect_error(
    suppressMessages(suppressWarnings(env$mirca_calendar_dir())),
    regexp = "download|MIRCA"
  )
})

# data-raw/_labels.R ----------------------------------------------------------

testthat::test_that("_labels.R repairs mojibake in Latin-1-encoded strings", {
  p <- .data_raw_path("_labels.R")
  env <- new.env(parent = globalenv())
  source(p, local = env)

  utf8_str <- "C\u00c3\u00b4te d'Ivoire"
  lat1_str <- iconv(utf8_str, "UTF-8", "latin1")
  expected <- "C\u00f4te d'Ivoire"

  testthat::expect_identical(env$repair_mojibake(utf8_str), expected)
  testthat::expect_identical(env$repair_mojibake(lat1_str), expected)
  testthat::expect_identical(env$repair_mojibake("A\u00c3Z"), "A\u00c3Z")
  testthat::expect_identical(env$repair_mojibake(NA_character_), NA_character_)
})

# data-raw/balance_coefficients.R ---------------------------------------------

testthat::test_that("balance_coefficients.R rejects NA iso3 and NA year", {
  p <- .data_raw_path("balance_coefficients.R")
  env <- .eval_named_bindings(
    p,
    c(".iso3_to_area_code", ".iso3_year_to_polity_code")
  )
  env$polity_area_crosswalk <- whep::polity_area_crosswalk

  testthat::expect_error(
    env$.iso3_to_area_code(NA_character_),
    class = "rlang_error"
  )
  testthat::expect_error(
    env$.iso3_to_area_code(c("ESP", NA_character_)),
    class = "rlang_error"
  )
  testthat::expect_identical(env$.iso3_to_area_code("ESP"), 203L)

  testthat::expect_error(
    env$.iso3_year_to_polity_code("ESP", NA_integer_),
    class = "rlang_error"
  )
  testthat::expect_identical(
    env$.iso3_year_to_polity_code("ESP", 2000L),
    "ESP-1800-2025"
  )
})

# data-raw/harmonization_tables.R ---------------------------------------------

testthat::test_that("harmonization_tables.R guards reject missing columns", {
  p <- .data_raw_path("harmonization_tables.R")
  env <- .eval_named_bindings(
    p,
    c(
      ".assert_unique_key",
      ".mapping_kinds",
      ".assert_known_targets",
      ".assert_target_presence",
      ".assert_mapping_rows",
      ".assert_constraint_sets"
    )
  )

  testthat::expect_error(
    env$.assert_unique_key(tibble::tibble(a = 1:2), "missing_key", "tbl"),
    regexp = "missing_key"
  )
  testthat::expect_error(
    env$.assert_known_targets(
      tibble::tibble(a = "15"),
      "missing_col",
      "15",
      "tbl"
    ),
    regexp = "missing_col"
  )
  testthat::expect_error(
    env$.assert_target_presence(
      tibble::tibble(class_key = "A", mapping_kind = "exact"),
      "missing_col",
      "tbl"
    ),
    regexp = "missing_col"
  )
})

testthat::test_that("harmonization_tables.R pluralizes multi-row errors", {
  p <- .data_raw_path("harmonization_tables.R")
  env <- .eval_named_bindings(
    p,
    c(
      ".mapping_kinds",
      ".assert_known_targets",
      ".assert_target_presence",
      ".assert_mapping_rows",
      ".assert_constraint_sets"
    )
  )

  err_known <- testthat::expect_error(
    env$.assert_known_targets(
      tibble::tibble(k = c("999", "888")),
      "k",
      "15",
      "tbl"
    )
  )
  testthat::expect_match(conditionMessage(err_known), "values")

  err_unexp <- testthat::expect_error(
    env$.assert_mapping_rows(
      tibble::tibble(
        class_key = c("A", "B"),
        item_prod_code = c("15", "27"),
        mapping_kind = c("sum_member", "sum_member"),
        mapping_reason = c(NA_character_, NA_character_)
      ),
      "item_prod_code",
      "tbl"
    )
  )
  testthat::expect_match(conditionMessage(err_unexp), "mappings")

  err_miss <- testthat::expect_error(
    env$.assert_target_presence(
      tibble::tibble(
        class_key = c("A", "B"),
        item_prod_code = c(NA_character_, NA_character_),
        mapping_kind = c("exact", "exact")
      ),
      "item_prod_code",
      "tbl"
    )
  )
  testthat::expect_match(conditionMessage(err_miss), "rows")

  err_stray <- testthat::expect_error(
    env$.assert_target_presence(
      tibble::tibble(
        class_key = c("A", "B"),
        item_prod_code = c("15", "27"),
        mapping_kind = c("dropped", "dropped")
      ),
      "item_prod_code",
      "tbl"
    )
  )
  testthat::expect_match(conditionMessage(err_stray), "rows")

  err_con <- testthat::expect_error(
    env$.assert_constraint_sets(
      tibble::tibble(
        class_key = "A",
        mapping_kind = "aggregate",
        constrains = "foo+bar"
      ),
      "cattle",
      "tbl"
    )
  )
  testthat::expect_match(conditionMessage(err_con), "members")
})

# data-raw/table_mappings.R ---------------------------------------------------

testthat::test_that("table_mappings.R rejects bad corrections header quietly", {
  p <- .data_raw_path("table_mappings.R")
  env <- .eval_named_bindings(
    p,
    c(
      "excel_na",
      "label_item_correction_types",
      "label_item_scope_columns",
      "read_label_item_corrections"
    )
  )

  bad_csv <- withr::local_tempfile(fileext = ".csv")
  bad_cols <- setdiff(names(env$label_item_correction_types$cols), "indicator")
  writeLines(paste(bad_cols, collapse = ","), bad_csv)

  testthat::expect_no_warning(
    testthat::expect_error(
      env$read_label_item_corrections(bad_csv),
      regexp = "unexpected header"
    )
  )
})

testthat::test_that("table_mappings.R guards missing WHEP_POLITIES_GPKG", {
  testthat::skip_if_not_installed("sf")
  p <- .data_raw_path("table_mappings.R")
  exprs <- .script_exprs(p)
  read_idx <- which(vapply(
    exprs,
    function(e) .is_assign_named(e, "polities"),
    logical(1L)
  ))[[1L]]

  testthat::local_mocked_bindings(
    st_read = function(...) stop("raw_sf_st_read_reached"),
    .package = "sf"
  )

  tmp <- withr::local_tempdir()
  for (bad_path in c(file.path(tmp, "missing.gpkg"), tmp)) {
    withr::local_envvar(WHEP_POLITIES_GPKG = bad_path)
    env <- new.env(parent = globalenv())
    testthat::expect_error(
      for (e in exprs[seq_len(read_idx)]) {
        eval(e, envir = env)
      },
      regexp = "WHEP_POLITIES_GPKG"
    )
  }
})

testthat::test_that("table_mappings.R sources _labels.R from any working dir", {
  testthat::skip_if_not_installed("here")
  p <- .data_raw_path("table_mappings.R")
  exprs <- .script_exprs(p)
  src_exprs <- Filter(
    function(e) {
      rlang::is_call(e, "source") && grepl("_labels\\.R", rlang::expr_text(e))
    },
    exprs
  )
  testthat::expect_length(src_exprs, 1L)

  env <- new.env(parent = globalenv())
  withr::with_dir(withr::local_tempdir(), {
    eval(src_exprs[[1L]], envir = env)
  })
  testthat::expect_true(is.function(env$repair_table_labels))
})

# data-raw/mirca_season.R -----------------------------------------------------

testthat::test_that("mirca_season.R read_ccc handles empty and 3-col files", {
  p <- .data_raw_path("mirca_season.R")
  env <- .eval_named_bindings(p, "read_ccc", parent = .pkg_shim_env())
  tmp <- withr::local_tempdir()

  testthat::expect_error(
    env$read_ccc(file.path(tmp, "missing.txt")),
    class = "rlang_error"
  )

  hdr_only <- file.path(tmp, "hdr_only.txt")
  writeLines(c("h1", "h2", "h3", "h4"), hdr_only)
  res_hdr <- env$read_ccc(hdr_only)
  testthat::expect_identical(nrow(res_hdr), 0L)
  testthat::expect_named(res_hdr, c("mirca_class", "area", "start", "end"))

  three_col <- file.path(tmp, "three_col.txt")
  writeLines(c("h1", "h2", "h3", "h4", "1 2 0"), three_col)
  res_3 <- env$read_ccc(three_col)
  testthat::expect_identical(nrow(res_3), 0L)
  testthat::expect_named(res_3, c("mirca_class", "area", "start", "end"))

  valid <- file.path(tmp, "valid.txt")
  writeLines(c("h1", "h2", "h3", "h4", "10 3 2 100.5 3 8 50 9 11"), valid)
  res_ok <- env$read_ccc(valid)
  testthat::expect_identical(nrow(res_ok), 2L)
  testthat::expect_equal(res_ok$area, c(100.5, 50))
  testthat::expect_identical(res_ok$start, c(3L, 9L))
  testthat::expect_identical(res_ok$end, c(8L, 11L))
})

testthat::test_that("mirca_season.R falls back when env vars are empty", {
  testthat::skip_if_not_installed("here")
  p <- normalizePath(.data_raw_path("mirca_season.R"), mustWork = TRUE)
  withr::local_envvar(WHEP_MIRCA_NAMES = "", WHEP_MIRCA_BRIDGE = "")

  env <- withr::with_dir(withr::local_tempdir(), {
    .eval_named_bindings(p, c("names_file", "bridge_file"))
  })
  testthat::expect_true(nzchar(env$names_file) && file.exists(env$names_file))
  testthat::expect_true(nzchar(env$bridge_file) && file.exists(env$bridge_file))
})

# data-raw/livestock_coefficients.R -------------------------------------------

testthat::test_that("livestock_coefficients.R parse_dressing handles edge rows", {
  p <- .data_raw_path("livestock_coefficients.R")
  env <- .eval_named_bindings(
    p,
    c(
      "parse_dressing_percentages",
      ".parse_species_header",
      ".parse_dressing_value",
      ".parse_dressing_subrow"
    )
  )

  raw_tail <- as.data.frame(
    matrix(NA_character_, nrow = 26L, ncol = 11L),
    stringsAsFactors = FALSE
  )
  raw_tail[1L, 1L] <- "TABLE S.9.1"
  raw_tail[2L, 2:11] <- c(
    NA,
    "RUS",
    "WE",
    "EE",
    "NENA",
    "ESEA",
    "OCE",
    "SA",
    "LAC",
    "SSA"
  )
  raw_tail[3L, 1L] <- "Sheep"
  raw_tail[3L, 2:11] <- rep("45", 10L)
  raw_tail[26L, 1L] <- "COUNTRY"

  res_tail <- env$parse_dressing_percentages(raw_tail)
  testthat::expect_identical(sum(!is.na(res_tail$country)), 0L)

  raw_short <- raw_tail[1:3, , drop = FALSE]
  res_short <- env$parse_dressing_percentages(raw_short)
  testthat::expect_identical(nrow(res_short), 10L)
  testthat::expect_true(all(res_short$dressing_percent == 45))
})

testthat::test_that("livestock_coefficients.R parses missing tokens quietly", {
  p <- .data_raw_path("livestock_coefficients.R")
  env <- .eval_named_bindings(
    p,
    c(
      "clean_names",
      "parse_feed_digestibility",
      "parse_mechanization_levels"
    )
  )
  extra <- Filter(
    function(e) .is_assign_named(e, ".as_gleam_dbl"),
    .script_exprs(p)
  )
  if (length(extra) == 1L) {
    eval(extra[[1L]], envir = env)
  }

  raw_dig <- tibble::tibble(
    X1 = c("Title", "Num", "14"),
    X2 = c(NA, "Material", "LEAVES"),
    X3 = c(NA, "GE", "-"),
    X4 = c(NA, "N", "22"),
    X5 = c(NA, "Dig", "-")
  )
  res_dig <- testthat::expect_no_warning(env$parse_feed_digestibility(raw_dig))
  testthat::expect_true(is.na(res_dig$gross_energy_mj_kg))
  testthat::expect_identical(res_dig$n_content_g_kg, 22)

  raw_mech <- tibble::tibble(
    X1 = c("Title", "Country", "Spain"),
    X2 = c(NA, "Continent", "Europe"),
    X3 = c(NA, "Region", "Western Europe"),
    X4 = c(NA, "LEAVES", "NA ")
  )
  res_mech <- testthat::expect_no_warning(
    env$parse_mechanization_levels(raw_mech, raw_mech)
  )
  testthat::expect_true(all(is.na(res_mech$mechanization_level)))
})

testthat::test_that("livestock_coefficients.R aborts on missing inputs", {
  p <- .data_raw_path("livestock_coefficients.R")
  env <- .eval_named_bindings(
    p,
    c(
      ".gleam_skip_title",
      "extract_gleam_tables",
      "parse_energy_use_ef",
      "main"
    )
  )
  tmp <- withr::local_tempdir()

  testthat::expect_error(
    suppressMessages(env$extract_gleam_tables(file.path(tmp, "missing.xlsx"))),
    regexp = "not found|exist"
  )
  testthat::expect_error(
    env$parse_energy_use_ef(list()),
    regexp = "tab_s71"
  )

  env$save <- function(...) stop("unexpected_save")
  withr::with_dir(tmp, {
    if (requireNamespace("here", quietly = TRUE)) {
      testthat::local_mocked_bindings(
        here = function(...) file.path(tmp, ...),
        .package = "here"
      )
    }
    testthat::expect_error(
      suppressMessages(env$main()),
      regexp = "GLEAM_3\\.0_Supplement_S1\\.xlsx"
    )
  })
})

# data-raw/europe_fao_spain_trade_extract.R -----------------------------------

testthat::test_that("europe_fao_spain_trade_extract.R guards dir and columns", {
  p <- .data_raw_path("europe_fao_spain_trade_extract.R")
  exprs <- .script_exprs(p)
  guard_idx <- which(vapply(
    exprs,
    function(e) .is_assign_named(e, "read_sheet"),
    logical(1L)
  ))[[1L]] -
    1L

  tmp <- withr::local_tempdir()
  withr::local_envvar(WHEP_EUROPE_FAO_XLSX = tmp)
  env_guard <- new.env(parent = globalenv())
  testthat::expect_error(
    for (e in exprs[seq_len(guard_idx)]) {
      if (!.is_skipped_setup_expr(e)) {
        eval(e, envir = env_guard)
      }
    },
    regexp = "WHEP_EUROPE_FAO_XLSX"
  )

  testthat::skip_if_not_installed("readxl")
  testthat::skip_if_not_installed("openxlsx")
  bad_xlsx <- file.path(tmp, "no_years.xlsx")
  write_xlsx <- getExportedValue("openxlsx", "write.xlsx")
  write_xlsx(
    list(Export = data.frame(Area = "Spain", Item = "Wheat", Notes = "x")),
    file = bad_xlsx
  )
  env_fn <- .eval_named_bindings(p, "read_sheet")
  env_fn$source_path <- bad_xlsx
  testthat::expect_error(
    env_fn$read_sheet("Export"),
    regexp = "year column|YYYY"
  )
})

# data-raw/build_human_kgn_cap.R ----------------------------------------------

testthat::test_that("build_human_kgn_cap.R guards missing or empty HYDE dir", {
  p <- .data_raw_path("build_human_kgn_cap.R")
  exprs <- .script_exprs(p)
  tmp <- withr::local_tempdir()
  missing_dir <- file.path(tmp, "no_hyde")

  testthat::local_mocked_bindings(
    build_cell_polity = function(...) stop("unexpected_build_cell_polity"),
    read_hyde_population = function(...) stop("unexpected_read_hyde"),
    read_wpp_population = function(...) stop("unexpected_read_wpp"),
    .package = "whep"
  )

  for (bad_dir in c(missing_dir, tmp)) {
    withr::local_envvar(WHEP_HYDE_DIR = bad_dir)
    env <- new.env(parent = globalenv())
    testthat::expect_error(
      for (e in exprs) {
        if (!.is_skipped_setup_expr(e)) {
          eval(e, envir = env)
        }
      },
      regexp = "WHEP_HYDE_DIR|HYDE"
    )
  }
})

testthat::test_that("build_human_kgn_cap.R works with polity_code WPP schema", {
  testthat::skip_if_not_installed("here")
  p <- .data_raw_path("build_human_kgn_cap.R")
  exprs <- .script_exprs(p)

  hyde_dir <- withr::local_tempdir()
  writeLines("stub", file.path(hyde_dir, "1950AD_pop.zip"))
  writeLines("stub", file.path(hyde_dir, "2000AD_pop.zip"))

  captured <- new.env(parent = emptyenv())
  captured$writes <- list()

  testthat::local_mocked_bindings(
    build_cell_polity = function(...) {
      tibble::tibble(
        lon = -3.75,
        lat = 40.25,
        area_code = 203L,
        polity_frac = 1.0,
        cell_area_ha = 250000
      )
    },
    read_hyde_population = function(hyde_dir, years, variable) {
      tibble::tibble(
        lon = -3.75,
        lat = 40.25,
        year = years,
        urban_pop = rep(1e7, length(years))
      )
    },
    read_wpp_population = function(years, by) {
      tibble::tibble(
        year = c(1950, 2000, 2000),
        polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1945-2025"),
        iso3c = c("ESP", "ESP", "FRA"),
        population = c(2.8e7, 4.1e7, 6.0e7)
      )
    },
    .package = "whep"
  )
  testthat::local_mocked_bindings(
    write_csv = function(x, file, ...) {
      captured$writes[[basename(file)]] <- x
      invisible(x)
    },
    .package = "readr"
  )
  withr::local_envvar(WHEP_HYDE_DIR = hyde_dir)

  env <- new.env(parent = globalenv())
  for (e in exprs) {
    if (!.is_skipped_setup_expr(e)) {
      eval(e, envir = env)
    }
  }

  tot <- captured$writes[["human_kgn_cap_total_reference.csv"]]
  testthat::expect_s3_class(tot, "tbl_df")
  testthat::expect_identical(tot$year, c(1950, 2000))
  testthat::expect_equal(tot$calibration_population, c(2.8e7, 4.1e7))
  ref <- dplyr::filter(whep::human_n_reference, year %in% c(1950, 2000))
  testthat::expect_equal(
    tot$human_kgn_cap,
    ref$human_n_gg * 1e6 / c(2.8e7, 4.1e7)
  )
})

# data-raw/cropgrids_fallow.R -------------------------------------------------

testthat::test_that("cropgrids_fallow.R handles empty and invalid env vars", {
  p <- .data_raw_path("cropgrids_fallow.R")
  withr::local_envvar(
    WHEP_LFILES_INPUT_DIR = "",
    WHEP_CROPGRIDS_FALLOW_YEAR = ""
  )
  env <- .eval_named_bindings(
    p,
    c("input_dir", "ref_year"),
    first_only = TRUE
  )
  testthat::expect_true(nzchar(env$input_dir))
  testthat::expect_identical(env$ref_year, 2020L)

  withr::local_envvar(WHEP_CROPGRIDS_FALLOW_YEAR = "not_a_year")
  testthat::expect_error(
    .eval_named_bindings(p, "ref_year", first_only = TRUE),
    regexp = "WHEP_CROPGRIDS_FALLOW_YEAR|year"
  )
})

testthat::test_that("cropgrids_fallow.R runs offline with polity_code pipeline", {
  testthat::skip_if_not_installed("here")
  p <- .data_raw_path("cropgrids_fallow.R")
  exprs <- .script_exprs(p)
  captured <- new.env(parent = emptyenv())
  captured$out <- NULL

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "cropgrids-land")) {
        return(tibble::tibble(
          area_code = 203L,
          item_cbs_code = 2511L,
          physical_ha = 1000,
          harvested_ha = 1200
        ))
      }
      if (identical(alias, "grid-aez")) {
        return(tibble::tibble(
          lon = -3.75,
          lat = 40.25,
          lgp = 150,
          thermal = 7L
        ))
      }
      if (identical(alias, "faostat-landuse")) {
        return(tibble::tibble(
          `Area Code` = c(203L, 5000L),
          `Item Code` = c(6640L, 6640L),
          Element = c("Area", "Area"),
          Year = c(2020L, 2020L),
          Value = c(0.5, 999.0)
        ))
      }
      stop("unexpected_alias: ", alias)
    },
    .load_landuse_inputs = function(input_dir, config) {
      list(
        country_areas = tibble::tibble(year = 2020L),
        crop_patterns = tibble::tibble(),
        gridded_cropland = tibble::tibble(),
        country_grid = tibble::tibble(),
        multicropping = tibble::tibble()
      )
    },
    build_gridded_landuse = function(...) {
      tibble::tibble(
        lon = -3.75,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_prod_code = 15L,
        rainfed_ha = 500
      )
    },
    .package = "whep"
  )
  testthat::local_mocked_bindings(
    write_csv = function(x, file, ...) {
      captured$out <- x
      invisible(x)
    },
    .package = "readr"
  )

  withr::local_envvar(
    WHEP_LFILES_INPUT_DIR = withr::local_tempdir(),
    WHEP_CROPGRIDS_FALLOW_YEAR = "2020"
  )
  env <- .pkg_shim_env()
  env$write_csv <- readr::write_csv
  env$build_gridded_landuse <- whep::build_gridded_landuse
  testthat::expect_no_warning(
    suppressMessages(
      for (e in exprs) {
        if (!.is_skipped_setup_expr(e)) {
          eval(e, envir = env)
        }
      }
    )
  )

  out <- captured$out
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_identical(out$polity_code, "ESP-1800-2025")
  testthat::expect_identical(out$item_cbs_code, 2511L)
  testthat::expect_equal(out$physical_ha, 1500)
  testthat::expect_equal(out$harvested_ha, 1200)
})

# data-raw/grid_aez.R ---------------------------------------------------------

testthat::test_that("grid_aez.R falls back on empty dir and guards parquet", {
  p <- .data_raw_path("grid_aez.R")
  withr::local_envvar(WHEP_LFILES_INPUT_DIR = "")
  env <- .eval_named_bindings(p, "input_dir")
  testthat::expect_true(nzchar(env$input_dir))

  exprs <- .script_exprs(p)
  start_idx <- which(vapply(
    exprs,
    function(e) .is_assign_named(e, "input_dir"),
    logical(1L)
  ))[[1L]]
  cells_idx <- which(vapply(
    exprs,
    function(e) .is_assign_named(e, "cells"),
    logical(1L)
  ))[[1L]]

  withr::local_envvar(WHEP_LFILES_INPUT_DIR = withr::local_tempdir())
  env2 <- .pkg_shim_env()
  testthat::expect_error(
    for (e in exprs[seq.int(start_idx, cells_idx)]) {
      eval(e, envir = env2)
    },
    regexp = "WHEP_LFILES_INPUT_DIR"
  )
})

# data-raw/coello_synthetic_n.R & data-raw/cropgrids_land.R -------------------

testthat::test_that("prod-to-cbs crosswalks coerce cleanly without warnings", {
  p_coello <- .data_raw_path("coello_synthetic_n.R")
  p_cg <- .data_raw_path("cropgrids_land.R")

  env_c <- testthat::expect_no_warning(
    .eval_named_bindings(p_coello, "prod_to_cbs")
  )
  testthat::expect_identical(nrow(env_c$prod_to_cbs), 269L)
  testthat::expect_false(anyNA(env_c$prod_to_cbs$item_prod_code))

  env_cg <- testthat::expect_no_warning(
    .eval_named_bindings(p_cg, "code2cbs", parent = .pkg_shim_env())
  )
  testthat::expect_identical(nrow(env_cg$code2cbs), 269L)
  testthat::expect_false(anyNA(env_cg$code2cbs$fao_code))
})

# data-raw/historical_land_areas.R --------------------------------------------

testthat::test_that("historical_land_areas.R handles blank CLI output path", {
  testthat::skip_if_not_installed("here")
  p <- .data_raw_path("historical_land_areas.R")
  env <- new.env(parent = globalenv())
  env$commandArgs <- function(...) ""
  exprs <- .script_exprs(p)
  for (nm in c("args", "out_path")) {
    matches <- Filter(function(e) .is_assign_named(e, nm), exprs)
    testthat::expect_length(matches, 1L)
    eval(matches[[1L]], envir = env)
  }
  testthat::expect_true(nzchar(env$out_path))
})
