# Offline regression tests for vignettes/*.Rmd and tests/testthat/helper_*.R.

.vig_path <- function(filename) {
  testthat::test_path("..", "..", "vignettes", filename)
}

.extract_r_blocks <- function(path) {
  lines <- readLines(path, warn = FALSE)
  blocks <- list()
  in_block <- FALSE
  buf <- character()
  header <- ""
  start_line <- 0L
  for (i in seq_along(lines)) {
    ln <- lines[[i]]
    if (!in_block && grepl("^```\\s*(\\{r|r\\b)", ln)) {
      in_block <- TRUE
      header <- ln
      buf <- character()
      start_line <- i
    } else if (in_block && grepl("^```\\s*$", ln)) {
      blocks[[length(blocks) + 1L]] <- list(
        start_line = start_line,
        header = header,
        code = paste(buf, collapse = "\n")
      )
      in_block <- FALSE
    } else if (in_block) {
      buf <- c(buf, ln)
    }
  }
  blocks
}

.walk_ast_calls <- function(expr, out = list()) {
  if (is.pairlist(expr) || is.expression(expr)) {
    for (i in seq_along(expr)) {
      out <- .walk_ast_calls(expr[[i]], out)
    }
    return(out)
  }
  if (!is.call(expr)) {
    return(out)
  }
  fn_str <- paste(deparse(expr[[1L]]), collapse = "")
  arg_names <- names(expr)[-1L]
  if (is.null(arg_names)) {
    arg_names <- character()
  } else {
    arg_names <- arg_names[nzchar(arg_names)]
  }
  out[[length(out) + 1L]] <- list(fn = fn_str, arg_names = arg_names)
  for (i in seq_along(expr)) {
    out <- .walk_ast_calls(expr[[i]], out)
  }
  out
}

.fp_offline_fixture <- function() {
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code,
    ~item_cbs_code, ~type,    ~value,
    2010L, "ESP-1800-2025", "crop_production", 2511L,
    2511L,          "supply", 100,
    2010L, "ESP-1800-2025", "crop_production", 2511L,
    2511L,          "use",    10,
    2010L, "FRA-1962-2025", "crop_production", 2511L,
    2511L,          "supply", 80,
    2010L, "FRA-1962-2025", "crop_production", 2511L,
    2511L,          "use",    5,
    2011L, "ESP-1800-2025", "crop_production", 2511L,
    2511L,          "supply", 110,
    2011L, "ESP-1800-2025", "crop_production", 2511L,
    2511L,          "use",    10,
    2011L, "FRA-1962-2025", "crop_production", 2511L,
    2511L,          "supply", 90,
    2011L, "FRA-1962-2025", "crop_production", 2511L,
    2511L,          "use",    5
  )
  btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2010L, "ESP-1800-2025", "FRA-1962-2025",      2511L,          20,
    2011L, "ESP-1800-2025", "FRA-1962-2025",      2511L,          25
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export,
    ~stock_withdrawal, ~stock_addition, ~food, ~other_uses,
    2010L, "ESP-1800-2025", 2511L,          100,         0,       20,
    0,                 0,               70,    0,
    2010L, "FRA-1962-2025", 2511L,          80,          20,      0,
    0,                 0,               95,    0,
    2011L, "ESP-1800-2025", 2511L,          110,         0,       25,
    0,                 0,               75,    0,
    2011L, "FRA-1962-2025", 2511L,          90,          25,      0,
    0,                 0,               110,   0
  )
  io <- suppressMessages(whep::build_io_model(su, btd, cbs))
  harv <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2010L, "ESP-1800-2025", 2511L,          1000,
    2010L, "FRA-1962-2025", 2511L,          800,
    2011L, "ESP-1800-2025", 2511L,          1100,
    2011L, "FRA-1962-2025", 2511L,          900
  )
  cg <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ESP-1800-2025", 2511L,          950,          1000,
    "FRA-1962-2025", 2511L,          760,          800
  )
  crop_land <- whep::build_cropgrids_land_extension(harv, cg)
  grass_land <- whep::build_grassland_land_extension(example = TRUE)
  list(io = io, crop_land = crop_land, grass_land = grass_land)
}

testthat::test_that("all vignettes have valid YAML and valid whep calls", {
  vig_names <- c(
    "constant_territory.Rmd",
    "footprint-analysis.Rmd",
    "trade-sources-coverage.Rmd"
  )
  exports <- getNamespaceExports("whep")
  for (nm in vig_names) {
    path <- .vig_path(nm)
    testthat::skip_if_not(file.exists(path), "vignette source not available")
    txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
    testthat::expect_true(grepl("%\\\\VignetteIndexEntry\\{", txt))
    testthat::expect_true(grepl("%\\\\VignetteEngine\\{", txt))
    testthat::expect_true(grepl("%\\\\VignetteEncoding\\{UTF-8\\}", txt))
    testthat::expect_false(grepl("whep:::", txt, fixed = TRUE))

    blocks <- .extract_r_blocks(path)
    testthat::expect_gt(length(blocks), 0L)
    for (b in blocks) {
      parsed <- parse(text = b$code)
      calls <- .walk_ast_calls(parsed)
      for (cl in calls) {
        fn <- cl$fn
        pkg <- NULL
        bare <- fn
        if (grepl("^[A-Za-z0-9._]+::[A-Za-z0-9._]+$", fn)) {
          parts <- strsplit(fn, "::", fixed = TRUE)[[1L]]
          pkg <- parts[[1L]]
          bare <- parts[[2L]]
        }
        is_whep <- identical(pkg, "whep") ||
          (is.null(pkg) && bare %in% exports)
        if (is_whep) {
          testthat::expect_true(bare %in% exports)
          f <- getExportedValue("whep", bare)
          if (is.function(f)) {
            fmls <- names(formals(f))
            if (!"..." %in% fmls) {
              bad <- setdiff(cl$arg_names, fmls)
              testthat::expect_length(bad, 0L)
            }
          }
        }
      }
    }
  }
})

testthat::test_that("trade-sources-coverage vignette purls cleanly with alpha 0.8 and lowercase none", {
  testthat::skip_if_not_installed("knitr")
  testthat::skip_if_not_installed("ggplot2")
  vig <- .vig_path("trade-sources-coverage.Rmd")
  testthat::skip_if_not(file.exists(vig), "vignette source not available")

  tmp <- withr::local_tempfile(fileext = ".R")
  msgs <- utils::capture.output(
    invisible(knitr::purl(vig, output = tmp, quiet = TRUE)),
    type = "message"
  )
  err_msgs <- msgs[grepl("Error", msgs, fixed = TRUE)]
  testthat::expect_length(err_msgs, 0L)

  purled_txt <- paste(readLines(tmp, warn = FALSE), collapse = "\n")
  plot_hits <- gregexpr("ggplot2::ggplot\\(", purled_txt)[[1L]]
  n_plots <- if (length(plot_hits) == 1L && plot_hits[[1L]] == -1L) {
    0L
  } else {
    length(plot_hits)
  }
  testthat::expect_equal(n_plots, 5L)

  env <- new.env(parent = asNamespace("whep"))
  exprs <- parse(file = tmp)
  plots <- list()
  for (i in seq_along(exprs)) {
    val <- eval(exprs[[i]], envir = env)
    if (inherits(val, "ggplot")) {
      plots[[length(plots) + 1L]] <- val
    }
  }
  testthat::expect_length(plots, 5L)

  for (k in seq_along(plots)) {
    gb <- ggplot2::ggplot_build(plots[[k]])
    testthat::expect_true(
      all(gb$data[[1L]]$alpha == 0.8),
      label = paste0("plot ", k, " tile alpha equals 0.8")
    )
  }
  testthat::expect_identical(plots[[2L]]$theme$legend.position, "none")
})

testthat::test_that("footprint-analysis vignette chunks run end-to-end on polity_code schema", {
  testthat::skip_if_not_installed("knitr")
  vig <- .vig_path("footprint-analysis.Rmd")
  testthat::skip_if_not(file.exists(vig), "vignette source not available")

  raw_txt <- paste(readLines(vig, warn = FALSE), collapse = "\n")
  testthat::expect_false(grepl("\\barea_code\\b", raw_txt))
  testthat::expect_false(grepl("\\borigin_area\\b", raw_txt))
  testthat::expect_false(grepl("\\btarget_area\\b", raw_txt))

  blocks <- .extract_r_blocks(vig)
  fx <- .fp_offline_fixture()

  env <- new.env(parent = asNamespace("whep"))
  env$io <- fx$io
  env$build_io_model <- function(...) fx$io
  env$build_cropgrids_land_extension <- function(...) fx$crop_land
  env$build_grassland_land_extension <- function(...) fx$grass_land

  find_block <- function(pattern) {
    hits <- which(vapply(
      blocks,
      function(b) grepl(pattern, b$code, fixed = TRUE),
      logical(1L)
    ))
    testthat::expect_gte(length(hits), 1L)
    blocks[[hits[[1L]]]]$code
  }

  run_block <- function(code) {
    suppressMessages(eval(parse(text = code), envir = env))
  }

  run_block(find_block("selected_year <- io$year[[1]]"))
  run_block(find_block("l_inv <- compute_leontief_inverse("))
  run_block(find_block("land_use_data <- dplyr::bind_rows("))
  testthat::expect_length(env$extensions, length(env$x_vec))
  testthat::expect_gt(sum(env$extensions), 0)

  run_block(find_block("l_inv, x_vec, y_mat"))
  testthat::expect_true(all(
    c("origin_polity_code", "target_polity_code", "target_fd", "value") %in%
      names(env$footprint)
  ))

  run_block(find_block("z_mat = z_mat,"))
  by_target <- run_block(find_block(".by = target_polity_code"))
  testthat::expect_gt(nrow(by_target), 0L)

  spain_split <- run_block(find_block("spain_code <-"))
  testthat::expect_setequal(
    spain_split$destination,
    c("domestic", "exported")
  )

  bilateral <- run_block(
    find_block(".by = c(origin_polity_code, target_polity_code)")
  )
  testthat::expect_gt(nrow(bilateral), 0L)

  food_items <- run_block(find_block("add_item_cbs_name("))
  testthat::expect_true("item_cbs_name" %in% names(food_items))
  testthat::expect_gt(nrow(food_items), 0L)

  run_block(find_block("purrr::pmap_dfr("))
  testthat::expect_setequal(unique(env$all_footprints$year), c(2010L, 2011L))
})

testthat::test_that("constant_territory vignette has purlable chunk and complete return columns", {
  testthat::skip_if_not_installed("knitr")
  testthat::skip_if_not_installed("sf")
  vig <- .vig_path("constant_territory.Rmd")
  testthat::skip_if_not(file.exists(vig), "vignette source not available")

  tmp <- withr::local_tempfile(fileext = ".R")
  knitr::purl(vig, output = tmp, documentation = 1L, quiet = TRUE)
  purled <- paste(readLines(tmp, warn = FALSE), collapse = "\n")
  testthat::expect_true(
    grepl("build_constant_territory_series", purled, fixed = TRUE)
  )

  make_sq <- function(xmin, ymin, side) {
    sf::st_polygon(list(rbind(
      c(xmin, ymin),
      c(xmin + side, ymin),
      c(xmin + side, ymin + side),
      c(xmin, ymin + side),
      c(xmin, ymin)
    )))
  }
  pols <- sf::st_sf(
    polity_code = c("P1", "P2"),
    start_year = c(1800L, 1800L),
    end_year = c(2025L, 2025L),
    geometry = sf::st_sfc(make_sq(0, 0, 2), make_sq(2, 0, 2), crs = 4326)
  )
  reported <- tibble::tibble(year = 1900L, polity_code = "P1", value = 100)
  res <- whep::build_constant_territory_series(
    reported,
    ref_year = 2000L,
    polities = pols,
    resolution = 50000,
    verbose = FALSE
  )

  series_line <- grep(
    "#\\s*series:",
    readLines(vig, warn = FALSE),
    value = TRUE
  )
  testthat::expect_length(series_line, 1L)
  for (col in names(res)) {
    testthat::expect_true(
      grepl(paste0("\\b", col, "\\b"), series_line),
      label = paste0("vignette series comment documents column ", col)
    )
  }
})

testthat::test_that("helper_namespace_scan inspects inner-function defaults and expressions", {
  fn_inner <- function() {
    g <- function(x, y = setwd("/tmp")) {
      x
    }
    g(1)
  }
  calls_inner <- .fun_call_names(fn_inner)
  testthat::expect_true("setwd" %in% calls_inner)

  calls_expr <- .called_fun_names(expression(options(warn = 1)))
  testthat::expect_true("options" %in% calls_expr)
})

testthat::test_that("helper_polity_conflicts handles non-contiguous years, empty years, and Inf", {
  cw_toy <- tibble::tibble(
    area_code = c(1L, 1L),
    polity_code = c("A", "B"),
    polity_start_year = c(1980L, 1980L),
    polity_end_year = c(1990L, 1990L)
  )

  out_gap <- .polity_join_conflicts(
    crosswalk = cw_toy,
    years = c(1961L, 2020L)
  )
  testthat::expect_equal(nrow(out_gap), 0L)

  out_empty <- testthat::expect_no_warning(
    .polity_join_conflicts(crosswalk = cw_toy, years = integer())
  )
  testthat::expect_equal(nrow(out_empty), 0L)

  out_bucket_empty <- .bucket_year_polity_conflicts(years = integer())
  testthat::expect_equal(nrow(out_bucket_empty), 0L)
  testthat::expect_true("polity_area_code" %in% names(out_bucket_empty))

  inf_spans <- tibble::tibble(
    area_code = 1L,
    polity_code = "A",
    span_start = 2000,
    span_end = Inf
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      .area_year_span_conflicts(inf_spans),
      class = "rlang_error"
    )
  )
})

testthat::test_that("helper_key_lattice handles zero-cell fixtures cleanly", {
  empty_default <- .lattice_month_fixture(n_cells = 0L)
  testthat::expect_equal(nrow(empty_default), 0L)
  testthat::expect_named(
    empty_default,
    c("lon", "lat", "year", "month", "value")
  )

  empty_drop <- .lattice_month_fixture(n_cells = 0L, drop = 1:3)
  testthat::expect_equal(nrow(empty_drop), 0L)
})

testthat::test_that("helper_cru_annual closes NetCDF on error and rejects unmatched holes", {
  testthat::skip_if_not_installed("ncdf4")

  state <- new.env(parent = emptyenv())
  state$closed <- 0L
  real_close <- ncdf4::nc_close
  testthat::local_mocked_bindings(
    nc_close = function(nc, ...) {
      state$closed <- state$closed + 1L
      real_close(nc, ...)
    },
    .package = "ncdf4"
  )

  testthat::expect_error(
    .cru_annual_cube(
      value_fn = function(cell, yr, mo) stop("boom"),
      years = 1901L
    ),
    "boom"
  )
  testthat::expect_equal(state$closed, 1L)

  testthat::expect_error(
    .cru_annual_cube(
      value_fn = function(cell, yr, mo) rep(1, length(cell)),
      years = 1901L,
      holes = tibble::tibble(cell = 2L, year = 1999L, month = 1L)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    .cru_annual_cube(
      value_fn = function(cell, yr, mo) rep(1, length(cell)),
      years = 1901L,
      holes = tibble::tibble(cell = 99L, year = 1901L, month = 1L)
    ),
    class = "rlang_error"
  )
})

testthat::test_that("helper_memo_fixture and helper_n_balance inspect dot-prefixed keys", {
  memo_key <- ".w785_dot_memo"
  withr::defer({
    if (exists(memo_key, envir = .memo_fixture_cache, inherits = FALSE)) {
      rm(list = memo_key, envir = .memo_fixture_cache)
    }
    if (exists(memo_key, envir = .memo_fixture_hashes, inherits = FALSE)) {
      rm(list = memo_key, envir = .memo_fixture_hashes)
    }
  })
  memo_fixture(memo_key, function() tibble::tibble(x = 1L))
  expect_memo_fixtures_untouched(".w785_dot_")

  nb_key <- ".w785_dot_nb"
  withr::defer({
    if (exists(nb_key, envir = .n_fixture_cache, inherits = FALSE)) {
      rm(list = nb_key, envir = .n_fixture_cache)
    }
    if (exists(nb_key, envir = .n_fixture_builds, inherits = FALSE)) {
      rm(list = nb_key, envir = .n_fixture_builds)
    }
    if (exists(nb_key, envir = .n_fixture_hashes, inherits = FALSE)) {
      rm(list = nb_key, envir = .n_fixture_hashes)
    }
  })
  memo_n_fixture(nb_key, function() tibble::tibble(x = 2L))
  expect_n_fixtures_unchanged(".w785_dot_")
  expect_n_fixtures_untouched(".w785_dot_")
})
