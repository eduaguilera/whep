# Offline regression tests for operational pipeline runner, preparation,
# build, and verification scripts under `inst/scripts/`.
#
# `^inst/scripts$` is in `.Rbuildignore`, so every test skips cleanly when
# running against a built tarball. No test touches the network, remote pins,
# or ambient `WHEP_*` paths.

.script_path <- function(name) {
  p <- testthat::test_path("..", "..", "inst", "scripts", name)
  testthat::skip_if_not(
    file.exists(p),
    "inst/scripts/ is excluded from built package"
  )
  p
}

.source_script <- function(name, parent = globalenv()) {
  p <- .script_path(name)
  env <- new.env(parent = parent)
  source(p, local = env)
  env
}

.assigned_name <- function(expr) {
  is_assign <- is.call(expr) &&
    identical(as.character(expr[[1L]]), "<-") &&
    is.name(expr[[2L]])
  if (is_assign) rlang::as_name(expr[[2L]]) else NA_character_
}

.load_defs <- function(name, defs, parent = globalenv()) {
  p <- .script_path(name)
  exprs <- as.list(parse(file = p))
  env <- new.env(parent = parent)
  wanted <- exprs[purrr::map_chr(exprs, .assigned_name) %in% defs]
  purrr::walk(wanted, eval, envir = env)
  env
}

# ---- prepare_upload.R -------------------------------------------------------

testthat::test_that("prepare_upload reads parquet and uppercase extensions", {
  testthat::skip_if_not_installed("nanoparquet")
  env <- .source_script("prepare_upload.R")
  tmp <- withr::local_tempdir()
  df <- tibble::tribble(
    ~item,   ~val,
    "wheat", 10,
    "maize", 20
  )

  pq_path <- file.path(tmp, "sample.parquet")
  nanoparquet::write_parquet(df, pq_path)
  got_pq <- env$read_input(pq_path)
  testthat::expect_s3_class(got_pq, "tbl_df")
  testthat::expect_identical(got_pq$item, df$item)
  testthat::expect_equal(got_pq$val, df$val)

  csv_up <- file.path(tmp, "SAMPLE.CSV")
  readr::write_csv(df, csv_up)
  got_csv <- env$read_input(csv_up)
  testthat::expect_identical(got_csv$item, df$item)

  rds_up <- file.path(tmp, "SAMPLE.RDS")
  saveRDS(df, rds_up)
  got_rds <- env$read_input(rds_up)
  testthat::expect_identical(got_rds$item, df$item)

  bad_path <- file.path(tmp, "notes.txt")
  writeLines("not a table", bad_path)
  testthat::expect_error(
    env$read_input(bad_path),
    "Unsupported"
  )
})

testthat::test_that("prepare_for_upload succeeds without a clipboard", {
  testthat::skip_if_not_installed("pins")
  testthat::skip_if_not_installed("clipr")
  env <- .source_script("prepare_upload.R")
  tmp <- withr::local_tempdir()
  csv_path <- file.path(tmp, "tiny.csv")
  readr::write_csv(tibble::tibble(x = 1:2, y = c("a", "b")), csv_path)

  testthat::local_mocked_bindings(
    clipr_available = function(...) FALSE,
    write_clip = function(...) stop("clipboard unavailable"),
    .package = "clipr"
  )

  res <- suppressMessages(env$prepare_for_upload(csv_path, "test-pin-offline"))
  testthat::expect_true(is.list(res))
  testthat::expect_true(dir.exists(res$output_path))
  testthat::expect_true(nzchar(res$version))
})

# ---- prepare_spatialize_all.R -----------------------------------------------

testthat::test_that("prepare_spatialize_all qualifies whep internals", {
  p <- .script_path("prepare_spatialize_all.R")
  lines <- readLines(p, warn = FALSE)
  code_lines <- lines[!grepl("^\\s*#", lines)]

  testthat::expect_true(
    any(grepl("whep:::\\.share_pattern_groups\\(", code_lines))
  )
  testthat::expect_true(
    any(grepl("whep:::\\.has_path\\(", code_lines))
  )
  testthat::expect_false(
    any(grepl(
      "(?<!whep:::)\\.share_pattern_groups\\(",
      code_lines,
      perl = TRUE
    ))
  )
  testthat::expect_false(
    any(grepl("(?<!whep:::)\\.has_path\\(", code_lines, perl = TRUE))
  )
})

testthat::test_that("resolve_lpjml_stock_dir works in isolated env", {
  env <- .load_defs(
    "prepare_spatialize_all.R",
    c("%||%", ".resolve_lpjml_stock_dir"),
    parent = baseenv()
  )
  withr::local_envvar(WHEP_LPJML_STOCK_DIR = "")
  testthat::expect_error(
    env$.resolve_lpjml_stock_dir(NULL),
    "WHEP_LPJML_STOCK_DIR"
  )
  testthat::expect_identical(
    env$.resolve_lpjml_stock_dir("/some/stock/dir"),
    "/some/stock/dir"
  )
})

testthat::test_that("auto_spatialize_workers handles empty and invalid env", {
  env <- .load_defs(
    "prepare_spatialize_all.R",
    c(
      "%||%",
      ".mem_available_mb",
      ".parse_positive_env_num",
      ".auto_spatialize_workers"
    )
  )
  withr::local_envvar(
    WHEP_SPATIALIZE_MEM_FRACTION = "",
    WHEP_SPATIALIZE_WORKER_MB = ""
  )
  w <- env$.auto_spatialize_workers(4L)
  testthat::expect_true(is.finite(w) && w >= 1L && w <= 4L)

  withr::local_envvar(WHEP_SPATIALIZE_MEM_FRACTION = "not_a_number")
  testthat::expect_error(
    env$.auto_spatialize_workers(4L),
    "WHEP_SPATIALIZE_MEM_FRACTION"
  )

  withr::local_envvar(
    WHEP_SPATIALIZE_MEM_FRACTION = "0.70",
    WHEP_SPATIALIZE_WORKER_MB = "0"
  )
  testthat::expect_error(
    env$.auto_spatialize_workers(4L),
    "WHEP_SPATIALIZE_WORKER_MB"
  )
})

testthat::test_that("prepare_wind_input handles NA year and short target", {
  env <- .load_defs(
    "prepare_spatialize_all.R",
    c(".forcing_last_year", ".prepare_wind_input")
  )
  tmp <- withr::local_tempdir()
  l_dir <- file.path(tmp, "lfiles")
  c_out <- file.path(tmp, "climate_out")
  w_dir <- file.path(l_dir, "wind")
  dir.create(c_out, recursive = TRUE)
  dir.create(w_dir, recursive = TRUE)

  # Existing file with no YYYY_YYYY range must not crash `if (NA)`.
  writeLines("x", file.path(c_out, "wind_custom.nc"))
  writeLines("base", file.path(w_dir, "wind_gswp3-w5e5_1901_2019.nc"))
  writeLines("era5", file.path(w_dir, "era5_wind_2017_2023.nc"))

  # target_years <= base_last (2001 <= 2019) must NOT splice descending years.
  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  env$extend_lpjml_wind <- function(...) {
    state$called <- TRUE
    stop("should not extend when base already covers target_years")
  }
  out <- suppressMessages(
    env$.prepare_wind_input(l_dir, c_out, target_years = 2000L:2001L)
  )
  testthat::expect_false(state$called)
  testthat::expect_true(is.character(out) && file.exists(out))
})

testthat::test_that("prepare_radiation_inputs skips splice when covered", {
  env <- .load_defs(
    "prepare_spatialize_all.R",
    c(".forcing_last_year", ".prepare_radiation_inputs")
  )
  tmp <- withr::local_tempdir()
  l_dir <- file.path(tmp, "lfiles")
  c_out <- file.path(tmp, "climate_out")
  r_dir <- file.path(l_dir, "radiation")
  dir.create(c_out, recursive = TRUE)
  dir.create(r_dir, recursive = TRUE)

  writeLines("rsds", file.path(r_dir, "rsds_gswp3-w5e5_1901_2019.nc"))
  writeLines("rlds", file.path(r_dir, "rlds_gswp3-w5e5_1901_2019.nc"))
  writeLines("era5s", file.path(r_dir, "era5_rsds_2017_2023.nc"))
  writeLines("era5l", file.path(r_dir, "era5_rlds_2017_2023.nc"))

  env$extend_lpjml_radiation <- function(...) {
    stop("should not extend when base already covers target_years")
  }
  written <- suppressMessages(
    env$.prepare_radiation_inputs(l_dir, c_out, target_years = 2000L:2001L)
  )
  testthat::expect_length(written, 2L)
  testthat::expect_true(all(file.exists(written)))
})

testthat::test_that("finalise_nc_list closes all handles and reports errors", {
  env <- .load_defs(
    "prepare_spatialize_all.R",
    c(".finalise_nc_list")
  )
  testthat::expect_true(exists(".finalise_nc_list", envir = env))
  closed <- new.env(parent = emptyenv())
  closed$names <- character()
  env$.nc_finalise <- function(nc_info) {
    closed$names <- c(closed$names, nc_info$id)
    if (identical(nc_info$id, "first")) {
      stop("disk full")
    }
    invisible(NULL)
  }

  handles <- list(list(id = "first"), NULL, list(id = "second"))
  testthat::expect_error(
    env$.finalise_nc_list(handles),
    "disk full"
  )
  testthat::expect_identical(closed$names, c("first", "second"))
})

testthat::test_that("save_parquet writes atomically and leaves no temp file", {
  testthat::skip_if_not_installed("nanoparquet")
  env <- .load_defs(
    "prepare_spatialize_all.R",
    c(".write_parquet_atomic", ".save_parquet")
  )
  testthat::expect_true(exists(".write_parquet_atomic", envir = env))
  tmp <- withr::local_tempdir()
  sub_dir <- file.path(tmp, "nested", "out")
  df <- tibble::tibble(a = 1:3, b = c("x", "y", "z"))
  path <- suppressMessages(env$.save_parquet(df, sub_dir, "atomic_tbl"))
  testthat::expect_true(file.exists(path))
  testthat::expect_identical(
    list.files(sub_dir, all.files = TRUE, no.. = TRUE),
    "atomic_tbl.parquet"
  )
  read_back <- tibble::as_tibble(nanoparquet::read_parquet(path))
  testthat::expect_identical(read_back, df)
})

# ---- run_lpjml.R ------------------------------------------------------------

testthat::test_that("run_lpjml validates lpjml_version and rejects NA/bad", {
  env <- .source_script("run_lpjml.R")
  testthat::expect_false(env$.is_lpjml6("5.9"))
  testthat::expect_true(env$.is_lpjml6("6.1.1"))
  testthat::expect_error(env$.is_lpjml6(NA_character_), "lpjml_version")
  testthat::expect_error(env$.is_lpjml6("v6.0"), "lpjml_version")
  testthat::expect_error(env$.is_lpjml6(""), "lpjml_version")
})

testthat::test_that("run_lpjml stock input_set does not inject WHEP paths", {
  env <- .source_script("run_lpjml.R")
  testthat::expect_true(exists(".build_simulation_params", envir = env))
  stock_5 <- env$.build_simulation_params(
    input_set = "stock",
    lpjml_version = "5.9",
    input_path = "/in",
    simulation_start_year = 1901L,
    simulation_end_year = 2023L,
    nspinup = 200L,
    names = list(
      lu = "lu.nc",
      fert = "f.nc",
      manure = "m.nc",
      nhx = "nhx.nc",
      noy = "noy.nc",
      lakes = "lakes.nc",
      temp = "t.nc",
      prec = "p.nc",
      cloud = "c.nc",
      wind = "w.nc",
      co2 = "co2.txt",
      wetdays = "wet.nc",
      swdown = "rsds.nc",
      lwdown = "rlds.nc",
      kbf = "kbf.nc",
      slope = c(slope_mean = "sm.nc", slope_min = "sn.nc", slope_max = "sx.nc"),
      hydrotopes = "hyd.nc",
      popdens = "pop.nc",
      coord = "coord.bin",
      lsuha = "lsu.nc"
    )
  )
  testthat::expect_false("input.cloud.name" %in% names(stock_5))
  testthat::expect_false("input.swdown.name" %in% names(stock_5))
  testthat::expect_false("input.kbf.name" %in% names(stock_5))

  whep_6 <- env$.build_simulation_params(
    input_set = "whep",
    lpjml_version = "6.1",
    input_path = "/in",
    simulation_start_year = 1901L,
    simulation_end_year = 2023L,
    nspinup = 300L,
    names = list(
      lu = "lu.nc",
      fert = "f.nc",
      manure = "m.nc",
      nhx = "nhx.nc",
      noy = "noy.nc",
      lakes = "lakes.nc",
      temp = "t.nc",
      prec = "p.nc",
      cloud = "c.nc",
      wind = "w.nc",
      co2 = "co2.txt",
      wetdays = "wet.nc",
      swdown = "rsds.nc",
      lwdown = "rlds.nc",
      kbf = "kbf.nc",
      slope = c(slope_mean = "sm.nc", slope_min = "sn.nc", slope_max = "sx.nc"),
      hydrotopes = "hyd.nc",
      popdens = "pop.nc",
      coord = "coord.bin",
      lsuha = "lsu.nc"
    )
  )
  testthat::expect_true("input.swdown.name" %in% names(whep_6))
  testthat::expect_true("input.kbf.name" %in% names(whep_6))
  testthat::expect_false("input.cloud.name" %in% names(whep_6))
})

testthat::test_that("run_lpjml checks 6.x required inputs instead of cloud", {
  env <- .source_script("run_lpjml.R")
  testthat::expect_true(exists(".required_whep_inputs", envir = env))
  nms <- list(
    coord_nc = "coord.nc",
    coord = "coord.bin",
    lu = "lu.nc",
    fert = "f.nc",
    manure = "m.nc",
    nhx = "nhx.nc",
    noy = "noy.nc",
    lakes = "lakes.nc",
    soil = "soil.nc",
    temp = "t.nc",
    prec = "p.nc",
    cloud = "c.nc",
    wind = "w.nc",
    co2 = "co2.txt",
    wetdays = "wet.nc",
    lsuha = "lsu.nc",
    popdens = "pop.nc",
    swdown = "rsds.nc",
    lwdown = "rlds.nc",
    kbf = "kbf.nc",
    slope = c(slope_mean = "sm.nc", slope_min = "sn.nc", slope_max = "sx.nc"),
    hydrotopes = "hyd.nc"
  )
  req5 <- env$.required_whep_inputs("5.9", nms)
  req6 <- env$.required_whep_inputs("6.1", nms)
  testthat::expect_true("c.nc" %in% req5)
  testthat::expect_false("rsds.nc" %in% req5)
  testthat::expect_false("c.nc" %in% req6)
  testthat::expect_true(all(
    c("rsds.nc", "rlds.nc", "kbf.nc", "sm.nc", "sn.nc", "sx.nc", "hyd.nc") %in%
      req6
  ))
})

testthat::test_that("run_lpjml time parsing handles year-only days & gaps", {
  env <- .source_script("run_lpjml.R")
  yrs <- env$.nc_time_years(c(0, 365), "days since 1901")
  testthat::expect_identical(yrs, c(1901L, 1902L))

  yrs_missing_unit <- env$.nc_time_years(c(1901, 1902), NULL)
  testthat::expect_identical(yrs_missing_unit, c(1L, 2L))

  # Interior gap must give a descriptive error rather than subscript-out-of-bounds.
  testthat::skip_if_not_installed("ncdf4")
  fake_nc <- list(dim = list(time = list(vals = c(0, 24))))
  fake_var <- list(dim = list(list(name = "time", vals = c(0, 24))))
  testthat::local_mocked_bindings(
    ncatt_get = function(nc, varid, attname) {
      list(hasatt = TRUE, value = "months since 1900-01-01")
    },
    .package = "ncdf4"
  )
  testthat::expect_error(
    env$.nc_time_index(
      fake_nc,
      fake_var,
      time_dim = 1L,
      first_year = 1901L,
      last_year = 1902L,
      path = "f.nc",
      var = "tmp"
    ),
    "1901"
  )
})

testthat::test_that("run_lpjml newest_file returns NA when mtimes are NA", {
  env <- .source_script("run_lpjml.R")
  tmp <- withr::local_tempdir()
  dangling <- file.path(tmp, "outfile_broken.out")
  file.symlink(file.path(tmp, "does_not_exist"), dangling)
  got <- env$.newest_file(tmp, "^outfile_.*\\.out$")
  testthat::expect_identical(got, NA_character_)
  part <- env$.read_log_part("stdout", got)
  testthat::expect_true(any(grepl("missing stdout log", part)))
})

# ---- run_nitrogen_balance.R -------------------------------------------------

testthat::test_that("run_nitrogen_balance parses boolean flags and empty env", {
  p <- .script_path("run_nitrogen_balance.R")
  lines <- readLines(p, warn = FALSE)
  src <- paste(lines, collapse = "\n")

  testthat::expect_true(
    grepl(
      'whep:::\\.nbd_parse_flag\\(\\s*Sys\\.getenv\\("WHEP_NBD_SKIP_HEAVY"\\)',
      src
    )
  )
  testthat::expect_true(
    grepl(
      'whep:::\\.nbd_parse_flag\\(\\s*Sys\\.getenv\\("WHEP_NBD_MARCH_FORCE"\\)',
      src
    )
  )

  env <- .load_defs(
    "run_nitrogen_balance.R",
    c(".nbd_env_or", ".nbd_save_rds_atomic")
  )
  testthat::expect_true(exists(".nbd_env_or", envir = env))
  testthat::expect_true(exists(".nbd_save_rds_atomic", envir = env))

  withr::local_envvar(WHEP_NBD_TEST_VAR = "")
  testthat::expect_identical(
    env$.nbd_env_or("WHEP_NBD_TEST_VAR", "drop"),
    "drop"
  )
  withr::local_envvar(WHEP_NBD_TEST_VAR = "  abort  ")
  testthat::expect_identical(
    env$.nbd_env_or("WHEP_NBD_TEST_VAR", "drop"),
    "abort"
  )

  tmp <- withr::local_tempdir()
  out_rds <- file.path(tmp, "sub", "nbd.rds")
  env$.nbd_save_rds_atomic(list(ok = TRUE), out_rds)
  testthat::expect_true(file.exists(out_rds))
  testthat::expect_identical(
    list.files(dirname(out_rds), all.files = TRUE, no.. = TRUE),
    "nbd.rds"
  )
  testthat::expect_identical(readRDS(out_rds), list(ok = TRUE))
})

# ---- run_benchmark_comparisons.R --------------------------------------------

testthat::test_that("run_benchmark_comparisons resolves dir from env or CLI", {
  tmp <- withr::local_tempdir()
  p <- normalizePath(
    .script_path("run_benchmark_comparisons.R"),
    mustWork = TRUE
  )
  withr::local_envvar(WHEP_LPJML_INPUT_DIR = "")
  withr::local_dir(tmp)
  env <- new.env(parent = globalenv())
  source(p, local = env)
  testthat::expect_true(exists(".benchmark_l_files_dir", envir = env))

  testthat::expect_identical(
    env$.benchmark_l_files_dir(args = tmp, env_dir = ""),
    tmp
  )
  testthat::expect_identical(
    env$.benchmark_l_files_dir(args = character(), env_dir = tmp),
    tmp
  )
  missing_dir <- file.path(tmp, "does_not_exist")
  testthat::expect_error(
    env$.benchmark_l_files_dir(args = missing_dir, env_dir = ""),
    "WHEP_LPJML_INPUT_DIR"
  )
})

# ---- run_pipeline.R ---------------------------------------------------------

testthat::test_that("run_pipeline sources cleanly from another directory", {
  p <- normalizePath(.script_path("run_pipeline.R"), mustWork = TRUE)
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp)
  before_global <- ls(envir = globalenv(), all.names = TRUE)
  env <- new.env(parent = globalenv())
  source(p, local = env)
  after_global <- ls(envir = globalenv(), all.names = TRUE)

  testthat::expect_identical(setdiff(after_global, before_global), character())
  testthat::expect_true(is.function(env$run_pipeline))
  testthat::expect_error(
    env$run_pipeline(
      l_files_dir = tmp,
      year_range = integer(),
      run_download = FALSE,
      run_prepare = FALSE,
      run_lpjml = FALSE
    ),
    "year_range"
  )
  testthat::expect_error(
    env$run_pipeline(
      l_files_dir = tmp,
      run_download = FALSE,
      run_prepare = FALSE,
      run_lpjml = TRUE
    ),
    "model_path"
  )
})

# ---- run_spatialize.R -------------------------------------------------------

testthat::test_that("run_spatialize resolves l_files_dir and writes atomic", {
  tmp <- withr::local_tempdir()
  p <- normalizePath(.script_path("run_spatialize.R"), mustWork = TRUE)
  withr::local_envvar(WHEP_LPJML_INPUT_DIR = "")
  withr::local_dir(tmp)
  env <- new.env(parent = globalenv())
  exprs <- parse(file = p, keep.source = FALSE)
  for (e in exprs) {
    if (
      is.call(e) &&
        identical(e[[1L]], as.name("<-")) &&
        is.symbol(e[[2L]]) &&
        as.character(e[[2L]]) %in%
          c(".rs_resolve_l_files_dir", ".rs_write_csv_atomic")
    ) {
      eval(e, envir = env)
    }
  }
  testthat::expect_true(exists(".rs_resolve_l_files_dir", envir = env))
  testthat::expect_identical(
    env$.rs_resolve_l_files_dir(args = tmp, env_dir = ""),
    tmp
  )
  testthat::expect_identical(
    env$.rs_resolve_l_files_dir(args = character(), env_dir = tmp),
    tmp
  )
  csv_out <- file.path(tmp, "nested", "landuse_summary.csv")
  env$.rs_write_csv_atomic(tibble::tibble(year = 2000L, area = 1), csv_out)
  testthat::expect_true(file.exists(csv_out))
  testthat::expect_identical(
    list.files(dirname(csv_out), all.files = TRUE, no.. = TRUE),
    "landuse_summary.csv"
  )
})

# ---- prepare_faostat_bulk.R -------------------------------------------------

testthat::test_that("prepare_faostat_bulk deduplicates and guards year range", {
  env <- .source_script("prepare_faostat_bulk.R")
  tmp <- withr::local_tempdir()

  empty_csv <- file.path(tmp, "empty_years.csv")
  writeLines(c("Year,Value", "NA,10"), empty_csv)
  testthat::expect_error(
    env$.faostat_year_range(empty_csv),
    "Year"
  )

  # Duplicate valid aliases must not abort as unknown.
  sample_csv <- file.path(tmp, "sample.csv")
  writeLines(c("Year,Value", "2010,1", "2020,2"), sample_csv)
  env$.download_faostat_domain <- function(archive, dest_dir, timeout = 3600) {
    sample_csv
  }
  got <- env$download_faostat_bulk(
    tmp,
    aliases = c("faostat-fbs-new", "faostat-fbs-new")
  )
  testthat::expect_identical(nrow(got), 1L)
  testthat::expect_identical(got$year_range, "2010-2020")

  testthat::expect_error(
    env$download_faostat_bulk(tmp, aliases = character()),
    "alias"
  )
})

# ---- prepare_fishstat_trade.R -----------------------------------------------

testthat::test_that("prepare_fishstat_trade rejects NA output_dir and dirs", {
  env <- .source_script("prepare_fishstat_trade.R")
  testthat::expect_error(
    env$prepare_fishstat_candidate("/src", NA_character_),
    "output_dir"
  )
  testthat::expect_error(
    env$prepare_fishstat_candidate("/src", ""),
    "output_dir"
  )

  # Directory in WHEP_POLITIES_GPKG must not be passed to tools::md5sum().
  tmp <- withr::local_tempdir()
  sub_dir <- file.path(tmp, "not_a_file")
  dir.create(sub_dir)
  fake_file <- file.path(tmp, "real_file.txt")
  writeLines("ok", fake_file)
  withr::local_envvar(
    WHEP_POLITIES_GPKG = sub_dir,
    WHEP_POLITIES_MANIFEST = fake_file,
    WHEP_POLITIES_FAOSTAT_MAP = "",
    WHEP_POLITIES_LABEL_ALIAS_MAP = "",
    WHEP_POLITY_CONTAINMENT_CSV = "",
    WHEP_POLITIES_LABEL_ITEM_CORRECTIONS = ""
  )
  testthat::expect_true(exists(".fishstat_ambient_paths", envir = env))
  paths <- env$.fishstat_ambient_paths()
  testthat::expect_identical(unname(paths), fake_file)
})

# ---- prepare_hwsd_grids.R ---------------------------------------------------

testthat::test_that("prepare_hwsd_grids parses aliases and has no <<-", {
  p <- normalizePath(.script_path("prepare_hwsd_grids.R"), mustWork = TRUE)
  lines <- readLines(p, warn = FALSE)
  testthat::expect_false(any(grepl("<<-", lines, fixed = TRUE)))

  tmp <- withr::local_tempdir()
  withr::local_envvar(WHEP_HWSD_DIR = "")
  withr::local_dir(tmp)
  env <- new.env(parent = globalenv())
  source(p, local = env)
  testthat::expect_true(exists(".hwsd_parse_aliases", envir = env))
  all_al <- env$.hwsd_all_aliases()
  testthat::expect_identical(
    env$.hwsd_parse_aliases("hwsd-clay-grid, hwsd-texture-fao-grid", all_al),
    c("hwsd-clay-grid", "hwsd-texture-fao-grid")
  )
  testthat::expect_error(
    env$.hwsd_parse_aliases("", all_al),
    "alias"
  )
  testthat::expect_error(
    env$.hwsd_parse_aliases(" , ", all_al),
    "alias"
  )
  testthat::expect_error(
    env$.hwsd_parse_aliases("no-such-grid", all_al),
    "Unknown"
  )
})

# ---- prepare_fodder_patterns.R ----------------------------------------------

testthat::test_that("prepare_fodder_patterns handles empty env and missing dir", {
  p <- normalizePath(.script_path("prepare_fodder_patterns.R"), mustWork = TRUE)
  tmp <- withr::local_tempdir()
  withr::local_envvar(WHEP_MONFREDA_DIR = "")
  withr::local_dir(tmp)
  env <- new.env(parent = globalenv())
  source(p, local = env)
  testthat::expect_true(exists(".fodder_resolve_paths", envir = env))
  testthat::expect_error(
    env$.fodder_resolve_paths(
      args = file.path(tmp, "missing_monfreda"),
      env_dir = ""
    ),
    "WHEP_MONFREDA_DIR"
  )
  resolved <- env$.fodder_resolve_paths(args = character(), env_dir = tmp)
  testthat::expect_identical(resolved$monfreda_dir, tmp)
})

# ---- prepare_jrc_subnational.R ----------------------------------------------

testthat::test_that("prepare_jrc_subnational handles uppercase .ZIP & blanks", {
  env <- .source_script("prepare_jrc_subnational.R")
  tmp <- withr::local_tempdir()

  # Uppercase .ZIP archive must unzip rather than feed binary bytes to read_csv.
  csv_src <- testthat::test_path("fixtures", "jrc_subnational_sample.csv")
  testthat::skip_if_not(file.exists(csv_src))
  zip_up <- file.path(tmp, "EU27_CROP_STATS_2025.ZIP")
  old_wd <- getwd()
  withr::defer(setwd(old_wd))
  setwd(dirname(csv_src))
  utils::zip(zip_up, files = basename(csv_src), flags = "-q")
  setwd(old_wd)

  raw <- env$read_jrc_subnational(zip_up)
  testthat::expect_gt(nrow(raw), 0L)
  testthat::expect_true("REGION" %in% names(raw))

  # Blank release string must be ignored in metadata tree.
  tree <- list(
    resource = list(
      data_static = list(list(
        data_static_enabled = TRUE,
        data_static_uri = "/a.zip"
      ))
    ),
    events = list(list(release = ""), list(release = "   "))
  )
  testthat::expect_error(
    env$.jrc_metadata_from_tree(tree, "https://example.invalid"),
    "source_version"
  )
})

testthat::test_that("download_jrc_subnational does not leave file on HTTP error", {
  testthat::skip_if_not_installed("httr")
  env <- .source_script("prepare_jrc_subnational.R")
  tmp <- withr::local_tempdir()
  meta <- list(
    url = "https://example.invalid/a.zip",
    static_uri = "/a.zip",
    release = "2025.01",
    static_version = "1"
  )

  testthat::local_mocked_bindings(
    GET = function(url, write_arg, ...) {
      if (inherits(write_arg, "request") && !is.null(write_arg$output$path)) {
        writeLines("<html>500</html>", write_arg$output$path)
      }
      structure(list(status_code = 500L), class = "response")
    },
    http_error = function(x) x$status_code >= 400L,
    status_code = function(x) x$status_code,
    .package = "httr"
  )

  testthat::expect_error(
    env$download_jrc_subnational(dest_dir = tmp, metadata = meta),
    "500"
  )
  target <- file.path(tmp, "JRC_subnational_crops", "a.zip")
  testthat::expect_false(file.exists(target))
})

# ---- prepare_admin_stats_pins.R ---------------------------------------------

testthat::test_that("prepare_admin_stats_pins guards NA path and empty builds", {
  env <- .source_script("prepare_admin_stats_pins.R")
  testthat::expect_error(
    env$open_admin_panel(NA_character_),
    "WHEP_SUBNATIONAL"
  )

  empty_built <- tibble::tibble(
    source_native_unit_id = character(),
    source_native_item_name = character(),
    year = integer()
  )
  rep_tbl <- env$.admin_pins_report(
    alias = "admin-stats-japan",
    spec = tibble::tibble(tier = 2L, measure = "value"),
    filtered = list(
      rows = empty_built,
      rows_in = 1L,
      rows_in_scope = 0L,
      rows_flag_dropped = 0L,
      units_in_scope = 0L
    ),
    collapsed = empty_built,
    built = empty_built,
    shares = NULL
  )
  testthat::expect_identical(rep_tbl$year_min, NA_integer_)
  testthat::expect_identical(rep_tbl$year_max, NA_integer_)

  # Manifest writer creates parent directory and writes atomically.
  tmp <- withr::local_tempdir()
  m_path <- file.path(tmp, "new_dir", "manifest.csv")
  fam <- list(list(
    alias = "admin-stats-japan",
    report = tibble::tibble(
      alias = "admin-stats-japan",
      tier = 2L,
      measure = "value",
      rows_out = 1L,
      units_out = 1L,
      year_min = 2000L,
      year_max = 2000L
    ),
    attribution = "test"
  ))
  staged <- tibble::tibble(
    alias = "admin-stats-japan",
    pin_version = "20260101T000000Z",
    parquet_file = "admin-stats-japan.parquet",
    bytes = 10,
    md5 = "abc"
  )
  suppressMessages(
    env$write_admin_pins_manifest(fam, staged, m_path, "2026-01-01T00:00:00Z")
  )
  testthat::expect_true(file.exists(m_path))
  testthat::expect_identical(
    list.files(dirname(m_path), all.files = TRUE, no.. = TRUE),
    "manifest.csv"
  )
})

# ---- prepare_admin_shares_pin.R ---------------------------------------------

testthat::test_that("prepare_admin_shares_pin rejects NA names & empty drops", {
  p <- .script_path("prepare_admin_shares_pin.R")
  lines <- readLines(p, warn = FALSE)
  testthat::expect_false(any(grepl("whep:::read_admin_family\\(", lines)))

  env <- .source_script("prepare_admin_shares_pin.R")
  bad_sources <- list(tibble::tibble(x = 1))
  names(bad_sources) <- NA_character_
  testthat::expect_error(
    env$.shares_tier1_sources(bad_sources),
    "named"
  )

  note <- env$.shares_zero_row_note(
    "USDA_NASS",
    tibble::tibble(),
    list(rows_read = 0L)
  )
  testthat::expect_identical(nrow(note), 1L)
  testthat::expect_identical(note$reason, "no_rows_in_pin")
})

# ---- prepare_grafs_crop_categories.R ----------------------------------------

testthat::test_that("prepare_grafs_crop_categories guards NA output_dir", {
  env <- .source_script("prepare_grafs_crop_categories.R")
  testthat::local_mocked_bindings(
    whep_read_file = function(...) stop("offline guard"),
    .package = "whep"
  )
  testthat::expect_error(
    env$.prepare_grafs_crop_categories(NA_character_),
    "output_dir"
  )
  testthat::expect_error(
    env$.prepare_grafs_crop_categories(""),
    "output_dir"
  )
})

# ---- build_pilot_polycell_support.R -----------------------------------------

testthat::test_that("build_pilot_polycell_support sources & guards edge cases", {
  testthat::skip_if_not_installed("sf")
  withr::local_envvar(
    WHEP_LPJML_INPUT_DIR = "",
    WHEP_NATURALEARTH_DIR = "",
    WHEP_PILOT_OUT_DIR = ""
  )
  env <- .source_script("build_pilot_polycell_support.R")

  # NA in has_geometry must not crash or leak NA into codes.
  toy_pol <- sf::st_sf(
    polity_code = c("JPN-01-1871-2025", "JPN-02-1871-2025"),
    iso3_code = c("JPN", "JPN"),
    polity_type = c("subnational", "subnational"),
    has_geometry = c(TRUE, NA),
    geometry = sf::st_sfc(
      sf::st_point(c(135, 35)),
      sf::st_point(c(136, 36)),
      crs = 4326
    )
  )
  withr::local_envvar(WHEP_PILOT_POLITY_CODES = "", WHEP_PILOT_ISO3 = "JPN")
  codes <- env$.bps_pilot_codes(toy_pol)
  testthat::expect_identical(as.character(codes), "JPN-01-1871-2025")

  # Trailing/empty commas in WHEP_PILOT_POLITY_CODES must be stripped.
  withr::local_envvar(
    WHEP_PILOT_POLITY_CODES = "JPN-01-1871-2025, , JPN-01-1871-2025,"
  )
  codes2 <- env$.bps_pilot_codes(toy_pol)
  testthat::expect_identical(as.character(codes2), "JPN-01-1871-2025")

  # 0-byte stamp file must invalidate cache instead of subscript error.
  tmp <- withr::local_tempdir()
  cache <- file.path(tmp, "w.parquet")
  stamp <- paste0(cache, ".fingerprint.txt")
  writeLines("x", cache)
  file.create(stamp)
  testthat::expect_null(
    suppressMessages(env$.bps_read_water_cache(cache, "fp1"))
  )

  # Zero affected cells must not warn with -Inf.
  base <- tibble::tibble(
    polycell_id = "p1",
    start_year = 2000L,
    end_year = 2025L,
    cell_id = "c1",
    lon = 10.25,
    lat = 45.25,
    polity_code = "ESP-1800-2025",
    land_area_ha = 100,
    inland_water_ha = 0,
    ice_area_ha = 0
  )
  testthat::expect_no_warning(
    suppressMessages(env$.bps_cell_effect(base, base))
  )
})

# ---- build_subnational_polycell_support.R -----------------------------------

testthat::test_that("build_subnational_polycell_support cleans ISO3 & mkdirs", {
  testthat::skip_if_not_installed("nanoparquet")
  env <- .source_script("build_subnational_polycell_support.R")

  withr::local_envvar(WHEP_SUBNATIONAL_ISO3 = "ESP, FRA, , ESP,")
  testthat::expect_identical(env$.sps_iso3(), c("ESP", "FRA"))

  withr::local_envvar(WHEP_SUBNATIONAL_ISO3 = "   ")
  testthat::expect_length(env$.sps_iso3(), 13L)

  withr::local_envvar(WHEP_TEST_SPS = "   ")
  testthat::expect_error(env$.sps_env("WHEP_TEST_SPS"), "WHEP_TEST_SPS")

  tmp <- withr::local_tempdir()
  out_pq <- file.path(tmp, "deep", "nested", "sub.parquet")
  df <- tibble::tibble(polity_code = "ESP-MD", land_area_ha = 10)
  testthat::expect_true(exists(".sps_write_parquet", envir = env))
  env$.sps_write_parquet(df, out_pq)
  testthat::expect_true(file.exists(out_pq))
  testthat::expect_identical(
    list.files(dirname(out_pq), all.files = TRUE, no.. = TRUE),
    "sub.parquet"
  )
})

# ---- build_reporting_support.R ----------------------------------------------

testthat::test_that("build_reporting_support cleans up dir on write failure", {
  testthat::skip_if_not_installed("sf")
  env <- .source_script("build_reporting_support.R")
  root <- withr::local_tempdir()
  x <- whep::polycell_example_geometries()
  domain <- sf::st_sf(
    domain_source = "offline fixture",
    year = 2010L,
    geometry = sf::st_union(x)
  )
  inv <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = x$polity_code
  )
  water <- tidyr::expand_grid(
    lon = c(10.25, 10.75, 11.25),
    lat = c(44.75, 45.25)
  ) |>
    dplyr::mutate(water_frac = 0.01)
  ice <- x
  sf::st_geometry(ice) <- sf::st_geometry(x) + c(20, 0)
  sf::st_crs(ice) <- 4326
  readr::write_csv(inv, file.path(root, "inventory.csv"))
  saveRDS(domain, file.path(root, "domain.rds"))
  saveRDS(water, file.path(root, "water.rds"))
  saveRDS(ice, file.path(root, "ice.rds"))
  cfg <- list(
    inventory = file.path(root, "inventory.csv"),
    domain = file.path(root, "domain.rds"),
    water = file.path(root, "water.rds"),
    ice = file.path(root, "ice.rds"),
    provenance = list(
      cohort_id = "fixture",
      domain_basis = "toy",
      inventory_basis = "toy",
      source_files = list(geometry = file.path(root, "domain.rds"))
    )
  )

  # Simulate readback mismatch after dir.create: output_dir must be removed.
  orig_read <- whep::read_reporting_support
  testthat::local_mocked_bindings(
    get_polity_geometries = function() x,
    read_reporting_support = function(x_in, role = "partition") {
      if (is.character(x_in)) {
        return(tibble::tibble(tampered = TRUE))
      }
      orig_read(x_in, role = role)
    },
    .package = "whep"
  )
  out_dir <- file.path(root, "failed_run")
  testthat::expect_error(env$.rsa_build(cfg, out_dir), "Readback")
  testthat::expect_false(dir.exists(out_dir))
})

# ---- verify_panel_model_real_data.R -----------------------------------------

testthat::test_that("verify_panel_model_real_data avoids ~/.cache and 1:0", {
  p <- normalizePath(
    .script_path("verify_panel_model_real_data.R"),
    mustWork = TRUE
  )
  lines <- readLines(p, warn = FALSE)
  testthat::expect_false(any(grepl("~/.cache/pins/url", lines, fixed = TRUE)))
  testthat::expect_false(any(grepl("1:min\\(", lines)))

  tmp <- withr::local_tempdir()
  withr::local_envvar(HOME = tmp, WHEP_PINS_CACHE_DIR = tmp)
  withr::local_dir(tmp)
  env <- new.env(parent = globalenv())
  source(p, local = env)
  testthat::expect_identical(env$.vpm_pins_dir(), tmp)

  # find_pin picks newest cached parquet by mtime, not lexicographically first.
  d_old <- file.path(tmp, "a_old")
  d_new <- file.path(tmp, "z_new")
  dir.create(d_old)
  dir.create(d_new)
  p_old <- file.path(d_old, "faostat-production.parquet")
  p_new <- file.path(d_new, "faostat-production.parquet")
  writeLines("old", p_old)
  writeLines("new", p_new)
  Sys.setFileTime(p_old, Sys.time() - 3600)
  Sys.setFileTime(p_new, Sys.time())
  testthat::expect_identical(
    env$.vpm_find_pin("faostat-production", tmp),
    p_new
  )

  # Empty CBS slice must not hit 1:0 and create NA row.
  empty_cbs <- data.table::data.table(
    area_code = integer(),
    production = numeric(),
    import = numeric()
  )
  testthat::expect_error(
    env$.vpm_slice_cbs_blocks(empty_cbs),
    "CBS"
  )
})

# ---- verify_polycell_support.R ----------------------------------------------

testthat::test_that("verify_polycell_support sources & guards empty year", {
  p <- normalizePath(
    .script_path("verify_polycell_support.R"),
    mustWork = TRUE
  )
  tmp <- withr::local_tempdir()
  withr::local_envvar(
    WHEP_LPJML_INPUT_DIR = "",
    WHEP_NATURALEARTH_DIR = ""
  )
  withr::local_dir(tmp)
  env <- new.env(parent = globalenv())
  source(p, local = env)

  withr::local_envvar(WHEP_VPS_POLITY_CODES = "   ")
  testthat::expect_null(env$.vps_codes_from_env())

  withr::local_envvar(WHEP_VPS_POLITY_CODES = "ESP-1800-2025, , FRA-1919-2025,")
  testthat::expect_identical(
    env$.vps_codes_from_env(),
    c("ESP-1800-2025", "FRA-1919-2025")
  )

  # Historical overlap with zero overlap at target year must not warn -Inf.
  polycells <- tibble::tibble(
    polycell_id = "p1",
    cell_id = "c1",
    cell_area_ha = 100,
    polity_code = "ESP-1800-2025",
    start_year = 1900L,
    end_year = 1950L,
    polity_area_ha = 120,
    land_area_ha = 100,
    inland_water_ha = 0,
    ice_area_ha = 0
  )
  attr(polycells, "overlap") <- tibble::tibble(
    cell_id = "c1",
    excess_ha = 20
  )
  testthat::expect_no_warning(
    suppressMessages(env$.vps_overlap(polycells, polycells, year = 2015L))
  )
  testthat::expect_no_warning(
    suppressMessages(env$.vps_denominator(polycells, year = 2015L))
  )
})

# ---- verify_build_production_backcast.R -------------------------------------

testthat::test_that("verify_build_production_backcast rejects vacuous empty", {
  p <- normalizePath(
    .script_path("verify_build_production_backcast.R"),
    mustWork = TRUE
  )
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp)
  testthat::local_mocked_bindings(
    build_primary_production = function(...) stop("offline guard"),
    .package = "whep"
  )
  env <- new.env(parent = globalenv())
  source(p, local = env)
  empty_post <- data.table::data.table(
    val_leg = numeric(),
    val_ssm = numeric()
  )
  testthat::expect_error(
    env$.vbpb_check_post_agreement(empty_post),
    "empty|no matched"
  )
  empty_crop <- data.table::data.table(
    ha = numeric(),
    t_ha = numeric(),
    tonnes = numeric()
  )
  testthat::expect_error(
    env$.vbpb_check_crop_conservation(empty_crop),
    "empty|no valid"
  )
})

# ---- verify_reporting_artifact.R --------------------------------------------

testthat::test_that("verify_reporting_artifact runs under test_file()", {
  testthat::skip_if_not_installed("sf")
  p <- normalizePath(
    .script_path("verify_reporting_artifact.R"),
    mustWork = TRUE
  )
  res <- testthat::test_file(p, reporter = "silent")
  df <- as.data.frame(res)
  testthat::expect_identical(sum(df$failed), 0L)
  testthat::expect_identical(sum(df$warning), 0L)
  testthat::expect_gt(sum(df$passed), 0L)
})
