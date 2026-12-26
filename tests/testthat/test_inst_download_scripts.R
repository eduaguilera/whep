# Offline regression tests for the download and fetch scripts in inst/scripts/.
#
# `^inst/scripts$` is in .Rbuildignore, so every test skips cleanly when
# running against an installed tarball instead of a source checkout.

.dl_script_path <- function(...) {
  testthat::test_path("..", "..", "inst", "scripts", ...)
}

.load_script_env <- function(...) {
  p <- .dl_script_path(...)
  testthat::skip_if_not(
    file.exists(p),
    "inst/scripts/ is excluded from built package"
  )
  env <- new.env(parent = globalenv())
  sys.source(p, envir = env)
  env
}

.make_zip <- function(zip_path, files_map) {
  testthat::skip_if_not(
    nzchar(Sys.which("zip")) && nzchar(Sys.which("unzip")),
    "zip/unzip utilities unavailable"
  )
  stage <- withr::local_tempdir()
  rel_paths <- names(files_map)
  for (rel in rel_paths) {
    full <- file.path(stage, rel)
    dir.create(dirname(full), recursive = TRUE, showWarnings = FALSE)
    writeBin(charToRaw(files_map[[rel]]), full)
  }
  dir.create(dirname(zip_path), recursive = TRUE, showWarnings = FALSE)
  status <- withr::with_dir(
    stage,
    utils::zip(zip_path, files = rel_paths, flags = "-q")
  )
  testthat::expect_identical(as.integer(status), 0L)
  zip_path
}

.make_gz <- function(gz_path, content) {
  dir.create(dirname(gz_path), recursive = TRUE, showWarnings = FALSE)
  con <- gzfile(gz_path, "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(content), con)
  gz_path
}

.write_stub_script <- function(path, lines) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, path)
  Sys.chmod(path, "0755")
  path
}

# ---- 1. Static source & syntax invariants -----------------------------------

.collect_dl_calls <- function(expr) {
  state <- new.env(parent = emptyenv())
  state$calls <- list()
  walk_ast <- function(node) {
    if (!is.call(node)) {
      return(invisible())
    }
    fn <- node[[1L]]
    is_dl <- identical(fn, as.name("download.file")) ||
      (is.call(fn) &&
        identical(fn[[1L]], as.name("::")) &&
        identical(fn[[2L]], as.name("utils")) &&
        identical(fn[[3L]], as.name("download.file")))
    if (is_dl) {
      state$calls[[length(state$calls) + 1L]] <- node
    }
    for (i in seq_along(node)) {
      walk_ast(node[[i]])
    }
  }
  for (i in seq_along(expr)) {
    walk_ast(expr[[i]])
  }
  state$calls
}

.has_fn_call <- function(expr, target_name) {
  state <- new.env(parent = emptyenv())
  state$found <- FALSE
  walk_ast <- function(node) {
    if (state$found || !is.call(node)) {
      return(invisible())
    }
    fn <- node[[1L]]
    if (
      identical(fn, as.name(target_name)) ||
        (is.call(fn) &&
          identical(fn[[1L]], as.name("::")) &&
          identical(fn[[3L]], as.name(target_name)))
    ) {
      state$found <- TRUE
      return(invisible())
    }
    for (i in seq_along(node)) {
      walk_ast(node[[i]])
    }
  }
  for (i in seq_along(expr)) {
    walk_ast(expr[[i]])
  }
  state$found
}

testthat::test_that("all R download scripts parse and avoid unsafe idioms", {
  dl_dir <- .dl_script_path("download")
  all_path <- .dl_script_path("download_all.R")
  testthat::skip_if_not(
    dir.exists(dl_dir) && file.exists(all_path),
    "inst/scripts/ is excluded from built package"
  )

  r_files <- c(
    all_path,
    sort(list.files(dl_dir, pattern = "\\.R$", full.names = TRUE))
  )
  testthat::expect_gte(length(r_files), 23L)

  for (f in r_files) {
    parsed <- parse(file = f)
    txt <- readLines(f, warn = FALSE)
    code_lines <- txt[!grepl("^\\s*#", txt)]
    code <- paste(code_lines, collapse = "\n")

    # Every download.file() call must be utils::download.file(..., mode = "wb")
    dl_calls <- .collect_dl_calls(parsed)
    for (call_node in dl_calls) {
      fn_text <- paste(deparse(call_node[[1L]]), collapse = "")
      testthat::expect_identical(
        fn_text,
        "utils::download.file",
        info = paste("Unqualified download.file() in", basename(f))
      )
      mode_arg <- call_node[["mode"]]
      testthat::expect_identical(
        mode_arg,
        "wb",
        info = paste("Missing mode = 'wb' in", basename(f))
      )
    }

    # Never hardcode personal user paths or call install.packages()
    testthat::expect_false(
      grepl("/home/|/Users/|C:\\\\\\\\", code),
      info = paste("Hardcoded user path in", basename(f))
    )
    testthat::expect_false(
      .has_fn_call(parsed, "install.packages"),
      info = paste("Runtime install.packages() in", basename(f))
    )
  }

  # download_all.R must not attach packages at top level
  testthat::expect_false(.has_fn_call(parse(file = all_path), "library"))

  # download_luh2.R must not pass ignored extra = "-k" to method = "libcurl"
  luh2_code <- paste(
    readLines(.dl_script_path("download", "download_luh2.R"), warn = FALSE),
    collapse = "\n"
  )
  testthat::expect_false(
    grepl('method\\s*=\\s*"libcurl"[^)]*extra\\s*=', luh2_code)
  )
})

# ---- 2. dest_dir validation across downloaders ------------------------------

testthat::test_that("all download entrypoints reject invalid dest_dir", {
  dl_dir <- .dl_script_path("download")
  all_path <- .dl_script_path("download_all.R")
  testthat::skip_if_not(
    dir.exists(dl_dir) && file.exists(all_path),
    "inst/scripts/ is excluded from built package"
  )

  # Map script filename -> exported function name (resolve paths before chdir)
  scripts <- sort(list.files(dl_dir, pattern = "\\.R$", full.names = TRUE))
  scripts <- normalizePath(c(all_path, scripts), mustWork = TRUE)

  # Isolate cwd and mock every network entrypoint so unpatched scripts cannot
  # pollute the repo (e.g. creating a literal "NA/" dir) or reach the network.
  withr::local_dir(withr::local_tempdir())
  net_block <- function(...) stop("mocked network call blocked")
  testthat::local_mocked_bindings(
    download.file = net_block,
    .package = "utils"
  )
  testthat::local_mocked_bindings(GET = net_block, .package = "httr")
  testthat::local_mocked_bindings(fromJSON = net_block, .package = "jsonlite")
  testthat::local_mocked_bindings(
    whep_read_file = net_block,
    read_image_gnm_runoff = net_block,
    .gnm_cached_dir = net_block,
    .package = "whep"
  )

  bad_dirs <- list(NA_character_, "", c("a", "b"), 123)
  for (f in scripts) {
    env <- new.env(parent = globalenv())
    sys.source(f, envir = env)
    fn_name <- tools::file_path_sans_ext(basename(f))
    fn <- env[[fn_name]]
    testthat::expect_true(is.function(fn), info = fn_name)
    for (bad in bad_dirs) {
      testthat::expect_error(
        fn(bad),
        "dest_dir",
        info = paste(fn_name, "with bad dest_dir:", paste(bad, collapse = ","))
      )
    }
  }
})

# ---- 3. download_all.R failure propagation & timeout preservation -----------

testthat::test_that("download_all aborts on failed child and preserves timeout", {
  all_env <- .load_script_env("download_all.R")
  root <- withr::local_tempdir()
  stub_dir <- file.path(root, "inst", "scripts", "download")
  dir.create(stub_dir, recursive = TRUE)

  # population returns FALSE; coello would write a sentinel if reached
  writeLines(
    "download_population <- function(dest_dir) invisible(FALSE)",
    file.path(stub_dir, "download_population.R")
  )
  writeLines(
    c(
      "download_coello <- function(dest_dir) {",
      '  writeLines("ran", file.path(dest_dir, "coello_ran.txt"))',
      "  invisible(TRUE)",
      "}"
    ),
    file.path(stub_dir, "download_coello.R")
  )

  out_dir <- file.path(root, "out")
  withr::local_dir(root)
  testthat::expect_error(
    all_env$download_all(out_dir, c("population", "coello")),
    "population"
  )
  testthat::expect_false(file.exists(file.path(out_dir, "coello_ran.txt")))

  # Must not lower an unlimited timeout (0) and must restore on exit
  writeLines(
    c(
      "download_coello <- function(dest_dir) {",
      '  writeLines(as.character(getOption("timeout")), file.path(dest_dir, "t.txt"))',
      "  invisible(TRUE)",
      "}"
    ),
    file.path(stub_dir, "download_coello.R")
  )
  withr::local_options(list(timeout = 0))
  all_env$download_all(out_dir, "coello")
  testthat::expect_identical(
    readLines(file.path(out_dir, "t.txt")),
    "0"
  )
  testthat::expect_identical(getOption("timeout"), 0)

  # Missing download_dir must abort loudly
  empty_wd <- withr::local_tempdir()
  testthat::expect_error(
    all_env$download_all(
      out_dir,
      "coello",
      download_dir = file.path(empty_wd, "nope")
    )
  )
})

# ---- 4. download_coello.R ---------------------------------------------------

testthat::test_that("download_coello aborts on error and writes atomically", {
  env <- .load_script_env("download", "download_coello.R")
  dest <- withr::local_tempdir()
  target <- file.path(dest, "Coello2025", "Prediction_corrected.csv")

  # Partial write + error must abort loudly and leave no file or .tmp behind
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeLines("partial", destfile)
      stop("network dropped")
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_coello(dest))
  testthat::expect_false(file.exists(target))
  testthat::expect_length(
    list.files(dirname(target), pattern = "\\.tmp$"),
    0L
  )

  # Non-zero status must also abort and leave no file behind
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeLines("corrupt", destfile)
      1L
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_coello(dest))
  testthat::expect_false(file.exists(target))

  # Zero-byte stale target must be replaced on next valid download
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  file.create(target)
  state <- new.env(parent = emptyenv())
  state$calls <- 0L
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      state$calls <- state$calls + 1L
      testthat::expect_identical(mode, "wb")
      testthat::expect_false(identical(destfile, target))
      writeLines("crop,n_rate\nwheat,100", destfile)
      0L
    },
    .package = "utils"
  )
  env$download_coello(dest)
  testthat::expect_identical(state$calls, 1L)
  testthat::expect_true(file.exists(target) && file.size(target) > 0)

  # Second run skips existing non-empty file
  env$download_coello(dest)
  testthat::expect_identical(state$calls, 1L)
})

# ---- 5. download_climate.R --------------------------------------------------

testthat::test_that("download_climate preserves CO2 on failure and gunzips atomically", {
  env <- .load_script_env("download", "download_climate.R")
  dest <- withr::local_tempdir()
  co2_path <- file.path(dest, "CO2", "co2_annmean_gl.txt")
  dir.create(dirname(co2_path), recursive = TRUE)
  writeLines("2023 421.08 0.10", co2_path)

  # Failed CO2 refetch must NOT wipe the existing valid file
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeLines("truncated", destfile)
      stop("mirror down")
    },
    .package = "utils"
  )
  res <- suppressWarnings(env$.download_co2(dest))
  testthat::expect_false(res)
  testthat::expect_true(file.exists(co2_path))
  testthat::expect_identical(readLines(co2_path), "2023 421.08 0.10")
  testthat::expect_length(
    list.files(dirname(co2_path), pattern = "\\.tmp$"),
    0L
  )

  # Corrupt .gz must not leave a truncated .nc behind
  cru_out <- file.path(dest, "CRU", "cru_ts4.09.1901.2024.tmp.dat.nc")
  dir.create(dirname(cru_out), recursive = TRUE)
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeBin(as.raw(c(0x1f, 0x8b, 0x08, 0x00, 0xff, 0xff)), destfile)
      0L
    },
    .package = "utils"
  )
  ok_bad <- suppressWarnings(
    env$.download_and_gunzip("https://example.invalid/bad.gz", cru_out, "CRU")
  )
  testthat::expect_false(ok_bad)
  testthat::expect_false(file.exists(cru_out))
  testthat::expect_length(
    list.files(dirname(cru_out), pattern = "\\.(tmp|gz)$"),
    0L
  )

  # Valid .gz unpacks atomically and deletes the .gz archive
  good_gz <- .make_gz(file.path(dest, "fixture.nc.gz"), "netcdf-payload")
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(good_gz, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  ok_good <- env$.download_and_gunzip(
    "https://example.invalid/good.gz",
    cru_out,
    "CRU"
  )
  testthat::expect_true(ok_good)
  testthat::expect_identical(readLines(cru_out, warn = FALSE), "netcdf-payload")
  testthat::expect_false(file.exists(paste0(cru_out, ".gz")))
})

# ---- 6. download_emep.R -----------------------------------------------------

testthat::test_that("download_emep cleans .part on error and checks status", {
  env <- .load_script_env("download", "download_emep.R")
  dest <- withr::local_tempdir()
  emep_dir <- file.path(dest, "EMEP")
  out_nc <- file.path(emep_dir, "EMEP01_rv5.6_year.2000met_2000emis_rep2025.nc")

  # Error leaves neither final file nor .part
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeLines("partial", destfile)
      stop("connection reset")
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_emep(dest, years = 2000L))
  testthat::expect_false(file.exists(out_nc))
  testthat::expect_length(list.files(emep_dir, pattern = "\\.part$"), 0L)

  # Non-zero status must NOT rename .part to final .nc
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeLines("corrupt", destfile)
      1L
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_emep(dest, years = 2000L))
  testthat::expect_false(file.exists(out_nc))
  testthat::expect_length(list.files(emep_dir, pattern = "\\.part$"), 0L)

  # Valid download writes via .part and renames atomically
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      testthat::expect_true(grepl("\\.part$", destfile))
      writeBin(charToRaw("nc-bytes"), destfile)
      0L
    },
    .package = "utils"
  )
  env$download_emep(dest, years = 2000L)
  testthat::expect_true(file.exists(out_nc) && file.size(out_nc) == 8)
  testthat::expect_length(list.files(emep_dir, pattern = "\\.part$"), 0L)
})

# ---- 7. download_population.R -----------------------------------------------

testthat::test_that("download_population writes atomically and rejects 0 bytes", {
  env <- .load_script_env("download", "download_population.R")
  dest <- withr::local_tempdir()
  target <- file.path(
    dest,
    "ISIMIP",
    "pop",
    "population_histsoc_30arcmin_annual_1901_2021.nc"
  )

  # 0-byte download returning 0L must be rejected as failure
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      testthat::expect_false(identical(destfile, target))
      file.create(destfile)
      0L
    },
    .package = "utils"
  )
  res_zero <- suppressWarnings(env$download_population(dest))
  testthat::expect_false(res_zero)
  testthat::expect_false(file.exists(target))
  testthat::expect_length(list.files(dirname(target), pattern = "\\.tmp$"), 0L)

  # Valid download succeeds and writes via temp file
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      testthat::expect_false(identical(destfile, target))
      writeBin(charToRaw("pop-nc"), destfile)
      0L
    },
    .package = "utils"
  )
  res_ok <- env$download_population(dest)
  testthat::expect_true(res_ok)
  testthat::expect_true(file.exists(target) && file.size(target) == 6)
})

# ---- 8. download_luh2.R -----------------------------------------------------

testthat::test_that("download_luh2 uses atomic writes and checks status", {
  env <- .load_script_env("download", "download_luh2.R")
  target_dir <- withr::local_tempdir()
  states_path <- file.path(target_dir, "states.nc")

  # Mid-download error in Zenodo fetch must not leave partial states.nc
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeBin(charToRaw("half-file"), destfile)
      stop("timeout")
    },
    .package = "utils"
  )
  testthat::expect_error(
    env$.luh2_fetch_zenodo(
      target_dir,
      "states4.nc",
      "states.nc",
      100,
      "00000000000000000000000000000000"
    )
  )
  testthat::expect_false(file.exists(states_path))
  testthat::expect_length(list.files(target_dir, pattern = "\\.tmp$"), 0L)

  # Static grid fetch must write via .tmp, check status, and reject 0 bytes
  static_path <- file.path(target_dir, "staticData_quarterdeg.nc")
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      testthat::expect_false(identical(destfile, static_path))
      1L
    },
    .package = "utils"
  )
  testthat::expect_error(env$.luh2_fetch_static_grid(target_dir))
  testthat::expect_false(file.exists(static_path))
  testthat::expect_length(list.files(target_dir, pattern = "\\.tmp$"), 0L)

  # Valid static grid fetch renames cleanly
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      testthat::expect_false(identical(destfile, static_path))
      writeBin(charToRaw("static-nc"), destfile)
      0L
    },
    .package = "utils"
  )
  env$.luh2_fetch_static_grid(target_dir)
  testthat::expect_true(file.exists(static_path) && file.size(static_path) == 9)
})

# ---- 9. download_glw3.R -----------------------------------------------------

testthat::test_that("download_glw3 writes atomically and cleans up on error", {
  env <- .load_script_env("download", "download_glw3.R")
  target_dir <- withr::local_tempdir()
  expected <- env$.glw3_checksums()
  row <- expected[expected$glw_code == "Bf" & expected$variant == "Da", ]
  listing <- data.frame(
    filename = "5_Bf_2010_Da.tif",
    file_id = 999L,
    md5 = row$md5[[1L]],
    stringsAsFactors = FALSE
  )
  out_tif <- file.path(target_dir, "5_Bf_2010_Da.tif")

  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeBin(charToRaw("partial-tif"), destfile)
      stop("reset by peer")
    },
    .package = "utils"
  )
  testthat::expect_error(
    env$.glw3_download_one("Bf", "Da", listing, target_dir)
  )
  testthat::expect_false(file.exists(out_tif))
  testthat::expect_length(list.files(target_dir, pattern = "\\.tmp$"), 0L)
})

# ---- 10. download_nass.R ----------------------------------------------------

testthat::test_that("download_nass writes atomically and handles status", {
  env <- .load_script_env("download", "download_nass.R")
  target_dir <- withr::local_tempdir()
  listing <- c("qs.crops_20260902.txt.gz")
  out_gz <- file.path(target_dir, "qs.crops_20260902.txt.gz")

  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeBin(charToRaw("partial-nass"), destfile)
      stop("dropped")
    },
    .package = "utils"
  )
  testthat::expect_error(
    env$.nass_download_domain("crops", listing, target_dir)
  )
  testthat::expect_false(file.exists(out_gz))
  testthat::expect_length(list.files(target_dir, pattern = "\\.tmp$"), 0L)

  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      testthat::expect_false(identical(destfile, out_gz))
      writeBin(charToRaw("valid-nass"), destfile)
      0L
    },
    .package = "utils"
  )
  env$.nass_download_domain("crops", listing, target_dir)
  testthat::expect_true(file.exists(out_gz) && file.size(out_gz) == 10)
})

# ---- 11. download_spam.R ----------------------------------------------------

testthat::test_that("download_spam preserves unlimited timeout and writes atomically", {
  env <- .load_script_env("download", "download_spam.R")
  target_dir <- withr::local_tempdir()
  zip_name <- "spam2010v2r0_global_harv_area.csv.zip"
  zip_path <- file.path(target_dir, zip_name)

  # Must NOT lower options(timeout = 0) to 600, and must not leave partial zip
  state <- new.env(parent = emptyenv())
  state$seen_timeout <- NA_real_
  withr::local_options(list(timeout = 0))
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      state$seen_timeout <- getOption("timeout")
      writeBin(charToRaw("partial"), destfile)
      stop("dropped")
    },
    .package = "utils"
  )
  testthat::expect_error(
    env$.spam_dl_fetch_zip(target_dir, zip_name, 100, "abc", 1L)
  )
  testthat::expect_identical(state$seen_timeout, 0)
  testthat::expect_identical(getOption("timeout"), 0)
  testthat::expect_false(file.exists(zip_path))
  testthat::expect_length(list.files(target_dir, pattern = "\\.tmp$"), 0L)
})

# ---- 12. download_hyde.R ----------------------------------------------------

testthat::test_that("download_hyde handles atomic writes and corrupt zips", {
  env <- .load_script_env("download", "download_hyde.R")
  hyde_dir <- withr::local_tempdir()
  entry <- list(id = 1L, name = "HYDE3_2_1-baseline.zip")
  out_zip <- file.path(hyde_dir, entry$name)

  # Error during download leaves no partial file
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeBin(charToRaw("half-5gb"), destfile)
      stop("dropped")
    },
    .package = "utils"
  )
  testthat::expect_error(env$.hyde_download_file(entry, hyde_dir, 60))
  testthat::expect_false(file.exists(out_zip))
  testthat::expect_length(list.files(hyde_dir, pattern = "\\.tmp$"), 0L)

  # .hyde_zip_complete() returns FALSE on a corrupt zip instead of erroring
  bad_zip <- file.path(hyde_dir, "2010AD_pop.zip")
  writeBin(charToRaw("not a zip"), bad_zip)
  testthat::expect_false(env$.hyde_zip_complete(bad_zip, "2010"))

  # .hyde_count_members() aborts cleanly when unzip fails on a corrupt archive
  testthat::skip_if_not(nzchar(Sys.which("unzip")), "unzip unavailable")
  testthat::expect_error(
    env$.hyde_count_members(bad_zip, unname(Sys.which("unzip")), NULL)
  )
})

# ---- 13. download_hwsd.R ----------------------------------------------------

testthat::test_that("download_hwsd does not clobber HWSD2.sqlite and writes atomically", {
  env <- .load_script_env("download", "download_hwsd.R")
  dest <- withr::local_tempdir()
  hwsd_dir <- file.path(dest, "HWSD")
  dir.create(hwsd_dir, recursive = TRUE)

  # Pre-existing HWSD2.sqlite and hwsd_data.csv (so only raster runs)
  sqlite_path <- file.path(hwsd_dir, "HWSD2.sqlite")
  csv_path <- file.path(hwsd_dir, "hwsd_data.csv")
  writeBin(charToRaw("sqlite-bytes"), sqlite_path)
  writeLines("mu_global\n1", csv_path)

  fixture_zip <- .make_zip(
    file.path(dest, "hwsd_fixture.zip"),
    list("HWSD2.bil" = "bil-data", "HWSD2.hdr" = "hdr-data")
  )
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(fixture_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  env$download_hwsd(dest)
  testthat::expect_true(file.exists(file.path(hwsd_dir, "hwsd.bil")))
  testthat::expect_true(file.exists(file.path(hwsd_dir, "hwsd.hdr")))
  # HWSD2.sqlite must NOT have been renamed to hwsd.sqlite!
  testthat::expect_true(file.exists(sqlite_path))
  testthat::expect_false(file.exists(file.path(hwsd_dir, "hwsd.sqlite")))

  # Failed download must not leave a partial zip behind
  dest2 <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      writeBin(charToRaw("partial-zip"), destfile)
      1L
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_hwsd(dest2))
  testthat::expect_false(
    file.exists(file.path(dest2, "HWSD", "HWSD2_RASTER.zip"))
  )
})

# ---- 14. download_hydrology.R -----------------------------------------------

testthat::test_that("download_hydrology restores timeout and checks GLWD tifs", {
  env <- .load_script_env("download", "download_hydrology.R")
  dest <- withr::local_tempdir()
  good_zip <- .make_zip(
    file.path(dest, "glwd_good.zip"),
    list("GLWD_v2_classes.tif" = "tif-bytes")
  )

  withr::local_options(list(timeout = 123))
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      if (grepl("DRT", url, fixed = TRUE)) {
        writeLines("ncols 1", destfile)
      } else {
        file.copy(good_zip, destfile, overwrite = TRUE)
      }
      0L
    },
    .package = "utils"
  )
  env$download_hydrology(dest)
  # Timeout option must be restored, not leaked at 3600
  testthat::expect_identical(getOption("timeout"), 123)
  testthat::expect_true(
    file.exists(file.path(dest, "DRT", "DRT_half_FDR_globe.asc"))
  )
  testthat::expect_true(
    file.exists(file.path(dest, "GLWD", "GLWD_v2", "GLWD_v2_classes.tif"))
  )

  # Zip with zero .tif files must abort and leave no empty GLWD_v2 dir
  dest2 <- withr::local_tempdir()
  empty_zip <- .make_zip(
    file.path(dest2, "glwd_empty.zip"),
    list("README.txt" = "no tifs here")
  )
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      if (grepl("DRT", url, fixed = TRUE)) {
        writeLines("ncols 1", destfile)
      } else {
        file.copy(empty_zip, destfile, overwrite = TRUE)
      }
      0L
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_hydrology(dest2))
  testthat::expect_false(dir.exists(file.path(dest2, "GLWD", "GLWD_v2")))
})

# ---- 15. download_earthstat_fertilizer.R ------------------------------------

testthat::test_that("download_earthstat_fertilizer creates dest_dir and verifies tifs", {
  env <- .load_script_env("download", "download_earthstat_fertilizer.R")
  root <- withr::local_tempdir()
  dest <- file.path(root, "new_sub", "data")

  # Empty zip (no .tif) must abort cleanly even on non-existent dest_dir
  bad_zip <- .make_zip(
    file.path(root, "bad_fert.zip"),
    list("FertilizerCropSpecific_Geotiff/readme.txt" = "empty")
  )
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(bad_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_earthstat_fertilizer(dest))
  testthat::expect_false(
    dir.exists(file.path(dest, "EarthStat - Crop Specific Fertilizers"))
  )

  # Valid zip creates dest_dir, extracts, and renames atomically
  good_zip <- .make_zip(
    file.path(root, "good_fert.zip"),
    list("FertilizerCropSpecific_Geotiff/wheat/wheat_n.tif" = "tif")
  )
  dest_ok <- file.path(root, "fresh_ok")
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(good_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  env$download_earthstat_fertilizer(dest_ok)
  testthat::expect_true(file.exists(file.path(
    dest_ok,
    "EarthStat - Crop Specific Fertilizers",
    "wheat",
    "wheat_n.tif"
  )))
})

# ---- 16. download_monfreda.R ------------------------------------------------

testthat::test_that("download_monfreda creates dest_dir and does not skip empty dir", {
  env <- .load_script_env("download", "download_monfreda.R")
  root <- withr::local_tempdir()
  dest <- file.path(root, "uncreated_dest")

  good_zip <- .make_zip(
    file.path(root, "monfreda.zip"),
    list(
      "HarvestedAreaYield175Crops_Geotiff/GeoTiff/wheat/wheat_yld.tif" = "tif"
    )
  )
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(good_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  suppressMessages(env$download_monfreda(dest))
  testthat::expect_true(file.exists(file.path(
    dest,
    "HarvestedAreaYield175Crops_Geotiff",
    "GeoTiff",
    "wheat",
    "wheat_yld.tif"
  )))

  # Empty target_dir when crosswalk is unavailable must NOT skip download
  dest2 <- withr::local_tempdir()
  empty_target <- file.path(
    dest2,
    "HarvestedAreaYield175Crops_Geotiff",
    "GeoTiff"
  )
  dir.create(empty_target, recursive = TRUE)
  env2 <- .load_script_env("download", "download_monfreda.R")
  env2$.monfreda_expected_crops <- function() character()
  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      state$called <- TRUE
      file.copy(good_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  env2$download_monfreda(dest2)
  testthat::expect_true(state$called)
})

# ---- 17. download_elevation.R & download_naturalearth.R ---------------------

testthat::test_that("download_elevation and download_naturalearth verify extraction", {
  elev_env <- .load_script_env("download", "download_elevation.R")
  ne_env <- .load_script_env("download", "download_naturalearth.R")
  root <- withr::local_tempdir()

  bad_zip <- .make_zip(
    file.path(root, "wrong.zip"),
    list("unexpected.txt" = "wrong content")
  )
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(bad_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  testthat::expect_error(elev_env$download_elevation(file.path(root, "e1")))
  testthat::expect_error(ne_env$download_naturalearth(file.path(root, "n1")))

  # Valid elevation zip extracts cleanly and removes zip
  good_elev <- .make_zip(
    file.path(root, "elev.zip"),
    list("wc2.1_10m_elev.tif" = "elev-tif")
  )
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(good_elev, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  e2 <- file.path(root, "e2")
  elev_env$download_elevation(e2)
  testthat::expect_true(
    file.exists(file.path(e2, "WorldClim", "elevation", "wc2.1_10m_elev.tif"))
  )
})

# ---- 18. download_mirca.R ---------------------------------------------------

testthat::test_that("download_mirca cleans staging dir on invalid archive", {
  env <- .load_script_env("download", "download_mirca.R")
  root <- withr::local_tempdir()
  dest <- file.path(root, "mirca_dest")
  bad_zip <- .make_zip(
    file.path(root, "mirca_bad.zip"),
    list("readme.txt" = "no flt.gz files")
  )

  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(bad_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_mirca(dest), "No MIRCA")
  testthat::expect_false(dir.exists(file.path(dest, "mirca_tmp")))
})

# ---- 19. download_nitrogen.R ------------------------------------------------

testthat::test_that("download_nitrogen works standalone and verifies extraction", {
  env <- .load_script_env("download", "download_nitrogen.R")
  root <- withr::local_tempdir()
  nhx_zip <- .make_zip(
    file.path(root, "nhx.zip"),
    list("ndep_nhx.nc" = "nhx-bytes")
  )
  noy_zip <- .make_zip(
    file.path(root, "noy.zip"),
    list("ndep_noy.nc" = "noy-bytes")
  )

  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      if (grepl("ndep_nhx", url, fixed = TRUE)) {
        file.copy(nhx_zip, destfile, overwrite = TRUE)
      } else if (grepl("ndep_noy", url, fixed = TRUE)) {
        file.copy(noy_zip, destfile, overwrite = TRUE)
      } else {
        writeLines("crop,n\nwheat,50", destfile)
      }
      0L
    },
    .package = "utils"
  )

  # Standalone run (without download_coello pre-loaded in env) must succeed
  dest <- file.path(root, "n_out")
  withr::with_dir(
    .dl_script_path("..", ".."),
    env$download_nitrogen(dest)
  )
  testthat::expect_true(file.exists(file.path(dest, "HaNi", "ndep_nhx.nc")))
  testthat::expect_true(file.exists(file.path(dest, "HaNi", "ndep_noy.nc")))
  testthat::expect_true(
    file.exists(file.path(dest, "Coello2025", "Prediction_corrected.csv"))
  )

  # Archive missing expected .nc must abort
  bad_zip <- .make_zip(
    file.path(root, "bad_hani.zip"),
    list("wrong.nc" = "nope")
  )
  dest2 <- file.path(root, "n_bad")
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) {
      file.copy(bad_zip, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  testthat::expect_error(env$download_nitrogen(dest2))
  testthat::expect_false(file.exists(file.path(dest2, "HaNi", "ndep_nhx.nc")))
})

# ---- 20. download_fishstat.R & download_fishstat_production.R ---------------

testthat::test_that("fishstat downloaders check status and extract atomically", {
  fs_env <- .load_script_env("download", "download_fishstat.R")
  fsp_env <- .load_script_env("download", "download_fishstat_production.R")
  root <- withr::local_tempdir()

  # Non-zero download.file status must fail with download error, not MD5 NA
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, mode = "w", ...) 1L,
    .package = "utils"
  )
  testthat::expect_error(
    fs_env$download_fishstat(file.path(root, "fs1")),
    "download|Download|status"
  )
  testthat::expect_error(
    fsp_env$download_fishstat_production(file.path(root, "fsp1")),
    "download|Download|status"
  )

  # overwrite = TRUE must preserve existing output_dir if unzip fails midway
  existing_out <- file.path(root, "fsp2", "FISHSTAT_PROD")
  dir.create(existing_out, recursive = TRUE)
  writeLines("keep-me", file.path(existing_out, "sentinel.txt"))

  req_files <- c(
    "Global_production_quantity.csv",
    "CL_FI_SPECIES_GROUPS.csv",
    "CL_FI_COUNTRY_GROUPS.csv",
    "CL_FI_PRODUCTION_SOURCE_DET.csv",
    "CL_FI_SYMBOL_SDMX.csv",
    "FSJ_UNIT.csv",
    "ReadMe.txt",
    "ISSCAAP.pdf",
    "META_GLOBAL_PRODUCTION_EN.pdf",
    "NOTES_CAPTURE_COUNTRY_En.html",
    "NOTES_AQUACULTURE_COUNTRY_En.html"
  )
  file_map <- stats::setNames(
    as.list(rep("stub", length(req_files))),
    req_files
  )
  ok_zip <- .make_zip(file.path(root, "fsp_ok.zip"), file_map)
  ok_md5 <- unname(tools::md5sum(ok_zip))

  orig_unzip <- utils::unzip
  testthat::local_mocked_bindings(
    unzip = function(zipfile, files = NULL, list = FALSE, exdir = ".", ...) {
      if (isTRUE(list)) {
        return(orig_unzip(zipfile, list = TRUE))
      }
      stop("disk full during unzip")
    },
    .package = "utils"
  )
  testthat::expect_error(
    fsp_env$.fsp_extract_archive(
      ok_zip,
      existing_out,
      ok_md5,
      overwrite = TRUE
    ),
    "disk full"
  )
  testthat::expect_true(file.exists(file.path(existing_out, "sentinel.txt")))
})

# ---- 21. download_global_dams.R & download_west_manure.R --------------------

testthat::test_that("download_global_dams matches shapefile basenames strictly", {
  env <- .load_script_env("download", "download_global_dams.R")
  root <- withr::local_tempdir()
  pin_dir <- file.path(root, "pin")
  dir.create(pin_dir, recursive = TRUE)
  extracted <- file.path(
    pin_dir,
    c(
      "GRanD_dams_v1_1.shp",
      "GRanD_dams_v1_1.dbf",
      "other_GRanD_dams_v1_1.txt"
    )
  )
  for (f in extracted) {
    writeLines("data", f)
  }

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, type = NULL, ...) extracted,
    .package = "whep"
  )
  dest <- file.path(root, "dams_out")
  env$download_global_dams(dest)
  out_files <- list.files(file.path(dest, "GIS", "Global dams"))
  testthat::expect_setequal(
    out_files,
    c("GRanD_dams_v1_1.shp", "GRanD_dams_v1_1.dbf")
  )
})

testthat::test_that("download_west_manure checks both N and P and finds root", {
  env <- .load_script_env("download", "download_west_manure.R")
  root <- withr::local_tempdir()
  dest <- file.path(root, "west_out")
  n_dir <- file.path(dest, "Manure_Westetal2014", "N")
  dir.create(n_dir, recursive = TRUE)
  for (i in seq_len(175L)) {
    writeLines("n", file.path(n_dir, sprintf("crop_%03d.nc", i)))
  }

  # Create a fake pin extraction with both N/ and P/
  pin_root <- file.path(root, "pin_manure")
  dir.create(file.path(pin_root, "N"), recursive = TRUE)
  dir.create(file.path(pin_root, "P"), recursive = TRUE)
  p_file <- file.path(pin_root, "P", "crop_001.nc")
  n_file <- file.path(pin_root, "N", "crop_001.nc")
  writeLines("p", p_file)
  writeLines("n", n_file)

  state <- new.env(parent = emptyenv())
  state$fetched <- FALSE
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, type = NULL, ...) {
      state$fetched <- TRUE
      c(n_file, p_file)
    },
    .package = "whep"
  )

  # P/ is missing so downloader MUST NOT skip even though N/ has 175 files
  env$download_west_manure(dest)
  testthat::expect_true(state$fetched)
  testthat::expect_true(
    file.exists(file.path(dest, "Manure_Westetal2014", "P", "crop_001.nc"))
  )

  # .find_manure_root() must not climb too high on a path ending in "/N"
  testthat::expect_identical(
    env$.find_manure_root(c(file.path(pin_root, "N"))),
    pin_root
  )
})

# ---- 22. Python ERA5 fetch scripts ------------------------------------------

testthat::test_that("fetch_era5 scripts validate CLI args and write atomically", {
  rad_py <- .dl_script_path("fetch_era5_radiation.py")
  wind_py <- .dl_script_path("fetch_era5_wind.py")
  testthat::skip_if_not(
    file.exists(rad_py) && file.exists(wind_py),
    "inst/scripts/ is excluded from built package"
  )
  py <- unname(Sys.which("python3"))
  testthat::skip_if_not(nzchar(py), "python3 unavailable")

  # Syntax compiles cleanly (compile into tempdir to avoid __pycache__ in repo)
  td <- withr::local_tempdir()
  compile_py <- file.path(td, "compile_check.py")
  writeLines(
    "import py_compile, sys; py_compile.compile(sys.argv[1], cfile=sys.argv[2], doraise=True)",
    compile_py
  )
  for (script in c(rad_py, wind_py)) {
    pyc <- file.path(td, paste0(basename(script), "c"))
    rc <- system2(
      py,
      c("-B", shQuote(compile_py), shQuote(script), shQuote(pyc))
    )
    testthat::expect_identical(as.integer(rc), 0L, info = basename(script))
  }

  # Invalid CLI ranges must fail fast BEFORE opening GCS (sentinel exit 99)
  py_driver <- file.path(td, "test_era5_cli.py")
  writeLines(
    c(
      "import importlib.util, sys, types",
      "def reached_gcs(*a, **kw):",
      "    sys.exit(99)",
      "for mod in ('fsspec', 'zarr', 'netCDF4', 'numpy'):",
      "    if mod not in sys.modules:",
      "        m = types.ModuleType(mod)",
      "        if mod == 'netCDF4': m.Dataset = object",
      "        if mod == 'fsspec': m.get_mapper = reached_gcs",
      "        sys.modules[mod] = m",
      "def run(path, argv):",
      "    spec = importlib.util.spec_from_file_location('mod', path)",
      "    mod = importlib.util.module_from_spec(spec)",
      "    spec.loader.exec_module(mod)",
      "    sys.argv = [path] + argv",
      "    try:",
      "        return mod.main()",
      "    except SystemExit as e:",
      "        return int(e.code) if isinstance(e.code, int) else 1",
      "sys.exit(run(sys.argv[1], sys.argv[2:]))"
    ),
    py_driver
  )

  # Inverted years, day-step <= 0, workers <= 0 must exit non-zero before GCS
  bad_cases <- list(
    c(
      rad_py,
      "--var",
      "rsds",
      "--start-year",
      "2023",
      "--end-year",
      "2020",
      "--out",
      file.path(td, "a.nc")
    ),
    c(
      rad_py,
      "--var",
      "rsds",
      "--day-step",
      "0",
      "--out",
      file.path(td, "b.nc")
    ),
    c(
      rad_py,
      "--var",
      "rsds",
      "--workers",
      "0",
      "--out",
      file.path(td, "c.nc")
    ),
    c(
      wind_py,
      "--start-year",
      "2023",
      "--end-year",
      "2020",
      "--out",
      file.path(td, "d.nc")
    ),
    c(wind_py, "--workers", "0", "--out", file.path(td, "e.nc"))
  )
  for (case_args in bad_cases) {
    rc <- as.integer(
      system2(
        py,
        c("-B", shQuote(py_driver), shQuote(case_args)),
        stdout = FALSE,
        stderr = FALSE
      )
    )
    testthat::expect_true(
      rc != 0L && rc != 99L,
      info = paste("rc =", rc, "for", paste(case_args, collapse = " "))
    )
  }

  # Atomic NetCDF write creates parent dirs and leaves no partial file on error
  probe_py <- file.path(td, "probe_nc.py")
  writeLines("import numpy, netCDF4", probe_py)
  has_nc <- system2(
    py,
    c("-B", shQuote(probe_py)),
    stdout = FALSE,
    stderr = FALSE
  )
  testthat::skip_if_not(
    identical(as.integer(has_nc), 0L),
    "numpy/netCDF4 not installed in python3"
  )

  nc_driver <- file.path(td, "test_era5_nc.py")
  writeLines(
    c(
      "import importlib.util, os, sys, types",
      "import numpy as np",
      "for mod in ('fsspec', 'zarr'):",
      "    if mod not in sys.modules:",
      "        sys.modules[mod] = types.ModuleType(mod)",
      "def load(path):",
      "    spec = importlib.util.spec_from_file_location('m', path)",
      "    m = importlib.util.module_from_spec(spec)",
      "    spec.loader.exec_module(m)",
      "    return m",
      "rad = load(sys.argv[1])",
      "wind = load(sys.argv[2])",
      "base = sys.argv[3]",
      "lat = np.array([10.0, 20.0], dtype=np.float64)",
      "lon = np.array([0.0, 1.0], dtype=np.float64)",
      "data = np.ones((1, 2, 2), dtype=np.float32)",
      "rad_out = os.path.join(base, 'nested_r', 'rad.nc')",
      "rad.write_netcdf(rad_out, [(2020, 1)], data, lat, lon, 'rsds', 'SW', 5)",
      "assert os.path.exists(rad_out)",
      "assert not [f for f in os.listdir(os.path.dirname(rad_out)) if '.tmp' in f]",
      "wind_out = os.path.join(base, 'nested_w', 'wind.nc')",
      "wind.write_netcdf(wind_out, [(2020, 1)], data, lat, lon)",
      "assert os.path.exists(wind_out)",
      "assert not [f for f in os.listdir(os.path.dirname(wind_out)) if '.tmp' in f]",
      "# Bad data shape raises during write and must leave neither target nor .tmp",
      "bad_out = os.path.join(base, 'nested_bad', 'fail.nc')",
      "try:",
      "    wind.write_netcdf(bad_out, [(2020, 1)], np.ones((2, 2, 2), dtype=np.float32), lat, lon)",
      "    sys.exit(2)",
      "except Exception:",
      "    pass",
      "assert not os.path.exists(bad_out)",
      "assert not [f for f in os.listdir(os.path.dirname(bad_out)) if '.tmp' in f]"
    ),
    nc_driver
  )
  rc_nc <- system2(
    py,
    c("-B", shQuote(nc_driver), shQuote(rad_py), shQuote(wind_py), shQuote(td))
  )
  testthat::expect_identical(as.integer(rc_nc), 0L)
})

# ---- 23. Shell ISIMIP fetch scripts -----------------------------------------

testthat::test_that("fetch_isimip shell scripts handle spaces, atomicity, and failures", {
  testthat::skip_on_os("windows")
  rad_sh <- .dl_script_path("fetch_isimip_radiation.sh")
  wind_sh <- .dl_script_path("fetch_isimip_wind.sh")
  testthat::skip_if_not(
    file.exists(rad_sh) && file.exists(wind_sh),
    "inst/scripts/ is excluded from built package"
  )
  bash <- unname(Sys.which("bash"))
  testthat::skip_if_not(nzchar(bash), "bash unavailable")

  # Syntax check + set -euo pipefail check
  for (sh in c(rad_sh, wind_sh)) {
    testthat::expect_identical(as.integer(system2(bash, c("-n", sh))), 0L)
    txt <- paste(readLines(sh, warn = FALSE), collapse = "\n")
    testthat::expect_true(
      grepl("set -euo pipefail", txt, fixed = TRUE),
      info = paste("Missing set -euo pipefail in", basename(sh))
    )
  }

  # Build fake curl and cdo stubs in a temp bin directory
  td <- withr::local_tempdir()
  bin_dir <- file.path(td, "bin")
  dir.create(bin_dir)

  .write_stub_script(
    file.path(bin_dir, "curl"),
    c(
      "#!/usr/bin/env bash",
      "set -euo pipefail",
      'out=""',
      'url=""',
      'while [ "$#" -gt 0 ]; do',
      '  case "$1" in',
      '    -o) out="$2"; shift 2 ;;',
      "    --max-time) shift 2 ;;",
      "    -*) shift ;;",
      '    *) url="$1"; shift ;;',
      "  esac",
      "done",
      'if [ -n "${MOCK_FAIL_PATTERN:-}" ] && [[ "$url" == *"$MOCK_FAIL_PATTERN"* ]]; then',
      '  printf "partial" >"$out"',
      "  exit 22",
      "fi",
      'printf "daily:%s\n" "$url" >"$out"'
    )
  )

  .write_stub_script(
    file.path(bin_dir, "cdo"),
    c(
      "#!/usr/bin/env bash",
      "set -euo pipefail",
      'if [ "${1:-}" = "-s" ]; then shift; fi',
      'if [ "${1:-}" = "-O" ]; then shift; fi',
      'op="${1:-}"',
      'case "$op" in',
      "  ntime)",
      '    if [ -n "${MOCK_NTIME:-}" ]; then echo "$MOCK_NTIME"; else wc -l <"$2" | tr -d " "; fi',
      "    ;;",
      "  monmean)",
      '    in_f="$2"; out_f="$3"',
      '    if [ -n "${MOCK_CDO_FAIL:-}" ] && [[ "$in_f" == *"$MOCK_CDO_FAIL"* ]]; then',
      '      printf "partial-monthly\n" >"$out_f"',
      "      exit 1",
      "    fi",
      '    printf "monthly:%s\n" "$(basename "$in_f")" >"$out_f"',
      "    ;;",
      "  -chname,*)",
      '    in_f="$4"; out_f="$5"',
      '    printf "tail:%s\n" "$(basename "$in_f")" >"$out_f"',
      "    ;;",
      "  mergetime)",
      "    shift",
      '    args=("$@")',
      '    n="${#args[@]}"',
      '    out_f="${args[$((n - 1))]}"',
      '    : >"$out_f"',
      "    for ((i = 0; i < n - 1; i++)); do",
      '      [ -f "${args[$i]}" ] || { echo "missing ${args[$i]}" >&2; exit 2; }',
      '      cat "${args[$i]}" >>"$out_f"',
      "    done",
      "    ;;",
      "  *)",
      '    echo "unexpected cdo op: $op" >&2; exit 3 ;;',
      "esac"
    )
  )

  stub_path <- paste(bin_dir, Sys.getenv("PATH"), sep = ":")

  # Case A: Destination path with SPACES succeeds cleanly for both scripts
  rad_dest <- file.path(td, "path with spaces", "rad")
  rc_rad_ok <- withr::with_envvar(
    c(PATH = stub_path, MOCK_NTIME = "1428"),
    system2(bash, c(shQuote(rad_sh), shQuote(rad_dest)))
  )
  testthat::expect_identical(as.integer(rc_rad_ok), 0L)
  testthat::expect_true(
    file.exists(file.path(
      rad_dest,
      "rsds_gswp3-w5e5_obsclim_1901_2019_monthly.nc"
    ))
  )
  testthat::expect_true(
    file.exists(file.path(
      rad_dest,
      "rlds_gswp3-w5e5_obsclim_1901_2019_monthly.nc"
    ))
  )

  wind_dest <- file.path(td, "path with spaces", "wind")
  rc_wind_ok <- withr::with_envvar(
    c(PATH = stub_path, MOCK_NTIME = "1428"),
    system2(bash, c(shQuote(wind_sh), shQuote(wind_dest)))
  )
  testthat::expect_identical(as.integer(rc_wind_ok), 0L)
  testthat::expect_true(
    file.exists(file.path(wind_dest, "wind_gswp3-w5e5_1901_2019_monthly.nc"))
  )

  # Case B: Missing chunk (download failure) must exit non-zero and not write target
  rad_fail <- file.path(td, "rad_fail")
  rc_rad_fail <- withr::with_envvar(
    c(PATH = stub_path, MOCK_FAIL_PATTERN = "1951_1960", MOCK_NTIME = "1308"),
    system2(bash, c(shQuote(rad_sh), shQuote(rad_fail)))
  )
  testthat::expect_false(identical(as.integer(rc_rad_fail), 0L))
  testthat::expect_false(
    file.exists(file.path(
      rad_fail,
      "rsds_gswp3-w5e5_obsclim_1901_2019_monthly.nc"
    ))
  )

  wind_fail <- file.path(td, "wind_fail")
  rc_wind_fail <- withr::with_envvar(
    c(PATH = stub_path, MOCK_FAIL_PATTERN = "1951_1960", MOCK_NTIME = "1308"),
    system2(bash, c(shQuote(wind_sh), shQuote(wind_fail)))
  )
  testthat::expect_false(identical(as.integer(rc_wind_fail), 0L))
  testthat::expect_false(
    file.exists(file.path(wind_fail, "wind_gswp3-w5e5_1901_2019_monthly.nc"))
  )

  # Case C: Mid-write cdo monmean failure leaves no corrupt monthly chunk
  wind_cdo_fail <- file.path(td, "wind_cdo_fail")
  rc_cdo_fail <- withr::with_envvar(
    c(PATH = stub_path, MOCK_CDO_FAIL = "1951_1960", MOCK_NTIME = "1308"),
    system2(bash, c(shQuote(wind_sh), shQuote(wind_cdo_fail)))
  )
  testthat::expect_false(identical(as.integer(rc_cdo_fail), 0L))
  testthat::expect_false(
    file.exists(file.path(wind_cdo_fail, ".work", "wind_monthly_1951_1960.nc"))
  )
})
