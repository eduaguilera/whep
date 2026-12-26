testthat::test_that("read_critical_n parses an ESRI grid at cell centres", {
  tmp <- withr::local_tempdir()
  .critical_n_write_asc(tmp)
  out <- whep::read_critical_n("critical_n_surplus", dir = tmp)
  testthat::expect_named(
    out,
    c(
      "lon",
      "lat",
      "value",
      "critical_var",
      "critical_threshold",
      "critical_land_use",
      "critical_year",
      "critical_source",
      "cell_id",
      "source_row",
      "source_col",
      "source_area_ha",
      "image_region",
      "critical_source_doi",
      "critical_source_version",
      "archive_md5",
      "method_critical_n"
    )
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(unique(out$method_critical_n), "archive")
  # 6 cells minus the one NODATA cell.
  testthat::expect_equal(nrow(out), 5L)
  # Row 1 (north) has lat 0.75 with the two non-NODATA values.
  north <- out[out$lat == 0.75, ]
  testthat::expect_equal(sort(north$value), c(10, 20))
  # Cell centre of the north-west cell: lon 0.25, lat 0.75.
  first <- out[out$lon == 0.25 & out$lat == 0.75, ]
  testthat::expect_equal(first$value, 10)
  # South row lat 0.25 keeps all three values.
  testthat::expect_equal(sort(out$value[out$lat == 0.25]), c(40, 50, 60))
  # NODATA (-9999) cells are dropped.
  testthat::expect_false(any(out$value == -9999))
})

testthat::test_that("critical layers carry source land, IMAGE, and integer keys", {
  testthat::skip_if_not_installed("pointblank")
  tmp <- withr::local_tempdir()
  .critical_n_write_asc(tmp)
  out <- whep::read_critical_n("critical_n_surplus", dir = tmp)
  pointblank::expect_col_exists(
    out,
    c("cell_id", "source_row", "source_col", "source_area_ha", "image_region")
  )
  first <- dplyr::filter(out, .data$lon == 0.25, .data$lat == 0.75)
  testthat::expect_equal(first$source_area_ha, 110)
  testthat::expect_equal(first$image_region, 1L)
  testthat::expect_equal(first$cell_id, (178L * 720L) + 361L)
  testthat::expect_equal(nrow(dplyr::distinct(out, .data$cell_id)), nrow(out))
})

testthat::test_that("source manifest pins every grid-boundary raster", {
  testthat::skip_if_not_installed("pointblank")
  manifest <- whep:::.critn_manifest()
  pointblank::expect_col_exists(
    manifest,
    c("relative_path", "bytes", "md5", "sha256")
  )
  # 24 deposited surfaces plus the 44 inputs calculate_critical_n() reads,
  # which include the three support rasters of the grid boundary (#1291).
  testthat::expect_equal(nrow(manifest), 68L)
  testthat::expect_equal(length(unique(manifest$relative_path)), 68L)
  testthat::expect_true(all(grepl("^[0-9a-f]{64}$", manifest$sha256)))
  testthat::expect_setequal(
    manifest$relative_path[grepl("^Input_files", manifest$relative_path)],
    file.path(
      "Input_files",
      paste0(whep:::.critn_input_specs()$file, ".asc")
    )
  )
  testthat::expect_true(all(
    c(
      "Input_files/a_crop.asc",
      "Input_files/a_gr_int.asc",
      "Input_files/image_region28.asc"
    ) %in%
      manifest$relative_path
  ))
})

testthat::test_that("selected source rasters fail closed on content drift", {
  tmp <- withr::local_tempdir()
  .critical_n_write_asc(tmp)
  paths <- whep:::.critn_selected_paths(
    "critical_n_surplus",
    "mi",
    "all"
  )
  root <- file.path(tmp, "extracted", whep:::.critn_archive_root())
  files <- file.path(root, paths)
  manifest <- tibble::tibble(
    relative_path = paths,
    bytes = as.numeric(file.info(files)$size),
    md5 = unname(tools::md5sum(files)),
    sha256 = unname(tools::sha256sum(files))
  )
  testthat::local_mocked_bindings(
    .critn_manifest = function() manifest
  )
  testthat::expect_invisible(whep:::.critn_verify_selected(
    tmp,
    "critical_n_surplus",
    "mi",
    "all"
  ))
  write("tamper", files[[1L]], append = TRUE)
  testthat::expect_error(
    whep:::.critn_verify_selected(
      tmp,
      "critical_n_surplus",
      "mi",
      "all"
    ),
    "failed content verification"
  )
})

testthat::test_that("read_critical_n(example = TRUE) returns lon/lat/value", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_critical_n(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "value", "critical_var", "critical_land_use")
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_gt(nrow(out), 0L)
})

testthat::test_that("read_critical_n(data=) bypasses the file read", {
  testthat::skip_if_not_installed("pointblank")
  grid <- tibble::tribble(
    ~lon, ~lat, ~value,
    -0.25, 51.75, 84,
    0.25, 51.75, 12
  )
  out <- whep::read_critical_n(var = "exceedance", data = grid)
  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "value", "critical_var", "critical_land_use")
  )
  testthat::expect_equal(out$value, c(84, 12))
  testthat::expect_true(all(out$critical_var == "exceedance"))
})

testthat::test_that("read_critical_n rejects an unknown var", {
  testthat::expect_error(
    whep::read_critical_n(var = "not_a_layer", data = tibble::tibble()),
    "arg_match|must be one of|not_a_layer"
  )
})

testthat::test_that("read_critical_n(data=) errors on missing columns", {
  testthat::expect_error(
    whep::read_critical_n(var = "exceedance", data = tibble::tibble(x = 1)),
    "value|lon|lat"
  )
})

testthat::test_that("no configured directory falls through to the cache", {
  withr::local_envvar(WHEP_CRITICAL_N_DIR = "")
  # The cache is consulted instead of aborting, and nothing downloads unless
  # the cache is empty. Mocked so the assertion holds whether or not the
  # developer running the suite happens to have a populated cache.
  reached <- FALSE
  testthat::local_mocked_bindings(
    .critn_cached_dir = function(...) {
      reached <<- TRUE
      "/nonexistent-cache"
    }
  )
  testthat::expect_equal(
    whep:::.resolve_critical_n_dir(),
    "/nonexistent-cache"
  )
  testthat::expect_true(reached)
})

testthat::test_that("a set WHEP_CRITICAL_N_DIR wins over the cache", {
  dir <- withr::local_tempdir()
  withr::local_envvar(WHEP_CRITICAL_N_DIR = dir)
  testthat::local_mocked_bindings(
    .critn_cached_dir = function(...) testthat::fail("cache must not be used")
  )
  testthat::expect_equal(whep:::.resolve_critical_n_dir(), dir)
})

# ---- Archive resolution and on-demand Zenodo fetch --------------------------

testthat::test_that("the archive constants match the published Zenodo record", {
  testthat::expect_match(
    whep:::.critn_archive_url(),
    "zenodo\\.org/api/records/6395016"
  )
  testthat::expect_match(whep:::.critn_archive_md5(), "^[0-9a-f]{32}$")
  testthat::expect_equal(
    whep:::.critn_archive_md5(),
    "d6b4bf88e9b140bd25a147396e371733"
  )
  # The cache-hit marker must be the directory the reader then reads through.
  testthat::expect_match(whep:::.critn_archive_root(), "^Global_critical_N_")
})

testthat::test_that("an explicit dir short-circuits the cache and the fetch", {
  dir <- withr::local_tempdir()
  testthat::expect_equal(whep:::.resolve_critical_n_dir(dir), dir)
})

testthat::test_that("a populated cache is reused without downloading", {
  dir <- withr::local_tempdir()
  dir.create(
    file.path(dir, "extracted", whep:::.critn_archive_root()),
    recursive = TRUE
  )
  boom <- function(...) testthat::fail("must not touch the network")
  testthat::expect_equal(
    whep:::.critn_cached_dir(dir, download = boom, extract = boom),
    dir
  )
})

testthat::test_that("an empty cache downloads then extracts, in that order", {
  dir <- withr::local_tempdir()
  calls <- character()
  fake_download <- function(d) {
    calls <<- c(calls, "download")
    file.path(d, "critical_n_archive.7z")
  }
  fake_extract <- function(archive, exdir) {
    calls <<- c(calls, "extract")
    dir.create(
      file.path(exdir, whep:::.critn_archive_root()),
      recursive = TRUE
    )
  }
  out <- whep:::.critn_cached_dir(
    dir,
    download = fake_download,
    extract = fake_extract
  )
  testthat::expect_equal(calls, c("download", "extract"))
  testthat::expect_equal(out, dir)
})

testthat::test_that("an extraction that yields the wrong layout aborts", {
  dir <- withr::local_tempdir()
  testthat::expect_error(
    whep:::.critn_cached_dir(
      dir,
      download = function(d) "archive.7z",
      extract = function(archive, exdir) dir.create(exdir, recursive = TRUE)
    ),
    "did not unpack as expected"
  )
})

testthat::test_that("a cached archive with the right MD5 is not re-downloaded", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "critical_n_archive.7z")
  writeLines("x", path)
  testthat::expect_false(whep:::.critn_md5_ok(path))
  testthat::local_mocked_bindings(
    .critn_archive_md5 = function() unname(tools::md5sum(path))
  )
  testthat::expect_true(whep:::.critn_md5_ok(path))
  # .critn_download() returns the cached path without hitting the network:
  # download.file() would error on the unreachable URL if it were called.
  testthat::expect_equal(whep:::.critn_download(dir), path)
})

testthat::test_that("7z discovery returns a real path or nothing", {
  bin <- whep:::.critn_7z_binary()
  if (is.null(bin)) {
    testthat::succeed()
  } else {
    testthat::expect_true(file.exists(bin))
  }
})

testthat::test_that("no extractor aborts, naming the verified download", {
  dir <- withr::local_tempdir()
  archive <- file.path(dir, "critical_n_archive.7z")
  writeLines("x", archive)
  testthat::local_mocked_bindings(.critn_7z_binary = function() NULL)
  testthat::local_mocked_bindings(
    is_installed = function(...) FALSE,
    .package = "rlang"
  )
  testthat::expect_error(
    whep:::.critn_extract(archive, file.path(dir, "extracted")),
    "No 7-Zip extractor available"
  )
  testthat::expect_error(
    whep:::.critn_extract(archive, file.path(dir, "extracted")),
    "MD5-verified"
  )
})

# ---- The two 7z extraction back-ends (#451) ---------------------------------

# fixtures/critical_n_mini.7z is a 495-byte stand-in for the 18.4 MB Zenodo
# asset: the same top-level directory, the same "Output_files/Critical N
# surpluses" subdirectory (spaces included, as in the real archive) and a 4x2
# ESRI ASCII grid in place of each 720x360 one, so the extracted layout is what
# .read_critical_n_file() reads through. Rebuild it with
#   7z a -t7z -mx=9 critical_n_mini.7z <root_dir>
# It is a real 7-Zip archive, so both back-ends have to be able to open it.
critn_mini_archive <- function() {
  testthat::test_path("fixtures", "critical_n_mini.7z")
}

critn_mini_files <- function(exdir) {
  root <- file.path(exdir, whep:::.critn_archive_root())
  c(
    file.path(
      root,
      "Output_files",
      "Critical N surpluses",
      "nsur_crit_mi_all_ph.asc"
    ),
    file.path(root, "Input_files", "a_crop.asc"),
    file.path(root, "Input_files", "a_gr_int.asc"),
    file.path(root, "Input_files", "image_region28.asc")
  )
}

testthat::test_that("the libarchive back-end unpacks a real 7z archive", {
  testthat::skip_if_not_installed("archive")
  dir <- withr::local_tempdir()
  exdir <- file.path(dir, "extracted")
  dir.create(exdir, recursive = TRUE)
  whep:::.critn_extract_archive(critn_mini_archive(), exdir)
  testthat::expect_true(all(file.exists(critn_mini_files(exdir))))
})

testthat::test_that("the libarchive back-end checks that archive is installed", {
  record <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang"
  )

  testthat::expect_error(
    whep:::.critn_extract_archive("a.7z", "out"),
    class = "whep_test_stub_guard"
  )
  testthat::expect_equal(record$pkg, "archive")
})

testthat::test_that("the 7-Zip binary back-end unpacks a real 7z archive", {
  testthat::skip_if(
    is.null(whep:::.critn_7z_binary()),
    "no 7-Zip binary on PATH"
  )
  dir <- withr::local_tempdir()
  exdir <- file.path(dir, "extracted")
  dir.create(exdir, recursive = TRUE)
  testthat::expect_true(whep:::.critn_extract_7z(critn_mini_archive(), exdir))
  testthat::expect_true(all(file.exists(critn_mini_files(exdir))))
})

testthat::test_that("the 7-Zip back-end quotes an output path with spaces", {
  testthat::skip_if(
    is.null(whep:::.critn_7z_binary()),
    "no 7-Zip binary on PATH"
  )
  # rappdirs cache paths can contain spaces (a user name is enough). An
  # unquoted -o splits there and 7-Zip extracts nothing while still exiting 0,
  # so the failure is silent.
  dir <- withr::local_tempdir()
  exdir <- file.path(dir, "a cache dir", "extracted")
  dir.create(exdir, recursive = TRUE)
  testthat::expect_true(whep:::.critn_extract_7z(critn_mini_archive(), exdir))
  testthat::expect_true(all(file.exists(critn_mini_files(exdir))))
})

testthat::test_that("extraction prefers libarchive over the 7-Zip binary", {
  dir <- withr::local_tempdir()
  used <- character()
  testthat::local_mocked_bindings(
    is_installed = function(...) TRUE,
    .package = "rlang"
  )
  testthat::local_mocked_bindings(
    .critn_extract_archive = function(archive, exdir) {
      used <<- c(used, "archive")
      invisible(exdir)
    },
    .critn_extract_7z = function(...) testthat::fail("binary must not be used")
  )
  whep:::.critn_extract("a.7z", file.path(dir, "extracted"))
  testthat::expect_equal(used, "archive")
})

testthat::test_that("extraction falls back to the 7-Zip binary", {
  dir <- withr::local_tempdir()
  exdir <- file.path(dir, "extracted")
  seen <- list()
  testthat::local_mocked_bindings(
    is_installed = function(...) FALSE,
    .package = "rlang"
  )
  testthat::local_mocked_bindings(
    .critn_extract_archive = function(...) {
      testthat::fail("libarchive must not be used")
    },
    .critn_7z_binary = function() "/fake/7z",
    .critn_extract_7z = function(archive, exdir, bin = NULL) {
      seen <<- list(archive = archive, exdir = exdir, bin = bin)
      TRUE
    }
  )
  testthat::expect_equal(whep:::.critn_extract("a.7z", exdir), exdir)
  testthat::expect_equal(seen$archive, "a.7z")
  testthat::expect_equal(seen$exdir, exdir)
  testthat::expect_equal(seen$bin, "/fake/7z")
})

testthat::test_that("a 7-Zip binary that fails aborts, it does not pass", {
  dir <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    is_installed = function(...) FALSE,
    .package = "rlang"
  )
  testthat::local_mocked_bindings(
    .critn_7z_binary = function() "/fake/7z",
    .critn_extract_7z = function(...) FALSE
  )
  testthat::expect_error(
    whep:::.critn_extract("a.7z", file.path(dir, "extracted")),
    "No 7-Zip extractor available"
  )
})

testthat::test_that("a checksum mismatch aborts instead of extracting", {
  # A local file:// URL stands in for the Zenodo asset, so download.file() is
  # really called with no network. Windows spells file URLs differently enough
  # that this leg is only run elsewhere.
  testthat::skip_on_os("windows")
  dir <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .critn_archive_url = function() {
      paste0("file://", normalizePath(critn_mini_archive()))
    }
  )
  testthat::expect_error(
    whep:::.critn_download(dir),
    "does not match the published MD5"
  )
  # The download did happen; it is the verification that rejected it.
  testthat::expect_true(file.exists(file.path(dir, "critical_n_archive.7z")))
})

testthat::test_that("an empty cache downloads, unpacks and then reads", {
  testthat::skip_on_os("windows")
  testthat::skip_if(
    !rlang::is_installed("archive") && is.null(whep:::.critn_7z_binary()),
    "no 7z extractor available"
  )
  dir <- withr::local_tempdir()
  fixture <- critn_mini_archive()
  testthat::local_mocked_bindings(
    .critn_archive_url = function() paste0("file://", normalizePath(fixture)),
    .critn_archive_md5 = function() unname(tools::md5sum(fixture))
  )
  # Real .critn_download() and real .critn_extract(): the whole first-run path
  # minus the network.
  testthat::expect_equal(whep:::.critn_cached_dir(dir), dir)
  out <- whep::read_critical_n("critical_n_surplus", dir = dir)
  # 4x2 grid with one NODATA cell.
  testthat::expect_equal(nrow(out), 7L)
  testthat::expect_equal(sort(out$value), c(10, 20, 40, 50, 60, 70, 80))
  testthat::expect_true(
    all(out$lon %in% c(-179.75, -179.25, -178.75, -178.25))
  )
  testthat::expect_true(all(out$lat %in% c(-89.25, -89.75)))
  # land_use = "all" sums the arable and intensive-grassland source areas.
  testthat::expect_equal(
    out$source_area_ha,
    out$value * 11,
    tolerance = 1e-9
  )
  testthat::expect_true(all(out$image_region %in% 1:8))
})

# ---- Extensive-grassland budget (SI Supplementary Table 4) ---------------

# Hand-computed fixture, kg N per cell per year and ha per cell.
# Cell 1 (ndep > nh3_tot): dep_corr is max(5000, 3000), so 5000;
#   f_egl is 400 of 1000 ha, 0.4, so dep_ext is 2000;
#   input is 2000 manure + 800 fixation + 2000 deposition, 4800;
#   surplus is 4800 less 3000 uptake, 1800; rates 12 and 4.5 kg/ha.
# Cell 2 (nh3_tot > ndep): dep_corr is max(4000, 6000), so 6000;
#   f_egl is 500 of 2000 ha, 0.25, so dep_ext is 1500;
#   input is 1000 manure + 250 fixation + 1500 deposition, 2750;
#   surplus is 2750 less 1500 uptake, 1250; rates 5.5 and 2.5 kg/ha.
# Cell 3 (no extensive grassland): f_egl 0, dep_ext 0; input 0,
#   surplus 0; rates NA.
# Cell 4 (tie, whole cell extensive, negative surplus): dep_corr 250;
#   f_egl 1, dep_ext 250; input 100 + 200 + 250, 550;
#   surplus 550 less 900, -350; rates 1.1 and -0.7 kg/ha.
.critn_budget_fixture <- function() {
  tibble::tribble(
    ~cell_id, ~a_tot_ha, ~a_gr_ext_ha, ~manure_ext_n_kg, ~fix_ext_n_kg,
    ~uptake_ext_n_kg, ~ndep_n_kg, ~nh3_tot_n_kg,
    # cell  a_tot  a_ext  manure  fix  uptake  ndep  nh3_tot
    1L,     1000,  400,   2000,   800, 3000,   5000, 3000,
    2L,     2000,  500,   1000,   250, 1500,   4000, 6000,
    3L,     1500,  0,     0,      0,   0,      3000, 1000,
    4L,     500,   500,   100,    200, 900,    250,  250
  )
}

testthat::test_that("extensive budget follows SI Table 4 on both branches", {
  out <- whep:::.critical_n_extensive_budget(.critn_budget_fixture())
  testthat::expect_named(
    out,
    c(
      "cell_id",
      "ext_input_n_kg",
      "ext_surplus_n_kg",
      "ext_input_kgn_ha",
      "ext_surplus_kgn_ha"
    )
  )
  testthat::expect_equal(out$cell_id, 1:4)
  testthat::expect_equal(out$ext_input_n_kg, c(4800, 2750, 0, 550))
  testthat::expect_equal(out$ext_surplus_n_kg, c(1800, 1250, 0, -350))
  testthat::expect_equal(out$ext_input_kgn_ha, c(12, 5.5, NA, 1.1))
  testthat::expect_equal(out$ext_surplus_kgn_ha, c(4.5, 2.5, NA, -0.7))
})

testthat::test_that("extensive budget takes NH3 only when it exceeds ndep", {
  base <- .critn_budget_fixture()[1:2, ]
  out <- whep:::.critical_n_extensive_budget(base)
  # Lowering NH3 below ndep in cell 1 changes nothing (ndep branch);
  # raising ndep above NH3 in cell 2 to 8000 doubles its deposition share:
  # dep_ext = 8000 * 0.25 = 2000, input = 1000 + 250 + 2000 = 3250.
  moved <- base |>
    dplyr::mutate(
      nh3_tot_n_kg = c(10, 6000),
      ndep_n_kg = c(5000, 8000)
    ) |>
    whep:::.critical_n_extensive_budget()
  testthat::expect_equal(moved$ext_input_n_kg[1], out$ext_input_n_kg[1])
  testthat::expect_equal(moved$ext_input_n_kg[2], 3250)
})

testthat::test_that("extensive rates are NA where extensive area is missing", {
  layers <- .critn_budget_fixture()[1:2, ] |>
    dplyr::mutate(a_gr_ext_ha = c(NA, 500))
  out <- whep:::.critical_n_extensive_budget(layers)
  testthat::expect_true(is.na(out$ext_input_kgn_ha[1]))
  testthat::expect_true(is.na(out$ext_surplus_kgn_ha[1]))
  testthat::expect_equal(out$ext_input_kgn_ha[2], 5.5)
})

testthat::test_that("a missing flow on extensive grassland aborts by name", {
  layers <- .critn_budget_fixture() |>
    dplyr::mutate(fix_ext_n_kg = c(800, NA, 0, 200))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(layers),
    class = "whep_critn_budget_missing_flow"
  )
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(layers),
    "fix_ext_n_kg"
  )
  dep_gap <- .critn_budget_fixture() |>
    dplyr::mutate(nh3_tot_n_kg = c(NA, 6000, 1000, 250))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(dep_gap),
    "nh3_tot_n_kg",
    class = "whep_critn_budget_missing_flow"
  )
})

testthat::test_that("extensive cells with no manure, fixation, uptake abort", {
  layers <- .critn_budget_fixture() |>
    dplyr::mutate(
      manure_ext_n_kg = c(NA, NA, 0, 100),
      fix_ext_n_kg = c(NA, NA, 0, 200),
      uptake_ext_n_kg = c(NA, NA, 0, 900)
    )
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(layers),
    "2 cells",
    class = "whep_critn_budget_missing_flow"
  )
})

testthat::test_that("a missing flow on a cell without extensive land passes", {
  layers <- .critn_budget_fixture() |>
    dplyr::mutate(fix_ext_n_kg = c(800, 250, NA, 200))
  out <- whep:::.critical_n_extensive_budget(layers)
  testthat::expect_true(is.na(out$ext_input_n_kg[3]))
  testthat::expect_true(is.na(out$ext_input_kgn_ha[3]))
  testthat::expect_equal(out$ext_input_n_kg[c(1, 2, 4)], c(4800, 2750, 550))
})

testthat::test_that("extensive flows on a cell without extensive land abort", {
  layers <- .critn_budget_fixture() |>
    dplyr::mutate(manure_ext_n_kg = c(2000, 1000, 75, 100))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(layers),
    class = "whep_critn_budget_flow_without_area"
  )
})

testthat::test_that("an extensive area outside its cell aborts", {
  bad_total <- .critn_budget_fixture() |>
    dplyr::mutate(a_tot_ha = c(1000, 2000, 1500, 400))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(bad_total),
    class = "whep_critn_budget_bad_area"
  )
  no_total <- .critn_budget_fixture() |>
    dplyr::mutate(a_tot_ha = c(NA, 2000, 1500, 500))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(no_total),
    class = "whep_critn_budget_bad_area"
  )
})

testthat::test_that("several extensive areas outside their cells abort", {
  # Two bad cells: the cell-id list is a vector, which once crashed cli's
  # pluraliser before the intended condition class was raised.
  two_bad <- .critn_budget_fixture() |>
    dplyr::mutate(a_tot_ha = c(300, NA, 1500, 500))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(two_bad),
    "Cells: 1 and 2",
    class = "whep_critn_budget_bad_area"
  )
  one_bad <- .critn_budget_fixture() |>
    dplyr::mutate(a_tot_ha = c(300, 2000, 1500, 500))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(one_bad),
    "Cell: 1\\.",
    class = "whep_critn_budget_bad_area"
  )
})

testthat::test_that("flows on several cells without extensive land abort", {
  layers <- .critn_budget_fixture() |>
    dplyr::mutate(
      a_gr_ext_ha = c(400, 0, 0, 500),
      manure_ext_n_kg = c(2000, 1000, 75, 100)
    )
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(layers),
    "Cells: 2 and 3",
    class = "whep_critn_budget_flow_without_area"
  )
  one <- .critn_budget_fixture() |>
    dplyr::mutate(manure_ext_n_kg = c(2000, 1000, 75, 100))
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(one),
    "Cell: 3\\.",
    class = "whep_critn_budget_flow_without_area"
  )
})

testthat::test_that("extensive budget requires its input columns", {
  layers <- dplyr::select(.critn_budget_fixture(), -"uptake_ext_n_kg")
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(layers),
    "uptake_ext_n_kg"
  )
})

testthat::test_that("NH3 total sums the four whole-cell NH3 layers", {
  testthat::expect_equal(
    whep:::.critical_n_nh3_tot(
      graz = c(1, 10, 0),
      spread_fe = c(2, 20, 0),
      spread_man = c(3, 30, 0),
      stor = c(4, 40, 0)
    ),
    c(10, 100, 0)
  )
  # A missing layer value stays missing; it is never read as zero.
  testthat::expect_equal(
    whep:::.critical_n_nh3_tot(
      graz = c(1, NA),
      spread_fe = c(2, 20),
      spread_man = c(3, 30),
      stor = c(4, 40)
    ),
    c(10, NA)
  )
})

# Writes a minimal 1-row x 3-column synthetic archive (one cell per test
# case: intensive, extensive, cropland-only) at the Input_files path
# .critical_n_grassland_layers() reads. Cell centres: col 1 lon -179.75,
# col 2 lon -179.25, col 3 lon -178.75, all lat 89.75 -- on the canonical
# 0.5-degree grid so .nbx_add_cell_key() accepts them, with cell_id 1, 2, 3.
# Every file uses NODATA -1 except nfix_grass_ext.asc, which uses -2, to
# exercise that .read_esri_asc() reads each file's own NODATA from its own
# header rather than a hard-coded constant.
.critn_grassland_write_asc <- function(dir, a_gr_int, a_gr_ext) {
  input <- file.path(
    dir,
    "extracted",
    "Global_critical_N_surpluses_and_N_inputs_and_their_exceedances",
    "Input_files"
  )
  dir.create(input, recursive = TRUE, showWarnings = FALSE)
  header <- c(
    paste("ncols", length(a_gr_int)),
    "nrows 1",
    "xllcorner -180",
    "yllcorner 89.5",
    "cellsize 0.5",
    "NODATA_value -1"
  )
  n <- length(a_gr_int)
  keep <- function(values) values[seq_len(n)]
  write_grid <- function(file, values) {
    writeLines(c(header, paste(values, collapse = " ")), file.path(input, file))
  }
  write_grid("a_tot.asc", keep(c(200, 200, 500)))
  write_grid("a_crop.asc", keep(c(-1, -1, 500)))
  write_grid("a_gr_int.asc", a_gr_int)
  write_grid("a_gr_ext.asc", a_gr_ext)
  write_grid("n_man_eff_grass_int.asc", keep(c(300, -1, -1)))
  write_grid("n_man_eff_grass_ext.asc", keep(c(-1, 400, -1)))
  writeLines(
    c(
      paste("ncols", n),
      "nrows 1",
      "xllcorner -180",
      "yllcorner 89.5",
      "cellsize 0.5",
      "NODATA_value -2"
    ),
    file.path(input, "nfix_grass_ext.asc")
  )
  cat(
    paste(keep(c(-2, 100, -2)), collapse = " "),
    file = file.path(input, "nfix_grass_ext.asc"),
    append = TRUE,
    fill = TRUE
  )
  write_grid("n_up_grass_ext.asc", keep(c(-1, 250, -1)))
  write_grid("ndep.asc", keep(c(120, 90, 60)))
  write_grid("nh3_graz.asc", keep(c(10, 15, 3)))
  write_grid("nh3_spread_fe.asc", keep(c(5, 7, 2)))
  write_grid("nh3_spread_man.asc", keep(c(8, 9, 1)))
  write_grid("nh3_stor.asc", keep(c(2, -1, 4)))
  invisible(dir)
}

testthat::test_that(".critical_n_grassland_layers reads and joins layers", {
  tmp <- withr::local_tempdir()
  .critn_grassland_write_asc(
    tmp,
    a_gr_int = c(50, -1, -1),
    a_gr_ext = c(-1, 80, -1)
  )
  root <- file.path(
    tmp,
    "extracted",
    "Global_critical_N_surpluses_and_N_inputs_and_their_exceedances"
  )
  out <- whep:::.critical_n_grassland_layers(root)

  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_named(
    out,
    c(
      "cell_id",
      "lon",
      "lat",
      "a_tot_ha",
      "a_crop_ha",
      "a_gr_int_ha",
      "a_gr_ext_ha",
      "manure_int_n_kg",
      "manure_ext_n_kg",
      "fix_ext_n_kg",
      "uptake_ext_n_kg",
      "ndep_n_kg",
      "nh3_tot_n_kg",
      "image_class_2010"
    )
  )

  a <- dplyr::filter(out, .data$cell_id == 1L)
  b <- dplyr::filter(out, .data$cell_id == 2L)
  c_ <- dplyr::filter(out, .data$cell_id == 3L)

  # Cell A: intensive grassland.
  testthat::expect_equal(a$lon, -179.75)
  testthat::expect_equal(a$lat, 89.75)
  testthat::expect_equal(a$a_tot_ha, 200)
  testthat::expect_equal(a$a_crop_ha, 0)
  testthat::expect_equal(a$a_gr_int_ha, 50)
  testthat::expect_equal(a$a_gr_ext_ha, 0)
  testthat::expect_equal(a$manure_int_n_kg, 300)
  testthat::expect_true(is.na(a$manure_ext_n_kg))
  testthat::expect_true(is.na(a$fix_ext_n_kg))
  testthat::expect_true(is.na(a$uptake_ext_n_kg))
  testthat::expect_equal(a$ndep_n_kg, 120)
  testthat::expect_equal(a$nh3_tot_n_kg, 25)
  testthat::expect_equal(a$image_class_2010, "intensive")

  # Cell B: extensive grassland. nh3_stor is deliberately NODATA here, so
  # the summed nh3_tot_n_kg must stay NA rather than silently drop the term.
  testthat::expect_equal(b$a_tot_ha, 200)
  testthat::expect_equal(b$a_crop_ha, 0)
  testthat::expect_equal(b$a_gr_int_ha, 0)
  testthat::expect_equal(b$a_gr_ext_ha, 80)
  testthat::expect_true(is.na(b$manure_int_n_kg))
  testthat::expect_equal(b$manure_ext_n_kg, 400)
  testthat::expect_equal(b$fix_ext_n_kg, 100)
  testthat::expect_equal(b$uptake_ext_n_kg, 250)
  testthat::expect_equal(b$ndep_n_kg, 90)
  testthat::expect_true(is.na(b$nh3_tot_n_kg))
  testthat::expect_equal(b$image_class_2010, "extensive")

  # Cell C: cropland only, no grassland of either class.
  testthat::expect_equal(c_$a_tot_ha, 500)
  testthat::expect_equal(c_$a_crop_ha, 500)
  testthat::expect_equal(c_$a_gr_int_ha, 0)
  testthat::expect_equal(c_$a_gr_ext_ha, 0)
  testthat::expect_true(is.na(c_$manure_int_n_kg))
  testthat::expect_true(is.na(c_$manure_ext_n_kg))
  testthat::expect_true(is.na(c_$fix_ext_n_kg))
  testthat::expect_true(is.na(c_$uptake_ext_n_kg))
  testthat::expect_equal(c_$ndep_n_kg, 60)
  testthat::expect_equal(c_$nh3_tot_n_kg, 10)
  testthat::expect_true(is.na(c_$image_class_2010))

  # Areas are never NA: absence of a class is a structural zero.
  testthat::expect_false(anyNA(out$a_crop_ha))
  testthat::expect_false(anyNA(out$a_gr_int_ha))
  testthat::expect_false(anyNA(out$a_gr_ext_ha))
})

testthat::test_that("grassland layers abort on a mixed-class cell", {
  tmp <- withr::local_tempdir()
  .critn_grassland_write_asc(tmp, a_gr_int = 40, a_gr_ext = 30)
  root <- file.path(
    tmp,
    "extracted",
    "Global_critical_N_surpluses_and_N_inputs_and_their_exceedances"
  )
  testthat::expect_error(
    whep:::.critical_n_grassland_layers(root),
    class = "whep_critn_mixed_grassland"
  )
})

testthat::test_that("an all-zero extensive uptake layer is refused", {
  layers <- .critn_budget_fixture()
  layers$uptake_ext_n_kg <- 0
  ext <- layers$a_gr_ext_ha > 0
  inputs <- layers$manure_ext_n_kg[ext] + layers$fix_ext_n_kg[ext]
  # surplus = input - uptake still reconciles when uptake is zero-filled.
  expect_supplied_guard(
    identity = isTRUE(all.equal(inputs - layers$uptake_ext_n_kg[ext], inputs)),
    guard = whep:::.critical_n_extensive_budget(layers)
  )
})

# ---- build_critical_n_binding(): argmin of the threshold surfaces ----------

# One layer per threshold, stamped as read_critical_n() stamps it.
.binding_layers <- function(
  values,
  land_use = "ara",
  var = "critical_n_surplus"
) {
  purrr::imap(values, \(value, threshold) {
    tibble::tibble(
      lon = c(0.25, 0.75, 1.25, 1.75, 2.25, 2.75, 3.25)[seq_along(value)],
      lat = 0.25,
      value = value,
      critical_var = var,
      critical_threshold = threshold,
      critical_land_use = land_use
    ) |>
      # read_critical_n() drops NODATA cells rather than returning NA.
      dplyr::filter(!is.na(value))
  })
}

# The same exceedance on all three thresholds, one value per cell.
.binding_exceedance <- function(exc, land_use = "ara") {
  .binding_layers(
    list(de = exc, gw = exc, sw = exc),
    land_use = land_use,
    var = "exceedance"
  )
}

.binding_values <- function() {
  list(
    de = c(5, 40, 30, 10, 20, 7, NA),
    gw = c(9, 12, 30, 10, 25, 7, 3),
    sw = c(9, 50, -4, 15, 20, 7, 3),
    mi = c(5, 12, -4, 10, 18, 7, 3)
  )
}

.binding_call <- function(values, exc = rep(-1, 7), land_use = "ara") {
  whep::build_critical_n_binding(
    .binding_layers(values),
    .binding_exceedance(exc),
    land_use = land_use
  )
}

testthat::test_that("the binding threshold is the argmin with explicit ties", {
  out <- .binding_call(.binding_values())
  testthat::expect_equal(
    out$binding_threshold,
    c(
      "deposition",
      "groundwater",
      "surface_water",
      "deposition+groundwater",
      "deposition+surface_water",
      "yield_potential_cap",
      NA
    )
  )
  testthat::expect_equal(
    out$binding_critical_kgn_ha,
    c(5, 12, -4, 10, 20, 7, NA)
  )
  # Cell 5: the deposited mi (18) lies below every threshold surface (20).
  testthat::expect_equal(
    out$binding_matches_mi,
    c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, NA)
  )
  testthat::expect_true(all(out$critical_land_use == "ara"))
  # A "+" label only ever names a genuine two-way tie.
  ties <- stringr::str_split(
    stringr::str_subset(out$binding_threshold, "\\+"),
    "\\+"
  )
  testthat::expect_true(all(lengths(ties) == 2L))
  testthat::expect_true(all(
    unlist(ties) %in% c("deposition", "groundwater", "surface_water")
  ))
})

testthat::test_that("ties are exact: a 0.001 kg N/ha lead still binds", {
  # Each surface in turn sits 0.001 above the minimum, so a tolerance on any
  # one of the de/gw/sw comparisons turns a row into a tie and fails. The last
  # row is a three-way near-tie that must stay a two-way tie.
  values <- list(
    de = c(10, 10.001, 20, 8),
    gw = c(10.001, 10, 10, 8),
    sw = c(20, 20, 10.001, 8.001)
  )
  out <- .binding_call(values, exc = rep(-1, 4))
  testthat::expect_equal(
    out$binding_threshold,
    c("deposition", "groundwater", "groundwater", "deposition+groundwater")
  )
})

testthat::test_that("three-way ties split into the two source rules", {
  # Cell 1: no threshold exceeded -> yield-potential cap. Cell 2: all three
  # exceeded -> non-agricultural floor. Cell 3: negative tied surplus -> floor
  # whatever the exceedance says. Cell 4: a two-way tie is left alone. Cell 5:
  # a non-negative tie with no exceedance data cannot be assigned -> NA.
  values <- list(
    de = c(40, 8, -12, 25, 12),
    gw = c(40, 8, -12, 25, 12),
    sw = c(40, 8, -12, 26, 12)
  )
  out <- .binding_call(values, exc = c(-5, 4, -1, 3, NA))
  testthat::expect_equal(
    out$binding_threshold,
    c(
      "yield_potential_cap",
      "non_agricultural_floor",
      "non_agricultural_floor",
      "deposition+groundwater",
      NA
    )
  )
  testthat::expect_false(any(grepl(
    "deposition+groundwater+surface_water",
    out$binding_threshold,
    fixed = TRUE
  )))
})

testthat::test_that("the floor needs every threshold exceeded", {
  values <- list(de = c(8, 8), gw = c(8, 8), sw = c(8, 8))
  exceedance <- .binding_exceedance(c(4, 4))
  exceedance$sw$value <- c(4, 0)
  out <- whep::build_critical_n_binding(
    .binding_layers(values),
    exceedance,
    land_use = "ara"
  )
  testthat::expect_equal(
    out$binding_threshold,
    c("non_agricultural_floor", "yield_potential_cap")
  )
})

testthat::test_that("binding_matches_mi is NA when mi is not supplied", {
  values <- .binding_values()
  values$mi <- NULL
  out <- .binding_call(values)
  testthat::expect_true(all(is.na(out$critical_mi_kgn_ha)))
  testthat::expect_true(all(is.na(out$binding_matches_mi)))
  testthat::expect_equal(out$binding_threshold[[2]], "groundwater")
})

testthat::test_that("binding layers of the wrong kind or scope abort", {
  layers <- .binding_layers(.binding_values())
  exceedance <- .binding_exceedance(rep(-1, 7))
  call <- function(critical, exc = exceedance, land_use = "ara") {
    whep::build_critical_n_binding(critical, exc, land_use = land_use)
  }
  testthat::expect_error(call(layers, land_use = "all"), "critical_land_use")
  wrong_var <- layers
  wrong_var$gw$critical_var <- "critical_n_input"
  testthat::expect_error(call(wrong_var), "critical_var")
  swapped <- layers
  swapped$sw$critical_threshold <- "gw"
  testthat::expect_error(call(swapped), "critical_threshold")
  testthat::expect_error(call(layers[c("de", "gw")]), "named list")
  # The exceedance layers are required and validated the same way.
  testthat::expect_error(
    whep::build_critical_n_binding(layers, land_use = "ara"),
    "exceedance"
  )
  testthat::expect_error(call(layers, exceedance[c("de", "gw")]), "exceedance")
  surplus_as_exc <- exceedance
  surplus_as_exc$de$critical_var <- "critical_n_surplus"
  testthat::expect_error(call(layers, surplus_as_exc), "critical_var")
})

testthat::test_that("build_critical_n_binding reads seven layers when absent", {
  calls <- list()
  values <- .binding_values()
  testthat::local_mocked_bindings(
    read_critical_n = function(var, threshold, land_use, dir) {
      calls[[length(calls) + 1L]] <<- c(var, threshold, land_use, dir)
      if (var == "exceedance") {
        return(.binding_exceedance(rep(-1, 7), land_use)[[threshold]])
      }
      .binding_layers(values[threshold], land_use)[[1L]]
    }
  )
  out <- whep::build_critical_n_binding(land_use = "ara", dir = "archive")
  read <- purrr::map_chr(calls, \(x) paste(x[[1]], x[[2]]))
  testthat::expect_setequal(
    read,
    c(
      paste("critical_n_surplus", c("de", "gw", "sw", "mi")),
      paste("exceedance", c("de", "gw", "sw"))
    )
  )
  testthat::expect_true(all(purrr::map_chr(calls, \(x) x[[4]]) == "archive"))
  testthat::expect_equal(nrow(out), 7L)
})

testthat::test_that("the binding example is the real function on a fixture", {
  # Rows come back in cell-key order (north first); put them in the fixture's.
  out <- whep::build_critical_n_binding(example = TRUE) |>
    dplyr::arrange(lat, lon)
  testthat::expect_equal(
    out$binding_threshold,
    c(
      "deposition",
      "groundwater",
      "surface_water",
      "yield_potential_cap",
      "non_agricultural_floor"
    )
  )
  testthat::expect_equal(
    out$binding_matches_mi,
    c(TRUE, FALSE, TRUE, TRUE, TRUE)
  )
})

testthat::test_that("binding_threshold is a deprecated alias of the exc map", {
  grid <- tibble::tibble(lon = 0.25, lat = 0.25, value = 5)
  testthat::expect_warning(
    old <- whep::read_critical_n(
      "binding_threshold",
      land_use = "ara",
      data = grid
    ),
    class = "whep_critn_var_deprecated"
  )
  new <- whep::read_critical_n(
    "threshold_exceedance",
    land_use = "ara",
    data = grid
  )
  testthat::expect_identical(old, new)
  testthat::expect_equal(new$critical_var, "threshold_exceedance")
  testthat::expect_equal(new$critical_land_use, "ara")
  testthat::expect_true(is.na(new$critical_threshold))
  spec <- whep:::.critical_n_var_spec("threshold_exceedance", "mi", "all")
  testthat::expect_equal(spec$subdir, "Threshold exceedance by impact")
  testthat::expect_equal(spec$file, "threshold_exc_all.asc")
})

testthat::test_that("build_critical_n_binding supports method = 'reproduced' offline", {
  reproduced <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~critical_threshold, ~critical_land_use, ~critical_n_surplus_kgn_ha, ~current_n_surplus_kgn_ha,
    1L,       0.25, 0.25, "de",                "ara",              10,                         25,
    1L,       0.25, 0.25, "gw",                "ara",              20,                         25,
    1L,       0.25, 0.25, "sw",                "ara",              30,                         25,
    1L,       0.25, 0.25, "mi",                "ara",              10,                         25,
    2L,       0.75, 0.25, "de",                "ara",              40,                         15,
    2L,       0.75, 0.25, "gw",                "ara",              40,                         15,
    2L,       0.75, 0.25, "sw",                "ara",              40,                         15,
    2L,       0.75, 0.25, "mi",                "ara",              40,                         15
  )
  calls <- 0L
  testthat::local_mocked_bindings(
    calculate_critical_n = function(...) {
      calls <<- calls + 1L
      reproduced
    }
  )
  out <- whep::build_critical_n_binding(
    land_use = "ara",
    dir = "archive",
    method = "reproduced"
  )
  # Single calculate_critical_n() evaluation, not seven separate reads.
  testthat::expect_equal(calls, 1L)
  testthat::expect_equal(
    out$binding_threshold,
    c("deposition", "yield_potential_cap")
  )
  testthat::expect_true(all(out$binding_matches_mi))
  testthat::expect_equal(unique(out$method_critical_n), "reproduced")
})

testthat::test_that("build_critical_n_binding refuses mixed methods and bad method values", {
  layers <- .binding_layers(.binding_values())
  layers$de$method_critical_n <- "reproduced"
  layers$gw$method_critical_n <- "archive"
  exceedance <- .binding_exceedance(rep(-1, 7))
  testthat::expect_error(
    whep::build_critical_n_binding(layers, exceedance, land_use = "ara"),
    class = "whep_critn_mixed_method"
  )
  testthat::expect_error(
    whep::build_critical_n_binding(method = "invalid", example = TRUE),
    "method"
  )
})

# ---- real archive: the binding surface --------------------------------------

testthat::test_that("the real binding surface is complete and flags mi gaps", {
  dir <- .real_critn_dir()
  binding <- whep::build_critical_n_binding(land_use = "all", dir = dir)
  testthat::expect_equal(nrow(binding), 28881L)
  testthat::expect_false(anyNA(binding$binding_threshold))
  testthat::expect_equal(sum(!binding$binding_matches_mi), 1540L)
  # 9,431 three-way ties: 9,138 yield-potential cap, 293 non-agricultural
  # floor (every one of them code 8 in the archive's exceedance map).
  testthat::expect_equal(
    sum(binding$binding_threshold == "yield_potential_cap"),
    9138L
  )
  testthat::expect_equal(
    sum(binding$binding_threshold == "non_agricultural_floor"),
    293L
  )
  gap <- abs(binding$critical_mi_kgn_ha - binding$binding_critical_kgn_ha)
  testthat::expect_equal(max(gap), 159.52, tolerance = 1e-6)
})

testthat::test_that("read_critical_n and build_critical_n_binding preserve restricted access and handle all tie bitmasks cleanly", {
  data_r <- whep::whep_carry_access(
    tibble::tribble(
      ~lon,    ~lat,  ~value, ~data_access,
      -179.75, 89.75, 40,     "restricted"
    )
  )
  out_r <- whep::read_critical_n(data = data_r)
  testthat::expect_true(inherits(out_r, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_null(attr(out_r, ".internal.selfref"))

  # Cover all 7 non-zero argmin combinations plus an NA cell in one fixture.
  lons <- -179.75 + (0:8) * 0.5
  lats <- rep(89.75, 9L)
  mk <- function(vals, var, th) {
    tibble::tibble(
      lon = lons,
      lat = lats,
      value = vals,
      critical_var = var,
      critical_threshold = th,
      critical_land_use = "ara",
      method_critical_n = "archive"
    )
  }
  crit <- list(
    de = whep::whep_carry_access(
      dplyr::mutate(
        mk(
          c(10, 20, 20, 10, 10, 20, 10, 10, NA_real_),
          "critical_n_surplus",
          "de"
        ),
        data_access = "restricted"
      )
    ),
    gw = mk(c(20, 10, 20, 10, 20, 10, 10, 10, 10), "critical_n_surplus", "gw"),
    sw = mk(c(20, 20, 10, 20, 10, 10, 10, 10, 10), "critical_n_surplus", "sw")
  )
  exc <- list(
    de = mk(c(0, 0, 0, 0, 0, 0, 5, -1, 0), "exceedance", "de"),
    gw = mk(c(0, 0, 0, 0, 0, 0, 5, -1, 0), "exceedance", "gw"),
    sw = mk(c(0, 0, 0, 0, 0, 0, 5, -1, 0), "exceedance", "sw")
  )
  bind <- whep::build_critical_n_binding(
    critical = crit,
    exceedance = exc,
    land_use = "ara"
  )
  testthat::expect_true(inherits(bind, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(bind), "restricted")
  testthat::expect_null(attr(bind, ".internal.selfref"))
  testthat::expect_identical(
    bind$binding_threshold,
    c(
      "deposition",
      "groundwater",
      "surface_water",
      "deposition+groundwater",
      "deposition+surface_water",
      "groundwater+surface_water",
      "non_agricultural_floor",
      "yield_potential_cap",
      NA_character_
    )
  )
})

# ---- Regression & invariant audit tests ------------------------------------

.critn_test_layer <- function(
  lon,
  lat,
  value,
  var,
  threshold,
  land_use = "ara",
  method = "archive"
) {
  n <- length(lon)
  tibble::tibble(
    lon = lon,
    lat = lat,
    value = value,
    critical_var = rep(var, n),
    critical_threshold = rep(threshold, n),
    critical_land_use = rep(land_use, n),
    method_critical_n = rep(method, n)
  )
}

testthat::test_that("read_critical_n handles 0-row data.frame, tibble, and data.table cleanly", {
  df0 <- data.frame(lon = numeric(), lat = numeric(), value = numeric())
  tb0 <- tibble::tibble(lon = numeric(), lat = numeric(), value = numeric())
  dt0 <- data.table::data.table(
    lon = numeric(),
    lat = numeric(),
    value = numeric()
  )

  out_df <- whep::read_critical_n(data = df0)
  out_tb <- whep::read_critical_n(data = tb0)
  out_dt <- whep::read_critical_n(data = dt0)

  testthat::expect_equal(nrow(out_df), 0L)
  testthat::expect_identical(out_df, out_tb)
  testthat::expect_identical(out_dt, out_tb)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
})

testthat::test_that("read_critical_n strips .internal.selfref and preserves caller data.table", {
  dt_plain <- data.table::data.table(lon = 0.25, lat = 0.25, value = 10)
  dt_keyed <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    value = 10,
    cell_id = 129241L,
    source_row = 180L,
    source_col = 361L
  )
  dt_restr <- whep::whep_carry_access(
    data.table::data.table(
      lon = 0.25,
      lat = 0.25,
      value = 10,
      data_access = "restricted"
    )
  )

  cols_plain <- names(dt_plain)
  cols_keyed <- names(dt_keyed)
  out_plain <- whep::read_critical_n(data = dt_plain)
  out_keyed <- whep::read_critical_n(data = dt_keyed)
  out_restr <- whep::read_critical_n(data = dt_restr)

  testthat::expect_identical(names(dt_plain), cols_plain)
  testthat::expect_identical(names(dt_keyed), cols_keyed)
  testthat::expect_null(attr(out_plain, ".internal.selfref"))
  testthat::expect_null(attr(out_keyed, ".internal.selfref"))
  testthat::expect_null(attr(out_restr, ".internal.selfref"))
  testthat::expect_true(inherits(out_restr, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_restr), "restricted")
})

testthat::test_that("read_critical_n derives source_row/col when data has cell_id only", {
  grid <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 15,
    cell_id = 129241L
  )
  out <- whep::read_critical_n(data = grid)
  testthat::expect_equal(out$cell_id, 129241L)
  testthat::expect_equal(out$source_row, 180L)
  testthat::expect_equal(out$source_col, 361L)
})

testthat::test_that("read_critical_n rejects non-data.frame data and non-numeric value", {
  testthat::expect_error(
    whep::read_critical_n(data = list(lon = 0.25, lat = 0.25, value = 10)),
    "data frame"
  )
  testthat::expect_error(
    whep::read_critical_n(
      data = tibble::tibble(lon = 0.25, lat = 0.25, value = "abc")
    ),
    "numeric"
  )
  out_na <- whep::read_critical_n(
    data = tibble::tibble(lon = 0.25, lat = 0.25, value = NA)
  )
  testthat::expect_true(is.double(out_na$value))
  testthat::expect_true(is.na(out_na$value))
})

testthat::test_that("restricted provenance survives finalize, reproduced reads, and binding", {
  unclassed <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 10,
    data_access = "restricted"
  )
  fin <- whep:::.critical_n_finalize(
    unclassed,
    "exceedance",
    "mi",
    "all",
    "archive"
  )
  testthat::expect_true(inherits(fin, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(fin), "restricted")

  tmp <- withr::local_tempdir()
  .critical_n_write_asc(tmp)
  repro_unclassed <- tibble::tibble(
    cell_id = 128521L,
    lon = 0.25,
    lat = 0.75,
    critical_threshold = c("de", "gw", "sw", "mi"),
    critical_land_use = "all",
    critical_n_surplus_kgn_ha = c(10, 20, 30, 10),
    critical_n_input_kgn_ha = c(50, 60, 70, 50),
    current_n_surplus_kgn_ha = c(25, 25, 25, 25),
    data_access = "restricted"
  )
  repro_classed <- whep::whep_carry_access(repro_unclassed)

  testthat::local_mocked_bindings(
    calculate_critical_n = function(...) repro_unclassed
  )
  out_sur <- whep::read_critical_n(
    "critical_n_surplus",
    threshold = "mi",
    land_use = "all",
    dir = tmp,
    method = "reproduced"
  )
  out_bind_u <- whep::build_critical_n_binding(
    land_use = "all",
    dir = tmp,
    method = "reproduced"
  )
  testthat::expect_true(inherits(out_sur, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_sur), "restricted")
  testthat::expect_true(inherits(out_bind_u, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_bind_u), "restricted")

  testthat::local_mocked_bindings(
    calculate_critical_n = function(...) repro_classed
  )
  out_bind_c <- whep::build_critical_n_binding(
    land_use = "all",
    dir = tmp,
    method = "reproduced"
  )
  testthat::expect_true(inherits(out_bind_c, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_bind_c), "restricted")
})

testthat::test_that("build_critical_n_binding handles 0-row layers cleanly", {
  empty_crit <- list(
    de = .critn_test_layer(
      numeric(),
      numeric(),
      numeric(),
      "critical_n_surplus",
      "de"
    ),
    gw = .critn_test_layer(
      numeric(),
      numeric(),
      numeric(),
      "critical_n_surplus",
      "gw"
    ),
    sw = .critn_test_layer(
      numeric(),
      numeric(),
      numeric(),
      "critical_n_surplus",
      "sw"
    )
  )
  empty_exc <- list(
    de = .critn_test_layer(numeric(), numeric(), numeric(), "exceedance", "de"),
    gw = .critn_test_layer(numeric(), numeric(), numeric(), "exceedance", "gw"),
    sw = .critn_test_layer(numeric(), numeric(), numeric(), "exceedance", "sw")
  )
  out0 <- whep::build_critical_n_binding(
    empty_crit,
    empty_exc,
    land_use = "ara"
  )
  testthat::expect_equal(nrow(out0), 0L)
  testthat::expect_equal(ncol(out0), 15L)
  testthat::expect_true(is.integer(out0$cell_id))
  testthat::expect_true(is.double(out0$binding_critical_kgn_ha))
  testthat::expect_true(is.character(out0$binding_threshold))
  testthat::expect_true(is.logical(out0$binding_matches_mi))

  # Empty optional mi alongside populated de/gw/sw.
  crit_empty_mi <- list(
    de = .critn_test_layer(0.25, 0.25, 10, "critical_n_surplus", "de"),
    gw = .critn_test_layer(0.25, 0.25, 20, "critical_n_surplus", "gw"),
    sw = .critn_test_layer(0.25, 0.25, 30, "critical_n_surplus", "sw"),
    mi = .critn_test_layer(
      numeric(),
      numeric(),
      numeric(),
      "critical_n_surplus",
      "mi"
    )
  )
  exc_one <- list(
    de = .critn_test_layer(0.25, 0.25, -1, "exceedance", "de"),
    gw = .critn_test_layer(0.25, 0.25, -1, "exceedance", "gw"),
    sw = .critn_test_layer(0.25, 0.25, -1, "exceedance", "sw")
  )
  out_mi0 <- whep::build_critical_n_binding(
    crit_empty_mi,
    exc_one,
    land_use = "ara"
  )
  testthat::expect_equal(nrow(out_mi0), 1L)
  testthat::expect_identical(out_mi0$binding_threshold, "deposition")
  testthat::expect_true(is.na(out_mi0$critical_mi_kgn_ha))
  testthat::expect_true(is.na(out_mi0$binding_matches_mi))

  # 0-row reproduced pass.
  empty_repro <- tibble::tibble(
    cell_id = integer(),
    lon = numeric(),
    lat = numeric(),
    critical_threshold = character(),
    critical_land_use = character(),
    critical_n_surplus_kgn_ha = numeric(),
    current_n_surplus_kgn_ha = numeric()
  )
  testthat::local_mocked_bindings(
    calculate_critical_n = function(...) empty_repro
  )
  out_r0 <- whep::build_critical_n_binding(
    land_use = "ara",
    dir = "archive",
    method = "reproduced"
  )
  testthat::expect_equal(nrow(out_r0), 0L)
})

testthat::test_that("build_critical_n_binding rejects intra-layer mixed and NA methods", {
  mk_mix <- function(var, th) {
    tibble::tibble(
      lon = c(0.25, 0.75),
      lat = c(0.25, 0.25),
      value = c(10, 20),
      critical_var = var,
      critical_threshold = th,
      critical_land_use = "ara",
      method_critical_n = c("archive", "reproduced")
    )
  }
  crit_mix <- list(
    de = mk_mix("critical_n_surplus", "de"),
    gw = mk_mix("critical_n_surplus", "gw"),
    sw = mk_mix("critical_n_surplus", "sw")
  )
  exc_mix <- list(
    de = mk_mix("exceedance", "de"),
    gw = mk_mix("exceedance", "gw"),
    sw = mk_mix("exceedance", "sw")
  )
  testthat::expect_error(
    whep::build_critical_n_binding(crit_mix, exc_mix, land_use = "ara"),
    class = "whep_critn_mixed_method"
  )

  crit_na <- list(
    de = .critn_test_layer(
      0.25,
      0.25,
      10,
      "critical_n_surplus",
      "de",
      method = NA_character_
    ),
    gw = .critn_test_layer(
      0.25,
      0.25,
      20,
      "critical_n_surplus",
      "gw",
      method = NA_character_
    ),
    sw = .critn_test_layer(
      0.25,
      0.25,
      30,
      "critical_n_surplus",
      "sw",
      method = NA_character_
    )
  )
  exc_na <- list(
    de = .critn_test_layer(
      0.25,
      0.25,
      -1,
      "exceedance",
      "de",
      method = NA_character_
    ),
    gw = .critn_test_layer(
      0.25,
      0.25,
      -1,
      "exceedance",
      "gw",
      method = NA_character_
    ),
    sw = .critn_test_layer(
      0.25,
      0.25,
      -1,
      "exceedance",
      "sw",
      method = NA_character_
    )
  )
  testthat::expect_error(
    whep::build_critical_n_binding(crit_na, exc_na, land_use = "ara"),
    class = "whep_critn_mixed_method"
  )
})

testthat::test_that("build_critical_n_binding validates container type and numeric values", {
  df <- data.frame(de = 1, gw = 2, sw = 3)
  testthat::expect_error(
    whep::build_critical_n_binding(df, df, land_use = "ara"),
    "named list"
  )

  crit_chr <- list(
    de = .critn_test_layer(0.25, 0.25, "5", "critical_n_surplus", "de"),
    gw = .critn_test_layer(0.25, 0.25, 10, "critical_n_surplus", "gw"),
    sw = .critn_test_layer(0.25, 0.25, 20, "critical_n_surplus", "sw")
  )
  exc_ok <- list(
    de = .critn_test_layer(0.25, 0.25, -1, "exceedance", "de"),
    gw = .critn_test_layer(0.25, 0.25, -1, "exceedance", "gw"),
    sw = .critn_test_layer(0.25, 0.25, -1, "exceedance", "sw")
  )
  testthat::expect_error(
    whep::build_critical_n_binding(crit_chr, exc_ok, land_use = "ara"),
    "numeric"
  )

  # All-NA logical values coerce cleanly to double NA_real_.
  crit_lgl <- list(
    de = .critn_test_layer(0.25, 0.25, NA, "critical_n_surplus", "de"),
    gw = .critn_test_layer(0.25, 0.25, NA, "critical_n_surplus", "gw"),
    sw = .critn_test_layer(0.25, 0.25, NA, "critical_n_surplus", "sw")
  )
  out_lgl <- whep::build_critical_n_binding(crit_lgl, exc_ok, land_use = "ara")
  testthat::expect_true(is.double(out_lgl$binding_critical_kgn_ha))
  testthat::expect_true(is.double(out_lgl$critical_de_kgn_ha))
  testthat::expect_true(is.na(out_lgl$binding_threshold))
})

testthat::test_that("build_critical_n_binding joins on cell_id despite sub-1e-9 coord drift and rejects duplicate cell_ids", {
  crit_drift <- list(
    de = .critn_test_layer(0.25, 0.25, 10, "critical_n_surplus", "de"),
    gw = .critn_test_layer(0.25 + 1e-12, 0.25, 20, "critical_n_surplus", "gw"),
    sw = .critn_test_layer(0.25, 0.25 - 1e-12, 30, "critical_n_surplus", "sw")
  )
  exc_drift <- list(
    de = .critn_test_layer(0.25, 0.25, -1, "exceedance", "de"),
    gw = .critn_test_layer(0.25, 0.25, -1, "exceedance", "gw"),
    sw = .critn_test_layer(0.25, 0.25, -1, "exceedance", "sw")
  )
  out_drift <- whep::build_critical_n_binding(
    crit_drift,
    exc_drift,
    land_use = "ara"
  )
  testthat::expect_equal(nrow(out_drift), 1L)
  testthat::expect_identical(out_drift$binding_threshold, "deposition")
  testthat::expect_equal(out_drift$critical_gw_kgn_ha, 20)
  testthat::expect_equal(out_drift$critical_sw_kgn_ha, 30)

  # Duplicate canonical cell_id within a layer must abort even with 1e-12 lon drift.
  crit_dup <- list(
    de = .critn_test_layer(
      c(0.25, 0.25 + 1e-12),
      c(0.25, 0.25),
      c(10, 15),
      "critical_n_surplus",
      "de"
    ),
    gw = .critn_test_layer(0.25, 0.25, 20, "critical_n_surplus", "gw"),
    sw = .critn_test_layer(0.25, 0.25, 30, "critical_n_surplus", "sw")
  )
  testthat::expect_error(
    whep::build_critical_n_binding(crit_dup, exc_drift, land_use = "ara"),
    "Duplicate cell keys"
  )
})

testthat::test_that("three-way non-negative tie with any missing exceedance stays NA", {
  lons <- c(0.25, 0.75, 1.25, 1.75)
  lats <- rep(0.25, 4L)
  crit <- list(
    de = .critn_test_layer(
      lons,
      lats,
      c(10, 10, 10, -5),
      "critical_n_surplus",
      "de"
    ),
    gw = .critn_test_layer(
      lons,
      lats,
      c(10, 10, 10, -5),
      "critical_n_surplus",
      "gw"
    ),
    sw = .critn_test_layer(
      lons,
      lats,
      c(10, 10, 10, -5),
      "critical_n_surplus",
      "sw"
    )
  )
  exc <- list(
    de = .critn_test_layer(
      lons,
      lats,
      c(-1, NA_real_, -1, -1),
      "exceedance",
      "de"
    ),
    gw = .critn_test_layer(
      lons,
      lats,
      c(NA_real_, -1, -1, NA_real_),
      "exceedance",
      "gw"
    ),
    sw = .critn_test_layer(lons, lats, c(5, -1, NaN, 5), "exceedance", "sw")
  )
  out <- whep::build_critical_n_binding(crit, exc, land_use = "ara")
  testthat::expect_identical(
    out$binding_threshold,
    c(NA_character_, NA_character_, NA_character_, "non_agricultural_floor")
  )
})

testthat::test_that(".critical_n_extensive_budget handles data.table, restricted access, and integer overflow", {
  base <- .critn_budget_fixture()
  dt <- data.table::as.data.table(base)
  cols_before <- names(dt)

  out_tb <- whep:::.critical_n_extensive_budget(base)
  out_dt <- whep:::.critical_n_extensive_budget(dt)
  testthat::expect_identical(out_dt, out_tb)
  testthat::expect_identical(names(dt), cols_before)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  out_dt0 <- whep:::.critical_n_extensive_budget(dt[0])
  testthat::expect_equal(nrow(out_dt0), 0L)
  testthat::expect_null(attr(out_dt0, ".internal.selfref"))

  # Unclassed tibble and data.table carrying data_access = "restricted".
  tb_r <- dplyr::mutate(base, data_access = "restricted")
  dt_r <- data.table::as.data.table(tb_r)
  out_r1 <- whep:::.critical_n_extensive_budget(tb_r)
  out_r2 <- whep:::.critical_n_extensive_budget(dt_r)
  testthat::expect_true(inherits(out_r1, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_r1), "restricted")
  testthat::expect_true(inherits(out_r2, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_r2), "restricted")
  testthat::expect_null(attr(out_r2, ".internal.selfref"))

  # Large integer columns must not overflow 32-bit int.
  int_df <- tibble::tibble(
    cell_id = 1L,
    a_tot_ha = 300000L,
    a_gr_ext_ha = 200000L,
    manure_ext_n_kg = 1000000000L,
    fix_ext_n_kg = 1000000000L,
    uptake_ext_n_kg = 500000000L,
    ndep_n_kg = 20000000L,
    nh3_tot_n_kg = 10000000L
  )
  out_int <- testthat::expect_no_warning(
    whep:::.critical_n_extensive_budget(int_df)
  )
  exp_dep <- 20000000 * (200000 / 300000)
  exp_inp <- 2e9 + exp_dep
  testthat::expect_equal(out_int$ext_input_n_kg, exp_inp)
  testthat::expect_equal(out_int$ext_surplus_n_kg, exp_inp - 5e8)

  nh3_big <- testthat::expect_no_warning(
    whep:::.critical_n_nh3_tot(1000000000L, 1000000000L, 1000000000L, 0L)
  )
  testthat::expect_equal(nh3_big, 3e9)
})

testthat::test_that(".critical_n_extensive_budget rejects negative/Inf areas and Inf flows", {
  base <- .critn_budget_fixture()

  neg_ext <- base
  neg_ext$a_gr_ext_ha[3] <- -100
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(neg_ext),
    class = "whep_critn_budget_bad_area"
  )

  neg_tot <- base
  neg_tot$a_tot_ha[3] <- -50
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(neg_tot),
    class = "whep_critn_budget_bad_area"
  )

  inf_area <- base
  inf_area$a_tot_ha[1] <- Inf
  inf_area$a_gr_ext_ha[1] <- Inf
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(inf_area),
    class = "whep_critn_budget_bad_area"
  )

  inf_flow <- base
  inf_flow$manure_ext_n_kg[1] <- Inf
  testthat::expect_error(
    whep:::.critical_n_extensive_budget(inf_flow),
    class = "whep_critn_budget_nonfinite_flow"
  )

  testthat::expect_error(
    whep:::.critical_n_extensive_budget(as.list(base)),
    "data frame"
  )
})

testthat::test_that("ESRI ASCII parser rejects malformed headers, overflow, and truncated bodies", {
  tmp <- withr::local_tempdir()

  short_hdr <- file.path(tmp, "short.asc")
  writeLines(c("ncols 3", "nrows 2"), short_hdr)
  testthat::expect_error(
    whep:::.read_asc_header(short_hdr),
    "Malformed ESRI ASCII header"
  )

  bad_num <- file.path(tmp, "bad_num.asc")
  writeLines(
    c(
      "ncols abc",
      "nrows 2",
      "xllcorner 0",
      "yllcorner 0",
      "cellsize 0.5",
      "NODATA_value -9999",
      "1 2"
    ),
    bad_num
  )
  testthat::expect_error(
    whep:::.read_esri_asc(bad_num),
    "Malformed ESRI ASCII header"
  )

  zero_dim <- file.path(tmp, "zero.asc")
  writeLines(
    c(
      "ncols 0",
      "nrows 2",
      "xllcorner 0",
      "yllcorner 0",
      "cellsize 0.5",
      "NODATA_value -9999",
      ""
    ),
    zero_dim
  )
  testthat::expect_error(
    whep:::.read_esri_asc(zero_dim),
    "Malformed ESRI ASCII header"
  )

  ovf_dim <- file.path(tmp, "ovf.asc")
  writeLines(
    c(
      "ncols 100000",
      "nrows 100000",
      "xllcorner 0",
      "yllcorner 0",
      "cellsize 0.5",
      "NODATA_value -9999",
      "1"
    ),
    ovf_dim
  )
  testthat::expect_error(
    whep:::.read_esri_asc(ovf_dim),
    "Invalid ESRI ASCII grid dimensions"
  )

  trunc_asc <- file.path(tmp, "trunc.asc")
  writeLines(
    c(
      "ncols 3",
      "nrows 2",
      "xllcorner 0",
      "yllcorner 0",
      "cellsize 0.5",
      "NODATA_value -9999",
      "10 20"
    ),
    trunc_asc
  )
  testthat::expect_error(
    whep:::.read_esri_asc(trunc_asc),
    "Truncated ESRI ASCII grid"
  )

  hdr <- c(
    ncols = 3,
    nrows = 2,
    xllcorner = 0,
    yllcorner = 0,
    cellsize = 0.5,
    nodata_value = -9999
  )
  testthat::expect_error(
    whep:::.asc_to_grid(c(10, 20), hdr),
    "Truncated ESRI ASCII grid"
  )

  # .critn_has_source_geometry() returns FALSE cleanly on corrupted headers.
  bad_dir <- file.path(tmp, "bad_geom")
  target <- file.path(
    bad_dir,
    "extracted",
    whep:::.critn_archive_root(),
    "Output_files",
    "Critical N surpluses"
  )
  dir.create(target, recursive = TRUE)
  writeLines("corrupted", file.path(target, "nsur_crit_mi_all_ph.asc"))
  testthat::expect_false(
    whep:::.critn_has_source_geometry(
      bad_dir,
      "critical_n_surplus",
      "mi",
      "all"
    )
  )
  testthat::expect_false(whep:::.critn_is_canonical_header(c(ncols = 720)))

  # Canonical 720x360 grassland reader aborts on truncated files.
  gl_root <- file.path(tmp, "gl_trunc")
  gl_in <- file.path(gl_root, "Input_files")
  dir.create(gl_in, recursive = TRUE)
  canon_hdr <- c(
    "ncols 720",
    "nrows 360",
    "xllcorner -180",
    "yllcorner -90",
    "cellsize 0.5",
    "NODATA_value -9999"
  )
  writeLines(c(canon_hdr, "100 200"), file.path(gl_in, "a_tot.asc"))
  testthat::expect_error(
    whep:::.critical_n_grassland_layers(gl_root),
    "Truncated ESRI ASCII grid"
  )
})

testthat::test_that(".critn_grassland_check_mixed tolerates NA and .critn_extract_7z guards NULL bin", {
  ok <- tibble::tibble(a_gr_int_ha = c(NA_real_, 10), a_gr_ext_ha = c(5, 0))
  testthat::expect_invisible(whep:::.critn_grassland_check_mixed(ok))

  bad <- tibble::tibble(a_gr_int_ha = c(NA_real_, 10), a_gr_ext_ha = c(5, 2))
  testthat::expect_error(
    whep:::.critn_grassland_check_mixed(bad),
    class = "whep_critn_mixed_grassland"
  )

  res <- testthat::expect_no_warning(
    whep:::.critn_extract_7z("a.7z", tempdir(), bin = NULL)
  )
  testthat::expect_false(res)
})

testthat::test_that("extensive budget obeys mass-balance, monotonicity, and permutation invariants", {
  base <- .critn_budget_fixture()
  out <- whep:::.critical_n_extensive_budget(base)

  # Exact algebraic identities on every extensive cell.
  ext <- base$a_gr_ext_ha > 0
  dep_corr <- pmax(base$ndep_n_kg[ext], base$nh3_tot_n_kg[ext])
  dep_ext <- dep_corr * base$a_gr_ext_ha[ext] / base$a_tot_ha[ext]
  testthat::expect_equal(
    out$ext_input_n_kg[ext],
    base$manure_ext_n_kg[ext] + base$fix_ext_n_kg[ext] + dep_ext
  )
  testthat::expect_equal(
    out$ext_surplus_n_kg[ext],
    out$ext_input_n_kg[ext] - base$uptake_ext_n_kg[ext]
  )
  testthat::expect_equal(
    out$ext_input_kgn_ha[ext] * base$a_gr_ext_ha[ext],
    out$ext_input_n_kg[ext]
  )
  testthat::expect_equal(
    out$ext_surplus_kgn_ha[ext] * base$a_gr_ext_ha[ext],
    out$ext_surplus_n_kg[ext]
  )

  # Row-permutation invariance.
  perm <- c(4L, 2L, 1L, 3L)
  out_perm <- whep:::.critical_n_extensive_budget(base[perm, ])
  testthat::expect_identical(
    dplyr::arrange(out_perm, .data$cell_id),
    dplyr::arrange(out, .data$cell_id)
  )

  # Monotonicity: higher ndep increases/maintains input & surplus; higher uptake lowers surplus 1:1.
  up_ndep <- dplyr::mutate(base, ndep_n_kg = .data$ndep_n_kg + 1000)
  out_ndep <- whep:::.critical_n_extensive_budget(up_ndep)
  testthat::expect_true(all(out_ndep$ext_input_n_kg >= out$ext_input_n_kg))
  testthat::expect_true(all(out_ndep$ext_surplus_n_kg >= out$ext_surplus_n_kg))

  up_upt <- dplyr::mutate(
    base,
    uptake_ext_n_kg = dplyr::if_else(
      .data$a_gr_ext_ha > 0,
      .data$uptake_ext_n_kg + 100,
      .data$uptake_ext_n_kg
    )
  )
  out_upt <- whep:::.critical_n_extensive_budget(up_upt)
  testthat::expect_equal(
    out_upt$ext_surplus_n_kg[ext],
    out$ext_surplus_n_kg[ext] - 100
  )
})

testthat::test_that("build_critical_n_binding satisfies argmin, uniqueness, and permutation invariants", {
  lons <- c(-179.75, 0.25, 179.75, -179.75, 179.75, 10.25, 20.25)
  lats <- c(89.75, 0.25, 89.75, -89.75, -89.75, 15.25, -15.25)
  vals <- list(
    de = c(5, 40, 30, 10, 20, 7, -3),
    gw = c(9, 12, 30, 10, 25, 7, -3),
    sw = c(9, 50, -4, 15, 20, 7, -3),
    mi = c(5, 12, -4, 10, 18, 7, -3)
  )
  crit <- purrr::imap(vals, \(v, th) {
    .critn_test_layer(lons, lats, v, "critical_n_surplus", th)
  })
  exc <- purrr::imap(
    list(
      de = c(-1, 2, 3, -1, 0, -2, 1),
      gw = c(-1, 2, 3, -1, 0, -2, 1),
      sw = c(-1, 2, 3, -1, 0, -2, 1)
    ),
    \(v, th) .critn_test_layer(lons, lats, v, "exceedance", th)
  )

  out <- whep::build_critical_n_binding(crit, exc, land_use = "ara")
  testthat::expect_equal(anyDuplicated(out$cell_id), 0L)
  testthat::expect_identical(out$cell_id, sort(out$cell_id))

  # Argmin invariant on every row.
  mins <- pmin(
    out$critical_de_kgn_ha,
    out$critical_gw_kgn_ha,
    out$critical_sw_kgn_ha
  )
  testthat::expect_equal(out$binding_critical_kgn_ha, mins)

  # Shuffling row order in every layer yields bit-identical output.
  perms <- list(
    c(7L, 2L, 5L, 1L, 6L, 3L, 4L),
    c(3L, 6L, 1L, 7L, 4L, 2L, 5L),
    c(5L, 4L, 3L, 2L, 1L, 7L, 6L),
    c(2L, 1L, 4L, 3L, 6L, 5L, 7L)
  )
  crit_shuf <- purrr::map2(crit, perms, \(df, p) df[p, ])
  exc_shuf <- purrr::map2(exc, perms[seq_len(3L)], \(df, p) df[p, ])
  out_shuf <- whep::build_critical_n_binding(
    crit_shuf,
    exc_shuf,
    land_use = "ara"
  )
  testthat::expect_identical(out_shuf, out)
})

testthat::test_that("read_critical_n canonical corner cell keys round-trip exactly", {
  corners <- tibble::tribble(
    ~lon,     ~lat,   ~value,
    -179.75,   89.75, 1,
     179.75,   89.75, 2,
    -179.75,  -89.75, 3,
     179.75,  -89.75, 4
  )
  out <- whep::read_critical_n(data = corners)
  testthat::expect_identical(out$source_row, c(1L, 1L, 360L, 360L))
  testthat::expect_identical(out$source_col, c(1L, 720L, 1L, 720L))
  testthat::expect_identical(
    out$cell_id,
    c(1L, 720L, 359L * 720L + 1L, 360L * 720L)
  )
  testthat::expect_equal(-179.75 + (out$source_col - 1L) * 0.5, out$lon)
  testthat::expect_equal(89.75 - (out$source_row - 1L) * 0.5, out$lat)
})
