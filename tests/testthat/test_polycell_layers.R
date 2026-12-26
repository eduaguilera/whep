# Tests for the polycell input layers (plan
# `plans/2026-08-03-polycell-spatial-support.md`, DA-6, DA-9, DA-17).
#
# The real layers are multi-hundred-megabyte local files behind environment
# variables, so what is exercised here is the reader contract: the GLWD
# class-to-fraction derivation, the s2 repair the ice layer needs, and the path
# resolution that must abort with an instruction rather than a hardcoded
# machine path.

# A tiny GLWD-shaped class raster: 4x4 source pixels aggregating 2:1 onto a
# 2x2 grid, so every aggregated cell averages exactly four source pixels and
# the expected fraction is countable by hand rather than asserted from a run.
#
# The temporary directory is created HERE against the CALLER's frame. Passing
# `withr::local_tempdir()` in as an argument instead ties its lifetime to this
# function, so it is deleted the moment the fixture is written and every test
# then reports a missing raster.
pcl_write_glwd <- function(classes, area_pct = NULL) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  v2 <- file.path(dir, "GLWD", "GLWD_v2", "GLWD_v2_0_combined_classes")
  dir.create(v2, recursive = TRUE, showWarnings = FALSE)
  # 0.25-degree source pixels, so the 0.5-degree aggregation factor is 2 and
  # each output cell averages exactly four of them. An extent that made the
  # source already 0.5 degrees would give a factor of 1 and silently test no
  # aggregation at all.
  r <- terra::rast(
    nrows = 4L,
    ncols = 4L,
    xmin = 0,
    xmax = 1,
    ymin = 0,
    ymax = 1,
    crs = "EPSG:4326",
    vals = classes
  )
  terra::writeRaster(r, file.path(v2, "GLWD_v2_0_main_class.tif"))
  if (!is.null(area_pct)) {
    terra::writeRaster(
      terra::setValues(r, area_pct),
      file.path(v2, "GLWD_v2_0_area_pct.tif")
    )
  }
  dir
}

testthat::test_that("only lake and river classes count as inland water", {
  skip_if_not_installed("terra")
  # Row 1: classes 1, 2, 3, 7 -- all water. Row 2: 17, 25, 28, 33 -- palustrine
  # wetland, peatland, mangrove and rice paddies, none of them open water.
  # Rows 3-4: dryland. Each output cell averages a water pixel pair and a
  # non-water pair, so the top two read 0.5 and the bottom two 0.
  dir <- pcl_write_glwd(
    classes = c(1L, 2L, 3L, 7L, 17L, 25L, 28L, 33L, rep(0L, 8L))
  )

  water <- whep::glwd_water_fraction(file.path(dir, "GLWD"))

  testthat::expect_equal(attr(water, "glwd_version"), "v2")
  testthat::expect_setequal(water$water_frac, c(0.5, 0.5, 0, 0))
})

testthat::test_that("a wetland-only cell carries no inland water at all", {
  skip_if_not_installed("terra")
  # The distinction the class list exists to make: these are land that is wet,
  # and `build_polycell_support()` books them under `land_area_ha`. A reader
  # that took "any GLWD class" would return 1 here.
  dir <- pcl_write_glwd(
    classes = rep(c(17L, 25L, 28L, 33L), 4L)
  )

  water <- whep::glwd_water_fraction(file.path(dir, "GLWD"))

  testthat::expect_true(all(water$water_frac == 0))
})

testthat::test_that("area_pct weights a partially covered source pixel", {
  skip_if_not_installed("terra")
  # Every source pixel is a lake, but each covers only half its pixel, so the
  # aggregated fraction is 0.5 rather than 1. Without the weighting this reads
  # 1 and every partially wet cell is over-counted.
  dir <- pcl_write_glwd(
    classes = rep(1L, 16L),
    area_pct = rep(50, 16L)
  )

  water <- whep::glwd_water_fraction(file.path(dir, "GLWD"))

  testthat::expect_true(all(abs(water$water_frac - 0.5) < 1e-9))
})

testthat::test_that("an uncovered cell is dry rather than NA", {
  skip_if_not_installed("terra")
  # `NA` here would propagate into `land_area_ha` and delete the cell's land,
  # so a cell the raster says nothing about has to read as 0.
  dir <- pcl_write_glwd(
    classes = c(rep(1L, 4L), rep(NA_integer_, 12L))
  )

  water <- whep::glwd_water_fraction(file.path(dir, "GLWD"))

  testthat::expect_false(anyNA(water$water_frac))
  testthat::expect_true(all(water$water_frac >= 0 & water$water_frac <= 1))
})

testthat::test_that("no-data divides by the whole cell, not by its land", {
  skip_if_not_installed("terra")
  # A coastal cell: two lake pixels and two the raster has no data for. The
  # water covers half the CELL, and `water_frac` is a fraction of the whole
  # cell, so the answer is 0.5.
  #
  # The no-data has to arrive through `area_pct`, which is where it arrives in
  # the real layer: `terra::classify(others = 0)` already folds an NA CLASS to
  # zero, so a fixture that only blanks the class raster passes under either
  # aggregation and tests nothing. Blanking `area_pct` is what reintroduces NA
  # into the weighted mask.
  #
  # Averaging over the non-NA pixels alone returns 1.0 -- the cell reads as
  # entirely water because the ocean half was dropped from the denominator
  # rather than counted as dry. That is the +6.4% coastal inflation this
  # aggregation carried while it lived in `prepare_spatialize_all.R`.
  # The water and the no-data must fall in the SAME aggregation block to bite:
  # the top-left 2x2 is rows 1-2 of columns 1-2, so it holds two lake pixels
  # over two whose `area_pct` is absent.
  dir <- pcl_write_glwd(
    classes = c(
      1L,
      1L,
      0L,
      0L,
      1L,
      1L,
      0L,
      0L,
      rep(0L, 8L)
    ),
    area_pct = c(
      100,
      100,
      100,
      100,
      NA,
      NA,
      100,
      100,
      rep(100, 8L)
    )
  )

  water <- whep::glwd_water_fraction(file.path(dir, "GLWD"))

  testthat::expect_equal(max(water$water_frac), 0.5)
})

testthat::test_that("sampling at given cells returns those cells", {
  skip_if_not_installed("terra")
  dir <- pcl_write_glwd(classes = rep(1L, 16L))
  cells <- tibble::tibble(lon = c(0.5, 1.5), lat = c(1.5, 0.5))

  water <- whep::glwd_water_fraction(file.path(dir, "GLWD"), cells = cells)

  testthat::expect_equal(water$lon, cells$lon)
  testthat::expect_equal(water$lat, cells$lat)
})

testthat::test_that("a directory with no GLWD raster says how to fetch one", {
  testthat::skip_if_not_installed("terra")
  testthat::expect_error(
    whep::glwd_water_fraction(withr::local_tempdir()),
    "download_hydrology"
  )
})

testthat::test_that("layer readers name the environment variable they need", {
  withr::local_envvar(
    WHEP_LPJML_INPUT_DIR = "",
    WHEP_NATURALEARTH_DIR = "",
    WHEP_LUH2_DIR = ""
  )

  testthat::expect_error(
    whep::read_glwd_water(),
    "WHEP_LPJML_INPUT_DIR"
  )
  testthat::expect_error(
    whep:::.whep_layer_dir(NULL, "WHEP_MISSING_DIR", "a layer"),
    "WHEP_MISSING_DIR"
  )
})

testthat::test_that("s2-invalid polygons are repaired, classified and kept", {
  testthat::skip_if_not_installed("sf")

  # A bow-tie ring is invalid under both engines; a ring carrying a repeated
  # vertex is what `sf::st_intersection()` itself emits on the antimeridian,
  # and s2 then refuses to read its own output back. Both must be classified,
  # not crashed on.
  bowtie <- sf::st_polygon(list(cbind(
    c(0, 1, 0, 1, 0),
    c(0, 1, 1, 0, 0)
  )))
  duplicated_vertex <- sf::st_polygon(list(cbind(
    c(10, 10.5, 10.5, 10.5, 10, 10),
    c(45, 45, 45, 45.5, 45.5, 45)
  )))
  clean <- sf::st_polygon(list(cbind(
    c(20, 20.5, 20.5, 20, 20),
    c(45, 45, 45.5, 45.5, 45)
  )))

  fixed <- whep:::.s2_repair(
    sf::st_sfc(bowtie, duplicated_vertex, clean, crs = 4326)
  )

  testthat::expect_equal(fixed$status[[3L]], "ok")
  testthat::expect_true(all(fixed$status %in% c("ok", "repaired")))
  # Every repaired geometry is now readable by the spherical engine, and the
  # clean one is untouched.
  testthat::expect_equal(
    as.numeric(sf::st_area(fixed$geom[[3L]] |> sf::st_sfc(crs = 4326))),
    as.numeric(sf::st_area(sf::st_sfc(clean, crs = 4326)))
  )
  testthat::expect_true(all(is.finite(as.numeric(sf::st_area(fixed$geom)))))
})

testthat::test_that("read_polycell_support prefers a local parquet", {
  testthat::skip_if_not_installed("sf")

  dir <- withr::local_tempdir()
  path <- file.path(dir, "support.parquet")
  support <- suppressWarnings(whep::build_polycell_support(
    years = 2015L,
    geometries = whep::polycell_example_geometries()
  ))
  nanoparquet::write_parquet(support, path)
  withr::local_envvar(WHEP_POLYCELL_SUPPORT_PATH = path)

  # `require_layers = FALSE` because this block is about which SOURCE the
  # reader prefers, and the example build supplies no water or ice layer, which
  # the default now refuses -- see the whep#1010 block below.
  testthat::expect_equal(
    whep::read_polycell_support(require_layers = FALSE)$polycell_id,
    support$polycell_id
  )
  testthat::expect_error(
    whep::read_polycell_support(path = file.path(dir, "absent.parquet")),
    "not found"
  )
})

# whep#803 — the reader is the consumer-side half of the overlap contract ------

testthat::test_that("the reader returns the partition unless asked", {
  testthat::skip_if_not_installed("sf")

  # A support table may carry aggregate polities, whose polygons cover their
  # members'. Every consumer of this table sums hectares over it, so the
  # DEFAULT decides whether admitting an aggregate upstream is a new capability
  # or a silent double count in a caller that never asked for one.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "support.parquet")
  support <- tibble::tribble(
    ~polycell_id, ~polity_code, ~polity_area_ha, ~support_role,
    "WES@1", "WES-2000-2020", 100, "partition",
    "EAS@1", "EAS-2000-2020", 150, "partition",
    "AGG@1", "AGG-2000-2020", 250, "overlap"
  )
  nanoparquet::write_parquet(support, path)

  testthat::expect_equal(
    whep::read_polycell_support(path = path)$polycell_id,
    c("WES@1", "EAS@1")
  )
  testthat::expect_equal(
    whep::read_polycell_support(path = path, role = "overlap")$polycell_id,
    "AGG@1"
  )
  testthat::expect_equal(
    nrow(whep::read_polycell_support(path = path, role = "all")),
    3L
  )
  # Summing the partition is the cell's territory once; summing everything
  # counts the members twice, which is what the default exists to prevent.
  testthat::expect_equal(
    sum(whep::read_polycell_support(path = path)$polity_area_ha),
    250
  )
})

testthat::test_that("a support with no role column is all partition", {
  testthat::skip_if_not_installed("sf")

  # Every polycell published before whep#803 has no `support_role` column, and
  # every row of it partitions its cell. It must answer "partition" with all of
  # itself rather than with nothing -- and it must ABORT on "overlap" rather
  # than hand back zero rows, because a consumer asking for a reporting
  # bucket's territory and silently receiving none reports the bucket as having
  # no land, which is the failure whep#803 exists to fix.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "legacy.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = c("WES@1", "EAS@1"),
      polity_area_ha = c(100, 150)
    ),
    path
  )

  testthat::expect_equal(
    nrow(whep::read_polycell_support(path = path)),
    2L
  )
  testthat::expect_equal(
    nrow(whep::read_polycell_support(path = path, role = "all")),
    2L
  )
  testthat::expect_error(
    whep::read_polycell_support(path = path, role = "overlap"),
    class = "whep_polycell_no_overlap_layer"
  )
  testthat::expect_error(
    whep::read_polycell_support(path = path, role = "nonsense")
  )
})

# whep#1010 — the reader refuses a support built without its layers ----------

testthat::test_that("a support stamped without a layer is refused", {
  # `water` and `ice` zero-fill, so a pin can ship with every lake, river and
  # glacier inside a polity booked as land, and the table's own arithmetic
  # cannot see it: the identity `polity_area_ha == land + inland_water + ice`
  # holds to 0 ha either way. It happened twice (whep#885, whep#1010), and the
  # second time 2015 land was 534.9 Mha (+4.1%) too high. So the reader checks
  # the STAMP, which is a label no arithmetic can satisfy.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dry.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = "WES@1",
      polity_area_ha = 100,
      land_area_ha = 100,
      inland_water_ha = 0,
      ice_area_ha = 0,
      layers_supplied = "none"
    ),
    path
  )

  testthat::expect_error(
    whep::read_polycell_support(path = path),
    class = "whep_polycell_absent_layers"
  )
  # Named so the message says which layer is missing rather than that
  # something is wrong.
  testthat::expect_error(
    whep::read_polycell_support(path = path),
    "inland water"
  )
  # A caller that needs the territory and not the split says so.
  testthat::expect_equal(
    nrow(whep::read_polycell_support(path = path, require_layers = FALSE)),
    1L
  )
})

testthat::test_that("a partial stamp names only the layer that is missing", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "wet_only.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = "WES@1",
      polity_area_ha = 100,
      land_area_ha = 80,
      inland_water_ha = 20,
      ice_area_ha = 0,
      layers_supplied = "water"
    ),
    path
  )

  testthat::expect_error(
    whep::read_polycell_support(path = path),
    class = "whep_polycell_absent_layers"
  )
  testthat::expect_error(
    whep::read_polycell_support(path = path),
    "^(?!.*inland water).*ice",
    perl = TRUE
  )
})

testthat::test_that("a full stamp is accepted", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "sound.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = "WES@1",
      polity_area_ha = 100,
      land_area_ha = 70,
      inland_water_ha = 20,
      ice_area_ha = 10,
      layers_supplied = "ice,water"
    ),
    path
  )

  testthat::expect_equal(nrow(whep::read_polycell_support(path = path)), 1L)
})

testthat::test_that("an unstamped support falls back to the columns", {
  # Every polycell published before whep#1010 carries no `layers_supplied`, so
  # the check for those is the one property a zero-fill has and a real layer
  # does not: the column is zero in EVERY row. This is the shape of the pin
  # whep#1010 found on `main` -- 484,314 rows, zero in both columns, the
  # identity satisfied exactly.
  dir <- withr::local_tempdir()
  dry <- file.path(dir, "legacy_dry.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = c("WES@1", "EAS@1"),
      polity_area_ha = c(100, 150),
      land_area_ha = c(100, 150),
      inland_water_ha = c(0, 0),
      ice_area_ha = c(0, 0)
    ),
    dry
  )
  testthat::expect_error(
    whep::read_polycell_support(path = dry),
    class = "whep_polycell_absent_layers"
  )

  # The identity the deployed pin satisfied, on the same rows, to make the
  # point that it cannot separate the two cases.
  refused <- whep::read_polycell_support(path = dry, require_layers = FALSE)
  testthat::expect_equal(
    refused$land_area_ha + refused$inland_water_ha + refused$ice_area_ha,
    refused$polity_area_ha
  )

  sound <- file.path(dir, "legacy_sound.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = c("WES@1", "EAS@1"),
      polity_area_ha = c(100, 150),
      land_area_ha = c(90, 130),
      inland_water_ha = c(10, 0),
      ice_area_ha = c(0, 20)
    ),
    sound
  )
  testthat::expect_equal(nrow(whep::read_polycell_support(path = sound)), 2L)
})

testthat::test_that("the check is scale-free, not a magnitude floor", {
  # This reader also serves `WHEP_POLYCELL_SUPPORT_PATH`, which is how a
  # single-country development build is used before it is published. A global
  # floor of 1,000 Mha of inland water would refuse every one of those, so the
  # whole-table floors live in the publication gate
  # (`inst/scripts/verify_polycell_support.R`, S-A0) and the reader asserts
  # only that the layers are not identically zero.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tiny.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = "WES@1",
      polity_area_ha = 100,
      land_area_ha = 99.998,
      inland_water_ha = 0.001,
      ice_area_ha = 0.001
    ),
    path
  )

  testthat::expect_equal(nrow(whep::read_polycell_support(path = path)), 1L)
})

testthat::test_that("a support with no area columns is not this check's business", {
  # The whep#803 role fixtures carry `polity_area_ha` alone. A table with no
  # `inland_water_ha` column is not a zero-filled layer, it is a projection,
  # and the consumers that name the column are the ones to answer for it.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "projection.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(polycell_id = "WES@1", polity_area_ha = 100),
    path
  )

  testthat::expect_equal(nrow(whep::read_polycell_support(path = path)), 1L)
})

testthat::test_that("an empty support is not a zero-filled layer", {
  # Zero rows is a filter that matched nothing, not a missing input, and
  # aborting on it would turn `any(x > 0)` into a trap for a legitimately
  # empty read.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "empty.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = character(),
      polity_area_ha = numeric(),
      land_area_ha = numeric(),
      inland_water_ha = numeric(),
      ice_area_ha = numeric()
    ),
    path
  )

  testthat::expect_equal(nrow(whep::read_polycell_support(path = path)), 0L)
})

testthat::test_that("sampled centres land on WHEP's canonical half-degree grid", {
  skip_if_not_installed("terra")
  # `terra::xyFromCell()` walks out from the raster origin and accumulates float
  # error, so it returns -130.25 as -130.24999999999994. The polycells form
  # their centres as `k * 0.5 + 0.25` exactly and the two are joined on
  # `c("lon", "lat")`, so a drift far below printing precision is enough to miss
  # every cell -- which it did: 36 of 720 longitudes matched and the build
  # reported 0.00 Mha of inland water worldwide.
  dir <- pcl_write_glwd(classes = rep(1L, 16L))

  water <- whep::glwd_water_fraction(file.path(dir, "GLWD"))

  canonical <- floor(water$lon / 0.5) * 0.5 + 0.25
  testthat::expect_identical(water$lon, canonical)
  testthat::expect_identical(water$lat, floor(water$lat / 0.5) * 0.5 + 0.25)
})

# whep#908. The pin is a build artefact of `whep::polities`, and the two have
# drifted apart three times (whep#890, whep#905, whep#908) -- each found by a
# consumer tripping over a missing territory, never by a check. This is the
# check. It is deliberately a WARNING and not an abort: a stale pin is usable,
# and aborting would break every reader on a refresh nobody has run yet.
testthat::test_that("reading a pin behind the vocabulary names the missing polities", {
  support <- tibble::tibble(
    polycell_id = 1:2,
    polity_code = c("AAA-1900-2000", "BBB-1900-2000"),
    cell_id = 1:2,
    start_year = c(1900L, 1900L),
    end_year = c(2000L, 2000L)
  )
  prepared <- tibble::tibble(
    polity_code = c("AAA-1900-2000", "BBB-1900-2000", "ZZZ-2010-2025")
  )
  testthat::with_mocked_bindings(
    testthat::expect_warning(
      whep:::.warn_polycell_vintage(support),
      "ZZZ-2010-2025"
    ),
    .pcs_prepare_polities = function(...) prepared,
    .package = "whep"
  )

  # ...and stays silent when the pin covers the vocabulary. Without this half
  # the guard could warn unconditionally and still pass the assertion above.
  testthat::with_mocked_bindings(
    testthat::expect_silent(whep:::.warn_polycell_vintage(support)),
    .pcs_prepare_polities = function(...) prepared[1:2, ],
    .package = "whep"
  )

  # A pin carrying MORE than the vocabulary is not a staleness: a retired polity
  # keeps its cells until the next regeneration, and warning about that would
  # cry wolf on every upstream retirement.
  testthat::with_mocked_bindings(
    testthat::expect_silent(whep:::.warn_polycell_vintage(support)),
    .pcs_prepare_polities = function(...) prepared[1, ],
    .package = "whep"
  )
})

testthat::test_that(".warn_polycell_vintage ignores subnational polities", {
  testthat::skip_if_not_installed("sf")

  pol <- sf::st_drop_geometry(whep::polities)
  no_poly <- whep:::.polities_without_polygon()
  is_live <- whep:::.polity_is_live(pol$wiki_status)
  world_codes <- unique(pol$polity_code[
    is_live &
      !(pol$polity_type %in% c("aggregate", "subnational")) &
      !(pol$polity_code %in% no_poly)
  ])
  sub_codes <- unique(pol$polity_code[
    is_live &
      pol$polity_type %in% "subnational" &
      !(pol$polity_code %in% no_poly)
  ])
  testthat::expect_gt(length(sub_codes), 0L)

  support <- tibble::tibble(polity_code = world_codes)
  testthat::expect_silent(whep:::.warn_polycell_vintage(support))

  missing_one <- world_codes[[1L]]
  trimmed <- support[support$polity_code != missing_one, , drop = FALSE]
  testthat::expect_warning(
    whep:::.warn_polycell_vintage(trimmed),
    paste0("1 polity.*", missing_one)
  )
})

testthat::test_that(".half_degree_centre snaps positive, negative, and jittered coords", {
  # Canonical half-degree centres with terra::xyFromCell() float drift
  testthat::expect_identical(
    whep:::.half_degree_centre(c(
      -179.75,
      -130.24999999999994,
      -0.25,
      0.25,
      179.75
    )),
    c(-179.75, -130.25, -0.25, 0.25, 179.75)
  )

  # Quarter-degree LUH2 centres collapse onto their enclosing 0.5-degree cell
  testthat::expect_identical(
    whep:::.half_degree_centre(c(-0.375, -0.125, 0.125, 0.375)),
    c(-0.25, -0.25, 0.25, 0.25)
  )

  # Near-zero negative coordinates stay in the [-0.5, 0) cell
  testthat::expect_identical(
    whep:::.half_degree_centre(c(-1e-15, 0, 1e-15)),
    c(-0.25, 0.25, 0.25)
  )
})

testthat::test_that(".warn_polycell_vintage checks overlap-layer polities when present (#1317)", {
  testthat::skip_if_not_installed("sf")

  pol <- sf::st_drop_geometry(whep::polities)
  no_poly <- whep:::.polities_without_polygon()
  is_live <- whep:::.polity_is_live(pol$wiki_status)
  xw_codes <- unique(whep::polity_area_crosswalk$polity_code[
    !is.na(whep::polity_area_crosswalk$polity_code)
  ])
  part_codes <- unique(pol$polity_code[
    is_live &
      !(pol$polity_type %in% c("aggregate", "subnational")) &
      !(pol$polity_code %in% no_poly)
  ])
  ov_codes <- unique(pol$polity_code[
    is_live &
      (pol$polity_type %in%
        "aggregate" |
        (pol$polity_type %in% "subnational" & pol$polity_code %in% xw_codes)) &
      !(pol$polity_code %in% no_poly)
  ])
  full_support <- dplyr::bind_rows(
    tibble::tibble(polity_code = part_codes, support_role = "partition"),
    tibble::tibble(polity_code = ov_codes, support_role = "overlap")
  )
  testthat::expect_silent(whep:::.warn_polycell_vintage(full_support))

  # Dropping Viet Nam's aggregate or Morocco's crosswalk subnational fires a
  # vintage warning naming both polities.
  dropped <- full_support[
    !(full_support$polity_code %in% c("F237-1954-1975", "MAR-XESH-1975-2025")),
    ,
    drop = FALSE
  ]
  testthat::expect_warning(
    whep:::.warn_polycell_vintage(dropped),
    "F237-1954-1975.*MAR-XESH-1975-2025"
  )
})

testthat::test_that(".polycell_vintage_codes matches .pcs_prepare_polities exactly", {
  testthat::skip_if_not_installed("sf")
  attrs <- sf::st_drop_geometry(whep::polities)
  pol_lite <- sf::st_set_geometry(
    attrs,
    sf::st_sfc(rep(list(sf::st_point()), nrow(attrs)), crs = 4326)
  )
  for (agg in c("exclude", "overlap_layer")) {
    fast_codes <- whep:::.polycell_vintage_codes(agg)
    ref_codes <- whep:::.pcs_prepare_polities(
      pol_lite,
      aggregates = agg,
      exclude_subnational = TRUE
    )$polity_code
    testthat::expect_identical(fast_codes, ref_codes)
  }
})

testthat::test_that(".luh2_static_to_half_degree preserves restricted provenance and drops selfref", {
  native <- tibble::tribble(
    ~lon,   ~lat,   ~icwtr, ~carea_ha, ~data_access,
    -0.375, -0.375, 0.25,   100,       "restricted",
    -0.125, -0.125, 0.50,   200,       "restricted",
     0.125,  0.125, NA,     100,       "restricted"
  ) |>
    whep::whep_carry_access()
  out <- whep:::.luh2_static_to_half_degree(native)
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_s3_class(out, "whep_restricted_tbl")
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$terrestrial_ha, 75 + 100)

  empty_out <- whep:::.luh2_static_to_half_degree(native[3L, ])
  testthat::expect_identical(whep::whep_data_access(empty_out), "restricted")
  testthat::expect_equal(nrow(empty_out), 0L)
})

# ---- Offline invariants & edge cases ----------------------------------------

testthat::test_that("glwd_water_fraction handles v1 classes, v2 precedence, and 50pct exclusion", {
  testthat::skip_if_not_installed("terra")
  dir <- withr::local_tempdir()
  glwd_dir <- file.path(dir, "GLWD")
  v2_dir <- file.path(glwd_dir, "GLWD_v2")
  dir.create(v2_dir, recursive = TRUE)

  # Top-left 2x2 has classes 1, 2, 3, 7: under v1 only 1 and 3 count (0.5);
  # under v2 all four count (1.0).
  r_v1 <- terra::rast(
    nrows = 4L,
    ncols = 4L,
    xmin = 0,
    xmax = 1,
    ymin = 0,
    ymax = 1,
    crs = "EPSG:4326",
    vals = c(1L, 2L, 0L, 0L, 3L, 7L, 0L, 0L, rep(0L, 8L))
  )
  terra::writeRaster(r_v1, file.path(glwd_dir, "glwd_3.tif"))
  # A 50pct file inside GLWD_v2 must be ignored, falling back to v1.
  terra::writeRaster(
    terra::setValues(r_v1, rep(1L, 16L)),
    file.path(v2_dir, "GLWD_v2_0_main_class_50pct.tif")
  )
  # area_pct is ignored for v1.
  terra::writeRaster(
    terra::setValues(r_v1, rep(10, 16L)),
    file.path(v2_dir, "GLWD_v2_0_area_pct.tif")
  )

  w_v1 <- whep::glwd_water_fraction(glwd_dir)
  testthat::expect_identical(attr(w_v1, "glwd_version"), "v1")
  testthat::expect_equal(max(w_v1$water_frac), 0.5)
  testthat::expect_equal(sum(w_v1$water_frac), 0.5)

  # Once a non-50pct v2 raster exists, v2 takes precedence and area_pct applies.
  terra::writeRaster(r_v1, file.path(v2_dir, "GLWD_v2_0_main_class.tif"))
  w_v2 <- whep::glwd_water_fraction(glwd_dir)
  testthat::expect_identical(attr(w_v2, "glwd_version"), "v2")
  testthat::expect_equal(max(w_v2$water_frac), 0.1)

  # Only a 50pct raster with no v1 aborts cleanly.
  only_50 <- withr::local_tempdir()
  only_v2 <- file.path(only_50, "GLWD_v2")
  dir.create(only_v2, recursive = TRUE)
  terra::writeRaster(
    r_v1,
    file.path(only_v2, "GLWD_v2_0_combined_50pct.tif")
  )
  testthat::expect_error(
    whep::glwd_water_fraction(only_50),
    "download_hydrology"
  )
})

testthat::test_that("glwd_water_fraction enforces [0,1] bounds and edge cell inputs", {
  testthat::skip_if_not_installed("terra")
  # Out-of-range area_pct values clamp strictly to [0, 1].
  dir <- pcl_write_glwd(
    classes = rep(1L, 16L),
    area_pct = c(rep(150, 8L), rep(-25, 8L))
  )
  w_clamped <- whep::glwd_water_fraction(file.path(dir, "GLWD"))
  testthat::expect_true(all(w_clamped$water_frac >= 0))
  testthat::expect_true(all(w_clamped$water_frac <= 1))
  testthat::expect_setequal(w_clamped$water_frac, c(0, 1))

  # 0-row cells returns typed 0-row tibble.
  empty_cells <- tibble::tibble(lon = double(), lat = double())
  w_empty <- whep::glwd_water_fraction(
    file.path(dir, "GLWD"),
    cells = empty_cells
  )
  testthat::expect_s3_class(w_empty, "tbl_df")
  testthat::expect_identical(nrow(w_empty), 0L)
  testthat::expect_named(w_empty, c("lon", "lat", "water_frac"))

  # data.table cells matches tibble cells identically and returns a tibble.
  c_tbl <- tibble::tibble(lon = c(0.25, 0.75), lat = c(0.75, 0.25))
  c_dt <- data.table::as.data.table(c_tbl)
  w_tbl <- whep::glwd_water_fraction(file.path(dir, "GLWD"), cells = c_tbl)
  w_dt <- whep::glwd_water_fraction(file.path(dir, "GLWD"), cells = c_dt)
  testthat::expect_identical(w_dt, w_tbl)
  testthat::expect_false(data.table::is.data.table(w_dt))

  # Out-of-bounds, NA, and Inf cell coordinates coalesce cleanly to 0.
  odd_cells <- tibble::tibble(
    lon = c(NA_real_, Inf, -50, 0.25),
    lat = c(0.25, 0.25, 0.25, NA_real_)
  )
  w_odd <- whep::glwd_water_fraction(file.path(dir, "GLWD"), cells = odd_cells)
  testthat::expect_equal(w_odd$water_frac, rep(0, 4L))

  # Missing required column in cells aborts.
  testthat::expect_error(
    whep::glwd_water_fraction(
      file.path(dir, "GLWD"),
      cells = tibble::tibble(lon = 0.25)
    ),
    "lat"
  )

  # read_glwd_water works via explicit dir and env var, and aborts on missing dir.
  w_dir <- whep::read_glwd_water(dir = dir)
  withr::local_envvar(WHEP_LPJML_INPUT_DIR = dir)
  w_env <- whep::read_glwd_water()
  testthat::expect_identical(w_dir, w_env)
  testthat::expect_error(
    whep::read_glwd_water(dir = file.path(dir, "no_such_dir")),
    "missing directory"
  )
})

testthat::test_that("read_glaciated_areas reprojects, repairs, and records unrepaired features", {
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_not_installed("terra")

  withr::local_envvar(WHEP_NATURALEARTH_DIR = "")
  testthat::expect_error(
    whep::read_glaciated_areas(),
    "WHEP_NATURALEARTH_DIR"
  )

  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep::read_glaciated_areas(dir = empty_dir),
    "not found"
  )

  # Write a real shapefile in EPSG:3857 containing one valid + one bow-tie ring.
  ne_dir <- withr::local_tempdir()
  shp_dir <- file.path(ne_dir, "ne_10m_glaciated_areas")
  dir.create(shp_dir, recursive = TRUE)
  p_ok <- sf::st_polygon(list(cbind(c(0, 1, 1, 0, 0), c(0, 0, 1, 1, 0))))
  p_bt <- sf::st_polygon(list(cbind(c(2, 3, 2, 3, 2), c(0, 1, 1, 0, 0))))
  sf_src <- sf::st_sf(
    name = c("ok", "bt"),
    geometry = sf::st_sfc(p_ok, p_bt, crs = 4326)
  ) |>
    sf::st_transform(3857)
  sf::write_sf(sf_src, file.path(shp_dir, "ne_10m_glaciated_areas.shp"))

  glac <- whep::read_glaciated_areas(dir = ne_dir)
  testthat::expect_equal(sf::st_crs(glac)$epsg, 4326L)
  testthat::expect_identical(nrow(glac), 2L)
  testthat::expect_identical(glac$s2_repaired, c(FALSE, TRUE))
  testthat::expect_identical(nrow(attr(glac, "unrepaired")), 0L)

  # 0-row sf input returns 0-row sf with empty unrepaired tibble.
  sf_zero <- whep:::.repair_s2_polygons(glac[0L, ])
  testthat::expect_identical(nrow(sf_zero), 0L)
  testthat::expect_identical(sf_zero$s2_repaired, logical())
  testthat::expect_identical(nrow(attr(sf_zero, "unrepaired")), 0L)

  # Feature staying s2-invalid warns, is excluded, and reports geodesic area_ha.
  sf_two <- sf::st_sf(
    id = c(1L, 2L),
    geometry = sf::st_sfc(
      p_ok,
      sf::st_polygon(list(cbind(c(2, 3, 3, 2, 2), c(0, 0, 1, 1, 0)))),
      crs = 4326
    )
  )
  testthat::local_mocked_bindings(
    .s2_repair = function(geom) list(geom = geom, status = c("ok", "invalid")),
    .package = "whep"
  )
  testthat::expect_warning(
    repaired <- whep:::.repair_s2_polygons(sf_two),
    "stayed invalid"
  )
  testthat::expect_identical(nrow(repaired), 1L)
  unrep <- attr(repaired, "unrepaired")
  testthat::expect_identical(unrep$feature, 2L)
  testthat::expect_gt(unrep$area_ha, 0)
})

testthat::test_that("read_luh2_terrestrial conserves terrestrial area and handles edge cases", {
  testthat::skip_if_not_installed("ncdf4")

  # Vintage validation and env-var aborts.
  testthat::expect_error(
    whep::read_luh2_terrestrial(vintage = "unknown"),
    class = "rlang_error"
  )
  withr::local_envvar(WHEP_LUH2_DIR = "", WHEP_LUH2_V2H_DIR = "")
  testthat::expect_error(
    whep::read_luh2_terrestrial("GCB2022"),
    "WHEP_LUH2_DIR"
  )
  testthat::expect_error(
    whep::read_luh2_terrestrial("v2h"),
    "WHEP_LUH2_V2H_DIR"
  )
  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep::read_luh2_terrestrial("GCB2022", dir = empty_dir),
    "not found"
  )

  # Helper to build synthetic staticData_quarterdeg.nc.
  write_luh2 <- function(dir, ic_mat, ca_mat) {
    lon_v <- c(-0.375, -0.125, 0.125, 0.375)
    lat_v <- c(-0.375, -0.125)
    d_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon_v)
    d_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat_v)
    v_ic <- ncdf4::ncvar_def("icwtr", "1", list(d_lon, d_lat), missval = 1e20)
    v_ca <- ncdf4::ncvar_def("carea", "km2", list(d_lon, d_lat), missval = 1e20)
    nc <- ncdf4::nc_create(
      file.path(dir, "staticData_quarterdeg.nc"),
      list(v_ic, v_ca)
    )
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    ncdf4::ncvar_put(nc, v_ic, ic_mat)
    ncdf4::ncvar_put(nc, v_ca, ca_mat)
  }

  luh_dir <- withr::local_tempdir()
  ic_vals <- c(0, 0.5, 1, NA_real_, 0.25, 0.75, 0, 0)
  ca_vals <- rep(10, 8L)
  expected_ha <- sum((1 - ic_vals) * ca_vals * 100, na.rm = TRUE)
  write_luh2(
    luh_dir,
    matrix(ic_vals, nrow = 4L, ncol = 2L),
    matrix(ca_vals, nrow = 4L, ncol = 2L)
  )

  out <- whep::read_luh2_terrestrial("v2h", dir = luh_dir)
  testthat::expect_identical(attr(out, "luh2_vintage"), "v2h")
  testthat::expect_equal(sum(out$terrestrial_ha), expected_ha)
  testthat::expect_true(all(out$terrestrial_ha >= 0))
  testthat::expect_identical(out$lon, c(-0.25, 0.25))
  testthat::expect_identical(out$lat, c(-0.25, -0.25))
  testthat::expect_null(dim(out$lon))
  testthat::expect_null(dim(out$lat))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))

  # All-NA static NetCDF returns 0-row typed tibble with vintage attribute.
  na_dir <- withr::local_tempdir()
  write_luh2(
    na_dir,
    matrix(NA_real_, nrow = 4L, ncol = 2L),
    matrix(10, nrow = 4L, ncol = 2L)
  )
  out_na <- whep::read_luh2_terrestrial("GCB2022", dir = na_dir)
  testthat::expect_identical(nrow(out_na), 0L)
  testthat::expect_named(out_na, c("lon", "lat", "terrestrial_ha"))
  testthat::expect_identical(attr(out_na, "luh2_vintage"), "GCB2022")

  # .luh2_static_to_half_degree handles data.table, single row, 0-row, and NaN.
  dt_in <- data.table::data.table(
    lon = c(-0.375, 0.125),
    lat = c(-0.375, 0.125),
    icwtr = c(0.4, NaN),
    carea_ha = c(500, 200)
  )
  dt_snap <- data.table::copy(dt_in)
  dt_out <- whep:::.luh2_static_to_half_degree(dt_in)
  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_s3_class(dt_out, "tbl_df")
  testthat::expect_null(attr(dt_out, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(dt_out$terrestrial_ha, 300)

  zero_out <- whep:::.luh2_static_to_half_degree(dt_in[0L])
  testthat::expect_identical(nrow(zero_out), 0L)
})

testthat::test_that("read_polycell_support handles mocked pin, role edge cases, and subnational reads", {
  # Table with support_role carrying only partition rows aborts on role = "overlap".
  dir <- withr::local_tempdir()
  part_path <- file.path(dir, "part_only.parquet")
  nanoparquet::write_parquet(
    tibble::tribble(
      ~polycell_id, ~polity_code,    ~polity_area_ha, ~support_role, ~layers_supplied,
      "A@1",        "AAA-1900-2025", 100,             "partition",   "ice,water",
      "B@1",        "BBB-1900-2025", 50,              NA_character_, "ice,water"
    ),
    part_path
  )
  part_res <- whep::read_polycell_support(path = part_path, role = "partition")
  testthat::expect_identical(nrow(part_res), 2L)
  testthat::expect_error(
    whep::read_polycell_support(path = part_path, role = "overlap"),
    class = "whep_polycell_no_overlap_layer"
  )

  # Mocked pin path exercises vintage check, layer guard, role split, and restricted access.
  withr::local_envvar(WHEP_POLYCELL_SUPPORT_PATH = "")
  pin_tbl <- tibble::tribble(
    ~polycell_id, ~polity_code,    ~polity_area_ha, ~land_area_ha,
    ~inland_water_ha, ~ice_area_ha, ~support_role, ~layers_supplied,
    "A@1",        "AAA-1900-2025", 100,             70,
    20,               10,           "partition",   "ice,water",
    "B@1",        "BBB-1900-2025", 200,             160,
    30,               10,           "overlap",     "ice,water"
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))

  testthat::with_mocked_bindings(
    {
      out_part <- whep::read_polycell_support(role = "partition")
      out_ov <- whep::read_polycell_support(role = "overlap")
      out_all <- whep::read_polycell_support(role = "all")
      testthat::expect_identical(out_part$polycell_id, "A@1")
      testthat::expect_identical(out_ov$polycell_id, "B@1")
      testthat::expect_identical(nrow(out_all), 2L)
      testthat::expect_identical(whep::whep_data_access(out_part), "restricted")
      testthat::expect_identical(whep::whep_data_access(out_ov), "restricted")
      testthat::expect_identical(whep::whep_data_access(out_all), "restricted")
    },
    whep_read_file = function(alias, version = NULL, ...) pin_tbl,
    .pcs_prepare_polities = function(...) {
      tibble::tibble(polity_code = c("AAA-1900-2025", "BBB-1900-2025"))
    },
    .package = "whep"
  )

  # Zero-filled pin cites the requested version in the absent-layers error.
  dry_pin <- dplyr::mutate(
    pin_tbl,
    inland_water_ha = 0,
    ice_area_ha = 0,
    layers_supplied = "none"
  )
  testthat::with_mocked_bindings(
    testthat::expect_error(
      whep::read_polycell_support(version = "20260101T000000Z-test"),
      "20260101T000000Z-test",
      class = "whep_polycell_absent_layers"
    ),
    whep_read_file = function(alias, version = NULL, ...) dry_pin,
    .pcs_prepare_polities = function(...) {
      tibble::tibble(polity_code = c("AAA-1900-2025", "BBB-1900-2025"))
    },
    .package = "whep"
  )

  # Failing pin read aborts with guidance.
  testthat::with_mocked_bindings(
    testthat::expect_error(
      whep::read_polycell_support(),
      "WHEP_POLYCELL_SUPPORT_PATH"
    ),
    whep_read_file = function(...) stop("pin unavailable"),
    .package = "whep"
  )

  # .read_subnational_support: local file, env var, missing file, mocked pin.
  sub_path <- file.path(dir, "sub.parquet")
  nanoparquet::write_parquet(
    dplyr::select(pin_tbl, -"support_role"),
    sub_path
  )
  testthat::expect_identical(
    nrow(whep:::.read_subnational_support(path = sub_path)),
    2L
  )
  withr::local_envvar(WHEP_POLYCELL_SUBNATIONAL_PATH = sub_path)
  testthat::expect_identical(nrow(whep:::.read_subnational_support()), 2L)
  testthat::expect_error(
    whep:::.read_subnational_support(path = file.path(dir, "absent.parquet")),
    "not found"
  )

  withr::local_envvar(WHEP_POLYCELL_SUBNATIONAL_PATH = "")
  testthat::with_mocked_bindings(
    {
      sub_out <- whep:::.read_subnational_support()
      testthat::expect_s3_class(sub_out, "tbl_df")
      testthat::expect_identical(whep::whep_data_access(sub_out), "restricted")
    },
    whep_read_file = function(alias, ...) pin_tbl,
    .package = "whep"
  )
  testthat::with_mocked_bindings(
    testthat::expect_error(
      whep:::.read_subnational_support(),
      class = "whep_level_subnational_missing"
    ),
    whep_read_file = function(...) stop("missing subnational pin"),
    .package = "whep"
  )
})

# ---- Regression tests for mechanical fixes ----------------------------------

testthat::test_that("0-row stamped polycell support passes supplied-layers gate", {
  dir <- withr::local_tempdir()
  empty_path <- file.path(dir, "empty_stamped.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = character(),
      polity_area_ha = numeric(),
      land_area_ha = numeric(),
      inland_water_ha = numeric(),
      ice_area_ha = numeric(),
      layers_supplied = character()
    ),
    empty_path
  )

  out_main <- whep::read_polycell_support(path = empty_path)
  testthat::expect_s3_class(out_main, "tbl_df")
  testthat::expect_identical(nrow(out_main), 0L)
  testthat::expect_true("layers_supplied" %in% names(out_main))

  out_sub <- whep:::.read_subnational_support(path = empty_path)
  testthat::expect_s3_class(out_sub, "tbl_df")
  testthat::expect_identical(nrow(out_sub), 0L)

  # Negative control: non-empty support with NA stamp still aborts.
  na_path <- file.path(dir, "na_stamped.parquet")
  nanoparquet::write_parquet(
    tibble::tibble(
      polycell_id = "A@1",
      polity_area_ha = 100,
      land_area_ha = 100,
      inland_water_ha = 0,
      ice_area_ha = 0,
      layers_supplied = NA_character_
    ),
    na_path
  )
  testthat::expect_error(
    whep::read_polycell_support(path = na_path),
    class = "whep_polycell_absent_layers"
  )
})

testthat::test_that("glwd_water_fraction propagates restricted provenance from cells", {
  testthat::skip_if_not_installed("terra")
  dir <- pcl_write_glwd(classes = rep(1L, 16L))
  glwd_dir <- file.path(dir, "GLWD")

  pub_cells <- tibble::tibble(lon = c(0.25, 0.75), lat = c(0.75, 0.25))
  res_cells <- whep::whep_carry_access(
    pub_cells,
    tibble::tibble(data_access = "restricted")
  )
  out_pub <- whep::glwd_water_fraction(glwd_dir, cells = pub_cells)
  out_res <- whep::glwd_water_fraction(glwd_dir, cells = res_cells)

  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")
  testthat::expect_identical(attr(out_res, "glwd_version"), "v2")
  testthat::expect_equal(out_res$water_frac, out_pub$water_frac)

  empty_res <- whep::whep_carry_access(
    tibble::tibble(lon = double(), lat = double()),
    tibble::tibble(data_access = "restricted")
  )
  out_empty <- whep::glwd_water_fraction(glwd_dir, cells = empty_res)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
})
