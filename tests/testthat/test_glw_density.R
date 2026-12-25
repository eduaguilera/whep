# Tests for R/glw_density.R (plan T15a-ii, the GLW3 data mechanism).
#
# Nothing here reaches the network or a `WHEP_*` path. The raster leg
# writes its own tiny GeoTIFF into a temporary directory and passes it
# through `glw_dir`; the crosswalk and aggregation legs are plain tibbles
# and need no terra at all. Every test that could otherwise inherit a real
# `WHEP_GLW3_DIR` from the developer's machine unsets it first.

# --- fixtures ---------------------------------------------------------

# A minimal crosswalk exercising both rules at once: one species feeding
# two groups (cattle) and two species feeding one group (sheep + goats).
glw_test_crosswalk <- function() {
  tibble::tribble(
    ~glw_species, ~glw_code, ~species_group,
    "cattle",     "Ct",      "cattle_dairy",
    "cattle",     "Ct",      "cattle_non_dairy",
    "sheep",      "Sh",      "sheep_goats",
    "goats",      "Gt",      "sheep_goats"
  )
}

# Per-cell head counts as `.read_glw_species()` returns them.
glw_test_counts <- function() {
  tibble::tribble(
    ~lon,   ~lat, ~heads, ~glw_species,
    10.25, 40.25,    100, "cattle",
    10.75, 40.25,     40, "cattle",
    10.25, 40.25,      7, "sheep",
    10.25, 40.25,      3, "goats",
    10.75, 40.25,      5, "goats"
  )
}

# A 12 x 12 five-arcmin raster over one degree square, so it aggregates to
# exactly four 0.5-degree cells. Values 1..144 in row-major order from the
# north, which makes each block sum checkable by hand.
#
# `values` and `extent` are arguments so that a variant of the raster is
# built in memory and written once. Reading a GeoTIFF back, editing its
# values and writing over the path while the `SpatRaster` still holds the
# file open is a Windows/GDAL hazard: the write can fail or truncate, and
# it did so once in eighteen runs of this file.
glw_write_test_raster <- function(
  dir,
  code = "Ct",
  variant = "Da",
  values = seq_len(144),
  extent = c(10, 11, 40, 41)
) {
  raster <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = extent[[1]],
    xmax = extent[[2]],
    ymin = extent[[3]],
    ymax = extent[[4]],
    crs = "EPSG:4326"
  )
  terra::values(raster) <- values
  path <- file.path(dir, sprintf("5_%s_2010_%s.tif", code, variant))
  terra::writeRaster(raster, path, overwrite = TRUE)
  path
}

# --- the packaged crosswalk -------------------------------------------

test_that("the packaged crosswalk covers the eight GLW3 species", {
  crosswalk <- whep:::.read_glw_crosswalk()

  expect_true(all(
    c("glw_species", "glw_code", "species_group") %in% names(crosswalk)
  ))
  expect_setequal(
    unique(crosswalk$glw_species),
    c(
      "buffaloes",
      "cattle",
      "chickens",
      "ducks",
      "goats",
      "horses",
      "pigs",
      "sheep"
    )
  )
  # One file per species, so exactly one code each.
  expect_equal(
    dplyr::n_distinct(crosswalk$glw_species),
    nrow(dplyr::distinct(crosswalk, glw_species, glw_code))
  )
})

test_that("camels and other are absent from the crosswalk by design", {
  crosswalk <- whep:::.read_glw_crosswalk()

  # GLW3 has no camel and no catch-all layer, so those groups must not
  # appear: build_gridded_livestock(proxy_method = "glw3") aborts naming
  # them rather than giving them another species' geography.
  expect_false(any(c("camels", "other") %in% crosswalk$species_group))
  mapped <- unique(crosswalk$species_group)
  groups <- unique(whep:::.read_livestock_mapping()$species_group)
  expect_setequal(setdiff(groups, mapped), c("camels", "other"))
})

test_that("poultry takes the duck layer, never the chicken one", {
  # WHEP's `poultry` group is ducks + geese/guinea fowls + turkeys
  # (inst/extdata/livestock_mapping.csv); chickens have their own two
  # groups. Feeding chickens into `poultry` as well replaced a duck-delta
  # geography with a chicken-dominated one (whep#1000, task T15a-iii).
  crosswalk <- whep:::.read_glw_crosswalk()

  poultry <- dplyr::filter(crosswalk, species_group == "poultry")
  expect_setequal(poultry$glw_species, "ducks")
  chickens <- dplyr::filter(crosswalk, glw_species == "chickens")
  expect_setequal(
    chickens$species_group,
    c("chickens_broilers", "chickens_layers")
  )
})

test_that("a chicken-dominated cell does not capture poultry mass", {
  counts <- tibble::tribble(
    ~lon,   ~lat, ~heads, ~glw_species,
    10.25, 40.25,    500, "ducks",
    10.75, 40.25,  90000, "chickens"
  )

  out <- whep:::.apply_glw_crosswalk(
    counts,
    whep:::.read_glw_crosswalk()
  )

  poultry <- dplyr::filter(out, species_group == "poultry")
  expect_equal(poultry$lon, 10.25)
  expect_equal(poultry$density, 500)
})

test_that("a crosswalk with two codes for one species is refused", {
  bad <- dplyr::mutate(
    glw_test_crosswalk(),
    glw_code = c("Ct", "XX", "Sh", "Gt")
  )

  expect_error(
    whep:::.check_glw_crosswalk(bad),
    "glw_code"
  )
})

test_that("a duplicated crosswalk row is refused, not deduplicated", {
  bad <- dplyr::bind_rows(
    glw_test_crosswalk(),
    dplyr::slice(glw_test_crosswalk(), 1)
  )

  expect_error(
    whep:::.check_glw_crosswalk(bad),
    "duplicated"
  )
})

test_that("a crosswalk missing a required column aborts", {
  expect_error(
    whep:::.check_glw_crosswalk(
      dplyr::select(glw_test_crosswalk(), -glw_code)
    ),
    "glw_code"
  )
})

# --- the crosswalk rules ----------------------------------------------

test_that("one GLW species feeding two groups gives each the same count", {
  out <- whep:::.apply_glw_crosswalk(
    glw_test_counts(),
    glw_test_crosswalk()
  )

  dairy <- dplyr::filter(out, species_group == "cattle_dairy")
  non_dairy <- dplyr::filter(out, species_group == "cattle_non_dairy")
  expect_equal(dairy$density, c(100, 40))
  expect_equal(non_dairy$density, c(100, 40))
})

test_that("two GLW species feeding one group are summed", {
  out <- whep:::.apply_glw_crosswalk(
    glw_test_counts(),
    glw_test_crosswalk()
  )

  sheep_goats <- out |>
    dplyr::filter(species_group == "sheep_goats") |>
    dplyr::arrange(lon)
  expect_equal(sheep_goats$lon, c(10.25, 10.75))
  # 7 sheep + 3 goats in the first cell, goats only in the second.
  expect_equal(sheep_goats$density, c(10, 5))
})

test_that("the crosswalk output is exactly the engine's contract", {
  out <- whep:::.apply_glw_crosswalk(
    glw_test_counts(),
    glw_test_crosswalk()
  )

  expect_named(out, c("lon", "lat", "species_group", "density"))
  expect_true(all(out$density > 0))
  # The engine's own input check must accept it for the groups it covers.
  expect_silent(
    whep:::.check_livestock_proxy_inputs(
      "glw3",
      out,
      c("cattle_dairy", "cattle_non_dairy", "sheep_goats")
    )
  )
})

test_that("a group with no positive count is dropped", {
  counts <- dplyr::mutate(
    glw_test_counts(),
    heads = dplyr::if_else(glw_species == "cattle", 0, heads)
  )

  out <- whep:::.apply_glw_crosswalk(counts, glw_test_crosswalk())

  expect_false(any(
    c("cattle_dairy", "cattle_non_dairy") %in% out$species_group
  ))
  expect_setequal(out$species_group, "sheep_goats")
})

test_that("counts missing a contract column abort", {
  expect_error(
    whep:::.apply_glw_crosswalk(
      dplyr::select(glw_test_counts(), -heads),
      glw_test_crosswalk()
    ),
    "heads"
  )
})

# --- the aggregation factor -------------------------------------------

test_that("five arc-minutes tiles a 0.5-degree cell six times", {
  expect_identical(whep:::.glw_agg_factor(c(1 / 12, 1 / 12)), 6L)
  expect_identical(whep:::.glw_agg_factor(c(0.25, 0.25)), 2L)
  expect_identical(whep:::.glw_agg_factor(c(0.5, 0.5)), 1L)
})

test_that("a resolution that does not tile the cell aborts", {
  expect_error(whep:::.glw_agg_factor(c(0.3, 0.3)), "tile")
  # Coarser than the target: aggregating would invent detail.
  expect_error(whep:::.glw_agg_factor(c(1, 1)), "tile")
})

test_that("a non-square grid aborts", {
  expect_error(whep:::.glw_agg_factor(c(1 / 12, 1 / 6)), "square")
})

# --- alignment to WHEP's grid -----------------------------------------

test_that("a raster offset from WHEP's grid aborts naming the offset", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  # Same 1/12-degree pixels, shifted 0.1 degrees east and north. The
  # resolution check passes; the blocks would aggregate onto centres
  # 10.35/10.85 and 40.35/40.85, off WHEP's 0.5-degree centres, and the
  # engine's inner join on (lon, lat) would then drop the whole species.
  glw_write_test_raster(dir, extent = c(10.1, 11.1, 40.1, 41.1))

  expect_error(
    whep::read_glw_density(
      species = "cattle",
      glw_dir = dir,
      crosswalk = glw_test_crosswalk()
    ),
    "0\\.1"
  )
})

test_that("the alignment check names every edge that is off the grid", {
  skip_if_not_installed("terra")
  shifted <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = 10.1,
    xmax = 11.1,
    ymin = 40,
    ymax = 41,
    crs = "EPSG:4326"
  )

  err <- expect_error(whep:::.check_glw_alignment(shifted))
  message <- conditionMessage(err)
  expect_match(message, "xmin")
  expect_match(message, "xmax")
  # The y edges are on the grid, so they must not be reported.
  expect_false(grepl("ymin", message, fixed = TRUE))
})

test_that("an extent that is not whole WHEP cells aborts", {
  skip_if_not_installed("terra")
  # Nine rows of 1/12 degree: the extent is 0.75 degrees tall, so the
  # bottom block would be half a cell and its truncated sum would travel
  # as a full cell's head count.
  partial <- terra::rast(
    nrows = 9,
    ncols = 12,
    xmin = 10,
    xmax = 11,
    ymin = 40,
    ymax = 40.75,
    crs = "EPSG:4326"
  )

  expect_error(whep:::.check_glw_alignment(partial), "ymax")
})

test_that("a raster on WHEP's grid passes the alignment check", {
  skip_if_not_installed("terra")
  aligned <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = 10,
    xmax = 11,
    ymin = 40,
    ymax = 41,
    crs = "EPSG:4326"
  )

  expect_null(whep:::.check_glw_alignment(aligned))
})

# --- file naming and directory resolution -----------------------------

test_that("the variant selects the published file name", {
  expect_identical(whep:::.glw_file_name("Ct", "DA"), "5_Ct_2010_Da.tif")
  expect_identical(whep:::.glw_file_name("Dk", "AW"), "6_Dk_2010_Aw.tif")
})

test_that("an unset WHEP_GLW3_DIR aborts naming the download script", {
  withr::local_envvar(WHEP_GLW3_DIR = "")

  expect_error(
    whep::read_glw_density(species = "cattle"),
    "download_glw3"
  )
})

test_that("glw_dir wins over WHEP_GLW3_DIR, which is what the doc says", {
  # Both directories exist, so nothing but the precedence decides which
  # one comes back. Every other test here sets `WHEP_GLW3_DIR = ""`, so
  # reversing the two lines of `.resolve_glw_dir()` left the suite green
  # while a run silently read a different GLW3 vintage than it was asked
  # for.
  root <- withr::local_tempdir()
  env_dir <- file.path(root, "envdir")
  arg_dir <- file.path(root, "argdir")
  dir.create(env_dir)
  dir.create(arg_dir)
  withr::local_envvar(WHEP_GLW3_DIR = env_dir)

  expect_identical(whep:::.resolve_glw_dir(arg_dir), arg_dir)
  expect_identical(whep:::.resolve_glw_dir(NULL), env_dir)
})

test_that("a directory that does not exist aborts naming it", {
  withr::local_envvar(WHEP_GLW3_DIR = "")
  missing_dir <- file.path(withr::local_tempdir(), "absent")

  expect_error(
    whep::read_glw_density(species = "cattle", glw_dir = missing_dir),
    "does not exist"
  )
})

test_that("an unknown species aborts listing the known ones", {
  expect_error(
    whep:::.select_glw_species("llamas", glw_test_crosswalk()),
    "llamas"
  )
  expect_error(
    whep:::.select_glw_species("llamas", glw_test_crosswalk()),
    "cattle"
  )
})

test_that("NULL species reads every species in the crosswalk", {
  expect_setequal(
    whep:::.select_glw_species(NULL, glw_test_crosswalk()),
    c("cattle", "goats", "sheep")
  )
})

test_that("a missing raster aborts naming the paths searched", {
  # `read_glw_density()` demands terra before it looks for any file, so
  # without terra installed this reaches the terra abort and never the
  # path one. Guarded so the test skips there instead of failing.
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()

  expect_error(
    whep::read_glw_density(
      species = "cattle",
      glw_dir = dir,
      crosswalk = glw_test_crosswalk()
    ),
    "5_Ct_2010_Da.tif"
  )
})

test_that("terra is demanded before any raster path is searched", {
  # This ordering is why the test above has to be guarded: on a machine
  # without terra the terra abort wins and the path is never looked for.
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .require_terra_for_glw = function() {
      cli::cli_abort("terra sentinel")
    }
  )

  expect_error(
    whep::read_glw_density(
      species = "cattle",
      glw_dir = dir,
      crosswalk = glw_test_crosswalk()
    ),
    "terra sentinel"
  )
})

test_that("GLW3 raster entry points check terra via rlang::check_installed", {
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  record <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang"
  )

  expect_error(
    whep::read_glw_density(
      species = "cattle",
      glw_dir = dir,
      crosswalk = glw_test_crosswalk()
    ),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, "terra")

  record$pkg <- NULL
  expect_error(
    whep:::.read_glw_species("cattle", glw_test_crosswalk(), dir, "DA"),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, "terra")

  record$pkg <- NULL
  expect_error(
    whep:::.check_glw_alignment(NULL),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, "terra")
})

# --- the raster path --------------------------------------------------

test_that("a 12 x 12 raster block-sums to four 0.5-degree cells", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  glw_write_test_raster(dir)

  out <- whep::read_glw_density(
    species = "cattle",
    glw_dir = dir,
    crosswalk = glw_test_crosswalk()
  )

  expect_named(
    out,
    c("lon", "lat", "species_group", "density", "glw_variant")
  )
  expect_setequal(
    out$species_group,
    c("cattle_dairy", "cattle_non_dairy")
  )
  dairy <- dplyr::filter(out, species_group == "cattle_dairy")
  expect_equal(nrow(dairy), 4L)
  # Cell centres are WHEP's, not the source raster's.
  expect_setequal(dairy$lon, c(10.25, 10.75))
  expect_setequal(dairy$lat, c(40.25, 40.75))
  # The north-west block holds rows 1-6, columns 1-6 of 1..144:
  # sum over r in 0..5 of (72r + 21) = 1206.
  north_west <- dplyr::filter(dairy, lon == 10.25, lat == 40.75)
  expect_equal(north_west$density, 1206)
  # The four blocks partition the raster, so they sum to sum(1:144).
  expect_equal(sum(dairy$density), sum(seq_len(144)))
})

test_that("a raster in a GLW3 subdirectory of glw_dir is found", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  parent <- withr::local_tempdir()
  dir.create(file.path(parent, "GLW3"))
  glw_write_test_raster(file.path(parent, "GLW3"))

  out <- whep::read_glw_density(
    species = "cattle",
    glw_dir = parent,
    crosswalk = glw_test_crosswalk()
  )

  expect_equal(nrow(out), 8L)
})

test_that("missing pixels are skipped, not turned into a missing cell", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  values <- seq_len(144)
  # Blank one pixel of the north-west block and the whole north-east one.
  values[1L] <- NA
  values[c(7:12, 19:24, 31:36, 43:48, 55:60, 67:72)] <- NA
  glw_write_test_raster(dir, values = values)

  out <- whep::read_glw_density(
    species = "cattle",
    glw_dir = dir,
    crosswalk = glw_test_crosswalk()
  ) |>
    dplyr::filter(species_group == "cattle_dairy")

  # The north-west block loses only the blanked pixel, not the cell.
  north_west <- dplyr::filter(out, lon == 10.25, lat == 40.75)
  expect_equal(north_west$density, 1206 - 1)
  # The all-missing block yields no row at all.
  expect_equal(nrow(dplyr::filter(out, lon == 10.75, lat == 40.75)), 0L)
  expect_equal(nrow(out), 3L)
})

test_that("the AW variant reads its own file, never the DA one", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  glw_write_test_raster(dir, variant = "Da")

  # Only the dasymetric raster is on disk, so the areal-weighted read must
  # abort rather than fall back to it.
  expect_error(
    whep::read_glw_density(
      species = "cattle",
      variant = "AW",
      glw_dir = dir,
      crosswalk = glw_test_crosswalk()
    ),
    "6_Ct_2010_Aw.tif"
  )
})

test_that("an unknown variant aborts", {
  expect_error(
    whep::read_glw_density(variant = "Da"),
    class = "rlang_error"
  )
})

# --- which GLW3 product a run allocated on ----------------------------
#
# The `glw_variant` column, the `method_livestock_proxy` label it becomes
# and the `livestock_glw_variant` run override are one mechanism, so they
# are tested together here rather than split across three files. The
# helpers they exercise live in `R/spatialize_livestock.R` and
# `R/run_spatialize.R`.

test_that("the returned table records which product was read", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  glw_write_test_raster(dir, variant = "Da")

  out <- whep::read_glw_density(
    species = "cattle",
    glw_dir = dir,
    crosswalk = glw_test_crosswalk()
  )

  expect_true("glw_variant" %in% names(out))
  expect_setequal(out$glw_variant, "DA")
})

test_that("the areal-weighted read records itself, not the default", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  # `.glw_file_name()` builds `6_Ct_2010_Aw.tif` for the AW variant.
  raster <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = 10,
    xmax = 11,
    ymin = 40,
    ymax = 41,
    crs = "EPSG:4326"
  )
  terra::values(raster) <- seq_len(144)
  terra::writeRaster(raster, file.path(dir, "6_Ct_2010_Aw.tif"))

  out <- whep::read_glw_density(
    species = "cattle",
    variant = "AW",
    glw_dir = dir,
    crosswalk = glw_test_crosswalk()
  )

  expect_setequal(out$glw_variant, "AW")
})

test_that("the proxy method column names the product, not just glw3", {
  density <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    species_group = "pigs",
    density = 1,
    glw_variant = "DA"
  )

  expect_identical(
    whep:::.livestock_proxy_method("glw3", "cropland", NULL, density),
    "glw3_da"
  )
  expect_identical(
    whep:::.livestock_proxy_method(
      "glw3",
      "cropland",
      NULL,
      dplyr::mutate(density, glw_variant = "AW")
    ),
    "glw3_aw"
  )
  # A hand-built table records no product, so the label says only what is
  # known about it.
  expect_identical(
    whep:::.livestock_proxy_method(
      "glw3",
      "cropland",
      NULL,
      dplyr::select(density, -glw_variant)
    ),
    "glw3"
  )
  # The LUH2 labels are untouched.
  expect_identical(
    whep:::.livestock_proxy_method("luh2", "pasture", NULL, NULL),
    "luh2_area"
  )
})

test_that("a density table mixing the two products is refused", {
  mixed <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(0.25, 0.25),
    species_group = "pigs",
    density = 1,
    glw_variant = c("DA", "AW")
  )

  expect_error(
    whep:::.check_livestock_proxy_inputs("glw3", mixed, "pigs"),
    "glw_variant"
  )
})

test_that("livestock_glw_variant is a run override defaulting to DA", {
  expect_true(
    "livestock_glw_variant" %in% whep:::.known_override_keys()
  )
  presets <- whep:::.spatialize_presets()
  expect_identical(presets$whep$livestock_glw_variant, "DA")
  expect_identical(presets$lpjml$livestock_glw_variant, "DA")
  # An unset key still resolves to the dasymetric product.
  expect_identical(whep:::.check_glw_run_variant(NULL), "DA")
})

test_that("an unknown livestock_glw_variant aborts naming the key", {
  expect_error(
    whep:::.check_glw_run_variant("Da"),
    "livestock_glw_variant"
  )
})

test_that("a livestock_glw_variant override reaches the resolved config", {
  # `run_spatialize()` writes the resolved config into
  # `run_metadata.yaml`, so a run that used the areal-weighted product
  # says so there as well as in `method_livestock_proxy`.
  config <- whep:::.resolve_spatialize_config(
    "whep",
    list(geographic_key = "reporting_area", livestock_glw_variant = "AW")
  ) |>
    whep:::.validate_level_config("livestock")

  expect_identical(config$livestock_glw_variant, "AW")
  expect_error(
    whep:::.resolve_spatialize_config(
      "whep",
      list(geographic_key = "reporting_area", livestock_glw_variant = "Aw")
    ) |>
      whep:::.validate_level_config("livestock"),
    "livestock_glw_variant"
  )
})

# --- the example fixture ----------------------------------------------

test_that("example = TRUE returns the contract without touching disk", {
  withr::local_envvar(WHEP_GLW3_DIR = "")

  out <- whep::read_glw_density(example = TRUE)

  expect_s3_class(out, "tbl_df")
  expect_named(
    out,
    c("lon", "lat", "species_group", "density", "glw_variant")
  )
  expect_gt(nrow(out), 5L)
  expect_true(all(out$density > 0))
  expect_setequal(out$glw_variant, "DA")
})

test_that("the fixture obeys the crosswalk rules it illustrates", {
  # A fixture that breaks the rule it stands for teaches the wrong
  # contract. Every group a single GLW species feeds must carry the same
  # value in the same cells, so the layer/broiler pair and the dairy pair
  # are each cell-for-cell identical (whep#1000, wave-7 review finding 10).
  withr::local_envvar(WHEP_GLW3_DIR = "")

  out <- whep::read_glw_density(example = TRUE)

  replicated <- list(
    c("cattle_dairy", "cattle_non_dairy"),
    c("chickens_layers", "chickens_broilers")
  )
  for (pair in replicated) {
    cells <- out |>
      dplyr::filter(species_group %in% pair) |>
      dplyr::summarise(
        n_groups = dplyr::n_distinct(species_group),
        n_values = dplyr::n_distinct(density),
        .by = c(lon, lat)
      )
    # Both members of the pair in every cell either of them reaches ...
    expect_true(all(cells$n_groups == 2L))
    # ... carrying the one value their shared GLW layer holds there.
    expect_true(all(cells$n_values == 1L))
  }
})

test_that(".apply_glw_crosswalk carries restricted access and emits no selfref", {
  cw <- whep:::.read_glw_crosswalk()
  counts <- tibble::tribble(
    ~lon,  ~lat,  ~heads, ~glw_species,
    -3.75, 40.25, 100,    "sheep",
    -3.75, 40.25, 50,     "goats",
    -3.25, 40.75, 200,    "cattle"
  )
  counts_res <- whep::whep_carry_access(
    dplyr::mutate(counts, data_access = "restricted")
  )
  out <- whep:::.apply_glw_crosswalk(counts_res, cw)
  expect_identical(whep::whep_data_access(out), "restricted")
  expect_null(attr(out, ".internal.selfref"))
  expect_s3_class(out, "tbl_df")
  expect_equal(
    out$density[out$species_group == "sheep_goats"],
    150,
    tolerance = 1e-12
  )

  # Empty match returns empty restricted tibble without error.
  unmatched <- dplyr::mutate(counts_res, glw_species = "no_such_species")
  out_empty <- whep:::.apply_glw_crosswalk(unmatched, cw)
  expect_identical(nrow(out_empty), 0L)
  expect_identical(whep::whep_data_access(out_empty), "restricted")
  expect_null(attr(out_empty, ".internal.selfref"))
})

# --- regression tests & deep invariants -------------------------------

test_that("read_glw_density handles empty species and 0-row crosswalk", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  parent_res <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  cw_res <- whep::whep_carry_access(glw_test_crosswalk(), parent_res)

  out_empty_sp <- whep::read_glw_density(
    species = character(0),
    glw_dir = dir,
    crosswalk = cw_res
  )
  expect_s3_class(out_empty_sp, "tbl_df")
  expect_identical(nrow(out_empty_sp), 0L)
  expect_named(
    out_empty_sp,
    c("lon", "lat", "species_group", "density", "glw_variant")
  )
  expect_type(out_empty_sp$lon, "double")
  expect_type(out_empty_sp$lat, "double")
  expect_type(out_empty_sp$species_group, "character")
  expect_type(out_empty_sp$density, "double")
  expect_type(out_empty_sp$glw_variant, "character")
  expect_identical(whep::whep_data_access(out_empty_sp), "restricted")
  expect_null(attr(out_empty_sp, ".internal.selfref"))

  cw_zero <- dplyr::slice(cw_res, 0L) |>
    whep::whep_carry_access(cw_res)
  out_zero_cw <- whep::read_glw_density(
    glw_dir = dir,
    crosswalk = cw_zero
  )
  expect_identical(nrow(out_zero_cw), 0L)
  expect_named(
    out_zero_cw,
    c("lon", "lat", "species_group", "density", "glw_variant")
  )
  expect_identical(whep::whep_data_access(out_zero_cw), "restricted")
  expect_null(attr(out_zero_cw, ".internal.selfref"))
})

test_that(".check_glw_crosswalk catches conflicts on grouped_df and n col", {
  bad_codes_grp <- glw_test_crosswalk() |>
    dplyr::mutate(glw_code = c("Ct", "XX", "Sh", "Gt")) |>
    dplyr::group_by(species_group)
  expect_error(
    whep:::.check_glw_crosswalk(bad_codes_grp),
    "glw_code",
    class = "rlang_error"
  )

  dup_note_grp <- dplyr::bind_rows(
    dplyr::mutate(glw_test_crosswalk(), note = "a"),
    dplyr::mutate(dplyr::slice(glw_test_crosswalk(), 1L), note = "b")
  ) |>
    dplyr::group_by(note)
  expect_error(
    whep:::.check_glw_crosswalk(dup_note_grp),
    "duplicated",
    class = "rlang_error"
  )

  dup_n_grp <- dplyr::bind_rows(
    glw_test_crosswalk(),
    dplyr::slice(glw_test_crosswalk(), 1L)
  ) |>
    dplyr::mutate(n = 0L) |>
    dplyr::group_by(n)
  expect_error(
    whep:::.check_glw_crosswalk(dup_n_grp),
    "duplicated",
    class = "rlang_error"
  )

  valid_grp <- dplyr::group_by(glw_test_crosswalk(), species_group)
  checked <- whep:::.check_glw_crosswalk(valid_grp)
  expect_false(dplyr::is_grouped_df(checked))
})

test_that(".check_glw_crosswalk strips selfref and preserves dt access", {
  parent_res <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  cw_dt <- data.table::as.data.table(glw_test_crosswalk())
  cw_dt_before <- data.table::copy(cw_dt)
  out_plain <- whep:::.check_glw_crosswalk(cw_dt)

  expect_s3_class(out_plain, "tbl_df")
  expect_false(data.table::is.data.table(out_plain))
  expect_null(attr(out_plain, ".internal.selfref"))
  expect_identical(cw_dt, cw_dt_before)

  cw_dt_res <- whep::whep_carry_access(cw_dt, parent_res)
  out_res <- whep:::.check_glw_crosswalk(cw_dt_res)
  expect_s3_class(out_res, "tbl_df")
  expect_identical(whep::whep_data_access(out_res), "restricted")
  expect_null(attr(out_res, ".internal.selfref"))
})

test_that(".check_glw_crosswalk rejects non-df, NA, blank, and bad types", {
  expect_error(
    whep:::.check_glw_crosswalk(as.list(glw_test_crosswalk())),
    "data frame",
    class = "rlang_error"
  )

  for (col in c("glw_species", "glw_code", "species_group")) {
    cw_na <- glw_test_crosswalk()
    cw_na[[col]][[1L]] <- NA_character_
    expect_error(
      whep:::.check_glw_crosswalk(cw_na),
      col,
      class = "rlang_error"
    )

    cw_blank <- glw_test_crosswalk()
    cw_blank[[col]][[1L]] <- ""
    expect_error(
      whep:::.check_glw_crosswalk(cw_blank),
      col,
      class = "rlang_error"
    )

    cw_ws <- glw_test_crosswalk()
    cw_ws[[col]][[1L]] <- "   "
    expect_error(
      whep:::.check_glw_crosswalk(cw_ws),
      col,
      class = "rlang_error"
    )
  }

  cw_num_code <- dplyr::mutate(glw_test_crosswalk(), glw_code = seq_len(4L))
  expect_error(
    whep:::.check_glw_crosswalk(cw_num_code),
    "glw_code",
    class = "rlang_error"
  )
})

test_that(".select_glw_species normalises factors and rejects lists", {
  cw_fac <- dplyr::mutate(
    glw_test_crosswalk(),
    glw_species = factor(glw_species)
  )
  sel <- whep:::.select_glw_species(NULL, cw_fac)
  expect_type(sel, "character")
  expect_false(is.factor(sel))
  expect_identical(sel, c("cattle", "goats", "sheep"))

  expect_error(
    whep:::.select_glw_species(list("cattle"), glw_test_crosswalk()),
    "species",
    class = "rlang_error"
  )
  expect_error(
    whep:::.select_glw_species(list(), glw_test_crosswalk()),
    "species",
    class = "rlang_error"
  )
})

test_that(".resolve_glw_dir aborts cleanly on non-scalar or bad types", {
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()

  expect_error(
    whep:::.resolve_glw_dir(c(dir, dir)),
    "glw_dir",
    class = "rlang_error"
  )
  expect_error(
    whep:::.resolve_glw_dir(character(0)),
    "glw_dir",
    class = "rlang_error"
  )
  expect_error(
    whep:::.resolve_glw_dir(123),
    "glw_dir",
    class = "rlang_error"
  )
})

test_that(".glw_agg_factor rejects zero, overflow, non-finite, and bad res", {
  expect_error(
    whep:::.glw_agg_factor(c(0, 0)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(1e-12, 1e-12)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(NA_real_, NA_real_)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(NaN, NaN)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(Inf, Inf)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(-0.5, -0.5)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c("0.5", "0.5")),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(0.5, 0.5), target = 0),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(0.5, 0.5), target = NA_real_),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(0.5, 0.5), target = Inf),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(0.5, 0.5), target = c(0.5, 0.5)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_agg_factor(c(0.5 / 1000000.4, 0.5 / 1000000.4)),
    "tile",
    class = "rlang_error"
  )
})

test_that(".check_glw_alignment rejects bad target, non-raster, projected CRS", {
  skip_if_not_installed("terra")
  aligned <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = 10,
    xmax = 11,
    ymin = 40,
    ymax = 41,
    crs = "EPSG:4326"
  )

  expect_error(
    whep:::.check_glw_alignment(aligned, target = 0),
    "target",
    class = "rlang_error"
  )
  expect_error(
    whep:::.check_glw_alignment(aligned, target = NA_real_),
    "target",
    class = "rlang_error"
  )
  expect_error(
    whep:::.check_glw_alignment(aligned, target = Inf),
    "target",
    class = "rlang_error"
  )
  expect_error(
    whep:::.check_glw_alignment(aligned, target = c(0.5, 0.5)),
    "target",
    class = "rlang_error"
  )
  expect_error(
    whep:::.check_glw_alignment(list()),
    "SpatRaster",
    class = "rlang_error"
  )

  projected <- terra::rast(
    nrows = 12,
    ncols = 12,
    xmin = 10,
    xmax = 11,
    ymin = 40,
    ymax = 41,
    crs = "EPSG:3857"
  )
  expect_error(
    whep:::.check_glw_alignment(projected),
    "longitude/latitude",
    class = "rlang_error"
  )
})

test_that(".glw_file_name and .glw_raster_path validate inputs and skip dirs", {
  expect_error(
    whep:::.glw_file_name("Ct", "bad"),
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_file_name(NA_character_, "DA"),
    "code",
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_file_name("", "DA"),
    "code",
    class = "rlang_error"
  )
  expect_error(
    whep:::.glw_file_name(c("Ct", "Sh"), "DA"),
    "code",
    class = "rlang_error"
  )

  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "5_Ct_2010_Da.tif"))
  expect_error(
    whep:::.glw_raster_path(dir, "Ct", "DA"),
    "not found",
    class = "rlang_error"
  )
})

test_that("0.5-degree raster (fact = 1) reads cleanly without terra warning", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  r <- terra::rast(
    nrows = 2,
    ncols = 2,
    xmin = 10,
    xmax = 11,
    ymin = 40,
    ymax = 41,
    crs = "EPSG:4326"
  )
  terra::values(r) <- c(10, NA, 0, 40)
  terra::writeRaster(r, file.path(dir, "5_Ct_2010_Da.tif"), overwrite = TRUE)

  out <- expect_no_warning(
    whep::read_glw_density(
      species = "cattle",
      glw_dir = dir,
      crosswalk = glw_test_crosswalk()
    )
  )
  dairy <- dplyr::filter(out, species_group == "cattle_dairy")
  expect_identical(nrow(dairy), 2L)
  expect_equal(dairy$density, c(10, 40))
  expect_equal(dairy$lon, c(10.25, 10.75))
  expect_equal(dairy$lat, c(40.75, 40.25))
})

test_that("multi-layer and Inf-pixel rasters abort cleanly", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")

  dir_multi <- withr::local_tempdir()
  r_multi <- terra::rast(
    nrows = 12,
    ncols = 12,
    nlyrs = 2,
    xmin = 10,
    xmax = 11,
    ymin = 40,
    ymax = 41,
    crs = "EPSG:4326"
  )
  terra::values(r_multi) <- seq_len(288)
  terra::writeRaster(
    r_multi,
    file.path(dir_multi, "5_Ct_2010_Da.tif"),
    overwrite = TRUE
  )
  expect_error(
    whep::read_glw_density(
      species = "cattle",
      glw_dir = dir_multi,
      crosswalk = glw_test_crosswalk()
    ),
    "layer",
    class = "rlang_error"
  )

  dir_inf <- withr::local_tempdir()
  vals_inf <- as.double(seq_len(144))
  vals_inf[[1L]] <- Inf
  glw_write_test_raster(dir_inf, values = vals_inf)
  expect_error(
    whep::read_glw_density(
      species = "cattle",
      glw_dir = dir_inf,
      crosswalk = glw_test_crosswalk()
    ),
    "non-finite",
    class = "rlang_error"
  )
})

test_that("sub-tolerance floating-point extent drift snaps to exact grid", {
  skip_if_not_installed("terra")
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  # 7-digit approximation of 1/12 degree (offset 4e-7 <= 1e-6): passes
  # alignment check and must land on exact 0.5-degree centres for joins.
  glw_write_test_raster(
    dir,
    extent = c(10, 10 + 12 * 0.0833333, 40, 40 + 12 * 0.0833333)
  )

  out <- whep::read_glw_density(
    species = "cattle",
    glw_dir = dir,
    crosswalk = glw_test_crosswalk()
  )
  dairy <- dplyr::filter(out, species_group == "cattle_dairy")
  expect_identical(sort(unique(dairy$lon)), c(10.25, 10.75))
  expect_identical(sort(unique(dairy$lat)), c(40.25, 40.75))
  expect_equal(sum(dairy$density), sum(seq_len(144)))

  # Downstream equijoin in .build_glw_proxy_grid() must match all 4 cells.
  cells_grid <- tibble::tribble(
    ~lon,   ~lat, ~polity_code,     ~cell_area_frac,
    10.25, 40.25, "AAA-1900-2025",  1.0,
    10.75, 40.25, "AAA-1900-2025",  1.0,
    10.25, 40.75, "AAA-1900-2025",  1.0,
    10.75, 40.75, "AAA-1900-2025",  1.0
  )
  pasture <- dplyr::mutate(cells_grid, pasture_ha = 100, rangeland_ha = 0) |>
    dplyr::select(lon, lat, pasture_ha, rangeland_ha)
  proxy <- whep:::.build_glw_proxy_grid(
    group = "cattle_dairy",
    glw_density = out,
    pasture_yr = pasture,
    cropland_yr = NULL,
    country_grid = cells_grid,
    proxy_type = "pasture"
  )
  expect_identical(nrow(proxy), 4L)
  expect_equal(sum(proxy$weight), sum(seq_len(144)))
})

test_that(".read_glw_species validates species code lookup directly", {
  skip_if_not_installed("terra")
  dir <- withr::local_tempdir()
  glw_write_test_raster(dir)

  expect_error(
    whep:::.read_glw_species(NA_character_, glw_test_crosswalk(), dir, "DA"),
    "sp",
    class = "rlang_error"
  )
  expect_error(
    whep:::.read_glw_species("", glw_test_crosswalk(), dir, "DA"),
    "sp",
    class = "rlang_error"
  )
  expect_error(
    whep:::.read_glw_species(
      c("cattle", "sheep"),
      glw_test_crosswalk(),
      dir,
      "DA"
    ),
    "sp",
    class = "rlang_error"
  )
  expect_error(
    whep:::.read_glw_species("unicorn", glw_test_crosswalk(), dir, "DA"),
    "unicorn",
    class = "rlang_error"
  )
  cw_two <- dplyr::mutate(
    glw_test_crosswalk(),
    glw_code = c("Ct", "XX", "Sh", "Gt")
  )
  expect_error(
    whep:::.read_glw_species("cattle", cw_two, dir, "DA"),
    "glw_code",
    class = "rlang_error"
  )
})

test_that("read_glw_density carries restricted access from mocked species", {
  withr::local_envvar(WHEP_GLW3_DIR = "")
  dir <- withr::local_tempdir()
  parent_res <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  testthat::local_mocked_bindings(
    .require_terra_for_glw = function() invisible(NULL),
    .read_glw_species = function(sp, crosswalk, dir, variant) {
      tibble::tibble(
        lon = 10.25,
        lat = 40.25,
        heads = 50,
        glw_species = sp
      ) |>
        whep::whep_carry_access(parent_res)
    }
  )

  out <- whep::read_glw_density(
    species = "cattle",
    glw_dir = dir,
    crosswalk = glw_test_crosswalk()
  )
  expect_identical(whep::whep_data_access(out), "restricted")
  expect_null(attr(out, ".internal.selfref"))
})

test_that(".apply_glw_crosswalk validates crosswalk, counts, and finite vals", {
  expect_error(
    whep:::.apply_glw_crosswalk(glw_test_counts(), tibble::tibble(a = 1)),
    "glw_species",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      glw_test_counts(),
      dplyr::bind_rows(
        glw_test_crosswalk(),
        dplyr::slice(glw_test_crosswalk(), 1L)
      )
    ),
    "duplicated",
    class = "rlang_error"
  )
  cw_na_grp <- dplyr::mutate(
    glw_test_crosswalk(),
    species_group = c(
      NA_character_,
      "cattle_non_dairy",
      "sheep_goats",
      "sheep_goats"
    )
  )
  expect_error(
    whep:::.apply_glw_crosswalk(glw_test_counts(), cw_na_grp),
    "species_group",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      as.list(glw_test_counts()),
      glw_test_crosswalk()
    ),
    "data frame",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      glw_test_counts(),
      as.list(glw_test_crosswalk())
    ),
    "data frame",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      tibble::tibble(
        lon = 10.25,
        lat = 40.25,
        heads = 10,
        glw_species = 1L
      ),
      glw_test_crosswalk()
    ),
    "glw_species",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      tibble::tibble(
        lon = 10.25,
        lat = 40.25,
        heads = Inf,
        glw_species = "cattle"
      ),
      glw_test_crosswalk()
    ),
    "non-finite",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      tibble::tibble(
        lon = c(10.25, 10.25),
        lat = c(40.25, 40.25),
        heads = c(1e308, 1e308),
        glw_species = c("sheep", "goats")
      ),
      glw_test_crosswalk()
    ),
    "non-finite",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      tibble::tibble(
        lon = 10.25,
        lat = 40.25,
        heads = "abc",
        glw_species = "cattle"
      ),
      glw_test_crosswalk()
    ),
    "heads",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      tibble::tibble(
        lon = NA_real_,
        lat = 40.25,
        heads = 100,
        glw_species = "cattle"
      ),
      glw_test_crosswalk()
    ),
    "lon",
    class = "rlang_error"
  )
  expect_error(
    whep:::.apply_glw_crosswalk(
      tibble::tibble(
        lon = 10.25,
        lat = Inf,
        heads = 100,
        glw_species = "cattle"
      ),
      glw_test_crosswalk()
    ),
    "lat",
    class = "rlang_error"
  )
})

test_that(".apply_glw_crosswalk returns double coords and preserves mass", {
  int_counts <- tibble::tibble(
    lon = c(10L, 10L),
    lat = c(40L, 40L),
    heads = c(2000000000L, 2000000000L),
    glw_species = c("sheep", "goats")
  )
  out_int <- whep:::.apply_glw_crosswalk(int_counts, glw_test_crosswalk())
  expect_type(out_int$lon, "double")
  expect_type(out_int$lat, "double")
  expect_type(out_int$density, "double")
  expect_equal(out_int$density, 4e9)
  expect_null(attr(out_int, ".internal.selfref"))

  # Mass conservation invariant across all 8 species on packaged crosswalk:
  # for every species_group g, sum(density[g]) == sum(heads[sp -> g]).
  cw_pkg <- whep:::.read_glw_crosswalk()
  counts_all <- tibble::tribble(
    ~lon,    ~lat,   ~heads, ~glw_species,
    -3.75,   40.25,   120.5, "cattle",
    -3.25,   40.25,    79.5, "cattle",
    -3.75,   40.25,    45.0, "sheep",
    -3.75,   40.25,    55.0, "goats",
    -3.25,   40.75,   300.0, "chickens",
    -3.25,   40.75,    25.0, "ducks",
    -3.75,   40.75,    80.0, "pigs",
    -3.75,   40.75,    15.0, "buffaloes",
    -3.25,   40.25,    12.0, "horses"
  )
  res <- whep:::.apply_glw_crosswalk(counts_all, cw_pkg)
  expected_by_grp <- counts_all |>
    dplyr::inner_join(
      dplyr::select(cw_pkg, glw_species, species_group),
      by = "glw_species",
      relationship = "many-to-many"
    ) |>
    dplyr::summarise(expected = sum(heads), .by = species_group)
  actual_by_grp <- res |>
    dplyr::summarise(actual = sum(density), .by = species_group)
  cmp <- dplyr::full_join(expected_by_grp, actual_by_grp, by = "species_group")
  expect_equal(cmp$actual, cmp$expected, tolerance = 1e-12)
  # Unique (lon, lat, species_group) key invariant and strict positivity.
  expect_identical(
    nrow(res),
    nrow(dplyr::distinct(res, lon, lat, species_group))
  )
  expect_true(all(is.finite(res$density) & res$density > 0))

  # NA/NaN heads are skipped cleanly without coercion warnings.
  na_counts <- tibble::tibble(
    lon = c(10.25, 10.75),
    lat = c(40.25, 40.25),
    heads = c(NA, NA),
    glw_species = c("cattle", "sheep")
  )
  out_na <- expect_no_warning(
    whep:::.apply_glw_crosswalk(na_counts, glw_test_crosswalk())
  )
  expect_identical(nrow(out_na), 0L)

  nan_counts <- tibble::tibble(
    lon = c(10.25, 10.25),
    lat = c(40.25, 40.25),
    heads = c(NaN, 12),
    glw_species = c("sheep", "goats")
  )
  out_nan <- whep:::.apply_glw_crosswalk(nan_counts, glw_test_crosswalk())
  expect_equal(out_nan$density, 12)

  # data.table inputs are never mutated in place and leak no selfref.
  cnt_dt <- data.table::as.data.table(counts_all)
  cw_dt <- data.table::as.data.table(cw_pkg)
  cnt_snap <- data.table::copy(cnt_dt)
  cw_snap <- data.table::copy(cw_dt)
  res_dt <- whep:::.apply_glw_crosswalk(cnt_dt, cw_dt)
  expect_identical(cnt_dt, cnt_snap)
  expect_identical(cw_dt, cw_snap)
  expect_identical(res_dt, res)
  expect_null(attr(res_dt, ".internal.selfref"))
})
