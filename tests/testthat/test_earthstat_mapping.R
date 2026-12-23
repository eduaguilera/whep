# `inst/extdata/earthstat_mapping.csv` is the crosswalk
# `prepare_crop_patterns()` iterates: one EarthStat harvested-area raster per
# row, aggregated into the `spatialize-crop-patterns` pin. A crop with no row
# gets no cell, so `build_gridded_landuse()` drops its entire world total in
# every country and every year -- silently, because the allocator's existing
# warning reports it as one ordinary `(country, crop)` miss per country.
#
# That is how barley, the fourth-largest crop on Earth, went missing: the
# crosswalk shipped 169 rows against the 172 crop directories the EarthStat
# tree contains (whep#877). These tests are the offline guard, and they need
# neither the EarthStat archive nor the pin -- both crosswalks are in the
# package.

# Read a producer crosswalk from `inst/extdata`, which ships in the built
# tarball (unlike `inst/scripts`, so nothing here has to source the producer).
.read_extdata_csv <- function(file_name) {
  path <- system.file("extdata", file_name, package = "whep")
  if (!nzchar(path) || !file.exists(path)) {
    path <- testthat::test_path("..", "..", "inst", "extdata", file_name)
  }
  testthat::expect_true(file.exists(path))
  readr::read_csv(path, show_col_types = FALSE)
}

# The crops `cft_mapping.csv` spatializes that EarthStat simply does not
# publish a raster for. Listing them explicitly, and asserting the gap is
# *exactly* this set, is what makes the test load-bearing in both directions:
# a crop that loses its row fails here, and a crop that gains one has to be
# removed from the list.
.cft_codes_no_earthstat <- function() {
  tibble::tribble(
    ~item_prod_code, ~why,
    277L, "Jojoba seeds -- no EarthStat crop",
    305L, "Tallowtree seed -- no EarthStat crop",
    378L, "Cassava leaves -- EarthStat maps the root, not the leaf",
    407L, "Leeks and other alliaceous vegetables -- no EarthStat crop",
    542L, "Other pome fruits -- no EarthStat crop",
    839L, "Balata, gutta-percha and similar natural gums -- no EarthStat crop"
  )
}

# `inst/extdata/earthstat_mapping.csv` and `.earthstat_fertilizer_mapping()`,
# the two EarthStat -> FAOSTAT crosswalks the spatialization reads.
#
# Both are offline artifacts: a packaged CSV and a `tribble()` at script
# scope. Neither the 902 MB EarthStat archive nor a pin is touched here.
#
# What these tests exist to stop is an omission passing for a decision. The
# crosswalk covered 169 of the archive's 175 crop layers, and one of the six
# it missed was BARLEY -- a major cereal, and about 23% of the cropland
# carbon that #363 reports as dropped for want of a crop-pattern cell. It was
# invisible precisely because a layer nobody had mapped and a layer
# deliberately left out looked identical: an absent row in one case, and in
# the other a row with a blank code and no reason given.

# The archive's own crop list, from the CROPNAME column of
# METADATA_HarvestedAreaYield175Crops_June2018.pdf, shipped inside
# HarvestedAreaYield175Crops_Geotiff.zip. Monfreda, C., N. Ramankutty and
# J. A. Foley (2008), Farming the planet: 2, Global Biogeochem. Cycles 22,
# GB1022, doi:10.1029/2007GB002947.
.earthstat_archive_layers <- function() {
  c(
    "abaca",
    "agave",
    "alfalfa",
    "almond",
    "aniseetc",
    "apple",
    "apricot",
    "areca",
    "artichoke",
    "asparagus",
    "avocado",
    "bambara",
    "banana",
    "barley",
    "bean",
    "beetfor",
    "berrynes",
    "blueberry",
    "brazil",
    "broadbean",
    "buckwheat",
    "cabbage",
    "cabbagefor",
    "canaryseed",
    "carob",
    "carrot",
    "carrotfor",
    "cashew",
    "cashewapple",
    "cassava",
    "castor",
    "cauliflower",
    "cerealnes",
    "cherry",
    "chestnut",
    "chickpea",
    "chicory",
    "chilleetc",
    "cinnamon",
    "citrusnes",
    "clove",
    "clover",
    "cocoa",
    "coconut",
    "coffee",
    "coir",
    "cotton",
    "cowpea",
    "cranberry",
    "cucumberetc",
    "currant",
    "date",
    "eggplant",
    "fibrenes",
    "fig",
    "flax",
    "fonio",
    "fornes",
    "fruitnes",
    "garlic",
    "ginger",
    "gooseberry",
    "grape",
    "grapefruitetc",
    "grassnes",
    "greenbean",
    "greenbroadbean",
    "greencorn",
    "greenonion",
    "greenpea",
    "groundnut",
    "gums",
    "hazelnut",
    "hemp",
    "hempseed",
    "hop",
    "jute",
    "jutelikefiber",
    "kapokfiber",
    "kapokseed",
    "karite",
    "kiwi",
    "kolanut",
    "legumenes",
    "lemonlime",
    "lentil",
    "lettuce",
    "linseed",
    "lupin",
    "maize",
    "maizefor",
    "mango",
    "mate",
    "melonetc",
    "melonseed",
    "millet",
    "mixedgrain",
    "mixedgrass",
    "mushroom",
    "mustard",
    "nutmeg",
    "nutnes",
    "oats",
    "oilpalm",
    "oilseedfor",
    "oilseednes",
    "okra",
    "olive",
    "onion",
    "orange",
    "papaya",
    "pea",
    "peachetc",
    "pear",
    "pepper",
    "peppermint",
    "persimmon",
    "pigeonpea",
    "pimento",
    "pineapple",
    "pistachio",
    "plantain",
    "plum",
    "popcorn",
    "poppy",
    "potato",
    "pulsenes",
    "pumpkinetc",
    "pyrethrum",
    "quince",
    "quinoa",
    "ramie",
    "rapeseed",
    "rasberry",
    "rice",
    "rootnes",
    "rubber",
    "rye",
    "ryefor",
    "safflower",
    "sesame",
    "sisal",
    "sorghum",
    "sorghumfor",
    "sourcherry",
    "soybean",
    "spicenes",
    "spinach",
    "stonefruitnes",
    "strawberry",
    "stringbean",
    "sugarbeet",
    "sugarcane",
    "sugarnes",
    "sunflower",
    "swedefor",
    "sweetpotato",
    "tangetc",
    "taro",
    "tea",
    "tobacco",
    "tomato",
    "triticale",
    "tropicalnes",
    "tung",
    "turnipfor",
    "vanilla",
    "vegetablenes",
    "vegfor",
    "vetch",
    "walnut",
    "watermelon",
    "wheat",
    "yam",
    "yautia"
  )
}

.earthstat_crosswalk <- function() {
  path <- system.file("extdata", "earthstat_mapping.csv", package = "whep")
  skip_if_not(nzchar(path) && file.exists(path))
  # read.csv, not fread: the item names carry commas and quoted prose, and a
  # fread round trip doubles embedded quotes (see AGENTS.md).
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = character())
}

test_that("the crosswalk has a row for every archive crop layer", {
  crosswalk <- .earthstat_crosswalk()
  layers <- .earthstat_archive_layers()

  expect_length(layers, 175L)
  expect_setequal(crosswalk$earthstat_name, layers)
  expect_equal(anyDuplicated(crosswalk$earthstat_name), 0L)
})

test_that("barley is mapped, to Barley", {
  crosswalk <- .earthstat_crosswalk()

  barley <- crosswalk[crosswalk$earthstat_name == "barley", ]

  expect_equal(nrow(barley), 1L)
  expect_equal(barley$item_prod_code, 44L)
  expect_equal(barley$item_prod_name, "Barley")
})

# The invariant that keeps a blank code meaningful: a code and a reason are
# exact complements, so no row can be silently unmapped and none can carry a
# reason it does not need.
test_that("every unmapped row states why, and no mapped row does", {
  crosswalk <- .earthstat_crosswalk()

  has_code <- !is.na(crosswalk$item_prod_code) &
    nzchar(trimws(as.character(crosswalk$item_prod_code)))
  has_reason <- nzchar(trimws(crosswalk$unmapped_reason))

  expect_equal(has_reason, !has_code)
  expect_true(all(
    crosswalk$unmapped_reason[has_reason] %in%
      c("no_fao_crop_name", "unmapped")
  ))
})

test_that("every mapped item code exists in items_prod", {
  crosswalk <- .earthstat_crosswalk()
  mapped <- crosswalk[!is.na(crosswalk$item_prod_code), ]

  expect_true(all(mapped$item_prod_code %in% whep::items_prod$item_prod_code))
})

# The names are carried alongside the codes purely for readability, which is
# how they drift: nothing reads them, so a stale one is invisible.
test_that("the carried item names agree with items_prod", {
  crosswalk <- .earthstat_crosswalk()
  mapped <- crosswalk[!is.na(crosswalk$item_prod_code), ]

  expected <- whep::items_prod$item_prod_name[
    match(mapped$item_prod_code, whep::items_prod$item_prod_code)
  ]

  expect_equal(mapped$item_prod_name, expected)
})

.source_prepare_spatialize()

test_that("the fertilizer mapping resolves to real items_prod codes", {
  skip_if_not(exists(".earthstat_fertilizer_mapping", mode = "function"))
  fert <- .earthstat_fertilizer_mapping()

  unknown <- setdiff(fert$item_prod_code, whep::items_prod$item_prod_code)

  expect_equal(nrow(fert), 17L)
  # Failed before the fix on cassava 340 and cotton 274, neither of which is
  # an item_prod_code at all.
  expect_equal(unknown, integer())
})

# The two crosswalks live 900 lines apart in one file and key the same
# EarthStat names into the same code space, so the only thing keeping them
# consistent is this test. Seven of the seventeen disagreed: potato was coded
# 328 ("Seed cotton, unginned"), oilpalm 217 ("Cashew nuts, in shell"),
# rapeseed 223 ("Pistachios, in shell"), sugarcane 780 ("Jute, raw or
# retted") and sunflower 222 ("Walnuts, in shell").
test_that("the fertilizer mapping agrees with the crosswalk", {
  skip_if_not(exists(".earthstat_fertilizer_mapping", mode = "function"))
  crosswalk <- .earthstat_crosswalk()
  fert <- .earthstat_fertilizer_mapping()

  expected <- crosswalk$item_prod_code[
    match(fert$earthstat_fert_name, crosswalk$earthstat_name)
  ]

  # Every fertilizer crop is one of the archive's own layers.
  expect_false(anyNA(expected))
  expect_equal(fert$item_prod_code, as.integer(expected))
})

# Which of the 175 metadata names actually SHIP as a raster directory is a
# separate axis from whether WHEP maps them. The zip served today extracts 172:
# coir, gums and popcorn are absent from it, verified by a fresh download on
# 2026-08-19 (902,458,036 bytes). They exist as rasters in an older
# distribution, so this is the served archive being incomplete against its own
# metadata, not the crops failing to exist.
test_that("the crosswalk records which layers ship in the raster archive", {
  crosswalk <- .earthstat_crosswalk()

  expect_type(crosswalk$in_raster_archive, "logical")
  expect_false(anyNA(crosswalk$in_raster_archive))
  expect_setequal(
    crosswalk$earthstat_name[!crosswalk$in_raster_archive],
    c("coir", "gums", "popcorn")
  )
  expect_equal(sum(crosswalk$in_raster_archive), 172L)
})

# The download-side half of the barley failure. `download_monfreda.R` used to
# accept any extraction with >= 170 of the crop directories, which is how a
# 169-crop copy came to be the thing `earthstat_mapping.csv` was built from. A
# count cannot say WHICH layer is absent, and that is the only useful fact.
.monfreda_env <- function() {
  path <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "download",
    "download_monfreda.R"
  )
  if (!file.exists(path)) {
    path <- system.file(
      "scripts",
      "download",
      "download_monfreda.R",
      package = "whep"
    )
  }
  skip_if_not(nzchar(path) && file.exists(path))
  env <- new.env(parent = globalenv())
  source(path, local = env)
  env
}

.shipping_layers <- function() {
  crosswalk <- .earthstat_crosswalk()
  crosswalk$earthstat_name[crosswalk$in_raster_archive]
}

# A crop archive on disk, minus whichever layers the caller wants absent. Built
# under `tempdir()`, which R clears at session end, so no cleanup dance and no
# dependency on withr (which this package does not declare).
.fake_monfreda_dir <- function(absent = character()) {
  root <- tempfile("monfreda-")
  dir.create(root, recursive = TRUE)
  for (crop in setdiff(.shipping_layers(), absent)) {
    dir.create(file.path(root, crop))
  }
  root
}

test_that("the guard expects the layers that ship, not all 175 names", {
  env <- .monfreda_env()

  # Expecting 175 would make this warn on every correct download, which is
  # exactly how a guard comes to be ignored.
  expect_setequal(env$.monfreda_expected_crops(), .shipping_layers())
  expect_length(env$.monfreda_expected_crops(), 172L)
})

test_that("a complete extraction passes silently", {
  env <- .monfreda_env()

  root <- .fake_monfreda_dir()

  expect_length(list.dirs(root, recursive = FALSE), 172L)
  expect_equal(env$.monfreda_missing(root), character())
  expect_silent(env$.monfreda_check_complete(root))
})

test_that("the guard names the absent crop layers", {
  env <- .monfreda_env()
  absent <- c("barley", "greencorn", "hempseed")

  root <- .fake_monfreda_dir(absent)

  # 169 of 172 -- the exact state that produced the missing barley row.
  expect_length(list.dirs(root, recursive = FALSE), 169L)
  expect_setequal(env$.monfreda_missing(root), absent)
  expect_message(env$.monfreda_check_complete(root), "barley")
})

# 170 directories is where the old count guard turned on, so this is the case
# worth pinning: two absent layers used to read as a complete archive.
test_that("the guard rejects what the old count guard passed", {
  env <- .monfreda_env()
  absent <- c("barley", "wheat")

  root <- .fake_monfreda_dir(absent)

  expect_length(list.dirs(root, recursive = FALSE), 170L)
  expect_setequal(env$.monfreda_missing(root), absent)
})

testthat::test_that("every spatialized crop has an EarthStat raster row", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")
  cft <- .read_extdata_csv("cft_mapping.csv")

  mapped <- unique(stats::na.omit(earthstat$item_prod_code))
  gap <- sort(setdiff(unique(cft$item_prod_code), mapped))
  known <- sort(.cft_codes_no_earthstat()$item_prod_code)

  testthat::expect_equal(gap, known)
})

testthat::test_that("barley, green corn and hempseed are in the crosswalk", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")

  restored <- tibble::tribble(
    ~earthstat_name, ~item_prod_code,
    "barley",        44L,
    "greencorn",     446L,
    # On Hemp (776), where the area of hempseed (336) is booked (#1292).
    "hempseed",      776L
  )

  found <- earthstat |>
    dplyr::filter(earthstat_name %in% restored$earthstat_name) |>
    dplyr::select(earthstat_name, item_prod_code) |>
    dplyr::arrange(earthstat_name) |>
    dplyr::mutate(item_prod_code = as.integer(item_prod_code))

  testthat::expect_equal(
    found,
    dplyr::arrange(restored, earthstat_name)
  )
})

testthat::test_that("crosswalk codes and names agree with items_prod", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")
  mapped <- dplyr::filter(earthstat, !is.na(item_prod_code))

  testthat::expect_equal(
    setdiff(mapped$item_prod_code, whep::items_prod$item_prod_code),
    numeric(0)
  )

  joined <- dplyr::inner_join(
    mapped,
    dplyr::select(whep::items_prod, item_prod_code, pkg_name = item_prod_name),
    by = "item_prod_code"
  )
  testthat::expect_equal(joined$item_prod_name, joined$pkg_name)
})

testthat::test_that("each EarthStat raster appears once in the crosswalk", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")

  testthat::expect_equal(sum(duplicated(earthstat$earthstat_name)), 0L)
  testthat::expect_false(anyNA(earthstat$earthstat_name))
})

# ---- pattern groups: one plant, several FAOSTAT items ------------------------

testthat::test_that("co-product rasters feed the code that holds the area", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")
  pooled <- tibble::tribble(
    ~earthstat_name, ~item_prod_code,
    "coconut",       248L,
    "flax",          772L,
    "hemp",          776L,
    "hempseed",      776L,
    "kapokfiber",    310L,
    "linseed",       772L
  )

  found <- earthstat |>
    dplyr::filter(earthstat_name %in% pooled$earthstat_name) |>
    dplyr::select(earthstat_name, item_prod_code) |>
    dplyr::arrange(earthstat_name) |>
    dplyr::mutate(item_prod_code = as.integer(item_prod_code))
  testthat::expect_equal(found, pooled)

  # `build_primary_production()` books a co-product's area on its area code
  # (`primary_double.csv`), so a raster on a co-product code would be a
  # pattern for an item that never has an area to place (#1292).
  products <- whep::primary_double |>
    dplyr::filter(.data$Multi_type %in% c("Multi", "Primary")) |>
    dplyr::pull("item_prod_code")
  testthat::expect_false(any(earthstat$item_prod_code %in% products))
  # Two rasters on one code are summed by `prepare_crop_patterns()`, so hemp
  # and hempseed share one footprint without a pattern group.
  hemp <- earthstat[earthstat$earthstat_name %in% c("hemp", "hempseed"), ]
  testthat::expect_true(all(is.na(hemp$pattern_group)))
  # Green corn is a distinct FAOSTAT item (446, Vegetables) from maize grain
  # (56), so it is NOT pooled; checked against FAOSTAT on 2026-09-01.
  gc <- earthstat[earthstat$earthstat_name == "greencorn", ]
  testthat::expect_true(is.na(gc$pattern_group))
  testthat::expect_equal(gc$item_prod_code, 446)
})

testthat::test_that(".share_pattern_groups pools a group and replicates it", {
  patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 0.25, 336L, 0.10,
    0.75, 0.25, 777L, 0.30,
    0.25, 0.25, 56L, 0.50
  )
  xwalk <- tibble::tribble(
    ~item_prod_code, ~pattern_group,
    336L, "hemp",
    777L, "hemp",
    56L, NA_character_
  )
  out <- whep:::.share_pattern_groups(patterns, xwalk)
  # Every grouped code gets the union of the group's cells and the summed
  # fraction; maize is untouched.
  for (code in c(336L, 777L)) {
    g <- out[out$item_prod_code == code, ]
    g <- g[order(g$lon), ]
    testthat::expect_equal(g$lon, c(0.25, 0.75))
    testthat::expect_equal(g$harvest_fraction, c(0.10, 0.30))
  }
  testthat::expect_equal(out$harvest_fraction[out$item_prod_code == 56L], 0.5)
  # No group at all: identity.
  testthat::expect_identical(
    whep:::.share_pattern_groups(patterns, xwalk[3, ]),
    patterns
  )
})

# ---- forage layers: WHEP's own fodder items (whep#1271) ----------------------

# The 16 layers in group "Forage" of the archive's metadata table, and the
# FAOSTAT forage item each one is. The metadata gives these layers no FAO name
# (its Cropname_FAO column repeats the EarthStat code), which is why the
# crosswalk once recorded 15 of them as `no_fao_crop_name` and sent the 16th,
# `legumenes`, to 463 "Other vegetables" beside `vegetablenes`. FAOSTAT's
# current list dropped fodder around 2013 (whep#1027), but `items_prod`
# carries every forage item, one per layer.
.forage_layers <- function() {
  tibble::tribble(
    ~earthstat_name, ~item_prod_code,
    "alfalfa",       641L,
    "beetfor",       647L,
    "cabbagefor",    644L,
    "carrotfor",     648L,
    "clover",        640L,
    "fornes",        651L,
    "grassnes",      639L,
    "legumenes",     643L,
    "maizefor",      636L,
    "mixedgrass",    645L,
    "oilseedfor",    642L,
    "ryefor",        638L,
    "sorghumfor",    637L,
    "swedefor",      649L,
    "turnipfor",     646L,
    "vegfor",        655L
  )
}

testthat::test_that("the forage layers feed the forage items, pooled", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")
  forage <- .forage_layers()

  found <- earthstat |>
    dplyr::filter(earthstat_name %in% forage$earthstat_name) |>
    dplyr::arrange(earthstat_name)

  testthat::expect_equal(
    as.integer(found$item_prod_code),
    forage$item_prod_code
  )
  # One pooled group, and only these 16 rows in it: the per-item layers keep
  # the circa-2000 reporting vocabulary, and the United States' `grassnes`
  # sits only on its Mexican border (see `R/soil_carbon_fodder.R`).
  testthat::expect_true(all(found$pattern_group %in% "fodder"))
  testthat::expect_setequal(
    earthstat$earthstat_name[earthstat$pattern_group %in% "fodder"],
    forage$earthstat_name
  )
  # No layer is left out for want of an FAO name any more.
  testthat::expect_false(any(
    earthstat$unmapped_reason %in% "no_fao_crop_name"
  ))
})

testthat::test_that("legumenes is forage legumes, not a fresh vegetable", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")

  legumenes <- earthstat[earthstat$earthstat_name == "legumenes", ]
  testthat::expect_equal(as.integer(legumenes$item_prod_code), 643L)
  testthat::expect_equal(
    earthstat$earthstat_name[earthstat$item_prod_code %in% 463],
    "vegetablenes"
  )
})

testthat::test_that("pimento is dry chillies (689), leaving spicenes on 723", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")

  pimento <- earthstat[earthstat$earthstat_name == "pimento", ]
  testthat::expect_equal(as.integer(pimento$item_prod_code), 689L)
  testthat::expect_equal(
    earthstat$earthstat_name[earthstat$item_prod_code %in% 723],
    "spicenes"
  )
})

# The soil carbon fodder layer (whep#1118) reads the same 16 rasters through
# its own list; until that layer is retired the two must not drift apart.
testthat::test_that("the soil carbon fodder layers agree with the crosswalk", {
  earthstat <- .read_extdata_csv("earthstat_mapping.csv")
  fodder <- whep:::.fodder_earthstat_layers()

  expected <- earthstat$item_prod_code[
    match(fodder$earthstat_name, earthstat$earthstat_name)
  ]

  testthat::expect_equal(as.integer(fodder$item_prod_code), expected)
})
