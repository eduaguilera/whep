# Fixtures ---------------------------------------------------------------------

# One polity (area_code 10) with two cells. The engine intake is keyed by cell
# for the grid tests and by country (sub_territory NA) for the polity tests.
.nmf_intake <- function(sub_territory = "0.25_50.25") {
  tibble::tribble(
    ~year, ~territory, ~livestock_category, ~item_cbs_code, ~feed_quality,
    ~intake_dm_t,
    2010L, "10", "Cattle_milk", 2513L, "high_quality", 200,
    2010L, "10", "Cattle_milk", NA, "grass", 600,
    2010L, "10", "Pigs", 2513L, "high_quality", 300
  ) |>
    dplyr::mutate(sub_territory = sub_territory, .after = "territory")
}

.nmf_gridded <- function(sub_territory = "0.25_50.25") {
  list(
    crops = tibble::tribble(
      ~year, ~territory, ~crop, ~manure_n_receptivity, ~crop_n_cap,
      2010L, "10", "15", 6, 500
    ) |>
      dplyr::mutate(sub_territory = sub_territory, .after = "territory")
  )
}

.nmf_primary_prod <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2010L, 10L, 2511L, "ha", 300,
    2010L, 10L, 2514L, "ha", 100
  )
}

.nmf_row <- function(
  item_code,
  item,
  element,
  value,
  area = 10L,
  source = "FAO TIER 1"
) {
  tibble::tibble(
    `Area Code` = area,
    Area = "Somewhere",
    `Item Code` = item_code,
    Item = item,
    Element = element,
    Year = 2010L,
    Source = source,
    Unit = "kg",
    Value = value
  )
}

# The FAOSTAT pin as it is shaped: leaves, the aggregates that sum them, a
# second reporting source and a continental rollup that must all be ignored.
.nmf_manure_pin <- function() {
  applied <- "Manure applied to soils (N content)"
  pasture <- "Manure left on pasture (N content)"
  dplyr::bind_rows(
    .nmf_row(1755L, "All Animals", applied, 20000),
    .nmf_row(1755L, "All Animals", applied, 99999, source = "UNFCCC"),
    .nmf_row(1755L, "All Animals", applied, 88888, area = 5100L),
    .nmf_row(960L, "Cattle, dairy", pasture, 3000),
    .nmf_row(976L, "Sheep", pasture, 1000),
    .nmf_row(1052L, "Chickens, layers", pasture, 500),
    .nmf_row(1177L, "Llamas", pasture, 200),
    .nmf_row(1757L, "Cattle", pasture, 3000),
    .nmf_row(1749L, "Sheep and Goats", pasture, 1000),
    .nmf_row(1054L, "Chickens", pasture, 500),
    .nmf_row(2029L, "Poultry Birds", pasture, 500),
    .nmf_row(1760L, "Camels and Llamas", pasture, 200),
    .nmf_row(1755L, "All Animals", pasture, 4700),
    .nmf_row(1755L, "All Animals", pasture, 77777, source = "UNFCCC")
  )
}

.nmf_cell_polity <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, 10L, 1, 3000,
    0.75, 50.25, 10L, 1, 3000
  )
}

.nmf_livestock_spatial <- function() {
  list(
    gridded_pasture = tibble::tribble(
      ~lon, ~lat, ~year, ~pasture_ha, ~rangeland_ha,
      0.25, 50.25, 2010L, 300, 100,
      0.75, 50.25, 2010L, 100, 100
    ),
    gridded_cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 50.25, 2010L, 100,
      0.75, 50.25, 2010L, 300
    ),
    manure_pattern = NULL
  )
}

.nmf_polity_data <- function() {
  list(
    livestock_intake = .nmf_intake(NA_character_),
    gridded = .nmf_gridded(NA_character_),
    methods = list(allocation = list(cap_method = "potential_uptake")),
    primary_prod = .nmf_primary_prod(),
    manure = .nmf_manure_pin(),
    manure_method = "faostat"
  )
}

.nmf_grid_data <- function() {
  c(
    .nmf_polity_data(),
    list(
      cell_polity = .nmf_cell_polity(),
      livestock_spatial = .nmf_livestock_spatial(),
      crop_allocation = .ca_static_allocation(
        .nmf_cell_polity(),
        tibble::tribble(
          ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
          0.25, 50.25, 15L, 1,
          0.75, 50.25, 56L, 1
        ),
        tibble::tribble(
          ~lon, ~lat, ~year, ~luh2_type, ~type_ha,
          0.25, 50.25, 2010L, "c3ann", 100,
          0.75, 50.25, 2010L, "c3ann", 300
        )
      ),
      nhx = tibble::tribble(
        ~lon, ~lat, ~year, ~value_g,
        0.25, 50.25, 2010L, 1e9,
        0.75, 50.25, 2010L, 1e9
      ),
      noy = tibble::tribble(
        ~lon, ~lat, ~year, ~value_g,
        0.25, 50.25, 2010L, 1e9,
        0.75, 50.25, 2010L, 1e9
      ),
      ag_land_support = tibble::tribble(
        ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~land_use, ~area_ha,
        0.25, 50.25, 10L, 2511L, 2010L, "cropland", 100,
        0.75, 50.25, 10L, 2514L, 2010L, "cropland", 300,
        0.25, 50.25, 10L, 3000L, 2010L, "grassland", 400,
        0.75, 50.25, 10L, 3000L, 2010L, "grassland", 200
      )
    )
  )
}

# The engine's own solid share, computed here independently of the helper.
.nmf_engine_solid_share <- function(data) {
  applied <- .nmf_quiet_engine(whep::build_livestock_nutrient_flows(
    data$livestock_intake,
    resolution = "national",
    methods = data$methods,
    gridded = data$gridded
  ))$applied
  solid <- sum(applied$applied_n[applied$manure_type == "Solid"])
  liquid <- sum(applied$applied_n[applied$manure_type == "Liquid"])
  solid / (solid + liquid)
}

.nmf_mass <- function(out, types) {
  sum(out$n_input_t[out$fert_type %in% types])
}

# Muffles the unmapped-species warning every fixture raises (llamas) and the
# manure engine's own "Unknown or uninitialised column: `method_bedding_mms`"
# warning, which it raises on every call without bedding (pre-existing).
.nmf_quiet <- function(expr) {
  suppressMessages(
    withCallingHandlers(
      .nmf_quiet_engine(expr),
      whep_manure_faostat_unmapped = \(w) invokeRestart("muffleWarning")
    )
  )
}

.nmf_quiet_engine <- function(expr) {
  withCallingHandlers(
    expr,
    warning = \(w) {
      if (grepl("method_bedding_mms", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# Tests ------------------------------------------------------------------------

testthat::test_that("an unknown manure_method is refused", {
  testthat::expect_error(
    whep::build_n_inputs(data = list(), manure_method = "gleam")
  )
  testthat::expect_error(
    whep::build_n_inputs(data = list(manure_method = "gleam", manure = 1)),
    class = "rlang_error"
  )
})

testthat::test_that("faostat applied manure keeps its national mass", {
  data <- .nmf_polity_data()
  out <- .nmf_quiet(whep::build_n_inputs(resolution = "polity", data = data))
  # 20,000 kg of the FAO TIER 1 row only: the UNFCCC duplicate and the
  # continental rollup never reach the balance.
  testthat::expect_equal(
    .nmf_mass(out, c("manure_solid", "manure_liquid")),
    20,
    tolerance = 1e-10
  )
  share <- .nmf_engine_solid_share(data)
  testthat::expect_gt(share, 0)
  testthat::expect_lt(share, 1)
  testthat::expect_equal(
    .nmf_mass(out, "manure_solid"),
    20 * share,
    tolerance = 1e-10
  )
})

testthat::test_that("faostat applied manure is split over crops by area", {
  out <- .nmf_quiet(
    whep::build_n_inputs(resolution = "polity", data = .nmf_polity_data())
  )
  applied <- out |>
    dplyr::filter(.data$fert_type %in% c("manure_solid", "manure_liquid")) |>
    dplyr::summarise(n = sum(.data$n_input_t), .by = "item_cbs_code") |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_equal(applied$item_cbs_code, c(2511L, 2514L))
  testthat::expect_equal(applied$n, c(15, 5), tolerance = 1e-10)
})

testthat::test_that("faostat pasture manure sums the mapped species", {
  testthat::expect_warning(
    out <- suppressMessages(.nmf_quiet_engine(
      whep::build_n_inputs(resolution = "polity", data = .nmf_polity_data())
    )),
    class = "whep_manure_faostat_unmapped"
  )
  excreta <- dplyr::filter(out, .data$fert_type == "excreta")
  # Cattle dairy 3000 + sheep 1000 + layers 500 kg; the aggregates are not
  # added again and llamas, which the mapping does not name, are excluded
  # with the warning above.
  testthat::expect_equal(sum(excreta$n_input_t), 4.5, tolerance = 1e-10)
  testthat::expect_true(all(excreta$item_cbs_code == 3000L))
})

testthat::test_that("the unmapped-species warning names item and tonnage", {
  testthat::expect_warning(
    suppressMessages(.nmf_quiet_engine(
      whep::build_n_inputs(resolution = "polity", data = .nmf_polity_data())
    )),
    "Llamas \\(1177\\): 0.2 t N"
  )
})

testthat::test_that("faostat rows are stamped with their source", {
  out <- .nmf_quiet(
    whep::build_n_inputs(resolution = "polity", data = .nmf_polity_data())
  )
  manure <- c("excreta", "manure_solid", "manure_liquid")
  testthat::expect_true(all(
    out$method_manure[out$fert_type %in% manure] == "faostat"
  ))
  testthat::expect_true(all(is.na(out$method_manure[
    !out$fert_type %in% manure
  ])))
})

testthat::test_that("a country-year with no engine split is booked as solid", {
  data <- .nmf_polity_data()
  data$manure <- dplyr::bind_rows(
    data$manure,
    .nmf_row(
      1755L,
      "All Animals",
      "Manure applied to soils (N content)",
      8000,
      area = 203L
    )
  )
  data$primary_prod <- dplyr::bind_rows(
    data$primary_prod,
    tibble::tibble(
      year = 2010L,
      area_code = 203L,
      item_cbs_code = 2511L,
      unit = "ha",
      value = 50
    )
  )
  testthat::expect_warning(
    out <- .nmf_quiet(whep::build_n_inputs(resolution = "polity", data = data)),
    class = "whep_manure_faostat_all_solid"
  )
  spain <- dplyr::filter(out, .data$area_code == 203L)
  testthat::expect_equal(unique(spain$fert_type), "manure_solid")
  testthat::expect_equal(unique(spain$method_manure), "faostat_all_solid")
  testthat::expect_equal(sum(spain$n_input_t), 8, tolerance = 1e-10)
  # The country the engine does split keeps the plain stamp.
  testthat::expect_true(all(
    out$method_manure[out$area_code == 10L & !is.na(out$method_manure)] ==
      "faostat"
  ))
})

testthat::test_that("faostat pasture manure follows the livestock proxies", {
  out <- .nmf_quiet(
    whep::build_n_inputs(resolution = "grid", data = .nmf_grid_data())
  )
  excreta <- out |>
    dplyr::filter(.data$fert_type == "excreta") |>
    dplyr::arrange(.data$lon)
  # Cattle and sheep (pasture proxy) follow pasture + rangeland, 400:200;
  # layers (cropland proxy) follow cropland, 100:300.
  testthat::expect_equal(
    excreta$n_input_t,
    c(4 * 400 / 600 + 0.5 * 100 / 400, 4 * 200 / 600 + 0.5 * 300 / 400),
    tolerance = 1e-10
  )
  testthat::expect_equal(sum(excreta$n_input_t), 4.5, tolerance = 1e-10)
})

testthat::test_that("faostat pasture rows keep their species mix", {
  # Cattle dairy 3 t and layers 0.5 t are CPP, sheep 1 t is SO (IPCC 2019
  # Table 11.1); llamas are excluded upstream with their own warning.
  out <- .nmf_quiet(
    whep::build_n_inputs(resolution = "polity", data = .nmf_polity_data())
  )
  excreta <- dplyr::filter(out, .data$fert_type == "excreta")
  testthat::expect_equal(nrow(excreta), 1L)
  testthat::expect_equal(excreta$excreta_cpp_share, 3.5 / 4.5)
  testthat::expect_equal(
    excreta$method_excreta_species,
    "faostat_species_group"
  )
  testthat::expect_true(all(is.na(
    out$excreta_cpp_share[out$fert_type != "excreta"]
  )))
})

testthat::test_that("faostat grid excreta carries each cell's own mix", {
  out <- .nmf_quiet(
    whep::build_n_inputs(resolution = "grid", data = .nmf_grid_data())
  )
  excreta <- out |>
    dplyr::filter(.data$fert_type == "excreta") |>
    dplyr::arrange(.data$lon)
  # Cattle and sheep follow pasture + rangeland (400:200), layers cropland
  # (100:300), so the cells differ in mix as well as in mass.
  cattle <- 3 * c(400, 200) / 600
  layers <- 0.5 * c(100, 300) / 400
  sheep <- 1 * c(400, 200) / 600
  testthat::expect_equal(
    excreta$excreta_cpp_share,
    (cattle + layers) / (cattle + layers + sheep),
    tolerance = 1e-10
  )
  # The N-weighted cell shares re-aggregate to the national mix.
  testthat::expect_equal(
    sum(excreta$excreta_cpp_share * excreta$n_input_t) /
      sum(excreta$n_input_t),
    3.5 / 4.5,
    tolerance = 1e-10
  )
  testthat::expect_true(all(
    excreta$method_excreta_species == "faostat_species_group"
  ))
})

testthat::test_that("faostat grid applied manure re-aggregates to national", {
  # With a local-grain (per-cell) engine intake, the grain the default manure
  # term needs to reach cells at all.
  data <- .nmf_grid_data()
  data$livestock_intake <- .nmf_intake("0.25_50.25")
  data$gridded <- .nmf_gridded("0.25_50.25")
  out <- .nmf_quiet(whep::build_n_inputs(resolution = "grid", data = data))
  testthat::expect_false(anyNA(out$lon))
  testthat::expect_equal(
    .nmf_mass(out, c("manure_solid", "manure_liquid")),
    20,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    .nmf_mass(out, "manure_solid"),
    20 * .nmf_engine_solid_share(data),
    tolerance = 1e-10
  )
})

testthat::test_that("the faostat grid path runs on a national engine intake", {
  # A national intake cannot be placed on cells by the engine itself, but under
  # "faostat" it only supplies the solid share, so the grid build succeeds.
  out <- .nmf_quiet(
    whep::build_n_inputs(resolution = "grid", data = .nmf_grid_data())
  )
  testthat::expect_true(all(
    c("excreta", "manure_solid", "manure_liquid") %in% out$fert_type
  ))
  testthat::expect_false(anyNA(out$lon))
})

testthat::test_that("pasture manure with no proxy cell is reported, not lost", {
  data <- .nmf_grid_data()
  data$livestock_spatial$gridded_pasture$pasture_ha <- 0
  data$livestock_spatial$gridded_pasture$rangeland_ha <- 0
  caught <- character()
  withCallingHandlers(
    .nmf_quiet(whep::build_n_inputs(resolution = "grid", data = data)),
    warning = function(w) {
      caught <<- c(caught, class(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true("whep_manure_faostat_unplaced" %in% caught)
})

testthat::test_that("small unplaced FAOSTAT pasture N still warns under large national mass", {
  species <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~pasture_n_t,
    2010L, "AUS-1901-2025", "cattle",       1e8,
    2010L, "ISL-1800-2025", "cattle",       0.01
  )
  gridded <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~species_group, ~pasture_n_t,
    0.25, 50.25, "AUS-1901-2025", 2010L, "cattle",       1e8
  )
  w <- testthat::expect_warning(
    whep:::.ni_warn_pasture_unplaced(species, gridded),
    class = "whep_manure_faostat_unplaced"
  )
  msg <- cli::ansi_strip(paste(
    rlang::cnd_message(w, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg, "0.01 t", fixed = TRUE)
  testthat::expect_match(msg, "ISL-1800-2025", fixed = TRUE)

  # Zero-mass unplaced polity stays quiet.
  zero_species <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~pasture_n_t,
    2010L, "AUS-1901-2025", "cattle",       10,
    2010L, "ISL-1800-2025", "cattle",       0
  )
  zero_gridded <- dplyr::mutate(gridded, pasture_n_t = 10)
  testthat::expect_no_warning(
    whep:::.ni_warn_pasture_unplaced(zero_species, zero_gridded)
  )

  # Unplaced species group inside a polity whose other species group placed.
  split_species <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~pasture_n_t,
    2010L, "AUS-1901-2025", "cattle",       1e8,
    2010L, "AUS-1901-2025", "pigs",         0.01
  )
  w_split <- testthat::expect_warning(
    whep:::.ni_warn_pasture_unplaced(split_species, gridded),
    class = "whep_manure_faostat_unplaced"
  )
  msg_split <- cli::ansi_strip(paste(
    rlang::cnd_message(w_split, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg_split, "0.01 t", fixed = TRUE)
  testthat::expect_match(msg_split, "AUS-1901-2025", fixed = TRUE)
})

testthat::test_that("faostat needs the engine intake for its split", {
  data <- .nmf_polity_data()
  data$livestock_intake <- NULL
  testthat::expect_error(
    whep::build_n_inputs(resolution = "polity", data = data),
    class = "whep_manure_faostat_input"
  )
})

testthat::test_that("faostat on a grid needs the livestock surfaces", {
  data <- .nmf_grid_data()
  data$livestock_spatial <- NULL
  testthat::expect_error(
    whep::build_n_inputs(resolution = "grid", data = data),
    class = "whep_manure_faostat_input"
  )
})

# `data$manure` partial-matches `data$manure_method`, so without `[[` a missing
# pin read as the string "faostat" and crashed inside dplyr::filter().
testthat::test_that("faostat without the manure pin names it, on a polity", {
  data <- .nmf_polity_data()
  data$manure <- NULL
  testthat::expect_error(
    whep::build_n_inputs(resolution = "polity", data = data),
    regexp = "data$manure",
    fixed = TRUE,
    class = "whep_manure_faostat_input"
  )
})

testthat::test_that("faostat without the manure pin names it, on a grid", {
  data <- .nmf_grid_data()
  data$manure <- NULL
  testthat::expect_error(
    whep::build_n_inputs(resolution = "grid", data = data),
    regexp = "data$manure",
    fixed = TRUE,
    class = "whep_manure_faostat_input"
  )
})

testthat::test_that("faostat chosen by argument without the pin aborts", {
  data <- .nmf_polity_data()
  data$manure <- NULL
  data$manure_method <- NULL
  testthat::expect_error(
    whep::build_n_inputs(
      resolution = "polity",
      data = data,
      manure_method = "faostat"
    ),
    class = "whep_manure_faostat_input"
  )
})

testthat::test_that("a renamed pasture element aborts rather than vanishing", {
  data <- .nmf_polity_data()
  data$manure$Element[
    data$manure$Element == "Manure left on pasture (N content)"
  ] <- "Manure on pasture (N)"
  testthat::expect_error(
    .nmf_quiet_engine(whep::build_n_inputs(resolution = "polity", data = data)),
    class = "whep_absent_label"
  )
})

testthat::test_that("a leaf set that misses All Animals aborts", {
  data <- .nmf_polity_data()
  data$manure <- dplyr::filter(data$manure, .data$Item != "Sheep")
  testthat::expect_error(
    .nmf_quiet_engine(whep::build_n_inputs(resolution = "polity", data = data)),
    class = "whep_manure_faostat_leaves"
  )
})

testthat::test_that("a non-kg unit aborts", {
  data <- .nmf_polity_data()
  data$manure$Unit <- "t"
  testthat::expect_error(
    whep::build_n_inputs(resolution = "polity", data = data),
    "not in"
  )
})

testthat::test_that("a broken manure pin is ignored under the default", {
  # The engine source never reads `manure`, so under the default a pin that
  # would abort the faostat source changes nothing.
  broken <- tibble::tibble(Element = "nothing useful")
  data <- .nmf_polity_data()
  data$manure_method <- NULL
  default <- .nmf_quiet(
    whep::build_n_inputs(resolution = "polity", data = data)
  )
  data$manure <- broken
  testthat::expect_identical(
    .nmf_quiet(whep::build_n_inputs(resolution = "polity", data = data)),
    default
  )
  data$manure_method <- "faostat"
  testthat::expect_error(
    whep::build_n_inputs(resolution = "polity", data = data),
    class = "whep_absent_label"
  )
})

testthat::test_that("the driver builds the faostat stages only when chosen", {
  testthat::expect_identical(
    whep:::.ni_manure_stages("livestock_intake"),
    character()
  )
  testthat::expect_identical(
    whep:::.ni_manure_stages("faostat"),
    c("manure", "livestock_spatial")
  )
})

testthat::test_that("the manure stream is requested by its source's inputs", {
  testthat::expect_true(
    "manure" %in%
      whep:::.ni_requested_streams(list(livestock_intake = 1))
  )
  testthat::expect_false(
    "manure" %in%
      whep:::.ni_requested_streams(
        list(livestock_intake = 1, manure_method = "faostat")
      )
  )
  testthat::expect_true(
    "manure" %in%
      whep:::.ni_requested_streams(
        list(livestock_intake = 1, manure = 1, manure_method = "faostat")
      )
  )
})

testthat::test_that("every FAOSTAT pasture leaf in the pin maps or is named", {
  # The leaves the 2010 pin carries (measured): each either maps to a species
  # group of livestock_mapping.csv or is the one the mapping lacks. 1051
  # breeding swine joined pigs with whep#1274.
  leaves <- c(
    946L,
    960L,
    961L,
    976L,
    1016L,
    1049L,
    1051L,
    1052L,
    1053L,
    1068L,
    1079L,
    1096L,
    1107L,
    1110L,
    1126L,
    1177L
  )
  mapping <- whep:::.ni_livestock_mapping(list())
  testthat::expect_setequal(
    setdiff(leaves, mapping$item_code),
    1177L
  )
  testthat::expect_length(
    intersect(whep:::.ni_faostat_aggregate_items(), mapping$item_code),
    0L
  )
})

testthat::test_that("applied manure with no crop share is dropped and recorded", {
  pin <- dplyr::bind_rows(
    .nmf_manure_pin(),
    .nmf_row(
      1755L,
      "All Animals",
      "Manure applied to soils (N content)",
      8000,
      area = 203L
    )
  )
  supported <- tibble::tibble(year = 2010L, area_code = 10L)
  out <- whep:::.n_drop_uncelled_manure(pin, supported, "drop")
  testthat::expect_equal(out$removed$area_code, 203L)
  testthat::expect_equal(out$removed$manure_applied_n_t, 8)
  testthat::expect_equal(out$removed$share_of_global, 8 / 28)
  # Only Spain's applied row goes; every pasture row stays.
  testthat::expect_equal(nrow(pin) - nrow(out$manure), 1L)
  testthat::expect_false(any(
    out$manure$`Area Code` == 203L &
      out$manure$Element == "Manure applied to soils (N content)"
  ))
  testthat::expect_error(
    whep:::.n_drop_uncelled_manure(pin, supported, "abort"),
    class = "whep_uncelled_manure"
  )
})

testthat::test_that("nothing is dropped when every polity is supported", {
  supported <- tibble::tibble(year = 2010L, area_code = 10L)
  out <- whep:::.n_drop_uncelled_manure(.nmf_manure_pin(), supported, "abort")
  testthat::expect_identical(out$manure, .nmf_manure_pin())
  testthat::expect_equal(nrow(out$removed), 0L)
})

testthat::test_that("FAOSTAT regional rollups never reach the pasture term", {
  data <- .nmf_polity_data()
  data$manure <- dplyr::bind_rows(
    data$manure,
    .nmf_row(
      976L,
      "Sheep",
      "Manure left on pasture (N content)",
      50000,
      area = 420L
    ),
    .nmf_row(
      1755L,
      "All Animals",
      "Manure left on pasture (N content)",
      50000,
      area = 420L
    )
  )
  out <- .nmf_quiet(whep::build_n_inputs(resolution = "polity", data = data))
  testthat::expect_equal(
    sum(out$n_input_t[out$fert_type == "excreta"]),
    4.5,
    tolerance = 1e-10
  )
})

testthat::test_that("faostat manure runs natively on polity_code at polity and grid resolution", {
  # Pure polity_code inputs (zero area_code column) at polity resolution
  pol_data <- list(
    livestock_intake = .nmf_intake(NA_character_) |>
      dplyr::mutate(territory = "AUS-1901-2025"),
    gridded = .nmf_gridded(NA_character_) |>
      purrr::modify_at(
        "crops",
        \(df) dplyr::mutate(df, territory = "AUS-1901-2025")
      ),
    methods = list(allocation = list(cap_method = "potential_uptake")),
    primary_prod = .nmf_primary_prod() |>
      dplyr::mutate(polity_code = "AUS-1901-2025") |>
      dplyr::select(-"area_code"),
    manure = .nmf_manure_pin() |>
      dplyr::filter(.data[["Area Code"]] == 10L) |>
      dplyr::mutate(polity_code = "AUS-1901-2025") |>
      dplyr::select(-"Area Code"),
    manure_method = "faostat"
  )

  out_legacy_pol <- .nmf_quiet(
    whep::build_n_inputs(resolution = "polity", data = .nmf_polity_data())
  )
  out_native_pol <- .nmf_quiet(
    whep::build_n_inputs(resolution = "polity", data = pol_data)
  )

  testthat::expect_true("polity_code" %in% names(out_native_pol))
  testthat::expect_false("area_code" %in% names(out_native_pol))
  testthat::expect_equal(
    .nmf_mass(out_native_pol, c("manure_solid", "manure_liquid")),
    .nmf_mass(out_legacy_pol, c("manure_solid", "manure_liquid")),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    .nmf_mass(out_native_pol, "manure_solid"),
    .nmf_mass(out_legacy_pol, "manure_solid"),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    .nmf_mass(out_native_pol, "excreta"),
    .nmf_mass(out_legacy_pol, "excreta"),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    out_native_pol$excreta_cpp_share[out_native_pol$fert_type == "excreta"],
    out_legacy_pol$excreta_cpp_share[out_legacy_pol$fert_type == "excreta"],
    tolerance = 1e-10
  )

  # Boundary 1 raw FAOSTAT manure pin into polity_code-native inputs
  pol_raw_pin <- pol_data
  pol_raw_pin$manure <- .nmf_manure_pin()
  out_raw_pin <- .nmf_quiet(
    whep::build_n_inputs(resolution = "polity", data = pol_raw_pin)
  )
  testthat::expect_false("area_code" %in% names(out_raw_pin))
  testthat::expect_equal(
    .nmf_mass(out_raw_pin, c("manure_solid", "manure_liquid", "excreta")),
    24.5,
    tolerance = 1e-10
  )

  # Pure polity_code inputs at grid resolution (exact cell-by-cell parity)
  cell_pol <- .nmf_cell_polity() |>
    dplyr::mutate(polity_code = "AUS-1901-2025") |>
    dplyr::select(-"area_code")
  gridded_crops_pol <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, "AUS-1901-2025", 15L,            2010L, 100,         0,
    0.75, 50.25, "AUS-1901-2025", 56L,            2010L, 300,         0
  )
  grid_data_pol <- c(
    pol_data,
    list(
      cell_polity = cell_pol,
      livestock_spatial = .nmf_livestock_spatial(),
      gridded_crops = gridded_crops_pol,
      ag_land_support = .nmf_grid_data()$ag_land_support |>
        dplyr::mutate(polity_code = "AUS-1901-2025") |>
        dplyr::select(-"area_code")
    )
  )

  out_legacy_grid <- .nmf_quiet(
    whep::build_n_inputs(resolution = "grid", data = .nmf_grid_data())
  )
  out_native_grid <- .nmf_quiet(
    whep:::.n_inputs_manure_faostat(grid_data_pol)
  )
  testthat::expect_true("polity_code" %in% names(out_native_grid))
  testthat::expect_false("area_code" %in% names(out_native_grid))
  for (ft in c("manure_solid", "manure_liquid", "excreta")) {
    got <- out_native_grid |>
      dplyr::filter(.data$fert_type == ft) |>
      dplyr::arrange(.data$lon, .data$lat, .data$item_cbs_code)
    want <- out_legacy_grid |>
      dplyr::filter(.data$fert_type == ft) |>
      dplyr::arrange(.data$lon, .data$lat, .data$item_cbs_code)
    testthat::expect_equal(got$n_input_t, want$n_input_t, tolerance = 1e-10)
  }

  # .n_drop_uncelled_manure() on pure polity_code inputs
  manure_pol <- dplyr::bind_rows(
    pol_data$manure,
    .nmf_row(
      1755L,
      "All Animals",
      "Manure applied to soils (N content)",
      8000,
      area = 203L
    ) |>
      dplyr::mutate(polity_code = "ESP-1800-2025") |>
      dplyr::select(-"Area Code")
  )
  supported_pol <- tibble::tibble(year = 2010L, polity_code = "AUS-1901-2025")
  dropped <- whep:::.n_drop_uncelled_manure(manure_pol, supported_pol, "drop")
  testthat::expect_false("area_code" %in% names(dropped$removed))
  testthat::expect_equal(dropped$removed$polity_code, "ESP-1800-2025")
  testthat::expect_equal(dropped$removed$manure_applied_n_t, 8)
  testthat::expect_equal(dropped$removed$share_of_global, 8 / 28)
  testthat::expect_equal(nrow(manure_pol) - nrow(dropped$manure), 1L)
  testthat::expect_error(
    whep:::.n_drop_uncelled_manure(manure_pol, supported_pol, "abort"),
    class = "whep_uncelled_manure"
  )
})


testthat::test_that("FAOSTAT manure helpers preserve restricted provenance and zero .internal.selfref", {
  pin_r <- whep::whep_carry_access(
    dplyr::mutate(.nmf_manure_pin(), data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  sp <- whep:::.ni_pasture_by_species(pin_r)
  testthat::expect_s3_class(sp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(sp), "restricted")
  testthat::expect_null(attr(sp, ".internal.selfref"))

  mapping <- whep:::.ni_livestock_mapping(list())
  grp <- suppressWarnings(whep:::.ni_pasture_species_groups(sp, mapping))
  testthat::expect_s3_class(grp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(grp), "restricted")
  testthat::expect_null(attr(grp, ".internal.selfref"))

  pol_out <- whep:::.ni_pasture_polity(grp)
  testthat::expect_s3_class(pol_out, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(pol_out), "restricted")
  testthat::expect_null(attr(pol_out, ".internal.selfref"))

  supported <- tibble::tibble(year = 2010L, polity_code = "ESP-1800-2025")
  dropped <- whep:::.n_drop_uncelled_manure(pin_r, supported, action = "drop")
  testthat::expect_s3_class(dropped$removed, "whep_restricted_tbl")
  testthat::expect_identical(
    whep::whep_data_access(dropped$removed),
    "restricted"
  )
  testthat::expect_null(attr(dropped$removed, ".internal.selfref"))
})


testthat::test_that(".ni_spread_country_to_crops accepts legacy area_code shares directly", {
  totals <- tibble::tibble(year = 2010L, area_code = 10L, n_t = 100)
  shares <- tibble::tibble(
    year = 2010L,
    area_code = 10L,
    item_cbs_code = c(2511L, 2514L),
    area_share = c(0.6, 0.4)
  )
  out <- whep:::.ni_spread_country_to_crops(
    totals,
    shares,
    data = list(cell_polity = NULL)
  )
  testthat::expect_true("area_code" %in% names(out))
  testthat::expect_false("polity_code" %in% names(out))
  testthat::expect_equal(out$n_input_t[order(out$item_cbs_code)], c(60, 40))
})

testthat::test_that("manure method, stream, and input guards enforce contracts", {
  testthat::expect_identical(
    whep:::.ni_manure_methods(),
    c("livestock_intake", "faostat")
  )
  testthat::expect_identical(
    whep:::.ni_manure_method(list()),
    "livestock_intake"
  )
  testthat::expect_identical(
    whep:::.ni_manure_method(list(manure_method = "faostat")),
    "faostat"
  )
  testthat::expect_error(
    whep:::.ni_manure_method(list(manure_method = "unknown")),
    class = "rlang_error"
  )
  testthat::expect_identical(
    whep:::.ni_manure_stream_inputs("livestock_intake"),
    "livestock_intake"
  )
  testthat::expect_identical(
    whep:::.ni_manure_stream_inputs("faostat"),
    c("manure", "livestock_intake")
  )

  # Missing primary_prod aborts with whep_manure_faostat_input
  d <- .nmf_polity_data()
  d$primary_prod <- NULL
  testthat::expect_error(
    whep:::.ni_check_faostat_inputs(d),
    regexp = "primary_prod",
    class = "whep_manure_faostat_input"
  )
})

testthat::test_that(".ni_split_applied conserves applied N mass across edge shares and access", {
  totals <- tibble::tribble(
    ~year, ~polity_code,    ~manure_applied_n_t,
    2010L, "AUS-1901-2025", 100,
    2010L, "ESP-1800-2025", 50,
    2010L, "FRA-1919-2025", 40,
    2010L, "DEU-1990-2025", 25,
    2010L, "ITA-1947-2025", 0,
    2010L, "PRT-1800-2025", -5,
    2010L, "BEL-1830-2025", NA_real_
  )
  shares <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~solid_share,
      2010L, "AUS-1901-2025", 0.35,
      2010L, "ESP-1800-2025", 0,
      2010L, "FRA-1919-2025", 1
    ),
    tibble::tibble(data_access = "restricted")
  )

  testthat::expect_warning(
    split_out <- whep:::.ni_split_applied(totals, shares),
    class = "whep_manure_faostat_all_solid"
  )
  testthat::expect_identical(whep::whep_data_access(split_out), "restricted")
  testthat::expect_null(attr(split_out, ".internal.selfref", exact = TRUE))

  # Positive-total polities conserved to machine precision; <=0 / NA dropped
  by_pol <- split_out |>
    dplyr::summarise(n_sum = sum(.data$n_t), .by = c("year", "polity_code")) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    by_pol$polity_code,
    c("AUS-1901-2025", "DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_equal(by_pol$n_sum, c(100, 25, 50, 40), tolerance = 1e-12)

  # Boundary shares: solid_share = 0 puts 100% in liquid; solid_share = 1 in solid
  esp <- dplyr::filter(split_out, .data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp$n_t[esp$fert_type == "manure_solid"], 0)
  testthat::expect_equal(esp$n_t[esp$fert_type == "manure_liquid"], 50)
  fra <- dplyr::filter(split_out, .data$polity_code == "FRA-1919-2025")
  testthat::expect_equal(fra$n_t[fra$fert_type == "manure_solid"], 40)
  testthat::expect_equal(fra$n_t[fra$fert_type == "manure_liquid"], 0)

  # Unsplit polity (DEU) is wholly solid with faostat_all_solid provenance
  deu <- dplyr::filter(split_out, .data$polity_code == "DEU-1990-2025")
  testthat::expect_identical(deu$fert_type, "manure_solid")
  testthat::expect_identical(deu$method_manure, "faostat_all_solid")
  testthat::expect_equal(deu$n_t, 25)

  # 0-row shares books every positive polity as faostat_all_solid
  empty_sh <- shares[0L, ]
  testthat::expect_warning(
    all_sol <- whep:::.ni_split_applied(totals[1L:2L, ], empty_sh),
    class = "whep_manure_faostat_all_solid"
  )
  testthat::expect_true(all(all_sol$fert_type == "manure_solid"))
  testthat::expect_true(all(all_sol$method_manure == "faostat_all_solid"))
  testthat::expect_equal(sum(all_sol$n_t), 150)

  # All non-positive / NA totals return 0-row tibble preserving restricted access
  nonpos <- totals[5L:7L, ]
  out_empty <- whep:::.ni_split_applied(nonpos, shares)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
})

testthat::test_that(".ni_pasture_by_species enforces leaf-sum conservation and filters edge rows", {
  pasture <- "Manure left on pasture (N content)"
  pin_dt <- data.table::as.data.table(dplyr::bind_rows(
    # AUS 2010: cattle + sheep + all 8 aggregates present, leaves sum to 4000
    .nmf_row(960L, "Cattle, dairy", pasture, 3000, area = 10L),
    .nmf_row(976L, "Sheep", pasture, 1000, area = 10L),
    .nmf_row(1757L, "Cattle", pasture, 3000, area = 10L),
    .nmf_row(1749L, "Sheep and Goats", pasture, 1000, area = 10L),
    .nmf_row(1054L, "Chickens", pasture, 0, area = 10L),
    .nmf_row(2029L, "Poultry Birds", pasture, 0, area = 10L),
    .nmf_row(1048L, "Swine", pasture, 0, area = 10L),
    .nmf_row(1759L, "Mules and Asses", pasture, 0, area = 10L),
    .nmf_row(1760L, "Camels and Llamas", pasture, 0, area = 10L),
    .nmf_row(1755L, "All Animals", pasture, 4000, area = 10L),
    # ESP 2010: negative and NA leaf values filtered out; positive leaves match All Animals
    .nmf_row(976L, "Sheep", pasture, 2500, area = 203L),
    .nmf_row(1016L, "Goats", pasture, NA_real_, area = 203L),
    .nmf_row(1052L, "Chickens, layers", pasture, -100, area = 203L),
    .nmf_row(1755L, "All Animals", pasture, 2500, area = 203L),
    # Non-kg UNFCCC row outside keep must NOT trigger false unit abort
    dplyr::mutate(
      .nmf_row(
        1755L,
        "All Animals",
        pasture,
        999,
        area = 10L,
        source = "UNFCCC"
      ),
      Unit = "t"
    ),
    # World (5000) rollup ignored
    .nmf_row(960L, "Cattle, dairy", pasture, 5e6, area = 5000L)
  ))
  snap <- serialize(pin_dt, NULL)
  leaves <- whep:::.ni_pasture_by_species(pin_dt)
  testthat::expect_identical(serialize(pin_dt, NULL), snap)
  testthat::expect_null(attr(leaves, ".internal.selfref", exact = TRUE))
  testthat::expect_false(any(
    leaves$item_code %in% whep:::.ni_faostat_aggregate_items()
  ))
  by_pol <- leaves |>
    dplyr::summarise(n_t = sum(.data$n_t), .by = "polity_code") |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    by_pol$polity_code,
    c("AUS-1901-2025", "ESP-1800-2025")
  )
  testthat::expect_equal(by_pol$n_t, c(4, 2.5), tolerance = 1e-12)

  # Lowercase native polity_code schema works identically
  lower_pin <- tibble::tribble(
    ~year, ~polity_code,    ~item_code, ~item,           ~Element, ~Source,      ~Unit, ~Value,
    2010L, "AUS-1901-2025", 960L,       "Cattle, dairy", pasture,  "FAO TIER 1", "kg",  3000,
    2010L, "AUS-1901-2025", 1755L,      "All Animals",   pasture,  "FAO TIER 1", "kg",  3000
  )
  low_out <- whep:::.ni_pasture_by_species(lower_pin)
  testthat::expect_equal(low_out$n_t, 3)

  # Rounding difference within 1e-6 tolerance passes
  tol_rows <- tibble::tribble(
    ~year, ~polity_code,    ~item_code, ~item,           ~n_t,
    2010L, "AUS-1901-2025", 960L,       "Cattle, dairy", 100,
    2010L, "AUS-1901-2025", 1755L,      "All Animals",   100 + 5e-5
  )
  testthat::expect_equal(whep:::.ni_check_pasture_leaves(tol_rows)$n_t, 100)

  # UNFCCC-only pasture table returns 0 rows preserving restricted access
  unfccc <- whep::whep_carry_access(
    .nmf_row(1755L, "All Animals", pasture, 3000, source = "UNFCCC"),
    tibble::tibble(data_access = "restricted")
  )
  empty_sp <- whep:::.ni_pasture_by_species(unfccc)
  testthat::expect_identical(nrow(empty_sp), 0L)
  testthat::expect_identical(whep::whep_data_access(empty_sp), "restricted")
})

testthat::test_that(".ni_livestock_mapping and .ni_pasture_species_groups guard proxies and empty inputs", {
  # Unique species_proxy override deduplicates identical pairs cleanly
  override <- tibble::tribble(
    ~species_group, ~spatial_proxy,
    "cattle_dairy", "cropland",
    "cattle_dairy", "cropland",
    "sheep_goats",  "pasture"
  )
  mp <- whep:::.ni_livestock_mapping(list(
    livestock_spatial = list(species_proxy = override)
  ))
  testthat::expect_true(all(
    mp$spatial_proxy[mp$species_group == "cattle_dairy"] == "cropland"
  ))
  testthat::expect_true(all(is.na(mp$spatial_proxy[
    mp$species_group == "pigs"
  ])))

  # Present species group whose spatial_proxy is NA aborts cleanly
  sp_pig <- tibble::tribble(
    ~year, ~polity_code,    ~item_code, ~item,            ~n_t,
    2010L, "AUS-1901-2025", 1049L,      "Swine, market",  4
  )
  testthat::expect_error(
    whep:::.ni_pasture_species_groups(sp_pig, mp),
    regexp = "No spatial proxy"
  )

  # 0-row and all-unmapped species return 0 rows and preserve restricted access
  base_mp <- whep:::.ni_livestock_mapping(list())
  sp_empty <- whep::whep_carry_access(
    sp_pig[0L, ],
    tibble::tibble(data_access = "restricted")
  )
  g0 <- whep:::.ni_pasture_species_groups(sp_empty, base_mp)
  testthat::expect_identical(nrow(g0), 0L)
  testthat::expect_identical(whep::whep_data_access(g0), "restricted")

  sp_unmapped <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_code, ~item,    ~n_t,
      2010L, "AUS-1901-2025", 1177L,      "Llamas", 2.5
    ),
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_warning(
    g_un <- whep:::.ni_pasture_species_groups(sp_unmapped, base_mp),
    class = "whep_manure_faostat_unmapped"
  )
  testthat::expect_identical(nrow(g_un), 0L)
  testthat::expect_identical(whep::whep_data_access(g_un), "restricted")
})

testthat::test_that("pasture polity/grid helpers preserve bounds, empty schemas, and access", {
  # CPP share bounds: 100% CPP = 1, 100% SO = 0, mixed in (0, 1)
  sp_mix <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~pasture_n_t,
    2010L, "AUS-1901-2025", "cattle_dairy", 8,
    2010L, "ESP-1800-2025", "sheep_goats",  5,
    2010L, "FRA-1919-2025", "cattle_dairy", 3,
    2010L, "FRA-1919-2025", "sheep_goats",  1
  )
  pol <- whep:::.ni_pasture_polity(sp_mix) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(pol$n_input_t, c(8, 5, 4))
  testthat::expect_equal(pol$excreta_cpp_share, c(1, 0, 0.75))
  testthat::expect_true(all(
    pol$excreta_cpp_share >= 0 & pol$excreta_cpp_share <= 1
  ))

  # 0-row species on polity & grid returns 0-row schema without warning
  sp0 <- whep::whep_carry_access(
    sp_mix[0L, ],
    tibble::tibble(data_access = "restricted")
  )
  pol0 <- whep:::.ni_pasture_polity(sp0)
  testthat::expect_identical(nrow(pol0), 0L)
  testthat::expect_identical(whep::whep_data_access(pol0), "restricted")

  grid_d <- .nmf_grid_data()
  gr0 <- testthat::expect_no_warning(whep:::.ni_pasture_grid(sp0, grid_d))
  testthat::expect_identical(nrow(gr0), 0L)
  testthat::expect_identical(whep::whep_data_access(gr0), "restricted")

  # Non-overlapping cell_polity warns whep_manure_faostat_unplaced and returns 0 rows
  sp_res <- whep::whep_carry_access(
    sp_mix[2L, ],
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_warning(
    gr_unp <- whep:::.ni_pasture_grid(sp_res, grid_d),
    class = "whep_manure_faostat_unplaced"
  )
  testthat::expect_identical(nrow(gr_unp), 0L)
  testthat::expect_identical(whep::whep_data_access(gr_unp), "restricted")

  # .ni_faostat_applied with UNFCCC-only applied rows returns 0-row schema + access
  d_empty <- .nmf_polity_data()
  d_empty$manure <- whep::whep_carry_access(
    .nmf_row(
      1755L,
      "All Animals",
      "Manure applied to soils (N content)",
      20000,
      source = "UNFCCC"
    ),
    tibble::tibble(data_access = "restricted")
  )
  app0 <- .nmf_quiet(whep:::.ni_faostat_applied(d_empty))
  testthat::expect_identical(nrow(app0), 0L)
  testthat::expect_identical(whep::whep_data_access(app0), "restricted")
})

testthat::test_that(".ni_read_livestock_spatial filters pasture/cropland to requested years offline", {
  testthat::local_mocked_bindings(
    .read_spatial_input = function(path, filename, alias) {
      if (filename == "gridded_pasture.parquet") {
        tibble::tibble(
          lon = 0.25,
          lat = 50.25,
          year = c(2009L, 2010L, 2011L),
          pasture_ha = c(10, 20, 30),
          rangeland_ha = c(5, 10, 15)
        )
      } else if (filename == "gridded_cropland.parquet") {
        tibble::tibble(
          lon = 0.25,
          lat = 50.25,
          year = c(2009L, 2010L, 2011L),
          cropland_ha = c(100, 200, 300)
        )
      } else {
        tibble::tibble(lon = 0.25, lat = 50.25, weight = 1)
      }
    },
    .package = "whep"
  )

  sp <- whep:::.ni_read_livestock_spatial(c(2010L, 2011L))
  testthat::expect_named(
    sp,
    c("gridded_pasture", "gridded_cropland", "manure_pattern")
  )
  testthat::expect_identical(sp$gridded_pasture$year, c(2010L, 2011L))
  testthat::expect_identical(sp$gridded_cropland$year, c(2010L, 2011L))
  testthat::expect_identical(nrow(sp$manure_pattern), 1L)
})

testthat::test_that(".n_drop_uncelled_manure reconciles multi-year shares, empty inputs, and actions", {
  applied <- "Manure applied to soils (N content)"
  pin_multi <- tibble::tribble(
    ~polity_code,    ~`Item Code`, ~Item,         ~Element, ~Year, ~Source,      ~Unit, ~Value,
    "AUS-1901-2025", 1755L,        "All Animals", applied,  2010L, "FAO TIER 1", "kg",  60000,
    "ESP-1800-2025", 1755L,        "All Animals", applied,  2010L, "FAO TIER 1", "kg",  30000,
    "FRA-1919-2025", 1755L,        "All Animals", applied,  2010L, "FAO TIER 1", "kg",  10000,
    "AUS-1901-2025", 1755L,        "All Animals", applied,  2011L, "FAO TIER 1", "kg",  20000,
    "ESP-1800-2025", 1755L,        "All Animals", applied,  2011L, "FAO TIER 1", "kg",  80000
  )
  pin_res <- whep::whep_carry_access(
    pin_multi,
    tibble::tibble(data_access = "restricted")
  )
  sup <- tibble::tribble(
    ~year, ~polity_code,
    2010L, "AUS-1901-2025",
    2011L, "AUS-1901-2025"
  )

  res <- whep:::.n_drop_uncelled_manure(pin_res, sup, action = "drop")
  testthat::expect_identical(whep::whep_data_access(res$manure), "restricted")
  testthat::expect_identical(whep::whep_data_access(res$removed), "restricted")
  testthat::expect_identical(res$removed$year, c(2010L, 2010L, 2011L))
  # Sorted descending by tonnage within each year
  testthat::expect_identical(
    res$removed$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025", "ESP-1800-2025")
  )
  testthat::expect_equal(res$removed$global_applied_n_t, c(100, 100, 100))
  testthat::expect_equal(res$removed$share_of_global, c(0.3, 0.1, 0.8))
  testthat::expect_true(all(res$removed$method_unsupported_manure == "drop"))

  # Per-year mass conservation: kept + removed == original
  kept_sum <- sum(res$manure$Value) / 1000
  rem_sum <- sum(res$removed$manure_applied_n_t)
  testthat::expect_equal(kept_sum + rem_sum, sum(pin_multi$Value) / 1000)

  # Invalid action aborts
  testthat::expect_error(
    whep:::.n_drop_uncelled_manure(pin_multi, sup, action = "ignore"),
    class = "rlang_error"
  )

  # UNFCCC-only applied rows yield 0 removed rows and unchanged manure
  unfccc_app <- dplyr::mutate(pin_res[1L, ], Source = "UNFCCC")
  res_none <- whep:::.n_drop_uncelled_manure(unfccc_app, sup, action = "abort")
  testthat::expect_identical(nrow(res_none$removed), 0L)
  testthat::expect_identical(nrow(res_none$manure), 1L)
  testthat::expect_identical(
    whep::whep_data_access(res_none$removed),
    "restricted"
  )
})

testthat::test_that(".nmf aggregation and key-match helpers handle empty, unique, and duplicate keys", {
  # 0-row inputs
  s2_empty <- whep:::.nmf_sum_by_2(
    integer(),
    character(),
    matrix(numeric(), nrow = 0L, ncol = 2L)
  )
  testthat::expect_identical(length(s2_empty$k1), 0L)
  testthat::expect_identical(dim(s2_empty$sums), c(0L, 2L))
  testthat::expect_identical(
    whep:::.nmf_match_2(integer(), character(), 2010L, "A"),
    integer()
  )
  testthat::expect_identical(
    whep:::.nmf_match_2(2010L, "A", integer(), character()),
    NA_integer_
  )
  s3_empty <- whep:::.nmf_sum_by_3(
    integer(),
    character(),
    character(),
    numeric()
  )
  testthat::expect_identical(length(s3_empty$sum), 0L)

  # Unique fast path vs duplicate aggregation path
  s2_dup <- whep:::.nmf_sum_by_2(
    c(2010L, 2010L, 2011L),
    c("A", "A", "B"),
    cbind(c(1, 2, 5), c(10, 20, 50))
  )
  testthat::expect_equal(s2_dup$sums, cbind(c(3, 5), c(30, 50)))

  s3_dup <- whep:::.nmf_sum_by_3(
    c(2010L, 2010L, 2010L),
    c("A", "A", "A"),
    c("cattle", "cattle", "sheep"),
    c(2, 3, 4)
  )
  testthat::expect_equal(s3_dup$sum, c(5, 4))
})

testthat::test_that(".n_inputs_manure_faostat preserves restricted provenance when only pasture surface is restricted", {
  d <- .nmf_grid_data()
  d$livestock_spatial$gridded_pasture <- whep::whep_carry_access(
    d$livestock_spatial$gridded_pasture,
    tibble::tibble(data_access = "restricted")
  )
  out <- .nmf_quiet(whep:::.n_inputs_manure_faostat(d))
  testthat::expect_s3_class(out, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out), "restricted")

  # Legacy .geo_key == "area_code" path must preserve restricted provenance too
  d_leg <- d
  d_leg$.geo_key <- "area_code"
  out_leg <- .nmf_quiet(whep:::.n_inputs_manure_faostat(d_leg))
  testthat::expect_s3_class(out_leg, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_leg), "restricted")
  testthat::expect_false(anyNA(out_leg$area_code))
})

testthat::test_that(".ni_check_pasture_leaves rejects missing leaves for All Animals and tolerates NA item_code", {
  # All Animals alone with zero leaves must abort, not silently drop 10 t N
  only_tot <- tibble::tribble(
    ~year, ~polity_code,    ~item_code, ~item,         ~n_t,
    2010L, "AUS-1901-2025", 1755L,      "All Animals", 10
  )
  testthat::expect_error(
    whep:::.ni_check_pasture_leaves(only_tot),
    class = "whep_manure_faostat_leaves"
  )

  # Positive All Animals without leaves alongside another polity with valid leaves
  mixed_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_code, ~item,           ~n_t,
    2010L, "AUS-1901-2025", 960L,       "Cattle, dairy", 4,
    2010L, "AUS-1901-2025", 1755L,      "All Animals",   4,
    2010L, "ESP-1800-2025", 1755L,      "All Animals",   10
  )
  testthat::expect_error(
    whep:::.ni_check_pasture_leaves(mixed_pol),
    class = "whep_manure_faostat_leaves"
  )

  # Zero All Animals with zero leaves is consistent and returns 0 rows
  zero_tot <- tibble::tribble(
    ~year, ~polity_code,    ~item_code, ~item,         ~n_t,
    2010L, "AUS-1901-2025", 1755L,      "All Animals", 0
  )
  testthat::expect_identical(
    nrow(whep:::.ni_check_pasture_leaves(zero_tot)),
    0L
  )

  # NA item_code does not crash with missing value where TRUE/FALSE needed
  na_ic <- tibble::tribble(
    ~year, ~polity_code,    ~item_code,  ~item,     ~n_t,
    2010L, "AUS-1901-2025", NA_integer_, "Mystery", 4
  )
  out_na <- whep:::.ni_check_pasture_leaves(na_ic)
  testthat::expect_identical(nrow(out_na), 1L)
  testthat::expect_equal(out_na$n_t, 4)
})

testthat::test_that("conflicting species_proxy or mapping entries abort instead of doubling pasture N", {
  conflict_proxy <- tibble::tribble(
    ~species_group, ~spatial_proxy,
    "cattle_dairy", "pasture",
    "cattle_dairy", "cropland"
  )
  testthat::expect_error(
    whep:::.ni_livestock_mapping(list(
      livestock_spatial = list(species_proxy = conflict_proxy)
    )),
    class = "whep_manure_faostat_proxy"
  )

  sp <- tibble::tribble(
    ~year, ~polity_code,    ~item_code, ~item,           ~n_t,
    2010L, "AUS-1901-2025", 960L,       "Cattle, dairy", 3
  )
  bad_mapping <- tibble::tribble(
    ~item_code, ~species_group, ~spatial_proxy,
    960L,       "cattle_dairy", "pasture",
    960L,       "cattle_dairy", "cropland"
  )
  testthat::expect_error(
    whep:::.ni_pasture_species_groups(sp, bad_mapping),
    class = "whep_manure_faostat_proxy"
  )

  # Identical duplicate rows in mapping deduplicate cleanly without doubling N
  dup_same_mapping <- tibble::tribble(
    ~item_code, ~species_group, ~spatial_proxy,
    960L,       "cattle_dairy", "pasture",
    960L,       "cattle_dairy", "pasture"
  )
  out_same <- whep:::.ni_pasture_species_groups(sp, dup_same_mapping)
  testthat::expect_equal(out_same$pasture_n_t, 3)
})

testthat::test_that(".ni_warn_pasture_unplaced names affected polities on partial mass loss", {
  species <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~pasture_n_t,
    2010L, "AUS-1901-2025", "cattle",       100
  )
  gridded <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~species_group, ~pasture_n_t,
    0.25, 50.25, "AUS-1901-2025", 2010L, "cattle",       60
  )
  w <- testthat::expect_warning(
    whep:::.ni_warn_pasture_unplaced(species, gridded),
    class = "whep_manure_faostat_unplaced"
  )
  msg <- cli::ansi_strip(paste(
    rlang::cnd_message(w, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg, "40 t of 100 t", fixed = TRUE)
  testthat::expect_match(msg, "AUS-1901-2025", fixed = TRUE)

  # Combined partial shortfall + completely unplaced polity names both
  sp_both <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~pasture_n_t,
    2010L, "AUS-1901-2025", "cattle",       100,
    2010L, "ESP-1800-2025", "sheep",        20
  )
  w_both <- testthat::expect_warning(
    whep:::.ni_warn_pasture_unplaced(sp_both, gridded),
    class = "whep_manure_faostat_unplaced"
  )
  msg_both <- cli::ansi_strip(paste(
    rlang::cnd_message(w_both, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg_both, "60 t of 120 t", fixed = TRUE)
  testthat::expect_match(msg_both, "AUS-1901-2025", fixed = TRUE)
  testthat::expect_match(msg_both, "ESP-1800-2025", fixed = TRUE)

  # Multi-cell exact reconciliation stays quiet
  gr_ok <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~species_group, ~pasture_n_t,
    0.25, 50.25, "AUS-1901-2025", 2010L, "cattle",       60,
    0.75, 50.25, "AUS-1901-2025", 2010L, "cattle",       40
  )
  testthat::expect_no_warning(whep:::.ni_warn_pasture_unplaced(species, gr_ok))
})

testthat::test_that(".ni_faostat_raw_polity_map and legacy .geo_key handle manure without Area Code", {
  manure_pol <- .nmf_manure_pin() |>
    dplyr::filter(.data[["Area Code"]] == 10L) |>
    dplyr::mutate(polity_code = "AUS-1901-2025") |>
    dplyr::select(-"Area Code")

  mp_pol <- whep:::.ni_faostat_raw_polity_map(manure_pol)
  testthat::expect_identical(nrow(mp_pol), 1L)
  testthat::expect_identical(mp_pol$polity_code, "AUS-1901-2025")
  testthat::expect_identical(mp_pol$area_code, 10L)

  manure_lc <- .nmf_manure_pin() |>
    dplyr::filter(.data[["Area Code"]] == 10L) |>
    dplyr::rename(area_code = "Area Code", year = "Year")
  mp_lc <- whep:::.ni_faostat_raw_polity_map(manure_lc)
  testthat::expect_identical(mp_lc$area_code, 10L)

  # End-to-end .n_inputs_manure_faostat with .geo_key = "area_code" and polity_code manure
  d_pol <- .nmf_polity_data()
  d_pol$manure <- manure_pol
  d_pol$.geo_key <- "area_code"
  out_pol <- .nmf_quiet(whep:::.n_inputs_manure_faostat(d_pol))
  testthat::expect_true("area_code" %in% names(out_pol))
  testthat::expect_false(anyNA(out_pol$area_code))
  testthat::expect_true(all(out_pol$area_code == 10L))

  # Unmappable polity_code under .geo_key = "area_code" aborts loudly rather than yielding NA
  d_unmap <- list(
    livestock_intake = .nmf_intake(NA_character_) |>
      dplyr::mutate(territory = "ZZZ-2000-2025"),
    gridded = .nmf_gridded(NA_character_) |>
      purrr::modify_at(
        "crops",
        \(df) dplyr::mutate(df, territory = "ZZZ-2000-2025")
      ),
    methods = list(allocation = list(cap_method = "potential_uptake")),
    primary_prod = .nmf_primary_prod() |>
      dplyr::mutate(polity_code = "ZZZ-2000-2025") |>
      dplyr::select(-"area_code"),
    manure = manure_pol |> dplyr::mutate(polity_code = "ZZZ-2000-2025"),
    manure_method = "faostat",
    .geo_key = "area_code"
  )
  testthat::expect_error(
    .nmf_quiet(whep:::.n_inputs_manure_faostat(d_unmap)),
    class = "whep_manure_faostat_geo_map"
  )
})
