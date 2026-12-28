# National intake: one cattle + one pig herd in ESP, sub_territory = NA.
.toy_intake_nat <- function() {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_quality,
    ~intake_dm_t,
    2020L,
    "ESP",
    NA,
    "Cattle_milk",
    2513L,
    "high_quality",
    200,
    2020L,
    "ESP",
    NA,
    "Cattle_milk",
    NA,
    "grass",
    600,
    2020L,
    "ESP",
    NA,
    "Pigs",
    2513L,
    "high_quality",
    100
  )
}

.toy_gridded_nat <- function(cap = 200) {
  list(
    crops = tibble::tribble(
      ~year,
      ~territory,
      ~sub_territory,
      ~crop,
      ~manure_n_receptivity,
      ~crop_n_cap,
      2020L,
      "ESP",
      NA,
      "barley",
      6,
      cap,
      2020L,
      "ESP",
      NA,
      "wheat",
      4,
      cap
    ),
    grass = tibble::tribble(
      ~year,
      ~territory,
      ~sub_territory,
      ~grass_n_cap,
      2020L,
      "ESP",
      NA,
      50
    )
  )
}

# Excreted N must equal field-applied N plus management losses (N2O-N, N2-N,
# volatilized, leached); indirect N2O is a sub-flux and is not added again.
.balance_n <- function(res) {
  applied <- sum(res$applied$applied_n)
  lost <- with(
    res$losses,
    sum(n_volatilized + n_leached + n2o_direct_n + n2_n)
  )
  excreted <- sum(res$excretion$n_excretion)
  c(out = applied + lost, excreted = excreted)
}

test_that("national run chains the pipeline and conserves the N balance", {
  res <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  expect_named(res, c("applied", "losses", "excretion"))
  bal <- .balance_n(res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
})

test_that("a run without bedding raises no warning (whep#1313)", {
  expect_no_warning(
    res <- whep::build_livestock_nutrient_flows(
      .toy_intake_nat(),
      resolution = "national",
      gridded = .toy_gridded_nat()
    )
  )
  expect_true(all(is.na(res$applied$method_bedding_mms)))
})

test_that("applied output carries provenance for every stage", {
  res <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  prov <- c(
    "resolution",
    "method_n_excretion",
    "method_vs",
    "method_digestibility",
    "method_c_excretion",
    "method_forage_n",
    "method_mms",
    "method_losses",
    "method_allocation",
    "method_cap",
    "disposal_method"
  )
  expect_true(all(prov %in% names(res$applied)))
  expect_true(all(res$applied$resolution == "national"))
  expect_true(all(res$applied$method_n_excretion == "intake_minus_retention"))
})

test_that("method options are forwarded to the right stage", {
  res <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    methods = list(
      allocation = list(cap_method = "fixed_ceiling", method = "crop_n_demand")
    ),
    gridded = list(
      crops = dplyr::mutate(
        .toy_gridded_nat()$crops,
        crop_area_ha = c(1000, 800),
        crop_n_demand = c(3, 7)
      ),
      grass = dplyr::mutate(
        .toy_gridded_nat()$grass,
        grass_area_ha = 5000
      )
    )
  )
  expect_true(all(res$applied$method_cap == "fixed_ceiling"))
  expect_true(all(res$applied$method_allocation == "crop_n_demand"))
  # balance still holds under the alternative methods.
  bal <- .balance_n(res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
})

test_that("subnational run transports surplus between cells and conserves N", {
  # Two ESP cells: the manure-heavy "1.5_40" has a tight cap (forces surplus),
  # the neighbour "1_40" has a loose cap (offers room).
  intake <- dplyr::bind_rows(
    dplyr::mutate(.toy_intake_nat(), sub_territory = "1.5_40"),
    dplyr::mutate(
      dplyr::filter(.toy_intake_nat(), livestock_category == "Pigs"),
      sub_territory = "1_40"
    )
  )
  gridded <- list(
    crops = tibble::tribble(
      ~year,
      ~territory,
      ~sub_territory,
      ~crop,
      ~manure_n_receptivity,
      ~crop_n_cap,
      2020L,
      "ESP",
      "1.5_40",
      "barley",
      6,
      0.5,
      2020L,
      "ESP",
      "1_40",
      "barley",
      6,
      500
    ),
    grass = tibble::tribble(
      ~year,
      ~territory,
      ~sub_territory,
      ~grass_n_cap,
      2020L,
      "ESP",
      "1.5_40",
      0.5,
      2020L,
      "ESP",
      "1_40",
      1
    )
  )
  res <- whep::build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    gridded = gridded
  )
  bal <- .balance_n(res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
  # Some collected manure originating in "1.5_40" is transported to "1_40".
  expect_true("transported" %in% res$applied$source_stream)
  expect_true(all(res$applied$method_transport == "room_weighted"))
  # No row escapes the documented land_use domain: transported manure lands as
  # "Cropland", never the internal "transported" label (issue #202).
  land_use_domain <- c("Cropland", "Grassland", "Disposal", "Unallocated")
  expect_true(all(res$applied$land_use %in% land_use_domain))
  # Provenance is scalar-correct on every row, including transported/disposed
  # rows: the caller's disposal choice, not the internal retain_unallocated pass.
  expect_true(all(res$applied$disposal_method == "over_apply_local"))
  expect_false(anyNA(res$applied$method_cap))
  expect_false(anyNA(res$applied$method_allocation))
})

test_that("applied output carries manure_type at national resolution", {
  res <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  expect_true(rlang::has_name(res$applied, "manure_type"))
  expect_true(all(c("Solid", "Liquid", "Excreta") %in% res$applied$manure_type))
  by_type <- dplyr::summarise(
    res$applied,
    applied_n = sum(.data$applied_n),
    .by = "manure_type"
  )
  expect_equal(sum(by_type$applied_n), sum(res$applied$applied_n))
})

test_that("subnational transport reattaches a sensible manure_type split, not a single collapsed value", {
  # Same mixed-species scenario as the transport test above: cattle + pigs
  # naturally split across Solid/Liquid/Excreta manure_type through the real
  # split_manure_management()/apply_management_losses() pipeline, so the
  # surplus that gets transported off "1.5_40" is itself a manure_type mix.
  intake <- dplyr::bind_rows(
    dplyr::mutate(.toy_intake_nat(), sub_territory = "1.5_40"),
    dplyr::mutate(
      dplyr::filter(.toy_intake_nat(), livestock_category == "Pigs"),
      sub_territory = "1_40"
    )
  )
  gridded <- list(
    crops = tibble::tribble(
      ~year,
      ~territory,
      ~sub_territory,
      ~crop,
      ~manure_n_receptivity,
      ~crop_n_cap,
      2020L,
      "ESP",
      "1.5_40",
      "barley",
      6,
      0.5,
      2020L,
      "ESP",
      "1_40",
      "barley",
      6,
      500
    ),
    grass = tibble::tribble(
      ~year,
      ~territory,
      ~sub_territory,
      ~grass_n_cap,
      2020L,
      "ESP",
      "1.5_40",
      0.5,
      2020L,
      "ESP",
      "1_40",
      1
    )
  )
  res <- whep::build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    gridded = gridded
  )
  transported <- res$applied[res$applied$source_stream == "transported", ]
  expect_true(nrow(transported) > 0)
  expect_true(rlang::has_name(transported, "manure_type"))
  # Not lost (every transported row has a real label)...
  expect_false(anyNA(transported$manure_type))
  # ...and not collapsed to one value: the transported total is split across
  # more than one manure_type, mirroring the mixed surplus it came from.
  expect_true(length(unique(transported$manure_type)) > 1)
  # Overall mass balance still holds with the manure_type split reattached.
  bal <- .balance_n(res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
})

test_that("transport room includes grass-only as well as crop-only cells", {
  local <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    source_stream = character(),
    land_use = character(),
    applied_n = double()
  )
  gridded <- list(
    crops = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = "1_40",
      crop = "barley",
      manure_n_receptivity = 1,
      crop_n_cap = 100
    ),
    grass = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = "1.5_40",
      grass_n_cap = 50
    )
  )

  out <- whep:::.cell_room(local, gridded, list())

  expect_setequal(out$sub_territory, c("1_40", "1.5_40"))
  expect_equal(out$room_n[out$sub_territory == "1_40"], 120)
  expect_equal(out$room_n[out$sub_territory == "1.5_40"], 60)
})

test_that("bedding reaches the field and widens the N balance (whep#1005)", {
  bedding <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    bedding_dm_t = 150,
    bedding_c_t = 68.7,
    bedding_n_t = 0.888
  )
  bare <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    gridded = .toy_gridded_nat()
  )
  bedded <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    gridded = .toy_gridded_nat(),
    bedding = bedding
  )

  # Bedding N is added outside (1 - FracLossMS), so it lands whole on the
  # field: the balance is now excreted + bedded = applied + losses.
  bal <- .balance_n(bedded)
  expect_equal(
    bal[["out"]],
    bal[["excreted"]] + sum(bedding$bedding_n_t),
    tolerance = 1e-6
  )
  expect_gt(sum(bedded$applied$applied_c), sum(bare$applied$applied_c))
  expect_true(all(bedded$applied$method_bedding_mms == "ipcc_2019"))
  expect_true(all(is.na(bare$applied$method_bedding_mms)))
})

test_that("build_livestock_nutrient_flows guards bad resolution and methods stage", {
  expect_error(
    whep::build_livestock_nutrient_flows(
      .toy_intake_nat(),
      resolution = "regional",
      gridded = .toy_gridded_nat()
    ),
    "resolution"
  )
  expect_error(
    whep::build_livestock_nutrient_flows(
      .toy_intake_nat(),
      methods = list(excrete = list(method = "x")),
      gridded = .toy_gridded_nat()
    ),
    "excrete"
  )
})

# ---- Transported manure's cropland/grassland split (whep#341) ----

# All herds sit on "1.5_40", which can hold almost nothing, so the collected
# surplus is trucked to its neighbour "1_40". That sink has little cropland
# room (1 t N cap, 1.2 t after the 1.2 tolerance) and a lot of grassland room
# (1000 t cap), so where the transported N lands depends on the split rule.
.toy_intake_sink_grass <- function() {
  dplyr::mutate(.toy_intake_nat(), sub_territory = "1.5_40")
}

.toy_gridded_sink_grass <- function() {
  list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop    , ~manure_n_receptivity , ~crop_n_cap ,
      2020L , "ESP"      , "1.5_40"       , "barley" ,                     6 ,        0.01 ,
      2020L , "ESP"      , "1_40"         , "barley" ,                     6 ,           1
    ),
    grass = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~grass_n_cap ,
      2020L , "ESP"      , "1.5_40"       ,         0.01 ,
      2020L , "ESP"      , "1_40"         ,         1000
    )
  )
}

.transported_by_land_use <- function(land_split = NULL) {
  methods <- if (is.null(land_split)) {
    list()
  } else {
    list(transport = list(land_split = land_split))
  }
  res <- whep::build_livestock_nutrient_flows(
    .toy_intake_sink_grass(),
    resolution = "subnational",
    methods = methods,
    gridded = .toy_gridded_sink_grass()
  )
  tr <- res$applied |>
    dplyr::filter(.data$source_stream == "transported") |>
    dplyr::summarise(
      applied_n = sum(.data$applied_n),
      applied_c = sum(.data$applied_c),
      .by = "land_use"
    )
  list(res = res, tr = tr)
}

.land_n <- function(tr, land_use) {
  sum(tr$applied_n[tr$land_use == land_use])
}

test_that("transported manure fills cropland room, then grassland (whep#341)", {
  out <- .transported_by_land_use()
  total <- sum(out$tr$applied_n)
  # The fixture really does send more than the sink's cropland can hold.
  expect_gt(total, 1.2)
  # Cropland takes exactly its remaining room, the rest lands on grassland.
  expect_equal(.land_n(out$tr, "Cropland"), 1.2, tolerance = 1e-9)
  expect_equal(.land_n(out$tr, "Grassland"), total - 1.2, tolerance = 1e-9)
  expect_true(all(
    out$res$applied$method_transport_land_use == "cropland_first"
  ))
  bal <- .balance_n(out$res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
})

test_that("transport land split methods conserve the transported mass", {
  splits <- c("cropland_first", "room_share", "cropland_only")
  outs <- purrr::map(splits, .transported_by_land_use)
  totals_n <- purrr::map_dbl(outs, ~ sum(.x$tr$applied_n))
  totals_c <- purrr::map_dbl(outs, ~ sum(.x$tr$applied_c))
  expect_equal(totals_n, rep(totals_n[1], 3), tolerance = 1e-12)
  expect_equal(totals_c, rep(totals_c[1], 3), tolerance = 1e-12)
  purrr::walk2(outs, splits, function(o, s) {
    expect_true(all(o$res$applied$method_transport_land_use == s))
    bal <- .balance_n(o$res)
    expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
  })
})

test_that("room_share splits transported manure by the sink's room shares", {
  out <- .transported_by_land_use("room_share")
  total <- sum(out$tr$applied_n)
  crop_share <- 1.2 / (1.2 + 1200)
  expect_equal(
    .land_n(out$tr, "Cropland"),
    total * crop_share,
    tolerance = 1e-9
  )
  expect_equal(
    .land_n(out$tr, "Grassland"),
    total * (1 - crop_share),
    tolerance = 1e-9
  )
})

test_that("cropland_only keeps the pre-#341 all-cropland landing", {
  out <- .transported_by_land_use("cropland_only")
  expect_equal(unique(out$tr$land_use), "Cropland")
})

test_that("an unknown transport land split aborts", {
  expect_error(.transported_by_land_use("grass_first"), "land_split")
})

test_that("without a grassland layer the default equals the old landing", {
  # No in-package caller passes gridded$grass, so this is the case every real
  # pipeline run is in: no grassland room, nothing for the split to move.
  crops_only <- list(crops = .toy_gridded_sink_grass()$crops)
  run <- function(land_split) {
    whep::build_livestock_nutrient_flows(
      .toy_intake_sink_grass(),
      resolution = "subnational",
      methods = list(transport = list(land_split = land_split)),
      gridded = crops_only
    )$applied |>
      dplyr::select(-"method_transport_land_use")
  }
  new <- run("cropland_first")
  expect_true("transported" %in% new$source_stream)
  expect_equal(new, run("cropland_only"))
})

test_that("non-subnational runs record no transport land split", {
  res <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    gridded = .toy_gridded_nat()
  )
  expect_true(all(is.na(res$applied$method_transport_land_use)))
})

test_that("cell room is netted per land use against local placement", {
  local <- tibble::tribble(
    ~year , ~territory , ~sub_territory , ~source_stream , ~land_use   , ~applied_n ,
    2020L , "ESP"      , "1_40"         , "collected"    , "Cropland"  ,         30 ,
    2020L , "ESP"      , "1_40"         , "collected"    , "Grassland" ,         10 ,
    2020L , "ESP"      , "1_40"         , "grazing"      , "Grassland" ,        500
  )
  gridded <- list(
    crops = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = "1_40",
      crop = "barley",
      manure_n_receptivity = 1,
      crop_n_cap = 100
    ),
    grass = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = "1_40",
      grass_n_cap = 50
    )
  )

  out <- whep:::.cell_room(local, gridded, list())

  expect_equal(out$crop_room_n, 120 - 30)
  expect_equal(out$grass_room_n, 60 - 10)
  expect_equal(out$room_n, out$crop_room_n + out$grass_room_n)
})

# ---- polity_room post-transport residual spillover ----

.toy_trace_cell_setup <- function(far_crop_ha = 1000) {
  # Animals stand on cell "0.25_0.25" which has a trace 1e-12 ha of cropland;
  # cell "10.25_0.25" is far outside the default 100 km transport radius.
  intake <- dplyr::mutate(.toy_intake_nat(), sub_territory = "0.25_0.25")
  gridded <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop    , ~crop_area_ha , ~manure_n_receptivity ,
      2020L , "ESP"      , "0.25_0.25"    , "barley" , 1e-12         , 1e-12                 ,
      2020L , "ESP"      , "10.25_0.25"   , "barley" , far_crop_ha   , far_crop_ha
    )
  )
  list(intake = intake, gridded = gridded)
}

test_that("polity_room spills trace-cell surplus into polity cropland room", {
  setup <- .toy_trace_cell_setup(far_crop_ha = 1000)
  opts <- list(
    allocation = list(
      cap_method = "fixed_ceiling",
      fixed_ceiling_kg_ha = 170,
      disposal_method = "polity_room"
    )
  )
  local_opts <- list(
    allocation = list(
      cap_method = "fixed_ceiling",
      fixed_ceiling_kg_ha = 170,
      disposal_method = "over_apply_local"
    )
  )

  res_room <- whep::build_livestock_nutrient_flows(
    setup$intake,
    resolution = "subnational",
    methods = opts,
    gridded = setup$gridded
  )
  res_local <- whep::build_livestock_nutrient_flows(
    setup$intake,
    resolution = "subnational",
    methods = local_opts,
    gridded = setup$gridded
  )

  # Exact mass conservation across N, C, VS and manure_type.
  bal <- .balance_n(res_room)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
  expect_equal(
    sum(res_room$applied$applied_n),
    sum(res_local$applied$applied_n),
    tolerance = 1e-9
  )
  expect_equal(
    sum(res_room$applied$applied_c),
    sum(res_local$applied$applied_c),
    tolerance = 1e-9
  )
  expect_equal(
    sum(res_room$applied$applied_vs),
    sum(res_local$applied$applied_vs),
    tolerance = 1e-9
  )
  by_type_room <- dplyr::summarise(
    res_room$applied,
    n = sum(.data$applied_n),
    .by = "manure_type"
  ) |>
    dplyr::arrange(.data$manure_type)
  by_type_local <- dplyr::summarise(
    res_local$applied,
    n = sum(.data$applied_n),
    .by = "manure_type"
  ) |>
    dplyr::arrange(.data$manure_type)
  expect_equal(by_type_room, by_type_local, tolerance = 1e-9)

  # Under over_apply_local, the trace cell gets a massive per-ha blow-up;
  # under polity_room, every cell stays <= 170 kg N/ha and over_cap is FALSE.
  crop_room <- dplyr::filter(res_room$applied, .data$land_use == "Cropland")
  crop_local <- dplyr::filter(res_local$applied, .data$land_use == "Cropland")
  trace_n_local <- sum(crop_local$applied_n[
    crop_local$sub_territory == "0.25_0.25"
  ])
  trace_n_room <- sum(crop_room$applied_n[
    crop_room$sub_territory == "0.25_0.25"
  ])
  expect_gt(trace_n_local / 1e-12, 1e10)
  expect_lte(trace_n_room / 1e-12, 0.17 + 1e-9)
  expect_false(any(crop_room$over_cap))
  expect_true(all(res_room$applied$disposal_method == "polity_room"))
})

test_that("polity_room spreads polity-wide overflow proportionally by area", {
  # Total cropland = 10 ha -> 1.7 t N polity ceiling; collected N exceeds it.
  setup <- .toy_trace_cell_setup(far_crop_ha = 10)
  res <- whep::build_livestock_nutrient_flows(
    setup$intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        fixed_ceiling_kg_ha = 170,
        disposal_method = "polity_room"
      )
    ),
    gridded = setup$gridded
  )

  bal <- .balance_n(res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
  crop_rows <- dplyr::filter(res$applied, .data$land_use == "Cropland")
  expect_true(any(crop_rows$over_cap))
  by_cell <- dplyr::summarise(
    crop_rows,
    n = sum(.data$applied_n),
    .by = "sub_territory"
  )
  # Both cells end up at the exact same polity-average N/ha intensity.
  ha <- c("0.25_0.25" = 1e-12, "10.25_0.25" = 10)
  dens <- by_cell$n / unname(ha[by_cell$sub_territory])
  expect_equal(dens[1], dens[2], tolerance = 1e-6)
})

test_that("polity_room preserves mass when polity has no cropland cells", {
  intake <- dplyr::mutate(.toy_intake_nat(), sub_territory = "0.25_0.25")
  # Empty crop layer for ESP (another polity has cropland so layer is non-empty)
  gridded <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop    , ~crop_area_ha , ~manure_n_receptivity ,
      2020L , "FRA"      , "2.25_45.25"   , "barley" , 100           , 100
    )
  )
  res <- testthat::with_mocked_bindings(
    whep::build_livestock_nutrient_flows(
      intake,
      resolution = "subnational",
      methods = list(
        allocation = list(
          cap_method = "fixed_ceiling",
          fixed_ceiling_kg_ha = 170,
          disposal_method = "polity_room"
        )
      ),
      gridded = gridded
    ),
    check_inputs_supplied = function(data, ...) invisible(data),
    .package = "whep"
  )
  bal <- .balance_n(res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
})

test_that("polity_room conserves mass under potential_uptake with zero crop_area_ha", {
  intake <- dplyr::mutate(.toy_intake_nat(), sub_territory = "0.25_0.25")
  gridded <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop    , ~crop_area_ha , ~manure_n_receptivity , ~crop_n_cap ,
      2020L , "ESP"      , "0.25_0.25"    , "barley" , 0             , 1                     , 0.01        ,
      2020L , "ESP"      , "10.25_0.25"   , "barley" , 0             , 1                     , 0.5
    )
  )
  res <- whep::build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "potential_uptake",
        disposal_method = "polity_room"
      )
    ),
    gridded = gridded
  )
  bal <- .balance_n(res)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
})

# ---- split_fates local-only multi-fate residual (whep#391) ----

test_that("subnational split_fates keeps transport 1-ring local and splits residual locally", {
  # Source cell "0.25_0.25" has tiny local cap (0.5 t), 1-ring neighbour
  # "0.75_0.25" has modest room (1 t), and far cell "10.25_0.25" has huge room
  # (500 t) outside the 1-ring local transport kernel.
  intake <- dplyr::mutate(.toy_intake_nat(), sub_territory = "0.25_0.25")
  gridded <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop    , ~manure_n_receptivity , ~crop_n_cap ,
      2020L , "ESP"      , "0.25_0.25"    , "barley" ,                     6 ,         0.5 ,
      2020L , "ESP"      , "0.75_0.25"    , "barley" ,                     6 ,           1 ,
      2020L , "ESP"      , "10.25_0.25"   , "barley" ,                     6 ,         500
    ),
    grass = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~grass_n_cap ,
      2020L , "ESP"      , "0.25_0.25"    ,          0.5 ,
      2020L , "ESP"      , "0.75_0.25"    ,          0.5 ,
      2020L , "ESP"      , "10.25_0.25"   ,          500
    )
  )
  shares <- c(
    cropland = 0.25,
    grassland = 0.25,
    forest_natural = 0.30,
    disposal = 0.20
  )

  res_split <- whep::build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        disposal_method = "split_fates",
        residual_fate_shares = shares
      )
    ),
    gridded = gridded
  )
  res_local <- whep::build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    methods = list(allocation = list(disposal_method = "over_apply_local")),
    gridded = gridded
  )

  # Total N, C, VS, and per-manure_type totals match over_apply_local to <1e-12.
  bal <- .balance_n(res_split)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-6)
  expect_equal(
    sum(res_split$applied$applied_n),
    sum(res_local$applied$applied_n),
    tolerance = 1e-12
  )
  expect_equal(
    sum(res_split$applied$applied_c),
    sum(res_local$applied$applied_c),
    tolerance = 1e-12
  )
  expect_equal(
    sum(res_split$applied$applied_vs),
    sum(res_local$applied$applied_vs),
    tolerance = 1e-12
  )
  by_mt_split <- dplyr::summarise(
    res_split$applied,
    n = sum(.data$applied_n),
    .by = "manure_type"
  ) |>
    dplyr::arrange(.data$manure_type)
  by_mt_local <- dplyr::summarise(
    res_local$applied,
    n = sum(.data$applied_n),
    .by = "manure_type"
  ) |>
    dplyr::arrange(.data$manure_type)
  expect_equal(by_mt_split, by_mt_local, tolerance = 1e-12)

  # 1-ring neighbour "0.75_0.25" receives transported manure (within cap),
  # far cell "10.25_0.25" receives zero manure (no long-distance transport).
  expect_gt(
    sum(res_split$applied$applied_n[
      res_split$applied$sub_territory == "0.75_0.25"
    ]),
    0
  )
  expect_equal(
    sum(res_split$applied$applied_n[
      res_split$applied$sub_territory == "10.25_0.25"
    ]),
    0
  )

  # Every over_cap residual row stays strictly on source cell "0.25_0.25" and
  # carries the exact caller-supplied fate shares, provenance, and manure_type.
  over <- dplyr::filter(res_split$applied, .data$over_cap)
  expect_true(nrow(over) > 0L)
  expect_true(all(over$sub_territory == "0.25_0.25"))
  expect_true(all(over$disposal_method == "split_fates"))
  expect_setequal(
    unique(over$land_use),
    c("Cropland", "Grassland", "Forest_Natural", "Disposal")
  )
  total_res <- sum(over$applied_n)
  over_by_lu <- dplyr::summarise(
    over,
    n = sum(.data$applied_n),
    .by = "land_use"
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Cropland"],
    total_res * 0.25,
    tolerance = 1e-12
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Grassland"],
    total_res * 0.25,
    tolerance = 1e-12
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Forest_Natural"],
    total_res * 0.30,
    tolerance = 1e-12
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Disposal"],
    total_res * 0.20,
    tolerance = 1e-12
  )

  # summarize_manure_fates() accepts the build_livestock_nutrient_flows() list.
  ledger <- whep::summarize_manure_fates(res_split)
  expect_equal(
    ledger$ag_n + ledger$non_ag_n,
    sum(res_local$applied$applied_n),
    tolerance = 1e-12
  )
  expect_equal(ledger$forest_natural_n, total_res * 0.30, tolerance = 1e-12)
  expect_equal(ledger$disposal_n, total_res * 0.20, tolerance = 1e-12)
  expect_equal(ledger$reconciliation_diff_n, 0, tolerance = 1e-12)
})

test_that("subnational split_fates with cropland = 1 matches over_apply_local", {
  setup <- .toy_trace_cell_setup(far_crop_ha = 1000)
  ref <- whep::build_livestock_nutrient_flows(
    setup$intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "over_apply_local"
      )
    ),
    gridded = setup$gridded
  )
  split <- whep::build_livestock_nutrient_flows(
    setup$intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 1)
      )
    ),
    gridded = setup$gridded
  )
  expect_identical(
    dplyr::select(ref$applied, -"disposal_method"),
    dplyr::select(split$applied, -"disposal_method")
  )
})

test_that("build_livestock_nutrient_flows rejects split_fates without shares", {
  expect_error(
    whep::build_livestock_nutrient_flows(
      .toy_intake_nat(),
      resolution = "national",
      methods = list(allocation = list(disposal_method = "split_fates")),
      gridded = .toy_gridded_nat()
    ),
    class = "whep_manure_fate_shares_missing"
  )
})

test_that("build_livestock_nutrient_flows preserves restricted provenance across resolutions", {
  intake_r <- .toy_intake_nat() |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")

  nat <- whep::build_livestock_nutrient_flows(
    intake_r,
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  expect_identical(whep::whep_data_access(nat$applied), "restricted")
  expect_identical(whep::whep_data_access(nat$losses), "restricted")
  expect_identical(whep::whep_data_access(nat$excretion), "restricted")
  expect_null(attr(nat$applied, ".internal.selfref"))
  expect_null(attr(nat$losses, ".internal.selfref"))

  setup <- .toy_trace_cell_setup(far_crop_ha = 1000)
  sub_r <- setup$intake |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
  sub_sf <- whep::build_livestock_nutrient_flows(
    sub_r,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "split_fates",
        residual_fate_shares = c(
          cropland = 0.5,
          grassland = 0.25,
          forest_natural = 0.15,
          disposal = 0.10
        )
      ),
      transport = list(land_split = "room_share")
    ),
    gridded = setup$gridded
  )
  expect_identical(whep::whep_data_access(sub_sf$applied), "restricted")
  expect_identical(whep::whep_data_access(sub_sf$losses), "restricted")
  expect_identical(whep::whep_data_access(sub_sf$excretion), "restricted")
  expect_null(attr(sub_sf$applied, ".internal.selfref"))
  bal <- .balance_n(sub_sf)
  expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-10)
})

# ---- Additional offline invariants and edge cases ----

.balance_c_vs <- function(res, bedding = NULL) {
  bed_c <- if (is.null(bedding)) 0 else sum(bedding$bedding_c_t)
  c(
    c_out = sum(res$applied$applied_c) + sum(res$losses$c_lost),
    c_in = sum(res$excretion$c_excretion) + bed_c,
    vs_out = sum(res$applied$applied_vs) + sum(res$losses$vs_destroyed),
    vs_in = sum(res$excretion$vs_excretion)
  )
}

test_that("global, national, and subnational runs conserve N, C, and VS", {
  bed <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    bedding_dm_t = 150,
    bedding_c_t = 68.7,
    bedding_n_t = 0.888
  )

  for (res_mode in c("global", "national")) {
    out <- whep::build_livestock_nutrient_flows(
      .toy_intake_nat(),
      resolution = res_mode,
      gridded = .toy_gridded_nat()
    )
    bal_n <- .balance_n(out)
    bal_cv <- .balance_c_vs(out)
    expect_equal(bal_n[["out"]], bal_n[["excreted"]], tolerance = 1e-9)
    expect_equal(bal_cv[["c_out"]], bal_cv[["c_in"]], tolerance = 1e-9)
    expect_equal(bal_cv[["vs_out"]], bal_cv[["vs_in"]], tolerance = 1e-9)
    expect_true(all(out$applied$applied_n >= 0))
    expect_true(all(out$applied$applied_c >= 0))
    expect_true(all(out$applied$applied_vs >= 0))
    expect_true(all(out$applied$resolution == res_mode))
    expect_true(all(is.na(out$applied$method_transport)))
    expect_true(all(is.na(out$applied$method_transport_land_use)))

    out_bed <- whep::build_livestock_nutrient_flows(
      .toy_intake_nat(),
      resolution = res_mode,
      gridded = .toy_gridded_nat(),
      bedding = bed
    )
    bal_bn <- .balance_n(out_bed)
    bal_bcv <- .balance_c_vs(out_bed, bed)
    expect_equal(
      bal_bn[["out"]],
      bal_bn[["excreted"]] + sum(bed$bedding_n_t),
      tolerance = 1e-9
    )
    expect_equal(bal_bcv[["c_out"]], bal_bcv[["c_in"]], tolerance = 1e-9)
    expect_equal(bal_bcv[["vs_out"]], bal_bcv[["vs_in"]], tolerance = 1e-9)
  }

  setup <- .toy_trace_cell_setup(far_crop_ha = 1000)
  sub_bed <- whep::build_livestock_nutrient_flows(
    setup$intake,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "polity_room"
      )
    ),
    gridded = setup$gridded,
    bedding = bed
  )
  bal_sn <- .balance_n(sub_bed)
  bal_scv <- .balance_c_vs(sub_bed, bed)
  expect_equal(
    bal_sn[["out"]],
    bal_sn[["excreted"]] + sum(bed$bedding_n_t),
    tolerance = 1e-9
  )
  expect_equal(bal_scv[["c_out"]], bal_scv[["c_in"]], tolerance = 1e-9)
  expect_equal(bal_scv[["vs_out"]], bal_scv[["vs_in"]], tolerance = 1e-9)
})

test_that("grazing excreta_cpp_share separates CPP from sheep and fallback rows", {
  intake_mix <- tibble::tribble(
    ~year , ~territory , ~sub_territory , ~livestock_category , ~item_cbs_code , ~feed_quality , ~intake_dm_t ,
    2020L , "ESP"      , NA_character_  , "Sheep"             , NA_integer_    , "grass"       ,          500 ,
    2020L , "ESP"      , NA_character_  , "Cattle_milk"       , NA_integer_    , "grass"       ,          500
  )
  res_sheep <- whep::build_livestock_nutrient_flows(
    intake_mix[1L, ],
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  res_cattle <- whep::build_livestock_nutrient_flows(
    intake_mix[2L, ],
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  res_mix <- whep::build_livestock_nutrient_flows(
    intake_mix,
    resolution = "national",
    gridded = .toy_gridded_nat()
  )

  graz_sh <- dplyr::filter(
    res_sheep$applied,
    .data$manure_type == "Excreta",
    .data$source_stream == "grazing"
  )
  graz_ct <- dplyr::filter(
    res_cattle$applied,
    .data$manure_type == "Excreta",
    .data$source_stream == "grazing"
  )
  graz_mx <- dplyr::filter(
    res_mix$applied,
    .data$manure_type == "Excreta",
    .data$source_stream == "grazing"
  )
  expect_equal(graz_sh$excreta_cpp_share, 0, tolerance = 1e-12)
  expect_equal(graz_ct$excreta_cpp_share, 1, tolerance = 1e-12)
  expect_true(all(
    graz_mx$excreta_cpp_share > 0 & graz_mx$excreta_cpp_share < 1
  ))
  expect_equal(
    graz_mx$excreta_cpp_share,
    sum(graz_ct$applied_n) / (sum(graz_ct$applied_n) + sum(graz_sh$applied_n)),
    tolerance = 1e-12
  )
  expect_true(all(
    graz_mx$method_excreta_species == "engine_livestock_category"
  ))

  non_ex <- dplyr::filter(res_mix$applied, .data$manure_type != "Excreta")
  expect_true(all(is.na(non_ex$excreta_cpp_share)))
  expect_true(all(is.na(non_ex$method_excreta_species)))

  # Missing type mix falls back to Excreta label with no grazing species share.
  pooled <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    sub_territory = "1_40",
    land_use = "Cropland",
    crop = NA_character_,
    source_stream = "transported",
    applied_n = 10,
    applied_c = 50,
    applied_vs = 30,
    over_cap = FALSE
  )
  empty_bt <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    manure_type = character(),
    applied_n = numeric()
  )
  fallback <- whep:::.apply_type_split(pooled, empty_bt)
  expect_identical(fallback$manure_type, "Excreta")
  expect_equal(fallback$applied_n, 10)
})

test_that("subnational transport isolates years and territories and conserves mass per group", {
  intake_mt <- tibble::tribble(
    ~year , ~territory , ~sub_territory , ~livestock_category , ~item_cbs_code , ~feed_quality  , ~intake_dm_t ,
    2019L , "ESP"      , "1.5_40"       , "Pigs"              , 2513L          , "high_quality" ,          100 ,
    2020L , "ESP"      , "1.5_40"       , "Pigs"              , 2513L          , "high_quality" ,          200 ,
    2020L , "FRA"      , "1.5_40"       , "Pigs"              , 2513L          , "high_quality" ,          150
  )
  gridded_mt <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop , ~manure_n_receptivity , ~crop_n_cap ,
      2019L , "ESP"      , "1.5_40"       , "44"  ,                     6 ,         0.1 ,
      2019L , "ESP"      , "1_40"         , "44"  ,                     6 ,         500 ,
      2020L , "ESP"      , "1.5_40"       , "44"  ,                     6 ,         0.1 ,
      2020L , "FRA"      , "1.5_40"       , "44"  ,                     6 ,         0.1 ,
      2020L , "FRA"      , "1_40"         , "44"  ,                     6 ,         500
    )
  )
  res <- whep::build_livestock_nutrient_flows(
    intake_mt,
    resolution = "subnational",
    gridded = gridded_mt
  )

  # ESP 2020 has no sink on 1_40 and must not borrow FRA 2020 or ESP 2019 room.
  esp20_sink <- dplyr::filter(
    res$applied,
    .data$year == 2020L,
    .data$territory == "ESP",
    .data$sub_territory == "1_40"
  )
  expect_equal(nrow(esp20_sink), 0L)

  app_g <- dplyr::summarise(
    res$applied,
    app_n = sum(.data$applied_n),
    app_c = sum(.data$applied_c),
    app_vs = sum(.data$applied_vs),
    .by = c("year", "territory")
  )
  los_g <- dplyr::summarise(
    res$losses,
    los_n = sum(
      .data$n_volatilized +
        .data$n_leached +
        .data$n2o_direct_n +
        .data$n2_n
    ),
    los_c = sum(.data$c_lost),
    los_vs = sum(.data$vs_destroyed),
    .by = c("year", "territory")
  )
  exc_g <- dplyr::summarise(
    res$excretion,
    exc_n = sum(.data$n_excretion),
    exc_c = sum(.data$c_excretion),
    exc_vs = sum(.data$vs_excretion),
    .by = c("year", "territory")
  )
  chk <- app_g |>
    dplyr::left_join(los_g, by = c("year", "territory")) |>
    dplyr::left_join(exc_g, by = c("year", "territory"))
  expect_equal(chk$app_n + chk$los_n, chk$exc_n, tolerance = 1e-9)
  expect_equal(chk$app_c + chk$los_c, chk$exc_c, tolerance = 1e-9)
  expect_equal(chk$app_vs + chk$los_vs, chk$exc_vs, tolerance = 1e-9)
})

test_that("subnational disposal modes and grass-only sink land splits conserve mass", {
  intake_sub <- dplyr::mutate(.toy_intake_nat(), sub_territory = "0.25_0.25")
  grid_far <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop , ~manure_n_receptivity , ~crop_n_cap ,
      2020L , "ESP"      , "0.25_0.25"    , "44"  ,                     6 ,         0.1 ,
      2020L , "ESP"      , "10.25_0.25"   , "44"  ,                     6 ,         500
    )
  )

  for (dm in c("unmanaged_disposal", "retain_unallocated")) {
    out <- whep::build_livestock_nutrient_flows(
      intake_sub,
      resolution = "subnational",
      methods = list(allocation = list(disposal_method = dm)),
      gridded = grid_far
    )
    expected_lu <- if (dm == "unmanaged_disposal") "Disposal" else "Unallocated"
    expect_true(expected_lu %in% out$applied$land_use)
    expect_false(any(out$applied$over_cap))
    expect_true(all(out$applied$disposal_method == dm))
    bal <- .balance_n(out)
    expect_equal(bal[["out"]], bal[["excreted"]], tolerance = 1e-9)
  }

  # Zero-share fate emits no zero-value rows while conserving mass.
  sf_zero <- whep::build_livestock_nutrient_flows(
    intake_sub,
    resolution = "subnational",
    methods = list(
      allocation = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, grassland = 0, disposal = 0.5)
      )
    ),
    gridded = grid_far
  )
  over_sf <- dplyr::filter(sf_zero$applied, .data$over_cap)
  expect_setequal(unique(over_sf$land_use), c("Cropland", "Disposal"))
  expect_true(all(over_sf$applied_n > 0))
  bal_sf <- .balance_n(sf_zero)
  expect_equal(bal_sf[["out"]], bal_sf[["excreted"]], tolerance = 1e-9)

  # Grass-only sink (zero cropland room on sink 1_40) routes under all splits.
  intake_gs <- dplyr::mutate(.toy_intake_nat(), sub_territory = "1.5_40")
  grid_gs <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop , ~manure_n_receptivity , ~crop_n_cap ,
      2020L , "ESP"      , "1.5_40"       , "44"  ,                     6 ,        0.01
    ),
    grass = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~grass_n_cap ,
      2020L , "ESP"      , "1.5_40"       ,         0.01 ,
      2020L , "ESP"      , "1_40"         ,         1000
    )
  )
  expected_map <- c(
    cropland_first = "Grassland",
    room_share = "Grassland",
    cropland_only = "Cropland"
  )
  tr_totals <- numeric(length(expected_map))
  for (i in seq_along(expected_map)) {
    ls <- names(expected_map)[[i]]
    out_ls <- whep::build_livestock_nutrient_flows(
      intake_gs,
      resolution = "subnational",
      methods = list(transport = list(land_split = ls)),
      gridded = grid_gs
    )
    tr <- dplyr::filter(out_ls$applied, .data$source_stream == "transported")
    expect_identical(unique(tr$land_use), expected_map[[i]])
    tr_totals[[i]] <- sum(tr$applied_n)
  }
  expect_equal(tr_totals, rep(tr_totals[[1L]], 3L), tolerance = 1e-12)
})

test_that("polity_room multi-polity and zero-weight fallback conserve N, C, VS, and type", {
  intake_2p <- tibble::tribble(
    ~year , ~territory , ~sub_territory , ~livestock_category , ~item_cbs_code , ~feed_quality  , ~intake_dm_t ,
    2020L , "ESP"      , "0.25_0.25"    , "Cattle_milk"       , 2513L          , "high_quality" ,          300 ,
    2020L , "ESP"      , "5.25_0.25"    , "Pigs"              , 2513L          , "high_quality" ,          300 ,
    2020L , "FRA"      , "2.25_45.25"   , "Pigs"              , 2513L          , "high_quality" ,          100
  )
  grid_2p <- list(
    crops = tibble::tribble(
      ~year , ~territory , ~sub_territory , ~crop , ~crop_area_ha , ~manure_n_receptivity ,
      2020L , "ESP"      , "0.25_0.25"    , "44"  ,          0.01 ,                  0.01 ,
      2020L , "ESP"      , "5.25_0.25"    , "44"  ,          0.01 ,                  0.01 ,
      2020L , "ESP"      , "10.25_0.25"   , "44"  ,             5 ,                     5 ,
      2020L , "ESP"      , "15.25_0.25"   , "44"  ,            15 ,                    15
    )
  )
  res <- testthat::with_mocked_bindings(
    whep::build_livestock_nutrient_flows(
      intake_2p,
      resolution = "subnational",
      methods = list(
        allocation = list(
          cap_method = "fixed_ceiling",
          fixed_ceiling_kg_ha = 170,
          disposal_method = "polity_room"
        )
      ),
      gridded = grid_2p
    ),
    check_inputs_supplied = function(data, ...) invisible(data),
    .package = "whep"
  )
  bal_n <- .balance_n(res)
  bal_cv <- .balance_c_vs(res)
  expect_equal(bal_n[["out"]], bal_n[["excreted"]], tolerance = 1e-9)
  expect_equal(bal_cv[["c_out"]], bal_cv[["c_in"]], tolerance = 1e-9)
  expect_equal(bal_cv[["vs_out"]], bal_cv[["vs_in"]], tolerance = 1e-9)

  # Direct helper check: empty cell_area falls back to rem_room weights.
  rf <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    sub_territory = "0.25_0.25",
    applied_n = 20,
    applied_c = 100,
    applied_vs = 60
  )
  tr0 <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    land_use = character(),
    applied_n = numeric()
  )
  landing_zw <- list(
    room = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = c("10.25_0.25", "15.25_0.25"),
      room_n = c(2, 6),
      crop_room_n = c(2, 6),
      grass_room_n = c(0, 0)
    ),
    land_split = "cropland_first",
    cell_area = tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      crop_wt = numeric()
    )
  )
  bt <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    sub_territory = "0.25_0.25",
    manure_type = c("Solid", "Liquid"),
    applied_n = c(8, 12)
  )
  out_zw <- whep:::.polity_room_landing(rf, tr0, landing_zw, bt)
  expect_equal(sum(out_zw$applied_n), 20, tolerance = 1e-12)
  expect_equal(sum(out_zw$applied_c), 100, tolerance = 1e-12)
  expect_equal(sum(out_zw$applied_vs), 60, tolerance = 1e-12)
  expect_equal(
    sum(out_zw$applied_n[out_zw$manure_type == "Solid"]),
    8,
    tolerance = 1e-12
  )
  expect_equal(
    sum(out_zw$applied_n[out_zw$manure_type == "Liquid"]),
    12,
    tolerance = 1e-12
  )
  expect_setequal(unique(out_zw$over_cap), c(FALSE, TRUE))
  expect_null(attr(out_zw, ".internal.selfref"))
})

test_that("empty, zero-intake, single-row, duplicate, NA, and Inf edge cases behave cleanly", {
  # 0-row intake with character sub_territory across all resolutions keeps
  # full schema and restricted mark.
  in0 <- .toy_intake_nat()[0L, ] |>
    dplyr::mutate(sub_territory = character())
  attr(in0, "whep_access") <- "restricted"
  in0 <- whep::whep_carry_access(in0)
  for (res_mode in c("global", "national", "subnational")) {
    r0 <- whep::build_livestock_nutrient_flows(
      in0,
      resolution = res_mode,
      gridded = .toy_gridded_nat()
    )
    expect_equal(nrow(r0$applied), 0L)
    expect_equal(nrow(r0$losses), 0L)
    expect_equal(nrow(r0$excretion), 0L)
    expect_identical(whep::whep_data_access(r0$applied), "restricted")
    expect_identical(whep::whep_data_access(r0$losses), "restricted")
    expect_identical(whep::whep_data_access(r0$excretion), "restricted")
    expect_null(attr(r0$applied, ".internal.selfref"))
    expect_null(attr(r0$losses, ".internal.selfref"))
  }

  # Zero intake_dm_t yields zero applied mass with no error.
  z_nat <- whep::build_livestock_nutrient_flows(
    dplyr::mutate(.toy_intake_nat(), intake_dm_t = 0),
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  expect_equal(nrow(z_nat$applied), 0L)
  expect_equal(sum(z_nat$applied$applied_n), 0)

  # 0-row bedding matches bare run.
  bed0 <- tibble::tibble(
    year = integer(),
    territory = character(),
    bedding_dm_t = numeric(),
    bedding_c_t = numeric(),
    bedding_n_t = numeric()
  )
  r_bare <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  r_bed0 <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = .toy_gridded_nat(),
    bedding = bed0
  )
  expect_equal(
    sum(r_bed0$applied$applied_n),
    sum(r_bare$applied$applied_n),
    tolerance = 1e-12
  )

  # Single-row linearity: duplicating an intake row doubles fluxes cleanly.
  one <- .toy_intake_nat()[3L, ]
  r1 <- whep::build_livestock_nutrient_flows(
    one,
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  r2 <- whep::build_livestock_nutrient_flows(
    dplyr::bind_rows(one, one),
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  expect_equal(
    sum(r2$applied$applied_n),
    2 * sum(r1$applied$applied_n),
    tolerance = 1e-12
  )
  expect_equal(
    sum(r2$applied$applied_c),
    2 * sum(r1$applied$applied_c),
    tolerance = 1e-12
  )

  # NA in one intake_dm_t row drops cleanly without NaN/NA in applied_n.
  na_in <- .toy_intake_nat()
  na_in$intake_dm_t[1L] <- NA_real_
  r_na <- whep::build_livestock_nutrient_flows(
    na_in,
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  expect_false(anyNA(r_na$applied$applied_n))
  bal_na <- .balance_n(r_na)
  expect_equal(bal_na[["out"]], bal_na[["excreted"]], tolerance = 1e-9)

  # Inf in intake_dm_t aborts cleanly on non-finite applied values.
  inf_in <- .toy_intake_nat()
  inf_in$intake_dm_t[1L] <- Inf
  expect_error(
    whep::build_livestock_nutrient_flows(
      inf_in,
      resolution = "national",
      gridded = .toy_gridded_nat()
    ),
    class = "whep_manure_applied_non_finite"
  )

  # Invalid resolution types and NULL gridded abort cleanly.
  for (bad_res in list(NA_character_, c("national", "global"), 1L, NULL)) {
    expect_error(
      whep::build_livestock_nutrient_flows(
        .toy_intake_nat(),
        resolution = bad_res,
        gridded = .toy_gridded_nat()
      ),
      "resolution"
    )
  }
  expect_error(
    whep::build_livestock_nutrient_flows(.toy_intake_nat(), gridded = NULL),
    "crops"
  )
})

test_that("data.table inputs and selective restricted provenance behave cleanly", {
  dt_in <- data.table::as.data.table(.toy_intake_nat())
  dt_grid <- list(
    crops = data.table::as.data.table(.toy_gridded_nat()$crops),
    grass = data.table::as.data.table(.toy_gridded_nat()$grass)
  )
  ref <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = .toy_gridded_nat()
  )
  res_dt <- whep::build_livestock_nutrient_flows(
    dt_in,
    resolution = "national",
    gridded = dt_grid
  )
  expect_s3_class(res_dt$applied, "tbl_df")
  expect_s3_class(res_dt$losses, "tbl_df")
  expect_null(attr(res_dt$applied, ".internal.selfref"))
  expect_null(attr(res_dt$losses, ".internal.selfref"))
  expect_equal(res_dt$applied, ref$applied, tolerance = 1e-12)
  expect_equal(res_dt$losses, ref$losses, tolerance = 1e-12)

  # Restricted gridded$crops marks applied only; restricted bedding marks
  # applied and losses, leaving excretion unmarked.
  g_r <- .toy_gridded_nat()
  g_r$crops <- g_r$crops |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
  r_crop <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = g_r
  )
  expect_identical(whep::whep_data_access(r_crop$applied), "restricted")
  expect_identical(whep::whep_data_access(r_crop$losses), "unknown")
  expect_identical(whep::whep_data_access(r_crop$excretion), "unknown")

  bed_r <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    bedding_dm_t = 100,
    bedding_c_t = 45,
    bedding_n_t = 0.6,
    data_access = "restricted"
  ) |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
  r_bed <- whep::build_livestock_nutrient_flows(
    .toy_intake_nat(),
    resolution = "national",
    gridded = .toy_gridded_nat(),
    bedding = bed_r
  )
  expect_identical(whep::whep_data_access(r_bed$applied), "restricted")
  expect_identical(whep::whep_data_access(r_bed$losses), "restricted")
  expect_identical(whep::whep_data_access(r_bed$excretion), "unknown")

  # .summarise_losses handles mixed NA/non-NA sub_territory and 0 rows cleanly.
  ls_mix <- tibble::tibble(
    year = c(2020L, 2020L),
    territory = c("ESP", "ESP"),
    sub_territory = c(NA_character_, "1_40"),
    n_volatilized = c(1, 2),
    n_leached = c(0.1, 0.2),
    n2o_direct_n = c(0.01, 0.02),
    n2_n = c(0.05, 0.05),
    n2o_indirect_n = c(0.001, 0.002),
    c_lost = c(5, 6),
    vs_destroyed = c(3, 4)
  )
  sum_mix <- whep:::.summarise_losses(ls_mix)
  expect_equal(nrow(sum_mix), 2L)
  expect_null(attr(sum_mix, ".internal.selfref"))
  sum_empty <- whep:::.summarise_losses(ls_mix[0L, ])
  expect_equal(nrow(sum_empty), 0L)
  expect_null(attr(sum_empty, ".internal.selfref"))
})

# ---- Regression tests for W666 mechanical bugs (Bugs 6, 7, 8) ----

test_that("0-row intake with logical sub_territory works across resolutions", {
  intake_lgl <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_quality, ~intake_dm_t,
    2020L, "ESP", NA, "Cattle_milk", 2513L, "high_quality", 200
  )
  g <- list(
    crops = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity, ~crop_n_cap,
      2020L, "ESP", NA, "44", 6, 200
    )
  )
  for (res_mode in c("global", "national", "subnational")) {
    r0 <- whep::build_livestock_nutrient_flows(
      intake_lgl[0L, ],
      resolution = res_mode,
      gridded = g
    )
    expect_equal(nrow(r0$applied), 0L)
    expect_equal(nrow(r0$losses), 0L)
    expect_equal(nrow(r0$excretion), 0L)
    expect_identical(typeof(r0$applied$sub_territory), "character")
    expect_true("excreta_cpp_share" %in% names(r0$applied))
  }
})

test_that(".manure_methods rejects unnamed elements and non-list inputs cleanly", {
  expect_error(
    whep:::.manure_methods(list(list(cap_method = "fixed_ceiling"))),
    class = "whep_invalid_manure_methods"
  )
  expect_error(
    whep:::.manure_methods(list(allocation = list(), list(x = 1))),
    class = "whep_invalid_manure_methods"
  )
  for (bad in list("excretion", 1L, NULL, tibble::tibble(allocation = 1))) {
    expect_error(
      whep:::.manure_methods(bad),
      class = "whep_invalid_manure_methods"
    )
  }
  expect_error(
    whep::build_livestock_nutrient_flows(
      .toy_intake_nat(),
      methods = list(list(cap_method = "fixed_ceiling")),
      gridded = .toy_gridded_nat()
    ),
    class = "whep_invalid_manure_methods"
  )
})

test_that(".polity_room_landing conserves C and VS when applied_n is zero", {
  rf <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    sub_territory = "0.25_0.25",
    applied_n = 0,
    applied_c = 10,
    applied_vs = 5
  )
  tr0 <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    land_use = character(),
    applied_n = numeric()
  )
  bt0 <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    manure_type = character(),
    applied_n = numeric()
  )

  # Positive remaining room: lands under cap with 100% C and VS conserved.
  landing_room <- list(
    room = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = c("10.25_0.25", "15.25_0.25"),
      room_n = c(25, 75),
      crop_room_n = c(25, 75),
      grass_room_n = c(0, 0)
    ),
    land_split = "cropland_first",
    cell_area = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = c("10.25_0.25", "15.25_0.25"),
      crop_wt = c(100, 100)
    )
  )
  out_room <- whep:::.polity_room_landing(rf, tr0, landing_room, bt0)
  expect_equal(nrow(out_room), 2L)
  expect_false(any(is.nan(out_room$applied_c)))
  expect_false(any(is.nan(out_room$applied_vs)))
  expect_equal(sum(out_room$applied_n), 0, tolerance = 1e-12)
  expect_equal(sum(out_room$applied_c), 10, tolerance = 1e-12)
  expect_equal(sum(out_room$applied_vs), 5, tolerance = 1e-12)
  expect_true(all(!out_room$over_cap))

  # Zero remaining room with positive crop_wt: overflows proportionally by area.
  landing_ov <- list(
    room = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = c("10.25_0.25", "15.25_0.25"),
      room_n = c(0, 0),
      crop_room_n = c(0, 0),
      grass_room_n = c(0, 0)
    ),
    land_split = "cropland_first",
    cell_area = tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = c("10.25_0.25", "15.25_0.25"),
      crop_wt = c(25, 75)
    )
  )
  out_ov <- whep:::.polity_room_landing(rf, tr0, landing_ov, bt0)
  expect_equal(nrow(out_ov), 2L)
  expect_equal(sum(out_ov$applied_c), 10, tolerance = 1e-12)
  expect_equal(sum(out_ov$applied_vs), 5, tolerance = 1e-12)
  expect_true(all(out_ov$over_cap))

  # Zero-N by_type entry must not zero out C and VS mass.
  bt_zero <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    sub_territory = "0.25_0.25",
    manure_type = "Solid",
    applied_n = 0
  )
  out_bt0 <- whep:::.polity_room_landing(rf, tr0, landing_room, bt_zero)
  expect_equal(sum(out_bt0$applied_c), 10, tolerance = 1e-12)
  expect_equal(sum(out_bt0$applied_vs), 5, tolerance = 1e-12)
})

test_that("duplicate grass cell rows match aggregated grass caps in subnational flows", {
  # BUG-02: .cell_room_with_cap() previously merged unaggregated grass_cap
  # into crop_cap_dt, fanning out crop_room_n and breaching the cell cap.
  intake <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025", "0.25_40.25",   "Pigs",              2513L,          "high_quality", 5000
  )
  crops <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~crop, ~manure_n_receptivity, ~crop_area_ha,
    2020L, "ESP-1800-2025", "0.25_40.25",   "15",  10,                    10,
    2020L, "ESP-1800-2025", "0.75_40.25",   "15",  50,                    50
  )
  grass_agg <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_area_ha,
    2020L, "ESP-1800-2025", "0.25_40.25",   5,
    2020L, "ESP-1800-2025", "0.75_40.25",   100
  )
  grass_dup <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_area_ha,
    2020L, "ESP-1800-2025", "0.25_40.25",   5,
    2020L, "ESP-1800-2025", "0.75_40.25",   50,
    2020L, "ESP-1800-2025", "0.75_40.25",   50
  )

  r_agg <- whep::build_livestock_nutrient_flows(
    intake,
    resolution = "subnational",
    methods = list(allocation = list(cap_method = "fixed_ceiling")),
    gridded = list(crops = crops, grass = grass_agg)
  )
  warnings_seen <- character()
  r_dup <- withCallingHandlers(
    whep::build_livestock_nutrient_flows(
      intake,
      resolution = "subnational",
      methods = list(allocation = list(cap_method = "fixed_ceiling")),
      gridded = list(crops = crops, grass = grass_dup)
    ),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(warnings_seen, character())

  cell_n <- function(res, cell) {
    a <- res$applied
    sum(a$applied_n[a$sub_territory == cell & a$land_use != "Unallocated"])
  }
  # Legal cap for 0.75_40.25: 50 * 0.17 (crop) + 100 * 0.17 (grass) = 25.5 t N
  expect_equal(cell_n(r_dup, "0.75_40.25"), 25.5, tolerance = 1e-12)
  expect_equal(
    cell_n(r_dup, "0.75_40.25"),
    cell_n(r_agg, "0.75_40.25"),
    tolerance = 1e-12
  )
  expect_equal(
    r_dup$applied,
    r_agg$applied,
    tolerance = 1e-12
  )
})
