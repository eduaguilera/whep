test_that("redistribute_feed rejects missing required demand columns", {
  bad <- whep:::.example_feed_demand() |> dplyr::select(-demand_dm_t)
  expect_error(
    whep::redistribute_feed(bad, whep:::.example_feed_avail()),
    "demand_dm_t"
  )
})

test_that("redistribute_feed rejects non-logical fixed_demand", {
  bad <- whep:::.example_feed_demand() |> dplyr::mutate(fixed_demand = "yes")
  expect_error(
    whep::redistribute_feed(bad, whep:::.example_feed_avail()),
    "fixed_demand"
  )
})

test_that("exact provincial item match allocates without exceeding availability", {
  out <- whep::redistribute_feed(
    whep:::.example_feed_demand() |> dplyr::filter(item_cbs_code == 2555L),
    whep:::.example_feed_avail() |> dplyr::filter(item_cbs_code == 2555L)
  )
  expect_equal(sum(out$intake_dm_t), 50, tolerance = 1e-6)
  expect_true(all(out$intake_dm_t >= 0))
})

test_that("fixed_demand=TRUE guarantees demand met via grassland sink", {
  d <- whep:::.example_feed_demand() |> dplyr::mutate(fixed_demand = TRUE)
  out <- whep::redistribute_feed(d, whep:::.example_feed_avail())
  met <- out |>
    dplyr::summarise(
      intake = sum(intake_dm_t),
      .by = c(livestock_category, sub_territory)
    ) |>
    dplyr::inner_join(
      d |>
        dplyr::summarise(
          dem = sum(demand_dm_t),
          .by = c(livestock_category, sub_territory)
        ),
      by = c("livestock_category", "sub_territory")
    )
  expect_true(all(abs(met$intake - met$dem) < 1e-6))
})

test_that("fixed_demand=FALSE never exceeds total availability", {
  d <- whep:::.example_feed_demand() |> dplyr::mutate(fixed_demand = FALSE)
  out <- whep::redistribute_feed(d, whep:::.example_feed_avail())
  expect_lte(
    sum(out$intake_dm_t),
    sum(whep:::.example_feed_avail()$avail_dm_t) + 1e-6
  )
})

test_that("variable surplus distribution lifts intake above demand", {
  # Abundant cereal supply (national) far exceeds demand. After the primary
  # item-exact pass meets the 30 t demand, the level-5 surplus distribution
  # must hand the leftover cereal availability to demand rows proportionally,
  # so realised intake exceeds the original demand.
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "ESP", "prov_a", "pigs", 2514L, "cereals", "high_quality", 30, FALSE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
    ~feed_quality, ~avail_dm_t, ~feed_scale,
    2000L, "ESP", "prov_a", 2514L, "cereals", "high_quality", 500, "national"
  )
  out <- whep::redistribute_feed(d, a)
  expect_gt(sum(out$intake_dm_t), 30 + 1e-6)
  expect_lte(sum(out$intake_dm_t), 500 + 1e-6)
})

test_that("priority pool substitutes leftover availability for unmet demand", {
  # Demand is for an item/group/quality with no direct match in availability.
  # Only the priority-pool sweep (level 5) can satisfy it from the unrelated
  # leftover supply. Primary levels 1-3 leave it entirely unmet.
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "ESP", "prov_a", "cattle", 2999L, "roots", "low_quality", 40, TRUE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
    ~feed_quality, ~avail_dm_t, ~feed_scale,
    2000L, "ESP", "prov_a", 2514L, "cereals", "high_quality", 100, "provincial"
  )
  out <- whep::redistribute_feed(d, a)
  expect_equal(sum(out$intake_dm_t), 40, tolerance = 1e-6)
  pool <- out |> dplyr::filter(hierarchy_level == "5_all_substitute")
  expect_gt(sum(pool$intake_dm_t), 1e-6)
  expect_true(all(pool$item_cbs_code == 2514L))
})

test_that("inter-provincial trade moves provincial feed across compartments", {
  # Cattle in prov_a demand a provincial item available only in prov_b
  # (same territory). Only level-4 inter-provincial trade can satisfy it.
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "ESP", "prov_a", "cattle", 2514L, "cereals", "high_quality", 40, FALSE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
    ~feed_quality, ~avail_dm_t, ~feed_scale,
    2000L, "ESP", "prov_b", 2514L, "cereals", "high_quality", 100, "provincial"
  )
  out <- whep::redistribute_feed(
    d |> dplyr::mutate(fixed_demand = TRUE),
    a
  )
  traded <- out |> dplyr::filter(hierarchy_level == "4_inter_prov_trade")
  expect_gt(sum(traded$intake_dm_t), 1e-6)
  expect_true(all(traded$source_compartment == "prov_b"))
})

test_that("output has the locked column schema and non-negative scaling", {
  out <- whep::redistribute_feed(
    whep:::.example_feed_demand(),
    whep:::.example_feed_avail()
  )
  expect_named(
    out,
    c(
      "year",
      "territory",
      "sub_territory",
      "livestock_category",
      "item_cbs_code",
      "feed_group",
      "feed_quality",
      "demand_dm_t",
      "intake_dm_t",
      "scaling_factor",
      "hierarchy_level",
      "requested_item",
      "source_compartment",
      "fixed_demand",
      "method_feed_eligibility"
    ),
    ignore.order = TRUE
  )
  # NA marks demand=0 & intake>0 (documented); use na.rm to allow that case.
  expect_true(all(out$scaling_factor >= 0, na.rm = TRUE))
})

test_that("per-item max_intake_share cap reroutes excess", {
  # Demand and availability share `territory` so the national cereal is
  # actually allocated (the shared `.example_feed_avail()` carries no
  # `territory` column and routes everything to the grassland sink, which
  # would never exercise an item cap). Cereal is abundant, so absent a cap
  # the pig diet is ~75% cereal; the 0.5 cap on item 2514 must reroute the
  # excess to grass, dropping the cereal share to <= 0.5 of total intake.
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "ESP", "prov_a", "pigs", 2514L, "cereals", "high_quality", 100, FALSE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
    ~feed_quality, ~avail_dm_t, ~feed_scale,
    2000L, "ESP", "prov_a", 2514L, "cereals", "high_quality", 300, "national",
    2000L, "ESP", "prov_a", 2555L, "grass", "grass", 100, "provincial"
  )
  caps <- tibble::tribble(
    ~livestock_category, ~var, ~var_value, ~max_intake_share,
    "pigs", "item_cbs_code", "2514", 0.5
  )
  out <- whep::redistribute_feed(d, a, options = list(max_intake_share = caps))
  pig_cereal <- out |>
    dplyr::filter(livestock_category == "pigs", item_cbs_code == 2514L)
  total_pig <- out |>
    dplyr::filter(livestock_category == "pigs") |>
    dplyr::summarise(t = sum(intake_dm_t)) |>
    dplyr::pull(t)
  expect_lte(sum(pig_cereal$intake_dm_t), 0.5 * total_pig + 1e-6)
})

test_that("per-feed_quality max_intake_share cap is honoured", {
  # Matched-territory variable-mode scenario where grass would otherwise be
  # 50% of the cattle diet; the 0.4 cap on feed_quality == "grass" must hold.
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "ESP", "prov_a", "cattle", 2555L, "grass", "grass", 100, FALSE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
    ~feed_quality, ~avail_dm_t, ~feed_scale,
    2000L, "ESP", "prov_a", 2555L, "grass", "grass", 200, "provincial",
    2000L, "ESP", "prov_a", 2514L, "cereals", "high_quality", 200, "national"
  )
  caps <- tibble::tribble(
    ~livestock_category, ~var, ~var_value, ~max_intake_share,
    "cattle", "feed_quality", "grass", 0.4
  )
  out <- whep::redistribute_feed(d, a, options = list(max_intake_share = caps))
  cattle_grass <- out |>
    dplyr::filter(livestock_category == "cattle", feed_quality == "grass")
  total_cattle <- out |>
    dplyr::filter(livestock_category == "cattle") |>
    dplyr::summarise(t = sum(intake_dm_t)) |>
    dplyr::pull(t)
  expect_lte(sum(cattle_grass$intake_dm_t), 0.4 * total_cattle + 1e-6)
})

# Behavioural parity against afsetools::redistribute_feed (the reference
# implementation this port reproduces) is intentionally NOT run in the suite.
# afsetools::load_general_data() reads Codes_coefs.xlsx via openxlsx, which
# segfaults intermittently on R 4.5.x and would crash the whole test run, and
# afsetools is not a CI dependency (the test would skip on CI regardless). The
# behavioural tests above assert the port's allocation outcomes (exact match,
# both demand modes, schema, and item + feed_quality caps). Run an afsetools
# cross-check manually offline if needed.

test_that(".cap_grass_to_availability bounds pasture grass at the polity supply", {
  result <- tibble::tibble(
    year = 2000L,
    territory = "A",
    feed_quality = "grass",
    item_cbs_code = NA_integer_,
    intake_dm_t = c(60, 40)
  )
  ga <- tibble::tibble(year = 2000L, polity_code = "A", grass_avail_dm_t = 60)
  capped <- whep:::.cap_grass_to_availability(result, ga)
  expect_equal(sum(capped$intake_dm_t), 60, tolerance = 1e-9)
  expect_equal(sort(capped$intake_dm_t), c(24, 36), tolerance = 1e-9)
})

test_that(".cap_grass_to_availability leaves grass under the ceiling untouched", {
  result <- tibble::tibble(
    year = 2000L,
    territory = "A",
    feed_quality = "grass",
    item_cbs_code = NA_integer_,
    intake_dm_t = c(30, 20)
  )
  ga <- tibble::tibble(year = 2000L, polity_code = "A", grass_avail_dm_t = 100)
  capped <- whep:::.cap_grass_to_availability(result, ga)
  expect_equal(sum(capped$intake_dm_t), 50, tolerance = 1e-9)
})

test_that(".cap_grass_to_availability binds grass per cell (sub_territory)", {
  # Provincial grain: grass availability carries sub_territory, so each cell's
  # pasture grass is bounded by its OWN ceiling, not the polity total.
  result <- tibble::tibble(
    year = 2000L,
    territory = "ES",
    sub_territory = c("cellA", "cellA", "cellB"),
    feed_quality = "grass",
    item_cbs_code = NA_integer_,
    intake_dm_t = c(60, 40, 50)
  )
  ga <- tibble::tibble(
    year = 2000L,
    sub_territory = c("cellA", "cellB"),
    grass_avail_dm_t = c(50, 100)
  )
  capped <- whep:::.cap_grass_to_availability(result, ga)
  a <- capped$intake_dm_t[capped$sub_territory == "cellA"]
  b <- capped$intake_dm_t[capped$sub_territory == "cellB"]
  # cellA (demand 100) capped at its own 50, pro-rata across its two rows.
  expect_equal(sum(a), 50, tolerance = 1e-9)
  expect_equal(sort(a), c(20, 30), tolerance = 1e-9)
  # cellB (demand 50) is under its 100 ceiling and untouched.
  expect_equal(sum(b), 50, tolerance = 1e-9)
})

test_that(".cap_grass_to_availability keeps polities sharing a cell id apart", {
  # A 0.5-degree border cell ("c1") belongs to two polities; with territory in
  # the key each is capped against its OWN ceiling, not the conflated sum.
  result <- tibble::tibble(
    year = 2000L,
    territory = c("ES", "FR"),
    sub_territory = "c1",
    feed_quality = "grass",
    item_cbs_code = NA_integer_,
    intake_dm_t = c(1000, 1000)
  )
  ga <- tibble::tibble(
    year = 2000L,
    territory = c("ES", "FR"),
    sub_territory = "c1",
    grass_avail_dm_t = c(100, 100)
  )
  capped <- whep:::.cap_grass_to_availability(result, ga)
  expect_equal(
    capped$intake_dm_t[capped$territory == "ES"],
    100,
    tolerance = 1e-9
  )
  expect_equal(
    capped$intake_dm_t[capped$territory == "FR"],
    100,
    tolerance = 1e-9
  )
})

test_that(".cap_grass_to_availability leaves cells absent from supply unbounded", {
  # A cell with grazing demand but no grass-supply row is left unbounded, not
  # capped to zero (a data gap must not silently delete grazing intake).
  result <- tibble::tibble(
    year = 2000L,
    territory = "ES",
    sub_territory = c("cellA", "cellB"),
    feed_quality = "grass",
    item_cbs_code = NA_integer_,
    intake_dm_t = c(60, 50)
  )
  ga <- tibble::tibble(
    year = 2000L,
    sub_territory = "cellA",
    grass_avail_dm_t = 30
  )
  capped <- whep:::.cap_grass_to_availability(result, ga)
  expect_equal(
    capped$intake_dm_t[capped$sub_territory == "cellA"],
    30,
    tolerance = 1e-9
  )
  expect_equal(
    capped$intake_dm_t[capped$sub_territory == "cellB"],
    50,
    tolerance = 1e-9
  )
})

test_that("grass_availability bounds the pasture grass sink in redistribute_feed", {
  d <- whep:::.example_feed_demand()
  a <- whep:::.example_feed_avail()
  base <- whep::redistribute_feed(d, a)
  is_sink <- base$hierarchy_level == "6_grassland_unlimited"
  base_grass <- sum(base$intake_dm_t[is_sink], na.rm = TRUE)
  skip_if(base_grass <= 1e-6, "fixture does not use the unlimited grass sink")
  ga <- base[is_sink, ] |>
    dplyr::summarise(
      grass_avail_dm_t = sum(intake_dm_t, na.rm = TRUE) / 2,
      .by = c(year, territory)
    )
  capped <- whep::redistribute_feed(
    d,
    a,
    options = list(grass_availability = ga)
  )
  capped_grass <- sum(
    capped$intake_dm_t[capped$hierarchy_level == "6_grassland_unlimited"],
    na.rm = TRUE
  )
  expect_lt(capped_grass, base_grass)
  expect_lte(capped_grass, base_grass / 2 + 1e-6)
})

# Helper: a single grazer with a pasture-grass intake row, in territory A.
.grass_cascade_result <- function(intake = 40) {
  tibble::tibble(
    demand_id = 1L,
    year = 2000L,
    territory = "A",
    sub_territory = "A",
    livestock_category = "cattle",
    item_cbs_code = NA_integer_,
    feed_group = "grass",
    feed_quality = "grass",
    intake_dm_t = intake,
    hierarchy_level = "6_grassland_unlimited",
    requested_item = NA_integer_,
    source_compartment = "A",
    avail_id = NA_integer_
  )
}

test_that(".redistribute_grass_deficit fills the deficit from leftover, capped at it", {
  deficit <- tibble::tibble(
    demand_id = 1L,
    year = 2000L,
    territory = "A",
    sub_territory = "A",
    livestock_category = "cattle",
    reduction = 60
  )
  live_avail <- tibble::tibble(
    year = 2000L,
    sub_territory = "A",
    territory = "A",
    feed_quality = "crops",
    avail_remaining = 25
  )
  out <- whep:::.redistribute_grass_deficit(
    .grass_cascade_result(),
    deficit,
    live_avail
  )
  sub <- out[out$hierarchy_level == "7_grass_deficit_substitute", ]
  expect_equal(nrow(sub), 1L)
  expect_equal(sub$intake_dm_t, 25, tolerance = 1e-9)
  expect_equal(sub$feed_quality, "substitute")
})

test_that(".redistribute_grass_deficit caps the fill at the deficit, not the leftover", {
  deficit <- tibble::tibble(
    demand_id = 1L,
    year = 2000L,
    territory = "A",
    sub_territory = "A",
    livestock_category = "cattle",
    reduction = 60
  )
  live_avail <- tibble::tibble(
    year = 2000L,
    sub_territory = "A",
    territory = "A",
    feed_quality = "crops",
    avail_remaining = 100
  )
  out <- whep:::.redistribute_grass_deficit(
    .grass_cascade_result(),
    deficit,
    live_avail
  )
  sub <- out[out$hierarchy_level == "7_grass_deficit_substitute", ]
  expect_equal(sub$intake_dm_t, 60, tolerance = 1e-9)
})

test_that(".redistribute_grass_deficit ignores leftover grass availability", {
  deficit <- tibble::tibble(
    demand_id = 1L,
    year = 2000L,
    territory = "A",
    sub_territory = "A",
    livestock_category = "cattle",
    reduction = 60
  )
  live_avail <- tibble::tibble(
    year = 2000L,
    sub_territory = "A",
    territory = "A",
    feed_quality = "grass",
    avail_remaining = 100
  )
  out <- whep:::.redistribute_grass_deficit(
    .grass_cascade_result(),
    deficit,
    live_avail
  )
  expect_false(any(out$hierarchy_level == "7_grass_deficit_substitute"))
})

test_that(".grass_deficit_diagnosis flags demand rows below maintenance", {
  result <- tibble::tibble(demand_id = c(1L, 2L), intake_dm_t = c(30, 80))
  demand <- tibble::tibble(
    demand_id = c(1L, 2L),
    livestock_category = c("cattle", "sheep"),
    demand_dm_t = c(100, 100)
  )
  diag <- whep:::.grass_deficit_diagnosis(
    result,
    demand,
    maintenance_share = 0.5
  )
  expect_equal(diag$demand_id, 1L)
  expect_equal(diag$maintenance_dm_t, 50, tolerance = 1e-9)
  expect_equal(diag$intake_dm_t, 30, tolerance = 1e-9)
})

test_that("redistribute_feed attaches a grass_deficit_diagnosis with maintenance_share", {
  d <- whep:::.example_feed_demand()
  a <- whep:::.example_feed_avail()
  base <- whep::redistribute_feed(d, a)
  is_sink <- base$hierarchy_level == "6_grassland_unlimited"
  skip_if(
    sum(base$intake_dm_t[is_sink], na.rm = TRUE) <= 1e-6,
    "fixture does not use the unlimited grass sink"
  )
  ga <- base[is_sink, ] |>
    dplyr::summarise(
      grass_avail_dm_t = sum(intake_dm_t, na.rm = TRUE) / 4,
      .by = c(year, territory)
    )
  out <- whep::redistribute_feed(
    d,
    a,
    options = list(grass_availability = ga, maintenance_share = 0.95)
  )
  diag <- attr(out, "grass_deficit_diagnosis")
  expect_false(is.null(diag))
  expect_s3_class(diag, "tbl_df")
})

# whep#181: the private column gate shared by redistribute_feed and about
# twenty land-extension call sites. It aborts with the seam-schema class,
# so a caller can catch a contract violation by class, not by message text.
test_that(".check_required_cols aborts with the seam-schema class", {
  data <- tibble::tibble(lon = 0, lat = 0)
  expect_error(
    whep:::.check_required_cols(data, c("lon", "year"), "gridded_crops"),
    class = "whep_error_schema_violation"
  )
  expect_error(
    whep:::.check_required_cols(data, c("lon", "year"), "gridded_crops"),
    "gridded_crops"
  )
  expect_invisible(whep:::.check_required_cols(data, "lon", "gridded_crops"))
})

test_that("a land-extension caller of the gate carries the class too", {
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  expect_error(
    whep::build_crop_land_extension(
      tibble::tibble(lon = 0, lat = 0),
      gridded_cropland
    ),
    class = "whep_error_schema_violation"
  )
  bad <- whep:::.example_feed_avail() |> dplyr::select(-feed_scale)
  expect_error(
    whep::redistribute_feed(whep:::.example_feed_demand(), bad),
    class = "whep_error_schema_violation"
  )
})

# ---- Feed eligibility (whep#1218) --------------------------------------------

# Pigs and cattle both demand "residues"; straw is the residue pigs may not eat.
.straw_demand <- function() {
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "1", NA, "Pigs",        NA_integer_, NA, "residues", 60, FALSE,
    2000L, "1", NA, "Cattle_milk", NA_integer_, NA, "residues", 40, FALSE
  )
}

.straw_avail <- function(straw = 100, other = 0) {
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
    ~feed_quality, ~avail_dm_t, ~feed_scale,
    2000L, "1", NA, 2105L, "Straw",         "residues", straw, "national",
    2000L, "1", NA, 2106L, "Crop residues", "residues", other, "national"
  ) |>
    dplyr::filter(avail_dm_t > 0)
}

.pig_straw_exclusion <- function() {
  tibble::tibble(livestock_category = "Pigs", item_cbs_code = 2105L)
}

.intake_by <- function(out, category, item) {
  out |>
    dplyr::filter(
      livestock_category %in% category,
      item_cbs_code %in% item
    ) |>
    dplyr::pull(intake_dm_t) |>
    sum()
}

test_that("feed_exclusions keep an excluded item away from a category", {
  out <- whep::redistribute_feed(
    .straw_demand(),
    .straw_avail(),
    options = list(feed_exclusions = .pig_straw_exclusion())
  )
  expect_equal(.intake_by(out, "Pigs", 2105L), 0)
  # Cattle may eat straw: their residue demand is met, and the surplus pass
  # hands them the rest of the straw rather than the pigs.
  expect_equal(.intake_by(out, "Cattle_milk", 2105L), 100, tolerance = 1e-9)
  # The unmet pig demand stays visible as underfeeding, not hidden.
  pigs <- out[out$livestock_category == "Pigs", ]
  expect_true(all(pigs$scaling_factor == 0))
  expect_equal(unique(out$method_feed_eligibility), "custom")
})

test_that("without feed_exclusions the allocator is unrestricted", {
  out <- whep::redistribute_feed(.straw_demand(), .straw_avail())
  expect_gt(.intake_by(out, "Pigs", 2105L), 0)
  expect_equal(unique(out$method_feed_eligibility), "none")
})

test_that("feed_exclusions hold in the substitute pool", {
  # Pig demand is for high-quality feed that is absent, so only the priority
  # pool (level 4) could reach the straw.
  d <- .straw_demand() |>
    dplyr::mutate(
      feed_quality = dplyr::if_else(
        livestock_category == "Pigs",
        "high_quality",
        feed_quality
      )
    )
  out <- whep::redistribute_feed(
    d,
    .straw_avail(straw = 500),
    options = list(
      feed_exclusions = .pig_straw_exclusion(),
      distribute_surplus = FALSE
    )
  )
  expect_equal(.intake_by(out, "Pigs", 2105L), 0)
  expect_equal(.intake_by(out, "Cattle_milk", 2105L), 40, tolerance = 1e-9)
})

test_that("an excluded category still shares the items it may eat", {
  out <- whep::redistribute_feed(
    .straw_demand(),
    .straw_avail(straw = 20, other = 50),
    options = list(
      feed_exclusions = .pig_straw_exclusion(),
      distribute_surplus = FALSE
    )
  )
  expect_equal(.intake_by(out, "Pigs", 2105L), 0)
  expect_gt(.intake_by(out, "Pigs", 2106L), 0)
  expect_lte(.intake_by(out, c("Pigs", "Cattle_milk"), 2105L), 20 + 1e-9)
  expect_lte(.intake_by(out, c("Pigs", "Cattle_milk"), 2106L), 50 + 1e-9)
  # Straw is offered to its only eligible eater first, so the demand met
  # overall is the whole supply (20 straw + 50 other).
  expect_equal(sum(out$intake_dm_t), 70, tolerance = 1e-9)
})

test_that("feed_exclusions reach the max_intake_share reroute", {
  # Cattle-milk grass is capped, so freed DM goes to leftover non-grass supply;
  # that reroute must not hand the pigs straw either.
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2000L, "1", NA, "Pigs", NA_integer_, NA, "high_quality", 50, FALSE,
    2000L, "1", NA, "Pigs", 2514L, "cereals", "high_quality", 50, FALSE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,
    ~feed_quality, ~avail_dm_t, ~feed_scale,
    2000L, "1", NA, 2514L, "cereals", "high_quality", 100, "national",
    2000L, "1", NA, 2105L, "Straw",   "residues",     100, "national"
  )
  caps <- tibble::tribble(
    ~livestock_category, ~var, ~var_value, ~max_intake_share,
    "Pigs", "item_cbs_code", "2514", 0.5,
    "Pigs", "feed_quality", "grass", 0
  )
  out <- whep::redistribute_feed(
    d,
    a,
    options = list(
      feed_exclusions = .pig_straw_exclusion(),
      max_intake_share = caps,
      distribute_surplus = FALSE
    )
  )
  expect_equal(.intake_by(out, "Pigs", 2105L), 0)
})

test_that("feed_exclusions reject a malformed table", {
  expect_error(
    whep::redistribute_feed(
      .straw_demand(),
      .straw_avail(),
      options = list(feed_exclusions = tibble::tibble(item_cbs_code = 2105L))
    ),
    regexp = "livestock_category"
  )
})

test_that(".apply_cap_ledger treats NA caps as uncapped and guards NA feed_quality", {
  rows <- tibble::tibble(
    demand_id = c(1L, 2L),
    year = c(2020L, 2020L),
    territory = c("ESP", "ESP"),
    sub_territory = c("a", "b"),
    livestock_category = c("Cattle_milk", "Pigs"),
    item_cbs_code = c(2513L, 2514L),
    feed_group = c("cereals", "cereals"),
    feed_quality = c(NA_character_, "high_quality"),
    intake_dm_t = c(10, 50),
    hierarchy_level = c("1_item_exact", "1_item_exact"),
    requested_item = c(2513L, 2514L),
    source_compartment = c("a", "b"),
    avail_id = c(1L, 2L)
  )
  res <- whep:::.apply_cap_ledger(
    cap_remaining = c(NA_real_, 20),
    cap_pos_by_demand = c(1L, 2L),
    rows = rows
  )
  expect_equal(
    res$rows$intake_dm_t[res$rows$demand_id == 1L],
    10
  )
  expect_equal(
    res$rows$intake_dm_t[res$rows$demand_id == 2L],
    20
  )
  expect_true(is.na(res$cap_remaining[1L]))
  expect_equal(res$cap_remaining[2L], 0)
})

test_that(".rf_encode_col keeps NA distinct from unmatched non-NA demand values", {
  enc <- whep:::.rf_encode_col(
    c("A", "B", NA_character_, "C"),
    c("B", NA_character_, "A")
  )
  expect_identical(enc$a, c(1L, NA_integer_, 2L))
  expect_identical(enc$d, c(2L, 1L, NA_integer_, 0L))

  lgl_enc <- whep:::.rf_encode_col(c(NA, NA), c("x", NA_character_))
  expect_identical(lgl_enc$d, c(NA_integer_, NA_integer_))
  expect_identical(lgl_enc$a, c(1L, NA_integer_))
})

test_that("priority pool and zoot avail preserve exact avail item metadata", {
  # Priority-pool allocation of NA-item grass must keep item_cbs_code = NA so
  # grass_availability recognizes it as pasture grass (not demand's 2514L).
  d_pool <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "T1", "P1", "cattle", 2514L, "cereals", "high_quality", 60, TRUE
  )
  a_pool <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "T1", NA_character_, NA_integer_, "grass", "grass", 60, "national"
  )
  ga <- tibble::tribble(
    ~year, ~territory, ~grass_avail_dm_t,
    2010L, "T1", 20
  )
  out_pool <- whep::redistribute_feed(
    d_pool,
    a_pool,
    options = list(grass_availability = ga)
  )
  expect_true(is.na(out_pool$item_cbs_code))
  expect_equal(out_pool$intake_dm_t, 20)

  # Non-zoot demand matching a zoot_fixed availability item at Level 1 must
  # keep item_cbs_code and feed_group from avail.
  d_z <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "T1", "P1", "calves", 2848L, "milk", "high_quality", 10, TRUE
  )
  a_z <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "T1", "P1", 2848L, "milk", "zoot_fixed", 10, "provincial"
  )
  out_z <- whep::redistribute_feed(d_z, a_z)
  expect_identical(out_z$item_cbs_code, 2848L)
  expect_identical(out_z$feed_group, "milk")
  expect_identical(out_z$feed_quality, "zoot_fixed")
})

test_that("redistribute_feed grass_availability accepts polity_code and reporting_polity_code", {
  d_pol <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "DEU-1990-2025", "c1",           "Cattle_milk",
    NA_integer_,    NA_character_, "grass",     100,          TRUE,
    2010L, "ESP-1800-2025", "c1",           "Cattle_milk",
    NA_integer_,    NA_character_, "grass",     100,          TRUE
  )
  a_pol <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "DEU-1990-2025", NA_character_,  2514L,
    "cereals",   "high_quality", 0,          "national"
  )

  # Border cell shared by DEU and ESP capped independently via polity_code.
  ga_pol <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~grass_avail_dm_t,
    2010L, "DEU-1990-2025", "c1",           40,
    2010L, "ESP-1800-2025", "c1",           80
  )
  ga_terr <- dplyr::rename(ga_pol, territory = "polity_code")
  ga_rep <- dplyr::rename(ga_pol, reporting_polity_code = "polity_code")

  out_pol <- whep::redistribute_feed(
    d_pol,
    a_pol,
    options = list(grass_availability = ga_pol)
  )
  out_terr <- whep::redistribute_feed(
    d_pol,
    a_pol,
    options = list(grass_availability = ga_terr)
  )
  out_rep <- whep::redistribute_feed(
    d_pol,
    a_pol,
    options = list(grass_availability = ga_rep)
  )

  expect_identical(out_pol, out_terr)
  expect_identical(out_pol, out_rep)
  expect_null(whep:::.grass_avail_terr_col(tibble::tibble(
    year = 2010L,
    area_code = 203L,
    grass_avail_dm_t = 80
  )))
  expect_equal(
    out_pol$intake_dm_t[out_pol$territory == "DEU-1990-2025"],
    40,
    tolerance = 1e-12
  )
  expect_equal(
    out_pol$intake_dm_t[out_pol$territory == "ESP-1800-2025"],
    80,
    tolerance = 1e-12
  )

  # National-grain grass_availability keyed by polity_code alone.
  d_nat <- dplyr::mutate(d_pol, sub_territory = NA_character_)
  ga_nat <- dplyr::select(ga_pol, -"sub_territory")
  out_nat <- whep::redistribute_feed(
    d_nat,
    a_pol,
    options = list(grass_availability = ga_nat)
  )
  expect_equal(
    out_nat$intake_dm_t[out_nat$territory == "DEU-1990-2025"],
    40,
    tolerance = 1e-12
  )
  expect_equal(
    out_nat$intake_dm_t[out_nat$territory == "ESP-1800-2025"],
    80,
    tolerance = 1e-12
  )
})

test_that("vectorized priority pool preserves rank priority across multi-group and single-group regimes", {
  # Two territories (max_pos > n_g: 4 supply items in 2 groups) with multiple
  # demand quality ranks and tied supply quantities.
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "T1", "T1", "cattle_a", NA_integer_, NA_character_, "low_quality", 60, TRUE,
    2010L, "T1", "T1", "cattle_b", NA_integer_, NA_character_, "residues",    40, TRUE,
    2010L, "T1", "T1", "cattle_c", NA_integer_, NA_character_, "grass",      100, TRUE,
    2010L, "T2", "T2", "cattle_a", NA_integer_, NA_character_, "low_quality", 30, TRUE,
    2010L, "T2", "T2", "cattle_b", NA_integer_, NA_character_, "grass",       70, TRUE
  )
  # Supply has only high_quality items so levels 1-3 leave all demand unmet and
  # Level 5 priority pool allocates strictly in demand rank order:
  # low_quality (rank 2) -> residues (rank 3) -> grass (rank 4).
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "T1", NA_character_, 2511L, "cereals", "high_quality", 50, "national",
    2010L, "T1", NA_character_, 2513L, "cereals", "high_quality", 50, "national",
    2010L, "T1", NA_character_, 2514L, "cereals", "high_quality", 20, "national",
    2010L, "T1", NA_character_, 2515L, "cereals", "high_quality", 10, "national",
    2010L, "T2", NA_character_, 2511L, "cereals", "high_quality", 50, "national"
  )
  out <- whep::redistribute_feed(
    d,
    a,
    options = list(distribute_surplus = FALSE)
  )
  pool <- dplyr::filter(out, .data$hierarchy_level == "5_all_substitute")

  # T1 total supply = 130: fills low_quality (60) + residues (40) completely,
  # and gives remaining 30 to grass (the other 70 goes to grassland sink).
  t1_pool <- dplyr::filter(pool, .data$territory == "T1")
  expect_equal(
    sum(t1_pool$intake_dm_t[t1_pool$livestock_category == "cattle_a"]),
    60,
    tolerance = 1e-12
  )
  expect_equal(
    sum(t1_pool$intake_dm_t[t1_pool$livestock_category == "cattle_b"]),
    40,
    tolerance = 1e-12
  )
  expect_equal(
    sum(t1_pool$intake_dm_t[t1_pool$livestock_category == "cattle_c"]),
    30,
    tolerance = 1e-12
  )

  # T2 total supply = 50: fills low_quality (30) completely and gives 20 to grass.
  t2_pool <- dplyr::filter(pool, .data$territory == "T2")
  expect_equal(
    sum(t2_pool$intake_dm_t[t2_pool$livestock_category == "cattle_a"]),
    30,
    tolerance = 1e-12
  )
  expect_equal(
    sum(t2_pool$intake_dm_t[t2_pool$livestock_category == "cattle_b"]),
    20,
    tolerance = 1e-12
  )

  # Multi-group regime (n_g > max_pos): 5 territories x 2 items each.
  d_many <- purrr::map_dfr(paste0("G", 1:5), function(g) {
    dplyr::mutate(d[1:3, ], territory = g, sub_territory = g)
  })
  a_many <- purrr::map_dfr(paste0("G", 1:5), function(g) {
    dplyr::mutate(a[1:2, ], territory = g)
  })
  out_many <- whep::redistribute_feed(
    d_many,
    a_many,
    options = list(distribute_surplus = FALSE)
  )
  pool_many <- dplyr::filter(
    out_many,
    .data$hierarchy_level == "5_all_substitute"
  )
  expect_equal(sum(pool_many$intake_dm_t), 5 * 100, tolerance = 1e-12)
  expect_equal(
    sum(pool_many$intake_dm_t[pool_many$livestock_category == "cattle_a"]),
    5 * 60,
    tolerance = 1e-12
  )
  expect_equal(
    sum(pool_many$intake_dm_t[pool_many$livestock_category == "cattle_b"]),
    5 * 40,
    tolerance = 1e-12
  )
})

test_that("vectorized surplus distribution conserves provincial and national supply with exclusions", {
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "T1", "P1", "Pigs",        2514L, "cereals", "high_quality", 30, FALSE,
    2010L, "T1", "P2", "Cattle_milk", 2514L, "cereals", "high_quality", 70, FALSE,
    2010L, "T1", "P1", "Cattle_milk", NA_integer_, NA_character_, "grass", 50, TRUE,
    2010L, "T2", "Q1", "Pigs",        2514L, "cereals", "high_quality", 20, FALSE,
    2010L, "T2", "Q1", "Cattle_milk", 2105L, "Straw",   "residues",     40, FALSE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "T1", "P1",          2514L, "cereals", "high_quality", 130, "provincial",
    2010L, "T1", NA_character_, 2105L, "Straw",   "residues",     200, "national",
    2010L, "T2", NA_character_, 2514L, "cereals", "high_quality", 120, "national",
    2010L, "T2", NA_character_, 2105L, "Straw",   "residues",     140, "national"
  )
  excl <- tibble::tibble(livestock_category = "Pigs", item_cbs_code = 2105L)

  out <- whep::redistribute_feed(
    d,
    a,
    options = list(distribute_surplus = TRUE, feed_exclusions = excl)
  )
  expect_null(attr(out, ".internal.selfref"))

  # Provincial surplus in T1/P1 goes only to variable demand in T1/P1 (Pigs),
  # never to T1/P2 or fixed grass demand.
  surplus <- dplyr::filter(
    out,
    .data$hierarchy_level == "5_surplus_distribution"
  )
  expect_gt(nrow(surplus), 0L)
  expect_false(any(surplus$fixed_demand))
  expect_equal(
    sum(
      out$intake_dm_t[
        out$livestock_category == "Pigs" & out$item_cbs_code == 2105L
      ],
      na.rm = TRUE
    ),
    0
  )
  # Total non-grass allocation equals total availability (conservation).
  non_grass_in <- sum(
    out$intake_dm_t[out$hierarchy_level != "6_grassland_unlimited"],
    na.rm = TRUE
  )
  expect_equal(non_grass_in, sum(a$avail_dm_t), tolerance = 1e-9)
})

test_that("redistribute_feed preserves whep_restricted_tbl provenance across all paths", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  d <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "ESP-1800-2025", "c1", "Cattle_milk", NA_integer_, NA_character_, "high_quality", 60, FALSE,
    2010L, "ESP-1800-2025", "c1", "Cattle_milk", NA_integer_, NA_character_, "grass",        80, TRUE
  )
  a <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code,
    ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "ESP-1800-2025", NA_character_, 2514L, "cereals", "high_quality", 100, "national"
  )
  ga <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2010L, "ESP-1800-2025", "c1", 40
  )

  out_d <- whep::redistribute_feed(mark_res(d), a)
  out_a <- whep::redistribute_feed(d, mark_res(a))
  out_g <- whep::redistribute_feed(
    d,
    a,
    options = list(grass_availability = mark_res(ga))
  )
  out_empty <- whep::redistribute_feed(mark_res(d[0L, ]), a)

  for (res in list(out_d, out_a, out_g, out_empty)) {
    expect_s3_class(res, "whep_restricted_tbl")
    expect_identical(whep::whep_data_access(res), "restricted")
    expect_null(attr(res, ".internal.selfref"))
  }
  # Unmarked inputs remain unknown (not escalated to restricted).
  out_pub <- whep::redistribute_feed(d, a)
  expect_identical(whep::whep_data_access(out_pub), "unknown")
})
