# .national_area_panel
test_that("national area panel sums area/inputs/surplus across finer grain", {
  panel <- tibble::tribble(
    ~year, ~province_name, ~destiny_grp, ~area, ~inputs, ~surplus,
    2000, "A", "feed", 40, 100, 20,
    2000, "A", "domestic_food", 20, 50, 10,
    2000, "B", "feed", 10, 30, 5
  )

  out <- .national_area_panel(panel)

  expect_equal(out$total_area, 70)
  expect_equal(out$inputs, 180)
  expect_equal(out$surplus, 35)
})

# .simple_area_identity
test_that("simple area identity uses Size/Intensity/Inefficiency labels", {
  identity <- .simple_area_identity("Cropland N surplus")

  expect_equal(
    identity$formula,
    "surplus:total_area*(inputs/total_area)*(surplus/inputs)"
  )
  expect_equal(
    identity$labels,
    c("Cropland N surplus", "Size", "Intensity", "Inefficiency")
  )
})

# .period_average_panel
test_that("period averaging keeps only reference years and averages within them", {
  panel <- tibble::tribble(
    ~year, ~province_name, ~value,
    1860, "A", 10,
    1870, "A", 20,
    1900, "A", 999, # outside all four reference periods, dropped
    1930, "A", 100
  )

  out <- .period_average_panel(panel, "province_name")

  expect_equal(sort(out$year), c(1860, 1925))
  expect_equal(out$value[out$year == 1860], mean(c(10, 20)))
  expect_equal(out$value[out$year == 1925], 100)
})

# .reference_period_pairs
test_that("reference period pairs chain each period against the previous one", {
  out <- .reference_period_pairs()

  expect_equal(out$t0, c(1860, 1925, 1960, 1860))
  expect_equal(out$t_t, c(1925, 1960, 2013, 2013))
})

# .relabel_period_transitions
test_that("transition labels are replaced with the mean-year comparison", {
  df <- tibble::tribble(
    ~period, ~value,
    "1860-1925", 1,
    "1925-1960", 2,
    "1960-2013", 3,
    "1860-2013", 4
  )

  out <- .relabel_period_transitions(df)

  expect_equal(
    as.character(out$period),
    c("1865-1930", "1930-1965", "1965-2018", "Total (1865-2018)")
  )
  expect_equal(
    levels(out$period),
    c("1865-1930", "1930-1965", "1965-2018", "Total (1865-2018)")
  )
})

# .aggregate_period_series
test_that("period series sums contributions per transition without cumulating", {
  detail <- tibble::tribble(
    ~period, ~compartment, ~component_type, ~additive, ~period_years,
    "1860-1925", "cropland", "target", 10, 60,
    "1860-1925", "manure", "target", -4, 60,
    "1925-1960", "cropland", "target", 25, 40
  )

  out <- .aggregate_period_series(detail, "compartment", target_only = TRUE)

  expect_equal(
    out$contribution_mgn[
      out$period == "1865-1930" & out$compartment == "cropland"
    ],
    10
  )
  expect_equal(
    out$contribution_per_yr_mgn[
      out$period == "1865-1930" & out$compartment == "cropland"
    ],
    10 / 60
  )
  expect_equal(
    out$contribution_mgn[
      out$period == "1865-1930" & out$compartment == "manure"
    ],
    -4
  )
  expect_equal(
    out$contribution_mgn[
      out$period == "1930-1965" & out$compartment == "cropland"
    ],
    25
  )
})

# .destiny_group
test_that(".destiny_group maps raw destinies to the four buckets", {
  out <- .destiny_group(c(
    "population_food",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "export"
  ))

  expect_equal(
    out,
    c("domestic_food", "non_food", "feed", "feed", "exported")
  )
})

test_that(".destiny_group maps population_food_inedible to domestic_food too", {
  expect_equal(.destiny_group("population_food_inedible"), "domestic_food")
})

# Tests for .crop_output_by_destiny and .crop_item_destiny_shares
test_that("crop destiny shares are computed proportionally per item", {
  n_prov_destiny <- tibble::tribble(
    ~year, ~province_name, ~item, ~origin, ~destiny, ~mg_n,
    2000, "A", "Wheat", "Cropland", "population_food", 60,
    2000, "A", "Wheat", "Cropland", "livestock_rum", 40,
    2000, "A", "Barley", "Cropland", "export", 10
  )

  shares <- .crop_output_by_destiny(n_prov_destiny) |>
    .crop_item_destiny_shares()

  wheat_food <- shares |>
    dplyr::filter(item == "Wheat", destiny_grp == "domestic_food") |>
    dplyr::pull(share)
  wheat_feed <- shares |>
    dplyr::filter(item == "Wheat", destiny_grp == "feed") |>
    dplyr::pull(share)
  barley_export <- shares |>
    dplyr::filter(item == "Barley", destiny_grp == "exported") |>
    dplyr::pull(share)

  expect_equal(wheat_food, 0.6)
  expect_equal(wheat_feed, 0.4)
  expect_equal(barley_export, 1)
})

test_that(".crop_output_by_destiny groups population_food_inedible with domestic_food", {
  n_prov_destiny <- tibble::tribble(
    ~year, ~province_name, ~item, ~origin, ~destiny, ~mg_n,
    2000, "A", "Wheat", "Cropland", "population_food", 60,
    2000, "A", "Wheat", "Cropland", "population_food_inedible", 15,
    2000, "A", "Wheat", "Cropland", "livestock_rum", 40
  )

  out <- .crop_output_by_destiny(n_prov_destiny)

  domestic_food <- out |>
    dplyr::filter(item == "Wheat", destiny_grp == "domestic_food") |>
    dplyr::pull(output_mg)
  expect_equal(domestic_food, 75)
})

# .allocate_by_destiny_share
test_that("inputs are allocated to destinies using item shares", {
  shares <- tibble::tribble(
    ~year, ~province_name, ~item, ~destiny_grp, ~share, ~output_mg,
    2000, "A", "Wheat", "domestic_food", 0.6, 60,
    2000, "A", "Wheat", "feed", 0.4, 40
  )
  item_inputs <- tibble::tribble(
    ~year, ~province_name, ~item, ~input_mg,
    2000, "A", "Wheat", 100
  )

  out <- .allocate_by_destiny_share(item_inputs, shares, "input_mg")

  expect_equal(
    out$allocated[out$destiny_grp == "domestic_food"],
    60
  )
  expect_equal(out$allocated[out$destiny_grp == "feed"], 40)
})

test_that("items with input/area but no tracked output keep their full mass", {
  # Sugar beet has no matching row in `shares` (e.g. substituted to "Sugar").
  shares <- tibble::tribble(
      ~year, ~province_name, ~item, ~destiny_grp, ~share, ~output_mg,
      2000, "A", "Wheat", "domestic_food", 1, 60
    )
  item_inputs <- tibble::tribble(
      ~year, ~province_name, ~item, ~input_mg,
      2000, "A", "Wheat", 60,
      2000, "A", "Sugar beet", 40
    )

  out <- .allocate_by_destiny_share(item_inputs, shares, "input_mg")

  expect_equal(out$allocated[out$destiny_grp == "domestic_food"], 60)
  expect_equal(out$allocated[out$destiny_grp == "no_tracked_output"], 40)
  expect_equal(sum(out$allocated), 100)
})

# .assemble_cropland_panel: closure and completion of missing destinies
test_that("cropland panel computes surplus and fills missing destinies", {
  inputs_pu <- tibble::tribble(
    ~year, ~province_name, ~destiny_grp, ~inputs,
    2000, "A", "domestic_food", 100
  )
  area_pu <- tibble::tribble(
    ~year, ~province_name, ~destiny_grp, ~area,
    2000, "A", "domestic_food", 10
  )
  outputs_pu <- tibble::tribble(
    ~year, ~province_name, ~destiny_grp, ~outputs,
    2000, "A", "domestic_food", 60
  )

  panel <- .assemble_cropland_panel(inputs_pu, area_pu, outputs_pu)

  # domestic_food, feed, exported, non_food, no_tracked_output
  expect_equal(nrow(panel), 5)
  expect_equal(
    panel$surplus[panel$destiny_grp == "domestic_food"],
    100 - 60
  )
  expect_equal(panel$surplus[panel$destiny_grp == "feed"], 0)
  expect_equal(unique(panel$total_area), 10)
})

test_that("no_tracked_output input/area count toward surplus and total_area", {
  inputs_pu <- tibble::tribble(
      ~year, ~province_name, ~destiny_grp, ~inputs,
      2000, "A", "domestic_food", 100,
      2000, "A", "no_tracked_output", 40
    )
  area_pu <- tibble::tribble(
      ~year, ~province_name, ~destiny_grp, ~area,
      2000, "A", "domestic_food", 10,
      2000, "A", "no_tracked_output", 5
    )
  outputs_pu <- tibble::tribble(
      ~year, ~province_name, ~destiny_grp, ~outputs,
      2000, "A", "domestic_food", 60
    )

  panel <- .assemble_cropland_panel(inputs_pu, area_pu, outputs_pu)

  # No output row for no_tracked_output, so its full input is surplus.
  expect_equal(
    panel$surplus[panel$destiny_grp == "no_tracked_output"],
    40
  )
  # total_area includes the untracked area, not just the tracked ones.
  expect_equal(unique(panel$total_area), 15)
})

# .cropland_area_surplus_units
test_that("cropland area/surplus units compute area share and per-ha surplus", {
  panel <- tibble::tribble(
    ~year, ~province_name, ~destiny_grp, ~area, ~surplus, ~total_area,
    2000, "A", "domestic_food", 40, 400, 100,
    2000, "A", "feed", 20, 100, 100,
    2000, "B", "domestic_food", 40, 200, 100
  )

  units <- .cropland_area_surplus_units(panel, "province_name")

  expect_equal(units$w[units$province_name == "A"], 0.6)
  expect_equal(units$s[units$province_name == "A"], (400 + 100) / 60)
  expect_equal(units$w[units$province_name == "B"], 0.4)
})

# .manure_species_units
test_that("manure species units compute herd share and loss per LU", {
  panel <- tibble::tribble(
    ~year, ~livestock_cat, ~herd_lu, ~loss, ~herd_total,
    2000, "Pigs", 200, 40, 1000,
    2000, "Cattle", 800, 80, 1000
  )

  units <- .manure_species_units(panel)

  expect_equal(units$w[units$livestock_cat == "Pigs"], 0.2)
  expect_equal(units$s[units$livestock_cat == "Pigs"], 40 / 200)
})

# .olley_pakes_covariance
test_that("covariance is positive when weight concentrates on the high-value unit", {
  units <- tibble::tribble(
    ~year, ~w, ~s,
    2000, 0.6, 10,
    2000, 0.4, 5
  )

  out <- .olley_pakes_covariance(units)

  # mean weight is 0.5 and mean surplus is 7.5; the covariance between
  # weight and surplus across the two units works out to 0.5
  expect_equal(out$covariance, 0.5)
})

# .local_feed_self_sufficiency
test_that("feed self-sufficiency is the local share of total feed", {
  n_prov_destiny <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "A", "Cropland", "livestock_rum", 60,
    2000, "A", "Outside", "livestock_mono", 40
  )

  out <- .local_feed_self_sufficiency(n_prov_destiny)

  expect_equal(out$total_feed, 100)
  expect_equal(out$local_feed, 60)
  expect_equal(out$self_sufficiency, 0.6)
})

# .manure_recycling_ratio
test_that("manure recycling ratio is manure's share of total land N inputs", {
  n_prov_destiny <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "A", "Livestock", "Cropland", 30,
    2000, "A", "Synthetic", "Cropland", 70
  )

  out <- .manure_recycling_ratio(n_prov_destiny)

  expect_equal(out$total_n, 100)
  expect_equal(out$manure_n, 30)
  expect_equal(out$recycling_ratio, 0.3)
})

# .crop_livestock_conn_panel
test_that("connectivity panel joins self-sufficiency and recycling ratio", {
  n_prov_destiny <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "A", "Cropland", "livestock_rum", 60,
    2000, "A", "Outside", "livestock_mono", 40,
    2000, "A", "Livestock", "Cropland", 30,
    2000, "A", "Synthetic", "Cropland", 70
  )

  out <- .crop_livestock_conn_panel(n_prov_destiny)

  expect_equal(out$self_sufficiency, 0.6)
  expect_equal(out$recycling_ratio, 0.3)
})

# .assemble_semi_natural_panel
test_that("semi-natural panel computes surplus and national total area", {
  inputs_p <- tibble::tribble(
    ~year, ~province_name, ~inputs,
    2000, "A", 50,
    2000, "B", 30
  )
  outputs_p <- tibble::tribble(
    ~year, ~province_name, ~outputs,
    2000, "A", 20
  )
  area_p <- tibble::tribble(
    ~year, ~province_name, ~area,
    2000, "A", 100,
    2000, "B", 50
  )

  panel <- .assemble_semi_natural_panel(inputs_p, outputs_p, area_p)

  expect_equal(panel$surplus[panel$province_name == "A"], 50 - 20)
  expect_equal(panel$surplus[panel$province_name == "B"], 30 - 0)
  expect_equal(unique(panel$total_area), 150)
})

test_that(".build_semi_natural_panel counts population_food_inedible as output", {
  n_prov_destiny <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "A", "semi_natural_agroecosystems", "population_food", 20,
    2000, "A", "semi_natural_agroecosystems", "population_food_inedible", 5,
    2000, "A", "Deposition", "semi_natural_agroecosystems", 50
  )
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "A", "Dehesa", 100
  )

  panel <- .build_semi_natural_panel(n_prov_destiny, npp_ygpit)

  expect_equal(panel$outputs, 25)
  expect_equal(panel$surplus, 50 - 25)
})

# .national_livestock_lu
test_that("national livestock LU sums stock across provinces and converts to LU", {
  stock_prod_ygps <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Item, ~Stock_number,
    2000, "A", "Pigs", "Meat", 100,
    2000, "A", "Pigs", "Live", 100, # duplicate stock_number, must be deduped
    2000, "B", "Pigs", "Meat", 50,
    2000, "A", "Pets", "Live", 10
  )
  livestock_units <- tibble::tribble(
    ~Livestock_cat, ~Lu_head, ~System,
    "Pigs", 0.5, "monogastric",
    "Pets", 0.1, "monogastric"
  )

  out <- .national_livestock_lu(stock_prod_ygps, livestock_units)

  expect_equal(out$herd_lu[out$livestock_cat == "Pigs"], (100 + 50) * 0.5)
  expect_false("Pets" %in% out$livestock_cat)
})

# .national_feed_n
test_that("national feed N sums intake_MgN across provinces per species", {
  intake_ygiac <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~intake_MgN,
    2000, "A", "Pigs", 100,
    2000, "B", "Pigs", 50,
    2000, "A", "Pets", 10
  )

  out <- .national_feed_n(intake_ygiac)

  expect_equal(out$feed_n[out$livestock_cat == "Pigs"], 150)
  expect_false("Pets" %in% out$livestock_cat)
})

# .build_manure_panel
test_that("species without a livestock-unit coefficient are dropped, not zero-filled", {
  stock_prod_ygps <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Item, ~Stock_number,
    2000, "A", "Pigs", "Meat", 100
  )
  livestock_units <- tibble::tribble(
    ~Livestock_cat, ~Lu_head, ~System,
    "Pigs", 0.5, "monogastric"
  )
  intake_ygiac <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~intake_MgN,
    2000, "A", "Pigs", 100,
    2000, "A", "Fur animals", 30 # no LU coefficient above
  )
  n_excretion_ygs <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
    2000, "A", "Pigs", 40,
    2000, "A", "Fur animals", 12
  )

  panel <- .build_manure_panel(
    n_prov_destiny = tibble::tribble(
      ~year, ~origin, ~destiny, ~mg_n,
      2000, "Livestock", "Cropland", 20
    ),
    intake_ygiac,
    n_excretion_ygs,
    stock_prod_ygps,
    livestock_units
  )

  expect_false("Fur animals" %in% panel$livestock_cat)
  expect_equal(panel$feed_n[panel$livestock_cat == "Pigs"], 100)

  # Fur animals' 12 Mg N must still count, even though it's dropped from panel.
  expect_equal(unique(panel$excr_total), 40 + 12)
})

# .finalize_manure_panel
test_that("manure loss fraction and herd total are computed nationally", {
  panel <- tibble::tribble(
    ~year, ~livestock_cat, ~herd_lu, ~feed_n, ~excr_n,
    2000, "Pigs", 100, 200, 80,
    2000, "Cattle", 200, 400, 120
  )
  excr_total <- tibble::tribble(
    ~year, ~excr_total,
    2000, 200
  )
  applied <- tibble::tribble(
    ~year, ~applied,
    2000, 150
  )

  out <- .finalize_manure_panel(panel, excr_total, applied)

  # excr_total = 200, applied = 150 -> loss_frac = 50/200 = 0.25
  expect_equal(unique(out$loss_frac), 0.25)
  expect_equal(out$loss[out$livestock_cat == "Pigs"], 80 * 0.25)
  expect_equal(unique(out$herd_total), 300)
})

test_that("manure loss fraction covers species without an LU coefficient too", {
  # excr_total must include species excluded from panel, since `applied`
  # already covers them.
  panel <- tibble::tribble(
      ~year, ~livestock_cat, ~herd_lu, ~feed_n, ~excr_n,
      2000, "Pigs", 100, 200, 80,
      2000, "Cattle", 200, 400, 120
    )
  # Includes 20 Mg N from species absent from panel (e.g. Fur animals).
  excr_total <- tibble::tribble(
      ~year, ~excr_total,
      2000, 220
    )
  applied <- tibble::tribble(
      ~year, ~applied,
      2000, 150
    )

  out <- .finalize_manure_panel(panel, excr_total, applied)

  # excr_total = 220, applied = 150 -> loss_frac = 70/220, not 50/200.
  expect_equal(unique(out$loss_frac), 70 / 220)
  expect_equal(out$loss[out$livestock_cat == "Pigs"], 80 * (70 / 220))
})

# .national_manure_panel
test_that("national manure panel collapses species into national totals", {
  panel <- tibble::tribble(
    ~year, ~livestock_cat, ~herd_lu, ~feed_n, ~excr_n, ~herd_total, ~excr_total, ~loss_frac,
    2000, "Pigs", 100, 200, 80, 300, 200, 0.25,
    2000, "Cattle", 200, 400, 120, 300, 200, 0.25
  )

  out <- .national_manure_panel(panel)

  expect_equal(nrow(out), 1)
  expect_equal(out$feed_total, 600)
  expect_equal(out$herd_total, 300)
  expect_equal(out$excr_total, 200)
  expect_equal(out$loss, 200 * 0.25)
})

# .assemble_urban_panel
test_that("urban panel computes per-capita loss correctly", {
  excr_h <- tibble::tribble(~year, ~excr_h, 2000, 100)
  recycled <- tibble::tribble(~year, ~recycled, 2000, 40)
  pop <- tibble::tribble(~year, ~population, 2000, 10)

  out <- .assemble_urban_panel(excr_h, recycled, pop)

  expect_equal(out$excr_pc, 10)
  expect_equal(out$loss_frac, 0.6)
  expect_equal(out$loss, 60)
})

test_that("urban panel warns when excr_h = 0 breaks the additive identity", {
  excr_h <- tibble::tribble(~year, ~excr_h, 2000, 0)
  recycled <- tibble::tribble(~year, ~recycled, 2000, 50)
  pop <- tibble::tribble(~year, ~population, 2000, 10)

  expect_warning(
    out <- .assemble_urban_panel(excr_h, recycled, pop),
    "additive identity"
  )

  # loss is real (-50); excr_pc/loss_frac collapse to 0, unlike the identity.
  expect_equal(out$loss, -50)
  expect_equal(out$excr_pc, 0)
  expect_equal(out$loss_frac, 0)
})

test_that("urban panel does not warn when excr_h = 0 and recycled = 0", {
  excr_h <- tibble::tribble(~year, ~excr_h, 2000, 0)
  recycled <- tibble::tribble(~year, ~recycled, 2000, 0)
  pop <- tibble::tribble(~year, ~population, 2000, 10)

  expect_no_warning(.assemble_urban_panel(excr_h, recycled, pop))
})

# .warn_if_sign_change
test_that("sign changes across years trigger a warning", {
  panel <- tibble::tribble(
    ~year, ~surplus,
    2000, 10,
    2001, -5
  )

  expect_warning(
    .warn_if_sign_change(panel, surplus, character(0), "Test surplus"),
    "sign changes"
  )
  expect_no_warning(
    .warn_if_sign_change(
      tibble::tribble(~year, ~surplus, 2000, 10, 2001, 20),
      surplus,
      character(0),
      "Test surplus"
    )
  )
})

# .tag_mechanism
test_that("factor rows are tagged with their mechanism and targets as Total", {
  decomp_df <- tibble::tribble(
    ~factor_label, ~component_type,
    "Size", "factor",
    "Feed intensity", "factor",
    "Cropland N surplus", "target"
  )

  out <- .tag_mechanism(decomp_df)

  expect_equal(out$mechanism[out$factor_label == "Size"], "Size")
  expect_equal(
    out$mechanism[out$factor_label == "Feed intensity"],
    "Intensification"
  )
  expect_equal(out$mechanism[out$component_type == "target"], "Total")
})

# .cumulate_series
test_that("contributions are cumulated over time within each group", {
  detail <- tibble::tribble(
    ~t0, ~compartment, ~component_type, ~additive,
    2000, "cropland", "target", 10,
    2001, "cropland", "target", 5,
    2000, "semi_natural", "target", -2,
    2001, "semi_natural", "target", 3
  )

  out <- .cumulate_series(detail, "compartment", target_only = TRUE)

  crop <- out |> dplyr::filter(compartment == "cropland") |> dplyr::arrange(t0)
  expect_equal(crop$cumulative_mgn, c(10, 15))
  semi_nat <- out |>
    dplyr::filter(compartment == "semi_natural") |>
    dplyr::arrange(t0)
  expect_equal(semi_nat$cumulative_mgn, c(-2, 1))
})

# .net_rolling_series
test_that("net rolling series sums rolling_mgn across groups per year", {
  df <- tibble::tribble(
    ~t0, ~group, ~rolling_mgn,
    1861, "a", 10,
    1861, "b", -4,
    1862, "a", 8,
    1862, "b", NA_real_
  )

  out <- .net_rolling_series(df)

  expect_equal(out$t0, 1861)
  expect_equal(out$net_mgn, 6)
})

# .plot_rolling_stack / .plot_compartment_rolling_bar net line
test_that("rolling stack plots overlay a black net line over the bars", {
  skip_if_not_installed("ggplot2")

  df <- tibble::tribble(
    ~t0, ~compartment, ~rolling_mgn,
    1861, "cropland", 12000,
    1861, "urban", -2000,
    1862, "cropland", 8000,
    1862, "urban", -1000
  )

  plot <- .plot_rolling_stack(df, compartment, "Title")
  geoms <- vapply(plot$layers, \(l) class(l$geom)[1], character(1))

  expect_true("GeomLine" %in% geoms)
  expect_true("GeomPoint" %in% geoms)
  line_layer <- plot$layers[[which(geoms == "GeomLine")]]
  expect_equal(line_layer$aes_params$colour, "black")
  expect_equal(
    line_layer$data$net_mgn[order(line_layer$data$t0)],
    c(10000, 7000)
  )
})

test_that("compartment rolling bar overlays a black net line over the bars", {
  skip_if_not_installed("ggplot2")

  plot_data <- tibble::tribble(
    ~t0, ~factor_label, ~rolling_mgn,
    1861, "Size", 12000,
    1861, "Intensity", -2000
  )

  plot <- .plot_compartment_rolling_bar(plot_data, "Title")
  geoms <- vapply(plot$layers, \(l) class(l$geom)[1], character(1))

  expect_true("GeomLine" %in% geoms)
  expect_true("GeomPoint" %in% geoms)
})


# --- patchwork panel composition ---------------------------------------------
# The four exported panel plots return patchwork objects. patchwork is a
# Suggests, so they must (a) compose without it being attached and (b) say
# which package is missing before doing any work when it is absent.

.rolling_decomp_fixture <- function() {
  list(
    by_compartment = tibble::tribble(
      ~t0, ~compartment, ~contribution_mgn, ~cumulative_mgn,
      1861, "cropland", 12000, 12000,
      1862, "cropland", 8000, 20000,
      1863, "cropland", 9000, 29000
    ),
    by_mechanism = tibble::tribble(
      ~t0, ~mechanism, ~contribution_mgn, ~cumulative_mgn,
      1861, "Size", 9000, 9000,
      1862, "Size", 5000, 14000,
      1863, "Size", 6000, 20000
    )
  )
}

.periods_decomp_fixture <- function() {
  list(
    by_compartment = tibble::tribble(
      ~period, ~compartment, ~contribution_per_yr_mgn,
      "1865-1930", "cropland", 120,
      "1930-1965", "cropland", 260,
      "1865-1930", "urban", 15,
      "1930-1965", "urban", 35
    ),
    by_mechanism = tibble::tribble(
      ~period, ~mechanism, ~contribution_per_yr_mgn,
      "1865-1930", "Size", 90,
      "1930-1965", "Size", 150,
      "1865-1930", "Intensification", 45,
      "1930-1965", "Intensification", 145
    )
  )
}

.rolling_lmdi_fixture <- function() {
  tibble::tribble(
    ~period, ~factor_label, ~component_type, ~additive,
    "1861-1862", "N surplus", "target", 20000,
    "1861-1862", "Size", "factor", 9000,
    "1862-1863", "N surplus", "target", 10000,
    "1862-1863", "Size", "factor", 5000,
    "1863-1864", "N surplus", "target", 12000,
    "1863-1864", "Size", "factor", 6000
  )
}

.periods_lmdi_fixture <- function() {
  tibble::tribble(
    ~period, ~period_years, ~factor_label, ~component_type, ~additive,
    "1865-1930", 65, "Size", "factor", 5400,
    "1865-1930", 65, "Intensity", "factor", 3600,
    "1865-1930", 65, "Inefficiency", "factor", -1200,
    "1930-1965", 35, "Size", "factor", 4000,
    "1930-1965", 35, "Intensity", "factor", 9200,
    "1930-1965", 35, "Inefficiency", "factor", 2800
  )
}

.decomp_panel_calls <- function() {
  lmdi_roll <- .rolling_lmdi_fixture()
  lmdi_per <- .periods_lmdi_fixture()
  list(
    plot_loss_decomp_rolling_panel = function() {
      whep::plot_loss_decomp_rolling_panel(.rolling_decomp_fixture(), 3)
    },
    plot_loss_decomp_periods_panel = function() {
      whep::plot_loss_decomp_periods_panel(.periods_decomp_fixture())
    },
    plot_compart_factor_roll_panel = function() {
      whep::plot_compart_factor_roll_panel(
        lmdi_roll,
        lmdi_roll,
        lmdi_roll,
        lmdi_roll,
        window = 3
      )
    },
    plot_compart_factor_periods = function() {
      whep::plot_compart_factor_periods(
        lmdi_per,
        lmdi_per,
        lmdi_per,
        lmdi_per
      )
    }
  )
}

test_that("decomposition panels compose without patchwork attached", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if("package:patchwork" %in% search(), "patchwork is attached")

  .decomp_panel_calls() |>
    purrr::iwalk(\(call, name) {
      expect_s3_class(call(), "patchwork")
    })
})

test_that("decomposition panels check their plotting packages up front", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  calls <- .decomp_panel_calls()
  record <- new.env(parent = emptyenv())
  local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang"
  )

  calls |>
    purrr::iwalk(\(call, name) {
      record$pkg <- NULL
      expect_error(call(), class = "whep_test_stub_guard")
      expect_equal(record$pkg, c("ggplot2", "patchwork"))
    })
})

test_that("decomposition ggplot helpers check ggplot2 up front", {
  calls <- list(
    plot_loss_decomp = function() whep::plot_loss_decomp(),
    plot_loss_decomp_yearly = function() whep::plot_loss_decomp_yearly(),
    plot_loss_decomp_rolling = function() whep::plot_loss_decomp_rolling(),
    plot_loss_decomp_periods = function() whep::plot_loss_decomp_periods(),
    plot_specialization_cov = function() whep::plot_specialization_cov(),
    plot_crop_livestock_conn = function() whep::plot_crop_livestock_conn(),
    plot_destiny_mix = function() whep::plot_destiny_mix(),
    plot_compart_factor = function() whep::plot_compart_factor(),
    plot_compart_factor_yearly = function() whep::plot_compart_factor_yearly(),
    plot_compart_factor_roll = function() whep::plot_compart_factor_roll()
  )
  record <- new.env(parent = emptyenv())
  local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang"
  )

  calls |>
    purrr::iwalk(\(call, name) {
      record$pkg <- NULL
      expect_error(call(), class = "whep_test_stub_guard")
      expect_equal(record$pkg, "ggplot2")
    })
})

test_that(".stacked_bar_range sums positive and negative stacks per frame", {
  a <- tibble::tribble(
    ~period, ~val,
    "p1", 3000,
    "p1", 2000,
    "p1", -1500
  )
  b <- tibble::tribble(
    ~period, ~val,
    "p1", 1000,
    "p1", -4000
  )

  expect_equal(
    whep:::.stacked_bar_range(list(a, b), value_col = "val", x_col = "period"),
    c(-4, 5)
  )
})

test_that("decomposition panels handle empty inputs, NA keys, and national fast-path parity", {
  empty_dest <- tibble::tibble(
    year = double(),
    province_name = character(),
    item = character(),
    irrig_cat = character(),
    box = character(),
    origin = character(),
    destiny = character(),
    mg_n = double()
  )
  empty_npp <- tibble::tibble(
    Year = integer(),
    Province_name = character(),
    Name_biomass = character(),
    LandUse = character(),
    Area_ygpit_ha = double()
  )
  cc <- tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat")

  expect_identical(
    nrow(whep:::.build_cropland_destiny_panel(empty_dest, empty_npp, cc)),
    0L
  )
  expect_identical(
    nrow(whep:::.build_cropland_national_panel(empty_dest, empty_npp, cc)),
    0L
  )
  expect_identical(
    nrow(whep:::.build_semi_natural_panel(empty_dest, empty_npp)),
    0L
  )
  expect_identical(
    nrow(whep:::.build_seminat_nat_panel(empty_dest, empty_npp)),
    0L
  )
  expect_identical(
    nrow(whep:::.crop_livestock_conn_panel(empty_dest)),
    0L
  )
  expect_identical(
    nrow(whep:::.olley_pakes_covariance(tibble::tibble(
      year = double(),
      w = double(),
      s = double()
    ))),
    0L
  )

  # Fast-path vs full-panel parity including zero-output and NA-origin edge rows
  dest_edge <- tibble::tribble(
    ~year, ~province_name, ~item, ~origin, ~destiny, ~mg_n,
    2000, "A", "Wheat", "Cropland", "population_food", 40,
    2000, "A", "Wheat", "Cropland", "livestock_rum", 10,
    2000, "A", "Wheat", "Synthetic", "Cropland", 80,
    2000, "A", "Barley", "Cropland", "population_food", 0,
    2000, "A", "Barley", "Synthetic", "Cropland", 25,
    2000, "A", "Wheat", NA_character_, NA_character_, 999
  )
  npp_edge <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse, ~Area_ygpit_ha,
    2000L, "A", "Wheat", "Cropland", 100,
    2000L, "A", "Barley", "Cropland", 50
  )
  cc_edge <- tibble::tribble(
    ~Name_biomass, ~Item,
    "Wheat", "Wheat",
    "Barley", "Barley"
  )
  nat_fast <- whep:::.build_cropland_national_panel(
    dest_edge,
    npp_edge,
    cc_edge
  )
  nat_full <- whep:::.build_cropland_destiny_panel(
    dest_edge,
    npp_edge,
    cc_edge
  ) |>
    whep:::.national_area_panel()
  expect_equal(nat_fast, nat_full)

  # Duplicate Name_biomass in codes_coefs triggers exact fallback
  cc_dup <- tibble::tribble(
    ~Name_biomass, ~Item,
    "Wheat", "Wheat",
    "Wheat", "Wheat_alt"
  )
  dest_pos <- dplyr::filter(
    dest_edge,
    .data$item == "Wheat",
    !is.na(.data$origin)
  )
  expect_equal(
    whep:::.build_cropland_national_panel(dest_pos, npp_edge, cc_dup),
    whep:::.build_cropland_destiny_panel(dest_pos, npp_edge, cc_dup) |>
      whep:::.national_area_panel()
  )
})

test_that("decomposition panel builders preserve caller DT immutability and restricted access", {
  dest_dt <- data.table::data.table(
    year = c(2000, 2000, 2000),
    province_name = c("A", "A", "A"),
    item = c("Wheat", "Wheat", "Wheat"),
    origin = c("Cropland", "Synthetic", "Livestock"),
    destiny = c("population_food", "Cropland", "Cropland"),
    mg_n = c(30, 60, 20)
  )
  npp_dt <- data.table::data.table(
    Year = 2000L,
    Province_name = "A",
    Name_biomass = "Wheat",
    LandUse = "Cropland",
    Area_ygpit_ha = 100
  )
  cc_dt <- data.table::data.table(Name_biomass = "Wheat", Item = "Wheat")
  d_snap <- data.table::copy(dest_dt)
  n_snap <- data.table::copy(npp_dt)
  c_snap <- data.table::copy(cc_dt)

  panel <- whep:::.build_cropland_destiny_panel(dest_dt, npp_dt, cc_dt)
  nat <- whep:::.build_cropland_national_panel(dest_dt, npp_dt, cc_dt)
  conn <- whep:::.crop_livestock_conn_panel(dest_dt)

  expect_identical(dest_dt, d_snap)
  expect_identical(npp_dt, n_snap)
  expect_identical(cc_dt, c_snap)
  expect_null(attr(panel, ".internal.selfref", exact = TRUE))
  expect_null(attr(nat, ".internal.selfref", exact = TRUE))
  expect_null(attr(conn, ".internal.selfref", exact = TRUE))

  dest_res <- whep::whep_carry_access(
    tibble::as_tibble(dest_dt),
    tibble::tibble(data_access = "restricted")
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.build_cropland_destiny_panel(dest_res, npp_dt, cc_dt)
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.build_cropland_national_panel(dest_res, npp_dt, cc_dt)
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep:::.crop_livestock_conn_panel(dest_res)),
    "restricted"
  )
})

# --- Helpers for end-to-end LMDI invariant tests ----------------------------

.expect_lmdi_invariants <- function(
  res,
  expected_deltas,
  expected_ratios = NULL,
  tol = 1e-8
) {
  for (p in names(expected_deltas)) {
    sub <- res[res$period == p, ]
    tgt <- sub[sub$component_type == "target", ]
    fac <- sub[sub$component_type == "factor", ]
    expect_equal(nrow(tgt), 1L)
    expect_equal(sum(fac$additive), tgt$additive, tolerance = tol)
    expect_equal(tgt$additive, expected_deltas[[p]], tolerance = tol)
    if (!is.null(expected_ratios) && !is.na(expected_ratios[[p]])) {
      expect_equal(
        prod(fac$multiplicative),
        tgt$multiplicative,
        tolerance = tol
      )
      expect_equal(tgt$multiplicative, expected_ratios[[p]], tolerance = tol)
      expect_equal(
        sum(fac$multiplicative_log),
        tgt$multiplicative_log,
        tolerance = tol
      )
      expect_equal(
        tgt$multiplicative_log,
        log(expected_ratios[[p]]),
        tolerance = tol
      )
    }
  }
}

.synth_terr_inputs <- function(years) {
  n <- length(years)
  idx <- seq_len(n)
  crop_in <- 100 + 25 * idx
  crop_out <- 40 + 6 * idx
  crop_area <- 100 + 10 * idx
  sn_in <- 50 + 8 * idx
  sn_out <- 15 + 2 * idx
  sn_area <- 200 + 5 * idx
  herd <- 100 + 20 * idx
  feed <- 120 + 30 * idx
  excr <- 60 + 15 * idx
  man_app <- 20 + 4 * idx
  urb_food <- crop_out
  urb_rec <- 10 + 1 * idx
  pop <- 10 + 2 * idx

  n_prov_destiny <- dplyr::bind_rows(
    tibble::tibble(
      year = years,
      province_name = "A",
      item = "Wheat",
      origin = "Synthetic",
      destiny = "Cropland",
      mg_n = crop_in - man_app - urb_rec
    ),
    tibble::tibble(
      year = years,
      province_name = "A",
      item = "Wheat",
      origin = "Cropland",
      destiny = "population_food",
      mg_n = crop_out
    ),
    tibble::tibble(
      year = years,
      province_name = "A",
      item = "Pasture",
      origin = "Deposition",
      destiny = "semi_natural_agroecosystems",
      mg_n = sn_in
    ),
    tibble::tibble(
      year = years,
      province_name = "A",
      item = "Pasture",
      origin = "semi_natural_agroecosystems",
      destiny = "livestock_rum",
      mg_n = sn_out
    ),
    tibble::tibble(
      year = years,
      province_name = "A",
      item = "Manure",
      origin = "Livestock",
      destiny = "Cropland",
      mg_n = man_app
    ),
    tibble::tibble(
      year = years,
      province_name = "A",
      item = "Urban",
      origin = "People",
      destiny = "Cropland",
      mg_n = urb_rec
    )
  )

  raw <- list(
    npp_ygpit = dplyr::bind_rows(
      tibble::tibble(
        Year = years,
        Province_name = "A",
        Name_biomass = "Wheat",
        LandUse = "Cropland",
        Area_ygpit_ha = crop_area
      ),
      tibble::tibble(
        Year = years,
        Province_name = "A",
        Name_biomass = "Pasture",
        LandUse = "Dehesa",
        Area_ygpit_ha = sn_area
      )
    ),
    codes_coefs = tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat"),
    intake_ygiac = tibble::tibble(
      Year = years,
      Province_name = "A",
      Livestock_cat = "Pigs",
      intake_MgN = feed
    ),
    n_excretion_ygs = tibble::tibble(
      Year = years,
      Province_name = "A",
      Livestock_cat = "Pigs",
      N_excr_MgN = excr
    ),
    stock_prod_ygps = tibble::tibble(
      Year = years,
      Province_name = "A",
      Livestock_cat = "Pigs",
      Item = "Meat",
      Stock_number = herd
    ),
    livestock_units = tibble::tribble(
      ~Livestock_cat, ~Lu_head, ~System,
      "Pigs",         0.5,      "monogastric"
    ),
    population_yg = tibble::tibble(
      Year = years,
      Province_name = "A",
      pop_mpeop_yg = pop
    )
  )

  list(
    n_prov_destiny = n_prov_destiny,
    raw = raw,
    totals = tibble::tibble(
      year = years,
      cropland = crop_in - crop_out,
      semi_natural = sn_in - sn_out,
      manure = excr - man_app,
      urban = urb_food - urb_rec,
      total = (crop_in - crop_out) +
        (sn_in - sn_out) +
        (excr - man_app) +
        (urb_food - urb_rec)
    )
  )
}

# --- End-to-end LMDI invariants: cropland, semi-natural, manure, urban ------

test_that("decompose_cropland_surplus satisfies additive, multiplicative, and chaining invariants", {
  dest <- tibble::tribble(
    ~year, ~province_name, ~item,   ~origin,     ~destiny,          ~mg_n,
    2000,  "A",            "Wheat", "Synthetic", "Cropland",        100,
    2000,  "A",            "Wheat", "Cropland",  "population_food", 40,
    2001,  "A",            "Wheat", "Synthetic", "Cropland",        200,
    2001,  "A",            "Wheat", "Cropland",  "population_food", 80,
    2002,  "A",            "Wheat", "Synthetic", "Cropland",        300,
    2002,  "A",            "Wheat", "Cropland",  "population_food", 90
  )
  npp <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse,   ~Area_ygpit_ha,
    2000,  "A",            "Wheat",       "Cropland", 100,
    2001,  "A",            "Wheat",       "Cropland", 200,
    2002,  "A",            "Wheat",       "Cropland", 200
  )
  cc <- tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat")

  res <- whep::decompose_cropland_surplus(dest, npp, cc)

  # Surpluses: 2000 -> 60, 2001 -> 120, 2002 -> 210.
  .expect_lmdi_invariants(
    res,
    expected_deltas = c("2000-2001" = 60, "2001-2002" = 90),
    expected_ratios = c("2000-2001" = 2, "2001-2002" = 210 / 120)
  )

  # 2000->2001 scales area, inputs, and surplus identically by 2x: Size only.
  p1 <- res[res$period == "2000-2001", ]
  expect_equal(p1$additive[p1$factor_label == "Size"], 60, tolerance = 1e-8)
  expect_equal(
    p1$multiplicative[p1$factor_label == "Size"],
    2,
    tolerance = 1e-8
  )
  expect_equal(
    p1$additive[p1$factor_label == "Intensity"],
    0,
    tolerance = 1e-8
  )
  expect_equal(
    p1$additive[p1$factor_label == "Inefficiency"],
    0,
    tolerance = 1e-8
  )

  # Chained transitions sum to overall delta and multiply to overall ratio.
  tgts <- res[res$component_type == "target", ]
  expect_equal(sum(tgts$additive), 210 - 60, tolerance = 1e-8)
  expect_equal(prod(tgts$multiplicative), 210 / 60, tolerance = 1e-8)
})

test_that("decompose_cropland_surplus handles by_period, zero/near-zero, sign changes, and missing periods", {
  # Four reference windows (with an out-of-window noise year 1900 dropped).
  yrs <- c(1860, 1870, 1900, 1925, 1935, 1960, 1970, 2013, 2023)
  syn <- .synth_terr_inputs(yrs)
  res_p <- whep::decompose_cropland_surplus(
    syn$n_prov_destiny,
    syn$raw$npp_ygpit,
    syn$raw$codes_coefs,
    by_period = TRUE
  )

  expect_setequal(
    unique(res_p$period),
    c("1860-1925", "1925-1960", "1960-2013", "1860-2013")
  )
  # Mean cropland surplus per window: indices (1,2), (4,5), (6,7), (8,9).
  m1 <- mean(syn$totals$cropland[c(1L, 2L)])
  m2 <- mean(syn$totals$cropland[c(4L, 5L)])
  m3 <- mean(syn$totals$cropland[c(6L, 7L)])
  m4 <- mean(syn$totals$cropland[c(8L, 9L)])
  .expect_lmdi_invariants(
    res_p,
    expected_deltas = c(
      "1860-1925" = m2 - m1,
      "1925-1960" = m3 - m2,
      "1960-2013" = m4 - m3,
      "1860-2013" = m4 - m1
    ),
    expected_ratios = c(
      "1860-1925" = m2 / m1,
      "1925-1960" = m3 / m2,
      "1960-2013" = m4 / m3,
      "1860-2013" = m4 / m1
    )
  )

  # Near-zero surplus (1e-4 -> 60) satisfies exact additive & multiplicative closure.
  cc <- tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat")
  npp_2 <- tibble::tribble(
    ~Year, ~Province_name, ~Name_biomass, ~LandUse,   ~Area_ygpit_ha,
    2000,  "A",            "Wheat",       "Cropland", 100,
    2001,  "A",            "Wheat",       "Cropland", 120
  )
  dest_tiny <- tibble::tribble(
    ~year, ~province_name, ~item,   ~origin,     ~destiny,          ~mg_n,
    2000,  "A",            "Wheat", "Synthetic", "Cropland",        100 + 1e-4,
    2000,  "A",            "Wheat", "Cropland",  "population_food", 100,
    2001,  "A",            "Wheat", "Synthetic", "Cropland",        120,
    2001,  "A",            "Wheat", "Cropland",  "population_food", 60
  )
  res_tiny <- whep::decompose_cropland_surplus(dest_tiny, npp_2, cc)
  .expect_lmdi_invariants(
    res_tiny,
    expected_deltas = c("2000-2001" = 60 - 1e-4),
    expected_ratios = c("2000-2001" = 60 / 1e-4),
    tol = 1e-6
  )

  # Exact zero start (0 -> 60) still closes additively under limit handling
  # and does not emit a false sign-change warning.
  dest_zero <- tibble::tribble(
    ~year, ~province_name, ~item,   ~origin,     ~destiny,          ~mg_n,
    2000,  "A",            "Wheat", "Synthetic", "Cropland",        100,
    2000,  "A",            "Wheat", "Cropland",  "population_food", 100,
    2001,  "A",            "Wheat", "Synthetic", "Cropland",        120,
    2001,  "A",            "Wheat", "Cropland",  "population_food", 60
  )
  expect_no_warning(
    res_zero <- whep::decompose_cropland_surplus(dest_zero, npp_2, cc)
  )
  .expect_lmdi_invariants(res_zero, expected_deltas = c("2000-2001" = 60))

  # Positive -> negative surplus triggers sign-change warning.
  dest_sign <- tibble::tribble(
    ~year, ~province_name, ~item,   ~origin,     ~destiny,          ~mg_n,
    2000,  "A",            "Wheat", "Synthetic", "Cropland",        100,
    2000,  "A",            "Wheat", "Cropland",  "population_food", 40,
    2001,  "A",            "Wheat", "Synthetic", "Cropland",        50,
    2001,  "A",            "Wheat", "Cropland",  "population_food", 80
  )
  suppressWarnings(
    expect_warning(
      whep::decompose_cropland_surplus(dest_sign, npp_2, cc),
      "sign changes"
    )
  )

  # Unmatched reference periods return 0-row tibble; single year aborts.
  syn_gap <- .synth_terr_inputs(c(1865, 1965))
  res_gap <- whep::decompose_cropland_surplus(
    syn_gap$n_prov_destiny,
    syn_gap$raw$npp_ygpit,
    syn_gap$raw$codes_coefs,
    by_period = TRUE
  )
  expect_equal(nrow(res_gap), 0L)

  syn_1y <- .synth_terr_inputs(2000)
  expect_error(
    whep::decompose_cropland_surplus(
      syn_1y$n_prov_destiny,
      syn_1y$raw$npp_ygpit,
      syn_1y$raw$codes_coefs
    ),
    "at least two periods"
  )
})

test_that("decompose_semi_natural_surplus satisfies LMDI invariants, mining warning, and fast-path parity", {
  dest <- tibble::tribble(
    ~year, ~province_name, ~origin,                       ~destiny,                      ~mg_n,
    2000,  "A",            "Deposition",                  "semi_natural_agroecosystems", 50,
    2000,  "A",            "semi_natural_agroecosystems", "livestock_rum",               15,
    2000,  "A",            "semi_natural_agroecosystems", "population_food_inedible",    5,
    2001,  "A",            "Deposition",                  "semi_natural_agroecosystems", 70,
    2001,  "A",            "semi_natural_agroecosystems", "livestock_rum",               20,
    2002,  "A",            "Deposition",                  "semi_natural_agroecosystems", 90,
    2002,  "A",            "semi_natural_agroecosystems", "livestock_rum",               30
  )
  npp <- tibble::tribble(
    ~year, ~province_name, ~landuse,            ~area_ygpit_ha,
    2000,  "A",            "Dehesa",            100,
    2000,  "A",            "Forest_high",       50,
    2000,  "A",            "Cropland",          999,
    2001,  "A",            "Pasture_Shrubland", 180,
    2002,  "A",            "Forest_low",        120,
    2002,  "A",            "Other",             80
  )

  # Fast-path vs full-panel parity (including lowercase column names).
  expect_equal(
    whep:::.build_seminat_nat_panel(dest, npp),
    whep:::.build_semi_natural_panel(dest, npp) |>
      whep:::.national_area_panel()
  )

  # Surpluses: 2000 -> 30, 2001 -> 50, 2002 -> 60.
  res <- whep::decompose_semi_natural_surplus(dest, npp)
  .expect_lmdi_invariants(
    res,
    expected_deltas = c("2000-2001" = 20, "2001-2002" = 10),
    expected_ratios = c("2000-2001" = 50 / 30, "2001-2002" = 60 / 50)
  )

  # Soil N mining (surplus flipping positive -> negative) emits sign warning.
  dest_mine <- tibble::tribble(
    ~year, ~province_name, ~origin,                       ~destiny,                      ~mg_n,
    2000,  "A",            "Deposition",                  "semi_natural_agroecosystems", 50,
    2000,  "A",            "semi_natural_agroecosystems", "livestock_rum",               20,
    2001,  "A",            "Deposition",                  "semi_natural_agroecosystems", 10,
    2001,  "A",            "semi_natural_agroecosystems", "livestock_rum",               40
  )
  suppressWarnings(
    expect_warning(
      whep::decompose_semi_natural_surplus(dest_mine, npp[npp$year <= 2001, ]),
      "sign changes"
    )
  )

  # by_period mode across all 4 reference windows.
  syn_p <- .synth_terr_inputs(c(1865, 1930, 1965, 2018))
  res_p <- whep::decompose_semi_natural_surplus(
    syn_p$n_prov_destiny,
    syn_p$raw$npp_ygpit,
    by_period = TRUE
  )
  sn <- syn_p$totals$semi_natural
  .expect_lmdi_invariants(
    res_p,
    expected_deltas = c(
      "1860-1925" = sn[2L] - sn[1L],
      "1925-1960" = sn[3L] - sn[2L],
      "1960-2013" = sn[4L] - sn[3L],
      "1860-2013" = sn[4L] - sn[1L]
    ),
    expected_ratios = c(
      "1860-1925" = sn[2L] / sn[1L],
      "1925-1960" = sn[3L] / sn[2L],
      "1960-2013" = sn[4L] / sn[3L],
      "1860-2013" = sn[4L] / sn[1L]
    )
  )
})

test_that("decompose_manure_losses satisfies 4-factor LMDI invariants, isolation, and edge cases", {
  # 2000 -> 2001 doubles herd, feed, excretion, and applied manure identically
  # so 100% of the loss delta belongs to Herd size.
  dest <- tibble::tribble(
    ~year, ~origin,     ~destiny,                      ~mg_n,
    2000,  "Livestock", "Cropland",                    20,
    2001,  "Livestock", "Cropland",                    40,
    2002,  "Livestock", "semi_natural_agroecosystems", 30
  )
  intake <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~intake_MgN,
    2000,  "A",            "Pigs",         100,
    2001,  "A",            "Pigs",         200,
    2002,  "A",            "Pigs",         240
  )
  excr <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
    2000,  "A",            "Pigs",         50,
    2001,  "A",            "Pigs",         100,
    2002,  "A",            "Pigs",         120
  )
  stock <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Item,  ~Stock_number,
    2000,  "A",            "Pigs",         "Meat", 100,
    2001,  "A",            "Pigs",         "Meat", 200,
    2002,  "A",            "Pigs",         "Meat", 200
  )
  lu <- tibble::tribble(
    ~Livestock_cat, ~Lu_head, ~System,
    "Pigs",         0.5,      "monogastric"
  )

  res <- whep::decompose_manure_losses(dest, intake, excr, stock, lu)

  # Losses: 2000 -> 30, 2001 -> 60, 2002 -> 90.
  .expect_lmdi_invariants(
    res,
    expected_deltas = c("2000-2001" = 30, "2001-2002" = 30),
    expected_ratios = c("2000-2001" = 2, "2001-2002" = 1.5)
  )
  p1 <- res[res$period == "2000-2001", ]
  expect_equal(
    p1$additive[p1$factor_label == "Herd size"],
    30,
    tolerance = 1e-8
  )
  expect_equal(
    p1$additive[p1$factor_label == "Feed intensity"],
    0,
    tolerance = 1e-8
  )
  expect_equal(
    p1$additive[p1$factor_label == "Excreted feed fraction"],
    0,
    tolerance = 1e-8
  )
  expect_equal(
    p1$additive[p1$factor_label == "Management loss fraction"],
    0,
    tolerance = 1e-8
  )

  # Zero applied manure -> loss_frac = 1 (all excreted N is lost).
  res_no_app <- whep::decompose_manure_losses(
    dest[0L, ],
    intake[seq_len(2L), ],
    excr[seq_len(2L), ],
    stock[seq_len(2L), ],
    lu
  )
  .expect_lmdi_invariants(
    res_no_app,
    expected_deltas = c("2000-2001" = 50),
    expected_ratios = c("2000-2001" = 2)
  )

  # applied > excr_total in year 2 flips loss negative and warns.
  dest_over <- tibble::tribble(
    ~year, ~origin,     ~destiny,   ~mg_n,
    2000,  "Livestock", "Cropland", 20,
    2001,  "Livestock", "Cropland", 150
  )
  suppressWarnings(
    expect_warning(
      whep::decompose_manure_losses(
        dest_over,
        intake[seq_len(2L), ],
        excr[seq_len(2L), ],
        stock[seq_len(2L), ],
        lu
      ),
      "sign changes"
    )
  )
})

test_that("decompose_urban_losses satisfies LMDI invariants, exclusions, and NULL population forward-fill", {
  dest <- tibble::tribble(
    ~year, ~province_name, ~origin,    ~destiny,                      ~mg_n,
    2000,  "A",            "Cropland", "population_food",             100,
    2000,  "A",            "Cropland", "population_food_inedible",    999,
    2000,  "A",            "Cropland", "population_other_uses",       999,
    2000,  "A",            "People",   "Cropland",                    20,
    2000,  "A",            "People",   "semi_natural_agroecosystems", 10,
    2001,  "A",            "Cropland", "population_food",             140,
    2001,  "A",            "People",   "Cropland",                    20,
    2002,  "A",            "Cropland", "population_food",             180,
    2002,  "A",            "People",   "Cropland",                    30
  )
  pop <- tibble::tribble(
    ~Year, ~Province_name, ~pop_mpeop_yg,
    2000,  "A",            10,
    2001,  "A",            12,
    2002,  "A",            15
  )

  # Losses: 2000 -> 70 (100 - 30), 2001 -> 120 (140 - 20), 2002 -> 150 (180 - 30).
  res <- whep::decompose_urban_losses(dest, pop)
  .expect_lmdi_invariants(
    res,
    expected_deltas = c("2000-2001" = 50, "2001-2002" = 30),
    expected_ratios = c("2000-2001" = 120 / 70, "2001-2002" = 150 / 120)
  )

  # population_yg = NULL loads via whep_read_file() and forward-fills to 2002.
  pop_short <- pop[pop$Year <= 2001, ]
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      expect_identical(alias, "population_yg")
      pop_short
    }
  )
  res_ff <- whep::decompose_urban_losses(dest, population_yg = NULL)
  .expect_lmdi_invariants(
    res_ff,
    expected_deltas = c("2000-2001" = 50, "2001-2002" = 30),
    expected_ratios = c("2000-2001" = 120 / 70, "2001-2002" = 150 / 120)
  )
  # Forward-filled population stays 12 in 2001->2002, so Population effect is 0.
  p2 <- res_ff[res_ff$period == "2001-2002", ]
  expect_equal(
    p2$additive[p2$factor_label == "Population"],
    0,
    tolerance = 1e-8
  )
})

# --- End-to-end territorial losses (yearly & by_period) ---------------------

test_that("decompose_terr_losses conserves totals across compartments and mechanisms offline", {
  syn <- .synth_terr_inputs(c(2000, 2001, 2002))

  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      cli::cli_abort("Unexpected pin read: {alias}")
    }
  )

  out <- whep::decompose_terr_losses(syn$n_prov_destiny, raw = syn$raw)
  expect_named(out, c("detail", "by_compartment", "by_mechanism"))
  expect_false(any(is.na(out$detail$mechanism)))

  # Cross-conservation at every t0: sum(by_compartment) == sum(by_mechanism).
  comp_yr <- out$by_compartment |>
    dplyr::summarise(
      c_sum = sum(contribution_mgn),
      cum_sum = sum(cumulative_mgn),
      .by = t0
    ) |>
    dplyr::arrange(t0)
  mech_yr <- out$by_mechanism |>
    dplyr::summarise(
      m_sum = sum(contribution_mgn),
      m_cum = sum(cumulative_mgn),
      .by = t0
    ) |>
    dplyr::arrange(t0)

  expect_equal(comp_yr$c_sum, mech_yr$m_sum, tolerance = 1e-8)
  expect_equal(comp_yr$cum_sum, mech_yr$m_cum, tolerance = 1e-8)

  # Final cumulative total matches exact observed 4-compartment delta.
  expected_total_delta <- syn$totals$total[3L] - syn$totals$total[1L]
  expect_equal(
    comp_yr$cum_sum[nrow(comp_yr)],
    expected_total_delta,
    tolerance = 1e-8
  )
})

test_that("decompose_terr_losses_periods conserves chained and total period transitions", {
  # One representative year per reference window plus an out-of-window noise
  # year (1900) dropped by .period_average_panel().
  yrs <- c(1865, 1900, 1930, 1965, 2018)
  syn <- .synth_terr_inputs(yrs)

  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      cli::cli_abort("Unexpected pin read: {alias}")
    }
  )

  out <- whep::decompose_terr_losses_periods(syn$n_prov_destiny, raw = syn$raw)
  expect_named(out, c("detail", "by_compartment", "by_mechanism"))

  expected_levels <- c(
    "1865-1930",
    "1930-1965",
    "1965-2018",
    "Total (1865-2018)"
  )
  expect_identical(levels(out$by_compartment$period), expected_levels)
  expect_identical(levels(out$by_mechanism$period), expected_levels)

  # Conservation per transition between by_compartment and by_mechanism.
  comp_p <- out$by_compartment |>
    dplyr::summarise(
      c_mgn = sum(contribution_mgn),
      c_yr = sum(contribution_per_yr_mgn),
      .by = period
    ) |>
    dplyr::arrange(period)
  mech_p <- out$by_mechanism |>
    dplyr::summarise(
      m_mgn = sum(contribution_mgn),
      m_yr = sum(contribution_per_yr_mgn),
      .by = period
    ) |>
    dplyr::arrange(period)

  expect_equal(comp_p$c_mgn, mech_p$m_mgn, tolerance = 1e-8)
  expect_equal(comp_p$c_yr, mech_p$m_yr, tolerance = 1e-8)

  # Chained transitions sum exactly to Total (1865-2018) per compartment.
  chained <- out$by_compartment |>
    dplyr::filter(period != "Total (1865-2018)") |>
    dplyr::summarise(chained_sum = sum(contribution_mgn), .by = compartment) |>
    dplyr::arrange(compartment)
  total_bar <- out$by_compartment |>
    dplyr::filter(period == "Total (1865-2018)") |>
    dplyr::arrange(compartment)
  expect_equal(
    chained$chained_sum,
    total_bar$contribution_mgn,
    tolerance = 1e-8
  )
  expect_equal(
    out$by_compartment$contribution_per_yr_mgn,
    out$by_compartment$contribution_mgn / out$by_compartment$period_years,
    tolerance = 1e-8
  )
})

# --- Supplementary diagnostics & example = TRUE paths -----------------------

test_that("decompose_specialization_cov satisfies Olley-Pakes identity and unit edge cases", {
  # Year 2000: Province A has larger area (80 ha) & higher surplus/ha (1.0) vs
  # B (20 ha, 0.25) -> positive covariance (specialization).
  # Year 2001: B has larger area (80 ha) & lower surplus/ha -> negative cov.
  dest <- tibble::tribble(
    ~year, ~province_name, ~item,   ~origin,     ~destiny,          ~mg_n,
    2000,  "A",            "Wheat", "Synthetic", "Cropland",        100,
    2000,  "A",            "Wheat", "Cropland",  "population_food", 20,
    2000,  "B",            "Wheat", "Synthetic", "Cropland",        15,
    2000,  "B",            "Wheat", "Cropland",  "livestock_rum",   10,
    2000,  "A",            "Man",   "Livestock", "Cropland",        10,
    2001,  "A",            "Wheat", "Synthetic", "Cropland",        40,
    2001,  "A",            "Wheat", "Cropland",  "population_food", 10,
    2001,  "B",            "Wheat", "Synthetic", "Cropland",        30,
    2001,  "B",            "Wheat", "Cropland",  "livestock_rum",   10,
    2001,  "A",            "Man",   "Livestock", "Cropland",        10
  )
  raw <- list(
    npp_ygpit = tibble::tribble(
      ~Year, ~Province_name, ~Name_biomass, ~LandUse,   ~Area_ygpit_ha,
      2000,  "A",            "Wheat",       "Cropland", 80,
      2000,  "B",            "Wheat",       "Cropland", 20,
      2001,  "A",            "Wheat",       "Cropland", 20,
      2001,  "B",            "Wheat",       "Cropland", 80
    ),
    codes_coefs = tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat"),
    intake_ygiac = tibble::tribble(
      ~Year, ~Province_name, ~Livestock_cat, ~intake_MgN,
      2000,  "A",            "Pigs",         100,
      2000,  "A",            "Cattle",       100,
      2001,  "A",            "Pigs",         100,
      2001,  "A",            "Cattle",       100
    ),
    n_excretion_ygs = tibble::tribble(
      ~Year, ~Province_name, ~Livestock_cat, ~N_excr_MgN,
      2000,  "A",            "Pigs",         80,
      2000,  "A",            "Cattle",       20,
      2001,  "A",            "Pigs",         80,
      2001,  "A",            "Cattle",       20
    ),
    stock_prod_ygps = tibble::tribble(
      ~Year, ~Province_name, ~Livestock_cat, ~Item,  ~Stock_number,
      2000,  "A",            "Pigs",         "Meat", 200,
      2000,  "A",            "Cattle",       "Meat", 50,
      2001,  "A",            "Pigs",         "Meat", 50,
      2001,  "A",            "Cattle",       "Meat", 200
    ),
    livestock_units = tibble::tribble(
      ~Livestock_cat, ~Lu_head, ~System,
      "Pigs",         0.5,      "monogastric",
      "Cattle",       1.0,      "ruminant"
    )
  )

  out <- whep::decompose_specialization_cov(dest, raw = raw)
  expect_named(
    out,
    c("cropland_province", "cropland_destiny", "livestock_species")
  )
  expect_gt(
    out$cropland_province$covariance[out$cropland_province$year == 2000],
    0
  )
  expect_lt(
    out$cropland_province$covariance[out$cropland_province$year == 2001],
    0
  )

  # Exact Olley-Pakes identity: sum(w * s) == mean(s) + covariance.
  units <- tibble::tribble(
    ~year, ~w,   ~s,
    2000,  0.7,  12,
    2000,  0.2,  5,
    2000,  0.1,  1,
    2001,  0.5,  8,
    2001,  0.5,  8
  )
  cov_out <- whep:::.olley_pakes_covariance(units)
  expect_equal(
    sum(units$w[units$year == 2000] * units$s[units$year == 2000]),
    mean(units$s[units$year == 2000]) + cov_out$covariance[1L],
    tolerance = 1e-12
  )
  expect_equal(cov_out$covariance[2L], 0)

  # Empty & zero-denominator guards + caller DT immutability.
  empty_crop <- tibble::tibble(
    year = double(),
    province_name = character(),
    area = double(),
    surplus = double(),
    total_area = double()
  )
  expect_equal(
    nrow(whep:::.cropland_area_surplus_units(empty_crop, "province_name")),
    0L
  )
  zero_crop <- tibble::tribble(
    ~year, ~province_name, ~area, ~surplus, ~total_area,
    2000,  "A",            0,     10,       0
  )
  zc <- whep:::.cropland_area_surplus_units(zero_crop, "province_name")
  expect_equal(zc$w, 0)
  expect_equal(zc$s, 0)

  mp_dt <- data.table::data.table(
    year = 2000,
    livestock_cat = "Pigs",
    herd_lu = 0,
    loss = 5,
    herd_total = 0
  )
  mp_snap <- data.table::copy(mp_dt)
  mu <- whep:::.manure_species_units(mp_dt)
  expect_identical(mp_dt, mp_snap)
  expect_equal(mu$w, 0)
  expect_equal(mu$s, 0)
})

test_that("decompose_crop_livestock_conn and decompose_destiny_mix handle edge flows", {
  # Province A has feed + land; B has feed only; C has land only.
  dest_cl <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,         ~mg_n,
    2000,  "A",            "Cropland",  "livestock_rum",  60,
    2000,  "A",            "Outside",   "livestock_mono", 40,
    2000,  "A",            "Livestock", "Cropland",       30,
    2000,  "A",            "Synthetic", "Cropland",       70,
    2000,  "B",            "Outside",   "livestock_rum",  50,
    2000,  "C",            "Livestock", "Cropland",       100
  )

  cl <- whep::decompose_crop_livestock_conn(dest_cl)
  expect_named(cl, c("by_province", "national"))
  expect_equal(nrow(cl$by_province), 3L)
  expect_true(is.na(cl$by_province$recycling_ratio[
    cl$by_province$province_name == "B"
  ]))
  expect_true(is.na(cl$by_province$self_sufficiency[
    cl$by_province$province_name == "C"
  ]))
  # Unweighted national averages ignore NA: ss = mean(0.6, 0) = 0.3, rr = mean(0.3, 1) = 0.65
  expect_equal(cl$national$self_sufficiency, 0.3)
  expect_equal(cl$national$recycling_ratio, 0.65)

  # Destiny mix shares sum to 1 per year and include inedible food & aquaculture.
  nat_dest <- tibble::tribble(
    ~year, ~province_name, ~item,    ~origin,     ~destiny,                   ~mg_n,
    2000,  "Spain",        "Wheat",  "Cropland",  "population_food",          40,
    2000,  "Spain",        "Wheat",  "Cropland",  "population_food_inedible", 10,
    2000,  "Spain",        "Barley", "Cropland",  "livestock_rum",            20,
    2000,  "Spain",        "Soy",    "Cropland",  "aquaculture",              10,
    2000,  "Spain",        "Olive",  "Cropland",  "export",                   15,
    2000,  "Spain",        "Cotton", "Cropland",  "population_other_uses",    5,
    2000,  "Spain",        "Pork",   "Livestock", "population_food",          999
  )
  mix <- whep::decompose_destiny_mix(nat_dest)
  expect_equal(sum(mix$share), 1)
  expect_equal(mix$share[mix$destiny_grp == "domestic_food"], 0.50)
  expect_equal(mix$share[mix$destiny_grp == "feed"], 0.30)
  expect_equal(mix$share[mix$destiny_grp == "exported"], 0.15)
  expect_equal(mix$share[mix$destiny_grp == "non_food"], 0.05)

  mix_empty <- whep::decompose_destiny_mix(nat_dest[
    nat_dest$origin == "Livestock",
  ])
  expect_equal(nrow(mix_empty), 0L)
})

test_that("all 9 decompose_* example = TRUE paths run offline with expected shapes", {
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      cli::cli_abort("Unexpected pin read: {alias}")
    }
  )

  for (fn in list(
    whep::decompose_cropland_surplus,
    whep::decompose_semi_natural_surplus,
    whep::decompose_manure_losses,
    whep::decompose_urban_losses
  )) {
    res <- fn(example = TRUE)
    expect_s3_class(res, "tbl_df")
    expect_gt(nrow(res), 0L)
    expect_true(all(c("period", "factor_label", "additive") %in% names(res)))
  }

  terr <- whep::decompose_terr_losses(example = TRUE)
  expect_named(terr, c("detail", "by_compartment", "by_mechanism"))
  terr_p <- whep::decompose_terr_losses_periods(example = TRUE)
  expect_named(terr_p, c("detail", "by_compartment", "by_mechanism"))
  spec <- whep::decompose_specialization_cov(example = TRUE)
  expect_named(
    spec,
    c("cropland_province", "cropland_destiny", "livestock_species")
  )
  conn <- whep::decompose_crop_livestock_conn(example = TRUE)
  expect_named(conn, c("by_province", "national"))
  dmix <- whep::decompose_destiny_mix(example = TRUE)
  expect_true(all(
    c("year", "destiny_grp", "output_mg", "share") %in% names(dmix)
  ))
})

# --- Internal grouping, rolling, loader, warning, and palette helpers -------

test_that("internal fast grouping and loader helpers handle edge cases", {
  df <- tibble::tibble(Year = 2000, Mg_N = 10)
  expect_identical(whep:::.dc_col_ci(df, "year"), "Year")
  expect_null(whep:::.dc_col_ci(df, "missing_col"))

  expect_equal(whep:::.dc_match(c("b", "a"), c("a", "b")), c(2L, 1L))
  expect_equal(whep:::.dc_match(c(20, 10), c(10, 20)), c(2L, 1L))
  expect_equal(whep:::.dc_in(c("a", "z"), c("a", "b")), c(TRUE, FALSE))
  expect_equal(whep:::.dc_in(c(1, 3), c(1, 2)), c(TRUE, FALSE))

  expect_equal(
    whep:::.dc_sum_by_year(double(), double()),
    list(year = double(), value = double())
  )
  sy <- whep:::.dc_sum_by_year(c(2005, 2000, 2005), c(10, 4, NA_real_))
  expect_equal(sy$year, c(2005, 2000))
  expect_equal(sy$value, c(10, 4))

  # .dc_sum_by: 1-key empty, 1-key multi-val, and multi-key multi-val.
  sb0 <- whep:::.dc_sum_by(
    list(k = character()),
    list(a = double(), b = double())
  )
  expect_equal(lengths(sb0), c(k = 0L, a = 0L, b = 0L))

  sb1 <- whep:::.dc_sum_by(
    list(k = c("x", "y", "x")),
    list(a = c(1, 2, 3), b = c(10, 20, 30))
  )
  expect_equal(sb1$k, c("x", "y"))
  expect_equal(sb1$a, c(4, 2))
  expect_equal(sb1$b, c(40, 20))

  # .default_raw_inputs loads only missing/NULL keys and never touches supplied.
  loaded <- new.env(parent = emptyenv())
  loaded$keys <- character()
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      loaded$keys <- c(loaded$keys, alias)
      tibble::tibble(src = alias)
    }
  )
  raw_out <- whep:::.default_raw_inputs(
    list(npp_ygpit = tibble::tibble(x = 1), codes_coefs = NULL),
    keys = c("npp_ygpit", "codes_coefs")
  )
  expect_identical(loaded$keys, "codes_coefs")
  expect_equal(raw_out$npp_ygpit$x, 1)
  expect_identical(raw_out$codes_coefs$src, "codes_coefs")
})

test_that(".warn_if_sign_change isolates groups and .add_rolling_mean pads edges per group", {
  # Opposite signs across DIFFERENT groups must not warn.
  panel_ok <- tibble::tribble(
    ~year, ~grp, ~val,
    2000,  "A",  10,
    2001,  "A",  20,
    2000,  "B",  -5,
    2001,  "B",  -8
  )
  expect_no_warning(whep:::.warn_if_sign_change(
    panel_ok,
    val,
    "grp",
    "Grouped"
  ))

  panel_flip <- tibble::tribble(
    ~year, ~grp, ~val,
    2000,  "A",  10,
    2001,  "A",  -2,
    2000,  "B",  -5,
    2001,  "B",  -8
  )
  expect_warning(
    whep:::.warn_if_sign_change(panel_flip, val, "grp", "Grouped"),
    "sign changes"
  )

  # Rolling mean computes exact centered mean per group and NA-pads edges.
  roll_df <- tibble::tribble(
    ~t0,  ~grp, ~contribution_mgn,
    2000, "A",  10,
    2001, "A",  20,
    2002, "A",  30,
    2003, "A",  40,
    2000, "B",  100,
    2001, "B",  200
  )
  rolled <- whep:::.add_rolling_mean(roll_df, "grp", window = 3)
  ra <- rolled[rolled$grp == "A", ]
  rb <- rolled[rolled$grp == "B", ]
  expect_equal(ra$rolling_mgn, c(NA_real_, 20, 30, NA_real_))
  expect_true(all(is.na(rb$rolling_mgn)))
})

test_that("empty, zero, and duplicate-key branches in panel helpers behave cleanly", {
  # Empty & duplicate livestock_units cartesian path in .national_livestock_lu
  lu_empty <- whep:::.national_livestock_lu(
    tibble::tibble(
      Year = double(),
      Province_name = character(),
      Livestock_cat = character(),
      Stock_number = double()
    ),
    tibble::tibble(Livestock_cat = character(), Lu_head = double())
  )
  expect_equal(nrow(lu_empty), 0L)

  stock_dup <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~Stock_number,
    2000,  "A",            "Pigs",         100,
    2000,  "A",            "Pets",         50,
    2000,  "A",            NA_character_,  50
  )
  lu_dup <- tibble::tribble(
    ~Livestock_cat, ~Lu_head,
    "Pigs",         0.3,
    "Pigs",         0.5
  )
  lu_out <- whep:::.national_livestock_lu(stock_dup, lu_dup)
  expect_equal(sort(lu_out$herd_lu), c(30, 50))

  # Empty paths for feed, excretion, manure applied, national manure, urban
  expect_equal(
    nrow(whep:::.national_feed_n(tibble::tibble(
      Year = 2000,
      Livestock_cat = "Pets",
      intake_MgN = 10
    ))),
    0L
  )
  expect_equal(
    nrow(whep:::.national_excretion_n(tibble::tibble(
      Year = 2000,
      Livestock_cat = "Pets",
      N_excr_MgN = 10
    ))),
    0L
  )
  expect_equal(
    nrow(whep:::.national_manure_applied(tibble::tibble(
      year = 2000,
      origin = "Synthetic",
      destiny = "Cropland",
      mg_n = 10
    ))),
    0L
  )
  expect_equal(
    nrow(whep:::.national_manure_panel(tibble::tibble(
      year = double(),
      herd_total = double(),
      feed_n = double(),
      excr_total = double(),
      loss_frac = double()
    ))),
    0L
  )

  # Zero-total item shares -> 0; empty shares/inputs/area/allocation
  zero_sh <- whep:::.crop_item_destiny_shares(tibble::tribble(
    ~year, ~province_name, ~item,   ~destiny_grp,   ~output_mg,
    2000,  "A",            "Wheat", "domestic_food", 0
  ))
  expect_equal(zero_sh$share, 0)
  expect_equal(nrow(whep:::.crop_item_destiny_shares(zero_sh[0L, ])), 0L)
  expect_equal(
    nrow(whep:::.allocate_by_destiny_share(
      tibble::tibble(
        year = double(),
        province_name = character(),
        item = character(),
        input_mg = double()
      ),
      zero_sh[0L, ],
      "input_mg"
    )),
    0L
  )
  expect_equal(
    nrow(whep:::.crop_item_area(
      tibble::tibble(
        Year = 2000,
        Province_name = "A",
        Name_biomass = "Pasture",
        LandUse = "Dehesa",
        Area_ygpit_ha = 10
      ),
      tibble::tribble(~Name_biomass, ~Item, "Wheat", "Wheat")
    )),
    0L
  )

  # Urban panel with empty inputs and population == 0 -> excr_pc = 0
  urb_empty <- whep:::.build_urban_panel(
    tibble::tibble(
      year = double(),
      origin = character(),
      destiny = character(),
      mg_n = double()
    ),
    tibble::tibble(Year = double(), pop_mpeop_yg = double())
  )
  expect_equal(nrow(urb_empty), 0L)

  urb_zpop <- whep:::.build_urban_panel(
    tibble::tribble(
      ~year, ~origin,    ~destiny,          ~mg_n,
      2000,  "Cropland", "population_food", 50
    ),
    tibble::tribble(~Year, ~pop_mpeop_yg, 2000, 0)
  )
  expect_equal(urb_zpop$excr_pc, 0)
  expect_equal(urb_zpop$loss_frac, 1)
  expect_equal(urb_zpop$loss, 50)
})

test_that("palette, label, and caption helpers are complete and internally consistent", {
  lookup <- whep:::.decomp_mechanism_lookup()
  fac_cols <- whep:::.factor_label_colors()
  comp_cols <- whep:::.compartment_typology_colors()
  mech_cols <- whep:::.mechanism_colors()
  spec_cols <- whep:::.specialization_colors()
  dmix_cols <- whep:::.destiny_mix_colors()
  dmix_labs <- whep:::.destiny_mix_labels()
  comp_labs <- whep:::.compartment_display_labels()
  comp_tits <- whep:::.compartment_panel_titles()

  # Every factor in mechanism lookup has a unique hex color.
  expect_true(all(lookup$factor_label %in% names(fac_cols)))
  expect_equal(length(unique(fac_cols)), length(fac_cols))
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", fac_cols)))

  # Mechanism colors do not collide with compartment colors.
  expect_length(intersect(unname(comp_cols), unname(mech_cols)), 0L)
  expect_setequal(names(comp_cols), names(comp_labs))
  expect_setequal(names(comp_cols), names(comp_tits))
  expect_setequal(names(dmix_cols), names(dmix_labs))
  expect_length(spec_cols, 3L)

  expect_match(whep:::.period_caption(), "1860-1870")
  expect_match(whep:::.rolling_caption(7), "7-year centered rolling mean")
})

# --- All 14 exported plotting functions & plot helpers ----------------------

test_that("all 10 non-patchwork decomposition plot functions build valid ggplots", {
  skip_if_not_installed("ggplot2")

  roll_d <- list(
    by_compartment = tibble::tribble(
      ~t0,  ~compartment, ~contribution_mgn, ~cumulative_mgn,
      1861, "cropland",   12000,             12000,
      1862, "cropland",   8000,              20000,
      1863, "cropland",   9000,              29000,
      1864, "cropland",   11000,             40000,
      1865, "cropland",   7000,              47000
    ),
    by_mechanism = tibble::tribble(
      ~t0,  ~mechanism, ~contribution_mgn, ~cumulative_mgn,
      1861, "Size",     9000,              9000,
      1862, "Size",     5000,              14000,
      1863, "Size",     6000,              20000,
      1864, "Size",     8000,              28000,
      1865, "Size",     4000,              32000
    )
  )
  per_d <- .periods_decomp_fixture()
  lmdi_r <- tibble::tribble(
    ~period,     ~factor_label, ~component_type, ~additive,
    "1861-1862", "N surplus",   "target",        20000,
    "1861-1862", "Size",        "factor",        9000,
    "1862-1863", "N surplus",   "target",        10000,
    "1862-1863", "Size",        "factor",        5000,
    "1863-1864", "N surplus",   "target",        12000,
    "1863-1864", "Size",        "factor",        6000,
    "1864-1865", "N surplus",   "target",        14000,
    "1864-1865", "Size",        "factor",        7000,
    "1865-1866", "N surplus",   "target",        16000,
    "1865-1866", "Size",        "factor",        8000
  )

  # All two-plot list builders
  for (res in list(
    whep::plot_loss_decomp(roll_d),
    whep::plot_loss_decomp_yearly(roll_d),
    whep::plot_loss_decomp_rolling(roll_d, window = 1),
    whep::plot_loss_decomp_periods(per_d)
  )) {
    expect_named(res, c("by_compartment", "by_mechanism"))
    for (p in res) {
      expect_s3_class(p, "ggplot")
      expect_no_error(ggplot2::ggplot_build(p))
    }
  }
  # Window = 3 rolling plot builds cleanly (edge rows NA-padded by zoo::rollmean).
  roll_w3 <- whep::plot_loss_decomp_rolling(roll_d, window = 3)
  expect_match(roll_w3$by_compartment$labels$caption, "3-year")
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(
    roll_w3$by_compartment
  )))

  # Single-plot supplementary diagnostics
  p_spec <- whep::plot_specialization_cov(list(
    cropland_province = tibble::tribble(~year, ~covariance, 1960, -0.02, 2000, 0.1),
    livestock_species = tibble::tribble(~year, ~covariance, 1960, 0.01, 2000, 0.2)
  ))
  p_conn <- whep::plot_crop_livestock_conn(list(
    national = tibble::tribble(
      ~year, ~self_sufficiency, ~recycling_ratio,
      1960,  0.9,               0.6,
      2000,  0.5,               0.3
    )
  ))
  p_dmix <- whep::plot_destiny_mix(tibble::tribble(
    ~year, ~destiny_grp,    ~share,
    1960,  "domestic_food", 0.55,
    1960,  "feed",          0.30,
    1960,  "exported",      0.10,
    1960,  "non_food",      0.05,
    2000,  "domestic_food", 0.35,
    2000,  "feed",          0.45,
    2000,  "exported",      0.15,
    2000,  "non_food",      0.05
  ))
  for (p in list(p_spec, p_conn, p_dmix)) {
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
  }

  # Four-compartment list builders (auto-titled from target label)
  for (res in list(
    whep::plot_compart_factor(lmdi_r, lmdi_r, lmdi_r, lmdi_r),
    whep::plot_compart_factor_yearly(lmdi_r, lmdi_r, lmdi_r, lmdi_r),
    whep::plot_compart_factor_roll(lmdi_r, lmdi_r, lmdi_r, lmdi_r, window = 1)
  )) {
    expect_named(res, c("cropland", "semi_natural", "manure", "urban"))
    for (p in res) {
      expect_s3_class(p, "ggplot")
      expect_identical(p$labels$title, "N surplus")
      expect_no_error(ggplot2::ggplot_build(p))
    }
  }
})

test_that("patchwork period/rolling panels render cleanly and share pair y-limits", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  # Real calculate_lmdi() period strings so .relabel_period_transitions() maps
  # cleanly without NA bars.
  lmdi_per <- tibble::tribble(
    ~period,     ~period_years, ~factor_label, ~component_type, ~additive,
    "1860-1925", 65,            "Size",        "factor",        6500,
    "1860-1925", 65,            "Intensity",   "factor",        3250,
    "1860-1925", 65,            "Inefficiency", "factor",       -1300,
    "1925-1960", 35,            "Size",        "factor",        3500,
    "1925-1960", 35,            "Intensity",   "factor",        7000,
    "1960-2013", 53,            "Size",        "factor",        5300,
    "1860-2013", 153,           "Size",        "factor",        15300
  )
  relabeled <- whep:::.compart_period_factor_data(lmdi_per)
  expect_false(any(is.na(relabeled$period)))
  expect_identical(
    levels(relabeled$period),
    c("1865-1930", "1930-1965", "1965-2018", "Total (1865-2018)")
  )

  # .stacked_bar_range edge cases: all positive, all negative, empty.
  pos_df <- tibble::tribble(~p, ~v, "a", 2000, "a", 3000)
  neg_df <- tibble::tribble(~p, ~v, "a", -1000, "a", -2000)
  emp_df <- tibble::tibble(p = character(), v = double())
  expect_equal(whep:::.stacked_bar_range(list(pos_df), "v", "p"), c(0, 5))
  expect_equal(whep:::.stacked_bar_range(list(neg_df), "v", "p"), c(-3, 0))
  expect_equal(whep:::.stacked_bar_range(list(emp_df), "v", "p"), c(0, 0))

  # Render all 4 patchwork panels to a null PDF device without warnings/errors.
  lmdi_roll <- .rolling_lmdi_fixture()
  withr::local_pdf(NULL)
  for (panel in list(
    whep::plot_loss_decomp_rolling_panel(.rolling_decomp_fixture(), window = 1),
    whep::plot_loss_decomp_periods_panel(.periods_decomp_fixture()),
    whep::plot_compart_factor_roll_panel(
      lmdi_roll,
      lmdi_roll,
      lmdi_roll,
      lmdi_roll,
      window = 1
    ),
    whep::plot_compart_factor_periods(lmdi_per, lmdi_per, lmdi_per, lmdi_per)
  )) {
    expect_s3_class(panel, "patchwork")
    expect_no_error(print(panel))
  }
})

# --- Regression tests: empty periods, zero-touch signs, idempotent labels ----

test_that("decompose_terr_losses_periods returns typed 0-row outputs when no period pairs match", {
  # Only 1865 (window 1860) and 1965 (window 1960): no pair in
  # .reference_period_pairs() matches, so every compartment yields 0 rows.
  syn_gap <- .synth_terr_inputs(c(1865, 1965))

  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      cli::cli_abort("Unexpected pin read: {alias}")
    }
  )

  out <- whep::decompose_terr_losses_periods(
    syn_gap$n_prov_destiny,
    raw = syn_gap$raw
  )

  expect_named(out, c("detail", "by_compartment", "by_mechanism"))
  expect_equal(nrow(out$detail), 0L)
  expect_equal(nrow(out$by_compartment), 0L)
  expect_equal(nrow(out$by_mechanism), 0L)

  expect_true(all(
    c(
      "period",
      "period_years",
      "factor_label",
      "component_type",
      "additive",
      "compartment",
      "mechanism"
    ) %in%
      names(out$detail)
  ))
  expect_named(
    out$by_compartment,
    c(
      "period",
      "compartment",
      "contribution_mgn",
      "period_years",
      "contribution_per_yr_mgn"
    )
  )
  expect_named(
    out$by_mechanism,
    c(
      "period",
      "mechanism",
      "contribution_mgn",
      "period_years",
      "contribution_per_yr_mgn"
    )
  )
  expected_levels <- c(
    "1865-1930",
    "1930-1965",
    "1965-2018",
    "Total (1865-2018)"
  )
  expect_identical(levels(out$by_compartment$period), expected_levels)
  expect_identical(levels(out$by_mechanism$period), expected_levels)

  # Direct .tag_mechanism() on a 0-row untyped tibble also returns typed schema.
  tagged0 <- whep:::.tag_mechanism(tibble::tibble(compartment = character()))
  expect_equal(nrow(tagged0), 0L)
  expect_true(all(
    c("factor_label", "component_type", "compartment", "mechanism") %in%
      names(tagged0)
  ))

  # Out-of-window years (0 rows after .period_average_panel()) also succeed.
  syn_out <- .synth_terr_inputs(c(1900, 1910))
  out_empty <- whep::decompose_terr_losses_periods(
    syn_out$n_prov_destiny,
    raw = syn_out$raw
  )
  expect_equal(nrow(out_empty$detail), 0L)
  expect_equal(nrow(out_empty$by_compartment), 0L)
  expect_equal(nrow(out_empty$by_mechanism), 0L)
})

test_that(".warn_if_sign_change ignores zero-touch transitions and catches zero-crossing flips", {
  # Non-negative or non-positive series touching 0 must not warn.
  no_warn_cases <- list(
    tibble::tribble(~year, ~v, 2000, 0, 2001, 60),
    tibble::tribble(~year, ~v, 2000, 60, 2001, 0),
    tibble::tribble(~year, ~v, 2000, 10, 2001, 0, 2002, 20),
    tibble::tribble(~year, ~v, 2000, 0, 2001, -60),
    tibble::tribble(~year, ~v, 2000, -60, 2001, 0),
    tibble::tribble(~year, ~v, 2000, -10, 2001, 0, 2002, -20),
    tibble::tribble(~year, ~v, 2000, 0, 2001, 0)
  )
  for (df in no_warn_cases) {
    expect_no_warning(
      whep:::.warn_if_sign_change(df, v, character(0), "Zero touch")
    )
  }

  # True sign changes across intermediate zeros must still warn (count = 1).
  cross_neg_pos <- tibble::tribble(~year, ~v, 2000, -5, 2001, 0, 2002, 5)
  expect_warning(
    whep:::.warn_if_sign_change(cross_neg_pos, v, character(0), "Cross"),
    "1 year cell"
  )

  cross_multi_zero <- tibble::tribble(
    ~year, ~v,
    2000,  5,
    2001,  0,
    2002,  0,
    2003,  -5
  )
  expect_warning(
    whep:::.warn_if_sign_change(cross_multi_zero, v, character(0), "Cross"),
    "1 year cell"
  )

  # Grouped panel: zero-touch group stays quiet while zero-crossing group warns.
  grouped <- tibble::tribble(
    ~year, ~grp, ~v,
    2000,  "A",  0,
    2001,  "A",  60,
    2000,  "B",  -5,
    2001,  "B",  0,
    2002,  "B",  5
  )
  expect_warning(
    whep:::.warn_if_sign_change(grouped, v, "grp", "Grouped"),
    "1 year cell"
  )
})

test_that(".relabel_period_transitions is idempotent and plot_compart_factor_periods preserves relabeled periods", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  expected_levels <- c(
    "1865-1930",
    "1930-1965",
    "1965-2018",
    "Total (1865-2018)"
  )

  # Applying .relabel_period_transitions() twice is strictly idempotent.
  raw_df <- tibble::tribble(
    ~period,     ~value,
    "1860-1925", 1,
    "1925-1960", 2,
    "1960-2013", 3,
    "1860-2013", 4
  )
  once <- whep:::.relabel_period_transitions(raw_df)
  twice <- whep:::.relabel_period_transitions(once)
  expect_identical(twice, once)

  # Already-relabeled character labels (as in plot_compart_factor_periods()
  # @examples) stay non-NA with canonical levels.
  already_df <- tibble::tribble(
    ~period,     ~value,
    "1865-1930", 1,
    "1930-1965", 2
  )
  rel_already <- whep:::.relabel_period_transitions(already_df)
  expect_false(any(is.na(rel_already$period)))
  expect_identical(
    as.character(rel_already$period),
    c("1865-1930", "1930-1965")
  )
  expect_identical(levels(rel_already$period), expected_levels)

  # Non-canonical factor level order is resolved by label, not integer code.
  fac_df <- tibble::tibble(
    period = factor("1965-2018", levels = c("1965-2018", "1865-1930"))
  )
  rel_fac <- whep:::.relabel_period_transitions(fac_df)
  expect_identical(as.character(rel_fac$period), "1965-2018")
  expect_identical(levels(rel_fac$period), expected_levels)

  # Unknown period strings stay intact; true NA stays NA.
  custom_df <- tibble::tribble(
    ~period,     ~value,
    "1860-1925", 1,
    "1900-1950", 2,
    NA_character_, 3
  )
  rel_custom <- whep:::.relabel_period_transitions(custom_df)
  expect_identical(
    as.character(rel_custom$period),
    c("1865-1930", "1900-1950", NA_character_)
  )
  expect_identical(
    levels(rel_custom$period),
    c(expected_levels, "1900-1950")
  )

  # plot_compart_factor_periods() with already-relabeled periods (matching
  # @examples) produces non-NA x-axis periods on every compartment panel.
  lmdi_ex <- .periods_lmdi_fixture()
  panel <- whep::plot_compart_factor_periods(lmdi_ex, lmdi_ex, lmdi_ex, lmdi_ex)
  expect_s3_class(panel, "patchwork")
  for (i in seq_len(4L)) {
    sub_periods <- panel[[i]]$data$period
    expect_false(any(is.na(sub_periods)))
    expect_setequal(
      as.character(unique(sub_periods)),
      c("1865-1930", "1930-1965")
    )
  }
  withr::local_pdf(NULL)
  expect_no_error(print(panel))
})
