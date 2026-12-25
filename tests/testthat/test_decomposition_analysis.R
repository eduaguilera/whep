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
