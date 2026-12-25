# Tests for input_output_plots.R functions
testthat::local_edition(3)


.fixture_nat_destiny <- function() {
  tibble::tribble(
    ~Year, ~Province_name, ~Item, ~Origin, ~Destiny, ~MgN,
    2000, "Spain", "Wheat and products", "Synthetic", "Cropland", 800,
    2000, "Spain", "Wheat and products", "Fixation", "Cropland", 200,
    2000, "Spain", "Wheat and products", "Cropland", "population_food", 300,
    2000, "Spain", "Straw", "Cropland", "livestock_rum", 100,
    2000, "Spain", "Bovine Meat", "Livestock", "population_food", 50,
    2000, "Spain", "Wheat and products", "Cropland", "livestock_rum", 120,
    2000, "Spain", "Bovine Meat", "Outside", "population_food", 30,
    2000, "Spain", "Wheat and products", "Outside", "livestock_mono", 40,
    2000, "Spain", "Wheat and products", "Cropland", "export", 60
  )
}


# .surplus_from_totals ---------------------------------------------------------

test_that(".surplus_from_totals clamps to zero when positive_only is TRUE", {
  inputs <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "A", 100
  )
  outputs <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "B", 250
  )

  clamped <- .surplus_from_totals(inputs, outputs, positive_only = TRUE)
  signed <- .surplus_from_totals(inputs, outputs, positive_only = FALSE)

  expect_equal(clamped$MgN, 0)
  expect_equal(signed$MgN, -150)
  expect_equal(unique(clamped$Type), "Surplus")
})


# .system_production -----------------------------------------------------------

test_that(".system_production separates residues from production", {
  out <- .system_production(.fixture_nat_destiny(), "Cropland")

  residues <- out |>
    dplyr::filter(Type == "Residues") |>
    dplyr::pull(MgN)
  production <- out |>
    dplyr::filter(Type == "Production") |>
    dplyr::pull(MgN)

  expect_equal(residues, 100)
  expect_equal(production, 300 + 120 + 60)
})

test_that(".system_production includes population_food_inedible", {
  fixture <- tibble::tribble(
    ~Year, ~Province_name, ~Item, ~Origin, ~Destiny, ~MgN,
    2000, "Spain", "Wheat and products", "Cropland", "population_food", 30,
    2000, "Spain", "Wheat and products", "Cropland", "population_food_inedible", 10,
    # A Livestock-origin inedible row must not leak into the Cropland total.
    2000, "Spain", "Bovine Meat", "Livestock", "population_food_inedible", 999
  )

  out <- .system_production(fixture, "Cropland")

  production <- out |>
    dplyr::filter(Type == "Production") |>
    dplyr::pull(MgN)
  expect_equal(production, 40)
})


# .stack_plot_df ---------------------------------------------------------------

test_that(".stack_plot_df negates input types and rescales to Gg", {
  inputs <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "Synthetic_fertilizer", 1000
  )
  outputs <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "Production", 2000
  )
  surplus <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "Surplus", 500
  )

  out <- .stack_plot_df(
    inputs,
    outputs,
    surplus,
    negative_types = "Synthetic_fertilizer",
    type_levels = c("Synthetic_fertilizer", "Surplus", "Production")
  )

  synth <- out |>
    dplyr::filter(Type == "Synthetic_fertilizer") |>
    dplyr::pull(MgN)
  prod <- out |>
    dplyr::filter(Type == "Production") |>
    dplyr::pull(MgN)

  expect_equal(synth, -1)
  expect_equal(prod, 2)
  expect_s3_class(out$Type, "factor")
})


# exported plot builders -------------------------------------------------------

test_that("plot_input_output builders return ggplot objects on example data", {
  testthat::skip_if_not_installed("ggplot2")
  expect_s3_class(whep::plot_input_output(example = TRUE), "ggplot")
  expect_s3_class(whep::plot_input_output_livestock(example = TRUE), "ggplot")
  expect_s3_class(whep::plot_input_output_system(example = TRUE), "ggplot")
})


# .system_inputs ---------------------------------------------------------------

test_that(".system_inputs recodes Origin to Type for the Cropland system", {
  fixture <- tibble::tribble(
    ~Year, ~Province_name, ~Item, ~Origin, ~Destiny, ~MgN,
    2000, "Spain", "Wheat", "Synthetic", "Cropland", 800,
    2000, "Spain", "Wheat", "Fixation", "Cropland", 200,
    2000, "Spain", "Manure", "Livestock", "Cropland", 500,
    2000, "Spain", "Waste", "People", "Cropland", 70,
    2000, "Spain", "Wheat", "Cropland", "export", 60
  )

  out <- .system_inputs(fixture, "Cropland")
  pick <- function(t) dplyr::pull(dplyr::filter(out, Type == t), MgN)

  expect_equal(pick("Synthetic_fertilizer"), 800)
  expect_equal(pick("Fixation"), 200)
  expect_equal(pick("Manure"), 500)
  expect_equal(pick("Urban"), 70)
  # the Cropland->export distractor row is excluded (Origin not an input source)
  expect_false("Cropland" %in% out$Origin)
  expect_equal(nrow(out), 4)
})


# .import_use ------------------------------------------------------------------

test_that(".import_use sums Outside imports for the given destinies", {
  fixture <- tibble::tribble(
    ~Year, ~Origin, ~Destiny, ~MgN,
    2000, "Outside", "livestock_mono", 40,
    2000, "Outside", "population_food", 30,
    2000, "Cropland", "livestock_rum", 100
  )

  feed <- .import_use(
    fixture,
    c("livestock_rum", "livestock_mono"),
    "Feed_import"
  )
  food <- .import_use(
    fixture,
    c("population_food", "population_other_uses"),
    "Food_import"
  )

  expect_equal(feed$MgN, 40)
  expect_equal(feed$Type, "Feed_import")
  expect_equal(food$MgN, 30)
  expect_equal(food$Type, "Food_import")
})


# .system_level_inputs ---------------------------------------------------------

test_that(".system_level_inputs binds recoded soil inputs with imports", {
  fixture <- tibble::tribble(
    ~Year, ~Origin, ~Destiny, ~MgN,
    2000, "Synthetic", "Cropland", 800,
    2000, "Fixation", "Cropland", 200,
    2000, "Outside", "livestock_mono", 40,
    2000, "Outside", "population_food", 30
  )

  out <- .system_level_inputs(fixture)
  pick <- function(t) dplyr::pull(dplyr::filter(out, Type == t), MgN)

  expect_setequal(
    out$Type,
    c("Synthetic_fertilizer", "Fixation", "Feed_import", "Food_import")
  )
  expect_equal(pick("Synthetic_fertilizer"), 800)
  expect_equal(pick("Fixation"), 200)
  expect_equal(pick("Feed_import"), 40)
  expect_equal(pick("Food_import"), 30)
})

test_that(".system_level_inputs adds population_food_inedible to Food_import", {
  fixture <- tibble::tribble(
    ~Year, ~Origin, ~Destiny, ~MgN,
    2000, "Outside", "population_food", 30,
    2000, "Outside", "population_food_inedible", 5
  )

  out <- .system_level_inputs(fixture)
  pick <- function(t) dplyr::pull(dplyr::filter(out, Type == t), MgN)

  expect_equal(pick("Food_import"), 35)
})


# .system_level_uses -----------------------------------------------------------

test_that(".system_level_uses splits Feed, Food, Other_uses and Export", {
  fixture <- tibble::tribble(
    ~Year, ~Origin, ~Destiny, ~MgN,
    2000, "Cropland", "livestock_rum", 100,
    2000, "Cropland", "livestock_rum", 120,
    2000, "Cropland", "population_food", 300,
    2000, "Livestock", "population_food", 50,
    2000, "Cropland", "population_other_uses", 25,
    2000, "Cropland", "export", 60,
    2000, "Outside", "livestock_rum", 999
  )

  out <- .system_level_uses(fixture)
  pick <- function(t) dplyr::pull(dplyr::filter(out, Type == t), MgN)

  expect_equal(pick("Feed"), 220)
  expect_equal(pick("Food"), 350)
  expect_equal(pick("Other_uses"), 25)
  expect_equal(pick("Export"), 60)
})

test_that(".system_level_uses excludes population_food_inedible from Food", {
  # Food stays edible-basis, matching {CROPS_TO_POP}/{LIVESTOCK_TO_HUMAN} in
  # the GRAFS plot; the excluded amount surfaces as Surplus instead, via
  # .surplus_from_totals()'s residual, not by being counted here.
  fixture <- tibble::tribble(
    ~Year, ~Origin, ~Destiny, ~MgN,
    2000, "Cropland", "population_food", 300,
    2000, "Cropland", "population_food_inedible", 20,
    2000, "Livestock", "population_food_inedible", 5
  )

  out <- .system_level_uses(fixture)
  pick <- function(t) dplyr::pull(dplyr::filter(out, Type == t), MgN)

  expect_equal(pick("Food"), 300)
})


# .load_nat_destiny ------------------------------------------------------------

test_that(".load_nat_destiny renames the snake_case contract to PascalCase", {
  out <- .load_nat_destiny(example = TRUE)

  expect_true(all(
    c(
      "Year",
      "Province_name",
      "Item",
      "Irrig_cat",
      "Box",
      "Origin",
      "Destiny",
      "MgN"
    ) %in%
      names(out)
  ))
  expect_false(any(c("year", "province_name", "mg_n") %in% names(out)))
})


# .stacked_area_plot -----------------------------------------------------------

test_that(".stacked_area_plot returns a labelled stacked-area ggplot", {
  testthat::skip_if_not_installed("ggplot2")
  plot_df <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "A", 1,
    2001, "A", 2
  ) |>
    dplyr::mutate(Type = factor(Type))

  g <- .stacked_area_plot(plot_df, c("A" = "red"))
  geoms <- vapply(g$layers, function(l) class(l$geom)[1], character(1))

  expect_s3_class(g, "ggplot")
  expect_true("GeomArea" %in% geoms)
  expect_true("GeomHline" %in% geoms)
  expect_null(g$labels$title)
  expect_equal(g$labels$y, "Gg N")
  expect_null(g$labels$x)
})


# plot builders: surplus sign semantics ----------------------------------------

test_that("plot_input_output clamps a negative cropland surplus to zero", {
  testthat::skip_if_not_installed("ggplot2")
  # inputs (5) < production (100), so the unclamped net is negative; the
  # cropland builder uses positive_only = TRUE and must clamp it to zero.
  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) {
      tibble::tribble(
        ~year, ~province_name, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n,
        2000, "Spain", "Wheat", NA, "Cropland", "Synthetic", "Cropland", 5,
        2000, "Spain", "Wheat", NA, "Cropland", "Cropland", "population_food", 100
      )
    }
  )

  g <- whep::plot_input_output(example = TRUE)
  surplus <- g$data |>
    dplyr::filter(Type == "Surplus") |>
    dplyr::pull(MgN)

  expect_s3_class(g, "ggplot")
  expect_true(all(surplus == 0))
})

test_that("plot_input_output_system uses the documented factor levels", {
  testthat::skip_if_not_installed("ggplot2")
  g <- whep::plot_input_output_system(example = TRUE)
  input_types <- c(
    "Synthetic_fertilizer",
    "Fixation",
    "Deposition",
    "Feed_import",
    "Food_import"
  )

  expect_s3_class(g, "ggplot")
  expect_equal(
    levels(g$data$Type),
    c(input_types, "Surplus", "Feed", "Food", "Other_uses", "Export")
  )
  input_rows <- g$data |>
    dplyr::filter(Type %in% input_types)
  expect_true(all(input_rows$MgN <= 0))
})

test_that("plot_input_output_livestock keeps a negative surplus unclamped", {
  testthat::skip_if_not_installed("ggplot2")
  # feed inputs (10) < livestock production (100), so the signed net is
  # negative; the livestock builder uses positive_only = FALSE and must keep it.
  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) {
      tibble::tribble(
        ~year, ~province_name, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n,
        2000, "Spain", "Wheat", NA, "Cropland", "Cropland", "livestock_rum", 10,
        2000, "Spain", "Bovine Meat", NA, "Livestock", "Livestock", "population_food", 100
      )
    }
  )

  g <- whep::plot_input_output_livestock(example = TRUE)
  surplus <- g$data |>
    dplyr::filter(Type == "Surplus") |>
    dplyr::pull(MgN)

  expect_s3_class(g, "ggplot")
  expect_true(any(surplus < 0))
})


# .surplus_from_totals: years present only in uses ----------------------------

test_that(".surplus_from_totals keeps years present only in uses", {
  inputs <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "A", 100
  )
  uses <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "B", 40,
    2001, "B", 30
  )

  out <- .surplus_from_totals(inputs, uses, positive_only = FALSE)
  pick <- function(y) dplyr::pull(dplyr::filter(out, Year == y), MgN)

  expect_setequal(out$Year, c(2000, 2001))
  expect_equal(pick(2000), 60)
  expect_equal(pick(2001), -30)
})


# .livestock_feed_inputs / .livestock_production ------------------------------

test_that(".livestock_feed_inputs recodes feed destinies", {
  out <- .livestock_feed_inputs(.fixture_nat_destiny())
  pick <- function(t) dplyr::pull(dplyr::filter(out, Type == t), MgN)

  # feed is selected by destiny regardless of origin, so the Outside ->
  # livestock_mono row (40) counts as monogastric feed
  expect_equal(pick("Feed_ruminants"), 100 + 120)
  expect_equal(pick("Feed_monogastric"), 40)
  expect_setequal(out$Type, c("Feed_ruminants", "Feed_monogastric"))
})

test_that(".livestock_production sums livestock output to one Type", {
  out <- .livestock_production(.fixture_nat_destiny())

  expect_equal(unique(out$Type), "Production")
  expect_equal(out$MgN, 50)
})

test_that(".livestock_production includes population_food_inedible", {
  fixture <- tibble::tribble(
    ~Year, ~Province_name, ~Item, ~Origin, ~Destiny, ~MgN,
    2000, "Spain", "Bovine Meat", "Livestock", "population_food", 50,
    2000, "Spain", "Bovine Meat", "Livestock", "population_food_inedible", 8,
    2000, "Spain", "Wheat and products", "Cropland", "population_food_inedible", 999
  )

  out <- .livestock_production(fixture)

  expect_equal(out$MgN, 58)
})

test_that(".livestock_production_split includes population_food_inedible", {
  fixture <- tibble::tribble(
    ~Year, ~Province_name, ~Item, ~Origin, ~Destiny, ~MgN,
    2000, "Spain", "Bovine Meat", "Livestock", "population_food", 50,
    2000, "Spain", "Bovine Meat", "Livestock", "population_food_inedible", 8
  )
  item_to_type <- tibble::tribble(
    ~Item, ~prod_type,
    "Bovine Meat", "Production_rum"
  )

  out <- .livestock_production_split(fixture, item_to_type)

  expect_equal(out$MgN[out$Type == "Production_rum"], 58)
})


# ported feature: per-ha normalization ----------------------------------------

test_that(".normalize_mg_n divides totals by area when per_ha is TRUE", {
  df <- tibble::tribble(
    ~Year, ~Type, ~MgN,
    2000, "Synthetic_fertilizer", 500
  )
  lu_area <- tibble::tribble(
    ~Year, ~area_ha,
    2000, 1000
  )

  gg <- .normalize_mg_n(df, per_ha = FALSE, lu_area = NULL)
  per_ha <- .normalize_mg_n(df, per_ha = TRUE, lu_area = lu_area)

  # Gg conversion divides by 1000; per-ha is MgN * 1000 / area_ha (kg N/ha)
  expect_equal(gg$MgN, 0.5)
  expect_equal(per_ha$MgN, 500)
  expect_false("area_ha" %in% names(per_ha))
})

test_that("plot_input_output honours per_ha on real (mocked) data", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) {
      tibble::tribble(
        ~year, ~province_name, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n,
        2000, "Spain", "Wheat", NA, "Cropland", "Synthetic", "Cropland", 800,
        2000, "Spain", "Wheat", NA, "Cropland", "Cropland", "population_food", 300
      )
    },
    whep_read_file = function(alias) {
      tibble::tribble(
        ~Year, ~LandUse, ~Area_ygpit_ha,
        2000, "Cropland", 1000,
        2000, "Forest", 500
      )
    }
  )

  g <- whep::plot_input_output(system = "Cropland", per_ha = TRUE)

  expect_s3_class(g, "ggplot")
  expect_equal(g$labels$y, "kg N/ha")
})


# ported feature: livestock feed-origin + rum/mono production breakdown --------

test_that("plot_input_output_livestock splits feed origin and production", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) {
      tibble::tribble(
        ~year, ~province_name, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n,
        2000, "Spain", "Wheat", NA, "Cropland", "Cropland", "livestock_rum", 50,
        2000, "Spain", "Grass", NA, "sna", "semi_natural_agroecosystems", "livestock_rum", 30,
        2000, "Spain", "Soy", NA, "Cropland", "Outside", "livestock_mono", 20,
        2000, "Spain", "Bovine Meat", NA, "Livestock", "Livestock", "population_food", 100,
        2000, "Spain", "Pork", NA, "Livestock", "Livestock", "population_food", 60
      )
    },
    whep_read_file = function(alias) {
      # stock_prod_ygps keys products as item_cbs, not Item.
      tibble::tribble(
        ~item_cbs, ~Livestock_cat,
        "Bovine Meat", "Cattle_meat",
        "Pork", "Pigs"
      )
    }
  )

  g <- whep::plot_input_output_livestock()
  types <- as.character(g$data$Type)

  expect_s3_class(g, "ggplot")
  expect_true(all(
    c("Grass_local", "Crops_local", "Imports") %in% types
  ))
  expect_true(all(
    c("Production_rum", "Production_mono") %in% types
  ))
})

test_that("plot_input_output_livestock counts manure as output, not surplus", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) {
      tibble::tribble(
        ~year, ~province_name, ~item, ~irrig_cat, ~box, ~origin, ~destiny, ~mg_n,
        2000, "Spain", "Wheat", NA, "Cropland", "Cropland", "livestock_rum", 1000,
        2000, "Spain", "Bovine Meat", NA, "Livestock", "Livestock", "population_food", 300,
        2000, "Spain", "Manure", NA, "Livestock", "Livestock", "Cropland", 200
      )
    },
    whep_read_file = function(alias) {
      tibble::tribble(
        ~item_cbs, ~Livestock_cat,
        "Bovine Meat", "Cattle_meat"
      )
    }
  )

  g <- whep::plot_input_output_livestock()
  pick <- function(t) {
    dplyr::pull(dplyr::filter(g$data, Type == t), MgN)
  }

  # Manure (Livestock -> Cropland) must appear as its own output, not be
  # folded into Surplus: before the fix, Surplus was feed(1000) -
  # production(300) = 700 Gg*1e-3; with manure counted as output it is
  # feed(1000) - (production(300) + manure(200)) = 500, i.e. 0.5 Gg.
  expect_equal(pick("Manure"), 0.2)
  expect_equal(pick("Surplus"), 0.5)
})

test_that(".livestock_feed_by_origin buckets feed by N origin", {
  fixture <- tibble::tribble(
    ~Year, ~Origin, ~Destiny, ~MgN,
    2000, "Cropland", "livestock_rum", 50,
    2000, "semi_natural_agroecosystems", "livestock_rum", 30,
    2000, "Outside", "livestock_mono", 20,
    2000, "Livestock", "livestock_rum", 999
  )

  out <- .livestock_feed_by_origin(fixture)
  pick <- function(t) dplyr::pull(dplyr::filter(out, Type == t), MgN)

  expect_equal(pick("Crops_local"), 50)
  expect_equal(pick("Grass_local"), 30)
  expect_equal(pick("Imports"), 20)
  # the Livestock-origin distractor is not a feed origin bucket
  expect_setequal(out$Type, c("Crops_local", "Grass_local", "Imports"))
})


# ported feature: land / total-area two-panel figures ---------------------

.stub_check_installed_io <- function(record) {
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang",
    .env = parent.frame()
  )
}

test_that(".label_input_output_panels relabels only when both panels are per-ha", {
  skip_if_not_installed("ggplot2")

  p_ha <- ggplot2::ggplot() + ggplot2::labs(y = "kg N/ha")

  out <- .label_input_output_panels(p_ha, p_ha, c("cropland", "semi-natural"))

  expect_true(out$applied)
  expect_equal(out$p1$labels$y, "kg N / ha cropland")
  expect_equal(out$p2$labels$y, "kg N / ha semi-natural")
})

test_that(".label_input_output_panels leaves labels alone when per-ha did not apply", {
  skip_if_not_installed("ggplot2")

  p_gg <- ggplot2::ggplot() + ggplot2::labs(y = "Gg N")

  out <- .label_input_output_panels(p_gg, p_gg, c("cropland", "semi-natural"))

  expect_false(out$applied)
  expect_equal(out$p1$labels$y, "Gg N")
  expect_equal(out$p2$labels$y, "Gg N")
})

test_that(".label_input_output_panels treats a mixed pair as not applied", {
  skip_if_not_installed("ggplot2")

  p_ha <- ggplot2::ggplot() + ggplot2::labs(y = "kg N/ha")
  p_gg <- ggplot2::ggplot() + ggplot2::labs(y = "Gg N")

  out <- .label_input_output_panels(p_ha, p_gg, c("cropland", "semi-natural"))

  expect_false(out$applied)
  # Unrelabeled, so the mismatched pair still carries its original,
  # inconsistent units rather than a silently wrong shared caption.
  expect_equal(out$p1$labels$y, "kg N/ha")
  expect_equal(out$p2$labels$y, "Gg N")
})

test_that("plot_input_output_land_panel composes cropland and semi-natural", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if("package:patchwork" %in% search(), "patchwork is attached")

  panel <- whep::plot_input_output_land_panel(example = TRUE)

  expect_s3_class(panel, "patchwork")
})

test_that("plot_input_output_total_panel composes livestock and agro-food system", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if("package:patchwork" %in% search(), "patchwork is attached")

  panel <- whep::plot_input_output_total_panel(example = TRUE)

  expect_s3_class(panel, "patchwork")
})

test_that("land panel checks its plotting packages up front", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  record <- new.env(parent = emptyenv())
  .stub_check_installed_io(record)

  expect_error(
    whep::plot_input_output_land_panel(example = TRUE),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, c("ggplot2", "patchwork"))
})

test_that("total panel checks its plotting packages up front", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  record <- new.env(parent = emptyenv())
  .stub_check_installed_io(record)

  expect_error(
    whep::plot_input_output_total_panel(example = TRUE),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, c("ggplot2", "patchwork"))
})

test_that("plot_input_output_four_panel composes all four systems", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if("package:patchwork" %in% search(), "patchwork is attached")

  panel <- whep::plot_input_output_four_panel(example = TRUE)

  expect_s3_class(panel, "patchwork")
  # 4 data panels + 3 thin grey divider strips (the cross), per
  # .input_output_four_panel_cross()'s design layout.
  expect_length(panel$patches$plots, 6)
  expect_equal(panel$patches$layout$widths, c(1, 1, 1, 0.015, 1, 1, 1))
  expect_equal(panel$patches$layout$heights, c(1, 1, 1, 0.015, 1, 1, 1))
})

test_that("four panel checks its plotting packages up front", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  record <- new.env(parent = emptyenv())
  .stub_check_installed_io(record)

  expect_error(
    whep::plot_input_output_four_panel(example = TRUE),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, c("ggplot2", "patchwork"))
})

# Edge cases, single-load multi-panel, DT immutability & provenance -----------

test_that("input-output helpers handle empty inputs, NA values, and provenance", {
  empty_fx <- .fixture_nat_destiny()[0L, ]
  expect_equal(nrow(whep:::.system_inputs(empty_fx, "Cropland")), 0L)
  expect_equal(nrow(whep:::.system_production(empty_fx, "Cropland")), 0L)
  expect_equal(nrow(whep:::.livestock_feed_inputs(empty_fx)), 0L)
  expect_equal(nrow(whep:::.livestock_production(empty_fx)), 0L)
  expect_equal(nrow(whep:::.livestock_manure_output(empty_fx)), 0L)
  expect_equal(nrow(whep:::.livestock_feed_by_origin(empty_fx)), 0L)
  expect_equal(nrow(whep:::.system_level_inputs(empty_fx)), 0L)
  expect_equal(nrow(whep:::.system_level_uses(empty_fx)), 0L)

  # NA propagation matches sum(MgN) (na.rm = FALSE) in system-level helpers
  # and sum(MgN, na.rm = TRUE) in .system_inputs().
  na_fx <- tibble::tribble(
    ~Year, ~Province_name, ~Item,   ~Origin,     ~Destiny,          ~MgN,
    2000,  "Spain",        "Wheat", "Synthetic", "Cropland",        10,
    2000,  "Spain",        "Wheat", "Synthetic", "Cropland",        NA_real_,
    2000,  "Spain",        "Wheat", "Cropland",  "population_food", 20,
    2000,  "Spain",        "Wheat", "Cropland",  "population_food", NA_real_
  )
  expect_equal(whep:::.system_inputs(na_fx, "Cropland")$MgN, 10)
  expect_true(is.na(whep:::.system_level_inputs(na_fx)$MgN))
  expect_true(is.na(whep:::.system_level_uses(na_fx)$MgN))

  # Caller data.table immutability & restricted provenance propagation.
  dt_fx <- data.table::as.data.table(.fixture_nat_destiny())
  snap <- serialize(dt_fx, NULL)
  out_si <- whep:::.system_inputs(dt_fx, "Cropland")
  expect_identical(serialize(dt_fx, NULL), snap)
  expect_null(attr(out_si, ".internal.selfref"))
  out_snap <- serialize(out_si, NULL)
  data.table::setorderv(dt_fx, "MgN", -1L)
  expect_identical(serialize(out_si, NULL), out_snap)

  restr <- whep::whep_carry_access(
    .fixture_nat_destiny() |> dplyr::mutate(data_access = "restricted")
  )
  expect_equal(
    whep::whep_data_access(whep:::.system_inputs(restr, "Cropland")),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.system_level_uses(restr)),
    "restricted"
  )
})

test_that("multi-panel input-output builders load national destiny only once", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if("package:patchwork" %in% search(), "patchwork is attached")

  cnt <- new.env(parent = emptyenv())
  cnt$n <- 0L
  ex_df <- whep::create_n_nat_destiny(example = TRUE)
  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) {
      cnt$n <- cnt$n + 1L
      ex_df
    }
  )

  whep::plot_input_output_four_panel(example = TRUE)
  expect_equal(cnt$n, 1L)

  cnt$n <- 0L
  whep::plot_input_output_land_panel(example = TRUE)
  expect_equal(cnt$n, 1L)
})

.fixture_multiyear_nat_destiny <- function() {
  tibble::tribble(
    ~year, ~province_name, ~item,                 ~irrig_cat, ~box,                          ~origin,                       ~destiny,                      ~mg_n,
    1980,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Synthetic",                   "Cropland",                    600,
    1980,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Fixation",                    "Cropland",                    200,
    1980,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Deposition",                  "Cropland",                    100,
    1980,  "Spain",        "Manure",              "Rainfed",  "Cropland",                    "Livestock",                   "Cropland",                    150,
    1980,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Cropland",                    "population_food",             250,
    1980,  "Spain",        "Straw",               "Rainfed",  "Cropland",                    "Cropland",                    "livestock_rum",               120,
    1980,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Cropland",                    "export",                      80,
    1980,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "Fixation",                    "semi_natural_agroecosystems", 400,
    1980,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "Deposition",                  "semi_natural_agroecosystems", 100,
    1980,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "semi_natural_agroecosystems", "livestock_rum",               260,
    1980,  "Spain",        "Soybeans",            NA,         NA,                            "Outside",                     "livestock_mono",              90,
    1980,  "Spain",        "Bovine Meat",         NA,         NA,                            "Outside",                     "population_food",             40,
    1980,  "Spain",        "Bovine Meat",         NA,         "Livestock",                   "Livestock",                   "population_food",             70,
    1980,  "Spain",        "Pigmeat",             NA,         "Livestock",                   "Livestock",                   "population_food",             50,
    1980,  "Sea",          "Fish",                NA,         NA,                            "Synthetic",                   "Cropland",                    9999,
    1980,  NA_character_,  "Unknown",             NA,         NA,                            "Synthetic",                   "Cropland",                    9999,
    2000,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Synthetic",                   "Cropland",                    800,
    2000,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Fixation",                    "Cropland",                    250,
    2000,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Deposition",                  "Cropland",                    120,
    2000,  "Spain",        "Manure",              "Rainfed",  "Cropland",                    "Livestock",                   "Cropland",                    180,
    2000,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Cropland",                    "population_food",             320,
    2000,  "Spain",        "Straw",               "Rainfed",  "Cropland",                    "Cropland",                    "livestock_rum",               140,
    2000,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Cropland",                    "export",                      100,
    2000,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "Fixation",                    "semi_natural_agroecosystems", 450,
    2000,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "Deposition",                  "semi_natural_agroecosystems", 110,
    2000,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "semi_natural_agroecosystems", "livestock_rum",               290,
    2000,  "Spain",        "Soybeans",            NA,         NA,                            "Outside",                     "livestock_mono",              120,
    2000,  "Spain",        "Bovine Meat",         NA,         NA,                            "Outside",                     "population_food",             55,
    2000,  "Spain",        "Bovine Meat",         NA,         "Livestock",                   "Livestock",                   "population_food",             85,
    2000,  "Spain",        "Pigmeat",             NA,         "Livestock",                   "Livestock",                   "population_food",             75,
    2020,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Synthetic",                   "Cropland",                    700,
    2020,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Fixation",                    "Cropland",                    220,
    2020,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Deposition",                  "Cropland",                    110,
    2020,  "Spain",        "Manure",              "Rainfed",  "Cropland",                    "Livestock",                   "Cropland",                    160,
    2020,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Cropland",                    "population_food",             300,
    2020,  "Spain",        "Straw",               "Rainfed",  "Cropland",                    "Cropland",                    "livestock_rum",               130,
    2020,  "Spain",        "Wheat and products",  "Rainfed",  "Cropland",                    "Cropland",                    "export",                      90,
    2020,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "Fixation",                    "semi_natural_agroecosystems", 420,
    2020,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "Deposition",                  "semi_natural_agroecosystems", 105,
    2020,  "Spain",        "Grass",               NA,         "semi_natural_agroecosystems", "semi_natural_agroecosystems", "livestock_rum",               275,
    2020,  "Spain",        "Soybeans",            NA,         NA,                            "Outside",                     "livestock_mono",              110,
    2020,  "Spain",        "Bovine Meat",         NA,         NA,                            "Outside",                     "population_food",             50,
    2020,  "Spain",        "Bovine Meat",         NA,         "Livestock",                   "Livestock",                   "population_food",             80,
    2020,  "Spain",        "Pigmeat",             NA,         "Livestock",                   "Livestock",                   "population_food",             65
  )
}

.fixture_n_balance_area <- function() {
  tibble::tribble(
    ~Year, ~LandUse,   ~Area_ygpit_ha,
    1980,  "Cropland", 2000,
    1980,  "Pasture",  1000,
    1980,  "Forest",   500,
    2000,  "Cropland", 2500,
    2000,  "Pasture",  1200,
    2000,  "Forest",   300,
    2020,  "Cropland", 2200,
    2020,  "Pasture",  1100,
    2020,  "Forest",   700
  )
}

.fixture_stock_prod_map <- function() {
  tibble::tribble(
    ~item_cbs,     ~Livestock_cat,
    "Bovine Meat", "Cattle_meat",
    "Pigmeat",     "Pigs"
  )
}

test_that("all single-panel plot builders obey N mass balance, exclude Sea/NA, scale per_ha, and build cleanly", {
  skip_if_not_installed("ggplot2")

  fx <- .fixture_multiyear_nat_destiny()
  nb <- .fixture_n_balance_area()
  sp <- .fixture_stock_prod_map()

  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) fx,
    whep_read_file = function(alias) {
      if (identical(alias, "n_balance_ygpit_all")) nb else sp
    }
  )

  # 1) Cropland & semi-natural (Gg N and kg N/ha)
  p_crop_gg <- whep::plot_input_output("Cropland", per_ha = FALSE)
  p_crop_ha <- whep::plot_input_output("Cropland", per_ha = TRUE)
  p_sn_gg <- whep::plot_input_output(
    "semi_natural_agroecosystems",
    per_ha = FALSE
  )
  p_sn_ha <- whep::plot_input_output(
    "semi_natural_agroecosystems",
    per_ha = TRUE
  )
  # 2) Livestock & full agro-food system (Gg N and kg N/ha)
  p_lv_gg <- whep::plot_input_output_livestock(per_ha = FALSE)
  p_lv_ha <- whep::plot_input_output_livestock(per_ha = TRUE)
  p_sys_gg <- whep::plot_input_output_system(per_ha = FALSE)
  p_sys_ha <- whep::plot_input_output_system(per_ha = TRUE)

  all_plots <- list(
    p_crop_gg,
    p_crop_ha,
    p_sn_gg,
    p_sn_ha,
    p_lv_gg,
    p_lv_ha,
    p_sys_gg,
    p_sys_ha
  )
  for (p in all_plots) {
    built <- expect_no_warning(ggplot2::ggplot_build(p))
    expect_gt(nrow(built$data[[1L]]), 0L)
    # Signed N balance closes to zero in every year when inputs >= outputs
    yr_sums <- p$data |>
      dplyr::summarise(net = sum(.data$MgN), .by = "Year")
    expect_equal(yr_sums$net, rep(0, nrow(yr_sums)), tolerance = 1e-11)
  }

  # Sea and NA province distractors (9999 MgN each) excluded from Cropland 1980
  c1980_synth <- p_crop_gg$data |>
    dplyr::filter(.data$Year == 1980, .data$Type == "Synthetic_fertilizer") |>
    dplyr::pull("MgN")
  expect_equal(c1980_synth, -0.6, tolerance = 1e-12)

  # Exact per_ha scaling factor: (MgN * 1000 / area) / (MgN / 1000) == 1e6 / area
  expect_equal(p_crop_ha$labels$y, "kg N/ha")
  expect_equal(p_sn_ha$labels$y, "kg N/ha")
  expect_equal(p_lv_ha$labels$y, "kg N/ha")
  expect_equal(p_sys_ha$labels$y, "kg N/ha")

  # Semi-natural uses Pasture + Forest area (1500 ha in 1980)
  sn1980_gg <- p_sn_gg$data |>
    dplyr::filter(.data$Year == 1980, .data$Type == "Fixation") |>
    dplyr::pull("MgN")
  sn1980_ha <- p_sn_ha$data |>
    dplyr::filter(.data$Year == 1980, .data$Type == "Fixation") |>
    dplyr::pull("MgN")
  expect_equal(sn1980_ha, sn1980_gg * 1e6 / 1500, tolerance = 1e-11)

  # Livestock & system share total agricultural area (3500 ha in 1980)
  sys1980_gg <- p_sys_gg$data |>
    dplyr::filter(.data$Year == 1980, .data$Type == "Synthetic_fertilizer") |>
    dplyr::pull("MgN")
  sys1980_ha <- p_sys_ha$data |>
    dplyr::filter(.data$Year == 1980, .data$Type == "Synthetic_fertilizer") |>
    dplyr::pull("MgN")
  expect_equal(sys1980_ha, sys1980_gg * 1e6 / 3500, tolerance = 1e-11)

  # Annotation labels and invalid system abort
  expect_identical(
    p_sn_gg$layers[[3L]]$aes_params$label,
    "Semi-natural agroecosystems"
  )
  expect_identical(p_crop_gg$layers[[3L]]$aes_params$label, "Cropland")
  expect_error(whep::plot_input_output(system = "Forest", example = TRUE))
})

test_that("multi-panel builders handle real per_ha, shared area reads, NULL fallback, and patchwork grobs", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  fx <- .fixture_multiyear_nat_destiny()
  nb <- .fixture_n_balance_area()
  sp <- .fixture_stock_prod_map()
  calls <- new.env(parent = emptyenv())
  calls$dest <- 0L
  calls$nb <- 0L
  calls$sp <- 0L

  testthat::local_mocked_bindings(
    create_n_nat_destiny = function(example = FALSE) {
      calls$dest <- calls$dest + 1L
      fx
    },
    whep_read_file = function(alias) {
      if (identical(alias, "n_balance_ygpit_all")) {
        calls$nb <- calls$nb + 1L
        nb
      } else {
        calls$sp <- calls$sp + 1L
        sp
      }
    }
  )

  # Land panel per_ha = TRUE loads destiny & n_balance once each, applies labels
  p_land_ha <- whep::plot_input_output_land_panel(per_ha = TRUE)
  expect_identical(calls$dest, 1L)
  expect_identical(calls$nb, 1L)
  expect_identical(p_land_ha[[1L]]$labels$y, "kg N / ha cropland")
  expect_identical(p_land_ha[[2L]]$labels$y, "kg N / ha semi-natural")
  expect_identical(
    p_land_ha$patches$annotation$caption,
    "Each panel per hectare of its own land-use area."
  )
  expect_s3_class(
    expect_no_warning(patchwork::patchworkGrob(p_land_ha)),
    "gtable"
  )

  # Total panel per_ha = TRUE loads n_balance once (shared by livestock & system)
  calls$dest <- 0L
  calls$nb <- 0L
  p_tot_ha <- whep::plot_input_output_total_panel(per_ha = TRUE)
  expect_identical(calls$dest, 1L)
  expect_identical(calls$nb, 1L)
  expect_identical(p_tot_ha[[1L]]$labels$y, "kg N / ha total agri. land")
  expect_identical(p_tot_ha[[2L]]$labels$y, "kg N / ha total agri. land")
  expect_identical(
    p_tot_ha$patches$annotation$caption,
    "Both panels per hectare of total national agricultural land."
  )
  expect_s3_class(
    expect_no_warning(patchwork::patchworkGrob(p_tot_ha)),
    "gtable"
  )

  # Total panel per_ha = FALSE & four panel real-data path build cleanly
  p_tot_gg <- whep::plot_input_output_total_panel(per_ha = FALSE)
  expect_identical(p_tot_gg[[1L]]$labels$y, "Gg N")
  expect_null(p_tot_gg$patches$annotation$caption)

  calls$dest <- 0L
  p_four <- whep::plot_input_output_four_panel(example = FALSE)
  expect_identical(calls$dest, 1L)
  expect_s3_class(
    expect_no_warning(patchwork::patchworkGrob(p_four)),
    "gtable"
  )

  # NULL n_balance falls back silently to Gg N with NULL caption
  testthat::local_mocked_bindings(
    whep_read_file = function(alias) {
      if (identical(alias, "n_balance_ygpit_all")) NULL else sp
    }
  )
  p_land_fb <- whep::plot_input_output_land_panel(per_ha = TRUE)
  expect_identical(p_land_fb[[1L]]$labels$y, "Gg N")
  expect_identical(p_land_fb[[2L]]$labels$y, "Gg N")
  expect_null(p_land_fb$patches$annotation$caption)
})

test_that(".livestock_prod_type_map covers all ruminant/monogastric categories and fallback split", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  all_cats <- whep::whep_carry_access(
    tibble::tribble(
      ~item_cbs,     ~Livestock_cat,
      "Beef",        "Cattle_meat",
      "Milk",        "Cattle_milk",
      "GoatMeat",    "Goats",
      "Mutton",      "Sheep",
      "HorseMeat",   "Horses",
      "MuleMeat",    "Donkeys_mules",
      "Pork",        "Pigs",
      "HogFat",      "Hogs",
      "Chicken",     "Poultry",
      "RabbitMeat",  "Rabbits",
      "Honey",       "Bees",
      "DuckMeat",    "Other_birds",
      "DuckMeat",    "Other_birds",
      "IgnoredItem", "Unknown_species"
    ),
    tag
  )

  mp <- whep:::.livestock_prod_type_map(all_cats)
  expect_identical(nrow(mp), 12L)
  expect_false("IgnoredItem" %in% mp$Item)
  expect_identical(
    sum(mp$prod_type == "Production_rum"),
    6L
  )
  expect_identical(
    sum(mp$prod_type == "Production_mono"),
    6L
  )
  expect_identical(whep::whep_data_access(mp), "restricted")

  # Unmapped livestock item defaults to Production_rum; provenance propagates
  lv_df <- tibble::tribble(
    ~Year, ~Origin,     ~Destiny,          ~Item,      ~MgN,
    2000,  "Livestock", "population_food", "DuckMeat", 30,
    2000,  "Livestock", "population_food", "Unmapped", 45
  )
  sp <- whep:::.livestock_production_split(lv_df, mp)
  expect_equal(sp$MgN[sp$Type == "Production_mono"], 30)
  expect_equal(sp$MgN[sp$Type == "Production_rum"], 45)
  expect_identical(whep::whep_data_access(sp), "restricted")

  # Empty matching rows return 0-row tibble with carried provenance
  sp0 <- whep:::.livestock_production_split(lv_df[0L, ], mp)
  expect_identical(nrow(sp0), 0L)
  expect_identical(whep::whep_data_access(sp0), "restricted")
})

test_that("fast rowsum path and data.table fallback path match with restricted provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  fx_dbl <- whep::whep_carry_access(
    tibble::tribble(
      ~Year, ~Province_name, ~Item,   ~Origin,                       ~Destiny,          ~MgN,
      2000L, "Spain",        "Wheat", "Synthetic",                   "Cropland",        800,
      2000L, "Spain",        "Wheat", "Fixation",                    "Cropland",        200,
      2000L, "Spain",        "Wheat", "Cropland",                    "population_food", 300,
      2000L, "Spain",        "Straw", "Cropland",                    "livestock_rum",   100,
      2000L, "Spain",        "Grass", "semi_natural_agroecosystems", "livestock_rum",   90,
      2000L, "Spain",        "Soy",   "Outside",                     "livestock_mono",  40,
      2000L, "Spain",        "Beef",  "Outside",                     "population_food", 30,
      2000L, "Spain",        "Beef",  "Livestock",                   "population_food", 50,
      2000L, "Spain",        "Manure","Livestock",                   "Cropland",        70,
      2000L, "Spain",        "Wheat", "Cropland",                    "export",          60
    ),
    tag
  )
  # Integer MgN forces the data.table fallback in every helper
  fx_int <- fx_dbl
  fx_int$MgN <- as.integer(fx_int$MgN)

  helpers <- list(
    si = function(d) whep:::.system_inputs(d, "Cropland"),
    sp = function(d) whep:::.system_production(d, "Cropland"),
    lfi = whep:::.livestock_feed_inputs,
    lp = whep:::.livestock_production,
    lm = whep:::.livestock_manure_output,
    lfo = whep:::.livestock_feed_by_origin,
    sli = whep:::.system_level_inputs,
    slu = whep:::.system_level_uses,
    imp = function(d) whep:::.import_use(d, "population_food", "Food_import")
  )
  for (nm in names(helpers)) {
    res_dbl <- helpers[[nm]](fx_dbl)
    res_int <- helpers[[nm]](fx_int)
    expect_equal(res_int, res_dbl, ignore_attr = FALSE, tolerance = 1e-12)
    expect_identical(whep::whep_data_access(res_dbl), "restricted")
    expect_identical(whep::whep_data_access(res_int), "restricted")
  }

  # .io_rowsum_year_code returns NULL on fractional years or huge span
  expect_null(
    whep:::.io_rowsum_year_code(c(2000.5, 2001.5), c(1L, 1L), "A", c(1, 2))
  )
  expect_null(
    whep:::.io_rowsum_year_code(c(1, 200000), c(1L, 1L), "A", c(1, 2))
  )

  # .get_area_national fast path vs integer fallback & .system_landuse
  nb_dbl <- whep::whep_carry_access(.fixture_n_balance_area(), tag)
  nb_int <- nb_dbl
  nb_int$Area_ygpit_ha <- as.integer(nb_int$Area_ygpit_ha)
  expect_equal(
    whep:::.get_area_national(nb_int, "Cropland"),
    whep:::.get_area_national(nb_dbl, "Cropland")
  )
  expect_equal(
    whep:::.get_area_national(nb_int, NULL),
    whep:::.get_area_national(nb_dbl, NULL)
  )
  expect_identical(
    whep::whep_data_access(whep:::.get_area_national(nb_dbl, NULL)),
    "restricted"
  )
  expect_identical(whep:::.system_landuse(NULL, "Cropland"), "Cropland")
  expect_setequal(
    whep:::.system_landuse(nb_dbl, "semi_natural_agroecosystems"),
    c("Pasture", "Forest")
  )

  # .surplus_from_totals empty inputs & fallback provenance propagation
  empty_t <- tibble::tibble(
    Year = integer(),
    Type = character(),
    MgN = integer()
  )
  uses_r <- whep::whep_carry_access(
    tibble::tibble(Year = c(2000L, 2001L), Type = "Food", MgN = c(10L, 20L)),
    tag
  )
  sur_pos <- whep:::.surplus_from_totals(empty_t, uses_r, positive_only = TRUE)
  sur_neg <- whep:::.surplus_from_totals(empty_t, uses_r, positive_only = FALSE)
  expect_equal(sur_pos$MgN, c(0, 0))
  expect_equal(sur_neg$MgN, c(-10, -20))
  expect_identical(whep::whep_data_access(sur_pos), "restricted")
  expect_identical(
    nrow(whep:::.surplus_from_totals(empty_t, empty_t, positive_only = TRUE)),
    0L
  )

  # Single-panel check_installed guards
  record <- new.env(parent = emptyenv())
  .stub_check_installed_io(record)
  for (fn in list(
    function() whep::plot_input_output(example = TRUE),
    function() whep::plot_input_output_livestock(example = TRUE),
    function() whep::plot_input_output_system(example = TRUE)
  )) {
    record$pkg <- NULL
    expect_error(fn(), class = "whep_test_stub_guard")
    expect_identical(record$pkg, "ggplot2")
  }
})
