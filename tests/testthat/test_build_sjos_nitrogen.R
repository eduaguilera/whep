# A compact but fully coherent injected input set for the non-example path: one
# country, two cells, two crops, laid out (like the packaged fixture) so every
# module join is non-empty. One crop-cell sits above its critical surplus
# (an Exceedance) and one below it (Within_boundary).
.sjos_nitrogen_test_data <- function() {
  list(
    balance = tibble::tribble(
      ~lon,
      ~lat,
      ~area_code,
      ~item_cbs_code,
      ~year,
      ~area_ha,
      ~n_input_std_t,
      ~prod_n_t,
      ~used_residue_n_t,
      ~grazed_weeds_n_t,
      ~burnt_residue_n_t,
      ~n_balance_t,
      ~nh3_n_t,
      ~no3_n_t,
      0.25, 0.25, 1L, 2511L, 2010L, 100, 50, 20, 5, 0, 0, 25, 3.0, 5.0,
      0.75, 0.25, 1L, 2513L, 2010L, 50, 10, 8, 1, 0, 0, 1, 0.5, 0.8
    ),
    critical = tibble::tribble(
      ~lon, ~lat, ~value, ~source_area_ha, ~image_region,
      0.25, 0.25, 50, 100, 11L,
      0.75, 0.25, 120, 50, 11L
    ) |>
      dplyr::mutate(
        critical_var = "critical_n_surplus",
        critical_land_use = "ara",
        critical_threshold = "mi",
        critical_year = 2010L
      ),
    critical_loads = list(
      crit_nh3_emission = tibble::tribble(
        ~lon, ~lat, ~value,
        0.25, 0.25, 20,
        0.75, 0.25, 25
      ) |>
        dplyr::mutate(critical_var = "crit_nh3_emission"),
      crit_leaching_gw = tibble::tribble(
        ~lon, ~lat, ~value,
        0.25, 0.25, 30,
        0.75, 0.25, 40
      ) |>
        dplyr::mutate(critical_var = "crit_leaching_gw"),
      crit_load_sw = tibble::tribble(
        ~lon, ~lat, ~value,
        0.25, 0.25, 40,
        0.75, 0.25, 20
      ) |>
        dplyr::mutate(critical_var = "crit_load_sw")
    ),
    cbs_food = tibble::tribble(
      ~year, ~area_code, ~item_cbs_code, ~food_t,
      2010L, 1L, 2511L, 1.5e8,
      2010L, 1L, 2513L, 5.0e7
    ),
    population = tibble::tribble(
      ~year, ~area_code, ~population,
      2010L, 1L, 1.0e9
    ),
    # The band's demographic and dispersion terms. Injected rather than left to
    # their readers: the default band composes from all four terms, so a
    # fixture without these two sends the suite to population.un.org and
    # FAOSTAT (#490). The age groups sum to the `population` row above, so the
    # requirement is weighted over the same country the supply is divided by.
    population_age = tibble::tribble(
      ~year, ~area_code, ~age_start, ~age_span, ~sex, ~population,
      2010L, 1L,         0L,         5L,        "m",  0.15e9,
      2010L, 1L,         0L,         5L,        "f",  0.15e9,
      2010L, 1L,         30L,        5L,        "m",  0.35e9,
      2010L, 1L,         30L,        5L,        "f",  0.35e9
    ),
    habitual_cv = tibble::tribble(
      ~year, ~area_code, ~cv,
      2010L, 1L,         0.25
    ),
    n_inputs = tibble::tribble(
      ~year, ~area_code, ~fert_type, ~n_input_t,
      2010L, 1L, "synthetic", 3.0e7,
      2010L, 1L, "bnf", 1.5e7,
      2010L, 1L, "manure", 1.0e7
    ),
    biomass_coefs = tibble::tribble(
      ~Name_biomass,
      ~N_kgN_kgFM,
      ~Product_kgN_kgDM,
      ~Product_kgDM_kgFM,
      ~Edible_portion,
      ~GE_product_edible_portion_MJ_kgFM,
      ~GE_product_MJ_kgFM,
      "Wheat", 0.020, NA, NA, 1, 13.0, NA,
      "Barley", 0.018, NA, NA, 1, 12.5, NA
    ),
    items_full = tibble::tribble(
      ~item_cbs_code, ~Name_biomass,
      2511L, "Wheat",
      2513L, "Barley"
    ),
    fp_flows = tibble::tribble(
      ~year,
      ~origin_area,
      ~origin_item,
      ~target_area,
      ~target_item,
      ~target_fd,
      ~value,
      2010L, 1L, 2511L, 1L, 2511L, "food", 20,
      2010L, 1L, 2513L, 1L, 2513L, "food", 0
    )
  )
}

# All seven output tables, treating the nested boundary_surplus and footprint
# lists as leaves so "non-empty" can be asserted on each tibble.
.sjos_nitrogen_tables <- function(out) {
  list(
    surplus = out$surplus,
    boundary_surplus_grid = out$boundary_surplus$grid,
    boundary_surplus_country = out$boundary_surplus$country,
    boundary_pathway = out$boundary_pathway,
    nourishment = out$nourishment,
    scatter = out$scatter,
    sjos_class = out$sjos_class,
    footprint_all = out$footprint$fp_all,
    footprint_food = out$footprint$fp_food
  )
}

# The two default builds most tests only read from, built once per run through
# helper_n_balance.R's memo (#1349). Tests that mock a reader, change an option
# or assert a condition raised by the build still call the driver themselves;
# the last test checks no test mutated the shared copies.
.sjos_example <- function() {
  memo_n_fixture(
    "sjos_example",
    \() whep::build_sjos_nitrogen(example = TRUE)
  )
}

.sjos_injected <- function() {
  memo_n_fixture(
    "sjos_injected",
    \() whep::build_sjos_nitrogen(data = .sjos_nitrogen_test_data())
  )
}

testthat::test_that("build_sjos_nitrogen(example = TRUE) returns every table", {
  out <- .sjos_example()
  testthat::expect_named(
    out,
    c(
      "surplus",
      "boundary_surplus",
      "boundary_pathway",
      "nourishment",
      "scatter",
      "sjos_class",
      "footprint"
    )
  )
  testthat::expect_named(out$boundary_surplus, c("grid", "country"))
  testthat::expect_named(
    out$footprint,
    c("fp_all", "fp_food", "target_class_diag")
  )
})

testthat::test_that("the footprint carries the consumer's nourishment class", {
  out <- .sjos_example()
  expected <- out$nourishment |>
    dplyr::select(
      "year",
      target_polity_code = "polity_code",
      expected = "nourish"
    )
  for (tbl in c("fp_all", "fp_food")) {
    fp <- out$footprint[[tbl]]
    checked <- dplyr::left_join(
      fp,
      expected,
      by = c("year", "target_polity_code")
    )
    testthat::expect_equal(nrow(checked), nrow(fp))
    testthat::expect_identical(checked$target_nourish, checked$expected)
    testthat::expect_false(anyNA(fp$target_nourish))
  }
  testthat::expect_equal(
    sum(out$footprint$target_class_diag$n_flows_unclassified),
    0L
  )
  # The driver joins no consumer boundary class: that is decided per
  # country-year after aggregation, by the caller.
  testthat::expect_false(
    rlang::has_name(out$footprint$fp_all, "target_boundary_side")
  )
})

testthat::test_that("the consumer join leaves the producer columns unchanged", {
  out <- .sjos_injected()
  data <- .sjos_nitrogen_test_data()
  producer_only <- whep::build_sjos_n_footprint(
    exceedance = out$boundary_surplus$country,
    category = "exceedance",
    data = list(fp_flows = data$fp_flows, origin_classes = out$sjos_class)
  )
  # negative_critical is the driver's stamp of how negative critical surpluses
  # were treated, not a producer column, so it is dropped with target_nourish.
  for (tbl in c("fp_all", "fp_food")) {
    testthat::expect_identical(
      dplyr::select(
        out$footprint[[tbl]],
        -c("target_nourish", "negative_critical")
      ),
      producer_only[[tbl]]
    )
  }
})

testthat::test_that("every SJOS-N output table is non-empty", {
  out <- .sjos_example()
  tables <- .sjos_nitrogen_tables(out)
  for (nm in names(tables)) {
    testthat::expect_s3_class(tables[[nm]], "tbl_df")
    testthat::expect_gt(nrow(tables[[nm]]), 0)
  }
})

testthat::test_that("per-crop item_cbs_code survives through the chain", {
  testthat::skip_if_not_installed("pointblank")
  out <- .sjos_example()
  pointblank::expect_col_exists(out$surplus, "item_cbs_code")
  pointblank::expect_col_exists(out$boundary_surplus$grid, "item_cbs_code")
  pointblank::expect_col_exists(out$sjos_class, "item_cbs_code")
  # The footprint extension path carries item_cbs_code to the consumed crop.
  pointblank::expect_col_exists(out$footprint$fp_all, "item_cbs_code")
})

testthat::test_that("the scatter carries both normalized axes", {
  testthat::skip_if_not_installed("pointblank")
  out <- .sjos_example()
  pointblank::expect_col_exists(out$scatter, c("nourish_norm", "boundary_norm"))
  testthat::expect_true(all(is.finite(out$scatter$nourish_norm)))
  testthat::expect_true(all(is.finite(out$scatter$boundary_norm)))
})

testthat::test_that("the footprint conserves the country exceedance total", {
  out <- .sjos_example()
  country_total <- sum(out$boundary_surplus$country$exceedance_n_t)
  footprint_total <- sum(out$footprint$fp_all$impact_u)
  testthat::expect_gt(country_total, 0)
  testthat::expect_equal(footprint_total, country_total)
})

testthat::test_that("sjos_class values are valid sjos_levels", {
  out <- .sjos_example()
  testthat::expect_s3_class(out$sjos_class$sjos_class, "factor")
  testthat::expect_true(all(!is.na(out$sjos_class$sjos_class)))
  testthat::expect_true(all(
    as.character(out$sjos_class$sjos_class) %in% whep::sjos_levels$level
  ))
  # The fixture is built to exercise both boundary sides.
  testthat::expect_setequal(
    unique(out$sjos_class$boundary_side),
    c("Exceedance", "Within_boundary")
  )
})

testthat::test_that("an injected coherent data fixture composes cleanly", {
  testthat::skip_if_not_installed("pointblank")
  out <- .sjos_injected()
  tables <- .sjos_nitrogen_tables(out)
  for (nm in names(tables)) {
    testthat::expect_gt(nrow(tables[[nm]]), 0)
  }
  # The one exceeding crop propagates from the grid to the classification.
  pointblank::expect_col_exists(out$sjos_class, "item_cbs_code")
  testthat::expect_true(any(out$sjos_class$boundary_side == "Exceedance"))
  testthat::expect_true(any(out$sjos_class$boundary_side == "Within_boundary"))
  # Conservation holds on the injected fixture too.
  testthat::expect_equal(
    sum(out$footprint$fp_all$impact_u),
    sum(out$boundary_surplus$country$exceedance_n_t)
  )
})

testthat::test_that("a real call without IO or traced flows aborts", {
  data <- .sjos_nitrogen_test_data()
  data$fp_flows <- NULL
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = data),
    "IO model|fp_flows|domestic"
  )
})

testthat::test_that("the composed band is the default and needs no network", {
  # build_sjos_nitrogen() now composes the nourishment band from its four
  # sourced terms. The example fixture therefore has to carry the age structure
  # and the habitual CV too, or the default path would reach UN DESA and
  # FAOSTAT from inside the suite (#490).
  testthat::local_mocked_bindings(
    read_wpp_population = function(...) {
      testthat::fail("read_wpp_population() reached from the example path")
    },
    read_habitual_cv = function(...) {
      testthat::fail("read_habitual_cv() reached from the example path")
    }
  )
  out <- whep::build_sjos_nitrogen(example = TRUE)
  testthat::expect_true(all(
    c("value_norm", "nourish") %in% names(out$nourishment)
  ))
  testthat::expect_false(any(is.na(out$nourishment$value_norm)))
})

testthat::test_that("the INJECTED path needs no network either", {
  # `example = TRUE` was guarded above; the injected-data path was not, and it
  # reaches the same two readers through the same default. It is the path every
  # other test in this file uses for the non-example chain, so a fixture that
  # omits `population_age` or `habitual_cv` puts a 29 MB download from
  # population.un.org inside `R CMD check` -- green on a warm cache, red the
  # day UN DESA is slow. Caught by the offline-tests job, which runs the suite
  # behind a dead proxy (#490).
  testthat::local_mocked_bindings(
    read_wpp_population = function(...) {
      testthat::fail("read_wpp_population() reached from the injected path")
    },
    read_habitual_cv = function(...) {
      testthat::fail("read_habitual_cv() reached from the injected path")
    }
  )
  out <- whep::build_sjos_nitrogen(data = .sjos_nitrogen_test_data())
  testthat::expect_gt(nrow(out$nourishment), 0)
  testthat::expect_false(any(is.na(out$nourishment$value_norm)))
})

testthat::test_that("the flat band stays selectable for sensitivity", {
  composed <- .sjos_example()
  flat <- whep::build_sjos_nitrogen(
    example = TRUE,
    nourishment_thresholds = "flat"
  )
  # Same supply, different thresholds: the scores must differ, or the switch is
  # doing nothing.
  testthat::expect_false(isTRUE(all.equal(
    composed$nourishment$value_norm,
    flat$nourishment$value_norm
  )))
})

testthat::test_that("an unknown threshold mode is rejected", {
  testthat::expect_error(
    whep::build_sjos_nitrogen(example = TRUE, nourishment_thresholds = "old"),
    "arg_match|must be one of|old"
  )
})

testthat::test_that("the quality tier is selectable from the driver", {
  # Tier 1a is the default; 1b and none stay reachable end to end, not only on
  # build_protein_quality(). Selecting one has to move the classification, or
  # the argument is decorative.
  tier_1a <- .sjos_example()
  tier_1b <- whep::build_sjos_nitrogen(
    example = TRUE,
    nourishment_band = list(quality_method = "digestibility_share")
  )
  uncorrected <- whep::build_sjos_nitrogen(
    example = TRUE,
    nourishment_band = list(quality_method = "none")
  )
  scores <- list(
    tier_1a$nourishment$value_norm,
    tier_1b$nourishment$value_norm,
    uncorrected$nourishment$value_norm
  )
  testthat::expect_false(isTRUE(all.equal(scores[[1]], scores[[2]])))
  testthat::expect_false(isTRUE(all.equal(scores[[2]], scores[[3]])))
  # Quality DIVIDES both bounds, so a lower quality raises the band and lowers
  # the score. Quality 1 is the maximum, which is why an uncorrected band is
  # the most generous of the three -- the understatement the ladder exists to
  # remove. Tier 1a sits above 1b because TRS 935's measured cereal
  # digestibility (0.86-0.88) beats the 0.80 plant class rate on mass.
  testthat::expect_true(all(scores[[3]] > scores[[1]]))
  testthat::expect_true(all(scores[[1]] > scores[[2]]))
})

testthat::test_that("the ceiling knob the band asks callers to sweep works", {
  # The band's own docs call `share` WHEP's own criterion and ask for a
  # sensitivity across it. That is only possible if the driver forwards it.
  base <- .sjos_example()
  strict <- whep::build_sjos_nitrogen(
    example = TRUE,
    nourishment_band = list(ceiling = list(multiple = 2, share = 0.25))
  )
  # A smaller tolerated share admits less supply, so the ceiling falls and the
  # normalized score rises.
  testthat::expect_true(all(
    strict$nourishment$value_norm > base$nourishment$value_norm
  ))
})

testthat::test_that("a mistyped band option aborts instead of being ignored", {
  # The worst case for a silently ignored knob is exactly this one: the sweep
  # runs, nothing moves, and the analysis reports insensitivity.
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      nourishment_band = list(quality = "digestibility_share")
    ),
    "unknown option"
  )
})

testthat::test_that("band options passed with the flat pair are reported", {
  # Same failure mode as a mistyped option, arriving by a different route: the
  # sweep runs, nothing moves, and it reads as insensitivity. A warning rather
  # than an abort, because comparing flat against composed from one shared
  # options list is legitimate.
  testthat::expect_warning(
    whep::build_sjos_nitrogen(
      example = TRUE,
      nourishment_thresholds = "flat",
      nourishment_band = list(ceiling = list(multiple = 2, share = 0.25))
    ),
    "does nothing"
  )
})

testthat::test_that("population defaults to read_population() (#484)", {
  # The nourishment axis and the per-capita scatter both divide by population.
  # Leaving it out of `data` must read it, over every year either axis covers,
  # and give exactly what injecting the same table gives.
  data <- .sjos_nitrogen_test_data()
  injected_pop <- data$population
  data$population <- NULL
  seen <- NULL
  testthat::local_mocked_bindings(
    read_population = function(years = NULL, ...) {
      seen <<- years
      injected_pop
    },
    read_wpp_population = function(...) {
      testthat::fail("read_wpp_population() reached from the injected path")
    },
    read_habitual_cv = function(...) {
      testthat::fail("read_habitual_cv() reached from the injected path")
    }
  )
  defaulted <- whep::build_sjos_nitrogen(data = data)
  injected <- whep::build_sjos_nitrogen(data = .sjos_nitrogen_test_data())
  testthat::expect_equal(seen, 2010L)
  for (tbl in c("nourishment", "scatter")) {
    testthat::expect_equal(
      dplyr::select(defaulted[[tbl]], -"method_population"),
      dplyr::select(injected[[tbl]], -"method_population")
    )
    testthat::expect_true(all(
      defaulted[[tbl]]$method_population == "read_population"
    ))
    testthat::expect_true(all(injected[[tbl]]$method_population == "supplied"))
  }
})

testthat::test_that("an injected population never reaches read_population()", {
  testthat::local_mocked_bindings(
    read_population = function(...) {
      testthat::fail("read_population() reached with population injected")
    },
    read_wpp_population = function(...) {
      testthat::fail("read_wpp_population() reached from the injected path")
    },
    read_habitual_cv = function(...) {
      testthat::fail("read_habitual_cv() reached from the injected path")
    }
  )
  out <- whep::build_sjos_nitrogen(data = .sjos_nitrogen_test_data())
  testthat::expect_gt(nrow(out$scatter), 0)
})

testthat::test_that("critical_loads is never read as critical (#1214)", {
  # R's `$` partially matches list names: without a `critical` entry,
  # `data$critical` returned the pathway-mode `critical_loads` table.
  data <- whep:::.sjos_n_example_data()
  data$critical <- NULL
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = data),
    "boundary surface are required"
  )
})

# ---- grassland_split forwarding (T09, issue #1285) -------------------------

testthat::test_that("'ara' output is unchanged by grassland_split (T09)", {
  # "ara" ignores grassland_split/grassland entirely
  # (build_n_boundary_exceedance()'s own `split` flag requires
  # land_use == "all"), so the driver's new default forwarding must produce
  # exactly what calling build_n_boundary_exceedance() the pre-T09 way (no
  # grassland_split/grassland argument at all) produced.
  data <- .sjos_nitrogen_test_data()
  surplus <- whep::calculate_n_surplus(data$balance)
  pre_t09 <- list(
    grid = whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = data$critical,
      land_use = "ara",
      resolution = "grid",
      metric = "surplus",
      actual_year = 2010L,
      critical_reference_year = 2010L
    ),
    country = whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = data$critical,
      land_use = "ara",
      resolution = "country",
      metric = "surplus",
      actual_year = 2010L,
      critical_reference_year = 2010L
    )
  )
  out <- whep::build_sjos_nitrogen(data = data)
  testthat::expect_equal(out$boundary_surplus$grid, pre_t09$grid)
  testthat::expect_equal(out$boundary_surplus$country, pre_t09$country)
})

testthat::test_that("'all' forwards grassland_split and grassland (T09)", {
  # Exercises .sjos_boundary_surplus() directly (the private composer),
  # mocking build_n_boundary_exceedance() to capture exactly what it
  # receives. The composer invokes build_n_boundary_exceedance() once for
  # "grid" and derives "country" from that grid via .nbx_resolve().
  data <- .sjos_nitrogen_test_data()
  data$critical$critical_land_use <- "all"
  grassland_stub <- list(
    classes = tibble::tibble(cell_id = 1L),
    extensive_budget = tibble::tibble(cell_id = 1L),
    critical_ara = tibble::tibble(cell_id = 1L),
    critical_igl = tibble::tibble(cell_id = 1L)
  )
  data$grassland <- grassland_stub
  surplus <- whep::calculate_n_surplus(data$balance)
  seen <- new.env(parent = emptyenv())
  seen$calls <- list()
  testthat::local_mocked_bindings(
    build_n_boundary_exceedance = function(
      ...,
      land_use,
      resolution,
      grassland_split,
      grassland
    ) {
      seen$calls[[resolution]] <- list(
        land_use = land_use,
        grassland_split = grassland_split,
        grassland = grassland
      )
      tibble::tibble()
    }
  )
  opts <- list(boundary_land_use = "all", grassland_split = "image_density")
  whep:::.sjos_boundary_surplus(surplus, data, opts)
  testthat::expect_named(seen$calls, "grid")
  testthat::expect_equal(seen$calls$grid$land_use, "all")
  testthat::expect_equal(seen$calls$grid$grassland_split, "image_density")
  testthat::expect_identical(seen$calls$grid$grassland, grassland_stub)
})

testthat::test_that("'all' + 'image_density' with no inputs aborts (T09)", {
  # Neither data$grassland (the split inputs directly) nor data$critical
  # (needed to match the ara/igl var and threshold) is supplied, so the
  # assembly cannot run and must abort rather than silently falling back --
  # entirely offline, since the abort fires before any real read.
  data <- .sjos_nitrogen_test_data()
  data$grassland <- NULL
  data$critical <- NULL
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = data, boundary_land_use = "all"),
    class = "whep_sjos_grassland_missing"
  )
})

testthat::test_that("'all' + grassland_split = 'none' skips the split (T09)", {
  data <- .sjos_nitrogen_test_data()
  data$critical$critical_land_use <- "all"
  out <- whep::build_sjos_nitrogen(
    data = data,
    boundary_land_use = "all",
    grassland_split = "none"
  )
  testthat::expect_gt(nrow(out$boundary_surplus$grid), 0)
  testthat::expect_true(all(
    out$boundary_surplus$grid$grassland_split == "none"
  ))
  testthat::expect_true(all(
    out$boundary_surplus$grid$method_grassland_split == "none"
  ))
})

testthat::test_that("negative_critical and the binding table thread through", {
  data <- .sjos_nitrogen_test_data()
  # The second cell's critical surplus becomes -40 kg/ha on 50 ha (-2 t)
  # against a 1 t harvest-removal surplus.
  data$critical$value[[2]] <- -40
  values <- list(
    de = c(60, 10),
    gw = c(50, 5),
    sw = c(55, -40),
    mi = c(50, -40)
  )
  layer <- function(value, threshold, var = "critical_n_surplus") {
    tibble::tibble(
      lon = c(0.25, 0.75),
      lat = 0.25,
      value = value,
      critical_var = var,
      critical_threshold = threshold,
      critical_land_use = "ara"
    )
  }
  data$critical_binding <- whep::build_critical_n_binding(
    purrr::imap(values, layer),
    purrr::map(
      c(de = "de", gw = "gw", sw = "sw"),
      \(threshold) layer(c(-5, 3), threshold, "exceedance")
    ),
    land_use = "ara"
  )
  keep <- whep::build_sjos_nitrogen(data = data)
  clamp <- whep::build_sjos_nitrogen(data = data, negative_critical = "clamp")
  second <- \(out) {
    dplyr::filter(out$boundary_surplus$country, item_cbs_code == 2513L)
  }
  testthat::expect_equal(second(keep)$exceedance_n_t, 3)
  testthat::expect_equal(second(keep)$within_boundary_n_t, -2)
  testthat::expect_equal(second(clamp)$exceedance_n_t, 1)
  testthat::expect_equal(second(clamp)$within_boundary_n_t, 0)
  for (out in list(keep, clamp)) {
    stamped <- list(
      out$boundary_surplus$grid,
      out$boundary_surplus$country,
      out$sjos_class,
      out$footprint$fp_all,
      out$footprint$fp_food
    )
    for (table in stamped) {
      testthat::expect_true(rlang::has_name(table, "negative_critical"))
    }
    stamp <- unique(unlist(purrr::map(stamped, "negative_critical")))
    testthat::expect_length(stamp, 1L)
    grid <- dplyr::arrange(out$boundary_surplus$grid, lon)
    testthat::expect_equal(
      grid$binding_threshold,
      c("groundwater", "surface_water")
    )
  }
  testthat::expect_equal(
    unique(clamp$boundary_surplus$grid$negative_critical),
    "clamp"
  )
  testthat::expect_equal(
    unique(keep$boundary_surplus$grid$negative_critical),
    "keep"
  )
})

testthat::test_that("country_table adds the country-year table and nothing else", {
  quiet <- \(...) {
    suppressMessages(suppressWarnings(whep::build_sjos_nitrogen(...)))
  }
  base <- .sjos_example()
  out <- quiet(example = TRUE, country_table = TRUE)

  # Off by default: the same elements as before the option existed.
  testthat::expect_named(
    base,
    c(
      "surplus",
      "boundary_surplus",
      "boundary_pathway",
      "nourishment",
      "scatter",
      "sjos_class",
      "footprint"
    )
  )
  testthat::expect_identical(out[names(base)], base)
  testthat::expect_named(out$country_table, c("country", "diagnostics"))

  # Two countries of the fixture (AFG-1919-2025, ARM-1991-2025): agricultural
  # land from data$ag_land, the boundary side after aggregation and the class
  # from the driver's own band.
  country <- out$country_table$country
  testthat::expect_equal(
    country$polity_code,
    c("AFG-1919-2025", "ARM-1991-2025")
  )
  testthat::expect_equal(country$ag_area_ha, c(160, 390))
  testthat::expect_equal(
    country$exceedance_n_t,
    dplyr::summarise(
      out$boundary_surplus$country,
      x = sum(.data$exceedance_n_t),
      .by = "polity_code"
    ) |>
      dplyr::arrange(.data$polity_code) |>
      dplyr::pull("x")
  )
  testthat::expect_equal(
    country$nourish,
    dplyr::arrange(out$nourishment, .data$polity_code)$nourish
  )
  testthat::expect_equal(
    as.character(country$sjos_class),
    paste(country$boundary_side, country$nourish)
  )
  testthat::expect_equal(country$boundary_side, rep("Within_boundary", 2))

  # The cut is passed through.
  low <- quiet(example = TRUE, country_table = TRUE, beyond_share_cut = 0.2)
  testthat::expect_equal(
    low$country_table$country$boundary_side,
    c("Within_boundary", "Exceedance")
  )
  testthat::expect_equal(
    low$country_table$country$beyond_share_cut,
    c(0.2, 0.2)
  )
})

testthat::test_that("optional elements can be left out with their inputs", {
  base <- .sjos_injected()
  data <- .sjos_nitrogen_test_data()
  data[c("critical_loads", "n_inputs", "fp_flows")] <- NULL
  core <- whep::build_sjos_nitrogen(data = data, include = character())
  testthat::expect_named(
    core,
    c("surplus", "boundary_surplus", "nourishment", "sjos_class")
  )
  testthat::expect_identical(core, base[names(core)])

  # Each element is left out on its own, and only it.
  for (element in c("pathway", "scatter", "footprint")) {
    kept <- setdiff(c("pathway", "scatter", "footprint"), element)
    out <- whep::build_sjos_nitrogen(
      data = .sjos_nitrogen_test_data(),
      include = kept
    )
    dropped <- c(
      pathway = "boundary_pathway",
      scatter = "scatter",
      footprint = "footprint"
    )[[element]]
    testthat::expect_identical(out, base[setdiff(names(base), dropped)])
  }

  # The default includes all three, and a misspelt element aborts.
  testthat::expect_identical(
    names(base),
    c(
      "surplus",
      "boundary_surplus",
      "boundary_pathway",
      "nourishment",
      "scatter",
      "sjos_class",
      "footprint"
    )
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = data, include = "pathways")
  )
  # Left out, the footprint no longer needs an IO model or traced flows.
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = data, include = "footprint"),
    "IO model or pre-traced flows"
  )
})

testthat::test_that("the composed band is returned only when asked for", {
  base <- .sjos_injected()
  data <- .sjos_nitrogen_test_data()
  with_band <- whep::build_sjos_nitrogen(
    data = data,
    include = c("pathway", "scatter", "footprint", "band")
  )
  # Asking for the band adds it and changes nothing else.
  testthat::expect_identical(
    names(with_band),
    append(names(base), "nourishment_band", after = 4L)
  )
  testthat::expect_identical(with_band[names(base)], base)
  # It is the band the nourishment axis was classified against: its floor and
  # ceiling put each country-year in the class the axis reports.
  band <- with_band$nourishment_band
  testthat::expect_true(all(
    c(
      "floor_g_cap_day",
      "ceiling_g_cap_day",
      "prevalence_protein_deficit",
      "prevalence_protein_excess",
      "people_under",
      "people_over"
    ) %in%
      names(band)
  ))
  axis <- dplyr::inner_join(
    base$nourishment,
    band,
    by = c("year", "area_code"),
    suffix = c("", ".band")
  )
  testthat::expect_equal(nrow(axis), nrow(base$nourishment))
  testthat::expect_equal(
    axis$value_norm,
    whep:::.nourish_normalize(
      axis$protein_g_cap_day,
      axis$floor_g_cap_day,
      axis$ceiling_g_cap_day
    )
  )
  # Rebuilt from the same four terms, it is build_nourishment_band() itself.
  entered <- whep:::.sjos_enter_data(data)
  supply <- whep::build_food_supply(method = "whep_native", data = entered$data)
  testthat::expect_identical(
    band,
    whep:::.sjos_exit_tbl(
      whep:::.sjos_band(entered$data, supply, list()),
      entered
    )
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      data = data,
      nourishment_thresholds = "flat",
      include = "band"
    ),
    "flat pair has"
  )
})

testthat::test_that("the shared SJOS-N fixtures were never mutated", {
  .sjos_example()
  .sjos_injected()
  expect_n_fixtures_unchanged("sjos_")
})

testthat::test_that("build_sjos_nitrogen helpers run on pure polity_code with parity", {
  to_pol <- function(df) {
    df |>
      dplyr::mutate(polity_code = "ARM-1991-2025") |>
      dplyr::select(-"area_code")
  }
  d_area <- .sjos_nitrogen_test_data()
  d_area$ag_land <- tibble::tibble(
    area_code = 1L,
    year = 2010L,
    area_ha = 150
  )
  d_pol <- d_area
  d_pol$balance <- to_pol(d_area$balance)
  d_pol$cbs_food <- to_pol(d_area$cbs_food)
  d_pol$ag_land <- to_pol(d_area$ag_land)

  # Protein by item runs natively on polity_code without area_code.
  prot_pol <- whep:::.sjos_protein_by_item(d_pol)
  testthat::expect_true("polity_code" %in% names(prot_pol))
  testthat::expect_false("area_code" %in% names(prot_pol))
  testthat::expect_gt(sum(prot_pol$protein_t), 0)

  # Surplus, boundary_surplus, boundary_pathway, fp_flows fixture, and country
  # table all run end-to-end on pure polity_code with exact parity.
  opts <- list(
    surplus_method = "harvest_removal",
    boundary_land_use = "ara",
    grassland_split = "none",
    negative_critical = "keep",
    nh3_source = "soil",
    footprint_category = "exceedance",
    beyond_share_cut = 0.5
  )
  surp_area <- whep::calculate_n_surplus(d_area$balance)
  surp_pol <- whep::calculate_n_surplus(d_pol$balance)
  bnd_area <- whep:::.sjos_boundary_surplus(surp_area, d_area, opts)
  bnd_pol <- whep:::.sjos_boundary_surplus(surp_pol, d_pol, opts)
  testthat::expect_false("area_code" %in% names(bnd_pol$country))
  testthat::expect_equal(
    bnd_pol$country$exceedance_n_t,
    bnd_area$country$exceedance_n_t
  )

  pw_area <- whep:::.sjos_boundary_pathway(d_area, opts)
  pw_pol <- whep:::.sjos_boundary_pathway(d_pol, opts)
  testthat::expect_false("area_code" %in% names(pw_pol))
  testthat::expect_equal(pw_pol$exceedance_air_n_t, pw_area$exceedance_air_n_t)

  fl_pol <- whep:::.sjos_fp_flows_fixture(bnd_pol$country, "exceedance")
  testthat::expect_true(all(fl_pol$origin_polity_code == "ARM-1991-2025"))
  testthat::expect_true(all(fl_pol$target_polity_code == "ARM-1991-2025"))
  testthat::expect_equal(
    sum(fl_pol$value),
    sum(bnd_pol$country$exceedance_n_t)
  )

  nourish_pol <- tibble::tibble(
    year = 2010L,
    polity_code = "ARM-1991-2025",
    nourish = "Adequate"
  )
  ct_pol <- whep:::.sjos_country_table(
    bnd_pol$grid,
    surp_pol,
    d_pol,
    nourish_pol,
    opts
  )
  testthat::expect_true("polity_code" %in% names(ct_pol$country))
  testthat::expect_false("area_code" %in% names(ct_pol$country))
  testthat::expect_equal(
    ct_pol$country$exceedance_n_t,
    sum(bnd_pol$country$exceedance_n_t)
  )

  # .sjos_read_population resolves legacy population to polity_code when caller
  # data carry pure polity_code.
  testthat::local_mocked_bindings(
    read_population = function(years) {
      tibble::tibble(year = 2010L, area_code = 1L, population = 3e6)
    },
    .package = "whep"
  )
  pop_pol <- whep:::.sjos_read_population(d_pol)
  testthat::expect_named(pop_pol, c("year", "polity_code", "population"))
  testthat::expect_identical(pop_pol$polity_code, "ARM-1991-2025")
})

testthat::test_that("build_sjos_nitrogen stamps FBS provenance and supports opt-in non_fbs exclusion (#1563)", {
  data <- whep:::.sjos_n_example_data()
  base <- whep::build_sjos_nitrogen(data = data, include = character())
  testthat::expect_true(all(
    c("food_item_count", "food_balance_source") %in% names(base$nourishment)
  ))
  testthat::expect_true(all(base$nourishment$food_balance_source == "unknown"))

  cov <- tibble::tibble(year = 2010L, polity_code = "ARM-1991-2025")
  kept <- whep::build_sjos_nitrogen(
    data = c(data, list(fbs_coverage = cov)),
    include = character(),
    non_fbs = "keep"
  )
  testthat::expect_identical(
    kept$nourishment$protein_g_cap_day,
    base$nourishment$protein_g_cap_day
  )
  src <- stats::setNames(
    kept$nourishment$food_balance_source,
    kept$nourishment$reporting_polity_code
  )
  testthat::expect_identical(unname(src["ARM-1991-2025"]), "fbs_anchored")
  testthat::expect_identical(unname(src["AFG-1919-2025"]), "whep_assembled")

  excl <- whep::build_sjos_nitrogen(
    data = c(data, list(fbs_coverage = cov)),
    include = character(),
    non_fbs = "exclude"
  )
  testthat::expect_equal(
    excl$nourishment$reporting_polity_code,
    "ARM-1991-2025"
  )
  testthat::expect_true(all(
    excl$nourishment$food_balance_source == "fbs_anchored"
  ))

  testthat::expect_error(
    whep::build_sjos_nitrogen(
      data = data,
      include = character(),
      non_fbs = "exclude"
    ),
    class = "whep_food_missing_fbs_coverage"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      data = data,
      include = character(),
      non_fbs = "invalid"
    ),
    "must be one of|invalid"
  )
})

testthat::test_that(".sjos_boundary_surplus and .sjos_protein_by_item preserve parity and restricted provenance", {
  data <- .sjos_nitrogen_test_data()
  surplus <- whep::calculate_n_surplus(data$balance)
  for (neg in c("keep", "clamp")) {
    opts <- list(
      boundary_land_use = "ara",
      grassland_split = "none",
      negative_critical = neg
    )
    bnd <- whep:::.sjos_boundary_surplus(surplus, data, opts)
    ref_country <- whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = data$critical,
      land_use = "ara",
      resolution = "country",
      metric = "surplus",
      actual_year = 2010L,
      critical_reference_year = 2010L,
      grassland_split = "none",
      negative_critical = neg
    )
    testthat::expect_equal(bnd$country, ref_country)
  }

  # Restricted provenance survives country aggregation and GForce protein sum
  surp_r <- whep::whep_carry_access(
    dplyr::mutate(surplus, data_access = "restricted")
  )
  bnd_r <- whep:::.sjos_boundary_surplus(
    surp_r,
    data,
    list(
      boundary_land_use = "ara",
      grassland_split = "none",
      negative_critical = "clamp"
    )
  )
  testthat::expect_identical(
    whep::whep_data_access(bnd_r$country),
    "restricted"
  )

  cbs_food_r <- whep::whep_carry_access(
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~food_t, ~data_access,
      2010L, "ARM-1991-2025", 2511L,          1000,    "restricted",
      2010L, "ARM-1991-2025", 2511L,          500,     "restricted"
    )
  )
  prot_r <- whep:::.sjos_protein_by_item(list(cbs_food = cbs_food_r))
  testthat::expect_identical(whep::whep_data_access(prot_r), "restricted")
  testthat::expect_identical(nrow(prot_r), 1L)
  testthat::expect_gt(prot_r$protein_t, 0)
})
