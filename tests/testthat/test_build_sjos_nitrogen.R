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

# ---- Invariant audit & regression tests ------------------------------------

.sjos_mark_restricted <- function(df) {
  out <- whep::whep_carry_access(
    dplyr::mutate(df, data_access = "restricted")
  )
  dplyr::select(out, -"data_access")
}

.sjos_native_fixture <- function() {
  ex <- whep:::.sjos_n_example_data()
  c(
    ex,
    list(
      fp_flows = tibble::tribble(
        ~year, ~origin_polity_code, ~origin_item, ~target_polity_code,
        ~target_item, ~target_fd, ~value,
        2010L, "ARM-1991-2025",     2511L,        "ARM-1991-2025",
        2511L,        "food",     10,
        2010L, "AFG-1919-2025",     2511L,        "AFG-1919-2025",
        2511L,        "food",     5
      ),
      manure_mgmt_nh3_n_t = tibble::tribble(
        ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year,
        ~manure_mgmt_nh3_n_t,
        0.25, 0.25, "ARM-1991-2025", 2511L,          2010L, 1.5
      ),
      fbs_coverage = tibble::tibble(
        year = 2010L,
        polity_code = c("ARM-1991-2025", "AFG-1919-2025")
      )
    )
  )
}

testthat::test_that("invalid arguments fail fast offline without network hits", {
  testthat::local_mocked_bindings(
    read_population = function(...) {
      testthat::fail("read_population() reached on invalid arguments")
    },
    read_wpp_population = function(...) {
      testthat::fail("read_wpp_population() reached on invalid arguments")
    },
    read_habitual_cv = function(...) {
      testthat::fail("read_habitual_cv() reached on invalid arguments")
    }
  )
  d_ok <- .sjos_native_fixture()
  d_nopop <- d_ok[setdiff(names(d_ok), "population")]

  testthat::expect_error(
    whep::build_sjos_nitrogen(data = NULL),
    "named list|list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = "bad"),
    "named list|list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = tibble::tibble()),
    "named list|list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = list()),
    "balance|Missing"
  )

  testthat::expect_error(
    whep::build_sjos_nitrogen(data = d_ok, example = NA),
    "TRUE|FALSE|logical|bool"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = d_ok, example = "yes"),
    "TRUE|FALSE|logical|bool"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(example = TRUE, country_table = NA),
    "TRUE|FALSE|logical|bool"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(example = TRUE, country_table = "yes"),
    "TRUE|FALSE|logical|bool"
  )

  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      boundary_land_use = c("ara", "all")
    ),
    "single string|must be"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      boundary_land_use = NA_character_
    ),
    "single string|must be|NA"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      nh3_source = "bogus",
      include = character()
    ),
    "must be one of|bogus"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      footprint_category = "bogus",
      include = character()
    ),
    "must be one of|bogus"
  )

  # Invalid options or missing balance abort before read_population() runs.
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      data = d_nopop,
      nourishment_band = list(bad_knob = 1)
    ),
    "unknown option"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = d_nopop, surplus_method = "bogus"),
    "must be one of|bogus"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = d_nopop, boundary_land_use = "bogus"),
    "must be one of|bogus"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      data = d_nopop[setdiff(names(d_nopop), "balance")]
    ),
    "balance|Missing"
  )
})

testthat::test_that(".sjos_band_options rejects non-lists and duplicate keys", {
  testthat::expect_error(
    whep::build_sjos_nitrogen(example = TRUE, nourishment_band = NULL),
    "list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(example = TRUE, nourishment_band = 42),
    "list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(example = TRUE, nourishment_band = character(0)),
    "list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      nourishment_band = c(shortfall = 0.05)
    ),
    "list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      nourishment_band = tibble::tibble(shortfall = 0.05)
    ),
    "list"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      example = TRUE,
      nourishment_band = list(shortfall = 0.05, shortfall = 0.10)
    ),
    "duplicate"
  )
})

testthat::test_that("exact list indexing prevents partial matching and NULL fp_flows", {
  ex <- whep:::.sjos_n_example_data()

  # `io_meta` must never match `data$io`, and explicit `fp_flows = NULL`
  # must abort with the missing-footprint message.
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      data = c(ex, list(io_meta = list(note = "not_io")))
    ),
    "IO model or pre-traced flows"
  )
  testthat::expect_error(
    whep::build_sjos_nitrogen(data = c(ex, list(fp_flows = NULL))),
    "IO model or pre-traced flows"
  )

  # Sibling `*_extra` slots must never match optional `dispersion`,
  # `protein_supply`, `items_full`, or `biomass_coefs`.
  d_extra <- c(
    .sjos_native_fixture(),
    list(
      dispersion_extra = "not_a_df",
      protein_supply_extra = "not_a_df"
    )
  )
  out_extra <- whep::build_sjos_nitrogen(
    data = d_extra,
    include = c("band", "footprint")
  )
  testthat::expect_gt(nrow(out_extra$nourishment_band), 0L)

  d_items <- .sjos_native_fixture()
  d_items$items_full <- NULL
  d_items$items_full_extra <- "not_a_df"
  out_items <- suppressWarnings(whep::build_sjos_nitrogen(
    data = d_items,
    include = character()
  ))
  testthat::expect_gt(nrow(out_items$nourishment), 0L)
})

testthat::test_that("data.table inputs run safely without mutation or selfref leaks", {
  to_dt <- function(d) {
    lapply(d, function(x) {
      if (is.data.frame(x)) {
        data.table::as.data.table(x)
      } else if (is.list(x)) {
        lapply(x, function(y) {
          if (is.data.frame(y)) data.table::as.data.table(y) else y
        })
      } else {
        x
      }
    })
  }
  snap_dt <- function(d) {
    lapply(d, function(x) {
      if (data.table::is.data.table(x)) {
        data.table::copy(x)
      } else if (is.list(x)) {
        lapply(x, function(y) {
          if (data.table::is.data.table(y)) data.table::copy(y) else y
        })
      } else {
        x
      }
    })
  }
  assert_no_dt <- function(obj) {
    if (is.data.frame(obj)) {
      testthat::expect_s3_class(obj, "tbl_df")
      testthat::expect_false(data.table::is.data.table(obj))
      testthat::expect_null(attr(obj, ".internal.selfref"))
    } else if (is.list(obj)) {
      lapply(obj, assert_no_dt)
    }
  }

  # Native polity_code with every input table as a data.table.
  d_nat <- .sjos_native_fixture()
  ref_nat <- suppressMessages(suppressWarnings(whep::build_sjos_nitrogen(
    data = d_nat,
    nh3_source = "total_agricultural",
    country_table = TRUE,
    include = c("pathway", "scatter", "footprint", "band")
  )))
  d_nat_dt <- to_dt(d_nat)
  d_nat_snap <- snap_dt(d_nat_dt)
  got_nat <- suppressMessages(suppressWarnings(whep::build_sjos_nitrogen(
    data = d_nat_dt,
    nh3_source = "total_agricultural",
    country_table = TRUE,
    include = c("pathway", "scatter", "footprint", "band")
  )))
  testthat::expect_identical(got_nat, ref_nat)
  assert_no_dt(got_nat)
  for (nm in names(d_nat_dt)) {
    if (data.table::is.data.table(d_nat_dt[[nm]])) {
      testthat::expect_identical(d_nat_dt[[nm]], d_nat_snap[[nm]])
    }
  }

  # Legacy area_code with data.table inputs.
  d_leg <- .sjos_nitrogen_test_data()
  d_leg$ag_land <- tibble::tibble(area_code = 1L, year = 2010L, area_ha = 150)
  ref_leg <- suppressMessages(suppressWarnings(whep::build_sjos_nitrogen(
    data = d_leg,
    country_table = TRUE,
    include = c("pathway", "scatter", "footprint", "band")
  )))
  d_leg_dt <- to_dt(d_leg)
  d_leg_snap <- snap_dt(d_leg_dt)
  got_leg <- suppressMessages(suppressWarnings(whep::build_sjos_nitrogen(
    data = d_leg_dt,
    country_table = TRUE,
    include = c("pathway", "scatter", "footprint", "band")
  )))
  testthat::expect_identical(got_leg, ref_leg)
  assert_no_dt(got_leg)
  for (nm in names(d_leg_dt)) {
    if (data.table::is.data.table(d_leg_dt[[nm]])) {
      testthat::expect_identical(d_leg_dt[[nm]], d_leg_snap[[nm]])
    }
  }

  # Direct .sjos_country_from_grid() with a data.table grid.
  grid_dt <- data.table::as.data.table(ref_nat$boundary_surplus$grid)
  grid_snap <- data.table::copy(grid_dt)
  ctry_dt <- whep:::.sjos_country_from_grid(grid_dt, ref_nat$surplus)
  testthat::expect_identical(ctry_dt, ref_nat$boundary_surplus$country)
  testthat::expect_identical(grid_dt, grid_snap)
  assert_no_dt(ctry_dt)
})

testthat::test_that("restricted provenance propagates across all SJOS-N boundaries", {
  d_base <- .sjos_native_fixture()
  run_all <- function(d, nh3 = "soil", thr = "composed", inc = NULL) {
    if (is.null(inc)) {
      inc <- if (thr == "flat") {
        c("pathway", "scatter", "footprint")
      } else {
        c("pathway", "scatter", "footprint", "band")
      }
    }
    suppressMessages(suppressWarnings(whep::build_sjos_nitrogen(
      data = d,
      nh3_source = nh3,
      nourishment_thresholds = thr,
      country_table = TRUE,
      include = inc
    )))
  }

  # Public inputs remain unmarked ("unknown").
  pub <- run_all(d_base)
  testthat::expect_identical(whep::whep_data_access(pub), "unknown")

  # Balance / critical -> surplus/boundary, sjos_class, footprint, country_table
  for (slot in c("balance", "critical")) {
    d <- d_base
    d[[slot]] <- .sjos_mark_restricted(d[[slot]])
    out <- run_all(d)
    for (tbl in list(
      out$boundary_surplus$grid,
      out$boundary_surplus$country,
      out$sjos_class,
      out$footprint$fp_all,
      out$footprint$fp_food,
      out$footprint$target_class_diag,
      out$country_table$country,
      out$country_table$diagnostics
    )) {
      testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    }
  }

  # Pathway-specific restricted inputs: critical_loads & manure_mgmt_nh3_n_t
  d_cl <- d_base
  d_cl$critical_loads$crit_nh3_emission <- .sjos_mark_restricted(
    d_cl$critical_loads$crit_nh3_emission
  )
  out_cl <- run_all(d_cl)
  testthat::expect_identical(
    whep::whep_data_access(out_cl$boundary_pathway),
    "restricted"
  )

  d_mm <- d_base
  d_mm$manure_mgmt_nh3_n_t <- .sjos_mark_restricted(d_mm$manure_mgmt_nh3_n_t)
  out_mm <- run_all(d_mm, nh3 = "total_agricultural")
  testthat::expect_identical(
    whep::whep_data_access(out_mm$boundary_pathway),
    "restricted"
  )

  # Nourishment inputs -> nourishment, band, scatter, sjos_class, footprint,
  # and both country_table tables (composed AND flat modes).
  nour_slots <- c(
    "cbs_food",
    "population",
    "population_age",
    "habitual_cv",
    "biomass_coefs",
    "items_full",
    "fbs_coverage"
  )
  for (slot in nour_slots) {
    d <- d_base
    d[[slot]] <- .sjos_mark_restricted(d[[slot]])
    out <- run_all(d)
    for (tbl in list(
      out$nourishment,
      out$nourishment_band,
      out$scatter,
      out$sjos_class,
      out$footprint$fp_all,
      out$footprint$fp_food,
      out$footprint$target_class_diag,
      out$country_table$country,
      out$country_table$diagnostics
    )) {
      testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    }
  }

  # Flat mode nourishment restricted propagation
  d_flat <- d_base
  d_flat$cbs_food <- .sjos_mark_restricted(d_flat$cbs_food)
  out_flat <- run_all(d_flat, thr = "flat")
  for (tbl in list(
    out_flat$nourishment,
    out_flat$scatter,
    out_flat$sjos_class,
    out_flat$footprint$fp_all,
    out_flat$country_table$country,
    out_flat$country_table$diagnostics
  )) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  }

  # ag_land restricted -> country_table$country & diagnostics
  d_ag <- d_base
  d_ag$ag_land <- .sjos_mark_restricted(d_ag$ag_land)
  out_ag <- run_all(d_ag)
  testthat::expect_identical(
    whep::whep_data_access(out_ag$country_table$country),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_ag$country_table$diagnostics),
    "restricted"
  )

  # Legacy area_code exit preserves restricted provenance
  d_leg <- .sjos_nitrogen_test_data()
  d_leg$ag_land <- tibble::tibble(area_code = 1L, year = 2010L, area_ha = 150)
  d_leg$cbs_food <- .sjos_mark_restricted(d_leg$cbs_food)
  out_leg <- run_all(d_leg)
  for (tbl in list(
    out_leg$nourishment,
    out_leg$nourishment_band,
    out_leg$scatter,
    out_leg$sjos_class,
    out_leg$footprint$fp_all,
    out_leg$country_table$country,
    out_leg$country_table$diagnostics
  )) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  }
})

testthat::test_that(".sjos_enter_data normalizes habitual_cv and fbs_coverage on legacy area_code", {
  ex <- whep:::.sjos_n_example_data()
  to_unmapped <- function(df) {
    df |>
      dplyr::filter(.data$polity_code == "ARM-1991-2025") |>
      dplyr::mutate(area_code = 99999L) |>
      dplyr::select(-"polity_code")
  }
  d_unm <- list(
    balance = to_unmapped(ex$balance),
    critical = ex$critical,
    critical_loads = ex$critical_loads,
    cbs_food = to_unmapped(ex$cbs_food),
    population = to_unmapped(ex$population),
    population_age = to_unmapped(ex$population_age),
    habitual_cv = to_unmapped(ex$habitual_cv),
    n_inputs = to_unmapped(ex$n_inputs),
    ag_land = to_unmapped(ex$ag_land),
    biomass_coefs = ex$biomass_coefs,
    items_full = ex$items_full,
    fbs_coverage = tibble::tibble(year = 2010L, area_code = 99999L),
    fp_flows = tibble::tribble(
      ~year, ~origin_area, ~origin_item, ~target_area, ~target_item,
      ~target_fd, ~value,
      2010L, 99999L,       2511L,        99999L,       2511L,
      "food",     10
    )
  )
  out <- suppressMessages(whep::build_sjos_nitrogen(
    data = d_unm,
    country_table = TRUE,
    include = c("pathway", "scatter", "footprint", "band")
  ))
  testthat::expect_identical(nrow(out$nourishment_band), 1L)
  testthat::expect_true(is.finite(out$nourishment_band$floor_g_cap_day))
  testthat::expect_false(anyNA(out$nourishment$nourish))
  testthat::expect_identical(
    out$nourishment$food_balance_source,
    "fbs_anchored"
  )
})

testthat::test_that("year and grassland-critical validation fails fast without warnings or disk reads", {
  ex <- whep:::.sjos_n_example_data()
  surp <- whep::calculate_n_surplus(ex$balance)
  opts <- list(
    boundary_land_use = "ara",
    grassland_split = "none",
    negative_critical = "keep"
  )

  for (bad_yr in list(Inf, -Inf, NaN, 2010.5, 1e12, "abc")) {
    s_bad <- dplyr::mutate(surp, year = bad_yr)
    testthat::expect_no_warning(
      testthat::expect_error(
        whep:::.sjos_exceedance(s_bad, ex, opts, "grid", NULL),
        "actual-pressure year"
      )
    )
  }

  # Multi-year surplus & invalid critical metadata abort before any disk read.
  testthat::local_mocked_bindings(
    .resolve_critical_n_dir = function(...) {
      testthat::fail(".resolve_critical_n_dir() reached on invalid input")
    },
    build_grassland_intensity_classes = function(...) {
      testthat::fail(
        "build_grassland_intensity_classes() reached on invalid input"
      )
    }
  )
  s_2yr <- surp
  s_2yr$year[1L] <- 2011L
  d_all <- ex
  d_all$critical$critical_land_use <- "all"
  testthat::expect_error(
    whep:::.sjos_boundary_surplus(
      s_2yr,
      d_all,
      list(
        boundary_land_use = "all",
        grassland_split = "image_density",
        negative_critical = "keep"
      )
    ),
    "one explicit actual-pressure year"
  )

  d_crit0 <- ex
  d_crit0$critical <- ex$critical[0L, ]
  testthat::expect_error(
    whep:::.sjos_grassland_inputs(surp, d_crit0),
    "critical_var|single"
  )

  d_crit2 <- ex
  d_crit2$critical$critical_var[1L] <- "other_var"
  testthat::expect_error(
    whep:::.sjos_grassland_inputs(surp, d_crit2),
    "critical_var|single"
  )

  d_crit_na <- ex
  d_crit_na$critical$critical_threshold[1L] <- NA_character_
  testthat::expect_error(
    whep:::.sjos_grassland_inputs(surp, d_crit_na),
    "critical_threshold|single"
  )
})

testthat::test_that(".sjos_protein_by_item validates cbs_food schema cleanly", {
  ex <- whep:::.sjos_n_example_data()
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.sjos_protein_by_item(list()),
      "cbs_food|data frame"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.sjos_protein_by_item(list(
        cbs_food = tibble::tibble(
          year = 2010L,
          area_code = 1L,
          item_cbs_code = 2511L,
          food_t = 100
        ),
        items_full = ex$items_full,
        biomass_coefs = ex$biomass_coefs
      )),
      "polity_code"
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.sjos_protein_by_item(list(
        cbs_food = tibble::tibble(
          year = integer(),
          area_code = integer(),
          item_cbs_code = integer(),
          food_t = numeric()
        ),
        items_full = ex$items_full,
        biomass_coefs = ex$biomass_coefs
      )),
      "polity_code"
    )
  )
})

testthat::test_that(".sjos_read_population respects include and skips network on 0-row cbs_food", {
  ex <- whep:::.sjos_n_example_data()
  rec <- new.env(parent = emptyenv())
  rec$calls <- 0L
  rec$years <- NULL
  testthat::local_mocked_bindings(
    read_population = function(years = NULL, ...) {
      rec$calls <- rec$calls + 1L
      rec$years <- years
      ex$population
    }
  )

  # Excluding scatter must not pull n_inputs years into read_population().
  d_no_scat <- ex
  d_no_scat$population <- NULL
  d_no_scat$n_inputs <- dplyr::bind_rows(
    ex$n_inputs,
    dplyr::mutate(ex$n_inputs, year = 1995L)
  )
  out_ns <- whep::build_sjos_nitrogen(data = d_no_scat, include = character())
  testthat::expect_identical(rec$calls, 1L)
  testthat::expect_identical(rec$years, 2010L)
  testthat::expect_gt(nrow(out_ns$nourishment), 0L)

  # 0-row cbs_food with scatter excluded must never call read_population().
  rec$calls <- 0L
  d_empty <- ex
  d_empty$population <- NULL
  d_empty$cbs_food <- ex$cbs_food[0L, ]
  d_empty$n_inputs <- NULL
  out_empty <- whep::build_sjos_nitrogen(
    data = d_empty,
    nourishment_thresholds = "flat",
    include = character()
  )
  testthat::expect_identical(rec$calls, 0L)
  testthat::expect_identical(nrow(out_empty$nourishment), 0L)
})

testthat::test_that(".sjos_fp_flows_fixture handles legacy area_code and restricted provenance", {
  ex_out <- .sjos_example()
  leg_exc <- ex_out$boundary_surplus$country |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$polity_code == "ARM-1991-2025",
        1L,
        2L
      )
    ) |>
    dplyr::select(-"polity_code") |>
    .sjos_mark_restricted()

  flows <- whep:::.sjos_fp_flows_fixture(leg_exc, "exceedance")
  testthat::expect_true(all(c("origin_area", "target_area") %in% names(flows)))
  testthat::expect_equal(sum(flows$value), sum(leg_exc$exceedance_n_t))
  testthat::expect_identical(whep::whep_data_access(flows), "restricted")
})

testthat::test_that("SJOS-N accounting and conservation invariants hold across modes", {
  for (sm in c("harvest_removal", "full_balance")) {
    for (nc in c("keep", "clamp")) {
      out <- suppressMessages(suppressWarnings(whep::build_sjos_nitrogen(
        example = TRUE,
        surplus_method = sm,
        negative_critical = nc,
        country_table = TRUE,
        include = c("pathway", "scatter", "footprint", "band")
      )))
      g <- out$boundary_surplus$grid
      c_tbl <- out$boundary_surplus$country
      ct <- out$country_table$country

      # Exact grid-to-country conservation & decomposition identity.
      testthat::expect_equal(sum(g$actual_n_t), sum(c_tbl$actual_n_t))
      testthat::expect_equal(sum(g$exceedance_n_t), sum(c_tbl$exceedance_n_t))
      testthat::expect_equal(
        sum(g$within_boundary_n_t),
        sum(c_tbl$within_boundary_n_t)
      )
      testthat::expect_equal(
        g$exceedance_n_t + g$within_boundary_n_t,
        g$actual_n_t
      )
      testthat::expect_equal(
        c_tbl$exceedance_n_t + c_tbl$within_boundary_n_t,
        c_tbl$actual_n_t
      )
      testthat::expect_equal(sum(ct$exceedance_n_t), sum(c_tbl$exceedance_n_t))

      # Classification matches country rows 1-to-1 and agrees with nourish axis.
      testthat::expect_identical(nrow(out$sjos_class), nrow(c_tbl))
      testthat::expect_identical(
        as.character(out$sjos_class$sjos_class),
        paste(out$sjos_class$boundary_side, out$sjos_class$nourish)
      )

      # Footprint conservation and food subset invariant.
      testthat::expect_equal(
        sum(out$footprint$fp_all$impact_u),
        sum(c_tbl$exceedance_n_t)
      )
      testthat::expect_identical(
        out$footprint$fp_food,
        dplyr::filter(out$footprint$fp_all, .data$target_fd == "food")
      )

      # Protein-by-item conservation against per-capita food supply.
      ex <- whep:::.sjos_n_example_data()
      prot_item <- whep:::.sjos_protein_by_item(ex) |>
        dplyr::summarise(
          prot_t = sum(.data$protein_t),
          .by = c("year", "polity_code")
        )
      chk <- dplyr::inner_join(
        out$nourishment,
        prot_item,
        by = c("year", "polity_code")
      )
      testthat::expect_equal(
        chk$protein_g_cap_day * chk$population * 365 / 1e6,
        chk$prot_t
      )
    }
  }

  # Footprint category conservation for within_boundary and production.
  for (cat_nm in c("within_boundary", "production")) {
    out_c <- whep::build_sjos_nitrogen(
      example = TRUE,
      footprint_category = cat_nm,
      include = "footprint"
    )
    col_nm <- if (cat_nm == "production") {
      "production_n_t"
    } else {
      "within_boundary_n_t"
    }
    testthat::expect_equal(
      sum(out_c$footprint$fp_all$impact_u),
      sum(out_c$boundary_surplus$country[[col_nm]])
    )
  }
})
