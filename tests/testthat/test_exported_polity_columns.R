# Every area-keyed export must say WHICH TERRITORY its rows belong to.
#
# A row keyed only by `area_code` is attributable but not self-describing: the
# caller has to re-join the crosswalk to learn whose territory it is, and to
# learn whether that territory has a polygon. whep#424 censused this. Of the
# exports that take `example = TRUE` and return an area-keyed frame, 10 carried
# the reporting-polity columns and 22 did not; re-running the census on `main`
# after that measurement gave 28 without, because six exports added since then
# joined the gap. PR #382 pinned the 22 as a deliberate boundary. This test is
# the inversion of that pin: the contract is now that an area-keyed export
# carries the columns, and the exceptions are three named functions, each with a
# reason that this test checks rather than trusts.
#
# It is pinned by IDENTITY, not by count: "3 exceptions" would still pass if one
# export silently lost its columns while another gained them. And it deliberately
# does NOT skip on CI -- a gate that only runs on a developer's laptop is how the
# boundary drifted by six exports in the first place. All 73 example paths are
# hardcoded fixtures or pure computation over them, no network and no rasters, so
# running them all costs seconds.

# Exported functions that can be run cheaply, via their `example` argument.
.exports_with_example <- function() {
  ns <- asNamespace("whep")
  ex <- getNamespaceExports("whep")
  fns <- ex[vapply(ex, function(n) is.function(get(n, envir = ns)), logical(1))]
  sort(fns[vapply(
    fns,
    function(n) "example" %in% names(formals(get(n, envir = ns))),
    logical(1)
  )])
}

.run_example <- function(name) {
  tryCatch(
    suppressWarnings(suppressMessages(
      do.call(getExportedValue("whep", name), list(example = TRUE))
    )),
    error = function(e) NULL
  )
}

# "with_polity" / "without_polity" / "not_area_keyed" / "not_a_frame", using the
# same area-column patterns and the same polity-column test as the whep#424
# census, so the numbers in this file are comparable to the ones in the issue.
.classify_export <- function(name) {
  out <- .run_example(name)
  if (is.null(out)) {
    return("unavailable")
  }
  frame <- tryCatch(as.data.frame(out), error = function(e) NULL)
  if (is.null(frame)) {
    return("not_a_frame")
  }
  nm <- names(frame)
  area <- grepl(
    "^(area|area_code|area_name|country|iso3c?|region|sub_territory)$",
    nm,
    ignore.case = TRUE
  )
  if (!any(area)) {
    return("not_area_keyed")
  }
  if (any(grepl("polity", nm, ignore.case = TRUE))) {
    "with_polity"
  } else {
    "without_polity"
  }
}

testthat::test_that("area-keyed exports carry the reporting-polity columns", {
  fns <- .exports_with_example()
  # Non-vacuous: a tiny export set would make every assertion below meaningless.
  testthat::expect_gt(length(fns), 50L)

  kinds <- vapply(fns, .classify_export, character(1))
  # No export's example path may error: an unavailable one would silently drop
  # out of both sets below and hide a regression.
  testthat::expect_setequal(intersect(kinds, "unavailable"), character())

  without <- sort(names(kinds)[kinds == "without_polity"])
  testthat::expect_setequal(
    without,
    c(
      # Footprints aggregated over time. They have no `year`, so resolving a
      # polity means CHOOSING one, which is a modelling decision and not
      # plumbing. Left out until that convention is decided.
      "build_grazing_feed_footprint",
      "build_land_balance_footprint",
      # read_spam_yields() is a faithful low-level reader of SPAM's own
      # `iso3` codes, on a multi-year vintage average ("avg(2009-2011)" for
      # SPAM2010) rather than a single reporting year -- resolving a polity
      # needs choosing which year backs that average, the same "choosing a
      # year is a modelling decision" shape as the two exceptions above.
      # Mapping SPAM's countries (and crops) onto WHEP's own codes is
      # build_regime_yield_ratio()'s job (issue #1233), not this reader's.
      "read_spam_yields"
    )
  )

  # And the exports that must carry them, by name, so one cannot quietly lose
  # its columns while a new export joins the exception list. These are the 25
  # widened for whep#424 plus the 10 that already complied.
  with_polity <- names(kinds)[kinds == "with_polity"]
  testthat::expect_true(all(
    c(
      "build_ag_land_support",
      "build_carbon_balance",
      "build_carbon_inputs",
      "build_crop_soil_n2o_extension",
      "build_crop_water_use",
      "build_energy_co2_extension",
      "build_feed_demand",
      "build_feed_intake_local",
      "build_food_supply",
      "build_grass_natural_carbon_inputs",
      "build_grassland_land_extension",
      "build_livestock_ghg_extension",
      "build_n_boundary_exceedance",
      "build_n_deposition",
      "build_n_inputs",
      "build_n_pathway_exceedance",
      "build_n_percapita",
      "build_nitrogen_balance",
      "build_primary_production",
      "build_soil_carbon_inputs",
      "build_supply_use",
      "build_human_n",
      "build_water_balance",
      "calculate_n_surplus",
      "get_arable_permanent_land",
      "get_crop_land_extension",
      "get_soc_climate_drivers",
      "get_wide_cbs",
      "read_luh2_landuse"
    ) %in%
      with_polity
  ))
})

testthat::test_that("the attached polity columns are populated, not just present", {
  testthat::skip_if_not_installed("pointblank")
  # A left join that matched nothing would satisfy the name check above while
  # telling the caller nothing, which is the failure mode of attaching columns
  # with the wrong code column or an incompatible code type. So check the
  # payload: the full four-column set, and at least one resolved polity code.
  # `build_human_n` is in this list on purpose: its fixtures used to key cells
  # by the string "ESP", which cannot resolve against the numeric crosswalk.
  cols <- c(
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
  for (nm in c(
    "build_nitrogen_balance",
    "build_water_balance",
    "build_human_n",
    "get_arable_permanent_land",
    "read_luh2_landuse",
    "get_crop_land_extension"
  )) {
    out <- .run_example(nm)
    testthat::expect_false(is.null(out), info = nm)
    pointblank::expect_col_exists(out, dplyr::all_of(cols))
    testthat::expect_true(
      any(!is.na(out$reporting_polity_code)),
      info = paste(nm, "resolved no polity for any row")
    )
  }
})

testthat::test_that("every example row resolves to a polity", {
  # whep#417. The test above asks only that SOME row resolved, which four
  # fixtures satisfied while shipping rows that identify no territory at all:
  #
  #  - build_supply_use carried 1 row with `area_code = NA` (an epsilon
  #    3.33e-14 husbandry use) and get_feed_intake 2 more. Both were sampled in
  #    February 2026, from a feed pipeline the redistribute-feed migration has
  #    since replaced, and neither is reproducible today: over 1967-2021 the
  #    real get_feed_intake() has 0 area-less rows of 291,916, and every one of
  #    build_supply_use()'s 515 area-less rows is a crop_production SUPPLY of a
  #    residue item (2105/2106/2107), never a husbandry use. Those 515 are a
  #    real defect -- get_primary_residues() resolves its source by area NAME --
  #    filed as whep#684; they are not what these fixtures showed.
  #  - build_feed_intake_local and build_grass_natural_carbon_inputs keyed
  #    cells by an ISO-3166 numeric code (724 Spain, 300 Greece) where the
  #    FAOSTAT area code belongs. Neither exists in the FAOSTAT code space, so
  #    both resolved to nothing -- and 32, the sibling row's ISO code for
  #    Argentina, is FAOSTAT's Cameroon, so that row resolved to the wrong
  #    country rather than to NA.
  #
  # On real data an unresolved row is legitimate and kept visible as NA. In a
  # documented example it is not: the example is the reader's first sight of the
  # output, and a fixture that cannot say whose territory a row is says nothing
  # about the pipeline, only about itself. So the exception list is empty by
  # identity, not by count.
  fns <- .exports_with_example()
  testthat::expect_gt(length(fns), 50L)

  checked <- character()
  unresolved <- character()
  for (nm in fns) {
    out <- .run_example(nm)
    frame <- tryCatch(as.data.frame(out), error = function(e) NULL)
    if (is.null(frame)) {
      next
    }
    cols <- grep("_polity_code$", names(frame), value = TRUE)
    if (length(cols) == 0L) {
      next
    }
    checked <- c(checked, nm)
    for (col in cols) {
      n_na <- sum(is.na(frame[[col]]))
      if (n_na > 0L) {
        unresolved <- c(unresolved, sprintf("%s$%s (%d rows)", nm, col, n_na))
      }
    }
  }
  # Non-vacuous: the sweep must actually reach the polity-carrying exports.
  testthat::expect_gt(length(checked), 25L)
  testthat::expect_setequal(unresolved, character())
})

testthat::test_that("gridded example cells carry the grid's own area code", {
  # whep#686. The guard above only asks that a code RESOLVES, which five fixture
  # rows did -- to the wrong country: cells in the Kenyan Rift Valley coded 79
  # (Germany) and cells in Baden-Wurttemberg coded 11 (Austria). A wrong-country
  # code is worse than a missing one, because nothing looks wrong.
  #
  # Verifying a cell-to-country claim needs the majority cell-to-area assignment
  # the real builders use, and the offline suite must not read the
  # `spatialize-country-grid` pin. So the pin's rows for exactly the cells the
  # example fixtures use are checked in as
  # `fixtures/country_grid_example_cells.csv` (pin revision
  # 20260625T101041Z-8ff94, 58,795 cells). An empty `area_code` means the pin has
  # no row for that cell: the deliberately abstract toy cells around (0.25, 0.25)
  # and (0.25, 50.25) are open water, so they make no claim about a place and are
  # left alone. Every cell an example emits must be listed -- a new fixture cell
  # has to be looked up, not invented.
  #
  # A cell may list MORE THAN ONE area, and a fixture row only has to name one of
  # them. The country grid assigns each cell to its majority country, but a
  # polycell-based output splits a border cell between every polity that owns
  # part of it, so both codes are right for the same cell. (9.25, 47.75) is such
  # a cell -- Lake Constance, majority Germany (79), shared with Switzerland
  # (211), which is why `.example_luh2_landuse()`, sampled from a real polycell
  # run, emits both. The three cells at lon -0.25 are the same situation on the
  # Ghana/Togo/Burkina Faso corner, sampled from the fractional crosswalk for
  # `.example_cell_polity()`: 10.25 is Ghana (81) alone, 10.75 splits 81/217 and
  # 11.25 splits 233/81/217, and all owners of each are listed. Membership still catches the defect this guards: the Kenyan
  # Rift Valley cells list 114 only, so coding them 79 fails.
  grid <- tibble::as_tibble(utils::read.csv(
    testthat::test_path("fixtures", "country_grid_example_cells.csv")
  ))
  testthat::expect_true(any(!is.na(grid$area_code)))

  fns <- .exports_with_example()
  testthat::expect_gt(length(fns), 50L)

  checked <- character()
  disagree <- character()
  unlisted <- character()
  for (nm in fns) {
    frame <- tryCatch(as.data.frame(.run_example(nm)), error = function(e) NULL)
    if (is.null(frame)) {
      next
    }
    if (!all(c("lon", "lat", "area_code") %in% names(frame))) {
      next
    }
    checked <- c(checked, nm)
    cells <- frame |>
      dplyr::select("lon", "lat", "area_code") |>
      dplyr::distinct()
    missing <- dplyr::anti_join(cells, grid, by = c("lon", "lat"))
    unlisted <- c(
      unlisted,
      sprintf("%s (%s, %s)", nm, missing$lon, missing$lat)
    )
    bad <- cells |>
      dplyr::inner_join(
        dplyr::filter(grid, !is.na(.data$area_code)) |>
          dplyr::summarise(
            owners = list(.data$area_code),
            .by = c("lon", "lat")
          ),
        by = c("lon", "lat")
      ) |>
      dplyr::filter(
        !purrr::map2_lgl(
          .data$area_code,
          .data$owners,
          \(code, owners) code %in% owners
        )
      )
    disagree <- c(
      disagree,
      sprintf(
        "%s (%s, %s): fixture %d, grid %s",
        nm,
        bad$lon,
        bad$lat,
        bad$area_code,
        purrr::map_chr(bad$owners, \(o) paste(o, collapse = "/"))
      )
    )
  }
  # Non-vacuous: the sweep must reach the gridded exports.
  testthat::expect_gt(length(checked), 10L)
  testthat::expect_setequal(unlisted, character())
  testthat::expect_setequal(disagree, character())
})

testthat::test_that("the mapping-status switch is off, and adds one column", {
  # THE RECONCILIATION whep#545 needs. The pins above say the polity columns are
  # PRESENT; this one says the default set is exactly those four, so the
  # `out_of_span` signal cannot arrive on ~100 exported outputs without an
  # explicit decision -- and that when it is asked for, it arrives as exactly one
  # extra column rather than as a wider re-shaping.
  cols <- c(
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
  for (nm in c(
    "build_primary_production",
    "get_wide_cbs",
    "get_arable_permanent_land"
  )) {
    base <- .run_example(nm)
    testthat::expect_false(is.null(base), info = nm)
    testthat::expect_setequal(grep("polity", names(base), value = TRUE), cols)

    flagged <- withr::with_options(
      list(whep.polity_mapping_status = "flag"),
      .run_example(nm)
    )
    testthat::expect_equal(
      setdiff(names(flagged), names(base)),
      "reporting_polity_out_of_span",
      info = nm
    )
    status <- withr::with_options(
      list(whep.polity_mapping_status = "status"),
      .run_example(nm)
    )
    testthat::expect_equal(
      setdiff(names(status), names(base)),
      "reporting_mapping_status",
      info = nm
    )
    # Nothing else moves: same rows, same values in the shared columns.
    testthat::expect_equal(
      as.data.frame(flagged[names(base)]),
      as.data.frame(base),
      info = nm
    )
  }
})

testthat::test_that("the two carve-outs are carved out for the stated reason", {
  # The reasons are the load-bearing part of the exception list, so they are
  # asserted, not asserted-in-a-comment. If a `year` column ever appears on the
  # footprints, this fails and the exception should be revisited.
  for (nm in c(
    "build_grazing_feed_footprint",
    "build_land_balance_footprint"
  )) {
    out <- .run_example(nm)
    testthat::expect_true(rlang::has_name(out, "area_code"), info = nm)
    testthat::expect_false(rlang::has_name(out, "year"), info = nm)
  }
})
