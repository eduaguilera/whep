testthat::test_that("unconverted and partial candidates cannot enter CBS", {
  legacy <- tibble::tibble(Year = 2023L, Value = 1, Unit = "tonnes")
  testthat::expect_silent(whep:::.check_fishstat_cbs_basis(legacy))
  for (column in c("Artifact Type", "Weight Basis", "Source Measure")) {
    candidate <- legacy
    candidate[[column]] <- NA_character_
    testthat::expect_error(
      whep:::.check_fishstat_cbs_basis(candidate),
      class = "whep_fishstat_unconverted"
    )
  }
})

testthat::test_that("the reader rejects candidate metadata before legacy routing", {
  candidate <- tibble::tibble(
    Year = 2023L,
    Value = 1,
    Unit = "tonnes",
    `Source Measure` = "Q_tpw"
  )
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(candidate),
    class = "whep_fishstat_unconverted"
  )
})

.fishstat_candidate_fixture <- function() {
  list(
    trade = tibble::tribble(
      ~COUNTRY_REPORTER.UN_CODE, ~TRADE_FLOW.ALPHA_CODE, ~PERIOD, ~VALUE,
      ~COMMODITY.FAO_CODE, ~MEASURE, ~STATUS,
      690L, "I", 2010L, 1, "034.1.5.2.19", "Q_tpw", "X",
      690L, "I", 2010L, 2, "081.42.1.5.9.99", "Q_tpw", "E",
      583L, "E", 1977L, 3, "034.1.5.2.19", "Q_tpw", "X",
      999L, "I", 2010L, NA_real_, "999.99", "Q_tpw", NA_character_
    ),
    commodities = tibble::tribble(
      ~Code, ~ISSCAAP,
      "034.1.5.2.19", 32L,
      "081.42.1.5.9.99", 39L
    ),
    countries = tibble::tribble(
      ~UN_Code, ~Identifier, ~ISO3_Code,
      690L, 196L, "SYC",
      583L, 145L, "FSM",
      999L, 9999L, ""
    ),
    bridge = tibble::tribble(
      ~isscaap_group, ~item_cbs_code,
      32L, 2762L,
      39L, 2764L
    )
  )
}

testthat::test_that("typed raw candidate retains observations and identities", {
  input <- .fishstat_candidate_fixture()
  out <- do.call(whep:::.prepare_fishstat_candidate, input)
  testthat::expect_equal(nrow(out), nrow(input$trade))
  testthat::expect_equal(out$Value, input$trade$VALUE)
  testthat::expect_equal(out$`Source Flag`, input$trade$STATUS)
  testthat::expect_equal(
    out$`Source Commodity Code`,
    input$trade$COMMODITY.FAO_CODE
  )
  testthat::expect_equal(unique(out$`Weight Basis`), "net_product_weight")
  testthat::expect_equal(
    unique(out$`Artifact Type`),
    "fishstat_classified_raw_v1"
  )
  testthat::expect_equal(
    out$`Coverage Status`,
    c("adopted", "adopted", "polity_not_live", "area_unresolved")
  )
  testthat::expect_equal(
    out$`Classification Status`,
    c("classified", "held_scope", "classified", "unmapped_commodity")
  )
  testthat::expect_false(anyNA(out$`Polity Code`[1:2]))
  testthat::expect_true(all(is.na(out$`Polity Code`[3:4])))
  testthat::expect_error(
    whep:::.fishstat_adopted_rows(out),
    class = "whep_fishstat_unconverted"
  )
})

testthat::test_that("candidate container does not retain data.table pointers", {
  input <- .fishstat_candidate_fixture()
  input$trade <- data.table::as.data.table(input$trade)
  out <- do.call(whep:::.prepare_fishstat_candidate, input)
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_equal(out$Value, input$trade$VALUE)
})

testthat::test_that("empty candidates retain the complete typed schema", {
  input <- .fishstat_candidate_fixture()
  input$trade <- input$trade[0, ]
  out <- do.call(whep:::.prepare_fishstat_candidate, input)
  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_true(all(
    c(
      "Artifact Type",
      "Weight Basis",
      "Source Commodity Code",
      "Source Flag",
      "Polity Code",
      "Coverage Status",
      "Classification Status",
      "Value"
    ) %in%
      names(out)
  ))
})

testthat::test_that("provenance fingerprints runtime tables, not ambient files", {
  before <- whep:::.fishstat_runtime_provenance()
  withr::local_envvar(WHEP_POLITIES_FAOSTAT_MAP = "unused-build-input.csv")
  after <- whep:::.fishstat_runtime_provenance()
  testthat::expect_identical(before, after)
  testthat::expect_equal(before$table_rows$polities, nrow(whep::polities))
  testthat::expect_gt(length(before$package_data_files), 0L)
  table <- tibble::tibble(polity_code = "fixture-a")
  changed <- tibble::tibble(polity_code = "fixture-b")
  testthat::expect_false(identical(
    whep:::.fishstat_table_hash(table),
    whep:::.fishstat_table_hash(changed)
  ))
})

testthat::test_that("candidate preparation carries restricted provenance", {
  r_mark <- whep::whep_carry_access(
    tibble::tibble(data_access = "restricted")
  )
  base_in <- .fishstat_candidate_fixture()
  for (nm in names(base_in)) {
    inp <- base_in
    inp[[nm]] <- whep::whep_carry_access(inp[[nm]], r_mark)
    out <- do.call(whep:::.prepare_fishstat_candidate, inp)
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_null(attr(out, ".internal.selfref"))
  }

  inp_dt <- lapply(base_in, data.table::as.data.table)
  inp_dt$trade <- whep::whep_carry_access(inp_dt$trade, r_mark)
  out_dt <- do.call(whep:::.prepare_fishstat_candidate, inp_dt)
  testthat::expect_identical(whep::whep_data_access(out_dt), "restricted")
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
})

testthat::test_that("candidate rows guard flow, schema, groups, and access", {
  rows <- tibble::tibble(
    year = 2010L,
    reporter_code = "690",
    area_code = 196L,
    polity_code = "SYC-1976-2025",
    coverage_status = "adopted",
    fao_code = "034.1.5.2.19",
    isscaap_group = 32L,
    source_measure = "Q_tpw",
    source_flag = "X",
    product_form = "fresh",
    species_item_cbs_code = 2762L,
    item_cbs_code = 2762L,
    classification_status = "classified",
    flow = "I",
    value = 10
  )

  # Grouped input must not leak grouping columns into the 18-column schema
  grouped <- dplyr::group_by(dplyr::mutate(rows, extra_grp = "g1"), extra_grp)
  out_grp <- testthat::expect_no_message(whep:::.fishstat_candidate_rows(
    grouped
  ))
  testthat::expect_false("extra_grp" %in% names(out_grp))
  testthat::expect_identical(ncol(out_grp), 18L)
  testthat::expect_false(dplyr::is_grouped_df(out_grp))

  # Restricted provenance preserved directly by .fishstat_candidate_rows
  r_mark <- whep::whep_carry_access(
    tibble::tibble(data_access = "restricted")
  )
  r_rows <- whep::whep_carry_access(rows, r_mark)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.fishstat_candidate_rows(r_rows)),
    "restricted"
  )

  # Re-export or NA flow must abort rather than silently mapping to Export
  testthat::expect_error(
    whep:::.fishstat_candidate_rows(dplyr::mutate(rows, flow = "R")),
    class = "whep_fishstat_invalid_flow"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_rows(dplyr::mutate(rows, flow = NA_character_)),
    class = "whep_fishstat_invalid_flow"
  )

  # Missing required columns or non-data-frame input must abort
  testthat::expect_error(
    whep:::.fishstat_candidate_rows(dplyr::select(rows, -"flow")),
    class = "whep_fishstat_source_schema"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_rows(list(year = 2010L)),
    class = "whep_fishstat_source_schema"
  )
})

testthat::test_that("provenance hash helpers reject invalid arguments", {
  tbl <- tibble::tibble(polity_code = "ESP-1800-2025", year = 2010L)
  dt <- data.table::as.data.table(tbl)
  testthat::expect_identical(
    whep:::.fishstat_table_hash(tbl),
    whep:::.fishstat_table_hash(dt)
  )
  testthat::expect_error(whep:::.fishstat_table_hash(NULL), "data frame")
  testthat::expect_error(whep:::.fishstat_table_hash(1:3), "data frame")
  testthat::expect_error(whep:::.fishstat_code_signature(123), "function")
  testthat::expect_error(whep:::.fishstat_code_signature(NULL), "function")

  # data.table candidate triggers CBS basis guard cleanly
  dt_cand <- data.table::data.table(
    Year = 2023L,
    Value = 1,
    `Artifact Type` = "fishstat_classified_raw_v1"
  )
  testthat::expect_error(
    whep:::.check_fishstat_cbs_basis(dt_cand),
    class = "whep_fishstat_unconverted"
  )
})
