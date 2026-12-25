# Source classifications, not conversion factors. FAO Yearbook2021, A.8,
# printed p.204; FI_Trade2025.1.0 codelists. Actual source codes are fixtures.

.fishstat_species_bridge <- function() {
  readr::read_csv(
    system.file(
      "extdata",
      "harmonization",
      "fishstat_cbs_bridge.csv",
      package = "whep"
    ),
    show_col_types = FALSE
  )
}

testthat::test_that("species groups match the source classification", {
  bridge <- .fishstat_species_bridge()
  groups <- c(21L, 25L, 31L, 32L, 33L, 38L, 76L, 77L, 91L, 94L)
  expected <- c(
    2761L,
    2761L,
    2762L,
    2762L,
    2762L,
    2762L,
    2769L,
    2769L,
    2775L,
    2775L
  )
  got <- bridge$item_cbs_code[match(groups, bridge$isscaap_group)]
  testthat::expect_equal(got, expected)
})

testthat::test_that("commodity form separates oils from source species", {
  commodities <- tibble::tribble(
    ~Code,             ~ISSCAAP,
    "034.1.5.2.19",     32L,
    "411.11.5.2.19",    32L,
    "411.12.5.5.19",    35L,
    "081.42.1.5.2.19",  32L,
    "292.9.1.21",       92L
  )
  out <- whep:::.fishstat_classify(commodities, .fishstat_species_bridge())
  testthat::expect_equal(nrow(out), nrow(commodities))
  testthat::expect_setequal(out$fao_code, commodities$Code)
  testthat::expect_equal(
    out$product_form,
    c("aquatic_product", "liver_oil", "body_oil", "meal", "plant_product")
  )
  testthat::expect_equal(
    out$item_cbs_code,
    c(2762L, 2782L, 2781L, 2762L, 2775L)
  )
})

testthat::test_that("unsupported scope is retained rather than misclassified", {
  commodities <- tibble::tribble(
    ~Code,                ~ISSCAAP,
    "411.13.1.10",        61L,
    "291.1.5.21",         81L,
    "081.42.1.5.9.99",    39L,
    "411.14.1.70",        57L,
    "292.9.1.79",         94L
  )
  out <- whep:::.fishstat_classify(commodities, .fishstat_species_bridge())
  testthat::expect_setequal(out$fao_code, commodities$Code)
  testthat::expect_true(all(is.na(out$item_cbs_code)))
  testthat::expect_true(all(out$classification_status == "held_scope"))
})

testthat::test_that("new source codes and mapping gaps stay visible", {
  commodities <- tibble::tribble(
    ~Code,                ~ISSCAAP,
    "034.5",              39L,
    "036.0.2.3.5.951",    55L,
    "036.0.3.5.10",       47L,
    "999.1",              35L,
    "034.9.99",           99L
  )
  out <- whep:::.fishstat_classify(commodities, .fishstat_species_bridge())
  testthat::expect_equal(nrow(out), 5L)
  testthat::expect_equal(out$item_cbs_code[1:3], c(2764L, 2767L, 2765L))
  testthat::expect_equal(
    out$classification_status[4:5],
    c("unmapped_form", "unmapped_group")
  )
  testthat::expect_true(all(is.na(out$item_cbs_code[4:5])))
})

testthat::test_that("classification keys cannot drop or fan out commodities", {
  commodity <- tibble::tibble(Code = "034.5", ISSCAAP = 39L)
  bridge <- .fishstat_species_bridge()
  testthat::expect_error(
    whep:::.fishstat_classify(dplyr::bind_rows(commodity, commodity), bridge),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_classify(commodity, dplyr::bind_rows(bridge, bridge[1, ])),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_classify(commodity["Code"], bridge),
    class = "whep_fishstat_classification"
  )
  commodity$Code <- NA_character_
  testthat::expect_error(
    whep:::.fishstat_classify(commodity, bridge),
    class = "whep_fishstat_classification"
  )
  commodity$Code <- "034.5"
  bridge$classification_status[1] <- "invented"
  testthat::expect_error(
    whep:::.fishstat_classify(commodity, bridge),
    class = "whep_fishstat_classification"
  )
})

testthat::test_that("the source codelist heading is retained as unmapped", {
  commodities <- tibble::tibble(Code = "03", ISSCAAP = NA_character_)
  out <- whep:::.fishstat_classify(commodities, .fishstat_species_bridge())
  testthat::expect_equal(out$fao_code, "03")
  testthat::expect_equal(out$classification_status, "unmapped_group")
  testthat::expect_true(is.na(out$item_cbs_code))
})

testthat::test_that("raw classification preserves flags, quantities and gaps", {
  trade <- tibble::tribble(
    ~TRADE_FLOW.ALPHA_CODE, ~COUNTRY_REPORTER.UN_CODE,
    ~COMMODITY.FAO_CODE, ~MEASURE, ~PERIOD, ~STATUS, ~VALUE,
    "I", "004", "411.11.5.2.19", "Q_tpw", 2023L, "X", 2.5,
    "E", "004", "999.99", "Q_tpw", 2023L, "E", NA_real_,
    "R", "004", "411.11.5.2.19", "Q_tpw", 2023L, "X", 3,
    "I", "004", "411.11.5.2.19", "Q_tlw", 2023L, "X", 8
  )
  commodities <- tibble::tibble(Code = "411.11.5.2.19", ISSCAAP = 32L)
  out <- whep:::.fishstat_candidate_items(
    trade,
    commodities,
    .fishstat_species_bridge()
  )
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_equal(out$source_flag, c("X", "E"))
  testthat::expect_equal(out$source_measure, c("Q_tpw", "Q_tpw"))
  testthat::expect_equal(out$value, c(2.5, NA_real_))
  testthat::expect_equal(out$fao_code, c("411.11.5.2.19", "999.99"))
  testthat::expect_equal(
    out$classification_status,
    c("classified", "unmapped_commodity")
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::select(trade, -"STATUS"),
      commodities,
      .fishstat_species_bridge()
    ),
    class = "whep_fishstat_source_schema"
  )
})

testthat::test_that("species bridge covers all 50 official ISSCAAP groups", {
  bridge <- .fishstat_species_bridge()
  official <- c(
    11L:13L,
    21L:25L,
    31L:39L,
    41L:47L,
    51L:58L,
    61L:64L,
    71L:77L,
    81L:83L,
    91L:94L
  )
  testthat::expect_equal(nrow(bridge), 50L)
  testthat::expect_equal(bridge$isscaap_group, official)
  testthat::expect_false(anyDuplicated(bridge$isscaap_group) > 0L)

  expected <- tibble::tribble(
    ~isscaap_group, ~item_cbs_code, ~classification_status,
    11L,            2761L,          "classified",
    12L,            2761L,          "classified",
    13L,            2761L,          "classified",
    21L,            2761L,          "classified",
    22L,            2761L,          "classified",
    23L,            2761L,          "classified",
    24L,            2761L,          "classified",
    25L,            2761L,          "classified",
    31L,            2762L,          "classified",
    32L,            2762L,          "classified",
    33L,            2762L,          "classified",
    34L,            2762L,          "classified",
    35L,            2763L,          "classified",
    36L,            2763L,          "classified",
    37L,            2763L,          "classified",
    38L,            2762L,          "classified",
    39L,            2764L,          "classified",
    41L,            2765L,          "classified",
    42L,            2765L,          "classified",
    43L,            2765L,          "classified",
    44L,            2765L,          "classified",
    45L,            2765L,          "classified",
    46L,            2765L,          "classified",
    47L,            2765L,          "classified",
    51L,            2767L,          "classified",
    52L,            2767L,          "classified",
    53L,            2767L,          "classified",
    54L,            2767L,          "classified",
    55L,            2767L,          "classified",
    56L,            2767L,          "classified",
    57L,            2766L,          "classified",
    58L,            2767L,          "classified",
    61L,            NA_integer_,    "held_scope",
    62L,            NA_integer_,    "held_scope",
    63L,            NA_integer_,    "held_scope",
    64L,            NA_integer_,    "held_scope",
    71L,            2769L,          "classified",
    72L,            NA_integer_,    "held_scope",
    73L,            NA_integer_,    "held_scope",
    74L,            2769L,          "classified",
    75L,            2769L,          "classified",
    76L,            2769L,          "classified",
    77L,            2769L,          "classified",
    81L,            NA_integer_,    "held_scope",
    82L,            NA_integer_,    "held_scope",
    83L,            NA_integer_,    "held_scope",
    91L,            2775L,          "classified",
    92L,            2775L,          "classified",
    93L,            2775L,          "classified",
    94L,            2775L,          "classified"
  )
  got <- bridge |>
    dplyr::transmute(
      isscaap_group = as.integer(.data$isscaap_group),
      item_cbs_code = as.integer(.data$item_cbs_code),
      classification_status = as.character(.data$classification_status)
    )
  testthat::expect_equal(got, expected)

  cbs_codes <- stats::na.omit(got$item_cbs_code)
  testthat::expect_true(all(cbs_codes %in% whep::items_cbs$item_cbs_code))
})

testthat::test_that("held ISSCAAP groups and nonfood forms never leak to CBS", {
  bridge <- .fishstat_species_bridge()
  commodities <- tibble::tribble(
    ~Code,            ~ISSCAAP,
    "291.1.5.29",     81L,
    "291.1.5.10",     82L,
    "291.9.7.10",     83L,
    "411.11.9.9.99",  82L,
    "411.12.9.9.99",  81L,
    "034.9.9.9.99",   83L,
    "411.13.1.10",    61L,
    "411.13.1.20",    62L,
    "411.13.1.30",    63L,
    "411.13.1.90",    64L,
    "081.42.3.1.10",  61L,
    "081.99.1.1.90",  64L,
    "034.9.9.72",     72L,
    "034.9.9.73",     73L,
    "291.9.6.10",     39L,
    "291.9.9.20",     47L,
    "291.9.9.30",     57L,
    "081.99.1.1.901", 39L,
    "411.14.1.90",    77L,
    "411.15",         77L
  )
  out <- whep:::.fishstat_classify(commodities, bridge)
  testthat::expect_equal(nrow(out), nrow(commodities))
  testthat::expect_true(all(out$classification_status == "held_scope"))
  testthat::expect_true(all(is.na(out$item_cbs_code)))
})

testthat::test_that("species oils preserve species and target oil CBS", {
  bridge <- .fishstat_species_bridge()
  commodities <- tibble::tribble(
    ~Code,           ~ISSCAAP,
    "411.12.4.4.10", 24L,
    "411.11.5.1.19", 31L,
    "411.11.5.2.19", 32L,
    "411.11.5.8.70", 38L,
    "411.12.5.8.70", 38L
  )
  out <- whep:::.fishstat_classify(commodities, bridge)
  testthat::expect_true(all(out$classification_status == "classified"))
  testthat::expect_equal(
    out$species_item_cbs_code,
    c(2761L, 2762L, 2762L, 2762L, 2762L)
  )
  testthat::expect_equal(
    out$item_cbs_code,
    c(2781L, 2782L, 2782L, 2782L, 2781L)
  )
})

testthat::test_that("bridge rejects bad status and malformed CBS codes", {
  commodity <- tibble::tibble(Code = "034.1.5.2.19", ISSCAAP = 32L)
  bridge <- .fishstat_species_bridge()

  held_with_code <- bridge
  held_with_code$item_cbs_code[held_with_code$isscaap_group == 82L] <- 2782L
  testthat::expect_error(
    whep:::.fishstat_classify(commodity, held_with_code),
    class = "whep_fishstat_classification"
  )

  classified_missing_code <- bridge
  classified_missing_code$item_cbs_code[
    classified_missing_code$isscaap_group == 32L
  ] <- NA_integer_
  testthat::expect_error(
    whep:::.fishstat_classify(commodity, classified_missing_code),
    class = "whep_fishstat_classification"
  )

  implicit_missing <- tibble::tibble(
    isscaap_group = 32L,
    item_cbs_code = NA_integer_
  )
  testthat::expect_error(
    whep:::.fishstat_classify(commodity, implicit_missing),
    class = "whep_fishstat_classification"
  )

  non_numeric_code <- bridge |>
    dplyr::mutate(item_cbs_code = as.character(.data$item_cbs_code))
  non_numeric_code$item_cbs_code[non_numeric_code$isscaap_group == 32L] <- "bad"
  testthat::expect_error(
    whep:::.fishstat_classify(commodity, non_numeric_code),
    class = "whep_fishstat_classification"
  )
})

testthat::test_that("candidate items conserve mass and reject malformed keys", {
  bridge <- .fishstat_species_bridge()
  commodities <- tibble::tribble(
    ~Code,          ~ISSCAAP,
    "034.1.4.3.20", 23L,
    "411.11.5.2.19", 32L,
    "291.1.5.10",   82L
  )
  trade <- tibble::tribble(
    ~TRADE_FLOW.ALPHA_CODE, ~COUNTRY_REPORTER.UN_CODE, ~COMMODITY.FAO_CODE,
    ~MEASURE, ~PERIOD, ~STATUS, ~VALUE,
    "I", 724L, "034.1.4.3.20",  "Q_tpw", 2023L, "A", 12.5,
    "E", 724L, "411.11.5.2.19", "Q_tpw", 2023L, "E", 3.25,
    "I", 724L, "291.1.5.10",    "Q_tpw", 2023L, "A", 4.0,
    "E", 724L, "999.99",        "Q_tpw", 2023L, "X", 1.25
  )
  out <- whep:::.fishstat_candidate_items(trade, commodities, bridge)
  testthat::expect_equal(nrow(out), nrow(trade))
  testthat::expect_equal(sum(out$value), sum(trade$VALUE))
  testthat::expect_equal(
    out$classification_status,
    c("classified", "classified", "held_scope", "unmapped_commodity")
  )
  testthat::expect_equal(out$item_cbs_code, c(2761L, 2782L, NA_integer_, NA))

  empty_sel <- whep:::.fishstat_candidate_items(
    dplyr::mutate(trade, TRADE_FLOW.ALPHA_CODE = "R"),
    commodities,
    bridge
  )
  testthat::expect_equal(nrow(empty_sel), 0L)

  na_reporter <- trade[1, ]
  na_reporter$COUNTRY_REPORTER.UN_CODE <- NA_integer_
  testthat::expect_error(
    whep:::.fishstat_candidate_items(na_reporter, commodities, bridge),
    class = "whep_fishstat_source_schema"
  )

  na_commodity <- trade[1, ]
  na_commodity$COMMODITY.FAO_CODE <- NA_character_
  testthat::expect_error(
    whep:::.fishstat_candidate_items(na_commodity, commodities, bridge),
    class = "whep_fishstat_source_schema"
  )

  num_commodity <- trade[1, ] |>
    dplyr::mutate(COMMODITY.FAO_CODE = 411.15)
  testthat::expect_error(
    whep:::.fishstat_candidate_items(num_commodity, commodities, bridge),
    class = "whep_fishstat_source_schema"
  )

  na_period <- trade[1, ]
  na_period$PERIOD <- NA_integer_
  testthat::expect_error(
    whep:::.fishstat_candidate_items(na_period, commodities, bridge),
    class = "whep_fishstat_source_schema"
  )

  dup_trade <- dplyr::bind_rows(trade[1, ], trade[1, ])
  testthat::expect_error(
    whep:::.fishstat_candidate_items(dup_trade, commodities, bridge),
    class = "whep_fishstat_source_schema"
  )
})

testthat::test_that("fishstat helpers strip selfref and preserve restricted access", {
  bridge <- .fishstat_species_bridge()
  commodities <- tibble::tribble(
    ~Code,           ~ISSCAAP,
    "034.1.5.2.19",  32L,
    "411.11.5.2.19", 32L
  )
  trade <- tibble::tribble(
    ~TRADE_FLOW.ALPHA_CODE, ~COUNTRY_REPORTER.UN_CODE, ~COMMODITY.FAO_CODE,
    ~MEASURE, ~PERIOD, ~STATUS, ~VALUE,
    "I", "004", "411.11.5.2.19", "Q_tpw", 2023L, "X", 2.5,
    "E", "004", "034.1.5.2.19",  "Q_tpw", 2023L, "E", 1.0
  )

  # data.table inputs do not leak .internal.selfref or mutate caller objects.
  comm_dt <- data.table::as.data.table(commodities)
  comm_copy <- data.table::copy(comm_dt)
  trade_dt <- data.table::as.data.table(trade)
  trade_copy <- data.table::copy(trade_dt)
  cls_dt <- whep:::.fishstat_classify(
    comm_dt,
    data.table::as.data.table(bridge)
  )
  cand_dt <- whep:::.fishstat_candidate_items(trade_dt, comm_dt, bridge)
  testthat::expect_null(attr(cls_dt, ".internal.selfref"))
  testthat::expect_null(attr(cand_dt, ".internal.selfref"))
  testthat::expect_identical(comm_dt, comm_copy)
  testthat::expect_identical(trade_dt, trade_copy)

  # Restricted provenance propagates from bridge, commodities, and trade.
  src <- whep::whep_carry_access(
    tibble::tibble(k = 1L, data_access = "restricted")
  )
  r_bridge <- whep::whep_carry_access(bridge, src)
  r_comm <- whep::whep_carry_access(commodities, src)
  r_trade <- whep::whep_carry_access(data.table::as.data.table(trade), src)

  cls_rb <- whep:::.fishstat_classify(commodities, r_bridge)
  testthat::expect_identical(whep::whep_data_access(cls_rb), "restricted")

  cand_rc <- whep:::.fishstat_candidate_items(trade, r_comm, bridge)
  cand_rb <- whep:::.fishstat_candidate_items(trade, commodities, r_bridge)
  cand_rt <- whep:::.fishstat_candidate_items(r_trade, commodities, bridge)
  testthat::expect_identical(whep::whep_data_access(cand_rc), "restricted")
  testthat::expect_identical(whep::whep_data_access(cand_rb), "restricted")
  testthat::expect_identical(whep::whep_data_access(cand_rt), "restricted")
  testthat::expect_null(attr(cand_rt, ".internal.selfref"))
})

testthat::test_that("trailing newlines, int32 overflow and leading-zero dups abort", {
  bridge <- .fishstat_species_bridge()
  comm <- tibble::tibble(Code = "034.1.5.2.19", ISSCAAP = 32L)
  trade <- tibble::tribble(
    ~TRADE_FLOW.ALPHA_CODE, ~COUNTRY_REPORTER.UN_CODE, ~COMMODITY.FAO_CODE,
    ~MEASURE, ~PERIOD, ~STATUS, ~VALUE,
    "I", "004", "034.1.5.2.19", "Q_tpw", 2023L, "X", 2.5
  )

  # Trailing newline must never bypass held_scope rules.
  testthat::expect_error(
    whep:::.fishstat_classify(
      tibble::tibble(Code = "292.9.1.79\n", ISSCAAP = 94L),
      bridge
    ),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_classify(
      tibble::tibble(Code = "081.42.1.5.9.99\n", ISSCAAP = 39L),
      bridge
    ),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, PERIOD = "2023\n"),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, COUNTRY_REPORTER.UN_CODE = "004\n"),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )

  # 32-bit integer overflow must abort cleanly without warnings or NA joins.
  testthat::expect_error(
    whep:::.fishstat_classify(
      tibble::tibble(Code = "03", ISSCAAP = NA_character_),
      tibble::tibble(isscaap_group = "9999999999", item_cbs_code = 2762L)
    ),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_classify(
      tibble::tibble(Code = "034.5", ISSCAAP = "9999999999"),
      bridge
    ),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_classify(
      comm,
      tibble::tibble(isscaap_group = 32L, item_cbs_code = "9999999999")
    ),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, COUNTRY_REPORTER.UN_CODE = "9999999999"),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, PERIOD = "9999999999"),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )

  # Leading-zero duplicate bridge keys must abort even if unused.
  dup_lz <- tibble::tibble(
    isscaap_group = c("32", "032"),
    item_cbs_code = c(2762L, 2763L)
  )
  testthat::expect_error(
    whep:::.fishstat_classify(
      tibble::tibble(Code = "034.5", ISSCAAP = 35L),
      dup_lz
    ),
    class = "whep_fishstat_classification"
  )
})

testthat::test_that("fishstat rejects non-df, dup cols, bad status and bad values", {
  bridge <- .fishstat_species_bridge()
  comm <- tibble::tibble(Code = "034.1.5.2.19", ISSCAAP = 32L)
  trade <- tibble::tribble(
    ~TRADE_FLOW.ALPHA_CODE, ~COUNTRY_REPORTER.UN_CODE, ~COMMODITY.FAO_CODE,
    ~MEASURE, ~PERIOD, ~STATUS, ~VALUE,
    "I", "004", "034.1.5.2.19", "Q_tpw", 2023L, "X", 2.5
  )

  testthat::expect_error(
    whep:::.fishstat_classify(as.list(comm), bridge),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_classify(comm, as.list(bridge)),
    class = "whep_fishstat_classification"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(as.list(trade), comm, bridge),
    class = "whep_fishstat_source_schema"
  )

  dup_comm <- data.frame(
    Code = "034.1.5.2.19",
    ISSCAAP = 32L,
    Code = "034.5",
    check.names = FALSE
  )
  testthat::expect_error(
    whep:::.fishstat_classify(dup_comm, bridge),
    class = "whep_fishstat_classification"
  )

  bad_status_0 <- tibble::tibble(
    isscaap_group = integer(),
    item_cbs_code = integer(),
    classification_status = logical()
  )
  testthat::expect_error(
    whep:::.fishstat_classify(comm, bad_status_0),
    class = "whep_fishstat_classification"
  )

  # Malformed trade values and whitespace commodity keys.
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, COMMODITY.FAO_CODE = "   "),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, VALUE = "abc"),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, VALUE = Inf),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, VALUE = NaN),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )
  testthat::expect_error(
    whep:::.fishstat_candidate_items(
      dplyr::mutate(trade, VALUE = -1),
      comm,
      bridge
    ),
    class = "whep_fishstat_source_schema"
  )
})
