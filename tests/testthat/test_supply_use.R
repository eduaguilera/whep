.expect_equal_unordered <- function(actual, expected) {
  actual <- actual |>
    dplyr::select(sort(names(actual))) |>
    dplyr::arrange(dplyr::across(everything()))

  expected <- expected |>
    dplyr::select(sort(names(actual))) |>
    dplyr::arrange(dplyr::across(everything()))

  testthat::expect_equal(actual, expected)
}

# Since whep#1003 `.build_supply_crop_residue()` supplies only the RECOVERED
# residue, so it reaches `.residue_recovered_split()` and, for the synthetic
# crop codes these fixtures use, recovers nothing (no Krausmann category).
# These three tests are about the JOIN, not about recovery rates, so they run
# with recovery held at 1 and the recovery behaviour is asserted separately.
.with_full_recovery <- function(code) {
  testthat::with_mocked_bindings(
    code,
    .residue_recovered_split = function(res, warn = TRUE) {
      dplyr::mutate(res, recovered = .data$value, feed_dm_t = .data$value)
    },
    .package = "whep"
  )
}

testthat::test_that(".build_processing works for processed items", {
  coeffs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_to_process, ~value_to_process, ~item_cbs_code_processed, ~final_value_processed,
    2000,  "ESP-1800-2025", 1,                         10,                2,                        20,
    2000,  "ESP-1800-2025", 1,                         10,                3,                        30,
    2000,  "ESP-1800-2025", 4,                         20,                2,                        40,
    2000,  "FRA-1919-2025", 5,                         30,                6,                        20
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,  ~proc_cbs_code, ~item_cbs_code, ~value, ~type,
    2000,  "ESP-1800-2025", "processing", 1,              2,              20,     "supply",
    2000,  "ESP-1800-2025", "processing", 1,              3,              30,     "supply",
    2000,  "ESP-1800-2025", "processing", 1,              1,              10,     "use",
    2000,  "ESP-1800-2025", "processing", 4,              2,              40,     "supply",
    2000,  "ESP-1800-2025", "processing", 4,              4,              20,     "use",
    2000,  "FRA-1919-2025", "processing", 5,              6,              20,     "supply",
    2000,  "FRA-1919-2025", "processing", 5,              5,              30,     "use"
  )

  coeffs |>
    .build_processing() |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_use_husbandry gives feed intake needs for animal husbandry", {
  feed_intake <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
    2000,  "ESP-1800-2025", 1,               2,              20,
    2000,  "ESP-1800-2025", 1,               3,              40,
    2000,  "FRA-1919-2025", 4,               6,              40,
    2000,  "FRA-1919-2025", 5,               6,              20,
    2001,  "FRA-1919-2025", 5,               7,              20
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value, ~type,
    2000,  "ESP-1800-2025", 1,              2,              20,     "use",
    2000,  "ESP-1800-2025", 1,              3,              40,     "use",
    2000,  "FRA-1919-2025", 4,              6,              40,     "use",
    2000,  "FRA-1919-2025", 5,              6,              20,     "use",
    2001,  "FRA-1919-2025", 5,              7,              20,     "use"
  )

  feed_intake |>
    .build_use_husbandry() |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_supply_husbandry gives livestock and non-slaughter products", {
  husbandry_items <- tibble::tibble(live_anim_code = c(1, 2))

  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 1,               1,              NA,              "heads",  100,
    2000,  "ESP-1800-2025", 2,               2,              NA,              "heads",  200,
    2000,  "ESP-1800-2025", 5,               6,              1,               "tonnes", 40,
    2000,  "ESP-1800-2025", 7,               8,              1,               "tonnes", 45,
    2001,  "ESP-1800-2025", 1,               1,              NA,              "heads",  150,
    2001,  "ESP-1800-2025", 7,               8,              1,               "tonnes", 50,
    2001,  "ESP-1800-2025", 7,               9,              NA,              "tonnes", 50,
    2002,  "ESP-1800-2025", 7,               2,              3,               "tonnes", 50
  )

  slaughter_product_items <- tibble::tibble(
    item_cbs_code = 6L
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value, ~type,
    2000,  "ESP-1800-2025", 1,              1,              100,    "supply",
    2000,  "ESP-1800-2025", 2,              2,              200,    "supply",
    2000,  "ESP-1800-2025", 1,              8,              45,     "supply",
    2001,  "ESP-1800-2025", 1,              1,              150,    "supply",
    2001,  "ESP-1800-2025", 1,              8,              50,     "supply"
  )

  .build_supply_husbandry(
    husbandry_items,
    primary_prod,
    slaughter_product_items
  ) |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_animal_draught_supply estimates annual work energy", {
  draft_items <- tibble::tibble(live_anim_code = c(1096, 1107))

  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 1,               1096,           NA,              "LU",     30,
    2000,  "ESP-1800-2025", 2,               1107,           NA,              "LU",     40,
    2000,  "ESP-1800-2025", 3,               1,              NA,              "LU",     50,
    2000,  "ESP-1800-2025", 4,               6,              1,               "tonnes", 70
  )

  result <- .build_animal_draught_supply(
    primary_prod,
    draft_items,
    4000L
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000,  "ESP-1800-2025", 1096,           4000,           30 * 4 * .animal_draught_tj_per_lu_hour() * 365,
    2000,  "ESP-1800-2025", 1107,           4000,           40 * 6 * .animal_draught_tj_per_lu_hour() * 365
  )

  result |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_use_crop_production gives seed use for crop production", {
  cbs_items <- tibble::tibble(item_cbs_code = c(1, 3, 8))

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~seed,
    2000,  "ESP-1800-2025", 1,              20,
    2000,  "ESP-1800-2025", 3,              25,
    2001,  "ESP-1800-2025", 8,              30,
    2001,  "ESP-1800-2025", 9,              30
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value, ~type,
    2000,  "ESP-1800-2025", 1,              1,              20,     "use",
    2000,  "ESP-1800-2025", 3,              3,              25,     "use",
    2001,  "ESP-1800-2025", 8,              8,              30,     "use"
  )

  cbs_items |>
    .build_use_crop_production(cbs) |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_use_crop_production allocates aggregate seed across processes", {
  cbs_items <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~supply_value,
    2000,  "ESP-1800-2025", 2570,           2570,           90,
    2000,  "ESP-1800-2025", 310,            2570,           10
  )

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~seed,
    2000,  "ESP-1800-2025", 2570,           100
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000,  "ESP-1800-2025", 2570,           2570,           90,
    2000,  "ESP-1800-2025", 310,            2570,           10
  )

  cbs_items |>
    .build_use_crop_production(cbs) |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_use_crop_draught allocates draught to crops by area", {
  crop_prod_items <- tibble::tibble(item_prod_code = c(1, 2))
  draft_items <- tibble::tibble(live_anim_code = c(10), work_hours_day = 5)

  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000,  "ESP-1800-2025", 1,               100,            NA,              "ha",  40,
    2000,  "ESP-1800-2025", 2,               200,            NA,              "ha",  60,
    2000,  "ESP-1800-2025", 3,               300,            NA,              "ha",  80,
    2000,  "ESP-1800-2025", 4,               10,             NA,              "LU",  20
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000,  "ESP-1800-2025", 100,            4000,           20 * 5 * .animal_draught_tj_per_lu_hour() * 365 * 0.4,
    2000,  "ESP-1800-2025", 200,            4000,           20 * 5 * .animal_draught_tj_per_lu_hour() * 365 * 0.6
  )

  .build_use_crop_draught(
    crop_prod_items,
    primary_prod,
    draft_items,
    4000L
  ) |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_use_crop_draught uses field area for crop coproducts", {
  crop_prod_items <- tibble::tibble(item_prod_code = c(329L, 767L))
  draft_items <- tibble::tibble(live_anim_code = c(10), work_hours_day = 5)

  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 328,             328,            NA,              "ha",     100,
    2000,  "ESP-1800-2025", 329,             2559,           NA,              "tonnes", 60,
    2000,  "ESP-1800-2025", 767,             2661,           NA,              "tonnes", 40,
    2000,  "ESP-1800-2025", 4,               10,             NA,              "LU",     20
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000,  "ESP-1800-2025", 328,            4000,           20 * 5 * .animal_draught_tj_per_lu_hour() * 365
  )

  .build_use_crop_draught(
    crop_prod_items,
    primary_prod,
    draft_items,
    4000L
  ) |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_supply_crop_production gives crops and their residues", {
  .with_full_recovery({
    crop_prod_items <- tibble::tibble(item_prod_code = c(1, 2, 4))

    primary_prod <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2000,  "ESP-1800-2025", 1,               3,              NA,              "tonnes", 40,
      2000,  "ESP-1800-2025", 2,               3,              NA,              "tonnes", 45,
      2000,  "ESP-1800-2025", 4,               5,              NA,              "tonnes", 50,
      2001,  "ESP-1800-2025", 4,               5,              NA,              "tonnes", 60,
      2001,  "ESP-1800-2025", 6,               3,              NA,              "tonnes", 60
    )

    crop_residues <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2000,  "ESP-1800-2025", 3,                   10,                     40,
      2000,  "ESP-1800-2025", 5,                   11,                     45,
      2001,  "ESP-1800-2025", 5,                   12,                     60,
      2001,  "ESP-1800-2025", 4,                   10,                     80
    )

    expected <- tibble::tribble(
      ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value, ~type,
      2000,  "ESP-1800-2025", 3,              3,              85,     "supply",
      2000,  "ESP-1800-2025", 5,              5,              50,     "supply",
      2001,  "ESP-1800-2025", 5,              5,              60,     "supply",
      2000,  "ESP-1800-2025", 3,              10,             40,     "supply",
      2000,  "ESP-1800-2025", 5,              11,             45,     "supply",
      2001,  "ESP-1800-2025", 5,              12,             60,     "supply"
    )

    crop_prod_items |>
      .build_supply_crop_production(primary_prod, crop_residues) |>
      .expect_equal_unordered(expected)
  })
})

testthat::test_that(".build_supply_crop_product summarises crop production", {
  crop_prod_items <- tibble::tibble(
    item_prod_code = c(1, 2)
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 1,               10,             NA,              "tonnes", 50,
    2000,  "ESP-1800-2025", 2,               10,             NA,              "tonnes", 30,
    2000,  "ESP-1800-2025", 1,               20,             NA,              "tonnes", 40,
    2000,  "ESP-1800-2025", 3,               10,             NA,              "ha",     100
  )

  result <- .build_supply_crop_product(
    crop_prod_items,
    primary_prod
  )

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_equal(nrow(result), 2)
  row_10 <- result |>
    dplyr::filter(item_cbs_code == 10)
  testthat::expect_equal(row_10$value, 80)
  row_20 <- result |>
    dplyr::filter(item_cbs_code == 20)
  testthat::expect_equal(row_20$value, 40)
})

testthat::test_that(".build_supply_crop_product ignores NA production", {
  crop_prod_items <- tibble::tibble(
    item_prod_code = c(1, 2)
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 1,               10,             NA,              "tonnes", 50,
    2000,  "ESP-1800-2025", 2,               10,             NA,              "tonnes", NA,
    2000,  "ESP-1800-2025", 1,               20,             NA,              "tonnes", NA
  )

  result <- .build_supply_crop_product(
    crop_prod_items,
    primary_prod
  )

  # An NA in the item 10 group must not poison the real value of 50.
  row_10 <- result |>
    dplyr::filter(item_cbs_code == 10)
  testthat::expect_equal(row_10$value, 50)

  # An all-NA group must be absent, not a misleading zero supply row.
  testthat::expect_equal(nrow(result), 1)
  testthat::expect_false(20 %in% result$item_cbs_code)
})

testthat::test_that(".build_supply_crop_product keeps field coproducts in one process", {
  crop_prod_items <- tibble::tibble(
    item_prod_code = c(329L, 767L)
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 328,             328,            NA,              "ha",     100,
    2000,  "ESP-1800-2025", 329,             2559,           NA,              "tonnes", 60,
    2000,  "ESP-1800-2025", 767,             2661,           NA,              "tonnes", 40
  )

  result <- .build_supply_crop_product(
    crop_prod_items,
    primary_prod
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000,  "ESP-1800-2025", 328,            2559,           60,
    2000,  "ESP-1800-2025", 328,            2661,           40
  )

  result |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_supply_crop_residue joins residues correctly", {
  .with_full_recovery({
    cbs_items <- tibble::tibble(
      item_cbs_code_crop = c(10, 20)
    )
    crop_residues <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2000,  "ESP-1800-2025", 10,                  100,                    50,
      2000,  "ESP-1800-2025", 30,                  101,                    25
    )

    result <- .build_supply_crop_residue(
      cbs_items,
      crop_residues
    )

    testthat::expect_equal(nrow(result), 1)
    testthat::expect_equal(result$value, 50)
    testthat::expect_equal(result$proc_cbs_code, 10)
    testthat::expect_equal(result$item_cbs_code, 100)
  })
})

testthat::test_that(".build_crop_production attaches seed and residues to field coproduct process", {
  .with_full_recovery({
    crop_prod_items <- tibble::tibble(
      item_prod_code = c(329L, 767L)
    )
    cbs <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed,
      2000,  "ESP-1800-2025", 2559,           5,
      2000,  "ESP-1800-2025", 2661,           0
    )
    primary_prod <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2000,  "ESP-1800-2025", 328,             328,            NA,              "ha",     100,
      2000,  "ESP-1800-2025", 329,             2559,           NA,              "tonnes", 60,
      2000,  "ESP-1800-2025", 767,             2661,           NA,              "tonnes", 40
    )
    crop_residues <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2000,  "ESP-1800-2025", 328,                 2106,                   20
    )

    result <- .build_crop_production(
      crop_prod_items,
      cbs,
      primary_prod,
      crop_residues
    )

    expected <- tibble::tribble(
      ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
      2000,  "ESP-1800-2025", "crop_production", 328,            2559,           "supply", 60,
      2000,  "ESP-1800-2025", "crop_production", 328,            2661,           "supply", 40,
      2000,  "ESP-1800-2025", "crop_production", 328,            2106,           "supply", 20,
      2000,  "ESP-1800-2025", "crop_production", 328,            2559,           "use",    5
    )

    result |>
      .expect_equal_unordered(expected)
  })
})

testthat::test_that(".build_livestock_supply uses heads when CBS is unavailable", {
  husbandry_items <- tibble::tibble(
    live_anim_code = c(1, 2)
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 10,              1,              NA,              "heads",  100,
    2000,  "ESP-1800-2025", 11,              2,              NA,              "heads",  200,
    2000,  "ESP-1800-2025", 12,              3,              NA,              "heads",  300,
    2000,  "ESP-1800-2025", 13,              1,              NA,              "tonnes", 50
  )

  result <- .build_livestock_supply(
    primary_prod,
    husbandry_items
  )

  testthat::expect_equal(nrow(result), 2)
  testthat::expect_equal(
    sort(result$value),
    sort(c(100, 200))
  )
})

testthat::test_that(".build_livestock_supply ignores non-heads rows", {
  husbandry_items <- tibble::tibble(
    live_anim_code = c(1, 2)
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 10,              1,              NA,              "heads",  100,
    2000,  "ESP-1800-2025", 11,              2,              NA,              "heads",  200,
    2000,  "ESP-1800-2025", 12,              1,              NA,              "tonnes", 50
  )

  result <- .build_livestock_supply(
    primary_prod,
    husbandry_items
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000,  "ESP-1800-2025", 1,              1,              100,
    2000,  "ESP-1800-2025", 2,              2,              200
  )

  result |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_livestock_supply keeps live animals in head units", {
  husbandry_items <- tibble::tibble(
    live_anim_code = 1L
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 9,               1,              NA,              "heads",  1000,
    2000,  "ESP-1800-2025", 10,              50,             1,               "tonnes", 80,
    2000,  "ESP-1800-2025", 11,              51,             1,               "tonnes", 20
  )
  result <- .build_livestock_supply(
    primary_prod,
    husbandry_items
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000,  "ESP-1800-2025", 1,              1,              1000
  )

  result |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_livestock_prods_supply filters tonnes items", {
  husbandry_items <- tibble::tibble(
    live_anim_code = c(1, 2)
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 10,              50,             1,               "tonnes", 100,
    2000,  "ESP-1800-2025", 11,              51,             1,               "tonnes", 200,
    2000,  "ESP-1800-2025", 12,              52,             3,               "tonnes", 300,
    2000,  "ESP-1800-2025", 12,              1,              NA,              "LU",     300
  )
  slaughter_product_items <- tibble::tibble(item_cbs_code = 50L)

  result <- .build_livestock_prods_supply(
    primary_prod,
    husbandry_items,
    slaughter_product_items
  )

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$value, 200)
  testthat::expect_equal(result$proc_cbs_code, 1)
  testthat::expect_equal(result$item_cbs_code, 51)
})

testthat::test_that(".build_slaughtering consumes live animals and supplies slaughter products", {
  slaughter_items <- tibble::tibble(live_anim_code = 1L)
  slaughter_product_items <- tibble::tibble(item_cbs_code = c(50L, 51L))
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~processing,
    2000,  "ESP-1800-2025", 1,              10,
    2000,  "ESP-1800-2025", 2,              20
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 10,              50,             1,               "tonnes", 100,
    2000,  "ESP-1800-2025", 11,              51,             1,               "tonnes", 25,
    2000,  "ESP-1800-2025", 12,              52,             1,               "tonnes", 30
  )

  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,    ~proc_cbs_code, ~item_cbs_code, ~value, ~type,
    2000,  "ESP-1800-2025", "slaughtering", 1,              1,              10,     "use",
    2000,  "ESP-1800-2025", "slaughtering", 1,              50,             100,    "supply",
    2000,  "ESP-1800-2025", "slaughtering", 1,              51,             25,     "supply"
  )

  .build_slaughtering(
    slaughter_items,
    slaughter_product_items,
    cbs,
    primary_prod
  ) |>
    .expect_equal_unordered(expected)
})

testthat::test_that(".build_crop_production combines supply and use", {
  testthat::skip_if_not_installed("pointblank")
  .with_full_recovery({
    crop_prod_items <- tibble::tibble(
      item_prod_code = c(1)
    )
    cbs <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed,
      2000,  "ESP-1800-2025", 10,             5
    )
    primary_prod <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2000,  "ESP-1800-2025", 1,               10,             NA,              "tonnes", 100
    )
    crop_residues <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2000,  "ESP-1800-2025", 10,                  200,                    30
    )

    result <- .build_crop_production(
      crop_prod_items,
      cbs,
      primary_prod,
      crop_residues
    )

    pointblank::expect_col_vals_in_set(
      result,
      "proc_group",
      set = "crop_production"
    )
    pointblank::expect_col_vals_in_set(
      result,
      "type",
      set = c("supply", "use")
    )
    supply <- result |>
      dplyr::filter(type == "supply")
    use <- result |>
      dplyr::filter(type == "use")
    testthat::expect_equal(nrow(supply), 2)
    testthat::expect_equal(nrow(use), 1)
    testthat::expect_equal(use$value, 5)
  })
})

testthat::test_that(".build_husbandry combines feed use and livestock supply", {
  testthat::skip_if_not_installed("pointblank")
  husbandry_items <- tibble::tibble(
    live_anim_code = c(1)
  )
  feed_intake <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
    2000,  "ESP-1800-2025", 1,               50,             20
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 10,              1,              NA,              "heads",  100,
    2000,  "ESP-1800-2025", 11,              60,             1,               "tonnes", 40
  )

  result <- .build_husbandry(
    husbandry_items,
    feed_intake,
    primary_prod
  )

  pointblank::expect_col_vals_in_set(
    result,
    "proc_group",
    set = "husbandry"
  )
  use_rows <- result |>
    dplyr::filter(type == "use")
  supply_rows <- result |>
    dplyr::filter(type == "supply")
  testthat::expect_equal(nrow(use_rows), 1)
  testthat::expect_equal(nrow(supply_rows), 2)
})

testthat::test_that(".build_supply_use_from_inputs includes all livestock item types", {
  items_cbs <- tibble::tribble(
    ~item_cbs_code, ~item_type,
    1,              "livestock",
    2,              "livestock_meat",
    3,              "livestock_draft",
    4,              "other"
  )
  items_prod <- tibble::tibble(
    item_prod_code = integer(),
    item_type = character()
  )
  coeffs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_to_process = integer(),
    value_to_process = double(),
    item_cbs_code_processed = integer(),
    final_value_processed = double()
  )
  cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    seed = double(),
    processing = double()
  )
  crop_residues <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = double()
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code,
    ~live_anim_code, ~unit,   ~value,
    2000,  "ESP-1800-2025", 10,              1,
    NA,              "heads", 10,
    2000,  "ESP-1800-2025", 11,              2,
    NA,              "heads", 20,
    2000,  "ESP-1800-2025", 12,              3,
    NA,              "heads", 30,
    2000,  "ESP-1800-2025", 13,              4,
    NA,              "heads", 40
  )
  feed_intake <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
    2000,  "ESP-1800-2025", 1,               50,             10,
    2000,  "ESP-1800-2025", 2,               50,             20,
    2000,  "ESP-1800-2025", 3,               50,             30
  )

  result <- .build_supply_use_from_inputs(
    items_prod,
    items_cbs,
    coeffs,
    cbs,
    crop_residues,
    primary_prod,
    feed_intake
  )

  husbandry_use <- result |>
    dplyr::filter(proc_group == "husbandry", type == "use")
  husbandry_supply <- result |>
    dplyr::filter(proc_group == "husbandry", type == "supply")

  testthat::expect_equal(
    sort(unique(husbandry_use$proc_cbs_code)),
    c(1, 2, 3)
  )
  testthat::expect_equal(
    sort(unique(husbandry_supply$proc_cbs_code)),
    c(1, 2, 3)
  )
})

testthat::test_that(".build_supply_use_from_inputs connects animal draught to crops", {
  items_cbs <- tibble::tribble(
    ~item_cbs_code, ~item_type,
    1096,           "livestock_draft",
    4000,           "other"
  )
  items_prod <- tibble::tibble(
    item_prod_code = 10L,
    item_type = "crop_product"
  )
  coeffs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_to_process = integer(),
    value_to_process = double(),
    item_cbs_code_processed = integer(),
    final_value_processed = double()
  )
  cbs <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 20L,
    seed = 0,
    processing = 0
  )
  crop_residues <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = double()
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code,
    ~live_anim_code, ~unit,    ~value,
    2000,  "ESP-1800-2025", 1,               1096,
    NA,              "LU",     10,
    2000,  "ESP-1800-2025", 10,              20,
    NA,              "ha",     100,
    2000,  "ESP-1800-2025", 10,              20,
    NA,              "tonnes", 200
  )
  feed_intake <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
    2000,  "ESP-1800-2025", 1096,            50,             10
  )

  result <- .build_supply_use_from_inputs(
    items_prod,
    items_cbs,
    coeffs,
    cbs,
    crop_residues,
    primary_prod,
    feed_intake
  )

  draught_supply <- result |>
    dplyr::filter(
      proc_group == "animal_draught",
      type == "supply",
      item_cbs_code == 4000L
    )
  draught_use <- result |>
    dplyr::filter(
      proc_group == "crop_production",
      type == "use",
      item_cbs_code == 4000L
    )

  testthat::expect_equal(nrow(draught_supply), 1)
  testthat::expect_equal(nrow(draught_use), 1)
  testthat::expect_equal(
    draught_supply$value,
    10 * 4 * .animal_draught_tj_per_lu_hour() * 365
  )
  testthat::expect_equal(draught_use$value, draught_supply$value)
})

# build_supply_use (exported entry point) --------------------------------------

testthat::test_that("build_supply_use() calls .build_redistribute_intake() with a valid feed_mode", {
  # Regression for #176: the exported build_supply_use() built its feed_intake
  # input via .build_redistribute_intake() without passing feed_mode, which
  # has no default and is required -- every real (non-example) call aborted
  # with "argument 'feed_mode' is missing, with no default" before building
  # anything. The mock below mirrors .build_redistribute_intake()'s real
  # signature (feed_mode with no default) so a regression reproduces the
  # exact original error instead of silently accepting a missing argument.
  cap <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    get_wide_cbs = function(...) "cbs_stub",
    get_primary_production = function(...) "primary_prod_stub",
    get_processing_coefs = function(...) "coeffs_stub",
    get_primary_residues = function(...) "residues_stub",
    .build_redistribute_intake = function(
      grain,
      demand_tier,
      feed_mode,
      production = NULL,
      cbs = NULL,
      years = NULL,
      format = c("redistribute", "cbs")
    ) {
      cap$captured <- list(
        grain = grain,
        demand_tier = demand_tier,
        feed_mode = feed_mode,
        format = rlang::arg_match(format)
      )
      "feed_intake_stub"
    },
    .build_supply_use_from_inputs = function(
      items_prod,
      items_cbs,
      coeffs,
      cbs,
      crop_residues,
      primary_prod,
      feed_intake
    ) {
      # Force feed_intake's promise: build_supply_use() constructs it via
      # .build_redistribute_intake() lazily as this call's argument, so it
      # would otherwise never actually run under R's lazy evaluation.
      force(feed_intake)
      "supply_use_stub"
    },
    .add_reporting_polity_columns = function(x) x
  )

  result <- build_supply_use()

  testthat::expect_equal(result, "supply_use_stub")
  testthat::expect_equal(cap$captured$feed_mode, "historical")
  testthat::expect_equal(cap$captured$format, "cbs")
})

testthat::test_that("supply-use supplies the recovered residue, not the whole crop", {
  # whep#1003 made the CBS `production` element carry only the residue that
  # leaves the field. The supply matrix and the output vector must describe
  # the same commodity: `.build_mr_supply()` reads these rows while
  # `.build_output_vector()` reads CBS production, and a mismatch does not
  # surface as an error -- the output vector falls back to a Z/Y-derived
  # figure where CBS production is 0, and the residue column of A is inflated
  # by 1 / recovery elsewhere.
  cbs_items <- tibble::tibble(item_cbs_code_crop = 2511L)
  residues <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1800-2025",
    item_cbs_code_crop = 2511L,
    item_cbs_code_residue = 2105L,
    value = 1000
  )
  supply <- whep:::.build_supply_crop_residue(cbs_items, residues)
  testthat::expect_equal(nrow(supply), 1L)
  # Recovery is a positive fraction, so the supplied mass is strictly between
  # zero and the standing residue.
  testthat::expect_lt(supply$value, 1000)
  testthat::expect_gt(supply$value, 0)

  # And it must equal what the CBS path books as production for the same rows,
  # which is the invariant the two sides were violating.
  cbs_side <- whep:::.residue_recovered_split(residues, warn = FALSE)
  testthat::expect_equal(supply$value, cbs_side$recovered)
})

# whep#181: boundary contract at the supply-use assembly entry.

supply_use_seam_inputs <- function() {
  list(
    cbs = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed, ~processing,
      2000L, "ESP-1800-2025", 1L,             0,     10
    ),
    feed_intake = tibble::tribble(
      ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
      2000L, "ESP-1800-2025", 1L,              50L,            10
    )
  )
}

testthat::test_that("supply-use inputs pass the seam contract when complete", {
  x <- supply_use_seam_inputs()
  testthat::expect_no_error(
    whep:::.check_supply_use_inputs(x$cbs, x$feed_intake)
  )
})

testthat::test_that("a cbs without processing is refused, not unslaughtered", {
  x <- supply_use_seam_inputs()
  cbs <- dplyr::select(x$cbs, -processing)
  # The silent outcome the guard prevents: no slaughtering rows at all.
  slaughtered <- whep:::.build_slaughtering(
    tibble::tibble(live_anim_code = 1L),
    tibble::tibble(item_cbs_code = 50L),
    cbs,
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2000L, "ESP-1800-2025", 50L,            1L,              "tonnes", 100
    )
  )
  testthat::expect_equal(nrow(slaughtered), 0L)
  testthat::expect_error(
    whep:::.check_supply_use_inputs(cbs, x$feed_intake),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("feed_intake with a missing column or NA code is refused", {
  x <- supply_use_seam_inputs()
  no_supply <- dplyr::select(x$feed_intake, -supply)
  testthat::expect_error(
    whep:::.check_supply_use_inputs(x$cbs, no_supply),
    class = "whep_error_schema_violation"
  )
  na_item <- dplyr::mutate(x$feed_intake, item_cbs_code = NA_integer_)
  testthat::expect_error(
    whep:::.check_supply_use_inputs(x$cbs, na_item),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("the supply-use assembly applies the seam contract", {
  x <- supply_use_seam_inputs()
  testthat::expect_error(
    whep:::.build_supply_use_from_inputs(
      items_prod = tibble::tibble(item_prod_code = integer(), item_type = ""),
      items_cbs = tibble::tibble(item_cbs_code = integer(), item_type = ""),
      coeffs = NULL,
      cbs = dplyr::select(x$cbs, -processing),
      crop_residues = NULL,
      primary_prod = NULL,
      feed_intake = x$feed_intake
    ),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that("supply-use emits zero NA polity_code rows and refuses mixed keys (#1674)", {
  items_prod <- tibble::tribble(
    ~item_prod_code, ~item_type,
    15L,             "crop_product"
  )
  items_cbs <- tibble::tribble(
    ~item_cbs_code, ~item_type,
    2511L,          "crop",
    961L,           "livestock_meat",
    2731L,          "slaughter_product",
    2515L,          "processed"
  )
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~production, ~import, ~export, ~food, ~feed, ~seed, ~processing, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2020L, "ESP-1800-2025", 2511L,          "tonnes", 1000,        0,       0,       600,   100,   50,    200,         50,          0,                 0,
    2020L, "ESP-1800-2025", 961L,           "heads",  500,         0,       0,       0,     0,     0,     500,         0,           0,                 0
  )
  primary_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2020L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 1000,
    2020L, "ESP-1800-2025", 961L,            961L,           NA_integer_,     "heads",  1200,
    2020L, "ESP-1800-2025", 867L,            2731L,          961L,            "tonnes", 120
  )
  residues_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
    2020L, "ESP-1800-2025", 2511L,               2105L,                  800
  )
  feed_pol <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
    2020L, "ESP-1800-2025", 961L,            2511L,          100
  )
  coeffs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_to_process, ~value_to_process, ~item_cbs_code_processed, ~final_value_processed,
    2020L, "ESP-1800-2025", 2511L,                     200,               2515L,                    150
  )

  # Even when primary_prod also carries an auxiliary area_code column,
  # crop_production binds crop products and crop residues strictly on
  # polity_code with zero NA rows (regression for the W55 dual-key residue bug).
  primary_with_aux_area <- dplyr::mutate(primary_pol, area_code = 203L)
  su_pol <- whep:::.build_supply_use_from_inputs(
    items_prod = items_prod,
    items_cbs = items_cbs,
    coeffs = coeffs_pol,
    cbs = cbs_pol,
    crop_residues = residues_pol,
    primary_prod = primary_with_aux_area,
    feed_intake = feed_pol
  )

  testthat::expect_false("area_code" %in% names(su_pol))
  testthat::expect_true("polity_code" %in% names(su_pol))
  testthat::expect_false(anyNA(su_pol$polity_code))
  testthat::expect_true(all(su_pol$polity_code == "ESP-1800-2025"))
  residue_rows <- dplyr::filter(
    su_pol,
    proc_group == "crop_production",
    item_cbs_code == 2105L,
    type == "supply"
  )
  testthat::expect_equal(nrow(residue_rows), 1L)
  testthat::expect_equal(residue_rows$polity_code, "ESP-1800-2025")
  testthat::expect_true(all(whep::check_supply_use_balance(cbs_pol)$balanced))

  # Mismatched legacy area_code-only input is refused loudly at the seam
  # instead of silently binding NA territory rows.
  primary_area_only <- dplyr::mutate(
    dplyr::select(primary_pol, -"polity_code"),
    area_code = 203L
  )
  testthat::expect_error(
    whep:::.build_supply_use_from_inputs(
      items_prod = items_prod,
      items_cbs = items_cbs,
      coeffs = coeffs_pol,
      cbs = cbs_pol,
      crop_residues = residues_pol,
      primary_prod = primary_area_only,
      feed_intake = feed_pol
    ),
    class = "whep_error_schema_violation"
  )
})

testthat::test_that(".build_use_crop_production handles zero/NA supply fallback, duplicates, empty, and polity_code", {
  # Multi-process with all-zero/NA supply_value splits equally (1 / process_count);
  # single-process keeps full seed; duplicate (year, polity, proc, item) rows sum;
  # zero and NA seed rows are dropped; integer/double join keys align cleanly.
  cbs_items <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~supply_value,
    2000L, "ESP-1800-2025", 100L,           2570,           0,
    2000L, "ESP-1800-2025", 200L,           2570,           NA_real_,
    2000L, "ESP-1800-2025", 2511L,          2511,           NA_real_,
    2000L, "ESP-1800-2025", 300L,           2571,           75,
    2000L, "ESP-1800-2025", 300L,           2571,           25,
    2000L, "ESP-1800-2025", 301L,           2571,           100
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~seed,
    2000L, "ESP-1800-2025", 2570L,          60,
    2000L, "ESP-1800-2025", 2511L,          40,
    2000L, "ESP-1800-2025", 2571L,          200,
    2000L, "ESP-1800-2025", 2572L,          0,
    2000L, "ESP-1800-2025", 2573L,          NA_real_
  )

  actual <- whep:::.build_use_crop_production(cbs_items, cbs)
  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_cbs_code, ~item_cbs_code, ~value,
    2000L, "ESP-1800-2025", 100L,           2570,           30,
    2000L, "ESP-1800-2025", 200L,           2570,           30,
    2000L, "ESP-1800-2025", 2511L,          2511,           40,
    2000L, "ESP-1800-2025", 300L,           2571,           100,
    2000L, "ESP-1800-2025", 301L,           2571,           100
  )
  .expect_equal_unordered(actual, expected)
  testthat::expect_null(attr(actual, ".internal.selfref"))

  # Empty result when no positive seed rows exist
  empty_res <- whep:::.build_use_crop_production(
    cbs_items,
    dplyr::mutate(cbs, seed = 0)
  )
  testthat::expect_identical(nrow(empty_res), 0L)
  testthat::expect_identical(
    names(empty_res),
    c("year", "polity_code", "proc_cbs_code", "item_cbs_code", "value")
  )
})

testthat::test_that(".sum_by_dt matches grouped sum semantics on edge cases and strips selfref", {
  df <- tibble::tibble(
    year = c(2001L, 2000L, 2001L, 2000L, NA_integer_, NA_integer_),
    polity_code = c(
      "ESP-1800-2025",
      "FRA-1800-2025",
      "ESP-1800-2025",
      "FRA-1800-2025",
      NA_character_,
      NA_character_
    ),
    value = c(1.5, NA_real_, 2.5, NA_real_, 10, NaN)
  )
  df_before <- df

  actual <- whep:::.sum_by_dt(
    df,
    by_cols = c("year", "polity_code"),
    value_col = "value",
    out_col = "supply_value"
  )
  expected <- tibble::tibble(
    year = c(2001L, 2000L, NA_integer_),
    polity_code = c("ESP-1800-2025", "FRA-1800-2025", NA_character_),
    supply_value = c(4, 0, 10)
  )

  testthat::expect_identical(actual, expected)
  testthat::expect_identical(df, df_before)
  testthat::expect_null(attr(actual, ".internal.selfref"))

  # Row subsetting preserves first-appearance order and empty types
  sub_actual <- whep:::.sum_by_dt(
    df,
    by_cols = c("year", "polity_code"),
    value_col = "value",
    out_col = "supply_value",
    rows = c(1L, 3L)
  )
  testthat::expect_identical(
    sub_actual,
    tibble::tibble(
      year = 2001L,
      polity_code = "ESP-1800-2025",
      supply_value = 4
    )
  )

  empty_dbl <- whep:::.sum_by_dt(
    df,
    by_cols = c("year", "polity_code"),
    value_col = "value",
    out_col = "supply_value",
    rows = integer()
  )
  testthat::expect_identical(
    empty_dbl,
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      supply_value = double()
    )
  )
  testthat::expect_null(attr(empty_dbl, ".internal.selfref"))

  int_df <- tibble::tibble(
    year = c(2000L, 2000L),
    area_code = c(1L, 1L),
    value = c(3L, NA_integer_)
  )
  int_res <- whep:::.sum_by_dt(
    int_df,
    by_cols = c("year", "area_code"),
    value_col = "value",
    out_col = "value"
  )
  testthat::expect_identical(
    int_res,
    tibble::tibble(year = 2000L, area_code = 1L, value = 3L)
  )

  empty_int <- whep:::.sum_by_dt(
    int_df[0L, ],
    by_cols = c("year", "area_code"),
    value_col = "value",
    out_col = "value"
  )
  testthat::expect_identical(typeof(empty_int$value), "integer")
})

testthat::test_that(".build_crop_production handles zero-seed fast path, draught, duplicate item keys, and polity_code", {
  .with_full_recovery({
    crop_prod_items <- tibble::tibble(item_prod_code = c(15L, 329L, 767L))
    draft_items <- tibble::tibble(live_anim_code = 1096L, work_hours_day = 4)
    primary_prod <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 60,
      2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 40,
      2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     30,
      2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     10,
      2000L, "ESP-1800-2025", 328L,            328L,           NA_integer_,     "ha",     60,
      2000L, "ESP-1800-2025", 329L,            2559L,          NA_integer_,     "tonnes", 70,
      2000L, "ESP-1800-2025", 767L,            2661L,          NA_integer_,     "tonnes", 30,
      2000L, "ESP-1800-2025", 1096L,           1096L,          NA_integer_,     "LU",     10
    )
    crop_residues <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2000L, "ESP-1800-2025", 2511L,               2105L,                  25,
      2000L, "ESP-1800-2025", 328L,                2106L,                  15
    )
    cbs_zero_seed <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed,
      2000L, "ESP-1800-2025", 2511L,          0,
      2000L, "ESP-1800-2025", 2559L,          NA_real_
    )

    # Zero/NA seed fast path drops seed use while keeping supply and draught use
    res_no_seed <- whep:::.build_crop_production(
      crop_prod_items,
      cbs_zero_seed,
      primary_prod,
      crop_residues,
      draft_items,
      4000L
    )
    testthat::expect_null(attr(res_no_seed, ".internal.selfref"))
    seed_rows <- dplyr::filter(
      res_no_seed,
      type == "use",
      item_cbs_code != 4000L
    )
    testthat::expect_identical(nrow(seed_rows), 0L)
    draught_rows <- dplyr::filter(
      res_no_seed,
      type == "use",
      item_cbs_code == 4000L
    )
    total_draught <- 10 * 4 * whep:::.animal_draught_tj_per_lu_hour() * 365
    testthat::expect_equal(
      dplyr::arrange(draught_rows, proc_cbs_code)$value,
      total_draught * c(0.6, 0.4)
    )

    # Duplicate crop_prod_items hits the fallback join branch with exact semantics
    dup_items <- tibble::tibble(item_prod_code = c(15L, 15L))
    testthat::expect_warning(
      dup_prod <- whep:::.build_supply_crop_product(dup_items, primary_prod),
      class = "dplyr_warning_join_relationship_many_to_many"
    )
    testthat::expect_equal(dup_prod$value, 200)
    testthat::expect_null(attr(dup_prod, ".internal.selfref"))

    testthat::expect_warning(
      dup_area <- whep:::.build_crop_area_processes(dup_items, primary_prod),
      class = "dplyr_warning_join_relationship_many_to_many"
    )
    testthat::expect_equal(dup_area$crop_area, 80)
    testthat::expect_null(attr(dup_area, ".internal.selfref"))

    # Positive seed rows attach cleanly on polity_code
    cbs_pos <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed,
      2000L, "ESP-1800-2025", 2511L,          12,
      2000L, "ESP-1800-2025", 2559L,          5
    )
    res_pol <- whep:::.build_crop_production(
      crop_prod_items,
      cbs_pos,
      primary_prod,
      crop_residues,
      draft_items,
      4000L
    )
    testthat::expect_null(attr(res_pol, ".internal.selfref"))
    seed_pos <- dplyr::filter(res_pol, type == "use", item_cbs_code != 4000L)
    testthat::expect_equal(
      dplyr::arrange(seed_pos, item_cbs_code)$value,
      c(12, 5)
    )
  })
})

testthat::test_that(".build_slaughtering aggregates multiple products, NA values, duplicate keys, and polity_code", {
  slaughter_items <- tibble::tibble(live_anim_code = c(866L, 1034L))
  slaughter_product_items <- tibble::tibble(item_cbs_code = c(2731L, 2736L))
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~processing,
    2000L, "ESP-1800-2025", 866L,           15,
    2000L, "ESP-1800-2025", 1034L,          0
  )
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000L, "ESP-1800-2025", 867L,            2731L,          866L,            "tonnes", 80,
    2000L, "ESP-1800-2025", 868L,            2731L,          866L,            "tonnes", 20,
    2000L, "ESP-1800-2025", 869L,            2736L,          866L,            "tonnes", NA_real_,
    2000L, "ESP-1800-2025", 1035L,           2731L,          1034L,           "tonnes", 50
  )

  actual <- whep:::.build_slaughtering(
    slaughter_items,
    slaughter_product_items,
    cbs,
    primary_prod
  )
  expected <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,    ~proc_cbs_code, ~item_cbs_code, ~value, ~type,
    2000L, "ESP-1800-2025", "slaughtering", 866L,           866L,           15,     "use",
    2000L, "ESP-1800-2025", "slaughtering", 866L,           2731L,          100,    "supply",
    2000L, "ESP-1800-2025", "slaughtering", 866L,           2736L,          0,      "supply",
    2000L, "ESP-1800-2025", "slaughtering", 1034L,          2731L,          50,     "supply"
  )
  .expect_equal_unordered(actual, expected)
  testthat::expect_null(attr(actual, ".internal.selfref"))

  # Duplicate slaughter_items hits the fallback join branch
  testthat::expect_warning(
    dup_sl <- whep:::.build_slaughtering(
      tibble::tibble(live_anim_code = c(866L, 866L)),
      slaughter_product_items,
      cbs,
      primary_prod
    ),
    class = "dplyr_warning_join_relationship_many_to_many"
  )
  testthat::expect_equal(
    dplyr::filter(dup_sl, type == "supply", item_cbs_code == 2731L)$value,
    200
  )
  testthat::expect_null(attr(dup_sl, ".internal.selfref"))
})

testthat::test_that("supply_use preserves data.table immutability, provenance, and empty schemas", {
  items_cbs <- tibble::tribble(
    ~item_cbs_code, ~item_type,
    2511L,          "crop_product",
    866L,           "livestock",
    1096L,          "livestock_draft",
    2731L,          "slaughter_product",
    4000L,          "animal_draught"
  )
  items_prod <- tibble::tribble(
    ~item_prod_code, ~item_type,
    15L,             "crop_product"
  )
  cbs_dt <- data.table::data.table(
    year = c(2000L, 2000L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 866L),
    seed = c(10, 0),
    processing = c(0, 15)
  )
  pp_dt <- data.table::data.table(
    year = c(2000L, 2000L, 2000L, 2000L, 2000L),
    polity_code = rep("ESP-1800-2025", 5L),
    item_prod_code = c(15L, 15L, 866L, 1096L, 867L),
    item_cbs_code = c(2511L, 2511L, 866L, 1096L, 2731L),
    live_anim_code = c(
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      866L
    ),
    unit = c("tonnes", "ha", "heads", "LU", "tonnes"),
    value = c(100, 50, 200, 10, 40)
  )
  res_dt <- data.table::data.table(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_cbs_code_crop = 2511L,
    item_cbs_code_residue = 2105L,
    value = 30
  )
  fi_dt <- data.table::data.table(
    year = c(2000L, 2000L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    live_anim_code = c(866L, 1096L),
    item_cbs_code = c(2511L, 2511L),
    supply = c(25, 12)
  )
  cf_dt <- data.table::data.table(
    year = c(2000L, 2000L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code_to_process = c(2511L, 2511L),
    value_to_process = c(20, 20),
    item_cbs_code_processed = c(3001L, 3002L),
    final_value_processed = c(14, 4)
  )

  su_out <- suppressWarnings(whep:::.build_supply_use_from_inputs(
    items_prod = items_prod,
    items_cbs = items_cbs,
    coeffs = cf_dt,
    cbs = cbs_dt,
    crop_residues = res_dt,
    primary_prod = pp_dt,
    feed_intake = fi_dt
  ))
  use_husb <- whep:::.build_use_husbandry(fi_dt)
  snap_su <- data.table::copy(su_out)
  snap_uh <- data.table::copy(use_husb)

  data.table::setorderv(fi_dt, "supply")
  data.table::setorderv(pp_dt, "value")
  data.table::setorderv(cf_dt, "final_value_processed")
  testthat::expect_identical(su_out, snap_su)
  testthat::expect_identical(use_husb, snap_uh)
  testthat::expect_null(attr(su_out, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(use_husb, ".internal.selfref", exact = TRUE))

  # Restricted provenance propagates from any supply-use input table.
  fi_res <- whep::whep_carry_access(
    tibble::as_tibble(fi_dt) |> dplyr::mutate(data_access = "restricted")
  )
  su_res <- suppressWarnings(whep:::.build_supply_use_from_inputs(
    items_prod = items_prod,
    items_cbs = items_cbs,
    coeffs = tibble::as_tibble(cf_dt),
    cbs = tibble::as_tibble(cbs_dt),
    crop_residues = tibble::as_tibble(res_dt),
    primary_prod = tibble::as_tibble(pp_dt),
    feed_intake = fi_res
  ))
  testthat::expect_identical(whep::whep_data_access(su_res), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_use_husbandry(fi_res)),
    "restricted"
  )

  # Empty double-year primary_prod in draught supply preserves year type.
  empty_pp <- tibble::tibble(
    year = double(),
    polity_code = character(),
    item_prod_code = integer(),
    item_cbs_code = integer(),
    live_anim_code = integer(),
    unit = character(),
    value = double()
  )
  empty_dr <- whep:::.build_animal_draught_supply(
    empty_pp,
    tibble::tibble(live_anim_code = 1096L),
    4000L
  )
  testthat::expect_identical(nrow(empty_dr), 0L)
  testthat::expect_true(is.double(empty_dr$year))
})

# ---- Expanded offline invariants and edge cases -----------------------------

testthat::test_that("supply-use enforces draught, seed, processing, and slaughter conservation invariants", {
  .with_full_recovery({
    items_cbs <- tibble::tribble(
      ~item_cbs_code, ~item_type,
      2511L,          "crop",
      2559L,          "crop",
      2661L,          "crop",
      866L,           "livestock_meat",
      946L,           "livestock_draft",
      1096L,          "livestock_draft",
      2731L,          "slaughter_product",
      2848L,          "livestock_product",
      4000L,          "other"
    )
    items_prod <- tibble::tribble(
      ~item_prod_code, ~item_type,
      15L,             "crop_product",
      329L,            "crop_product",
      767L,            "crop_product"
    )
    cbs <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed, ~processing,
      2000L, "ESP-1800-2025", 2511L,          45,    200,
      2000L, "ESP-1800-2025", 2559L,          15,    0,
      2000L, "ESP-1800-2025", 866L,           0,     30,
      2001L, "ESP-1800-2025", 2511L,          50,    100,
      2000L, "FRA-1919-2025", 2511L,          80,    0,
      2000L, "FRA-1919-2025", 866L,           0,     12
    )
    primary_prod <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 400,
      2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     80,
      2000L, "ESP-1800-2025", 328L,            328L,           NA_integer_,     "ha",     20,
      2000L, "ESP-1800-2025", 329L,            2559L,          NA_integer_,     "tonnes", 60,
      2000L, "ESP-1800-2025", 767L,            2661L,          NA_integer_,     "tonnes", 40,
      2000L, "ESP-1800-2025", 866L,            866L,           NA_integer_,     "heads",  500,
      2000L, "ESP-1800-2025", 867L,            2731L,          866L,            "tonnes", 90,
      2000L, "ESP-1800-2025", 882L,            2848L,          866L,            "tonnes", 150,
      2000L, "ESP-1800-2025", 946L,            946L,           NA_integer_,     "LU",     10,
      2000L, "ESP-1800-2025", 1096L,           1096L,          NA_integer_,     "LU",     25,
      2001L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 420,
      2001L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     100,
      2001L, "ESP-1800-2025", 1096L,           1096L,          NA_integer_,     "LU",     20,
      2000L, "FRA-1919-2025", 15L,             2511L,          NA_integer_,     "tonnes", 600,
      2000L, "FRA-1919-2025", 15L,             2511L,          NA_integer_,     "ha",     120,
      2000L, "FRA-1919-2025", 866L,            866L,           NA_integer_,     "heads",  300,
      2000L, "FRA-1919-2025", 867L,            2731L,          866L,            "tonnes", 50,
      2000L, "FRA-1919-2025", 1096L,           1096L,          NA_integer_,     "LU",     15
    )
    crop_residues <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2000L, "ESP-1800-2025", 2511L,               2105L,                  120,
      2000L, "ESP-1800-2025", 328L,                2106L,                  30,
      2000L, "FRA-1919-2025", 2511L,               2105L,                  180
    )
    feed_intake <- tibble::tribble(
      ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
      2000L, "ESP-1800-2025", 866L,            2511L,          70,
      2000L, "ESP-1800-2025", 1096L,           2105L,          25,
      2000L, "FRA-1919-2025", 866L,            2511L,          40
    )
    coeffs <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_to_process, ~value_to_process, ~item_cbs_code_processed, ~final_value_processed,
      2000L, "ESP-1800-2025", 2511L,                     200,               3001L,                    140,
      2000L, "ESP-1800-2025", 2511L,                     200,               3002L,                    45,
      2001L, "ESP-1800-2025", 2511L,                     100,               3001L,                    75
    )

    su <- whep:::.build_supply_use_from_inputs(
      items_prod = items_prod,
      items_cbs = items_cbs,
      coeffs = coeffs,
      cbs = cbs,
      crop_residues = crop_residues,
      primary_prod = primary_prod,
      feed_intake = feed_intake
    )

    # Exact schema and domain invariants.
    testthat::expect_named(
      su,
      c(
        "year",
        "polity_code",
        "proc_group",
        "proc_cbs_code",
        "item_cbs_code",
        "type",
        "value"
      )
    )
    testthat::expect_true(all(su$type %in% c("supply", "use")))
    testthat::expect_true(all(
      su$proc_group %in%
        c(
          "crop_production",
          "animal_draught",
          "husbandry",
          "slaughtering",
          "processing"
        )
    ))
    testthat::expect_false(anyNA(su$polity_code))
    testthat::expect_true(all(su$value >= 0))

    # Invariant 1: Draught energy is conserved per (year, polity_code).
    dr_sup <- su |>
      dplyr::filter(
        .data$proc_group == "animal_draught",
        .data$type == "supply"
      ) |>
      dplyr::summarise(sup = sum(.data$value), .by = c("year", "polity_code"))
    dr_use <- su |>
      dplyr::filter(
        .data$proc_group == "crop_production",
        .data$type == "use",
        .data$item_cbs_code == 4000L
      ) |>
      dplyr::summarise(use = sum(.data$value), .by = c("year", "polity_code"))
    dr_chk <- dplyr::full_join(dr_sup, dr_use, by = c("year", "polity_code"))
    testthat::expect_equal(dr_chk$use, dr_chk$sup, tolerance = 1e-12)

    # Invariant 2: Seed use conserves CBS seed across crop processes.
    seed_use <- su |>
      dplyr::filter(
        .data$proc_group == "crop_production",
        .data$type == "use",
        .data$item_cbs_code != 4000L
      ) |>
      dplyr::summarise(
        use = sum(.data$value),
        .by = c("year", "polity_code", "item_cbs_code")
      )
    cbs_seed <- dplyr::filter(cbs, .data$seed > 0)
    seed_chk <- dplyr::full_join(
      cbs_seed,
      seed_use,
      by = c("year", "polity_code", "item_cbs_code")
    )
    testthat::expect_equal(seed_chk$use, seed_chk$seed)

    # Invariant 3: Slaughter products never leak into husbandry supply.
    husb_items <- su |>
      dplyr::filter(.data$proc_group == "husbandry", .data$type == "supply") |>
      dplyr::pull(.data$item_cbs_code)
    slau_items <- su |>
      dplyr::filter(
        .data$proc_group == "slaughtering",
        .data$type == "supply"
      ) |>
      dplyr::pull(.data$item_cbs_code)
    testthat::expect_false(2731L %in% husb_items)
    testthat::expect_true(2848L %in% husb_items)
    testthat::expect_true(all(slau_items == 2731L))

    # Invariant 4: Processing emits one use row per unique input and all outputs.
    proc_use <- dplyr::filter(
      su,
      .data$proc_group == "processing",
      .data$type == "use"
    )
    proc_sup <- dplyr::filter(
      su,
      .data$proc_group == "processing",
      .data$type == "supply"
    )
    testthat::expect_equal(nrow(proc_use), 2L)
    testthat::expect_equal(sum(proc_use$value), 300)
    testthat::expect_equal(nrow(proc_sup), 3L)
    testthat::expect_equal(
      sum(proc_sup$value),
      sum(coeffs$final_value_processed)
    )

    # Invariant 5: Order-invariance on reversed input rows.
    su_rev <- whep:::.build_supply_use_from_inputs(
      items_prod = items_prod[rev(seq_len(nrow(items_prod))), ],
      items_cbs = items_cbs[rev(seq_len(nrow(items_cbs))), ],
      coeffs = coeffs[rev(seq_len(nrow(coeffs))), ],
      cbs = cbs[rev(seq_len(nrow(cbs))), ],
      crop_residues = crop_residues[rev(seq_len(nrow(crop_residues))), ],
      primary_prod = primary_prod[rev(seq_len(nrow(primary_prod))), ],
      feed_intake = feed_intake[rev(seq_len(nrow(feed_intake))), ]
    )
    .expect_equal_unordered(su_rev, su)
  })
})

testthat::test_that("supply-use handles residue-coded seed, 0-row inputs, and all seam abort paths", {
  # Residue item carrying positive seed hits the res_has_seed branch.
  .with_full_recovery({
    crop_items <- tibble::tibble(item_prod_code = 15L)
    pp <- tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 100
    )
    res <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2000L, "ESP-1800-2025", 2511L,               2105L,                  40
    )
    cbs_res_seed <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed,
      2000L, "ESP-1800-2025", 2105L,          8
    )
    cp_out <- whep:::.build_crop_production(crop_items, cbs_res_seed, pp, res)
    use_row <- dplyr::filter(cp_out, .data$type == "use")
    testthat::expect_equal(nrow(use_row), 1L)
    testthat::expect_equal(use_row$item_cbs_code, 2105L)
    testthat::expect_equal(use_row$proc_cbs_code, 2511L)
    testthat::expect_equal(use_row$value, 8)
  })

  # All-empty inputs produce a typed 0-row 7-column tibble.
  empty_su <- whep:::.build_supply_use_from_inputs(
    items_prod = tibble::tibble(
      item_prod_code = integer(),
      item_type = character()
    ),
    items_cbs = tibble::tibble(
      item_cbs_code = integer(),
      item_type = character()
    ),
    coeffs = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code_to_process = integer(),
      value_to_process = double(),
      item_cbs_code_processed = integer(),
      final_value_processed = double()
    ),
    cbs = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      seed = double(),
      processing = double()
    ),
    crop_residues = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code_crop = integer(),
      item_cbs_code_residue = integer(),
      value = double()
    ),
    primary_prod = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_prod_code = integer(),
      item_cbs_code = integer(),
      live_anim_code = integer(),
      unit = character(),
      value = double()
    ),
    feed_intake = tibble::tibble(
      year = integer(),
      polity_code = character(),
      live_anim_code = integer(),
      item_cbs_code = integer(),
      supply = double()
    )
  )
  testthat::expect_identical(nrow(empty_su), 0L)
  testthat::expect_named(
    empty_su,
    c(
      "year",
      "polity_code",
      "proc_group",
      "proc_cbs_code",
      "item_cbs_code",
      "type",
      "value"
    )
  )

  # Seam validation aborts for missing columns or NA keys across every table.
  x <- supply_use_seam_inputs()
  good_pp <- tibble::tibble(year = 2000L, polity_code = "ESP-1800-2025")
  good_cr <- tibble::tibble(year = 2000L, polity_code = "ESP-1800-2025")
  good_cf <- tibble::tibble(year = 2000L, polity_code = "ESP-1800-2025")

  testthat::expect_error(
    whep:::.check_supply_use_inputs(
      dplyr::select(x$cbs, -"seed"),
      x$feed_intake
    ),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep:::.check_supply_use_inputs(
      x$cbs,
      dplyr::mutate(x$feed_intake, polity_code = NA_character_)
    ),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep:::.check_supply_use_inputs(
      x$cbs,
      dplyr::mutate(x$feed_intake, live_anim_code = NA_integer_)
    ),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep:::.check_supply_use_inputs(
      x$cbs,
      x$feed_intake,
      crop_residues = dplyr::select(good_cr, -"polity_code")
    ),
    class = "whep_error_schema_violation"
  )
  testthat::expect_error(
    whep:::.check_supply_use_inputs(
      x$cbs,
      x$feed_intake,
      coeffs = dplyr::select(good_cf, -"year")
    ),
    class = "whep_error_schema_violation"
  )
  testthat::expect_no_error(
    whep:::.check_supply_use_inputs(
      x$cbs,
      x$feed_intake,
      primary_prod = good_pp,
      crop_residues = good_cr,
      coeffs = good_cf
    )
  )
})

testthat::test_that("supply-use propagates restricted provenance from every input and supports example=TRUE", {
  ex <- whep::build_supply_use(example = TRUE)
  testthat::expect_s3_class(ex, "tbl_df")
  testthat::expect_gt(nrow(ex), 0L)
  testthat::expect_true(all(
    c(
      "year",
      "proc_group",
      "proc_cbs_code",
      "item_cbs_code",
      "type",
      "value"
    ) %in%
      names(ex)
  ))

  items_cbs <- tibble::tribble(
    ~item_cbs_code, ~item_type,
    2511L,          "crop",
    866L,           "livestock_meat",
    2731L,          "slaughter_product"
  )
  items_prod <- tibble::tibble(item_prod_code = 15L, item_type = "crop_product")
  base_inputs <- list(
    cbs = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~seed, ~processing,
      2020L, "ESP-1800-2025", 2511L,          5,     0,
      2020L, "ESP-1800-2025", 866L,           0,     10
    ),
    crop_residues = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value,
      2020L, "ESP-1800-2025", 2511L,               2105L,                  100
    ),
    primary_prod = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
      2020L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 200,
      2020L, "ESP-1800-2025", 866L,            866L,           NA_integer_,     "heads",  100,
      2020L, "ESP-1800-2025", 867L,            2731L,          866L,            "tonnes", 40
    ),
    feed_intake = tibble::tribble(
      ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~supply,
      2020L, "ESP-1800-2025", 866L,            2511L,          30
    ),
    coeffs = tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code_to_process, ~value_to_process, ~item_cbs_code_processed, ~final_value_processed,
      2020L, "ESP-1800-2025", 2511L,                     50,                3001L,                    35
    )
  )

  # Marking any one of the 5 inputs restricted propagates to the assembled output.
  for (slot in names(base_inputs)) {
    cur <- base_inputs
    cur[[slot]] <- whep::whep_carry_access(
      dplyr::mutate(cur[[slot]], data_access = "restricted")
    )
    out <- whep:::.build_supply_use_from_inputs(
      items_prod = items_prod,
      items_cbs = items_cbs,
      coeffs = cur$coeffs,
      cbs = cur$cbs,
      crop_residues = cur$crop_residues,
      primary_prod = cur$primary_prod,
      feed_intake = cur$feed_intake
    )
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
  }

  # Empty restricted coeffs still propagates provenance through .build_processing().
  empty_cf_res <- whep::whep_carry_access(
    dplyr::mutate(base_inputs$coeffs[0L, ], data_access = character())
  )
  attr(empty_cf_res, "whep_access") <- "restricted"
  class(empty_cf_res) <- unique(c("whep_restricted_tbl", class(empty_cf_res)))
  proc_empty <- whep:::.build_processing(empty_cf_res)
  testthat::expect_identical(nrow(proc_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(proc_empty), "restricted")
})

testthat::test_that("supply-use private helpers handle edge cases, fallbacks, and type coercions", {
  # .animal_draught_item_code() when 4000L is absent vs present.
  testthat::expect_identical(
    whep:::.animal_draught_item_code(tibble::tibble(item_cbs_code = 2511L)),
    integer()
  )
  testthat::expect_identical(
    whep:::.animal_draught_item_code(
      tibble::tibble(item_cbs_code = c(4000L, 4000L))
    ),
    4000L
  )

  # .ensure_process_column() preserves existing proc_cbs_code.
  with_proc <- tibble::tibble(item_cbs_code = 10L, proc_cbs_code = 99L)
  testthat::expect_identical(
    whep:::.ensure_process_column(with_proc, "item_cbs_code")$proc_cbs_code,
    99L
  )

  # .build_use_crop_draught() returns empty rows when draught/area don't overlap.
  pp_no_area <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000L, "ESP-1800-2025", 1L,              1096L,          NA_integer_,     "LU",  10
  )
  testthat::expect_identical(
    nrow(whep:::.build_use_crop_draught(
      tibble::tibble(item_prod_code = 15L),
      pp_no_area,
      tibble::tibble(live_anim_code = 1096L),
      4000L
    )),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.build_use_crop_draught(
      tibble::tibble(item_prod_code = 15L),
      pp_no_area,
      tibble::tibble(live_anim_code = integer()),
      4000L
    )),
    0L
  )
  # Draught supply with double year vs integer crop_area year aligns cleanly.
  pp_mixed_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000,  "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",  100
  )
  dr_int_yr <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    proc_cbs_code = 1096L,
    item_cbs_code = 4000L,
    value = 12
  )
  dr_used <- whep:::.build_use_crop_draught(
    tibble::tibble(item_prod_code = 15L),
    pp_mixed_yr,
    tibble::tibble(live_anim_code = 1096L),
    4000L,
    animal_draught_supply = dr_int_yr
  )
  testthat::expect_equal(dr_used$value, 12)

  # .build_animal_draught_supply() zero work_hours_day & duplicate draft_items.
  testthat::expect_identical(
    nrow(whep:::.build_animal_draught_supply(
      pp_no_area,
      tibble::tibble(live_anim_code = 1096L, work_hours_day = 0),
      4000L
    )),
    0L
  )
  dup_dr <- whep:::.build_animal_draught_supply(
    pp_no_area,
    tibble::tibble(live_anim_code = c(1096L, 1096L), work_hours_day = c(4, 4)),
    4000L
  )
  testthat::expect_equal(nrow(dup_dr), 2L)

  # Duplicate husbandry_items hits fallback branches in livestock supply helpers.
  pp_lv <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000L, "ESP-1800-2025", 1L,              866L,           NA_integer_,     "heads",  50,
    2000L, "ESP-1800-2025", 2L,              2848L,          866L,            "tonnes", 20
  )
  dup_h <- tibble::tibble(live_anim_code = c(866L, 866L))
  testthat::expect_equal(
    nrow(whep:::.build_livestock_supply(pp_lv, dup_h)),
    2L
  )
  testthat::expect_equal(
    nrow(whep:::.build_livestock_prods_supply(pp_lv, dup_h)),
    2L
  )

  # .build_slaughtering() with zero positive processing emits supply rows only,
  # and with int/double year coercion matches cleanly.
  cbs_dbl <- tibble::tibble(
    year = 2000,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 866,
    processing = 12
  )
  pp_sl <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value,
    2000L, "ESP-1800-2025", 867L,            2731L,          866L,            "tonnes", 80
  )
  sl_mixed <- whep:::.build_slaughtering(
    tibble::tibble(live_anim_code = 866),
    tibble::tibble(item_cbs_code = 2731L),
    cbs_dbl,
    pp_sl
  )
  testthat::expect_equal(nrow(sl_mixed), 2L)
  testthat::expect_equal(
    dplyr::filter(sl_mixed, .data$type == "use")$value,
    12
  )

  # .double_crop_* and .primary_double_* helpers handle empty/unmatched inputs.
  empty_dp <- tibble::tibble(
    family = character(),
    output_key = character(),
    item_prod_code = integer(),
    item_cbs_code = integer()
  )
  testthat::expect_identical(
    nrow(whep:::.double_crop_process_map(empty_dp)),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.primary_double_area_map(empty_dp)),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.double_crop_area_process_map(
      crop_prod_items = tibble::tibble(item_prod_code = -999L)
    )),
    0L
  )
  testthat::expect_identical(
    nrow(whep:::.primary_double_item_map(multi_types = "Nonexistent")),
    0L
  )

  # .match_item_pairs() handles non-matching and duplicate map rows cleanly.
  map_dup <- tibble::tibble(
    item_prod_code = c(10L, 10L),
    item_cbs_code = c(100L, 100L)
  )
  hit <- whep:::.match_item_pairs(c(10L, 20L), c(100L, 200L), map_dup)
  testthat::expect_identical(hit$idx, 1L)
  testthat::expect_identical(hit$map_row, 1L)
  miss <- whep:::.match_item_pairs(99L, 99L, map_dup)
  testthat::expect_identical(miss$idx, integer())
})

testthat::test_that(".build_slaughtering early returns emit full 7-col schema and carry provenance (Bug 9)", {
  expected_cols <- c(
    "year",
    "polity_code",
    "proc_cbs_code",
    "item_cbs_code",
    "value",
    "type",
    "proc_group"
  )
  cbs_res <- whep::whep_carry_access(tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 1L,
    processing = 10,
    data_access = "restricted"
  ))
  pp_res <- whep::whep_carry_access(tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    item_cbs_code = integer(),
    live_anim_code = integer(),
    unit = character(),
    value = double(),
    data_access = character()
  ))
  attr(pp_res, "whep_access") <- "restricted"
  class(pp_res) <- unique(c("whep_restricted_tbl", class(pp_res)))

  sl_empty_items <- whep:::.build_slaughtering(
    tibble::tibble(live_anim_code = integer()),
    tibble::tibble(item_cbs_code = 50L),
    cbs_res,
    pp_res
  )
  testthat::expect_identical(nrow(sl_empty_items), 0L)
  testthat::expect_named(sl_empty_items, expected_cols)
  testthat::expect_identical(
    whep::whep_data_access(sl_empty_items),
    "restricted"
  )

  sl_missing_cbs <- whep:::.build_slaughtering(
    tibble::tibble(live_anim_code = 1L),
    tibble::tibble(item_cbs_code = 50L),
    NULL,
    pp_res
  )
  testthat::expect_identical(nrow(sl_missing_cbs), 0L)
  testthat::expect_named(sl_missing_cbs, expected_cols)
  testthat::expect_identical(
    whep::whep_data_access(sl_missing_cbs),
    "restricted"
  )
})

testthat::test_that(".build_husbandry and supply-use sub-builders propagate restricted provenance (Bug 10)", {
  pp_res <- whep::whep_carry_access(tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit,    ~value, ~data_access,
    2000L, "ESP-1800-2025", 1L,              866L,           NA_integer_,     "heads",  100,    "restricted",
    2000L, "ESP-1800-2025", 2L,              2848L,          866L,            "tonnes", 20,     "restricted",
    2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "tonnes", 80,     "restricted",
    2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",     40,     "restricted",
    2000L, "ESP-1800-2025", 1096L,           1096L,          NA_integer_,     "LU",     10,     "restricted"
  ))
  fi_pub <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    live_anim_code = 866L,
    item_cbs_code = 50L,
    supply = 20
  )
  husb <- whep:::.build_husbandry(
    tibble::tibble(live_anim_code = 866L),
    fi_pub,
    pp_res
  )
  testthat::expect_identical(whep::whep_data_access(husb), "restricted")

  # Duplicate-key paths in livestock/draught builders preserve provenance.
  dup_h <- tibble::tibble(live_anim_code = c(866L, 866L))
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_livestock_supply(pp_res, dup_h)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_livestock_prods_supply(pp_res, dup_h)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_animal_draught_supply(
      pp_res,
      tibble::tibble(live_anim_code = c(1096L, 1096L)),
      4000L
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_animal_draught_supply(
      pp_res,
      tibble::tibble(live_anim_code = integer()),
      4000L
    )),
    "restricted"
  )

  # Crop production sub-builders and early returns preserve provenance.
  crop_items <- tibble::tibble(item_prod_code = 15L)
  res_res <- whep::whep_carry_access(tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_cbs_code_crop = 2511L,
    item_cbs_code_residue = 3101L,
    value = 30,
    data_access = "restricted"
  ))
  pp_pub <- dplyr::select(
    tibble::as_tibble(as.list(pp_res)),
    -"data_access"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      suppressWarnings(
        whep:::.build_supply_crop_production(crop_items, pp_pub, res_res)
      )
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_supply_crop_product(
      crop_items,
      pp_res
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_crop_area_processes(
      crop_items,
      pp_res
    )),
    "restricted"
  )
  cbs_res <- whep::whep_carry_access(tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    seed = 5,
    data_access = "restricted"
  ))
  ci_pub <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    proc_cbs_code = 2511L,
    item_cbs_code = 2511L,
    supply_value = 80
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_use_crop_production(ci_pub, cbs_res)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.build_use_crop_production(ci_pub[0L, ], cbs_res)
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.build_use_crop_draught(
      crop_items,
      pp_res,
      tibble::tibble(live_anim_code = integer()),
      4000L
    )),
    "restricted"
  )
})

testthat::test_that(".build_use_crop_production clamps non-finite and negative supply weights (Bug 11)", {
  # Bug 11a: Inf supply_value must not turn seed use into 0.
  u_inf1 <- whep:::.build_use_crop_production(
    tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      proc_cbs_code = 2511L,
      item_cbs_code = 2511L,
      supply_value = Inf
    ),
    tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      seed = 50
    )
  )
  testthat::expect_equal(u_inf1$value, 50)

  u_inf2 <- whep:::.build_use_crop_production(
    tibble::tibble(
      year = c(2000L, 2000L),
      polity_code = "ESP-1800-2025",
      proc_cbs_code = c(100L, 200L),
      item_cbs_code = 2570L,
      supply_value = c(Inf, 30)
    ),
    tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2570L,
      seed = 50
    )
  )
  testthat::expect_equal(u_inf2$value, c(0, 50))
  testthat::expect_equal(sum(u_inf2$value), 50)

  # Bug 11b: mixed-sign supply_value must not emit negative or >100% seed shares.
  u_mix <- whep:::.build_use_crop_production(
    tibble::tibble(
      year = c(2000L, 2000L),
      polity_code = "ESP-1800-2025",
      proc_cbs_code = c(100L, 200L),
      item_cbs_code = 2570L,
      supply_value = c(-10, 30)
    ),
    tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2570L,
      seed = 100
    )
  )
  testthat::expect_true(all(u_mix$value >= 0))
  testthat::expect_equal(u_mix$value, c(0, 100))
  testthat::expect_equal(sum(u_mix$value), 100)
})

testthat::test_that("animal draught supply and crop draught use filter NA LU consistently (Bug 12)", {
  draft_items <- tibble::tibble(live_anim_code = c(1096L, 946L))
  crop_items <- tibble::tibble(item_prod_code = 15L)

  # All-NA draft animal LU produces zero supply rows and zero use rows.
  pp_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000L, "ESP-1800-2025", 1096L,           1096L,          NA_integer_,     "LU",  NA_real_,
    2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",  100
  )
  sup_na <- whep:::.build_animal_draught_supply(pp_na, draft_items, 4000L)
  use_na <- whep:::.build_use_crop_draught(
    crop_items,
    pp_na,
    draft_items,
    4000L
  )
  testthat::expect_identical(nrow(sup_na), 0L)
  testthat::expect_identical(nrow(use_na), 0L)

  # Explicit NA-only animal_draught_supply passed to .build_use_crop_draught()
  # also emits 0 rows rather than a phantom 0 use row.
  use_direct_na <- whep:::.build_use_crop_draught(
    crop_items,
    pp_na,
    draft_items,
    4000L,
    animal_draught_supply = tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      proc_cbs_code = 1096L,
      item_cbs_code = 4000L,
      value = NA_real_
    )
  )
  testthat::expect_identical(nrow(use_direct_na), 0L)

  # Mixed NA + finite draft animals conserve total draught energy exactly.
  pp_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000L, "ESP-1800-2025", 1096L,           1096L,          NA_integer_,     "LU",  NA_real_,
    2000L, "ESP-1800-2025", 946L,            946L,           NA_integer_,     "LU",  10,
    2000L, "ESP-1800-2025", 15L,             2511L,          NA_integer_,     "ha",  100
  )
  sup_mix <- whep:::.build_animal_draught_supply(pp_mix, draft_items, 4000L)
  use_mix <- whep:::.build_use_crop_draught(
    crop_items,
    pp_mix,
    draft_items,
    4000L
  )
  testthat::expect_identical(nrow(sup_mix), 1L)
  testthat::expect_false(anyNA(sup_mix$value))
  testthat::expect_equal(sum(use_mix$value), sum(sup_mix$value))
})
