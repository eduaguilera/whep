testthat::test_that("add_area_name correctly sets new column in table", {
  table <- tibble::tibble(area_code = c(1, 2, 4444, 3))

  table |>
    add_area_name() |>
    testthat::expect_equal(
      tibble::tribble(
        ~area_code, ~area_name,
        1, "Armenia",
        2, "Afghanistan",
        4444, NA,
        3, "Albania"
      )
    )

  table |>
    dplyr::rename(dummy_name = area_code) |>
    add_area_name(code_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~area_name,
        1, "Armenia",
        2, "Afghanistan",
        4444, NA,
        3, "Albania"
      )
    )

  table |>
    dplyr::rename(dummy_name = area_code) |>
    add_area_name(code_column = "dummy_name", name_column = "my_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~my_name,
        1, "Armenia",
        2, "Afghanistan",
        4444, NA,
        3, "Albania"
      )
    )
})

testthat::test_that("add_area_code correctly sets new column in table", {
  table <- tibble::tibble(
    area_name = c("Armenia", "Afghanistan", "Dummy Country", "Albania")
  )

  table |>
    add_area_code() |>
    testthat::expect_equal(
      tibble::tribble(
        ~area_name, ~area_code,
        "Armenia", 1,
        "Afghanistan", 2,
        "Dummy Country", NA,
        "Albania", 3
      )
    )

  table |>
    dplyr::rename(dummy_name = area_name) |>
    add_area_code(name_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~area_code,
        "Armenia", 1,
        "Afghanistan", 2,
        "Dummy Country", NA,
        "Albania", 3
      )
    )

  table |>
    dplyr::rename(dummy_name = area_name) |>
    add_area_code(name_column = "dummy_name", code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~dummy_code,
        "Armenia", 1,
        "Afghanistan", 2,
        "Dummy Country", NA,
        "Albania", 3
      )
    )
})

testthat::test_that("add_area_name returns current country name for shared ISO3", {
  # Regression for #237: FABIO/FAOSTAT reuse one ISO3 across a defunct area and
  # its successor (e.g. ETH -> both "Ethiopia PDR" (area 62) and the current
  # "Ethiopia" (area 238); SDN -> "Sudan (former)" and current "Sudan"). The
  # ISO3 join must resolve to the current polity, not the historical one.
  table <- tibble::tibble(area_code = c("ETH", "SDN"))

  table |>
    add_area_name() |>
    dplyr::pull(area_name) |>
    testthat::expect_equal(c("Ethiopia", "Sudan"))
})

testthat::test_that("add_area_code does not fan out on a duplicated area_name", {
  # Regression for #238: add_area_code() joins by name, so the lookup must be
  # deduplicated on the name key (not the code key). Guard as an invariant so a
  # future crosswalk with a repeated area_name cannot silently fan out rows.
  polities <- whep:::.get_polities(
    "area_name",
    "area_code",
    join_column = "area_name"
  )

  testthat::expect_equal(
    nrow(polities),
    dplyr::n_distinct(polities$area_name)
  )

  table <- tibble::tibble(area_name = c("Armenia", "Afghanistan"))
  table |>
    add_area_code() |>
    nrow() |>
    testthat::expect_equal(nrow(table))
})

testthat::test_that("add_item_cbs_name correctly sets new column in table", {
  table <- tibble::tibble(item_cbs_code = c(2559, 2744, 9876))

  table |>
    add_item_cbs_name() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_cbs_code, ~item_cbs_name,
        2559, "Cottonseed",
        2744, "Eggs",
        9876, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_cbs_code) |>
    add_item_cbs_name(code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~item_cbs_name,
        2559, "Cottonseed",
        2744, "Eggs",
        9876, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_cbs_code) |>
    add_item_cbs_name(code_column = "dummy_code", name_column = "my_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~my_name,
        2559, "Cottonseed",
        2744, "Eggs",
        9876, NA
      )
    )
})

testthat::test_that("add_item_cbs_code correctly sets new column in table", {
  table <- tibble::tibble(item_cbs_name = c("Cottonseed", "Eggs", "Dummy item"))

  table |>
    add_item_cbs_code() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_cbs_name, ~item_cbs_code,
        "Cottonseed", 2559,
        "Eggs", 2744,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_cbs_name) |>
    add_item_cbs_code(name_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~item_cbs_code,
        "Cottonseed", 2559,
        "Eggs", 2744,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_cbs_name) |>
    add_item_cbs_code(name_column = "dummy_name", code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~dummy_code,
        "Cottonseed", 2559,
        "Eggs", 2744,
        "Dummy item", NA
      )
    )
})

testthat::test_that("add_item_prod_name correctly sets new column in table", {
  table <- tibble::tibble(item_prod_code = c(27, 358, 12345))

  table |>
    add_item_prod_name() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_prod_code, ~item_prod_name,
        27, "Rice",
        358, "Cabbages",
        12345, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_prod_code) |>
    add_item_prod_name(code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~item_prod_name,
        27, "Rice",
        358, "Cabbages",
        12345, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_prod_code) |>
    add_item_prod_name(code_column = "dummy_code", name_column = "my_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~my_name,
        27, "Rice",
        358, "Cabbages",
        12345, NA
      )
    )
})

testthat::test_that("add_item_prod_code correctly sets new column in table", {
  table <- tibble::tibble(item_prod_name = c("Rice", "Cabbages", "Dummy item"))

  table |>
    add_item_prod_code() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_prod_name, ~item_prod_code,
        "Rice", 27,
        "Cabbages", 358,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_prod_name) |>
    add_item_prod_code(name_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~item_prod_code,
        "Rice", 27,
        "Cabbages", 358,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_prod_name) |>
    add_item_prod_code(
      name_column = "dummy_name",
      code_column = "dummy_code"
    ) |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~dummy_code,
        "Rice", 27,
        "Cabbages", 358,
        "Dummy item", NA
      )
    )
})

testthat::test_that("add_item_prod_name does not fan out on a duplicate item_prod_code", {
  # Regression for #236: a duplicated key in the lookup fanned every input
  # row out via the left_join. items_prod used to carry 1807 twice (fixed in
  # #1484), so the lookup is now unique and must stay one row per input.
  table <- tibble::tibble(item_prod_code = c(1807, 27), value = c(100, 200))

  out <- add_item_prod_name(table)

  testthat::expect_equal(nrow(out), nrow(table))
  testthat::expect_equal(sum(out$value), sum(table$value))
})

testthat::test_that(".get_cbs_items and .get_prod_items never return a duplicate key", {
  # Same class of bug as the add_item_prod_name() test above, checked as a
  # standing invariant on the lookup tables themselves: matching
  # .get_polities()'s existing distinct() pattern, neither lookup may return
  # more than one row per code, regardless of whether the underlying
  # whep::items_cbs/items_prod happen to contain a duplicate key today.
  cbs_items <- whep:::.get_cbs_items("item_cbs_name", "item_cbs_code")
  prod_items <- whep:::.get_prod_items("item_prod_name", "item_prod_code")

  testthat::expect_equal(
    nrow(cbs_items),
    dplyr::n_distinct(cbs_items$item_cbs_code)
  )
  testthat::expect_equal(
    nrow(prod_items),
    dplyr::n_distinct(prod_items$item_prod_code)
  )
})

testthat::test_that("code_names helpers preserve empty, NA, dt immutability, and access", {
  empty_tbl <- tibble::tibble(
    area_code = integer(),
    item_cbs_code = integer(),
    item_prod_code = integer(),
    polity_code = character()
  )
  out_emp <- empty_tbl |>
    whep::add_area_name() |>
    whep::add_item_cbs_name() |>
    whep::add_item_prod_name() |>
    whep::add_polity_name() |>
    whep::add_polity_region(cols = "region")
  testthat::expect_identical(nrow(out_emp), 0L)
  testthat::expect_type(out_emp$item_cbs_code, "double")
  testthat::expect_type(out_emp$item_prod_code, "double")

  na_tbl <- tibble::tibble(
    area_code = c(1L, NA_integer_, 99999L),
    area_name_in = c("Armenia", NA_character_, "Missing"),
    item_cbs_code = c(2559L, NA_integer_, 99999L),
    item_prod_code = c(27L, NA_integer_, 99999L)
  )
  out_na <- na_tbl |>
    whep::add_area_name() |>
    whep::add_area_code(name_column = "area_name_in", code_column = "ac_out") |>
    whep::add_item_cbs_name() |>
    whep::add_item_prod_name()
  testthat::expect_identical(out_na$area_name, c("Armenia", NA, NA))
  testthat::expect_identical(out_na$ac_out, c(1L, NA_integer_, NA_integer_))
  testthat::expect_identical(out_na$item_cbs_name, c("Cottonseed", NA, NA))
  testthat::expect_identical(out_na$item_prod_name, c("Rice", NA, NA))

  # data.table caller immutability
  dt_in <- data.table::data.table(
    area_code = c(2L, 1L),
    item_cbs_code = c(2744L, 2559L),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025")
  )
  snap_dt <- serialize(dt_in, NULL)
  out_dt <- dt_in |>
    whep::add_area_name() |>
    whep::add_item_cbs_name() |>
    whep::add_polity_name() |>
    whep::add_polity_region(cols = "region")
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  testthat::expect_identical(out_dt$area_name, c("Afghanistan", "Armenia"))

  # Restricted provenance preserved across lookup helpers
  r_tbl <- whep::whep_carry_access(
    tibble::tibble(area_code = c(1L, 2L), item_cbs_code = c(2559, 2744)),
    tibble::tibble(data_access = "restricted")
  )
  r_out <- r_tbl |> whep::add_area_name() |> whep::add_item_cbs_name()
  testthat::expect_s3_class(r_out, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_out), "restricted")
})
