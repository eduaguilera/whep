# Livestock split shares divide a parent item's stock between sub-items --
# chickens into broilers and layers, cattle into dairy and non-dairy -- keyed
# on `area_code` without the display name `area` (whep#563, whep#680).
#
# `.aggregate_to_polities()` already emits one row per `(year, area_code,
# item_cbs_code)` so `area_code` is unique per territory. Keeping `area` in the
# join/group keys caused two defects: carrying shares forward across a polity
# label change split one country into disconnected series, and joining
# slaughter counts on `area` dropped rows whenever display labels differed.

.two_territory_stocks <- function() {
  tibble::tribble(
    ~year, ~area_code, ~area,         ~item_cbs_code, ~item_cbs,           ~value,
    2015L, 276L,       "Sudan",       1053L,          "Chickens, broilers", 37755000,
    2015L, 276L,       "Sudan",       1052L,          "Chickens, layers",   9439000,
    2015L, 277L,       "South Sudan", 1053L,          "Chickens, broilers", 10320284,
    2015L, 277L,       "South Sudan", 1052L,          "Chickens, layers",   4679716
  )
}

testthat::test_that(".compute_stock_shares keys shares by area_code without area", {
  testthat::local_mocked_bindings(
    .read_livestock_stocks = function(years = NULL) .two_territory_stocks()
  )

  result <- whep:::.compute_stock_shares()

  testthat::expect_false("area" %in% names(result))

  sudan <- result |> dplyr::filter(.data$area_code == 276L)
  south <- result |> dplyr::filter(.data$area_code == 277L)
  testthat::expect_equal(
    sudan$share[sudan$item_cbs_code == 1053L],
    37755000 / (37755000 + 9439000)
  )
  testthat::expect_equal(
    south$share[south$item_cbs_code == 1053L],
    10320284 / (10320284 + 4679716)
  )

  sums <- result |>
    dplyr::summarise(total = sum(.data$share), .by = c("year", "area_code"))
  testthat::expect_equal(sums$total, rep(1, 2))

  key <- paste(
    result$year,
    result$area_code,
    result$Item_Code,
    result$item_cbs_code
  )
  testthat::expect_equal(sum(duplicated(key)), 0L)
})

testthat::test_that(".carry_forward_shares keeps area_codes apart and ignores area", {
  shares <- tibble::tribble(
    ~year, ~area_code, ~area,         ~Item_Code, ~item_cbs_code, ~share,
    2015L, 276L,       "Sudan",       1057L,      1053L,          0.8,
    2015L, 276L,       "Sudan",       1057L,      1052L,          0.2,
    2015L, 277L,       "South Sudan", 1057L,      1053L,          0.688,
    2015L, 277L,       "South Sudan", 1057L,      1052L,          0.312
  )

  result <- testthat::expect_no_warning(
    whep:::.carry_forward_shares(shares, 2015:2016)
  )

  testthat::expect_false("area" %in% names(result))
  testthat::expect_equal(nrow(result), 8L)
  carried <- result |>
    dplyr::filter(.data$year == 2016L) |>
    dplyr::arrange(.data$area_code, .data$item_cbs_code)
  testthat::expect_equal(
    carried$area_code,
    c(276L, 276L, 277L, 277L)
  )
  testthat::expect_equal(carried$share, c(0.2, 0.8, 0.312, 0.688))

  sums <- result |>
    dplyr::summarise(total = sum(.data$share), .by = c("year", "area_code"))
  testthat::expect_equal(sums$total, rep(1, 4))
})

testthat::test_that(".split_slaughter_by_shares joins on area_code even when display labels differ", {
  testthat::local_mocked_bindings(
    .read_livestock_stocks = function(years = NULL) {
      tibble::tribble(
        ~year, ~area_code, ~area,                ~item_cbs_code, ~item_cbs,           ~value,
        2015L, 59L,        "Egypt (1925-1967)",  1053L,          "Chickens, broilers", 80,
        2015L, 59L,        "Egypt (1925-1967)",  1052L,          "Chickens, layers",   20
      )
    }
  )
  slaughter_raw <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_cbs_code, ~value,
    2016L, "Egypt", 59L,        1053L,          1000
  )

  out <- whep:::.split_slaughter_by_shares(slaughter_raw)

  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_equal(sum(out$value), 1000)
  testthat::expect_equal(
    out$value[out$item_cbs_code == 1053L],
    800
  )
  testthat::expect_equal(
    out$value[out$item_cbs_code == 1052L],
    200
  )
})

# .compute_stock_shares reads its own span (issue #665) -----------------------

testthat::test_that(".compute_stock_shares does not scope the stock read", {
  # The shares are carried along the year axis by `.carry_forward_shares()`,
  # because the faostat-emissions-livestock pin lags QCL slaughter by 1-2 years.
  # A read scoped to the caller's window leaves that fill nothing to carry from,
  # and the inner_join in `.split_slaughter_by_shares()` then drops the slaughter
  # row outright -- 2 Singapore rows at 2010 (#665). Assert the read is asked for
  # the whole series, since that is the property the fix turns on.
  asked_for <- "unset"
  testthat::local_mocked_bindings(
    .read_livestock_stocks = function(years = NULL) {
      asked_for <<- years
      .two_territory_stocks()
    }
  )

  whep:::.compute_stock_shares()

  testthat::expect_null(asked_for)
})
