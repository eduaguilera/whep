# Offline tests for R/cbs_palm_kernel.R native polity_code execution and
# legacy area_code parity (Polities Policy 11, whep#1674).

.pk_legacy_fixture <- function() {
  old <- tibble::tribble(
    ~year, ~item_cbs_code, ~item_cbs,        ~element,     ~value,
    2012L, 2562L,          "Palm kernels",   "processing", 80,
    2012L, 2562L,          "Palm kernels",   "food",       8,
    2012L, 2562L,          "Palm kernels",   "other_uses", 16,
    2012L, 2576L,          "Palmkernel Oil", "production", 40,
    2013L, 2562L,          "Palm kernels",   "processing", 100,
    2013L, 2562L,          "Palm kernels",   "food",       10,
    2013L, 2562L,          "Palm kernels",   "other_uses", 20,
    2013L, 2576L,          "Palmkernel Oil", "production", 50
  ) |>
    dplyr::mutate(area = "Spain", area_code = 203L, unit = "tonnes")

  new <- tibble::tribble(
    ~year, ~item_cbs_code, ~item_cbs,        ~element,     ~value,
    2014L, 2576L,          "Palmkernel Oil", "production", 75,
    2015L, 2576L,          "Palmkernel Oil", "production", 100
  ) |>
    dplyr::mutate(area = "Spain", area_code = 203L, unit = "tonnes")

  list(fbs_old = old, fbs_new = new)
}

test_that(".fix_palm_kernels runs natively on polity_code with exact legacy parity", {
  legacy <- .pk_legacy_fixture()
  pol <- list(
    fbs_old = legacy$fbs_old |>
      dplyr::mutate(polity_code = "ESP-1800-2025") |>
      dplyr::select(-"area", -"area_code"),
    fbs_new = legacy$fbs_new |>
      dplyr::mutate(polity_code = "ESP-1800-2025") |>
      dplyr::select(-"area", -"area_code")
  )

  res_legacy <- whep:::.fix_palm_kernels(legacy) |>
    dplyr::arrange(.data$year, .data$element)
  res_pol <- whep:::.fix_palm_kernels(pol) |>
    dplyr::arrange(.data$year, .data$element)

  expect_false("area_code" %in% names(res_pol))
  expect_false("area" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_true(all(res_pol$polity_code == "ESP-1800-2025"))
  expect_equal(res_pol$year, res_legacy$year)
  expect_equal(res_pol$element, res_legacy$element)
  expect_equal(res_pol$value, res_legacy$value, tolerance = 1e-12)

  # Conservation: domestic supply equals sum of destinies
  check <- res_pol |>
    dplyr::summarise(
      ds = sum(.data$value[.data$element == "domestic_supply"]),
      uses = sum(.data$value[.data$element != "domestic_supply"]),
      .by = c("year", "polity_code")
    )
  expect_equal(check$ds, check$uses, tolerance = 1e-12)
  expect_equal(
    res_pol$value[res_pol$year == 2015L & res_pol$element == "processing"],
    200
  )
})

test_that(".fix_palm_kernels joins legacy inputs on code even when area labels differ", {
  legacy <- .pk_legacy_fixture()
  legacy$fbs_old$area <- "Spain (historical label)"

  res <- whep:::.fix_palm_kernels(legacy) |>
    dplyr::filter(.data$year == 2015L)

  expect_true(all(c("area", "area_code") %in% names(res)))
  expect_false("polity_code" %in% names(res))
  expect_equal(unique(res$area), "Spain")
  expect_equal(unique(res$area_code), 203L)
  expect_equal(res$value[res$element == "processing"], 200)
})

test_that(".fix_palm_kernels keeps unmapped legacy codes distinct and aborts when unkeyed", {
  legacy <- .pk_legacy_fixture()
  a1 <- list(
    fbs_old = dplyr::mutate(legacy$fbs_old, area = "A", area_code = 991L),
    fbs_new = dplyr::mutate(legacy$fbs_new, area = "A", area_code = 991L)
  )
  a2 <- list(
    fbs_old = dplyr::mutate(
      legacy$fbs_old,
      area = "B",
      area_code = 992L,
      value = .data$value * 2
    ),
    fbs_new = dplyr::mutate(
      legacy$fbs_new,
      area = "B",
      area_code = 992L,
      value = .data$value * 2
    )
  )
  combined <- list(
    fbs_old = dplyr::bind_rows(a1$fbs_old, a2$fbs_old),
    fbs_new = dplyr::bind_rows(a1$fbs_new, a2$fbs_new)
  )

  res <- whep:::.fix_palm_kernels(combined) |>
    dplyr::filter(.data$year == 2015L, .data$element == "processing") |>
    dplyr::arrange(.data$area_code)
  expect_equal(res$area_code, c(991L, 992L))
  expect_equal(res$value, c(200, 400))

  unkeyed <- list(
    fbs_old = dplyr::select(legacy$fbs_old, -"area", -"area_code"),
    fbs_new = dplyr::select(legacy$fbs_new, -"area", -"area_code")
  )
  expect_error(whep:::.fix_palm_kernels(unkeyed))
})
