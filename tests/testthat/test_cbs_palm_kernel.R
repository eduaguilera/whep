# Offline tests for R/cbs_palm_kernel.R native polity_code execution
# (Polities Policy 11, whep#1674).

.pk_polity_fixture <- function(polity = "ESP-1800-2025") {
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
    dplyr::mutate(polity_code = polity, unit = "tonnes")

  new <- tibble::tribble(
    ~year, ~item_cbs_code, ~item_cbs,        ~element,     ~value,
    2014L, 2576L,          "Palmkernel Oil", "production", 75,
    2015L, 2576L,          "Palmkernel Oil", "production", 100
  ) |>
    dplyr::mutate(polity_code = polity, unit = "tonnes")

  list(fbs_old = old, fbs_new = new)
}

test_that(".fix_palm_kernels runs natively on polity_code", {
  pol <- .pk_polity_fixture()
  res_pol <- whep:::.fix_palm_kernels(pol) |>
    dplyr::arrange(.data$year, .data$element)

  expect_false("area_code" %in% names(res_pol))
  expect_false("area" %in% names(res_pol))
  expect_true("polity_code" %in% names(res_pol))
  expect_true(all(res_pol$polity_code == "ESP-1800-2025"))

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

test_that(".fix_palm_kernels keeps distinct polities separate and aborts when unkeyed", {
  p1 <- .pk_polity_fixture("ESP-1800-2025")
  p2 <- .pk_polity_fixture("FRA-1962-2025")
  p2$fbs_old <- dplyr::mutate(p2$fbs_old, value = .data$value * 2)
  p2$fbs_new <- dplyr::mutate(p2$fbs_new, value = .data$value * 2)
  combined <- list(
    fbs_old = dplyr::bind_rows(p1$fbs_old, p2$fbs_old),
    fbs_new = dplyr::bind_rows(p1$fbs_new, p2$fbs_new)
  )

  res <- whep:::.fix_palm_kernels(combined) |>
    dplyr::filter(.data$year == 2015L, .data$element == "processing") |>
    dplyr::arrange(.data$polity_code)
  expect_equal(res$polity_code, c("ESP-1800-2025", "FRA-1962-2025"))
  expect_equal(res$value, c(200, 400))

  unkeyed <- list(
    fbs_old = dplyr::select(p1$fbs_old, -"polity_code"),
    fbs_new = dplyr::select(p1$fbs_new, -"polity_code")
  )
  expect_error(whep:::.fix_palm_kernels(unkeyed))
})
