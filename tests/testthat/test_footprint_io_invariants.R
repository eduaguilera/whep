# Offline mathematical-conservation and edge-case invariant tests for WHEP's
# native `polity_code` IO and footprint engine (`R/io_model.R`,
# `R/build_footprint.R`, `R/footprint.R`, `R/fabio_projection.R`, and
# `R/conservation.R`).

# Synthetic polity-native fixtures ----------------------------------------

# 3-polity, 3-commodity, 2-tier economy (wheat 2511 -> flour 2513 -> meat 2731)
# with seed self-use, multi-stage processing, husbandry feed, and full bilateral
# trade across all three items. Zero `area_code` column anywhere.
.inv_3pol_economy <- function(scale = 1) {
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 200,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "use",    10,
    2015L, "ESP-1800-2025", "processing",      2513L,          2513L,          "supply", 80,
    2015L, "ESP-1800-2025", "processing",      2513L,          2511L,          "use",    50,
    2015L, "ESP-1800-2025", "husbandry",       2731L,          2731L,          "supply", 70,
    2015L, "ESP-1800-2025", "husbandry",       2731L,          2511L,          "use",    25,
    2015L, "ESP-1800-2025", "husbandry",       2731L,          2513L,          "use",    18,
    2015L, "FRA-1919-2025", "crop_production", 2511L,          2511L,          "supply", 150,
    2015L, "FRA-1919-2025", "crop_production", 2511L,          2511L,          "use",    8,
    2015L, "FRA-1919-2025", "processing",      2513L,          2513L,          "supply", 90,
    2015L, "FRA-1919-2025", "processing",      2513L,          2511L,          "use",    60,
    2015L, "FRA-1919-2025", "husbandry",       2731L,          2731L,          "supply", 60,
    2015L, "FRA-1919-2025", "husbandry",       2731L,          2511L,          "use",    22,
    2015L, "FRA-1919-2025", "husbandry",       2731L,          2513L,          "use",    15,
    2015L, "DEU-1990-2025", "crop_production", 2511L,          2511L,          "supply", 120,
    2015L, "DEU-1990-2025", "crop_production", 2511L,          2511L,          "use",    6,
    2015L, "DEU-1990-2025", "processing",      2513L,          2513L,          "supply", 75,
    2015L, "DEU-1990-2025", "processing",      2513L,          2511L,          "use",    45,
    2015L, "DEU-1990-2025", "husbandry",       2731L,          2731L,          "supply", 80,
    2015L, "DEU-1990-2025", "husbandry",       2731L,          2511L,          "use",    20,
    2015L, "DEU-1990-2025", "husbandry",       2731L,          2513L,          "use",    12
  )

  btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2511L,          20,
    2015L, "ESP-1800-2025", "DEU-1990-2025",      2511L,          10,
    2015L, "FRA-1919-2025", "DEU-1990-2025",      2511L,          15,
    2015L, "DEU-1990-2025", "ESP-1800-2025",      2511L,          5,
    2015L, "FRA-1919-2025", "ESP-1800-2025",      2513L,          12,
    2015L, "FRA-1919-2025", "DEU-1990-2025",      2513L,          8,
    2015L, "DEU-1990-2025", "ESP-1800-2025",      2513L,          6,
    2015L, "DEU-1990-2025", "ESP-1800-2025",      2731L,          10,
    2015L, "DEU-1990-2025", "FRA-1919-2025",      2731L,          15,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2731L,          5
  )

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~seed, ~processing, ~feed, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          200,         5,       30,      10,    50,          25,    70,    20,          0,                 0,
    2015L, "ESP-1800-2025", 2513L,          80,          18,      0,       0,     0,           18,    65,    15,          0,                 0,
    2015L, "ESP-1800-2025", 2731L,          70,          10,      5,       0,     0,           0,     60,    15,          0,                 0,
    2015L, "FRA-1919-2025", 2511L,          150,         20,      15,      8,     60,          22,    50,    15,          0,                 0,
    2015L, "FRA-1919-2025", 2513L,          90,          0,       20,      0,     0,           15,    45,    10,          0,                 0,
    2015L, "FRA-1919-2025", 2731L,          60,          20,      0,       0,     0,           0,     65,    15,          0,                 0,
    2015L, "DEU-1990-2025", 2511L,          120,         25,      5,       6,     45,          20,    55,    14,          0,                 0,
    2015L, "DEU-1990-2025", 2513L,          75,          8,       6,       0,     0,           12,    50,    15,          0,                 0,
    2015L, "DEU-1990-2025", 2731L,          80,          0,       25,      0,     0,           0,     45,    10,          0,                 0
  )

  extension <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2015L, "ESP-1800-2025", 2511L,          400,
    2015L, "FRA-1919-2025", 2511L,          240,
    2015L, "DEU-1990-2025", 2511L,          180,
    2015L, "ESP-1800-2025", 2731L,          70,
    2015L, "FRA-1919-2025", 2731L,          90,
    2015L, "DEU-1990-2025", 2731L,          120
  )

  if (!identical(scale, 1)) {
    num_cbs <- c(
      "production",
      "import",
      "export",
      "seed",
      "processing",
      "feed",
      "food",
      "other_uses",
      "stock_withdrawal",
      "stock_addition"
    )
    su <- dplyr::mutate(su, value = .data$value * scale)
    btd <- dplyr::mutate(btd, value = .data$value * scale)
    cbs <- dplyr::mutate(
      cbs,
      dplyr::across(dplyr::all_of(num_cbs), \(x) x * scale)
    )
  }

  list(su = su, btd = btd, cbs = cbs, extension = extension)
}

# 3-polity, 2-commodity autarkic (zero-trade) economy with domestic processing.
.inv_autarky_economy <- function() {
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "use",    5,
    2015L, "ESP-1800-2025", "processing",      2513L,          2513L,          "supply", 60,
    2015L, "ESP-1800-2025", "processing",      2513L,          2511L,          "use",    40,
    2015L, "FRA-1919-2025", "crop_production", 2511L,          2511L,          "supply", 120,
    2015L, "FRA-1919-2025", "crop_production", 2511L,          2511L,          "use",    10,
    2015L, "FRA-1919-2025", "processing",      2513L,          2513L,          "supply", 80,
    2015L, "FRA-1919-2025", "processing",      2513L,          2511L,          "use",    50,
    2015L, "DEU-1990-2025", "crop_production", 2511L,          2511L,          "supply", 80,
    2015L, "DEU-1990-2025", "crop_production", 2511L,          2511L,          "use",    4,
    2015L, "DEU-1990-2025", "processing",      2513L,          2513L,          "supply", 50,
    2015L, "DEU-1990-2025", "processing",      2513L,          2511L,          "use",    30
  )

  pols <- c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025")
  zero_mat <- matrix(0, nrow = 3L, ncol = 3L, dimnames = list(pols, pols))
  btd_mat <- tibble::tibble(
    year = c(2015L, 2015L),
    item_cbs_code = c(2511L, 2513L),
    bilateral_trade = list(zero_mat, zero_mat)
  )
  btd_long <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2511L,          0,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2513L,          0
  )

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~seed, ~processing, ~feed, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          100,         0,       0,       5,     40,          0,     40,    15,          0,                 0,
    2015L, "ESP-1800-2025", 2513L,          60,          0,       0,       0,     0,           0,     50,    10,          0,                 0,
    2015L, "FRA-1919-2025", 2511L,          120,         0,       0,       10,    50,          0,     45,    15,          0,                 0,
    2015L, "FRA-1919-2025", 2513L,          80,          0,       0,       0,     0,           0,     60,    20,          0,                 0,
    2015L, "DEU-1990-2025", 2511L,          80,          0,       0,       4,     30,          0,     36,    10,          0,                 0,
    2015L, "DEU-1990-2025", 2513L,          50,          0,       0,       0,     0,           0,     35,    15,          0,                 0
  )

  extension <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2015L, "ESP-1800-2025", 2511L,          200,
    2015L, "ESP-1800-2025", 2513L,          30,
    2015L, "FRA-1919-2025", 2511L,          150,
    2015L, "DEU-1990-2025", 2511L,          320,
    2015L, "DEU-1990-2025", 2513L,          50
  )

  list(
    su = su,
    btd_mat = btd_mat,
    btd_long = btd_long,
    cbs = cbs,
    extension = extension
  )
}

# 2-polity 100% bilateral crop transfer: ESP exports 100% of crop 2511 to FRA,
# while FRA also grows a purely domestic crop 2514.
.inv_transfer_economy <- function(yr = 2015L) {
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    yr,    "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    yr,    "FRA-1919-2025", "crop_production", 2514L,          2514L,          "supply", 50
  )
  btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    yr,    "ESP-1800-2025", "FRA-1919-2025",      2511L,          100
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~seed, ~processing, ~feed, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    yr,    "ESP-1800-2025", 2511L,          100,         0,       100,     0,     0,           0,     0,     0,           0,                 0,
    yr,    "ESP-1800-2025", 2514L,          0,           0,       0,       0,     0,           0,     0,     0,           0,                 0,
    yr,    "FRA-1919-2025", 2511L,          0,           100,     0,       0,     0,           0,     70,    30,          0,                 0,
    yr,    "FRA-1919-2025", 2514L,          50,          0,       0,       0,     0,           0,     50,    0,           0,                 0
  )
  extension <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    yr,    "ESP-1800-2025", 2511L,          250,
    yr,    "FRA-1919-2025", 2514L,          40
  )
  list(su = su, btd = btd, cbs = cbs, extension = extension)
}

# 3-polity 100% relay transfer through intermediate processing:
# ESP grows 100 of 2511 -> exports 100% to FRA -> FRA processes into
# `proc_out` of 2513 -> exports 100% to DEU -> DEU consumes 75% food, 25% other.
.inv_relay_economy <- function(proc_out = 120) {
  deu_food <- proc_out * 0.75
  deu_other <- proc_out * 0.25
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "FRA-1919-2025", "processing",      2513L,          2513L,          "supply", proc_out,
    2015L, "FRA-1919-2025", "processing",      2513L,          2511L,          "use",    100
  )
  btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2511L,          100,
    2015L, "FRA-1919-2025", "DEU-1990-2025",      2513L,          proc_out
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import,  ~export,  ~seed, ~processing, ~feed, ~food,    ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          100,         0,        100,      0,     0,           0,     0,        0,           0,                 0,
    2015L, "ESP-1800-2025", 2513L,          0,           0,        0,        0,     0,           0,     0,        0,           0,                 0,
    2015L, "FRA-1919-2025", 2511L,          0,           100,      0,        0,     100,         0,     0,        0,           0,                 0,
    2015L, "FRA-1919-2025", 2513L,          proc_out,    0,        proc_out, 0,     0,           0,     0,        0,           0,                 0,
    2015L, "DEU-1990-2025", 2511L,          0,           0,        0,        0,     0,           0,     0,        0,           0,                 0,
    2015L, "DEU-1990-2025", 2513L,          0,           proc_out, 0,        0,     0,           0,     deu_food, deu_other,   0,                 0
  )
  extension <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2015L, "ESP-1800-2025", 2511L,          120
  )
  list(su = su, btd = btd, cbs = cbs, extension = extension)
}

# 5-polity, 2-commodity economy covering two FABIO fold buckets:
#   - Sudan former (206L): SDN-2011-2025 + SSD-2011-2025 (with intra-bucket trade)
#   - Rest of World (999L): SYR-1967-2025 + MKD-1991-2025 (with intra-bucket trade)
#   - Spain (203L): ESP-1800-2025 (unfolded own polity)
.inv_fabio_economy <- function() {
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "SDN-2011-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "SDN-2011-2025", "processing",      2513L,          2513L,          "supply", 50,
    2015L, "SDN-2011-2025", "processing",      2513L,          2511L,          "use",    30,
    2015L, "SSD-2011-2025", "crop_production", 2511L,          2511L,          "supply", 60,
    2015L, "SSD-2011-2025", "processing",      2513L,          2513L,          "supply", 40,
    2015L, "SSD-2011-2025", "processing",      2513L,          2511L,          "use",    20,
    2015L, "SYR-1967-2025", "crop_production", 2511L,          2511L,          "supply", 80,
    2015L, "SYR-1967-2025", "processing",      2513L,          2513L,          "supply", 40,
    2015L, "SYR-1967-2025", "processing",      2513L,          2511L,          "use",    20,
    2015L, "MKD-1991-2025", "crop_production", 2511L,          2511L,          "supply", 40,
    2015L, "MKD-1991-2025", "processing",      2513L,          2513L,          "supply", 30,
    2015L, "MKD-1991-2025", "processing",      2513L,          2511L,          "use",    15,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 120,
    2015L, "ESP-1800-2025", "processing",      2513L,          2513L,          "supply", 80,
    2015L, "ESP-1800-2025", "processing",      2513L,          2511L,          "use",    50
  )

  btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "SDN-2011-2025", "SSD-2011-2025",      2511L,          15,
    2015L, "SDN-2011-2025", "ESP-1800-2025",      2511L,          20,
    2015L, "SYR-1967-2025", "MKD-1991-2025",      2511L,          10,
    2015L, "SYR-1967-2025", "ESP-1800-2025",      2513L,          12,
    2015L, "ESP-1800-2025", "SSD-2011-2025",      2513L,          10,
    2015L, "ESP-1800-2025", "MKD-1991-2025",      2513L,          8
  )

  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~seed, ~processing, ~feed, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "SDN-2011-2025", 2511L,          100,         0,       35,      0,     30,          0,     30,    5,           0,                 0,
    2015L, "SDN-2011-2025", 2513L,          50,          0,       0,       0,     0,           0,     40,    10,          0,                 0,
    2015L, "SSD-2011-2025", 2511L,          60,          15,      0,       0,     20,          0,     45,    10,          0,                 0,
    2015L, "SSD-2011-2025", 2513L,          40,          10,      0,       0,     0,           0,     40,    10,          0,                 0,
    2015L, "SYR-1967-2025", 2511L,          80,          0,       10,      0,     20,          0,     40,    10,          0,                 0,
    2015L, "SYR-1967-2025", 2513L,          40,          0,       12,      0,     0,           0,     20,    8,           0,                 0,
    2015L, "MKD-1991-2025", 2511L,          40,          10,      0,       0,     15,          0,     25,    10,          0,                 0,
    2015L, "MKD-1991-2025", 2513L,          30,          8,       0,       0,     0,           0,     30,    8,           0,                 0,
    2015L, "ESP-1800-2025", 2511L,          120,         20,      0,       0,     50,          0,     70,    20,          0,                 0,
    2015L, "ESP-1800-2025", 2513L,          80,          12,      18,      0,     0,           0,     60,    14,          0,                 0
  )

  extension <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2015L, "SDN-2011-2025", 2511L,          300,
    2015L, "SSD-2011-2025", 2511L,          180,
    2015L, "SYR-1967-2025", 2511L,          160,
    2015L, "MKD-1991-2025", 2511L,          80,
    2015L, "ESP-1800-2025", 2511L,          240
  )

  list(su = su, btd = btd, cbs = cbs, extension = extension)
}

.inv_sort_fp <- function(df) {
  keys <- intersect(
    c(
      "year",
      "origin_polity_code",
      "origin_polity_area_code",
      "origin_item",
      "target_polity_code",
      "target_polity_area_code",
      "target_item",
      "target_fd"
    ),
    names(df)
  )
  dplyr::arrange(df, dplyr::across(dplyr::all_of(keys)))
}

.inv_polity_totals <- function(fp, polities) {
  prod_fp <- fp |>
    dplyr::summarise(
      production_footprint = sum(.data$value),
      .by = "origin_polity_code"
    ) |>
    dplyr::rename(polity_code = "origin_polity_code")

  cons_fp <- fp |>
    dplyr::summarise(
      consumption_footprint = sum(.data$value),
      .by = "target_polity_code"
    ) |>
    dplyr::rename(polity_code = "target_polity_code")

  emb_exp <- fp |>
    dplyr::filter(.data$origin_polity_code != .data$target_polity_code) |>
    dplyr::summarise(
      embodied_exports = sum(.data$value),
      .by = "origin_polity_code"
    ) |>
    dplyr::rename(polity_code = "origin_polity_code")

  emb_imp <- fp |>
    dplyr::filter(.data$origin_polity_code != .data$target_polity_code) |>
    dplyr::summarise(
      embodied_imports = sum(.data$value),
      .by = "target_polity_code"
    ) |>
    dplyr::rename(polity_code = "target_polity_code")

  tibble::tibble(polity_code = sort(unique(polities))) |>
    dplyr::left_join(prod_fp, by = "polity_code") |>
    dplyr::left_join(cons_fp, by = "polity_code") |>
    dplyr::left_join(emb_exp, by = "polity_code") |>
    dplyr::left_join(emb_imp, by = "polity_code") |>
    dplyr::mutate(
      dplyr::across(
        c(
          "production_footprint",
          "consumption_footprint",
          "embodied_exports",
          "embodied_imports"
        ),
        \(x) dplyr::coalesce(x, 0)
      )
    )
}

# 1. Exact global conservation & structural IO invariants -----------------

testthat::test_that("3-polity multi-tier economy satisfies exact global and bilateral conservation", {
  testthat::skip_if_not_installed("pointblank")
  fx <- .inv_3pol_economy()

  bal <- whep::check_supply_use_balance(fx$cbs, tol = 1e-12)
  testthat::expect_true(all(bal$balanced))
  testthat::expect_true(all(bal$accounting_balanced))
  testthat::expect_equal(max(bal$abs_diff), 0)

  io <- suppressMessages(whep::build_io_model(fx$su, fx$btd, fx$cbs))
  z_mat <- io$Z[[1L]]
  y_mat <- io$Y[[1L]]
  x_vec <- io$X[[1L]]
  labels <- io$labels[[1L]]
  fd_labels <- io$fd_labels[[1L]]

  # Exact Leontief material balance: rowSums(Z) + rowSums(Y) == X and L*Y*1 == X
  testthat::expect_equal(
    as.numeric(Matrix::rowSums(z_mat) + Matrix::rowSums(y_mat)),
    x_vec,
    tolerance = 1e-12
  )
  l_inv <- suppressMessages(whep::compute_leontief_inverse(z_mat, x_vec))
  testthat::expect_equal(
    as.numeric(l_inv %*% Matrix::rowSums(y_mat)),
    x_vec,
    tolerance = 1e-10
  )

  # Native polity-code footprint (no legacy area_code columns)
  fp <- suppressMessages(whep::build_footprint(fx$extension, io = io))
  testthat::expect_false("origin_area" %in% names(fp))
  testthat::expect_false("target_area" %in% names(fp))
  pointblank::expect_col_exists(
    fp,
    c(
      "year",
      "origin_polity_code",
      "origin_item",
      "target_polity_code",
      "target_item",
      "target_fd",
      "value"
    )
  )
  testthat::expect_true(all(fp$value > 0))

  # Production vs consumption accounting identity per polity & globally
  pols <- c("ESP-1800-2025", "FRA-1919-2025", "DEU-1990-2025")
  tots <- .inv_polity_totals(fp, pols)
  direct_by_pol <- fx$extension |>
    dplyr::summarise(
      direct = sum(.data$impact_u),
      .by = "polity_code"
    ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_equal(
    tots$production_footprint,
    direct_by_pol$direct,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    sum(tots$production_footprint),
    sum(tots$consumption_footprint),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    sum(tots$consumption_footprint),
    sum(fx$extension$impact_u),
    tolerance = 1e-8
  )

  # Bilateral net embodied trade balance closes per polity and sums to zero
  net_trade <- tots$consumption_footprint - tots$production_footprint
  testthat::expect_equal(
    net_trade,
    tots$embodied_imports - tots$embodied_exports,
    tolerance = 1e-10
  )
  testthat::expect_equal(sum(net_trade), 0, tolerance = 1e-8)
  testthat::expect_equal(
    sum(tots$embodied_imports),
    sum(tots$embodied_exports),
    tolerance = 1e-10
  )

  # Conservation report and invariant gate pass with tight tolerance.
  # The sparse LU solver regularises (I - A) by eps = 1e-10 on the diagonal,
  # leaving O(1e-10) relative / O(1e-7) absolute discrepancy on flows of ~400;
  # the unregularised dense L path closes to machine precision (< 1e-11).
  aligned <- whep::align_extension(fx$extension, labels, 2015L)
  rep <- whep::check_footprint_conservation(
    fp,
    extensions = aligned,
    labels = labels,
    x_vec = x_vec,
    tol = 1e-8
  )
  testthat::expect_true(all(rep$status == "ok"))
  testthat::expect_lt(max(abs(rep$rel_discrepancy), na.rm = TRUE), 1e-9)
  testthat::expect_lt(max(abs(rep$discrepancy)), 1e-6)

  inv <- suppressMessages(whep::assert_footprint_invariants(
    fp,
    extensions = aligned,
    labels = labels,
    x_vec = x_vec,
    max_rel_loss = 1e-8
  ))
  testthat::expect_identical(inv$n_flagged, 0L)
  testthat::expect_identical(inv$n_over_traced, 0L)
  testthat::expect_equal(
    inv$total_embodied,
    inv$total_direct,
    tolerance = 1e-8
  )

  # Sparse LU path agrees element-wise with dense Leontief inverse, and the
  # dense path conserves every origin sector to machine precision.
  fp_dense <- suppressMessages(whep::compute_footprint(
    l_inv = l_inv,
    x_vec = x_vec,
    y_mat = y_mat,
    extensions = aligned,
    labels = labels,
    fd_labels = fd_labels
  ))
  rep_dense <- whep::check_footprint_conservation(
    fp_dense,
    extensions = aligned,
    labels = labels,
    x_vec = x_vec,
    tol = 1e-12
  )
  testthat::expect_true(all(rep_dense$status == "ok"))
  testthat::expect_lt(max(abs(rep_dense$discrepancy)), 1e-11)
  testthat::expect_equal(
    .inv_sort_fp(fp)$value,
    .inv_sort_fp(fp_dense)$value,
    tolerance = 1e-7
  )
})

testthat::test_that("physical unit scaling and row permutation leave footprints invariant", {
  fx1 <- .inv_3pol_economy(scale = 1)
  fx1000 <- .inv_3pol_economy(scale = 1000)

  io1 <- suppressMessages(whep::build_io_model(fx1$su, fx1$btd, fx1$cbs))
  io1000 <- suppressMessages(whep::build_io_model(
    fx1000$su,
    fx1000$btd,
    fx1000$cbs
  ))
  fp1 <- suppressMessages(whep::build_footprint(fx1$extension, io = io1))
  fp1000 <- suppressMessages(whep::build_footprint(
    fx1000$extension,
    io = io1000
  ))

  # Scaling all physical masses by 1000x (e.g. t -> kg) while keeping the
  # environmental pressure fixed leaves every single bilateral flow identical.
  testthat::expect_equal(
    .inv_sort_fp(fp1000)$value,
    .inv_sort_fp(fp1)$value,
    tolerance = 1e-8
  )

  # Reversing row order of every input table leaves every flow identical.
  rev_rows <- function(df) df[rev(seq_len(nrow(df))), , drop = FALSE]
  io_perm <- suppressMessages(whep::build_io_model(
    rev_rows(fx1$su),
    rev_rows(fx1$btd),
    rev_rows(fx1$cbs)
  ))
  fp_perm <- suppressMessages(whep::build_footprint(
    rev_rows(fx1$extension),
    io = io_perm
  ))
  testthat::expect_equal(
    .inv_sort_fp(fp_perm),
    .inv_sort_fp(fp1),
    tolerance = 1e-10
  )
})

# 2. Autarky / zero-trade identity ----------------------------------------

testthat::test_that("autarky gives consumption_footprint == production_footprint per polity", {
  fx <- .inv_autarky_economy()

  bal <- whep::check_supply_use_balance(fx$cbs, tol = 1e-12)
  testthat::expect_true(all(bal$balanced))

  # Build with both explicit zero-trade matrices and zero-value long trade
  io_mat <- suppressMessages(whep::build_io_model(fx$su, fx$btd_mat, fx$cbs))
  io_lng <- suppressMessages(whep::build_io_model(fx$su, fx$btd_long, fx$cbs))

  testthat::expect_equal(
    as.matrix(io_mat$Z[[1L]]),
    as.matrix(io_lng$Z[[1L]]),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    as.matrix(io_mat$Y[[1L]]),
    as.matrix(io_lng$Y[[1L]]),
    tolerance = 1e-12
  )

  # Off-diagonal polity blocks of Z and Y must be identically zero
  labs <- io_mat$labels[[1L]]
  fd_labs <- io_mat$fd_labels[[1L]]
  z_dense <- as.matrix(io_mat$Z[[1L]])
  y_dense <- as.matrix(io_mat$Y[[1L]])
  same_z_pol <- outer(labs$polity_code, labs$polity_code, `==`)
  same_y_pol <- outer(labs$polity_code, fd_labs$polity_code, `==`)
  testthat::expect_equal(sum(abs(z_dense[!same_z_pol])), 0)
  testthat::expect_equal(sum(abs(y_dense[!same_y_pol])), 0)

  fp <- suppressMessages(whep::build_footprint(fx$extension, io = io_mat))
  testthat::expect_true(all(fp$origin_polity_code == fp$target_polity_code))

  pols <- c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025")
  tots <- .inv_polity_totals(fp, pols)
  testthat::expect_equal(
    tots$consumption_footprint,
    tots$production_footprint,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    tots$production_footprint,
    c(370, 230, 150),
    tolerance = 1e-9
  )
  testthat::expect_equal(tots$embodied_exports, c(0, 0, 0))
  testthat::expect_equal(tots$embodied_imports, c(0, 0, 0))

  # Closed-form check inside FRA: 150 direct extension on 2511 (seed 10/120,
  # processing 50/120, final demand 60/120) splits 60/110 to 2511 and
  # 50/110 to processed 2513.
  fra_by_item <- fp |>
    dplyr::filter(.data$target_polity_code == "FRA-1919-2025") |>
    dplyr::summarise(value = sum(.data$value), .by = "target_item") |>
    dplyr::arrange(.data$target_item)
  testthat::expect_equal(
    fra_by_item$value,
    c(150 * 60 / 110, 150 * 50 / 110),
    tolerance = 1e-8
  )

  aligned <- whep::align_extension(fx$extension, labs, 2015L)
  inv <- suppressMessages(whep::assert_footprint_invariants(
    fp,
    extensions = aligned,
    labels = labs,
    x_vec = io_mat$X[[1L]],
    max_rel_loss = 1e-9
  ))
  testthat::expect_identical(inv$n_flagged, 0L)
})

# 3. Pure bilateral transfer shifts & cross-border supply chains ----------

testthat::test_that("100% bilateral crop export shifts footprint cleanly from A to B with zero leakage", {
  fx <- .inv_transfer_economy()
  bal <- whep::check_supply_use_balance(fx$cbs, tol = 1e-12)
  testthat::expect_true(all(bal$balanced))

  io <- suppressMessages(whep::build_io_model(fx$su, fx$btd, fx$cbs))
  fp <- suppressMessages(whep::build_footprint(fx$extension, io = io))

  tots <- .inv_polity_totals(fp, c("ESP-1800-2025", "FRA-1919-2025"))
  # Alphabetical order: ESP-1800-2025, FRA-1919-2025
  testthat::expect_equal(
    tots$production_footprint,
    c(250, 40),
    tolerance = 1e-9
  )
  testthat::expect_equal(
    tots$consumption_footprint,
    c(0, 290),
    tolerance = 1e-9
  )
  testthat::expect_equal(tots$embodied_exports, c(250, 0), tolerance = 1e-9)
  testthat::expect_equal(tots$embodied_imports, c(0, 250), tolerance = 1e-9)
  testthat::expect_equal(
    sum(tots$production_footprint),
    sum(tots$consumption_footprint),
    tolerance = 1e-9
  )

  # Exact demand-category breakdown of imported 2511 in FRA (70 food, 30 other)
  fra_imp <- fp |>
    dplyr::filter(
      .data$origin_polity_code == "ESP-1800-2025",
      .data$target_polity_code == "FRA-1919-2025"
    ) |>
    dplyr::arrange(.data$target_fd)
  testthat::expect_identical(fra_imp$target_fd, c("food", "other_uses"))
  testthat::expect_equal(fra_imp$value, c(175, 75), tolerance = 1e-9)

  # Exact parity with physical trade-balance tracer (no processing tier here)
  bal_fp <- whep::compute_footprint_balance(
    production = dplyr::select(
      fx$cbs,
      "polity_code",
      "item_cbs_code",
      value = "production"
    ),
    trade = dplyr::select(
      fx$btd,
      "polity_code",
      "partner_polity_code",
      "item_cbs_code",
      "value"
    ),
    extension = dplyr::select(
      fx$extension,
      "polity_code",
      "item_cbs_code",
      value = "impact_u"
    )
  )
  mrio_cons <- fp |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("target_polity_code", "target_item")
    ) |>
    dplyr::rename(
      polity_code = "target_polity_code",
      item_cbs_code = "target_item"
    )
  cmp <- whep::compare_footprint_methods(mrio_cons, bal_fp)
  testthat::expect_lt(max(cmp$rel_diff, na.rm = TRUE), 1e-9)
  testthat::expect_lt(max(cmp$abs_diff), 1e-6)

  # Dense Leontief solve (eps = 0) matches trade-balance tracer to machine precision
  aligned <- whep::align_extension(fx$extension, io$labels[[1L]], 2015L)
  l_inv <- suppressMessages(whep::compute_leontief_inverse(
    io$Z[[1L]],
    io$X[[1L]]
  ))
  fp_dense <- suppressMessages(whep::compute_footprint(
    l_inv = l_inv,
    x_vec = io$X[[1L]],
    y_mat = io$Y[[1L]],
    extensions = aligned,
    labels = io$labels[[1L]],
    fd_labels = io$fd_labels[[1L]]
  ))
  mrio_dense_cons <- fp_dense |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("target_polity_code", "target_item")
    ) |>
    dplyr::rename(
      polity_code = "target_polity_code",
      item_cbs_code = "target_item"
    )
  cmp_dense <- whep::compare_footprint_methods(mrio_dense_cons, bal_fp)
  testthat::expect_lt(max(cmp_dense$abs_diff), 1e-11)

  inv <- suppressMessages(whep::assert_footprint_invariants(
    fp,
    extensions = aligned,
    labels = io$labels[[1L]],
    x_vec = io$X[[1L]],
    max_rel_loss = 1e-9
  ))
  testthat::expect_identical(inv$n_flagged, 0L)
})

testthat::test_that("3-polity relay A -> B (processing) -> C shifts 100% of footprint to C", {
  # Case A: productive processing yield (100 grain -> 120 product, colSum(A) < 1)
  fx_prod <- .inv_relay_economy(proc_out = 120)
  testthat::expect_true(all(
    whep::check_supply_use_balance(fx_prod$cbs, tol = 1e-12)$balanced
  ))

  io_prod <- suppressMessages(whep::build_io_model(
    fx_prod$su,
    fx_prod$btd,
    fx_prod$cbs
  ))
  fp_prod <- testthat::expect_no_warning(suppressMessages(
    whep::build_footprint(fx_prod$extension, io = io_prod)
  ))

  pols <- c("DEU-1990-2025", "ESP-1800-2025", "FRA-1919-2025")
  tots_prod <- .inv_polity_totals(fp_prod, pols)
  # Order: DEU, ESP, FRA
  testthat::expect_equal(
    tots_prod$production_footprint,
    c(0, 120, 0),
    tolerance = 1e-9
  )
  testthat::expect_equal(
    tots_prod$consumption_footprint,
    c(120, 0, 0),
    tolerance = 1e-9
  )
  testthat::expect_true(all(fp_prod$origin_polity_code == "ESP-1800-2025"))
  testthat::expect_true(all(fp_prod$origin_item == 2511L))
  testthat::expect_true(all(fp_prod$target_polity_code == "DEU-1990-2025"))
  testthat::expect_true(all(fp_prod$target_item == 2513L))
  testthat::expect_equal(
    dplyr::arrange(fp_prod, .data$target_fd)$value,
    c(90, 30),
    tolerance = 1e-9
  )

  # Case B: physical mass-loss processing (100 grain -> 50 oil, colSum(A) = 2 >= 1)
  fx_loss <- .inv_relay_economy(proc_out = 50)
  io_loss <- suppressMessages(whep::build_io_model(
    fx_loss$su,
    fx_loss$btd,
    fx_loss$cbs
  ))
  testthat::expect_warning(
    fp_loss <- suppressMessages(
      whep::build_footprint(fx_loss$extension, io = io_loss)
    ),
    "may diverge"
  )
  tots_loss <- .inv_polity_totals(fp_loss, pols)
  testthat::expect_equal(
    tots_loss$consumption_footprint,
    c(120, 0, 0),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    dplyr::arrange(fp_loss, .data$target_fd)$value,
    c(90, 30),
    tolerance = 1e-8
  )
  aligned_loss <- whep::align_extension(
    fx_loss$extension,
    io_loss$labels[[1L]],
    2015L
  )
  inv_loss <- suppressMessages(whep::assert_footprint_invariants(
    fp_loss,
    extensions = aligned_loss,
    labels = io_loss$labels[[1L]],
    x_vec = io_loss$X[[1L]],
    max_rel_loss = 1e-8
  ))
  testthat::expect_identical(inv_loss$n_flagged, 0L)
})

testthat::test_that("cross-border co-product value allocation and endogenized losses conserve totals", {
  # ESP grows 100 of 2511 (ext 100), eats 60 directly, processes 40 into
  # 60 cake (2513, exported 100% to FRA, price 1) and 20 oil (2580, eaten in
  # ESP, price 2).
  su_co <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "ESP-1800-2025", "processing",      2511L,          2511L,          "use",    40,
    2015L, "ESP-1800-2025", "processing",      2511L,          2513L,          "supply", 60,
    2015L, "ESP-1800-2025", "processing",      2511L,          2580L,          "supply", 20
  )
  btd_co <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2513L,          60
  )
  cbs_co <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~seed, ~processing, ~feed, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          100,         0,       0,       0,     40,          0,     60,    0,           0,                 0,
    2015L, "ESP-1800-2025", 2513L,          60,          0,       60,      0,     0,           0,     0,     0,           0,                 0,
    2015L, "ESP-1800-2025", 2580L,          20,          0,       0,       0,     0,           0,     20,    0,           0,                 0,
    2015L, "FRA-1919-2025", 2511L,          0,           0,       0,       0,     0,           0,     0,     0,           0,                 0,
    2015L, "FRA-1919-2025", 2513L,          0,           60,      0,       0,     0,           0,     60,    0,           0,                 0,
    2015L, "FRA-1919-2025", 2580L,          0,           0,       0,       0,     0,           0,     0,     0,           0,                 0
  )
  prices_co <- tibble::tribble(
    ~year, ~element, ~item_cbs_code, ~price,
    2015L, "export", 2513L,          1,
    2015L, "export", 2580L,          2
  )
  ext_co <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    impact_u = 100
  )

  io_mass <- suppressMessages(whep::build_io_model(
    su_co,
    btd_co,
    cbs_co,
    method = "mass"
  ))
  io_val <- suppressMessages(whep::build_io_model(
    su_co,
    btd_co,
    cbs_co,
    method = "value",
    prices = prices_co
  ))
  fp_mass <- suppressMessages(whep::build_footprint(ext_co, io = io_mass))
  fp_val <- suppressMessages(whep::build_footprint(ext_co, io = io_val))

  t_mass <- .inv_polity_totals(fp_mass, c("ESP-1800-2025", "FRA-1919-2025"))
  t_val <- .inv_polity_totals(fp_val, c("ESP-1800-2025", "FRA-1919-2025"))

  # Mass shares 75:25 -> ESP = 60 + 10 = 70, FRA = 30.
  # Value shares 60:40 -> ESP = 60 + 16 = 76, FRA = 24. Both sum to 100.
  testthat::expect_equal(
    t_mass$consumption_footprint,
    c(70, 30),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    t_val$consumption_footprint,
    c(76, 24),
    tolerance = 1e-8
  )
  testthat::expect_equal(sum(fp_mass$value), 100, tolerance = 1e-8)
  testthat::expect_equal(sum(fp_val$value), 100, tolerance = 1e-8)

  # Cross-border losses: ESP produces 100 (ext 100), eats 45 + loses 5,
  # exports 50 to FRA; FRA eats 40 + loses 10.
  su_l <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100
  )
  btd_l <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "ESP-1800-2025", "FRA-1919-2025",      2511L,          50
  )
  cbs_l <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~losses, ~stock_withdrawal, ~stock_addition,
    2015L, "ESP-1800-2025", 2511L,          100,         0,       50,      45,    0,           5,       0,                 0,
    2015L, "FRA-1919-2025", 2511L,          0,           50,      0,       40,    0,           10,      0,                 0
  )

  io_exog <- suppressMessages(whep::build_io_model(
    su_l,
    btd_l,
    cbs_l,
    endogenize_losses = FALSE
  ))
  io_endo <- suppressMessages(whep::build_io_model(
    su_l,
    btd_l,
    cbs_l,
    endogenize_losses = TRUE
  ))
  fp_exog <- suppressMessages(whep::build_footprint(ext_co, io = io_exog))
  fp_endo <- suppressMessages(whep::build_footprint(ext_co, io = io_endo))

  testthat::expect_true("losses" %in% fp_exog$target_fd)
  testthat::expect_false("losses" %in% fp_endo$target_fd)
  testthat::expect_equal(sum(fp_exog$value), 100, tolerance = 1e-8)
  testthat::expect_equal(sum(fp_endo$value), 100, tolerance = 1e-8)

  # Exact closed-form redistribution under endogenize_losses = TRUE:
  # Z[1, 1] = 15 -> L = 1 / 0.85 -> ESP = 45/0.85, FRA = 40/0.85.
  t_endo <- .inv_polity_totals(fp_endo, c("ESP-1800-2025", "FRA-1919-2025"))
  testthat::expect_equal(
    t_endo$consumption_footprint,
    c(45 / 0.85, 40 / 0.85),
    tolerance = 1e-8
  )
  aligned_endo <- whep::align_extension(ext_co, io_endo$labels[[1L]], 2015L)
  inv_endo <- suppressMessages(whep::assert_footprint_invariants(
    fp_endo,
    extensions = aligned_endo,
    labels = io_endo$labels[[1L]],
    x_vec = io_endo$X[[1L]],
    max_rel_loss = 1e-8
  ))
  testthat::expect_identical(inv_endo$n_flagged, 0L)
})

testthat::test_that("multi-year runs isolate years with zero cross-year leakage", {
  # Year 2014: autarky (0 trade); Year 2015: 100% bilateral transfer ESP -> FRA
  fx_15 <- .inv_transfer_economy(yr = 2015L)
  su_14 <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2014L, "ESP-1800-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2014L, "FRA-1919-2025", "crop_production", 2514L,          2514L,          "supply", 50
  )
  btd_14 <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2014L, "ESP-1800-2025", "FRA-1919-2025",      2511L,          0
  )
  cbs_14 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~seed, ~processing, ~feed, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2014L, "ESP-1800-2025", 2511L,          100,         0,       0,       0,     0,           0,     100,   0,           0,                 0,
    2014L, "ESP-1800-2025", 2514L,          0,           0,       0,       0,     0,           0,     0,     0,           0,                 0,
    2014L, "FRA-1919-2025", 2511L,          0,           0,       0,       0,     0,           0,     0,     0,           0,                 0,
    2014L, "FRA-1919-2025", 2514L,          50,          0,       0,       0,     0,           0,     50,    0,           0,                 0
  )
  ext_14 <- dplyr::mutate(fx_15$extension, year = 2014L)

  io_both <- suppressMessages(whep::build_io_model(
    dplyr::bind_rows(su_14, fx_15$su),
    dplyr::bind_rows(btd_14, fx_15$btd),
    dplyr::bind_rows(cbs_14, fx_15$cbs)
  ))
  fp_both <- suppressMessages(whep::build_footprint(
    dplyr::bind_rows(ext_14, fx_15$extension),
    io = io_both
  ))

  io_solo_14 <- suppressMessages(whep::build_io_model(su_14, btd_14, cbs_14))
  fp_solo_14 <- suppressMessages(whep::build_footprint(ext_14, io = io_solo_14))
  io_solo_15 <- suppressMessages(whep::build_io_model(
    fx_15$su,
    fx_15$btd,
    fx_15$cbs
  ))
  fp_solo_15 <- suppressMessages(whep::build_footprint(
    fx_15$extension,
    io = io_solo_15
  ))

  testthat::expect_equal(
    .inv_sort_fp(dplyr::filter(fp_both, .data$year == 2014L)),
    .inv_sort_fp(fp_solo_14),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    .inv_sort_fp(dplyr::filter(fp_both, .data$year == 2015L)),
    .inv_sort_fp(fp_solo_15),
    tolerance = 1e-12
  )
})

# 4. Boundary-only FABIO projection (R/fabio_projection.R) ----------------

testthat::test_that("boundary-only FABIO projection conserves totals across Sudan and RoW buckets", {
  fx <- .inv_fabio_economy()
  testthat::expect_true(all(
    whep::check_supply_use_balance(fx$cbs, tol = 1e-12)$balanced
  ))

  io <- suppressMessages(whep::build_io_model(fx$su, fx$btd, fx$cbs))
  fp_nat <- suppressMessages(whep::build_footprint(
    fx$extension,
    io = io,
    project_fabio = FALSE
  ))
  fp_fab <- suppressMessages(whep::build_footprint(
    fx$extension,
    io = io,
    project_fabio = TRUE
  ))

  # Boundary-only invariant: native model keeps all 5 polities separate
  # including intra-bucket flows (SDN -> SSD and SYR -> MKD).
  all_5 <- c(
    "ESP-1800-2025",
    "MKD-1991-2025",
    "SDN-2011-2025",
    "SSD-2011-2025",
    "SYR-1967-2025"
  )
  testthat::expect_setequal(unique(io$labels[[1L]]$polity_code), all_5)
  testthat::expect_false("polity_area_code" %in% names(fp_nat))
  testthat::expect_true(any(
    fp_nat$origin_polity_code == "SDN-2011-2025" &
      fp_nat$target_polity_code == "SSD-2011-2025"
  ))
  testthat::expect_true(any(
    fp_nat$origin_polity_code == "SYR-1967-2025" &
      fp_nat$target_polity_code == "MKD-1991-2025"
  ))

  # Projected footprint collapses 5 polities -> 3 FABIO buckets (203, 206, 999)
  testthat::expect_false("origin_polity_code" %in% names(fp_fab))
  testthat::expect_false("target_polity_code" %in% names(fp_fab))
  testthat::expect_setequal(
    unique(fp_fab$origin_polity_area_code),
    c(203L, 206L, 999L)
  )
  testthat::expect_setequal(
    unique(fp_fab$target_polity_area_code),
    c(203L, 206L, 999L)
  )

  # Exact global conservation across projection
  total_ext <- sum(fx$extension$impact_u)
  testthat::expect_equal(sum(fp_nat$value), total_ext, tolerance = 1e-8)
  testthat::expect_equal(sum(fp_fab$value), total_ext, tolerance = 1e-8)
  testthat::expect_equal(
    sum(fp_fab$value),
    sum(fp_nat$value),
    tolerance = 1e-10
  )

  # Per-FABIO-origin conservation: 203 gets 240, 206 gets 300 + 180 (480),
  # and 999 gets 160 + 80 (240).
  orig_fab <- fp_fab |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = "origin_polity_area_code"
    ) |>
    dplyr::arrange(.data$origin_polity_area_code)
  testthat::expect_identical(
    orig_fab$origin_polity_area_code,
    c(203L, 206L, 999L)
  )
  testthat::expect_equal(orig_fab$value, c(240, 480, 240), tolerance = 1e-8)

  # Direct .project_to_fabio_regions() on consumer marginals matches
  # build_footprint(..., project_fabio = TRUE) target totals identically.
  cons_nat <- fp_nat |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("year", "target_polity_code")
    )
  cons_proj <- whep:::.project_to_fabio_regions(
    cons_nat,
    value_cols = "value",
    polity_col = "target_polity_code"
  ) |>
    dplyr::arrange(.data$polity_area_code)

  cons_from_fab <- fp_fab |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = "target_polity_area_code"
    ) |>
    dplyr::arrange(.data$target_polity_area_code)

  testthat::expect_identical(
    cons_proj$polity_area_code,
    cons_from_fab$target_polity_area_code
  )
  testthat::expect_equal(
    cons_proj$value,
    cons_from_fab$value,
    tolerance = 1e-10
  )

  # Per-target_fd totals are strictly conserved by projection
  fd_nat <- fp_nat |>
    dplyr::summarise(value = sum(.data$value), .by = "target_fd") |>
    dplyr::arrange(.data$target_fd)
  fd_fab <- fp_fab |>
    dplyr::summarise(value = sum(.data$value), .by = "target_fd") |>
    dplyr::arrange(.data$target_fd)
  testthat::expect_equal(fd_fab$value, fd_nat$value, tolerance = 1e-10)

  # Annotation mode (value_cols = NULL) summed manually equals aggregation mode
  ann <- whep:::.project_to_fabio_regions(
    cons_nat,
    value_cols = NULL,
    polity_col = "target_polity_code"
  )
  ann_sum <- ann |>
    dplyr::summarise(value = sum(.data$value), .by = "polity_area_code") |>
    dplyr::arrange(.data$polity_area_code)
  testthat::expect_equal(ann_sum$value, cons_proj$value, tolerance = 1e-12)

  # year_col = NULL and absent default "year" column both conserve totals
  cons_no_yr <- dplyr::select(cons_nat, -"year")
  proj_null_yr <- whep:::.project_to_fabio_regions(
    cons_no_yr,
    value_cols = "value",
    polity_col = "target_polity_code",
    year_col = NULL
  )
  proj_def_yr <- whep:::.project_to_fabio_regions(
    cons_no_yr,
    value_cols = "value",
    polity_col = "target_polity_code"
  )
  testthat::expect_equal(proj_null_yr, proj_def_yr)
  testthat::expect_equal(sum(proj_null_yr$value), total_ext, tolerance = 1e-8)
})

testthat::test_that("computing natively then projecting at Boundary 2 avoids pre-fold aggregation bias", {
  # SDN (intensity 1 ha/t) exports 50 t to ESP; SSD (intensity 3 ha/t) exports
  # 0 t. Native polity IO assigns ESP 50 ha (true SDN intensity), whereas
  # folding SDN+SSD into bucket 206 before IO would average intensities to
  # 2 ha/t and erroneously assign ESP 100 ha.
  su <- tibble::tribble(
    ~year, ~polity_code,    ~proc_group,       ~proc_cbs_code, ~item_cbs_code, ~type,    ~value,
    2015L, "SDN-2011-2025", "crop_production", 2511L,          2511L,          "supply", 100,
    2015L, "SSD-2011-2025", "crop_production", 2511L,          2511L,          "supply", 100
  )
  btd <- tibble::tribble(
    ~year, ~polity_code,    ~partner_polity_code, ~item_cbs_code, ~value,
    2015L, "SDN-2011-2025", "ESP-1800-2025",      2511L,          50
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production, ~import, ~export, ~food, ~other_uses, ~stock_withdrawal, ~stock_addition,
    2015L, "SDN-2011-2025", 2511L,          100,         0,       50,      50,    0,           0,                 0,
    2015L, "SSD-2011-2025", 2511L,          100,         0,       0,       100,   0,           0,                 0,
    2015L, "ESP-1800-2025", 2511L,          0,           50,      0,       50,    0,           0,                 0
  )
  ext <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2015L, "SDN-2011-2025", 2511L,          100,
    2015L, "SSD-2011-2025", 2511L,          300
  )

  io <- suppressMessages(whep::build_io_model(su, btd, cbs))
  fp_fab <- suppressMessages(whep::build_footprint(
    ext,
    io = io,
    project_fabio = TRUE
  ))

  esp_cons <- sum(fp_fab$value[fp_fab$target_polity_area_code == 203L])
  sud_cons <- sum(fp_fab$value[fp_fab$target_polity_area_code == 206L])
  testthat::expect_equal(esp_cons, 50, tolerance = 1e-9)
  testthat::expect_equal(sud_cons, 350, tolerance = 1e-9)
  testthat::expect_equal(sum(fp_fab$value), 400, tolerance = 1e-9)
})

testthat::test_that("FABIO projection helpers reject invalid inputs loudly via cli_abort", {
  good <- tibble::tibble(
    polity_code = c("SDN-2011-2025", "ESP-1800-2025"),
    year = c(2015L, 2015L),
    value = c(10, 20),
    label = c("a", "b")
  )

  # Non-data-frame df
  for (bad_df in list(NULL, 1:3, list(polity_code = "ESP-1800-2025"))) {
    testthat::expect_error(
      whep:::.project_to_fabio_regions(bad_df),
      "data frame"
    )
  }

  # Duplicate columns in df
  dup_df <- structure(
    list(polity_code = "ESP-1800-2025", value = 1, value = 2),
    class = "data.frame",
    row.names = 1L
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(dup_df, value_cols = "value"),
    "duplicate column"
  )

  # Missing / non-string / list polity_col
  testthat::expect_error(
    whep:::.project_to_fabio_regions(dplyr::select(good, -"polity_code")),
    class = "whep_missing_polity_key"
  )
  for (bad_pcol in list(1L, c("polity_code", "year"), NA_character_)) {
    testthat::expect_error(
      whep:::.project_to_fabio_regions(good, polity_col = bad_pcol),
      class = "whep_missing_polity_key"
    )
  }
  testthat::expect_error(
    whep:::.project_to_fabio_regions(
      tibble::tibble(polity_code = list("ESP-1800-2025"), value = 1)
    ),
    "atomic"
  )

  # Invalid year_col and polity_col == year_col
  for (bad_ycol in list(2015L, c("year", "label"), NA_character_)) {
    testthat::expect_error(
      whep:::.project_to_fabio_regions(good, year_col = bad_ycol),
      "year_col"
    )
  }
  testthat::expect_error(
    whep:::.project_to_fabio_regions(good, year_col = "missing_yr"),
    "not present"
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(
      good,
      polity_col = "year",
      year_col = "year"
    ),
    "distinct"
  )

  # Invalid value_cols: empty, blank, NA, non-char, duplicates, overlap,
  # missing, non-numeric
  for (bad_vc in list(character(0L), "", NA_character_, 1L)) {
    testthat::expect_error(
      whep:::.project_to_fabio_regions(good, value_cols = bad_vc),
      "non-empty character"
    )
  }
  testthat::expect_error(
    whep:::.project_to_fabio_regions(good, value_cols = c("value", "value")),
    "duplicate"
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(good, value_cols = "polity_code"),
    "overlap"
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(good, value_cols = "year"),
    "overlap"
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(
      dplyr::mutate(good, polity_area_code = 203L),
      value_cols = "polity_area_code"
    ),
    "overlap"
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(good, value_cols = "no_such_col"),
    "missing"
  )
  testthat::expect_error(
    whep:::.project_to_fabio_regions(good, value_cols = "label"),
    "numeric"
  )

  # .fabio_region_lookup() validation and polity_area_code-only fallback
  testthat::expect_error(
    whep:::.fabio_region_lookup("not_a_df"),
    "data frame"
  )
  testthat::expect_error(
    whep:::.fabio_region_lookup(tibble::tibble(area_code = 203L)),
    "polity_code"
  )
  testthat::expect_error(
    whep:::.fabio_region_lookup(tibble::tibble(polity_code = "ESP-1800-2025")),
    "fabio_code"
  )
  testthat::expect_error(
    whep:::.fabio_region_lookup(tibble::tribble(
      ~polity_code,    ~fabio_code, ~area_code,
      "DUP-1900-2025", 10L,         10L,
      "DUP-1900-2025", 20L,         20L
    )),
    "more than one"
  )
  lk_fallback <- whep:::.fabio_region_lookup(tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", NA_character_),
    polity_area_code = c(203L, 203L, 999L)
  ))
  testthat::expect_identical(nrow(lk_fallback), 1L)
  testthat::expect_identical(lk_fallback$polity_area_code, 203L)
})

# 5. Comprehensive error branches & malformed inputs ----------------------

testthat::test_that("build_io_model aborts loudly on missing columns, bad years, and invalid modes", {
  fx <- .inv_transfer_economy()

  # Every required supply_use column
  su_req <- c(
    "year",
    "polity_code",
    "proc_group",
    "proc_cbs_code",
    "item_cbs_code",
    "type",
    "value"
  )
  for (col in su_req) {
    testthat::expect_error(
      whep::build_io_model(
        dplyr::select(fx$su, -dplyr::all_of(col)),
        fx$btd,
        fx$cbs
      ),
      class = "whep_error_schema_violation"
    )
  }

  # Every required CBS column
  cbs_req <- c(
    "year",
    "polity_code",
    "item_cbs_code",
    "production",
    "export",
    "stock_withdrawal",
    "stock_addition",
    "food",
    "other_uses"
  )
  for (col in cbs_req) {
    testthat::expect_error(
      whep::build_io_model(
        fx$su,
        fx$btd,
        dplyr::select(fx$cbs, -dplyr::all_of(col))
      ),
      class = "whep_error_schema_violation"
    )
  }

  # Missing import column aborts when gap_reconciliation != "none"
  cbs_no_imp <- dplyr::select(fx$cbs, -"import")
  for (mode in c("fabio", "processing_cap")) {
    testthat::expect_error(
      whep::build_io_model(
        fx$su,
        fx$btd,
        cbs_no_imp,
        gap_reconciliation = mode
      ),
      class = "whep_error_schema_violation"
    )
  }

  # Missing required columns on long bilateral_trade
  for (col in c("year", "partner_polity_code", "item_cbs_code", "value")) {
    testthat::expect_error(
      whep::build_io_model(
        fx$su,
        dplyr::select(fx$btd, -dplyr::all_of(col)),
        fx$cbs
      ),
      class = "whep_error_schema_violation"
    )
  }

  # Invalid years: non-numeric, non-finite, unavailable
  testthat::expect_error(
    whep::build_io_model(fx$su, fx$btd, fx$cbs, years = "2015"),
    "numeric"
  )
  for (bad_yr in list(NA_real_, Inf, -Inf, NaN)) {
    testthat::expect_error(
      whep::build_io_model(fx$su, fx$btd, fx$cbs, years = bad_yr),
      "finite"
    )
  }
  testthat::expect_error(
    whep::build_io_model(fx$su, fx$btd, fx$cbs, years = 2099L),
    "not available"
  )

  # Unobserved stock accounts abort under stock_coverage = "abort"
  cbs_na_stk <- dplyr::mutate(
    fx$cbs,
    stock_addition = dplyr::if_else(
      dplyr::row_number() == 1L,
      NA_real_,
      .data$stock_addition
    )
  )
  testthat::expect_error(
    whep::build_io_model(fx$su, fx$btd, cbs_na_stk, stock_coverage = "abort"),
    class = "whep_io_stock_coverage"
  )

  # Invalid enum choices
  testthat::expect_error(
    whep::build_io_model(fx$su, fx$btd, fx$cbs, gap_reconciliation = "invalid"),
    class = "rlang_error"
  )

  # Empty 0-row inputs return a clean 0-row IO tibble without error or warning
  io_empty <- testthat::expect_no_warning(suppressMessages(
    whep::build_io_model(fx$su[0L, ], fx$btd[0L, ], fx$cbs[0L, ])
  ))
  testthat::expect_identical(nrow(io_empty), 0L)
  testthat::expect_true(all(
    c("year", "Z", "Y", "X", "labels", "fd_labels") %in% names(io_empty)
  ))
})

testthat::test_that("build_footprint and align_extension reject missing columns, empty/unreached inputs, and bad args", {
  fx <- .inv_transfer_economy()
  io <- suppressMessages(whep::build_io_model(fx$su, fx$btd, fx$cbs))

  # Missing required columns on extension
  for (col in c("year", "polity_code", "item_cbs_code", "impact_u")) {
    testthat::expect_error(
      whep::build_footprint(
        dplyr::select(fx$extension, -dplyr::all_of(col)),
        io = io
      ),
      class = "whep_error_schema_violation"
    )
  }

  # Missing required columns on io
  for (col in c("year", "Z", "X", "Y", "labels", "fd_labels")) {
    testthat::expect_error(
      whep::build_footprint(
        fx$extension,
        io = dplyr::select(io, -dplyr::all_of(col))
      ),
      col
    )
  }

  # Empty extension, zero-only extension, all-NA extension, and zero-reach
  # polity mismatch all abort with whep_absent_input
  testthat::expect_error(
    whep::build_footprint(fx$extension[0L, ], io = io),
    class = "whep_absent_input"
  )
  testthat::expect_error(
    whep::build_footprint(
      dplyr::mutate(fx$extension, impact_u = 0),
      io = io
    ),
    class = "whep_absent_input"
  )
  testthat::expect_error(
    whep::build_footprint(
      dplyr::mutate(fx$extension, impact_u = NA_real_),
      io = io
    ),
    class = "whep_absent_input"
  )
  testthat::expect_error(
    whep::build_footprint(
      dplyr::mutate(fx$extension, polity_code = "DEU-1990-2025"),
      io = io
    ),
    class = "whep_absent_input"
  )

  # Bad project_fabio and bad align_extension year / labels
  testthat::expect_error(
    whep::build_footprint(fx$extension, io = io, project_fabio = "true"),
    "project_fabio"
  )
  testthat::expect_error(
    whep::align_extension(fx$extension, io$labels[[1L]], year = Inf),
    class = "whep_error_invalid_year"
  )
  for (col in c("polity_code", "item_cbs_code", "index")) {
    testthat::expect_error(
      whep::align_extension(
        fx$extension,
        dplyr::select(io$labels[[1L]], -dplyr::all_of(col)),
        year = 2015L
      ),
      class = "whep_error_schema_violation"
    )
  }
})

testthat::test_that("compute_footprint, compute_leontief_inverse, and conservation checks reject malformed dimensions", {
  z <- matrix(c(0, 5, 10, 0), nrow = 2L)
  x <- c(100, 200)
  y <- matrix(c(90, 195), nrow = 2L, ncol = 1L)
  ext <- c(50, 30)
  labs <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    item_cbs_code = c(2511L, 2513L)
  )
  fd_labs <- tibble::tibble(polity_code = "ESP-1800-2025", fd_col = "food")

  # Neither l_inv nor z_mat supplied
  testthat::expect_error(
    whep::compute_footprint(
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs
    ),
    "Provide either"
  )
  # Non-square z_mat and wrong-dimension z_mat / l_inv
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = matrix(0, 2L, 3L),
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs
    ),
    "square matrix"
  )
  testthat::expect_error(
    whep::compute_footprint(
      l_inv = diag(3L),
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs
    ),
    "square matrix"
  )
  # Mismatched y_mat rows, extensions length, labels rows, fd_labels rows
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z,
      x_vec = x,
      y_mat = matrix(1, 3L, 1L),
      extensions = ext,
      labels = labs
    ),
    "y_mat"
  )
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z,
      x_vec = x,
      y_mat = y,
      extensions = c(50, 30, 10),
      labels = labs
    ),
    "extensions"
  )
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z,
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs[1L, ]
    ),
    "labels"
  )
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z,
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs,
      fd_labels = dplyr::bind_rows(fd_labs, fd_labs)
    ),
    "one row per"
  )
  # Invalid scalar controls
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z,
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs,
      output_tol = -1
    ),
    "output_tol"
  )
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z,
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs,
      value_added_floor = 1
    ),
    "value_added_floor"
  )
  testthat::expect_error(
    whep::compute_footprint(
      z_mat = z,
      x_vec = x,
      y_mat = y,
      extensions = ext,
      labels = labs,
      max_column_sum = 0
    ),
    "max_column_sum"
  )

  # Singular (I - A) aborts with whep_leontief_singular
  testthat::expect_error(
    suppressMessages(whep::compute_leontief_inverse(
      matrix(100, 1L, 1L),
      100,
      value_added_floor = 0,
      max_column_sum = 1
    )),
    class = "whep_leontief_singular"
  )

  # Conservation checkers: missing columns, length mismatch, infinite ext,
  # over-tracing (including phantom origin), and under-tracing loss gate
  fp_ok <- suppressMessages(whep::compute_footprint(
    z_mat = z,
    x_vec = x,
    y_mat = y,
    extensions = ext,
    labels = labs,
    fd_labels = fd_labs
  ))
  testthat::expect_error(
    whep::check_footprint_conservation(
      dplyr::select(fp_ok, -"origin_polity_code"),
      ext,
      labs,
      x
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::check_footprint_conservation(
      fp_ok,
      extensions = c(50, 30, 1),
      labels = labs,
      x_vec = x
    ),
    "must match"
  )
  testthat::expect_error(
    whep::check_footprint_conservation(
      fp_ok,
      extensions = c(Inf, 30),
      labels = labs,
      x_vec = x
    ),
    "infinite"
  )
  testthat::expect_error(
    whep::summarise_conservation(tibble::tibble(direct = 1, embodied = 1)),
    "missing column"
  )
  testthat::expect_error(
    whep::check_supply_use_balance(tibble::tibble(production = 10, food = 10)),
    "missing column"
  )

  # Over-traced phantom origin causes assert_footprint_invariants() to abort
  fp_phantom <- dplyr::bind_rows(
    fp_ok,
    tibble::tibble(
      origin_polity_code = "DEU-1990-2025",
      origin_item = 2511L,
      value = 5
    )
  )
  testthat::expect_error(
    whep::assert_footprint_invariants(fp_phantom, ext, labs, x),
    "over-traces"
  )

  # Dropped sector exceeding max_rel_loss causes assert_footprint_invariants()
  # to abort loudly
  fp_dropped <- dplyr::filter(
    fp_ok,
    .data$origin_polity_code == "ESP-1800-2025"
  )
  testthat::expect_error(
    whep::assert_footprint_invariants(
      fp_dropped,
      ext,
      labs,
      x,
      max_rel_loss = 0.05
    ),
    "loses"
  )
})
