# Tests for the ranked grassland reclassification engine,
# .classify_grassland_cells(). All fixtures are hand-built; every expected
# class is derived in a comment from the prefix areas.

.gi_ratios <- function(cells, ratio, years = 2000L) {
  tidyr::expand_grid(cell_id = cells$cell_id, year = years) |>
    dplyr::mutate(density_ratio = ratio)
}

.gi_classes <- function(out, yr = 2000L) {
  out |>
    dplyr::filter(.data$year == yr) |>
    dplyr::arrange(.data$cell_id) |>
    dplyr::pull(grassland_class)
}

testthat::test_that("ratio 1 everywhere reproduces the IMAGE 2010 map", {
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       50,
    2L,       10L,           20,        "intensive",       40,
    3L,       10L,           30,        "extensive",       5,
    4L,       10L,           40,        "extensive",       10,
    5L,       20L,           7,         "intensive",       12,
    6L,       20L,           13,        "extensive",       3
  )
  ratios <- .gi_ratios(cells, 1, years = c(1990L, 2010L))

  out <- whep:::.classify_grassland_cells(cells, ratios)

  testthat::expect_equal(nrow(out), 12L)
  testthat::expect_named(
    out,
    c(
      "cell_id",
      "year",
      "country_2010",
      "image_class_2010",
      "grassland_class",
      "density_ratio",
      "target_share",
      "method_grassland_split"
    )
  )
  testthat::expect_equal(out$grassland_class, out$image_class_2010)
  testthat::expect_true(all(
    out$method_grassland_split == "image2010_density_rank"
  ))
  # Country 10: 30 of 100 ha intensive; country 20: 7 of 20 ha.
  shares <- out |>
    dplyr::distinct(.data$country_2010, .data$target_share) |>
    dplyr::arrange(.data$country_2010)
  testthat::expect_equal(shares$target_share, c(0.3, 0.35))
})

testthat::test_that("demotion removes the lowest-manure intensive cells", {
  # Intensive area 30 of 100 -> s(2010) = 0.3. Ratio 0.7 -> T = 21.
  # Keep order by manure desc: id 1 (50), id 3 (35), id 2 (20).
  # Prefix areas 0, 10, 20, 30 -> |A - 21| = 21, 11, 1, 9 -> keep 2 cells.
  # So id 2, the lowest-manure intensive cell, is demoted.
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       50,
    2L,       10L,           10,        "intensive",       20,
    3L,       10L,           10,        "intensive",       35,
    4L,       10L,           70,        "extensive",       5
  )

  out <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 0.7))

  testthat::expect_equal(
    .gi_classes(out),
    c("intensive", "extensive", "intensive", "extensive")
  )
  testthat::expect_equal(out$target_share, rep(0.21, 4))
})

testthat::test_that("promotion adds the highest-manure extensive cells", {
  # Intensive 10 of 100 -> s(2010) = 0.1. Ratio 3 -> T = 30.
  # Promotion order by manure desc: id 3 (15), id 4 (8), id 2 (5), id 5 (1).
  # Areas 10 + cumsum = 10, 20, 30, 40, 100 -> exactly 30 at 2 cells.
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       30,
    2L,       10L,           10,        "extensive",       5,
    3L,       10L,           10,        "extensive",       15,
    4L,       10L,           10,        "extensive",       8,
    5L,       10L,           60,        "extensive",       1
  )

  out <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 3))

  testthat::expect_equal(
    .gi_classes(out),
    c("intensive", "extensive", "intensive", "intensive", "extensive")
  )
})

testthat::test_that("demotion keeps the prefix nearest to the target", {
  # Intensive 20 of 100 -> s(2010) = 0.2. Ratio 0.6 -> T = 12.
  # Keep order: id 1 (4 ha), id 2 (10 ha), id 3 (6 ha).
  # Prefix areas 0, 4, 14, 20 -> |A - 12| = 12, 8, 2, 8 -> keep 2 cells
  # (14 ha, overshooting T), not the largest area below T (4 ha).
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           4,         "intensive",       50,
    2L,       10L,           10,        "intensive",       40,
    3L,       10L,           6,         "intensive",       30,
    4L,       10L,           80,        "extensive",       2
  )

  out <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 0.6))

  testthat::expect_equal(
    .gi_classes(out),
    c("intensive", "intensive", "extensive", "extensive")
  )
})

testthat::test_that("promotion adds the prefix nearest to the target", {
  # Intensive 10 of 100 -> s(2010) = 0.1. Ratio 1.9 -> T = 19.
  # Promotion order: id 2 (4 ha), id 3 (12 ha), id 4 (74 ha).
  # Areas 10, 14, 26, 100 -> |A - 19| = 9, 5, 7, 81 -> promote 1 cell.
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       30,
    2L,       10L,           4,         "extensive",       9,
    3L,       10L,           12,        "extensive",       8,
    4L,       10L,           74,        "extensive",       1
  )

  out <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 1.9))

  testthat::expect_equal(
    .gi_classes(out),
    c("intensive", "intensive", "extensive", "extensive")
  )
})

testthat::test_that("demotion ties keep the longer prefix", {
  # Intensive 30 of 100 -> s(2010) = 0.3. Ratio 0.5 -> T = 15.
  # Keep order: id 1 (50), id 2 (40), id 3 (30), 10 ha each.
  # Prefix areas 0, 10, 20, 30 -> |A - 15| = 15, 5, 5, 15 -> tie between
  # 10 and 20; the longer prefix (fewer changes from 2010) wins: keep 2.
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       50,
    2L,       10L,           10,        "intensive",       40,
    3L,       10L,           10,        "intensive",       30,
    4L,       10L,           70,        "extensive",       2
  )

  out <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 0.5))

  testthat::expect_equal(
    .gi_classes(out),
    c("intensive", "intensive", "extensive", "extensive")
  )
})

testthat::test_that("promotion ties add the shorter prefix", {
  # Intensive 10 of 100 -> s(2010) = 0.1. Ratio 2.5 -> T = 25.
  # Promotion order: id 2 (9), id 3 (8), id 4 (1).
  # Areas 10, 20, 30, 100 -> |A - 25| = 15, 5, 5, 75 -> tie between 20 and
  # 30; the shorter prefix (fewer changes from 2010) wins: promote 1.
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       30,
    2L,       10L,           10,        "extensive",       9,
    3L,       10L,           10,        "extensive",       8,
    4L,       10L,           70,        "extensive",       1
  )

  out <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 2.5))

  testthat::expect_equal(
    .gi_classes(out),
    c("intensive", "intensive", "extensive", "extensive")
  )
})

testthat::test_that("target share is the area-weighted mean of finite ratios", {
  # s(2010) = 10 / 100 = 0.1. Finite ratios: id 1 (10 ha, 2), id 2
  # (30 ha, 0.5); id 3 is NA and drops out of the mean only.
  # m = (10 * 2 + 30 * 0.5) / 40 = 0.875 -> s(t) = 0.0875, T = 8.75.
  # Demotion: prefix areas 0, 10 -> |A - 8.75| = 8.75, 1.25 -> keep id 1.
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       30,
    2L,       10L,           30,        "extensive",       9,
    3L,       10L,           60,        "extensive",       8
  )
  ratios <- tibble::tribble(
    ~cell_id, ~year, ~density_ratio,
    1L,       2000L, 2,
    2L,       2000L, 0.5,
    3L,       2000L, NA
  )

  out <- whep:::.classify_grassland_cells(cells, ratios)

  testthat::expect_equal(out$target_share, rep(0.0875, 3))
  testthat::expect_equal(out$density_ratio, c(2, 0.5, NA))
  testthat::expect_equal(
    .gi_classes(out),
    c("intensive", "extensive", "extensive")
  )
  testthat::expect_true(all(
    out$method_grassland_split == "image2010_density_rank"
  ))
})

testthat::test_that("the target share is clamped to [0, 1]", {
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       50,
    2L,       10L,           20,        "intensive",       40,
    3L,       10L,           30,        "extensive",       5,
    4L,       10L,           40,        "extensive",       10
  )

  # 0.3 * 100 = 30 > 1 -> s = 1 -> T = 100 -> every cell intensive.
  high <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 100))
  testthat::expect_equal(high$target_share, rep(1, 4))
  testthat::expect_true(all(high$grassland_class == "intensive"))

  # 0.3 * 0 = 0 -> T = 0 -> the empty prefix -> every cell extensive.
  zero <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 0))
  testthat::expect_equal(zero$target_share, rep(0, 4))
  testthat::expect_true(all(zero$grassland_class == "extensive"))
})

testthat::test_that("equal manure ties break on ascending cell_id", {
  # Demotion: 4 intensive cells x 10 ha, manure all 20, plus 60 ha
  # extensive. s(2010) = 0.4, ratio 0.5 -> T = 20 -> keep 2 cells.
  # Keep order on the tie is cell_id ascending: 1, 3, 6, 8 -> keep 1, 3.
  demote <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    8L,       10L,           10,        "intensive",       20,
    3L,       10L,           10,        "intensive",       20,
    6L,       10L,           10,        "intensive",       20,
    1L,       10L,           10,        "intensive",       20,
    9L,       10L,           60,        "extensive",       1
  )
  out_d <- whep:::.classify_grassland_cells(demote, .gi_ratios(demote, 0.5))
  kept <- out_d |>
    dplyr::filter(.data$grassland_class == "intensive") |>
    dplyr::pull(cell_id) |>
    sort()
  testthat::expect_equal(kept, c(1L, 3L))

  # Promotion: 10 ha intensive, three 10-ha extensive cells with manure 5,
  # one 60-ha extensive cell with manure 1. s(2010) = 0.1, ratio 3 ->
  # T = 30 -> promote 2 -> on the tie, cell_id ascending: 2, 7.
  promote <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    4L,       10L,           10,        "intensive",       30,
    9L,       10L,           10,        "extensive",       5,
    2L,       10L,           10,        "extensive",       5,
    7L,       10L,           10,        "extensive",       5,
    11L,      10L,           60,        "extensive",       1
  )
  out_p <- whep:::.classify_grassland_cells(promote, .gi_ratios(promote, 3))
  promoted <- out_p |>
    dplyr::filter(
      .data$grassland_class == "intensive",
      .data$image_class_2010 == "extensive"
    ) |>
    dplyr::pull(cell_id) |>
    sort()
  testthat::expect_equal(promoted, c(2L, 7L))
})

testthat::test_that("an undefined country-year keeps IMAGE classes", {
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       50,
    2L,       10L,           90,        "extensive",       5,
    3L,       20L,           10,        "intensive",       50,
    4L,       20L,           90,        "extensive",       5,
    5L,       30L,           40,        "intensive",       50,
    6L,       30L,           60,        "extensive",       5
  )
  # Country 10: no finite ratio in 2000 (NA and Inf). Country 30: no
  # finite ratio in 1990. Country 20 is defined throughout; ratio 0 ->
  # all extensive, which would also demote countries 10 and 30 were they
  # defined.
  ratios <- tidyr::expand_grid(
    cell_id = 1:6,
    year = c(1990L, 2000L)
  ) |>
    dplyr::mutate(
      density_ratio = dplyr::case_when(
        .data$cell_id == 1L & .data$year == 2000L ~ NA_real_,
        .data$cell_id == 2L & .data$year == 2000L ~ Inf,
        .data$cell_id %in% 5:6 & .data$year == 1990L ~ NaN,
        .default = 0
      )
    )

  testthat::expect_message(
    out <- whep:::.classify_grassland_cells(cells, ratios),
    class = "whep_grassland_no_density"
  )
  msgs <- testthat::capture_messages(
    whep:::.classify_grassland_cells(cells, ratios)
  )
  testthat::expect_length(msgs, 1L)
  testthat::expect_match(msgs, "10")
  testthat::expect_match(msgs, "30")

  undefined <- out |>
    dplyr::filter(
      (.data$country_2010 == 10L & .data$year == 2000L) |
        (.data$country_2010 == 30L & .data$year == 1990L)
    )
  testthat::expect_equal(nrow(undefined), 4L)
  testthat::expect_equal(
    undefined$grassland_class,
    undefined$image_class_2010
  )
  testthat::expect_true(all(is.na(undefined$target_share)))
  testthat::expect_true(all(
    undefined$method_grassland_split == "image2010_fixed_no_density"
  ))

  defined <- dplyr::anti_join(
    out,
    undefined,
    by = c("cell_id", "year")
  )
  testthat::expect_equal(nrow(defined), 8L)
  testthat::expect_true(all(defined$grassland_class == "extensive"))
  testthat::expect_true(all(
    defined$method_grassland_split == "image2010_density_rank"
  ))
})

testthat::test_that("no inform is emitted when every country-year is defined", {
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       50,
    2L,       10L,           90,        "extensive",       5
  )
  testthat::expect_no_message(
    whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 1.2)),
    class = "whep_grassland_no_density"
  )
})

testthat::test_that("an all-extensive country stays extensive", {
  # s(2010) = 0 -> s(t) = 0 whatever the ratio -> no promotion.
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           30,        "extensive",       9,
    2L,       10L,           70,        "extensive",       2
  )

  out <- whep:::.classify_grassland_cells(cells, .gi_ratios(cells, 5))

  testthat::expect_true(all(out$grassland_class == "extensive"))
  testthat::expect_equal(out$target_share, c(0, 0))
})

testthat::test_that("invalid inputs abort", {
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       50,
    2L,       10L,           90,        "extensive",       5
  )
  ratios <- .gi_ratios(cells, 1)
  classify <- whep:::.classify_grassland_cells

  testthat::expect_error(
    classify(dplyr::select(cells, -"manure_n_kg_ha"), ratios),
    "manure_n_kg_ha"
  )
  testthat::expect_error(
    classify(cells, dplyr::select(ratios, -"density_ratio")),
    "density_ratio"
  )
  testthat::expect_error(
    classify(dplyr::mutate(cells, image_class_2010 = "mixed"), ratios),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    classify(dplyr::mutate(cells, grass_ha = c(10, 0)), ratios),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    classify(dplyr::mutate(cells, grass_ha = c(10, NA)), ratios),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    classify(dplyr::mutate(cells, manure_n_kg_ha = c(NA, 5)), ratios),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    classify(dplyr::mutate(cells, cell_id = 1L), ratios),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    classify(cells, dplyr::bind_rows(ratios, ratios[1, ])),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    classify(cells[1, ], ratios),
    "1 ratio row"
  )
  testthat::expect_error(
    classify(cells, ratios[1, ]),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    classify(cells, dplyr::mutate(ratios, density_ratio = -1)),
    class = "whep_grassland_input"
  )
})

# Brute-force reference: scan every prefix length for the nearest area,
# with the demotion (longer) and promotion (shorter) tie rules. One
# country, one year, one ratio shared by every cell.
.gi_reference <- function(cells, ratio) {
  int <- cells[cells$image_class_2010 == "intensive", ]
  ext <- cells[cells$image_class_2010 == "extensive", ]
  int <- int[order(-int$manure_n_kg_ha, int$cell_id), ]
  ext <- ext[order(-ext$manure_n_kg_ha, ext$cell_id), ]
  int_ha <- sum(int$grass_ha)
  target <- min(sum(cells$grass_ha), max(0, int_ha * ratio))
  if (target <= int_ha) {
    gap <- abs(c(0, cumsum(int$grass_ha)) - target)
    k <- max(which(gap == min(gap))) - 1
    intensive_ids <- int$cell_id[seq_len(k)]
  } else {
    gap <- abs(int_ha + c(0, cumsum(ext$grass_ha)) - target)
    k <- min(which(gap == min(gap))) - 1
    intensive_ids <- c(int$cell_id, ext$cell_id[seq_len(k)])
  }
  sort(intensive_ids)
}

.gi_random_case <- function(seed) {
  withr::local_seed(seed)
  n <- sample(2:8, 1)
  cells <- tibble::tibble(
    cell_id = sample(1:50, n),
    country_2010 = 1L,
    grass_ha = sample(1:4, n, replace = TRUE),
    image_class_2010 = sample(c("intensive", "extensive"), n, replace = TRUE),
    manure_n_kg_ha = sample(1:3, n, replace = TRUE)
  )
  list(cells = cells, ratio = sample(c(0, 0.25, 0.5, 0.75, 1, 1.5, 2, 3), 1))
}

# The 300 random cases as ONE classification: case `k` becomes country `k`
# with its cell ids offset by `k * 1000`, which keeps the cell-id tie-break
# order within the case (whep#1349). The engine ranks and targets per country,
# so each case's answer must be the one it gets alone; a country leaking into
# another one now also fails the scan.
.gi_batch_cases <- function(cases) {
  cells <- purrr::list_rbind(purrr::map(cases, "cells"))
  case_of <- rep(seq_along(cases), purrr::map_int(cases, \(x) nrow(x$cells)))
  cells$cell_id <- cells$cell_id + case_of * 1000L
  cells$country_2010 <- case_of
  ratios <- .gi_ratios(cells, 0)
  ratios$density_ratio <- purrr::map_dbl(cases, "ratio")[case_of]
  list(cells = cells, ratios = ratios)
}

testthat::test_that("the step rule matches a brute-force prefix scan", {
  cases <- purrr::map(1:300, .gi_random_case)
  batch <- .gi_batch_cases(cases)
  out <- whep:::.classify_grassland_cells(batch$cells, batch$ratios)
  by_case <- split(out, factor(out$country_2010, levels = seq_along(cases)))
  agree <- purrr::map2_lgl(cases, seq_along(cases), \(case, k) {
    mine <- by_case[[k]]
    got <- sort(mine$cell_id[mine$grassland_class == "intensive"]) - k * 1000L
    identical(nrow(mine), nrow(case$cells)) &&
      identical(got, .gi_reference(case$cells, case$ratio))
  })
  testthat::expect_true(all(agree))
})

testthat::test_that("non-grazer items and non-LU units are excluded", {
  stock_lu <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,   ~value,
    2010L, "AUS-1901-2025", 961L,            "LU",    50,
    2010L, "AUS-1901-2025", 1049L,           "LU",    30,
    2010L, "AUS-1901-2025", 961L,            "heads", 500
  )
  grassland_ha <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "AUS-1901-2025", 2010L, 100
  )

  out <- whep:::.grazing_density(stock_lu, grassland_ha)

  testthat::expect_named(
    out,
    c("polity_code", "year", "grazing_lu", "grassland_ha", "grazing_density")
  )
  testthat::expect_equal(out$grazing_lu, 50)
  testthat::expect_equal(out$grazing_density, 0.5)
})

testthat::test_that("two grazer items sum per country-year", {
  stock_lu <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 961L,            "LU",  40,
    2010L, "AUS-1901-2025", 976L,            "LU",  10
  )
  grassland_ha <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "AUS-1901-2025", 2010L, 50
  )

  out <- whep:::.grazing_density(stock_lu, grassland_ha)

  testthat::expect_equal(out$grazing_lu, 50)
  testthat::expect_equal(out$grazing_density, 1)
})

testthat::test_that("zero grassland gives NA density", {
  stock_lu <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 961L,            "LU",  20
  )
  grassland_ha <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "AUS-1901-2025", 2010L, 0
  )

  out <- whep:::.grazing_density(stock_lu, grassland_ha)

  testthat::expect_equal(out$grazing_lu, 20)
  testthat::expect_true(is.na(out$grazing_density))
})

testthat::test_that("grassland with no grazer rows gives NA lu and density", {
  stock_lu <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "BWA-1966-2025", 961L,            "LU",  20
  )
  grassland_ha <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "AUS-1901-2025", 2010L, 100
  )

  out <- whep:::.grazing_density(stock_lu, grassland_ha)
  row10 <- dplyr::filter(out, .data$polity_code == "AUS-1901-2025")

  testthat::expect_equal(row10$grassland_ha, 100)
  testthat::expect_true(is.na(row10$grazing_lu))
  testthat::expect_true(is.na(row10$grazing_density))
})

testthat::test_that("grazer rows summing to zero give an undefined density", {
  stock_lu <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 961L,            "LU",  0,
    2010L, "AUS-1901-2025", 976L,            "LU",  0
  )
  grassland_ha <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "AUS-1901-2025", 2010L, 100
  )

  out <- whep:::.grazing_density(stock_lu, grassland_ha)

  testthat::expect_equal(out$grazing_lu, 0)
  testthat::expect_true(is.na(out$grazing_density))
})

testthat::test_that("a duplicated grassland_ha key aborts", {
  stock_lu <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 961L,            "LU",  20
  )
  grassland_ha <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "AUS-1901-2025", 2010L, 100,
    "AUS-1901-2025", 2010L, 90
  )

  testthat::expect_error(
    whep:::.grazing_density(stock_lu, grassland_ha),
    class = "whep_grazing_density_input"
  )
})

testthat::test_that(".grazer_item_codes() covers grazers, not others", {
  codes <- whep:::.grazer_item_codes()

  testthat::expect_true(960L %in% codes)
  testthat::expect_true(946L %in% codes)
  testthat::expect_false(1049L %in% codes)
  testthat::expect_false(1190L %in% codes)
})

# Tests for .nearest_class_rate(): nearest-cell rate transfer for
# grassland allowance classes lacking their own rate (maintainer
# decision 2026-09-24, issue #1285).

testthat::test_that("a cell's own finite rate is kept as archive", {
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       10,   10,   100L,     1L,
    25.5,          NA_real_
  )

  out <- whep:::.nearest_class_rate(cells)

  testthat::expect_equal(out$managed_rate, 25.5)
  testthat::expect_equal(out$managed_method, "archive")
})

testthat::test_that("same-country donor wins over a nearer region donor", {
  # Cell 1 (country 10) has no managed_rate. Cell 2 is farther away
  # (lon 5) but shares country 10. Cell 3 is nearer (lon 1) and shares
  # cell 1's region (1), but is in a different country (20). The
  # same-country donor must win regardless of distance.
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       0,    0,    10L,      1L,
    NA_real_,      NA_real_,
    2L,       5,    0,    10L,      2L,
    40,            NA_real_,
    3L,       1,    0,    20L,      1L,
    99,            NA_real_
  )

  out <- whep:::.nearest_class_rate(cells)
  row <- dplyr::filter(out, .data$cell_id == 1L)

  testthat::expect_equal(row$managed_rate, 40)
  testthat::expect_equal(row$managed_method, "nearest_country")
})

testthat::test_that("falls back to the nearest same-region donor", {
  # Cell 1 (country 10) has no managed_rate and no donor shares its
  # country. Cell 2 shares cell 1's region (1) and is nearer (lon 2).
  # Cell 3 has a different region (2) and is farther (lon 9).
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       0,    0,    10L,      1L,
    NA_real_,      NA_real_,
    2L,       2,    0,    20L,      1L,
    15,            NA_real_,
    3L,       9,    0,    30L,      2L,
    999,           NA_real_
  )

  out <- whep:::.nearest_class_rate(cells)
  row <- dplyr::filter(out, .data$cell_id == 1L)

  testthat::expect_equal(row$managed_rate, 15)
  testthat::expect_equal(row$managed_method, "nearest_region")
})

testthat::test_that("no donor anywhere gives none", {
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country,     ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       0,    0,    10L,          1L,
    NA_real_,      NA_real_,
    2L,       5,    5,    NA_integer_,  NA_integer_,
    NA_real_,      NA_real_
  )

  out <- whep:::.nearest_class_rate(cells)

  testthat::expect_true(all(is.na(out$managed_rate)))
  testthat::expect_true(all(out$managed_method == "none"))
})

testthat::test_that("an exact distance tie picks the smaller donor cell_id", {
  # Donors 5 (lon 2) and 3 (lon -2) are equidistant from cell 1 (lon 0,
  # same latitude): the haversine formula is symmetric in |dlon|. The
  # tie must resolve to the smaller cell_id, 3.
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       0,    0,    10L,      1L,
    NA_real_,      NA_real_,
    5L,       2,    0,    10L,      1L,
    70,            NA_real_,
    3L,       -2,   0,    10L,      1L,
    30,            NA_real_
  )

  out <- whep:::.nearest_class_rate(cells)
  row <- dplyr::filter(out, .data$cell_id == 1L)

  testthat::expect_equal(row$managed_rate, 30)
  testthat::expect_equal(row$managed_method, "nearest_country")
})

testthat::test_that("the two classes are resolved independently", {
  # Cell 1 has its own managed_rate (archive) but no extensive_rate;
  # cell 2 (same country) has an extensive_rate but no managed_rate.
  # Cell 1 must end up "archive" for managed and "nearest_country" for
  # extensive at once.
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       0,    0,    10L,      1L,
    12,            NA_real_,
    2L,       1,    0,    10L,      1L,
    NA_real_,      8
  )

  out <- whep:::.nearest_class_rate(cells)
  row <- dplyr::filter(out, .data$cell_id == 1L)

  testthat::expect_equal(row$managed_method, "archive")
  testthat::expect_equal(row$managed_rate, 12)
  testthat::expect_equal(row$extensive_method, "nearest_country")
  testthat::expect_equal(row$extensive_rate, 8)
})

testthat::test_that("a duplicated cell_id aborts", {
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       0,    0,    10L,      1L,
    12,            NA_real_,
    1L,       1,    0,    10L,      1L,
    14,            NA_real_
  )

  testthat::expect_error(
    whep:::.nearest_class_rate(cells),
    class = "whep_nearest_rate_input"
  )
})

testthat::test_that("chunking above 1000 recipients matches a full scan", {
  withr::local_seed(42)
  n_donor <- 40
  n_recipient <- 1200
  donors <- tibble::tibble(
    cell_id = seq_len(n_donor),
    lon = stats::runif(n_donor, -30, 30),
    lat = stats::runif(n_donor, -30, 30),
    country = 1L,
    image_region = 1L,
    managed_rate = stats::runif(n_donor, 1, 100),
    extensive_rate = NA_real_
  )
  recipients <- tibble::tibble(
    cell_id = seq(n_donor + 1, n_donor + n_recipient),
    lon = stats::runif(n_recipient, -30, 30),
    lat = stats::runif(n_recipient, -30, 30),
    country = 1L,
    image_region = 1L,
    managed_rate = NA_real_,
    extensive_rate = NA_real_
  )
  cells <- dplyr::bind_rows(donors, recipients)

  t0 <- Sys.time()
  out <- whep:::.nearest_class_rate(cells)
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  testthat::expect_lt(elapsed, 5)

  # Brute-force reference: one recipient x donor distance matrix built
  # with the package's own haversine helper (same formula the chunked
  # path uses), and the same smallest-cell_id tie rule. Donors are
  # already in ascending cell_id order by construction (seq_len), so
  # `nearest` indexes directly into `donors$managed_rate`.
  d <- whep:::.haversine_km_matrix(
    recipients$lon,
    recipients$lat,
    donors$lon,
    donors$lat
  )
  nearest <- max.col(-d, ties.method = "first")
  expected_rate <- donors$managed_rate[nearest]

  got <- out |>
    dplyr::filter(.data$cell_id %in% recipients$cell_id) |>
    dplyr::arrange(.data$cell_id)
  testthat::expect_equal(got$managed_rate, expected_rate)
  testthat::expect_true(all(got$managed_method == "nearest_country"))
})

testthat::test_that("the antimeridian is treated as near, not far", {
  # Cell 1 (lon 179.75) has no donor. Cell 2 (lon -179.75) is its true
  # near neighbour across the antimeridian (about 0.5 degrees away).
  # Cell 3 (lon 0) is nearly antipodal (about 179.75 degrees away). The
  # nearest donor must be cell 2, not cell 3.
  cells <- tibble::tribble(
    ~cell_id, ~lon,     ~lat, ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       179.75,   0,    10L,      1L,
    NA_real_,      NA_real_,
    2L,       -179.75,  0,    10L,      1L,
    55,            NA_real_,
    3L,       0,        0,    10L,      1L,
    5,             NA_real_
  )

  out <- whep:::.nearest_class_rate(cells)
  row <- dplyr::filter(out, .data$cell_id == 1L)

  testthat::expect_equal(row$managed_rate, 55)
  testthat::expect_equal(row$managed_method, "nearest_country")
})

# ---- build_grassland_intensity_classes() ------------------------------------
#
# Three present-day countries on real area codes, so the historical-polity
# resolution runs against the shipped polity tables:
# - Russia (185), reported as the USSR (228) in 1961 and 1991 and on its own
#   from 1992. Its grassland is 400 ha in every year; grazer LU is 60 (1961)
#   and 100 (1991) under the USSR, 80 (1992) and 100 (2010) under Russia. So
#   D_USSR = 0.15 and 0.25, D_Russia = 0.2 and 0.25, and the chained 1961
#   density is 0.2 * 0.15 / 0.25 = 0.12: ratio 0.12 / 0.25 = 0.48. IMAGE
#   intensive area 200 ha (cells 50121, 50122) -> 1961 target 96 ha: keeping
#   50121 (100 ha, gap 4) is nearer than keeping none (gap 96) or both (gap
#   104), so 50122, the lower-manure intensive cell, is demoted.
# - Argentina (9): LU and grassland unchanged, ratio 1. Cell 179522 carries
#   WHEP grassland but no IMAGE grassland.
# - Brazil (21): zero grazer LU in 2010, so every ratio is undefined and its
#   cells keep the IMAGE class.

.gic_fx_layers <- function() {
  tibble::tribble(
    ~cell_id, ~lon,   ~lat,   ~a_crop_ha, ~a_gr_int_ha, ~a_gr_ext_ha,
    ~manure_int_n_kg, ~manure_ext_n_kg, ~image_class_2010, ~image_region,
    50121L,   40.25,  55.25,  30,         100,          0,
    5000,             NA_real_,         "intensive",       15L,
    50122L,   40.75,  55.25,  10,         100,          0,
    2000,             NA_real_,         "intensive",       15L,
    50123L,   41.25,  55.25,  0,          0,            200,
    NA_real_,         1000,             "extensive",       15L,
    179520L,  -60.25, -34.75, 20,         100,          0,
    3000,             NA_real_,         "intensive",       5L,
    179521L,  -59.75, -34.75, 0,          0,            100,
    NA_real_,         500,              "extensive",       5L,
    179522L,  -59.25, -34.75, 40,         0,            0,
    NA_real_,         NA_real_,         NA_character_,     5L,
    144260L,  -50.25, -10.25, 0,          80,           0,
    2400,             NA_real_,         "intensive",       4L,
    144261L,  -49.75, -10.25, 0,          0,            120,
    NA_real_,         600,              "extensive",       4L
  )
}

.gic_fx_cell_polity <- function() {
  tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~polity_frac,
    40.25,  55.25,  "RUS-2014-2025", 1,
    40.75,  55.25,  "RUS-2014-2025", 1,
    41.25,  55.25,  "RUS-2014-2025", 1,
    -60.25, -34.75, "ARG-1902-2025", 1,
    -59.75, -34.75, "ARG-1902-2025", 1,
    -59.25, -34.75, "ARG-1902-2025", 1,
    -50.25, -10.25, "BRA-1909-2025", 1,
    -49.75, -10.25, "BRA-1909-2025", 1
  )
}

.gic_fx_pasture <- function() {
  cells <- tibble::tribble(
    ~lon,   ~lat,   ~pasture_ha, ~rangeland_ha,
    40.25,  55.25,  60,          40,
    40.75,  55.25,  100,         0,
    41.25,  55.25,  50,          150,
    -60.25, -34.75, 100,         0,
    -59.75, -34.75, 70,          30,
    -59.25, -34.75, 50,          0,
    -50.25, -10.25, 80,          0,
    -49.75, -10.25, 20,          100
  )
  tidyr::expand_grid(cells, year = c(1961L, 1991L, 1992L, 2010L))
}

.gic_fx_stock_lu <- function() {
  tibble::tribble(
    ~year, ~polity_code,     ~item_prod_code, ~unit,   ~value,
    1961L, "F228-1945-1991", 961L,            "LU",    60,
    1991L, "F228-1945-1991", 961L,            "LU",    100,
    1992L, "RUS-1991-2014",  961L,            "LU",    80,
    1961L, "ARG-1902-2025",  961L,            "LU",    100,
    1961L, "BRA-1909-2025",  961L,            "LU",    50,
    2010L, "RUS-1991-2014",  961L,            "LU",    100,
    2010L, "ARG-1902-2025",  961L,            "LU",    100,
    2010L, "BRA-1909-2025",  961L,            "LU",    0,
    # A non-grazer row and a head count, both excluded.
    2010L, "RUS-1991-2014",  1049L,           "LU",    500,
    1961L, "F228-1945-1991", 961L,            "heads", 9999
  )
}

.gic_fx_data <- function() {
  list(
    stock_lu = .gic_fx_stock_lu(),
    gridded_pasture = .gic_fx_pasture(),
    cell_polity = .gic_fx_cell_polity(),
    grassland_layers = .gic_fx_layers()
  )
}

.gic_fx_run <- function(years = c(1961L, 2010L), data = .gic_fx_data()) {
  suppressMessages(
    whep::build_grassland_intensity_classes(years = years, data = data)
  )
}

# The default fixture run, built once per file: seven tests read different
# properties of the very same build (whep#1349). It is a tibble, which R copies
# on modification, so no test can change what another reads. Tests that need a
# different year set or different data still call `.gic_fx_run()` themselves.
.gic_shared_env <- new.env(parent = emptyenv())

.gic_fx_default <- function() {
  if (is.null(.gic_shared_env$out)) {
    .gic_shared_env$out <- .gic_fx_run()
  }
  .gic_shared_env$out
}

.gic_row <- function(out, cell, yr) {
  dplyr::filter(out, .data$cell_id == cell, .data$year == yr)
}

testthat::test_that("the builder returns the documented columns", {
  out <- .gic_fx_default()
  testthat::expect_named(
    out,
    names(whep::build_grassland_intensity_classes(example = TRUE))
  )
  testthat::expect_type(out$cell_id, "integer")
  testthat::expect_type(out$year, "integer")
  testthat::expect_type(out$country_2010, "integer")
  testthat::expect_type(out$image_region, "integer")
})

testthat::test_that("2010 classes equal the IMAGE map", {
  out <- .gic_fx_default() |>
    dplyr::filter(.data$year == 2010L, !is.na(.data$image_class_2010))
  testthat::expect_equal(out$grassland_class, out$image_class_2010)
  ranked <- dplyr::filter(out, .data$country_2010 != 21L)
  testthat::expect_equal(ranked$density_ratio, rep(1, nrow(ranked)))
})

testthat::test_that("a USSR-reported year uses the USSR's density", {
  out <- .gic_fx_default()
  russia <- dplyr::filter(out, .data$country_2010 == 185L, .data$year == 1961L)
  # Russia's own level (0.2 in 1992) moved by the USSR's trend
  # (0.15 / 0.25), over Russia's 2010 density (0.25).
  testthat::expect_equal(russia$density_ratio, rep(0.48, 3))
  testthat::expect_equal(russia$target_share, rep(96 / 400, 3))
  testthat::expect_equal(
    russia$density_basis,
    rep("chained_predecessor_trend", 3)
  )
  russia_2010 <- dplyr::filter(
    out,
    .data$country_2010 == 185L,
    .data$year == 2010L
  )
  testthat::expect_equal(russia_2010$density_basis, rep("own", 3))
})

testthat::test_that("a lower earlier density demotes the lowest-manure cell", {
  out <- .gic_fx_default()
  testthat::expect_equal(
    .gic_row(out, 50121L, 1961L)$grassland_class,
    "intensive"
  )
  testthat::expect_equal(
    .gic_row(out, 50122L, 1961L)$grassland_class,
    "extensive"
  )
  testthat::expect_equal(
    .gic_row(out, 50123L, 1961L)$grassland_class,
    "extensive"
  )
  testthat::expect_equal(
    .gic_row(out, 50122L, 1961L)$method_grassland_split,
    "image2010_density_rank"
  )
})

testthat::test_that("WHEP grassland without IMAGE grassland is extensive", {
  row <- .gic_row(.gic_fx_default(), 179522L, 1961L)
  testthat::expect_equal(row$grassland_class, "extensive")
  testthat::expect_equal(row$method_grassland_split, "no_image_grassland")
  testthat::expect_true(is.na(row$image_class_2010))
  testthat::expect_equal(row$grass_ha_image, 0)
  testthat::expect_equal(row$whep_grass_ha, 50)
  testthat::expect_equal(row$a_crop_ha, 40)
  testthat::expect_true(is.na(row$target_share))
})

testthat::test_that("every in-scope cell appears once per year", {
  out <- .gic_fx_default()
  testthat::expect_equal(nrow(out), 8L * 2L)
  testthat::expect_false(anyDuplicated(out[c("cell_id", "year")]) > 0)
  testthat::expect_setequal(out$cell_id, .gic_fx_layers()$cell_id)
  one_year <- .gic_fx_run(years = 1961L)
  testthat::expect_equal(unique(one_year$year), 1961L)
  testthat::expect_equal(nrow(one_year), 8L)
})

testthat::test_that("a cell with no grassland anywhere is out of scope", {
  data <- .gic_fx_data()
  data$gridded_pasture <- data$gridded_pasture |>
    dplyr::mutate(
      pasture_ha = dplyr::if_else(.data$lon == -59.25, 0, .data$pasture_ha)
    )
  out <- .gic_fx_run(data = data)
  testthat::expect_false(179522L %in% out$cell_id)
})

testthat::test_that("zero 2010 grazing keeps the IMAGE class", {
  out <- .gic_fx_default()
  brazil <- dplyr::filter(out, .data$country_2010 == 21L)
  testthat::expect_true(all(is.na(brazil$density_ratio)))
  testthat::expect_equal(brazil$grassland_class, brazil$image_class_2010)
  testthat::expect_true(
    all(brazil$method_grassland_split == "image2010_fixed_no_density")
  )
  testthat::expect_message(
    whep::build_grassland_intensity_classes(
      years = c(1961L, 2010L),
      data = .gic_fx_data()
    ),
    class = "whep_grassland_no_density"
  )
})

testthat::test_that("an IMAGE cell with no crosswalk country keeps its class", {
  data <- .gic_fx_data()
  data$cell_polity <- dplyr::filter(data$cell_polity, .data$lon != 40.75)
  # Brazil's undefined density informs too; only the crosswalk gap is
  # under test here.
  testthat::expect_message(
    out <- withCallingHandlers(
      whep::build_grassland_intensity_classes(years = 1961L, data = data),
      whep_grassland_no_density = function(m) invokeRestart("muffleMessage")
    ),
    class = "whep_grassland_no_country"
  )
  row <- .gic_row(out, 50122L, 1961L)
  testthat::expect_true(is.na(row$country_2010))
  testthat::expect_equal(row$grassland_class, "intensive")
  testthat::expect_equal(
    row$method_grassland_split,
    "image2010_fixed_no_density"
  )
})

testthat::test_that("a missing year aborts instead of reading as no grazing", {
  data <- .gic_fx_data()
  data$stock_lu <- dplyr::filter(data$stock_lu, .data$year != 1961L)
  testthat::expect_error(
    .gic_fx_run(data = data),
    class = "whep_grassland_year_coverage"
  )
})

testthat::test_that("an all-zero grazer LU table is refused", {
  data <- .gic_fx_data()
  data$stock_lu <- dplyr::mutate(data$stock_lu, value = 0)
  rows <- dplyr::filter(
    data$stock_lu,
    .data$polity_code == "ARG-1902-2025",
    .data$year == 2010L,
    .data$item_prod_code %in% whep:::.grazer_item_codes()
  )
  dens <- whep:::.grazing_density(
    rows,
    tibble::tibble(
      polity_code = "ARG-1902-2025",
      year = 2010L,
      grassland_ha = 250
    )
  )
  expect_supplied_guard(
    # The national LU is the sum of its item rows: 0 = 0 on the vacuous
    # table (zero LU gives no density, so density x area cannot be used).
    identity = isTRUE(all.equal(sum(rows$value), sum(dens$grazing_lu))),
    guard = .gic_fx_run(data = data)
  )
})

testthat::test_that("an all-zero grassland surface is refused", {
  data <- .gic_fx_data()
  data$gridded_pasture <- dplyr::mutate(
    data$gridded_pasture,
    pasture_ha = 0,
    rangeland_ha = 0
  )
  grass <- data$gridded_pasture
  expect_supplied_guard(
    # The national total is the sum of its cells: 0 = 0.
    identity = sum(grass$pasture_ha + grass$rangeland_ha) ==
      sum(grass$pasture_ha) + sum(grass$rangeland_ha),
    guard = .gic_fx_run(data = data)
  )
})

testthat::test_that("all-zero IMAGE grassland layers are refused", {
  data <- .gic_fx_data()
  data$grassland_layers <- dplyr::mutate(
    data$grassland_layers,
    a_gr_int_ha = 0,
    a_gr_ext_ha = 0
  )
  layers <- data$grassland_layers
  expect_supplied_guard(
    # Intensive + extensive = grassland still holds: 0 + 0 = 0.
    identity = all(
      layers$a_gr_int_ha + layers$a_gr_ext_ha ==
        pmax(layers$a_gr_int_ha, layers$a_gr_ext_ha)
    ),
    guard = .gic_fx_run(data = data)
  )
})

testthat::test_that("absent IMAGE manure layers are refused", {
  data <- .gic_fx_data()
  data$grassland_layers <- dplyr::mutate(
    data$grassland_layers,
    manure_int_n_kg = NA_real_,
    manure_ext_n_kg = NA_real_
  )
  testthat::expect_error(
    .gic_fx_run(data = data),
    class = "whep_absent_input"
  )
})

testthat::test_that("grazer rows that match nothing are refused", {
  data <- .gic_fx_data()
  data$stock_lu <- dplyr::mutate(data$stock_lu, item_prod_code = 1049L)
  testthat::expect_error(
    .gic_fx_run(data = data),
    class = "whep_absent_input"
  )
})

testthat::test_that("successors and aggregates reach their reporting polity", {
  grazers <- tibble::tribble(
    ~year, ~polity_code,     ~item_prod_code, ~unit, ~value,
    1961L, "F228-1945-1991", 961L,            "LU",  10,
    1961L, "BLX-1850-1999",  961L,            "LU",  10,
    1961L, "NLD-1830-2025",  961L,            "LU",  10
  )
  polities_present <- c(
    "BEL-1831-2025",
    "EST-1991-2025",
    "LUX-1839-2025",
    "NLD-1830-2025",
    "RUS-2014-2025"
  )
  map <- whep:::.gic_reporting_map(
    polities_present,
    1961L,
    grazers
  )$map |>
    dplyr::arrange(.data$present_polity)
  # Russia and Estonia both walk their predecessor edges directly to the USSR.
  # Belgium and Luxembourg reach Belgium-Luxembourg through the aggregate's
  # successor list in the lineage itself (whep#1298).
  testthat::expect_equal(
    map$polity_code,
    c(
      "BLX-1850-1999",
      "F228-1945-1991",
      "BLX-1850-1999",
      "NLD-1830-2025",
      "F228-1945-1991"
    )
  )
  testthat::expect_equal(
    map$method_polity_lineage,
    c(
      "aggregate",
      "predecessor",
      "aggregate",
      "anchor",
      "predecessor"
    )
  )
})

testthat::test_that("a sibling interval anchored by another polity is refused", {
  map <- tibble::tribble(
    ~present_polity, ~year, ~polity_code,     ~method_polity_lineage,
    "NLD-1830-2025", 1961L, "NLD-1830-2025",  "anchor",
    "BEL-1831-2025", 1961L, "NLD-1830-2025",  "sibling_interval",
    "SRB-2008-2025", 1961L, "F248-1947-1991", "sibling_interval"
  )
  out <- whep:::.gic_drop_sibling_collisions(map)
  testthat::expect_equal(
    out$polity_code,
    c("NLD-1830-2025", NA, "F248-1947-1991")
  )
  testthat::expect_equal(
    out$method_polity_lineage,
    c("anchor", "unresolved", "sibling_interval")
  )
})

testthat::test_that("the example fixture carries the output contract", {
  ex <- whep::build_grassland_intensity_classes(example = TRUE)
  testthat::expect_equal(
    names(ex),
    c(
      "cell_id",
      "lon",
      "lat",
      "year",
      "country_2010",
      "image_region",
      "a_crop_ha",
      "grass_ha_image",
      "whep_grass_ha",
      "image_class_2010",
      "grassland_class",
      "density_ratio",
      "target_share",
      "method_grassland_split",
      "density_basis",
      "method_cell_polity"
    )
  )
  # The fixture is self-consistent: the engine reproduces its classes.
  ranked <- dplyr::filter(ex, !is.na(.data$image_class_2010))
  cells <- ranked |>
    dplyr::distinct(.data$cell_id, .keep_all = TRUE) |>
    dplyr::transmute(
      .data$cell_id,
      .data$country_2010,
      grass_ha = .data$grass_ha_image,
      .data$image_class_2010,
      manure_n_kg_ha = c(40, 30, 50, 20, 10)
    )
  got <- whep:::.classify_grassland_cells(
    cells,
    dplyr::select(ranked, "cell_id", "year", "density_ratio")
  )
  testthat::expect_equal(got$grassland_class, ranked$grassland_class)
  testthat::expect_equal(got$target_share, ranked$target_share)
})

testthat::test_that("unfolded Sudan polities map to predecessor pre-2011 and direct post-2011", {
  # With buckets unfolded (#680), in 2010 SUD-1956-2011 is the pre-2011 Sudan
  # that both SDN-2011-2025 and SSD-2011-2025 descend from; in 2020 each
  # reports directly under its own polity_code.
  grazers <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "SUD-1956-2011", 961L,            "LU",  10,
    2020L, "SDN-2011-2025", 961L,            "LU",  7,
    2020L, "SSD-2011-2025", 961L,            "LU",  3
  )
  map <- whep:::.gic_reporting_map(
    c("SDN-2011-2025", "SSD-2011-2025"),
    c(2010L, 2020L),
    grazers
  )$map |>
    dplyr::arrange(.data$year, .data$present_polity)
  testthat::expect_equal(
    map$method_polity_lineage,
    c("predecessor", "predecessor", "anchor", "anchor")
  )
  testthat::expect_equal(map$polity_code[1:2], rep("SUD-1956-2011", 2))
  testthat::expect_equal(
    map$polity_code[3:4],
    c("SDN-2011-2025", "SSD-2011-2025")
  )
})

testthat::test_that("equidistant donors in a grid row tie to the smaller id", {
  # Donors 0.5 degrees either side of the recipient differ by ~1e-13 km in
  # floating point; the documented rule gives the tie to cell_id 2.
  cells <- tibble::tribble(
    ~cell_id, ~lon,  ~lat,  ~country, ~image_region,
    ~managed_rate, ~extensive_rate,
    1L,       -7.75, 40.25, 10L,      1L,
    NA_real_,      NA_real_,
    2L,       -8.25, 40.25, 10L,      1L,
    20,            NA_real_,
    3L,       -7.25, 40.25, 10L,      1L,
    30,            NA_real_
  )
  row <- whep:::.nearest_class_rate(cells) |>
    dplyr::filter(.data$cell_id == 1L)
  testthat::expect_equal(row$managed_rate, 20)
  testthat::expect_equal(row$managed_method, "nearest_country")
})

# ---- density chaining (maintainer decision 2026-09-24) ----------------------

.gic_chain_ratio <- function(map, density, polity) {
  code_density <- whep:::.gic_code_density(map, density)
  cells <- tibble::tibble(cell_id = 1L, polity_2010 = polity)
  list(
    density = code_density,
    ratio = whep:::.gic_cell_ratios(cells, code_density, 1961L)
  )
}

testthat::test_that("a successor keeps its level and borrows the trend", {
  # Kazakhstan-like: the USSR at 0.3 (1961) and 0.25 (1991); Kazakhstan on
  # its own at 0.04 (1992) and 0.045 (2010).
  map <- tibble::tribble(
    ~present_polity, ~year, ~polity_code,     ~method_polity_lineage,
    "KAZ-1991-2025", 1961L, "F228-1945-1991", "predecessor",
    "KAZ-1991-2025", 1991L, "F228-1945-1991", "predecessor",
    "KAZ-1991-2025", 1992L, "KAZ-1991-2025",  "anchor",
    "KAZ-1991-2025", 2010L, "KAZ-1991-2025",  "anchor"
  )
  density <- tibble::tribble(
    ~polity_code,     ~year, ~grazing_density,
    "F228-1945-1991", 1961L, 0.3,
    "F228-1945-1991", 1991L, 0.25,
    "KAZ-1991-2025",  1992L, 0.04,
    "KAZ-1991-2025",  2010L, 0.045
  )
  got <- .gic_chain_ratio(map, density, "KAZ-1991-2025")
  d <- dplyr::arrange(got$density, .data$year)
  testthat::expect_equal(d$code_density, c(0.048, 0.04, 0.04, 0.045))
  testthat::expect_equal(
    d$density_basis,
    c(rep("chained_predecessor_trend", 2), "own", "own")
  )
  testthat::expect_equal(got$ratio$density_ratio, 0.048 / 0.045)
  testthat::expect_equal(got$ratio$density_basis, "chained_predecessor_trend")
})

testthat::test_that("a two-link chain is linked from the present back", {
  # Serbia: Yugoslavia (1961, 1990), then Serbia and Montenegro (1995,
  # 2005), then Serbia on its own (2006, 2010). The newer link first:
  # D(1995) = 1.2 * 0.8 / 1.0 = 0.96, D(2005) = 1.2; then the older link
  # onto it: D(1961) = 0.96 * 1.2 / 1.0 = 1.152, D(1990) = 0.96.
  map <- tibble::tribble(
    ~present_polity, ~year, ~polity_code,     ~method_polity_lineage,
    "SRB-2008-2025", 1961L, "F248-1947-1991", "sibling_interval",
    "SRB-2008-2025", 1990L, "F248-1947-1991", "sibling_interval",
    "SRB-2008-2025", 1995L, "SCG-1992-2006",  "predecessor",
    "SRB-2008-2025", 2005L, "SCG-1992-2006",  "predecessor",
    "SRB-2008-2025", 2006L, "SRB-2006-2008",  "anchor",
    "SRB-2008-2025", 2010L, "SRB-2008-2025",  "anchor"
  )
  density <- tibble::tribble(
    ~polity_code,     ~year, ~grazing_density,
    "F248-1947-1991", 1961L, 1.2,
    "F248-1947-1991", 1990L, 1.0,
    "SCG-1992-2006",  1995L, 0.8,
    "SCG-1992-2006",  2005L, 1.0,
    "SRB-2006-2008",  2006L, 1.2,
    "SRB-2008-2025",  2010L, 1.5
  )
  got <- .gic_chain_ratio(map, density, "SRB-2008-2025")
  d <- dplyr::arrange(got$density, .data$year)
  testthat::expect_equal(
    d$code_density,
    c(1.152, 0.96, 0.96, 1.2, 1.2, 1.5)
  )
  testthat::expect_equal(
    d$density_basis,
    c(rep("chained_predecessor_trend", 4), "own", "own")
  )
  testthat::expect_equal(got$ratio$density_ratio, 1.152 / 1.5)
})

testthat::test_that("an undefined link leaves the chained density NA", {
  map <- tibble::tribble(
    ~present_polity, ~year, ~polity_code,     ~method_polity_lineage,
    "KAZ-1991-2025", 1961L, "F228-1945-1991", "predecessor",
    "KAZ-1991-2025", 1991L, "F228-1945-1991", "predecessor",
    "KAZ-1991-2025", 1992L, "KAZ-1991-2025",  "anchor",
    "KAZ-1991-2025", 2010L, "KAZ-1991-2025",  "anchor"
  )
  no_pred <- tibble::tribble(
    ~polity_code,     ~year, ~grazing_density,
    "F228-1945-1991", 1961L, NA_real_,
    "F228-1945-1991", 1991L, NA_real_,
    "KAZ-1991-2025",  1992L, 0.04,
    "KAZ-1991-2025",  2010L, 0.045
  )
  got <- .gic_chain_ratio(map, no_pred, "KAZ-1991-2025")
  testthat::expect_true(is.na(got$ratio$density_ratio))
  testthat::expect_equal(got$ratio$density_basis, "chained_predecessor_trend")

  # No later year with an own density: t0 is undefined.
  no_own <- dplyr::mutate(
    no_pred,
    grazing_density = c(0.3, 0.25, NA, NA)
  )
  got <- .gic_chain_ratio(map, no_own, "KAZ-1991-2025")
  testthat::expect_true(all(is.na(got$density$code_density)))
  testthat::expect_true(is.na(got$ratio$density_ratio))
})

testthat::test_that("a shared bucket keeps the bucket density", {
  # Sudan: the pre-2011 Sudan in 2010, folded into bucket F206-2011-2025 from
  # 2012. The bucket years are not chained; 2010 is chained onto the bucket's
  # first year: 0.7 * 0.6 / 0.65.
  map <- tibble::tribble(
    ~present_polity, ~year, ~polity_code,     ~method_polity_lineage,
    "SDN-2011-2025", 2010L, "SUD-1956-2011",  "predecessor",
    "SDN-2011-2025", 2011L, "SUD-1956-2011",  "predecessor",
    "SDN-2011-2025", 2012L, "F206-2011-2025", "bucket_fold",
    "SDN-2011-2025", 2020L, "F206-2011-2025", "bucket_fold"
  )
  density <- tibble::tribble(
    ~polity_code,     ~year, ~grazing_density,
    "SUD-1956-2011",  2010L, 0.6,
    "SUD-1956-2011",  2011L, 0.65,
    "F206-2011-2025", 2012L, 0.7,
    "F206-2011-2025", 2020L, 0.9
  )
  d <- whep:::.gic_code_density(map, density) |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(
    d$code_density,
    c(0.7 * 0.6 / 0.65, 0.7, 0.7, 0.9)
  )
  testthat::expect_equal(
    d$density_basis,
    c(rep("chained_predecessor_trend", 2), "bucket", "bucket")
  )
})

# ---- Cell support (issue #1297) ---------------------------------------------

# A polycell support covering every fixture cell. The year-invariant crosswalk
# below lacks cell (40.75, 55.25), as the pinned crosswalk lacks the coastal
# cells outside the LPJmL grid; the support still has it.
.gic_fx_support <- function() {
  .gic_fx_cell_polity() |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      area_code = dplyr::case_match(
        .data$polity_code,
        "RUS-2014-2025" ~ 185L,
        "ARG-1902-2025" ~ 9L,
        "BRA-1909-2025" ~ 21L
      ),
      start_year = 1800L,
      end_year = 2026L,
      cell_area_ha = 2e5,
      polity_area_ha = 2e5,
      land_area_ha = 2e5
    )
}

.gic_fx_support_run <- function(...) {
  data <- .gic_fx_data()
  data$cell_polity <- NULL
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) .gic_fx_support(),
    .read_cell_polity_fraction = function(...) {
      dplyr::filter(.gic_fx_cell_polity(), .data$lon != 40.75)
    }
  )
  suppressMessages(
    whep::build_grassland_intensity_classes(years = 1961L, data = data, ...)
  )
}

testthat::test_that("the default support gives an off-grid cell a country", {
  out <- .gic_fx_support_run()
  row <- .gic_row(out, 50122L, 1961L)
  testthat::expect_equal(row$country_2010, 185L)
  testthat::expect_equal(row$method_grassland_split, "image2010_density_rank")
  testthat::expect_equal(unique(out$method_cell_polity), "year_aware")
})

testthat::test_that("the constant crosswalk stays selectable", {
  out <- .gic_fx_support_run(cell_support = "constant")
  row <- .gic_row(out, 50122L, 1961L)
  testthat::expect_true(is.na(row$country_2010))
  testthat::expect_equal(
    row$method_grassland_split,
    "image2010_fixed_no_density"
  )
  testthat::expect_equal(unique(out$method_cell_polity), "constant")
})

testthat::test_that("an injected crosswalk is stamped as supplied", {
  testthat::expect_equal(
    unique(.gic_fx_default()$method_cell_polity),
    "supplied"
  )
})

testthat::test_that("an unknown cell support is refused", {
  testthat::expect_error(
    whep::build_grassland_intensity_classes(
      years = 2010L,
      data = .gic_fx_data(),
      cell_support = "pin"
    ),
    class = "rlang_error"
  )
})

# ---- Native polity_code inputs and exact parity (Policy 11, #1674) ----------

testthat::test_that("build_grassland_intensity_classes() runs natively on polity_code and guards missing keys", {
  native <- .gic_fx_default()

  # Boundary-1 legacy cell_polity (e.g. build_cell_polity() area_code output)
  # resolves to identical results.
  leg_cell <- .gic_fx_cell_polity() |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      area_code = dplyr::case_match(
        .data$polity_code,
        "RUS-2014-2025" ~ 185L,
        "ARG-1902-2025" ~ 9L,
        "BRA-1909-2025" ~ 21L
      ),
      polity_frac = .data$polity_frac
    )
  leg_data <- .gic_fx_data()
  leg_data$cell_polity <- leg_cell
  from_legacy <- .gic_fx_run(years = c(1961L, 2010L), data = leg_data)
  testthat::expect_identical(from_legacy, native)

  # Missing territorial key aborts cleanly on stock_lu or cell_polity.
  pol_data <- .gic_fx_data()
  bad_stock <- pol_data
  bad_stock$stock_lu <- dplyr::select(pol_data$stock_lu, -"polity_code")
  testthat::expect_error(
    .gic_fx_run(data = bad_stock),
    class = "whep_grassland_input"
  )
  bad_cp <- pol_data
  bad_cp$cell_polity <- dplyr::select(pol_data$cell_polity, -"polity_code")
  testthat::expect_error(
    .gic_fx_run(data = bad_cp),
    class = "whep_grassland_input"
  )
})

testthat::test_that(".nearest_class_rate matches brute-force haversine on grid ties and antimeridian", {
  # Build a 5x5 grid plus an antimeridian pair with deliberate equidistant ties.
  grid_cells <- tidyr::expand_grid(
    lon = c(-179.75, 179.75, 0.25, 0.75, 1.25),
    lat = c(10.25, 10.75, 11.25)
  ) |>
    dplyr::mutate(
      cell_id = seq_len(dplyr::n()) * 10L,
      country = dplyr::if_else(.data$lon < 0 | .data$lon > 170, 1L, 2L),
      image_region = 1L,
      managed_rate = dplyr::case_when(
        .data$cell_id %in% c(10L, 40L, 80L, 120L, 140L) ~ .data$cell_id * 0.5,
        .default = NA_real_
      ),
      extensive_rate = dplyr::case_when(
        .data$country == 2L & .data$cell_id %in% c(70L, 130L) ~
          .data$cell_id * 0.25,
        .default = NA_real_
      )
    )
  out <- whep:::.nearest_class_rate(grid_cells)

  # Brute-force reference using .haversine_km_matrix() directly.
  ref_one <- function(df, rate_col) {
    df <- dplyr::arrange(df, .data$cell_id)
    own <- df[is.finite(df[[rate_col]]), ]
    rate_out <- df[[rate_col]]
    meth_out <- ifelse(is.finite(rate_out), "archive", "none")
    for (i in which(!is.finite(rate_out))) {
      cand <- own[!is.na(own$country) & own$country == df$country[[i]], ]
      lbl <- "nearest_country"
      if (nrow(cand) == 0L) {
        cand <- own[
          !is.na(own$image_region) & own$image_region == df$image_region[[i]],
        ]
        lbl <- "nearest_region"
      }
      if (nrow(cand) > 0L) {
        d <- round(
          whep:::.haversine_km_matrix(
            df$lon[[i]],
            df$lat[[i]],
            cand$lon,
            cand$lat
          ),
          6
        )
        rate_out[[i]] <- cand[[rate_col]][[which.min(d)]]
        meth_out[[i]] <- lbl
      }
    }
    list(rate = rate_out, method = meth_out)
  }
  ref_m <- ref_one(grid_cells, "managed_rate")
  ref_e <- ref_one(grid_cells, "extensive_rate")

  testthat::expect_identical(out$managed_rate, ref_m$rate)
  testthat::expect_identical(out$managed_method, ref_m$method)
  testthat::expect_identical(out$extensive_rate, ref_e$rate)
  testthat::expect_identical(out$extensive_method, ref_e$method)

  # .classify_grassland_cells() must never mutate caller inputs in place.
  cells_in <- tibble::tibble(
    cell_id = c(20L, 10L),
    country_2010 = c("B", "A"),
    grass_ha = c(50, 100),
    image_class_2010 = c("extensive", "intensive"),
    manure_n_kg_ha = c(5, 20)
  )
  cells_orig <- data.table::copy(cells_in)
  ratios_in <- tibble::tibble(
    cell_id = c(20L, 10L),
    year = c(2010L, 2010L),
    density_ratio = c(1, 1)
  )
  whep:::.classify_grassland_cells(cells_in, ratios_in)
  testthat::expect_identical(cells_in, cells_orig)

  # Empty input returns an empty typed tibble without error.
  empty_out <- whep:::.nearest_class_rate(grid_cells[0L, ])
  testthat::expect_equal(nrow(empty_out), 0L)
  testthat::expect_identical(
    names(empty_out),
    c(
      "cell_id",
      "managed_rate",
      "managed_method",
      "extensive_rate",
      "extensive_method"
    )
  )
})

# ---- Expanded offline invariants and edge cases -----------------------------

testthat::test_that(".classify_grassland_cells satisfies monotonicity, area conservation, and idempotency", {
  cells <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    10L,      1L,            12,        "intensive",       60,
    20L,      1L,            18,        "intensive",       35,
    30L,      1L,            10,        "intensive",       15,
    40L,      1L,            25,        "extensive",       20,
    50L,      1L,            35,        "extensive",       5
  )
  ratio_grid <- c(0, 0.25, 0.5, 0.75, 1, 1.5, 2, 5)
  ratios <- purrr::map2_dfr(
    seq_along(ratio_grid),
    ratio_grid,
    function(k, r) {
      tibble::tibble(
        cell_id = cells$cell_id,
        year = 1990L + k,
        density_ratio = r
      )
    }
  )

  out <- whep:::.classify_grassland_cells(cells, ratios)
  by_yr <- out |>
    dplyr::left_join(
      dplyr::select(cells, "cell_id", "grass_ha"),
      by = "cell_id"
    ) |>
    dplyr::summarise(
      target_share = unique(.data$target_share),
      int_ha = sum(.data$grass_ha[.data$grassland_class == "intensive"]),
      ext_ha = sum(.data$grass_ha[.data$grassland_class == "extensive"]),
      tot_ha = sum(.data$grass_ha),
      .by = "year"
    ) |>
    dplyr::arrange(.data$year)

  # Total area is strictly conserved and target_share stays within [0, 1].
  testthat::expect_equal(by_yr$int_ha + by_yr$ext_ha, by_yr$tot_ha)
  testthat::expect_true(all(by_yr$tot_ha == sum(cells$grass_ha)))
  testthat::expect_true(all(by_yr$target_share >= 0 & by_yr$target_share <= 1))
  # Target share and realized intensive area are monotonically non-decreasing.
  testthat::expect_true(all(diff(by_yr$target_share) >= 0))
  testthat::expect_true(all(diff(by_yr$int_ha) >= 0))
  testthat::expect_equal(by_yr$int_ha[[1L]], 0)
  testthat::expect_equal(by_yr$int_ha[[nrow(by_yr)]], sum(cells$grass_ha))

  # Order-invariance: reversing both inputs gives identical sorted output.
  rev_out <- whep:::.classify_grassland_cells(
    cells[rev(seq_len(nrow(cells))), ],
    ratios[rev(seq_len(nrow(ratios))), ]
  )
  testthat::expect_identical(rev_out, out)

  # Idempotency at ratio = 1: re-classifying classified classes stays fixed.
  yr_half <- dplyr::filter(out, .data$year == 1993L)
  re_cells <- cells |>
    dplyr::left_join(
      dplyr::select(yr_half, "cell_id", new_cls = "grassland_class"),
      by = "cell_id"
    ) |>
    dplyr::mutate(image_class_2010 = .data$new_cls) |>
    dplyr::select(-"new_cls")
  re_out <- whep:::.classify_grassland_cells(
    re_cells,
    .gi_ratios(re_cells, 1, years = 2000L)
  )
  testthat::expect_identical(re_out$grassland_class, re_cells$image_class_2010)
})

testthat::test_that(".classify_grassland_cells handles single-cell, all-intensive, 0-row ratios, and data.table", {
  # Single intensive cell exercises n == 1L path in .reclassify_ranked().
  one_int <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           20,        "intensive",       15
  )
  # Demotion tie at 0.5 keeps the single intensive cell; < 0.5 demotes it.
  r_one <- tibble::tribble(
    ~cell_id, ~year, ~density_ratio,
    1L,       1990L, 0,
    1L,       1991L, 0.49,
    1L,       1992L, 0.5,
    1L,       1993L, 1,
    1L,       1994L, 2
  )
  out_one <- whep:::.classify_grassland_cells(one_int, r_one)
  testthat::expect_equal(
    out_one$grassland_class,
    c("extensive", "extensive", "intensive", "intensive", "intensive")
  )
  testthat::expect_equal(out_one$target_share, c(0, 0.49, 0.5, 1, 1))

  # All-intensive multi-cell country clamps at 1 for ratio > 1.
  all_int <- tibble::tribble(
    ~cell_id, ~country_2010, ~grass_ha, ~image_class_2010, ~manure_n_kg_ha,
    1L,       10L,           10,        "intensive",       40,
    2L,       10L,           10,        "intensive",       10
  )
  out_hi <- whep:::.classify_grassland_cells(all_int, .gi_ratios(all_int, 3))
  testthat::expect_equal(out_hi$grassland_class, c("intensive", "intensive"))
  testthat::expect_equal(out_hi$target_share, c(1, 1))

  # 0-row ratios returns an empty typed tibble without error.
  empty_ratios <- tibble::tibble(
    cell_id = integer(),
    year = integer(),
    density_ratio = double()
  )
  empty_out <- whep:::.classify_grassland_cells(all_int, empty_ratios)
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_named(
    empty_out,
    c(
      "cell_id",
      "year",
      "country_2010",
      "image_class_2010",
      "grassland_class",
      "density_ratio",
      "target_share",
      "method_grassland_split"
    )
  )

  # data.table inputs are not mutated and output has no .internal.selfref.
  cells_dt <- data.table::as.data.table(all_int)
  ratios_dt <- data.table::as.data.table(.gi_ratios(all_int, 0.4))
  snap_c <- serialize(cells_dt, NULL)
  snap_r <- serialize(ratios_dt, NULL)
  out_dt <- whep:::.classify_grassland_cells(cells_dt, ratios_dt)
  testthat::expect_identical(serialize(cells_dt, NULL), snap_c)
  testthat::expect_identical(serialize(ratios_dt, NULL), snap_r)
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))

  # Additional invalid-input branches: 0-row cells, NA keys, Inf, negative manure.
  testthat::expect_error(
    whep:::.classify_grassland_cells(all_int[0L, ], empty_ratios),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    whep:::.classify_grassland_cells(
      dplyr::mutate(all_int, manure_n_kg_ha = c(40, -1)),
      .gi_ratios(all_int, 1)
    ),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    whep:::.classify_grassland_cells(
      dplyr::mutate(all_int, grass_ha = c(10, Inf)),
      .gi_ratios(all_int, 1)
    ),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    whep:::.classify_grassland_cells(
      dplyr::mutate(all_int, country_2010 = c(10L, NA_integer_)),
      .gi_ratios(all_int, 1)
    ),
    class = "whep_grassland_input"
  )
  testthat::expect_error(
    whep:::.classify_grassland_cells(
      all_int,
      tibble::tibble(
        cell_id = c(1L, 2L),
        year = c(2000L, NA_integer_),
        density_ratio = c(1, 1)
      )
    ),
    class = "whep_grassland_input"
  )
})

testthat::test_that(".grazing_density preserves NA propagation, non-positivity guards, empty and DT inputs", {
  # Partial NA in grazer rows propagates NA (no silent na.rm = TRUE).
  stock_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "ARG-1902-2025", 961L,            "LU",  40,
    2010L, "ARG-1902-2025", 976L,            "LU",  NA_real_,
    2010L, "BRA-1909-2025", 961L,            "LU",  -5,
    2010L, "ESP-1800-2025", 961L,            "LU",  30,
    2010L, "FRA-1919-2025", 961L,            "LU",  25
  )
  grass_mix <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "ARG-1902-2025", 2010L, 100,
    "BRA-1909-2025", 2010L, 100,
    "ESP-1800-2025", 2010L, -10
  )

  out <- whep:::.grazing_density(stock_mix, grass_mix)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(nrow(out), 4L)
  testthat::expect_true(all(is.na(out$grazing_density)))
  arg_row <- dplyr::filter(out, .data$polity_code == "ARG-1902-2025")
  testthat::expect_true(is.na(arg_row$grazing_lu))
  fra_row <- dplyr::filter(out, .data$polity_code == "FRA-1919-2025")
  testthat::expect_equal(fra_row$grazing_lu, 25)
  testthat::expect_true(is.na(fra_row$grassland_ha))

  # Conservation identity: density * grassland_ha == grazing_lu when defined.
  stock_ok <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "ARG-1902-2025", 961L,            "LU",  75,
    2010L, "BRA-1909-2025", 976L,            "LU",  120
  )
  grass_ok <- tibble::tribble(
    ~polity_code,    ~year, ~grassland_ha,
    "ARG-1902-2025", 2010L, 300,
    "BRA-1909-2025", 2010L, 400
  )
  ok_dt_s <- data.table::as.data.table(stock_ok)
  ok_dt_g <- data.table::as.data.table(grass_ok)
  snap_s <- serialize(ok_dt_s, NULL)
  snap_g <- serialize(ok_dt_g, NULL)
  out_ok <- whep:::.grazing_density(ok_dt_s, ok_dt_g)
  testthat::expect_identical(serialize(ok_dt_s, NULL), snap_s)
  testthat::expect_identical(serialize(ok_dt_g, NULL), snap_g)
  testthat::expect_s3_class(out_ok, "data.frame")
  testthat::expect_false(data.table::is.data.table(out_ok))
  testthat::expect_null(attr(out_ok, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(
    out_ok$grazing_density * out_ok$grassland_ha,
    out_ok$grazing_lu
  )
  testthat::expect_true(all(out_ok$grazing_density > 0))

  # 0-row inputs return typed 0-row tibble; missing columns abort.
  empty_gd <- whep:::.grazing_density(stock_ok[0L, ], grass_ok[0L, ])
  testthat::expect_identical(nrow(empty_gd), 0L)
  testthat::expect_named(
    empty_gd,
    c("polity_code", "year", "grazing_lu", "grassland_ha", "grazing_density")
  )
  testthat::expect_error(
    whep:::.grazing_density(dplyr::select(stock_ok, -"unit"), grass_ok),
    "unit"
  )
  testthat::expect_error(
    whep:::.grazing_density(stock_ok, dplyr::select(grass_ok, -"grassland_ha")),
    "grassland_ha"
  )
})

testthat::test_that(".haversine_km_matrix and .nearest_class_rate uphold metric invariants and idempotency", {
  # Metric invariants: zero diagonal, symmetry, triangle inequality, antipodes.
  lons <- c(0, 10, -179.5, 180, 45)
  lats <- c(0, 20, 0, 0, 90)
  d_mat <- whep:::.haversine_km_matrix(lons, lats, lons, lats)
  testthat::expect_equal(dim(d_mat), c(5L, 5L))
  testthat::expect_equal(diag(d_mat), rep(0, 5L), tolerance = 1e-12)
  testthat::expect_equal(d_mat, t(d_mat), tolerance = 1e-12)
  testthat::expect_true(all(d_mat >= 0))
  # Antipodes (0, 0) to (180, 0) equal pi * 6371 km.
  testthat::expect_equal(d_mat[1L, 4L], pi * 6371, tolerance = 1e-8)
  # Triangle inequality across sample triples.
  testthat::expect_lte(d_mat[1L, 3L], d_mat[1L, 2L] + d_mat[2L, 3L] + 1e-9)
  testthat::expect_lte(d_mat[2L, 5L], d_mat[2L, 1L] + d_mat[1L, 5L] + 1e-9)

  # Non-finite rates (Inf, -Inf, NaN) are treated as absent and filled from donor.
  cells <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region, ~managed_rate, ~extensive_rate,
    1L,       0,    0,    10L,      1L,            Inf,           NaN,
    2L,       1,    0,    10L,      1L,            -Inf,          12,
    3L,       2,    0,    10L,      1L,            33,            NA_real_,
    4L,       3,    0,    20L,      1L,            NA_real_,      NA_real_
  )
  cells_dt <- data.table::as.data.table(cells)
  snap <- serialize(cells_dt, NULL)
  out1 <- whep:::.nearest_class_rate(cells_dt)
  testthat::expect_identical(serialize(cells_dt, NULL), snap)
  testthat::expect_s3_class(out1, "tbl_df")
  testthat::expect_null(attr(out1, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(out1$managed_rate, c(33, 33, 33, 33))
  testthat::expect_equal(
    out1$managed_method,
    c("nearest_country", "nearest_country", "archive", "nearest_region")
  )
  testthat::expect_equal(out1$extensive_rate, c(12, 12, 12, 12))
  testthat::expect_equal(
    out1$extensive_method,
    c("nearest_country", "archive", "nearest_country", "nearest_region")
  )

  # Idempotency: re-running on filled rates keeps values and stamps "archive".
  re_in <- cells |>
    dplyr::mutate(
      managed_rate = out1$managed_rate,
      extensive_rate = out1$extensive_rate
    )
  out2 <- whep:::.nearest_class_rate(re_in)
  testthat::expect_identical(out2$managed_rate, out1$managed_rate)
  testthat::expect_identical(out2$extensive_rate, out1$extensive_rate)
  testthat::expect_true(all(out2$managed_method == "archive"))
  testthat::expect_true(all(out2$extensive_method == "archive"))

  # Missing required column aborts.
  testthat::expect_error(
    whep:::.nearest_class_rate(dplyr::select(cells, -"extensive_rate")),
    "extensive_rate"
  )
})

testthat::test_that("build_grassland_intensity_classes runs with mocked external readers and validates inputs", {
  cap <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    .gic_read_archive = function() .gic_fx_layers(),
    .gic_read_gridded_pasture = function() .gic_fx_pasture(),
    get_primary_production = function(years) {
      cap$years <- years
      .gic_fx_stock_lu()
    },
    read_polycell_support = function(...) .gic_fx_support()
  )

  out_mock <- suppressMessages(
    whep::build_grassland_intensity_classes(years = c(2010L, 1961L, 2010L))
  )
  testthat::expect_equal(cap$years, seq.int(1961L, 2010L))
  testthat::expect_equal(unique(out_mock$method_cell_polity), "year_aware")
  testthat::expect_equal(
    dplyr::select(out_mock, -"method_cell_polity"),
    dplyr::select(.gic_fx_default(), -"method_cell_polity")
  )

  # Output invariants across every row.
  testthat::expect_true(all(
    out_mock$grassland_class %in% c("intensive", "extensive")
  ))
  testthat::expect_true(all(
    out_mock$method_grassland_split %in%
      c(
        "image2010_density_rank",
        "image2010_fixed_no_density",
        "no_image_grassland"
      )
  ))
  is_ranked <- out_mock$method_grassland_split == "image2010_density_rank"
  testthat::expect_true(all(!is.na(out_mock$target_share[is_ranked])))
  testthat::expect_true(all(
    out_mock$target_share[is_ranked] >= 0 &
      out_mock$target_share[is_ranked] <= 1
  ))
  testthat::expect_true(all(is.na(out_mock$target_share[!is_ranked])))
  testthat::expect_true(all(out_mock$whep_grass_ha >= 0))
  testthat::expect_true(all(out_mock$grass_ha_image >= 0))
  testthat::expect_true(all(out_mock$a_crop_ha >= 0))

  # Invalid years abort with whep_grassland_input.
  for (bad_y in list(
    integer(),
    2010.5,
    "2010",
    NA_real_,
    TRUE,
    c(2010L, NA_integer_)
  )) {
    testthat::expect_error(
      whep::build_grassland_intensity_classes(
        years = bad_y,
        data = .gic_fx_data()
      ),
      class = "whep_grassland_input"
    )
  }

  # Missing pasture year, duplicate layer/pasture keys, and missing LU unit abort.
  d_miss_p <- .gic_fx_data()
  d_miss_p$gridded_pasture <- dplyr::filter(
    d_miss_p$gridded_pasture,
    .data$year != 1961L
  )
  testthat::expect_error(
    .gic_fx_run(data = d_miss_p),
    class = "whep_grassland_year_coverage"
  )

  d_dup_l <- .gic_fx_data()
  d_dup_l$grassland_layers <- dplyr::bind_rows(
    d_dup_l$grassland_layers,
    d_dup_l$grassland_layers[1L, ]
  )
  testthat::expect_error(
    .gic_fx_run(data = d_dup_l),
    class = "whep_grassland_input"
  )

  d_dup_p <- .gic_fx_data()
  d_dup_p$gridded_pasture <- dplyr::bind_rows(
    d_dup_p$gridded_pasture,
    d_dup_p$gridded_pasture[1L, ]
  )
  testthat::expect_error(
    .gic_fx_run(data = d_dup_p),
    class = "whep_grassland_input"
  )

  d_no_lu <- .gic_fx_data()
  d_no_lu$stock_lu <- dplyr::mutate(d_no_lu$stock_lu, unit = "heads")
  testthat::expect_error(
    .gic_fx_run(data = d_no_lu),
    class = "whep_absent_input"
  )
})

testthat::test_that("build_grassland_intensity_classes conserves split polity_frac, handles outside-archive cells and data.table", {
  # Cell (40.25, 55.25) is split 50/50 between ARG and BRA: tie breaks to
  # alphabetically smallest polity_code ("ARG-1902-2025" -> country 9L), while
  # both polities receive 50% of its grassland in their national denominators.
  layers <- tibble::tribble(
    ~cell_id, ~lon,   ~lat,   ~a_crop_ha, ~a_gr_int_ha, ~a_gr_ext_ha,
    ~manure_int_n_kg, ~manure_ext_n_kg, ~image_class_2010, ~image_region,
    50121L,   40.25,  55.25,  10,         100,          0,
    5000,             NA_real_,         "intensive",       15L,
    50123L,   41.25,  55.25,  0,          0,            100,
    NA_real_,         1000,             "extensive",       15L
  )
  cell_pol <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~polity_frac,
    40.25,  55.25,  "BRA-1909-2025", 0.5,
    40.25,  55.25,  "ARG-1902-2025", 0.5,
    41.25,  55.25,  "BRA-1909-2025", 1,
    -59.25, -34.75, "ARG-1902-2025", 1
  )
  # Third cell (-59.25, -34.75) exists ONLY in gridded_pasture (outside archive).
  pasture <- tibble::tribble(
    ~lon,   ~lat,   ~year, ~pasture_ha, ~rangeland_ha,
    40.25,  55.25,  2010L, 100,         100,
    41.25,  55.25,  2010L, 100,         0,
    -59.25, -34.75, 2010L, 50,          50,
    40.25,  55.25,  2015L, 100,         100,
    41.25,  55.25,  2015L, 100,         0,
    -59.25, -34.75, 2015L, 50,          50
  )
  stock <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "ARG-1902-2025", 961L,            "LU",  200,
    2010L, "BRA-1909-2025", 961L,            "LU",  200,
    2015L, "ARG-1902-2025", 961L,            "LU",  50,
    2015L, "BRA-1909-2025", 961L,            "LU",  400
  )

  # Check exact grassland area conservation across polities in .gic_polity_grassland.
  inputs <- whep:::.gic_inputs(
    list(
      stock_lu = stock,
      gridded_pasture = pasture,
      cell_polity = cell_pol,
      grassland_layers = layers
    ),
    c(2010L, 2015L),
    "year_aware"
  )
  lin <- whep:::.gic_reporting_map(
    sort(unique(inputs$cell_polity$polity_code)),
    c(2010L, 2015L),
    inputs$grazers
  )
  pg <- whep:::.gic_polity_grassland(inputs, lin$map) |>
    dplyr::filter(.data$year == 2010L) |>
    dplyr::arrange(.data$polity_code)
  # Both Argentina and Brazil receive 200 ha (400 ha total).
  testthat::expect_equal(pg$grassland_ha, c(200, 200))
  testthat::expect_equal(
    sum(pg$grassland_ha),
    sum(dplyr::filter(inputs$pasture, .data$year == 2010L)$whep_grass_ha)
  )

  # Run full builder with data.table inputs and request only post-2010 year 2015L.
  dt_in <- list(
    stock_lu = data.table::as.data.table(stock),
    gridded_pasture = data.table::as.data.table(pasture),
    cell_polity = data.table::as.data.table(cell_pol),
    grassland_layers = data.table::as.data.table(layers)
  )
  snaps <- lapply(dt_in, serialize, NULL)
  out_15 <- whep::build_grassland_intensity_classes(years = 2015L, data = dt_in)
  testthat::expect_true(all(mapply(
    identical,
    lapply(dt_in, serialize, NULL),
    snaps
  )))
  testthat::expect_s3_class(out_15, "tbl_df")
  testthat::expect_null(attr(out_15, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(unique(out_15$year), 2015L)
  testthat::expect_equal(nrow(out_15), 3L)

  # Split cell picks smallest polity code (ARG = 9L); ratio = 50 / 200 = 0.25 -> demoted.
  split_row <- dplyr::filter(out_15, .data$cell_id == 50121L)
  testthat::expect_equal(split_row$country_2010, 9L)
  testthat::expect_equal(split_row$density_ratio, 0.25)
  testthat::expect_equal(split_row$grassland_class, "extensive")

  # Outside-archive WHEP grassland cell gets structural zeros and extensive class.
  out_row <- dplyr::filter(out_15, is.na(.data$image_class_2010))
  testthat::expect_equal(nrow(out_row), 1L)
  testthat::expect_equal(out_row$a_crop_ha, 0)
  testthat::expect_equal(out_row$grass_ha_image, 0)
  testthat::expect_equal(out_row$whep_grass_ha, 100)
  testthat::expect_true(is.na(out_row$image_region))
  testthat::expect_equal(out_row$grassland_class, "extensive")
  testthat::expect_equal(out_row$method_grassland_split, "no_image_grassland")

  # All-stateless IMAGE cells skip .gic_rank() cleanly and preserve IMAGE classes.
  cp_miss <- tibble::tibble(
    lon = -59.25,
    lat = -34.75,
    polity_code = "ARG-1902-2025",
    polity_frac = 1
  )
  out_sl <- suppressMessages(whep::build_grassland_intensity_classes(
    years = 2010L,
    data = list(
      stock_lu = stock,
      gridded_pasture = pasture,
      cell_polity = cp_miss,
      grassland_layers = layers
    )
  ))
  img_sl <- dplyr::filter(out_sl, !is.na(.data$image_class_2010))
  testthat::expect_equal(img_sl$grassland_class, img_sl$image_class_2010)
  testthat::expect_true(all(
    img_sl$method_grassland_split == "image2010_fixed_no_density"
  ))
})

testthat::test_that(".gic_code_density, .gic_polity_grassland, and .gic_inform_unresolved handle empty and unresolved cases", {
  empty_map <- tibble::tibble(
    present_polity = character(),
    year = integer(),
    polity_code = character(),
    method_polity_lineage = character()
  )
  empty_den <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    grazing_density = double()
  )
  cd_empty <- whep:::.gic_code_density(empty_map, empty_den)
  testthat::expect_identical(nrow(cd_empty), 0L)
  testthat::expect_named(
    cd_empty,
    c("present_polity", "year", "code_density", "density_basis")
  )

  # Single-row map with unresolved polity -> NA density and NA basis.
  one_map <- tibble::tibble(
    present_polity = "ARG-1902-2025",
    year = 2010L,
    polity_code = NA_character_,
    method_polity_lineage = "unresolved"
  )
  cd_one <- whep:::.gic_code_density(one_map, empty_den)
  testthat::expect_true(is.na(cd_one$code_density))
  testthat::expect_true(is.na(cd_one$density_basis))

  # Disjoint cell_polity and pasture -> 0-row grassland summary.
  pg_none <- whep:::.gic_polity_grassland(
    list(
      cell_polity = tibble::tibble(
        cell_id = 1L,
        polity_code = "ARG-1902-2025",
        polity_frac = 1
      ),
      pasture = tibble::tibble(
        cell_id = 2L,
        year = 2010L,
        whep_grass_ha = 100
      )
    ),
    tibble::tibble(
      present_polity = "ARG-1902-2025",
      year = 2010L,
      polity_code = "ARG-1902-2025"
    )
  )
  testthat::expect_identical(nrow(pg_none), 0L)
  testthat::expect_named(pg_none, c("polity_code", "year", "grassland_ha"))

  # .gic_inform_unresolved emits message for in-scope unresolved polity, silent otherwise.
  cells_scope <- tibble::tibble(cell_id = 1L, polity_2010 = "ARG-1902-2025")
  testthat::expect_message(
    whep:::.gic_inform_unresolved(one_map, cells_scope),
    class = "whep_grassland_lineage_unresolved"
  )
  testthat::expect_no_message(
    whep:::.gic_inform_unresolved(
      dplyr::mutate(one_map, polity_code = "ARG-1902-2025"),
      cells_scope
    )
  )
})

testthat::test_that(".gic_successor_hits handles open polities with zero unanchored sources (Bug 1)", {
  grazers <- tibble::tibble(
    year = 1961L,
    polity_code = "ARG-1902-2025",
    item_prod_code = 961L,
    unit = "LU",
    value = 100
  )
  lin <- whep:::.gic_reporting_map(
    c("ARG-1902-2025", "ESP-1800-2025"),
    1961L,
    grazers
  )
  arg_row <- dplyr::filter(lin$map, .data$present_polity == "ARG-1902-2025")
  esp_row <- dplyr::filter(lin$map, .data$present_polity == "ESP-1800-2025")
  testthat::expect_identical(arg_row$polity_code, "ARG-1902-2025")
  testthat::expect_true(is.na(esp_row$polity_code))
  testthat::expect_identical(esp_row$method_polity_lineage, "unresolved")

  open <- tibble::tibble(present_polity = "ESP-1800-2025", year = 1961L)
  sources <- tibble::tibble(polity_code = character(), year = integer())
  hits <- whep:::.gic_successor_hits(
    open,
    sources,
    c("ESP-1800-2025" = "ESP")
  )
  testthat::expect_identical(nrow(hits), 0L)
  testthat::expect_named(hits, c("present_polity", "year", "fallback_code"))
  testthat::expect_type(hits$present_polity, "character")
  testthat::expect_type(hits$year, "integer")
  testthat::expect_type(hits$fallback_code, "character")
})

testthat::test_that("build_grassland_intensity_classes carries restricted provenance from all inputs (Bug 2)", {
  base_d <- list(
    stock_lu = tibble::tibble(
      year = 2010L,
      polity_code = "ARG-1902-2025",
      item_prod_code = 961L,
      unit = "LU",
      value = 100
    ),
    gridded_pasture = tibble::tibble(
      lon = c(40.25, 41.25),
      lat = c(55.25, 55.25),
      year = 2010L,
      pasture_ha = c(60, 50),
      rangeland_ha = c(40, 150)
    ),
    cell_polity = tibble::tibble(
      lon = c(40.25, 41.25),
      lat = c(55.25, 55.25),
      polity_code = "ARG-1902-2025",
      polity_frac = 1
    ),
    grassland_layers = tibble::tibble(
      cell_id = c(50121L, 50123L),
      lon = c(40.25, 41.25),
      lat = c(55.25, 55.25),
      a_crop_ha = c(30, 0),
      a_gr_int_ha = c(100, 0),
      a_gr_ext_ha = c(0, 200),
      manure_int_n_kg = c(5000, NA_real_),
      manure_ext_n_kg = c(NA_real_, 1000),
      image_class_2010 = c("intensive", "extensive"),
      image_region = 15L
    )
  )

  pub_out <- whep::build_grassland_intensity_classes(
    years = 2010L,
    data = base_d
  )
  testthat::expect_identical(whep::whep_data_access(pub_out), "unknown")

  for (slot in names(base_d)) {
    cur <- base_d
    cur[[slot]] <- whep::whep_carry_access(
      dplyr::mutate(cur[[slot]], data_access = "restricted")
    )
    out <- whep::build_grassland_intensity_classes(years = 2010L, data = cur)
    testthat::expect_identical(
      whep::whep_data_access(out),
      "restricted",
      info = slot
    )
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
  }

  # Internal reader returning restricted stock_lu also propagates provenance.
  res_stock <- whep::whep_carry_access(
    dplyr::mutate(base_d$stock_lu, data_access = "restricted")
  )
  out_reader <- testthat::with_mocked_bindings(
    whep::build_grassland_intensity_classes(
      years = 2010L,
      data = base_d[c("gridded_pasture", "cell_polity", "grassland_layers")]
    ),
    get_primary_production = function(years) {
      force(years)
      res_stock
    },
    .package = "whep"
  )
  testthat::expect_identical(whep::whep_data_access(out_reader), "restricted")
})

testthat::test_that(".gic_inputs ignores NA years in gridded_pasture when reading stock_lu (Bug 3)", {
  past_na <- tibble::tibble(
    lon = c(40.25, 41.25, 40.25),
    lat = c(55.25, 55.25, 55.25),
    year = c(2010L, 2010L, NA_integer_),
    pasture_ha = c(60, 50, 10),
    rangeland_ha = c(40, 150, 0)
  )
  cell_pol <- tibble::tibble(
    lon = c(40.25, 41.25),
    lat = c(55.25, 55.25),
    polity_code = "ARG-1902-2025",
    polity_frac = 1
  )
  layers <- tibble::tibble(
    cell_id = c(50121L, 50123L),
    lon = c(40.25, 41.25),
    lat = c(55.25, 55.25),
    a_crop_ha = c(30, 0),
    a_gr_int_ha = c(100, 0),
    a_gr_ext_ha = c(0, 200),
    manure_int_n_kg = c(5000, NA_real_),
    manure_ext_n_kg = c(NA_real_, 1000),
    image_class_2010 = c("intensive", "extensive"),
    image_region = 15L
  )
  stock <- tibble::tibble(
    year = 2010L,
    polity_code = "ARG-1902-2025",
    item_prod_code = 961L,
    unit = "LU",
    value = 100
  )
  cap <- new.env(parent = emptyenv())
  out <- testthat::with_mocked_bindings(
    whep::build_grassland_intensity_classes(
      years = 2010L,
      data = list(
        gridded_pasture = past_na,
        cell_polity = cell_pol,
        grassland_layers = layers
      )
    ),
    get_primary_production = function(years) {
      cap$years <- years
      stock
    },
    .package = "whep"
  )
  testthat::expect_identical(cap$years, 2010L)
  testthat::expect_identical(nrow(out), 2L)
})

testthat::test_that(".gic_check_years rejects non-finite and out-of-int32 years (Bug 4)", {
  for (bad in list(Inf, -Inf, 1e12, -1e12, c(2010, Inf))) {
    testthat::expect_error(
      whep:::.gic_check_years(bad),
      class = "whep_grassland_input"
    )
  }
})

testthat::test_that(".nearest_class_rate handles non-finite coordinates and empty-string groups (Bugs 5, 6)", {
  # Bug 5a: NA-coordinate donor must not poison valid recipient or block valid donor.
  cells_bad_don <- tibble::tribble(
    ~cell_id, ~lon,     ~lat, ~country, ~image_region, ~managed_rate, ~extensive_rate,
    1L,       0,        0,    10L,      1L,            NA_real_,      NA_real_,
    2L,       1,        0,    10L,      1L,            40,            NA_real_,
    3L,       NA_real_, 0,    10L,      1L,            99,            NA_real_
  )
  res_don <- whep:::.nearest_class_rate(cells_bad_don)
  testthat::expect_equal(res_don$managed_rate, c(40, 40, 99))
  testthat::expect_identical(
    res_don$managed_method,
    c("nearest_country", "archive", "archive")
  )

  # Bug 5b: NA-coordinate recipient stays NA/"none" (not falsely stamped),
  # and valid recipient falls back to region when country only has NA-coord donor.
  cells_bad_rec <- tibble::tribble(
    ~cell_id, ~lon,     ~lat, ~country, ~image_region, ~managed_rate, ~extensive_rate,
    1L,       NA_real_, 0,    10L,      1L,            NA_real_,      NA_real_,
    2L,       0,        0,    20L,      1L,            NA_real_,      NA_real_,
    3L,       NA_real_, 0,    20L,      1L,            88,            NA_real_,
    4L,       1,        0,    10L,      1L,            40,            NA_real_,
    5L,       2,        0,    10L,      1L,            60,            NA_real_
  )
  res_rec <- whep:::.nearest_class_rate(cells_bad_rec)
  testthat::expect_true(is.na(res_rec$managed_rate[1L]))
  testthat::expect_identical(res_rec$managed_method[1L], "none")
  testthat::expect_equal(res_rec$managed_rate[2L], 40)
  testthat::expect_identical(res_rec$managed_method[2L], "nearest_region")

  # Bug 6: empty-string "" country or image_region must not crash split indexing.
  cells_empty_c <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region, ~managed_rate, ~extensive_rate,
    1L,       0,    0,    "",       1L,            NA_real_,      NA_real_,
    2L,       1,    0,    "",       1L,            40,            NA_real_
  )
  res_ec <- whep:::.nearest_class_rate(cells_empty_c)
  testthat::expect_equal(res_ec$managed_rate, c(40, 40))
  testthat::expect_identical(
    res_ec$managed_method,
    c("nearest_country", "archive")
  )

  cells_empty_r <- tibble::tribble(
    ~cell_id, ~lon, ~lat, ~country, ~image_region, ~managed_rate, ~extensive_rate,
    1L,       0,    0,    "A",      "",            NA_real_,      NA_real_,
    2L,       1,    0,    "B",      "",            55,            NA_real_
  )
  res_er <- whep:::.nearest_class_rate(cells_empty_r)
  testthat::expect_equal(res_er$managed_rate, c(55, 55))
  testthat::expect_identical(
    res_er$managed_method,
    c("nearest_region", "archive")
  )

  # Direct 0-recipient call to .nbrp_nearest_donor_pos() returns integer(0L).
  empty_pos <- whep:::.nbrp_nearest_donor_pos(
    numeric(0),
    numeric(0),
    matrix(numeric(0), nrow = 0L, ncol = 3L),
    c(1, 2),
    c(0, 0),
    whep:::.nbrp_unit_sphere_xyz(c(1, 2), c(0, 0))
  )
  testthat::expect_identical(empty_pos, integer(0L))
})

testthat::test_that("partial-NA grassland layers do not drop cells and .grazing_density guards Inf and data.table (Bugs 7, 8)", {
  # Bug 7a: partial NA in a_gr_int_ha or a_gr_ext_ha preserves finite sum and cell.
  d_na <- list(
    stock_lu = tibble::tibble(
      year = 2010L,
      polity_code = "ARG-1902-2025",
      item_prod_code = 961L,
      unit = "LU",
      value = 100
    ),
    gridded_pasture = tibble::tibble(
      lon = c(40.25, 41.25, 42.25),
      lat = c(55.25, 55.25, 55.25),
      year = 2010L,
      pasture_ha = c(60, 50, 30),
      rangeland_ha = c(40, 150, 20)
    ),
    cell_polity = tibble::tibble(
      lon = c(40.25, 41.25, 42.25),
      lat = c(55.25, 55.25, 55.25),
      polity_code = "ARG-1902-2025",
      polity_frac = 1
    ),
    grassland_layers = tibble::tibble(
      cell_id = c(50121L, 50123L, 50125L),
      lon = c(40.25, 41.25, 42.25),
      lat = c(55.25, 55.25, 55.25),
      a_crop_ha = c(30, 0, 10),
      a_gr_int_ha = c(100, NA_real_, NA_real_),
      a_gr_ext_ha = c(NA_real_, 200, NA_real_),
      manure_int_n_kg = c(5000, NA_real_, NA_real_),
      manure_ext_n_kg = c(NA_real_, 1000, NA_real_),
      image_class_2010 = c("intensive", "extensive", NA_character_),
      image_region = 15L
    )
  )
  out_na <- whep::build_grassland_intensity_classes(years = 2010L, data = d_na)
  testthat::expect_identical(nrow(out_na), 3L)
  testthat::expect_equal(out_na$grass_ha_image[1:2], c(100, 200))
  testthat::expect_true(is.na(out_na$grass_ha_image[3L]))
  testthat::expect_identical(out_na$grassland_class[3L], "extensive")
  testthat::expect_identical(
    out_na$method_grassland_split[3L],
    "no_image_grassland"
  )

  # Bug 7b: Inf in grazing_lu or grassland_ha yields NA_real_ grazing_density.
  gd_inf <- whep:::.grazing_density(
    tibble::tibble(
      year = c(2010L, 2011L, 2012L),
      polity_code = "ARG-1902-2025",
      item_prod_code = 961L,
      unit = "LU",
      value = c(Inf, 50, Inf)
    ),
    tibble::tibble(
      polity_code = "ARG-1902-2025",
      year = c(2010L, 2011L, 2012L),
      grassland_ha = c(100, Inf, Inf)
    )
  )
  testthat::expect_true(all(is.na(gd_inf$grazing_density)))

  # Bug 8: .grazing_density returns clean tbl_df (no .internal.selfref) on data.table
  # inputs and propagates restricted provenance.
  lu_dt <- whep::whep_carry_access(data.table::data.table(
    year = 2010L,
    polity_code = "ARG-1902-2025",
    item_prod_code = 961L,
    unit = "LU",
    value = 75,
    data_access = "restricted"
  ))
  gh_dt <- data.table::data.table(
    polity_code = "ARG-1902-2025",
    year = 2010L,
    grassland_ha = 300
  )
  snap_lu <- serialize(lu_dt, NULL)
  snap_gh <- serialize(gh_dt, NULL)
  gd_dt <- whep:::.grazing_density(lu_dt, gh_dt)
  testthat::expect_s3_class(gd_dt, "tbl_df")
  testthat::expect_null(attr(gd_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(gd_dt$grazing_density, 0.25)
  testthat::expect_identical(whep::whep_data_access(gd_dt), "restricted")
  testthat::expect_identical(serialize(lu_dt, NULL), snap_lu)
  testthat::expect_identical(serialize(gh_dt, NULL), snap_gh)
})
