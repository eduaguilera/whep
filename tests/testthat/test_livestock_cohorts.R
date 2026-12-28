# test_livestock_cohorts.R ------------------------------------------------------

testthat::test_that("calculate_cohorts_systems expands rows", {
  input <- tibble::tibble(
    species = "Cattle",
    heads = 1000
  )
  result <- calculate_cohorts_systems(input)

  # Should have more rows than input (expanded by systems/cohorts)
  testthat::expect_gt(nrow(result), nrow(input))
})

testthat::test_that("cohort heads sum to original heads", {
  input <- tibble::tibble(
    species = "Cattle",
    heads = 1000
  )
  result <- calculate_cohorts_systems(input)

  total_heads <- sum(result$cohort_heads, na.rm = TRUE)
  testthat::expect_equal(total_heads, 1000, tolerance = 1)
})

testthat::test_that("result has required columns", {
  testthat::skip_if_not_installed("pointblank")
  input <- tibble::tibble(
    species = "Sheep",
    heads = 500
  )
  result <- calculate_cohorts_systems(input)

  result |>
    pointblank::expect_col_exists(
      c("system", "cohort", "cohort_heads")
    )
})

testthat::test_that("dairy commodity routes only to the Dairy system", {
  # Regression for #109: the cohort split must follow the commodity, not just
  # the general species. A "Cattle, dairy" herd is entirely dairy-system cohorts.
  result <- tibble::tibble(species = "Cattle, dairy", heads = 1000) |>
    whep::calculate_cohorts_systems()

  testthat::expect_setequal(unique(result$system), "Dairy")
  testthat::expect_equal(sum(result$cohort_heads), 1000, tolerance = 1)
})

testthat::test_that("non-dairy commodity routes only to the Beef system", {
  result <- tibble::tibble(species = "Cattle, non-dairy", heads = 1000) |>
    whep::calculate_cohorts_systems()

  testthat::expect_setequal(unique(result$system), "Beef")
  testthat::expect_equal(sum(result$cohort_heads), 1000, tolerance = 1)
})

testthat::test_that("single-commodity species keep the generic system blend", {
  # "Buffalo" is one commodity for all buffalo, so it must not collapse to a
  # single system the way the cattle dairy/non-dairy commodities do.
  result <- tibble::tibble(species = "Buffalo", heads = 1000) |>
    whep::calculate_cohorts_systems()

  testthat::expect_setequal(unique(result$system), c("Dairy", "Other"))
  testthat::expect_equal(sum(result$cohort_heads), 1000, tolerance = 1)
})

testthat::test_that("market swine route only to the Fattening system", {
  # whep#1107: FAOSTAT reports swine as two disjoint stock items, 1049
  # "Swine, market" (animals_codes name "Pigs") and 1051 "Swine, breeding"
  # ("Hogs"). Once both reach production the herd is already split, so the
  # assumed Breeding 0.15 / Fattening 0.85 blend must not be applied on top:
  # that would book 15% of the reported market herd as breeding as well.
  result <- tibble::tibble(species = "Pigs", heads = 1000) |>
    whep::calculate_cohorts_systems()

  testthat::expect_setequal(unique(result$system), "Fattening")
  testthat::expect_equal(sum(result$cohort_heads), 1000, tolerance = 1)
})

testthat::test_that("breeding swine route only to the Breeding system", {
  result <- tibble::tibble(species = "Hogs", heads = 1000) |>
    whep::calculate_cohorts_systems()

  testthat::expect_setequal(unique(result$system), "Breeding")
  testthat::expect_setequal(unique(result$cohort), c("Sows", "Boars"))
  testthat::expect_equal(sum(result$cohort_heads), 1000, tolerance = 1)
})

testthat::test_that("the two swine items cover the herd exactly once", {
  # The invariant the split has to satisfy: the breeding cohorts of the two
  # items together hold the reported breeding herd and nothing else. Before
  # whep#1107 the market herd alone produced a breeding cohort of fifteen per
  # cent of its own head count, and the reported breeding herd was absent.
  result <- tibble::tribble(
    ~species, ~heads,
    "Pigs",      900,
    "Hogs",      100
  ) |>
    whep::calculate_cohorts_systems()

  breeding <- result |>
    dplyr::filter(.data$system == "Breeding") |>
    dplyr::pull(.data$cohort_heads) |>
    sum()

  testthat::expect_equal(breeding, 100, tolerance = 1)
  testthat::expect_equal(sum(result$cohort_heads), 1000, tolerance = 1)
})

testthat::test_that("supplied system_shares bypass commodity routing", {
  custom <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Cattle", "Dairy", 0.5,
    "Cattle", "Beef", 0.5
  )
  result <- tibble::tibble(species = "Cattle, dairy", heads = 1000) |>
    whep::calculate_cohorts_systems(system_shares = custom)

  testthat::expect_setequal(unique(result$system), c("Dairy", "Beef"))
  testthat::expect_equal(sum(result$cohort_heads), 1000, tolerance = 1)
})

testthat::test_that("chicken layers and broilers route to their own system", {
  # whep#1194: production splits the FAOSTAT chicken stock into 1052
  # "Chickens, layers" and 1053 "Chickens, broilers" by the reported
  # emissions-domain stock items, exactly as it does for swine. Applying the
  # assumed Layers 0.50 / Broilers 0.50 blend on top booked half of each
  # reported flock in the other system.
  result <- tibble::tribble(
    ~species,             ~heads,
    "Chickens, layers",      300,
    "Chickens, broilers",    700
  ) |>
    whep::calculate_cohorts_systems()

  by_system <- result |>
    dplyr::summarise(
      heads = sum(.data$cohort_heads),
      .by = c("species", "system")
    ) |>
    dplyr::arrange(.data$species)

  testthat::expect_equal(
    by_system,
    tibble::tribble(
      ~species,             ~system,    ~heads,
      "Chickens, broilers", "Broilers",    700,
      "Chickens, layers",   "Layers",      300
    )
  )
})

testthat::test_that("method_system_share records where each split came from", {
  # whep#1194: the default shares are unsourced, so every expanded row says
  # whether its system split was reported (the commodity names the system),
  # assumed (WHEP's unverified default blend) or supplied by the caller.
  result <- tibble::tribble(
    ~species,           ~heads,
    "Cattle, dairy",       100,
    "Chickens, layers",    100,
    "Sheep",               100,
    "Ducks",               100
  ) |>
    whep::calculate_cohorts_systems()

  methods <- result |>
    dplyr::distinct(.data$species, .data$method_system_share) |>
    dplyr::arrange(.data$species)

  testthat::expect_equal(
    methods,
    tibble::tribble(
      ~species,           ~method_system_share,
      "Cattle, dairy",    "reported",
      "Chickens, layers", "reported",
      "Ducks",            "assumed",
      "Sheep",            "assumed"
    )
  )

  custom <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Sheep",      "Meat",  1
  )
  supplied <- tibble::tibble(species = "Sheep", heads = 100) |>
    whep::calculate_cohorts_systems(system_shares = custom)
  testthat::expect_setequal(supplied$method_system_share, "supplied")
})

testthat::test_that("species with no GLEAM cohorts keep their whole herd", {
  testthat::skip_if_not_installed("pointblank")
  # whep#1028: horses, asses, mules and camels have no production-system or
  # cohort rows in the GLEAM tables. The expansion used to leave each of them
  # one row with `cohort_heads = NA`, so every downstream count
  # (`.animal_count()`) lost the whole herd. A species the tables cannot split
  # stays one row holding all of its heads.
  herd <- tibble::tribble(
    ~species,  ~heads,
    "Horses",    1000,
    "Asses",      200,
    "Mules",       50,
    "Camels",     300,
    "Sheep",      500
  )
  result <- whep::calculate_cohorts_systems(herd)

  result |>
    pointblank::expect_col_vals_not_null("cohort_heads") |>
    pointblank::expect_col_vals_not_null("cohort_fraction")
  totals <- result |>
    dplyr::summarise(cohort_heads = sum(cohort_heads), .by = species)
  testthat::expect_equal(
    totals$cohort_heads[match(herd$species, totals$species)],
    herd$heads
  )
  unsplit <- dplyr::filter(result, species != "Sheep")
  testthat::expect_equal(nrow(unsplit), 4L)
  testthat::expect_true(all(unsplit$cohort_fraction == 1))
})

testthat::test_that("a species absent from supplied shares keeps its herd", {
  custom <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Cattle", "Dairy", 0.5,
    "Cattle", "Beef", 0.5
  )
  result <- tibble::tibble(species = c("Cattle", "Sheep"), heads = 1000) |>
    whep::calculate_cohorts_systems(system_shares = custom)

  testthat::expect_equal(sum(result$cohort_heads), 2000, tolerance = 1)
})

# whep#1472: milk is what milked females give, so cohort expansion moves a
# herd's milk onto the dairy system's "Adult Female" and conserves it.
test_that("cohort expansion puts a herd's milk on the milked cohort", {
  herd <- tibble::tribble(
    ~species,  ~heads, ~milk_yield_kg_day,
    "Sheep",   1000,   0.5,
    "Goats",   400,    NA
  )
  result <- calculate_cohorts_systems(herd)
  sheep <- dplyr::filter(result, species == "Sheep")
  milked <- sheep$system == "Dairy" & sheep$cohort == "Adult Female"

  expect_equal(sum(milked), 1L)
  expect_equal(
    sheep$milk_yield_kg_day[milked],
    0.5 / sheep$cohort_fraction[milked]
  )
  expect_true(all(sheep$milk_yield_kg_day[!milked] == 0))
  expect_equal(sum(sheep$cohort_heads * sheep$milk_yield_kg_day), 1000 * 0.5)
  expect_equal(
    sort(unique(sheep$method_milk_yield)),
    c("milked_cohort", "not_milked_cohort")
  )
  # A herd with no milk yield is not given one.
  goats <- dplyr::filter(result, species == "Goats")
  expect_true(all(is.na(goats$milk_yield_kg_day)))
  expect_true(all(is.na(goats$method_milk_yield)))
  expect_false(rlang::has_name(result, ".herd_row"))
})

test_that("milk follows supplied system shares and keeps its total", {
  shares <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Buffalo",    "Dairy", 0.9,
    "Buffalo",    "Other", 0.1
  )
  result <- tibble::tibble(
    species = "Buffalo",
    heads = 200,
    milk_yield_kg_day = 3
  ) |>
    calculate_cohorts_systems(system_shares = shares)

  expect_equal(sum(result$cohort_heads * result$milk_yield_kg_day), 200 * 3)
  expect_equal(
    result$milk_yield_kg_day[result$cohort == "Adult Female"],
    3 / (0.9 * 0.5)
  )
})

test_that("a species with no dairy system keeps the milk it was given", {
  # Pigs have cohorts but no dairy system, so there is nothing to move the
  # column onto; it is left as the caller supplied it.
  result <- tibble::tibble(
    species = "Pigs",
    heads = 100,
    milk_yield_kg_day = 1
  ) |>
    calculate_cohorts_systems()

  expect_true(all(result$milk_yield_kg_day == 1))
  expect_true(all(result$method_milk_yield == "whole_herd"))
})

test_that("a milked species whose herd has no milked cohort aborts", {
  shares <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Goats",      "Meat",  1
  )
  goats <- tibble::tibble(species = "Goats", heads = 100, milk_yield_kg_day = 1)

  expect_error(
    calculate_cohorts_systems(goats, system_shares = shares),
    class = "whep_milk_without_milked_cohort"
  )
  # No milk, nothing to strand.
  expect_no_error(
    calculate_cohorts_systems(
      dplyr::mutate(goats, milk_yield_kg_day = 0),
      system_shares = shares
    )
  )
})

testthat::test_that("dairy cattle heads are all milking cows", {
  # whep#1127: FAOSTAT's "Cattle, dairy" head count is the Milk Animals
  # element, cows producing milk (Tubiello et al. 2015, FAO, p. 45). Splitting
  # it evenly over the six dairy cohorts booked five sixths of the cows as
  # bulls, heifers and calves. The dairy herd's young stock and bulls sit in
  # "Cattle, non-dairy", which FAOSTAT derives as cattle minus milk animals.
  result <- tibble::tibble(species = "Cattle, dairy", heads = 1000) |>
    whep::calculate_cohorts_systems()

  testthat::expect_equal(result$cohort, "Adult Female")
  testthat::expect_equal(result$cohort_heads, 1000)
  testthat::expect_equal(result$method_cohort_share, "milk_animals")
})

testthat::test_that("other herds keep the equal cohort split", {
  result <- tibble::tribble(
    ~species,            ~heads,
    "Cattle, non-dairy",   1000,
    "Buffalo",             1000,
    "Sheep",               1000
  ) |>
    whep::calculate_cohorts_systems()

  testthat::expect_setequal(result$method_cohort_share, "uniform")
  totals <- result |>
    dplyr::summarise(cohort_heads = sum(cohort_heads), .by = species)
  testthat::expect_equal(totals$cohort_heads, rep(1000, 3))
  beef_cows <- result |>
    dplyr::filter(species == "Cattle, non-dairy", cohort == "Adult Female")
  testthat::expect_equal(beef_cows$cohort_heads, 200)
})

testthat::test_that("method_cohorts = 'uniform' keeps the old dairy split", {
  result <- tibble::tibble(species = "Cattle, dairy", heads = 1200) |>
    whep::calculate_cohorts_systems(method_cohorts = "uniform")

  testthat::expect_equal(nrow(result), 6L)
  testthat::expect_equal(result$cohort_heads, rep(200, 6))
  testthat::expect_setequal(result$method_cohort_share, "uniform")
})

testthat::test_that("milk-animal routing still applies under supplied shares", {
  custom <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Cattle",     "Dairy",           0.5,
    "Cattle",     "Beef",            0.5
  )
  result <- tibble::tibble(species = "Cattle, dairy", heads = 1000) |>
    whep::calculate_cohorts_systems(system_shares = custom)

  dairy <- dplyr::filter(result, system == "Dairy")
  testthat::expect_equal(dairy$cohort, "Adult Female")
  testthat::expect_equal(dairy$cohort_heads, 500)
  testthat::expect_equal(sum(result$cohort_heads), 1000)
})

testthat::test_that("an unknown method_cohorts aborts", {
  testthat::expect_error(
    tibble::tibble(species = "Cattle, dairy", heads = 1) |>
      whep::calculate_cohorts_systems(method_cohorts = "even"),
    class = "rlang_error"
  )
})

testthat::test_that("cohort routing and species helpers handle empty inputs", {
  empty_herds <- tibble::tibble(
    species = character(),
    heads = numeric(),
    milk_yield_kg_day = numeric()
  )
  out <- whep::calculate_cohorts_systems(empty_herds)
  testthat::expect_identical(nrow(out), 0L)
  testthat::expect_true("method_milk_yield" %in% names(out))
  testthat::expect_identical(
    whep:::.get_general_species(character()),
    character()
  )
  testthat::expect_identical(whep:::.get_subcategory(character()), character())
  testthat::expect_identical(
    whep:::.commodity_subcategory(character()),
    character()
  )
  testthat::expect_identical(whep:::.is_dairy(character()), logical())
  testthat::expect_identical(whep:::.is_breeding_swine(character()), logical())
})

testthat::test_that("calculate_cohorts_systems runs natively on polity_code with parity", {
  herds_pol <- tibble::tribble(
    ~year, ~polity_code,    ~species,            ~heads, ~milk_yield_kg_day,
    2000L, "DEU-1990-2025", "Cattle, dairy",     1000,   18,
    2000L, "DEU-1990-2025", "Cattle, non-dairy", 2500,   0,
    2000L, "ESP-1800-2025", "Sheep",             4000,   0.4
  )
  herds_area <- herds_pol |>
    dplyr::mutate(
      area_code = c(79L, 79L, 203L),
      iso3 = c("DEU", "DEU", "ESP")
    ) |>
    dplyr::select(-"polity_code")

  out_pol <- whep::calculate_cohorts_systems(herds_pol)
  out_area <- whep::calculate_cohorts_systems(herds_area)

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_false("iso3" %in% names(out_pol))
  testthat::expect_identical(
    dplyr::select(out_pol, -"polity_code"),
    dplyr::select(out_area, -"area_code", -"iso3")
  )
  # Herd totals and milk totals conserved per polity.
  pol_totals <- out_pol |>
    dplyr::summarise(
      heads = sum(.data$cohort_heads),
      milk = sum(.data$cohort_heads * .data$milk_yield_kg_day),
      .by = c("year", "polity_code", "species")
    )
  testthat::expect_equal(pol_totals$heads, herds_pol$heads)
  testthat::expect_equal(
    pol_totals$milk,
    herds_pol$heads * herds_pol$milk_yield_kg_day
  )
})

# ---- Offline mathematical invariants, edge cases & provenance ---------------

testthat::test_that("all GLEAM and FAOSTAT species conserve headcount and partition fractions to 1", {
  sp_all <- c(
    "Cattle",
    "Cattle, dairy",
    "Cattle, non-dairy",
    "Buffalo",
    "Sheep",
    "Goats",
    "Pigs",
    "Hogs",
    "Swine, market",
    "Swine, breeding",
    "Poultry",
    "Chickens",
    "Chickens, layers",
    "Chickens, broilers",
    "Ducks",
    "Turkeys",
    "Geese",
    "Horses",
    "Asses",
    "Mules",
    "Camels",
    "Camelids, other"
  )
  herds <- tibble::tibble(
    row_id = seq_along(sp_all),
    species = sp_all,
    heads = seq_along(sp_all) * 150
  )
  internal_cols <- c(
    ".u_id",
    ".milked_species",
    ".milked",
    ".milked_fraction",
    ".has_cohorts",
    "system_share",
    "cohort_share",
    "routed_system",
    "subcategory"
  )

  for (mc in c("milk_animals", "uniform")) {
    out <- whep::calculate_cohorts_systems(herds, method_cohorts = mc)

    testthat::expect_false(any(internal_cols %in% names(out)))
    testthat::expect_false(anyNA(out$cohort_fraction))
    testthat::expect_false(anyNA(out$cohort_heads))
    testthat::expect_true(all(
      out$cohort_fraction > 0 & out$cohort_fraction <= 1 + 1e-12
    ))

    # Every input row's cohort fractions sum to 1 and cohort_heads sum to heads.
    sums <- out |>
      dplyr::summarise(
        sum_frac = sum(.data$cohort_fraction),
        sum_heads = sum(.data$cohort_heads),
        .by = c("row_id", "species", "heads")
      ) |>
      dplyr::arrange(.data$row_id)
    testthat::expect_equal(nrow(sums), nrow(herds))
    testthat::expect_equal(
      sums$sum_frac,
      rep(1, nrow(herds)),
      tolerance = 1e-12
    )
    testthat::expect_equal(sums$sum_heads, herds$heads, tolerance = 1e-10)

    # method_cohort_share reflects exact routing rule.
    no_coh <- out$species %in%
      c("Horses", "Asses", "Mules", "Camels", "Camelids, other")
    testthat::expect_true(all(is.na(out$method_cohort_share[no_coh])))
    if (mc == "milk_animals") {
      dairy_c <- out$species == "Cattle, dairy"
      testthat::expect_true(all(
        out$method_cohort_share[dairy_c] == "milk_animals"
      ))
      testthat::expect_true(all(
        out$method_cohort_share[!no_coh & !dairy_c] == "uniform"
      ))
    } else {
      testthat::expect_true(all(out$method_cohort_share[!no_coh] == "uniform"))
    }
  }
})

testthat::test_that("cohort expansion is linear in heads, row-order invariant, and idempotent", {
  herds <- tibble::tribble(
    ~year, ~polity_code,    ~species,            ~heads, ~milk_yield_kg_day,
    2000L, "DEU-1990-2025", "Cattle, dairy",     1200,   20,
    2000L, "DEU-1990-2025", "Cattle, non-dairy", 3000,   0,
    2001L, "ESP-1800-2025", "Sheep",             4000,   0.4,
    2001L, "ESP-1800-2025", "Sheep",             2000,   NA_real_,
    2002L, "ESP-1800-2025", "Sheep",             1500,   0,
    2002L, "IND-1947-2025", "Buffalo",            800,   4.5,
    2002L, "KEN-1963-2025", "Camels",             600,   2.0
  )

  ord_cols <- c("year", "polity_code", "species", "heads", "system", "cohort")
  sort_tbl <- function(d) {
    dplyr::arrange(d, dplyr::across(dplyr::all_of(ord_cols)))
  }

  out1 <- whep::calculate_cohorts_systems(herds)

  # Homogeneity of degree 1 in heads; cohort_fraction & milk_yield_kg_day invariant.
  k <- 4.25
  herds_k <- dplyr::mutate(herds, heads = .data$heads * k)
  out_k <- whep::calculate_cohorts_systems(herds_k)
  testthat::expect_equal(
    out_k$cohort_heads,
    out1$cohort_heads * k,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    out_k$cohort_fraction,
    out1$cohort_fraction,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$milk_yield_kg_day,
    out1$milk_yield_kg_day,
    tolerance = 1e-12
  )

  # Duplicate-species rows with mixed milk yields (positive, NA, 0) stay isolated.
  sheep_chk <- out1 |>
    dplyr::filter(.data$species == "Sheep") |>
    dplyr::summarise(
      tot_heads = sum(.data$cohort_heads),
      tot_milk = sum(.data$cohort_heads * .data$milk_yield_kg_day),
      .by = c("year", "heads")
    ) |>
    dplyr::arrange(.data$year, dplyr::desc(.data$heads))
  testthat::expect_equal(sheep_chk$tot_heads, c(4000, 2000, 1500))
  testthat::expect_equal(sheep_chk$tot_milk[1L], 4000 * 0.4)
  testthat::expect_true(is.na(sheep_chk$tot_milk[2L]))
  testthat::expect_equal(sheep_chk$tot_milk[3L], 0)

  # Cohortless milked species (Camels) keeps whole_herd yield & conserves milk.
  camels <- out1[out1$species == "Camels", ]
  testthat::expect_identical(nrow(camels), 1L)
  testthat::expect_identical(camels$method_milk_yield, "whole_herd")
  testthat::expect_equal(camels$milk_yield_kg_day, 2.0)

  # Row-order invariance and idempotency.
  rev_herds <- herds[rev(seq_len(nrow(herds))), ]
  out_rev <- whep::calculate_cohorts_systems(rev_herds)
  testthat::expect_equal(sort_tbl(out_rev), sort_tbl(out1))
  testthat::expect_identical(whep::calculate_cohorts_systems(herds), out1)
})

testthat::test_that("milk routing conserves total milk across milk_animals and uniform methods and guards stranded milk", {
  dairy <- tibble::tibble(
    species = "Cattle, dairy",
    heads = 1200,
    milk_yield_kg_day = 20
  )
  out_ma <- whep::calculate_cohorts_systems(
    dairy,
    method_cohorts = "milk_animals"
  )
  out_un <- whep::calculate_cohorts_systems(dairy, method_cohorts = "uniform")

  testthat::expect_identical(nrow(out_ma), 1L)
  testthat::expect_equal(out_ma$milk_yield_kg_day, 20)
  testthat::expect_identical(nrow(out_un), 6L)
  af_un <- out_un$cohort == "Adult Female"
  testthat::expect_equal(
    out_un$milk_yield_kg_day[af_un],
    20 * 6,
    tolerance = 1e-12
  )
  testthat::expect_true(all(out_un$milk_yield_kg_day[!af_un] == 0))
  testthat::expect_equal(
    sum(out_ma$cohort_heads * out_ma$milk_yield_kg_day),
    1200 * 20,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    sum(out_un$cohort_heads * out_un$milk_yield_kg_day),
    1200 * 20,
    tolerance = 1e-10
  )

  # Non-dairy cattle: positive milk aborts; zero or NA milk succeeds cleanly.
  testthat::expect_error(
    whep::calculate_cohorts_systems(
      tibble::tibble(
        species = "Cattle, non-dairy",
        heads = 500,
        milk_yield_kg_day = 5
      )
    ),
    class = "whep_milk_without_milked_cohort"
  )
  nd_zero <- whep::calculate_cohorts_systems(
    tibble::tibble(
      species = "Cattle, non-dairy",
      heads = 500,
      milk_yield_kg_day = 0
    )
  )
  testthat::expect_true(all(nd_zero$milk_yield_kg_day == 0))
  testthat::expect_true(all(nd_zero$method_milk_yield == "not_milked_cohort"))

  nd_na <- whep::calculate_cohorts_systems(
    tibble::tibble(
      species = "Cattle, non-dairy",
      heads = 500,
      milk_yield_kg_day = NA_real_
    )
  )
  testthat::expect_true(all(is.na(nd_na$milk_yield_kg_day)))
  testthat::expect_true(all(is.na(nd_na$method_milk_yield)))
})

testthat::test_that("cohorts handle 0-row schemas, 0-row shares, NA/0/Inf/negative heads, NA species, and provenance", {
  # 0-row inputs without and with milk_yield_kg_day match non-empty schema.
  empty_plain <- tibble::tibble(species = character(), heads = numeric())
  empty_milk <- tibble::tibble(
    species = character(),
    heads = numeric(),
    milk_yield_kg_day = numeric()
  )
  one_plain <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle", heads = 100)
  )
  one_milk <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle", heads = 100, milk_yield_kg_day = 5)
  )

  for (mc in c("milk_animals", "uniform")) {
    e_p <- whep::calculate_cohorts_systems(empty_plain, method_cohorts = mc)
    e_m <- whep::calculate_cohorts_systems(empty_milk, method_cohorts = mc)
    testthat::expect_identical(nrow(e_p), 0L)
    testthat::expect_identical(nrow(e_m), 0L)
    testthat::expect_named(e_p, names(one_plain))
    testthat::expect_named(e_m, names(one_milk))
    testthat::expect_no_error(dplyr::bind_rows(e_p, one_plain))
    testthat::expect_no_error(dplyr::bind_rows(e_m, one_milk))
  }

  # 0-row supplied system_shares falls back to unsplit herd conservation.
  empty_shares <- tibble::tibble(
    species_gen = character(),
    system = character(),
    system_share = numeric()
  )
  out_es <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle", heads = 500),
    system_shares = empty_shares
  )
  testthat::expect_identical(nrow(out_es), 1L)
  testthat::expect_equal(out_es$cohort_fraction, 1)
  testthat::expect_equal(out_es$cohort_heads, 500)

  # Zero, NA, negative, Inf heads and NA species behave predictably.
  edge_herds <- tibble::tribble(
    ~id, ~species,      ~heads,
    1L,  "Sheep",       0,
    2L,  "Sheep",       NA_real_,
    3L,  "Sheep",       Inf,
    4L,  "Sheep",       -40,
    5L,  NA_character_, 250
  )
  out_e <- whep::calculate_cohorts_systems(edge_herds)
  testthat::expect_true(all(out_e$cohort_heads[out_e$id == 1L] == 0))
  testthat::expect_true(all(is.na(out_e$cohort_heads[out_e$id == 2L])))
  testthat::expect_true(all(is.infinite(out_e$cohort_heads[out_e$id == 3L])))
  testthat::expect_equal(sum(out_e$cohort_heads[out_e$id == 4L]), -40)
  testthat::expect_equal(out_e$cohort_heads[out_e$id == 5L], 250)
  testthat::expect_equal(out_e$cohort_fraction[out_e$id == 5L], 1)

  # Restricted provenance on data is preserved across non-empty, 0-row, and
  # supplied system_shares builds.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  herd_r <- whep::whep_carry_access(
    tibble::tibble(species = "Sheep", heads = 100, milk_yield_kg_day = 0.5),
    tag
  )
  out_r <- whep::calculate_cohorts_systems(herd_r)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_s3_class(out_r, "whep_restricted_tbl")

  out_r0 <- whep::calculate_cohorts_systems(herd_r[0L, ])
  testthat::expect_identical(nrow(out_r0), 0L)
  testthat::expect_identical(whep::whep_data_access(out_r0), "restricted")

  custom_sh <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Sheep",      "Dairy", 0.4,
    "Sheep",      "Meat",  0.6
  )
  out_rs <- whep::calculate_cohorts_systems(herd_r, system_shares = custom_sh)
  testthat::expect_identical(whep::whep_data_access(out_rs), "restricted")
})

testthat::test_that("cohort private helpers satisfy partition and routing invariants", {
  # Default system shares are strictly positive and sum to 1 per species_gen.
  def_sh <- whep:::.default_system_shares()
  testthat::expect_true(all(def_sh$system_share > 0 & def_sh$system_share <= 1))
  sh_sums <- def_sh |>
    dplyr::summarise(total = sum(.data$system_share), .by = "species_gen")
  testthat::expect_equal(
    sh_sums$total,
    rep(1, nrow(sh_sums)),
    tolerance = 1e-12
  )

  # Cohort fractions within every (species_gen, production_system) sum to 1.
  cf <- whep:::.get_cohort_fractions(whep::gleam_livestock_categories)
  testthat::expect_true(all(cf$cohort_share > 0 & cf$cohort_share <= 1))
  cf_sums <- cf |>
    dplyr::summarise(
      total = sum(.data$cohort_share),
      .by = c("species_gen", "production_system")
    )
  testthat::expect_equal(
    cf_sums$total,
    rep(1, nrow(cf_sums)),
    tolerance = 1e-12
  )

  # .milked_species() matches exact dairy species set in GLEAM categories.
  testthat::expect_setequal(
    whep:::.milked_species(),
    c("Cattle", "Buffalo", "Sheep", "Goats")
  )

  # Case-insensitive commodity subcategory routing.
  testthat::expect_identical(
    whep:::.commodity_subcategory(c(
      "cattle, dairy",
      "CATTLE, NON-DAIRY",
      "CHICKENS, LAYERS",
      "chickens, broiler",
      "Swine, Breeding",
      "Hogs",
      "Pigs",
      "Buffalo",
      "Ducks"
    )),
    c(
      "Dairy",
      "Non-Dairy",
      "Layers",
      "Broilers",
      "Breeding",
      "Breeding",
      "Market",
      NA_character_,
      NA_character_
    )
  )

  # .animal_count() chooses cohort_heads when present and heads otherwise.
  testthat::expect_identical(
    whep:::.animal_count(tibble::tibble(heads = c(10, 20))),
    c(10, 20)
  )
  testthat::expect_identical(
    whep:::.animal_count(tibble::tibble(
      heads = c(10, 20),
      cohort_heads = c(3, 7)
    )),
    c(3, 7)
  )
  testthat::expect_identical(
    whep:::.animal_count(tibble::tibble(
      heads = numeric(),
      cohort_heads = numeric()
    )),
    numeric()
  )
})

# ---- Regression tests for verified mechanical bugs (W669) -----------------

testthat::test_that("aggregate Swine uses default 0.15/0.85 assumed shares while Pigs/Hogs stay reported", {
  # Bug 13: bare aggregate "Swine" was misrouted 100% to Fattening ("reported"),
  # making .default_system_shares()'s Swine rows dead code and contradicting
  # roxygen. Live pipelines emit "Pigs" (1049) and "Hogs" (1051), which keep
  # reported routing untouched.
  testthat::expect_identical(
    whep:::.commodity_subcategory(c(
      "Swine",
      "Pigs",
      "Hogs",
      "Swine, market",
      "Swine, breeding"
    )),
    c(NA_character_, "Market", "Breeding", "Market", "Breeding")
  )

  sw <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Swine", heads = 1000)
  )
  by_sys <- sw |>
    dplyr::summarise(
      frac = sum(.data$cohort_fraction),
      heads = sum(.data$cohort_heads),
      .by = c("system", "method_system_share")
    ) |>
    dplyr::arrange(.data$system)
  testthat::expect_equal(
    by_sys,
    tibble::tribble(
      ~system,     ~method_system_share, ~frac, ~heads,
      "Breeding",  "assumed",            0.15,  150,
      "Fattening", "assumed",            0.85,  850
    )
  )
})

testthat::test_that("restricted provenance on system_shares propagates on non-empty and 0-row inputs", {
  # Bug 14: restricted provenance on supplied system_shares was silently dropped.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  sh_r <- whep::whep_carry_access(
    tibble::tribble(
      ~species_gen, ~system, ~system_share,
      "Cattle",     "Dairy", 0.4,
      "Cattle",     "Beef",  0.6
    ),
    tag
  )
  herd_pub <- tibble::tibble(species = "Cattle", heads = 1000)

  out <- whep::calculate_cohorts_systems(herd_pub, system_shares = sh_r)
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_s3_class(out, "whep_restricted_tbl")

  out0 <- whep::calculate_cohorts_systems(herd_pub[0L, ], system_shares = sh_r)
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(whep::whep_data_access(out0), "restricted")
  testthat::expect_s3_class(out0, "whep_restricted_tbl")
})

testthat::test_that("data.table inputs are unmutated and return clean tibbles without selfref", {
  # Bug 15: data.table input returned a data.table with .internal.selfref leak
  # on both non-empty and 0-row paths.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  dt <- data.table::data.table(
    species = c("Cattle", "Sheep"),
    heads = c(500, 300)
  )
  snap <- serialize(dt, NULL)
  out <- whep::calculate_cohorts_systems(dt)
  testthat::expect_identical(serialize(dt, NULL), snap)
  testthat::expect_true(tibble::is_tibble(out))
  testthat::expect_false(data.table::is.data.table(out))
  testthat::expect_null(attr(out, ".internal.selfref"))

  dt0 <- data.table::data.table(species = character(), heads = numeric())
  out0 <- whep::calculate_cohorts_systems(dt0)
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_true(tibble::is_tibble(out0))
  testthat::expect_false(data.table::is.data.table(out0))
  testthat::expect_null(attr(out0, ".internal.selfref"))

  dt_r <- whep::whep_carry_access(
    data.table::data.table(species = "Cattle", heads = 100),
    tag
  )
  out_r <- whep::calculate_cohorts_systems(dt_r)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_false(data.table::is.data.table(out_r))
  testthat::expect_null(attr(out_r, ".internal.selfref"))
})

testthat::test_that("supplied system_shares on cohortless species or unknown systems conserve herd", {
  # Bug 16: system_share * NA cohort_share produced NA cohort_fraction and
  # cohort_heads (100% herd loss).
  sh_horses <- tibble::tribble(
    ~species_gen, ~system,   ~system_share,
    "Horses",     "Work",    0.3,
    "Horses",     "Leisure", 0.7
  )
  out_h <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Horses", heads = 1000),
    system_shares = sh_horses
  )
  testthat::expect_false(anyNA(out_h$cohort_fraction))
  testthat::expect_false(anyNA(out_h$cohort_heads))
  testthat::expect_equal(out_h$cohort_fraction, c(0.3, 0.7))
  testthat::expect_equal(sum(out_h$cohort_heads), 1000)
  testthat::expect_true(all(is.na(out_h$method_cohort_share)))

  sh_mixed <- tibble::tribble(
    ~species_gen, ~system,   ~system_share,
    "Cattle",     "Feedlot", 0.4,
    "Cattle",     "Beef",    0.6
  )
  out_c <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle", heads = 1000),
    system_shares = sh_mixed
  )
  testthat::expect_false(anyNA(out_c$cohort_fraction))
  testthat::expect_false(anyNA(out_c$cohort_heads))
  testthat::expect_equal(sum(out_c$cohort_fraction), 1, tolerance = 1e-12)
  testthat::expect_equal(sum(out_c$cohort_heads), 1000, tolerance = 1e-10)
  fl <- out_c[out_c$system == "Feedlot", ]
  testthat::expect_equal(fl$cohort_fraction, 0.4)
  testthat::expect_true(is.na(fl$method_cohort_share))
})

testthat::test_that("missing species or heads columns abort cleanly", {
  # Bug 17: missing species or heads crashed with unguarded internal errors.
  testthat::expect_error(
    whep::calculate_cohorts_systems(tibble::tibble(species = "Cattle")),
    "Missing columns.*heads"
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(tibble::tibble(heads = 1000)),
    "Missing columns.*species"
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(tibble::tibble(species = character())),
    "Missing columns.*heads"
  )
})

testthat::test_that("zero Dairy system_share with zero milk_yield_kg_day yields 0, not NaN", {
  # BUG-14: 0 / 0 produced NaN milk_yield_kg_day on Dairy / Adult Female.
  h <- tibble::tibble(
    species = "Cattle",
    heads = 100,
    milk_yield_kg_day = 0
  )
  sh <- tibble::tribble(
    ~species_gen, ~system, ~system_share,
    "Cattle",     "Dairy", 0,
    "Cattle",     "Beef",  1
  )
  out <- whep::calculate_cohorts_systems(h, system_shares = sh)
  testthat::expect_false(any(is.nan(out$milk_yield_kg_day)))
  dairy_af <- out[out$system == "Dairy" & out$cohort == "Adult Female", ]
  testthat::expect_identical(nrow(dairy_af), 1L)
  testthat::expect_equal(dairy_af$cohort_heads, 0)
  testthat::expect_equal(dairy_af$milk_yield_kg_day, 0)
})
