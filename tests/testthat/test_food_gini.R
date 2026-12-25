# A perfectly equal year (three identical countries) and a concentrated year
# (equal populations, unequal per-capita supply) sharing one fixture, so a
# single call returns one Gini per year. The equal year has a hand-computed
# Gini of 0; the concentrated year 4/9 (worked below).
.gini_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day, ~population,
    2000L, "AUS-1901-2025", 40,                 100,
    2000L, "BWA-1966-2025", 40,                 100,
    2000L, "ESP-1800-2025", 40,                 100,
    2001L, "AUS-1901-2025", 10,                 1,
    2001L, "BWA-1966-2025", 20,                 1,
    2001L, "ESP-1800-2025", 90,                 1
  )
}

testthat::test_that("a perfectly equal distribution has a Gini of zero", {
  out <- whep::calculate_food_gini(.gini_fixture())
  g2000 <- dplyr::filter(out, year == 2000L)
  testthat::expect_equal(g2000$gini, 0)
})

testthat::test_that("a concentrated distribution has a higher, exact Gini", {
  # value_frac = c(90, 20, 10) / 120 = c(3/4, 1/6, 1/12) (sorted descending),
  # pop_frac = 1/3 each, richer_frac = c(0, 1/3, 2/3), so
  # score = c(3/4 * 1/3, 1/6 * 1, 1/12 * 5/3) = c(1/4, 1/6, 5/36), sum = 5/9
  # and gini = 1 - 5/9 = 4/9.
  out <- whep::calculate_food_gini(.gini_fixture())
  g2001 <- dplyr::filter(out, year == 2001L)
  testthat::expect_equal(g2001$gini, 4 / 9)
  g2000 <- dplyr::filter(out, year == 2000L)
  testthat::expect_gt(g2001$gini, g2000$gini)
})

testthat::test_that("calculate_food_gini returns one row per year", {
  out <- whep::calculate_food_gini(.gini_fixture())
  testthat::expect_setequal(out$year, c(2000L, 2001L))
  testthat::expect_named(out, c("year", "gini"))
})

testthat::test_that("value_col and pop_col select the inequality axis", {
  # Weighting an equal-per-capita year by unequal populations still yields a
  # Gini of zero, because the supply is equal per capita regardless of weights.
  x <- tibble::tribble(
    ~year, ~polity_code,    ~energy_kcal_cap_day, ~pop_alt,
    2000L, "AUS-1901-2025", 2500,                 300,
    2000L, "BWA-1966-2025", 2500,                 100,
    2000L, "ESP-1800-2025", 2500,                 50
  )
  out <- whep::calculate_food_gini(
    x,
    value_col = energy_kcal_cap_day,
    pop_col = pop_alt
  )
  testthat::expect_equal(out$gini, 0)
})

# ---- disaggregate_ussr -----------------------------------------------------

.ussr_shares_fixture <- function() {
  tibble::tribble(
    ~ussr_polity_code, ~successor_polity_code, ~pop_share,
    "F228-1945-1991",  "ARM-1991-2025",        0.5,
    "F228-1945-1991",  "RUS-1991-2014",        0.3,
    "F228-1945-1991",  "UKR-1991-2014",        0.2
  )
}

.ussr_supply_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,     ~protein_g_cap_day, ~population,
    1990L, "F228-1945-1991", 50,                 100, # aggregate USSR, pre-cutoff -> split
    1995L, "F228-1945-1991", 55,                 120, # same polity, post-cutoff -> kept
    1990L, "ROW-1850-2025",  40,                 30   # non-USSR, pre-cutoff -> kept
  )
}

testthat::test_that("the pre-1992 USSR split conserves total population", {
  out <- whep::disaggregate_ussr(
    .ussr_supply_fixture(),
    .ussr_shares_fixture()
  )
  succ <- c("ARM-1991-2025", "RUS-1991-2014", "UKR-1991-2014")
  split <- dplyr::filter(out, .data$year == 1990L, .data$polity_code %in% succ)
  testthat::expect_equal(sum(split$population), 100)
  testthat::expect_setequal(split$polity_code, succ)
})

testthat::test_that("successors inherit the aggregate per-capita supply", {
  out <- whep::disaggregate_ussr(
    .ussr_supply_fixture(),
    .ussr_shares_fixture()
  )
  succ <- c("ARM-1991-2025", "RUS-1991-2014", "UKR-1991-2014")
  split <- dplyr::filter(out, .data$year == 1990L, .data$polity_code %in% succ)
  testthat::expect_equal(split$protein_g_cap_day, c(50, 50, 50))
  s1 <- dplyr::filter(split, .data$polity_code == "ARM-1991-2025")
  testthat::expect_equal(s1$population, 100 * 0.5)
})

testthat::test_that("the aggregate USSR row is gone only before the cutoff", {
  out <- whep::disaggregate_ussr(
    .ussr_supply_fixture(),
    .ussr_shares_fixture()
  )
  testthat::expect_equal(
    nrow(dplyr::filter(
      out,
      .data$year == 1990L,
      .data$polity_code == "F228-1945-1991"
    )),
    0L
  )
  post <- dplyr::filter(
    out,
    .data$year == 1995L,
    .data$polity_code == "F228-1945-1991"
  )
  testthat::expect_equal(post$population, 120)
  testthat::expect_equal(post$protein_g_cap_day, 55)
})

testthat::test_that("non-USSR pre-cutoff rows pass through untouched", {
  out <- whep::disaggregate_ussr(
    .ussr_supply_fixture(),
    .ussr_shares_fixture()
  )
  other <- dplyr::filter(
    out,
    .data$year == 1990L,
    .data$polity_code == "ROW-1850-2025"
  )
  testthat::expect_equal(other$population, 30)
  testthat::expect_equal(other$protein_g_cap_day, 40)
})

testthat::test_that("disaggregate_ussr emits polity_code and guards missing keys", {
  out_pol <- whep::disaggregate_ussr(
    .ussr_supply_fixture(),
    .ussr_shares_fixture()
  )
  testthat::expect_false("area_code" %in% names(out_pol))

  # Missing territorial key aborts at Boundary 1.
  testthat::expect_error(
    whep::disaggregate_ussr(
      dplyr::select(.ussr_supply_fixture(), -"polity_code"),
      .ussr_shares_fixture()
    ),
    class = "whep_missing_polity_key"
  )

  # Missing polity share columns abort cleanly.
  testthat::expect_error(
    whep::disaggregate_ussr(
      .ussr_supply_fixture(),
      dplyr::select(.ussr_shares_fixture(), -"ussr_polity_code")
    ),
    "ussr_polity_code"
  )
})
