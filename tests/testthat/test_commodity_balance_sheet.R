# Small crafted long CBS fixture, the shape the build pipeline actually
# produces. Supply is production plus import plus stock withdrawal; use is
# export plus food, feed, seed, processing, other uses and stock addition.
# Spain adds stock (positive `stock_variation`) and France withdraws from it
# (negative), so the split `.pivot_cbs_wide()` performs is on both sides of
# the identity rather than on the zero that satisfies it either way.
.make_cbs_long_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,         ~value,
    2000L, "ESP-1800-2025",          2511L, "production",       6000,
    2000L, "ESP-1800-2025",          2511L, "import",           1000,
    2000L, "ESP-1800-2025",          2511L, "export",            500,
    2000L, "ESP-1800-2025",          2511L, "food",             3000,
    2000L, "ESP-1800-2025",          2511L, "feed",             1500,
    2000L, "ESP-1800-2025",          2511L, "seed",              200,
    2000L, "ESP-1800-2025",          2511L, "processing",        500,
    2000L, "ESP-1800-2025",          2511L, "other_uses",        300,
    2000L, "ESP-1800-2025",          2511L, "stock_variation",  1000,
    2000L, "ESP-1800-2025",          2511L, "domestic_supply",  5500,
    2000L, "FRA-1919-2025",          2513L, "production",       3000,
    2000L, "FRA-1919-2025",          2513L, "import",            500,
    2000L, "FRA-1919-2025",          2513L, "export",            200,
    2000L, "FRA-1919-2025",          2513L, "food",             3000,
    2000L, "FRA-1919-2025",          2513L, "feed",              800,
    2000L, "FRA-1919-2025",          2513L, "seed",              100,
    2000L, "FRA-1919-2025",          2513L, "processing",        200,
    2000L, "FRA-1919-2025",          2513L, "other_uses",        200,
    2000L, "FRA-1919-2025",          2513L, "stock_variation", -1000,
    2000L, "FRA-1919-2025",          2513L, "domestic_supply",  4300
  )
}

# Primary production rows for the live-animal items the FAO sheet omits, so
# `.cbs_wide_core()` has livestock rows to append.
.make_livestock_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code,
    ~unit,               ~value,
    2000L, "ESP-1800-2025",          1096L,              NA,
    "heads",                100,
    2000L, "ESP-1800-2025",          1096L,              NA,
    "slaughtered_heads",     10,
    2000L, "ESP-1800-2025",          2735L,           1096L,
    "tonnes",                  2
  )
}

# A long CBS carrying a processing flow (wheat) and the production of the
# item it is processed into (non-food alcohol), which is what
# `build_processing_coefs()` calibrates its conversion factors against.
.make_proc_cbs_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,      ~value,
    2000L, "ESP-1800-2025",          2511L, "processing",    1000,
    2000L, "ESP-1800-2025",          2659L, "production",     200,
    2000L, "FRA-1919-2025",          2511L, "processing",     400,
    2000L, "FRA-1919-2025",          2659L, "production",      50
  )
}

.empty_livestock_trade <- function(livestock_items, ...) {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    import = numeric(),
    export = numeric()
  )
}

k_tolerance <- 1e-6

# Replaces "wide CBS has consistent supply-use balance", which recomputed
# both sides of the identity from an already-balanced hand-entered tibble and
# called no package function at all (whep#177). `.cbs_wide_core()` is the
# assembly `build_io_model()` consumes and had no test of its own: deleting
# its `bind_rows(livestock_cbs)` left the whole suite green.
testthat::test_that(".cbs_wide_core balances and keeps its livestock rows", {
  testthat::skip_if_not_installed("pointblank")
  local_mocked_bindings(
    .get_livestock_trade_totals = .empty_livestock_trade
  )

  wide <- .cbs_wide_core(
    .make_cbs_long_fixture(),
    .make_livestock_fixture(),
    2000L
  )

  # A row-wise balance check cannot see a row that is simply absent, so
  # assert the live-animal rows arrived before asserting they reconcile.
  testthat::expect_true(1096L %in% wide$item_cbs_code)
  testthat::expect_setequal(wide$item_cbs_code, c(2511L, 2513L, 1096L))

  balance <- whep::check_supply_use_balance(wide, tol = k_tolerance)
  testthat::expect_equal(nrow(balance), nrow(wide))
  testthat::expect_true(all(balance$balanced))

  pointblank::expect_col_vals_expr(
    wide,
    rlang::expr(
      dplyr::near(
        domestic_supply,
        food + feed + seed + processing + other_uses,
        tol = !!k_tolerance
      )
    )
  )
})

testthat::test_that(".pivot_cbs_wide splits stock variation by balance sign", {
  cbs_long <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2000L, "ESP-1800-2025", 10L, "production", 100,
    2000L, "ESP-1800-2025", 10L, "stock_variation", 30,
    2000L, "FRA-1919-2025", 10L, "production", 100,
    2000L, "FRA-1919-2025", 10L, "stock_variation", -20
  )

  result <- .pivot_cbs_wide(cbs_long) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_equal(result$stock_addition, c(30, 0))
  testthat::expect_equal(result$stock_withdrawal, c(0, 20))
})

testthat::test_that(".pivot_cbs_wide fills stock_variation as 0 when absent (#219)", {
  cbs_long <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
      2010L, "ESP-1800-2025", 100L, "production", 50,
      2010L, "ESP-1800-2025", 100L, "import", 5
    )

  result <- .pivot_cbs_wide(cbs_long)

  testthat::expect_equal(result$stock_addition, 0)
  testthat::expect_equal(result$stock_withdrawal, 0)
})

testthat::test_that(".pivot_cbs_wide aborts on a duplicate element key (#219)", {
  cbs_long <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
      2010L, "ESP-1800-2025", 100L, "production", 50,
      2010L, "ESP-1800-2025", 100L, "production", 20,
      2010L, "ESP-1800-2025", 100L, "stock_variation", 5
    )

  testthat::expect_error(.pivot_cbs_wide(cbs_long))
})

# Replaces "processing coefficients are internally consistent", which
# asserted the three conversion-factor identities against a hand-entered
# tibble that already satisfied them (whep#177). Swapping
# `initial_conversion_factor` and `final_conversion_factor` in
# `.format_proc_output()` left the whole suite green, because nothing called
# the real builder: `build_processing_coefs()` appeared in the suite only as
# `example = TRUE`, which returns a hardcoded tribble.
testthat::test_that("build_processing_coefs returns consistent coefficients", {
  testthat::skip_if_not_installed("pointblank")
  coefs <- build_processing_coefs(
    .make_proc_cbs_fixture(),
    start_year = 2000,
    end_year = 2000
  )

  # Both polities must survive the calibration joins; an absent row balances
  # vacuously.
  testthat::expect_setequal(
    coefs$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_equal(nrow(coefs), 2L)

  pointblank::expect_col_vals_expr(
    coefs,
    rlang::expr(
      dplyr::near(
        value_to_process * initial_conversion_factor,
        initial_value_processed,
        tol = !!k_tolerance
      )
    )
  )

  pointblank::expect_col_vals_expr(
    coefs,
    rlang::expr(
      dplyr::near(
        initial_value_processed * conversion_factor_scaling,
        final_value_processed,
        tol = !!k_tolerance
      )
    )
  )

  pointblank::expect_col_vals_expr(
    coefs,
    rlang::expr(
      dplyr::near(
        initial_conversion_factor * conversion_factor_scaling,
        final_conversion_factor,
        tol = !!k_tolerance
      )
    )
  )

  # What the per-area scaling is for: the calibrated processed output has to
  # reproduce the observed production of the processed item, area by area.
  # The globally calibrated factor alone does not -- it is one number for
  # both areas (0.1786 here, from a raw table fraction of 0.28), and the
  # per-area scaling that closes the gap differs between them (1.12 and
  # 0.70).
  observed <- .make_proc_cbs_fixture() |>
    dplyr::filter(element == "production") |>
    dplyr::select(year, polity_code, item_cbs_code, observed = value)

  testthat::expect_equal(
    coefs |>
      dplyr::select(
        year,
        polity_code,
        item_cbs_code = item_cbs_code_processed,
        final_value_processed
      ) |>
      dplyr::inner_join(
        observed,
        by = c("year", "polity_code", "item_cbs_code")
      ) |>
      dplyr::arrange(polity_code) |>
      dplyr::pull(final_value_processed),
    dplyr::arrange(observed, polity_code)$observed
  )
})

testthat::test_that("livestock CBS routes slaughter animals to processing", {
  local_mocked_bindings(
    .get_livestock_trade_totals = .empty_livestock_trade
  )

  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000L, "ESP-1800-2025", 1096L, NA, "heads", 100,
    2000L, "ESP-1800-2025", 1096L, NA, "slaughtered_heads", 10,
    2000L, "ESP-1800-2025", 2735L, 1096L, "tonnes", 2,
    2000L, "ESP-1800-2025", 946L, NA, "heads", 200,
    2000L, "ESP-1800-2025", 946L, NA, "slaughtered_heads", 20,
    2000L, "ESP-1800-2025", 2731L, 946L, "tonnes", 5
  )

  result <- get_livestock_cbs(primary)
  horse <- dplyr::filter(result, item_cbs_code == 1096L)
  buffalo <- dplyr::filter(result, item_cbs_code == 946L)

  testthat::expect_equal(horse$production, 10)
  testthat::expect_equal(horse$domestic_supply, 10)
  testthat::expect_equal(horse$other_uses, 0)
  testthat::expect_equal(horse$processing, 10)

  testthat::expect_equal(buffalo$production, 20)
  testthat::expect_equal(buffalo$domestic_supply, 20)
  testthat::expect_equal(buffalo$processing, 20)
  testthat::expect_equal(buffalo$other_uses, 0)
})

testthat::test_that(".map_livestock_trade_polities resolves FAO codes to canonical polities", {
  # With buckets unfolded (#680) and Policy 11 (#1674), raw FAOSTAT area_code
  # 62 (Ethiopia PDR in 1990) resolves to ETH-1952-1993 alongside USA-1959-2025,
  # never collapsing onto post-1993 ETH-1993-2025.
  btd <- tibble::tribble(
    ~year, ~from_code, ~to_code, ~item_cbs_code, ~unit, ~value,
    1990L, 62L, 231L, 1096L, "heads", 30,
    1990L, 231L, 62L, 1096L, "heads", 10
  )

  mapped <- .map_livestock_trade_polities(btd)

  testthat::expect_setequal(
    mapped$from_code,
    c("ETH-1952-1993", "USA-1959-2025")
  )
  testthat::expect_setequal(
    mapped$to_code,
    c("USA-1959-2025", "ETH-1952-1993")
  )
  testthat::expect_false(any(mapped$from_code == "ETH-1993-2025"))
  testthat::expect_false(any(mapped$to_code == "ETH-1993-2025"))
})

testthat::test_that("livestock trade reconciles with polity-coded slaughter (Ethiopia)", {
  # In 2000 both bilateral trade and slaughter report Ethiopia under its
  # canonical polity_code ETH-1993-2025 (#680, #1674).
  local_mocked_bindings(
    whep_read_file = function(...) NULL,
    .clean_bilateral_trade = function(...) {
      tibble::tribble(
        ~year, ~from_code, ~to_code, ~item_cbs_code, ~unit, ~value,
        2000L, 238L, 231L, 1096L, "heads", 30,
        2000L, 231L, 238L, 1096L, "heads", 10
      )
    }
  )

  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000L, "ETH-1993-2025", 2735L, 1096L, "tonnes", 2,
    2000L, "ETH-1993-2025", 1096L, NA, "slaughtered_heads", 100
  )

  # USA trades this item but has no slaughtered_heads row of its own, so
  # building the CBS warns about it (whep#168).
  testthat::expect_warning(result <- get_livestock_cbs(primary))
  ethiopia <- dplyr::filter(
    result,
    item_cbs_code == 1096L,
    polity_code == "ETH-1993-2025"
  )

  # Live-animal trade now matches the polity-coded slaughter row.
  testthat::expect_equal(ethiopia$polity_code, "ETH-1993-2025")
  testthat::expect_equal(ethiopia$import, 10)
  testthat::expect_equal(ethiopia$export, 30)
  # Production is slaughtered plus export less import, so 100 plus 30 less 10.
  testthat::expect_equal(ethiopia$production, 120)
  # Domestic supply is production plus import less export, so 120 plus 10 less 30.
  testthat::expect_equal(ethiopia$domestic_supply, 100)

  # The USA side of the trade has no slaughter row of its own for this item --
  # it must still survive as a trade-only row (whep#168) instead of being
  # dropped by the join, with slaughtered treated as 0.
  usa <- dplyr::filter(
    result,
    item_cbs_code == 1096L,
    polity_code == "USA-1959-2025"
  )
  testthat::expect_equal(nrow(usa), 1L)
  testthat::expect_equal(usa$import, 30)
  testthat::expect_equal(usa$export, 10)
  # No slaughter row for the USA side of this trade, so production (animals
  # raised in country) is clamped to 0 and the imports sit as domestic supply:
  # 0 (slaughtered) + 10 (export) - 30 (import), clamped, then + 30 - 10.
  testthat::expect_equal(usa$production, 0)
  testthat::expect_equal(usa$domestic_supply, 20)
})

testthat::test_that("livestock trade survives when the importer has no slaughter row (#168)", {
  # FRA imports live horses (item 1096) and never slaughters any itself for
  # that item -- it has no `slaughtered_heads` row at all, only a trade row.
  # ESP slaughters and exports. FRA's import volume must still enter the CBS
  # instead of vanishing because it has no matching `slaughtered` row.
  local_mocked_bindings(
    .get_livestock_trade_totals = function(livestock_items, ...) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
        2000L, "ESP-1800-2025", 1096L,          0,       30,
        2000L, "FRA-1919-2025", 1096L,          30,      0
      )
    }
  )

  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~unit, ~value,
    2000L, "ESP-1800-2025", 1096L,          NA,              "slaughtered_heads", 100,
    2000L, "ESP-1800-2025", 2735L,          1096L,           "tonnes",            2
  )

  testthat::expect_warning(result <- get_livestock_cbs(primary))
  importer <- dplyr::filter(
    result,
    polity_code == "FRA-1919-2025",
    item_cbs_code == 1096L
  )

  testthat::expect_equal(nrow(importer), 1L)
  testthat::expect_equal(importer$import, 30)
  testthat::expect_equal(importer$production, 0)
  testthat::expect_equal(importer$domestic_supply, 30)
})

# whep#762 -- trade recovery must be reachable from the cached build chain,
# which is the only path the IO model, the extensions and the nourishment axis
# take. Before this, build_commodity_balances() was the sole entry point that
# could select it, so the recovered CBS could not be carried into a build.
testthat::test_that("get_wide_cbs takes and validates trade_recovery", {
  testthat::expect_true(
    "trade_recovery" %in% names(formals(whep::get_wide_cbs))
  )
  # Validated before any build is started, so a typo aborts offline rather
  # than after a several-minute read.
  testthat::expect_error(
    whep::get_wide_cbs(example = TRUE, trade_recovery = "net-import")
  )
  testthat::expect_no_error(
    whep::get_wide_cbs(example = TRUE, trade_recovery = "none")
  )
})

testthat::test_that("every CBS entry point defaults to trade recovery", {
  # whep#762, whep#1450: the default is `"byproduct_residual"`, and it has to
  # be the default of every entry point into the shared chain, or a footprint
  # built through build_io_model() and a nourishment axis read through
  # get_wide_cbs() would describe two different CBSs without either caller
  # asking for that.
  seen <- character()
  testthat::local_mocked_bindings(
    .cached_cbs_built = function(years, trade_recovery) {
      seen <<- c(seen, trade_recovery)
      rlang::abort("chain reached", class = "whep_chain_probe")
    },
    .package = "whep"
  )

  testthat::expect_error(
    whep::get_wide_cbs(years = 2010),
    class = "whep_chain_probe"
  )
  testthat::expect_error(
    whep::get_processing_coefs(years = 2010),
    class = "whep_chain_probe"
  )
  testthat::expect_error(
    whep::build_io_model(years = 2010),
    class = "whep_chain_probe"
  )
  testthat::expect_equal(seen, rep("byproduct_residual", 3))
  testthat::expect_equal(
    whep::cbs_options()$trade_recovery,
    "byproduct_residual"
  )
})

testthat::test_that("get_wide_cbs threads trade_recovery into the chain", {
  seen <- NULL
  testthat::local_mocked_bindings(
    .cached_cbs_built = function(years, trade_recovery = "none") {
      seen <<- trade_recovery
      rlang::abort("chain reached", class = "whep_chain_probe")
    },
    .package = "whep"
  )

  testthat::expect_error(
    whep::get_wide_cbs(years = 2010, trade_recovery = "none"),
    class = "whep_chain_probe"
  )
  testthat::expect_equal(seen, "none")
})

testthat::test_that("get_processing_coefs takes trade_recovery", {
  testthat::expect_true(
    "trade_recovery" %in% names(formals(whep::get_processing_coefs))
  )
  testthat::expect_error(
    whep::get_processing_coefs(example = TRUE, trade_recovery = "net-import")
  )

  seen <- NULL
  testthat::local_mocked_bindings(
    .cached_cbs_built = function(years, trade_recovery = "none") {
      seen <<- trade_recovery
      rlang::abort("chain reached", class = "whep_chain_probe")
    },
    .package = "whep"
  )

  testthat::expect_error(
    whep::get_processing_coefs(years = 2010, trade_recovery = "none"),
    class = "whep_chain_probe"
  )
  testthat::expect_equal(seen, "none")
})

# whep#1092: the live-animal trade the livestock balance rests on was
# filtered to `unit == "heads"`, which is only half of FAOSTAT's live-animal
# vocabulary. The small species -- broiler chickens, turkeys, ducks, geese,
# rabbits, rodents -- are reported in `1000 Head` and were dropped whole, so
# `production = slaughtered + export - import` collapsed to `slaughtered`.
.fake_livestock_btd <- function() {
  tibble::tribble(
    ~area_code, ~area_code_partner, ~year, ~element, ~item_cbs_code, ~unit,       ~value,
    231L,       9L,                 2010L, "export", 961L,           "Head",      40,
    231L,       9L,                 2010L, "export", 1053L,          "1000 Head", 5,
    231L,       9L,                 2010L, "export", 1181L,          "No",        7
  )
}

testthat::test_that("livestock trade keeps FAOSTAT's '1000 Head' rows", {
  local_mocked_bindings(
    whep_read_file = function(...) .fake_livestock_btd()
  )

  testthat::expect_warning(
    totals <- .get_livestock_trade_totals(c(961L, 1053L)),
    class = "whep_unhandled_trade_unit"
  )

  chickens <- dplyr::filter(totals, item_cbs_code == 1053L)
  cattle <- dplyr::filter(totals, item_cbs_code == 961L)

  # 5 thousand head of live broilers become 5,000 head; the `Head` row is
  # carried at face value, as it always was.
  testthat::expect_equal(sum(chickens$export, na.rm = TRUE), 5000)
  testthat::expect_equal(sum(cattle$export, na.rm = TRUE), 40)
})

testthat::test_that("'drop' reproduces the pre-#1092 livestock trade", {
  local_mocked_bindings(
    whep_read_file = function(...) .fake_livestock_btd()
  )

  testthat::expect_warning(
    totals <- .get_livestock_trade_totals(c(961L, 1053L), "drop"),
    class = "whep_unhandled_trade_unit"
  )

  testthat::expect_false(1053L %in% totals$item_cbs_code)
  testthat::expect_equal(sum(totals$export, na.rm = TRUE), 40)
})

testthat::test_that("'abort' is not swallowed by the read's tryCatch", {
  # The unit refusal is a deliberate stop, not a failed read, so it must
  # not degrade into "Could not read bilateral trade for livestock".
  local_mocked_bindings(
    whep_read_file = function(...) .fake_livestock_btd()
  )

  testthat::expect_error(
    .get_livestock_trade_totals(c(961L, 1053L), "abort"),
    class = "whep_unhandled_trade_unit"
  )
})

testthat::test_that(".get_livestock_trade_totals aborts on read error instead of returning zero", {
  local_mocked_bindings(
    whep_read_file = function(...) cli::cli_abort("simulated pin read failure")
  )

  testthat::expect_error(
    .get_livestock_trade_totals(c(961L, 1053L)),
    class = "whep_livestock_trade_read_error"
  )
})

testthat::test_that("get_livestock_cbs rejects an unknown head method", {
  testthat::expect_error(
    get_livestock_cbs(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        live_anim_code = integer(),
        unit = character(),
        value = numeric()
      ),
      method_head_units = "rescale"
    ),
    class = "rlang_error"
  )
})

# The wide CBS binds head-counted live-animal rows onto the tonnes CBS, so a
# row's denomination has to travel with it (whep#1055). Each row's `unit` is
# set by the builder that produced it: the mass-only long CBS, or
# `get_livestock_cbs()`.
testthat::test_that("the wide CBS says which rows are head counts (#1055)", {
  testthat::skip_if_not_installed("pointblank")
  local_mocked_bindings(
    .get_livestock_trade_totals = .empty_livestock_trade
  )

  wide <- .cbs_wide_core(
    .make_cbs_long_fixture(),
    .make_livestock_fixture(),
    2000L
  )

  pointblank::expect_col_vals_not_null(wide, "unit")
  pointblank::expect_col_vals_in_set(wide, "unit", c("tonnes", "heads"))
  units <- wide |>
    dplyr::distinct(item_cbs_code, unit) |>
    dplyr::arrange(item_cbs_code)
  testthat::expect_equal(units$item_cbs_code, c(1096L, 2511L, 2513L))
  testthat::expect_equal(units$unit, c("heads", "tonnes", "tonnes"))
})

testthat::test_that("get_livestock_cbs labels its rows as heads (#1055)", {
  testthat::skip_if_not_installed("pointblank")
  local_mocked_bindings(
    .get_livestock_trade_totals = .empty_livestock_trade
  )

  result <- get_livestock_cbs(.make_livestock_fixture())

  testthat::expect_gt(nrow(result), 0L)
  pointblank::expect_col_vals_equal(result, "unit", "heads")
})

# `.normalise_feed_cbs()` and `.sjr_cbs_food()` sum `feed` / `food` over items
# in tonnes. They are safe on the wide CBS only because head rows carry none
# of either, so pin that: a head row with food or feed would be added to
# tonnes by every reader that does not check `unit` (whep#1055).
testthat::test_that("head-count CBS rows carry no food or feed (#1055)", {
  local_mocked_bindings(
    .get_livestock_trade_totals = .empty_livestock_trade
  )

  wide <- .cbs_wide_core(
    .make_cbs_long_fixture(),
    .make_livestock_fixture(),
    2000L
  )
  heads <- dplyr::filter(wide, unit == "heads")

  testthat::expect_gt(nrow(heads), 0L)
  testthat::expect_true(all(heads$food == 0))
  testthat::expect_true(all(heads$feed == 0))
})

testthat::test_that("the wide CBS aborts on one item in two units (#1055)", {
  # A live-animal code reaching the tonnes CBS as well as the livestock
  # builder would carry one item in both denominations.
  local_mocked_bindings(
    .get_livestock_trade_totals = .empty_livestock_trade
  )
  long <- .make_cbs_long_fixture() |>
    dplyr::mutate(
      item_cbs_code = dplyr::if_else(item_cbs_code == 2513L, 1096L, 2511L)
    )

  testthat::expect_error(
    .cbs_wide_core(long, .make_livestock_fixture(), 2000L),
    "mixes 2 units"
  )
})

# whep#1149 -- FAOSTAT splits pig slaughter between 1049 "Swine, market" and
# 1051 "Swine, breeding" by stock share, and every pig product keys its live
# animal on 1049, as does live-pig trade (1034 -> 1049). The breeding share
# of slaughter must land on the live-pig balance, not vanish from it.
testthat::test_that("breeding-swine slaughter counts toward live pigs (#1149)", {
  local_mocked_bindings(
    .get_livestock_trade_totals = function(livestock_items, ...) {
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
        2000L, "ESP-1800-2025",          1049L,      5,      15
      )
    }
  )

  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code,               ~unit, ~value,
    2000L, "ESP-1800-2025",          1049L,              NA, "slaughtered_heads",     90,
    2000L, "ESP-1800-2025",          1051L,              NA, "slaughtered_heads",     10,
    2000L, "ESP-1800-2025",          1049L,              NA,             "heads",     60,
    2000L, "ESP-1800-2025",          1051L,              NA,             "heads",      6,
    2000L, "ESP-1800-2025",          2733L,           1049L,            "tonnes",      8
  )

  result <- get_livestock_cbs(primary)
  pigs <- dplyr::filter(result, item_cbs_code == 1049L)

  # 90 + 10 slaughtered, plus 15 exported, less 5 imported.
  testthat::expect_equal(pigs$production, 110)
  testthat::expect_equal(pigs$domestic_supply, 100)
  # The fold does not open a live-animal balance of its own for 1051.
  testthat::expect_false(1051L %in% result$item_cbs_code)
  # No slaughtered head is lost between production and the balance.
  slaughtered <- primary |>
    dplyr::filter(unit == "slaughtered_heads") |>
    dplyr::pull(value) |>
    sum()
  testthat::expect_equal(
    sum(result$production + result$import - result$export),
    slaughtered
  )
})

# whep#1237 -- FAOSTAT slaughter for cattle (866) and chickens (1057) is split
# by stock share between 961/960 and 1053/1052, but beef and poultry meat key
# their live animal on 961/1053, as does live-animal trade. The dairy-cow and
# layer share of slaughter must not vanish from the live-animal balance.
.make_cull_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code,               ~unit, ~value,
    2000L, "ESP-1800-2025",           961L,              NA, "slaughtered_heads",     80,
    2000L, "ESP-1800-2025",           960L,              NA, "slaughtered_heads",     20,
    2000L, "ESP-1800-2025",          1053L,              NA, "slaughtered_heads",    700,
    2000L, "ESP-1800-2025",          1052L,              NA, "slaughtered_heads",    300,
    2000L, "ESP-1800-2025",          2731L,            961L,            "tonnes",     30,
    2000L, "ESP-1800-2025",          2734L,           1053L,            "tonnes",      2
  )
}

.mock_cattle_trade <- function(livestock_items, ...) {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~import, ~export,
    2000L, "ESP-1800-2025",           961L,      5,      15
  )
}

testthat::test_that("dairy and layer cull count toward live cattle and chickens (#1237)", {
  testthat::skip_if_not_installed("pointblank")
  local_mocked_bindings(.get_livestock_trade_totals = .mock_cattle_trade)
  primary <- .make_cull_fixture()

  result <- get_livestock_cbs(primary)
  cattle <- dplyr::filter(result, item_cbs_code == 961L)
  chickens <- dplyr::filter(result, item_cbs_code == 1053L)

  # 80 + 20 slaughtered, plus 15 exported, less 5 imported.
  testthat::expect_equal(cattle$production, 110)
  testthat::expect_equal(cattle$domestic_supply, 100)
  testthat::expect_equal(chickens$production, 1000)
  testthat::expect_false(any(c(960L, 1052L) %in% result$item_cbs_code))
  pointblank::expect_col_vals_equal(result, "method_cull", "fold")
  # No slaughtered head is lost between production and the balance.
  slaughtered <- primary |>
    dplyr::filter(unit == "slaughtered_heads") |>
    dplyr::pull(value) |>
    sum()
  testthat::expect_equal(
    sum(result$production + result$import - result$export),
    slaughtered
  )
})

testthat::test_that("method_cull = 'separate' keeps the cull on 960/1052 (#1237)", {
  testthat::skip_if_not_installed("pointblank")
  local_mocked_bindings(.get_livestock_trade_totals = .mock_cattle_trade)

  result <- get_livestock_cbs(.make_cull_fixture(), method_cull = "separate")
  by_item <- dplyr::arrange(result, item_cbs_code)

  testthat::expect_equal(by_item$item_cbs_code, c(960L, 961L, 1052L, 1053L))
  # The sub-item holds its cull and no trade; trade stays on the meat sector.
  testthat::expect_equal(by_item$production, c(20, 90, 300, 700))
  testthat::expect_equal(by_item$import, c(0, 5, 0, 0))
  testthat::expect_equal(by_item$processing, c(20, 80, 300, 700))
  pointblank::expect_col_vals_equal(result, "method_cull", "separate")
  # Same total slaughter under either method.
  testthat::expect_equal(
    sum(result$production + result$import - result$export),
    1100
  )
})

testthat::test_that("the swine fold does not depend on method_cull (#1237)", {
  local_mocked_bindings(.get_livestock_trade_totals = .empty_livestock_trade)
  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code,               ~unit, ~value,
    2000L, "ESP-1800-2025",          1049L,              NA, "slaughtered_heads",     90,
    2000L, "ESP-1800-2025",          1051L,              NA, "slaughtered_heads",     10,
    2000L, "ESP-1800-2025",          2733L,           1049L,            "tonnes",      8
  )

  separate <- get_livestock_cbs(primary, method_cull = "separate")

  testthat::expect_equal(separate$item_cbs_code, 1049L)
  testthat::expect_equal(separate$production, 100)
})

testthat::test_that("the wide CBS records the cull method on head rows only (#1237)", {
  testthat::skip_if_not_installed("pointblank")
  local_mocked_bindings(.get_livestock_trade_totals = .empty_livestock_trade)

  wide <- .cbs_wide_core(
    .make_cbs_long_fixture(),
    .make_livestock_fixture(),
    2000L
  )

  heads <- dplyr::filter(wide, unit == "heads")
  tonnes <- dplyr::filter(wide, unit == "tonnes")
  testthat::expect_gt(nrow(heads), 0L)
  pointblank::expect_col_vals_equal(heads, "method_cull", "fold")
  testthat::expect_true(all(is.na(tonnes$method_cull)))
})

testthat::test_that("get_livestock_cbs rejects an unknown cull method (#1237)", {
  testthat::expect_error(
    get_livestock_cbs(.make_cull_fixture(), method_cull = "drop"),
    class = "rlang_error"
  )
})

.cbs_empty_reader <- function(...) tibble::tibble()
.cbs_skip_transform <- function(x, ...) x

testthat::test_that("CBS readers carry the historical mix into scoped intake", {
  # Only unrelated inputs and balancing are stubbed. The residue reader,
  # backcast, input assembly, public formatting, caching and feed wiring run.
  testthat::local_mocked_bindings(
    # Palm inputs are unrelated to this residue-only source combination.
    .cbs_palm_support = function(...) NULL,
    .extract_cb = .cbs_empty_reader,
    .extract_fao = .cbs_empty_reader,
    .fbs_rebase_factors = .cbs_empty_reader,
    .warn_fbs_rebase_absent = .cbs_empty_reader,
    .cbs_silk_mass_basis = .cbs_skip_transform,
    .cbs_tobacco_leaf_use = .cbs_skip_transform,
    .read_fao_trade = .cbs_empty_reader,
    .trade_silk_mass_basis = .cbs_skip_transform,
    .read_fishstat_trade = .cbs_empty_reader,
    .read_historical_trade = .cbs_empty_reader,
    .read_gdp_pop = .cbs_empty_reader,
    .primary_to_cbs = .cbs_empty_reader,
    .primary_to_cbs_area = .cbs_empty_reader,
    .read_land_areas_wide = .cbs_empty_reader,
    get_primary_residues = function(...) .fi_residue_history(),
    .cbs_combine_sources = function(inputs, bucket_coverage) {
      inputs$residue_backcast
    },
    .prepare_historical_cbs = .cbs_empty_reader,
    .cbs_extend_historical = .cbs_skip_transform,
    .aggregate_fao_trade_to_cbs = .cbs_skip_transform,
    .mass_only_trade = .cbs_skip_transform,
    .fix_cbs = .cbs_skip_transform,
    .qc_supply_use_balance = .cbs_empty_reader,
    .cached_cbs_primary_prod = .fi_residue_crops,
    .cache_get = function(key, expr, ...) expr,
    get_livestock_cbs = function(...) {
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        unit = character(),
        feed = double()
      )
    }
  )
  long <- whep::build_commodity_balances(
    .fi_residue_crops(),
    start_year = 1955L,
    end_year = 1961L
  )
  expected <- whep:::.backcast_crop_residues(
    .fi_residue_history(),
    .fi_residue_crops(),
    1955L
  ) |>
    dplyr::bind_rows(.fi_residue_history()) |>
    whep:::.residue_feed_kgdm()
  testthat::expect_equal(
    dplyr::arrange(attr(long, "residue_feed_kgdm"), .data$year),
    dplyr::arrange(expected, .data$year)
  )
  wide <- whep::get_wide_cbs(years = 1955L)
  testthat::expect_equal(unique(wide$year), 1955L)
  testthat::expect_equal(
    dplyr::arrange(attr(wide, "residue_feed_kgdm"), .data$year),
    dplyr::arrange(expected, .data$year)
  )
  kgdm <- whep:::.with_residue_kgdm(list(), NULL, wide)$residue_kgdm
  avail <- whep:::.build_feed_avail_national(wide, residue_kgdm = kgdm)
  content <- expected$residue_kgdm_kgfm[expected$year == 1955L]
  testthat::expect_equal(nrow(avail), 1L)
  testthat::expect_gt(sum(avail$avail_dm_t), 0)
  testthat::expect_equal(sum(avail$avail_dm_t), sum(wide$feed) * content * 0.9)
})

testthat::test_that("wide CBS and supply-use balance run natively on polity_code", {
  polity_trade <- function(
    livestock_items,
    method_head_units = "convert",
    ...
  ) {
    tibble::tribble(
      ~year, ~polity_code,     ~item_cbs_code, ~import, ~export,
      2000L, "ESP-1800-2025",  961L,           5,       15
    )
  }

  cbs_long_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2000L, "ESP-1800-2025", 2511L,          "production",      100,
    2000L, "ESP-1800-2025", 2511L,          "import",          20,
    2000L, "ESP-1800-2025", 2511L,          "export",          10,
    2000L, "ESP-1800-2025", 2511L,          "food",            80,
    2000L, "ESP-1800-2025", 2511L,          "seed",            10,
    2000L, "ESP-1800-2025", 2511L,          "other_uses",      20,
    2000L, "ESP-1800-2025", 2511L,          "stock_variation", 0,
    2000L, "ESP-1800-2025", 2511L,          "domestic_supply", 110
  )
  primary_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~unit,               ~value,
    2000L, "ESP-1800-2025", 961L,           NA_integer_,     "slaughtered_heads", 100,
    2000L, "ESP-1800-2025", 2731L,          961L,            "tonnes",            30
  )
  cbs_long_area <- dplyr::mutate(
    dplyr::select(cbs_long_pol, -"polity_code"),
    area_code = 203L
  )
  primary_area <- dplyr::mutate(
    dplyr::select(primary_pol, -"polity_code"),
    area_code = 203L
  )

  testthat::local_mocked_bindings(
    .get_livestock_trade_totals = polity_trade
  )
  wide_pol <- whep:::.cbs_long_to_wide(cbs_long_pol, primary_pol, 2000L)
  wide_from_area <- whep:::.cbs_long_to_wide(cbs_long_area, primary_area, 2000L)

  testthat::expect_false("area_code" %in% names(wide_pol))
  testthat::expect_true("polity_code" %in% names(wide_pol))
  testthat::expect_equal(unique(wide_pol$polity_code), "ESP-1800-2025")
  testthat::expect_equal(
    unique(wide_pol$reporting_polity_code),
    "ESP-1800-2025"
  )

  bal_pol <- whep::check_supply_use_balance(wide_pol)
  testthat::expect_true(all(bal_pol$balanced))
  testthat::expect_equal(unique(bal_pol$reporting_polity_code), "ESP-1800-2025")

  testthat::expect_equal(
    dplyr::arrange(wide_pol, .data$item_cbs_code),
    dplyr::arrange(wide_from_area, .data$item_cbs_code)
  )
})

testthat::test_that(".pivot_cbs_wide handles empty, NA stock_variation, and triple duplicates", {
  empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = numeric()
  )
  out_empty <- whep:::.pivot_cbs_wide(empty)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(
    names(out_empty),
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "stock_addition",
      "stock_withdrawal"
    )
  )
  testthat::expect_null(attr(out_empty, ".internal.selfref"))

  with_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2000L, "ESP-1800-2025", 2511L,          "production",      10,
    2000L, "ESP-1800-2025", 2511L,          "stock_variation", NA_real_,
    2000L, "ESP-1800-2025", 2513L,          "production",      20,
    2000L, "ESP-1800-2025", 2513L,          "stock_variation", -5
  )
  out_na <- whep:::.pivot_cbs_wide(with_na)
  testthat::expect_true(is.na(out_na$stock_addition[
    out_na$item_cbs_code == 2511L
  ]))
  testthat::expect_equal(
    out_na$stock_withdrawal[out_na$item_cbs_code == 2513L],
    5
  )
  testthat::expect_null(attr(out_na, ".internal.selfref"))

  triple <- tibble::tibble(
    year = c(2000L, 2000L, 2000L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 2511L, 2511L),
    element = c("production", "production", "production"),
    value = c(1, 2, 3)
  )
  testthat::expect_error(
    whep:::.pivot_cbs_wide(triple),
    "found 1 duplicate"
  )
})

testthat::test_that("get_wide_cbs forwards cbs_options and rejects conflicting trade_recovery", {
  seen <- list()
  testthat::local_mocked_bindings(
    .cached_cbs_built = function(years, trade_recovery, options = NULL) {
      seen <<- list(
        years = years,
        trade_recovery = trade_recovery,
        options = options
      )
      rlang::abort("chain reached", class = "whep_chain_probe")
    },
    .package = "whep"
  )

  opts <- whep::cbs_options(
    trade_recovery = "net_import",
    method_balance = "stone_byron_discrepancy"
  )
  testthat::expect_error(
    whep::get_wide_cbs(years = 2010L, options = opts),
    class = "whep_chain_probe"
  )
  testthat::expect_identical(seen$trade_recovery, "net_import")
  testthat::expect_identical(
    seen$options$method_balance,
    "stone_byron_discrepancy"
  )

  testthat::expect_error(
    whep::get_wide_cbs(
      years = 2010L,
      trade_recovery = "none",
      options = opts
    ),
    "conflicts"
  )
})

testthat::test_that(".cbs_wide_core propagates method_balance and zeroes livestock account columns", {
  long_sb <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,              ~value, ~method_balance,
    2000L, "ESP-1800-2025", 2511L,          "production",          1000,   "stone_byron_discrepancy",
    2000L, "ESP-1800-2025", 2511L,          "food",                940,    "stone_byron_discrepancy",
    2000L, "ESP-1800-2025", 2511L,          "losses",              40,     "stone_byron_discrepancy",
    2000L, "ESP-1800-2025", 2511L,          "domestic_supply",     980,    "stone_byron_discrepancy",
    2000L, "ESP-1800-2025", 2511L,          "balance_discrepancy", 20,     "stone_byron_discrepancy"
  )
  prim <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~unit,              ~value,
    2000L, "ESP-1800-2025", 2731L,          961L,            "tonnes",           500,
    2000L, "ESP-1800-2025", 961L,           NA_integer_,     "slaughtered_heads", 100
  )
  testthat::local_mocked_bindings(
    .get_livestock_trade_totals = function(livestock_items, ...) {
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        import = numeric(),
        export = numeric()
      )
    },
    .package = "whep"
  )

  wide <- suppressMessages(whep:::.cbs_wide_core(long_sb, prim, 2000L))
  crop_row <- wide[wide$unit == "tonnes", ]
  live_row <- wide[wide$unit == "heads", ]
  testthat::expect_identical(crop_row$method_balance, "stone_byron_discrepancy")
  testthat::expect_true(is.na(live_row$method_balance))
  testthat::expect_equal(live_row$balance_discrepancy, 0)
  testthat::expect_equal(live_row$losses, 0)

  bal <- whep::check_supply_use_balance(wide)
  testthat::expect_true(all(bal$accounting_balanced))
})

testthat::test_that("CBS source helpers drop area and never split on label (#731)", {
  primary <- tibble::tribble(
    ~year, ~polity_code,     ~item_prod_code, ~item_cbs_code, ~unit,    ~value, ~fao_flag,
    2015L, "ESP-1800-2025",  "15",            2511L,          "tonnes", 100,    "A",
    2015L, "UNKNOWN-9999",   "15",            2511L,          "tonnes", 50,     "A"
  )
  prim_cbs <- whep:::.primary_to_cbs(primary)
  testthat::expect_false("area" %in% names(prim_cbs))
  testthat::expect_identical(unique(prim_cbs$polity_code), "ESP-1800-2025")
  testthat::expect_equal(prim_cbs$value, 100)

  cbs_trade <- tibble::tribble(
    ~item_code_trade, ~item_cbs,
    100L,             "Molasses",
    826L,             "Tobacco"
  )
  items <- tibble::tribble(
    ~item_cbs,  ~item_cbs_code, ~comm_group,
    "Molasses", 2544L,          "Sweeteners",
    "Tobacco",  2659L,          "Stimulants"
  )
  trade_two_labels <- tibble::tribble(
    ~year, ~area,        ~polity_code,    ~item_code_trade, ~element, ~unit, ~value,
    2015L, "Spain",      "ESP-1800-2025", 100L,             "import", "t",   40,
    2015L, "Spain old",  "ESP-1800-2025", 100L,             "import", "t",   60
  )
  res_tr <- whep:::.get_traded_residues(trade_two_labels, cbs_trade, items)
  testthat::expect_false("area" %in% names(res_tr))
  testthat::expect_identical(nrow(res_tr), 1L)
  testthat::expect_equal(res_tr$value, 100)

  cbs_new_two_labels <- tibble::tribble(
    ~year, ~area,        ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~unit,  ~value,
    2015L, "Spain",      "ESP-1800-2025", "Tobacco", 826L,           "production", "TRUE", 30,
    2015L, "Spain old",  "ESP-1800-2025", "Tobacco", 826L,           "production", "TRUE", 50
  )
  res_ft <- whep:::.get_fiber_tobacco(cbs_new_two_labels, cbs_trade, items)
  testthat::expect_false("area" %in% names(res_ft))
  testthat::expect_identical(nrow(res_ft), 1L)
  testthat::expect_equal(res_ft$value, 80)

  hist_pin <- data.table::data.table(
    iso3 = c("ESP", "FRA"),
    year = c(1950L, 1950L),
    item_code = c(15, 15),
    measurement = c("1000 MT", "1000 MT"),
    value = c(10, 5)
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(hist_pin)
    }
  )
  hist_tr <- whep:::.read_historical_trade()
  testthat::expect_false("area" %in% names(hist_tr))
  testthat::expect_gt(nrow(hist_tr), 0L)
})

testthat::test_that("CBS build drops area at source entry and keeps area-free palm kernels (#731)", {
  empty_src <- tibble::tibble(
    year = integer(),
    area = character(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    unit = character(),
    value = numeric(),
    fao_flag = character()
  )
  fbs_old <- tibble::tribble(
    ~year, ~area,      ~polity_code,    ~item_cbs,        ~item_cbs_code, ~element,     ~unit,    ~value, ~fao_flag,
    2013L, "Malaysia", "MYS-1965-2025", "Palm kernels",   2562L,          "processing", "tonnes", 4000,   "A",
    2013L, "Malaysia", "MYS-1965-2025", "Palmkernel Oil", 2576L,          "production", "tonnes", 2000,   "A",
    2013L, "Malaysia", "MYS-1965-2025", "Wheat",          2511L,          "food",       "tonnes", 100,    "A"
  )
  fbs_new <- tibble::tribble(
    ~year, ~area,      ~polity_code,    ~item_cbs,        ~item_cbs_code, ~element,     ~unit,    ~value, ~fao_flag,
    2014L, "Malaysia", "MYS-1965-2025", "Palmkernel Oil", 2576L,          "production", "tonnes", 2200,   "A",
    2014L, "Malaysia", "MYS-1965-2025", "Wheat",          2511L,          "food",       "tonnes", 120,    "A"
  )
  inputs <- list(
    fbs_new = fbs_new,
    fbs_old = fbs_old,
    cbs_animals = empty_src,
    cbs_crops = empty_src,
    cbs_new = empty_src,
    fao_trade = tibble::tibble(
      year = integer(),
      area = character(),
      polity_code = character(),
      item_code_trade = integer(),
      element = character(),
      unit = character(),
      value = numeric()
    ),
    primary_cbs = empty_src,
    crop_residues = empty_src,
    trade_hist = empty_src,
    fbs_rebase = NULL
  )

  cbs_raw0 <- whep:::.cbs_combine_sources(inputs)
  testthat::expect_false("area" %in% names(cbs_raw0))
  pk_2014 <- dplyr::filter(
    tibble::as_tibble(cbs_raw0),
    .data$year == 2014L,
    .data$item_cbs_code == 2562L,
    .data$element == "processing"
  )
  testthat::expect_identical(nrow(pk_2014), 1L)
  testthat::expect_equal(pk_2014$value, 4400)

  # Binding area-free cbs_raw0 with historical_rows (which carry area) must
  # keep cbs_raw0 area-free and never drop unlabelled FAOSTAT rows.
  hist_rows <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs, ~item_cbs_code, ~element,     ~source,           ~value,
    1950L, "ESP-1800-2025", "Spain", "Wheat",   2511L,          "production", "historical_test", 500
  )
  collapsed <- dplyr::bind_rows(tibble::as_tibble(cbs_raw0), hist_rows) |>
    whep:::.collapse_cbs_observations()
  testthat::expect_false("area" %in% names(collapsed))
  testthat::expect_true("MYS-1965-2025" %in% collapsed$polity_code)
  testthat::expect_true("ESP-1800-2025" %in% collapsed$polity_code)

  # Binding area-carrying residue_backcast inside .cbs_extend_historical() must
  # keep the output area-free and preserve all pre-1962 rows.
  ext_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,           ~item_cbs_code, ~element,     ~source,        ~value,
    1960L, "ESP-1800-2025", "Wheat and products", 2511L,         "production", "FAOSTAT_prod", 100,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "production", "FAOSTAT_prod", 110,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "food",       "FAOSTAT_FBS_Old", 110
  )
  ext_inputs <- list(
    primary_cbs_area = tibble::tibble(
      year = 1960:1961,
      polity_code = "ESP-1800-2025",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = c(50, 55)
    ),
    gdp_pop = tibble::tibble(
      year = 1960:1961,
      polity_code = "ESP-1800-2025",
      pop = c(30, 31)
    ),
    land_areas_wide = tibble::tibble(
      year = 1960:1961,
      polity_code = "ESP-1800-2025",
      Cropland = c(10, 10),
      Pasture = c(5, 5),
      agriland = c(15, 15)
    ),
    residue_backcast = tibble::tribble(
      ~year, ~area,   ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~source,                   ~value,
      1960L, "Spain", "ESP-1800-2025", "Straw",   2105L,          "production", "residue_backcast_own",    40
    )
  )
  extended <- suppressMessages(whep:::.cbs_extend_historical(
    ext_in,
    ext_inputs,
    1960:1961
  ))
  testthat::expect_false("area" %in% names(extended))
  testthat::expect_true(all(c(2511L, 2105L) %in% extended$item_cbs_code))

  # Formatting attaches year-aware reporting_polity_name at output only.
  formatted <- whep:::.format_cbs_output(extended)
  testthat::expect_false("area" %in% names(formatted))
  testthat::expect_true(all(
    c("reporting_polity_code", "reporting_polity_name") %in% names(formatted)
  ))
  per_key <- formatted |>
    dplyr::summarise(
      n_names = dplyr::n_distinct(.data$reporting_polity_name),
      .by = c("polity_code", "year")
    )
  testthat::expect_true(all(per_key$n_names == 1L))
})

testthat::test_that(".get_livestock_trade_totals pushes down item codes and restores spec", {
  seen <- new.env(parent = emptyenv())
  seen$spec <- NULL
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      seen$spec <- whep:::.read_pushdown_env$spec
      .fake_livestock_btd()
    },
    .package = "whep"
  )
  suppressWarnings(
    totals <- whep:::.get_livestock_trade_totals(c(961L, 1053L))
  )
  testthat::expect_null(whep:::.read_pushdown_env$spec)
  testthat::expect_true("item_cbs_code" %in% seen$spec$col_select)
  testthat::expect_equal(
    seen$spec$row_filter,
    list(list(item_cbs_code = c(961, 1053)))
  )
  testthat::expect_gt(nrow(totals), 0L)
})

testthat::test_that(".pivot_cbs_wide handles integer and double values without mutating caller", {
  cbs_int <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    2010L, "ESP-1975-2025", 2511L,          "production",      100L,
    2010L, "ESP-1975-2025", 2511L,          "stock_variation", -15L
  )
  wide_int <- whep:::.pivot_cbs_wide(cbs_int)
  testthat::expect_true(is.integer(cbs_int$value))
  testthat::expect_equal(wide_int$production, 100)
  testthat::expect_equal(wide_int$stock_addition, 0)
  testthat::expect_equal(wide_int$stock_withdrawal, 15)

  cbs_dbl <- dplyr::mutate(cbs_int, value = as.double(.data$value))
  wide_dbl <- whep:::.pivot_cbs_wide(cbs_dbl)
  testthat::expect_identical(wide_dbl, wide_int)
})

testthat::test_that(".pivot_cbs_wide and get_livestock_cbs keep DT immutability and carry access", {
  cbs_dt <- data.table::data.table(
    year = c(2015L, 2010L, 2010L),
    polity_code = c("FRA-1958-2025", "ESP-1975-2025", "ESP-1975-2025"),
    item_cbs_code = c(2511L, 2511L, 2511L),
    element = c("production", "stock_variation", "production"),
    value = c(50, -10, 100)
  )
  snap <- serialize(cbs_dt, NULL)
  w <- whep:::.pivot_cbs_wide(cbs_dt)
  testthat::expect_identical(serialize(cbs_dt, NULL), snap)
  w_snap <- serialize(w, NULL)
  data.table::setorderv(cbs_dt, "value")
  testthat::expect_identical(serialize(w, NULL), w_snap)
  testthat::expect_identical(w$year, c(2010L, 2015L))

  cbs_r <- whep:::.mark_restricted_derived(tibble::as_tibble(cbs_dt))
  w_r <- whep:::.pivot_cbs_wide(cbs_r)
  testthat::expect_identical(whep::whep_data_access(w_r), "restricted")

  w_empty <- whep:::.pivot_cbs_wide(cbs_r[0L, ])
  testthat::expect_equal(nrow(w_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(w_empty), "restricted")

  pp_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~unit,               ~value,
    2015L, "ESP-1975-2025", 2731L,          961L,            "tonnes",            100,
    2015L, "ESP-1975-2025", 960L,           NA_integer_,     "slaughtered_heads", 30,
    2015L, "ESP-1975-2025", 961L,           NA_integer_,     "slaughtered_heads", 70
  ))
  testthat::local_mocked_bindings(
    .get_livestock_trade_totals = function(...) {
      tibble::tibble(
        year = 2015L,
        polity_code = "ESP-1975-2025",
        item_cbs_code = 961,
        import = 10,
        export = 25
      )
    },
    .package = "whep"
  )
  lv <- whep:::get_livestock_cbs(pp_r)
  testthat::expect_identical(whep::whep_data_access(lv), "restricted")
  testthat::expect_equal(lv$production, 115)
  testthat::expect_equal(lv$domestic_supply, 100)
})
