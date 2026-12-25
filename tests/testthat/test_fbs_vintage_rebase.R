# -- FBS trade rebase (whep#1495, whep#1550) -----------------------------------

# Two areas trading nuts. The old vintage closes the world: the exporter's
# export is the importer's import. The new vintage books the importer's side of
# the same flow at 3x (FAOSTAT's import-side standardisation of kernels), and
# the excess goes on into the importer's food, so the new vintage's world
# imports are 3x its world exports while each row still balances.
.nut_exporter <- "ARM-1991-2025"
.nut_importer <- "ESP-1800-2025"

.nut_fbs_rows <- function() {
  flow <- function(year) 100 + (year - 2005) * 10
  pols <- c(.nut_exporter, .nut_importer)
  old <- tidyr::expand_grid(year = 2005:2013, polity_code = pols) |>
    dplyr::mutate(source = "FAOSTAT_FBS_Old", inflate = 1)
  new <- tidyr::expand_grid(year = 2010:2016, polity_code = pols) |>
    dplyr::mutate(source = "FAOSTAT_FBS_New", inflate = 3)
  dplyr::bind_rows(old, new) |>
    dplyr::mutate(
      production = dplyr::if_else(
        polity_code == .nut_exporter,
        flow(year) + 50,
        0
      ),
      export = dplyr::if_else(polity_code == .nut_exporter, flow(year), 0),
      import = dplyr::if_else(
        polity_code == .nut_importer,
        flow(year) * inflate,
        0
      ),
      food = production + import - export,
      domestic_supply = food
    ) |>
    dplyr::select(-inflate) |>
    tidyr::pivot_longer(
      c(production, export, import, food, domestic_supply),
      names_to = "element"
    ) |>
    dplyr::mutate(
      area = dplyr::if_else(
        polity_code == .nut_exporter,
        "Exporter",
        "Importer"
      ),
      item_cbs = "Nuts and products",
      item_cbs_code = 2551,
      unit = "tonnes"
    )
}

.nut_vintage <- function(rows, src) {
  rows |>
    dplyr::filter(source == src) |>
    dplyr::select(-source)
}

.nut_factors <- function(rows = .nut_fbs_rows()) {
  whep:::.fbs_rebase_factors(
    .nut_vintage(rows, "FAOSTAT_FBS_New"),
    .nut_vintage(rows, "FAOSTAT_FBS_Old"),
    "rebased"
  )
}

# Both vintages through `.select_best_source()`, which scales the old vintage
# to the published new one and then rebases the selected FBS rows.
.nut_select <- function(rows = .nut_fbs_rows(), factors = .nut_factors(rows)) {
  whep:::.select_best_source(rows, rebase = factors)
}

.nut_wide <- function(selected, yr) {
  selected |>
    dplyr::filter(year == yr) |>
    dplyr::select(polity_code, element, value) |>
    tidyr::pivot_wider(names_from = element, values_from = value) |>
    dplyr::arrange(polity_code)
}

test_that("rebased nut trade closes the world the new vintage does not", {
  rows <- .nut_fbs_rows()
  before <- .nut_wide(whep:::.select_best_source(rows), 2016L)
  after <- .nut_wide(.nut_select(rows), 2016L)

  expect_equal(sum(before$import) / sum(before$export), 3)
  expect_equal(sum(after$import) / sum(after$export), 1)
  # The excess came out of the importer's food, nothing else.
  expect_equal(after$food, c(50, 210))
  expect_equal(after$production, before$production)
})

test_that("rebasing keeps every row's supply-use identity", {
  after <- .nut_select() |>
    dplyr::filter(year >= 2010L) |>
    dplyr::select(year, polity_code, element, value) |>
    tidyr::pivot_wider(names_from = element, values_from = value) |>
    dplyr::mutate(gap = production + import - export - domestic_supply)
  expect_equal(after$gap, rep(0, nrow(after)))
  expect_true(all(after$food >= 0))
})

test_that("rebased rows are labelled and keep FBS_New's flag", {
  rows <- .nut_fbs_rows() |>
    dplyr::mutate(
      fao_flag = dplyr::if_else(source == "FAOSTAT_FBS_New", "I", "S")
    )
  selected <- .nut_select(rows)
  moved <- selected |>
    dplyr::filter(source == "FAOSTAT_FBS_New_rebased")

  expect_setequal(unique(moved$element), c("import", "food", "domestic_supply"))
  expect_true(all(moved$polity_code == .nut_importer))
  expect_true(all(moved$fao_flag == "I"))
  # The importer's scaled old-vintage years are rebased too, and keep
  # FBS_Old's flag.
  old_moved <- selected |>
    dplyr::filter(source == "FAOSTAT_FBS_Old_rebased")
  expect_setequal(unique(old_moved$year), 2005:2009)
  expect_true(all(old_moved$polity_code == .nut_importer))
  expect_true(all(old_moved$fao_flag == "S"))
  # The exporter's trade did not move, so it keeps the plain label.
  exporter <- selected |>
    dplyr::filter(polity_code == .nut_exporter, year >= 2010L)
  expect_true(all(exporter$source == "FAOSTAT_FBS_New"))
})

test_that("the old vintage follows the rebased level, not the published one", {
  rows <- .nut_fbs_rows()
  importer_2005 <- function(selected) {
    selected |>
      dplyr::filter(
        polity_code == .nut_importer,
        year == 2005L,
        element == "import"
      ) |>
      dplyr::pull(value)
  }
  # Before: FBS_Old was scaled up to the inflated new vintage.
  expect_equal(importer_2005(whep:::.select_best_source(rows)), 300)
  # After: the rebased new vintage is on the old level, so it stays put.
  expect_equal(importer_2005(.nut_select(rows)), 100)
})

test_that("rebasing does not modify the frame it was given", {
  rows <- data.table::as.data.table(.nut_fbs_rows())
  before <- data.table::copy(rows)
  selected <- whep:::.select_best_source(rows, rebase = .nut_factors())
  expect_true(any(selected$source == "FAOSTAT_FBS_New_rebased"))
  expect_identical(rows, before)
})

test_that("as_published leaves the new vintage as FAOSTAT published it", {
  rows <- .nut_fbs_rows()
  factors <- whep:::.fbs_rebase_factors(
    .nut_vintage(rows, "FAOSTAT_FBS_New"),
    .nut_vintage(rows, "FAOSTAT_FBS_Old"),
    "as_published"
  )
  expect_equal(nrow(factors), 0L)
  expect_identical(
    .nut_select(rows, factors),
    whep:::.select_best_source(rows)
  )
})

test_that(".fbs_rebase_factors takes old over new, clamped to [lower, 1]", {
  factors <- .nut_factors()
  importer <- factors[
    factors$polity_code == .nut_importer & factors$element == "import",
  ]
  expect_equal(importer$rebase_old_new, 1 / 3)
  expect_equal(factors$rebase_old_new[factors$polity_code == .nut_exporter], 1)

  # The defect only inflates: an old vintage above the new one is not
  # carried into a correction that adds mass.
  low_new <- .nut_fbs_rows() |>
    dplyr::mutate(
      value = dplyr::if_else(source == "FAOSTAT_FBS_New", value / 3, value)
    )
  expect_true(all(.nut_factors(low_new)$rebase_old_new == 1))

  # A 10x gap is clamped to the forward scaling's lower bound.
  wild <- .nut_fbs_rows() |>
    dplyr::mutate(
      value = dplyr::if_else(source == "FAOSTAT_FBS_New", value * 10, value)
    )
  bounds <- whep:::.fbs_scale_ratio_bounds()
  wild_import <- .nut_factors(wild) |>
    dplyr::filter(polity_code == .nut_importer, element == "import")
  expect_equal(wild_import$rebase_old_new, bounds$lower)
})

test_that("a correction larger than the row's food leaves it as published", {
  # In 2016 the importer re-exports almost all it imports and eats 10 t. The
  # cut the old vintage implies (420 t) exceeds that, so the old vintage is
  # no anchor for the row and it stays as FAOSTAT published it.
  rows <- .nut_fbs_rows() |>
    dplyr::mutate(
      value = dplyr::case_when(
        source != "FAOSTAT_FBS_New" |
          polity_code != .nut_importer |
          year != 2016L ~ value,
        element %in% c("food", "domestic_supply") ~ 10,
        element == "export" ~ 620,
        .default = value
      )
    )
  after <- .nut_wide(.nut_select(rows), 2016L)
  published <- .nut_wide(whep:::.select_best_source(rows), 2016L)
  expect_equal(after$import, published$import)
  expect_equal(after$food, published$food)
})

test_that(".fbs_rebase_factors needs two overlap years and skips other items", {
  thin <- .nut_fbs_rows() |>
    dplyr::filter(!(source == "FAOSTAT_FBS_Old" & year > 2010L))
  testthat::local_mocked_bindings(
    .fbs_overlap_frames = function(fbs_new, fbs_old) {
      list(new = fbs_new, old = fbs_old)
    }
  )
  expect_equal(nrow(.nut_factors(thin)), 0L)

  wheat <- .nut_fbs_rows() |>
    dplyr::mutate(item_cbs = "Wheat and products", item_cbs_code = 2511)
  expect_equal(nrow(.nut_factors(wheat)), 0L)
})

test_that(".fbs_rebase_factors reads the overlap a build does not span", {
  rows <- .nut_fbs_rows()
  spanning <- .nut_factors(rows)
  read <- character()
  testthat::local_mocked_bindings(
    .extract_cb = function(pin_alias, years = NULL, ...) {
      read <<- c(read, pin_alias)
      src <- c(
        "faostat-fbs-new" = "FAOSTAT_FBS_New",
        "faostat-fbs-old" = "FAOSTAT_FBS_Old"
      )[[pin_alias]]
      .nut_vintage(rows, src) |> dplyr::filter(year %in% years)
    }
  )
  late_new <- .nut_vintage(rows, "FAOSTAT_FBS_New") |>
    dplyr::filter(year >= 2015L)
  factors <- whep:::.fbs_rebase_factors(late_new, NULL, "rebased")

  expect_setequal(read, c("faostat-fbs-new", "faostat-fbs-old"))
  expect_equal(factors, spanning)

  # A build spanning the overlap reads nothing more.
  read <- character()
  .nut_factors(rows)
  expect_length(read, 0L)
})

test_that(".fbs_rebase_factors reads nothing when the build has no nuts", {
  testthat::local_mocked_bindings(
    .extract_cb = function(...) cli::cli_abort("no read expected")
  )
  early <- .nut_fbs_rows() |> dplyr::filter(year < 2010L)
  factors <- whep:::.fbs_rebase_factors(
    .nut_vintage(early, "FAOSTAT_FBS_New"),
    .nut_vintage(early, "FAOSTAT_FBS_Old"),
    "rebased"
  )
  expect_equal(nrow(factors), 0L)
})

test_that("an absent old vintage is reported, not passed off as rebased", {
  rows <- .nut_fbs_rows()
  fbs_new <- .nut_vintage(rows, "FAOSTAT_FBS_New")
  no_old <- .nut_vintage(rows, "FAOSTAT_FBS_Old") |> dplyr::filter(FALSE)
  supplied <- .nut_factors(rows)
  testthat::local_mocked_bindings(
    .fbs_overlap_frames = function(fbs_new, fbs_old) {
      list(new = fbs_new, old = no_old)
    }
  )
  factors <- whep:::.fbs_rebase_factors(fbs_new, no_old, "rebased")

  # Every row still balances -- the new vintage's own rows do -- so no
  # identity on the output can notice the rebase did not happen. The guard
  # must.
  recent <- rows |> dplyr::filter(year >= 2010L)
  selected <- .nut_select(recent, factors) |>
    dplyr::select(year, polity_code, element, value) |>
    tidyr::pivot_wider(names_from = element, values_from = value)
  expect_supplied_guard(
    identity = all(
      selected$production + selected$import - selected$export ==
        selected$domestic_supply
    ),
    guard = whep:::.warn_fbs_rebase_absent(fbs_new, factors, "rebased"),
    class = "whep_fbs_rebase_absent",
    condition = "warning"
  )
  expect_no_warning(
    whep:::.warn_fbs_rebase_absent(fbs_new, factors, "as_published")
  )
  expect_no_warning(
    whep:::.warn_fbs_rebase_absent(fbs_new, supplied, "rebased")
  )
})

test_that("build_commodity_balances validates fbs_trade_basis", {
  expect_error(
    whep::build_commodity_balances(
      options = whep::cbs_options(fbs_trade_basis = "bogus"),
      example = TRUE
    ),
    class = "rlang_error"
  )
})

# -- Milk and the other processed-heavy items (whep#1550) ----------------------

# The same two areas trading Milk - Excluding Butter. The new vintage books the
# importer's side at 3x, and the importer uses 60% of its supply as food and
# 40% as feed: FAOSTAT's import side converts cheese, which goes on into food,
# and whey powder, which goes on into feed, to milk equivalent at far more
# than its export side does.
.milk_fbs_rows <- function() {
  .nut_fbs_rows() |>
    tidyr::pivot_wider(names_from = element, values_from = value) |>
    dplyr::mutate(
      feed = dplyr::if_else(
        polity_code == .nut_importer,
        0.4 * domestic_supply,
        0
      ),
      food = domestic_supply - feed
    ) |>
    tidyr::pivot_longer(
      c(production, export, import, food, feed, domestic_supply),
      names_to = "element"
    ) |>
    dplyr::mutate(item_cbs = "Milk - Excluding Butter", item_cbs_code = 2848)
}

.factors_for <- function(rows, basis = "rebased") {
  whep:::.fbs_rebase_factors(
    .nut_vintage(rows, "FAOSTAT_FBS_New"),
    .nut_vintage(rows, "FAOSTAT_FBS_Old"),
    basis
  )
}

test_that("milk opted in closes the world, out of feed first, then food", {
  rows <- .milk_fbs_rows()
  before <- .nut_wide(whep:::.select_best_source(rows), 2016L)
  after <- .nut_wide(
    .nut_select(rows, .factors_for(rows, "rebased_with_milk")),
    2016L
  )

  expect_equal(sum(before$import) / sum(before$export), 3)
  expect_equal(sum(after$import) / sum(after$export), 1)
  # 2016: the importer's 630 t import falls to 210 t. Its feed is 3x the old
  # vintage's, so feed falls to the old level first (252 t to 84 t) and the
  # rest of the 420 t cut, 252 t, comes out of food (378 t to 126 t).
  expect_equal(after$food, c(50, 126))
  expect_equal(after$feed, c(0, 84))
  expect_equal(after$production, before$production)
  expect_equal(
    after$production + after$import - after$export,
    after$domestic_supply
  )
  expect_equal(after$food + after$feed, after$domestic_supply)
})

test_that("a milk cut beyond food but within food and feed is applied", {
  # The importer feeds most of its milk: the 420 t cut is larger than its
  # 63 t of food, as for the Netherlands at 2010. Feed falls to a third (the
  # old vintage's 2010-2013 level), 378 t, and food gives the other 42 t.
  rows <- .milk_fbs_rows() |>
    dplyr::mutate(
      value = dplyr::case_when(
        source != "FAOSTAT_FBS_New" |
          polity_code != .nut_importer |
          year != 2016L ~ value,
        element == "food" ~ 63,
        element == "feed" ~ 567,
        .default = value
      )
    )
  after <- .nut_wide(
    .nut_select(rows, .factors_for(rows, "rebased_with_milk")),
    2016L
  )
  expect_equal(after$import[2], 210)
  expect_equal(after$food[2], 21)
  expect_equal(after$feed[2], 189)
})

test_that("a milk cut beyond food and feed leaves the row as published", {
  rows <- .milk_fbs_rows() |>
    dplyr::mutate(
      value = dplyr::case_when(
        source != "FAOSTAT_FBS_New" |
          polity_code != .nut_importer |
          year != 2016L ~ value,
        element %in% c("food", "feed") ~ 5,
        element == "domestic_supply" ~ 10,
        element == "export" ~ 620,
        .default = value
      )
    )
  after <- .nut_wide(
    .nut_select(rows, .factors_for(rows, "rebased_with_milk")),
    2016L
  )
  published <- .nut_wide(whep:::.select_best_source(rows), 2016L)
  expect_equal(after, published)
})

test_that("milk feed on the old vintage's level is not cut", {
  # The old vintage feeds as much as the new one, so feed carries no excess:
  # the whole 420 t cut of 2016 comes out of food, and feed does not move.
  rows <- .milk_fbs_rows() |>
    tidyr::pivot_wider(names_from = element, values_from = value) |>
    dplyr::mutate(
      feed = dplyr::if_else(polity_code == .nut_importer, 60, 0),
      food = domestic_supply - feed
    ) |>
    tidyr::pivot_longer(
      c(production, export, import, food, feed, domestic_supply),
      names_to = "element"
    )
  after <- .nut_wide(
    .nut_select(rows, .factors_for(rows, "rebased_with_milk")),
    2016L
  )
  expect_equal(after$feed[2], 60)
  expect_equal(after$food[2], 570 - 420)
  expect_equal(after$import[2], 210)
})

test_that("milk stays as published unless it is opted in", {
  # whep#1583: only the whey part of milk's import excess has a measured
  # destiny, so the default leaves milk as FAOSTAT published it.
  rows <- .milk_fbs_rows()
  for (basis in c("rebased", "nuts_only", "as_published")) {
    expect_identical(
      .nut_select(rows, .factors_for(rows, basis)),
      whep:::.select_best_source(rows)
    )
  }
  expect_false(identical(
    .nut_select(rows, .factors_for(rows, "rebased_with_milk")),
    whep:::.select_best_source(rows)
  ))
})

test_that("nut feed is not a destiny the rebase takes from", {
  # Only food absorbed the nut excess. The same rows under 2551: the 420 t
  # cut exceeds the importer's 378 t of food, and feed is no destiny it may
  # take from, so the row stays as published.
  rows <- .milk_fbs_rows() |>
    dplyr::mutate(item_cbs = "Nuts and products", item_cbs_code = 2551)
  after <- .nut_wide(.nut_select(rows, .factors_for(rows)), 2016L)
  expect_equal(after$import[2], 630)
  expect_equal(after$food[2], 378)
  expect_equal(after$feed[2], 252)
  expect_false("feed" %in% .factors_for(rows)$element)
})

test_that("fbs_trade_basis selects which items are rebased", {
  expect_setequal(
    whep:::.fbs_rebase_items("rebased"),
    c(2551L, 2563L, 2601L, 2612L, 2618L)
  )
  expect_setequal(
    whep:::.fbs_rebase_items("rebased_with_milk"),
    c(2551L, 2563L, 2601L, 2612L, 2618L, 2848L)
  )
  expect_identical(whep:::.fbs_rebase_items("nuts_only"), 2551L)
  expect_length(whep:::.fbs_rebase_items("as_published"), 0L)

  milk <- .milk_fbs_rows()
  expect_gt(nrow(.factors_for(milk, "rebased_with_milk")), 0L)
  expect_true("feed" %in% .factors_for(milk, "rebased_with_milk")$element)
  expect_equal(nrow(.factors_for(milk, "rebased")), 0L)
  expect_equal(nrow(.factors_for(milk, "nuts_only")), 0L)
  # The processed fruit items are rebased by default.
  olives <- .nut_fbs_rows() |>
    dplyr::mutate(
      item_cbs = "Olives (including preserved)",
      item_cbs_code = 2563
    )
  expect_gt(nrow(.factors_for(olives, "rebased")), 0L)
  # Under "nuts_only" the nut rebase is exactly the whep#1495 one.
  nuts <- .nut_fbs_rows()
  expect_identical(.factors_for(nuts, "nuts_only"), .nut_factors(nuts))
})

test_that("every rebased item names at least one absorbing destiny", {
  destinies <- whep:::.fbs_rebase_destinies()
  expect_setequal(
    unique(destinies$item_cbs_code),
    whep:::.fbs_rebase_items("rebased_with_milk")
  )
  expect_true(all(destinies$element %in% c("food", "feed")))
  expect_setequal(
    destinies$element[destinies$item_cbs_code == 2848L],
    c("food", "feed")
  )
})

# A row's supply gap, production + import - export - domestic supply: what
# `.fix_cbs()` books as imputed production or stock change downstream.
.supply_gap <- function(selected, years) {
  selected |>
    dplyr::filter(year %in% years) |>
    dplyr::select(year, polity_code, element, value) |>
    tidyr::pivot_wider(names_from = element, values_from = value) |>
    dplyr::arrange(year, polity_code) |>
    dplyr::mutate(gap = production + import - export - domestic_supply) |>
    dplyr::pull(gap)
}

test_that("the rebase leaves every pre-2010 row's supply gap as published", {
  # The importer's 2010-2011 food is too small to absorb the cut, so those
  # rows stay as published while 2012-2013 are rebased. Scaling the old
  # vintage to a new one rebased in some overlap years and not in others
  # took import, export and food by inconsistent ratios, and the gap that
  # opened was booked downstream as production the importer never grew
  # (whep#1623: Netherlands pineapples, 0 to 112 kt at 2009).
  # The importer also re-exports, as the Netherlands does, at a factor the
  # new vintage inflates less than its imports.
  rows <- .nut_fbs_rows() |>
    tidyr::pivot_wider(names_from = element, values_from = value) |>
    dplyr::mutate(
      export = dplyr::case_when(
        polity_code == .nut_exporter ~ export,
        source == "FAOSTAT_FBS_New" ~ 0.6 * import,
        .default = 0.3 * import
      ),
      food = production + import - export,
      food = dplyr::if_else(
        source == "FAOSTAT_FBS_New" &
          polity_code == .nut_importer &
          year %in% 2010:2011,
        0.05 * food,
        food
      ),
      domestic_supply = food
    ) |>
    tidyr::pivot_longer(
      c(production, export, import, food, domestic_supply),
      names_to = "element"
    )
  published <- whep:::.select_best_source(rows)
  rebased <- .nut_select(rows)
  expect_equal(
    .supply_gap(rebased, 2005:2009),
    .supply_gap(published, 2005:2009)
  )
  # And every year keeps its published gap, rebased or not.
  expect_equal(
    .supply_gap(rebased, 2005:2016),
    .supply_gap(published, 2005:2016)
  )
})

test_that("a correction equal to the row's food leaves it as published", {
  # The 2016 cut is 420 t and the importer eats exactly 420 t. Taking all of
  # it would leave food at zero, which `.fix_cbs()` reads as missing and
  # refills from net trade, moving the row's stock change (Hungary's olives,
  # 2009: 1.5 kt). A rebase never empties food.
  ratio <- .nut_factors() |>
    dplyr::filter(polity_code == .nut_importer, element == "import") |>
    dplyr::pull(rebase_old_new)
  cut <- 630 * (1 - ratio)
  rows <- .nut_fbs_rows() |>
    dplyr::mutate(
      value = dplyr::case_when(
        source != "FAOSTAT_FBS_New" |
          polity_code != .nut_importer |
          year != 2016L ~ value,
        element %in% c("food", "domestic_supply") ~ cut,
        element == "export" ~ 630 - cut,
        .default = value
      )
    )
  after <- .nut_wide(.nut_select(rows), 2016L)
  published <- .nut_wide(whep:::.select_best_source(rows), 2016L)
  expect_equal(after$import, published$import)
  expect_equal(after$food, published$food)
  expect_gt(after$food[2], 0)
})

test_that("FBS vintage rebase runs purely on polity_code and resolves Boundary-1 inputs", {
  area_map <- c("ARM-1991-2025" = 1L, "ESP-1800-2025" = 203L)
  to_area_only <- function(df) {
    df |>
      dplyr::mutate(
        area_code = unname(area_map[.data$polity_code])
      ) |>
      dplyr::select(-"polity_code")
  }

  for (cfg in list(
    list(rows = .nut_fbs_rows(), basis = "rebased"),
    list(rows = .milk_fbs_rows(), basis = "rebased_with_milk")
  )) {
    rows_pol <- cfg$rows
    rows_area <- to_area_only(rows_pol)

    f_pol <- .factors_for(rows_pol, cfg$basis)
    f_from_area <- whep:::.fbs_rebase_factors(
      .nut_vintage(rows_area, "FAOSTAT_FBS_New"),
      .nut_vintage(rows_area, "FAOSTAT_FBS_Old"),
      cfg$basis
    )

    expect_false("area_code" %in% names(f_pol))
    expect_true("polity_code" %in% names(f_pol))
    expect_equal(
      dplyr::arrange(
        tibble::as_tibble(f_from_area),
        .data$polity_code,
        .data$item_cbs_code,
        .data$element
      ),
      dplyr::arrange(
        tibble::as_tibble(f_pol),
        .data$polity_code,
        .data$item_cbs_code,
        .data$element
      )
    )

    # Pure polity_code wide frame (zero area_code) rebased directly without mutating input.
    wide_pol <- data.table::as.data.table(whep:::.select_best_source(rows_pol))
    wide_orig <- data.table::copy(wide_pol)
    rebased_pol <- whep:::.rebase_selected_fbs(wide_pol, f_pol)
    expect_identical(wide_pol, wide_orig)
    expect_false("area_code" %in% names(rebased_pol))

    # Boundary-1 compatibility: legacy area_code wide + native polity_code factors.
    selected_area <- whep:::.select_best_source(rows_area)
    rebased_mixed <- whep:::.rebase_selected_fbs(
      data.table::as.data.table(selected_area),
      f_pol
    )
    expect_false("polity_code" %in% names(rebased_mixed))
    cmp_mixed <- tibble::as_tibble(rebased_mixed) |>
      dplyr::mutate(
        polity_code = dplyr::if_else(
          .data$area_code == 1L,
          .nut_exporter,
          .nut_importer
        )
      ) |>
      dplyr::arrange(.data$year, .data$polity_code, .data$element)
    cmp_pol <- tibble::as_tibble(rebased_pol) |>
      dplyr::arrange(.data$year, .data$polity_code, .data$element)
    expect_equal(cmp_mixed$value, cmp_pol$value)
    expect_equal(cmp_mixed$source, cmp_pol$source)
  }

  # Empty polity_code factors stay area_code-free.
  empty_pol <- whep:::.fbs_rebase_factors(
    .nut_vintage(.nut_fbs_rows(), "FAOSTAT_FBS_New"),
    .nut_vintage(.nut_fbs_rows(), "FAOSTAT_FBS_Old"),
    "as_published"
  )
  expect_false("area_code" %in% names(empty_pol))
  expect_true("polity_code" %in% names(empty_pol))
  expect_equal(nrow(empty_pol), 0L)
})

test_that("FBS vintage rebase preserves restricted provenance and skips untouched items", {
  rows <- .nut_fbs_rows()
  r_new <- whep::whep_carry_access(
    .nut_vintage(rows, "FAOSTAT_FBS_New"),
    tibble::tibble(data_access = "restricted")
  )
  old_v <- .nut_vintage(rows, "FAOSTAT_FBS_Old")

  r_factors <- whep:::.fbs_rebase_factors(r_new, old_v, "rebased")
  expect_identical(whep::whep_data_access(r_factors), "restricted")

  # Rebase on restricted factors propagates provenance onto selected wide.
  wide_pub <- data.table::as.data.table(whep:::.select_best_source(rows))
  wide_before <- data.table::copy(wide_pub)
  rebased <- whep:::.rebase_selected_fbs(wide_pub, r_factors)
  expect_identical(whep::whep_data_access(rebased), "restricted")
  expect_identical(wide_pub, wide_before)

  # Non-rebased item short-circuits without mutating wide.
  other_wide <- data.table::copy(wide_pub)
  other_wide[, item_cbs_code := 2511L]
  unchanged <- whep:::.rebase_selected_fbs(other_wide, r_factors)
  expect_identical(unchanged, other_wide)
})
