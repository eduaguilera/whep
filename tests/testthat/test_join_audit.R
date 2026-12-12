# The gate whep#669 asks for: a join keyed on a territory but not on a year has
# to be classified, and the list of them can only shrink.
#
# Measured on the commit this arrived at: 163 joins in the installed namespace
# key on a territory column, 106 of them carry `year` and 57 do not. Those 57
# are mostly not wrong numbers -- a single-year scope, a table with no time
# dimension, an identity lookup or a diagnostic -- but before this file nothing
# said so, and the difference between a decision and an oversight was
# invisible. One of them (`.polity_code_from_labels`) was a real defect, and
# saying so is what the classification is for -- whep#698 then fixed it, which
# is the first time the ratchet moved DOWN: 58 back to 57.
#
# The audit reads the NAMESPACE, not `R/`, because `R/` is not shipped to where
# tests run under `R CMD check` while the parsed bodies always are.
#
# One scan of the whole namespace takes about 1.7 s, and the gates below read
# it six times. Each detector therefore walks the FULL namespace once per file
# and the gates share that table (#1349); the fixture tests further down still
# run the detectors on their own environments. The last test asserts nothing
# changed the shared tables.

.ja_joins <- function() {
  memo_fixture("ja_joins", \() whep:::.territorial_joins())
}

.ja_groupings <- function() {
  memo_fixture("ja_groupings", \() whep:::.territorial_groupings())
}

test_that("every year-free territorial join is classified", {
  audit <- .ja_joins()
  found <- audit |>
    dplyr::filter(!.data$has_year) |>
    dplyr::count(.data$owner, .data$join_fn, .data$key, name = "n")
  baseline <- whep:::.territorial_join_baseline() |>
    dplyr::select("owner", "join_fn", "key", "n")

  # Compared as labels rather than as counts, so a failure names the join that
  # has to be classified instead of only saying how many there are. A new one
  # here means: give the key a `year`, or add a row to
  # `.territorial_join_baseline()` saying why the join means the same thing in
  # 1850 and in 2023.
  unclassified <- dplyr::anti_join(
    found,
    baseline,
    by = c("owner", "join_fn", "key")
  )
  expect_equal(paste(unclassified$owner, unclassified$key), character(0))

  # The other direction is what makes the list shrink: a classified join that
  # gained a year, or disappeared, has to leave the baseline with it.
  stale <- dplyr::anti_join(
    baseline,
    found,
    by = c("owner", "join_fn", "key")
  )
  expect_equal(paste(stale$owner, stale$key), character(0))

  counts <- dplyr::inner_join(
    found,
    baseline,
    by = c("owner", "join_fn", "key"),
    suffix = c("_found", "_baseline")
  )
  expect_equal(counts$n_found, counts$n_baseline)
})

test_that("the enumerated baseline can only shrink", {
  baseline <- whep:::.territorial_join_baseline()
  # Strict non-growth ratchet on `inst/extdata/join_audit_joins.csv`.
  # Lower this cap whenever a year-free territorial join is retired.
  expect_lte(sum(baseline$n), 126L)
  expect_equal(
    baseline,
    dplyr::arrange(baseline, .data$owner, .data$join_fn, .data$key)
  )
  expect_false(anyDuplicated(baseline[, c("owner", "join_fn", "key")]) > 0L)
  expect_true(all(nzchar(baseline$why)))
  # `label_identity` and `label_redundant` are deliberately absent: they
  # classified one join each, the ones whep#698 and whep#691 removed. Putting
  # either back means arguing again that a label may be a key.
  expect_true(all(
    baseline$class %in%
      c(
        "single_year",
        "time_invariant",
        "identity_lookup",
        "diagnostic"
      )
  ))
})

test_that("every year-free territorial grouping is classified", {
  # whep#692, the other half of whep#669. Measured on the commit this arrived
  # at: 279 GROUPING keys in the installed namespace mention a territory
  # column, 208 of them carry `year` and 71 do not, in 67 distinct signatures.
  # Before this test all 71 were unclassified -- a `.by = c(area_code,
  # item_cbs_code)` that collapses 1961 into 2023 was indistinguishable from
  # one sitting inside a per-year scope.
  audit <- .ja_groupings()
  found <- audit |>
    dplyr::filter(!.data$has_year) |>
    dplyr::count(.data$owner, .data$group_fn, .data$key, name = "n")
  baseline <- whep:::.territorial_grouping_baseline() |>
    dplyr::select("owner", "group_fn", "key", "n")

  # The ratchet, in the same shape as the join gate above: a new year-free
  # territorial group means either put `year` in the key, or add a row to
  # `.territorial_grouping_baseline()` saying which of the five reasons a
  # year-free group is allowed to have applies.
  unclassified <- dplyr::anti_join(
    found,
    baseline,
    by = c("owner", "group_fn", "key")
  )
  expect_equal(paste(unclassified$owner, unclassified$key), character(0))

  stale <- dplyr::anti_join(
    baseline,
    found,
    by = c("owner", "group_fn", "key")
  )
  expect_equal(paste(stale$owner, stale$key), character(0))

  counts <- dplyr::inner_join(
    found,
    baseline,
    by = c("owner", "group_fn", "key"),
    suffix = c("_found", "_baseline")
  )
  expect_equal(counts$n_found, counts$n_baseline)

  full <- whep:::.territorial_grouping_baseline()
  # Strict non-growth ratchet on `inst/extdata/join_audit_groupings.csv`.
  # Lower this cap whenever a year-free territorial grouping is retired.
  expect_lte(sum(full$n), 152L)
  expect_equal(
    full,
    dplyr::arrange(full, .data$owner, .data$group_fn, .data$key)
  )
  expect_false(anyDuplicated(full[, c("owner", "group_fn", "key")]) > 0L)
  expect_true(all(nzchar(full$why)))
  expect_true(all(
    full$class %in%
      c(
        "single_year",
        "time_invariant",
        "identity_lookup",
        "diagnostic",
        # The two verdicts a group needs and a join does not.
        "year_axis",
        "row_wise"
      )
  ))
})

test_that("a year-free grouping label always comes with its code", {
  # The grouping analogue of the join label rule below, and deliberately
  # weaker: adding a label BESIDE the code it is functionally determined by
  # only splits groups further, so it cannot merge two territories. A label
  # WITHOUT a code can -- that is whep#589's shape, where a shared display name
  # diluted Syria's livestock 12-fold.
  #
  # This is a one-entry expectation rather than an empty set, which is weaker
  # than the join rule and says why in the row: `.zero_proxy_land_areas()`
  # groups on `area_key`, a column whose NAME is chosen by its caller, and
  # `.fill_pre_faostat()` still falls back to `"area"` when the LUH2 land table
  # carries no `area_code` (whep#584). A SECOND one fails here.
  offenders <- .ja_groupings() |>
    dplyr::filter(!.data$has_year, .data$has_label, !.data$has_code) |>
    dplyr::pull(.data$owner) |>
    sort()
  expect_equal(offenders, ".zero_proxy_land_areas")
})

test_that("no year-free join keys on the area LABEL at all", {
  # Keying on `area` rather than `area_code` is the shape behind whep#589 (a
  # shared label diluted Syria's livestock by 12x) and whep#563. whep#698
  # removed the load-bearing one and whep#691 the last redundant one
  # (`.interpolate_destiny_shares`), so the set is now EMPTY and a new one
  # cannot be classified into existence -- it has to be keyed on the code.
  labelled <- .ja_joins() |>
    dplyr::filter(!.data$has_year, .data$has_label) |>
    dplyr::pull(.data$owner) |>
    sort()
  expect_equal(labelled, character(0))
})

# The detector has to be able to fail. These run it over fixture functions
# rather than the package, so they say what it sees rather than what the
# package happens to contain.

test_that("the audit sees a year-free territorial join in any nesting", {
  ns <- rlang::new_environment()
  ns$plain <- function(x, y) {
    dplyr::left_join(x, y, by = c("area_code", "item_cbs_code"))
  }
  ns$nested <- function(x, y) {
    x |>
      dplyr::mutate(z = 1) |>
      (\(d) dplyr::inner_join(d, y, by = "area_code"))()
  }
  ns$data_table <- function(x, y) x[y, on = c("area", "area_code")]

  audit <- whep:::.territorial_joins(ns)

  expect_setequal(audit$owner, c("plain", "nested", "data_table"))
  expect_true(all(!audit$has_year))
  expect_equal(
    audit$has_label,
    c(TRUE, FALSE, FALSE),
    ignore_attr = TRUE
  )
})

test_that("the audit ignores joins that carry a year or no territory", {
  ns <- rlang::new_environment()
  ns$with_year <- function(x, y) {
    dplyr::left_join(x, y, by = c("area_code", "year"))
  }
  ns$no_territory <- function(x, y) {
    dplyr::left_join(x, y, by = c("item_cbs_code", "element"))
  }
  ns$not_a_join <- function(x) dplyr::filter(x, .data$area_code == 1L)

  audit <- whep:::.territorial_joins(ns)

  expect_equal(audit$owner, "with_year")
  expect_true(audit$has_year)
})

test_that("the grouping audit sees every shape of year-free group", {
  ns <- rlang::new_environment()
  ns$summarised <- function(x) {
    dplyr::summarise(x, v = sum(.data$v), .by = c(area_code, item_cbs_code))
  }
  ns$windowed <- function(x) {
    x |> dplyr::mutate(share = .data$v / sum(.data$v), .by = "area_code")
  }
  ns$deduped <- function(x) dplyr::distinct(x, area_code, .keep_all = TRUE)
  ns$data_table <- function(x) x[, .(v = sum(v)), by = .(area, area_code)]
  ns$grouped <- function(x) dplyr::group_by(x, .data$area_code, .add = TRUE)

  audit <- whep:::.territorial_groupings(ns)

  expect_setequal(
    audit$owner,
    c("summarised", "windowed", "deduped", "data_table", "grouped")
  )
  expect_true(all(!audit$has_year))
  expect_equal(
    audit$owner[audit$has_label],
    "data_table"
  )
  expect_true(all(audit$has_code))
})

test_that("the grouping audit ignores year-keyed and non-territorial groups", {
  ns <- rlang::new_environment()
  ns$with_year <- function(x) {
    dplyr::summarise(x, v = sum(.data$v), .by = c(area_code, year))
  }
  ns$no_territory <- function(x) {
    dplyr::summarise(x, v = sum(.data$v), .by = "item_cbs_code")
  }
  # A whep series helper: its `.by` is the series identity and the year is its
  # own argument, so it is not a grouping key this audit should see.
  ns$series <- function(x) {
    whep::fill_linear(x, v, time_col = year, .by = c("area_code"))
  }
  # A data.table JOIN, which the other detector owns.
  ns$joined <- function(x, y) x[y, on = c("area_code")]

  audit <- whep:::.territorial_groupings(ns)

  expect_equal(audit$owner, "with_year")
  expect_true(audit$has_year)
})

test_that("a renaming key is audited on both vocabularies", {
  ns <- rlang::new_environment()
  ns$renaming <- function(x, y) {
    dplyr::left_join(x, y, by = c("iso3" = "area_iso3c"))
  }
  ns$computed <- function(x, y, keys) dplyr::left_join(x, y, by = keys)

  audit <- whep:::.territorial_joins(ns)

  expect_equal(audit$owner, "renaming")
  expect_equal(audit$key, "iso3, area_iso3c")
})

test_that("the allocation key is audited in both the grains it can take", {
  # whep#1000 T13 made the spatialization engine's key depend on the grain
  # its national table is keyed at. Passing the computed vector
  # (`on = alloc_cols`) resolved to `<dynamic>` and took the engine's core
  # allocation join -- the most important territorial join in the
  # spatialization -- out of this audit altogether. Both grains are therefore
  # written out at each call site, and this is what keeps those spellings
  # equal to what `.alloc_target_cols()` actually returns.
  container <- whep:::.alloc_target_cols(
    tibble::tibble(area_code = 1L, item_prod_code = 15L),
    tibble::tibble(area_code = 1L)
  )
  unit <- whep:::.alloc_target_cols(
    tibble::tibble(
      area_code = 1L,
      level_polity_code = "U1",
      item_prod_code = 15L
    ),
    tibble::tibble(area_code = 1L, level_polity_code = "U1")
  )
  polity <- whep:::.alloc_target_cols(
    tibble::tibble(polity_code = "AAA-1900-2000", item_prod_code = 15L),
    tibble::tibble(polity_code = "AAA-1900-2000")
  )
  want <- sort(c(
    paste(container, collapse = ", "),
    paste(unit, collapse = ", "),
    paste(polity, collapse = ", ")
  ))

  joins <- .ja_joins()
  expect_equal(
    sort(unique(joins$key[joins$owner == ".spatialize_year"])),
    want
  )
  groupings <- .ja_groupings()
  purrr::walk(
    c(
      ".spatialize_year",
      ".spatialize_type_cropland",
      ".warn_unallocated_crops"
    ),
    \(owner) {
      expect_equal(
        sort(unique(groupings$key[groupings$owner == owner])),
        want
      )
    }
  )
})

test_that("the shared namespace scans were never mutated", {
  expect_memo_fixtures_untouched("ja_")
})
