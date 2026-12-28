#' Bilateral trade data
#'
#' @description
#' Reports trade between pairs of countries in given years.
#'
#' @param example If `TRUE`, return a small example output without
#'   downloading remote data. Default is `FALSE`.
#' @param cbs Optional pre-computed wide CBS tibble from
#'   [get_wide_cbs()]. If `NULL` (default), it is built internally.
#' @param method_items_not_in_cbs How to treat a traded item whose
#'   `item_cbs_code` has no commodity balance sheet row to balance it
#'   against. See the *Items with no CBS row* section. One of:
#'   - `"drop"` (default): discard those flows, the historical
#'     behaviour. Published values are unaffected by this argument's
#'     existence as long as the default is kept.
#'   - `"keep"`: keep the flows and take the row and column margins from
#'     the reported bilateral data itself instead of from the CBS.
#'   - `"abort"`: fail, so that a refreshed pin cannot introduce
#'     unanchored items unnoticed.
#'
#'   Under **every** method, an item that survives this step whose tonnes
#'   are not masses is refused; see the *Items with no CBS row* section.
#'
#'   `example = TRUE` always returns the `"drop"` fixture.
#' @param method_seed_unit Which reported bilateral rows seed each trade
#'   matrix before it is balanced. See the *Which unit seeds a matrix*
#'   section. One of:
#'   - `"target"` (default): seed each (year, item) matrix from the rows
#'     reported in the unit of the CBS margins it is balanced onto, i.e.
#'     head counts for the live-animal rows of the livestock balance and
#'     tonnes for everything else.
#'   - `"tonnes"`: seed every matrix from its tonnes rows only, the
#'     behaviour before whep#1031. A live-animal (year, item) with no
#'     tonnes rows gets no matrix at all.
#'   - `"match_single_unit"`: seed from tonnes whenever a `(year, item)`
#'     group carries any tonnes row (dropping non-mass rows so units never
#'     mix); when a group has zero tonnes rows and all observed rows share a
#'     single non-tonnes physical unit (such as `"heads"`), keep that
#'     homogeneous unit as its seed; refuse mixed non-tonnes groups.
#'
#'   `example = TRUE` always returns the `"target"` fixture.
#' @param dedup_unit_policy Whether export-preference deduplication in
#'   `.clean_bilateral_trade()` matches mirror reports without `unit` or by
#'   `unit` (`whep#2000`). One of:
#'   - `"legacy_unitless"` (default): deduplicate on
#'     `(from_code, to_code, year, item_cbs_code)` without `unit`, keeping
#'     legacy outputs bit-for-bit identical (Policy 18). When one partner
#'     reports a dual-unit live-animal flow in `heads` and the other in
#'     `tonnes`, the exporter's row drops the importer's cross-unit row
#'     (measured on pinned `bilateral_trade` `20261001T135651Z-ca7b3`: 2,643
#'     rows across 15 live-animal items in 2014 to 2021, comprising 201 `heads`
#'     rows totalling 2,749,329 head and 2,442 `tonnes` rows totalling
#'     7,662,613 t).
#'   - `"by_unit"`: include `unit` in `.flow_direction_key()` so an exporter's
#'     `heads` report never suppresses an importer's `tonnes` report (or vice
#'     versa), while same-unit export and import mirrors still deduplicate by
#'     export preference.
#'
#'   `example = TRUE` always returns the `"legacy_unitless"` fixture.
#'
#' @section Which unit seeds a matrix:
#' Each matrix is balanced onto the CBS `export`/`import` margins of its
#' (year, item), so it is denominated in the `unit` of those margins: tonnes
#' for the FAO-style balance and **head counts** for the live-animal rows
#' that [get_livestock_cbs()] adds, whose margins are summed from exactly the
#' `Head` rows of the same bilateral data. The seed only supplies the partner
#' structure; iterative proportional fitting imposes the level. The choice is
#' therefore which observed rows supply that structure (whep#1031).
#'
#' `"tonnes"` keeps the mass rows alone. On the `bilateral_trade` pin
#' `20250714T123347Z-2c392`, FAOSTAT reports the live-animal items in `Head`
#' only up to 2013, so 283 of the pin's 4,589 (year, item) groups, over 11
#' items and 1986-2013, have no tonnes row. Such a group has no seed cell at
#' all, so it produces **no matrix**, and [build_io_model()] then treats the
#' item as wholly domestically sourced (`.item_trade_shares()` returns the
#' identity for an item with no matrix). In 2010 that is all 9 live-animal
#' items with CBS trade: 62.9 million imported head with no country of
#' origin. Over 2014-2021 a further 86 groups carry both units; their
#' structure then comes from the tonnes rows while their margins are head
#' counts.
#'
#' `"target"` seeds each matrix in its margins' own unit, so seed and target
#' agree and the observed head-count partner structure is kept. Measured on
#' that pin against the 2010 and 2016 wide CBS:
#' - every tonnes-denominated matrix (110 in 2010, 111 in 2016) is
#'   identical under both methods;
#' - 2010: `"target"` returns 9 head-count matrices where `"tonnes"` returns
#'   none. Their export-weighted partner shares differ from the reported
#'   head flows by a total-variation distance of 0 to 0.096 (0.0001 for
#'   pigs, 0.0006 for sheep).
#' - 2016: both return the 10 head-count matrices with non-zero margins. The
#'   export-weighted total-variation distance between the two methods'
#'   partner shares is 0.11 (camels) to 0.82 (mules), 0.49 for pigs and 0.70
#'   for sheep, and the `"tonnes"` shares sit that far from the reported
#'   head flows while the `"target"` ones sit within 0.056.
#'
#' `"tonnes"` also returns 5 more 2016 matrices, all zero: chickens,
#' turkeys, rabbits, geese and rodents, whose CBS head margins are zero
#' because that pin carries their `1000 Head` rows nowhere (whep#1092). An
#' all-zero matrix carries no partner structure either, so `"target"` drops
#' them as seedless (with a warning) and nothing observed is lost.
#'
#' The pin registered since whep#1122, `20261001T135651Z-ca7b3`, carries
#' those rows. Against a 2009--2011 [get_livestock_cbs()], `"target"` then
#' returns 14 head-count matrices for 2010 instead of 9, holding 1,544,369,485
#' head instead of 62,946,485: the five added are chickens (1,385,753,000),
#' turkeys (76,646,000), ducks (13,015,000), rabbits (4,791,000) and geese
#' (1,218,000), and the nine already there are unchanged.
#'
#' The seed is not only a structure. `.fill_missing_trade()` fills each
#' unreported cell from the margins, capped by the gap between an exporter's
#' margin and its reported row sum, and the balancing step then starts from
#' reported and estimated cells together. Both comparisons are made in the
#' margins' unit, so a tonnes seed under head-count margins leaves most of
#' each gap unfilled by what was reported and lets the estimate outweigh it.
#' In 2016 the pin's summed live-animal head counts exceed its summed tonnes
#' by 4.6 times for non-dairy cattle and 31 times for sheep, consistent with
#' how far the 2016 `"tonnes"` shares sit from the reported flows.
#'
#' Converting head counts to mass is deliberately not offered. It would put
#' the seed in tonnes under head-count margins, the mismatch just
#' described, unless the margins were converted as well, and converting them
#' needs a sourced live weight per species. The package holds none:
#' `gleam_animal_weights` is an unsourced placeholder (whep#881, whep#182).
#'
#' @section Items with no CBS row:
#' The bilateral trade matrices are balanced against the total exports and
#' imports reported in the commodity balance sheet, so an item with no CBS
#' supply/use row has nothing to balance against. Historically those flows
#' were discarded silently. Measured on the `bilateral_trade` pin
#' `20250714T123347Z-2c392` (after the export-preference deduplication and
#' the tonnes filter, i.e. exactly what reaches this step): 12.51 Gt of
#' 47.48 Gt, **26.4% of the traded tonnage over 1986-2021**, in 7 items, of
#' which 99.1% is the FABIO-style aggregate placeholder `"Other"`
#' (`item_cbs_code` 5001). The drop is now reported with
#' `cli::cli_warn()` whichever method is chosen, because a quarter of world
#' trade should not disappear without a message.
#'
#' The share is far from constant: 9.1% over 1986-2003, **49.6% over
#' 2004-2013** and 4.3% over 2014-2021. The middle block is not a real
#' trade signal. It contains physically impossible flows booked in tonnes:
#' Colombia to the United States, 2004, 2.58 Gt of `"Other"` in a single
#' cell, more than world cereal production; Kenya to the Netherlands,
#' 515-594 Mt/year over 2005-2009. Excluding item 5001 altogether, the
#' whole drop is 112 Mt, 0.24% of traded tonnage.
#'
#' Which treatment is right is therefore a methodological question, not a
#' lookup: `"Other"` is an unallocated residual whose 2004-2013 values are
#' demonstrably corrupt, so `"keep"` carries that corruption into the
#' output, and mapping the residual onto real CBS items would need a
#' sourced disaggregation key that does not exist in the package. Nothing
#' downstream consumes the kept rows yet either: [build_io_model()] takes
#' its item dimension from supply-use and the CBS, so an item absent from
#' both is ignored by `.build_trade_shares()` regardless of this argument.
#'
#' Those figures are not masses, and that has now been traced to the
#' FAOSTAT source (whep#1023). CBS item 5001 is fed by FAOSTAT trade item
#' 1293 (*Crude organic material n.e.c.*), for which FAOSTAT's aggregate
#' *Trade: Crops and livestock products* domain publishes a value but no
#' country-level mass, while its Detailed Trade Matrix reports tonnages
#' worth USD 0.01-0.5 per tonne whose mirrored report of the same flow
#' disagrees by factors of 356 to 838,000. What the large side
#' counts is unverified and the implied units per tonne are not constant,
#' so nothing can be rescaled. See
#' [build_detailed_trade()]'s *Quantities FAOSTAT does not back with a
#' mass* section for the full measurement.
#'
#' This function therefore **aborts** with class
#' `"whep_unbacked_mass_trade"` whenever such an item would survive this
#' step, rather than distributing 2.58 Gt through a matrix. The test is on
#' what is *kept*, under every method, and not on whether the item has a
#' CBS row: those two coincide on today's data, and that coincidence was
#' the only thing keeping the figures out of a published number. Give item
#' 5001 a CBS row and the earlier, `"keep"`-only refusal let the whole
#' 12.40 Gt through on the default method, silently.
#'
#' No published number moves. Measured on the 2025-07-14 `bilateral_trade`
#' pin `20250714T123347Z-2c392`, item 5001 carries 12.40 Gt of `tonnes` over
#' 277,201 rows - 8.9% of 1986-2003, **49.4% of 2004-2013** and 3.9% of
#' 2014-2021 - and no commodity balance sheet carries item 5001, so
#' `"drop"` removes all of it exactly as before.
#'
#' A caller who wants a trade matrix that carries item 5001 has to obtain
#' a mass for it first. [build_detailed_trade()] screens the same rows at
#' the producer, where the fix belongs, and the `bilateral_trade` pin has
#' been regenerated from it (whep#1122): the registered version carries no
#' item 5001 row at all, so this refusal is now a guard against a pin built
#' some other way.
#'
#' @returns
#' A tibble with the reported trade between countries. For efficient
#' memory usage, the tibble is not exactly in tidy format.
#' It contains the following columns:
#' - `year`: The year in which the recorded event occurred.
#' - `item_cbs_code`: FAOSTAT internal code for the item that is being traded.
#'   For code details see e.g. `add_item_cbs_name()`.
#' - `bilateral_trade`: Square matrix of `NxN` dimensions where `N` is the
#'   total number of countries being considered. The matrix row and column
#'   names are exactly equal and they represent country codes.
#'   - Row name: Canonical reporting `polity_code` (e.g. `"ESP-1800-2025"`) of
#'     the exporting polity.
#'   - Column name: Canonical reporting `polity_code` of the importing polity.
#'
#'   If `m` is the matrix, the value at `m["A", "B"]` is the trade from
#'   country `"A"` to country `"B"`, for the corresponding year and item, in
#'   the row's `unit` (tonnes, or head counts for live animals).
#'   The matrix can be considered _balanced_. This means:
#'   - The sum of all values from row `"A"`, where `"A"` is any country,
#'     should match the total exports from country `"A"` reported in the
#'     commodity balance sheet (which is considered more accurate for totals).
#'   - The sum of all values from column `"A"`, where `"A"` is any country,
#'     should match the total imports into country `"A"` reported in the
#'     commodity balance sheet (which is considered more accurate for totals).
#'
#'   The sums may not be exactly the expected values because of precision
#'   issues and/or the iterative proportional fitting algorithm not converging
#'   fast enough, but should be relatively very close to the desired totals.
#' - `has_cbs_totals`: `TRUE` when the matrix margins came from the
#'   commodity balance sheet, `FALSE` when the item had no CBS row for
#'   that year and its margins were taken from the reported bilateral
#'   flows themselves. Always `TRUE` unless
#'   `method_items_not_in_cbs = "keep"`.
#' - `method_items_not_in_cbs`: the treatment chosen for items with no
#'   CBS row, recorded so a downstream consumer can tell which variant it
#'   is holding.
#' - `unit`: the denomination of the matrix values, taken from the CBS
#'   margins it was balanced onto: `"tonnes"`, or `"heads"` for the live
#'   animals. A matrix balanced onto its own reported flows
#'   (`has_cbs_totals == FALSE`) takes the unit of its seed (`"tonnes"`
#'   under `"target"` and `"tonnes"`, or the single homogeneous `seed_unit`
#'   under `"match_single_unit"`).
#' - `seed_unit`: the physical unit (`"tonnes"` or `"heads"`) of the
#'   observed bilateral seed rows that supplied partner structure before
#'   balancing. Matches `unit` under `"target"`, is always `"tonnes"` under
#'   `"tonnes"`, and is `"heads"` for homogeneous head-only groups under
#'   `"match_single_unit"`.
#' - `method_seed_unit`: the seed-unit method chosen, see
#'   `method_seed_unit`.
#'
#'  The step by step approach to obtain this data tries to follow the FABIO
#'  model and is explained below. All the steps are performed separately for
#'  each group of year and item.
#'  - From the FAOSTAT reported bilateral trade, there are sometimes two values
#'    for one trade flow: the exported amount claimed by the reporter country
#'    and the import amount claimed by the partner country. Here, the export
#'    data was preferred, i.e., if country `"A"` says it exported `X` tonnes to
#'    country `"B"` but country `"B"` claims they got `Y` tonnes from country
#'    `"A"`, we trust the export data `X`. This choice is only needed if there
#'    exists a reported amount from both sides. Otherwise, the single existing
#'    report is chosen.
#'  - Complete the country data, that is, add any missing combinations of
#'    country trade with NAs, which will be estimated later. In the matrix
#'    form, this doesn't increase the memory usage since we had to build a
#'    matrix anyway (for the balancing algorithm), and the _empty_ parts also
#'    take up memory. This is also done for total imports/exports from the
#'    commodity balance sheet, but these are directly filled with 0s instead.
#'  - The total imports and exports from the commodity balance sheet are
#'    balanced by downscaling the largest of the two to match the lowest.
#'    This is done in the following way:
#'    - If `total_imports > total_exports`: Set `import` as
#'      `total_exports * import / total_import`.
#'    - If `total_exports > total_exports`: Set `export` as
#'      `total_exports * export / total_export`.
#'  - The missing data in the matrix must be estimated. It's done like this:
#'    - For each pair of exporter `i` and importer `j`, we estimate a bilateral
#'      trade `m[i, j]` using the export shares of `i` and import shares of `j`
#'      from the commodity balance sheet:
#'        - `est_1 <- exports[i] * imports[j] / sum(imports)`, i.e., total
#'          exports of country `i` spread among other countries' import shares.
#'        - `est_2 <- imports[j] * exports[i] / sum(exports)`, i.e. total
#'          imports of country `j` spread among other countries' export shares.
#'        - `est <- (est_1 + est_2) / 2`, i.e., the mean of both estimates.
#'
#'      In the above computations, exports and imports are the original values
#'      before they were balanced.
#'    - The estimates for data that already existed (i.e. non-NA) are discarded.
#'      For the ones left, for each row (i.e. exporter country), we get the
#'      difference between its balanced total export and the sum of original
#'      non-estimated data. The result is the _`gap`_ we can actually fill with
#'      estimates, so as to not get past the reported total export. If the sum
#'      of non-discarded estimates is larger, it must be downscaled and spread
#'      by computing
#'      `gap * non_discarded_estimate / sum(non_discarded_estimates)`.
#'    - The estimates are divided by a _trust factor_, in the sense that we
#'      don't rely on the whole value, thinking that a non-present value might
#'      actually be because that specific trade was 0, so we don't overestimate
#'      too much. The chosen factor is 10%, so only 10% of the estimate's value
#'      is actually used to fill the NA from the original bilateral trade
#'      matrix.
#'  - The matrix is balanced, as mentioned before, using the
#'    [iterative proportional fitting algorithm](
#'      https://en.wikipedia.org/wiki/Iterative_proportional_fitting
#'    ). The target sums for rows and columns are respectively the balanced
#'    exports and imports computed from the commodity balance sheet.
#'
#' @inheritSection whep_read_file The batch pin on the build path
#'
#' @export
#'
#' @examples
#' get_bilateral_trade(example = TRUE)
get_bilateral_trade <- function(
  example = FALSE,
  cbs = NULL,
  method_items_not_in_cbs = c("drop", "keep", "abort"),
  method_seed_unit = c("target", "tonnes", "match_single_unit"),
  dedup_unit_policy = c("legacy_unitless", "by_unit")
) {
  method <- rlang::arg_match(method_items_not_in_cbs)
  seed_method <- rlang::arg_match(method_seed_unit)
  dedup_policy <- rlang::arg_match(dedup_unit_policy)

  if (example) {
    return(.example_get_bilateral_trade())
  }

  if (is.null(cbs)) {
    cbs <- get_wide_cbs()
  }
  cbs <- .ensure_polity_key(cbs)
  # `unit` is kept when present and checked in `.cbs_margin_units()`, which
  # aborts naming the missing column rather than letting `select()` do it.
  cbs <- cbs |>
    dplyr::select(
      "year",
      "item_cbs_code",
      "polity_code",
      dplyr::any_of("unit"),
      "export",
      "import"
    )
  .check_btd_finite(cbs$export, "CBS export margin")
  .check_btd_finite(cbs$import, "CBS import margin")

  cli::cli_progress_step("Reading raw bilateral trade data")
  # The `bilateral_trade` pin is `build_detailed_trade()`'s own output, run on
  # the raw `faostat-trade-bilateral` pin (whep#1122). See the pin-batch
  # section of `whep_read_file()` for what the 2025-07-14 version it replaced
  # held and dropped (#1054).
  btd <- "bilateral_trade" |>
    whep_read_file() |>
    .clean_bilateral_trade(
      resolve_legacy = TRUE,
      dedup_unit_policy = dedup_policy
    )

  codes <- .get_all_country_codes(btd, cbs)

  cli::cli_progress_step(
    "Balancing trade matrices ({nrow(btd)} year-item groups)"
  )
  out <- btd |>
    .nest_by_year_item_code(cbs, codes, method, seed_method) |>
    .process_bilateral_trade(codes) |>
    dplyr::select(-total_trade) |>
    dplyr::mutate(method_items_not_in_cbs = method) |>
    dplyr::relocate(
      unit,
      seed_unit,
      method_seed_unit,
      .after = dplyr::last_col()
    )
  .carry_access_from(out, btd, cbs)
}

.carry_access_from <- function(out, ...) {
  inputs <- list(...)
  for (x in inputs) {
    if (.has_restricted_access(x)) {
      return(whep_carry_access(out, x))
    }
  }
  out
}

.fast_tbl <- function(cols, nr) {
  attr(cols, "row.names") <- c(NA_integer_, -as.integer(nr))
  class(cols) <- c("tbl_df", "tbl", "data.frame")
  cols
}

.process_bilateral_trade <- function(btd, codes) {
  n <- length(codes)
  code_vals <- levels(codes)
  ngroups <- nrow(btd)
  # mclapply() forks, which is unavailable on Windows, and R CMD check caps
  # forked workers at two. `.parallel_workers()` applies both constraints,
  # here and in spatialize.R. Each group is balanced independently and
  # mclapply preserves input order, so the output is identical at any
  # worker count -- asserted in test_bilateral_trade.R.
  n_cores <- .parallel_workers()
  shared_dn <- list(code_vals, code_vals)
  flows_list <- btd$bilateral_trade
  totals_list <- btd$total_trade

  expand_in_worker <- n_cores <= 1L
  results <- parallel::mclapply(
    seq_len(ngroups),
    function(i) {
      .balance_trade_group(
        flows_list[[i]],
        totals_list[[i]],
        n = n,
        code_vals = code_vals,
        expand = expand_in_worker,
        dimnames = shared_dn
      )
    },
    mc.cores = n_cores
  )

  btd$bilateral_trade <- if (expand_in_worker) {
    results
  } else {
    lapply(results, .expand_trade_matrix, n = n, dimnames = shared_dn)
  }
  btd
}

.expand_trade_matrix <- function(compact, n, dimnames) {
  result <- matrix(0, nrow = n, ncol = n, dimnames = dimnames)
  if (!is.null(compact) && length(compact$r) > 0L && length(compact$c) > 0L) {
    result[compact$r, compact$c] <- compact$v
  }
  result
}

.balance_trade_group <- function(
  flows,
  total_trade,
  n,
  code_vals,
  expand = FALSE,
  dimnames = NULL
) {
  targets <- .trade_targets_fast(total_trade, code_vals, n)
  b_exports <- targets$balanced_export
  b_imports <- targets$balanced_import

  if (sum(b_exports) == 0 && sum(b_imports) == 0) {
    return(
      if (expand) matrix(0, nrow = n, ncol = n, dimnames = dimnames) else NULL
    )
  }

  active <- which(b_exports > 0 | b_imports > 0)
  m <- length(active)
  act_pos <- integer(n)
  act_pos[active] <- seq_len(m)

  sub_info <- .build_active_trade_sub(
    flows,
    act_pos,
    active,
    n,
    m,
    code_vals
  )
  sub <- .fill_active_trade_sub(
    sub_info$sub,
    sub_info$obs_row_sum,
    targets,
    active
  )
  sub[sub == 0] <- 1
  diag(sub) <- 0

  core <- .ipf_2d_core(sub, b_exports[active], b_imports[active])
  compact <- list(
    r = active[core$exp_pos],
    c = active[core$imp_pos],
    v = core$sub
  )
  if (expand) .expand_trade_matrix(compact, n, dimnames) else compact
}

.trade_targets_fast <- function(total_trade, code_vals, n) {
  if (!rlang::has_name(total_trade, "polity_code")) {
    return(list(
      export = total_trade$export,
      import = total_trade$import,
      balanced_export = total_trade$balanced_export,
      balanced_import = total_trade$balanced_import
    ))
  }
  geo_vec <- total_trade$polity_code
  if (
    is.factor(geo_vec) &&
      length(geo_vec) == n &&
      identical(levels(geo_vec), code_vals) &&
      identical(as.integer(geo_vec), seq_len(n))
  ) {
    return(list(
      export = total_trade$export,
      import = total_trade$import,
      balanced_export = total_trade$balanced_export,
      balanced_import = total_trade$balanced_import
    ))
  }
  idx <- data.table::chmatch(code_vals, as.character(geo_vec))
  list(
    export = .target_by_index(total_trade$export, idx),
    import = .target_by_index(total_trade$import, idx),
    balanced_export = .target_by_index(total_trade$balanced_export, idx),
    balanced_import = .target_by_index(total_trade$balanced_import, idx)
  )
}

.build_active_trade_sub <- function(
  flows,
  act_pos,
  active,
  n,
  m,
  code_vals
) {
  from_v <- flows$from_code
  to_v <- flows$to_code
  r_all <- data.table::chmatch(
    if (is.character(from_v)) from_v else as.character(from_v),
    code_vals
  )
  c_all <- data.table::chmatch(
    if (is.character(to_v)) to_v else as.character(to_v),
    code_vals
  )

  vals <- as.numeric(flows$value)
  .check_btd_finite(vals, "Bilateral trade value")
  vals[is.na(vals)] <- 0
  valid_rc <- !is.na(r_all) & !is.na(c_all)
  ra <- act_pos[r_all]
  keep_r <- valid_rc & ra > 0L

  if (!any(keep_r)) {
    return(list(
      sub = matrix(NA_real_, nrow = m, ncol = m),
      obs_row_sum = numeric(m)
    ))
  }

  ra_k <- ra[keep_r]
  c_k <- c_all[keep_r]
  v_k <- vals[keep_r]
  ca_k <- act_pos[c_k]

  if (all(ca_k > 0L)) {
    sub <- .fill_matrix_indexed(m, m, ra_k + (ca_k - 1L) * m, v_k)
    return(list(
      sub = sub,
      obs_row_sum = .rowSums(sub, m, m, na.rm = TRUE)
    ))
  }

  # Include flows to inactive columns in exact column order 1..n so row sums
  # match `.rowSums(full_matrix, n, n, na.rm = TRUE)` bit-for-bit.
  obs_rows <- .fill_matrix_indexed(m, n, ra_k + (c_k - 1L) * m, v_k)
  list(
    sub = obs_rows[, active, drop = FALSE],
    obs_row_sum = .rowSums(obs_rows, m, n, na.rm = TRUE)
  )
}

.fill_matrix_indexed <- function(nr, nc, lin, vals) {
  mat <- matrix(NA_real_, nrow = nr, ncol = nc)
  if (length(lin) == 0L) {
    return(mat)
  }
  if (!anyDuplicated(lin)) {
    mat[lin] <- vals
    return(mat)
  }
  u_lin <- unique(lin)
  agg <- rowsum(vals, match(lin, u_lin), reorder = TRUE)
  mat[u_lin] <- agg[, 1L]
  mat
}

.fill_active_trade_sub <- function(sub, obs_row_sum, targets, active) {
  na_mask <- is.na(sub)
  exports <- targets$export
  imports <- targets$import
  sum_exp <- sum(exports)
  sum_imp <- sum(imports)

  if (sum_exp == 0 || sum_imp == 0) {
    sub[na_mask] <- 0
    diag(sub) <- 0
    return(sub)
  }

  scale_est <- (1 / sum_imp + 1 / sum_exp) / 2
  estimate <- tcrossprod(exports[active], imports[active] * scale_est)
  estimate[!na_mask] <- 0

  balances <- pmax(targets$balanced_export[active] - obs_row_sum, 0)
  nr <- nrow(sub)
  nc <- ncol(sub)
  row_sums <- .rowSums(estimate, nr, nc, na.rm = TRUE)
  scale <- rep.int(0.1, nr)
  needs_scale <- row_sums > 0 & row_sums > balances
  scale[needs_scale] <- (balances[needs_scale] / row_sums[needs_scale]) * 0.1
  sub[na_mask] <- (estimate * scale)[na_mask]
  diag(sub) <- 0
  sub
}

.balance_matrix <- function(trade_matrix, total_trade) {
  targets <- .trade_targets(total_trade, trade_matrix)
  exports <- targets$balanced_export
  imports <- targets$balanced_import
  n <- length(exports)

  if (sum(exports) == 0 && sum(imports) == 0) {
    # Keep the country dimnames here too: the documented contract is name
    # indexing (`m["A", "B"]`), so the zero path must stay indexable.
    return(matrix(
      0,
      nrow = n,
      ncol = n,
      dimnames = dimnames(trade_matrix)
    ))
  }

  # Only run IPF on active countries to reduce matrix size.
  # Inactive countries (0 export and 0 import) would be
  # forced to 0 by IPF anyway, so excluding them gives the
  # same result with much less computation.
  active <- which(exports > 0 | imports > 0)
  sub <- trade_matrix[active, active, drop = FALSE]
  sub[sub == 0] <- 1
  # RAS/IPF scales multiplicatively, so a cell that is genuinely 0 going in
  # stays 0 through every iteration; but the seeding line above treats the
  # diagonal (self-trade, always 0) like any other unobserved zero, which
  # would let IPF allocate a spurious i -> i flow to hit the row/column
  # totals. Re-zero it so self-trade can never re-enter the balanced matrix.
  sub <- .zero_diagonal(sub)
  sub <- .ipf_2d(sub, exports[active], imports[active])

  result <- matrix(
    0,
    nrow = n,
    ncol = n,
    dimnames = dimnames(trade_matrix)
  )
  result[active, active] <- sub
  result
}

.balance_total_trade <- function(total_trade) {
  total_trade |>
    dplyr::mutate(
      total_export = sum(export),
      total_import = sum(import),
      balanced_export = ifelse(
        total_export > total_import,
        total_import * export / total_export,
        export
      ),
      balanced_import = ifelse(
        total_import > total_export,
        total_export * import / total_import,
        import
      )
    )
}

# Put `build_detailed_trade()`'s bilateral trade table onto the six columns
# the rest of this file works in (`year`, `from_code`, `to_code`,
# `item_cbs_code`, `unit`, `value`), resolving legacy pin codes at Boundary 1.
.clean_bilateral_trade <- function(
  btd,
  resolve_legacy = FALSE,
  dedup_unit_policy = c("legacy_unitless", "by_unit")
) {
  dedup_policy <- rlang::arg_match(dedup_unit_policy)
  cols <- .resolve_btd_geo_cols(btd, resolve_legacy = resolve_legacy)
  if (isTRUE(cols$resolve_legacy)) {
    btd <- .btd_resolve_legacy_polities(btd)
  }
  unit_vec <- btd$unit
  unit_vec[unit_vec == "Head"] <- "heads"
  elem_vec <- btd$element
  u_elem <- unique(elem_vec)
  u_lower <- stringr::str_to_lower(u_elem)
  if (!identical(u_elem, u_lower)) {
    elem_vec <- u_lower[match(elem_vec, u_elem)]
  }
  .check_btd_element(elem_vec)
  .check_btd_finite(btd$value, "Bilateral trade value")
  is_export <- !is.na(elem_vec) & elem_vec == "export"
  from <- btd[[cols$partner]]
  from[is_export] <- btd[[cols$reporter]][is_export]
  to <- btd[[cols$reporter]]
  to[is_export] <- btd[[cols$partner]][is_export]
  if (isTRUE(cols$is_polity)) {
    from_code <- as.character(from)
    to_code <- as.character(to)
  } else {
    from_code <- as.integer(from)
    to_code <- as.integer(to)
  }
  year_vec <- as.integer(btd$year)
  item_vec <- as.integer(btd$item_cbs_code)
  .report_missing_btd_codes(item_vec)

  slim <- .fast_tbl(
    list(
      year = year_vec,
      from_code = from_code,
      to_code = to_code,
      item_cbs_code = item_vec,
      unit = unit_vec,
      value = btd$value,
      element = elem_vec
    ),
    length(year_vec)
  )
  slim <- .prefer_flow_direction(
    slim,
    "export",
    dedup_unit_policy = dedup_policy
  )
  if (isTRUE(cols$resolve_legacy)) {
    keep_pol <- !is.na(slim$from_code) & !is.na(slim$to_code)
    slim <- .slice_btd_rows(slim, keep_pol)
  }
  slim$element <- NULL
  .carry_access_from(slim, btd)
}

.btd_resolve_legacy_polities <- function(btd) {
  out <- tibble::as_tibble(btd)
  if (!rlang::has_name(out, "polity_code")) {
    out <- .ensure_polity_key(out, polity_col = "polity_code")
  }
  if (!rlang::has_name(out, "partner_polity_code")) {
    partner_tbl <- tibble::tibble(
      year = out$year,
      ..partner_area = out[["area_code_partner"]]
    ) |>
      .ensure_polity_key(
        polity_col = "partner_polity_code",
        area_col = "..partner_area"
      )
    out$partner_polity_code <- partner_tbl$partner_polity_code
  }
  out
}

.resolve_btd_geo_cols <- function(btd, resolve_legacy = FALSE) {
  pol_rep <- if ("polity_code" %in% names(btd)) {
    "polity_code"
  } else if ("reporting_polity_code" %in% names(btd)) {
    "reporting_polity_code"
  } else {
    NULL
  }
  if (!is.null(pol_rep) && "partner_polity_code" %in% names(btd)) {
    .check_btd_schema(btd, c(pol_rep, "partner_polity_code"))
    return(list(
      reporter = pol_rep,
      partner = "partner_polity_code",
      is_polity = TRUE,
      resolve_legacy = FALSE
    ))
  }
  legacy_cols <- c("area_code", "area_code_partner")
  if (all(legacy_cols %in% names(btd))) {
    .check_btd_schema(btd, legacy_cols)
    if (isTRUE(resolve_legacy)) {
      return(list(
        reporter = "polity_code",
        partner = "partner_polity_code",
        is_polity = TRUE,
        resolve_legacy = TRUE
      ))
    }
    return(list(
      reporter = legacy_cols[[1L]],
      partner = legacy_cols[[2L]],
      is_polity = FALSE,
      resolve_legacy = FALSE
    ))
  }
  .check_btd_schema(btd, c("polity_code", "partner_polity_code"))
}

.check_btd_schema <- function(
  btd,
  geo_cols = c("polity_code", "partner_polity_code")
) {
  required <- c(
    "year",
    geo_cols,
    "element",
    "item_cbs_code",
    "unit",
    "value"
  )
  missing <- setdiff(required, names(btd))
  if (length(missing) == 0) {
    return(invisible(btd))
  }
  cli::cli_abort(
    c(
      "Bilateral trade data is missing required column{?s}: \\
       {.field {missing}}.",
      "i" = "Expected {.fun build_detailed_trade} output schema.",
      "i" = "Columns present: {.field {names(btd)}}."
    ),
    class = "whep_btd_schema"
  )
}

.check_btd_element <- function(elem_vec) {
  if (length(elem_vec) == 0L) {
    return(invisible(NULL))
  }
  bad <- is.na(elem_vec) | !(elem_vec %in% c("export", "import"))
  if (any(bad)) {
    vals <- unique(elem_vec[bad])
    cli::cli_abort(
      c(
        "Bilateral trade {.field element} has invalid value{?s}: \\
         {.val {vals}}.",
        "i" = "Expected {.val export} or {.val import} (case-insensitive)."
      ),
      class = "whep_btd_invalid_element"
    )
  }
  invisible(NULL)
}

.check_btd_finite <- function(x, label, allow_na = TRUE) {
  bad <- if (isTRUE(allow_na)) {
    length(x) > 0L && any(is.infinite(x))
  } else {
    length(x) > 0L && any(!is.finite(x))
  }
  if (bad) {
    msg <- if (isTRUE(allow_na)) {
      "{label} must not contain infinite values."
    } else {
      "{label} must contain only finite values (no NA, NaN, or Inf)."
    }
    cli::cli_abort(
      msg,
      class = "whep_btd_nonfinite"
    )
  }
  invisible(NULL)
}

.dedup_unit_family <- function(unit) {
  u <- as.character(unit)
  is_head <- !is.na(u) & u %in% c("Head", "1000 Head", "1000 heads")
  if (any(is_head)) {
    u[is_head] <- "heads"
  }
  u
}

.report_missing_btd_codes <- function(codes) {
  n_missing <- sum(is.na(codes))
  if (n_missing == 0) {
    return(invisible(codes))
  }
  cli::cli_warn(
    c(
      "{n_missing} bilateral trade row{?s} carr{?ies/y} no \\
       {.field item_cbs_code} and will be dropped.",
      "i" = "{.fun build_detailed_trade} drops its own unmapped items, so a \\
             missing code here means the data was not built by it."
    ),
    class = "whep_btd_item_code_missing"
  )
}

# Keep all rows with preferred direction (Import, Export)
# when both of them exist. Otherwise use the one present.
.prefer_flow_direction <- function(
  bilateral_trade,
  direction,
  dedup_unit_policy = c("legacy_unitless", "by_unit")
) {
  dedup_policy <- rlang::arg_match(dedup_unit_policy)
  include_unit <- dedup_policy == "by_unit"
  if (include_unit) {
    .check_flow_unit_col(bilateral_trade)
  }
  el <- bilateral_trade$element
  is_preferred <- !is.na(el) & el == direction
  need_check <- !is_preferred
  if (!any(need_check) || !any(is_preferred)) {
    return(bilateral_trade)
  }
  key <- .flow_direction_key(bilateral_trade, include_unit = include_unit)
  has_preferred <- key[need_check] %in% key[is_preferred]
  keep <- is_preferred
  keep[need_check] <- !has_preferred
  .slice_btd_rows(bilateral_trade, keep)
}

.check_flow_unit_col <- function(bilateral_trade) {
  if (rlang::has_name(bilateral_trade, "unit")) {
    return(invisible(bilateral_trade))
  }
  cli::cli_abort(
    c(
      "{.arg dedup_unit_policy} = {.val by_unit} requires a \\
       {.field unit} column.",
      "i" = "Columns present: {.field {names(bilateral_trade)}}."
    ),
    class = "whep_btd_missing_unit"
  )
}

.match_key_index <- function(vec, u_vec) {
  if (is.character(vec)) {
    data.table::chmatch(vec, u_vec) - 1L
  } else {
    match(vec, u_vec) - 1L
  }
}

.flow_direction_key <- function(bilateral_trade, include_unit = FALSE) {
  if (isTRUE(include_unit)) {
    .check_flow_unit_col(bilateral_trade)
  }
  from_vec <- bilateral_trade$from_code
  to_vec <- bilateral_trade$to_code
  year_vec <- bilateral_trade$year
  item_vec <- bilateral_trade$item_cbs_code

  u_from <- unique(from_vec)
  u_to <- unique(to_vec)
  u_year <- unique(year_vec)
  u_item <- unique(item_vec)

  n_from <- as.numeric(length(u_from))
  n_to <- as.numeric(length(u_to))
  n_year <- as.numeric(length(u_year))
  n_item <- as.numeric(length(u_item))
  card <- n_from * n_to * n_year * n_item

  unit_vec <- if (isTRUE(include_unit)) {
    .dedup_unit_family(bilateral_trade$unit)
  } else {
    NULL
  }
  u_unit <- if (isTRUE(include_unit)) unique(unit_vec) else NULL
  if (isTRUE(include_unit)) {
    card <- card * as.numeric(length(u_unit))
  }

  if (card >= 4.5e15) {
    if (isTRUE(include_unit)) {
      unit_lbl <- dplyr::if_else(is.na(unit_vec), "\037", unit_vec)
      return(paste(
        from_vec,
        to_vec,
        year_vec,
        item_vec,
        unit_lbl,
        sep = "\r"
      ))
    }
    return(paste(from_vec, to_vec, year_vec, item_vec, sep = "\r"))
  }

  i_from <- .match_key_index(from_vec, u_from)
  i_to <- .match_key_index(to_vec, u_to)
  i_year <- match(year_vec, u_year) - 1L
  i_item <- match(item_vec, u_item) - 1L
  if (isTRUE(include_unit)) {
    i_unit <- data.table::chmatch(unit_vec, u_unit) - 1L
    i_item <- if (card < 2147483647) {
      i_item + length(u_item) * i_unit
    } else {
      i_item + n_item * i_unit
    }
  }
  if (card < 2147483647) {
    return(
      i_from +
        length(u_from) *
          (i_to +
            length(u_to) * (i_year + length(u_year) * i_item))
    )
  }
  i_from + n_from * (i_to + n_to * (i_year + n_year * i_item))
}

.slice_btd_rows <- function(df, keep) {
  if (!tibble::is_tibble(df) || anyNA(keep)) {
    return(df[keep, ])
  }
  if (all(keep)) {
    return(df)
  }
  idx <- which(keep)
  cols <- lapply(unclass(df), `[`, idx)
  out <- .fast_tbl(cols, length(idx))
  .carry_access_from(out, df)
}

.fill_missing_trade <- function(trade_matrix, total_trade) {
  targets <- .trade_targets(total_trade, trade_matrix)
  exports <- targets$export
  imports <- targets$import
  balanced_exports <- targets$balanced_export

  na_mask <- is.na(trade_matrix)
  estimate <- .estimate_bilateral_trade(exports, imports)
  estimate[!na_mask] <- 0

  balances <- balanced_exports -
    .rowSums(trade_matrix, nrow(trade_matrix), ncol(trade_matrix), na.rm = TRUE)
  balances <- pmax(balances, 0)

  estimate <- .downscale_estimate_matrix(estimate, balances)

  # According to FABIO, missing data may be because it's truly zero,
  # so only use a small ratio of the estimate just in case.
  # TODO: Adapt this to our needs
  k_trust_factor <- 0.1
  trade_matrix[na_mask] <- estimate[na_mask] * k_trust_factor
  # The diagonal (a country trading with itself) starts NA from
  # .build_trade_matrix() and would otherwise be filled by the estimate above,
  # like any other missing cell -- but self-trade is never a real flow.
  .zero_diagonal(trade_matrix)
}

# Force the diagonal of a country x country trade matrix to exactly 0. A
# country never trades with itself; used both after estimating missing trade
# (.fill_missing_trade()) and after IPF's zero-seeding step (.balance_matrix())
# so self-trade can never re-enter the matrix.
.zero_diagonal <- function(trade_matrix) {
  diag(trade_matrix) <- 0
  trade_matrix
}

.trade_targets <- function(total_trade, trade_matrix) {
  use_names <- rlang::has_name(total_trade, "polity_code") &&
    !is.null(rownames(trade_matrix)) &&
    !is.null(colnames(trade_matrix))

  if (!use_names) {
    return(list(
      export = total_trade$export,
      import = total_trade$import,
      balanced_export = total_trade$balanced_export,
      balanced_import = total_trade$balanced_import
    ))
  }

  geo_codes <- as.character(total_trade$polity_code)
  row_idx <- match(rownames(trade_matrix), geo_codes)
  col_idx <- match(colnames(trade_matrix), geo_codes)

  list(
    export = .target_by_index(total_trade$export, row_idx),
    import = .target_by_index(total_trade$import, col_idx),
    balanced_export = .target_by_index(
      total_trade$balanced_export,
      row_idx
    ),
    balanced_import = .target_by_index(
      total_trade$balanced_import,
      col_idx
    )
  )
}

.target_by_index <- function(values, idx) {
  result <- rep(0, length(idx))
  valid <- !is.na(idx)
  result[valid] <- values[idx[valid]]
  result[is.na(result)] <- 0
  result
}

.downscale_estimate_matrix <- function(needed_estimates, balances) {
  nr <- nrow(needed_estimates)
  nc <- ncol(needed_estimates)
  row_sums <- .rowSums(needed_estimates, nr, nc, na.rm = TRUE)
  scale <- rep.int(1, nr)
  needs_scale <- row_sums > 0 & row_sums > balances
  scale[needs_scale] <- balances[needs_scale] / row_sums[needs_scale]
  needed_estimates * scale
}

.nest_by_year_item_code <- function(
  btd,
  cbs,
  codes,
  method = "drop",
  seed_method = "target"
) {
  margin_units <- .cbs_margin_units(cbs)
  cbs <- cbs |>
    dplyr::select(-unit)
  cbs$polity_code <- factor(cbs$polity_code, levels = codes)

  # The CBS-item filter is a row filter on the item code alone, so it can run
  # before the unit filter without changing what survives both. Doing it first
  # scopes the two warnings below to the items that would actually have
  # reached a matrix.
  #
  # The unit step is `.normalise_trade_units()` rather than a bare
  # `unit %in% c("tonnes", "heads")` filter so that a label outside that pair
  # cannot leave without a word, as FAOSTAT's `1000 Head` did everywhere else
  # in the trade chain (whep#1092). On the current `bilateral_trade` pin,
  # which carries only `tonnes` and `Head`, it is a no-op. Which of those
  # units *seeds* each matrix is `seed_method` (whep#1031).
  in_cbs <- btd |>
    .normalise_trade_units() |>
    .filter_only_items_in_cbs(cbs, method)

  single_units <- if (seed_method == "match_single_unit") {
    .hts_single_unit_map(in_cbs)
  } else {
    NULL
  }

  out <- in_cbs |>
    .seed_bilateral_trade(
      margin_units,
      seed_method,
      single_units = single_units
    ) |>
    .warn_seedless_trade_groups(in_cbs) |>
    .nest_btd_by_year_item() |>
    .attach_total_trade(cbs, codes, method) |>
    .attach_matrix_unit(margin_units, seed_method, single_units)
  .carry_access_from(out, btd, cbs)
}

.group_year_item_rows <- function(yr, it) {
  n <- length(yr)
  if (n == 0L) {
    return(list(year = yr[0L], item_cbs_code = it[0L], rows = list()))
  }
  gl <- vctrs::vec_group_loc(.fast_tbl(
    list(year = yr, item_cbs_code = it),
    n
  ))
  list(
    year = gl$key$year,
    item_cbs_code = gl$key$item_cbs_code,
    rows = gl$loc
  )
}

.nest_btd_by_year_item <- function(df) {
  req <- c("year", "item_cbs_code", "from_code", "to_code", "value")
  if (!all(names(df) %in% req)) {
    return(tidyr::nest(
      df,
      bilateral_trade = c(from_code, to_code, value),
      .by = c(year, item_cbs_code)
    ))
  }
  if (nrow(df) == 0L) {
    return(.fast_tbl(
      list(
        year = df$year[0L],
        item_cbs_code = df$item_cbs_code[0L],
        bilateral_trade = list()
      ),
      0L
    ))
  }
  g <- .group_year_item_rows(df$year, df$item_cbs_code)
  from_v <- df$from_code
  to_v <- df$to_code
  val_v <- df$value
  bt_list <- lapply(g$rows, function(idx) {
    .fast_tbl(
      list(
        from_code = from_v[idx],
        to_code = to_v[idx],
        value = val_v[idx]
      ),
      length(idx)
    )
  })
  .fast_tbl(
    list(
      year = g$year,
      item_cbs_code = g$item_cbs_code,
      bilateral_trade = bt_list
    ),
    length(g$year)
  )
}

# One unit per (year, item) of the CBS margins, the unit each matrix is
# balanced onto and therefore denominated in. `get_wide_cbs()` labels every
# row since whep#1055; a frame without the label, or with two units for one
# (year, item), cannot say what its matrix would be counting.
.cbs_margin_units <- function(cbs) {
  .abort_if_units_mixed(
    cbs,
    "CBS trade margins",
    key_cols = c("year", "item_cbs_code")
  )
  dt <- data.table::setDT(list(
    year = cbs$year,
    item_cbs_code = cbs$item_cbs_code,
    margin_unit = cbs$unit
  ))
  u <- unique(dt)
  out <- .fast_tbl(as.list(u), nrow(u))
  .carry_access_from(out, cbs)
}

# Reduce the bilateral rows to the ones that seed a matrix, and drop `unit`.
#
# - `"tonnes"`: the mass rows only, whatever the margins count.
# - `"target"`: the rows in the unit of the margins the matrix is balanced
#   onto. A (year, item) with no CBS row has no margins to take a unit from;
#   it is either dropped by the inner join in `.attach_total_trade()` or,
#   under `method_items_not_in_cbs = "keep"`, balanced onto its own seed, and
#   there the documented denomination is tonnes, so tonnes seed it.
.seed_bilateral_trade <- function(
  btd,
  margin_units,
  seed_method,
  single_units = NULL
) {
  if (seed_method == "tonnes") {
    return(.mass_only_bilateral_trade(btd))
  }
  if (seed_method == "match_single_unit") {
    if (is.null(single_units)) {
      return(.hts_seed_single_unit(btd))
    }
    return(.hts_seed_single_unit(btd, unit_map = single_units))
  }

  m_unit <- .lookup_margin_unit(btd, margin_units)
  if (is.null(m_unit)) {
    seeded <- btd |>
      dplyr::left_join(margin_units, dplyr::join_by(year, item_cbs_code)) |>
      dplyr::mutate(margin_unit = dplyr::coalesce(margin_unit, "tonnes"))
    .warn_off_margin_unit_rows(dplyr::filter(seeded, unit != margin_unit))
    return(
      seeded |>
        dplyr::filter(unit == margin_unit) |>
        dplyr::select(-unit, -margin_unit)
    )
  }

  unit_vec <- btd$unit
  is_off <- !is.na(unit_vec) & unit_vec != m_unit
  if (any(is_off)) {
    off <- .slice_btd_rows(btd, is_off)
    off$margin_unit <- m_unit[is_off]
    .warn_off_margin_unit_rows(off)
  }

  keep <- !is.na(unit_vec) & unit_vec == m_unit
  out <- .slice_btd_rows(btd, keep)
  out$unit <- NULL
  out
}

.lookup_margin_unit <- function(btd, margin_units) {
  if (nrow(margin_units) == 0L) {
    return(rep.int("tonnes", nrow(btd)))
  }
  mu_y <- margin_units$year
  mu_i <- margin_units$item_cbs_code
  if (anyNA(mu_y) || anyNA(mu_i)) {
    return(NULL)
  }
  u_y <- unique(mu_y)
  u_i <- unique(mu_i)
  ny <- as.numeric(length(u_y))
  ni <- as.numeric(length(u_i))
  if (ny * ni >= 4.5e15) {
    return(NULL)
  }
  if (ny * ni < 2147483647) {
    ny_i <- length(u_y)
    mu_k <- (match(mu_y, u_y) - 1L) + ny_i * (match(mu_i, u_i) - 1L)
    btd_k <- (match(btd$year, u_y) - 1L) +
      ny_i * (match(btd$item_cbs_code, u_i) - 1L)
  } else {
    mu_k <- (match(mu_y, u_y) - 1L) + ny * (match(mu_i, u_i) - 1L)
    btd_k <- (match(btd$year, u_y) - 1L) +
      ny * (match(btd$item_cbs_code, u_i) - 1L)
  }
  m_unit <- margin_units$margin_unit[match(btd_k, mu_k)]
  m_unit[is.na(m_unit)] <- "tonnes"
  m_unit
}

# Say what the `"target"` seed leaves out: rows reported in a unit other than
# the one their matrix is balanced onto. On the 20250714 pin these are the
# tonnes rows FAOSTAT adds for live animals from 2014, whose matrices are
# balanced onto head counts.
.warn_off_margin_unit_rows <- function(off) {
  if (nrow(off) == 0) {
    return(invisible(NULL))
  }
  by_unit <- off |>
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      .by = c(unit, margin_unit)
    ) |>
    dplyr::mutate(
      label = paste0(signif(value, 4), " ", unit, " vs ", margin_unit)
    )
  items <- length(unique(off$item_cbs_code))
  cli::cli_warn(c(
    "Dropped {nrow(off)} bilateral trade row{?s} not in the unit of the \\
     CBS margins {?its/their} matrix is balanced onto.",
    "i" = "Reported vs margin unit: {by_unit$label}.",
    "i" = "{items} CBS item{cli::qty(items)}{?s} affected; each matrix is \\
           seeded in its margins' own unit ({.arg method_seed_unit} = \\
           {.val target})."
  ))
}

# Record what each matrix counts (`unit`) and which physical unit seeded its
# partner structure (`seed_unit`).
.attach_matrix_unit <- function(
  nested,
  margin_units,
  seed_method,
  single_units = NULL
) {
  n_rows <- nrow(nested)
  mu_hit <- .match_year_item(
    nested$year,
    nested$item_cbs_code,
    margin_units$year,
    margin_units$item_cbs_code
  )
  m_unit <- rep.int(NA_character_, n_rows)
  ok_mu <- !is.na(mu_hit)
  if (any(ok_mu)) {
    m_unit[ok_mu] <- as.character(margin_units$margin_unit[mu_hit[ok_mu]])
  }

  cols <- as.list(nested)
  if (seed_method == "match_single_unit" && !is.null(single_units)) {
    su_hit <- .match_year_item(
      nested$year,
      nested$item_cbs_code,
      single_units$year,
      single_units$item_cbs_code
    )
    s_unit <- rep.int(NA_character_, n_rows)
    ok_su <- !is.na(su_hit)
    if (any(ok_su)) {
      s_unit[ok_su] <- as.character(single_units$seed_unit[su_hit[ok_su]])
    }
    cols$unit <- dplyr::if_else(nested$has_cbs_totals, m_unit, s_unit)
    cols$seed_unit <- s_unit
    cols$method_seed_unit <- rep.int(seed_method, n_rows)
  } else {
    u_out <- dplyr::if_else(nested$has_cbs_totals, m_unit, "tonnes")
    cols$unit <- u_out
    cols$seed_unit <- if (seed_method == "tonnes") {
      rep.int("tonnes", n_rows)
    } else {
      u_out
    }
    cols$method_seed_unit <- rep.int(seed_method, n_rows)
  }
  .fast_tbl(cols, n_rows)
}

# Attach the CBS export/import margins each trade matrix is balanced against.
# The inner join is what actually removes an item with no CBS row, and it is
# stricter than `.filter_only_items_in_cbs()`: it keys on (year, item), so it
# also removes a CBS item in a year the CBS does not cover. Under
# `method = "keep"` those (year, item) groups are kept instead, with margins
# derived from their own reported flows -- see `.own_margin_totals()`.
.attach_total_trade <- function(nested, cbs, codes, method) {
  if (nrow(nested) == 0L) {
    out <- .fast_tbl(
      c(
        unclass(nested),
        list(total_trade = list(), has_cbs_totals = logical())
      ),
      0L
    )
    return(.carry_access_from(out, cbs))
  }

  cbs_keep <- !is.na(.match_year_item(
    cbs$year,
    cbs$item_cbs_code,
    nested$year,
    nested$item_cbs_code
  ))
  cbs_sub <- if (all(cbs_keep)) cbs else cbs[cbs_keep, , drop = FALSE]
  nested_cbs <- .get_nested_cbs(cbs_sub, codes)
  hit <- .match_year_item(
    nested$year,
    nested$item_cbs_code,
    nested_cbs$year,
    nested_cbs$item_cbs_code
  )
  has_cbs <- !is.na(hit)

  if (method != "keep") {
    idx <- which(has_cbs)
    cols <- lapply(unclass(nested), `[`, idx)
    cols$total_trade <- nested_cbs$total_trade[hit[idx]]
    cols$has_cbs_totals <- rep.int(TRUE, length(idx))
    return(.fast_tbl(cols, length(idx)))
  }

  tt_list <- vector("list", nrow(nested))
  if (any(has_cbs)) {
    tt_list[has_cbs] <- nested_cbs$total_trade[hit[has_cbs]]
  }
  if (any(!has_cbs)) {
    miss_idx <- which(!has_cbs)
    tt_list[miss_idx] <- lapply(
      nested$bilateral_trade[miss_idx],
      .own_margin_totals,
      codes
    )
  }
  ord <- order(nested$year, nested$item_cbs_code)
  cols <- lapply(unclass(nested), `[`, ord)
  cols$total_trade <- tt_list[ord]
  cols$has_cbs_totals <- has_cbs[ord]
  .fast_tbl(cols, nrow(nested))
}

.match_year_item <- function(y1, i1, y2, i2) {
  n1 <- length(y1)
  n2 <- length(y2)
  if (n1 == 0L || n2 == 0L) {
    return(rep.int(NA_integer_, n1))
  }
  u_y <- unique(y2)
  u_i <- unique(i2)
  ny <- as.numeric(length(u_y))
  ni <- as.numeric(length(u_i))
  if (ny * ni < 4.5e15) {
    my2 <- match(y2, u_y) - 1L
    mi2 <- match(i2, u_i) - 1L
    my1 <- match(y1, u_y) - 1L
    mi1 <- match(i1, u_i) - 1L
    if (ny * ni < 2147483647) {
      ny_i <- length(u_y)
      k2 <- my2 + ny_i * mi2
      k1 <- my1 + ny_i * mi1
    } else {
      k2 <- my2 + ny * mi2
      k1 <- my1 + ny * mi1
    }
    return(match(k1, k2))
  }
  data.table::chmatch(
    paste(y1, i1, sep = "\r"),
    paste(y2, i2, sep = "\r")
  )
}

# Margins for an item the CBS cannot anchor: use the item's own reported
# bilateral flows as its total exports (row sums) and imports (column sums).
# This is the honest choice available without inventing a CBS total -- it
# leaves the reported flows essentially untouched by the balancing step
# (row and column sums already agree by construction) while keeping the
# downstream code path identical to the anchored one. It is *not* a
# statement that the totals are right; `has_cbs_totals` records that they
# were self-derived.
.own_margin_totals <- function(flows, codes) {
  n <- length(codes)
  code_chr <- as.character(codes)
  exp_v <- numeric(n)
  imp_v <- numeric(n)
  if (nrow(flows) > 0L) {
    val <- as.numeric(flows$value)
    .check_btd_finite(val, "Bilateral trade value")
    val[is.na(val)] <- 0
    f_chr <- if (is.character(flows$from_code)) {
      flows$from_code
    } else {
      as.character(flows$from_code)
    }
    t_chr <- if (is.character(flows$to_code)) {
      flows$to_code
    } else {
      as.character(flows$to_code)
    }
    not_self <- is.na(f_chr) | is.na(t_chr) | f_chr != t_chr
    f_idx <- data.table::chmatch(f_chr, code_chr)
    ok_f <- not_self & !is.na(f_idx)
    if (any(ok_f)) {
      agg_f <- rowsum(val[ok_f], f_idx[ok_f], reorder = FALSE)
      exp_v[as.integer(rownames(agg_f))] <- agg_f[, 1L]
    }
    t_idx <- data.table::chmatch(t_chr, code_chr)
    ok_t <- not_self & !is.na(t_idx)
    if (any(ok_t)) {
      agg_t <- rowsum(val[ok_t], t_idx[ok_t], reorder = FALSE)
      imp_v[as.integer(rownames(agg_t))] <- agg_t[, 1L]
    }
  }
  tot_e <- sum(exp_v)
  tot_i <- sum(imp_v)
  b_exp <- if (tot_e > tot_i) tot_i * exp_v / tot_e else exp_v
  b_imp <- if (tot_i > tot_e) tot_e * imp_v / tot_i else imp_v
  .fast_tbl(
    list(
      polity_code = codes,
      export = exp_v,
      import = imp_v,
      total_export = rep.int(tot_e, n),
      total_import = rep.int(tot_i, n),
      balanced_export = b_exp,
      balanced_import = b_imp
    ),
    n
  )
}

# Reduce bilateral trade to its mass (tonnes) rows and drop `unit`, matching
# the documented `get_bilateral_trade()` contract: `m["A", "B"]` is trade in
# tonnes. Without this, `.build_trade_matrix()` sums `value` over
# `(from_code, to_code)` with no unit dimension at all, so a head-count row
# (live animals) is added straight into the tonnes column -- the same
# collapse PR #925 fixed for `.aggregate_fao_trade_to_cbs()` in build_cbs.R,
# on the same day, in a different file (whep#962). Measured on the real pin:
# 11 dual-unit items, 1.08 billion head summed into 71.0 Mt across 25.2% of
# the matrix's cells. IPF renormalises row/column totals afterwards, so the
# level comes out right and only the partner allocation is silently wrong --
# which is why this stayed invisible. Dropped rows are warned about, not
# silently discarded.
.mass_only_bilateral_trade <- function(btd) {
  u <- btd$unit
  not_na <- !is.na(u)
  is_mass <- not_na & u == "tonnes"
  is_non_mass <- not_na & !is_mass
  if (any(is_non_mass)) {
    nm_idx <- which(is_non_mass)
    units <- sort(unique(u[nm_idx]))
    items <- length(unique(btd$item_cbs_code[nm_idx]))
    tot_nm <- round(sum(btd$value[nm_idx], na.rm = TRUE))
    cli::cli_warn(c(
      "Dropped {length(nm_idx)} bilateral trade row{?s} not \\
       denominated in mass.",
      "i" = "Unit{cli::qty(length(units))}{?s}: {.val {units}}.",
      "i" = "{items} CBS item{cli::qty(items)}{?s} affected, totalling \\
             {tot_nm}.",
      "i" = "Live-animal trade is in head counts; the bilateral trade \\
             matrix is denominated in tonnes."
    ))
  }
  out <- .slice_btd_rows(btd, is_mass)
  out$unit <- NULL
  .carry_access_from(out, btd)
}

# A seed-unit filter does not merely trim a mixed cell: where a whole
# year-item group has no row in the kept unit it empties that group outright,
# and the inner join in `.nest_by_year_item_code()` then drops the group from
# the result. Under `seed_method = "tonnes"`, on the 20250714 pin, that is 283
# groups over 11 live-animal items and 1986-2013, carrying 80,104 observed
# seed cells and 7.95 bn head; FAOSTAT reports those items in Head only up to
# 2013. No matrix means `build_io_model()` sources the item wholly
# domestically (`.item_trade_shares()` returns the identity).
#
# Those cells are not a unit mixup: the items are balanced onto head-count
# margins derived by `get_livestock_cbs()` from exactly those rows, which is
# why `"target"` (whep#1031) keeps them. Under `"target"` a group empties only
# when no row is in its margins' unit, which in 2010 and 2016 happened only for
# items whose head margins are zero. Either way the loss is warned about, so
# nobody has to rediscover a gap from a row count.
.warn_seedless_trade_groups <- function(mass, all_units) {
  if (nrow(all_units) == 0L) {
    return(mass)
  }
  ay <- all_units$year
  ai <- all_units$item_cbs_code
  u_y <- unique(ay)
  u_i <- unique(ai)
  ny <- as.numeric(length(u_y))
  ni <- as.numeric(length(u_i))
  if (ny * ni < 2147483647) {
    ny_i <- length(u_y)
    ni_i <- length(u_i)
    ka <- (match(ay, u_y) - 1L) + ny_i * (match(ai, u_i) - 1L)
    u_ka <- unique(ka)
    km <- if (nrow(mass) > 0L) {
      (match(mass$year, u_y) - 1L) +
        ny_i * (match(mass$item_cbs_code, u_i) - 1L)
    } else {
      integer(0)
    }
    miss <- if (ny_i * ni_i <= 1000000L) {
      present <- logical(ny_i * ni_i)
      ok_km <- km[!is.na(km)]
      if (length(ok_km) > 0L) {
        present[ok_km + 1L] <- TRUE
      }
      !present[u_ka + 1L]
    } else {
      is.na(match(u_ka, unique(km)))
    }
    if (any(miss)) {
      pos <- match(u_ka[miss], ka)
      lost_y <- ay[pos]
      lost_i <- ai[pos]
      items <- sort(unique(lost_i))
      years <- range(lost_y)
      cli::cli_warn(c(
        "{length(lost_i)} year-item trade matri{?x/ces} lost every seed cell \\
         to the seed-unit filter and {?is/are} absent from the result.",
        "i" = "{length(items)} CBS item{?s}: {.val {items}}, \\
               {years[[1]]}-{years[[2]]}.",
        "i" = "No reported flow is in the unit this seed keeps, so their \\
               observed partner structure is lost with them. \\
               {.arg method_seed_unit} = {.val target} seeds a \\
               head-count matrix from its head rows (whep#1031)."
      ))
    }
    return(mass)
  }
  u_all <- unique(data.table::setDT(list(year = ay, item_cbs_code = ai)))
  u_mass <- unique(data.table::setDT(list(
    year = mass$year,
    item_cbs_code = mass$item_cbs_code
  )))
  miss <- is.na(.match_year_item(
    u_all$year,
    u_all$item_cbs_code,
    u_mass$year,
    u_mass$item_cbs_code
  ))
  if (any(miss)) {
    lost_y <- u_all$year[miss]
    lost_i <- u_all$item_cbs_code[miss]
    items <- sort(unique(lost_i))
    years <- range(lost_y)
    cli::cli_warn(c(
      "{length(lost_i)} year-item trade matri{?x/ces} lost every seed cell to \\
       the seed-unit filter and {?is/are} absent from the result.",
      "i" = "{length(items)} CBS item{?s}: {.val {items}}, \\
             {years[[1]]}-{years[[2]]}.",
      "i" = "No reported flow is in the unit this seed keeps, so their \\
             observed partner structure is lost with them. \\
             {.arg method_seed_unit} = {.val target} seeds a \\
             head-count matrix from its head rows (whep#1031)."
    ))
  }

  mass
}

.get_nested_cbs <- function(cbs, codes) {
  if (nrow(cbs) == 0L) {
    return(.fast_tbl(
      list(
        year = cbs$year[0L],
        item_cbs_code = cbs$item_cbs_code[0L],
        total_trade = list()
      ),
      0L
    ))
  }
  .check_btd_finite(cbs$export, "CBS export margin")
  .check_btd_finite(cbs$import, "CBS import margin")
  n <- length(codes)
  code_vals <- levels(codes)
  pol_v <- cbs$polity_code
  pol_idx <- if (is.factor(pol_v) && identical(levels(pol_v), code_vals)) {
    as.integer(pol_v)
  } else {
    data.table::chmatch(as.character(pol_v), code_vals)
  }
  exp_all <- as.numeric(cbs$export)
  imp_all <- as.numeric(cbs$import)
  exp_all[is.na(exp_all)] <- 0
  imp_all[is.na(imp_all)] <- 0

  g <- .group_year_item_rows(cbs$year, cbs$item_cbs_code)
  tt_list <- lapply(g$rows, function(idx) {
    pos <- pol_idx[idx]
    ok <- !is.na(pos)
    exp_v <- numeric(n)
    imp_v <- numeric(n)
    if (all(ok) && !anyDuplicated(pos)) {
      exp_v[pos] <- exp_all[idx]
      imp_v[pos] <- imp_all[idx]
    } else if (any(ok)) {
      pos_ok <- pos[ok]
      idx_ok <- idx[ok]
      agg_e <- rowsum(exp_all[idx_ok], pos_ok, reorder = FALSE)
      agg_i <- rowsum(imp_all[idx_ok], pos_ok, reorder = FALSE)
      exp_v[as.integer(rownames(agg_e))] <- agg_e[, 1L]
      imp_v[as.integer(rownames(agg_i))] <- agg_i[, 1L]
    }
    tot_e <- sum(exp_v)
    tot_i <- sum(imp_v)
    b_exp <- if (tot_e > tot_i) tot_i * exp_v / tot_e else exp_v
    b_imp <- if (tot_i > tot_e) tot_e * imp_v / tot_i else imp_v
    .fast_tbl(
      list(
        polity_code = codes,
        export = exp_v,
        import = imp_v,
        balanced_export = b_exp,
        balanced_import = b_imp
      ),
      n
    )
  })
  .fast_tbl(
    list(
      year = g$year,
      item_cbs_code = g$item_cbs_code,
      total_trade = tt_list
    ),
    length(g$year)
  )
}

.complete_total_trade <- function(total_trade, codes) {
  df_codes <- tibble::tibble(polity_code = codes)
  combs <- total_trade |>
    dplyr::distinct(.data$year, .data$item_cbs_code) |>
    dplyr::cross_join(df_codes)

  total_trade |>
    dplyr::right_join(combs, by = c("year", "item_cbs_code", "polity_code")) |>
    tidyr::replace_na(list(export = 0, import = 0))
}

.filter_only_items_in_cbs <- function(btd, cbs, method = "drop") {
  btd_items <- btd |>
    dplyr::pull(item_cbs_code) |>
    unique() |>
    sort()

  cbs_items <- cbs |>
    dplyr::pull(item_cbs_code) |>
    unique() |>
    sort()

  items_not_in_cbs <- btd_items[!btd_items %in% cbs_items]

  # Refuse on what survives this step, not on what has no CBS row. Those two
  # sets coincide on today's data and that coincidence is the whole defect:
  # see the comment on `.refuse_unbacked_mass_items()`.
  kept_items <- if (method == "keep") btd_items else cbs_items
  .refuse_unbacked_mass_items(btd, intersect(btd_items, kept_items))

  if (length(items_not_in_cbs) == 0) {
    return(btd)
  }

  .report_items_not_in_cbs(btd, items_not_in_cbs, method)

  if (method == "keep") {
    return(btd)
  }

  .slice_btd_rows(btd, !(btd$item_cbs_code %in% items_not_in_cbs))
}

# Refuse to build a matrix for an item whose `tonnes` are not masses. For the
# items `.unbacked_mass_cbs_items()` names they are not: FAOSTAT publishes no
# country-level mass for the trade items feeding them, and the matrix figures
# reach 2.58 Gt in one cell at USD 0.227/tonne (whep#1023). No conversion is
# derivable, so refusing is the only honest option left here; the fix itself
# belongs in the producer, `build_detailed_trade()`.
#
# `kept_items` is what survives `.filter_only_items_in_cbs()`, which is not
# the same question as which items have no CBS row. It used to be called with
# `items_not_in_cbs` on the `"keep"` branch alone, so the only thing keeping
# the live pin's 12.40 Gt of item 5001 out of a published number was that
# 5001 happens to have no CBS row and so was dropped by the default -- "luck,
# not design", as whep#1023 puts it. Give the item a CBS row and the old call
# site balanced it against CBS margins and pushed it through IPF in silence.
# Today no CBS carries 5001, so this changes nothing; it is the guard that
# makes the current safety a property of the code rather than of the data.
.refuse_unbacked_mass_items <- function(btd, kept_items) {
  unbacked <- intersect(kept_items, .unbacked_mass_cbs_items())
  if (length(unbacked) == 0) {
    return(invisible(btd))
  }

  # Scope to mass rows: this runs before `.mass_only_bilateral_trade()`, so
  # summing alongside `heads` would report head counts as tonnage.
  affected <- btd |>
    dplyr::filter(item_cbs_code %in% unbacked)
  if (rlang::has_name(affected, "unit")) {
    affected <- dplyr::filter(affected, unit == "tonnes")
  }
  tonnage <- sum(affected$value, na.rm = TRUE)

  cli::cli_abort(
    c(
      "Refusing to balance {nrow(affected)} kept row{?s} whose \\
       {.field tonnes} are not masses.",
      "i" = "CBS item {cli::qty(length(unbacked))}code{?s}: \\
             {.val {unbacked}}, {signif(tonnage, 4)} reported tonnes.",
      "i" = "FAOSTAT publishes no country-level mass for the trade \\
             item{?s} feeding {cli::qty(length(unbacked))}{?it/them}, and \\
             the true unit is unverified, so the values can be dropped but \\
             not corrected (whep#1023).",
      "i" = "Screen the rows at the producer with \\
             {.fun build_detailed_trade}, whose \\
             {.arg method_unbacked_quantity} {.val drop} removes them, and \\
             regenerate the {.val bilateral_trade} pin (whep#1122)."
    ),
    class = "whep_unbacked_mass_trade"
  )
}

# Say out loud how much trade has no CBS row to be balanced against. This used
# to be a bare TODO comment and no message at all, which hid a quarter of the
# pin's traded tonnage (whep#943): 12.51 Gt of 47.48 Gt over 1986-2021, 99.1%
# of it the FABIO-style aggregate placeholder "Other" (item_cbs_code 5001).
# The "abort" method turns the same finding into a hard failure, for a caller
# that would rather not build a matrix set at all than build one missing an
# item. See the "Items with no CBS row" section of get_bilateral_trade().
.report_items_not_in_cbs <- function(btd, items_not_in_cbs, method) {
  # Scope the tonnage to mass rows. This runs BEFORE
  # `.mass_only_bilateral_trade()` (see `.nest_by_year_item_code()`), so the
  # frame still carries `heads` rows, and summing them alongside `tonnes`
  # would report head counts as tonnage -- the same collapse whep#865 and
  # whep#962 fixed elsewhere. `unit` is absent when a caller has already
  # reduced to mass, in which case every row is mass.
  val <- btd$value
  ic <- btd$item_cbs_code
  if (rlang::has_name(btd, "unit")) {
    u <- btd$unit
    is_mass <- !is.na(u) & u == "tonnes"
    total <- sum(val[is_mass], na.rm = TRUE)
    is_aff <- is_mass & !is.na(ic) & (ic %in% items_not_in_cbs)
  } else {
    total <- sum(val, na.rm = TRUE)
    is_aff <- !is.na(ic) & (ic %in% items_not_in_cbs)
  }
  n_aff <- sum(is_aff)
  dropped <- sum(val[is_aff], na.rm = TRUE)
  share <- if (total > 0) 100 * dropped / total else 0
  n_items <- length(items_not_in_cbs)

  report <- c(
    "{n_items} bilateral trade item{?s} ha{?s/ve} no commodity balance \\
     sheet row to balance against.",
    "i" = "Item {cli::qty(n_items)}code{?s}: {.val {items_not_in_cbs}}.",
    "i" = "{n_aff} row{?s}, {signif(dropped, 4)} of \\
           {signif(total, 4)} tonnes, {round(share, 1)} percent of the \\
           traded tonnage reaching this step.",
    "i" = "{.arg method_items_not_in_cbs} is {.val {method}}."
  )

  if (method == "abort") {
    cli::cli_abort(report)
  }
  cli::cli_warn(report)
}

.get_all_country_codes <- function(btd, cbs) {
  c(
    unique(btd$from_code),
    unique(btd$to_code),
    unique(cbs$polity_code)
  ) |>
    unique() |>
    sort() |>
    as.factor()
}

.build_trade_matrix <- function(btd, n, code_vals) {
  code_levels <- as.character(code_vals)
  m <- matrix(
    NA_real_,
    nrow = n,
    ncol = n,
    dimnames = list(code_levels, code_levels)
  )
  btd <- btd |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("from_code", "to_code")
    )
  rows <- match(as.character(btd$from_code), code_levels)
  cols <- match(as.character(btd$to_code), code_levels)
  m[cbind(rows, cols)] <- btd$value
  m
}

.estimate_bilateral_trade <- function(exports, imports) {
  sum_exp <- sum(exports)
  sum_imp <- sum(imports)
  if (sum_exp == 0 || sum_imp == 0) {
    return(matrix(0, nrow = length(exports), ncol = length(imports)))
  }
  scale <- (1 / sum_imp + 1 / sum_exp) / 2
  tcrossprod(exports, imports * scale)
}

# Iterative proportional fitting of the bilateral trade matrix. Uses dense
# base-R primitives (`.rowSums()`, `.colSums()`, pre-allocated `rep.int()`)
# and restricts iterations 2..max_iter to the positive-margin subblock, which
# is bit-for-bit identical to `.ras_iterate()` on dense matrices while
# avoiding per-iteration S4 dispatch and zero-row/column work.
.ipf_2d <- function(
  seed,
  target_rows,
  target_cols,
  max_iter = 1000L,
  tol = 0.1
) {
  nr <- nrow(seed)
  nc <- ncol(seed)
  if (nr == 0L || nc == 0L || max_iter < 1L) {
    return(seed)
  }
  core <- .ipf_2d_core(seed, target_rows, target_cols, max_iter, tol)
  if (
    length(core$exp_pos) == nr &&
      length(core$imp_pos) == nc
  ) {
    dimnames(core$sub) <- dimnames(seed)
    return(core$sub)
  }
  out <- matrix(0, nrow = nr, ncol = nc, dimnames = dimnames(seed))
  if (length(core$exp_pos) > 0L && length(core$imp_pos) > 0L) {
    out[core$exp_pos, core$imp_pos] <- core$sub
  }
  out
}

.ipf_2d_core <- function(
  m,
  target_rows,
  target_cols,
  max_iter = 1000L,
  tol = 0.1
) {
  .check_btd_finite(m, "IPF seed matrix", allow_na = FALSE)
  .check_btd_finite(target_rows, "IPF target_rows", allow_na = FALSE)
  .check_btd_finite(target_cols, "IPF target_cols", allow_na = FALSE)
  nr <- nrow(m)
  nc <- ncol(m)
  rs <- .rowSums(m, nr, nc)
  r <- target_rows / rs
  r[rs == 0] <- 1
  m <- m * r
  cs <- .colSums(m, nr, nc)
  s <- target_cols / cs
  s[cs == 0] <- 1
  m <- m * rep.int(s, rep.int(nr, nc))

  exp_pos <- which(target_rows > 0)
  imp_pos <- which(target_cols > 0)
  if (length(exp_pos) == 0L || length(imp_pos) == 0L) {
    return(list(exp_pos = integer(0), imp_pos = integer(0), sub = NULL))
  }

  sub <- if (length(exp_pos) < nr || length(imp_pos) < nc) {
    m[exp_pos, imp_pos, drop = FALSE]
  } else {
    m
  }
  if (max_iter == 1L) {
    return(list(exp_pos = exp_pos, imp_pos = imp_pos, sub = sub))
  }

  tr <- target_rows[exp_pos]
  tc <- target_cols[imp_pos]
  sr <- length(exp_pos)
  sc <- length(imp_pos)
  each_sr <- rep.int(sr, sc)
  u <- rep.int(1, sr)
  v <- rep.int(1, sc)
  rs <- .rowSums(sub, sr, sc)

  for (i in 2L:max_iter) {
    r <- tr / rs
    r[rs == 0] <- 1
    u <- u * r
    cs_raw <- c(crossprod(sub, u))
    cs <- v * cs_raw
    s <- tc / cs
    s[cs == 0] <- 1
    v <- v * s
    rs <- u * c(sub %*% v)
    if (i %% 5L == 0L || i == max_iter) {
      if (
        isTRUE(
          max(abs(rs - tr)) < tol &&
            max(abs(v * cs_raw - tc)) < tol
        )
      ) {
        break
      }
      if (
        i < max_iter &&
          isTRUE(
            max(u) > 1e50 ||
              min(u) < 1e-50 ||
              max(v) > 1e50 ||
              min(v) < 1e-50
          )
      ) {
        sub <- (sub * u) * rep.int(v, each_sr)
        u <- rep.int(1, sr)
        v <- rep.int(1, sc)
        rs <- .rowSums(sub, sr, sc)
      }
    }
  }
  sub <- (sub * u) * rep.int(v, each_sr)
  list(exp_pos = exp_pos, imp_pos = imp_pos, sub = sub)
}
