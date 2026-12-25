#' Compute land footprints by physical trade balance.
#'
#' @description
#' Estimate consumption-based land footprints by propagating direct
#' land use through the bilateral physical trade network, an
#' approach independent of the Leontief inverse used by
#' [compute_footprint()]. Each country's supply pool (production
#' plus imports) carries an embodied-land intensity `s`; solving
#' the balance \eqn{(D - M) s = L} per item gives `s`, where `D` is
#' diagonal supply throughput, `M` routes import intensities, and
#' `L` is direct land. The footprint of consumption (supply minus
#' exports) is then `consumption * s`.
#'
#' Unlike the multi-regional input-output method, this tracer
#' handles only the trade dimension, not inter-product processing
#' transformations. Comparing the two with
#' [compare_footprint_methods()] isolates the effect of that
#' assumption -- an apples-to-apples stress test on shared FAOSTAT
#' data.
#'
#' @param production Tibble with `polity_code`, `item_cbs_code` and
#'   `value` (quantity produced).
#' @param trade Tibble with `polity_code`, `partner_polity_code` (or
#'   `from_polity_code`, `to_polity_code`), `item_cbs_code` and `value`
#'   (quantity exported from `polity_code` to `partner_polity_code`).
#' @param extension Tibble with `polity_code`, `item_cbs_code` and
#'   `value` (direct land use of domestic production).
#'
#' @return A tibble with `polity_code` (consuming polity),
#'   `item_cbs_code`, `value` (embodied land in consumption) and
#'   `method` (`"land_balance"`).
#'
#' @export
#'
#' @examples
#' production <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
#'   item_cbs_code = c(10L, 10L),
#'   value = c(100, 0)
#' )
#' trade <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   partner_polity_code = "FRA-1919-2025",
#'   item_cbs_code = 10L,
#'   value = 40
#' )
#' extension <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
#'   item_cbs_code = c(10L, 10L),
#'   value = c(50, 0)
#' )
#' compute_footprint_balance(production, trade, extension)
compute_footprint_balance <- function(production, trade, extension) {
  norm <- .balance_normalize_inputs(production, trade, extension)
  .require_finite_value(norm$production, "production")
  .require_finite_value(norm$trade, "trade")
  .require_finite_value(norm$extension, "extension")
  .warn_orphan_land(norm$production, norm$trade, norm$extension)

  prod_it <- .subset2(norm$production, "item_cbs_code")
  tr_it <- .subset2(norm$trade, "item_cbs_code")
  ext_it <- .subset2(norm$extension, "item_cbs_code")
  items <- sort(unique(c(prod_it, tr_it, ext_it)))
  if (length(items) == 0L) {
    return(whep_carry_access(.empty_balance(), production, trade, extension))
  }

  prod_pol <- as.character(.subset2(norm$production, "polity_code"))
  prod_val <- as.numeric(.subset2(norm$production, "value"))
  tr_from <- as.character(.subset2(norm$trade, "polity_code"))
  tr_to <- as.character(.subset2(norm$trade, "partner_polity_code"))
  tr_val <- as.numeric(.subset2(norm$trade, "value"))
  ext_pol <- as.character(.subset2(norm$extension, "polity_code"))
  ext_val <- as.numeric(.subset2(norm$extension, "value"))

  all_pols <- sort(unique(c(prod_pol, tr_from, tr_to, ext_pol)))
  n_all_pol <- length(all_pols)
  if (n_all_pol == 0L) {
    return(whep_carry_access(.empty_balance(), production, trade, extension))
  }

  prod_pid <- data.table::chmatch(prod_pol, all_pols)
  tr_fid <- data.table::chmatch(tr_from, all_pols)
  tr_tid <- data.table::chmatch(tr_to, all_pols)
  ext_pid <- data.table::chmatch(ext_pol, all_pols)

  p_idx <- .split_by_item(prod_it, items)
  t_idx <- .split_by_item(tr_it, items)
  e_idx <- .split_by_item(ext_it, items)

  n_it <- length(items)
  pol_out <- vector("list", n_it)
  val_out <- vector("list", n_it)
  n_out <- integer(n_it)

  for (k in seq_len(n_it)) {
    pi <- p_idx[[k]]
    ti <- t_idx[[k]]
    ei <- e_idx[[k]]
    res_k <- .balance_one_item_id(
      prod_pid[pi],
      prod_val[pi],
      tr_fid[ti],
      tr_tid[ti],
      tr_val[ti],
      ext_pid[ei],
      ext_val[ei],
      n_all_pol
    )
    if (!is.null(res_k)) {
      pol_out[[k]] <- all_pols[res_k$pol_id]
      val_out[[k]] <- res_k$value
      n_out[[k]] <- length(res_k$value)
    }
  }

  total_n <- sum(n_out)
  if (total_n == 0L) {
    return(whep_carry_access(.empty_balance(), production, trade, extension))
  }

  out <- tibble::new_tibble(
    list(
      polity_code = unlist(pol_out, use.names = FALSE),
      item_cbs_code = rep.int(as.integer(items), n_out),
      value = unlist(val_out, use.names = FALSE),
      method = rep.int("land_balance", total_n)
    ),
    nrow = total_n
  )
  whep_carry_access(out, production, trade, extension)
}

.balance_normalize_inputs <- function(production, trade, extension) {
  list(
    production = .balance_norm_table(production, "production"),
    trade = .balance_norm_trade(trade),
    extension = .balance_norm_table(extension, "extension")
  )
}

.balance_norm_table <- function(df, name) {
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg {name}} must be a data frame.")
  }
  .require_cols(df, c("polity_code", "item_cbs_code", "value"), name)
  .ensure_polity_key(df)
}

.balance_norm_trade <- function(trade) {
  if (!is.data.frame(trade)) {
    cli::cli_abort("{.arg trade} must be a data frame.")
  }
  if (
    rlang::has_name(trade, "from_polity_code") &&
      rlang::has_name(trade, "to_polity_code") &&
      !rlang::has_name(trade, "polity_code")
  ) {
    .require_cols(
      trade,
      c("from_polity_code", "to_polity_code", "item_cbs_code", "value"),
      "trade"
    )
    return(
      tibble::as_tibble(trade) |>
        dplyr::rename(
          polity_code = "from_polity_code",
          partner_polity_code = "to_polity_code"
        )
    )
  }
  .require_cols(
    trade,
    c("polity_code", "partner_polity_code", "item_cbs_code", "value"),
    "trade"
  )
  tibble::as_tibble(trade)
}

#' Compare two footprint estimates.
#'
#' @description
#' Align two consumption-based footprint estimates (for example the
#' Leontief and land-balance methods) by consuming polity and item
#' and report their difference. Disagreement is diagnostic: it
#' localises where a method's assumptions matter most.
#'
#' @param method_a,method_b Tibbles with `polity_code`,
#'   `item_cbs_code` and `value` (consumption footprint).
#'
#' @return A tibble with `polity_code`, `item_cbs_code`, `value_a`,
#'   `value_b`, `abs_diff` and `rel_diff` (relative to the larger
#'   of the two), ordered by descending `abs_diff`. A cell missing
#'   from one method counts as zero there; a cell present with an
#'   `NA` value stays `NA`, so its differences are `NA` too.
#'
#' @export
#'
#' @examples
#' a <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   item_cbs_code = 10L,
#'   value = 30
#' )
#' b <- tibble::tibble(
#'   polity_code = "ESP-1800-2025",
#'   item_cbs_code = 10L,
#'   value = 25
#' )
#' compare_footprint_methods(a, b)
compare_footprint_methods <- function(method_a, method_b) {
  a <- .balance_norm_table(method_a, "method_a")
  b <- .balance_norm_table(method_b, "method_b")

  if (nrow(a) == 0L && nrow(b) == 0L) {
    out <- tibble::new_tibble(
      list(
        polity_code = character(0L),
        item_cbs_code = integer(0L),
        value_a = numeric(0L),
        value_b = numeric(0L),
        abs_diff = numeric(0L),
        rel_diff = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, method_a, method_b))
  }

  pol_a <- as.character(.subset2(a, "polity_code"))
  it_a <- as.integer(.subset2(a, "item_cbs_code"))
  raw_va <- as.numeric(.subset2(a, "value"))
  pol_b <- as.character(.subset2(b, "polity_code"))
  it_b <- as.integer(.subset2(b, "item_cbs_code"))
  raw_vb <- as.numeric(.subset2(b, "value"))

  u_pol <- unique(c(pol_a, pol_b))
  u_it <- unique(c(it_a, it_b))
  pid_a <- data.table::chmatch(pol_a, u_pol)
  iid_a <- match(it_a, u_it)
  pid_b <- data.table::chmatch(pol_b, u_pol)
  iid_b <- match(it_b, u_it)

  agg_a <- .agg_int_pair(pid_a, iid_a, raw_va, "value_a", "in_a")
  agg_b <- .agg_int_pair(pid_b, iid_b, raw_vb, "value_b", "in_b")

  merged <- merge(agg_a, agg_b, by = c("pid", "iid"), all = TRUE, sort = FALSE)

  val_a <- merged[["value_a"]]
  val_b <- merged[["value_b"]]
  val_a[is.na(merged[["in_a"]])] <- 0
  val_b[is.na(merged[["in_b"]])] <- 0
  abs_d <- abs(val_a - val_b)
  rel_d <- .safe_rel(abs_d, pmax(val_a, val_b))

  ord <- order(abs_d, decreasing = TRUE, na.last = TRUE)
  out <- tibble::new_tibble(
    list(
      polity_code = u_pol[merged[["pid"]][ord]],
      item_cbs_code = u_it[merged[["iid"]][ord]],
      value_a = as.numeric(val_a[ord]),
      value_b = as.numeric(val_b[ord]),
      abs_diff = as.numeric(abs_d[ord]),
      rel_diff = as.numeric(rel_d[ord])
    ),
    nrow = length(ord)
  )
  whep_carry_access(out, method_a, method_b)
}

.agg_int_pair <- function(pid, iid, vals, val_name, flag_name) {
  if (length(pid) == 0L) {
    cols <- list(integer(0L), integer(0L), numeric(0L), logical(0L))
    names(cols) <- c("pid", "iid", val_name, flag_name)
    return(data.table::setDT(cols))
  }
  cols <- list(pid, iid, vals)
  names(cols) <- c("pid", "iid", val_name)
  dt <- data.table::setDT(cols)
  agg <- dt[,
    lapply(.SD, sum),
    by = c("pid", "iid"),
    .SDcols = val_name
  ]
  data.table::set(agg, j = flag_name, value = rep(TRUE, nrow(agg)))
  agg
}

#' Melt a bilateral trade matrix to long format.
#'
#' @description
#' Convert the `bilateral_trade` list-column of [get_bilateral_trade()]
#' (one square origin-by-destination matrix per year and item) into
#' the tidy `polity_code`/`partner_polity_code` long form consumed by
#' [compute_footprint_balance()]. Self-trade (diagonal) entries are
#' dropped.
#'
#' @param bilateral_trade Tibble from [get_bilateral_trade()], with
#'   `year`, `item_cbs_code` and a `bilateral_trade` matrix
#'   list-column.
#'
#' @return A tibble with `year`, `polity_code`, `partner_polity_code`,
#'   `item_cbs_code` and `value`.
#'
#' @export
#'
#' @examples
#' m <- matrix(
#'   c(0, 40, 0, 0),
#'   nrow = 2,
#'   dimnames = list(
#'     c("ESP-1800-2025", "FRA-1919-2025"),
#'     c("ESP-1800-2025", "FRA-1919-2025")
#'   )
#' )
#' bt <- tibble::tibble(
#'   year = 2010L, item_cbs_code = 10L, bilateral_trade = list(m)
#' )
#' melt_bilateral_trade(bt)
melt_bilateral_trade <- function(bilateral_trade) {
  .require_cols(
    bilateral_trade,
    c("year", "item_cbs_code", "bilateral_trade"),
    "bilateral_trade"
  )
  n_rows <- nrow(bilateral_trade)
  if (n_rows == 0L) {
    return(whep_carry_access(.empty_melted_trade(), bilateral_trade))
  }

  years <- as.integer(.subset2(bilateral_trade, "year"))
  items <- as.integer(.subset2(bilateral_trade, "item_cbs_code"))
  mats <- .subset2(bilateral_trade, "bilateral_trade")

  pol_list <- vector("list", n_rows)
  part_list <- vector("list", n_rows)
  val_list <- vector("list", n_rows)
  n_out <- integer(n_rows)

  for (k in seq_len(n_rows)) {
    m <- mats[[k]]
    if (!is.matrix(m)) {
      m <- as.matrix(m)
    }
    nz <- which(m != 0 & !is.na(m))
    if (length(nz) == 0L) {
      next
    }
    nr <- nrow(m)
    zm <- nz - 1L
    ri <- (zm %% nr) + 1L
    ci <- (zm %/% nr) + 1L
    off <- ri != ci
    if (!any(off)) {
      next
    }
    if (!all(off)) {
      ri <- ri[off]
      ci <- ci[off]
      nz <- nz[off]
    }
    pol_list[[k]] <- as.character(rownames(m))[ri]
    part_list[[k]] <- as.character(colnames(m))[ci]
    val_list[[k]] <- m[nz]
    n_out[[k]] <- length(nz)
  }

  total_n <- sum(n_out)
  if (total_n == 0L) {
    return(whep_carry_access(.empty_melted_trade(), bilateral_trade))
  }

  out <- tibble::new_tibble(
    list(
      year = rep.int(years, n_out),
      polity_code = unlist(pol_list, use.names = FALSE),
      partner_polity_code = unlist(part_list, use.names = FALSE),
      item_cbs_code = rep.int(items, n_out),
      value = unlist(val_list, use.names = FALSE)
    ),
    nrow = total_n
  )
  whep_carry_access(out, bilateral_trade)
}

.empty_melted_trade <- function() {
  tibble::new_tibble(
    list(
      year = integer(0L),
      polity_code = character(0L),
      partner_polity_code = character(0L),
      item_cbs_code = integer(0L),
      value = numeric(0L)
    ),
    nrow = 0L
  )
}

#' Build a consumption land footprint by physical trade balance.
#'
#' @description
#' End-to-end land-balance footprint for one year on real WHEP data:
#' assemble production (primary crop production plus grass dry-matter
#' derived from grassland area times yield), the bilateral trade
#' network, and the crop-plus-grassland direct-land extension, then
#' trace land to consumers with [compute_footprint_balance()]. This
#' is the independent, non-Leontief estimator for stress-testing the
#' multi-regional input-output footprint via
#' [compare_footprint_methods()].
#'
#' The crop side is [build_fao_arable_fallow_extension()] with
#' `unsupported_target = "unallocated"`, pinned explicitly: FAO land that no
#' crop can be named for arrives on an `item_cbs_code` of `NA`, which the
#' balance cannot route, so it is reported by the orphan-land warning rather
#' than folded into a crop (whep#1026).
#'
#' Its temporary-grassland netting basis is pinned explicitly too, to
#' `temp_grassland_basis = "modelled"`: modelled CBS 3002 covers 26 EU polities
#' over 2001-2019 only, so for any other country, and for every country from
#' 2020, nothing is netted and the arable land keeps FAO's temporary meadows
#' (whep#937). The balance output does not carry that provenance per row; read
#' `temp_grassland_source` in [build_fao_arable_fallow_extension()]'s output,
#' or [check_arable_composition()], to see which country-years were netted.
#'
#' Grass items (`item_cbs_code` 3000 and 3002) are barely traded, so
#' their land stays with the producing country: the balance, unlike
#' the input-output model, does not route grass through the
#' grass-to-livestock chain. Any `production`, `trade` or `extension`
#' supplied explicitly is used as-is instead of being built, which is
#' useful for reusing cached inputs or for testing.
#'
#' @param year Year to build the footprint for.
#' @param production Optional production tibble
#'   (`polity_code`, `item_cbs_code`, `value`); built when `NULL`.
#' @param trade Optional trade tibble (`polity_code`, `partner_polity_code`,
#'   `item_cbs_code`, `value`); built when `NULL`.
#' @param extension Optional direct-land tibble (`polity_code`,
#'   `item_cbs_code`, `value`); built when `NULL`.
#' @param example If `TRUE`, return a small example output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble as returned by [compute_footprint_balance()].
#'
#' @export
#'
#' @examples
#' build_land_balance_footprint(example = TRUE)
build_land_balance_footprint <- function(
  year,
  production = NULL,
  trade = NULL,
  extension = NULL,
  example = FALSE
) {
  if (example) {
    return(.ex_land_balance_footprint())
  }
  .validate_year(year)
  extension <- extension %||% .land_balance_extension(year)
  production <- production %||% .land_balance_production(year, extension)
  trade <- trade %||% .land_balance_trade(year)
  compute_footprint_balance(production, trade, extension)
}

# --- Helpers ---

.split_by_item <- function(item_vec, items) {
  n_it <- length(items)
  if (length(item_vec) == 0L) {
    return(vector("list", n_it))
  }
  grp <- match(item_vec, items)
  ok <- !is.na(grp)
  if (!any(ok)) {
    return(vector("list", n_it))
  }
  split(which(ok), factor(grp[ok], levels = seq_len(n_it)))
}

.balance_one_item_id <- function(
  p_id,
  p_val,
  tf_id,
  tt_id,
  t_val,
  e_id,
  e_val,
  n_all_pol
) {
  p_ok <- !is.na(p_id)
  if (!all(p_ok)) {
    p_id <- p_id[p_ok]
    p_val <- p_val[p_ok]
  }
  t_ok <- !is.na(tf_id) & !is.na(tt_id) & !is.na(t_val)
  if (!all(t_ok)) {
    tf_id <- tf_id[t_ok]
    tt_id <- tt_id[t_ok]
    t_val <- t_val[t_ok]
  }
  e_ok <- !is.na(e_id)
  if (!all(e_ok)) {
    e_id <- e_id[e_ok]
    e_val <- e_val[e_ok]
  }

  present <- logical(n_all_pol)
  if (length(p_id) > 0L) {
    present[p_id] <- TRUE
  }
  if (length(tf_id) > 0L) {
    present[tf_id] <- TRUE
    present[tt_id] <- TRUE
  }
  if (length(e_id) > 0L) {
    present[e_id] <- TRUE
  }
  pol_ids <- which(present)
  n <- length(pol_ids)
  if (n == 0L) {
    return(NULL)
  }

  remap <- integer(n_all_pol)
  remap[pol_ids] <- seq_len(n)

  p <- .sum_by_int_idx(remap[p_id], p_val, n)
  l <- .sum_by_int_idx(remap[e_id], e_val, n)
  tmat <- .trade_matrix_id(remap[tf_id], remap[tt_id], t_val, n)

  exports <- rowSums(tmat)
  imports <- colSums(tmat)
  throughput <- p + imports
  s <- .solve_balance_intensity(throughput, tmat, l)
  value <- pmax(throughput - exports, 0) * s
  pos <- value > 0
  if (!any(pos)) {
    return(NULL)
  }
  list(pol_id = pol_ids[pos], value = value[pos])
}

.sum_by_int_idx <- function(idx, val, n) {
  out <- numeric(n)
  if (length(idx) == 0L) {
    return(out)
  }
  if (!anyDuplicated(idx)) {
    out[idx] <- val
  } else {
    out[unique(idx)] <- rowsum(val, idx, reorder = FALSE)[, 1L]
  }
  if (anyNA(out)) {
    out[is.na(out)] <- 0
  }
  out
}

.trade_matrix_id <- function(ii, jj, t_val, n) {
  tmat <- matrix(0, n, n)
  if (length(ii) == 0L) {
    return(tmat)
  }
  vals <- as.numeric(t_val)
  keep <- !is.na(ii) & !is.na(jj) & !is.na(vals)
  if (!any(keep)) {
    return(tmat)
  }
  if (!all(keep)) {
    ii <- ii[keep]
    jj <- jj[keep]
    vals <- vals[keep]
  }
  lin <- ii + (jj - 1L) * n
  if (!anyDuplicated(lin)) {
    tmat[lin] <- vals
    return(tmat)
  }
  tmat[unique(lin)] <- rowsum(vals, lin, reorder = FALSE)[, 1L]
  tmat
}

.balance_one_item <- function(prod_i, trade_i, ext_i, item) {
  p_pol <- as.character(prod_i$polity_code)
  t_from <- as.character(trade_i$polity_code)
  t_to <- as.character(trade_i$partner_polity_code)
  e_pol <- as.character(ext_i$polity_code)
  pols <- sort(unique(c(p_pol, t_from, t_to, e_pol)))
  if (length(pols) == 0L) {
    return(.empty_balance())
  }
  res <- .balance_one_item_id(
    data.table::chmatch(p_pol, pols),
    as.numeric(prod_i$value),
    data.table::chmatch(t_from, pols),
    data.table::chmatch(t_to, pols),
    as.numeric(trade_i$value),
    data.table::chmatch(e_pol, pols),
    as.numeric(ext_i$value),
    length(pols)
  )
  if (is.null(res)) {
    return(.empty_balance())
  }
  n_r <- length(res$value)
  tibble::new_tibble(
    list(
      polity_code = pols[res$pol_id],
      item_cbs_code = rep.int(as.integer(item), n_r),
      value = res$value,
      method = rep.int("land_balance", n_r)
    ),
    nrow = n_r
  )
}

# Solve (D - M) s = L for the embodied-land intensity s, where
# M[i, j] = tmat[j, i] routes exporter j's intensity into importer
# i. Sectors with no supply throughput carry zero intensity.
.solve_balance_intensity <- function(throughput, tmat, l) {
  s <- numeric(length(throughput))
  active <- throughput > 0
  if (!any(active)) {
    return(s)
  }
  act_idx <- which(active)
  tmat_act <- tmat[act_idx, act_idx, drop = FALSE]
  l_act <- l[act_idx]
  th_act <- throughput[act_idx]
  if (!any(tmat_act != 0)) {
    s[act_idx] <- l_act / th_act
    return(s)
  }
  a_sys <- -t(tmat_act)
  k <- length(act_idx)
  diag_pos <- seq.int(1L, k * k, by = k + 1L)
  a_sys[diag_pos] <- a_sys[diag_pos] + th_act
  s[act_idx] <- tryCatch(
    as.numeric(solve(a_sys, l_act)),
    error = function(e) {
      a_sys[diag_pos] <- a_sys[diag_pos] + 1e-9 * max(a_sys[diag_pos])
      as.numeric(solve(a_sys, l_act))
    }
  )
  s
}

.trade_matrix <- function(trade_i, pols) {
  .trade_matrix_id(
    data.table::chmatch(as.character(trade_i$polity_code), pols),
    data.table::chmatch(as.character(trade_i$partner_polity_code), pols),
    trade_i$value,
    length(pols)
  )
}

.vec_by_area <- function(area, value, areas) {
  if (length(area) == 0L) {
    return(numeric(length(areas)))
  }
  idx <- data.table::chmatch(area, areas)
  ok <- !is.na(idx)
  if (!any(ok)) {
    return(numeric(length(areas)))
  }
  if (!all(ok)) {
    idx <- idx[ok]
    value <- value[ok]
  }
  .sum_by_int_idx(idx, value, length(areas))
}

.empty_balance <- function() {
  tibble::tibble(
    polity_code = character(),
    item_cbs_code = integer(),
    value = numeric(),
    method = character()
  )
}

.melt_one_trade_matrix <- function(year, item, m) {
  m <- as.matrix(m)
  idx <- which(m != 0 & !is.na(m), arr.ind = TRUE)
  idx <- idx[idx[, 1] != idx[, 2], , drop = FALSE]
  if (nrow(idx) == 0) {
    return(NULL)
  }
  tibble::tibble(
    year = as.integer(year),
    polity_code = as.character(rownames(m)[idx[, 1]]),
    partner_polity_code = as.character(colnames(m)[idx[, 2]]),
    item_cbs_code = as.integer(item),
    value = m[idx]
  )
}

.grass_item_codes <- function() {
  c(3000L, 3002L)
}

.land_balance_extension <- function(year) {
  # Build grassland once and pass it in: the FAO-arable crop extension nets the
  # same CBS 3002 out of its arable target as the grass side adds back, so
  # crop + grass occupation reconciles to FAO Arable land (no double-count).
  # The LUH2 source is pinned explicitly here: it is the extension's own
  # default, but that default disagrees with the whole-territory land-use
  # ledger, which anchors grassland on the FAOSTAT pasture statistic
  # instead (whep#759).
  grass_full <- build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation"
  )
  # The unsupported-target treatment is pinned explicitly for the same reason
  # as the grassland source: it is the crop extension's own default, but it
  # decides the fate of FAO land no crop can be named for, so a future default
  # change upstream must not silently move this footprint (whep#1026). The
  # NA-item rows it emits carry that land; the balance cannot route an item it
  # has no production or trade for, so they are dropped with a warning by
  # .warn_orphan_land() rather than folded into a crop.
  # The netting basis is pinned for the same reason: modelled CBS 3002 exists
  # for 26 EU polities over 2001-2019 only, and choosing another basis is an
  # open decision that must not arrive through a default change (whep#937).
  crop <- build_fao_arable_fallow_extension(
    temporary_grassland = grass_full,
    temp_grassland_basis = "modelled",
    unsupported_target = "unallocated"
  ) |>
    dplyr::filter(.data$year == .env$year) |>
    .ensure_polity_key() |>
    dplyr::select("polity_code", "item_cbs_code", value = "impact_u")
  grass <- grass_full |>
    dplyr::filter(.data$year == .env$year) |>
    .ensure_polity_key() |>
    dplyr::select("polity_code", "item_cbs_code", value = "impact_u")
  dplyr::bind_rows(crop, grass)
}

# Grass dry-matter tonnage is derived from grassland area times yield
# so the grass-land intensity is internally consistent; without it the
# balance would have zero grass throughput and silently drop all
# grassland land.
.land_balance_production <- function(year, extension, grass_yield = 2.06) {
  grass_codes <- .grass_item_codes()
  grass_prod <- extension |>
    dplyr::filter(.data$item_cbs_code %in% grass_codes) |>
    dplyr::mutate(value = .data$value * grass_yield)
  crop_prod <- get_primary_production() |>
    dplyr::filter(
      .data$year == .env$year,
      .data$unit == "tonnes",
      !is.na(.data$item_cbs_code),
      !.data$item_cbs_code %in% grass_codes,
      .data$value > 0
    ) |>
    .ensure_polity_key() |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::select("polity_code", "item_cbs_code", "value")
  dplyr::bind_rows(crop_prod, grass_prod)
}

.land_balance_trade <- function(year) {
  get_bilateral_trade() |>
    dplyr::filter(.data$year == .env$year) |>
    melt_bilateral_trade() |>
    dplyr::select(
      "polity_code",
      "partner_polity_code",
      "item_cbs_code",
      "value"
    )
}

.validate_year <- function(year) {
  if (!is.numeric(year) || length(year) != 1 || is.na(year)) {
    cli::cli_abort("{.arg year} must be a single number.")
  }
}

# A non-finite land value silently propagates through solve() and
# wipes the whole item's solution, so reject NA/NaN/Inf loudly.
.require_finite_value <- function(data, name) {
  if (nrow(data) > 0 && any(!is.finite(data$value))) {
    cli::cli_abort(
      "{.arg {name}} column {.field value} must be finite (no NA/NaN/Inf)."
    )
  }
}

# Direct land whose (item_cbs_code, polity_code) has no production and
# no trade cannot carry a balance footprint and would vanish; surface
# it instead of dropping it silently.
.warn_orphan_land <- function(production, trade, extension) {
  ext_val <- .subset2(extension, "value")
  pos_idx <- which(ext_val > 0)
  if (length(pos_idx) == 0L) {
    return(invisible())
  }
  sup_dt <- unique(data.table::rbindlist(list(
    list(
      item_key = as.numeric(.subset2(production, "item_cbs_code")),
      pol_key = as.character(.subset2(production, "polity_code"))
    ),
    list(
      item_key = as.numeric(.subset2(trade, "item_cbs_code")),
      pol_key = as.character(.subset2(trade, "polity_code"))
    ),
    list(
      item_key = as.numeric(.subset2(trade, "item_cbs_code")),
      pol_key = as.character(.subset2(trade, "partner_polity_code"))
    )
  )))
  ext_it <- .subset2(extension, "item_cbs_code")[pos_idx]
  pos_dt <- data.table::setDT(list(
    item_key = as.numeric(ext_it),
    pol_key = as.character(.subset2(extension, "polity_code"))[pos_idx],
    item_raw = ext_it,
    value = ext_val[pos_idx]
  ))
  orphan <- pos_dt[!sup_dt, on = c("item_key", "pol_key")]
  if (nrow(orphan) == 0L) {
    return(invisible())
  }
  # `sort()` would drop an NA item, and NA is exactly the unallocated land
  # build_fao_arable_fallow_extension() carries when no crop can be named for
  # it (whep#1026), so keep it in the list rather than losing it here.
  items <- unique(orphan[["item_raw"]])
  items <- c(sort(items[!is.na(items)]), items[is.na(items)])
  total_units <- round(sum(orphan[["value"]]))
  cli::cli_warn(c(
    "!" = "Dropped {nrow(orphan)} extension land record{?s} \\
           ({total_units} units total) with no production \\
           or trade support from the balance footprint.",
    "i" = "Affected item_cbs_code: {items}."
  ))
}
