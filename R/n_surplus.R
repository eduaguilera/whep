# Gridded soil-surface nitrogen surplus (SJOS-N Module 2, Task 2.1). The
# "safe"-side state variable the critical-nitrogen boundary is compared
# against: net nitrogen inputs minus the nitrogen exported off the field in
# harvest (crop product, used or exported residue, grazed forage). This is the
# standard OECD / IMAGE-GNM soil-surface nitrogen balance and the basis of the
# Schulte-Uebbing et al. (2022) critical surplus (locked plan decision 4).
#
# The default "harvest_removal" surplus deliberately does NOT subtract
# burnt-residue nitrogen (field-burnt residue volatilises in place, so it is a
# loss pathway inside the surplus, like ammonia, not an export) and does not
# subtract recycled residue (returned to the same field, internal). The
# alternative "full_balance" method returns build_nitrogen_balance()'s
# post-loss n_balance_t and is a sensitivity only. Per-crop item_cbs_code and
# the full grid key are preserved so the downstream per-crop boundary
# exceedance (Task 2.2) and footprint (Module 4) can trace each crop.

#' Calculate the gridded soil-surface nitrogen surplus.
#'
#' @description
#' Derives the nitrogen surplus from a [build_nitrogen_balance()] output. The
#' default `"harvest_removal"` method is the standard soil-surface nitrogen
#' balance: net inputs (`n_input_std_t`) minus the nitrogen exported in harvest
#' (crop product, used or exported residue and grazed forage), matching the
#' basis of the Schulte-Uebbing et al. (2022) critical nitrogen surplus.
#' Field-burnt residue nitrogen is not subtracted (it volatilises in place, a
#' loss inside the surplus, not an export), nor is recycled residue (returned
#' to the field, internal). The `"full_balance"` method instead returns the
#' balance's post-loss `n_balance_t`, a sensitivity alternative. The surplus
#' may be negative (a nitrogen deficit) and is not clamped here, as clamping is
#' a boundary or leaching concern. The full grid key (`lon`, `lat`,
#' `area_code`, `item_cbs_code`, `year`) and every balance column are
#' preserved.
#'
#' @param balance A [build_nitrogen_balance()] output tibble. For
#'   `"harvest_removal"` it must carry `n_input_std_t`, `prod_n_t`,
#'   `used_residue_n_t` and `grazed_weeds_n_t`; for `"full_balance"` it must
#'   carry `n_balance_t`. When an `area_ha` column (each crop's harvested
#'   hectares in the cell) is present, the per-hectare surplus `surplus_kgn_ha`
#'   is also emitted.
#' @param method Surplus definition: `"harvest_removal"` (default,
#'   `n_input_std_t - (prod_n_t + used_residue_n_t + grazed_weeds_n_t)`) or
#'   `"full_balance"` (the balance's `n_balance_t`, a sensitivity).
#' @param example If `TRUE`, return a small fixture instead of computing from
#'   `balance`. Defaults to `FALSE`.
#' @return The `balance` tibble with `surplus_n_t` (tonnes N, may be negative),
#'   `method_surplus` and, when `area_ha` is present, `surplus_kgn_ha`
#'   (kg N per hectare). An area-keyed `balance` also gains the polity columns
#'   below; one without an `area_code` is returned without them.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' calculate_n_surplus(example = TRUE)
calculate_n_surplus <- function(
  balance,
  method = c("harvest_removal", "full_balance"),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_n_surplus())
  }
  method <- rlang::arg_match(method)
  .check_columns(balance, .n_surplus_required(method), "balance")
  out <- .nbsp_surplus_columns(balance, method)
  .add_polity_columns_if_keyed(out)
}

# ---- Private helpers -------------------------------------------------------

# Columns each method needs on the balance input.
.n_surplus_required <- function(method) {
  if (method == "full_balance") {
    return("n_balance_t")
  }
  c("n_input_std_t", "prod_n_t", "used_residue_n_t", "grazed_weeds_n_t")
}

# Compute surplus_n_t, method_surplus, production_n_t, and (when area_ha is
# present) surplus_kgn_ha in a single vectorised pass without rebuilding the
# tibble across sequential mutate calls.
.nbsp_surplus_columns <- function(balance, method) {
  n_rows <- nrow(balance)
  out <- tibble::as_tibble(balance)
  terms <- c("prod_n_t", "used_residue_n_t", "grazed_weeds_n_t")
  has_prod <- all(rlang::has_name(out, terms))
  prod_n <- if (has_prod) {
    out$prod_n_t + out$used_residue_n_t + out$grazed_weeds_n_t
  } else {
    rep(NA_real_, n_rows)
  }
  surplus_n <- if (method == "full_balance") {
    out$n_balance_t
  } else {
    out$n_input_std_t - prod_n
  }
  out$surplus_n_t <- surplus_n
  out$method_surplus <- rep(method, n_rows)
  out$production_n_t <- prod_n
  if (rlang::has_name(out, "area_ha")) {
    area <- out$area_ha
    out$surplus_kgn_ha <- data.table::fifelse(
      !is.na(area) & area > 0,
      as.numeric(surplus_n) * .kg_per_tonne() / area,
      NA_real_
    )
  }
  out
}
