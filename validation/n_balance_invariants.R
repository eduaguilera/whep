# Mass-balance invariants for the Spain nitrogen balance pin.
#
# Both checks would have caught the stale `n_balance_ygpit_all_old` Excreta
# graft that inflated manure N by ~46% and zeroed 2022-2023 (see the commit
# that removed it). Run against the live pins:
#
#   Rscript --vanilla validation/n_balance_invariants.R
#
# Exits non-zero if an invariant fails, so it can be wired into CI once the
# Spain pins are reachable from the runner.

if (sys.nframe() == 0L) {
  pkgload::load_all(quiet = TRUE)
}

.nbi_streams <- c(
  "Synthetic",
  "Excreta",
  "Solid",
  "Liquid",
  "Urban",
  "BNF",
  "Deposition"
)

.nbi_report <- function(state, ok, label, detail = "") {
  passed <- isTRUE(ok)
  cli::cli_alert(paste0(if (passed) "PASS  " else "FAIL  ", label))
  if (length(detail) == 1L && !is.na(detail) && nzchar(detail)) {
    cli::cli_alert_info(detail)
  }
  if (!passed) {
    state$failures <- c(state$failures, label)
  }
  invisible(passed)
}

.nbi_check_input_identity <- function(n_balance) {
  missing <- setdiff(c(.nbi_streams, "N_input_std"), names(n_balance))
  if (length(missing) > 0L) {
    return(list(
      ok = FALSE,
      detail = sprintf("missing column(s): %s", paste(missing, collapse = ", "))
    ))
  }
  if (nrow(n_balance) == 0L) {
    return(list(ok = FALSE, detail = "n_balance has 0 rows"))
  }
  recomputed <- n_balance |>
    dplyr::select(dplyr::all_of(.nbi_streams)) |>
    rowSums(na.rm = TRUE)

  rel_gap <- abs(recomputed - n_balance$N_input_std) /
    pmax(abs(n_balance$N_input_std), 1)

  if (any(!is.finite(rel_gap))) {
    return(list(
      ok = FALSE,
      detail = sprintf(
        "%d row(s) have non-finite N_input_std gap",
        sum(!is.finite(rel_gap))
      )
    ))
  }
  max_gap <- max(rel_gap)
  list(
    ok = is.finite(max_gap) && max_gap < 1e-6,
    detail = sprintf("max relative gap %.3g", max_gap)
  )
}

.nbi_check_manure_excretion <- function(n_balance, n_excretion) {
  manure_by_year <- n_balance |>
    dplyr::summarise(
      manure = sum(.data$Excreta, na.rm = TRUE) +
        sum(.data$Solid, na.rm = TRUE) +
        sum(.data$Liquid, na.rm = TRUE),
      .by = "Year"
    )

  excretion_by_year <- n_excretion |>
    dplyr::summarise(
      excretion = sum(.data$N_excr_MgN, na.rm = TRUE),
      .by = "Year"
    )

  ratios <- manure_by_year |>
    dplyr::inner_join(excretion_by_year, by = "Year") |>
    dplyr::mutate(
      ratio = dplyr::if_else(
        .data$excretion > 0,
        .data$manure / .data$excretion,
        dplyr::if_else(.data$manure == 0, 0, Inf)
      )
    )

  if (nrow(ratios) == 0L) {
    return(list(
      ok = FALSE,
      detail = "no overlapping years between n_balance and n_excretion"
    ))
  }

  worst <- ratios |>
    dplyr::slice_max(.data$ratio, n = 1L, with_ties = FALSE)

  list(
    ok = all(is.finite(ratios$ratio) & ratios$ratio <= 1),
    detail = sprintf(
      "worst year %s at ratio %.2f (%d of %d years exceed 1)",
      worst$Year[[1L]],
      worst$ratio[[1L]],
      sum(!is.finite(ratios$ratio) | ratios$ratio > 1),
      nrow(ratios)
    )
  )
}

.nbi_check_excreta_nonzero <- function(n_balance) {
  if (nrow(n_balance) == 0L) {
    return(list(ok = FALSE, detail = "n_balance has 0 rows"))
  }
  zero_years <- n_balance |>
    dplyr::summarise(
      excreta = sum(.data$Excreta, na.rm = TRUE),
      .by = "Year"
    ) |>
    dplyr::filter(.data$excreta == 0)

  list(
    ok = nrow(zero_years) == 0L,
    detail = if (nrow(zero_years) > 0L) {
      paste("zero years:", paste(zero_years$Year, collapse = ", "))
    } else {
      "all years carry Excreta"
    }
  )
}

.nbi_main <- function() {
  state <- new.env(parent = emptyenv())
  state$failures <- character()

  n_balance <- whep_read_file("n_balance_ygpit_all")
  n_excretion <- whep_read_file("n_excretion_ygs")

  c1 <- .nbi_check_input_identity(n_balance)
  .nbi_report(state, c1$ok, "sum(N input streams) == N_input_std", c1$detail)

  c2 <- .nbi_check_manure_excretion(n_balance, n_excretion)
  .nbi_report(
    state,
    c2$ok,
    "manure N <= livestock excretion N, every year",
    c2$detail
  )

  c3 <- .nbi_check_excreta_nonzero(n_balance)
  .nbi_report(state, c3$ok, "no year has zero total Excreta", c3$detail)

  if (length(state$failures) > 0) {
    cli::cli_abort(
      "{length(state$failures)} invariant{?s} failed: {state$failures}"
    )
  }
  cli::cli_alert_success("All n_balance invariants passed.")
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  .nbi_main()
}
