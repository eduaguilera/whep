# Gridded nitrogen-balance plausibility check (internal + boundary archetype).
#
# The offline suite drives every step of
#
#   build_nitrogen_balance() -> calculate_n_surplus()
#                            -> build_n_boundary_exceedance()
#
# from injected fixtures, so it proves the arithmetic and says nothing about
# whether a real global build assembles or lands anywhere near the literature.
# That is issue #446's whole point, and it is why three separate blockers sat
# undetected behind a green suite. This script is the regression net the issue
# asks for: it takes a REAL run's output and checks the things a fixture
# cannot.
#
# It does not build anything itself -- the assembly is minutes and reads local
# rasters and pins. Produce the input once with the driver:
#
#   WHEP_NBD_OUT=validation/cache/findings/n_balance_2010.rds \
#     Rscript --no-init-file inst/scripts/run_nitrogen_balance.R 2010 grid
#
#   WHEP_NBD_RESULT=validation/cache/findings/n_balance_2010.rds \
#     Rscript --no-init-file validation/n_balance_gridded.R
#
# Exits non-zero if a check fails.
#
# ## What is checked, and why each one
#
# 1. The harvest-removal surplus is loss-free. `calculate_n_surplus()`'s
#    default method is net inputs minus harvested exports, all four terms
#    computed before the loss cascade runs. If the identity holds, the surplus
#    is immune to the loss drivers and methods; if it ever stops holding,
#    every surplus quoted from a run silently becomes a function of whichever
#    loss configuration that run used.
#
# 2. No cell-polity-crop-year is duplicated. The balance key is the grain the
#    boundary comparison and the footprint both join on.
#
# 3. The global standard nitrogen input sits inside 50-300 Tg N/yr. Wide, on
#    purpose: it is a "the chain is wrong" tripwire, not a calibration.
#
# 4. WHEP's arable surplus against the Schulte-Uebbing et al. (2022) CRITICAL
#    arable surplus, integrated over the same archive's own source areas. This
#    is measured from the archive the package already reads (Zenodo record
#    6395016), not quoted from a paper, so it cannot go stale against a number
#    nobody can re-derive. It is a ratio, reported and recorded rather than
#    judged: the expected ratio is well above 1 (the world exceeds the
#    boundary), and how far above is exactly what #446 wants a human to look
#    at.
#
# Every measured value is also compared BIDIRECTIONALLY against
# `gt_n_balance_gridded.json`, which is committed. A number that falls is as
# loud as one that rises -- a term quietly dropping out of the assembly moves
# the total down, and that is the failure this chain has actually had.

if (sys.nframe() == 0L) {
  suppressMessages(pkgload::load_all(quiet = TRUE))
}

.nbg_check_surplus <- function(surplus) {
  needed <- c(
    "n_input_std_t",
    "prod_n_t",
    "used_residue_n_t",
    "grazed_weeds_n_t",
    "surplus_n_t"
  )
  missing <- setdiff(needed, names(surplus))
  if (length(missing) > 0L) {
    return(list(
      ok = FALSE,
      detail = sprintf(
        "surplus missing column(s): %s",
        paste(missing, collapse = ", ")
      )
    ))
  }
  if (nrow(surplus) == 0L) {
    return(list(ok = FALSE, detail = "surplus has 0 rows"))
  }
  recomputed <- surplus$n_input_std_t -
    (surplus$prod_n_t + surplus$used_residue_n_t + surplus$grazed_weeds_n_t)
  gaps <- abs(recomputed - surplus$surplus_n_t)
  n_nonfinite <- sum(!is.finite(gaps))
  if (n_nonfinite > 0L) {
    return(list(
      ok = FALSE,
      detail = sprintf("%d row(s) have non-finite surplus gap", n_nonfinite)
    ))
  }
  surplus_gap <- max(gaps)
  list(
    ok = is.finite(surplus_gap) && surplus_gap < 1e-6,
    detail = sprintf("worst absolute gap %.3g t N", surplus_gap)
  )
}

.nbg_check_keys <- function(balance) {
  required_key <- c("polity_code", "item_cbs_code", "year")
  missing_key <- setdiff(required_key, names(balance))
  if (length(missing_key) > 0L) {
    cli::cli_abort(
      "Balance is missing required key column{?s}: {.field {missing_key}}."
    )
  }
  if (nrow(balance) == 0L) {
    return(list(ok = FALSE, detail = "balance has 0 rows"))
  }
  key <- intersect(
    c("lon", "lat", "polity_code", "item_cbs_code", "water_regime", "year"),
    names(balance)
  )
  duplicated_keys <- sum(duplicated(balance[key]))
  list(
    ok = duplicated_keys == 0L,
    detail = sprintf(
      "%d duplicated row(s) over %s",
      duplicated_keys,
      paste(key, collapse = "/")
    )
  )
}

.nbg_fmt_scalar <- function(val) {
  num <- suppressWarnings(as.numeric(val))
  if (length(num) != 1L || !is.finite(num)) {
    return("NA")
  }
  as.character(signif(num, 6))
}

.nbg_compare_baseline <- function(measured, baseline) {
  moved <- purrr::keep(
    names(measured),
    \(nm) {
      recorded <- baseline$measured[[nm]]
      cur <- measured[[nm]]
      if (is.null(recorded)) {
        return(FALSE)
      }
      if (is.null(cur)) {
        return(TRUE)
      }
      !isTRUE(all.equal(
        as.numeric(recorded),
        as.numeric(cur),
        tolerance = 1e-6
      ))
    }
  )
  list(
    ok = length(moved) == 0L,
    detail = if (length(moved) == 0L) {
      "every recorded figure reproduces"
    } else {
      paste(
        purrr::map_chr(
          moved,
          \(nm) {
            sprintf(
              "%s %s -> %s",
              nm,
              .nbg_fmt_scalar(baseline$measured[[nm]]),
              .nbg_fmt_scalar(measured[[nm]])
            )
          }
        ),
        collapse = "; "
      )
    }
  )
}

.nbg_report <- function(state, ok, label, detail = "") {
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

.nbg_main <- function() {
  state <- new.env(parent = emptyenv())
  state$failures <- character()

  result_path <- Sys.getenv("WHEP_NBD_RESULT")
  if (!nzchar(result_path) || !file.exists(result_path)) {
    cli::cli_abort(c(
      "Set {.envvar WHEP_NBD_RESULT} to a driver result file.",
      i = "Produce one with {.envvar WHEP_NBD_OUT} and
           {.file inst/scripts/run_nitrogen_balance.R}; see this file's header."
    ))
  }
  result <- readRDS(result_path)
  balance <- result$balance
  surplus <- result$surplus
  if (is.null(balance) || is.null(surplus)) {
    cli::cli_abort(
      "The driver result carries no balance or surplus; read its blocker table."
    )
  }

  # ---- 1. the surplus does not depend on the loss cascade ------------------
  s_chk <- .nbg_check_surplus(surplus)
  .nbg_report(
    state,
    s_chk$ok,
    "harvest-removal surplus is computed from pre-loss terms only",
    s_chk$detail
  )

  # ---- 2. the balance key is a key -----------------------------------------
  # `water_regime` is part of the key once the balance is split into rainfed
  # and irrigated rows (build_nitrogen_balance(methods$regime)).
  k_chk <- .nbg_check_keys(balance)
  .nbg_report(state, k_chk$ok, "the balance key is unique", k_chk$detail)

  # ---- 3. the global input is physically plausible -------------------------
  input_tg <- sum(balance$n_input_std_t, na.rm = TRUE) / 1e6
  surplus_tg <- sum(surplus$surplus_n_t, na.rm = TRUE) / 1e6

  .nbg_report(
    state,
    input_tg > 50 && input_tg < 300,
    "global standard N input is inside 50-300 Tg N/yr",
    sprintf("%.1f Tg N/yr (surplus %.1f Tg N/yr)", input_tg, surplus_tg)
  )

  # ---- 4. against the archive's own critical arable surplus ----------------
  # critical_n_surplus is kg N/ha/yr on the archive's own deposited source area,
  # so the global boundary total is the area-weighted integral of the layer --
  # derived here, not copied from the paper.
  critical <- read_critical_n(
    var = "critical_n_surplus",
    threshold = "mi",
    land_use = "ara"
  )
  critical_tg <- sum(
    critical$value * critical$source_area_ha,
    na.rm = TRUE
  ) /
    1e9
  ratio <- surplus_tg / critical_tg

  .nbg_report(
    state,
    is.finite(ratio) && ratio > 0,
    "WHEP surplus compares to the critical arable surplus",
    sprintf(
      "critical %.1f Tg N/yr; WHEP/critical = %.2f",
      critical_tg,
      ratio
    )
  )

  # ---- the committed tripwire ----------------------------------------------
  baseline_path <- file.path("validation", "gt_n_balance_gridded.json")
  measured <- list(
    year = result$year,
    input_tg = input_tg,
    surplus_tg = surplus_tg,
    critical_tg = critical_tg,
    surplus_over_critical = ratio,
    balance_rows = nrow(balance)
  )

  if (file.exists(baseline_path)) {
    baseline <- jsonlite::fromJSON(baseline_path)
    b_chk <- .nbg_compare_baseline(measured, baseline)
    .nbg_report(
      state,
      b_chk$ok,
      "the recorded state has not moved",
      b_chk$detail
    )
  } else {
    cli::cli_alert_info(
      "No baseline at {.file {baseline_path}}; measured only."
    )
  }

  cli::cli_h2("Measured")
  print(as.data.frame(measured))

  if (length(state$failures) > 0) {
    cli::cli_abort(
      "{length(state$failures)} check{?s} failed: {state$failures}"
    )
  }
  cli::cli_alert_success("All gridded nitrogen-balance checks passed.")
  invisible(measured)
}

if (sys.nframe() == 0L) {
  .nbg_main()
}
