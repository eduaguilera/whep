# -----------------------------------------------------------------------
# diagnose_gdp_population.R
#
# Audits a `gdp-population` pin table against FAOSTAT FBS population
# (`read_fbs_population()`) and internal schema/aggregation invariants,
# reproducing the findings of issue #930 and verifying any candidate
# replacement pin before upload.
#
# Checks:
#   1. Cross-source reconciliation (`pop_pin / pop_fbs`) across historical
#      unions and all shared polities (flags YUG +16.1%, SUD -22.7%,
#      ETH -10.9% on pin 20260325T085548Z-ec5a9).
#   2. Maddison double-counting (`pop_Madison / pop > 1.5`, flagging YUG,
#      SUN, CSK at ~2x on the current pin).
#   3. Summed per-capita GDP corruption (`|GDPpc / GD_pc - 1| > 0.05`,
#      flagging SUN, YUG, RAFR, BLX, CSK on the current pin).
#   4. Embedded territorial overlaps (flagging CZE inside CSK for 1850-1992).
#
# Usage:
#   source("inst/scripts/diagnose_gdp_population.R")
#   res <- diagnose_gdp_population()
# -----------------------------------------------------------------------

diagnose_gdp_population <- function(
  raw = NULL,
  reference = NULL,
  years = 1961L:2013L,
  pop_tol = 0.05
) {
  raw <- raw %||% whep::whep_read_file("gdp-population")
  reference <- reference %||% whep::read_fbs_population(years = years)

  cli::cli_h1("gdp-population pin integrity audit (#930)")
  res <- whep:::.check_gdp_population_pin(
    raw,
    reference = reference,
    years = years,
    pop_tol = pop_tol
  )

  cli::cli_h2(
    "Reference population outliers (|median pin/FBS - 1| > {pop_tol})"
  )
  print(res$reference_outliers, n = 40)

  cli::cli_h2("Maddison double-count (pop_Madison / pop > 1.5)")
  print(res$madison_double_count, n = 20)

  cli::cli_h2("Summed GDPpc corruption (|GDPpc / GD_pc - 1| > 0.05)")
  print(res$gdppc_sum_corruption, n = 20)

  cli::cli_h2("Embedded federation/successor overlaps")
  print(
    dplyr::summarise(
      res$territory_overlaps,
      n_years = dplyr::n(),
      min_year = min(.data$year),
      max_year = max(.data$year),
      .by = c("federation_polity_code", "successor_polity_code")
    ),
    n = 20
  )

  if (isTRUE(res$ok)) {
    cli::cli_alert_success("All gdp-population pin integrity checks passed.")
  } else {
    cli::cli_alert_warning("gdp-population pin failed one or more checks.")
  }
  invisible(res)
}
