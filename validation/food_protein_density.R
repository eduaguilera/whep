# Real-data check of WHEP's food-protein coefficients against FAOSTAT FBS's
# own implied protein density, and the generator for the offline fixture
# tests/testthat/fixtures/fbs_protein_density_2010.csv (#796).
#
# Why this is a fair oracle rather than "FAOSTAT is right". FBS publishes,
# per country and item, both `Food` (element 5142, 1000 t) and
# `Protein supply quantity` (element 671, t). It derives the protein by
# applying food-composition factors to the processed commodities actually
# eaten and dividing by the standardised primary-equivalent food quantity
# (FAO, Food Balance Sheets: A Handbook, section III,
# <https://www.fao.org/4/X9892E/X9892e03.htm>). WHEP's `food_t` for the same
# item *is* that standardised quantity, so `build_food_supply()`'s coefficient
# has to be the same construct: protein per kilogram of primary equivalent,
# not protein per kilogram of the primary commodity. A whole-grain nitrogen
# density on that mass counts the bran and germ that milling sends to feed.
#
# This needs no build: it compares coefficients, so only the
# `faostat-fbs-new` pin is read. That is why it can regenerate the fixture the
# offline suite uses.
#
# Run:  Rscript --vanilla validation/food_protein_density.R [year] [--write]

if (sys.nframe() == 0L) {
  suppressMessages(pkgload::load_all(".", quiet = TRUE))
}

.fpd_parse_args <- function(cli_args) {
  write_fixture <- "--write" %in% cli_args
  pos <- cli_args[!startsWith(cli_args, "--")]
  year_str <- if (length(pos) > 0L) pos[[1L]] else "2010"
  year <- suppressWarnings(as.integer(year_str))
  num <- suppressWarnings(as.numeric(year_str))
  if (length(year) != 1L || is.na(year) || !is.finite(num) || num != year) {
    cli::cli_abort("Invalid year argument: {.val {year_str}}.")
  }
  list(year = year, write_fixture = write_fixture)
}

.fpd_compute_oracle <- function(fbs_raw, year, min_countries = 20L) {
  fbs <- fbs_raw |>
    dplyr::filter(
      as.integer(.data$Year) == !!year,
      as.integer(.data[["Element Code"]]) %in% c(671L, 5142L),
      as.integer(.data[["Area Code"]]) < 5000L
    ) |>
    dplyr::transmute(
      area_code = as.integer(.data[["Area Code"]]),
      item_cbs_code = as.integer(.data[["Item Code"]]),
      element = dplyr::if_else(
        as.integer(.data[["Element Code"]]) == 671L,
        "protein_t",
        "food_kt"
      ),
      value = as.numeric(.data$Value)
    ) |>
    tidyr::pivot_wider(names_from = "element", values_from = "value")

  if (!all(c("protein_t", "food_kt") %in% names(fbs))) {
    return(tibble::tibble(
      item_cbs_code = integer(),
      item_cbs_name = character(),
      fbs_protein_g_kgfm = numeric(),
      countries = integer()
    ))
  }

  fbs |>
    dplyr::filter(
      is.finite(.data$protein_t),
      is.finite(.data$food_kt),
      .data$protein_t > 0,
      .data$food_kt > 0
    ) |>
    dplyr::summarise(
      countries = dplyr::n(),
      fbs_protein_g_kgfm = sum(.data$protein_t) /
        sum(.data$food_kt * 1000) *
        1000,
      .by = "item_cbs_code"
    ) |>
    dplyr::filter(.data$countries >= min_countries) |>
    add_item_cbs_name() |>
    dplyr::select(
      "item_cbs_code",
      "item_cbs_name",
      "fbs_protein_g_kgfm",
      "countries"
    ) |>
    dplyr::arrange(.data$item_cbs_code)
}

.fpd_format_metric <- function(paired, out_of_band, wheat) {
  wheat_str <- if (nrow(wheat) == 1L && is.finite(wheat$ratio[[1L]])) {
    sprintf("%.4f", wheat$ratio[[1L]])
  } else {
    "NA"
  }
  sprintf(
    "METRIC items=%d out_of_band=%d wheat_ratio=%s\n",
    nrow(paired),
    nrow(out_of_band),
    wheat_str
  )
}

fpd_main <- function() {
  parsed <- .fpd_parse_args(commandArgs(trailingOnly = TRUE))
  year <- parsed$year
  write_fixture <- parsed$write_fixture
  min_countries <- 20L
  cli::cli_h1("Food protein density vs FAOSTAT FBS, {year}")

  # FBS implied density: element 671 over element 5142, summed over the
  # country-item cells where BOTH are reported. FAO aggregates (area code
  # >= 5000) are excluded so the oracle is a sum of countries, not a mix of
  # countries and totals.
  oracle <- .fpd_compute_oracle(
    whep_read_file("faostat-fbs-new"),
    year = year,
    min_countries = min_countries
  )

  # WHEP's density, the same arithmetic build_food_supply() does on its default
  # `edible_portion` basis.
  whep_density <- whep::items_full |>
    dplyr::distinct(.data$item_cbs_code, .data$Name_biomass) |>
    dplyr::inner_join(
      whep::biomass_coefs |>
        dplyr::distinct(.data$Name_biomass, .keep_all = TRUE) |>
        dplyr::transmute(
          Name_biomass = .data$Name_biomass,
          nitrogen = dplyr::coalesce(
            .data$N_kgN_kgFM,
            .data$Product_kgN_kgDM * .data$Product_kgDM_kgFM
          ) *
            dplyr::coalesce(.data$Edible_portion, 1)
        ),
      by = "Name_biomass"
    ) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      Name_biomass = .data$Name_biomass,
      whep_protein_g_kgfm = .data$nitrogen * 6.25 * 1000
    ) |>
    dplyr::filter(!is.na(.data$whep_protein_g_kgfm))

  paired <- dplyr::inner_join(whep_density, oracle, by = "item_cbs_code") |>
    dplyr::mutate(
      ratio = .data$whep_protein_g_kgfm / .data$fbs_protein_g_kgfm,
      gap_g_kgfm = .data$whep_protein_g_kgfm - .data$fbs_protein_g_kgfm
    )

  out_of_band <- paired |>
    dplyr::filter(
      abs(.data$gap_g_kgfm) > 5,
      .data$ratio > 1.2 | .data$ratio < 0.8
    ) |>
    dplyr::arrange(dplyr::desc(abs(.data$ratio - 1)))

  cli::cli_inform(c(
    "items priced by both: {nrow(paired)}",
    "*" = "outside +-20% and 5 g/kg: {nrow(out_of_band)}",
    "*" = "median ratio {round(stats::median(paired$ratio), 3)}"
  ))
  cli::cli_inform("Out of band, worst first:")
  print(
    dplyr::select(
      out_of_band,
      "item_cbs_code",
      "item_cbs_name",
      "Name_biomass",
      "whep_protein_g_kgfm",
      "fbs_protein_g_kgfm",
      "ratio",
      "countries"
    ),
    n = 40
  )

  wheat <- dplyr::filter(paired, .data$item_cbs_code == 2511L)
  if (nrow(wheat) == 1L) {
    cli::cli_inform(c(
      "Wheat (2511), the #796 case:",
      "*" = "WHEP {round(wheat$whep_protein_g_kgfm, 2)} g/kg vs FBS
           {round(wheat$fbs_protein_g_kgfm, 2)} g/kg, ratio
           {round(wheat$ratio, 3)} over {wheat$countries} countries."
    ))
  } else {
    cli::cli_alert_warning("Wheat (2511) absent from paired oracle in {year}.")
  }

  # FAOSTAT also publishes its own `World` aggregate row, and it is NOT the same
  # number as the country sum above: the World row divides FAO's world protein by
  # FAO's world food, so it also carries the countries that report only one of the
  # two elements. For 2511 in 2010 the World row implies 92.99 g/kg against the
  # country sum's 96.60, a 3.7% spread. Both are reported here because quoting one
  # as "FBS's implied density" without saying which is how the two get conflated.
  world_row <- whep_read_file("faostat-fbs-new") |>
    dplyr::filter(
      as.integer(.data$Year) == !!year,
      as.integer(.data[["Element Code"]]) %in% c(671L, 5142L),
      as.integer(.data[["Area Code"]]) == 5000L
    ) |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data[["Item Code"]]),
      element = dplyr::if_else(
        as.integer(.data[["Element Code"]]) == 671L,
        "protein_t",
        "food_kt"
      ),
      value = as.numeric(.data$Value)
    ) |>
    tidyr::pivot_wider(names_from = "element", values_from = "value") |>
    dplyr::filter(.data$item_cbs_code == 2511L)
  if (
    nrow(world_row) == 1L &&
      all(c("protein_t", "food_kt") %in% names(world_row)) &&
      is.finite(world_row$food_kt) &&
      world_row$food_kt > 0
  ) {
    cli::cli_inform(c(
      "*" = "FAOSTAT World row (area 5000):
           {round(world_row$protein_t / (world_row$food_kt * 1000) * 1000, 2)}
           g/kg."
    ))
  }

  if (write_fixture) {
    path <- fs::path(
      "tests",
      "testthat",
      "fixtures",
      paste0(
        "fbs_protein_density_",
        year,
        ".csv"
      )
    )
    readr::write_csv(
      dplyr::mutate(
        oracle,
        fbs_protein_g_kgfm = round(.data$fbs_protein_g_kgfm, 4)
      ),
      path
    )
    cli::cli_inform("Wrote {.path {path}} ({nrow(oracle)} rows).")
  }

  cat(.fpd_format_metric(paired, out_of_band, wheat))
  invisible(list(oracle = oracle, paired = paired, out_of_band = out_of_band))
}

if (sys.nframe() == 0L) {
  fpd_main()
}
