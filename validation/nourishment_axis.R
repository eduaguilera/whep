# Real-data validation of the SJOS-N nourishment ("just") axis (#450).
#
# Every test and example on this path is fixture-driven, so this script is the
# only place the axis is exercised on real inputs. It is not part of the test
# suite: it needs the `gdp-population`, commodity-balance and `faostat-fbs-new`
# pins, which CI never fetches.
#
# The cross-check is against FAOSTAT's own published per-capita supply, read
# through the SAME pin the package's `method = "faostat_fbs"` uses, so this is a
# comparison of two methods over one year rather than an eyeball against a
# remembered number.
#
# Run:  Rscript --vanilla validation/nourishment_axis.R [year]

if (sys.nframe() == 0L) {
  suppressMessages(pkgload::load_all(".", quiet = TRUE))
}

.na_parse_year <- function(cli_args) {
  raw <- if (length(cli_args) > 0L) cli_args[[1L]] else "2010"
  yr <- suppressWarnings(as.integer(raw))
  num <- suppressWarnings(as.numeric(raw))
  if (length(yr) != 1L || is.na(yr) || !is.finite(num) || num != yr) {
    cli::cli_abort("Invalid year argument: {.val {raw}}.")
  }
  yr
}

.na_weighted <- function(x, w) {
  ok <- is.finite(x) & is.finite(w)
  if (!any(ok)) {
    return(NA_real_)
  }
  denom <- sum(w[ok])
  if (!is.finite(denom) || denom == 0) {
    return(NA_real_)
  }
  sum(x[ok] * w[ok]) / denom
}

.na_prep_cbs_food <- function(wide_cbs, year) {
  filtered <- wide_cbs |>
    dplyr::filter(.data$year == !!year, !is.na(.data$food), .data$food > 0)
  if ("polity_code" %in% names(filtered)) {
    return(dplyr::transmute(
      filtered,
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      food_t = .data$food
    ))
  }
  filtered |>
    add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      food_t = .data$food
    )
}

.na_compare_grand_total <- function(supply, fbs_raw, year) {
  elements <- c(
    "Food supply (kcal/capita/day)",
    "Protein supply quantity (g/capita/day)"
  )
  fbs <- fbs_raw |>
    dplyr::filter(
      as.integer(.data$Year) == !!year,
      .data$Element %in% elements,
      as.integer(.data[["Item Code"]]) == 2901L
    ) |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      element = .data$Element,
      value = as.numeric(.data$Value)
    ) |>
    add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::summarise(
      value = mean(.data$value, na.rm = TRUE),
      .by = c("polity_code", "element")
    ) |>
    tidyr::pivot_wider(names_from = "element", values_from = "value")

  supply_pol <- if ("polity_code" %in% names(supply)) {
    supply
  } else {
    supply |>
      add_polity_code(code_column = "area_code", year_column = "year") |>
      dplyr::filter(!is.na(.data$polity_code))
  }

  for (el in elements) {
    if (!el %in% names(fbs)) {
      fbs[[el]] <- NA_real_
    }
  }

  supply_pol |>
    dplyr::inner_join(fbs, by = "polity_code") |>
    dplyr::mutate(
      ratio_energy = .data$energy_kcal_cap_day /
        .data[["Food supply (kcal/capita/day)"]],
      ratio_protein = .data$protein_g_cap_day /
        .data[["Protein supply quantity (g/capita/day)"]]
    )
}

.na_compare_per_item <- function(cbs_food, fbs_raw, year) {
  cbs_pol <- if ("polity_code" %in% names(cbs_food)) {
    cbs_food
  } else {
    cbs_food |>
      add_polity_code(code_column = "area_code", year_column = "year") |>
      dplyr::filter(!is.na(.data$polity_code))
  }
  whep_item <- cbs_pol |>
    whep:::.food_join_nutrition(
      whep:::.food_nutrition_lookup(
        whep::items_full,
        whep::biomass_coefs,
        "edible_portion"
      )
    ) |>
    dplyr::summarise(
      whep_protein_t = sum(
        .data$food_t * .data$protein_frac_kgfm,
        na.rm = TRUE
      ),
      .by = c("polity_code", "item_cbs_code")
    )

  fbs_item <- fbs_raw |>
    dplyr::filter(
      as.integer(.data$Year) == !!year,
      as.integer(.data[["Element Code"]]) == 671L
    ) |>
    dplyr::transmute(
      year = as.integer(.data$Year),
      area_code = as.integer(.data[["Area Code"]]),
      item_cbs_code = as.integer(.data[["Item Code"]]),
      fbs_protein_t = as.numeric(.data$Value)
    ) |>
    dplyr::filter(is.finite(.data$fbs_protein_t), .data$fbs_protein_t > 0) |>
    add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::summarise(
      fbs_protein_t = sum(.data$fbs_protein_t, na.rm = TRUE),
      .by = c("polity_code", "item_cbs_code")
    )

  paired <- dplyr::inner_join(
    whep_item,
    fbs_item,
    by = c("polity_code", "item_cbs_code")
  )

  by_item <- paired |>
    dplyr::summarise(
      countries = dplyr::n(),
      whep_t = sum(.data$whep_protein_t),
      fbs_t = sum(.data$fbs_protein_t),
      .by = "item_cbs_code"
    ) |>
    dplyr::mutate(
      conc_ratio = .data$whep_t / .data$fbs_t,
      residual_t = .data$whep_t - .data$fbs_t
    ) |>
    add_item_cbs_name() |>
    dplyr::arrange(dplyr::desc(abs(.data$residual_t)))

  list(paired = paired, by_item = by_item)
}

.na_main <- function() {
  # Not `commandArgs(...)[1] %||% "2010"`: subscripting past the end of a
  # character vector yields NA_character_, not NULL, so `%||%` never fires and a
  # no-argument run silently gets year = NA and filters everything away.
  year <- .na_parse_year(commandArgs(trailingOnly = TRUE))
  cli::cli_h1("Nourishment axis, {year}")

  cbs_food <- .na_prep_cbs_food(get_wide_cbs(), year)
  population <- read_population(years = year)

  supply <- build_food_supply(
    method = "whep_native",
    data = list(cbs_food = cbs_food, population = population)
  )
  nourishment <- normalize_nourishment(supply)

  cli::cli_h2("Coverage")
  cli::cli_inform("countries: {nrow(supply)}")
  print(dplyr::summarise(nourishment, n = dplyr::n(), .by = "nourish"))

  cli::cli_h2("Against FAOSTAT FBS (item 2901, Grand Total)")
  fbs_raw <- whep_read_file("faostat-fbs-new")
  compared <- .na_compare_grand_total(supply, fbs_raw, year)

  # Hoisted out of the `cli` strings below: `air format` cannot reflow inside a
  # string, and `line_length_linter` is off in the CI set, so a long line there
  # is caught by nothing (#483).
  med_energy <- stats::median(compared$ratio_energy, na.rm = TRUE)
  med_protein <- stats::median(compared$ratio_protein, na.rm = TRUE)
  world_whep <- round(.na_weighted(
    compared$energy_kcal_cap_day,
    compared$population
  ))
  world_fbs <- round(.na_weighted(
    compared[["Food supply (kcal/capita/day)"]],
    compared$population
  ))
  cli::cli_inform(c(
    "matched countries: {nrow(compared)}",
    "*" = "energy  ratio median {round(med_energy, 2)}",
    "*" = "protein ratio median {round(med_protein, 2)}",
    "*" = "world (pop-weighted) WHEP {world_whep} kcal vs FBS {world_fbs} kcal"
  ))

  high <- c(energy = med_energy, protein = med_protein) > 1.1
  if (any(high, na.rm = TRUE)) {
    tripped <- names(high)[which(high)]
    cli::cli_warn(c(
      "!" = "{.val {tripped}} supply runs above FAOSTAT FBS.",
      i = "energy {round(med_energy, 2)}, protein {round(med_protein, 2)};
           threshold 1.1.",
      i = "Expected while #361 is open (empty {.field Edible_*} coefficients)."
    ))
  }

  cli::cli_h2("Per item, against FAOSTAT FBS protein (element 671, tonnes)")
  per_item <- .na_compare_per_item(cbs_food, fbs_raw, year)
  paired <- per_item$paired
  by_item <- per_item$by_item

  net_ratio <- if (sum(by_item$fbs_t, na.rm = TRUE) > 0) {
    sum(by_item$whep_t, na.rm = TRUE) / sum(by_item$fbs_t, na.rm = TRUE)
  } else {
    NA_real_
  }
  off_10 <- sum(abs(by_item$conc_ratio - 1) > 0.10, na.rm = TRUE)
  gross <- sum(abs(by_item$residual_t))
  net <- abs(sum(by_item$residual_t))

  cli::cli_inform(c(
    "items compared: {nrow(by_item)}; outside +-10%: {off_10}",
    "*" = "net ratio {round(net_ratio, 4)} -- what a Grand-Total check sees",
    "*" = "gross item error {round(gross / 1e6, 2)} Mt against a net of
           {round(net / 1e6, 2)} Mt: cancellation factor
           {round(gross / max(net, 1), 1)}x"
  ))
  cli::cli_inform("Largest absolute item residuals:")
  print(utils::head(
    dplyr::select(
      by_item,
      "item_cbs_name",
      "countries",
      "conc_ratio",
      "residual_t"
    ),
    12
  ))

  country_spread <- paired |>
    dplyr::mutate(ratio = .data$whep_protein_t / .data$fbs_protein_t) |>
    dplyr::filter(is.finite(.data$ratio)) |>
    dplyr::summarise(
      countries = dplyr::n(),
      q25 = stats::quantile(.data$ratio, 0.25),
      median = stats::median(.data$ratio),
      q75 = stats::quantile(.data$ratio, 0.75),
      .by = "item_cbs_code"
    ) |>
    dplyr::semi_join(
      utils::head(by_item, 8),
      by = "item_cbs_code"
    ) |>
    add_item_cbs_name()
  cli::cli_inform("Country ratio spread, the eight largest-residual items:")
  print(country_spread)

  cat(sprintf(
    paste(
      "METRIC items_compared=%d items_off_10pct=%d",
      "net_ratio=%.4f cancellation=%.1f\n"
    ),
    nrow(by_item),
    off_10,
    net_ratio,
    gross / max(net, 1)
  ))
  invisible(list(
    supply = supply,
    nourishment = nourishment,
    compared = compared,
    by_item = by_item
  ))
}

if (sys.nframe() == 0L) {
  .na_main()
}
