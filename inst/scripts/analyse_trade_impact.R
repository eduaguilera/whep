# analyse_trade_impact.R
# Quick analysis: what items/countries/tonnes are affected by trade imputation?

suppressPackageStartupMessages({
  if (!isNamespaceLoaded("whep")) {
    devtools::load_all(".")
  }
  library(dplyr)
  library(tidyr)
})

.ati_geo_col <- function(df) {
  if ("polity_code" %in% names(df)) {
    return("polity_code")
  }
  if ("area_code" %in% names(df)) {
    return("area_code")
  }
  cli::cli_abort("Expected {.field polity_code} or {.field area_code} column.")
}

.ati_polity_lookup <- function(geo_col = "polity_code") {
  if (identical(geo_col, "polity_code")) {
    pol_raw <- unclass(whep::polities)
    return(
      tibble::as_tibble(pol_raw[setdiff(names(pol_raw), "geom")]) |>
        dplyr::select("polity_code", "polity_name") |>
        dplyr::distinct()
    )
  }
  whep::polity_area_crosswalk |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      polity_name = .data$area_name
    ) |>
    dplyr::distinct(.data$area_code, .keep_all = TRUE)
}

.ati_cbs_long <- function(cbs, geo_col) {
  if ("element" %in% names(cbs)) {
    return(
      cbs |>
        dplyr::select(
          "year",
          dplyr::all_of(geo_col),
          "item_cbs_code",
          "element",
          "value"
        )
    )
  }
  if ("stock_retrieval" %in% names(cbs)) {
    cbs <- dplyr::mutate(
      cbs,
      stock_variation = -.data$stock_retrieval,
      .keep = "unused"
    )
  }
  cbs |>
    tidyr::pivot_longer(
      cols = -dplyr::all_of(c("year", geo_col, "item_cbs_code")),
      names_to = "element",
      values_to = "value"
    )
}

.ati_trade_comparison <- function(cbs, cbs_raw) {
  geo_col <- .ati_geo_col(cbs)
  original_trade <- cbs_raw |>
    dplyr::filter(.data$element %in% c("import", "export")) |>
    dplyr::select(
      "year",
      dplyr::all_of(geo_col),
      "item_cbs_code",
      "element",
      value_original = "value"
    )
  .ati_cbs_long(cbs, geo_col) |>
    dplyr::filter(
      .data$element %in% c("import", "export"),
      .data$year >= 1961
    ) |>
    dplyr::left_join(
      original_trade,
      by = c("year", geo_col, "item_cbs_code", "element")
    ) |>
    dplyr::mutate(
      is_imputed = is.na(.data$value_original) & .data$value != 0
    )
}

.ati_summarise_shares <- function(tc) {
  tc |>
    dplyr::group_by(.data$element, .data$is_imputed) |>
    dplyr::summarise(
      total_t = sum(.data$value, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(.data$element) |>
    dplyr::mutate(
      el_total = sum(.data$total_t),
      pct = dplyr::if_else(
        .data$el_total > 0,
        round(100 * .data$total_t / .data$el_total, 2),
        NA_real_
      )
    ) |>
    dplyr::select(-"el_total") |>
    dplyr::ungroup()
}

cat("Building pipeline...\n")
primary <- whep::build_primary_production()
cbs <- whep::build_commodity_balances(primary)
cbs_raw <- whep:::.read_cbs(primary, 1961L, 2021L)

cat("Computing trade comparison...\n")
geo_col <- .ati_geo_col(cbs)
tc <- .ati_trade_comparison(cbs, cbs_raw)

# ── 1. Share of total trade TONNES ──
cat("\n=== Share of total trade TONNES imputed ===\n")
.ati_summarise_shares(tc) |>
  print(n = Inf)

items_lookup <- whep::items_full |>
  dplyr::select("item_cbs_code", "item_cbs") |>
  dplyr::distinct()
polities_lookup <- .ati_polity_lookup(geo_col)

# ── 2. Top items ──
cat("\n=== Top 20 items by imputed trade tonnes ===\n")
tc |>
  dplyr::filter(.data$is_imputed) |>
  dplyr::left_join(items_lookup, by = "item_cbs_code") |>
  dplyr::group_by(.data$item_cbs) |>
  dplyr::summarise(
    imp_t = sum(.data$value, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(.data$imp_t)) |>
  utils::head(20) |>
  print()

# ── 3. Top countries ──
cat("\n=== Top 20 countries by imputed trade tonnes ===\n")
tc |>
  dplyr::filter(.data$is_imputed) |>
  dplyr::left_join(polities_lookup, by = geo_col) |>
  dplyr::group_by(.data$polity_name) |>
  dplyr::summarise(
    imp_t = sum(.data$value, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(.data$imp_t)) |>
  utils::head(20) |>
  print()

# ── 4. Suspect series ──
cat("\n=== Suspect series (ratio>10x or <0.1x), top 25 by imputed tonnes ===\n")
mix <- tc |>
  dplyr::group_by(.data[[geo_col]], .data$item_cbs_code, .data$element) |>
  dplyr::summarise(
    n_orig = sum(!.data$is_imputed & .data$value != 0),
    mean_orig = mean(
      .data$value[!.data$is_imputed & .data$value != 0],
      na.rm = TRUE
    ),
    imp_t = sum(.data$value[.data$is_imputed], na.rm = TRUE),
    mean_imp = mean(.data$value[.data$is_imputed], na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::filter(.data$n_orig > 3, .data$imp_t > 0) |>
  dplyr::mutate(ratio = .data$mean_imp / .data$mean_orig) |>
  dplyr::filter(is.finite(.data$ratio), .data$ratio > 10 | .data$ratio < 0.1) |>
  dplyr::left_join(items_lookup, by = "item_cbs_code") |>
  dplyr::left_join(polities_lookup, by = geo_col) |>
  dplyr::arrange(dplyr::desc(.data$imp_t)) |>
  dplyr::select(
    "polity_name",
    "item_cbs",
    "element",
    "n_orig",
    "ratio",
    "imp_t"
  )
print(utils::head(mix, 25), n = 25)

cat("\nDone.\n")
