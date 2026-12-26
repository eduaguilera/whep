# diagnose_stock_variation.R
# Check stock variation coherence: is it within plausible bounds?

suppressPackageStartupMessages({
  if (!isNamespaceLoaded("whep")) {
    devtools::load_all(".")
  }
  library(dplyr)
  library(tidyr)
  library(ggplot2)
})

.dsv_geo_col <- function(df) {
  if ("polity_code" %in% names(df)) "polity_code" else "area_code"
}

.dsv_geo_lookup <- function(geo_col = "polity_code") {
  if (identical(geo_col, "polity_code")) {
    pol_raw <- unclass(whep::polities)
    return(
      tibble::as_tibble(pol_raw[setdiff(names(pol_raw), "geom")]) |>
        dplyr::transmute(
          polity_code = .data$polity_code,
          geo_name = .data$polity_name
        ) |>
        dplyr::distinct(.data$polity_code, .keep_all = TRUE)
    )
  }
  whep::polity_area_crosswalk |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(.data$area_code)) |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      geo_name = .data$area_name
    ) |>
    dplyr::distinct(.data$area_code, .keep_all = TRUE)
}

.dsv_prepare_wide <- function(cbs) {
  geo_col <- .dsv_geo_col(cbs)
  cbs_wide <- cbs |>
    dplyr::filter(
      .data$element %in% c("stock_variation", "domestic_supply", "production")
    ) |>
    tidyr::pivot_wider(
      id_cols = dplyr::all_of(c("year", geo_col, "item_cbs_code")),
      names_from = "element",
      values_from = "value"
    )
  needed <- c("stock_variation", "domestic_supply", "production")
  cbs_wide[setdiff(needed, names(cbs_wide))] <- NA_real_
  cbs_wide |>
    dplyr::mutate(
      sv_ds_ratio = dplyr::if_else(
        .data$domestic_supply != 0,
        abs(.data$stock_variation) / abs(.data$domestic_supply),
        NA_real_
      ),
      sv_prod_ratio = dplyr::if_else(
        .data$production != 0,
        abs(.data$stock_variation) / abs(.data$production),
        NA_real_
      )
    )
}

cat("Building pipeline...\n")
primary <- whep::build_primary_production()
cbs <- whep::build_commodity_balances(primary)

geo_col <- .dsv_geo_col(cbs)
cbs_wide <- .dsv_prepare_wide(cbs)

cat("\n=== Stock variation as share of domestic supply ===\n")
cat(
  "Rows with SV != 0:",
  sum(cbs_wide$stock_variation != 0, na.rm = TRUE),
  "\n"
)
cat("Rows with |SV/DS| > 1:", sum(cbs_wide$sv_ds_ratio > 1, na.rm = TRUE), "\n")
cat("Rows with |SV/DS| > 5:", sum(cbs_wide$sv_ds_ratio > 5, na.rm = TRUE), "\n")

cat("\nQuantiles of |SV/DS| (where both nonzero):\n")
print(stats::quantile(
  cbs_wide$sv_ds_ratio[cbs_wide$sv_ds_ratio > 0],
  c(0.5, 0.75, 0.9, 0.95, 0.99, 1),
  na.rm = TRUE
))

cat("\n=== Stock variation as share of production ===\n")
cat(
  "Rows with |SV/prod| > 0.5:",
  sum(cbs_wide$sv_prod_ratio > 0.5, na.rm = TRUE),
  "\n"
)
print(stats::quantile(
  cbs_wide$sv_prod_ratio[cbs_wide$sv_prod_ratio > 0],
  c(0.5, 0.75, 0.9, 0.95, 0.99, 1),
  na.rm = TRUE
))

# Top offenders
items_lookup <- whep::items_full |>
  dplyr::select("item_cbs_code", "item_cbs") |>
  dplyr::distinct()
polities_lookup <- .dsv_geo_lookup(geo_col)

cat("\n=== Top 20 rows by |SV/DS| ratio ===\n")
cbs_wide |>
  dplyr::filter(.data$sv_ds_ratio > 5, .data$year >= 1961) |>
  dplyr::left_join(items_lookup, by = "item_cbs_code") |>
  dplyr::left_join(polities_lookup, by = geo_col) |>
  dplyr::arrange(dplyr::desc(.data$sv_ds_ratio)) |>
  dplyr::select(
    "year",
    "geo_name",
    "item_cbs",
    "production",
    "domestic_supply",
    "stock_variation",
    "sv_ds_ratio"
  ) |>
  utils::head(20) |>
  print()

# Distribution plot
p <- ggplot(
  cbs_wide |>
    dplyr::filter(
      .data$sv_ds_ratio > 0,
      .data$sv_ds_ratio < 10,
      .data$year >= 1961
    ),
  aes(x = sv_ds_ratio)
) +
  geom_histogram(bins = 100, fill = "steelblue") +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "red") +
  labs(
    title = "|Stock variation / Domestic supply| distribution",
    subtitle = "Values > 1 mean SV exceeds DS (red line)",
    x = "|SV / DS|",
    y = "Count"
  ) +
  theme_minimal()

out_plot <- "inst/scripts/diagnostic_stock_variation.png"
dir.create(dirname(out_plot), recursive = TRUE, showWarnings = FALSE)
ggsave(
  out_plot,
  p,
  width = 10,
  height = 6,
  dpi = 150
)

cat("\nSaved: inst/scripts/diagnostic_stock_variation.png\n")
cat("Done.\n")
