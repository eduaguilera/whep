# diagnose_fbs_five_items.R
# ---------------------------------------------------------------------------
# Reproducible RAM-safe forensic audit for the five FBS items in whep#1584:
#   2605 Vegetables, Other
#   2532 Cassava and products
#   2562 Palm kernels
#   2616 Plantains
#   2518 Sorghum and products
#
# Read-only diagnostic: filters pins immediately to the 5 CBS items and their
# constituent FAOSTAT trade items, calls gc() between reads, and alters no
# published CBS value.
#
# Optional environment variables:
#   WHEP_DIAG_YEARS   Year range (default "2010:2022")
#   WHEP_DIAG_OUT_DIR Directory to write CSV summaries (optional)
# ---------------------------------------------------------------------------

parse_year_spec <- function(spec) {
  if (!rlang::is_string(spec) || !nzchar(trimws(spec))) {
    cli::cli_abort("{.arg spec} must be a non-empty year range or list.")
  }
  spec <- trimws(spec)
  if (grepl(":", spec, fixed = TRUE)) {
    parts <- suppressWarnings(as.integer(trimws(strsplit(
      spec,
      ":",
      fixed = TRUE
    )[[1L]])))
    if (length(parts) != 2L || anyNA(parts) || parts[1L] > parts[2L]) {
      cli::cli_abort("Invalid year range {.val {spec}}.")
    }
    return(seq.int(parts[1L], parts[2L]))
  }
  yrs <- suppressWarnings(as.integer(trimws(strsplit(spec, ",", fixed = TRUE)[[
    1L
  ]])))
  if (length(yrs) == 0L || anyNA(yrs)) {
    cli::cli_abort("Invalid year specification {.val {spec}}.")
  }
  yrs
}

items5 <- c(2605L, 2532L, 2562L, 2616L, 2518L)
years <- parse_year_spec(Sys.getenv("WHEP_DIAG_YEARS", "2010:2022"))
overlap_years <- intersect(years, whep:::.fbs_overlap_years())
out_dir <- Sys.getenv("WHEP_DIAG_OUT_DIR", "")

cli::cli_h1("Extracting scoped 5-item FBS and trade-totals pins")
fbs_new <- whep:::.extract_cb("faostat-fbs-new", years = years)
fbs_new <- tibble::as_tibble(fbs_new[item_cbs_code %in% items5])
invisible(gc())

fbs_old <- if (length(overlap_years) > 0L) {
  old_raw <- whep:::.extract_cb("faostat-fbs-old", years = overlap_years)
  out <- tibble::as_tibble(old_raw[item_cbs_code %in% items5])
  rm(old_raw)
  invisible(gc())
  out
} else {
  NULL
}

trade_map <- whep:::.cbs_mech_default_map() |>
  dplyr::filter(.data$item_cbs_code %in% .env$items5)
trade_codes <- sort(unique(c(trade_map$item_trade_code, 567L, 568L)))

raw_tr <- whep:::.with_read_pushdown(
  whep:::.read_input("faostat-trade-totals", years = years, year_col = "Year"),
  col_select = c(
    "Item Code",
    "Item",
    "Area",
    "Area Code",
    "Unit",
    "Element",
    "Year",
    "Value",
    "Flag"
  ),
  row_filter = list(list(Element = c("Import quantity", "Export quantity")))
)
raw_tr <- raw_tr[
  Year %in%
    years &
    `Item Code` %in% trade_codes &
    Element %in% c("Import quantity", "Export quantity") &
    Unit == "t"
]
data.table::setnames(
  raw_tr,
  c(
    "Item Code",
    "Item",
    "Area",
    "Area Code",
    "Unit",
    "Element",
    "Year",
    "Value",
    "Flag"
  ),
  c(
    "item_trade_code",
    "item_trade",
    "area",
    "area_code",
    "unit",
    "element",
    "year",
    "value",
    "fao_flag"
  )
)
raw_tr[, element := ifelse(element == "Import quantity", "import", "export")]
raw_tr <- whep:::.normalise_units(raw_tr)
trade_pol <- whep:::.aggregate_to_polities(
  raw_tr,
  item_trade,
  item_trade_code,
  source_label = "faostat-trade-totals"
) |>
  tibble::as_tibble() |>
  dplyr::mutate(unit = "tonnes")
rm(raw_tr)
invisible(gc())

cli::cli_h1("Diagnosing mechanisms across 2010-2022 and 2010 baseline")
diag_all <- whep::diagnose_fbs_trade_mechanisms(
  fbs_new = fbs_new,
  fbs_old = fbs_old,
  trade_totals = trade_pol,
  options = list(items = items5, overlap_years = overlap_years)
)

if (2010L %in% years) {
  diag_2010 <- whep::diagnose_fbs_trade_mechanisms(
    fbs_new = dplyr::filter(fbs_new, .data$year == 2010L),
    fbs_old = if (is.null(fbs_old)) {
      NULL
    } else {
      dplyr::filter(fbs_old, .data$year == 2010L)
    },
    trade_totals = dplyr::filter(trade_pol, .data$year == 2010L),
    options = list(items = items5, overlap_years = 2010L)
  )
} else {
  diag_2010 <- NULL
}

show_cols <- c(
  "item_cbs_code",
  "item_cbs",
  "pooled_ratio",
  "old_pooled_ratio",
  "raw_pooled_ratio",
  "top_polity_code",
  "missing_polity_import_gap",
  "non_food_share",
  "dominant_destiny",
  "fd_fresh_factor_ratio",
  "fd_proc_factor_ratio",
  "mechanism"
)
cli::cli_h2("Full span summary ({min(years)}-{max(years)})")
print(
  as.data.frame(
    diag_all$summary |>
      dplyr::select(dplyr::any_of(show_cols)) |>
      dplyr::mutate(
        missing_polity_import_gap = round(
          .data$missing_polity_import_gap / 1e3,
          1
        ),
        dplyr::across(
          dplyr::where(is.numeric) &
            !dplyr::any_of(c("item_cbs_code", "missing_polity_import_gap")),
          \(x) round(x, 2)
        )
      )
  ),
  row.names = FALSE
)

if (!is.null(diag_2010)) {
  cli::cli_h2("2010 snapshot summary")
  print(
    as.data.frame(
      diag_2010$summary |>
        dplyr::select(dplyr::any_of(show_cols)) |>
        dplyr::mutate(
          missing_polity_import_gap = round(
            .data$missing_polity_import_gap / 1e3,
            1
          ),
          dplyr::across(
            dplyr::where(is.numeric) &
              !dplyr::any_of(c("item_cbs_code", "missing_polity_import_gap")),
            \(x) round(x, 2)
          )
        )
    ),
    row.names = FALSE
  )
}

if (!is.na(out_dir) && nzchar(out_dir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(
    diag_all$summary,
    file.path(out_dir, "five_items_summary.csv")
  )
  readr::write_csv(
    diag_all$trade_classes,
    file.path(out_dir, "five_items_trade_classes.csv")
  )
  readr::write_csv(
    diag_all$destinies,
    file.path(out_dir, "five_items_destinies.csv")
  )
  readr::write_csv(
    diag_all$polities,
    file.path(out_dir, "five_items_polities.csv")
  )
  cli::cli_alert_success(
    "Wrote five-item diagnostic CSVs to {.path {out_dir}}."
  )
}

rm(fbs_new, fbs_old, trade_pol)
invisible(gc())
