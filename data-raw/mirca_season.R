# Build inst/extdata/mirca_season.csv: per-(item_cbs_code) mean crop cycle
# length in MONTHS, the occupation-time weight used by the hectare-year land
# extension (build_hayr_land_extension()).
#
# Source: MIRCA2000 (Portmann et al. 2010) condensed cropping calendars, which
# give, per spatial unit and per crop class, up to five sub-crops each with a
# growing area (ha) and start/end month. The cycle length of a sub-crop is
# ((end - start) mod 12) + 1 months; the per-class length is the area-weighted
# mean over all sub-crops and units (rainfed and irrigated combined). MIRCA's
# 26 crop classes are mapped to FAOSTAT production items via the Monfreda-FAO-
# MIRCA crosswalk, then aggregated to commodity-balance items (item_cbs_code).
#
# Crops outside MIRCA's 21 named classes fall into "Others annual" (~4.7 mo) or
# "Others perennial" (~12 mo); perennials (oil palm, citrus, cocoa, coffee,
# grapes, sugar cane) come out at the full 12 months, as they should.
#
# Citation: MIRCA2000 v1.1, Portmann, Siebert & Doll (2010), Global
# Biogeochemical Cycles 24, GB1011 (https://www.uni-frankfurt.de/45218023/MIRCA).
# Crosswalk: Monfreda et al. (2008) crop-to-FAOSTAT-to-MIRCA table.
#
# Inputs:
#   - condensed cropping calendars: downloaded from the official MIRCA2000
#     Zenodo archive by data-raw/_mirca.R (override dir via WHEP_MIRCA_DIR).
#   - mirca_names.txt (class order = class number) and the
#     crop_types_Monfreda_FAOSTAT_MIRCA.csv crosswalk: small reference tables
#     shipped under data-raw/mirca/ (override via WHEP_MIRCA_NAMES /
#     WHEP_MIRCA_BRIDGE).
# Also calls get_primary_production() (remote pins) for per-item harvested area
# used to area-weight the production-item -> commodity-balance-item collapse.

library(data.table)
library(readr)
library(dplyr)
devtools::load_all(".")

source(here::here("data-raw", "_mirca.R"), local = TRUE)
mirca_dir <- mirca_calendar_dir()
names_file <- {
  val <- Sys.getenv("WHEP_MIRCA_NAMES", unset = "")
  if (nzchar(val)) {
    val
  } else {
    here::here("data-raw", "mirca", "mirca_names.txt")
  }
}
bridge_file <- {
  val <- Sys.getenv("WHEP_MIRCA_BRIDGE", unset = "")
  if (nzchar(val)) {
    val
  } else {
    here::here(
      "data-raw",
      "mirca",
      "crop_types_Monfreda_FAOSTAT_MIRCA.csv"
    )
  }
}

mirca_names <- readLines(names_file)
class_names <- data.table::data.table(
  mirca_class = seq_along(mirca_names),
  mirca_name = mirca_names
)

# Parse one condensed calendar file: unit, class, n_sc, then (area start end)
# repeated for up to five sub-crops. Variable column count, four header lines.
read_ccc <- function(path) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    cli::cli_abort("MIRCA calendar file not found: {.path {path}}.")
  }
  empty_ccc <- data.table::data.table(
    mirca_class = integer(),
    area = numeric(),
    start = integer(),
    end = integer()
  )
  lines <- readLines(path, warn = FALSE)
  if (length(lines) <= 4L || !any(nzchar(trimws(lines[-(1:4)])))) {
    return(empty_ccc)
  }
  raw <- data.table::fread(
    path,
    skip = 4L,
    fill = TRUE,
    header = FALSE,
    sep = " ",
    blank.lines.skip = TRUE
  )
  if (nrow(raw) == 0L || ncol(raw) < 6L) {
    return(empty_ccc)
  }
  data.table::setnames(raw, 1:3, c("unit", "mirca_class", "n_sc"))
  raw[, mirca_class := as.integer(mirca_class)]
  blocks <- list()
  for (sc in seq_len(5L)) {
    cols <- 3L + (sc - 1L) * 3L + 1:3
    if (max(cols) > ncol(raw)) {
      break
    }
    blocks[[sc]] <- data.table::data.table(
      mirca_class = raw$mirca_class,
      area = as.numeric(raw[[cols[[1L]]]]),
      start = as.integer(raw[[cols[[2L]]]]),
      end = as.integer(raw[[cols[[3L]]]])
    )
  }
  if (length(blocks) == 0L) {
    return(empty_ccc)
  }
  data.table::rbindlist(blocks)
}

ccc <- data.table::rbindlist(list(
  read_ccc(file.path(mirca_dir, "cropping_calendar_rainfed.txt")),
  read_ccc(file.path(mirca_dir, "cropping_calendar_irrigated.txt"))
))
ccc <- ccc[!is.na(area) & area > 0 & !is.na(start) & !is.na(end)]
ccc[, length_months := ((end - start) %% 12L) + 1L]

class_length <- ccc[,
  .(season_months = sum(area * length_months) / sum(area)),
  by = mirca_class
] |>
  merge(class_names, by = "mirca_class")

# FAOSTAT production item -> MIRCA class name -> item_cbs_code
bridge <- read_csv(bridge_file, show_col_types = FALSE)
names(bridge) <- c(
  "monfreda",
  "fao_name",
  "item_prod_code",
  "notes",
  "mirca_name"
)
bridge <- bridge |>
  dplyr::mutate(
    item_prod_code = suppressWarnings(as.integer(item_prod_code))
  ) |>
  dplyr::filter(!is.na(item_prod_code), mirca_name %in% mirca_names)

prod_to_cbs <- whep::items_prod_full |>
  dplyr::transmute(
    item_prod_code = suppressWarnings(as.integer(item_prod_code)),
    item_cbs_code = suppressWarnings(as.integer(item_cbs_code))
  ) |>
  dplyr::filter(!is.na(item_prod_code), !is.na(item_cbs_code)) |>
  dplyr::distinct()

class_lookup <- tibble::as_tibble(class_length) |>
  dplyr::select(mirca_name, season_months)

# Harvested area per FAO production item (all years), used to area-weight the
# collapse of several production items into one commodity-balance item so a
# dominant crop sets the code's cycle length rather than a tiny "nes" sibling
# (e.g. sugar beet, not "sugar crops nes"). Items with no area still contribute
# minimally via the +1 floor. NOTE: this couples the shipped CSV to the
# get_primary_production() pin snapshot at generation time; only the ~30
# multi-item codes are sensitive, and the effect on final ha-yr is second-order
# (season enters as a within-country relative weight, renormalized to a total).
prod_area <- whep::get_primary_production() |>
  dplyr::filter(unit == "ha", !is.na(value)) |>
  dplyr::summarise(
    prod_area = sum(value, na.rm = TRUE),
    .by = item_prod_code
  ) |>
  dplyr::mutate(item_prod_code = as.integer(item_prod_code))

mirca_season <- bridge |>
  dplyr::left_join(class_lookup, by = "mirca_name") |>
  dplyr::inner_join(prod_to_cbs, by = "item_prod_code") |>
  dplyr::left_join(prod_area, by = "item_prod_code") |>
  dplyr::mutate(w = dplyr::coalesce(prod_area, 0) + 1) |>
  dplyr::summarise(
    season_months = round(sum(season_months * w) / sum(w), 2),
    .by = item_cbs_code
  ) |>
  dplyr::filter(!is.na(season_months))

# Standalone primary-crop CBS codes the Monfreda-FAO-MIRCA bridge misses,
# because their bridge entry maps a processing/aggregate FAO item to an
# aggregate CBS code (e.g. coconut prod 249 -> CBS 2560), never reaching the
# standalone CBS code the harvested data uses (248). Fodder crops (2000-2003)
# are dropped entirely because their Monfreda bridge rows carry a blank FAO
# code. Assign each its MIRCA class length directly so it is not left to the
# median default downstream.
# Yams (2535) are mapped by the bridge to "Others annual" (4.66 mo), far short
# of their documented 8-11 month cycle (FAO); assign the long-cycle root/tuber
# length (MIRCA "Cassava" class, ~8 mo) instead of inventing a figure.
supplementary <- tibble::tribble(
  ~item_cbs_code, ~mirca_name,
  248L, "Others perennial", # Coconuts
  310L, "Others perennial", # Kapok fruit
  772L, "Others annual", # Linum (flax fibre)
  776L, "Others annual", # Hemp
  2000L, "Fodder grasses", # Fodder cereal/grasses
  2001L, "Fodder grasses", # Fodder legumes
  2002L, "Others annual", # Fodder roots and vegetables
  2003L, "Fodder grasses", # Fodder mix
  2535L, "Cassava", # Yams (long-cycle root/tuber, not a short annual)
  2665L, "Others perennial", # Sisal (perennial fibre; MIRCA labels it annual)
  2666L, "Others perennial" # Abaca (perennial fibre; MIRCA labels it annual)
) |>
  dplyr::left_join(class_lookup, by = "mirca_name") |>
  dplyr::transmute(item_cbs_code, season_months = round(season_months, 2))

mirca_season <- mirca_season |>
  dplyr::filter(!item_cbs_code %in% supplementary$item_cbs_code) |>
  dplyr::bind_rows(supplementary) |>
  dplyr::arrange(item_cbs_code)

readr::write_csv(
  mirca_season,
  here::here("inst", "extdata", "mirca_season.csv")
)
