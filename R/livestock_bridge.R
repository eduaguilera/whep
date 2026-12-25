#' Prepare production data for livestock emission calculations.
#'
#' @description
#' Bridge between `build_primary_production()` output and the
#' livestock emission functions. Maps species codes to names,
#' derives ISO3 codes from `polity_code`, extracts milk and meat yields,
#' and optionally expands herds into GLEAM cohorts.
#'
#' Any extra columns present in the input (e.g., `weight`,
#' `diet_quality`, `fat_percent`) are preserved and flow
#' through to the emission functions automatically.
#'
#' @param data A tibble from `build_primary_production()` with
#'   columns `item_cbs_code`, `unit`, `value`, and optionally
#'   `year`, `polity_code`, `live_anim_code`.
#' @param expand_cohorts Logical. If `TRUE`, distributes herds
#'   across GLEAM cohorts and production systems via
#'   `calculate_cohorts_systems()`. Default `FALSE`.
#' @param system_shares Optional dataframe with custom system
#'   shares. Passed to `calculate_cohorts_systems()`.
#' @param dressing_source Carcass dressing-percentage source used by
#'   `.meat_to_weight_gain()` when converting `t_head` meat yields to
#'   `weight_gain_kg_day`: `"legacy"` (default, keeps the five legacy
#'   species-level constants unchanged per Policy 18) or `"gleam_fao"`
#'   (reads sourced country/regional values from [get_carcass_dressing_pct()],
#'   combining GLEAM 3.0 Supplement S1 Table S.9.1 and FAO Technical
#'   Conversion Factors).
#' @inheritParams calculate_cohorts_systems
#'
#' @return A tibble with columns `species`, `heads`, `iso3`
#'   (if `polity_code` present), and optionally
#'   `milk_yield_kg_day`, `method_milk_yield`, `dressing_pct`,
#'   `weight_gain_kg_day`, `method_dressing_pct`, cohort
#'   columns, plus all extra columns from the input. Milk is read for every
#'   milked species FAOSTAT reports (cattle, buffalo, sheep, goats, camels),
#'   not only for an animal's designated product, and with `expand_cohorts =
#'   TRUE` it sits on the milked cohort only (see
#'   [calculate_cohorts_systems()]).
#' @export
#'
#' @examples
#' tibble::tibble(
#'   item_cbs_code = 961,
#'   unit = "heads",
#'   value = 5000,
#'   polity_code = "DEU-1990-2025"
#' ) |>
#'   prepare_livestock_emissions()
prepare_livestock_emissions <- function(
  data,
  expand_cohorts = FALSE,
  system_shares = NULL,
  method_cohorts = c("milk_animals", "uniform"),
  dressing_source = c("legacy", "gleam_fao")
) {
  method_cohorts <- rlang::arg_match(method_cohorts)
  dressing_source <- rlang::arg_match(dressing_source)
  .validate_production_input(data)
  .check_head_unit(data)
  data <- .as_livestock_tibble(data)
  had_polity <- rlang::has_name(data, "polity_code") ||
    rlang::has_name(data, "reporting_polity_code")
  legacy_area <- !had_polity &&
    rlang::has_name(data, "area_code") &&
    rlang::has_name(data, "year")
  if (had_polity || legacy_area) {
    data <- .ensure_polity_key(data)
  }

  animals <- animals_codes
  excluded <- .excluded_livestock_codes()

  heads_data <- .extract_heads_data(data, animals, excluded)

  # Extract production yields (milk, meat)
  yields <- .extract_production_yields(
    data,
    animals,
    dressing_source = dressing_source
  )

  if (!is.null(yields)) {
    heads_data <- .join_heads_yields(heads_data, yields)
  }

  if (
    rlang::has_name(heads_data, "polity_code") &&
      !rlang::has_name(heads_data, "iso3")
  ) {
    heads_data$iso3 <- .bridge_polity_iso3(heads_data$polity_code)
  }

  if (expand_cohorts) {
    heads_data <- heads_data |>
      calculate_cohorts_systems(
        system_shares = system_shares,
        method_cohorts = method_cohorts
      ) |>
      .drop_mature_weight_gain()
  }

  if (legacy_area && rlang::has_name(heads_data, "polity_code")) {
    heads_data$polity_code <- NULL
  }

  whep_carry_access(heads_data, data, system_shares)
}

#' Retrieve carcass dressing percentages by species and polity.
#'
#' @description
#' Unified accessor for carcass-to-live-weight ratios (`dressing_pct`,
#' expressed as a proportion in `(0, 1)`) across livestock species
#' (`whep#1937`). Under `source = "gleam_fao"` (default), it joins:
#' - **GLEAM 3.0 Supplement S1, Table S.9.1** ([gleam_dressing_percentages])
#'   for Cattle (Beef production-system cohort mean, matching
#'   `R/energy_co2_extension.R`), Buffaloes (three-cohort mean), Sheep, Goats,
#'   Pigs (country-specific industrial values for 32 Western European countries
#'   and regional industrial values elsewhere), and Chicken (Broilers).
#' - **FAO (2000) Technical Conversion Factors for Agricultural Commodities**
#'   (1992--1996 national annual averages,
#'   `inst/extdata/coefs/carcass_dressing_percentages.csv`) for Ducks, Geese,
#'   Turkeys, Rabbits, Camels, and Horses, with country-level rows where
#'   reported and global medians across reporting countries as fallback.
#' - **Explicit `NA`** (`dressing_source_scope = "unsourced"`) for species with
#'   no verified primary value in GLEAM 3.0 or FAO TCF: Asses, Mules,
#'   `Camelids, other` (llamas and alpacas, never borrowed from Camels), and
#'   `Rodents, other`.
#'
#' Resolution order for a `(species, polity_code)` query under `"gleam_fao"` is:
#' (1) exact country `polity_code` match, (2) same-ISO3 country match via
#' [polity_regions] for historical epochs of a reported country, (3) GLEAM
#' regional value via the polity's `gleam_region`, (4) global median across
#' reporting regions or countries, and (5) `NA` for unsourced species. Every
#' returned row records its resolution tier in `dressing_source_scope`.
#'
#' @param species Optional character vector of species names (e.g., `"Cattle"`,
#'   `"Pigs"`, `"Ducks"`, `"Camels"`, `"Camelids, other"`). Common WHEP aliases
#'   such as `"Buffalo"`, `"Swine"`, `"Cattle, non-dairy"`,
#'   `"Chickens, broilers"`, `"Rabbits and hares"`, `"Llamas"`, and `"Alpacas"`
#'   are normalized to canonical species keys. If `NULL` and `polity_code` is
#'   also `NULL`, returns the full reference catalog; if `NULL` while
#'   `polity_code` is supplied, resolves all 16 canonical species for each
#'   polity.
#' @param polity_code Optional character vector of canonical `polity_code`
#'   values (e.g., `"DEU-1990-2025"`, `"EGY-1979-2025"`, `"IRN-1828-2025"`).
#'   If `NULL` while `species` is supplied, resolves `"GLOBAL"` medians.
#' @param source Dressing-percentage source: `"gleam_fao"` (default, unified
#'   GLEAM 3.0 + FAO TCF table) or `"legacy"` (the five legacy species-level
#'   constants from `.meat_to_weight_gain()`).
#'
#' @return A tibble with columns `species`, `polity_code`, `gleam_region`,
#'   `dressing_pct` (proportion in `(0, 1)` or `NA_real_`),
#'   `dressing_source_scope` (`"country"`, `"gleam_region"`, `"global_median"`,
#'   `"legacy_species"`, or `"unsourced"`), `source`, `source_page_or_table`,
#'   `n_countries`, and `notes`.
#' @export
#'
#' @examples
#' get_carcass_dressing_pct(
#'   species = c("Cattle", "Pigs", "Ducks", "Camels", "Asses"),
#'   polity_code = c("DEU-1990-2025", "IRN-1828-2025")
#' )
get_carcass_dressing_pct <- function(
  species = NULL,
  polity_code = NULL,
  source = c("gleam_fao", "legacy")
) {
  source <- rlang::arg_match(source)
  if (!is.null(species) && !is.character(species)) {
    cli::cli_abort("{.arg species} must be a character vector or {.code NULL}.")
  }
  if (!is.null(polity_code) && !is.character(polity_code)) {
    cli::cli_abort(
      "{.arg polity_code} must be a character vector or {.code NULL}."
    )
  }
  if (is.null(species) && is.null(polity_code)) {
    if (identical(source, "legacy")) {
      return(.legacy_dressing_catalog())
    }
    return(.gleam_fao_dressing_catalog())
  }
  sp_req <- if (is.null(species)) .canonical_dressing_species() else species
  pol_req <- if (is.null(polity_code)) "GLOBAL" else polity_code
  grid <- tidyr::expand_grid(
    species = unique(sp_req),
    polity_code = unique(pol_req)
  )
  .resolve_dressing_pairs(grid$species, grid$polity_code, source = source)
}

# Private helpers ----

#' Take an exported livestock entry point's input onto the package's tibble
#' contract.
#'
#' `get_primary_production(years = ...)` returns a `data.table` --
#' `.filter_years()` converts -- and dplyr carries that class through every
#' verb, so the emission engines used to receive one. Two of them abort on it,
#' and on the class alone rather than on the data:
#' `.ensure_production_cols()` adds its optional columns with
#' `data[missing] <- NA_real_`, which `[<-.data.table` refuses, and
#' `ensure_columns()` requires a tibble by contract. Converting once, at each
#' exported boundary, is what AGENTS.md asks for -- `data.table` stays an
#' internal detail of private helpers (whep#1136).
#'
#' `as.data.frame()` first, and the attribute dropped afterwards, because
#' `as_tibble()` on a `data.table` carries its `.internal.selfref` pointer out
#' as an attribute; a frame that still has one compares unequal to a plain
#' tibble and can trigger data.table's shallow-copy warning downstream.
#' @noRd
.as_livestock_tibble <- function(data) {
  if (tibble::is_tibble(data) && is.null(attr(data, ".internal.selfref"))) {
    return(data)
  }
  out <- tibble::as_tibble(as.data.frame(data))
  attr(out, ".internal.selfref") <- NULL
  out
}

#' @noRd
.validate_production_input <- function(data) {
  required <- c("item_cbs_code", "unit", "value")
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    cli::cli_abort(
      "Missing required column{?s}: {.field {missing}}."
    )
  }
}

# Herds are selected by `unit == "heads"`. A production table in another unit
# vocabulary matches no row, and every emission engine downstream then receives
# no animals: enteric and manure CH4 and manure N2O come back as an empty frame,
# which a GHG extension distributes to nothing while every conservation check
# passes (whep#1034). So the label is asserted before the filter.
#' @noRd
.check_head_unit <- function(data) {
  check_labels_supplied(
    data,
    "unit",
    "heads",
    details = c(
      i = "Livestock numbers are read from the {.val heads} rows of
           {.fn get_primary_production}."
    )
  )
}

#' @noRd
.excluded_livestock_codes <- function() {
  # Rabbits, Rodents, Animals live nes, Bees, Game
  c(1140L, 1150L, 1171L, 1181L, 1190L)
}

#' @noRd
.extract_heads_data <- function(data, animals, excluded) {
  u_anim <- !duplicated(animals$item_cbs_code)
  sp_codes <- animals$item_cbs_code[u_anim]
  sp_names <- animals$item_cbs[u_anim]

  head_pos <- which(!is.na(data$unit) & data$unit == "heads")
  m_anim <- match(data$item_cbs_code[head_pos], sp_codes)
  in_anim <- !is.na(m_anim)
  anim_pos <- head_pos[in_anim]
  anim_m <- m_anim[in_anim]

  is_excl <- data$item_cbs_code[anim_pos] %in% excluded
  n_excl <- sum(is_excl)
  if (n_excl > 0L) {
    dropped_names <- unique(
      animals$item_cbs[animals$item_cbs_code %in% excluded]
    )
    cli::cli_inform(c(
      "i" = paste0(
        "Excluded {n_excl} row{?s} with no ",
        "IPCC emission factors: ",
        "{.val {dropped_names}}."
      )
    ))
  }

  keep_pos <- anim_pos[!is_excl]
  keep_m <- anim_m[!is_excl]
  out <- data[keep_pos, , drop = FALSE]
  if (rlang::has_name(out, "species")) {
    sp_map <- tibble::new_tibble(
      list(item_cbs_code = sp_codes, species = sp_names),
      nrow = length(sp_codes)
    )
    out <- dplyr::left_join(out, sp_map, by = "item_cbs_code")
  } else {
    out$species <- sp_names[keep_m]
  }
  val_idx <- match("value", names(out))
  names(out)[val_idx] <- "heads"
  out
}

#' @noRd
.join_heads_yields <- function(heads_data, yields) {
  join_keys <- .yield_join_keys(heads_data, yields)
  y_extra <- setdiff(names(yields), join_keys)
  if (length(y_extra) == 0L) {
    return(heads_data)
  }
  if (any(y_extra %in% names(heads_data))) {
    return(dplyr::left_join(heads_data, yields, by = join_keys))
  }
  if (nrow(heads_data) == 0L) {
    for (col in y_extra) {
      heads_data[[col]] <- yields[[col]][0L]
    }
    return(heads_data)
  }
  y_dt <- data.table::setDT(as.list(yields))
  data.table::setkeyv(y_dt, join_keys)
  if (anyDuplicated(y_dt, by = join_keys) > 0L) {
    return(dplyr::left_join(heads_data, yields, by = join_keys))
  }
  h_dt <- data.table::setDT(as.list(heads_data[join_keys]))
  matched <- y_dt[h_dt, on = join_keys]
  for (col in y_extra) {
    heads_data[[col]] <- matched[[col]]
  }
  heads_data
}

#' @noRd
.extract_production_yields <- function(
  data,
  animals,
  dressing_source = "legacy"
) {
  if (
    !rlang::has_name(data, "unit") ||
      !rlang::has_name(data, "live_anim_code")
  ) {
    return(NULL)
  }

  y_pos <- which(!is.na(data$unit) & data$unit == "t_head")
  if (length(y_pos) == 0L) {
    return(NULL)
  }

  keep_cols <- intersect(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "live_anim_code",
      "item_prod_code",
      "value"
    ),
    names(data)
  )
  yield_rows <- data[y_pos, keep_cols, drop = FALSE]
  product_map <- .yield_product_map(animals)

  tagged <- .tag_yields_to_animal_product(yield_rows, product_map)
  .check_yields_tagged(tagged)

  if (is.null(tagged) || nrow(tagged) == 0L) {
    return(NULL)
  }

  id_cols <- intersect(c("year", "polity_code"), names(tagged))
  is_milk <- !is.na(tagged$Liv_prod_cat) & tagged$Liv_prod_cat == "Milk"
  is_meat <- !is.na(tagged$Liv_prod_cat) & tagged$Liv_prod_cat != "Milk"

  # Milk yields. `t_head` is the reported milk over the animal's whole stock
  # (`fu` in `.compute_yields()`), so it is a per-head yield of the herd row it
  # joins to, whatever share of that herd is actually milked.
  milk_pos <- which(is_milk)
  n_milk <- length(milk_pos)
  milk_list <- lapply(id_cols, function(col) tagged[[col]][milk_pos])
  names(milk_list) <- id_cols
  milk_list$item_cbs_code <- as.integer(tagged$live_anim_code[milk_pos])
  milk_list$milk_yield_kg_day <- tagged$value[milk_pos] * 1000 / 365
  milk_list$method_milk_yield <- rep("whole_herd", n_milk)
  milk_yields <- tibble::new_tibble(milk_list, nrow = n_milk)

  # Meat/egg yields: convert carcass weight per head to daily live-weight gain
  # for the energy model's ne_growth term using either legacy species constants
  # (default per Policy 18) or sourced GLEAM 3.0 + FAO TCF dressing shares.
  meat_pos <- which(is_meat)
  n_meat <- length(meat_pos)
  meat_list <- lapply(id_cols, function(col) tagged[[col]][meat_pos])
  names(meat_list) <- id_cols
  meat_list$item_cbs_code <- as.integer(tagged$live_anim_code[meat_pos])
  meat_list$meat_yield_t_head <- tagged$value[meat_pos]
  meat_yields_raw <- tibble::new_tibble(meat_list, nrow = n_meat)
  meat_yields <- .meat_to_weight_gain(
    meat_yields_raw,
    animals,
    dressing_source = dressing_source
  )

  if (n_milk > 0L && nrow(meat_yields) > 0L) {
    jcols <- intersect(names(milk_yields), names(meat_yields))
    m_dt <- data.table::setDT(as.list(milk_yields))
    mt_dt <- data.table::setDT(as.list(meat_yields))
    merged <- merge(m_dt, mt_dt, by = jcols, all = TRUE, sort = FALSE)
    data.table::setDF(merged)
    attr(merged, ".internal.selfref") <- NULL
    yields <- tibble::new_tibble(merged, nrow = nrow(merged))
  } else if (n_milk > 0L) {
    yields <- milk_yields
  } else {
    yields <- meat_yields
  }

  if (nrow(yields) == 0L) {
    return(NULL)
  }
  yields
}

# Yield rows were supplied (the caller only gets here with `t_head` rows that
# carry a `live_anim_code`), so a tagging that matches none of them is a key
# that moved -- a product code in another vocabulary or type -- not an absent
# yield. Unguarded, `.extract_production_yields()` returns NULL, no milk yield
# or weight gain is joined, and `estimate_energy_demand()` silently gives every
# country its species' global `livestock_production_defaults` yield instead of
# the realised one (whep#1034). Measured on the 2010 primary production: 1,342
# of 4,584 `t_head` rows tag, the rest being non-designated co-products, so a
# partial match is the normal state and only a match of none is refused.
.check_yields_tagged <- function(tagged) {
  check_inputs_supplied(
    tibble::tibble(tagged_yield_rows = nrow(tagged)),
    c(designated_product_yield = "tagged_yield_rows"),
    details = c(
      i = "No {.val t_head} row matches an animal's designated product
           ({.field Item_Code_product} in {.code animals_codes}) on
           {.field live_anim_code} and {.field item_prod_code}."
    )
  )
}

# The meat-derived `weight_gain_kg_day` is the growth rate of an animal raised
# to slaughter weight, joined per species before the herd is split into
# cohorts. Every cohort inherited it, so breeding cows and bulls grew about
# 0.5 kg/day for life (whep#1440). IPCC 2019 Vol 4 Ch 10 p. 10.18: "Mature
# animals are generally assumed to have no net weight gain or loss over an
# entire year", so a mature cohort's gain is set to that zero here, and the
# growing cohorts keep the realised rate.
.drop_mature_weight_gain <- function(data) {
  if (!rlang::has_name(data, "weight_gain_kg_day")) {
    return(data)
  }
  stages <- .cohort_life_stages()
  mature <- stages$cohort[.is_mature_stage(stages$cohort_life_stage)]
  is_mat <- data$cohort %in% mature
  if (any(is_mat)) {
    data$weight_gain_kg_day[is_mat] <- 0
  }
  data
}

# Convert `meat_yield_t_head` (FAOSTAT carcass weight per head, tonnes) to
# `weight_gain_kg_day` (average daily live-weight gain over the fattening
# period). The five legacy dressing fractions (0.55, 0.55, 0.45, 0.45, 0.75)
# and fattening-period / birth-weight parameters are unsourced WHEP legacy
# assumptions; an earlier comment mis-cited IPCC 2019 Vol 4 Ch 10 Table 10.1,
# which lists livestock categories rather than carcass shares (whep#1937).
#
# Under `dressing_source = "legacy"` (default per Policy 18), those legacy
# dressing fractions are retained unchanged so published weight gains do not
# move. Under `dressing_source = "gleam_fao"`, dressing shares are read from
# `get_carcass_dressing_pct()` (GLEAM 3.0 Supplement S1 Table S.9.1 and FAO
# 2000 Technical Conversion Factors). Species without verified fattening
# parameters keep `weight_gain_kg_day = NA_real_` rather than inventing
# fattening periods or borrowing cattle values (whep#1034).
.meat_to_weight_gain <- function(
  meat_yields_raw,
  animals,
  dressing_source = c("legacy", "gleam_fao")
) {
  dressing_source <- rlang::arg_match(dressing_source)
  n <- nrow(meat_yields_raw)
  keep_id <- intersect(
    c("year", "polity_code", "reporting_polity_code"),
    names(meat_yields_raw)
  )
  out_list <- lapply(keep_id, function(col) meat_yields_raw[[col]])
  names(out_list) <- keep_id
  out_list$item_cbs_code <- meat_yields_raw$item_cbs_code

  if (n == 0L) {
    out_list$dressing_pct <- double()
    out_list$weight_gain_kg_day <- double()
    out_list$method_dressing_pct <- character()
    return(tibble::new_tibble(out_list, nrow = 0L))
  }

  fat_sp <- c("Cattle", "Buffalo", "Sheep", "Goats", "Swine")
  fat_days <- c(547.5, 547.5, 365.0, 365.0, 183.0)
  fat_bw <- c(40, 40, 4, 3, 1.5)

  a_code <- as.integer(animals$item_cbs_code)
  u_anim <- !duplicated(a_code)
  sk_code <- a_code[u_anim]
  sk_cbs <- as.character(animals$item_cbs[u_anim])
  sk_gen <- .get_general_species(sk_cbs)
  sk_fat_i <- match(sk_gen, fat_sp)
  sk_days <- fat_days[sk_fat_i]
  sk_bw <- fat_bw[sk_fat_i]

  m_sk <- match(as.integer(meat_yields_raw$item_cbs_code), sk_code)
  f_days <- sk_days[m_sk]
  b_wt <- sk_bw[m_sk]

  pol_vec <- if (rlang::has_name(meat_yields_raw, "polity_code")) {
    meat_yields_raw$polity_code
  } else if (rlang::has_name(meat_yields_raw, "reporting_polity_code")) {
    meat_yields_raw$reporting_polity_code
  } else {
    NULL
  }
  sk_sp <- .dressing_species_key(sk_cbs)
  if (identical(dressing_source, "legacy")) {
    leg <- .legacy_dressing_catalog()
    sk_m <- match(sk_sp, leg$species)
    sk_dpct <- leg$dressing_pct[sk_m]
    sk_mlbl <- rep("unsourced", length(sk_sp))
    sk_mlbl[!is.na(sk_m)] <- "legacy"
    d_pct <- rep(NA_real_, n)
    m_lbl <- rep("unsourced", n)
    ok_sk <- !is.na(m_sk)
    if (any(ok_sk)) {
      d_pct[ok_sk] <- sk_dpct[m_sk[ok_sk]]
      m_lbl[ok_sk] <- sk_mlbl[m_sk[ok_sk]]
    }
  } else {
    dr <- .resolve_dressing_meat(sk_sp[m_sk], pol_vec)
    d_pct <- dr$dressing_pct
    m_lbl <- dr$method_dressing_pct
  }

  lw <- meat_yields_raw$meat_yield_t_head * 1000 / d_pct
  ok_wg <- !is.na(d_pct) & !is.na(f_days) & !is.na(lw) & lw > b_wt
  wg <- rep(NA_real_, n)
  if (any(ok_wg)) {
    wg[ok_wg] <- (lw[ok_wg] - b_wt[ok_wg]) / f_days[ok_wg]
  }

  out_list$dressing_pct <- d_pct
  out_list$weight_gain_kg_day <- wg
  out_list$method_dressing_pct <- m_lbl
  tibble::new_tibble(out_list, nrow = n)
}

#' @noRd
.resolve_dressing_meat <- function(sp_key, pol_vec) {
  n <- length(sp_key)
  if (is.null(pol_vec)) {
    pol_u <- "GLOBAL"
    pol_i <- rep(1L, n)
  } else {
    pol_raw <- as.character(pol_vec)
    pu_raw <- unique(pol_raw)
    pu_clean <- pu_raw
    pu_clean[is.na(pu_clean) | pu_clean == ""] <- "GLOBAL"
    pol_u <- unique(pu_clean)
    pol_i <- match(pu_clean, pol_u)[match(pol_raw, pu_raw)]
  }
  sp_u <- unique(sp_key)
  sp_i <- match(sp_key, sp_u)
  n_sp <- length(sp_u)
  if (as.double(length(pol_u)) * as.double(n_sp) <= 1e7) {
    pair_key <- (pol_i - 1L) * n_sp + sp_i
  } else {
    pair_key <- paste(sp_u[sp_i], pol_u[pol_i], sep = "\r")
  }
  u_pair <- unique(pair_key)
  first_i <- match(u_pair, pair_key)
  back_i <- match(pair_key, u_pair)
  u_res <- .resolve_unique_dressing(sp_u[sp_i[first_i]], pol_u[pol_i[first_i]])
  u_lbl <- .dressing_method_label(u_res, "gleam_fao")
  list(
    dressing_pct = u_res$dressing_pct[back_i],
    method_dressing_pct = u_lbl[back_i]
  )
}

# The products whose `t_head` yield feeds the energy balance: each animal's
# designated product in `animals_codes`, plus the raw milk of the animals
# designated to something else (sheep and goats to their meat) or to nothing
# (buffalo, camels), and buffalo meat. Without these, their milk rows were never
# read, `.join_production_defaults()` coalesced the missing yield to 0, and
# every milking ewe, doe and buffalo cow got no lactation energy (whep#1472).
# Codes are FAOSTAT QCL items, as `items_prim` names them: 951 "Raw milk of
# buffalo", 982 "Raw milk of sheep", 1020 "Raw milk of goats", 1130 "Raw milk of
# camel", 947 "Meat of buffalo, fresh or chilled" (the same buffalo meat code
# `.slaughter_map()` in build_production.R supplements). Each animal has at
# most one milk and one meat product here, so the yield join cannot fan out.
.yield_product_map <- function(animals) {
  keep <- !is.na(animals$Item_Code_product)
  d_cbs <- animals$item_cbs_code[keep]
  d_prod <- animals$Item_Code_product[keep]
  d_cat <- animals$Liv_prod_cat[keep]
  u <- !duplicated(paste(d_cbs, d_prod, d_cat, sep = "\r"))
  cbs_all <- c(as.numeric(d_cbs[u]), 946, 976, 1016, 1126, 946)
  prod_all <- c(as.numeric(d_prod[u]), 951, 982, 1020, 1130, 947)
  cat_all <- c(
    as.character(d_cat[u]),
    "Milk",
    "Milk",
    "Milk",
    "Milk",
    "Buffalo meat"
  )
  des_all <- c(rep(TRUE, sum(u)), rep(FALSE, 5L))
  tibble::new_tibble(
    list(
      item_cbs_code = cbs_all,
      Item_Code_product = prod_all,
      Liv_prod_cat = cat_all,
      designated = des_all
    ),
    nrow = length(cbs_all)
  )
}

# Tag each t_head yield row with the producing animal's product category,
# matching on the animal's DESIGNATED product (`Item_Code_product`), not just on
# `live_anim_code`. Without an `item_prod_code` a yield row cannot say which
# product it is, so only the designated product is matched: a sheep row would
# otherwise be tagged both milk and meat.
.tag_yields_to_animal_product <- function(yield_rows, product_map) {
  y_anim <- yield_rows$live_anim_code
  if (!rlang::has_name(yield_rows, "item_prod_code")) {
    pm <- product_map[product_map$designated, , drop = FALSE]
    if (anyDuplicated(pm$item_cbs_code) == 0L) {
      m <- if (is.numeric(y_anim)) {
        match(as.double(y_anim), as.double(pm$item_cbs_code))
      } else {
        match(as.character(y_anim), as.character(pm$item_cbs_code))
      }
      hit <- which(!is.na(m))
      out <- yield_rows[hit, , drop = FALSE]
      out$Liv_prod_cat <- pm$Liv_prod_cat[m[hit]]
      return(out)
    }
    yield_rows$live_anim_code <- as.character(y_anim)
    anim_lookup <- tibble::new_tibble(
      list(
        live_anim_code = as.character(pm$item_cbs_code),
        Liv_prod_cat = pm$Liv_prod_cat
      ),
      nrow = nrow(pm)
    )
    return(dplyr::inner_join(yield_rows, anim_lookup, by = "live_anim_code"))
  }

  pm_a <- product_map$item_cbs_code
  pm_p <- product_map$Item_Code_product
  if (anyDuplicated(paste(pm_a, pm_p, sep = "\r")) == 0L) {
    u_a <- unique(pm_a)
    u_p <- unique(pm_p)
    n_a <- length(u_a)
    cat_mat <- rep(NA_integer_, n_a * length(u_p))
    pm_ai <- match(pm_a, u_a)
    pm_pi <- match(pm_p, u_p)
    cat_mat[(pm_pi - 1L) * n_a + pm_ai] <- seq_len(nrow(product_map))

    y_prod <- yield_rows$item_prod_code
    a_i <- if (is.numeric(y_anim)) {
      match(as.double(y_anim), as.double(u_a))
    } else {
      match(as.character(y_anim), as.character(u_a))
    }
    p_i <- if (is.numeric(y_prod)) {
      match(as.double(y_prod), as.double(u_p))
    } else {
      match(as.character(y_prod), as.character(u_p))
    }
    ok <- !is.na(a_i) & !is.na(p_i)
    cat_idx <- rep(NA_integer_, nrow(yield_rows))
    if (any(ok)) {
      oi <- which(ok)
      cat_idx[oi] <- cat_mat[(p_i[oi] - 1L) * n_a + a_i[oi]]
    }
    hit <- which(!is.na(cat_idx))
    out <- yield_rows[hit, , drop = FALSE]
    out$Liv_prod_cat <- product_map$Liv_prod_cat[cat_idx[hit]]
    return(out)
  }

  yield_rows$live_anim_code <- as.character(y_anim)
  yield_rows$item_prod_code <- as.character(yield_rows$item_prod_code)
  product_lookup <- tibble::new_tibble(
    list(
      live_anim_code = as.character(pm_a),
      item_prod_code = as.character(pm_p),
      Liv_prod_cat = product_map$Liv_prod_cat
    ),
    nrow = nrow(product_map)
  )
  dplyr::inner_join(
    yield_rows,
    product_lookup,
    by = c("live_anim_code", "item_prod_code")
  )
}

#' @noRd
.bridge_polity_iso3 <- function(polity_codes) {
  pc <- as.character(polity_codes)
  if (length(pc) == 0L) {
    return(character())
  }
  u <- unique(pc)
  pr <- whep::polity_regions
  idx <- match(u, pr$polity_code)
  res_u <- as.character(pr$iso3c[idx])
  miss <- is.na(idx) & !is.na(u)
  if (any(miss)) {
    res_u[miss] <- as.character(.polity_iso3_vec(u[miss]))
  }
  res_u[match(pc, u)]
}

#' @noRd
.yield_join_keys <- function(heads_data, yields) {
  intersect(
    c("year", "polity_code", "item_cbs_code"),
    intersect(names(heads_data), names(yields))
  )
}

# Carcass dressing-percentage catalog and lookup helpers ----

.dressing_cache <- new.env(parent = emptyenv())

#' @noRd
.canonical_dressing_species <- function() {
  c(
    "Cattle",
    "Buffaloes",
    "Sheep",
    "Goats",
    "Pigs",
    "Chicken",
    "Ducks",
    "Geese",
    "Turkeys",
    "Rabbits",
    "Camels",
    "Horses",
    "Asses",
    "Mules",
    "Camelids, other",
    "Rodents, other"
  )
}

#' @noRd
.dressing_region_abbrev <- function() {
  c(
    "NA" = "North America",
    "RUS" = "Russian Federation",
    "WE" = "Western Europe",
    "EE" = "Eastern Europe",
    "NENA" = "West Asia & Northern Africa",
    "ESEA" = "East Asia",
    "OCE" = "Oceania",
    "SA" = "South Asia",
    "LAC" = "Central & South America",
    "SSA" = "Sub-Saharan Africa"
  )
}

#' Normalize species names onto the dressing-percentage catalog vocabulary.
#'
#' Keeps minor poultry (`Ducks`, `Geese`, `Turkeys`, `Chicken`) distinct and
#' keeps `Camelids, other` (llamas/alpacas) distinct from `Camels`, so an
#' unsourced species never borrows a sibling species' dressing share.
#' @noRd
.dressing_species_key <- function(species) {
  if (length(species) == 0L) {
    return(character())
  }
  sc <- as.character(species)
  u_raw <- unique(sc)
  u <- stringr::str_trim(u_raw)
  mapped <- dplyr::case_when(
    is.na(u) ~ NA_character_,
    stringr::str_detect(u, "(?i)\\bcattle\\b") ~ "Cattle",
    stringr::str_detect(u, "(?i)\\bbuffalo(e?s)?\\b") ~ "Buffaloes",
    stringr::str_detect(u, "(?i)\\bsheep\\b") ~ "Sheep",
    stringr::str_detect(u, "(?i)\\bgoats?\\b") ~ "Goats",
    stringr::str_detect(u, "(?i)\\b(pigs?|pigmeat|swine|hogs?)\\b") ~ "Pigs",
    stringr::str_detect(
      u,
      "(?i)\\b(chickens?|broilers?|layers?|hens?)\\b"
    ) ~ "Chicken",
    stringr::str_detect(u, "(?i)\\bducks?\\b") ~ "Ducks",
    stringr::str_detect(u, "(?i)\\b(geese|goose)\\b") ~ "Geese",
    stringr::str_detect(u, "(?i)\\bturkeys?\\b") ~ "Turkeys",
    stringr::str_detect(u, "(?i)\\b(rabbits?|hares?)\\b") ~ "Rabbits",
    stringr::str_detect(
      u,
      "(?i)\\b(camelids?(_other)?|llamas?|alpacas?)\\b"
    ) ~ "Camelids, other",
    stringr::str_detect(u, "(?i)\\bcamels?\\b") ~ "Camels",
    stringr::str_detect(u, "(?i)\\bhorses?\\b") ~ "Horses",
    stringr::str_detect(u, "(?i)\\bmules?\\b") &
      !stringr::str_detect(u, "(?i)\\b(ass(es)?|donkeys?)\\b") ~ "Mules",
    stringr::str_detect(u, "(?i)\\b(ass(es)?|donkeys?)\\b") &
      !stringr::str_detect(u, "(?i)\\bmules?\\b") ~ "Asses",
    stringr::str_detect(u, "(?i)\\brodents?\\b") ~ "Rodents, other",
    .default = u
  )
  mapped[match(sc, u_raw)]
}

#' @noRd
.legacy_dressing_catalog <- function() {
  src <- paste0(
    "WHEP legacy hardcoded defaults (unsourced; previously mis-cited ",
    "as IPCC 2019 Table 10.1)"
  )
  note <- paste0(
    "Legacy species-level constant retained as default under Policy 18 ",
    "(whep#1937)."
  )
  tibble::tribble(
    ~species,    ~dressing_pct,
    "Cattle",    0.55,
    "Buffaloes", 0.55,
    "Sheep",     0.45,
    "Goats",     0.45,
    "Pigs",      0.75
  ) |>
    dplyr::mutate(
      polity_code = "GLOBAL",
      gleam_region = NA_character_,
      dressing_source_scope = "legacy_species",
      source = src,
      source_page_or_table = "R/livestock_bridge.R",
      n_countries = NA_integer_,
      notes = note
    ) |>
    dplyr::select(
      "species",
      "polity_code",
      "gleam_region",
      "dressing_pct",
      "dressing_source_scope",
      "source",
      "source_page_or_table",
      "n_countries",
      "notes"
    )
}

#' @noRd
.gleam_dressing_catalog <- function() {
  gleam_src <- "FAO (2022) GLEAM 3.0 Supplement S1"
  abbrev <- .dressing_region_abbrev()
  gdp <- whep::gleam_dressing_percentages |>
    dplyr::mutate(
      reg = dplyr::coalesce(
        unname(abbrev[.data$gleam_region]),
        .data$gleam_region
      )
    )

  # Country-specific industrial pig values (32 non-NA WE countries; Monaco NA).
  country_raw <- gdp |>
    dplyr::filter(!is.na(.data$country), !is.na(.data$dressing_percent))
  norm_country <- sub("^U\\.K\\.", "United Kingdom", country_raw$country)
  ggh <- whep::gleam_geographic_hierarchy
  m_ggh <- match(country_raw$country, ggh$country)
  miss_ggh <- is.na(m_ggh)
  if (any(miss_ggh)) {
    m_ggh[miss_ggh] <- match(norm_country[miss_ggh], ggh$country)
  }
  pol_country <- as.character(ggh$reporting_polity_code[m_ggh])
  miss_pol <- is.na(pol_country)
  if (any(miss_pol)) {
    pr <- whep::polity_regions
    pr_cnt <- table(pr$polity_name)
    uniq_names <- names(pr_cnt)[pr_cnt == 1L]
    pr_u <- pr[pr$polity_name %in% uniq_names, , drop = FALSE]
    m_pr <- match(norm_country[miss_pol], pr_u$polity_name)
    pol_country[miss_pol] <- as.character(pr_u$polity_code[m_pr])
    miss_pol <- is.na(pol_country)
  }
  if (any(miss_pol)) {
    pol_country[miss_pol] <- suppressWarnings(resolve_polity_label(
      norm_country[miss_pol],
      year = 2020L
    ))
    miss_pol <- is.na(pol_country)
  }
  if (any(miss_pol)) {
    pol_country[miss_pol] <- suppressWarnings(
      resolve_polity_label(
        norm_country[miss_pol],
        source = "faostat",
        year = 2020L
      )
    )
  }
  country_rows <- country_raw |>
    dplyr::transmute(
      species = "Pigs",
      polity_code = pol_country,
      gleam_region = .data$reg,
      dressing_pct = .data$dressing_percent / 100,
      dressing_source_scope = "country",
      source = gleam_src,
      source_page_or_table = "Table S.9.1",
      n_countries = 1L,
      notes = paste0(
        "Country-specific industrial pig value: ",
        .data$country,
        "."
      )
    ) |>
    dplyr::filter(!is.na(.data$polity_code))

  # Regional rows: Beef cohorts mean for Cattle, 3-cohort mean for Buffaloes,
  # direct regional values for Sheep, Goats, Chicken (Broilers), and Pigs
  # (Industrial; WE regional fallback is median of the 32 WE country values).
  reg_non_pig <- gdp |>
    dplyr::filter(
      is.na(.data$country),
      (.data$species == "Cattle" & .data$production_system == "Beef") |
        .data$species %in% c("Buffaloes", "Sheep", "Goats") |
        (.data$species == "Chicken" & .data$production_system == "Broilers")
    ) |>
    dplyr::summarise(
      dressing_pct = mean(.data$dressing_percent, na.rm = TRUE) / 100,
      .by = c("species", "reg")
    )
  reg_pig_other <- gdp |>
    dplyr::filter(
      is.na(.data$country),
      .data$species == "Pigs",
      .data$production_system == "Industrial",
      !is.na(.data$dressing_percent)
    ) |>
    dplyr::transmute(
      species = "Pigs",
      reg = .data$reg,
      dressing_pct = .data$dressing_percent / 100
    )
  reg_pig_we <- tibble::tibble(
    species = "Pigs",
    reg = "Western Europe",
    dressing_pct = stats::median(country_rows$dressing_pct)
  )
  regional_rows <- dplyr::bind_rows(reg_non_pig, reg_pig_other, reg_pig_we) |>
    dplyr::transmute(
      species = .data$species,
      polity_code = NA_character_,
      gleam_region = .data$reg,
      dressing_pct = .data$dressing_pct,
      dressing_source_scope = "gleam_region",
      source = gleam_src,
      source_page_or_table = "Table S.9.1",
      n_countries = NA_integer_,
      notes = dplyr::case_when(
        .data$species == "Cattle" ~
          "Mean of GLEAM 3.0 Beef cattle cohorts in region.",
        .data$species == "Buffaloes" ~
          "Mean of GLEAM 3.0 buffalo cohorts in region.",
        .data$species == "Chicken" ~
          "GLEAM 3.0 broiler chicken value in region.",
        .data$species == "Pigs" & .data$reg == "Western Europe" ~
          "Median of 32 Western European industrial pig countries in Table S.9.1.",
        .data$species == "Pigs" ~
          "GLEAM 3.0 industrial pig value in region.",
        .default = "GLEAM 3.0 regional value."
      )
    )

  global_rows <- regional_rows |>
    dplyr::summarise(
      dressing_pct = stats::median(.data$dressing_pct),
      .by = "species"
    ) |>
    dplyr::mutate(
      polity_code = "GLOBAL",
      gleam_region = NA_character_,
      dressing_source_scope = "global_median",
      source = gleam_src,
      source_page_or_table = "Table S.9.1",
      n_countries = NA_integer_,
      notes = "Median across the 10 GLEAM 3.0 regions."
    ) |>
    dplyr::select(dplyr::all_of(names(regional_rows)))

  dplyr::bind_rows(global_rows, regional_rows, country_rows)
}

#' @noRd
.tcf_dressing_catalog <- function() {
  whep_coef_table("carcass_dressing_percentages") |>
    dplyr::mutate(
      gleam_region = NA_character_,
      dressing_source_scope = dplyr::case_when(
        is.na(.data$dressing_pct) ~ "unsourced",
        .data$polity_code == "GLOBAL" ~ "global_median",
        .default = "country"
      ),
      n_countries = as.integer(.data$n_countries)
    ) |>
    dplyr::select(
      "species",
      "polity_code",
      "gleam_region",
      "dressing_pct",
      "dressing_source_scope",
      "source",
      "source_page_or_table",
      "n_countries",
      "notes"
    )
}

#' @noRd
.gleam_fao_dressing_catalog <- function() {
  cached <- .dressing_cache[["gleam_fao"]]
  if (!is.null(cached)) {
    return(cached)
  }
  out <- dplyr::bind_rows(
    .gleam_dressing_catalog(),
    .tcf_dressing_catalog()
  )
  .dressing_cache[["gleam_fao"]] <- out
  out
}

#' @noRd
.gleam_fao_dressing_index <- function() {
  cached <- .dressing_cache[["gleam_fao_idx"]]
  if (!is.null(cached)) {
    return(cached)
  }
  cat_tbl <- .gleam_fao_dressing_catalog()
  c_tbl <- cat_tbl[cat_tbl$dressing_source_scope == "country", , drop = FALSE]
  c_iso3 <- .bridge_polity_iso3(c_tbl$polity_code)
  has_iso <- !is.na(c_iso3)
  c_iso <- c_tbl[has_iso, , drop = FALSE]
  r_tbl <- cat_tbl[
    cat_tbl$dressing_source_scope == "gleam_region",
    ,
    drop = FALSE
  ]
  g_tbl <- cat_tbl[cat_tbl$polity_code == "GLOBAL", , drop = FALSE]

  idx_obj <- list(
    country_tbl = c_tbl,
    c_key_pol = paste(c_tbl$species, c_tbl$polity_code, sep = "\r"),
    c_iso_tbl = c_iso,
    c_key_iso = paste(c_iso$species, c_iso3[has_iso], sep = "\r"),
    region_tbl = r_tbl,
    r_key = paste(r_tbl$species, r_tbl$gleam_region, sep = "\r"),
    global_tbl = g_tbl
  )
  .dressing_cache[["gleam_fao_idx"]] <- idx_obj
  idx_obj
}

#' @noRd
.dressing_empty_result <- function() {
  tibble::tibble(
    species = character(),
    polity_code = character(),
    gleam_region = character(),
    dressing_pct = numeric(),
    dressing_source_scope = character(),
    source = character(),
    source_page_or_table = character(),
    n_countries = integer(),
    notes = character()
  )
}

#' @noRd
.resolve_dressing_pairs <- function(species_vec, polity_vec, source) {
  n <- length(species_vec)
  if (n == 0L) {
    return(.dressing_empty_result())
  }
  sp_key <- .dressing_species_key(species_vec)
  pol_req <- as.character(polity_vec)
  pol_req[is.na(pol_req) | pol_req == ""] <- "GLOBAL"

  if (identical(source, "legacy")) {
    leg <- .legacy_dressing_catalog()
    idx <- match(sp_key, leg$species)
    hit <- !is.na(idx)
    d_pct <- rep(NA_real_, n)
    scope <- rep("unsourced", n)
    src_v <- rep("none", n)
    pg_v <- rep("none", n)
    nc_v <- rep(0L, n)
    note_v <- rep("No legacy dressing fraction defined for this species.", n)
    if (any(hit)) {
      hi <- which(hit)
      m_hi <- idx[hi]
      d_pct[hi] <- leg$dressing_pct[m_hi]
      scope[hi] <- "legacy_species"
      src_v[hi] <- leg$source[m_hi]
      pg_v[hi] <- leg$source_page_or_table[m_hi]
      nc_v[hi] <- NA_integer_
      note_v[hi] <- leg$notes[m_hi]
    }
    return(tibble::new_tibble(
      list(
        species = sp_key,
        polity_code = pol_req,
        gleam_region = rep(NA_character_, n),
        dressing_pct = d_pct,
        dressing_source_scope = scope,
        source = src_v,
        source_page_or_table = pg_v,
        n_countries = nc_v,
        notes = note_v
      ),
      nrow = n
    ))
  }

  sp_u <- unique(sp_key)
  pol_u <- unique(pol_req)
  n_sp <- length(sp_u)
  if (as.double(length(pol_u)) * as.double(n_sp) <= 1e7) {
    pair_key <- (match(pol_req, pol_u) - 1L) * n_sp + match(sp_key, sp_u)
  } else {
    pair_key <- paste(sp_key, pol_req, sep = "\r")
  }
  u_pair <- unique(pair_key)
  nu <- length(u_pair)
  if (nu < n) {
    first_i <- match(u_pair, pair_key)
    back_i <- match(pair_key, u_pair)
    u_sp <- sp_key[first_i]
    u_pol <- pol_req[first_i]
  } else {
    back_i <- NULL
    u_sp <- sp_key
    u_pol <- pol_req
  }

  res <- .resolve_unique_dressing(u_sp, u_pol)
  if (!is.null(back_i)) {
    return(tibble::new_tibble(
      list(
        species = sp_key,
        polity_code = pol_req,
        gleam_region = res$gleam_region[back_i],
        dressing_pct = res$dressing_pct[back_i],
        dressing_source_scope = res$dressing_source_scope[back_i],
        source = res$source[back_i],
        source_page_or_table = res$source_page_or_table[back_i],
        n_countries = res$n_countries[back_i],
        notes = res$notes[back_i]
      ),
      nrow = n
    ))
  }
  tibble::new_tibble(
    list(
      species = sp_key,
      polity_code = pol_req,
      gleam_region = res$gleam_region,
      dressing_pct = res$dressing_pct,
      dressing_source_scope = res$dressing_source_scope,
      source = res$source,
      source_page_or_table = res$source_page_or_table,
      n_countries = res$n_countries,
      notes = res$notes
    ),
    nrow = n
  )
}

#' @noRd
.resolve_unique_dressing <- function(sp_key, pol_req) {
  nu <- length(sp_key)
  idx <- .gleam_fao_dressing_index()
  unsourced_note <- paste0(
    "No verified primary source found in FAO TCF (1992-1996) ",
    "or GLEAM 3.0 Supplement S1."
  )
  out <- list(
    gleam_region = rep(NA_character_, nu),
    dressing_pct = rep(NA_real_, nu),
    dressing_source_scope = rep("unsourced", nu),
    source = rep("none", nu),
    source_page_or_table = rep("none", nu),
    n_countries = rep(0L, nu),
    notes = rep(unsourced_note, nu)
  )
  resolved <- logical(nu)

  # 1. Exact country polity_code match.
  not_global <- pol_req != "GLOBAL"
  m_exact <- match(paste(sp_key, pol_req, sep = "\r"), idx$c_key_pol)
  hit1 <- not_global & !is.na(m_exact)
  if (any(hit1)) {
    hi <- which(hit1)
    out <- .fill_dressing_vecs(out, hi, idx$country_tbl, m_exact[hi])
    resolved[hi] <- TRUE
  }

  # 2. Same-ISO3 country match for historical epochs of a reported country.
  rem2 <- !resolved & not_global
  if (any(rem2)) {
    r2 <- which(rem2)
    req_iso3 <- .bridge_polity_iso3(pol_req[r2])
    m_iso <- match(paste(sp_key[r2], req_iso3, sep = "\r"), idx$c_key_iso)
    sub_hit <- !is.na(req_iso3) & !is.na(m_iso)
    if (any(sub_hit)) {
      hi <- r2[sub_hit]
      out <- .fill_dressing_vecs(out, hi, idx$c_iso_tbl, m_iso[sub_hit])
      resolved[hi] <- TRUE
    }
  }

  # 3. GLEAM regional match via polity_regions / overrides.
  rem3 <- !resolved & not_global
  if (any(rem3)) {
    r3 <- which(rem3)
    req_reg <- .gleam_region_for_polity(pol_req[r3])
    m_reg <- match(paste(sp_key[r3], req_reg, sep = "\r"), idx$r_key)
    sub_hit <- !is.na(req_reg) & !is.na(m_reg)
    if (any(sub_hit)) {
      hi <- r3[sub_hit]
      out <- .fill_dressing_vecs(out, hi, idx$region_tbl, m_reg[sub_hit])
      resolved[hi] <- TRUE
    }
  }

  # 4. Global median or explicit unsourced catalog row.
  rem4 <- !resolved
  if (any(rem4)) {
    r4 <- which(rem4)
    m_glob <- match(sp_key[r4], idx$global_tbl$species)
    sub_hit <- !is.na(m_glob)
    if (any(sub_hit)) {
      hi <- r4[sub_hit]
      out <- .fill_dressing_vecs(out, hi, idx$global_tbl, m_glob[sub_hit])
    }
  }

  out
}

#' @noRd
.fill_dressing_vecs <- function(out, idx_out, tbl, idx_tbl) {
  out$gleam_region[idx_out] <- tbl$gleam_region[idx_tbl]
  out$dressing_pct[idx_out] <- tbl$dressing_pct[idx_tbl]
  out$dressing_source_scope[idx_out] <- tbl$dressing_source_scope[idx_tbl]
  out$source[idx_out] <- tbl$source[idx_tbl]
  out$source_page_or_table[idx_out] <- tbl$source_page_or_table[idx_tbl]
  out$n_countries[idx_out] <- tbl$n_countries[idx_tbl]
  out$notes[idx_out] <- tbl$notes[idx_tbl]
  out
}

#' @noRd
.dressing_method_label <- function(resolved, dressing_source) {
  scope <- resolved$dressing_source_scope
  n <- length(scope)
  if (identical(dressing_source, "legacy")) {
    out <- rep("unsourced", n)
    out[scope == "legacy_species"] <- "legacy"
    return(out)
  }
  src <- resolved$source
  u_src <- unique(src)
  u_gl <- grepl("GLEAM", u_src, fixed = TRUE)
  u_tcf <- grepl("Technical Conversion Factors", u_src, fixed = TRUE)
  m_src <- match(src, u_src)
  is_gleam <- u_gl[m_src]
  is_tcf <- u_tcf[m_src]

  out <- rep("unsourced", n)
  out[is_gleam & scope == "country"] <- "gleam_country"
  out[is_gleam & scope == "gleam_region"] <- "gleam_region"
  out[is_gleam & scope == "global_median"] <- "gleam_global_median"
  out[is_tcf & scope == "country"] <- "fao_tcf_country"
  out[is_tcf & scope == "global_median"] <- "fao_tcf_global_median"
  out
}
