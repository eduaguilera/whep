#' Calculate cohort and production system distribution.
#'
#' @description
#' Distributes national herd totals across GLEAM-defined
#' cohorts and production systems using
#' `gleam_livestock_categories` and regional weight data.
#'
#' GLEAM supplies only the taxonomy here: which systems and cohorts each
#' species has. It supplies no herd shares. `gleam_livestock_categories` has no
#' share column, and the herd-parameter tables of the GLEAM 2.0 and 3.0
#' supplements give demographic rates and live weights, not a dairy/meat or
#' layer/broiler split of the herd (whep#1194).
#'
#' Where FAOSTAT already reports the herd split into the items
#' [build_primary_production()] carries (`"Cattle, dairy"` /
#' `"Cattle, non-dairy"`, `"Pigs"` / `"Hogs"` for market / breeding swine, and
#' `"Chickens, layers"` / `"Chickens, broilers"`), the whole herd goes to the
#' system its item names and no share is applied. Every other herd (buffalo,
#' sheep, goats, ducks, turkeys, geese, and any aggregate cattle, swine or
#' poultry label) is split by WHEP's default shares, which are **assumed,
#' unverified** placeholders with no source. The `method_system_share` column
#' says which of the two applied to each row.
#'
#' Within a system, `method_cohorts` says how the heads reach cohorts. A
#' `"Cattle, dairy"` head is a cow producing milk: FAOSTAT's dairy cattle are
#' the Milk Animals element of cow milk, and its non-dairy cattle are the rest
#' of the herd, "cattle minus dairy cattle" (Tubiello et al. 2015, *Estimating
#' Greenhouse Gas Emissions in Agriculture*, FAO, ISBN 978-92-5-108674-2,
#' pp. 45-46). So by default those heads all go to the dairy system's
#' `"Adult Female"` cohort, and the dairy herd's bulls, heifers and calves are
#' counted where FAOSTAT counts them, in the non-dairy herd (whep#1127). Every
#' other herd is split equally across its system's cohorts, which is **assumed,
#' unverified**: GLEAM supplies no cohort shares. The `method_cohort_share`
#' column says which applied to each row.
#'
#' @param data Dataframe with `species`, `heads`, and
#'   optionally `polity_code`, `iso3`, or `region`.
#' @param system_shares Optional dataframe with `species_gen`,
#'   `system`, `system_share` columns. If `NULL`, a herd whose commodity names
#'   a production system goes wholly to it, and every other herd uses WHEP's
#'   assumed, unverified default shares. Supplying this overrides both, so the
#'   supplied shares are used verbatim.
#' @param method_cohorts How heads are split across the cohorts of a system:
#'   - `"milk_animals"` (default): a dairy-cattle herd (`"Cattle, dairy"`, the
#'     FAOSTAT Milk Animals count) goes wholly to the dairy system's
#'     `"Adult Female"` cohort; every other herd is split equally across its
#'     system's cohorts.
#'   - `"uniform"`: every herd, dairy cattle included, is split equally across
#'     its system's cohorts, the behaviour before whep#1127. It books five
#'     sixths of the milking cows as bulls, heifers and calves, and is kept for
#'     sensitivity analysis.
#'
#' @return Dataframe expanded to cohort level with
#'   `cohort`, `system`, `cohort_heads`, and
#'   `cohort_fraction` columns, plus `method_system_share`: `"reported"` when
#'   the commodity itself names the system, `"assumed"` when WHEP's unsourced
#'   default split was applied, or `"supplied"` when `system_shares` was given,
#'   and `method_cohort_share`: `"milk_animals"` for a dairy-cattle herd routed
#'   to its milking cows, `"uniform"` for an equal split across cohorts, or
#'   `NA` for a species with no cohorts.
#'   A `milk_yield_kg_day` column (per head of the input row) is moved onto the
#'   milked cohort, the `"Dairy"` system's `"Adult Female"`, at the yield that
#'   keeps the herd's milk unchanged; every other cohort gets 0.
#'   `method_milk_yield` says which: `"milked_cohort"`, `"not_milked_cohort"`,
#'   or `"whole_herd"` for a species with no cohorts. A herd with milk but no
#'   milked cohort aborts (class `whep_milk_without_milked_cohort`).
#' @export
#'
#' @examples
#' tibble::tibble(
#'   species = "Cattle", heads = 10000,
#'   iso3 = "DEU"
#' ) |>
#'   calculate_cohorts_systems()
calculate_cohorts_systems <- function(
  data,
  system_shares = NULL,
  method_cohorts = c("milk_animals", "uniform")
) {
  method_cohorts <- rlang::arg_match(method_cohorts)
  .check_columns(data, c("species", "heads"), "data")
  raw_data <- data
  raw_shares <- system_shares
  data <- tibble::new_tibble(
    stats::setNames(.subset(data, seq_along(data)), names(data)),
    nrow = nrow(data)
  )
  categories <- gleam_livestock_categories
  use_default <- is.null(system_shares)
  if (use_default) {
    system_shares <- .default_system_shares()
  } else {
    .check_columns(
      system_shares,
      c("species_gen", "system", "system_share"),
      "system_shares"
    )
  }

  n <- nrow(data)
  if (n == 0L) {
    out <- .lve_empty_cohorts(data, system_shares, use_default, method_cohorts)
    return(whep_carry_access(out, raw_data, raw_shares))
  }

  u_species <- unique(data$species)
  bp <- .lve_cohort_blueprint(
    u_species,
    system_shares,
    categories,
    use_default,
    method_cohorts
  )

  sp_idx <- match(data$species, u_species)
  counts <- tabulate(bp$.u_id, nbins = length(u_species))
  starts <- c(1L, 1L + cumsum(counts[-length(counts)]))
  row_counts <- counts[sp_idx]
  row_rep <- rep.int(seq_len(n), row_counts)
  bp_rows <- rep.int(starts[sp_idx], row_counts) + sequence(row_counts) - 1L

  out <- vctrs::vec_slice(data, row_rep)
  bp_cols <- setdiff(
    names(bp),
    c(
      "species",
      ".u_id",
      ".milked_species",
      ".milked",
      ".milked_fraction",
      ".has_cohorts"
    )
  )
  for (col in bp_cols) {
    out[[col]] <- bp[[col]][bp_rows]
  }
  out$cohort_heads <- out$heads * out$cohort_fraction
  out <- .lve_route_milk_blueprint(out, bp, bp_rows)
  whep_carry_access(out, raw_data, raw_shares)
}

# Private helpers ----

#' Build the cohort-expansion blueprint once per unique species label.
#' @noRd
.lve_cohort_blueprint <- function(
  u_species,
  system_shares,
  categories,
  use_default,
  method_cohorts
) {
  bp <- tibble::tibble(
    species = u_species,
    .u_id = seq_along(u_species),
    species_gen = .get_general_species(u_species)
  ) |>
    dplyr::left_join(
      system_shares,
      by = "species_gen",
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      method_system_share = if (use_default) "assumed" else "supplied"
    )

  if (use_default) {
    bp <- .route_to_commodity_system(bp)
  }

  cohort_fracs <- .get_cohort_fractions(categories)
  bp <- bp |>
    dplyr::left_join(
      cohort_fracs,
      by = c(
        "species_gen" = "species_gen",
        "system" = "production_system"
      ),
      relationship = "many-to-many"
    ) |>
    .apply_cohort_method(method_cohorts) |>
    dplyr::mutate(
      cohort_fraction = dplyr::if_else(
        .data$species_gen %in% system_shares$species_gen,
        .data$system_share * dplyr::coalesce(.data$cohort_share, 1),
        1
      )
    ) |>
    dplyr::select(-dplyr::any_of(c("system_share", "cohort_share")))

  bp <- bp[order(bp$.u_id), , drop = FALSE]

  milked_sp <- .milked_species()
  is_milked_sp <- bp$species_gen %in% milked_sp
  is_milked <- is_milked_sp &
    bp$system %in% "Dairy" &
    bp$cohort %in% "Adult Female"
  mf_contrib <- data.table::fifelse(
    is_milked,
    as.numeric(bp$cohort_fraction),
    0
  )
  mf_contrib[is.na(mf_contrib)] <- 0
  has_c <- as.numeric(!is.na(bp$cohort))
  if (nrow(bp) > 0L) {
    grp <- match(bp$.u_id, unique(bp$.u_id))
    sums <- rowsum(cbind(mf_contrib, has_c), grp, reorder = FALSE)
    bp$.milked_species <- is_milked_sp
    bp$.milked <- is_milked
    bp$.milked_fraction <- unname(sums[grp, 1L])
    bp$.has_cohorts <- unname(sums[grp, 2L]) > 0
  } else {
    bp$.milked_species <- logical()
    bp$.milked <- logical()
    bp$.milked_fraction <- numeric()
    bp$.has_cohorts <- logical()
  }
  bp
}

#' Route milk yields onto milked cohorts using precomputed blueprint flags.
#' @noRd
.lve_route_milk_blueprint <- function(data, bp, bp_rows) {
  if (!rlang::has_name(data, "milk_yield_kg_day")) {
    return(data)
  }
  my <- as.numeric(data$milk_yield_kg_day)
  if (!rlang::has_name(data, "method_milk_yield")) {
    data$method_milk_yield <- data.table::fifelse(
      is.na(my),
      NA_character_,
      "whole_herd"
    )
  }
  if (nrow(data) == 0L) {
    return(data)
  }
  is_milked_sp <- bp$.milked_species[bp_rows]
  is_milked <- bp$.milked[bp_rows]
  milked_frac <- bp$.milked_fraction[bp_rows]
  has_cohorts <- bp$.has_cohorts[bp_rows]

  stranded_mask <- has_cohorts &
    is_milked_sp &
    !is.na(my) &
    my > 0 &
    milked_frac <= 0
  if (any(stranded_mask)) {
    stranded <- unique(data$species[stranded_mask])
    cli::cli_abort(
      c(
        "Milk has no milked cohort to carry it for {.val {stranded}}.",
        i = "Milk goes to the {.val Dairy} system's {.val Adult Female}
             cohort, and these herds give it no heads.",
        i = "Give the {.val Dairy} system a positive share in
             {.arg system_shares}, or drop the herd's milk yield."
      ),
      class = "whep_milk_without_milked_cohort"
    )
  }

  routed <- !is.na(my) & has_cohorts & is_milked_sp
  if (any(routed)) {
    data$milk_yield_kg_day <- data.table::fifelse(
      !routed,
      my,
      data.table::fifelse(is_milked & milked_frac > 0, my / milked_frac, 0)
    )
    data$method_milk_yield <- data.table::fifelse(
      !routed,
      as.character(data$method_milk_yield),
      data.table::fifelse(is_milked, "milked_cohort", "not_milked_cohort")
    )
  }
  data
}

#' Return a 0-row cohort-expanded frame with exact output column schema.
#' @noRd
.lve_empty_cohorts <- function(
  data,
  system_shares,
  use_default,
  method_cohorts
) {
  out <- data |>
    dplyr::mutate(species_gen = character()) |>
    dplyr::left_join(
      system_shares,
      by = "species_gen",
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      method_system_share = if (use_default) "assumed" else "supplied"
    )
  if (use_default) {
    out <- .route_to_commodity_system(out)
  }
  cohort_fracs <- .get_cohort_fractions(gleam_livestock_categories)
  out <- out |>
    dplyr::left_join(
      cohort_fracs,
      by = c("species_gen" = "species_gen", "system" = "production_system"),
      relationship = "many-to-many"
    ) |>
    .apply_cohort_method(method_cohorts) |>
    dplyr::mutate(
      cohort_fraction = numeric(),
      cohort_heads = numeric()
    ) |>
    dplyr::select(-dplyr::any_of(c("system_share", "cohort_share")))
  if (
    rlang::has_name(out, "milk_yield_kg_day") &&
      !rlang::has_name(out, "method_milk_yield")
  ) {
    out$method_milk_yield <- character()
  }
  out
}

# General species whose GLEAM taxonomy has a dairy system.
.milked_species <- function() {
  gleam_livestock_categories |>
    dplyr::filter(.data$production_system == "Dairy") |>
    dplyr::pull("species") |>
    .get_general_species() |>
    unique()
}


#' Default production system shares.
#'
#' **Assumed, unverified (whep#1194).** These are WHEP's own round numbers and
#' have no source. They used to be attributed to GLEAM, but no GLEAM table WHEP
#' holds carries herd shares (see [calculate_cohorts_systems()]). They are kept
#' only so that a herd no reported item splits still reaches cohorts, and every
#' row they reach is stamped `method_system_share = "assumed"`.
#'
#' What each row still applies to, given that `.route_to_commodity_system()`
#' sends a herd whose commodity names its system wholly to that system:
#' * Cattle, Swine: only a herd under an aggregate label (`"Cattle"`,
#'   `"Swine"`). The production items are reported-split (cattle 960/961,
#'   swine 1049/1051).
#' * Poultry: ducks, turkeys, geese and an aggregate `"Poultry"` label. The
#'   chicken items are reported-split (1052/1053).
#' * Buffalo, Sheep, Goats: every herd. FAOSTAT publishes one stock item per
#'   species; its only dairy signal is the QCL "Milk Animals" element, a count
#'   of milked females. That is one cohort of the dairy system, not the
#'   system's share of the herd, so it does not give these values directly.
#' @noRd
.default_system_shares <- function() {
  # Assumed, unverified: no source for any value below (whep#1194).
  tibble::tribble(
    ~species_gen, ~system,     ~system_share,
    "Cattle",     "Dairy",              0.30,
    "Cattle",     "Beef",               0.70,
    "Buffalo",    "Dairy",              0.60,
    "Buffalo",    "Other",              0.40,
    "Sheep",      "Dairy",              0.20,
    "Sheep",      "Meat",               0.80,
    "Goats",      "Dairy",              0.30,
    "Goats",      "Meat",               0.70,
    "Swine",      "Breeding",           0.15,
    "Swine",      "Fattening",          0.85,
    "Poultry",    "Layers",             0.50,
    "Poultry",    "Broilers",           0.50
  )
}

#' Route a herd to the production system named by its commodity.
#'
#' Default system shares are keyed by general species, so a dairy and a non-dairy
#' commodity of the same species share one blend. When the commodity name
#' identifies a dairy/non-dairy subcategory, keep only that subcategory's system
#' and give it the full share. Commodities that name no subcategory keep the
#' generic blend untouched.
#' @noRd
.route_to_commodity_system <- function(data) {
  routing <- .subcategory_system_map() |>
    dplyr::rename(routed_system = system)

  data |>
    dplyr::mutate(subcategory = .commodity_subcategory(species)) |>
    dplyr::left_join(routing, by = c("species_gen", "subcategory")) |>
    dplyr::filter(is.na(routed_system) | system == routed_system) |>
    dplyr::mutate(
      system_share = dplyr::if_else(is.na(routed_system), system_share, 1),
      method_system_share = dplyr::if_else(
        is.na(routed_system),
        method_system_share,
        "reported"
      )
    ) |>
    dplyr::select(-routed_system, -subcategory)
}

#' Production-system subcategory named by a commodity, else `NA`.
#'
#' Unlike `.get_subcategory()`, this returns `NA` (not "Non-Dairy") when the
#' name does not name a subcategory, so single-commodity species (e.g.
#' "Buffalo") keep the generic system blend instead of collapsing to one system.
#'
#' Swine joined cattle here at whep#1107. FAOSTAT reports the market and
#' breeding halves of the herd as separate stock items (1049 and 1051), so once
#' both reach production the herd is already split and the assumed
#' `Breeding 0.15 / Fattening 0.85` blend must not be applied on top of it --
#' that would book 15% of the reported *market* herd as breeding on top of the
#' reported breeding herd.
#'
#' Chickens joined at whep#1194 for the same reason. Production splits the
#' chicken stock into 1052 `"Chickens, layers"` and 1053 `"Chickens,
#' broilers"` by the emissions-domain stock items, and the assumed
#' `Layers 0.50 / Broilers 0.50` blend booked half of each reported flock in
#' the other system. Ducks, turkeys and geese name no system and keep it.
#' @noRd
.commodity_subcategory <- function(species) {
  if (length(species) == 0L) {
    return(character())
  }
  u <- unique(species)
  is_swine <- .get_general_species(u) == "Swine"
  mapped <- dplyr::case_when(
    .is_dairy(u) ~ "Dairy",
    stringr::str_detect(u, "(?i)non[- ]?dairy") ~ "Non-Dairy",
    is_swine & .is_breeding_swine(u) ~ "Breeding",
    is_swine & stringr::str_detect(u, "(?i)\\bpigs?\\b|market") ~ "Market",
    stringr::str_detect(u, "(?i)chicken.*layer") ~ "Layers",
    stringr::str_detect(u, "(?i)chicken.*broiler") ~ "Broilers",
    TRUE ~ NA_character_
  )
  mapped[match(species, u)]
}

#' Production system each commodity subcategory routes to, by species.
#'
#' Cattle (dairy / non-dairy), swine (breeding / market) and chickens
#' (layers / broilers) are the species `animals_codes` splits into separate
#' commodities.
#' @noRd
.subcategory_system_map <- function() {
  tibble::tribble(
    ~species_gen, ~subcategory, ~system,
    "Cattle",     "Dairy",      "Dairy",
    "Cattle",     "Non-Dairy",  "Beef",
    "Swine",      "Breeding",   "Breeding",
    "Swine",      "Market",     "Fattening",
    "Poultry",    "Layers",     "Layers",
    "Poultry",    "Broilers",   "Broilers"
  )
}

#' Number of animals a single emissions row represents.
#'
#' Per-head IPCC emissions are scaled to totals by the animal count of the row.
#' After [calculate_cohorts_systems()] expands a national herd, each row is one
#' GLEAM cohort, so that count is `cohort_heads` (national `heads` times the
#' cohort fraction), not the national `heads` the row still carries. Scaling
#' expanded rows by `heads` and then summing over cohorts inflated Tier 2
#' totals by the cohort count (issue #106). Without expansion only `heads` is
#' present and is itself the animal count.
#' @noRd
.animal_count <- function(data) {
  if (rlang::has_name(data, "cohort_heads")) {
    data$cohort_heads
  } else {
    data$heads
  }
}

#' Route a dairy-cattle herd to its milking cows.
#'
#' Under `"milk_animals"`, the dairy-system rows of a `"Cattle, dairy"` herd
#' keep only the `"Adult Female"` cohort at share 1, because that head count
#' is FAOSTAT's Milk Animals (see [calculate_cohorts_systems()]). Every other
#' row keeps its equal share. Stamps `method_cohort_share` on each row, `NA`
#' where the species has no cohorts at all.
#' @noRd
.apply_cohort_method <- function(data, method_cohorts) {
  milk_herd <- method_cohorts == "milk_animals" &
    data$species_gen == "Cattle" &
    .is_dairy(data$species) &
    data$system %in% "Dairy"
  data |>
    dplyr::mutate(milk_herd = milk_herd) |>
    dplyr::filter(!milk_herd | cohort == "Adult Female") |>
    dplyr::mutate(
      cohort_share = dplyr::if_else(milk_herd, 1, cohort_share),
      method_cohort_share = dplyr::case_when(
        milk_herd ~ "milk_animals",
        is.na(cohort_share) ~ NA_character_,
        TRUE ~ "uniform"
      )
    ) |>
    dplyr::select(-milk_herd)
}

#' Get cohort fractions within each production system.
#' @noRd
.get_cohort_fractions <- function(categories) {
  categories |>
    dplyr::mutate(
      n_cohorts = dplyr::n(),
      cohort_share = 1 / n_cohorts,
      .by = c(species, production_system)
    ) |>
    # Map to general species so the cohort key matches the system-share key
    # (system shares are keyed by general species, e.g. "Swine" not "Pigs").
    dplyr::mutate(species_gen = .get_general_species(species)) |>
    dplyr::select(
      species_gen,
      production_system,
      cohort,
      cohort_share
    )
}
