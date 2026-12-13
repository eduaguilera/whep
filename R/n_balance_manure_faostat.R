# FAOSTAT as an opt-in source for the nitrogen balance's manure terms
# (whep#1197).
#
# build_n_inputs() takes its three manure terms from the WHEP manure engine
# (build_livestock_nutrient_flows() over the realised feed intake). This file is
# the selectable alternative, `manure_method = "faostat"`: the same three terms
# read from the FAOSTAT livestock-emissions domain (the
# `faostat-emissions-livestock` pin) and spread to crops and cells with the
# spreaders WHEP already uses for national totals. It is a cross-check on the
# engine, never the default and never a fallback.
#
#   * manure_solid + manure_liquid <- "Manure applied to soils (N content)",
#     Item "All Animals". Read by .manure_applied_n_polity()
#     (R/crop_soil_n2o_extension.R), which keeps the "FAO TIER 1" source,
#     converts kg to t and resolves raw FAOSTAT codes onto `(year, polity_code)`
#     at Boundary 1, dropping aggregate reporting codes. Split into solid and
#     liquid with the ENGINE's own post-storage solid share per polity-year, so
#     the loss cascade's Solid/Liquid factors still apply; spread to crops by
#     harvested-area share and to cells by spatialize_country_n_to_crops(), the
#     spreader the synthetic term already uses.
#   * excreta <- "Manure left on pasture (N content)", read PER SPECIES, mapped
#     to a species group through inst/extdata/livestock_mapping.csv and spread
#     to cells by build_gridded_livestock() with that mapping's spatial proxies
#     -- the livestock spreader the local feed-intake grain already uses.
#     The species groups are summed away per row, but their IPCC 2019 CPP
#     share is kept as `excreta_cpp_share` (R/excreta_species_mix.R).

# ---- Method vocabulary -------------------------------------------------------

.ni_manure_methods <- function() {
  c("livestock_intake", "faostat")
}

# Read off `data` so build_nitrogen_balance(), which forwards its whole `data`
# list, can select the source without an argument of its own. The default is the
# engine, so an unset value moves no published number.
.ni_manure_method <- function(data) {
  rlang::arg_match0(
    data$manure_method %||% "livestock_intake",
    .ni_manure_methods(),
    "manure_method"
  )
}

# The `data` entries whose presence asks for the manure stream. Under
# "faostat" the engine intake is still needed, for the solid:liquid split.
.ni_manure_stream_inputs <- function(method) {
  if (method == "faostat") {
    return(c("manure", "livestock_intake"))
  }
  "livestock_intake"
}

# The extra inputs a driver has to build for the chosen source, and only for
# it: under the default nothing here is built, so nothing here can fail.
.ni_manure_stages <- function(method) {
  if (method == "faostat") {
    return(c("manure", "livestock_spatial"))
  }
  character()
}

# ---- The FAOSTAT manure stream -----------------------------------------------

# Choosing the source is itself the request for these terms, so a missing input
# aborts rather than returning no manure. `data` is read with `[[` throughout:
# `data$manure` partial-matches `data$manure_method`.
.n_inputs_manure_faostat <- function(data) {
  .ni_check_faostat_inputs(data)
  dplyr::bind_rows(
    .ni_faostat_applied(data),
    .ni_faostat_pasture(data)
  )
}

.ni_check_faostat_inputs <- function(data) {
  needed <- c("manure", "livestock_intake", "primary_prod")
  if (!is.null(data[["cell_polity"]])) {
    needed <- c(needed, "livestock_spatial")
  }
  missing <- needed[purrr::map_lgl(needed, \(nm) is.null(data[[nm]]))]
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.code manure_method = \"faostat\"} needs {.field data${missing}}.",
      i = "{.field manure} is the {.val faostat-emissions-livestock} pin,
           {.field livestock_intake} supplies the manure engine's solid:liquid
           split, {.field primary_prod} the crop area shares and
           {.field livestock_spatial} the surfaces
           {.fn build_gridded_livestock} spreads pasture manure over."
    ),
    class = "whep_manure_faostat_input"
  )
}

# ---- Applied manure (cropland, solid + liquid) -------------------------------

.ni_faostat_geo_key <- function(data) {
  data$.geo_key %||%
    .balance_geo_key(
      data$primary_prod,
      data$cell_polity,
      data$ag_land_support,
      data[["manure"]],
      data$livestock_intake
    )
}

.ni_faostat_applied <- function(data) {
  manure <- .ni_faostat_one_source(data[["manure"]])
  applied_rows <- if (rlang::has_name(manure, "Element")) {
    dplyr::filter(
      manure,
      .data$Element == "Manure applied to soils (N content)"
    )
  } else {
    manure
  }
  .ni_check_faostat_unit(applied_rows, "kg")
  split <- .manure_applied_n_polity(data[["manure"]]) |>
    .ni_split_applied(.ni_engine_solid_share(data))
  geo_key <- .ni_faostat_geo_key(data)
  if (geo_key == "polity_code") {
    shares <- .ni_faostat_crop_shares_polity(data$primary_prod)
    spread_split <- split
  } else {
    shares <- .n_crop_area_shares(data$primary_prod)
    spread_split <- .ni_faostat_to_legacy_area(split, data)
  }
  spread_split |>
    dplyr::distinct(.data$fert_type, .data$method_manure) |>
    purrr::pmap(\(fert_type, method_manure) {
      spread_split |>
        dplyr::filter(
          .data$fert_type == !!fert_type,
          .data$method_manure == !!method_manure
        ) |>
        dplyr::select("year", dplyr::all_of(geo_key), "n_t") |>
        .ni_spread_country_to_crops(shares, data) |>
        dplyr::mutate(fert_type = fert_type, method_manure = method_manure)
    }) |>
    dplyr::bind_rows()
}

.ni_faostat_crop_shares_polity <- function(primary_prod) {
  if (rlang::has_name(primary_prod, "area_share")) {
    return(.ni_synthetic_shares_polity(primary_prod, "area_share"))
  }
  .crop_area_shares_polity(.ensure_polity_key(primary_prod))
}

# The engine's post-storage solid share of collected manure N per
# polity-year, over every land use it reached. The same engine run the
# default manure term uses, so the split is the default's own.
.ni_engine_solid_share <- function(data) {
  data$livestock_intake <- .nb_grazed_territory(data$livestock_intake)
  if (
    is.list(data[["gridded"]]) &&
      is.data.frame(data[["gridded"]]$crops) &&
      !rlang::has_name(data[["gridded"]]$crops, "territory")
  ) {
    data$gridded$crops <- .nb_grazed_territory(data$gridded$crops)
  }
  .ni_manure_flows(data)$applied |>
    dplyr::summarise(
      solid = sum(.data$applied_n[.data$manure_type == "Solid"]),
      liquid = sum(.data$applied_n[.data$manure_type == "Liquid"]),
      .by = c("year", "territory")
    ) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = .nb_territory_to_polity(.data$territory, .data$year),
      solid_share = .data$solid / (.data$solid + .data$liquid)
    ) |>
    dplyr::filter(!is.na(.data$polity_code), is.finite(.data$solid_share))
}

# Split each national applied total by the engine's solid share. A polity-year
# the engine gives no share for (no collected manure there at all) is booked
# wholly as solid and stamped "faostat_all_solid", and the warning names every
# such polity-year with its tonnage: the mass stays, and the assumption is
# visible on the row that carries it.
.ni_split_applied <- function(totals, shares) {
  tot_in <- .nb_enter_polity(totals)
  shr_in <- .nb_enter_polity(shares, legacy = FALSE)
  joined <- tot_in$data |>
    dplyr::filter(.data$manure_applied_n_t > 0) |>
    dplyr::left_join(shr_in$data, by = c("year", "polity_code"))
  .ni_warn_all_solid(dplyr::filter(joined, is.na(.data$solid_share)))
  solid <- dplyr::transmute(
    joined,
    .data$year,
    .data$polity_code,
    fert_type = "manure_solid",
    n_t = .data$manure_applied_n_t * dplyr::coalesce(.data$solid_share, 1),
    method_manure = dplyr::if_else(
      is.na(.data$solid_share),
      "faostat_all_solid",
      "faostat"
    )
  )
  liquid <- joined |>
    dplyr::filter(!is.na(.data$solid_share)) |>
    dplyr::transmute(
      .data$year,
      .data$polity_code,
      fert_type = "manure_liquid",
      n_t = .data$manure_applied_n_t * (1 - .data$solid_share),
      method_manure = "faostat"
    )
  dplyr::bind_rows(solid, liquid) |>
    .nb_exit_polity(tot_in)
}

.ni_warn_all_solid <- function(unsplit) {
  if (nrow(unsplit) == 0L) {
    return(invisible(NULL))
  }
  labels <- paste0(
    unsplit$polity_code,
    "/",
    unsplit$year,
    ": ",
    signif(unsplit$manure_applied_n_t, 6),
    " t N"
  )
  cli::cli_warn(
    c(
      "Booking FAOSTAT applied manure as solid for {nrow(unsplit)}
       country-year{?s} the manure engine gives no solid:liquid split for.",
      i = "{.field polity_code}/{.field year}: {.val {labels}}.",
      i = "Stamped {.val faostat_all_solid} in {.field method_manure}."
    ),
    class = "whep_manure_faostat_all_solid"
  )
}

# spatialize_country_n_to_crops(), called exactly as the synthetic term calls
# it: to crops only when there are no cells, to cells when there are.
.ni_spread_country_to_crops <- function(totals, shares, data) {
  geo_key <- .spatial_geo_key(totals)
  if (is.null(data$cell_polity)) {
    return(
      spatialize_country_n_to_crops(
        totals,
        shares,
        cell_polity = NULL,
        resolution = "polity_crop",
        polity_validity = .ni_polity_validity(data)
      ) |>
        dplyr::transmute(
          lon = NA_real_,
          lat = NA_real_,
          "{geo_key}" := .data[[geo_key]],
          .data$item_cbs_code,
          .data$year,
          n_input_t = .data$n_t
        )
    )
  }
  spatialize_country_n_to_crops(
    totals,
    shares,
    cell_polity = data$cell_polity,
    resolution = "grid",
    polity_validity = .ni_polity_validity(data),
    data = .ni_allocation_data(data)
  ) |>
    dplyr::transmute(
      .data$lon,
      .data$lat,
      "{geo_key}" := .data[[geo_key]],
      .data$item_cbs_code,
      .data$year,
      n_input_t = .data$n_t,
      method_crop_components = .data$method_crop_components
    )
}

# ---- Pasture manure (grassland, excreta) -------------------------------------

.ni_faostat_pasture <- function(data) {
  species <- .ni_pasture_by_species(data[["manure"]]) |>
    .ni_pasture_species_groups(.ni_livestock_mapping(data))
  rows <- if (is.null(data$cell_polity)) {
    .ni_pasture_polity(species)
  } else {
    .ni_pasture_grid(species, data)
  }
  if (.ni_faostat_geo_key(data) != "polity_code") {
    rows <- .ni_faostat_to_legacy_area(rows, data)
  }
  dplyr::mutate(
    rows,
    item_cbs_code = 3000L,
    fert_type = "excreta",
    method_manure = "faostat"
  )
}

# The FAOSTAT aggregate items of the livestock-emissions domain, each the sum of
# leaf items also in the pin: All Animals, Cattle, Chickens, Poultry Birds,
# Sheep and Goats, Swine, Mules and Asses, Camels and Llamas. Reading a leaf
# and its aggregate would count the same manure twice, so these are excluded
# by code and the leaves are then checked to sum to "All Animals".
.ni_faostat_aggregate_items <- function() {
  c(1755L, 1757L, 1054L, 2029L, 1749L, 1048L, 1759L, 1760L)
}

# Per-species "Manure left on pasture (N content)" in tonnes N, one reporting
# source, resolved once at Boundary 1 onto `(year, polity_code)` so FAOSTAT's
# non-territory rollups (5000 "World", 5xxx regions, 420 "Sub-Saharan Africa",
# 351 "China") resolve to NA and are dropped without entering internal joins.
.ni_pasture_by_species <- function(manure) {
  element <- "Manure left on pasture (N content)"
  check_labels_supplied(
    manure,
    "Element",
    element,
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  rows <- .ni_faostat_one_source(manure) |>
    dplyr::filter(.data$Element == element)
  .ni_check_faostat_unit(rows, "kg")
  yr_col <- if (rlang::has_name(rows, "Year")) "Year" else "year"
  code_col <- if (rlang::has_name(rows, "Item Code")) {
    "Item Code"
  } else {
    "item_code"
  }
  item_col <- if (rlang::has_name(rows, "Item")) "Item" else "item"
  if (
    rlang::has_name(rows, "polity_code") &&
      !rlang::has_name(rows, "Area Code")
  ) {
    rows <- .ensure_polity_key(rows, year_col = yr_col)
    parsed <- rows |>
      dplyr::transmute(
        year = as.integer(.data[[yr_col]]),
        polity_code = as.character(.data$polity_code),
        item_code = as.integer(.data[[code_col]]),
        item = .data[[item_col]],
        n_t = .data$Value / 1000
      )
  } else {
    parsed <- rows |>
      dplyr::transmute(
        year = as.integer(.data[[yr_col]]),
        .raw_area = as.integer(.data[["Area Code"]]),
        item_code = as.integer(.data[[code_col]]),
        item = .data[[item_col]],
        n_t = .data$Value / 1000
      ) |>
      add_polity_code(code_column = ".raw_area", year_column = "year") |>
      dplyr::select(-".raw_area")
  }
  parsed |>
    dplyr::filter(
      !is.na(.data$n_t),
      .data$n_t >= 0,
      !is.na(.data$polity_code)
    ) |>
    .ni_check_pasture_leaves()
}

.ni_faostat_one_source <- function(manure) {
  if (rlang::has_name(manure, "Source")) {
    manure <- dplyr::filter(manure, .data$Source == "FAO TIER 1")
  }
  manure
}

.ni_check_faostat_unit <- function(rows, unit) {
  if (!rlang::has_name(rows, "Unit")) {
    return(invisible(rows))
  }
  found <- setdiff(unique(rows$Unit), unit)
  if (length(found) > 0L) {
    cli::cli_abort(c(
      "FAOSTAT manure N is not in {.val {unit}}.",
      i = "Found unit{?s}: {.val {found}}."
    ))
  }
  invisible(rows)
}

# The leaves (every item except the aggregates) must add back to "All
# Animals" in every polity-year that reports it; a new aggregate or a lost
# leaf would otherwise double count or drop manure without a trace.
.ni_check_pasture_leaves <- function(rows) {
  aggregates <- .ni_faostat_aggregate_items()
  total <- rows |>
    dplyr::filter(.data$item_code == 1755L) |>
    dplyr::summarise(
      all_animals = sum(.data$n_t),
      .by = c("year", "polity_code")
    )
  leaves <- dplyr::filter(rows, !.data$item_code %in% aggregates)
  gap <- leaves |>
    dplyr::summarise(
      leaf_sum = sum(.data$n_t),
      .by = c("year", "polity_code")
    ) |>
    dplyr::inner_join(total, by = c("year", "polity_code")) |>
    dplyr::filter(
      abs(.data$leaf_sum - .data$all_animals) >
        1e-6 * pmax(.data$all_animals, 1)
    )
  if (nrow(gap) > 0L) {
    cli::cli_abort(
      c(
        "FAOSTAT per-species pasture manure N does not add up to
         {.val All Animals} in {nrow(gap)} country-year{?s}.",
        i = "Largest gap: {signif(max(abs(gap$leaf_sum - gap$all_animals)),
             6)} t N. The pin may have gained an aggregate item or lost a
             species."
      ),
      class = "whep_manure_faostat_leaves"
    )
  }
  leaves
}

# FAOSTAT live-animal item code -> species group and spatial proxy, the table
# build_gridded_livestock()'s production callers pass (run_spatialize(), the
# local feed-intake grain). `data$livestock_spatial$species_proxy` overrides
# only the proxy of each group.
.ni_livestock_mapping <- function(data) {
  path <- system.file("extdata", "livestock_mapping.csv", package = "whep")
  mapping <- readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::transmute(
      item_code = as.integer(.data$item_code),
      .data$species_group,
      .data$spatial_proxy
    )
  proxy <- data$livestock_spatial$species_proxy
  if (is.null(proxy)) {
    return(mapping)
  }
  mapping |>
    dplyr::select(-"spatial_proxy") |>
    dplyr::left_join(
      dplyr::distinct(proxy, .data$species_group, .data$spatial_proxy),
      by = "species_group"
    )
}

# Map each leaf item to its species group. An item the mapping does not name
# is excluded with a warning that carries its tonnage, never dropped silently;
# a group with no spatial proxy aborts, because build_gridded_livestock() would
# otherwise place it on pasture by its own silent fallback.
.ni_pasture_species_groups <- function(species, mapping) {
  joined <- dplyr::left_join(
    species,
    dplyr::select(mapping, "item_code", "species_group", "spatial_proxy"),
    by = "item_code"
  )
  .ni_warn_unmapped_species(dplyr::filter(joined, is.na(.data$species_group)))
  mapped <- dplyr::filter(joined, !is.na(.data$species_group))
  no_proxy <- unique(mapped$species_group[is.na(mapped$spatial_proxy)])
  if (length(no_proxy) > 0L) {
    cli::cli_abort(c(
      "No spatial proxy for species group{?s} {.val {no_proxy}}.",
      i = "Every group needs a {.field spatial_proxy} in
           {.file livestock_mapping.csv} or
           {.field data$livestock_spatial$species_proxy}."
    ))
  }
  mapped |>
    dplyr::summarise(
      pasture_n_t = sum(.data$n_t),
      .by = c("year", "polity_code", "species_group")
    )
}

.ni_warn_unmapped_species <- function(unmapped) {
  if (nrow(unmapped) == 0L) {
    return(invisible(NULL))
  }
  by_item <- unmapped |>
    dplyr::summarise(n_t = sum(.data$n_t), .by = c("item_code", "item")) |>
    dplyr::mutate(
      label = paste0(
        .data$item,
        " (",
        .data$item_code,
        "): ",
        signif(.data$n_t, 6),
        " t N"
      )
    )
  cli::cli_warn(
    c(
      "Excluding FAOSTAT pasture manure N of {nrow(by_item)} item{?s} that
       {.file livestock_mapping.csv} maps to no species group.",
      i = "{.val {by_item$label}}.",
      i = "Add the item to the mapping to spread it."
    ),
    class = "whep_manure_faostat_unmapped"
  )
}

# The species groups are summed away here, so their CPP part (the IPCC 2019
# EF3PRP,CPP animals, R/excreta_species_mix.R) is summed alongside and kept as
# the row's share.
.ni_pasture_polity <- function(species) {
  entered <- .nb_enter_polity(species)
  entered$data |>
    .ni_faostat_cpp_n("pasture_n_t") |>
    dplyr::summarise(
      n_t = sum(.data$pasture_n_t),
      cpp_n_t = sum(.data$cpp_n_t),
      .by = c("year", "polity_code")
    ) |>
    dplyr::transmute(
      lon = NA_real_,
      lat = NA_real_,
      .data$polity_code,
      .data$year,
      n_input_t = .data$n_t,
      .data$cpp_n_t
    ) |>
    .ni_faostat_species_mix() |>
    .nb_exit_polity(entered)
}

# build_gridded_livestock() over the balance's own cell partition
# (`cell_polity`), running natively on `(polity_code, year)`.
.ni_pasture_grid <- function(species, data) {
  entered <- .nb_enter_polity(species)
  species <- entered$data
  spatial <- data$livestock_spatial
  proxy <- dplyr::distinct(species, .data$species_group) |>
    dplyr::left_join(
      dplyr::distinct(
        .ni_livestock_mapping(data),
        .data$species_group,
        .data$spatial_proxy
      ),
      by = "species_group"
    )
  grid_pol <- .ni_faostat_grid_polity(data$cell_polity, unique(species$year))
  supported_species <- .ni_pasture_grid_supported(species, grid_pol)
  gridded <- if (nrow(supported_species) == 0L) {
    tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      polity_code = character(),
      year = integer(),
      species_group = character(),
      pasture_n_t = numeric()
    )
  } else {
    build_gridded_livestock(
      livestock_data = supported_species,
      gridded_pasture = spatial$gridded_pasture,
      gridded_cropland = spatial$gridded_cropland,
      country_grid = grid_pol,
      species_proxy = proxy,
      manure_pattern = spatial$manure_pattern,
      area_key = "grid"
    )
  }
  .ni_warn_pasture_unplaced(species, gridded)
  # Each cell's species groups are summed away here, so their CPP part is
  # summed alongside, as in .ni_pasture_polity().
  gridded |>
    .ni_faostat_cpp_n("pasture_n_t") |>
    dplyr::summarise(
      n_input_t = sum(.data$pasture_n_t),
      cpp_n_t = sum(.data$cpp_n_t),
      .by = c("lon", "lat", "polity_code", "year")
    ) |>
    .ni_faostat_species_mix() |>
    .nb_exit_polity(entered)
}

.ni_faostat_grid_polity <- function(cell_polity, years) {
  if (rlang::has_name(cell_polity, "polity_code")) {
    return(dplyr::select(cell_polity, -dplyr::any_of("area_code")))
  }
  with_yr <- if (rlang::has_name(cell_polity, "year")) {
    cell_polity
  } else {
    tidyr::crossing(cell_polity, year = as.integer(years))
  }
  .ensure_polity_key(with_yr) |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::select(-dplyr::any_of("area_code"))
}

.ni_pasture_grid_supported <- function(species, grid_pol) {
  if (rlang::has_name(grid_pol, "year")) {
    return(dplyr::semi_join(
      species,
      dplyr::distinct(grid_pol, .data$year, .data$polity_code),
      by = c("year", "polity_code")
    ))
  }
  dplyr::filter(species, .data$polity_code %in% unique(grid_pol$polity_code))
}

# build_gridded_livestock() warns about countries it could not place but counts
# heads, not nitrogen; this says how much pasture N that cost.
.ni_warn_pasture_unplaced <- function(species, gridded) {
  national <- sum(species$pasture_n_t)
  placed <- sum(gridded$pasture_n_t)
  lost <- species |>
    dplyr::anti_join(
      dplyr::distinct(gridded, .data$year, .data$polity_code),
      by = c("year", "polity_code")
    )
  if (national - placed <= 1e-9 * max(national, 1)) {
    return(invisible(NULL))
  }
  codes <- sort(unique(lost$polity_code))
  cli::cli_warn(
    c(
      "{signif(national - placed, 6)} t of {signif(national, 6)} t FAOSTAT
       pasture manure N found no proxy cell and is not in the balance.",
      i = "{cli::qty(length(codes))}Unplaced {.field polity_code}{?s}:
           {.val {codes}}."
    ),
    class = "whep_manure_faostat_unplaced"
  )
}

# Boundary-2 adapter for legacy `area_code` callers of `build_n_inputs()`
# (outside this PR's file ownership): resolves `(year, polity_code)` back onto
# the caller's legacy `area_code` using the caller's own boundary maps.
.ni_faostat_to_legacy_area <- function(df, data) {
  years <- sort(unique(as.integer(df$year)))
  maps <- list()
  if (
    is.data.frame(data$primary_prod) &&
      rlang::has_name(data$primary_prod, "area_code")
  ) {
    maps[[length(maps) + 1L]] <- .nb_enter_polity(
      data$primary_prod,
      legacy = TRUE
    )$map
  }
  if (
    is.data.frame(data$cell_polity) &&
      rlang::has_name(data$cell_polity, "area_code")
  ) {
    cp <- if (rlang::has_name(data$cell_polity, "year")) {
      data$cell_polity
    } else {
      tidyr::crossing(data$cell_polity, year = years)
    }
    maps[[length(maps) + 1L]] <- .nb_enter_polity(cp, legacy = TRUE)$map
  }
  if (
    is.data.frame(data[["manure"]]) &&
      rlang::has_name(data[["manure"]], "Area Code")
  ) {
    maps[[length(maps) + 1L]] <- .ni_faostat_raw_polity_map(data[["manure"]])
  }
  merged <- do.call(.nb_merge_polity_maps, maps)
  .nb_exit_polity(df, list(legacy = TRUE, map = merged))
}

.ni_faostat_raw_polity_map <- function(manure) {
  yr_col <- if (rlang::has_name(manure, "Year")) "Year" else "year"
  raw <- tibble::tibble(
    year = as.integer(manure[[yr_col]]),
    area_code = as.integer(manure[["Area Code"]])
  ) |>
    dplyr::distinct(.data$year, .data$area_code)
  .nb_enter_polity(raw, legacy = TRUE)$map
}

# The surfaces .ni_pasture_grid() spreads over, read from the same pins
# build_gridded_livestock()'s production callers read (run_spatialize()'s
# .load_livestock_inputs()), scoped to `years`. The manure-intensity pattern is
# required here, where production treats it as optional, so the weights cannot
# change silently with a failed read.
.ni_read_livestock_spatial <- function(years) {
  aliases <- .spatial_input_aliases()
  list(
    gridded_pasture = .read_spatial_input(
      NULL,
      "gridded_pasture.parquet",
      aliases[["gridded_pasture"]]
    ) |>
      dplyr::filter(.data$year %in% years),
    gridded_cropland = .read_spatial_input(
      NULL,
      "gridded_cropland.parquet",
      aliases[["gridded_cropland"]]
    ) |>
      dplyr::filter(.data$year %in% years),
    manure_pattern = .read_spatial_input(
      NULL,
      "manure_pattern.parquet",
      aliases[["manure_pattern"]]
    )
  )
}

# ---- Applied manure with nowhere to go --------------------------------------

# FAOSTAT applied manure of polity-years with no crop share or no cropland cell,
# which spatialize_country_n_to_crops() refuses to spread (it aborts rather
# than lose nitrogen). The same gap, and the same answer, as the synthetic
# fertiliser's .n_drop_uncelled_fertilizer(): "drop" removes the raw FAOSTAT
# applied rows of those polities and RETURNS what it removed, per year and
# polity_code with its share of that year's global applied manure N; "abort"
# refuses. Measured on the pin: 2010, 23 polities and 0.52% of global applied
# manure N (0.126 Mt of it the Sudan bucket 206); 1990, 30 polities and 25.2%
# (5.84 Mt of it the USSR, 228), because the cell-polity map is year-invariant
# (whep#458). Only the applied element is touched; pasture manure is spread by
# build_gridded_livestock(), which reports what it cannot place.
.n_drop_uncelled_manure <- function(
  manure,
  supported,
  action = c("drop", "abort")
) {
  action <- rlang::arg_match(action)
  element <- "Manure applied to soils (N content)"
  sup <- .nb_enter_polity(supported)
  removed_pol <- .manure_applied_n_polity(manure) |>
    dplyr::mutate(
      global_applied_n_t = sum(.data$manure_applied_n_t),
      .by = "year"
    ) |>
    dplyr::filter(.data$manure_applied_n_t > 0) |>
    dplyr::anti_join(
      dplyr::distinct(sup$data, .data$year, .data$polity_code),
      by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      share_of_global = .data$manure_applied_n_t / .data$global_applied_n_t,
      method_unsupported_manure = action
    ) |>
    dplyr::arrange(.data$year, dplyr::desc(.data$manure_applied_n_t))
  removed_out <- if (sup$legacy) {
    raw_map <- if (rlang::has_name(manure, "Area Code")) {
      .ni_faostat_raw_polity_map(manure)
    } else {
      NULL
    }
    .nb_exit_polity(
      removed_pol,
      list(legacy = TRUE, map = .nb_merge_polity_maps(sup$map, raw_map))
    )
  } else {
    removed_pol
  }
  if (nrow(removed_pol) == 0L) {
    return(list(manure = manure, removed = removed_out))
  }
  if (action == "abort") {
    cli::cli_abort(
      c(
        "{nrow(removed_pol)} polity-year{?s} report FAOSTAT applied manure N
         but ha{?s/ve} no crop share or cropland cell to spread it on.",
        i = "{signif(sum(removed_pol$manure_applied_n_t), 4)} t N; polities:
             {unique(removed_pol$polity_code)}.",
        i = "Choose {.val drop} to remove it and record the removal."
      ),
      class = "whep_uncelled_manure"
    )
  }
  drop_keys <- paste(removed_pol$year, removed_pol$polity_code, sep = "\r")
  keep <- .ni_drop_manure_rows(manure, element, drop_keys)
  list(manure = keep, removed = removed_out)
}

.ni_drop_manure_rows <- function(manure, element, drop_keys) {
  yr_col <- if (rlang::has_name(manure, "Year")) "Year" else "year"
  is_applied <- if (rlang::has_name(manure, "Element")) {
    manure$Element == element
  } else {
    rep(TRUE, nrow(manure))
  }
  if (
    rlang::has_name(manure, "polity_code") &&
      !rlang::has_name(manure, "Area Code")
  ) {
    row_keys <- paste(
      as.integer(manure[[yr_col]]),
      as.character(manure$polity_code),
      sep = "\r"
    )
  } else {
    raw <- tibble::tibble(
      year = as.integer(manure[[yr_col]]),
      .raw_area = as.integer(manure[["Area Code"]])
    )
    resolved <- add_polity_code(
      dplyr::distinct(raw, .data$year, .data$.raw_area),
      code_column = ".raw_area",
      year_column = "year"
    )
    idx <- match(
      paste(raw$year, raw$.raw_area, sep = "\r"),
      paste(resolved$year, resolved$.raw_area, sep = "\r")
    )
    row_keys <- paste(raw$year, resolved$polity_code[idx], sep = "\r")
  }
  manure[!(is_applied & row_keys %in% drop_keys), , drop = FALSE]
}
