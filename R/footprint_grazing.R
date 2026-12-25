#' Allocate grazing land forward to livestock products.
#'
#' @description
#' Push grazing land forward along the feed chain instead of tracing it
#' backward through a Leontief inverse. Grass is not traded, so the
#' multi-regional input-output footprint leaks the grazing land that
#' meat and dairy consumption actually drives (the feed-conversion
#' columns make the system non-productive). This function hands every
#' tonne of grazing land forward in two mass-conserving steps:
#'
#' 1. pool each country's grazing land and split it across the grazing
#'    animals that fed there, in proportion to their forage intake;
#' 2. split each animal's share across its output products in
#'    proportion to production mass, landing the land on the meat and
#'    milk items that are actually traded.
#'
#' The result is a direct-land extension keyed by livestock output
#' item, ready to route to consumers with
#' [compute_footprint_balance()]. Because each step redistributes a
#' total without creating or destroying it, the country-level land
#' total is conserved whenever an animal fed and produced an output
#' there. Land fed to animals that produced no eligible output item is
#' set aside and reported via a warning rather than silently dropped.
#'
#' @param grass_land Tibble with `year`, `polity_code` and `value`
#'   (grazing land, e.g. hectares). Multiple rows per polity (for
#'   example one per grass item) are pooled.
#' @param grazer_intake Tibble with `year`, `polity_code`,
#'   `live_anim_code` and `value` (the intake by which to split the
#'   land across animals), as from `get_feed_intake(format = "cbs")`. Using
#'   grazer
#'   forage intake (grass plus roughage residues) rather than the
#'   `"grass"` feed type alone keeps extensive-grazing countries, whose
#'   forage the feed model classes as residues, from dropping out.
#' @param livestock_production Tibble with `year`, `polity_code`,
#'   `live_anim_code`, `item_cbs_code` and `value` (output production,
#'   tonnes).
#' @param products Which output items absorb the land. `"all"`
#'   (default) spreads it across every livestock output by mass;
#'   `"meat_milk"` restricts it to meat and dairy items, so all grazing
#'   land lands on meat and dairy consumers per the forward-allocation
#'   goal.
#'
#' @return A tibble with `year`, `polity_code`, `item_cbs_code` (a
#'   livestock output item), `value` (grazing land allocated to it) and
#'   `method_allocation` (the chosen `products`).
#'
#' @export
#'
#' @examples
#' grass_land <- tibble::tibble(
#'   year = 2010L, polity_code = "ESP-1800-2025", value = 100
#' )
#' grazer_intake <- tibble::tibble(
#'   year = 2010L,
#'   polity_code = "ESP-1800-2025",
#'   live_anim_code = c(960L, 976L),
#'   value = c(75, 25)
#' )
#' livestock_production <- tibble::tibble(
#'   year = 2010L,
#'   polity_code = "ESP-1800-2025",
#'   live_anim_code = c(960L, 960L, 976L),
#'   item_cbs_code = c(2848L, 2731L, 2732L),
#'   value = c(90, 10, 5)
#' )
#' allocate_grazing_to_products(
#'   grass_land, grazer_intake, livestock_production
#' )
allocate_grazing_to_products <- function(
  grass_land,
  grazer_intake,
  livestock_production,
  products = c("all", "meat_milk")
) {
  products <- rlang::arg_match(products)
  grass_land <- .grazing_norm_table(grass_land)
  grazer_intake <- .grazing_norm_table(grazer_intake)
  livestock_production <- .grazing_norm_table(livestock_production)

  .require_cols(grass_land, c("year", "polity_code", "value"), "grass_land")
  .require_cols(
    grazer_intake,
    c("year", "polity_code", "live_anim_code", "value"),
    "grazer_intake"
  )
  .require_cols(
    livestock_production,
    c("year", "polity_code", "live_anim_code", "item_cbs_code", "value"),
    "livestock_production"
  )

  land_by_animal <- .grazing_land_to_animal(grass_land, grazer_intake)
  weights <- .grazing_output_weights(livestock_production, products)
  .grazing_land_to_products(land_by_animal, weights) |>
    dplyr::mutate(method_allocation = products)
}

.grazing_norm_table <- function(df) {
  if (!is.data.frame(df) || !rlang::has_name(df, "year")) {
    return(df)
  }
  if (
    rlang::has_name(df, "polity_code") ||
      rlang::has_name(df, "reporting_polity_code") ||
      rlang::has_name(df, "area_code")
  ) {
    return(.ensure_polity_key(df))
  }
  df
}

#' Build a grazing-land footprint by forward feed-allocation.
#'
#' @description
#' End-to-end grazing-land footprint for one year on real WHEP data.
#' Grazing land (the grassland extension) is pushed forward onto
#' livestock meat and milk via [allocate_grazing_to_products()], then
#' routed to consuming countries through the bilateral meat-trade
#' network with [compute_footprint_balance()]. This attributes grazing
#' land to the meat and dairy consumption that drives it -- the chain
#' the Leontief footprint leaks because grass is non-productive and not
#' traded.
#'
#' The inputs are assembled from [build_grassland_land_extension()],
#' `get_feed_intake(format = "cbs")`, [get_primary_production()] and
#' [get_bilateral_trade()]. Supply any of them through `data` to reuse
#' cached inputs or to test without remote reads.
#'
#' `intake_basis` selects the intake that splits grazing land across
#' animals. The default `"grazer_forage"` uses every grazing animal's
#' grass plus roughage-residue intake, because the feed model classes
#' the forage of major extensive-grazing countries (for example
#' Australia, the United States and Argentina) as residues rather than
#' grass; keying on the `"grass"` feed type alone would silently strip
#' that land. `"grass"` reproduces the narrower grass-feed basis for
#' sensitivity analysis. Land in countries with no grazer intake at all
#' cannot be attributed and is reported via a warning.
#'
#' @param year Year to build the footprint for.
#' @param products Co-product split passed to
#'   [allocate_grazing_to_products()]. `"all"` (default) or
#'   `"meat_milk"`.
#' @param intake_basis Intake used to split land across animals,
#'   `"grazer_forage"` (default) or `"grass"`.
#' @param data Optional named list of pre-built inputs, any of
#'   `grass_land`, `grazer_intake`, `livestock_production` and `trade`.
#'   Each falls back to its builder when absent.
#' @param example If `TRUE`, return a small example output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble with `polity_code` (consuming polity),
#'   `item_cbs_code` (meat or milk item), `value` (embodied grazing
#'   land) and `method` (`"grazing_feed_allocation"`).
#'
#' @export
#'
#' @examples
#' build_grazing_feed_footprint(example = TRUE)
build_grazing_feed_footprint <- function(
  year,
  products = c("all", "meat_milk"),
  intake_basis = c("grazer_forage", "grass"),
  data = list(),
  example = FALSE
) {
  products <- rlang::arg_match(products)
  intake_basis <- rlang::arg_match(intake_basis)
  if (isTRUE(example)) {
    return(.ex_grazing_feed_footprint())
  }
  .validate_year(year)

  grass_land <- (data$grass_land %||% .grazing_grass_land(year)) |>
    .grazing_norm_table()
  grazer_intake <- (data$grazer_intake %||%
    .grazing_forage_intake(year, intake_basis)) |>
    .grazing_norm_table()
  production <- (data$livestock_production %||% .grazing_production(year)) |>
    .grazing_norm_table()
  .warn_unattributed_land(grass_land, grazer_intake)

  extension <- allocate_grazing_to_products(
    grass_land,
    grazer_intake,
    production,
    products
  ) |>
    dplyr::select("polity_code", "item_cbs_code", "value")

  out_items <- sort(unique(extension$item_cbs_code))
  prod_wide <- production |>
    dplyr::filter(.data$item_cbs_code %in% out_items) |>
    dplyr::summarise(
      value = sum(.data$value),
      .by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::select("polity_code", "item_cbs_code", "value")
  trade <- data$trade %||% .grazing_meat_trade(year, out_items)

  compute_footprint_balance(prod_wide, trade, extension) |>
    dplyr::mutate(method = "grazing_feed_allocation")
}

# --- Allocation helpers ---

# Pool grazing land per polity and split it across grazing animals by
# their share of total forage intake. Conserves the per-polity land
# total whenever any animal fed there.
.grazing_land_to_animal <- function(grass_land, grazer_intake) {
  land <- grass_land |>
    dplyr::summarise(
      land = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code")
    )
  intake <- grazer_intake |>
    dplyr::summarise(
      intake = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code", "live_anim_code")
    )
  .check_grazer_intake_joined(land, intake)
  intake |>
    dplyr::mutate(
      intake_share = .safe_share(.data$intake),
      .by = c("year", "polity_code")
    ) |>
    dplyr::inner_join(land, by = c("year", "polity_code")) |>
    dplyr::mutate(land_animal = .data$land * .data$intake_share) |>
    dplyr::select("year", "polity_code", "live_anim_code", "land_animal") |>
    dplyr::filter(.data$land_animal > 0)
}

# A non-empty grazer_intake table keyed on a wrong year or polity vocabulary,
# or zero/NA everywhere, inner-joins to nothing and returns a silent empty
# grazing allocation while conservation checks pass at zero (whep#1034). Empty
# intake and partial polity coverage are left alone.
.check_grazer_intake_joined <- function(land, intake) {
  pos_land <- dplyr::filter(land, .data$land > 0)
  if (nrow(pos_land) == 0L || nrow(intake) == 0L) {
    return(invisible(NULL))
  }
  by_pol <- intake |>
    dplyr::summarise(
      intake_total = sum(.data$intake, na.rm = TRUE),
      .by = c("year", "polity_code")
    )
  joined <- dplyr::left_join(pos_land, by_pol, by = c("year", "polity_code"))
  check_inputs_supplied(
    joined,
    c(grazer_intake = "intake_total"),
    details = c(
      i = "No {.arg grazer_intake} row matched {.arg grass_land} on
           {.field year} and {.field polity_code} with positive intake.",
      i = "Key {.arg grazer_intake} on the same {.field year} and
           {.field polity_code} vocabulary as {.arg grass_land}."
    )
  )
  invisible(NULL)
}

# Production-mass weight of each output item within its animal, optionally
# restricted to meat and dairy so all grazing land lands on those items.
.grazing_output_weights <- function(livestock_production, products) {
  if (products == "meat_milk") {
    livestock_production <- dplyr::filter(
      livestock_production,
      .data$item_cbs_code %in% .meat_milk_item_codes()
    )
  }
  livestock_production |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code", "live_anim_code", "item_cbs_code")
    ) |>
    dplyr::filter(.data$value > 0) |>
    dplyr::mutate(
      output_share = .safe_share(.data$value),
      .by = c("year", "polity_code", "live_anim_code")
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "live_anim_code",
      "item_cbs_code",
      "output_share"
    )
}

# Combine the per-animal land with the per-animal output weights. A left
# join keeps the land of animals that fed but produced no eligible output
# item, which an inner join would silently drop; that land is surfaced by
# .warn_unattributed_output_land() before being set aside.
.grazing_land_to_products <- function(land_by_animal, weights) {
  joined <- land_by_animal |>
    dplyr::left_join(
      weights,
      by = c("year", "polity_code", "live_anim_code")
    )
  .check_grazing_outputs_joined(joined, weights)
  .warn_unattributed_output_land(land_by_animal, joined)
  joined |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::summarise(
      value = sum(.data$land_animal * .data$output_share),
      .by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::filter(.data$value > 0)
}

# Eligible positive output rows that match zero grazing animals on (year,
# polity_code, live_anim_code) are a key mismatch, not animals producing no
# eligible product (whep#1034). Empty `weights` (e.g. no eligible items) and
# partial animal coverage stay on `.warn_unattributed_output_land()`.
.check_grazing_outputs_joined <- function(joined, weights) {
  if (nrow(joined) == 0L || nrow(weights) == 0L) {
    return(invisible(NULL))
  }
  check_inputs_supplied(
    joined,
    c(livestock_production = "output_share"),
    details = c(
      i = "Eligible {.arg livestock_production} rows matched no grazing animal
           on {.field year}, {.field polity_code} and
           {.field live_anim_code}.",
      i = "Key {.arg livestock_production} on the same {.field year},
           {.field polity_code} and {.field live_anim_code} values as
           {.arg grazer_intake}."
    )
  )
  invisible(NULL)
}

# CBS items counted as meat or dairy output (carcass meats, milk, butter).
.meat_milk_item_codes <- function() {
  c(2731L, 2732L, 2733L, 2734L, 2735L, 2740L, 2848L)
}

# Feed types that represent grazed forage and roughage, the intake that
# grassland productivity supplies (as opposed to concentrates).
.forage_feed_types <- function() {
  c("grass", "residues")
}

# Live-animal codes of the grazing (ruminant and equid) classes; only
# these graze grassland, so granivores never receive grazing land.
.grazer_animal_codes <- function() {
  whep::animals_codes |>
    dplyr::filter(.data$Graniv_grazers == "Grazers") |>
    dplyr::pull(.data$item_cbs_code) |>
    unique() |>
    as.integer()
}

# Livestock output items (group "Livestock products" with a producing
# animal), the universe of items grazing land can be allocated to.
.livestock_output_items <- function() {
  whep::items_prod_full |>
    dplyr::filter(
      .data$group == "Livestock products",
      !is.na(.data$live_anim_code)
    ) |>
    dplyr::pull(.data$item_cbs_code) |>
    unique() |>
    as.integer()
}

# --- Real-data input builders ---

# Grazing land per country for one year (grass items pooled), from the
# native grassland land extension.
# The LUH2 source is pinned explicitly here: it is the extension's own
# default, but that default disagrees with the whole-territory land-use
# ledger, which anchors grassland on the FAOSTAT pasture statistic instead
# (whep#759).
.grazing_grass_land <- function(year) {
  build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    years = as.integer(year)
  ) |>
    dplyr::filter(.data$year == .env$year) |>
    .ensure_polity_key() |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      value = .data$impact_u
    )
}

# Forage intake per polity and grazing animal for one year. The
# `"grazer_forage"` basis sums grass and roughage-residue intake of the
# grazing classes; `"grass"` keeps the narrower grass feed type.
.grazing_forage_intake <- function(year, basis = "grazer_forage") {
  feed_types <- if (basis == "grass") "grass" else .forage_feed_types()
  intake <- get_feed_intake(years = as.integer(year), format = "cbs") |>
    .check_forage_feed_types(feed_types) |>
    dplyr::filter(.data$feed_type %in% feed_types)
  if (basis == "grazer_forage") {
    intake <- dplyr::filter(
      intake,
      .data$live_anim_code %in% .grazer_animal_codes()
    )
  }
  intake |>
    .ensure_polity_key() |>
    dplyr::summarise(
      value = sum(.data$intake_dry_matter, na.rm = TRUE),
      .by = c("year", "polity_code", "live_anim_code")
    ) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      live_anim_code = as.integer(.data$live_anim_code)
    )
}

# The forage feed types are get_feed_intake()'s `feed_type` vocabulary. A
# label that moved matches no intake row, so no animal fed anywhere and the
# grazing footprint comes back empty while still stamped
# `"grazing_feed_allocation"`; the unattributed-land warning then blames every
# country for having no grazers rather than naming the label (whep#1034).
.check_forage_feed_types <- function(intake, feed_types) {
  check_labels_supplied(
    intake,
    "feed_type",
    feed_types,
    # Interpolated here: the helper evaluates `details` in its own frame.
    details = c(
      i = paste(
        "Grazing land is split across animals by the",
        paste(feed_types, collapse = " and "),
        "intake of {.fn get_feed_intake}."
      )
    )
  )
}

# Livestock output production (tonnes) per country, animal and item.
#
# Selected by `unit == "tonnes"`: a production table in another unit vocabulary
# matches no row, every animal then has land and no product, and the whole
# grazing area is set aside as "produced no eligible output item" -- a
# diagnosis that sends the reader to the animals, not to the unit (whep#1034).
.grazing_production <- function(year) {
  out_items <- .livestock_output_items()
  get_primary_production() |>
    check_labels_supplied(
      "unit",
      "tonnes",
      details = c(
        i = "Livestock output is read from the {.val tonnes} rows of
             {.fn get_primary_production}."
      )
    ) |>
    dplyr::filter(
      .data$unit == "tonnes",
      .data$year == .env$year,
      !is.na(.data$live_anim_code),
      .data$item_cbs_code %in% out_items,
      .data$value > 0
    ) |>
    .ensure_polity_key() |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      .by = c("year", "polity_code", "live_anim_code", "item_cbs_code")
    ) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      live_anim_code = as.integer(.data$live_anim_code),
      item_cbs_code = as.integer(.data$item_cbs_code)
    )
}

# Bilateral trade for the meat and milk output items in one year.
.grazing_meat_trade <- function(year, items) {
  get_bilateral_trade() |>
    melt_bilateral_trade() |>
    dplyr::filter(.data$year == .env$year, .data$item_cbs_code %in% items) |>
    dplyr::select(
      "polity_code",
      "partner_polity_code",
      "item_cbs_code",
      "value"
    )
}

# Surface grazing land in polities with no grazer intake: it cannot be
# handed forward to any animal, so it is dropped rather than silently
# conserved. Reported, never hidden.
.warn_unattributed_land <- function(grass_land, grazer_intake) {
  total <- sum(grass_land$value, na.rm = TRUE)
  if (total <= 0) {
    return(invisible(NULL))
  }
  covered <- unique(grazer_intake$polity_code)
  dropped <- grass_land |>
    dplyr::filter(!.data$polity_code %in% covered)
  lost <- sum(dropped$value, na.rm = TRUE)
  if (lost <= 0) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "{round(100 * lost / total, 1)}% of grazing land is in
      {nrow(dropped)} countr{?y/ies} with no grazer intake and cannot be
      attributed to meat or dairy.",
    "i" = "These areas have grassland but no grazing-animal feed intake to
      hand the land forward to."
  ))
  invisible(dropped)
}

# Surface grazing land handed to animals that fed but produced no eligible
# output item (e.g. no meat or milk under `products = "meat_milk"`): the
# product-output join cannot place it on any traded item, so it is set
# aside rather than silently conserved. Reported, never hidden.
.warn_unattributed_output_land <- function(land_by_animal, joined) {
  total <- sum(land_by_animal$land_animal, na.rm = TRUE)
  if (total <= 0) {
    return(invisible(NULL))
  }
  dropped <- joined |>
    dplyr::filter(is.na(.data$item_cbs_code)) |>
    dplyr::distinct(
      .data$year,
      .data$polity_code,
      .data$live_anim_code,
      .data$land_animal
    )
  lost <- sum(dropped$land_animal, na.rm = TRUE)
  if (lost <= 0) {
    return(invisible(NULL))
  }
  areas <- length(unique(dropped$polity_code))
  cli::cli_warn(c(
    "!" = "{round(100 * lost / total, 1)}% of grazing land is fed to
      animals in {areas} countr{?y/ies} that produced no eligible output
      item and cannot be attributed to a product.",
    "i" = "These grazing animals had forage intake but no matching
      production of the selected products to hand the land forward to."
  ))
  invisible(dropped)
}
