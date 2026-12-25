# End-to-end SJOS-N assembly (Module 5, Task 5.1). Composes the Safe and Just
# Operating Space for nitrogen modules into one named list of analysis-output
# tables from a single coherent set of inputs. The point of this driver is
# consistency: the same nitrogen balance feeds both the surplus surface and the
# process-based pathway boundary; the same nourishment normalization feeds both
# the 2-way classification and the per-capita boundary scatter; and the one
# country-aggregated surplus-mode exceedance feeds the classification, the
# footprint extension and the trade footprint. No module function is modified
# here: this file only wires them together, so a genuine composition mismatch
# (a column two modules disagree on, an empty join) surfaces as a failure rather
# than being papered over.
#
# The heavy real inputs (the gridded balance, the Schulte-Uebbing critical-N
# archive, the commodity balances, the multi-regional IO model) are absent in
# the tested environment, so every module is driven through its injected
# fixture: `data` supplies each module's inputs, and `example = TRUE` swaps in a
# single coherent fixture set (R/toy_examples.R) whose grid keys, country codes
# and years line up so no join is empty. The footprint is traced through the
# documented `data$fp_flows` seam of build_sjos_n_footprint() (a domestic-closure
# test double for the IO model) so the extension total is conserved end to end.
# Real calls never fabricate domestic closure: they require an IO model or
# explicitly supplied pre-traced flows.

#' Assemble the end-to-end SJOS-N output tables.
#'
#' @description
#' Composes the Safe and Just Operating Space for nitrogen (SJOS-N) modules into
#' a named list of analysis-output tables from one coherent set of inputs. The
#' gridded soil-surface nitrogen surplus ([calculate_n_surplus()]) is compared to
#' the Schulte-Uebbing critical nitrogen layer for the surplus-mode boundary
#' ([build_n_boundary_exceedance()], at grid and country resolution) and the same
#' balance's process-based losses are routed to their medium-specific critical
#' loads for the pathway boundary ([build_n_pathway_exceedance()]). The
#' nourishment axis ([build_food_supply()] then [normalize_nourishment()]) is
#' crossed with the country-aggregated exceedance into the 2-way classification
#' ([classify_sjos_n()]) and, via the per-capita anthropogenic reactive nitrogen
#' ([build_n_percapita()]), into the boundary-versus-nourishment scatter
#' ([build_n_boundary_percapita()]). The country exceedance finally becomes an
#' embodied-nitrogen trade footprint ([build_sjos_n_footprint()]), which carries
#' the producer's classes (`origin_classes`, the per-crop classification) and
#' the consuming country's nourishment class (`target_nourish`, joined on
#' `target_area` and `year` from the same nourishment table). The driver joins
#' no consumer boundary class: that is a country-year class decided after
#' aggregation, which a caller supplies to [build_sjos_n_footprint()] directly.
#'
#' The same nitrogen balance feeds the surplus and the pathway boundaries, the
#' same nourishment feeds the classification and the scatter, and the one
#' country exceedance feeds the classification, the footprint extension and the
#' footprint: consistency is enforced by construction. When `example = TRUE`, a
#' single coherent fixture set drives the whole chain without any real data.
#'
#' @param data Named list of injected module inputs. When `example = FALSE` it
#'   must carry a `balance` ([build_nitrogen_balance()] output), a `critical`
#'   ([read_critical_n()] critical surplus), a `critical_loads` list (the three
#'   medium critical loads for the pathway boundary), `cbs_food` and
#'   `n_inputs`, and optionally `population` (read with [read_population()]
#'   at its own default composition over the years of `cbs_food` and
#'   `n_inputs` when absent; inject a table to use any other source),
#'   `biomass_coefs` / `items_full` for the food supply,
#'   optional `fbs_coverage` passed to [build_food_supply()] to stamp
#'   `food_balance_source` (`"fbs_anchored"` vs `"whep_assembled"`) and to
#'   support `non_fbs = "exclude"`,
#'   `manure_mgmt_nh3_n_t` for the pathway boundary when
#'   `nh3_source = "total_agricultural"`, `critical_binding` (a
#'   [build_critical_n_binding()] table for the `boundary_land_use` scope, whose
#'   `binding_threshold` is then carried into the grid boundary; absent, the
#'   column is `NA`), and either an `io` model or
#'   `fp_flows` for the footprint. A real call without either source aborts
#'   rather than fabricating a domestic-only footprint. `grassland` is the
#'   [build_n_boundary_exceedance()] grassland-split input, only used and
#'   only optional when `boundary_land_use = "all"` and
#'   `grassland_split = "image_density"` (see `grassland_split`); a real call
#'   without it and without `critical` to build it from aborts rather than
#'   guessing a var/threshold to match.
#'   Defaults to `list()`.
#' @param surplus_method Surplus definition passed to [calculate_n_surplus()],
#'   `"harvest_removal"` (default) or `"full_balance"`.
#' @param boundary_land_use Land-use scope stamp passed to
#'   [build_n_boundary_exceedance()], `"ara"` (default, the robust historical
#'   comparison) or `"all"` (cropland and intensive grassland compared like
#'   for like against the critical allowance, extensive grassland against
#'   IMAGE's 2010 budget; see `grassland_split`) (issue #1285).
#' @param grassland_split Grassland treatment passed to
#'   [build_n_boundary_exceedance()], used only when
#'   `boundary_land_use = "all"`: `"image_density"` (default) splits each
#'   cell into a managed and an extensive component, `"none"` compares one
#'   cell pressure with the deposited `"all"`-scope allowance. Under
#'   `"image_density"`, `data$grassland` is used when supplied (its four
#'   elements, see [build_n_boundary_exceedance()]); otherwise it is built
#'   from [build_grassland_intensity_classes()], the IMAGE 2010 extensive
#'   budget, and the `"ara"`/`"igl"` critical layers matched to
#'   `data$critical`'s own var and threshold. Ignored (no extra reads) when
#'   `boundary_land_use` is not `"all"`.
#' @param nh3_source Air-pressure scope passed to [build_n_pathway_exceedance()],
#'   `"soil"` (default) or `"total_agricultural"`.
#' @param footprint_category Which per-crop nitrogen mass the footprint traces,
#'   `"exceedance"` (default), `"within_boundary"` or `"production"`.
#' @param nourishment_thresholds Which band the "just" axis classifies against:
#'   `"composed"` (default) builds it per country and year from
#'   [build_nourishment_band()]'s four sourced terms, or `"flat"` restores the
#'   retired 62.1 / 85.05 pair. `"flat"` survives for continuity and
#'   sensitivity only: of its five underlying numbers only the 46 g/cap/day
#'   floor was ever sourced, and the 1.35 multiplier behind both bounds was a
#'   preliminary presentation figure (whep#753).
#' @param nourishment_band Named list of options for the composed band, ignored
#'   when `nourishment_thresholds = "flat"`. `quality_method` and
#'   `quality_variant` select the protein-quality tier and its bracket
#'   ([build_protein_quality()]); `wedge_method` and `wedge_coverage` select the
#'   loss wedge ([build_loss_wedge()]); `shortfall`, `ceiling` and
#'   `requirement_sd` go to [build_nourishment_band()] itself, and `ceiling` is
#'   the sensitivity knob the band's own documentation asks callers to sweep.
#'   An option this list does not name **aborts** rather than being ignored, so
#'   a mistyped knob cannot silently run the default and be reported as a
#'   sensitivity. Defaults to `list()`, which leaves every builder on its own
#'   default.
#' @param negative_critical Treatment of cells whose critical surplus is below
#'   zero, passed to [build_n_boundary_exceedance()]: `"keep"` (default, as the
#'   source) or `"clamp"` (zero allowance, a declared departure from
#'   Schulte-Uebbing et al. 2022). It reaches the grid and country boundary and
#'   through them the classification and the footprint, and is stamped as
#'   `negative_critical` in both boundary tables, in `sjos_class` and in both
#'   footprint tables.
#' @param country_table If `TRUE`, add the `country_table` element (see
#'   Value): the grid exceedance summarised to a country-year table by
#'   [build_n_boundary_country()], with the country boundary side crossed with
#'   the nourishment class. It needs the agricultural land area, taken from
#'   `data$ag_land` (a [build_ag_land_support()] table) or, when absent, read
#'   with [build_ag_land_support()] for the years of the balance. Defaults to
#'   `FALSE`, which leaves every other element as it was.
#' @param beyond_share_cut Share of a country's positive surplus above which it
#'   is on the `"Exceedance"` side, passed to [build_n_boundary_country()]; used
#'   only when `country_table = TRUE`. Defaults to `0.5`, a WHEP criterion.
#' @param include Which optional elements to return: any of `"pathway"`
#'   (`boundary_pathway`), `"scatter"`, `"footprint"` and `"band"`
#'   (`nourishment_band`). Defaults to the first three. An element left out is
#'   absent from the result, and for the first three its inputs are not needed:
#'   without `"pathway"` no `data$critical_loads`, without `"scatter"` no
#'   `data$n_inputs`, and without `"footprint"` no `data$io` or
#'   `data$fp_flows`. `"band"` returns the composed band the nourishment axis
#'   was classified against, which is built either way, and needs
#'   `nourishment_thresholds = "composed"`. The surplus boundary, the
#'   nourishment axis and the classification are always built, and are the
#'   same whichever elements are included.
#' @param non_fbs Treatment of `"whep_native"` polity-years with no FAOSTAT
#'   Food Balance Sheet behind their commodity balance, passed to
#'   [build_food_supply()]: `"keep"` (default, keeps every polity-year with
#'   its `food_balance_source` and `food_item_count` stamps) or `"exclude"`
#'   (drops `"whep_assembled"` polity-years; requires `data$fbs_coverage`).
#' @param example If `TRUE`, drive the whole chain from the coherent fixture set
#'   instead of `data`. Defaults to `FALSE`.
#' @return A named list of SJOS-N output tables: `surplus` (per-crop gridded
#'   surplus), `boundary_surplus` (a list with the `grid` and `country`
#'   surplus-mode exceedance), `boundary_pathway` (the pathway-mode exceedance
#'   with `binding_boundary`), `nourishment` (per-capita food supply with the
#'   normalized adequacy score and class), `scatter` (the per-capita boundary
#'   versus nourishment points; it and `nourishment` carry
#'   `method_population`, `"read_population"` or `"supplied"`), `sjos_class`
#'   (the 2-way classification) and `footprint` (a list with the `fp_all` and
#'   `fp_food` embodied-nitrogen footprints, both carrying `target_nourish`,
#'   and `target_class_diag`, the per-year count of flows whose consumer
#'   country-year has no nourishment class). The boundary tables,
#'   `sjos_class` and both footprint tables carry `negative_critical`. With
#'   `country_table = TRUE` the list also holds `country_table`, the
#'   [build_n_boundary_country()] result (a list with the `country` and
#'   `diagnostics` tables). With `"band"` in `include` it holds
#'   `nourishment_band`, the [build_nourishment_band()] table the nourishment
#'   axis used (floor, ceiling, prevalences and the `people_under` and
#'   `people_over` headcounts per country and year). Elements left out of
#'   `include` are absent.
#' @export
#' @examples
#' build_sjos_nitrogen(example = TRUE)
build_sjos_nitrogen <- function(
  data = list(),
  surplus_method = "harvest_removal",
  boundary_land_use = "ara",
  grassland_split = c("image_density", "none"),
  nh3_source = "soil",
  footprint_category = "exceedance",
  nourishment_thresholds = c("composed", "flat"),
  nourishment_band = list(),
  negative_critical = c("keep", "clamp"),
  country_table = FALSE,
  beyond_share_cut = 0.5,
  include = c("pathway", "scatter", "footprint"),
  non_fbs = c("keep", "exclude"),
  example = FALSE
) {
  if (!rlang::is_bool(example)) {
    cli::cli_abort("{.arg example} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!rlang::is_bool(country_table)) {
    cli::cli_abort(
      "{.arg country_table} must be {.code TRUE} or {.code FALSE}."
    )
  }
  surplus_method <- rlang::arg_match(
    surplus_method,
    c("harvest_removal", "full_balance")
  )
  boundary_land_use <- rlang::arg_match(
    boundary_land_use,
    c("ara", "all", "igl")
  )
  grassland_split <- rlang::arg_match(grassland_split)
  nh3_source <- rlang::arg_match(
    nh3_source,
    c("soil", "total_agricultural")
  )
  footprint_category <- rlang::arg_match(
    footprint_category,
    c("exceedance", "within_boundary", "production")
  )
  nourishment_thresholds <- rlang::arg_match(nourishment_thresholds)
  negative_critical <- rlang::arg_match(negative_critical)
  non_fbs <- rlang::arg_match(non_fbs)
  include <- rlang::arg_match(
    include,
    c("pathway", "scatter", "footprint", "band"),
    multiple = TRUE
  )
  if ("band" %in% include && nourishment_thresholds == "flat") {
    cli::cli_abort(
      "{.code include = \"band\"} needs the composed band; the flat pair has
       no band to return."
    )
  }
  band_opts <- .sjos_band_options(nourishment_band)
  if (!example && (!is.list(data) || is.data.frame(data))) {
    cli::cli_abort("{.arg data} must be a named list of input tables.")
  }
  data <- if (example) .sjos_n_example_data() else data
  entered <- .sjos_enter_data(data)
  data <- entered$data
  opts <- list(
    surplus_method = surplus_method,
    boundary_land_use = boundary_land_use,
    grassland_split = grassland_split,
    negative_critical = negative_critical,
    nh3_source = nh3_source,
    footprint_category = footprint_category,
    nourishment_thresholds = nourishment_thresholds,
    nourishment_band = band_opts,
    country_table = country_table,
    beyond_share_cut = beyond_share_cut,
    non_fbs = non_fbs,
    example = example
  )
  surplus <- calculate_n_surplus(
    data[["balance"]],
    method = opts$surplus_method
  )
  boundary <- .sjos_boundary_surplus(surplus, data, opts)
  # `[[` not `$`: `data$population` partially matches `data$population_age`
  # when the caller left `population` out, and would divide by the age table.
  method_population <- if (is.null(data[["population"]])) {
    "read_population"
  } else {
    "supplied"
  }
  data[["population"]] <- data[["population"]] %||%
    .sjos_read_population(data, include_scatter = "scatter" %in% include)
  axis <- .sjos_nourishment(data, opts)
  nourishment <- axis$table
  sjos_class <- classify_sjos_n(boundary$country, nourishment) |>
    whep_carry_access(boundary$country, nourishment)
  # Each optional element is built only when included, so its inputs are only
  # needed then; the order of the result stays the same either way.
  out <- list(
    surplus = surplus,
    boundary_surplus = boundary,
    boundary_pathway = if ("pathway" %in% include) {
      .sjos_boundary_pathway(data, opts)
    },
    nourishment = dplyr::mutate(
      nourishment,
      method_population = .env$method_population
    ),
    nourishment_band = if ("band" %in% include) axis$band,
    scatter = if ("scatter" %in% include) {
      .sjos_scatter(data, nourishment) |>
        dplyr::mutate(method_population = .env$method_population)
    },
    sjos_class = .sjos_stamp_critical(sjos_class, opts),
    footprint = if ("footprint" %in% include) {
      .sjos_footprint(
        boundary$country,
        data,
        opts,
        sjos_class,
        nourishment
      ) |>
        purrr::modify_at(
          c("fp_all", "fp_food"),
          \(x) .sjos_stamp_critical(x, opts)
        )
    }
  )
  excluded <- c(
    pathway = "boundary_pathway",
    scatter = "scatter",
    footprint = "footprint",
    band = "nourishment_band"
  )
  out <- out[setdiff(names(out), excluded[setdiff(names(excluded), include)])]
  if (opts$country_table) {
    out <- c(
      out,
      list(
        country_table = .sjos_country_table(
          boundary$grid,
          surplus,
          data,
          nourishment,
          opts
        )
      )
    )
  }
  .sjos_exit_result(out, entered)
}

# ---- Private helpers -------------------------------------------------------

# Convert data.table inputs to plain tibbles at Boundary 1 without mutating
# caller memory or leaking `.internal.selfref`, preserving restricted access.
.sjos_as_tibble <- function(x) {
  if (!data.table::is.data.table(x)) {
    return(x)
  }
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x)
}

.sjos_normalize_tables <- function(data) {
  if (length(data) == 0L) {
    return(data)
  }
  purrr::imap(data, \(val, nm) {
    if (data.table::is.data.table(val)) {
      return(.sjos_as_tibble(val))
    }
    if (nm %in% c("critical_loads", "grassland") && is.list(val)) {
      return(purrr::map(val, .sjos_as_tibble))
    }
    val
  })
}

# Boundary-1 entry/exit normalisers for legacy `area_code` inputs (including
# `example = TRUE` fixtures in R/toy_examples.R) so all internal SJOS-N
# helpers operate strictly on `polity_code`.
.sjos_enter_data <- function(data) {
  data <- .sjos_normalize_tables(data)
  core_slots <- c(
    "balance",
    "cbs_food",
    "n_inputs",
    "population",
    "population_age",
    "ag_land",
    "manure_mgmt_nh3_n_t",
    "pasture_ha",
    "grassland_ha",
    "cattle_heads",
    "ruminant_heads"
  )
  aux_slots <- c(
    "habitual_cv",
    "dispersion",
    "protein_supply",
    "fbs_coverage"
  )
  slots <- c(core_slots, aux_slots)
  entered <- purrr::map(
    rlang::set_names(slots),
    \(nm) if (.nb_has_geo_key(data[[nm]])) .nb_enter_polity(data[[nm]])
  ) |>
    purrr::compact()
  data[names(entered)] <- purrr::map(entered, "data")
  core_entered <- entered[intersect(names(entered), core_slots)]
  ref_entered <- if (length(core_entered) > 0L) core_entered else entered
  had_polity <- any(purrr::map_lgl(ref_entered, \(e) !isTRUE(e$legacy)))
  is_legacy <- !had_polity &&
    any(purrr::map_lgl(ref_entered, \(e) isTRUE(e$legacy)))
  maps <- purrr::map(entered, "map")
  list(
    data = data,
    legacy = is_legacy,
    map = do.call(.nb_merge_polity_maps, maps)
  )
}

.sjos_exit_tbl <- function(x, entered) {
  if (!is.data.frame(x) || !rlang::has_name(x, "polity_code")) {
    return(.sjos_as_tibble(x))
  }
  x_tbl <- .sjos_as_tibble(x)
  had_rep <- rlang::has_name(x_tbl, "reporting_polity_code") &&
    !rlang::has_name(x_tbl, "polity_area_code")
  out <- .nb_exit_polity(x_tbl, entered)
  if (had_rep) {
    out <- out |>
      dplyr::select(-dplyr::any_of(.reporting_polity_cols())) |>
      .add_reporting_polity_columns()
  }
  whep_carry_access(out, x)
}

.sjos_exit_fp_col <- function(fp, pol_col, area_col, entered) {
  if (!rlang::has_name(fp, pol_col)) {
    return(fp)
  }
  .nb_exit_polity(fp, entered, polity_col = pol_col, area_col = area_col) |>
    whep_carry_access(fp)
}

.sjos_exit_fp <- function(fp, entered) {
  if (!is.data.frame(fp)) {
    return(fp)
  }
  .sjos_as_tibble(fp) |>
    .sjos_exit_fp_col("target_polity_code", "target_area", entered) |>
    .sjos_exit_fp_col("origin_polity_code", "origin_area", entered) |>
    whep_carry_access(fp)
}

.sjos_exit_result <- function(out, entered) {
  if (!isTRUE(entered$legacy)) {
    return(out)
  }
  top <- intersect(
    c(
      "surplus",
      "boundary_pathway",
      "nourishment",
      "nourishment_band",
      "scatter",
      "sjos_class"
    ),
    names(out)
  )
  out[top] <- purrr::map(out[top], .sjos_exit_tbl, entered = entered)
  if (!is.null(out$boundary_surplus)) {
    out$boundary_surplus$grid <- .sjos_exit_tbl(
      out$boundary_surplus$grid,
      entered
    )
    out$boundary_surplus$country <- .sjos_exit_tbl(
      out$boundary_surplus$country,
      entered
    )
  }
  if (!is.null(out$country_table)) {
    ctry <- .sjos_exit_tbl(out$country_table$country, entered)
    if (is.data.frame(ctry) && rlang::has_name(ctry, "area_code")) {
      ctry <- dplyr::arrange(ctry, .data$year, .data$area_code) |>
        whep_carry_access(ctry)
    }
    out$country_table$country <- ctry
    if (!is.null(out$country_table$grid)) {
      out$country_table$grid <- .sjos_exit_tbl(
        out$country_table$grid,
        entered
      )
    }
  }
  if (!is.null(out$footprint)) {
    out$footprint$fp_all <- .sjos_exit_fp(out$footprint$fp_all, entered)
    out$footprint$fp_food <- .sjos_exit_fp(out$footprint$fp_food, entered)
  }
  out
}

# The country-year table from the grid boundary of this run. The nourishment
# class is the same table the classification used, one row per country-year,
# so the country boundary side and the class cannot come from different
# bands. `data$ag_land` is read from the land-support builder only when it is
# not injected, like the population.
.sjos_country_table <- function(grid, surplus, data, nourishment, opts) {
  ag_land <- data[["ag_land"]] %||%
    build_ag_land_support(years = unique(surplus$year))
  nour_keys <- dplyr::distinct(
    nourishment,
    .data$year,
    .data$polity_code,
    .data$nourish
  ) |>
    whep_carry_access(nourishment)
  res <- build_n_boundary_country(
    exceedance = grid,
    surplus = surplus,
    ag_land = ag_land,
    nourishment = nour_keys,
    beyond_share_cut = opts$beyond_share_cut
  )
  purrr::map(
    res,
    \(x) whep_carry_access(x, grid, surplus, ag_land, nourishment)
  )
}

# Every table downstream of the surplus boundary records how negative critical
# surpluses were treated, so a classification or footprint cannot be read
# without it. Stamped on the returned tables only: the classification passed
# to the footprint keeps the column set classify_sjos_n() produces.
.sjos_stamp_critical <- function(x, opts) {
  .sjos_as_tibble(x) |>
    dplyr::mutate(negative_critical = .env$opts$negative_critical) |>
    whep_carry_access(x)
}

# The one denominator both per-capita axes divide by (#484): the nourishment
# supply and the anthropogenic-N scatter, read once over every year either
# covers so the two cannot be divided by different tables. It takes
# read_population()'s own default composition rather than choosing one here,
# so the choice of source lives in one place (#1133) and a caller who wants
# another injects `data$population`.
.sjos_read_population <- function(data, include_scatter = TRUE) {
  cbs_food <- data[["cbs_food"]]
  n_inputs <- if (isTRUE(include_scatter)) data[["n_inputs"]] else NULL
  cbs_years <- if (is.data.frame(cbs_food)) cbs_food[["year"]] else NULL
  ni_years <- if (is.data.frame(n_inputs)) n_inputs[["year"]] else NULL
  raw_years <- c(cbs_years, ni_years)
  years <- if (is.numeric(raw_years)) {
    sort(unique(as.integer(raw_years[is.finite(raw_years)])))
  } else {
    integer()
  }
  if (length(years) == 0L) {
    if (!is.data.frame(cbs_food) && !is.data.frame(n_inputs)) {
      cli::cli_abort(
        "{.field data$cbs_food} must be a data frame to resolve population
         years."
      )
    }
    return(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        population = numeric()
      ) |>
        whep_carry_access(cbs_food, n_inputs)
    )
  }
  pop <- read_population(years = years)
  pop |>
    .ensure_polity_key() |>
    dplyr::select("year", "polity_code", "population") |>
    whep_carry_access(pop)
}

# Validate that `surplus` resolves to one explicit finite integer year before
# triggering any disk reads or boundary calculations.
.sjos_actual_year <- function(surplus) {
  raw <- if (is.data.frame(surplus)) surplus[["year"]] else NULL
  if (is.null(raw)) {
    cli::cli_abort(
      "The SJOS-N driver requires one explicit actual-pressure year per run."
    )
  }
  if (is.numeric(raw) && any(is.nan(raw))) {
    cli::cli_abort(
      "The SJOS-N driver requires finite integer actual-pressure years."
    )
  }
  non_na <- raw[!is.na(raw)]
  if (
    !is.numeric(non_na) ||
      any(
        !is.finite(non_na) |
          non_na != trunc(non_na) |
          abs(non_na) > .Machine$integer.max
      )
  ) {
    cli::cli_abort(
      "The SJOS-N driver requires finite integer actual-pressure years."
    )
  }
  years <- unique(as.integer(non_na))
  if (length(years) != 1L) {
    cli::cli_abort(
      "The SJOS-N driver requires one explicit actual-pressure year per run."
    )
  }
  years
}

# The surplus-mode boundary at both grid (the per-crop map table Module 4 keys
# on) and country (the aggregate the classification and footprint consume). The
# grid boundary is computed once and aggregated directly onto the country key
# via `.nbx_resolve()` so both resolutions are guaranteed identical without
# running `build_n_boundary_exceedance()` twice.
.sjos_boundary_surplus <- function(surplus, data, opts) {
  .sjos_actual_year(surplus)
  grassland <- .sjos_resolve_grassland(surplus, data, opts)
  grid <- .sjos_exceedance(surplus, data, opts, "grid", grassland) |>
    whep_carry_access(
      surplus,
      data[["critical"]],
      data[["critical_binding"]],
      grassland
    )
  list(
    grid = grid,
    country = .sjos_country_from_grid(grid, surplus)
  )
}

.sjos_country_from_grid <- function(grid, surplus) {
  if (!is.data.frame(grid) || ncol(grid) == 0L) {
    return(.sjos_as_tibble(grid))
  }
  grid_tbl <- .sjos_as_tibble(grid)
  entered <- if (
    rlang::has_name(grid_tbl, "area_code") &&
      !rlang::has_name(grid_tbl, "polity_code") &&
      rlang::has_name(grid_tbl, "year")
  ) {
    .nb_enter_polity(grid_tbl)
  } else {
    list(data = grid_tbl, legacy = FALSE, map = NULL)
  }
  out <- .nbx_resolve(entered$data, "country")
  out <- .nb_exit_polity(out, entered)
  .add_polity_columns_if_keyed(out) |>
    whep_carry_access(grid, surplus)
}

# One surplus-mode exceedance call, parameterised by resolution. The clamp
# choice, the optional binding table and the grassland-split inputs come from
# the same opts/data for both resolutions, so the grid and country boundaries
# cannot diverge on them. grassland_split and grassland are forwarded as-is:
# build_n_boundary_exceedance() itself ignores both outside `land_use =
# "all"`, so passing them through for `"ara"`/`"igl"` triggers no extra read
# and changes nothing.
.sjos_exceedance <- function(surplus, data, opts, resolution, grassland) {
  actual_year <- .sjos_actual_year(surplus)
  build_n_boundary_exceedance(
    surplus = surplus,
    critical = data[["critical"]],
    land_use = opts$boundary_land_use,
    resolution = resolution,
    metric = "surplus",
    actual_year = actual_year,
    critical_reference_year = 2010L,
    grassland_split = opts$grassland_split,
    grassland = grassland %||% list(classes = NULL, extensive_budget = NULL),
    negative_critical = opts$negative_critical,
    binding = data[["critical_binding"]]
  )
}

# Resolve the grassland-split inputs once for a boundary_surplus call: NULL
# (no read at all) unless the split is actually requested
# (`boundary_land_use = "all"` and `grassland_split = "image_density"`, the
# only combination build_n_boundary_exceedance() itself does anything with).
# An injected data$grassland is used as-is -- its four elements are checked by
# build_n_boundary_exceedance() itself, not re-validated here; otherwise the
# real inputs are assembled from data$critical.
.sjos_resolve_grassland <- function(surplus, data, opts) {
  if (
    opts$boundary_land_use != "all" || opts$grassland_split != "image_density"
  ) {
    return(NULL)
  }
  data[["grassland"]] %||% .sjos_grassland_inputs(surplus, data)
}

# Assemble the real "image_density" grassland-split inputs when the caller did
# not inject data$grassland: the reclassification-through-time table
# (build_grassland_intensity_classes()) for the surplus's own year(s), the
# IMAGE 2010 extensive budget (.critical_n_extensive_budget() over
# .critical_n_grassland_layers()), and the "ara"/"igl" critical layers read at
# the same var and threshold as data$critical, so they are the same published
# surface build_n_boundary_exceedance() checks them against
# (.nbx_check_layer_consistency()). Never guesses a var/threshold of its own:
# without data$critical there is nothing to match ara/igl to, so this aborts
# rather than reading a default that could silently disagree with the "all"
# layer already in use.
.sjos_single_meta <- function(df, col) {
  vals <- unique(df[[col]])
  if (
    length(vals) != 1L ||
      !is.character(vals) ||
      is.na(vals) ||
      !nzchar(vals)
  ) {
    cli::cli_abort(
      "{.field critical${col}} must have one single non-missing value."
    )
  }
  vals
}

.sjos_grassland_inputs <- function(surplus, data) {
  critical <- data[["critical"]]
  if (is.null(critical)) {
    cli::cli_abort(
      c(
        "{.arg boundary_land_use = \"all\"} with
         {.arg grassland_split = \"image_density\"} needs
         {.field data$critical} to match the {.val ara}/{.val igl} layers
         against.",
        i = "Supply {.field data$grassland} directly (its four elements), or
             {.field data$critical} so the split can build them from the real
             inputs."
      ),
      class = "whep_sjos_grassland_missing"
    )
  }
  .check_columns(critical, c("critical_var", "critical_threshold"), "critical")
  var <- .sjos_single_meta(critical, "critical_var")
  threshold <- .sjos_single_meta(critical, "critical_threshold")
  # Same method as data$critical: build_n_boundary_exceedance() refuses to
  # mix a deposited and a recomputed surface in one cell (#1291).
  method <- if (rlang::has_name(critical, "method_critical_n")) {
    .sjos_single_meta(critical, "method_critical_n")
  } else {
    "archive"
  }
  years <- .sjos_actual_year(surplus)
  root <- .critn_root_path(.resolve_critical_n_dir(NULL))
  list(
    classes = build_grassland_intensity_classes(years),
    extensive_budget = .critical_n_extensive_budget(
      .critical_n_grassland_layers(root)
    ),
    critical_ara = read_critical_n(
      var = var,
      threshold = threshold,
      land_use = "ara",
      method = method
    ),
    critical_igl = read_critical_n(
      var = var,
      threshold = threshold,
      land_use = "igl",
      method = method
    )
  )
}

# The pathway-mode boundary from the same balance, routing each process-based
# loss to its medium-specific critical load. The manure-management ammonia (only
# read for nh3_source = "total_agricultural") is forwarded as a focused list.
.sjos_boundary_pathway <- function(data, opts) {
  bal <- data[["balance"]]
  loads <- data[["critical_loads"]]
  manure <- data[["manure_mgmt_nh3_n_t"]]
  used_manure <- if (identical(opts$nh3_source, "total_agricultural")) {
    manure
  }
  build_n_pathway_exceedance(
    balance = bal,
    critical_loads = loads,
    nh3_source = opts$nh3_source,
    resolution = "grid",
    data = list(manure_mgmt_nh3_n_t = manure)
  ) |>
    whep_carry_access(bal, loads, used_manure)
}

# The nourishment "just" axis: per-capita food supply normalized to the adequacy
# score and Under/Adequate/Over class. This one table feeds both the 2-way
# classification and the per-capita boundary scatter.
#
# `nourishment_thresholds = "composed"` is the default and builds the band from
# its four sourced terms per country and year. `"flat"` restores the retired
# 46 x 1.35 / 63 x 1.35 pair, which survives only for continuity and
# sensitivity: of its five numbers only the 46 was ever sourced, and the 1.35
# behind both bounds was a preliminary presentation figure (whep#753).
#
# Building the band needs three inputs beyond the supply itself, and each falls
# back to its own reader when not injected, so a caller that has them can stay
# offline and a caller that does not still gets a band.
#
# Returns the normalized axis as `table` and the band it was classified
# against as `band` (NULL under the flat pair).
.sjos_food_data <- function(data) {
  keys <- c(
    "cbs_food",
    "population",
    "biomass_coefs",
    "items_full",
    "fbs_coverage",
    "fbs_protein_density"
  )
  data[intersect(keys, names(data))]
}

.sjos_nourishment <- function(data, opts) {
  supply <- build_food_supply(
    method = "whep_native",
    data = .sjos_food_data(data),
    non_fbs = opts$non_fbs
  )
  if (opts$nourishment_thresholds == "flat") {
    .sjos_warn_band_ignored(opts$nourishment_band)
    return(list(table = normalize_nourishment(supply), band = NULL))
  }
  band <- .sjos_band(data, supply, opts$nourishment_band)
  list(
    table = normalize_nourishment(supply, thresholds = band) |>
      whep_carry_access(supply, band),
    band = band
  )
}

# The four terms, assembled on the same country-years the supply covers. The
# per-item protein the wedge and the quality term both need is the column
# build_food_supply() forms and then collapses away, so it is re-formed here
# through the SAME nutrition lookup rather than a parallel one.
.sjos_band <- function(data, supply, band) {
  years <- sort(unique(supply$year))
  population_age <- data[["population_age"]] %||%
    read_wpp_population(by = "age_sex", years = years)
  protein_supply <- data[["protein_supply"]] %||% .sjos_protein_by_item(data)
  dispersion <- data[["dispersion"]] %||%
    build_intake_dispersion(
      data = list(habitual_cv = data[["habitual_cv"]]) |> purrr::compact(),
      years = years
    )
  rlang::exec(
    build_nourishment_band,
    data = list(
      requirement = build_protein_requirement(
        data = list(population_age = population_age)
      ),
      requirement_safe = build_protein_requirement(
        data = list(population_age = population_age),
        requirement = "safe"
      ),
      dispersion = dispersion,
      loss_wedge = .sjos_wedge(protein_supply, band),
      quality = .sjos_quality(protein_supply, band),
      supply = supply
    ),
    !!!.sjos_opt(band, c("shortfall", "ceiling", "requirement_sd"))
  ) |>
    whep_carry_access(
      supply,
      population_age,
      protein_supply,
      dispersion,
      data[["habitual_cv"]]
    )
}

# The band's selectable options, validated by NAME only. Nothing is defaulted
# here: an option the caller did not give is simply not passed on, so each
# builder's own default applies and the two cannot drift apart.
#
# An unrecognised name ABORTS. A sensitivity analysis is exactly the situation
# where a silently ignored knob is worst -- the run completes, the numbers move
# not at all, and the sweep is reported as showing insensitivity.
.sjos_band_options <- function(band) {
  if (!is.list(band) || is.data.frame(band)) {
    cli::cli_abort("{.arg nourishment_band} must be a named list.")
  }
  if (length(band) == 0L) {
    return(band)
  }
  known <- c(
    "quality_method",
    "quality_variant",
    "wedge_method",
    "wedge_coverage",
    "shortfall",
    "ceiling",
    "requirement_sd"
  )
  nms <- names(band) %||% rep("", length(band))
  unknown <- setdiff(nms, known)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{.arg nourishment_band} has unknown option{?s} {.val {unknown}}.",
      i = "Known option{?s}: {.val {known}}."
    ))
  }
  dups <- unique(nms[duplicated(nms)])
  if (length(dups) > 0L) {
    cli::cli_abort(
      "{.arg nourishment_band} has duplicate option{?s} {.val {dups}}."
    )
  }
  band
}

.sjos_opt <- function(band, keys) {
  band[intersect(names(band), keys)]
}

# The flat pair has no terms to configure, so band options do nothing there.
# Say so rather than dropping them: a sweep run against `"flat"` by accident
# would otherwise complete, move nothing, and read as insensitivity -- the same
# failure .sjos_band_options() aborts on, arriving by a different route. A
# warning and not an abort, because comparing flat against composed from one
# shared options list is a legitimate thing to do.
.sjos_warn_band_ignored <- function(band) {
  if (length(band) == 0L) {
    return(invisible())
  }
  given <- names(band)
  cli::cli_warn(c(
    "!" = "{.arg nourishment_thresholds} is {.val flat}, so the
           {length(band)} {.arg nourishment_band} option{?s} {.val {given}}
           {?does/do} nothing.",
    "i" = "The flat pair is two constants; only the composed band has terms to
           configure."
  ))
}

# Protein quality: tier 1a per-item digestibility by default, tier 1b class
# rates, or none. Selectable from the driver so the whole chain -- band,
# classification and headcounts -- moves with the tier rather than only the
# quality table.
.sjos_quality <- function(protein_supply, band) {
  args <- .sjos_opt(band, c("quality_method", "quality_variant"))
  names(args) <- c(
    quality_method = "method",
    quality_variant = "variant"
  )[names(args)]
  rlang::exec(
    build_protein_quality,
    data = list(protein_supply = protein_supply),
    !!!args
  )
}

.sjos_wedge <- function(protein_supply, band) {
  args <- .sjos_opt(band, c("wedge_method", "wedge_coverage"))
  names(args) <- c(
    wedge_method = "method",
    wedge_coverage = "coverage"
  )[names(args)]
  rlang::exec(
    build_loss_wedge,
    data = list(protein_supply = protein_supply),
    !!!args
  )
}

# Per-item protein tonnes, through build_food_supply()'s own nutrition lookup so
# the wedge and the quality term are weighted on exactly the supply the band is
# compared against.
.sjos_protein_by_item <- function(data) {
  cbs_food <- data[["cbs_food"]]
  if (!is.data.frame(cbs_food)) {
    cli::cli_abort("{.field data$cbs_food} must be a data frame.")
  }
  .check_columns(
    cbs_food,
    c("year", "polity_code", "item_cbs_code", "food_t"),
    "data$cbs_food"
  )
  cbs_tbl <- .sjos_as_tibble(cbs_food)
  items <- data[["items_full"]] %||% whep::items_full
  coefs <- data[["biomass_coefs"]] %||% whep::biomass_coefs
  joined <- cbs_tbl |>
    .food_join_nutrition(
      .food_nutrition_lookup(
        .sjos_as_tibble(items),
        .sjos_as_tibble(coefs),
        "edible_portion"
      )
    )
  if (nrow(joined) == 0L) {
    return(
      tibble::tibble(
        year = joined$year[0L],
        polity_code = joined$polity_code[0L],
        item_cbs_code = joined$item_cbs_code[0L],
        protein_t = numeric()
      ) |>
        whep_carry_access(cbs_food, items, coefs, joined)
    )
  }
  dt <- data.table::setDT(list(
    year = joined$year,
    polity_code = joined$polity_code,
    item_cbs_code = joined$item_cbs_code,
    protein_t = joined$food_t * joined$protein_frac_kgfm
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "polity_code", "item_cbs_code"),
    .SDcols = "protein_t"
  ]
  tibble::new_tibble(
    list(
      year = agg[["year"]],
      polity_code = agg[["polity_code"]],
      item_cbs_code = agg[["item_cbs_code"]],
      protein_t = agg[["protein_t"]]
    ),
    nrow = nrow(agg)
  ) |>
    whep_carry_access(cbs_food, items, coefs, joined)
}

# The per-capita boundary-versus-nourishment scatter: country anthropogenic
# reactive nitrogen per capita, normalized against the world per-capita
# planetary boundary and joined to the same nourishment normalization.
.sjos_scatter <- function(data, nourishment) {
  n_inputs <- data[["n_inputs"]]
  population <- data[["population"]]
  n_inputs |>
    build_n_percapita(population = population) |>
    build_n_boundary_percapita(
      nourishment = nourishment,
      population = population
    ) |>
    whep_carry_access(n_inputs, population, nourishment)
}

# The embodied-nitrogen trade footprint from the country exceedance. The
# producer side carries the per-crop classification; the consumer side carries
# the consuming country's nourishment class from the same nourishment table the
# classification used, so the two sides cannot be classified against different
# bands.
.sjos_footprint <- function(
  country_exc,
  data,
  opts,
  origin_classes,
  nourishment
) {
  io_model <- data[["io"]]
  res <- build_sjos_n_footprint(
    exceedance = country_exc,
    io = io_model,
    category = opts$footprint_category,
    data = .sjos_fp_data(
      country_exc,
      data,
      opts,
      origin_classes,
      dplyr::select(nourishment, "year", "polity_code", "nourish") |>
        whep_carry_access(nourishment)
    )
  )
  purrr::map(
    res,
    \(x) {
      whep_carry_access(
        x,
        country_exc,
        io_model,
        data[["fp_flows"]],
        origin_classes,
        nourishment
      )
    }
  )
}

# Resolve the footprint's tracing input: an injected IO model or explicitly
# injected pre-traced flows. Domestic closure is a fixture concern only and is
# supplied by .sjos_n_example_data(); silently creating it here would turn a
# real no-IO analysis into a false 100% domestic footprint.
.sjos_fp_data <- function(
  country_exc,
  data,
  opts,
  origin_classes,
  target_classes
) {
  classes <- list(
    origin_classes = origin_classes,
    target_classes = target_classes
  )
  if (!is.null(data[["io"]])) {
    return(classes)
  }
  if (!is.null(data[["fp_flows"]])) {
    return(c(list(fp_flows = data[["fp_flows"]]), classes))
  }
  if (isTRUE(opts$example)) {
    return(c(
      list(
        fp_flows = .sjos_fp_flows_fixture(
          country_exc,
          opts$footprint_category
        )
      ),
      classes
    ))
  }
  cli::cli_abort(c(
    "A real SJOS-N footprint requires an IO model or pre-traced flows.",
    i = "Supply {.field data$io} or {.field data$fp_flows}; domestic closure is
         available only through {.code example = TRUE}."
  ))
}

# A domestic-closure test double for the IO model: build the footprint extension
# from the country exceedance and assign every crop's nitrogen to domestic food
# consumption in its own country, so the traced total equals the extension total
# (conservation) and the per-crop item_cbs_code survives into the footprint.
.sjos_fp_flows_fixture <- function(country_exc, category) {
  ext <- build_n_exceedance_extension(country_exc, category = category)
  if (
    rlang::has_name(ext, "area_code") &&
      !rlang::has_name(ext, "polity_code")
  ) {
    out <- dplyr::transmute(
      ext,
      year = .data$year,
      origin_area = .data$area_code,
      origin_item = .data$item_cbs_code,
      target_area = .data$area_code,
      target_fd = "food",
      target_item = .data$item_cbs_code,
      value = .data$impact_u
    )
    return(whep_carry_access(out, ext, country_exc))
  }
  out <- dplyr::transmute(
    ext,
    year = .data$year,
    origin_polity_code = .data$polity_code,
    origin_item = .data$item_cbs_code,
    target_polity_code = .data$polity_code,
    target_fd = "food",
    target_item = .data$item_cbs_code,
    value = .data$impact_u
  )
  whep_carry_access(out, ext, country_exc)
}
