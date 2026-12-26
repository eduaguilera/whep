# Intensive/extensive grassland classes through time.
#
# IMAGE 2010 (the land-use map behind Schulte-Uebbing et al. 2022, Zenodo
# doi:10.5281/zenodo.6395016) classes every grassland cell as intensive or
# extensive. Those classes are livestock production systems -- mixed
# systems are intensive, pastoral systems extensive -- not a threshold on
# grazing density (SI, "Calculation of the spatial distribution of N inputs
# by manure and fertilizer"). IMAGE publishes the map for 2010 only.
#
# To move the map through time, each 2010 country's intensive share of
# grassland area is scaled by the trend in its national grazing density
# (livestock units per grassland ha, relative to 2010). That trend is a
# declared proxy for the trend in IMAGE's production-system split, not a
# measurement of it. Cells are then reclassified by rank: demotion drops the
# IMAGE-intensive cells with the least manure N per ha first, promotion
# adds the IMAGE-extensive cells with the most manure N per ha first, and
# the number of cells switched is the one whose intensive area lands
# nearest to the national target. The ranked reclassification is a rule
# constructed for WHEP with no published precedent (issue #1285). At 2010
# the density ratio is 1 and the classes equal the IMAGE map exactly.

# The exported name is fixed by the design (issue #1285) and is 33
# characters long.
# nolint start: object_length_linter.
#' Classify grassland cells as intensive or extensive through time
#'
#' @description
#' Moves the IMAGE 2010 intensive/extensive grassland map behind the
#' Schulte-Uebbing et al. (2022) critical-nitrogen archive (Zenodo
#' doi:10.5281/zenodo.6395016) through time, one row per 0.5-degree cell and
#' year. It is the class table the `land_use = "all"` comparison of
#' [build_n_boundary_exceedance()] consumes (issue #1285).
#'
#' Each cell belongs to its 2010 polity: the cell-polity support entry holding
#' the largest share of the cell (ties to the smallest polity code). The
#' national grazing density of a polity in a year is the livestock units of
#' grazer species it reported that year per hectare of WHEP grassland (pasture
#' plus rangeland) inside its territory. A cell's `density_ratio` is the
#' density of the polity its 2010 polity belonged to in the year, over the
#' density of that polity in 2010. Each 2010 polity's intensive share of IMAGE
#' grassland is scaled by the area-weighted mean ratio of its cells and clamped
#' to `[0, 1]`; cells are then switched by rank of 2010 manure N per hectare
#' until the intensive area is nearest the target (demotion from the
#' lowest-manure intensive cell up, promotion from the highest-manure extensive
#' cell down). At 2010 the ratio is 1 and the classes equal the IMAGE map.
#'
#' Livestock units are reported under the polity that existed in the year --
#' the USSR, not Russia, in 1961 -- while the present-day cell support carries
#' present-day polities. Each present-day polity is resolved to its reporting
#' polity in the year by walking `predecessor` and aggregate edges of
#' [polities] against the polities the livestock units are actually reported
#' under that year. A lineage answer that is a different interval of a polity
#' another present-day polity reports under itself is refused (it would book,
#' say, Belgium on the Netherlands). A polity still unresolved is placed on a
#' reporting polity whose published successors reach it (the Baltic states and
#' Belgium-Luxembourg), when exactly one does.
#' Grassland of a polity that resolves to no reporting polity enters no
#' denominator, and its cells keep their IMAGE class.
#'
#' A country's density is its own reporting polity's density in the years it
#' reports on its own (`density_basis = "own"`), and the shared bucket's
#' density if a caller supplies a folded bucket lineage (`"bucket"`). For the
#' years before it reported on its own, the country keeps its own level and
#' borrows only the trend of the polity its cells reported under
#' (`"chained_predecessor_trend"`): with `t0` the first later year the country
#' has a positive density and `t0_pred` the last year up to `t0 - 1` the
#' predecessor has one, `D_k(t) = D_k(t0) * D_pred(t) / D_pred(t0_pred)`.
#' Chains of successions are linked one step at a time from the present back
#' (Yugoslavia, then Serbia and Montenegro, then Serbia). A missing link
#' leaves the density, and the ratio, undefined. Densities are therefore read
#' for every year from the earliest requested one to the last year both the
#' livestock units and the grassland surface cover, not only the requested
#' years. Kazakhstan shows why: in 1961 the USSR's national density is six
#' times Kazakhstan's own 2010 density, so taking it as Kazakhstan's level
#' would promote most of Kazakhstan's grassland to intensive.
#'
#' Declared assumptions, each a constructed choice rather than a measurement:
#'
#' * IMAGE's classes are livestock production systems (mixed systems
#'   intensive, pastoral systems extensive), not a threshold on grazing
#'   density. The national density trend is a proxy for the trend in that
#'   split.
#' * The ranked reclassification has no published precedent (issue #1285).
#' * WHEP grassland in a cell with no IMAGE grassland is extensive, stamped
#'   `"no_image_grassland"` (maintainer decision 2026-09-24, issue #1285). Its
#'   allowance is applied downstream.
#' * Livestock units are the `"LU"` rows of [get_primary_production()] for
#'   the `animals_codes` "Grazers", from `liv_lu_coefs`, whose source is
#'   generic ("standard livestock unit definitions from FAO and European
#'   agricultural statistics"). Only density ratios are used, so the
#'   coefficients matter through changes in species mix alone.
#' * Chaining a successor onto its predecessor's trend is a constructed rule
#'   (maintainer decision 2026-09-24, issue #1285): it assumes the successor's
#'   density moved with its predecessor's before it reported on its own.
#' * A cell whose 2010 country has no finite, positive 2010 density, or whose
#'   polity has no density in the year, keeps its IMAGE class and is stamped
#'   `"image2010_fixed_no_density"`. So is an IMAGE grassland cell the
#'   crosswalk assigns to no country.
#'
#' @param years Integer vector of years to classify. 2010 is always read as
#'   the base of the density ratio; it is returned only when requested.
#' @param data Optional named list of injected inputs, each replacing its real
#'   read:
#'   * `stock_lu`: [get_primary_production()]-shaped rows with `year`,
#'     `polity_code` (or legacy `area_code`, resolved at Boundary 1),
#'     `item_prod_code`, `unit` and `value`. Default: that function from the
#'     earliest requested year (or 2010) to the last year of the grassland
#'     surface.
#'   * `gridded_pasture`: `lon`, `lat`, `year`, `pasture_ha`, `rangeland_ha`.
#'     Default: the parquet at `WHEP_GRIDDED_PASTURE_PATH` when set, else the
#'     `spatialize-gridded-pasture` pin.
#'   * `cell_polity`: `lon`, `lat`, `polity_code` (or legacy `area_code`,
#'     resolved at Boundary 1), `polity_frac`. Default: the support
#'     `cell_support` selects. An injected table replaces it and is stamped
#'     `"supplied"`.
#'   * `grassland_layers`: one row per IMAGE cell with `cell_id`, `lon`, `lat`,
#'     `a_crop_ha`, `a_gr_int_ha`, `a_gr_ext_ha`, `manure_int_n_kg`,
#'     `manure_ext_n_kg`, `image_class_2010` and `image_region`. Default: the
#'     critical-nitrogen archive, resolved as [read_critical_n()] resolves it.
#' @param cell_support The cell-to-country support:
#'   * `"year_aware"` (default): [build_cell_polity()] read at a present-day
#'     year from the polycell support, so `polity_frac` is the polity's share
#'     of the cell's measured land. It covers every land cell, coastal cells
#'     whose centre lies at sea included.
#'   * `"constant"`: the year-invariant `spatialize-cell-polity-fraction` pin
#'     (`WHEP_POLITY_FRACTION_PATH` overrides it). It is restricted to the
#'     LPJmL grid, so it gives no country to 2,643 IMAGE grassland cells
#'     holding 56.8 Mha (issue #1297); those keep their IMAGE class.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble, one row per cell and year, sorted by `cell_id` and
#'   `year`. Cells are those with IMAGE grassland plus those with WHEP
#'   grassland in any requested year. Columns:
#'   * `cell_id`: canonical 0.5-degree cell key.
#'   * `lon`, `lat`: cell centre, degrees.
#'   * `year`: calendar year.
#'   * `country_2010`: crosswalk area code holding the largest share of the
#'     cell; `NA` for a cell the crosswalk does not cover.
#'   * `image_region`: IMAGE region (1-26); `NA` outside the archive.
#'   * `a_crop_ha`: IMAGE 2010 cropland area, ha (0 outside the archive).
#'   * `grass_ha_image`: IMAGE 2010 intensive plus extensive grassland, ha
#'     (0 where IMAGE has none).
#'   * `whep_grass_ha`: WHEP pasture plus rangeland in the year, ha (0 where
#'     the surface carries none).
#'   * `image_class_2010`: `"intensive"`, `"extensive"`, or `NA` where IMAGE
#'     has no grassland.
#'   * `grassland_class`: `"intensive"` or `"extensive"`.
#'   * `density_ratio`: the cell's grazing-density ratio to 2010; `NA` where
#'     undefined.
#'   * `target_share`: the 2010 country's target intensive share; `NA` where
#'     undefined and for cells with no IMAGE grassland.
#'   * `method_grassland_split`: `"image2010_density_rank"`,
#'     `"image2010_fixed_no_density"` or `"no_image_grassland"`.
#'   * `density_basis`: how the 2010 country's density in the year was
#'     formed: `"own"`, `"chained_predecessor_trend"` or `"bucket"`; `NA`
#'     where the cell has no 2010 country or its code resolves to no
#'     reporting polity that year.
#'   * `method_cell_polity`: the cell support that assigned the countries:
#'     `"year_aware"`, `"constant"` or `"supplied"`.
#' @export
#' @examples
#' build_grassland_intensity_classes(example = TRUE)
build_grassland_intensity_classes <- function(
  years,
  data = list(),
  cell_support = c("year_aware", "constant"),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_grassland_intensity_classes())
  }
  cell_support <- rlang::arg_match(cell_support)
  years <- .gic_check_years(years)
  base_years <- sort(unique(c(years, .gic_base_year())))
  inputs <- .gic_inputs(data, base_years, cell_support)
  cells <- .gic_cells(inputs, years)
  lineage <- .gic_reporting_map(
    sort(unique(inputs$cell_polity$polity_code)),
    .gic_span_years(inputs),
    inputs$grazers
  )
  code_density <- .gic_code_density(
    lineage$map,
    .gic_polity_density(inputs, lineage)
  )
  ratios <- .gic_cell_ratios(cells, code_density, years)
  .gic_inform_unresolved(
    dplyr::filter(lineage$map, .data$year %in% base_years),
    cells
  )
  out <- .gic_classify(cells, ratios, inputs$pasture, years) |>
    dplyr::mutate(method_cell_polity = inputs$method_cell_polity)
  whep_carry_access(
    out,
    inputs$layers,
    inputs$grazers,
    inputs$cell_polity,
    inputs$pasture,
    data
  )
}
# nolint end

# Allowed IMAGE 2010 grassland classes.
.grassland_class_levels <- c("intensive", "extensive")

#' Reclassify IMAGE 2010 grassland cells by a national density trend.
#'
#' Pure engine: no I/O. For each 2010 country `k` and year `t`, the target
#' intensive share is `s_k(t) = s_k(2010) * m_k(t)`, clamped to `[0, 1]`,
#' where `m_k(t)` is the grassland-area-weighted mean of the finite
#' `density_ratio` over `k`'s cells. A country-year with no finite ratio is
#' undefined: its cells keep the IMAGE class, are stamped
#' `"image2010_fixed_no_density"`, and one `cli_inform()` (class
#' `whep_grassland_no_density`) names the countries.
#'
#' @param cells One row per IMAGE 2010 grassland cell: `cell_id`,
#'   `country_2010`, `grass_ha` (> 0), `image_class_2010` (`"intensive"` or
#'   `"extensive"`) and `manure_n_kg_ha` (manure N per ha of the cell's own
#'   class, the ranking key).
#' @param ratios One row per cell and year: `cell_id`, `year`,
#'   `density_ratio` (may be `NA`). Must cover every cell in every year.
#' @return A tibble, one row per row of `ratios`: `cell_id`, `year`,
#'   `country_2010`, `image_class_2010`, `grassland_class`, `density_ratio`,
#'   `target_share` (`NA` when undefined), `method_grassland_split`.
#' @noRd
.classify_grassland_cells <- function(cells, ratios) {
  .check_grassland_cells(cells)
  .check_grassland_ratios(ratios, cells)

  ranked <- .rank_grassland_cells(cells)
  targets <- .grassland_targets(ratios, ranked)
  .inform_no_density(targets)

  r_idx <- match(ratios$cell_id, ranked$cell_id)
  c2010 <- ranked$country_2010[r_idx]
  t_dt <- data.table::setDT(list(
    country_2010 = targets$country_2010,
    year = targets$year
  ))
  q_dt <- data.table::setDT(list(country_2010 = c2010, year = ratios$year))
  t_idx <- t_dt[q_dt, on = c("country_2010", "year"), which = TRUE]
  rows <- tibble::tibble(
    cell_id = ratios$cell_id,
    year = ratios$year,
    density_ratio = ratios$density_ratio,
    country_2010 = c2010,
    image_class_2010 = ranked$image_class_2010[r_idx],
    int_ha_2010 = ranked$int_ha_2010[r_idx],
    switch_rank = ranked$switch_rank[r_idx],
    cum_ha = ranked$cum_ha[r_idx],
    cum_prev_ha = ranked$cum_prev_ha[r_idx],
    defined = targets$defined[t_idx],
    target_share = targets$target_share[t_idx],
    target_ha = targets$target_ha[t_idx]
  ) |>
    .reclassify_ranked()
  ord <- order(rows$cell_id, rows$year)
  tibble::tibble(
    cell_id = rows$cell_id[ord],
    year = rows$year[ord],
    country_2010 = rows$country_2010[ord],
    image_class_2010 = rows$image_class_2010[ord],
    grassland_class = rows$grassland_class[ord],
    density_ratio = rows$density_ratio[ord],
    target_share = rows$target_share[ord],
    method_grassland_split = rows$method_grassland_split[ord]
  )
}

# Validate the static per-cell table.
.check_grassland_cells <- function(cells) {
  .check_columns(
    cells,
    c(
      "cell_id",
      "country_2010",
      "grass_ha",
      "image_class_2010",
      "manure_n_kg_ha"
    ),
    "cells"
  )
  bad_class <- setdiff(cells$image_class_2010, .grassland_class_levels)
  bad_area <- sum(!is.finite(cells$grass_ha) | cells$grass_ha <= 0)
  bad_manure <- sum(
    !is.finite(cells$manure_n_kg_ha) | cells$manure_n_kg_ha < 0
  )
  bad_key <- sum(is.na(cells$cell_id) | is.na(cells$country_2010))
  dup_ids <- sum(duplicated(cells$cell_id))
  problems <- c(
    x = if (nrow(cells) == 0) "{.arg cells} has no rows.",
    x = if (length(bad_class) > 0) {
      "Unknown {.field image_class_2010}: {.val {bad_class}}."
    },
    x = if (bad_area > 0) {
      "{bad_area} cell{?s} with {.field grass_ha} not finite and > 0."
    },
    x = if (bad_manure > 0) {
      "{bad_manure} cell{?s} with {.field manure_n_kg_ha} not finite >= 0."
    },
    x = if (bad_key > 0) "{bad_key} cell{?s} with a missing id or country.",
    x = if (dup_ids > 0) "{dup_ids} duplicated {.field cell_id}{?s}."
  )
  .abort_grassland_input(problems, "cells")
}

# Validate the per-cell-year density ratios against the cell table.
.check_grassland_ratios <- function(ratios, cells) {
  .check_columns(ratios, c("cell_id", "year", "density_ratio"), "ratios")
  unknown <- sum(!ratios$cell_id %in% cells$cell_id)
  dup_rows <- sum(duplicated(data.table::setDT(list(
    cell_id = ratios$cell_id,
    year = ratios$year
  ))))
  negative <- sum(is.finite(ratios$density_ratio) & ratios$density_ratio < 0)
  # Valid only once unknown cells and duplicates are ruled out.
  n_missing <- length(unique(ratios$year)) * nrow(cells) - nrow(ratios)
  problems <- c(
    x = if (anyNA(ratios$cell_id) || anyNA(ratios$year)) {
      "{.field cell_id} and {.field year} must not be missing."
    },
    x = if (unknown > 0) {
      "{unknown} ratio row{?s} for cells absent from {.arg cells}."
    },
    x = if (dup_rows > 0) "{dup_rows} duplicated cell-year row{?s}.",
    x = if (negative > 0) "{negative} negative {.field density_ratio}{?s}.",
    x = if (unknown == 0 && dup_rows == 0 && n_missing > 0) {
      "{n_missing} cell-year{?s} missing: every cell needs every year."
    }
  )
  .abort_grassland_input(problems, "ratios")
}

# Abort with every collected input problem, if any.
.abort_grassland_input <- function(problems, arg_name) {
  if (length(problems) == 0) {
    return(invisible(NULL))
  }
  header <- paste0(
    "Invalid {.arg ",
    arg_name,
    "} for grassland classification."
  )
  cli::cli_abort(
    c(header, problems),
    class = "whep_grassland_input",
    .envir = parent.frame()
  )
}

# Attach each cell's country totals and its position in the switch order.
# Within a country and class, cells are ordered by manure N per ha
# descending (ties: cell_id ascending). `cum_ha` is the area of the prefix
# ending at the cell, `cum_prev_ha` the prefix before it. For intensive
# cells the prefix is the set kept intensive; for extensive cells it is the
# set promoted.
.rank_grassland_cells <- function(cells) {
  int_ha <- data.table::fifelse(
    cells$image_class_2010 == "intensive",
    cells$grass_ha,
    0
  )
  dt <- data.table::data.table(
    cell_id = cells$cell_id,
    country_2010 = cells$country_2010,
    grass_ha = cells$grass_ha,
    image_class_2010 = cells$image_class_2010,
    manure_n_kg_ha = cells$manure_n_kg_ha,
    .int_ha = int_ha
  )
  dt[,
    c("total_ha", "int_ha_2010") := lapply(.SD, base::sum),
    by = "country_2010",
    .SDcols = c("grass_ha", ".int_ha")
  ]
  data.table::setorderv(
    dt,
    c("country_2010", "image_class_2010", "manure_n_kg_ha", "cell_id"),
    order = c(1L, 1L, -1L, 1L)
  )
  dt[,
    ("switch_rank") := seq_len(.N),
    by = c("country_2010", "image_class_2010")
  ]
  dt[,
    ("cum_ha") := lapply(.SD, cumsum),
    by = c("country_2010", "image_class_2010"),
    .SDcols = "grass_ha"
  ]
  n <- nrow(dt)
  cum_prev <- if (n > 0L) c(0, dt$cum_ha[-n]) else numeric(0L)
  cum_prev[dt$switch_rank == 1L] <- 0
  tibble::tibble(
    cell_id = dt$cell_id,
    country_2010 = dt$country_2010,
    grass_ha = dt$grass_ha,
    image_class_2010 = dt$image_class_2010,
    manure_n_kg_ha = dt$manure_n_kg_ha,
    total_ha = dt$total_ha,
    int_ha_2010 = dt$int_ha_2010,
    switch_rank = dt$switch_rank,
    cum_ha = dt$cum_ha,
    cum_prev_ha = cum_prev
  )
}

# National target per 2010 country and year. `target_ha` is computed as
# the clamp of int_ha_2010 * m rather than s(t) * total_ha: the two are
# equal in exact arithmetic, and the first reproduces the IMAGE intensive
# area bit-for-bit when m = 1.
.grassland_targets <- function(ratios, ranked) {
  idx <- match(ratios$cell_id, ranked$cell_id)
  fin <- is.finite(ratios$density_ratio)
  gh <- ranked$grass_ha[idx]
  dt <- data.table::setDT(list(
    country_2010 = ranked$country_2010[idx],
    year = ratios$year,
    finite_ha = data.table::fifelse(fin, gh, 0),
    ratio_ha = data.table::fifelse(fin, gh * ratios$density_ratio, 0)
  ))
  agg <- dt[,
    lapply(.SD, base::sum),
    by = c("country_2010", "year"),
    .SDcols = c("finite_ha", "ratio_ha")
  ]
  c_idx <- match(agg$country_2010, ranked$country_2010)
  tibble::tibble(
    country_2010 = agg$country_2010,
    year = agg$year,
    finite_ha = agg$finite_ha,
    ratio_ha = agg$ratio_ha,
    total_ha = ranked$total_ha[c_idx],
    int_ha_2010 = ranked$int_ha_2010[c_idx]
  ) |>
    .grassland_target_share()
}

# Turn the weighted ratio sums into the clamped target share and area.
.grassland_target_share <- function(country_years) {
  country_years |>
    dplyr::mutate(
      defined = .data$finite_ha > 0,
      mean_ratio = dplyr::if_else(
        .data$defined,
        .data$ratio_ha / .data$finite_ha,
        NA_real_
      ),
      target_share = pmin(
        1,
        pmax(0, .data$int_ha_2010 / .data$total_ha * .data$mean_ratio)
      ),
      target_ha = pmin(
        .data$total_ha,
        pmax(0, .data$int_ha_2010 * .data$mean_ratio)
      )
    ) |>
    dplyr::select(
      "country_2010",
      "year",
      "defined",
      "target_share",
      "target_ha"
    )
}

# Report the country-years with no finite density ratio, once.
.inform_no_density <- function(targets) {
  undefined <- dplyr::filter(targets, !.data$defined)
  if (nrow(undefined) == 0) {
    return(invisible(NULL))
  }
  codes <- sort(unique(undefined$country_2010))
  n_country <- length(codes)
  n_year <- length(unique(undefined$year))
  cli::cli_inform(
    c(
      "No grazing density for {n_country} countr{?y/ies} in
       {n_year} year{?s} ({nrow(undefined)} country-year{?s}).",
      "i" = "Their cells keep the IMAGE 2010 grassland class.",
      "i" = "{cli::qty(n_country)}2010 country code{?s}: {.val {codes}}."
    ),
    class = "whep_grassland_no_density"
  )
}

# Pick the switched prefix per country-year and stamp the method.
#
# Prefix areas A_k (intensive: cum_ha; extensive: int_ha_2010 + cum_ha)
# increase with k, so |A_k - T| falls and then rises. The nearest prefix is
# therefore the run of cells whose own step moves the area no further from
# T than the previous prefix did. Ties: `<=` extends the kept-intensive
# prefix (demotion keeps the longer one), `<` stops the promoted prefix
# (promotion takes the shorter one). The same predicates yield no switch
# when the target is on the other side of the 2010 area: every intensive
# step moves towards a larger T, and every extensive step moves away from a
# smaller T. `cumall()` keeps the chosen set a prefix of the rank order.
# The unimodality needs every step to change the running area in floating
# point: a cell smaller than the rounding step of the country total (~5e-7
# ha at 3.2e9 ha) would stall it. The smallest positive IMAGE grassland
# cell is 3.5e-5 ha, so the archive cannot trigger this.
.reclassify_ranked <- function(rows) {
  n <- nrow(rows)
  if (n == 0L) {
    rows$grassland_class <- character(0L)
    rows$method_grassland_split <- character(0L)
    return(rows)
  }
  dt <- data.table::as.data.table(rows)
  data.table::setorderv(
    dt,
    c("country_2010", "year", "image_class_2010", "switch_rank")
  )
  is_int <- dt$image_class_2010 == "intensive"
  offset <- data.table::fifelse(is_int, 0, dt$int_ha_2010)
  gap_now <- abs(offset + dt$cum_ha - dt$target_ha)
  gap_prev <- abs(offset + dt$cum_prev_ha - dt$target_ha)
  step_ok <- data.table::fifelse(
    is_int,
    gap_now <= gap_prev,
    gap_now < gap_prev
  )
  c2 <- dt$country_2010
  yr <- dt$year
  cl <- dt$image_class_2010
  grp_start <- if (n == 1L) {
    TRUE
  } else {
    c(TRUE, c2[-1L] != c2[-n] | yr[-1L] != yr[-n] | cl[-1L] != cl[-n])
  }
  grp_id <- cumsum(grp_start)
  bad <- is.na(step_ok) | !step_ok
  bad_cum <- cumsum(bad)
  starts <- which(grp_start)
  bad_before <- c(0L, bad_cum[starts[-1L] - 1L])
  in_prefix <- bad_cum == bad_before[grp_id]
  defined <- dt$defined
  data.table::set(
    dt,
    j = "grassland_class",
    value = data.table::fifelse(
      !defined,
      cl,
      data.table::fifelse(in_prefix, "intensive", "extensive")
    )
  )
  data.table::set(
    dt,
    j = "method_grassland_split",
    value = data.table::fifelse(
      defined,
      "image2010_density_rank",
      "image2010_fixed_no_density"
    )
  )
  tibble::new_tibble(as.list(dt), nrow = n)
}

# National grazing livestock density: livestock units of grazer species
# per hectare of national grassland, one row per country and year.

#' National grazing density, LU of grazers per ha of grassland.
#'
#' Sums livestock units (`unit == "LU"`) of the grazer item codes (see
#' `.grazer_item_codes()`) by `polity_code` and `year`, then divides by
#' national grassland area. A polity-year missing from one input carries
#' `NA` for that input's own quantity, and `grazing_density` is `NA`
#' wherever `grassland_ha` is missing or not positive, or `grazing_lu` is
#' `NA`. `sum()` is never given `na.rm = TRUE`: a polity-year whose grazer
#' rows are all missing stays `NA` rather than becoming a false zero, and a
#' polity-year with no grazer rows at all is `NA` because it contributes
#' no group to sum over.
#'
#' @param stock_lu A [get_primary_production()]-shaped tibble: `year`,
#'   `polity_code`, `item_prod_code`, `unit`, `value`. These are the `"LU"`
#'   rows `build_primary_production()` derives from `animals_codes` and
#'   `liv_lu_coefs` (`R/build_production.R:1502-1530`).
#' @param grassland_ha One row per `polity_code` and `year`: `polity_code`,
#'   `year`, `grassland_ha`. No duplicated `(polity_code, year)` key.
#' @return A tibble, one row per `(polity_code, year)` present in either
#'   input, sorted by `polity_code`, `year`: `polity_code`, `year`,
#'   `grazing_lu`, `grassland_ha`, `grazing_density`.
#' @noRd
.grazing_density <- function(stock_lu, grassland_ha) {
  .check_columns(
    stock_lu,
    c("year", "polity_code", "item_prod_code", "unit", "value"),
    "stock_lu"
  )
  .check_columns(
    grassland_ha,
    c("polity_code", "year", "grassland_ha"),
    "grassland_ha"
  )
  .check_grazing_density_keys(grassland_ha)

  grazer_lu <- stock_lu |>
    dplyr::filter(
      .data$unit == "LU",
      .data$item_prod_code %in% .grazer_item_codes()
    ) |>
    dplyr::summarise(
      grazing_lu = sum(.data$value),
      .by = c("polity_code", "year")
    )

  out <- grazer_lu |>
    dplyr::full_join(grassland_ha, by = c("polity_code", "year")) |>
    dplyr::mutate(
      # Zero grazer LU is undefined, not a density of 0 (spec, issue
      # #1285): a ratio of 0 would demote every intensive cell of the
      # polity, and a zero is far likelier a reporting gap than a herd.
      grazing_density = dplyr::if_else(
        is.finite(.data$grassland_ha) &
          .data$grassland_ha > 0 &
          is.finite(.data$grazing_lu) &
          .data$grazing_lu > 0,
        .data$grazing_lu / .data$grassland_ha,
        NA_real_
      )
    ) |>
    dplyr::arrange(.data$polity_code, .data$year) |>
    dplyr::select(
      "polity_code",
      "year",
      "grazing_lu",
      "grassland_ha",
      "grazing_density"
    )
  out <- tibble::new_tibble(
    .subset(out, seq_along(out)),
    nrow = nrow(out)
  )
  whep_carry_access(out, stock_lu, grassland_ha)
}

# The grazer item codes: the package's own animals_codes "Grazers"
# classification. Reuses .grazer_animal_codes() (R/footprint_grazing.R,
# same filter/pull/unique/as.integer logic) instead of re-deriving the
# same set under a second name.
.grazer_item_codes <- function() {
  .grazer_animal_codes()
}

# Abort when grassland_ha has a duplicated (polity_code, year) key.
.check_grazing_density_keys <- function(grassland_ha) {
  dup <- sum(duplicated(data.table::setDT(list(
    polity_code = grassland_ha$polity_code,
    year = grassland_ha$year
  ))))
  if (dup == 0) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    "{dup} duplicated {.field polity_code}/{.field year} key{?s} in
     {.arg grassland_ha}.",
    class = "whep_grazing_density_input"
  )
}

# Nearest-cell rate transfer for grassland allowance classes.
#
# Allowances are per-hectare rates by land class (managed, extensive). A
# cell whose class has no rate of its own -- an IMAGE-intensive cell
# demoted to extensive with no extensive rate, a cell where IMAGE has no
# grassland at all, or an extensive-only cell promoted to intensive with
# no managed rate -- borrows the rate of the nearest cell that has one,
# preferring the same country, then the same IMAGE region (maintainer
# decision 2026-09-24, issue #1285).

#' Borrow each class rate from the nearest cell that has one.
#'
#' For each of the `managed` and `extensive` classes, a cell with a
#' finite own rate keeps it (`method = "archive"`). Otherwise the rate is
#' taken from the nearest cell (great-circle distance between `lon`/`lat`
#' cell centres) with a finite rate for that class: first among cells
#' sharing the same `country`, then, if none, among cells sharing the
#' same `image_region`; a cell with neither gets `NA` and
#' `method = "none"`. Distance ties go to the donor with the smallest
#' `cell_id`.
#'
#' @param cells One row per cell: `cell_id`, `lon`, `lat` (degrees, cell
#'   centres), `country` (may be `NA`), `image_region` (may be `NA`),
#'   `managed_rate`, `extensive_rate` (`NA` where the cell has none).
#' @return A tibble sorted by `cell_id`: `cell_id`, `managed_rate`,
#'   `managed_method`, `extensive_rate`, `extensive_method`.
#' @noRd
.nearest_class_rate <- function(cells) {
  .check_columns(
    cells,
    c(
      "cell_id",
      "lon",
      "lat",
      "country",
      "image_region",
      "managed_rate",
      "extensive_rate"
    ),
    "cells"
  )
  .check_nearest_rate_keys(cells)
  if (nrow(cells) == 0L) {
    return(tibble::tibble(
      cell_id = cells$cell_id,
      managed_rate = numeric(),
      managed_method = character(),
      extensive_rate = numeric(),
      extensive_method = character()
    ))
  }
  ord <- order(cells$cell_id)
  cid <- cells$cell_id[ord]
  lon <- cells$lon[ord]
  lat <- cells$lat[ord]
  country <- cells$country[ord]
  region <- cells$image_region[ord]
  xyz <- .nbrp_unit_sphere_xyz(lon, lat)
  managed <- .nbrp_nearest_one_class(
    lon,
    lat,
    xyz,
    country,
    region,
    cells$managed_rate[ord]
  )
  extensive <- .nbrp_nearest_one_class(
    lon,
    lat,
    xyz,
    country,
    region,
    cells$extensive_rate[ord]
  )
  tibble::tibble(
    cell_id = cid,
    managed_rate = managed$rate,
    managed_method = managed$method,
    extensive_rate = extensive$rate,
    extensive_method = extensive$method
  )
}

.nbrp_unit_sphere_xyz <- function(lon, lat) {
  rad <- pi / 180
  lon_r <- lon * rad
  lat_r <- lat * rad
  cos_lat <- cos(lat_r)
  cbind(cos_lat * cos(lon_r), cos_lat * sin(lon_r), sin(lat_r))
}

.nbrp_nearest_one_class <- function(lon, lat, xyz, country, region, rate) {
  is_own <- is.finite(rate)
  coord_ok <- is.finite(lon) & is.finite(lat)
  out_rate <- data.table::fifelse(is_own, rate, NA_real_)
  out_method <- data.table::fifelse(is_own, "archive", "none")
  don_idx <- which(is_own & coord_ok)
  rec_idx <- which(!is_own & coord_ok)
  if (length(rec_idx) == 0L || length(don_idx) == 0L) {
    return(list(rate = out_rate, method = out_method))
  }
  res <- .nbrp_fill_nearest_group(
    rec_idx,
    don_idx,
    country,
    "nearest_country",
    lon,
    lat,
    xyz,
    rate,
    out_rate,
    out_method
  )
  left_idx <- rec_idx[res$method[rec_idx] == "none"]
  if (length(left_idx) == 0L) {
    return(res)
  }
  .nbrp_fill_nearest_group(
    left_idx,
    don_idx,
    region,
    "nearest_region",
    lon,
    lat,
    xyz,
    rate,
    res$rate,
    res$method
  )
}

.nbrp_fill_nearest_group <- function(
  rec_idx,
  don_idx,
  group_vec,
  method_label,
  lon,
  lat,
  xyz,
  rate,
  out_rate,
  out_method
) {
  rg <- group_vec[rec_idx]
  dg <- group_vec[don_idx]
  rec_ok <- !is.na(rg)
  don_ok <- !is.na(dg)
  if (!any(rec_ok) || !any(don_ok)) {
    return(list(rate = out_rate, method = out_method))
  }
  rec_by_g <- split(rec_idx[rec_ok], rg[rec_ok])
  don_by_g <- split(don_idx[don_ok], dg[don_ok])
  shared <- intersect(names(rec_by_g), names(don_by_g))
  rec_pos <- match(shared, names(rec_by_g))
  don_pos <- match(shared, names(don_by_g))
  for (k in seq_along(shared)) {
    ri <- rec_by_g[[rec_pos[[k]]]]
    di <- don_by_g[[don_pos[[k]]]]
    if (length(ri) == 0L || length(di) == 0L) {
      next
    }
    pos <- .nbrp_nearest_donor_pos(
      lon[ri],
      lat[ri],
      xyz[ri, , drop = FALSE],
      lon[di],
      lat[di],
      xyz[di, , drop = FALSE]
    )
    out_rate[ri] <- rate[di[pos]]
    out_method[ri] <- method_label
  }
  list(rate = out_rate, method = out_method)
}

# Exact nearest donor index (1..nrow(dxyz)) matching round(.haversine_km_matrix,
# 6) with smallest-index (smallest cell_id) tie breaking. Uses BLAS unit-sphere
# dot product to prune non-candidates and runs exact haversine on any ties or
# donors within a 50 m safety margin of the nearest donor.
.nbrp_nearest_donor_pos <- function(
  rlon,
  rlat,
  rxyz,
  dlon,
  dlat,
  dxyz,
  chunk_size = 1000L
) {
  n_rec <- length(rlon)
  n_don <- length(dlon)
  if (n_rec == 0L) {
    return(integer(0L))
  }
  if (n_don == 1L) {
    return(rep(1L, n_rec))
  }
  earth_r <- 6371
  rad <- pi / 180
  out <- integer(n_rec)
  starts <- seq.int(1L, n_rec, by = chunk_size)
  for (s in starts) {
    e <- min(s + chunk_size - 1L, n_rec)
    rows <- seq.int(s, e)
    m <- length(rows)
    rlon_c <- rlon[rows]
    rlat_c <- rlat[rows]
    dot <- tcrossprod(rxyz[rows, , drop = FALSE], dxyz)
    best_j <- max.col(dot, ties.method = "first")
    dlat_b <- (rlat_c - dlat[best_j]) * rad
    dlon_b <- (rlon_c - dlon[best_j]) * rad
    hav_b <- sin(dlat_b / 2)^2 +
      cos(rlat_c * rad) * cos(dlat[best_j] * rad) * sin(dlon_b / 2)^2
    d_best <- 2 * earth_r * asin(sqrt(pmin(1, pmax(0, hav_b))))
    d_hi <- d_best + 0.05
    cos_thr <- data.table::fifelse(
      d_hi >= pi * earth_r,
      -2,
      cos(d_hi / earth_r)
    )
    cand <- dot >= cos_thr
    n_cand <- rowSums(cand)
    best_in <- cand[cbind(seq_len(m), best_j)]
    ambig <- which(n_cand != 1L | !best_in)
    if (length(ambig) > 0L) {
      empty_ambig <- ambig[n_cand[ambig] == 0L]
      non_empty <- ambig[n_cand[ambig] > 0L]
      if (length(non_empty) > 0L) {
        hits <- which(cand[non_empty, , drop = FALSE], arr.ind = TRUE)
        ai <- non_empty[hits[, 1L]]
        aj <- hits[, 2L]
        dlat_a <- (rlat_c[ai] - dlat[aj]) * rad
        dlon_a <- (rlon_c[ai] - dlon[aj]) * rad
        hav_a <- sin(dlat_a / 2)^2 +
          cos(rlat_c[ai] * rad) * cos(dlat[aj] * rad) * sin(dlon_a / 2)^2
        d_a <- round(2 * earth_r * asin(sqrt(pmin(1, pmax(0, hav_a)))), 6)
        ord_a <- order(ai, d_a, aj)
        ai_s <- ai[ord_a]
        first_a <- !duplicated(ai_s)
        best_j[ai_s[first_a]] <- aj[ord_a[first_a]]
      }
      for (i in empty_ambig) {
        d_vec <- round(
          .haversine_km_matrix(rlon_c[[i]], rlat_c[[i]], dlon, dlat),
          6
        )
        best_j[[i]] <- which.min(d_vec)
      }
    }
    out[rows] <- best_j
  }
  out
}

# Abort when `cells` has a duplicated cell_id.
.check_nearest_rate_keys <- function(cells) {
  dup <- sum(duplicated(cells$cell_id))
  if (dup == 0) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    "{dup} duplicated {.field cell_id}{?s} in {.arg cells}.",
    class = "whep_nearest_rate_input"
  )
}

# Great-circle distance (km) between every row of (lon1, lat1) and every
# row of (lon2, lat2): returns an n x m matrix. Earth radius 6371 km.
# Longitude differences need no wrapping: sin(dlon / 2)^2 already gives
# the minimal angular separation across the antimeridian.
.haversine_km_matrix <- function(lon1, lat1, lon2, lat2) {
  earth_radius_km <- 6371
  lon1r <- lon1 * pi / 180
  lat1r <- lat1 * pi / 180
  lon2r <- lon2 * pi / 180
  lat2r <- lat2 * pi / 180
  dlat <- outer(lat1r, lat2r, "-")
  dlon <- outer(lon1r, lon2r, "-")
  hav <- sin(dlat / 2)^2 +
    outer(cos(lat1r), cos(lat2r)) * sin(dlon / 2)^2
  # pmax()/pmin() do not preserve the matrix `dim` attribute, so it is
  # reinstated explicitly after the clamp; without this, max.col()
  # downstream silently misreads the result as a plain vector (found
  # by the delegated verifier's own reproduction, 2026-09-24).
  clamped <- pmin(1, pmax(0, hav))
  dim(clamped) <- dim(hav)
  2 * earth_radius_km * asin(sqrt(clamped))
}

# ---- build_grassland_intensity_classes() wiring ----------------------------

# The year every density ratio is taken against: the IMAGE map's own year.
.gic_base_year <- function() 2010L

# The year whose polity names a present-day crosswalk code's ISO3 for the
# successor fallback, and the year the year-aware cell support is read at. The
# crosswalk carries present-day codes only (276 and 277, which exist from
# 2011), so any year after 2011 names them the same way.
.gic_present_year <- function() 2020L

.gic_check_years <- function(years) {
  ok <- is.numeric(years) &&
    length(years) > 0L &&
    all(is.finite(years)) &&
    all(years == round(years)) &&
    all(abs(years) <= .Machine$integer.max)
  if (!ok) {
    cli::cli_abort(
      "{.arg years} must be a non-empty vector of whole years.",
      class = "whep_grassland_input"
    )
  }
  sort(unique(as.integer(years)))
}

# Read (or take injected) every input, each checked where it enters.
.gic_inputs <- function(data, base_years, cell_support) {
  layers <- data$grassland_layers %||% .gic_read_archive()
  pasture <- data$gridded_pasture %||% .gic_read_gridded_pasture()
  past_yr <- pasture$year
  past_yrs <- past_yr[is.finite(past_yr) & past_yr >= min(base_years)]
  stock_lu <- data$stock_lu %||%
    get_primary_production(
      years = seq.int(min(base_years), max(c(base_years, past_yrs)))
    )
  grazers <- .gic_grazer_lu(stock_lu, base_years)
  cell_polity <- data$cell_polity %||%
    .gic_read_cell_polity(cell_support, grazers)
  list(
    layers = .gic_check_layers(layers),
    grazers = grazers,
    cell_polity = .gic_key_cell_polity(cell_polity),
    pasture = .gic_pasture(pasture, base_years),
    method_cell_polity = if (is.null(data$cell_polity)) {
      cell_support
    } else {
      "supplied"
    }
  )
}

# The cell-to-country support. The pinned crosswalk is clipped to the LPJmL
# grid, the centroid rasterisation of country polygons, so it holds no coastal
# cell whose centre lies at sea: 2,643 IMAGE grassland cells with 56.8 Mha
# (issue #1297, the coastline issue #1166 measures for LUH2). Nothing here
# needs an LPJmL output, so the default reads the polycell support instead,
# which covers 56.7 of those 56.8 Mha, as the gridded nitrogen driver does
# (`.nbd_cell_polity()`). It is read at the present-day year, because the
# crosswalk codes are present-day codes resolved to each year's reporting
# polity by the lineage below. An overlapping cell drops the polities with
# no grazer livestock units from its share denominator.
.gic_read_cell_polity <- function(cell_support, grazers) {
  if (cell_support == "constant") {
    return(.read_cell_polity_fraction(NULL))
  }
  active <- grazers$polity_code[is.finite(grazers$value) & grazers$value > 0]
  reporting <- sort(unique(stats::na.omit(.polity_reporting_area_code(active))))
  build_cell_polity(
    year = .gic_present_year(),
    reporting_areas = reporting
  )
}

# The IMAGE 2010 grassland layers of the critical-N archive, with each cell's
# IMAGE region, from the archive directory read_critical_n() resolves.
.gic_read_archive <- function() {
  root <- .critn_root_path(.resolve_critical_n_dir(NULL))
  gl <- .critical_n_grassland_layers(root)
  ir <- .critn_image_region(root)
  gl |>
    dplyr::left_join(
      ir,
      by = "cell_id",
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(image_region = as.integer(.data$image_region)) |>
    whep_carry_access(gl, ir)
}

# The gridded pasture + rangeland surface ag_land_support reads: the
# WHEP_GRIDDED_PASTURE_PATH parquet when set, else the
# spatialize-gridded-pasture pin (.n_read_grid_input()).
.gic_read_gridded_pasture <- function() {
  .n_read_grid_input("gridded_pasture")
}

.gic_check_layers <- function(layers) {
  .check_columns(
    layers,
    c(
      "cell_id",
      "lon",
      "lat",
      "a_crop_ha",
      "a_gr_int_ha",
      "a_gr_ext_ha",
      "manure_int_n_kg",
      "manure_ext_n_kg",
      "image_class_2010",
      "image_region"
    ),
    "data$grassland_layers"
  )
  check_inputs_supplied(
    layers,
    c(
      intensive_grassland = "a_gr_int_ha",
      extensive_grassland = "a_gr_ext_ha",
      intensive_manure = "manure_int_n_kg",
      extensive_manure = "manure_ext_n_kg"
    ),
    details = c(
      i = "The IMAGE 2010 grassland layers come from the critical-N archive,
           Zenodo doi:10.5281/zenodo.6395016."
    )
  )
  dup <- sum(duplicated(layers$cell_id))
  if (dup > 0L) {
    cli::cli_abort(
      "{dup} duplicated {.field cell_id}{?s} in the grassland layers.",
      class = "whep_grassland_input"
    )
  }
  whep_carry_access(tibble::as_tibble(layers), layers)
}

.gic_ensure_polity <- function(data, name, year_col = "year") {
  tryCatch(
    .ensure_polity_key(data, year_col = year_col),
    whep_missing_polity_key = function(cnd) {
      cli::cli_abort(
        "{.arg {name}} is missing territorial key column {.field polity_code}.",
        class = "whep_grassland_input",
        parent = cnd
      )
    }
  )
}

# Grazer livestock-unit rows from the earliest base year on: the chained
# densities need the years between the requested ones. A filter that
# matched nothing is judged as an absent input here, not passed as an
# empty table: every density would otherwise be NA and every cell would
# silently keep its 2010 class.
.gic_grazer_lu <- function(stock_lu, base_years) {
  .check_columns(
    stock_lu,
    c("year", "item_prod_code", "unit", "value"),
    "data$stock_lu"
  )
  check_labels_supplied(stock_lu, "unit", "LU")
  grazers <- stock_lu |>
    dplyr::filter(
      .data$unit == "LU",
      .data$item_prod_code %in% .grazer_item_codes(),
      .data$year >= min(base_years)
    ) |>
    dplyr::mutate(year = as.integer(.data$year)) |>
    .gic_ensure_polity("data$stock_lu", year_col = "year") |>
    dplyr::transmute(
      year = .data$year,
      polity_code = as.character(.data$polity_code),
      item_prod_code = .data$item_prod_code,
      unit = .data$unit,
      value = .data$value
    )
  probe <- if (nrow(grazers) == 0L) {
    tibble::tibble(value = NA_real_)
  } else {
    grazers
  }
  check_inputs_supplied(
    probe,
    c(grazing_livestock_units = "value"),
    details = c(
      i = "Grazer livestock units are the {.val LU} rows of
           {.fun get_primary_production} for the animals_codes Grazers."
    )
  )
  .gic_check_year_coverage(grazers$year, base_years, "grazer livestock units")
  whep_carry_access(grazers, stock_lu)
}

.gic_key_cell_polity <- function(cell_polity) {
  .check_columns(
    cell_polity,
    c("lon", "lat", "polity_frac"),
    "data$cell_polity"
  )
  cp <- tibble::as_tibble(cell_polity)
  if (
    !.has_populated_polity_key(cp, "polity_code") &&
      !.has_populated_polity_key(cp, "reporting_polity_code")
  ) {
    cp <- cp |>
      dplyr::mutate(year = .gic_present_year()) |>
      .gic_ensure_polity("data$cell_polity", year_col = "year")
  } else {
    cp <- .gic_ensure_polity(cp, "data$cell_polity", year_col = NULL)
  }
  check_inputs_supplied(cp, c(polity_share = "polity_frac"))
  cp |>
    dplyr::select("lon", "lat", "polity_code", "polity_frac") |>
    .nbx_add_cell_key("cell-polity crosswalk") |>
    dplyr::transmute(
      cell_id = .data$cell_id,
      polity_code = as.character(.data$polity_code),
      polity_frac = .data$polity_frac
    ) |>
    whep_carry_access(cell_polity)
}

# WHEP grassland per cell and year from the earliest base year on: pasture +
# rangeland, whole cell.
.gic_pasture <- function(pasture, base_years) {
  .check_columns(
    pasture,
    c("lon", "lat", "year", "pasture_ha", "rangeland_ha"),
    "data$gridded_pasture"
  )
  keep <- !is.na(pasture$year) & pasture$year >= min(base_years)
  rows <- tibble::tibble(
    lon = pasture$lon[keep],
    lat = pasture$lat[keep],
    year = pasture$year[keep],
    pasture_ha = pasture$pasture_ha[keep],
    rangeland_ha = pasture$rangeland_ha[keep]
  )
  check_inputs_supplied(
    rows,
    c(pasture = "pasture_ha", rangeland = "rangeland_ha"),
    details = c(
      i = "WHEP grassland is the gridded pasture + rangeland surface
           ({.envvar WHEP_GRIDDED_PASTURE_PATH} or the
           {.val spatialize-gridded-pasture} pin)."
    )
  )
  .gic_check_year_coverage(rows$year, base_years, "gridded grassland")
  keyed_raw <- .nbx_add_cell_key(rows, "gridded pasture surface")
  keyed <- tibble::tibble(
    cell_id = keyed_raw$cell_id,
    lon = keyed_raw$lon,
    lat = keyed_raw$lat,
    year = as.integer(keyed_raw$year),
    whep_grass_ha = keyed_raw$pasture_ha + keyed_raw$rangeland_ha
  )
  dup <- sum(duplicated(data.table::setDT(list(
    cell_id = keyed$cell_id,
    year = keyed$year
  ))))
  if (dup > 0L) {
    cli::cli_abort(
      "{dup} duplicated cell-year{?s} in the gridded pasture surface.",
      class = "whep_grassland_input"
    )
  }
  whep_carry_access(keyed, pasture)
}

# The years densities are formed in: every year both the livestock units and
# the grassland surface carry, from the earliest base year on. A year the
# lineage cannot be resolved in has no support, so it is left out rather than
# resolved against nothing.
.gic_span_years <- function(inputs) {
  sort(intersect(unique(inputs$grazers$year), unique(inputs$pasture$year)))
}

# Abort when an input carries no row for a year the build needs. An absent
# year would make every density of that year NA, which reads as a country
# without grazing rather than as an input that was never read.
.gic_check_year_coverage <- function(present_years, base_years, what) {
  missing <- setdiff(base_years, present_years)
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "No {what} for {length(missing)} year{?s}: {.val {missing}}.",
      i = "The density ratio needs every requested year and 2010."
    ),
    class = "whep_grassland_year_coverage"
  )
}

# The static per-cell table: every cell with IMAGE grassland, plus every cell
# with WHEP grassland in a requested year. A cell the archive does not carry
# has no IMAGE area of any class there, so its IMAGE areas are structural
# zeros, not absent measurements.
.gic_cells <- function(inputs, years) {
  image <- inputs$layers |>
    dplyr::transmute(
      cell_id = as.integer(.data$cell_id),
      lon = .data$lon,
      lat = .data$lat,
      image_region = as.integer(.data$image_region),
      a_crop_ha = .data$a_crop_ha,
      grass_ha_image = dplyr::if_else(
        is.na(.data$a_gr_int_ha) & is.finite(.data$a_gr_ext_ha),
        as.double(.data$a_gr_ext_ha),
        dplyr::if_else(
          is.na(.data$a_gr_ext_ha) & is.finite(.data$a_gr_int_ha),
          as.double(.data$a_gr_int_ha),
          as.double(.data$a_gr_int_ha) + as.double(.data$a_gr_ext_ha)
        )
      ),
      image_class_2010 = .data$image_class_2010,
      manure_n_kg_ha = dplyr::case_when(
        .data$image_class_2010 == "intensive" ~
          .data$manure_int_n_kg / .data$a_gr_int_ha,
        .data$image_class_2010 == "extensive" ~
          .data$manure_ext_n_kg / .data$a_gr_ext_ha,
        .default = NA_real_
      )
    )
  whep <- inputs$pasture |>
    dplyr::filter(.data$year %in% years, .data$whep_grass_ha > 0) |>
    dplyr::distinct(.data$cell_id, .keep_all = TRUE) |>
    dplyr::select("cell_id", "lon", "lat")
  outside <- whep |>
    dplyr::filter(!.data$cell_id %in% image$cell_id) |>
    dplyr::mutate(
      image_region = NA_integer_,
      a_crop_ha = 0,
      grass_ha_image = 0,
      image_class_2010 = NA_character_,
      manure_n_kg_ha = NA_real_
    )
  dplyr::bind_rows(image, outside) |>
    dplyr::filter(
      .data$grass_ha_image > 0 | .data$cell_id %in% whep$cell_id
    ) |>
    dplyr::left_join(
      .gic_country_2010(inputs$cell_polity),
      by = "cell_id",
      relationship = "one-to-one"
    )
}

# Each cell's 2010 polity: the cell-polity support entry with the largest share
# of the cell, ties to the smallest polity code.
.gic_country_2010 <- function(cell_polity) {
  cell_polity |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::arrange(
      .data$cell_id,
      dplyr::desc(.data$polity_frac),
      .data$polity_code
    ) |>
    dplyr::distinct(.data$cell_id, .keep_all = TRUE) |>
    dplyr::transmute(cell_id = .data$cell_id, polity_2010 = .data$polity_code)
}

# ---- Present-day polity -> reporting polity of the year --------------------

# Map every present-day polity, in every base year, to the polity the
# grazer livestock units are reported under that year. Returns `map`
# (`present_polity`, `year`, `polity_code`, `method_polity_lineage`) and
# `reporters` (`polity_code`, `year` of the livestock rows).
.gic_reporting_map <- function(present_polities, years, grazers) {
  reporters <- .gic_reporters(grazers)
  map <- .gic_lineage(present_polities, years, reporters) |>
    .gic_drop_sibling_collisions() |>
    .gic_successor_fallback(reporters)
  list(map = map, reporters = reporters)
}

# The distinct reporting (polity_code, year) pairs the livestock units carry.
# A row without a polity cannot be placed on any territory.
.gic_reporters <- function(grazers) {
  grazers |>
    dplyr::distinct(.data$polity_code, .data$year) |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::transmute(
      polity_code = as.character(.data$polity_code),
      year = as.integer(.data$year)
    )
}

# Walk each present-day polity's predecessor and aggregate edges in
# `whep::polities` back to a polity the livestock units are reported under in
# the year.
.gic_lineage <- function(present_polities, years, reporters) {
  support <- reporters |>
    dplyr::distinct(.data$polity_code, .data$year) |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      start_year = .data$year,
      end_year = .data$year + 1L
    )
  pairs <- tidyr::expand_grid(
    polity_code = as.character(present_polities[!is.na(present_polities)]),
    year = as.integer(years)
  )
  .ryr_walk_polity_lineage(pairs, support) |>
    dplyr::transmute(
      present_polity = .data$polity_code,
      year = .data$year,
      polity_code = .data$lineage_polity_code,
      method_polity_lineage = .data$method_polity_lineage
    )
}

# Rows where a present-day polity anchors its own reporting polity (direct
# anchor or a sibling interval of its own polity family, e.g. RUS-2014-2025 ->
# RUS-1991-2014).
.gic_is_own_anchor <- function(map) {
  own_fam <- dplyr::coalesce(
    .polity_family(map$polity_code) == .polity_family(map$present_polity),
    FALSE
  )
  map$method_polity_lineage == "anchor" |
    (map$method_polity_lineage == "sibling_interval" & own_fam)
}

# Refuse a "sibling_interval" answer that another present-day polity holds as
# its own anchor that year. The sibling rule matches any interval of the same
# polity family, and a family that lost territory lives on as another
# country: present-day Belgium walks to NLD-1815-1830 and from there to
# NLD-1830-2025, the Netherlands, and present-day Taiwan to China. Booking
# either on that country's density puts its grassland under livestock it
# never reported.
.gic_drop_sibling_collisions <- function(map) {
  anchors <- map[.gic_is_own_anchor(map), , drop = FALSE] |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      year = .data$year,
      anchor_polity = .data$present_polity
    )
  collide <- map |>
    dplyr::filter(.data$method_polity_lineage == "sibling_interval") |>
    dplyr::inner_join(
      anchors,
      by = c("polity_code", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(.data$anchor_polity != .data$present_polity) |>
    dplyr::distinct(.data$present_polity, .data$year) |>
    dplyr::mutate(collides = TRUE)
  map |>
    dplyr::left_join(
      collide,
      by = c("present_polity", "year"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      collides = dplyr::coalesce(.data$collides, FALSE),
      polity_code = dplyr::if_else(.data$collides, NA, .data$polity_code),
      method_polity_lineage = dplyr::if_else(
        .data$collides,
        "unresolved",
        .data$method_polity_lineage
      )
    ) |>
    dplyr::select(-"collides")
}

# The other direction for polities the predecessor walk leaves open: a
# reporting polity no present-day polity anchors (a dissolved federation, an
# aggregate reporting union) is walked down its published successor edges with
# .successor_stop_map(), the walk the production build uses to bridge
# dissolved federations to their successors' land. An open polity is placed on
# a source whose walk stops on the polity's ISO3, when exactly one source does.
.gic_successor_fallback <- function(map, reporters) {
  open <- dplyr::filter(map, is.na(.data$polity_code))
  if (nrow(open) == 0L) {
    return(map)
  }
  present_pols <- unique(map$present_polity)
  present_iso3 <- rlang::set_names(
    .polity_iso3_vec(present_pols),
    present_pols
  )
  anchored <- map[.gic_is_own_anchor(map), , drop = FALSE] |>
    dplyr::distinct(.data$polity_code, .data$year)
  sources <- reporters |>
    dplyr::distinct(.data$polity_code, .data$year) |>
    dplyr::anti_join(anchored, by = c("polity_code", "year"))
  found <- .gic_successor_hits(open, sources, present_iso3)
  map |>
    dplyr::left_join(
      found,
      by = c("present_polity", "year"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      method_polity_lineage = dplyr::if_else(
        is.na(.data$polity_code) & !is.na(.data$fallback_code),
        "successor_walk",
        .data$method_polity_lineage
      ),
      polity_code = dplyr::coalesce(.data$polity_code, .data$fallback_code)
    ) |>
    dplyr::select(-"fallback_code")
}

# The open (present_polity, year) pairs reached by exactly one source polity's
# successor walk, with that source as `fallback_code`.
.gic_successor_hits <- function(open, sources, present_iso3) {
  if (nrow(open) == 0L || nrow(sources) == 0L) {
    return(tibble::tibble(
      present_polity = character(),
      year = integer(),
      fallback_code = character()
    ))
  }
  stops <- .successor_stop_map(
    unique(sources$polity_code),
    unique(stats::na.omit(unname(present_iso3)))
  )
  iso3_of <- .polity_iso3_lookup()
  reach <- sources |>
    dplyr::mutate(
      iso3 = purrr::map(.data$polity_code, \(p) unname(iso3_of[stops[[p]]]))
    ) |>
    tidyr::unnest_longer("iso3") |>
    dplyr::mutate(iso3 = as.character(.data$iso3)) |>
    dplyr::filter(!is.na(.data$iso3)) |>
    dplyr::distinct(.data$polity_code, .data$year, .data$iso3)
  open |>
    dplyr::transmute(
      present_polity = .data$present_polity,
      year = .data$year,
      iso3 = unname(present_iso3[.data$present_polity])
    ) |>
    dplyr::inner_join(
      reach,
      by = c("iso3", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(dplyr::n() == 1L, .by = c("present_polity", "year")) |>
    dplyr::transmute(
      present_polity = .data$present_polity,
      year = .data$year,
      fallback_code = .data$polity_code
    )
}

# ---- Densities and ratios ---------------------------------------------------

# Grazing density per reporting polity and year: the polity's grazer
# livestock units over the WHEP grassland of every present-day polity mapped
# to it that year, each cell weighted by its polity share.
.gic_polity_density <- function(inputs, lineage) {
  lu <- dplyr::filter(inputs$grazers, !is.na(.data$polity_code))
  .grazing_density(lu, .gic_polity_grassland(inputs, lineage$map))
}

# WHEP grassland per reporting polity and year. A present-day polity mapped to
# no reporting polity adds to none.
.gic_polity_grassland <- function(inputs, map) {
  cp_dt <- data.table::setDT(list(
    cell_id = inputs$cell_polity$cell_id,
    present_polity = inputs$cell_polity$polity_code,
    polity_frac = inputs$cell_polity$polity_frac
  ))
  p_dt <- data.table::setDT(list(
    cell_id = inputs$pasture$cell_id,
    year = inputs$pasture$year,
    whep_grass_ha = inputs$pasture$whep_grass_ha
  ))
  joined <- p_dt[cp_dt, on = "cell_id", nomatch = NULL, allow.cartesian = TRUE]
  if (nrow(joined) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      year = integer(),
      grassland_ha = numeric()
    ))
  }
  data.table::set(
    joined,
    j = "grassland_ha",
    value = joined$whep_grass_ha * joined$polity_frac
  )
  by_pres <- joined[,
    lapply(.SD, base::sum),
    by = c("present_polity", "year"),
    .SDcols = "grassland_ha"
  ]
  m_dt <- data.table::setDT(list(
    present_polity = map$present_polity,
    year = map$year
  ))
  bp_key <- data.table::setDT(list(
    present_polity = by_pres$present_polity,
    year = by_pres$year
  ))
  m_idx <- m_dt[bp_key, on = c("present_polity", "year"), which = TRUE]
  pol <- map$polity_code[m_idx]
  keep <- !is.na(pol)
  if (!any(keep)) {
    return(tibble::tibble(
      polity_code = character(),
      year = integer(),
      grassland_ha = numeric()
    ))
  }
  out <- data.table::setDT(list(
    polity_code = pol[keep],
    year = by_pres$year[keep],
    grassland_ha = by_pres$grassland_ha[keep]
  ))[,
    lapply(.SD, base::sum),
    by = c("polity_code", "year"),
    .SDcols = "grassland_ha"
  ]
  tibble::new_tibble(as.list(out), nrow = nrow(out))
}

# Grazing density per present-day polity and year, and its basis. Years the
# polity reports under its own polity (an anchor, or a sibling interval of its
# own present-day polity family) carry that polity's density; years stamped
# `bucket_fold` carry the bucket's; every other resolved year borrows its
# predecessor's trend onto the polity's own later level (.gic_chain_code()).
# Returns `present_polity`, `year`, `code_density`, `density_basis`.
.gic_code_density <- function(map, density) {
  n <- nrow(map)
  if (n == 0L) {
    return(tibble::tibble(
      present_polity = character(),
      year = integer(),
      code_density = numeric(),
      density_basis = character()
    ))
  }
  d_key <- data.table::setDT(list(
    polity_code = density$polity_code,
    year = density$year
  ))
  m_key <- data.table::setDT(list(
    polity_code = map$polity_code,
    year = map$year
  ))
  d_idx <- d_key[m_key, on = c("polity_code", "year"), which = TRUE]
  gd <- density$grazing_density[d_idx]
  u_pol <- unique(c(map$polity_code, map$present_polity))
  u_fam <- .polity_family(u_pol)
  f_pol <- u_fam[match(map$polity_code, u_pol)]
  f_pres <- u_fam[match(map$present_polity, u_pol)]
  own_family <- !is.na(f_pol) & !is.na(f_pres) & f_pol == f_pres
  meth <- map$method_polity_lineage
  level <- meth %in%
    c("anchor", "bucket_fold") |
    (meth == "sibling_interval" & own_family)
  ord <- order(map$present_polity, map$year)
  pres_s <- map$present_polity[ord]
  yr_s <- map$year[ord]
  pol_s <- map$polity_code[ord]
  meth_s <- meth[ord]
  lvl_s <- level[ord]
  gd_s <- gd[ord]
  # Pre-index positive finite densities by polity_code once.
  pos_d <- is.finite(density$grazing_density) & density$grazing_density > 0
  pred_by_pol <- if (any(pos_d)) {
    p_ord <- order(density$polity_code[pos_d], density$year[pos_d])
    p_idx <- which(pos_d)[p_ord]
    split(p_idx, density$polity_code[p_idx])
  } else {
    list()
  }
  d_yr_all <- density$year
  d_val_all <- density$grazing_density
  val_out <- data.table::fifelse(lvl_s, gd_s, NA_real_)
  bas_out <- data.table::fifelse(
    lvl_s & meth_s == "bucket_fold",
    "bucket",
    data.table::fifelse(lvl_s, "own", NA_character_)
  )
  starts <- c(1L, which(pres_s[-1L] != pres_s[-n]) + 1L)
  ends <- c(starts[-1L] - 1L, n)
  for (g in seq_along(starts)) {
    s <- starts[[g]]
    e <- ends[[g]]
    idx_g <- seq.int(s, e)
    need <- !lvl_s[idx_g] & !is.na(pol_s[idx_g])
    if (!any(need)) {
      next
    }
    res <- .nbrp_chain_polity_vec(
      yr_s[idx_g],
      pol_s[idx_g],
      lvl_s[idx_g],
      gd_s[idx_g],
      val_out[idx_g],
      bas_out[idx_g],
      pred_by_pol,
      d_yr_all,
      d_val_all
    )
    val_out[idx_g] <- res$value
    bas_out[idx_g] <- res$basis
  }
  tibble::tibble(
    present_polity = pres_s,
    year = yr_s,
    code_density = val_out,
    density_basis = bas_out
  )
}

.nbrp_chain_polity_vec <- function(
  yr,
  pol,
  lvl,
  gd,
  val,
  bas,
  pred_by_pol,
  d_yr_all,
  d_val_all
) {
  m <- length(yr)
  run_chg <- if (m == 1L) {
    TRUE
  } else {
    same_p <- (is.na(pol[-1L]) & is.na(pol[-m])) |
      (!is.na(pol[-1L]) & !is.na(pol[-m]) & pol[-1L] == pol[-m])
    c(TRUE, !same_p | lvl[-1L] != lvl[-m])
  }
  runs <- cumsum(run_chg)
  chained <- sort(unique(runs[!lvl & !is.na(pol)]), decreasing = TRUE)
  for (r in chained) {
    r_idx <- which(runs == r)
    bas[r_idx] <- "chained_predecessor_trend"
    max_yr <- max(yr[r_idx])
    later <- which(yr > max_yr & is.finite(val) & val > 0)
    if (length(later) == 0L) {
      next
    }
    l1 <- later[[1L]]
    t0 <- yr[[l1]]
    p_rows <- pred_by_pol[[pol[[r_idx[[1L]]]]]]
    if (is.null(p_rows)) {
      next
    }
    py <- d_yr_all[p_rows]
    ok <- which(py <= t0 - 1L)
    if (length(ok) == 0L) {
      next
    }
    pred_t0 <- d_val_all[p_rows[[ok[[length(ok)]]]]]
    val[r_idx] <- val[[l1]] * gd[r_idx] / pred_t0
  }
  list(value = val, basis = bas)
}

# One density ratio per cell and requested year: the density of the cell's
# 2010 polity in the year over its density in 2010, both from
# .gic_code_density(). NA where either is missing or the 2010 density is not
# positive; a cell with no 2010 polity has none. `density_basis` is the
# basis of the year's density.
.gic_cell_ratios <- function(cells, code_density, years) {
  base <- code_density |>
    dplyr::filter(.data$year == .gic_base_year()) |>
    dplyr::select("present_polity", base_density = "code_density") |>
    tidyr::expand_grid(year = years)
  code_ratio <- code_density |>
    dplyr::filter(.data$year %in% years) |>
    dplyr::inner_join(
      base,
      by = c("present_polity", "year"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      density_ratio = dplyr::if_else(
        is.finite(.data$base_density) &
          .data$base_density > 0 &
          is.finite(.data$code_density),
        .data$code_density / .data$base_density,
        NA_real_
      )
    )
  tidyr::expand_grid(
    dplyr::select(cells, "cell_id", "polity_2010"),
    year = years
  ) |>
    dplyr::left_join(
      dplyr::select(
        code_ratio,
        "present_polity",
        "year",
        "density_ratio",
        "density_basis"
      ),
      by = c(polity_2010 = "present_polity", "year"),
      relationship = "many-to-one"
    ) |>
    dplyr::select("cell_id", "year", "density_ratio", "density_basis")
}

# Report the 2010 polities of in-scope cells resolving to no reporting polity
# in some year: their grassland enters no density, and their cells keep the
# IMAGE class through the undefined-ratio path.
.gic_inform_unresolved <- function(map, cells) {
  open <- map |>
    dplyr::filter(
      is.na(.data$polity_code),
      .data$present_polity %in% cells$polity_2010
    )
  if (nrow(open) == 0L) {
    return(invisible(NULL))
  }
  codes <- sort(unique(open$present_polity))
  n_code <- length(codes)
  cli::cli_inform(
    c(
      "{n_code} present-day polit{?y/ies} resolve{?s/} to no reporting
       polity in {nrow(open)} polity-year{?s}.",
      "i" = "{cli::qty(n_code)}Polity code{?s}: {.val {codes}}.",
      "i" = "Their grassland enters no grazing density that year."
    ),
    class = "whep_grassland_lineage_unresolved"
  )
}

# ---- Classification and output ---------------------------------------------

# IMAGE grassland cells with a 2010 polity go through the ranked engine;
# IMAGE grassland cells the support assigns to no polity keep their IMAGE
# class (no density can be defined for them); WHEP grassland in a cell with
# no IMAGE grassland is extensive.
.gic_classify <- function(cells, ratios, pasture, years) {
  image <- dplyr::filter(
    cells,
    !is.na(.data$grass_ha_image) & .data$grass_ha_image > 0
  )
  ranked <- dplyr::filter(image, !is.na(.data$polity_2010))
  stateless <- dplyr::filter(image, is.na(.data$polity_2010))
  no_image <- dplyr::filter(
    cells,
    is.na(.data$grass_ha_image) | .data$grass_ha_image == 0
  )
  .gic_inform_stateless(stateless)

  dplyr::bind_rows(
    .gic_rank(ranked, ratios),
    .gic_fixed_rows(stateless, years),
    ratios |>
      dplyr::filter(.data$cell_id %in% no_image$cell_id) |>
      dplyr::select("cell_id", "year", "density_ratio") |>
      dplyr::mutate(
        grassland_class = "extensive",
        target_share = NA_real_,
        method_grassland_split = "no_image_grassland"
      )
  ) |>
    dplyr::left_join(
      dplyr::select(ratios, "cell_id", "year", "density_basis"),
      by = c("cell_id", "year"),
      relationship = "one-to-one"
    ) |>
    .gic_attach_cells(cells, pasture)
}

.gic_rank <- function(ranked, ratios) {
  if (nrow(ranked) == 0L) {
    return(NULL)
  }
  .classify_grassland_cells(
    dplyr::transmute(
      ranked,
      cell_id = .data$cell_id,
      country_2010 = .data$polity_2010,
      grass_ha = .data$grass_ha_image,
      image_class_2010 = .data$image_class_2010,
      manure_n_kg_ha = .data$manure_n_kg_ha
    ),
    dplyr::filter(ratios, .data$cell_id %in% ranked$cell_id) |>
      dplyr::select("cell_id", "year", "density_ratio")
  ) |>
    dplyr::select(
      "cell_id",
      "year",
      "grassland_class",
      "density_ratio",
      "target_share",
      "method_grassland_split"
    )
}

.gic_fixed_rows <- function(stateless, years) {
  tidyr::expand_grid(
    dplyr::select(stateless, "cell_id", grassland_class = "image_class_2010"),
    year = years
  ) |>
    dplyr::mutate(
      density_ratio = NA_real_,
      target_share = NA_real_,
      method_grassland_split = "image2010_fixed_no_density"
    )
}

.gic_inform_stateless <- function(stateless) {
  if (nrow(stateless) == 0L) {
    return(invisible(NULL))
  }
  mha <- round(sum(stateless$grass_ha_image) / 1e6, 2)
  cli::cli_inform(
    c(
      "{nrow(stateless)} IMAGE grassland cell{?s} ({mha} Mha) ha{?s/ve} no
       country in the cell-polity crosswalk.",
      "i" = "They keep the IMAGE 2010 class in every year."
    ),
    class = "whep_grassland_no_country"
  )
}

# Attach the static cell columns and the year's WHEP grassland. A cell-year
# the pasture surface carries no row for has no WHEP grassland: the surface
# is WHEP's own lattice, so the missing row is a structural zero.
.gic_attach_cells <- function(rows, cells, pasture) {
  c_idx <- match(rows$cell_id, cells$cell_id)
  p_key <- data.table::setDT(list(
    cell_id = pasture$cell_id,
    year = pasture$year
  ))
  r_key <- data.table::setDT(list(cell_id = rows$cell_id, year = rows$year))
  p_idx <- p_key[r_key, on = c("cell_id", "year"), which = TRUE]
  whep_gh <- pasture$whep_grass_ha[p_idx]
  whep_gh[is.na(whep_gh)] <- 0
  u_pol <- unique(cells$polity_2010)
  u_code <- as.integer(.polity_reporting_area_code(u_pol))
  c2010_cells <- u_code[match(cells$polity_2010, u_pol)]
  ord <- order(rows$cell_id, rows$year)
  ci <- c_idx[ord]
  tibble::tibble(
    cell_id = rows$cell_id[ord],
    lon = cells$lon[ci],
    lat = cells$lat[ci],
    year = rows$year[ord],
    country_2010 = c2010_cells[ci],
    image_region = cells$image_region[ci],
    a_crop_ha = cells$a_crop_ha[ci],
    grass_ha_image = cells$grass_ha_image[ci],
    whep_grass_ha = whep_gh[ord],
    image_class_2010 = cells$image_class_2010[ci],
    grassland_class = rows$grassland_class[ord],
    density_ratio = rows$density_ratio[ord],
    target_share = rows$target_share[ord],
    method_grassland_split = rows$method_grassland_split[ord],
    density_basis = rows$density_basis[ord]
  )
}
