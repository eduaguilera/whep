#' Prepare crop inputs on source reporting polities
#'
#' @description
#' Resolve original source observations before geographic aggregation, then
#' prepare physical crop inputs for polity-native allocation. Source codes
#' are provenance; all territorial matching uses the resolved polity code.
#' This does not relabel the legacy prepared country-area pin, redistribute
#' predecessor observations, or reconstruct historical crop composition.
#'
#' @param data Named list containing `production`, `mapping`, `support`,
#'   `luh2`, `type_mapping`, `crop_patterns` and `input_revisions`.
#'   Production requires `source`, character `source_area_code`, integer
#'   `year`, `item_prod_code`, `harvested_area_ha` and `territorial_basis`
#'   equal to `"source_reported"`. This basis describes the source territory,
#'   not whether its numeric value was measured or estimated; retain source
#'   observation flags as additional columns. Already aggregated or backcast
#'   production must not be presented as original source observations.
#'   Optional numeric `area_code` and `polity_area_code` metadata are retained
#'   as `input_area_code` and `input_polity_area_code` in prepared outputs;
#'   they cannot become geography keys.
#'   The source-specific mapping requires `source`, `source_area_code`,
#'   `start_year`, `end_year` (exclusive) and `polity_code`. Its territorial
#'   correctness must be established by the source adapter; a unique match
#'   alone is not documentary evidence. Support is a complete partition from
#'   [read_polycell_support()]. LUH2 cells require `year`, `lon`, `lat`,
#'   `luh2_type`, `crop_ha` and `irrig_ha`, including supplied zeros for every
#'   required type in every cell. The type mapping requires `item_prod_code`
#'   and `luh2_type`. Crop patterns have the [build_gridded_landuse()] schema.
#'   `input_revisions` supplies nonempty revision identifiers for `production`,
#'   `mapping`, `support`, `luh2`, `crop_patterns` and, when used, `mirca`.
#'   MIRCA requires physical `lon`, `lat`, `item_prod_code`, `irrig_ha` and
#'   `rainfed_ha`, before any polity join. Patterns are applied to each year's
#'   reporting footprint; this is a spatial-pattern estimate, not an annual
#'   MIRCA observation.
#' @param method Irrigation estimation method. `"mirca"` uses the ratio of
#'   weighted MIRCA irrigated to total hectares per polity and crop, then
#'   scales the crop targets to the polity's LUH2 irrigated area. `"luh2"`
#'   distributes each type's LUH2 irrigation among crops in proportion to
#'   their harvested areas. Both retain the legacy per-crop harvested-area
#'   cap; capping can leave physical irrigation unallocated. Missing inputs
#'   never trigger a switch of method. The chosen method is recorded.
#' @param output_dir Optional directory in which to write native parquet
#'   inputs and their checksum manifest. Default `NULL` returns the inputs
#'   without writing them. Files use distinct native country-area/grid names.
#' @param source_format Either `"source_records"` for the schema above, or
#'   `"faostat"` to extract harvested hectares from an unaggregated FAOSTAT
#'   production table. The latter requires `Area Code`, `Year`, `Item Code`,
#'   `Element`, `Unit`, `Value` and `Flag`; only `Area harvested` records in
#'   `ha` for the supplied crop-type mapping are selected. No geographic rows
#'   are silently excluded: restrict the raw input to the intended reporting
#'   scope explicitly, and unmapped territories fail. Supply the authoritative
#'   whep-polities FAOSTAT map with `area_code`, `year_start`, `year_end`
#'   (inclusive) and `polity_code`. The adapter converts inclusive endpoints
#'   to the native exclusive contract and retains FAOSTAT observation flags.
#' @return A named list of prepared tables and a provenance manifest.
#' @export
#' @examples
#' # A synthetic source observation with a supplied physical irrigation zero.
#' inputs <- list(
#'   production = tibble::tibble(
#'     source = "example", source_area_code = "region", year = 1900L,
#'     item_prod_code = 15L, harvested_area_ha = 30,
#'     territorial_basis = "source_reported"
#'   ),
#'   mapping = tibble::tibble(
#'     source = "example", source_area_code = "region",
#'     start_year = 1800L, end_year = 1950L, polity_code = "AAA-1800-1950"
#'   ),
#'   support = tibble::tibble(
#'     lon = 0.25, lat = 0.25, polity_code = "AAA-1800-1950",
#'     start_year = 1800L, end_year = 1950L,
#'     cell_area_ha = 100, land_area_ha = 100
#'   ),
#'   luh2 = tibble::tibble(
#'     year = 1900L, lon = 0.25, lat = 0.25,
#'     luh2_type = "c3ann", crop_ha = 100, irrig_ha = 0
#'   ),
#'   type_mapping = tibble::tibble(item_prod_code = 15L, luh2_type = "c3ann"),
#'   crop_patterns = tibble::tibble(
#'     lon = 0.25, lat = 0.25, item_prod_code = 15L, harvest_fraction = 1
#'   ),
#'   input_revisions = list(
#'     production = "synthetic", mapping = "synthetic", support = "synthetic",
#'     luh2 = "synthetic", crop_patterns = "synthetic"
#'   )
#' )
#' prepare_polity_crop_inputs(inputs, method = "luh2")
prepare_polity_crop_inputs <- function(
  data,
  method = c("mirca", "luh2"),
  output_dir = NULL,
  source_format = c("source_records", "faostat")
) {
  method <- rlang::arg_match(method)
  source_format <- rlang::arg_match(source_format)
  .check_polity_preparation(data, method)
  if (source_format == "faostat") {
    data <- .polity_faostat_inputs(data)
  }
  targets <- if (method == "luh2") {
    .prepare_polity_luh2(data)
  } else {
    .prepare_polity_mirca(data)
  }
  targets <- whep_carry_access(
    targets,
    data$production,
    data$mapping,
    data$type_mapping,
    data$support,
    data$luh2,
    if (method == "mirca") data$mirca
  )
  inputs <- .prepared_polity_tables(data, targets, method)
  inputs$manifest$source_format <- source_format
  if (!is.null(output_dir)) {
    inputs$manifest <- .write_polity_crop_inputs(inputs, output_dir)
  }
  inputs
}

.polity_faostat_inputs <- function(data) {
  .check_columns(
    data$production,
    c("Area Code", "Year", "Item Code", "Element", "Unit", "Value", "Flag"),
    "production"
  )
  .check_columns(
    data$mapping,
    c("area_code", "year_start", "year_end", "polity_code"),
    "mapping"
  )
  .check_columns(
    data$type_mapping,
    c("item_prod_code", "luh2_type"),
    "type_mapping"
  )
  prod <- data$production
  ic <- prod[["Item Code"]]
  keep <- which(
    prod[["Element"]] == "Area harvested" &
      prod[["Unit"]] == "ha" &
      ic %in% data$type_mapping[["item_prod_code"]]
  )
  n_keep <- length(keep)
  data$production <- tibble::new_tibble(
    list(
      source = rep("FAOSTAT_prod", n_keep),
      source_area_code = as.character(prod[["Area Code"]][keep]),
      year = prod[["Year"]][keep],
      item_prod_code = as.integer(ic[keep]),
      harvested_area_ha = prod[["Value"]][keep],
      fao_flag = prod[["Flag"]][keep],
      territorial_basis = rep("source_reported", n_keep)
    ),
    nrow = n_keep
  ) |>
    whep_carry_access(prod)
  # Upstream scripts/write_faostat_area_map.py documents inclusive year_end
  # and a reporting-era-only map. Never extend it to a pre-observation anchor.
  mp_orig <- data$mapping
  mp <- if (data.table::is.data.table(mp_orig)) {
    data.table::copy(mp_orig)
  } else {
    mp_orig
  }
  n_mp <- nrow(mp)
  data$mapping <- tibble::new_tibble(
    list(
      source = rep("FAOSTAT_prod", n_mp),
      source_area_code = as.character(mp[["area_code"]]),
      start_year = mp[["year_start"]],
      end_year = mp[["year_end"]] + 1,
      polity_code = mp[["polity_code"]]
    ),
    nrow = n_mp
  ) |>
    whep_carry_access(mp_orig)
  data
}

.check_polity_preparation <- function(data, method) {
  fields <- c(
    "production",
    "mapping",
    "support",
    "luh2",
    "type_mapping",
    "crop_patterns",
    "input_revisions"
  )
  revisions <- c("production", "mapping", "support", "luh2", "crop_patterns")
  if (method == "mirca") {
    fields <- c(fields, "mirca")
    revisions <- c(revisions, "mirca")
  }
  if (!is.list(data) || !all(fields %in% names(data))) {
    cli::cli_abort(
      "Missing native preparation inputs: {.val {fields}}.",
      class = "whep_polity_preparation"
    )
  }
  refs <- data$input_revisions
  if (!is.list(refs) || !all(revisions %in% names(refs))) {
    cli::cli_abort(
      "Native preparation requires explicit input revisions.",
      class = "whep_polity_preparation"
    )
  }
  valid <- vapply(
    refs[revisions],
    function(x) {
      is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
    },
    logical(1)
  )
  if (!all(valid)) {
    cli::cli_abort(
      "Input revisions must be nonempty strings.",
      class = "whep_polity_preparation"
    )
  }
}

.prepare_polity_mirca <- function(data) {
  targets <- .polity_source_targets(data$production, data$mapping) |>
    .attach_polity_crop_type(data$type_mapping)
  if (!all(targets$item_prod_code %in% data$mirca$item_prod_code)) {
    cli::cli_abort(
      "MIRCA lacks a required target crop; choose a method explicitly.",
      class = "whep_polity_preparation"
    )
  }
  luh2_tot <- .polity_luh2_totals(
    data$luh2,
    data$support,
    unique(data$type_mapping$luh2_type),
    unique(targets$polity_code)
  )
  land_dt <- data.table::data.table(
    year = luh2_tot[["year"]],
    polity_code = luh2_tot[["polity_code"]],
    total_irrig_ha = luh2_tot[["irrig_ha"]]
  )
  land_agg <- land_dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = "total_irrig_ha"
  ]
  land <- tibble::new_tibble(as.list(land_agg), nrow = nrow(land_agg)) |>
    whep_carry_access(luh2_tot)
  mirca <- .polity_mirca_totals(
    data$mirca,
    data$support,
    unique(targets$year),
    unique(targets$polity_code)
  )$totals
  .allocate_polity_mirca(targets, land, mirca)
}

.match_many_to_one <- function(x, y, keys, label) {
  x_k <- tibble::new_tibble(unclass(x)[keys], nrow = nrow(x))
  y_k <- tibble::new_tibble(unclass(y)[keys], nrow = nrow(y))
  if (vctrs::vec_duplicate_any(y_k)) {
    cli::cli_abort(
      "Multiple matches in {.arg {label}} for many-to-one join on
       {.field {keys}}.",
      class = c(
        "whep_polity_preparation",
        "dplyr_error_join_relationship_many_to_one"
      )
    )
  }
  vctrs::vec_match(x_k, y_k)
}

.allocate_polity_mirca <- function(targets, land, mirca) {
  land_idx <- .match_many_to_one(
    targets,
    land,
    c("year", "polity_code"),
    "land"
  )
  total_irrig_ha <- land[["total_irrig_ha"]][land_idx]
  mirca_idx <- .match_many_to_one(
    targets,
    mirca,
    c("year", "polity_code", "item_prod_code"),
    "mirca"
  )
  irrig_frac <- mirca[["irrig_frac"]][mirca_idx]
  ha <- targets[["harvested_area_ha"]]
  if (anyNA(total_irrig_ha) || any(is.na(irrig_frac) & ha > 0)) {
    cli::cli_abort(
      "MIRCA irrigation basis is missing for a crop target.",
      class = "whep_polity_preparation"
    )
  }
  n <- nrow(targets)
  raw_irrig <- data.table::fifelse(ha == 0, 0, ha * irrig_frac)
  if (n == 0L) {
    raw_total <- numeric(0L)
  } else {
    grp <- vctrs::vec_group_id(
      tibble::new_tibble(
        list(year = targets[["year"]], polity_code = targets[["polity_code"]]),
        nrow = n
      )
    )
    grp_sums <- rowsum(raw_irrig, grp, reorder = FALSE)[, 1L]
    raw_total <- unname(grp_sums[grp])
  }
  if (any(raw_total == 0 & total_irrig_ha > 0)) {
    cli::cli_abort(
      "MIRCA provides no weights for positive LUH2 irrigation.",
      class = "whep_polity_preparation"
    )
  }
  irrigated_area_ha <- data.table::fifelse(
    raw_total > 0,
    pmin(ha, raw_irrig * total_irrig_ha / raw_total),
    0
  )
  out <- if (data.table::is.data.table(targets)) {
    tibble::new_tibble(
      as.list(data.table::copy(targets)),
      nrow = n
    )
  } else {
    tibble::as_tibble(targets)
  }
  out[["irrigated_area_ha"]] <- irrigated_area_ha
  out[["method_irrigation"]] <- rep("mirca_scaled_luh2", n)
  whep_carry_access(out, targets, land, mirca)
}

.prepared_polity_tables <- function(data, targets, method) {
  crop_patterns <- .polity_as_tibble(data$crop_patterns)
  .check_polity_cells(
    crop_patterns,
    c("lon", "lat", "item_prod_code"),
    "harvest_fraction"
  )
  grid <- .polity_grid_year_aware(data$support)
  .check_polity_pattern_coverage(targets, grid, crop_patterns)
  luh2 <- data$luh2
  luh2_dt <- data.table::data.table(
    year = luh2[["year"]],
    lon = luh2[["lon"]],
    lat = luh2[["lat"]],
    cropland_ha = luh2[["crop_ha"]],
    irrigated_ha = luh2[["irrig_ha"]]
  )
  gridded_dt <- luh2_dt[,
    lapply(.SD, sum),
    by = c("year", "lon", "lat"),
    .SDcols = c("cropland_ha", "irrigated_ha")
  ]
  gridded_cropland <- tibble::new_tibble(
    as.list(gridded_dt),
    nrow = nrow(gridded_dt)
  ) |>
    whep_carry_access(luh2)
  luh2_copy <- if (data.table::is.data.table(luh2)) {
    data.table::copy(luh2)
  } else {
    luh2
  }
  type_cropland <- tibble::new_tibble(
    list(
      year = luh2_copy[["year"]],
      lon = luh2_copy[["lon"]],
      lat = luh2_copy[["lat"]],
      luh2_type = luh2_copy[["luh2_type"]],
      type_ha = luh2_copy[["crop_ha"]],
      type_irrig_ha = luh2_copy[["irrig_ha"]]
    ),
    nrow = nrow(luh2_copy)
  ) |>
    whep_carry_access(luh2)
  list(
    country_areas = .native_target_metadata(targets),
    country_grid = grid,
    crop_patterns = crop_patterns,
    gridded_cropland = gridded_cropland,
    type_cropland = type_cropland,
    manifest = list(
      schema_version = 1L,
      geographic_key = "polity",
      territorial_basis = "source_reported",
      method_irrigation = method,
      input_revisions = data$input_revisions
    )
  )
}

.native_target_metadata <- function(targets) {
  orig <- targets
  targets <- .polity_as_tibble(targets)
  columns <- intersect(c("area_code", "polity_area_code"), names(targets))
  if (length(columns) == 0L) {
    return(whep_carry_access(targets, orig))
  }
  renamed <- paste0("input_", columns)
  if (any(renamed %in% names(targets))) {
    cli::cli_abort(
      "Source numeric metadata has conflicting input-prefixed names.",
      class = "whep_polity_preparation"
    )
  }
  whep_carry_access(
    dplyr::rename(targets, !!!stats::setNames(columns, renamed)),
    orig
  )
}

.write_polity_crop_inputs <- function(inputs, output_dir) {
  rlang::check_installed("nanoparquet")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  tables <- c(
    "country_areas",
    "country_grid",
    "crop_patterns",
    "gridded_cropland",
    "type_cropland"
  )
  filenames <- c(
    "polity_country_areas.parquet",
    "polity_country_grid.parquet",
    "crop_patterns.parquet",
    "gridded_cropland.parquet",
    "type_cropland.parquet"
  )
  paths <- file.path(output_dir, filenames)
  purrr::walk2(inputs[tables], paths, nanoparquet::write_parquet)
  manifest <- inputs$manifest
  manifest$files <- as.list(stats::setNames(
    unname(tools::md5sum(paths)),
    filenames
  ))
  jsonlite::write_json(
    manifest,
    file.path(output_dir, "polity_input_manifest.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  manifest
}

# Global crop presence is insufficient: the source pattern must intersect the
# target's own reporting territory in that year. Supplied zero-pattern rows
# retain the engine's declared behavior; absent rows must not drop a target.
.check_polity_pattern_coverage <- function(targets, grid, patterns) {
  pos_idx <- which(targets[["harvested_area_ha"]] > 0)
  if (length(pos_idx) == 0L) {
    return(invisible(NULL))
  }
  pos_yr <- targets[["year"]][pos_idx]
  pos_pol <- targets[["polity_code"]][pos_idx]
  pos_item <- targets[["item_prod_code"]][pos_idx]
  u_pol <- unique(pos_pol)
  u_item <- unique(pos_item)

  grid_keep <- which(
    grid[["cell_area_frac"]] > 0 & grid[["polity_code"]] %in% u_pol
  )
  pat_keep <- which(patterns[["item_prod_code"]] %in% u_item)

  n_missing <- if (length(grid_keep) == 0L || length(pat_keep) == 0L) {
    length(pos_idx)
  } else if (
    !("year" %in% names(grid)) &&
      rlang::has_name(grid, "polity_code") &&
      !rlang::has_name(grid, "area_code")
  ) {
    .count_missing_interval_cov(
      pos_yr,
      pos_pol,
      pos_item,
      grid[grid_keep, , drop = FALSE],
      patterns[pat_keep, , drop = FALSE]
    )
  } else {
    .count_missing_yearly_cov(
      pos_yr,
      pos_pol,
      pos_item,
      grid[grid_keep, , drop = FALSE],
      patterns[pat_keep, , drop = FALSE]
    )
  }
  if (n_missing > 0L) {
    cli::cli_abort(
      c(
        "Crop allocation patterns lack target polity/year coverage.",
        "x" = "{n_missing} positive crop target{?s} lack local patterns.",
        "i" = "Resolve the source gap or select an explicit estimation method."
      ),
      class = "whep_polity_preparation"
    )
  }
  invisible(NULL)
}

.count_missing_interval_cov <- function(
  pos_yr,
  pos_pol,
  pos_item,
  grid_sub,
  pat_sub
) {
  start_col <- intersect(
    c("valid_from", "start_year", "from_year"),
    names(grid_sub)
  )
  end_col <- intersect(
    c("valid_to", "end_year", "to_year"),
    names(grid_sub)
  )
  n_g <- nrow(grid_sub)
  s_val <- if (length(start_col) > 0L) {
    v <- as.numeric(grid_sub[[start_col[[1L]]]])
    v[is.na(v)] <- -Inf
    v
  } else {
    rep(-Inf, n_g)
  }
  e_val <- if (length(end_col) > 0L) {
    v <- as.numeric(grid_sub[[end_col[[1L]]]])
    v[is.na(v)] <- Inf
    v
  } else {
    rep(Inf, n_g)
  }
  gdt <- unique(data.table::data.table(
    lon = grid_sub[["lon"]],
    lat = grid_sub[["lat"]],
    polity_code = grid_sub[["polity_code"]],
    .start = s_val,
    .end = e_val
  ))
  pdt <- unique(data.table::data.table(
    lon = pat_sub[["lon"]],
    lat = pat_sub[["lat"]],
    item_prod_code = pat_sub[["item_prod_code"]]
  ))
  joined <- merge(
    gdt,
    pdt,
    by = c("lon", "lat"),
    allow.cartesian = TRUE,
    sort = FALSE
  )
  if (nrow(joined) == 0L) {
    return(length(pos_yr))
  }
  avail <- unique(joined[,
    c("polity_code", "item_prod_code", ".start", ".end"),
    with = FALSE
  ])
  av_pol <- avail[["polity_code"]]
  av_item <- avail[["item_prod_code"]]
  av_s <- avail[[".start"]]
  av_e <- avail[[".end"]]
  u_yrs <- sort(unique(pos_yr))
  n_miss <- 0L
  for (yr in u_yrs) {
    p_rows <- which(pos_yr == yr)
    a_rows <- which(av_s <= yr & yr < av_e)
    if (length(a_rows) == 0L) {
      n_miss <- n_miss + length(p_rows)
      next
    }
    covered <- vctrs::vec_in(
      tibble::new_tibble(
        list(polity_code = pos_pol[p_rows], item_prod_code = pos_item[p_rows]),
        nrow = length(p_rows)
      ),
      tibble::new_tibble(
        list(polity_code = av_pol[a_rows], item_prod_code = av_item[a_rows]),
        nrow = length(a_rows)
      )
    )
    n_miss <- n_miss + sum(!covered)
  }
  n_miss
}

.count_missing_yearly_cov <- function(
  pos_yr,
  pos_pol,
  pos_item,
  grid_sub,
  pat_sub
) {
  pdt <- unique(data.table::data.table(
    lon = pat_sub[["lon"]],
    lat = pat_sub[["lat"]],
    item_prod_code = pat_sub[["item_prod_code"]]
  ))
  u_yrs <- sort(unique(pos_yr))
  n_miss <- 0L
  for (yr in u_yrs) {
    p_rows <- which(pos_yr == yr)
    g_yr <- .filter_country_grid_year(grid_sub, yr)
    if (nrow(g_yr) == 0L) {
      n_miss <- n_miss + length(p_rows)
      next
    }
    gdt <- unique(data.table::data.table(
      lon = g_yr[["lon"]],
      lat = g_yr[["lat"]],
      polity_code = g_yr[["polity_code"]]
    ))
    joined <- merge(
      gdt,
      pdt,
      by = c("lon", "lat"),
      allow.cartesian = TRUE,
      sort = FALSE
    )
    if (nrow(joined) == 0L) {
      n_miss <- n_miss + length(p_rows)
      next
    }
    covered <- vctrs::vec_in(
      tibble::new_tibble(
        list(polity_code = pos_pol[p_rows], item_prod_code = pos_item[p_rows]),
        nrow = length(p_rows)
      ),
      tibble::new_tibble(
        list(
          polity_code = joined[["polity_code"]],
          item_prod_code = joined[["item_prod_code"]]
        ),
        nrow = nrow(joined)
      )
    )
    n_miss <- n_miss + sum(!covered)
  }
  n_miss
}
