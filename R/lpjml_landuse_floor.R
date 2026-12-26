# Floor the LPJmL land-use fractions at float32 resolution (whep#985).
#
# The landuse NetCDF that `inst/scripts/prepare_spatialize_all.R` writes is
# float32 (`prec = "float"`). Its values are per-cell band fractions built in
# double precision from `build_gridded_landuse()` allocations, and a filter of
# `value > 0` there is not a tolerance: anything that underflows toward zero
# without reaching it survives, and the cast to float32 then carries it into
# the denormal range (the pre-whep#1088 file's smallest entry was 1.401e-45,
# `FLT_TRUE_MIN`). whep#1088 removed the denormals that came from EarthStat's
# own pattern residue, but not the tail of the allocation itself, which also
# comes from tiny LUH2 `cropland_ha`, tiny national areas and the logit
# capacity redistribution.
#
# The floor is taken from float32 itself, not chosen:
#
# * `FLT_EPSILON = 2^-23` (1.1920929e-07) is the spacing of float32 values
#   relative to their magnitude (24 significand bits). A band fraction below
#   `cell_total * FLT_EPSILON` lies past the last significant bit of the
#   cell's own land-use total: added to that total in float32 it cannot change
#   it, so the file cannot tell it apart from zero at the scale of the cell it
#   describes. This mirrors the `max * FLT_EPSILON` argument
#   `.crop_pattern_signal_floor()` makes for the EarthStat rasters.
# * `FLT_MIN = 2^-126` (1.1754944e-38) is the smallest NORMAL float32. Below
#   it a value is denormal: it has lost significand bits and is slow on some
#   hardware. This catches a cell whose whole total is so small that the
#   relative floor alone would keep a denormal.
#
# Dropped mass is folded back into the same cell's surviving bands, rescaled
# so the cell's total (in double precision, before the float32 cast) is
# exactly what it was. The rescale factor differs from 1 by less than
# `n_bands * FLT_EPSILON`, i.e. by at most a few float32 ULPs. A cell with no
# band left -- every band below `FLT_MIN` -- is dropped outright; its lost
# area is below `32 * FLT_MIN` of a cell, some 1e-31 ha.
#
# `method = "hectare"` adds the floor whep#985 also proposes: on top of the
# float32 floor, drop a band holding less than `min_ha` hectares of its cell
# (default 1 ha, about 3e-6 to 4e-6 of a 30-arcmin cell outside the polar
# rows). Unlike the float32 floor this is a chosen threshold: it decides what
# counts as a real crop stand in LPJmL, which builds a soil column and full
# daily cycle for every non-zero band. The 1 ha default is the issue's
# proposal -- assumed, unverified; no source fixes a minimum stand area. The
# float32 floor stays the writer's default until the maintainer opts in.
# Mass is folded back within the cell as above, and a cell's largest band is
# always kept, so a cell whose every band is under `min_ha` keeps its total
# in one band instead of being emptied.

#' Float32 constants the land-use floor is derived from.
#' @noRd
.float32_epsilon <- function() {
  2^-23
}

#' @noRd
.float32_min_normal <- function() {
  2^-126
}

#' Drop land-use fractions that float32 cannot resolve, conserving each cell.
#'
#' @param lu A data.table with one row per band fraction: key columns named
#'   in `cell_cols` and a double `value` column.
#' @param method `"float32_resolution"` (default) drops fractions below
#'   `cell_total * FLT_EPSILON` or below `FLT_MIN`; `"denormal"` drops only
#'   those below `FLT_MIN`; `"hectare"` applies the float32 floor and also
#'   drops bands under `min_ha` hectares (needs a `cell_area_ha` column),
#'   always keeping each cell's largest band; `"none"` returns `lu` unchanged.
#' @param cell_cols Columns identifying one cell's land-use vector.
#' @param min_ha Smallest band area, in hectares, kept by `"hectare"`.
#' @return A data.table with the same columns, fewer rows, and every cell's
#'   `sum(value)` unchanged to double precision.
#' @noRd
.floor_landuse_fractions <- function(
  lu,
  method = c("float32_resolution", "denormal", "hectare", "none"),
  cell_cols = c("year", "row", "col"),
  min_ha = 1
) {
  method <- rlang::arg_match(method)
  .check_landuse_floor_input(lu, cell_cols)
  if (method == "hectare") {
    .check_landuse_floor_hectare(lu, min_ha, cell_cols)
  }
  if (method == "none" || nrow(lu) == 0L) {
    out <- data.table::copy(data.table::as.data.table(lu))
    return(whep_carry_access(out, lu))
  }
  dt <- data.table::copy(data.table::as.data.table(lu))
  if (is.integer(dt[["value"]])) {
    data.table::set(dt, j = "value", value = as.double(dt[["value"]]))
  }
  st <- .floor_rename_clashes(dt, cell_cols)
  dt <- st$dt
  by_cols <- st$cell_cols
  dt[, cell_total_ := sum(value), by = by_cols]
  rel <- if (method == "denormal") 0 else .float32_epsilon()
  dt[,
    keep_ := value >= .float32_min_normal() & value >= cell_total_ * rel
  ]
  if (method == "hectare") {
    dt[,
      keep_ := keep_ &
        (value * cell_area_ha >= min_ha | value == max(value)),
      by = by_cols
    ]
  }
  dt[, kept_total_ := sum(value[keep_]), by = by_cols]
  out <- dt[keep_ == TRUE]
  out[, value := value * (cell_total_ / kept_total_)]
  out[, c("cell_total_", "keep_", "kept_total_") := NULL]
  if (length(st$old) > 0L) {
    data.table::setnames(out, st$tmp, st$old)
  }
  whep_carry_access(out[], lu)
}

#' @noRd
.floor_rename_clashes <- function(dt, cell_cols) {
  scratch <- c("cell_total_", "keep_", "kept_total_")
  clash <- intersect(scratch, names(dt))
  if (length(clash) == 0L) {
    return(list(
      dt = dt,
      cell_cols = cell_cols,
      old = character(),
      tmp = character()
    ))
  }
  used <- c(names(dt), scratch)
  tmp <- character(length(clash))
  for (i in seq_along(clash)) {
    cand <- paste0(".whep_usr_", clash[[i]])
    while (cand %in% used) {
      cand <- paste0(cand, "_")
    }
    tmp[[i]] <- cand
    used <- c(used, cand)
  }
  data.table::setnames(dt, clash, tmp)
  hit <- match(cell_cols, clash)
  cell_cols[!is.na(hit)] <- tmp[hit[!is.na(hit)]]
  list(dt = dt, cell_cols = cell_cols, old = clash, tmp = tmp)
}

#' @noRd
.check_landuse_floor_input <- function(lu, cell_cols) {
  if (!is.data.frame(lu)) {
    cli::cli_abort(
      "{.arg lu} must be a data frame or data.table.",
      class = "whep_landuse_floor_columns"
    )
  }
  bad_cols <- !is.character(cell_cols) ||
    length(cell_cols) == 0L ||
    anyNA(cell_cols) ||
    any(!nzchar(cell_cols)) ||
    anyDuplicated(cell_cols) > 0L ||
    "value" %in% cell_cols
  if (bad_cols) {
    cli::cli_abort(
      "{.arg cell_cols} must be unique non-empty column names excluding
       {.field value}.",
      class = "whep_landuse_floor_columns"
    )
  }
  missing <- setdiff(c(cell_cols, "value"), names(lu))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg lu} is missing column{?s} {.field {missing}}.",
      class = "whep_landuse_floor_columns"
    )
  }
  val <- lu[["value"]]
  if (!is.numeric(val) || any(!is.finite(val)) || any(val < 0)) {
    cli::cli_abort(
      "Column {.field value} of {.arg lu} must be finite and non-negative.",
      class = "whep_landuse_floor_values"
    )
  }
  invisible(lu)
}

#' @noRd
.check_landuse_floor_hectare <- function(
  lu,
  min_ha,
  cell_cols = character()
) {
  if ("cell_area_ha" %in% cell_cols) {
    cli::cli_abort(
      "{.arg cell_cols} must not include {.field cell_area_ha} for the hectare
       floor.",
      class = "whep_landuse_floor_columns"
    )
  }
  if (!rlang::has_name(lu, "cell_area_ha")) {
    cli::cli_abort(
      "{.arg lu} needs column {.field cell_area_ha} for the hectare floor.",
      class = "whep_landuse_floor_columns"
    )
  }
  area <- lu[["cell_area_ha"]]
  bad_min <- !is.numeric(min_ha) ||
    length(min_ha) != 1L ||
    !is.finite(min_ha) ||
    min_ha < 0
  if (
    bad_min ||
      !is.numeric(area) ||
      any(!is.finite(area)) ||
      any(area <= 0)
  ) {
    cli::cli_abort(
      "{.arg min_ha} must be one non-negative number and {.field
       cell_area_ha} finite and positive.",
      class = "whep_landuse_floor_values"
    )
  }
  invisible(lu)
}
