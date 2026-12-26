# Gridded critical-nitrogen layers from Schulte-Uebbing et al. (2022),
# doi:10.1038/s41586-022-05158-2 (data archive Zenodo
# doi:10.5281/zenodo.6395016, CC-BY-4.0).
#
# CONFIRMED FORMAT (archive inspected; see plans/sjos_n_critical_n_format.md):
# - Every layer is an ESRI ASCII grid (.asc): 6 header lines
#   (ncols nrows xllcorner yllcorner cellsize NODATA_value) then the value
#   matrix, row 1 = north (ymax). Global 0.5-degree grid, 720 x 360, EPSG:4326.
# - Units kg N ha-1 yr-1 (year-2010 snapshot), except the "Threshold
#   exceedance by impact" layer (threshold_exc_<land_use>.asc, read as
#   var = "threshold_exceedance"), a categorical 1-8 code of which thresholds
#   are EXCEEDED in the cell. It does not say which threshold binds; that is
#   the argmin of the three threshold-specific critical surpluses, derived by
#   build_critical_n_binding().
# - Read via a small base-R parser (no terra dependency): the tested paths
#   (example, data=) never touch the filesystem, and the real read is pure
#   base R + tibble, so there is no data.table Git-Bash segfault surface.

#' Read a Schulte-Uebbing gridded critical-nitrogen layer.
#'
#' @description
#' Reads one 0.5-degree gridded critical-nitrogen layer from the
#' Schulte-Uebbing et al. (2022) archive (doi:10.5281/zenodo.6395016) onto
#' WHEP's grid: the critical nitrogen surplus, the critical nitrogen input,
#' the exceedance of the critical surplus, the three medium-specific critical
#' losses (ammonia emission, groundwater leaching, surface-water load), or the
#' threshold-exceedance map. Values are in kg N per hectare per year (a
#' categorical 1-8 impact code for `threshold_exceedance`). The critical
#' surplus, input and exceedance are selectable by `threshold` (minimum of all
#' media, surface water, groundwater or deposition) and `land_use` (all
#' agricultural land, arable only, or intensively managed grassland); the three
#' critical losses and the threshold-exceedance map ignore `threshold`.
#'
#' The threshold-exceedance map (the archive's "Threshold exceedance by
#' impact" folder, `threshold_exc_<land_use>.asc`) records which thresholds are
#' exceeded in a cell, not which one binds. The threshold that binds, the one
#' with the lowest critical surplus, is derived by
#' [build_critical_n_binding()]. The layer was formerly requested as
#' `var = "binding_threshold"`; that name still reads it, with a deprecation
#' warning, and the result is stamped `critical_var = "threshold_exceedance"`.
#'
#' The archive
#' directory comes from `dir`, else the `WHEP_CRITICAL_N_DIR` environment
#' variable, else a local cache that is populated by downloading the archive
#' from Zenodo on first use (see `dir`).
#'
#' `method = "reproduced"` returns the same layer recomputed from the
#' archive's own 2010 inputs with the source's equations by
#' [calculate_critical_n()], instead of the deposited raster. It covers the
#' critical surplus, the critical input and the surplus exceedance, matches
#' the deposited layers closely but not exactly (see
#' [calculate_critical_n()]), and is stamped in `method_critical_n` and
#' `critical_source` so it is never read as the deposited surface.
#'
#' @param var Which critical-nitrogen layer to read: one of
#'   `"critical_n_surplus"`, `"critical_n_input"`, `"exceedance"`,
#'   `"crit_nh3_emission"`, `"crit_leaching_gw"`, `"crit_load_sw"` or
#'   `"threshold_exceedance"`. `"binding_threshold"` is a deprecated alias of
#'   `"threshold_exceedance"`.
#' @param threshold Impact threshold selecting the critical value: `"mi"`
#'   (minimum across media, the collapsed boundary), `"sw"` (surface-water
#'   eutrophication), `"gw"` (groundwater nitrate) or `"de"` (atmospheric or
#'   terrestrial deposition). Ignored by the critical-loss and
#'   threshold-exceedance layers.
#' @param land_use Land-use scope: `"all"` (arable plus intensively managed
#'   grassland), `"ara"` (arable only) or `"igl"` (intensively managed
#'   grassland). Ignored by the critical-loss layers (`crit_nh3_emission`,
#'   `crit_leaching_gw`, `crit_load_sw`), which have a single land-use-agnostic
#'   file; used by the threshold-exceedance map and the
#'   surplus/input/exceedance layers.
#' @param dir Optional path to the archive directory, overriding
#'   `WHEP_CRITICAL_N_DIR`. Defaults to `NULL`, in which case the archive is
#'   resolved as: `dir`, then `WHEP_CRITICAL_N_DIR`, then a local cache under
#'   `rappdirs::user_cache_dir("whep")`. When the cache is empty the 18.4 MB
#'   CC-BY-4.0 Zenodo archive is downloaded, verified against its published
#'   MD5 and unpacked there on first use, so a plain `read_critical_n()` call
#'   works with nothing configured. Unpacking needs a 7-Zip extractor: the
#'   `archive` package (system libarchive) or a `7z` binary on `PATH`. With
#'   neither, the call aborts after the download, naming the command to run.
#' @param data Optional pre-read tibble (`lon`, `lat`, `value`) returned
#'   directly instead of reading the archive, for tests and injection.
#'   Defaults to `NULL`.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @param verify_source If `TRUE` (default), real archive reads verify the
#'   selected critical raster and its source-area/IMAGE support rasters against
#'   the package's versioned content manifest before parsing. Ignored for
#'   `data` and `example` injection.
#' @param method Where the layer comes from: `"archive"` (default) reads the
#'   deposited raster; `"reproduced"` recomputes it with
#'   [calculate_critical_n()] from the archive's 2010 inputs. `"reproduced"`
#'   supports `var = "critical_n_surplus"`, `"critical_n_input"` and
#'   `"exceedance"` and aborts for the other layers.
#' @return A tibble with `lon`, `lat` (0.5-degree cell centres), `value`
#'   (kg N per hectare per year; a categorical impact code for
#'   `threshold_exceedance`) and retained layer provenance: `critical_var`,
#'   `critical_threshold`, `critical_land_use`, `critical_year` and
#'   `critical_source`, canonical integer `cell_id`/row/column keys, deposited
#'   `source_area_ha`, IMAGE-region membership, DOI/version, archive checksum
#'   and `method_critical_n` (`"archive"` or `"reproduced"`). NODATA cells are
#'   dropped.
#' @export
#' @examples
#' read_critical_n(example = TRUE)
read_critical_n <- function(
  var = c(
    "critical_n_surplus",
    "critical_n_input",
    "exceedance",
    "crit_nh3_emission",
    "crit_leaching_gw",
    "crit_load_sw",
    "threshold_exceedance",
    "binding_threshold"
  ),
  threshold = c("mi", "sw", "gw", "de"),
  land_use = c("all", "ara", "igl"),
  dir = NULL,
  data = NULL,
  example = FALSE,
  verify_source = TRUE,
  method = c("archive", "reproduced")
) {
  var <- .critn_resolve_var(rlang::arg_match(var))
  threshold <- rlang::arg_match(threshold)
  land_use <- rlang::arg_match(land_use)
  method <- rlang::arg_match(method)
  .critn_check_method(method, var)
  resolved_dir <- NULL
  grid <- if (isTRUE(example)) {
    .example_critical_n()
  } else if (!is.null(data)) {
    data
  } else if (method == "reproduced") {
    resolved_dir <- .resolve_critical_n_dir(dir)
    .critn_reproduced_layer(resolved_dir, var, threshold, land_use)
  } else {
    resolved_dir <- .resolve_critical_n_dir(dir)
    if (
      isTRUE(verify_source) &&
        var %in% c("critical_n_surplus", "critical_n_input") &&
        .critn_has_source_geometry(resolved_dir, var, threshold, land_use)
    ) {
      .critn_verify_selected(resolved_dir, var, threshold, land_use)
    }
    .read_critical_n_file(resolved_dir, var, threshold, land_use)
  }
  if (
    !is.null(resolved_dir) &&
      var %in% c("critical_n_surplus", "critical_n_input")
  ) {
    grid <- .critical_n_attach_support(grid, resolved_dir, land_use)
  }
  .critical_n_finalize(grid, var, threshold, land_use, method) |>
    whep_carry_access(data)
}

#' Derive the binding critical-nitrogen threshold per cell.
#'
#' @description
#' Identifies, for every 0.5-degree cell, the impact threshold whose critical
#' nitrogen surplus is lowest among the three threshold-specific surfaces of
#' Schulte-Uebbing et al. (2022): atmospheric deposition (`"de"`), groundwater
#' nitrate (`"gw"`) and surface-water eutrophication (`"sw"`). That threshold
#' is the one that binds. The archive's own threshold-exceedance map
#' ([read_critical_n()] with `var = "threshold_exceedance"`) is a different
#' quantity: it records which thresholds the 2010 surplus exceeds.
#'
#' `binding_threshold` is `"deposition"`, `"groundwater"`,
#' `"surface_water"`, a two-way tie, `"yield_potential_cap"` or
#' `"non_agricultural_floor"`. A two-way tie is recorded explicitly by joining
#' both tied thresholds with `+` in that fixed order, for example
#' `"groundwater+surface_water"`. Ties are exact equalities of the deposited
#' values: on the real archive no surface lies within 1e-6 kg N/ha of the cell
#' minimum without equalling it, so a tolerance would change nothing. A cell
#' missing from any of the three surfaces gets `NA`.
#'
#' A cell where all three critical surpluses are equal has no environmental
#' threshold that binds on its own. Schulte-Uebbing et al. (2022, Nature 610,
#' Methods) set such a threshold-independent value by one of two rules, and
#' the label names which one:
#'
#' * `"non_agricultural_floor"`: all three thresholds are exceeded (each
#'   threshold-specific exceedance of the critical surplus is positive) or the
#'   tied critical surplus is negative. The source's "Aggregation to regional
#'   and planetary boundaries" section states: "Where N losses from
#'   non-agricultural sources alone exceeded thresholds, critical N inputs
#'   from fertilizer and manure were set to zero." The critical input is then
#'   the fixation and deposition left over, the same for every threshold.
#' * `"yield_potential_cap"`: every other tie. Step 4 of the source's Methods
#'   reads: "for areas with no threshold exceedance, cut off critical inputs
#'   and surplus at a maximum value, set to the input level required to obtain
#'   crop yield potentials", with `Nin(crit,max) = Nup(Yp) / NUE(act)`, where
#'   `Nup(Yp)` is crop nitrogen uptake at potential yield and `NUE(act)` the
#'   current nitrogen use efficiency, "capped ... at 0.8".
#'
#' A tie whose critical surplus is not negative and whose exceedance is
#' missing on any threshold cannot be assigned to either rule and gets `NA`.
#' On the real archive the three critical inputs are identical in every tied
#' cell. The two labels count 293 floor and 8,895 cap cells of 28,573 for
#' `"ara"`, 293 and 9,138 of 28,881 for `"all"`, and 0 and 1,727 of 11,740
#' for `"igl"`. The split matches the archive's threshold-exceedance map
#' exactly: every floor cell carries code 8 and every cap cell code 1. The 293
#' floor cells include 3 with a negative critical surplus (minimum -21.78
#' kg N/ha), and their median critical input is 38.7 kg N/ha against 90.7 for
#' the `"all"` cap cells.
#'
#' When the deposited minimum-of-all-media surface (`"mi"`) is supplied,
#' `binding_matches_mi` reports whether it equals the lowest of the three
#' threshold-specific surpluses. Where it does not, the relation between
#' `"mi"` and the three surfaces is undetermined: `"mi"` differs from
#' `min(de, gw, sw)` there and the source text does not explain why. On the
#' real archive this happens in 1,623 of 28,573 cells for `"ara"` (maximum
#' gap 159.5 kg N/ha), 1,540 of 28,881 for `"all"` (159.5 kg N/ha) and 1,480
#' of 11,740 for `"igl"` (479.1 kg N/ha), with `"mi"` above the minimum in
#' some cells and below it in others. `binding_threshold` still names the
#' argmin of the three surfaces in those cells.
#'
#' @param critical Optional named list of [read_critical_n()] critical-surplus
#'   layers (`var = "critical_n_surplus"`) with elements `de`, `gw` and `sw`,
#'   and optionally `mi`, each stamped with its own threshold and with
#'   `land_use`. When `NULL` (default) the four layers are read from the
#'   archive with [read_critical_n()], together with `exceedance`.
#' @param exceedance Named list of [read_critical_n()] exceedance layers
#'   (`var = "exceedance"`) with elements `de`, `gw` and `sw`, used only to
#'   tell the two kinds of three-way tie apart. Required when `critical` is
#'   supplied; read from the archive when both are `NULL` (default).
#' @param land_use Land-use scope: `"all"`, `"ara"` or `"igl"`, as in
#'   [read_critical_n()]. Supplied layers must carry this scope.
#' @param dir Optional archive directory passed to [read_critical_n()] when
#'   `critical` is `NULL`.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @param method Where the layers come from when `critical` is `NULL`:
#'   `"archive"` (default) reads the deposited rasters via [read_critical_n()];
#'   `"reproduced"` computes all four thresholds and their exceedances in a
#'   single [calculate_critical_n()] pass. Ignored when `critical` is supplied
#'   (the method stamp is taken from the supplied layers instead).
#' @return A tibble with one row per cell: `cell_id`, `lon`, `lat`,
#'   `critical_land_use`, the three threshold-specific critical surpluses
#'   `critical_de_kgn_ha`, `critical_gw_kgn_ha`, `critical_sw_kgn_ha` (kg N per
#'   hectare per year), their exceedances `exceedance_de_kgn_ha`,
#'   `exceedance_gw_kgn_ha`, `exceedance_sw_kgn_ha`, the minimum critical
#'   surplus `binding_critical_kgn_ha`, the `binding_threshold` label, the
#'   deposited `critical_mi_kgn_ha`, the logical `binding_matches_mi` (both
#'   `NA` when `mi` is not supplied) and `method_critical_n` (`"archive"` or
#'   `"reproduced"`).
#' @export
#' @examples
#' build_critical_n_binding(example = TRUE)
build_critical_n_binding <- function(
  critical = NULL,
  exceedance = NULL,
  land_use = c("all", "ara", "igl"),
  dir = NULL,
  example = FALSE,
  method = c("archive", "reproduced")
) {
  method <- rlang::arg_match(method)
  if (isTRUE(example)) {
    return(.example_critical_n_binding())
  }
  land_use <- rlang::arg_match(land_use)
  if (is.null(critical)) {
    if (method == "reproduced") {
      layers <- .critn_binding_reproduced(land_use, dir)
      critical <- layers$critical
      exceedance <- exceedance %||% layers$exceedance
    } else {
      critical <- .critn_read_thresholds(land_use, dir)
      exceedance <- exceedance %||%
        .critn_read_thresholds(land_use, dir, "exceedance")
    }
  }
  .critn_validate_thresholds(critical, land_use)
  .critn_validate_exceedance(exceedance, land_use)
  method_stamp <- .critn_check_binding_method(critical, exceedance, method)
  wide <- .critn_binding_wide(critical, exceedance)
  out <- .critn_label_binding(wide)
  n <- nrow(out)
  out <- tibble::new_tibble(
    list(
      cell_id = out$cell_id,
      lon = out$lon,
      lat = out$lat,
      critical_land_use = rep(land_use, n),
      critical_de_kgn_ha = out$critical_de_kgn_ha,
      critical_gw_kgn_ha = out$critical_gw_kgn_ha,
      critical_sw_kgn_ha = out$critical_sw_kgn_ha,
      exceedance_de_kgn_ha = out$exceedance_de_kgn_ha,
      exceedance_gw_kgn_ha = out$exceedance_gw_kgn_ha,
      exceedance_sw_kgn_ha = out$exceedance_sw_kgn_ha,
      binding_critical_kgn_ha = out$binding_critical_kgn_ha,
      binding_threshold = out$binding_threshold,
      critical_mi_kgn_ha = out$critical_mi_kgn_ha,
      binding_matches_mi = out$binding_matches_mi,
      method_critical_n = rep(method_stamp, n)
    ),
    nrow = n
  )
  whep_carry_access(out, critical, exceedance)
}

# ---- Private helpers --------------------------------------------------

# The reproduction computes allowances; the deposited loss and
# threshold-exceedance maps have no reproduced counterpart here.
.critn_check_method <- function(method, var) {
  supported <- c("critical_n_surplus", "critical_n_input", "exceedance")
  if (method == "reproduced" && !var %in% supported) {
    cli::cli_abort(
      c(
        "{.code method = \"reproduced\"} does not cover {.val {var}}.",
        i = "It recomputes {.val {supported}}; read {.val {var}} with
             {.code method = \"archive\"}."
      ),
      class = "whep_critn_method_unsupported"
    )
  }
  invisible(TRUE)
}

.critn_as_clean_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    return(
      tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
        whep_carry_access(x)
    )
  }
  x
}

.critn_check_numeric_val <- function(v, label) {
  if (is.numeric(v)) {
    return(v)
  }
  if (is.logical(v) && all(is.na(v))) {
    return(as.numeric(v))
  }
  cli::cli_abort(
    "{.field {label}} must be numeric, not {.cls {class(v)}}."
  )
}

# One layer of calculate_critical_n() in the deposited layer's lon/lat/value
# form. "exceedance" is the surplus exceedance, current minus critical, as
# in the archive's "Exeedance of critical N surpluses" folder.
.critn_reproduced_layer <- function(dir, var, threshold, land_use) {
  reproduced <- calculate_critical_n(dir = dir)
  reproduced |>
    dplyr::filter(
      .data$critical_threshold == .env$threshold,
      .data$critical_land_use == .env$land_use
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      value = switch(
        var,
        critical_n_surplus = .data$critical_n_surplus_kgn_ha,
        critical_n_input = .data$critical_n_input_kgn_ha,
        exceedance = .data$current_n_surplus_kgn_ha -
          .data$critical_n_surplus_kgn_ha
      )
    ) |>
    whep_carry_access(reproduced)
}

# "binding_threshold" named the threshold-exceedance map, which records the
# thresholds a cell EXCEEDS, not the one that binds. The old name keeps working
# so existing calls do not break, but it warns and is stamped with the new one.
.critn_resolve_var <- function(var) {
  if (var != "binding_threshold") {
    return(var)
  }
  cli::cli_warn(
    c(
      "{.code var = \"binding_threshold\"} is deprecated.",
      i = "The layer records which thresholds are exceeded, not which binds;
           request it as {.code var = \"threshold_exceedance\"}.",
      i = "The binding threshold itself comes from
           {.fn build_critical_n_binding}."
    ),
    class = "whep_critn_var_deprecated"
  )
  "threshold_exceedance"
}

.critn_read_thresholds <- function(
  land_use,
  dir,
  var = "critical_n_surplus"
) {
  thresholds <- if (var == "exceedance") {
    c("de", "gw", "sw")
  } else {
    c("de", "gw", "sw", "mi")
  }
  purrr::map(
    rlang::set_names(thresholds),
    \(threshold) {
      read_critical_n(
        var,
        threshold = threshold,
        land_use = land_use,
        dir = dir
      )
    }
  )
}

# Build all four critical-surplus and three exceedance layers from one
# calculate_critical_n() pass so build_critical_n_binding(method = "reproduced")
# does not recompute the full global grid seven times.
.critn_binding_reproduced <- function(land_use, dir) {
  reproduced <- calculate_critical_n(dir = dir) |>
    dplyr::filter(.data$critical_land_use == .env$land_use)
  thresholds <- c("de", "gw", "sw", "mi")
  list(
    critical = purrr::map(
      rlang::set_names(thresholds),
      \(th) {
        .critn_binding_layer_from(
          reproduced,
          th,
          land_use,
          "critical_n_surplus"
        )
      }
    ),
    exceedance = purrr::map(
      rlang::set_names(thresholds[1:3]),
      \(th) .critn_binding_layer_from(reproduced, th, land_use, "exceedance")
    )
  )
}

.critn_binding_layer_from <- function(reproduced, threshold, land_use, var) {
  sub <- dplyr::filter(reproduced, .data$critical_threshold == .env$threshold)
  value <- if (var == "critical_n_surplus") {
    sub$critical_n_surplus_kgn_ha
  } else {
    sub$current_n_surplus_kgn_ha - sub$critical_n_surplus_kgn_ha
  }
  tibble::tibble(
    lon = sub$lon,
    lat = sub$lat,
    value = value
  ) |>
    whep_carry_access(reproduced) |>
    .critical_n_finalize(var, threshold, land_use, method = "reproduced")
}

# Every threshold and exceedance layer entering build_critical_n_binding()
# must share one critical method; layers predating the stamp default to
# "archive".
.critn_check_binding_method <- function(
  critical,
  exceedance,
  default_method = "archive"
) {
  crit_names <- intersect(c("de", "gw", "sw", "mi"), names(critical))
  layers <- c(
    rlang::set_names(critical[crit_names], paste0("critical$", crit_names)),
    rlang::set_names(
      exceedance[c("de", "gw", "sw")],
      paste0("exceedance$", c("de", "gw", "sw"))
    )
  )
  observed <- purrr::imap(layers, \(layer, nm) {
    if (nrow(layer) == 0L) {
      return(character())
    }
    if (!rlang::has_name(layer, "method_critical_n")) {
      return("archive")
    }
    u <- unique(layer$method_critical_n)
    if (!is.character(u) || anyNA(u) || any(!nzchar(u)) || length(u) > 1L) {
      cli::cli_abort(
        c(
          "The binding layer {.field {nm}} has invalid or mixed
           {.field method_critical_n} values.",
          i = "Read every layer with one consistent {.arg method} in
               {.fn read_critical_n}."
        ),
        class = "whep_critn_mixed_method"
      )
    }
    u
  })
  present <- observed[lengths(observed) > 0L]
  if (length(present) == 0L) {
    return(default_method)
  }
  methods <- vapply(present, `[[`, character(1L), 1L)
  if (length(unique(methods)) > 1L) {
    cli::cli_abort(
      c(
        "The binding layers come from different critical-nitrogen methods.",
        x = "{.field {names(methods)}}: {.val {methods}}.",
        i = "Read every layer with the same {.arg method} in
             {.fn read_critical_n}."
      ),
      class = "whep_critn_mixed_method"
    )
  }
  methods[[1L]]
}

# The exceedance layers only classify three-way ties, but without them a tie
# cannot be assigned to either source rule, so their absence is refused here
# rather than turned into a guessed label.
.critn_validate_exceedance <- function(exceedance, land_use) {
  if (
    !is.list(exceedance) ||
      is.data.frame(exceedance) ||
      !all(c("de", "gw", "sw") %in% names(exceedance))
  ) {
    cli::cli_abort(c(
      "{.arg exceedance} must be a named list with elements {.val de},
       {.val gw} and {.val sw}.",
      i = "Read each with {.code read_critical_n(\"exceedance\", threshold)};
           they tell a yield-potential cap from a non-agricultural floor."
    ))
  }
  purrr::iwalk(
    exceedance[c("de", "gw", "sw")],
    \(layer, threshold) {
      .critn_validate_layer(layer, threshold, land_use, "exceedance")
    }
  )
  invisible(TRUE)
}

.critn_validate_thresholds <- function(critical, land_use) {
  if (
    !is.list(critical) ||
      is.data.frame(critical) ||
      !all(c("de", "gw", "sw") %in% names(critical))
  ) {
    cli::cli_abort(
      "{.arg critical} must be a named list with elements {.val de},
       {.val gw} and {.val sw}, and optionally {.val mi}."
    )
  }
  purrr::iwalk(
    critical[intersect(c("de", "gw", "sw", "mi"), names(critical))],
    \(layer, threshold) .critn_validate_layer(layer, threshold, land_use)
  )
  invisible(TRUE)
}

# Each element must be the expected layer (the critical SURPLUS, or its
# exceedance) of its own threshold and of the requested land use: a
# critical-input or wrong-scope grid would otherwise be compared silently.
.critn_validate_layer <- function(
  layer,
  threshold,
  land_use,
  var = "critical_n_surplus"
) {
  label <- paste0(var, "$", threshold)
  if (!is.data.frame(layer)) {
    cli::cli_abort(
      "{.field {label}} must be a data frame, not {.cls {class(layer)}}."
    )
  }
  .check_columns(
    layer,
    c(
      "lon",
      "lat",
      "value",
      "critical_var",
      "critical_threshold",
      "critical_land_use"
    ),
    label
  )
  .critn_check_numeric_val(layer$value, paste0(label, "$value"))
  if (nrow(layer) == 0L) {
    return(invisible(TRUE))
  }
  stamps <- list(
    critical_var = var,
    critical_threshold = threshold,
    critical_land_use = land_use
  )
  purrr::iwalk(stamps, \(expected, col) {
    found <- unique(layer[[col]])
    if (!identical(found, expected)) {
      cli::cli_abort(c(
        "{.field {var}${threshold}} is not the expected layer.",
        i = "Expected {.field {col}} {.val {expected}}; found {.val {found}}."
      ))
    }
  })
  invisible(TRUE)
}

.critn_keyed_layer <- function(layer, label) {
  clean <- .critn_as_clean_tibble(layer)
  keyed <- .nbx_add_cell_key(clean, label)
  list(
    cell_id = keyed$cell_id,
    lon = keyed$lon,
    lat = keyed$lat,
    value = as.numeric(keyed$value),
    label = label
  )
}

.critn_merge_keyed <- function(layers) {
  for (k in layers) {
    if (anyDuplicated(k$cell_id) > 0L) {
      cli::cli_abort(
        "Duplicate cell keys in {.field {k$label}} (expected one-to-one)."
      )
    }
  }
  ref <- layers[[1L]]
  same_grid <- length(layers) == 1L ||
    all(vapply(
      layers[-1L],
      \(k) {
        identical(k$cell_id, ref$cell_id) &&
          identical(k$lon, ref$lon) &&
          identical(k$lat, ref$lat)
      },
      logical(1L)
    ))
  if (same_grid) {
    ord <- order(ref$cell_id)
    vals <- lapply(layers, \(k) k$value[ord])
    return(tibble::new_tibble(
      c(
        list(
          cell_id = ref$cell_id[ord],
          lon = ref$lon[ord],
          lat = ref$lat[ord]
        ),
        vals
      ),
      nrow = length(ord)
    ))
  }
  u_ids <- sort(unique(unlist(
    lapply(layers, `[[`, "cell_id"),
    use.names = FALSE
  )))
  n_u <- length(u_ids)
  lon_u <- rep(NA_real_, n_u)
  lat_u <- rep(NA_real_, n_u)
  matches <- lapply(layers, \(k) match(u_ids, k$cell_id))
  for (i in seq_along(layers)) {
    k <- layers[[i]]
    m <- matches[[i]]
    new_c <- !is.na(m) & is.na(lon_u)
    if (any(new_c)) {
      lon_u[new_c] <- k$lon[m[new_c]]
      lat_u[new_c] <- k$lat[m[new_c]]
    }
  }
  vals <- rlang::set_names(
    lapply(seq_along(layers), \(i) layers[[i]]$value[matches[[i]]]),
    names(layers)
  )
  tibble::new_tibble(
    c(list(cell_id = u_ids, lon = lon_u, lat = lat_u), vals),
    nrow = n_u
  )
}

.critn_binding_wide <- function(critical, exceedance) {
  crit_th <- intersect(c("de", "gw", "sw", "mi"), names(critical))
  exc_th <- c("de", "gw", "sw")
  crit_layers <- rlang::set_names(
    lapply(crit_th, \(th) {
      .critn_keyed_layer(critical[[th]], paste0("critical$", th))
    }),
    paste0("critical_", crit_th, "_kgn_ha")
  )
  exc_layers <- rlang::set_names(
    lapply(exc_th, \(th) {
      .critn_keyed_layer(exceedance[[th]], paste0("exceedance$", th))
    }),
    paste0("exceedance_", exc_th, "_kgn_ha")
  )
  .critn_merge_keyed(c(crit_layers, exc_layers))
}

# Argmin of the three threshold-specific critical surpluses, with a two-way tie
# named in the fixed deposition/groundwater/surface_water order. All three
# equal means no environmental threshold binds on its own; the tie is then
# assigned to the source rule that produced it (see the roxygen above).
.critn_label_binding <- function(wide) {
  n <- nrow(wide)
  mi <- if (rlang::has_name(wide, "critical_mi_kgn_ha")) {
    wide$critical_mi_kgn_ha
  } else {
    rep(NA_real_, n)
  }
  de <- wide$critical_de_kgn_ha
  gw <- wide$critical_gw_kgn_ha
  sw <- wide$critical_sw_kgn_ha
  low <- pmin(de, gw, sw)
  mask <- as.integer(de == low) +
    2L * as.integer(gw == low) +
    4L * as.integer(sw == low)
  lut <- c(
    "deposition",
    "groundwater",
    "deposition+groundwater",
    "surface_water",
    "deposition+surface_water",
    "groundwater+surface_water",
    NA_character_
  )
  label <- lut[mask]
  is_tie <- de == gw & gw == sw
  tie_label <- .critn_tie_rule(
    low,
    wide$exceedance_de_kgn_ha,
    wide$exceedance_gw_kgn_ha,
    wide$exceedance_sw_kgn_ha
  )
  binding_threshold <- .critn_ifelse(is_tie, tie_label, label)
  tibble::new_tibble(
    list(
      cell_id = wide$cell_id,
      lon = wide$lon,
      lat = wide$lat,
      critical_de_kgn_ha = de,
      critical_gw_kgn_ha = gw,
      critical_sw_kgn_ha = sw,
      exceedance_de_kgn_ha = wide$exceedance_de_kgn_ha,
      exceedance_gw_kgn_ha = wide$exceedance_gw_kgn_ha,
      exceedance_sw_kgn_ha = wide$exceedance_sw_kgn_ha,
      binding_critical_kgn_ha = low,
      binding_threshold = binding_threshold,
      critical_mi_kgn_ha = mi,
      binding_matches_mi = mi == low
    ),
    nrow = n
  )
}

# Which source rule set a three-way tie. A negative tied surplus can only come
# from zeroed fertilizer and manure (the non-agricultural floor); otherwise the
# floor applies where every threshold is exceeded and the yield-potential cap
# where none is. A non-negative tie with any exceedance missing stays NA.
.critn_tie_rule <- function(tied, exc_de, exc_gw, exc_sw) {
  any_exc_na <- is.na(exc_de) | is.na(exc_gw) | is.na(exc_sw)
  all_exceeded <- !any_exc_na & exc_de > 0 & exc_gw > 0 & exc_sw > 0
  neg <- !is.na(tied) & tied < 0
  .critn_ifelse(
    neg,
    "non_agricultural_floor",
    .critn_ifelse(
      any_exc_na,
      NA_character_,
      .critn_ifelse(
        all_exceeded,
        "non_agricultural_floor",
        "yield_potential_cap"
      )
    )
  )
}

# Resolve the critical-nitrogen archive directory: an explicit argument, else
# the env var, else the local cache (populated by fetching the Zenodo archive
# on first use, the same download-on-demand pattern .provinces_shapefile()
# uses in R/natural_earth.R). The archive is 18.4 MB and CC-BY-4.0, so it is
# small enough and freely enough licensed to fetch rather than require by hand.
.resolve_critical_n_dir <- function(dir = NULL) {
  .resolve_whep_path(dir, "WHEP_CRITICAL_N_DIR", required = FALSE) %||%
    .critn_cached_dir()
}

.critn_cache_dir <- function() {
  file.path(rappdirs::user_cache_dir("whep"), "critical_n")
}

# The single .7z asset of Zenodo record 6395016 (Schulte-Uebbing et al. 2022,
# CC-BY-4.0) and its published MD5, both read off the record's API metadata.
.critn_archive_url <- function() {
  paste0(
    "https://zenodo.org/api/records/6395016/files/",
    "Global_critical_N_surpluses_and_N_inputs_and_their_exceedances.7z/content"
  )
}

.critn_archive_md5 <- function() "d6b4bf88e9b140bd25a147396e371733"

.critn_source_doi <- function() "10.5281/zenodo.6395016"

.critn_source_version <- function() "1.0"

# The single top-level directory the archive unpacks into. Its presence under
# <cache>/extracted is what .read_critical_n_file() then reads through, so it
# doubles as the cache-hit marker.
.critn_archive_root <- function() {
  "Global_critical_N_surpluses_and_N_inputs_and_their_exceedances"
}

.critn_root_path <- function(dir) {
  file.path(dir, "extracted", .critn_archive_root())
}

.critn_manifest <- function() {
  path <- system.file(
    "extdata",
    "critical_n_source_manifest.csv",
    package = "whep"
  )
  if (!nzchar(path)) {
    path <- file.path("inst", "extdata", "critical_n_source_manifest.csv")
  }
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE) |>
    tibble::as_tibble()
}

.critn_selected_paths <- function(var, threshold, land_use) {
  spec <- .critical_n_var_spec(var, threshold, land_use)
  paths <- c(
    file.path("Output_files", spec$subdir, spec$file),
    "Input_files/a_crop.asc",
    "Input_files/a_gr_int.asc",
    "Input_files/image_region28.asc"
  )
  chartr("\\", "/", paths)
}

.critn_verify_selected <- function(dir, var, threshold, land_use) {
  .critn_verify_paths(
    .critn_root_path(dir),
    .critn_selected_paths(var, threshold, land_use)
  )
}

# Verify archive files, given relative to the archive root, against the
# versioned content manifest.
.critn_verify_paths <- function(root, wanted) {
  manifest <- .critn_manifest()
  expected <- dplyr::filter(manifest, .data$relative_path %in% .env$wanted)
  if (!setequal(expected$relative_path, wanted)) {
    cli::cli_abort("The critical-N source manifest is incomplete.")
  }
  purrr::pwalk(
    list(expected$relative_path, expected$bytes, expected$md5, expected$sha256),
    \(relative_path, bytes, md5, sha256) {
      .critn_verify_one(
        file.path(root, relative_path),
        relative_path,
        bytes,
        md5,
        sha256
      )
    }
  )
  invisible(TRUE)
}

.critn_verify_one <- function(path, relative_path, bytes, md5, sha256) {
  if (!file.exists(path)) {
    cli::cli_abort("Manifest-pinned source file is missing: {.file {path}}.")
  }
  matches <- identical(
    as.numeric(unname(file.info(path)$size)),
    as.numeric(bytes)
  ) &&
    identical(unname(tools::md5sum(path)), md5) &&
    identical(unname(tools::sha256sum(path)), sha256)
  if (!matches) {
    cli::cli_abort(c(
      "A Schulte-Uebbing source raster failed content verification.",
      x = "File: {.file {relative_path}}.",
      i = "Use the unmodified Zenodo record 6395016 archive."
    ))
  }
  invisible(TRUE)
}

.critn_has_source_geometry <- function(dir, var, threshold, land_use) {
  spec <- .critical_n_var_spec(var, threshold, land_use)
  path <- file.path(
    .critn_root_path(dir),
    "Output_files",
    spec$subdir,
    spec$file
  )
  if (!file.exists(path)) {
    return(FALSE)
  }
  tryCatch(
    .critn_is_canonical_header(.read_asc_header(path)),
    error = \(e) FALSE
  )
}

# Return the cache directory holding the extracted archive, downloading and
# unpacking it on first use. `download`/`extract` are injected so the cache-hit
# and failure paths are testable without touching the network.
.critn_cached_dir <- function(
  dir = .critn_cache_dir(),
  download = .critn_download,
  extract = .critn_extract
) {
  if (dir.exists(file.path(dir, "extracted", .critn_archive_root()))) {
    return(dir)
  }
  archive <- download(dir)
  extract(archive, file.path(dir, "extracted"))
  if (!dir.exists(file.path(dir, "extracted", .critn_archive_root()))) {
    cli::cli_abort(c(
      "The critical-nitrogen archive did not unpack as expected.",
      i = "Expected {.path {file.path('extracted', .critn_archive_root())}}
           under {.path {dir}}."
    ))
  }
  dir
}

# Fetch the .7z into the cache and verify it against the published MD5. An
# already-downloaded file that still matches is reused, so a failed extraction
# does not re-download 18.4 MB.
.critn_download <- function(dir) {
  path <- file.path(dir, "critical_n_archive.7z")
  if (.critn_md5_ok(path)) {
    return(path)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  cli::cli_alert_info(
    "Downloading the critical-nitrogen archive (18.4 MB) from Zenodo..."
  )
  # Held in a local: cli reads `{.critn_archive_url()}` as a style, not a
  # substitution, and aborts inside its own error message.
  url <- .critn_archive_url()
  ok <- tryCatch(
    utils::download.file(
      url,
      path,
      mode = "wb",
      quiet = TRUE
    ),
    error = function(e) e
  )
  if (inherits(ok, "error") || !.critn_md5_ok(path)) {
    cli::cli_abort(c(
      "Could not download the critical-nitrogen archive.",
      x = if (inherits(ok, "error")) {
        conditionMessage(ok)
      } else {
        "The downloaded file does not match the published MD5."
      },
      i = "Download {.url {url}} by hand, extract it, and
           point {.envvar WHEP_CRITICAL_N_DIR} at the result."
    ))
  }
  path
}

.critn_md5_ok <- function(path) {
  file.exists(path) &&
    identical(unname(tools::md5sum(path)), .critn_archive_md5())
}

# Unpack the .7z with whatever extractor the machine has: the archive package
# (libarchive) first, then a 7-Zip binary on PATH. Neither is a hard dependency
# of the package, so when both are missing this aborts -- but only after the
# archive is already downloaded and checksum-verified, so the message can name
# the one command left to run.
.critn_extract <- function(archive, exdir) {
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)
  if (rlang::is_installed("archive")) {
    return(.critn_extract_archive(archive, exdir))
  }
  bin <- .critn_7z_binary()
  if (!is.null(bin) && .critn_extract_7z(archive, exdir, bin)) {
    return(invisible(exdir))
  }
  cli::cli_abort(c(
    "No 7-Zip extractor available for the critical-nitrogen archive.",
    i = "It is already downloaded and MD5-verified at {.path {archive}}.",
    i = "Run {.code 7z x {basename(archive)} -o{basename(exdir)}} there, or
         install the {.pkg archive} R package (needs system libarchive), or
         set {.envvar WHEP_CRITICAL_N_DIR} to an archive extracted elsewhere."
  ))
}

# The libarchive back-end. Split out so a test can drive it directly instead
# of having to arrange for `archive` to be the extractor .critn_extract()
# happens to pick.
.critn_extract_archive <- function(archive, exdir) {
  rlang::check_installed(
    "archive",
    "to extract the critical-nitrogen .7z archive."
  )
  archive::archive_extract(archive, dir = exdir)
  invisible(exdir)
}

# The 7-Zip binary back-end; TRUE when the binary reported success. Both paths
# are quoted: an unquoted `-o` output path splits at the first space, and 7-Zip
# then reads the tail as a member filter, extracts nothing and still exits 0.
.critn_extract_7z <- function(archive, exdir, bin = .critn_7z_binary()) {
  if (
    is.null(bin) ||
      !is.character(bin) ||
      length(bin) != 1L ||
      !nzchar(bin)
  ) {
    return(FALSE)
  }
  status <- system2(
    bin,
    c("x", "-y", shQuote(archive), paste0("-o", shQuote(exdir))),
    stdout = FALSE,
    stderr = FALSE
  )
  identical(as.integer(status), 0L)
}

.critn_7z_binary <- function() {
  found <- Sys.which(c("7z", "7za", "7zr", "7zz"))
  found <- found[nzchar(found)]
  if (length(found) == 0L) NULL else unname(found[[1L]])
}

# Read one critical-nitrogen layer from the extracted archive.
.read_critical_n_file <- function(dir, var, threshold, land_use) {
  spec <- .critical_n_var_spec(var, threshold, land_use)
  path <- file.path(
    dir,
    "extracted",
    .critn_archive_root(),
    "Output_files",
    spec$subdir,
    spec$file
  )
  .read_esri_asc(path)
}

.critical_n_attach_support <- function(grid, dir, land_use) {
  root <- .critn_root_path(dir)
  area <- .critical_n_source_area(root, land_use)
  image <- .critn_image_region(root)
  keyed <- .nbx_add_cell_key(grid, "deposited critical-N raster")
  keyed |>
    dplyr::left_join(
      area,
      by = "cell_id",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::left_join(
      image,
      by = "cell_id",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::mutate(image_region = as.integer(.data$image_region)) |>
    whep_carry_access(grid)
}

# The IMAGE region of each archive cell (`Input_files/image_region28.asc`),
# keyed on the canonical cell id: `cell_id`, `image_region` (double, as read).
.critn_image_region <- function(root) {
  .read_esri_asc(file.path(
    root,
    "Input_files",
    "image_region28.asc"
  )) |>
    dplyr::rename(image_region = "value") |>
    .nbx_add_cell_key("deposited IMAGE-region raster") |>
    dplyr::select("cell_id", "image_region")
}

.critn_read_source_area <- function(root, file) {
  .read_esri_asc(file.path(root, "Input_files", file)) |>
    .nbx_add_cell_key("deposited source-area raster") |>
    dplyr::transmute(cell_id = .data$cell_id, source_area_ha = .data$value)
}

.critical_n_source_area <- function(root, land_use) {
  crop <- .critn_read_source_area(root, "a_crop.asc")
  if (land_use == "ara") {
    return(crop)
  }
  grass <- .critn_read_source_area(root, "a_gr_int.asc")
  if (land_use == "igl") {
    return(grass)
  }
  dplyr::full_join(
    dplyr::transmute(
      crop,
      cell_id = .data$cell_id,
      crop_ha = .data$source_area_ha
    ),
    dplyr::transmute(
      grass,
      cell_id = .data$cell_id,
      grass_ha = .data$source_area_ha
    ),
    by = "cell_id",
    relationship = "one-to-one",
    na_matches = "never"
  ) |>
    dplyr::transmute(
      cell_id = .data$cell_id,
      source_area_ha = dplyr::coalesce(.data$crop_ha, 0) +
        dplyr::coalesce(.data$grass_ha, 0)
    )
}

# Map a layer + selectors to its archive subdirectory and .asc filename.
.critical_n_var_spec <- function(var, threshold, land_use) {
  suffix <- paste0(threshold, "_", land_use, "_ph.asc")
  switch(
    var,
    critical_n_surplus = list(
      subdir = "Critical N surpluses",
      file = paste0("nsur_crit_", suffix)
    ),
    critical_n_input = list(
      subdir = "Critical N inputs",
      file = paste0("nin_crit_", suffix)
    ),
    exceedance = list(
      subdir = "Exeedance of critical N surpluses",
      file = paste0("exc_nsur_crit_", suffix)
    ),
    crit_nh3_emission = list(
      subdir = "Critical losses",
      file = "nem_crit_ph.asc"
    ),
    crit_leaching_gw = list(
      subdir = "Critical losses",
      file = "nle_crit_ph.asc"
    ),
    crit_load_sw = list(
      subdir = "Critical losses",
      file = "nload_crit_ph.asc"
    ),
    threshold_exceedance = list(
      subdir = "Threshold exceedance by impact",
      file = paste0("threshold_exc_", land_use, ".asc")
    )
  )
}

# Parse an ESRI ASCII grid to a lon/lat/value tibble at cell centres,
# dropping NODATA cells.
.read_esri_asc <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort("Critical-nitrogen grid file not found: {.file {path}}.")
  }
  header <- .read_asc_header(path)
  n_cells <- .critn_asc_n_cells(header)
  values <- scan(
    path,
    what = double(),
    skip = 6L,
    nmax = n_cells,
    quiet = TRUE
  )
  if (length(values) != n_cells) {
    cli::cli_abort(
      "Truncated ESRI ASCII grid {.file {path}}: expected {n_cells} cell{?s},
       found {length(values)}."
    )
  }
  .asc_to_grid(values, header)
}

# Read the 6-line ESRI header into a named numeric vector.
.read_asc_header <- function(path) {
  lines <- readLines(path, n = 6L, warn = FALSE)
  if (length(lines) < 6L) {
    cli::cli_abort(
      "Malformed ESRI ASCII header in {.file {path}}: expected 6 lines,
       found {length(lines)}."
    )
  }
  parts <- stringr::str_split(
    stringr::str_trim(lines),
    "\\s+",
    simplify = TRUE
  )
  if (ncol(parts) < 2L) {
    cli::cli_abort(
      "Malformed ESRI ASCII header in {.file {path}}: expected key-value
       pairs."
    )
  }
  vals <- suppressWarnings(as.numeric(parts[, 2L]))
  names(vals) <- stringr::str_to_lower(parts[, 1L])
  req <- c(
    "ncols",
    "nrows",
    "xllcorner",
    "yllcorner",
    "cellsize",
    "nodata_value"
  )
  missing <- setdiff(req, names(vals))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "Malformed ESRI ASCII header in {.file {path}}: missing
       {.field {missing}}."
    )
  }
  if (
    any(!is.finite(vals[req])) ||
      vals[["ncols"]] <= 0 ||
      vals[["nrows"]] <= 0 ||
      vals[["ncols"]] != floor(vals[["ncols"]]) ||
      vals[["nrows"]] != floor(vals[["nrows"]]) ||
      vals[["cellsize"]] <= 0
  ) {
    cli::cli_abort(
      "Malformed ESRI ASCII header in {.file {path}}: invalid numeric
       dimensions or metadata."
    )
  }
  vals
}

.critn_asc_n_cells <- function(header) {
  req <- c(
    "ncols",
    "nrows",
    "xllcorner",
    "yllcorner",
    "cellsize",
    "nodata_value"
  )
  if (!all(req %in% names(header)) || any(!is.finite(header[req]))) {
    cli::cli_abort("Malformed ESRI ASCII header: missing or non-finite fields.")
  }
  ncols <- header[["ncols"]]
  nrows <- header[["nrows"]]
  n_dbl <- ncols * nrows
  if (
    !is.finite(n_dbl) ||
      ncols <= 0 ||
      nrows <= 0 ||
      ncols != floor(ncols) ||
      nrows != floor(nrows) ||
      header[["cellsize"]] <= 0 ||
      n_dbl > .Machine$integer.max
  ) {
    cli::cli_abort(
      "Invalid ESRI ASCII grid dimensions ({ncols} x {nrows})."
    )
  }
  as.integer(n_dbl)
}

# Expand a row-major (north-first) value vector to cell-centre coordinates.
.asc_to_grid <- function(values, header) {
  n_cells <- .critn_asc_n_cells(header)
  if (length(values) != n_cells) {
    cli::cli_abort(
      "Truncated ESRI ASCII grid: expected {n_cells} cell{?s},
       found {length(values)}."
    )
  }
  ncols <- as.integer(header[["ncols"]])
  nrows <- as.integer(header[["nrows"]])
  cell <- header[["cellsize"]]
  keep <- which(values != header[["nodata_value"]])
  col <- ((keep - 1L) %% ncols) + 1L
  row <- ((keep - 1L) %/% ncols) + 1L
  tibble::new_tibble(
    list(
      lon = header[["xllcorner"]] + (col - 0.5) * cell,
      lat = header[["yllcorner"]] + (nrows - row + 0.5) * cell,
      value = values[keep]
    ),
    nrow = length(keep)
  )
}

# Coerce any critical-nitrogen grid to the output schema while retaining the
# selectors that identify the physical layer. Dropping these fields permits a
# critical-input/arable grid to be silently relabelled as surplus/all
# downstream.
.critical_n_finalize <- function(
  grid,
  var,
  threshold,
  land_use,
  method = "archive"
) {
  if (!is.data.frame(grid)) {
    cli::cli_abort(
      "Critical-nitrogen grid must be a data frame, not {.cls {class(grid)}}."
    )
  }
  if (!all(rlang::has_name(grid, c("lon", "lat", "value")))) {
    cli::cli_abort(
      "Critical-nitrogen grid needs columns {.field lon}, {.field lat} and
       {.field value}."
    )
  }
  clean <- .critn_as_clean_tibble(grid)
  val <- .critn_check_numeric_val(clean$value, "value")
  if (!all(rlang::has_name(clean, c("cell_id", "source_row", "source_col")))) {
    clean <- .nbx_add_cell_key(clean, "critical-N grid")
  }
  n <- nrow(clean)
  thr_val <- if (
    var %in% c("critical_n_surplus", "critical_n_input", "exceedance")
  ) {
    threshold
  } else {
    NA_character_
  }
  lu_val <- if (
    var %in%
      c(
        "critical_n_surplus",
        "critical_n_input",
        "exceedance",
        "threshold_exceedance"
      )
  ) {
    land_use
  } else {
    NA_character_
  }
  area <- if (rlang::has_name(clean, "source_area_ha")) {
    clean$source_area_ha
  } else {
    rep(NA_real_, n)
  }
  img <- if (rlang::has_name(clean, "image_region")) {
    as.integer(clean$image_region)
  } else {
    rep(NA_integer_, n)
  }
  tibble::new_tibble(
    list(
      lon = clean$lon,
      lat = clean$lat,
      value = val,
      critical_var = rep(var, n),
      critical_threshold = rep(thr_val, n),
      critical_land_use = rep(lu_val, n),
      critical_year = rep(2010L, n),
      critical_source = rep(.critn_source_label(method), n),
      cell_id = clean$cell_id,
      source_row = clean$source_row,
      source_col = clean$source_col,
      source_area_ha = area,
      image_region = img,
      critical_source_doi = rep(.critn_source_doi(), n),
      critical_source_version = rep(.critn_source_version(), n),
      archive_md5 = rep(.critn_archive_md5(), n),
      method_critical_n = rep(method, n)
    ),
    nrow = n
  ) |>
    whep_carry_access(grid)
}

.critn_source_label <- function(method) {
  if (method == "reproduced") {
    return("Schulte-Uebbing et al. (2022) method, recomputed by WHEP")
  }
  "Schulte-Uebbing et al. (2022)"
}

# ---- IMAGE 2010 extensive-grassland N budget ---------------------------

# Total agricultural NH3 emission per cell, Schulte-Uebbing, L. F., Beusen,
# A. H. W., Bouwman, A. F. & de Vries, W. (2022), Nature,
# doi:10.1038/s41586-022-05158-2, Supplementary Information, Supplementary
# Table 4 row 5:
#   NH3,tot = NH3,fer_ara + NH3,fer_igl + NH3,spr_ara + NH3,spr_igl +
#             NH3,spr_egl + NH3,graz_igl + NH3,graz_egl + NH3,stor
# The archive (Zenodo doi:10.5281/zenodo.6395016 v1.0, `Input_files/`) ships
# whole-cell NH3 layers and their per-land-use parts. Measured over all 66,222
# cells with data (2026-09-24), kg N per cell per year:
# - nh3_graz == nh3_graz_int + nh3_graz_ext: max cell difference 0 kg,
#   6.8801 Tg both ways;
# - nh3_spread_fe == _crops + _grass_int + _grass_ext: max cell difference
#   1.2e-10 kg, 13.6298 Tg both ways; nh3_spread_fe_grass_ext is zero in
#   every cell, consistent with row 5 having no NH3,fer_egl term;
# - nh3_spread_man == _crops + _grass_int + _grass_ext: max cell difference
#   2.9e-11 kg, 6.7914 Tg both ways.
# The whole-cell sum below therefore equals the row-5 sum of parts to within
# 3.7e-9 kg per cell (37.7443 Tg globally, of which nh3_stor 10.4430 Tg), and
# the whole-cell layers are used. A missing layer value stays NA.
.critical_n_nh3_tot <- function(graz, spread_fe, spread_man, stor) {
  as.numeric(graz) +
    as.numeric(spread_fe) +
    as.numeric(spread_man) +
    as.numeric(stor)
}

# Read one grassland-intensity archive raster and key it to the canonical
# WHEP grid, keeping only cell_id and the renamed value column.
.critn_grassland_layer <- function(root, file, value_col) {
  keyed <- .read_esri_asc(file.path(
    root,
    "Input_files",
    paste0(file, ".asc")
  )) |>
    .nbx_add_cell_key(paste0("deposited ", file, " raster"))
  tibble::new_tibble(
    rlang::set_names(
      list(keyed$cell_id, keyed$value),
      c("cell_id", value_col)
    ),
    nrow = nrow(keyed)
  )
}

# The grassland-layers base: total cell area, keyed, with lon/lat retained
# for the final output.
.critn_grassland_base <- function(root) {
  .read_esri_asc(file.path(root, "Input_files", "a_tot.asc")) |>
    .nbx_add_cell_key("deposited a_tot raster") |>
    dplyr::transmute(
      cell_id = .data$cell_id,
      lon = .data$lon,
      lat = .data$lat,
      a_tot_ha = .data$value
    )
}

# The 12 non-base archive rasters this reader joins onto the base layer,
# and the output column each maps to.
.critn_grassland_specs <- function() {
  list(
    list(file = "a_crop", col = "a_crop_ha"),
    list(file = "a_gr_int", col = "a_gr_int_ha"),
    list(file = "a_gr_ext", col = "a_gr_ext_ha"),
    list(file = "n_man_eff_grass_int", col = "manure_int_n_kg"),
    list(file = "n_man_eff_grass_ext", col = "manure_ext_n_kg"),
    list(file = "nfix_grass_ext", col = "fix_ext_n_kg"),
    list(file = "n_up_grass_ext", col = "uptake_ext_n_kg"),
    list(file = "ndep", col = "ndep_n_kg"),
    list(file = "nh3_graz", col = "nh3_graz_n_kg"),
    list(file = "nh3_spread_fe", col = "nh3_spread_fe_n_kg"),
    list(file = "nh3_spread_man", col = "nh3_spread_man_n_kg"),
    list(file = "nh3_stor", col = "nh3_stor_n_kg")
  )
}

# Abort if any cell carries both intensive and extensive IMAGE 2010
# grassland: the two are mutually exclusive land-use classes.
.critn_grassland_check_mixed <- function(layers) {
  mixed <- layers$a_gr_int_ha > 0 & layers$a_gr_ext_ha > 0
  n_mixed <- sum(mixed, na.rm = TRUE)
  if (n_mixed > 0L) {
    cli::cli_abort(
      "{n_mixed} cell{?s} ha{?s/ve} both intensive and extensive
       IMAGE 2010 grassland.",
      class = "whep_critn_mixed_grassland"
    )
  }
  invisible(layers)
}

.critn_is_canonical_header <- function(header) {
  req <- c("ncols", "nrows", "xllcorner", "yllcorner", "cellsize")
  if (!all(req %in% names(header))) {
    return(FALSE)
  }
  isTRUE(all.equal(unname(header[["ncols"]]), 720)) &&
    isTRUE(all.equal(unname(header[["nrows"]]), 360)) &&
    isTRUE(all.equal(unname(header[["xllcorner"]]), -180)) &&
    isTRUE(all.equal(unname(header[["yllcorner"]]), -90)) &&
    isTRUE(all.equal(unname(header[["cellsize"]]), 0.5))
}

.critn_read_grassland_col <- function(root, file, base_ids, canonical_base) {
  path <- file.path(root, "Input_files", paste0(file, ".asc"))
  if (!file.exists(path)) {
    cli::cli_abort("Critical-nitrogen grid file not found: {.file {path}}.")
  }
  header <- .read_asc_header(path)
  if (canonical_base && .critn_is_canonical_header(header)) {
    n_cells <- 720L * 360L
    vals <- scan(
      path,
      what = double(),
      skip = 6L,
      nmax = n_cells,
      quiet = TRUE
    )
    if (length(vals) != n_cells) {
      cli::cli_abort(
        "Truncated ESRI ASCII grid {.file {path}}: expected {n_cells} cell{?s},
         found {length(vals)}."
      )
    }
    out <- vals[base_ids]
    out[out == header[["nodata_value"]]] <- NA_real_
    return(out)
  }
  layer <- .critn_grassland_layer(root, file, "val")
  layer$val[match(base_ids, layer$cell_id)]
}

# Assemble the 13 archive input layers needed to classify and budget
# grassland by intensity: cell areas, manure/fixation/uptake/deposition/NH3
# flows, and the derived IMAGE 2010 intensive/extensive class. One row per
# cell present in the a_tot layer (.read_esri_asc() already drops NODATA
# cells, so no extra filtering is needed for "a_tot non-missing").
.critical_n_grassland_layers <- function(root) {
  base_path <- file.path(root, "Input_files", "a_tot.asc")
  if (!file.exists(base_path)) {
    cli::cli_abort(
      "Critical-nitrogen grid file not found: {.file {base_path}}."
    )
  }
  base_header <- .read_asc_header(base_path)
  canonical_base <- .critn_is_canonical_header(base_header)
  if (canonical_base) {
    n_cells <- 720L * 360L
    raw_tot <- scan(
      base_path,
      what = double(),
      skip = 6L,
      nmax = n_cells,
      quiet = TRUE
    )
    if (length(raw_tot) != n_cells) {
      cli::cli_abort(
        "Truncated ESRI ASCII grid {.file {base_path}}: expected {n_cells}
         cell{?s}, found {length(raw_tot)}."
      )
    }
    base_ids <- which(raw_tot != base_header[["nodata_value"]])
    col_i <- ((base_ids - 1L) %% 720L) + 1L
    row_i <- ((base_ids - 1L) %/% 720L) + 1L
    cols <- list(
      cell_id = as.integer(base_ids),
      lon = -180 + (col_i - 0.5) * 0.5,
      lat = -90 + (360L - row_i + 0.5) * 0.5,
      a_tot_ha = raw_tot[base_ids]
    )
  } else {
    base <- .critn_grassland_base(root)
    base_ids <- base$cell_id
    cols <- list(
      cell_id = base$cell_id,
      lon = base$lon,
      lat = base$lat,
      a_tot_ha = base$a_tot_ha
    )
  }
  specs <- .critn_grassland_specs()
  extra <- rlang::set_names(
    lapply(specs, \(spec) {
      .critn_read_grassland_col(root, spec$file, base_ids, canonical_base)
    }),
    vapply(specs, `[[`, character(1L), "col")
  )
  # Areas: an unreached class in a cell means none of that class is present --
  # a structural zero, not an absent measurement. Flow columns are left
  # untouched and stay NA when the source had none.
  a_crop_ha <- data.table::fcoalesce(extra$a_crop_ha, 0)
  a_gr_int_ha <- data.table::fcoalesce(extra$a_gr_int_ha, 0)
  a_gr_ext_ha <- data.table::fcoalesce(extra$a_gr_ext_ha, 0)
  nh3_tot_n_kg <- .critical_n_nh3_tot(
    extra$nh3_graz_n_kg,
    extra$nh3_spread_fe_n_kg,
    extra$nh3_spread_man_n_kg,
    extra$nh3_stor_n_kg
  )
  layers <- tibble::new_tibble(
    list(
      cell_id = cols$cell_id,
      lon = cols$lon,
      lat = cols$lat,
      a_tot_ha = cols$a_tot_ha,
      a_crop_ha = a_crop_ha,
      a_gr_int_ha = a_gr_int_ha,
      a_gr_ext_ha = a_gr_ext_ha,
      manure_int_n_kg = extra$manure_int_n_kg,
      manure_ext_n_kg = extra$manure_ext_n_kg,
      fix_ext_n_kg = extra$fix_ext_n_kg,
      uptake_ext_n_kg = extra$uptake_ext_n_kg,
      ndep_n_kg = extra$ndep_n_kg,
      nh3_tot_n_kg = nh3_tot_n_kg,
      image_class_2010 = data.table::fifelse(
        a_gr_int_ha > 0,
        "intensive",
        data.table::fifelse(a_gr_ext_ha > 0, "extensive", NA_character_)
      )
    ),
    nrow = length(cols$cell_id)
  )
  .critn_grassland_check_mixed(layers)
  layers
}

# IMAGE 2010 N input and surplus on extensively managed grassland per cell:
# the budget Schulte-Uebbing et al. (2022) hold constant inside each cell's
# critical load. Nature, Supplementary Information, Supplementary Table 4:
#   row 6   Ndep,corr = MAX(Ndep, NH3,tot)            (NH3,tot: row 5 above)
#   row 3   f_egl     = a_egl / a_tot
#   row 17  Ndep_egl  = Ndep,corr * f_egl
#   row 21  Nin_egl   = Nman_egl + Nfix_egl + Ndep_egl
# (no synthetic fertiliser on extensive grassland: Supplementary Table 3 lists
# Nfer for ara and igl only), and SI Eq. 6, surplus = input - uptake. Archive:
# Zenodo doi:10.5281/zenodo.6395016 v1.0 (`.critn_source_doi()`).
#
# `layers` holds one row per cell: `cell_id`, areas `a_tot_ha`, `a_gr_ext_ha`
# (ha per cell) and flows `manure_ext_n_kg`, `fix_ext_n_kg`,
# `uptake_ext_n_kg`, `ndep_n_kg`, `nh3_tot_n_kg` (kg N per cell per year).
# Rates are per ha of extensive grassland and NA where there is none. A
# missing flow on a cell with extensive grassland aborts: it is a reader
# defect, never a zero.
#
# Measured on the archive (whole-cell NH3,tot): the max() takes the NH3,tot
# branch in 1,431 of the 27,360 cells with extensive grassland (Ndep 1.0011 Tg
# -> 1.7552 Tg there; whole-cell deposition on those 27,360 cells 38.8827 Tg
# -> 39.6367 Tg) and in 5,513 of all 66,222 cells (81.8754 Tg -> 89.7992 Tg).
# Resulting global extensive budget: input 47.28 Tg (manure 24.39, fixation
# 11.71, deposition 11.19), uptake 32.95 Tg, surplus 14.33 Tg on 2,342 Mha.
.critical_n_extensive_budget <- function(layers) {
  if (!is.data.frame(layers)) {
    cli::cli_abort(
      "{.arg layers} must be a data frame, not {.cls {class(layers)}}."
    )
  }
  .check_columns(layers, .critn_budget_columns(), "layers")
  clean <- .critn_as_clean_tibble(layers)
  .critn_budget_validate(clean)
  clean |>
    dplyr::mutate(
      a_tot = as.numeric(.data$a_tot_ha),
      a_ext = as.numeric(.data$a_gr_ext_ha),
      has_ext = !is.na(.data$a_ext) & .data$a_ext > 0,
      dep_corr = pmax(
        as.numeric(.data$ndep_n_kg),
        as.numeric(.data$nh3_tot_n_kg)
      ),
      dep_ext = dplyr::if_else(
        .data$a_ext == 0,
        0,
        .data$dep_corr * .data$a_ext / .data$a_tot
      ),
      ext_input_n_kg = as.numeric(.data$manure_ext_n_kg) +
        as.numeric(.data$fix_ext_n_kg) +
        .data$dep_ext,
      ext_surplus_n_kg = .data$ext_input_n_kg -
        as.numeric(.data$uptake_ext_n_kg),
      ext_input_kgn_ha = dplyr::if_else(
        .data$has_ext,
        .data$ext_input_n_kg / .data$a_ext,
        NA_real_
      ),
      ext_surplus_kgn_ha = dplyr::if_else(
        .data$has_ext,
        .data$ext_surplus_n_kg / .data$a_ext,
        NA_real_
      )
    ) |>
    dplyr::select(
      "cell_id",
      "ext_input_n_kg",
      "ext_surplus_n_kg",
      "ext_input_kgn_ha",
      "ext_surplus_kgn_ha"
    ) |>
    tibble::as_tibble() |>
    whep_carry_access(layers)
}

.critn_budget_columns <- function() {
  c(
    "cell_id",
    "a_tot_ha",
    "a_gr_ext_ha",
    .critn_budget_flows()
  )
}

.critn_budget_flows <- function() {
  c(
    "manure_ext_n_kg",
    "fix_ext_n_kg",
    "uptake_ext_n_kg",
    "ndep_n_kg",
    "nh3_tot_n_kg"
  )
}

.critn_budget_validate <- function(layers) {
  has_ext <- !is.na(layers$a_gr_ext_ha) & layers$a_gr_ext_ha > 0
  .critn_budget_check_area(layers, has_ext)
  .critn_budget_check_flows(layers, has_ext)
  .critn_budget_check_orphans(layers)
  # An all-zero uptake layer passes the NA checks above yet makes every
  # extensive surplus equal its input: guard that the layer was supplied.
  check_inputs_supplied(
    layers[has_ext, , drop = FALSE],
    c(uptake = "uptake_ext_n_kg", manure = "manure_ext_n_kg")
  )
  invisible(layers)
}

# f_egl must be a share of the cell: a missing, negative, non-finite or smaller
# total area would turn the deposition share into NA, NaN, Inf, negative or
# more than the cell receives.
.critn_budget_check_area <- function(layers, has_ext) {
  bad_ext <- !is.na(layers$a_gr_ext_ha) &
    (!is.finite(layers$a_gr_ext_ha) | layers$a_gr_ext_ha < 0)
  bad_tot <- !is.na(layers$a_tot_ha) &
    (!is.finite(layers$a_tot_ha) | layers$a_tot_ha < 0)
  bad_exceed <- has_ext &
    (!is.finite(layers$a_tot_ha) | layers$a_tot_ha < layers$a_gr_ext_ha)
  bad <- bad_ext | bad_tot | bad_exceed
  n_bad <- sum(bad)
  if (n_bad > 0L) {
    ids <- utils::head(layers$cell_id[bad], 5)
    cli::cli_abort(
      c(
        "Extensive grassland exceeds the cell area in {n_bad} cell{?s}.",
        x = "{.field a_tot_ha} or {.field a_gr_ext_ha} is missing, negative,
             non-finite, or below {.field a_gr_ext_ha}.",
        i = "{cli::qty(length(ids))}Cell{?s}: {.val {ids}}."
      ),
      class = "whep_critn_budget_bad_area"
    )
  }
  invisible(TRUE)
}

.critn_budget_check_flows <- function(layers, has_ext) {
  core <- c("manure_ext_n_kg", "fix_ext_n_kg", "uptake_ext_n_kg")
  empty <- has_ext &
    rowSums(!is.na(as.matrix(layers[, core, drop = FALSE]))) == 0
  n_empty <- sum(empty)
  if (n_empty > 0L) {
    cli::cli_abort(
      c(
        "{n_empty} cell{?s} with extensive grassland ha{?s/ve} no manure,
         fixation or uptake value.",
        i = "An absent IMAGE layer is a reader defect, not a zero."
      ),
      class = "whep_critn_budget_missing_flow"
    )
  }
  flows <- .critn_budget_flows()
  n_na <- vapply(
    flows,
    \(col) sum(has_ext & is.na(layers[[col]])),
    integer(1L)
  )
  if (any(n_na > 0L)) {
    detail <- paste0(flows[n_na > 0L], ": ", n_na[n_na > 0L], " cell(s)")
    cli::cli_abort(
      c(
        "Missing N flow on cells with extensive grassland.",
        rlang::set_names(detail, rep("x", length(detail))),
        i = "An absent flow is a reader defect, not a zero."
      ),
      class = "whep_critn_budget_missing_flow"
    )
  }
  n_inf <- vapply(
    flows,
    \(col) sum(has_ext & is.infinite(layers[[col]])),
    integer(1L)
  )
  if (any(n_inf > 0L)) {
    detail <- paste0(flows[n_inf > 0L], ": ", n_inf[n_inf > 0L], " cell(s)")
    cli::cli_abort(
      c(
        "Non-finite N flow on cells with extensive grassland.",
        rlang::set_names(detail, rep("x", length(detail))),
        i = "Extensive grassland N flows must be finite."
      ),
      class = "whep_critn_budget_nonfinite_flow"
    )
  }
  invisible(TRUE)
}

# A flow booked on a cell with no extensive grassland has no area to carry
# its rate, so it would vanish from any rate-times-area product downstream.
# The archive has none (0 cells for manure, fixation and uptake).
.critn_budget_check_orphans <- function(layers) {
  no_ext <- !is.na(layers$a_gr_ext_ha) & layers$a_gr_ext_ha == 0
  core_cols <- c("manure_ext_n_kg", "fix_ext_n_kg", "uptake_ext_n_kg")
  core <- as.matrix(layers[, core_cols, drop = FALSE])
  orphan <- no_ext & rowSums(!is.na(core) & core != 0) > 0
  n_orphan <- sum(orphan)
  if (n_orphan > 0L) {
    ids <- utils::head(layers$cell_id[orphan], 5)
    cli::cli_abort(
      c(
        "{n_orphan} cell{?s} without extensive grassland carr{?ies/y}
         extensive manure, fixation or uptake N.",
        i = "{cli::qty(length(ids))}Cell{?s}: {.val {ids}}."
      ),
      class = "whep_critn_budget_flow_without_area"
    )
  }
  invisible(TRUE)
}
