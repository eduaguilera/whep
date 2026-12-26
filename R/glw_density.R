# NSE globals for glw_density.R (#1000): the two symbols this file adds
# are glw_species and glw_code.

# Gridded livestock head counts for build_gridded_livestock(proxy_method =
# "glw3"), read from the Gridded Livestock of the World version 3 rasters
# (GLW 3; Gilbert et al. 2018, Scientific Data 5:180227,
# doi:10.1038/sdata.2018.227).
#
# CONFIRMED GLW3 FACTS (Harvard Dataverse API, dataverse `glw_3`, read live
# on 2026-09-03; do not re-guess these):
# - Eight datasets, one per GLW species, each at version 3.0, published
#   2018-08-23, licence CC0 1.0 Universal
#   (http://creativecommons.org/publicdomain/zero/1.0). The whep#1000
#   scoping survey recorded CC BY 4.0; the records say CC0, so the rasters
#   carry no attribution condition (the paper is still cited, as science).
# - Each dataset ships eight files. The two this reader can use are
#   `5_<Sp>_2010_Da.tif` (dasymetric) and `6_<Sp>_2010_Aw.tif` (areal
#   weighted), where `<Sp>` is the two-letter species code of
#   `inst/extdata/glw3_species_group.csv`.
# - UNITS, the load-bearing fact. The Dataverse file description of both
#   rasters reads "absolute number of animals per pixel; 4320 by 2160
#   pixels of 0.083333 decimal degrees resolution", and the dataset
#   description "expressed in total number of cattle per pixel (5 min of
#   arc)". The pixel values are therefore HEAD COUNTS, not head per km2 or
#   per hectare, so no area conversion enters this reader: summing the 36
#   five-arcmin pixels that tile a 0.5-degree cell gives that cell's head
#   count directly, which is exactly what `build_gridded_livestock()` reads
#   as `glw_density`'s `density` ("heads per cell, reference year ~2010").
#   `8_Areakm.tif` would be needed only to build a per-km2 product, so
#   `download_glw3.R` does not fetch it.
# - The rasters are a 2010 snapshot. Nothing here is time-varying: the
#   engine masks the density by that year's LUH2 extent, and the resulting
#   weight is normalised within a country, so only the geography of the
#   layer is used, never its absolute level.
#
# The rasters are third-party, multi-GB-class archives, so they follow the
# env-var-gated local-raster mechanism of CLAUDE.md's "Where input data
# comes from": `WHEP_GLW3_DIR` points at a directory that
# `inst/scripts/download/download_glw3.R` fills from the published DOIs,
# and this reader aborts with that instruction when the variable is unset.
# They are not pinned: they are obtainable by anyone, with a published
# per-file MD5, so a pin would add a second uncheckable copy (whep#457).

#' Read GLW3 gridded livestock counts on WHEP's 0.5-degree grid
#'
#' @description
#' Read the Gridded Livestock of the World version 3 rasters (GLW 3,
#' Gilbert et al. 2018) and return them as the `glw_density` table
#' [build_gridded_livestock()] allocates on under
#' `proxy_method = "glw3"`: one row per 0.5-degree cell and WHEP
#' `species_group`, carrying that cell's GLW3 head count.
#'
#' GLW3 is published at 5 arc-minutes (1/12 degree) in absolute animals per
#' pixel, so the 36 pixels tiling a 0.5-degree cell are summed and nothing
#' is rescaled; see *How five-arcmin pixels become 0.5-degree cells*. The
#' eight GLW species are then mapped onto WHEP's eleven species groups by
#' `crosswalk`; see *The GLW3 crosswalk and what it cannot split*.
#'
#' The rasters come from `glw_dir`, else the `WHEP_GLW3_DIR` environment
#' variable, which points at the directory
#' `inst/scripts/download/download_glw3.R` fills from the published Harvard
#' Dataverse DOIs. An unset variable aborts naming that script; there is no
#' fallback to another layer.
#'
#' @param species Which GLW species to read, as named in `crosswalk`'s
#'   `glw_species` column (`"cattle"`, `"buffaloes"`, `"sheep"`,
#'   `"goats"`, `"pigs"`, `"chickens"`, `"ducks"`, `"horses"`). `NULL`
#'   (default) reads all of them. An unknown name aborts listing the known
#'   ones rather than returning a table missing a group.
#' @param variant Which GLW3 product to read: `"DA"` (default, the
#'   dasymetric product, `5_<Sp>_2010_Da.tif`) or `"AW"` (the
#'   areal-weighted product, `6_<Sp>_2010_Aw.tif`), validated with
#'   [rlang::arg_match()]. The two are alternatives, never fallbacks: the
#'   dasymetric product redistributes census counts with high-resolution
#'   covariates, the areal-weighted one spreads them evenly over the
#'   reporting unit's suitable land.
#' @param glw_dir Directory holding the GLW3 GeoTIFFs, overriding
#'   `WHEP_GLW3_DIR`. A `GLW3` subdirectory of it is also searched, since
#'   that is where `download_glw3(dest_dir)` puts them. Defaults to `NULL`.
#' @param crosswalk Optional tibble mapping GLW species onto WHEP species
#'   groups, replacing the packaged default. Required columns
#'   `glw_species`, `glw_code`, `species_group`; see *The GLW3 crosswalk
#'   and what it cannot split*. Defaults to `NULL`.
#' @param example If `TRUE`, return a small fixture instead of reading any
#'   raster. Defaults to `FALSE`.
#'
#' @return A tibble with one row per cell and species group:
#'   - `lon`, `lat`: 0.5-degree cell centre coordinates.
#'   - `species_group`: WHEP livestock functional type.
#'   - `density`: GLW3 head count in that cell, the quantity
#'     [build_gridded_livestock()] documents as "heads per cell".
#'   - `glw_variant`: the `variant` these rows were read from, `"DA"` or
#'     `"AW"`. It travels with the values so that
#'     [build_gridded_livestock()] can record the product a run allocated
#'     on in `method_livestock_proxy` without being told separately, which
#'     is the only way the label cannot drift from the geography.
#'   Cells with no positive count are dropped, so the table is sparse.
#'
#' @section How five-arcmin pixels become 0.5-degree cells:
#' GLW3 pixel values are absolute animal counts per pixel, not densities
#' (Dataverse file description: "absolute number of animals per pixel;
#' 4320 by 2160 pixels of 0.083333 decimal degrees resolution"). The
#' aggregation is therefore a plain block sum: each 0.5-degree cell takes
#' the sum of the 6 x 6 = 36 five-arcmin pixels it contains, missing pixels
#' skipped, and a cell whose pixels are all missing is dropped. No division
#' by area happens anywhere, because none is needed to reach the engine's
#' per-cell head count.
#'
#' The block factor is derived from the raster's own resolution rather than
#' hardcoded, and a resolution that does not divide 0.5 degrees a whole
#' number of times aborts: a raster on another grid would otherwise be
#' silently resampled onto shifted cells.
#'
#' Resolution alone does not place a raster, so the extent is checked too.
#' Every edge must fall on a WHEP cell boundary: a raster of the right
#' resolution offset by, say, 0.1 degrees aggregates onto centres that are
#' not WHEP's, and an extent that is not a whole number of cells leaves a
#' partial edge block whose truncated sum would travel as a full cell's
#' head count. Neither is visible downstream --
#' `build_gridded_livestock()`'s join on `lon`/`lat` would simply drop the
#' species -- so both abort here, naming the offending edge and its offset.
#'
#' @section The GLW3 crosswalk and what it cannot split:
#' `inst/extdata/glw3_species_group.csv` maps the eight GLW species onto
#' WHEP's `species_group` vocabulary
#' (`inst/extdata/livestock_mapping.csv`). Columns:
#'   - `glw_species`: GLW species name, and the value `species` selects on.
#'   - `glw_code`: the two-letter code in the published file names (`Ct`,
#'     `Bf`, `Sh`, `Gt`, `Pg`, `Ch`, `Ho`, `Dk`).
#'   - `species_group`: the WHEP group the layer feeds.
#'   - `note`: why that row exists, for the reader of the file.
#'
#' Two rules govern a many-to-one or one-to-many row set, and both are
#' applied by this reader:
#'   - **Several GLW species to one group are summed**: `sheep` + `goats`
#'     into `sheep_goats`.
#'   - **One GLW species to several groups gives each group the same
#'     value**: `cattle` feeds both `cattle_dairy` and `cattle_non_dairy`,
#'     `chickens` feeds `chickens_layers` and `chickens_broilers`. GLW3
#'     carries no dairy and no layer/broiler split, so the finer groups
#'     inherit one geography and their national totals still differ. This
#'     is the interim "coarse layer constrains the sum of the finer groups"
#'     rule of whep#1000; task T10 may replace it with a split, and the
#'     replacement is a new crosswalk plus a rule here, not a change of
#'     contract.
#'
#' `poultry` takes the `ducks` layer alone. WHEP's `poultry` group is
#' ducks + geese/guinea fowls + turkeys (`inst/extdata/livestock_mapping.csv`,
#' FAOSTAT items 1068, 1072 and 1079); chickens are not in it, they have
#' their own two groups. The crosswalk used to feed `chickens` into
#' `poultry` as well, and since chickens outnumber ducks by an order of
#' magnitude almost everywhere, the summation replaced the duck geography
#' with a chicken-dominated one (whep#1000, task T15a-iii).
#'
#' This is the duck-only half of the decided rule, and it is interim. The
#' decided rule is a within-group split by national head shares,
#' `density(poultry) = duck * w_duck + chicken * (1 - w_duck)` with
#' `w_duck` the national ducks share of ducks + geese/guinea fowls +
#' turkeys per area and year, falling back to the duck layer alone where a
#' country reports no poultry heads. That split cannot be applied here: it
#' is per country and per year, while this table is neither, and the
#' item-grain national head counts it needs are not among the inputs
#' `run_spatialize()` loads (`livestock_country_data.parquet` is already
#' summed to `species_group`, so ducks, geese and turkeys arrive as one
#' number). Until that input exists, `poultry` carries the geography of
#' the one group member GLW3 publishes, which is the decided rule's own
#' no-heads treatment, rather than the geography of a species that is not
#' in the group at all.
#'
#' `camels` and `other` have no GLW species and are absent from the result
#' by construction. That is deliberate:
#' `build_gridded_livestock(proxy_method = "glw3")` aborts naming any group
#' its density table does not cover, so those groups have to be run under
#' `proxy_method = "luh2"` rather than being given a wrong geography here.
#'
#' @source Gilbert, M., Nicolas, G., Cinardi, G., Vanwambeke, S., Van
#'   Boeckel, T. P., Wint, G. R. W. and Robinson, T. P. (2018). Global
#'   distribution data for cattle, buffaloes, horses, sheep, goats, pigs,
#'   chickens and ducks in 2010. *Scientific Data*, 5, 180227.
#'   \doi{10.1038/sdata.2018.227}. Rasters: Harvard Dataverse `glw_3`,
#'   version 3.0, CC0 1.0 Universal.
#'
#' @export
#'
#' @examples
#' read_glw_density(example = TRUE)
read_glw_density <- function(
  species = NULL,
  variant = c("DA", "AW"),
  glw_dir = NULL,
  crosswalk = NULL,
  example = FALSE
) {
  variant <- rlang::arg_match(variant)
  if (isTRUE(example)) {
    return(.example_glw_density())
  }
  crosswalk <- .check_glw_crosswalk(crosswalk %||% .read_glw_crosswalk())
  wanted <- .select_glw_species(species, crosswalk)
  dir <- .resolve_glw_dir(glw_dir)
  .require_terra_for_glw()
  cli::cli_alert_info(
    "GLW3 {variant}: reading {length(wanted)} species from {.path {dir}}"
  )
  counts_tbl <- if (length(wanted) == 0L) {
    tibble::tibble(
      lon = double(),
      lat = double(),
      heads = double(),
      glw_species = character()
    )
  } else {
    counts_list <- purrr::map(
      wanted,
      \(sp) .read_glw_species(sp, crosswalk, dir, variant)
    )
    counts <- data.table::rbindlist(counts_list)
    tibble::new_tibble(
      .subset(counts, seq_along(counts)),
      nrow = nrow(counts)
    ) |>
      whep_carry_access(counts_list)
  }
  out <- .apply_glw_crosswalk(counts_tbl, crosswalk)
  out$glw_variant <- rep(variant, nrow(out))
  whep_carry_access(out, counts_tbl, crosswalk)
}


# ---- Private helpers --------------------------------------------------

.glw_as_clean_tibble <- function(x) {
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x)) |>
    whep_carry_access(x)
}


.check_glw_key_col <- function(data, col, arg_name) {
  raw <- data[[col]]
  if (!is.character(raw) && !is.factor(raw)) {
    cli::cli_abort(c(
      "Column {.field {col}} in {.arg {arg_name}} must be character.",
      "x" = "Got {.cls {class(raw)}}."
    ))
  }
  vals <- as.character(raw)
  bad <- is.na(vals) | !nzchar(trimws(vals))
  if (any(bad)) {
    cli::cli_abort(c(
      "Column {.field {col}} in {.arg {arg_name}} contains missing or
       blank values.",
      "x" = "{sum(bad)} row{?s} in {.field {col}} {?is/are} {.val NA} or
             blank."
    ))
  }
  vals
}


.check_glw_crosswalk_pairs <- function(crosswalk) {
  if (!is.data.frame(crosswalk)) {
    cli::cli_abort(c(
      "{.arg crosswalk} must be a data frame.",
      "x" = "Got {.cls {class(crosswalk)}}."
    ))
  }
  .check_columns(
    crosswalk,
    c("glw_species", "species_group"),
    "crosswalk"
  )
  cw_sp <- .check_glw_key_col(crosswalk, "glw_species", "crosswalk")
  cw_grp <- .check_glw_key_col(crosswalk, "species_group", "crosswalk")
  pair_tbl <- tibble::tibble(glw_species = cw_sp, species_group = cw_grp)
  dup <- duplicated(pair_tbl)
  dup_pairs <- unique(paste(cw_sp[dup], cw_grp[dup]))
  if (length(dup_pairs) > 0L) {
    cli::cli_abort(c(
      "{length(dup_pairs)} {.arg crosswalk} row{?s} {?is/are} duplicated:",
      "x" = "{.val {dup_pairs}}.",
      "i" = "A repeated pair would count the layer twice for that group."
    ))
  }
  list(glw_species = cw_sp, species_group = cw_grp)
}


.check_glw_target <- function(target) {
  if (
    !is.numeric(target) ||
      length(target) != 1L ||
      !is.finite(target) ||
      target <= 0
  ) {
    cli::cli_abort(c(
      "{.arg target} must be a single positive finite number.",
      "x" = "Got {.val {target}}."
    ))
  }
  invisible(target)
}


.snap_glw_coord <- function(x, target = 0.5) {
  half <- target / 2
  round((x - half) / target) * target + half
}


.check_glw_counts <- function(counts) {
  if (!is.data.frame(counts)) {
    cli::cli_abort(c(
      "{.arg counts} must be a data frame.",
      "x" = "Got {.cls {class(counts)}}."
    ))
  }
  .check_columns(
    counts,
    c("lon", "lat", "heads", "glw_species"),
    "counts"
  )
  if (!is.numeric(counts$lon) || any(!is.finite(counts$lon))) {
    cli::cli_abort(c(
      "Column {.field lon} in {.arg counts} must contain finite numeric
       coordinates.",
      "x" = "Found invalid values in {.field lon}."
    ))
  }
  if (!is.numeric(counts$lat) || any(!is.finite(counts$lat))) {
    cli::cli_abort(c(
      "Column {.field lat} in {.arg counts} must contain finite numeric
       coordinates.",
      "x" = "Found invalid values in {.field lat}."
    ))
  }
  heads_raw <- counts$heads
  if (
    !is.numeric(heads_raw) &&
      !(is.logical(heads_raw) && all(is.na(heads_raw)))
  ) {
    cli::cli_abort(c(
      "Column {.field heads} in {.arg counts} must be numeric.",
      "x" = "Got {.cls {class(heads_raw)}}."
    ))
  }
  heads_num <- as.double(heads_raw)
  if (any(is.infinite(heads_num))) {
    cli::cli_abort(c(
      "{.arg counts} contains non-finite {.field heads} values.",
      "x" = "{sum(is.infinite(heads_num))} row{?s} carr{?ies/y}
             {.val Inf} or {.val -Inf}."
    ))
  }
  sp_raw <- counts$glw_species
  if (
    !is.character(sp_raw) &&
      !is.factor(sp_raw) &&
      !(is.logical(sp_raw) && all(is.na(sp_raw)))
  ) {
    cli::cli_abort(c(
      "Column {.field glw_species} in {.arg counts} must be character.",
      "x" = "Got {.cls {class(sp_raw)}}."
    ))
  }
  list(heads = heads_num, glw_species = as.character(sp_raw))
}


# The packaged crosswalk. Read with utils::read.csv() rather than
# data.table::fread(): the file carries prose in `note`, and CLAUDE.md's
# CSV rule reserves fread() for purely numeric tables.
.read_glw_crosswalk <- function() {
  path <- system.file(
    "extdata",
    "glw3_species_group.csv",
    package = "whep"
  )
  if (!nzchar(path)) {
    cli::cli_abort(c(
      "The packaged GLW3 crosswalk is missing.",
      i = "Expected {.file inst/extdata/glw3_species_group.csv}."
    ))
  }
  utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble()
}


# A crosswalk is allowed to be many-to-many, but a GLW species must resolve
# to exactly one file: two codes for one species would silently read one of
# them. A repeated (species, group) pair would double the group's count in
# the summation below, so it is refused rather than deduplicated.
.check_glw_crosswalk <- function(crosswalk) {
  if (!is.data.frame(crosswalk)) {
    cli::cli_abort(c(
      "{.arg crosswalk} must be a data frame.",
      "x" = "Got {.cls {class(crosswalk)}}."
    ))
  }
  .check_columns(
    crosswalk,
    c("glw_species", "glw_code", "species_group"),
    "crosswalk"
  )
  cw_sp <- .check_glw_key_col(crosswalk, "glw_species", "crosswalk")
  cw_code <- .check_glw_key_col(crosswalk, "glw_code", "crosswalk")
  code_tbl <- tibble::tibble(glw_species = cw_sp, glw_code = cw_code)
  uniq_codes <- code_tbl[!duplicated(code_tbl), , drop = FALSE]
  bad_sp <- unique(
    uniq_codes$glw_species[duplicated(uniq_codes$glw_species)]
  )
  if (length(bad_sp) > 0L) {
    cli::cli_abort(c(
      "{length(bad_sp)} {.field glw_species} value{?s} carr{?ies/y} more than \\
       one {.field glw_code}:",
      "x" = "{.val {bad_sp}}."
    ))
  }
  .check_glw_crosswalk_pairs(crosswalk)
  .glw_as_clean_tibble(crosswalk)
}


# Which GLW species to read. An unknown name aborts: silently skipping it
# would return a table missing a species_group, and the engine's abort
# would then name the group rather than the typo that caused it.
.select_glw_species <- function(species, crosswalk) {
  raw_known <- as.character(crosswalk$glw_species)
  known <- sort(unique(raw_known[!is.na(raw_known)]))
  if (is.null(species)) {
    return(known)
  }
  if (!is.character(species) && !is.factor(species)) {
    cli::cli_abort(c(
      "{.arg species} must be a character vector or {.code NULL}.",
      "x" = "Got {.cls {class(species)}}."
    ))
  }
  species <- unique(as.character(species))
  unknown <- setdiff(species, known)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{length(unknown)} unknown {.arg species} value{?s}:",
      "x" = "{.val {unknown}}.",
      "i" = "Known GLW species: {.val {known}}."
    ))
  }
  species
}


.resolve_glw_dir <- function(glw_dir) {
  if (!is.null(glw_dir) && (!is.character(glw_dir) || length(glw_dir) != 1L)) {
    cli::cli_abort(c(
      "{.arg glw_dir} must be a single directory path string or {.code NULL}.",
      "x" = "Got {.cls {class(glw_dir)}} of length {length(glw_dir)}."
    ))
  }
  .resolve_whep_path(
    glw_dir,
    "WHEP_GLW3_DIR",
    must_exist = TRUE,
    label = "GLW3 raster directory",
    arg = "glw_dir",
    hint = c(
      "i" = "Fetch the rasters with {.code download_glw3(dest_dir)} from
             {.file inst/scripts/download/download_glw3.R}; the variable
             points at {.path <dest_dir>/GLW3}."
    )
  )
}


.require_terra_for_glw <- function() {
  rlang::check_installed("terra", "to read the GLW3 GeoTIFFs.")
  invisible(NULL)
}


# The published file names: `5_<Sp>_2010_Da.tif` for the dasymetric
# product and `6_<Sp>_2010_Aw.tif` for the areal-weighted one. The leading
# index is part of the name Dataverse serves, not a sort key added here.
.glw_file_name <- function(code, variant) {
  variant <- rlang::arg_match(variant, c("DA", "AW"))
  if (
    !is.character(code) ||
      length(code) != 1L ||
      is.na(code) ||
      !nzchar(trimws(code))
  ) {
    cli::cli_abort(c(
      "{.arg code} must be a single non-empty character string.",
      "x" = "Got {.val {code}}."
    ))
  }
  prefix <- c(DA = "5", AW = "6")[[variant]]
  token <- c(DA = "Da", AW = "Aw")[[variant]]
  sprintf("%s_%s_2010_%s.tif", prefix, code, token)
}


.glw_raster_path <- function(dir, code, variant) {
  file_name <- .glw_file_name(code, variant)
  candidates <- c(
    file.path(dir, file_name),
    file.path(dir, "GLW3", file_name)
  )
  found <- candidates[file.exists(candidates) & !dir.exists(candidates)]
  if (length(found) == 0L) {
    cli::cli_abort(c(
      "GLW3 raster {.file {file_name}} not found.",
      "x" = "Looked in {.path {candidates}}.",
      "i" = "Fetch it with {.code download_glw3(dest_dir)} from
             {.file inst/scripts/download/download_glw3.R}."
    ))
  }
  found[[1]]
}


# How many five-arcmin pixels tile one WHEP cell along each axis. Derived
# from the raster rather than hardcoded to 6, and refused when it is not a
# whole number: a raster on another grid would otherwise be aggregated onto
# cells shifted off WHEP's 0.5-degree centres, which nothing downstream
# could detect.
.glw_agg_factor <- function(res, target = 0.5) {
  .check_glw_target(target)
  if (
    !is.numeric(res) ||
      length(res) != 2L ||
      any(!is.finite(res)) ||
      any(res <= 0) ||
      !isTRUE(all.equal(res[[1]], res[[2]]))
  ) {
    cli::cli_abort(c(
      "The GLW3 raster is not on a valid square grid.",
      "x" = "Resolution: {.val {res}} degrees."
    ))
  }
  ratio <- target / res[[1]]
  rounded <- round(ratio)
  ok <- is.finite(ratio) &&
    rounded >= 1 &&
    rounded <= .Machine$integer.max &&
    abs(ratio - rounded) <= 1e-5 &&
    isTRUE(all.equal(ratio, rounded, tolerance = 1e-6))
  if (!ok) {
    cli::cli_abort(c(
      "The GLW3 raster does not tile WHEP's {target}-degree cell.",
      "x" = "{.val {res[[1]]}} degrees goes into it {.val {ratio}} times.",
      "i" = "GLW3 is published at 5 arc-minutes (1/12 degree), which tiles
             the cell exactly 6 x 6."
    ))
  }
  as.integer(rounded)
}


# Whether the raster's cells line up with WHEP's 0.5-degree grid.
# `.glw_agg_factor()` checks only that the pixels TILE a WHEP cell; a
# raster at exactly 1/12 degree can still be offset from it.
# `terra::aggregate()` anchors its blocks on the raster's own extent and
# keeps it, so an offset raster aggregates onto centres that are not
# WHEP's -- a 12 x 12 raster at xmin 10.1, ymin 40.1 yields cells at
# lon 10.35/10.85 and lat 40.35/40.85 -- and `.build_glw_proxy_grid()`'s
# inner join on `lon`/`lat` then drops every one of them, losing the whole
# species with no warning anywhere.
#
# All four edges are checked, not only the two the aggregation anchors on:
# an extent that is not a whole number of target cells leaves a partial
# edge block, and its truncated sum would travel as a full cell's head
# count. GLW3 as published spans -180..180 by -90..90, so every edge is on
# the grid and this check is silent for it.
#
# The 1e-6 degree tolerance is an assumed, unverified value. It is far
# below the 1/12-degree pixel (about 0.1 m at the equator, so no real
# offset hides under it) and exists only to absorb the floating-point
# representation of an extent accumulated from repeated 1/12 additions.
.check_glw_alignment <- function(raster, target = 0.5) {
  rlang::check_installed("terra", "to check GLW3 raster alignment.")
  .check_glw_target(target)
  if (!inherits(raster, "SpatRaster")) {
    cli::cli_abort(c(
      "{.arg raster} must be a {.cls SpatRaster}.",
      "x" = "Got {.cls {class(raster)}}."
    ))
  }
  crs_str <- terra::crs(raster)
  if (
    length(crs_str) == 1L &&
      !is.na(crs_str) &&
      nzchar(crs_str) &&
      !isTRUE(terra::is.lonlat(raster))
  ) {
    cli::cli_abort(c(
      "The GLW3 raster must use a longitude/latitude CRS in degrees.",
      "x" = "Found a non-lonlat projected CRS."
    ))
  }
  edges <- c(
    xmin = terra::xmin(raster),
    xmax = terra::xmax(raster),
    ymin = terra::ymin(raster),
    ymax = terra::ymax(raster)
  )
  if (
    any(!is.finite(edges)) ||
      edges[["xmin"]] >= edges[["xmax"]] ||
      edges[["ymin"]] >= edges[["ymax"]]
  ) {
    cli::cli_abort(c(
      "The GLW3 raster has an invalid spatial extent.",
      "x" = "Extent edges: {.val {edges}}."
    ))
  }
  offset <- edges - round(edges / target) * target
  off_grid <- abs(offset) > 1e-6
  if (any(off_grid)) {
    cli::cli_abort(c(
      "The GLW3 raster is not aligned to WHEP's {target}-degree grid.",
      "x" = "Off-grid extent edges: {.field {names(edges)[off_grid]}}, at
             {.val {unname(edges[off_grid])}}.",
      "x" = "Offset from the nearest cell boundary, in degrees:
             {.val {unname(offset[off_grid])}}.",
      "i" = "Aggregating it would place the cells off WHEP's centres, where
             the engine's join on {.field lon}/{.field lat} silently drops
             them."
    ))
  }
  invisible(NULL)
}


# One species' raster as 0.5-degree head counts. `fun = "sum"` with
# `na.rm = TRUE` skips missing pixels inside a block; a block that is
# entirely missing stays NA and is dropped by `na.rm` in the data-frame
# conversion.
.read_glw_species <- function(sp, crosswalk, dir, variant) {
  rlang::check_installed("terra", "to read the GLW3 GeoTIFFs.")
  sp_chr <- as.character(sp)
  if (length(sp_chr) != 1L || is.na(sp_chr) || !nzchar(trimws(sp_chr))) {
    cli::cli_abort(c(
      "{.arg sp} must be a single non-empty species name.",
      "x" = "Got {.val {sp}}."
    ))
  }
  cw_sp <- as.character(crosswalk$glw_species)
  code <- unique(
    as.character(crosswalk$glw_code[!is.na(cw_sp) & cw_sp == sp_chr])
  )
  if (length(code) != 1L || is.na(code) || !nzchar(trimws(code))) {
    cli::cli_abort(c(
      "Species {.val {sp_chr}} must resolve to exactly one {.field glw_code}
       in {.arg crosswalk}.",
      "x" = "Resolved {.val {code}}."
    ))
  }
  raster <- terra::rast(.glw_raster_path(dir, code, variant))
  if (terra::nlyr(raster) != 1L) {
    cli::cli_abort(c(
      "GLW3 raster for {.val {sp_chr}} must contain exactly 1 layer.",
      "x" = "Found {terra::nlyr(raster)} layer{?s}."
    ))
  }
  fact <- .glw_agg_factor(terra::res(raster))
  .check_glw_alignment(raster)
  agg_raster <- if (fact > 1L) {
    terra::aggregate(
      raster,
      fact = fact,
      fun = "sum",
      na.rm = TRUE
    )
  } else {
    raster
  }
  cells <- terra::as.data.frame(agg_raster, xy = TRUE, na.rm = TRUE)
  heads <- as.double(cells[[3L]])
  if (any(is.infinite(heads))) {
    cli::cli_abort(c(
      "GLW3 raster for {.val {sp_chr}} contains non-finite head counts.",
      "x" = "{sum(is.infinite(heads))} aggregated cell{?s} had {.val Inf}
             or {.val -Inf}."
    ))
  }
  keep <- !is.na(heads) & heads > 0
  n_keep <- sum(keep)
  tibble::new_tibble(
    list(
      lon = .snap_glw_coord(as.double(cells[[1L]][keep])),
      lat = .snap_glw_coord(as.double(cells[[2L]][keep])),
      heads = heads[keep],
      glw_species = rep(sp_chr, n_keep)
    ),
    nrow = n_keep
  )
}


# Apply the crosswalk's two rules in one step: the join replicates a GLW
# species onto every group it feeds (same value in each), and the
# summation adds the several species that feed one group.
.apply_glw_crosswalk <- function(counts, crosswalk) {
  cnt_cols <- .check_glw_counts(counts)
  cw_cols <- .check_glw_crosswalk_pairs(crosswalk)
  cw_sp <- cw_cols$glw_species
  cw_grp <- cw_cols$species_group
  c_sp <- cnt_cols$glw_species
  by_sp <- split(cw_grp, cw_sp)
  sp_names <- names(by_sp)
  sp_id <- match(c_sp, sp_names)
  keep_in <- !is.na(sp_id)
  if (!any(keep_in)) {
    empty <- tibble::tibble(
      lon = double(),
      lat = double(),
      species_group = character(),
      density = double()
    )
    return(whep_carry_access(empty, counts, crosswalk))
  }
  in_idx <- which(keep_in)
  sp_hit <- sp_id[in_idx]
  sp_n <- lengths(by_sp)
  sp_off <- cumsum(c(0L, sp_n[-length(sp_n)]))
  all_grps <- unlist(by_sp, use.names = FALSE)
  counts_rep <- sp_n[sp_hit]
  row_idx <- rep.int(in_idx, counts_rep)
  tot <- length(row_idx)
  n_hit <- length(in_idx)
  starts <- cumsum(c(1L, counts_rep[-n_hit]))
  within <- seq_len(tot) - rep.int(starts, counts_rep) + 1L
  grp_vec <- all_grps[rep.int(sp_off[sp_hit], counts_rep) + within]

  dt <- data.table::data.table(
    lon = as.double(counts$lon[row_idx]),
    lat = as.double(counts$lat[row_idx]),
    species_group = grp_vec,
    density = cnt_cols$heads[row_idx]
  )
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("lon", "lat", "species_group"),
    .SDcols = "density"
  ]
  if (any(is.infinite(agg$density))) {
    cli::cli_abort(c(
      "Aggregated GLW3 {.field density} overflowed to non-finite values.",
      "x" = "{sum(is.infinite(agg$density))} cell{?s} summed to {.val Inf}
             or {.val -Inf}."
    ))
  }
  pos <- !is.na(agg$density) & agg$density > 0
  if (!all(pos)) {
    agg <- agg[pos]
  }
  data.table::setorderv(agg, c("species_group", "lat", "lon"), c(1L, -1L, 1L))
  out <- tibble::new_tibble(.subset(agg, seq_along(agg)), nrow = nrow(agg))
  whep_carry_access(out, counts, crosswalk)
}
