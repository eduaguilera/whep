# EMEP MSC-W nitrogen deposition, and a year-resolved correction of HaNi's
# European trend toward it (whep#1121).
#
# CONFIRMED EMEP FACTS (local files inspected; do not re-guess):
# - EMEP01 rv5.6, 2025 reporting round: one file per year named
#   EMEP01_rv5.6_year.<YYYY>met_<YYYY>emis_rep2025.nc, ~78 MB each, on a
#   regular 0.1-degree grid (lon -30..90, lat 30..82) whose centres sit at
#   x.x5, so each WHEP 0.5-degree block nests exactly 5x5 of them.
# - Reduced (NHx) deposition is DDEP_RDN_m2Grid + WDEP_RDN, oxidised (NOy) is
#   DDEP_OXN_m2Grid + WDEP_OXN, all in mgN/m2 over the whole grid cell, so
#   x 0.01 gives kg N/ha. The `_m2Grid` dry terms are the grid-average ones;
#   `_m2Seminat` and `_m2Water_D` are ecosystem-specific and must not be
#   summed with them.
# - Unlike HaNi (grams deposited to LAND within a cell, an extensive mass),
#   EMEP is a density over the whole cell, sea included. Comparing a HaNi
#   mass divided by whole-cell area with an EMEP density therefore reads low
#   in every coastal cell, which is why the correction below works on the
#   trend, where a fixed land fraction cancels, and not on the level.

#' Read EMEP MSC-W atmospheric nitrogen deposition onto WHEP's grid.
#'
#' @description
#' Reads the yearly EMEP MSC-W model results (EMEP01 rv5.6, 2025 reporting
#' round) for one nitrogen species and aggregates the 0.1-degree grid to
#' WHEP's 0.5-degree grid. NHx is `DDEP_RDN_m2Grid + WDEP_RDN` and NOy is
#' `DDEP_OXN_m2Grid + WDEP_OXN`, dry plus wet. The source is a density
#' (mgN/m2 over the whole grid cell), so it is converted to kg N/ha
#' (x 0.01) and aggregated by plain mean: the 0.1-degree grid nests exactly
#' 5x5 inside each 0.5-degree block and the cell area varies by under 0.2 per
#' mille inside a block.
#'
#' EMEP is the reference [correct_n_deposition()] corrects HaNi's European
#' trend toward. It is a regional product (domain lon -30 to 90, lat 30 to 82)
#' and is not a substitute for HaNi anywhere else.
#'
#' The files are third-party model output and are read from local disk:
#' `inst/scripts/download/download_emep.R` fetches them from the Norwegian
#' Meteorological Institute THREDDS server into `<dest_dir>/EMEP/`, and
#' `WHEP_EMEP_DIR` points there.
#'
#' Simpson, D. *et al.* (2012). The EMEP MSC-W chemical transport model --
#' technical description. *Atmospheric Chemistry and Physics* 12(16),
#' 7825-7865. \doi{10.5194/acp-12-7825-2012}
#'
#' @param species Which species to read, `"nhx"` or `"noy"`.
#' @param emep_dir Path to the directory holding the yearly EMEP files.
#'   Defaults to `Sys.getenv("WHEP_EMEP_DIR")`.
#' @param years Optional integer vector of calendar years to read. `NULL`
#'   reads every year with a file in `emep_dir`. A requested year with no file
#'   is not read; the years actually returned are the ones in the output.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `year` and `deposition_kgn_ha` (the
#'   species' grid-mean deposition rate over the whole 0.5-degree cell).
#' @export
#' @examples
#' read_emep_deposition(example = TRUE)
read_emep_deposition <- function(
  species = c("nhx", "noy"),
  emep_dir = NULL,
  years = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_emep_species())
  }
  species <- rlang::arg_match(species)
  rlang::check_installed("ncdf4")
  files <- .emep_files(.resolve_emep_dir(emep_dir), years)
  if (nrow(files) == 0L) {
    return(.ensure_emep_schema(tibble::tibble()))
  }
  vars <- .emep_species_vars(species)
  parts <- Map(
    \(path, year) .read_emep_year(path, vars, year),
    files$path,
    files$year
  )
  dt <- data.table::rbindlist(parts, use.names = TRUE)
  if (nrow(dt) == 0L) {
    return(.ensure_emep_schema(tibble::tibble()))
  }
  tibble::new_tibble(
    list(
      lon = as.double(dt[["lon"]]),
      lat = as.double(dt[["lat"]]),
      year = as.integer(dt[["year"]]),
      deposition_kgn_ha = as.double(dt[["deposition_kgn_ha"]])
    ),
    nrow = nrow(dt)
  )
}

#' Correct HaNi's European deposition trend toward EMEP.
#'
#' @description
#' Rescales one HaNi species, country by country and year by year, so that
#' its trajectory inside the EMEP core countries follows EMEP's while its
#' level over a reference period stays HaNi's own. This is the year-resolved
#' correction whep#1121 asks for and is **opt-in**: nothing in the package
#' calls it, and [build_n_deposition()] keeps reading plain HaNi unless a
#' corrected field is injected through its `data` argument.
#'
#' @section What is wrong with HaNi over Europe:
#' Over cells at least 98% land in the 39 EMEP core countries, HaNi falls
#' from 10.6 to 8.6 kg N/ha/yr between 1990 and 2019 (-19%) while EMEP falls
#' from 14.6 to 8.3 (-43%), so the HaNi/EMEP ratio climbs from 0.73 to 1.04
#' (`validation/n_deposition_emep.R`). HaNi is too flat over exactly the
#' period in which European emission controls halved deposition.
#'
#' @section The correction:
#' For country \eqn{c} and year \eqn{y} the factor is
#' \deqn{f_{c,y} = \frac{E_{c,y} / \bar{E}_c}{H_{c,y} / \bar{H}_c}}
#' where \eqn{H} and \eqn{E} are the HaNi and EMEP masses summed over the
#' country's cells and the bars are their means over `reference_years`. Every
#' HaNi cell of that country-year is multiplied by \eqn{f_{c,y}}. Three
#' properties follow, and the tests pin each:
#'
#' * **Year-resolved.** Every year has its own factor, so the three years
#'   2011-2013 in which HaNi sits above EMEP are lowered while 1990 is raised.
#'   A single scale factor anchored on one year cannot do both.
#' * **Trend, not level.** The mean of the corrected mass over
#'   `reference_years` equals HaNi's, and HaNi's spatial pattern inside a
#'   country is kept. EMEP's level is never imposed: HaNi books mass deposited
#'   to land while EMEP is a density over the whole cell, so their levels
#'   differ by the land fraction in every coastal cell, and that difference
#'   cancels in a ratio of ratios but not in a ratio.
#' * **Bounded in time and space.** Only country-years in the EMEP core list
#'   that have both products are touched; every other row is returned as
#'   read and keeps `method_deposition = "hani"`. In particular **nothing
#'   before 1990 is corrected** (EMEP rv5.6 starts in 1990), so a corrected
#'   series steps at 1989-1990 by that year's factor -- about +40% over the
#'   core countries for the two species together. How to carry the correction
#'   back in time is the open part of whep#1121 and is not decided here.
#'
#' `reference_years` defaults to 2010-2019, the last decade the two products
#' overlap, in which their core-country ratio stays within 0.89-1.03. It is a
#' choice, not a sourced value (assumed, unverified): it says which period's
#' HaNi level is trusted. A decade rather than one year, because the ratio is
#' not monotone and a single anchor year would carry its own noise into every
#' other year.
#'
#' Each border cell is assigned to the country holding its largest
#' `polity_frac`, so it is counted once when the factors are formed and gets
#' one factor.
#'
#' @param hani One HaNi species as returned by [read_n_deposition()]: `lon`,
#'   `lat`, `year`, `value_g` and `method_deposition`, which must be `"hani"`
#'   on every row so that a field cannot be corrected twice. It must cover
#'   `reference_years`.
#' @param emep The same species from [read_emep_deposition()]: `lon`, `lat`,
#'   `year` and `deposition_kgn_ha`. It must cover `reference_years`.
#' @param cell_polity The cell-polity table, as [build_cell_polity()] returns
#'   it: `lon`, `lat`, `area_code`, `polity_frac` and `cell_area_ha`.
#' @param method `"emep_trend"` (default) applies the correction; `"none"`
#'   returns `hani` unchanged, so a pipeline can switch it off without a
#'   second code path.
#' @param reference_years Integer years over which the corrected mass keeps
#'   HaNi's mean level. Defaults to `2010:2019`.
#' @param area_codes Integer `area_code`s of the countries to correct. `NULL`
#'   (default) takes the 39 EMEP core countries, the European countries the
#'   EMEP model is built to represent. Its domain also reaches Central Asia
#'   and the Arabian peninsula, where the two products disagree by factors of
#'   2-5 in both directions, which is a domain-edge artifact rather than a
#'   HaNi bias, so those countries are not corrected by default.
#' @return `hani` with `value_g` rescaled on corrected rows, those rows
#'   stamped `method_deposition = "hani_emep_trend"`, and a
#'   `deposition_correction` column holding the factor applied (`1` on every
#'   untouched row).
#' @export
#' @examples
#' correct_n_deposition(
#'   hani = read_n_deposition(example = TRUE),
#'   emep = read_emep_deposition(example = TRUE),
#'   cell_polity = tibble::tribble(
#'     ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
#'     -0.25, -0.25, 79L, 1, 300000
#'   ),
#'   reference_years = 2020L
#' )
correct_n_deposition <- function(
  hani,
  emep,
  cell_polity,
  method = c("emep_trend", "none"),
  reference_years = 2010:2019,
  area_codes = NULL
) {
  method <- rlang::arg_match(method)
  if (method == "none") {
    h_safe <- if (data.table::is.data.table(hani)) {
      data.table::copy(hani)
    } else {
      hani
    }
    cols <- as.list(h_safe)
    cols[["deposition_correction"]] <- rep(1, nrow(h_safe))
    out <- tibble::new_tibble(cols, nrow = nrow(h_safe))
    return(whep_carry_access(out, hani))
  }
  .ndc_check_hani(hani)
  .check_columns(hani, c("lon", "lat", "year", "value_g"), "hani")
  check_inputs_supplied(
    emep,
    c(emep = "deposition_kgn_ha"),
    details = c(
      i = "An EMEP field that is identically zero or missing leaves nothing
           to correct toward; check {.envvar WHEP_EMEP_DIR} and the years
           read."
    )
  )
  .check_columns(emep, c("lon", "lat", "year", "deposition_kgn_ha"), "emep")
  .check_columns(
    cell_polity,
    c("lon", "lat", "polity_frac", "cell_area_ha"),
    "cell_polity"
  )
  polity <- .cb_to_polity_only(cell_polity, allow_static = TRUE)
  .check_columns(polity, "polity_code", "cell_polity")
  .ndc_check_reference_years(reference_years)
  polities <- .ndc_target_polities(area_codes)
  cells <- .ndc_cells(polity, polities)
  factors <- .ndc_country_totals(hani, emep, cells) |>
    .ndc_trend_factors(reference_years)
  .ndc_apply(hani, cells, factors) |>
    whep_carry_access(hani, emep, cell_polity)
}

# ---- Private helpers --------------------------------------------------

# The countries EMEP is built to represent, read from `whep::polity_regions`
# (`emep_core == TRUE`). The model domain reaches Xinjiang and the Arabian
# peninsula, where HaNi and EMEP disagree by factors of 3-5 in BOTH directions;
# correcting there would read the domain edge as a bias.
.emep_core_polities <- function() {
  pr <- whep::polity_regions
  sort(unique(pr$polity_code[pr$emep_core %in% TRUE & !is.na(pr$polity_code)]))
}

.emep_core_iso3 <- function() {
  pr <- whep::polity_regions
  sort(unique(pr$iso3c[pr$emep_core %in% TRUE & !is.na(pr$iso3c)]))
}

.resolve_emep_dir <- function(emep_dir) {
  .resolve_whep_path(
    emep_dir,
    "WHEP_EMEP_DIR",
    must_exist = TRUE,
    label = "EMEP deposition directory",
    arg = "emep_dir",
    hint = c(i = "See {.file inst/scripts/download/download_emep.R}.")
  )
}

# One file per year; the met year and the emission year are the same in the
# trend runs, and a file pairing two different years is not one of them.
.emep_files <- function(emep_dir, years) {
  pattern <- "^EMEP01_rv5\\.6_year\\.([0-9]{4})met_([0-9]{4})emis_rep2025\\.nc$"
  name <- list.files(emep_dir, pattern = pattern)
  parts <- stringr::str_match(name, pattern)
  tibble::tibble(
    path = file.path(emep_dir, name),
    year = as.integer(parts[, 2]),
    emis_year = as.integer(parts[, 3])
  ) |>
    dplyr::filter(
      .data$year == .data$emis_year,
      is.null(years) | .data$year %in% years
    ) |>
    dplyr::arrange(.data$year)
}

.emep_species_vars <- function(species) {
  switch(
    species,
    nhx = c("DDEP_RDN_m2Grid", "WDEP_RDN"),
    noy = c("DDEP_OXN_m2Grid", "WDEP_OXN")
  )
}

# 0.1-degree centres sit at x.x5, so flooring onto the 0.5-degree lattice is
# exact and each block collects exactly 25 of them.
.emep_block_centre <- function(coord) {
  floor(coord / 0.5) * 0.5 + 0.25
}

.read_emep_year <- function(path, vars, year) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  total <- ncdf4::ncvar_get(nc, vars[[1L]])
  if (length(vars) > 1L) {
    for (k in seq.int(2L, length(vars))) {
      total <- total + ncdf4::ncvar_get(nc, vars[[k]])
    }
  }
  n_lon <- length(lon)
  n_lat <- length(lat)
  lon_blk <- .emep_block_centre(lon)
  lat_blk <- .emep_block_centre(lat)
  u_lon <- unique(lon_blk)
  u_lat <- unique(lat_blk)
  lon_grp <- match(lon_blk, u_lon)
  lat_grp <- match(lat_blk, u_lat)

  vals <- total * 0.01
  dim(vals) <- c(n_lon, n_lat)
  if (!anyNA(vals)) {
    s1 <- rowsum(vals, group = lon_grp, reorder = FALSE, na.rm = FALSE)
    s2 <- rowsum(t(s1), group = lat_grp, reorder = FALSE, na.rm = FALSE)
    cnt <- outer(tabulate(lon_grp), tabulate(lat_grp))
    dep_vec <- as.numeric(t(s2)) / as.numeric(cnt)
    out_lon <- rep(u_lon, times = length(u_lat))
    out_lat <- rep(u_lat, each = length(u_lon))
  } else {
    s1 <- rowsum(vals, group = lon_grp, reorder = FALSE, na.rm = TRUE)
    s2 <- rowsum(t(s1), group = lat_grp, reorder = FALSE, na.rm = TRUE)
    valid <- matrix(as.integer(!is.na(vals)), nrow = n_lon, ncol = n_lat)
    c1 <- rowsum(valid, group = lon_grp, reorder = FALSE, na.rm = FALSE)
    c2 <- rowsum(t(c1), group = lat_grp, reorder = FALSE, na.rm = FALSE)
    cnt_vec <- as.numeric(t(c2))
    keep <- cnt_vec > 0
    dep_vec <- as.numeric(t(s2))[keep] / cnt_vec[keep]
    out_lon <- rep(u_lon, times = length(u_lat))[keep]
    out_lat <- rep(u_lat, each = length(u_lon))[keep]
  }
  data.table::data.table(
    lon = out_lon,
    lat = out_lat,
    year = rep(as.integer(year), length(dep_vec)),
    deposition_kgn_ha = dep_vec
  )
}

.ensure_emep_schema <- function(x) {
  ensure_columns(
    x,
    tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      deposition_kgn_ha = double()
    )
  ) |>
    dplyr::mutate(year = as.integer(.data$year))
}

# Correcting a field that is not plain HaNi would compound two corrections
# and stamp the result as one.
.ndc_check_hani <- function(hani) {
  tag <- if (rlang::has_name(hani, "method_deposition")) {
    hani$method_deposition
  }
  if (is.null(tag) || anyNA(tag) || any(tag != "hani")) {
    cli::cli_abort(
      c(
        "{.arg hani} must carry {.code method_deposition == \"hani\"} on every
         row.",
        i = "Pass the output of {.fun read_n_deposition}; a field already
             corrected or supplied from elsewhere is not corrected again."
      ),
      class = "whep_deposition_not_hani"
    )
  }
  invisible(hani)
}

.ndc_target_polities <- function(target_codes) {
  if (is.null(target_codes)) {
    return(.emep_core_polities())
  }
  if (is.character(target_codes)) {
    return(unique(target_codes[!is.na(target_codes)]))
  }
  cw <- whep::polity_area_crosswalk
  hits <- cw$polity_code[
    as.integer(cw$area_code) %in%
      as.integer(target_codes) &
      !is.na(cw$polity_code)
  ]
  unique(as.character(hits))
}

# One country per cell: the polity holding the largest share, so a border cell
# is counted once in the country totals and gets one factor.
.ndc_cells <- function(cell_polity, polities) {
  .check_columns(
    cell_polity,
    c("lon", "lat", "polity_code", "polity_frac", "cell_area_ha"),
    "cell_polity"
  )
  n <- nrow(cell_polity)
  if (n == 0L) {
    empty <- tibble::tibble(
      lon = double(),
      lat = double(),
      polity_code = character(),
      cell_area_ha = double()
    )
    return(whep_carry_access(empty, cell_polity))
  }
  dt <- data.table::data.table(
    lon = cell_polity[["lon"]],
    lat = cell_polity[["lat"]],
    polity_code = cell_polity[["polity_code"]],
    polity_frac = cell_polity[["polity_frac"]],
    cell_area_ha = cell_polity[["cell_area_ha"]]
  )
  first_keys <- dt[!duplicated(dt, by = c("lon", "lat")), c("lon", "lat")]
  data.table::setorderv(dt, "polity_frac", order = -1L, na.last = TRUE)
  winners <- dt[!duplicated(dt, by = c("lon", "lat"))]
  winners <- winners[winners[["polity_code"]] %in% polities]
  if (nrow(winners) > 1L) {
    pos <- first_keys[
      winners[, c("lon", "lat")],
      on = c("lon", "lat"),
      which = TRUE
    ]
    winners <- winners[order(pos)]
  }
  out <- tibble::new_tibble(
    list(
      lon = winners[["lon"]],
      lat = winners[["lat"]],
      polity_code = winners[["polity_code"]],
      cell_area_ha = winners[["cell_area_ha"]]
    ),
    nrow = nrow(winners)
  )
  whep_carry_access(out, cell_polity)
}

.ndc_empty_totals <- function(hani, emep, cells) {
  whep_carry_access(
    tibble::tibble(
      polity_code = character(),
      year = integer(),
      hani_g = double(),
      emep_g = double()
    ),
    hani,
    emep,
    cells
  )
}

# Map (lon, lat) coordinates to dense integer cell indices using a 2D lattice
# key when the unique-axis product fits in 32-bit int (avoids multi-threaded
# data.table floating-point joins on multi-million-row grids).
.ndc_match_cells <- function(lon, lat, ref_lon, ref_lat) {
  u_lon <- unique(ref_lon)
  u_lat <- unique(ref_lat)
  n_lat <- length(u_lat)
  if (
    length(u_lon) == 0L ||
      n_lat == 0L ||
      as.double(length(u_lon)) * as.double(n_lat) >= 2e9
  ) {
    return(NULL)
  }
  ref_key <- (match(ref_lon, u_lon) - 1L) * n_lat + match(ref_lat, u_lat)
  if (anyDuplicated(ref_key) > 0L) {
    return(NULL)
  }
  q_lon <- match(lon, u_lon)
  q_lat <- match(lat, u_lat)
  q_key <- (q_lon - 1L) * n_lat + q_lat
  match(q_key, ref_key)
}

# HaNi and EMEP mass per country-year over the cells where both are positive.
# A zero in either is an out-of-domain cell, not a measurement of no
# deposition: HaNi is zero outside its land mask and EMEP outside its grid.
.ndc_country_totals <- function(hani, emep, cells) {
  if (nrow(hani) == 0L || nrow(emep) == 0L || nrow(cells) == 0L) {
    return(.ndc_empty_totals(hani, emep, cells))
  }

  dep_vec <- emep[["deposition_kgn_ha"]]
  keep_e <- !is.na(dep_vec) & dep_vec > 0
  if (!any(keep_e)) {
    return(.ndc_empty_totals(hani, emep, cells))
  }

  # Fast single-threaded 2D integer-grid path when cells and emep have unique
  # (lon, lat) and (lon, lat, year) keys, preserving exact HaNi summation order.
  e_lon <- emep[["lon"]][keep_e]
  e_lat <- emep[["lat"]][keep_e]
  e_yr <- emep[["year"]][keep_e]
  e_dep <- dep_vec[keep_e]
  e_cell <- .ndc_match_cells(e_lon, e_lat, cells[["lon"]], cells[["lat"]])

  if (!is.null(e_cell)) {
    e_hit <- which(!is.na(e_cell))
    if (length(e_hit) == 0L) {
      return(.ndc_empty_totals(hani, emep, cells))
    }
    ec_idx <- e_cell[e_hit]
    ec_yr <- e_yr[e_hit]
    ec_g <- e_dep[e_hit] * cells[["cell_area_ha"]][ec_idx] * 1000
    ec_ok <- !is.na(ec_g) & ec_g > 0
    if (!any(ec_ok)) {
      return(.ndc_empty_totals(hani, emep, cells))
    }
    ec_idx <- ec_idx[ec_ok]
    ec_yr <- ec_yr[ec_ok]
    ec_g <- ec_g[ec_ok]

    u_yr <- unique(ec_yr)
    n_c <- nrow(cells)
    n_y <- length(u_yr)
    if (as.double(n_c) * as.double(n_y) < 2e9) {
      ec_key <- (match(ec_yr, u_yr) - 1L) * n_c + ec_idx
      if (anyDuplicated(ec_key) == 0L) {
        emep_arr <- numeric(n_c * n_y)
        emep_arr[ec_key] <- ec_g

        h_yr <- hani[["year"]]
        h_val <- hani[["value_g"]]
        h_yi <- match(h_yr, u_yr)
        h_cand <- which(!is.na(h_yi) & !is.na(h_val) & h_val > 0)
        if (length(h_cand) == 0L) {
          return(.ndc_empty_totals(hani, emep, cells))
        }
        h_cell <- .ndc_match_cells(
          hani[["lon"]][h_cand],
          hani[["lat"]][h_cand],
          cells[["lon"]],
          cells[["lat"]]
        )
        h_ok <- which(!is.na(h_cell))
        if (length(h_ok) == 0L) {
          return(.ndc_empty_totals(hani, emep, cells))
        }
        rows <- h_cand[h_ok]
        hc_idx <- h_cell[h_ok]
        hy_idx <- h_yi[rows]
        eg <- emep_arr[(hy_idx - 1L) * n_c + hc_idx]
        pos <- which(eg > 0)
        if (length(pos) == 0L) {
          return(.ndc_empty_totals(hani, emep, cells))
        }
        rows <- rows[pos]
        hc_idx <- hc_idx[pos]
        hy_idx <- hy_idx[pos]
        eg <- eg[pos]
        hg <- h_val[rows]

        pol_vec <- cells[["polity_code"]][hc_idx]
        u_pol <- unique(pol_vec)
        n_p <- length(u_pol)
        grp_id <- (hy_idx - 1L) * n_p + match(pol_vec, u_pol)
        u_grp <- unique(grp_id)
        grp_pos <- match(grp_id, u_grp)
        sums <- rowsum(cbind(hg, eg), group = grp_pos, reorder = FALSE)
        p_out <- u_pol[((u_grp - 1L) %% n_p) + 1L]
        y_out <- u_yr[((u_grp - 1L) %/% n_p) + 1L]
        out <- tibble::new_tibble(
          list(
            polity_code = p_out,
            year = y_out,
            hani_g = unname(sums[, 1L]),
            emep_g = unname(sums[, 2L])
          ),
          nrow = length(u_grp)
        )
        return(whep_carry_access(out, hani, emep, cells))
      }
    }
  }

  emep_dt <- data.table::data.table(
    lon = e_lon,
    lat = e_lat,
    year = e_yr,
    deposition_kgn_ha = e_dep
  )
  cells_dt <- data.table::data.table(
    lon = cells[["lon"]],
    lat = cells[["lat"]],
    polity_code = cells[["polity_code"]],
    cell_area_ha = cells[["cell_area_ha"]]
  )
  ec <- emep_dt[
    cells_dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(ec) == 0L) {
    return(.ndc_empty_totals(hani, emep, cells))
  }
  emep_g_vec <- ec[["deposition_kgn_ha"]] * ec[["cell_area_ha"]] * 1000
  keep_ec <- !is.na(emep_g_vec) & emep_g_vec > 0
  if (!any(keep_ec)) {
    return(.ndc_empty_totals(hani, emep, cells))
  }
  ec <- data.table::data.table(
    lon = ec[["lon"]][keep_ec],
    lat = ec[["lat"]][keep_ec],
    year = ec[["year"]][keep_ec],
    polity_code = ec[["polity_code"]][keep_ec],
    emep_g = emep_g_vec[keep_ec]
  )

  val_vec <- hani[["value_g"]]
  keep_h <- !is.na(val_vec) & val_vec > 0
  if (!any(keep_h)) {
    return(.ndc_empty_totals(hani, emep, cells))
  }
  hani_dt <- data.table::data.table(
    lon = hani[["lon"]][keep_h],
    lat = hani[["lat"]][keep_h],
    year = hani[["year"]][keep_h],
    hani_g = val_vec[keep_h]
  )

  joined <- ec[
    hani_dt,
    on = c("lon", "lat", "year"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(joined) == 0L) {
    return(.ndc_empty_totals(hani, emep, cells))
  }
  agg <- joined[,
    lapply(.SD, sum),
    by = c("polity_code", "year"),
    .SDcols = c("hani_g", "emep_g")
  ]
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, hani, emep, cells)
}

.ndc_trend_factors <- function(totals, reference_years) {
  reference <- .ndc_reference(totals, reference_years)
  dplyr::inner_join(totals, reference, by = "polity_code") |>
    dplyr::mutate(
      deposition_correction = (.data$emep_g / .data$emep_ref) /
        (.data$hani_g / .data$hani_ref)
    ) |>
    dplyr::select("polity_code", "year", "deposition_correction")
}

.ndc_check_reference_years <- function(reference_years) {
  if (
    length(reference_years) == 0L ||
      !is.numeric(reference_years) ||
      anyNA(reference_years)
  ) {
    cli::cli_abort(
      c(
        "{.arg reference_years} must be a non-empty numeric vector with no
         missing values.",
        i = "Pass one or more calendar years covered by both HaNi and EMEP."
      ),
      class = "whep_deposition_reference"
    )
  }
  invisible(reference_years)
}

# Each country's mean mass over the reference years. A country short of any
# reference year would be anchored on a different period from its neighbours,
# so that aborts rather than averaging whatever is there.
.ndc_reference <- function(totals, reference_years) {
  .ndc_check_reference_years(reference_years)
  in_ref <- dplyr::filter(totals, .data$year %in% reference_years)
  counts <- dplyr::summarise(in_ref, n_years = dplyr::n(), .by = "polity_code")
  short <- dplyr::filter(
    counts,
    .data$n_years < length(unique(reference_years))
  )
  missing <- setdiff(unique(totals$polity_code), in_ref$polity_code)
  bad <- c(short$polity_code, missing)
  if (nrow(totals) == 0L || length(bad) > 0L) {
    .ndc_abort_reference(bad, reference_years)
  }
  dplyr::summarise(
    in_ref,
    hani_ref = mean(.data$hani_g),
    emep_ref = mean(.data$emep_g),
    .by = "polity_code"
  )
}

.ndc_abort_reference <- function(bad, reference_years) {
  ref_valid <- reference_years[!is.na(reference_years)]
  span <- if (length(ref_valid) > 0L) {
    paste0(" (", min(ref_valid), "-", max(ref_valid), ")")
  } else {
    ""
  }
  cli::cli_abort(
    c(
      "HaNi and EMEP do not both cover every reference year.",
      x = "{cli::qty(length(bad))}{.field polity_code} value{?s} short of a
           reference year: {.val {bad}}.",
      x = if (length(bad) == 0L) "No country has both products at all.",
      i = "Read both products for {.arg reference_years}{span} as well as the
           years to correct."
    ),
    class = "whep_deposition_reference"
  )
}

.ndc_apply <- function(hani, cells, factors) {
  h_safe <- if (data.table::is.data.table(hani)) {
    data.table::copy(hani)
  } else {
    hani
  }
  n_h <- nrow(h_safe)
  if (n_h == 0L) {
    cols <- as.list(h_safe)
    cols[["deposition_correction"]] <- double()
    out <- tibble::new_tibble(cols, nrow = 0L)
    return(whep_carry_access(out, hani, cells, factors))
  }

  # Fast 1:1 indexed path using 2D lattice cell matching + dense polity x year
  # factor lookup (zero multi-threaded joins or full-table copies).
  cell_idx <- .ndc_match_cells(
    h_safe[["lon"]],
    h_safe[["lat"]],
    cells[["lon"]],
    cells[["lat"]]
  )
  fac_pol <- factors[["polity_code"]]
  fac_yr <- factors[["year"]]
  fac_val <- factors[["deposition_correction"]]
  u_fpol <- unique(fac_pol)
  u_fyr <- unique(fac_yr)
  n_fp <- length(u_fpol)
  n_fy <- length(u_fyr)
  fac_key <- if (n_fp > 0L && n_fy > 0L && as.double(n_fp) * n_fy < 2e9) {
    (match(fac_yr, u_fyr) - 1L) * n_fp + match(fac_pol, u_fpol)
  } else {
    NULL
  }

  if (
    !is.null(cell_idx) &&
      (nrow(factors) == 0L ||
        (!is.null(fac_key) && anyDuplicated(fac_key) == 0L))
  ) {
    corr <- rep(1, n_h)
    meth_out <- h_safe[["method_deposition"]]
    if (nrow(factors) > 0L) {
      hit <- which(!is.na(cell_idx))
      if (length(hit) > 0L) {
        f_arr <- rep(NA_real_, n_fp * n_fy)
        f_arr[fac_key] <- fac_val
        p_i <- match(cells[["polity_code"]][cell_idx[hit]], u_fpol)
        y_i <- match(h_safe[["year"]][hit], u_fyr)
        ok <- which(!is.na(p_i) & !is.na(y_i))
        if (length(ok) > 0L) {
          f_vals <- f_arr[(y_i[ok] - 1L) * n_fp + p_i[ok]]
          valid <- !is.na(f_vals)
          if (any(valid)) {
            rows_corr <- hit[ok[valid]]
            corr[rows_corr] <- f_vals[valid]
            meth_out[rows_corr] <- "hani_emep_trend"
          }
        }
      }
    }

    cols <- as.list(h_safe)
    cols[["value_g"]] <- h_safe[["value_g"]] * corr
    cols[["method_deposition"]] <- meth_out
    cols[["deposition_correction"]] <- corr
    out <- tibble::new_tibble(cols, nrow = n_h)
    return(whep_carry_access(out, hani, cells, factors))
  }

  # General fallback for duplicate keys or huge non-lattice axes.
  cells_dt <- data.table::data.table(
    lon = cells[["lon"]],
    lat = cells[["lat"]],
    ..ndc_polity = cells[["polity_code"]]
  )
  fac_dt <- data.table::data.table(
    ..ndc_polity = fac_pol,
    year = fac_yr,
    ..ndc_corr = fac_val
  )
  h_dt <- data.table::as.data.table(as.list(h_safe))
  h_dt <- cells_dt[h_dt, on = c("lon", "lat"), allow.cartesian = TRUE]
  h_dt <- fac_dt[h_dt, on = c("..ndc_polity", "year"), allow.cartesian = TRUE]
  f_raw <- h_dt[["..ndc_corr"]]
  corrected <- !is.na(f_raw)
  corr <- dplyr::if_else(corrected, as.double(f_raw), 1)
  meth_out <- h_dt[["method_deposition"]]
  meth_out[corrected] <- "hani_emep_trend"
  cols <- as.list(h_dt)[names(h_safe)]
  cols[["value_g"]] <- h_dt[["value_g"]] * corr
  cols[["method_deposition"]] <- meth_out
  cols[["deposition_correction"]] <- corr
  out <- tibble::new_tibble(cols, nrow = nrow(h_dt))
  whep_carry_access(out, hani, cells, factors)
}

# Toy fixture for a runnable example (one cell, one year, one species).
.example_emep_species <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~deposition_kgn_ha,
    -0.25, -0.25, 2020L, 1.1
  )
}
