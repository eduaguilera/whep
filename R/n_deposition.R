# Gridded atmospheric nitrogen deposition from HaNi (Tian et al. 2022,
# doi:10.5194/essd-14-4551-2022).
#
# CONFIRMED HaNi FACTS (local file inspected; do not re-guess):
# - ndep_nhx.nc / ndep_noy.nc, each one variable (ndep_nhx / ndep_noy) on a
#   5-arcmin native grid: lon[4320] x lat[2160] x time[171].
# - Units are grams N deposited to land WITHIN the native cell (an extensive
#   mass, not a density) -- long_name "N{HX,OY}-N deposition to land within
#   the grid cell". Aggregating to WHEP's 0.5-degree grid must therefore SUM
#   the 6x6 fine cells per 0.5-degree block (mass is additive), never average
#   them: averaging grams-per-fine-cell and dividing by one fixed area
#   constant (as an earlier exploratory script did) silently mis-weights every
#   cell away from that reference latitude, because a 5-arcmin cell's true
#   area shrinks by cos(lat) toward the poles.
# - time units "years since 1850-01-01 00:00:00", calendar noleap, so time
#   index i (0-based) is calendar year 1850 + i.
# - Local dev data dir is read from Sys.getenv("WHEP_HANI_DIR"); never
#   hardcode an absolute path in committed code.

#' Read a HaNi atmospheric nitrogen deposition species onto WHEP's grid.
#'
#' @description
#' Reads one HaNi NHx or NOy deposition NetCDF (native 5-arcmin grid, total
#' grams N deposited per native cell per year) and aggregates it to WHEP's
#' 0.5-degree grid by summing the 6x6 fine cells inside each 0.5-degree
#' block, since the source quantity is an extensive mass. Returns the summed
#' mass per 0.5-degree cell; converting to a per-hectare rate needs the true
#' cell area and is done downstream by [build_n_deposition()].
#'
#' The published HaNi NetCDF files (`ndep_nhx.nc` and `ndep_noy.nc`) carry 171
#' annual steps covering `1850-2020` (despite the paper title's `1860-2019`).
#' Per Tian et al. (2022, *Earth System Science Data* 14(10), 4551-4568,
#' section 2.5), years `1850-2014` come from historical CCMI model simulations
#' and are tagged `method_deposition = "hani"`, whereas years `2015-2020` come
#' from the SSP5-8.5 high-emissions scenario and are tagged
#' `method_deposition = "hani_ssp585"`.
#'
#' @param species Which HaNi species to read, `"nhx"` or `"noy"`.
#' @param hani_dir Path to the directory holding `ndep_nhx.nc` and
#'   `ndep_noy.nc`. Defaults to `Sys.getenv("WHEP_HANI_DIR")`.
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   reads every year present in the file.
#' @param beyond_horizon Policy when `years` requests calendar years past the
#'   last year present in the HaNi archive (`2020` for standard HaNi):
#'   `"error"` (default) aborts with a `whep_deposition_horizon` error naming
#'   the requested years and archive range; `"hold_last"` reuses the last
#'   available year's field, emits a `whep_deposition_horizon_held` warning
#'   naming the held years, and stamps held rows `"hani_ssp585_held"` (or
#'   `"hani_held"` if a custom archive ends before 2015). Years before `1850`
#'   always abort.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `year`, `value_g` (total grams N
#'   deposited in the 0.5-degree cell that year) and `method_deposition`:
#'   `"hani"` for historical CCMI years (`1850-2014`), `"hani_ssp585"` for
#'   SSP5-8.5 scenario years (`2015-2020`), and `"hani_ssp585_held"` for
#'   post-2020 years held under `beyond_horizon = "hold_last"`. Held years are
#'   also recorded on `attr(result, "held_years")` (`integer(0)` when none were
#'   held). The provenance tag travels with the field so that
#'   [build_n_deposition()] can record where its deposition came from instead
#'   of asserting it; see that function's `method_deposition` note.
#' @export
#'
#' @source
#'   Tian, H., Bian, Z., Shi, H., Qin, X., Pan, N., Lu, C., Pan, S.,
#'   Tubiello, F. N., Chang, J., Conchedda, G., Liu, J., Mueller, N.,
#'   Nishina, K., Xu, R., Yang, J., You, L. and Zhang, B. (2022). History of
#'   anthropogenic Nitrogen inputs (HaNi) to the terrestrial biosphere: a
#'   5 arcmin resolution annual dataset from 1860 to 2019. *Earth System
#'   Science Data* 14(10), 4551-4568. \doi{10.5194/essd-14-4551-2022}
#'
#' @section Measured European bias, growing backwards in time:
#' HaNi is **too flat over Europe**: it largely misses both the European
#' deposition peak around 1990 and the fall that emission controls drove
#' afterwards. Measured against the EMEP MSC-W model (rv5.6, 2025 reporting
#' round) on WHEP's own 0.5-degree grid, over the 3193 cells assigned to an
#' EMEP core country, area-weighted kg N/ha/yr:
#'
#' | year | HaNi | EMEP | HaNi / EMEP |
#' |---|---|---|---|
#' | 1990 | 9.81 | 14.08 | 0.696 |
#' | 2000 | 9.65 | 11.28 | 0.856 |
#' | 2010 | 9.04 | 9.56 | 0.946 |
#' | 2019 | 8.00 | 8.07 | 0.992 |
#'
#' Across 1990-2019 HaNi falls 18.4% where EMEP falls 42.7%, and the shortfall
#' summed over those cells and years is 22.6 Tg N.
#'
#' Those are whole-cell figures, and part of the level gap in them is a
#' measurement artifact: HaNi's mass is deposition to **land** within the cell
#' while EMEP is a density over the **whole** cell, sea included, so dividing
#' HaNi by whole-cell area reads low in every coastal cell (ratio 0.35 in 1990
#' over cells under half land). The **trend** does not depend on it.
#' Restricted to the cells whose territory in [build_polycell_support()] is at
#' least 98% of the cell (2605 cells):
#'
#' | year | HaNi | EMEP | HaNi / EMEP |
#' |---|---|---|---|
#' | 1990 | 10.6 | 14.6 | 0.727 |
#' | 2000 | 10.4 | 11.5 | 0.901 |
#' | 2010 | 9.71 | 9.88 | 0.982 |
#' | 2019 | 8.61 | 8.28 | 1.04 |
#'
#' HaNi falls 19% and EMEP 43%. The error is therefore a **function of time**,
#' largest exactly when European deposition was largest, and it compounds
#' backwards into the pre-1990 period where EMEP offers no check at all. Note
#' also that the `2015-2019` rows in the tables above compare EMEP against
#' HaNi's SSP5-8.5 scenario years (`method_deposition = "hani_ssp585"`) rather
#' than its historical CCMI simulations (`1850-2014`).
#'
#' This reader returns HaNi as published. [correct_n_deposition()] applies an
#' opt-in, year-resolved correction of the European trend toward EMEP
#' ([read_emep_deposition()]), stamped `method_deposition = "hani_emep_trend"`
#' on the rows it touches; whether it becomes the default, and how it is
#' carried back before 1990, is the open decision in whep#1121.
#' `validation/n_deposition_emep.R` reproduces both tables and writes the full
#' per-country, per-year ratio series.
#'
#' The comparison product is the EMEP MSC-W chemical transport model, run in
#' support of the Convention on Long-Range Transboundary Air Pollution:
#' Simpson, D. *et al.* (2012). The EMEP MSC-W chemical transport model --
#' technical description. *Atmospheric Chemistry and Physics* 12(16),
#' 7825-7865. \doi{10.5194/acp-12-7825-2012}
#'
#' @examples
#' read_n_deposition(example = TRUE)
read_n_deposition <- function(
  species = c("nhx", "noy"),
  hani_dir = NULL,
  years = NULL,
  beyond_horizon = c("error", "hold_last"),
  example = FALSE
) {
  species <- rlang::arg_match(species)
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  if (isTRUE(example)) {
    return(.example_hani_species())
  }
  rlang::check_installed("ncdf4")
  path <- file.path(
    .resolve_hani_dir(hani_dir),
    paste0("ndep_", species, ".nc")
  )
  .read_hani_nc(
    path,
    paste0("ndep_", species),
    years,
    beyond_horizon = beyond_horizon,
    species = species
  )
}

#' Build gridded atmospheric nitrogen deposition inputs.
#'
#' @description
#' Combines HaNi NHx and NOy deposition into a total nitrogen deposition rate
#' per WHEP grid cell, using the true latitude-dependent 0.5-degree cell area
#' to convert the deposited mass into a per-hectare rate, and a polity share of
#' the cell to derive the absolute mass a polity receives.
#'
#' The cell's deposited mass is split across the polities holding the cell in
#' proportion to `polity_area_ha`, the geodesic territory each holds in it, as
#' [build_polycell_support()] measures it. The transitional alternative is
#' `polity_frac`, the subcell-count share [build_cell_polity()] carries, which
#' is quantised to 1/36 of a cell; it stays selectable so the two partitions
#' can be compared, and it is what a support table carrying no
#' `polity_area_ha` is split by. Either way the split is a share of the cell,
#' so the source mass is redistributed and never created or destroyed.
#'
#' Each polity's share is then decomposed over the territory it lands on:
#' land, inland water and ice, the three separately addressable categories
#' `build_polycell_support()` carries. Deposition to freshwater is a real flux
#' on the eutrophication pathway rather than a rounding error, so the three are
#' reported side by side and the consumer chooses. A support with no category
#' columns cannot be decomposed and carries the single `"territory"` category,
#' which says the row is undecomposed rather than claiming it is land.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   keeps every year the inputs cover.
#' @inheritParams build_water_balance
#' @param data Optional named list of pre-loaded inputs: `nhx` and `noy`
#'   (each `lon`, `lat`, `year`, `value_g` and optionally
#'   `method_deposition`, falling back to [read_n_deposition()] when absent)
#'   and `cell_polity` (`lon`, `lat`, `area_code`, `cell_area_ha` and the
#'   `split` key column, required). Neither species is optional: a `nhx` or
#'   `noy` that contributes nothing to any cell the support carries -- no
#'   rows, identically zero, or on a longitude convention of its own -- is
#'   refused with a `whep_absent_input` error rather than halving every
#'   deposition total in silence (#1034).
#' @param split Which polity share splits the cell's deposited mass:
#'   `"auto"` (default) takes `polity_area_ha` when the support carries it and
#'   `polity_frac` otherwise, `"polity_area_ha"` and `"polity_frac"` demand
#'   that key and abort when it is absent. The resolved key is recorded in the
#'   `method_polity_split` output column, so a table's split is readable from
#'   the table.
#' @param categories How each polity's share is decomposed over the territory
#'   it lands on: `"auto"` (default) decomposes when the support carries
#'   `land_area_ha`, `inland_water_ha` and `ice_area_ha` and emits the single
#'   `"territory"` category otherwise, `"land_water_ice"` demands those columns
#'   and aborts when they are absent, `"none"` keeps one undecomposed row per
#'   polycell. The resolved choice is recorded in `method_area_split`.
#' @param beyond_horizon Policy when `years` requests calendar years past the
#'   last year present in the deposition inputs (`2020` for HaNi): `"error"`
#'   (default) aborts with a `whep_deposition_horizon` error; `"hold_last"`
#'   reuses the last available year's field with a warning and stamps held rows
#'   with `"_held"` (e.g. `"hani_ssp585_held"` for post-2020 HaNi).
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `area_code`, `year`, `area_category`,
#'   `deposition_kgn_ha`, `deposition_n_t`, `method_deposition`,
#'   `method_polity_split` and `method_area_split`, plus the polity columns
#'   below, plus `reporting_polity_out_of_span` when
#'   `polity_validity = "flag"`. Any years held under
#'   `beyond_horizon = "hold_last"` are also recorded on
#'   `attr(result, "held_years")`.
#'
#'   `area_category` is `"land"`, `"inland_water"` or `"ice"` under
#'   `"land_water_ice"`, and `"territory"` under `"none"`. Summing
#'   `deposition_n_t` over the categories of a polycell recovers that
#'   polycell's whole share, so an unfiltered sum over the table is still the
#'   source mass; a consumer wanting one category **must filter**.
#'
#'   `deposition_kgn_ha` is the whole-cell mean rate: the cell's total mass
#'   over its whole area, so every polity of a cell carries the same rate on
#'   every category row and the rate is **not** conserved on re-aggregation.
#'   Only `deposition_n_t` is a mass.
#'
#'   `method_deposition` names the product the cell's deposition came from,
#'   **per cell**, and it is read off the supplied field rather than
#'   asserted: [read_n_deposition()] tags historical `1850-2014` rows `"hani"`,
#'   SSP5-8.5 `2015-2020` rows `"hani_ssp585"`, and held post-2020 rows
#'   `"hani_ssp585_held"`; a field injected through `data` keeps whatever tag
#'   it carries, and an injected field carrying no tag is recorded as
#'   `"supplied"`. A corrected or substituted deposition field is therefore
#'   visible in the output instead of inheriting HaNi's name (#1097):
#'   [correct_n_deposition()] stamps the rows it rescales `"hani_emep_trend"`.
#'
#'   Rows are keyed on `area_code`. `build_polycell_support()` keys on
#'   `polity_code` and does not derive the reporting vocabulary (DA-23), and
#'   `polity_area_crosswalk` folds distinct polities into one `area_code`, so a
#'   support table must be converted to one row per cell and `area_code`
#'   **before** it is passed here. That conversion is refused rather than
#'   performed silently.
#'
#' @section Which land definition governs what:
#' Two different land definitions meet in this function and they govern
#' different things, which is the single fact most likely to be misread from
#' the output.
#'
#' **WHEP's territory governs placement.** Where a cell's deposited mass goes
#' -- which polity receives it, and how much of it lands on land, on inland
#' water or on ice -- is decided entirely by
#' [build_polycell_support()]'s `polity_area_ha` and its three categories.
#'
#' **HaNi's own land mask governs the total.** The mass being placed is the
#' HaNi block sum, and HaNi is referenced to the whole 5 arcmin cell inside a
#' land-masked domain: its mask is a **third** land definition, measuring
#' 13.5977 Gha against 14.3195 Gha of whole cells and 12.9931 Gha of LUH2
#' terrestrial. Nothing here re-references the mass to WHEP's land, and that
#' is deliberate. Forming a rate on the whole cell and multiplying it by
#' `land_area_ha` would shed about 9% of the source mass, because the rate's
#' denominator includes ocean while land plus inland water plus ice is
#' territory; re-referencing to HaNi's own mask instead is the cleanest
#' per-hectare rate but moves the global total by about 4.5%.
#'
#' So a global sum out of this function is HaNi's total, redistributed onto
#' WHEP's territory -- not WHEP's land multiplied by a WHEP rate. Conservation
#' is exact against the source (34.77 Tg NHx in 2014), and the reconciliation
#' that is *not* available is `rate * (land + inland_water + ice) == source
#' mass`, which does not hold as an identity and is not asserted anywhere.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_n_deposition(example = TRUE)
build_n_deposition <- function(
  years = NULL,
  data = list(),
  split = c("auto", "polity_area_ha", "polity_frac"),
  categories = c("auto", "land_water_ice", "none"),
  polity_validity = c("keep", "flag", "drop"),
  beyond_horizon = c("error", "hold_last"),
  example = FALSE
) {
  polity_validity <- rlang::arg_match(polity_validity)
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  if (isTRUE(example)) {
    return(.resolve_polity_validity(
      .example_n_deposition(),
      polity_validity
    ))
  }
  split <- rlang::arg_match(split)
  categories <- rlang::arg_match(categories)
  if (!is.list(data) || is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a named list of inputs.")
  }
  nhx <- if (is.null(data$nhx)) {
    read_n_deposition("nhx", years = years, beyond_horizon = beyond_horizon)
  } else {
    .nd_check_species_input(data$nhx, "data$nhx")
  }
  noy <- if (is.null(data$noy)) {
    read_n_deposition("noy", years = years, beyond_horizon = beyond_horizon)
  } else {
    .nd_check_species_input(data$noy, "data$noy")
  }
  nhx <- .nd_filter_years(nhx, years, beyond_horizon, species = "nhx")
  noy <- .nd_filter_years(noy, years, beyond_horizon, species = "noy")
  held_years <- sort(unique(as.integer(c(
    attr(nhx, "held_years") %||% integer(0L),
    attr(noy, "held_years") %||% integer(0L)
  ))))
  polity_raw <- .wb_normalize_cell_polity(data$cell_polity, "cell_area_ha") |>
    whep_carry_access(data$cell_polity)
  .nd_check_coords(polity_raw, "cell_polity")
  .nd_check_cell_area(polity_raw)
  entered <- .nd_enter_polity(polity_raw)
  polity <- entered$data
  key <- .nd_resolve_split(polity, split)
  categories <- .nd_resolve_categories(polity, categories)
  share <- .nd_polity_share(polity, key)
  .nd_check_categories(share, categories)
  out <- .nd_assemble(nhx, noy, share, key, categories) |>
    .nd_exit_polity(entered) |>
    .balance_polity_tail(polity_validity) |>
    whep_carry_access(
      nhx,
      noy,
      polity_raw,
      data$nhx,
      data$noy,
      data$cell_polity
    )
  attr(out, "held_years") <- held_years
  out
}

# ---- Private helpers --------------------------------------------------

.nd_as_tibble <- function(x) {
  if (data.table::is.data.table(x)) {
    x_copy <- data.table::copy(x)
    out <- tibble::new_tibble(
      .subset(x_copy, seq_along(x_copy)),
      nrow = nrow(x_copy)
    )
    return(whep_carry_access(out, x))
  }
  if (tibble::is_tibble(x)) {
    return(x)
  }
  tibble::as_tibble(x) |>
    whep_carry_access(x)
}

.nd_check_species_input <- function(x, arg) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg {arg}} must be a data frame.")
  }
  .check_columns(x, c("lon", "lat", "year", "value_g"), arg)
  .nd_check_coords(x, arg)
  .nd_check_year_col(x, arg)
  .nd_check_value_g(x, arg)
  x
}

.nd_check_coords <- function(x, arg) {
  purrr::walk(c("lon", "lat"), function(col) {
    val <- x[[col]]
    if (!is.numeric(val) || anyNA(val) || any(!is.finite(val))) {
      cli::cli_abort("{.field {arg}${col}} must be finite numeric values.")
    }
  })
  invisible(NULL)
}

.nd_check_year_col <- function(x, arg) {
  yr <- x[["year"]]
  if (
    !is.numeric(yr) ||
      anyNA(yr) ||
      any(!is.finite(yr) | yr != trunc(yr) | abs(yr) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.field {arg}$year} must be finite whole numbers with no {.val NA}."
    )
  }
  invisible(NULL)
}

.nd_check_value_g <- function(x, arg) {
  val <- x[["value_g"]]
  if (
    !is.numeric(val) ||
      any(is.nan(val) | is.infinite(val) | (!is.na(val) & val < 0))
  ) {
    cli::cli_abort(
      "{.field {arg}$value_g} must be finite and non-negative."
    )
  }
  invisible(NULL)
}

.nd_check_cell_area <- function(support) {
  area <- support[["cell_area_ha"]]
  if (!is.numeric(area) || anyNA(area) || any(!is.finite(area) | area <= 0)) {
    cli::cli_abort(
      "{.field cell_polity$cell_area_ha} must be finite and strictly positive."
    )
  }
  invisible(NULL)
}

.nd_validate_years <- function(years) {
  if (is.null(years)) {
    return(NULL)
  }
  if (
    !is.numeric(years) ||
      anyNA(years) ||
      any(
        !is.finite(years) |
          years != trunc(years) |
          abs(years) > .Machine$integer.max
      )
  ) {
    cli::cli_abort(
      "{.arg years} must be finite whole numbers with no {.val NA}."
    )
  }
  sort(unique(as.integer(years)))
}

.nd_enter_polity <- function(polity) {
  polity <- .nd_as_tibble(polity)
  if (
    rlang::has_name(polity, "polity_code") ||
      !rlang::has_name(polity, "area_code")
  ) {
    return(list(data = polity, legacy = FALSE, map = NULL))
  }
  raw_area <- polity$area_code
  u_ac <- unique(raw_area[!is.na(raw_area)])
  resolved <- if (length(u_ac) == 0L) {
    character(0L)
  } else {
    add_polity_code(
      tibble::tibble(..whep_area = u_ac),
      code_column = "..whep_area",
      year_column = NULL,
      polity_code_column = "polity_code"
    )$polity_code
  }
  pol_code <- resolved[match(raw_area, u_ac)]
  miss <- is.na(pol_code) & !is.na(raw_area)
  if (any(miss)) {
    pol_code[miss] <- paste0(".whep_unmapped_area_", raw_area[miss])
  }
  keep <- !duplicated(pol_code)
  map <- tibble::tibble(
    polity_code = pol_code[keep],
    area_code = raw_area[keep]
  )
  out <- dplyr::mutate(polity, polity_code = pol_code) |>
    dplyr::select(-"area_code") |>
    whep_carry_access(polity)
  list(data = out, legacy = TRUE, map = map)
}

.nd_exit_polity <- function(df, entered) {
  if (!isTRUE(entered$legacy)) {
    return(df)
  }
  pos <- match("polity_code", names(df))
  idx <- match(df$polity_code, entered$map$polity_code)
  df$area_code <- entered$map$area_code[idx]
  out <- dplyr::select(df, -"polity_code")
  .nb_relocate_pos(out, "area_code", pos) |>
    whep_carry_access(df)
}

# Tian et al. (2022, Earth Syst. Sci. Data 14, 4551-4568, section 2.5):
# 1850-2014 come from historical CCMI simulations ("hani"); 2015-2020 come from
# the SSP5-8.5 scenario ("hani_ssp585").
.hani_ssp585_start_year <- function() 2015L

.hani_method_tag <- function(source_year, held = FALSE) {
  n <- length(source_year)
  held <- as.logical(held)
  if (length(held) == 1L) {
    held <- rep(held, n)
  } else if (length(held) != n) {
    cli::cli_abort(
      "{.arg held} must have length 1 or match {.arg source_year} ({n})."
    )
  }
  if (n == 0L) {
    return(character(0L))
  }
  base <- dplyr::if_else(
    as.integer(source_year) >= .hani_ssp585_start_year(),
    "hani_ssp585",
    "hani"
  )
  dplyr::if_else(held, paste0(base, "_held"), base)
}

.nd_held_tag <- function(tag) {
  if (length(tag) == 0L) {
    return(character(0L))
  }
  dplyr::if_else(
    is.na(tag),
    NA_character_,
    dplyr::if_else(grepl("_held$", tag), tag, paste0(tag, "_held"))
  )
}

.hani_plan_years <- function(
  years,
  available_years,
  beyond_horizon,
  species,
  held_tag = NULL
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon, c("error", "hold_last"))
  req_years <- .nd_validate_years(years)
  if (length(available_years) == 0L) {
    if (is.null(req_years) || length(req_years) == 0L) {
      return(list(
        req_years = integer(0L),
        src_years = integer(0L),
        held_years = integer(0L)
      ))
    }
    n_req <- length(req_years)
    cli::cli_abort(
      c(
        "Requested {species} deposition {cli::qty(n_req)}year{?s}
         {.val {req_years}} cannot be satisfied: the archive contains no
         years.",
        i = "Check that the deposition archive has at least one time step."
      ),
      class = "whep_deposition_horizon",
      species = species,
      requested_years = req_years,
      first_year = NA_integer_,
      last_year = NA_integer_
    )
  }
  first_year <- min(available_years)
  last_year <- max(available_years)
  if (is.null(req_years)) {
    return(list(
      req_years = as.integer(available_years),
      src_years = as.integer(available_years),
      held_years = integer(0L)
    ))
  }
  if (length(req_years) == 0L) {
    return(list(
      req_years = integer(0L),
      src_years = integer(0L),
      held_years = integer(0L)
    ))
  }
  before <- req_years[req_years < first_year]
  if (length(before) > 0L) {
    n_before <- length(before)
    cli::cli_abort(
      c(
        "Requested {species} deposition {cli::qty(n_before)}year{?s}
         {.val {before}} {cli::qty(n_before)}{?precedes/precede} the HaNi
         record ({first_year}-{last_year}).",
        i = "No earlier slice exists to reuse before {first_year}."
      ),
      class = "whep_deposition_horizon",
      species = species,
      requested_years = before,
      first_year = first_year,
      last_year = last_year
    )
  }
  beyond <- req_years[req_years > last_year]
  if (length(beyond) > 0L) {
    resolved_tag <- held_tag %||% .hani_method_tag(last_year, held = TRUE)
    n_beyond <- length(beyond)
    if (beyond_horizon == "error") {
      cli::cli_abort(
        c(
          "Requested {species} deposition {cli::qty(n_beyond)}year{?s}
           {.val {beyond}} {cli::qty(n_beyond)}{?exceeds/exceed} the HaNi
           horizon ({first_year}-{last_year}).",
          i = "HaNi covers {first_year}-{last_year} (1850-2014 historical
               CCMI; 2015-2020 SSP5-8.5).",
          i = "Pass {.code beyond_horizon = \"hold_last\"} to reuse the
               {last_year} field explicitly (tagged {.val {resolved_tag}})."
        ),
        class = "whep_deposition_horizon",
        species = species,
        requested_years = beyond,
        first_year = first_year,
        last_year = last_year
      )
    }
    cli::cli_warn(
      c(
        "HaNi {species} deposition ends in {last_year}; holding the
         {last_year} field for {cli::qty(n_beyond)}year{?s} {.val {beyond}}.",
        i = "Held rows are stamped {.code method_deposition = \"{resolved_tag}\"}."
      ),
      class = "whep_deposition_horizon_held",
      species = species,
      held_years = beyond,
      last_year = last_year
    )
  }
  src_years <- dplyr::if_else(
    req_years > last_year,
    as.integer(last_year),
    req_years
  )
  list(
    req_years = as.integer(req_years),
    src_years = as.integer(src_years),
    held_years = as.integer(beyond)
  )
}

.nd_filter_years <- function(
  x,
  years,
  beyond_horizon = "error",
  species = "deposition"
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon, c("error", "hold_last"))
  prior_held <- attr(x, "held_years") %||% integer(0L)
  req_years <- .nd_validate_years(years)
  x_tbl <- .nd_as_tibble(x)
  if (is.null(req_years) || nrow(x_tbl) == 0L) {
    attr(x_tbl, "held_years") <- as.integer(prior_held)
    return(x_tbl)
  }
  .nd_check_year_col(x_tbl, species)
  x_year <- as.integer(x_tbl$year)
  avail_years <- sort(unique(x_year))
  last_year <- max(avail_years)
  last_idx <- which(x_year == last_year)
  last_slice <- .nd_tag_source(x_tbl[last_idx, , drop = FALSE])
  held_tag <- unique(.nd_held_tag(last_slice$method_deposition))
  plan <- .hani_plan_years(
    req_years,
    avail_years,
    beyond_horizon,
    species,
    held_tag = if (length(held_tag) == 1L) held_tag else NULL
  )
  in_range <- plan$req_years[plan$req_years <= last_year]
  keep_idx <- which(x_year %in% in_range)
  out <- x_tbl[keep_idx, , drop = FALSE]
  if (length(plan$held_years) > 0L) {
    held_tags <- .nd_held_tag(last_slice$method_deposition)
    held_rows <- lapply(plan$held_years, \(yr) {
      slice <- last_slice
      slice$year <- rep(as.integer(yr), nrow(slice))
      slice$method_deposition <- held_tags
      slice
    })
    out <- data.table::rbindlist(
      c(list(.nd_tag_source(out)), held_rows),
      use.names = TRUE
    )
    out <- tibble::new_tibble(.subset(out, seq_along(out)), nrow = nrow(out))
  }
  out <- whep_carry_access(out, x)
  kept_prior <- intersect(as.integer(prior_held), as.integer(in_range))
  attr(out, "held_years") <- sort(unique(as.integer(c(
    kept_prior,
    plan$held_years
  ))))
  out
}

# Resolve the HaNi data directory from the argument, else the env var.
.resolve_hani_dir <- function(hani_dir) {
  .resolve_whep_path(
    hani_dir,
    "WHEP_HANI_DIR",
    label = "HaNi deposition directory",
    arg = "hani_dir"
  )
}

# Read one HaNi NetCDF, aggregating the native 5-arcmin grid to WHEP's
# 0.5-degree grid by summing the 36 fine cells per block (mass-conservative;
# see the file-header note on why this must be a sum, not a mean). Reads and
# aggregates one requested year at a time to bound memory on the ~9.3M-cell
# native grid.
.read_hani_nc <- function(
  path,
  netcdf_var,
  years,
  beyond_horizon = c("error", "hold_last"),
  species = sub("^ndep_", "", netcdf_var)
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  if (!file.exists(path)) {
    cli::cli_abort("HaNi deposition file not found: {.file {path}}.")
  }
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  missing_dims <- setdiff(c("lon", "lat", "time"), names(nc$dim))
  if (length(missing_dims) > 0L) {
    cli::cli_abort(
      "HaNi NetCDF {.file {path}} is missing dimension{?s}:
       {.field {missing_dims}}."
    )
  }
  if (!netcdf_var %in% names(nc$var)) {
    cli::cli_abort(
      "HaNi NetCDF {.file {path}} is missing variable {.field {netcdf_var}}."
    )
  }
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  first_year <- 1850L
  n_time <- nc$dim[["time"]]$len
  available_years <- first_year + seq_len(n_time) - 1L
  plan <- .hani_plan_years(years, available_years, beyond_horizon, species)
  if (length(plan$req_years) == 0L) {
    out <- tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      value_g = double(),
      method_deposition = character()
    )
    attr(out, "held_years") <- integer(0L)
    return(out)
  }
  unique_src <- unique(plan$src_years)
  grid <- .hani_block_grid(lon, lat)
  cache <- rlang::set_names(
    lapply(unique_src, \(src_yr) {
      ti <- match(src_yr, available_years)
      .read_hani_year_values(nc, netcdf_var, grid, ti)
    }),
    as.character(unique_src)
  )
  n_cells <- length(grid$out_lon)
  n_req <- length(plan$req_years)
  held_mask <- plan$req_years %in% plan$held_years
  tags <- .hani_method_tag(plan$src_years, held = held_mask)
  vals <- unlist(
    cache[as.character(plan$src_years)],
    recursive = FALSE,
    use.names = FALSE
  )
  out <- tibble::new_tibble(
    list(
      lon = rep(grid$out_lon, times = n_req),
      lat = rep(grid$out_lat, times = n_req),
      year = rep(as.integer(plan$req_years), each = n_cells),
      value_g = vals,
      method_deposition = rep(tags, each = n_cells)
    ),
    nrow = length(vals)
  )
  attr(out, "held_years") <- plan$held_years
  out
}

# Precompute the mapping from native 5-arcmin axes to enclosing 0.5-degree
# cell centres in first-appearance order.
.hani_block_grid <- function(lon, lat) {
  if (
    !is.numeric(lon) || length(lon) == 0L || anyNA(lon) || any(!is.finite(lon))
  ) {
    cli::cli_abort(
      "HaNi NetCDF {.field lon} axis must be non-empty and finite."
    )
  }
  if (
    !is.numeric(lat) || length(lat) == 0L || anyNA(lat) || any(!is.finite(lat))
  ) {
    cli::cli_abort(
      "HaNi NetCDF {.field lat} axis must be non-empty and finite."
    )
  }
  lon_block <- .hani_block_center(lon)
  lat_block <- .hani_block_center(lat)
  u_lon <- unique(lon_block)
  u_lat <- unique(lat_block)
  list(
    n_lon = length(lon),
    n_lat = length(lat),
    lon_grp = match(lon_block, u_lon),
    lat_grp = match(lat_block, u_lat),
    out_lon = rep(u_lon, times = length(u_lat)),
    out_lat = rep(u_lat, each = length(u_lon))
  )
}

# Read one native-grid time slab and block-sum it to the 0.5-degree grid via
# separable rowsum() passes (avoids allocating a 9.3M-row data.table per year).
.read_hani_year_values <- function(nc, netcdf_var, grid, time_idx) {
  slab <- ncdf4::ncvar_get(
    nc,
    netcdf_var,
    start = c(1L, 1L, time_idx),
    count = c(-1L, -1L, 1L)
  )
  dim(slab) <- c(grid$n_lon, grid$n_lat)
  m1 <- rowsum(slab, group = grid$lon_grp, reorder = FALSE, na.rm = TRUE)
  m2 <- rowsum(t(m1), group = grid$lat_grp, reorder = FALSE, na.rm = TRUE)
  as.numeric(t(m2))
}

# Map native-grid coordinates to their enclosing 0.5-degree cell center.
.hani_block_center <- function(coord) {
  floor(coord / 0.5) * 0.5 + 0.25
}

# Validate the support and attach `polity_share`, the fraction of the cell's
# deposited mass each row takes, under the key `.nd_resolve_split()` settled on.
.nd_polity_share <- function(support, key) {
  support <- .nd_as_tibble(support)
  .check_columns(support, c(key, "cell_area_ha"), "cell_polity")
  .nd_check_cell_area(support)
  if (key == "polity_area_ha") {
    return(.nd_area_share(support))
  }
  # The transitional key. `polity_frac` is used exactly as supplied, with no
  # renormalisation, because the crosswalk already is a partition and a support
  # that is not must lose mass visibly rather than be repaired here.
  frac <- support$polity_frac
  if (!is.numeric(frac) || anyNA(frac) || any(!is.finite(frac) | frac < 0)) {
    cli::cli_abort(
      "{.field cell_polity$polity_frac} must be finite and non-negative."
    )
  }
  dplyr::mutate(support, polity_share = .data$polity_frac) |>
    whep_carry_access(support)
}

# "auto" takes the finest partition the support carries. An explicit choice is
# never silently downgraded: naming a key the support lacks aborts, so a caller
# that means to split geodesically cannot be handed crosswalk numbers instead.
.nd_resolve_split <- function(support, split) {
  if (split != "auto") {
    return(split)
  }
  if (rlang::has_name(support, "polity_area_ha")) {
    "polity_area_ha"
  } else {
    "polity_frac"
  }
}

# The geodesic split: each polity takes the cell's mass in proportion to the
# territory it holds in that cell (DA-10). Dividing by the cell's own total,
# never by the polity's own area, is what keeps this a partition -- a share per
# polycell's own hectares would let every polity of a shared cell recover the
# whole cell mass, emitting it once per polity.
.nd_area_share <- function(support) {
  support <- .nd_as_tibble(support)
  cell_tot <- .nd_check_area_values(support)
  .nd_check_area_key(support)
  out <- support
  out$polity_share <- if (nrow(support) == 0L) {
    double()
  } else {
    as.double(support$polity_area_ha) / cell_tot
  }
  whep_carry_access(out, support)
}

# A cell whose territory sums to zero has no partition, and dividing by it
# would hand every polity of that cell an `NaN` share that later sums away to
# nothing. An `NA` area is worse still: it would silently delete one polity's
# claim while leaving the others' shares looking like a complete partition.
.nd_check_area_values <- function(support) {
  area <- support$polity_area_ha
  if (!is.numeric(area) || anyNA(area) || any(!is.finite(area) | area < 0)) {
    cli::cli_abort(
      "{.field cell_polity$polity_area_ha} must be finite and non-negative."
    )
  }
  if (nrow(support) == 0L) {
    return(double())
  }
  dt <- data.table::data.table(
    lon = as.double(support$lon),
    lat = as.double(support$lat),
    polity_area_ha = as.double(area)
  )
  cell_sums <- dt[, list(total = sum(polity_area_ha)), by = c("lon", "lat")]
  if (any(cell_sums$total <= 0)) {
    n_empty <- sum(cell_sums$total <= 0)
    cli::cli_abort(c(
      "{n_empty} cell{?s} hold no territory to split.",
      i = "A cell with {.code sum(polity_area_ha) == 0} has no partition."
    ))
  }
  idx <- cell_sums[dt, on = c("lon", "lat"), which = TRUE]
  cell_sums$total[idx]
}

# `build_polycell_support()` keys on `polity_code`, and `polity_area_crosswalk`
# folds distinct polities into one `area_code` (Sudan and South Sudan share
# 206) or leaves it `NA`. Deposition rows are keyed on `area_code`, so folding
# here would silently merge two territories' shares or pour a cell's mass into
# an unjoinable `NA` bucket. The conversion belongs at the caller's boundary
# (DA-23), so it is refused rather than performed.
.nd_check_area_key <- function(support) {
  key_cols <- c("lon", "lat", "polity_code")
  val <- support$polity_code
  if (!is.character(val)) {
    cli::cli_abort(
      "{.field cell_polity$polity_code} must be a non-missing character column."
    )
  }
  bad_id <- is.na(val) | !nzchar(trimws(val))
  dt_key <- data.table::as.data.table(.subset(support, key_cols))
  has_dup <- nrow(dt_key) > 0L && anyDuplicated(dt_key, by = key_cols) > 0L
  if (!any(bad_id) && !has_dup) {
    return(invisible(NULL))
  }
  dup_row <- if (has_dup) {
    duplicated(dt_key, by = key_cols) |
      duplicated(dt_key, by = key_cols, fromLast = TRUE)
  } else {
    rep(FALSE, nrow(support))
  }
  n_bad <- sum(bad_id | dup_row)
  cli::cli_abort(c(
    "{.arg cell_polity} must hold one row per cell and {.field polity_code}.",
    x = "{n_bad} cell-{.field polity_code} group{?s} {?is/are} duplicated
         or {.val NA}.",
    i = "Each cell-{.field polity_code} pair must be unique and non-missing;
         deposition rows will not fold two polities into one silently."
  ))
}

# The DA-3 territory decomposition, in output-label order. `polity_area_ha` is
# their sum, which is what makes the three shares a partition of the polity's
# claim on the cell rather than three independent multipliers.
.nd_category_cols <- function() {
  c(
    land = "land_area_ha",
    inland_water = "inland_water_ha",
    ice = "ice_area_ha"
  )
}

# "auto" decomposes whenever the support can be decomposed. An explicit choice
# is never silently downgraded, exactly as for the split key: asking for
# "land_water_ice" without the columns aborts in .nd_category_shares() rather
# than quietly returning one undecomposed row per polycell, which would look
# identical to a decomposition whose water and ice happened to be zero.
.nd_resolve_categories <- function(support, categories) {
  if (categories != "auto") {
    return(categories)
  }
  if (all(rlang::has_name(support, .nd_category_cols()))) {
    "land_water_ice"
  } else {
    "none"
  }
}

.nd_check_categories <- function(support, categories) {
  if (categories == "none") {
    return(invisible(NULL))
  }
  cols <- .nd_category_cols()
  .check_columns(support, c(unname(cols), "polity_area_ha"), "cell_polity")
  .nd_check_category_values(support, c(unname(cols), "polity_area_ha"))
  .nd_check_category_sum(support, cols)
  invisible(NULL)
}

# A negative or non-finite category is not a share of anything: it would let
# one category borrow mass from another while the three still summed to the
# polycell's territory, so the conservation check alone would not see it.
.nd_check_category_values <- function(support, cols) {
  bad <- purrr::map_lgl(unname(cols), function(col) {
    value <- support[[col]]
    !is.numeric(value) || anyNA(value) || any(!is.finite(value) | value < 0)
  })
  if (!any(bad)) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    "{.field cell_polity${unname(cols)[bad]}} must be finite and
     non-negative."
  )
}

# S-A1: land + inland water + ice is the polity's territory in the cell. A
# support that breaks it is not a decomposition, and splitting by it would
# hand the cell's mass out in shares that do not add up to the polycell's own.
.nd_check_category_sum <- function(support, cols) {
  total <- Reduce(
    `+`,
    lapply(unname(cols), function(col) as.double(support[[col]]))
  )
  pa <- as.double(support$polity_area_ha)
  gap <- abs(total - pa) / pmax(pa, .Machine$double.xmin)
  if (max(gap, 0) <= 1e-9) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "{.arg cell_polity} area categories must sum to
     {.field polity_area_ha}.",
    x = "{sum(gap > 1e-9)} row{?s} differ by more than 1e-9 relative
         (worst {sprintf('%.3g', max(gap))}).",
    i = "{.field {unname(cols)}} decompose {.field polity_area_ha}; they are
         not independent of it."
  ))
}

# The categories a consumer's scope resolves to, given how the table was
# decomposed. Read from the table's own `method_area_split` so a consumer
# cannot hardcode a label that silently stops matching.
#
# DA-14, decided 2026-08-06: "territory" -- land AND inland water AND ice -- is
# the default, and it is a scientific position rather than a conservative one.
# Nitrogen deposited on a lake or a glacier still drives indirect N2O and still
# reaches the eutrophication pathway, so the impact terms have to account for
# it; charging only the land share would discard real flux. "land" stays
# selectable for the purposes that want the terrestrial surface alone.
.nd_scope_categories <- function(scope, method) {
  scope <- rlang::arg_match(scope, c("territory", "land"))
  emitted <- .nd_emitted_categories(.nd_check_area_method(method))
  if (scope == "territory") {
    return(emitted)
  }
  if (!"land" %in% emitted) {
    cli::cli_abort(c(
      "Scope {.val land} needs a decomposed territory.",
      x = "The deposition table records
           {.code method_area_split = \"none\"}, which emits only
           {.val {emitted}}.",
      i = "Pass a {.arg cell_polity} carrying {.field land_area_ha},
           {.field inland_water_ha} and {.field ice_area_ha}, or use scope
           {.val territory}."
    ))
  }
  "land"
}

# What a decomposition puts in `area_category`. "none" says the row is
# undecomposed territory rather than claiming it is land, so the two are never
# confusable after the fact.
.nd_emitted_categories <- function(method) {
  if (method == "none") {
    "territory"
  } else {
    names(.nd_category_cols())
  }
}

.nd_check_area_method <- function(method) {
  method <- unique(method)
  if (length(method) != 1L || !method %in% c("none", "land_water_ice")) {
    cli::cli_abort("Unknown {.field method_area_split}: {.val {method}}.")
  }
  method
}

# The deposition field's provenance travels WITH the field.
# `read_n_deposition()` tags its own rows "hani"; a field injected through
# `data` keeps whatever tag it was built with. An injected field carrying no
# tag is recorded as "supplied", not relabelled "hani": HaNi is measurably
# biased over Europe and the bias grows backwards in time (#1097), so a
# corrected or substituted field is exactly what a caller is expected to
# inject, and inheriting HaNi's name would make the substitution invisible.
.nd_tag_source <- function(x) {
  x <- .nd_as_tibble(x)
  if (!rlang::has_name(x, "method_deposition")) {
    return(
      dplyr::mutate(x, method_deposition = "supplied") |>
        whep_carry_access(x)
    )
  }
  tag <- x$method_deposition
  if (!is.character(tag) || anyNA(tag) || any(!nzchar(trimws(tag)))) {
    cli::cli_abort(
      "{.field method_deposition} must be a non-empty character column with no
       {.val NA}."
    )
  }
  x
}

# NHx and NOy are summed into one number, so one label has to cover both. Two
# different labels in one cell-year means that number is a composite of two
# products, which no single label describes honestly -- so it aborts rather
# than picking one. A cell present in only one species takes that species' tag.
.nd_combine_source <- function(nhx_source, noy_source) {
  clash <- !is.na(nhx_source) &
    !is.na(noy_source) &
    nhx_source != noy_source
  if (any(clash)) {
    cli::cli_abort(c(
      "{.field nhx} and {.field noy} disagree on {.field method_deposition}.",
      x = "{sum(clash)} cell-year{?s} carry both
           {.val {nhx_source[clash][1]}} and {.val {noy_source[clash][1]}}.",
      i = "The two species are summed into one deposition total, so one
           provenance label must cover both."
    ))
  }
  data.table::fcoalesce(nhx_source, noy_source)
}

# Refuse a deposition surface built from one species, on the cells that
# actually reach the output (whep#1034).
#
# `coalesce(value_g_nhx, 0) + coalesce(value_g_noy, 0)` above is the shape of
# whep#1010 verbatim: an absent layer becomes a zero, the sum stays a
# perfectly plausible rate, and every check this function makes -- the rate is
# non-negative, the mass is conserved against `value_g_total`, the round trip
# through `cell_area_ha` cancels -- goes on holding, because zero satisfies a
# sum. Measured on the package's own one-cell fixture, NOy arriving with no
# rows, arriving identically zero, or arriving on a shifted longitude
# convention all give 6.67 kg N/ha against 10, with no error and no warning.
#
# It sits AFTER the polity join, not on `total`, because that is the frame
# whose values are published: a species landing on a grid the support does not
# carry survives the full join (its own rows are there, with the other species
# missing) and is then dropped by the inner join, so only the placed rows can
# tell the three cases apart.
#
# It aborts. Neither species is optional here -- `build_n_deposition()` reads
# both files when they are not supplied, and there is no argument for asking
# for one -- so an empty species is a broken contract (a failed read, a moved
# grid, two year spans that do not meet) rather than an absent quantity, and
# no region of Earth has zero oxidised or zero reduced deposition.
# Check per year so a multi-year build does not pass when one species covers
# only a subset of years and the remaining years silently drop to half the
# deposition via coalesce(..., 0) (whep#1831).
.nd_check_species <- function(placed) {
  required <- c(nhx = "value_g_nhx", noy = "value_g_noy")
  details <- c(
    i = "{.field nhx} and {.field noy} are summed into one deposition
         total, so a species that arrives empty is subtracted from every
         cell without changing anything a rate or a mass check can see.",
    i = "Check that both HaNi fields cover the requested {.arg years}, share
         the longitude convention of {.field data$cell_polity}, and were
         read at all: {.fun read_n_deposition} reads
         {.file ndep_nhx.nc} and {.file ndep_noy.nc} separately."
  )
  if (
    nrow(placed) == 0L ||
      !all(rlang::has_name(placed, required)) ||
      !rlang::has_name(placed, "year")
  ) {
    return(check_inputs_supplied(placed, required, details = details))
  }
  missing <- .nd_missing_species_years(placed, required)
  if (length(missing) == 0L) {
    return(invisible(placed))
  }
  absent <- names(missing)
  cli::cli_abort(
    c(
      "{cli::qty(length(absent))}Input{?s} {.field {absent}}
       {cli::qty(length(absent))}{?was/were} not supplied.",
      .nd_missing_year_bullets(missing),
      x = "An absent input and a measured zero are the same number downstream,
           so every total that reconciles will go on reconciling while this is
           missing.",
      details
    ),
    class = "whep_absent_input",
    absent = absent,
    missing_years = missing
  )
}

.nd_missing_species_years <- function(placed, required) {
  years <- placed$year
  all_years <- sort(unique(years), na.last = TRUE)
  missing <- purrr::imap(required, function(col, species) {
    vals <- placed[[col]]
    present <- !is.na(vals) & vals != 0
    setdiff(all_years, unique(years[present]))
  })
  purrr::keep(missing, ~ length(.x) > 0L)
}

.nd_missing_year_bullets <- function(missing) {
  lines <- purrr::imap_chr(missing, function(yrs, species) {
    shown <- utils::head(yrs, 6L)
    extra <- length(yrs) - length(shown)
    tail <- if (extra > 0L) {
      cli::format_inline(" (and {extra} more)")
    } else {
      ""
    }
    cli::format_inline(
      "{.field {species}} is missing in {length(yrs)} year{?s}:
       {.val {shown}}{tail}."
    )
  })
  rlang::set_names(lines, rep("x", length(lines)))
}

.nd_check_unique_species <- function(dt, species) {
  if (nrow(dt) > 0L && anyDuplicated(dt, by = c("lon", "lat", "year")) > 0L) {
    cli::cli_abort(c(
      "{.field {species}} must hold at most one row per cell and year.",
      i = "Remove or aggregate duplicate {.field (lon, lat, year)} rows
           before calling {.fun build_n_deposition}."
    ))
  }
  invisible(NULL)
}

.nd_check_already_split <- function(polity, categories) {
  allowed <- .nd_emitted_categories(.nd_check_area_method(categories))
  cat_val <- polity$area_category
  if (!is.character(cat_val) || anyNA(cat_val) || !all(cat_val %in% allowed)) {
    cli::cli_abort(c(
      "{.field cell_polity$area_category} does not match
       {.code categories = \"{categories}\"}.",
      i = "Allowed categor{?y/ies}: {.val {allowed}}."
    ))
  }
  frac <- polity$category_frac
  if (!is.numeric(frac) || anyNA(frac) || any(!is.finite(frac) | frac < 0)) {
    cli::cli_abort(
      "{.field cell_polity$category_frac} must be finite and non-negative."
    )
  }
  invisible(NULL)
}

# Combine NHx + NOy mass, convert to a per-hectare rate using the true cell
# area, and split that mass across the cell's polities by `polity_share`.
.nd_assemble <- function(
  nhx,
  noy,
  polity,
  key,
  categories
) {
  nhx_t <- .nd_tag_source(nhx)
  noy_t <- .nd_tag_source(noy)
  yr_is_int <- is.integer(nhx_t$year) && is.integer(noy_t$year)
  yr_cast <- if (yr_is_int) as.integer else as.numeric
  dt_nhx <- data.table::data.table(
    lon = as.numeric(nhx_t$lon),
    lat = as.numeric(nhx_t$lat),
    year = yr_cast(nhx_t$year),
    value_g_nhx = as.numeric(nhx_t$value_g),
    method_deposition_nhx = nhx_t$method_deposition
  )
  dt_noy <- data.table::data.table(
    lon = as.numeric(noy_t$lon),
    lat = as.numeric(noy_t$lat),
    year = yr_cast(noy_t$year),
    value_g_noy = as.numeric(noy_t$value_g),
    method_deposition_noy = noy_t$method_deposition
  )
  .nd_check_unique_species(dt_nhx, "data$nhx")
  .nd_check_unique_species(dt_noy, "data$noy")
  total <- data.table::merge.data.table(
    dt_nhx,
    dt_noy,
    by = c("lon", "lat", "year"),
    all = TRUE,
    sort = FALSE
  )
  method_dep <- .nd_combine_source(
    total$method_deposition_nhx,
    total$method_deposition_noy
  )
  pol_lon <- as.numeric(polity$lon)
  pol_lat <- as.numeric(polity$lat)
  pol_cells <- unique(data.table::data.table(lon = pol_lon, lat = pol_lat))
  in_pol <- if (nrow(pol_cells) > 0L && nrow(total) > 0L) {
    !is.na(pol_cells[total, on = c("lon", "lat"), which = TRUE])
  } else {
    rep(FALSE, nrow(total))
  }
  tot_in <- total[in_pol]
  .nd_check_species(tot_in)
  tot_slim <- data.table::data.table(
    lon = tot_in$lon,
    lat = tot_in$lat,
    year = tot_in$year,
    value_g_total = data.table::fcoalesce(tot_in$value_g_nhx, 0) +
      data.table::fcoalesce(tot_in$value_g_noy, 0),
    method_deposition = method_dep[in_pol]
  )
  already_split <- rlang::has_name(polity, "area_category") &&
    rlang::has_name(polity, "category_frac")
  if (already_split) {
    .nd_check_already_split(polity, categories)
    dt_pol <- data.table::data.table(
      lon = pol_lon,
      lat = pol_lat,
      polity_code = polity$polity_code,
      cell_area_ha = as.numeric(polity$cell_area_ha),
      polity_share = as.numeric(polity$polity_share),
      area_category = polity$area_category,
      category_frac = as.numeric(polity$category_frac)
    )
    placed <- dt_pol[
      tot_slim,
      on = c("lon", "lat"),
      nomatch = NULL,
      allow.cartesian = TRUE
    ]
    rate <- placed$value_g_total / 1000 / placed$cell_area_ha
    # `cell_area_ha` divides here and multiplies straight back, so it cancels
    # and the whole-cell area over-count cannot reach the mass.
    mass <- rate *
      placed$cell_area_ha *
      placed$polity_share *
      placed$category_frac /
      1000
    n <- nrow(placed)
    out <- tibble::new_tibble(
      list(
        lon = placed$lon,
        lat = placed$lat,
        polity_code = placed$polity_code,
        year = placed$year,
        area_category = placed$area_category,
        deposition_kgn_ha = rate,
        deposition_n_t = mass,
        method_deposition = placed$method_deposition,
        method_polity_split = rep(key, n),
        method_area_split = rep(categories, n)
      ),
      nrow = n
    )
    return(whep_carry_access(out, nhx, noy, polity))
  }
  if (categories == "none") {
    dt_pol <- data.table::data.table(
      lon = pol_lon,
      lat = pol_lat,
      polity_code = polity$polity_code,
      cell_area_ha = as.numeric(polity$cell_area_ha),
      polity_share = as.numeric(polity$polity_share)
    )
    placed <- dt_pol[
      tot_slim,
      on = c("lon", "lat"),
      nomatch = NULL,
      allow.cartesian = TRUE
    ]
    rate <- placed$value_g_total / 1000 / placed$cell_area_ha
    mass <- rate * placed$cell_area_ha * placed$polity_share * 1 / 1000
    n <- nrow(placed)
    out <- tibble::new_tibble(
      list(
        lon = placed$lon,
        lat = placed$lat,
        polity_code = placed$polity_code,
        year = placed$year,
        area_category = rep("territory", n),
        deposition_kgn_ha = rate,
        deposition_n_t = mass,
        method_deposition = placed$method_deposition,
        method_polity_split = rep(key, n),
        method_area_split = rep(categories, n)
      ),
      nrow = n
    )
    return(whep_carry_access(out, nhx, noy, polity))
  }
  cols <- .nd_category_cols()
  cats <- names(cols)
  col_vals <- unname(cols)
  pa <- as.numeric(polity$polity_area_ha)
  f1 <- data.table::fifelse(
    pa > 0,
    as.numeric(polity[[col_vals[[1L]]]]) / pa,
    0
  )
  f2 <- data.table::fifelse(
    pa > 0,
    as.numeric(polity[[col_vals[[2L]]]]) / pa,
    0
  )
  f3 <- data.table::fifelse(
    pa > 0,
    as.numeric(polity[[col_vals[[3L]]]]) / pa,
    0
  )
  dt_pol <- data.table::data.table(
    lon = pol_lon,
    lat = pol_lat,
    polity_code = polity$polity_code,
    cell_area_ha = as.numeric(polity$cell_area_ha),
    polity_share = as.numeric(polity$polity_share),
    f1 = f1,
    f2 = f2,
    f3 = f3
  )
  placed <- dt_pol[
    tot_slim,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  n <- nrow(placed)
  idx <- rep(seq_len(n), each = 3L)
  rate <- placed$value_g_total / 1000 / placed$cell_area_ha
  rate_exp <- rate[idx]
  cfrac <- as.numeric(rbind(placed$f1, placed$f2, placed$f3))
  # `cell_area_ha` divides here and multiplies straight back, so it cancels and
  # the whole-cell area over-count cannot reach the mass. The round trip is
  # kept, not simplified away, so that substituting a land area on one side
  # alone stays a visible break rather than a silent ~10% fall in every
  # deposition total.
  mass <- rate_exp *
    placed$cell_area_ha[idx] *
    placed$polity_share[idx] *
    cfrac /
    1000
  n_out <- n * 3L
  out <- tibble::new_tibble(
    list(
      lon = placed$lon[idx],
      lat = placed$lat[idx],
      polity_code = placed$polity_code[idx],
      year = placed$year[idx],
      area_category = rep(cats, times = n),
      deposition_kgn_ha = rate_exp,
      deposition_n_t = mass,
      method_deposition = placed$method_deposition[idx],
      method_polity_split = rep(key, n_out),
      method_area_split = rep(categories, n_out)
    ),
    nrow = n_out
  )
  whep_carry_access(out, nhx, noy, polity)
}

# Toy fixture for a runnable example (one native-grid deposition species).
.example_hani_species <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~value_g, ~method_deposition,
    -0.25, -0.25, 2020L, 30800000, "hani"
  )
}

# Toy fixture for the runnable example (one cell, one polity, one year, its
# territory 90% land / 8% inland water / 2% ice).
.example_n_deposition <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~area_category, ~deposition_kgn_ha,
    ~deposition_n_t, ~method_deposition, ~method_polity_split,
    ~method_area_split,
    -0.25, -0.25, "ARM-1991-2025", 2020L, "land",         15,
    41.58,           "hani_ssp585",      "polity_area_ha",
    "land_water_ice",
    -0.25, -0.25, "ARM-1991-2025", 2020L, "inland_water", 15,
    3.696,           "hani_ssp585",      "polity_area_ha",
    "land_water_ice",
    -0.25, -0.25, "ARM-1991-2025", 2020L, "ice",          15,
    0.924,           "hani_ssp585",      "polity_area_ha",
    "land_water_ice"
  ) |>
    .add_reporting_polity_columns()
}
