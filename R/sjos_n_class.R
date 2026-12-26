# The 2-way Safe and Just Operating Space for nitrogen classification (SJOS-N
# Module 4, Task 4.1). Crosses the ecological boundary side (Within_boundary /
# Exceedance) with the nourishment "just" side (Under / Adequate / Over) into
# the six ordered whep::sjos_levels. The boundary side is decided per crop
# (item_cbs_code) from a build_n_boundary_exceedance(resolution = "country")
# output (a crop-country-year exceeds when its exceedance mass is positive,
# matching Global's Bound == "Exceedance_Surplus" split, Global/R/sjos_n.r:364).
# The nourishment side is a single class per country-year (normalize_nourishment
# output) broadcast to every crop of that country-year. Kept per item_cbs so the
# classification lines up with the per-crop footprint intensity Module 4 traces
# (locked plan decision 14).

#' Classify crops into the 2-way SJOS-N safe-and-just space.
#'
#' @description
#' Crosses the ecological boundary side with the nourishment side into the six
#' ordered [sjos_levels]. Per crop (`item_cbs_code`), the boundary side is
#' `"Exceedance"` when the crop-country-year's `exceedance_n_t` is positive and
#' `"Within_boundary"` otherwise (the all-zero and missing cases fall to
#' `"Within_boundary"`). The country's nourishment class (`nourish`, from
#' [normalize_nourishment()]) is joined by `year` and `polity_code` and broadcast
#' to each of its crops. The classification `paste(boundary_side, nourish)` is
#' one of `"Within_boundary Under"` ... `"Exceedance Over"`, returned as a factor
#' with all six `sjos_levels$level` levels. This reproduces Global's 2-way remap
#' (`Global/R/sjos_n.r:363`) at the per-`item_cbs` granularity Module 4's
#' footprint needs.
#'
#' The boundary side reads `exceedance_n_t`, the crop's signed share of its
#' source cell's overshoot `pmax(actual - critical, 0)`, summed to the
#' country (see [build_n_boundary_exceedance()]). The cell comparison is made
#' before any crop attribution and the overshoot is not capped at the actual
#' pressure. With `negative_critical = "keep"`, a cell whose critical surplus
#' is negative exceeds even at zero actual surplus, its overshoot is larger
#' than its actual surplus, and its `within_boundary_n_t` is negative; with
#' `"clamp"` that cell's allowance is zero instead. A crop whose own surplus
#' is negative inside an exceeding cell receives a negative exceedance share,
#' so it falls on the `"Within_boundary"` side unless positive shares from
#' other cells of the same country outweigh it.
#'
#' @param exceedance A [build_n_boundary_exceedance()] output at
#'   `resolution = "country"`, keyed by `year`, `polity_code` (or legacy
#'   `area_code`), `item_cbs_code` with the mass terms `exceedance_n_t`,
#'   `within_boundary_n_t`, `actual_n_t`.
#' @param nourishment A [normalize_nourishment()] output carrying `year`,
#'   `polity_code` (or legacy `area_code`) and the `nourish` class (`"Under"` /
#'   `"Adequate"` / `"Over"`), one row per country-year.
#' @param level_col The unquoted name for the classification column. Defaults to
#'   `sjos_class`.
#' @return A tibble keyed by `year`, `polity_code`, `item_cbs_code` with the
#'   mass terms `exceedance_n_t`, `within_boundary_n_t`, `actual_n_t`, the
#'   joined `nourish` class, the `boundary_side` and the classification column
#'   (a factor over `sjos_levels$level`, named by `level_col`).
#' @export
#' @examples
#' classify_sjos_n(
#'   exceedance = tibble::tribble(
#'     ~year,
#'     ~polity_code,
#'     ~item_cbs_code,
#'     ~exceedance_n_t,
#'     ~within_boundary_n_t,
#'     ~actual_n_t,
#'     2010L, "AUS-1901-2025", 2511L, 5, 3, 8,
#'     2010L, "AUS-1901-2025", 2513L, 0, 4, 4
#'   ),
#'   nourishment = tibble::tribble(
#'     ~year, ~polity_code, ~nourish,
#'     2010L, "AUS-1901-2025", "Over"
#'   )
#' )
classify_sjos_n <- function(exceedance, nourishment, level_col = sjos_class) {
  level_sym <- rlang::ensym(level_col)
  .sjos_n_check_level_col(level_sym)
  exc_tbl <- .sjos_n_as_tibble(exceedance, "exceedance")
  nour_tbl <- .sjos_n_as_tibble(nourishment, "nourishment")
  .check_columns(
    exc_tbl,
    c(
      "year",
      "item_cbs_code",
      "exceedance_n_t",
      "within_boundary_n_t",
      "actual_n_t"
    ),
    "exceedance"
  )
  .check_columns(nour_tbl, c("year", "nourish"), "nourishment")
  .sjos_n_check_mass(exc_tbl)
  exc <- .nb_enter_polity(exc_tbl)
  nour <- .nb_enter_polity(nour_tbl, legacy = FALSE)
  out <- exc$data |>
    .sjos_n_boundary_side() |>
    .sjos_n_join_nourish(nour$data) |>
    dplyr::mutate(
      !!level_sym := factor(
        paste(.data$boundary_side, .data$nourish),
        levels = whep::sjos_levels$level
      )
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "exceedance_n_t",
      "within_boundary_n_t",
      "actual_n_t",
      "nourish",
      "boundary_side",
      !!level_sym
    ) |>
    .nb_exit_polity(exc)
  whep_carry_access(out, exceedance, nourishment)
}

# ---- Private helpers -------------------------------------------------------

.sjos_n_as_tibble <- function(x, arg) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_sjos_class_input_error"
    )
  }
  out <- if (data.table::is.data.table(x)) {
    tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
  } else if (dplyr::is_grouped_df(x)) {
    dplyr::ungroup(x)
  } else {
    x
  }
  whep_carry_access(out, x)
}

.sjos_n_check_level_col <- function(level_sym) {
  reserved <- c(
    "year",
    "polity_code",
    "area_code",
    "item_cbs_code",
    "exceedance_n_t",
    "within_boundary_n_t",
    "actual_n_t",
    "nourish",
    "boundary_side"
  )
  nm <- rlang::as_string(level_sym)
  if (nm %in% reserved) {
    cli::cli_abort(
      "{.arg level_col} ({.field {nm}}) collides with a fixed output column.",
      class = "whep_sjos_class_input_error"
    )
  }
  invisible(level_sym)
}

.sjos_n_check_mass <- function(exceedance) {
  mass_cols <- c("exceedance_n_t", "within_boundary_n_t", "actual_n_t")
  for (col in mass_cols) {
    v <- exceedance[[col]]
    ok <- is.numeric(v) || (is.logical(v) && all(is.na(v)))
    if (!ok) {
      cli::cli_abort(
        "{.field exceedance${col}} must be numeric.",
        class = "whep_sjos_class_input_error"
      )
    }
  }
  invisible(exceedance)
}

# Boundary side per crop: "Exceedance" when the crop's exceedance mass is
# positive and "Within_boundary" when a complete, known decomposition has no
# exceedance. Missing or non-finite boundary evidence remains missing; it is
# never converted into a valid safe classification.
.sjos_n_boundary_side <- function(exceedance) {
  dplyr::mutate(
    exceedance,
    boundary_side = dplyr::case_when(
      !is.finite(.data$exceedance_n_t) |
        !is.finite(.data$within_boundary_n_t) |
        !is.finite(.data$actual_n_t) ~ NA_character_,
      .data$exceedance_n_t > 0 ~ "Exceedance",
      .default = "Within_boundary"
    )
  )
}

# Broadcast the country-year nourishment class to each crop, joining the single
# nourish class per (year, polity_code) onto every crop row.
.sjos_n_join_nourish <- function(x, nourishment) {
  nour_in <- if (dplyr::is_grouped_df(nourishment)) {
    dplyr::ungroup(nourishment)
  } else {
    nourishment
  }
  nourish <- nour_in |>
    dplyr::filter(!is.na(.data$year) & !is.na(.data$polity_code)) |>
    dplyr::distinct(.data$year, .data$polity_code, .data$nourish)
  if (dplyr::n_distinct(nourish$year, nourish$polity_code) < nrow(nourish)) {
    cli::cli_abort(
      "{.arg nourishment} must have a single {.field nourish} value per
       {.field year} and {.field polity_code}.",
      class = "whep_sjos_duplicate_nourishment"
    )
  }
  x_clean <- dplyr::select(x, -dplyr::any_of("nourish"))
  out <- dplyr::left_join(
    x_clean,
    nourish,
    by = c("year", "polity_code"),
    na_matches = "never",
    relationship = "many-to-one"
  )
  whep_carry_access(out, x, nourishment)
}
