# Country per-capita anthropogenic reactive-nitrogen axis (SJOS-N Module 3).
# build_n_percapita() aggregates a build_n_inputs() long output to the total
# anthropogenic reactive nitrogen entering each country's agricultural land,
# then divides by population to give the kg N/cap/yr that
# build_n_boundary_percapita() (R/n_boundary_percapita.R) normalizes against
# the world per-capita planetary-nitrogen boundary. This closes the injection
# seam that function's file note flagged: its n_percapita input was previously
# supplied by the caller rather than derived from the N inputs.
#
# Framing. "synthetic_bnf" (default, the Campbell / Global framing) scales
# synthetic fertiliser to total agricultural reactive N with the packaged
# `syn_tot_agri_ratio`, then adds biological nitrogen fixation. Recycled or
# internal terms (manure, atmospheric deposition, human-population N,
# soil-organic-matter mineralization) are excluded because they are not new
# fixation of reactive nitrogen. Other framings (e.g. adding atmospheric
# deposition or manure) can be added as further `framing` choices; each maps
# to its own set of fert_type terms.
#
# Units. n_input_t is tonnes N; multiplying by 1000 converts to kg N, and
# dividing by population (absolute persons) gives kg N/cap/yr.

#' Build country per-capita anthropogenic reactive nitrogen.
#'
#' @description
#' Aggregates a [build_n_inputs()] long-format nitrogen-input tibble to the
#' total anthropogenic reactive nitrogen entering each country's agricultural
#' land and divides by population, giving the per-capita reactive nitrogen
#' (kg N/cap/yr) that [build_n_boundary_percapita()] consumes as its
#' `n_percapita` input. The default `"synthetic_bnf"` framing (the Campbell /
#' Global framing) sums the synthetic-fertiliser and biological-nitrogen-
#' fixation input terms using `synthetic * syn_tot_agri_ratio + BNF`, the
#' locked Campbell / Global framing; recycled or internal terms (manure,
#' deposition, human, soil-organic-matter mineralization) are excluded. Any
#' finer grid key (`lon`, `lat`, `item_cbs_code`) is aggregated away to the
#' country total, and country-years without a matching population row are
#' dropped -- in a warning naming those areas and the share of anthropogenic
#' nitrogen that leaves with them, since an area with no denominator is absent
#' from the output rather than wrong in it (#543);
#' `options(whep.warn_missing_population = FALSE)` silences it. The chosen
#' framing is stamped on every row.
#'
#' @param n_inputs A [build_n_inputs()] long-format output with `fert_type`,
#'   `n_input_t` and the `year`, `polity_code` (or legacy `area_code`) keys
#'   (finer grid keys such as `lon`/`lat`/`item_cbs_code` are summed away).
#' @param population A tibble keyed by `year`, `polity_code` (or legacy
#'   `area_code`) with `population` (absolute persons). Defaults to `NULL`,
#'   which reads [read_population()] at its own default composition over the
#'   years of `n_inputs`; supply a table to use any other source (for instance
#'   `read_population(population_source = "pin")`).
#' @param framing How the total anthropogenic reactive nitrogen is defined.
#'   `"synthetic_bnf"` (default) scales the `"synthetic"` term by
#'   `syn_tot_agri_ratio` and adds the `"bnf"` term; other framings can be added.
#' @param params Boundary parameters, defaulting to [n_boundary_params], used
#'   here for `syn_tot_agri_ratio`.
#' @param example If `TRUE`, return a small fixture instead of computing from
#'   `n_inputs`/`population`. Defaults to `FALSE`.
#' @return A tibble keyed by `year`, `polity_code` with `n_percapita_kg`, the
#'   country total anthropogenic reactive nitrogen per capita (kg N/cap/yr),
#'   `framing`, the anthropogenic definition it was computed under, and
#'   `method_population`, `"read_population"` when the denominator was read by
#'   default or `"supplied"` when the caller passed it, plus the polity columns
#'   below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_n_percapita(example = TRUE)
build_n_percapita <- function(
  n_inputs,
  population = NULL,
  framing = c("synthetic_bnf"),
  params = NULL,
  example = FALSE
) {
  if (!rlang::is_bool(example)) {
    cli::cli_abort(
      "{.arg example} must be a single logical value (`TRUE` or `FALSE`).",
      class = "whep_n_percapita_invalid_input"
    )
  }
  if (example) {
    return(.example_n_percapita())
  }
  framing <- rlang::arg_match(framing)
  params_in <- params
  params <- params %||% whep::n_boundary_params
  n_inputs_in <- n_inputs
  n_inputs <- .npc_as_tibble(n_inputs, "n_inputs")
  .check_columns(
    n_inputs,
    c("year", "fert_type", "n_input_t"),
    "n_inputs"
  )
  if (!is.numeric(n_inputs$n_input_t)) {
    cli::cli_abort(
      "{.field n_input_t} in {.arg n_inputs} must be numeric.",
      class = "whep_n_percapita_invalid_input"
    )
  }
  inp <- .nb_enter_polity(n_inputs)
  anth <- .n_percapita_anthropogenic(inp$data, framing, params)
  method_population <- if (is.null(population)) {
    "read_population"
  } else {
    "supplied"
  }
  pop_in <- population
  if (is.null(population)) {
    yrs <- sort(unique(anth$year[!is.na(anth$year)]))
    population <- if (length(yrs) == 0L) {
      .npc_empty_pop(anth$year)
    } else {
      read_population(years = yrs)
    }
    pop_in <- population
  }
  population <- .npc_as_tibble(population, "population")
  .check_columns(population, c("year", "population"), "population")
  pop <- .nb_enter_polity(population, legacy = FALSE)
  out <- anth |>
    .n_percapita_per_capita(pop$data) |>
    dplyr::mutate(
      framing = !!framing,
      method_population = !!method_population
    )
  out <- if (inp$legacy) {
    .nb_exit_polity(out, inp) |> .add_reporting_polity_columns()
  } else {
    .attach_polity_label_meta(out)
  }
  out <- .npc_as_tibble(out)
  whep_carry_access(out, n_inputs_in, pop_in, params_in)
}

# ---- Private helpers -------------------------------------------------------

# Normalize tabular inputs: ungroup grouped_df, detach data.table without
# mutating caller or leaking .internal.selfref, and preserve restricted access.
.npc_as_tibble <- function(x, arg = "x") {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_n_percapita_invalid_input"
    )
  }
  clean <- if (data.table::is.data.table(x)) {
    cp <- data.table::copy(x)
    tibble::new_tibble(.subset(cp, seq_along(cp)), nrow = nrow(cp))
  } else {
    out <- dplyr::ungroup(x)
    tibble::new_tibble(.subset(out, seq_along(out)), nrow = nrow(out))
  }
  whep_carry_access(clean, x)
}

.npc_empty_pop <- function(year_proto) {
  tibble::tibble(
    year = year_proto[0L],
    polity_code = character(),
    population = numeric()
  )
}

# The fert_type terms that make up the anthropogenic reactive-nitrogen total
# for a framing. "synthetic_bnf" is synthetic fertiliser plus biological
# fixation (the Campbell / Global new-reactive-N proxy).
.n_percapita_fert_types <- function(framing) {
  switch(
    framing,
    synthetic_bnf = c("synthetic", "bnf")
  )
}

# Sum the framing's fert_type terms to the country total anthropogenic reactive
# nitrogen (tonnes N) per (year, polity_code), collapsing any finer grid key.
.n_percapita_anthropogenic <- function(n_inputs, framing, params) {
  n_inputs_in <- n_inputs
  n_inputs <- .npc_as_tibble(n_inputs, "n_inputs")
  entered <- .nb_enter_polity(n_inputs)
  fert_types <- .n_percapita_fert_types(framing)
  filtered <- dplyr::filter(entered$data, .data$fert_type %in% fert_types)
  if (
    !is.numeric(filtered$n_input_t) ||
      any(is.nan(filtered$n_input_t) | is.infinite(filtered$n_input_t))
  ) {
    cli::cli_abort(
      "{.field n_input_t} must be numeric with no NaN or infinite values.",
      class = "whep_n_percapita_invalid_input"
    )
  }
  totals <- filtered |>
    dplyr::summarise(
      n_input_t = .sum_if_any(.data$n_input_t),
      .by = c("year", "polity_code", "fert_type")
    ) |>
    tidyr::pivot_wider(
      names_from = "fert_type",
      values_from = "n_input_t",
      values_fill = 0
    )
  for (term in fert_types) {
    if (!rlang::has_name(totals, term)) {
      totals[[term]] <- rep(0, nrow(totals))
    }
  }
  ratio <- .n_boundary_param(params, "syn_tot_agri_ratio")
  out <- dplyr::transmute(
    totals,
    year = .data$year,
    polity_code = .data$polity_code,
    anthropogenic_n_t = .data$synthetic * ratio + .data$bnf
  ) |>
    .nb_exit_polity(entered) |>
    .npc_as_tibble()
  whep_carry_access(out, n_inputs_in, params)
}

# Divide the country total (converted tonnes N -> kg N) by population to give
# kg N/cap/yr. The inner join drops country-years lacking a population row (no
# per-capita denominator), matching build_n_boundary_percapita()'s own join --
# and names them, because dropping them silently is what made an incomplete
# denominator invisible (#543).
.n_percapita_per_capita <- function(anthropogenic, population) {
  anth_raw <- anthropogenic
  pop_raw <- population
  anthropogenic <- .npc_as_tibble(anthropogenic, "anthropogenic")
  population <- .npc_as_tibble(population, "population")
  anth_in <- .nb_enter_polity(anthropogenic)
  pop_in <- .nb_enter_polity(population, legacy = FALSE)
  pop_vals <- pop_in$data$population
  if (!is.numeric(pop_vals) || any(!is.finite(pop_vals) | pop_vals <= 0)) {
    cli::cli_abort(
      "{.arg population} must contain finite, strictly positive denominators."
    )
  }
  if (anyDuplicated(pop_in$data[c("year", "polity_code")]) > 0L) {
    cli::cli_abort(
      "{.arg population} must have unique {.field year} and {.field polity_code}
       rows.",
      class = "whep_n_percapita_duplicate_population"
    )
  }
  .warn_missing_population(
    anth_in$data,
    pop_in$data,
    "anthropogenic_n_t",
    "anthropogenic nitrogen"
  )
  out <- anth_in$data |>
    dplyr::inner_join(
      dplyr::select(pop_in$data, "year", "polity_code", "population"),
      by = c("year", "polity_code"),
      na_matches = "never"
    ) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      n_percapita_kg = .data$anthropogenic_n_t *
        .kg_per_tonne() /
        .data$population
    )
  # Synthetic fertiliser and BNF are both non-negative masses, so a negative
  # per-capita total can only come from a defective input. Reported, not
  # clipped (#378).
  .warn_out_of_bounds(out$n_percapita_kg, "n_percapita_kg", lower = 0)
  out <- .nb_exit_polity(out, anth_in) |>
    .npc_as_tibble()
  whep_carry_access(out, anth_raw, pop_raw)
}

# Toy fixture for a runnable example: two countries' per-capita reactive N,
# carrying the same framing stamp the computed path emits.
.example_n_percapita <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~n_percapita_kg, ~framing,        ~method_population,
    2000L, "AUS-1901-2025", 8.5,             "synthetic_bnf", "supplied",
    2000L, "BWA-1966-2025", 22,              "synthetic_bnf", "supplied"
  ) |>
    .add_reporting_polity_columns()
}
