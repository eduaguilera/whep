# Population protein requirement for the SJOS-N nourishment ("just") axis.
#
# The axis compares a national per-capita protein supply against a floor. That
# floor has to be a POPULATION requirement, and WHO/FAO/UNU TRS 935 is explicit
# that an individual safe intake level cannot serve as one:
#
#   p.41  "reference intake or safe intake levels defined as above for
#          individuals have been incorrectly applied to populations."
#   p.241 "For a population, a safe population intake cannot be defined as a
#          simple function of the mean requirement."
#
# So this function returns the population-weighted AVERAGE requirement, which is
# the anchor the report names ("the practically useful measure is the average
# requirement ... 0.66 g protein/kg per day", p.41). The margin that turns an
# average requirement into a supply threshold is applied downstream, once, over
# the convolution of requirement and intake variability -- not here.
#
# Using a flat adult value instead is not neutral: children need far less
# protein in absolute terms (17.1 g/day at ages 4-6 against 46 g/day for a 55 kg
# adult), so a flat floor overstates the requirement of every population and
# overstates it most in the youngest, which are also the poorest.

#' Build the population protein requirement.
#'
#' @description
#' Weights the WHO/FAO/UNU TRS 935 per-class protein requirements by a
#' population's age and sex structure, giving the mean requirement of an average
#' member of that population in grams of protein per day.
#'
#' The default `requirement = "average"` uses the class AVERAGE (median)
#' requirement, which is the anchor TRS 935 names for population use. The
#' alternative `"safe"` uses the class safe level, the 97.5th percentile of the
#' individual requirement distribution; it is offered for continuity with
#' analyses built on the safe level, but TRS 935 calls that application to
#' populations incorrect, and it double-counts the requirement margin whenever a
#' dispersion allowance is also applied downstream.
#'
#' Population rows are supplied as age groups. Each group is expanded to the
#' single years of age it spans, which are assumed uniformly distributed within
#' the group; on UN WPP 2024 data the difference between five-year groups and
#' single-year data is at most 0.105 g/cap/day (0.3%).
#'
#' It also returns the population's **amino acid scoring pattern**, weighted
#' from TRS 935 Table 50 by the same age structure. Requirement and protein
#' quality are both age-dependent, so a downstream quality score must be taken
#' against the pattern this population actually requires, not against an adult
#' pattern; scoring separably costs roughly 1.5% in the youngest populations and
#' 0.4% in the oldest, always in the same direction. Note the two outputs are
#' weighted by **different** quantities: the requirement by headcount, the
#' pattern by headcount times protein requirement, because a pattern is a
#' composition per gram of protein rather than an amount.
#'
#' The age-weighted pattern is WHEP's own construction. It follows from the
#' anchor — TRS 935's requirement is defined against a PDCAAS of 1.0 on its own
#' pattern — but no published study scores a national diet against a
#' demographically weighted pattern, so it should be reported as a WHEP method,
#' not as standard practice.
#'
#' @param data Named list of injected inputs. `population_age` is required:
#'   `year`, `polity_code` (or `reporting_polity_code`, or legacy `area_code`),
#'   `age_start`, `age_span`, `sex` (`"m"` / `"f"`) and `population`.
#'   `protein_requirement` and `protein_scoring_pattern` override the packaged
#'   coefficient tables.
#' @param requirement Which TRS 935 column to weight: `"average"` (default, the
#'   class average requirement) or `"safe"` (the class safe level).
#' @return A tibble keyed by `year`, `polity_code` (or `area_code` for legacy
#'   inputs) with `requirement_g_cap_day`, `population`, `method_requirement`,
#'   the scoring pattern columns `lysine_mg_g`, `saa_mg_g`, `threonine_mg_g`
#'   and `tryptophan_mg_g`, plus the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_protein_requirement(
#'   data = list(
#'     population_age = tibble::tribble(
#'       ~year, ~polity_code,    ~age_start, ~age_span, ~sex, ~population,
#'       2010L, "AUS-1901-2025", 0L,         5L,        "m",  1000,
#'       2010L, "AUS-1901-2025", 0L,         5L,        "f",  1000,
#'       2010L, "AUS-1901-2025", 20L,        5L,        "m",  3000,
#'       2010L, "AUS-1901-2025", 20L,        5L,        "f",  3000
#'     )
#'   )
#' )
build_protein_requirement <- function(
  data = list(),
  requirement = c("average", "safe")
) {
  requirement <- rlang::arg_match(requirement)
  boundary <- .nourish_boundary_enter(
    data$population_age,
    c("year", "age_start", "age_span", "sex", "population"),
    "data$population_age"
  )
  coefs <- data$protein_requirement %||%
    whep::whep_coef_table("protein_requirement")
  pattern <- data$protein_scoring_pattern %||%
    whep::whep_coef_table("protein_scoring_pattern")
  .pr_validate_sex(boundary$data)
  .pr_validate_ages(boundary$data)
  .pr_validate_population(boundary$data)

  by_year <- .pr_requirement_by_year(coefs, requirement) |>
    .pr_attach_pattern(.pr_pattern_by_year(pattern))
  out <- boundary$data |>
    .pr_group_requirement(by_year) |>
    .pr_weight(requirement) |>
    .nourish_boundary_exit(boundary)
  whep_carry_access(out, data$population_age, coefs, pattern)
}

# ---- Private helpers -------------------------------------------------------

# Sex must be the two codes the coefficient table is keyed on. Anything else
# would silently drop rows in the join below, losing population without saying
# so.
.pr_validate_sex <- function(population) {
  bad <- setdiff(unique(population$sex), c("m", "f"))
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "{.arg data$population_age} has unexpected {.field sex} value{?s}
       {.val {bad}}.",
      "i" = "Expected {.val m} and {.val f}."
    ))
  }
}

.pr_validate_ages <- function(population) {
  for (col in c("age_start", "age_span")) {
    vals <- population[[col]]
    if (length(vals) > 0L && (!is.numeric(vals) || any(!is.finite(vals)))) {
      cli::cli_abort(
        "{.arg data$population_age} column {.field {col}} must contain \\
         finite numeric values (no NA/NaN/Inf).",
        class = "whep_pr_invalid_age"
      )
    }
  }
  invisible(NULL)
}

.pr_validate_population <- function(population) {
  pop <- population$population
  if (length(pop) == 0L) {
    return(invisible(NULL))
  }
  if (any(is.infinite(pop))) {
    cli::cli_abort(
      "{.arg data$population_age} column {.field population} must not \\
       contain infinite values.",
      class = "whep_pr_invalid_population"
    )
  }
  if (any(!is.na(pop) & pop < 0)) {
    cli::cli_abort(
      "{.arg data$population_age} column {.field population} must be \\
       non-negative.",
      class = "whep_pr_invalid_population"
    )
  }
  invisible(NULL)
}

# One requirement per single year of age and sex, expanded from the TRS 935
# classes over their integer year-of-age bounds.
#
# Two details the bounds encode. TRS 935 resolves infancy sub-annually, so its
# 1 and 1.5 classes both fall inside year-of-age 1 and are AVERAGED there
# rather than one of them silently winning a de-duplication. And the adult row
# runs to 120 because the report states the adult requirement per kg is the
# same "at all ages" above 18 (p.242 section 14.2), so no age may fall through
# to NA -- a missing year would poison every population group spanning it.
.pr_requirement_by_year <- function(coefs, requirement) {
  column <- if (requirement == "average") {
    "avg_req_g_day"
  } else {
    "safe_req_g_day"
  }
  .check_columns(
    coefs,
    c("year_from", "year_to", "sex", column),
    "data$protein_requirement"
  )
  if (nrow(coefs) == 0L) {
    return(tibble::new_tibble(
      list(
        age = integer(0L),
        sex = character(0L),
        requirement_g_day = numeric(0L)
      ),
      nrow = 0L
    ))
  }
  ages <- Map(seq, coefs$year_from, coefs$year_to)
  lens <- lengths(ages)
  exp_age <- unlist(ages, use.names = FALSE)
  exp_sex <- rep(coefs$sex, lens)
  exp_req <- rep(as.double(coefs[[column]]), lens)
  agg <- data.table::setDT(list(
    age = exp_age,
    sex = exp_sex,
    requirement_g_day = exp_req
  ))[,
    lapply(.SD, mean),
    by = c("age", "sex"),
    .SDcols = "requirement_g_day"
  ]
  tibble::new_tibble(
    list(
      age = agg$age,
      sex = agg$sex,
      requirement_g_day = agg$requirement_g_day
    ),
    nrow = nrow(agg)
  )
}

# The TRS 935 Table 50 scoring pattern per single year of age, in mg amino acid
# per g protein. Sex-invariant: Table 50's age rows apply to both.
.pr_pattern_by_year <- function(pattern) {
  .check_columns(pattern, .pr_pattern_cols(), "data$protein_scoring_pattern")
  aa_cols <- .pr_pattern_amino_acids()
  if (nrow(pattern) == 0L) {
    empty <- list(age = integer(0L))
    for (col in aa_cols) {
      empty[[col]] <- numeric(0L)
    }
    return(tibble::new_tibble(empty, nrow = 0L))
  }
  ages <- Map(seq, pattern$year_from, pattern$year_to)
  lens <- lengths(ages)
  dt_list <- list(age = unlist(ages, use.names = FALSE))
  for (col in aa_cols) {
    dt_list[[col]] <- rep(as.double(pattern[[col]]), lens)
  }
  agg <- data.table::setDT(dt_list)[,
    lapply(.SD, mean),
    by = "age",
    .SDcols = aa_cols
  ]
  out_list <- list(age = agg$age)
  for (col in aa_cols) {
    out_list[[col]] <- agg[[col]]
  }
  tibble::new_tibble(out_list, nrow = nrow(agg))
}

.pr_pattern_amino_acids <- function() {
  c("lysine_mg_g", "saa_mg_g", "threonine_mg_g", "tryptophan_mg_g")
}

.pr_pattern_cols <- function() {
  c("year_from", "year_to", .pr_pattern_amino_acids())
}

.pr_attach_pattern <- function(by_year, pattern_by_year) {
  aa_cols <- .pr_pattern_amino_acids()
  idx <- match(by_year$age, pattern_by_year$age)
  cols <- list(
    age = by_year$age,
    sex = by_year$sex,
    requirement_g_day = by_year$requirement_g_day
  )
  for (col in aa_cols) {
    cols[[col]] <- pattern_by_year[[col]][idx]
  }
  tibble::new_tibble(cols, nrow = nrow(by_year))
}

# Mean requirement over the single years a population age group spans. The
# years inside a group are weighted equally, which is the uniform-distribution
# assumption documented in the roxygen.
#
# The scoring pattern travels with the requirement from here on, because the
# two must be weighted by the same population -- see .pr_weight() for why they
# are weighted by DIFFERENT quantities.
.pr_group_requirement <- function(population, by_year) {
  aa_cols <- .pr_pattern_amino_acids()
  n <- nrow(population)
  if (n == 0L) {
    empty <- list(
      year = population$year[0L],
      polity_code = as.character(population$polity_code[0L]),
      population = numeric(0L),
      requirement_g_day = numeric(0L)
    )
    for (col in aa_cols) {
      empty[[col]] <- numeric(0L)
    }
    return(whep_carry_access(tibble::new_tibble(empty, nrow = 0L), population))
  }

  # Expand each unique (age_start, age_span, sex) band once instead of
  # repeating seq() + unnest() across every country-year row.
  age_start <- population$age_start
  span <- pmax(population$age_span, 1L, na.rm = FALSE)
  sex <- population$sex

  u_as <- unique(age_start)
  u_sp <- unique(span)
  u_sx <- unique(sex)
  n_sp <- length(u_sp)
  n_sx <- length(u_sx)
  use_int <- as.double(length(u_as)) * as.double(n_sp) * as.double(n_sx) <= 2e9
  t_key <- if (use_int) {
    ((match(age_start, u_as) - 1L) * n_sp + (match(span, u_sp) - 1L)) *
      n_sx +
      match(sex, u_sx)
  } else {
    paste(age_start, span, sex, sep = "\r")
  }
  u_tkey <- unique(t_key)
  t_first <- match(u_tkey, t_key)
  t_idx <- match(t_key, u_tkey)

  tu_start <- age_start[t_first]
  tu_span <- span[t_first]
  tu_sex <- sex[t_first]
  ages_list <- Map(\(from, sp) seq(from, from + sp - 1L), tu_start, tu_span)
  lens <- lengths(ages_list)
  exp_tid <- rep(seq_along(u_tkey), lens)
  exp_age <- unlist(ages_list, use.names = FALSE)
  exp_sex <- rep(tu_sex, lens)

  m_idx <- match(
    paste(exp_age, exp_sex, sep = "\r"),
    paste(by_year$age, by_year$sex, sep = "\r")
  )
  exp_req <- by_year$requirement_g_day[m_idx]
  .pr_check_ages_covered(list(age = exp_age, requirement_g_day = exp_req))
  .pr_check_pattern_covered(exp_age, by_year, m_idx, aa_cols)

  grp_pos <- split(seq_along(exp_tid), exp_tid)
  tu_req <- vapply(
    grp_pos,
    \(ix) mean(exp_req[ix]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  cols <- list(
    year = population$year,
    polity_code = population$polity_code,
    population = population$population,
    requirement_g_day = tu_req[t_idx]
  )
  for (col in aa_cols) {
    exp_v <- by_year[[col]][m_idx]
    tu_v <- vapply(
      grp_pos,
      \(ix) mean(exp_v[ix]),
      numeric(1L),
      USE.NAMES = FALSE
    )
    cols[[col]] <- tu_v[t_idx]
  }
  out <- tibble::new_tibble(cols, nrow = n)
  whep_carry_access(out, population)
}

# Every single year of age a population covers must resolve to a requirement.
# An uncovered year would average to NA and take its whole age group with it,
# which surfaces far downstream as a missing country rather than as a coverage
# gap in the coefficient table.
.pr_check_ages_covered <- function(expanded) {
  missing <- sort(unique(expanded$age[is.na(expanded$requirement_g_day)]))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "No protein requirement for
       age{cli::qty(length(missing))}{?s} {.val {missing}}.",
      "i" = "The coefficient table must cover every year of age present in
             {.arg data$population_age}."
    ))
  }
  expanded
}

.pr_check_pattern_covered <- function(exp_age, by_year, m_idx, aa_cols) {
  is_miss <- rep(FALSE, length(exp_age))
  for (col in aa_cols) {
    is_miss <- is_miss | is.na(by_year[[col]][m_idx])
  }
  missing <- sort(unique(exp_age[is_miss]))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "No protein scoring pattern for
         age{cli::qty(length(missing))}{?s} {.val {missing}}.",
        "i" = "The scoring pattern table must cover every year of age present
               in {.arg data$population_age}."
      ),
      class = "whep_pr_uncovered_pattern_age"
    )
  }
  invisible(NULL)
}

# Population-weighted mean requirement, and the population's scoring pattern,
# per country-year.
#
# THE TWO ARE WEIGHTED BY DIFFERENT QUANTITIES, and getting this wrong is
# silent. The requirement is an amount, so it is weighted by HEADCOUNT. The
# pattern is a composition -- milligrams of amino acid per gram of protein --
# so the population's pattern is its total amino acid requirement divided by
# its total protein requirement. That weights each age class by headcount times
# protein requirement, not by headcount.
#
# Weighting the pattern by headcount alone would overstate the influence of
# children, who need MORE lysine per gram of protein and LESS protein. The two
# effects pull in opposite directions, so the error does not announce itself.
.pr_weight <- function(groups, requirement) {
  aa_cols <- .pr_pattern_amino_acids()
  n <- nrow(groups)
  if (n == 0L) {
    empty <- list(
      year = groups$year[0L],
      polity_code = as.character(groups$polity_code[0L]),
      requirement_g_cap_day = numeric(0L)
    )
    for (col in aa_cols) {
      empty[[col]] <- numeric(0L)
    }
    empty$population <- numeric(0L)
    empty$method_requirement <- character(0L)
    return(whep_carry_access(tibble::new_tibble(empty, nrow = 0L), groups))
  }

  pop <- as.double(groups$population)
  req <- as.double(groups$requirement_g_day)
  pw <- pop * req
  pop_zero <- !is.na(pop) & pop == 0
  req_num <- req * pop
  if (any(pop_zero)) {
    req_num[pop_zero] <- 0
  }

  pw_zero <- !is.na(pw) & pw == 0
  dt_list <- list(
    year = groups$year,
    polity_code = groups$polity_code,
    pop = pop,
    pw = pw,
    req_num = req_num
  )
  aa_num_cols <- paste0("num_", aa_cols)
  for (i in seq_along(aa_cols)) {
    v <- as.double(groups[[aa_cols[[i]]]]) * pw
    if (any(pw_zero)) {
      v[pw_zero] <- 0
    }
    dt_list[[aa_num_cols[[i]]]] <- v
  }

  sd_cols <- c("pop", "pw", "req_num", aa_num_cols)
  agg <- data.table::setDT(dt_list)[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = sd_cols
  ]
  n_out <- nrow(agg)
  pos_pop <- !is.na(agg$pop) & agg$pop > 0
  pos_pw <- !is.na(agg$pw) & agg$pw > 0
  req_out <- rep(NA_real_, n_out)
  req_out[pos_pop] <- agg$req_num[pos_pop] / agg$pop[pos_pop]
  out_list <- list(
    year = agg$year,
    polity_code = agg$polity_code,
    requirement_g_cap_day = req_out
  )
  for (i in seq_along(aa_cols)) {
    aa_out <- rep(NA_real_, n_out)
    aa_out[pos_pw] <- agg[[aa_num_cols[[i]]]][pos_pw] / agg$pw[pos_pw]
    out_list[[aa_cols[[i]]]] <- aa_out
  }
  out_list$population <- agg$pop
  out_list$method_requirement <- rep(requirement, n_out)
  out <- tibble::new_tibble(out_list, nrow = n_out)
  whep_carry_access(out, groups)
}
