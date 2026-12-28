# Aggregate amino acid scoring for the SJOS-N nourishment band -- tier 2 of the
# protein-quality ladder.
#
# THE AGGREGATION IS FAO'S, AND IT IS NOT THE OBVIOUS ONE. Averaging per-item
# PDCAAS values is forbidden in words, twice: TRS 935 p.99 "amino acid score is
# calculated for the diet from the overall amino acid profile of the dietary
# amino acid mixture without identifying the score of component proteins ...
# the amino acid score for food mixtures should be calculated from the weighted
# average digestible amino acid content", and FNP 92 p.17 repeats it. FNP 51
# p.37 gives the reason: "the score of a mixture cannot always be calculated
# with certainty from a knowledge of the individual scores of the components.
# Because of the complementary potential between proteins".
#
# The asymmetry that makes this work, and that makes the shortcut wrong:
#
#   - Digestibility IS a protein-weighted mean (TRS 935 Table 6 computes it as
#     "sum of digestible protein/total protein").
#   - The per-amino-acid ratios A_i/ref_i ARE additive over digestible protein.
#   - The min() is NOT. Because min is concave, a weighted mean of per-item
#     scores is a rigorous LOWER bound on diet quality, so it is a rigorous
#     UPPER bound on the floor -- it would understate deficiency.
#
# The weights are DIGESTIBLE protein, not crude: "on the principle that
# digestibility is first limiting, the composition and amino acid score of the
# absorbed available amino acids will reflect the relative digestibility of the
# individual food protein constituents" (TRS 935 p.99). The FNP 92 form weights
# by crude protein and divides by total rather than digestible protein; the
# intermediate profiles differ (44.34 against 44.14 mg/g on Table 6) and the
# final score does not. This implements the TRS 935 form.
#
# TRUNCATION IS MANDATORY FOR A MIXED DIET and the two standards truncate
# DIFFERENT quantities:
#
#   TRS 935  truncate the amino acid SCORE at 1, then multiply by digestibility
#            -> ceiling is the diet's digestibility, 0.80-0.96
#   FNP 92   truncate the DIAAS itself at 100%
#            -> ceiling is 1.0
#
# For a diet at AAS 1.4 and D 0.85 the first gives 0.85 and the second 1.00, an
# 18% difference in the floor, and it bites on exactly the animal-rich diets
# that truncate. WHEP uses the TRS 935 convention because that is the anchor:
# the 0.83 g/kg safe level is issued "for proteins with a protein
# digestibility-corrected amino acid score value of 1.0" (s14.2), and a PDCAAS
# of 1.0 requires D = 1.0, so under the report's own construction every real
# diet pays at least 1/D. Never mix the two ceilings within one series.

#' Score a diet's protein against the age-weighted requirement pattern.
#'
#' @description
#' Computes the aggregate protein digestibility-corrected amino acid score
#' (PDCAAS) of a diet, per country and year, following the worked example in
#' WHO/FAO/UNU TRS 935 Table 6 (printed p.100). This is **tier 2** of the
#' protein-quality ladder and the standard the ladder targets;
#' [build_protein_quality()] is the tier 1b lower bound that ships when no amino
#' acid composition is available.
#'
#' Given per-item protein supply `P_j`, digestibility `d_j` and amino acid
#' content `aa_ij` in mg per g protein:
#'
#' \deqn{P^d_j = P_j d_j \qquad D = \sum_j P^d_j / \sum_j P_j}
#' \deqn{A_i = \sum_j P^d_j \, aa_{ij} / \sum_j P^d_j \qquad
#'   \mathrm{AAS} = \min_i (A_i / \mathrm{ref}_i)}
#' \deqn{q = \min(1, \mathrm{AAS}) \cdot D}
#'
#' The amino acid profile is weighted by **digestible** protein, not crude, and
#' the score is truncated **before** multiplying by digestibility, which is the
#' TRS 935 convention rather than FNP 92's. Both choices are load-bearing and
#' are explained at the top of the source file.
#'
#' **Averaging per-item scores is not an approximation of this, it is a
#' different and biased quantity.** FAO forbids it twice in words, and because
#' `min()` is concave the average of item scores is a rigorous lower bound on
#' diet quality and so a rigorous upper bound on the floor.
#'
#' Four amino acids are enough for most diets — TRS 935 p.99: "in calculating
#' scores it is usually only necessary to use a pattern based on these four
#' amino acids" (lysine, sulfur amino acids, threonine, tryptophan) — and are
#' what both FAO worked examples use. Supplying more is supported: every amino
#' acid present in both `amino_acids` and `pattern` is scored.
#'
#' @param data Named list of injected inputs. `protein_supply` (`year`,
#'   `polity_code`, `item_cbs_code`, `protein_t`; legacy `area_code` is resolved
#'   at Boundary 1 via `.ensure_polity_key()`), `amino_acids`
#'   (`item_cbs_code`, `amino_acid`, `mg_per_g_protein`) and `digestibility`
#'   (`item_cbs_code`, `digestibility`) are required; `pattern` (`amino_acid`,
#'   `mg_per_g_protein`) overrides the packaged adult reference pattern.
#' @return A tibble keyed by `year`, `polity_code` with `quality`,
#'   `amino_acid_score`, `digestibility`, `limiting_amino_acid`,
#'   `protein_scored_share` and `method_quality`, plus the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' # TRS 935 Table 6: wheat, chickpea and milk powder against the adult pattern.
#' build_protein_score(
#'   data = list(
#'     protein_supply = tibble::tribble(
#'       ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
#'       2010L, "AUS-1901-2025", 1L,             52.0,
#'       2010L, "AUS-1901-2025", 2L,             22.0,
#'       2010L, "AUS-1901-2025", 3L,             11.9
#'     ),
#'     digestibility = tibble::tribble(
#'       ~item_cbs_code, ~digestibility,
#'       1L,             0.85,
#'       2L,             0.80,
#'       3L,             0.95
#'     ),
#'     amino_acids = tibble::tribble(
#'       ~item_cbs_code, ~amino_acid, ~mg_per_g_protein,
#'       1L,             "lysine",    25,
#'       2L,             "lysine",    70,
#'       3L,             "lysine",    80
#'     ),
#'     pattern = tibble::tribble(
#'       ~amino_acid, ~mg_per_g_protein,
#'       "lysine",    45
#'     )
#'   )
#' )
build_protein_score <- function(data = list()) {
  norm <- .food_norm_polity(
    data$protein_supply,
    c("year", "item_cbs_code", "protein_t"),
    "data$protein_supply"
  )
  digestibility <- data$digestibility
  .check_columns(
    digestibility,
    c("item_cbs_code", "digestibility"),
    "data$digestibility"
  )
  amino_acids <- data$amino_acids
  .check_columns(
    amino_acids,
    c("item_cbs_code", "amino_acid", "mg_per_g_protein"),
    "data$amino_acids"
  )
  pattern <- .ps_pattern_long(data$pattern)

  out <- .ps_score_combined(norm$df, digestibility, amino_acids, pattern)
  if (is.null(out)) {
    digestible <- .ps_digestible(norm$df, digestibility)
    out <- digestible |>
      .ps_profile(amino_acids) |>
      .ps_score(pattern) |>
      dplyr::inner_join(
        .ps_digestibility(digestible),
        by = c("year", "polity_code")
      ) |>
      dplyr::mutate(
        quality = pmin(1, .data$amino_acid_score) * .data$digestibility,
        method_quality = "amino_acid_score"
      )
  }
  out <- out |>
    .food_attach_legacy_area(norm$area_map) |>
    .add_reporting_polity_columns()
  whep_carry_access(
    out,
    data$protein_supply,
    digestibility,
    amino_acids,
    data$pattern
  )
}

# ---- Private helpers -------------------------------------------------------

# Single-pass fast path combining equations (1)-(5) without expanding the
# item-level supply across amino acids. Returns NULL to fall back when any
# lookup table has duplicate keys or amino acids cover different item sets.
.ps_score_combined <- function(supply, digestibility, amino_acids, pattern) {
  if (
    anyDuplicated(digestibility$item_cbs_code) != 0L ||
      anyDuplicated(pattern$amino_acid) != 0L ||
      anyNA(amino_acids$amino_acid) ||
      anyNA(pattern$amino_acid)
  ) {
    return(NULL)
  }
  aa_keep <- amino_acids$amino_acid %in% pattern$amino_acid
  if (nrow(supply) == 0L || !any(aa_keep)) {
    return(tibble::new_tibble(
      list(
        year = supply$year[0L],
        polity_code = as.character(supply$polity_code[0L]),
        amino_acid_score = numeric(0L),
        limiting_amino_acid = character(0L),
        digestibility = numeric(0L),
        protein_scored_share = numeric(0L),
        quality = numeric(0L),
        method_quality = character(0L)
      ),
      nrow = 0L
    ))
  }
  aa_ic <- amino_acids$item_cbs_code[aa_keep]
  aa_nm <- amino_acids$amino_acid[aa_keep]
  aa_mg <- amino_acids$mg_per_g_protein[aa_keep]
  if (anyDuplicated(paste(aa_ic, aa_nm, sep = "\r")) != 0L) {
    return(NULL)
  }
  u_aa <- unique(aa_nm)
  u_aa <- u_aa[vctrs::vec_order(u_aa)]
  k_aa <- length(u_aa)
  if (k_aa > 25L) {
    return(NULL)
  }

  u_items <- unique(supply$item_cbs_code)
  n_items <- length(u_items)
  has_mat <- matrix(FALSE, nrow = n_items, ncol = k_aa)
  mg_mat <- matrix(NA_real_, nrow = n_items, ncol = k_aa)
  for (k in seq_len(k_aa)) {
    sel <- aa_nm == u_aa[[k]]
    m_i <- match(u_items, aa_ic[sel])
    ok_i <- !is.na(m_i)
    has_mat[ok_i, k] <- TRUE
    mg_mat[ok_i, k] <- aa_mg[sel][m_i[ok_i]]
  }
  base_has <- has_mat[, 1L]
  for (k in seq_len(k_aa)) {
    if (!identical(has_mat[, k], base_has)) {
      return(NULL)
    }
  }

  item_idx <- match(supply$item_cbs_code, u_items)
  u_dig <- digestibility$digestibility[match(
    u_items,
    digestibility$item_cbs_code
  )]
  dig_val <- u_dig[item_idx]
  prot <- supply$protein_t
  if (!is.double(prot)) {
    prot <- as.double(prot)
  }
  dig_t <- prot * dig_val
  has_aa <- base_has[item_idx]

  n <- length(prot)
  has_p <- !is.na(prot)
  p_tot <- numeric(n)
  p_tot[has_p] <- prot[has_p]

  keep_sc <- has_p & !is.na(dig_val)
  p_scored <- numeric(n)
  p_scored[keep_sc] <- prot[keep_sc]

  has_d <- !is.na(dig_t)
  p_dig <- numeric(n)
  p_dig[has_d] <- dig_t[has_d]

  d_aa <- numeric(n)
  keep_daa <- has_aa & has_d
  d_aa[keep_daa] <- dig_t[keep_daa]
  cnt_aa <- numeric(n)
  cnt_aa[has_aa] <- 1

  dt_list <- list(
    year = supply$year,
    polity_code = supply$polity_code,
    p_tot = p_tot,
    p_scored = p_scored,
    p_dig = p_dig,
    d_aa = d_aa,
    cnt_aa = cnt_aa
  )
  aa_cols <- paste0("aa_", seq_len(k_aa))
  kd_idx <- which(keep_daa)
  dig_kd <- dig_t[kd_idx]
  item_kd <- item_idx[kd_idx]
  for (k in seq_len(k_aa)) {
    col_v <- numeric(n)
    if (length(kd_idx) > 0L) {
      prod_v <- dig_kd * mg_mat[item_kd, k]
      ok_v <- !is.na(prod_v)
      if (any(ok_v)) {
        col_v[kd_idx[ok_v]] <- prod_v[ok_v]
      }
    }
    dt_list[[aa_cols[[k]]]] <- col_v
  }

  sd_cols <- c("p_tot", "p_scored", "p_dig", "d_aa", "cnt_aa", aa_cols)
  agg <- data.table::setDT(dt_list)[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = sd_cols
  ]
  keep_g <- which(agg$cnt_aa > 0)
  if (length(keep_g) == 0L) {
    return(tibble::new_tibble(
      list(
        year = supply$year[0L],
        polity_code = as.character(supply$polity_code[0L]),
        amino_acid_score = numeric(0L),
        limiting_amino_acid = character(0L),
        digestibility = numeric(0L),
        protein_scored_share = numeric(0L),
        quality = numeric(0L),
        method_quality = character(0L)
      ),
      nrow = 0L
    ))
  }

  # Match inner_join group appearance order when unmatched items precede
  # matched items for a polity-year. Use typed vctrs matching so NA_character_
  # and literal "NA" polities never collide.
  if (!all(has_aa)) {
    m_rows <- which(has_aa)
    u_m <- vctrs::vec_unique(tibble::new_tibble(
      list(
        year = supply$year[m_rows],
        polity_code = supply$polity_code[m_rows]
      ),
      nrow = length(m_rows)
    ))
    ord_g <- vctrs::vec_match(
      u_m,
      tibble::new_tibble(
        list(
          year = agg$year[keep_g],
          polity_code = agg$polity_code[keep_g]
        ),
        nrow = length(keep_g)
      )
    )
    keep_g <- keep_g[ord_g]
  }

  n_g <- length(keep_g)
  ref_v <- pattern$mg_per_g_protein[match(u_aa, pattern$amino_acid)]
  d_sum <- agg$d_aa[keep_g]
  pos_d <- !is.na(d_sum) & d_sum > 0
  best_val <- rep(NA_real_, n_g)
  best_k <- rep(NA_integer_, n_g)
  has_best <- rep(FALSE, n_g)
  for (k in seq_len(k_aa)) {
    r_k <- rep(NA_real_, n_g)
    if (any(pos_d)) {
      r_k[pos_d] <- (agg[[aa_cols[[k]]]][keep_g][pos_d] / d_sum[pos_d]) /
        ref_v[[k]]
    }
    better <- !is.na(r_k) & (!has_best | r_k < best_val)
    if (any(better)) {
      best_val[better] <- r_k[better]
      best_k[better] <- k
      has_best[better] <- TRUE
    }
  }

  tot_g <- agg$p_tot[keep_g]
  sc_g <- agg$p_scored[keep_g]
  dig_g <- rep(NA_real_, n_g)
  pos_sc <- !is.na(sc_g) & sc_g > 0
  dig_g[pos_sc] <- agg$p_dig[keep_g][pos_sc] / sc_g[pos_sc]
  sh_g <- rep(NA_real_, n_g)
  pos_tot <- !is.na(tot_g) & tot_g > 0
  sh_g[pos_tot] <- sc_g[pos_tot] / tot_g[pos_tot]

  tibble::new_tibble(
    list(
      year = agg$year[keep_g],
      polity_code = agg$polity_code[keep_g],
      amino_acid_score = best_val,
      limiting_amino_acid = u_aa[best_k],
      digestibility = dig_g,
      protein_scored_share = sh_g,
      quality = pmin(1, best_val) * dig_g,
      method_quality = rep("amino_acid_score", n_g)
    ),
    nrow = n_g
  )
}

# The reference pattern in either shape. WHEP carries it wide -- one column per
# amino acid -- because that is how TRS 935 Table 50 prints it and how
# build_protein_requirement() emits the age-weighted version. Scoring wants it
# long. Accepting both means a build_protein_requirement() output passes
# straight through without the caller reshaping.
#
# The default is the ADULT row, and using it on a young population understates
# the correction: the infant pattern demands 57 mg lysine per g protein against
# the adult's 45, so the same diet scores 0.67 against 0.84 on TRS 935's own
# example. Pass the age-weighted pattern for a population.
.ps_pattern_long <- function(pattern) {
  if (is.null(pattern)) {
    pattern <- whep::whep_coef_table("protein_scoring_pattern") |>
      dplyr::filter(.data$age_class == "19+")
  }
  if (all(rlang::has_name(pattern, c("amino_acid", "mg_per_g_protein")))) {
    return(dplyr::select(pattern, "amino_acid", "mg_per_g_protein"))
  }
  wide <- c(
    lysine = "lysine_mg_g",
    saa = "saa_mg_g",
    threonine = "threonine_mg_g",
    tryptophan = "tryptophan_mg_g"
  )
  if (!all(rlang::has_name(pattern, unname(wide)))) {
    cli::cli_abort(c(
      "{.field data$pattern} must carry the reference pattern.",
      i = "Either {.field amino_acid}/{.field mg_per_g_protein}, or the wide
           columns {.field {unname(wide)}}."
    ))
  }
  if (nrow(pattern) != 1L) {
    cli::cli_abort(
      "A wide {.field data$pattern} must be one row, not {nrow(pattern)}."
    )
  }
  tibble::tibble(
    amino_acid = names(wide),
    mg_per_g_protein = vapply(
      unname(wide),
      function(col) as.numeric(pattern[[col]][1L]),
      numeric(1L),
      USE.NAMES = FALSE
    )
  )
}

# Digestible protein per item, equation (1). Items with no digestibility are
# excluded from BOTH the profile and the digestibility, rather than defaulting
# to either, and their share is reported.
.ps_digestible <- function(supply, digestibility) {
  keyed <- .ensure_polity_key(supply)
  if (anyDuplicated(digestibility$item_cbs_code) == 0L) {
    if (data.table::is.data.table(keyed)) {
      keyed <- data.table::copy(keyed)
    }
    cols <- as.list(keyed)
    u_items <- unique(cols$item_cbs_code)
    u_dig <- digestibility$digestibility[match(
      u_items,
      digestibility$item_cbs_code
    )]
    dig_v <- u_dig[match(cols$item_cbs_code, u_items)]
    cols$digestibility <- dig_v
    cols$digestible_t <- cols$protein_t * dig_v
    out <- tibble::new_tibble(cols, nrow = nrow(keyed))
    return(whep_carry_access(out, supply, digestibility))
  }
  keyed |>
    dplyr::left_join(
      dplyr::select(digestibility, "item_cbs_code", "digestibility"),
      by = "item_cbs_code"
    ) |>
    dplyr::mutate(
      digestible_t = .data$protein_t * .data$digestibility
    )
}

# Equation (2): diet digestibility, the sum of digestible protein over the sum
# of total protein. A genuine protein-weighted mean, which is why it is computed
# as one.
.ps_digestibility <- function(digestible) {
  n <- nrow(digestible)
  if (n == 0L) {
    out <- tibble::new_tibble(
      list(
        year = digestible$year[0L],
        polity_code = as.character(digestible$polity_code[0L]),
        digestibility = numeric(0L),
        protein_scored_share = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, digestible))
  }
  prot <- digestible$protein_t
  if (!is.double(prot)) {
    prot <- as.double(prot)
  }
  dig_t <- digestible$digestible_t
  if (!is.double(dig_t)) {
    dig_t <- as.double(dig_t)
  }
  has_p <- !is.na(prot)
  p_tot <- numeric(n)
  p_tot[has_p] <- prot[has_p]
  keep_sc <- has_p & !is.na(digestible$digestibility)
  p_scored <- numeric(n)
  p_scored[keep_sc] <- prot[keep_sc]
  has_d <- !is.na(dig_t)
  p_dig <- numeric(n)
  p_dig[has_d] <- dig_t[has_d]

  agg <- data.table::setDT(list(
    year = digestible$year,
    polity_code = digestible$polity_code,
    p_tot = p_tot,
    p_scored = p_scored,
    p_dig = p_dig
  ))[,
    lapply(.SD, sum),
    by = c("year", "polity_code"),
    .SDcols = c("p_tot", "p_scored", "p_dig")
  ]
  n_out <- nrow(agg)
  dig_v <- rep(NA_real_, n_out)
  pos_sc <- !is.na(agg$p_scored) & agg$p_scored > 0
  dig_v[pos_sc] <- agg$p_dig[pos_sc] / agg$p_scored[pos_sc]
  sh_v <- rep(NA_real_, n_out)
  pos_tot <- !is.na(agg$p_tot) & agg$p_tot > 0
  sh_v[pos_tot] <- agg$p_scored[pos_tot] / agg$p_tot[pos_tot]

  out <- tibble::new_tibble(
    list(
      year = agg$year,
      polity_code = agg$polity_code,
      digestibility = dig_v,
      protein_scored_share = sh_v
    ),
    nrow = n_out
  )
  whep_carry_access(out, digestible)
}

# Equation (3): the aggregate DIGESTIBLE amino acid profile, mg per g of
# digestible protein. Weighting by digestible rather than crude protein is the
# TRS 935 form, and is the correction the 1991 report's Table 10 got wrong.
.ps_profile <- function(digestible, amino_acids) {
  joined <- digestible |>
    dplyr::inner_join(
      dplyr::select(
        amino_acids,
        "item_cbs_code",
        "amino_acid",
        "mg_per_g_protein"
      ),
      by = "item_cbs_code",
      relationship = "many-to-many"
    )
  n <- nrow(joined)
  if (n == 0L) {
    out <- tibble::new_tibble(
      list(
        year = joined$year[0L],
        polity_code = as.character(joined$polity_code[0L]),
        amino_acid = character(0L),
        digestible_sum = numeric(0L),
        amino_acid_mg = numeric(0L),
        profile_mg_per_g = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, digestible, amino_acids))
  }
  dig_t <- as.double(joined$digestible_t)
  d_v <- numeric(n)
  ok_d <- !is.na(dig_t)
  d_v[ok_d] <- dig_t[ok_d]
  prod_v <- dig_t * joined$mg_per_g_protein
  aa_v <- numeric(n)
  ok_p <- !is.na(prod_v)
  aa_v[ok_p] <- prod_v[ok_p]

  agg <- data.table::setDT(list(
    year = joined$year,
    polity_code = joined$polity_code,
    amino_acid = joined$amino_acid,
    d_v = d_v,
    aa_v = aa_v
  ))[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "amino_acid"),
    .SDcols = c("d_v", "aa_v")
  ]
  prof_v <- rep(NA_real_, nrow(agg))
  pos_d <- !is.na(agg$d_v) & agg$d_v > 0
  prof_v[pos_d] <- agg$aa_v[pos_d] / agg$d_v[pos_d]
  out <- tibble::new_tibble(
    list(
      year = agg$year,
      polity_code = agg$polity_code,
      amino_acid = agg$amino_acid,
      digestible_sum = agg$d_v,
      amino_acid_mg = agg$aa_v,
      profile_mg_per_g = prof_v
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, digestible, amino_acids)
}

# Equations (4) and (5): the score is the MINIMUM ratio across amino acids, and
# the limiting acid is named because which one binds is the diagnostic a reader
# wants. Truncation happens in the caller, after this and before digestibility.
.ps_score <- function(profile, pattern) {
  scored <- profile |>
    dplyr::inner_join(
      dplyr::select(pattern, "amino_acid", ref_mg_per_g = "mg_per_g_protein"),
      by = "amino_acid"
    ) |>
    dplyr::mutate(ratio = .data$profile_mg_per_g / .data$ref_mg_per_g)
  if (nrow(scored) > 1L) {
    grp_id <- vctrs::vec_group_id(scored[c("year", "polity_code")])
    ord <- vctrs::vec_order(tibble::new_tibble(
      list(g = grp_id, a = scored[["amino_acid"]]),
      nrow = nrow(scored)
    ))
    scored <- vctrs::vec_slice(scored, ord)
  }
  scored |>
    dplyr::slice_min(
      .data$ratio,
      n = 1L,
      by = c("year", "polity_code"),
      with_ties = FALSE
    ) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      amino_acid_score = .data$ratio,
      limiting_amino_acid = dplyr::if_else(
        is.na(.data$ratio),
        NA_character_,
        .data$amino_acid
      )
    )
}
