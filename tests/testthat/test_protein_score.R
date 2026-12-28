# The whole file is TRS 935 Table 6 (printed p.100), FAO's own worked example
# of the correct aggregation, transcribed from the report and reproduced here.
# It is the only independent check the tier 2 machinery can have until an amino
# acid composition table exists, and it exercises every load-bearing choice:
# digestible-protein weighting, the min() over amino acids, and truncation
# before digestibility rather than after.

# Wheat, chickpea and milk powder. Columns A, B, C-F, G of the printed table:
# weight (g), protein (g/100 g), the four amino acids (mg/g protein) and true
# digestibility. Protein supply is A * B / 100, the crude protein the table's
# column P is derived from.
.ps_table6_supply <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~protein_t,
    2010L, 10L,        1L,             400 * 13 / 100,
    2010L, 10L,        2L,             100 * 22 / 100,
    2010L, 10L,        3L,             35 * 34 / 100
  )
}

.ps_table6_digestibility <- function() {
  tibble::tribble(
    ~item_cbs_code, ~digestibility,
    1L,             0.85,
    2L,             0.80,
    3L,             0.95
  )
}

.ps_table6_amino_acids <- function() {
  tibble::tribble(
    ~item_cbs_code, ~amino_acid, ~mg_per_g_protein,
    1L,             "lysine",    25,
    1L,             "saa",       35,
    1L,             "threonine", 30,
    1L,             "tryptophan", 11,
    2L,             "lysine",    70,
    2L,             "saa",       25,
    2L,             "threonine", 42,
    2L,             "tryptophan", 13,
    3L,             "lysine",    80,
    3L,             "saa",       30,
    3L,             "threonine", 37,
    3L,             "tryptophan", 12
  )
}

# TRS 935 Table 6's own four reference patterns, printed with the example.
.ps_pattern <- function(lys, saa, thr, trp) {
  tibble::tribble(
    ~amino_acid,  ~mg_per_g_protein,
    "lysine",     lys,
    "saa",        saa,
    "threonine",  thr,
    "tryptophan", trp
  )
}

.ps_table6 <- function(pattern) {
  whep::build_protein_score(
    data = list(
      protein_supply = .ps_table6_supply(),
      digestibility = .ps_table6_digestibility(),
      amino_acids = .ps_table6_amino_acids(),
      pattern = pattern
    )
  )
}

testthat::test_that("TRS 935 Table 6 reproduces the printed intermediates", {
  # Digestible protein 73.1 g of 85.9 g crude, so a weighted digestibility of
  # 0.85; and an aggregate digestible profile of 44 / 32 / 34 / 12 mg per g.
  out <- .ps_table6(.ps_pattern(45, 22, 23, 6.0))
  testthat::expect_equal(round(out$digestibility, 2), 0.85)
  testthat::expect_equal(out$protein_scored_share, 1)
  # The lysine ratio is the score, so the printed 44 mg/g is recoverable from
  # it: score x reference = profile.
  testthat::expect_equal(round(out$amino_acid_score * 45, 0), 44)
  testthat::expect_equal(out$limiting_amino_acid, "lysine")
})

testthat::test_that("TRS 935 Table 6's printed totals reproduce exactly", {
  # These are the table's own intermediate columns, and they are what
  # reproduces to the printed precision. The digestible amino acid totals
  # (mg) and the aggregate profile (mg per g of digestible protein):
  #
  #   lysine 3241 -> 44   sulfur 2326 -> 32
  #   threonine 2483 -> 34   tryptophan 851 -> 12
  #
  # with digestible protein 73 g of 85.9 g crude.
  profile <- whep:::.ps_profile(
    whep:::.ps_digestible(.ps_table6_supply(), .ps_table6_digestibility()),
    .ps_table6_amino_acids()
  )
  totals <- stats::setNames(profile$amino_acid_mg, profile$amino_acid)
  mg_per_g <- stats::setNames(profile$profile_mg_per_g, profile$amino_acid)
  testthat::expect_equal(round(totals[["lysine"]]), 3241)
  testthat::expect_equal(round(totals[["saa"]]), 2326)
  testthat::expect_equal(round(totals[["threonine"]]), 2483)
  testthat::expect_equal(round(totals[["tryptophan"]]), 851)
  testthat::expect_equal(round(mg_per_g[["lysine"]]), 44)
  testthat::expect_equal(round(mg_per_g[["saa"]]), 32)
  testthat::expect_equal(round(mg_per_g[["threonine"]]), 34)
  testthat::expect_equal(round(mg_per_g[["tryptophan"]]), 12)
  testthat::expect_equal(round(unique(profile$digestible_sum)), 73)
})

testthat::test_that("lysine limits at every one of the four age patterns", {
  # The report's own point about cereal-based mixtures, and the one qualitative
  # result that holds at every pattern regardless of rounding.
  patterns <- list(
    .ps_pattern(45, 22, 23, 6.0),
    .ps_pattern(48, 23, 25, 6.5),
    .ps_pattern(52, 26, 27, 7.4),
    .ps_pattern(57, 28, 31, 8.5)
  )
  scores <- vapply(
    patterns,
    function(p) {
      out <- .ps_table6(p)
      testthat::expect_equal(out$limiting_amino_acid, "lysine")
      out$quality
    },
    numeric(1)
  )
  # A more demanding pattern can only lower the score.
  testthat::expect_true(all(diff(scores) < 0))
})

testthat::test_that("Table 6's printed PDCAAS reproduces where it is self-consistent", {
  # The printed score and PDCAAS columns are rounded to two decimals and are NOT
  # all self-consistent at that precision. Measured, from a profile of 44.339
  # mg/g and a digestibility of 0.851048:
  #
  #   adult      score 0.9853 -> 0.99   PDCAAS 0.83855 -> 0.84   printed 0.99 / 0.84
  #   older      score 0.9237 -> 0.92   PDCAAS 0.78614 -> 0.79   printed 0.93 / 0.79
  #   preschool  score 0.8527 -> 0.85   PDCAAS 0.72566 -> 0.73   printed 0.85 / 0.72
  #   infant     score 0.7779 -> 0.78   PDCAAS 0.66201 -> 0.66   printed 0.78 / 0.67
  #
  # Three of the eight printed cells disagree with exact arithmetic on the
  # table's own inputs, in both directions, so they are rounding artefacts of
  # the printing rather than a different method. The infant row is independently
  # suspect: the evidence record flags a printed typo in it, its label reading
  # "Infants (0-5 years)" while its pattern is Table 43's 0.5-year one. Only the
  # cells that follow from the printed inputs are asserted as golden; bending
  # the code to hit the others would be fitting to a misprint.
  adults <- .ps_table6(.ps_pattern(45, 22, 23, 6.0))
  older <- .ps_table6(.ps_pattern(48, 23, 25, 6.5))
  testthat::expect_equal(round(adults$amino_acid_score, 2), 0.99)
  testthat::expect_equal(round(adults$quality, 2), 0.84)
  testthat::expect_equal(round(older$quality, 2), 0.79)
  # The unrounded adult value, as a regression lock. The evidence record carries
  # 0.83848, which differs in the fourth decimal because it rounded the
  # intermediates; both round to the printed 0.84.
  testthat::expect_equal(adults$quality, 0.8385455, tolerance = 1e-6)
})

testthat::test_that("the profile is weighted by DIGESTIBLE protein", {
  # The correction TRS 935 makes to its own 1991 report: weighting the amino
  # acid content by crude protein gives 44.14 mg/g lysine against the digestible
  # weighting's 44.34. Small here, and the report says it "could be significant"
  # where digestibility varies markedly.
  out <- .ps_table6(.ps_pattern(45, 22, 23, 6.0))
  digestible_profile <- out$amino_acid_score * 45
  supply <- .ps_table6_supply()
  aa <- dplyr::filter(.ps_table6_amino_acids(), .data$amino_acid == "lysine")
  crude_profile <- sum(supply$protein_t * aa$mg_per_g_protein) /
    sum(supply$protein_t)
  testthat::expect_equal(round(digestible_profile, 2), 44.34)
  testthat::expect_equal(round(crude_profile, 2), 44.14)
  testthat::expect_false(isTRUE(all.equal(digestible_profile, crude_profile)))
})

testthat::test_that("truncation happens before digestibility, not after", {
  # TRS 935 truncates the SCORE at 1 and then multiplies by digestibility, so
  # the ceiling is the diet's digestibility. FNP 92 truncates the DIAAS itself,
  # so its ceiling is 1.0. For a diet that scores above 1 the two differ by the
  # whole digestibility penalty, and mixing them within a series is the error
  # this pins down.
  rich <- tibble::tribble(
    ~item_cbs_code, ~amino_acid, ~mg_per_g_protein,
    1L,             "lysine",    90
  )
  out <- whep::build_protein_score(
    data = list(
      protein_supply = tibble::tribble(
        ~year, ~area_code, ~item_cbs_code, ~protein_t,
        2010L, 10L,        1L,             100
      ),
      digestibility = tibble::tribble(
        ~item_cbs_code, ~digestibility,
        1L,             0.85
      ),
      amino_acids = rich,
      pattern = tibble::tribble(
        ~amino_acid, ~mg_per_g_protein,
        "lysine",    45
      )
    )
  )
  testthat::expect_equal(out$amino_acid_score, 2)
  # TRS 935: min(1, 2) * 0.85 = 0.85, the digestibility. NOT 1.0.
  testthat::expect_equal(out$quality, 0.85)
})

testthat::test_that("the limiting amino acid is named, not just the score", {
  # Swap the pattern so tryptophan binds instead of lysine: which acid limits is
  # the diagnostic, and a score alone cannot say.
  out <- .ps_table6(.ps_pattern(20, 22, 23, 40))
  testthat::expect_equal(out$limiting_amino_acid, "tryptophan")
})

testthat::test_that("items with no digestibility leave and are reported", {
  supply <- dplyr::bind_rows(
    .ps_table6_supply(),
    tibble::tribble(
      ~year, ~area_code, ~item_cbs_code, ~protein_t,
      2010L, 10L,        99L,            85.9
    )
  )
  out <- whep::build_protein_score(
    data = list(
      protein_supply = supply,
      digestibility = .ps_table6_digestibility(),
      amino_acids = .ps_table6_amino_acids(),
      pattern = .ps_pattern(45, 22, 23, 6.0)
    )
  )
  testthat::expect_equal(out$protein_scored_share, 0.5)
  # The unscored item changes coverage but not the score of what was scored.
  testthat::expect_equal(out$quality, 0.8385455, tolerance = 1e-6)
})

testthat::test_that("a missing input aborts naming the table", {
  testthat::expect_error(
    whep::build_protein_score(data = list()),
    "protein_supply"
  )
  testthat::expect_error(
    whep::build_protein_score(
      data = list(protein_supply = .ps_table6_supply())
    ),
    "digestibility"
  )
  testthat::expect_error(
    whep::build_protein_score(
      data = list(
        protein_supply = .ps_table6_supply(),
        digestibility = .ps_table6_digestibility()
      )
    ),
    "amino_acids"
  )
})

testthat::test_that("the PACKAGED TRS 935 Table 5 digestibilities are locked", {
  d <- whep::whep_coef_table("protein_digestibility_trs935")
  testthat::expect_equal(nrow(d), 35L)
  testthat::expect_equal(sum(d$entry_type == "mixture"), 9L)
  testthat::expect_equal(sum(d$entry_type == "single_food"), 26L)
  testthat::expect_true(all(d$true_digestibility > 0.5))
  testthat::expect_true(all(d$true_digestibility <= 1))
  val <- function(nm) d$true_digestibility[d$source_name == nm]
  testthat::expect_equal(val("Egg"), 0.97)
  testthat::expect_equal(val("Meat, fish"), 0.94)
  testthat::expect_equal(val("Milk, cheese"), 0.95)
  testthat::expect_equal(val("Beans"), 0.78)
  testthat::expect_equal(val("Maize"), 0.85)
  testthat::expect_equal(val("Wheat, whole"), 0.86)
  # The milling spread CBS cannot observe: whole 86 against refined 96, and
  # three distinct maize rows. Do not collapse them.
  testthat::expect_equal(val("Wheat, refined"), 0.96)
  testthat::expect_equal(val("Corn, whole"), 0.87)
  testthat::expect_equal(val("Corn, cereal"), 0.70)
})

testthat::test_that("the wide packaged pattern is accepted as-is", {
  # build_protein_requirement() emits the age-weighted pattern in wide columns,
  # and TRS 935 Table 50 prints it that way. Reshaping should not be the
  # caller's job.
  wide <- tibble::tribble(
    ~lysine_mg_g, ~saa_mg_g, ~threonine_mg_g, ~tryptophan_mg_g,
    45,           22,        23,              6.0
  )
  out <- .ps_table6(wide)
  testthat::expect_equal(out$quality, 0.8385455, tolerance = 1e-6)
})

testthat::test_that("the default adult pattern is the packaged 19+ row", {
  out <- whep::build_protein_score(
    data = list(
      protein_supply = .ps_table6_supply(),
      digestibility = .ps_table6_digestibility(),
      amino_acids = .ps_table6_amino_acids()
    )
  )
  testthat::expect_equal(out$quality, 0.8385455, tolerance = 1e-6)
})

testthat::test_that("the age pattern matters: infants score far lower", {
  # 57 mg lysine per g protein against the adult 45, on the same diet. Using an
  # adult pattern for a young population understates the correction by a fifth.
  adult <- .ps_table6(.ps_pattern(45, 22, 23, 6.0))
  infant <- .ps_table6(.ps_pattern(57, 28, 31, 8.5))
  testthat::expect_lt(infant$quality, adult$quality)
  testthat::expect_equal(round(infant$quality / adult$quality, 2), 0.79)
})

testthat::test_that("a malformed pattern aborts", {
  testthat::expect_error(
    .ps_table6(tibble::tibble(lysine_mg_g = c(45, 48))),
    "one row|reference pattern"
  )
  testthat::expect_error(
    .ps_table6(tibble::tibble(nonsense = 1)),
    "reference pattern"
  )
})

testthat::test_that("build_protein_score runs purely on polity_code with exact parity", {
  supply_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 1L,             400 * 13 / 100,
    2010L, "AUS-1901-2025", 2L,             100 * 22 / 100,
    2010L, "AUS-1901-2025", 3L,             35 * 34 / 100,
    2010L, "ESP-1800-2025", 3L,             100
  )
  supply_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~protein_t,
    2010L, 10L,        1L,             400 * 13 / 100,
    2010L, 10L,        2L,             100 * 22 / 100,
    2010L, 10L,        3L,             35 * 34 / 100,
    2010L, 203L,       3L,             100
  )
  pattern <- .ps_pattern(45, 22, 23, 6.0)
  out_pol <- whep::build_protein_score(
    data = list(
      protein_supply = supply_pol,
      digestibility = .ps_table6_digestibility(),
      amino_acids = .ps_table6_amino_acids(),
      pattern = pattern
    )
  )
  out_area <- whep::build_protein_score(
    data = list(
      protein_supply = supply_area,
      digestibility = .ps_table6_digestibility(),
      amino_acids = .ps_table6_amino_acids(),
      pattern = pattern
    )
  )

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_true("polity_code" %in% names(out_pol))
  cmp_pol <- dplyr::arrange(out_pol, .data$polity_code)
  cmp_area <- dplyr::arrange(out_area, .data$polity_code)
  testthat::expect_equal(cmp_pol$quality, cmp_area$quality)
  testthat::expect_equal(cmp_pol$amino_acid_score, cmp_area$amino_acid_score)
  testthat::expect_equal(cmp_pol$digestibility, cmp_area$digestibility)
  testthat::expect_equal(
    cmp_pol$limiting_amino_acid,
    cmp_area$limiting_amino_acid
  )
  testthat::expect_equal(
    cmp_pol$protein_scored_share,
    cmp_area$protein_scored_share
  )
  testthat::expect_equal(
    cmp_pol$reporting_polity_code,
    cmp_area$reporting_polity_code
  )

  # Missing territorial key aborts cleanly at Boundary 1.
  testthat::expect_error(
    whep::build_protein_score(
      data = list(
        protein_supply = dplyr::select(supply_pol, -"polity_code"),
        digestibility = .ps_table6_digestibility(),
        amino_acids = .ps_table6_amino_acids(),
        pattern = pattern
      )
    ),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that("build_protein_score handles empty, partial AA, data.table, and restricted inputs", {
  empty_sup <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = integer(0L),
    protein_t = numeric(0L)
  )
  out_empty <- whep::build_protein_score(
    data = list(
      protein_supply = empty_sup,
      digestibility = .ps_table6_digestibility(),
      amino_acids = .ps_table6_amino_acids(),
      pattern = .ps_pattern(45, 22, 23, 6.0)
    )
  )
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_null(attr(out_empty, ".internal.selfref"))

  # Unmatched item preceding matched item and partial AA coverage fallback.
  partial_aa <- dplyr::filter(
    .ps_table6_amino_acids(),
    !(.data$item_cbs_code == 3L & .data$amino_acid == "tryptophan")
  )
  sup_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 99L,            50,
    2010L, "ESP-1800-2025", 1L,             40,
    2010L, "AUS-1901-2025", 1L,             52,
    2010L, "AUS-1901-2025", 2L,             22,
    2010L, "AUS-1901-2025", 3L,             11.9
  )
  out_part <- whep::build_protein_score(
    data = list(
      protein_supply = sup_mix,
      digestibility = .ps_table6_digestibility(),
      amino_acids = partial_aa,
      pattern = .ps_pattern(45, 22, 23, 6.0)
    )
  )
  testthat::expect_identical(
    out_part$polity_code,
    c("ESP-1800-2025", "AUS-1901-2025")
  )

  # Caller data.table immutability and restricted provenance propagation.
  dt_sup <- data.table::as.data.table(sup_mix)
  dt_dig <- data.table::as.data.table(.ps_table6_digestibility())
  dt_aa <- data.table::as.data.table(.ps_table6_amino_acids())
  sup_snap <- data.table::copy(dt_sup)
  dig_snap <- data.table::copy(dt_dig)
  aa_snap <- data.table::copy(dt_aa)
  out_dt <- whep::build_protein_score(
    data = list(
      protein_supply = dt_sup,
      digestibility = dt_dig,
      amino_acids = dt_aa,
      pattern = .ps_pattern(45, 22, 23, 6.0)
    )
  )
  testthat::expect_identical(dt_sup, sup_snap)
  testthat::expect_identical(dt_dig, dig_snap)
  testthat::expect_identical(dt_aa, aa_snap)
  testthat::expect_identical(
    out_dt$polity_code,
    c("ESP-1800-2025", "AUS-1901-2025")
  )
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  restr_sup <- whep::whep_carry_access(
    sup_mix,
    tibble::tibble(data_access = "restricted")
  )
  out_restr <- whep::build_protein_score(
    data = list(
      protein_supply = restr_sup,
      digestibility = .ps_table6_digestibility(),
      amino_acids = .ps_table6_amino_acids(),
      pattern = .ps_pattern(45, 22, 23, 6.0)
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_restr), "restricted")
})

testthat::test_that("protein score obeys bounds, scale invariance, ratio identities, and complementarity concavity", {
  sup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 1L,             52.0,
    2010L, "AUS-1901-2025", 2L,             22.0,
    2010L, "AUS-1901-2025", 3L,             11.9,
    2010L, "ESP-1800-2025", 3L,             100.0
  )
  dig <- .ps_table6_digestibility()
  aa <- .ps_table6_amino_acids()
  pat <- .ps_pattern(45, 22, 23, 6.0)

  base <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa,
      pattern = pat
    )
  )

  # Bounds and TRS 935 truncation identity on both deficient and rich diets.
  testthat::expect_true(all(base$quality >= 0 & base$quality <= 1))
  testthat::expect_true(all(base$quality <= base$digestibility + 1e-12))
  testthat::expect_true(all(base$amino_acid_score >= 0))
  testthat::expect_true(all(
    base$protein_scored_share >= 0 & base$protein_scored_share <= 1
  ))
  testthat::expect_equal(
    base$quality,
    pmin(1, base$amino_acid_score) * base$digestibility,
    tolerance = 1e-12
  )

  # Scale invariance in protein_t: multiplying supply by k > 0 changes nothing.
  sup_k <- dplyr::mutate(sup, protein_t = .data$protein_t * 3.7)
  out_k <- whep::build_protein_score(
    data = list(
      protein_supply = sup_k,
      digestibility = dig,
      amino_acids = aa,
      pattern = pat
    )
  )
  testthat::expect_equal(out_k$quality, base$quality, tolerance = 1e-12)
  testthat::expect_equal(
    out_k$amino_acid_score,
    base$amino_acid_score,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_k$digestibility,
    base$digestibility,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out_k$limiting_amino_acid,
    base$limiting_amino_acid
  )

  # Reference-ratio scaling: scaling amino_acids by c scales AAS by c;
  # scaling pattern by c scales AAS by 1/c.
  c_fac <- 1.5
  aa_c <- dplyr::mutate(aa, mg_per_g_protein = .data$mg_per_g_protein * c_fac)
  pat_c <- dplyr::mutate(
    pat,
    mg_per_g_protein = .data$mg_per_g_protein * c_fac
  )
  out_aac <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa_c,
      pattern = pat
    )
  )
  out_patc <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa,
      pattern = pat_c
    )
  )
  testthat::expect_equal(
    out_aac$amino_acid_score,
    base$amino_acid_score * c_fac,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_patc$amino_acid_score,
    base$amino_acid_score / c_fac,
    tolerance = 1e-12
  )

  # Concavity / complementarity theorem: cereal (low lysine, high SAA) plus
  # legume (high lysine, low SAA) yields strictly higher aggregate quality than
  # the protein-weighted mean of single-item PDCAAS scores.
  comp_dig <- tibble::tribble(
    ~item_cbs_code, ~digestibility,
    1L,             0.85,
    2L,             0.85
  )
  comp_aa <- tibble::tribble(
    ~item_cbs_code, ~amino_acid, ~mg_per_g_protein,
    1L,             "lysine",    22.5,
    1L,             "saa",       44.0,
    2L,             "lysine",    90.0,
    2L,             "saa",       11.0
  )
  comp_pat <- tibble::tribble(
    ~amino_acid, ~mg_per_g_protein,
    "lysine",    45,
    "saa",       22
  )
  single_1 <- whep::build_protein_score(
    data = list(
      protein_supply = tibble::tibble(
        year = 2010L,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 1L,
        protein_t = 50
      ),
      digestibility = comp_dig,
      amino_acids = comp_aa,
      pattern = comp_pat
    )
  )
  single_2 <- whep::build_protein_score(
    data = list(
      protein_supply = tibble::tibble(
        year = 2010L,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 2L,
        protein_t = 50
      ),
      digestibility = comp_dig,
      amino_acids = comp_aa,
      pattern = comp_pat
    )
  )
  mix <- whep::build_protein_score(
    data = list(
      protein_supply = tibble::tibble(
        year = 2010L,
        polity_code = "ESP-1800-2025",
        item_cbs_code = c(1L, 2L),
        protein_t = c(50, 50)
      ),
      digestibility = comp_dig,
      amino_acids = comp_aa,
      pattern = comp_pat
    )
  )
  # Each single item scores 0.5 * 0.85 = 0.425; the 50/50 mixture scores
  # min(1, 56.25/45, 27.5/22) * 0.85 = 0.85.
  testthat::expect_equal(single_1$quality, 0.425, tolerance = 1e-12)
  testthat::expect_equal(single_2$quality, 0.425, tolerance = 1e-12)
  testthat::expect_gt(mix$quality, 0.5 * (single_1$quality + single_2$quality))
  testthat::expect_equal(mix$quality, 0.85, tolerance = 1e-12)
})

testthat::test_that("fast path and fallback pipeline agree on duplicates, NA rows, multi-year, and >25 AAs", {
  sup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "AUS-1901-2025", 1L,             30.0,
    2010L, "AUS-1901-2025", 1L,             22.0,
    2010L, "AUS-1901-2025", 2L,             22.0,
    2010L, "AUS-1901-2025", 3L,             11.9,
    2010L, "AUS-1901-2025", 99L,            10.0,
    2011L, "ESP-1800-2025", 1L,             40.0,
    2011L, "ESP-1800-2025", 2L,             NA_real_
  )
  dig <- .ps_table6_digestibility()
  aa <- .ps_table6_amino_acids()
  pat <- .ps_pattern(45, 22, 23, 6.0)

  fast <- whep:::.ps_score_combined(sup, dig, aa, pat)
  dig_tbl <- whep:::.ps_digestible(sup, dig)
  fallback <- dig_tbl |>
    whep:::.ps_profile(aa) |>
    whep:::.ps_score(pat) |>
    dplyr::inner_join(
      whep:::.ps_digestibility(dig_tbl),
      by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      quality = pmin(1, .data$amino_acid_score) * .data$digestibility,
      method_quality = "amino_acid_score"
    )
  testthat::expect_identical(nrow(fast), nrow(fallback))
  testthat::expect_identical(fast$year, fallback$year)
  testthat::expect_identical(fast$polity_code, fallback$polity_code)
  testthat::expect_identical(
    fast$limiting_amino_acid,
    fallback$limiting_amino_acid
  )
  testthat::expect_equal(
    fast$amino_acid_score,
    fallback$amino_acid_score,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    fast$digestibility,
    fallback$digestibility,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    fast$protein_scored_share,
    fallback$protein_scored_share,
    tolerance = 1e-12
  )
  testthat::expect_equal(fast$quality, fallback$quality, tolerance = 1e-12)

  # More than 25 amino acids exercises the fallback path (k_aa > 25L).
  aa_names <- paste0("aa_", seq_len(26L))
  aa_26 <- tibble::tibble(
    item_cbs_code = 1L,
    amino_acid = aa_names,
    mg_per_g_protein = seq(10, 35)
  )
  pat_26 <- tibble::tibble(
    amino_acid = aa_names,
    mg_per_g_protein = rep(20, 26L)
  )
  sup_1 <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 1L,
    protein_t = 50
  )
  testthat::expect_null(whep:::.ps_score_combined(sup_1, dig, aa_26, pat_26))
  out_26 <- whep::build_protein_score(
    data = list(
      protein_supply = sup_1,
      digestibility = dig,
      amino_acids = aa_26,
      pattern = pat_26
    )
  )
  testthat::expect_identical(out_26$limiting_amino_acid, "aa_1")
  testthat::expect_equal(out_26$amino_acid_score, 0.5, tolerance = 1e-12)
  testthat::expect_equal(out_26$quality, 0.425, tolerance = 1e-12)
})

testthat::test_that("protein score handles empty/non-overlapping AA tables, long DT pattern, legacy DT supply, and aborts", {
  sup <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 1L,
    protein_t = 52
  )
  dig <- .ps_table6_digestibility()
  aa <- .ps_table6_amino_acids()
  pat <- .ps_pattern(45, 22, 23, 6.0)

  # 0-row amino_acids, zero overlap with pattern, and 0-row long pattern
  # each yield valid zero-row schemas with no .internal.selfref leakage.
  for (case in list(
    list(aa = aa[0L, ], pat = pat),
    list(
      aa = dplyr::mutate(aa, amino_acid = paste0("other_", .data$amino_acid)),
      pat = pat
    ),
    list(aa = aa, pat = pat[0L, ])
  )) {
    out0 <- whep::build_protein_score(
      data = list(
        protein_supply = sup,
        digestibility = dig,
        amino_acids = case$aa,
        pattern = case$pat
      )
    )
    testthat::expect_identical(nrow(out0), 0L)
    testthat::expect_true(all(
      c(
        "year",
        "polity_code",
        "amino_acid_score",
        "limiting_amino_acid",
        "digestibility",
        "protein_scored_share",
        "quality",
        "method_quality"
      ) %in%
        names(out0)
    ))
    testthat::expect_null(attr(out0, ".internal.selfref", exact = TRUE))
  }

  # Extra amino acids absent from pattern are ignored cleanly.
  aa_extra <- dplyr::bind_rows(
    aa,
    tibble::tibble(
      item_cbs_code = 1L,
      amino_acid = "histidine",
      mg_per_g_protein = 1
    )
  )
  ref_1 <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa,
      pattern = pat
    )
  )
  out_extra <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa_extra,
      pattern = pat
    )
  )
  testthat::expect_identical(out_extra, ref_1)

  # Long data.table pattern and legacy area_code data.table supply work cleanly.
  long_dt <- data.table::as.data.table(pat)
  out_ldt <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa,
      pattern = long_dt
    )
  )
  testthat::expect_identical(out_ldt, ref_1)

  dt_leg <- data.table::data.table(
    year = 2010L,
    area_code = 10L,
    item_cbs_code = 1L,
    protein_t = 52
  )
  snap_leg <- data.table::copy(dt_leg)
  out_leg <- whep::build_protein_score(
    data = list(
      protein_supply = dt_leg,
      digestibility = dig,
      amino_acids = aa,
      pattern = pat
    )
  )
  testthat::expect_identical(dt_leg, snap_leg)
  testthat::expect_equal(out_leg$quality, ref_1$quality, tolerance = 1e-12)

  # Wide 0-row, wide 2-row, non-data-frame pattern, and missing column aborts.
  wide0 <- tibble::tibble(
    lysine_mg_g = numeric(),
    saa_mg_g = numeric(),
    threonine_mg_g = numeric(),
    tryptophan_mg_g = numeric()
  )
  testthat::expect_error(
    whep::build_protein_score(
      data = list(
        protein_supply = sup,
        digestibility = dig,
        amino_acids = aa,
        pattern = wide0
      )
    ),
    "one row"
  )
  testthat::expect_error(
    whep::build_protein_score(
      data = list(
        protein_supply = sup,
        digestibility = dig,
        amino_acids = aa,
        pattern = 123
      )
    ),
    "reference pattern"
  )
  testthat::expect_error(
    whep::build_protein_score(
      data = list(
        protein_supply = dplyr::select(sup, -"protein_t"),
        digestibility = dig,
        amino_acids = aa,
        pattern = pat
      )
    ),
    "protein_supply"
  )
})

testthat::test_that("restricted provenance propagates from digestibility, amino_acids, and pattern on non-empty and empty outputs", {
  sup <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 1L,
    protein_t = 52
  )
  dig <- .ps_table6_digestibility()
  aa <- .ps_table6_amino_acids()
  pat <- .ps_pattern(45, 22, 23, 6.0)
  r_tag <- tibble::tibble(data_access = "restricted")

  out_dig <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = whep::whep_carry_access(dig, r_tag),
      amino_acids = aa,
      pattern = pat
    )
  )
  out_aa <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = whep::whep_carry_access(aa, r_tag),
      pattern = pat
    )
  )
  out_pat <- whep::build_protein_score(
    data = list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa,
      pattern = whep::whep_carry_access(pat, r_tag)
    )
  )
  out_empty <- whep::build_protein_score(
    data = list(
      protein_supply = sup[0L, ],
      digestibility = dig,
      amino_acids = aa,
      pattern = whep::whep_carry_access(pat, r_tag)
    )
  )
  for (tbl in list(out_dig, out_aa, out_pat, out_empty)) {
    testthat::expect_s3_class(tbl, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  }
})

testthat::test_that("wide 1-row data.table pattern matches wide tibble without warnings or mutation", {
  sup <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 1L,
    protein_t = 52
  )
  dig <- tibble::tibble(item_cbs_code = 1L, digestibility = 0.85)
  aa <- tibble::tibble(
    item_cbs_code = 1L,
    amino_acid = c("lysine", "saa", "threonine", "tryptophan"),
    mg_per_g_protein = c(25, 35, 30, 11)
  )
  wide_tb <- tibble::tibble(
    lysine_mg_g = 45,
    saa_mg_g = 22,
    threonine_mg_g = 23,
    tryptophan_mg_g = 6.0
  )
  wide_dt <- data.table::as.data.table(wide_tb)
  snap_dt <- data.table::copy(wide_dt)

  ref <- whep::build_protein_score(list(
    protein_supply = sup,
    digestibility = dig,
    amino_acids = aa,
    pattern = wide_tb
  ))
  testthat::expect_no_warning(
    out_dt <- whep::build_protein_score(list(
      protein_supply = sup,
      digestibility = dig,
      amino_acids = aa,
      pattern = wide_dt
    ))
  )
  testthat::expect_identical(out_dt, ref)
  testthat::expect_identical(wide_dt, snap_dt)
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
})

testthat::test_that("fast path and fallback tie-break equal limiting amino acid ratios identically", {
  sup1 <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 1L,
    protein_t = 50
  )
  dig <- tibble::tibble(
    item_cbs_code = 1:3,
    digestibility = c(0.85, 0.80, 0.95)
  )
  aa_tie <- tibble::tribble(
    ~item_cbs_code, ~amino_acid, ~mg_per_g_protein,
    2L,             "saa",       22,
    2L,             "lysine",    45,
    1L,             "lysine",    45,
    1L,             "saa",       22
  )
  pat <- tibble::tribble(
    ~amino_acid, ~mg_per_g_protein,
    "lysine",    45,
    "saa",       22
  )
  # Fast path (complete AA coverage) vs fallback (partial coverage on item 3).
  out_fast <- whep::build_protein_score(list(
    protein_supply = sup1,
    digestibility = dig,
    amino_acids = aa_tie,
    pattern = pat
  ))
  aa_fb <- dplyr::bind_rows(
    aa_tie,
    tibble::tibble(
      item_cbs_code = 3L,
      amino_acid = "lysine",
      mg_per_g_protein = 45
    )
  )
  sup_fb <- dplyr::bind_rows(
    sup1,
    tibble::tibble(
      year = 2010L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 3L,
      protein_t = 10
    )
  )
  out_fb <- whep::build_protein_score(list(
    protein_supply = sup_fb,
    digestibility = dig,
    amino_acids = aa_fb,
    pattern = pat
  ))
  aus_fb <- out_fb[out_fb$polity_code == "AUS-1901-2025", ]
  testthat::expect_identical(
    out_fast$limiting_amino_acid,
    aus_fb$limiting_amino_acid
  )
  testthat::expect_identical(out_fast$limiting_amino_acid, "lysine")

  # Reversing row order of pattern and amino_acids yields the exact same winner.
  out_rev <- whep::build_protein_score(list(
    protein_supply = sup1,
    digestibility = dig,
    amino_acids = aa_tie[rev(seq_len(nrow(aa_tie))), ],
    pattern = pat[rev(seq_len(nrow(pat))), ]
  ))
  testthat::expect_identical(out_rev$limiting_amino_acid, "lysine")
})

testthat::test_that("build_protein_score keeps NA and literal 'NA' polities distinct without collision", {
  dig <- tibble::tibble(item_cbs_code = 1L, digestibility = 0.85)
  aa <- tibble::tibble(
    item_cbs_code = 1L,
    amino_acid = c("lysine", "saa"),
    mg_per_g_protein = c(25, 35)
  )
  pat <- tibble::tibble(
    amino_acid = c("lysine", "saa"),
    mg_per_g_protein = c(45, 22)
  )
  supply_na <- tibble::tribble(
    ~year, ~polity_code,  ~item_cbs_code, ~protein_t,
    2010L, NA_character_, 99L,            5,
    2010L, NA_character_, 1L,             10,
    2010L, "NA",          1L,             20
  )

  out <- whep::build_protein_score(
    data = list(
      protein_supply = supply_na,
      digestibility = dig,
      amino_acids = aa,
      pattern = pat
    )
  )
  testthat::expect_identical(nrow(out), 2L)
  testthat::expect_identical(out$polity_code, c(NA_character_, "NA"))
  testthat::expect_equal(
    out$protein_scored_share,
    c(10 / 15, 1),
    tolerance = 1e-12
  )

  # Exact parity between fast path and fallback pipeline on NA vs "NA".
  fast <- whep:::.ps_score_combined(supply_na, dig, aa, pat)
  dig_tbl <- whep:::.ps_digestible(supply_na, dig)
  fallback <- dig_tbl |>
    whep:::.ps_profile(aa) |>
    whep:::.ps_score(pat) |>
    dplyr::inner_join(
      whep:::.ps_digestibility(dig_tbl),
      by = c("year", "polity_code")
    ) |>
    dplyr::mutate(
      quality = pmin(1, .data$amino_acid_score) * .data$digestibility,
      method_quality = "amino_acid_score"
    )
  testthat::expect_identical(fast$polity_code, fallback$polity_code)
  testthat::expect_equal(
    fast$protein_scored_share,
    fallback$protein_scored_share,
    tolerance = 1e-12
  )
})

testthat::test_that("zero-protein polity emits NA score/quality and NA limiting amino acid on both paths", {
  dig <- tibble::tibble(
    item_cbs_code = c(1L, 2L),
    digestibility = c(0.85, 0.80)
  )
  aa <- tibble::tibble(
    item_cbs_code = c(1L, 1L, 2L, 2L),
    amino_acid = c("lysine", "saa", "lysine", "saa"),
    mg_per_g_protein = c(25, 35, 70, 25)
  )
  pat <- tibble::tibble(
    amino_acid = c("lysine", "saa"),
    mg_per_g_protein = c(45, 22)
  )
  supply0 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~protein_t,
    2010L, "ESP-1800-2025", 1L,             0,
    2010L, "FRA-1919-2025", 1L,             10
  )

  out_fast <- whep::build_protein_score(
    data = list(
      protein_supply = supply0,
      digestibility = dig,
      amino_acids = aa,
      pattern = pat
    )
  )
  esp_fast <- out_fast[out_fast$polity_code == "ESP-1800-2025", ]
  fra_fast <- out_fast[out_fast$polity_code == "FRA-1919-2025", ]
  testthat::expect_true(is.na(esp_fast$amino_acid_score))
  testthat::expect_false(is.nan(esp_fast$amino_acid_score))
  testthat::expect_true(is.na(esp_fast$limiting_amino_acid))
  testthat::expect_true(is.na(esp_fast$digestibility))
  testthat::expect_true(is.na(esp_fast$protein_scored_share))
  testthat::expect_true(is.na(esp_fast$quality))
  testthat::expect_false(is.nan(esp_fast$quality))
  testthat::expect_identical(fra_fast$limiting_amino_acid, "lysine")
  testthat::expect_equal(fra_fast$amino_acid_score, 25 / 45, tolerance = 1e-12)

  # Fallback path (partial AA coverage) agrees identically.
  aa_partial <- aa[!(aa$item_cbs_code == 2L & aa$amino_acid == "saa"), ]
  testthat::expect_null(
    whep:::.ps_score_combined(
      dplyr::bind_rows(
        supply0,
        tibble::tibble(
          year = 2010L,
          polity_code = "DEU-1990-2025",
          item_cbs_code = 2L,
          protein_t = 0
        )
      ),
      dig,
      aa_partial,
      pat
    )
  )
  out_fb <- whep::build_protein_score(
    data = list(
      protein_supply = dplyr::bind_rows(
        supply0,
        tibble::tibble(
          year = 2010L,
          polity_code = "DEU-1990-2025",
          item_cbs_code = 2L,
          protein_t = 0
        )
      ),
      digestibility = dig,
      amino_acids = aa_partial,
      pattern = pat
    )
  )
  esp_fb <- out_fb[out_fb$polity_code == "ESP-1800-2025", ]
  testthat::expect_true(is.na(esp_fb$amino_acid_score))
  testthat::expect_false(is.nan(esp_fb$amino_acid_score))
  testthat::expect_true(is.na(esp_fb$limiting_amino_acid))
  testthat::expect_true(is.na(esp_fb$quality))
  testthat::expect_false(is.nan(esp_fb$quality))
})
