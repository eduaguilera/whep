# Offline tests for diagnose_pre1961_fish_stock_draw() (whep#1543).

.fcd_fixture_cbs_long <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,              ~value, ~method_cbs_account,
    # Pre-1961 Japan pelagic fish (1950 + 1955) and body oil (1955)
    1950L, "JPN-1952-2025", 2763L,          "domestic_supply",     2200,   "source",
    1950L, "JPN-1952-2025", 2763L,          "food",                1700,   "source",
    1950L, "JPN-1952-2025", 2763L,          "feed",                400,    "source",
    1950L, "JPN-1952-2025", 2763L,          "other_uses",          100,    "source",
    1950L, "JPN-1952-2025", 2763L,          "stock_variation",     NA,     "source",
    1950L, "JPN-1952-2025", 2763L,          "balance_discrepancy", -2200,  "source",
    1955L, "JPN-1952-2025", 2763L,          "domestic_supply",     2400,   "source",
    1955L, "JPN-1952-2025", 2763L,          "food",                1800,   "source",
    1955L, "JPN-1952-2025", 2763L,          "feed",                500,    "source",
    1955L, "JPN-1952-2025", 2763L,          "other_uses",          100,    "source",
    1955L, "JPN-1952-2025", 2763L,          "stock_variation",     NA,     "source",
    1955L, "JPN-1952-2025", 2763L,          "balance_discrepancy", -2400,  "source",
    1955L, "JPN-1952-2025", 2781L,          "domestic_supply",     100,    "source",
    1955L, "JPN-1952-2025", 2781L,          "food",                20,     "source",
    1955L, "JPN-1952-2025", 2781L,          "feed",                80,     "source",
    1955L, "JPN-1952-2025", 2781L,          "stock_variation",     NA,     "source",
    1955L, "JPN-1952-2025", 2781L,          "balance_discrepancy", -100,   "source",
    # Pre-1961 Norway pelagic fish (surplus / net exporter in FishStat)
    1955L, "NOR-1800-2025", 2763L,          "domestic_supply",     300,    "source",
    1955L, "NOR-1800-2025", 2763L,          "food",                200,    "source",
    1955L, "NOR-1800-2025", 2763L,          "feed",                100,    "source",
    1955L, "NOR-1800-2025", 2763L,          "stock_variation",     NA,     "source",
    1955L, "NOR-1800-2025", 2763L,          "balance_discrepancy", -300,   "source",
    # Pre-1961 USA demersal fish (anchored as USA-1959-2025 in CBS)
    1955L, "USA-1959-2025", 2762L,          "domestic_supply",     900,    "source",
    1955L, "USA-1959-2025", 2762L,          "food",                700,    "source",
    1955L, "USA-1959-2025", 2762L,          "feed",                200,    "source",
    1955L, "USA-1959-2025", 2762L,          "stock_variation",     NA,     "source",
    1955L, "USA-1959-2025", 2762L,          "balance_discrepancy", -900,   "source",
    # Pre-1961 Belgium-Luxembourg demersal fish (containment target for BEL)
    1955L, "BLX-1850-1999", 2762L,          "domestic_supply",     250,    "source",
    1955L, "BLX-1850-1999", 2762L,          "food",                250,    "source",
    1955L, "BLX-1850-1999", 2762L,          "stock_variation",     NA,     "source",
    1955L, "BLX-1850-1999", 2762L,          "balance_discrepancy", -250,   "source",
    # Post-anchor 1961 observed row (must never be altered by pre-1961 fills)
    1961L, "JPN-1952-2025", 2763L,          "domestic_supply",     2600,   "source",
    1961L, "JPN-1952-2025", 2763L,          "production",          2750,   "source",
    1961L, "JPN-1952-2025", 2763L,          "import",              50,     "source",
    1961L, "JPN-1952-2025", 2763L,          "export",              150,    "source",
    1961L, "JPN-1952-2025", 2763L,          "stock_variation",     50,     "source",
    1961L, "JPN-1952-2025", 2763L,          "balance_discrepancy", 0,      "source",
    1961L, "JPN-1952-2025", 2763L,          "food",                2000,   "source",
    1961L, "JPN-1952-2025", 2763L,          "feed",                600,    "source",
    # Non-fish crop row (must be ignored by the fish diagnostic)
    1955L, "JPN-1952-2025", 2511L,          "domestic_supply",     9999,   "source",
    1955L, "JPN-1952-2025", 2511L,          "production",          9999,   "source"
  )
}

.fcd_fixture_fishstat <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~coverage_status,  ~item_cbs_code, ~value, ~mapping_status,
    # Lineage match: JPN-1945-1952 -> JPN-1952-2025 (1950)
    1950L, "JPN-1945-1952", "adopted",         2763L,          1500,   "mapped",
    # Direct matches (1955)
    1955L, "JPN-1952-2025", "adopted",         2763L,          2000,   "mapped",
    1955L, "NOR-1800-2025", "adopted",         2763L,          900,    "mapped",
    # Lineage match: USA-1867-1959 -> USA-1959-2025 (1955)
    1955L, "USA-1867-1959", "adopted",         2762L,          750,    "mapped",
    # Containment match: BEL-1831-2025 -> BLX-1850-1999 (1955)
    1955L, "BEL-1831-2025", "adopted",         2762L,          70,     "mapped",
    # Off-CBS item on CBS polity: JPN 2766 Cephalopods absent from CBS fixture
    1955L, "JPN-1952-2025", "adopted",         2766L,          120,    "mapped",
    # Off-CBS adopted polity: Faroe Islands absent from CBS fixture
    1955L, "FRO-1800-2025", "adopted",         2762L,          110,    "mapped",
    # Unresolved Policy-1 FishStat catch
    1955L, NA_character_,   "polity_not_live", 2763L,          40,     "mapped",
    # Held-scope non-CBS row (must be filtered when mapping_status present)
    1955L, "JPN-1952-2025", "adopted",         2763L,          999,    "held_scope",
    # Anchor year FishStat catch (for 1950-1961 seam check)
    1961L, "JPN-1952-2025", "adopted",         2763L,          2740,   "mapped"
  )
}

testthat::test_that("diagnose_pre1961_fish_stock_draw compares treatments and conserves mass", {
  cbs <- .fcd_fixture_cbs_long()
  fs <- .fcd_fixture_fishstat()

  # Default years = NULL selects pre-1961 rows (1950 and 1955), excluding 1961
  # and non-fish item 2511.
  diag_leg <- whep::diagnose_pre1961_fish_stock_draw(
    cbs,
    fishstat_cbs = fs,
    treatment = "legacy_stock_draw"
  )

  testthat::expect_named(
    diag_leg,
    c(
      "summary",
      "by_year",
      "by_item",
      "by_polity",
      "treatment_comparison",
      "fishstat_reconciliation",
      "rows"
    )
  )

  s <- diag_leg$summary
  testthat::expect_equal(s$treatment, "legacy_stock_draw")
  testthat::expect_equal(s$account_mode, "source")
  testthat::expect_equal(s$year_min, 1950L)
  testthat::expect_equal(s$year_max, 1955L)
  testthat::expect_equal(s$n_keys, 6L)
  testthat::expect_equal(s$n_polities, 4L)
  testthat::expect_equal(s$cbs_domestic_supply_t, 6150)
  testthat::expect_equal(s$cbs_production_t, 0)
  testthat::expect_equal(s$cbs_balance_discrepancy_t, -6150)
  testthat::expect_equal(s$unbacked_supply_t, 6150)
  testthat::expect_equal(s$unbacked_share, 1)
  testthat::expect_true(s$fishstat_supplied)
  testthat::expect_true(s$identity_conserved)
  testthat::expect_true(s$cbs_use_conserved)
  testthat::expect_true(s$fishstat_mass_conserved)
  testthat::expect_lt(s$max_abs_identity_err, 1e-10)

  # Exact 6-way FishStat mass reconciliation (excluding held_scope 999 and 1961).
  rec <- diag_leg$fishstat_reconciliation
  rec_val <- function(st) rec$fishstat_tonnes[rec$match_status == st]
  testthat::expect_equal(rec_val("direct"), 2900)
  testthat::expect_equal(rec_val("lineage"), 2250)
  testthat::expect_equal(rec_val("containment"), 70)
  testthat::expect_equal(rec_val("off_cbs_item"), 120)
  testthat::expect_equal(rec_val("off_cbs_polity"), 110)
  testthat::expect_equal(rec_val("unresolved"), 40)
  testthat::expect_equal(sum(rec$fishstat_tonnes), 5490)
  testthat::expect_equal(s$fishstat_total_t, 5490)
  testthat::expect_equal(s$fishstat_adopted_t, 5450)
  testthat::expect_equal(s$fishstat_matched_cbs_t, 5220)
  testthat::expect_equal(s$fishstat_off_cbs_t, 230)
  testthat::expect_equal(s$fishstat_unresolved_t, 40)

  # Exact conservation across by_year, by_item, by_polity, and rows.
  testthat::expect_equal(
    sum(diag_leg$by_year$domestic_supply_t),
    s$cbs_domestic_supply_t
  )
  testthat::expect_equal(
    sum(diag_leg$by_year$fishstat_total_t),
    s$fishstat_total_t
  )
  testthat::expect_equal(
    sum(diag_leg$by_item$fishstat_total_t),
    s$fishstat_total_t
  )
  testthat::expect_equal(
    sum(diag_leg$by_polity$fishstat_matched_t) +
      sum(diag_leg$by_polity$fishstat_off_cbs_t),
    s$fishstat_adopted_t
  )
  testthat::expect_equal(
    sum(diag_leg$rows$fishstat_prod_t),
    s$fishstat_matched_cbs_t
  )

  # Compare all three treatments in treatment_comparison.
  tc <- diag_leg$treatment_comparison
  testthat::expect_equal(nrow(tc), 3L)
  testthat::expect_true(all(tc$available))
  testthat::expect_true(all(tc$identity_conserved))
  testthat::expect_true(all(tc$cbs_use_conserved))
  testthat::expect_true(all(tc$max_abs_identity_err < 1e-10))

  row_trt <- function(nm) dplyr::filter(tc, .data$treatment == nm)
  # legacy_stock_draw: 0 production, 6150 remaining deficit, 0 local closed
  t_leg <- row_trt("legacy_stock_draw")
  testthat::expect_equal(t_leg$production_t, 0)
  testthat::expect_equal(t_leg$local_draw_closed_t, 0)
  testthat::expect_equal(t_leg$remaining_deficit_t, 6150)
  testthat::expect_equal(t_leg$implied_surplus_t, 0)

  # fishstat_production_fill:
  #   JPN 1950 2763: ds 2200, fs 1500 -> closed 1500, deficit 700
  #   JPN 1955 2763: ds 2400, fs 2000 -> closed 2000, deficit 400
  #   JPN 1955 2781: ds  100, fs    0 -> closed    0, deficit 100 (processed oil)
  #   NOR 1955 2763: ds  300, fs  900 -> closed  300, surplus 600
  #   USA 1955 2762: ds  900, fs  750 -> closed  750, deficit 150
  #   BLX 1955 2762: ds  250, fs   70 -> closed   70, deficit 180
  # Totals: prod 5220, closed 4620, deficit 1530, surplus 600, net -930
  t_fs <- row_trt("fishstat_production_fill")
  testthat::expect_equal(t_fs$n_rows_modified, 5L)
  testthat::expect_equal(t_fs$production_t, 5220)
  testthat::expect_equal(t_fs$delta_production_t, 5220)
  testthat::expect_equal(t_fs$local_draw_closed_t, 4620)
  testthat::expect_equal(t_fs$remaining_deficit_t, 1530)
  testthat::expect_equal(t_fs$implied_surplus_t, 600)
  testthat::expect_equal(t_fs$net_global_gap_t, -930)
  testthat::expect_true(t_fs$fishstat_mass_conserved)

  # zero_stock_balance: fills 6150 production, 0 deficit, 0 surplus
  t_zero <- row_trt("zero_stock_balance")
  testthat::expect_equal(t_zero$n_rows_modified, 6L)
  testthat::expect_equal(t_zero$production_t, 6150)
  testthat::expect_equal(t_zero$local_draw_closed_t, 6150)
  testthat::expect_equal(t_zero$local_draw_closed_share, 1)
  testthat::expect_equal(t_zero$remaining_deficit_t, 0)
  testthat::expect_equal(t_zero$implied_surplus_t, 0)
  testthat::expect_equal(t_zero$net_global_gap_t, 0)

  # Active treatment switches populate rows and summary consistently.
  diag_fs <- whep::diagnose_pre1961_fish_stock_draw(
    cbs,
    fishstat_cbs = fs,
    treatment = "fishstat_production_fill"
  )
  testthat::expect_equal(diag_fs$summary$active_production_t, 5220)
  testthat::expect_equal(diag_fs$summary$local_draw_closed_t, 4620)
  testthat::expect_true(all(
    diag_fs$rows$method_fish_balance == "fishstat_production_fill"
  ))
  testthat::expect_true(all(is.na(diag_fs$rows$stock_variation_adjusted_t)))
  testthat::expect_equal(
    sum(diag_fs$rows$balance_discrepancy_adjusted_t),
    -930
  )

  diag_zero <- whep::diagnose_pre1961_fish_stock_draw(
    cbs,
    fishstat_cbs = fs,
    treatment = "zero_stock_balance"
  )
  testthat::expect_equal(diag_zero$summary$active_production_t, 6150)
  testthat::expect_equal(
    sum(diag_zero$rows$balance_discrepancy_adjusted_t),
    0
  )
})

testthat::test_that("post-anchor 1961 observed rows remain untouched across treatments", {
  cbs <- .fcd_fixture_cbs_long()
  fs <- .fcd_fixture_fishstat()

  for (trt in c(
    "legacy_stock_draw",
    "fishstat_production_fill",
    "zero_stock_balance"
  )) {
    d <- whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      fishstat_cbs = fs,
      years = c(1955L, 1961L),
      treatment = trt
    )
    r61 <- dplyr::filter(d$rows, .data$year == 1961L)
    testthat::expect_equal(nrow(r61), 1L)
    testthat::expect_false(r61$is_pre_anchor)
    testthat::expect_equal(r61$production_adjusted_t, 2750)
    testthat::expect_equal(r61$stock_variation_adjusted_t, 50)
    testthat::expect_equal(r61$balance_discrepancy_adjusted_t, 0)
    testthat::expect_equal(r61$unbacked_supply_t, 0)
    testthat::expect_true(d$summary$identity_conserved)
  }
})

testthat::test_that("long, wide, unsigned stock, and withdrawal_positive agree", {
  wide_signed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~production, ~import, ~export, ~stock_variation, ~food, ~feed,
    1955L, "JPN-1952-2025", 2763L,          2400,             0,           0,       0,       -2400,            1800,  600,
    1955L, "NOR-1800-2025", 2763L,          300,              0,           0,       0,       -300,             200,   100
  )
  wide_split <- wide_signed |>
    dplyr::mutate(
      stock_addition = 0,
      stock_withdrawal = -.data$stock_variation
    ) |>
    dplyr::select(-"stock_variation")
  wide_old <- wide_signed |>
    dplyr::mutate(stock_variation = -.data$stock_variation)
  long_res <- tidyr::pivot_longer(
    wide_signed,
    cols = c(
      "domestic_supply",
      "production",
      "import",
      "export",
      "stock_variation",
      "food",
      "feed"
    ),
    names_to = "element",
    values_to = "value"
  )

  d_sig <- whep::diagnose_pre1961_fish_stock_draw(
    wide_signed,
    treatment = "zero_stock_balance"
  )
  d_spl <- whep::diagnose_pre1961_fish_stock_draw(
    wide_split,
    treatment = "zero_stock_balance"
  )
  d_old <- whep::diagnose_pre1961_fish_stock_draw(
    wide_old,
    treatment = "zero_stock_balance",
    options = list(stock_convention = "withdrawal_positive")
  )
  d_lng <- whep::diagnose_pre1961_fish_stock_draw(
    long_res,
    treatment = "zero_stock_balance"
  )

  testthat::expect_equal(d_sig$summary$account_mode, "balance_residual")
  testthat::expect_equal(d_sig$summary$cbs_stock_variation_t, -2700)
  testthat::expect_true(all(d_sig$rows$stock_variation_adjusted_t == 0))
  testthat::expect_true(all(is.na(d_sig$rows$balance_discrepancy_adjusted_t)))
  testthat::expect_equal(d_sig$summary, d_spl$summary)
  testthat::expect_equal(d_sig$summary, d_old$summary)
  testthat::expect_equal(d_sig$summary, d_lng$summary)
  testthat::expect_equal(d_sig$rows, d_lng$rows)

  # reporting_polity_code and legacy area_code resolve cleanly.
  wide_rep <- dplyr::rename(wide_signed, reporting_polity_code = "polity_code")
  d_rep <- whep::diagnose_pre1961_fish_stock_draw(wide_rep)
  testthat::expect_equal(d_rep$rows$polity_code, d_sig$rows$polity_code)

  wide_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~domestic_supply, ~stock_variation,
    1955L, 110L,       2763L,          2400,             -2400
  )
  d_area <- whep::diagnose_pre1961_fish_stock_draw(wide_area)
  testthat::expect_equal(d_area$summary$n_keys, 1L)
  testthat::expect_equal(d_area$summary$unbacked_supply_t, 2400)
})

testthat::test_that("lineage, containment, top_n, and NULL fishstat toggles work", {
  cbs <- .fcd_fixture_cbs_long()
  fs <- .fcd_fixture_fishstat()

  # Disabling lineage and containment moves USA/JPN-1950/BEL into off_cbs_polity
  # while keeping FishStat mass conservation exact.
  d_nolink <- whep::diagnose_pre1961_fish_stock_draw(
    cbs,
    fishstat_cbs = fs,
    treatment = "fishstat_production_fill",
    options = list(link_lineage = FALSE, link_containment = FALSE, top_n = 2L)
  )
  rec <- d_nolink$fishstat_reconciliation
  testthat::expect_equal(
    rec$fishstat_tonnes[rec$match_status == "lineage"],
    0
  )
  testthat::expect_equal(
    rec$fishstat_tonnes[rec$match_status == "containment"],
    0
  )
  testthat::expect_equal(
    rec$fishstat_tonnes[rec$match_status == "off_cbs_polity"],
    110 + 1500 + 750 + 70
  )
  testthat::expect_true(d_nolink$summary$fishstat_mass_conserved)
  testthat::expect_equal(nrow(d_nolink$by_polity), 2L)

  # fishstat_cbs = NULL works for legacy and zero_stock_balance.
  d_nofs <- whep::diagnose_pre1961_fish_stock_draw(cbs)
  testthat::expect_false(d_nofs$summary$fishstat_supplied)
  testthat::expect_equal(nrow(d_nofs$fishstat_reconciliation), 0L)
  fs_row <- dplyr::filter(
    d_nofs$treatment_comparison,
    .data$treatment == "fishstat_production_fill"
  )
  testthat::expect_false(fs_row$available)
  testthat::expect_true(is.na(fs_row$production_t))
})

testthat::test_that("empty and non-fish inputs return typed zero-row tables", {
  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    domestic_supply = double(),
    stock_variation = double()
  )
  d_empty <- whep::diagnose_pre1961_fish_stock_draw(empty_cbs)
  testthat::expect_true(all(vapply(d_empty, nrow, integer(1L)) == 0L))

  crop_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    1955L, "JPN-1952-2025", 2511L,          "domestic_supply", 500
  )
  d_crop <- whep::diagnose_pre1961_fish_stock_draw(crop_only)
  testthat::expect_equal(nrow(d_crop$summary), 0L)
  testthat::expect_equal(nrow(d_crop$rows), 0L)

  # Supplied fishstat_cbs with zero matching rows in window stays conserved.
  cbs <- .fcd_fixture_cbs_long()
  fs_empty <- tibble::tibble(
    year = 1970L,
    polity_code = "JPN-1952-2025",
    item_cbs_code = 2763L,
    value = 100
  )
  d_fs0 <- whep::diagnose_pre1961_fish_stock_draw(
    cbs,
    fishstat_cbs = fs_empty,
    treatment = "fishstat_production_fill"
  )
  testthat::expect_true(d_fs0$summary$fishstat_supplied)
  testthat::expect_equal(d_fs0$summary$fishstat_total_t, 0)
  testthat::expect_true(d_fs0$summary$fishstat_mass_conserved)
  testthat::expect_equal(nrow(d_fs0$fishstat_reconciliation), 6L)
})

testthat::test_that("whep_carry_access preserves restricted provenance on all outputs", {
  cbs_pub <- .fcd_fixture_cbs_long()
  fs_pub <- .fcd_fixture_fishstat()

  # Public inputs stay publishable.
  d_pub <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_pub,
    fishstat_cbs = fs_pub
  )
  purrr::walk(d_pub, function(tbl) {
    testthat::expect_identical(whep::whep_data_access(tbl), "unknown")
    testthat::expect_identical(whep::whep_assert_publishable(tbl), tbl)
  })

  # Restricted CBS propagates restricted provenance to every output slot.
  cbs_res <- structure(cbs_pub, whep_access = "restricted") |>
    whep::whep_carry_access()
  d_res_cbs <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_res,
    fishstat_cbs = fs_pub
  )
  purrr::walk(d_res_cbs, function(tbl) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(tbl),
      class = "whep_restricted_publish"
    )
  })

  # Restricted FishStat paired with public CBS also marks every output slot.
  fs_res <- structure(fs_pub, whep_access = "restricted") |>
    whep::whep_carry_access()
  d_res_fs <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_pub,
    fishstat_cbs = fs_res
  )
  purrr::walk(d_res_fs, function(tbl) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(tbl),
      class = "whep_restricted_publish"
    )
  })

  # Empty result from restricted CBS still preserves restricted provenance.
  d_res_empty <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_res,
    years = 1800L
  )
  purrr::walk(d_res_empty, function(tbl) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
  })
})

testthat::test_that("boundary validation aborts cleanly on invalid inputs and options", {
  cbs <- .fcd_fixture_cbs_long()

  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw("not_a_df"),
    class = "whep_fish_cbs_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      treatment = "fishstat_production_fill"
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, fishstat_cbs = "bad"),
    class = "whep_fish_cbs_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      fishstat_cbs = tibble::tibble(year = 1955L)
    ),
    class = "whep_fish_cbs_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, years = 1955.5),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, options = "bad"),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, options = list(1961L)),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, options = list(bogus = TRUE)),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(anchor_year = 1961.5)
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(fish_codes = numeric())
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(link_lineage = "yes")
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(link_containment = NA)
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, options = list(top_n = 0)),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, options = list(tol = -1)),
    class = "whep_fish_cbs_diag_args"
  )

  # Missing geo col, missing required col, non-numeric col, negative split stock.
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      dplyr::select(cbs, -"polity_code")
    ),
    class = "whep_fish_cbs_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      tibble::tibble(year = 1955L, polity_code = "JPN-1952-2025")
    ),
    class = "whep_fish_cbs_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      dplyr::mutate(cbs, value = as.character(.data$value))
    ),
    class = "whep_fish_cbs_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      tibble::tibble(
        year = 1955L,
        polity_code = "JPN-1952-2025",
        item_cbs_code = 2763L,
        domestic_supply = 100,
        stock_addition = -5,
        stock_withdrawal = 100
      )
    ),
    class = "whep_fish_cbs_diag_schema"
  )

  # Duplicate keys abort in both long and wide formats.
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(dplyr::bind_rows(cbs, cbs[1L, ])),
    class = "whep_fish_cbs_diag_duplicates"
  )
  wide_dup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply,
    1955L, "JPN-1952-2025", 2763L,          100,
    1955L, "JPN-1952-2025", 2763L,          100
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(wide_dup),
    class = "whep_fish_cbs_diag_duplicates"
  )

  # Mixed units abort via .abort_if_units_mixed().
  mixed_u <- dplyr::mutate(
    cbs[1:2, ],
    unit = c("tonnes", "heads")
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(mixed_u)
  )
})

testthat::test_that("pointblank column invariants hold on diagnostic tables", {
  testthat::skip_if_not_installed("pointblank")
  diag <- whep::diagnose_pre1961_fish_stock_draw(
    .fcd_fixture_cbs_long(),
    fishstat_cbs = .fcd_fixture_fishstat(),
    treatment = "fishstat_production_fill"
  )

  pointblank::expect_col_exists(
    diag$treatment_comparison,
    columns = c(
      "treatment",
      "production_t",
      "local_draw_closed_t",
      "remaining_deficit_t",
      "implied_surplus_t",
      "identity_conserved"
    )
  )
  pointblank::expect_col_vals_equal(
    diag$treatment_comparison,
    columns = "identity_conserved",
    value = TRUE
  )
  pointblank::expect_col_vals_in_set(
    diag$by_item,
    columns = "item_group",
    set = c("primary_9", "processed_oil_2", "other_fish")
  )
  pointblank::expect_col_vals_not_null(
    diag$rows,
    columns = c(
      "year",
      "polity_code",
      "item_cbs_code",
      "domestic_supply_t",
      "method_fish_balance"
    )
  )
})
