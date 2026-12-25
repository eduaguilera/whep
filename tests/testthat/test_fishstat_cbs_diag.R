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

testthat::test_that("account mode auto-detection, partial stock cols, and single-row long work", {
  # Long CBS without method_cbs_account auto-detects "source" via balance_discrepancy.
  cbs_long_auto <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,              ~value,
    1955L, "JPN-1952-2025", 2763L,          "domestic_supply",     800,
    1955L, "JPN-1952-2025", 2763L,          "balance_discrepancy", -800
  )
  d_auto <- whep::diagnose_pre1961_fish_stock_draw(cbs_long_auto)
  testthat::expect_identical(d_auto$summary$account_mode, "source")
  testthat::expect_true(d_auto$summary$identity_conserved)

  # Mixed method_cbs_account in long and wide formats resolves to "mixed".
  cbs_long_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,              ~value, ~method_cbs_account,
    1955L, "JPN-1952-2025", 2763L,          "domestic_supply",     500,    "source",
    1955L, "JPN-1952-2025", 2763L,          "balance_discrepancy", -500,   "source",
    1955L, "NOR-1800-2025", 2763L,          "domestic_supply",     200,    "balance_residual",
    1955L, "NOR-1800-2025", 2763L,          "stock_variation",     -200,   "balance_residual"
  )
  d_lmix <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_long_mix,
    treatment = "zero_stock_balance"
  )
  testthat::expect_identical(d_lmix$summary$account_mode, "mixed")
  testthat::expect_true(d_lmix$summary$identity_conserved)
  jpn_r <- dplyr::filter(d_lmix$rows, .data$polity_code == "JPN-1952-2025")
  nor_r <- dplyr::filter(d_lmix$rows, .data$polity_code == "NOR-1800-2025")
  testthat::expect_true(is.na(jpn_r$stock_variation_adjusted_t))
  testthat::expect_equal(jpn_r$balance_discrepancy_adjusted_t, 0)
  testthat::expect_equal(nor_r$stock_variation_adjusted_t, 0)
  testthat::expect_true(is.na(nor_r$balance_discrepancy_adjusted_t))

  cbs_wide_mix <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation, ~balance_discrepancy, ~method_cbs_account,
    1955L, "JPN-1952-2025", 2763L,          500,              NA_real_,         -500,                 "source",
    1955L, "NOR-1800-2025", 2763L,          200,              -200,             NA_real_,             "balance_residual"
  )
  d_wmix <- whep::diagnose_pre1961_fish_stock_draw(cbs_wide_mix)
  testthat::expect_identical(d_wmix$summary$account_mode, "mixed")

  # Wide all-NA method_cbs_account falls back to balance_discrepancy detection.
  cbs_wide_na_src <- dplyr::mutate(
    cbs_wide_mix[1L, ],
    method_cbs_account = NA_character_
  )
  testthat::expect_identical(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs_wide_na_src
    )$summary$account_mode,
    "source"
  )
  cbs_wide_na_res <- dplyr::mutate(
    cbs_wide_mix[2L, ],
    method_cbs_account = NA_character_
  )
  testthat::expect_identical(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs_wide_na_res
    )$summary$account_mode,
    "balance_residual"
  )

  # Partial unsigned stock columns: addition-only, withdrawal-only, both-NA, none.
  w_add <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~production, ~stock_addition,
    1955L, "JPN-1952-2025", 2763L,          100,              150,         50
  )
  d_add <- whep::diagnose_pre1961_fish_stock_draw(w_add)
  testthat::expect_equal(d_add$rows$stock_variation_legacy_t, 50)
  testthat::expect_true(d_add$summary$identity_conserved)

  w_wd <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_withdrawal,
    1955L, "JPN-1952-2025", 2763L,          300,              300
  )
  d_wd <- whep::diagnose_pre1961_fish_stock_draw(w_wd)
  testthat::expect_equal(d_wd$rows$stock_variation_legacy_t, -300)
  testthat::expect_true(d_wd$summary$identity_conserved)

  w_both_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_addition, ~stock_withdrawal,
    1955L, "JPN-1952-2025", 2763L,          300,              NA_real_,        NA_real_
  )
  d_bna <- whep::diagnose_pre1961_fish_stock_draw(w_both_na)
  testthat::expect_true(is.na(d_bna$rows$stock_variation_legacy_t))
  testthat::expect_false(d_bna$summary$identity_conserved)

  # Single-row long CBS (n_dt == 1L) with uniform unit column.
  one_long <- tibble::tibble(
    year = 1955L,
    polity_code = "JPN-1952-2025",
    item_cbs_code = 2763L,
    element = "domestic_supply",
    value = 400,
    unit = "tonnes"
  )
  d_one <- whep::diagnose_pre1961_fish_stock_draw(
    one_long,
    treatment = "zero_stock_balance"
  )
  testthat::expect_equal(d_one$summary$n_keys, 1L)
  testthat::expect_equal(d_one$summary$active_production_t, 400)
  testthat::expect_true(d_one$summary$identity_conserved)
})

testthat::test_that("existing production, trade, residuals, and unbalanced legacy are handled", {
  cbs_rich <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~production, ~import, ~export, ~residuals, ~balance_discrepancy,
    # Pre-anchor row with existing observed production > 0 (not a fill target).
    1955L, "JPN-1952-2025", 2763L,          1000,             600,         0,       0,       0,          -400,
    # Pre-anchor target row with import, export, and residuals:
    # ds + res = 550; net_imp = 100 - 50 = 50 -> unbacked = 500, need_prod = 500.
    1955L, "NOR-1800-2025", 2763L,          500,              0,           100,     50,      50,         -500,
    # Pre-anchor target row where net imports already exceed ds + res:
    # ds + res = 100; net_imp = 250 - 0 = 250 -> unbacked = 0, need_prod = 0, surplus = 150.
    1955L, "USA-1959-2025", 2762L,          100,              NA_real_,    250,     0,       0,          150
  )
  fs_rich <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production,
    1955L, "JPN-1952-2025", 2763L,          9999,
    1955L, "NOR-1800-2025", 2763L,          300
  )

  d_fs <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_rich,
    fishstat_cbs = fs_rich,
    treatment = "fishstat_production_fill"
  )
  # Observed JPN production (600) is never overwritten by FishStat (9999).
  r_jpn <- dplyr::filter(d_fs$rows, .data$polity_code == "JPN-1952-2025")
  testthat::expect_equal(r_jpn$production_adjusted_t, 600)
  testthat::expect_equal(r_jpn$unbacked_supply_t, 400)
  testthat::expect_equal(r_jpn$local_draw_closed_t, 0)
  testthat::expect_equal(r_jpn$remaining_deficit_t, 400)

  # NOR fills 300 from FishStat, closing 300 of 500 unbacked, 200 remaining.
  r_nor <- dplyr::filter(d_fs$rows, .data$polity_code == "NOR-1800-2025")
  testthat::expect_equal(r_nor$production_adjusted_t, 300)
  testthat::expect_equal(r_nor$unbacked_supply_t, 500)
  testthat::expect_equal(r_nor$local_draw_closed_t, 300)
  testthat::expect_equal(r_nor$remaining_deficit_t, 200)
  testthat::expect_equal(r_nor$balance_discrepancy_adjusted_t, -200)

  # USA has net-import surplus of 150 and zero unbacked supply.
  r_usa <- dplyr::filter(d_fs$rows, .data$polity_code == "USA-1959-2025")
  testthat::expect_equal(r_usa$unbacked_supply_t, 0)
  testthat::expect_equal(r_usa$implied_surplus_t, 150)
  testthat::expect_true(d_fs$summary$identity_conserved)

  # zero_stock_balance also preserves observed JPN production and USA surplus.
  d_zero <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_rich,
    treatment = "zero_stock_balance"
  )
  testthat::expect_equal(
    d_zero$rows$production_adjusted_t[
      d_zero$rows$polity_code == "JPN-1952-2025"
    ],
    600
  )
  testthat::expect_equal(
    d_zero$rows$production_adjusted_t[
      d_zero$rows$polity_code == "NOR-1800-2025"
    ],
    500
  )
  testthat::expect_equal(
    d_zero$rows$production_adjusted_t[
      d_zero$rows$polity_code == "USA-1959-2025"
    ],
    0
  )
  testthat::expect_true(d_zero$summary$identity_conserved)

  # Unbalanced legacy row triggers identity_conserved = FALSE under legacy,
  # while zero_stock_balance restores exact accounting identity.
  cbs_unbal <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~stock_variation,
    1955L, "JPN-1952-2025", 2763L,          500,              -100
  )
  d_unb <- whep::diagnose_pre1961_fish_stock_draw(cbs_unbal)
  tc <- d_unb$treatment_comparison
  testthat::expect_false(tc$identity_conserved[
    tc$treatment == "legacy_stock_draw"
  ])
  testthat::expect_equal(
    tc$max_abs_identity_err[tc$treatment == "legacy_stock_draw"],
    400
  )
  testthat::expect_true(tc$identity_conserved[
    tc$treatment == "zero_stock_balance"
  ])
})

testthat::test_that("2-hop lineage, split reverse-predecessor, containment bounds, and off-CBS rollups work", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~balance_discrepancy,
    1955L, "AFG-1919-2025", 2761L,          100,              -100,
    1955L, "AUT-1919-2025", 2761L,          200,              -200,
    1955L, "BLX-1850-1999", 2762L,          500,              -500,
    1999L, "BLX-1850-1999", 2762L,          400,              -400,
    1948L, "JPN-1952-2025", 2763L,          300,              -300
  )
  # Note: uses `production` column without `coverage_status` or `mapping_status`.
  fs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~production,
    # 2-hop lineage: AFG-1800-1893 -> AFG-1893-1919 -> AFG-1919-2025
    1955L, "AFG-1800-1893", 2761L,          60,
    # Reverse predecessor on split successor: AUH-1908-1918 -> AUT-1919-2025
    1955L, "AUH-1908-1918", 2761L,          80,
    # Combined direct + two containment members on BLX in 1955:
    1955L, "BLX-1850-1999", 2762L,          100,
    1955L, "BEL-1831-2025", 2762L,          90,
    1955L, "LUX-1839-2025", 2762L,          10,
    # Containment-linked polity on an item absent from CBS -> off_cbs_item on BLX
    1955L, "LUX-1839-2025", 2766L,          25,
    # Half-open end boundary [1850, 1999): year 1999 must NOT link BEL to BLX
    1999L, "BEL-1831-2025", 2762L,          75,
    # Unknown polity -> off_cbs_polity
    1955L, "ZZZ-1900-2000", 2762L,          15,
    # NA polity without coverage_status -> auto "area_unresolved" -> unresolved
    1955L, NA_character_,   2762L,          30,
    # Non-finite values are filtered out before reconciliation
    1955L, "AFG-1919-2025", 2761L,          NA_real_,
    1955L, "AFG-1919-2025", 2761L,          Inf
  )

  d <- whep::diagnose_pre1961_fish_stock_draw(
    cbs,
    fishstat_cbs = fs,
    years = c(1948L, 1955L, 1999L),
    treatment = "fishstat_production_fill",
    options = list(anchor_year = 2000L)
  )

  testthat::expect_true(d$summary$fishstat_mass_conserved)
  testthat::expect_true(d$summary$identity_conserved)

  rec <- d$fishstat_reconciliation
  rec_v <- function(st) rec$fishstat_tonnes[rec$match_status == st]
  testthat::expect_equal(rec_v("direct"), 100)
  testthat::expect_equal(rec_v("lineage"), 60 + 80)
  testthat::expect_equal(rec_v("containment"), 90 + 10)
  testthat::expect_equal(rec_v("off_cbs_item"), 25)
  testthat::expect_equal(rec_v("off_cbs_polity"), 75 + 15)
  testthat::expect_equal(rec_v("unresolved"), 30)

  # BLX combines direct + containment on 1955 key and attributes off_cbs_item.
  blx_pol <- dplyr::filter(d$by_polity, .data$polity_code == "BLX-1850-1999")
  testthat::expect_true(blx_pol$in_cbs)
  testthat::expect_equal(blx_pol$fishstat_matched_t, 200)
  testthat::expect_equal(blx_pol$fishstat_off_cbs_t, 25)
  testthat::expect_identical(blx_pol$fishstat_link_modes, "containment; direct")

  # Off-CBS polities (BEL in 1999, ZZZ in 1955) appear with in_cbs = FALSE.
  off_pols <- dplyr::filter(d$by_polity, !.data$in_cbs)
  testthat::expect_setequal(
    off_pols$polity_code,
    c("BEL-1831-2025", "ZZZ-1900-2000")
  )
  testthat::expect_true(all(off_pols$fishstat_link_modes == "off_cbs_polity"))

  # Year 1948 has no FishStat rows -> coalesced to 0 (not NA) when supplied.
  y48 <- dplyr::filter(d$by_year, .data$year == 1948L)
  testthat::expect_equal(y48$fishstat_total_t, 0)
  testthat::expect_equal(y48$fishstat_matched_cbs_t, 0)

  # FishStat-only item 2766 appears in by_item with 0 CBS supply and NA share.
  it_2766 <- dplyr::filter(d$by_item, .data$item_cbs_code == 2766L)
  testthat::expect_equal(it_2766$n_keys, 0L)
  testthat::expect_equal(it_2766$domestic_supply_t, 0)
  testthat::expect_equal(it_2766$fishstat_off_cbs_t, 25)
  testthat::expect_true(is.na(it_2766$local_draw_closed_share))

  # Direct helper checks for ambiguous split and cyclic lineage return NA.
  syn_pol <- tibble::tribble(
    ~polity_code, ~start_year, ~end_year, ~predecessor,  ~successor,
    "OLD-1",      1900L,       1950L,     NA_character_, "NEW-A; NEW-B",
    "NEW-A",      1950L,       2025L,     "OLD-1",       NA_character_,
    "NEW-B",      1950L,       2025L,     "OLD-1",       NA_character_,
    "CYC-A",      1900L,       1910L,     "CYC-B",       "CYC-B",
    "CYC-B",      1910L,       1920L,     "CYC-A",       "CYC-A"
  )
  testthat::expect_identical(
    whep:::.fcd_walk_lineage("OLD-1", c("NEW-A", "NEW-B"), 1961L, syn_pol),
    NA_character_
  )
  testthat::expect_identical(
    whep:::.fcd_walk_lineage("OLD-1", "NEW-A", 1961L, syn_pol),
    "NEW-A"
  )
  testthat::expect_identical(
    whep:::.fcd_walk_lineage("CYC-A", "TARGET", 1961L, syn_pol),
    NA_character_
  )
  testthat::expect_identical(
    whep:::.fcd_walk_lineage("NEW-A", "NEW-A", 1961L, syn_pol),
    "NEW-A"
  )
})

testthat::test_that("zero totals, non-finite domestic_supply, custom fish_codes, and extra errors work", {
  # Custom fish_codes outside primary/oil classify as "other_fish".
  cbs_other <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~production, ~balance_discrepancy,
    1955L, "JPN-1952-2025", 2999L,          0,                0,           0,
    1955L, "NOR-1800-2025", 2999L,          NA_real_,         0,           0
  )
  fs_zero <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~value,
    1955L, "JPN-1952-2025", 2999L,          0
  )
  d_oth <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_other,
    fishstat_cbs = fs_zero,
    treatment = "fishstat_production_fill",
    options = list(fish_codes = c(2999L, 2999L))
  )
  testthat::expect_equal(d_oth$summary$n_keys, 1L)
  testthat::expect_identical(d_oth$rows$item_group, "other_fish")
  testthat::expect_true(is.na(d_oth$rows$item_cbs_name))
  testthat::expect_true(is.na(d_oth$summary$unbacked_share))
  testthat::expect_true(is.na(d_oth$summary$local_draw_closed_share))
  testthat::expect_true(all(
    d_oth$fishstat_reconciliation$share_of_fishstat == 0
  ))
  testthat::expect_true(all(is.na(
    d_oth$treatment_comparison$local_draw_closed_share
  )))

  # All non-finite domestic_supply rows or post-anchor-only rows return empty.
  cbs_all_na_ds <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply,
    1955L, "JPN-1952-2025", 2763L,          NA_real_,
    1955L, "NOR-1800-2025", 2763L,          Inf
  )
  testthat::expect_equal(
    nrow(whep::diagnose_pre1961_fish_stock_draw(cbs_all_na_ds)$summary),
    0L
  )

  cbs_post_only_long <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,
    1965L, "JPN-1952-2025", 2763L,          "domestic_supply", 500
  )
  testthat::expect_equal(
    nrow(whep::diagnose_pre1961_fish_stock_draw(cbs_post_only_long)$summary),
    0L
  )

  cbs_post_only_wide <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply,
    1965L, "JPN-1952-2025", 2763L,          500
  )
  testthat::expect_equal(
    nrow(whep::diagnose_pre1961_fish_stock_draw(cbs_post_only_wide)$summary),
    0L
  )

  cbs_unknown_el <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,   ~value,
    1955L, "JPN-1952-2025", 2763L,          "unmapped", 500
  )
  testthat::expect_equal(
    nrow(whep::diagnose_pre1961_fish_stock_draw(cbs_unknown_el)$summary),
    0L
  )

  # Additional boundary validation errors.
  cbs <- .fcd_fixture_cbs_long()
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, years = integer()),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, years = c(1955L, NA_integer_)),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(anchor_year = 1961L, 5)
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(stock_convention = "bad_conv")
    )
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(fish_codes = 2763.5)
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      options = list(top_n = NA_real_)
    ),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(cbs, options = list(tol = Inf)),
    class = "whep_fish_cbs_diag_args"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      cbs,
      fishstat_cbs = tibble::tibble(
        year = 1955L,
        polity_code = "JPN-1952-2025",
        item_cbs_code = 2763L
      )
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
        stock_withdrawal = -10
      )
    ),
    class = "whep_fish_cbs_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_stock_draw(
      tibble::tibble(
        year = 1955L,
        polity_code = "JPN-1952-2025",
        item_cbs_code = 2763L,
        domestic_supply = "100"
      )
    ),
    class = "whep_fish_cbs_diag_schema"
  )
})

testthat::test_that("NA polity_code rows stay in by_polity without crashing or dropping mass", {
  cbs_all_na <- tibble::tribble(
    ~year, ~polity_code,  ~item_cbs_code, ~domestic_supply, ~food, ~feed, ~balance_discrepancy,
    1950L, NA_character_, 2763L,          400,              300,   100,   -400,
    1955L, NA_character_, 2762L,          600,              450,   150,   -600
  )
  cbs_all_na_long <- tidyr::pivot_longer(
    cbs_all_na,
    cols = c("domestic_supply", "food", "feed", "balance_discrepancy"),
    names_to = "element",
    values_to = "value"
  )

  d_na <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_all_na,
    treatment = "zero_stock_balance"
  )
  d_na_long <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_all_na_long,
    treatment = "zero_stock_balance"
  )

  testthat::expect_equal(nrow(d_na$by_polity), 1L)
  testthat::expect_true(is.na(d_na$by_polity$polity_code))
  testthat::expect_true(d_na$by_polity$in_cbs)
  testthat::expect_equal(d_na$by_polity$n_years, 2L)
  testthat::expect_equal(d_na$by_polity$n_items, 2L)
  testthat::expect_equal(d_na$by_polity$n_keys, 2L)
  testthat::expect_equal(d_na$summary$n_polities, 0L)
  testthat::expect_equal(
    d_na$by_polity$domestic_supply_t,
    d_na$summary$cbs_domestic_supply_t
  )
  testthat::expect_equal(
    d_na$by_polity$unbacked_supply_t,
    d_na$summary$unbacked_supply_t
  )
  testthat::expect_equal(
    d_na$by_polity$active_production_t,
    d_na$summary$active_production_t
  )
  testthat::expect_equal(
    d_na$by_polity$local_draw_closed_t,
    d_na$summary$local_draw_closed_t
  )
  testthat::expect_true(is.na(d_na$by_polity$fishstat_matched_t))
  testthat::expect_true(is.na(d_na$by_polity$fishstat_off_cbs_t))
  testthat::expect_equal(d_na$by_polity, d_na_long$by_polity)
  testthat::expect_equal(d_na$summary, d_na_long$summary)
})

testthat::test_that("mixed valid and NA polity_code conserves mass across by_polity and summary", {
  # Mixed valid + NA polity_code conserves all CBS totals across tables and
  # never joins unresolved FishStat tonnage onto NA-polity CBS rows.
  cbs_mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~domestic_supply, ~food, ~feed, ~other_uses, ~balance_discrepancy,
    1955L, "JPN-1952-2025", 2763L,          1000,             700,   200,   100,         -1000,
    1955L, NA_character_,   2763L,          500,              350,   100,   50,          -500,
    1955L, NA_character_,   2762L,          250,              200,   50,    0,           -250
  )
  fs_mixed <- tibble::tribble(
    ~year, ~polity_code,    ~coverage_status,  ~item_cbs_code, ~value,
    1955L, "JPN-1952-2025", "adopted",         2763L,          800,
    1955L, "FRO-1800-2025", "adopted",         2762L,          110,
    1955L, NA_character_,   "polity_not_live", 2763L,          40
  )

  d_mix <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_mixed,
    fishstat_cbs = fs_mixed,
    treatment = "fishstat_production_fill"
  )
  bp <- d_mix$by_polity
  s <- d_mix$summary

  testthat::expect_equal(nrow(bp), 3L)
  testthat::expect_equal(sum(is.na(bp$polity_code)), 1L)
  testthat::expect_equal(sum(bp$domestic_supply_t), s$cbs_domestic_supply_t)
  testthat::expect_equal(sum(bp$cbs_production_t), s$cbs_production_t)
  testthat::expect_equal(sum(bp$food_t), s$cbs_food_t)
  testthat::expect_equal(sum(bp$feed_t), s$cbs_feed_t)
  testthat::expect_equal(sum(bp$other_uses_t), s$cbs_other_uses_t)
  testthat::expect_equal(sum(bp$unbacked_supply_t), s$unbacked_supply_t)
  testthat::expect_equal(sum(bp$active_production_t), s$active_production_t)
  testthat::expect_equal(
    sum(bp$remaining_deficit_t),
    s$active_remaining_deficit_t
  )
  testthat::expect_equal(sum(bp$implied_surplus_t), s$active_implied_surplus_t)
  testthat::expect_equal(sum(bp$net_gap_t), s$active_net_global_gap_t)
  testthat::expect_equal(sum(bp$local_draw_closed_t), s$local_draw_closed_t)
  testthat::expect_equal(sum(bp$n_keys), s$n_keys)
  testthat::expect_equal(
    sum(bp$fishstat_matched_t) + sum(bp$fishstat_off_cbs_t),
    s$fishstat_adopted_t
  )

  na_row <- bp[is.na(bp$polity_code), , drop = FALSE]
  testthat::expect_true(na_row$in_cbs)
  testthat::expect_equal(na_row$n_keys, 2L)
  testthat::expect_equal(na_row$domestic_supply_t, 750)
  testthat::expect_equal(na_row$unbacked_supply_t, 750)
  testthat::expect_equal(na_row$fishstat_matched_t, 0)
  testthat::expect_equal(na_row$fishstat_off_cbs_t, 0)
  testthat::expect_identical(na_row$fishstat_link_modes, "none")

  # top_n truncation remains well-defined when an NA polity row is present.
  d_mix_top <- whep::diagnose_pre1961_fish_stock_draw(
    cbs_mixed,
    fishstat_cbs = fs_mixed,
    treatment = "fishstat_production_fill",
    options = list(top_n = 2L)
  )
  testthat::expect_equal(nrow(d_mix_top$by_polity), 2L)
})

testthat::test_that(".fcd_build_by_polity handles zero-row active inputs cleanly", {
  empty_active <- list(rows = whep:::.fcd_empty_panel())
  empty_fs <- list(
    supplied = FALSE,
    off_item_pol = whep:::.fcd_empty_fs_off_polity(),
    off_polity = whep:::.fcd_empty_fs_off_polity()
  )
  opts <- whep:::.fcd_parse_options(list())

  res_empty <- whep:::.fcd_build_by_polity(empty_active, empty_fs, opts)
  expected_empty <- whep:::.fcd_empty_result("legacy_stock_draw")$by_polity
  testthat::expect_identical(res_empty, expected_empty)

  fs_off_only <- list(
    supplied = TRUE,
    off_item_pol = whep:::.fcd_empty_fs_off_polity(),
    off_polity = tibble::tibble(
      polity_code = "FRO-1800-2025",
      n_years = 1L,
      n_items = 1L,
      fishstat_off_t = 90
    )
  )
  res_off <- whep:::.fcd_build_by_polity(empty_active, fs_off_only, opts)
  testthat::expect_equal(nrow(res_off), 1L)
  testthat::expect_identical(res_off$polity_code, "FRO-1800-2025")
  testthat::expect_false(res_off$in_cbs)
  testthat::expect_equal(res_off$fishstat_off_cbs_t, 90)
})
