# Offline tests for R/livestock_dressing_diag.R (eduaguilera/whep#1937).
# Zero network calls, zero WHEP_* reads, zero `<<-` assignments.

test_that("get_dressing_pct_catalog() covers every meat item in items_prim", {
  cat_all <- whep::get_dressing_pct_catalog()

  meat_cbs_codes <- whep::items_full$item_cbs_code[
    whep::items_full$Cat_1 == "Meat"
  ]
  expected_prim <- whep::items_prim[
    whep::items_prim$item_cbs_code %in% meat_cbs_codes,
    ,
    drop = FALSE
  ]

  expect_s3_class(cat_all, "tbl_df")
  expect_equal(nrow(cat_all), nrow(expected_prim))
  expect_setequal(
    cat_all$item_prod_code,
    as.character(expected_prim$item_prod_code)
  )

  # Every item_cbs_code and item_cbs matches items_prim verbatim.
  m_ref <- match(
    cat_all$item_prod_code,
    as.character(expected_prim$item_prod_code)
  )
  expect_identical(
    cat_all$item_cbs_code,
    as.integer(expected_prim$item_cbs_code[m_ref])
  )
  expect_identical(
    cat_all$item_cbs,
    as.character(expected_prim$item_cbs[m_ref])
  )

  # Sourced values sit strictly in (0, 1) with min <= point <= max.
  sourced <- cat_all[!is.na(cat_all$dressing_pct), , drop = FALSE]
  expect_equal(nrow(sourced), 16L)
  expect_true(all(sourced$dressing_pct > 0 & sourced$dressing_pct < 1))
  expect_true(all(sourced$dressing_pct_min <= sourced$dressing_pct + 1e-12))
  expect_true(all(sourced$dressing_pct <= sourced$dressing_pct_max + 1e-12))
  expect_true(all(sourced$n_geo_units >= 1L))
  expect_false(any(is.na(sourced$source) | sourced$source == "none"))

  # Peer-reviewed tier carries verified DOIs and distinct coverage_status.
  peer <- cat_all[
    cat_all$coverage_status == "sourced_peer_reviewed",
    ,
    drop = FALSE
  ]
  expect_setequal(
    peer$species,
    c("Asses", "Mules", "Camelids, other", "Rodents, other")
  )
  expect_true(all(grepl("^10\\.", peer$doi)))

  # Unsourced heterogeneous/wild categories stay explicit NA.
  uns <- cat_all[cat_all$coverage_status == "unsourced", , drop = FALSE]
  expect_setequal(
    uns$species,
    c("Pigeons and other birds", "Game", "Other meat nec", "Snails")
  )
  expect_true(all(is.na(uns$dressing_pct)))
  expect_true(all(uns$n_geo_units == 0L))
})

test_that("get_dressing_pct_catalog() respects peer-reviewed and unsourced flags", {
  no_peer <- whep::get_dressing_pct_catalog(include_peer_reviewed = FALSE)
  expect_equal(nrow(no_peer), 20L)
  expect_equal(sum(no_peer$coverage_status == "sourced"), 12L)
  expect_equal(sum(no_peer$coverage_status == "unsourced"), 8L)

  four <- no_peer[
    no_peer$species %in%
      c("Asses", "Mules", "Camelids, other", "Rodents, other"),
    ,
    drop = FALSE
  ]
  expect_true(all(is.na(four$dressing_pct)))
  expect_true(all(four$coverage_status == "unsourced"))

  # Matches get_carcass_dressing_pct() global medians on all 12 sourced species.
  gf_glob <- whep::get_carcass_dressing_pct(source = "gleam_fao")
  gf_glob <- gf_glob[
    !is.na(gf_glob$polity_code) & gf_glob$polity_code == "GLOBAL",
    ,
    drop = FALSE
  ]
  s12 <- no_peer[no_peer$coverage_status == "sourced", , drop = FALSE]
  m_gf <- match(s12$species, gf_glob$species)
  expect_equal(s12$dressing_pct, gf_glob$dressing_pct[m_gf], tolerance = 1e-12)

  # include_unsourced = FALSE filters out unsourced rows cleanly.
  only_16 <- whep::get_dressing_pct_catalog(
    include_peer_reviewed = TRUE,
    include_unsourced = FALSE
  )
  only_12 <- whep::get_dressing_pct_catalog(
    include_peer_reviewed = FALSE,
    include_unsourced = FALSE
  )
  expect_equal(nrow(only_16), 16L)
  expect_equal(nrow(only_12), 12L)
  expect_false(anyNA(only_16$dressing_pct))
  expect_false(anyNA(only_12$dressing_pct))
})

test_that("get_dressing_pct_catalog(granularity = 'studies') reconciles with medians", {
  studies <- whep::get_dressing_pct_catalog(granularity = "studies")
  expect_s3_class(studies, "tbl_df")
  expect_equal(nrow(studies), 10L)
  expect_true(all(studies$dressing_pct > 0 & studies$dressing_pct < 1))
  expect_true(all(grepl("^10\\.", studies$doi)))

  # Each species summary median matches the median of its verified study rows.
  cat_peer <- whep::get_dressing_pct_catalog(
    species = c("Asses", "Mules", "Camelids, other", "Rodents, other")
  )
  for (sp in cat_peer$species) {
    sub_vals <- studies$dressing_pct[studies$species == sp]
    row_val <- cat_peer$dressing_pct[cat_peer$species == sp]
    expect_equal(row_val, round(stats::median(sub_vals), 4), tolerance = 1e-12)
  }

  # Filtering studies by species aliases works cleanly.
  donkey_st <- whep::get_dressing_pct_catalog(
    species = "Donkeys",
    granularity = "studies"
  )
  expect_equal(nrow(donkey_st), 5L)
  expect_true(all(donkey_st$species == "Asses"))
})

test_that("get_dressing_pct_catalog() validates arguments and aliases", {
  aliased <- whep::get_dressing_pct_catalog(
    species = c("Buffalo", "Swine", "Llamas", "Game", "Pigeons")
  )
  expect_setequal(
    aliased$species,
    c(
      "Buffaloes",
      "Pigs",
      "Camelids, other",
      "Game",
      "Pigeons and other birds"
    )
  )
  pig_row <- aliased[aliased$species == "Pigeons and other birds", ]
  expect_true(is.na(pig_row$dressing_pct))
  expect_equal(pig_row$coverage_status, "unsourced")

  expect_error(
    whep::get_dressing_pct_catalog(species = "Unicorn"),
    class = "whep_error_unknown_species"
  )
  expect_error(
    whep::get_dressing_pct_catalog(species = character(0)),
    class = "whep_error_invalid_argument"
  )
  expect_error(
    whep::get_dressing_pct_catalog(species = c("Cattle", NA_character_)),
    class = "whep_error_invalid_argument"
  )
  expect_error(
    whep::get_dressing_pct_catalog(include_peer_reviewed = "yes"),
    class = "whep_error_invalid_argument"
  )
  expect_error(
    whep::get_dressing_pct_catalog(include_unsourced = NA),
    class = "whep_error_invalid_argument"
  )
  expect_error(
    whep::get_dressing_pct_catalog(granularity = "bad"),
    "must be one of"
  )
})

test_that("diagnose_dressing_percentages() runs full static package audit", {
  res <- whep::diagnose_dressing_percentages()

  expect_type(res, "list")
  expect_named(
    res,
    c(
      "source_audit",
      "gleam_system_spread",
      "item_coverage",
      "live_weight_shift",
      "weight_gain_shift",
      "cliff_rows",
      "energy_shift",
      "summary"
    )
  )
  expect_null(res$live_weight_shift)
  expect_null(res$weight_gain_shift)
  expect_null(res$cliff_rows)
  expect_null(res$energy_shift)

  # Four WHEP locations audited live against package objects.
  sa <- res$source_audit
  expect_equal(nrow(sa), 4L)
  expect_equal(
    sa$location,
    c(
      "biomass_coefs$Carcass_to_LW",
      "gleam_dressing_percentages",
      "livestock_bridge",
      "energy_co2_extension"
    )
  )
  expect_equal(sa$n_non_na[1L], 0L)
  expect_equal(sa$status[1L], "empty_placeholder")
  expect_equal(sa$n_na[2L], 2L)

  # Production-system spread surfaces Cattle Dairy vs Beef, Chicken Layers vs
  # Broilers, and Pigs Backyard vs Industrial vs energy_co2_extension.
  gs <- res$gleam_system_spread
  expect_true(nrow(gs) >= 10L)
  pig_ind <- gs[gs$species == "Pigs" & gs$production_system == "Industrial", ]
  pig_by <- gs[gs$species == "Pigs" & gs$production_system == "Backyard", ]
  expect_equal(pig_ind$mean_dressing_pct, 0.75, tolerance = 1e-12)
  expect_equal(pig_by$mean_dressing_pct, 0.65, tolerance = 1e-12)
  expect_lt(pig_ind$energy_ext_median, pig_ind$bridge_global_median)

  # Summary flags exact counts and Policy 18 untouched defaults.
  sm <- res$summary
  expect_equal(nrow(sm), 1L)
  expect_equal(sm$n_biomass_coefs_non_na, 0L)
  expect_equal(sm$n_gleam_na_rows, 2L)
  expect_equal(sm$n_meat_items_total, 20L)
  expect_equal(sm$n_covered_legacy, 5L)
  expect_equal(sm$n_covered_gleam, 6L)
  expect_equal(sm$n_covered_gleam_fao, 12L)
  expect_equal(sm$n_covered_with_peer, 16L)
  expect_equal(sm$n_unsourced, 4L)
  expect_equal(sm$n_bridge_untagged_minor, 5L)
  expect_true(sm$ipcc_table_10_1_fixed)
  expect_identical(sm$default_bridge_source, "legacy")
})

test_that("diagnose_dressing_percentages() detects birth-weight cliff and conserves energy", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
    2020L, "DEU-1990-2025", 961L,           "961",           NA_character_,   "heads",  1000,
    2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "tonnes", 320,
    2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "t_head", 0.320,
    2020L, "NGA-1961-2025", 961L,           "961",           NA_character_,   "heads",  1000,
    2020L, "NGA-1961-2025", 2731L,          "867",           "961",           "tonnes", 130,
    2020L, "NGA-1961-2025", 2731L,          "867",           "961",           "t_head", 0.130,
    2020L, "IND-1949-2025", 946L,           "946",           NA_character_,   "heads",  5000,
    2020L, "IND-1949-2025", 2731L,          "947",           "946",           "tonnes", 103.5,
    2020L, "IND-1949-2025", 2731L,          "947",           "946",           "t_head", 0.0207,
    2020L, "BLZ-1981-2025", 976L,           "976",           NA_character_,   "heads",  500,
    2020L, "BLZ-1981-2025", 2732L,          "977",           "976",           "tonnes", 0.92,
    2020L, "BLZ-1981-2025", 2732L,          "977",           "976",           "t_head", 0.00184,
    2020L, "USA-1959-2025", 976L,           "976",           NA_character_,   "heads",  500,
    2020L, "USA-1959-2025", 2732L,          "977",           "976",           "tonnes", 15,
    2020L, "USA-1959-2025", 2732L,          "977",           "976",           "t_head", 0.030,
    2020L, "BEL-1831-2025", 1049L,          "1049",          NA_character_,   "heads",  400,
    2020L, "BEL-1831-2025", 2733L,          "1035",          "1049",          "tonnes", 38,
    2020L, "BEL-1831-2025", 2733L,          "1035",          "1049",          "t_head", 0.095,
    2020L, "IRN-1828-2025", 1068L,          "1068",          NA_character_,   "heads",  200,
    2020L, "IRN-1828-2025", 2734L,          "1069",          "1068",          "tonnes", 10,
    2020L, "IRN-1828-2025", 2734L,          "1069",          "1068",          "t_head", 0.002,
    2020L, "CHN-1949-2025", 2735L,          "1108",          "1107",          "tonnes", 5,
    2020L, "PER-1942-2025", 2735L,          "1158",          "1157",          "tonnes", 4,
    2020L, "EGY-1979-2025", 2735L,          "1089",          NA_character_,   "tonnes", 3,
    2020L, "DEU-1990-2025", 2735L,          "1163",          "1190",          "tonnes", 2
  )

  res <- whep::diagnose_dressing_percentages(prod, include_energy = TRUE)

  # 1. Exact birth-weight cliff detection in both directions.
  cl <- res$cliff_rows
  expect_equal(nrow(cl), 2L)
  ind_cl <- cl[cl$polity_code == "IND-1949-2025", ]
  blz_cl <- cl[cl$polity_code == "BLZ-1981-2025", ]
  expect_equal(ind_cl$cliff_direction, "na_to_positive")
  expect_lt(ind_cl$lw_legacy_kg, 40)
  expect_gt(ind_cl$lw_gleam_fao_kg, 40)
  expect_true(is.na(ind_cl$wg_legacy_kg_day))
  expect_gt(ind_cl$wg_gleam_fao_kg_day, 0)

  expect_equal(blz_cl$cliff_direction, "positive_to_na")
  expect_gt(blz_cl$lw_legacy_kg, 4)
  expect_lt(blz_cl$lw_gleam_fao_kg, 4)
  expect_gt(blz_cl$wg_legacy_kg_day, 0)
  expect_true(is.na(blz_cl$wg_gleam_fao_kg_day))

  # 2. weight_gain_shift separates paired continuous rows from cliff rows.
  wg <- res$weight_gain_shift
  buf_wg <- wg[wg$species == "Buffalo", ]
  expect_equal(buf_wg$n_rows, 1L)
  expect_equal(buf_wg$n_paired_continuous, 0L)
  expect_equal(buf_wg$n_crossed_cliff, 1L)
  expect_equal(buf_wg$n_below_bw_legacy, 1L)
  expect_equal(buf_wg$n_below_bw_gleam_fao, 0L)

  cat_wg <- wg[wg$species == "Cattle, non-dairy", ]
  expect_equal(cat_wg$n_paired_continuous, 2L)
  expect_equal(cat_wg$n_crossed_cliff, 0L)

  # Poultry/minor species without fattening parameters are not counted as
  # below birth weight even though weight_gain_kg_day is NA.
  duck_wg <- wg[wg$species == "Ducks", ]
  expect_equal(duck_wg$n_rows, 1L)
  expect_equal(duck_wg$n_below_bw_legacy, 0L)
  expect_equal(duck_wg$n_below_bw_gleam_fao, 0L)
  expect_equal(duck_wg$dp_gleam_fao_mean, 0.80, tolerance = 1e-12)

  # 3. Live-weight conversion audit satisfies carcass / eff_dp == lw invariant
  #    and reflects tiered minor-species coverage cleanly.
  lw <- res$live_weight_shift
  ok_gf <- lw[!is.na(lw$lw_gleam_fao_tonnes), ]
  expect_equal(
    ok_gf$carcass_tonnes / ok_gf$eff_dp_gleam_fao,
    ok_gf$lw_gleam_fao_tonnes,
    tolerance = 1e-12
  )
  duck_lw <- lw[lw$species == "Ducks", ]
  expect_true(is.na(duck_lw$lw_legacy_tonnes))
  expect_equal(duck_lw$lw_gleam_fao_tonnes, 10 / 0.80, tolerance = 1e-12)

  ass_lw <- lw[lw$species == "Asses", ]
  expect_true(is.na(ass_lw$lw_gleam_fao_tonnes))
  expect_equal(ass_lw$lw_with_peer_tonnes, 5 / 0.537, tolerance = 1e-12)

  game_lw <- lw[lw$species == "Game", ]
  expect_true(is.na(game_lw$lw_legacy_tonnes))
  expect_true(is.na(game_lw$lw_gleam_fao_tonnes))
  expect_true(is.na(game_lw$lw_with_peer_tonnes))

  # Regression guard: "Pigeons and other birds" must stay NA (never match
  # unanchored `pig` regex -> Pigs 0.75).
  pig_lw <- lw[lw$species == "Pigeons and other birds", ]
  expect_true(is.na(pig_lw$lw_legacy_tonnes))
  expect_true(is.na(pig_lw$lw_gleam_fao_tonnes))
  expect_true(is.na(pig_lw$lw_with_peer_tonnes))

  # 4. Tier 2 energy decomposition obeys exact additive conservation:
  #    continuous + cliff_crossed == total for every species.
  en <- res$energy_shift
  expect_gt(nrow(en), 0L)
  for (sp in unique(en$species)) {
    sub <- en[en$species == sp, ]
    tot <- sub[sub$regime == "total", ]
    parts <- sub[sub$regime != "total", ]
    expect_equal(
      sum(parts$ne_growth_legacy_pj),
      tot$ne_growth_legacy_pj,
      tolerance = 1e-12
    )
    expect_equal(
      sum(parts$ne_growth_gleam_fao_pj),
      tot$ne_growth_gleam_fao_pj,
      tolerance = 1e-12
    )
    expect_equal(
      sum(parts$ge_delta_pj),
      tot$ge_delta_pj,
      tolerance = 1e-12
    )
  }

  # India Buffalo cliff-crossed NE_growth collapses under gleam_fao.
  buf_cl_en <- en[en$species == "Buffalo" & en$regime == "cliff_crossed", ]
  expect_equal(nrow(buf_cl_en), 1L)
  expect_lt(buf_cl_en$ne_growth_delta_pj, 0)
  expect_lt(buf_cl_en$ne_growth_pct_chg, -90)

  # Summary tonnage shares strictly increase across tiers.
  sm <- res$summary
  expect_equal(sm$n_cliff_crossed_rows, 2L)
  expect_lt(sm$meat_share_legacy_pct, sm$meat_share_gleam_fao_pct)
  expect_lt(sm$meat_share_gleam_fao_pct, sm$meat_share_with_peer_pct)
  expect_lt(sm$meat_share_with_peer_pct, 100)
})

test_that("diagnose_dressing_percentages() handles meat_yield input and 0 rows", {
  direct <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~meat_yield_t_head, ~heads,
    2020L, "DEU-1990-2025", 961L,           0.320,              1000,
    2020L, "IND-1949-2025", 946L,           0.0207,             5000
  )
  res <- whep::diagnose_dressing_percentages(direct)
  expect_null(res$live_weight_shift)
  expect_null(res$energy_shift)
  expect_equal(nrow(res$weight_gain_shift), 2L)
  expect_equal(nrow(res$cliff_rows), 1L)
  expect_equal(res$cliff_rows$polity_code, "IND-1949-2025")

  # Zero-row production and meat-yield tables do not crash.
  empty_prod <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    item_prod_code = character(),
    live_anim_code = character(),
    unit = character(),
    value = double()
  )
  res_ep <- whep::diagnose_dressing_percentages(
    empty_prod,
    include_energy = TRUE
  )
  expect_equal(nrow(res_ep$live_weight_shift), 0L)
  expect_equal(nrow(res_ep$weight_gain_shift), 0L)
  expect_equal(nrow(res_ep$cliff_rows), 0L)
  expect_equal(nrow(res_ep$energy_shift), 0L)

  res_ey <- whep::diagnose_dressing_percentages(direct[0, ])
  expect_equal(nrow(res_ey$weight_gain_shift), 0L)
  expect_equal(nrow(res_ey$cliff_rows), 0L)
})

test_that("diagnose_dressing_percentages() preserves whep_carry_access provenance", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
    2020L, "DEU-1990-2025", 961L,           "961",           NA_character_,   "heads",  1000,
    2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "tonnes", 320,
    2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "t_head", 0.320
  )

  res_pub <- whep::diagnose_dressing_percentages(prod, include_energy = TRUE)
  for (nm in names(res_pub)) {
    expect_null(attr(res_pub[[nm]], "whep_access"))
  }

  prod_restr <- whep:::.mark_access(prod, "restricted")
  res_restr <- whep::diagnose_dressing_percentages(
    prod_restr,
    include_energy = TRUE
  )
  for (nm in names(res_restr)) {
    expect_identical(
      whep::whep_data_access(res_restr[[nm]]),
      "restricted",
      info = nm
    )
  }
})

test_that("diagnose_dressing_percentages() validates arguments and Policy 18", {
  expect_error(
    whep::diagnose_dressing_percentages(data = "not_a_df"),
    class = "whep_error_invalid_argument"
  )
  expect_error(
    whep::diagnose_dressing_percentages(data = tibble::tibble(a = 1)),
    class = "whep_error_missing_column"
  )
  expect_error(
    whep::diagnose_dressing_percentages(include_peer_reviewed = 1),
    class = "whep_error_invalid_argument"
  )
  expect_error(
    whep::diagnose_dressing_percentages(include_energy = NA),
    class = "whep_error_invalid_argument"
  )
  expect_error(
    whep::diagnose_dressing_percentages(diet_quality = "Extreme"),
    "must be one of"
  )

  # Policy 18 guard: biomass_coefs$Carcass_to_LW remains empty and bridge
  # default stays "legacy".
  expect_equal(sum(!is.na(whep::biomass_coefs$Carcass_to_LW)), 0L)
  expect_identical(
    eval(formals(whep::prepare_livestock_emissions)$dressing_source)[1L],
    "legacy"
  )
})

test_that("pointblank column invariants hold on catalog and static audit", {
  testthat::skip_if_not_installed("pointblank")

  cat_tbl <- whep::get_dressing_pct_catalog()
  pointblank::expect_col_exists(
    cat_tbl,
    columns = c(
      "item_prod_code",
      "species",
      "dressing_pct",
      "coverage_status",
      "source_tier",
      "doi"
    )
  )
  pointblank::expect_col_vals_in_set(
    cat_tbl,
    columns = "coverage_status",
    set = c("sourced", "sourced_peer_reviewed", "unsourced")
  )
  pointblank::expect_col_vals_in_set(
    cat_tbl,
    columns = "source_tier",
    set = c("gleam_3.0", "fao_tcf_2000", "peer_reviewed", "none")
  )
  pointblank::expect_col_vals_not_null(
    cat_tbl,
    columns = c("item_prod_code", "species", "coverage_status", "source_tier")
  )
})

test_that("get_dressing_pct_catalog() rejects pigeon-pea and horse-bean crop labels", {
  crop_traps <- c(
    "Pigeon peas, dry",
    "Pigeon peas",
    "Pigeon pea",
    "pigeonpea",
    "pigeonpeas",
    "Pigeon-pea",
    "Pigeonhole",
    "Broad beans and horse beans, dry",
    "Broad beans and horse beans, green",
    "Broad beans, horse beans, dry",
    "Horsebean",
    "Pigment",
    "Gooseberries"
  )
  for (lbl in crop_traps) {
    expect_error(
      whep::get_dressing_pct_catalog(species = lbl),
      class = "whep_error_unknown_species",
      info = lbl
    )
    expect_error(
      whep::get_dressing_pct_catalog(species = lbl, granularity = "studies"),
      class = "whep_error_unknown_species",
      info = paste0(lbl, " (studies)")
    )
  }

  # Legitimate pigeon and horse aliases still resolve cleanly.
  pigeon_aliases <- c(
    "Pigeon",
    "Pigeons",
    "pigeons",
    "Pigeons and other birds",
    "Pigeons, other birds",
    "Meat of pigeons",
    "Meat of pigeons and other birds n.e.c., fresh, chilled or frozen"
  )
  for (lbl in pigeon_aliases) {
    res <- whep::get_dressing_pct_catalog(species = lbl)
    expect_identical(res$species, "Pigeons and other birds", info = lbl)
    expect_true(is.na(res$dressing_pct), info = lbl)
    expect_identical(res$coverage_status, "unsourced", info = lbl)
  }

  for (lbl in c(
    "Horse",
    "Horses",
    "Horse meat",
    "Horse meat, fresh or chilled"
  )) {
    res <- whep::get_dressing_pct_catalog(species = lbl)
    expect_identical(res$species, "Horses", info = lbl)
  }
})

test_that("get_dressing_pct_catalog() matches zero crop labels across package vocabulary", {
  animal_cats <- c(
    "Live animals",
    "Meat",
    "Milk and products",
    "Eggs",
    "Animal fats",
    "Other animal products",
    "Draught",
    "Lactation"
  )
  non_an_full <- whep::items_full[!(whep::items_full$Cat_1 %in% animal_cats), ]
  non_an_bc <- whep::biomass_coefs[
    !(whep::biomass_coefs$Category %in%
      c("Milk", "Eggs", "Meat", "Solid", "Liquid", "Excreta", "Digestate")),
  ]
  crop_labels <- unique(stats::na.omit(c(
    whep::items_prod$item_prod_name[
      whep::items_prod$item_type == "crop_product"
    ],
    whep::cft_mapping$item_prod_name,
    whep::cft_mapping$cft_name,
    whep::crops_manure_n$Crop_name,
    non_an_full$item_cbs,
    non_an_full$proc,
    non_an_full$Name_biomass,
    non_an_full$FEDNA,
    non_an_bc$Name_biomass,
    non_an_bc$Equiv
  )))

  kw_pat <- paste0(
    "(?i)pigeon|pig|hog|swine|cattle|buffalo|sheep|goat|chicken|broiler|",
    "layer|hen|duck|geese|goose|turkey|rabbit|hare|camel|llama|alpaca|",
    "horse|mule|ass|donkey|rodent|game|snail"
  )
  suspect <- crop_labels[grepl(kw_pat, crop_labels, perl = TRUE)]
  expect_gt(length(suspect), 0L)

  for (lbl in suspect) {
    expect_error(
      whep::get_dressing_pct_catalog(species = lbl),
      class = "whep_error_unknown_species",
      info = lbl
    )
  }

  # All livestock items in animals_codes keep exact canonical mapping.
  ac_map <- c(
    "Asses" = "Asses",
    "Buffalo" = "Buffaloes",
    "Camelids, other" = "Camelids, other",
    "Camels" = "Camels",
    "Cattle, non-dairy" = "Cattle",
    "Cattle, dairy" = "Cattle",
    "Chickens, broilers" = "Chicken",
    "Chickens, layers" = "Chicken",
    "Ducks" = "Ducks",
    "Goats" = "Goats",
    "Horses" = "Horses",
    "Mules" = "Mules",
    "Pigs" = "Pigs",
    "Hogs" = "Pigs",
    "Rabbits and hares" = "Rabbits",
    "Rodents, other" = "Rodents, other",
    "Sheep" = "Sheep",
    "Turkeys" = "Turkeys",
    "Geese" = "Geese",
    "Game" = "Game"
  )
  for (nm in names(ac_map)) {
    res <- whep::get_dressing_pct_catalog(species = nm)
    expect_identical(res$species, unname(ac_map[[nm]]), info = nm)
  }
})

test_that("dressing catalog enforces physical bounds, deduplication, and disambiguation", {
  studies <- whep::get_dressing_pct_catalog(granularity = "studies")
  expect_true(all(studies$live_weight_kg > 0))
  expect_true(all(studies$carcass_weight_kg > 0))
  expect_true(all(studies$carcass_weight_kg < studies$live_weight_kg))
  expect_true(all(
    abs(
      studies$carcass_weight_kg / studies$live_weight_kg - studies$dressing_pct
    ) <
      0.01
  ))

  # Case-insensitive, whitespace-trimmed, deduplicated species filters.
  dedup <- whep::get_dressing_pct_catalog(
    species = c("Cattle", "cattle", "  CATTLE  ")
  )
  expect_equal(nrow(dedup), 1L)
  expect_identical(dedup$species, "Cattle")

  # Peer-reviewed species excluded when both peer-reviewed and unsourced off.
  empty_peer <- whep::get_dressing_pct_catalog(
    species = "Asses",
    include_peer_reviewed = FALSE,
    include_unsourced = FALSE
  )
  expect_equal(nrow(empty_peer), 0L)
  expect_identical(
    names(empty_peer),
    names(whep::get_dressing_pct_catalog())
  )

  # granularity = "studies" rejects species absent from the peer-reviewed tier.
  expect_error(
    whep::get_dressing_pct_catalog(species = "Cattle", granularity = "studies"),
    class = "whep_error_unknown_species"
  )
  expect_error(
    whep::get_dressing_pct_catalog(
      species = "Pigeons",
      granularity = "studies"
    ),
    class = "whep_error_unknown_species"
  )

  # Strict species disambiguation: guinea pig never maps to Pigs, camelids
  # never borrow Camels, minor poultry stay mutually distinct, equids distinct.
  disambig <- c(
    "Guinea pig" = "Rodents, other",
    "guinea-pigs" = "Rodents, other",
    "Alpaca" = "Camelids, other",
    "Camels" = "Camels",
    "Ducks" = "Ducks",
    "Geese" = "Geese",
    "Turkeys" = "Turkeys",
    "Chicken" = "Chicken",
    "Donkeys" = "Asses",
    "Mules" = "Mules",
    "Horses" = "Horses"
  )
  for (lbl in names(disambig)) {
    res <- whep::get_dressing_pct_catalog(species = lbl)
    expect_identical(res$species, unname(disambig[[lbl]]), info = lbl)
  }
})

test_that("diagnose_dressing_percentages obeys scale linearity and share conservation", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
    2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "tonnes", 320,
    2020L, "IND-1949-2025", 2731L,          "947",           "946",           "tonnes", 100,
    2020L, "IRN-1828-2025", 2734L,          "1069",          "1068",          "tonnes", 20,
    2020L, "CHN-1949-2025", 2735L,          "1108",          "1107",          "tonnes", 10,
    2020L, "DEU-1990-2025", 2735L,          "1163",          "1190",          "tonnes", 5
  )
  scale_k <- 3.5
  prod_k <- dplyr::mutate(prod, value = .data$value * scale_k)

  d1 <- whep::diagnose_dressing_percentages(prod, include_peer_reviewed = TRUE)
  dk <- whep::diagnose_dressing_percentages(
    prod_k,
    include_peer_reviewed = TRUE
  )

  # Tonnage shares sum to 100% and match total carcass tonnes across tables.
  expect_equal(sum(d1$item_coverage$meat_share_pct), 100, tolerance = 1e-12)
  expect_equal(
    sum(d1$item_coverage$meat_tonnes),
    d1$summary$meat_tonnes_total,
    tolerance = 1e-12
  )
  expect_equal(
    sum(d1$live_weight_shift$carcass_tonnes),
    d1$summary$meat_tonnes_total,
    tolerance = 1e-12
  )

  # Scale linearity: extensive quantities scale by k; ratios & shares stay fixed.
  lw1 <- d1$live_weight_shift
  lwk <- dk$live_weight_shift
  expect_identical(lw1$species, lwk$species)
  expect_equal(lwk$carcass_tonnes, lw1$carcass_tonnes * scale_k)
  expect_equal(lwk$lw_legacy_tonnes, lw1$lw_legacy_tonnes * scale_k)
  expect_equal(lwk$lw_gleam_fao_tonnes, lw1$lw_gleam_fao_tonnes * scale_k)
  expect_equal(lwk$lw_with_peer_tonnes, lw1$lw_with_peer_tonnes * scale_k)
  expect_equal(lwk$lw_delta_tonnes, lw1$lw_delta_tonnes * scale_k)
  expect_equal(lwk$eff_dp_legacy, lw1$eff_dp_legacy)
  expect_equal(lwk$eff_dp_gleam_fao, lw1$eff_dp_gleam_fao)
  expect_equal(lwk$eff_dp_with_peer, lw1$eff_dp_with_peer)
  expect_equal(lwk$lw_pct_change, lw1$lw_pct_change)
  expect_equal(
    dk$item_coverage$meat_share_pct,
    d1$item_coverage$meat_share_pct
  )
  expect_equal(
    dk$summary$lw_shift_legacy_sp_pct,
    d1$summary$lw_shift_legacy_sp_pct
  )

  # Algebraic live-weight delta and percentage-change identities.
  has_both <- !is.na(lw1$lw_legacy_tonnes) & !is.na(lw1$lw_gleam_fao_tonnes)
  expect_equal(
    lw1$lw_delta_tonnes[has_both],
    lw1$lw_gleam_fao_tonnes[has_both] - lw1$lw_legacy_tonnes[has_both],
    tolerance = 1e-12
  )
  expect_equal(
    lw1$lw_pct_change[has_both],
    100 * lw1$lw_delta_tonnes[has_both] / lw1$lw_legacy_tonnes[has_both],
    tolerance = 1e-12
  )

  # include_peer_reviewed = FALSE leaves peer-reviewed species NA in lw_with_peer.
  d_nop <- whep::diagnose_dressing_percentages(
    prod,
    include_peer_reviewed = FALSE
  )
  expect_equal(d_nop$summary$n_unsourced, 8L)
  ass_nop <- d_nop$live_weight_shift[
    d_nop$live_weight_shift$species == "Asses",
  ]
  expect_true(is.na(ass_nop$lw_with_peer_tonnes))
  expect_identical(
    d_nop$live_weight_shift$lw_with_peer_tonnes,
    d_nop$live_weight_shift$lw_gleam_fao_tonnes
  )
})

test_that("diagnose_dressing_percentages handles minimal schemas, reporting_polity_code, and edge values", {
  # Production table with tonnes only (no year, polity_code, heads, or t_head).
  tonnes_only <- tibble::tribble(
    ~item_cbs_code, ~item_prod_code, ~unit,    ~value,
    2731L,          "867",           "tonnes", 100,
    2731L,          "867",           "tonnes", NA_real_,
    2732L,          "977",           "tonnes", 0
  )
  res_to <- whep::diagnose_dressing_percentages(
    tonnes_only,
    include_energy = TRUE
  )
  expect_equal(nrow(res_to$weight_gain_shift), 0L)
  expect_equal(nrow(res_to$cliff_rows), 0L)
  expect_equal(nrow(res_to$energy_shift), 0L)
  cat_lw <- res_to$live_weight_shift[
    res_to$live_weight_shift$species == "Cattle",
  ]
  expect_equal(cat_lw$carcass_tonnes, 100)
  expect_equal(cat_lw$eff_dp_legacy, 0.55)
  sh_lw <- res_to$live_weight_shift[
    res_to$live_weight_shift$species == "Sheep",
  ]
  expect_equal(sh_lw$carcass_tonnes, 0)
  expect_true(is.na(sh_lw$eff_dp_legacy))
  expect_true(is.na(sh_lw$lw_pct_change))

  # Production frame with reporting_polity_code and partial diet_quality + cliff.
  prod_rep <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value, ~diet_quality,
    2020L, "IND-1949-2025",        946L,           "946",           NA_character_,   "heads",  5000,   NA_character_,
    2020L, "IND-1949-2025",        2731L,          "947",           "946",           "tonnes", 103.5,  "",
    2020L, "IND-1949-2025",        2731L,          "947",           "946",           "t_head", 0.0207, NA_character_
  )
  res_rep_lo <- whep::diagnose_dressing_percentages(
    prod_rep,
    include_energy = TRUE,
    diet_quality = "Low"
  )
  res_rep_hi <- whep::diagnose_dressing_percentages(
    prod_rep,
    include_energy = TRUE,
    diet_quality = "High"
  )
  expect_equal(nrow(res_rep_lo$cliff_rows), 1L)
  expect_identical(res_rep_lo$cliff_rows$polity_code, "IND-1949-2025")
  expect_true("cliff_crossed" %in% res_rep_lo$energy_shift$regime)
  # Lower diet quality requires higher gross energy for the same net energy.
  ge_lo <- res_rep_lo$energy_shift$ge_legacy_pj[
    res_rep_lo$energy_shift$regime == "total"
  ]
  ge_hi <- res_rep_hi$energy_shift$ge_legacy_pj[
    res_rep_hi$energy_shift$regime == "total"
  ]
  expect_gt(ge_lo, ge_hi)

  # Minimal meat_yield input (no year, polity_code, heads) + 0/negative/NA yields.
  min_my <- tibble::tribble(
    ~item_cbs_code, ~meat_yield_t_head,
    946L,           0.0207,
    961L,           0.320,
    961L,           0,
    961L,           -0.1,
    961L,           NA_real_
  )
  expect_no_warning(res_my <- whep::diagnose_dressing_percentages(min_my))
  expect_equal(nrow(res_my$cliff_rows), 1L)
  expect_true(is.na(res_my$cliff_rows$year))
  expect_true(is.na(res_my$cliff_rows$polity_code))
  expect_equal(res_my$cliff_rows$heads, 1)
  cat_wg <- res_my$weight_gain_shift[
    res_my$weight_gain_shift$species == "Cattle, non-dairy",
  ]
  expect_equal(cat_wg$n_rows, 4L)
  expect_equal(cat_wg$n_paired_continuous, 1L)
  expect_equal(cat_wg$n_below_bw_legacy, 3L)
})

test_that("diagnose_dressing_percentages preserves data.table, provenance, and mocks cleanly", {
  prod_dt <- data.table::data.table(
    year = c(2020L, 2020L, 2020L),
    polity_code = c("DEU-1990-2025", "DEU-1990-2025", "DEU-1990-2025"),
    item_cbs_code = c(961L, 2731L, 2731L),
    item_prod_code = c("961", "867", "867"),
    live_anim_code = c(NA_character_, "961", "961"),
    unit = c("heads", "tonnes", "t_head"),
    value = c(1000, 320, 0.320)
  )
  dt_snap <- data.table::copy(prod_dt)
  res_dt <- whep::diagnose_dressing_percentages(prod_dt, include_energy = TRUE)
  expect_identical(prod_dt, dt_snap)
  for (tbl in res_dt) {
    if (!is.null(tbl)) {
      expect_s3_class(tbl, "tbl_df")
      expect_null(attr(tbl, ".internal.selfref"))
    }
  }

  # Restricted provenance propagates on meat_yield and 0-row production inputs.
  r_my <- whep::whep_carry_access(
    tibble::tribble(
      ~item_cbs_code, ~meat_yield_t_head,
      961L,           0.320
    ),
    tibble::tibble(data_access = "restricted")
  )
  res_rmy <- whep::diagnose_dressing_percentages(r_my)
  for (nm in names(res_rmy)) {
    if (!is.null(res_rmy[[nm]])) {
      expect_identical(
        whep::whep_data_access(res_rmy[[nm]]),
        "restricted",
        info = nm
      )
    }
  }

  r_emp <- whep::whep_carry_access(
    tibble::tibble(
      item_cbs_code = integer(),
      unit = character(),
      value = double()
    ),
    tibble::tibble(data_access = "restricted")
  )
  res_remp <- whep::diagnose_dressing_percentages(r_emp, include_energy = TRUE)
  for (nm in names(res_remp)) {
    if (!is.null(res_remp[[nm]])) {
      expect_identical(
        whep::whep_data_access(res_remp[[nm]]),
        "restricted",
        info = nm
      )
    }
  }

  # Mocked get_carcass_dressing_pct confirms catalog reads dynamically.
  base_gf <- whep::get_carcass_dressing_pct(source = "gleam_fao")
  pert_gf <- base_gf
  is_cat_glob <- !is.na(pert_gf$polity_code) &
    pert_gf$species == "Cattle" &
    pert_gf$polity_code == "GLOBAL"
  pert_gf$dressing_pct[is_cat_glob] <- 0.6123

  testthat::local_mocked_bindings(
    get_carcass_dressing_pct = function(source = "gleam_fao", ...) pert_gf
  )
  cat_pert <- whep::get_dressing_pct_catalog(species = "Cattle")
  expect_equal(cat_pert$dressing_pct, 0.6123, tolerance = 1e-12)
})

test_that("dressing diag handles unknown codes, Inf values, and duplicate heads cleanly", {
  # L1: Unknown item_cbs_code must not drop rows via NA == NA or emit n_rows = 0.
  unk_my <- tibble::tribble(
    ~item_cbs_code, ~meat_yield_t_head,
    961L,           0.320,
    9999L,          0.100,
    9999L,          0.200
  )
  res_unk <- whep::diagnose_dressing_percentages(unk_my)
  wgs <- res_unk$weight_gain_shift
  expect_true(all(wgs$n_rows > 0L))
  expect_identical(sum(wgs$n_rows), nrow(unk_my))
  expect_identical(wgs$n_rows[is.na(wgs$species)], 2L)

  # L2: Inf heads or Inf tonnage values must never poison means/shares with NaN.
  inf_my <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~meat_yield_t_head, ~heads,
    2020L, "DEU-1990-2025", 961L,           0.320,              1000,
    2020L, "FRA-1919-2025", 961L,           0.280,              Inf
  )
  res_imy <- whep::diagnose_dressing_percentages(inf_my)
  expect_true(is.finite(res_imy$weight_gain_shift$wg_legacy_wt))
  expect_true(is.finite(res_imy$weight_gain_shift$wg_gleam_fao_wt))
  expect_false(any(is.nan(res_imy$weight_gain_shift$wg_pct_chg_paired)))

  inf_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
    2020L, "DEU-1990-2025", 2731L,          "867",           "961",           "tonnes", 320,
    2020L, "FRA-1919-2025", 2731L,          "867",           "961",           "tonnes", Inf,
    2020L, "IND-1949-2025", 2731L,          "947",           "946",           "tonnes", 100
  )
  res_ip <- whep::diagnose_dressing_percentages(inf_prod)
  expect_false(any(is.nan(res_ip$item_coverage$meat_share_pct)))
  expect_equal(sum(res_ip$item_coverage$meat_share_pct), 100, tolerance = 1e-12)
  lw <- res_ip$live_weight_shift
  expect_true(all(is.finite(lw$carcass_tonnes)))
  expect_false(any(is.nan(lw$lw_delta_tonnes)))
  expect_false(any(is.nan(lw$lw_pct_change)))
  expect_false(any(is.nan(lw$eff_dp_legacy)))
  expect_equal(lw$carcass_tonnes[lw$species == "Cattle"], 320)

  # L3: Duplicate heads rows on the same (year, polity_code, item_cbs_code) sum.
  dup_heads <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_prod_code, ~live_anim_code, ~unit,    ~value,
    2020L, "IND-1949-2025", 946L,           "946",           NA_character_,   "heads",  1000,
    2020L, "IND-1949-2025", 946L,           "946",           NA_character_,   "heads",  3000,
    2020L, "IND-1949-2025", 2731L,          "947",           "946",           "t_head", 0.0207
  )
  ext <- whep:::.dp_extract_meat_yields(dup_heads, mode = "production")
  expect_equal(ext$heads, 4000)
  res_dh <- whep::diagnose_dressing_percentages(dup_heads)
  expect_equal(res_dh$cliff_rows$heads, 4000)
})

test_that(".dp_extract_meat_yields excludes Eggs just like .extract_production_yields (#1937)", {
  egg_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2010L, "DEU-1990-2025", 1052L,          NA_integer_,     1052L,           "heads",  1000,
    2010L, "DEU-1990-2025", 2744L,          1052L,           1062L,           "t_head", 0.015
  )
  expect_null(
    whep:::.dp_extract_meat_yields(egg_only, mode = "production")
  )

  # Mixed table: Cattle (961) and Ducks (1068) meat yields survive; both Milk
  # (960/882) and Eggs (1052/1062) are excluded.
  mixed <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2010L, "DEU-1990-2025", 961L,           NA_integer_,     961L,            "heads",  500,
    2010L, "DEU-1990-2025", 2731L,          961L,            867L,            "t_head", 0.30,
    2010L, "DEU-1990-2025", 1068L,          NA_integer_,     1068L,           "heads",  200,
    2010L, "DEU-1990-2025", 2734L,          1068L,           1069L,           "t_head", 0.002,
    2010L, "DEU-1990-2025", 960L,           NA_integer_,     960L,            "heads",  400,
    2010L, "DEU-1990-2025", 2848L,          960L,            882L,            "t_head", 6.5,
    2010L, "DEU-1990-2025", 1052L,          NA_integer_,     1052L,           "heads",  1000,
    2010L, "DEU-1990-2025", 2744L,          1052L,           1062L,           "t_head", 0.015
  )
  ext <- whep:::.dp_extract_meat_yields(mixed, mode = "production")
  expect_identical(sort(ext$item_cbs_code), c(961L, 1068L))
  expect_false(1052L %in% ext$item_cbs_code)
  expect_false(960L %in% ext$item_cbs_code)

  res <- whep::diagnose_dressing_percentages(mixed)
  expect_false(1052L %in% res$cliff_rows$item_cbs_code)
  expect_identical(
    sort(unique(res$weight_gain_shift$species)),
    c("Cattle, non-dairy", "Ducks")
  )
})
