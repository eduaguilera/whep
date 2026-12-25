# Offline tests for opt-in depth-1 subnational livestock allocation (#1339)

.d1_native_fixture <- function() {
  # Country AAA has two provinces (A1, A2) sharing border cell (10.75, 40.25)
  # with Country BBB (held at level 0). Pasture and cropland patterns diverge
  # inside A1 so species_proxy, pasture_only, and pasture_cropland separate.
  list(
    livestock_data = tibble::tribble(
      ~year, ~polity_code,    ~species_group, ~heads, ~enteric_ch4_kt, ~manure_n_mg,
      2010L, "AAA-1900-2100", "cattle",        10000,            10.0,        500.0,
      2010L, "AAA-1900-2100", "pigs",           6000,             0.6,        180.0,
      2010L, "BBB-1900-2100", "cattle",         4000,             4.0,        200.0
    ),
    gridded_pasture = tibble::tribble(
      ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
      10.25, 40.25, 2010L,         700,           100,
      10.75, 40.25, 2010L,         200,           200,
      11.25, 40.25, 2010L,         300,           100,
      11.75, 40.25, 2010L,         500,           300
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      10.25, 40.25, 2010L,          100,
      10.75, 40.25, 2010L,          900,
      11.25, 40.25, 2010L,          600,
      11.75, 40.25, 2010L,          400
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac, ~polycell_id,
      10.25, 40.25, "AAA-1900-2100", "AAA-A1-1900-2100",     1L,             1.0, "A1@1",
      10.75, 40.25, "AAA-1900-2100", "AAA-A1-1900-2100",     1L,             0.5, "A1@2",
      10.75, 40.25, "AAA-1900-2100", "AAA-A2-1900-2100",     1L,             0.3, "A2@2",
      10.75, 40.25, "BBB-1900-2100", NA_character_,          0L,             0.2, "B@2",
      11.25, 40.25, "AAA-1900-2100", "AAA-A2-1900-2100",     1L,             1.0, "A2@3",
      11.75, 40.25, "BBB-1900-2100", NA_character_,          0L,             1.0, "B@4"
    ),
    admin_shares = tibble::tribble(
      ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,
      2010L, "AAA-1900-2100", "AAA-A1-1900-2100", "cattle",       "head_count",      7200,
      2010L, "AAA-1900-2100", "AAA-A2-1900-2100", "cattle",       "head_count",      1800,
      2010L, "AAA-1900-2100", "AAA-A1-1900-2100", "pigs",         "head_count",      1500,
      2010L, "AAA-1900-2100", "AAA-A2-1900-2100", "pigs",         "head_count",      4500
    )
  )
}

test_that("default level = 0L is bit-for-bit identical with no extra columns", {
  ld <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads, ~enteric_ch4_kt,
    2010L, "AAA-1900-2100", "cattle",        10000,            10.0,
    2010L, "AAA-1900-2100", "pigs",           6000,             0.6,
    2010L, "BBB-1900-2100", "cattle",         4000,             4.0
  )
  fix <- .d1_native_fixture()
  grid0 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 40.25, "AAA-1900-2100",             1.0,
    10.75, 40.25, "AAA-1900-2100",             0.8,
    10.75, 40.25, "BBB-1900-2100",             0.2,
    11.25, 40.25, "AAA-1900-2100",             1.0,
    11.75, 40.25, "BBB-1900-2100",             1.0
  )

  default_out <- suppressMessages(whep::build_gridded_livestock(
    ld,
    fix$gridded_pasture,
    fix$gridded_cropland,
    grid0
  ))
  explicit_l0 <- suppressMessages(whep::build_gridded_livestock(
    ld,
    fix$gridded_pasture,
    fix$gridded_cropland,
    grid0,
    admin_shares = NULL,
    level = 0L,
    province_weight = "species_proxy"
  ))

  expect_identical(explicit_l0, default_out)
  expect_false("allocation_level" %in% names(default_out))
  expect_false("method_livestock_spatial" %in% names(default_out))
  expect_false("level_polity_code" %in% names(default_out))
})

test_that("depth-1 allocation conserves national and province totals without cross-border leak", {
  fix <- .d1_native_fixture()
  out <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    admin_shares = fix$admin_shares,
    level = 1L
  ))

  # National conservation across every numeric column
  nat_check <- out |>
    dplyr::summarise(
      heads_out = sum(.data$heads),
      ch4_out = sum(.data$enteric_ch4_kt),
      n_out = sum(.data$manure_n_mg),
      .by = c("year", "polity_code", "species_group")
    ) |>
    dplyr::inner_join(
      fix$livestock_data,
      by = c("year", "polity_code", "species_group")
    )
  expect_equal(nrow(nat_check), nrow(fix$livestock_data))
  expect_equal(nat_check$heads_out, nat_check$heads, tolerance = 1e-12)
  expect_equal(nat_check$ch4_out, nat_check$enteric_ch4_kt, tolerance = 1e-12)
  expect_equal(nat_check$n_out, nat_check$manure_n_mg, tolerance = 1e-12)

  # Province totals rescale admin_sum (7200 + 1800 = 9000) onto national 10000:
  # A1 gets 80% = 8000, A2 gets 20% = 2000.
  cattle_prov <- out |>
    dplyr::filter(
      .data$polity_code == "AAA-1900-2100",
      .data$species_group == "cattle"
    ) |>
    dplyr::summarise(
      heads = sum(.data$heads),
      .by = c("year", "level_polity_code")
    ) |>
    dplyr::arrange(.data$level_polity_code)
  expect_equal(cattle_prov$heads, c(8000, 2000), tolerance = 1e-12)

  # Within A1, cattle follow pasture+rangeland * cell_area_frac:
  # cell (10.25): 800 * 1.0 = 800; cell (10.75): 400 * 0.5 = 200 -> 80/20 split
  a1_cattle <- out |>
    dplyr::filter(
      .data$level_polity_code == "AAA-A1-1900-2100",
      .data$species_group == "cattle"
    ) |>
    dplyr::arrange(.data$lon)
  expect_equal(a1_cattle$heads, c(8000 * 0.8, 8000 * 0.2), tolerance = 1e-12)

  # Provenance columns: AAA is constrained (1L), BBB is level-0 fallback (0L)
  aaa_rows <- dplyr::filter(out, .data$polity_code == "AAA-1900-2100")
  bbb_rows <- dplyr::filter(out, .data$polity_code == "BBB-1900-2100")
  expect_true(all(aaa_rows$allocation_level == 1L))
  expect_true(all(
    aaa_rows$method_livestock_spatial == "admin_shares_species_proxy"
  ))
  expect_true(all(bbb_rows$allocation_level == 0L))
  expect_true(all(bbb_rows$method_livestock_spatial == "national_proxy"))

  # Perturbing A1/A2 shares never leaks into neighbour BBB on shared border cell
  alt_shares <- dplyr::mutate(
    fix$admin_shares,
    value = dplyr::if_else(
      .data$level_polity_code == "AAA-A1-1900-2100",
      9000,
      100
    )
  )
  out_alt <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    admin_shares = alt_shares,
    level = 1L
  ))
  expect_identical(
    dplyr::filter(out_alt, .data$polity_code == "BBB-1900-2100") |>
      dplyr::arrange(.data$lon, .data$lat),
    dplyr::arrange(bbb_rows, .data$lon, .data$lat)
  )
})

test_that("partial coverage falls back to level 0 for unconstrained species and splits valued residuals", {
  fix <- .d1_native_fixture()
  # Only A1 reports cattle (4000 of 10000 national); pigs have no share at all.
  partial_shares <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,
    2010L, "AAA-1900-2100", "AAA-A1-1900-2100", "cattle",       "head_count",      4000
  )

  out <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    admin_shares = partial_shares,
    level = 1L
  ))

  # National conservation holds for every group
  totals <- out |>
    dplyr::summarise(
      heads_out = sum(.data$heads),
      .by = c("year", "polity_code", "species_group")
    ) |>
    dplyr::inner_join(
      fix$livestock_data,
      by = c("year", "polity_code", "species_group")
    )
  expect_equal(totals$heads_out, totals$heads, tolerance = 1e-12)

  # Cattle in AAA: A1 binds at 4000, A2 receives residual 6000
  aaa_cattle <- out |>
    dplyr::filter(
      .data$polity_code == "AAA-1900-2100",
      .data$species_group == "cattle"
    ) |>
    dplyr::summarise(
      heads = sum(.data$heads),
      alloc_lvl = unique(.data$allocation_level),
      .by = c("year", "level_polity_code")
    ) |>
    dplyr::arrange(.data$level_polity_code)
  expect_equal(aaa_cattle$heads, c(4000, 6000), tolerance = 1e-12)
  expect_identical(aaa_cattle$alloc_lvl, c(1L, 1L))

  # Pigs in AAA have no subnational share -> fall back to national weighting (0L)
  aaa_pigs <- dplyr::filter(
    out,
    .data$polity_code == "AAA-1900-2100",
    .data$species_group == "pigs"
  )
  expect_true(all(aaa_pigs$allocation_level == 0L))
  expect_true(all(aaa_pigs$method_livestock_spatial == "national_proxy"))
  expect_equal(sum(aaa_pigs$heads), 6000, tolerance = 1e-12)
})

test_that("consented shares-only sources respect full, partial, and unmatched-unit shares", {
  fix <- .d1_native_fixture()

  # 1. Partial shares-only (sum = 0.25 on A1): A1 keeps 0.25, A2 gets 0.75 residual
  sh_partial <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,  ~share,
    2010L, "AAA-1900-2100", "AAA-A1-1900-2100", "cattle",       "head_count",    NA_real_,   0.25
  )
  out_partial <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    admin_shares = sh_partial,
    level = 1L
  ))
  prov_partial <- out_partial |>
    dplyr::filter(
      .data$polity_code == "AAA-1900-2100",
      .data$species_group == "cattle"
    ) |>
    dplyr::summarise(
      heads = sum(.data$heads),
      .by = c("year", "level_polity_code")
    ) |>
    dplyr::arrange(.data$level_polity_code)
  expect_equal(prov_partial$heads, c(2500, 7500), tolerance = 1e-12)

  # 2. Complete shares (raw_share_sum = 1.0) where one reported unit has no
  # grid polygon (Argentina Chaco/Formosa + CABA shape): non-reporting A2 must
  # NOT absorb the unmapped province's share; matched A1 rescales to conserve.
  sh_unmatched <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,   ~share,
    2010L, "AAA-1900-2100", "AAA-A1-1900-2100", "cattle",       "head_count",    NA_real_,    0.9,
    2010L, "AAA-1900-2100", "AAA-GHOST-2100",   "cattle",       "head_count",    NA_real_,    0.1
  )
  expect_warning(
    out_unmatched <- suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = sh_unmatched,
      level = 1L
    )),
    class = "whep_livestock_unmatched_shares"
  )
  prov_unmatched <- out_unmatched |>
    dplyr::filter(
      .data$polity_code == "AAA-1900-2100",
      .data$species_group == "cattle"
    ) |>
    dplyr::summarise(
      heads = sum(.data$heads),
      .by = c("year", "level_polity_code")
    ) |>
    dplyr::arrange(.data$level_polity_code)
  expect_equal(prov_unmatched$heads, c(10000, 0), tolerance = 1e-12)
})

test_that("zero-weight province conserves province and national totals via cell_area_frac", {
  fix <- .d1_native_fixture()
  # Zero pasture on both of A2's cells (10.75 and 11.25), keep A1 cell (10.25) positive
  zero_pasture <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    10.25, 40.25, 2010L,         800,           200,
    10.75, 40.25, 2010L,           0,             0,
    11.25, 40.25, 2010L,           0,             0,
    11.75, 40.25, 2010L,         500,           300
  )

  expect_warning(
    out <- suppressMessages(whep::build_gridded_livestock(
      dplyr::filter(fix$livestock_data, .data$species_group == "cattle"),
      zero_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = dplyr::filter(
        fix$admin_shares,
        .data$species_group == "cattle"
      ),
      level = 1L
    )),
    class = "whep_livestock_zero_weight_unit"
  )

  # A1 gets 8000 strictly on (10.25, 40.25); A2 gets 2000 split across its own
  # cells (10.75 with frac 0.3, 11.25 with frac 1.0 -> 3/13 and 10/13).
  a2_cells <- out |>
    dplyr::filter(.data$level_polity_code == "AAA-A2-1900-2100") |>
    dplyr::arrange(.data$lon)
  expect_equal(
    a2_cells$heads,
    c(2000 * 0.3 / 1.3, 2000 * 1.0 / 1.3),
    tolerance = 1e-12
  )
  a1_cells <- dplyr::filter(out, .data$level_polity_code == "AAA-A1-1900-2100")
  expect_equal(sum(a1_cells$heads), 8000, tolerance = 1e-12)

  # National conservation exact even when ALL cells have zero pasture
  all_zero_past <- dplyr::mutate(zero_pasture, pasture_ha = 0, rangeland_ha = 0)
  expect_warning(
    out_all_zero <- suppressMessages(whep::build_gridded_livestock(
      dplyr::filter(
        fix$livestock_data,
        .data$polity_code == "AAA-1900-2100",
        .data$species_group == "cattle"
      ),
      all_zero_past,
      fix$gridded_cropland,
      dplyr::filter(fix$country_grid, .data$polity_code == "AAA-1900-2100"),
      admin_shares = dplyr::filter(
        fix$admin_shares,
        .data$species_group == "cattle"
      ),
      level = 1L
    )),
    class = "whep_livestock_zero_weight_unit"
  )
  expect_equal(sum(out_all_zero$heads), 10000, tolerance = 1e-12)
})

test_that("province_weight switches within-province cell weighting and stamps method_livestock_spatial", {
  fix <- .d1_native_fixture()

  run_pw <- function(pw) {
    suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = fix$admin_shares,
      level = 1L,
      province_weight = pw
    ))
  }

  out_sp <- run_pw("species_proxy")
  out_po <- run_pw("pasture_only")
  out_pc <- run_pw("pasture_cropland")

  # Look at A1 pigs (province total = 6000 * 1500/6000 = 1500).
  # Cell (10.25, frac 1.0): past+range=800, crop=100, sum=900
  # Cell (10.75, frac 0.5): past+range=400*0.5=200, crop=900*0.5=450, sum=650
  pick_a1_pigs <- function(df) {
    df |>
      dplyr::filter(
        .data$level_polity_code == "AAA-A1-1900-2100",
        .data$species_group == "pigs"
      ) |>
      dplyr::arrange(.data$lon)
  }

  sp <- pick_a1_pigs(out_sp)
  po <- pick_a1_pigs(out_po)
  pc <- pick_a1_pigs(out_pc)

  expect_equal(sp$heads, 1500 * c(100, 450) / 550, tolerance = 1e-12)
  expect_equal(po$heads, 1500 * c(800, 200) / 1000, tolerance = 1e-12)
  expect_equal(pc$heads, 1500 * c(900, 650) / 1550, tolerance = 1e-12)

  expect_setequal(sp$method_livestock_spatial, "admin_shares_species_proxy")
  expect_setequal(po$method_livestock_spatial, "admin_shares_pasture_only")
  expect_setequal(pc$method_livestock_spatial, "admin_shares_pasture_cropland")
})

test_that("depth-2 admin units roll up via polity_containment onto depth-1 grid units", {
  # FRA-67-1919-2025 + FRA-68-1919-2025 sit beneath FRA-ALS-1919-2025 in
  # whep::polity_containment (1919-2025).
  ld <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    2010L, "FRA-1919-2025", "cattle",        10000
  )
  grid <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~level_polity_code,  ~level, ~cell_area_frac,
    7.25, 48.25, "FRA-1919-2025", "FRA-ALS-1919-2025",     1L,             1.0,
    2.75, 48.75, "FRA-1919-2025", "FRA-77-1800-2025",      1L,             1.0
  )
  past <- tibble::tribble(
    ~lon, ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    7.25, 48.25, 2010L,         500,             0,
    2.75, 48.75, 2010L,         500,             0
  )
  crop <- dplyr::transmute(past, lon, lat, year, cropland_ha = 500)
  shares <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,
    2010L, "FRA-1919-2025", "FRA-67-1919-2025", "cattle",       "head_count",      2500,
    2010L, "FRA-1919-2025", "FRA-68-1919-2025", "cattle",       "head_count",      1500,
    2010L, "FRA-1919-2025", "FRA-77-1800-2025", "cattle",       "head_count",      6000
  )

  expect_no_warning(
    out <- suppressMessages(whep::build_gridded_livestock(
      ld,
      past,
      crop,
      grid,
      admin_shares = shares,
      level = 1L
    ))
  )
  by_u <- stats::setNames(out$heads, out$level_polity_code)
  expect_equal(unname(by_u[["FRA-ALS-1919-2025"]]), 4000, tolerance = 1e-12)
  expect_equal(unname(by_u[["FRA-77-1800-2025"]]), 6000, tolerance = 1e-12)
})

test_that("legacy area_code depth-1 grid works with helper_level1_grid fixture", {
  grid <- .level1_country_grid()
  past <- .level1_gridded_pasture()
  crop <- .level1_gridded_cropland()
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads,
    1974L,       900L, "cattle",         5000,
    1974L,       901L, "cattle",         2000,
    1975L,       900L, "cattle",         6000,
    1975L,       901L, "cattle",         2200
  )
  shares <- tibble::tribble(
    ~year, ~area_code, ~level_polity_code, ~species_group, ~indicator_used, ~value,
    1974L,       900L, "A-A1-1900-2100",   "cattle",       "head_count",      5000,
    1975L,       900L, "A-A1-1900-2100",   "cattle",       "head_count",      4200,
    1975L,       900L, "A-A2-1975-2100",   "cattle",       "head_count",      1800
  )

  out <- suppressWarnings(suppressMessages(whep::build_gridded_livestock(
    ld,
    past,
    crop,
    grid,
    years = c(1974L, 1975L),
    admin_shares = shares,
    level = 1L
  )))

  totals <- out |>
    dplyr::summarise(
      heads_out = sum(.data$heads),
      .by = c("year", "area_code", "species_group")
    ) |>
    dplyr::inner_join(ld, by = c("year", "area_code", "species_group"))
  expect_equal(totals$heads_out, totals$heads, tolerance = 1e-12)

  y75 <- out |>
    dplyr::filter(.data$year == 1975L, .data$area_code == 900L) |>
    dplyr::summarise(
      heads = sum(.data$heads),
      .by = c("year", "level_polity_code")
    ) |>
    dplyr::arrange(.data$level_polity_code)
  expect_equal(y75$heads, c(4200, 1800), tolerance = 1e-12)
  expect_true(all(out$allocation_level[out$area_code == 900L] == 1L))
  expect_true(all(out$allocation_level[out$area_code == 901L] == 0L))
})

test_that("level = 1L reads and resolves admin-shares pin when admin_shares is NULL", {
  fix <- .d1_native_fixture()
  mock_shares <- tibble::tribble(
    ~polity_code,    ~level_polity_code, ~level, ~item_prod_code, ~species_group, ~indicator_used, ~year, ~value, ~share,
    "AAA-1900-2100", "AAA-A1-1900-2100",     1L, NA_integer_,     "cattle",       "head_count",    2010L,   9000, NA_real_,
    "AAA-1900-2100", "AAA-A2-1900-2100",     1L, NA_integer_,     "cattle",       "head_count",    2010L,   1000, NA_real_
  ) |>
    dplyr::mutate(
      source = "mock_source",
      tier = 1L,
      grain = "admin1",
      concept_break = FALSE,
      nuts_version = NA_character_,
      source_native_id = .data$level_polity_code,
      source_native_name = .data$level_polity_code,
      source_id = "mock_source",
      source_version = NA_character_,
      recorded_at = "2026-01-01T00:00:00Z",
      treatment_year = "observed",
      treatment_value = NA_character_,
      value_flag = NA_character_
    )

  testthat::local_mocked_bindings(
    read_admin_shares = function(...) {
      list(
        shares = mock_shares,
        excluded = tibble::tibble(),
        not_shipped = character()
      )
    },
    .package = "whep"
  )

  out <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    level = 1L
  ))
  a_cattle <- out |>
    dplyr::filter(
      .data$polity_code == "AAA-1900-2100",
      .data$species_group == "cattle"
    ) |>
    dplyr::summarise(
      heads = sum(.data$heads),
      .by = c("year", "level_polity_code")
    ) |>
    dplyr::arrange(.data$level_polity_code)
  expect_equal(a_cattle$heads, c(9000, 1000), tolerance = 1e-12)

  # Empty pin aborts cleanly
  testthat::local_mocked_bindings(
    read_admin_shares = function(...) {
      list(
        shares = whep::admin_shares_prototype(),
        excluded = tibble::tibble(),
        not_shipped = "admin-shares"
      )
    },
    .package = "whep"
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      level = 1L
    ),
    class = "whep_livestock_no_admin_shares"
  )
})

test_that("depth-1 livestock validates arguments and handles failure branches", {
  fix <- .d1_native_fixture()
  grid0 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 40.25, "AAA-1900-2100",             1.0,
    11.75, 40.25, "BBB-1900-2100",             1.0
  )

  # Invalid level values
  for (bad_lvl in list(2L, -1L, 1.5, "1", NA_integer_)) {
    expect_error(
      whep::build_gridded_livestock(
        fix$livestock_data,
        fix$gridded_pasture,
        fix$gridded_cropland,
        fix$country_grid,
        level = bad_lvl
      ),
      class = "whep_livestock_invalid_level"
    )
  }

  # admin_shares supplied with level = 0L aborts
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      grid0,
      admin_shares = fix$admin_shares,
      level = 0L
    ),
    class = "whep_livestock_level_mismatch"
  )

  # Non-default province_weight under level = 0L warns
  expect_warning(
    suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      grid0,
      level = 0L,
      province_weight = "pasture_only"
    )),
    class = "whep_livestock_ignored_province_weight"
  )

  # Unknown province_weight aborts via rlang::arg_match
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = fix$admin_shares,
      level = 1L,
      province_weight = "cropland_only"
    ),
    class = "rlang_error"
  )

  # level = 1L on a level-0 country_grid aborts
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      grid0,
      admin_shares = fix$admin_shares,
      level = 1L
    ),
    class = "whep_livestock_depth_grid"
  )

  # Negative / NaN / measureless shares abort
  neg_shares <- dplyr::mutate(fix$admin_shares, value = c(-5, 10, 10, 10))
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = neg_shares,
      level = 1L
    ),
    class = "whep_livestock_invalid_shares"
  )
  nan_shares <- dplyr::mutate(fix$admin_shares, value = c(NaN, 10, 10, 10))
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = nan_shares,
      level = 1L
    ),
    class = "whep_livestock_invalid_shares"
  )

  # Duplicate share keys abort
  dup_shares <- dplyr::bind_rows(fix$admin_shares, fix$admin_shares[1L, ])
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = dup_shares,
      level = 1L
    ),
    class = "whep_livestock_duplicate_shares"
  )

  # Unresolved level_polity_code = NA row warns and drops without binding level 0
  na_unit <- dplyr::bind_rows(
    fix$admin_shares,
    tibble::tibble(
      year = 2010L,
      polity_code = "BBB-1900-2100",
      level_polity_code = NA_character_,
      species_group = "cattle",
      indicator_used = "head_count",
      value = 500
    )
  )
  expect_warning(
    out_na <- suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = na_unit,
      level = 1L
    )),
    class = "whep_livestock_unresolved_shares"
  )
  expect_true(all(
    out_na$allocation_level[out_na$polity_code == "BBB-1900-2100"] == 0L
  ))

  # All-zero reported shares while national heads > 0 warn and fall back to level 0
  zero_shares <- fix$admin_shares |>
    dplyr::filter(.data$species_group == "cattle") |>
    dplyr::mutate(value = 0)
  expect_warning(
    out_zero <- suppressMessages(whep::build_gridded_livestock(
      dplyr::filter(fix$livestock_data, .data$species_group == "cattle"),
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = zero_shares,
      level = 1L
    )),
    class = "whep_livestock_zero_admin_sum"
  )
  expect_true(all(out_zero$allocation_level == 0L))
  expect_equal(
    sum(out_zero$heads),
    sum(
      dplyr::filter(fix$livestock_data, .data$species_group == "cattle")$heads
    ),
    tolerance = 1e-12
  )

  # Crops-only admin_shares warns and falls back to level 0
  crop_only <- dplyr::mutate(
    fix$admin_shares,
    indicator_used = "area_harvested"
  )
  expect_warning(
    out_crop <- suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      admin_shares = crop_only,
      level = 1L
    )),
    class = "whep_livestock_no_head_count"
  )
  expect_true(all(out_crop$allocation_level == 0L))
})

test_that("depth-1 livestock supports proxy_method = glw3 and resolves competing sources", {
  fix <- .d1_native_fixture()
  ld_dairy <- fix$livestock_data |>
    dplyr::filter(.data$species_group == "cattle") |>
    dplyr::mutate(species_group = "cattle_dairy")
  sp_dairy <- tibble::tibble(
    species_group = "cattle_dairy",
    spatial_proxy = "pasture"
  )
  glw <- tibble::tribble(
    ~lon,  ~lat,  ~species_group, ~density, ~glw_variant,
    10.25, 40.25, "cattle_dairy",      1.0, "DA",
    10.75, 40.25, "cattle_dairy",      6.0, "DA",
    11.25, 40.25, "cattle_dairy",      2.0, "DA",
    11.75, 40.25, "cattle_dairy",      4.0, "DA"
  )

  # Competing sources: tier-2 admin2 beats tier-1 admin1 via resolve_admin_shares()
  base_cols <- list(
    level = 1L,
    item_prod_code = NA_integer_,
    indicator_used = "head_count",
    year = 2010L,
    share = NA_real_,
    concept_break = FALSE,
    nuts_version = NA_character_,
    source_native_name = NA_character_,
    source_version = NA_character_,
    recorded_at = "2026-01-01T00:00:00Z",
    treatment_year = "observed",
    treatment_value = NA_character_,
    value_flag = NA_character_
  )
  multi_src <- tibble::tribble(
    ~polity_code,    ~level_polity_code, ~species_group, ~value, ~source,      ~tier, ~grain,
    "AAA-1900-2100", "AAA-A1-1900-2100", "cattle_dairy",   5000, "coarse_src",   1L, "admin1",
    "AAA-1900-2100", "AAA-A2-1900-2100", "cattle_dairy",   5000, "coarse_src",   1L, "admin1",
    "AAA-1900-2100", "AAA-A1-1900-2100", "cattle_dairy",   7500, "fine_src",     2L, "admin2",
    "AAA-1900-2100", "AAA-A2-1900-2100", "cattle_dairy",   2500, "fine_src",     2L, "admin2"
  ) |>
    dplyr::mutate(
      !!!base_cols,
      source_native_id = .data$level_polity_code,
      source_id = .data$source
    )

  out <- suppressMessages(whep::build_gridded_livestock(
    ld_dairy,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    species_proxy = sp_dairy,
    glw_density = glw,
    proxy_method = "glw3",
    admin_shares = multi_src,
    level = 1L
  ))

  # Fine source (7500 / 2500) won; within A1, GLW3 * cell_area_frac weights are
  # (10.25: 1.0 * 1.0 = 1.0) vs (10.75: 6.0 * 0.5 = 3.0) -> 25% / 75%.
  a1 <- out |>
    dplyr::filter(.data$level_polity_code == "AAA-A1-1900-2100") |>
    dplyr::arrange(.data$lon)
  expect_equal(a1$heads, c(7500 * 0.25, 7500 * 0.75), tolerance = 1e-12)
  expect_setequal(out$method_livestock_proxy, "glw3_da")
})

test_that("cached proxy builds preserve parity on mismatched grids, epochs, and restricted inputs", {
  fix <- .d1_native_fixture()
  # Extend to two epochs and multiple species sharing proxy classes
  cg_epochs <- dplyr::bind_rows(
    dplyr::mutate(fix$country_grid, start_year = 2000L, end_year = 2010L),
    dplyr::mutate(fix$country_grid, start_year = 2010L, end_year = 2020L)
  )
  ld_multi <- dplyr::bind_rows(
    dplyr::mutate(fix$livestock_data, year = 2005L),
    dplyr::mutate(fix$livestock_data, year = 2010L),
    dplyr::mutate(
      dplyr::filter(fix$livestock_data, .data$species_group == "cattle"),
      year = 2005L,
      species_group = "buffalo",
      heads = .data$heads * 0.5,
      enteric_ch4_kt = .data$enteric_ch4_kt * 0.5
    ),
    dplyr::mutate(
      dplyr::filter(fix$livestock_data, .data$species_group == "cattle"),
      year = 2010L,
      species_group = "buffalo",
      heads = .data$heads * 0.5,
      enteric_ch4_kt = .data$enteric_ch4_kt * 0.5
    ),
    dplyr::mutate(
      dplyr::filter(fix$livestock_data, .data$species_group == "pigs"),
      year = 2010L,
      species_group = "other"
    )
  )
  # Mismatched (lon, lat) between pasture and cropland triggers merge fallback
  gp_multi <- dplyr::bind_rows(
    dplyr::mutate(fix$gridded_pasture, year = 2005L),
    fix$gridded_pasture
  ) |>
    dplyr::filter(!(.data$lon == 11.75 & .data$year == 2010L))
  gc_multi <- dplyr::bind_rows(
    dplyr::mutate(fix$gridded_cropland, year = 2005L),
    fix$gridded_cropland
  )
  sh_multi <- dplyr::bind_rows(
    dplyr::mutate(fix$admin_shares, year = 2005L),
    fix$admin_shares
  )
  # Mark admin_shares restricted to verify provenance propagation
  sh_restr <- whep:::.mark_restricted_derived(sh_multi)

  out <- suppressMessages(whep::build_gridded_livestock(
    livestock_data = ld_multi,
    gridded_pasture = gp_multi,
    gridded_cropland = gc_multi,
    country_grid = cg_epochs,
    admin_shares = sh_restr,
    level = 1L,
    province_weight = "pasture_cropland"
  ))

  # Restricted provenance propagates through fast path
  expect_identical(whep::whep_data_access(out), "restricted")

  # Exact conservation of heads and enteric_ch4_kt per (year, polity, group)
  agg <- out |>
    dplyr::summarise(
      heads = sum(.data$heads),
      enteric_ch4_kt = sum(.data$enteric_ch4_kt),
      .by = c("year", "polity_code", "species_group")
    ) |>
    dplyr::inner_join(
      ld_multi,
      by = c("year", "polity_code", "species_group"),
      suffix = c("_got", "_want")
    )
  expect_identical(nrow(agg), nrow(ld_multi))
  expect_equal(agg$heads_got, agg$heads_want, tolerance = 1e-12)
  expect_equal(
    agg$enteric_ch4_kt_got,
    agg$enteric_ch4_kt_want,
    tolerance = 1e-12
  )
})
