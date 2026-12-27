# Offline invariant and edge-case tests for Spanish typology classification,
# indicator panels, and exploratory typology plotting and panel helpers across
# typologies_spain, typologies_spain_plot, typology_panel_plot,
# land_use_typology_panel, typologies_spain_stacked_bar, and
# intensification_specialization_plot.

# Shared offline fixtures and helpers -----------------------------------------

.tp_load_analysis_env <- function(scripts) {
  analysis_dir <- testthat::test_path("..", "..", "inst", "analysis")
  paths <- file.path(analysis_dir, scripts)
  if (!all(file.exists(paths))) {
    testthat::skip("inst/analysis scripts are excluded from installed builds")
  }
  env <- new.env(parent = asNamespace("whep"))
  for (p in paths) {
    sys.source(p, envir = env)
  }
  env
}

.tp_base_classes <- function() {
  c(
    "Semi-natural agroecosystems",
    "Specialized cropping systems (intensive)",
    "Specialized cropping systems (extensive)",
    "Specialized livestock systems (intensive)",
    "Specialized livestock systems (extensive)",
    "Connected crop-livestock systems (intensive)",
    "Connected crop-livestock systems (extensive)",
    "Disconnected crop-livestock systems (intensive)",
    "Disconnected crop-livestock systems (extensive)"
  )
}

.tp_geom_classes <- function(plot) {
  unname(vapply(
    plot$layers,
    function(l) class(l$geom)[1L],
    character(1L)
  ))
}

.tp_ind_row <- function(
  p_sn = 10,
  p_cr = 50,
  a_ing = 100,
  s_sh = 0.2,
  c_pr = 15,
  l_dn = 0.2,
  i_fd = 0.2,
  f_sn = 0.2,
  l_fd = 0.2,
  m_sh = 0.2
) {
  tibble::tibble(
    production_seminatural = p_sn,
    production_crops = p_cr,
    animal_ingestion = a_ing,
    synthetic_share = s_sh,
    crop_productivity = c_pr,
    Livestock_density = l_dn,
    imported_feed_share = i_fd,
    feed_from_seminatural_share = f_sn,
    local_feed_share = l_fd,
    Manure_share = m_sh
  )
}

.tp_classify_one <- function(..., th = whep:::.typology_thresholds()) {
  whep:::.classify_typology_base(.tp_ind_row(...), th)$Typology_base[[1L]]
}

.tp_spain_flows <- function(years = c(1960, 2000)) {
  build_yr <- function(yr) {
    tibble::tribble(
      ~year, ~province_name, ~origin, ~destiny, ~box, ~mg_n,
      yr, "Lugo", "Cropland", "population_food", "Cropland", 60,
      yr, "Lugo", "Cropland", "population_food_inedible", "Cropland", 15,
      yr, "Lugo", "Cropland", "livestock_rum", "Cropland", 25,
      yr, "Lugo", "Outside", "livestock_rum", "Cropland", 10,
      yr, "Lugo", "Synthetic", "Cropland", "Cropland", 60,
      yr, "Lugo", "Livestock", "Cropland", "Cropland", 20,
      yr, "Lugo", "Fixation", "Cropland", "Cropland", 10,
      yr, "Lugo", "Deposition", "Cropland", "Cropland", 5,
      yr, "Lugo", "People", "Cropland", "Cropland", 5,
      yr, "Rioja", "semi_natural_agroecosystems", "livestock_rum", "SN", 90,
      yr, "Rioja", "Cropland", "population_food", "Cropland", 10,
      yr, "Rioja", "Deposition", "semi_natural_agroecosystems", "SN", 20,
      yr, "Araba", "Outside", "livestock_mono", "Livestock", 80,
      yr, "Araba", "Cropland", "livestock_mono", "Cropland", 10,
      yr, "Araba", "semi_natural_agroecosystems", "livestock_rum", "SN", 10,
      yr, "Araba", "Livestock", "export", "Livestock", 45,
      yr, "Araba", "Livestock", "Cropland", "Cropland", 15,
      yr, "Araba", "Synthetic", "Cropland", "Cropland", 15,
      yr, "Soria", "Outside", "population_food", "Cropland", 110,
      yr, "Soria", "Outside", "population_food_inedible", "Cropland", 20,
      yr, "Soria", "Cropland", "population_food", "Cropland", 30,
      yr, "Soria", "Cropland", "population_food_inedible", "Cropland", 10,
      yr, "Soria", "Fixation", "Cropland", "Cropland", 15,
      yr, "Teruel", "Cropland", "livestock_rum", "Cropland", 40,
      yr, "Teruel", "semi_natural_agroecosystems", "livestock_rum", "SN", 20,
      yr, "Teruel", "Outside", "livestock_mono", "Livestock", 20,
      yr, "Teruel", "Livestock", "Cropland", "Cropland", 40,
      yr, "Teruel", "Synthetic", "Cropland", "Cropland", 20,
      yr, "Teruel", "Deposition", "Cropland", "Cropland", 20,
      yr, "Teruel", "Livestock", "population_food", "Livestock", 25
    )
  }
  dplyr::bind_rows(lapply(years, build_yr))
}

.tp_spain_stock <- function(years = c(1960, 2000)) {
  build_yr <- function(yr) {
    tibble::tribble(
      ~Year, ~Province_name, ~Livestock_cat, ~item_prod, ~Stock_Number,
      yr, "Lugo", "Pigs", "Pigmeat", 200,
      yr, "Lugo", "Pigs", "Lard", 200,
      yr, "Lugo", "Pigs", "Offals", 200,
      yr, "Rioja", "Sheep", "Mutton", 100,
      yr, "Araba", "Cattle_milk", "Milk", 500,
      yr, "Araba", "Cattle_milk", "Hides", 500,
      yr, "Soria", "Goats", "Meat", 80,
      yr, "Teruel", "Cattle_meat", "Beef", 150
    )
  }
  dplyr::bind_rows(lapply(years, build_yr))
}

.tp_spain_npp <- function(years = c(1960, 2000)) {
  build_yr <- function(yr) {
    tibble::tribble(
      ~Year, ~Province_name, ~LandUse, ~Prod_MgN, ~Area_ygpit_ha,
      yr, "Lugo", "Cropland", 100, 1000,
      yr, "Lugo", "Forest_high", 40, 600,
      yr, "Lugo", "Forest_low", 10, 400,
      yr, "Rioja", "Cropland", 5, 500,
      yr, "Rioja", "Pasture_Shrubland", 30, 1500,
      yr, "Araba", "Cropland", 10, 500,
      yr, "Araba", "Dehesa", 20, 500,
      yr, "Soria", "Cropland", 0, 0,
      yr, "Soria", "Other", 10, 500,
      yr, "Teruel", "Cropland", 35, 1000,
      yr, "Teruel", "Pasture_Shrubland", 15, 500
    )
  }
  dplyr::bind_rows(lapply(years, build_yr))
}

.tp_write_mini_shp <- function(dir) {
  testthat::skip_if_not_installed("sf")

  mk_sq <- function(x0, y0) {
    coords <- matrix(
      c(x0, y0, x0 + 1, y0, x0 + 1, y0 + 1, x0, y0 + 1, x0, y0),
      ncol = 2L,
      byrow = TRUE
    )
    sf::st_polygon(list(coords))
  }

  provs <- sf::st_sf(
    name = c(
      "Lugo",
      "La Rioja",
      "Álava",
      "Soria",
      "Teruel",
      "Las Palmas",
      "Tenerife",
      "Illes Balears",
      "Paris"
    ),
    iso_a2 = c("ES", "ES", "ES", "ES", "ES", "ES", "ES", "ES", "FR"),
    geometry = sf::st_sfc(
      mk_sq(0, 0),
      mk_sq(1, 0),
      mk_sq(2, 0),
      mk_sq(3, 0),
      mk_sq(4, 0),
      mk_sq(5, 0),
      mk_sq(6, 0),
      mk_sq(7, 0),
      mk_sq(8, 0),
      crs = 4326L
    )
  )
  shp <- file.path(dir, "spain_inv.shp")
  sf::st_write(provs, shp, quiet = TRUE)
  shp
}

# Section 1: R/typologies_spain.R invariants ----------------------------------

testthat::test_that("typology tree is exhaustive and mutually exclusive", {
  th <- whep:::.typology_thresholds()
  grid <- tidyr::expand_grid(
    production_seminatural = c(0, 50, 120),
    production_crops = c(0, 50, 100),
    animal_ingestion = c(20, 100),
    synthetic_share = c(0, 0.4, 0.6),
    crop_productivity = c(5, 10, 30),
    Livestock_density = c(0.1, 0.28, 0.4),
    imported_feed_share = c(0.2, 0.7),
    feed_from_seminatural_share = c(0.2, 0.5),
    local_feed_share = c(0.2, 0.5, 0.7),
    Manure_share = c(0.2, 0.5, 0.7)
  )
  idx <- seq(1L, nrow(grid), by = 29L)
  sub_grid <- dplyr::bind_rows(
    grid[idx, ],
    .tp_ind_row(0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
    .tp_ind_row(
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_
    ),
    .tp_ind_row(p_sn = 150, p_cr = 100),
    .tp_ind_row(p_cr = 120, a_ing = 50, s_sh = 0.5, c_pr = 12),
    .tp_ind_row(p_cr = 120, a_ing = 50, s_sh = 0.3, c_pr = 8),
    .tp_ind_row(l_dn = 0.5, i_fd = 0.8, f_sn = 0.1),
    .tp_ind_row(l_dn = 0.28, i_fd = 0.8, f_sn = 0.1),
    .tp_ind_row(l_fd = 0.5, m_sh = 0.4, c_pr = 35),
    .tp_ind_row(l_fd = 0.5, m_sh = 0.4, c_pr = 20),
    .tp_ind_row(l_fd = 0.4, m_sh = 0.2),
    .tp_ind_row(l_fd = 0.7, m_sh = 0.2)
  )

  out <- whep:::.classify_typology_base(sub_grid, th)

  # Every row receives one non-NA base typology and never Urban systems.
  testthat::expect_identical(nrow(out), nrow(sub_grid))
  testthat::expect_false(anyNA(out$Typology_base))
  testthat::expect_true(all(out$Typology_base %in% .tp_base_classes()))
  testthat::expect_false("Urban systems" %in% out$Typology_base)

  # All 9 base typology classes are reachable on the synthetic grid.
  testthat::expect_setequal(unique(out$Typology_base), .tp_base_classes())

  # Mutual exclusivity of the semi-natural top-priority rule.
  non_na <- !is.na(out$production_seminatural) & !is.na(out$production_crops)
  is_sn <- non_na & (out$production_seminatural > out$production_crops)
  testthat::expect_true(all(
    out$Typology_base[is_sn] == "Semi-natural agroecosystems"
  ))
  testthat::expect_true(all(
    out$Typology_base[!is_sn] != "Semi-natural agroecosystems"
  ))
})

testthat::test_that("typology classification respects strict boundaries", {
  eps <- 1e-9

  # Semi-natural threshold is strict greater-than.
  testthat::expect_identical(
    .tp_classify_one(p_sn = 100 + eps, p_cr = 100),
    "Semi-natural agroecosystems"
  )
  testthat::expect_false(identical(
    .tp_classify_one(p_sn = 100, p_cr = 100),
    "Semi-natural agroecosystems"
  ))

  # Crop-dominant intensive uses strict synthetic_share and inclusive prod.
  testthat::expect_identical(
    .tp_classify_one(p_cr = 100, a_ing = 99, s_sh = 0.4 + eps, c_pr = 10),
    "Specialized cropping systems (intensive)"
  )
  testthat::expect_false(identical(
    .tp_classify_one(p_cr = 100, a_ing = 100, s_sh = 0.5, c_pr = 20),
    "Specialized cropping systems (intensive)"
  ))
  testthat::expect_false(identical(
    .tp_classify_one(p_cr = 100, a_ing = 50, s_sh = 0.4, c_pr = 10),
    "Specialized cropping systems (intensive)"
  ))
  testthat::expect_false(identical(
    .tp_classify_one(
      p_cr = 100,
      a_ing = 50,
      s_sh = 0.4 + eps,
      c_pr = 10 - eps
    ),
    "Specialized cropping systems (intensive)"
  ))

  # Crop-dominant extensive uses inclusive synthetic_share and strict prod.
  testthat::expect_identical(
    .tp_classify_one(p_cr = 100, a_ing = 50, s_sh = 0.4, c_pr = 10 - eps),
    "Specialized cropping systems (extensive)"
  )
  testthat::expect_false(identical(
    .tp_classify_one(p_cr = 100, a_ing = 50, s_sh = 0.4, c_pr = 10),
    "Specialized cropping systems (extensive)"
  ))
  testthat::expect_false(identical(
    .tp_classify_one(
      p_cr = 100,
      a_ing = 50,
      s_sh = 0.4 + eps,
      c_pr = 10 - eps
    ),
    "Specialized cropping systems (extensive)"
  ))

  # Specialized livestock intensive and extensive density cutoffs.
  testthat::expect_identical(
    .tp_classify_one(l_dn = 0.3 + eps, i_fd = 0.6 + eps, f_sn = 0.4 - eps),
    "Specialized livestock systems (intensive)"
  )
  testthat::expect_identical(
    .tp_classify_one(l_dn = 0.3, i_fd = 0.6 + eps, f_sn = 0.4 - eps),
    "Specialized livestock systems (extensive)"
  )
  testthat::expect_false(identical(
    .tp_classify_one(l_dn = 0.3 + eps, i_fd = 0.6, f_sn = 0.4 - eps),
    "Specialized livestock systems (intensive)"
  ))
  testthat::expect_false(identical(
    .tp_classify_one(l_dn = 0.3 + eps, i_fd = 0.6 + eps, f_sn = 0.4),
    "Specialized livestock systems (intensive)"
  ))
  testthat::expect_identical(
    .tp_classify_one(l_dn = 0.25 + eps, i_fd = 0.6 + eps, f_sn = 0.4 - eps),
    "Specialized livestock systems (extensive)"
  )
  testthat::expect_false(identical(
    .tp_classify_one(l_dn = 0.25, i_fd = 0.6 + eps, f_sn = 0.4 - eps),
    "Specialized livestock systems (extensive)"
  ))

  # Connected crop-livestock cutoffs and crop_productivity split at 30.
  testthat::expect_identical(
    .tp_classify_one(l_fd = 0.3 + eps, m_sh = 0.25 + eps, c_pr = 30),
    "Connected crop-livestock systems (intensive)"
  )
  testthat::expect_identical(
    .tp_classify_one(l_fd = 0.3 + eps, m_sh = 0.25 + eps, c_pr = 30 - eps),
    "Connected crop-livestock systems (extensive)"
  )
  testthat::expect_false(grepl(
    "^Connected",
    .tp_classify_one(l_fd = 0.3, m_sh = 0.25 + eps, c_pr = 40)
  ))
  testthat::expect_false(grepl(
    "^Connected",
    .tp_classify_one(l_fd = 0.3 + eps, m_sh = 0.25, c_pr = 40)
  ))

  # Disconnected intensive vs extensive fallback at 0.6 thresholds.
  testthat::expect_identical(
    .tp_classify_one(l_fd = 0.6 - eps, m_sh = 0.2),
    "Disconnected crop-livestock systems (intensive)"
  )
  testthat::expect_identical(
    .tp_classify_one(l_fd = 0.6, m_sh = 0.2),
    "Disconnected crop-livestock systems (extensive)"
  )
  testthat::expect_identical(
    .tp_classify_one(l_fd = 0.2, m_sh = 0.6),
    "Disconnected crop-livestock systems (extensive)"
  )
})

testthat::test_that("typology branch precedence and scale invariance hold", {
  # Semi-natural preempts crop, livestock, and connected simultaneously.
  testthat::expect_identical(
    .tp_classify_one(
      p_sn = 200,
      p_cr = 150,
      a_ing = 50,
      s_sh = 0.9,
      c_pr = 50,
      l_dn = 0.9,
      i_fd = 0.9,
      f_sn = 0.05,
      l_fd = 0.9,
      m_sh = 0.9
    ),
    "Semi-natural agroecosystems"
  )

  # Specialized cropping preempts specialized livestock and connected.
  testthat::expect_identical(
    .tp_classify_one(
      p_sn = 10,
      p_cr = 200,
      a_ing = 50,
      s_sh = 0.8,
      c_pr = 40,
      l_dn = 0.8,
      i_fd = 0.9,
      f_sn = 0.05,
      l_fd = 0.8,
      m_sh = 0.8
    ),
    "Specialized cropping systems (intensive)"
  )

  # Specialized livestock preempts connected.
  testthat::expect_identical(
    .tp_classify_one(
      p_sn = 10,
      p_cr = 50,
      a_ing = 100,
      s_sh = 0.1,
      c_pr = 40,
      l_dn = 0.5,
      i_fd = 0.8,
      f_sn = 0.1,
      l_fd = 0.8,
      m_sh = 0.8
    ),
    "Specialized livestock systems (intensive)"
  )

  # Positive rescaling of N flow magnitudes preserves classification.
  base_tbl <- dplyr::bind_rows(
    .tp_ind_row(p_sn = 120, p_cr = 80, a_ing = 40),
    .tp_ind_row(p_sn = 10, p_cr = 120, a_ing = 60, s_sh = 0.6, c_pr = 25),
    .tp_ind_row(p_sn = 10, p_cr = 40, a_ing = 90, l_fd = 0.5, m_sh = 0.5)
  )
  scaled_tbl <- dplyr::mutate(
    base_tbl,
    production_seminatural = .data$production_seminatural * 12.5,
    production_crops = .data$production_crops * 12.5,
    animal_ingestion = .data$animal_ingestion * 12.5
  )
  th <- whep:::.typology_thresholds()
  testthat::expect_identical(
    whep:::.classify_typology_base(base_tbl, th)$Typology_base,
    whep:::.classify_typology_base(scaled_tbl, th)$Typology_base
  )
})

testthat::test_that(".spain_compute_indicators obeys share and scale laws", {
  flows <- .tp_spain_flows(years = 2000)
  out <- whep:::.spain_compute_indicators(flows)

  # Feed shares sum to 1 whenever animal_ingestion > 0; all shares in [0, 1].
  has_feed <- out$animal_ingestion > 0
  testthat::expect_true(all(has_feed | is.nan(out$imported_feed_share)))
  testthat::expect_equal(
    out$imported_feed_share[has_feed] + out$local_feed_share[has_feed],
    rep(1, sum(has_feed)),
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    out$feed_from_seminatural_share[has_feed] <=
      out$local_feed_share[has_feed] + 1e-12
  ))
  share_cols <- c(
    "imported_feed_share",
    "local_feed_share",
    "feed_from_seminatural_share",
    "Manure_share",
    "synthetic_share"
  )
  for (col in share_cols) {
    vals <- out[[col]][!is.nan(out[[col]])]
    testthat::expect_true(all(vals >= 0 & vals <= 1))
  }

  # Scaling mg_n by k scales volumes by k and leaves all shares invariant.
  k <- 7.5
  flows_scaled <- dplyr::mutate(flows, mg_n = .data$mg_n * k)
  out_scaled <- whep:::.spain_compute_indicators(flows_scaled)
  vol_cols <- c(
    "production_crops",
    "production_seminatural",
    "production_total",
    "pop_consumption",
    "animal_ingestion"
  )
  for (col in vol_cols) {
    testthat::expect_equal(out_scaled[[col]], out[[col]] * k)
  }
  for (col in share_cols) {
    testthat::expect_equal(out_scaled[[col]], out[[col]], tolerance = 1e-12)
  }

  # Splitting every row into uneven chunks and reversing order is exact.
  flows_split <- dplyr::bind_rows(
    dplyr::mutate(flows, mg_n = .data$mg_n * 0.3),
    dplyr::mutate(flows[rev(seq_len(nrow(flows))), ], mg_n = .data$mg_n * 0.7)
  )
  out_split <- whep:::.spain_compute_indicators(flows_split)
  data.table::setorderv(out, c("year", "province_name"))
  data.table::setorderv(out_split, c("year", "province_name"))
  for (col in c(vol_cols, share_cols)) {
    testthat::expect_equal(out_split[[col]], out[[col]], tolerance = 1e-12)
  }

  # Inedible food, aquaculture, and other uses add to production_total only.
  extra_dest <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~box, ~mg_n,
    2000, "Lugo", "Cropland", "population_food_inedible", "Cropland", 25,
    2000, "Lugo", "Cropland", "population_other_uses", "Cropland", 10,
    2000, "Lugo", "Cropland", "aquaculture", "Cropland", 5
  )
  out_ext <- whep:::.spain_compute_indicators(
    dplyr::bind_rows(flows, extra_dest)
  )
  lugo_a <- out[out$province_name == "Lugo", ]
  lugo_b <- out_ext[out_ext$province_name == "Lugo", ]
  testthat::expect_equal(lugo_b$production_total - lugo_a$production_total, 40)
  testthat::expect_equal(lugo_b$pop_consumption, lugo_a$pop_consumption)

  # Asymmetric denominators: People->Cropland enters synthetic_share only;
  # Synthetic->semi_natural enters Manure_share denominator only.
  asym <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~box, ~mg_n,
    2000, "P", "Livestock", "Cropland", "Lv", 20,
    2000, "P", "Synthetic", "Cropland", "Sy", 30,
    2000, "P", "Synthetic", "semi_natural_agroecosystems", "Sy", 50,
    2000, "P", "People", "Cropland", "Pe", 50
  )
  out_asym <- whep:::.spain_compute_indicators(asym)
  testthat::expect_equal(out_asym$Manure_share, 20 / 100)
  testthat::expect_equal(out_asym$synthetic_share, 30 / 100)
})

testthat::test_that("create_typologies_spain enforces LU, Urban, linearity", {
  flows <- .tp_spain_flows(years = c(1960, 2000))
  stock <- .tp_spain_stock(years = c(1960, 2000))
  npp <- .tp_spain_npp(years = c(1960, 2000))

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) stock else npp
    },
    .package = "whep"
  )

  res <- whep:::create_typologies_spain(
    n_prov_destiny = flows,
    make_map = FALSE
  )

  # Palette covers exact 9 base classes + Urban systems with unique hex codes.
  pal <- whep:::.spain_typology_colors()
  testthat::expect_setequal(names(pal), c(.tp_base_classes(), "Urban systems"))
  testthat::expect_identical(length(unique(unname(pal))), 10L)

  # Zero NA/NaN/Inf in any numeric output column; non-negativity holds.
  num_cols <- names(res)[vapply(res, is.numeric, logical(1L))]
  for (col in num_cols) {
    testthat::expect_true(all(is.finite(res[[col]])))
    testthat::expect_true(all(res[[col]] >= 0))
  }

  # Urban override holds if and only if pop_consumption > production_total.
  is_urban <- res$pop_consumption > res$production_total
  testthat::expect_identical(res$Typology == "Urban systems", is_urban)
  testthat::expect_identical(
    res$Typology[!is_urban],
    res$Typology_base[!is_urban]
  )
  testthat::expect_true(all(res$Typology_base %in% .tp_base_classes()))

  # Linearity: 3x stock -> 3x LU; 2x area -> 1.5x density and 0.5x crop prod.
  stock_3x <- dplyr::mutate(stock, Stock_Number = .data$Stock_Number * 3)
  npp_2x <- dplyr::mutate(npp, Area_ygpit_ha = .data$Area_ygpit_ha * 2)

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) stock_3x else npp_2x
    },
    .package = "whep"
  )
  res_scaled <- whep:::create_typologies_spain(
    n_prov_destiny = flows,
    make_map = FALSE
  )
  testthat::expect_equal(res_scaled$LU_total, res$LU_total * 3)
  testthat::expect_equal(
    res_scaled$Livestock_density,
    res$Livestock_density * 1.5
  )
  testthat::expect_equal(
    res_scaled$crop_productivity,
    res$crop_productivity / 2
  )

  # All 11 Spanish livestock categories map with exact LU head weights.
  all_cats <- tibble::tribble(
    ~Year, ~Province_name, ~Livestock_cat, ~item_prod, ~Stock_Number,
    2000, "Lugo", "Cattle_milk", "Milk", 10,
    2000, "Lugo", "Cattle_milk", "Meat", 10,
    2000, "Lugo", "Cattle_meat", "Beef", 10,
    2000, "Lugo", "Sheep", "Mutton", 10,
    2000, "Lugo", "Goats", "Goatmeat", 10,
    2000, "Lugo", "Donkeys_mules", "Work", 10,
    2000, "Lugo", "Horses", "Work", 10,
    2000, "Lugo", "Pigs", "Pork", 10,
    2000, "Lugo", "Hogs", "Pork", 10,
    2000, "Lugo", "Poultry", "Eggs", 100,
    2000, "Lugo", "Rabbits", "Meat", 100,
    2000, "Lugo", "Bees", "Honey", 100
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) all_cats else npp
    },
    .package = "whep"
  )
  res_cats <- whep:::create_typologies_spain(
    n_prov_destiny = dplyr::filter(
      flows,
      .data$year == 2000,
      .data$province_name == "Lugo"
    ),
    make_map = FALSE
  )
  exp_lu <- 10 *
    (1 + 0.8 + 0.1 + 0.1 + 0.8 + 0.8 + 0.3 + 0.5) +
    100 * (0.014 + 0.02 + 0.01)
  testthat::expect_equal(res_cats$LU_total, exp_lu, tolerance = 1e-12)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    res_ung <- dplyr::ungroup(res)
    pointblank::expect_col_exists(
      res_ung,
      c("year", "province_name", "Typology_base", "Typology")
    )
    pointblank::expect_col_vals_not_null(
      res_ung,
      c("Typology_base", "Typology")
    )
    pointblank::expect_col_vals_in_set(
      res_ung,
      "Typology_base",
      .tp_base_classes()
    )
    pointblank::expect_col_vals_in_set(
      res_ung,
      "Typology",
      c(.tp_base_classes(), "Urban systems")
    )
  }
})

testthat::test_that("typologies_spain helpers abort on missing columns", {
  flows <- .tp_spain_flows(years = 2000)
  npp <- .tp_spain_npp(years = 2000)
  ind <- .tp_ind_row()
  th <- whep:::.typology_thresholds()

  testthat::expect_error(
    whep:::.spain_compute_indicators(dplyr::select(flows, -"mg_n"))
  )
  testthat::expect_error(
    whep:::.spain_aggregate_npp(dplyr::select(npp, -"Area_ygpit_ha"))
  )
  testthat::expect_error(
    whep:::.spain_aggregate_npp(dplyr::select(npp, -"Prod_MgN"))
  )
  testthat::expect_error(
    whep:::.classify_typology_base(
      dplyr::select(ind, -"production_crops"),
      th
    )
  )
  testthat::expect_error(
    whep:::.classify_typology_base(
      dplyr::select(ind, -"production_seminatural"),
      th
    )
  )

  missing_shp <- file.path(withr::local_tempdir(), "missing_provs.shp")
  testthat::expect_error(
    whep:::create_typologies_spain(
      n_prov_destiny = flows,
      make_map = TRUE,
      shapefile_path = missing_shp
    ),
    "Provinces shapefile not found"
  )
})

# Section 2: R/typologies_spain_plot.R invariants -----------------------------

testthat::test_that("create_typo_ts_plot matches Spain totals and plot", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::skip_if_not_installed("ggpattern")
  testthat::skip_if_not_installed("patchwork")
  testthat::skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  shp <- .tp_write_mini_shp(tmp)
  flows <- .tp_spain_flows(years = c(1960, 2000))
  stock <- .tp_spain_stock(years = c(1960, 2000))
  npp <- .tp_spain_npp(years = c(1960, 2000))
  cap <- rlang::env()

  withr::local_pdf(NULL)
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) stock else npp
    },
    .package = "whep"
  )
  testthat::local_mocked_bindings(
    ggsave = function(filename, plot, width, height, dpi, ...) {
      cap$plot <- plot
      cap$width <- width
      cap$height <- height
      cap$dpi <- dpi
      invisible(filename)
    },
    .package = "ggplot2"
  )

  ref <- whep:::create_typologies_spain(
    n_prov_destiny = flows,
    make_map = FALSE
  ) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$year, .data$province_name)

  ts_res <- whep:::create_typo_ts_plot(
    n_prov_destiny = flows,
    shapefile_path = shp,
    benchmark_years = c(1960, 2000),
    ncols = 2,
    out_dir = tmp
  ) |>
    dplyr::arrange(.data$year, .data$province_name)

  # Exact parity across all numeric indicators and classification columns.
  shared_num <- c(
    "production_crops",
    "production_seminatural",
    "production_total",
    "pop_consumption",
    "animal_ingestion",
    "imported_feed_share",
    "local_feed_share",
    "feed_from_seminatural_share",
    "Manure_share",
    "synthetic_share",
    "LU_total",
    "Area_ha",
    "Livestock_density",
    "crop_productivity"
  )
  for (col in shared_num) {
    testthat::expect_equal(ts_res[[col]], ref[[col]], tolerance = 1e-12)
  }
  testthat::expect_identical(ts_res$Typology_base, ref$Typology_base)
  testthat::expect_identical(ts_res$Typology, ref$Typology)

  # Patchwork structure, layer classes, aesthetic mappings, and legend bounds.
  testthat::expect_s3_class(cap$plot, "patchwork")
  testthat::expect_s3_class(cap$plot, "ggplot")
  maps <- cap$plot[[1L]]
  legend <- cap$plot[[2L]]

  for (i in c(1L, 2L)) {
    p_yr <- maps[[i]]
    testthat::expect_s3_class(p_yr, "ggplot")
    testthat::expect_identical(length(p_yr$layers), 1L)
    map_aes <- p_yr$layers[[1L]]$mapping
    testthat::expect_identical(rlang::as_label(map_aes$fill), "Typology_base")
    testthat::expect_identical(
      rlang::as_label(map_aes$pattern),
      "pattern_type"
    )
    testthat::expect_identical(
      rlang::as_label(map_aes$pattern_fill),
      "pattern_fill"
    )
    # Only the 5 matched mainland provinces survive inner join.
    testthat::expect_setequal(
      p_yr$data$name_clean,
      c("Lugo", "Rioja", "Araba", "Soria", "Teruel")
    )
    testthat::expect_identical(
      p_yr$data$pattern_type == "stripe",
      p_yr$data$Typology == "Urban systems"
    )
  }

  # Legend geometry invariants: 10 distinct classes, positive swatch boxes,
  # and 8 stripe segments strictly inside the Urban systems swatch.
  testthat::expect_s3_class(legend, "ggplot")
  testthat::expect_identical(length(legend$layers), 3L)
  testthat::expect_identical(
    .tp_geom_classes(legend),
    c("GeomRect", "GeomSegment", "GeomText")
  )
  testthat::expect_true(all(legend$data$sq_xmax > legend$data$sq_xmin))
  testthat::expect_true(all(legend$data$sq_ymax > legend$data$sq_ymin))
  urb <- legend$data[legend$data$is_urban, ]
  stripes <- legend$layers[[2L]]$data
  testthat::expect_identical(nrow(stripes), 8L)
  testthat::expect_true(all(
    stripes$x >= urb$sq_xmin - 1e-12 & stripes$x <= urb$sq_xmax + 1e-12
  ))
  testthat::expect_equal(stripes$y, rep(urb$sq_ymin, 8L))
  testthat::expect_equal(stripes$yend, rep(urb$sq_ymax, 8L))

  # Missing required column in flows aborts cleanly.
  testthat::expect_error(
    whep:::create_typo_ts_plot(
      n_prov_destiny = dplyr::select(flows, -"mg_n"),
      shapefile_path = shp,
      benchmark_years = 2000
    )
  )
})

# Section 3: R/typology_panel_plot.R invariants -------------------------------

testthat::test_that("panel indicators satisfy bounds and conservation", {
  flows <- .tp_spain_flows(years = 2000)
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    2000, "Lugo", 2000,
    2000, "Rioja", 2000,
    2000, "Araba", 1000,
    2000, "Soria", 500,
    2000, "Teruel", 1500
  )

  # External N dependency: [0, 1] bounds, 0-homogeneity, complementarity.
  ext_a <- whep:::.ext_dep_values(flows)
  testthat::expect_true(all(ext_a$value >= 0 & ext_a$value <= 1))
  testthat::expect_equal(
    ext_a$value,
    ext_a$ext_mg / (ext_a$ext_mg + ext_a$int_mg)
  )

  ext_scaled <- whep:::.ext_dep_values(
    dplyr::mutate(flows, mg_n = .data$mg_n * 9.2)
  )
  testthat::expect_equal(ext_scaled$value, ext_a$value, tolerance = 1e-12)

  swap_flows <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "P", "Synthetic", "Cropland", 30,
    2000, "P", "Livestock", "Cropland", 70
  )
  swap_rev <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "P", "Synthetic", "Cropland", 70,
    2000, "P", "Livestock", "Cropland", 30
  )
  testthat::expect_equal(
    whep:::.ext_dep_values(swap_flows)$value +
      whep:::.ext_dep_values(swap_rev)$value,
    1
  )

  # Pollution N surplus: exact balance, scaling, and internal cancellation.
  pol_base <- whep:::.pollution_values(flows, area_df)
  testthat::expect_equal(
    pol_base$surplus_mg,
    (pol_base$soil_in - pol_base$soil_out) +
      (pol_base$lv_in - pol_base$lv_out)
  )
  testthat::expect_equal(
    pol_base$value,
    pol_base$surplus_mg * 1000 / pol_base$area_ha
  )

  internal_loop <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~box, ~mg_n,
    2000, "Lugo", "Cropland", "livestock_rum", "Cropland", 500,
    2000, "Lugo", "Livestock", "Cropland", "Livestock", 350
  )
  pol_loop <- whep:::.pollution_values(
    dplyr::bind_rows(flows, internal_loop),
    area_df
  ) |>
    dplyr::arrange(.data$province_name)
  pol_ref <- dplyr::arrange(pol_base, .data$province_name)
  testthat::expect_equal(pol_loop$surplus_mg, pol_ref$surplus_mg)
  testthat::expect_equal(pol_loop$value, pol_ref$value)

  pol_2x <- whep:::.pollution_values(
    dplyr::mutate(flows, mg_n = .data$mg_n * 2),
    dplyr::mutate(area_df, area_ha = .data$area_ha * 2)
  ) |>
    dplyr::arrange(.data$province_name)
  testthat::expect_equal(pol_2x$value, pol_ref$value)

  # Intensification: non-negativity and exact additivity across flow parts.
  int_a <- whep:::.intensification_values(flows, area_df)
  testthat::expect_true(all(int_a$value >= 0))
  flows_extra <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~box, ~mg_n,
    2000, "Lugo", "Synthetic", "Cropland", "Cropland", 10,
    2000, "Araba", "Outside", "livestock_mono", "Livestock", 20,
    2000, "Teruel", "Synthetic", "semi_natural_agroecosystems", "SN", 15
  )
  int_b <- whep:::.intensification_values(flows_extra, area_df)
  int_sum <- whep:::.intensification_values(
    dplyr::bind_rows(flows, flows_extra),
    area_df
  )
  merged_int <- dplyr::left_join(
    int_a,
    int_b,
    by = c("year", "province_name"),
    suffix = c("_a", "_b")
  ) |>
    dplyr::mutate(exp_val = .data$value_a + dplyr::coalesce(.data$value_b, 0))
  testthat::expect_equal(
    dplyr::arrange(int_sum, .data$province_name)$value,
    dplyr::arrange(merged_int, .data$province_name)$exp_val
  )

  # National area conservation and agricultural-land filter.
  nat_ar <- whep:::.national_area_df(area_df)
  testthat::expect_equal(nat_ar$area_ha, sum(area_df$area_ha))
  testthat::expect_identical(nat_ar$province_name, "Spain")

  npp_mix <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "A", "Cropland", 100,
    2000, "A", "Dehesa", 50,
    2000, "A", "Forest_high", 40,
    2000, "A", "Forest_low", 30,
    2000, "A", "Pasture_Shrubland", 20,
    2000, "A", "Other", 10,
    2000, "A", "Urban", 500,
    2000, "A", NA_character_, 200
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) npp_mix,
    .package = "whep"
  )
  testthat::expect_equal(whep:::.panel_area_df()$area_ha, 250)
})

testthat::test_that(".panel_typo_summary obeys quantile order and affine", {
  df <- tibble::tribble(
    ~year, ~province_name, ~value,
    2000, "P1", 1,
    2000, "P2", 2,
    2000, "P3", 2,
    2000, "P4", 4,
    2000, "P5", 9,
    2000, "P6", 50,
    2000, "P7", 100,
    2000, "Q1", 7,
    2000, "Q2", 7,
    2000, "R1", 15
  )
  typo_df <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    2000, "P1", "Skewed",
    2000, "P2", "Skewed",
    2000, "P3", "Skewed",
    2000, "P4", "Skewed",
    2000, "P5", "Skewed",
    2000, "P6", "Skewed",
    2000, "P7", "Skewed",
    2000, "Q1", "Constant",
    2000, "Q2", "Constant",
    2000, "R1", "Singleton"
  )

  sm <- whep:::.panel_typo_summary(df, typo_df)
  testthat::expect_true(all(sm$q25 <= sm$q75))
  bounds <- df |>
    dplyr::inner_join(typo_df, by = c("year", "province_name")) |>
    dplyr::summarise(
      lo = min(.data$value),
      hi = max(.data$value),
      ref_mean = mean(.data$value),
      ref_q25 = unname(stats::quantile(.data$value, 0.25)),
      ref_q75 = unname(stats::quantile(.data$value, 0.75)),
      .by = c("year", "Typology_base")
    )
  chk <- dplyr::left_join(sm, bounds, by = c("year", "Typology_base"))
  testthat::expect_true(all(chk$lo <= chk$q25 & chk$q75 <= chk$hi))
  testthat::expect_true(all(chk$lo <= chk$mean_val & chk$mean_val <= chk$hi))
  testthat::expect_equal(chk$mean_val, chk$ref_mean)
  testthat::expect_equal(unname(chk$q25), chk$ref_q25)
  testthat::expect_equal(unname(chk$q75), chk$ref_q75)

  # Affine equivariance under positive scale and shift.
  a <- 2.5
  b <- 10
  sm_aff <- whep:::.panel_typo_summary(
    dplyr::mutate(df, value = a * .data$value + b),
    typo_df
  )
  testthat::expect_equal(sm_aff$mean_val, a * sm$mean_val + b)
  testthat::expect_equal(unname(sm_aff$q25), a * unname(sm$q25) + b)
  testthat::expect_equal(unname(sm_aff$q75), a * unname(sm$q75) + b)

  # Row-permutation invariance.
  perm <- rev(seq_len(nrow(df)))
  sm_perm <- whep:::.panel_typo_summary(df[perm, ], typo_df[perm, ])
  testthat::expect_identical(sm_perm, sm)

  # Missing-column error branches in helper joins.
  testthat::expect_error(
    whep:::.panel_inner_join_typo(df, dplyr::select(typo_df, -"Typology_base"))
  )
  testthat::expect_error(
    whep:::.fci_values(tibble::tibble(year = 2000, province_name = "P1"))
  )
})

testthat::test_that("typology panel builders obey ggplot and error rules", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::skip_if_not_installed("patchwork")

  flows <- tibble::tribble(
    ~year, ~province_name, ~box, ~origin, ~destiny, ~mg_n,
    1865, "A", "Cropland", "Synthetic", "Cropland", 120,
    1865, "A", "Cropland", "Outside", "livestock_mono", 40,
    1865, "A", "Cropland", "Cropland", "population_food", 60,
    1865, "B", "Cropland", "Synthetic", "Cropland", 60,
    1865, "B", "Cropland", "Livestock", "Cropland", 40,
    1965, "A", "Cropland", "Synthetic", "Cropland", 220,
    1965, "A", "Cropland", "Outside", "livestock_mono", 80,
    1965, "A", "Cropland", "Cropland", "population_food", 90,
    1965, "B", "Cropland", "Synthetic", "Cropland", 100,
    1965, "B", "Cropland", "Livestock", "Cropland", 50,
    1900, "A", "Cropland", "Synthetic", "Cropland", 999
  )
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    1865, "A", 10000,
    1865, "B", 8000,
    1965, "A", 10000,
    1965, "B", 8000,
    1900, "A", 10000
  )
  typo_df <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1865, "A", "Specialized cropping systems",
    1865, "B", "Semi-natural agroecosystems",
    1965, "A", "Specialized cropping systems",
    1965, "B", "Semi-natural agroecosystems",
    1900, "A", "Specialized cropping systems"
  )
  finn_data <- tibble::tribble(
    ~year, ~province_name, ~finn_index,
    1865, "A", 0.14,
    1865, "B", 0.22,
    1965, "A", 0.08,
    1965, "B", 0.11,
    1900, "A", 0.99
  )
  nat_flows <- tibble::tribble(
    ~year, ~province_name, ~box, ~origin, ~destiny, ~mg_n,
    1865, "Spain", "Cropland", "Synthetic", "Cropland", 180,
    1865, "Spain", "Cropland", "Cropland", "livestock_rum", 70,
    1865, "Spain", "Livestock", "Livestock", "Cropland", 40,
    1865, "Spain", "Cropland", "Cropland", "population_food", 60,
    1965, "Spain", "Cropland", "Synthetic", "Cropland", 320,
    1965, "Spain", "Cropland", "Cropland", "livestock_rum", 110,
    1965, "Spain", "Livestock", "Livestock", "Cropland", 50,
    1965, "Spain", "Cropland", "Cropland", "population_food", 90
  )

  p_ind <- whep::plot_typology_indicators_panel(
    finn_data = finn_data,
    n_prov_destiny = flows,
    area_df = area_df,
    typo_df = typo_df
  )
  testthat::expect_s3_class(p_ind, "patchwork")
  testthat::expect_s3_class(p_ind, "ggplot")
  testthat::expect_identical(
    p_ind$patches$annotation$caption,
    whep:::.typology_facet_caption()
  )

  expected_ylabs <- c(
    "External N dependency",
    "Finn Cycling Index",
    "N surplus (kg N / ha)",
    "Synthetic + feed imports (kg N / ha)"
  )
  for (i in seq_len(4L)) {
    sub_p <- p_ind[[i]]
    testthat::expect_s3_class(sub_p, "ggplot")
    testthat::expect_identical(length(sub_p$layers), 3L)
    testthat::expect_identical(
      .tp_geom_classes(sub_p),
      c("GeomRibbon", "GeomLine", "GeomVline")
    )
    testthat::expect_identical(sub_p$labels$y, expected_ylabs[[i]])
    testthat::expect_identical(rlang::as_label(sub_p$mapping$x), "year")
    testthat::expect_identical(rlang::as_label(sub_p$mapping$y), "mean_val")
    testthat::expect_equal(
      sub_p$layers[[3L]]$data$xintercept,
      c(1860, 1925, 1960, 2013)
    )
    testthat::expect_no_error(ggplot2::ggplot_build(sub_p))
  }

  # Indicator panel 1 data matches .panel_typo_summary() exactly.
  ref_ext <- whep:::.panel_typo_summary(
    whep:::.ext_dep_values(flows),
    typo_df
  )
  testthat::expect_equal(p_ind[[1L]]$data$mean_val, ref_ext$mean_val)

  # Periods panel: top row drops x-axis labels, bottom row drops facet strips,
  # and year 1900 outside reference windows is dropped from every panel.
  p_per <- whep::plot_typology_periods_panel(
    finn_data = finn_data,
    n_prov_destiny = flows,
    n_nat_destiny = nat_flows,
    panel_data = list(area_df = area_df, typo_df = typo_df)
  )
  testthat::expect_s3_class(p_per, "patchwork")
  testthat::expect_identical(
    p_per$patches$annotation$caption,
    whep:::.typology_facet_caption()
  )
  for (i in seq_len(4L)) {
    sub_p <- p_per[[i]]
    testthat::expect_s3_class(sub_p, "ggplot")
    testthat::expect_identical(length(sub_p$layers), 3L)
    testthat::expect_identical(
      .tp_geom_classes(sub_p),
      c("GeomBoxplot", "GeomPoint", "GeomPoint")
    )
    testthat::expect_identical(sub_p$labels$y, expected_ylabs[[i]])
    testthat::expect_identical(rlang::as_label(sub_p$mapping$x), "period_label")
    testthat::expect_identical(rlang::as_label(sub_p$mapping$y), "value")
    testthat::expect_true(
      "Spain (national)" %in% levels(sub_p$data$Typology_base)
    )
    testthat::expect_setequal(
      as.character(unique(sub_p$data$period_label)),
      c("1860-1870", "1960-1970")
    )
    if (i <= 2L) {
      testthat::expect_s3_class(sub_p$theme$axis.text.x, "element_blank")
    } else {
      testthat::expect_s3_class(sub_p$theme$strip.text, "element_blank")
    }
    testthat::expect_no_error(ggplot2::ggplot_build(sub_p))
  }

  # Missing-column error branches.
  testthat::expect_error(
    whep::plot_typology_indicators_panel(
      finn_data = dplyr::select(finn_data, -"finn_index"),
      n_prov_destiny = flows,
      area_df = area_df,
      typo_df = typo_df
    )
  )
  testthat::expect_error(
    whep::plot_typology_periods_panel(
      finn_data = finn_data,
      n_prov_destiny = flows,
      n_nat_destiny = nat_flows,
      panel_data = list(
        area_df = area_df,
        typo_df = dplyr::select(typo_df, -"Typology_base")
      )
    )
  )
})

# Section 4: inst/analysis/land_use_typology_panel.R invariants ---------------

testthat::test_that("province_landuse_n_inputs_plot conserves N mass", {
  testthat::skip_if_not_installed("ggplot2")
  env <- .tp_load_analysis_env("land_use_typology_panel.R")

  flows <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    1980, "Lugo", "Synthetic", "Cropland", 60,
    1980, "Lugo", "Livestock", "Cropland", 30,
    1980, "Lugo", "People", "Cropland", 10,
    1980, "Lugo", "Deposition", "semi_natural_agroecosystems", 20,
    1980, "Lugo", "Fixation", "semi_natural_agroecosystems", 30,
    1980, "Lugo", "Outside", "livestock_rum", 500,
    1980, "Lugo", "Cropland", "population_food", 400,
    1980, "Soria", "Synthetic", "Cropland", 40,
    1980, "Soria", "Deposition", "Cropland", 10,
    1980, "Soria", "Deposition", "semi_natural_agroecosystems", 15,
    1990, "Lugo", "Synthetic", "Cropland", 999
  )
  npp <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    1980, "Lugo", "Cropland", 1000,
    1980, "Lugo", "Dehesa", 600,
    1980, "Lugo", "Forest_high", 400,
    1980, "Soria", "Cropland", 500,
    1980, "Soria", "Pasture_Shrubland", 1500,
    1990, "Lugo", "Cropland", 1000
  )
  indicators <- tibble::tribble(
    ~year, ~province_name, ~Typology,
    1980, "Lugo", "Specialized cropping systems (intensive)",
    1980, "Soria", "Specialized cropping systems (extensive)",
    1990, "Lugo", "Semi-natural agroecosystems"
  )

  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() flows,
    whep_read_file = function(alias, ...) npp,
    create_typologies_spain = function(make_map = FALSE, ...) indicators,
    .package = "whep"
  )

  plots <- env$province_landuse_n_inputs_plot(year_plot = 1980)

  # Intensive and extensive suffixes merge into one parent typology plot.
  testthat::expect_type(plots, "list")
  testthat::expect_named(plots, "Specialized cropping systems")

  p <- plots[["Specialized cropping systems"]]
  testthat::expect_s3_class(p, "ggplot")
  testthat::expect_identical(.tp_geom_classes(p), "GeomBar")
  testthat::expect_identical(rlang::as_label(p$mapping$x), "LandUse")
  testthat::expect_identical(rlang::as_label(p$mapping$y), "kgN_ha")
  testthat::expect_identical(rlang::as_label(p$mapping$fill), "Input")
  testthat::expect_identical(
    levels(p$data$LandUse),
    c("Cropland", "Semi_natural", "Total")
  )
  testthat::expect_no_error(ggplot2::ggplot_build(p))

  # Origin remapping check.
  testthat::expect_setequal(
    unique(p$data$Input),
    c("Synthetic_fertilizer", "Manure", "Urban", "Deposition", "Fixation")
  )

  # Exact mass conservation per province and input against Total bars.
  by_lu <- p$data |>
    dplyr::filter(.data$LandUse != "Total") |>
    dplyr::summarise(
      mass_lu = sum(.data$kgN_ha * .data$Area_ha / 1000),
      .by = c("province_name", "Input")
    )
  by_tot <- p$data |>
    dplyr::filter(.data$LandUse == "Total") |>
    dplyr::transmute(
      province_name = .data$province_name,
      Input = .data$Input,
      mass_tot = .data$kgN_ha * .data$Area_ha / 1000
    )
  comp <- dplyr::inner_join(by_lu, by_tot, by = c("province_name", "Input"))
  testthat::expect_equal(comp$mass_tot, comp$mass_lu, tolerance = 1e-12)
  testthat::expect_equal(sum(comp$mass_tot), 215, tolerance = 1e-12)

  # Total per-ha N rate is a convex combination of Cropland and Semi_natural.
  prov_rates <- p$data |>
    dplyr::summarise(
      rate = sum(.data$kgN_ha),
      .by = c("province_name", "LandUse")
    )
  for (pr in c("Lugo", "Soria")) {
    sub <- prov_rates[prov_rates$province_name == pr, ]
    r_tot <- sub$rate[sub$LandUse == "Total"]
    r_parts <- sub$rate[sub$LandUse != "Total"]
    testthat::expect_true(r_tot >= min(r_parts) && r_tot <= max(r_parts))
  }

  # Year with zero observations returns empty list cleanly.
  empty_plots <- env$province_landuse_n_inputs_plot(year_plot = 1950)
  testthat::expect_length(empty_plots, 0L)
})

testthat::test_that("prov_all_lu_n_inputs_plot collapses forests and mass", {
  testthat::skip_if_not_installed("ggplot2")
  env <- .tp_load_analysis_env("land_use_typology_panel.R")

  n_bal <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Deposition, ~BNF, ~Synthetic, ~Solid,
    ~Liquid, ~Urban,
    1980, "Lugo", "Cropland", 5, 10, 40, 12, 8, 5,
    1980, "Lugo", "Forest_high", 4, 2, 0, 0, 0, 0,
    1980, "Lugo", "Forest_low", 6, 3, 0, 0, 0, 0,
    1980, "Lugo", "Pasture_Shrubland", 3, 5, 0, 4, 1, 0,
    1980, "Rioja", "Dehesa", 2, 4, 0, 2, 0, 0,
    1980, "Rioja", "Other", 1, 1, 0, 0, 0, 0
  )
  npp <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    1980, "Lugo", "Cropland", 1000,
    1980, "Lugo", "Forest_high", 400,
    1980, "Lugo", "Forest_low", 600,
    1980, "Lugo", "Pasture_Shrubland", 500,
    1980, "Rioja", "Dehesa", 800,
    1980, "Rioja", "Other", 200
  )
  indicators <- tibble::tribble(
    ~year, ~province_name, ~Typology,
    1980, "Lugo", "Connected crop-livestock systems (intensive)",
    1980, "Rioja", "Semi-natural agroecosystems"
  )

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "n_balance_ygpit_all")) n_bal else npp
    },
    create_typologies_spain = function(make_map = FALSE, ...) indicators,
    .package = "whep"
  )

  plots <- env$prov_all_lu_n_inputs_plot(year_plot = 1980)

  testthat::expect_setequal(
    names(plots),
    c("Connected crop-livestock systems", "Semi-natural agroecosystems")
  )
  expected_levels <- c(
    "Cropland",
    "Pasture_Shrubland",
    "Dehesa",
    "Forest",
    "Other",
    "Total"
  )
  all_data <- dplyr::bind_rows(lapply(plots, function(p) {
    testthat::expect_s3_class(p, "ggplot")
    testthat::expect_identical(.tp_geom_classes(p), "GeomBar")
    testthat::expect_identical(levels(p$data$LandUse), expected_levels)
    testthat::expect_no_error(ggplot2::ggplot_build(p))
    p$data
  }))

  # Combined forest deposition equals 10 Mg N over 1000 ha.
  lugo_for_dep <- all_data |>
    dplyr::filter(
      .data$province_name == "Lugo",
      .data$LandUse == "Forest",
      .data$Input == "Deposition"
    )
  testthat::expect_equal(lugo_for_dep$kgN_ha, 10 * 1000 / 1000)

  # Manure combines solid and liquid inputs on Lugo Cropland.
  lugo_cr_man <- all_data |>
    dplyr::filter(
      .data$province_name == "Lugo",
      .data$LandUse == "Cropland",
      .data$Input == "Manure"
    )
  testthat::expect_equal(lugo_cr_man$kgN_ha, 20 * 1000 / 1000)

  # Total N mass across Total bars equals raw N balance input sum.
  tot_mass <- all_data |>
    dplyr::filter(.data$LandUse == "Total") |>
    dplyr::summarise(m = sum(.data$kgN_ha * .data$Area_ha / 1000)) |>
    dplyr::pull(.data$m)
  raw_mass <- sum(
    n_bal$Deposition +
      n_bal$BNF +
      n_bal$Synthetic +
      n_bal$Solid +
      n_bal$Liquid +
      n_bal$Urban
  )
  testthat::expect_equal(tot_mass, raw_mass, tolerance = 1e-12)
})

# Section 5: inst/analysis/typologies_spain_stacked_bar.R invariants ----------

testthat::test_that("stacked-bar area helpers conserve totals and shares", {
  testthat::skip_if_not_installed("ggplot2")
  env <- .tp_load_analysis_env("typologies_spain_stacked_bar.R")

  npp <- .tp_spain_npp(years = c(1960, 2000))
  all_area <- env$.sum_area_by_prov(npp)
  crop_area <- env$.sum_area_by_prov(npp, land_uses = "Cropland")
  non_crop_lu <- setdiff(unique(npp$LandUse), "Cropland")
  other_area <- env$.sum_area_by_prov(npp, land_uses = non_crop_lu)

  # Disjoint land-use partition sums back to unfiltered provincial area.
  part_sum <- dplyr::bind_rows(crop_area, other_area) |>
    dplyr::summarise(
      Area_ha = sum(.data$Area_ha),
      .by = c("Year", "Province_name")
    ) |>
    dplyr::arrange(.data$Year, .data$Province_name)
  ref_all <- dplyr::arrange(all_area, .data$Year, .data$Province_name)
  testthat::expect_equal(part_sum$Area_ha, ref_all$Area_ha)

  # Multi-year totals conserve 100% share and exact Total_ha to Mha scaling.
  colors <- whep:::.spain_typology_colors()
  colors <- colors[names(colors) != "Urban systems"]
  typos <- tibble::tribble(
    ~year, ~province_name, ~Typology,
    1960, "Lugo", "Specialized cropping systems (intensive)",
    1960, "Rioja", "Semi-natural agroecosystems",
    1960, "Araba", "Specialized livestock systems (intensive)",
    1960, "Teruel", "Connected crop-livestock systems (intensive)",
    2000, "Lugo", "Specialized cropping systems (intensive)",
    2000, "Rioja", "Semi-natural agroecosystems",
    2000, "Araba", "Specialized livestock systems (intensive)",
    2000, "Soria", "Disconnected crop-livestock systems (extensive)",
    2000, "Teruel", "Connected crop-livestock systems (intensive)"
  )

  totals <- env$.build_area_totals(all_area, typos, colors)
  testthat::expect_equal(totals$Mha, totals$Total_ha / 1e6)
  testthat::expect_true(all(totals$Percent_ha >= 0 & totals$Percent_ha <= 100))
  testthat::expect_identical(levels(totals$Typology), names(colors))

  yr_sums <- dplyr::summarise(
    totals,
    pct_sum = sum(.data$Percent_ha),
    ha_sum = sum(.data$Total_ha),
    .by = "Year"
  )
  raw_yr_sums <- dplyr::summarise(
    all_area,
    raw_ha = sum(.data$Area_ha),
    .by = "Year"
  )
  testthat::expect_equal(yr_sums$pct_sum, c(100, 100), tolerance = 1e-12)
  testthat::expect_equal(yr_sums$ha_sum, raw_yr_sums$raw_ha)

  # Stacked bar layer segment heights conserve exact total Mha per year.
  testthat::expect_s3_class(env$.stacked_bar_theme(), "theme")
  p_mha <- env$.plot_area_stacked(
    totals,
    year_breaks = c(1960, 2000),
    y_var = "Mha",
    title = "Total area",
    y_label = "Area (Mha)",
    colors = colors
  )
  testthat::expect_s3_class(p_mha, "ggplot")
  testthat::expect_identical(.tp_geom_classes(p_mha), "GeomBar")
  ld <- ggplot2::layer_data(p_mha)
  testthat::expect_equal(
    sum(ld$ymax - ld$ymin),
    sum(totals$Mha),
    tolerance = 1e-12
  )
  stack_tops <- tapply(ld$ymax, ld$x, max)
  testthat::expect_equal(
    unname(as.numeric(stack_tops)),
    raw_yr_sums$raw_ha / 1e6,
    tolerance = 1e-12
  )
})

testthat::test_that("typology_stacked_bars conserves N mass and shares", {
  testthat::skip_if_not_installed("ggplot2")
  env <- .tp_load_analysis_env("typologies_spain_stacked_bar.R")

  flows <- .tp_spain_flows(years = c(1960, 2000))
  npp <- .tp_spain_npp(years = c(1960, 2000))
  stock <- .tp_spain_stock(years = c(1960, 2000))
  saved <- rlang::env(files = character())

  withr::local_pdf(NULL)
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) stock else npp
    },
    .package = "whep"
  )
  ref_ind <- whep:::create_typologies_spain(
    n_prov_destiny = flows,
    make_map = FALSE
  ) |>
    dplyr::ungroup()

  testthat::local_mocked_bindings(
    create_typo_ts_plot = function(...) ref_ind,
    whep_read_file = function(alias, ...) npp,
    .package = "whep"
  )
  testthat::local_mocked_bindings(
    ggsave = function(filename, plot, width, height, dpi, ...) {
      saved$files <- c(saved$files, basename(filename))
      invisible(filename)
    },
    .package = "ggplot2"
  )

  tmp <- withr::local_tempdir()
  out_n <- env$typology_stacked_bars(
    out_dir = tmp,
    n_prov_destiny = flows,
    benchmark_years = c(1960, 2000)
  )

  testthat::expect_named(out_n, c("total", "pct", "p_total", "p_pct"))
  testthat::expect_s3_class(out_n$p_total, "ggplot")
  testthat::expect_s3_class(out_n$p_pct, "ggplot")
  testthat::expect_identical(.tp_geom_classes(out_n$p_total), "GeomBar")
  testthat::expect_identical(.tp_geom_classes(out_n$p_pct), "GeomBar")
  testthat::expect_identical(
    saved$files,
    c("stacked_typologies_total_new.png", "stacked_typologies_pct_new.png")
  )

  # Exact mass conservation against eligible external soil + import inputs.
  eligible_n <- flows |>
    dplyr::filter(
      (.data$origin %in%
        c("Deposition", "Fixation", "Synthetic") &
        .data$destiny %in%
          c("Cropland", "semi_natural_agroecosystems")) |
        (.data$origin == "Outside" &
          .data$destiny %in%
            c(
              "livestock_mono",
              "livestock_rum",
              "population_food",
              "population_food_inedible",
              "population_other_uses"
            ))
    ) |>
    dplyr::summarise(raw_gg = sum(.data$mg_n) / 1000, .by = "year") |>
    dplyr::arrange(.data$year)

  tot_by_yr <- out_n$total |>
    dplyr::summarise(gg = sum(.data$Total_N_input), .by = "year") |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(tot_by_yr$gg, eligible_n$raw_gg, tolerance = 1e-12)

  # Yearly shares sum to 100% and stacked bar heights conserve exact totals.
  pct_by_yr <- out_n$pct |>
    dplyr::summarise(s = sum(.data$Percent_N_input), .by = "year")
  testthat::expect_equal(pct_by_yr$s, c(100, 100), tolerance = 1e-12)
  ld_pct <- ggplot2::layer_data(out_n$p_pct)
  testthat::expect_equal(
    sum(ld_pct$ymax - ld_pct$ymin),
    200,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    unname(as.numeric(tapply(ld_pct$ymax, ld_pct$x, max))),
    c(100, 100),
    tolerance = 1e-12
  )
  ld_tot <- ggplot2::layer_data(out_n$p_total)
  testthat::expect_equal(
    sum(ld_tot$ymax - ld_tot$ymin),
    sum(eligible_n$raw_gg),
    tolerance = 1e-12
  )

  # Area stacked bars multi-year conservation and ggsave filenames.
  saved$files <- character()
  out_ar <- env$typology_area_stacked_bars(
    out_dir = tmp,
    n_prov_destiny = flows
  )
  testthat::expect_named(out_ar, c("df", "p_total", "p_pct"))
  testthat::expect_identical(
    saved$files,
    c(
      "stacked_typologies_area_new.png",
      "stacked_typologies_area_pct_new.png"
    )
  )
  ld_ar_pct <- ggplot2::layer_data(out_ar$p_pct)
  testthat::expect_equal(
    sum(ld_ar_pct$ymax - ld_ar_pct$ymin),
    200,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    unname(as.numeric(tapply(ld_ar_pct$ymax, ld_ar_pct$x, max))),
    c(100, 100),
    tolerance = 1e-12
  )
})

# Section 6: inst/analysis/intensification_specialization_plot.R invariants ---

testthat::test_that("provincial END and N productivity obey period laws", {
  env <- .tp_load_analysis_env(c(
    "typologies_spain_stacked_bar.R",
    "intensification_specialization_plot.R"
  ))

  # Two asymmetric years inside 1865-1870 verify mean-of-ratios aggregation,
  # while out-of-window years 1864 and 1900 must be dropped.
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    1865, "Lugo", "Synthetic", "Cropland", 20,
    1865, "Lugo", "Livestock", "Cropland", 80,
    1865, "Lugo", "Cropland", "population_food", 40,
    1865, "Lugo", "Cropland", "population_food_inedible", 10,
    1865, "Lugo", "Outside", "population_food_inedible", 10,
    1865, "Lugo", "Cropland", "export", 50,
    1868, "Lugo", "Synthetic", "Cropland", 600,
    1868, "Lugo", "Livestock", "Cropland", 200,
    1868, "Lugo", "Cropland", "population_food", 100,
    1864, "Lugo", "Synthetic", "Cropland", 999,
    1900, "Lugo", "Synthetic", "Cropland", 999,
    2018, "Lugo", "Synthetic", "Cropland", 80,
    2018, "Lugo", "Livestock", "Cropland", 20,
    2018, "Lugo", "Livestock", "export", 20,
    2018, "Lugo", "Outside", "livestock_rum", 100
  )

  end_df <- env$.calc_end_provincial(flows)

  testthat::expect_identical(nrow(end_df), 2L)
  testthat::expect_identical(
    levels(end_df$period),
    c("1865-1870", "1925-1930", "1965-1970", "2015-2020")
  )
  testthat::expect_true(all(
    end_df$external_dependency >= 0 & end_df$external_dependency <= 1
  ))

  # Period average equals mean of yearly external dependency ratios.
  exp_1865_70 <- mean(c(30 / 160, 600 / 900))
  testthat::expect_equal(
    end_df$external_dependency[end_df$period == "1865-1870"],
    exp_1865_70,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    end_df$external_dependency[end_df$period == "2015-2020"],
    0.9,
    tolerance = 1e-12
  )

  # Homogeneity degree 0 under positive mg_n rescaling.
  end_scaled <- env$.calc_end_provincial(
    dplyr::mutate(flows, mg_n = .data$mg_n * 4.2)
  )
  testthat::expect_equal(
    end_scaled$external_dependency,
    end_df$external_dependency,
    tolerance = 1e-12
  )

  # Provincial N productivity excludes non-agricultural Urban area and scales
  # linearly with N mass divided by agricultural area.
  npp <- tibble::tribble(
    ~year, ~province_name, ~landuse, ~area_ygpit_ha,
    1865, "Lugo", "Cropland", 500,
    1865, "Lugo", "Dehesa", 500,
    1865, "Lugo", "Urban", 9000,
    1868, "Lugo", "Cropland", 1000,
    2018, "Lugo", "Cropland", 500,
    2018, "Lugo", "Pasture_Shrubland", 500
  )
  prod_df <- env$.calc_n_productivity_prov(flows, npp)
  testthat::expect_identical(nrow(prod_df), 2L)
  # Both 1865 and 1868 produce 100 Mg N over 1000 ha, yielding 100 kg N / ha.
  testthat::expect_equal(
    prod_df$n_productivity[prod_df$period == "1865-1870"],
    100
  )
  # In 2018 only Livestock export (20 Mg N) enters over 1000 ha -> 20 kg N/ha.
  testthat::expect_equal(
    prod_df$n_productivity[prod_df$period == "2015-2020"],
    20
  )

  prod_scaled <- env$.calc_n_productivity_prov(
    dplyr::mutate(flows, mg_n = .data$mg_n * 3),
    dplyr::mutate(npp, area_ygpit_ha = .data$area_ygpit_ha * 2)
  )
  testthat::expect_equal(
    prod_scaled$n_productivity,
    prod_df$n_productivity * 1.5
  )
})

testthat::test_that(".load_spain_sf and map builders filter ES provinces", {
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_not_installed("ggplot2")
  env <- .tp_load_analysis_env(c(
    "typologies_spain_stacked_bar.R",
    "intensification_specialization_plot.R"
  ))

  tmp <- withr::local_tempdir()
  shp <- .tp_write_mini_shp(tmp)
  sf_es <- env$.load_spain_sf(shp)

  testthat::expect_s3_class(sf_es, "sf")
  testthat::expect_setequal(
    sf_es$name_clean,
    c("Lugo", "Rioja", "Araba", "Soria", "Teruel", "Illes_Balears")
  )
  testthat::expect_false(any(
    c("Las_Palmas", "Tenerife", "Paris") %in% sf_es$name_clean
  ))

  flows <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    1866, "Lugo", "Synthetic", "Cropland", 40,
    1866, "Lugo", "Livestock", "Cropland", 60,
    1866, "Lugo", "Cropland", "population_food", 50,
    2016, "Rioja", "Synthetic", "Cropland", 70,
    2016, "Rioja", "Livestock", "Cropland", 30,
    2016, "Rioja", "Cropland", "export", 80
  )
  npp <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    1866, "Lugo", "Cropland", 1000,
    2016, "Rioja", "Cropland", 2000
  )

  withr::local_pdf(NULL)
  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() flows,
    whep_read_file = function(alias, ...) npp,
    .package = "whep"
  )

  # Lugo 1866 counts Cropland->population_food as internal (40 / 150), while
  # Rioja 2016 excludes Cropland->export from END (70 / 100).
  res_end <- env$external_dependency_maps(shapefile_path = shp)
  testthat::expect_s3_class(res_end$plot, "ggplot")
  testthat::expect_identical(.tp_geom_classes(res_end$plot), "GeomSf")
  testthat::expect_equal(
    res_end$data$external_dependency,
    c(40 / 150, 70 / 100),
    tolerance = 1e-12
  )

  res_prod <- env$n_productivity_maps(shapefile_path = shp)
  testthat::expect_s3_class(res_prod$plot, "ggplot")
  testthat::expect_identical(.tp_geom_classes(res_prod$plot), "GeomSf")
  testthat::expect_equal(res_prod$data$n_productivity, c(50, 40))

  testthat::expect_error(
    env$external_dependency_maps(
      shapefile_path = file.path(tmp, "nope.shp")
    ),
    "Provinces shapefile not found"
  )
})

testthat::test_that("intensification and circularity plots obey bounds", {
  testthat::skip_if_not_installed("ggplot2")
  env <- .tp_load_analysis_env(c(
    "typologies_spain_stacked_bar.R",
    "intensification_specialization_plot.R"
  ))

  # Multi-year fixture inside [1860, 2023] with all 3 boxes in both provinces.
  mk_yr <- function(yr, syn_mult) {
    tibble::tribble(
      ~year, ~province_name, ~box, ~item, ~origin, ~destiny, ~mg_n,
      yr, "Lugo", "Cropland", "Wheat", "Synthetic", "Cropland", 20 * syn_mult,
      yr, "Lugo", "Cropland", "Wheat", "Livestock", "Cropland", 30,
      yr, "Lugo", "Cropland", "Wheat", "People", "Cropland", 10,
      yr, "Lugo", "Cropland", "Wheat", "Fixation", "Cropland", 20,
      yr, "Lugo", "Cropland", "Wheat", "Deposition", "Cropland", 20,
      yr, "Lugo", "Cropland", "Wheat", "Cropland", "population_food", 40,
      yr, "Lugo", "Cropland", "Barley", "Cropland", "livestock_rum", 20,
      yr, "Lugo", "Cropland", "Soy", "Outside", "livestock_mono", 20,
      yr, "Lugo", "Livestock", "Milk", "Livestock", "population_food", 40,
      yr, "Lugo", "semi_natural_agroecosystems", "Grass",
      "semi_natural_agroecosystems", "livestock_rum", 20,
      yr, "Soria", "Cropland", "Wheat", "Synthetic", "Cropland",
      10 * syn_mult,
      yr, "Soria", "Cropland", "Wheat", "Livestock", "Cropland", 20,
      yr, "Soria", "Cropland", "Wheat", "Deposition", "Cropland", 20,
      yr, "Soria", "Cropland", "Wheat", "Cropland", "population_food", 30,
      yr, "Soria", "Cropland", "Soy", "Outside", "livestock_rum", 10,
      yr, "Soria", "Cropland", "Barley", "Cropland", "livestock_rum", 10,
      yr, "Soria", "Livestock", "Milk", "Livestock", "population_food", 20,
      yr, "Soria", "semi_natural_agroecosystems", "Grass",
      "semi_natural_agroecosystems", "livestock_rum", 10
    )
  }
  flows <- dplyr::bind_rows(mk_yr(1860, 1), mk_yr(1960, 2), mk_yr(2020, 3))
  npp <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    1860, "Lugo", "Cropland", 1000,
    1860, "Lugo", "Dehesa", 500,
    1860, "Soria", "Cropland", 1000,
    1960, "Lugo", "Cropland", 1000,
    1960, "Lugo", "Dehesa", 500,
    1960, "Soria", "Cropland", 1000,
    2020, "Lugo", "Cropland", 1000,
    2020, "Lugo", "Dehesa", 500,
    2020, "Soria", "Cropland", 1000
  )
  items <- tibble::tribble(
    ~Name_biomass, ~Cat_1,
    "Wheat", "Cereals",
    "Barley", "Cereals",
    "Milk", "Livestock",
    "Grass", "Forage"
  )
  typos <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1860, "Lugo", "Connected crop-livestock systems (extensive)",
    1860, "Soria", "Semi-natural agroecosystems",
    1960, "Lugo", "Specialized cropping systems (intensive)",
    1960, "Soria", "Connected crop-livestock systems (intensive)",
    2020, "Lugo", "Specialized cropping systems (intensive)",
    2020, "Soria", "Disconnected crop-livestock systems (intensive)"
  )

  withr::local_pdf(NULL)
  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() flows,
    create_n_nat_destiny = function() flows,
    create_typo_ts_plot = function(...) typos,
    whep_read_file = function(alias, ...) {
      if (identical(alias, "codes_coefs")) items else npp
    },
    .package = "whep"
  )

  # National external dependency and composition conservation.
  ext_nat <- suppressWarnings(env$ext_dep_plot_national())
  testthat::expect_s3_class(ext_nat$dependency_plot, "ggplot")
  testthat::expect_s3_class(ext_nat$composition_plot, "ggplot")
  testthat::expect_equal(
    ext_nat$data$external_GgN + ext_nat$data$internal_GgN,
    ext_nat$data$total_GgN
  )
  testthat::expect_true(all(
    ext_nat$data$external_dependency >= 0 &
      ext_nat$data$external_dependency <= 1
  ))
  comp_sums <- ext_nat$composition_plot$data |>
    dplyr::summarise(s = sum(.data$value), .by = "year")
  testthat::expect_equal(comp_sums$s, rep(100, 3L), tolerance = 1e-12)

  # Box shares sum to 1 per year and HHI lies in [1/3, 1].
  sys_sh <- suppressWarnings(env$system_shares_plot())
  testthat::expect_s3_class(sys_sh$plot, "ggplot")
  testthat::expect_identical(.tp_geom_classes(sys_sh$plot), "GeomArea")
  box_yr_sums <- dplyr::summarise(
    sys_sh$data,
    s = sum(.data$share),
    .by = "year"
  )
  testthat::expect_equal(box_yr_sums$s, rep(1, 3L), tolerance = 1e-12)

  hhi <- suppressWarnings(env$spec_hhi_prod_plot())
  testthat::expect_s3_class(hhi$plot, "ggplot")
  testthat::expect_true(all(hhi$data$HHI >= 1 / 3 & hhi$data$HHI <= 1))
  # spec_hhi_prod_plot groups by box, including Outside feed in box Cropland.
  lugo_hhi <- (80 / 140)^2 + (40 / 140)^2 + (20 / 140)^2
  soria_hhi <- (50 / 80)^2 + (20 / 80)^2 + (10 / 80)^2
  testthat::expect_equal(
    hhi$data$HHI[[1L]],
    mean(c(lugo_hhi, soria_hhi)),
    tolerance = 1e-12
  )

  # System N indicators, fertilizer dependency, and NRR identities.
  n_ind <- suppressWarnings(env$n_indicators_ts_plot())
  testthat::expect_s3_class(n_ind$plot, "ggplot")
  testthat::expect_true(all(
    n_ind$data$circularity + n_ind$data$synth_share <= 100 + 1e-12
  ))
  testthat::expect_true(all(
    n_ind$data$food_self_suf >= 0 & n_ind$data$food_self_suf <= 100
  ))

  fert_ts <- suppressWarnings(env$nue_fertilizer_timeseries_plot())
  fert_traj <- suppressWarnings(env$nue_fertilizer_trajectory_plot())
  testthat::expect_s3_class(fert_ts$plot, "ggplot")
  testthat::expect_s3_class(fert_traj$plot, "ggplot")
  testthat::expect_equal(
    fert_ts$data$fertilizer_dependency,
    fert_ts$data$synthetic_share + fert_ts$data$organic_share,
    tolerance = 1e-12
  )
  testthat::expect_equal(fert_traj$data$NUE, fert_ts$data$NUE)
  testthat::expect_equal(
    fert_traj$data$fertilizer_dependency,
    fert_ts$data$fertilizer_dependency
  )

  nrr <- suppressWarnings(env$nrr_cropland_timeseries_plot())
  testthat::expect_s3_class(nrr$plot, "ggplot")
  testthat::expect_equal(
    nrr$data$surplus,
    nrr$data$crop_input - nrr$data$crop_output
  )
  testthat::expect_equal(
    nrr$data$NRR,
    nrr$data$recycled / (nrr$data$recycled + nrr$data$surplus) * 100
  )

  # Intensification, trajectories, secondary-axis, and Shannon diversity.
  int_ts <- env$intens_ts_plot()
  testthat::expect_s3_class(int_ts$plot, "ggplot")
  testthat::expect_equal(
    int_ts$data$system_productivity,
    int_ts$data$system_N * 1000 / int_ts$data$agri_area
  )

  y_nue <- env$yield_nue_trajectory_plot()
  i_trj <- env$intens_traj_plot()
  testthat::expect_s3_class(y_nue$plot, "ggplot")
  testthat::expect_s3_class(i_trj$plot, "ggplot")
  testthat::expect_equal(y_nue$data$yield, i_trj$data$land_productivity)

  spec_ts <- suppressWarnings(env$intens_spec_ts())
  testthat::expect_s3_class(spec_ts$plot, "ggplot")
  base_row <- spec_ts$data[spec_ts$data$year == min(spec_ts$data$year), ]
  testthat::expect_equal(base_row$intensification_index, 100)
  testthat::expect_equal(base_row$specialization_index, 100)

  ci <- env$circ_intens_plot()
  testthat::expect_s3_class(ci$plot, "ggplot")
  testthat::expect_true(all(
    ci$data$circularity >= 0 & ci$data$circularity <= 1
  ))
  testthat::expect_identical(
    levels(ci$data$Period),
    c("1860-1900", "1900-1950", "1950-1990", "1990-2023")
  )

  cn_ts <- suppressWarnings(env$circ_nue_crop_ts_plot())
  testthat::expect_s3_class(cn_ts$plot, "ggplot")
  testthat::expect_true(all(
    cn_ts$data$circularity >= 0 & cn_ts$data$circularity <= 100
  ))

  cn_trj <- env$circ_nue_traj_plot()
  testthat::expect_s3_class(cn_trj$plot, "ggplot")
  testthat::expect_true(all(
    cn_trj$data$circularity >= 0 & cn_trj$data$circularity <= 1
  ))

  pdiv <- suppressWarnings(env$production_diversity_plot())
  testthat::expect_s3_class(pdiv$plot, "ggplot")
  testthat::expect_true(all(
    pdiv$data$diversity >= 0 & pdiv$data$diversity <= 1
  ))

  sdiv <- suppressWarnings(env$spatial_diversity())
  testthat::expect_s3_class(sdiv$plot, "ggplot")
  testthat::expect_true(all(sdiv$data$H_norm >= 0 & sdiv$data$H_norm <= 1))

  sec <- suppressWarnings(env$intens_spec_sec_axis())
  testthat::expect_s3_class(sec$plot, "ggplot")
  testthat::expect_identical(
    .tp_geom_classes(sec$plot),
    c("GeomLine", "GeomLine")
  )
  testthat::expect_true(all(
    sec$data$specialization >= 0 & sec$data$specialization <= 1
  ))

  withr::with_seed(42L, {
    isp <- env$intens_spec_plot()
  })
  testthat::expect_s3_class(isp$plot, "ggplot")
  testthat::expect_identical(.tp_geom_classes(isp$plot), "GeomPoint")
  testthat::expect_equal(
    isp$data$specialization,
    pmax(isp$data$synthetic_share, isp$data$feed_import_share)
  )
})
