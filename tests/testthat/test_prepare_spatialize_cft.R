# Offline tests for LPJmL CFT-to-PFT mapping in
# inst/scripts/prepare_spatialize_all.R (whep#1523).

.load_prep_cft_env <- function() {
  path <- .prepare_spatialize_path()
  if (!nzchar(path)) {
    .skip_no_prepare_spatialize()
  }
  testthat::skip_if_not_installed("ncdf4")
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

.expected_lpjml_cfts <- function() {
  c(
    "temperate_cereals",
    "rice",
    "maize",
    "tropical_cereals",
    "pulses",
    "temperate_roots",
    "tropical_roots",
    "oil_crops_sunflower",
    "oil_crops_soybean",
    "oil_crops_groundnut",
    "oil_crops_rapeseed",
    "sugarcane",
    "others"
  )
}

testthat::test_that("cft_mapping covers all 159 crops in 13 LPJmL classes", {
  cm <- whep::cft_mapping
  testthat::expect_identical(nrow(cm), 159L)
  testthat::expect_identical(anyDuplicated(cm$item_prod_code), 0L)
  testthat::expect_false(anyNA(cm$cft_name))
  testthat::expect_false(anyNA(cm$cft_lpjml))
  testthat::expect_setequal(unique(cm$cft_lpjml), .expected_lpjml_cfts())

  # Each granular cft_name must map to exactly one cft_lpjml parent.
  per_cft <- cm |>
    dplyr::summarise(
      n_lpjml = dplyr::n_distinct(.data$cft_lpjml),
      .by = "cft_name"
    )
  testthat::expect_true(all(per_cft$n_lpjml == 1L))
})

testthat::test_that("all 159 crops resolve to valid LPJmL PFTs with zero drops", {
  env <- .load_prep_cft_env()
  cm <- env$.read_cft_mapping()
  testthat::expect_identical(nrow(cm), 159L)

  testthat::expect_identical(names(env$cft_to_pft), .expected_lpjml_cfts())
  testthat::expect_identical(unname(env$cft_to_pft), 1L:13L)

  cft_map <- env$.build_lpjml_cft_map(cm)
  testthat::expect_identical(nrow(cft_map), 159L)
  testthat::expect_false(anyNA(cft_map$pft))
  testthat::expect_true(all(cft_map$pft %in% 1L:13L))
  testthat::expect_identical(sum(cft_map$pft == 13L), 118L)

  # Key granular `others` subclasses previously dropped under cft_name lookup.
  check_others <- c(
    cotton = 328L,
    olives = 260L,
    dates = 577L,
    grapes = 560L,
    tomatoes = 388L,
    other_vegetables = 463L,
    apples = 515L,
    bananas = 486L,
    oranges = 490L,
    almonds = 221L,
    coffee = 656L,
    cocoa = 661L,
    oil_palm = 254L,
    coconuts = 248L,
    tea = 667L,
    tobacco = 826L,
    rubber = 836L
  )
  sub <- cft_map[cft_map$item_prod_code %in% check_others, ]
  testthat::expect_identical(nrow(sub), length(check_others))
  testthat::expect_true(all(sub$cft_lpjml == "others"))
  testthat::expect_true(all(sub$pft == 13L))
})

testthat::test_that(".attach_lpjml_cft_pft keeps all 159 crops and area", {
  env <- .load_prep_cft_env()
  cm <- env$.read_cft_mapping()
  cft_map <- env$.build_lpjml_cft_map(cm)

  crops <- tibble::tibble(
    lon = -102.25,
    lat = 33.25,
    year = 2010L,
    item_prod_code = cm$item_prod_code,
    rainfed_ha = rep(100, nrow(cm)),
    irrigated_ha = rep(50, nrow(cm))
  )

  out <- env$.attach_lpjml_cft_pft(crops, cft_map)
  testthat::expect_identical(nrow(out), 159L)
  testthat::expect_false(anyNA(out$pft))
  testthat::expect_true(all(out$pft %in% 1L:13L))
  testthat::expect_equal(sum(out$rainfed_ha), 159 * 100)
  testthat::expect_equal(sum(out$irrigated_ha), 159 * 50)
  testthat::expect_identical(sum(out$cft_lpjml == "others"), 118L)
  testthat::expect_identical(out$pft[out$item_prod_code == 328L], 13L)
  testthat::expect_identical(out$cft_name[out$item_prod_code == 328L], "cotton")

  # Empty crop table keeps the expected CFT/PFT schema.
  empty_out <- env$.attach_lpjml_cft_pft(crops[0L, ], cft_map)
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_true(all(
    c("cft_name", "cft_lpjml", "pft") %in% names(empty_out)
  ))
})

testthat::test_that(".write_lu_nc_chunk maps granular others to PFT 13 and 29", {
  env <- .load_prep_cft_env()
  captured <- NULL
  env$.pft_nc_write_chunk <- function(nc_info, data_dt, ...) {
    captured <<- data_dt
  }

  grid <- env$make_target_grid()
  row_area_ha <- env$cell_area_ha_by_lat(grid$lat)
  lat_idx <- which.min(abs(grid$lat - 33.25))
  cell_ha <- row_area_ha[lat_idx]

  cft_chunk <- tibble::tribble(
    ~cft_name,           ~cft_lpjml,          ~rf_f, ~ir_f,
    "temperate_cereals", "temperate_cereals", 0.10,  0.05,
    "cotton",            "others",            0.04,  0.12,
    "oil_crops_olives",  "others",            0.03,  0.01,
    "tropical_fruits",   "others",            0.02,  0.02,
    "grapes",            "others",            0.01,  0.01,
    "vegetables",        "others",            0.03,  0.02,
    "temperate_fruits",  "others",            0.02,  0.01,
    "coffee",            "others",            0.01,  0.00,
    "cocoa",             "others",            0.01,  0.00,
    "oil_crops_oilpalm", "others",            0.02,  0.01
  ) |>
    dplyr::mutate(
      lon = -102.25,
      lat = 33.25,
      year = 2010L,
      rainfed_ha = .data$rf_f * cell_ha,
      irrigated_ha = .data$ir_f * cell_ha
    ) |>
    dplyr::select(-"rf_f", -"ir_f")

  env$.write_lu_nc_chunk(
    list(),
    cft_chunk,
    NULL,
    2010L,
    2010L,
    grid,
    row_area_ha,
    landuse_floor = "none"
  )

  testthat::expect_setequal(captured$pft, c(1L, 13L, 17L, 29L))
  testthat::expect_equal(captured$value[captured$pft == 1L], 0.10)
  testthat::expect_equal(captured$value[captured$pft == 17L], 0.05)
  testthat::expect_equal(captured$value[captured$pft == 13L], 0.19)
  testthat::expect_equal(captured$value[captured$pft == 29L], 0.20)

  # LPJmL-level cft_name without cft_lpjml remains supported for callers.
  captured <- NULL
  lpjml_only <- tibble::tibble(
    lon = -102.25,
    lat = 33.25,
    year = 2010L,
    cft_name = "others",
    rainfed_ha = 0.05 * cell_ha,
    irrigated_ha = 0.04 * cell_ha
  )
  env$.write_lu_nc_chunk(
    list(),
    lpjml_only,
    NULL,
    2010L,
    2010L,
    grid,
    row_area_ha,
    landuse_floor = "none"
  )
  testthat::expect_setequal(captured$pft, c(13L, 29L))
  testthat::expect_equal(captured$value[captured$pft == 13L], 0.05)
  testthat::expect_equal(captured$value[captured$pft == 29L], 0.04)
})

testthat::test_that("unmapped CFTs abort loudly with whep_lpjml_unmapped_cft", {
  env <- .load_prep_cft_env()

  testthat::expect_error(
    env$.resolve_lpjml_pft("unknown_cft"),
    class = "whep_lpjml_unmapped_cft"
  )
  testthat::expect_error(
    env$.resolve_lpjml_pft("cotton"),
    class = "whep_lpjml_unmapped_cft"
  )
  testthat::expect_error(
    env$.resolve_lpjml_pft(c("rice", NA_character_)),
    class = "whep_lpjml_unmapped_cft"
  )

  bad_mapping <- tibble::tribble(
    ~item_prod_code, ~cft_name, ~cft_lpjml,
    15L,             "temperate_cereals", "temperate_cereals",
    999L,            "mystery",           "mystery_lpjml"
  )
  testthat::expect_error(
    env$.build_lpjml_cft_map(bad_mapping),
    class = "whep_lpjml_unmapped_cft"
  )

  missing_col_mapping <- dplyr::select(bad_mapping, -"cft_lpjml")
  testthat::expect_error(
    env$.build_lpjml_cft_map(missing_col_mapping),
    class = "whep_lpjml_unmapped_cft"
  )

  cft_map <- env$.build_lpjml_cft_map(env$.read_cft_mapping())
  bad_crop <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2010L,
    item_prod_code = c(15L, 999999L),
    rainfed_ha = c(10, 20),
    irrigated_ha = c(5, 5)
  )
  testthat::expect_error(
    env$.attach_lpjml_cft_pft(bad_crop, cft_map),
    class = "whep_lpjml_unmapped_cft"
  )

  env$.pft_nc_write_chunk <- function(nc_info, data_dt, ...) invisible(NULL)
  grid <- env$make_target_grid()
  row_area_ha <- env$cell_area_ha_by_lat(grid$lat)

  bad_lu_lpjml <- tibble::tibble(
    lon = -102.25,
    lat = 33.25,
    year = 2010L,
    cft_lpjml = "unknown_cft",
    rainfed_ha = 100,
    irrigated_ha = 0
  )
  testthat::expect_error(
    env$.write_lu_nc_chunk(
      list(),
      bad_lu_lpjml,
      NULL,
      2010L,
      2010L,
      grid,
      row_area_ha,
      landuse_floor = "none"
    ),
    class = "whep_lpjml_unmapped_cft"
  )

  # Passing a granular cft_name without cft_lpjml aborts instead of dropping.
  granular_only <- tibble::tibble(
    lon = -102.25,
    lat = 33.25,
    year = 2010L,
    cft_name = "cotton",
    rainfed_ha = 100,
    irrigated_ha = 0
  )
  testthat::expect_error(
    env$.write_lu_nc_chunk(
      list(),
      granular_only,
      NULL,
      2010L,
      2010L,
      grid,
      row_area_ha,
      landuse_floor = "none"
    ),
    class = "whep_lpjml_unmapped_cft"
  )

  missing_cft_cols <- tibble::tibble(
    lon = -102.25,
    lat = 33.25,
    year = 2010L,
    rainfed_ha = 100,
    irrigated_ha = 0
  )
  testthat::expect_error(
    env$.write_lu_nc_chunk(
      list(),
      missing_cft_cols,
      NULL,
      2010L,
      2010L,
      grid,
      row_area_ha,
      landuse_floor = "none"
    ),
    class = "whep_lpjml_unmapped_cft"
  )
})
