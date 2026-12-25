# Offline unit tests for inst/scripts/compare_grassland_split_exceedance.R
# (whep#1315). The script is sourced into a local environment and skips on a
# tarball install because `^inst/scripts$` is in .Rbuildignore.

.split_cmp_script_path <- function() {
  path <- system.file(
    "scripts",
    "compare_grassland_split_exceedance.R",
    package = "whep"
  )
  if (nzchar(path) && file.exists(path)) {
    return(path)
  }
  path <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "compare_grassland_split_exceedance.R"
  )
  if (file.exists(path)) {
    return(path)
  }
  ""
}

.load_split_cmp_env <- function() {
  path <- .split_cmp_script_path()
  if (!nzchar(path)) {
    testthat::skip(paste(
      "inst/scripts/compare_grassland_split_exceedance.R is not in the",
      "built package (`^inst/scripts$` is in .Rbuildignore)."
    ))
  }
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

# Pure polity_code fixture matching helper_nbx_grassland_split.R geometry:
#   A (0.25): crop 100 ha (ara 50) + igl 50 ha (igl 80) -> all 60 on 150 ha.
#             ESP-1978-2025 crop 8 + FRA-1962-2025 crop 1 + ESP grass 3 = 12 t.
#   B (0.75): crop 100 ha (ara 50) + ext 200 ha (ext 30).
#             ESP crop 15 (managed exc 10) + ESP grass 2 (ext headroom 4).
#   C (1.25): ext-only 80 ha (ext 12), promoted to intensive in 2015 (borrows
#             A's igl 80 -> allow 6.4 t vs 6 t -> 0 overshoot).
#   D (2.25): crop 50 ha (ara 70) + igl 100 ha (igl 25) -> all 40 on 150 ha.
#             Demoted to extensive in 2015 (managed 3 vs 3.5 -> 0; ext 5 vs
#             1.2 borrowed from C -> 3.8 overshoot).
#   E (2.75): crop 100 ha (ara 50), no IMAGE grass, WHEP grass 20 ha (borrows
#             C's 12 -> allow 0.24 vs 1 -> 0.76 overshoot).
#   F (5.25): ext-only 60 ha (ext 10), FRA crop 2 (zero_land excluded!) +
#             FRA grass 1 (0.4 overshoot).
#   G (3.75): crop 100 ha (ara 70), absent from classes (9 vs 7 -> 2 over).
.cmp_pol_surplus <- function(year = 2015L) {
  pol_map <- c("1" = "ESP-1978-2025", "2" = "FRA-1962-2025")
  .gs_surplus(year = year) |>
    dplyr::mutate(
      polity_code = unname(pol_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
}

.cmp_crit_ara <- function() {
  tibble::tribble(
    ~cell, ~value, ~source_area_ha,
    "A",   50,     100,
    "B",   50,     100,
    "D",   70,     50,
    "E",   50,     100,
    "G",   70,     100
  ) |>
    dplyr::mutate(
      lon = unname(.gs_lon()[.data$cell]),
      lat = 0.25,
      image_region = 11L,
      critical_var = "critical_n_surplus",
      critical_threshold = "mi",
      critical_land_use = "ara",
      critical_year = 2010L
    ) |>
    dplyr::select(-"cell")
}

.cmp_ag_land <- function(year = 2015L) {
  tibble::tibble(
    polity_code = c("ESP-1978-2025", "FRA-1962-2025"),
    year = as.integer(year),
    area_ha = c(780, 90)
  )
}

testthat::test_that("compare_grassland_split reproduces hand-derived 2015 sums", {
  env <- .load_split_cmp_env()
  res <- env$compare_grassland_split(
    surplus = .cmp_pol_surplus(2015L),
    critical_ara = .cmp_crit_ara(),
    critical_all = .gs_critical("all"),
    grassland = .gs_grassland(),
    year = 2015L,
    threshold = "mi",
    negative_critical = "clamp",
    top_n = 10L
  )

  g <- res$global_summary
  pick <- \(run_nm, col) g[[col]][g$run == run_nm]

  # Hand-derived totals in tonnes (divided by 1e6 for Tg N):
  #   ara:       actual 40 (F crop 2 out_of_domain), critical 25.5, over 16.
  #   all_none:  actual 51 (C 6, F 3 out_of_domain), critical 32, over 19.
  #   all_split: managed actual 49, critical 35.9, over 15;
  #              extensive actual 9, critical 8.04, over 4.96;
  #              total actual 58, critical 43.94, over 19.96 (excl F crop 2).
  testthat::expect_equal(pick("ara", "compared_pressure_tg"), 40 / 1e6)
  testthat::expect_equal(pick("ara", "critical_allowance_tg"), 25.5 / 1e6)
  testthat::expect_equal(pick("ara", "positive_overshoot_tg"), 16 / 1e6)

  testthat::expect_equal(pick("all_none", "compared_pressure_tg"), 51 / 1e6)
  testthat::expect_equal(pick("all_none", "critical_allowance_tg"), 32 / 1e6)
  testthat::expect_equal(pick("all_none", "positive_overshoot_tg"), 19 / 1e6)

  testthat::expect_equal(
    pick("all_image_density", "compared_pressure_tg"),
    58 / 1e6
  )
  testthat::expect_equal(
    pick("all_image_density", "critical_allowance_tg"),
    43.94 / 1e6
  )
  testthat::expect_equal(
    pick("all_image_density", "positive_overshoot_tg"),
    19.96 / 1e6
  )
  testthat::expect_equal(
    pick("all_image_density_managed", "positive_overshoot_tg"),
    15 / 1e6
  )
  testthat::expect_equal(
    pick("all_image_density_extensive", "positive_overshoot_tg"),
    4.96 / 1e6
  )

  # Delta from none (19 t) to image_density (19.96 t): +0.96 t (+5.05263%).
  testthat::expect_equal(res$overshoot_delta$delta_overshoot_tg, 0.96 / 1e6)
  testthat::expect_equal(
    res$overshoot_delta$delta_overshoot_pct,
    100 * 0.96 / 19
  )

  # Excluded pressure: F crop (2 t) under zero_land managed; 9 t under
  # all_none out_of_domain (C 6 + F 3).
  zl_m <- dplyr::filter(
    res$excluded_pressure,
    .data$run == "all_image_density",
    .data$component == "managed",
    .data$reason == "zero_land"
  )
  testthat::expect_identical(zl_m$n_cells, 1L)
  testthat::expect_equal(zl_m$excluded_pressure_tg, 2 / 1e6)
  testthat::expect_equal(zl_m$pct_of_scope_pressure, 100 * 2 / 60)

  ood_none <- dplyr::filter(
    res$excluded_pressure,
    .data$run == "all_none",
    .data$reason == "out_of_domain"
  )
  testthat::expect_identical(ood_none$n_cells, 2L)
  testthat::expect_equal(ood_none$excluded_pressure_tg, 9 / 1e6)

  # Top countries keyed on polity_code: ESP carries almost all overshoot,
  # FRA gets 1/12 * 3 = 0.25 from cell A + 0.4 from cell F = 0.65 t.
  testthat::expect_identical(
    res$top_countries$polity_code,
    c("ESP-1978-2025", "FRA-1962-2025")
  )
  testthat::expect_equal(
    res$top_countries$split_overshoot_tg,
    c(19.31, 0.65) / 1e6
  )
  testthat::expect_equal(
    res$top_countries$none_overshoot_tg,
    c(18.75, 0.25) / 1e6
  )

  # Invariants all pass; cell D is demoted, unaffected cells match exactly.
  testthat::expect_true(res$invariants$all_passed)
  testthat::expect_equal(
    res$invariants$pressure_conservation$max_abs_diff_t,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$invariants$pressure_conservation$max_excluded_col_diff_t,
    0,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    res$invariants$allowance_unaffected$n_affected_demoted,
    1L
  )
  testthat::expect_identical(
    res$invariants$allowance_unaffected$n_unaffected,
    4L
  )
  unaff_all <- dplyr::filter(
    res$invariants$allowance_unaffected$summary,
    .data$group == "unaffected_all"
  )
  testthat::expect_equal(unaff_all$max_abs_diff_t, 0, tolerance = 1e-12)
})

testthat::test_that("2010 classes keep zero switches and exact allowance parity", {
  env <- .load_split_cmp_env()
  # Include a negative-critical mixed cell (cell A: ara -60, igl 30 -> all -30)
  # under negative_critical = "clamp" to verify component-level clamping matches
  # unsplit clamping on 2010 classes.
  gl <- .gs_grassland()
  a_lon <- .gs_lon()[["A"]]
  gl$critical_ara <- dplyr::mutate(
    gl$critical_ara,
    value = dplyr::if_else(.data$lon == a_lon, -60, .data$value)
  )
  gl$critical_igl <- dplyr::mutate(
    gl$critical_igl,
    value = dplyr::if_else(.data$lon == a_lon, 30, .data$value)
  )
  crit_all <- dplyr::mutate(
    .gs_critical("all"),
    critical_kgn_ha = dplyr::if_else(
      .data$lon == a_lon,
      -30,
      .data$critical_kgn_ha
    )
  )
  crit_ara <- dplyr::mutate(
    .cmp_crit_ara(),
    value = dplyr::if_else(.data$lon == a_lon, -60, .data$value)
  )

  res <- env$compare_grassland_split(
    surplus = .cmp_pol_surplus(2010L),
    critical_ara = crit_ara,
    critical_all = crit_all,
    grassland = gl,
    year = 2010L,
    negative_critical = "clamp"
  )

  allow <- res$invariants$allowance_unaffected
  testthat::expect_true(res$invariants$all_passed)
  testthat::expect_identical(allow$n_affected_demoted, 0L)
  testthat::expect_identical(allow$n_affected_promoted, 0L)
  testthat::expect_identical(allow$n_affected_igl_unrated, 0L)
  testthat::expect_identical(allow$n_affected_other, 0L)
  testthat::expect_identical(allow$n_unaffected, allow$n_none_valid)
  unaff <- dplyr::filter(allow$summary, .data$group == "unaffected_all")
  testthat::expect_equal(unaff$max_abs_diff_t, 0, tolerance = 1e-12)
})

testthat::test_that("pressure conservation holds across every exclusion reason", {
  env <- .load_split_cmp_env()
  # Combine four distinct exclusion paths in one run:
  #   - cell A: unrated IGL (3 t excluded_igl_actual_n_t, cropland valid)
  #   - cell F: managed zero_land (2 t) + extensive missing_critical (1 t)
  #   - cell H (7.25): stray crop cell out_of_domain (4 t)
  gl <- .gs_grassland()
  a_lon <- .gs_lon()[["A"]]
  f_id <- .gs_cell_id("F")
  gl$critical_igl <- dplyr::filter(gl$critical_igl, .data$lon != a_lon)
  gl$classes <- dplyr::mutate(
    gl$classes,
    image_region = dplyr::if_else(
      .data$cell_id == f_id,
      NA_integer_,
      .data$image_region
    )
  )
  gl$extensive_budget <- dplyr::mutate(
    gl$extensive_budget,
    ext_surplus_kgn_ha = dplyr::if_else(
      .data$cell_id == f_id,
      NA_real_,
      .data$ext_surplus_kgn_ha
    )
  )
  stray <- tibble::tibble(
    polity_code = "FRA-1962-2025",
    item_cbs_code = 2511L,
    area_ha = 20,
    surplus_n_t = 4,
    lon = 7.25,
    lat = 0.25,
    year = 2015L,
    n_input_std_t = 4
  )
  surplus <- dplyr::bind_rows(.cmp_pol_surplus(2015L), stray)

  res <- env$compare_grassland_split(
    surplus = surplus,
    critical_ara = .cmp_crit_ara(),
    critical_all = .gs_critical("all"),
    grassland = gl,
    year = 2015L
  )

  p <- res$invariants$pressure_conservation
  testthat::expect_true(p$passed)
  testthat::expect_identical(p$n_only_none, 0L)
  testthat::expect_identical(p$n_only_split, 0L)
  testthat::expect_equal(p$max_abs_diff_t, 0, tolerance = 1e-12)
  testthat::expect_equal(p$max_excluded_col_diff_t, 0, tolerance = 1e-12)
  # Total pressure = 60 + 4 = 64 t; excluded = 3 (A igl) + 2 (F crop) +
  # 1 (F ext) + 4 (H ood) = 10 t.
  testthat::expect_equal(p$sum_none_tg, 64 / 1e6)
  testthat::expect_equal(p$sum_excluded_tg, 10 / 1e6)

  excl <- dplyr::filter(res$excluded_pressure, .data$run == "all_image_density")
  pick_e <- \(comp, rsn) {
    excl$excluded_pressure_tg[excl$component == comp & excl$reason == rsn]
  }
  testthat::expect_equal(pick_e("igl_unrated", "missing_critical"), 3 / 1e6)
  testthat::expect_equal(pick_e("managed", "zero_land"), 2 / 1e6)
  testthat::expect_equal(pick_e("extensive", "missing_critical"), 1 / 1e6)
  testthat::expect_equal(pick_e("total", "out_of_domain"), 4 / 1e6)
  testthat::expect_identical(
    res$invariants$allowance_unaffected$n_affected_igl_unrated,
    1L
  )
})

testthat::test_that("compare_split_sjos reports valid_input_fraction and flips", {
  env <- .load_split_cmp_env()
  # Make FRA cross the 0.5 beyond_share threshold when cell F's extensive
  # grassland enters the comparison under the split:
  #   Under none: FRA only has cell A crop (surplus 1 t in an exceeding cell ->
  #   beyond_share = 1.0, Exceedance). Add cell E crop for FRA with surplus 2 t
  #   (in a non-exceeding cell: E managed actual 6 vs 5 -> wait, keep E within
  #   boundary by setting ESP crop in E to 1 and FRA crop in E to 2 -> E total
  #   3 <= 5, Within_boundary).
  #   Then under none: FRA positive_surplus = 1 (A, exc) + 2 (E, within) = 3 ->
  #     beyond_share = 1/3 <= 0.5 (Within_boundary).
  #   Under split: FRA gains F extensive (surplus 3 vs 0.6 -> exceeding!) ->
  #     positive_surplus = 1 + 2 + 3 = 6, exceeding_surplus = 1 + 3 = 4 ->
  #     beyond_share = 4/6 = 2/3 > 0.5 (Exceedance)!
  surplus <- .cmp_pol_surplus(2015L) |>
    dplyr::mutate(
      surplus_n_t = dplyr::case_when(
        .data$lon == .gs_lon()[["E"]] & .data$item_cbs_code == 2511L ~ 1,
        .data$lon == .gs_lon()[["F"]] & .data$item_cbs_code == 3000L ~ 3,
        .default = .data$surplus_n_t
      ),
      n_input_std_t = .data$surplus_n_t
    ) |>
    dplyr::bind_rows(tibble::tibble(
      polity_code = "FRA-1962-2025",
      item_cbs_code = 2513L,
      area_ha = 30,
      surplus_n_t = 2,
      lon = .gs_lon()[["E"]],
      lat = 0.25,
      year = 2015L,
      n_input_std_t = 2
    ))
  nourishment <- tibble::tibble(
    year = 2015L,
    polity_code = c("ESP-1978-2025", "FRA-1962-2025"),
    nourish = c("Adequate", "Adequate")
  )

  res <- env$compare_grassland_split(
    surplus = surplus,
    critical_ara = .cmp_crit_ara(),
    critical_all = .gs_critical("all"),
    grassland = .gs_grassland(),
    year = 2015L,
    ag_land = .cmp_ag_land(2015L),
    nourishment = nourishment
  )

  testthat::expect_false(is.null(res$sjos))
  testthat::expect_gt(
    res$overshoot_delta$split_valid_input_fraction,
    res$overshoot_delta$none_valid_input_fraction
  )
  cs <- res$sjos$class_summary
  testthat::expect_identical(cs$n_both_boundary_side, 2L)
  testthat::expect_identical(cs$n_boundary_side_changed, 1L)
  testthat::expect_identical(cs$n_both_sjos_class, 2L)
  testthat::expect_identical(cs$n_sjos_class_changed, 1L)
  testthat::expect_identical(
    res$sjos$changed_countries$polity_code,
    "FRA-1962-2025"
  )
  testthat::expect_identical(
    res$sjos$changed_countries$none_sjos_class,
    "Within_boundary Adequate"
  )
  testthat::expect_identical(
    res$sjos$changed_countries$split_sjos_class,
    "Exceedance Adequate"
  )

  md <- env$format_split_report_md(res)
  testthat::expect_true(grepl("Year 2015", md, fixed = TRUE))
  testthat::expect_true(grepl("ESP-1978-2025", md, fixed = TRUE))
  testthat::expect_true(grepl("PASS", md, fixed = TRUE))
  testthat::expect_true(grepl("Scope pressure bases", md, fixed = TRUE))
  testthat::expect_true(grepl("Within_boundary Adequate", md, fixed = TRUE))
  testthat::expect_true(grepl("Exceedance Adequate", md, fixed = TRUE))
  testthat::expect_true(grepl("Valid input frac.", md, fixed = TRUE))
})

testthat::test_that("invariant checks fail loudly on perturbed cell outputs", {
  env <- .load_split_cmp_env()
  none <- env$.run_one_exceedance(
    surplus = .cmp_pol_surplus(2015L),
    critical = .gs_critical("all"),
    land_use = "all",
    grassland_split = "none",
    grassland = NULL,
    year = 2015L,
    threshold = "mi",
    negative_critical = "clamp",
    metric = "surplus"
  )
  split <- env$.run_one_exceedance(
    surplus = .cmp_pol_surplus(2015L),
    critical = .gs_critical("all"),
    land_use = "all",
    grassland_split = "image_density",
    grassland = .gs_grassland(),
    year = 2015L,
    threshold = "mi",
    negative_critical = "clamp",
    metric = "surplus"
  )

  # Break pressure conservation by adding 5 t N to one managed cell.
  bad_p <- split$cells
  bad_p$managed_actual_n_t[1L] <- bad_p$managed_actual_n_t[1L] + 5
  p_chk <- env$.check_pressure_conservation(bad_p, none$cells)
  testthat::expect_false(p_chk$passed)
  testthat::expect_equal(p_chk$max_abs_diff_t, 5)

  # Drop a pressure cell from split -> detected as n_only_none == 1L.
  drop_chk <- env$.check_pressure_conservation(split$cells[-1L, ], none$cells)
  testthat::expect_false(drop_chk$passed)
  testthat::expect_identical(drop_chk$n_only_none, 1L)

  # A 0.001 kg/ha (1-ULP .asc) rounding diff on a single-use cell still passes.
  ulp_a <- split$cells
  idx_g <- which(ulp_a$cell_id == .gs_cell_id("G"))
  ulp_a$managed_critical_kgn_ha[idx_g] <- ulp_a$managed_critical_kgn_ha[idx_g] +
    0.001
  ulp_a$managed_critical_n_t[idx_g] <- ulp_a$managed_critical_n_t[idx_g] +
    0.0001
  ulp_chk <- env$.check_allowance_unaffected(
    ulp_a,
    none$cells,
    .gs_classes(),
    2015L
  )
  testthat::expect_true(ulp_chk$passed)

  # Perturb an unaffected single-use cell beyond 1 ULP -> fails.
  bad_a <- split$cells
  bad_a$managed_critical_n_t[idx_g] <- bad_a$managed_critical_n_t[idx_g] + 1
  bad_a$managed_critical_kgn_ha[idx_g] <- bad_a$managed_critical_kgn_ha[idx_g] +
    10
  a_chk <- env$.check_allowance_unaffected(
    bad_a,
    none$cells,
    .gs_classes(),
    2015L
  )
  testthat::expect_false(a_chk$passed)
})

testthat::test_that("input readers and CLI argument parser validate edge cases", {
  env <- .load_split_cmp_env()
  dir <- withr::local_tempdir()
  rds_path <- file.path(dir, "nbd_2015.rds")
  saveRDS(list(surplus = .cmp_pol_surplus(2015L)), rds_path)

  from_file <- env$.read_surplus_input(rds_path)
  testthat::expect_identical(from_file$year, 2015L)
  testthat::expect_identical(nrow(from_file$surplus), 13L)

  from_dir <- env$.read_surplus_input(dir, year = 2015L)
  testthat::expect_identical(from_dir$year, 2015L)

  bare_path <- file.path(dir, "bare.rds")
  saveRDS(.cmp_pol_surplus(2015L), bare_path)
  from_bare <- env$.read_surplus_input(bare_path)
  testthat::expect_identical(from_bare$year, 2015L)

  testthat::expect_error(
    env$.read_surplus_input(file.path(dir, "missing.rds")),
    "does not exist"
  )
  bad_ext <- file.path(dir, "bad.csv")
  writeLines("a,b", bad_ext)
  testthat::expect_error(
    env$.read_surplus_input(bad_ext),
    "Unsupported input format"
  )

  parsed <- env$.parse_split_cli_args(c(
    "--input=/tmp/a.rds",
    "--year=2010",
    "--threshold=mi",
    "--negative-critical=clamp",
    "--top-n=5",
    "--with-country-diag",
    "--with-sjos",
    "--nourishment=/tmp/n.rds",
    "--out-md=/tmp/out.md",
    "--out-rds=/tmp/out.rds"
  ))
  testthat::expect_identical(parsed$year, 2010L)
  testthat::expect_identical(parsed$top_n, 5L)
  testthat::expect_true(parsed$with_country_diag)
  testthat::expect_true(parsed$with_sjos)
  testthat::expect_identical(parsed$nourishment, "/tmp/n.rds")

  nour_path <- file.path(dir, "nourish.rds")
  saveRDS(
    tibble::tibble(
      year = c(2015L, 2010L),
      polity_code = c("ESP-1978-2025", "ESP-1978-2025"),
      nourish = c("Adequate", "Under")
    ),
    nour_path
  )
  nour_in <- env$.read_nourishment_input(nour_path, 2015L)
  testthat::expect_identical(nrow(nour_in), 1L)
  testthat::expect_identical(nour_in$nourish, "Adequate")
  testthat::expect_error(
    env$.read_nourishment_input(file.path(dir, "nope.rds"), 2015L),
    "does not exist"
  )

  testthat::expect_error(env$.parse_split_cli_args(character()), "--input")
  testthat::expect_error(
    env$.parse_split_cli_args(c("--input=a.rds", "--bogus=1")),
    "Unknown option"
  )
})
