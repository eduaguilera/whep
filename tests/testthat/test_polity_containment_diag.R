# Offline tests for diagnose_containment_overlap() and
# build_cell_polity(containment_overlap = "carve_children") (Refs #1916).

.pcd_test_cell <- function(
  lon,
  lat,
  polity,
  start,
  end,
  land,
  terr = land,
  cell = 100,
  role = "partition"
) {
  tibble::tibble(
    lon = lon,
    lat = lat,
    polity_code = polity,
    start_year = as.integer(start),
    end_year = as.integer(end),
    cell_area_ha = cell,
    polity_area_ha = terr,
    land_area_ha = land,
    support_role = role
  )
}

.pcd_chn_hkg_mac_support <- function() {
  dplyr::bind_rows(
    # Pure mainland China cell (untouched by carving)
    .pcd_test_cell(116.25, 39.75, "CHN-1950-2025", 1950, 2025, 100),
    # Shared cell 1: CHN (80) contains HKG (20) and MAC (5) -> CHN carved to 55
    .pcd_test_cell(113.75, 22.25, "CHN-1950-2025", 1950, 2025, 80, terr = 80),
    .pcd_test_cell(113.75, 22.25, "HKG-1898-2025", 1898, 2025, 20, terr = 20),
    .pcd_test_cell(113.75, 22.25, "MAC-1800-2025", 1800, 2025, 5, terr = 5),
    # Shared cell 2: child exceeds parent (HKG 75 > CHN 65) -> CHN drops to 0
    .pcd_test_cell(114.25, 22.25, "CHN-1950-2025", 1950, 2025, 65, terr = 65),
    .pcd_test_cell(114.25, 22.25, "HKG-1898-2025", 1898, 2025, 75, terr = 75),
    # Border cell with disjoint neighbor (VNM 30, CHN 70 containing HKG 15)
    .pcd_test_cell(114.25, 22.75, "VNM-1975-2025", 1975, 2025, 30, terr = 30),
    .pcd_test_cell(114.25, 22.75, "CHN-1950-2025", 1950, 2025, 70, terr = 70),
    .pcd_test_cell(114.25, 22.75, "HKG-1898-2025", 1898, 2025, 15, terr = 15)
  )
}

testthat::test_that("diagnose_containment_overlap reproduces CHN > HKG/MAC onset (#1916)", {
  testthat::skip_if_not_installed("pointblank")
  pols <- c("CHN-1950-2025", "HKG-1898-2025", "MAC-1800-2025")

  # 1996 precedes both 1997 (HKG) and 1999 (MAC) handovers -> zero collisions
  d1996 <- whep::diagnose_containment_overlap(pols, years = 1996L)
  testthat::expect_identical(nrow(d1996), 0L)
  testthat::expect_identical(
    names(d1996),
    c(
      "year",
      "parent_polity_code",
      "child_polity_code",
      "edge_start_year",
      "edge_end_year"
    )
  )

  # 1996:2000 -> 0 in 1996, HKG only in 1997-1998, HKG + MAC in 1999-2000
  d_span <- whep::diagnose_containment_overlap(pols, years = 1996:2000)
  pointblank::expect_col_vals_not_null(
    d_span,
    c(
      "year",
      "parent_polity_code",
      "child_polity_code",
      "edge_start_year",
      "edge_end_year"
    )
  )
  testthat::expect_false(1996L %in% d_span$year)
  testthat::expect_identical(
    d_span$child_polity_code[d_span$year == 1997L],
    "HKG-1898-2025"
  )
  testthat::expect_identical(
    d_span$edge_start_year[d_span$year == 1997L],
    1997L
  )
  testthat::expect_identical(
    d_span$child_polity_code[d_span$year == 1998L],
    "HKG-1898-2025"
  )
  testthat::expect_identical(
    d_span$child_polity_code[d_span$year == 1999L],
    c("HKG-1898-2025", "MAC-1800-2025")
  )
  testthat::expect_identical(
    d_span$edge_start_year[d_span$year == 1999L],
    c(1997L, 1999L)
  )
  testthat::expect_true(all(d_span$parent_polity_code == "CHN-1950-2025"))
  testthat::expect_true(all(d_span$edge_end_year == 2025L))
  testthat::expect_identical(nrow(d_span), 6L)
})

testthat::test_that("diagnose_containment_overlap handles year-varying inputs and transitive chains", {
  # Year-varying data frame with `polity_code` (years = NULL scans all years)
  df_pol <- tibble::tribble(
    ~year, ~polity_code,
    1996L, "CHN-1950-2025",
    1996L, "HKG-1898-2025",
    1997L, "CHN-1950-2025",
    1997L, "HKG-1898-2025",
    1999L, "CHN-1950-2025",
    1999L, "MAC-1800-2025"
  )
  res_df <- whep::diagnose_containment_overlap(df_pol)
  testthat::expect_identical(res_df$year, c(1997L, 1999L))
  testthat::expect_identical(
    res_df$child_polity_code,
    c("HKG-1898-2025", "MAC-1800-2025")
  )

  # Subsetting `years` on a data frame
  res_sub <- whep::diagnose_containment_overlap(df_pol, years = 1999L)
  testthat::expect_identical(res_sub$year, 1999L)
  testthat::expect_identical(res_sub$child_polity_code, "MAC-1800-2025")

  # Data frame carrying `reporting_polity_code`
  df_rep <- dplyr::rename(df_pol, reporting_polity_code = "polity_code")
  testthat::expect_identical(
    whep::diagnose_containment_overlap(df_rep),
    res_df
  )

  # Year-named list of character vectors
  lst <- list(
    "1996" = c("CHN-1950-2025", "HKG-1898-2025"),
    "1997" = c("CHN-1950-2025", "HKG-1898-2025"),
    "1999" = c("CHN-1950-2025", "MAC-1800-2025")
  )
  testthat::expect_identical(
    whep::diagnose_containment_overlap(lst),
    res_df
  )

  # Transitive 2-hop containment chain computes exact intersected window
  synth_edges <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "MID-1950",   "TOP-1900",            1950L,     2020L,
    "LOW-1970",   "MID-1950",            1970L,     2010L
  )
  res_tr <- whep::diagnose_containment_overlap(
    c("TOP-1900", "LOW-1970"),
    years = c(1969L, 1970L, 2009L, 2010L),
    containment = synth_edges
  )
  testthat::expect_identical(res_tr$year, c(1970L, 2009L))
  testthat::expect_identical(
    res_tr$parent_polity_code,
    c("TOP-1900", "TOP-1900")
  )
  testthat::expect_identical(
    res_tr$child_polity_code,
    c("LOW-1970", "LOW-1970")
  )
  testthat::expect_identical(res_tr$edge_start_year, c(1970L, 1970L))
  testthat::expect_identical(res_tr$edge_end_year, c(2010L, 2010L))

  # Real 2-hop transitive containment in whep::polity_containment
  res_chl <- whep::diagnose_containment_overlap(
    c("CHL-1902-2025", "CHL-BI-1976-2025"),
    years = 2000L
  )
  testthat::expect_identical(nrow(res_chl), 1L)
  testthat::expect_identical(res_chl$parent_polity_code, "CHL-1902-2025")
  testthat::expect_identical(res_chl$child_polity_code, "CHL-BI-1976-2025")
})

testthat::test_that("diagnose_containment_overlap computes exact geodesic overlaps", {
  testthat::skip_if_not_installed("sf")

  # Synthetic WGS84 rectangles: parent [0,2]x[0,1], child [1,3]x[0,1] -> ~50%
  poly_p <- sf::st_polygon(list(rbind(
    c(0, 0),
    c(2, 0),
    c(2, 1),
    c(0, 1),
    c(0, 0)
  )))
  poly_c <- sf::st_polygon(list(rbind(
    c(1, 0),
    c(3, 0),
    c(3, 1),
    c(1, 1),
    c(1, 0)
  )))
  sf_synth <- sf::st_sf(
    polity_code = c("PAR-1900", "CHD-1950"),
    geometry = sf::st_sfc(poly_p, poly_c, crs = 4326L)
  )
  edges <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "CHD-1950",   "PAR-1900",            1950L,     2025L,
    "MISS-1950",  "PAR-1900",            1950L,     2025L
  )
  res <- whep::diagnose_containment_overlap(
    c("PAR-1900", "CHD-1950", "MISS-1950"),
    years = 2000L,
    containment = edges,
    polities = sf_synth
  )
  row_hit <- res[res$child_polity_code == "CHD-1950", ]
  testthat::expect_gt(row_hit$overlap_km2, 0)
  testthat::expect_gt(row_hit$child_km2, 0)
  testthat::expect_gt(row_hit$parent_km2, 0)
  testthat::expect_equal(row_hit$overlap_share_of_child, 0.5, tolerance = 1e-3)

  # Missing child geometry yields NA without crashing
  row_miss <- res[res$child_polity_code == "MISS-1950", ]
  testthat::expect_true(is.na(row_miss$child_km2))
  testthat::expect_true(is.na(row_miss$overlap_km2))
  testthat::expect_true(is.na(row_miss$overlap_share_of_child))
  testthat::expect_gt(row_miss$parent_km2, 0)

  # Zero-collision year with `polities` still returns all 9 typed columns
  res_empty <- whep::diagnose_containment_overlap(
    c("PAR-1900", "CHD-1950"),
    years = 1940L,
    containment = edges,
    polities = sf_synth
  )
  testthat::expect_identical(nrow(res_empty), 0L)
  testthat::expect_identical(
    names(res_empty),
    c(
      "year",
      "parent_polity_code",
      "child_polity_code",
      "edge_start_year",
      "edge_end_year",
      "overlap_km2",
      "child_km2",
      "parent_km2",
      "overlap_share_of_child"
    )
  )

  # Real whep::polities subset for CHN > HKG/MAC
  sub_pol <- whep::get_polity_geometries(c(
    "CHN-1950-2025",
    "HKG-1898-2025",
    "MAC-1800-2025"
  ))
  res_real <- whep::diagnose_containment_overlap(
    c("CHN-1950-2025", "HKG-1898-2025", "MAC-1800-2025"),
    years = 2015L,
    polities = sub_pol
  )
  testthat::expect_identical(nrow(res_real), 2L)
  hkg_row <- res_real[res_real$child_polity_code == "HKG-1898-2025", ]
  mac_row <- res_real[res_real$child_polity_code == "MAC-1800-2025", ]
  testthat::expect_gt(hkg_row$overlap_share_of_child, 0.5)
  testthat::expect_lte(hkg_row$overlap_share_of_child, 1)
  testthat::expect_gt(mac_row$overlap_share_of_child, 0.1)
  testthat::expect_lte(mac_row$overlap_share_of_child, 1)
})

testthat::test_that("build_cell_polity keeps default abort and carves children when opted in", {
  sup <- .pcd_chn_hkg_mac_support()
  pols <- c("CHN-1950-2025", "HKG-1898-2025", "MAC-1800-2025", "VNM-1975-2025")
  tracker <- new.env(parent = emptyenv())
  tracker$calls <- 0L
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) {
      tracker$calls <- tracker$calls + 1L
      sup
    },
    .package = "whep"
  )

  # Default containment_overlap = "abort" aborts with whep_error_containment_overlap
  testthat::expect_error(
    whep::build_cell_polity(year = 2015L, reporting_areas = pols),
    class = "whep_error_containment_overlap"
  )

  # Default in 1996 (before HKG/MAC handovers) succeeds bit-for-bit unchanged
  out_1996_def <- suppressMessages(whep::build_cell_polity(
    year = 1996L,
    reporting_areas = pols
  ))
  testthat::expect_false("method_containment_overlap" %in% names(out_1996_def))
  testthat::expect_null(attr(out_1996_def, "containment_carved"))

  # Opt-in carve_children in 1996 emits NO overlap warning and stamps provenance
  testthat::expect_no_warning(
    out_1996_carve <- suppressMessages(whep::build_cell_polity(
      year = 1996L,
      reporting_areas = pols,
      containment_overlap = "carve_children"
    ))
  )
  testthat::expect_identical(
    unique(out_1996_carve$method_containment_overlap),
    "carve_children"
  )
  testthat::expect_identical(
    nrow(attr(out_1996_carve, "containment_carved")),
    0L
  )

  # Opt-in carve_children in 2015 emits typed warning and carves mass-conserving shares
  testthat::expect_warning(
    out_2015 <- suppressMessages(whep::build_cell_polity(
      year = 2015L,
      reporting_areas = pols,
      containment_overlap = "carve_children"
    )),
    class = "whep_containment_overlap_carved"
  )
  testthat::expect_gt(tracker$calls, 0L)
  testthat::expect_identical(
    unique(out_2015$method_containment_overlap),
    "carve_children"
  )

  # Invariant: every cell total fraction <= 1.0 and every row > 0
  testthat::expect_true(all(out_2015$polity_frac > 0))
  per_cell <- dplyr::summarise(
    out_2015,
    total = sum(.data$polity_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_true(all(per_cell$total <= 1 + 1e-12))
  testthat::expect_equal(out_2015$polity_frac, out_2015$cell_area_frac)

  # Pure CHN cell untouched (frac = 1.0)
  c_pure <- out_2015[out_2015$lon == 116.25 & out_2015$lat == 39.75, ]
  testthat::expect_identical(c_pure$polity_code, "CHN-1950-2025")
  testthat::expect_equal(c_pure$polity_frac, 1)

  # Shared cell 1: CHN (80 - 20 - 5 = 55), HKG (20), MAC (5) over 80 ha land
  c1 <- out_2015[out_2015$lon == 113.75 & out_2015$lat == 22.25, ] |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    c1$polity_code,
    c("CHN-1950-2025", "HKG-1898-2025", "MAC-1800-2025")
  )
  testthat::expect_equal(c1$polity_frac, c(55, 20, 5) / 80, tolerance = 1e-12)

  # Shared cell 2: HKG (75) >= CHN (65) -> CHN carved to 0 (dropped), HKG = 1
  c2 <- out_2015[out_2015$lon == 114.25 & out_2015$lat == 22.25, ]
  testthat::expect_identical(c2$polity_code, "HKG-1898-2025")
  testthat::expect_equal(c2$polity_frac, 1)

  # Border cell: VNM keeps exact 0.30, HKG keeps 0.15, CHN carved 0.70 -> 0.55
  c3 <- out_2015[out_2015$lon == 114.25 & out_2015$lat == 22.75, ] |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    c3$polity_code,
    c("CHN-1950-2025", "HKG-1898-2025", "VNM-1975-2025")
  )
  testthat::expect_equal(c3$polity_frac, c(0.55, 0.15, 0.30), tolerance = 1e-12)

  # Carved summary attribute records exact cells and hectares carved per pair
  carved_attr <- attr(out_2015, "containment_carved")
  testthat::expect_identical(
    carved_attr$child_polity_code,
    c("HKG-1898-2025", "MAC-1800-2025")
  )
  testthat::expect_identical(carved_attr$cells, c(3L, 1L))
  testthat::expect_equal(
    carved_attr$carved_land_ha,
    c(20 + 65 + 15, 5),
    tolerance = 1e-12
  )
})

testthat::test_that("carve_children handles legacy area_code mode, overlap children, and 3-level DAGs", {
  sup <- .pcd_chn_hkg_mac_support()
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) sup,
    .package = "whep"
  )

  # Legacy numeric reporting_areas = c(41L, 96L, 128L, 237L) matches polity mode
  testthat::expect_warning(
    out_num <- suppressMessages(whep::build_cell_polity(
      year = 2015L,
      reporting_areas = c(41L, 96L, 128L, 237L),
      containment_overlap = "carve_children"
    )),
    class = "whep_containment_overlap_carved"
  )
  testthat::expect_identical(
    unique(out_num$method_containment_overlap),
    "carve_children"
  )
  c1_num <- out_num[out_num$lon == 113.75 & out_num$lat == 22.25, ] |>
    dplyr::arrange(.data$area_code)
  testthat::expect_identical(c1_num$area_code, c(41L, 96L, 128L))
  testthat::expect_equal(
    c1_num$polity_frac,
    c(55, 20, 5) / 80,
    tolerance = 1e-12
  )

  # Overlap-layer child (MYS-1963-1965 partition + SGP-1963-1965 overlap)
  mys_sup <- dplyr::bind_rows(
    .pcd_test_cell(102.25, 3.25, "MYS-1963-1965", 1963, 1965, 100),
    .pcd_test_cell(103.75, 1.25, "MYS-1963-1965", 1963, 1965, 60),
    .pcd_test_cell(
      103.75,
      1.25,
      "SGP-1963-1965",
      1963,
      1965,
      25,
      role = "overlap"
    )
  )
  testthat::expect_warning(
    out_mys <- suppressMessages(whep:::.cell_polity_support_polity(
      mys_sup,
      1963L,
      reporting_polities = c("MYS-1963-1965", "SGP-1963-1965"),
      containment_overlap = "carve_children"
    )),
    class = "whep_containment_overlap_carved"
  )
  sgp_cell <- out_mys[out_mys$lon == 103.75 & out_mys$lat == 1.25, ] |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_identical(
    sgp_cell$polity_code,
    c("MYS-1963-1965", "SGP-1963-1965")
  )
  testthat::expect_equal(
    sgp_cell$polity_frac,
    c(35, 25) / 60,
    tolerance = 1e-12
  )

  # 3-level containment hierarchy A > B > C subtracts C once (transitive reduction)
  dag_edges <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "MID-1900",   "TOP-1900",            1900L,     2025L,
    "LOW-1900",   "MID-1900",            1900L,     2025L
  )
  dag_sup <- dplyr::bind_rows(
    .pcd_test_cell(10.25, 10.25, "TOP-1900", 1900, 2025, 100),
    .pcd_test_cell(10.25, 10.25, "MID-1900", 1900, 2025, 40),
    .pcd_test_cell(10.25, 10.25, "LOW-1900", 1900, 2025, 10)
  )
  testthat::local_mocked_bindings(
    .containment_edges = function() dag_edges,
    .package = "whep"
  )
  testthat::expect_warning(
    out_dag <- suppressMessages(whep:::.cell_polity_support_polity(
      dag_sup,
      2000L,
      reporting_polities = c("TOP-1900", "MID-1900", "LOW-1900"),
      containment_overlap = "carve_children"
    )),
    class = "whep_containment_overlap_carved"
  )
  out_dag <- dplyr::arrange(out_dag, .data$polity_code)
  testthat::expect_identical(
    out_dag$polity_code,
    c("LOW-1900", "MID-1900", "TOP-1900")
  )
  testthat::expect_equal(
    out_dag$polity_frac,
    c(0.10, 0.30, 0.60),
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(out_dag$polity_frac), 1, tolerance = 1e-12)
})

testthat::test_that("diagnose_containment_overlap and build_cell_polity handle empty inputs and typed aborts", {
  # Empty and disjoint inputs return typed 0-row tibbles
  empty_vec <- whep::diagnose_containment_overlap(character(), years = 2000L)
  testthat::expect_identical(nrow(empty_vec), 0L)
  empty_yrs <- whep::diagnose_containment_overlap(
    c("CHN-1950-2025", "HKG-1898-2025"),
    years = integer()
  )
  testthat::expect_identical(nrow(empty_yrs), 0L)
  disjoint <- whep::diagnose_containment_overlap(
    c("ESP-1800-2025", "FRA-1919-2025"),
    years = 2015L
  )
  testthat::expect_identical(nrow(disjoint), 0L)
  empty_edges <- whep::diagnose_containment_overlap(
    c("CHN-1950-2025", "HKG-1898-2025"),
    years = 2015L,
    containment = tibble::tibble(
      member_code = character(),
      container_code = character(),
      start_year = integer(),
      end_year = integer()
    )
  )
  testthat::expect_identical(nrow(empty_edges), 0L)

  # Typed error branches for diagnose_containment_overlap()
  testthat::expect_error(
    whep::diagnose_containment_overlap(c("CHN-1950-2025"), years = NULL),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(c("CHN-1950-2025"), years = 2015.5),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(123L, years = 2015L),
    class = "whep_containment_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(tibble::tibble(x = 1L)),
    class = "whep_containment_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(list("not_a_year" = "CHN-1950-2025")),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      c("CHN-1950-2025"),
      years = 2015L,
      containment = tibble::tibble(member_code = "a")
    ),
    class = "whep_containment_diag_edges"
  )

  # Guarded sf check and non-sf polities abort
  testthat::local_mocked_bindings(
    .sf_namespace_available = function() FALSE,
    .package = "whep"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      c("CHN-1950-2025", "HKG-1898-2025"),
      years = 2015L,
      polities = tibble::tibble(polity_code = "CHN-1950-2025")
    ),
    class = "whep_sf_required"
  )
  testthat::local_mocked_bindings(
    .sf_namespace_available = function() TRUE,
    .package = "whep"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      c("CHN-1950-2025", "HKG-1898-2025"),
      years = 2015L,
      polities = tibble::tibble(polity_code = "CHN-1950-2025")
    ),
    class = "whep_containment_diag_polities"
  )

  # build_cell_polity() year-invariant mode refuses containment_overlap != abort
  testthat::expect_error(
    whep::build_cell_polity(containment_overlap = "carve_children"),
    class = "whep_cell_polity_containment_mode"
  )
  testthat::expect_error(
    whep::build_cell_polity(
      year = 2015L,
      reporting_areas = "CHN-1950-2025",
      containment_overlap = "invalid_option"
    )
  )
})

testthat::test_that("diagnose_containment_overlap preserves restricted provenance and matches static vs df paths", {
  pols <- c("CHN-1950-2025", "HKG-1898-2025", "MAC-1800-2025")
  yrs <- 1996L:2001L
  df <- tibble::as_tibble(expand.grid(
    polity_code = pols,
    year = yrs,
    stringsAsFactors = FALSE
  ))
  df_r <- df
  df_r$data_access <- "restricted"
  df_r <- whep::whep_carry_access(df_r)
  df_r$data_access <- NULL

  res_static <- whep::diagnose_containment_overlap(pols, years = yrs)
  res_df_pub <- whep::diagnose_containment_overlap(df)
  res_df <- whep::diagnose_containment_overlap(df_r)

  testthat::expect_identical(res_static, res_df_pub)
  testthat::expect_identical(whep::whep_data_access(res_df), "restricted")
  testthat::expect_identical(nrow(res_df), nrow(res_static))
  testthat::expect_null(attr(res_static, ".internal.selfref"))
  testthat::expect_null(attr(res_df, ".internal.selfref"))
})
