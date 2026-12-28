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

testthat::test_that("diagnose_containment_overlap covers list/df/containment/years normalization and aborts", {
  # Empty list with NULL and explicit years
  testthat::expect_identical(
    nrow(whep::diagnose_containment_overlap(list())),
    0L
  )
  testthat::expect_identical(
    nrow(whep::diagnose_containment_overlap(list(), years = 2000L)),
    0L
  )

  # List with duplicate year names merges polities; unmentioned year is empty
  dup_lst <- list(
    "1999" = "CHN-1950-2025",
    "1999" = c("HKG-1898-2025", " ", NA_character_)
  )
  res_dup <- whep::diagnose_containment_overlap(
    dup_lst,
    years = c(2005L, 1999L)
  )
  testthat::expect_identical(res_dup$year, 1999L)
  testthat::expect_identical(res_dup$child_polity_code, "HKG-1898-2025")

  # Unnamed / blank-named / non-character list entries abort cleanly
  testthat::expect_error(
    whep::diagnose_containment_overlap(list("CHN-1950-2025")),
    class = "whep_containment_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(list(" " = "CHN-1950-2025")),
    class = "whep_containment_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(list("1999" = 123L)),
    class = "whep_containment_diag_input"
  )

  # Data frame with 0 rows, NA years, whitespace codes, and non-matching years
  zero_df <- tibble::tibble(year = integer(), polity_code = character())
  testthat::expect_identical(
    nrow(whep::diagnose_containment_overlap(zero_df)),
    0L
  )
  messy_df <- tibble::tribble(
    ~year,       ~polity_code,
    NA_integer_, "CHN-1950-2025",
    1999L,       "CHN-1950-2025",
    1999L,       "HKG-1898-2025",
    1999L,       "   ",
    1999L,       "",
    1999L,       NA_character_
  )
  res_messy <- whep::diagnose_containment_overlap(messy_df)
  testthat::expect_identical(res_messy$year, 1999L)
  testthat::expect_identical(res_messy$child_polity_code, "HKG-1898-2025")
  testthat::expect_identical(
    nrow(whep::diagnose_containment_overlap(messy_df, years = 1990L)),
    0L
  )

  # Malformed df years and polity_code abort with typed classes
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      tibble::tibble(year = "2000", polity_code = "CHN-1950-2025")
    ),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      tibble::tibble(year = 2000.5, polity_code = "CHN-1950-2025")
    ),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      tibble::tibble(year = Inf, polity_code = "CHN-1950-2025")
    ),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      tibble::tibble(year = 2000L, polity_code = 41L)
    ),
    class = "whep_containment_diag_input"
  )

  # Years validation (NA, Inf, non-numeric) and unsorted/duplicate dedup
  testthat::expect_error(
    whep::diagnose_containment_overlap("CHN-1950-2025", years = NA_real_),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap("CHN-1950-2025", years = Inf),
    class = "whep_containment_diag_years"
  )
  testthat::expect_error(
    whep::diagnose_containment_overlap("CHN-1950-2025", years = "2000"),
    class = "whep_containment_diag_years"
  )
  res_dedup <- whep::diagnose_containment_overlap(
    c("CHN-1950-2025", "HKG-1898-2025"),
    years = c(2000L, 1997L, 2000L)
  )
  testthat::expect_identical(res_dedup$year, c(1997L, 2000L))

  # Containment validation: non-df aborts; NA rows dropped; factors coerced
  testthat::expect_error(
    whep::diagnose_containment_overlap(
      "CHN-1950-2025",
      years = 2000L,
      containment = list()
    ),
    class = "whep_containment_diag_edges"
  )
  fac_edges <- tibble::tibble(
    member_code = factor(c("CHD", NA_character_)),
    container_code = factor(c("PAR", "PAR")),
    start_year = c(1950, 1950),
    end_year = c(2025, 2025)
  )
  res_fac <- whep::diagnose_containment_overlap(
    c("PAR", "CHD"),
    years = 2000L,
    containment = fac_edges
  )
  testthat::expect_identical(nrow(res_fac), 1L)
  testthat::expect_identical(res_fac$edge_start_year, 1950L)
  testthat::expect_identical(res_fac$edge_end_year, 2025L)
})

testthat::test_that("containment graph BFS handles diamonds, parallel edges, direct precedence, cycles, and matches per-year scan", {
  # Diamond paths: A -> B1 -> C ([1960, 2010)) and A -> B2 -> C ([1950, 2000))
  # merge to hull [1950, 2010).
  diamond <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "B1",         "A",             1960L,       2015L,
    "C",          "B1",            1955L,       2010L,
    "B2",         "A",             1950L,       2005L,
    "C",          "B2",            1945L,       2000L
  )
  res_dia <- whep::diagnose_containment_overlap(
    c("A", "C"),
    years = 1990L,
    containment = diamond
  )
  testthat::expect_identical(nrow(res_dia), 1L)
  testthat::expect_identical(res_dia$edge_start_year, 1950L)
  testthat::expect_identical(res_dia$edge_end_year, 2010L)

  # Parallel direct edges merge to [min(start), max(end)).
  parallel <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "B",          "A",             1960L,       2005L,
    "B",          "A",             1950L,       2020L
  )
  res_par <- whep::diagnose_containment_overlap(
    c("A", "B"),
    years = 2000L,
    containment = parallel
  )
  testthat::expect_identical(res_par$edge_start_year, 1950L)
  testthat::expect_identical(res_par$edge_end_year, 2020L)

  # Direct edge window takes precedence over wider indirect path.
  dir_vs_ind <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "C",          "A",             1980L,       2005L,
    "B",          "A",             1950L,       2025L,
    "C",          "B",             1950L,       2025L
  )
  res_dir <- whep::diagnose_containment_overlap(
    c("A", "C"),
    years = 2000L,
    containment = dir_vs_ind
  )
  testthat::expect_identical(res_dir$edge_start_year, 1980L)
  testthat::expect_identical(res_dir$edge_end_year, 2005L)

  # Cycles and self-loops terminate cleanly without self-collisions.
  cyclic <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "A",          "A",             1950L,       2025L,
    "B",          "A",             1950L,       2025L,
    "C",          "B",             1960L,       2020L,
    "B",          "C",             1970L,       2010L
  )
  res_cyc <- whep::diagnose_containment_overlap(
    c("A", "B", "C"),
    years = 2000L,
    containment = cyclic
  )
  testthat::expect_false(any(
    res_cyc$parent_polity_code == res_cyc$child_polity_code
  ))
  testthat::expect_identical(nrow(res_cyc), 4L)

  # Epoch-batched scan matches single-year .pcd_scan_year() identically across
  # varying active sets and multiple breakpoint epochs.
  var_df <- tibble::tribble(
    ~year, ~polity_code,
    1995L, "CHN-1950-2025",
    1995L, "HKG-1898-2025",
    1997L, "CHN-1950-2025",
    1997L, "HKG-1898-2025",
    1997L, "MAC-1800-2025",
    1998L, "CHN-1950-2025",
    1999L, "CHN-1950-2025",
    1999L, "HKG-1898-2025",
    1999L, "MAC-1800-2025",
    2000L, "CHN-1950-2025",
    2000L, "MAC-1800-2025"
  )
  batched <- whep::diagnose_containment_overlap(var_df)
  edges_std <- whep:::.pcd_check_containment(whep::polity_containment)
  per_yr <- purrr::map(sort(unique(var_df$year)), \(y) {
    act <- var_df$polity_code[var_df$year == y]
    whep:::.pcd_scan_year(act, y, edges_std)
  }) |>
    purrr::list_rbind() |>
    dplyr::arrange(
      .data$year,
      .data$parent_polity_code,
      .data$child_polity_code
    )
  testthat::expect_identical(batched, per_yr)
})

testthat::test_that("diagnose_containment_overlap covers projected CRS, planar sf, multi-row unions, disjoint/empty geometries, and restricted provenance", {
  testthat::skip_if_not_installed("sf")

  poly_p1 <- sf::st_polygon(list(rbind(
    c(0, 0),
    c(2, 0),
    c(2, 1),
    c(0, 1),
    c(0, 0)
  )))
  poly_p2 <- sf::st_polygon(list(rbind(
    c(2, 0),
    c(3, 0),
    c(3, 1),
    c(2, 1),
    c(2, 0)
  )))
  poly_c <- sf::st_polygon(list(rbind(
    c(1, 0),
    c(3, 0),
    c(3, 1),
    c(1, 1),
    c(1, 0)
  )))
  poly_disj <- sf::st_polygon(list(rbind(
    c(10, 10),
    c(11, 10),
    c(11, 11),
    c(10, 11),
    c(10, 10)
  )))
  poly_emp <- sf::st_polygon()

  edges <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "CHD",        "PAR",           1950L,       2025L,
    "DISJ",       "PAR",           1950L,       2025L,
    "EMP",        "PAR",           1950L,       2025L,
    "CHD",        "EMP",           1950L,       2025L,
    "EMP2",       "EMP",           1950L,       2025L
  )
  pol_codes <- c("PAR", "CHD", "DISJ", "EMP", "EMP2")

  # Projected CRS (EPSG:3857) with multi-row parent (PAR = p1 U p2 covers 100%
  # of CHD), disjoint child, missing/empty geometries, and multi-year cache.
  sf_wgs <- sf::st_sf(
    polity_code = c("PAR", "PAR", "CHD", "DISJ", "EMP"),
    geometry = sf::st_sfc(
      poly_p1,
      poly_p2,
      poly_c,
      poly_disj,
      poly_emp,
      crs = 4326L
    )
  )
  sf_proj <- sf::st_transform(sf_wgs, 3857L)
  res_proj <- whep::diagnose_containment_overlap(
    pol_codes,
    years = c(2000L, 2001L),
    containment = edges,
    polities = sf_proj
  )
  p2000 <- res_proj[res_proj$year == 2000L, ]
  p2001 <- res_proj[res_proj$year == 2001L, ]
  testthat::expect_identical(p2000$overlap_km2, p2001$overlap_km2)

  hit_chd <- p2000[
    p2000$parent_polity_code == "PAR" & p2000$child_polity_code == "CHD",
  ]
  testthat::expect_equal(hit_chd$overlap_share_of_child, 1, tolerance = 1e-3)
  testthat::expect_gt(hit_chd$parent_km2, hit_chd$child_km2)

  hit_disj <- p2000[
    p2000$parent_polity_code == "PAR" & p2000$child_polity_code == "DISJ",
  ]
  testthat::expect_equal(hit_disj$overlap_km2, 0, tolerance = 1e-9)
  testthat::expect_equal(hit_disj$overlap_share_of_child, 0, tolerance = 1e-9)

  # Empty parent geometry (EMP > CHD): parent_km2 NA, child_km2 > 0, overlap NA
  hit_emp_p <- p2000[
    p2000$parent_polity_code == "EMP" & p2000$child_polity_code == "CHD",
  ]
  testthat::expect_true(is.na(hit_emp_p$parent_km2))
  testthat::expect_gt(hit_emp_p$child_km2, 0)
  testthat::expect_true(is.na(hit_emp_p$overlap_km2))

  # Both missing/empty (EMP > EMP2): all four geometry metrics NA
  hit_both <- p2000[
    p2000$parent_polity_code == "EMP" & p2000$child_polity_code == "EMP2",
  ]
  testthat::expect_true(all(is.na(c(
    hit_both$overlap_km2,
    hit_both$child_km2,
    hit_both$parent_km2,
    hit_both$overlap_share_of_child
  ))))

  # CRS-less sf object exercises planar .pcd_pair_sf() fallback.
  sf_nocrs <- sf::st_sf(
    polity_code = c("PAR", "PAR", "CHD", "DISJ", "EMP"),
    geometry = sf::st_sfc(poly_p1, poly_p2, poly_c, poly_disj, poly_emp)
  )
  res_sf <- whep::diagnose_containment_overlap(
    pol_codes,
    years = 2000L,
    containment = edges,
    polities = sf_nocrs
  )
  sf_chd <- res_sf[
    res_sf$parent_polity_code == "PAR" & res_sf$child_polity_code == "CHD",
  ]
  testthat::expect_equal(sf_chd$overlap_share_of_child, 1, tolerance = 1e-6)
  sf_disj <- res_sf[
    res_sf$parent_polity_code == "PAR" & res_sf$child_polity_code == "DISJ",
  ]
  testthat::expect_equal(sf_disj$overlap_km2, 0, tolerance = 1e-9)

  # Restricted provenance propagates from containment and from polities.
  tag_r <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  edges_r <- whep::whep_carry_access(edges, tag_r)
  res_cr <- whep::diagnose_containment_overlap(
    c("PAR", "CHD"),
    years = 2000L,
    containment = edges_r
  )
  testthat::expect_identical(whep::whep_data_access(res_cr), "restricted")

  sf_r <- whep::whep_carry_access(sf_wgs, tag_r)
  res_pr <- whep::diagnose_containment_overlap(
    c("PAR", "CHD"),
    years = 2000L,
    containment = edges,
    polities = sf_r
  )
  testthat::expect_identical(whep::whep_data_access(res_pr), "restricted")
})

testthat::test_that(".pcd_carve_cell_rows, transitive reduction, and .pcd_warn_carved handle edge cases and conserve land", {
  ov_empty <- whep:::.pcd_overlaps_empty()
  rows_sample <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    10,   10,   "P",          70,            70,
    10,   10,   "C1",         15,            15
  )

  # 0-row rows or 0-row overlaps return untouched rows and n_cells == 0L.
  c_empty_r <- whep:::.pcd_carve_cell_rows(
    rows_sample[0L, ],
    tibble::tibble(parent_polity_code = "P", child_polity_code = "C1"),
    "polity_code",
    2000L
  )
  testthat::expect_identical(c_empty_r$n_cells, 0L)
  testthat::expect_identical(nrow(c_empty_r$summary), 0L)

  c_empty_o <- whep:::.pcd_carve_cell_rows(
    rows_sample,
    ov_empty,
    "polity_code",
    2000L
  )
  testthat::expect_identical(c_empty_o$n_cells, 0L)
  testthat::expect_identical(c_empty_o$rows, rows_sample)

  # Unrelated parent/child sharing a cell (P1 + C2 when pairs are P1>C1, P2>C2)
  unrel_rows <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    10,   10,   "P1",         60,            60,
    10,   10,   "C2",         40,            40
  )
  unrel_ov <- tibble::tribble(
    ~parent_polity_code, ~child_polity_code,
    "P1",                "C1",
    "P2",                "C2"
  )
  c_unrel <- whep:::.pcd_carve_cell_rows(
    unrel_rows,
    unrel_ov,
    "polity_code",
    2000L
  )
  testthat::expect_identical(c_unrel$n_cells, 0L)
  testthat::expect_identical(c_unrel$rows, unrel_rows)

  # Disjoint cells (parent and child never share a cell) -> no carving.
  disj_rows <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    10,   10,   "P",          100,           100,
    20,   20,   "C1",         40,            40
  )
  c_disj <- whep:::.pcd_carve_cell_rows(
    disj_rows,
    tibble::tibble(parent_polity_code = "P", child_polity_code = "C1"),
    "polity_code",
    2000L
  )
  testthat::expect_identical(c_disj$n_cells, 0L)
  testthat::expect_identical(c_disj$rows, disj_rows)

  # 4-polity shared cell (exercises cell_counts >= 4L signature branch) +
  # multi-row parent scaling + zero-land parent + conservation invariant.
  rich_rows <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    # Cell 1: 4 polities (P split across 2 rows = 50 + 20 = 70, C1 = 15, C2 = 10, N = 30)
    10,   10,   "P",          50,            50,
    10,   10,   "P",          20,            20,
    10,   10,   "C1",         15,            15,
    10,   10,   "C2",         10,            10,
    10,   10,   "N",          30,            30,
    # Cell 2: parent has 0 land_area_ha but 50 polity_area_ha; C1 has 30
    11,   11,   "P",          0,             50,
    11,   11,   "C1",         30,            30
  )
  rich_ov <- tibble::tribble(
    ~parent_polity_code, ~child_polity_code,
    "P",                 "C1",
    "P",                 "C2"
  )
  carved <- whep:::.pcd_carve_cell_rows(
    rich_rows,
    rich_ov,
    "polity_code",
    2000L
  )
  testthat::expect_identical(carved$n_cells, 2L)

  # Multi-row parent on cell 1 scales proportionally from (50, 20) to sum 45.
  p_c1 <- carved$rows[
    carved$rows$lon == 10 & carved$rows$polity_code == "P",
  ]
  testthat::expect_equal(p_c1$land_area_ha, c(50, 20) * (45 / 70))
  testthat::expect_equal(sum(p_c1$land_area_ha), 45)

  # Zero-land parent on cell 2 stays retained with carved polity_area_ha = 20.
  p_c2 <- carved$rows[
    carved$rows$lon == 11 & carved$rows$polity_code == "P",
  ]
  testthat::expect_identical(nrow(p_c2), 1L)
  testthat::expect_equal(p_c2$land_area_ha, 0)
  testthat::expect_equal(p_c2$polity_area_ha, 20)

  # Exact land conservation: sum(before) - sum(after) == sum(summary$carved_land_ha).
  testthat::expect_equal(
    sum(rich_rows$land_area_ha) - sum(carved$rows$land_area_ha),
    sum(carved$summary$carved_land_ha)
  )

  # Diamond transitive reduction drops only the transitive shortcut A > D.
  dia_pairs <- tibble::tribble(
    ~parent_polity_code, ~child_polity_code,
    "A",                 "B",
    "A",                 "C",
    "B",                 "D",
    "C",                 "D",
    "A",                 "D"
  )
  red <- whep:::.pcd_transitive_reduce(dia_pairs)
  testthat::expect_identical(nrow(red), 4L)
  testthat::expect_false(any(
    red$parent_polity_code == "A" & red$child_polity_code == "D"
  ))

  # .pcd_warn_carved is silent on empty overlaps and truncates display to 10.
  testthat::expect_no_warning(
    whep:::.pcd_warn_carved(ov_empty, whep:::.pcd_carved_empty(), 0L, 2000L)
  )
  many_ov <- tibble::tibble(
    year = 2000L,
    parent_polity_code = rep("P", 12L),
    child_polity_code = paste0("C", sprintf("%02d", seq_len(12L))),
    edge_start_year = 1950L,
    edge_end_year = 2025L
  )
  many_sum <- tibble::tibble(
    year = 2000L,
    parent_polity_code = rep("P", 12L),
    child_polity_code = many_ov$child_polity_code,
    cells = rep(1L, 12L),
    carved_land_ha = rep(5, 12L)
  )
  cond <- testthat::expect_warning(
    whep:::.pcd_warn_carved(many_ov, many_sum, 12L, 2000L),
    class = "whep_containment_overlap_carved"
  )
  testthat::expect_identical(nrow(cond$overlaps), 12L)
  testthat::expect_identical(nrow(cond$carved), 12L)
  testthat::expect_match(conditionMessage(cond), "C10")
  testthat::expect_no_match(conditionMessage(cond), "C11")
})

testthat::test_that(".pcd_carve_cell_rows handles NA land_area_ha and deduplicates duplicate overlap pairs", {
  ov_single <- tibble::tibble(
    parent_polity_code = "P",
    child_polity_code = "C1"
  )

  # Parent with NA land_area_ha and known polity_area_ha: does not crash,
  # preserves NA land_area_ha without dropping parent, carves polity_area_ha.
  rows_na_par <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    10,   10,   "P",          NA_real_,      80,
    10,   10,   "C1",         20,            20
  )
  res_par <- whep:::.pcd_carve_cell_rows(
    rows_na_par,
    ov_single,
    "polity_code",
    2000L
  )
  testthat::expect_identical(nrow(res_par$rows), 2L)
  p_row <- res_par$rows[res_par$rows$polity_code == "P", ]
  testthat::expect_true(is.na(p_row$land_area_ha))
  testthat::expect_equal(p_row$polity_area_ha, 60)
  testthat::expect_equal(res_par$summary$carved_land_ha, 0)

  # Parent with both land_area_ha and polity_area_ha NA: untouched, no crash.
  rows_na_both <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    10,   10,   "P",          NA_real_,      NA_real_,
    10,   10,   "C1",         20,            20
  )
  res_both <- whep:::.pcd_carve_cell_rows(
    rows_na_both,
    ov_single,
    "polity_code",
    2000L
  )
  testthat::expect_identical(res_both$rows, rows_na_both)
  testthat::expect_equal(res_both$summary$carved_land_ha, 0)

  # NA child land_area_ha alongside a valid sibling child: valid child still
  # carves parent cleanly and conservation holds on non-NA land.
  rows_na_child <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    10,   10,   "P",          80,            80,
    10,   10,   "C1",         NA_real_,      20,
    10,   10,   "C2",         15,            15
  )
  ov_two <- tibble::tribble(
    ~parent_polity_code, ~child_polity_code,
    "P",                 "C1",
    "P",                 "C2"
  )
  res_ch <- whep:::.pcd_carve_cell_rows(
    rows_na_child,
    ov_two,
    "polity_code",
    2000L
  )
  p_ch <- res_ch$rows[res_ch$rows$polity_code == "P", ]
  testthat::expect_equal(p_ch$land_area_ha, 65)
  testthat::expect_equal(p_ch$polity_area_ha, 45)
  testthat::expect_equal(
    res_ch$summary$carved_land_ha[res_ch$summary$child_polity_code == "C1"],
    0
  )
  testthat::expect_equal(
    res_ch$summary$carved_land_ha[res_ch$summary$child_polity_code == "C2"],
    15
  )
  testthat::expect_equal(
    sum(rows_na_child$land_area_ha, na.rm = TRUE) -
      sum(res_ch$rows$land_area_ha, na.rm = TRUE),
    sum(res_ch$summary$carved_land_ha)
  )

  # Duplicate (parent, child) pairs in overlaps must not double-subtract.
  rows_dup <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~land_area_ha, ~polity_area_ha,
    10,   10,   "P",          80,            80,
    10,   10,   "C1",         20,            20
  )
  ov_dup <- tibble::tribble(
    ~parent_polity_code, ~child_polity_code,
    "P",                 "C1",
    "P",                 "C1"
  )
  ref_one <- whep:::.pcd_carve_cell_rows(
    rows_dup,
    ov_single,
    "polity_code",
    2000L
  )
  res_dup <- whep:::.pcd_carve_cell_rows(
    rows_dup,
    ov_dup,
    "polity_code",
    2000L
  )
  testthat::expect_identical(res_dup, ref_one)
  testthat::expect_equal(
    res_dup$rows$land_area_ha[res_dup$rows$polity_code == "P"],
    60
  )
  testthat::expect_identical(res_dup$summary$cells, 1L)
  testthat::expect_equal(res_dup$summary$carved_land_ha, 20)
  testthat::expect_identical(nrow(whep:::.pcd_transitive_reduce(ov_dup)), 1L)
})

testthat::test_that("diagnose_containment_overlap rejects NaN and 32-bit overflow years", {
  edges <- whep::polity_containment
  for (bad_yr in c(NaN, 3e9, -3e9)) {
    testthat::expect_no_warning(testthat::expect_error(
      whep::diagnose_containment_overlap(
        tibble::tibble(year = bad_yr, polity_code = "ESP-1800-2025"),
        containment = edges
      ),
      class = "whep_containment_diag_years"
    ))
  }
  for (bad_yr in c(3e9, -3e9)) {
    testthat::expect_no_warning(testthat::expect_error(
      whep::diagnose_containment_overlap(
        tibble::tibble(year = 2000L, polity_code = "ESP-1800-2025"),
        years = bad_yr,
        containment = edges
      ),
      class = "whep_containment_diag_years"
    ))
  }
  testthat::expect_no_warning(testthat::expect_error(
    whep::diagnose_containment_overlap(
      list("3000000000" = "ESP-1800-2025"),
      containment = edges
    ),
    class = "whep_containment_diag_years"
  ))
})
