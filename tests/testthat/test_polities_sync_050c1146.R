testthat::test_that("shipped polities carries 050c1146 batch-5 polities and valid geometry", {
  testthat::skip_if_not_installed("sf")
  testthat::expect_equal(nrow(whep::polities), 1487L)
  testthat::expect_identical(
    attr(whep::polities, "upstream_identity_sha256"),
    "7be8375b8d5f87e93c89853dc28a271603084222119dff3fd6b6d6bdc155c327"
  )

  expected <- tibble::tribble(
    ~polity_code,        ~start_year, ~end_year, ~polity_type,  ~status,    ~area_km2,
    "CHN-JEH-1945-1955", 1945L,       1955L,     "subnational", "assigned", 149499.86,
    "CHN-SIK-1939-1955", 1939L,       1955L,     "subnational", "assigned", 410027.54,
    "KGW-1898-1945",     1898L,       1945L,     "colonial",    "proxy",      1060.71,
    "KIA-1898-1922",     1898L,       1922L,     "colonial",    "assigned",    541.08,
    "TIJ-1901-1943",     1901L,       1943L,     "colonial",    "assigned",      0.45
  )

  got_sf <- whep::polities |>
    dplyr::filter(.data$polity_code %in% expected$polity_code) |>
    dplyr::arrange(.data$polity_code)
  got <- got_sf |>
    sf::st_drop_geometry() |>
    dplyr::select(
      "polity_code",
      "start_year",
      "end_year",
      "polity_type",
      "continent",
      "has_geometry",
      "polygon_source",
      "polygon_feature_id",
      "polygon_status",
      "polygon_area_source",
      "polygon_area_km2",
      "computed_polygon_area_km2"
    )
  joined <- dplyr::left_join(expected, got, by = "polity_code")

  testthat::expect_equal(nrow(got), nrow(expected))
  testthat::expect_true(all(joined$has_geometry))
  testthat::expect_true(all(sf::st_is_valid(got_sf)))
  testthat::expect_identical(joined$start_year.y, joined$start_year.x)
  testthat::expect_identical(joined$end_year.y, joined$end_year.x)
  testthat::expect_identical(joined$polity_type.y, joined$polity_type.x)
  testthat::expect_true(all(joined$continent == "Asia"))
  testthat::expect_true(all(joined$polygon_source == "constructed"))
  testthat::expect_identical(joined$polygon_feature_id, joined$polity_code)
  testthat::expect_identical(joined$polygon_status, joined$status)
  testthat::expect_true(all(joined$polygon_area_source == "geodesic_wgs84"))
  testthat::expect_equal(
    as.numeric(joined$polygon_area_km2),
    joined$area_km2,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    joined$computed_polygon_area_km2,
    joined$area_km2,
    tolerance = 1e-6
  )
})

testthat::test_that("shipped polity_label_aliases carries and resolves 050c1146 batch-5 labels", {
  aliases <- whep::polity_label_aliases
  testthat::expect_equal(nrow(aliases), 3527L)
  testthat::expect_identical(
    attr(aliases, "label_key", exact = TRUE),
    "qualifiers_kept"
  )

  expected_aliases <- tibble::tribble(
    ~source_label,                    ~year_start, ~year_end, ~polity_code,
    "china: jehol",                   1947L,       1947L,     "CHN-JEH-1945-1955",
    "china: sikang",                  1947L,       1947L,     "CHN-SIK-1939-1955",
    "french indochina: guangzhouwan", 1913L,       1937L,     "KGW-1898-1945",
    "german kiautschou bay",          1911L,       1921L,     "KIA-1898-1922",
    "tianjin foreign concessions",    1911L,       1932L,     "TIJ-1901-1943"
  )

  got <- aliases |>
    dplyr::filter(
      .data$source == "whep-normalize",
      .data$polity_code %in% expected_aliases$polity_code
    ) |>
    dplyr::select(
      "source_label",
      "year_start",
      "year_end",
      "polity_code",
      "confidence"
    ) |>
    dplyr::arrange(.data$source_label, .data$year_start)

  testthat::expect_equal(
    dplyr::select(got, !"confidence"),
    expected_aliases,
    ignore_attr = "label_key"
  )
  testthat::expect_true(all(got$confidence == "high"))

  probes <- tibble::tribble(
    ~label,                           ~year, ~expected_polity,
    "china: jehol",                   1947L, "CHN-JEH-1945-1955",
    "china: jehol",                   1946L, NA_character_,
    "china: sikang",                  1947L, "CHN-SIK-1939-1955",
    "china: sikang",                  1956L, NA_character_,
    "french indochina: guangzhouwan", 1913L, "KGW-1898-1945",
    "french indochina: guangzhouwan", 1937L, "KGW-1898-1945",
    "french indochina: guangzhouwan", 1946L, NA_character_,
    "german kiautschou bay",          1911L, "KIA-1898-1922",
    "german kiautschou bay",          1921L, "KIA-1898-1922",
    "german kiautschou bay",          1925L, NA_character_,
    "tianjin foreign concessions",    1911L, "TIJ-1901-1943",
    "tianjin foreign concessions",    1932L, "TIJ-1901-1943",
    "tianjin foreign concessions",    1945L, NA_character_
  )

  resolved <- whep::resolve_polity_label(
    probes$label,
    source = "whep-normalize",
    year = probes$year,
    back_cast = FALSE
  )
  testthat::expect_identical(resolved, probes$expected_polity)
})

testthat::test_that("shipped polity_containment carries 050c1146 batch-5 containment edges", {
  edges <- whep::polity_containment
  testthat::expect_equal(nrow(edges), 1804L)

  expected_edges <- tibble::tribble(
    ~member_code,        ~container_code,     ~start_year, ~end_year,
    "CHN-JEH-1945-1955", "CHN-1945-1947",     1945L,       1947L,
    "CHN-JEH-1945-1955", "CHN-1947-1949",     1947L,       1949L,
    "CHN-JEH-1945-1955", "CHN-1949-1950",     1949L,       1950L,
    "CHN-JEH-1945-1955", "CHN-1950-2025",     1950L,       1955L,
    "CHN-SIK-1939-1955", "CHN-1950-2025",     1950L,       1955L,
    "CHN-SIK-1939-1955", "CHNT-1947-1949",    1947L,       1949L,
    "KGW-1898-1945",     "CHN-1895-1913",     1898L,       1913L,
    "KGW-1898-1945",     "CHN-1913-1914",     1913L,       1914L,
    "KGW-1898-1945",     "CHN-1914-1921",     1914L,       1921L,
    "KGW-1898-1945",     "CHN-1921-1932",     1921L,       1932L,
    "KGW-1898-1945",     "CHN-1932-1945",     1932L,       1939L,
    "KGW-1898-1945",     "CHN-P22-1939-1953", 1939L,       1945L,
    "KIA-1898-1922",     "CHN-1895-1913",     1898L,       1913L,
    "KIA-1898-1922",     "CHN-1913-1914",     1913L,       1914L,
    "KIA-1898-1922",     "CHN-1914-1921",     1914L,       1921L,
    "KIA-1898-1922",     "CHN-1921-1932",     1921L,       1922L,
    "TIJ-1901-1943",     "CHN-1895-1913",     1901L,       1913L,
    "TIJ-1901-1943",     "CHN-1913-1914",     1913L,       1914L,
    "TIJ-1901-1943",     "CHN-1914-1921",     1914L,       1921L,
    "TIJ-1901-1943",     "CHN-1921-1932",     1921L,       1932L,
    "TIJ-1901-1943",     "CHN-1932-1945",     1932L,       1939L,
    "TIJ-1901-1943",     "CHN-P22-1939-1953", 1939L,       1943L
  )

  batch5_members <- unique(expected_edges$member_code)
  got <- edges |>
    dplyr::filter(.data$member_code %in% batch5_members) |>
    dplyr::select(
      "member_code",
      "container_code",
      "start_year",
      "end_year"
    ) |>
    dplyr::arrange(
      .data$member_code,
      .data$container_code,
      .data$start_year
    )

  testthat::expect_equal(got, expected_edges)
  testthat::expect_true(all(
    expected_edges$container_code %in% whep::polity_regions$polity_code
  ))
})

testthat::test_that("shipped polity_regions carries 050c1146 batch-5 rows 1:1 with polities", {
  testthat::skip_if_not_installed("sf")
  regions <- whep::polity_regions
  testthat::expect_equal(nrow(regions), 1487L)
  testthat::expect_identical(regions$polity_code, whep::polities$polity_code)

  expected_regions <- tibble::tribble(
    ~polity_code,        ~continent, ~region,       ~region_krausmann, ~eu27,
    "CHN-JEH-1945-1955", "Asia",     "East Asia",   "Eastern Asia",    FALSE,
    "CHN-SIK-1939-1955", "Asia",     "East Asia",   "Eastern Asia",    FALSE,
    "KGW-1898-1945",     "Asia",     NA_character_, NA_character_,     NA,
    "KIA-1898-1922",     "Asia",     NA_character_, NA_character_,     NA,
    "TIJ-1901-1943",     "Asia",     NA_character_, NA_character_,     NA
  )

  got <- regions |>
    dplyr::filter(.data$polity_code %in% expected_regions$polity_code) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_equal(
    dplyr::select(
      got,
      "polity_code",
      "continent",
      "region",
      "region_krausmann",
      "eu27"
    ),
    expected_regions
  )
  testthat::expect_identical(
    got$region_hanpp,
    c("East Asia", "East Asia", NA_character_, NA_character_, NA_character_)
  )
  testthat::expect_identical(
    got$region_un_sub,
    c(
      "Eastern Asia",
      "Eastern Asia",
      NA_character_,
      NA_character_,
      NA_character_
    )
  )
  testthat::expect_true(all(!got$emep_core))
})
