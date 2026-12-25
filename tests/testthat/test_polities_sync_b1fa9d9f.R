testthat::test_that("polities carries b1fa9d9f sliver repairs", {
  testthat::skip_if_not_installed("sf")
  testthat::expect_equal(nrow(whep::polities), 1487L)
  testthat::expect_identical(
    attr(whep::polities, "upstream_identity_sha256"),
    "7be8375b8d5f87e93c89853dc28a271603084222119dff3fd6b6d6bdc155c327"
  )

  gisco <- "eurostat-gisco-countries"
  expected <- tibble::tribble(
    ~polity_code,      ~source,       ~feature_id,       ~area_km2,
    "AND-1800-2025",   gisco,         "AND",                 460.75,
    "AUH-1908-1918",   "constructed", "AUH-1908-1918",    675702.76,
    "AUT-1918-1919",   "constructed", "AUT-1918-1919",    212007.62,
    "AUT-1919-2025",   "constructed", "AUT-1919-2025",     84017.68,
    "BGR-1885-1913",   "cshapes-2.0", "355",               93098.84,
    "BURIC-1934-1954", "constructed", "BURIC-1934-1954", 1402532.87,
    "CHE-1800-2025",   "constructed", "CHE-1800-2025",     41464.67,
    "DEU-1871-1919",   "cshapes-2.0", "255",              540168.31,
    "DNK-1864-1920",   "cshapes-2.0", "390",               38676.26,
    "ESP-1800-2025",   "constructed", "ESP-1800-2025",    506117.45,
    "FID-1887-1954",   "constructed", "FID-1887-1954",    735849.82,
    "FRA-1871-1919",   "constructed", "FRA-1871-1919",    532307.55,
    "FRA-1919-2025",   "constructed", "FRA-1919-2025",    548059.50,
    "GRC-1881-1913",   "cshapes-2.0", "350",               63714.52,
    "MNE-1878-1913",   "cshapes-2.0", "341",                9939.91,
    "ROU-1859-1913",   "cshapes-2.0", "360",              128519.27,
    "SER-1913-1918",   "cshapes-2.0", "340",               90648.26,
    "SER-1918-1945",   "cshapes-2.0", "340",               90648.26,
    "SNW-1814-1905",   "cshapes-2.0", "380",              766066.79,
    "SWE-1814-1905",   "cshapes-2.0", "380",              445923.16
  )

  got_sf <- whep::polities |>
    dplyr::filter(.data$polity_code %in% expected$polity_code) |>
    dplyr::arrange(.data$polity_code)
  got <- got_sf |>
    sf::st_drop_geometry() |>
    dplyr::select(
      "polity_code",
      "has_geometry",
      "polygon_source",
      "polygon_feature_id",
      "polygon_area_source",
      "polygon_area_km2",
      "computed_polygon_area_km2",
      "stated_area_km2"
    )
  joined <- dplyr::left_join(expected, got, by = "polity_code")

  testthat::expect_equal(nrow(got), nrow(expected))
  testthat::expect_true(all(joined$has_geometry))
  testthat::expect_true(all(sf::st_is_valid(got_sf)))
  testthat::expect_identical(joined$polygon_source, joined$source)
  testthat::expect_identical(joined$polygon_feature_id, joined$feature_id)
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
  testthat::expect_identical(
    joined$stated_area_km2[joined$polity_code == "AND-1800-2025"],
    "468"
  )
})

testthat::test_that("polities keeps microstate and Indochina pairs disjoint", {
  testthat::skip_if_not_installed("sf")

  pairs <- tibble::tribble(
    ~a,              ~b,
    "AND-1800-2025", "FRA-1919-2025",
    "AND-1800-2025", "FRA-1871-1919",
    "AND-1800-2025", "ESP-1800-2025",
    "LIE-1800-2025", "CHE-1800-2025",
    "LIE-1800-2025", "AUT-1919-2025",
    "LIE-1800-2025", "AUT-1918-1919",
    "LIE-1800-2025", "AUH-1908-1918",
    "FID-1887-1954", "KGW-1898-1945"
  )

  codes <- unique(c(pairs$a, pairs$b))
  pols <- whep::polities |>
    dplyr::filter(.data$polity_code %in% codes)
  testthat::expect_equal(nrow(pols), length(codes))
  testthat::expect_true(all(sf::st_is_valid(pols)))

  overlap_km2 <- vapply(
    seq_len(nrow(pairs)),
    function(i) {
      ga <- sf::st_geometry(pols[pols$polity_code == pairs$a[i], ])
      gb <- sf::st_geometry(pols[pols$polity_code == pairs$b[i], ])
      inter <- sf::st_intersection(ga, gb)
      if (length(inter) == 0L || all(sf::st_is_empty(inter))) {
        return(0)
      }
      sum(as.numeric(sf::st_area(inter))) / 1e6
    },
    numeric(1L)
  )

  testthat::expect_true(all(overlap_km2 < 0.01))
})
