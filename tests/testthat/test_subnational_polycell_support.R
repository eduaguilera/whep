# Tests for `inst/scripts/build_subnational_polycell_support.R` (whep#1344).
#
# The script guards `.sps_main()` behind `if (sys.nframe() == 0L)`, so sourcing
# it loads the helpers without running the build. `^inst/scripts$` is
# `.Rbuildignore`d, so tests skip cleanly inside a built tarball.

.sps_env_loaded <- function() {
  path <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "build_subnational_polycell_support.R"
  )
  testthat::skip_if_not(
    file.exists(path),
    "inst/scripts is not in this build (^inst/scripts$ is .Rbuildignore'd)."
  )
  env <- new.env(parent = globalenv())
  source(path, local = env)
  env
}

testthat::test_that(".sps_iso3() covers all 13 countries (10 + ITA/PRT/USA)", {
  env <- .sps_env_loaded()
  withr::local_envvar(WHEP_SUBNATIONAL_ISO3 = "")

  expected <- c(
    "ARG",
    "AUS",
    "BOL",
    "BRA",
    "CHL",
    "COL",
    "ESP",
    "FRA",
    "ITA",
    "JPN",
    "MEX",
    "PRT",
    "USA"
  )
  testthat::expect_setequal(env$.sps_iso3(), expected)
})

testthat::test_that(".sps_iso3() honours WHEP_SUBNATIONAL_ISO3 override", {
  env <- .sps_env_loaded()
  withr::local_envvar(WHEP_SUBNATIONAL_ISO3 = "ITA, PRT , USA")

  testthat::expect_identical(env$.sps_iso3(), c("ITA", "PRT", "USA"))
})

testthat::test_that(".sps_provinces() picks depth-1 units for USA, ITA, PRT", {
  env <- .sps_env_loaded()
  testthat::skip_if_not_installed("sf")

  attrs <- sf::st_drop_geometry(whep::polities)
  live <- whep:::.polity_is_live(attrs$wiki_status) &
    !(attrs$polity_type %in% "aggregate") &
    !is.na(attrs$has_geometry) &
    attrs$has_geometry
  edges <- whep::polity_containment

  usa <- env$.sps_provinces(attrs, live, "USA", edges)
  ita <- env$.sps_provinces(attrs, live, "ITA", edges)
  prt <- env$.sps_provinces(attrs, live, "PRT", edges)

  testthat::expect_length(usa, 59L)
  testthat::expect_true(all(
    c("CAL-1850-2025", "HAW-1959-2025", "USA-AK-1959-2025") %in% usa
  ))
  testthat::expect_false("USA-FLLA-1845-2025" %in% usa)

  # Italy: 18 depth-1 regions (depth-2 Piemonte, Valle d'Aosta, Abruzzo, Molise,
  # Bolzano, Trento stay excluded under ITA-PVA, ITA-ABM, ITA-32).
  testthat::expect_length(ita, 18L)
  testthat::expect_true(all(
    c("ITA-PVA-1861-2025", "ITA-ABM-1861-2025", "ITA-32-1919-2025") %in% ita
  ))
  testthat::expect_false(any(
    c(
      "ITA-21-1970-2025",
      "ITA-23-1948-2025",
      "ITA-65-1970-2025",
      "ITA-67-1963-2025",
      "ITA-BZ-1919-2025",
      "ITA-TN-1919-2025"
    ) %in%
      ita
  ))

  # Portugal: 6 depth-1 units (5 continental NUTS II + PRT-AZM); all 20 depth-2
  # districts and individual archipelagos stay excluded.
  testthat::expect_length(prt, 6L)
  testthat::expect_setequal(
    prt,
    c(
      "PRT-AZM-1800-2025",
      "PRT-PT11-1986-2025",
      "PRT-PT15-1986-2025",
      "PRT-PT16-1986-2025",
      "PRT-PT17-1986-2025",
      "PRT-PT18-1986-2025"
    )
  )
  testthat::expect_false(any(
    c("PRT-01-1835-2025", "PRT-20-1800-2025") %in% prt
  ))
})

testthat::test_that(".sps_containers() drops aggregate containers (USA-FLLA)", {
  env <- .sps_env_loaded()
  testthat::skip_if_not_installed("sf")

  attrs <- sf::st_drop_geometry(whep::polities)
  live <- whep:::.polity_is_live(attrs$wiki_status) &
    !(attrs$polity_type %in% "aggregate") &
    !is.na(attrs$has_geometry) &
    attrs$has_geometry
  edges <- whep::polity_containment

  provs <- env$.sps_provinces(attrs, live, env$.sps_iso3(), edges)
  containers <- env$.sps_containers(attrs, live, provs, edges)

  # 409 -> 408 with whep-polities@e106d404: ESP-35-1927-2025 and
  # ESP-38-1927-2025 moved under ICN-1800-2025 (-2), and RYU-1879-1937 was
  # added directly under JPN-1800-1895 / JPN-1895-1945 (+1).
  testthat::expect_length(provs, 408L)
  testthat::expect_true("FRA-ALS-1919-2025" %in% provs)
  testthat::expect_false("RYU-1937-1945" %in% provs)
  testthat::expect_false("USA-FLLA-1845-2025" %in% containers)
  testthat::expect_true(all(
    attrs$polity_type[match(containers, attrs$polity_code)] == "national"
  ))
})
