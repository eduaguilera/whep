# Offline fixture builders ---------------------------------------------------

.fsp_write_fixture <- function(
  dir,
  qty,
  species = .fsp_fixture_species(),
  countries = .fsp_fixture_countries()
) {
  data.table::fwrite(qty, file.path(dir, "Global_production_quantity.csv"))
  data.table::fwrite(species, file.path(dir, "CL_FI_SPECIES_GROUPS.csv"))
  data.table::fwrite(countries, file.path(dir, "CL_FI_COUNTRY_GROUPS.csv"))
  invisible(dir)
}

.fsp_fixture_species <- function() {
  tibble::tribble(
    ~`3A_Code`, ~Name_En,               ~ISSCAAP_Group_En,
    "FRF",      "Freshwater fishes nei", "Miscellaneous freshwater fishes",
    "COD",      "Atlantic cod",          "Cods, hakes, haddocks",
    "VET",      "Anchoveta",             "Herrings, sardines, anchovies",
    "MZZ",      "Marine fishes nei",     "Marine fishes not identified",
    "PND",      "Northern prawn",        "Shrimps, prawns",
    "SQI",      "Northern shortfin squid", "Squids, cuttlefishes, octopuses",
    "MUS",      "Blue mussel",           "Mussels",
    "FRG",      "Frogs",                 "Frogs and other amphibians",
    "LJN",      "Japanese kelp",         "Brown seaweeds",
    "FIN",      "Fin whale",             "Blue-whales, fin-whales",
    "TTL",      "Marine turtles nei",    "Turtles",
    "PRL",      "Pearl oysters",         "Pearls, mother-of-pearl, shells",
    "UNK",      "Mystery species",       "Unknown synthetic group"
  )
}

.fsp_fixture_countries <- function() {
  tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    "392",    "110",       "JPN",      "Japan",
    "604",    "170",       "PER",      "Peru",
    "840",    "231",       "USA",      "United States of America",
    "810",    "228",       "SUN",      "Union of Soviet Socialist Republics [former]",
    "890",    "248",       "YUG",      "Yugoslavia SFR [former]",
    "200",    "51",        "CSK",      "Czechoslovakia [former]",
    "276",    "79",        "DEU",      "Germany",
    "278",    "",          "",         "East Germany",
    "280",    "",          "",         "West Germany",
    "836",    "276",       "EAZ",      "United Republic of Tanzania, Zanzibar",
    "458",    "131",       "MYS",      "Malaysia",
    "702",    "200",       "SGP",      "Singapore",
    "156",    "41",        "CHN",      "China",
    "344",    "96",        "HKG",      "China, Hong Kong SAR",
    "896",    "252",       "",         "Other NEI"
  )
}

# read_fishstat_production() boundary & schema guards ------------------------

testthat::test_that("read_fishstat_production aborts cleanly when dir unset or missing", {
  withr::local_envvar(WHEP_FISHSTAT_PROD_DIR = "")
  testthat::expect_error(
    whep::read_fishstat_production(),
    class = "whep_fishstat_prod_dir_missing"
  )
  testthat::expect_error(
    whep::read_fishstat_production(
      dir = file.path(withr::local_tempdir(), "does-not-exist")
    ),
    class = "whep_fishstat_prod_dir_missing"
  )

  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep::read_fishstat_production(dir = empty_dir),
    class = "whep_fishstat_prod_files_missing"
  )
})

testthat::test_that("read_fishstat_production example = TRUE runs offline", {
  ex <- whep::read_fishstat_production(example = TRUE)
  testthat::expect_s3_class(ex, "tbl_df")
  testthat::expect_gt(nrow(ex), 0L)
  testthat::expect_true(all(ex$unit == "tonnes_live_weight"))
  testthat::expect_true(all(ex$source_measure == "Q_tlw"))
})

testthat::test_that("read_fishstat_production filters Q_no_1 vs Q_tlw and guards unknown measures", {
  td <- withr::local_tempdir()
  qty <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   1200,   "A",
    "392",            "LJN",                 "61",       "MARINE",                    "Q_tlw",  1955L,   300,    "A",
    "392",            "FIN",                 "61",       "CAPTURE",                   "Q_no_1", 1955L,   450,    "A"
  )
  .fsp_write_fixture(td, qty)

  out <- whep::read_fishstat_production(dir = td)
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_true(all(out$source_measure == "Q_tlw"))
  testthat::expect_equal(sum(out$value), 1500)
  testthat::expect_setequal(out$production_source, c("capture", "aquaculture"))

  non_mass <- attr(out, "non_mass_excluded")
  testthat::expect_equal(nrow(non_mass), 1L)
  testthat::expect_equal(non_mass$source_measure, "Q_no_1")
  testthat::expect_equal(non_mass$isscaap_group_name, "Blue-whales, fin-whales")
  testthat::expect_equal(non_mass$n_rows, 1L)
  testthat::expect_equal(non_mass$sum_count, 450)

  prov <- attr(out, "provenance")
  testthat::expect_equal(prov$weight_basis, "live_weight")
  testthat::expect_equal(prov$excluded_non_mass_rows, 1L)
  testthat::expect_equal(prov$excluded_measures, "Q_no_1")

  cap_only <- whep::read_fishstat_production(dir = td, sources = "capture")
  testthat::expect_equal(nrow(cap_only), 1L)
  testthat::expect_equal(cap_only$production_source, "capture")

  aqua_only <- whep::read_fishstat_production(dir = td, sources = "aquaculture")
  testthat::expect_equal(nrow(aqua_only), 1L)
  testthat::expect_equal(aqua_only$production_source_detail, "marine")

  # Unsupported measure (net product weight) must abort loudly.
  qty_bad <- dplyr::mutate(qty[1L, ], MEASURE = "Q_tpw")
  td_bad <- withr::local_tempdir()
  .fsp_write_fixture(td_bad, qty_bad)
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_bad),
    class = "whep_fishstat_prod_measure"
  )
})

testthat::test_that("read_fishstat_production validates years, duplicates, and schema", {
  td <- withr::local_tempdir()
  qty <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "604",            "VET",                 "87",       "CAPTURE",                   "Q_tlw",  1955L,   184,    "A"
  )
  .fsp_write_fixture(td, qty)

  testthat::expect_error(
    whep::read_fishstat_production(dir = td, years = 1955.5),
    class = "whep_fishstat_prod_invalid_years"
  )
  empty_yr <- whep::read_fishstat_production(dir = td, years = 1900L)
  testthat::expect_equal(nrow(empty_yr), 0L)

  td_dup <- withr::local_tempdir()
  .fsp_write_fixture(td_dup, dplyr::bind_rows(qty, qty))
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_dup),
    class = "whep_fishstat_prod_schema"
  )

  td_src <- withr::local_tempdir()
  .fsp_write_fixture(
    td_src,
    dplyr::mutate(qty, PRODUCTION_SOURCE_DET.CODE = "UNKNOWN_SRC")
  )
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_src),
    class = "whep_fishstat_prod_schema"
  )
})

# Historical polity resolution (1950-1961) & guards --------------------------

testthat::test_that("read_fishstat_production resolves 1950-1960 historical polities", {
  td <- withr::local_tempdir()
  qty <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "810",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   2500,   "A",
    "890",            "VET",                 "37",       "CAPTURE",                   "Q_tlw",  1955L,   30,     "A",
    "200",            "FRF",                 "05",       "FRESHWATER",                "Q_tlw",  1955L,   7,      "A",
    "278",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   65,     "A",
    "280",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   770,    "A",
    "840",            "COD",                 "21",       "CAPTURE",                   "Q_tlw",  1955L,   2700,   "A",
    "840",            "COD",                 "21",       "CAPTURE",                   "Q_tlw",  1961L,   2945,   "A",
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1950L,   3067,   "A",
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   4903,   "A",
    "836",            "MZZ",                 "51",       "CAPTURE",                   "Q_tlw",  1995L,   12,     "A",
    "896",            "MZZ",                 "51",       "CAPTURE",                   "Q_tlw",  1955L,   5,      "A"
  )
  .fsp_write_fixture(td, qty)

  out <- whep::read_fishstat_production(dir = td)
  pol_for <- function(rep_code, yr) {
    dplyr::filter(
      out,
      .data$reporter_code == rep_code,
      .data$year == yr
    )$polity_code
  }
  src_for <- function(rep_code, yr) {
    dplyr::filter(
      out,
      .data$reporter_code == rep_code,
      .data$year == yr
    )$polity_source
  }

  testthat::expect_equal(pol_for("810", 1955L), "F228-1945-1991")
  testthat::expect_equal(pol_for("890", 1955L), "F248-1947-1991")
  testthat::expect_equal(pol_for("200", 1955L), "F51-1947-1993")
  testthat::expect_equal(pol_for("278", 1955L), "F77-1949-1990")
  testthat::expect_equal(src_for("278", 1955L), "polity_label")
  testthat::expect_equal(pol_for("280", 1955L), "F78-1949-1990")
  testthat::expect_equal(src_for("280", 1955L), "polity_label")
  testthat::expect_equal(pol_for("840", 1955L), "USA-1867-1959")
  testthat::expect_equal(src_for("840", 1955L), "polity_label")
  testthat::expect_equal(pol_for("840", 1961L), "USA-1959-2025")
  testthat::expect_equal(src_for("840", 1961L), "area_crosswalk")
  testthat::expect_equal(pol_for("392", 1950L), "JPN-1945-1952")
  testthat::expect_equal(pol_for("392", 1955L), "JPN-1952-2025")

  # Zanzibar (836, Identifier 276) must never be misattributed to Sudan (SDN).
  zan <- dplyr::filter(out, .data$reporter_code == "836")
  testthat::expect_true(is.na(zan$polity_code))
  testthat::expect_equal(zan$coverage_status, "area_unresolved")

  # Other NEI (896) remains visibly unresolved.
  nei <- dplyr::filter(out, .data$reporter_code == "896")
  testthat::expect_true(is.na(nei$polity_code))
  testthat::expect_equal(nei$coverage_status, "area_unresolved")

  # include_unresolved = FALSE warns and drops unresolved rows.
  testthat::expect_warning(
    adopted <- whep::read_fishstat_production(
      dir = td,
      include_unresolved = FALSE
    ),
    class = "whep_fishstat_unadopted"
  )
  testthat::expect_true(all(adopted$coverage_status == "adopted"))
  testthat::expect_false(any(adopted$reporter_code %in% c("836", "896")))
})

testthat::test_that("read_fishstat_production activates fishstat colonial aliases and guards Class B", {
  fishstat_aliases <- dplyr::filter(
    whep::polity_label_aliases,
    .data$source == "fishstat"
  )
  testthat::expect_equal(nrow(fishstat_aliases), 16L)

  td <- withr::local_tempdir()
  cty <- dplyr::bind_rows(
    .fsp_fixture_countries(),
    tibble::tribble(
      ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
      "180",    "250",       "COD",      "Democratic Republic of the Congo",
      "834",    "215",       "TZA",      "United Republic of Tanzania",
      "466",    "133",       "MLI",      "Mali",
      "736",    "206",       "",         "Sudan [former]",
      "583",    "145",       "FSM",      "Micronesia (Federated States of)",
      "580",    "163",       "MNP",      "Northern Mariana Islands",
      "504",    "143",       "MAR",      "Morocco",
      "804",    "230",       "UKR",      "Ukraine"
    )
  )
  qty <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "180",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  1955L,   80,     "A",
    "834",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  1955L,   60,     "A",
    "466",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  1955L,   70,     "A",
    "736",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  1953L,   12,     "A",
    "583",            "MZZ",                 "71",       "CAPTURE",                   "Q_tlw",  1970L,   15,     "A",
    "580",            "MZZ",                 "71",       "CAPTURE",                   "Q_tlw",  1975L,   4,      "A",
    "458",            "MZZ",                 "71",       "CAPTURE",                   "Q_tlw",  1955L,   110,    "A",
    "504",            "VET",                 "34",       "CAPTURE",                   "Q_tlw",  1953L,   125,    "A",
    "804",            "FRF",                 "05",       "CAPTURE",                   "Q_tlw",  1975L,   0,      "A",
    "736",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  2014L,   0,      "A"
  )
  .fsp_write_fixture(td, qty, countries = cty)

  expected <- tibble::tribble(
    ~reporter_code, ~year, ~expected_polity, ~expected_status,  ~expected_source,
    "180",          1955L, "COD-1910-1960",  "adopted",         "polity_label",
    "834",          1955L, "TAN-1922-1964",  "adopted",         "polity_label",
    "466",          1955L, "MLI-1944-1960",  "adopted",         "polity_label",
    "736",          1953L, "SUD-1934-1956",  "adopted",         "polity_label",
    "583",          1970L, "CAR-1945-1978",  "adopted",         "polity_label",
    "580",          1975L, "MNP-1899-1986",  "adopted",         "polity_label",
    "458",          1955L, NA_character_,    "polity_not_live", "unresolved",
    "504",          1953L, NA_character_,    "polity_not_live", "unresolved",
    "804",          1975L, NA_character_,    "polity_not_live", "unresolved",
    "736",          2014L, NA_character_,    "polity_not_live", "unresolved"
  )

  joined <- whep::read_fishstat_production(dir = td) |>
    dplyr::right_join(
      expected,
      by = c("reporter_code", "year"),
      relationship = "one-to-one"
    )

  testthat::expect_identical(joined$polity_code, joined$expected_polity)
  testthat::expect_identical(joined$coverage_status, joined$expected_status)
  testthat::expect_identical(joined$polity_source, joined$expected_source)
})

testthat::test_that("read_fishstat_production guards polity overlap and containment", {
  # Two distinct reporters resolving to DEU-1949-1990 in 1955 must abort.
  td_ov <- withr::local_tempdir()
  cty_ov <- dplyr::bind_rows(
    .fsp_fixture_countries(),
    tibble::tibble(
      UN_Code = "999",
      Identifier = "79",
      ISO3_Code = "DEU",
      Name_En = "Germany duplicate"
    )
  )
  qty_ov <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "276",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   700,    "A",
    "999",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   50,     "A"
  )
  .fsp_write_fixture(td_ov, qty_ov, countries = cty_ov)
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_ov),
    class = "whep_fishstat_double_count"
  )

  # Malaysia (MYS-1963-1965) + Singapore (SGP-1963-1965) in 1963 warns cleanly,
  # whereas China (156) + Hong Kong (344) in 2000 is documented excluded.
  td_cnt <- withr::local_tempdir()
  qty_cnt <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "458",            "VET",                 "71",       "CAPTURE",                   "Q_tlw",  1963L,   220,    "A",
    "702",            "VET",                 "71",       "CAPTURE",                   "Q_tlw",  1963L,   12,     "A",
    "156",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  2000L,   1000,   "A",
    "344",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  2000L,   50,     "A"
  )
  .fsp_write_fixture(td_cnt, qty_cnt)
  testthat::expect_warning(
    res_cnt <- whep::read_fishstat_production(dir = td_cnt),
    class = "whep_fishstat_containment_overlap"
  )
  overlaps <- attr(res_cnt, "containment_overlaps")
  testthat::expect_equal(nrow(overlaps), 1L)
  testthat::expect_equal(overlaps$member_polity, "SGP-1963-1965")
  testthat::expect_equal(overlaps$container_polity, "MYS-1963-1965")
})

# map_fishstat_to_cbs() ------------------------------------------------------

testthat::test_that("map_fishstat_to_cbs maps all 9 primary CBS groups and reports unmapped", {
  td <- withr::local_tempdir()
  qty <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "392",            "FRF",                 "04",       "FRESHWATER",                "Q_tlw",  1955L,   100,    "A",
    "392",            "COD",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   200,    "A",
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   300,    "A",
    "392",            "MZZ",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   400,    "A",
    "392",            "PND",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   50,     "A",
    "392",            "SQI",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   60,     "A",
    "392",            "MUS",                 "61",       "MARINE",                    "Q_tlw",  1955L,   70,     "A",
    "392",            "FRG",                 "04",       "CAPTURE",                   "Q_tlw",  1955L,   10,     "A",
    "392",            "LJN",                 "61",       "MARINE",                    "Q_tlw",  1955L,   80,     "A",
    "392",            "TTL",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   5,      "A",
    "392",            "PRL",                 "61",       "MARINE",                    "Q_tlw",  1955L,   3,      "A",
    "392",            "UNK",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   12,     "A"
  )
  .fsp_write_fixture(td, qty)
  raw <- whep::read_fishstat_production(dir = td)

  testthat::expect_warning(
    mapped <- whep::map_fishstat_to_cbs(raw),
    class = "whep_fishstat_unmapped_species"
  )
  expected_codes <- c(
    2761L,
    2762L,
    2763L,
    2764L,
    2765L,
    2766L,
    2767L,
    2769L,
    2775L
  )
  testthat::expect_setequal(mapped$item_cbs_code, expected_codes)
  testthat::expect_true(all(
    mapped$item_cbs_code %in% whep::items_cbs$item_cbs_code
  ))
  testthat::expect_equal(
    mapped$capture_tonnes + mapped$aquaculture_tonnes,
    mapped$value
  )

  # Exact mass conservation across mapped + unmapped_report.
  report <- attr(mapped, "unmapped_report")
  testthat::expect_equal(
    sum(mapped$value) + sum(report$tonnes),
    sum(raw$value)
  )
  testthat::expect_equal(
    sum(report$tonnes[report$mapping_status == "held_scope"]),
    8
  )
  testthat::expect_equal(
    sum(report$tonnes[report$mapping_status == "unmapped"]),
    12
  )

  # keep_unmapped = TRUE & aggregate = FALSE preserves every row.
  testthat::expect_warning(
    kept_all <- whep::map_fishstat_to_cbs(
      raw,
      aggregate = FALSE,
      keep_unmapped = TRUE
    ),
    class = "whep_fishstat_unmapped_species"
  )
  testthat::expect_equal(nrow(kept_all), nrow(raw))
  testthat::expect_equal(sum(kept_all$value), sum(raw$value))
})

testthat::test_that("map_fishstat_to_cbs accepts integer isscaap_group and validates bridge", {
  df <- tibble::tribble(
    ~year, ~polity_code,    ~isscaap_group, ~value,
    1955L, "PER-1942-2025", 35L,            184500,
    1955L, "PER-1942-2025", 38L,            4000
  )
  mapped <- whep::map_fishstat_to_cbs(df)
  testthat::expect_setequal(mapped$item_cbs_code, c(2762L, 2763L))
  testthat::expect_equal(sum(mapped$value), 188500)

  bad_bridge <- tibble::tibble(
    isscaap_group = 35L,
    isscaap_description = "Herrings sardines anchovies",
    item_cbs_code = 99999L,
    classification_status = "classified"
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(df, bridge = bad_bridge),
    class = "whep_fishstat_map_bridge"
  )
})

# diagnose_pre1961_fish_production() -----------------------------------------

testthat::test_that("diagnose_pre1961_fish_production links lineage and conserves mass", {
  fs_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~coverage_status,  ~item_cbs_code, ~value,
    1950L, "JPN-1945-1952", "adopted",         2763L,          1000,
    1955L, "JPN-1952-2025", "adopted",         2763L,          2000,
    1960L, "JPN-1952-2025", "adopted",         2763L,          2500,
    1961L, "JPN-1952-2025", "adopted",         2763L,          2800,
    1950L, "PER-1942-2025", "adopted",         2763L,          74,
    1955L, "PER-1942-2025", "adopted",         2763L,          185,
    1960L, "PER-1942-2025", "adopted",         2763L,          3503,
    1961L, "PER-1942-2025", "adopted",         2763L,          5216,
    1950L, "USA-1867-1959", "adopted",         2762L,          800,
    1955L, "USA-1867-1959", "adopted",         2762L,          850,
    1960L, "USA-1959-2025", "adopted",         2762L,          890,
    1961L, "USA-1959-2025", "adopted",         2762L,          900,
    1955L, NA_character_,   "polity_not_live", 2761L,          40
  )
  cbs_1961 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~value,
    1961L, "JPN-1952-2025", 2763L,          2733,
    1961L, "PER-1942-2025", 2763L,          5217,
    1961L, "USA-1959-2025", 2762L,          900,
    1961L, "JPN-1952-2025", 2781L,          120
  )
  pre_yrs <- c(1950L, 1955L, 1960L)
  diag <- whep::diagnose_pre1961_fish_production(
    fs_cbs,
    cbs_1961,
    pre_years = pre_yrs,
    anchor_year = 1961L,
    top_n = 10L
  )

  testthat::expect_named(
    diag,
    c("anchor_reconciliation", "by_year", "by_item", "by_polity", "summary")
  )
  testthat::expect_true(diag$summary$mass_conserved)
  testthat::expect_equal(diag$summary$baseline_mode, "constant_anchor")

  # World pre-1961 conservation across by_year, by_item, and raw input.
  raw_pre_tot <- sum(fs_cbs$value[fs_cbs$year %in% pre_yrs])
  testthat::expect_equal(diag$summary$world_fishstat_pre_total_t, raw_pre_tot)
  testthat::expect_equal(
    sum(diag$by_year$fishstat_tonnes[diag$by_year$year %in% pre_yrs]),
    raw_pre_tot
  )
  testthat::expect_equal(sum(diag$by_item$fishstat_pre_total_t), raw_pre_tot)
  testthat::expect_equal(diag$summary$world_unresolved_pre_t, 40)

  # Processed fish oil (2781) appears explicitly in anchor_reconciliation.
  oil_row <- dplyr::filter(
    diag$anchor_reconciliation,
    .data$item_cbs_code == 2781L
  )
  testthat::expect_equal(oil_row$fishstat_tonnes, 0)
  testthat::expect_equal(oil_row$cbs_anchor_tonnes, 120)
  testthat::expect_equal(oil_row$diff_tonnes, -120)

  # Lineage walk links USA-1867-1959 -> USA-1959-2025 and JPN-1945-1952 -> JPN-1952-2025.
  usa_row <- dplyr::filter(
    diag$by_polity,
    .data$anchor_polity_code == "USA-1959-2025"
  )
  testthat::expect_equal(usa_row$fishstat_pre_total_t, 800 + 850 + 890)
  testthat::expect_match(usa_row$polity_codes_observed, "USA-1867-1959")
  testthat::expect_match(usa_row$polity_codes_observed, "USA-1959-2025")
  testthat::expect_equal(usa_row$baseline_pre_total_t, 900 * 3)

  jpn_row <- dplyr::filter(
    diag$by_polity,
    .data$anchor_polity_code == "JPN-1952-2025"
  )
  testthat::expect_equal(jpn_row$fishstat_pre_total_t, 1000 + 2000 + 2500)
  testthat::expect_match(jpn_row$polity_codes_observed, "JPN-1945-1952")

  # Supplied baseline mode and top_n truncation work cleanly.
  supplied <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~value,
    1950L, "PER-1942-2025", 2763L,          4200,
    1955L, "PER-1942-2025", 2763L,          4500,
    1960L, "PER-1942-2025", 2763L,          5000
  )
  diag_sup <- whep::diagnose_pre1961_fish_production(
    fs_cbs,
    cbs_1961,
    baseline = supplied,
    pre_years = pre_yrs,
    anchor_year = 1961L,
    top_n = 2L
  )
  testthat::expect_equal(diag_sup$summary$baseline_mode, "supplied_baseline")
  testthat::expect_equal(nrow(diag_sup$by_polity), 2L)
  testthat::expect_equal(
    diag_sup$summary$world_baseline_pre_total_t,
    4200 + 4500 + 5000
  )
})

# Download extractor helper (offline synthetic zip) --------------------------

testthat::test_that("download_fishstat_production extractor verifies checksum and entries", {
  script <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "download",
    "download_fishstat_production.R"
  )
  testthat::skip_if_not(file.exists(script), "download script not in built pkg")
  env <- new.env(parent = globalenv())
  sys.source(script, envir = env)

  td <- withr::local_tempdir()
  stage <- file.path(td, "stage")
  dir.create(stage)
  req_files <- c(
    "Global_production_quantity.csv",
    "CL_FI_SPECIES_GROUPS.csv",
    "CL_FI_COUNTRY_GROUPS.csv",
    "CL_FI_PRODUCTION_SOURCE_DET.csv",
    "CL_FI_SYMBOL_SDMX.csv",
    "FSJ_UNIT.csv",
    "ReadMe.txt",
    "ISSCAAP.pdf",
    "META_GLOBAL_PRODUCTION_EN.pdf",
    "NOTES_CAPTURE_COUNTRY_En.html",
    "NOTES_AQUACULTURE_COUNTRY_En.html"
  )
  for (f in req_files) {
    writeLines("stub", file.path(stage, f))
  }
  zip_ok <- file.path(td, "ok.zip")
  withr::with_dir(stage, utils::zip(zip_ok, files = req_files, flags = "-q"))
  ok_md5 <- unname(tools::md5sum(zip_ok))

  out_dir <- file.path(td, "FISHSTAT_PROD")
  testthat::expect_error(
    env$.fsp_extract_archive(
      zip_ok,
      out_dir,
      "00000000000000000000000000000000"
    ),
    "checksum mismatch"
  )
  env$.fsp_extract_archive(zip_ok, out_dir, ok_md5)
  testthat::expect_true(all(file.exists(file.path(out_dir, req_files))))
  testthat::expect_error(
    env$.fsp_extract_archive(zip_ok, out_dir, ok_md5, overwrite = FALSE),
    "Refusing to overwrite"
  )
})

# Extended offline boundary, schema, and edge-case coverage ------------------

testthat::test_that("read_fishstat_production validates dir, sources, years, and CSV schemas", {
  # Invalid dir argument types
  testthat::expect_error(
    whep::read_fishstat_production(dir = 123),
    class = "whep_fishstat_prod_dir_missing"
  )
  testthat::expect_error(
    whep::read_fishstat_production(dir = NA_character_),
    class = "whep_fishstat_prod_dir_missing"
  )
  testthat::expect_error(
    whep::read_fishstat_production(dir = c("a", "b")),
    class = "whep_fishstat_prod_dir_missing"
  )

  # Partially missing CSV directory (2 of 3 present)
  td_part <- withr::local_tempdir()
  qty_base <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   100,    "A"
  )
  data.table::fwrite(
    qty_base,
    file.path(td_part, "Global_production_quantity.csv")
  )
  data.table::fwrite(
    .fsp_fixture_species(),
    file.path(td_part, "CL_FI_SPECIES_GROUPS.csv")
  )
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_part),
    class = "whep_fishstat_prod_files_missing"
  )

  # Invalid sources and years arguments
  td_ok <- withr::local_tempdir()
  .fsp_write_fixture(td_ok, qty_base)
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_ok, sources = "wild")
  )
  # Empty sources subset must abort cleanly (doc requires non-empty subset)
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_ok, sources = character(0)),
    class = "whep_fishstat_prod_invalid_sources"
  )
  for (bad_yr in list(integer(0), NA_integer_, c(1955, Inf), "1955")) {
    testthat::expect_error(
      whep::read_fishstat_production(dir = td_ok, years = bad_yr),
      class = "whep_fishstat_prod_invalid_years"
    )
  }

  # Incomplete CSV schemas (qty, species, countries individually)
  td_q <- withr::local_tempdir()
  .fsp_write_fixture(td_q, dplyr::select(qty_base, -"VALUE"))
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_q),
    class = "whep_fishstat_prod_schema"
  )

  td_s <- withr::local_tempdir()
  .fsp_write_fixture(
    td_s,
    qty_base,
    species = dplyr::select(.fsp_fixture_species(), -"ISSCAAP_Group_En")
  )
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_s),
    class = "whep_fishstat_prod_schema"
  )

  td_c <- withr::local_tempdir()
  .fsp_write_fixture(
    td_c,
    qty_base,
    countries = dplyr::select(.fsp_fixture_countries(), -"ISO3_Code")
  )
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_c),
    class = "whep_fishstat_prod_schema"
  )

  # Non-integer reporter UN code
  td_un <- withr::local_tempdir()
  .fsp_write_fixture(td_un, dplyr::mutate(qty_base, COUNTRY.UN_CODE = "ABC"))
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_un),
    class = "whep_fishstat_prod_schema"
  )

  # Reporter UN code absent from country list
  td_miss <- withr::local_tempdir()
  .fsp_write_fixture(td_miss, dplyr::mutate(qty_base, COUNTRY.UN_CODE = "777"))
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_miss),
    class = "whep_fishstat_prod_schema"
  )
})

testthat::test_that("read_fishstat_production handles 0-row files, padding, aquaculture details, and species edges", {
  # Header-only 0-row quantity CSV returns typed 18-column contract
  qty_hdr <- tibble::tibble(
    COUNTRY.UN_CODE = character(),
    SPECIES.ALPHA_3_CODE = character(),
    AREA.CODE = character(),
    PRODUCTION_SOURCE_DET.CODE = character(),
    MEASURE = character(),
    PERIOD = integer(),
    VALUE = numeric(),
    STATUS = character()
  )
  td_empty <- withr::local_tempdir()
  .fsp_write_fixture(td_empty, qty_hdr)
  res0 <- whep::read_fishstat_production(dir = td_empty)
  testthat::expect_s3_class(res0, "tbl_df")
  testthat::expect_equal(nrow(res0), 0L)
  testthat::expect_named(
    res0,
    c(
      "year",
      "polity_code",
      "coverage_status",
      "polity_source",
      "reporter_code",
      "reporter_name",
      "species_code",
      "species_name",
      "isscaap_group_name",
      "fishing_area_code",
      "production_source",
      "production_source_detail",
      "value",
      "unit",
      "source_measure",
      "source_flag",
      "source",
      "method_fish_prod"
    )
  )
  prov0 <- attr(res0, "provenance")
  testthat::expect_equal(prov0$kept_rows, 0L)
  testthat::expect_identical(prov0$years_present, integer())
  testthat::expect_equal(prov0$unresolved_rows, 0L)
  testthat::expect_equal(prov0$unresolved_tonnes, 0)
  testthat::expect_equal(nrow(attr(res0, "non_mass_excluded")), 0L)
  testthat::expect_equal(nrow(attr(res0, "containment_overlaps")), 0L)

  # Short UN code padding, all 3 aquaculture sub-sources, duplicate species row,
  # unknown species code, unsorted duplicated years, and no-warning drop check.
  testthat::expect_identical(
    whep:::.fsp_pad_un_code(c("4", " 76 ", "392")),
    c("004", "076", "392")
  )
  testthat::expect_error(
    whep:::.fsp_pad_un_code(c("392", "")),
    class = "whep_fishstat_prod_schema"
  )

  cty_pad <- dplyr::bind_rows(
    .fsp_fixture_countries(),
    tibble::tibble(
      UN_Code = "4",
      Identifier = "2",
      ISO3_Code = "AFG",
      Name_En = "Afghanistan"
    )
  )
  sp_dup <- dplyr::bind_rows(
    .fsp_fixture_species(),
    tibble::tibble(
      `3A_Code` = "FRF",
      Name_En = "Duplicate freshwater",
      ISSCAAP_Group_En = "Should be ignored"
    )
  )
  qty_aq <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "4",              "FRF",                 "04",       "FRESHWATER",                "Q_tlw",  1965L,   10,     "A",
    "392",            "PND",                 "61",       "BRACKISHWATER",             "Q_tlw",  1960L,   25,     "A",
    "392",            "LJN",                 "61",       "MARINE",                    "Q_tlw",  1955L,   30,     "A",
    "392",            "ZZZ",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   5,      "A",
    "392",            "FIN",                 "61",       "CAPTURE",                   "Q_no_1", 1955L,   9,      "A"
  )
  td_aq <- withr::local_tempdir()
  .fsp_write_fixture(td_aq, qty_aq, species = sp_dup, countries = cty_pad)

  res_aq <- testthat::expect_no_warning(
    whep::read_fishstat_production(
      dir = td_aq,
      years = c(1965L, 1955L, 1960L, 1955L),
      include_unresolved = FALSE
    )
  )
  testthat::expect_equal(nrow(res_aq), 4L)
  testthat::expect_true("004" %in% res_aq$reporter_code)
  testthat::expect_setequal(
    res_aq$production_source_detail[res_aq$production_source == "aquaculture"],
    c("freshwater", "brackishwater", "marine")
  )
  # Duplicate 3A_Code keeps first entry, absent species gets NA name/ISSCAAP
  frf_row <- dplyr::filter(res_aq, .data$species_code == "FRF")
  testthat::expect_equal(frf_row$species_name, "Freshwater fishes nei")
  zzz_row <- dplyr::filter(res_aq, .data$species_code == "ZZZ")
  testthat::expect_true(is.na(zzz_row$species_name))
  testthat::expect_true(is.na(zzz_row$isscaap_group_name))

  prov_aq <- attr(res_aq, "provenance")
  testthat::expect_identical(prov_aq$years_requested, c(1955L, 1960L, 1965L))
  testthat::expect_identical(prov_aq$years_present, c(1955L, 1965L))
  testthat::expect_equal(prov_aq$excluded_non_mass_rows, 1L)

  # Filtering to aquaculture when only capture rows exist keeps non_mass stats
  qty_cap <- dplyr::filter(
    qty_aq,
    .data$PRODUCTION_SOURCE_DET.CODE == "CAPTURE"
  )
  td_cap <- withr::local_tempdir()
  .fsp_write_fixture(td_cap, qty_cap)
  res_none <- whep::read_fishstat_production(
    dir = td_cap,
    sources = "aquaculture"
  )
  testthat::expect_equal(nrow(res_none), 0L)
  testthat::expect_equal(
    attr(res_none, "provenance")$excluded_non_mass_rows,
    1L
  )
})

testthat::test_that("read_fishstat_production applies area overrides, ISO3 clash guard, and fallback edges", {
  # Verified FishStat overrides: 286->279 (CUW), 290->277 (SSD), 298->276 (SDN)
  cty_ovr <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    "531",    "286",       "CUW",      "Curaçao",
    "728",    "290",       "SSD",      "South Sudan",
    "729",    "298",       "SDN",      "Sudan"
  )
  qty_ovr <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "531",            "MZZ",                 "31",       "CAPTURE",                   "Q_tlw",  2020L,   12,     "A",
    "728",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  2020L,   30,     "A",
    "729",            "FRF",                 "01",       "CAPTURE",                   "Q_tlw",  2020L,   45,     "A"
  )
  td_ovr <- withr::local_tempdir()
  .fsp_write_fixture(td_ovr, qty_ovr, countries = cty_ovr)
  res_ovr <- whep::read_fishstat_production(dir = td_ovr)
  testthat::expect_true(all(res_ovr$coverage_status == "adopted"))
  testthat::expect_setequal(
    res_ovr$polity_code,
    c("CUW-2010-2025", "SSD-2011-2025", "SDN-2011-2025")
  )

  # Un-overridden ISO3 clash must abort loudly via .check_fishstat_area_iso3()
  cty_clash <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    "392",    "170",       "JPN",      "Japan wrong id"
  )
  qty_clash <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "392",            "VET",                 "61",       "CAPTURE",                   "Q_tlw",  1955L,   100,    "A"
  )
  td_clash <- withr::local_tempdir()
  .fsp_write_fixture(td_clash, qty_clash, countries = cty_clash)
  testthat::expect_error(
    whep::read_fishstat_production(dir = td_clash),
    class = "whep_fishstat_area_mismatch"
  )

  # All-NA area_code dataset exercises nrow(keys) == 0L branch and resolves label
  qty_de <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "278",            "COD",                 "27",       "CAPTURE",                   "Q_tlw",  1955L,   65,     "A"
  )
  td_de <- withr::local_tempdir()
  .fsp_write_fixture(td_de, qty_de)
  res_de <- whep::read_fishstat_production(dir = td_de)
  testthat::expect_equal(res_de$polity_code, "F77-1949-1990")
  testthat::expect_equal(res_de$polity_source, "polity_label")

  # Unresolved-only dataset with blank Name_En exercises nrow(hits) == 0L & !any(need)
  cty_un <- tibble::tribble(
    ~UN_Code, ~Identifier, ~ISO3_Code, ~Name_En,
    "896",    "252",       "",         "Other NEI",
    "897",    "",          "",         ""
  )
  qty_un <- tibble::tribble(
    ~COUNTRY.UN_CODE, ~SPECIES.ALPHA_3_CODE, ~AREA.CODE, ~PRODUCTION_SOURCE_DET.CODE, ~MEASURE, ~PERIOD, ~VALUE, ~STATUS,
    "896",            "MZZ",                 "51",       "CAPTURE",                   "Q_tlw",  1955L,   5,      "A",
    "897",            "MZZ",                 "51",       "CAPTURE",                   "Q_tlw",  1955L,   7,      "A"
  )
  td_un <- withr::local_tempdir()
  .fsp_write_fixture(td_un, qty_un, countries = cty_un)
  res_un <- whep::read_fishstat_production(dir = td_un)
  testthat::expect_true(all(is.na(res_un$polity_code)))
  testthat::expect_true(all(res_un$coverage_status == "area_unresolved"))
  testthat::expect_equal(attr(res_un, "provenance")$unresolved_tonnes, 12)

  # Mock add_polity_code() to test manual/unmapped mapping_status branches
  testthat::local_mocked_bindings(
    add_polity_code = function(df, ...) {
      dplyr::mutate(
        df,
        polity_code = dplyr::if_else(
          .data$area_code == 110L,
          "JPN-1952-2025",
          NA_character_
        ),
        mapping_status = dplyr::if_else(
          .data$area_code == 110L,
          "manual",
          "unmapped"
        )
      )
    },
    resolve_polity_label = function(x, ...) rep(NA_character_, length(x))
  )
  rows_mock <- tibble::tribble(
    ~year, ~reporter_code, ~area_code, ~reporter_name, ~value,
    1955L, "392",          110L,       "Japan",        100,
    1955L, "604",          170L,       "Peru",         200
  )
  res_mock <- whep:::.fsp_resolve_polities(rows_mock)
  testthat::expect_identical(
    res_mock$coverage_status,
    c("adopted", "area_unresolved")
  )
  testthat::expect_identical(
    res_mock$polity_source,
    c("area_crosswalk", "unresolved")
  )
})

testthat::test_that(".fsp_check_polity_overlap and .fsp_check_containment handle zero, boundary, and transitive edges", {
  # Zero or NA values on second reporter do not trigger double-count abort
  ov_zero <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~coverage_status, ~year, ~value,
    "276",          "DEU-1949-1990", "adopted",        1955L, 700,
    "999",          "DEU-1949-1990", "adopted",        1955L, 0,
    "998",          "DEU-1949-1990", "adopted",        1955L, NA_real_,
    "997",          "DEU-1949-1990", "adopted",        1956L, 50
  )
  testthat::expect_no_error(whep:::.fsp_check_polity_overlap(ov_zero))

  # Empty rows or empty containment table returns typed 0-row overlap tibble
  empty_cnt <- tibble::tibble(
    member_code = character(),
    container_code = character(),
    start_year = integer(),
    end_year = integer()
  )
  out_e1 <- whep:::.fsp_check_containment(ov_zero[0L, ])
  out_e2 <- whep:::.fsp_check_containment(ov_zero, containment = empty_cnt)
  testthat::expect_equal(nrow(out_e1), 0L)
  testthat::expect_equal(nrow(out_e2), 0L)
  testthat::expect_named(
    out_e1,
    c(
      "member_reporter",
      "member_polity",
      "container_reporter",
      "container_polity",
      "year"
    )
  )

  # Transitive containment (A in B, B in C) + half-open [start_year, end_year)
  syn_cnt <- tibble::tribble(
    ~member_code, ~container_code, ~start_year, ~end_year,
    "AAA-1950-1960", "BBB-1950-1960", 1950L,    1960L,
    "BBB-1950-1960", "CCC-1950-1960", 1950L,    1960L
  )
  rows_tr <- tibble::tribble(
    ~reporter_code, ~polity_code,    ~coverage_status, ~year, ~value,
    "001",          "AAA-1950-1960", "adopted",        1950L, 10,
    "003",          "CCC-1950-1960", "adopted",        1950L, 100,
    # Half-open end_year (1960) must NOT warn
    "001",          "AAA-1950-1960", "adopted",        1960L, 10,
    "003",          "CCC-1950-1960", "adopted",        1960L, 100,
    # Zero value in 1955 must NOT warn
    "001",          "AAA-1950-1960", "adopted",        1955L, 0,
    "003",          "CCC-1950-1960", "adopted",        1955L, 100
  )
  testthat::expect_warning(
    ov_tr <- whep:::.fsp_check_containment(rows_tr, containment = syn_cnt),
    class = "whep_fishstat_containment_overlap"
  )
  testthat::expect_equal(nrow(ov_tr), 1L)
  testthat::expect_equal(ov_tr$year, 1950L)
  testthat::expect_equal(ov_tr$member_polity, "AAA-1950-1960")
  testthat::expect_equal(ov_tr$container_polity, "CCC-1950-1960")
})

testthat::test_that("map_fishstat_to_cbs validates schemas, bridge invariants, normalization, and aggregation", {
  # Normalization helper edge cases
  testthat::expect_identical(
    whep:::.fsp_norm_isscaap(c(
      "Herrings, sardines, anchovies",
      "HERRINGS - SARDINES / ANCHOVIES!",
      "   ",
      "",
      NA_character_
    )),
    c(
      "herrings sardines anchovies",
      "herrings sardines anchovies",
      NA_character_,
      NA_character_,
      NA_character_
    )
  )

  # Bundled bridge CSV invariants: 50 groups, 41 classified -> 9 primary CBS,
  # 9 held_scope non-food groups, zero missing keys
  br_pkg <- whep:::.fsp_load_bridge(NULL)
  testthat::expect_equal(nrow(br_pkg), 50L)
  testthat::expect_false(anyNA(br_pkg$isscaap_group))
  testthat::expect_false(anyNA(br_pkg$isscaap_key))
  testthat::expect_equal(sum(br_pkg$bridge_status == "classified"), 41L)
  testthat::expect_equal(sum(br_pkg$bridge_status == "held_scope"), 9L)
  testthat::expect_setequal(
    stats::na.omit(unique(br_pkg$item_cbs_code)),
    c(2761L, 2762L, 2763L, 2764L, 2765L, 2766L, 2767L, 2769L, 2775L)
  )

  # Input schema guards
  testthat::expect_error(
    whep::map_fishstat_to_cbs("not_a_df"),
    class = "whep_fishstat_map_schema"
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(tibble::tibble(isscaap_group = 35L)),
    class = "whep_fishstat_map_schema"
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(tibble::tibble(value = 100)),
    class = "whep_fishstat_map_schema"
  )

  # Bridge validation guards
  base_df <- tibble::tibble(
    year = 1955L,
    polity_code = "PER-1942-2025",
    isscaap_group_name = "HERRINGS - SARDINES, ANCHOVIES",
    value = 50
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(base_df, bridge = "bad"),
    class = "whep_fishstat_map_bridge"
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(
      base_df,
      bridge = tibble::tibble(isscaap_group = 35L)
    ),
    class = "whep_fishstat_map_bridge"
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(
      base_df,
      bridge = tibble::tibble(
        isscaap_group = NA_integer_,
        isscaap_description = "Test",
        item_cbs_code = 2763L
      )
    ),
    class = "whep_fishstat_map_bridge"
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(
      base_df,
      bridge = tibble::tribble(
        ~isscaap_group, ~isscaap_description, ~item_cbs_code,
        35L,            "Shrimps, prawns",    2765L,
        35L,            "Other group",        2763L
      )
    ),
    class = "whep_fishstat_map_bridge"
  )
  testthat::expect_error(
    whep::map_fishstat_to_cbs(
      base_df,
      bridge = tibble::tribble(
        ~isscaap_group, ~isscaap_description, ~item_cbs_code,
        45L,            "Shrimps, prawns",    2765L,
        46L,            "Shrimps - prawns",   2765L
      )
    ),
    class = "whep_fishstat_map_bridge"
  )

  # Custom bridge without classification_status auto-derives status and
  # punctuation-insensitive name match resolves cleanly
  br_custom <- tibble::tribble(
    ~isscaap_group, ~isscaap_description,            ~item_cbs_code,
    35L,            "Herrings, sardines, anchovies", "2763",
    72L,            "Turtles",                       ""
  )
  mapped_c <- testthat::expect_no_warning(
    whep::map_fishstat_to_cbs(base_df, bridge = br_custom)
  )
  testthat::expect_equal(mapped_c$item_cbs_code, 2763L)
  testthat::expect_equal(nrow(attr(mapped_c, "unmapped_report")), 0L)

  # Bridge status edge cases: classified + NA code -> unmapped; held_scope +
  # non-NA code -> forced NA_integer_
  br_edge <- tibble::tribble(
    ~isscaap_group, ~isscaap_description, ~item_cbs_code, ~classification_status,
    1L,             "Broken classified",  NA_integer_,    "classified",
    2L,             "Forced held",        2763L,          "held_scope"
  )
  df_edge <- tibble::tribble(
    ~year, ~polity_code,    ~isscaap_group, ~isscaap_group_name, ~value,
    1955L, "PER-1942-2025", 1L,             "Keep custom label", 10,
    1955L, "PER-1942-2025", 2L,             "Keep held label",   20,
    1955L, "PER-1942-2025", NA_integer_,    NA_character_,       30,
    1955L, "PER-1942-2025", NA_integer_,    NA_character_,       40
  )
  testthat::expect_warning(
    res_edge <- whep::map_fishstat_to_cbs(
      df_edge,
      bridge = br_edge,
      aggregate = FALSE,
      keep_unmapped = TRUE
    ),
    class = "whep_fishstat_unmapped_species"
  )
  testthat::expect_identical(
    res_edge$mapping_status,
    c("unmapped", "held_scope", "unmapped", "unmapped")
  )
  testthat::expect_true(all(is.na(res_edge$item_cbs_code)))
  testthat::expect_true(all(is.na(res_edge$item_cbs_name)))
  testthat::expect_equal(res_edge$isscaap_group_name[1L], "Keep custom label")

  # Multiple observations per CBS item + keep_unmapped = TRUE with aggregate = TRUE
  df_mix <- tibble::tribble(
    ~year, ~polity_code,    ~isscaap_group_name,             ~production_source, ~value,
    1955L, "JPN-1952-2025", "Herrings, sardines, anchovies", "capture",          120,
    1955L, "JPN-1952-2025", "Herrings, sardines, anchovies", "capture",          30,
    1955L, "JPN-1952-2025", "Brown seaweeds",                "aquaculture",      45,
    1955L, "JPN-1952-2025", "Turtles",                       "capture",          5
  )
  res_mix <- whep::map_fishstat_to_cbs(
    df_mix,
    aggregate = TRUE,
    keep_unmapped = TRUE
  )
  testthat::expect_equal(nrow(res_mix), 3L)
  cap_row <- dplyr::filter(res_mix, .data$item_cbs_code == 2763L)
  aq_row <- dplyr::filter(res_mix, .data$item_cbs_code == 2775L)
  testthat::expect_equal(cap_row$value, 150)
  testthat::expect_equal(cap_row$capture_tonnes, 150)
  testthat::expect_equal(cap_row$aquaculture_tonnes, 0)
  testthat::expect_equal(cap_row$n_obs, 2L)
  testthat::expect_equal(aq_row$value, 45)
  testthat::expect_equal(aq_row$capture_tonnes, 0)
  testthat::expect_equal(aq_row$aquaculture_tonnes, 45)
  testthat::expect_equal(sum(res_mix$value), sum(df_mix$value))

  # Missing year/polity_code skips aggregation even with aggregate = TRUE
  no_key <- tibble::tribble(
    ~isscaap_group_name,             ~value,
    "Herrings, sardines, anchovies", 40,
    "Herrings, sardines, anchovies", 60
  )
  res_nk <- whep::map_fishstat_to_cbs(no_key, aggregate = TRUE)
  testthat::expect_equal(nrow(res_nk), 2L)
  testthat::expect_false("n_obs" %in% names(res_nk))

  # 0-row input returns typed 0-row tibble + 0-row unmapped_report, no warning
  empty_in <- df_mix[0L, ]
  res_zero <- testthat::expect_no_warning(whep::map_fishstat_to_cbs(empty_in))
  testthat::expect_equal(nrow(res_zero), 0L)
  testthat::expect_equal(nrow(attr(res_zero, "unmapped_report")), 0L)

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(res_zero, "item_cbs_code")
  pointblank::expect_col_exists(res_zero, "capture_tonnes")
  pointblank::expect_col_exists(res_zero, "aquaculture_tonnes")
  pointblank::expect_col_exists(res_zero, "method_fish_prod")
})

testthat::test_that("map_fishstat_to_cbs preserves capture/aquaculture totals in mixed groups", {
  # Regression for dplyr::summarise() shadowing `.data$value` before computing
  # capture_tonnes and aquaculture_tonnes in mixed-source groups.
  mix_cap_first <- tibble::tribble(
    ~year, ~polity_code,    ~isscaap_group_name,             ~production_source, ~value,
    1955L, "JPN-1952-2025", "Herrings, sardines, anchovies", "capture",          120,
    1955L, "JPN-1952-2025", "Herrings, sardines, anchovies", "aquaculture",      30
  )
  mix_aq_first <- mix_cap_first[c(2L, 1L), ]

  res_cap <- whep::map_fishstat_to_cbs(mix_cap_first, aggregate = TRUE)
  res_aq <- whep::map_fishstat_to_cbs(mix_aq_first, aggregate = TRUE)

  testthat::expect_identical(res_cap, res_aq)
  testthat::expect_equal(res_cap$value, 150)
  testthat::expect_equal(res_cap$capture_tonnes, 120)
  testthat::expect_equal(res_cap$aquaculture_tonnes, 30)
  testthat::expect_equal(res_cap$n_obs, 2L)
  testthat::expect_equal(
    res_cap$capture_tonnes + res_cap$aquaculture_tonnes,
    res_cap$value
  )
  # Preserve exact output column order (`value` before source breakdown).
  val_i <- match("value", names(res_cap))
  cap_i <- match("capture_tonnes", names(res_cap))
  aq_i <- match("aquaculture_tonnes", names(res_cap))
  testthat::expect_identical(c(cap_i, aq_i), c(val_i + 1L, val_i + 2L))

  # 3-row mixed group across multiple row permutations.
  mix_three <- tibble::tribble(
    ~year, ~polity_code,    ~isscaap_group_name,             ~production_source, ~value,
    1960L, "CHN-1949-2025", "Miscellaneous freshwater fishes", "aquaculture",    45,
    1960L, "CHN-1949-2025", "Miscellaneous freshwater fishes", "capture",        100,
    1960L, "CHN-1949-2025", "Miscellaneous freshwater fishes", "capture",        25,
    1960L, "CHN-1949-2025", "Brown seaweeds",                  "capture",        10,
    1960L, "CHN-1949-2025", "Brown seaweeds",                  "aquaculture",    90
  )
  res_three <- whep::map_fishstat_to_cbs(mix_three, aggregate = TRUE)
  res_three_rev <- whep::map_fishstat_to_cbs(
    mix_three[rev(seq_len(nrow(mix_three))), ],
    aggregate = TRUE
  )
  testthat::expect_identical(res_three, res_three_rev)
  testthat::expect_equal(res_three$value, c(170, 100))
  testthat::expect_equal(res_three$capture_tonnes, c(125, 10))
  testthat::expect_equal(res_three$aquaculture_tonnes, c(45, 90))
  testthat::expect_equal(res_three$n_obs, c(3L, 2L))
  testthat::expect_equal(
    res_three$capture_tonnes + res_three$aquaculture_tonnes,
    res_three$value
  )
})

testthat::test_that("map_fishstat_to_cbs rejects missing bridge keys and never NA-matches", {
  obs_na <- tibble::tribble(
    ~year, ~polity_code,    ~isscaap_group_name, ~value,
    1955L, "PER-1942-2025", NA_character_,       100,
    1955L, "PER-1942-2025", "   ",               50
  )
  for (bad_desc in c(NA_character_, "", "   ", "---")) {
    br_bad <- tibble::tibble(
      isscaap_group = 11L,
      isscaap_description = bad_desc,
      item_cbs_code = 2761L,
      classification_status = "classified"
    )
    testthat::expect_error(
      whep::map_fishstat_to_cbs(obs_na, bridge = br_bad),
      class = "whep_fishstat_map_bridge"
    )
  }

  # Defense-in-depth: even if .fsp_join_bridge() sees an NA key in bridge_tbl,
  # na_matches = "never" prevents NA observations from silently matching.
  br_na_key <- tibble::tibble(
    isscaap_group = 11L,
    isscaap_description = NA_character_,
    isscaap_key = NA_character_,
    item_cbs_code = 2761L,
    item_cbs_name = "Freshwater Fish",
    bridge_status = "classified"
  )
  joined_name <- whep:::.fsp_join_bridge(obs_na, br_na_key)
  testthat::expect_true(all(joined_name$mapping_status == "unmapped"))
  testthat::expect_true(all(is.na(joined_name$item_cbs_code)))

  obs_na_grp <- tibble::tibble(
    year = 1955L,
    polity_code = "PER-1942-2025",
    isscaap_group = NA_integer_,
    value = 75
  )
  br_na_grp <- dplyr::mutate(br_na_key, isscaap_group = NA_integer_)
  joined_grp <- whep:::.fsp_join_bridge(obs_na_grp, br_na_grp)
  testthat::expect_identical(joined_grp$mapping_status, "unmapped")
  testthat::expect_true(is.na(joined_grp$item_cbs_code))
})

testthat::test_that("diagnose_pre1961_fish_production validates args, walks multi-hop/reverse lineage, and handles empty inputs", {
  fs_min <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~mapping_status, ~value,
    1950L, "VNM-1887-1954", 2761L,          "mapped",        80,
    1955L, "F237-1954-1975", 2761L,         "mapped",        120,
    1961L, "F237-1954-1975", 2761L,         "mapped",        150,
    1950L, "VNM-1887-1954", 2761L,          "held_scope",    999,
    1955L, NA_character_,   2762L,          "mapped",        25,
    1961L, "F237-1954-1975", 2762L,         "mapped",        0
  )
  cbs_prod <- tibble::tribble(
    ~year, ~polity_code,     ~item_cbs_code, ~production,
    1961L, "F237-1954-1975", 2761L,          100,
    1961L, "F237-1954-1975", 2761L,          60,
    1961L, "PER-1942-2025",  2763L,          500
  )

  # Argument and schema guards
  testthat::expect_error(
    whep::diagnose_pre1961_fish_production(
      fs_min,
      cbs_prod,
      pre_years = integer(0)
    ),
    class = "whep_fishstat_prod_invalid_years"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_production(
      fs_min,
      cbs_prod,
      anchor_year = c(1960L, 1961L)
    ),
    class = "whep_fishstat_diag_args"
  )
  for (bad_top in list(0, -1, NA_real_, "5", c(2, 5))) {
    testthat::expect_error(
      whep::diagnose_pre1961_fish_production(
        fs_min,
        cbs_prod,
        top_n = bad_top
      ),
      class = "whep_fishstat_diag_args"
    )
  }
  testthat::expect_error(
    whep::diagnose_pre1961_fish_production("bad", cbs_prod),
    class = "whep_fishstat_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_production(fs_min, "bad"),
    class = "whep_fishstat_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_production(
      fs_min,
      dplyr::select(cbs_prod, -"production")
    ),
    class = "whep_fishstat_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_pre1961_fish_production(
      fs_min,
      cbs_prod,
      baseline = tibble::tibble(year = 1950L)
    ),
    class = "whep_fishstat_diag_schema"
  )

  # Reverse predecessor walk (VNM-1887-1954 -> F237-1954-1975), duplicate
  # cbs_anchor aggregation, production column, mapping_status filtering,
  # synthesized coverage_status, and top_n = Inf.
  diag <- whep::diagnose_pre1961_fish_production(
    fs_min,
    cbs_prod,
    pre_years = c(1950L, 1955L),
    anchor_year = 1961L,
    top_n = Inf
  )
  testthat::expect_true(diag$summary$mass_conserved)
  # held_scope 999 excluded; pre total = 80 + 120 + 25 = 225
  testthat::expect_equal(diag$summary$world_fishstat_pre_total_t, 225)
  testthat::expect_equal(diag$summary$world_unresolved_pre_t, 25)
  testthat::expect_equal(diag$summary$world_cbs_anchor_t, 660)
  vnm_row <- dplyr::filter(
    diag$by_polity,
    .data$anchor_polity_code == "F237-1954-1975"
  )
  testthat::expect_equal(vnm_row$fishstat_pre_total_t, 200)
  testthat::expect_equal(vnm_row$cbs_anchor_t, 160)
  testthat::expect_match(vnm_row$polity_codes_observed, "VNM-1887-1954")
  # Polity only in cbs_anchor has NA ratio_start_to_anchor (fs_a == 0)
  per_row <- dplyr::filter(
    diag$by_polity,
    .data$anchor_polity_code == "PER-1942-2025"
  )
  testthat::expect_equal(per_row$cbs_anchor_t, 500)
  testthat::expect_true(is.na(per_row$ratio_start_to_anchor))

  # Direct lineage walk unit checks: reverse predecessor, multi-hop, unknown
  pol_df <- as.data.frame(whep::polities[, c(
    "polity_code",
    "start_year",
    "end_year",
    "predecessor",
    "successor"
  )])
  testthat::expect_identical(
    whep:::.fsp_walk_to_anchor(
      "VNM-1887-1954",
      "F237-1954-1975",
      1961L,
      pol_df
    ),
    "F237-1954-1975"
  )
  testthat::expect_identical(
    whep:::.fsp_walk_to_anchor("ANG-1800-1890", "ANG-1905-1975", 1961L, pol_df),
    "ANG-1905-1975"
  )
  testthat::expect_identical(
    whep:::.fsp_walk_to_anchor(
      "NOPE-1900-1950",
      "USA-1959-2025",
      1961L,
      pol_df
    ),
    "NOPE-1900-1950"
  )

  # Empty anchor + all-unresolved FishStat exercises .fsp_empty_polity_diag()
  fs_unres <- tibble::tribble(
    ~year, ~polity_code,  ~item_cbs_code, ~value,
    1950L, NA_character_, 2761L,          40
  )
  cbs_empty <- cbs_prod[0L, ]
  diag_u <- whep::diagnose_pre1961_fish_production(
    fs_unres,
    cbs_empty,
    pre_years = 1950L:1951L,
    anchor_year = 1961L
  )
  testthat::expect_equal(nrow(diag_u$by_polity), 0L)
  testthat::expect_equal(diag_u$summary$unresolved_pre_share, 1)
  testthat::expect_true(is.na(diag_u$summary$anchor_ratio))
  testthat::expect_true(is.na(diag_u$summary$world_pre_ratio))
  testthat::expect_true(diag_u$summary$mass_conserved)

  # Completely 0-row inputs
  diag_0 <- whep::diagnose_pre1961_fish_production(
    fs_unres[0L, ],
    cbs_empty,
    pre_years = 1950L:1951L,
    anchor_year = 1961L
  )
  testthat::expect_equal(nrow(diag_0$by_polity), 0L)
  testthat::expect_equal(diag_0$summary$world_fishstat_pre_total_t, 0)
  testthat::expect_equal(diag_0$summary$unresolved_pre_share, 0)
  testthat::expect_true(diag_0$summary$mass_conserved)
})

testthat::test_that("diagnose_pre1961_fish_production rejects 32-bit overflow pre_years", {
  fs <- tibble::tibble(
    year = 1955L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2761L,
    value = 100
  )
  anc <- tibble::tibble(
    year = 1961L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2761L,
    element = "production",
    value = 100
  )
  for (bad_yr in c(3e9, -3e9)) {
    testthat::expect_no_warning(testthat::expect_error(
      whep::diagnose_pre1961_fish_production(fs, anc, pre_years = bad_yr),
      class = "whep_fishstat_prod_invalid_years"
    ))
  }
})
