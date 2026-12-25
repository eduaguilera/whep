# test_datasets.R — tests for package data consistency

# -- default_destiny values ----------------------------------------------------

test_that("items_full has correct default_destiny for non-food items", {
  items <- whep::items_full

  fodder <- items |>
    dplyr::filter(item_cbs_code %in% c(2000, 2001, 2002, 2003))
  expect_true(all(fodder$default_destiny == "Feed", na.rm = TRUE))

  ethanol <- items |> dplyr::filter(item_cbs_code == 2659)
  expect_true(all(ethanol$default_destiny == "Other_uses", na.rm = TRUE))

  tobacco <- items |> dplyr::filter(item_cbs_code == 2671)
  expect_true(all(tobacco$default_destiny == "Other_uses", na.rm = TRUE))

  cotton <- items |> dplyr::filter(item_cbs_code == 2661)
  expect_true(all(cotton$default_destiny == "Other_uses", na.rm = TRUE))

  rubber <- items |> dplyr::filter(item_cbs_code == 2672)
  expect_true(all(rubber$default_destiny == "Other_uses", na.rm = TRUE))

  wool <- items |> dplyr::filter(item_cbs_code == 2746)
  expect_true(all(wool$default_destiny == "Other_uses", na.rm = TRUE))
})

test_that("no crop residue defaults to Food (whep#1134)", {
  # Straw, other crop residues and firewood are never eaten by people. The
  # residue rows `.residue_cbs_elements()` builds book whatever is not fed on
  # `other_uses`, so the default destiny of the unexplained residual must be
  # the same column, not `food`.
  residues <- whep::items_full |>
    dplyr::filter(group == "Crop residues")

  expect_setequal(residues$item_cbs_code, c(2105, 2106, 2107))
  expect_equal(unique(residues$default_destiny), "Other_uses")
})

test_that("hides and skins and silk default to Other_uses (whep#1207)", {
  # Hides and skins are a leather commodity, not human food; they used to
  # default to `Food`, booking unexplained supply as food. Wool and silk are
  # the precedent.
  items <- whep::items_full |>
    dplyr::filter(item_cbs_code %in% c(2746, 2747, 2748))
  expect_equal(nrow(items), 3)
  expect_true(all(items$default_destiny == "Other_uses"))
})

test_that("every oilseed cake defaults to Feed (whep#1066)", {
  # Oilseed cake is the solid residue of oil extraction and is traded as
  # feed. Five of the nine used to default to `Food`.
  cakes <- whep::items_full |>
    dplyr::filter(comm_group == "Oil cakes")

  expect_equal(nrow(cakes), 9)
  expect_setequal(
    cakes$item_cbs_code,
    c(2590, 2591, 2592, 2593, 2594, 2595, 2596, 2597, 2598)
  )
  expect_equal(unique(cakes$default_destiny), "Feed")
})


# -- polity coverage -----------------------------------------------------------

test_that("polities includes promoted FAOSTAT-reporting countries", {
  pol <- whep::polities
  promoted <- c(
    "ATG",
    "BHS",
    "BRB",
    "BTN",
    "COM",
    "FJI",
    "GRD",
    "MAC",
    "MHL",
    "FSM",
    "NCL",
    "NRU",
    "PRI",
    "PYF",
    "SYC",
    "SLB",
    "TON",
    "TUV"
  )
  for (code in promoted) {
    expect_true(
      code %in% pol$iso3_code,
      info = paste(code, "should be a standalone polity")
    )
  }
  expect_gte(nrow(pol), 560L)
})

test_that("polity_area_crosswalk maps promoted countries to real polities", {
  crosswalk <- whep::polity_area_crosswalk

  btn <- crosswalk |>
    dplyr::filter(area_iso3c == "BTN", mapping_status == "matched")
  expect_true(nrow(btn) > 0)
  expect_true(any(grepl("^BTN-", btn$polity_code)))

  com <- crosswalk |>
    dplyr::filter(area_iso3c == "COM", mapping_status == "matched")
  expect_true(nrow(com) > 0)
  expect_true(any(grepl("^COM-", com$polity_code)))
})

test_that("CBS and FABIO area codes map to polity database rows", {
  crosswalk <- whep::polity_area_crosswalk

  cbs_unmapped <- crosswalk |>
    dplyr::filter(
      .data$cbs %in% TRUE,
      .data$mapping_status == "unmapped"
    ) |>
    dplyr::distinct(.data$area_code, .data$area_name)

  fabio_unmapped <- crosswalk |>
    dplyr::filter(
      !is.na(.data$fabio_code),
      .data$mapping_status == "unmapped"
    ) |>
    dplyr::distinct(.data$area_code, .data$area_name)

  expect_equal(nrow(cbs_unmapped), 0L)
  # Only the 12 uninhabited / adjustment codes (cbs == FALSE, fabio_code == 999)
  # have no real polity in whep-polities once fabio_row_fold is retired.
  expect_setequal(
    fabio_unmapped$area_code,
    c(24L, 30L, 31L, 34L, 92L, 111L, 139L, 152L, 232L, 242L, 252L, 254L)
  )

  aggregate_codes <- crosswalk |>
    dplyr::filter(.data$area_code %in% c(15L, 151L, 901:906, 999L)) |>
    dplyr::distinct(.data$area_code, .data$polity_code, .data$has_geometry)

  expect_equal(nrow(aggregate_codes), 9L)
  expect_true(all(!is.na(aggregate_codes$polity_code)))
  expect_true(all(aggregate_codes$has_geometry))

  fabio_row_sources <- crosswalk |>
    dplyr::filter(.data$area_code %in% c(30L, 69L, 152L, 252L, 254L, 299L)) |>
    dplyr::distinct(
      .data$area_code,
      .data$fabio_code,
      .data$polity_area_code,
      .data$polity_code,
      .data$mapping_source,
      .data$has_geometry
    )

  expect_true(all(fabio_row_sources$fabio_code == 999L))
  expect_true(all(
    fabio_row_sources$polity_area_code == fabio_row_sources$area_code
  ))

  mapped <- fabio_row_sources[
    fabio_row_sources$mapping_source == "upstream_map",
  ]
  expect_setequal(mapped$area_code, c(69L, 299L))
  expect_setequal(mapped$polity_code, c("GUF-1946-2025", "PSE-1948-2025"))
  expect_true(all(mapped$has_geometry))

  unmapped_row <- fabio_row_sources[is.na(fabio_row_sources$polity_code), ]
  expect_setequal(unmapped_row$area_code, c(30L, 152L, 252L, 254L))
})


# -- the fabio_code rule and its exceptions (issue #556) -----------------------

# `fabio_code` is not merely a fact about FABIO: `polity_area_code` is derived
# from it, so it is also the instruction saying which bucket an area's rows are
# summed into. The rule it follows is exact -- own code for a `cbs` reporter,
# 999 otherwise -- which is what makes its seven exceptions readable, and what
# makes four of them a contradiction rather than a convention.

test_that("polity_area_crosswalk sets fabio_code from cbs, with seven exceptions", {
  regions <- whep::polity_area_crosswalk |>
    dplyr::filter(!is.na(.data$area_code), !(.data$area_code %in% 901L:906L)) |>
    dplyr::distinct(
      code = as.integer(.data$area_code),
      .data$cbs,
      fabio_code = as.integer(.data$fabio_code)
    )

  exceptions <- tibble::tribble(
    ~code, ~fabio_code,
    62L,   238L,
    153L,  999L,
    154L,  999L,
    209L,  999L,
    212L,  999L,
    276L,  206L,
    277L,  206L
  )

  reporters <- regions |> dplyr::filter(.data$cbs %in% TRUE)
  expect_equal(nrow(reporters), 202L)

  mismatched <- reporters |>
    dplyr::filter(
      is.na(.data$fabio_code) | .data$fabio_code != .data$code
    ) |>
    dplyr::transmute(
      code = as.integer(.data$code),
      fabio_code = as.integer(.data$fabio_code)
    ) |>
    dplyr::arrange(.data$code)

  expect_equal(mismatched, exceptions)

  kept <- regions |>
    dplyr::filter(
      !.data$cbs %in% TRUE,
      !is.na(.data$fabio_code),
      .data$fabio_code == .data$code
    )
  expect_equal(nrow(kept), 0L)
})


# -- area label encoding (issue #399) ------------------------------------------

# No area label in a published table may be mojibake. Three territory names
# shipped corrupt across eight cells: Curacao (area 279) in three columns of
# regions_full and polity_area_crosswalk, Cote d'Ivoire (area 107) in four
# columns of regions_full and polities_cats, and "Netherlands Antilles /
# Curacao" (area 151) in one. Each was the UTF-8 bytes of the accented letter
# decoded as a pair of Latin-1 characters in the vendored harmonization CSVs, now
# repaired on read in data-raw/_labels.R.
#
# Swept across every character column rather than a list of label columns,
# because a repair aimed at label columns alone fixes area 279's `name` and
# leaves the identical corruption in `iea`, `water_area` and `Lassaletta`.
# Mojibake is never wanted in any string column, so the rule is the column's
# type.
#
# It was not costing a join, and that was checked rather than assumed: no alias
# resolves on either spelling of Curacao. It was a latent trap all the same,
# because area 279's FAOSTAT_name is NA, so the corrupt `name` was the only label
# it had -- an alias added later under the correct spelling would have missed in
# silence.
test_that("published area tables carry no mojibake in any label", {
  tables <- c(
    "polity_regions",
    "polity_area_crosswalk",
    "polities"
  )
  offenders <- character(0)
  checked <- 0L
  for (nm in tables) {
    d <- get(nm, envir = asNamespace("whep"))
    for (col in names(d)[vapply(d, is.character, logical(1))]) {
      checked <- checked + 1L
      # Every Latin-1-decoded UTF-8 byte pair opens with U+00C3.
      hits <- unique(grep("\u00c3", d[[col]], value = TRUE))
      if (length(hits) > 0L) {
        offenders <- c(
          offenders,
          paste0(
            nm,
            "$",
            col,
            " (",
            paste(utils::head(hits, 3), collapse = ", "),
            ")"
          )
        )
      }
    }
  }
  # Non-vacuous: zero character columns would make the loop prove nothing.
  expect_gt(checked, 20L)
  expect_equal(
    length(offenders),
    0L,
    info = paste("mojibake in area labels:", paste(offenders, collapse = "; "))
  )

  # And the repaired names read correctly, so a repair that silently stopped
  # working fails here instead of reverting to a corrupt string nobody reads.
  crosswalk <- whep::polity_area_crosswalk
  expect_true(
    "Cura\u00e7ao" %in% crosswalk$area_name[which(crosswalk$area_code == 279L)]
  )
  expect_true(
    "C\u00f4te d'Ivoire" %in%
      crosswalk$area_name[which(crosswalk$area_code == 107L)]
  )
})


# -- source_flags.csv consistency ----------------------------------------------

test_that("source_flags.csv covers all source labels used in code", {
  flags <- readr::read_csv(
    system.file("extdata", "source_flags.csv", package = "whep"),
    show_col_types = FALSE
  )

  required <- c(
    "FAOSTAT_prod",
    "EuropeAgriDB",
    "fill_linear",
    "imputed_yield",
    "imputed_cbs_ratio",
    "LUH2_cropland",
    "LUH2_agriland",
    "LUH2_grassland",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_FBS_Old_scaled",
    "FAOSTAT_FBS_New_rebased",
    "FAOSTAT_FBS_Old_rebased",
    "FAOSTAT_CBS",
    "FAOSTAT_trade",
    "fishstat_trade"
  )

  for (src in required) {
    expect_true(
      src %in% flags$source,
      info = paste(src, "must be documented in source_flags.csv")
    )
  }
})


# -- livestock coefficient dataset integrity -----------------------------------

# Helper: assert a dataset is a non-empty tibble with the
# expected columns, all of the correct type, and no generic
# column names from bad Excel parsing.
assert_clean_tibble <- function(obj, name, expected_cols, min_rows = 1L) {
  expect_true(
    tibble::is_tibble(obj),
    info = paste(name, "must be a tibble")
  )
  expect_gte(
    nrow(obj),
    min_rows,
    label = paste(name, "row count")
  )
  for (col in expected_cols) {
    expect_true(
      col %in% names(obj),
      info = paste(name, "missing column:", col)
    )
  }
  # No generic Excel-parsed column names
  bad <- grep(
    "^x\\d+$|^\\.\\.\\.\\d+$|^V\\d+$",
    names(obj)
  )
  expect_true(
    length(bad) == 0L,
    info = paste(
      name,
      "has generic column names:",
      paste(names(obj)[bad], collapse = ", ")
    )
  )
  # No list columns (Excel parsing artifact)
  list_cols <- names(obj)[vapply(obj, is.list, logical(1))]
  expect_true(
    length(list_cols) == 0L,
    info = paste(name, "has list columns:", paste(list_cols, collapse = ", "))
  )
  # No all-NA columns (sign of failed parsing)
  all_na <- names(obj)[
    vapply(obj, function(x) all(is.na(x)), logical(1))
  ]
  expect_true(
    length(all_na) == 0L,
    info = paste(name, "has all-NA columns:", paste(all_na, collapse = ", "))
  )
  # No character columns that are secretly numeric
  char_cols <- names(obj)[vapply(obj, is.character, logical(1))]
  for (cc in char_cols) {
    vals <- obj[[cc]][!is.na(obj[[cc]])]
    if (length(vals) == 0L) {
      next
    }
    numeric_share <- mean(grepl(
      "^-?[0-9]+(\\.[0-9]+)?([eE][+-]?[0-9]+)?$",
      vals
    ))
    expect_true(
      numeric_share < 0.5,
      info = paste0(
        name,
        "$",
        cc,
        " is character but ",
        round(numeric_share * 100),
        "% of values look numeric"
      )
    )
  }
}

# Helper: assert numeric columns contain only numeric values
# (not character strings that look numeric).
assert_numeric_cols <- function(obj, name, cols) {
  for (col in cols) {
    expect_true(
      is.numeric(obj[[col]]),
      info = paste(name, "column", col, "must be numeric")
    )
  }
}


test_that("gleam_field_operation_ef is a clean tibble", {
  obj <- whep::gleam_field_operation_ef
  assert_clean_tibble(
    obj,
    "gleam_field_operation_ef",
    c(
      "material_number",
      "material",
      "emission_factor_kg_co2eq_ha",
      "species_group"
    ),
    min_rows = 50L
  )
  expect_equal(ncol(obj), 4L)
  assert_numeric_cols(
    obj,
    "gleam_field_operation_ef",
    c("material_number", "emission_factor_kg_co2eq_ha")
  )
  expect_setequal(
    unique(obj$species_group),
    c("ruminant", "monogastric")
  )
  # No duplicate material within a species group
  dupes <- obj |>
    dplyr::count(material_number, species_group) |>
    dplyr::filter(n > 1L)
  expect_equal(nrow(dupes), 0L, info = "duplicate materials")
  # Emission factors must be non-negative
  expect_true(
    all(obj$emission_factor_kg_co2eq_ha >= 0, na.rm = TRUE)
  )
})

test_that("gleam_mechanization_levels is a clean tibble", {
  obj <- whep::gleam_mechanization_levels
  assert_clean_tibble(
    obj,
    "gleam_mechanization_levels",
    c(
      "country",
      "continent",
      "region",
      "feed_material",
      "mechanization_level",
      "species_group"
    ),
    min_rows = 5000L
  )
  expect_equal(ncol(obj), 6L)
  assert_numeric_cols(
    obj,
    "gleam_mechanization_levels",
    "mechanization_level"
  )
  expect_setequal(
    unique(obj$species_group),
    c("ruminant", "monogastric")
  )
  # No duplicate country + feed_material within species group
  dupes <- obj |>
    dplyr::count(country, feed_material, species_group) |>
    dplyr::filter(n > 1L)
  expect_equal(nrow(dupes), 0L, info = "duplicate keys")
  # Both species groups have multiple countries
  n_per_group <- obj |>
    dplyr::summarise(
      n = dplyr::n_distinct(country),
      .by = species_group
    )
  expect_true(all(n_per_group$n > 100L))
})

test_that("gleam_processing_transport_ef is a clean tibble", {
  obj <- whep::gleam_processing_transport_ef
  assert_clean_tibble(
    obj,
    "gleam_processing_transport_ef",
    c(
      "material_number",
      "material",
      "processing_g_co2eq_kg_dm",
      "transport_g_co2eq_kg_dm",
      "species_group"
    ),
    min_rows = 50L
  )
  expect_equal(ncol(obj), 5L)
  assert_numeric_cols(
    obj,
    "gleam_processing_transport_ef",
    c(
      "material_number",
      "processing_g_co2eq_kg_dm",
      "transport_g_co2eq_kg_dm"
    )
  )
  expect_setequal(
    unique(obj$species_group),
    c("ruminant", "monogastric")
  )
  # No NAs — asterisk-footnoted values must be parsed
  expect_true(
    all(!is.na(obj$processing_g_co2eq_kg_dm)),
    info = "processing EFs must not be NA"
  )
  expect_true(
    all(!is.na(obj$transport_g_co2eq_kg_dm)),
    info = "transport EFs must not be NA"
  )
})

test_that("gleam_crop_residue_nitrogen is a clean tibble", {
  obj <- whep::gleam_crop_residue_nitrogen
  assert_clean_tibble(
    obj,
    "gleam_crop_residue_nitrogen",
    c(
      "material_number",
      "material",
      "n_ag",
      "rbg_bio",
      "n_bg",
      "species_group"
    ),
    min_rows = 50L
  )
  expect_equal(ncol(obj), 6L)
  assert_numeric_cols(
    obj,
    "gleam_crop_residue_nitrogen",
    c("material_number", "n_ag", "rbg_bio", "n_bg")
  )
  expect_setequal(
    unique(obj$species_group),
    c("ruminant", "monogastric")
  )
  # Nitrogen values should be non-negative
  expect_true(all(obj$n_ag >= 0, na.rm = TRUE))
  expect_true(all(obj$n_bg >= 0, na.rm = TRUE))
})

test_that("gleam_fracremove is a clean tibble", {
  obj <- whep::gleam_fracremove
  assert_clean_tibble(
    obj,
    "gleam_fracremove",
    c("country", "continent", "region", "fracremove"),
    min_rows = 10L
  )
  expect_equal(ncol(obj), 4L)
  assert_numeric_cols(
    obj,
    "gleam_fracremove",
    "fracremove"
  )
  expect_true(all(obj$fracremove > 0 & obj$fracremove < 1))
  # Each country appears only once
  expect_equal(
    length(unique(obj$country)),
    nrow(obj),
    info = "country must be unique"
  )
})

test_that("gleam_energy_use_ef is a clean tibble", {
  obj <- whep::gleam_energy_use_ef
  assert_clean_tibble(
    obj,
    "gleam_energy_use_ef",
    c(
      "species",
      "herd",
      "grouping",
      "grouping_scheme",
      "system",
      "climate",
      "energy_type",
      "denominator",
      "emission_factor"
    ),
    min_rows = 100L
  )
  expect_equal(ncol(obj), 9L)
  assert_numeric_cols(
    obj,
    "gleam_energy_use_ef",
    "emission_factor"
  )
  expect_setequal(
    unique(obj$energy_type),
    c("embedded", "direct")
  )
  expect_setequal(
    unique(obj$grouping_scheme),
    c("development3", "region5", "detailed15")
  )
  expect_setequal(
    unique(obj$denominator),
    c("lw", "milk", "egg")
  )
  expected_species <- c(
    "cattle",
    "buffalo",
    "small_ruminants",
    "pigs",
    "chickens",
    "large_ruminants"
  )
  expect_true(all(obj$species %in% expected_species))
  # All species are present (no silently dropped table)
  expect_setequal(unique(obj$species), expected_species)
  # Both energy types have multiple species
  species_per_type <- obj |>
    dplyr::summarise(
      n = dplyr::n_distinct(species),
      .by = energy_type
    )
  expect_true(all(species_per_type$n >= 3L))
  # Footnote-derived rows: meat cattle embedded is half of dairy cattle.
  dairy <- obj |>
    dplyr::filter(
      species == "cattle",
      herd == "dairy",
      energy_type == "embedded"
    )
  meat <- obj |>
    dplyr::filter(
      species == "cattle",
      herd == "non_dairy",
      energy_type == "embedded"
    )
  joined <- dplyr::inner_join(
    dairy,
    meat,
    by = c("grouping", "system", "climate"),
    suffix = c("_dairy", "_meat")
  )
  expect_equal(joined$emission_factor_meat, joined$emission_factor_dairy * 0.5)
  # Emission factors must be non-negative and fully resolved (this catches the
  # middle-dot notation parsing failure for pigs and chickens).
  expect_true(all(obj$emission_factor >= 0))
  expect_false(any(is.na(obj$emission_factor)))
  # No footnote text in grouping column
  expect_false(
    any(grepl("^a\\s", obj$grouping)),
    info = "footnote rows must be filtered out"
  )
})

test_that("gleam_geographic_hierarchy has correct types", {
  obj <- whep::gleam_geographic_hierarchy
  assert_clean_tibble(
    obj,
    "gleam_geographic_hierarchy",
    c(
      "iso3",
      "country",
      "continent",
      "faostat_region",
      "gleam_region",
      "eu27",
      "oecd",
      "reporting_polity_code",
      "reporting_polity_name"
    ),
    min_rows = 200L
  )
  expect_equal(ncol(obj), 9L)
  expect_true(
    is.integer(obj$eu27),
    info = "eu27 must be integer, not character"
  )
  expect_true(
    is.integer(obj$oecd),
    info = "oecd must be integer, not character"
  )
  expect_true(all(obj$eu27 %in% c(0L, 1L)))
  expect_true(all(obj$oecd %in% c(0L, 1L)))
  # ISO3 codes should be unique and 3 characters
  expect_equal(
    length(unique(obj$iso3)),
    nrow(obj),
    info = "iso3 must be unique"
  )
  expect_true(
    all(nchar(obj$iso3) == 3L),
    info = "iso3 must be 3 characters"
  )
  # No footnotes leaked in as data rows
  expect_false(
    any(grepl("^http|^Source|^List", obj$iso3)),
    info = "footnote rows must be filtered out"
  )
})

test_that("gleam_geographic_hierarchy oecd is exactly the 38 Members", {
  # whep#574: the workbook flags Comoros as OECD, and the flag is not decorative
  # -- `.energy_country_grouping()` reads it for two of the three GLEAM schemes,
  # so it priced Comoros' meat at OECD energy intensity (up to +129%).
  # `data-raw/livestock_coefficients.R` corrects the column against the OECD's
  # own membership list; this is the gate on that, because `livestock_coefs` is
  # one of the seven datasets `test_data_raw_freshness.R` cannot rebuild.
  obj <- whep::gleam_geographic_hierarchy
  expect_setequal(obj$iso3[obj$oecd == 1L], oecd_members_iso3())
  expect_equal(sum(obj$oecd), 38L)
  expect_equal(obj$oecd[obj$iso3 == "COM"], 0L)
  # The EU27 column beside it is untouched and already correct, which is part of
  # why the OECD cell reads as a data-entry slip rather than a GLEAM grouping
  # that merely borrows the name.
  expect_equal(sum(obj$eu27), 27L)
})

test_that("gleam_crop_residue_params is a clean tibble", {
  obj <- whep::gleam_crop_residue_params
  assert_clean_tibble(
    obj,
    "gleam_crop_residue_params",
    c("crop", "dry_matter_pct", "slope", "intercept"),
    min_rows = 15L
  )
  expect_equal(ncol(obj), 4L)
  assert_numeric_cols(
    obj,
    "gleam_crop_residue_params",
    c("dry_matter_pct", "slope", "intercept")
  )
})

test_that("gleam_feed_composition is a clean tibble", {
  obj <- whep::gleam_feed_composition
  assert_clean_tibble(
    obj,
    "gleam_feed_composition",
    c(
      "feed_group",
      "feed_type",
      "gleam_region",
      "feed_use_efficiency"
    ),
    min_rows = 15L
  )
  expect_equal(ncol(obj), 4L)
  assert_numeric_cols(
    obj,
    "gleam_feed_composition",
    "feed_use_efficiency"
  )
  expect_setequal(
    unique(obj$feed_type),
    c("mixed", "grassland", "all production systems")
  )
  man_path <- testthat::test_path(
    "..",
    "..",
    "man",
    "gleam_feed_composition.Rd"
  )
  if (file.exists(man_path)) {
    rd_text <- paste(readLines(man_path, warn = FALSE), collapse = " ")
    expect_true(
      stringr::str_detect(rd_text, stringr::fixed("all production systems"))
    )
  }
})

test_that("gleam_feed_digestibility is a clean tibble", {
  obj <- whep::gleam_feed_digestibility
  assert_clean_tibble(
    obj,
    "gleam_feed_digestibility",
    c(
      "number",
      "material",
      "gross_energy_mj_kg",
      "n_content_g_kg",
      "digestibility_pct"
    ),
    min_rows = 20L
  )
  expect_equal(ncol(obj), 5L)
  assert_numeric_cols(
    obj,
    "gleam_feed_digestibility",
    c("gross_energy_mj_kg", "n_content_g_kg", "digestibility_pct")
  )
})

test_that("gleam_feed_conversion_ratios is a clean tibble", {
  obj <- whep::gleam_feed_conversion_ratios
  assert_clean_tibble(
    obj,
    "gleam_feed_conversion_ratios",
    c(
      "number",
      "material",
      "gross_energy_j_kg",
      "n_content_g_kg",
      "me_chicken_j_kg",
      "me_pigs_j_kg",
      "digestibility_pct"
    ),
    min_rows = 30L
  )
  expect_equal(ncol(obj), 7L)
  assert_numeric_cols(
    obj,
    "gleam_feed_conversion_ratios",
    c("gross_energy_j_kg", "n_content_g_kg")
  )
})

test_that("gleam_dressing_percentages is a clean tibble", {
  obj <- whep::gleam_dressing_percentages
  assert_clean_tibble(
    obj,
    "gleam_dressing_percentages",
    c(
      "species",
      "production_system",
      "cohort",
      "gleam_region",
      "dressing_percent"
    ),
    min_rows = 100L
  )
  expect_equal(ncol(obj), 6L)
  assert_numeric_cols(
    obj,
    "gleam_dressing_percentages",
    "dressing_percent"
  )
  # A dressing percentage (carcass / live weight) is strictly positive. GLEAM
  # S.9.1 prints 0 for Monaco pigs as a "no value" placeholder; stored as a
  # number it dragged the Western Europe pig mean from 75.3 to 73.1 (whep#1572).
  non_na <- obj$dressing_percent[!is.na(obj$dressing_percent)]
  expect_true(all(non_na > 0 & non_na <= 100))
  # Has both regional (country = NA) and country-specific rows
  expect_true(any(is.na(obj$country)))
  expect_true(any(!is.na(obj$country)))
})

test_that("gleam_livestock_categories is a clean tibble", {
  obj <- whep::gleam_livestock_categories
  assert_clean_tibble(
    obj,
    "gleam_livestock_categories",
    c("species", "production_system", "cohort", "description"),
    min_rows = 20L
  )
})

test_that("gleam_enteric_params is a clean tibble", {
  obj <- whep::gleam_enteric_params
  assert_clean_tibble(
    obj,
    "gleam_enteric_params",
    c("species", "system", "ym_percent"),
    min_rows = 5L
  )
  assert_numeric_cols(
    obj,
    "gleam_enteric_params",
    "ym_percent"
  )
})

test_that("gleam_mms_shares is a clean tibble", {
  obj <- whep::gleam_mms_shares
  assert_clean_tibble(
    obj,
    "gleam_mms_shares",
    c("region", "species", "system", "mms", "share_percent"),
    min_rows = 10L
  )
  assert_numeric_cols(
    obj,
    "gleam_mms_shares",
    "share_percent"
  )
})

test_that("the placeholder half keeps its whep#921 values", {
  # `source == "placeholder"` is the unsourced table WHEP shipped before the
  # GLEAM 2.0 ingest (whep#958), kept selectable through the `mms_shares`
  # engine option so pre-ingest values stay reproducible. It must not drift:
  # these are the same expectations, arithmetic included, that locked the
  # whole table before whep#958, so a failure here means the retained half
  # moved rather than the ingest landing beside it.
  #
  # The arithmetic is deliberately the table's own and not the engine's
  # crosswalk: the Poultry EF3 of 0.005 is the `dplyr::coalesce()` default
  # here, because `mms_type` "Poultry Manure" and "Anaerobic Lagoon" match no
  # row of `ipcc_2019_n2o_ef_direct` by name.
  mms <- whep::regional_mms_distribution |>
    dplyr::filter(.data$source == "placeholder")
  temperate_mcf <- whep::climate_mcf |>
    dplyr::filter(.data$climate_zone == "Temperate") |>
    dplyr::select("mms_type", "mcf_percent")
  ef3 <- whep::ipcc_2019_n2o_ef_direct |>
    dplyr::rename(mms_type = "system", ef3 = "ef_kg_n2o_n_per_kg_n")

  effective <- mms |>
    dplyr::left_join(temperate_mcf, by = "mms_type") |>
    dplyr::left_join(ef3, by = "mms_type") |>
    dplyr::mutate(
      mcf_percent = dplyr::coalesce(.data$mcf_percent, 2),
      ef3 = dplyr::coalesce(.data$ef3, 0.005)
    ) |>
    dplyr::summarise(
      share_total = sum(.data$fraction),
      weighted_mcf = sum(.data$fraction * .data$mcf_percent / 100),
      weighted_ef3 = sum(.data$fraction * .data$ef3),
      .by = c("region", "species")
    ) |>
    dplyr::arrange(.data$species, .data$region)

  expected <- tibble::tribble(
    ~region,           ~species,          ~weighted_mcf, ~weighted_ef3,
    "Global",          "Buffalo",         0.01450,       0.00950,
    "Global",          "Camels",          0.01500,       0.01000,
    "Global",          "Cattle",          0.07225,       0.00730,
    "Latin America",   "Cattle",          0.03450,       0.00885,
    "North America",   "Cattle",          0.15600,       0.00530,
    "Western Europe",  "Cattle",          0.14300,       0.00495,
    "Global",          "Goats",           0.01500,       0.01000,
    "Global",          "Horses",          0.02000,       0.00900,
    "Global",          "Mules and Asses", 0.01500,       0.01000,
    "Global",          "Poultry",         0.02000,       0.00500,
    "Global",          "Sheep",           0.01500,       0.01000,
    "Global",          "Swine",           0.19150,       0.00400,
    "North America",   "Swine",           0.32600,       0.00290
  ) |>
    dplyr::arrange(.data$species, .data$region)

  testthat::expect_equal(nrow(mms), 33L)
  # Every (region, species) group sums to one, which is what keeps the
  # renormalisation in `.mms_global_shares()` inert and the split mass-
  # conserving.
  testthat::expect_equal(
    effective$share_total,
    rep(1, nrow(effective))
  )
  testthat::expect_equal(effective$region, expected$region)
  testthat::expect_equal(effective$species, expected$species)
  testthat::expect_equal(effective$weighted_mcf, expected$weighted_mcf)
  testthat::expect_equal(effective$weighted_ef3, expected$weighted_ef3)
})

test_that("regional_mms_distribution carries both halves, each summing to 1", {
  obj <- whep::regional_mms_distribution
  assert_clean_tibble(
    obj,
    "regional_mms_distribution",
    c("source", "region", "species", "mms_type", "fraction", "reference"),
    min_rows = 200L
  )
  assert_numeric_cols(obj, "regional_mms_distribution", "fraction")
  testthat::expect_setequal(unique(obj$source), c("gleam_2_0", "placeholder"))
  # Every MMS label must be one the manure chain can serve: an unservable one
  # aborts the engine rather than degrading quietly (whep#950).
  testthat::expect_true(
    all(obj$mms_type %in% whep:::.manure_ef3()$mms_type)
  )
  sums <- obj |>
    dplyr::summarise(
      total = sum(.data$fraction),
      .by = c("source", "region", "species")
    )
  testthat::expect_equal(sums$total, rep(1, nrow(sums)))
  # No row is left without a citation, and the WHEP-derived Global rows of the
  # ingest say so where a reader will see it.
  testthat::expect_false(any(is.na(obj$reference) | obj$reference == ""))
  testthat::expect_true(
    all(grepl(
      "WHEP-derived",
      obj$reference[obj$source == "gleam_2_0" & obj$region == "Global"] |>
        setdiff(obj$reference[grepl("unsourced", obj$reference)])
    ))
  )
})

test_that("the GLEAM 2.0 half keeps its whep#958 ingest values", {
  # `source == "gleam_2_0"` is the ingest of Supplement S1 Tab. 4.2-4.11 made
  # the default in whep#958, and it is LIVE: `.resolve_mms_shares()` weights
  # the manure CH4 methane conversion factor and the manure direct-N2O EF3
  # with it at both tiers. What is locked is the two effective factors it
  # feeds, per (region, species), computed through the engine's own EF3
  # crosswalk `.manure_ef3()` rather than a name join, so the lock measures
  # what the engine reads.
  #
  # Re-deriving these means re-deciding one of the four crosswalk choices in
  # `?regional_mms_distribution`; update the expectations deliberately, with
  # the numbers stated, never as a drive-by.
  mms <- whep::regional_mms_distribution |>
    dplyr::filter(.data$source == "gleam_2_0")
  temperate_mcf <- whep::climate_mcf |>
    dplyr::filter(.data$climate_zone == "Temperate") |>
    dplyr::select("mms_type", "mcf_percent")
  # The EF3 is held at the as-shipped edition these values were measured
  # under, which is the same for every animal class, so the lock moves only
  # with the split (whep#601 added the 2019 edition beside it).
  shipped_ef3 <- whep:::.manure_ef3("as_shipped") |>
    dplyr::filter(.data$ef3_class == "cattle_poultry_pigs") |>
    dplyr::select("mms_type", "ef3")

  effective <- mms |>
    dplyr::left_join(temperate_mcf, by = "mms_type") |>
    dplyr::left_join(shipped_ef3, by = "mms_type") |>
    dplyr::summarise(
      weighted_mcf = sum(.data$fraction * .data$mcf_percent / 100),
      weighted_ef3 = sum(.data$fraction * .data$ef3),
      .by = c("region", "species")
    ) |>
    dplyr::arrange(.data$species, .data$region)

  expected <- tibble::tribble(
    ~region, ~species, ~weighted_mcf, ~weighted_ef3,
    "Asia", "Buffalo", 0.1545328, 0.00500215,
    "Eastern Europe", "Buffalo", 0.0447376, 0.00685026,
    "Global", "Buffalo", 0.0937141, 0.00643663,
    "Indian Subcontinent", "Buffalo", 0.1333747, 0.00532505,
    "Latin America", "Buffalo", 0.1798163, 0.00591429,
    "Middle East", "Buffalo", 0.1517521, 0.00594549,
    "North America", "Buffalo", 0.0231325, 0.00740964,
    "Western Europe", "Buffalo", 0.0176289, 0.00819588,
    "Global", "Camels", 0.0150000, 0.01000000,
    "Africa", "Cattle", 0.0283737, 0.00732527,
    "Asia", "Cattle", 0.0350118, 0.00690071,
    "Eastern Europe", "Cattle", 0.0919500, 0.00566250,
    "Global", "Cattle", 0.0658414, 0.00694502,
    "Indian Subcontinent", "Cattle", 0.0331250, 0.00637500,
    "Latin America", "Cattle", 0.0217500, 0.00865000,
    "Middle East", "Cattle", 0.0281038, 0.00737924,
    "North America", "Cattle", 0.1663750, 0.00568000,
    "Oceania", "Cattle", 0.0328250, 0.00977500,
    "Western Europe", "Cattle", 0.1289500, 0.00604000,
    "Africa", "Goats", 0.0190000, 0.00920000,
    "Asia", "Goats", 0.0257500, 0.00785000,
    "Eastern Europe", "Goats", 0.0296250, 0.00707500,
    "Global", "Goats", 0.0230000, 0.00840000,
    "Indian Subcontinent", "Goats", 0.0187500, 0.00925000,
    "Latin America", "Goats", 0.0192500, 0.00915000,
    "Middle East", "Goats", 0.0257500, 0.00785000,
    "North America", "Goats", 0.0282500, 0.00735000,
    "Oceania", "Goats", 0.0150000, 0.01000000,
    "Western Europe", "Goats", 0.0190000, 0.00920000,
    "Global", "Horses", 0.0200000, 0.00900000,
    "Global", "Mules and Asses", 0.0150000, 0.01000000,
    "Africa", "Poultry", 0.0133333, 0.00400000,
    "Asia", "Poultry", 0.0182078, 0.00408576,
    "Eastern Europe", "Poultry", 0.0153051, 0.00431548,
    "Global", "Poultry", 0.0298560, 0.00452611,
    "Indian Subcontinent", "Poultry", 0.0216667, 0.00533333,
    "Latin America", "Poultry", 0.0820873, 0.00474862,
    "Middle East", "Poultry", 0.0473024, 0.00416755,
    "North America", "Poultry", 0.0539333, 0.00503000,
    "Oceania", "Poultry", 0.0133333, 0.00469000,
    "Western Europe", "Poultry", 0.0180857, 0.00457486,
    "Africa", "Sheep", 0.0190000, 0.00920000,
    "Asia", "Sheep", 0.0257500, 0.00785000,
    "Eastern Europe", "Sheep", 0.0296250, 0.00707500,
    "Global", "Sheep", 0.0230000, 0.00840000,
    "Indian Subcontinent", "Sheep", 0.0187500, 0.00925000,
    "Latin America", "Sheep", 0.0192500, 0.00915000,
    "Middle East", "Sheep", 0.0257500, 0.00785000,
    "North America", "Sheep", 0.0282500, 0.00735000,
    "Oceania", "Sheep", 0.0150000, 0.01000000,
    "Western Europe", "Sheep", 0.0190000, 0.00920000,
    "Africa", "Swine", 0.1200331, 0.00443771,
    "Asia", "Swine", 0.3907504, 0.00263056,
    "Eastern Europe", "Swine", 0.1731915, 0.00397484,
    "Global", "Swine", 0.2615385, 0.00350101,
    "Indian Subcontinent", "Swine", 0.2110037, 0.00413917,
    "Latin America", "Swine", 0.2179005, 0.00378434,
    "Middle East", "Swine", 0.2069998, 0.00392767,
    "North America", "Swine", 0.3355079, 0.00283342,
    "Oceania", "Swine", 0.5056386, 0.00225895,
    "Western Europe", "Swine", 0.2811676, 0.00304864
  ) |>
    dplyr::arrange(.data$species, .data$region)

  testthat::expect_equal(nrow(mms), 198L)
  testthat::expect_equal(effective$region, expected$region)
  testthat::expect_equal(effective$species, expected$species)
  testthat::expect_equal(
    effective$weighted_mcf,
    expected$weighted_mcf,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    effective$weighted_ef3,
    expected$weighted_ef3,
    tolerance = 1e-6
  )
  # The lock is not vacuous: a deliberately wrong expectation must fail. The
  # values come from `whep::regional_mms_distribution`, which resolves through
  # the package exports, so no binding stub could fake a pass here either.
  testthat::expect_failure(
    testthat::expect_equal(
      effective$weighted_mcf,
      expected$weighted_mcf + 0.01,
      tolerance = 1e-6
    )
  )
})

test_that("gleam_animal_weights is a clean tibble", {
  obj <- whep::gleam_animal_weights
  assert_clean_tibble(
    obj,
    "gleam_animal_weights",
    c("region", "species", "system", "cohort", "weight_kg"),
    min_rows = 15L
  )
  assert_numeric_cols(
    obj,
    "gleam_animal_weights",
    "weight_kg"
  )
})

test_that("gleam_animal_weights regions resolve as whep#881 measured", {
  # The values in gleam_animal_weights are unsourced placeholders (see its
  # @source): GLEAM's own live weights, in Supplement S1 Tables 2.4-2.16 of the
  # 2.0 Model description, differ by -27% to +33%. Until they are re-ingested,
  # this locks WHICH regions the placeholders reach, so a rename cannot
  # silently widen or narrow their footprint without moving Tier 2 gross
  # energy. `.gleam_region_of()` emits the labels of
  # `gleam_geographic_hierarchy`, so a region absent from that vocabulary is a
  # dead row whose territories fall back to the Global weights.
  weight_regions <- setdiff(unique(whep::gleam_animal_weights$region), "Global")
  gleam_regions <- unique(whep::gleam_geographic_hierarchy$gleam_region)

  testthat::expect_setequal(
    intersect(weight_regions, gleam_regions),
    c("Western Europe", "North America", "Sub-Saharan Africa", "South Asia")
  )
  # Known dead row: GLEAM 3.0 calls this region "Central & South America".
  testthat::expect_setequal(
    setdiff(weight_regions, gleam_regions),
    "Latin America"
  )
})

test_that("gleam_milk_production is a clean tibble", {
  obj <- whep::gleam_milk_production
  assert_clean_tibble(
    obj,
    "gleam_milk_production",
    c("region", "species", "system", "milk_kg_head_yr", "lactation_days"),
    min_rows = 5L
  )
  assert_numeric_cols(
    obj,
    "gleam_milk_production",
    c("milk_kg_head_yr", "lactation_days")
  )
})

# -- IPCC datasets integrity --------------------------------------------------

test_that("IPCC 2019 datasets are clean tibbles", {
  ipcc_datasets <- list(
    ipcc_2019_enteric_ef_cattle = c(
      "category",
      "ef_kg_head_yr"
    ),
    ipcc_2019_enteric_ef_other = c(
      "category",
      "ef_kg_head_yr"
    ),
    ipcc_2019_manure_ch4_ef_cattle = c("category"),
    ipcc_2019_manure_ch4_ef_other = c("category"),
    ipcc_2019_mcf_manure = c("system", "mcf_percent"),
    ipcc_2019_n_excretion = c(
      "category",
      "nex_kg_n_head_yr"
    ),
    ipcc_2019_n2o_ef_direct = c(
      "system",
      "ef_kg_n2o_n_per_kg_n"
    ),
    ipcc_2019_ym = c("category", "ym_percent"),
    ipcc_2019_bo = c("category", "bo_m3_kg_vs"),
    ipcc_2019_cfi = c("category", "cfi_mj_day_kg075")
  )

  for (nm in names(ipcc_datasets)) {
    obj <- getExportedValue("whep", nm)
    assert_clean_tibble(obj, nm, ipcc_datasets[[nm]])
    has_numeric <- any(vapply(
      obj,
      is.numeric,
      logical(1)
    ))
    expect_true(
      has_numeric,
      info = paste(nm, "must have numeric columns")
    )
  }
})

test_that("Bo values match IPCC 2019 Table 10.16a (high-productivity)", {
  # Regression guard for issues #252 (Horses) and #253 (Poultry-Broilers).
  # Values verified against IPCC 2019 Refinement Vol 4 Ch 10 Table 10.16a,
  # high-productivity systems column (the tier the rest of the table uses).
  expected <- tibble::tribble(
    ~category, ~bo_m3_kg_vs,
    "Horses", 0.30,
    "Mules and Asses", 0.33,
    "Poultry - Layers", 0.39,
    "Poultry - Broilers", 0.36
  )

  for (nm in c("ipcc_2019_bo", "ipcc_tier2_bo_values")) {
    obj <- getExportedValue("whep", nm)
    got <- expected |>
      dplyr::left_join(obj, by = "category", suffix = c("_exp", "_got"))
    testthat::expect_equal(
      got$bo_m3_kg_vs_got,
      got$bo_m3_kg_vs_exp,
      info = nm
    )

    bo <- function(cat) obj$bo_m3_kg_vs[obj$category == cat]
    # #252: Horses must not be copied from Mules and Asses.
    testthat::expect_false(bo("Horses") == bo("Mules and Asses"), info = nm)
    # #253: broilers and layers share the high-productivity tier.
    testthat::expect_gt(bo("Poultry - Broilers"), 0.24, label = nm)
  }
})

# The as-published 2019 Tier 1 factors whep#601 added beside the `ipcc_2019_*`
# tables, read off the 2019 Refinement Vol 4 Ch 10 Tables 10.10 (Updated),
# p. 10.38, 10.11 (Updated), pp. 10.40-10.43, and 10.21 (Updated),
# pp. 10.91-10.93, and Ch 11 Table 11.1 (Updated), p. 11.13.
test_that("ipcc_enteric_ef_tier1 holds the 2019 Tables 10.10 and 10.11", {
  testthat::skip_if_not_installed("pointblank")
  ef <- whep::ipcc_enteric_ef_tier1
  assert_clean_tibble(
    ef,
    "ipcc_enteric_ef_tier1",
    c("edition", "region", "category", "productivity", "ef_kg_head_yr")
  )
  ef |>
    pointblank::expect_col_vals_in_set("edition", "ipcc_2019") |>
    pointblank::expect_col_vals_in_set("productivity", c("All", "High", "Low"))
  testthat::expect_equal(
    nrow(dplyr::distinct(ef, edition, region, category, productivity)),
    nrow(ef)
  )

  table_10_11 <- tibble::tribble(
    ~region,               ~dairy, ~other, ~buffalo,
    "North America",          138,     64,       NA,
    "Western Europe",         126,     52,       78,
    "Eastern Europe",          93,     58,       68,
    "Oceania",                 93,     63,       NA,
    "Latin America",           87,     56,       68,
    "Asia",                    78,     54,       68,
    "Africa",                  76,     52,       81,
    "Middle East",             76,     60,       67,
    "Indian Subcontinent",     73,     46,       85
  )
  got <- function(cat) {
    ef$ef_kg_head_yr[match(
      paste(table_10_11$region, cat),
      paste(ef$region, ef$category)
    )]
  }
  testthat::expect_equal(got("Dairy Cattle"), table_10_11$dairy)
  testthat::expect_equal(got("Other Cattle"), table_10_11$other)
  testthat::expect_equal(got("Buffalo"), table_10_11$buffalo)

  # Table 10.11 also prints the Tier 1a high/low productivity factors for five
  # regions, and states the Tier 1 value is the regional average over the two
  # systems. A misread Tier 1 cell would fall outside its own pair.
  tier_1a <- tibble::tribble(
    ~region,               ~category,      ~high, ~low,
    "Latin America",       "Dairy Cattle",   103,   78,
    "Latin America",       "Other Cattle",    55,   58,
    "Asia",                "Dairy Cattle",    96,   71,
    "Asia",                "Other Cattle",    43,   56,
    "Africa",              "Dairy Cattle",    86,   66,
    "Africa",              "Other Cattle",    60,   48,
    "Middle East",         "Dairy Cattle",    94,   62,
    "Middle East",         "Other Cattle",    61,   55,
    "Indian Subcontinent", "Dairy Cattle",    70,   74,
    "Indian Subcontinent", "Other Cattle",    41,   47
  ) |>
    dplyr::left_join(ef, by = c("region", "category"))
  testthat::expect_true(all(
    tier_1a$ef_kg_head_yr >= pmin(tier_1a$high, tier_1a$low) &
      tier_1a$ef_kg_head_yr <= pmax(tier_1a$high, tier_1a$low)
  ))

  table_10_10 <- tibble::tribble(
    ~category,         ~productivity, ~ef_kg_head_yr,
    "Sheep",           "High",          9,
    "Sheep",           "Low",           5,
    "Goats",           "High",          9,
    "Goats",           "Low",           5,
    "Swine",           "High",          1.5,
    "Swine",           "Low",           1,
    "Horses",          "All",          18,
    "Camels",          "All",          46,
    "Mules and Asses", "All",          10
  )
  testthat::expect_equal(
    table_10_10 |>
      dplyr::left_join(
        dplyr::filter(ef, region == "All"),
        by = c("category", "productivity"),
        suffix = c("", "_got")
      ) |>
      dplyr::pull(ef_kg_head_yr_got),
    table_10_10$ef_kg_head_yr
  )
  # Both editions say "insufficient data for calculation" for poultry.
  testthat::expect_false("Poultry" %in% ef$category)
})

# 2019 Refinement Vol 4 Ch 10, Equation 10.30 (Updated), p. 10.80, over Table
# 10.19 (Updated), pp. 10.83-10.84, and Table 10A.5 (New), pp. 10.117-10.118.
# Only the Tier 1 ("Mean") column of the five productivity-split regions.
test_that("ipcc_n_excretion_tier1 is Table 10.19 x Table 10A.5", {
  testthat::skip_if_not_installed("pointblank")
  nex <- whep::ipcc_n_excretion_tier1
  assert_clean_tibble(
    nex,
    "ipcc_n_excretion_tier1",
    c(
      "edition",
      "region",
      "category",
      "nex_kg_n_head_yr",
      "nrate_kg_n_1000kg_day",
      "tam_kg"
    )
  )
  nex |>
    pointblank::expect_col_vals_in_set("edition", "ipcc_2019") |>
    pointblank::expect_col_vals_not_null(
      c("nex_kg_n_head_yr", "nrate_kg_n_1000kg_day", "tam_kg")
    ) |>
    pointblank::expect_col_vals_gt("nex_kg_n_head_yr", 0)
  testthat::expect_equal(
    nrow(dplyr::distinct(nex, region, category)),
    nrow(nex)
  )
  # Nine IPCC regions for every category, less buffalo in North America and
  # Oceania, where Table 10.19 prints NA ("do not occur in these regions").
  testthat::expect_equal(nrow(nex), 15L * 9L - 2L)

  # Equation 10.30 (Updated) is the only arithmetic.
  testthat::expect_equal(
    nex$nex_kg_n_head_yr,
    nex$nrate_kg_n_1000kg_day * nex$tam_kg / 1000 * 365
  )

  cell <- function(region, category, col) {
    nex[[col]][nex$region == region & nex$category == category]
  }
  regions <- c(
    "North America",
    "Western Europe",
    "Eastern Europe",
    "Oceania",
    "Latin America",
    "Africa",
    "Middle East",
    "Asia",
    "Indian Subcontinent"
  )
  dairy_rate <- c(0.59, 0.54, 0.42, 0.72, 0.39, 0.44, 0.50, 0.44, 0.65)
  dairy_tam <- c(650, 600, 550, 488, 508, 260, 349, 386, 285)
  other_rate <- c(0.40, 0.42, 0.47, 0.46, 0.31, 0.45, 0.56, 0.38, 0.44)
  other_tam <- c(407, 405, 389, 359, 303, 236, 275, 299, 226)
  breeding_tam <- c(184, 190, 204, 163, 143, 100, 118, 122, 121)
  for (i in seq_along(regions)) {
    r <- regions[i]
    testthat::expect_equal(
      cell(r, "Dairy Cattle", "nrate_kg_n_1000kg_day"),
      dairy_rate[i]
    )
    testthat::expect_equal(cell(r, "Dairy Cattle", "tam_kg"), dairy_tam[i])
    testthat::expect_equal(
      cell(r, "Other Cattle", "nrate_kg_n_1000kg_day"),
      other_rate[i]
    )
    testthat::expect_equal(cell(r, "Other Cattle", "tam_kg"), other_tam[i])
    testthat::expect_equal(
      cell(r, "Swine - Breeding", "tam_kg"),
      breeding_tam[i]
    )
  }
  # The dairy weights are also Table 10A.1 (New)'s, and North American
  # dairy is the 140 kg N head-1 yr-1 the as-shipped table stores as 105.
  testthat::expect_equal(
    round(cell("North America", "Dairy Cattle", "nex_kg_n_head_yr"), 1),
    140
  )
  testthat::expect_false(any(
    nex$category == "Buffalo" & nex$region %in% c("North America", "Oceania")
  ))

  # Merged cells: one value spanning the developed regions, one the rest.
  developed <- regions[1:4]
  testthat::expect_equal(
    vapply(regions, cell, numeric(1), "Sheep", "nrate_kg_n_1000kg_day"),
    stats::setNames(c(0.35, 0.36, 0.36, 0.43, rep(0.32, 5)), regions)
  )
  testthat::expect_equal(
    unique(vapply(developed, cell, numeric(1), "Sheep", "tam_kg")),
    40
  )
  testthat::expect_equal(
    vapply(regions, cell, numeric(1), "Goats", "tam_kg"),
    stats::setNames(c(41, 40, 36, 33, rep(24, 5)), regions)
  )
  testthat::expect_equal(
    unique(nex$tam_kg[nex$category == "Mules and Asses"]),
    130
  )
  testthat::expect_equal(
    unique(nex$nrate_kg_n_1000kg_day[nex$category == "Turkeys"]),
    0.74
  )
})

# Table 10A.5 (New) prints the Tier 1a high/low productivity weights beside
# the Tier 1 mean for five regions, and every mean lies inside its own pair,
# so a misread mean cell falls outside it.
test_that("ipcc_n_excretion_tier1 masses sit inside their Tier 1a pair", {
  tier_1a <- tibble::tribble(
    ~region,               ~category,             ~high, ~low,
    "Latin America",       "Dairy Cattle",          520,  500,
    "Africa",              "Dairy Cattle",          250,  270,
    "Middle East",         "Dairy Cattle",          510,  270,
    "Asia",                "Dairy Cattle",          485,  355,
    "Indian Subcontinent", "Dairy Cattle",          350,  265,
    "Latin America",       "Other Cattle",          329,  295,
    "Africa",              "Other Cattle",          302,  208,
    "Middle East",         "Other Cattle",          362,  232,
    "Asia",                "Other Cattle",          310,  296,
    "Indian Subcontinent", "Other Cattle",          167,  236,
    "Latin America",       "Swine - Market",         59,   47,
    "Africa",              "Swine - Market",         54,   33,
    "Middle East",         "Swine - Market",         60,   48,
    "Asia",                "Swine - Market",         56,   44,
    "Indian Subcontinent", "Swine - Market",         55,   48,
    "Latin America",       "Swine - Breeding",      205,  121,
    "Africa",              "Swine - Breeding",      200,   61,
    "Middle East",         "Swine - Breeding",      157,   99,
    "Asia",                "Swine - Breeding",      160,  102,
    "Indian Subcontinent", "Swine - Breeding",      162,   99,
    "Latin America",       "Poultry - Layers",      1.6,  1.3,
    "Africa",              "Poultry - Layers",      1.9,  1.1,
    "Middle East",         "Poultry - Layers",      1.7,  1.0,
    "Asia",                "Poultry - Layers",      1.9,  1.3,
    "Indian Subcontinent", "Poultry - Layers",      1.5,  1.1,
    "Latin America",       "Poultry - Broilers",    1.2,  0.7,
    "Africa",              "Poultry - Broilers",    0.8,  0.7,
    "Middle East",         "Poultry - Broilers",    1.0,  0.5,
    "Asia",                "Poultry - Broilers",    1.0,  0.7,
    "Indian Subcontinent", "Poultry - Broilers",    1.0,  0.6
  ) |>
    dplyr::left_join(
      whep::ipcc_n_excretion_tier1,
      by = c("region", "category")
    )
  testthat::expect_true(all(
    tier_1a$tam_kg >= pmin(tier_1a$high, tier_1a$low) &
      tier_1a$tam_kg <= pmax(tier_1a$high, tier_1a$low)
  ))
})

test_that("ipcc_manure_ef3 holds the 2019 Table 10.21 and the as-shipped EF3", {
  ef3 <- whep::ipcc_manure_ef3
  assert_clean_tibble(
    ef3,
    "ipcc_manure_ef3",
    c("edition", "mms_type", "animal_class", "ef3")
  )
  testthat::expect_equal(
    nrow(dplyr::distinct(ef3, edition, mms_type, animal_class)),
    nrow(ef3)
  )
  value <- function(edition, mms, class = "all") {
    ef3$ef3[
      ef3$edition == edition & ef3$mms_type == mms & ef3$animal_class == class
    ]
  }
  testthat::expect_equal(
    c(
      value("ipcc_2019", "Pasture/Range/Paddock", "cattle_poultry_pigs"),
      value("ipcc_2019", "Pasture/Range/Paddock", "sheep_other"),
      value("ipcc_2019", "Daily Spread"),
      value("ipcc_2019", "Solid Storage"),
      value("ipcc_2019", "Liquid/Slurry - With Crust"),
      value("ipcc_2019", "Liquid/Slurry - No Crust"),
      value("ipcc_2019", "Anaerobic Lagoon"),
      value("ipcc_2019", "Poultry Manure")
    ),
    c(0.004, 0.003, 0, 0.010, 0.005, 0, 0, 0.001)
  )
  # The as-shipped half is the crosswalk `.manure_ef3()` applied in code
  # before whep#601, so it must stay what `ipcc_2019_n2o_ef_direct` holds.
  shipped <- whep::ipcc_2019_n2o_ef_direct
  testthat::expect_equal(
    value("as_shipped", "Solid Storage"),
    shipped$ef_kg_n2o_n_per_kg_n[shipped$system == "Solid Storage"]
  )
  testthat::expect_equal(
    c(
      value("as_shipped", "Pasture/Range/Paddock"),
      value("as_shipped", "Daily Spread"),
      value("as_shipped", "Liquid/Slurry"),
      value("as_shipped", "Anaerobic Lagoon"),
      value("as_shipped", "Poultry Manure")
    ),
    c(0.01, 0.01, 0.002, 0.001, 0.001)
  )
  # Both editions serve exactly the six labels the manure engine carries, once
  # the 2019 crust rows are mixed into "Liquid/Slurry".
  for (edition in c("ipcc_2019", "as_shipped")) {
    testthat::expect_setequal(
      unique(whep:::.manure_ef3(edition)$mms_type),
      c(
        "Pasture/Range/Paddock",
        "Daily Spread",
        "Solid Storage",
        "Liquid/Slurry",
        "Anaerobic Lagoon",
        "Poultry Manure"
      )
    )
  }
})

# The `ipcc_2019_*` objects do not all hold 2019 Refinement values; whep#601
# tracks the decision on whether to revalue them, rename them or expose both
# editions. Until that is settled these expectations lock the values in place
# and lock them to the provenance stated in `?ipcc_2019_enteric_ef_cattle` and
# friends, so a revalue can only happen deliberately and with the numeric
# consequence measured. Every reference value below was read off the published
# PDFs (2019 Refinement Vol 4 Ch 10 Tables 10.10, 10.11, 10.16A, 10.21;
# 2006 Guidelines Vol 4 Ch 10 same numbers; 2006 and 2019 Vol 4 Ch 11
# Table 11.1).
test_that("ipcc_2019 tables still hold the provenance whep#601 documents", {
  cattle <- whep::ipcc_2019_enteric_ef_cattle
  ef_of <- function(reg, cat) {
    cattle$ef_kg_head_yr[cattle$region == reg & cattle$category == cat]
  }
  # 2006 Table 10.11, not the 2019 Refinement's 138/64 and 126/52.
  testthat::expect_equal(ef_of("North America", "Dairy Cattle"), 128)
  testthat::expect_equal(ef_of("North America", "Other Cattle"), 53)
  testthat::expect_equal(ef_of("Western Europe", "Dairy Cattle"), 117)
  testthat::expect_equal(ef_of("Western Europe", "Other Cattle"), 57)
  # Every cell shared with the separate 2006 object is identical to it, bar
  # the one Middle East dairy cell asserted below.
  shared <- whep::ipcc_2006_enteric_ef |>
    dplyr::filter(
      region != "Global",
      !(region == "Middle East" & category == "Dairy Cattle")
    ) |>
    dplyr::inner_join(
      cattle,
      by = c("region", "category"),
      suffix = c("_06", "_19")
    )
  testthat::expect_equal(nrow(shared), 15L)
  testthat::expect_equal(shared$ef_kg_head_yr_19, shared$ef_kg_head_yr_06)
  # Cells that match neither edition: Oceania dairy is 100 in 2006 and 93 in
  # 2019; Middle East dairy is 46 (grouped with Africa) and 76; Indian
  # Subcontinent dairy is 58 and 73.
  testthat::expect_equal(ef_of("Oceania", "Dairy Cattle"), 90)
  testthat::expect_equal(ef_of("Middle East", "Dairy Cattle"), 63)
  testthat::expect_equal(ef_of("Indian Subcontinent", "Dairy Cattle"), 68)
  # The Global fallback row is in no IPCC table.
  testthat::expect_equal(ef_of("Global", "Dairy Cattle"), 80)

  # 2006 Table 10.10 developed-countries column; the 2019 Refinement splits
  # sheep and goats 9 high / 5 low and moved buffalo to Table 10.11.
  other <- whep::ipcc_2019_enteric_ef_other
  oth_of <- function(cat) other$ef_kg_head_yr[other$category == cat]
  testthat::expect_equal(oth_of("Buffalo"), 55)
  testthat::expect_equal(oth_of("Sheep"), 8)
  testthat::expect_equal(oth_of("Goats"), 5)

  # EF3: neither edition gives these. Table 10.21 has 0 for daily spread,
  # no-crust slurry and uncovered lagoon, and 0.02 for dry lot.
  ef3 <- whep::ipcc_2019_n2o_ef_direct
  ef3_of <- function(sys) ef3$ef_kg_n2o_n_per_kg_n[ef3$system == sys]
  testthat::expect_equal(ef3_of("Daily Spread"), 0.01)
  testthat::expect_equal(ef3_of("Dry Lot"), 0.005)
  testthat::expect_equal(ef3_of("Uncovered Anaerobic Lagoon"), 0.001)
  testthat::expect_equal(ef3_of("Liquid/Slurry - No Crust"), 0.002)
  # Pasture/range/paddock is the 2006 Ch 11 EF3PRP,SO; 2019 gives 0.004.
  testthat::expect_equal(ef3_of("Pasture/Range/Paddock"), 0.01)

  # Table 10.16A publishes one swine Bo; breeding swine share the market
  # swine value in both editions, so 0.27 is unsourced.
  bo <- whep::ipcc_2019_bo
  testthat::expect_equal(
    bo$bo_m3_kg_vs[bo$category == "Swine - Breeding"],
    0.27
  )

  # Table 10.4 publishes 0.370 for intact bulls in both editions; this
  # object folds bulls into the 0.322 non-lactating row.
  cfi <- whep::ipcc_2019_cfi
  testthat::expect_false(any(cfi$cfi_mj_day_kg075 == 0.370))
  testthat::expect_true(any(
    cfi$subcategory == "Non-lactating/Bulls" & cfi$cfi_mj_day_kg075 == 0.322
  ))

  # 2019 Table 10.4 (Updated) adds a goat row the 2006 table lacks:
  # Goats 0.315, Sheep (older than 1 year) 0.217. Goats inheriting the
  # sheep value was #249; lock both, and that they stay distinct.
  cfi_of <- function(cat) cfi$cfi_mj_day_kg075[cfi$category == cat]
  testthat::expect_equal(cfi_of("Goats"), 0.315)
  testthat::expect_equal(cfi_of("Sheep"), 0.217)
  testthat::expect_false(isTRUE(all.equal(cfi_of("Goats"), cfi_of("Sheep"))))

  # Nex is stored per head per year while both editions publish a rate per
  # 1000 kg animal mass per day, so no stored value may be read as a rate.
  nex <- whep::ipcc_2019_n_excretion
  testthat::expect_equal(
    nex$nex_kg_n_head_yr[
      nex$region == "North America" & nex$category == "Dairy Cattle"
    ],
    105
  )
})

# The MCF and EF3 tables carry further cells that no published IPCC value
# backs, documented in `?ipcc_2019_mcf_manure` and `?ipcc_2019_n2o_ef_direct`.
# Reference values read off the published PDFs: 2006 Guidelines Vol 4 Ch 10
# Table 10.17 and Table 10.21, 2019 Refinement Vol 4 Ch 10 Table 10.17
# Updated and Table 10.21 Updated.
test_that("unsourced MCF and EF3 cells stay locked at their stored values", {
  mcf <- whep::ipcc_2019_mcf_manure
  mcf_of <- function(sys, zone) {
    mcf$mcf_percent[mcf$system == sys & mcf$climate_zone == zone]
  }

  # Liquid/slurry with crust, warm. The 2006 row is resolved per degree
  # Celsius and its warm class runs 44 at 26 degrees, 48 at 27 and 50 at 28
  # or above, so 47 is in no column of it; the 2019 table has no such cell.
  testthat::expect_equal(mcf_of("Liquid/Slurry - With Crust", "Warm"), 47)

  # Passive-windrow composting. 2006 gives 0.5 cool, 1.0 temperate and 1.5
  # warm; the 2019 Refinement gives 1.0, 2.0 and 2.5. Stored is neither.
  testthat::expect_equal(mcf_of("Composting - Passive", "Cool"), 1.0)
  testthat::expect_equal(mcf_of("Composting - Passive", "Temperate"), 1.0)
  testthat::expect_equal(mcf_of("Composting - Passive", "Warm"), 1.5)

  # Anaerobic digester. 2006 gives the range 0 to 100 percent and requires
  # the compiler to calculate it; the 2019 Refinement resolves it into six
  # leakage-and-storage classes spanning 1.00 to 13.17 percent. Neither
  # publishes zero.
  testthat::expect_equal(mcf_of("Anaerobic Digester", "All"), 0)

  # The temperate pick for the two liquid rows is the 18 degree column of
  # the 2006 table, not the 42 percent at 20 degrees.
  testthat::expect_equal(mcf_of("Liquid/Slurry - No Crust", "Temperate"), 35)
  testthat::expect_equal(mcf_of("Pit Storage - >1 month", "Temperate"), 35)

  # Four EF3 rows are WHEP composite or fallback labels with no counterpart
  # system in Table 10.21 of either edition.
  ef3 <- whep::ipcc_2019_n2o_ef_direct
  ef3_of <- function(sys) ef3$ef_kg_n2o_n_per_kg_n[ef3$system == sys]
  testthat::expect_equal(ef3_of("Liquid/Slurry"), 0.002)
  testthat::expect_equal(ef3_of("Solid Storage and Dry Lot"), 0.005)
  testthat::expect_equal(ef3_of("Burned for Fuel"), 0)
  testthat::expect_equal(ef3_of("Other"), 0.005)
})

# `climate_mcf` is the MCF table the Tier 2 manure CH4 path actually reads,
# and `ipcc_2006_mcf_temp` is a second copy nothing reads. Both cited the
# wrong edition; lock the cells whose provenance is now documented.
# Reference values: 2006 Guidelines Vol 4 Ch 10 Table 10.17 and 2019
# Refinement Vol 4 Ch 10 Table 10.17 Updated.
test_that("climate_mcf holds the 2006-derived values whep#601 documents", {
  mcf <- whep::climate_mcf
  mcf_of <- function(sys, zone) {
    mcf$mcf_percent[mcf$mms_type == sys & mcf$climate_zone == zone]
  }

  # 2006 only: the 2019 Refinement gives a single 0.47 percent for PRP.
  testthat::expect_equal(mcf_of("Pasture/Range/Paddock", "Cool"), 1.0)
  testthat::expect_equal(mcf_of("Pasture/Range/Paddock", "Temperate"), 1.5)
  testthat::expect_equal(mcf_of("Pasture/Range/Paddock", "Warm"), 2.0)

  # Not the class bound of the 2006 per-degree rows: 35 is the 18 degree
  # column, not 42 at 20 degrees; 73 is the 14 degree column, not 78.
  testthat::expect_equal(mcf_of("Liquid/Slurry", "Temperate"), 35)
  testthat::expect_equal(mcf_of("Anaerobic Lagoon", "Temperate"), 73)

  # Neither edition: both give dry lot 1.0/1.5/2.0, and both resolve the
  # two composting rows by climate rather than with one value.
  testthat::expect_equal(mcf_of("Dry Lot", "Cool"), 1.5)
  testthat::expect_equal(mcf_of("Dry Lot", "Temperate"), 2.5)
  testthat::expect_equal(mcf_of("Dry Lot", "Warm"), 4.0)
  testthat::expect_equal(mcf_of("Composting - Intensive", "All"), 0.5)
  testthat::expect_equal(mcf_of("Composting - Passive", "All"), 1.0)
  testthat::expect_equal(mcf_of("Anaerobic Digester", "All"), 0)
})

# `climate_mcf_ipcc` carries the two as-published alternatives the
# `mcf_source` option can read instead. Every cell was read off the two PDFs
# the object's `@source` names and checksums; what is locked here is both the
# transcription and the two collapse rules, which are WHEP choices rather than
# IPCC statements and so are the part a future edit could silently move.
test_that("climate_mcf_ipcc is a clean tibble over both editions", {
  obj <- whep::climate_mcf_ipcc
  assert_clean_tibble(
    obj,
    "climate_mcf_ipcc",
    c(
      "edition",
      "mms_type",
      "climate_zone",
      "mcf_percent",
      "paired_bo_m3_kg_vs"
    ),
    min_rows = 60L
  )
  testthat::expect_setequal(
    unique(obj$edition),
    c("ipcc_2006", "ipcc_2019")
  )
  testthat::expect_setequal(
    unique(obj$climate_zone),
    c("Cool", "Temperate", "Warm")
  )
  # Every system is resolved in all three zones under both editions, so the
  # table can substitute for `climate_mcf` without a partial join.
  per_key <- obj |>
    dplyr::count(.data$edition, .data$mms_type)
  testthat::expect_setequal(per_key$n, 3L)
  # Only the 2006 anaerobic digester has no published default.
  na_rows <- obj[is.na(obj$mcf_percent), ]
  testthat::expect_setequal(na_rows$mms_type, "Anaerobic Digester")
  testthat::expect_setequal(na_rows$edition, "ipcc_2006")
})

test_that("climate_mcf_ipcc pairs only the 2019 pasture MCF with a Bo", {
  # 2019 Refinement, Vol 4, Ch 10, Table 10.17 (Updated) footnote 2, p. 10.70:
  # pasture/range/paddock MCFs "must always be used in conjunction with a B0
  # value of 0.19". No other row of either edition publishes a pair
  # (whep#1137).
  paired <- whep::climate_mcf_ipcc |>
    dplyr::filter(!is.na(.data$paired_bo_m3_kg_vs))
  testthat::expect_setequal(paired$edition, "ipcc_2019")
  testthat::expect_setequal(paired$mms_type, "Pasture/Range/Paddock")
  testthat::expect_setequal(
    paired$climate_zone,
    c("Cool", "Temperate", "Warm")
  )
  testthat::expect_setequal(paired$paired_bo_m3_kg_vs, 0.19)
})

test_that("climate_mcf_ipcc transcribes Table 10.17 of each edition", {
  mcf_of <- function(ed, sys) {
    rows <- whep::climate_mcf_ipcc |>
      dplyr::filter(.data$edition == ed, .data$mms_type == sys) |>
      dplyr::arrange(match(
        .data$climate_zone,
        c("Cool", "Temperate", "Warm")
      ))
    rows$mcf_percent
  }

  # 2006 Guidelines, Vol 4, Ch 10, Table 10.17, pp. 10.44-10.47. The rows
  # published as one value per climate class are transcriptions.
  testthat::expect_equal(mcf_of("ipcc_2006", "Daily Spread"), c(0.1, 0.5, 1.0))
  testthat::expect_equal(mcf_of("ipcc_2006", "Solid Storage"), c(2.0, 4.0, 5.0))
  testthat::expect_equal(mcf_of("ipcc_2006", "Dry Lot"), c(1.0, 1.5, 2.0))
  testthat::expect_equal(
    mcf_of("ipcc_2006", "Pasture/Range/Paddock"),
    c(1.0, 1.5, 2.0)
  )
  testthat::expect_equal(
    mcf_of("ipcc_2006", "Poultry Manure"),
    c(1.5, 1.5, 1.5)
  )
  testthat::expect_equal(mcf_of("ipcc_2006", "Burned for Fuel"), c(10, 10, 10))
  testthat::expect_equal(
    mcf_of("ipcc_2006", "Composting - Intensive"),
    c(0.5, 1.0, 1.5)
  )
  testthat::expect_equal(
    mcf_of("ipcc_2006", "Composting - Passive"),
    c(0.5, 1.0, 1.5)
  )

  # The two per-degree rows are collapsed at the middle column of each class
  # -- 12, 20 and 27 degrees, the classes being Cool below 15, Temperate 15
  # to 25 and Warm above 25 per Table 10.15 of the same chapter. Liquid slurry
  # is the without-natural-crust-cover series.
  testthat::expect_equal(mcf_of("ipcc_2006", "Liquid/Slurry"), c(20, 42, 78))
  testthat::expect_equal(mcf_of("ipcc_2006", "Anaerobic Lagoon"), c(70, 78, 80))

  # 2006 publishes 0 to 100 percent and its Formula 1 for the digester, so
  # there is no default to ship.
  testthat::expect_true(all(is.na(mcf_of("ipcc_2006", "Anaerobic Digester"))))

  # 2019 Refinement, Vol 4, Ch 10, Table 10.17 (Updated), pp. 10.68-10.70.
  testthat::expect_equal(mcf_of("ipcc_2019", "Daily Spread"), c(0.1, 0.5, 1.0))
  testthat::expect_equal(mcf_of("ipcc_2019", "Solid Storage"), c(2.0, 4.0, 5.0))
  testthat::expect_equal(mcf_of("ipcc_2019", "Dry Lot"), c(1.0, 1.5, 2.0))
  testthat::expect_equal(
    mcf_of("ipcc_2019", "Poultry Manure"),
    c(1.5, 1.5, 1.5)
  )
  testthat::expect_equal(mcf_of("ipcc_2019", "Burned for Fuel"), c(10, 10, 10))
  testthat::expect_equal(
    mcf_of("ipcc_2019", "Composting - Intensive"),
    c(0.5, 1.0, 1.5)
  )
  testthat::expect_equal(
    mcf_of("ipcc_2019", "Composting - Passive"),
    c(1.0, 2.0, 2.5)
  )
  # The Refinement replaces the three 2006 pasture values with one.
  testthat::expect_equal(
    mcf_of("ipcc_2019", "Pasture/Range/Paddock"),
    c(0.47, 0.47, 0.47)
  )

  # The 2019 sub-zone rows are the unweighted mean over the sub-zones the
  # Refinement groups into each class: Cool over Cool Temperate Moist and Dry
  # plus Boreal Moist and Dry, Temperate over Warm Temperate Moist and Dry,
  # Warm over Tropical Montane, Wet, Moist and Dry.
  testthat::expect_equal(
    mcf_of("ipcc_2019", "Anaerobic Lagoon"),
    c(mean(c(60, 67, 50, 49)), mean(c(73, 76)), mean(c(76, 80, 80, 80)))
  )
  # Liquid slurry at the 6-month retention time, the Refinement's own default
  # where retention time is unknown.
  testthat::expect_equal(
    mcf_of("ipcc_2019", "Liquid/Slurry"),
    c(mean(c(21, 26, 14, 14)), mean(c(37, 41)), mean(c(59, 76, 73, 74)))
  )

  # The digester is six leakage-and-storage classes, kept as six labels
  # rather than flattened onto one "Anaerobic Digester" number.
  digesters <- whep::climate_mcf_ipcc |>
    dplyr::filter(
      .data$edition == "ipcc_2019",
      stringr::str_starts(.data$mms_type, "Anaerobic Digester")
    )
  testthat::expect_equal(dplyr::n_distinct(digesters$mms_type), 6L)
  testthat::expect_equal(min(digesters$mcf_percent), 1.00)
  testthat::expect_equal(max(digesters$mcf_percent), 13.17)
})

test_that("climate_mcf departs from both editions only where documented", {
  # The referential form of the whep#601 finding: rather than three
  # hand-picked cells, compare every live-vocabulary cell of the shipped table
  # against both editions and assert the disagreeing set is exactly the one
  # `?climate_mcf` documents. A future edit that fixes or breaks another cell
  # changes this set.
  shipped <- whep::climate_mcf |>
    dplyr::filter(.data$climate_zone != "All")
  by_edition <- function(ed) {
    whep::climate_mcf_ipcc |>
      dplyr::filter(.data$edition == ed) |>
      dplyr::select("mms_type", "climate_zone", ipcc = "mcf_percent")
  }
  differs <- function(ed) {
    shipped |>
      dplyr::inner_join(
        by_edition(ed),
        by = c("mms_type", "climate_zone")
      ) |>
      dplyr::filter(
        is.na(.data$ipcc) | .data$mcf_percent != .data$ipcc
      ) |>
      dplyr::mutate(cell = paste(.data$mms_type, .data$climate_zone)) |>
      dplyr::pull("cell")
  }

  # Against 2006. Two different kinds of departure:
  #   dry lot 1.5/2.5/4.0 appears in no column of the published row, which
  #     gives one triple 1.0/1.5/2.0 for all temperatures;
  #   liquid slurry and the lagoon are the published per-degree row read at a
  #     different column than the class middle -- the shipped picks are the
  #     class-end columns for cool and warm and the 18 and 14 degree columns
  #     for temperate, so they are traceable but not to the same rule.
  # Lagoon warm agrees only because the 27 degree column and the class end
  # both read 80.
  testthat::expect_setequal(
    differs("ipcc_2006"),
    c(
      "Dry Lot Cool",
      "Dry Lot Temperate",
      "Dry Lot Warm",
      "Liquid/Slurry Cool",
      "Liquid/Slurry Temperate",
      "Liquid/Slurry Warm",
      "Anaerobic Lagoon Cool",
      "Anaerobic Lagoon Temperate"
    )
  )

  # Against the 2019 Refinement: the same eight, plus lagoon warm, plus the
  # three pasture cells the Refinement replaces with a single 0.47 percent.
  # Pasture is the one that matters numerically: it is 0.50 of the global
  # cattle manure split and 1.00 for sheep, goats, camels, mules and asses.
  testthat::expect_setequal(
    differs("ipcc_2019"),
    c(
      "Dry Lot Cool",
      "Dry Lot Temperate",
      "Dry Lot Warm",
      "Liquid/Slurry Cool",
      "Liquid/Slurry Temperate",
      "Liquid/Slurry Warm",
      "Anaerobic Lagoon Cool",
      "Anaerobic Lagoon Temperate",
      "Anaerobic Lagoon Warm",
      "Pasture/Range/Paddock Cool",
      "Pasture/Range/Paddock Temperate",
      "Pasture/Range/Paddock Warm"
    )
  )

  # The three `climate_zone` "All" rows of the shipped table are the
  # composting pair and the digester. Neither edition publishes a
  # climate-independent value for any of them, and the join in
  # `.calc_weighted_mcf()` never matches "All", so they are unreachable.
  testthat::expect_setequal(
    whep::climate_mcf$mms_type[whep::climate_mcf$climate_zone == "All"],
    c(
      "Composting - Intensive",
      "Composting - Passive",
      "Anaerobic Digester",
      "Burned for Fuel"
    )
  )
})

test_that("ipcc_2006_mcf_temp keeps its off-grid 25 degree column", {
  # Table 10.17 resolves liquid/slurry per degree and the other three
  # systems by climate class only, so no published column sits at 25
  # degrees for any of these four rows.
  mcf <- whep::ipcc_2006_mcf_temp
  at_25 <- mcf[mcf$temp_c == 25, ]
  testthat::expect_equal(nrow(at_25), 4L)
  testthat::expect_setequal(
    at_25$system,
    c("Liquid/Slurry", "Solid Storage", "Pasture/Range/Paddock", "Daily Spread")
  )
  testthat::expect_setequal(at_25$mcf_percent, c(48, 6, 2.5, 1.5))
})

# `ipcc_2019_bo` is Table 10.16A of the 2019 Refinement. That edition has no
# Table 10.16 at all; 10.16 is the 2006 number for the deer, reindeer, rabbit
# and fur-bearing manure CH4 table, and the 2006 edition keeps its Bo
# defaults in Annex 10A.2 rather than in a numbered table.
test_that("ipcc_2019_bo matches Table 10.16A where it is sourced", {
  bo <- whep::ipcc_2019_bo
  bo_of <- function(cat) bo$bo_m3_kg_vs[bo$category == cat]

  # High-productivity columns of Table 10.16A Updated.
  testthat::expect_equal(bo_of("Dairy Cattle"), 0.24)
  testthat::expect_equal(bo_of("Buffalo"), 0.10)
  testthat::expect_equal(bo_of("Sheep"), 0.19)
  testthat::expect_equal(bo_of("Goats"), 0.18)
  testthat::expect_equal(bo_of("Horses"), 0.30)
  testthat::expect_equal(bo_of("Mules and Asses"), 0.33)
  testthat::expect_equal(bo_of("Camels"), 0.26)
  testthat::expect_equal(bo_of("Poultry - Layers"), 0.39)
  testthat::expect_equal(bo_of("Poultry - Broilers"), 0.36)

  # Other cattle takes the Western European non-dairy column; North America
  # is 0.19 and Eastern Europe and Oceania 0.17. Market swine takes the
  # non-North-American high-productivity column; North America is 0.48.
  testthat::expect_equal(bo_of("Other Cattle"), 0.18)
  testthat::expect_equal(bo_of("Swine - Market"), 0.45)
})

test_that("Tier 2 goat coefficients are the goat rows, not the sheep ones", {
  # The sheep and goat coefficients sit one row apart in two IPCC tables
  # and were copied across in both directions (#249, PR #267). Lock each
  # against the published value.
  # Cfi: 2019 Refinement Vol 4 Ch 10 Table 10.4 (Updated) -- Goats 0.315,
  # Sheep (older than 1 year) 0.217.
  # Ca: Table 10.5 (Updated) -- Lowland goats 0.019, Grazing flat pasture
  # (sheep) 0.0107, Hill and mountain goats 0.024.
  coefs <- whep::ipcc_tier2_energy_coefs
  row_of <- function(cat) coefs[coefs$category == cat, ]
  goats <- row_of("Goats")
  sheep <- row_of("Sheep")

  testthat::expect_equal(goats$cfi_mj_day_kg075, 0.315)
  testthat::expect_equal(sheep$cfi_mj_day_kg075, 0.217)
  testthat::expect_equal(goats$ca_pasture, 0.019)
  testthat::expect_equal(sheep$ca_pasture, 0.0107)
})

test_that("IPCC 2006 datasets are clean tibbles", {
  ipcc_2006 <- list(
    ipcc_2006_enteric_ef = c(
      "category",
      "ef_kg_head_yr"
    ),
    ipcc_2006_manure_ef = c(
      "category",
      "ef_kg_head_yr"
    ),
    ipcc_2006_mcf_temp = c("system", "mcf_percent")
  )
  for (nm in names(ipcc_2006)) {
    obj <- getExportedValue("whep", nm)
    assert_clean_tibble(obj, nm, ipcc_2006[[nm]])
  }
})

test_that("IPCC Tier 2 datasets are clean tibbles", {
  tier2 <- c(
    "ipcc_tier2_energy_coefs",
    "ipcc_tier2_ym_values",
    "ipcc_tier2_bo_values",
    "ipcc_tier2_manure_ash",
    "ipcc_tier2_n_retention"
  )
  for (nm in tier2) {
    obj <- getExportedValue("whep", nm)
    expect_true(
      tibble::is_tibble(obj),
      info = paste(nm, "must be a tibble")
    )
    expect_gte(nrow(obj), 1L, label = nm)
    has_numeric <- any(vapply(
      obj,
      is.numeric,
      logical(1)
    ))
    expect_true(
      has_numeric,
      info = paste(nm, "must have numeric columns")
    )
  }
})

# -- Other livestock coefficient datasets --------------------------------------

test_that("livestock_production_defaults is a clean tibble", {
  obj <- whep::livestock_production_defaults
  assert_clean_tibble(
    obj,
    "livestock_production_defaults",
    expected_cols = character(0),
    min_rows = 5L
  )
})

test_that("feed_characteristics is a clean tibble", {
  obj <- whep::feed_characteristics
  assert_clean_tibble(
    obj,
    "feed_characteristics",
    expected_cols = character(0),
    min_rows = 2L
  )
})

test_that("smil_2001_synthetic_n_global covers 1913-2000", {
  obj <- whep::smil_2001_synthetic_n_global
  assert_clean_tibble(
    obj,
    "smil_2001_synthetic_n_global",
    expected_cols = c("year", "global_kt_n"),
    min_rows = 10L
  )
  expect_equal(min(obj$year), 1913L)
  expect_equal(max(obj$year), 2000L)
  # Monotone growth between WWII recovery (1945) and 2000.
  recovery <- obj |> dplyr::filter(year >= 1945, year <= 2000)
  expect_true(all(diff(recovery$global_kt_n) > 0))
  # Haber-Bosch first commercial year (1913) is the smallest anchor.
  expect_equal(obj$global_kt_n[obj$year == 1913L], min(obj$global_kt_n))
})

test_that("livestock_constants is a named list", {
  obj <- whep::livestock_constants
  expect_true(is.list(obj))
  expect_true(
    all(vapply(obj, is.numeric, logical(1)))
  )
  expect_true("energy_content_ch4_mj_kg" %in% names(obj))
  expect_true("days_in_year" %in% names(obj))
})

# -- mapping key uniqueness (issue #178) ---------------------------------------

# A non-unique join key silently fans out downstream merges; a fully
# duplicated row double-counts. Assert both invariants on the shipped
# mapping tables. NA keys are allowed (unmapped rows), but non-NA keys
# must be unique.
assert_unique_key <- function(obj, name, key) {
  values <- obj[[key]]
  dup_keys <- unique(values[!is.na(values) & duplicated(values)])
  expect_true(
    length(dup_keys) == 0L,
    info = paste(
      name,
      "has non-unique key",
      key,
      "-",
      paste(dup_keys, collapse = ", ")
    )
  )
  expect_equal(
    nrow(obj),
    nrow(dplyr::distinct(obj)),
    label = paste(name, "has fully duplicated rows")
  )
}

test_that("mapping tables have unique keys and no duplicate rows", {
  assert_unique_key(whep::items_prod_full, "items_prod_full", "item_prod_code")
  assert_unique_key(whep::items_full, "items_full", "item_cbs_code")
  assert_unique_key(whep::polity_regions, "polity_regions", "polity_code")
  assert_unique_key(whep::cbs_trade_codes, "cbs_trade_codes", "item_code_trade")
  assert_unique_key(whep::animals_codes, "animals_codes", "item_cbs_code")
})

test_that("cbs_trade_codes maps no FAOSTAT trade group row (#960)", {
  # On the `faostat-trade-totals` pin (20260325T120525Z-7b85f) every item code
  # up to 1296 is a single commodity and every code from 1719 up is a FAOSTAT
  # group total -- "Beverages", "Alcoholic Beverages", "Tobacco", "Fodder and
  # Feeding Stuff" -- reported next to the items it sums. The bilateral pin
  # carries none of them. Mapping a group onto a CBS item adds its members a
  # second time: at 2010, 1895 "Beverages" put 62.5 Mt of world export on CBS
  # 2657 against 0.73 Mt from 2657's own members, and 1896 "Tobacco" doubled
  # CBS tobacco exactly.
  group_codes <- whep::cbs_trade_codes |>
    dplyr::filter(item_code_trade >= 1700) |>
    dplyr::pull(item_code_trade)

  expect_length(group_codes, 0L)
})

test_that("FAOSTAT production code 1807 maps only to Sheep and Goat Meat", {
  # Verified against FAOSTAT: 1807 = Sheep and Goat Meat,
  # Citrus Fruit, Total = 1804 (issue #178).
  at_1807 <- whep::items_prod_full |>
    dplyr::filter(item_prod_code == 1807)
  expect_equal(nrow(at_1807), 1L)
  expect_equal(at_1807$item_prod, "Sheep and Goat Meat")

  citrus <- whep::items_prod_full |>
    dplyr::filter(item_prod == "Citrus Fruit, Total")
  expect_equal(citrus$item_prod_code, "1804")
})

testthat::test_that("coello_synthetic_n has the expected schema + range", {
  testthat::skip_if_not_installed("pointblank")
  x <- whep::coello_synthetic_n
  pointblank::expect_col_exists(
    x,
    c("year", "area_code", "item_cbs_code", "kg_n_ha")
  )
  testthat::expect_true(is.integer(x$area_code))
  testthat::expect_true(is.integer(x$item_cbs_code))
  testthat::expect_equal(min(x$year), 1961L)
  testthat::expect_equal(max(x$year), 2023L)
  testthat::expect_true(all(x$kg_n_ha >= 0))
  # Data-quality safeguard: implausible Coello outliers (>1000 kg N/ha) are
  # dropped to missing in the builder, so no rate exceeds the threshold.
  testthat::expect_true(all(x$kg_n_ha <= 1000))
  testthat::expect_gt(nrow(x), 0L)
})

# -- Documented @format columns match the built data ---------------------------

# Nothing checked a dataset's @format against the dataset itself, which is how
# #173 happened (five documented datasets named columns that do not exist) and
# how omissions like `climate` on `ipcc_2019_manure_ch4_ef_*` or
# `ym_uncertainty` on `ipcc_2019_ym` slipped in silently. Parse each Rd file's
# \format AST and check both directions: claimed-not-present and
# present-not-documented.
rd_node_text <- function(node) {
  if (is.character(node)) {
    return(paste(node, collapse = ""))
  }
  if (is.list(node)) {
    return(paste(vapply(node, rd_node_text, character(1)), collapse = ""))
  }
  ""
}

rd_describe_cols <- function(node) {
  cols <- character(0)
  for (el in node) {
    if (identical(attr(el, "Rd_tag"), "\\item") && length(el) >= 1L) {
      term <- trimws(rd_node_text(el[[1]]))
      parts <- trimws(strsplit(term, ",", fixed = TRUE)[[1]])
      cols <- c(cols, parts[nzchar(parts)])
    }
  }
  unique(cols)
}

# Extract leading `\code{col}:` or `\code{a}, \code{b}:` headers from one
# `\itemize` item so narrative bullets inside a `\format` block are ignored.
rd_itemize_item_cols <- function(nodes) {
  i <- 1L
  n <- length(nodes)
  cols <- character(0)
  while (i <= n) {
    nd <- nodes[[i]]
    tag <- attr(nd, "Rd_tag") %||% ""
    if (is.character(nd) && grepl("^\\s*$", paste(nd, collapse = ""))) {
      i <- i + 1L
      next
    }
    if (identical(tag, "\\code")) {
      tok <- trimws(rd_node_text(nd))
      if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", tok)) {
        return(character(0))
      }
      cols <- c(cols, tok)
      i <- i + 1L
      if (i > n || !is.character(nodes[[i]])) {
        return(character(0))
      }
      txt <- paste(nodes[[i]], collapse = "")
      if (grepl("^\\s*:", txt)) {
        return(cols)
      }
      if (grepl("^\\s*,\\s*$", txt)) {
        i <- i + 1L
        next
      }
      return(character(0))
    }
    return(character(0))
  }
  character(0)
}

rd_itemize_cols <- function(node) {
  cols <- character(0)
  cur <- list()
  in_item <- FALSE
  for (el in node) {
    if (identical(attr(el, "Rd_tag"), "\\item")) {
      if (in_item) {
        cols <- c(cols, rd_itemize_item_cols(cur))
      }
      cur <- list()
      in_item <- TRUE
    } else if (in_item) {
      cur[[length(cur) + 1L]] <- el
    }
  }
  if (in_item) {
    cols <- c(cols, rd_itemize_item_cols(cur))
  }
  unique(cols)
}

rd_walk_format <- function(node, in_list = FALSE) {
  tag <- attr(node, "Rd_tag") %||% ""
  if (identical(tag, "\\describe")) {
    return(list(
      listed = rd_describe_cols(node),
      prose = character(0),
      links = character(0),
      saw_list = TRUE
    ))
  }
  if (identical(tag, "\\itemize")) {
    return(list(
      listed = rd_itemize_cols(node),
      prose = character(0),
      links = character(0),
      saw_list = TRUE
    ))
  }
  if (identical(tag, "\\tabular")) {
    return(list(
      listed = character(0),
      prose = character(0),
      links = character(0),
      saw_list = TRUE
    ))
  }
  if (identical(tag, "\\link")) {
    return(list(
      listed = character(0),
      prose = character(0),
      links = trimws(rd_node_text(node)),
      saw_list = FALSE
    ))
  }
  if (identical(tag, "\\code") && !in_list) {
    return(list(
      listed = character(0),
      prose = trimws(rd_node_text(node)),
      links = character(0),
      saw_list = FALSE
    ))
  }
  if (!is.list(node)) {
    return(list(
      listed = character(0),
      prose = character(0),
      links = character(0),
      saw_list = FALSE
    ))
  }
  listed <- character(0)
  prose <- character(0)
  links <- character(0)
  seen_list <- in_list
  for (el in node) {
    res <- rd_walk_format(el, in_list = seen_list)
    listed <- c(listed, res$listed)
    prose <- c(prose, res$prose)
    links <- c(links, res$links)
    if (isTRUE(res$saw_list)) {
      seen_list <- TRUE
    }
  }
  list(
    listed = unique(listed),
    prose = unique(prose),
    links = unique(links),
    saw_list = seen_list
  )
}

rd_format_info <- function(rd_path) {
  rd <- tools::parse_Rd(rd_path)
  tags <- vapply(rd, function(x) attr(x, "Rd_tag") %||% "", character(1))
  name_idx <- which(tags == "\\name")
  topic <- if (length(name_idx) > 0L) {
    trimws(rd_node_text(rd[[name_idx[1]]]))
  } else {
    NA_character_
  }
  fmt_idx <- which(tags == "\\format")
  if (length(fmt_idx) == 0L) {
    return(list(
      topic = topic,
      listed = character(0),
      prose = character(0),
      links = character(0)
    ))
  }
  walked <- rd_walk_format(rd[[fmt_idx[1]]])
  prose <- walked$prose[stringr::str_detect(walked$prose, "^[a-z][a-z0-9_]*$")]
  list(
    topic = topic,
    listed = walked$listed,
    prose = unique(prose),
    links = walked$links
  )
}

format_column_audit <- function(man_dir, ignore) {
  rd_files <- sort(list.files(man_dir, pattern = "\\.Rd$", full.names = TRUE))
  mismatches <- character(0)
  delegated_cols <- list()
  n_checked <- 0L

  for (rd_path in rd_files) {
    info <- rd_format_info(rd_path)
    if (is.na(info$topic)) {
      next
    }
    obj <- tryCatch(
      getExportedValue("whep", info$topic),
      error = function(e) NULL
    )
    if (!is.data.frame(obj)) {
      next
    }
    n_checked <- n_checked + 1L
    actual <- names(obj)
    claimed_prose <- setdiff(info$prose, ignore)
    direct <- unique(c(info$listed, claimed_prose))

    if (length(direct) == 0L && length(info$links) == 1L) {
      target <- info$links[1]
      target_rd <- file.path(man_dir, paste0(target, ".Rd"))
      if (file.exists(target_rd)) {
        target_info <- rd_format_info(target_rd)
        documented <- unique(c(
          target_info$listed,
          setdiff(target_info$prose, ignore)
        ))
        undoc <- setdiff(actual, documented)
        delegated_cols[[target]] <- unique(c(delegated_cols[[target]], actual))
      } else {
        undoc <- actual
      }
      extra <- character(0)
    } else {
      extra <- setdiff(direct, actual)
      undoc <- setdiff(actual, direct)
    }

    if (length(extra) > 0L) {
      mismatches <- c(
        mismatches,
        paste0(
          info$topic,
          " @format names nonexistent column(s) ",
          paste(extra, collapse = ", "),
          "; columns are ",
          paste(actual, collapse = ", ")
        )
      )
    }
    if (length(undoc) > 0L) {
      mismatches <- c(
        mismatches,
        paste0(
          info$topic,
          " @format omits column(s) ",
          paste(undoc, collapse = ", "),
          "; columns are ",
          paste(actual, collapse = ", ")
        )
      )
    }
  }

  for (target in names(delegated_cols)) {
    target_rd <- file.path(man_dir, paste0(target, ".Rd"))
    target_info <- rd_format_info(target_rd)
    claimed <- unique(c(
      target_info$listed,
      setdiff(target_info$prose, ignore)
    ))
    extra <- setdiff(claimed, delegated_cols[[target]])
    if (length(extra) > 0L) {
      mismatches <- c(
        mismatches,
        paste0(
          target,
          " delegated @format names nonexistent column(s) ",
          paste(extra, collapse = ", ")
        )
      )
    }
  }

  list(n_checked = n_checked, mismatches = mismatches)
}

testthat::test_that("documented @format columns match dataset columns bidirectionally", {
  man_dir <- testthat::test_path("..", "..", "man")
  testthat::skip_if_not(
    dir.exists(man_dir),
    "man/ is only there when testing from the package source"
  )
  # A token naming another documented object is a cross-reference, not a
  # column, and \code{tibble} is prose.
  ignore <- c(
    getNamespaceExports("whep"),
    utils::data(package = "whep")$results[, "Item"],
    "tibble"
  )
  audit <- format_column_audit(man_dir, ignore = ignore)
  testthat::expect_gt(audit$n_checked, 100L)
  testthat::expect_equal(audit$mismatches, character(0))
})

testthat::test_that("format_column_audit flags missing and nonexistent columns", {
  tmp_dir <- tempfile("rd_audit_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  writeLines(
    c(
      "\\name{ipcc_2019_ym}",
      "\\alias{ipcc_2019_ym}",
      "\\title{Synthetic prose mismatch}",
      "\\format{A tibble with \\code{category}, \\code{feed_situation}, \\code{ym_percent}, \\code{ghost_col}.}"
    ),
    file.path(tmp_dir, "ipcc_2019_ym.Rd")
  )
  writeLines(
    c(
      "\\name{gleam_feed_composition}",
      "\\alias{gleam_feed_composition}",
      "\\title{Synthetic describe mismatch}",
      "\\format{",
      "A tibble with columns:",
      "\\describe{",
      "  \\item{feed_group}{Group.}",
      "  \\item{gleam_region}{Region.}",
      "  \\item{feed_use_efficiency}{FUE.}",
      "  \\item{bogus_col}{Does not exist.}",
      "}",
      "}"
    ),
    file.path(tmp_dir, "gleam_feed_composition.Rd")
  )

  audit <- format_column_audit(tmp_dir, ignore = "tibble")
  testthat::expect_equal(audit$n_checked, 2L)
  testthat::expect_true(any(grepl(
    "ipcc_2019_ym @format names nonexistent column\\(s\\) ghost_col",
    audit$mismatches
  )))
  testthat::expect_true(any(grepl(
    "ipcc_2019_ym @format omits column\\(s\\) ym_uncertainty",
    audit$mismatches
  )))
  testthat::expect_true(any(grepl(
    "gleam_feed_composition @format names nonexistent column\\(s\\) bogus_col",
    audit$mismatches
  )))
  testthat::expect_true(any(grepl(
    "gleam_feed_composition @format omits column\\(s\\) feed_type",
    audit$mismatches
  )))
})


# -- dataset provenance --------------------------------------------------------

# #652: `lassaletta_grassland_share` shipped `@source` "Lassaletta et al.
# nitrogen flow dataset. See pipeline documentation for full citation.", and no
# such pipeline documentation exists. A citation that names no paper cannot be
# checked by a reader, so it is worse than an explicit "unverified" note.
testthat::test_that("no documented topic defers its citation to nowhere", {
  man_dir <- testthat::test_path("..", "..", "man")
  testthat::skip_if_not(
    dir.exists(man_dir),
    "man/ is only there when testing from the package source"
  )
  offenders <- list.files(man_dir, pattern = "\\.Rd$", full.names = TRUE) |>
    purrr::keep(\(rd) {
      text <- paste(readLines(rd, warn = FALSE), collapse = " ")
      stringr::str_detect(text, "See pipeline documentation")
    }) |>
    basename()
  testthat::expect_equal(offenders, character(0))
})

testthat::test_that("lassaletta_grassland_share cites its paper by DOI", {
  man_dir <- testthat::test_path("..", "..", "man")
  testthat::skip_if_not(
    dir.exists(man_dir),
    "man/ is only there when testing from the package source"
  )
  rd <- file.path(man_dir, "lassaletta_grassland_share.Rd")
  text <- paste(readLines(rd, warn = FALSE), collapse = " ")
  testthat::expect_true(
    stringr::str_detect(text, stringr::fixed("10.1088/1748-9326/9/10/105011"))
  )
})

# The invariants below are the fingerprint tying the shipped table to
# Lassaletta et al. (2014): its 1961-2009 span, and Ireland and the
# Netherlands as the two extreme countries the paper singles out by name.
testthat::test_that("lassaletta_grassland_share matches its source's shape", {
  share <- whep::lassaletta_grassland_share
  testthat::expect_equal(sort(unique(share$year)), 1961:2009)
  testthat::expect_true(all(table(share$Country) == 49L))
  testthat::expect_true(all(share$grass_share >= 0 & share$grass_share <= 1))
  extremes <- share |>
    dplyr::slice_max(grass_share, n = 1, by = Country, with_ties = FALSE) |>
    dplyr::slice_max(grass_share, n = 2, with_ties = FALSE) |>
    dplyr::pull(Country)
  testthat::expect_setequal(extremes, c("Ireland", "Netherlands"))
})

# The label set is not a partition: a historical entity and its successors
# coexist for the whole span, which is why the consumer needs a dedup rule.
testthat::test_that("Sudan and Sudan (former) are duplicate labels", {
  share <- whep::lassaletta_grassland_share
  sudan <- c("Sudan", "Sudan (former)", "South Sudan")
  testthat::expect_true(all(sudan %in% share$Country))
  wide <- share |>
    dplyr::filter(Country %in% sudan[1:2]) |>
    tidyr::pivot_wider(names_from = Country, values_from = grass_share)
  testthat::expect_equal(wide$Sudan, wide$`Sudan (former)`)
})

testthat::test_that("items_full$FEDNA is a stand-in, not a product identity", {
  # The `items_full` documentation says the `FEDNA` column names the
  # feed-table row an item was given, not the substance it is (whep#1131).
  # These rows are the evidence it cites. If upstream ever turns the column
  # into a one-to-one identity, this fails and that paragraph (and the
  # Methionine note under `biomass_coefs`) must be rewritten with it.
  additives <- whep::items_full |>
    dplyr::filter(.data$group == "Additives") |>
    dplyr::select("item_cbs_code", "FEDNA")
  testthat::expect_equal(nrow(additives), 28L)
  testthat::expect_true(all(!is.na(additives$FEDNA)))
  shared <- additives |>
    dplyr::filter(.data$FEDNA %in% .data$FEDNA[duplicated(.data$FEDNA)])
  testthat::expect_setequal(shared$item_cbs_code, c(4005, 4008, 4013, 4016))
  fedna <- rlang::set_names(additives$FEDNA, additives$item_cbs_code)
  testthat::expect_equal(fedna[["4008"]], fedna[["4016"]])
  testthat::expect_equal(fedna[["4008"]], "PROTEINA DE PATATA")
  testthat::expect_equal(fedna[["4018"]], "CARBONATO SODIO")
  testthat::expect_equal(fedna[["4003"]], "MET HIDROXI SAL CALCICA")
  testthat::expect_equal(fedna[["4011"]], "HIDROXI-ANAL MET")
})
