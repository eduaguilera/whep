# Gate on the provenance of the GLEAM coefficient tables (#607).
#
# `R CMD check --as-cran` reported a persistent NOTE because the four
# `gleam_*` topics carrying a `\doi{}` cited 10.1088/1748-9326/aad4d8, a DOI
# that is not registered at all (doi.org 404, Crossref "Resource not found").
# The tables are in fact parsed from the FAO GLEAM 3.0 Supplement S1 workbook
# committed under data-raw/, which carries no DOI, so the citation is by title
# and URL instead.
#
# These checks read the checkout, not the installed package: man/ and data-raw/
# are absent from an installed package (and data-raw/ from a built tarball, it
# being .Rbuildignored), so they skip there. The `offline-tests` job runs
# `devtools::test()` on the checkout, where both are present, so the gate runs
# on every push and pull request -- the same arrangement as
# test_data_raw_freshness.R.

.checkout_root <- function() {
  root <- testthat::test_path("..", "..")
  if (!dir.exists(file.path(root, "man"))) {
    return(NULL)
  }
  root
}

# The DOI that was never registered, in the two forms that make it a citation
# rather than a mention: `\doi{}` markup, which is what `--as-cran` extracts
# from an .Rd file, and a doi.org URL. The provenance comment at the top of
# R/livestock_coefs.R names the string deliberately, and must not trip this.
.unregistered_doi_citations <- function() {
  c(
    "\\doi{10.1088/1748-9326/aad4d8}",
    "doi.org/10.1088/1748-9326/aad4d8"
  )
}

.gleam_workbook_url <- function() {
  paste0(
    "https://www.fao.org/fileadmin/user_upload/gleam/docs/",
    "GLEAM_3.0_Supplement_S1.xlsx"
  )
}

test_that("no documentation cites the unregistered GLEAM DOI", {
  root <- .checkout_root()
  testthat::skip_if(is.null(root), "man/ absent (not a source checkout)")

  files <- c(
    list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE),
    list.files(file.path(root, "man"), pattern = "\\.Rd$", full.names = TRUE)
  )
  cited <- function(f) {
    lines <- readLines(f, warn = FALSE)
    .unregistered_doi_citations() |>
      purrr::some(\(doi) any(stringr::str_detect(lines, stringr::fixed(doi))))
  }
  offenders <- files |>
    purrr::keep(cited) |>
    basename()

  expect_equal(offenders, character(0))
})

test_that("the workbook-derived GLEAM topics cite the FAO workbook", {
  root <- .checkout_root()
  testthat::skip_if(is.null(root), "man/ absent (not a source checkout)")

  # Every table that the builder script parses out of the Supplement S1
  # workbook.
  topics <- c(
    "gleam_crop_residue_params",
    "gleam_crop_residue_nitrogen",
    "gleam_dressing_percentages",
    "gleam_energy_use_ef",
    "gleam_feed_composition",
    "gleam_feed_conversion_ratios",
    "gleam_feed_digestibility",
    "gleam_field_operation_ef",
    "gleam_fracremove",
    "gleam_geographic_hierarchy",
    "gleam_mechanization_levels",
    "gleam_processing_transport_ef"
  )

  cites <- topics |>
    purrr::set_names() |>
    purrr::map_lgl(\(topic) {
      rd <- file.path(root, "man", paste0(topic, ".Rd"))
      if (!file.exists(rd)) {
        return(FALSE)
      }
      any(stringr::str_detect(
        readLines(rd, warn = FALSE),
        stringr::fixed(.gleam_workbook_url())
      ))
    })

  expect_true(
    all(cites),
    info = paste(
      "topics not citing the workbook:",
      paste(names(cites)[!cites], collapse = ", ")
    )
  )
})

test_that("the committed GLEAM workbook is the FAO original", {
  root <- .checkout_root()
  testthat::skip_if(is.null(root), "man/ absent (not a source checkout)")
  workbook <- file.path(root, "data-raw", "GLEAM_3.0_Supplement_S1.xlsx")
  testthat::skip_if_not(file.exists(workbook), "data-raw/ absent")

  # md5 of the file downloaded from .gleam_workbook_url() on 2026-08-25; the
  # citation added in #607 is only true of this exact workbook.
  expect_equal(
    unname(tools::md5sum(workbook)),
    "207e3e928c176b2189e520bddcb0c5f6"
  )
})

# Archive-wide structural contract (all 49 objects in data/livestock_coefs.rda)

.lc_tibble_names <- function() {
  c(
    "climate_mcf",
    "climate_mcf_ipcc",
    "feed_characteristics",
    "gleam_animal_weights",
    "gleam_crop_residue_nitrogen",
    "gleam_crop_residue_params",
    "gleam_dressing_percentages",
    "gleam_energy_use_ef",
    "gleam_enteric_params",
    "gleam_feed_categories",
    "gleam_feed_composition",
    "gleam_feed_conversion_ratios",
    "gleam_feed_digestibility",
    "gleam_field_operation_ef",
    "gleam_fracremove",
    "gleam_geographic_hierarchy",
    "gleam_livestock_categories",
    "gleam_mechanization_levels",
    "gleam_milk_production",
    "gleam_mms_shares",
    "gleam_processing_transport_ef",
    "grazing_energy_coefs",
    "indirect_n2o_ef",
    "ipcc_2006_enteric_ef",
    "ipcc_2006_manure_ef",
    "ipcc_2006_mcf_temp",
    "ipcc_2019_bo",
    "ipcc_2019_cfi",
    "ipcc_2019_enteric_ef_cattle",
    "ipcc_2019_enteric_ef_other",
    "ipcc_2019_manure_ch4_ef_cattle",
    "ipcc_2019_manure_ch4_ef_other",
    "ipcc_2019_mcf_manure",
    "ipcc_2019_n_excretion",
    "ipcc_2019_n2o_ef_direct",
    "ipcc_2019_ym",
    "ipcc_enteric_ef_tier1",
    "ipcc_manure_ef3",
    "ipcc_n_excretion_tier1",
    "ipcc_tier2_bo_values",
    "ipcc_tier2_energy_coefs",
    "ipcc_tier2_manure_ash",
    "ipcc_tier2_n_retention",
    "ipcc_tier2_ym_values",
    "livestock_production_defaults",
    "regional_mms_distribution",
    "temperature_adjustment",
    "uncertainty_ranges"
  )
}

.lc_all_names <- function() {
  sort(c(.lc_tibble_names(), "livestock_constants"))
}

.expect_unique_key <- function(df, cols, label) {
  expect_equal(
    nrow(dplyr::distinct(df, dplyr::across(dplyr::all_of(cols)))),
    nrow(df),
    info = paste(label, "duplicate key on", paste(cols, collapse = ", "))
  )
}

.expect_zone_monotone <- function(df, grp_cols, zone_col, val_col, label) {
  zones <- c("Cool", "Temperate", "Warm")
  sub <- df |>
    dplyr::filter(.data[[zone_col]] %in% zones, !is.na(.data[[val_col]])) |>
    dplyr::mutate(.ord = match(.data[[zone_col]], zones)) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(grp_cols)), .data$.ord)
  bad <- sub |>
    dplyr::summarise(
      mono = all(diff(.data[[val_col]]) >= 0),
      .by = dplyr::all_of(grp_cols)
    ) |>
    dplyr::filter(!.data$mono)
  expect_equal(nrow(bad), 0L, info = paste(label, "non-monotone climate zones"))
}

test_that("all 49 livestock_coefs objects export cleanly with valid structure", {
  all_names <- .lc_all_names()
  expect_length(all_names, 49L)

  root <- .checkout_root()
  if (!is.null(root)) {
    rda <- file.path(root, "data", "livestock_coefs.rda")
    if (file.exists(rda)) {
      env <- new.env(parent = emptyenv())
      rda_objs <- sort(load(rda, envir = env))
      expect_identical(rda_objs, all_names)
    }
    rd_exists <- vapply(
      all_names,
      \(nm) file.exists(file.path(root, "man", paste0(nm, ".Rd"))),
      logical(1)
    )
    expect_true(all(rd_exists))
  }

  for (nm in .lc_tibble_names()) {
    obj <- getExportedValue("whep", nm)
    expect_true(tibble::is_tibble(obj), info = nm)
    expect_gte(nrow(obj), 1L, label = nm)
    expect_equal(nrow(dplyr::distinct(obj)), nrow(obj), info = nm)
    expect_false(any(vapply(obj, is.list, logical(1))), info = nm)
    expect_false(
      any(vapply(obj, \(col) all(is.na(col)), logical(1))),
      info = nm
    )
    expect_false(
      any(stringr::str_detect(names(obj), "^x\\d+$|^\\.\\.\\.\\d+$|^V\\d+$")),
      info = nm
    )
    for (col in names(obj)[vapply(obj, is.numeric, logical(1))]) {
      vals <- obj[[col]]
      expect_false(any(is.nan(vals)), info = paste(nm, col))
      if (nm != "temperature_adjustment") {
        expect_true(all(is.finite(vals[!is.na(vals)])), info = paste(nm, col))
        expect_true(all(vals[!is.na(vals)] >= 0), info = paste(nm, col))
      }
    }
  }
})

# GLEAM Excel Supplement Tables (12 tables) ----

test_that("gleam_crop_residue_params satisfies schema and physical bounds", {
  x <- whep::gleam_crop_residue_params
  expect_identical(names(x), c("crop", "dry_matter_pct", "slope", "intercept"))
  expect_equal(nrow(x), 19L)
  expect_false(anyNA(x))
  .expect_unique_key(x, "crop", "gleam_crop_residue_params")

  expect_true(all(x$dry_matter_pct > 0 & x$dry_matter_pct <= 100))
  expect_true(all(x$slope >= 0 & x$intercept >= 0))
  expect_true(all(
    c("Wheat", "Maize", "Rice", "Barley", "Soybean", "Grass") %in% x$crop
  ))
  palm <- dplyr::filter(x, .data$crop == "Oil palm fruit")
  expect_equal(palm$slope, 0)
  expect_equal(palm$intercept, 0)
})

test_that("gleam_geographic_hierarchy resolves all 204 rows to open polities", {
  x <- whep::gleam_geographic_hierarchy
  expect_identical(
    names(x),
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
    )
  )
  expect_equal(nrow(x), 204L)
  expect_false(anyNA(x))
  .expect_unique_key(x, "iso3", "gleam_geographic_hierarchy")
  expect_true(all(stringr::str_detect(x$iso3, "^[A-Z]{3}$")))

  pol <- whep::polities
  idx <- match(x$reporting_polity_code, pol$polity_code)
  expect_false(anyNA(idx))
  expect_identical(x$reporting_polity_name, pol$polity_name[idx])
  expect_true(all(pol$end_year[idx] == 2025L))

  expect_true(all(x$eu27 %in% c(0L, 1L)))
  expect_true(all(x$oecd %in% c(0L, 1L)))
  expect_equal(sum(x$eu27), 27L)
  expect_equal(sum(x$oecd), 38L)
  expect_equal(x$oecd[x$iso3 == "COM"], 0L)
  expect_setequal(
    x$iso3[x$eu27 == 1L],
    c(
      "AUT",
      "BEL",
      "BGR",
      "CYP",
      "CZE",
      "DEU",
      "DNK",
      "ESP",
      "EST",
      "FIN",
      "FRA",
      "GRC",
      "HRV",
      "HUN",
      "IRL",
      "ITA",
      "LTU",
      "LUX",
      "LVA",
      "MLT",
      "NLD",
      "POL",
      "PRT",
      "ROU",
      "SVK",
      "SVN",
      "SWE"
    )
  )
  expect_true(all(c("ATF", "SGS", "WLF") %in% x$iso3))
  expect_equal(dplyr::n_distinct(x$gleam_region), 11L)
})

test_that("gleam_feed_composition covers 7 regions with bounded FUE", {
  x <- whep::gleam_feed_composition
  expect_identical(
    names(x),
    c("feed_group", "feed_type", "gleam_region", "feed_use_efficiency")
  )
  expect_equal(nrow(x), 21L)
  expect_false(anyNA(x))
  .expect_unique_key(
    x,
    c("feed_group", "feed_type", "gleam_region"),
    "gleam_feed_composition"
  )
  expect_true(all(x$feed_use_efficiency > 0 & x$feed_use_efficiency <= 1))
  expect_equal(dplyr::n_distinct(x$gleam_region), 7L)

  forage <- dplyr::filter(x, .data$feed_group == "Feed materials 1-6")
  residue <- dplyr::filter(x, .data$feed_group == "Feed materials 9-15")
  expect_equal(nrow(forage), 14L)
  expect_equal(nrow(residue), 7L)
  paired <- dplyr::inner_join(
    forage,
    residue,
    by = "gleam_region",
    suffix = c("_for", "_res")
  )
  expect_true(all(
    paired$feed_use_efficiency_res >= paired$feed_use_efficiency_for
  ))
})

test_that("GLEAM feed digestibility and conversion tables obey energy physics", {
  rum <- whep::gleam_feed_digestibility
  mono <- whep::gleam_feed_conversion_ratios

  expect_identical(
    names(rum),
    c(
      "number",
      "material",
      "gross_energy_mj_kg",
      "n_content_g_kg",
      "digestibility_pct"
    )
  )
  expect_equal(rum$number, seq_len(27L))
  .expect_unique_key(rum, "material", "gleam_feed_digestibility")
  expect_false(anyNA(rum$n_content_g_kg))
  expect_equal(rum$material[is.na(rum$gross_energy_mj_kg)], "LEAVES")
  expect_equal(rum$material[is.na(rum$digestibility_pct)], "LEAVES")
  expect_true(all(
    rum$gross_energy_mj_kg >= 15 & rum$gross_energy_mj_kg <= 25,
    na.rm = TRUE
  ))
  expect_true(all(rum$n_content_g_kg > 0 & rum$n_content_g_kg <= 120))
  expect_true(all(
    rum$digestibility_pct > 40 & rum$digestibility_pct <= 100,
    na.rm = TRUE
  ))

  expect_identical(
    names(mono),
    c(
      "number",
      "material",
      "gross_energy_j_kg",
      "n_content_g_kg",
      "me_chicken_j_kg",
      "me_pigs_j_kg",
      "digestibility_pct"
    )
  )
  expect_equal(mono$number, seq_len(41L))
  expect_equal(mono$material[is.na(mono$n_content_g_kg)], "GRASSF")
  expect_false(anyNA(mono$gross_energy_j_kg))
  expect_false(anyNA(mono$me_chicken_j_kg))
  expect_false(anyNA(mono$me_pigs_j_kg))
  expect_false(anyNA(mono$digestibility_pct))

  # Metabolisable energy can never exceed gross energy.
  expect_true(all(
    mono$me_chicken_j_kg >= 0 & mono$me_chicken_j_kg <= mono$gross_energy_j_kg
  ))
  expect_true(all(
    mono$me_pigs_j_kg >= 0 & mono$me_pigs_j_kg <= mono$gross_energy_j_kg
  ))
  expect_true(all(mono$digestibility_pct >= 0 & mono$digestibility_pct <= 100))

  # Shared materials across ruminant (MJ/kg) and monogastric (kJ/kg) agree on
  # energy magnitude and nitrogen content.
  shared <- dplyr::inner_join(
    dplyr::select(rum, "material", "gross_energy_mj_kg", "n_content_g_kg"),
    dplyr::distinct(
      mono,
      .data$material,
      .data$gross_energy_j_kg,
      .data$n_content_g_kg
    ),
    by = "material",
    suffix = c("_rum", "_mono")
  ) |>
    dplyr::filter(
      !is.na(.data$gross_energy_mj_kg),
      !is.na(.data$n_content_g_kg_mono)
    )
  expect_gte(nrow(shared), 8L)
  rel_ge_diff <- abs(
    shared$gross_energy_j_kg / 1000 - shared$gross_energy_mj_kg
  ) /
    shared$gross_energy_mj_kg
  expect_true(all(rel_ge_diff < 0.05))
  expect_true(all(
    abs(shared$n_content_g_kg_mono - shared$n_content_g_kg_rum) < 0.1
  ))
})

test_that("GLEAM S.6 68-material tables align 1-to-1 with feed tables", {
  ref_rum <- whep::gleam_feed_digestibility |>
    dplyr::transmute(
      material_number = .data$number,
      material = .data$material,
      species_group = "ruminant"
    )
  ref_mono <- whep::gleam_feed_conversion_ratios |>
    dplyr::transmute(
      material_number = .data$number,
      material = .data$material,
      species_group = "monogastric"
    )
  ref68 <- dplyr::bind_rows(ref_rum, ref_mono)
  expect_equal(nrow(ref68), 68L)

  for (nm in c(
    "gleam_field_operation_ef",
    "gleam_processing_transport_ef",
    "gleam_crop_residue_nitrogen"
  )) {
    tbl <- getExportedValue("whep", nm)
    expect_equal(nrow(tbl), 68L, info = nm)
    expect_identical(
      dplyr::select(tbl, "material_number", "material", "species_group"),
      ref68,
      info = nm
    )
  }

  fop <- whep::gleam_field_operation_ef
  expect_false(anyNA(fop))
  expect_true(all(fop$emission_factor_kg_co2eq_ha <= 10000))
  expect_equal(max(fop$emission_factor_kg_co2eq_ha), 9200)

  pt <- whep::gleam_processing_transport_ef
  expect_false(anyNA(pt))
  expect_true(all(pt$processing_g_co2eq_kg_dm >= 0))
  expect_true(all(pt$transport_g_co2eq_kg_dm >= 0))

  crn <- whep::gleam_crop_residue_nitrogen
  expect_equal(crn$material[is.na(crn$n_ag)], "SYNTHETIC")
  expect_equal(crn$material[is.na(crn$rbg_bio)], "SYNTHETIC")
  expect_equal(crn$material[is.na(crn$n_bg)], "SYNTHETIC")
  annual <- crn |>
    dplyr::filter(
      !is.na(.data$n_ag),
      !(.data$material %in% c("PKEXP", "BNFRUIT", "BNSTEM"))
    )
  expect_equal(nrow(annual), 63L)
  expect_true(all(annual$n_ag >= 0 & annual$n_ag <= 0.05))
  expect_true(all(annual$rbg_bio >= 0 & annual$rbg_bio <= 1))
  expect_true(all(annual$n_bg >= 0 & annual$n_bg <= 0.05))
})

test_that("gleam_mechanization_levels and gleam_fracremove are well-formed", {
  mech <- whep::gleam_mechanization_levels
  expect_identical(
    names(mech),
    c(
      "country",
      "continent",
      "region",
      "feed_material",
      "mechanization_level",
      "species_group"
    )
  )
  expect_equal(nrow(mech), 13332L)
  .expect_unique_key(
    mech,
    c("country", "feed_material", "species_group"),
    "gleam_mechanization_levels"
  )
  vals <- mech$mechanization_level[!is.na(mech$mechanization_level)]
  expect_true(all(vals >= 0 & vals <= 100))
  expect_equal(min(vals), 0)
  expect_equal(max(vals), 100)

  rum <- dplyr::filter(mech, .data$species_group == "ruminant")
  mono <- dplyr::filter(mech, .data$species_group == "monogastric")
  expect_equal(nrow(rum), 202L * 27L)
  expect_equal(nrow(mono), 202L * 39L)
  expect_setequal(
    unique(rum$feed_material),
    tolower(whep::gleam_feed_digestibility$material)
  )

  fr <- whep::gleam_fracremove
  expect_identical(names(fr), c("country", "continent", "region", "fracremove"))
  expect_equal(nrow(fr), 13L)
  expect_false(anyNA(fr))
  .expect_unique_key(fr, "country", "gleam_fracremove")
  expect_true(all(fr$fracremove > 0 & fr$fracremove < 1))
})

test_that("gleam_energy_use_ef satisfies all three S.7 footnote identities", {
  eu <- whep::gleam_energy_use_ef
  expect_identical(
    names(eu),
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
    )
  )
  expect_equal(nrow(eu), 361L)
  expect_false(anyNA(eu$species))
  expect_false(anyNA(eu$grouping))
  expect_false(anyNA(eu$grouping_scheme))
  expect_false(anyNA(eu$energy_type))
  expect_false(anyNA(eu$denominator))
  expect_false(anyNA(eu$emission_factor))
  .expect_unique_key(
    eu,
    c(
      "species",
      "herd",
      "grouping",
      "grouping_scheme",
      "system",
      "climate",
      "energy_type",
      "denominator"
    ),
    "gleam_energy_use_ef"
  )

  by_cols <- c(
    "grouping",
    "grouping_scheme",
    "system",
    "climate",
    "denominator"
  )

  # S.7.1 note a: non-dairy cattle & all buffalo embedded = 0.5 x dairy cattle.
  c_dairy_emb <- dplyr::filter(
    eu,
    .data$species == "cattle",
    .data$herd == "dairy",
    .data$energy_type == "embedded"
  )
  c_meat_emb <- dplyr::filter(
    eu,
    .data$species == "cattle",
    .data$herd == "non_dairy",
    .data$energy_type == "embedded"
  )
  buf_emb <- dplyr::filter(
    eu,
    .data$species == "buffalo",
    .data$herd == "all",
    .data$energy_type == "embedded"
  )
  j_meat <- dplyr::inner_join(
    c_dairy_emb,
    c_meat_emb,
    by = by_cols,
    suffix = c("_d", "_m")
  )
  j_buf <- dplyr::inner_join(
    c_dairy_emb,
    buf_emb,
    by = by_cols,
    suffix = c("_d", "_b")
  )
  expect_equal(nrow(j_meat), 18L)
  expect_equal(nrow(j_buf), 18L)
  expect_equal(j_meat$emission_factor_m, 0.5 * j_meat$emission_factor_d)
  expect_equal(j_buf$emission_factor_b, 0.5 * j_buf$emission_factor_d)

  # S.7.2 note a: non-dairy small ruminants embedded = 0.5 x dairy.
  sr_d_emb <- dplyr::filter(
    eu,
    .data$species == "small_ruminants",
    .data$herd == "dairy",
    .data$energy_type == "embedded"
  )
  sr_nd_emb <- dplyr::filter(
    eu,
    .data$species == "small_ruminants",
    .data$herd == "non_dairy",
    .data$energy_type == "embedded"
  )
  j_sr_emb <- dplyr::inner_join(
    sr_d_emb,
    sr_nd_emb,
    by = by_cols,
    suffix = c("_d", "_nd")
  )
  expect_equal(nrow(j_sr_emb), 9L)
  expect_equal(j_sr_emb$emission_factor_nd, 0.5 * j_sr_emb$emission_factor_d)

  # S.7.5 note a: dairy small ruminants direct = 2 x dairy cattle direct.
  c_d_dir <- dplyr::filter(
    eu,
    .data$species == "cattle",
    .data$herd == "dairy",
    .data$energy_type == "direct"
  )
  sr_d_dir <- dplyr::filter(
    eu,
    .data$species == "small_ruminants",
    .data$herd == "dairy",
    .data$energy_type == "direct"
  )
  j_sr_dir <- dplyr::inner_join(
    c_d_dir,
    sr_d_dir,
    by = by_cols,
    suffix = c("_c", "_sr")
  )
  expect_equal(nrow(j_sr_dir), 54L)
  expect_equal(j_sr_dir$emission_factor_sr, 2 * j_sr_dir$emission_factor_c)

  # Denominator contract: milk only on dairy direct, egg only on layers.
  milk_rows <- dplyr::filter(eu, .data$denominator == "milk")
  expect_true(all(milk_rows$herd == "dairy"))
  expect_true(all(milk_rows$energy_type == "direct"))
  egg_rows <- dplyr::filter(eu, .data$denominator == "egg")
  expect_true(all(egg_rows$species == "chickens" & egg_rows$herd == "layers"))

  scheme_n <- eu |>
    dplyr::summarise(
      n = dplyr::n_distinct(.data$grouping),
      .by = "grouping_scheme"
    ) |>
    tibble::deframe()
  expect_equal(scheme_n[["development3"]], 3L)
  expect_equal(scheme_n[["region5"]], 5L)
  expect_equal(scheme_n[["detailed15"]], 16L)
})

test_that("gleam_dressing_percentages preserves literal NA region and bounds", {
  dp <- whep::gleam_dressing_percentages
  expect_identical(
    names(dp),
    c(
      "species",
      "production_system",
      "cohort",
      "country",
      "gleam_region",
      "dressing_percent"
    )
  )
  expect_equal(nrow(dp), 193L)
  expect_false(anyNA(dp$species))
  expect_false(anyNA(dp$gleam_region))
  .expect_unique_key(
    dp,
    c("species", "production_system", "cohort", "country", "gleam_region"),
    "gleam_dressing_percentages"
  )

  regional <- dplyr::filter(dp, is.na(.data$country))
  by_country <- dplyr::filter(dp, !is.na(.data$country))
  expect_equal(nrow(regional), 160L)
  expect_equal(nrow(by_country), 33L)

  # "NA" (North America) must survive as a character code, not R's NA.
  expected_regs <- c(
    "NA",
    "RUS",
    "WE",
    "EE",
    "NENA",
    "ESEA",
    "OCE",
    "SA",
    "LAC",
    "SSA"
  )
  expect_setequal(unique(regional$gleam_region), expected_regs)
  expect_true(all(table(regional$gleam_region) == 16L))
  expect_true(all(by_country$species == "Pigs"))
  expect_true(all(by_country$production_system == "Industrial"))

  # Exactly 2 NA dressing values: regional WE industrial pigs and Monaco.
  na_rows <- dplyr::filter(dp, is.na(.data$dressing_percent))
  expect_equal(nrow(na_rows), 2L)
  expect_setequal(
    dplyr::coalesce(na_rows$country, na_rows$gleam_region),
    c("WE", "Monaco")
  )

  # Species-level physical hierarchy: Pigs > Chicken > Cattle > Sheep > Goats.
  sp_mean <- dp |>
    dplyr::summarise(
      mean_pct = mean(.data$dressing_percent, na.rm = TRUE),
      .by = "species"
    ) |>
    tibble::deframe()
  expect_gt(sp_mean[["Pigs"]], sp_mean[["Chicken"]])
  expect_gt(sp_mean[["Chicken"]], sp_mean[["Cattle"]])
  expect_gt(sp_mean[["Cattle"]], sp_mean[["Sheep"]])
  expect_gt(sp_mean[["Sheep"]], sp_mean[["Goats"]])
})

# GLEAM Model / Reference Tables (6 tables) ----

test_that("gleam_livestock_categories pins exact per-system cohort counts", {
  x <- whep::gleam_livestock_categories
  expect_identical(
    names(x),
    c("species", "production_system", "cohort", "description")
  )
  expect_equal(nrow(x), 27L)
  expect_false(anyNA(x))
  .expect_unique_key(
    x,
    c("species", "production_system", "cohort"),
    "gleam_livestock_categories"
  )

  counts <- x |>
    dplyr::count(.data$species, .data$production_system, name = "n") |>
    dplyr::arrange(.data$species, .data$production_system)
  expected <- tibble::tribble(
    ~species,  ~production_system, ~n,
    "Buffalo", "Dairy",            2L,
    "Buffalo", "Other",            1L,
    "Cattle",  "Beef",             5L,
    "Cattle",  "Dairy",            6L,
    "Goats",   "Dairy",            2L,
    "Goats",   "Meat",             2L,
    "Pigs",    "Breeding",         2L,
    "Pigs",    "Fattening",        1L,
    "Poultry", "Broilers",         1L,
    "Poultry", "Layers",           1L,
    "Sheep",   "Dairy",            2L,
    "Sheep",   "Meat",             2L
  ) |>
    dplyr::arrange(.data$species, .data$production_system)
  expect_equal(counts, expected)
})

test_that("gleam_feed_categories covers all six feed categories cleanly", {
  x <- whep::gleam_feed_categories
  expect_identical(names(x), c("feed_category", "feed_type", "description"))
  expect_equal(nrow(x), 6L)
  expect_false(anyNA(x))
  .expect_unique_key(x, "feed_category", "gleam_feed_categories")
  expect_true(all(nzchar(x$description)))
  expect_setequal(
    x$feed_category,
    c(
      "Grass",
      "Crop residues",
      "Concentrates",
      "Fodder crops",
      "Processed feeds",
      "Animal products"
    )
  )
  expect_setequal(
    unique(x$feed_type),
    c("Pasture", "Residues", "Crops", "Industrial", "Animal")
  )
})

test_that("gleam_enteric_params and gleam_mms_shares hold physical invariants", {
  ep <- whep::gleam_enteric_params
  expect_identical(names(ep), c("species", "system", "ym_percent", "notes"))
  expect_equal(nrow(ep), 10L)
  expect_false(anyNA(ep))
  .expect_unique_key(ep, c("species", "system"), "gleam_enteric_params")
  expect_true(all(ep$ym_percent >= 0 & ep$ym_percent <= 10))
  expect_lt(
    ep$ym_percent[ep$species == "Cattle" & ep$system == "Feedlot"],
    ep$ym_percent[ep$species == "Cattle" & ep$system == "Grazing"]
  )
  expect_equal(ep$ym_percent[ep$species == "Pigs"], 0)

  ms <- whep::gleam_mms_shares
  expect_identical(
    names(ms),
    c("region", "species", "system", "mms", "share_percent")
  )
  expect_equal(nrow(ms), 14L)
  expect_false(anyNA(ms))
  .expect_unique_key(
    ms,
    c("region", "species", "system", "mms"),
    "gleam_mms_shares"
  )
  expect_true(all(ms$share_percent > 0 & ms$share_percent <= 100))
  totals <- ms |>
    dplyr::summarise(
      total = sum(.data$share_percent),
      .by = c("region", "species", "system")
    )
  expect_equal(nrow(totals), 6L)
  expect_equal(totals$total, rep(100, nrow(totals)))
})

test_that("gleam_animal_weights and gleam_milk_production obey biology", {
  wt <- whep::gleam_animal_weights
  expect_identical(
    names(wt),
    c("region", "species", "system", "cohort", "weight_kg")
  )
  expect_equal(nrow(wt), 32L)
  expect_false(anyNA(wt))
  .expect_unique_key(
    wt,
    c("region", "species", "system", "cohort"),
    "gleam_animal_weights"
  )
  expect_true(all(wt$weight_kg > 0 & wt$weight_kg <= 1200))

  # Global weights cover every ruminant (species, cohort) in categories.
  g_wt <- dplyr::filter(wt, .data$region == "Global")
  rum_cats <- whep::gleam_livestock_categories |>
    dplyr::filter(
      .data$species %in% c("Cattle", "Buffalo", "Sheep", "Goats")
    ) |>
    dplyr::distinct(.data$species, .data$cohort)
  missing_rum <- dplyr::anti_join(rum_cats, g_wt, by = c("species", "cohort"))
  expect_equal(nrow(missing_rum), 0L)

  g_of <- function(sp, coh) {
    g_wt$weight_kg[g_wt$species == sp & g_wt$cohort == coh]
  }
  expect_gt(g_of("Cattle", "Adult Male"), g_of("Cattle", "Adult Female"))
  expect_gt(
    g_of("Cattle", "Adult Female"),
    g_of("Cattle", "Replacement Female")
  )
  expect_gt(g_of("Sheep", "Adult Female"), g_of("Sheep", "Replacement"))
  expect_gt(g_of("Sheep", "Replacement"), g_of("Sheep", "Fattening"))
  expect_gt(g_of("Goats", "Adult Female"), g_of("Goats", "Replacement"))
  expect_gt(g_of("Pigs", "Sows"), g_of("Pigs", "Fattening"))

  mp <- whep::gleam_milk_production
  expect_identical(
    names(mp),
    c("region", "species", "system", "milk_kg_head_yr", "lactation_days")
  )
  expect_equal(nrow(mp), 9L)
  expect_false(anyNA(mp))
  .expect_unique_key(mp, c("region", "species", "system"), "gleam_milk")
  expect_true(all(mp$milk_kg_head_yr > 0))
  expect_true(all(mp$lactation_days >= 150 & mp$lactation_days <= 365))
  daily <- mp$milk_kg_head_yr / mp$lactation_days
  expect_true(all(daily >= 0.5 & daily <= 40))
})

# IPCC 2019 & 2006 Tier 1 Tables (16 tables) ----

test_that("Tier 1 enteric and manure CH4 tables obey species & climate order", {
  ec19 <- whep::ipcc_2019_enteric_ef_cattle
  eo19 <- whep::ipcc_2019_enteric_ef_other
  mc19 <- whep::ipcc_2019_manure_ch4_ef_cattle
  mo19 <- whep::ipcc_2019_manure_ch4_ef_other
  ec06 <- whep::ipcc_2006_enteric_ef
  mc06 <- whep::ipcc_2006_manure_ef
  et1 <- whep::ipcc_enteric_ef_tier1

  .expect_unique_key(ec19, c("region", "category"), "ec19")
  .expect_unique_key(eo19, "category", "eo19")
  .expect_unique_key(mc19, c("region", "category", "climate"), "mc19")
  .expect_unique_key(mo19, c("category", "climate"), "mo19")
  .expect_unique_key(ec06, c("region", "category"), "ec06")
  .expect_unique_key(mc06, c("region", "category", "temp_zone"), "mc06")
  .expect_unique_key(
    et1,
    c("edition", "region", "category", "productivity"),
    "et1"
  )

  # Dairy Cattle > Other Cattle in every region for enteric CH4.
  for (tbl in list(
    ec19,
    dplyr::filter(ec06, .data$region != "Global"),
    dplyr::filter(et1, .data$region != "All")
  )) {
    paired <- dplyr::inner_join(
      dplyr::filter(tbl, .data$category == "Dairy Cattle"),
      dplyr::filter(tbl, .data$category == "Other Cattle"),
      by = "region",
      suffix = c("_d", "_o")
    )
    expect_gte(nrow(paired), 8L)
    expect_true(all(paired$ef_kg_head_yr_d > paired$ef_kg_head_yr_o))
  }

  # Manure CH4: Dairy > Other in every (region, climate) & climate-monotone.
  paired_mc <- dplyr::inner_join(
    dplyr::filter(mc19, .data$category == "Dairy Cattle"),
    dplyr::filter(mc19, .data$category == "Other Cattle"),
    by = c("region", "climate"),
    suffix = c("_d", "_o")
  )
  expect_equal(nrow(paired_mc), 13L)
  expect_true(all(paired_mc$ef_kg_head_yr_d > paired_mc$ef_kg_head_yr_o))
  .expect_zone_monotone(
    mc19,
    c("region", "category"),
    "climate",
    "ef_kg_head_yr",
    "ipcc_2019_manure_ch4_ef_cattle"
  )

  paired_mc06 <- dplyr::inner_join(
    dplyr::filter(mc06, .data$category == "Dairy Cattle"),
    dplyr::filter(mc06, .data$category == "Other Cattle"),
    by = c("region", "temp_zone"),
    suffix = c("_d", "_o")
  )
  expect_equal(nrow(paired_mc06), 4L)
  expect_true(all(paired_mc06$ef_kg_head_yr_d >= paired_mc06$ef_kg_head_yr_o))

  # Global fallback rows exist in the as-shipped cattle tables.
  expect_true("Global" %in% ec19$region)
  expect_true("Global" %in% mc19$region)

  # Productivity split in ipcc_enteric_ef_tier1: High > Low for every species.
  prod_split <- dplyr::inner_join(
    dplyr::filter(et1, .data$productivity == "High"),
    dplyr::filter(et1, .data$productivity == "Low"),
    by = "category",
    suffix = c("_hi", "_lo")
  )
  expect_setequal(prod_split$category, c("Sheep", "Goats", "Swine"))
  expect_true(all(prod_split$ef_kg_head_yr_hi > prod_split$ef_kg_head_yr_lo))

  # Exact 9-region vocabulary shared by enteric and N-excretion Tier 1 tables.
  expect_setequal(
    unique(et1$region[et1$region != "All"]),
    unique(whep::ipcc_n_excretion_tier1$region)
  )
})

test_that("all four MCF tables are bounded, thermal-monotone, and aligned", {
  m19 <- whep::ipcc_2019_mcf_manure
  m06 <- whep::ipcc_2006_mcf_temp
  cm <- whep::climate_mcf
  cmi <- whep::climate_mcf_ipcc

  .expect_unique_key(m19, c("system", "climate_zone"), "ipcc_2019_mcf_manure")
  .expect_unique_key(m06, c("system", "temp_c"), "ipcc_2006_mcf_temp")
  .expect_unique_key(cm, c("mms_type", "climate_zone"), "climate_mcf")
  .expect_unique_key(
    cmi,
    c("edition", "mms_type", "climate_zone"),
    "climate_mcf_ipcc"
  )

  for (tbl in list(m19, m06, cm, cmi)) {
    v <- tbl$mcf_percent[!is.na(tbl$mcf_percent)]
    expect_true(all(v >= 0 & v <= 100))
  }

  .expect_zone_monotone(
    m19,
    "system",
    "climate_zone",
    "mcf_percent",
    "ipcc_2019_mcf_manure"
  )
  .expect_zone_monotone(
    cm,
    "mms_type",
    "climate_zone",
    "mcf_percent",
    "climate_mcf"
  )
  .expect_zone_monotone(
    cmi,
    c("edition", "mms_type"),
    "climate_zone",
    "mcf_percent",
    "climate_mcf_ipcc"
  )

  # ipcc_2006_mcf_temp strictly increases across 10 < 15 < 20 < 25 C.
  temp_inc <- m06 |>
    dplyr::arrange(.data$system, .data$temp_c) |>
    dplyr::summarise(
      inc = all(diff(.data$mcf_percent) > 0),
      grid_ok = identical(.data$temp_c, c(10, 15, 20, 25)),
      .by = "system"
    )
  expect_equal(nrow(temp_inc), 4L)
  expect_true(all(temp_inc$inc & temp_inc$grid_ok))

  # Shared system/climate rows agree exactly between ipcc_2019_mcf_manure and
  # climate_mcf.
  shared <- dplyr::inner_join(
    m19,
    cm,
    by = c("system" = "mms_type", "climate_zone"),
    suffix = c("_19", "_cm")
  )
  expect_equal(nrow(shared), 14L)
  expect_equal(shared$mcf_percent_19, shared$mcf_percent_cm)
})

test_that("N excretion and direct EF3 tables satisfy identities and coverage", {
  nex_old <- whep::ipcc_2019_n_excretion
  nex_t1 <- whep::ipcc_n_excretion_tier1
  ef3_old <- whep::ipcc_2019_n2o_ef_direct
  ef3_new <- whep::ipcc_manure_ef3

  .expect_unique_key(nex_old, c("region", "category"), "ipcc_2019_n_excretion")
  .expect_unique_key(
    nex_t1,
    c("edition", "region", "category"),
    "ipcc_n_excretion_tier1"
  )
  .expect_unique_key(ef3_old, "system", "ipcc_2019_n2o_ef_direct")
  .expect_unique_key(
    ef3_new,
    c("edition", "mms_type", "animal_class"),
    "ipcc_manure_ef3"
  )

  # Dairy Cattle > Other Cattle in every region of both N excretion tables.
  for (tbl in list(nex_old, nex_t1)) {
    paired <- dplyr::inner_join(
      dplyr::filter(tbl, .data$category == "Dairy Cattle"),
      dplyr::filter(tbl, .data$category == "Other Cattle"),
      by = "region",
      suffix = c("_d", "_o")
    )
    expect_gte(nrow(paired), 9L)
    expect_true(all(paired$nex_kg_n_head_yr_d > paired$nex_kg_n_head_yr_o))
  }

  # Global fallback covers all 12 categories in ipcc_2019_n_excretion.
  expect_setequal(
    nex_old$category[nex_old$region == "Global"],
    unique(nex_old$category)
  )
  expect_true(all(nex_old$nex_kg_n_head_yr > 0))

  # Exact Equation 10.30 (Updated) on all 133 rows of ipcc_n_excretion_tier1.
  expect_equal(nrow(nex_t1), 133L)
  expect_equal(
    nex_t1$nex_kg_n_head_yr,
    nex_t1$nrate_kg_n_1000kg_day * nex_t1$tam_kg / 1000 * 365,
    tolerance = 1e-12
  )

  expect_true(all(
    ef3_old$ef_kg_n2o_n_per_kg_n >= 0 & ef3_old$ef_kg_n2o_n_per_kg_n <= 0.1
  ))
  expect_true(all(ef3_new$ef3 >= 0 & ef3_new$ef3 <= 0.05))
  expect_setequal(unique(ef3_new$edition), c("ipcc_2019", "as_shipped"))
})

test_that("ipcc_2019_bo, ipcc_2019_cfi, and ipcc_2019_ym align with Tier 2", {
  expect_identical(whep::ipcc_2019_bo, whep::ipcc_tier2_bo_values)

  cfi19 <- whep::ipcc_2019_cfi
  t2e <- whep::ipcc_tier2_energy_coefs
  expect_equal(nrow(cfi19), 6L)
  expect_equal(nrow(t2e), 6L)
  expect_equal(cfi19$category, t2e$category)
  expect_equal(cfi19$cfi_mj_day_kg075, t2e$cfi_mj_day_kg075)

  ym19 <- whep::ipcc_2019_ym
  ym_t2 <- whep::ipcc_tier2_ym_values
  expect_identical(
    names(ym19),
    c("category", "feed_situation", "ym_percent", "ym_uncertainty")
  )
  expect_equal(nrow(ym19), 8L)
  expect_true(all(ym19$ym_uncertainty > 0))

  # Shared non-feedlot and feedlot Ym agree between ipcc_2019_ym and Tier 2.
  for (sp in c("Cattle", "Buffalo", "Sheep", "Goats", "Camels")) {
    v19 <- unique(
      ym19$ym_percent[
        ym19$category == sp &
          !stringr::str_starts(ym19$feed_situation, "Feedlot")
      ]
    )
    vt2 <- unique(
      ym_t2$ym_percent[
        ym_t2$category == sp & ym_t2$feed_situation != "Feedlot"
      ]
    )
    expect_equal(v19, vt2, info = sp)
  }
  expect_equal(
    ym19$ym_percent[
      ym19$category == "Cattle" &
        stringr::str_starts(ym19$feed_situation, "Feedlot")
    ],
    ym_t2$ym_percent[
      ym_t2$category == "Cattle" & ym_t2$feed_situation == "Feedlot"
    ]
  )
})

# IPCC Tier 2 Parameters & Engine Reference Tables ----

test_that("Tier 2 energy, Ym, Bo, ash, and N-retention tables obey physics", {
  e <- whep::ipcc_tier2_energy_coefs
  expect_identical(
    names(e),
    c(
      "category",
      "subcategory",
      "cfi_mj_day_kg075",
      "ca_pasture",
      "ca_feedlot",
      "cp",
      "cw",
      "energy_content_gain_mj_kg"
    )
  )
  .expect_unique_key(e, c("category", "subcategory"), "ipcc_tier2_energy_coefs")
  for (sp in c("Cattle", "Buffalo")) {
    expect_gt(
      e$cfi_mj_day_kg075[e$category == sp & e$subcategory == "Dairy"],
      e$cfi_mj_day_kg075[e$category == sp & e$subcategory == "Non-Dairy"]
    )
  }
  expect_true(all(e$ca_pasture > e$ca_feedlot & e$ca_feedlot == 0))
  expect_true(all(e$cp > 0 & e$cp <= 0.2))
  expect_true(all(
    e$energy_content_gain_mj_kg >= 15 & e$energy_content_gain_mj_kg <= 30
  ))

  ym <- whep::ipcc_tier2_ym_values
  expect_equal(nrow(ym), 17L)
  .expect_unique_key(
    ym,
    c("category", "feed_situation"),
    "ipcc_tier2_ym_values"
  )
  for (sp in c("Cattle", "Buffalo", "Sheep", "Goats", "Camels")) {
    expect_true(all(
      c("High", "Medium", "Low") %in% ym$feed_situation[ym$category == sp]
    ))
  }
  expect_lt(
    ym$ym_percent[ym$category == "Cattle" & ym$feed_situation == "Feedlot"],
    ym$ym_percent[ym$category == "Cattle" & ym$feed_situation == "High"]
  )

  bo <- whep::ipcc_tier2_bo_values
  expect_equal(nrow(bo), 12L)
  .expect_unique_key(bo, "category", "ipcc_tier2_bo_values")
  expect_true(all(bo$bo_m3_kg_vs >= 0.10 & bo$bo_m3_kg_vs <= 0.50))
  expect_gt(
    bo$bo_m3_kg_vs[bo$category == "Dairy Cattle"],
    bo$bo_m3_kg_vs[bo$category == "Other Cattle"]
  )

  ash <- whep::ipcc_tier2_manure_ash
  expect_equal(nrow(ash), 9L)
  .expect_unique_key(ash, "category", "ipcc_tier2_manure_ash")
  expect_true(all(ash$ash_percent > 0 & ash$ash_percent <= 30))

  ret <- whep::ipcc_tier2_n_retention
  expect_equal(nrow(ret), 10L)
  .expect_unique_key(ret, "category", "ipcc_tier2_n_retention")
  expect_true(all(ret$n_retention_frac > 0 & ret$n_retention_frac <= 0.5))
  expect_gt(
    ret$n_retention_frac[ret$category == "Dairy Cattle"],
    ret$n_retention_frac[ret$category == "Other Cattle"]
  )
})

test_that("livestock_production_defaults and feed_characteristics obey bounds", {
  lpd <- whep::livestock_production_defaults
  expect_identical(
    names(lpd),
    c(
      "category",
      "fat_percent",
      "protein_percent",
      "lactose_percent",
      "weight_gain_kg_day",
      "work_hours_day",
      "pregnant_fraction"
    )
  )
  expect_equal(nrow(lpd), 10L)
  expect_false(anyNA(lpd))
  .expect_unique_key(lpd, "category", "livestock_production_defaults")

  milked <- c("Dairy Cattle", "Buffalo", "Sheep", "Goats", "Camels")
  non_milked <- setdiff(lpd$category, milked)
  expect_true(all(lpd$fat_percent[lpd$category %in% milked] > 0))
  expect_true(all(lpd$protein_percent[lpd$category %in% milked] > 0))
  expect_true(all(lpd$lactose_percent[lpd$category %in% milked] > 0))
  expect_true(all(lpd$fat_percent[lpd$category %in% non_milked] == 0))
  expect_true(all(lpd$protein_percent[lpd$category %in% non_milked] == 0))
  expect_true(all(lpd$lactose_percent[lpd$category %in% non_milked] == 0))
  expect_true(all(lpd$work_hours_day >= 0 & lpd$work_hours_day <= 12))
  expect_true(all(lpd$pregnant_fraction >= 0 & lpd$pregnant_fraction <= 1))
  expect_gt(lpd$pregnant_fraction[lpd$category == "Dairy Cattle"], 0)
  expect_gt(lpd$weight_gain_kg_day[lpd$category == "Other Cattle"], 0)

  fc <- whep::feed_characteristics
  expect_identical(
    names(fc),
    c(
      "diet_quality",
      "de_percent",
      "ndf_percent",
      "ge_content_mj_kg_dm",
      "cp_percent"
    )
  )
  expect_equal(nrow(fc), 3L)
  expect_false(anyNA(fc))
  fc_ord <- fc[match(c("High", "Medium", "Low"), fc$diet_quality), ]
  expect_true(all(diff(fc_ord$de_percent) < 0))
  expect_true(all(diff(fc_ord$cp_percent) < 0))
  expect_true(all(diff(fc_ord$ndf_percent) > 0))
  expect_equal(unique(fc$ge_content_mj_kg_dm), 18.45)
})

test_that("regional_mms_distribution joins cleanly to every downstream table", {
  mms <- whep::regional_mms_distribution
  expect_equal(nrow(mms), 231L)
  expect_false(anyNA(mms))
  .expect_unique_key(
    mms,
    c("source", "region", "species", "mms_type"),
    "regional_mms_distribution"
  )
  expect_true(all(mms$fraction > 0 & mms$fraction <= 1))

  totals <- mms |>
    dplyr::summarise(
      total = sum(.data$fraction),
      .by = c("source", "region", "species")
    )
  expect_equal(totals$total, rep(1, nrow(totals)), tolerance = 1e-12)

  # Every placeholder species has a Global fallback in gleam_2_0.
  ph_sp <- unique(mms$species[mms$source == "placeholder"])
  g2_global_sp <- unique(
    mms$species[mms$source == "gleam_2_0" & mms$region == "Global"]
  )
  expect_true(all(ph_sp %in% g2_global_sp))

  # Every MMS label joins with zero NAs across all 3 climate zones in both
  # climate_mcf and both editions of climate_mcf_ipcc, plus both EF3 editions.
  grid <- tidyr::expand_grid(
    mms_type = unique(mms$mms_type),
    climate_zone = c("Cool", "Temperate", "Warm")
  )
  j_cm <- dplyr::left_join(
    grid,
    whep::climate_mcf,
    by = c("mms_type", "climate_zone")
  )
  expect_false(anyNA(j_cm$mcf_percent))
  for (ed in c("ipcc_2006", "ipcc_2019")) {
    j_ipcc <- dplyr::left_join(
      grid,
      dplyr::filter(whep::climate_mcf_ipcc, .data$edition == ed),
      by = c("mms_type", "climate_zone")
    )
    expect_false(anyNA(j_ipcc$mcf_percent), info = ed)
  }
  for (ed in c("ipcc_2019", "as_shipped")) {
    expect_true(
      all(unique(mms$mms_type) %in% whep:::.manure_ef3(ed)$mms_type),
      info = ed
    )
  }
})

test_that("temperature_adjustment partitions (-Inf, Inf) and drives NEm", {
  ta <- whep::temperature_adjustment
  expect_identical(
    names(ta),
    c("temp_range", "temp_min", "temp_max", "adjustment_factor")
  )
  expect_equal(nrow(ta), 3L)
  expect_false(anyNA(ta))
  .expect_unique_key(ta, "temp_range", "temperature_adjustment")

  ord <- ta[order(ta$temp_min), ]
  expect_equal(ord$temp_min[1L], -Inf)
  expect_equal(ord$temp_max[nrow(ord)], Inf)
  expect_true(all(ord$temp_min < ord$temp_max))
  expect_equal(ord$temp_max[-nrow(ord)], ord$temp_min[-1L])
  expect_equal(ord$adjustment_factor, c(0.2, 0.0, 0.1))

  # Half-open [temp_min, temp_max) behavior in the live consumer.
  temps <- c(-10, 4.99, 5, 15, 24.99, 25, 40)
  expect_equal(
    whep:::.temp_adjustment_of(temps),
    c(0.2, 0.2, 0.0, 0.0, 0.0, 0.1, 0.1)
  )
  expect_equal(whep:::.temp_adjustment_of(whep:::.assumed_temperature_c()), 0.0)

  # NA temperature_c warns and assumes thermoneutral 15 C.
  with_gap <- tibble::tibble(species = "Cattle", temperature_c = c(0, NA, 30))
  expect_warning(
    whep:::.join_temperature_adjustment(with_gap),
    "temperature_c"
  )
  out <- suppressWarnings(whep:::.join_temperature_adjustment(with_gap))
  expect_equal(out$temp_adjustment, c(0.2, 0.0, 0.1))
  expect_identical(out$method_energy[2L], "temp_assumed_15C")
})

test_that("indirect_n2o_ef holds both IPCC editions over all five parameters", {
  x <- whep::indirect_n2o_ef
  expect_identical(names(x), c("edition", "parameter", "value", "description"))
  expect_equal(nrow(x), 10L)
  expect_false(anyNA(x))
  .expect_unique_key(x, c("edition", "parameter"), "indirect_n2o_ef")
  expect_true(all(x$value > 0 & x$value < 1))
  expect_true(all(nzchar(x$description)))

  params <- c(
    "ef4_volatilization",
    "ef5_leaching",
    "frac_gasms",
    "frac_leach",
    "frac_gasm"
  )
  for (ed in c("ipcc_2019", "ipcc_2006")) {
    expect_setequal(x$parameter[x$edition == ed], params)
  }

  val_of <- function(ed, p) x$value[x$edition == ed & x$parameter == p]
  expect_equal(val_of("ipcc_2019", "ef4_volatilization"), 0.010)
  expect_equal(val_of("ipcc_2019", "ef5_leaching"), 0.011)
  expect_equal(val_of("ipcc_2019", "frac_leach"), 0.24)
  expect_equal(val_of("ipcc_2019", "frac_gasm"), 0.21)
  expect_equal(val_of("ipcc_2019", "frac_gasms"), 0.20)
  expect_equal(val_of("ipcc_2006", "ef4_volatilization"), 0.010)
  expect_equal(val_of("ipcc_2006", "ef5_leaching"), 0.0075)
  expect_equal(val_of("ipcc_2006", "frac_leach"), 0.30)
  expect_equal(val_of("ipcc_2006", "frac_gasm"), 0.20)
  expect_equal(val_of("ipcc_2006", "frac_gasms"), 0.20)
})

test_that("uncertainty_ranges brackets unity and drives uncertainty bounds", {
  ur <- whep::uncertainty_ranges
  expect_identical(
    names(ur),
    c("parameter", "lower_mult", "upper_mult", "distribution")
  )
  expect_equal(nrow(ur), 5L)
  expect_false(anyNA(ur))
  .expect_unique_key(ur, "parameter", "uncertainty_ranges")
  expect_setequal(ur$parameter, c("Ym", "MCF", "Bo", "EF_N2O", "Nex"))
  expect_true(all(ur$lower_mult > 0 & ur$lower_mult < 1 & ur$upper_mult > 1))
  expect_true(all(ur$distribution %in% c("normal", "lognormal")))

  norm <- dplyr::filter(ur, .data$distribution == "normal")
  logn <- dplyr::filter(ur, .data$distribution == "lognormal")
  expect_equal((norm$lower_mult + norm$upper_mult) / 2, rep(1, nrow(norm)))
  expect_equal(logn$lower_mult * logn$upper_mult, rep(1, nrow(logn)))

  # Live consumer applies exact multipliers and warns when no columns match.
  emis <- tibble::tibble(
    enteric_ch4_tier2 = 100,
    manure_ch4_tier2 = 50,
    manure_n2o_total = 10
  )
  bounded <- whep::calculate_uncertainty_bounds(emis)
  expect_equal(bounded$enteric_ch4_tier2_lower, 85)
  expect_equal(bounded$enteric_ch4_tier2_upper, 115)
  expect_equal(bounded$manure_ch4_tier2_lower, 35)
  expect_equal(bounded$manure_ch4_tier2_upper, 65)
  expect_equal(bounded$manure_n2o_total_lower, 5)
  expect_equal(bounded$manure_n2o_total_upper, 20)

  no_emis <- tibble::tibble(species = "Dairy Cattle", heads = 10)
  expect_warning(
    whep::calculate_uncertainty_bounds(no_emis),
    "No emission columns"
  )
  expect_identical(
    suppressWarnings(whep::calculate_uncertainty_bounds(no_emis)),
    no_emis
  )
})

test_that("grazing_energy_coefs matches NRC 2001 and scales activity energy", {
  gc <- whep::grazing_energy_coefs
  expect_identical(names(gc), c("parameter", "value_mj_kg_km", "source"))
  expect_equal(nrow(gc), 1L)
  expect_false(anyNA(gc))
  expect_identical(gc$parameter, "walking_energy_cost")
  expect_equal(gc$value_mj_kg_km, 0.0019)
  expect_equal(gc$value_mj_kg_km, round(0.00045 * 4.184, 4L))
  expect_match(gc$source, "NRC 2001", fixed = TRUE)

  # Live consumer adds walking_cost * weight * grazing_distance_km linearly.
  herd <- tibble::tibble(
    species_gen = c("Cattle", "Cattle", "Sheep", "Sheep"),
    weight = c(500, 500, 50, 50),
    ne_maintenance = c(40, 40, 4, 4),
    activity_coef = c(0.17, 0.17, 0.0107, 0.0107),
    grazing_distance_km = c(0, 5, 0, 5)
  )
  out <- whep:::.calc_energy_activity(herd)
  expect_equal(out$ne_activity[2L] - out$ne_activity[1L], 0.0019 * 500 * 5)
  expect_equal(out$ne_activity[4L] - out$ne_activity[3L], 0.0019 * 50 * 5)
})

test_that("livestock_constants locks all eight physical constants", {
  lc <- whep::livestock_constants
  expect_true(is.list(lc))
  expect_length(lc, 8L)
  expect_true(all(vapply(
    lc,
    \(v) is.numeric(v) && length(v) == 1L,
    logical(1)
  )))
  expect_true(all(vapply(lc, \(v) is.finite(v) && v > 0, logical(1))))

  expect_equal(lc$energy_content_ch4_mj_kg, 55.65)
  expect_equal(lc$ch4_density_kg_m3, 0.67)
  expect_equal(lc$vs_energy_content_mj_kg, 18.45)
  expect_equal(lc$n_to_n2o, 44 / 28, tolerance = 1e-12)
  expect_equal(lc$days_in_year, 365)
  expect_equal(lc$default_de_percent, 65)
  expect_equal(lc$default_ue_fraction, 0.04)
  expect_equal(lc$ev_wool_mj_kg, 24)

  # Consistent with feed_characteristics.
  fc <- whep::feed_characteristics
  expect_equal(lc$vs_energy_content_mj_kg, unique(fc$ge_content_mj_kg_dm))
  expect_equal(
    lc$default_de_percent,
    fc$de_percent[fc$diet_quality == "Medium"]
  )
})
