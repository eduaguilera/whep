# Offline referential-integrity, schema, and physical-bounds invariants across
# all shipped packaged datasets (`data/*.rda`) and `inst/extdata/` CSVs.
#
# All checks run strictly offline (no pins, no network, no `WHEP_*` env vars,
# no `data-raw/` dependency) so they execute identically under `devtools::test`,
# `env -u CI -u NOT_CRAN`, and `R CMD check` on an installed package tarball.
# Known upstream data issues tracked in open issues (#752 biomass_coefs
# proximate/edible-portion anomalies, #2082 gleam_mechanization_levels country
# encoding/whitespace, #399 raw mojibake in vendored harmonization/regions_full)
# are explicitly exempted where documented so this suite locks live invariants
# without false failures.

# Shared helpers ---------------------------------------------------------------

.pkg_lazydata_names <- function() {
  sort(ls(getNamespaceInfo("whep", "lazydata")))
}

.pkg_drop_geom <- function(x) {
  if (!is.data.frame(x)) {
    return(x)
  }
  sf_col <- attr(x, "sf_column")
  keep <- setdiff(names(x), c(sf_col, "geom", "geometry"))
  tibble::as_tibble(unclass(x)[keep])
}

.pkg_read_ext <- function(rel_path) {
  path <- system.file("extdata", rel_path, package = "whep")
  testthat::expect_true(
    nzchar(path) && file.exists(path),
    info = paste("missing inst/extdata file:", rel_path)
  )
  suppressMessages(readr::read_csv(
    path,
    show_col_types = FALSE,
    progress = FALSE
  ))
}

.pkg_all_ext_csvs <- function() {
  root <- system.file("extdata", package = "whep")
  testthat::expect_true(nzchar(root) && dir.exists(root))
  files <- sort(list.files(
    root,
    pattern = "\\.csv$",
    recursive = TRUE,
    full.names = TRUE
  ))
  rel <- substring(files, nchar(root) + 2L)
  keep <- !stringr::str_starts(rel, "examples/")
  stats::setNames(files[keep], rel[keep])
}

.pkg_expect_pk <- function(df, cols, label, allow_na = FALSE) {
  testthat::expect_gt(nrow(df), 0L, label = paste(label, "row count"))
  testthat::expect_true(
    all(cols %in% names(df)),
    info = paste(
      label,
      "missing key columns:",
      toString(setdiff(cols, names(df)))
    )
  )
  sub <- df[, cols, drop = FALSE]
  if (!allow_na) {
    n_na <- sum(purrr::reduce(lapply(sub, is.na), `|`))
    testthat::expect_equal(
      n_na,
      0L,
      info = paste(label, "has NA in primary key:", toString(cols))
    )
  }
  testthat::expect_false(
    vctrs::vec_duplicate_any(sub),
    info = paste(label, "has duplicate primary key:", toString(cols))
  )
}

.pkg_expect_fk <- function(
  child,
  child_col,
  parent,
  parent_col,
  label,
  allow_na = TRUE,
  exclude = character()
) {
  vals <- child[[child_col]]
  if (allow_na) {
    vals <- vals[!is.na(vals)]
  } else {
    testthat::expect_false(
      anyNA(vals),
      info = paste(label, "contains NA foreign keys")
    )
  }
  vals_chr <- unique(as.character(vals))
  vals_chr <- setdiff(vals_chr, exclude)
  testthat::expect_gt(
    length(vals_chr),
    0L,
    label = paste(label, "non-empty FK set")
  )
  parent_chr <- unique(as.character(parent[[parent_col]]))
  missing_keys <- setdiff(vals_chr, parent_chr)
  testthat::expect_length(missing_keys, 0L)
}

.pkg_expect_clean_strings <- function(df, label, skip_cols = character()) {
  char_cols <- setdiff(
    names(df)[vapply(df, is.character, logical(1))],
    skip_cols
  )
  purrr::walk(char_cols, function(col) {
    vals <- df[[col]]
    vals <- vals[!is.na(vals)]
    if (length(vals) == 0L) {
      return(invisible(NULL))
    }
    tag <- paste0(label, "$", col)
    testthat::expect_true(all(validUTF8(vals)), info = paste(tag, "UTF-8"))
    testthat::expect_false(
      any(!nzchar(trimws(vals))),
      info = paste(tag, "empty/whitespace-only string")
    )
    testthat::expect_true(
      all(vals == trimws(vals)),
      info = paste(tag, "leading/trailing whitespace")
    )
    testthat::expect_false(
      any(stringr::str_detect(vals, "[\u00c3\u2320\u0398\uFFFD]")),
      info = paste(tag, "mojibake detected")
    )
  })
}

.pkg_expect_unit_interval <- function(x, label, allow_na = FALSE) {
  vals <- if (allow_na) x[!is.na(x)] else x
  testthat::expect_false(anyNA(vals), info = paste(label, "NA values"))
  testthat::expect_gt(length(vals), 0L, label = paste(label, "non-empty"))
  testthat::expect_true(
    all(is.finite(vals) & vals >= 0 & vals <= 1),
    info = paste(label, "must be finite in [0, 1]")
  )
}

.pkg_expect_nonneg_finite <- function(x, label, allow_na = FALSE) {
  vals <- if (allow_na) x[!is.na(x)] else x
  testthat::expect_false(anyNA(vals), info = paste(label, "NA values"))
  testthat::expect_gt(length(vals), 0L, label = paste(label, "non-empty"))
  testthat::expect_true(
    all(is.finite(vals) & vals >= 0),
    info = paste(label, "must be finite and >= 0")
  )
}

.pkg_split_polity_tokens <- function(x) {
  vals <- x[!is.na(x) & nzchar(trimws(x))]
  unique(trimws(unlist(stringr::str_split(vals, "[,;|]"))))
}

.pkg_check_rda_table <- function(nm, open_inf_cols) {
  obj <- getExportedValue("whep", nm)
  if (!is.data.frame(obj)) {
    testthat::expect_true(is.list(obj) && length(obj) > 0L, info = nm)
    return(invisible(NULL))
  }
  df <- .pkg_drop_geom(obj)
  testthat::expect_gt(nrow(df), 0L, label = paste(nm, "nrow"))
  testthat::expect_gt(ncol(df), 0L, label = paste(nm, "ncol"))
  testthat::expect_false(anyDuplicated(names(df)) > 0L, info = nm)
  testthat::expect_true(all(nzchar(trimws(names(df)))), info = nm)
  bad_names <- grep("^x\\d+$|^\\.\\.\\.\\d+$|^V\\d+$", names(df), value = TRUE)
  testthat::expect_length(bad_names, 0L)

  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  purrr::walk(num_cols, function(col) {
    v <- df[[col]]
    tag <- paste0(nm, "$", col)
    testthat::expect_false(any(is.nan(v)), info = paste(tag, "contains NaN"))
    if (!tag %in% open_inf_cols) {
      testthat::expect_false(
        any(is.infinite(v)),
        info = paste(tag, "contains unexpected Inf")
      )
    }
  })
}

.pkg_check_ext_csv <- function(path, rel, generic_exempt, inf_exempt) {
  df <- suppressMessages(readr::read_csv(
    path,
    show_col_types = FALSE,
    progress = FALSE
  ))
  probs <- readr::problems(df)
  testthat::expect_equal(nrow(probs), 0L, info = paste(rel, "readr problems"))
  testthat::expect_gt(nrow(df), 0L, label = paste(rel, "nrow"))
  testthat::expect_gt(ncol(df), 0L, label = paste(rel, "ncol"))

  if (!rel %in% generic_exempt) {
    bad_cols <- grep("^x\\d+$|^\\.\\.\\.\\d+$|^V\\d+$", names(df), value = TRUE)
    testthat::expect_length(bad_cols, 0L)
  }

  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  purrr::walk(num_cols, function(col) {
    v <- df[[col]]
    tag <- paste0(rel, "$", col)
    testthat::expect_false(any(is.nan(v)), info = paste(tag, "NaN"))
    if (!tag %in% inf_exempt) {
      testthat::expect_false(any(is.infinite(v)), info = paste(tag, "Inf"))
    }
  })

  char_cols <- names(df)[vapply(df, is.character, logical(1))]
  purrr::walk(char_cols, function(col) {
    v <- df[[col]]
    v <- v[!is.na(v)]
    if (length(v) > 0L) {
      testthat::expect_true(all(validUTF8(v)), info = paste0(rel, "$", col))
    }
  })
}

# 1. Universal inventory, rectangularity, and string hygiene -------------------

testthat::test_that("shipped data/*.rda objects have clean schemas", {
  names_all <- .pkg_lazydata_names()
  testthat::expect_gte(length(names_all), 120L)

  open_inf_cols <- c(
    "image_gnm_leaching_factors$soc_max_pct",
    "temperature_adjustment$temp_min",
    "temperature_adjustment$temp_max"
  )
  purrr::walk(names_all, .pkg_check_rda_table, open_inf_cols = open_inf_cols)
})

testthat::test_that("non-example inst/extdata CSVs parse as clean UTF-8", {
  csv_paths <- .pkg_all_ext_csvs()
  testthat::expect_gte(length(csv_paths), 135L)

  generic_exempt <- c(
    "harmonization/biomass_coefs.csv",
    "harmonization/regions_full.csv"
  )
  inf_exempt <- "balances/image_gnm_leaching_factors.csv$soc_max_pct"

  purrr::iwalk(
    csv_paths,
    function(path, rel) {
      .pkg_check_ext_csv(path, rel, generic_exempt, inf_exempt)
    }
  )
})

testthat::test_that("shipped data/*.rda strings are clean UTF-8", {
  names_all <- .pkg_lazydata_names()
  purrr::walk(names_all, function(nm) {
    obj <- getExportedValue("whep", nm)
    if (!is.data.frame(obj)) {
      return(invisible(NULL))
    }
    df <- .pkg_drop_geom(obj)
    # Known upstream CP437 mojibake and trailing space tracked in #2082.
    skip_cols <- if (identical(nm, "gleam_mechanization_levels")) {
      "country"
    } else {
      character()
    }
    .pkg_expect_clean_strings(df, nm, skip_cols = skip_cols)
  })
})

testthat::test_that("key harmonization CSVs have clean UTF-8 keys", {
  key_csvs <- c(
    "whep_inputs.csv",
    "download_sources_manifest.csv",
    "harmonization/diga_crop_bridge.csv",
    "earthstat_mapping.csv",
    "cft_mapping.csv",
    "lpjml_cft_bands.csv",
    "polity_cell_support_map.csv",
    "structural_zeros.csv",
    "harmonization/items_full.csv",
    "harmonization/items_prod_full_raw.csv",
    "items_cbs.csv",
    "items_prod.csv"
  )
  purrr::walk(key_csvs, function(rel) {
    .pkg_expect_clean_strings(.pkg_read_ext(rel), rel)
  })
})

# 2. Primary-key uniqueness across all lookup and harmonization tables ---------

testthat::test_that("item, processing, and admin tables have unique PKs", {
  items_full <- whep::items_full
  .pkg_expect_pk(items_full, "item_cbs", "items_full (item_cbs)")
  items_full_coded <- dplyr::filter(items_full, !is.na(.data$item_cbs_code))
  testthat::expect_equal(nrow(items_full) - nrow(items_full_coded), 1L)
  .pkg_expect_pk(items_full_coded, "item_cbs_code", "items_full (coded)")

  items_prod_full <- whep::items_prod_full
  ipf_coded <- dplyr::filter(items_prod_full, !is.na(.data$item_prod_code))
  testthat::expect_equal(nrow(items_prod_full) - nrow(ipf_coded), 1L)
  .pkg_expect_pk(ipf_coded, "item_prod_code", "items_prod_full (coded)")

  cbs_trade_coded <- dplyr::filter(
    whep::cbs_trade_codes,
    !is.na(.data$item_code_trade)
  )
  .pkg_expect_pk(cbs_trade_coded, "item_code_trade", "cbs_trade_codes (coded)")

  specs <- list(
    list(whep::items_cbs, "item_cbs_code", "items_cbs", FALSE),
    list(whep::items_prod, "item_prod_code", "items_prod", FALSE),
    list(
      whep::biomass_coefs,
      c("Name_biomass", "Category"),
      "biomass_coefs",
      TRUE
    ),
    list(
      whep::cb_processing,
      c("ProcessedItem", "item_cbs"),
      "cb_processing",
      FALSE
    ),
    list(whep::cft_mapping, "item_prod_code", "cft_mapping", FALSE),
    list(whep::animals_codes, "item_cbs_code", "animals_codes", FALSE),
    list(whep::feed_taxonomy, "item_cbs", "feed_taxonomy", FALSE),
    list(whep::fao56_root_depth, "item_prod_code", "fao56_root_depth", FALSE),
    list(
      whep::regime_yield_crop_mapping,
      "item_prod_code",
      "regime_yield_crop_mapping",
      FALSE
    ),
    list(whep::primary_double, "item_prod_code", "primary_double", FALSE),
    list(whep::liv_lu_coefs, "Animal_class", "liv_lu_coefs", FALSE),
    list(whep::crops_eurostat, "Crop", "crops_eurostat", FALSE),
    list(whep::conv_krausmann, "item_cbs_code", "conv_krausmann", FALSE),
    list(
      whep::conv_bouwman,
      c("item_bouwman", "feed_type", "year", "region_bouwman"),
      "conv_bouwman",
      FALSE
    ),
    list(
      whep::admin_items_eurostat,
      c("source_table", "class_key"),
      "admin_items_eurostat",
      FALSE
    ),
    list(
      whep::admin_items_jrc,
      c("source_table", "class_key"),
      "admin_items_jrc",
      FALSE
    ),
    list(
      whep::admin_items_nass,
      c("source_table", "class_key"),
      "admin_items_nass",
      FALSE
    ),
    list(
      whep::admin_items_sidra,
      c("source_table", "class_key"),
      "admin_items_sidra",
      FALSE
    ),
    list(
      whep::admin_species_eurostat,
      c("source_table", "class_key"),
      "admin_species_eurostat",
      FALSE
    ),
    list(
      whep::admin_species_nass,
      c("source_table", "class_key"),
      "admin_species_nass",
      FALSE
    ),
    list(
      whep::admin_species_sidra,
      c("source_table", "class_key"),
      "admin_species_sidra",
      FALSE
    )
  )
  purrr::walk(specs, \(s) .pkg_expect_pk(s[[1]], s[[2]], s[[3]], s[[4]]))
})

testthat::test_that("polity, crosswalk, and alias tables have unique PKs", {
  pol <- .pkg_drop_geom(whep::polities)
  specs <- list(
    list(pol, "polity_code", "polities", FALSE),
    list(whep::polity_regions, "polity_code", "polity_regions", FALSE),
    list(
      whep::polity_area_crosswalk,
      c("area_code", "polity_code"),
      "polity_area_crosswalk (area+polity)",
      TRUE
    ),
    list(
      whep::polity_area_crosswalk,
      c("area_code", "polity_code", "map_year_start", "map_year_end"),
      "polity_area_crosswalk (full window)",
      TRUE
    ),
    list(whep::polity_code_renames, "old_code", "polity_code_renames", FALSE),
    list(
      whep::polity_containment,
      c("member_code", "container_code", "start_year", "end_year"),
      "polity_containment",
      FALSE
    ),
    list(
      whep::polity_label_aliases,
      c("source", "source_label", "year_start", "year_end", "indicator"),
      "polity_label_aliases",
      TRUE
    ),
    list(
      whep::polity_label_item_corrections,
      c(
        "source",
        "source_label",
        "item",
        "year_start",
        "year_end",
        "unit",
        "indicator"
      ),
      "polity_label_item_corrections",
      TRUE
    ),
    list(
      whep::iso3_successor_map,
      c("modern_iso3", "year"),
      "iso3_successor_map",
      FALSE
    ),
    list(
      .pkg_read_ext("polity_cell_support_map.csv"),
      c("polity_code", "start_year", "end_year"),
      "polity_cell_support_map.csv",
      FALSE
    )
  )
  purrr::walk(specs, \(s) .pkg_expect_pk(s[[1]], s[[2]], s[[3]], s[[4]]))
})

testthat::test_that("soil, balance, SJOS-N, and series tables have PKs", {
  specs <- list(
    list(
      whep::soil_hydraulic_by_texture,
      "usda_texture_class",
      "soil_hydraulic_by_texture",
      FALSE
    ),
    list(whep::hwsd_texture_usda, "t_usda_tex", "hwsd_texture_usda", FALSE),
    list(whep::uncertainty_ranges, "parameter", "uncertainty_ranges", FALSE),
    list(whep::sjos_levels, "level", "sjos_levels (level)", FALSE),
    list(whep::sjos_levels, "order", "sjos_levels (order)", FALSE),
    list(whep::nourish_levels, "level", "nourish_levels (level)", FALSE),
    list(whep::nourish_levels, "order", "nourish_levels (order)", FALSE),
    list(
      whep::nourishment_thresholds,
      c("metric", "bound"),
      "nourishment_thresholds",
      FALSE
    ),
    list(whep::n_boundary_params, "parameter", "n_boundary_params", FALSE),
    list(
      whep::n_attenuation_constants,
      "constant",
      "n_attenuation_constants",
      FALSE
    ),
    list(whep::amg_h_by_input_type, "input_type", "amg_h_by_input_type", FALSE),
    list(whep::drainage_ranges, "drainage_rate", "drainage_ranges", FALSE),
    list(whep::som_ranges, "som_content", "som_ranges", FALSE),
    list(
      whep::soil_cn_ratios,
      c("cropland_class", "management"),
      "soil_cn_ratios",
      FALSE
    ),
    list(
      whep::residue_humification,
      "input_type",
      "residue_humification",
      FALSE
    ),
    list(
      whep::soc_turnover_params,
      c("model", "component", "parameter"),
      "soc_turnover_params",
      FALSE
    ),
    list(
      whep::soc_soil_cover_curve,
      c("land_use", "months_from_peak"),
      "soc_soil_cover_curve",
      FALSE
    ),
    list(
      whep::n2o_efs_disaggregated,
      c("irrig_type", "climate"),
      "n2o_efs_disaggregated",
      FALSE
    ),
    list(
      whep::n2o_efs_ipcc2006,
      c("irrig_type", "climate"),
      "n2o_efs_ipcc2006",
      FALSE
    ),
    list(
      whep::fertiliser_n2o_modifiers,
      c("fert_type", "climate"),
      "fertiliser_n2o_modifiers",
      FALSE
    ),
    list(
      whep::ipcc_2019_soil_n_ef,
      c("parameter", "disaggregation"),
      "ipcc_2019_soil_n_ef",
      FALSE
    ),
    list(
      whep::meisinger_denitrification,
      c(
        "fert_cat",
        "tillage",
        "som_content",
        "climate_cat",
        "drainage_rate",
        "climate"
      ),
      "meisinger_denitrification",
      FALSE
    ),
    list(
      whep::subsoil_no3_reduction,
      c("fert_type", "climate", "irrig_cat"),
      "subsoil_no3_reduction",
      FALSE
    ),
    list(
      whep::manner_params,
      c("category", "key", "sub_key"),
      "manner_params",
      TRUE
    ),
    list(
      whep::manner_default_technique_mix,
      c("technique", "delay_bin"),
      "manner_default_technique_mix",
      FALSE
    ),
    list(
      whep::manner_incorporation_factor,
      c("manure_type", "delay_bin"),
      "manner_incorporation_factor",
      FALSE
    ),
    list(
      whep::manner_rain_factor,
      c("fertiliser", "ph_class", "rainfall_class"),
      "manner_rain_factor",
      FALSE
    ),
    list(
      whep::manner_rate_factor,
      c("fertiliser", "soil_type", "rate_bin"),
      "manner_rate_factor",
      FALSE
    ),
    list(
      whep::manure_inorganic_n,
      c("species", "manure_stream"),
      "manure_inorganic_n",
      FALSE
    ),
    list(
      whep::image_gnm_leaching_factors,
      c("factor", "class"),
      "image_gnm_leaching_factors",
      FALSE
    ),
    list(
      whep::image_gnm_runoff_factors,
      c("factor", "class"),
      "image_gnm_runoff_factors",
      FALSE
    ),
    list(
      whep::max_intake_share,
      c("livestock_category", "var", "var_value"),
      "max_intake_share",
      FALSE
    ),
    list(
      whep::human_n_reference,
      c("area_code", "year"),
      "human_n_reference",
      FALSE
    ),
    list(
      whep::human_kgn_cap_reference,
      "year",
      "human_kgn_cap_reference",
      FALSE
    ),
    list(
      whep::human_kgn_cap_total_reference,
      "year",
      "human_kgn_cap_total_reference",
      FALSE
    ),
    list(
      whep::smil_2001_synthetic_n_global,
      "year",
      "smil_2001_synthetic_n_global",
      FALSE
    ),
    list(
      whep::lassaletta_grassland_share,
      c("Country", "year"),
      "lassaletta_grassland_share",
      FALSE
    ),
    list(
      whep::coello_synthetic_n,
      c("year", "area_code", "item_cbs_code"),
      "coello_synthetic_n",
      FALSE
    ),
    list(
      whep::mueller_synthetic_n,
      c("proc_code", "crop_original", "iso3c"),
      "mueller_synthetic_n",
      FALSE
    ),
    list(whep::crops_manure_n, c("Crop_name", "ISO"), "crops_manure_n", FALSE),
    list(
      whep::europe_fao_spain_trade,
      c("Element", "Item", "Year"),
      "europe_fao_spain_trade",
      FALSE
    )
  )
  purrr::walk(specs, \(s) .pkg_expect_pk(s[[1]], s[[2]], s[[3]], s[[4]]))
})

testthat::test_that("manifest, mapping, feed, and coef CSVs have PKs", {
  wi_csv <- .pkg_read_ext("whep_inputs.csv")
  .pkg_expect_pk(whep::whep_inputs, "alias", "whep_inputs")
  .pkg_expect_pk(wi_csv, "alias", "whep_inputs.csv")
  testthat::expect_setequal(whep::whep_inputs$alias, wi_csv$alias)

  csv_specs <- list(
    list("download_sources_manifest.csv", "dataset", FALSE),
    list("download_sources_manifest.csv", c("script", "dataset"), FALSE),
    list(
      "harmonization/diga_crop_bridge.csv",
      c("diga_crop", "source_slug"),
      TRUE
    ),
    list("earthstat_mapping.csv", "earthstat_name", FALSE),
    list("coello_mapping.csv", "item_prod_code", FALSE),
    list("cow_to_lpjml.csv", "area_code", FALSE),
    list("lpjml_cft_bands.csv", c("output", "band"), FALSE),
    list("mirca_mapping.csv", "mirca_class", FALSE),
    list("mirca_season.csv", "item_cbs_code", FALSE),
    list("livestock_mapping.csv", "item_code", FALSE),
    list("structural_zeros.csv", "rule_id", FALSE),
    list("source_flags.csv", "source", FALSE),
    list("flag_reliability.csv", "flag", TRUE),
    list("imputation_catalogue.csv", "method_id", FALSE),
    list("imputation_methods.csv", c("source", "method_id"), FALSE),
    list("harmonization/fishstat_cbs_bridge.csv", "isscaap_group", FALSE),
    list("grafs_crop_categories.csv", "Name_biomass", FALSE),
    list("fallow_propensity.csv", c("item_cbs_code", "zone"), FALSE),
    list("admin_stats_pins_manifest.csv", "alias", FALSE),
    list("jrc_subnational_source_manifest.csv", "relative_path", FALSE),
    list("critical_n_source_manifest.csv", "relative_path", FALSE),
    list("manure/ef3prp_species_class.csv", c("vocabulary", "species"), FALSE),
    list(
      "manure/manure_loss_fractions.csv",
      c("mms_type", "animal_category"),
      FALSE
    ),
    list("manure/manure_storage_c_loss.csv", c("mms_type", "species"), FALSE),
    list("manure/manure_to_soil_sources.csv", "source_id", FALSE),
    list("feed/feed_cats.csv", "Cat_1", FALSE),
    list("feed/feed_items.csv", "item_cbs", FALSE),
    list("feed/livestock_category_crosswalk.csv", "live_anim_code", FALSE),
    list("feed/species_taxonomy_bridge.csv", "livestock_category", FALSE),
    list("balances/hwsd_drainage_classes.csv", "drainage_code", FALSE),
    list(
      "balances/hwsd_histosol_units.csv",
      c("symbol_column", "symbol"),
      FALSE
    ),
    list("balances/hwsd_texture_fao_limits.csv", "limit", FALSE),
    list("balances/som_cn_bounds.csv", "cropland_class", FALSE),
    list("balances/som_marginal_cn.csv", "method", FALSE),
    list("coefs/bio_coefs.csv", "item_prod_code", FALSE),
    list("coefs/bnf.csv", "name_bnf", FALSE),
    list("coefs/bnf_climate_params.csv", "climate_type", FALSE),
    list("coefs/bnf_provenance.csv", c("name_bnf", "coefficient"), FALSE),
    list(
      "coefs/carcass_dressing_percentages.csv",
      c("species", "polity_code"),
      FALSE
    ),
    list("coefs/cereal_bran_rates.csv", "item_cbs_code", FALSE),
    list("coefs/crop_residue_item_map.csv", "item_prod_code", FALSE),
    list("coefs/crop_rs_n_response.csv", "crop_group", FALSE),
    list("coefs/fertiliser_product_n_content.csv", "product_code", FALSE),
    list("coefs/food_loss_item_groups.csv", "item_cbs_code", FALSE),
    list(
      "coefs/food_loss_regions.csv",
      c("annex1_name", "iso3c", "area_code"),
      TRUE
    ),
    list("coefs/food_loss_wedge.csv", c("region", "loss_group", "step"), FALSE),
    list("coefs/hi_crop_ranges.csv", "crop_group", FALSE),
    list(
      "coefs/ipcc_2006_n_excretion_tier1.csv",
      c("edition", "region", "category"),
      FALSE
    ),
    list(
      "coefs/ipcc_2019_refinement_enteric_ef.csv",
      c("edition", "region", "category", "productivity_system"),
      FALSE
    ),
    list(
      "coefs/ipcc_2019_refinement_n_excretion_tier1.csv",
      c("edition", "region", "category", "productivity_system"),
      FALSE
    ),
    list(
      "coefs/ipcc_2019_refinement_n2o_ef3.csv",
      c("edition", "system", "animal_class", "climate_disaggregation"),
      FALSE
    ),
    list("coefs/ipcc_crop_mapping.csv", "item_prod_code", FALSE),
    list("coefs/ipcc_residue_coefs.csv", "ipcc_crop", FALSE),
    list("coefs/ipcc_root_coefs.csv", "ipcc_crop", FALSE),
    list("coefs/irr_residue_crop_adj.csv", "crop_group", FALSE),
    list("coefs/irrigation_adj.csv", "water_regime", FALSE),
    list("coefs/legs_spontweeds.csv", "land_use", FALSE),
    list("coefs/live_animal_nutrients.csv", "item_cbs_code", FALSE),
    list(
      "coefs/modern_variety_adoption.csv",
      c("region_hanpp", "crop_group", "year"),
      FALSE
    ),
    list("coefs/n_input_rs_adj.csv", "n_input_class", FALSE),
    list("coefs/names_bnf.csv", "item_prod_code", FALSE),
    list(
      "coefs/npp_model_coefs.csv",
      c("model", "component", "parameter"),
      FALSE
    ),
    list("coefs/protein_digestibility.csv", "item_cbs_code", FALSE),
    list("coefs/protein_digestibility_items.csv", "item_cbs_code", FALSE),
    list("coefs/protein_digestibility_trs935.csv", "source_name", FALSE),
    list("coefs/protein_requirement.csv", c("age_class", "sex"), FALSE),
    list("coefs/protein_scoring_pattern.csv", "age_class", FALSE),
    list("coefs/pure_legs.csv", "name_bnf", FALSE),
    list(
      "coefs/reindeer_ipcc_coefs.csv",
      c("edition", "species", "parameter"),
      FALSE
    ),
    list(
      "coefs/residue_feed_assignment.csv",
      c("cat_krausmann", "region_wirsenius"),
      FALSE
    ),
    list("coefs/residue_feed_fraction.csv", "region_un_sub", FALSE),
    list(
      "coefs/residue_recovery.csv",
      c("cat_krausmann", "region_krausmann"),
      FALSE
    ),
    list("coefs/residue_shares.csv", c("item_prod_code", "year"), FALSE),
    list(
      "coefs/typical_animal_mass.csv",
      c("item_code", "item_cbs", "region"),
      FALSE
    ),
    list("coefs/weed_npp_scaling.csv", c("item_prod_code", "year"), FALSE)
  )
  purrr::walk(csv_specs, function(s) {
    .pkg_expect_pk(.pkg_read_ext(s[[1]]), s[[2]], s[[1]], s[[3]])
  })
})

# 3. Cross-table foreign-key referential integrity -----------------------------

testthat::test_that("polity-keyed tables satisfy FK integrity", {
  pol <- .pkg_drop_geom(whep::polities)
  pac <- whep::polity_area_crosswalk
  preg <- whep::polity_regions
  pcr <- whep::polity_code_renames
  pcs <- .pkg_read_ext("polity_cell_support_map.csv")
  cdp <- .pkg_read_ext("coefs/carcass_dressing_percentages.csv")
  sz <- .pkg_read_ext("structural_zeros.csv")
  flw <- .pkg_read_ext("coefs/food_loss_wedge.csv")

  # Exact 1:1 bijection between polities and polity_regions.
  testthat::expect_setequal(preg$polity_code, pol$polity_code)

  # Direct foreign keys into polities$polity_code.
  .pkg_expect_fk(
    pac,
    "polity_code",
    pol,
    "polity_code",
    "polity_area_crosswalk -> polities"
  )
  .pkg_expect_fk(
    whep::polity_label_aliases,
    "polity_code",
    pol,
    "polity_code",
    "polity_label_aliases -> polities"
  )
  .pkg_expect_fk(
    whep::polity_label_item_corrections,
    "polity_code",
    pol,
    "polity_code",
    "polity_label_item_corrections -> polities",
    exclude = "UNROUTED"
  )
  .pkg_expect_fk(
    whep::polity_containment,
    "member_code",
    pol,
    "polity_code",
    "polity_containment$member_code -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::polity_containment,
    "container_code",
    pol,
    "polity_code",
    "polity_containment$container_code -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    pcr,
    "new_code",
    pol,
    "polity_code",
    "polity_code_renames$new_code -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::iso3_successor_map,
    "polity_code",
    pol,
    "polity_code",
    "iso3_successor_map -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    pcs,
    "polity_code",
    pol,
    "polity_code",
    "polity_cell_support_map$polity_code -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    pcs,
    "target_polity_code",
    pol,
    "polity_code",
    "polity_cell_support_map$target -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::human_n_reference,
    "polity_code",
    pol,
    "polity_code",
    "human_n_reference -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::urban_n_reference,
    "polity_code",
    pol,
    "polity_code",
    "urban_n_reference -> polities",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::gleam_geographic_hierarchy,
    "reporting_polity_code",
    pol,
    "polity_code",
    "gleam_geographic_hierarchy -> polities"
  )
  .pkg_expect_fk(
    cdp,
    "polity_code",
    pol,
    "polity_code",
    "carcass_dressing_percentages -> polities",
    exclude = "GLOBAL"
  )
  .pkg_expect_fk(
    sz,
    "polity_code",
    pol,
    "polity_code",
    "structural_zeros -> polities",
    exclude = "*"
  )

  # Renamed codes are retired and unchained.
  testthat::expect_false(any(pcr$old_code %in% pol$polity_code))
  testthat::expect_false(any(pcr$old_code %in% pcr$new_code))
  testthat::expect_true(all(pcr$old_code != pcr$new_code))

  # Predecessor / successor graph stays closed inside polities.
  preds <- .pkg_split_polity_tokens(pol$predecessor)
  succs <- .pkg_split_polity_tokens(pol$successor)
  testthat::expect_gt(length(preds), 100L)
  testthat::expect_gt(length(succs), 100L)
  testthat::expect_true(all(preds %in% pol$polity_code))
  testthat::expect_true(all(succs %in% pol$polity_code))

  # Shared attributes agree across joined polity tables.
  pac_join <- dplyr::inner_join(
    dplyr::filter(pac, !is.na(.data$polity_code)),
    pol,
    by = "polity_code",
    suffix = c("_cw", "_pol")
  )
  testthat::expect_gt(nrow(pac_join), 300L)
  testthat::expect_identical(pac_join$polity_start_year, pac_join$start_year)
  testthat::expect_identical(pac_join$polity_end_year, pac_join$end_year)
  testthat::expect_identical(pac_join$polity_name_cw, pac_join$polity_name_pol)
  testthat::expect_identical(pac_join$polity_type_cw, pac_join$polity_type_pol)
  testthat::expect_identical(
    pac_join$has_geometry_cw,
    pac_join$has_geometry_pol
  )

  reg_join <- dplyr::inner_join(
    preg,
    pol,
    by = "polity_code",
    suffix = c("_reg", "_pol")
  )
  testthat::expect_equal(nrow(reg_join), nrow(pol))
  testthat::expect_identical(reg_join$polity_name_reg, reg_join$polity_name_pol)
  testthat::expect_identical(reg_join$iso3c_reg, reg_join$iso3c_pol)
  testthat::expect_identical(reg_join$continent_reg, reg_join$continent_pol)

  # Regional vocabularies align with downstream coefficient tables.
  .pkg_expect_fk(
    preg,
    "food_loss_region",
    flw,
    "region",
    "polity_regions$food_loss_region -> food_loss_wedge"
  )
  .pkg_expect_fk(
    preg,
    "gleam_region",
    whep::gleam_geographic_hierarchy,
    "gleam_region",
    "polity_regions$gleam_region -> gleam_geographic_hierarchy"
  )
})

testthat::test_that("item, CFT, and crop bridges satisfy FK integrity", {
  ipf <- whep::items_prod_full
  ip <- whep::items_prod
  ifull <- whep::items_full
  bc <- whep::biomass_coefs
  diga <- .pkg_read_ext("harmonization/diga_crop_bridge.csv")
  es <- .pkg_read_ext("earthstat_mapping.csv")
  lpj <- .pkg_read_ext("lpjml_cft_bands.csv")
  coello_m <- .pkg_read_ext("coello_mapping.csv")
  mirca_m <- .pkg_read_ext("mirca_mapping.csv")
  mirca_s <- .pkg_read_ext("mirca_season.csv")
  fish_b <- .pkg_read_ext("harmonization/fishstat_cbs_bridge.csv")
  fallow <- .pkg_read_ext("fallow_propensity.csv")
  sz <- .pkg_read_ext("structural_zeros.csv")
  asp <- .pkg_read_ext("admin_stats_pins_manifest.csv")
  feed_it <- .pkg_read_ext("feed/feed_items.csv")

  # DIGA crop bridge -> items_prod_full and items_full.
  .pkg_expect_fk(
    diga,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "diga_crop_bridge -> items_prod_full"
  )
  .pkg_expect_fk(
    diga,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "diga_crop_bridge -> items_full"
  )

  # cft_mapping -> items_prod_full, items_prod, LPJmL CFT bands, and LUH2 set.
  cft <- whep::cft_mapping
  .pkg_expect_fk(
    cft,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "cft_mapping -> items_prod_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    cft,
    "item_prod_code",
    ip,
    "item_prod_code",
    "cft_mapping -> items_prod",
    allow_na = FALSE
  )
  cft_lpj_norm <- stringr::str_replace_all(cft$cft_lpjml, "_", " ")
  testthat::expect_true(all(cft_lpj_norm %in% lpj$crop))
  testthat::expect_true(all(
    cft$luh2_type %in% c("c3ann", "c3nfx", "c3per", "c4ann")
  ))

  # regime_yield_crop_mapping -> items_prod_full and LPJmL CFT bands.
  ry <- whep::regime_yield_crop_mapping
  .pkg_expect_fk(
    ry,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "regime_yield_crop_mapping -> items_prod_full",
    allow_na = FALSE
  )
  ry_cft <- ry$lpjml_cft[!is.na(ry$lpjml_cft)]
  testthat::expect_true(all(
    stringr::str_replace_all(ry_cft, "_", " ") %in% lpj$crop
  ))

  # EarthStat, FAO56 root depth, Coello, MIRCA, primary_double, and admin.
  .pkg_expect_fk(
    es,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "earthstat_mapping -> items_prod_full"
  )
  .pkg_expect_fk(
    es,
    "item_prod_code",
    ip,
    "item_prod_code",
    "earthstat_mapping -> items_prod"
  )
  testthat::expect_setequal(
    whep::fao56_root_depth$item_prod_code,
    ip$item_prod_code
  )
  .pkg_expect_fk(
    coello_m,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "coello_mapping -> items_prod_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    mirca_m,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "mirca_mapping -> items_prod_full"
  )
  .pkg_expect_fk(
    whep::primary_double,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "primary_double -> items_prod_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::items_prim,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "items_prim -> items_prod_full"
  )
  .pkg_expect_fk(
    whep::admin_items_eurostat,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "admin_items_eurostat -> items_prod_full"
  )
  .pkg_expect_fk(
    whep::admin_items_jrc,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "admin_items_jrc -> items_prod_full"
  )
  .pkg_expect_fk(
    whep::admin_items_nass,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "admin_items_nass -> items_prod_full"
  )
  .pkg_expect_fk(
    whep::admin_items_sidra,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "admin_items_sidra -> items_prod_full"
  )

  # CBS item links -> items_full and biomass_coefs.
  .pkg_expect_fk(
    ipf,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "items_prod_full -> items_full"
  )
  .pkg_expect_fk(
    whep::items_prim,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "items_prim -> items_full"
  )
  .pkg_expect_fk(
    mirca_s,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "mirca_season -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    fish_b,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "fishstat_cbs_bridge -> items_full"
  )
  .pkg_expect_fk(
    fallow,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "fallow_propensity -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::conv_krausmann,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "conv_krausmann -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::animals_codes,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "animals_codes -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::cb_processing,
    "ProcessedItem",
    ifull,
    "item_cbs",
    "cb_processing$ProcessedItem -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    ifull,
    "Name_biomass",
    bc,
    "Name_biomass",
    "items_full -> biomass_coefs"
  )
  .pkg_expect_fk(
    ipf,
    "Name_biomass",
    bc,
    "Name_biomass",
    "items_prod_full -> biomass_coefs"
  )

  # Exact 1:1 CBS item coverage in feed_taxonomy and feed_items.
  testthat::expect_setequal(whep::feed_taxonomy$item_cbs, ifull$item_cbs)
  testthat::expect_setequal(feed_it$item_cbs, ifull$item_cbs)

  # Structural zeros item codes resolve in their declared code space.
  sz_prod <- dplyr::filter(sz, .data$item_code_type == "item_prod_code")
  sz_cbs <- dplyr::filter(sz, .data$item_code_type == "item_cbs_code")
  .pkg_expect_fk(
    sz_prod,
    "item_code",
    ipf,
    "item_prod_code",
    "structural_zeros -> items_prod_full",
    exclude = "*"
  )
  .pkg_expect_fk(
    sz_cbs,
    "item_code",
    ifull,
    "item_cbs_code",
    "structural_zeros -> items_full",
    exclude = "*"
  )

  # Coello synthetic N and admin stats manifest links.
  .pkg_expect_fk(
    whep::coello_synthetic_n,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "coello_synthetic_n -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::coello_synthetic_n,
    "area_code",
    whep::polity_area_crosswalk,
    "area_code",
    "coello_synthetic_n -> polity_area_crosswalk",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    asp,
    "alias",
    whep::whep_inputs,
    "alias",
    "admin_stats_pins_manifest -> whep_inputs",
    allow_na = FALSE
  )
})

testthat::test_that("coef, soil, livestock, and manure tables satisfy FKs", {
  ipf <- whep::items_prod_full
  ifull <- whep::items_full
  ac <- whep::animals_codes

  crm <- .pkg_read_ext("coefs/crop_residue_item_map.csv")
  icm <- .pkg_read_ext("coefs/ipcc_crop_mapping.csv")
  irc <- .pkg_read_ext("coefs/ipcc_residue_coefs.csv")
  irt <- .pkg_read_ext("coefs/ipcc_root_coefs.csv")
  bnf <- .pkg_read_ext("coefs/bnf.csv")
  nbnf <- .pkg_read_ext("coefs/names_bnf.csv")
  pl <- .pkg_read_ext("coefs/pure_legs.csv")
  bp <- .pkg_read_ext("coefs/bnf_provenance.csv")
  cbr <- .pkg_read_ext("coefs/cereal_bran_rates.csv")
  flig <- .pkg_read_ext("coefs/food_loss_item_groups.csv")
  flr <- .pkg_read_ext("coefs/food_loss_regions.csv")
  flw <- .pkg_read_ext("coefs/food_loss_wedge.csv")
  pd <- .pkg_read_ext("coefs/protein_digestibility.csv")
  pdi <- .pkg_read_ext("coefs/protein_digestibility_items.csv")
  pdt <- .pkg_read_ext("coefs/protein_digestibility_trs935.csv")
  lan <- .pkg_read_ext("coefs/live_animal_nutrients.csv")
  tam <- .pkg_read_ext("coefs/typical_animal_mass.csv")
  rsh <- .pkg_read_ext("coefs/residue_shares.csv")
  wns <- .pkg_read_ext("coefs/weed_npp_scaling.csv")
  mva <- .pkg_read_ext("coefs/modern_variety_adoption.csv")
  hcr <- .pkg_read_ext("coefs/hi_crop_ranges.csv")
  crsn <- .pkg_read_ext("coefs/crop_rs_n_response.csv")
  irca <- .pkg_read_ext("coefs/irr_residue_crop_adj.csv")
  rfa <- .pkg_read_ext("coefs/residue_feed_assignment.csv")
  rrec <- .pkg_read_ext("coefs/residue_recovery.csv")
  liv_m <- .pkg_read_ext("livestock_mapping.csv")
  lcc <- .pkg_read_ext("feed/livestock_category_crosswalk.csv")
  stb <- .pkg_read_ext("feed/species_taxonomy_bridge.csv")
  hdc <- .pkg_read_ext("balances/hwsd_drainage_classes.csv")
  mlf <- .pkg_read_ext("manure/manure_loss_fractions.csv")
  mscl <- .pkg_read_ext("manure/manure_storage_c_loss.csv")

  # Crop/residue/IPCC/BNF coefficient chains.
  .pkg_expect_fk(
    crm,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "crop_residue_item_map -> items_prod_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    crm,
    "residue_item_cbs_code",
    ifull,
    "item_cbs_code",
    "crop_residue_item_map -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    icm,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "ipcc_crop_mapping -> items_prod_full",
    exclude = "biomass_mixed_swards"
  )
  .pkg_expect_fk(
    icm,
    "ipcc_crop",
    irc,
    "ipcc_crop",
    "ipcc_crop_mapping -> ipcc_residue_coefs"
  )
  .pkg_expect_fk(
    icm,
    "ipcc_crop",
    irt,
    "ipcc_crop",
    "ipcc_crop_mapping -> ipcc_root_coefs"
  )
  testthat::expect_setequal(irc$ipcc_crop, irt$ipcc_crop)
  .pkg_expect_fk(
    nbnf,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "names_bnf -> items_prod_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    nbnf,
    "name_bnf",
    bnf,
    "name_bnf",
    "names_bnf -> bnf",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    pl,
    "name_bnf",
    bnf,
    "name_bnf",
    "pure_legs -> bnf",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    bp,
    "name_bnf",
    bnf,
    "name_bnf",
    "bnf_provenance -> bnf",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    rsh,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "residue_shares -> items_prod_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    wns,
    "item_prod_code",
    ipf,
    "item_prod_code",
    "weed_npp_scaling -> items_prod_full",
    allow_na = FALSE
  )
  testthat::expect_setequal(mva$crop_group, hcr$crop_group)
  testthat::expect_setequal(hcr$crop_group, crsn$crop_group)
  testthat::expect_setequal(hcr$crop_group, irca$crop_group)
  testthat::expect_setequal(rrec$cat_krausmann, rfa$cat_krausmann)

  # Nutrition, cereal bran, and food-loss coefficient chains.
  .pkg_expect_fk(
    cbr,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "cereal_bran_rates -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    flig,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "food_loss_item_groups -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    flig,
    "loss_group",
    flw,
    "loss_group",
    "food_loss_item_groups -> food_loss_wedge"
  )
  .pkg_expect_fk(
    flr,
    "region",
    flw,
    "region",
    "food_loss_regions -> food_loss_wedge",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    pd,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "protein_digestibility -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    pdi,
    "item_cbs_code",
    ifull,
    "item_cbs_code",
    "protein_digestibility_items -> items_full",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    pdi,
    "source_default",
    pdt,
    "source_name",
    "protein_digestibility_items$default -> trs935"
  )
  .pkg_expect_fk(
    pdi,
    "source_low",
    pdt,
    "source_name",
    "protein_digestibility_items$low -> trs935"
  )
  .pkg_expect_fk(
    pdi,
    "source_high",
    pdt,
    "source_name",
    "protein_digestibility_items$high -> trs935"
  )

  # Livestock, feed, and manure cross-table chains.
  testthat::expect_setequal(lan$item_cbs_code, ac$item_cbs_code)
  testthat::expect_setequal(lcc$live_anim_code, ac$item_cbs_code)
  .pkg_expect_fk(
    liv_m,
    "item_code",
    ac,
    "item_cbs_code",
    "livestock_mapping -> animals_codes",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    tam,
    "item_code",
    ac,
    "Item_Code",
    "typical_animal_mass -> animals_codes",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::conv_bouwman,
    "item_bouwman",
    ac,
    "item_bouwman",
    "conv_bouwman -> animals_codes",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    lcc,
    "livestock_category",
    stb,
    "livestock_category",
    "livestock_category_crosswalk -> species_taxonomy_bridge"
  )
  testthat::expect_setequal(mlf$mms_type, mscl$mms_type)

  # Soil, HWSD, drainage, SOM, and MANNER cross-table chains.
  hwsd_tex <- whep::hwsd_texture_usda$usda_texture_class
  testthat::expect_setequal(
    whep::soil_hydraulic_by_texture$usda_texture_class,
    hwsd_tex[!is.na(hwsd_tex)]
  )
  gnm_drain <- whep::image_gnm_leaching_factors |>
    dplyr::filter(.data$factor == "drainage") |>
    dplyr::pull(.data$class)
  testthat::expect_setequal(hdc$soil_drainage_class, gnm_drain)
  .pkg_expect_fk(
    whep::meisinger_denitrification,
    "drainage_rate",
    whep::drainage_ranges,
    "drainage_rate",
    "meisinger -> drainage_ranges",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::meisinger_denitrification,
    "som_content",
    whep::som_ranges,
    "som_content",
    "meisinger -> som_ranges",
    allow_na = FALSE
  )
  .pkg_expect_fk(
    whep::manner_default_technique_mix,
    "delay_bin",
    whep::manner_incorporation_factor,
    "delay_bin",
    "manner_mix -> manner_incorp",
    allow_na = FALSE
  )
})

# 4. Physical, temporal, and logical bounds ------------------------------------

testthat::test_that("polity and time-bounded tables have valid spans", {
  pol <- .pkg_drop_geom(whep::polities)
  testthat::expect_false(anyNA(pol$start_year))
  testthat::expect_false(anyNA(pol$end_year))
  testthat::expect_true(all(pol$start_year < pol$end_year))
  testthat::expect_true(all(pol$start_year >= 1600 & pol$end_year <= 2100))

  pol_geom <- dplyr::filter(pol, .data$has_geometry %in% TRUE)
  testthat::expect_gt(nrow(pol_geom), 1000L)
  poly_area <- as.numeric(pol_geom$polygon_area_km2)
  testthat::expect_true(all(is.finite(poly_area) & poly_area > 0))
  testthat::expect_true(all(
    is.finite(pol_geom$computed_polygon_area_km2) &
      pol_geom$computed_polygon_area_km2 > 0
  ))

  pac <- whep::polity_area_crosswalk
  pac_pol <- dplyr::filter(
    pac,
    !is.na(.data$polity_start_year),
    !is.na(.data$polity_end_year)
  )
  testthat::expect_true(all(
    pac_pol$polity_start_year < pac_pol$polity_end_year
  ))
  pac_map <- dplyr::filter(
    pac,
    !is.na(.data$map_year_start),
    !is.na(.data$map_year_end)
  )
  testthat::expect_true(all(pac_map$map_year_start <= pac_map$map_year_end))

  pc <- whep::polity_containment
  testthat::expect_true(all(pc$start_year < pc$end_year))
  testthat::expect_true(all(pc$member_code != pc$container_code))

  pla <- dplyr::filter(
    whep::polity_label_aliases,
    !is.na(.data$year_start),
    !is.na(.data$year_end)
  )
  testthat::expect_true(all(pla$year_start <= pla$year_end))

  plic <- dplyr::filter(
    whep::polity_label_item_corrections,
    !is.na(.data$year_start),
    !is.na(.data$year_end)
  )
  testthat::expect_true(all(plic$year_start <= plic$year_end))

  pcs <- .pkg_read_ext("polity_cell_support_map.csv")
  testthat::expect_true(all(pcs$start_year < pcs$end_year))
  testthat::expect_true(all(pcs$polity_code != pcs$target_polity_code))

  sz <- dplyr::filter(
    .pkg_read_ext("structural_zeros.csv"),
    !is.na(.data$start_year),
    !is.na(.data$end_year)
  )
  testthat::expect_true(all(sz$start_year <= sz$end_year))
})

testthat::test_that("soil hydraulics, root depth, and bins are ordered", {
  sh <- whep::soil_hydraulic_by_texture
  testthat::expect_equal(nrow(sh), 12L)
  testthat::expect_true(all(
    is.finite(sh$wilting_point) &
      is.finite(sh$field_capacity) &
      is.finite(sh$porosity) &
      sh$wilting_point > 0 &
      sh$wilting_point < sh$field_capacity &
      sh$field_capacity < sh$porosity &
      sh$porosity < 1
  ))

  rd <- whep::fao56_root_depth
  is_none <- rd$method_root_depth == "none"
  testthat::expect_identical(is.na(rd$depth_min_m), is_none)
  testthat::expect_identical(is.na(rd$depth_max_m), is_none)
  rd_val <- dplyr::filter(rd, !is_none)
  testthat::expect_true(all(
    is.finite(rd_val$depth_min_m) &
      is.finite(rd_val$depth_max_m) &
      rd_val$depth_min_m > 0 &
      rd_val$depth_min_m <= rd_val$depth_max_m &
      rd_val$depth_max_m <= 5
  ))

  testthat::expect_true(all(
    whep::drainage_ranges$s_min < whep::drainage_ranges$s_max
  ))
  testthat::expect_true(all(
    whep::som_ranges$som_min < whep::som_ranges$som_max
  ))
  testthat::expect_true(all(
    whep::temperature_adjustment$temp_min <
      whep::temperature_adjustment$temp_max
  ))

  som_cn <- .pkg_read_ext("balances/som_cn_bounds.csv")
  testthat::expect_true(all(
    som_cn$cn_min > 0 &
      som_cn$cn_min <= som_cn$cn_default &
      som_cn$cn_default <= som_cn$cn_max
  ))

  n_adj <- .pkg_read_ext("coefs/n_input_rs_adj.csv")
  testthat::expect_true(all(n_adj$n_input_min < n_adj$n_input_max))
  testthat::expect_true(all(
    is.finite(n_adj$rs_adjustment) & n_adj$rs_adjustment > 0
  ))
})

testthat::test_that("uncertainty, processing, and SJOS-N obey bounds", {
  ur <- whep::uncertainty_ranges
  testthat::expect_true(all(
    is.finite(ur$lower_mult) &
      is.finite(ur$upper_mult) &
      ur$lower_mult > 0 &
      ur$lower_mult <= 1 &
      ur$upper_mult >= 1 &
      ur$lower_mult <= ur$upper_mult
  ))
  testthat::expect_true(all(
    ur$distribution %in% c("normal", "lognormal", "uniform", "triangular")
  ))

  cbp <- whep::cb_processing
  pf <- cbp$Product_fraction[!is.na(cbp$Product_fraction)]
  vf <- cbp$Value_fraction[!is.na(cbp$Value_fraction)]
  testthat::expect_gt(length(pf), 100L)
  testthat::expect_true(all(is.finite(pf) & pf >= 0))
  testthat::expect_gt(length(vf), 40L)
  testthat::expect_true(all(is.finite(vf) & vf > 0 & vf <= 1))

  sjos <- whep::sjos_levels
  testthat::expect_equal(nrow(sjos), 6L)
  testthat::expect_identical(sort(as.integer(sjos$order)), 1L:6L)
  testthat::expect_true(all(sjos$colour %in% grDevices::colors()))

  nour <- whep::nourish_levels
  testthat::expect_equal(nrow(nour), 3L)
  testthat::expect_identical(sort(as.integer(nour$order)), 1L:3L)
  testthat::expect_true(all(nour$colour %in% grDevices::colors()))

  nt <- whep::nourishment_thresholds
  testthat::expect_true(all(is.finite(nt$value) & nt$value > 0))
  floors <- dplyr::filter(nt, .data$bound == "floor")
  ceils <- dplyr::filter(nt, .data$bound == "ceiling")
  paired <- dplyr::inner_join(
    floors,
    ceils,
    by = "metric",
    suffix = c("_lo", "_hi")
  )
  testthat::expect_gte(nrow(paired), 3L)
  testthat::expect_true(all(paired$value_lo < paired$value_hi))

  lc <- whep::livestock_constants
  testthat::expect_equal(length(lc), 8L)
  testthat::expect_true(all(vapply(
    lc,
    \(v) is.numeric(v) && length(v) == 1L && is.finite(v) && v > 0,
    logical(1)
  )))
})

testthat::test_that("fractions, EFs, and historical fluxes obey bounds", {
  .pkg_expect_unit_interval(
    whep::residue_humification$humified_fraction,
    "residue_humification"
  )
  .pkg_expect_unit_interval(whep::amg_h_by_input_type$h, "amg_h_by_input_type")
  .pkg_expect_unit_interval(
    whep::soc_soil_cover_curve$soil_cover,
    "soc_soil_cover_curve"
  )
  .pkg_expect_unit_interval(
    whep::manure_inorganic_n$inorganic_n_fraction,
    "manure_inorganic_n"
  )
  .pkg_expect_unit_interval(
    whep::subsoil_no3_reduction$no3_red,
    "subsoil_no3_reduction"
  )
  .pkg_expect_unit_interval(
    whep::meisinger_denitrification$denit_share,
    "meisinger_denitrification"
  )
  .pkg_expect_unit_interval(
    whep::n2o_efs_disaggregated$ef,
    "n2o_efs_disaggregated",
    allow_na = TRUE
  )
  .pkg_expect_unit_interval(whep::n2o_efs_ipcc2006$ef, "n2o_efs_ipcc2006")
  .pkg_expect_unit_interval(
    whep::ipcc_2019_soil_n_ef$value,
    "ipcc_2019_soil_n_ef"
  )
  .pkg_expect_unit_interval(
    whep::max_intake_share$max_intake_share,
    "max_intake_share"
  )
  .pkg_expect_unit_interval(
    whep::lassaletta_grassland_share$grass_share,
    "lassaletta_grassland_share"
  )

  mix <- whep::manner_default_technique_mix
  .pkg_expect_unit_interval(mix$share, "manner_default_technique_mix$share")
  testthat::expect_equal(sum(mix$share), 1, tolerance = 1e-12)
  .pkg_expect_nonneg_finite(whep::manner_params$factor, "manner_params$factor")
  .pkg_expect_nonneg_finite(
    whep::manner_incorporation_factor$factor,
    "manner_incorporation_factor"
  )
  .pkg_expect_nonneg_finite(
    whep::manner_rain_factor$factor,
    "manner_rain_factor"
  )
  .pkg_expect_nonneg_finite(
    whep::manner_rate_factor$factor,
    "manner_rate_factor"
  )

  # Coef, manure, and mapping CSV physical bounds.
  .pkg_expect_unit_interval(
    .pkg_read_ext("fallow_propensity.csv")$fallow_propensity,
    "fallow_propensity"
  )
  .pkg_expect_unit_interval(
    .pkg_read_ext("livestock_mapping.csv")$grazing_fraction,
    "livestock_mapping"
  )
  .pkg_expect_unit_interval(
    .pkg_read_ext("coefs/modern_variety_adoption.csv")$modern_share,
    "modern_variety_adoption"
  )
  fpn <- .pkg_read_ext("coefs/fertiliser_product_n_content.csv")
  .pkg_expect_unit_interval(
    fpn$n_content_fraction,
    "fertiliser_product_n_content",
    allow_na = TRUE
  )
  testthat::expect_true(all(
    fpn$product_code[is.na(fpn$n_content_fraction)] == 4030
  ))
  .pkg_expect_unit_interval(
    .pkg_read_ext("coefs/carcass_dressing_percentages.csv")$dressing_pct,
    "carcass_dressing_percentages",
    allow_na = TRUE
  )
  .pkg_expect_unit_interval(
    .pkg_read_ext("coefs/protein_digestibility_trs935.csv")$true_digestibility,
    "protein_digestibility_trs935"
  )
  .pkg_expect_unit_interval(
    .pkg_read_ext("manure/manure_storage_c_loss.csv")$c_loss_fraction,
    "manure_storage_c_loss"
  )

  mlf <- .pkg_read_ext("manure/manure_loss_fractions.csv")
  .pkg_expect_unit_interval(
    mlf$frac_gas_ms,
    "manure_loss_fractions$frac_gas_ms"
  )
  .pkg_expect_unit_interval(
    mlf$frac_leach_ms,
    "manure_loss_fractions$frac_leach_ms"
  )
  .pkg_expect_unit_interval(
    mlf$frac_gas_ms + mlf$frac_leach_ms,
    "manure_loss_fractions total"
  )

  cbr <- dplyr::filter(
    .pkg_read_ext("coefs/cereal_bran_rates.csv"),
    !is.na(.data$bran_fraction)
  )
  .pkg_expect_unit_interval(cbr$bran_fraction, "cereal_bran_rates$bran")
  .pkg_expect_unit_interval(cbr$flour_fraction, "cereal_bran_rates$flour")
  .pkg_expect_unit_interval(
    cbr$bran_fraction + cbr$flour_fraction,
    "cereal_bran_rates$sum"
  )

  hcr <- .pkg_read_ext("coefs/hi_crop_ranges.csv")
  testthat::expect_true(all(
    hcr$hi_traditional > 0 &
      hcr$hi_traditional <= hcr$hi_modern &
      hcr$hi_modern < 1
  ))

  pr <- .pkg_read_ext("coefs/protein_requirement.csv")
  testthat::expect_true(all(
    pr$age_start <= pr$age_end &
      pr$avg_req_g_kg_day > 0 &
      pr$avg_req_g_kg_day <= pr$safe_req_g_kg_day &
      pr$avg_req_g_day > 0 &
      pr$avg_req_g_day <= pr$safe_req_g_day
  ))

  flw <- .pkg_read_ext("coefs/food_loss_wedge.csv")
  testthat::expect_true(all(
    is.finite(flw$loss_pct) & flw$loss_pct >= 0 & flw$loss_pct <= 100
  ))

  fr <- .pkg_read_ext("flag_reliability.csv")
  testthat::expect_identical(is.na(fr$obs_sd_log), fr$tier == "missing")
  fr_obs <- fr$obs_sd_log[!is.na(fr$obs_sd_log)]
  testthat::expect_true(all(is.finite(fr_obs) & fr_obs > 0))

  # Historical flux and conversion series are finite and non-negative.
  .pkg_expect_nonneg_finite(
    whep::coello_synthetic_n$kg_n_ha,
    "coello_synthetic_n$kg_n_ha"
  )
  .pkg_expect_nonneg_finite(
    whep::mueller_synthetic_n$rate_value,
    "mueller_synthetic_n$rate_value"
  )
  .pkg_expect_nonneg_finite(
    whep::crops_manure_n$Manure_N_Mg,
    "crops_manure_n$Manure_N_Mg"
  )
  .pkg_expect_nonneg_finite(
    whep::smil_2001_synthetic_n_global$global_kt_n,
    "smil_2001_synthetic_n_global"
  )
  .pkg_expect_nonneg_finite(
    whep::human_n_reference$human_n_gg,
    "human_n_reference"
  )
  .pkg_expect_nonneg_finite(
    whep::human_kgn_cap_reference$human_kgn_cap,
    "human_kgn_cap_reference"
  )
  .pkg_expect_nonneg_finite(
    whep::human_kgn_cap_total_reference$human_kgn_cap,
    "human_kgn_cap_total_reference"
  )
  .pkg_expect_nonneg_finite(
    whep::conv_bouwman$conversion,
    "conv_bouwman$conversion"
  )
  .pkg_expect_nonneg_finite(
    whep::conv_krausmann$conversion,
    "conv_krausmann$conversion"
  )
  .pkg_expect_nonneg_finite(whep::liv_lu_coefs$LU_head, "liv_lu_coefs$LU_head")
  .pkg_expect_nonneg_finite(
    whep::europe_fao_spain_trade$value_fm,
    "europe_fao_spain_trade$value_fm"
  )
})

# 5. Pointblank schema and contract checks -------------------------------------

testthat::test_that("core datasets and CSVs pass pointblank contracts", {
  testthat::skip_if_not_installed("pointblank")

  pol <- .pkg_drop_geom(whep::polities)
  pointblank::expect_col_exists(
    pol,
    columns = c(
      "polity_code",
      "polity_name",
      "start_year",
      "end_year",
      "has_geometry"
    )
  )
  pointblank::expect_col_vals_not_null(
    pol,
    columns = c("polity_code", "polity_name", "start_year", "end_year")
  )
  pointblank::expect_rows_distinct(pol, columns = "polity_code")

  pointblank::expect_col_exists(
    whep::polity_regions,
    columns = c("polity_code", "polity_name", "continent", "region")
  )
  pointblank::expect_rows_distinct(
    whep::polity_regions,
    columns = "polity_code"
  )

  pointblank::expect_col_exists(
    whep::items_full,
    columns = c(
      "item_cbs",
      "item_cbs_code",
      "group",
      "Name_biomass",
      "default_destiny"
    )
  )
  pointblank::expect_rows_distinct(whep::items_full, columns = "item_cbs")

  pointblank::expect_col_exists(
    whep::items_prod_full,
    columns = c("item_prod", "item_prod_code", "item_cbs", "item_cbs_code")
  )

  pointblank::expect_col_exists(
    whep::cft_mapping,
    columns = c("item_prod_code", "cft_name", "cft_lpjml", "luh2_type")
  )
  pointblank::expect_col_vals_in_set(
    whep::cft_mapping,
    columns = "luh2_type",
    set = c("c3ann", "c3nfx", "c3per", "c4ann")
  )
  pointblank::expect_rows_distinct(
    whep::cft_mapping,
    columns = "item_prod_code"
  )

  sh <- whep::soil_hydraulic_by_texture
  pointblank::expect_col_vals_between(
    sh,
    columns = c("porosity", "field_capacity", "wilting_point"),
    left = 0,
    right = 1,
    inclusive = c(FALSE, FALSE)
  )
  pointblank::expect_rows_distinct(sh, columns = "usda_texture_class")

  ur <- whep::uncertainty_ranges
  pointblank::expect_col_vals_gt(
    ur,
    columns = c("lower_mult", "upper_mult"),
    value = 0
  )
  pointblank::expect_rows_distinct(ur, columns = "parameter")

  pointblank::expect_col_vals_between(
    whep::sjos_levels,
    columns = "order",
    left = 1L,
    right = 6L
  )
  pointblank::expect_rows_distinct(
    whep::sjos_levels,
    columns = c("level", "order")
  )

  dlm <- .pkg_read_ext("download_sources_manifest.csv")
  pointblank::expect_col_exists(
    dlm,
    columns = c("script", "dataset", "env_var", "source_url")
  )
  pointblank::expect_col_vals_not_null(dlm, columns = c("script", "dataset"))
  pointblank::expect_rows_distinct(dlm, columns = "dataset")

  diga <- .pkg_read_ext("harmonization/diga_crop_bridge.csv")
  pointblank::expect_col_exists(
    diga,
    columns = c("diga_crop", "source_slug", "item_prod_code", "item_cbs_code")
  )
  pointblank::expect_col_vals_not_null(diga, columns = "diga_crop")

  es <- .pkg_read_ext("earthstat_mapping.csv")
  pointblank::expect_col_exists(
    es,
    columns = c("earthstat_name", "item_prod_code", "in_raster_archive")
  )
  pointblank::expect_rows_distinct(es, columns = "earthstat_name")
})
