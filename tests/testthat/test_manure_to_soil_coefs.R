test_that("species taxonomy bridge covers every livestock_category", {
  bridge <- whep:::.species_taxonomy_bridge()
  crosswalk <- whep:::.livestock_crosswalk()

  # Unique key, no missing rows.
  expect_equal(dplyr::n_distinct(bridge$livestock_category), nrow(bridge))
  expect_setequal(
    bridge$livestock_category,
    unique(crosswalk$livestock_category)
  )
})

test_that("bridge keys join to real IPCC coefficient rows (no silent default)", {
  bridge <- whep:::.species_taxonomy_bridge()
  retention <- whep::ipcc_tier2_n_retention
  ash <- whep::ipcc_tier2_manure_ash
  excretion <- whep::ipcc_2019_n_excretion
  mms <- whep::regional_mms_distribution

  # N-retention: every bo_category resolves; values are the real ones, not the
  # 0.07 coalesce default the string-match path produced for swine/poultry.
  ret <- bridge |>
    dplyr::left_join(retention, by = c("bo_category" = "category"))
  expect_false(anyNA(ret$n_retention_frac))
  lookup <- function(cat) {
    ret$n_retention_frac[match(cat, ret$livestock_category)]
  }
  expect_equal(lookup("Cattle_milk"), 0.20)
  expect_equal(lookup("Cattle_meat"), 0.07)
  expect_equal(lookup("Pigs"), 0.30)
  expect_equal(lookup("Poultry"), 0.30)
  expect_equal(lookup("Horses"), 0.05)

  # Ash and default-Nex keyed by species_gen / excretion_category.
  ash_j <- bridge |>
    dplyr::left_join(ash, by = c("species_gen" = "category"))
  expect_false(anyNA(ash_j$ash_percent))
  expect_true(all(bridge$excretion_category %in% excretion$category))

  # Every category has at least one global MMS-distribution row.
  mms_global <- mms |> dplyr::filter(region == "Global")
  expect_true(all(bridge$species_gen %in% mms_global$species))
})

test_that("bridge species_group uses the gridding vocabulary", {
  bridge <- whep:::.species_taxonomy_bridge()
  proxy <- whep:::.default_species_proxy()
  expect_true(all(bridge$species_group %in% proxy$species_group))
})

test_that("feed N lookup resolves nitrogen for feed items via bio_coefs", {
  lk <- whep:::.feed_n_content_lookup()
  expect_equal(dplyr::n_distinct(lk$item_cbs_code), nrow(lk))

  feed_items <- tibble::as_tibble(whep::items_full) |>
    dplyr::filter(!is.na(feedtype_graniv) | !is.na(feedtype_grazers))
  fl <- dplyr::filter(
    lk,
    item_cbs_code %in% as.integer(feed_items$item_cbs_code)
  )
  # bio_coefs now carries the feed byproducts and, since whep#970, the
  # aquatic plants.
  expect_gt(mean(!is.na(fl$feed_n_kgn_kgdm)), 0.99)

  # Non-negative; <= 0.5 accommodates urea / non-protein-N feed additives.
  vals <- lk$feed_n_kgn_kgdm[!is.na(lk$feed_n_kgn_kgdm)]
  expect_true(all(vals >= 0 & vals <= 0.5))
})

test_that("forage N default is a plausible grazed-forage value", {
  fn <- whep:::.forage_n_kgn_kgdm()
  expect_gte(fn, 0.01)
  expect_lte(fn, 0.03)
})

test_that("manure loss fractions cover the engine MMS and are in [0, 1]", {
  loss <- whep:::.manure_loss_fractions()
  expect_equal(
    dplyr::n_distinct(loss[c("mms_type", "animal_category")]),
    nrow(loss)
  )
  expect_true(all(loss$frac_gas_ms >= 0 & loss$frac_gas_ms <= 1))
  expect_true(all(loss$frac_leach_ms >= 0 & loss$frac_leach_ms <= 1))

  pick <- function(m, a) {
    loss$frac_gas_ms[loss$mms_type == m & loss$animal_category == a]
  }
  expect_equal(pick("Pasture/Range/Paddock", "Dairy Cattle"), 0)
  expect_equal(pick("Daily Spread", "Swine"), 0.07)
  expect_equal(pick("Solid Storage", "Swine"), 0.45)
  expect_equal(pick("Solid Storage", "Dairy Cattle"), 0.30)
})

test_that("every MMS x loss-category the engine can emit has a loss fraction", {
  bridge <- whep:::.species_taxonomy_bridge()
  loss <- whep:::.manure_loss_fractions()
  mms <- whep::regional_mms_distribution |>
    dplyr::filter(region == "Global", fraction > 0)

  combos <- bridge |>
    dplyr::distinct(species_gen, loss_category) |>
    dplyr::inner_join(
      dplyr::distinct(mms, species, mms_type),
      by = c("species_gen" = "species"),
      relationship = "many-to-many"
    ) |>
    dplyr::left_join(
      loss,
      by = c("mms_type", "loss_category" = "animal_category")
    )
  expect_false(anyNA(combos$frac_gas_ms))
})

test_that("manure C:N is reused from bio_coefs per species x manure type", {
  cn <- whep:::.manure_cn_coefs()
  expect_true(all(
    c("species", "manure_type", "cn_ratio", "humified_c_kgc") %in% names(cn)
  ))
  expect_gt(nrow(cn), 20)
  expect_false(anyNA(cn$cn_ratio))
  expect_true(all(cn$cn_ratio > 3 & cn$cn_ratio < 60))
  expect_true(all(c("Solid", "Liquid", "Excreta") %in% cn$manure_type))
  expect_true(all(
    c("Cattle", "Pigs", "Poultry", "Sheep", "Goats", "Horses", "Rabbits") %in%
      cn$species
  ))
})

test_that("N2:N2O ratio and climate-zone cuts match verified IPCC values", {
  expect_equal(whep:::.n2_to_n2o_ratio(), 3)
  z <- whep:::.climate_zone_from_mat(c(5, 10, 12, 18, 25, NA))
  expect_equal(z, c("Cool", "Cool", "Temperate", "Temperate", "Warm", NA))
})

test_that("source registry is well-formed and uses the reliability vocabulary", {
  reg <- whep:::.manure_to_soil_sources()
  expect_true(all(
    c("source_id", "citation", "identifier", "used_for", "reliability") %in%
      names(reg)
  ))
  expect_equal(dplyr::n_distinct(reg$source_id), nrow(reg))
  expect_false(anyNA(reg$citation))
  expect_true(all(
    reg$reliability %in% c("verified", "derived", "consensus", "placeholder")
  ))
})

# #652: the grassland-share row cited a filename and flagged the product
# "unverified"; it is Lassaletta et al. (2014) ERL 9:105011 supplementary S1.
test_that("the grassland-share source row names a paper, not a file", {
  reg <- whep:::.manure_to_soil_sources()
  row <- reg |> dplyr::filter(source_id == "lassaletta_grassland")
  expect_equal(nrow(row), 1L)
  expect_match(row$identifier, "^doi:10\\.1088/1748-9326/9/10/105011$")
  expect_match(row$citation, "Lassaletta et al. 2014", fixed = TRUE)
  expect_false(row$reliability == "placeholder")
})

# ---- Audit regression tests (SC1-SC7) ----

.mk_sc_restricted <- function(df) {
  marker <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  whep::whep_carry_access(df, marker)
}

test_that("CSV coefficient loaders return clean tibbles without selfref", {
  bridge <- whep:::.species_taxonomy_bridge()
  loss <- whep:::.manure_loss_fractions()
  sources <- whep:::.manure_to_soil_sources()

  for (tbl in list(bridge, loss, sources)) {
    expect_true(tibble::is_tibble(tbl))
    expect_null(attr(tbl, ".internal.selfref"))
    expect_gt(nrow(tbl), 0L)
  }
})

test_that(".feed_n_content_lookup and .manure_cn_coefs handle DT and access", {
  ref_fn <- whep:::.feed_n_content_lookup()
  ref_cn <- whep:::.manure_cn_coefs()

  dt_items <- data.table::as.data.table(whep::items_full)
  dt_coefs <- data.table::as.data.table(whep::whep_coef_table("bio_coefs"))
  out_fn_dt <- whep:::.feed_n_content_lookup(dt_items, dt_coefs)
  out_cn_dt <- whep:::.manure_cn_coefs(dt_coefs)

  expect_identical(out_fn_dt, ref_fn)
  expect_identical(out_cn_dt, ref_cn)
  expect_null(attr(ref_fn, ".internal.selfref"))
  expect_null(attr(ref_cn, ".internal.selfref"))
  expect_null(attr(out_fn_dt, ".internal.selfref"))
  expect_null(attr(out_cn_dt, ".internal.selfref"))

  r_items <- .mk_sc_restricted(whep::items_full)
  r_coefs <- .mk_sc_restricted(whep::whep_coef_table("bio_coefs"))
  expect_identical(
    whep::whep_data_access(whep:::.feed_n_content_lookup(items = r_items)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep:::.feed_n_content_lookup(coefs = r_coefs)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep:::.manure_cn_coefs(coefs = r_coefs)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.manure_cn_coefs(coefs = .mk_sc_restricted(dt_coefs))
    ),
    "restricted"
  )
})

test_that(".feed_n_content_lookup avoids NA == NA and prefers non-NA coefs", {
  items_toy <- tibble::tibble(
    item_cbs_code = c(100L, 101L),
    Name_biomass = c(NA_character_, "Wheat")
  )
  coefs_toy <- tibble::tibble(
    name_biomass = c(NA_character_, "Wheat", "Wheat"),
    product_n_kgdm = c(0.99, NA_real_, 0.02)
  )
  out <- whep:::.feed_n_content_lookup(items_toy, coefs_toy)
  expect_true(is.na(out$feed_n_kgn_kgdm[out$item_cbs_code == 100L]))
  expect_equal(out$feed_n_kgn_kgdm[out$item_cbs_code == 101L], 0.02)

  out_empty <- whep:::.feed_n_content_lookup(items_toy[0L, ], coefs_toy[0L, ])
  expect_identical(nrow(out_empty), 0L)
  expect_identical(
    names(out_empty),
    c("item_cbs_code", "name_biomass", "feed_n_kgn_kgdm")
  )
})

test_that(".feed_n_content_lookup and .manure_cn_coefs guard missing columns", {
  expect_error(
    whep:::.feed_n_content_lookup(
      items = tibble::tibble(item_cbs_code = 1L),
      coefs = whep::whep_coef_table("bio_coefs")
    ),
    "Name_biomass"
  )
  expect_error(
    whep:::.feed_n_content_lookup(
      items = whep::items_full,
      coefs = tibble::tibble(name_biomass = "Wheat")
    ),
    "product_n_kgdm"
  )
  expect_error(
    whep:::.manure_cn_coefs(tibble::tibble(category = "Solid")),
    "coefs"
  )
  expect_error(whep:::.manure_cn_coefs(list(a = 1)), "coefs")
})

test_that(".gleam_grass_n and .bio_coefs_grass_n validate inputs and values", {
  expect_error(whep:::.gleam_grass_n("invalid"), class = "rlang_error")

  gleam_na <- dplyr::bind_rows(
    whep::gleam_feed_digestibility,
    tibble::tibble(material = NA_character_, n_content_g_kg = 999)
  )
  expect_equal(
    whep:::.gleam_grass_n("gleam_grass_fresh", tbl = gleam_na),
    0.022
  )

  gleam_inf <- dplyr::mutate(
    whep::gleam_feed_digestibility,
    n_content_g_kg = dplyr::if_else(
      .data$material == "GRASSF",
      Inf,
      .data$n_content_g_kg
    )
  )
  expect_error(
    whep:::.gleam_grass_n("gleam_grass_fresh", tbl = gleam_inf),
    "GRASSF"
  )

  gleam_neg <- dplyr::mutate(
    whep::gleam_feed_digestibility,
    n_content_g_kg = dplyr::if_else(
      .data$material == "GRASSH",
      -5,
      .data$n_content_g_kg
    )
  )
  expect_error(
    whep:::.gleam_grass_n("gleam_grass_hay", tbl = gleam_neg),
    "GRASSH"
  )

  testthat::local_mocked_bindings(
    whep_coef_table = function(name) {
      tibble::tibble(name_biomass = "Grass", product_n_kgdm = Inf)
    },
    .package = "whep"
  )
  expect_error(whep:::.bio_coefs_grass_n(), "Grass")
})

test_that(".climate_zone_from_mat guards non-finite, empty, and non-numeric", {
  expect_identical(
    whep:::.climate_zone_from_mat(c(-Inf, Inf, NaN, NA)),
    rep(NA_character_, 4L)
  )
  expect_identical(whep:::.climate_zone_from_mat(numeric(0L)), character(0L))
  expect_identical(whep:::.climate_zone_from_mat(NA), NA_character_)
  expect_identical(
    whep:::.climate_zone_from_mat(c(9.99, 10, 10.01, 18, 18.01)),
    c("Cool", "Cool", "Temperate", "Temperate", "Warm")
  )
  expect_error(whep:::.climate_zone_from_mat(c("5", "9")), "mat_c")
  expect_error(whep:::.climate_zone_from_mat(c(TRUE, FALSE)), "mat_c")
  expect_error(whep:::.climate_zone_from_mat(character(0L)), "mat_c")
})
