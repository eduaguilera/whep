.toy_intake <- function() {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_quality,
    ~intake_dm_t,
    2020L,
    "ES",
    NA,
    "Cattle_milk",
    2513L,
    "high_quality",
    100,
    2020L,
    "ES",
    NA,
    "Cattle_milk",
    NA,
    "grass",
    500,
    2020L,
    "ES",
    NA,
    "Pigs",
    2514L,
    "high_quality",
    50
  )
}

test_that("estimate_n_excretion returns one row per livestock category", {
  res <- whep::estimate_n_excretion(.toy_intake())
  expect_setequal(res$livestock_category, c("Cattle_milk", "Pigs"))
  expect_true(all(
    c(
      "n_intake",
      "n_excretion",
      "c_excretion",
      "vs_excretion",
      "method_n_excretion",
      "method_vs",
      "method_c_excretion"
    ) %in%
      names(res)
  ))
  expect_true(all(res$n_intake > 0))
  expect_true(all(res$n_excretion > 0 & res$n_excretion < res$n_intake))
  expect_true(all(res$vs_excretion > 0))
  expect_true(all(res$c_excretion > 0))
  expect_true(all(res$method_n_excretion == "intake_minus_retention"))
  expect_true(all(res$method_vs == "intake_digestibility"))
})

test_that("scavenging feed quality (poultry) resolves a digestibility", {
  intake <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_quality, ~intake_dm_t,
    2020L, "ES", NA, "Poultry", NA, "scavenging", 80
  )
  res <- whep::estimate_n_excretion(intake)
  expect_equal(nrow(res), 1L)
  expect_true(res$vs_excretion > 0)
  expect_true(res$n_excretion > 0)
})

test_that("n_intake is the canonical sum of feed N (incl. forage for grass)", {
  fn <- whep:::.feed_n_content_lookup()
  barley_n <- fn$feed_n_kgn_kgdm[fn$item_cbs_code == 2513L]
  forage <- whep:::.forage_n_kgn_kgdm()
  exp_ni <- 100 * barley_n + 500 * forage

  res <- whep::estimate_n_excretion(.toy_intake())
  cm <- res[res$livestock_category == "Cattle_milk", ]
  expect_equal(cm$n_intake, exp_ni)
  # Dairy Cattle N retention = 0.20 -> excretion = 0.80 * intake.
  expect_equal(cm$n_excretion, exp_ni * 0.80)
  # Carbon is the carbon of the volatile solids, never a dung C:N applied to
  # whole-excreta N (which gave 19.07 here, 0.73 kg C per kg VS).
  expect_equal(cm$c_excretion, cm$vs_excretion * 0.47)
  expect_lt(cm$c_excretion / cm$n_excretion, 19)
})

test_that("excreted carbon is bounded by the organic matter it sits in", {
  res <- whep::estimate_n_excretion(.toy_intake())
  ratio <- res$c_excretion / res$vs_excretion
  expect_true(all(ratio > 0.35 & ratio < 0.6))
  expect_true(all(res$method_c_excretion == "volatile_solids"))
})

test_that("c_vs_fraction is an option and is validated", {
  res <- whep::estimate_n_excretion(
    .toy_intake(),
    options = list(c_vs_fraction = 0.5)
  )
  expect_equal(res$c_excretion, res$vs_excretion * 0.5)
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(c_vs_fraction = 1.5)
    ),
    "c_vs_fraction"
  )
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(method_c = "cn_ratio")
    ),
    "method_c"
  )
})

test_that("intake_minus_product_n subtracts product N", {
  prod <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~product_n,
    2020L,
    "ES",
    NA,
    "Cattle_milk",
    5
  )
  res <- whep::estimate_n_excretion(
    .toy_intake(),
    options = list(method = "intake_minus_product_n", product_n = prod)
  )
  cm <- res[res$livestock_category == "Cattle_milk", ]
  expect_equal(cm$n_excretion, cm$n_intake - 5)
  expect_true(all(res$method_n_excretion == "intake_minus_product_n"))
})

test_that("estimate_n_excretion guards against bad input", {
  expect_error(
    whep::estimate_n_excretion(.toy_intake(), options = list(method = "bogus")),
    "Unknown"
  )
  bad <- .toy_intake()
  bad$livestock_category[1] <- "Zebra"
  expect_error(whep::estimate_n_excretion(bad), "bridge")
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(method = "intake_minus_product_n")
    ),
    "product_n"
  )
})

test_that("forage_n selects the grazed-forage N and records the choice", {
  # Every one of the grazed sink's 500 t of grass carries the selected N, and
  # nothing else in the toy intake does, so n_intake moves exactly with it.
  fn <- whep:::.feed_n_content_lookup()
  barley_n <- fn$feed_n_kgn_kgdm[fn$item_cbs_code == 2513L]
  for (m in whep:::.forage_n_methods()) {
    res <- whep::estimate_n_excretion(
      .toy_intake(),
      options = list(forage_n = m)
    )
    cm <- res[res$livestock_category == "Cattle_milk", ]
    expect_equal(
      cm$n_intake,
      100 * barley_n + 500 * whep:::.forage_n_kgn_kgdm(m)
    )
    expect_true(all(res$method_forage_n == m))
  }
})

test_that("the default forage_n leaves excreted nitrogen unchanged", {
  # Regression lock: the shipped default is still the 0.02 kg N/kg DM the
  # package has always used, so no published nitrogen moves (whep#1050).
  expect_equal(whep:::.forage_n_kgn_kgdm(), 0.02)
  expect_equal(
    whep::estimate_n_excretion(.toy_intake())$n_excretion,
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(forage_n = "assumed_midrange")
    )$n_excretion
  )
})

test_that("every forage_n option sits in the GLEAM roughage grass band", {
  # An invariant, not a table of expectations: GLEAM 3.0 Supplement S1
  # Tab. S.3.3 brackets grazed forage at 17-31 g N per kg DM, from GRASSH to
  # GRASSLEGF. A coefficient fitted to a target instead of read from a source
  # lands outside that band.
  vals <- purrr::map_dbl(whep:::.forage_n_methods(), whep:::.forage_n_kgn_kgdm)
  expect_true(all(vals >= 0.017 & vals <= 0.031))
  expect_equal(whep:::.forage_n_kgn_kgdm("gleam_grass_fresh"), 0.022)
  expect_equal(whep:::.forage_n_kgn_kgdm("gleam_grass_hay"), 0.017)
  expect_equal(whep:::.forage_n_kgn_kgdm("gleam_grass_mean"), 0.0195)
  expect_equal(whep:::.forage_n_kgn_kgdm("biomass_coefs_grass"), 0.0174)
})

test_that("an unknown forage_n aborts instead of falling back", {
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(forage_n = "calibrated_to_faostat")
    ),
    class = "rlang_error"
  )
  expect_error(whep:::.forage_n_kgn_kgdm("bogus"), class = "rlang_error")
})

test_that("the single-method carbon guard names what it accepts", {
  # whep#1100: `method_c` records a choice nobody can make, because the route
  # it replaced applied a fresh-dung C:N to whole-excreta nitrogen and cannot
  # be right (whep#1006). That is a fine reason to have one method; it is not
  # a reason for the guard to be vaguer than every other selector. The error
  # must say what IS accepted, so the day a second defensible method exists
  # this test is what fails.
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(method_c = "excreta_cn")
    ),
    "volatile_solids"
  )
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(method_vs = "ipcc_default")
    ),
    "intake_digestibility"
  )
  # A non-string option is refused rather than slipping through a zero-length
  # `%in%` test, which aborted on the `if` instead of on the argument.
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(method_c = character(0))
    ),
    class = "rlang_error"
  )
})

# whep#1676: default get_feed_intake output uses the canonical redistribute_feed
# schema and pipes directly into estimate_n_excretion; the reshaped CBS view
# (format = "cbs") is still refused with a pointer to the right source.
test_that("get_feed_intake() default schema pipes directly into estimate_n_excretion()", {
  feed <- whep::get_feed_intake(example = TRUE)
  out <- whep::estimate_n_excretion(feed)

  expect_s3_class(out, "tbl_df")
  expect_gt(nrow(out), 0L)
  expect_true(all(out$n_intake > 0))
  expect_true(all(out$n_excretion > 0))
  expect_true(all(out$c_excretion > 0))
  expect_true(all(out$vs_excretion > 0))
})

test_that("get_feed_intake(format = 'cbs') is refused with a pointer to the source", {
  feed <- whep::get_feed_intake(example = TRUE, format = "cbs")
  cnd <- expect_error(
    whep::estimate_n_excretion(feed),
    class = "whep_error_schema_violation"
  )
  expect_match(conditionMessage(cnd), "redistribute_feed")
  expect_match(conditionMessage(cnd), "get_feed_intake")
})

test_that("an intake with a missing column aborts with the schema class", {
  bad <- dplyr::select(.toy_intake(), -intake_dm_t)
  cnd <- expect_error(
    whep::estimate_n_excretion(bad),
    class = "whep_error_schema_violation"
  )
  expect_match(conditionMessage(cnd), "intake_dm_t")
})

test_that("a complete intake carrying extra CBS-shaped columns is accepted", {
  extra <- dplyr::mutate(
    .toy_intake(),
    live_anim_code = 960L,
    intake_dry_matter = intake_dm_t
  )
  expect_equal(
    whep::estimate_n_excretion(extra),
    whep::estimate_n_excretion(.toy_intake())
  )
})

# whep#1007: digestibility depends on the species as well as the feed. ------

.one_row_intake <- function(category, quality, dm = 100) {
  tibble::tibble(
    year = 2020L,
    territory = "203",
    sub_territory = NA_character_,
    livestock_category = category,
    item_cbs_code = 2514L,
    feed_quality = quality,
    intake_dm_t = dm
  )
}

.vs_of <- function(category, quality, method = NULL) {
  opts <- if (is.null(method)) list() else list(method_digestibility = method)
  whep::estimate_n_excretion(
    .one_row_intake(category, quality),
    options = opts
  ) |>
    dplyr::pull("vs_excretion")
}

test_that("monogastric concentrates use their own digestibility", {
  # VS = DM * (1 - DE) * (1 - ash). IPCC 2019 Table 10.2 (Updated): growing
  # swine in confinement 80-90 (0.85), broilers in confinement 85-93 (0.89).
  # Ash from ipcc_tier2_manure_ash: swine 4%, poultry 25%.
  expect_equal(.vs_of("Pigs", "high_quality"), 100 * 0.15 * 0.96)
  expect_equal(.vs_of("Poultry", "high_quality"), 100 * 0.11 * 0.75)
  # Free-range swine 50-70 (0.60) for the scavenged feed.
  expect_equal(.vs_of("Pigs", "scavenging"), 100 * 0.40 * 0.96)
})

test_that("the species-blind method stays selectable and reproduces 0.72", {
  expect_equal(
    .vs_of("Pigs", "high_quality", "feed_quality"),
    100 * 0.28 * 0.96
  )
  expect_equal(
    .vs_of("Poultry", "high_quality", "feed_quality"),
    100 * 0.28 * 0.75
  )
})

test_that("ruminant and residue rows do not move between the methods", {
  cases <- tidyr::expand_grid(
    category = c("Cattle_milk", "Cattle_meat", "Sheep", "Goats", "Horses"),
    quality = c("high_quality", "grass", "residues", "scavenging")
  ) |>
    dplyr::bind_rows(
      tibble::tibble(
        category = c("Pigs", "Poultry", "Rabbits"),
        quality = c("residues", "residues", "high_quality")
      )
    )
  new <- purrr::map2_dbl(cases$category, cases$quality, .vs_of)
  old <- purrr::map2_dbl(
    cases$category,
    cases$quality,
    \(c, q) .vs_of(c, q, "feed_quality")
  )
  expect_equal(new, old)
})

test_that("the chosen digestibility method is recorded on every row", {
  res <- whep::estimate_n_excretion(.toy_intake())
  expect_true(rlang::has_name(res, "method_digestibility"))
  expect_true(all(res$method_digestibility == "species_feed_quality"))
  old <- whep::estimate_n_excretion(
    .toy_intake(),
    options = list(method_digestibility = "feed_quality")
  )
  expect_true(all(old$method_digestibility == "feed_quality"))
})

test_that("an unknown digestibility method aborts instead of falling back", {
  expect_error(
    whep::estimate_n_excretion(
      .toy_intake(),
      options = list(method_digestibility = "calibrated")
    ),
    "species_feed_quality"
  )
})

test_that("the digestibility table covers every species x feed quality once", {
  # An override that silently missed its key would leave the species-blind
  # value in place and every total would still reconcile, so assert the table
  # is complete AND that each override actually landed.
  categories <- whep:::.species_taxonomy_bridge()$livestock_category
  qualities <- whep:::.feed_quality_digestibility()$feed_quality
  purrr::walk(c("species_feed_quality", "feed_quality"), \(m) {
    tbl <- whep:::.digestibility_table(m)
    expect_equal(nrow(tbl), length(categories) * length(qualities))
    expect_equal(
      nrow(dplyr::distinct(tbl, livestock_category, feed_quality)),
      nrow(tbl)
    )
    expect_false(anyNA(tbl$digestibility))
    expect_true(all(tbl$digestibility > 0 & tbl$digestibility < 1))
  })
  over <- whep:::.species_digestibility()
  landed <- whep:::.digestibility_table("species_feed_quality") |>
    dplyr::inner_join(over, by = c("livestock_category", "feed_quality"))
  expect_equal(nrow(landed), nrow(over))
  expect_equal(landed$digestibility.x, landed$digestibility.y)
})

# Policy 11 (#1674): native (polity_code, year) execution & parity ----------

test_that("estimate_n_excretion executes natively on (polity_code, year) with zero area_code", {
  pol_intake <- tibble::tribble(
    ~year, ~polity_code,     ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025",  NA_character_,  "Cattle_milk",
    2513L,          "high_quality", 100,
    2020L, "ESP-1800-2025",  NA_character_,  "Cattle_milk",
    NA_integer_,    "grass",        500,
    1980L, "F228-1945-1991", NA_character_,  "Pigs",
    2514L,          "high_quality", 50
  )
  terr_intake <- dplyr::rename(pol_intake, territory = "polity_code")
  rep_intake <- dplyr::rename(pol_intake, reporting_polity_code = "polity_code")

  res_pol <- whep::estimate_n_excretion(pol_intake)
  res_terr <- whep::estimate_n_excretion(terr_intake)
  res_rep <- whep::estimate_n_excretion(rep_intake)

  expect_false("area_code" %in% names(res_pol))
  expect_equal(res_pol, res_terr)
  expect_equal(res_pol, res_rep)
  expect_setequal(res_pol$territory, c("ESP-1800-2025", "F228-1945-1991"))
  expect_true(all(
    res_pol$n_excretion > 0 & res_pol$n_excretion < res_pol$n_intake
  ))
  expect_equal(res_pol$c_excretion, res_pol$vs_excretion * 0.47)

  # Pipes directly into split_manure_management() conserving N, C, and VS.
  split <- whep::split_manure_management(res_pol)
  expect_equal(sum(split$n_stream), sum(res_pol$n_excretion))
  expect_equal(sum(split$c_stream), sum(res_pol$c_excretion))
  expect_equal(sum(split$vs_stream), sum(res_pol$vs_excretion))
})

test_that("intake_minus_product_n joins natively on (polity_code, year)", {
  pol_intake <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",
    2513L,          "high_quality", 100,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",
    NA_integer_,    "grass",        500
  )
  pol_prod <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~livestock_category, ~product_n,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       5
  )
  terr_prod <- dplyr::rename(pol_prod, territory = "polity_code")

  res_pol <- whep::estimate_n_excretion(
    pol_intake,
    options = list(method = "intake_minus_product_n", product_n = pol_prod)
  )
  res_terr <- whep::estimate_n_excretion(
    pol_intake,
    options = list(method = "intake_minus_product_n", product_n = terr_prod)
  )

  expect_false("area_code" %in% names(res_pol))
  expect_equal(res_pol, res_terr)
  expect_equal(res_pol$n_excretion, res_pol$n_intake - 5)
})

test_that("estimate_n_excretion handles empty and invalid polity_code inputs cleanly", {
  empty_pol <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    sub_territory = character(),
    livestock_category = character(),
    item_cbs_code = integer(),
    feed_quality = character(),
    intake_dm_t = numeric()
  )
  res_empty <- whep::estimate_n_excretion(empty_pol)
  expect_equal(nrow(res_empty), 0L)
  expect_false("area_code" %in% names(res_empty))
  expect_true("territory" %in% names(res_empty))

  bad_pol <- tibble::tibble(
    year = 2020L,
    polity_code = "",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    item_cbs_code = 2513L,
    feed_quality = "high_quality",
    intake_dm_t = 100
  )
  expect_error(
    whep::estimate_n_excretion(bad_pol),
    class = "whep_invalid_polity_key"
  )
})

# whep#1034: absent-input guards ----------------------------------------------

test_that("intake_minus_product_n refuses product_n that joins nothing", {
  # Key mismatch: product_n uses a numeric territory code while intake uses a
  # polity code. Unguarded, coalesce(product_n, 0) turns all retained N into 0
  # while every row still carries method_n_excretion == "intake_minus_product_n"
  # and 0 <= n_excretion <= n_intake holds identically.
  intake <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       2513L,          "high_quality", 100,
    2020L, "ESP-1800-2025", NA_character_,  "Pigs",              2514L,          "high_quality", 50
  )
  mismatched_prod <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~product_n,
    2020L, "203",      NA_character_,  "Cattle_milk",       5
  )
  opts <- list(method = "intake_minus_product_n", product_n = mismatched_prod)
  unguarded <- testthat::with_mocked_bindings(
    whep::estimate_n_excretion(intake, options = opts),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = all(unguarded$n_excretion == unguarded$n_intake) &&
      all(
        unguarded$n_excretion >= 0 & unguarded$n_excretion <= unguarded$n_intake
      ) &&
      all(unguarded$method_n_excretion == "intake_minus_product_n"),
    guard = whep::estimate_n_excretion(intake, options = opts)
  )

  # All-zero product_n is likewise vacuous under intake_minus_product_n.
  zero_prod <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~livestock_category, ~product_n,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       0
  )
  cnd <- expect_error(
    whep::estimate_n_excretion(
      intake,
      options = list(method = "intake_minus_product_n", product_n = zero_prod)
    ),
    class = "whep_absent_input"
  )
  expect_identical(cnd$absent, "product_n")

  # Empty intake still returns 0 rows cleanly without false-positive aborts.
  empty_intake <- intake[0L, ]
  res_empty <- whep::estimate_n_excretion(empty_intake, options = opts)
  expect_equal(nrow(res_empty), 0L)
})

test_that("estimate_n_excretion preserves restricted provenance without selfref leak", {
  intake <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       2513L,          "high_quality", 100,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       NA_integer_,    "grass",        400
  )
  intake_r <- whep::whep_carry_access(
    dplyr::mutate(intake, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  res_nat <- whep::estimate_n_excretion(intake_r)
  expect_identical(whep::whep_data_access(res_nat), "restricted")
  expect_null(attr(res_nat, ".internal.selfref"))

  intake_sub <- dplyr::mutate(intake_r, sub_territory = "0.25_40.25") |>
    whep::whep_carry_access(intake_r)
  res_sub <- whep::estimate_n_excretion(intake_sub)
  expect_identical(whep::whep_data_access(res_sub), "restricted")
  expect_null(attr(res_sub, ".internal.selfref"))

  prod_r <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    product_n = 1.5,
    data_access = "restricted"
  ) |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
  res_pn <- whep::estimate_n_excretion(
    intake,
    options = list(method = "intake_minus_product_n", product_n = prod_r)
  )
  expect_identical(whep::whep_data_access(res_pn), "restricted")
  expect_null(attr(res_pn, ".internal.selfref"))
})

# Offline invariants and edge cases -------------------------------------------

test_that("estimate_n_excretion obeys mass-balance bounds across all species and qualities", {
  bridge <- whep:::.species_taxonomy_bridge()
  qualities <- whep:::.feed_quality_digestibility()$feed_quality
  grid <- tidyr::expand_grid(
    livestock_category = bridge$livestock_category,
    feed_quality = qualities
  ) |>
    dplyr::mutate(
      year = 2020L,
      territory = "ESP-1800-2025",
      sub_territory = paste0("q_", .data$feed_quality),
      item_cbs_code = 2513L,
      intake_dm_t = 100
    )

  res_sp <- whep::estimate_n_excretion(
    grid,
    options = list(method_digestibility = "species_feed_quality")
  )
  res_fq <- whep::estimate_n_excretion(
    grid,
    options = list(method_digestibility = "feed_quality")
  )

  expect_identical(nrow(res_sp), nrow(grid))
  expect_identical(nrow(res_fq), nrow(grid))
  expect_true(all(is.finite(res_sp$n_intake) & res_sp$n_intake > 0))
  expect_true(all(
    res_sp$n_excretion > 0 & res_sp$n_excretion < res_sp$n_intake
  ))
  expect_true(all(res_sp$vs_excretion > 0 & res_sp$vs_excretion < 100))
  expect_equal(res_sp$c_excretion, res_sp$vs_excretion * 0.47)
  expect_true(all(
    res_sp$c_excretion > 0 & res_sp$c_excretion < res_sp$vs_excretion
  ))

  # Digestibility method changes VS/C only for overridden monogastrics, never N.
  ord_cols <- c("sub_territory", "livestock_category")
  res_sp_ord <- dplyr::arrange(res_sp, dplyr::across(dplyr::all_of(ord_cols)))
  res_fq_ord <- dplyr::arrange(res_fq, dplyr::across(dplyr::all_of(ord_cols)))
  expect_equal(res_sp_ord$n_intake, res_fq_ord$n_intake)
  expect_equal(res_sp_ord$n_excretion, res_fq_ord$n_excretion)
  expect_true(all(res_sp_ord$vs_excretion <= res_fq_ord$vs_excretion + 1e-12))

  over_hit <- (res_sp_ord$livestock_category == "Pigs" &
    res_sp_ord$sub_territory %in% c("q_high_quality", "q_scavenging")) |
    (res_sp_ord$livestock_category == "Poultry" &
      res_sp_ord$sub_territory == "q_high_quality")
  expect_true(all(
    res_sp_ord$vs_excretion[over_hit] < res_fq_ord$vs_excretion[over_hit]
  ))
  expect_equal(
    res_sp_ord$vs_excretion[!over_hit],
    res_fq_ord$vs_excretion[!over_hit]
  )

  # Retention formula matches ipcc_tier2_n_retention for every category.
  ret_map <- bridge |>
    dplyr::left_join(
      whep::ipcc_tier2_n_retention,
      by = c("bo_category" = "category")
    ) |>
    dplyr::select("livestock_category", "n_retention_frac")
  checked <- dplyr::left_join(res_sp, ret_map, by = "livestock_category")
  expect_equal(
    checked$n_excretion,
    checked$n_intake * (1 - checked$n_retention_frac),
    tolerance = 1e-12
  )
})

test_that("estimate_n_excretion obeys scaling, additivity, order, and spatial conservation", {
  base <- .toy_intake() |>
    dplyr::mutate(
      territory = "ESP-1800-2025",
      sub_territory = NA_character_
    )
  res1 <- whep::estimate_n_excretion(base) |>
    dplyr::arrange(.data$livestock_category)

  # Linear scaling invariance under intake_minus_retention.
  k <- 3.5
  res_k <- whep::estimate_n_excretion(
    dplyr::mutate(base, intake_dm_t = .data$intake_dm_t * k)
  ) |>
    dplyr::arrange(.data$livestock_category)
  expect_equal(res_k$n_intake, res1$n_intake * k, tolerance = 1e-12)
  expect_equal(res_k$n_excretion, res1$n_excretion * k, tolerance = 1e-12)
  expect_equal(res_k$vs_excretion, res1$vs_excretion * k, tolerance = 1e-12)
  expect_equal(res_k$c_excretion, res1$c_excretion * k, tolerance = 1e-12)

  # Joint scaling invariance under intake_minus_product_n.
  prod1 <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~product_n,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       2.0,
    2020L, "ESP-1800-2025", NA_character_,  "Pigs",              0.1
  )
  pn1 <- whep::estimate_n_excretion(
    base,
    options = list(method = "intake_minus_product_n", product_n = prod1)
  ) |>
    dplyr::arrange(.data$livestock_category)
  pn_k <- whep::estimate_n_excretion(
    dplyr::mutate(base, intake_dm_t = .data$intake_dm_t * k),
    options = list(
      method = "intake_minus_product_n",
      product_n = dplyr::mutate(prod1, product_n = .data$product_n * k)
    )
  ) |>
    dplyr::arrange(.data$livestock_category)
  expect_equal(pn_k$n_intake, pn1$n_intake * k, tolerance = 1e-12)
  expect_equal(pn_k$n_excretion, pn1$n_excretion * k, tolerance = 1e-12)
  expect_equal(pn_k$vs_excretion, pn1$vs_excretion * k, tolerance = 1e-12)
  expect_equal(pn_k$c_excretion, pn1$c_excretion * k, tolerance = 1e-12)

  # Feed-row splitting additivity: splitting 100 t barley into 37 + 63 is exact.
  split_in <- dplyr::bind_rows(
    dplyr::mutate(base[1L, ], intake_dm_t = 37),
    dplyr::mutate(base[1L, ], intake_dm_t = 63),
    base[2:3, ]
  )
  res_split <- whep::estimate_n_excretion(split_in) |>
    dplyr::arrange(.data$livestock_category)
  expect_equal(res_split, res1, tolerance = 1e-12)

  # Row-order invariance and determinism.
  shuf <- base[c(3L, 1L, 2L), ]
  res_shuf <- whep::estimate_n_excretion(shuf) |>
    dplyr::arrange(.data$livestock_category)
  expect_equal(res_shuf, res1, tolerance = 1e-12)
  expect_identical(
    whep::estimate_n_excretion(base),
    whep::estimate_n_excretion(base)
  )

  # Spatial additivity: splitting across sub_territory cells conserves totals.
  cells_in <- dplyr::bind_rows(
    dplyr::mutate(
      base,
      sub_territory = "0.25_40.25",
      intake_dm_t = .data$intake_dm_t * 0.35
    ),
    dplyr::mutate(
      base,
      sub_territory = "0.75_40.25",
      intake_dm_t = .data$intake_dm_t * 0.65
    )
  )
  res_cells <- whep::estimate_n_excretion(cells_in)
  expect_identical(nrow(res_cells), 4L)
  cell_sum <- res_cells |>
    dplyr::summarise(
      n_intake = sum(.data$n_intake),
      n_excretion = sum(.data$n_excretion),
      vs_excretion = sum(.data$vs_excretion),
      c_excretion = sum(.data$c_excretion),
      .by = "livestock_category"
    ) |>
    dplyr::arrange(.data$livestock_category)
  expect_equal(cell_sum$n_intake, res1$n_intake, tolerance = 1e-12)
  expect_equal(cell_sum$n_excretion, res1$n_excretion, tolerance = 1e-12)
  expect_equal(cell_sum$vs_excretion, res1$vs_excretion, tolerance = 1e-12)
  expect_equal(cell_sum$c_excretion, res1$c_excretion, tolerance = 1e-12)
})

test_that("intake_minus_product_n clamps overshoot, handles NA, types, and mixed sub_territory", {
  mix_in <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       2513L,          "high_quality", 100,
    2020L, "ESP-1800-2025", "0.25_40.25",   "Cattle_milk",       2513L,          "high_quality", 200,
    2020L, "ESP-1800-2025", "0.25_40.25",   "Pigs",              2514L,          "high_quality", 50,
    2021L, "DEU-1990-2025", "0.25_40.25",   "Cattle_milk",       2513L,          "high_quality", 100
  )
  # Overshooting product_n clamps to 0; NA product_n coalesces to 0; unmatched
  # territory/year stays isolated with 0 retained N; double year matches int.
  mix_prod <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~product_n,
    2020,  "ESP-1800-2025", NA_character_,  "Cattle_milk",       1e6,
    2020,  "ESP-1800-2025", "0.25_40.25",   "Cattle_milk",       1.0,
    2020,  "ESP-1800-2025", "0.25_40.25",   "Pigs",              NA_real_
  )
  res <- whep::estimate_n_excretion(
    mix_in,
    options = list(method = "intake_minus_product_n", product_n = mix_prod)
  )
  expect_identical(nrow(res), 4L)
  expect_true(all(res$n_excretion >= 0 & res$n_excretion <= res$n_intake))

  nat_cm <- res[is.na(res$sub_territory), ]
  expect_identical(nat_cm$n_excretion, 0)

  cell_cm <- res[
    !is.na(res$sub_territory) &
      res$territory == "ESP-1800-2025" &
      res$livestock_category == "Cattle_milk",
  ]
  expect_equal(cell_cm$n_excretion, cell_cm$n_intake - 1.0, tolerance = 1e-12)

  cell_pigs <- res[res$livestock_category == "Pigs", ]
  expect_equal(cell_pigs$n_excretion, cell_pigs$n_intake, tolerance = 1e-12)

  deu_cm <- res[res$territory == "DEU-1990-2025", ]
  expect_equal(deu_cm$n_excretion, deu_cm$n_intake, tolerance = 1e-12)

  # Logical NA sub_territory in intake matches NA_character_ in product_n.
  log_in <- dplyr::mutate(mix_in[1L, ], sub_territory = NA)
  chr_prod <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    product_n = 0.5
  )
  res_log <- whep::estimate_n_excretion(
    log_in,
    options = list(method = "intake_minus_product_n", product_n = chr_prod)
  )
  expect_equal(res_log$n_excretion, res_log$n_intake - 0.5, tolerance = 1e-12)
})

test_that("estimate_n_excretion handles zero, NA/NaN, unknown items, 0-row, and data.table cleanly", {
  # Zero intake yields exact zeros across all mass outputs.
  zero_in <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    item_cbs_code = 2513L,
    feed_quality = "high_quality",
    intake_dm_t = 0
  )
  res_zero <- whep::estimate_n_excretion(zero_in)
  expect_identical(nrow(res_zero), 1L)
  expect_equal(res_zero$n_intake, 0)
  expect_equal(res_zero$n_excretion, 0)
  expect_equal(res_zero$vs_excretion, 0)
  expect_equal(res_zero$c_excretion, 0)

  # NA and NaN feed rows do not poison valid sibling rows in the same group.
  mixed_na <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       2513L,          "high_quality", 100,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       NA_integer_,    "grass",        NA_real_,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       2514L,          "high_quality", NaN
  )
  res_clean <- whep::estimate_n_excretion(mixed_na[1L, ])
  res_na <- whep::estimate_n_excretion(mixed_na)
  expect_equal(res_na, res_clean, tolerance = 1e-12)

  # Unknown non-NA item_cbs_code falls back to the selected forage_n option.
  unk_item <- dplyr::mutate(zero_in, item_cbs_code = 999999L, intake_dm_t = 100)
  res_unk <- whep::estimate_n_excretion(
    unk_item,
    options = list(forage_n = "gleam_grass_fresh")
  )
  expect_equal(res_unk$n_intake, 100 * 0.022, tolerance = 1e-12)

  # 0-row intake preserves schema and restricted provenance from intake or product_n.
  empty_in <- zero_in[0L, ]
  prod_r <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    product_n = 1.0,
    data_access = "restricted"
  ) |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access")
  res_e0 <- whep::estimate_n_excretion(
    empty_in,
    options = list(method = "intake_minus_product_n", product_n = prod_r)
  )
  expect_identical(nrow(res_e0), 0L)
  expect_identical(
    names(res_e0),
    c(
      "year",
      "territory",
      "sub_territory",
      "livestock_category",
      "n_intake",
      "n_excretion",
      "c_excretion",
      "vs_excretion",
      "method_n_excretion",
      "method_vs",
      "method_digestibility",
      "method_c_excretion",
      "method_forage_n"
    )
  )
  expect_identical(whep::whep_data_access(res_e0), "restricted")
  expect_null(attr(res_e0, ".internal.selfref"))

  # data.table inputs (territory, polity_code, and product_n) match tibbles
  # without mutating caller objects or leaking .internal.selfref.
  base <- .toy_intake() |>
    dplyr::mutate(
      territory = "ESP-1800-2025",
      sub_territory = NA_character_
    )
  dt_terr <- data.table::as.data.table(base)
  snap_terr <- data.table::copy(dt_terr)
  out_dt_terr <- whep::estimate_n_excretion(dt_terr)
  expect_identical(dt_terr, snap_terr)
  expect_equal(out_dt_terr, whep::estimate_n_excretion(base))
  expect_null(attr(out_dt_terr, ".internal.selfref"))

  dt_pol <- data.table::as.data.table(
    dplyr::rename(base, polity_code = "territory")
  )
  snap_pol <- data.table::copy(dt_pol)
  out_dt_pol <- whep::estimate_n_excretion(dt_pol)
  expect_identical(dt_pol, snap_pol)
  expect_equal(out_dt_pol, whep::estimate_n_excretion(base))
  expect_null(attr(out_dt_pol, ".internal.selfref"))

  dt_pn <- data.table::data.table(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    product_n = 2.0
  )
  snap_pn <- data.table::copy(dt_pn)
  out_dt_pn <- whep::estimate_n_excretion(
    dt_terr,
    options = list(method = "intake_minus_product_n", product_n = dt_pn)
  )
  expect_identical(dt_pn, snap_pn)
  expect_null(attr(out_dt_pn, ".internal.selfref"))
})

test_that("estimate_n_excretion aborts cleanly on invalid inputs and boundary options", {
  base <- .toy_intake()

  # Non-data-frame input and area_code-only input abort with schema classes.
  expect_error(
    whep::estimate_n_excretion(NULL),
    class = "whep_error_schema_input"
  )
  area_only <- base |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-"territory")
  expect_error(
    whep::estimate_n_excretion(area_only),
    class = "whep_error_schema_violation"
  )

  # Invalid feed_quality and NA livestock_category abort cleanly.
  bad_fq <- dplyr::mutate(base, feed_quality = "unknown_fq")
  expect_error(whep::estimate_n_excretion(bad_fq), "digestibility")
  na_fq <- dplyr::mutate(base, feed_quality = NA_character_)
  expect_error(whep::estimate_n_excretion(na_fq), "digestibility")
  na_lc <- dplyr::mutate(base, livestock_category = NA_character_)
  expect_error(whep::estimate_n_excretion(na_lc), "bridge")

  # Invalid c_vs_fraction boundary and type values all abort.
  bad_fracs <- list(0, 1, -0.2, NA_real_, NaN, Inf, c(0.4, 0.5), "0.47")
  for (val in bad_fracs) {
    expect_error(
      whep::estimate_n_excretion(base, options = list(c_vs_fraction = val)),
      "c_vs_fraction"
    )
  }

  # Invalid scalar method values abort cleanly.
  expect_error(
    whep::estimate_n_excretion(base, options = list(method = NA_character_)),
    "Unknown"
  )
  expect_error(
    whep::estimate_n_excretion(base, options = list(method = 123)),
    "Unknown"
  )
})

test_that("estimate_n_excretion aborts cleanly on length-0, length->1, or NULL method", {
  intake <- tibble::tibble(
    year = 2020L,
    territory = "203",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    item_cbs_code = 2513L,
    feed_quality = "high_quality",
    intake_dm_t = 100
  )
  bad_methods <- list(
    character(0),
    c("intake_minus_retention", "intake_minus_product_n"),
    NULL
  )
  for (m in bad_methods) {
    expect_error(
      whep::estimate_n_excretion(intake, options = list(method = m)),
      regexp = "Unknown",
      class = "rlang_error"
    )
  }
})

test_that("estimate_n_excretion aborts on duplicate product_n keys", {
  intake <- tibble::tibble(
    year = 2020L,
    territory = "203",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    item_cbs_code = 2513L,
    feed_quality = "high_quality",
    intake_dm_t = 100
  )
  dup_prod <- tibble::tibble(
    year = c(2020L, 2020L),
    territory = rep("203", 2L),
    sub_territory = rep(NA_character_, 2L),
    livestock_category = rep("Cattle_milk", 2L),
    product_n = c(0.5, 0.6)
  )
  expect_error(
    whep::estimate_n_excretion(
      intake,
      options = list(method = "intake_minus_product_n", product_n = dup_prod)
    ),
    class = "dplyr_error_join_relationship_many_to_one"
  )
})

test_that("estimate_n_excretion validates product_n schema without warnings", {
  intake <- tibble::tibble(
    year = 2020L,
    territory = "203",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    item_cbs_code = 2513L,
    feed_quality = "high_quality",
    intake_dm_t = 100
  )
  bad_prod <- tibble::tibble(
    year = 2020L,
    territory = "203",
    livestock_category = "Cattle_milk",
    product_n = 0.5
  )
  expect_no_warning(
    expect_error(
      whep::estimate_n_excretion(
        intake,
        options = list(method = "intake_minus_product_n", product_n = bad_prod)
      ),
      class = "whep_error_schema_violation"
    )
  )
  expect_no_warning(
    expect_error(
      whep::estimate_n_excretion(
        intake,
        options = list(method = "intake_minus_product_n", product_n = 5)
      ),
      class = "whep_error_schema_input"
    )
  )
  expect_no_warning(
    expect_error(
      whep::estimate_n_excretion(
        intake[0L, ],
        options = list(method = "intake_minus_product_n", product_n = bad_prod)
      ),
      class = "whep_error_schema_violation"
    )
  )
})

test_that("estimate_n_excretion joins product_n across mismatched territory types", {
  intake <- tibble::tibble(
    year = 2020L,
    territory = "203",
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    item_cbs_code = 2513L,
    feed_quality = "high_quality",
    intake_dm_t = 100
  )
  prod_int <- tibble::tibble(
    year = 2020L,
    territory = 203L,
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    product_n = 0.5
  )
  res_ci <- whep::estimate_n_excretion(
    intake,
    options = list(method = "intake_minus_product_n", product_n = prod_int)
  )
  expect_identical(nrow(res_ci), 1L)
  expect_type(res_ci$territory, "character")
  expect_equal(res_ci$n_excretion, res_ci$n_intake - 0.5, tolerance = 1e-12)

  intake_int <- dplyr::mutate(intake, territory = 203L)
  prod_chr <- dplyr::mutate(prod_int, territory = "203")
  res_ic <- whep::estimate_n_excretion(
    intake_int,
    options = list(method = "intake_minus_product_n", product_n = prod_chr)
  )
  expect_identical(nrow(res_ic), 1L)
  expect_type(res_ic$territory, "integer")
  expect_equal(res_ic$n_excretion, res_ic$n_intake - 0.5, tolerance = 1e-12)
})
