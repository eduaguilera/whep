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
