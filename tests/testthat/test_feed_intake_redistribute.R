# The per-category demand contract. The reporting-polity columns are part of it
# since whep#424, and they lead the frame because that is where the attach
# helper puts the key.
.feed_demand_contract <- function() {
  c(
    "year",
    "polity_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry",
    "livestock_category",
    "demand_dm_t",
    "method_demand"
  )
}

test_that("get_feed_intake local points to build_feed_intake_local", {
  # The local grain is run via the chunked-by-year batch function (the full
  # run is too large for one in-memory result); get_feed_intake redirects there.
  expect_error(
    whep::get_feed_intake(grain = "local"),
    "build_feed_intake_local"
  )
  expect_error(
    whep::get_feed_intake(grain = "local", demand_tier = "ipcc"),
    "build_feed_intake_local"
  )
})

test_that("build_feed_intake_local(example = TRUE) returns the contract", {
  out <- whep::build_feed_intake_local(example = TRUE)
  expect_s3_class(out, "tbl_df")
  expect_setequal(
    names(out),
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "sub_territory",
      "live_anim_code",
      "item_cbs_code",
      "feed_type",
      "supply",
      "intake",
      "intake_dry_matter",
      "loss",
      "loss_share",
      "method_grass_shortage"
    )
  )
  expect_true(all(out$supply == out$intake))
  expect_identical(unique(out$method_grass_shortage), "drop")
})

test_that(".local_paths defaults to pinned inputs", {
  paths <- whep:::.local_paths()
  expect_null(paths$run_dir)
  expect_null(paths$input_dir)
  expect_null(paths$grass_availability)
  expect_null(paths$grass_availability_path)
})

test_that(".local_paths keeps explicit custom inputs", {
  grass <- tibble::tibble(
    lon = 0,
    lat = 0,
    year = 2000L,
    grass_avail_dm_t = 1
  )
  paths <- whep:::.local_paths(
    run_dir = "/tmp/lpjml-run",
    input_dir = "/tmp/spatial-inputs",
    grass_availability = grass,
    grass_availability_path = "/tmp/grass.parquet"
  )
  expect_equal(paths$run_dir, "/tmp/lpjml-run")
  expect_equal(paths$input_dir, "/tmp/spatial-inputs")
  expect_identical(paths$grass_availability, grass)
  expect_equal(paths$grass_availability_path, "/tmp/grass.parquet")
})

test_that(".resolve_local_years defaults to all years, else the subset", {
  prod <- tibble::tibble(
    year = c(1999, 2000, 2001),
    polity_code = "ARM-1991-2025",
    item_prod_code = "1",
    unit = "heads",
    value = 1
  )
  expect_equal(whep:::.resolve_local_years(NULL, prod), 1999:2001)
  expect_equal(whep:::.resolve_local_years(c(2000L, 2050L), prod), 2000L)
})

test_that("get_feed_intake rejects unknown grain / demand_tier", {
  expect_error(whep::get_feed_intake(grain = "global"))
  expect_error(whep::get_feed_intake(demand_tier = "bouwman"))
})

test_that("get_feed_intake(example = TRUE) is unchanged by the new arguments", {
  expect_identical(
    whep::get_feed_intake(example = TRUE),
    whep::get_feed_intake(
      example = TRUE,
      grain = "national",
      demand_tier = "fcr"
    )
  )
})

test_that(".livestock_crosswalk is the verified 22-row 3-method mapping", {
  cw <- whep:::.livestock_crosswalk()
  expect_equal(nrow(cw), 22L)
  # IPCC Tier-2 energy covers only the 4 ruminant species; pigs/poultry use
  # Bouwman FCR (no Tier-2 energy model); draft/other use Krausmann per-head.
  expect_setequal(unique(cw$demand_source), c("ipcc", "fcr", "krausmann"))
  ipcc <- cw[cw$demand_source == "ipcc", ]
  expect_setequal(
    unique(ipcc$energy_species),
    c("Cattle", "Buffalo", "Sheep", "Goats")
  )
  # Only the IPCC ruminant rows carry an energy_species.
  expect_true(all(is.na(cw$energy_species[cw$demand_source != "ipcc"])))
  # FCR rows (pigs/poultry) must carry a Bouwman class for demand + mix.
  fcr <- cw[cw$demand_source == "fcr", ]
  expect_setequal(unique(fcr$item_bouwman), c("Pigs", "Poultry"))
  expect_true(all(!is.na(cw$live_anim_code)))
  expect_true(all(nzchar(cw$livestock_category)))
})

# Engine 1: DEMAND -------------------------------------------------------------

test_that("build_feed_demand(example = TRUE) returns the demand contract", {
  out <- whep::build_feed_demand(example = TRUE)
  expect_s3_class(out, "tbl_df")
  expect_named(out, .feed_demand_contract())
  expect_true(all(out$demand_dm_t > 0))
})

test_that("build_feed_demand builds the per-category demand from production", {
  testthat::local_mocked_bindings(
    get_primary_production = function(...) whep:::.ex_get_primary_prod()
  )
  out <- whep::build_feed_demand(demand_tier = "fcr")
  expect_s3_class(out, "tbl_df")
  expect_named(out, .feed_demand_contract())
})

test_that("build_feed_demand(by = 'feed_type') composes with redistribute_feed", {
  demand <- whep::build_feed_demand(example = TRUE, by = "feed_type")
  expect_named(
    demand,
    c(
      "year",
      "territory",
      "sub_territory",
      "livestock_category",
      "item_cbs_code",
      "feed_group",
      "feed_quality",
      "demand_dm_t",
      "fixed_demand"
    )
  )
  feed_avail <- tibble::tribble(
    ~year,
    ~sub_territory,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~avail_dm_t,
    ~feed_scale,
    2000L, NA_character_, 2514L, "cereals", "high_quality", 1e7, "national",
    2000L, NA_character_, 2591L, "residues", "residues", 5e6, "national"
  )
  out <- whep::redistribute_feed(demand, feed_avail)
  expect_s3_class(out, "tbl_df")
  expect_true("intake_dm_t" %in% names(out))
})

test_that(".demand_method_label maps the three methods by tier", {
  src <- c("ipcc", "fcr", "krausmann", "ipcc")
  expect_equal(
    whep:::.demand_method_label(src, "ipcc"),
    c(
      "ipcc_tier2_energy",
      "bouwman_fcr",
      "krausmann_per_head",
      "ipcc_tier2_energy"
    )
  )
  # Under the fcr tier even ruminants take the Bouwman FCR magnitude.
  expect_equal(
    whep:::.demand_method_label(src, "fcr"),
    c("bouwman_fcr", "bouwman_fcr", "krausmann_per_head", "bouwman_fcr")
  )
})

test_that(".combine_demand_methods records single or mixed provenance", {
  expect_equal(
    whep:::.combine_demand_methods(c("bouwman_fcr", "bouwman_fcr")),
    "bouwman_fcr"
  )
  # A mixed category (e.g. one ruminant from energy, another fell back to FCR)
  # keeps both methods so provenance is never hidden.
  expect_equal(
    whep:::.combine_demand_methods(c("ipcc_tier2_energy", "bouwman_fcr")),
    "bouwman_fcr+ipcc_tier2_energy"
  )
})

test_that(".energy_to_dm applies the GE/18.45 x 365 /1000 conversion", {
  energy <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~cohort_heads, ~gross_energy, ~diet_quality,
    2000L, "DEU-1990-2025", 976L,           100,           20,            "Medium"
  )
  out <- whep:::.energy_to_dm(energy)
  expected <- 100 * (20 / 18.45) * 365 / 1000
  expect_equal(out$demand_dm_t, expected, tolerance = 1e-6)
  expect_equal(out$live_anim_code, 976L)
  expect_identical(out$polity_code, "DEU-1990-2025")
  expect_null(attr(out, ".internal.selfref"))
})

test_that(".build_demand_energy handles double-typed production codes", {
  # Real get_primary_production carries item_cbs_code / live_anim_code as doubles;
  # the energy bridge keys live_anim_code as a character, so the path must not
  # break on the type (regression for the double-vs-character join).
  production <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,   ~value,
    2000,  "DEU-1990-2025", 976,            976,             "976",           "heads", 1e6
  )
  out <- whep:::.build_demand_energy(production, c(976L))
  expect_true(976L %in% out$live_anim_code)
  expect_gt(out$demand_dm_t[out$live_anim_code == 976L], 0)
})

test_that(".build_demand_energy adds lactation energy from a milk-yield row", {
  # A t_head milk-yield row must reach the energy model (its live_anim_code join
  # keys on a character). Dropping live_anim_code would zero lactation energy and
  # understate dairy demand ~1.85x; this guards that regression. The milk row
  # carries the dairy animal's DESIGNATED milk product code (882 for "Cattle,
  # dairy" 960): the yield-tagging join matches on (live_anim_code,
  # item_prod_code), so a row tagged with any other product code is not seen as
  # milk. Codes are doubles (real-data shape).
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,   ~value,
    2000,  "DEU-1990-2025", 960,            960,             "960",           "heads", 1e6
  )
  with_milk <- dplyr::bind_rows(
    base,
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
      2000,  "DEU-1990-2025", 960,            960,             "882",           "t_head", 5
    )
  )
  ph_base <- whep:::.build_demand_energy(base, c(960L))
  ph_milk <- whep:::.build_demand_energy(with_milk, c(960L))
  d_base <- ph_base$demand_dm_t[ph_base$live_anim_code == 960L]
  d_milk <- ph_milk$demand_dm_t[ph_milk$live_anim_code == 960L]
  expect_gt(d_milk, d_base * 1.2)
})

test_that(".aggregate_demand_to_category sums codes and keeps method", {
  totals <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~demand_dm_t, ~method_demand,
    2000L, "DEU-1990-2025", 1049L,           100,          "bouwman_fcr",
    2000L, "DEU-1990-2025", 1051L,            50,          "bouwman_fcr",
    2000L, "DEU-1990-2025", 1096L,            30,          "krausmann_per_head"
  )
  out <- whep:::.aggregate_demand_to_category(
    totals,
    whep:::.livestock_crosswalk()
  )
  pigs <- out[out$livestock_category == "Pigs", ]
  expect_equal(pigs$demand_dm_t, 150)
  expect_equal(pigs$method_demand, "bouwman_fcr")
  horses <- out[out$livestock_category == "Horses", ]
  expect_equal(horses$method_demand, "krausmann_per_head")
})

test_that(".aggregate_demand_to_category warns on an uncrosswalked code", {
  totals <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~demand_dm_t, ~method_demand,
    2000L, "DEU-1990-2025", 1049L,           100,          "bouwman_fcr",
    2000L, "DEU-1990-2025", 999999L,          40,          "bouwman_fcr"
  )
  expect_warning(
    out <- whep:::.aggregate_demand_to_category(
      totals,
      whep:::.livestock_crosswalk()
    ),
    "not in the crosswalk"
  )
  # The uncrosswalked code's demand is dropped, not silently carried through.
  expect_equal(sum(out$demand_dm_t), 100)
})

test_that(".tag_legacy_method warns on an uncrosswalked code", {
  totals <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~demand_dm_t,
    2000L, "DEU-1990-2025", 1049L,           100,
    2000L, "DEU-1990-2025", 999999L,          40
  )
  expect_warning(
    out <- whep:::.tag_legacy_method(totals, whep:::.livestock_crosswalk()),
    "not in the crosswalk"
  )
  expect_equal(sum(out$demand_dm_t), 100)
})

test_that(".demand_code_shares warns on an uncrosswalked code", {
  codes <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~demand_dm_t,
    2000L, "DEU-1990-2025", 1049L,           100,
    2000L, "DEU-1990-2025", 999999L,          40
  )
  expect_warning(
    out <- whep:::.demand_code_shares(codes, whep:::.livestock_crosswalk()),
    "not in the crosswalk"
  )
  expect_false(999999L %in% out$live_anim_code)
})

test_that(".build_demand_energy yields biologically plausible ruminant DM", {
  production <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,   ~value,
    2000L, "DEU-1990-2025", 976L,           NA_character_,   "976",           "heads", 1e6
  )
  cw <- whep:::.livestock_crosswalk()
  ruminants <- cw$live_anim_code[cw$demand_source == "ipcc"]
  out <- whep:::.build_demand_energy(production, ruminants)
  expect_true(976L %in% out$live_anim_code)
  per_head <- out$demand_dm_t[out$live_anim_code == 976L] / 1e6
  # A ~45 kg ewe eats roughly 0.3-0.6 t DM/yr.
  expect_gt(per_head, 0.2)
  expect_lt(per_head, 0.7)
})

test_that(".build_feed_demand_total returns the empty schema for no input", {
  empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = character(),
    item_cbs_code = integer(),
    unit = character(),
    value = numeric()
  )
  out <- whep:::.build_feed_demand_total(empty, "ipcc")
  expect_equal(nrow(out), 0L)
  expect_setequal(
    names(out),
    c(
      "year",
      "polity_code",
      "livestock_category",
      "demand_dm_t",
      "method_demand"
    )
  )
})

test_that(".overlay_energy_demand keeps uncovered ruminants without crashing", {
  # A ruminant present in legacy totals (product-only, no heads row) cannot be
  # covered by the energy overlay; it must keep its FCR magnitude + label and
  # warn, never error (the malformed-cli crash regression).
  totals <- tibble::tribble(
    ~year,
    ~polity_code,
    ~live_anim_code,
    ~demand_dm_t,
    ~method_demand,
    2000L,
    "DEU-1990-2025",
    946L,
    500, # buffalo, legacy FCR (no heads)
    "bouwman_fcr",
    2000L,
    "DEU-1990-2025",
    976L,
    999, # sheep, legacy (will be overlaid by energy)
    "bouwman_fcr"
  )
  production <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~live_anim_code,
    ~item_prod_code,
    ~unit,
    ~value,
    2000L,
    "DEU-1990-2025",
    976L,
    NA_character_,
    "976",
    "heads",
    1e6 # only sheep heads
  )
  cw <- whep:::.livestock_crosswalk()
  expect_warning(
    out <- whep:::.overlay_energy_demand(totals, production, cw),
    "could not be computed"
  )
  buffalo <- out[out$live_anim_code == 946L, ]
  expect_equal(buffalo$demand_dm_t, 500)
  expect_equal(buffalo$method_demand, "bouwman_fcr")
  sheep <- out[out$live_anim_code == 976L, ]
  expect_equal(sheep$method_demand, "ipcc_tier2_energy")
  expect_true(sheep$demand_dm_t != 999)
})

test_that("every ruminant cohort has a Global GLEAM weight", {
  # Guards against a future cohort being added to gleam_livestock_categories
  # without a matching weight, which would silently undercount energy demand.
  ruminants <- c("Cattle", "Buffalo", "Sheep", "Goats")
  cats <- whep::gleam_livestock_categories |>
    dplyr::filter(species %in% ruminants) |>
    dplyr::distinct(species, cohort)
  global_w <- whep::gleam_animal_weights |>
    dplyr::filter(region == "Global", species %in% ruminants) |>
    dplyr::distinct(species, cohort)
  missing <- dplyr::anti_join(cats, global_w, by = c("species", "cohort"))
  expect_equal(nrow(missing), 0L)
})

# Engine 2: MIX ----------------------------------------------------------------

test_that(".bouwman_feedtype_shares sum to 1 per product-region-year", {
  shares <- whep:::.bouwman_feedtype_shares(whep::conv_bouwman, 1970L)
  totals <- shares |>
    dplyr::summarise(
      tot = sum(dm_share, na.rm = TRUE),
      .by = c(item_bouwman, region_bouwman, year)
    )
  expect_true(all(abs(totals$tot - 1) < 1e-6))
})

test_that(".feedtype_feed_quality maps the 5 feed types, only grass fixed", {
  q <- whep:::.feedtype_feed_quality()
  expect_setequal(
    q$feed_type,
    c("grass", "crops", "residues", "animals", "scavenging")
  )
  expect_true(q$fixed_demand[q$feed_type == "grass"])
  expect_false(any(q$fixed_demand[q$feed_type != "grass"]))
})

test_that(".build_feed_mix conserves the total and emits a valid schema", {
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  demand_total <- tibble::tibble(
    year = 1970L,
    polity_code = pol,
    livestock_category = "Cattle_milk",
    demand_dm_t = 1000,
    method_demand = "ipcc_tier2_energy"
  )
  out <- whep:::.build_feed_mix(demand_total)
  expect_setequal(
    names(out),
    c(
      "year",
      "territory",
      "sub_territory",
      "livestock_category",
      "item_cbs_code",
      "feed_group",
      "feed_quality",
      "demand_dm_t",
      "fixed_demand"
    )
  )
  expect_null(attr(out, ".internal.selfref"))
  # Bouwman shares sum to 1, so the feed-type split conserves the total.
  expect_equal(sum(out$demand_dm_t), 1000, tolerance = 1e-6)
  expect_true(all(out$fixed_demand[out$feed_quality == "grass"]))
  # The emitted table is accepted by redistribute_feed.
  avail <- tibble::tibble(
    year = 1970L,
    territory = unique(out$territory),
    sub_territory = NA_character_,
    item_cbs_code = NA_integer_,
    feed_group = NA_character_,
    feed_quality = "high_quality",
    avail_dm_t = 1e6,
    feed_scale = "national"
  )
  expect_no_error(
    whep::redistribute_feed(
      out |> dplyr::mutate(fixed_demand = FALSE),
      avail
    )
  )
})

test_that(".build_feed_mix borrows grazer shares for draft species", {
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  demand_total <- tibble::tibble(
    year = 1970L,
    polity_code = pol,
    livestock_category = "Horses", # no Bouwman class -> grazer-average shares
    demand_dm_t = 500,
    method_demand = "krausmann_per_head"
  )
  out <- whep:::.build_feed_mix(demand_total)
  expect_gt(nrow(out), 0L)
  expect_equal(sum(out$demand_dm_t), 500, tolerance = 1e-6)
  expect_true("grass" %in% out$feed_quality)
})

test_that(".build_feed_mix conserves the Other category (no graniv fan-out)", {
  # Other maps to several graniv_grazers values (Grazers/Bees/Game); the bridge
  # must not fan its demand into duplicates (a 3x conservation bug).
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  demand_total <- tibble::tibble(
    year = 1970L,
    polity_code = pol,
    livestock_category = "Other",
    demand_dm_t = 1000,
    method_demand = "krausmann_per_head"
  )
  out <- whep:::.build_feed_mix(demand_total)
  expect_equal(sum(out$demand_dm_t), 1000, tolerance = 1e-6)
})

test_that(".build_feed_mix warns and drops demand for an area with no region", {
  demand_total <- tibble::tibble(
    year = 1970L,
    polity_code = "ZZZ-1900-2025",
    livestock_category = "Cattle_meat",
    demand_dm_t = 1000,
    method_demand = "ipcc_tier2_energy"
  )
  expect_warning(
    out <- whep:::.build_feed_mix(demand_total),
    "dropped from the mix"
  )
  expect_equal(nrow(out), 0L)
})

# Engine 3: ALLOCATION (national grain) ----------------------------------------

test_that(".build_feed_avail_national tags CBS feed with quality + scale", {
  cbs <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~feed,
    1970L,
    "ARM-1991-2025",
    2591L,
    1000, # groundnut cake -> high_quality
    1970L,
    "ARM-1991-2025",
    2105L,
    500 # straw to residues
  )
  out <- whep:::.build_feed_avail_national(cbs)
  expect_setequal(
    names(out),
    c(
      "year",
      "territory",
      "sub_territory",
      "item_cbs_code",
      "feed_group",
      "feed_quality",
      "avail_dm_t",
      "feed_scale",
      "method_feed_loss"
    )
  )
  expect_true(all(out$feed_scale == "national"))
  expect_true(all(is.na(out$sub_territory)))
  expect_true(all(c("high_quality", "residues") %in% out$feed_quality))
  expect_true(all(out$avail_dm_t > 0))
  # avail = feed * (1 - loss) * product_kgdm_kgfm: DM is below fresh matter.
  cake <- out[out$item_cbs_code == 2591L, ]
  expect_lt(cake$avail_dm_t, 1000)
})

test_that(".build_feed_avail_national warns on unclassified CBS feed mass", {
  cbs <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~feed,
    1970L,
    "ARM-1991-2025",
    2591L,
    1000, # groundnut cake -> high_quality, classified fine
    1970L,
    "ARM-1991-2025",
    999999L,
    250 # not in feed_taxonomy / items_full -> silently dropped pre-fix
  )
  expect_warning(
    out <- whep:::.build_feed_avail_national(cbs),
    "could not be classified"
  )
  # The unclassified item never reaches the returned availability.
  expect_false(999999L %in% out$item_cbs_code)
  expect_true(2591L %in% out$item_cbs_code)
})

test_that(".build_feed_avail_national names an item with no density row", {
  # An items_full Name_biomass that matches no biomass_coefs row drops the
  # item's feed mass at the density join. The warning has to say which item,
  # how much, and that the bridge -- not the taxonomy -- is the gap, because
  # the two need different repairs. The shipped bridge is exact since
  # whep#970, so the gap is made here by removing 2775's coefficient row.
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    1970L, "ARM-1991-2025", 2591L,          1000, # groundnut cake -> classified
    1970L, "ARM-1991-2025", 2775L,          302970 # aquatic plants -> row removed
  )
  coefs <- dplyr::filter(
    whep::biomass_coefs,
    .data$Name_biomass != "Aquatic Plants"
  )
  warning_text <- tryCatch(
    {
      whep:::.build_feed_avail_national(cbs, biomass_coefs = coefs)
      NA_character_
    },
    warning = function(w) conditionMessage(w)
  )
  # cli wraps the message to the console width, so compare on one line.
  warning_text <- stringr::str_squish(warning_text)
  expect_match(warning_text, "Aquatic Plants (2775)", fixed = TRUE)
  expect_match(warning_text, "302970", fixed = TRUE)
  expect_match(
    warning_text,
    "no biomass_coefs row named Aquatic Plants",
    fixed = TRUE
  )
  # It is classified by the taxonomy, so the taxonomy must not be blamed.
  expect_false(grepl("absent from feed_taxonomy", warning_text, fixed = TRUE))

  out <- suppressWarnings(
    whep:::.build_feed_avail_national(cbs, biomass_coefs = coefs)
  )
  expect_false(2775L %in% out$item_cbs_code)
})

test_that(".build_feed_avail_national does not blame a non_feed item", {
  # CBS item 2899 "Miscellaneous" has no biomass counterpart (NA
  # Name_biomass) and is tagged "non_feed", so availability excludes it by
  # design and no gap in biomass_coefs costs anything. Warning on it would report feed mass as lost
  # to a data gap when it was never offered as feed.
  cbs <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~feed,
    1970L,
    "ARM-1991-2025",
    2591L,
    1000, # groundnut cake -> high_quality, classified fine
    1970L,
    "ARM-1991-2025",
    2899L,
    500 # miscellaneous -> non_feed AND no Name_biomass
  )
  expect_no_warning(out <- whep:::.build_feed_avail_national(cbs))
  expect_false(2899L %in% out$item_cbs_code)
  expect_true(2591L %in% out$item_cbs_code)
})

test_that(".feed_loss_shares follows Wirsenius (2000) per feed class", {
  # Maize, soybean cake, brans | straw, other crop residues | harvested
  # grass, legume and mixed fodder | fodder vegetables and roots.
  codes <- c(2514L, 2590L, 2111L, 2105L, 2106L, 2000L, 2001L, 2003L, 2002L)
  expect_equal(
    whep:::.feed_loss_shares(codes, "wirsenius"),
    c(0, 0, 0, 0.1, 0.1, 0.2, 0.2, 0.2, 0.05)
  )
  expect_equal(whep:::.feed_loss_shares(codes, "flat"), rep(0.1, 9))
  expect_equal(whep:::.feed_loss_shares(codes, "none"), rep(0, 9))
  expect_error(whep:::.feed_loss_shares(codes, "gleam"), class = "rlang_error")
})

test_that(".build_feed_avail_national applies the selected feed loss", {
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2010L, "ESP-1800-2025", 2514L,          1000, # maize: an FBS product
    2010L, "ESP-1800-2025", 2105L,          1000, # straw: a crop by-product
    2010L, "ESP-1800-2025", 2000L,          1000  # fodder: harvested forage
  )
  avail <- function(method) {
    whep:::.build_feed_avail_national(cbs, feed_loss = method) |>
      dplyr::arrange(item_cbs_code)
  }
  none <- avail("none")
  wirsenius <- avail("wirsenius")
  flat <- avail("flat")
  # Rows ordered 2000, 2105, 2514.
  expect_equal(wirsenius$avail_dm_t / none$avail_dm_t, c(0.8, 0.9, 1))
  expect_equal(flat$avail_dm_t / none$avail_dm_t, rep(0.9, 3))
  default <- whep:::.build_feed_avail_national(cbs)
  expect_equal(dplyr::arrange(default, item_cbs_code), wirsenius)
  expect_true(all(wirsenius$method_feed_loss == "wirsenius"))
  expect_true(all(flat$method_feed_loss == "flat"))
  expect_error(avail("gleam"), class = "rlang_error")
})

test_that("the feed-loss method reaches the national allocator", {
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~live_anim_code, ~item_prod_code,
    ~unit, ~value,
    1970L, pol, 960L, NA_character_, "960", "heads", 1e6
  )
  # Too little cake for a million cows, so every tonne offered is eaten.
  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~feed,
    1970L, pol,          2591L,          1e5
  )
  hq_intake <- function(method) {
    data <- whep:::.feed_demand_data()
    data$feed_loss <- method
    out <- whep:::.run_redistribute_national(prod, cbs, "ipcc", data = data)
    sum(out$intake_dm_t[out$feed_quality == "high_quality"])
  }
  none <- hq_intake("none")
  expect_gt(none, 0)
  expect_equal(hq_intake("flat"), 0.9 * none)
  # Cake is a processing by-product: no loss under Wirsenius (2000).
  expect_equal(hq_intake("wirsenius"), none)
})

test_that("get_feed_intake and the local build pass feed_loss down", {
  seen <- new.env()
  testthat::local_mocked_bindings(
    .build_redistribute_intake = function(...) {
      seen$public <- list(...)$feed_loss
      tibble::tibble()
    },
    .add_reporting_polity_columns = function(x) x,
    .local_run_context = function(...) list(data = list()),
    .resolve_local_years = function(years, production) 2000L,
    .bind_local_years = function(years, ctx) {
      seen$local <- ctx$data$feed_loss
      tibble::tibble()
    }
  )
  whep::get_feed_intake(feed_loss = "flat")
  expect_equal(seen$public, "flat")
  whep::get_feed_intake()
  expect_equal(seen$public, "wirsenius")
  expect_error(
    whep::get_feed_intake(feed_loss = "gleam"),
    class = "rlang_error"
  )

  whep::build_feed_intake_local(feed_loss = "flat")
  expect_equal(seen$local, "flat")
  whep::build_feed_intake_local()
  expect_equal(seen$local, "wirsenius")
})

test_that(".build_redistribute_intake hands feed_loss to the engine", {
  seen <- new.env()
  testthat::local_mocked_bindings(
    .with_residue_kgdm = function(data, residues, ...) data,
    .national_redistribute = function(production, cbs, demand_tier, data, ...) {
      seen$engine <- data$feed_loss
      list(
        result = tibble::tibble(),
        code_shares = tibble::tibble(polity_code = character())
      )
    }
  )
  whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = tibble::tibble(year = integer(), polity_code = character()),
    cbs = tibble::tibble(year = integer(), polity_code = character()),
    residues = tibble::tibble(year = integer(), polity_code = character()),
    feed_loss = "none"
  )
  expect_equal(seen$engine, "none")
})

test_that(".run_redistribute_national meets grass, caps concentrates", {
  testthat::local_mocked_bindings(
    get_primary_residues = function(...) whep:::.example_get_primary_residues()
  )
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  prod <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~live_anim_code,
    ~item_prod_code,
    ~unit,
    ~value,
    1970L,
    pol,
    960L,
    NA_character_,
    "960",
    "heads",
    1e6 # dairy cows: grass + concentrate + residue demand
  )
  cbs <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~feed,
    1970L,
    pol,
    2591L,
    1e5 # limited high-quality supply -> underfeeding
  )
  out <- whep:::.run_redistribute_national(prod, cbs, "ipcc")
  grass <- out[out$feed_quality == "grass", ]
  # Grass demand is met in full via the unlimited grassland sink.
  expect_true(all(abs(grass$intake_dm_t - grass$demand_dm_t) < 1e-6))
  expect_true(all(grass$hierarchy_level == "6_grassland_unlimited"))
  # High-quality intake never exceeds the CBS availability offered.
  avail <- whep:::.build_feed_avail_national(cbs)
  hq_avail <- sum(avail$avail_dm_t[avail$feed_quality == "high_quality"])
  hq_intake <- sum(out$intake_dm_t[out$feed_quality == "high_quality"])
  expect_lte(hq_intake, hq_avail + 1e-6)
  expect_gt(hq_intake, 0)
})

test_that(".add_scavenging_avail injects avail equal to scavenging demand", {
  feed_demand <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~fixed_demand,
    2000L,
    "79",
    NA_character_,
    "Pigs",
    NA_integer_,
    NA_character_,
    "scavenging",
    30,
    FALSE,
    2000L,
    "79",
    NA_character_,
    "Poultry",
    NA_integer_,
    NA_character_,
    "scavenging",
    20,
    FALSE,
    2000L,
    "79",
    NA_character_,
    "Pigs",
    NA_integer_,
    NA_character_,
    "high_quality",
    50,
    FALSE
  )
  avail0 <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    item_cbs_code = integer(),
    feed_group = character(),
    feed_quality = character(),
    avail_dm_t = numeric(),
    feed_scale = character()
  )
  out <- whep:::.add_scavenging_avail(avail0, feed_demand)
  scav <- out[out$feed_quality == "scavenging", ]
  expect_equal(nrow(scav), 1L)
  expect_equal(scav$item_cbs_code, 3500L)
  expect_equal(scav$avail_dm_t, 50) # 30 + 20, summed across categories
  expect_equal(scav$feed_scale, "national")
})

test_that("scavenging demand is met from its own avail, not spilled elsewhere", {
  feed_demand <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~fixed_demand,
    2000L,
    "79",
    NA_character_,
    "Pigs",
    NA_integer_,
    NA_character_,
    "scavenging",
    30,
    FALSE,
    2000L,
    "79",
    NA_character_,
    "Pigs",
    NA_integer_,
    NA_character_,
    "high_quality",
    100,
    FALSE
  )
  avail0 <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    item_cbs_code = integer(),
    feed_group = character(),
    feed_quality = character(),
    avail_dm_t = numeric(),
    feed_scale = character()
  )
  feed_avail <- whep:::.add_scavenging_avail(avail0, feed_demand)
  res <- whep::redistribute_feed(feed_demand, feed_avail)
  # Scavenging is fully met from its own bounded availability.
  scav_intake <- sum(res$intake_dm_t[res$feed_quality == "scavenging"])
  expect_equal(scav_intake, 30, tolerance = 1e-6)
  # The scavenging item never feeds the high_quality demand (no spillover).
  hq <- res[res$feed_quality == "high_quality", ]
  expect_false(any(hq$item_cbs_code %in% 3500L, na.rm = TRUE))
})

# Phase 6: reshape to the get_feed_intake contract -----------------------------

test_that(".item_feedtype_lookup labels grass and folds additives into crops", {
  ft <- whep:::.item_feedtype_lookup()
  expect_setequal(
    unique(ft$feed_type),
    c("animals", "crops", "grass", "residues", "scavenging")
  )
  # The canonical Grassland item is grass (the grass-sink fallback code).
  expect_equal(ft$feed_type[ft$item_cbs_code == 3000L], "grass")
})

test_that(".item_kgdm_lookup gives the grass density used by the sink", {
  kg <- whep:::.item_kgdm_lookup()
  expect_true(all(kg$product_kgdm_kgfm > 0))
  expect_equal(kg$product_kgdm_kgfm[kg$item_cbs_code == 3000L], 0.2)
})

test_that(".demand_code_shares split sums to 1 within each category", {
  codes <- tibble::tribble(
    ~year,
    ~polity_code,
    ~live_anim_code,
    ~demand_dm_t,
    ~method_demand,
    2000L,
    "DEU-1990-2025",
    1049L,
    60, # Pigs
    "bouwman_fcr",
    2000L,
    "DEU-1990-2025",
    1051L,
    40, # Hogs to Pigs
    "bouwman_fcr"
  )
  out <- whep:::.demand_code_shares(codes, whep:::.livestock_crosswalk())
  pigs <- out[out$livestock_category == "Pigs", ]
  expect_equal(sum(pigs$code_share), 1, tolerance = 1e-9)
  expect_equal(pigs$code_share[pigs$live_anim_code == 1049L], 0.6)
})

test_that(".safe_share falls back to an equal split when total is zero", {
  expect_equal(whep:::.safe_share(c(0, 0, 0)), rep(1 / 3, 3))
  expect_equal(whep:::.safe_share(c(3, 1)), c(0.75, 0.25))
})

test_that(".safe_share treats NA and negative entries as zero (no DM leak)", {
  # An NA or negative share (a missing/invalid gridded-heads cell) must not
  # propagate NA into the demand nor inflate the other cells beyond the total.
  expect_equal(whep:::.safe_share(c(0.6, NA, 0.4)), c(0.6, 0, 0.4))
  expect_equal(whep:::.safe_share(c(3, -1, 1)), c(0.75, 0, 0.25))
})

test_that(".reshape_redistribute_intake returns the empty contract schema", {
  out <- whep:::.reshape_redistribute_intake(
    whep::redistribute_feed(
      tibble::tibble(
        year = integer(),
        territory = character(),
        sub_territory = character(),
        livestock_category = character(),
        item_cbs_code = integer(),
        feed_group = character(),
        feed_quality = character(),
        demand_dm_t = numeric(),
        fixed_demand = logical()
      ),
      tibble::tibble(
        year = integer(),
        sub_territory = character(),
        item_cbs_code = integer(),
        feed_group = character(),
        feed_quality = character(),
        avail_dm_t = numeric(),
        feed_scale = character()
      )
    ),
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      livestock_category = character(),
      live_anim_code = integer(),
      code_share = numeric()
    )
  )
  expect_equal(nrow(out), 0L)
  expect_setequal(
    names(out),
    c(
      "year",
      "polity_code",
      "live_anim_code",
      "item_cbs_code",
      "feed_type",
      "supply",
      "intake",
      "intake_dry_matter",
      "loss",
      "loss_share"
    )
  )
})

test_that(".reshape_redistribute_intake splits, labels, and converts to fresh", {
  ft <- whep:::.item_feedtype_lookup()
  expected_cake <- ft$feed_type[ft$item_cbs_code == 2591L]
  # A redistribute-style result: one Pigs concentrate row + one Cattle_milk
  # grass-sink row (item NA, feed_group grass).
  result <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~intake_dm_t,
    2000L,
    "DEU-1990-2025",
    NA_character_,
    "Pigs",
    2591L,
    "oilcakes",
    "high_quality",
    100,
    2000L,
    "DEU-1990-2025",
    NA_character_,
    "Cattle_milk",
    NA_integer_,
    "grass",
    "grass",
    50
  )
  code_shares <- tibble::tribble(
    ~year,
    ~polity_code,
    ~livestock_category,
    ~live_anim_code,
    ~code_share,
    2000L,
    "DEU-1990-2025",
    "Pigs",
    1049L,
    0.6,
    2000L,
    "DEU-1990-2025",
    "Pigs",
    1051L,
    0.4,
    2000L,
    "DEU-1990-2025",
    "Cattle_milk",
    960L,
    1
  )
  out <- whep:::.reshape_redistribute_intake(result, code_shares)
  # Demand-pull semantics.
  expect_true(all(out$supply == out$intake))
  expect_true(all(out$loss == 0))
  expect_true(all(out$loss_share == 0))
  # Conservation: total dry matter unchanged by the reshape.
  expect_equal(sum(out$intake_dry_matter), 150, tolerance = 1e-6)
  # Reverse-split: Pigs concentrate (100 DM) fans into 1049/1051 at 60/40.
  pigs <- out[out$live_anim_code %in% c(1049L, 1051L), ]
  expect_equal(sum(pigs$intake_dry_matter), 100, tolerance = 1e-6)
  expect_equal(
    pigs$intake_dry_matter[pigs$live_anim_code == 1049L],
    60,
    tolerance = 1e-6
  )
  expect_equal(unique(pigs$feed_type), expected_cake)
  # Grass sink: relabeled to item 3000, feed_type grass, fresh = DM / 0.2.
  grass <- out[out$feed_type == "grass", ]
  expect_equal(grass$item_cbs_code, 3000L)
  expect_equal(grass$intake_dry_matter, 50, tolerance = 1e-6)
  expect_equal(grass$intake, 50 / 0.2, tolerance = 1e-6)
  expect_equal(grass$live_anim_code, 960L)
})

test_that("national redistribute + reshape yields the contract and conserves DM", {
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  prod <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~live_anim_code,
    ~item_prod_code,
    ~unit,
    ~value,
    1970L,
    pol,
    960L,
    NA_character_,
    "960",
    "heads",
    1e6
  )
  cbs <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~feed,
    1970L,
    pol,
    2591L,
    1e5
  )
  engine <- whep:::.national_redistribute(prod, cbs, "ipcc")
  out <- whep:::.reshape_redistribute_intake(
    engine$result,
    engine$code_shares
  )
  expect_setequal(
    names(out),
    c(
      "year",
      "polity_code",
      "live_anim_code",
      "item_cbs_code",
      "feed_type",
      "supply",
      "intake",
      "intake_dry_matter",
      "loss",
      "loss_share"
    )
  )
  expect_type(out$polity_code, "character")
  # The dairy cohort's live_anim_code survives the reverse-split.
  expect_true(960L %in% out$live_anim_code)
  expect_true("grass" %in% out$feed_type)
  # Reshape conserves the redistribute dry-matter total.
  expect_equal(
    sum(out$intake_dry_matter),
    sum(engine$result$intake_dm_t),
    tolerance = 1e-6
  )
})

test_that("reshape warns when intake has no reverse-split weight", {
  # A category present in the result but absent from code_shares (a desync, or
  # a polity_code that did not match territory) would be silently dropped by
  # the inner join; the guard must surface it instead.
  result <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~intake_dm_t,
    2000L,
    "DEU-1990-2025",
    NA_character_,
    "Ghosts",
    2591L,
    "oilcakes",
    "high_quality",
    100
  )
  code_shares <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    livestock_category = "Pigs",
    live_anim_code = 1049L,
    code_share = 1
  )
  expect_warning(
    out <- whep:::.reshape_redistribute_intake(result, code_shares),
    "intake is dropped"
  )
  expect_equal(nrow(out), 0L)
})

# Provincial grain (sub_territory = cell) --------------------------------------

test_that(".distribute_demand_to_cells splits demand to cells and conserves", {
  feed_demand <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~fixed_demand,
    1970L,
    "79",
    NA_character_,
    "Cattle_milk",
    NA_integer_,
    NA_character_,
    "grass",
    1000,
    TRUE,
    1970L,
    "79",
    NA_character_,
    "Cattle_milk",
    NA_integer_,
    NA_character_,
    "high_quality",
    500,
    FALSE
  )
  cell_shares <- tibble::tribble(
    ~year,
    ~territory,
    ~livestock_category,
    ~sub_territory,
    ~cell_share,
    1970L,
    "79",
    "Cattle_milk",
    "cellA",
    0.7,
    1970L,
    "79",
    "Cattle_milk",
    "cellB",
    0.3
  )
  out <- whep:::.distribute_demand_to_cells(feed_demand, cell_shares)
  expect_setequal(unique(out$sub_territory), c("cellA", "cellB"))
  # Cell shares sum to 1, so the total is conserved.
  expect_equal(sum(out$demand_dm_t), 1500, tolerance = 1e-9)
  grass_a <- out$demand_dm_t[
    out$sub_territory == "cellA" & out$feed_quality == "grass"
  ]
  expect_equal(grass_a, 700, tolerance = 1e-9)
  expect_true(all(
    c("territory", "sub_territory", "fixed_demand") %in% names(out)
  ))
})

test_that(".distribute_demand_to_cells renormalises shares not summing to 1", {
  # Real gridded heads need not sum to exactly 1 (rounding, border cells); the
  # renormalisation must conserve the total rather than drop or inflate it.
  feed_demand <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~fixed_demand,
    1970L,
    "79",
    NA_character_,
    "Cattle_milk",
    NA_integer_,
    NA_character_,
    "grass",
    1000,
    TRUE
  )
  cell_shares <- tibble::tribble(
    ~year,
    ~territory,
    ~livestock_category,
    ~sub_territory,
    ~cell_share,
    1970L,
    "79",
    "Cattle_milk",
    "cellA",
    0.3,
    1970L,
    "79",
    "Cattle_milk",
    "cellB",
    0.2
  )
  out <- whep:::.distribute_demand_to_cells(feed_demand, cell_shares)
  expect_equal(sum(out$demand_dm_t), 1000, tolerance = 1e-9)
  # 0.3 / (0.3 + 0.2) = 0.6 of the total.
  expect_equal(
    out$demand_dm_t[out$sub_territory == "cellA"],
    600,
    tolerance = 1e-9
  )
})

test_that("reshape reports grass-deficit substitute as residues, not grass", {
  # Substitute is leftover non-grass roughage filling a bounded-grass deficit;
  # it must be labelled residues at a roughage density, not folded into grass
  # (which would over-state fresh matter ~5x).
  result <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~intake_dm_t,
    2000L,
    "DEU-1990-2025",
    NA_character_,
    "Cattle_milk",
    NA_integer_,
    "substitute",
    "substitute",
    90
  )
  code_shares <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    livestock_category = "Cattle_milk",
    live_anim_code = 960L,
    code_share = 1
  )
  out <- whep:::.reshape_redistribute_intake(result, code_shares)
  expect_equal(nrow(out), 1L)
  expect_equal(out$feed_type, "residues")
  expect_equal(out$intake_dry_matter, 90, tolerance = 1e-6)
  # Fresh matter at the dry-roughage density 0.9, not the grass density 0.2.
  expect_equal(out$intake, 90 / 0.9, tolerance = 1e-6)
})

test_that(".grass_to_cells maps grass to per-cell local grass_availability", {
  grass <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~grass_avail_dm_t,
    10.25, 50.25, 2000L, 1000,
    10.75, 50.25, 2000L, 500
  )
  # cell (10.25, 50.25) is a border cell split 0.6 ARM / 0.4 AFG; the other
  # cell is wholly ARM.
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    10.25, 50.25, "ARM-1991-2025", 0.6,
    10.25, 50.25, "AFG-1919-2025", 0.4,
    10.75, 50.25, "ARM-1991-2025", 1.0
  )
  out <- whep:::.grass_to_cells(grass, cell_polity)
  expect_setequal(
    names(out),
    c("year", "territory", "sub_territory", "grass_avail_dm_t")
  )
  cell_b <- whep:::.cell_id(10.25, 50.25)
  es_border <- out$grass_avail_dm_t[
    out$territory == "ARM-1991-2025" & out$sub_territory == cell_b
  ]
  expect_equal(es_border, 600, tolerance = 1e-9)
  expect_equal(
    out$grass_avail_dm_t[out$territory == "AFG-1919-2025"],
    400,
    tolerance = 1e-9
  )
  # The split conserves the cell's total grass.
  expect_equal(sum(out$grass_avail_dm_t), 1500, tolerance = 1e-9)
})

test_that(".grass_to_cells splits a border cell on the polycell share", {
  # The polycell support (.carbon_cell_support(), the default country_grid of
  # the local grain) names its share `cell_area_frac`, not `polity_frac`. The
  # heads are split by it, so the grass ceiling must be too: read as a missing
  # share, each polity of a border cell got the WHOLE cell's grass.
  grass <- tibble::tribble(
    ~lon  , ~lat  , ~year , ~grass_avail_dm_t ,
    10.25 , 50.25 , 2000L ,              1000 ,
    10.75 , 50.25 , 2000L ,               500
  )
  support <- tibble::tribble(
    ~lon  , ~lat  , ~polity_code    , ~cell_area_frac ,
    10.25 , 50.25 , "ARM-1991-2025" ,             0.6 ,
    10.25 , 50.25 , "AFG-1919-2025" ,             0.4 ,
    10.75 , 50.25 , "ARM-1991-2025" ,             1.0
  )
  out <- whep:::.grass_to_cells(grass, support)
  expect_equal(
    out$grass_avail_dm_t[out$territory == "AFG-1919-2025"],
    400,
    tolerance = 1e-9
  )
  expect_equal(sum(out$grass_avail_dm_t), sum(grass$grass_avail_dm_t))
})

test_that(".grass_to_cells refuses a support with no polity share", {
  grass <- tibble::tibble(lon = 10.25, lat = 50.25, year = 2000L)
  grass$grass_avail_dm_t <- 1000
  support <- tibble::tibble(
    lon = 10.25,
    lat = 50.25,
    polity_code = "ARM-1991-2025"
  )
  expect_error(whep:::.grass_to_cells(grass, support), "polity share")
})

test_that(".heads_to_cell_shares maps species groups and shares per category", {
  gridded_heads <- tibble::tribble(
    ~year, ~species_group, ~polity_code,    ~lon,  ~lat,  ~heads,
    2000L, "sheep_goats",  "ARM-1991-2025", 10.25, 50.25, 70,
    2000L, "sheep_goats",  "ARM-1991-2025", 10.75, 50.25, 30,
    2000L, "cattle_dairy", "ARM-1991-2025", 10.25, 50.25, 100
  )
  out <- whep:::.heads_to_cell_shares(gridded_heads)
  expect_setequal(
    names(out),
    c("year", "territory", "livestock_category", "sub_territory", "cell_share")
  )
  # sheep_goats feeds BOTH Sheep and Goats with the SAME 70/30 cell pattern.
  expect_setequal(
    unique(out$livestock_category),
    c("Sheep", "Goats", "Cattle_milk")
  )
  cell_a <- whep:::.cell_id(10.25, 50.25)
  sheep <- out[out$livestock_category == "Sheep", ]
  goats <- out[out$livestock_category == "Goats", ]
  expect_equal(sum(sheep$cell_share), 1, tolerance = 1e-9)
  expect_equal(
    sheep$cell_share[sheep$sub_territory == cell_a],
    0.7,
    tolerance = 1e-9
  )
  expect_equal(
    goats$cell_share[goats$sub_territory == cell_a],
    0.7,
    tolerance = 1e-9
  )
  # Cattle_milk occupies only cell_a, so its share is 1.
  expect_equal(out$cell_share[out$livestock_category == "Cattle_milk"], 1)
})

test_that(".species_group_to_category covers every crosswalk category", {
  # Guards against a feed category with no gridded proxy (its demand would be
  # dropped from the local allocation).
  m <- whep:::.species_group_to_category()
  cw_cats <- unique(whep:::.livestock_crosswalk()$livestock_category)
  expect_true(all(cw_cats %in% m$livestock_category))
})

test_that(".distribute_demand_to_cells warns on demand with no cell share", {
  feed_demand <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~fixed_demand,
    1970L,
    "79",
    NA_character_,
    "Ghosts",
    NA_integer_,
    NA_character_,
    "grass",
    1000,
    TRUE
  )
  cell_shares <- tibble::tribble(
    ~year,
    ~territory,
    ~livestock_category,
    ~sub_territory,
    ~cell_share,
    1970L,
    "79",
    "Cattle_milk",
    "cellA",
    1
  )
  expect_warning(
    out <- whep:::.distribute_demand_to_cells(feed_demand, cell_shares),
    "dropped from the local"
  )
  expect_equal(nrow(out), 0L)
})

test_that("local run yields a per-cell contract, grass capped per cell", {
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  prod <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~live_anim_code,
    ~item_prod_code,
    ~unit,
    ~value,
    1970L,
    pol,
    960L,
    NA_character_,
    "960",
    "heads",
    1e6
  )
  cbs <- tibble::tribble(
    ~year,
    ~polity_code,
    ~item_cbs_code,
    ~feed,
    1970L,
    pol,
    2591L,
    1e5
  )
  cell_shares <- tibble::tribble(
    ~year,
    ~territory,
    ~livestock_category,
    ~sub_territory,
    ~cell_share,
    1970L,
    pol,
    "Cattle_milk",
    "cellA",
    0.7,
    1970L,
    pol,
    "Cattle_milk",
    "cellB",
    0.3
  )
  # cellA grass ceiling is tight (forces a per-cell cap); cellB is effectively
  # unlimited. Grass availability carries territory so border cells are not
  # conflated across polities.
  grass_avail <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~grass_avail_dm_t,
    1970L,
    pol,
    "cellA",
    1e5,
    1970L,
    pol,
    "cellB",
    1e12
  )
  eng <- whep:::.run_redistribute_local(
    prod,
    cbs,
    "ipcc",
    list(cell_shares = cell_shares, grass_avail = grass_avail)
  )
  out <- whep:::.reshape_redistribute_intake(
    eng$result,
    eng$code_shares,
    local = TRUE
  )
  expect_true("sub_territory" %in% names(out))
  expect_setequal(unique(out$sub_territory), c("cellA", "cellB"))
  expect_true(960L %in% out$live_anim_code)
  # The reshape conserves the redistribute dry-matter total (substitute folded).
  expect_equal(
    sum(out$intake_dry_matter),
    sum(eng$result$intake_dm_t),
    tolerance = 1e-6
  )
  grass_a <- sum(out$intake_dry_matter[
    out$feed_type == "grass" & out$sub_territory == "cellA"
  ])
  grass_b <- sum(out$intake_dry_matter[
    out$feed_type == "grass" & out$sub_territory == "cellB"
  ])
  # cellA holds 70% of the dairy herd, so without a cap it would eat MORE grass
  # than cellB. The per-cell cap reverses that: cellA grass < cellB grass.
  expect_lt(grass_a, grass_b)
})

test_that(".apply_grass_border_grazing pulls neighbour surplus to a deficit cell", {
  # cellA (deficit: demand 100, capped to its ceiling 30) borders cellB (surplus:
  # demand 20 of a 100 ceiling). With a 10% border allowance, cellA recovers
  # 0.1 x cellB-surplus(80) = 8 from across the edge.
  result <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~intake_dm_t,
    ~scaling_factor,
    ~hierarchy_level,
    ~requested_item,
    ~source_compartment,
    ~fixed_demand,
    2000L,
    "1",
    "10.25_50.25",
    "Cattle_meat",
    NA_integer_,
    "grass",
    "grass",
    100,
    30,
    0.3,
    "6_grassland_unlimited",
    NA_integer_,
    "10.25_50.25",
    TRUE,
    2000L,
    "1",
    "10.75_50.25",
    "Cattle_meat",
    NA_integer_,
    "grass",
    "grass",
    20,
    20,
    1,
    "6_grassland_unlimited",
    NA_integer_,
    "10.75_50.25",
    TRUE
  )
  grass_avail <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~grass_avail_dm_t,
    2000L,
    "1",
    "10.25_50.25",
    30,
    2000L,
    "1",
    "10.75_50.25",
    100
  )
  out <- whep:::.apply_grass_border_grazing(result, grass_avail, 0.1)
  border <- out[out$hierarchy_level == "8_grass_border_grazing", ]
  expect_equal(nrow(border), 1L)
  expect_equal(border$sub_territory, "10.25_50.25")
  expect_equal(border$intake_dm_t, 8, tolerance = 1e-6)
  expect_equal(border$feed_quality, "grass")
  # Conservation: total grass intake rises by exactly the recovered 8 (drawn from
  # the neighbour's unused ceiling, so the global grass is still respected).
  expect_equal(
    sum(out$intake_dm_t) - sum(result$intake_dm_t),
    8,
    tolerance = 1e-6
  )
})

test_that(".apply_grass_border_grazing tops up only the deficit left after substitute", {
  # cellA: grass demand 100, capped to 30, with a 50 non-grass substitute fill, so
  # only 20 of demand is still unmet. Border grazing must fill at most that 20
  # (not the full 70 grass gap), so total intake never exceeds demand.
  result <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~intake_dm_t,
    ~scaling_factor,
    ~hierarchy_level,
    ~requested_item,
    ~source_compartment,
    ~fixed_demand,
    2000L,
    "1",
    "10.25_50.25",
    "Cattle_meat",
    NA_integer_,
    "grass",
    "grass",
    100,
    30,
    0.8,
    "6_grassland_unlimited",
    NA_integer_,
    "10.25_50.25",
    TRUE,
    2000L,
    "1",
    "10.25_50.25",
    "Cattle_meat",
    NA_integer_,
    "substitute",
    "substitute",
    100,
    50,
    0.8,
    "7_grass_deficit_substitute",
    NA_integer_,
    "10.25_50.25",
    TRUE,
    2000L,
    "1",
    "10.75_50.25",
    "Cattle_meat",
    NA_integer_,
    "grass",
    "grass",
    20,
    20,
    1,
    "6_grassland_unlimited",
    NA_integer_,
    "10.75_50.25",
    TRUE
  )
  grass_avail <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~grass_avail_dm_t,
    2000L,
    "1",
    "10.25_50.25",
    30,
    2000L,
    "1",
    "10.75_50.25",
    100
  )
  # allowance 0.5 -> neighbour offers 0.5 x 80 = 40, but only 20 of demand is unmet.
  out <- whep:::.apply_grass_border_grazing(result, grass_avail, 0.5)
  border <- out[out$hierarchy_level == "8_grass_border_grazing", ]
  expect_equal(sum(border$intake_dm_t), 20, tolerance = 1e-6)
  # cellA total intake (grass 30 + substitute 50 + border 20) equals its demand.
  cell_a <- out[out$sub_territory == "10.25_50.25", ]
  expect_equal(sum(cell_a$intake_dm_t), 100, tolerance = 1e-6)
})

test_that(".apply_grass_border_grazing does nothing without a surplus neighbour", {
  # Two deficit cells that are NOT king-move neighbours: no border grazing.
  result <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~item_cbs_code,
    ~feed_group,
    ~feed_quality,
    ~demand_dm_t,
    ~intake_dm_t,
    ~scaling_factor,
    ~hierarchy_level,
    ~requested_item,
    ~source_compartment,
    ~fixed_demand,
    2000L,
    "1",
    "10.25_50.25",
    "Sheep",
    NA_integer_,
    "grass",
    "grass",
    100,
    30,
    0.3,
    "6_grassland_unlimited",
    NA_integer_,
    "10.25_50.25",
    TRUE
  )
  grass_avail <- tibble::tibble(
    year = 2000L,
    territory = "1",
    sub_territory = "10.25_50.25",
    grass_avail_dm_t = 30
  )
  out <- whep:::.apply_grass_border_grazing(result, grass_avail, 0.1)
  expect_equal(nrow(out), nrow(result))
  expect_false("8_grass_border_grazing" %in% out$hierarchy_level)
})

test_that("grass border grazing only flows within a country", {
  # A surplus cell in country 1 sits between a same-country deficit neighbour and
  # a different-country deficit neighbour (a 0.5-degree cell can be shared by, or
  # border, another country). The allowance must reach only the same-country one.
  cells <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~lon, ~lat, ~surplus, ~deficit,
    2000L, "1", "0_0", 0, 0, 100, 0,
    2000L, "1", "0.5_0", 0.5, 0, 0, 50,
    2000L, "2", "0.5_0", 0.5, 0, 0, 50
  )
  flows <- whep:::.grass_border_flows(cells, 0.1)
  # Only territory 1 (same country as the surplus) receives grass.
  expect_setequal(flows$territory, "1")
  expect_true(all(flows$received > 0))
})

test_that(".apply_grass_border_grazing does not feed cells already met by straw and grass", {
  # whep#1861: two neighbouring cells with plenty of grass. Cell 1 asks for
  # 100 t residues (60 t straw + 40 t own grass -> 0 unmet); cell 2 asks for
  # 10 t grass. Border grazing must add nothing and keep total intake at 110 t.
  demand <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "A",        "10.25_50.25",  "Cattle_meat",       NA_integer_,    "residues",  "residues",    100,          TRUE,
    2010L, "A",        "10.75_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       10,           TRUE
  )
  straw <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "A",        NA_character_,  2105L,          "residues",  "residues",    60,          "national"
  )
  grass <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2010L, "A",        "10.25_50.25",  1000,
    2010L, "A",        "10.75_50.25",  1000
  )
  r <- whep::redistribute_feed(
    demand,
    straw,
    options = list(grass_availability = grass, distribute_surplus = FALSE)
  )
  expect_equal(sum(r$intake_dm_t), 110, tolerance = 1e-6)

  b <- whep:::.apply_grass_border_grazing(r, grass, allowance = 0.1)
  expect_equal(sum(b$intake_dm_t), 110, tolerance = 1e-6)
  expect_false("8_grass_border_grazing" %in% b$hierarchy_level)

  # Invariant: no cell's total intake may exceed its total demand.
  cell_intake <- b |>
    dplyr::summarise(intake = sum(intake_dm_t), .by = sub_territory)
  cell_demand <- demand |>
    dplyr::summarise(demand = sum(demand_dm_t), .by = sub_territory)
  cmp <- dplyr::inner_join(cell_intake, cell_demand, by = "sub_territory")
  expect_true(all(cmp$intake <= cmp$demand + 1e-6))
})

test_that(".apply_grass_border_grazing tops up only true unmet demand when grass is short after straw", {
  # whep#1861: cell 1 asks for 100 t residues; straw covers 60 t and own grass
  # covers 25 t, leaving 15 t unmet. Border grazing must recover 15 t, not 75 t.
  demand <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "A",        "10.25_50.25",  "Cattle_meat",       NA_integer_,    "residues",  "residues",    100,          TRUE,
    2010L, "A",        "10.75_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       10,           TRUE
  )
  straw <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group, ~feed_quality, ~avail_dm_t, ~feed_scale,
    2010L, "A",        NA_character_,  2105L,          "residues",  "residues",    60,          "national"
  )
  grass <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2010L, "A",        "10.25_50.25",  25,
    2010L, "A",        "10.75_50.25",  1000
  )
  r <- whep::redistribute_feed(
    demand,
    straw,
    options = list(grass_availability = grass, distribute_surplus = FALSE)
  )
  expect_equal(sum(r$intake_dm_t), 95, tolerance = 1e-6)

  b <- whep:::.apply_grass_border_grazing(r, grass, allowance = 0.1)
  border <- b[b$hierarchy_level == "8_grass_border_grazing", ]
  expect_equal(sum(border$intake_dm_t), 15, tolerance = 1e-6)
  expect_equal(sum(b$intake_dm_t), 110, tolerance = 1e-6)

  cell_a <- b[b$sub_territory == "10.25_50.25", ]
  expect_equal(sum(cell_a$intake_dm_t), 100, tolerance = 1e-6)
})

test_that(".apply_grass_border_grazing splits border grass by true row deficit across mixed feeds", {
  # Cell 1 has two categories and mixed feeds:
  # - Cattle_meat asks 100 t residues (60 t straw + 20 t capped grass -> 20 t unmet)
  #   and 40 t concentrates (40 t met -> 0 unmet);
  # - Sheep asks 40 t grass (20 t capped grass -> 20 t unmet).
  # Cell 2 asks 10 t grass from a 410 t ceiling (400 t surplus).
  # Both categories have equal true unmet demand (20 t each), so border grass
  # must split 50/50 and neither cell nor category intake may exceed demand.
  demand <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group,    ~feed_quality,  ~demand_dm_t, ~fixed_demand,
    2010L, "A",        "10.25_50.25",  "Cattle_meat",       NA_integer_,    "residues",     "residues",     100,          TRUE,
    2010L, "A",        "10.25_50.25",  "Cattle_meat",       NA_integer_,    "concentrates", "high_quality", 40,           TRUE,
    2010L, "A",        "10.25_50.25",  "Sheep",             NA_integer_,    "grass",        "grass",        40,           TRUE,
    2010L, "A",        "10.75_50.25",  "Cattle_meat",       NA_integer_,    "grass",        "grass",        10,           TRUE
  )
  avail <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~item_cbs_code, ~feed_group,    ~feed_quality,  ~avail_dm_t, ~feed_scale,
    2010L, "A",        NA_character_,  2105L,          "residues",     "residues",     60,          "national",
    2010L, "A",        NA_character_,  2511L,          "concentrates", "high_quality", 40,          "national"
  )
  grass <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2010L, "A",        "10.25_50.25",  40,
    2010L, "A",        "10.75_50.25",  410
  )
  r <- whep::redistribute_feed(
    demand,
    avail,
    options = list(grass_availability = grass, distribute_surplus = FALSE)
  )

  # Partial recovery: allowance 0.05 -> 0.05 x 400 = 20 t, split 10 / 10.
  partial <- whep:::.apply_grass_border_grazing(r, grass, allowance = 0.05)
  p_border <- partial[partial$hierarchy_level == "8_grass_border_grazing", ]
  expect_equal(sum(p_border$intake_dm_t), 20, tolerance = 1e-6)
  expect_equal(
    p_border$intake_dm_t[p_border$livestock_category == "Cattle_meat"],
    10,
    tolerance = 1e-6
  )
  expect_equal(
    p_border$intake_dm_t[p_border$livestock_category == "Sheep"],
    10,
    tolerance = 1e-6
  )

  # Full recovery: allowance 0.5 -> 200 t offered, capped at 40 t unmet.
  full <- whep:::.apply_grass_border_grazing(r, grass, allowance = 0.5)
  by_cat <- full |>
    dplyr::summarise(
      intake = sum(intake_dm_t),
      .by = c(sub_territory, livestock_category)
    )
  dem_cat <- demand |>
    dplyr::summarise(
      demand = sum(demand_dm_t),
      .by = c(sub_territory, livestock_category)
    )
  cmp <- dplyr::inner_join(
    by_cat,
    dem_cat,
    by = c("sub_territory", "livestock_category")
  )
  expect_true(all(cmp$intake <= cmp$demand + 1e-6))
  expect_equal(cmp$intake, cmp$demand, tolerance = 1e-6)
})

test_that(".apply_grass_border_grazing handles scaling_factor above 1 and NA", {
  # A sink row with scaling_factor > 1 must clamp to 0 (never negative) and an
  # NA scaling_factor on a zero-demand row must not poison a sibling deficit.
  result <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2000L, "1",        "10.25_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          30,           0.3,             "6_grassland_unlimited", NA_integer_,     "10.25_50.25",       TRUE,
    2000L, "1",        "10.25_50.25",  "Sheep",             NA_integer_,    "grass",     "grass",       100,          120,          1.2,             "6_grassland_unlimited", NA_integer_,     "10.25_50.25",       TRUE,
    2000L, "1",        "10.25_50.25",  "Goats",             NA_integer_,    "grass",     "grass",       0,            0,            NA_real_,        "6_grassland_unlimited", NA_integer_,     "10.25_50.25",       TRUE,
    2000L, "1",        "10.75_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       20,           20,           1,               "6_grassland_unlimited", NA_integer_,     "10.75_50.25",       TRUE
  )
  grass <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2000L, "1",        "10.25_50.25",  150,
    2000L, "1",        "10.75_50.25",  100
  )
  # Neighbour surplus is 80 t; allowance 0.5 offers 40 t, all of which must go
  # to Cattle_meat (true unmet 70 t), not inflated by Sheep's negative 1 - sf.
  out <- whep:::.apply_grass_border_grazing(result, grass, allowance = 0.5)
  border <- out[out$hierarchy_level == "8_grass_border_grazing", ]
  expect_equal(nrow(border), 1L)
  expect_equal(border$livestock_category, "Cattle_meat")
  expect_equal(border$intake_dm_t, 40, tolerance = 1e-6)

  # A cell whose only sink row has scaling_factor > 1 receives no border grass.
  only_over <- result[
    result$livestock_category != "Cattle_meat" |
      result$sub_territory == "10.75_50.25",
  ]
  out_over <- whep:::.apply_grass_border_grazing(only_over, grass, 0.5)
  expect_false("8_grass_border_grazing" %in% out_over$hierarchy_level)
})

# whep#467 --------------------------------------------------------------------

.demand_row <- function() {
  tibble::tibble(
    year = 1970L,
    polity_code = "ROW-1850-2025",
    livestock_category = "Cattle_milk",
    demand_dm_t = 1000,
    method_demand = "ipcc_tier2_energy"
  )
}

test_that(".build_feed_mix places Rest-of-World demand and conserves it", {
  out <- whep:::.build_feed_mix(.demand_row())

  expect_gt(nrow(out), 0L)
  expect_setequal(out$territory, "ROW-1850-2025")
  # The blended shares still sum to 1 per (item, year), so nothing is created
  # or lost by spreading the bucket over its members' regions.
  expect_equal(sum(out$demand_dm_t), 1000, tolerance = 1e-6)
})

test_that("region_fallback 'none' keeps the old Rest-of-World drop", {
  data <- whep:::.feed_demand_data("none")

  expect_warning(
    out <- whep:::.build_feed_mix(.demand_row(), data),
    "No Bouwman region for 1 area"
  )
  expect_equal(nrow(out), 0L)
})

test_that("the Rest-of-World mix is a weighted average of its regions", {
  # Placing the whole bucket in one region must reproduce that region's split,
  # so the blend is an average of the members' regions and not a new region.
  lookup <- whep:::.feed_region_lookup()
  weights <- dplyr::filter(lookup, .data$polity_code == "ROW-1850-2025")
  data <- whep:::.feed_demand_data()

  per_region <- weights$region_bouwman |>
    purrr::map2(weights$region_weight, \(region, weight) {
      one <- data
      one$feed_region <- tibble::tibble(
        polity_code = "ROW-1850-2025",
        region_bouwman = region,
        region_weight = 1
      )
      whep:::.build_feed_mix(.demand_row(), one) |>
        dplyr::mutate(demand_dm_t = .data$demand_dm_t * weight)
    }) |>
    dplyr::bind_rows() |>
    dplyr::summarise(
      demand_dm_t = sum(.data$demand_dm_t),
      .by = c("feed_quality", "fixed_demand")
    ) |>
    dplyr::arrange(.data$feed_quality)

  blended <- whep:::.build_feed_mix(.demand_row(), data) |>
    dplyr::select("feed_quality", "fixed_demand", "demand_dm_t") |>
    dplyr::arrange(.data$feed_quality)

  expect_equal(blended, dplyr::relocate(per_region, "demand_dm_t", .after = -1))
})

# ---- Feed eligibility (whep#1218) --------------------------------------------

test_that(".feed_table_exclusions bars roughage from granivores only", {
  excl <- whep:::.feed_table_exclusions(whep:::.livestock_crosswalk())
  expect_setequal(unique(excl$livestock_category), c("Pigs", "Poultry"))
  # Straw, Other crop residues and the green fodders have no granivore feed
  # type in feed_taxonomy. 2106 is mostly oilcrop stalks and cane tops, the
  # same fibrous straw as 2105 (whep#1218).
  expect_setequal(
    unique(excl$item_cbs_code),
    c(2105L, 2106L, 2000L, 2001L, 2003L)
  )
  expect_equal(nrow(excl), 10L)
})

test_that(".with_feed_eligibility derives, disables and yields to options", {
  cw <- whep:::.livestock_crosswalk()
  derived <- whep:::.with_feed_eligibility(list(), "feed_table", cw)
  expect_equal(derived$feed_eligibility, "feed_table")
  expect_gt(nrow(derived$feed_exclusions), 0)
  none <- whep:::.with_feed_eligibility(list(), "none", cw)
  expect_null(none$feed_exclusions)
  own <- tibble::tibble(livestock_category = "Pigs", item_cbs_code = 1L)
  kept <- whep:::.with_feed_eligibility(
    list(feed_exclusions = own),
    "feed_table",
    cw
  )
  expect_equal(kept$feed_exclusions, own)
  expect_error(whep:::.with_feed_eligibility(list(), "bogus", cw))
})

test_that("national engine never feeds crop residues to pigs (feed_table)", {
  region <- whep:::.feed_region_lookup()
  bouwman_regions <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% bouwman_regions][1]
  testthat::local_mocked_bindings(
    get_primary_residues = function(...) {
      tibble::tribble(
        ~year, ~polity_code, ~item_cbs_code_crop, ~item_cbs_code_residue,
        ~value, ~value_dm,
        1970L, pol, 2511L, 2105L, 1e6, 876000,
        1970L, pol, 2601L, 2106L, 1e6, 132000
      )
    }
  )
  codes <- tibble::tribble(
    ~year, ~polity_code, ~live_anim_code, ~demand_dm_t, ~method_demand,
    1970L, pol,          1049L,           1e5,          "bouwman_fcr",
    1970L, pol,          960L,            1e5,          "ipcc_tier2"
  )
  testthat::local_mocked_bindings(
    .build_feed_demand_codes = function(...) codes
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~feed,
    1970L, pol,          2105L,          1e6,
    1970L, pol,          2106L,          1e6
  )
  straw_to <- function(out, category, items = c(2105L, 2106L)) {
    sum(out$intake_dm_t[
      out$livestock_category == category & out$item_cbs_code %in% items
    ])
  }
  restricted <- whep:::.run_redistribute_national(NULL, cbs, "ipcc")
  expect_equal(straw_to(restricted, "Pigs"), 0)
  expect_gt(straw_to(restricted, "Cattle_milk", 2106L), 0)
  expect_gt(straw_to(restricted, "Cattle_milk", 2105L), 0)
  expect_equal(unique(restricted$method_feed_eligibility), "feed_table")
  # The unmet pig demand is reported as underfeeding, not hidden.
  pigs <- restricted[restricted$livestock_category == "Pigs", ]
  expect_lt(sum(pigs$intake_dm_t), sum(unique(pigs$demand_dm_t)))

  open <- whep:::.run_redistribute_national(
    NULL,
    cbs,
    "ipcc",
    feed_eligibility = "none"
  )
  expect_gt(straw_to(open, "Pigs", 2105L), 0)
  expect_gt(straw_to(open, "Pigs", 2106L), 0)
  expect_equal(unique(open$method_feed_eligibility), "none")
})

test_that("the local grain hands the heads the unfolded polity support", {
  # run_spatialize() passes `polity_support` to build_gridded_livestock() and
  # the local grain did not, so on the default year-aware grid the herd a
  # national table books to a dissolving polity in its final year matched no
  # cell: Sudan (former) in 2011 and the USSR in 1991 (whep#1312).
  seen <- new.env()
  support <- tibble::tibble(
    polity_code = "SUD-1956-2011",
    start_year = 1956L,
    end_year = 2011L
  )
  testthat::local_mocked_bindings(
    .load_livestock_inputs = function(input_dir, config = list()) {
      list(
        livestock_data = "livestock",
        gridded_pasture = "pasture",
        gridded_cropland = "cropland",
        country_grid = "grid",
        polity_support = support,
        species_proxy = NULL,
        manure_pattern = NULL
      )
    },
    build_gridded_livestock = function(...) {
      seen$args <- list(...)
      "heads"
    },
    build_grass_availability = function(...) "grass",
    .heads_to_cell_shares = function(x) x,
    .grass_to_cells = function(grass, grid) grass
  )

  whep:::.local_spatial_inputs(2011L, whep:::.local_paths())

  expect_identical(seen$args$polity_support, support)
  expect_identical(seen$args$country_grid, "grid")
})

test_that("national intake retains crop anchors for historical residue DM", {
  seen <- new.env()
  testthat::local_mocked_bindings(
    .national_redistribute = function(production, cbs, demand_tier, data, ...) {
      seen$kgdm <- data$residue_kgdm
      seen$years <- production$year
      list(result = tibble::tibble(), code_shares = tibble::tibble())
    },
    .reshape_redistribute_intake = function(...) tibble::tibble(),
    get_primary_residues = function(...) stop("CBS already carries the mix")
  )
  whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = .fi_residue_crops(),
    cbs = whep:::.cbs_residue_backcast(
      .fi_residue_history(),
      .fi_residue_crops(),
      1955L
    ),
    years = 1955L
  )
  expect_equal(unique(seen$years), 1955L)
  expect_equal(nrow(seen$kgdm), 1L)
  expected <- whep:::.backcast_crop_residues(
    .fi_residue_history(),
    .fi_residue_crops(),
    1955L
  ) |>
    whep:::.residue_feed_kgdm()
  expect_equal(seen$kgdm, expected)
  expect_gt(sum(seen$kgdm$residue_kgdm_kgfm), 0)
  # Explicit injected residues retain their pre-existing precedence.
  supplied <- dplyr::mutate(.fi_residue_history(), year = 1955L)
  whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = .fi_residue_crops(),
    cbs = whep:::.cbs_residue_backcast(
      .fi_residue_history(),
      .fi_residue_crops(),
      1955L
    ),
    years = 1955L,
    residues = supplied
  )
  expect_equal(seen$kgdm, whep:::.residue_feed_kgdm(supplied))
})

test_that("historical residue content follows the CBS-selected method", {
  crops <- dplyr::bind_rows(
    .fi_residue_crops(),
    .fi_residue_crops() |>
      dplyr::mutate(unit = "ha", value = 100)
  )
  read_content <- function(method) {
    cbs <- whep:::.cbs_residue_backcast(
      .fi_residue_history(),
      crops,
      1955L,
      method = method
    )
    out <- whep:::.with_residue_kgdm(list(), NULL, cbs)$residue_kgdm
    expect_equal(nrow(out), 1L)
    rows <- whep:::.backcast_crop_residues(
      .fi_residue_history(),
      crops,
      1955L,
      method = method
    )
    expect_equal(out, whep:::.residue_feed_kgdm(rows))
    out$residue_kgdm_kgfm
  }
  expect_lt(read_content("production_ratio"), read_content("area_rate"))
})

test_that("CBS-provided crop mix is authoritative without rereading pins", {
  cbs <- whep:::.cbs_residue_backcast(
    .fi_residue_history(),
    .fi_residue_crops(),
    1955L
  )
  out <- whep:::.with_residue_kgdm(
    list(),
    stop("must not read a different residue vintage"),
    cbs
  )
  expect_equal(out$residue_kgdm, attr(cbs, "residue_feed_kgdm"))
  # Hand-built balances without provenance retain the existing gap warning.
  flat <- tibble::tibble(
    year = 1955L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2106L,
    feed = 100
  )
  missing <- whep:::.with_residue_kgdm(list(), .fi_residue_history(), flat)
  expect_warning(
    whep:::.build_feed_avail_national(
      flat,
      residue_kgdm = missing$residue_kgdm
    ),
    "100 t fresh"
  )
})

test_that("local context uses the same historical CBS crop mix", {
  cbs <- whep:::.cbs_residue_backcast(
    .fi_residue_history(),
    .fi_residue_crops(),
    1955L
  )
  testthat::local_mocked_bindings(
    .local_paths = function(...) list(),
    get_primary_residues = function(...) stop("must not reread residues")
  )
  ctx <- whep:::.local_run_context(
    "ipcc",
    "historical",
    production = .fi_residue_crops(),
    cbs = cbs
  )
  expect_equal(ctx$data$residue_kgdm, attr(cbs, "residue_feed_kgdm"))
})

test_that("post-anchor residue content is unchanged", {
  rows <- .fi_residue_history()
  baseline <- whep:::.residue_feed_kgdm(rows)
  cbs <- whep:::.cbs_residue_backcast(rows, .fi_residue_crops(), 1955L)
  attr(cbs, "residue_feed_kgdm") <- dplyr::bind_rows(
    attr(cbs, "residue_feed_kgdm"),
    baseline
  )
  got <- whep:::.with_residue_kgdm(list(), rows, cbs)$residue_kgdm |>
    dplyr::filter(.data$year >= 1961L)
  expect_equal(got, baseline)
})

test_that("feed demand, mix, and national intake run natively on polity_code", {
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e5,
    2000L, "DEU-1990-2025", 2733L,          "1049",          "1035",          "tonnes", 5000
  )
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "DEU-1990-2025", 2511L,          1e5,
    2000L, "DEU-1990-2025", 2514L,          1e5
  )
  prod_area <- dplyr::mutate(
    dplyr::select(prod_pol, -"polity_code"),
    area_code = 79L
  )
  cbs_area <- dplyr::mutate(
    dplyr::select(cbs_pol, -"polity_code"),
    area_code = 79L
  )

  eng_pol <- whep:::.national_redistribute(prod_pol, cbs_pol, "ipcc")
  eng_area <- whep:::.national_redistribute(prod_area, cbs_area, "ipcc")
  intake_pol <- whep:::.reshape_redistribute_intake(
    eng_pol$result,
    eng_pol$code_shares
  )
  intake_area <- whep:::.reshape_redistribute_intake(
    eng_area$result,
    eng_area$code_shares
  )

  expect_false("area_code" %in% names(intake_pol))
  expect_true("polity_code" %in% names(intake_pol))
  expect_equal(unique(intake_pol$polity_code), "DEU-1990-2025")
  expect_equal(
    dplyr::select(intake_pol, -"polity_code"),
    dplyr::select(intake_area, -"area_code"),
    tolerance = 1e-6
  )

  # Rest-of-World member-mix fallback works on ROW-1850-2025 as on legacy 999.
  row_legacy <- tibble::tibble(
    year = 1970L,
    area_code = 999L,
    livestock_category = "Cattle_milk",
    demand_dm_t = 1000,
    method_demand = "ipcc_tier2_energy"
  )
  mix_pol <- whep:::.build_feed_mix(.demand_row())
  mix_999 <- whep:::.build_feed_mix(row_legacy)
  expect_setequal(mix_pol$territory, "ROW-1850-2025")
  expect_equal(
    dplyr::arrange(mix_pol, .data$feed_quality)$demand_dm_t,
    dplyr::arrange(mix_999, .data$feed_quality)$demand_dm_t,
    tolerance = 1e-6
  )
})

test_that(".local_spatial_inputs caches livestock inputs and skips unused grid", {
  calls <- 0L
  seen_cfg <- NULL
  testthat::local_mocked_bindings(
    .load_livestock_inputs = function(input_dir, config = list()) {
      calls <<- calls + 1L
      seen_cfg <<- config
      list(
        livestock_data = "livestock",
        gridded_pasture = "pasture",
        gridded_cropland = "cropland",
        country_grid = "default_grid",
        polity_support = NULL,
        species_proxy = NULL,
        manure_pattern = NULL
      )
    },
    build_gridded_livestock = function(...) "heads",
    build_grass_availability = function(...) "grass",
    .heads_to_cell_shares = function(x) x,
    .grass_to_cells = function(grass, grid) grid
  )

  paths <- whep:::.local_paths()
  static_grid <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  out1 <- whep:::.local_spatial_inputs(2014L, paths, country_grid = static_grid)
  out2 <- whep:::.local_spatial_inputs(2015L, paths, country_grid = static_grid)

  expect_equal(calls, 1L)
  expect_true(isTRUE(seen_cfg$skip_country_grid))
  expect_true(isTRUE(seen_cfg$skip_polity_support))
  expect_identical(out1$grass_avail, static_grid)
  expect_identical(out2$grass_avail, static_grid)
})

test_that(".load_livestock_inputs skips country_grid and polity_support when flagged", {
  grid_called <- FALSE
  support_called <- FALSE
  testthat::local_mocked_bindings(
    .read_spatial_input = function(...) tibble::tibble(),
    .read_livestock_mapping = function() tibble::tibble(),
    .load_country_grid = function(...) {
      grid_called <<- TRUE
      tibble::tibble()
    },
    .load_polity_support = function(...) {
      support_called <<- TRUE
      tibble::tibble()
    }
  )

  out <- whep:::.load_livestock_inputs(
    NULL,
    config = list(skip_country_grid = TRUE, skip_polity_support = TRUE)
  )
  expect_false(grid_called)
  expect_false(support_called)
  expect_null(out$country_grid)
  expect_null(out$polity_support)
})

test_that(".local_spatial_inputs caches pinned grass across multi-year runs", {
  grass_calls <- 0L
  seen_years <- NULL
  grass_tbl <- tibble::tribble(
    ~lon, ~lat, ~year, ~grass_npp_gc_m2, ~grass_avail_dm_t_ha, ~grass_avail_dm_t,
    0.25, 0.25, 2014L, 100,              1.0,                  10.0,
    0.25, 0.25, 2015L, 120,              1.2,                  12.0
  )
  testthat::local_mocked_bindings(
    .load_livestock_inputs = function(...) {
      list(
        livestock_data = "livestock",
        gridded_pasture = "pasture",
        gridded_cropland = "cropland",
        country_grid = "default_grid",
        polity_support = NULL,
        species_proxy = NULL,
        manure_pattern = NULL
      )
    },
    build_gridded_livestock = function(...) "heads",
    build_grass_availability = function(years = NULL, ...) {
      grass_calls <<- grass_calls + 1L
      seen_years <<- years
      dplyr::filter(grass_tbl, as.integer(.data$year) %in% as.integer(years))
    },
    .heads_to_cell_shares = function(x) x,
    .grass_to_cells = function(grass, grid) grass
  )

  static_grid <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )
  paths <- whep:::.local_paths(years = c(1600L, 2014L, 2015L))

  out_2014 <- whep:::.local_spatial_inputs(
    2014L,
    paths,
    country_grid = static_grid
  )
  out_2015 <- whep:::.local_spatial_inputs(
    2015L,
    paths,
    country_grid = static_grid
  )
  out_empty <- whep:::.local_spatial_inputs(
    1600L,
    paths,
    country_grid = static_grid
  )

  expect_equal(grass_calls, 1L)
  expect_identical(seen_years, c(1600L, 2014L, 2015L))
  expect_identical(out_2014$grass_avail, grass_tbl[1L, ])
  expect_identical(out_2015$grass_avail, grass_tbl[2L, ])
  expect_identical(out_empty$grass_avail, grass_tbl[0L, ])
})

test_that(".local_spatial_inputs bypasses grass cache for custom or 1-yr runs", {
  grass_calls <- 0L
  seen_years <- list()
  grass_tbl <- tibble::tribble(
    ~lon, ~lat, ~year, ~grass_npp_gc_m2, ~grass_avail_dm_t_ha, ~grass_avail_dm_t,
    0.25, 0.25, 2014L, 100,              1.0,                  10.0,
    0.25, 0.25, 2015L, 120,              1.2,                  12.0
  )
  testthat::local_mocked_bindings(
    .load_livestock_inputs = function(...) {
      list(
        livestock_data = "livestock",
        gridded_pasture = "pasture",
        gridded_cropland = "cropland",
        country_grid = "default_grid",
        polity_support = NULL,
        species_proxy = NULL,
        manure_pattern = NULL
      )
    },
    build_gridded_livestock = function(...) "heads",
    build_grass_availability = function(years = NULL, ...) {
      grass_calls <<- grass_calls + 1L
      seen_years[[grass_calls]] <<- years
      dplyr::filter(grass_tbl, as.integer(.data$year) %in% as.integer(years))
    },
    .heads_to_cell_shares = function(x) x,
    .grass_to_cells = function(grass, grid) grass
  )

  static_grid <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 1
  )

  p_single <- whep:::.local_paths(years = 2014L)
  whep:::.local_spatial_inputs(2014L, p_single, country_grid = static_grid)
  expect_identical(seen_years[[1L]], 2014L)

  p_custom <- whep:::.local_paths(
    grass_availability = grass_tbl,
    years = c(2014L, 2015L)
  )
  whep:::.local_spatial_inputs(2014L, p_custom, country_grid = static_grid)
  whep:::.local_spatial_inputs(2015L, p_custom, country_grid = static_grid)
  expect_equal(grass_calls, 3L)
  expect_identical(seen_years[[2L]], 2014L)
  expect_identical(seen_years[[3L]], 2015L)
})

test_that(".local_spatial_inputs preserves non-df grass mocks with multi-year paths", {
  testthat::local_mocked_bindings(
    .load_livestock_inputs = function(...) {
      list(
        livestock_data = "livestock",
        gridded_pasture = "pasture",
        gridded_cropland = "cropland",
        country_grid = "default_grid",
        polity_support = NULL,
        species_proxy = NULL,
        manure_pattern = NULL
      )
    },
    build_gridded_livestock = function(...) "heads",
    build_grass_availability = function(...) "grass",
    .heads_to_cell_shares = function(x) x,
    .grass_to_cells = function(grass, grid) grass
  )

  paths <- whep:::.local_paths(years = c(2014L, 2015L))
  out <- whep:::.local_spatial_inputs(2014L, paths, country_grid = "g")
  expect_identical(out$grass_avail, "grass")
})

test_that(".write_local_years narrows cached grass years to unwritten files", {
  tmp <- withr::local_tempdir()
  file.create(file.path(tmp, "feed_intake_local_2014.parquet"))
  seen_years <- NULL
  testthat::local_mocked_bindings(
    .local_year_intake = function(yr, ctx) {
      seen_years <<- ctx$paths$years
      tibble::tibble(year = yr)
    }
  )
  ctx <- list(paths = whep:::.local_paths(years = c(2014L, 2015L)))
  suppressMessages(
    whep:::.write_local_years(c(2014L, 2015L), ctx, tmp, overwrite = FALSE)
  )
  expect_identical(seen_years, 2015L)
})

test_that(".aggregate_demand_to_category handles mixed, NA, and empty methods", {
  cw <- whep:::.livestock_crosswalk()
  cattle_codes <- as.integer(cw$live_anim_code[
    cw$livestock_category == "Cattle_meat"
  ])
  skip_if(length(cattle_codes) < 2L)
  totals <- tibble::tibble(
    year = c(2010L, 2010L, 2011L, 2012L),
    polity_code = rep("ARM-1991-2025", 4L),
    live_anim_code = c(
      cattle_codes[1L],
      cattle_codes[2L],
      cattle_codes[1L],
      cattle_codes[1L]
    ),
    demand_dm_t = c(100, 50, 20, 10),
    method_demand = c(
      "ipcc_tier2_energy",
      "bouwman_fcr",
      NA_character_,
      "bouwman_fcr"
    )
  )
  out <- whep:::.aggregate_demand_to_category(totals, cw)
  expect_equal(out$demand_dm_t[out$year == 2010L], 150)
  expect_identical(
    out$method_demand[out$year == 2010L],
    "bouwman_fcr+ipcc_tier2_energy"
  )
  expect_identical(out$method_demand[out$year == 2011L], "")
  expect_identical(out$method_demand[out$year == 2012L], "bouwman_fcr")
  expect_null(attr(out, ".internal.selfref"))

  empty <- whep:::.aggregate_demand_to_category(totals[0L, ], cw)
  expect_identical(nrow(empty), 0L)
  expect_identical(
    names(empty),
    c(
      "year",
      "polity_code",
      "livestock_category",
      "demand_dm_t",
      "method_demand"
    )
  )
})

test_that(".demand_code_shares falls back to equal split on zero/NA demand", {
  cw <- whep:::.livestock_crosswalk()
  cattle_codes <- as.integer(cw$live_anim_code[
    cw$livestock_category == "Cattle_meat"
  ])
  skip_if(length(cattle_codes) < 2L)
  codes <- tibble::tibble(
    year = c(2010L, 2010L),
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    live_anim_code = cattle_codes[1:2],
    demand_dm_t = c(0, NA_real_)
  )
  out <- whep:::.demand_code_shares(codes, cw)
  expect_equal(out$code_share, c(0.5, 0.5))
  expect_null(attr(out, ".internal.selfref"))
})

test_that(".summarise_feed_intake keeps substitute NA items last and handles empty", {
  res <- tibble::tibble(
    year = c(2010L, 2010L, 2010L),
    polity_code = rep("ARM-1991-2025", 3L),
    sub_territory = c("c1", "c1", "c1"),
    live_anim_code = c(10L, 10L, 10L),
    item_cbs_code = c(NA_integer_, 2511L, 2511L),
    feed_group = c("substitute", "crop", "crop"),
    feed_type = c("Grains", "Grains", "Grains"),
    intake_dm_t = c(5, 10, 20),
    intake = c(5, 11, 22),
    intake_dry_matter = c(5, 10, 20)
  )
  out <- whep:::.summarise_feed_intake(res, local = TRUE)
  expect_identical(out$item_cbs_code, c(2511L, NA_integer_))
  expect_equal(out$intake, c(33, 5))
  expect_equal(out$supply, c(33, 5))
  expect_null(attr(out, ".internal.selfref"))

  empty <- whep:::.summarise_feed_intake(res[0L, ], local = FALSE)
  expect_identical(nrow(empty), 0L)
  expect_false("sub_territory" %in% names(empty))
})

test_that(".grass_to_cells and .heads_to_cell_shares run natively on polity_code", {
  grass <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~grass_avail_dm_t,
    10.25, 50.25, 2000L, 1000,
    10.75, 50.25, 2000L, 500
  )
  cp_pol <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 50.25, "DEU-1990-2025", 0.6,
    10.25, 50.25, "ESP-1800-2025", 0.4,
    10.75, 50.25, "DEU-1990-2025", 1.0
  )

  g_pol <- whep:::.grass_to_cells(grass, cp_pol)
  expect_setequal(unique(g_pol$territory), c("DEU-1990-2025", "ESP-1800-2025"))
  expect_equal(
    g_pol$grass_avail_dm_t[g_pol$territory == "ESP-1800-2025"],
    400,
    tolerance = 1e-12
  )
  expect_equal(sum(g_pol$grass_avail_dm_t), 1500, tolerance = 1e-12)

  # Empty grass input returns typed empty tibble cleanly.
  g_empty <- whep:::.grass_to_cells(grass[0L, ], cp_pol)
  expect_identical(nrow(g_empty), 0L)
  expect_identical(
    names(g_empty),
    c("year", "territory", "sub_territory", "grass_avail_dm_t")
  )

  # Year-aware polity grid respects validity intervals without cross-period fanout.
  grass_hist <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~grass_avail_dm_t,
    30.25, 50.25, 1970L, 1000,
    30.25, 50.25, 2000L, 800
  )
  cp_hist <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~cell_area_frac, ~start_year, ~end_year,
    30.25, 50.25, "F228-1945-1991", 1.0,             1945L,       1991L,
    30.25, 50.25, "RUS-1991-2014",  1.0,             1991L,       2014L
  )
  g_hist <- whep:::.grass_to_cells(grass_hist, cp_hist)
  expect_identical(nrow(g_hist), 2L)
  expect_identical(
    g_hist$territory[order(g_hist$year)],
    c("F228-1945-1991", "RUS-1991-2014")
  )
  expect_equal(sum(g_hist$grass_avail_dm_t), 1800, tolerance = 1e-12)

  # .heads_to_cell_shares runs natively on polity_code with parity against
  # Boundary-1 legacy area_code input.
  heads_pol <- tibble::tribble(
    ~year, ~species_group, ~polity_code,    ~lon,  ~lat,  ~heads,
    2000L, "cattle_dairy", "DEU-1990-2025", 10.25, 50.25, 70,
    2000L, "cattle_dairy", "DEU-1990-2025", 10.75, 50.25, 30,
    2000L, "cattle_dairy", "ESP-1800-2025", 10.25, 50.25, 50
  )
  heads_area <- heads_pol |>
    dplyr::mutate(area_code = c(79L, 79L, 203L)) |>
    dplyr::select(-"polity_code")

  cs_pol <- whep:::.heads_to_cell_shares(heads_pol)
  cs_area <- whep:::.heads_to_cell_shares(heads_area)
  expect_setequal(unique(cs_pol$territory), c("DEU-1990-2025", "ESP-1800-2025"))
  expect_equal(cs_pol, cs_area, tolerance = 1e-12)
  expect_null(attr(cs_pol, ".internal.selfref"))
})

test_that("local feed intake runs end-to-end natively on polity_code with parity", {
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e6
  )
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "DEU-1990-2025", 2591L,          1e5
  )
  heads_pol <- tibble::tribble(
    ~year, ~species_group, ~polity_code,    ~lon,  ~lat,  ~heads,
    2000L, "cattle_dairy", "DEU-1990-2025", 10.25, 50.25, 700,
    2000L, "cattle_dairy", "DEU-1990-2025", 10.75, 50.25, 300
  )
  grass <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~grass_avail_dm_t,
    10.25, 50.25, 2000L, 1e5,
    10.75, 50.25, 2000L, 1e12
  )
  cp_pol <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 50.25, "DEU-1990-2025", 1.0,
    10.75, 50.25, "DEU-1990-2025", 1.0
  )

  sp_pol <- list(
    cell_shares = whep:::.heads_to_cell_shares(heads_pol),
    grass_avail = whep:::.grass_to_cells(grass, cp_pol),
    grass_border_allowance = 0.1
  )
  prod_area <- dplyr::mutate(
    dplyr::select(prod_pol, -"polity_code"),
    area_code = 79L
  )
  cbs_area <- dplyr::mutate(
    dplyr::select(cbs_pol, -"polity_code"),
    area_code = 79L
  )
  sp_area <- list(
    cell_shares = dplyr::mutate(sp_pol$cell_shares, territory = "79"),
    grass_avail = dplyr::mutate(sp_pol$grass_avail, territory = "79"),
    grass_border_allowance = 0.1
  )

  eng_pol <- whep:::.run_redistribute_local(prod_pol, cbs_pol, "ipcc", sp_pol)
  eng_area <- whep:::.run_redistribute_local(
    prod_area,
    cbs_area,
    "ipcc",
    sp_area
  )
  out_pol <- whep:::.reshape_redistribute_intake(
    eng_pol$result,
    eng_pol$code_shares,
    local = TRUE
  )
  out_area <- whep:::.reshape_redistribute_intake(
    eng_area$result,
    eng_area$code_shares,
    local = TRUE
  )

  expect_true("polity_code" %in% names(out_pol))
  expect_false("area_code" %in% names(out_pol))
  expect_identical(unique(out_pol$polity_code), "DEU-1990-2025")
  expect_equal(
    dplyr::select(out_pol, -"polity_code"),
    dplyr::select(out_area, -"area_code"),
    tolerance = 1e-6
  )
})

test_that("multi-polity t_head yields match area_code without cross-polity fanout", {
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2010L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e5,
    2010L, "DEU-1990-2025", 961L,           NA_character_,   "961",           "heads",  2e5,
    2010L, "DEU-1990-2025", 2848L,          "960",           "882",           "t_head", 7.5,
    2010L, "DEU-1990-2025", 2731L,          "961",           "867",           "t_head", 0.34,
    2010L, "ESP-1800-2025", 960L,           NA_character_,   "960",           "heads",  8e4,
    2010L, "ESP-1800-2025", 961L,           NA_character_,   "961",           "heads",  1.5e5,
    2010L, "ESP-1800-2025", 2848L,          "960",           "882",           "t_head", 5.0,
    2010L, "ESP-1800-2025", 2731L,          "961",           "867",           "t_head", 0.25
  )
  prod_area <- prod_pol |>
    dplyr::mutate(
      area_code = dplyr::if_else(
        .data$polity_code == "DEU-1990-2025",
        79L,
        203L
      )
    ) |>
    dplyr::select(-"polity_code")

  ruminants <- c(960L, 961L, 946L, 976L, 1016L)
  e_pol <- whep:::.build_demand_energy(prod_pol, ruminants) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$live_anim_code)
  e_area <- whep:::.build_demand_energy(prod_area, ruminants) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$live_anim_code)

  expect_identical(nrow(e_pol), 4L)
  expect_false("area_code" %in% names(e_pol))
  expect_equal(e_pol, e_area, tolerance = 1e-10)
  expect_null(attr(e_pol, ".internal.selfref"))
})

test_that("reporting_polity_code promotion and mixed-key residue alignment work", {
  prod_rep <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025",        960L,           NA_character_,   "960",           "heads",  1e5
  )
  cbs_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    2010L, 203L,       2514L,          5e4,
    2010L, 203L,       2106L,          1e4
  )
  residues_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2010L, 203L,       2601L,               2106L,                  1000,   200
  )
  # Unmapped legacy area_code rows drop cleanly without many-to-one NA collision.
  kgdm_unmapped <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, 203L,       2106L,          0.2,
    2010L, 999991L,    2106L,          0.5,
    2010L, 999992L,    2106L,          0.5
  )
  kgdm_aligned <- whep:::.ensure_residue_kgdm_polity(kgdm_unmapped)
  expect_identical(nrow(kgdm_aligned), 1L)
  expect_identical(kgdm_aligned$polity_code, "ESP-1800-2025")
  expect_false("area_code" %in% names(kgdm_aligned))
  prod_area <- dplyr::mutate(
    dplyr::select(prod_rep, -"reporting_polity_code"),
    area_code = 203L
  )

  redist_pol <- whep:::.build_redistribute_intake(
    grain = "national",
    demand_tier = "ipcc",
    feed_mode = "historical",
    production = prod_rep,
    cbs = cbs_area,
    years = 2010L,
    residues = residues_area,
    format = "redistribute"
  )
  cbs_pol <- whep:::.build_redistribute_intake(
    grain = "national",
    demand_tier = "ipcc",
    feed_mode = "historical",
    production = prod_rep,
    cbs = cbs_area,
    years = 2010L,
    residues = residues_area,
    format = "cbs"
  )
  cbs_ref <- whep:::.build_redistribute_intake(
    grain = "national",
    demand_tier = "ipcc",
    feed_mode = "historical",
    production = prod_area,
    cbs = cbs_area,
    years = 2010L,
    residues = residues_area,
    format = "cbs"
  )

  expect_true("polity_code" %in% names(redist_pol))
  expect_false("area_code" %in% names(redist_pol))
  expect_identical(unique(redist_pol$polity_code), "ESP-1800-2025")
  expect_true("polity_code" %in% names(cbs_pol))
  expect_false("area_code" %in% names(cbs_pol))
  expect_equal(
    dplyr::select(cbs_pol, -"polity_code"),
    dplyr::select(cbs_ref, -"area_code"),
    tolerance = 1e-9
  )
})

test_that("GForce feed helpers run natively on polity_code with parity", {
  cw <- whep:::.livestock_crosswalk()
  codes_pol <- tibble::tibble(
    year = c(2010L, 2010L, 2010L),
    polity_code = c("DEU-1990-2025", "DEU-1990-2025", "ESP-1800-2025"),
    live_anim_code = c(961L, 946L, 960L),
    demand_dm_t = c(300, 100, 500),
    method_demand = c("ipcc_tier2_energy", "bouwman_fcr", "ipcc_tier2_energy")
  )
  codes_area <- codes_pol |>
    dplyr::mutate(area_code = c(79L, 79L, 203L)) |>
    dplyr::select(-"polity_code")

  agg_pol <- whep:::.aggregate_demand_to_category(codes_pol, cw)
  agg_area <- whep:::.aggregate_demand_to_category(codes_area, cw)
  expect_true("polity_code" %in% names(agg_pol))
  expect_false("area_code" %in% names(agg_pol))
  expect_null(attr(agg_pol, ".internal.selfref"))
  expect_identical(agg_pol, agg_area)

  sh_pol <- whep:::.demand_code_shares(codes_pol, cw)
  sh_area <- whep:::.demand_code_shares(codes_area, cw)
  expect_true("polity_code" %in% names(sh_pol))
  expect_false("area_code" %in% names(sh_pol))
  expect_null(attr(sh_pol, ".internal.selfref"))
  expect_identical(sh_pol, sh_area)

  res_pol <- tibble::tibble(
    year = c(2010L, 2010L, 2010L),
    polity_code = c("DEU-1990-2025", "DEU-1990-2025", "DEU-1990-2025"),
    sub_territory = c("c1", "c1", "c1"),
    live_anim_code = c(960L, 960L, 960L),
    item_cbs_code = c(NA_integer_, 2511L, 2511L),
    feed_group = c("substitute", "crop", "crop"),
    feed_type = c("residues", "crops", "crops"),
    intake_dm_t = c(5, 10, 20),
    intake = c(5, 11, 22),
    intake_dry_matter = c(5, 10, 20)
  )
  sum_pol <- whep:::.summarise_feed_intake(res_pol, local = TRUE)
  expect_true("polity_code" %in% names(sum_pol))
  expect_false("area_code" %in% names(sum_pol))
  expect_null(attr(sum_pol, ".internal.selfref"))
  expect_identical(sum_pol$item_cbs_code, c(2511L, NA_integer_))
  expect_equal(sum_pol$intake, c(33, 5))
})

test_that("legacy geo_key_col helpers are retired and outputs strip selfref", {
  ns <- asNamespace("whep")
  retired <- c(
    ".cells_to_polity_area",
    ".feed_region_fallbacks",
    ".feed_prepare_geo",
    ".feed_cast_geo",
    ".prepare_feed_geo",
    ".align_feed_polity",
    ".align_residue_kgdm_polity",
    ".cast_geo_key",
    ".empty_geo_vec"
  )
  expect_false(any(vapply(
    retired,
    exists,
    logical(1),
    envir = ns,
    inherits = FALSE
  )))

  expect_error(
    whep:::.feed_ensure_polity(tibble::tibble(year = 2000L, polity_code = 79L)),
    class = "whep_invalid_polity_key"
  )
  expect_error(
    whep:::.feed_ensure_polity(tibble::tibble(
      year = 2000L,
      polity_code = "  "
    )),
    class = "whep_invalid_polity_key"
  )

  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e5,
    2000L, "DEU-1990-2025", 2733L,          "1049",          "1035",          "tonnes", 5000
  )
  cbs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "DEU-1990-2025", 2514L,          1e5
  )
  codes <- whep:::.build_feed_demand_codes(prod_pol, "ipcc")
  cw <- whep:::.livestock_crosswalk()
  tot <- whep:::.aggregate_demand_to_category(codes, cw)
  mix <- whep:::.build_feed_mix(tot)
  avail <- whep:::.build_feed_avail_national(cbs_pol)
  avail_scav <- whep:::.add_scavenging_avail(avail, mix)
  eng <- whep:::.national_redistribute(prod_pol, cbs_pol, "ipcc")
  intake <- whep:::.reshape_redistribute_intake(eng$result, eng$code_shares)

  for (tbl in list(codes, tot, mix, avail, avail_scav, intake)) {
    expect_null(attr(tbl, ".internal.selfref"))
  }
})

test_that(".apply_residue_kgdm_fast preserves many-to-one, NA, and gap guards", {
  df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed, ~product_kgdm_kgfm,
    2010L, "ESP-1800-2025", 2105L,          100,   0.9,
    2010L, "ESP-1800-2025", 2106L,          200,   0.9,
    2010L, "ESP-1800-2025", 2514L,          300,   0.86,
    2010L, NA_character_,   2105L,           50,   0.9
  )
  kgdm <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, "ESP-1800-2025", 2105L,          0.77,
    2010L, NA_character_,   2105L,          0.11
  )
  expect_warning(
    out <- whep:::.apply_residue_kgdm_fast(df, kgdm, mass_col = "feed"),
    "2 residue feed rows"
  )
  expect_equal(out$product_kgdm_kgfm, c(0.77, 0.9, 0.86, 0.9))

  dup_kgdm <- dplyr::bind_rows(kgdm[1L, ], kgdm[1L, ])
  expect_error(
    whep:::.apply_residue_kgdm_fast(df, dup_kgdm),
    class = "dplyr_error_join_relationship_many_to_one"
  )
})

test_that(".grass_to_cells resolves yearless area_code cell_polity by grass year (#1811)", {
  # Exact column contract of build_cell_polity(area_key = "polity_area", year = ):
  # area_code + polity_frac + cell_area_frac, with no polity_code and no year.
  grass <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~grass_avail_dm_t,
    10.25, 50.25, 2010L, 1000,
    10.75, 50.25, 2010L, 500
  )
  cp_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac, ~cell_area_ha, ~cell_area_frac,
    10.25, 50.25, 79L,        0.6,          1000,          0.6,
    10.25, 50.25, 203L,       0.4,          1000,          0.4,
    10.75, 50.25, 79L,        1.0,          1000,          1.0
  )
  out <- whep:::.grass_to_cells(grass, cp_area)
  expect_setequal(
    unique(out$territory),
    c("DEU-1990-2025", "ESP-1800-2025")
  )
  expect_equal(
    out$grass_avail_dm_t[out$territory == "ESP-1800-2025"],
    400,
    tolerance = 1e-12
  )
  expect_equal(sum(out$grass_avail_dm_t), 1500, tolerance = 1e-12)

  # Historical union code (USSR = 228) resolves at grass year without a year col.
  grass_1961 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~grass_avail_dm_t,
    30.25, 55.25, 1961L, 800
  )
  cp_ussr <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac, ~cell_area_ha, ~cell_area_frac,
    30.25, 55.25, 228L,       1.0,          1000,          1.0
  )
  out_1961 <- whep:::.grass_to_cells(grass_1961, cp_ussr)
  expect_identical(out_1961$territory, "F228-1945-1991")
  expect_equal(out_1961$grass_avail_dm_t, 800, tolerance = 1e-12)

  # Multi-year grass resolves each year's polity epoch without cross-year fanout.
  grass_span <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~grass_avail_dm_t,
    10.75, 50.25, 1970L, 600,
    10.75, 50.25, 2010L, 400
  )
  out_span <- whep:::.grass_to_cells(grass_span, cp_area[3L, ])
  expect_identical(
    out_span$territory[order(out_span$year)],
    c("DEU-1949-1990", "DEU-1990-2025")
  )
  expect_equal(sum(out_span$grass_avail_dm_t), 1000, tolerance = 1e-12)

  # Empty grass returns typed empty tibble cleanly.
  empty <- whep:::.grass_to_cells(grass[0L, ], cp_area)
  expect_identical(nrow(empty), 0L)
  expect_identical(
    names(empty),
    c("year", "territory", "sub_territory", "grass_avail_dm_t")
  )

  # Missing polity share on yearless area_code support is still refused.
  expect_error(
    whep:::.grass_to_cells(
      grass,
      dplyr::select(cp_area, "lon", "lat", "area_code")
    ),
    "polity share"
  )
})

test_that("vectorized border grazing conserves donor/receiver flows and respects cell caps", {
  # Two surplus neighbours (0.25_0.25 and 1.25_0.25) both feed deficit cell
  # 0.75_0.25 whose deficit (15) is smaller than total offered (0.5 * 50 + 0.5 * 50 = 50).
  # Inflows must scale down to 15 and sum(donated) must equal sum(received).
  result <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2010L, "ESP-1800-2025", "0.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       50,           50,           1.0,             "6_grassland_unlimited", NA_integer_,     "0.25_0.25",         TRUE,
    2010L, "ESP-1800-2025", "1.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       50,           50,           1.0,             "6_grassland_unlimited", NA_integer_,     "1.25_0.25",         TRUE,
    2010L, "ESP-1800-2025", "0.75_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       20,           10,           0.5,             "6_grassland_unlimited", NA_integer_,     "0.75_0.25",         TRUE,
    2010L, "ESP-1800-2025", "0.75_0.25",    "Sheep",             NA_integer_,    "grass",     "grass",       10,            5,           0.5,             "6_grassland_unlimited", NA_integer_,     "0.75_0.25",         TRUE
  )
  ga <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2010L, "ESP-1800-2025", "0.25_0.25",    100,
    2010L, "ESP-1800-2025", "1.25_0.25",    100,
    2010L, "ESP-1800-2025", "0.75_0.25",     15
  )
  out <- whep:::.apply_grass_border_grazing(
    result,
    ga,
    allowance = 0.5,
    return_donated = TRUE
  )
  border <- out$result[out$result$hierarchy_level == "8_grass_border_grazing", ]
  expect_equal(sum(border$intake_dm_t), 15, tolerance = 1e-12)
  expect_equal(sum(out$donated$donated), 15, tolerance = 1e-12)
  expect_equal(
    border$intake_dm_t[border$livestock_category == "Cattle_meat"],
    10,
    tolerance = 1e-12
  )
  expect_equal(
    border$intake_dm_t[border$livestock_category == "Sheep"],
    5,
    tolerance = 1e-12
  )
  expect_null(attr(out$result, ".internal.selfref"))
})

test_that("fused .reshape_redistribute_intake and Bouwman shares preserve parity and provenance", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }

  # Bouwman shares preserve source_dm_share across carry-back, anchor, and interp.
  sh <- whep:::.bouwman_feedtype_shares(
    whep::conv_bouwman,
    c(1950L, 1970L, 1982L, 2030L, 2040L)
  )
  expect_true("source_dm_share" %in% names(sh))
  expect_identical(
    unique(sh$source_dm_share[sh$year == 1950L]),
    "First value carried backwards"
  )
  expect_identical(unique(sh$source_dm_share[sh$year == 1970L]), "Original")
  expect_identical(
    unique(sh$source_dm_share[sh$year == 1982L]),
    "Linear interpolation"
  )
  expect_identical(
    unique(sh$source_dm_share[sh$year == 2040L]),
    "Last value carried forward"
  )

  # Fused reshape: multi-level grass (sink + border) + substitute + residue_kgdm
  # + multi-animal split (Cattle_meat -> 961 & 946) + restricted provenance.
  res_tbl <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group,  ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,            ~requested_item, ~source_compartment, ~fixed_demand,
    2010L, "ESP-1800-2025", "0.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",      "grass",       100,          40,           0.4,             "6_grassland_unlimited",     NA_integer_,     "0.25_0.25",         TRUE,
    2010L, "ESP-1800-2025", "0.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",      "grass",       0,            10,           NA_real_,        "8_grass_border_grazing",    NA_integer_,     "0.25_0.25",         TRUE,
    2010L, "ESP-1800-2025", "0.25_0.25",    "Cattle_meat",       NA_integer_,    "substitute", "substitute",  0,            18,           NA_real_,        "7_grass_deficit_substitute",NA_integer_,     "0.25_0.25",         TRUE,
    2010L, "ESP-1800-2025", "0.25_0.25",    "Cattle_meat",       2105L,          "Straw",      "residues",    50,           40,           0.8,             "3_feed_quality_sub",        NA_integer_,     NA_character_,       FALSE
  )
  cs_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~livestock_category, ~live_anim_code, ~code_share,
    2010L, "ESP-1800-2025", "Cattle_meat",       961L,            0.75,
    2010L, "ESP-1800-2025", "Cattle_meat",       946L,            0.25
  )
  res_kgdm <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~residue_kgdm_kgfm,
    2010L, "ESP-1800-2025", 2105L,          0.80
  )
  out_loc <- whep:::.reshape_redistribute_intake(
    mark_res(res_tbl),
    cs_tbl,
    data = whep:::.reshape_data(res_kgdm),
    local = TRUE
  )
  expect_s3_class(out_loc, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(out_loc), "restricted")
  expect_null(attr(out_loc, ".internal.selfref"))
  # Total DM conserved across reverse split (40 + 10 + 18 + 40 = 108).
  expect_equal(sum(out_loc$intake_dry_matter), 108, tolerance = 1e-12)
  # Residue fresh matter uses per-country 0.80 density -> 40 / 0.80 = 50 total.
  straw_fm <- sum(out_loc$intake[out_loc$item_cbs_code %in% 2105L])
  expect_equal(straw_fm, 50, tolerance = 1e-12)
  # Substitute fresh matter uses 0.9 density -> 18 / 0.9 = 20 total.
  sub_fm <- sum(out_loc$intake[is.na(out_loc$item_cbs_code)])
  expect_equal(sub_fm, 20, tolerance = 1e-12)

  # .distribute_demand_to_cells and .grass_to_cells also carry restricted access.
  fd_nat <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "ESP-1800-2025", NA_character_,  "Cattle_meat",       NA_integer_,    NA_character_, "grass",     100,          TRUE
  )
  cell_sh <- tibble::tribble(
    ~year, ~territory,      ~livestock_category, ~sub_territory, ~cell_share,
    2010L, "ESP-1800-2025", "Cattle_meat",       "0.25_0.25",    0.6,
    2010L, "ESP-1800-2025", "Cattle_meat",       "0.75_0.25",    0.4
  )
  out_dist <- whep:::.distribute_demand_to_cells(mark_res(fd_nat), cell_sh)
  expect_s3_class(out_dist, "whep_restricted_tbl")
  expect_equal(sum(out_dist$demand_dm_t), 100, tolerance = 1e-12)

  grass_in <- tibble::tribble(
    ~lon, ~lat, ~year, ~grass_avail_dm_t,
    0.25, 0.25, 2010L, 200
  )
  cp_in <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~cell_area_frac,
    0.25, 0.25, "ESP-1800-2025", 1.0
  )
  out_gc <- whep:::.grass_to_cells(mark_res(grass_in), cp_in)
  expect_s3_class(out_gc, "whep_restricted_tbl")
  expect_equal(out_gc$grass_avail_dm_t, 200, tolerance = 1e-12)
})

# Offline invariants and edge cases -------------------------------------------

test_that("build_feed_intake_local example and argument guards work offline", {
  ex_red <- whep::build_feed_intake_local(
    example = TRUE,
    format = "redistribute"
  )
  expect_s3_class(ex_red, "tbl_df")
  expect_gt(nrow(ex_red), 0L)
  expect_true(all(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "territory",
      "sub_territory",
      "livestock_category",
      "demand_dm_t",
      "intake_dm_t",
      "hierarchy_level",
      "method_grass_shortage"
    ) %in%
      names(ex_red)
  ))
  expect_true(all(ex_red$demand_dm_t >= 0))
  expect_true(all(ex_red$intake_dm_t >= 0))

  # Invalid enum selectors abort cleanly.
  expect_error(
    whep::build_feed_intake_local(demand_tier = "bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_feed_intake_local(feed_mode = "bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_feed_intake_local(feed_eligibility = "bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_feed_intake_local(feed_loss = "bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_feed_intake_local(grass_shortage = "bogus"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_feed_intake_local(format = "bogus"),
    class = "rlang_error"
  )

  # build_feed_demand enum selectors abort cleanly.
  expect_error(
    whep::build_feed_demand(demand_tier = "bogus"),
    class = "rlang_error"
  )
  expect_error(whep::build_feed_demand(by = "bogus"), class = "rlang_error")
  expect_error(
    whep::build_feed_demand(region_fallback = "bogus"),
    class = "rlang_error"
  )
})

test_that("build_feed_demand conserves DM across by modes, tiers, and provenance offline", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e5,
    2000L, "DEU-1990-2025", 1096L,          NA_character_,   "1096",          "heads",  5e4,
    2000L, "DEU-1990-2025", 2733L,          "1049",          "1035",          "tonnes", 4000,
    2000L, "ROW-1850-2025", 960L,           NA_character_,   "960",           "heads",  2e4
  )

  testthat::local_mocked_bindings(
    get_primary_production = function(...) mark_res(prod_pol)
  )

  d_cat <- whep::build_feed_demand(
    demand_tier = "ipcc",
    by = "category",
    region_fallback = "member_mix"
  )
  d_ft <- whep::build_feed_demand(
    demand_tier = "ipcc",
    by = "feed_type",
    region_fallback = "member_mix"
  )
  expect_identical(whep::whep_data_access(d_cat), "restricted")
  expect_identical(whep::whep_data_access(d_ft), "restricted")
  expect_null(attr(d_cat, ".internal.selfref"))
  expect_null(attr(d_ft, ".internal.selfref"))
  expect_true(all(d_cat$demand_dm_t > 0))
  expect_true(all(d_ft$demand_dm_t > 0))

  # Feed-type split conserves every (year, polity_code, livestock_category) total.
  ft_sum <- d_ft |>
    dplyr::summarise(
      ft_dm = sum(.data$demand_dm_t),
      .by = c("year", "territory", "livestock_category")
    ) |>
    dplyr::arrange(.data$year, .data$territory, .data$livestock_category)
  cat_ord <- d_cat |>
    dplyr::arrange(.data$year, .data$polity_code, .data$livestock_category)
  expect_equal(ft_sum$ft_dm, cat_ord$demand_dm_t, tolerance = 1e-6)

  # region_fallback = "none" warns and drops ROW-1850-2025 while preserving DEU.
  expect_warning(
    d_none <- whep::build_feed_demand(
      demand_tier = "ipcc",
      by = "feed_type",
      region_fallback = "none"
    ),
    "dropped from the mix"
  )
  expect_false("ROW-1850-2025" %in% d_none$territory)
  expect_true("DEU-1990-2025" %in% d_none$territory)

  # FCR tier tags pigs as bouwman_fcr and horses as krausmann_per_head.
  d_fcr <- whep::build_feed_demand(demand_tier = "fcr", by = "category")
  expect_true(all(
    d_fcr$method_demand[d_fcr$livestock_category == "Horses"] ==
      "krausmann_per_head"
  ))
  expect_true(all(
    d_fcr$method_demand[d_fcr$livestock_category == "Pigs"] == "bouwman_fcr"
  ))
})

test_that("Engine 1 demand scales linearly with heads and product output", {
  prod1 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e5,
    2000L, "DEU-1990-2025", 1096L,          NA_character_,   "1096",          "heads",  2e4,
    2000L, "DEU-1990-2025", 2733L,          "1049",          "1035",          "tonnes", 3000
  )
  prod2 <- dplyr::mutate(prod1, value = .data$value * 2.5)

  d1 <- whep:::.build_feed_demand_total(prod1, "ipcc") |>
    dplyr::arrange(.data$livestock_category)
  d2 <- whep:::.build_feed_demand_total(prod2, "ipcc") |>
    dplyr::arrange(.data$livestock_category)

  expect_identical(d1$livestock_category, d2$livestock_category)
  expect_identical(d1$method_demand, d2$method_demand)
  expect_true(all(d1$demand_dm_t > 0))
  expect_equal(d2$demand_dm_t, d1$demand_dm_t * 2.5, tolerance = 1e-9)

  # Method labels reflect the 3-method hybrid under ipcc.
  expect_identical(
    d1$method_demand[d1$livestock_category == "Cattle_milk"],
    "ipcc_tier2_energy"
  )
  expect_identical(
    d1$method_demand[d1$livestock_category == "Horses"],
    "krausmann_per_head"
  )
  expect_identical(
    d1$method_demand[d1$livestock_category == "Pigs"],
    "bouwman_fcr"
  )
})

test_that("national redistribution obeys capacity, demand ceiling, mode monotonicity, and determinism", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,    ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e5,
    2000L, "DEU-1990-2025", 2733L,          "1049",          "1035",          "tonnes", 2000,
    2001L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads",  1e5
  )
  # Large maize feed supply creates surplus above demand so scenario > historical.
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "DEU-1990-2025", 2514L,          2e6,
    2000L, "DEU-1990-2025", 2105L,          5e4,
    2001L, "DEU-1990-2025", 2514L,          1e5
  )
  res_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2000L, "DEU-1990-2025", 2511L,               2105L,                  1000,   850
  )

  out_hist <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = prod,
    cbs = cbs,
    years = 2000L,
    residues = res_tbl,
    format = "redistribute"
  )
  out_scen <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "scenario",
    production = prod,
    cbs = cbs,
    years = 2000L,
    residues = res_tbl,
    format = "redistribute"
  )

  # Years filter strictly restricts output to 2000L.
  expect_identical(unique(out_hist$year), 2000L)
  expect_identical(unique(out_scen$year), 2000L)

  # Non-negativity everywhere.
  expect_true(all(out_hist$demand_dm_t >= 0))
  expect_true(all(out_hist$intake_dm_t >= 0))
  expect_true(all(out_scen$intake_dm_t >= 0))

  # Capacity constraint: every CBS item's total intake <= available DM.
  avail_2000 <- whep:::.build_feed_avail_national(
    cbs[cbs$year == 2000L, ],
    residue_kgdm = whep:::.residue_feed_kgdm(res_tbl)
  )
  for (tbl in list(out_hist, out_scen)) {
    by_item <- tbl |>
      dplyr::filter(
        !is.na(.data$item_cbs_code),
        .data$item_cbs_code != 3500L
      ) |>
      dplyr::summarise(
        intake = sum(.data$intake_dm_t),
        .by = "item_cbs_code"
      ) |>
      dplyr::left_join(
        dplyr::select(avail_2000, "item_cbs_code", "avail_dm_t"),
        by = "item_cbs_code"
      )
    expect_true(all(by_item$intake <= by_item$avail_dm_t + 1e-6))
  }

  # Historical mode never overfeeds beyond demand; scenario distributes surplus.
  hist_ng <- out_hist[
    !is.na(out_hist$item_cbs_code) & out_hist$item_cbs_code != 3500L,
  ]
  scen_ng <- out_scen[
    !is.na(out_scen$item_cbs_code) & out_scen$item_cbs_code != 3500L,
  ]
  expect_gt(sum(scen_ng$intake_dm_t), sum(hist_ng$intake_dm_t))

  # Row-order invariance & data.table non-mutation.
  prod_shuf <- prod[c(3L, 2L, 1L), ]
  cbs_shuf <- cbs[c(3L, 1L, 2L), ]
  out_shuf <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = prod_shuf,
    cbs = cbs_shuf,
    years = 2000L,
    residues = res_tbl,
    format = "cbs"
  )
  out_cbs <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = prod,
    cbs = cbs,
    years = 2000L,
    residues = res_tbl,
    format = "cbs"
  )
  expect_equal(out_shuf, out_cbs, tolerance = 1e-9)

  prod_dt <- data.table::as.data.table(prod[prod$year == 2000L, ])
  cbs_dt <- data.table::as.data.table(cbs[cbs$year == 2000L, ])
  p_snap <- data.table::copy(prod_dt)
  c_snap <- data.table::copy(cbs_dt)
  eng_dt <- whep:::.national_redistribute(prod_dt, cbs_dt, "ipcc")
  expect_identical(prod_dt, p_snap)
  expect_identical(cbs_dt, c_snap)
  expect_null(attr(eng_dt$result, ".internal.selfref"))
  expect_null(attr(eng_dt$code_shares, ".internal.selfref"))

  # Restricted provenance carries through non-empty national builds in both formats.
  r_red <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = mark_res(prod),
    cbs = cbs,
    years = 2000L,
    residues = res_tbl,
    format = "redistribute"
  )
  r_cbs <- whep:::.build_redistribute_intake(
    "national",
    "ipcc",
    "historical",
    production = prod,
    cbs = mark_res(cbs),
    years = 2000L,
    residues = res_tbl,
    format = "cbs"
  )
  expect_identical(whep::whep_data_access(r_red), "restricted")
  expect_identical(whep::whep_data_access(r_cbs), "restricted")
})

test_that("local redistribution enforces grass_shortage conservation and monotonicity", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,   ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads", 1e5,
    2000L, "ESP-1800-2025", 960L,           NA_character_,   "960",           "heads", 1e5
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "DEU-1990-2025", 2591L,          1e4,
    2000L, "ESP-1800-2025", 2591L,          1e4
  )
  # DEU has two non-adjacent cells (deficit cell + spare donor cell, total 60k < demand).
  # ESP has huge spare grass; polity_room must NEVER cross borders from ESP into DEU.
  sp <- list(
    cell_shares = tibble::tribble(
      ~year, ~territory,      ~livestock_category, ~sub_territory, ~cell_share,
      2000L, "DEU-1990-2025", "Cattle_milk",       "10.25_50.25",  0.8,
      2000L, "DEU-1990-2025", "Cattle_milk",       "12.25_50.25",  0.2,
      2000L, "ESP-1800-2025", "Cattle_milk",       "-3.25_40.25",  1.0
    ),
    grass_avail = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
      2000L, "DEU-1990-2025", "10.25_50.25",  1e4,
      2000L, "DEU-1990-2025", "12.25_50.25",  5e4,
      2000L, "ESP-1800-2025", "-3.25_40.25",  1e9
    ),
    grass_border_allowance = 0.1
  )

  run_gs <- function(mode) {
    whep:::.run_redistribute_local(
      mark_res(prod),
      cbs,
      "ipcc",
      sp,
      run = list(
        distribute_surplus = FALSE,
        feed_eligibility = "feed_table",
        grass_shortage = mode
      )
    )$result
  }
  r_drop <- run_gs("drop")
  r_room <- run_gs("polity_room")
  r_both <- run_gs("polity_room_and_beyond")

  expect_identical(unique(r_drop$method_grass_shortage), "drop")
  expect_identical(unique(r_room$method_grass_shortage), "polity_room")
  expect_identical(
    unique(r_both$method_grass_shortage),
    "polity_room_and_beyond"
  )
  expect_identical(whep::whep_data_access(r_drop), "restricted")
  expect_identical(whep::whep_data_access(r_room), "restricted")
  expect_identical(whep::whep_data_access(r_both), "restricted")

  deu_grass <- function(df) {
    g <- df[df$territory == "DEU-1990-2025" & df$feed_quality == "grass", ]
    list(
      intake = sum(g$intake_dm_t),
      demand = sum(g$demand_dm_t),
      within = sum(g$intake_dm_t[
        g$hierarchy_level != "10_grass_beyond_estimate"
      ]),
      levels = unique(g$hierarchy_level)
    )
  }
  g_drop <- deu_grass(r_drop)
  g_room <- deu_grass(r_room)
  g_both <- deu_grass(r_both)

  # Monotonicity across shortage policies.
  expect_lt(g_drop$intake, g_room$intake)
  expect_lt(g_room$intake, g_both$intake)

  # Strict polity grass ceiling conservation (never borrows ESP's 1e9 spare).
  deu_cap <- 6e4
  expect_lte(g_drop$intake, deu_cap + 1e-6)
  expect_equal(g_room$intake, deu_cap, tolerance = 1e-6)
  expect_equal(g_both$within, deu_cap, tolerance = 1e-6)
  expect_equal(g_both$intake, g_both$demand, tolerance = 1e-6)
  expect_true("9_grass_polity_room" %in% g_room$levels)
  expect_true(all(
    c("9_grass_polity_room", "10_grass_beyond_estimate") %in% g_both$levels
  ))

  # Invalid grass_shortage aborts cleanly.
  expect_error(run_gs("invalid_policy"), class = "rlang_error")
})

test_that("build_feed_intake_local runs offline in-memory and restartably to parquet", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  prod <- mark_res(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,   ~value,
    2000L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads", 1e5,
    2001L, "DEU-1990-2025", 960L,           NA_character_,   "960",           "heads", 1e5
  ))
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "DEU-1990-2025", 2591L,          1e4,
    2001L, "DEU-1990-2025", 2591L,          1e4
  )
  empty_res <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code_crop = integer(),
    item_cbs_code_residue = integer(),
    value = numeric(),
    value_dm = numeric()
  )
  tracker <- new.env(parent = emptyenv())
  tracker$spatial_calls <- 0L

  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod,
    get_wide_cbs = function(...) cbs,
    get_primary_residues = function(...) empty_res,
    .local_spatial_inputs = function(years, paths, country_grid = NULL) {
      tracker$spatial_calls <- tracker$spatial_calls + 1L
      yr <- as.integer(years[1L])
      list(
        cell_shares = tibble::tibble(
          year = yr,
          territory = "DEU-1990-2025",
          livestock_category = "Cattle_milk",
          sub_territory = "10.25_50.25",
          cell_share = 1.0
        ),
        grass_avail = tibble::tibble(
          year = yr,
          territory = "DEU-1990-2025",
          sub_territory = "10.25_50.25",
          grass_avail_dm_t = 1e4
        )
      )
    }
  )

  # In-memory builds in both cbs and redistribute formats preserve provenance & stamps.
  out_cbs <- whep::build_feed_intake_local(
    years = 2000L,
    grass_shortage = "polity_room_and_beyond",
    format = "cbs"
  )
  out_red <- whep::build_feed_intake_local(
    years = 2000L,
    grass_shortage = "polity_room_and_beyond",
    format = "redistribute"
  )
  expect_identical(
    unique(out_cbs$method_grass_shortage),
    "polity_room_and_beyond"
  )
  expect_identical(
    unique(out_red$method_grass_shortage),
    "polity_room_and_beyond"
  )
  expect_identical(whep::whep_data_access(out_cbs), "restricted")
  expect_identical(whep::whep_data_access(out_red), "restricted")
  expect_equal(
    sum(out_cbs$intake_dry_matter),
    sum(out_red$intake_dm_t),
    tolerance = 1e-6
  )

  # Disk-backed restartable build creates out_dir, skips existing, and honors overwrite.
  out_dir <- file.path(withr::local_tempdir(), "nested_local")
  tracker$spatial_calls <- 0L
  files1 <- suppressMessages(
    whep::build_feed_intake_local(
      years = c(2000L, 2001L),
      out_dir = out_dir,
      overwrite = FALSE
    )
  )
  expect_identical(length(files1), 2L)
  expect_true(all(file.exists(files1)))
  expect_identical(tracker$spatial_calls, 2L)
  pq_2000 <- nanoparquet::read_parquet(files1[1L])
  expect_gt(nrow(pq_2000), 0L)
  expect_identical(unique(pq_2000$year), 2000L)

  # Re-run with overwrite = FALSE skips both years (0 additional spatial calls).
  files2 <- suppressMessages(
    whep::build_feed_intake_local(
      years = c(2000L, 2001L),
      out_dir = out_dir,
      overwrite = FALSE
    )
  )
  expect_identical(files2, files1)
  expect_identical(tracker$spatial_calls, 2L)

  # Re-run with overwrite = TRUE rebuilds both years.
  suppressMessages(
    whep::build_feed_intake_local(
      years = c(2000L, 2001L),
      out_dir = out_dir,
      overwrite = TRUE
    )
  )
  expect_identical(tracker$spatial_calls, 4L)
})

test_that(".bind_local_years warns when binding more than 5 years in memory", {
  testthat::local_mocked_bindings(
    .local_year_intake = function(yr, ctx) tibble::tibble(year = yr)
  )
  expect_warning(
    out <- whep:::.bind_local_years(2000:2005, list()),
    "Binding 6 years of local intake in memory"
  )
  expect_identical(out$year, 2000:2005)
})

test_that("border grazing obeys diagonal neighbour, distance-2 isolation, proportional split, and empty/0-allowance invariants", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  # Donor (10.25, 50.25) has surplus 100.
  # Diagonal neighbour (10.75, 50.75) has deficit 60; cardinal neighbour (10.75, 50.25)
  # has deficit 20; distant cell (11.25, 50.25, 2 cells away) has deficit 100.
  res <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2010L, "ESP-1800-2025", "10.25_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       50,           50,           1.0,             "6_grassland_unlimited", NA_integer_,     "10.25_50.25",       TRUE,
    2010L, "ESP-1800-2025", "10.75_50.75",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          40,           0.4,             "6_grassland_unlimited", NA_integer_,     "10.75_50.75",       TRUE,
    2010L, "ESP-1800-2025", "10.75_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       40,           20,           0.5,             "6_grassland_unlimited", NA_integer_,     "10.75_50.25",       TRUE,
    2010L, "ESP-1800-2025", "11.25_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       120,          20,           20 / 120,        "6_grassland_unlimited", NA_integer_,     "11.25_50.25",       TRUE
  )
  # Duplicate grass_availability rows for donor (80 + 70 = 150 -> surplus 100).
  ga <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2010L, "ESP-1800-2025", "10.25_50.25",  80,
    2010L, "ESP-1800-2025", "10.25_50.25",  70,
    2010L, "ESP-1800-2025", "10.75_50.75",  40,
    2010L, "ESP-1800-2025", "10.75_50.25",  20,
    2010L, "ESP-1800-2025", "11.25_50.25",  20
  )

  # Allowance 0.2 offers 20 t, split 60:20 (75%/25% -> 15 t diagonal, 5 t cardinal);
  # distance-2 cell receives 0. Exact conservation: sum(donated) == sum(received).
  out <- whep:::.apply_grass_border_grazing(
    res,
    mark_res(ga),
    allowance = 0.2,
    return_donated = TRUE
  )
  border <- out$result[out$result$hierarchy_level == "8_grass_border_grazing", ]
  expect_identical(whep::whep_data_access(out$result), "restricted")
  expect_equal(sum(border$intake_dm_t), 20, tolerance = 1e-12)
  expect_equal(sum(out$donated$donated), 20, tolerance = 1e-12)
  expect_equal(
    border$intake_dm_t[border$sub_territory == "10.75_50.75"],
    15,
    tolerance = 1e-12
  )
  expect_equal(
    border$intake_dm_t[border$sub_territory == "10.75_50.25"],
    5,
    tolerance = 1e-12
  )
  expect_false("11.25_50.25" %in% border$sub_territory)

  # Zero allowance emits zero border rows and zero donated rows.
  out0 <- whep:::.apply_grass_border_grazing(
    res,
    ga,
    allowance = 0,
    return_donated = TRUE
  )
  expect_identical(nrow(out0$result), nrow(res))
  expect_identical(nrow(out0$donated), 0L)

  # Empty result and non-grass-only result return unchanged and carry access.
  out_e <- whep:::.apply_grass_border_grazing(
    res[0L, ],
    mark_res(ga),
    allowance = 0.1
  )
  expect_identical(nrow(out_e), 0L)
  expect_identical(whep::whep_data_access(out_e), "restricted")

  non_grass <- dplyr::mutate(
    res[1L, ],
    item_cbs_code = 2514L,
    feed_quality = "high_quality",
    hierarchy_level = "1_exact_item"
  )
  out_ng <- whep:::.apply_grass_border_grazing(
    non_grass,
    mark_res(ga),
    allowance = 0.1
  )
  expect_identical(nrow(out_ng), 1L)
  expect_identical(whep::whep_data_access(out_ng), "restricted")
})

test_that("energy, availability, spatial bridge, and reshape edge cases stay sound", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }

  # .energy_to_dm: 0-row, unknown diet_quality warning, and zero-head NA GE no-warning.
  e0 <- whep:::.energy_to_dm(tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    cohort_heads = numeric(),
    gross_energy = numeric(),
    diet_quality = character()
  ))
  expect_identical(nrow(e0), 0L)

  e_bad_dq <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    item_cbs_code = 976L,
    cohort_heads = 100,
    gross_energy = 20,
    diet_quality = "UnknownDiet"
  )
  expect_warning(
    out_bad_dq <- whep:::.energy_to_dm(e_bad_dq),
    "undefined dry-matter demand"
  )
  expect_equal(out_bad_dq$demand_dm_t, 0)

  e_zero_hd <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    item_cbs_code = 976L,
    cohort_heads = 0,
    gross_energy = NA_real_,
    diet_quality = "Medium"
  )
  expect_no_warning(out_zh <- whep:::.energy_to_dm(e_zero_hd))
  expect_equal(out_zh$demand_dm_t, 0)

  # .bouwman_feedtype_shares: empty years/table, duplicate/unsorted years, provenance.
  sh_empty <- whep:::.bouwman_feedtype_shares(
    mark_res(whep::conv_bouwman),
    integer(0)
  )
  expect_identical(nrow(sh_empty), 0L)
  expect_identical(whep::whep_data_access(sh_empty), "restricted")

  sh_dup <- whep:::.bouwman_feedtype_shares(
    whep::conv_bouwman,
    c(2000L, 1970L, 2000L)
  )
  expect_identical(sort(unique(sh_dup$year)), c(1970L, 2000L))

  # .build_feed_mix warns on unknown livestock_category and falls back to grazer mix.
  region <- whep:::.feed_region_lookup()
  b_regs <- unique(whep::conv_bouwman$region_bouwman)
  pol <- region$polity_code[region$region_bouwman %in% b_regs][1L]
  unk_dem <- tibble::tibble(
    year = 1970L,
    polity_code = pol,
    livestock_category = "Alpacas",
    demand_dm_t = 400,
    method_demand = "krausmann_per_head"
  )
  expect_warning(
    unk_mix <- whep:::.build_feed_mix(unk_dem),
    "not in the crosswalk"
  )
  expect_equal(sum(unk_mix$demand_dm_t), 400, tolerance = 1e-6)

  # .build_feed_avail_national filters 0, negative, NA, NaN cleanly and preserves data.table.
  cbs_edge <- data.table::data.table(
    year = rep(2000L, 5L),
    polity_code = rep("ESP-1800-2025", 5L),
    item_cbs_code = c(2514L, 2591L, 2105L, 2000L, 2001L),
    feed = c(0, -100, NA_real_, NaN, 1000)
  )
  cbs_snap <- data.table::copy(cbs_edge)
  avail_edge <- whep:::.build_feed_avail_national(cbs_edge)
  expect_identical(cbs_edge, cbs_snap)
  expect_identical(avail_edge$item_cbs_code, 2001L)
  expect_gt(avail_edge$avail_dm_t, 0)
  expect_null(attr(avail_edge, ".internal.selfref"))

  # .grass_to_cells: coordinate rounding, uncovered validity-interval years, and data.table.
  g_dt <- data.table::data.table(
    lon = c(10.250001, 10.25),
    lat = c(50.250002, 50.25),
    year = c(1950L, 2010L),
    grass_avail_dm_t = c(1000, 500)
  )
  cp_dt <- data.table::data.table(
    lon = 10.25,
    lat = 50.25,
    area_code = 79L,
    cell_area_frac = 1.0,
    start_year = 1990L,
    end_year = 2025L
  )
  g_snap <- data.table::copy(g_dt)
  cp_snap <- data.table::copy(cp_dt)
  g_out <- whep:::.grass_to_cells(g_dt, cp_dt)
  expect_identical(g_dt, g_snap)
  expect_identical(cp_dt, cp_snap)
  expect_identical(nrow(g_out), 1L)
  expect_identical(g_out$territory, "DEU-1990-2025")
  expect_equal(g_out$grass_avail_dm_t, 500, tolerance = 1e-12)
  expect_null(attr(g_out, ".internal.selfref"))

  # .heads_to_cell_shares: zero/NA/negative heads -> equal split; unknown species -> 0 rows.
  h_edge <- data.table::data.table(
    year = c(2000L, 2000L, 2000L),
    species_group = c("cattle_dairy", "cattle_dairy", "cattle_dairy"),
    polity_code = rep("DEU-1990-2025", 3L),
    lon = c(10.25, 10.75, 11.25),
    lat = c(50.25, 50.25, 50.25),
    heads = c(0, NA_real_, -5)
  )
  h_snap <- data.table::copy(h_edge)
  cs_eq <- whep:::.heads_to_cell_shares(h_edge)
  expect_identical(h_edge, h_snap)
  expect_equal(cs_eq$cell_share, rep(1 / 3, 3L), tolerance = 1e-12)
  expect_equal(sum(cs_eq$cell_share), 1, tolerance = 1e-12)
  expect_null(attr(cs_eq, ".internal.selfref"))

  h_unk <- dplyr::mutate(
    tibble::as_tibble(h_edge[1L, ]),
    species_group = "alpacas"
  )
  expect_identical(nrow(whep:::.heads_to_cell_shares(h_unk)), 0L)

  # .distribute_demand_to_cells: 0-row demand, 0-row shares, and all-zero shares.
  fd_one <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~fixed_demand,
    2010L, "ESP-1800-2025", NA_character_,  "Cattle_meat",       NA_integer_,    NA_character_, "grass",     100,          TRUE
  )
  cs_zero <- tibble::tribble(
    ~year, ~territory,      ~livestock_category, ~sub_territory, ~cell_share,
    2010L, "ESP-1800-2025", "Cattle_meat",       "0.25_0.25",    0,
    2010L, "ESP-1800-2025", "Cattle_meat",       "0.75_0.25",    NA_real_
  )
  d_eq <- whep:::.distribute_demand_to_cells(fd_one, cs_zero)
  expect_equal(d_eq$demand_dm_t, c(50, 50), tolerance = 1e-12)

  d_e_fd <- whep:::.distribute_demand_to_cells(fd_one[0L, ], mark_res(cs_zero))
  expect_identical(nrow(d_e_fd), 0L)
  expect_identical(whep::whep_data_access(d_e_fd), "restricted")

  expect_warning(
    d_e_cs <- whep:::.distribute_demand_to_cells(
      mark_res(fd_one),
      cs_zero[0L, ]
    ),
    "dropped from the local"
  )
  expect_identical(nrow(d_e_cs), 0L)
  expect_identical(whep::whep_data_access(d_e_cs), "restricted")

  # .reshape_redistribute_intake: zero/NA intake, zero code_share, and multi-cat code collapse.
  res_zero <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~intake_dm_t,
    2000L, "DEU-1990-2025", NA_character_,  "Pigs",              2591L,          "oilcakes",  "high_quality", 0,
    2000L, "DEU-1990-2025", NA_character_,  "Pigs",              2591L,          "oilcakes",  "high_quality", NA_real_
  )
  cs_ok <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    livestock_category = "Pigs",
    live_anim_code = 1049L,
    code_share = 1.0
  )
  out_rz <- whep:::.reshape_redistribute_intake(mark_res(res_zero), cs_ok)
  expect_identical(nrow(out_rz), 0L)
  expect_identical(whep::whep_data_access(out_rz), "restricted")

  res_pos <- dplyr::mutate(res_zero[1L, ], intake_dm_t = 50)
  cs_zero_sh <- dplyr::mutate(cs_ok, code_share = 0)
  out_zs <- whep:::.reshape_redistribute_intake(mark_res(res_pos), cs_zero_sh)
  expect_identical(nrow(out_zs), 0L)
  expect_identical(whep::whep_data_access(out_zs), "restricted")

  # Two categories sharing one live_anim_code collapse into a single key row conserving DM.
  res_two <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~intake_dm_t,
    2000L, "DEU-1990-2025", NA_character_,  "CatA",              2591L,          "oilcakes",  "high_quality", 60,
    2000L, "DEU-1990-2025", NA_character_,  "CatB",              2591L,          "oilcakes",  "high_quality", 40
  )
  cs_shared <- tibble::tribble(
    ~year, ~polity_code,    ~livestock_category, ~live_anim_code, ~code_share,
    2000L, "DEU-1990-2025", "CatA",              1049L,           1.0,
    2000L, "DEU-1990-2025", "CatB",              1049L,           1.0
  )
  out_col <- whep:::.reshape_redistribute_intake(res_two, cs_shared)
  expect_identical(nrow(out_col), 1L)
  expect_equal(out_col$intake_dry_matter, 100, tolerance = 1e-12)
  expect_null(attr(out_col, ".internal.selfref"))
})

test_that(".energy_to_dm handles NA cohort_heads without crashing", {
  e_na <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    item_cbs_code = 976L,
    cohort_heads = NA_real_,
    gross_energy = 20,
    diet_quality = "Medium"
  )
  expect_no_warning(out_e_na <- whep:::.energy_to_dm(e_na))
  expect_identical(nrow(out_e_na), 1L)
  expect_equal(out_e_na$demand_dm_t, 0)
})

test_that(".reshape_redistribute_intake handles missing sub_territory on local and multi-cell collapse on national", {
  cs_pig <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    livestock_category = "Pigs",
    live_anim_code = 1049L,
    code_share = 1.0
  )

  # Local mode without sub_territory column emits NA sub_territory.
  res_nosub <- tibble::tibble(
    year = 2000L,
    territory = "DEU-1990-2025",
    livestock_category = "Pigs",
    item_cbs_code = 2591L,
    feed_group = "oilcakes",
    feed_quality = "high_quality",
    intake_dm_t = 100
  )
  out_ns <- whep:::.reshape_redistribute_intake(
    res_nosub,
    cs_pig,
    local = TRUE
  )
  expect_identical(nrow(out_ns), 1L)
  expect_true(is.na(out_ns$sub_territory))
  expect_equal(out_ns$intake_dry_matter, 100, tolerance = 1e-12)

  # National mode collapses multi-cell results onto unique keys.
  res_cells <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~intake_dm_t,
    2000L, "DEU-1990-2025", "cellA",        "Pigs",              2591L,          "oilcakes",  "high_quality", 60,
    2000L, "DEU-1990-2025", "cellB",        "Pigs",              2591L,          "oilcakes",  "high_quality", 40
  )
  out_nat <- whep:::.reshape_redistribute_intake(
    res_cells,
    cs_pig,
    local = FALSE
  )
  expect_identical(nrow(out_nat), 1L)
  expect_false("sub_territory" %in% names(out_nat))
  expect_equal(out_nat$intake_dry_matter, 100, tolerance = 1e-12)
})

test_that(".apply_grass_border_grazing ignores non-coordinate labels and never self-donates", {
  res_lbl <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2000L, "1",        "cellA",        "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          30,           0.3,             "6_grassland_unlimited", NA_integer_,     "cellA",             TRUE,
    2000L, "1",        "cellB",        "Cattle_meat",       NA_integer_,    "grass",     "grass",       20,           20,           1.0,             "6_grassland_unlimited", NA_integer_,     "cellB",             TRUE
  )
  ga_lbl <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2000L, "1",        "cellA",        100,
    2000L, "1",        "cellB",        200
  )
  expect_no_warning(
    out_lbl <- whep:::.apply_grass_border_grazing(
      res_lbl,
      ga_lbl,
      allowance = 0.1,
      return_donated = TRUE
    )
  )
  expect_identical(nrow(out_lbl$result), nrow(res_lbl))
  expect_identical(nrow(out_lbl$donated), 0L)
})

test_that("border grazing and local runner validate grass_border_allowance in [0, 1]", {
  res_xy <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2000L, "1",        "10.25_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       500,          30,           30 / 500,        "6_grassland_unlimited", NA_integer_,     "10.25_50.25",       TRUE,
    2000L, "1",        "10.75_50.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       20,           20,           1.0,             "6_grassland_unlimited", NA_integer_,     "10.75_50.25",       TRUE
  )
  ga_xy <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2000L, "1",        "10.25_50.25",  30,
    2000L, "1",        "10.75_50.25",  100
  )
  bad_allow <- list(
    2.0,
    -0.1,
    NA_real_,
    NaN,
    Inf,
    "0.1",
    c(0.1, 0.2),
    numeric(0)
  )
  for (val in bad_allow) {
    expect_error(
      whep:::.apply_grass_border_grazing(res_xy, ga_xy, allowance = val),
      class = "rlang_error"
    )
  }
  prod_min <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    item_cbs_code = 2733L,
    live_anim_code = 1049L,
    item_prod_code = "1035",
    unit = "tonnes",
    value = 100
  )
  cbs_min <- tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    item_cbs_code = 2591L,
    feed = 500
  )
  cs_loc <- tibble::tibble(
    year = 2000L,
    territory = "DEU-1990-2025",
    livestock_category = "Pigs",
    sub_territory = "10.25_50.25",
    cell_share = 1.0
  )
  expect_error(
    whep:::.run_redistribute_local(
      prod_min,
      cbs_min,
      "fcr",
      spatial = list(
        cell_shares = cs_loc,
        grass_avail = ga_xy[0L, ],
        grass_border_allowance = NA_real_
      )
    ),
    regexp = "grass_border_allowance",
    class = "rlang_error"
  )
})

test_that("feed_intake_redistribute propagates restricted provenance through 0-row returns and scavenging", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  cw <- whep:::.livestock_crosswalk()
  p0_r <- mark_res(tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    live_anim_code = integer(),
    item_prod_code = character(),
    unit = character(),
    value = numeric()
  ))
  c0_r <- mark_res(tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    feed = numeric()
  ))

  d0_r <- whep:::.build_feed_demand_codes(p0_r, "fcr")
  expect_identical(whep::whep_data_access(d0_r), "restricted")

  a0_r <- whep:::.aggregate_demand_to_category(d0_r, cw)
  expect_identical(whep::whep_data_access(a0_r), "restricted")

  s0_r <- whep:::.demand_code_shares(d0_r, cw)
  expect_identical(whep::whep_data_access(s0_r), "restricted")

  m0_r <- whep:::.build_feed_mix(a0_r)
  expect_identical(whep::whep_data_access(m0_r), "restricted")

  av0_r <- whep:::.build_feed_avail_national(c0_r)
  expect_identical(whep::whep_data_access(av0_r), "restricted")

  h0_r <- mark_res(tibble::tibble(
    year = integer(),
    polity_code = character(),
    species_group = character(),
    lon = numeric(),
    lat = numeric(),
    heads = numeric()
  ))
  expect_identical(
    whep::whep_data_access(whep:::.heads_to_cell_shares(h0_r)),
    "restricted"
  )
  h_unk_r <- mark_res(tibble::tibble(
    year = 2000L,
    polity_code = "DEU-1990-2025",
    species_group = "alpacas",
    lon = 10.25,
    lat = 50.25,
    heads = 10
  ))
  expect_identical(
    whep::whep_data_access(whep:::.heads_to_cell_shares(h_unk_r)),
    "restricted"
  )

  fd_scav_r <- mark_res(tibble::tibble(
    year = 2000L,
    territory = "DEU-1990-2025",
    sub_territory = NA_character_,
    livestock_category = "Pigs",
    item_cbs_code = NA_integer_,
    feed_group = NA_character_,
    feed_quality = "scavenging",
    demand_dm_t = 30,
    fixed_demand = FALSE
  ))
  fa_pub <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    item_cbs_code = integer(),
    feed_group = character(),
    feed_quality = character(),
    avail_dm_t = numeric(),
    feed_scale = character()
  )
  expect_identical(
    whep::whep_data_access(whep:::.add_scavenging_avail(fa_pub, fd_scav_r)),
    "restricted"
  )

  res_b0 <- whep:::.build_redistribute_intake(
    grain = "national",
    demand_tier = "fcr",
    feed_mode = "historical",
    production = p0_r,
    cbs = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      feed = numeric()
    ),
    residues = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs_code_residue = integer(),
      value = numeric(),
      value_dm = numeric()
    ),
    format = "redistribute"
  )
  expect_identical(whep::whep_data_access(res_b0), "restricted")
})

test_that(".bind_local_years returns typed empty contract when years is empty", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  p0_r <- mark_res(tibble::tibble(year = integer(), polity_code = character()))
  b_cbs <- whep:::.bind_local_years(
    integer(0),
    list(format = "cbs", production = p0_r)
  )
  expect_identical(nrow(b_cbs), 0L)
  expect_true(all(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "sub_territory",
      "live_anim_code",
      "item_cbs_code",
      "feed_type",
      "supply",
      "intake",
      "intake_dry_matter",
      "loss",
      "loss_share",
      "method_grass_shortage"
    ) %in%
      names(b_cbs)
  ))
  expect_identical(whep::whep_data_access(b_cbs), "restricted")
  expect_null(attr(b_cbs, ".internal.selfref"))

  b_red <- whep:::.bind_local_years(
    integer(0),
    list(format = "redistribute", grass_shortage = "polity_room")
  )
  expect_identical(nrow(b_red), 0L)
  expect_true(all(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "territory",
      "sub_territory",
      "livestock_category",
      "intake_dm_t",
      "hierarchy_level",
      "method_grass_shortage"
    ) %in%
      names(b_red)
  ))
})

test_that(".build_feed_avail_national warns and drops non-finite CBS feed", {
  cbs_inf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2000L, "ESP-1800-2025", 2591L,          Inf,
    2000L, "ESP-1800-2025", 2514L,          500
  )
  expect_warning(
    avail_inf <- whep:::.build_feed_avail_national(cbs_inf),
    "non-finite"
  )
  expect_identical(avail_inf$item_cbs_code, 2514L)
  expect_true(all(is.finite(avail_inf$avail_dm_t)))
})

test_that(".apply_residue_kgdm_fast and _vec validate (0, 1] and restrict to residue items", {
  # BUG-03: fast paths must match canonical .apply_residue_kgdm() on (0, 1]
  # validation and never overwrite non-residue items such as Wheat (2511).
  df <- tibble::tibble(
    year = c(2000L, 2000L),
    polity_code = rep("ESP-1800-2025", 2),
    item_cbs_code = c(2105L, 2511L),
    product_kgdm_kgfm = c(0.85, 0.87),
    feed_group = c("residues", "cereals"),
    intake_dm_t = c(100, 100)
  )
  item_kgdm <- tibble::tibble(
    item_cbs_code = c(2105L, 2511L),
    product_kgdm_kgfm = c(0.85, 0.87)
  )

  for (bad_v in c(0, -0.2, 1.5, Inf, NaN)) {
    rk_bad <- tibble::tibble(
      year = 2000L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2105L,
      residue_kgdm_kgfm = bad_v
    )
    expect_error(
      whep:::.apply_residue_kgdm_fast(df, rk_bad),
      class = "whep_invalid_residue_kgdm"
    )
    expect_error(
      whep:::.apply_residue_kgdm_vec(
        df$year,
        df$polity_code,
        df$item_cbs_code,
        df$product_kgdm_kgfm,
        rk_bad
      ),
      class = "whep_invalid_residue_kgdm"
    )
    expect_error(
      whep:::.intake_to_fresh_matter(
        df[1L, ],
        item_kgdm,
        residue_kgdm = rk_bad
      ),
      class = "whep_invalid_residue_kgdm"
    )
  }

  rk_wheat <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    residue_kgdm_kgfm = 0.50
  )
  out_canon <- whep:::.apply_residue_kgdm(df, rk_wheat)
  out_fast <- whep:::.apply_residue_kgdm_fast(df, rk_wheat)
  out_vec <- whep:::.apply_residue_kgdm_vec(
    df$year,
    df$polity_code,
    df$item_cbs_code,
    df$product_kgdm_kgfm,
    rk_wheat
  )
  expect_identical(out_fast$product_kgdm_kgfm, out_canon$product_kgdm_kgfm)
  expect_identical(out_vec, out_canon$product_kgdm_kgfm)
  expect_equal(out_fast$product_kgdm_kgfm[2L], 0.87)
  expect_equal(out_vec[2L], 0.87)
})
