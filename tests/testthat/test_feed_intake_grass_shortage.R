# Tests for cellular grass shortage handling and diagnostics (whep#1864).

.gs_two_polity_fixture <- function() {
  # Two polities in 2010:
  # - IND-1949-2025 (shortage polity): total grass avail < grass demand even
  #   after pooling spare grass from an ungrazed cell in the same polity.
  # - ETH-1993-2025 (poolable polity): cell 1 is short of grass, while a far
  #   ungrazed cell in ETH has plenty of spare grass to cover the whole gap.
  # Cell "75.25_25.25" is shared 50/50 across a border with PAK-1971-2025,
  # which has abundant spare grass that must never leak into IND.
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code, ~unit,   ~value,
    2010L, "IND-1949-2025", 961L,           NA_character_,   "961",           "heads", 2e5,
    2010L, "IND-1949-2025", 976L,           NA_character_,   "976",           "heads", 1e5,
    2010L, "ETH-1993-2025", 961L,           NA_character_,   "961",           "heads", 1e5,
    2010L, "PAK-1971-2025", 961L,           NA_character_,   "961",           "heads", 1e4
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~feed,
    2010L, "IND-1949-2025", 2511L,          1e4,
    2010L, "IND-1949-2025", 2514L,          5e3,
    2010L, "IND-1949-2025", 2105L,          2e4,
    2010L, "ETH-1993-2025", 2514L,          5e3,
    2010L, "PAK-1971-2025", 2511L,          1e3
  )
  cell_shares <- tibble::tribble(
    ~year, ~territory,      ~livestock_category, ~sub_territory, ~cell_share,
    2010L, "IND-1949-2025", "Cattle_meat",       "75.25_25.25",  0.8,
    2010L, "IND-1949-2025", "Cattle_meat",       "75.75_25.25",  0.2,
    2010L, "IND-1949-2025", "Sheep",             "75.25_25.25",  1.0,
    2010L, "ETH-1993-2025", "Cattle_meat",       "38.25_8.25",   1.0,
    2010L, "PAK-1971-2025", "Cattle_meat",       "75.25_25.25",  1.0
  )
  # IND cells:
  #   75.25_25.25 (deficit cell, shared border with PAK): 20,000 t DM
  #   75.75_25.25 (immediate neighbour): 70,000 t DM (gives border + spare)
  #   80.25_20.25 (far ungrazed cell in IND): 15,000 t DM (polity_room only)
  # ETH cells:
  #   38.25_8.25 (deficit cell): 10,000 t DM
  #   42.25_8.25 (far ungrazed cell in ETH): 5e7 t DM (covers all ETH deficit)
  # PAK cells:
  #   75.25_25.25 (shared border cell): 5e7 t DM (must NOT cross into IND)
  #   70.25_30.25 (far PAK cell): 5e7 t DM
  grass_avail <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2010L, "IND-1949-2025", "75.25_25.25",  2e4,
    2010L, "IND-1949-2025", "75.75_25.25",  7e4,
    2010L, "IND-1949-2025", "80.25_20.25",  1.5e4,
    2010L, "ETH-1993-2025", "38.25_8.25",   1e4,
    2010L, "ETH-1993-2025", "42.25_8.25",   5e7,
    2010L, "PAK-1971-2025", "75.25_25.25",  5e7,
    2010L, "PAK-1971-2025", "70.25_30.25",  5e7
  )
  residues <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue, ~value, ~value_dm,
    2010L, "IND-1949-2025", 2511L,               2105L,                  1e6,    8.76e5
  )
  list(
    prod = prod,
    cbs = cbs,
    spatial = list(
      cell_shares = cell_shares,
      grass_avail = grass_avail,
      grass_border_allowance = 0.1
    ),
    residues = residues
  )
}

test_that("build_feed_intake_local validates grass_shortage and format", {
  expect_error(
    whep::build_feed_intake_local(grass_shortage = "invalid"),
    class = "rlang_error"
  )
  expect_error(
    whep::build_feed_intake_local(format = "wide"),
    class = "rlang_error"
  )

  ex_redist <- whep::build_feed_intake_local(
    example = TRUE,
    format = "redistribute"
  )
  expect_s3_class(ex_redist, "tbl_df")
  expect_true(all(
    c(
      "polity_code",
      "reporting_polity_code",
      "sub_territory",
      "hierarchy_level",
      "method_feed_eligibility",
      "method_grass_shortage"
    ) %in%
      names(ex_redist)
  ))
  expect_identical(unique(ex_redist$method_grass_shortage), "drop")
  expect_false(anyNA(ex_redist$reporting_polity_code))

  seen <- new.env()
  testthat::local_mocked_bindings(
    .local_run_context = function(..., grass_shortage = "drop") {
      seen$ctx_arg <- grass_shortage
      list(data = list())
    },
    .resolve_local_years = function(years, production) 2010L,
    .bind_local_years = function(years, ctx) {
      seen$ctx_shortage <- ctx$grass_shortage
      seen$ctx_format <- ctx$format
      tibble::tibble()
    }
  )
  whep::build_feed_intake_local()
  expect_identical(seen$ctx_shortage, "drop")
  expect_identical(seen$ctx_format, "cbs")

  whep::build_feed_intake_local(
    grass_shortage = "polity_room_and_beyond",
    format = "redistribute"
  )
  expect_identical(seen$ctx_arg, "polity_room_and_beyond")
  expect_identical(seen$ctx_shortage, "polity_room_and_beyond")
  expect_identical(seen$ctx_format, "redistribute")
})

test_that("grass_shortage = 'drop' is bit-for-bit identical to legacy default", {
  fx <- .gs_two_polity_fixture()
  data <- whep:::.with_residue_kgdm(whep:::.feed_demand_data(), fx$residues)

  eng_default <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data
  )
  eng_drop <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "drop")
  )
  expect_identical(eng_default, eng_drop)
  expect_identical(unique(eng_drop$result$method_grass_shortage), "drop")
  expect_false("9_grass_polity_room" %in% eng_drop$result$hierarchy_level)
  expect_false("10_grass_beyond_estimate" %in% eng_drop$result$hierarchy_level)

  # Direct check against .apply_grass_shortage(method = "drop"): zero mutation.
  bare <- dplyr::select(eng_drop$result, -"method_grass_shortage")
  expect_identical(
    whep:::.apply_grass_shortage(bare, fx$spatial$grass_avail, method = "drop"),
    bare
  )
  expect_error(
    whep:::.run_redistribute_local(
      fx$prod,
      fx$cbs,
      "ipcc",
      fx$spatial,
      data = data,
      run = list(grass_shortage = "bogus")
    ),
    class = "rlang_error"
  )
})

test_that("polity_room conserves polity grass, weights by spare grass, and never crosses borders", {
  # Polity A has:
  # - Cell 1 (0.25_0.25): Cattle_meat demand 150 (own grass 30 -> 120 unmet),
  #   Sheep demand 50 (own grass 10 -> 40 unmet). Total unmet = 160.
  # - Cell 2 (0.75_0.25, neighbour): Cattle_meat demand 20, avail 50 -> 30 pre-border spare.
  # - Cell 3 (5.25_0.25, far ungrazed): no animals, avail 20 -> 20 spare.
  # Polity B has:
  # - Cell 1 (0.25_0.25, shared border cell with A!): Cattle_meat demand 10, avail 1000.
  # - Cell 4 (6.25_0.25): no animals, avail 5000.
  result <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand, ~method_feed_eligibility,
    2010L, "A",        "0.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       150,          30,           0.2,             "6_grassland_unlimited", NA_integer_,     "0.25_0.25",         TRUE,          "feed_table",
    2010L, "A",        "0.25_0.25",    "Sheep",             NA_integer_,    "grass",     "grass",       50,           10,           0.2,             "6_grassland_unlimited", NA_integer_,     "0.25_0.25",         TRUE,          "feed_table",
    2010L, "A",        "0.75_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       20,           20,           1.0,             "6_grassland_unlimited", NA_integer_,     "0.75_0.25",         TRUE,          "feed_table",
    2010L, "B",        "0.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       10,           10,           1.0,             "6_grassland_unlimited", NA_integer_,     "0.25_0.25",         TRUE,          "feed_table"
  )
  grass <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2010L, "A",        "0.25_0.25",    40,
    2010L, "A",        "0.75_0.25",    50,
    2010L, "A",        "5.25_0.25",    20,
    2010L, "B",        "0.25_0.25",    1000,
    2010L, "B",        "6.25_0.25",    5000
  )

  bordered <- whep:::.apply_grass_border_grazing(
    result,
    grass,
    allowance = 0.1,
    return_donated = TRUE
  )
  # Border grazing takes 0.1 * 30 = 3 from Cell 2, leaving 27 spare on Cell 2
  # and 20 spare on ungrazed Cell 3 (total spare in A = 47).
  expect_equal(sum(bordered$donated$donated), 3, tolerance = 1e-9)

  pr <- whep:::.apply_grass_shortage(
    bordered$result,
    grass,
    method = "polity_room",
    border_donated = bordered$donated
  )
  room_rows <- pr[pr$hierarchy_level == "9_grass_polity_room", ]
  expect_true(all(room_rows$territory == "A"))
  expect_true(all(room_rows$method_feed_eligibility == "feed_table"))
  expect_equal(sum(room_rows$intake_dm_t), 47, tolerance = 1e-9)
  # Donor cell shares equal exact remaining spare grass (27 on Cell 2, 20 on Cell 3).
  by_cell <- room_rows |>
    dplyr::summarise(intake = sum(.data$intake_dm_t), .by = "sub_territory")
  expect_equal(
    by_cell$intake[by_cell$sub_territory == "0.75_0.25"],
    27,
    tolerance = 1e-9
  )
  expect_equal(
    by_cell$intake[by_cell$sub_territory == "5.25_0.25"],
    20,
    tolerance = 1e-9
  )
  # Category split matches unmet shares (75% Cattle_meat, 25% Sheep).
  by_cat <- room_rows |>
    dplyr::summarise(
      intake = sum(.data$intake_dm_t),
      .by = "livestock_category"
    )
  expect_equal(
    by_cat$intake[by_cat$livestock_category == "Cattle_meat"],
    47 * 0.75,
    tolerance = 1e-9
  )
  expect_equal(
    by_cat$intake[by_cat$livestock_category == "Sheep"],
    47 * 0.25,
    tolerance = 1e-9
  )
  # Conservation: total grass eaten in A == total grass available in A (110).
  a_grass <- sum(pr$intake_dm_t[
    pr$territory == "A" & pr$feed_quality == "grass"
  ])
  expect_equal(a_grass, 110, tolerance = 1e-9)
  # Border isolation: Polity B is completely untouched (still 10 t).
  expect_equal(sum(pr$intake_dm_t[pr$territory == "B"]), 10, tolerance = 1e-9)
  expect_false("10_grass_beyond_estimate" %in% pr$hierarchy_level)

  # Direct call without border_donated still strictly conserves polity grass.
  pr_fallback <- whep:::.apply_grass_shortage(
    bordered$result,
    grass,
    method = "polity_room",
    border_donated = NULL
  )
  expect_equal(
    sum(pr_fallback$intake_dm_t[
      pr_fallback$territory == "A" & pr_fallback$feed_quality == "grass"
    ]),
    110,
    tolerance = 1e-9
  )

  # When spare grass exceeds unmet demand, each spare cell is weighted
  # proportionally to its spare grass and no cell exceeds its ceiling.
  grass_plenty <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2010L, "A",        "0.25_0.25",    40,
    2010L, "A",        "0.75_0.25",    220,
    2010L, "A",        "5.25_0.25",    100
  )
  pr_plenty <- whep:::.apply_grass_shortage(
    result[result$territory == "A", ],
    grass_plenty,
    method = "polity_room"
  )
  # Cell 2 spare = 200, Cell 3 spare = 100 (2:1 ratio); unmet = 160 -> 106.67 and 53.33.
  rp <- pr_plenty[pr_plenty$hierarchy_level == "9_grass_polity_room", ]
  by_cell_p <- rp |>
    dplyr::summarise(intake = sum(.data$intake_dm_t), .by = "sub_territory")
  expect_equal(
    by_cell_p$intake[by_cell_p$sub_territory == "0.75_0.25"],
    160 * (200 / 300),
    tolerance = 1e-9
  )
  expect_equal(
    by_cell_p$intake[by_cell_p$sub_territory == "5.25_0.25"],
    160 * (100 / 300),
    tolerance = 1e-9
  )
  # Under polity_room_and_beyond, zero beyond-estimate rows are fabricated when
  # polity_room already covers 100% of unmet demand.
  prb_plenty <- whep:::.apply_grass_shortage(
    result[result$territory == "A", ],
    grass_plenty,
    method = "polity_room_and_beyond"
  )
  expect_false("10_grass_beyond_estimate" %in% prb_plenty$hierarchy_level)
  expect_equal(sum(prb_plenty$intake_dm_t), 220, tolerance = 1e-9)
})

test_that("polity_room handles zero spare grass and does not leak across years", {
  result <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2000L, "A",        "0.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          30,           0.3,             "6_grassland_unlimited", NA_integer_,     "0.25_0.25",         TRUE,
    2010L, "A",        "0.25_0.25",    "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          100,          1.0,             "6_grassland_unlimited", NA_integer_,     "0.25_0.25",         TRUE
  )
  # Year 2000 has zero spare grass; year 2010 has 500 t spare grass (must NOT
  # leak backward into year 2000).
  grass <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_avail_dm_t,
    2000L, "A",        "0.25_0.25",    30,
    2010L, "A",        "0.25_0.25",    100,
    2010L, "A",        "5.25_0.25",    500
  )
  pr <- whep:::.apply_grass_shortage(result, grass, method = "polity_room")
  expect_false("9_grass_polity_room" %in% pr$hierarchy_level)
  expect_equal(nrow(pr), nrow(result))

  # polity_room_and_beyond books the full 70 t gap on the animals' own cell in 2000.
  prb <- whep:::.apply_grass_shortage(
    result,
    grass,
    method = "polity_room_and_beyond"
  )
  bey <- prb[prb$hierarchy_level == "10_grass_beyond_estimate", ]
  expect_equal(nrow(bey), 1L)
  expect_equal(bey$year, 2000L)
  expect_equal(bey$sub_territory, "0.25_0.25")
  expect_equal(bey$intake_dm_t, 70, tolerance = 1e-9)
})

test_that("polity_room_and_beyond closes local intake to match national intake exactly", {
  fx <- .gs_two_polity_fixture()
  data <- whep:::.with_residue_kgdm(whep:::.feed_demand_data(), fx$residues)

  nat <- whep:::.national_redistribute(
    fx$prod,
    fx$cbs,
    "ipcc",
    data = data,
    options = list(distribute_surplus = FALSE)
  )
  loc_drop <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "drop")
  )
  loc_room <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "polity_room")
  )
  loc_bey <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "polity_room_and_beyond")
  )

  # 1. Under "drop", both IND and ETH sit below national intake.
  nat_by_pol <- nat$result |>
    dplyr::summarise(nat_dm = sum(.data$intake_dm_t), .by = "territory")
  drop_by_pol <- loc_drop$result |>
    dplyr::summarise(drop_dm = sum(.data$intake_dm_t), .by = "territory")
  room_by_pol <- loc_room$result |>
    dplyr::summarise(room_dm = sum(.data$intake_dm_t), .by = "territory")
  bey_by_pol <- loc_bey$result |>
    dplyr::summarise(bey_dm = sum(.data$intake_dm_t), .by = "territory")

  cmp <- nat_by_pol |>
    dplyr::inner_join(drop_by_pol, by = "territory") |>
    dplyr::inner_join(room_by_pol, by = "territory") |>
    dplyr::inner_join(bey_by_pol, by = "territory")

  ind <- cmp[cmp$territory == "IND-1949-2025", ]
  eth <- cmp[cmp$territory == "ETH-1993-2025", ]
  pak <- cmp[cmp$territory == "PAK-1971-2025", ]

  expect_lt(ind$drop_dm, ind$nat_dm)
  expect_gt(ind$room_dm, ind$drop_dm)
  expect_lt(ind$room_dm, ind$nat_dm)
  expect_equal(ind$bey_dm, ind$nat_dm, tolerance = 1e-6)

  # ETH's far cell covers its full gap under polity_room, so no beyond rows.
  expect_lt(eth$drop_dm, eth$nat_dm)
  expect_equal(eth$room_dm, eth$nat_dm, tolerance = 1e-6)
  expect_equal(eth$bey_dm, eth$nat_dm, tolerance = 1e-6)
  expect_false(any(
    loc_bey$result$territory == "ETH-1993-2025" &
      loc_bey$result$hierarchy_level == "10_grass_beyond_estimate"
  ))

  # PAK has no shortage and stays identical across all three modes.
  expect_equal(pak$drop_dm, pak$nat_dm, tolerance = 1e-6)
  expect_equal(pak$room_dm, pak$nat_dm, tolerance = 1e-6)
  expect_equal(pak$bey_dm, pak$nat_dm, tolerance = 1e-6)

  # 2. Global and per-(polity, livestock_category) conservation invariant.
  expect_equal(
    sum(loc_bey$result$intake_dm_t),
    sum(nat$result$intake_dm_t),
    tolerance = 1e-6
  )
  nat_cat <- nat$result |>
    dplyr::summarise(
      nat_dm = sum(.data$intake_dm_t),
      .by = c("territory", "livestock_category")
    )
  bey_cat <- loc_bey$result |>
    dplyr::summarise(
      bey_dm = sum(.data$intake_dm_t),
      .by = c("territory", "livestock_category")
    )
  cmp_cat <- dplyr::inner_join(
    nat_cat,
    bey_cat,
    by = c("territory", "livestock_category")
  )
  expect_equal(cmp_cat$bey_dm, cmp_cat$nat_dm, tolerance = 1e-6)

  # 3. IND's beyond-estimate rows sit strictly on IND's own animal cells
  # (75.25_25.25, 75.75_25.25), never on the ungrazed cell 80.25_20.25.
  ind_bey <- loc_bey$result[
    loc_bey$result$territory == "IND-1949-2025" &
      loc_bey$result$hierarchy_level == "10_grass_beyond_estimate",
  ]
  expect_gt(nrow(ind_bey), 0L)
  expect_true(all(ind_bey$sub_territory %in% c("75.25_25.25", "75.75_25.25")))
  expect_false("80.25_20.25" %in% ind_bey$sub_territory)

  # 4. Reshaped CBS format also matches national dry-matter total exactly.
  nat_cbs <- whep:::.reshape_redistribute_intake(
    nat$result,
    nat$code_shares,
    data = whep:::.reshape_data(data$residue_kgdm),
    local = FALSE
  )
  bey_cbs <- whep:::.reshape_redistribute_intake(
    loc_bey$result,
    loc_bey$code_shares,
    data = whep:::.reshape_data(data$residue_kgdm),
    local = TRUE
  )
  expect_equal(
    sum(bey_cbs$intake_dry_matter),
    sum(nat_cbs$intake_dry_matter),
    tolerance = 1e-6
  )
})

test_that("polity_room and polity_room_and_beyond work with excretion, manure flows, and grazed carbon", {
  fx <- .gs_two_polity_fixture()
  data <- whep:::.with_residue_kgdm(whep:::.feed_demand_data(), fx$residues)

  nat <- whep:::.national_redistribute(
    fx$prod,
    fx$cbs,
    "ipcc",
    data = data,
    options = list(distribute_surplus = FALSE)
  )
  loc_bey <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "polity_room_and_beyond")
  )

  # Excretion: total N intake and N excretion per polity match the national run!
  ex_nat <- whep::estimate_n_excretion(nat$result) |>
    dplyr::summarise(
      n_in = sum(.data$n_intake),
      n_ex = sum(.data$n_excretion),
      .by = "territory"
    )
  ex_bey <- whep::estimate_n_excretion(loc_bey$result) |>
    dplyr::summarise(
      n_in = sum(.data$n_intake),
      n_ex = sum(.data$n_excretion),
      .by = "territory"
    )
  ex_cmp <- dplyr::inner_join(
    ex_nat,
    ex_bey,
    by = "territory",
    suffix = c("_nat", "_bey")
  )
  expect_equal(ex_cmp$n_in_bey, ex_cmp$n_in_nat, tolerance = 1e-6)
  expect_equal(ex_cmp$n_ex_bey, ex_cmp$n_ex_nat, tolerance = 1e-6)

  # Subnational manure nutrient flows accept the donor & beyond cell rows.
  cells <- unique(loc_bey$result[, c("year", "territory", "sub_territory")])
  crops <- dplyr::mutate(
    cells,
    crop = "15",
    manure_n_receptivity = 1e5,
    crop_area_ha = 1e5
  )
  flows <- whep::build_livestock_nutrient_flows(
    loc_bey$result,
    resolution = "subnational",
    methods = list(
      allocation = list(
        cap_method = "fixed_ceiling",
        disposal_method = "polity_room"
      )
    ),
    gridded = list(crops = crops)
  )
  expect_gt(nrow(flows$applied), 0L)
  expect_equal(
    sum(flows$excretion$n_excretion),
    sum(ex_nat$n_ex),
    tolerance = 1e-6
  )

  # Grazed carbon mass includes polity_room and beyond_estimate grass rows.
  grazed_nat <- whep:::.gn_grazed_mass(nat$result, 0.45) |>
    dplyr::arrange(.data$polity_code)
  grazed_bey <- whep:::.gn_grazed_mass(loc_bey$result, 0.45) |>
    dplyr::arrange(.data$polity_code)
  expect_equal(grazed_bey$grazed_c_mg, grazed_nat$grazed_c_mg, tolerance = 1e-6)
})

test_that("diagnose_grass_shortage reports exact per-polity-year breakdown across modes", {
  fx <- .gs_two_polity_fixture()
  data <- whep:::.with_residue_kgdm(whep:::.feed_demand_data(), fx$residues)
  nat <- whep:::.national_redistribute(
    fx$prod,
    fx$cbs,
    "ipcc",
    data = data,
    options = list(distribute_surplus = FALSE)
  )
  loc_drop <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "drop")
  )
  loc_room <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "polity_room")
  )
  loc_bey <- whep:::.run_redistribute_local(
    fx$prod,
    fx$cbs,
    "ipcc",
    fx$spatial,
    data = data,
    run = list(grass_shortage = "polity_room_and_beyond")
  )

  d_drop <- whep::diagnose_grass_shortage(
    loc_drop$result,
    national_intake = nat$result,
    grass_availability = fx$spatial$grass_avail
  )
  d_room <- whep::diagnose_grass_shortage(
    loc_room$result,
    national_intake = nat$result,
    grass_availability = fx$spatial$grass_avail
  )
  d_bey <- whep::diagnose_grass_shortage(
    loc_bey$result,
    national_intake = nat$result,
    grass_availability = fx$spatial$grass_avail
  )

  expect_equal(nrow(d_drop), 3L)
  expect_identical(unique(d_drop$method_grass_shortage), "drop")
  expect_identical(unique(d_room$method_grass_shortage), "polity_room")
  expect_identical(
    unique(d_bey$method_grass_shortage),
    "polity_room_and_beyond"
  )

  # Total demand must never double-count when a demand row splits across
  # multiple CBS items (IND has Wheat 2511 + Maize 2514 competing for high_quality).
  codes <- whep:::.build_feed_demand_codes(fx$prod, "ipcc", data)
  true_dem <- codes |>
    dplyr::summarise(true_dm = sum(.data$demand_dm_t), .by = "polity_code") |>
    dplyr::arrange(.data$polity_code)
  expect_equal(d_drop$total_demand_dm_t, true_dem$true_dm, tolerance = 1e-6)
  expect_equal(d_room$total_demand_dm_t, true_dem$true_dm, tolerance = 1e-6)
  expect_equal(d_bey$total_demand_dm_t, true_dem$true_dm, tolerance = 1e-6)

  # IND row checks across all three modes:
  ind_d <- d_drop[d_drop$polity_code == "IND-1949-2025", ]
  ind_r <- d_room[d_room$polity_code == "IND-1949-2025", ]
  ind_b <- d_bey[d_bey$polity_code == "IND-1949-2025", ]

  expect_equal(ind_d$grass_avail_dm_t, 1.05e5, tolerance = 1e-6)
  expect_gt(ind_d$grass_border_dm_t, 0)
  expect_gt(ind_d$grass_dropped_dm_t, 0)
  expect_equal(
    ind_d$grass_dropped_dm_t,
    ind_d$shortage_vs_national_dm_t,
    tolerance = 1e-6
  )
  expect_gt(ind_d$spare_grass_remaining_dm_t, 0)
  expect_equal(ind_d$grass_polity_room_dm_t, 0)
  expect_equal(ind_d$grass_beyond_estimate_dm_t, 0)

  # Under polity_room: IND exhausts all 75,000 t of grass availability.
  expect_gt(ind_r$grass_polity_room_dm_t, 0)
  expect_equal(ind_r$spare_grass_remaining_dm_t, 0, tolerance = 1e-6)
  expect_equal(
    ind_r$grass_cell_dm_t +
      ind_r$grass_border_dm_t +
      ind_r$grass_polity_room_dm_t,
    ind_r$grass_avail_dm_t,
    tolerance = 1e-6
  )
  expect_equal(
    ind_r$grass_dropped_dm_t,
    ind_r$shortage_vs_national_dm_t,
    tolerance = 1e-6
  )

  # Under polity_room_and_beyond: zero dropped shortage, zero gap vs national,
  # beyond_estimate equals exact dropped shortage left after polity_room.
  expect_equal(ind_b$grass_dropped_dm_t, 0, tolerance = 1e-9)
  expect_equal(ind_b$shortage_vs_national_dm_t, 0, tolerance = 1e-6)
  expect_equal(
    ind_b$grass_beyond_estimate_dm_t,
    ind_r$grass_dropped_dm_t,
    tolerance = 1e-6
  )
  expect_equal(ind_b$spare_grass_remaining_dm_t, 0, tolerance = 1e-6)

  # Zero-shortage polity (PAK): zero dropped, zero room, zero beyond, positive spare.
  pak_b <- d_bey[d_bey$polity_code == "PAK-1971-2025", ]
  expect_equal(pak_b$grass_polity_room_dm_t, 0)
  expect_equal(pak_b$grass_beyond_estimate_dm_t, 0)
  expect_equal(pak_b$grass_dropped_dm_t, 0)
  expect_equal(pak_b$shortage_vs_national_dm_t, 0, tolerance = 1e-6)
  expect_gt(pak_b$spare_grass_remaining_dm_t, 0)

  # ETH: polity_room closes gap completely, beyond_estimate stays 0, spare stays > 0.
  eth_b <- d_bey[d_bey$polity_code == "ETH-1993-2025", ]
  expect_gt(eth_b$grass_polity_room_dm_t, 0)
  expect_equal(eth_b$grass_beyond_estimate_dm_t, 0)
  expect_equal(eth_b$grass_dropped_dm_t, 0)
  expect_equal(eth_b$shortage_vs_national_dm_t, 0, tolerance = 1e-6)
  expect_gt(eth_b$spare_grass_remaining_dm_t, 0)
})

test_that("diagnose_grass_shortage handles CBS inputs, empty frames, uncelled polities, and errors", {
  # CBS-format input with national + grass availability.
  local_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~live_anim_code, ~item_cbs_code, ~feed_type, ~supply, ~intake, ~intake_dry_matter, ~loss, ~loss_share, ~method_grass_shortage,
    2010L, "IND-1949-2025", "75.25_25.25",  961L,            3000L,          "grass",    150,     150,     30,                 0,     0,           "drop",
    2010L, "IND-1949-2025", "75.25_25.25",  961L,            2511L,          "crops",    25,      25,      20,                 0,     0,           "drop"
  )
  nat_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~feed_type, ~supply, ~intake, ~intake_dry_matter, ~loss, ~loss_share,
    2010L, "IND-1949-2025", 961L,            3000L,          "grass",    500,     500,     100,                0,     0,
    2010L, "IND-1949-2025", 961L,            2511L,          "crops",    25,      25,      20,                 0,     0,
    2010L, "MLT-1964-2025", 961L,            3000L,          "grass",    50,      50,      10,                 0,     0
  )
  grass <- tibble::tribble(
    ~year, ~polity_code,    ~grass_avail_dm_t,
    2010L, "IND-1949-2025", 50
  )
  diag_cbs <- whep::diagnose_grass_shortage(
    local_cbs,
    national_intake = nat_cbs,
    grass_availability = grass
  )
  expect_equal(nrow(diag_cbs), 2L)
  ind <- diag_cbs[diag_cbs$polity_code == "IND-1949-2025", ]
  mlt <- diag_cbs[diag_cbs$polity_code == "MLT-1964-2025", ]
  expect_true(is.na(ind$grass_cell_dm_t))
  expect_equal(ind$total_intake_dm_t, 50)
  expect_equal(ind$national_intake_dm_t, 120)
  expect_equal(ind$shortage_vs_national_dm_t, 70)
  expect_equal(ind$spare_grass_remaining_dm_t, 20)
  expect_identical(ind$method_grass_shortage, "drop")
  # Uncelled micro-state present in national_intake surfaces full shortage.
  expect_equal(mlt$total_intake_dm_t, 0)
  expect_equal(mlt$shortage_vs_national_dm_t, 10)

  # Empty input returns properly typed 0-row tibble.
  empty_in <- whep:::.empty_redistribute_result()
  empty_out <- whep::diagnose_grass_shortage(empty_in)
  expect_equal(nrow(empty_out), 0L)
  expect_identical(names(empty_out), names(diag_cbs))

  # Unmatched grass_availability warns instead of silently returning NA.
  wrong_yr <- tibble::tibble(
    year = 1990L,
    polity_code = "IND-1949-2025",
    grass_avail_dm_t = 50
  )
  expect_warning(
    whep::diagnose_grass_shortage(local_cbs, grass_availability = wrong_yr),
    class = "whep_grass_shortage_unmatched_avail"
  )

  # Schema errors abort cleanly.
  expect_error(
    whep::diagnose_grass_shortage("not_a_df"),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep::diagnose_grass_shortage(tibble::tibble(year = 2010L)),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep::diagnose_grass_shortage(
      local_cbs,
      national_intake = tibble::tibble(year = 2010L)
    ),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep::diagnose_grass_shortage(
      local_cbs,
      grass_availability = tibble::tibble(year = 2010L)
    ),
    class = "whep_grass_shortage_schema"
  )
})

test_that("diagnose_grass_shortage collapses mixed methods and preserves whep_restricted_tbl", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  mixed <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,           ~method_grass_shortage,
    2010L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          40,           0.4,             "6_grassland_unlimited",    "polity_room",
    2010L, "IND-1949-2025", "75.75_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       0,            20,           NA_real_,        "9_grass_polity_room",      "drop",
    2010L, "ETH-1993-2025", "38.25_8.25",   "Cattle_meat",       NA_integer_,    "grass",     "grass",       50,           50,           1.0,             "6_grassland_unlimited",    NA_character_
  )
  ga <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2010L, "IND-1949-2025", "75.25_25.25",  40,
    2010L, "IND-1949-2025", "75.75_25.25",  20,
    2010L, "ETH-1993-2025", "38.25_8.25",   50
  )

  d_mix <- whep::diagnose_grass_shortage(
    mark_res(mixed),
    grass_availability = ga
  )
  expect_s3_class(d_mix, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(d_mix), "restricted")
  expect_null(attr(d_mix, ".internal.selfref"))
  expect_identical(
    d_mix$method_grass_shortage[d_mix$polity_code == "IND-1949-2025"],
    "drop+polity_room"
  )
  expect_true(is.na(
    d_mix$method_grass_shortage[d_mix$polity_code == "ETH-1993-2025"]
  ))

  # .apply_grass_shortage also preserves whep_restricted_tbl provenance.
  base_res <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand, ~method_feed_eligibility,
    2010L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          40,           0.4,             "6_grassland_unlimited", NA_integer_,     "75.25_25.25",       TRUE,          "feed_table"
  )
  sh_res <- whep:::.apply_grass_shortage(
    mark_res(base_res),
    ga,
    method = "polity_room_and_beyond"
  )
  expect_s3_class(sh_res, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(sh_res), "restricted")
  expect_null(attr(sh_res, ".internal.selfref"))
  expect_equal(sum(sh_res$intake_dm_t), 100, tolerance = 1e-12)
})

# --- Hardened offline invariants and edge cases -------------------------------

test_that("grass shortage balances, non-negativity, monotonicity, and row-order invariance hold", {
  # Multi-year, multi-polity redistribute fixture with border grazing + spare cells.
  base_res <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand, ~method_feed_eligibility,
    2005L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       120,          30,           0.25,            "6_grassland_unlimited", NA_integer_,     "75.25_25.25",       TRUE,          "feed_table",
    2005L, "IND-1949-2025", "75.25_25.25",  "Sheep",             NA_integer_,    "grass",     "grass",       40,           10,           0.25,            "6_grassland_unlimited", NA_integer_,     "75.25_25.25",       TRUE,          "feed_table",
    2005L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       0,            12,           NA_real_,        "8_grass_border_grazing",NA_integer_,     "75.75_25.25",       TRUE,          "feed_table",
    2005L, "IND-1949-2025", "75.75_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       20,           20,           1.0,             "6_grassland_unlimited", NA_integer_,     "75.75_25.25",       TRUE,          "feed_table",
    2010L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          40,           0.4,             "6_grassland_unlimited", NA_integer_,     "75.25_25.25",       TRUE,          "feed_table",
    2010L, "ETH-1993-2025", "38.25_8.25",   "Cattle_meat",       NA_integer_,    "grass",     "grass",       80,           20,           0.25,            "6_grassland_unlimited", NA_integer_,     "38.25_8.25",        TRUE,          "feed_table"
  )
  ga <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2005L, "IND-1949-2025", "75.25_25.25",  40,
    2005L, "IND-1949-2025", "75.75_25.25",  50,
    2005L, "IND-1949-2025", "80.25_20.25",  30,
    2010L, "IND-1949-2025", "75.25_25.25",  40,
    2010L, "IND-1949-2025", "80.25_20.25",  20,
    2010L, "ETH-1993-2025", "38.25_8.25",   20,
    2010L, "ETH-1993-2025", "42.25_8.25",   200
  )
  bd <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~donated,
    2005L, "IND-1949-2025", "75.75_25.25",  12
  )
  nat <- tibble::tribble(
    ~year, ~polity_code,    ~intake_dm_t,
    2005L, "IND-1949-2025", 180,
    2010L, "IND-1949-2025", 100,
    2010L, "ETH-1993-2025", 80
  )

  res_drop <- whep:::.stamp_grass_shortage(
    whep:::.apply_grass_shortage(base_res, ga, "drop", border_donated = bd),
    "drop"
  )
  res_room <- whep:::.stamp_grass_shortage(
    whep:::.apply_grass_shortage(
      base_res,
      ga,
      "polity_room",
      border_donated = bd
    ),
    "polity_room"
  )
  res_bey <- whep:::.stamp_grass_shortage(
    whep:::.apply_grass_shortage(
      base_res,
      ga,
      "polity_room_and_beyond",
      border_donated = bd
    ),
    "polity_room_and_beyond"
  )

  d_drop <- whep::diagnose_grass_shortage(res_drop, nat, ga)
  d_room <- whep::diagnose_grass_shortage(res_room, nat, ga)
  d_bey <- whep::diagnose_grass_shortage(res_bey, nat, ga)

  for (d in list(d_drop, d_room, d_bey)) {
    # Exact grass demand decomposition and total grass intake identities.
    expect_equal(
      d$grass_cell_dm_t +
        d$grass_border_dm_t +
        d$grass_polity_room_dm_t +
        d$grass_beyond_estimate_dm_t +
        d$grass_dropped_dm_t,
      d$grass_demand_dm_t,
      tolerance = 1e-9
    )
    expect_equal(
      d$total_grass_intake_dm_t,
      d$grass_cell_dm_t +
        d$grass_border_dm_t +
        d$grass_polity_room_dm_t +
        d$grass_beyond_estimate_dm_t,
      tolerance = 1e-9
    )
    # Within-estimate grazing plus remaining spare equals grass availability.
    expect_equal(
      d$grass_cell_dm_t +
        d$grass_border_dm_t +
        d$grass_polity_room_dm_t +
        d$spare_grass_remaining_dm_t,
      d$grass_avail_dm_t,
      tolerance = 1e-9
    )
    # Non-negativity of all grass intake, spare, and dropped terms.
    expect_true(all(d$grass_cell_dm_t >= 0))
    expect_true(all(d$grass_border_dm_t >= 0))
    expect_true(all(d$grass_polity_room_dm_t >= 0))
    expect_true(all(d$grass_beyond_estimate_dm_t >= 0))
    expect_true(all(d$grass_dropped_dm_t >= 0))
    expect_true(all(d$spare_grass_remaining_dm_t >= 0))
  }

  # Mode monotonicity: drop <= polity_room <= polity_room_and_beyond == national.
  expect_true(all(d_drop$total_intake_dm_t <= d_room$total_intake_dm_t + 1e-9))
  expect_true(all(d_room$total_intake_dm_t <= d_bey$total_intake_dm_t + 1e-9))
  expect_equal(
    d_bey$total_intake_dm_t,
    d_bey$national_intake_dm_t,
    tolerance = 1e-9
  )
  expect_true(all(
    d_drop$grass_dropped_dm_t >= d_room$grass_dropped_dm_t - 1e-9
  ))
  expect_true(all(d_bey$grass_dropped_dm_t == 0))

  # No donor cell exceeds its grass ceiling under polity_room.
  used_by_cell <- res_room |>
    dplyr::filter(
      .data$hierarchy_level %in%
        c("6_grassland_unlimited", "9_grass_polity_room")
    ) |>
    dplyr::summarise(
      used = sum(.data$intake_dm_t),
      .by = c("year", "territory", "sub_territory")
    ) |>
    dplyr::left_join(bd, by = c("year", "territory", "sub_territory")) |>
    dplyr::mutate(
      total_used = .data$used + dplyr::coalesce(.data$donated, 0)
    ) |>
    dplyr::inner_join(ga, by = c("year", "territory", "sub_territory"))
  expect_true(all(
    used_by_cell$total_used <= used_by_cell$grass_avail_dm_t + 1e-9
  ))

  # Row-order invariance and determinism.
  rev_df <- function(x) x[rev(seq_len(nrow(x))), , drop = FALSE]
  res_bey_rev <- whep:::.stamp_grass_shortage(
    whep:::.apply_grass_shortage(
      rev_df(base_res),
      rev_df(ga),
      "polity_room_and_beyond",
      border_donated = rev_df(bd)
    ),
    "polity_room_and_beyond"
  )
  d_bey_rev <- whep::diagnose_grass_shortage(
    res_bey_rev,
    rev_df(nat),
    rev_df(ga)
  )
  expect_equal(d_bey_rev, d_bey, tolerance = 1e-12)
})

test_that(".apply_grass_shortage handles 0-row, no-grass, NULL/negative/duplicate availability, and edge types", {
  # 0-row result returns 0 rows cleanly across all methods.
  empty_res <- whep:::.empty_redistribute_result()
  ga <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2010L, "IND-1949-2025", "75.25_25.25",  40,
    2010L, "IND-1949-2025", "76.25_25.25",  50
  )
  for (m in c("drop", "polity_room", "polity_room_and_beyond")) {
    out_0 <- whep:::.apply_grass_shortage(empty_res, ga, method = m)
    expect_identical(nrow(out_0), 0L)
  }

  # .stamp_grass_shortage works on 0-row and non-empty tibbles and aborts on bogus method.
  st_0 <- whep:::.stamp_grass_shortage(empty_res, "polity_room")
  expect_identical(nrow(st_0), 0L)
  expect_true("method_grass_shortage" %in% names(st_0))
  expect_error(
    whep:::.stamp_grass_shortage(empty_res, "bad_method"),
    class = "rlang_error"
  )

  # Non-grass-only rows are returned untouched.
  non_grass <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality,  ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2010L, "IND-1949-2025", "75.25_25.25",  "Pigs",              2511L,          "crops",     "high_quality", 100,          60,           0.6,             "3_concentrates_capped", 2511L,           "75.25_25.25",       TRUE
  )
  expect_identical(
    whep:::.apply_grass_shortage(non_grass, ga, "polity_room_and_beyond"),
    non_grass
  )

  # Border grazing already covering 100% of unmet demand produces zero new rows.
  full_border <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,         ~requested_item, ~source_compartment, ~fixed_demand,
    2010L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          40,           0.4,             "6_grassland_unlimited",  NA_integer_,     "75.25_25.25",       TRUE,
    2010L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       0,            60,           NA_real_,        "8_grass_border_grazing", NA_integer_,     "76.25_25.25",       TRUE
  )
  out_fb <- whep:::.apply_grass_shortage(
    full_border,
    ga,
    "polity_room_and_beyond"
  )
  expect_identical(nrow(out_fb), nrow(full_border))

  # NULL or 0-row or negative grass_availability: polity_room adds 0 rows,
  # polity_room_and_beyond books full unmet gap onto animals' own cell.
  one_short <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand, ~method_feed_eligibility,
    2010L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          40,           0.4,             "6_grassland_unlimited", NA_integer_,     "75.25_25.25",       TRUE,          NA_character_,
    2010L, "IND-1949-2025", "76.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       20,           20,           1.0,             "6_grassland_unlimited", NA_integer_,     "76.25_25.25",       TRUE,          "feed_table"
  )
  ga_neg <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2010L, "IND-1949-2025", "75.25_25.25",  -50,
    2010L, "IND-1949-2025", "76.25_25.25",  -10
  )
  for (ga_case in list(NULL, ga[0L, ], ga_neg)) {
    pr_c <- whep:::.apply_grass_shortage(one_short, ga_case, "polity_room")
    expect_identical(nrow(pr_c), nrow(one_short))
    prb_c <- whep:::.apply_grass_shortage(
      one_short,
      ga_case,
      "polity_room_and_beyond"
    )
    bey <- prb_c[prb_c$hierarchy_level == "10_grass_beyond_estimate", ]
    expect_identical(nrow(bey), 1L)
    expect_equal(bey$intake_dm_t, 60, tolerance = 1e-9)
    # Leading NA in method_feed_eligibility still picks first non-NA value.
    expect_identical(bey$method_feed_eligibility, "feed_table")
  }

  # Duplicate grass_availability rows are summed; NA sub_territory rows dropped;
  # 0-row border_donated works; double year type is preserved.
  ga_dup <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~grass_avail_dm_t,
    2010L, "IND-1949-2025", "75.25_25.25",  40,
    2010L, "IND-1949-2025", "76.25_25.25",  35,
    2010L, "IND-1949-2025", "76.25_25.25",  15,
    2010L, "IND-1949-2025", NA_character_,  9999
  )
  bd_empty <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    donated = numeric()
  )
  out_dup <- whep:::.apply_grass_shortage(
    dplyr::mutate(one_short, year = as.double(.data$year)),
    ga_dup,
    "polity_room",
    border_donated = bd_empty
  )
  expect_identical(typeof(out_dup$year), "double")
  room_d <- out_dup[out_dup$hierarchy_level == "9_grass_polity_room", ]
  expect_equal(sum(room_d$intake_dm_t), 30, tolerance = 1e-9)

  # NA demand_dm_t or NA scaling_factor produces zero unmet without NA corruption.
  na_dem <- one_short
  na_dem$demand_dm_t[1L] <- NA_real_
  expect_identical(
    nrow(whep:::.apply_grass_shortage(na_dem, ga, "polity_room_and_beyond")),
    nrow(na_dem)
  )
  na_sf <- one_short
  na_sf$scaling_factor[1L] <- NA_real_
  expect_identical(
    nrow(whep:::.apply_grass_shortage(na_sf, ga, "polity_room_and_beyond")),
    nrow(na_sf)
  )

  # Schema errors on malformed grass_availability in .apply_grass_shortage.
  expect_error(
    whep:::.apply_grass_shortage(
      one_short,
      dplyr::select(ga, -"sub_territory"),
      "polity_room"
    ),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep:::.apply_grass_shortage(
      one_short,
      dplyr::select(ga, -"grass_avail_dm_t"),
      "polity_room"
    ),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep:::.apply_grass_shortage(one_short, ga, "not_a_method"),
    class = "rlang_error"
  )

  # Restricted grass_availability alone propagates restricted provenance across all modes.
  ga_res <- whep:::.mark_restricted_derived(ga)
  for (m in c("drop", "polity_room", "polity_room_and_beyond")) {
    out_r <- whep:::.apply_grass_shortage(one_short, ga_res, method = m)
    expect_identical(whep::whep_data_access(out_r), "restricted")
  }
  expect_identical(
    whep::whep_data_access(
      whep:::.apply_grass_shortage(one_short, ga, "polity_room_and_beyond")
    ),
    "unknown"
  )
})

test_that("diagnose_grass_shortage handles 0-row local + national, polity keys, data.table, and provenance", {
  # 0-row local_intake (redistribute and cbs) with non-empty national_intake
  # surfaces the full national shortage.
  nat <- tibble::tribble(
    ~year, ~polity_code,    ~intake_dm_t,
    2010L, "IND-1949-2025", 125
  )
  d_0red <- whep::diagnose_grass_shortage(
    whep:::.empty_redistribute_result(),
    national_intake = nat
  )
  expect_identical(nrow(d_0red), 1L)
  expect_equal(d_0red$total_intake_dm_t, 0)
  expect_equal(d_0red$national_intake_dm_t, 125)
  expect_equal(d_0red$shortage_vs_national_dm_t, 125)
  expect_true(is.na(d_0red$total_demand_dm_t))

  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    feed_type = character(),
    intake_dry_matter = numeric()
  )
  d_0cbs <- whep::diagnose_grass_shortage(empty_cbs, national_intake = nat)
  expect_identical(nrow(d_0cbs), 1L)
  expect_equal(d_0cbs$shortage_vs_national_dm_t, 125)

  # Non-grass-only inputs (both redistribute and cbs) + 0-row optional tables.
  red_ng <- tibble::tribble(
    ~year, ~area_code, ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality,  ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,
    2010L, 203L,       "-3.75_40.25",  "Pigs",              2511L,          "crops",     "high_quality", 100,          0,            0,               "3_concentrates_capped",
    2010L, 203L,       "-3.75_40.25",  "Pigs",              2514L,          "crops",     "high_quality", 50,           50,           1.0,             "3_concentrates_capped"
  )
  d_ng <- whep::diagnose_grass_shortage(red_ng)
  expect_identical(d_ng$polity_code, "ESP-1800-2025")
  expect_equal(d_ng$total_demand_dm_t, 150)
  expect_equal(d_ng$total_intake_dm_t, 50)
  expect_equal(d_ng$grass_demand_dm_t, 0)
  expect_equal(d_ng$total_grass_intake_dm_t, 0)
  expect_true(is.na(d_ng$method_grass_shortage))

  cbs_ng <- tibble::tribble(
    ~year, ~reporting_polity_code, ~feed_type, ~intake_dry_matter,
    2010L, "ESP-1800-2025",        "crops",    75
  )
  expect_no_warning(
    d_cng <- whep::diagnose_grass_shortage(
      cbs_ng,
      national_intake = nat[0L, ],
      grass_availability = tibble::tibble(
        year = integer(),
        polity_code = character(),
        grass_avail_dm_t = numeric()
      )
    )
  )
  expect_identical(d_cng$polity_code, "ESP-1800-2025")
  expect_equal(d_cng$total_intake_dm_t, 75)
  expect_equal(d_cng$total_grass_intake_dm_t, 0)
  expect_true(is.na(d_cng$national_intake_dm_t))
  expect_true(is.na(d_cng$grass_avail_dm_t))

  # All-NA polity_code falls back to populated territory; all-missing aborts.
  fallback_key <- tibble::tribble(
    ~year, ~polity_code, ~territory,      ~feed_type, ~intake_dry_matter,
    2010L, NA_character_, "IND-1949-2025", "grass",    45
  )
  expect_identical(
    whep::diagnose_grass_shortage(fallback_key)$polity_code,
    "IND-1949-2025"
  )

  # data.table inputs stay immutable and return clean tibbles without selfref.
  loc_dt <- data.table::data.table(
    year = 2010L,
    territory = "IND-1949-2025",
    sub_territory = "75.25_25.25",
    livestock_category = "Cattle_meat",
    item_cbs_code = NA_integer_,
    feed_group = "grass",
    feed_quality = "grass",
    demand_dm_t = 100,
    intake_dm_t = 40,
    scaling_factor = 0.4,
    hierarchy_level = "6_grassland_unlimited",
    requested_item = NA_integer_,
    source_compartment = "75.25_25.25",
    fixed_demand = TRUE,
    method_grass_shortage = "polity_room"
  )
  ga_dt <- data.table::data.table(
    year = 2010L,
    territory = "IND-1949-2025",
    sub_territory = c("75.25_25.25", "76.25_25.25"),
    grass_avail_dm_t = c(40, 30)
  )
  nat_dt <- data.table::as.data.table(nat)
  loc_snap <- data.table::copy(loc_dt)
  ga_snap <- data.table::copy(ga_dt)
  nat_snap <- data.table::copy(nat_dt)

  d_dt <- whep::diagnose_grass_shortage(loc_dt, nat_dt, ga_dt)
  expect_identical(loc_dt, loc_snap)
  expect_identical(ga_dt, ga_snap)
  expect_identical(nat_dt, nat_snap)
  expect_s3_class(d_dt, "tbl_df")
  expect_null(attr(d_dt, ".internal.selfref"))

  ap_dt <- whep:::.apply_grass_shortage(
    loc_dt,
    ga_dt,
    "polity_room_and_beyond"
  )
  expect_identical(loc_dt, loc_snap)
  expect_identical(ga_dt, ga_snap)
  expect_s3_class(ap_dt, "tbl_df")
  expect_null(attr(ap_dt, ".internal.selfref"))

  # Restricted provenance propagates from national_intake or grass_availability alone
  # (including 0-row local_intake), while public inputs stay "unknown".
  nat_r <- whep:::.mark_restricted_derived(nat)
  ga_r <- whep:::.mark_restricted_derived(tibble::as_tibble(ga_dt))
  expect_identical(
    whep::whep_data_access(
      whep::diagnose_grass_shortage(tibble::as_tibble(loc_dt), nat_r)
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep::diagnose_grass_shortage(
        tibble::as_tibble(loc_dt),
        grass_availability = ga_r
      )
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep::diagnose_grass_shortage(
        whep:::.empty_redistribute_result(),
        grass_availability = ga_r
      )
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep::diagnose_grass_shortage(tibble::as_tibble(loc_dt), nat)
    ),
    "unknown"
  )

  # Additional schema abort paths: non-df optional args, missing polity key on 0-row/non-empty.
  expect_error(
    whep::diagnose_grass_shortage(cbs_ng, national_intake = "bad"),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep::diagnose_grass_shortage(cbs_ng, grass_availability = "bad"),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep::diagnose_grass_shortage(
      tibble::tibble(
        year = integer(),
        feed_type = character(),
        intake_dry_matter = numeric()
      )
    ),
    class = "whep_grass_shortage_schema"
  )
  expect_error(
    whep::diagnose_grass_shortage(
      tibble::tibble(
        year = 2010L,
        polity_code = NA_character_,
        feed_type = "grass",
        intake_dry_matter = 10
      )
    ),
    class = "whep_grass_shortage_schema"
  )
})

test_that("BUG-GS-1: non-finite grass_avail_dm_t aborts instead of losing unmet grass", {
  res_gap <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code, ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor, ~hierarchy_level,        ~requested_item, ~source_compartment, ~fixed_demand,
    2010L, "IND-1949-2025", "75.25_25.25",  "Cattle_meat",       NA_integer_,    "grass",     "grass",       100,          40,           0.4,             "6_grassland_unlimited", NA_integer_,     "75.25_25.25",       TRUE
  )
  for (bad_val in c(Inf, -Inf, NaN)) {
    ga_bad <- tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
      2010L, "IND-1949-2025", "75.25_25.25",  40,
      2010L, "IND-1949-2025", "76.25_25.25",  bad_val
    )
    expect_error(
      whep:::.apply_grass_shortage(res_gap, ga_bad, "polity_room_and_beyond"),
      class = "whep_grass_shortage_schema"
    )
    expect_error(
      whep:::.apply_grass_shortage(res_gap, ga_bad, "polity_room"),
      class = "whep_grass_shortage_schema"
    )
    expect_error(
      whep::diagnose_grass_shortage(res_gap, grass_availability = ga_bad),
      class = "whep_grass_shortage_schema"
    )
  }
})

test_that("BUG-GS-2: .apply_grass_shortage returns clean tibble on every early-return path", {
  dt_base <- data.table::data.table(
    year = 2010L,
    territory = "IND-1949-2025",
    sub_territory = "75.25_25.25",
    livestock_category = "Cattle_meat",
    item_cbs_code = NA_integer_,
    feed_group = "grass",
    feed_quality = "grass",
    demand_dm_t = 100,
    intake_dm_t = 40,
    scaling_factor = 0.4,
    hierarchy_level = "6_grassland_unlimited"
  )
  dt_nograss <- data.table::data.table(
    year = 2010L,
    territory = "IND-1949-2025",
    sub_territory = "75.25_25.25",
    livestock_category = "Pigs",
    item_cbs_code = 2511L,
    feed_group = "crops",
    feed_quality = "high_quality",
    demand_dm_t = 100,
    intake_dm_t = 60,
    scaling_factor = 0.6,
    hierarchy_level = "3_concentrates_capped"
  )
  dt_met <- data.table::copy(dt_base)
  dt_met[, c("intake_dm_t", "scaling_factor") := list(100, 1.0)]
  ga_none <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
    2010L, "IND-1949-2025", "75.25_25.25",  40
  )

  cases <- list(
    list(dt = dt_base, ga = NULL, method = "drop"),
    list(dt = dt_base[0L], ga = ga_none, method = "polity_room"),
    list(dt = dt_nograss, ga = ga_none, method = "polity_room_and_beyond"),
    list(dt = dt_met, ga = ga_none, method = "polity_room_and_beyond"),
    list(dt = dt_base, ga = ga_none, method = "polity_room")
  )
  for (cs in cases) {
    snap <- data.table::copy(cs$dt)
    out <- whep:::.apply_grass_shortage(cs$dt, cs$ga, method = cs$method)
    expect_identical(cs$dt, snap)
    expect_s3_class(out, "tbl_df")
    expect_false(data.table::is.data.table(out))
    expect_null(attr(out, ".internal.selfref"))
  }
})
