# Offline tests for subnational livestock species-group assembly rules and
# drop diagnostics (#1340).

# Combined fixture mirroring the three real livestock families in #1340:
# - France (`admin-stats-france-livestock`): value rows with multi-member
#   `sheep_goats` (976 + 1016), multi-member `poultry` (1068 + 1079), and
#   single-member `cattle_dairy` (960).
# - Latin America (`admin-stats-latam`): shares-only rows with multi-member
#   `sheep_goats` (ARG: 2 units x 2 species, shares sum to 1 per item),
#   multi-member `equines` (ARG: 2 units x 3 species), mixed single/multi unit
#   `sheep_goats` (CHL: U1 has Sheep + Goats, U2 has Sheep only, shares sum to
#   1 per item), single-member `equines` (BRA: 2 units of Horses), unmapped
#   `1181` Bees (MEX), and a crop row (`661` Cocoa beans).
# - Australia (`admin-stats-australia`): unmapped `866` Cattle, unmapped `1034`
#   Pigs, uncoded `NA` Dairy cattle and Meat cattle, mapped `976` Sheep and
#   `1096` Horses, and a crop row (`15` Wheat).
livestock_combined_fixture <- function() {
  tibble::tribble(
    ~source, ~source_native_id, ~source_native_name, ~item_code, ~item_name,
    ~quantity, ~indicator_used, ~year, ~value, ~share, ~tier, ~grain,
    ~nuts_version, ~source_id, ~source_version, ~recorded_at,
    ~treatment_value, ~value_flag, ~iso3,
    # France: multi-member sheep_goats (2 units x 2 species) + poultry (1 unit
    # x 2 species) + single-member cattle_dairy (1 unit)
    "admin-stats-france-livestock", "FRA-01", "Ain", "976", "Sheep",
    "heads", NA_character_, 2000L, 100, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-france-livestock", "v1",
    "2026-09-03T00:00:00Z", "observed", "flag_a", "FRA",
    "admin-stats-france-livestock", "FRA-01", "Ain", "1016", "Goats",
    "heads", NA_character_, 2000L, 50, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-france-livestock", "v1",
    "2026-09-03T00:00:00Z", "reconstructed", "flag_b", "FRA",
    "admin-stats-france-livestock", "FRA-02", "Aisne", "976", "Sheep",
    "heads", NA_character_, 2000L, 200, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-france-livestock", "v1",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "FRA",
    "admin-stats-france-livestock", "FRA-02", "Aisne", "1016", "Goats",
    "heads", NA_character_, 2000L, 25, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-france-livestock", "v1",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "FRA",
    "admin-stats-france-livestock", "FRA-01", "Ain", "1068", "Ducks",
    "heads", NA_character_, 2000L, 300, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-france-livestock", "v1",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "FRA",
    "admin-stats-france-livestock", "FRA-01", "Ain", "1079", "Turkeys",
    "heads", NA_character_, 2000L, 450, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-france-livestock", "v1",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "FRA",
    "admin-stats-france-livestock", "FRA-01", "Ain", "960", "Cattle, dairy",
    "heads", NA_character_, 2000L, 5000, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-france-livestock", "v1",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "FRA",
    # Latin America: ARG sheep_goats (multi-member shares)
    "admin-stats-latam", "ARG-BA", "Buenos Aires", "976", "Sheep",
    "heads", NA_character_, 2000L, NA_real_, 0.60, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-CB", "Cordoba", "976", "Sheep",
    "heads", NA_character_, 2000L, NA_real_, 0.40, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-BA", "Buenos Aires", "1016", "Goats",
    "heads", NA_character_, 2000L, NA_real_, 0.25, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-CB", "Cordoba", "1016", "Goats",
    "heads", NA_character_, 2000L, NA_real_, 0.75, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    # Latin America: ARG equines (3 members on 2 units)
    "admin-stats-latam", "ARG-BA", "Buenos Aires", "1096", "Horses",
    "heads", NA_character_, 2000L, NA_real_, 0.70, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-CB", "Cordoba", "1096", "Horses",
    "heads", NA_character_, 2000L, NA_real_, 0.30, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-BA", "Buenos Aires", "1107", "Asses",
    "heads", NA_character_, 2000L, NA_real_, 0.45, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-CB", "Cordoba", "1107", "Asses",
    "heads", NA_character_, 2000L, NA_real_, 0.55, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-BA", "Buenos Aires", "1110", "Mules",
    "heads", NA_character_, 2000L, NA_real_, 0.20, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    "admin-stats-latam", "ARG-CB", "Cordoba", "1110", "Mules",
    "heads", NA_character_, 2000L, NA_real_, 0.80, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "ARG",
    # Latin America: CHL mixed unit-year (U1 has Sheep + Goats, U2 Sheep only)
    "admin-stats-latam", "CHL-N", "North", "976", "Sheep",
    "heads", NA_character_, 2000L, NA_real_, 0.35, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "CHL",
    "admin-stats-latam", "CHL-N", "North", "1016", "Goats",
    "heads", NA_character_, 2000L, NA_real_, 1.00, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "CHL",
    "admin-stats-latam", "CHL-S", "South", "976", "Sheep",
    "heads", NA_character_, 2000L, NA_real_, 0.65, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "CHL",
    # Latin America: BRA single-member equines (Horses only)
    "admin-stats-latam", "BRA-SP", "Sao Paulo", "1096", "Horses",
    "heads", NA_character_, 2000L, NA_real_, 0.55, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "BRA",
    "admin-stats-latam", "BRA-MG", "Minas Gerais", "1096", "Horses",
    "heads", NA_character_, 2000L, NA_real_, 0.45, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "BRA",
    # Latin America: MEX unmapped Bees (1181) + BOL crop row
    "admin-stats-latam", "MEX-JAL", "Jalisco", "1181", "Bees",
    "heads", NA_character_, 2000L, NA_real_, 0.60, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "MEX",
    "admin-stats-latam", "MEX-YUC", "Yucatan", "1181", "Bees",
    "heads", NA_character_, 2000L, NA_real_, 0.40, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "MEX",
    "admin-stats-latam", "BOL-LPZ", "La Paz", "661", "Cocoa beans",
    "area", "area_harvested", 2000L, NA_real_, 1.00, 3L, "admin1",
    NA_character_, "admin-stats-latam", "2026-05-21",
    "2026-09-03T00:00:00Z", "reconstructed", NA_character_, "BOL",
    # Australia: 866 Cattle, 1034 Pigs, NA Dairy/Meat cattle, mapped Sheep &
    # Horses, plus a crop row
    "admin-stats-australia", "AUS-NSW", "New South Wales", "866", "Cattle",
    "heads", NA_character_, 2000L, 6000, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-VIC", "Victoria", "866", "Cattle",
    "heads", NA_character_, 2001L, 4200, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-NSW", "New South Wales", "1034", "Pigs",
    "heads", NA_character_, 2000L, 750, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-VIC", "Victoria", "1034", "Pigs",
    "heads", NA_character_, 2001L, 500, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-NSW", "New South Wales", NA_character_,
    "Dairy cattle", "heads", NA_character_, 2000L, 1200, NA_real_, 2L,
    "admin1", NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-NSW", "New South Wales", NA_character_,
    "Meat cattle", "heads", NA_character_, 2000L, 4800, NA_real_, 2L,
    "admin1", NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-NSW", "New South Wales", "976", "Sheep",
    "heads", NA_character_, 2000L, 35000, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-NSW", "New South Wales", "1096", "Horses",
    "heads", NA_character_, 2000L, 200, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS",
    "admin-stats-australia", "AUS-NSW", "New South Wales", "15", "Wheat",
    "area", "area_harvested", 2000L, 3200000, NA_real_, 2L, "admin1",
    NA_character_, "admin-stats-australia", "ABS",
    "2026-09-03T00:00:00Z", "observed", NA_character_, "AUS"
  )
}

# Pre-edit legacy reference logic from `inst/scripts/prepare_admin_shares_pin.R`
# (commit 7bc76136 / f8533ccc), frozen here so tests prove bit-for-bit parity
# on both source checkout and built tarball.
legacy_reference_assemble <- function(staged) {
  path <- system.file("extdata", "livestock_mapping.csv", package = "whep")
  map <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  ) |>
    dplyr::distinct(.data$item_code, .data$species_group)

  rows <- staged
  heads <- !is.na(rows$quantity) & rows$quantity == "heads"
  rows$species_group <- NA_character_
  rows$species_group[heads] <- map$species_group[
    match(rows$item_code[heads], map$item_code)
  ]
  rows$indicator_used[heads] <- "head_count"
  rows$item_code[heads] <- NA_character_
  unnamed <- heads & is.na(rows$species_group)
  rows <- rows[!unnamed, ]

  livestock <- !is.na(rows$species_group)
  keep <- setdiff(
    names(rows),
    c("value", "share", "value_flag", "treatment_value")
  )
  lv <- dplyr::mutate(
    rows[livestock, ],
    n_members = dplyr::n(),
    .by = dplyr::all_of(keep)
  )
  multi <- lv$n_members > 1L
  unweighable <- multi & is.na(lv$value)
  join_flags <- function(flags) {
    kept <- unique(flags[!is.na(flags) & nzchar(flags)])
    if (length(kept) == 0L) {
      NA_character_
    } else {
      stringr::str_c(sort(kept), collapse = "; ")
    }
  }
  join_treat <- function(values) {
    if (length(values) == 0L) {
      return(NA_character_)
    }
    if (any(values %in% "reconstructed")) {
      return("reconstructed")
    }
    if (anyNA(values)) {
      return(NA_character_)
    }
    "observed"
  }
  summed <- lv[multi & !unweighable, ] |>
    dplyr::summarise(
      value = sum(.data$value),
      share = NA_real_,
      value_flag = join_flags(.data$value_flag),
      treatment_value = join_treat(.data$treatment_value),
      .by = dplyr::all_of(keep)
    )
  single <- lv[!multi, setdiff(names(lv), "n_members")]
  out <- dplyr::bind_rows(rows[!livestock, ], single, summed)
  list(
    rows = out[, names(rows)],
    dropped_unmapped = sum(unnamed),
    merged = sum(multi & !unweighable) - nrow(summed),
    dropped_share = sum(unweighable)
  )
}

assert_conservation <- function(res) {
  c_in <- res$counts
  diag <- res$diagnostics
  expect_equal(
    c_in$livestock_out + c_in$dropped_total + c_in$merged_species_member,
    c_in$livestock_in
  )
  expect_equal(
    c_in$rows_out + c_in$dropped_total + c_in$merged_species_member,
    c_in$rows_in
  )
  expect_equal(
    c_in$livestock_kept_unmerged + sum(diag$n_rows),
    c_in$livestock_in
  )
  expect_equal(
    sum(diag$n_rows[diag$drop_reason != "merged_into_species_group"]),
    c_in$dropped_total
  )
  expect_equal(
    sum(diag$n_rows[diag$drop_reason == "merged_into_species_group"]),
    c_in$livestock_merged_in
  )
}

test_that("legacy defaults match pre-edit prepare_admin_shares_pin.R bit-for-bit", {
  fixture <- livestock_combined_fixture()
  staged_no_name <- dplyr::select(fixture, -"item_name")

  legacy <- legacy_reference_assemble(staged_no_name)
  actual <- whep::assemble_admin_livestock(staged_no_name)

  expect_identical(actual$rows, legacy$rows)
  expect_equal(actual$counts$dropped_unmapped, legacy$dropped_unmapped)
  expect_equal(actual$counts$merged_species_member, legacy$merged)
  expect_equal(actual$counts$dropped_species_share, legacy$dropped_share)
  assert_conservation(actual)

  # Adding `item_name` for diagnostics does not alter assembled values or keys.
  with_name <- whep::assemble_admin_livestock(fixture)
  expect_identical(dplyr::select(with_name$rows, -"item_name"), legacy$rows)
  assert_conservation(with_name)

  # France sums: Ain sheep_goats = 100 + 50, Aisne = 200 + 25, poultry = 750.
  fra <- dplyr::filter(
    with_name$rows,
    .data$source == "admin-stats-france-livestock"
  )
  expect_equal(nrow(fra), 4L)
  ain_sg <- dplyr::filter(
    fra,
    .data$source_native_id == "FRA-01",
    .data$species_group == "sheep_goats"
  )
  expect_equal(ain_sg$value, 150)
  expect_equal(ain_sg$value_flag, "flag_a; flag_b")
  expect_equal(ain_sg$treatment_value, "reconstructed")

  # Australia under legacy drops 866, 1034, and uncoded dairy/meat cattle.
  aus_lv <- dplyr::filter(
    with_name$rows,
    .data$source == "admin-stats-australia",
    !is.na(.data$species_group)
  )
  expect_setequal(aus_lv$species_group, c("sheep_goats", "equines"))
  expect_false("pigs" %in% aus_lv$species_group)
  expect_false(any(grepl("^cattle", aus_lv$species_group)))
})

test_that("keep_item preserves item-level rows and LatAm unit-sum shares", {
  fixture <- livestock_combined_fixture()

  kept <- whep::assemble_admin_livestock(
    fixture,
    group_policy = "keep_item",
    multi_member_share_policy = "keep_item"
  )
  assert_conservation(kept)
  expect_equal(kept$counts$merged_species_member, 0L)
  expect_equal(kept$counts$dropped_species_share, 0L)

  # France keeps Sheep (976) and Goats (1016) separate without summing.
  fra <- dplyr::filter(
    kept$rows,
    .data$source == "admin-stats-france-livestock"
  )
  expect_equal(nrow(fra), 7L)
  expect_setequal(
    fra$item_code[
      fra$source_native_id == "FRA-01" &
        fra$species_group == "sheep_goats"
    ],
    c("976", "1016")
  )
  expect_equal(
    fra$value[fra$source_native_id == "FRA-01" & fra$item_code == "976"],
    100
  )
  expect_equal(
    fra$value[fra$source_native_id == "FRA-01" & fra$item_code == "1016"],
    50
  )

  # LatAm retains all 15 mapped head rows (ARG sheep_goats + equines, CHL
  # mixed unit-year sheep_goats, BRA single-member horses) with sum(share) == 1.
  latam_lv <- dplyr::filter(
    kept$rows,
    .data$source == "admin-stats-latam",
    !is.na(.data$species_group)
  )
  expect_equal(nrow(latam_lv), 15L)
  expect_true(all(is.na(latam_lv$value)))
  expect_false(anyNA(latam_lv$item_code))

  share_sums <- latam_lv |>
    dplyr::summarise(
      total_share = sum(.data$share),
      .by = c("source", "iso3", "year", "species_group", "item_code")
    )
  expect_equal(
    share_sums$total_share,
    rep(1, nrow(share_sums)),
    tolerance = 1e-12
  )
})

test_that("sum_group with multi_member_share_policy = keep_item is orthogonal", {
  fixture <- livestock_combined_fixture()

  mixed <- whep::assemble_admin_livestock(
    fixture,
    group_policy = "sum_group",
    multi_member_share_policy = "keep_item"
  )
  assert_conservation(mixed)

  # France value groups are still summed (3 merged away: 2 sheep_goats + 1 poultry).
  expect_equal(mixed$counts$merged_species_member, 3L)
  expect_equal(mixed$counts$dropped_species_share, 0L)

  # CHL mixed unit-year keeps item_code on both CHL-N and CHL-S Sheep so
  # sum(share) == 1 holds without splitting across coded vs NA keys.
  chl_sheep <- dplyr::filter(
    mixed$rows,
    .data$iso3 == "CHL",
    .data$item_code == "976"
  )
  expect_equal(nrow(chl_sheep), 2L)
  expect_equal(sum(chl_sheep$share), 1, tolerance = 1e-12)

  # Reverse off-diagonal: keep_item values + drop multi-member shares.
  rev_mixed <- whep::assemble_admin_livestock(
    fixture,
    group_policy = "keep_item",
    multi_member_share_policy = "drop"
  )
  assert_conservation(rev_mixed)
  expect_equal(rev_mixed$counts$merged_species_member, 0L)
  expect_equal(rev_mixed$counts$dropped_species_share, 12L)
})

test_that("unmapped_code_policy opt-ins recover 1034 pigs and 866 cattle_total", {
  fixture <- livestock_combined_fixture()

  pigs_only <- whep::assemble_admin_livestock(
    fixture,
    unmapped_code_policy = "map_pigs_1034"
  )
  assert_conservation(pigs_only)
  aus_pigs <- dplyr::filter(
    pigs_only$rows,
    .data$source == "admin-stats-australia",
    .data$species_group == "pigs"
  )
  expect_equal(nrow(aus_pigs), 2L)
  expect_equal(sort(aus_pigs$value), c(500, 750))
  # 866 Cattle is NOT guessed as dairy or non-dairy under map_pigs_1034.
  expect_false(any(grepl(
    "^cattle",
    pigs_only$rows$species_group[
      pigs_only$rows$source == "admin-stats-australia"
    ]
  )))
  expect_true("866" %in% pigs_only$diagnostics$item_code)
  expect_false("1034" %in% pigs_only$diagnostics$item_code)
  # Bees (1181) and uncoded Dairy/Meat cattle stay logged drops.
  expect_true("1181" %in% pigs_only$diagnostics$item_code)
  expect_setequal(
    pigs_only$diagnostics$item_name[
      pigs_only$diagnostics$drop_reason == "missing_item_code"
    ],
    c("Dairy cattle", "Meat cattle")
  )

  pigs_and_cattle <- whep::assemble_admin_livestock(
    fixture,
    unmapped_code_policy = "map_pigs_and_cattle_total"
  )
  assert_conservation(pigs_and_cattle)
  aus_cattle <- dplyr::filter(
    pigs_and_cattle$rows,
    .data$source == "admin-stats-australia",
    .data$species_group == "cattle_total"
  )
  expect_equal(nrow(aus_cattle), 2L)
  expect_equal(sort(aus_cattle$value), c(4200, 6000))
  expect_false("866" %in% pigs_and_cattle$diagnostics$item_code)
  expect_false("1034" %in% pigs_and_cattle$diagnostics$item_code)
  # Bees and uncoded rows still stay dropped and audited.
  expect_equal(
    pigs_and_cattle$diagnostics$item_code[
      pigs_and_cattle$diagnostics$drop_reason == "unmapped_item_code"
    ],
    "1181"
  )
  expect_equal(
    sum(pigs_and_cattle$diagnostics$n_rows[
      pigs_and_cattle$diagnostics$drop_reason == "missing_item_code"
    ]),
    2L
  )
})

test_that("diagnose_admin_livestock_drops reports exact polities, reasons, and counts", {
  fixture <- livestock_combined_fixture()
  diag <- whep::diagnose_admin_livestock_drops(fixture)

  expect_named(
    diag,
    c(
      "source_family",
      "polity_code",
      "item_code",
      "item_name",
      "species_group",
      "drop_reason",
      "n_rows",
      "n_units",
      "year_min",
      "year_max"
    )
  )

  # Australia drops: 866 Cattle (2 rows, 2 units, 2000-2001), 1034 Pigs (2 rows),
  # NA Dairy cattle (1 row), NA Meat cattle (1 row) under AUS-1901-2025.
  aus_diag <- dplyr::filter(
    diag,
    .data$source_family == "admin-stats-australia"
  )
  expect_true(all(aus_diag$polity_code == "AUS-1901-2025"))
  cattle_row <- dplyr::filter(aus_diag, .data$item_code == "866")
  expect_equal(cattle_row$drop_reason, "unmapped_item_code")
  expect_equal(cattle_row$n_rows, 2L)
  expect_equal(cattle_row$n_units, 2L)
  expect_equal(cattle_row$year_min, 2000L)
  expect_equal(cattle_row$year_max, 2001L)

  # France merges: Sheep (2), Goats (2), Ducks (1), Turkeys (1) under FRA-1919-2025.
  fra_diag <- dplyr::filter(
    diag,
    .data$source_family == "admin-stats-france-livestock"
  )
  expect_true(all(fra_diag$polity_code == "FRA-1919-2025"))
  expect_true(all(fra_diag$drop_reason == "merged_into_species_group"))
  expect_setequal(fra_diag$item_code, c("976", "1016", "1068", "1079"))
  expect_equal(sum(fra_diag$n_rows), 6L)

  # LatAm drops: ARG sheep_goats (4) + equines (6), CHL sheep_goats on CHL-N (2),
  # and MEX 1181 Bees (2).
  latam_diag <- dplyr::filter(diag, .data$source_family == "admin-stats-latam")
  expect_setequal(
    unique(latam_diag$polity_code),
    c("ARG-1902-2025", "CHL-1902-2025", "MEX-1848-2025")
  )
  expect_equal(
    sum(latam_diag$n_rows[
      latam_diag$drop_reason == "multi_member_share_dropped"
    ]),
    12L
  )
  expect_equal(
    sum(latam_diag$n_rows[latam_diag$drop_reason == "unmapped_item_code"]),
    2L
  )
})

test_that("raw read_admin_family() shapes work without inventing value columns", {
  latam_raw <- tibble::tibble(
    source = "admin-stats-latam",
    source_native_unit_id = c("ARG-BA", "ARG-CB", "ARG-BA", "ARG-CB"),
    source_native_unit_name = c(
      "Buenos Aires",
      "Cordoba",
      "Buenos Aires",
      "Cordoba"
    ),
    source_native_item_code = c("976", "976", "1016", "1016"),
    source_native_item_name = c("Sheep", "Sheep", "Goats", "Goats"),
    indicator_used = NA_character_,
    quantity = "heads",
    year = 2000L,
    share = c(0.6, 0.4, 0.3, 0.7),
    value_unit = "heads",
    value_flag = NA_character_,
    grain = "admin1",
    nuts_version = NA_character_,
    source_version = "2026-05-21",
    recorded_at = "2026-09-03T00:00:00Z"
  )

  res_drop <- whep::assemble_admin_livestock(latam_raw)
  expect_false("value" %in% names(res_drop$rows))
  expect_equal(nrow(res_drop$rows), 0L)
  expect_equal(res_drop$counts$dropped_species_share, 4L)
  assert_conservation(res_drop)

  res_keep <- whep::assemble_admin_livestock(
    latam_raw,
    group_policy = "keep_item",
    multi_member_share_policy = "keep_item"
  )
  expect_false("value" %in% names(res_keep$rows))
  expect_equal(nrow(res_keep$rows), 4L)
  expect_setequal(res_keep$rows$source_native_item_code, c("976", "1016"))
  assert_conservation(res_keep)
})

test_that("edge cases and input validation abort with classed errors", {
  # Empty and crop-only inputs return typed 0-row diagnostics.
  empty <- livestock_combined_fixture()[0L, ]
  res_empty <- whep::assemble_admin_livestock(empty)
  expect_equal(nrow(res_empty$rows), 0L)
  expect_equal(nrow(res_empty$diagnostics), 0L)
  expect_equal(res_empty$counts$livestock_in, 0L)

  crops_only <- dplyr::filter(
    livestock_combined_fixture(),
    .data$quantity != "heads"
  )
  res_crops <- whep::assemble_admin_livestock(crops_only)
  expect_equal(nrow(res_crops$rows), nrow(crops_only))
  expect_equal(nrow(res_crops$diagnostics), 0L)
  expect_true(all(is.na(res_crops$rows$species_group)))

  # Native polity_code column is trusted directly.
  polity_native <- tibble::tibble(
    source_family = "custom-family",
    polity_code = "ESP-1800-2025",
    item_code = "1181",
    item_name = "Bees",
    indicator_used = "head_count",
    year = 2010L,
    value = 42
  )
  diag_native <- whep::diagnose_admin_livestock_drops(polity_native)
  expect_equal(diag_native$polity_code, "ESP-1800-2025")
  expect_equal(diag_native$source_family, "custom-family")
  expect_equal(diag_native$n_rows, 1L)

  # Validation aborts cleanly.
  expect_error(
    whep::assemble_admin_livestock(list(a = 1)),
    class = "whep_error_admin_livestock_input"
  )
  expect_error(
    whep::assemble_admin_livestock(tibble::tibble(year = 2000L)),
    class = "whep_error_admin_livestock_input"
  )
  expect_error(
    whep::assemble_admin_livestock(
      livestock_combined_fixture(),
      group_policy = "invalid"
    )
  )
  expect_error(
    whep::assemble_admin_livestock(
      livestock_combined_fixture(),
      species_map = tibble::tibble(
        item_code = c("976", "976"),
        species_group = c("a", "b")
      )
    ),
    class = "whep_error_admin_livestock_map"
  )
  expect_error(
    whep::assemble_admin_livestock(
      livestock_combined_fixture(),
      species_map = tibble::tibble(code = "976")
    ),
    class = "whep_error_admin_livestock_map"
  )
})

test_that("prepare_admin_shares_pin.R parses and delegates cleanly with legacy defaults", {
  script_path <- testthat::test_path(
    "..",
    "..",
    "inst",
    "scripts",
    "prepare_admin_shares_pin.R"
  )
  testthat::skip_if_not(
    file.exists(script_path),
    "inst/scripts is not in this build"
  )

  expect_no_error(parse(file = script_path))

  env <- new.env(parent = globalenv())
  source(script_path, local = env, echo = FALSE)

  aus_raw <- tibble::tibble(
    source = "admin-stats-australia",
    source_native_unit_id = c("AUS-NSW", "AUS-NSW", "AUS-NSW", "AUS-NSW"),
    source_native_unit_name = rep("New South Wales", 4L),
    source_native_item_code = c("866", "1034", NA_character_, "976"),
    source_native_item_name = c("Cattle", "Pigs", "Dairy cattle", "Sheep"),
    indicator_used = NA_character_,
    quantity = "heads",
    year = 2000L,
    value = c(6000, 750, 1200, 35000),
    value_unit = "heads",
    value_flag = NA_character_,
    grain = "admin1",
    nuts_version = NA_character_,
    source_version = "ABS",
    recorded_at = "2026-09-03T00:00:00Z"
  )

  built_legacy <- env$.shares_from_family(aus_raw, "admin-stats-australia", 2L)
  expect_equal(nrow(built_legacy$rows), 1L)
  expect_equal(built_legacy$rows$species_group, "sheep_goats")
  expect_equal(built_legacy$counts$dropped_headcount, 3L)
  expect_equal(built_legacy$counts$species_examples, "1034; 866")
  expect_equal(nrow(built_legacy$livestock_diagnostics), 3L)
  expect_setequal(
    built_legacy$livestock_diagnostics$item_name,
    c("Cattle", "Pigs", "Dairy cattle")
  )

  built_pigs <- env$.shares_from_family(
    aus_raw,
    "admin-stats-australia",
    2L,
    unmapped_code_policy = "map_pigs_1034"
  )
  expect_equal(nrow(built_pigs$rows), 2L)
  expect_setequal(built_pigs$rows$species_group, c("pigs", "sheep_goats"))
  expect_equal(built_pigs$counts$dropped_headcount, 2L)
})

test_that("assemble_admin_livestock preserves restricted provenance and combines multi-flags and treatments", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  rows <- tibble::tribble(
    ~source, ~polity_code, ~source_native_id, ~item_code, ~item_name, ~quantity,
    ~year, ~value, ~share, ~value_flag, ~treatment_value,
    "admin-stats-france-livestock", "FRA-1945-2025", "FRA-01", "1068", "Ducks",
    "heads", 2000L, 100, NA_real_, "f", "observed",
    "admin-stats-france-livestock", "FRA-1945-2025", "FRA-01", "1072", "Geese",
    "heads", 2000L, 50, NA_real_, "b", "reconstructed",
    "admin-stats-france-livestock", "FRA-1945-2025", "FRA-01", "1079",
    "Turkeys", "heads", 2000L, 25, NA_real_, "f", NA_character_,
    "admin-stats-france-livestock", "FRA-1945-2025", "FRA-02", "976", "Sheep",
    "heads", 2000L, 200, NA_real_, "e", "observed",
    "admin-stats-france-livestock", "FRA-1945-2025", "FRA-02", "1016", "Goats",
    "heads", 2000L, 80, NA_real_, NA_character_, NA_character_
  )
  out_plain <- whep::assemble_admin_livestock(rows)
  expect_null(attr(out_plain$rows, ".internal.selfref"))
  expect_null(attr(out_plain$diagnostics, ".internal.selfref"))
  expect_equal(whep::whep_data_access(out_plain$rows), "unknown")

  ordered <- dplyr::arrange(out_plain$rows, .data$source_native_id)
  expect_equal(ordered$value, c(175, 280))
  expect_equal(ordered$value_flag, c("b; f", "e"))
  expect_equal(ordered$treatment_value, c("reconstructed", NA_character_))

  out_res <- whep::assemble_admin_livestock(mark_res(rows))
  expect_null(attr(out_res$rows, ".internal.selfref"))
  expect_equal(whep::whep_data_access(out_res$rows), "restricted")

  # No-livestock early return also carries restricted provenance.
  crop_only <- dplyr::mutate(rows[1L, ], quantity = "area")
  out_crop <- whep::assemble_admin_livestock(mark_res(crop_only))
  expect_equal(whep::whep_data_access(out_crop$rows), "restricted")
})
