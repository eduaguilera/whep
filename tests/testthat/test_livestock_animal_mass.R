# Typical animal mass table and accessor (whep#1935) ---------------------------

testthat::test_that("get_typical_animal_mass covers every animals_codes item across all 9 IPCC regions", {
  tam <- whep::get_typical_animal_mass()
  req_cols <- c(
    "item_code",
    "item_cbs",
    "region",
    "tam_kg",
    "coverage_status",
    "borrowed_from",
    "source",
    "source_table",
    "source_page",
    "source_row",
    "notes"
  )
  testthat::expect_identical(names(tam), req_cols)
  testthat::expect_type(tam$item_code, "integer")
  testthat::expect_type(tam$item_cbs, "character")
  testthat::expect_type(tam$region, "character")
  testthat::expect_type(tam$tam_kg, "double")
  testthat::expect_type(tam$coverage_status, "character")
  testthat::expect_type(tam$borrowed_from, "character")

  # Exact 1:1 coverage of animals_codes x 9 IPCC Tier 1 regions.
  ac <- tibble::as_tibble(whep::animals_codes)
  regions <- unique(whep::ipcc_n_excretion_tier1$region)
  testthat::expect_equal(nrow(tam), nrow(ac) * length(regions))
  testthat::expect_equal(
    nrow(dplyr::distinct(tam, item_code, item_cbs, region)),
    nrow(tam)
  )
  testthat::expect_setequal(unique(tam$item_cbs), unique(ac$item_cbs))
  testthat::expect_setequal(unique(tam$item_code), as.integer(ac$Item_Code))
  testthat::expect_setequal(unique(tam$region), regions)

  # Provenance invariants by coverage_status.
  testthat::expect_true(all(
    tam$coverage_status %in% c("sourced", "borrowed", "unsourced")
  ))
  testthat::expect_equal(sum(tam$coverage_status == "borrowed"), 0L)

  sourced <- dplyr::filter(tam, coverage_status == "sourced")
  testthat::expect_equal(nrow(sourced), 151L)
  testthat::expect_true(all(is.finite(sourced$tam_kg) & sourced$tam_kg > 0))
  testthat::expect_true(all(is.na(sourced$borrowed_from)))
  for (col in c("source", "source_table", "source_page", "source_row")) {
    testthat::expect_false(any(is.na(sourced[[col]]) | sourced[[col]] == ""))
  }

  unsourced <- dplyr::filter(tam, coverage_status == "unsourced")
  testthat::expect_equal(nrow(unsourced), 47L)
  testthat::expect_true(all(is.na(unsourced$tam_kg)))
  testthat::expect_true(all(is.na(unsourced$borrowed_from)))
  testthat::expect_false(any(is.na(unsourced$notes) | unsourced$notes == ""))
})

testthat::test_that("Rabbits and Camelids, other match verified IPCC primary PDFs", {
  rabbits <- whep::get_typical_animal_mass(item_cbs = "Rabbits and hares")
  testthat::expect_equal(nrow(rabbits), 9L)
  testthat::expect_true(all(rabbits$item_code == 1140L))
  testthat::expect_true(all(rabbits$tam_kg == 1.6))
  testthat::expect_true(all(rabbits$coverage_status == "sourced"))
  testthat::expect_true(all(is.na(rabbits$borrowed_from)))
  testthat::expect_true(all(grepl("10A-9", rabbits$source_table, fixed = TRUE)))
  testthat::expect_true(all(rabbits$source_page == "10.83"))
  testthat::expect_true(all(rabbits$source_row == "Rabbits"))
  testthat::expect_true(all(grepl(
    "97b97e8d0e4ca101c77fac2d63a0cb86",
    rabbits$source,
    fixed = TRUE
  )))

  camelids <- whep::get_typical_animal_mass(item_cbs = "Camelids, other")
  camels <- whep::get_typical_animal_mass(item_cbs = "Camels")
  testthat::expect_equal(nrow(camelids), 9L)
  testthat::expect_true(all(camelids$item_code == 1157L))
  testthat::expect_true(all(camelids$tam_kg == 65))
  testthat::expect_true(all(camels$tam_kg == 217))
  testthat::expect_true(all(camelids$coverage_status == "sourced"))
  testthat::expect_true(all(is.na(camelids$borrowed_from)))
  testthat::expect_true(all(grepl(
    "Table 10.10",
    camelids$source_table,
    fixed = TRUE
  )))
  testthat::expect_true(all(camelids$source_page == "10.38"))
  testthat::expect_true(all(camelids$source_row == "Llamas and Alpacas"))
  testthat::expect_true(all(grepl(
    "c1784e747af9bb307e93f4170c12679a",
    camelids$source,
    fixed = TRUE
  )))
})

testthat::test_that("15 core livestock items agree exactly with ipcc_n_excretion_tier1", {
  item_map <- tibble::tribble(
    ~item_cbs,            ~category,
    "Cattle, dairy",      "Dairy Cattle",
    "Cattle, non-dairy",  "Other Cattle",
    "Buffalo",            "Buffalo",
    "Sheep",              "Sheep",
    "Goats",              "Goats",
    "Pigs",               "Swine - Market",
    "Hogs",               "Swine - Breeding",
    "Chickens, broilers", "Poultry - Broilers",
    "Chickens, layers",   "Poultry - Layers",
    "Ducks",              "Ducks",
    "Turkeys",            "Turkeys",
    "Horses",             "Horses",
    "Asses",              "Mules and Asses",
    "Mules",              "Mules and Asses",
    "Camels",             "Camels"
  )
  tam <- whep::get_typical_animal_mass(item_cbs = item_map$item_cbs) |>
    dplyr::left_join(item_map, by = "item_cbs") |>
    dplyr::left_join(
      whep::ipcc_n_excretion_tier1 |>
        dplyr::filter(edition == "ipcc_2019") |>
        dplyr::select(region, category, ref_tam = tam_kg),
      by = c("region", "category")
    )

  # Buffalo in North America and Oceania is NA in both Table 10A.5 and here.
  buff_na <- dplyr::filter(
    tam,
    item_cbs == "Buffalo",
    region %in% c("North America", "Oceania")
  )
  testthat::expect_equal(nrow(buff_na), 2L)
  testthat::expect_true(all(buff_na$coverage_status == "unsourced"))
  testthat::expect_true(all(is.na(buff_na$tam_kg)))
  testthat::expect_true(all(is.na(buff_na$ref_tam)))

  present <- dplyr::filter(tam, !is.na(ref_tam))
  testthat::expect_equal(nrow(present), 133L)
  testthat::expect_identical(present$tam_kg, present$ref_tam)
})

testthat::test_that("unsourced animals remain explicitly NA with documented caveats", {
  unsourced_items <- c(
    "Geese",
    "Rodents, other",
    "Animals live nes",
    "Bees",
    "Game"
  )
  sub <- whep::get_typical_animal_mass(item_cbs = unsourced_items)
  testthat::expect_equal(nrow(sub), length(unsourced_items) * 9L)
  testthat::expect_true(all(sub$coverage_status == "unsourced"))
  testthat::expect_true(all(is.na(sub$tam_kg)))
  testthat::expect_true(all(is.na(sub$borrowed_from)))

  geese <- dplyr::filter(sub, item_cbs == "Geese")
  testthat::expect_true(all(grepl("tcf\\.pdf", geese$notes)))
  testthat::expect_true(all(grepl("slaughter", geese$notes)))

  # include_unsourced = FALSE drops all 47 unsourced rows cleanly.
  only_sourced <- whep::get_typical_animal_mass(include_unsourced = FALSE)
  testthat::expect_equal(nrow(only_sourced), 151L)
  testthat::expect_false(anyNA(only_sourced$tam_kg))
  testthat::expect_false(any(only_sourced$item_cbs %in% unsourced_items))
})

testthat::test_that("get_typical_animal_mass filters and validates arguments cleanly", {
  sub <- whep::get_typical_animal_mass(
    item_cbs = c("Rabbits and hares", "Geese"),
    region = c("Western Europe", "Latin America")
  )
  testthat::expect_equal(nrow(sub), 4L)
  testthat::expect_setequal(sub$item_cbs, c("Rabbits and hares", "Geese"))
  testthat::expect_setequal(sub$region, c("Western Europe", "Latin America"))

  empty <- whep::get_typical_animal_mass(item_cbs = character(0))
  testthat::expect_equal(nrow(empty), 0L)
  testthat::expect_type(empty$tam_kg, "double")

  testthat::expect_error(
    whep::get_typical_animal_mass(item_cbs = "Unicorns"),
    class = "whep_unknown_tam_item"
  )
  testthat::expect_error(
    whep::get_typical_animal_mass(region = "Antarctica"),
    class = "whep_unknown_tam_region"
  )
  testthat::expect_error(
    whep::get_typical_animal_mass(include_unsourced = NA)
  )
  testthat::expect_error(
    whep::get_typical_animal_mass(item_cbs = NA_character_)
  )
  testthat::expect_error(
    whep::get_typical_animal_mass(region = 1L)
  )
})

testthat::test_that(".validate_typical_animal_mass enforces provenance invariants", {
  base_row <- tibble::tibble(
    item_code = 1157L,
    item_cbs = "Camelids, other",
    region = "Latin America",
    tam_kg = 65,
    coverage_status = "borrowed",
    borrowed_from = "Camels",
    source = "Test source",
    source_table = "Table 1",
    source_page = "10.1",
    source_row = "Camels",
    notes = "Test borrowed row"
  )
  testthat::expect_no_error(whep:::.validate_typical_animal_mass(base_row))

  # Borrowed row without borrowed_from must abort.
  bad_borrowed <- dplyr::mutate(base_row, borrowed_from = NA_character_)
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(bad_borrowed),
    class = "whep_invalid_tam_table"
  )

  # Sourced row with missing source_page or non-positive tam_kg must abort.
  bad_sourced <- dplyr::mutate(
    base_row,
    coverage_status = "sourced",
    borrowed_from = NA_character_,
    source_page = ""
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(bad_sourced),
    class = "whep_invalid_tam_table"
  )

  # Unsourced row carrying a numeric mass must abort.
  bad_unsourced <- dplyr::mutate(
    base_row,
    coverage_status = "unsourced",
    borrowed_from = NA_character_,
    tam_kg = 10
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(bad_unsourced),
    class = "whep_invalid_tam_table"
  )

  # Duplicate key or missing column must abort.
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(dplyr::bind_rows(base_row, base_row)),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.coerce_tam_types(dplyr::select(base_row, -tam_kg)),
    class = "whep_invalid_tam_table"
  )
})

testthat::test_that("species_taxonomy_bridge Rabbits note cites real IPCC rabbit rows", {
  bridge <- whep:::.species_taxonomy_bridge()
  rabbits <- dplyr::filter(bridge, livestock_category == "Rabbits")
  testthat::expect_equal(nrow(rabbits), 1L)
  # Policy 18: live proxy categories stay untouched; stale note is corrected.
  testthat::expect_identical(rabbits$species_gen, "Swine")
  testthat::expect_identical(rabbits$excretion_category, "Swine - Market")
  testthat::expect_false(grepl(
    "no IPCC rabbit coefficients",
    rabbits$notes,
    fixed = TRUE
  ))
  testthat::expect_true(grepl("10A-9", rabbits$notes, fixed = TRUE))
})

testthat::test_that("TAM outputs never leak data.table selfref and preserve access", {
  tam <- whep::get_typical_animal_mass()
  testthat::expect_null(attr(tam, ".internal.selfref"))

  sub <- whep::get_typical_animal_mass(
    item_cbs = "Sheep",
    region = "Western Europe"
  )
  testthat::expect_null(attr(sub, ".internal.selfref"))

  dt <- data.table::as.data.table(tam)
  dt_copy <- data.table::copy(dt)
  src <- whep::whep_carry_access(
    tibble::tibble(k = 1L, data_access = "restricted")
  )
  r_dt <- whep::whep_carry_access(dt, src)

  coerced <- whep:::.coerce_tam_types(r_dt)
  validated <- whep:::.validate_typical_animal_mass(coerced)
  filtered <- whep:::.filter_tam_rows(validated, "Sheep", NULL, TRUE)

  testthat::expect_null(attr(coerced, ".internal.selfref"))
  testthat::expect_null(attr(validated, ".internal.selfref"))
  testthat::expect_null(attr(filtered, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(coerced), "restricted")
  testthat::expect_identical(whep::whep_data_access(validated), "restricted")
  testthat::expect_identical(whep::whep_data_access(filtered), "restricted")
  testthat::expect_identical(dt, dt_copy)
})

testthat::test_that(".coerce_tam_types rejects non-df, dup cols, truncation and bad mass", {
  tam <- whep::get_typical_animal_mass()
  row_ok <- tam[1, ]
  row_unsourced <- dplyr::filter(tam, coverage_status == "unsourced")[1, ]

  testthat::expect_error(
    whep:::.coerce_tam_types(as.list(row_ok)),
    class = "whep_invalid_tam_table"
  )
  dup_df <- cbind(as.data.frame(row_ok), tam_kg = -1)
  testthat::expect_error(
    whep:::.coerce_tam_types(dup_df),
    class = "whep_invalid_tam_table"
  )

  # Fractional or overflowing item_code must abort without silent truncation.
  testthat::expect_error(
    whep:::.coerce_tam_types(dplyr::mutate(row_ok, item_code = 1157.9)),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.coerce_tam_types(dplyr::mutate(row_ok, item_code = "1157.9")),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.coerce_tam_types(dplyr::mutate(row_ok, item_code = 1e12)),
    class = "whep_invalid_tam_table"
  )

  # Corrupt non-numeric tam_kg on an unsourced row must abort cleanly.
  testthat::expect_error(
    whep:::.coerce_tam_types(
      dplyr::mutate(row_unsourced, tam_kg = "not_a_number")
    ),
    class = "whep_invalid_tam_table"
  )
})

testthat::test_that(".validate_typical_animal_mass enforces strict schema and key invariants", {
  tam <- whep::get_typical_animal_mass()
  row_ok <- tam[1, ]
  row_unsourced <- dplyr::filter(tam, coverage_status == "unsourced")[1, ]

  # Non-data.frame or missing required columns must abort loudly.
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(NULL),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(dplyr::select(row_ok, -source_page)),
    class = "whep_invalid_tam_table"
  )

  # Blank keys, non-positive item_code, NaN/char tam_kg on unsourced must abort.
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(dplyr::mutate(row_ok, item_cbs = "")),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(dplyr::mutate(row_ok, region = "  ")),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(dplyr::mutate(row_ok, item_code = 0L)),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(
      dplyr::mutate(row_unsourced, tam_kg = NaN)
    ),
    class = "whep_invalid_tam_table"
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(
      dplyr::mutate(row_unsourced, tam_kg = NA_character_)
    ),
    class = "whep_invalid_tam_table"
  )

  # grouped_df cannot hide duplicate keys.
  dup_grp <- dplyr::bind_rows(
    row_ok,
    dplyr::mutate(row_ok, notes = "different")
  ) |>
    dplyr::group_by(notes)
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(dup_grp),
    class = "whep_invalid_tam_table"
  )

  # Duplicate (item_cbs, region) with different item_code and cross-region drift.
  dup_item_reg <- dplyr::bind_rows(
    row_ok,
    dplyr::mutate(row_ok, item_code = 9999L)
  )
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(dup_item_reg),
    class = "whep_invalid_tam_table"
  )
  cross_reg_drift <- tam[1:2, ]
  cross_reg_drift$item_code[2] <- 9999L
  testthat::expect_error(
    whep:::.validate_typical_animal_mass(cross_reg_drift),
    class = "whep_invalid_tam_table"
  )

  # Direct .filter_tam_rows guards include_unsourced and matrix filters.
  testthat::expect_error(
    whep:::.filter_tam_rows(tam, NULL, NULL, include_unsourced = NA),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.filter_tam_rows(tam, matrix("Sheep", 1L, 1L), NULL, TRUE),
    class = "rlang_error"
  )
})
