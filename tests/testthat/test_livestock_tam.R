# Policy-18 animal mass catalog and coverage diagnostic (whep#1935) ------------

testthat::test_that("animal_mass_table covers every animals_codes item with zero silent borrows", {
  testthat::skip_if_not_installed("pointblank")

  ac <- tibble::as_tibble(whep::animals_codes)
  regions <- unique(whep::ipcc_n_excretion_tier1$region)
  exp_cols <- c(
    "item_cbs_code",
    "item_code",
    "item_cbs",
    "ipcc_region",
    "tam_kg",
    "tam_status",
    "borrowed_from",
    "source",
    "source_table",
    "page",
    "table_row",
    "method_tam",
    "notes"
  )

  for (pol in c("legacy_camel_borrow", "sourced_llama_alpaca", "missing")) {
    tbl <- whep::animal_mass_table(camelid_policy = pol)
    testthat::expect_identical(names(tbl), exp_cols)
    testthat::expect_equal(nrow(tbl), nrow(ac) * length(regions))
    testthat::expect_equal(
      nrow(dplyr::distinct(tbl, .data$item_cbs_code, .data$ipcc_region)),
      nrow(tbl)
    )
    testthat::expect_setequal(
      unique(tbl$item_cbs_code),
      as.integer(ac$item_cbs_code)
    )
    testthat::expect_setequal(unique(tbl$item_cbs), unique(ac$item_cbs))
    testthat::expect_setequal(unique(tbl$ipcc_region), regions)

    pointblank::expect_col_vals_not_null(tbl, columns = "item_cbs_code")
    pointblank::expect_col_vals_not_null(tbl, columns = "item_cbs")
    pointblank::expect_col_vals_not_null(tbl, columns = "ipcc_region")
    pointblank::expect_col_vals_in_set(
      tbl,
      columns = "tam_status",
      set = c("sourced", "borrowed", "missing")
    )

    # Zero silent borrows: every borrowed row names borrowed_from; every
    # sourced row has NA borrowed_from and full citation; every missing row
    # has NA tam_kg and NA borrowed_from.
    src <- dplyr::filter(tbl, .data$tam_status == "sourced")
    bor <- dplyr::filter(tbl, .data$tam_status == "borrowed")
    mis <- dplyr::filter(tbl, .data$tam_status == "missing")

    testthat::expect_true(all(is.finite(src$tam_kg) & src$tam_kg > 0))
    testthat::expect_true(all(is.na(src$borrowed_from)))
    for (col in c("source", "source_table", "page", "table_row")) {
      testthat::expect_false(any(is.na(src[[col]]) | !nzchar(src[[col]])))
    }

    if (nrow(bor) > 0L) {
      testthat::expect_true(all(is.finite(bor$tam_kg) & bor$tam_kg > 0))
      testthat::expect_false(any(
        is.na(bor$borrowed_from) | !nzchar(bor$borrowed_from)
      ))
      for (col in c("source", "source_table", "page", "table_row")) {
        testthat::expect_false(any(is.na(bor[[col]]) | !nzchar(bor[[col]])))
      }
    }

    testthat::expect_true(all(is.na(mis$tam_kg)))
    testthat::expect_true(all(is.na(mis$borrowed_from)))
  }
})

testthat::test_that("animal_mass_table encodes verified IPCC values and camelid policies", {
  legacy <- whep::animal_mass_table()
  sourced <- whep::animal_mass_table(camelid_policy = "sourced_llama_alpaca")
  missing_pol <- whep::animal_mass_table(camelid_policy = "missing")

  # Status counts across the 198 (22 items x 9 IPCC regions) cells.
  testthat::expect_equal(sum(legacy$tam_status == "sourced"), 142L)
  testthat::expect_equal(sum(legacy$tam_status == "borrowed"), 9L)
  testthat::expect_equal(sum(legacy$tam_status == "missing"), 47L)

  testthat::expect_equal(sum(sourced$tam_status == "sourced"), 151L)
  testthat::expect_equal(sum(sourced$tam_status == "borrowed"), 0L)
  testthat::expect_equal(sum(sourced$tam_status == "missing"), 47L)

  testthat::expect_equal(sum(missing_pol$tam_status == "sourced"), 142L)
  testthat::expect_equal(sum(missing_pol$tam_status == "borrowed"), 0L)
  testthat::expect_equal(sum(missing_pol$tam_status == "missing"), 56L)

  # Item 1140 (Rabbits and hares): 1.60 kg, IPCC 2006 Table 10A-9 p. 10.83.
  rab <- dplyr::filter(legacy, .data$item_cbs_code == 1140L)
  testthat::expect_equal(nrow(rab), 9L)
  testthat::expect_true(all(rab$tam_kg == 1.6))
  testthat::expect_true(all(rab$tam_status == "sourced"))
  testthat::expect_true(all(rab$page == "10.83"))
  testthat::expect_true(all(rab$table_row == "Rabbits"))
  testthat::expect_true(all(rab$method_tam == "ipcc_2006_table_10a9"))

  # Item 1157 (Camelids, other) across all three policies.
  c_leg <- dplyr::filter(legacy, .data$item_cbs_code == 1157L)
  testthat::expect_true(all(c_leg$tam_kg == 217))
  testthat::expect_true(all(c_leg$tam_status == "borrowed"))
  testthat::expect_true(all(c_leg$borrowed_from == "Camels"))
  testthat::expect_true(all(c_leg$method_tam == "legacy_camel_borrow"))
  testthat::expect_true(all(c_leg$page == "10.117"))
  testthat::expect_true(all(c_leg$table_row == "Camels"))

  c_src <- dplyr::filter(sourced, .data$item_cbs_code == 1157L)
  testthat::expect_true(all(c_src$tam_kg == 65))
  testthat::expect_true(all(c_src$tam_status == "sourced"))
  testthat::expect_true(all(is.na(c_src$borrowed_from)))
  testthat::expect_true(all(
    c_src$method_tam == "ipcc_2019_table_10_10_liveweight"
  ))
  testthat::expect_true(all(c_src$page == "10.38"))
  testthat::expect_true(all(c_src$table_row == "Llamas and Alpacas"))

  c_mis <- dplyr::filter(missing_pol, .data$item_cbs_code == 1157L)
  testthat::expect_true(all(is.na(c_mis$tam_kg)))
  testthat::expect_true(all(c_mis$tam_status == "missing"))
  testthat::expect_true(all(is.na(c_mis$borrowed_from)))
  testthat::expect_true(all(c_mis$method_tam == "missing"))

  # Items 1072 (Geese) and 1150 (Rodents, other) remain missing everywhere.
  no_src <- dplyr::filter(legacy, .data$item_cbs_code %in% c(1072L, 1150L))
  testthat::expect_equal(nrow(no_src), 18L)
  testthat::expect_true(all(no_src$tam_status == "missing"))
  testthat::expect_true(all(is.na(no_src$tam_kg)))

  # Policy 18: default .get_general_species() mapping is untouched.
  testthat::expect_identical(
    whep:::.get_general_species("Camelids, other"),
    "Camels"
  )
})

testthat::test_that("animal_mass_table filters cleanly and aborts on invalid args", {
  sub <- whep::animal_mass_table(
    camelid_policy = "sourced_llama_alpaca",
    item_cbs_code = c(1072L, 1140L, 1157L),
    ipcc_region = "Latin America"
  )
  testthat::expect_equal(nrow(sub), 3L)
  testthat::expect_identical(sub$item_cbs_code, c(1072L, 1140L, 1157L))

  sub_nomis <- whep::animal_mass_table(
    camelid_policy = "sourced_llama_alpaca",
    item_cbs = c("Geese", "Rabbits and hares"),
    ipcc_region = "Asia",
    include_missing = FALSE
  )
  testthat::expect_equal(nrow(sub_nomis), 1L)
  testthat::expect_identical(sub_nomis$item_cbs, "Rabbits and hares")

  testthat::expect_equal(
    nrow(whep::animal_mass_table(
      camelid_policy = "missing",
      include_missing = FALSE
    )),
    142L
  )

  testthat::expect_error(
    whep::animal_mass_table(camelid_policy = "invalid")
  )
  testthat::expect_error(
    whep::animal_mass_table(include_missing = NA),
    class = "whep_error_tam_input"
  )
  testthat::expect_error(
    whep::animal_mass_table(item_cbs_code = 99999L),
    class = "whep_error_tam_filter"
  )
  testthat::expect_error(
    whep::animal_mass_table(item_cbs_code = "1157"),
    class = "whep_error_tam_filter"
  )
  testthat::expect_error(
    whep::animal_mass_table(item_cbs = "Unicorns"),
    class = "whep_error_tam_filter"
  )
  testthat::expect_error(
    whep::animal_mass_table(ipcc_region = "Antarctica"),
    class = "whep_error_tam_filter"
  )
})

testthat::test_that(".tam_validate_catalog catches silent borrows and bad provenance", {
  base_row <- tibble::tibble(
    item_cbs_code = 1157L,
    item_code = 1157L,
    item_cbs = "Camelids, other",
    ipcc_region = "Latin America",
    tam_kg = 217,
    tam_status = "borrowed",
    borrowed_from = "Camels",
    source = "IPCC (2019)",
    source_table = "Table 10A.5",
    page = "10.117",
    table_row = "Camels",
    method_tam = "legacy_camel_borrow",
    notes = "Test row"
  )
  testthat::expect_no_error(whep:::.tam_validate_catalog(base_row))

  # Silent borrow (borrowed without borrowed_from) must abort.
  silent_bor <- dplyr::mutate(base_row, borrowed_from = NA_character_)
  testthat::expect_error(
    whep:::.tam_validate_catalog(silent_bor),
    class = "whep_error_tam_catalog"
  )

  # Sourced row carrying borrowed_from must abort.
  bad_src <- dplyr::mutate(base_row, tam_status = "sourced")
  testthat::expect_error(
    whep:::.tam_validate_catalog(bad_src),
    class = "whep_error_tam_catalog"
  )

  # Missing row carrying numeric tam_kg must abort.
  bad_mis <- dplyr::mutate(
    base_row,
    tam_status = "missing",
    borrowed_from = NA_character_
  )
  testthat::expect_error(
    whep:::.tam_validate_catalog(bad_mis),
    class = "whep_error_tam_catalog"
  )

  # Duplicate key must abort.
  testthat::expect_error(
    whep:::.tam_validate_catalog(dplyr::bind_rows(base_row, base_row)),
    class = "whep_error_tam_catalog"
  )
})

testthat::test_that("diagnose_animal_mass_coverage flags missing and camel-borrowed mass", {
  herds <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~heads,
    "PER-1942-2025", 2020L, 1157L,          5535972,
    "BOL-1938-2025", 2020L, 1157L,          3051373,
    "PER-1942-2025", 2020L, 1150L,          18512000,
    "CHN-1950-2025", 2020L, 1072L,          324000000,
    "CHN-1950-2025", 2020L, 1140L,          109000000,
    "USA-1959-2025", 2020L, 946L,           50000,
    "DEU-1990-2025", 2020L, 960L,           4000000
  )

  diag_leg <- whep::diagnose_animal_mass_coverage(
    herds,
    camelid_policy = "legacy_camel_borrow",
    warn_on_issues = FALSE
  )

  # Row-level assertions for Camelids, other (borrowed 217 kg vs sourced 65 kg).
  cam_rows <- dplyr::filter(diag_leg$by_row, .data$item_cbs_code == 1157L)
  testthat::expect_equal(nrow(cam_rows), 2L)
  testthat::expect_true(all(cam_rows$ipcc_region == "Latin America"))
  testthat::expect_true(all(cam_rows$tam_status == "borrowed"))
  testthat::expect_true(all(cam_rows$borrowed_from == "Camels"))
  testthat::expect_true(all(cam_rows$is_borrowed_tam))
  testthat::expect_true(all(!cam_rows$is_missing_tam))
  testthat::expect_true(all(cam_rows$tam_kg == 217))
  testthat::expect_true(all(cam_rows$sourced_tam_kg == 65))
  testthat::expect_equal(
    cam_rows$borrow_biomass_delta_kg,
    cam_rows$heads * (217 - 65)
  )
  testthat::expect_equal(
    cam_rows$borrow_mass_ratio,
    rep(217 / 65, 2L)
  )

  # Missing rows: Geese (1072), Rodents, other (1150), NA Buffalo (946).
  mis_rows <- dplyr::filter(diag_leg$by_row, .data$is_missing_tam)
  testthat::expect_setequal(mis_rows$item_cbs_code, c(946L, 1072L, 1150L))
  testthat::expect_true(all(is.na(mis_rows$tam_kg)))
  testthat::expect_true(all(is.na(mis_rows$biomass_kg)))

  # Rabbits (1140) and Cattle, dairy (960) are sourced with zero borrow delta.
  src_rows <- dplyr::filter(diag_leg$by_row, .data$tam_status == "sourced")
  testthat::expect_setequal(src_rows$item_cbs_code, c(960L, 1140L))
  testthat::expect_true(all(src_rows$borrow_biomass_delta_kg == 0))
  testthat::expect_true(all(src_rows$borrow_mass_ratio == 1))

  # Conservation invariants on summary and by_item.
  sm <- diag_leg$summary
  testthat::expect_equal(nrow(sm), 1L)
  testthat::expect_equal(
    sm$sourced_heads + sm$borrowed_heads + sm$missing_heads + sm$unmapped_heads,
    sm$total_heads
  )
  testthat::expect_equal(
    sm$share_sourced_heads + sm$share_borrowed_heads + sm$share_missing_heads,
    1
  )
  testthat::expect_equal(sum(diag_leg$by_item$heads), sm$total_heads)
  testthat::expect_equal(sum(diag_leg$by_item$share_of_total_heads), 1)
  testthat::expect_equal(
    sm$biomass_kt - sm$sourced_biomass_kt,
    sm$borrow_biomass_delta_kt
  )
  testthat::expect_equal(
    sm$borrow_biomass_delta_kt,
    (5535972 + 3051373) * (217 - 65) / 1e6
  )
  testthat::expect_identical(
    sm$missing_items,
    "Buffalo; Geese; Rodents, other"
  )
  testthat::expect_identical(sm$borrowed_items, "Camelids, other")

  # Under sourced_llama_alpaca, borrow inflation drops to exactly zero.
  diag_src <- whep::diagnose_animal_mass_coverage(
    herds,
    camelid_policy = "sourced_llama_alpaca",
    warn_on_issues = FALSE
  )
  testthat::expect_equal(diag_src$summary$n_borrowed_rows, 0L)
  testthat::expect_equal(diag_src$summary$borrowed_heads, 0)
  testthat::expect_equal(diag_src$summary$borrow_biomass_delta_kt, 0)
  testthat::expect_equal(
    diag_src$summary$biomass_kt,
    diag_leg$summary$sourced_biomass_kt
  )
  testthat::expect_true(is.na(diag_src$summary$borrowed_items))

  # Under missing policy, Camelids, other moves to missing while retaining
  # sourced_biomass_kg reference.
  diag_mis <- whep::diagnose_animal_mass_coverage(
    herds,
    camelid_policy = "missing",
    warn_on_issues = FALSE
  )
  cam_mis <- dplyr::filter(diag_mis$by_row, .data$item_cbs_code == 1157L)
  testthat::expect_true(all(cam_mis$is_missing_tam))
  testthat::expect_true(all(is.na(cam_mis$tam_kg)))
  testthat::expect_equal(cam_mis$sourced_biomass_kg, cam_mis$heads * 65)
  testthat::expect_equal(
    diag_mis$summary$missing_heads,
    diag_leg$summary$missing_heads + diag_leg$summary$borrowed_heads
  )
})

testthat::test_that("diagnose_animal_mass_coverage scales mixed FAOSTAT units and keys", {
  fao_tbl <- tibble::tribble(
    ~polity_code,    ~item_code, ~unit,     ~value,
    "PER-1942-2025", 1157L,      "An",      5535972,
    "CHN-1950-2025", 1140L,      "1000 An", 109000,
    "CHN-1950-2025", 1072L,      "1000 An", 324000,
    "DEU-1990-2025", 1181L,      "No",      900000
  )
  res <- whep::diagnose_animal_mass_coverage(fao_tbl, warn_on_issues = FALSE)
  testthat::expect_equal(
    res$by_row$heads,
    c(5535972, 109000000, 324000000, 900000)
  )
  testthat::expect_false("year" %in% names(res$summary))
  testthat::expect_equal(nrow(res$summary), 1L)

  # Split FAOSTAT codes (866, 1034, 1057) work when item_cbs is supplied.
  split_ok <- tibble::tribble(
    ~ipcc_region,     ~item_code, ~item_cbs,       ~heads,
    "Western Europe", 866L,       "Cattle, dairy", 1000,
    "Western Europe", 1034L,      "Pigs",          2000
  )
  res_split <- whep::diagnose_animal_mass_coverage(
    split_ok,
    warn_on_issues = FALSE
  )
  testthat::expect_identical(res_split$by_row$item_cbs_code, c(960L, 1049L))
  testthat::expect_equal(res_split$by_row$tam_kg, c(600, 61))

  # Species-only and iso3 / area_code inputs also work.
  sp_tbl <- tibble::tribble(
    ~iso3, ~species,          ~heads,
    "PER", "Camelids, other", 1000,
    "ZZZ", "Geese",           500,
    "PER", "Unicorn",         200
  )
  res_sp <- whep::diagnose_animal_mass_coverage(sp_tbl, warn_on_issues = FALSE)
  testthat::expect_identical(
    res_sp$by_row$tam_status,
    c("borrowed", "unmapped_region", "unmapped_item")
  )
  testthat::expect_equal(res_sp$summary$n_unmapped_rows, 2L)
  testthat::expect_equal(res_sp$summary$unmapped_heads, 700)
})

testthat::test_that("diagnose_animal_mass_coverage warns, handles empty input, and aborts cleanly", {
  herds <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~heads,
    "PER-1942-2025", 2020L, 1157L,          1000,
    "CHN-1950-2025", 2020L, 1072L,          5000
  )

  seen <- rlang::env(classes = character())
  withCallingHandlers(
    whep::diagnose_animal_mass_coverage(herds, warn_on_issues = TRUE),
    warning = function(w) {
      seen$classes <- c(seen$classes, class(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true("whep_warning_tam_borrowed" %in% seen$classes)
  testthat::expect_true("whep_warning_tam_missing" %in% seen$classes)

  # Zero-head borrowed/missing rows do not warn.
  zero_herds <- dplyr::mutate(herds, heads = 0)
  testthat::expect_no_warning(
    whep::diagnose_animal_mass_coverage(zero_herds, warn_on_issues = TRUE)
  )

  # Empty input returns properly typed 0-row tibbles.
  empty_in <- herds[0, , drop = FALSE]
  res_empty <- whep::diagnose_animal_mass_coverage(empty_in)
  testthat::expect_equal(nrow(res_empty$by_row), 0L)
  testthat::expect_equal(nrow(res_empty$by_item), 0L)
  testthat::expect_equal(nrow(res_empty$summary), 0L)
  testthat::expect_true("polity_code" %in% names(res_empty$by_row))
  testthat::expect_true("year" %in% names(res_empty$summary))

  # All-missing input returns NA_real_ biomass_kt, not 0.
  only_geese <- tibble::tibble(
    ipcc_region = "Asia",
    item_cbs_code = 1072L,
    heads = 1e6
  )
  res_geese <- whep::diagnose_animal_mass_coverage(
    only_geese,
    warn_on_issues = FALSE
  )
  testthat::expect_true(is.na(res_geese$summary$biomass_kt))
  testthat::expect_true(is.na(res_geese$by_item$biomass_kt))

  # Failure branches.
  testthat::expect_error(
    whep::diagnose_animal_mass_coverage(list(a = 1)),
    class = "whep_error_tam_input"
  )
  testthat::expect_error(
    whep::diagnose_animal_mass_coverage(herds, warn_on_issues = NA),
    class = "whep_error_tam_input"
  )
  testthat::expect_error(
    whep::diagnose_animal_mass_coverage(
      tibble::tibble(ipcc_region = "Asia", item_code = 866L, heads = 10)
    ),
    class = "whep_error_tam_ambiguous_item"
  )
  testthat::expect_error(
    whep::diagnose_animal_mass_coverage(
      tibble::tibble(ipcc_region = "Asia", item_cbs_code = 1140L, value = 10)
    ),
    class = "whep_error_tam_schema"
  )
  testthat::expect_error(
    whep::diagnose_animal_mass_coverage(
      tibble::tibble(
        ipcc_region = "Asia",
        item_cbs_code = 1140L,
        unit = "t",
        value = 10
      )
    ),
    class = "whep_error_tam_unit"
  )
  testthat::expect_error(
    whep::diagnose_animal_mass_coverage(
      tibble::tibble(ipcc_region = "Asia", item_cbs_code = 1140L, heads = -5)
    ),
    class = "whep_error_tam_value"
  )
  testthat::expect_error(
    whep::diagnose_animal_mass_coverage(
      tibble::tibble(item_cbs_code = 1140L, heads = 10)
    ),
    class = "whep_error_tam_schema"
  )
})

testthat::test_that("diagnose_animal_mass_coverage preserves whep_restricted_tbl provenance", {
  herds <- whep:::.mark_restricted_derived(tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~heads,
    "PER-1942-2025", 2020L, 1157L,          1000,
    "CHN-1950-2025", 2020L, 1140L,          2000
  ))
  res <- whep::diagnose_animal_mass_coverage(herds, warn_on_issues = FALSE)
  for (nm in c("by_row", "by_item", "summary")) {
    testthat::expect_s3_class(res[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(res[[nm]]), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(res[[nm]]),
      class = "whep_restricted_publish"
    )
  }

  empty_r <- herds[0, , drop = FALSE]
  res_empty <- whep::diagnose_animal_mass_coverage(
    empty_r,
    warn_on_issues = FALSE
  )
  for (nm in c("by_row", "by_item", "summary")) {
    testthat::expect_s3_class(res_empty[[nm]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(res_empty[[nm]]),
      "restricted"
    )
  }
})
