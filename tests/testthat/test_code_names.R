testthat::test_that("add_area_name correctly sets new column in table", {
  table <- tibble::tibble(area_code = c(1, 2, 4444, 3))

  table |>
    add_area_name() |>
    testthat::expect_equal(
      tibble::tribble(
        ~area_code, ~area_name,
        1, "Armenia",
        2, "Afghanistan",
        4444, NA,
        3, "Albania"
      )
    )

  table |>
    dplyr::rename(dummy_name = area_code) |>
    add_area_name(code_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~area_name,
        1, "Armenia",
        2, "Afghanistan",
        4444, NA,
        3, "Albania"
      )
    )

  table |>
    dplyr::rename(dummy_name = area_code) |>
    add_area_name(code_column = "dummy_name", name_column = "my_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~my_name,
        1, "Armenia",
        2, "Afghanistan",
        4444, NA,
        3, "Albania"
      )
    )
})

testthat::test_that("add_area_code correctly sets new column in table", {
  table <- tibble::tibble(
    area_name = c("Armenia", "Afghanistan", "Dummy Country", "Albania")
  )

  table |>
    add_area_code() |>
    testthat::expect_equal(
      tibble::tribble(
        ~area_name, ~area_code,
        "Armenia", 1,
        "Afghanistan", 2,
        "Dummy Country", NA,
        "Albania", 3
      )
    )

  table |>
    dplyr::rename(dummy_name = area_name) |>
    add_area_code(name_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~area_code,
        "Armenia", 1,
        "Afghanistan", 2,
        "Dummy Country", NA,
        "Albania", 3
      )
    )

  table |>
    dplyr::rename(dummy_name = area_name) |>
    add_area_code(name_column = "dummy_name", code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~dummy_code,
        "Armenia", 1,
        "Afghanistan", 2,
        "Dummy Country", NA,
        "Albania", 3
      )
    )
})

testthat::test_that("add_area_name returns current country name for shared ISO3", {
  # Regression for #237: FABIO/FAOSTAT reuse one ISO3 across a defunct area and
  # its successor (e.g. ETH -> both "Ethiopia PDR" (area 62) and the current
  # "Ethiopia" (area 238); SDN -> "Sudan (former)" and current "Sudan"). The
  # ISO3 join must resolve to the current polity, not the historical one.
  table <- tibble::tibble(area_code = c("ETH", "SDN"))

  table |>
    add_area_name() |>
    dplyr::pull(area_name) |>
    testthat::expect_equal(c("Ethiopia", "Sudan"))
})

testthat::test_that("add_area_code does not fan out on a duplicated area_name", {
  # Regression for #238: add_area_code() joins by name, so the lookup must be
  # deduplicated on the name key (not the code key). Guard as an invariant so a
  # future crosswalk with a repeated area_name cannot silently fan out rows.
  polities <- whep:::.get_polities(
    "area_name",
    "area_code",
    join_column = "area_name"
  )

  testthat::expect_equal(
    nrow(polities),
    dplyr::n_distinct(polities$area_name)
  )

  table <- tibble::tibble(area_name = c("Armenia", "Afghanistan"))
  table |>
    add_area_code() |>
    nrow() |>
    testthat::expect_equal(nrow(table))
})

testthat::test_that("add_item_cbs_name correctly sets new column in table", {
  table <- tibble::tibble(item_cbs_code = c(2559, 2744, 9876))

  table |>
    add_item_cbs_name() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_cbs_code, ~item_cbs_name,
        2559, "Cottonseed",
        2744, "Eggs",
        9876, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_cbs_code) |>
    add_item_cbs_name(code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~item_cbs_name,
        2559, "Cottonseed",
        2744, "Eggs",
        9876, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_cbs_code) |>
    add_item_cbs_name(code_column = "dummy_code", name_column = "my_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~my_name,
        2559, "Cottonseed",
        2744, "Eggs",
        9876, NA
      )
    )
})

testthat::test_that("add_item_cbs_code correctly sets new column in table", {
  table <- tibble::tibble(item_cbs_name = c("Cottonseed", "Eggs", "Dummy item"))

  table |>
    add_item_cbs_code() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_cbs_name, ~item_cbs_code,
        "Cottonseed", 2559,
        "Eggs", 2744,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_cbs_name) |>
    add_item_cbs_code(name_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~item_cbs_code,
        "Cottonseed", 2559,
        "Eggs", 2744,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_cbs_name) |>
    add_item_cbs_code(name_column = "dummy_name", code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~dummy_code,
        "Cottonseed", 2559,
        "Eggs", 2744,
        "Dummy item", NA
      )
    )
})

testthat::test_that("add_item_prod_name correctly sets new column in table", {
  table <- tibble::tibble(item_prod_code = c(27, 358, 12345))

  table |>
    add_item_prod_name() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_prod_code, ~item_prod_name,
        27, "Rice",
        358, "Cabbages",
        12345, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_prod_code) |>
    add_item_prod_name(code_column = "dummy_code") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~item_prod_name,
        27, "Rice",
        358, "Cabbages",
        12345, NA
      )
    )

  table |>
    dplyr::rename(dummy_code = item_prod_code) |>
    add_item_prod_name(code_column = "dummy_code", name_column = "my_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_code, ~my_name,
        27, "Rice",
        358, "Cabbages",
        12345, NA
      )
    )
})

testthat::test_that("add_item_prod_code correctly sets new column in table", {
  table <- tibble::tibble(item_prod_name = c("Rice", "Cabbages", "Dummy item"))

  table |>
    add_item_prod_code() |>
    testthat::expect_equal(
      tibble::tribble(
        ~item_prod_name, ~item_prod_code,
        "Rice", 27,
        "Cabbages", 358,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_prod_name) |>
    add_item_prod_code(name_column = "dummy_name") |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~item_prod_code,
        "Rice", 27,
        "Cabbages", 358,
        "Dummy item", NA
      )
    )

  table |>
    dplyr::rename(dummy_name = item_prod_name) |>
    add_item_prod_code(
      name_column = "dummy_name",
      code_column = "dummy_code"
    ) |>
    testthat::expect_equal(
      tibble::tribble(
        ~dummy_name, ~dummy_code,
        "Rice", 27,
        "Cabbages", 358,
        "Dummy item", NA
      )
    )
})

testthat::test_that("add_item_prod_name does not fan out on a duplicate item_prod_code", {
  # Regression for #236: a duplicated key in the lookup fanned every input
  # row out via the left_join. items_prod used to carry 1807 twice (fixed in
  # #1484), so the lookup is now unique and must stay one row per input.
  table <- tibble::tibble(item_prod_code = c(1807, 27), value = c(100, 200))

  out <- add_item_prod_name(table)

  testthat::expect_equal(nrow(out), nrow(table))
  testthat::expect_equal(sum(out$value), sum(table$value))
})

testthat::test_that(".get_cbs_items and .get_prod_items never return a duplicate key", {
  # Same class of bug as the add_item_prod_name() test above, checked as a
  # standing invariant on the lookup tables themselves: matching
  # .get_polities()'s existing distinct() pattern, neither lookup may return
  # more than one row per code, regardless of whether the underlying
  # whep::items_cbs/items_prod happen to contain a duplicate key today.
  cbs_items <- whep:::.get_cbs_items("item_cbs_name", "item_cbs_code")
  prod_items <- whep:::.get_prod_items("item_prod_name", "item_prod_code")

  testthat::expect_equal(
    nrow(cbs_items),
    dplyr::n_distinct(cbs_items$item_cbs_code)
  )
  testthat::expect_equal(
    nrow(prod_items),
    dplyr::n_distinct(prod_items$item_prod_code)
  )
})

testthat::test_that("code_names helpers preserve empty, NA, dt immutability, and access", {
  empty_tbl <- tibble::tibble(
    area_code = integer(),
    item_cbs_code = integer(),
    item_prod_code = integer(),
    polity_code = character()
  )
  out_emp <- empty_tbl |>
    whep::add_area_name() |>
    whep::add_item_cbs_name() |>
    whep::add_item_prod_name() |>
    whep::add_polity_name() |>
    whep::add_polity_region(cols = "region")
  testthat::expect_identical(nrow(out_emp), 0L)
  testthat::expect_type(out_emp$item_cbs_code, "double")
  testthat::expect_type(out_emp$item_prod_code, "double")

  na_tbl <- tibble::tibble(
    area_code = c(1L, NA_integer_, 99999L),
    area_name_in = c("Armenia", NA_character_, "Missing"),
    item_cbs_code = c(2559L, NA_integer_, 99999L),
    item_prod_code = c(27L, NA_integer_, 99999L)
  )
  out_na <- na_tbl |>
    whep::add_area_name() |>
    whep::add_area_code(name_column = "area_name_in", code_column = "ac_out") |>
    whep::add_item_cbs_name() |>
    whep::add_item_prod_name()
  testthat::expect_identical(out_na$area_name, c("Armenia", NA, NA))
  testthat::expect_identical(out_na$ac_out, c(1L, NA_integer_, NA_integer_))
  testthat::expect_identical(out_na$item_cbs_name, c("Cottonseed", NA, NA))
  testthat::expect_identical(out_na$item_prod_name, c("Rice", NA, NA))

  # data.table caller immutability
  dt_in <- data.table::data.table(
    area_code = c(2L, 1L),
    item_cbs_code = c(2744L, 2559L),
    polity_code = c("ESP-1800-2025", "FRA-1919-2025")
  )
  snap_dt <- serialize(dt_in, NULL)
  out_dt <- dt_in |>
    whep::add_area_name() |>
    whep::add_item_cbs_name() |>
    whep::add_polity_name() |>
    whep::add_polity_region(cols = "region")
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  testthat::expect_identical(out_dt$area_name, c("Afghanistan", "Armenia"))

  # Restricted provenance preserved across lookup helpers
  r_tbl <- whep::whep_carry_access(
    tibble::tibble(area_code = c(1L, 2L), item_cbs_code = c(2559, 2744)),
    tibble::tibble(data_access = "restricted")
  )
  r_out <- r_tbl |> whep::add_area_name() |> whep::add_item_cbs_name()
  testthat::expect_s3_class(r_out, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_out), "restricted")
})

testthat::test_that("add_polity_name resolves codes, custom columns, factors, attrs, and aborts", {
  df <- tibble::tibble(
    polity_code = c(
      "ESP-1800-2025",
      "FRA-1919-2025",
      "UNKNOWN-1900-2000",
      NA_character_
    )
  )
  attr(df, "custom_tag") <- "keep_me"

  out <- whep::add_polity_name(df)
  testthat::expect_identical(
    out$polity_name,
    c("Spain", "France", NA_character_, NA_character_)
  )
  testthat::expect_identical(attr(out, "custom_tag"), "keep_me")

  # Unquoted and quoted custom polity_col + custom name_col + factor input.
  df_custom <- tibble::tibble(
    reporting_polity_code = factor(c("ESP-1800-2025", "BRA-1909-2025", NA))
  )
  out_unq <- whep::add_polity_name(
    df_custom,
    polity_col = reporting_polity_code,
    name_col = "rep_name"
  )
  out_chr <- whep::add_polity_name(
    df_custom,
    polity_col = "reporting_polity_code",
    name_col = "rep_name"
  )
  testthat::expect_identical(out_unq, out_chr)
  testthat::expect_identical(
    out_unq$rep_name,
    c("Spain", "Brazil", NA_character_)
  )

  # Overwriting an existing name_col preserves row count.
  df_over <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025"),
    polity_name = c("stale1", "stale2")
  )
  out_over <- whep::add_polity_name(df_over)
  testthat::expect_equal(nrow(out_over), 2L)
  testthat::expect_identical(out_over$polity_name, c("Spain", "France"))

  # Restricted provenance preserved.
  r_df <- whep::whep_carry_access(
    df,
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::add_polity_name(r_df)),
    "restricted"
  )

  # Abort branches.
  testthat::expect_error(whep::add_polity_name(list(a = 1)), "data frame")
  testthat::expect_error(
    whep::add_polity_name(df, polity_col = missing_col),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep::add_polity_name(df, polity_col = 123),
    "column name"
  )
  testthat::expect_error(
    whep::add_polity_name(df, polity_col = NULL),
    "column name"
  )
  testthat::expect_error(
    whep::add_polity_name(df, name_col = ""),
    "name_col"
  )
  testthat::expect_error(
    whep::add_polity_name(df, name_col = NA_character_),
    "name_col"
  )
  testthat::expect_error(
    whep::add_polity_name(df, name_col = c("a", "b")),
    "name_col"
  )
})

testthat::test_that("add_polity_region attaches default, all 10, empty, custom, and invalid cols", {
  df <- tibble::tibble(
    polity_code = c(
      "ESP-1800-2025",
      "BRA-1909-2025",
      "UNKNOWN-1900-2000",
      NA_character_
    )
  )
  attr(df, "custom_tag") <- "keep_me"

  # Default 5 regional columns match whep::polity_regions.
  out_def <- whep::add_polity_region(df)
  def_cols <- c(
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "eu27"
  )
  testthat::expect_named(out_def, c("polity_code", def_cols))
  testthat::expect_identical(attr(out_def, "custom_tag"), "keep_me")
  testthat::expect_identical(out_def$eu27, c(TRUE, FALSE, NA, NA))
  testthat::expect_true(all(is.na(out_def$region[3:4])))

  # All 10 supported grouping columns attach with exact types.
  all_cols <- whep:::.polity_region_cols()
  out_all <- whep::add_polity_region(df, cols = all_cols)
  testthat::expect_named(out_all, c("polity_code", all_cols))
  testthat::expect_type(out_all$eu27, "logical")
  testthat::expect_type(out_all$emep_core, "logical")
  testthat::expect_type(out_all$continent, "character")
  testthat::expect_identical(
    out_all$continent,
    c("Europe", "South America", NA_character_, NA_character_)
  )

  # Empty cols returns df with no columns added.
  out_zero <- whep::add_polity_region(df, cols = character(0))
  testthat::expect_identical(names(out_zero), "polity_code")

  # Custom quoted/unquoted factor polity_col and restricted provenance.
  r_fac <- whep::whep_carry_access(
    tibble::tibble(rep_pol = factor(c("ESP-1800-2025", "FRA-1919-2025"))),
    tibble::tibble(data_access = "restricted")
  )
  o_unq <- whep::add_polity_region(
    r_fac,
    cols = c("continent", "eu27"),
    polity_col = rep_pol
  )
  o_chr <- whep::add_polity_region(
    r_fac,
    cols = c("continent", "eu27"),
    polity_col = "rep_pol"
  )
  testthat::expect_identical(o_unq, o_chr)
  testthat::expect_identical(whep::whep_data_access(o_unq), "restricted")
  testthat::expect_identical(o_unq$continent, c("Europe", "Europe"))
  testthat::expect_identical(o_unq$eu27, c(TRUE, TRUE))

  # Abort branches.
  testthat::expect_error(
    whep::add_polity_region(df, cols = "not_a_region"),
    class = "rlang_error"
  )
  testthat::expect_error(whep::add_polity_region(list(a = 1)), "data frame")
  testthat::expect_error(
    whep::add_polity_region(df, polity_col = missing_col),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep::add_polity_region(df, polity_col = 123),
    "column name"
  )
})

testthat::test_that("full catalog code-to-name round-trips preserve cardinality without NAs", {
  # CBS items full round-trip.
  cbs_codes <- unique(whep::items_cbs$item_cbs_code)
  cbs_rt <- tibble::tibble(item_cbs_code = cbs_codes) |>
    whep::add_item_cbs_name() |>
    whep::add_item_cbs_code(code_column = "code_rt")
  testthat::expect_equal(nrow(cbs_rt), length(cbs_codes))
  testthat::expect_false(anyNA(cbs_rt$item_cbs_name))
  testthat::expect_identical(cbs_rt$code_rt, cbs_rt$item_cbs_code)

  # Production items full round-trip.
  prod_codes <- unique(whep::items_prod$item_prod_code)
  prod_rt <- tibble::tibble(item_prod_code = prod_codes) |>
    whep::add_item_prod_name() |>
    whep::add_item_prod_code(code_column = "code_rt")
  testthat::expect_equal(nrow(prod_rt), length(prod_codes))
  testthat::expect_false(anyNA(prod_rt$item_prod_name))
  testthat::expect_identical(prod_rt$code_rt, prod_rt$item_prod_code)

  # Full polities name resolution.
  pol_tbl <- tibble::tibble(polity_code = whep::polities$polity_code) |>
    whep::add_polity_name()
  testthat::expect_identical(pol_tbl$polity_name, whep::polities$polity_name)

  # Full polity_regions resolution across all 10 columns.
  all_cols <- whep:::.polity_region_cols()
  pr_tbl <- tibble::tibble(polity_code = whep::polity_regions$polity_code) |>
    whep::add_polity_region(cols = all_cols)
  for (col in all_cols) {
    testthat::expect_identical(pr_tbl[[col]], whep::polity_regions[[col]])
  }

  # Area code -> name -> code never fans out rows and returns valid codes.
  pol_lkp <- whep:::.get_polities(
    "area_name",
    "area_code",
    join_column = "area_code"
  )
  area_rt <- tibble::tibble(area_code = pol_lkp$area_code) |>
    whep::add_area_name() |>
    whep::add_area_code(code_column = "code_rt")
  testthat::expect_equal(nrow(area_rt), nrow(pol_lkp))
  testthat::expect_false(anyNA(area_rt$area_name))
  testthat::expect_false(anyNA(area_rt$code_rt))
})

testthat::test_that("prefix scan, column collisions, reverse lookups, and attrs behave cleanly", {
  # >64 prefix of NAs or numeric strings followed by ISO3 resolves via area_iso3c.
  na_prefix <- tibble::tibble(area_code = c(rep(NA_character_, 70L), "ESP"))
  out_na_p <- whep::add_area_name(na_prefix)
  testthat::expect_equal(nrow(out_na_p), 71L)
  testthat::expect_identical(out_na_p$area_name[[71L]], "Spain")
  testthat::expect_equal(sum(is.na(out_na_p$area_name)), 70L)

  num_prefix <- tibble::tibble(area_code = c(as.character(seq_len(70L)), "ESP"))
  out_num_p <- whep::add_area_name(num_prefix)
  testthat::expect_equal(nrow(out_num_p), 71L)
  testthat::expect_identical(out_num_p$area_name[[71L]], "Spain")
  testthat::expect_equal(sum(is.na(out_num_p$area_name)), 70L)

  # Pre-existing output column triggers dplyr::left_join fallback (.x / .y)
  # while preserving row count and restricted provenance.
  tag <- tibble::tibble(data_access = "restricted")
  r_coll <- whep::whep_carry_access(
    tibble::tibble(
      area_code = c(1L, 2L),
      area_name = c("old1", "old2"),
      item_cbs_code = c(2559, 2744),
      item_cbs_name = c("c1", "c2"),
      item_prod_code = c(27, 358),
      item_prod_name = c("p1", "p2")
    ),
    tag
  )
  c1 <- whep::add_area_name(r_coll)
  testthat::expect_true(all(c("area_name.x", "area_name.y") %in% names(c1)))
  testthat::expect_identical(c1$area_name.y, c("Armenia", "Afghanistan"))
  testthat::expect_identical(whep::whep_data_access(c1), "restricted")

  c2 <- whep::add_item_cbs_name(r_coll)
  testthat::expect_true(
    all(c("item_cbs_name.x", "item_cbs_name.y") %in% names(c2))
  )
  testthat::expect_identical(c2$item_cbs_name.y, c("Cottonseed", "Eggs"))
  testthat::expect_identical(whep::whep_data_access(c2), "restricted")

  c3 <- whep::add_item_prod_name(r_coll)
  testthat::expect_true(
    all(c("item_prod_name.x", "item_prod_name.y") %in% names(c3))
  )
  testthat::expect_identical(c3$item_prod_name.y, c("Rice", "Cabbages"))
  testthat::expect_identical(whep::whep_data_access(c3), "restricted")

  # Reverse code lookups: empty, NA, unknown, custom attrs, restricted, dt immutability.
  rev_empty <- tibble::tibble(
    area_name = character(),
    item_cbs_name = character(),
    item_prod_name = character()
  ) |>
    whep::add_area_code() |>
    whep::add_item_cbs_code() |>
    whep::add_item_prod_code()
  testthat::expect_equal(nrow(rev_empty), 0L)
  testthat::expect_named(
    rev_empty,
    c(
      "area_name",
      "item_cbs_name",
      "item_prod_name",
      "area_code",
      "item_cbs_code",
      "item_prod_code"
    )
  )

  rev_tbl <- tibble::tibble(
    item_cbs_name = c("Cottonseed", NA_character_, "Missing"),
    item_prod_name = c("Rice", NA_character_, "Missing")
  )
  attr(rev_tbl, "meta_tag") <- "v1"
  rev_r <- whep::whep_carry_access(rev_tbl, tag) |>
    whep::add_item_cbs_code() |>
    whep::add_item_prod_code()
  testthat::expect_equal(rev_r$item_cbs_code, c(2559, NA_real_, NA_real_))
  testthat::expect_equal(rev_r$item_prod_code, c(27, NA_real_, NA_real_))
  testthat::expect_identical(attr(rev_r, "meta_tag"), "v1")
  testthat::expect_identical(whep::whep_data_access(rev_r), "restricted")

  dt_rev <- data.table::data.table(
    area_name = c("Armenia", NA_character_),
    item_cbs_name = c("Eggs", "Missing"),
    item_prod_name = c("Cabbages", "Missing")
  )
  snap_rev <- serialize(dt_rev, NULL)
  out_dt_rev <- dt_rev |>
    whep::add_area_code() |>
    whep::add_item_cbs_code() |>
    whep::add_item_prod_code()
  testthat::expect_identical(serialize(dt_rev, NULL), snap_rev)
  testthat::expect_identical(out_dt_rev$area_code, c(1L, NA_integer_))
  testthat::expect_equal(out_dt_rev$item_cbs_code, c(2744, NA_real_))
  testthat::expect_equal(out_dt_rev$item_prod_code, c(358, NA_real_))

  # Missing join key column fails cleanly instead of returning silent NA.
  testthat::expect_error(
    whep::add_area_name(tibble::tibble(other = 1L))
  )
  testthat::expect_error(
    whep::add_item_cbs_code(tibble::tibble(other = "x"))
  )
})

testthat::test_that("add_area_name handles 0-row, all-NA, and digit-string character area_code", {
  tag <- tibble::tibble(data_access = "restricted")

  # 0-row character area_code (e.g. filtered ISO3 table).
  empty_chr <- tibble::tibble(area_code = character())
  attr(empty_chr, "custom_tag") <- "keep_empty"
  r_empty <- whep::whep_carry_access(empty_chr, tag)
  out_empty <- whep::add_area_name(r_empty)
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_named(out_empty, c("area_code", "area_name"))
  testthat::expect_type(out_empty$area_code, "character")
  testthat::expect_type(out_empty$area_name, "character")
  testthat::expect_identical(attr(out_empty, "custom_tag"), "keep_empty")
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")

  # All-NA character area_code.
  na_chr <- tibble::tibble(area_code = c(NA_character_, NA_character_))
  attr(na_chr, "custom_tag") <- "keep_na"
  r_na <- whep::whep_carry_access(na_chr, tag)
  out_na <- whep::add_area_name(r_na)
  testthat::expect_equal(nrow(out_na), 2L)
  testthat::expect_identical(out_na$area_code, c(NA_character_, NA_character_))
  testthat::expect_identical(out_na$area_name, c(NA_character_, NA_character_))
  testthat::expect_identical(attr(out_na, "custom_tag"), "keep_na")
  testthat::expect_identical(whep::whep_data_access(out_na), "restricted")

  # Digit-string character area_code resolves numeric FAOSTAT codes cleanly
  # without warning on large digit strings and preserves character key type.
  dig_chr <- tibble::tibble(
    area_code = c("1", "2", "4444", "999999999999999", NA_character_)
  )
  attr(dig_chr, "custom_tag") <- "keep_dig"
  r_dig <- whep::whep_carry_access(dig_chr, tag)
  out_dig <- testthat::expect_no_warning(whep::add_area_name(r_dig))
  testthat::expect_type(out_dig$area_code, "character")
  testthat::expect_identical(
    out_dig$area_name,
    c("Armenia", "Afghanistan", NA_character_, NA_character_, NA_character_)
  )
  testthat::expect_identical(attr(out_dig, "custom_tag"), "keep_dig")
  testthat::expect_identical(whep::whep_data_access(out_dig), "restricted")

  # Pre-existing area_name column triggers dplyr::left_join fallback cleanly.
  coll_empty <- whep::add_area_name(
    tibble::tibble(area_code = character(), area_name = character())
  )
  testthat::expect_equal(nrow(coll_empty), 0L)
  testthat::expect_true(
    all(c("area_name.x", "area_name.y") %in% names(coll_empty))
  )

  coll_na <- whep::add_area_name(
    tibble::tibble(area_code = NA_character_, area_name = "old")
  )
  testthat::expect_identical(coll_na$area_name.x, "old")
  testthat::expect_identical(coll_na$area_name.y, NA_character_)

  coll_dig <- whep::add_area_name(
    tibble::tibble(area_code = c("1", "2"), area_name = c("old1", "old2"))
  )
  testthat::expect_identical(coll_dig$area_name.x, c("old1", "old2"))
  testthat::expect_identical(coll_dig$area_name.y, c("Armenia", "Afghanistan"))

  # data.table with digit-string character area_code stays immutable.
  dt_dig <- data.table::data.table(area_code = c("2", "1"))
  snap_dig <- serialize(dt_dig, NULL)
  out_dt <- whep::add_area_name(dt_dig)
  testthat::expect_identical(serialize(dt_dig, NULL), snap_dig)
  testthat::expect_identical(out_dt$area_name, c("Afghanistan", "Armenia"))
})
