# Offline tests for diga_crop_bridge.csv, read_diga_crop_bridge(), and
# map_diga_crops_to_items() (zero network / external I/O)

.dcb_expected_iia_crops <- function() {
  c(
    "barley",
    "beans",
    "cacao",
    "coffee",
    "cotton",
    "cotton_seed",
    "flax_fibre",
    "groundnut",
    "hemp_fibre",
    "hemp_seed",
    "hops",
    "jute",
    "linseed",
    "maize",
    "manila_hemp",
    "mulberry",
    "oats",
    "potatoes",
    "rapeseed",
    "rice",
    "rye",
    "sesame",
    "soybean",
    "sugar_beet",
    "sugar_cane",
    "tea",
    "tobacco",
    "vine_table",
    "vine_wine",
    "wheat"
  )
}

.dcb_expected_fao1949_crops <- function() {
  c(
    "abaca (manila fiber)",
    "bananas",
    "barley",
    "broad beans",
    "cacao: area in selected countries",
    "cacao: production",
    "cassava",
    "chick-peas",
    "citrus fruit",
    "coffee: area in selected countries",
    "coffee: production",
    "cotton (ginned)",
    "cottonseed",
    "dates: production",
    "dry beans",
    "dry peas",
    "figs: production",
    "flax fiber",
    "grapes for wine and wine production",
    "groundnuts",
    "hemp fiber (cannabis sativa)",
    "hempseed",
    "henequen",
    "hops",
    "jute",
    "lentils",
    "linseed",
    "m",
    "maize",
    "mixed grain",
    "natural rubber: production",
    "oats",
    "olives and olive oil",
    "potatoes",
    "raisins",
    "rapeseed",
    "rice (paddy)",
    "rye",
    "s",
    "sesame seed",
    "sisal",
    "soybeans",
    "sugar beets",
    "sugar cane",
    "sugar, raw: production",
    "sunflower seed",
    "sweet potatoes and yams",
    "t",
    "tea: area in selected countries",
    "tea: production",
    "tobacco",
    "total grapes",
    "wheat"
  )
}

.dcb_fixture_diga_csv <- function(path) {
  df <- tibble::tribble(
    ~crop,        ~region,   ~line_fr,     ~line_en,  ~variable,    ~unit,           ~period, ~value_printed, ~ref,
    "maize",      "EUROPE.", "Albanie",    "Albania", "area",       "1000 ha",       "1938",  "93",           "iia-1938-39/p318/crops@81/r003/c07",
    "rice",       "EUROPE.", "Italie",     "Italy",   "production", "1000 quintals", "1938",  "7.913",        "iia-1938-39/p325/crops@1/r010/c03",
    "vine_table", "EUROPE.", "Albanie a)", "Albania", "production", "1000 quintals", "1934",  "123",          "iia-1938-39/p355/crops@1/r002/c02",
    "vine_wine",  "EUROPE.", "Allemagne",  "Germany", "production", "1000 hl",       "1934",  "4.210",        "iia-1938-39/p351/crops@1/r002/c02",
    "mulberry",   "EUROPE.", "Bulgarie",   "Bulgaria", "production", "1000 quintals", "1934",  "232",          "iia-1938-39/p405/crops@3/r002/c02",
    "spelt",      "EUROPE.", "Suisse",     "Switzerland", "area",   "1000 ha",       "1938",  "12",           "iia-1938-39/p316/crops@1/r003/c07",
    "",           "EUROPE.", "France",     "France",  "area",       "1000 ha",       "1938",  "...",          "iia-1938-39/p316/crops@1/r004/c07"
  )
  readr::write_csv(df, path, na = "")
  invisible(path)
}

# -- Packaged bridge table invariants ------------------------------------------

testthat::test_that("packaged diga_crop_bridge.csv satisfies foreign-key and uniqueness invariants", {
  br <- whep::read_diga_crop_bridge()

  testthat::expect_s3_class(br, "tbl_df")
  testthat::expect_false(inherits(br, "spec_tbl_df"))
  testthat::expect_identical(
    names(br),
    c(
      "diga_crop",
      "source_slug",
      "item_prod_code",
      "item_cbs_code",
      "item_prod_name",
      "mapping_type",
      "basis_note"
    )
  )
  testthat::expect_type(br$diga_crop, "character")
  testthat::expect_type(br$source_slug, "character")
  testthat::expect_type(br$item_prod_code, "integer")
  testthat::expect_type(br$item_cbs_code, "integer")
  testthat::expect_type(br$item_prod_name, "character")
  testthat::expect_type(br$mapping_type, "character")
  testthat::expect_type(br$basis_note, "character")

  # Invariant: zero duplicate (diga_crop, source_slug) composite keys
  comp_key <- paste0(
    tolower(stringr::str_squish(br$diga_crop)),
    "\r",
    dplyr::coalesce(tolower(stringr::str_squish(br$source_slug)), "")
  )
  testthat::expect_equal(anyDuplicated(comp_key), 0L)

  # All 30 real iia-1938-39 crop slugs and all 53 fao-crops-1949 slugs covered
  br_iia <- whep::read_diga_crop_bridge(source_slug = "iia-1938-39")
  br_fao <- whep::read_diga_crop_bridge(source_slug = "fao-crops-1949")
  testthat::expect_true(all(.dcb_expected_iia_crops() %in% br_iia$diga_crop))
  testthat::expect_true(all(
    .dcb_expected_fao1949_crops() %in% br_fao$diga_crop
  ))
  testthat::expect_false(any(c("m", "s", "t") %in% br_iia$diga_crop))
  testthat::expect_equal(anyDuplicated(br_fao$diga_crop), 0L)
  testthat::expect_equal(nrow(br), 72L)

  # Invariant: every non-NA item_prod_code exists in whep::items_prod_full
  non_na_prod <- stats::na.omit(br$item_prod_code)
  testthat::expect_gt(length(non_na_prod), 0L)
  testthat::expect_true(all(
    as.character(non_na_prod) %in% whep::items_prod_full$item_prod_code
  ))

  # Invariant: item_cbs_code and item_prod_name match items_prod_full verbatim
  mapped_rows <- dplyr::filter(br, !is.na(.data$item_prod_code))
  ref <- whep::items_prod_full |>
    dplyr::transmute(
      item_prod_code_chr = as.character(.data$item_prod_code),
      ref_cbs_code = as.integer(.data$item_cbs_code),
      ref_prod_name = as.character(.data$item_prod)
    )
  checked <- mapped_rows |>
    dplyr::mutate(item_prod_code_chr = as.character(.data$item_prod_code)) |>
    dplyr::left_join(
      ref,
      by = "item_prod_code_chr",
      relationship = "many-to-one"
    )

  testthat::expect_equal(checked$item_cbs_code, checked$ref_cbs_code)
  testthat::expect_equal(checked$item_prod_name, checked$ref_prod_name)

  # Transparent basis documentation for nuanced and unmapped crops
  rice_row <- dplyr::filter(br, .data$diga_crop == "rice")
  testthat::expect_equal(rice_row$item_prod_code, 27L)
  testthat::expect_equal(rice_row$item_cbs_code, 2807L)
  testthat::expect_equal(rice_row$mapping_type, "exact")
  testthat::expect_match(rice_row$basis_note, "paddy", ignore.case = TRUE)
  testthat::expect_match(rice_row$basis_note, "milled", ignore.case = TRUE)

  vt_row <- dplyr::filter(br, .data$diga_crop == "vine_table")
  vw_row <- dplyr::filter(br, .data$diga_crop == "vine_wine")
  testthat::expect_equal(vt_row$item_prod_code, 560L)
  testthat::expect_equal(vt_row$item_cbs_code, 2620L)
  testthat::expect_equal(vt_row$mapping_type, "aggregate")
  testthat::expect_equal(vw_row$item_prod_code, 564L)
  testthat::expect_equal(vw_row$item_cbs_code, 2655L)
  testthat::expect_equal(vw_row$mapping_type, "aggregate")

  mul_row <- dplyr::filter(br, .data$diga_crop == "mulberry")
  testthat::expect_true(is.na(mul_row$item_prod_code))
  testthat::expect_true(is.na(mul_row$item_cbs_code))
  testthat::expect_true(is.na(mul_row$item_prod_name))
  testthat::expect_equal(mul_row$mapping_type, "unmapped")
  testthat::expect_match(mul_row$basis_note, "leaf", ignore.case = TRUE)

  # FAO 1949 basis nuances: dried fruits unmapped, composites aggregate, M/S/T scoped
  figs_row <- dplyr::filter(br, .data$diga_crop == "figs: production")
  testthat::expect_true(is.na(figs_row$item_prod_code))
  testthat::expect_equal(figs_row$mapping_type, "unmapped")
  testthat::expect_match(figs_row$basis_note, "dried", ignore.case = TRUE)

  raisins_row <- dplyr::filter(br, .data$diga_crop == "raisins")
  testthat::expect_true(is.na(raisins_row$item_prod_code))
  testthat::expect_equal(raisins_row$mapping_type, "unmapped")
  testthat::expect_match(raisins_row$basis_note, "561", ignore.case = TRUE)

  spy_row <- dplyr::filter(br, .data$diga_crop == "sweet potatoes and yams")
  testthat::expect_true(is.na(spy_row$item_prod_code))
  testthat::expect_equal(spy_row$mapping_type, "aggregate")

  hen_row <- dplyr::filter(br, .data$diga_crop == "henequen")
  testthat::expect_equal(hen_row$item_prod_code, 800L)
  testthat::expect_equal(hen_row$item_cbs_code, 2667L)
  testthat::expect_equal(hen_row$mapping_type, "aggregate")

  sraw_row <- dplyr::filter(br, .data$diga_crop == "sugar, raw: production")
  testthat::expect_equal(sraw_row$item_prod_code, 162L)
  testthat::expect_equal(sraw_row$item_cbs_code, 2542L)
  testthat::expect_equal(sraw_row$mapping_type, "aggregate")

  mst_rows <- dplyr::filter(br, .data$diga_crop %in% c("m", "s", "t"))
  testthat::expect_true(all(mst_rows$source_slug == "fao-crops-1949"))
  testthat::expect_equal(
    mst_rows$item_prod_code[match(c("m", "s", "t"), mst_rows$diga_crop)],
    c(79L, 83L, NA_integer_)
  )
  testthat::expect_equal(
    mst_rows$mapping_type[match(c("m", "s", "t"), mst_rows$diga_crop)],
    c("exact", "exact", "aggregate")
  )
})

testthat::test_that("read_diga_crop_bridge satisfies pointblank expectations", {
  testthat::skip_if_not_installed("pointblank")

  br <- whep::read_diga_crop_bridge()
  pointblank::expect_col_exists(
    br,
    columns = c(
      "diga_crop",
      "source_slug",
      "item_prod_code",
      "item_cbs_code",
      "item_prod_name",
      "mapping_type",
      "basis_note"
    )
  )
  pointblank::expect_col_vals_not_null(
    br,
    columns = c("diga_crop", "mapping_type", "basis_note")
  )
  pointblank::expect_col_vals_in_set(
    br,
    columns = "mapping_type",
    set = c("exact", "aggregate", "unmapped")
  )
  pointblank::expect_rows_distinct(br, columns = c("diga_crop", "source_slug"))
})

testthat::test_that("read_diga_crop_bridge reads custom CSV and aborts on bad path", {
  td <- withr::local_tempdir()
  fp <- file.path(td, "custom_bridge.csv")
  readr::write_csv(
    tibble::tribble(
      ~diga_crop, ~item_prod_code, ~item_cbs_code, ~item_prod_name, ~mapping_type, ~basis_note,
      "wheat",    15L,             2511L,          "Wheat",         "exact",       "Custom test.",
      "mixed",    NA_integer_,     NA_integer_,    NA_character_,   "aggregate",   "Composite."
    ),
    fp,
    na = ""
  )

  br <- whep::read_diga_crop_bridge(fp)
  testthat::expect_equal(nrow(br), 2L)
  testthat::expect_equal(br$item_prod_code, c(15L, NA_integer_))
  testthat::expect_equal(br$mapping_type, c("exact", "aggregate"))

  testthat::expect_error(
    whep::read_diga_crop_bridge(""),
    class = "whep_diga_bridge_invalid_path"
  )
  testthat::expect_error(
    whep::read_diga_crop_bridge(NA_character_),
    class = "whep_diga_bridge_invalid_path"
  )
  testthat::expect_error(
    whep::read_diga_crop_bridge(file.path(td, "does_not_exist.csv")),
    class = "whep_diga_bridge_missing_file"
  )
  testthat::expect_error(
    whep::read_diga_crop_bridge(td),
    class = "whep_diga_bridge_missing_file"
  )
  testthat::expect_error(
    whep::read_diga_crop_bridge(source_slug = ""),
    class = "whep_diga_bridge_invalid_arg"
  )
  testthat::expect_error(
    whep::read_diga_crop_bridge(source_slug = NA_character_),
    class = "whep_diga_bridge_invalid_arg"
  )
})

testthat::test_that("map_diga_crops_to_items handles fao-crops-1949 wide exports, source_slug scoping, and precedence", {
  td <- withr::local_tempdir()

  # Synthetic fao-crops-1949 directory: Table 12 (M/S/T), Table 39 (figs), Table 53 (rubber)
  readr::write_csv(
    tibble::tribble(
      ~`_ref`,                         ~label,  ~crop, ~prod_1948,
      "fao-crops-1949/p35/crops@1/r1", "India", "M",   "5000",
      "fao-crops-1949/p35/crops@1/r2", "India", "S",   "4000",
      "fao-crops-1949/p35/crops@1/r3", "Egypt", "T",   "600",
      "fao-crops-1949/p35/crops@1/r4", "Total", "",    "9600"
    ),
    file.path(td, "p35_crops.csv"),
    na = ""
  )
  readr::write_csv(
    tibble::tribble(
      ~`_ref`,                         ~label,   ~prod_1948,
      "fao-crops-1949/p82/crops@1/r1", "Greece", "24"
    ),
    file.path(td, "p82_crops.csv"),
    na = ""
  )
  readr::write_csv(
    tibble::tribble(
      ~`_ref`,                        ~text,
      "fao-crops-1949/p82/head@1/r1", "TABLE 39. - FIGS: Production",
      "fao-crops-1949/p82/head@1/r2", "( . . 1 000 metric tons . . )"
    ),
    file.path(td, "p82_head.csv"),
    na = ""
  )
  readr::write_csv(
    tibble::tribble(
      ~`_ref`,                          ~label,   ~prod_1948,
      "fao-crops-1949/p102/crops@1/r1", "Malaya", "700"
    ),
    file.path(td, "p102_crops.csv"),
    na = ""
  )
  readr::write_csv(
    tibble::tribble(
      ~`_ref`,                         ~text,
      "fao-crops-1949/p102/head@1/r1", "TABLE 53. - NATURAL RUBBER: Production",
      "fao-crops-1949/p102/head@1/r2", "( . . 1 000 metric tons . . )"
    ),
    file.path(td, "p102_head.csv"),
    na = ""
  )

  fao <- whep::read_diga_exports_dir(td, resolve_polity = FALSE)
  mapped <- whep::map_diga_crops_to_items(fao)

  testthat::expect_equal(nrow(mapped), nrow(fao))
  m_row <- dplyr::filter(mapped, .data$item == "M")
  s_row <- dplyr::filter(mapped, .data$item == "S")
  t_row <- dplyr::filter(mapped, .data$item == "T")
  f_row <- dplyr::filter(mapped, .data$item == "figs: production")
  r_row <- dplyr::filter(mapped, .data$item == "natural rubber: production")

  testthat::expect_equal(m_row$item_prod_code, 79L)
  testthat::expect_equal(m_row$item_cbs_code, 2517L)
  testthat::expect_equal(m_row$mapping_type, "exact")
  testthat::expect_equal(s_row$item_prod_code, 83L)
  testthat::expect_equal(s_row$item_cbs_code, 2518L)
  testthat::expect_equal(s_row$mapping_type, "exact")
  testthat::expect_true(is.na(t_row$item_prod_code))
  testthat::expect_equal(t_row$mapping_type, "aggregate")
  testthat::expect_true(is.na(f_row$item_prod_code))
  testthat::expect_equal(f_row$mapping_type, "unmapped")
  testthat::expect_false(is.na(f_row$basis_note))
  testthat::expect_equal(r_row$item_prod_code, 836L)
  testthat::expect_equal(r_row$item_cbs_code, 2672L)
  testthat::expect_equal(r_row$mapping_type, "exact")

  # Source-scoped keys M/S/T do NOT leak into other books or unscoped data
  mixed <- tibble::tribble(
    ~item,   ~source_slug,
    "m",     "fao-crops-1949",
    "m",     "iia-1938-39",
    "m",     NA_character_,
    "wheat", "fao-crops-1949",
    "wheat", "iia-1938-39"
  )
  res_mix <- whep::map_diga_crops_to_items(mixed)
  testthat::expect_equal(
    res_mix$item_prod_code,
    c(79L, NA_integer_, NA_integer_, 15L, 15L)
  )
  testthat::expect_equal(
    res_mix$mapping_type,
    c("exact", "unmapped", "unmapped", "exact", "exact")
  )

  # Explicit source_slug argument overrides missing or differing column
  no_src <- tibble::tibble(item = c("m", "s", "wheat"))
  testthat::expect_equal(
    whep::map_diga_crops_to_items(no_src)$item_prod_code,
    c(NA_integer_, NA_integer_, 15L)
  )
  testthat::expect_equal(
    whep::map_diga_crops_to_items(
      no_src,
      source_slug = "fao-crops-1949"
    )$item_prod_code,
    c(79L, 83L, 15L)
  )

  # Scoped override (even explicit unmapped) shadows unscoped default
  ovr_bridge <- tibble::tribble(
    ~diga_crop, ~source_slug,   ~item_prod_code, ~item_cbs_code, ~mapping_type, ~basis_note,
    "beans",    NA_character_,  176L,            2546L,          "exact",       "Default dry beans.",
    "beans",    "special-book", NA_integer_,     NA_integer_,    "unmapped",    "Green beans excluded."
  )
  ovr_obs <- tibble::tibble(
    item = c("beans", "beans"),
    source_slug = c("iia-1938-39", "special-book")
  )
  res_ovr <- whep::map_diga_crops_to_items(ovr_obs, bridge = ovr_bridge)
  testthat::expect_equal(res_ovr$item_prod_code, c(176L, NA_integer_))
  testthat::expect_equal(res_ovr$mapping_type, c("exact", "unmapped"))
  testthat::expect_equal(
    res_ovr$basis_note,
    c("Default dry beans.", "Green beans excluded.")
  )

  # Invalid source_slug argument aborts cleanly
  testthat::expect_error(
    whep::map_diga_crops_to_items(no_src, source_slug = ""),
    class = "whep_diga_bridge_invalid_arg"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(no_src, source_slug = c("a", "b")),
    class = "whep_diga_bridge_invalid_arg"
  )
})

# -- Mapping onto read_diga_crop_export() / read_diga_exports_dir() ------------

testthat::test_that("map_diga_crops_to_items joins cleanly onto read_diga_crop_export output", {
  td <- withr::local_tempdir()
  fp <- file.path(td, "iia-1938-39_sample.csv")
  .dcb_fixture_diga_csv(fp)

  exported <- whep::read_diga_crop_export(fp)
  mapped <- whep::map_diga_crops_to_items(exported)

  # Row-count preservation invariant
  testthat::expect_s3_class(mapped, "tbl_df")
  testthat::expect_equal(nrow(mapped), nrow(exported))
  testthat::expect_identical(mapped$diga_ref, exported$diga_ref)

  # Mapped exact, aggregate, curated unmapped, unseen, and NA rows
  testthat::expect_equal(
    mapped$item_prod_code,
    c(56L, 27L, 560L, 564L, NA_integer_, NA_integer_, NA_integer_)
  )
  testthat::expect_equal(
    mapped$item_cbs_code,
    c(2514L, 2807L, 2620L, 2655L, NA_integer_, NA_integer_, NA_integer_)
  )
  testthat::expect_equal(
    mapped$mapping_type,
    c(
      "exact",
      "exact",
      "aggregate",
      "aggregate",
      "unmapped",
      "unmapped",
      "unmapped"
    )
  )
  # Curated unmapped crop keeps its documented basis_note; unseen/NA stays NA
  testthat::expect_false(is.na(mapped$basis_note[[5L]]))
  testthat::expect_true(is.na(mapped$basis_note[[6L]]))
  testthat::expect_true(is.na(mapped$basis_note[[7L]]))

  # Composes cleanly with WHEP name lookup helpers
  named <- mapped |>
    whep::add_item_prod_name() |>
    whep::add_item_cbs_name()
  testthat::expect_equal(
    named$item_prod_name[1:4],
    c("Maize (corn)", "Rice", "Grapes", "Wine")
  )
  testthat::expect_true(all(is.na(named$item_prod_name[5:7])))
  testthat::expect_equal(
    named$item_cbs_name[1:2],
    c("Maize and products", "Rice and products")
  )
})

testthat::test_that("map_diga_crops_to_items satisfies pointblank expectations", {
  testthat::skip_if_not_installed("pointblank")

  td <- withr::local_tempdir()
  fp <- file.path(td, "iia-1938-39_sample.csv")
  .dcb_fixture_diga_csv(fp)

  mapped <- whep::read_diga_exports_dir(td) |>
    whep::map_diga_crops_to_items()

  pointblank::expect_col_exists(
    mapped,
    columns = c(
      "polity_code",
      "item",
      "item_prod_code",
      "item_cbs_code",
      "mapping_type",
      "basis_note"
    )
  )
  pointblank::expect_col_vals_not_null(mapped, columns = "mapping_type")
  pointblank::expect_col_vals_in_set(
    mapped,
    columns = "mapping_type",
    set = c("exact", "aggregate", "unmapped")
  )
})

testthat::test_that("map_diga_crops_to_items supports raw crop column, custom crop_col, case-folding, and 0-row input", {
  raw_tbl <- tibble::tribble(
    ~crop,      ~value,
    " Wheat ",  10,
    "RICE",     20,
    "unknown",  30
  )
  res_auto <- whep::map_diga_crops_to_items(raw_tbl)
  res_expl <- whep::map_diga_crops_to_items(raw_tbl, crop_col = "crop")
  testthat::expect_identical(res_auto, res_expl)
  testthat::expect_equal(res_auto$crop, raw_tbl$crop)
  testthat::expect_equal(res_auto$item_prod_code, c(15L, 27L, NA_integer_))
  testthat::expect_equal(res_auto$mapping_type, c("exact", "exact", "unmapped"))

  custom_col <- tibble::tibble(slug = c("barley", "oats"), value = c(1, 2))
  res_custom <- whep::map_diga_crops_to_items(custom_col, crop_col = "slug")
  testthat::expect_equal(res_custom$item_prod_code, c(44L, 75L))

  # Ambiguous table with both item and crop requires explicit crop_col
  both_cols <- tibble::tibble(item = "wheat", crop = "barley")
  testthat::expect_error(
    whep::map_diga_crops_to_items(both_cols),
    class = "whep_diga_bridge_ambiguous_col"
  )
  testthat::expect_equal(
    whep::map_diga_crops_to_items(both_cols, crop_col = "crop")$item_prod_code,
    44L
  )

  # 0-row input returns typed 0-row tibble
  empty <- tibble::tibble(item = character(0L), value = numeric(0L))
  res_empty <- whep::map_diga_crops_to_items(empty)
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_type(res_empty$item_prod_code, "integer")
  testthat::expect_type(res_empty$item_cbs_code, "integer")
  testthat::expect_type(res_empty$mapping_type, "character")
  testthat::expect_type(res_empty$basis_note, "character")
})

# -- Custom bridge overrides & failure branches --------------------------------

testthat::test_that("map_diga_crops_to_items accepts minimal custom bridge overrides", {
  custom_bridge <- tibble::tribble(
    ~diga_crop,   ~item_prod_code, ~item_cbs_code, ~mapping_type, ~basis_note,
    "spelt",      15L,             2511L,          "aggregate",   "Grouped into wheat.",
    "citrus_mix", NA_integer_,     NA_integer_,    "aggregate",   "Multi-item citrus."
  )
  obs <- tibble::tibble(
    item = c("spelt", "citrus_mix", "wheat", NA_character_),
    value = c(10, 20, 30, 40)
  )

  res <- whep::map_diga_crops_to_items(obs, bridge = custom_bridge)
  testthat::expect_equal(nrow(res), 4L)
  testthat::expect_equal(
    res$item_prod_code,
    c(15L, NA_integer_, NA_integer_, NA_integer_)
  )
  testthat::expect_equal(
    res$mapping_type,
    c("aggregate", "aggregate", "unmapped", "unmapped")
  )
  testthat::expect_equal(
    res$basis_note,
    c("Grouped into wheat.", "Multi-item citrus.", NA_character_, NA_character_)
  )
})

testthat::test_that("map_diga_crops_to_items aborts cleanly on invalid inputs and malformed bridges", {
  ok_df <- tibble::tibble(item = "wheat", value = 10)

  # Invalid data / missing or bad crop_col / column collision
  testthat::expect_error(
    whep::map_diga_crops_to_items("not_a_df"),
    class = "whep_diga_bridge_invalid_data"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(tibble::tibble(x = "wheat")),
    class = "whep_diga_bridge_missing_col"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(ok_df, crop_col = "missing_col"),
    class = "whep_diga_bridge_missing_col"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(ok_df, crop_col = ""),
    class = "whep_diga_bridge_invalid_arg"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      tibble::tibble(item = "wheat", item_prod_code = 15L)
    ),
    class = "whep_diga_bridge_col_exists"
  )

  # Invalid bridge schema
  testthat::expect_error(
    whep::map_diga_crops_to_items(ok_df, bridge = "bad"),
    class = "whep_diga_bridge_schema"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(diga_crop = "wheat")
    ),
    class = "whep_diga_bridge_schema"
  )

  # Missing or duplicate bridge keys
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = NA_character_,
        item_prod_code = 15L,
        item_cbs_code = 2511L,
        mapping_type = "exact",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_invalid_key"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = c("wheat", "Wheat"),
        item_prod_code = c(15L, 15L),
        item_cbs_code = c(2511L, 2511L),
        mapping_type = c("exact", "exact"),
        basis_note = c("a", "b")
      )
    ),
    class = "whep_diga_bridge_duplicate_key"
  )

  # Invalid mapping_type & row-level contract violations
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = "wheat",
        item_prod_code = 15L,
        item_cbs_code = 2511L,
        mapping_type = "approx",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_invalid_type"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = "wheat",
        item_prod_code = NA_integer_,
        item_cbs_code = 2511L,
        mapping_type = "exact",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_invalid_row"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = "mulberry",
        item_prod_code = 15L,
        item_cbs_code = NA_integer_,
        mapping_type = "unmapped",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_invalid_row"
  )

  # Non-integer and unknown foreign-key item codes
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = "wheat",
        item_prod_code = "abc",
        item_cbs_code = 2511L,
        mapping_type = "exact",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_invalid_code"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = "wheat",
        item_prod_code = 15.5,
        item_cbs_code = 2511L,
        mapping_type = "exact",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_invalid_code"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = "wheat",
        item_prod_code = 999999L,
        item_cbs_code = 2511L,
        mapping_type = "exact",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_unknown_code"
  )
  testthat::expect_error(
    whep::map_diga_crops_to_items(
      ok_df,
      bridge = tibble::tibble(
        diga_crop = "wheat",
        item_prod_code = 15L,
        item_cbs_code = 999999L,
        mapping_type = "exact",
        basis_note = "x"
      )
    ),
    class = "whep_diga_bridge_unknown_code"
  )
})

testthat::test_that("map_diga_crops_to_items rejects NaN and integer-overflow double codes cleanly", {
  obs <- tibble::tibble(
    polity_code = "ALB-1913-2025",
    item = "maize",
    year = 1938L,
    variable = "area",
    value = 93
  )
  bad_doubles <- list(
    NaN,
    3e9,
    -3e9,
    as.double(.Machine$integer.max) + 1,
    -(as.double(.Machine$integer.max) + 1),
    Inf,
    -Inf
  )

  purrr::walk(bad_doubles, \(bad) {
    br_prod <- tibble::tibble(
      diga_crop = "maize",
      item_prod_code = bad,
      item_cbs_code = NA_integer_,
      mapping_type = "unmapped",
      basis_note = ""
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::map_diga_crops_to_items(obs, bridge = br_prod),
        class = "whep_diga_bridge_invalid_code"
      )
    )

    br_cbs <- tibble::tibble(
      diga_crop = "maize",
      item_prod_code = NA_integer_,
      item_cbs_code = bad,
      mapping_type = "unmapped",
      basis_note = ""
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::map_diga_crops_to_items(obs, bridge = br_cbs),
        class = "whep_diga_bridge_invalid_code"
      )
    )
  })

  # Valid whole doubles (including NA_real_ and INT_MAX boundary) coerce cleanly
  testthat::expect_identical(
    whep:::.dcb_parse_int_col(
      c(15, NA_real_, as.double(.Machine$integer.max)),
      "item_prod_code"
    ),
    c(15L, NA_integer_, .Machine$integer.max)
  )

  # Character integer overflow also aborts with whep_diga_bridge_invalid_code
  testthat::expect_error(
    whep:::.dcb_parse_int_col("3000000000", "item_prod_code"),
    class = "whep_diga_bridge_invalid_code"
  )
})
