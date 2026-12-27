# Offline invariant tests for core polity/code lookup helpers,
# ensure_columns(), and check_supply_use_balance().

.inv_schema_proto <- function() {
  tibble::tibble(
    id = integer(),
    amount = double(),
    flag = logical(),
    tier = factor(levels = c("low", "mid", "high")),
    rank = ordered(levels = c("c", "b", "a")),
    obs_date = as.Date(character()),
    obs_time = as.POSIXct(character(), tz = "UTC"),
    label = character(),
    meta = list()
  )
}

.inv_balanced_cbs <- function() {
  tibble::tribble(
    ~year , ~polity_code    , ~reporting_polity_code , ~item_cbs_code , ~unit ,
    ~production , ~import , ~stock_withdrawal ,
    ~export , ~food , ~feed , ~seed , ~processing , ~processing_primary ,
    ~other_uses , ~stock_addition , ~losses , ~tourist_consumption ,
    ~residuals , ~balance_discrepancy ,
    2000L , "ESP-1800-2025" , "ESP-1800-2025"        ,          2511L , "t"   ,
    5000        , 1000    , 200               ,
    600     , 3200  , 1100  , 250   , 500         , 0                   ,
    150         , 100             , 200     , 100                  ,
    0          , 0                    ,
    2000L , "FRA-1919-2025" , "FRA-1919-2025"        ,          2559L , "t"   ,
    4000        , 0       , 0                 ,
    0       , 0     , 0     , 0     , 0           , 4000                ,
    0           , 0               , 0       , 0                    ,
    0          , 0                    ,
    2000L , "DEU-1990-2025" , "DEU-1990-2025"        ,          2514L , "t"   ,
    0           , 0       , 0                 ,
    0       , 0     , 0     , 0     , 0           , 0                   ,
    0           , 0               , 0       , 0                    ,
    0          , 0
  )
}

# ---- Lookup row-count, order, payload, and NA-retention invariants -----------

testthat::test_that("area lookups preserve row count, order, and NA gaps", {
  all_codes <- sort(unique(stats::na.omit(
    whep::polity_area_crosswalk$area_code
  )))
  testthat::expect_gt(length(all_codes), 200L)

  # Full crosswalk codes + duplicates + unknown code + NA
  dup_codes <- c(all_codes, 1L, 1L, 203L, 999999L, NA_integer_)
  inp_codes <- tibble::tibble(
    row_id = seq_along(dup_codes),
    area_code = dup_codes,
    mass = seq_along(dup_codes) * 1.5
  )

  out_names <- whep::add_area_name(inp_codes)
  testthat::expect_s3_class(out_names, "tbl_df")
  testthat::expect_identical(nrow(out_names), nrow(inp_codes))
  testthat::expect_identical(out_names$row_id, inp_codes$row_id)
  testthat::expect_equal(sum(out_names$mass), sum(inp_codes$mass))

  n_cat <- length(all_codes)
  testthat::expect_false(anyNA(out_names$area_name[seq_len(n_cat + 3L)]))
  testthat::expect_identical(
    out_names$area_name[c(n_cat + 4L, n_cat + 5L)],
    c(NA_character_, NA_character_)
  )

  # Reverse lookup over all resolved names + duplicates + unknown + NA
  rev_names <- c(
    out_names$area_name[seq_len(n_cat)],
    "Spain",
    "Spain",
    "Atlantis",
    NA_character_
  )
  inp_names <- tibble::tibble(
    row_id = seq_along(rev_names),
    area_name = rev_names,
    mass = seq_along(rev_names) * 2.0
  )
  out_codes <- whep::add_area_code(inp_names)
  testthat::expect_s3_class(out_codes, "tbl_df")
  testthat::expect_identical(nrow(out_codes), nrow(inp_names))
  testthat::expect_identical(out_codes$row_id, inp_names$row_id)
  testthat::expect_equal(sum(out_codes$mass), sum(inp_names$mass))
  testthat::expect_identical(out_codes$area_code[seq_len(n_cat)], all_codes)
  testthat::expect_identical(
    out_codes$area_code[c(n_cat + 1L, n_cat + 2L)],
    c(203L, 203L)
  )
  testthat::expect_identical(
    out_codes$area_code[c(n_cat + 3L, n_cat + 4L)],
    c(NA_integer_, NA_integer_)
  )

  # ISO3 and digit-string character keys preserve row count and NA gaps
  iso_inp <- tibble::tibble(
    row_id = 1:5,
    area_code = c("ESP", "ETH", "SDN", "ZZZ", NA_character_)
  )
  iso_out <- whep::add_area_name(iso_inp)
  testthat::expect_identical(nrow(iso_out), nrow(iso_inp))
  testthat::expect_identical(iso_out$row_id, iso_inp$row_id)
  testthat::expect_identical(
    iso_out$area_name,
    c("Spain", "Ethiopia", "Sudan", NA_character_, NA_character_)
  )

  dig_inp <- tibble::tibble(
    row_id = 1:4,
    my_code = c("203", "203", "999999", NA_character_)
  )
  dig_out <- whep::add_area_name(
    dig_inp,
    code_column = "my_code",
    name_column = "my_name"
  )
  testthat::expect_identical(nrow(dig_out), nrow(dig_inp))
  testthat::expect_identical(
    dig_out$my_name,
    c("Spain", "Spain", NA_character_, NA_character_)
  )

  # Zero-row inputs stay zero-row with expected column types
  empty_c <- whep::add_area_name(tibble::tibble(area_code = integer()))
  empty_n <- whep::add_area_code(tibble::tibble(area_name = character()))
  testthat::expect_identical(nrow(empty_c), 0L)
  testthat::expect_identical(nrow(empty_n), 0L)
  testthat::expect_type(empty_c$area_name, "character")
  testthat::expect_type(empty_n$area_code, "integer")
})

testthat::test_that("item lookups preserve rows, NA gaps, and round-trip", {
  cbs_codes <- unique(whep::items_cbs$item_cbs_code)
  prod_codes <- unique(whep::items_prod$item_prod_code)
  testthat::expect_gt(length(cbs_codes), 100L)
  testthat::expect_gt(length(prod_codes), 200L)

  # CBS code -> name -> code with duplicates, unknown, and NA
  cbs_vec <- c(cbs_codes, cbs_codes[1L], cbs_codes[1L], 999999, NA_real_)
  cbs_inp <- tibble::tibble(
    row_id = seq_along(cbs_vec),
    item_cbs_code = cbs_vec,
    qty = seq_along(cbs_vec) * 3.0
  )
  cbs_named <- whep::add_item_cbs_name(cbs_inp)
  testthat::expect_identical(nrow(cbs_named), nrow(cbs_inp))
  testthat::expect_identical(cbs_named$row_id, cbs_inp$row_id)
  testthat::expect_equal(sum(cbs_named$qty), sum(cbs_inp$qty))
  n_cbs <- length(cbs_codes)
  testthat::expect_false(anyNA(cbs_named$item_cbs_name[seq_len(n_cbs + 2L)]))
  testthat::expect_identical(
    cbs_named$item_cbs_name[c(n_cbs + 3L, n_cbs + 4L)],
    c(NA_character_, NA_character_)
  )

  cbs_rt_inp <- tibble::tibble(
    row_id = seq_len(n_cbs + 3L),
    item_cbs_name = c(
      cbs_named$item_cbs_name[seq_len(n_cbs)],
      cbs_named$item_cbs_name[1L],
      "Unknown CBS Item",
      NA_character_
    )
  )
  cbs_rt <- whep::add_item_cbs_code(cbs_rt_inp, code_column = "code_rt")
  testthat::expect_identical(nrow(cbs_rt), nrow(cbs_rt_inp))
  testthat::expect_identical(cbs_rt$code_rt[seq_len(n_cbs)], cbs_codes)
  testthat::expect_identical(cbs_rt$code_rt[n_cbs + 1L], cbs_codes[1L])
  testthat::expect_true(all(is.na(cbs_rt$code_rt[c(n_cbs + 2L, n_cbs + 3L)])))

  # Production code -> name -> code with duplicates, unknown, and NA
  prod_vec <- c(prod_codes, prod_codes[1L], prod_codes[1L], 999999, NA_real_)
  prod_inp <- tibble::tibble(
    row_id = seq_along(prod_vec),
    item_prod_code = prod_vec,
    qty = seq_along(prod_vec) * 4.0
  )
  prod_named <- whep::add_item_prod_name(prod_inp)
  testthat::expect_identical(nrow(prod_named), nrow(prod_inp))
  testthat::expect_identical(prod_named$row_id, prod_inp$row_id)
  testthat::expect_equal(sum(prod_named$qty), sum(prod_inp$qty))
  n_prod <- length(prod_codes)
  testthat::expect_false(anyNA(prod_named$item_prod_name[seq_len(n_prod + 2L)]))
  testthat::expect_identical(
    prod_named$item_prod_name[c(n_prod + 3L, n_prod + 4L)],
    c(NA_character_, NA_character_)
  )

  prod_rt_inp <- tibble::tibble(
    row_id = seq_len(n_prod + 3L),
    item_prod_name = c(
      prod_named$item_prod_name[seq_len(n_prod)],
      prod_named$item_prod_name[1L],
      "Unknown Prod Item",
      NA_character_
    )
  )
  prod_rt <- whep::add_item_prod_code(prod_rt_inp, code_column = "code_rt")
  testthat::expect_identical(nrow(prod_rt), nrow(prod_rt_inp))
  testthat::expect_identical(prod_rt$code_rt[seq_len(n_prod)], prod_codes)
  testthat::expect_identical(prod_rt$code_rt[n_prod + 1L], prod_codes[1L])
  testthat::expect_true(all(is.na(prod_rt$code_rt[c(
    n_prod + 2L,
    n_prod + 3L
  )])))

  # Zero-row inputs preserve 0 rows for all four item helpers
  z_cbs_n <- whep::add_item_cbs_name(tibble::tibble(item_cbs_code = double()))
  z_cbs_c <- whep::add_item_cbs_code(tibble::tibble(
    item_cbs_name = character()
  ))
  z_prd_n <- whep::add_item_prod_name(tibble::tibble(item_prod_code = double()))
  z_prd_c <- whep::add_item_prod_code(
    tibble::tibble(item_prod_name = character())
  )
  testthat::expect_identical(
    c(nrow(z_cbs_n), nrow(z_cbs_c), nrow(z_prd_n), nrow(z_prd_c)),
    c(0L, 0L, 0L, 0L)
  )
})

testthat::test_that("add_polity_code preserves rows, order, and NA gaps", {
  all_codes <- sort(unique(stats::na.omit(
    whep::polity_area_crosswalk$area_code
  )))
  testthat::expect_gt(length(all_codes), 200L)

  grid <- tidyr::expand_grid(
    area_code = c(all_codes, 999999L, NA_integer_),
    year = c(1965L, 1995L, 2020L)
  )
  dup_rows <- tibble::tribble(
    ~area_code  , ~year ,
    16L         , 1965L ,
    16L         , 1965L ,
    24L         , 2020L ,
    999999L     , 2020L ,
    NA_integer_ , 2020L
  )
  inp <- dplyr::bind_rows(grid, dup_rows) |>
    dplyr::mutate(
      row_id = dplyr::row_number(),
      val = as.double(row_id) * 0.5
    )

  out <- whep::add_polity_code(inp)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_identical(nrow(out), nrow(inp))
  testthat::expect_identical(out$row_id, inp$row_id)
  testthat::expect_equal(sum(out$val), sum(inp$val))

  # Unknown, NA, and unmapped areas keep NA polity_code (never dropped)
  tail_rows <- out[seq(nrow(grid) + 1L, nrow(out)), ]
  testthat::expect_identical(
    tail_rows$polity_code,
    c(
      "BGD-1947-1971",
      "BGD-1947-1971",
      NA_character_,
      NA_character_,
      NA_character_
    )
  )
  testthat::expect_identical(
    tail_rows$mapping_status[3:5],
    c("unmapped", NA_character_, NA_character_)
  )

  # Every non-NA resolved polity_code must exist in whep::polities
  non_na_pol <- stats::na.omit(out$polity_code)
  testthat::expect_gt(length(non_na_pol), 500L)
  testthat::expect_identical(
    setdiff(unique(non_na_pol), whep::polities$polity_code),
    character(0)
  )

  # Timeless mapping (year_column = NULL) also preserves row count and order
  timeless_inp <- tibble::tibble(
    row_id = seq_len(length(all_codes) + 3L),
    area_code = c(all_codes, 203L, 999999L, NA_integer_)
  )
  timeless_out <- whep::add_polity_code(timeless_inp, year_column = NULL)
  testthat::expect_identical(nrow(timeless_out), nrow(timeless_inp))
  testthat::expect_identical(timeless_out$row_id, timeless_inp$row_id)
  testthat::expect_true(all(is.na(
    timeless_out$polity_code[c(length(all_codes) + 2L, length(all_codes) + 3L)]
  )))

  # Zero-row inputs preserve 0 rows with and without year
  empty_y <- whep::add_polity_code(
    tibble::tibble(area_code = integer(), year = integer())
  )
  empty_ny <- whep::add_polity_code(
    tibble::tibble(area_code = integer()),
    year_column = NULL
  )
  testthat::expect_identical(nrow(empty_y), 0L)
  testthat::expect_identical(nrow(empty_ny), 0L)
  testthat::expect_type(empty_y$polity_code, "character")
  testthat::expect_type(empty_ny$polity_code, "character")

  # Missing code column aborts loudly
  testthat::expect_error(
    whep::add_polity_code(tibble::tibble(year = 2020L)),
    "area_code"
  )
})

testthat::test_that("resolve_polity_label preserves length, NAs, and order", {
  cases <- tibble::tribble(
    ~label        , ~source                      , ~year , ~expect_na ,
    "ZAR"         , "mueller-synthetic-n"        , 2000L , FALSE      ,
    "ZAR"         , "mueller-synthetic-n"        , 2000L , FALSE      ,
    "Cape Verde"  , "lassaletta-grassland-share" , 1970L , FALSE      ,
    "Cape Verde"  , "lassaletta-grassland-share" , 1990L , FALSE      ,
    "Netherlands" , NA_character_                , 2000L , FALSE      ,
    "ESP"         , NA_character_                , 2020L , FALSE      ,
    "MYS"         , NA_character_                , 1950L , TRUE       ,
    "China"       , NA_character_                , 2000L , TRUE       ,
    "Atlantis"    , NA_character_                , 2000L , TRUE       ,
    ""            , NA_character_                , 2000L , TRUE       ,
    NA_character_ , NA_character_                , 2000L , TRUE
  )

  res <- whep::resolve_polity_label(
    cases$label,
    source = cases$source,
    year = cases$year
  )
  testthat::expect_type(res, "character")
  testthat::expect_identical(length(res), nrow(cases))
  testthat::expect_identical(is.na(res), cases$expect_na)
  testthat::expect_identical(res[1L], res[2L])

  # Referential integrity: every resolved polity exists in whep::polities
  testthat::expect_identical(
    setdiff(stats::na.omit(res), whep::polities$polity_code),
    character(0)
  )

  # Permutation invariance: reordering inputs reorders output identically
  perm <- c(11L, 4L, 7L, 1L, 9L, 3L, 6L, 2L, 10L, 5L, 8L)
  res_perm <- whep::resolve_polity_label(
    cases$label[perm],
    source = cases$source[perm],
    year = cases$year[perm]
  )
  testthat::expect_identical(res_perm, res[perm])

  # Zero-length vector returns character(0)
  testthat::expect_identical(
    whep::resolve_polity_label(character(0)),
    character(0)
  )

  # Mismatched recycling lengths abort loudly
  testthat::expect_error(
    whep::resolve_polity_label(c("ESP", "FRA"), year = c(2000L, 2001L, 2002L)),
    "same length"
  )
  testthat::expect_error(
    whep::resolve_polity_label(
      c("ESP", "FRA"),
      source = c("faostat", "iia", "ihme-gbd")
    ),
    "same length"
  )
})

# ---- Year-aware polity resolution boundaries ---------------------------------

testthat::test_that("add_polity_code splits all post-1961 transitions", {
  pairs <- whep::polity_area_crosswalk |>
    dplyr::filter(
      !is.na(.data$area_code),
      !is.na(.data$polity_code),
      !is.na(.data$polity_start_year),
      !is.na(.data$polity_end_year)
    ) |>
    dplyr::select(
      "area_code",
      "polity_code",
      "polity_start_year",
      "polity_end_year"
    ) |>
    dplyr::distinct() |>
    dplyr::arrange(
      .data$area_code,
      .data$polity_start_year,
      .data$polity_end_year
    ) |>
    dplyr::mutate(
      next_polity = dplyr::lead(.data$polity_code),
      next_start = dplyr::lead(.data$polity_start_year),
      .by = "area_code"
    ) |>
    dplyr::filter(
      !is.na(.data$next_polity),
      .data$polity_code != .data$next_polity,
      .data$polity_end_year == .data$next_start,
      .data$polity_end_year > 1961L
    )

  # Guard against vacuous pass if crosswalk structure changes
  testthat::expect_gt(nrow(pairs), 20L)

  before <- whep::add_polity_code(tibble::tibble(
    area_code = pairs$area_code,
    year = pairs$polity_end_year - 1L
  ))
  after <- whep::add_polity_code(tibble::tibble(
    area_code = pairs$area_code,
    year = pairs$polity_end_year
  ))

  testthat::expect_false(anyNA(before$polity_code))
  testthat::expect_false(anyNA(after$polity_code))
  testthat::expect_true(all(before$polity_code != after$polity_code))
  testthat::expect_identical(before$polity_code, pairs$polity_code)
  testthat::expect_identical(after$polity_code, pairs$next_polity)
  testthat::expect_true(all(before$mapping_status %in% c("matched", "manual")))
  testthat::expect_true(all(after$mapping_status %in% c("matched", "manual")))
})

testthat::test_that("add_polity_code handles dissolutions and backcast", {
  # Same area_code across territorial transitions resolves to distinct polities
  transitions <- tibble::tribble(
    ~area_code , ~year , ~expected       ,
    16L        , 1970L , "BGD-1947-1971" ,
    16L        , 1971L , "BGD-1971-2025" ,
    79L        , 1989L , "DEU-1949-1990" ,
    79L        , 1990L , "DEU-1990-2025" ,
    249L       , 1989L , "F249-1918-1990",
    249L       , 1990L , "YEM-1990-2000" ,
    249L       , 1999L , "YEM-1990-2000" ,
    249L       , 2000L , "YEM-2000-2025" ,
    185L       , 2013L , "RUS-1991-2014" ,
    185L       , 2014L , "RUS-2014-2025" ,
    230L       , 2013L , "UKR-1991-2014" ,
    230L       , 2014L , "UKR-2014-2025" ,
    248L       , 1990L , "F248-1947-1991",
    248L       , 1991L , "F248-1991-1992"
  )
  out_tr <- whep::add_polity_code(transitions)
  testthat::expect_identical(out_tr$polity_code, transitions$expected)

  # Dissolved parent areas switch from active hit to out_of_span post-breakup,
  # while successor areas become active hits on distinct polities
  dissolutions <- tibble::tribble(
    ~area_code , ~year , ~expected_code  , ~expected_status ,
    228L       , 1991L , "F228-1945-1991", "manual"         ,
    228L       , 1992L , "F228-1945-1991", "out_of_span"    ,
    185L       , 1991L , "RUS-1991-2014" , "matched"        ,
    51L        , 1992L , "F51-1947-1993" , "manual"         ,
    51L        , 1993L , "F51-1947-1993" , "out_of_span"    ,
    167L       , 1992L , "CZE-1993-2025" , "out_of_span"    ,
    167L       , 1993L , "CZE-1993-2025" , "matched"        ,
    199L       , 1993L , "SVK-1993-2025" , "matched"        ,
    62L        , 1992L , "ETH-1952-1993" , "matched"        ,
    62L        , 1993L , "ETH-1952-1993" , "out_of_span"    ,
    238L       , 1992L , "ETH-1993-2025" , "out_of_span"    ,
    238L       , 1993L , "ETH-1993-2025" , "matched"        ,
    178L       , 1993L , "ERI-1993-2025" , "matched"        ,
    206L       , 2011L , "SUD-1956-2011" , "manual"         ,
    206L       , 2012L , "SUD-1956-2011" , "out_of_span"    ,
    276L       , 2011L , "SDN-2011-2025" , "matched"        ,
    277L       , 2011L , "SSD-2011-2025" , "matched"
  )
  out_dis <- whep::add_polity_code(dissolutions)
  testthat::expect_identical(out_dis$polity_code, dissolutions$expected_code)
  testthat::expect_identical(
    out_dis$mapping_status,
    dissolutions$expected_status
  )

  # Pre-anchor row (1940 < 1961) flags backcast_anchor vs strict out_of_span
  pre_inp <- tibble::tibble(area_code = c(16L, 248L), year = c(1940L, 1940L))
  pre_anc <- whep::add_polity_code(pre_inp, backcast_anchor = 1961L)
  pre_raw <- whep::add_polity_code(pre_inp, backcast_anchor = -Inf)
  testthat::expect_identical(
    pre_anc$mapping_status,
    c("backcast_anchor", "backcast_anchor")
  )
  testthat::expect_identical(
    pre_raw$mapping_status,
    c("out_of_span", "out_of_span")
  )
})

testthat::test_that("resolve_polity_label handles transition boundaries", {
  # ISO3 succession boundaries resolve year-1 and year to distinct polities
  iso_bounds <- tibble::tribble(
    ~label , ~yr_before , ~yr_after , ~pol_before     , ~pol_after      ,
    "SDN"  , 2010L      , 2011L     , "SUD-1956-2011" , "SDN-2011-2025" ,
    "DEU"  , 1989L      , 1990L     , "DEU-1949-1990" , "DEU-1990-2025" ,
    "PAN"  , 1978L      , 1979L     , "PAN-1903-1979" , "PAN-1979-2025" ,
    "EGY"  , 1966L      , 1967L     , "EGY-1925-1967" , "EGY-1967-1979" ,
    "EGY"  , 1978L      , 1979L     , "EGY-1967-1979" , "EGY-1979-2025"
  )
  res_before <- whep::resolve_polity_label(
    iso_bounds$label,
    year = iso_bounds$yr_before
  )
  res_after <- whep::resolve_polity_label(
    iso_bounds$label,
    year = iso_bounds$yr_after
  )
  testthat::expect_true(all(res_before != res_after))
  testthat::expect_identical(res_before, iso_bounds$pol_before)
  testthat::expect_identical(res_after, iso_bounds$pol_after)

  # Alias-mediated transition before vs after independence
  cpv <- whep::resolve_polity_label(
    c("Cape Verde", "Cape Verde"),
    source = "lassaletta-grassland-share",
    year = c(1974L, 1976L)
  )
  testthat::expect_identical(cpv, c("CPV-1886-1975", "CPV-1975-2025"))
  testthat::expect_false(identical(cpv[1L], cpv[2L]))

  # Post-dissolution cutoff: FSU resolves in 1991 and becomes NA in 1992
  fsu <- whep::resolve_polity_label(
    c("FSU", "FSU"),
    source = "lassaletta-grassland-share",
    year = c(1991L, 1992L)
  )
  testthat::expect_identical(fsu, c("F228-1945-1991", NA_character_))

  # Open-period sentinel year is inclusive; sentinel + 1 is NA
  sentinel <- max(whep::polities$end_year, na.rm = TRUE)
  esp_end <- whep::resolve_polity_label(
    c("ESP", "ESP"),
    year = c(sentinel, sentinel + 1L)
  )
  testthat::expect_identical(
    esp_end,
    c(paste0("ESP-1800-", sentinel), NA_character_)
  )
})

# ---- ensure_columns() invariants ---------------------------------------------

testthat::test_that("ensure_columns preserves 0-row schema and types", {
  proto <- .inv_schema_proto()
  proto_snap <- proto

  # Empty tibble with extra = "drop" reproduces exact prototype (ptypes & attrs)
  empty_drop <- whep::ensure_columns(tibble::tibble(), proto, extra = "drop")
  testthat::expect_identical(empty_drop, proto)
  testthat::expect_identical(proto, proto_snap)

  # Zero-row input with extra column + defaults keeps 0 rows and exact ptypes
  empty_keep <- whep::ensure_columns(
    tibble::tibble(extra_col = character(), id = double()),
    proto,
    defaults = list(flag = TRUE, tier = "high", label = "fallback"),
    extra = "keep"
  )
  testthat::expect_identical(nrow(empty_keep), 0L)
  testthat::expect_identical(names(empty_keep), c(names(proto), "extra_col"))
  purrr::walk(names(proto), function(col) {
    testthat::expect_identical(
      vctrs::vec_ptype(empty_keep[[col]]),
      vctrs::vec_ptype(proto[[col]])
    )
  })

  # Multi-row input: safe casts conform strictly to prototype ptypes
  raw_df <- tibble::tibble(
    id = c(1, 2, 3),
    amount = c(10L, NA_integer_, 30L),
    flag = c(NA, TRUE, FALSE),
    tier = c("low", NA_character_, "high"),
    rank = c("a", "b", "c"),
    obs_date = as.Date(c("2020-01-01", NA, "2020-01-03")),
    obs_time = as.POSIXct(
      c("2020-01-01 00:00:00", "2020-01-02 00:00:00", NA),
      tz = "Europe/Madrid"
    ),
    extra_note = c("n1", "n2", "n3")
  )
  ensured <- whep::ensure_columns(raw_df, proto, extra = "keep")
  testthat::expect_identical(nrow(ensured), nrow(raw_df))
  testthat::expect_identical(names(ensured), c(names(proto), "extra_note"))
  purrr::walk(names(proto), function(col) {
    testthat::expect_identical(
      vctrs::vec_ptype(ensured[[col]]),
      vctrs::vec_ptype(proto[[col]])
    )
  })
  testthat::expect_identical(attr(ensured$obs_time, "tzone"), "UTC")

  # Non-zero-row prototype and lossy casts abort with typed error classes
  testthat::expect_error(
    whep::ensure_columns(tibble::tibble(id = 1L), tibble::tibble(id = 1L)),
    class = "whep_error_columns_input"
  )
  testthat::expect_error(
    whep::ensure_columns(data.frame(id = 1L), proto),
    class = "whep_error_columns_input"
  )
  testthat::expect_error(
    whep::ensure_columns(tibble::tibble(id = 1.5), proto),
    class = "whep_error_columns_cast"
  )
  testthat::expect_error(
    whep::ensure_columns(tibble::tibble(tier = "invalid_level"), proto),
    class = "whep_error_columns_cast"
  )
})

testthat::test_that("ensure_columns is idempotent and keeps values", {
  proto <- .inv_schema_proto()
  defs <- list(
    amount = 0,
    flag = FALSE,
    tier = "mid",
    label = "default_lbl"
  )
  inp <- tibble::tibble(
    id = c(10L, 20L, 30L),
    flag = c(TRUE, NA, FALSE),
    extra_z = c("z1", "z2", "z3"),
    extra_a = c(100, 200, 300)
  ) |>
    dplyr::group_by(.data$id)

  # Idempotency across extra = "keep" and extra = "drop", with and without defs
  purrr::walk(c("keep", "drop"), function(mode) {
    once_def <- whep::ensure_columns(inp, proto, defaults = defs, extra = mode)
    twice_def <- whep::ensure_columns(
      once_def,
      proto,
      defaults = defs,
      extra = mode
    )
    testthat::expect_identical(twice_def, once_def)
    testthat::expect_false(dplyr::is_grouped_df(once_def))

    once_nil <- whep::ensure_columns(inp, proto, defaults = NULL, extra = mode)
    twice_nil <- whep::ensure_columns(
      once_nil,
      proto,
      defaults = NULL,
      extra = mode
    )
    testthat::expect_identical(twice_nil, once_nil)
  })

  # Zero-row idempotency
  z_once <- whep::ensure_columns(
    tibble::tibble(),
    proto,
    defaults = defs,
    extra = "drop"
  )
  z_twice <- whep::ensure_columns(
    z_once,
    proto,
    defaults = defs,
    extra = "drop"
  )
  testthat::expect_identical(z_twice, z_once)

  # Existing values (and explicit NAs in present columns) are never overwritten
  out_keep <- whep::ensure_columns(inp, proto, defaults = defs, extra = "keep")
  testthat::expect_identical(out_keep$id, c(10L, 20L, 30L))
  testthat::expect_identical(out_keep$flag, c(TRUE, NA, FALSE))
  testthat::expect_identical(out_keep$amount, c(0, 0, 0))
  testthat::expect_identical(out_keep$label, rep("default_lbl", 3L))
  testthat::expect_identical(out_keep$extra_z, c("z1", "z2", "z3"))
  testthat::expect_identical(out_keep$extra_a, c(100, 200, 300))

  # Invalid defaults abort loudly
  testthat::expect_error(
    whep::ensure_columns(inp, proto, defaults = list(not_in_proto = 1)),
    class = "whep_error_columns_default"
  )
  testthat::expect_error(
    whep::ensure_columns(inp, proto, defaults = list(amount = c(1, 2))),
    class = "whep_error_columns_default"
  )
})

# ---- check_supply_use_balance() invariants -----------------------------------

testthat::test_that("check_supply_use_balance passes balanced CBS", {
  cbs <- .inv_balanced_cbs()
  res <- whep::check_supply_use_balance(cbs)

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_identical(nrow(res), nrow(cbs))
  testthat::expect_true(all(res$balanced))
  testthat::expect_true(all(res$accounting_balanced))
  testthat::expect_true(all(res$abs_diff == 0))
  testthat::expect_true(all(res$accounting_diff == 0))
  testthat::expect_equal(res$supply, res$use)

  # Zero-supply row has NA rel_diff while positive-supply rows have 0
  pos <- res$supply > 0
  testthat::expect_true(all(res$rel_diff[pos] == 0))
  testthat::expect_true(all(is.na(res$rel_diff[!pos])))

  # Key columns are preserved
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "item_cbs_code",
      "unit"
    ) %in%
      names(res)
  ))

  # Tolerance gate: 5e-7 passes at default tol = 1e-6 and fails at tol = 0
  cbs_eps <- cbs[1L, ]
  cbs_eps$food <- cbs_eps$food + 5e-7
  testthat::expect_true(whep::check_supply_use_balance(cbs_eps)$balanced)
  testthat::expect_false(
    whep::check_supply_use_balance(cbs_eps, tol = 0)$balanced
  )

  # Zero-row CBS returns valid 0-row report
  res_empty <- whep::check_supply_use_balance(cbs[0L, ])
  testthat::expect_identical(nrow(res_empty), 0L)
  testthat::expect_true(all(
    c(
      "supply",
      "use",
      "abs_diff",
      "rel_diff",
      "balanced",
      "accounting_diff",
      "accounting_balanced"
    ) %in%
      names(res_empty)
  ))
})

testthat::test_that("check_supply_use_balance flags flow imbalances", {
  base_row <- .inv_balanced_cbs()[1L, ]
  delta <- 10

  # Perturbing ANY supply or physical-use term by +delta flips balanced -> FALSE
  flow_cols <- c(
    "production",
    "import",
    "stock_withdrawal",
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "processing_primary",
    "other_uses",
    "stock_addition",
    "losses",
    "tourist_consumption"
  )
  purrr::walk(flow_cols, function(col) {
    perturbed <- base_row
    perturbed[[col]] <- perturbed[[col]] + delta
    rep <- whep::check_supply_use_balance(perturbed)
    testthat::expect_false(rep$balanced)
    testthat::expect_false(rep$accounting_balanced)
    testthat::expect_equal(rep$abs_diff, delta, tolerance = 1e-12)
  })

  # Mixed imbalanced rows: positive diff, negative diff, explained by residuals,
  # NA stock change, and balanced reference
  mixed <- tibble::tribble(
    ~year , ~polity_code    , ~item_cbs_code ,
    ~production , ~import , ~stock_withdrawal ,
    ~export , ~food , ~feed , ~seed , ~processing , ~other_uses ,
    ~stock_addition , ~residuals , ~balance_discrepancy ,
    2000L , "ESP-1800-2025" ,          2511L ,
    1000        , 250     , 0                 ,
    100     , 700   , 100   , 50    , 50          , 0           ,
    0               , 0          , 0                    ,
    2000L , "FRA-1919-2025" ,          2514L ,
    1000        , 0       , 0                 ,
    200     , 800   , 120   , 0     , 0           , 0           ,
    0               , 0          , 0                    ,
    2000L , "DEU-1990-2025" ,          2517L ,
    1000        , 0       , 0                 ,
    100     , 820   , 0     , 0     , 0           , 0           ,
    0               , 50         , 30                   ,
    2000L , "ITA-1947-2025" ,          2518L ,
    500         , 0       , NA_real_          ,
    0       , 500   , 0     , 0     , 0           , 0           ,
    NA_real_        , 0          , 0                    ,
    2000L , "POL-1951-2025" ,          2520L ,
    600         , 0       , 0                 ,
    0       , 600   , 0     , 0     , 0           , 0           ,
    0               , 0          , 0
  )

  rep_mix <- whep::check_supply_use_balance(mixed)
  testthat::expect_identical(nrow(rep_mix), nrow(mixed))

  # Output is sorted by descending abs_diff with NA last
  testthat::expect_identical(
    rep_mix$polity_code,
    c(
      "ESP-1800-2025",
      "FRA-1919-2025",
      "DEU-1990-2025",
      "POL-1951-2025",
      "ITA-1947-2025"
    )
  )
  testthat::expect_equal(rep_mix$abs_diff[1:4], c(250, 120, 80, 0))
  testthat::expect_true(is.na(rep_mix$abs_diff[5L]))
  testthat::expect_identical(
    rep_mix$balanced,
    c(FALSE, FALSE, FALSE, TRUE, NA)
  )
  testthat::expect_identical(
    rep_mix$accounting_balanced,
    c(FALSE, FALSE, TRUE, TRUE, TRUE)
  )

  # Exact mathematical identity on non-NA rows
  fin <- !is.na(rep_mix$abs_diff)
  testthat::expect_equal(
    rep_mix$abs_diff[fin],
    abs(rep_mix$supply[fin] - rep_mix$use[fin]),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    rep_mix$rel_diff[fin],
    rep_mix$abs_diff[fin] / rep_mix$supply[fin],
    tolerance = 1e-12
  )

  # Loud warning from .qc_supply_use_balance() on severe imbalance, silent on OK
  severe <- base_row
  severe$export <- severe$export + 5000
  testthat::expect_warning(
    whep:::.qc_supply_use_balance(severe),
    "supply-use imbalance"
  )
  testthat::expect_no_warning(whep:::.qc_supply_use_balance(base_row))

  # Loud abort on missing required columns or invalid tolerance
  testthat::expect_error(
    whep::check_supply_use_balance(dplyr::select(base_row, -"feed")),
    "missing column"
  )
  testthat::expect_error(
    whep::check_supply_use_balance(base_row, tol = -1),
    "non-negative"
  )
  testthat::expect_error(
    whep::check_supply_use_balance(base_row, tol = NA_real_),
    "non-negative"
  )
  testthat::expect_error(
    whep::check_supply_use_balance(base_row, tol = Inf),
    "non-negative"
  )
})

testthat::test_that("pointblank schema invariants hold on outputs", {
  testthat::skip_if_not_installed("pointblank")

  pol_out <- tibble::tribble(
    ~area_code , ~year ,
    16L        , 1965L ,
    16L        , 2000L ,
    203L       , 2020L ,
    24L        , 2020L
  ) |>
    whep::add_polity_code()

  pointblank::expect_col_exists(
    pol_out,
    c("area_code", "year", "polity_code", "polity_name", "mapping_status")
  )
  pointblank::expect_col_vals_in_set(
    pol_out,
    "mapping_status",
    c("matched", "manual", "backcast_anchor", "out_of_span", "unmapped")
  )

  bal_out <- whep::check_supply_use_balance(.inv_balanced_cbs())
  pointblank::expect_col_exists(
    bal_out,
    c(
      "supply",
      "use",
      "abs_diff",
      "rel_diff",
      "balanced",
      "accounting_diff",
      "accounting_balanced"
    )
  )
  pointblank::expect_col_vals_equal(bal_out, "balanced", TRUE)
  pointblank::expect_col_vals_equal(bal_out, "accounting_balanced", TRUE)
  pointblank::expect_col_vals_not_null(bal_out, "abs_diff")
})
