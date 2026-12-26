# Unit tests for the pure conservation-scoring helpers behind the
# inst/scripts validation figures (issues #260, #261).

test_that(".conservation_rel_error scores agreement and leaks correctly", {
  # Exact agreement scores 0.
  testthat::expect_equal(whep:::.conservation_rel_error(100, 100), 0)
  # A true zero-against-zero pair is legitimate agreement, not a failure.
  testthat::expect_equal(whep:::.conservation_rel_error(0, 0), 0)
  # Ordinary relative error.
  testthat::expect_equal(whep:::.conservation_rel_error(110, 100), 10)
})

test_that(".conservation_rel_error flags spurious gridded mass (#261)", {
  # Zero reference but nonzero gridded mass is a real disagreement and
  # must NOT score as a perfect match.
  err <- whep:::.conservation_rel_error(50, 0)
  testthat::expect_true(is.infinite(err))
  testthat::expect_false(err < 0.01)
})

test_that(".conservation_rel_error is vectorised", {
  testthat::expect_equal(
    whep:::.conservation_rel_error(c(50, 100, 0, 110), c(0, 100, 0, 100)),
    c(Inf, 0, 0, 10)
  )
})

test_that(".join_conservation keeps fully-leaked countries (#260)", {
  gridded <- tibble::tribble(
    ~area_code,
    ~grid_heads,
    1L,
    500,
    2L,
    300 # spurious gridded country absent from the reference
  )
  reference <- tibble::tribble(
    ~area_code,
    ~fao_heads,
    1L,
    500,
    3L,
    900 # reference country with zero gridded output (total leak)
  )

  out <- whep:::.join_conservation(
    gridded,
    reference,
    by = "area_code",
    fill = c("grid_heads", "fao_heads")
  )

  # An inner join would have dropped countries 2 and 3.
  testthat::expect_setequal(out$area_code, c(1L, 2L, 3L))

  leaked <- dplyr::filter(out, area_code == 3L)
  testthat::expect_equal(leaked$grid_heads, 0)
  testthat::expect_equal(leaked$fao_heads, 900)

  spurious <- dplyr::filter(out, area_code == 2L)
  testthat::expect_equal(spurious$fao_heads, 0)
})

test_that("join + scoring flags a total leak as a failure, not perfect", {
  gridded <- tibble::tribble(~area_code, ~grid_heads, 1L, 100)
  reference <- tibble::tribble(
    ~area_code,
    ~fao_heads,
    1L,
    100,
    3L,
    900
  )

  scored <- whep:::.join_conservation(
    gridded,
    reference,
    by = "area_code",
    fill = c("grid_heads", "fao_heads")
  ) |>
    dplyr::mutate(
      err = whep:::.conservation_rel_error(grid_heads, fao_heads)
    )

  leaked_err <- dplyr::filter(scored, area_code == 3L)$err
  testthat::expect_equal(leaked_err, 100)
  testthat::expect_false(leaked_err < 0.01)
})

# Fixtures for `.fabio_area_bridge()` (#264). Both stand in for real inputs
# the suite must not read: FABIO's published `regions.csv` (Zenodo record
# 2577067, columns `code`, `iso3c`) and the polity crosswalk. The four cases
# that matter are all here -- a code both sides share, FABIO's Sudan split
# against WHEP's single bucket 206, a WHEP area FABIO keeps inside Rest of
# World, and a FABIO composite region WHEP has no counterpart for.
.fabio_regions_fixture <- function() {
  tibble::tribble(
    ~code, ~name,                 ~iso3c,
    1L,    "Armenia",             "ARM",
    15L,   "Belgium-Luxembourg",  "BLX",
    276L,  "Sudan",               "SDN",
    277L,  "South Sudan",         "SSD",
    999L,  "RoW",                 "ROW"
  )
}

.fabio_crosswalk_fixture <- function() {
  tibble::tribble(
    ~area_code, ~area_iso3c, ~polity_area_code,
    1L,         "ARM",       1L,
    18L,        "BTN",       18L,
    206L,       "SDN",       206L,
    276L,       "SDN",       206L,
    277L,       "SSD",       206L,
    999L,       "ROW",       999L
  )
}

test_that(".fabio_area_bridge folds FABIO's Sudan split onto 206 (#264)", {
  bridge <- whep:::.fabio_area_bridge(
    .fabio_regions_fixture(),
    whep_area_codes = c(1L, 18L, 206L, 999L),
    crosswalk = .fabio_crosswalk_fixture()
  )

  sudan <- dplyr::filter(bridge, side == "fabio", area_code %in% c(276L, 277L))
  testthat::expect_equal(sudan$compare_area_code, c(206L, 206L))
  testthat::expect_equal(sudan$bridge_kind, c("fabio_fold", "fabio_fold"))

  # WHEP's own bucket keeps its code, so the three meet on one key.
  ours <- dplyr::filter(bridge, side == "whep", area_code == 206L)
  testthat::expect_equal(ours$compare_area_code, 206L)
  testthat::expect_equal(ours$bridge_kind, "direct")
})

test_that(".fabio_area_bridge pools a WHEP-only area into Rest of World", {
  bridge <- whep:::.fabio_area_bridge(
    .fabio_regions_fixture(),
    whep_area_codes = c(1L, 18L, 206L, 999L),
    crosswalk = .fabio_crosswalk_fixture()
  )

  # Bhutan reports under its own code in WHEP (#459) but sits inside FABIO's
  # single Rest-of-World row, so it must be compared there, not dropped.
  bhutan <- dplyr::filter(bridge, side == "whep", area_code == 18L)
  testthat::expect_equal(bhutan$compare_area_code, 999L)
  testthat::expect_equal(bhutan$bridge_kind, "pooled_into_row")
})

test_that(".fabio_area_bridge loses no code a raw join drops (#264)", {
  regions <- .fabio_regions_fixture()
  areas <- c(1L, 18L, 206L, 999L)
  bridge <- whep:::.fabio_area_bridge(
    regions,
    whep_area_codes = areas,
    crosswalk = .fabio_crosswalk_fixture()
  )

  # What the script did before: join the two code spaces raw. Both Sudan
  # codes, Belgium-Luxembourg and WHEP's 18 and 206 fall out unannounced.
  testthat::expect_setequal(
    setdiff(regions$code, areas),
    c(15L, 276L, 277L)
  )
  testthat::expect_setequal(setdiff(areas, regions$code), c(18L, 206L))

  # Under the bridge every WHEP area keeps a key, and every key it keeps is
  # one the FABIO side also carries. Nothing leaves without being named.
  ours <- dplyr::filter(bridge, side == "whep")
  theirs <- dplyr::filter(bridge, side == "fabio")
  testthat::expect_setequal(ours$area_code, areas)
  testthat::expect_false(anyNA(ours$compare_area_code))
  testthat::expect_true(all(
    ours$compare_area_code %in% theirs$compare_area_code
  ))
})

test_that(".fabio_area_bridge keys a folded WHEP area on its bucket", {
  # A WHEP frame can carry reporting area 276 alongside the 206 bucket its rows
  # are summed into. Keying 276 on itself would pool Sudan into Rest of World
  # while FABIO's own 276 went to 206 -- the two halves of one fold ending up
  # in different comparison cells. Found by running the real script (#264).
  bridge <- whep:::.fabio_area_bridge(
    .fabio_regions_fixture(),
    whep_area_codes = c(1L, 206L, 276L, 999L),
    crosswalk = .fabio_crosswalk_fixture()
  )

  folded <- dplyr::filter(bridge, side == "whep", area_code == 276L)
  testthat::expect_equal(folded$compare_area_code, 206L)
  testthat::expect_equal(folded$bridge_kind, "whep_fold")

  # Both WHEP codes and both FABIO codes now meet on the one Sudan key.
  sudan <- dplyr::filter(bridge, compare_area_code == 206L)
  testthat::expect_setequal(sudan$area_code, c(206L, 276L, 277L))
})

test_that(".fabio_area_bridge names a FABIO region WHEP cannot match", {
  bridge <- whep:::.fabio_area_bridge(
    .fabio_regions_fixture(),
    whep_area_codes = c(1L, 18L, 206L, 999L),
    crosswalk = .fabio_crosswalk_fixture()
  )

  unmatched <- dplyr::filter(bridge, bridge_kind == "unmatched")
  testthat::expect_equal(unmatched$side, "fabio")
  testthat::expect_equal(unmatched$area_code, 15L)
})

test_that(".fabio_area_bridge aborts on unusable inputs", {
  regions <- .fabio_regions_fixture()
  cw <- .fabio_crosswalk_fixture()

  testthat::expect_error(
    whep:::.fabio_area_bridge(
      dplyr::select(regions, !"iso3c"),
      whep_area_codes = 1L,
      crosswalk = cw
    ),
    "iso3c"
  )
  testthat::expect_error(
    whep:::.fabio_area_bridge(
      regions,
      whep_area_codes = integer(0),
      crosswalk = cw
    ),
    "at least one area"
  )
  testthat::expect_error(
    whep:::.fabio_area_bridge(
      dplyr::filter(regions, iso3c != "ROW"),
      whep_area_codes = 1L,
      crosswalk = cw
    ),
    "ROW"
  )
})

test_that("the ambiguous-bucket abort names every clashing code (#621)", {
  # Two codes each folded into two buckets, so the codes reach the message as
  # an integer vector of length 2. A one-element fixture cannot see this
  # defect: cli only reads the quantity off a numeric vector when that vector
  # is longer than one, and then aborts inside its own formatter with
  # "length(object) == 1 is not TRUE" -- a bare simpleError, so the intended
  # rlang_error naming the codes never reaches the caller.
  cw <- tibble::tribble(
    ~area_code, ~area_iso3c, ~polity_area_code,
    41L,        "CHN",       41L,
    41L,        "CHN",       351L,
    96L,        "HKG",       96L,
    96L,        "HKG",       351L
  )
  cnd <- testthat::expect_error(
    whep:::.fabio_bridge_whep_buckets(cw, areas = c(41L, 96L)),
    class = "rlang_error"
  )
  testthat::expect_match(conditionMessage(cnd), "41")
  testthat::expect_match(conditionMessage(cnd), "96")
  testthat::expect_match(conditionMessage(cnd), "more than one bucket")
  # One clash still aborts, and now pluralises off the count rather than off
  # the code's own value: "area 41", not "areas 41".
  cnd1 <- testthat::expect_error(
    whep:::.fabio_bridge_whep_buckets(
      dplyr::filter(cw, area_code == 41L),
      areas = 41L
    ),
    class = "rlang_error"
  )
  testthat::expect_match(conditionMessage(cnd1), "folds area 41")
})


test_that(".fabio_area_bridge resolves SDN without many-to-many error under un-fold (#680)", {
  cw_unfolded <- suppressWarnings(whep:::.polity_crosswalk(
    include_unmapped = TRUE
  ))
  bridge <- suppressWarnings(whep:::.fabio_area_bridge(
    .fabio_regions_fixture(),
    whep_area_codes = c(1L, 276L, 277L, 999L),
    crosswalk = cw_unfolded
  ))
  sdn <- dplyr::filter(bridge, .data$side == "fabio", .data$area_code == 276L)
  ssd <- dplyr::filter(bridge, .data$side == "fabio", .data$area_code == 277L)
  testthat::expect_equal(sdn$compare_area_code, 276L)
  testthat::expect_equal(ssd$compare_area_code, 277L)
})

test_that(".join_conservation and .conservation_rel_error run natively on (polity_code, year)", {
  gridded <- tibble::tribble(
    ~polity_code,    ~year, ~grid_heads,
    "ARM-1991-2025", 2010L, 500,
    "ESP-1800-2025", 2010L, 300
  )
  reference <- tibble::tribble(
    ~polity_code,    ~year, ~fao_heads,
    "ARM-1991-2025", 2010L, 500,
    "IND-1949-2025", 2010L, 900
  )

  scored <- whep:::.join_conservation(
    gridded,
    reference,
    by = c("polity_code", "year"),
    fill = c("grid_heads", "fao_heads")
  ) |>
    dplyr::mutate(
      err = whep:::.conservation_rel_error(
        .data$grid_heads,
        .data$fao_heads
      )
    )

  testthat::expect_false("area_code" %in% names(scored))
  testthat::expect_setequal(
    scored$polity_code,
    c("ARM-1991-2025", "ESP-1800-2025", "IND-1949-2025")
  )
  testthat::expect_equal(
    scored$err[scored$polity_code == "ARM-1991-2025"],
    0
  )
  testthat::expect_true(is.infinite(
    scored$err[scored$polity_code == "ESP-1800-2025"]
  ))
  testthat::expect_equal(
    scored$err[scored$polity_code == "IND-1949-2025"],
    100
  )
})

test_that(".fabio_polity_bridge matches unfolded .fabio_area_bridge without area_code", {
  regions <- .fabio_regions_fixture()
  pols <- c(
    "ARM-1991-2025",
    "BTN-1800-2025",
    "SDN-2011-2025",
    "SSD-2011-2025",
    "ROW-1850-2025"
  )
  bridge <- whep:::.fabio_polity_bridge(regions, whep_polity_codes = pols)

  testthat::expect_false("area_code" %in% names(bridge))
  ours <- dplyr::filter(bridge, .data$side == "whep")
  theirs <- dplyr::filter(bridge, .data$side == "fabio")

  testthat::expect_setequal(ours$polity_code, pols)
  testthat::expect_false(anyNA(ours$compare_fabio_code))
  testthat::expect_true(all(
    ours$compare_fabio_code %in% theirs$compare_fabio_code
  ))

  # Exact parity with unfolded Boundary-2 .fabio_area_bridge()
  area_bridge <- whep:::.fabio_area_bridge(
    regions,
    whep_area_codes = c(1L, 18L, 276L, 277L, 999L)
  )
  pol_to_area <- c(
    "ARM-1991-2025" = 1L,
    "BTN-1800-2025" = 18L,
    "SDN-2011-2025" = 276L,
    "SSD-2011-2025" = 277L,
    "ROW-1850-2025" = 999L
  )
  area_whep <- dplyr::filter(area_bridge, .data$side == "whep")
  expected_target <- area_whep$compare_area_code[match(
    unname(pol_to_area[ours$polity_code]),
    area_whep$area_code
  )]
  testthat::expect_equal(ours$compare_fabio_code, expected_target)
  testthat::expect_equal(
    ours$bridge_kind[ours$polity_code == "BTN-1800-2025"],
    "pooled_into_row"
  )
  testthat::expect_equal(
    ours$bridge_kind[ours$polity_code == "ROW-1850-2025"],
    "direct"
  )
  testthat::expect_equal(
    theirs$bridge_kind[theirs$fabio_code == 15L],
    "unmatched"
  )

  # Multiple polities sharing one non-ROW ISO3 are explicitly tagged whep_fold
  folded <- whep:::.fabio_polity_bridge(
    regions,
    whep_polity_codes = c("SUD-1956-2011", "SDN-2011-2025")
  ) |>
    dplyr::filter(.data$side == "whep")
  testthat::expect_equal(folded$compare_fabio_code, c(276L, 276L))
  testthat::expect_equal(folded$bridge_kind, c("whep_fold", "whep_fold"))

  # Unusable inputs abort cleanly
  testthat::expect_error(
    whep:::.fabio_polity_bridge(
      dplyr::select(regions, -"iso3c"),
      whep_polity_codes = "ARM-1991-2025"
    ),
    "iso3c"
  )
  testthat::expect_error(
    whep:::.fabio_polity_bridge(regions, whep_polity_codes = character(0)),
    "at least one polity"
  )
  testthat::expect_error(
    whep:::.fabio_polity_bridge(regions, whep_polity_codes = 1L),
    class = "whep_invalid_polity_key"
  )
})

test_that(".conservation_rel_error handles NA/NaN, negatives, and bad types", {
  na_cases <- whep:::.conservation_rel_error(
    c(NA_real_, 0, 100, NA_real_, NaN, 0, NaN),
    c(0, NA_real_, NA_real_, NA_real_, 0, NaN, NaN)
  )
  testthat::expect_true(all(is.na(na_cases)))
  testthat::expect_identical(
    whep:::.conservation_rel_error(NA, 0),
    NA_real_
  )

  neg_cases <- whep:::.conservation_rel_error(
    c(-50, -Inf, 0, -50, -100),
    c(0, 0, -100, -100, -100)
  )
  testthat::expect_equal(neg_cases, c(Inf, Inf, 100, 50, 0))

  testthat::expect_error(
    whep:::.conservation_rel_error(TRUE, 100),
    "numeric",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.conservation_rel_error("100", 100),
    "numeric",
    class = "rlang_error"
  )
})

test_that(".join_conservation keeps NaN, provenance, clean tibble, and guards", {
  g_nan <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "ESP-1800-2025"),
    grid_heads = c(NaN, 100),
    grid_int = c(10L, 20L)
  )
  r_ok <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "IND-1949-2025"),
    fao_heads = c(500, 900),
    fao_int = c(500L, 900L)
  )
  out_nan <- whep:::.join_conservation(
    g_nan,
    r_ok,
    by = "polity_code",
    fill = c("grid_heads", "fao_heads", "grid_int", "fao_int")
  )
  arm_val <- out_nan$grid_heads[out_nan$polity_code == "ARM-1991-2025"]
  ind_val <- out_nan$grid_heads[out_nan$polity_code == "IND-1949-2025"]
  testthat::expect_true(is.nan(arm_val))
  testthat::expect_identical(ind_val, 0)
  testthat::expect_type(out_nan$grid_int, "integer")
  testthat::expect_identical(
    out_nan$grid_int[out_nan$polity_code == "IND-1949-2025"],
    0L
  )

  pub <- tibble::tibble(polity_code = "ARM-1991-2025", grid_heads = 100)
  res <- whep::whep_carry_access(
    tibble::tibble(
      polity_code = "ARM-1991-2025",
      fao_heads = 100,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  out_res <- whep:::.join_conservation(
    pub,
    res,
    by = "polity_code",
    fill = c("grid_heads", "fao_heads")
  )
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")

  dt_g <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    grid_heads = 100
  )
  dt_r <- data.table::data.table(
    polity_code = "ARM-1991-2025",
    fao_heads = 100
  )
  out_dt <- whep:::.join_conservation(
    dt_g,
    dt_r,
    by = "polity_code",
    fill = c("grid_heads", "fao_heads")
  )
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))

  g_grp <- dplyr::group_by(pub, .data$grid_heads)
  out_grp <- whep:::.join_conservation(
    g_grp,
    tibble::tibble(polity_code = "IND-1949-2025", fao_heads = 900),
    by = "polity_code",
    fill = c("grid_heads", "fao_heads")
  )
  testthat::expect_false(dplyr::is_grouped_df(out_grp))
  testthat::expect_identical(nrow(out_grp), 2L)

  testthat::expect_error(
    whep:::.join_conservation(NULL, r_ok, by = "polity_code"),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.join_conservation(pub, r_ok, by = "polity_code", fill = 1L),
    "fill",
    class = "rlang_error"
  )
})

test_that(".fabio_area_bridge guards types, NA codes, selfref, and access", {
  regions <- .fabio_regions_fixture()
  cw <- .fabio_crosswalk_fixture()

  testthat::expect_error(
    whep:::.fabio_area_bridge(
      c(code = 1L, iso3c = "ROW"),
      whep_area_codes = 1L,
      crosswalk = cw
    ),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_area_bridge(regions, whep_area_codes = 1L, crosswalk = 1L),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_row_code(
      tibble::tibble(code = c(1L, NA_integer_), iso3c = c("ARM", "ROW"))
    ),
    "ROW",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_area_bridge(
      tibble::tibble(
        code = c(1L, NA_integer_, 999L),
        iso3c = c("ARM", "ZZZ", "ROW")
      ),
      whep_area_codes = 1L,
      crosswalk = cw
    ),
    "code",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_area_bridge(
      tibble::tibble(code = c(1L, 1L, 999L), iso3c = c("ARM", "XYZ", "ROW")),
      whep_area_codes = 1L,
      crosswalk = cw
    ),
    "iso3c",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_area_bridge(
      regions,
      whep_area_codes = c(1.5, 999),
      crosswalk = cw
    ),
    "whep_area_codes",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_area_bridge(
      regions,
      whep_area_codes = c("abc", "1"),
      crosswalk = cw
    ),
    "whep_area_codes",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_bridge_whep_buckets(tibble::tibble(area_code = 1L), 1L),
    "polity_area_code",
    class = "rlang_error"
  )

  dt_reg <- data.table::as.data.table(regions)
  dt_cw <- data.table::as.data.table(cw)
  b_dt <- whep:::.fabio_area_bridge(
    dt_reg,
    whep_area_codes = c(1L, 999L),
    crosswalk = dt_cw
  )
  testthat::expect_null(attr(b_dt, ".internal.selfref", exact = TRUE))

  cw_res <- whep::whep_carry_access(
    dplyr::mutate(cw, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  b_res <- whep:::.fabio_area_bridge(
    regions,
    whep_area_codes = c(1L, 999L),
    crosswalk = cw_res
  )
  testthat::expect_identical(whep::whep_data_access(b_res), "restricted")
})

test_that(".fabio_polity_bridge fixes NA match, paste clash, iso3, and access", {
  fr_na <- tibble::tibble(
    code = c(1L, 50L, 999L),
    iso3c = c("ARM", NA_character_, "ROW")
  )
  pb <- whep:::.fabio_polity_bridge(
    fr_na,
    whep_polity_codes = c("ZZZ-1900-2000", "ARM-1991-2025")
  )
  zzz <- dplyr::filter(
    pb,
    .data$side == "whep",
    .data$polity_code == "ZZZ-1900-2000"
  )
  testthat::expect_identical(zzz$compare_fabio_code, 999L)
  testthat::expect_identical(zzz$bridge_kind, "pooled_into_row")

  fr_na_str <- tibble::tibble(
    code = c(1L, 2L, 999L),
    iso3c = c("NA", NA_character_, "ROW")
  )
  dr <- whep:::.fabio_distinct_regions(fr_na_str)
  testthat::expect_identical(nrow(dr), 3L)
  testthat::expect_identical(dr$iso3c[dr$fabio_code == 1L], "NA")
  testthat::expect_true(is.na(dr$iso3c[dr$fabio_code == 2L]))

  testthat::expect_error(
    whep:::.fabio_distinct_regions(
      tibble::tibble(
        code = c(1L, 1L, 999L),
        iso3c = c("NA", NA_character_, "ROW")
      )
    ),
    "iso3c",
    class = "rlang_error"
  )

  cw_na_first <- tibble::tibble(
    polity_code = c("FOO-1900-2000", "FOO-1900-2000"),
    iso3_code = c(NA_character_, "ARM")
  )
  testthat::expect_identical(
    whep:::.fabio_polity_iso3("FOO-1900-2000", cw_na_first),
    "ARM"
  )

  fr_res <- whep::whep_carry_access(
    tibble::tibble(
      code = c(1L, 999L),
      iso3c = c("ARM", "ROW"),
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  pb_res <- whep:::.fabio_polity_bridge(
    fr_res,
    whep_polity_codes = "ARM-1991-2025"
  )
  testthat::expect_identical(whep::whep_data_access(pb_res), "restricted")

  pb_dt <- whep:::.fabio_polity_bridge(
    data.table::data.table(code = c(1L, 999L), iso3c = c("ARM", "ROW")),
    whep_polity_codes = "ARM-1991-2025"
  )
  testthat::expect_null(attr(pb_dt, ".internal.selfref", exact = TRUE))

  testthat::expect_error(
    whep:::.fabio_polity_bridge(
      c(code = 1L, iso3c = "ROW"),
      whep_polity_codes = "ARM-1991-2025"
    ),
    "data frame",
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.fabio_polity_bridge(
      tibble::tibble(
        code = c(1L, NA_integer_, 999L),
        iso3c = c("ARM", "ZZZ", "ROW")
      ),
      whep_polity_codes = "ARM-1991-2025"
    ),
    "code",
    class = "rlang_error"
  )
})
