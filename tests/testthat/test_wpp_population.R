# Every test injects `data`, so the whole path stays offline. The download and
# manifest branches are exercised through the injected fetcher rather than the
# network -- a test that reaches population.un.org would turn an outage into a
# hard R CMD check ERROR (#490).

.wpp_raw <- function() {
  tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "ESP",      "Country/Area", 2010L, 0L,           5L,          1170.5,   1103.2,
    "ESP",      "Country/Area", 2010L, 5L,           5L,          1148.0,   1082.0,
    "ESP",      "Country/Area", 2010L, 100L,         -1L,         0.4,      2.1,
    "ESP",      "Country/Area", 2011L, 0L,           5L,          1160.0,   1095.0,
    "FRA",      "Country/Area", 2010L, 0L,           5L,          2050.0,   1960.0,
    "",         "Region",       2010L, 0L,           5L,          9999.0,   9999.0,
    "XXX",      "Income group", 2010L, 0L,           5L,          8888.0,   8888.0
  )
}

testthat::test_that("aggregates and unlabelled rows never reach the output", {
  # WPP mixes countries with regional and income-group aggregates in one file.
  # Summing them into a per-capita denominator would double-count the world.
  out <- whep::read_wpp_population(data = .wpp_raw())
  testthat::expect_setequal(unique(out$iso3c), c("ESP", "FRA"))
  testthat::expect_false(any(out$population > 1e7))
})

testthat::test_that("population is converted from thousands to persons", {
  out <- whep::read_wpp_population(
    years = 2010,
    data = .wpp_raw()
  )
  esp <- dplyr::filter(out, .data$iso3c == "ESP")
  # 1170.5 + 1103.2 + 1148.0 + 1082.0 + 0.4 + 2.1 thousand.
  testthat::expect_equal(esp$population, 4506.2 * 1000)
})

testthat::test_that("age_sex keeps the grain the requirement builder needs", {
  out <- whep::read_wpp_population(by = "age_sex", data = .wpp_raw())
  testthat::expect_true(
    all(c("age_start", "age_span", "sex") %in% names(out))
  )
  testthat::expect_setequal(unique(out$sex), c("m", "f"))
  # It must be directly consumable, with no reshaping in between.
  req <- whep::build_protein_requirement(
    data = list(population_age = dplyr::filter(out, .data$year == 2010))
  )
  testthat::expect_true(all(req$requirement_g_cap_day > 0))
})

testthat::test_that("the open-ended top age group gets a usable span", {
  # WPP writes the 100+ group with a negative span. Left as-is it would make
  # seq() run backwards and silently mis-weight the oldest cohort.
  out <- whep::read_wpp_population(by = "age_sex", data = .wpp_raw())
  top <- dplyr::filter(out, .data$age_start == 100L)
  testthat::expect_equal(unique(top$age_span), 1L)
})

testthat::test_that("years filters and totals collapse the age detail", {
  detail <- whep::read_wpp_population(
    by = "age_sex",
    years = 2010,
    data = .wpp_raw()
  )
  total <- whep::read_wpp_population(years = 2010, data = .wpp_raw())
  testthat::expect_setequal(unique(detail$year), 2010L)
  testthat::expect_equal(nrow(total), 2L)
  testthat::expect_equal(sum(total$population), sum(detail$population))
})

testthat::test_that("zero and missing populations are dropped, not zero-filled", {
  raw <- dplyr::mutate(.wpp_raw(), PopMale = 0, PopFemale = 0)
  out <- whep::read_wpp_population(data = raw)
  testthat::expect_equal(nrow(out), 0L)
})

testthat::test_that("a missing WPP column aborts", {
  testthat::expect_error(
    whep::read_wpp_population(
      data = dplyr::select(.wpp_raw(), -"PopFemale")
    ),
    "PopFemale"
  )
})

testthat::test_that("an unknown grain is rejected", {
  testthat::expect_error(
    whep::read_wpp_population(data = .wpp_raw(), by = "nope"),
    "arg_match|must be one of|nope"
  )
})

testthat::test_that("a manifest mismatch aborts and discards the file", {
  # The manifest is WHEP-recorded, not published by UN DESA, so a mismatch most
  # likely means the upstream file was revised. Either way the file must not be
  # used, and must not be left behind to be picked up as a cache hit.
  dir <- withr::local_tempdir()
  fetch <- function(url, path) writeLines("not the real file", path)
  testthat::expect_error(
    whep:::.wpp_download(dir, fetch = fetch),
    "manifest"
  )
  testthat::expect_false(
    file.exists(file.path(dir, whep:::.wpp_file_name()))
  )
})

testthat::test_that("the resolver prefers an explicit dir over the cache", {
  dir <- withr::local_tempdir()
  testthat::expect_equal(whep:::.resolve_wpp_dir(dir), dir)
  testthat::expect_equal(
    whep:::.resolve_wpp_dir(NULL),
    whep:::.wpp_cache_dir()
  )
})

testthat::test_that("an unresolved ISO3 is dropped and named, not kept as NA", {
  # Found by review: a code the crosswalk does not resolve used to survive on a
  # missing `area_code`, and build_protein_requirement() would then weight it
  # into an NA-keyed country-year that joins nothing downstream.
  raw <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan,
    ~PopMale, ~PopFemale,
    "ESP",      "Country/Area", 2010L, 0L,           5L,
    1000,     1000,
    "ZZZ",      "Country/Area", 2010L, 0L,           5L,
    500,      500
  )
  testthat::expect_message(
    whep::read_wpp_population(data = raw, by = "age_sex"),
    "ZZZ"
  )
  out <- suppressMessages(
    whep::read_wpp_population(data = raw, by = "age_sex")
  )
  testthat::expect_false(any(is.na(out$polity_code)))
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_setequal(out$iso3c, "ESP")
})


testthat::test_that("read_wpp_population maps pre-split SDN+SSD to SUD-1956-2011 under un-fold (#680)", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  raw <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "SDN",      "Country/Area", 1955L, 0L,           5L,          3500,     3500,
    "SSD",      "Country/Area", 1955L, 0L,           5L,          1500,     1500,
    "SDN",      "Country/Area", 2011L, 0L,           5L,          17000,    17000,
    "SSD",      "Country/Area", 2011L, 0L,           5L,          5000,     5000,
    "SDN",      "Country/Area", 2012L, 0L,           5L,          17500,    17500,
    "SSD",      "Country/Area", 2012L, 0L,           5L,          5250,     5250
  )

  out <- suppressWarnings(whep::read_wpp_population(data = raw))
  pre <- dplyr::filter(out, .data$year <= 2011L)
  post <- dplyr::filter(out, .data$year >= 2012L)

  testthat::expect_false("area_code" %in% names(out))
  # Total persons conserved across every year.
  testthat::expect_equal(
    sum(out$population),
    sum(raw$PopMale + raw$PopFemale) * 1000
  )
  testthat::expect_true(all(pre$polity_code == "SUD-1956-2011"))
  testthat::expect_equal(
    post$polity_code[match(c("SDN", "SSD"), post$iso3c)],
    c("SDN-2011-2025", "SSD-2011-2025")
  )
})

testthat::test_that("read_wpp_population emits native polity_code and totals run without area_code", {
  age_sex <- whep::read_wpp_population(
    by = "age_sex",
    years = 2010L,
    data = .wpp_raw()
  )
  total <- whep::read_wpp_population(
    by = "total",
    years = 2010L,
    data = .wpp_raw()
  )
  testthat::expect_false("area_code" %in% names(age_sex))
  testthat::expect_false("area_code" %in% names(total))
  testthat::expect_setequal(
    unique(age_sex$polity_code),
    c("ESP-1800-2025", "FRA-1919-2025")
  )
  testthat::expect_setequal(
    total$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025")
  )

  tot_pol <- whep:::.wpp_totals(age_sex)
  testthat::expect_false("area_code" %in% names(tot_pol))
  testthat::expect_equal(
    dplyr::arrange(tot_pol, .data$polity_code)$population,
    dplyr::arrange(total, .data$polity_code)$population
  )
  testthat::expect_equal(
    dplyr::arrange(tot_pol, .data$polity_code)$polity_code,
    dplyr::arrange(total, .data$polity_code)$polity_code
  )
})

testthat::test_that("read_wpp_population handles empty, partial sex, data.table, and restricted", {
  empty_raw <- .wpp_raw()[0L, ]
  out_ea <- whep::read_wpp_population(by = "age_sex", data = empty_raw)
  out_et <- whep::read_wpp_population(by = "total", data = empty_raw)
  testthat::expect_identical(nrow(out_ea), 0L)
  testthat::expect_identical(nrow(out_et), 0L)
  testthat::expect_null(attr(out_ea, ".internal.selfref"))
  testthat::expect_null(attr(out_et, ".internal.selfref"))

  # Asymmetric zero / NA male and female rows keep exact parity between grains.
  asym_raw <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "ESP",      "Country/Area", 2010L, 0L,           5L,          0,        100,
    "ESP",      "Country/Area", 2010L, 5L,           5L,          200,      NA_real_,
    "ESP",      "Country/Area", 2010L, 10L,          5L,          0,        0
  )
  dt_in <- data.table::as.data.table(asym_raw)
  dt_snap <- data.table::copy(dt_in)
  out_as <- whep::read_wpp_population(by = "age_sex", data = dt_in)
  out_tot <- whep::read_wpp_population(by = "total", data = dt_in)
  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_identical(out_as$sex, c("f", "m"))
  testthat::expect_identical(out_tot, whep:::.wpp_totals(out_as))
  testthat::expect_null(attr(out_as, ".internal.selfref"))
  testthat::expect_null(attr(out_tot, ".internal.selfref"))

  # Restricted provenance propagates through both grains and .wpp_totals.
  restr_raw <- whep::whep_carry_access(
    .wpp_raw(),
    tibble::tibble(data_access = "restricted")
  )
  out_ra <- whep::read_wpp_population(by = "age_sex", data = restr_raw)
  out_rt <- whep::read_wpp_population(by = "total", data = restr_raw)
  testthat::expect_identical(whep::whep_data_access(out_ra), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_rt), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(whep:::.wpp_totals(out_ra)),
    "restricted"
  )
})

testthat::test_that("polity_resolution = 'polities' resolves crosswalk-unmapped territories and preserves pre-split", {
  spec <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "XKX",      "Country/Area", 2000L, 0L,           5L,          40,       40,
    "XKX",      "Country/Area", 2015L, 0L,           5L,          50,       50,
    "BES",      "Country/Area", 2015L, 0L,           5L,          5,        5,
    "SXM",      "Country/Area", 2015L, 0L,           5L,          10,       10,
    "GGY",      "Country/Area", 2015L, 0L,           5L,          15,       15,
    "IMN",      "Country/Area", 2015L, 0L,           5L,          20,       20,
    "JEY",      "Country/Area", 2015L, 0L,           5L,          25,       25,
    "SDN",      "Country/Area", 2005L, 0L,           5L,          1000,     1000,
    "SSD",      "Country/Area", 2005L, 0L,           5L,          300,      300,
    "ESP",      "Country/Area", 2015L, 0L,           5L,          1000,     1000
  )

  # Default "crosswalk" drops the 6 non-FAOSTAT territories.
  cw <- suppressMessages(
    whep::read_wpp_population(data = spec, polity_resolution = "crosswalk")
  )
  testthat::expect_setequal(unique(cw$iso3c), c("SDN", "SSD", "ESP"))

  # "polities" resolves all 6 territories while keeping pre-split SDN/SSD collapsed.
  pol_tot <- whep::read_wpp_population(
    data = spec,
    by = "total",
    polity_resolution = "polities"
  )
  pol_as <- whep::read_wpp_population(
    data = spec,
    by = "age_sex",
    polity_resolution = "polities"
  )
  testthat::expect_equal(nrow(pol_tot), nrow(spec))
  testthat::expect_false(anyNA(pol_tot$polity_code))
  testthat::expect_equal(
    sum(pol_tot$population),
    sum(spec$PopMale + spec$PopFemale) * 1000
  )
  testthat::expect_equal(sum(pol_as$population), sum(pol_tot$population))

  lookup <- stats::setNames(
    pol_tot$polity_code[pol_tot$year == 2015L],
    pol_tot$iso3c[pol_tot$year == 2015L]
  )
  testthat::expect_identical(lookup[["XKX"]], "KOS-2008-2025")
  testthat::expect_identical(lookup[["BES"]], "BES-2010-2025")
  testthat::expect_identical(lookup[["SXM"]], "SXM-2010-2025")
  testthat::expect_identical(lookup[["GGY"]], "GGY-1800-2025")
  testthat::expect_identical(lookup[["IMN"]], "IMN-1800-2025")
  testthat::expect_identical(lookup[["JEY"]], "JEY-1800-2025")
  # Pre-split SDN and SSD stay collapsed to SUD-1956-2011.
  testthat::expect_true(
    all(pol_tot$polity_code[pol_tot$year == 2005L] == "SUD-1956-2011")
  )

  testthat::expect_error(
    whep::read_wpp_population(data = spec, polity_resolution = "invalid"),
    "must be one of"
  )
})

testthat::test_that("read_wpp_population obeys scaling linearity, monotonicity, and numeric filtering", {
  base_raw <- .wpp_raw()
  scale_k <- 2.5
  scaled_raw <- dplyr::mutate(
    base_raw,
    PopMale = .data$PopMale * scale_k,
    PopFemale = .data$PopFemale * scale_k
  )

  tot_1 <- whep::read_wpp_population(by = "total", data = base_raw)
  tot_k <- whep::read_wpp_population(by = "total", data = scaled_raw)
  as_1 <- whep::read_wpp_population(by = "age_sex", data = base_raw)
  as_k <- whep::read_wpp_population(by = "age_sex", data = scaled_raw)

  testthat::expect_equal(tot_k$population, tot_1$population * scale_k)
  testthat::expect_equal(as_k$population, as_1$population * scale_k)

  # Monotonicity: increasing one country-year's cohort strictly raises that
  # country-year total and leaves every other country-year unchanged.
  bumped <- base_raw
  bumped$PopMale[1L] <- bumped$PopMale[1L] + 10
  tot_b <- whep::read_wpp_population(by = "total", data = bumped)
  idx_esp10 <- tot_1$iso3c == "ESP" & tot_1$year == 2010L
  testthat::expect_equal(
    tot_b$population[idx_esp10] - tot_1$population[idx_esp10],
    10 * 1000
  )
  testthat::expect_equal(
    tot_b$population[!idx_esp10],
    tot_1$population[!idx_esp10]
  )

  # Inf, -Inf, NaN, negative, 0, and NA populations are excluded cleanly.
  bad_num <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "ESP",      "Country/Area", 2010L, 0L,           5L,          Inf,      100,
    "ESP",      "Country/Area", 2010L, 5L,           0L,          -Inf,     NaN,
    "ESP",      "Country/Area", 2010L, 10L,          NA_integer_, -5,       50,
    "ESP",      "Country/Area", 2010L, 15L,          -3L,         25,       0
  )
  out_as <- whep::read_wpp_population(by = "age_sex", data = bad_num)
  out_tot <- whep::read_wpp_population(by = "total", data = bad_num)
  testthat::expect_identical(out_as$sex, c("f", "f", "m"))
  testthat::expect_identical(out_as$age_span, c(5L, 1L, 1L))
  testthat::expect_equal(out_as$population, c(100000, 50000, 25000))
  testthat::expect_equal(out_tot$population, 175000)

  # Duplicate raw rows conserve total population across total and age_sex.
  dup_raw <- dplyr::bind_rows(base_raw[1L, ], base_raw[1L, ])
  dup_tot <- whep::read_wpp_population(by = "total", data = dup_raw)
  dup_as <- whep::read_wpp_population(by = "age_sex", data = dup_raw)
  testthat::expect_equal(nrow(dup_tot), 1L)
  testthat::expect_equal(dup_tot$population, sum(dup_as$population))
})

testthat::test_that("read_wpp_population handles empty filters, all-unmapped, single-row, and non-df", {
  base_raw <- .wpp_raw()

  # Non-matching years and empty years return typed 0-row tibbles.
  for (yrs in list(1800L, integer(0))) {
    e_tot <- whep::read_wpp_population(
      years = yrs,
      by = "total",
      data = base_raw
    )
    e_as <- whep::read_wpp_population(
      years = yrs,
      by = "age_sex",
      data = base_raw
    )
    testthat::expect_identical(nrow(e_tot), 0L)
    testthat::expect_identical(nrow(e_as), 0L)
    testthat::expect_identical(
      names(e_tot),
      c("year", "polity_code", "iso3c", "population")
    )
    testthat::expect_identical(
      names(e_as),
      c(
        "year",
        "polity_code",
        "iso3c",
        "age_start",
        "age_span",
        "sex",
        "population"
      )
    )
  }

  # Only aggregate rows returns 0 rows silently.
  agg_only <- dplyr::filter(base_raw, .data$LocTypeName != "Country/Area")
  testthat::expect_no_message(
    e_agg <- whep::read_wpp_population(data = agg_only)
  )
  testthat::expect_identical(nrow(e_agg), 0L)

  # All rows unmapped emits 100% drop notice and preserves restricted provenance.
  unm_raw <- whep::whep_carry_access(
    tibble::tribble(
      ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
      "ZZZ",      "Country/Area", 2010L, 0L,           5L,          100,      100
    ),
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_message(
    out_unm <- whep::read_wpp_population(data = unm_raw, by = "total"),
    "100%"
  )
  testthat::expect_identical(nrow(out_unm), 0L)
  testthat::expect_identical(whep::whep_data_access(out_unm), "restricted")

  # Single-row, single-sex input.
  one_sex <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "ESP",      "Country/Area", 2020L, 25L,          5L,          12.5,     0
  )
  s_as <- whep::read_wpp_population(by = "age_sex", data = one_sex)
  s_tot <- whep::read_wpp_population(by = "total", data = one_sex)
  testthat::expect_identical(nrow(s_as), 1L)
  testthat::expect_identical(s_as$sex, "m")
  testthat::expect_equal(s_as$population, 12500)
  testthat::expect_equal(s_tot$population, 12500)

  # Non-data-frame input aborts via column check.
  testthat::expect_error(
    whep::read_wpp_population(data = 1:5),
    "Missing columns"
  )
})

testthat::test_that("WPP file resolver, manifest checks, and offline reader paths work without network", {
  tmp_env <- withr::local_tempdir()
  tmp_arg <- withr::local_tempdir()

  # Precedence: explicit dir > WHEP_WPP_DIR > cache dir.
  withr::local_envvar(WHEP_WPP_DIR = tmp_env)
  testthat::expect_identical(whep:::.resolve_wpp_dir(tmp_arg), tmp_arg)
  testthat::expect_identical(whep:::.resolve_wpp_dir(NULL), tmp_env)

  withr::with_envvar(c(WHEP_WPP_DIR = ""), {
    testthat::expect_identical(
      whep:::.resolve_wpp_dir(NULL),
      whep:::.wpp_cache_dir()
    )
  })

  # Manifest check rejects missing file, wrong size, and wrong MD5.
  missing_path <- file.path(tmp_arg, whep:::.wpp_file_name())
  testthat::expect_false(whep:::.wpp_manifest_ok(missing_path))

  tiny_path <- file.path(tmp_arg, whep:::.wpp_file_name())
  readr::write_csv(.wpp_raw(), tiny_path)
  testthat::expect_false(whep:::.wpp_manifest_ok(tiny_path))

  tiny_sz <- as.numeric(unname(file.info(tiny_path)$size))
  testthat::with_mocked_bindings(
    .wpp_bytes = function() tiny_sz,
    {
      testthat::expect_false(whep:::.wpp_manifest_ok(tiny_path))
    }
  )

  # Cache-hit path: download callback is never called; read_wpp_population reads file.
  state <- rlang::env(dl_calls = 0L)
  testthat::with_mocked_bindings(
    .wpp_manifest_ok = function(path) file.exists(path),
    {
      raw_hit <- whep:::.wpp_read_file(
        dir = tmp_arg,
        download = function(d) {
          state$dl_calls <- state$dl_calls + 1L
          file.path(d, whep:::.wpp_file_name())
        }
      )
      testthat::expect_identical(state$dl_calls, 0L)
      testthat::expect_equal(nrow(raw_hit), nrow(.wpp_raw()))

      pop_disk <- whep::read_wpp_population(years = 2010L, dir = tmp_arg)
      pop_mem <- whep::read_wpp_population(years = 2010L, data = .wpp_raw())
      testthat::expect_equal(pop_disk, pop_mem)
    }
  )

  # Cache-miss path: invokes download callback once and parses returned file.
  miss_dir <- withr::local_tempdir()
  miss_state <- rlang::env(dl_calls = 0L)
  raw_miss <- whep:::.wpp_read_file(
    dir = miss_dir,
    download = function(d) {
      miss_state$dl_calls <- miss_state$dl_calls + 1L
      out_p <- file.path(d, whep:::.wpp_file_name())
      readr::write_csv(.wpp_raw(), out_p)
      out_p
    }
  )
  testthat::expect_identical(miss_state$dl_calls, 1L)
  testthat::expect_equal(nrow(raw_miss), nrow(.wpp_raw()))

  # .wpp_download success path creates nested dir and retains verified file.
  nested_dir <- file.path(withr::local_tempdir(), "sub", "wpp")
  testthat::with_mocked_bindings(
    .wpp_manifest_ok = function(path) file.exists(path),
    {
      got_path <- suppressMessages(
        whep:::.wpp_download(
          nested_dir,
          fetch = function(url, path) writeLines("ok", path)
        )
      )
      testthat::expect_true(file.exists(got_path))
    }
  )

  # .wpp_totals handles 0-row restricted and area_code-only parsed frames.
  empty_parsed <- whep::whep_carry_access(
    whep:::.wpp_empty_age_sex(),
    tibble::tibble(data_access = "restricted")
  )
  tot_empty <- whep:::.wpp_totals(empty_parsed)
  testthat::expect_identical(nrow(tot_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(tot_empty), "restricted")
  testthat::expect_null(attr(tot_empty, ".internal.selfref"))

  area_parsed <- tibble::tribble(
    ~year, ~area_code, ~iso3c, ~age_start, ~age_span, ~sex, ~population,
    2010L, 203L,       "ESP",  0L,         5L,        "m",  1000,
    2010L, 203L,       "ESP",  0L,         5L,        "f",  1500
  )
  tot_area <- whep:::.wpp_totals(area_parsed)
  testthat::expect_identical(tot_area$polity_code, "ESP-1800-2025")
  testthat::expect_equal(tot_area$population, 2500)
})

testthat::test_that("Time = NA rows are dropped before polity resolution without misreporting valid ISO3", {
  # W1: Valid ISO3 ("ESP") with a Time = NA row must not be reported as unmapped.
  raw_na_time <- tibble::tribble(
    ~ISO3_code, ~LocTypeName,   ~Time,       ~AgeGrpStart, ~AgeGrpSpan, ~PopMale, ~PopFemale,
    "ESP",      "Country/Area", 2010L,       0L,           5L,          100,      100,
    "ESP",      "Country/Area", NA_integer_, 5L,           5L,          50,       50
  )
  testthat::expect_no_message(
    out_tot <- whep::read_wpp_population(data = raw_na_time, by = "total")
  )
  testthat::expect_identical(nrow(out_tot), 1L)
  testthat::expect_identical(out_tot$year, 2010L)
  testthat::expect_identical(out_tot$polity_code, "ESP-1800-2025")
  testthat::expect_equal(out_tot$population, 200000)

  # All Time = NA rows return typed 0-row tibble silently.
  all_na_time <- raw_na_time[2L, ]
  testthat::expect_no_message(
    out_empty <- whep::read_wpp_population(data = all_na_time, by = "age_sex")
  )
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(
    names(out_empty),
    c(
      "year",
      "polity_code",
      "iso3c",
      "age_start",
      "age_span",
      "sex",
      "population"
    )
  )
})
