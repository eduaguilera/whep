# Fixture-first, per the plan's Execution DAG (#1000, T34): the
# source-scoped alias rows these slugs need are a whep-polities
# deliverable that is not published yet, so every test but the delegation
# one injects its own alias table. Fixture polity codes are prefixed
# `FIX-` so they cannot be mistaken for upstream codes; the one real code
# used, `ESP-1800-2025`, is read back from the shipped `polities`.

# Reader-shaped rows: the columns `resolve_admin_units()` reads, plus the
# verbatim name it must never read.
unit_rows <- function(
  ids,
  years,
  nuts_version = NA_character_,
  source = "TEST_SOURCE"
) {
  tibble::tibble(
    source = source,
    source_native_unit_id = ids,
    source_native_unit_name = paste("name of", ids),
    nuts_version = nuts_version,
    year = as.integer(years)
  )
}

# One or more rows in the `polity_label_aliases` schema, including the
# three columns this function does not read, so the injected table is
# shaped exactly like the published one.
alias_rows <- function(
  source_label,
  source,
  polity_code,
  year_start = NA_integer_,
  year_end = NA_integer_
) {
  tibble::tibble(
    source_label = source_label,
    source = source,
    year_start = as.integer(year_start),
    year_end = as.integer(year_end),
    polity_code = polity_code,
    common_name = polity_code,
    confidence = "high",
    observed_rows = NA_integer_
  )
}

test_that("a NUTS code resolves differently under two version slugs", {
  # FR21 is Champagne-Ardenne under NUTS 2013; a NUTS 2016 table that
  # reused the code for another polygon means something else by it.
  aliases <- alias_rows(
    source_label = c("FR21", "FR21"),
    source = c("eurostat-nuts2013", "eurostat-nuts2016"),
    polity_code = c("FIX-CHAMPARD-1790-2016", "FIX-OTHER-2016-2025")
  )
  rows <- unit_rows(
    ids = c("FR21", "FR21"),
    years = c(1995L, 1995L),
    nuts_version = c("2013", "2016")
  )

  out <- whep::resolve_admin_units(rows, "eurostat-nuts", aliases = aliases)

  expect_identical(
    out$rows$alias_source,
    c("eurostat-nuts2013", "eurostat-nuts2016")
  )
  expect_identical(
    out$rows$level_polity_code,
    c("FIX-CHAMPARD-1790-2016", "FIX-OTHER-2016-2025")
  )
})

test_that("FR21 and FRF2 resolve to one polity, overlap counted once", {
  # The 2016 recoding renames the same polygon, so both codes are aliases
  # of one polity. DEDUPING THE OVERLAP IS THE READER'S JOB: the Eurostat
  # reader keeps the newest vintage of a mixed-vintage response
  # (R/admin_stats_eurostat.R), and this function resolves what it is
  # given. Both halves are asserted below.
  aliases <- alias_rows(
    source_label = c("FR21", "FRF2"),
    source = c("eurostat-nuts2013", "eurostat-nuts2016"),
    polity_code = "FIX-CHAMPARD-1790-2016"
  )
  deduped <- dplyr::bind_rows(
    unit_rows("FR21", 1989L, nuts_version = "2013"),
    unit_rows(rep("FRF2", 10L), 1990:1999, nuts_version = "2016")
  )

  out <- whep::resolve_admin_units(deduped, "eurostat-nuts", aliases = aliases)
  per_year <- dplyr::count(out$rows, year)

  expect_identical(
    unique(out$rows$level_polity_code),
    "FIX-CHAMPARD-1790-2016"
  )
  expect_true(all(per_year$n == 1L))
  expect_identical(nrow(per_year), 11L)

  # The same input WITHOUT the reader's dedupe: resolution maps both
  # vintages onto the one polity and leaves the double count standing.
  overlapping <- dplyr::bind_rows(
    deduped,
    unit_rows(rep("FR21", 10L), 1990:1999, nuts_version = "2013")
  )
  both <- whep::resolve_admin_units(
    overlapping,
    "eurostat-nuts",
    aliases = aliases
  )

  expect_identical(
    unique(both$rows$level_polity_code),
    "FIX-CHAMPARD-1790-2016"
  )
  expect_identical(max(dplyr::count(both$rows, year)$n), 2L)
})

test_that("a genuine boundary change resolves to two polities by year", {
  # One identifier, two territorial periods: the year decides, exactly as
  # the year-scoped alias route decides for a country label.
  aliases <- alias_rows(
    source_label = c("35", "35"),
    source = c("ibge-uf", "ibge-uf"),
    polity_code = c("FIX-SP-1900-1960", "FIX-SP-1960-2025"),
    year_start = c(1900L, 1960L),
    year_end = c(1959L, 2025L)
  )
  rows <- unit_rows(c("35", "35"), c(1950L, 2000L))

  out <- whep::resolve_admin_units(rows, "ibge-uf", aliases = aliases)

  expect_identical(
    out$rows$level_polity_code,
    c("FIX-SP-1900-1960", "FIX-SP-1960-2025")
  )
})

test_that("a scoped alias never applies under another code system", {
  # "35" is an IBGE UF and a NUTS-shaped string at once. A scoped alias
  # speaks for its own code system only, so the Eurostat slug gets NA
  # rather than Sao Paulo.
  aliases <- alias_rows("35", "ibge-uf", "FIX-SP-1960-2025")
  rows <- unit_rows("35", 2000L, nuts_version = "2016")

  as_nuts <- whep::resolve_admin_units(
    rows,
    "eurostat-nuts",
    aliases = aliases
  )
  as_uf <- whep::resolve_admin_units(rows, "ibge-uf", aliases = aliases)

  expect_identical(as_nuts$rows$alias_source, "eurostat-nuts2016")
  expect_identical(as_nuts$rows$level_polity_code, NA_character_)
  expect_identical(as_uf$rows$level_polity_code, "FIX-SP-1960-2025")
})

test_that("an unscoped alias applies under any code system", {
  # Inherited from `resolve_polity_label()`, deliberately: an unscoped
  # alias applies to any source there, and mirroring that is what keeps
  # the injected and published routes one authority rather than two. It
  # is also why upstream should scope every admin alias by code system --
  # native identifiers collide across systems, and an unscoped one would
  # answer for all of them.
  aliases <- alias_rows("35", NA_character_, "FIX-ANY-1900-2025")
  rows <- unit_rows("35", 2000L, nuts_version = "2016")

  as_nuts <- whep::resolve_admin_units(
    rows,
    "eurostat-nuts",
    aliases = aliases
  )
  as_uf <- whep::resolve_admin_units(rows, "ibge-uf", aliases = aliases)

  expect_identical(as_nuts$rows$level_polity_code, "FIX-ANY-1900-2025")
  expect_identical(as_uf$rows$level_polity_code, "FIX-ANY-1900-2025")
})

test_that("the more specific alias wins where several match", {
  # Year-scoped over unscoped, then source-scoped, then the narrower
  # span: the ordering `resolve_polity_label()` applies.
  aliases <- dplyr::bind_rows(
    alias_rows("19", NA_character_, "FIX-UNSCOPED"),
    alias_rows("19", "usda-nass-fips", "FIX-SOURCE-SCOPED"),
    alias_rows(
      "19",
      "usda-nass-fips",
      "FIX-YEAR-SCOPED",
      year_start = 1990L,
      year_end = 2025L
    )
  )
  rows <- unit_rows(c("19", "19"), c(1980L, 2000L))

  out <- whep::resolve_admin_units(rows, "usda-nass-fips", aliases = aliases)

  expect_identical(
    out$rows$level_polity_code,
    c("FIX-SOURCE-SCOPED", "FIX-YEAR-SCOPED")
  )
})

test_that("resolution never reads the verbatim unit name", {
  # An alias keyed on the NAME must not resolve a row keyed on the code:
  # names are diagnostic here, and matching them would be a second
  # authority for what a unit is.
  aliases <- alias_rows(
    "name of FR21",
    "eurostat-nuts2013",
    "FIX-CHAMPARD-1790-2016"
  )
  rows <- unit_rows("FR21", 1995L, nuts_version = "2013")

  out <- whep::resolve_admin_units(rows, "eurostat-nuts", aliases = aliases)

  expect_identical(out$rows$level_polity_code, NA_character_)
})

test_that("the whep-lab family slug resolves a Spain province id", {
  # The in-house families are keyed on the compilation's own
  # `admin_unit_id` ("ESP-ES111"), one code system per family.
  aliases <- alias_rows(
    "ESP-ES111",
    "whep-lab-spain-provinces",
    "FIX-ES111-1833-2025"
  )
  rows <- unit_rows(
    c("ESP-ES111", "ESP-ES112"),
    c(2000L, 2000L),
    source = "ES_provinces"
  )

  out <- whep::resolve_admin_units(
    rows,
    "whep-lab-spain-provinces",
    aliases = aliases
  )

  expect_identical(
    out$rows$level_polity_code,
    c("FIX-ES111-1833-2025", NA_character_)
  )
  expect_identical(out$diagnostics$n_unresolved, 1L)
  expect_identical(out$diagnostics$example_ids, "ESP-ES112")
})

test_that("unresolved rows keep NA and are counted in the diagnostics", {
  aliases <- alias_rows("19", "usda-nass-fips", "FIX-IOWA-1846-2025")
  rows <- unit_rows(c("19", "27", "31"), c(2020L, 2020L, 2020L))

  out <- whep::resolve_admin_units(rows, "usda-nass-fips", aliases = aliases)

  expect_identical(nrow(out$rows), 3L)
  expect_identical(sum(is.na(out$rows$level_polity_code)), 2L)
  expect_identical(
    names(out$diagnostics),
    c("source", "alias_source", "n_rows", "n_unresolved", "example_ids")
  )
  expect_identical(out$diagnostics$n_rows, 3L)
  expect_identical(out$diagnostics$n_unresolved, 2L)
  expect_identical(out$diagnostics$example_ids, "27|31")
})

test_that("a fully resolved group reports no example ids", {
  aliases <- alias_rows("19", "usda-nass-fips", "FIX-IOWA-1846-2025")
  rows <- unit_rows("19", 2020L)

  out <- whep::resolve_admin_units(rows, "usda-nass-fips", aliases = aliases)

  expect_identical(out$diagnostics$n_unresolved, 0L)
  expect_identical(out$diagnostics$example_ids, NA_character_)
})

test_that("a versioned system with no version resolves nothing", {
  # Falling back to the bare "eurostat-nuts" slug would silently borrow
  # whichever vintage upstream scoped its alias to.
  aliases <- alias_rows("FR21", "eurostat-nuts2013", "FIX-CHAMPARD-1790-2016")
  rows <- unit_rows("FR21", 1995L, nuts_version = NA_character_)

  out <- whep::resolve_admin_units(rows, "eurostat-nuts", aliases = aliases)

  expect_identical(out$rows$alias_source, NA_character_)
  expect_identical(out$rows$level_polity_code, NA_character_)
  expect_identical(out$diagnostics$n_unresolved, 1L)
})

test_that("code_system may vary per row", {
  aliases <- dplyr::bind_rows(
    alias_rows("19", "usda-nass-fips", "FIX-IOWA-1846-2025"),
    alias_rows("35", "ibge-uf", "FIX-SP-1960-2025")
  )
  rows <- unit_rows(c("19", "35"), c(2020L, 2020L))

  out <- whep::resolve_admin_units(
    rows,
    c("usda-nass-fips", "ibge-uf"),
    aliases = aliases
  )

  expect_identical(
    out$rows$level_polity_code,
    c("FIX-IOWA-1846-2025", "FIX-SP-1960-2025")
  )
})

test_that("a non-default year column is honoured", {
  aliases <- alias_rows(
    "35",
    "ibge-uf",
    "FIX-SP-1960-2025",
    year_start = 1960L,
    year_end = 2025L
  )
  rows <- unit_rows(c("35", "35"), c(1950L, 2000L)) |>
    dplyr::rename(reference_year = "year")

  out <- whep::resolve_admin_units(
    rows,
    "ibge-uf",
    year_col = "reference_year",
    aliases = aliases
  )

  expect_identical(
    out$rows$level_polity_code,
    c(NA_character_, "FIX-SP-1960-2025")
  )
})

test_that("an empty input returns empty rows and diagnostics", {
  rows <- unit_rows(character(), integer())

  out <- whep::resolve_admin_units(
    rows,
    "ibge-uf",
    aliases = alias_rows(
      "35",
      "ibge-uf",
      "FIX-SP-1960-2025"
    )
  )

  expect_identical(nrow(out$rows), 0L)
  expect_true("level_polity_code" %in% names(out$rows))
  expect_identical(nrow(out$diagnostics), 0L)
})

test_that("an unknown code system aborts naming the vocabulary", {
  rows <- unit_rows("19", 2020L)

  expect_error(
    whep::resolve_admin_units(rows, "nass"),
    "code_system"
  )
})

test_that("a missing identifier column aborts naming it", {
  rows <- unit_rows("19", 2020L) |>
    dplyr::select(-"source_native_unit_id")

  expect_error(
    whep::resolve_admin_units(rows, "usda-nass-fips"),
    "source_native_unit_id"
  )
})

test_that("a versioned system without nuts_version aborts", {
  rows <- unit_rows("FR21", 1995L) |> dplyr::select(-"nuts_version")

  expect_error(
    whep::resolve_admin_units(rows, "eurostat-nuts"),
    "nuts_version"
  )
})

test_that("an alias table missing schema columns aborts", {
  rows <- unit_rows("19", 2020L)
  aliases <- alias_rows("19", "usda-nass-fips", "FIX-IOWA-1846-2025") |>
    dplyr::select(-"year_end")

  expect_error(
    whep::resolve_admin_units(rows, "usda-nass-fips", aliases = aliases),
    "year_end"
  )
})

test_that("a code_system of the wrong length aborts", {
  rows <- unit_rows(c("19", "27"), c(2020L, 2020L))

  expect_error(
    whep::resolve_admin_units(
      rows,
      c("usda-nass-fips", "ibge-uf", "ibge-uf")
    ),
    "length 1"
  )
})

test_that("a non-numeric year column aborts", {
  rows <- unit_rows("19", 2020L) |>
    dplyr::mutate(year = as.character(year))

  expect_error(
    whep::resolve_admin_units(rows, "usda-nass-fips"),
    "numeric"
  )
})

test_that("aliases = NULL reads the published alias map, ALIAS ROUTE ONLY", {
  # The one leg that reads package data (`polity_label_aliases`), so it is
  # also the leg proving the production default is wired to the real
  # table. No network and no WHEP_* path, so it belongs in the suite; on
  # the development machine it must be run through PowerShell, where
  # loading `data/polities.rda` does not segfault.
  #
  # "ESP" is not an administrative identifier -- it is the container's own
  # ISO3. `resolve_polity_label()`'s identity routes would answer for it
  # (its NAME/ISO3 fallback), but `resolve_admin_units()` must never take
  # that route: an administrative unit id that happens to collide with a
  # polity name or ISO3 code must resolve to NA, not to the container.
  # That is finding #1000/T34-3's regression pin, and it is leg one.
  #
  # THE PIN USED TO REST ON AN EMPTY MAP, and no longer can. It asserted that
  # `"19"` was unresolved too, which held only because not one published alias
  # was scoped to a code system this function names (1,007 rows over 15
  # sources on the 2026-09-03 snapshot). The whep-polities re-sync published
  # those slugs, so `"19"` is Iowa now. An assertion that a lookup fails
  # because the table is EMPTY stops testing anything the moment the table is
  # filled -- and reads as a regression when the deliverable lands.
  #
  # So the legs pin what stays true: the container's ISO3 is refused (1), a
  # real identifier under a live slug resolves, which is what proves the
  # production default reads the real table (2), and an identifier in no alias
  # is still refused under that SAME live slug (3). Leg three is what keeps
  # leg one meaningful: without it, leg one's `NA` could be dismissed as
  # "that slug has no rows".
  rows <- unit_rows(c("ESP", "19", "ZZ999"), c(2000L, 2020L, 2020L))

  out <- whep::resolve_admin_units(
    rows,
    c("whep-lab-spain-provinces", "usda-nass-fips", "usda-nass-fips")
  )

  expect_true(is.na(out$rows$level_polity_code[1]))
  expect_identical(out$rows$level_polity_code[2], "USA-IA-1846-2025")
  expect_true(is.na(out$rows$level_polity_code[3]))
  expect_identical(out$diagnostics$n_unresolved, c(1L, 1L))
  expect_identical(
    sort(out$diagnostics$example_ids),
    c("ESP", "ZZ999")
  )
})

test_that("aliases = NULL still resolves a genuine published alias", {
  # Mirrors the previous test's other direction: once a code-system-scoped
  # row exists in the published table, the production path must resolve
  # it -- the fix narrows the route, it must not also break resolution.
  # `polity_label_aliases` is package data, not a function, but
  # `local_mocked_bindings()` (testthat >= 3.2) rebinds any named object
  # in the namespace, so this stands in for the whep-polities deliverable
  # landing without waiting for it.
  fake_aliases <- alias_rows("19", "usda-nass-fips", "FIX-IOWA-1846-2025")
  testthat::local_mocked_bindings(
    polity_label_aliases = fake_aliases,
    .package = "whep"
  )
  rows <- unit_rows("19", 2020L)

  out <- whep::resolve_admin_units(rows, "usda-nass-fips")

  expect_identical(out$rows$level_polity_code, "FIX-IOWA-1846-2025")
  expect_identical(out$diagnostics$n_unresolved, 0L)
})

test_that("aliases = NULL never falls through to the name or ISO3 route", {
  # Direct regression for finding #1000/T34-3: even when the published
  # table (mocked here) carries rows, an id with no matching alias row
  # must stay NA under aliases = NULL -- it must not fall through to
  # `resolve_polity_label()`'s name/ISO3 identity routes, which would
  # answer for "ESP" via the container polity's own ISO3 code.
  testthat::local_mocked_bindings(
    polity_label_aliases = alias_rows(
      "19",
      "usda-nass-fips",
      "FIX-IOWA-1846-2025"
    ),
    .package = "whep"
  )
  rows <- unit_rows("ESP", 2000L)

  out <- whep::resolve_admin_units(rows, "whep-lab-spain-provinces")

  expect_true(is.na(out$rows$level_polity_code))
  expect_identical(out$diagnostics$n_unresolved, 1L)
})

test_that("resolve_admin_units handles NA keys, dt immutability, and access", {
  aliases <- dplyr::bind_rows(
    alias_rows("19", "usda-nass-fips", "FIX-IOWA-BASE"),
    alias_rows(
      "19",
      "usda-nass-fips",
      "FIX-IOWA-NARROW",
      year_start = 2000L,
      year_end = 2010L
    ),
    alias_rows(
      "19",
      "usda-nass-fips",
      "FIX-IOWA-WIDE",
      year_start = 1990L,
      year_end = 2025L
    )
  )
  dt_in <- data.table::data.table(
    source = c("S1", "S1", "S1", "S1"),
    source_native_unit_id = c("19", "19", NA_character_, "19"),
    source_native_unit_name = c("a", "b", "c", "d"),
    nuts_version = NA_character_,
    year = c(2005L, 1995L, 2005L, NA_integer_)
  )
  snap_in <- serialize(dt_in, NULL)
  out <- whep::resolve_admin_units(dt_in, "usda-nass-fips", aliases = aliases)

  expect_identical(serialize(dt_in, NULL), snap_in)
  expect_identical(
    out$rows$level_polity_code,
    c("FIX-IOWA-NARROW", "FIX-IOWA-WIDE", NA_character_, "FIX-IOWA-BASE")
  )
  expect_null(attr(out$rows, ".internal.selfref"))
  expect_null(attr(out$diagnostics, ".internal.selfref"))

  snap_rows <- serialize(out$rows, NULL)
  data.table::setorderv(dt_in, "year", na.last = TRUE)
  expect_identical(serialize(out$rows, NULL), snap_rows)

  restr_in <- whep::whep_carry_access(
    unit_rows(c("19", "99"), c(2005L, 2005L)),
    tibble::tibble(data_access = "restricted")
  )
  restr_out <- whep::resolve_admin_units(
    restr_in,
    "usda-nass-fips",
    aliases = aliases
  )
  expect_s3_class(restr_out$rows, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(restr_out$rows), "restricted")
  expect_s3_class(restr_out$diagnostics, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(restr_out$diagnostics), "restricted")

  restr_empty <- whep::resolve_admin_units(
    restr_in[0L, ],
    "usda-nass-fips",
    aliases = aliases
  )
  expect_s3_class(restr_empty$rows, "whep_restricted_tbl")
  expect_s3_class(restr_empty$diagnostics, "whep_restricted_tbl")
})

test_that("all declared code systems build expected slugs including >1024 mix", {
  systems <- whep:::.admin_code_systems()
  versioned <- whep:::.admin_versioned_systems()
  unversioned <- setdiff(systems, versioned)

  expect_true(all(c("eurostat-nuts", "jrc-nuts") %in% versioned))
  expect_true(all(c("usda-nass-fips", "ibge-uf") %in% unversioned))
  expect_true(any(startsWith(unversioned, "whep-lab-")))

  # Every unversioned system resolves without requiring nuts_version
  for (sys in unversioned) {
    al <- alias_rows("U01", sys, paste0("FIX-", sys))
    rows_no_nuts <- tibble::tibble(
      source = "S1",
      source_native_unit_id = "U01",
      year = 2000L
    )
    res <- whep::resolve_admin_units(rows_no_nuts, sys, aliases = al)
    expect_identical(res$rows$alias_source, sys)
    expect_identical(res$rows$level_polity_code, paste0("FIX-", sys))
    expect_identical(res$diagnostics$n_unresolved, 0L)
  }

  # Versioned jrc-nuts and numeric nuts_version coerce cleanly to character
  al_jrc <- alias_rows("FRF2", "jrc-nuts2016", "FIX-JRC-FRF2")
  rows_jrc <- tibble::tibble(
    source = "JRC",
    source_native_unit_id = c("FRF2", "FRF2"),
    nuts_version = c(2016L, NA_integer_),
    year = c(2016L, 2016L)
  )
  res_jrc <- whep::resolve_admin_units(rows_jrc, "jrc-nuts", aliases = al_jrc)
  expect_identical(res_jrc$rows$alias_source, c("jrc-nuts2016", NA_character_))
  expect_identical(
    res_jrc$rows$level_polity_code,
    c("FIX-JRC-FRF2", NA_character_)
  )

  # Mixed per-row code_system above the 1024-row fast-path threshold
  n_big <- 1100L
  pat_id <- c("FR21", "FRF2", "19", "35")
  pat_ver <- c("2013", NA_character_, NA_character_, "2016")
  pat_cs <- c("eurostat-nuts", "jrc-nuts", "usda-nass-fips", "ibge-uf")
  rows_big <- tibble::tibble(
    source = "BIG",
    source_native_unit_id = rep(pat_id, length.out = n_big),
    nuts_version = rep(pat_ver, length.out = n_big),
    year = rep(2010L, n_big)
  )
  cs_big <- rep(pat_cs, length.out = n_big)
  al_big <- dplyr::bind_rows(
    alias_rows("FR21", "eurostat-nuts2013", "FIX-FR21"),
    alias_rows("FRF2", "jrc-nuts2016", "FIX-FRF2"),
    alias_rows("19", "usda-nass-fips", "FIX-IA"),
    alias_rows("35", "ibge-uf", "FIX-SP")
  )
  res_big <- whep::resolve_admin_units(rows_big, cs_big, aliases = al_big)
  exp_slug <- rep(
    c("eurostat-nuts2013", NA_character_, "usda-nass-fips", "ibge-uf"),
    length.out = n_big
  )
  exp_code <- rep(
    c("FIX-FR21", NA_character_, "FIX-IA", "FIX-SP"),
    length.out = n_big
  )
  expect_identical(res_big$rows$alias_source, exp_slug)
  expect_identical(res_big$rows$level_polity_code, exp_code)
  expect_identical(sum(res_big$diagnostics$n_rows), n_big)
  expect_identical(
    sum(res_big$diagnostics$n_unresolved),
    sum(is.na(exp_code))
  )
})

test_that("year bounds, specificity tiers, label keys, and overwrite hold", {
  # Closed [year_start, year_end], open-ended spans, empty source, inverted span
  al_bounds <- dplyr::bind_rows(
    alias_rows("A", "ibge-uf", "FIX-OPEN-HI", year_start = 1950L),
    alias_rows("B", "ibge-uf", "FIX-OPEN-LO", year_end = 1980L),
    alias_rows("C", "", "FIX-EMPTY-SRC"),
    alias_rows(
      "D",
      "ibge-uf",
      "FIX-INVERTED",
      year_start = 2000L,
      year_end = 1990L
    ),
    alias_rows("D", "ibge-uf", "FIX-FALLBACK"),
    alias_rows(
      "E",
      "ibge-uf",
      "FIX-CLOSED",
      year_start = 1960L,
      year_end = 1970L
    )
  )
  rows_b <- unit_rows(
    ids = c("A", "A", "B", "B", "C", "D", "E", "E", "E", "E"),
    years = c(
      1949L,
      1950L,
      1980L,
      1981L,
      2000L,
      1995L,
      1959L,
      1960L,
      1970L,
      1971L
    )
  )
  out_b <- whep::resolve_admin_units(rows_b, "ibge-uf", aliases = al_bounds)
  expect_identical(
    out_b$rows$level_polity_code,
    c(
      NA_character_,
      "FIX-OPEN-HI",
      "FIX-OPEN-LO",
      NA_character_,
      "FIX-EMPTY-SRC",
      "FIX-FALLBACK",
      NA_character_,
      "FIX-CLOSED",
      "FIX-CLOSED",
      NA_character_
    )
  )

  # 4-tier specificity: (yr+src) > (yr, unscoped) > (src, unscoped) > unscoped
  al_spec <- dplyr::bind_rows(
    alias_rows("19", NA_character_, "FIX-T4-NONE"),
    alias_rows("19", "usda-nass-fips", "FIX-T3-SRC"),
    alias_rows(
      "19",
      NA_character_,
      "FIX-T2-YR",
      year_start = 1980L,
      year_end = 2010L
    ),
    alias_rows(
      "19",
      "usda-nass-fips",
      "FIX-T1-BOTH-WIDE",
      year_start = 1990L,
      year_end = 2020L
    ),
    alias_rows(
      "19",
      "usda-nass-fips",
      "FIX-T1-BOTH-NARROW",
      year_start = 2000L,
      year_end = 2005L
    ),
    alias_rows(
      "19",
      "usda-nass-fips",
      "FIX-T1-BOTH-OPEN",
      year_start = 1990L,
      year_end = NA_integer_
    )
  )
  rows_spec <- unit_rows(
    ids = rep("19", 5L),
    years = c(1970L, 1985L, 1995L, 2003L, 2025L)
  )
  out_spec <- whep::resolve_admin_units(
    rows_spec,
    "usda-nass-fips",
    aliases = al_spec
  )
  expect_identical(
    out_spec$rows$level_polity_code,
    c(
      "FIX-T3-SRC",
      "FIX-T2-YR",
      "FIX-T1-BOTH-WIDE",
      "FIX-T1-BOTH-NARROW",
      "FIX-T1-BOTH-OPEN"
    )
  )

  # Normalization + qualifiers_kept attribute vs default stripped key
  al_qual <- alias_rows(
    c("FR21 (old)", "FR21 (new)"),
    "eurostat-nuts2013",
    c("FIX-OLD", "FIX-NEW")
  )
  attr(al_qual, "label_key") <- "qualifiers_kept"
  rows_qual <- unit_rows(
    c("  fr21 (OLD) ", "FR21 (new)", "FR21"),
    c(2000L, 2000L, 2000L),
    nuts_version = "2013"
  )
  out_qual <- whep::resolve_admin_units(
    rows_qual,
    "eurostat-nuts",
    aliases = al_qual
  )
  expect_identical(
    out_qual$rows$level_polity_code,
    c("FIX-OLD", "FIX-NEW", NA_character_)
  )

  # Pre-existing level_polity_code and alias_source are overwritten; idempotent
  rows_pre <- unit_rows(c("19", "99"), c(2003L, 2003L)) |>
    dplyr::mutate(
      alias_source = "STALE_SLUG",
      level_polity_code = "STALE_CODE"
    )
  out_1 <- whep::resolve_admin_units(
    rows_pre,
    "usda-nass-fips",
    aliases = al_spec
  )
  out_2 <- whep::resolve_admin_units(
    out_1$rows,
    "usda-nass-fips",
    aliases = al_spec
  )
  expect_identical(out_1$rows$alias_source, rep("usda-nass-fips", 2L))
  expect_identical(
    out_1$rows$level_polity_code,
    c("FIX-T1-BOTH-NARROW", NA_character_)
  )
  expect_identical(out_1$rows, out_2$rows)
  expect_identical(out_1$diagnostics, out_2$diagnostics)
})

test_that("diagnostics enforce count conservation, C-locale cap, NA sources, >10 groups", {
  # >5 distinct unresolved IDs capped at 5 in C-locale, duplicates collapsed
  al_none <- alias_rows("MATCH", "ibge-uf", "FIX-MATCH")
  rows_cap <- unit_rows(
    ids = c("z", "a", "B", "A", "m", "c", "b", "A", "MATCH"),
    years = rep(2000L, 9L),
    source = "S_CAP"
  )
  out_cap <- whep::resolve_admin_units(rows_cap, "ibge-uf", aliases = al_none)
  expect_identical(out_cap$diagnostics$n_rows, 9L)
  expect_identical(out_cap$diagnostics$n_unresolved, 8L)
  expect_identical(out_cap$diagnostics$example_ids, "A|B|a|b|c")

  # Derived residuals (all NA ids) count as unresolved with NA example_ids
  rows_res <- unit_rows(c(NA_character_, NA_character_), c(2000L, 2001L))
  out_res <- whep::resolve_admin_units(rows_res, "ibge-uf", aliases = al_none)
  expect_identical(out_res$diagnostics$n_rows, 2L)
  expect_identical(out_res$diagnostics$n_unresolved, 2L)
  expect_identical(out_res$diagnostics$example_ids, NA_character_)

  # 13 groups including NA source verify group alignment beyond 9 groups and order
  src_vec <- c(NA_character_, NA_character_, sprintf("S%02d", seq_len(12L)))
  id_vec <- c("U2", "U1", paste0("X", seq_len(12L)))
  rows_many <- tibble::tibble(
    source = src_vec,
    source_native_unit_id = id_vec,
    year = rep(2000L, length(src_vec))
  )
  out_many <- whep::resolve_admin_units(rows_many, "ibge-uf", aliases = al_none)
  diag_m <- out_many$diagnostics
  expect_identical(nrow(diag_m), 13L)
  expect_identical(sum(diag_m$n_rows), nrow(rows_many))
  expect_identical(
    sum(diag_m$n_unresolved),
    sum(is.na(out_many$rows$level_polity_code))
  )
  expect_true(all(
    diag_m$n_unresolved >= 0L & diag_m$n_unresolved <= diag_m$n_rows
  ))
  # Group with n_unresolved = 2 (NA source) sorts first; S01..S12 follow in order
  expect_true(is.na(diag_m$source[[1L]]))
  expect_identical(diag_m$n_unresolved[[1L]], 2L)
  expect_identical(diag_m$example_ids[[1L]], "U1|U2")
  expect_identical(diag_m$source[-1L], sprintf("S%02d", seq_len(12L)))
  expect_identical(diag_m$example_ids[-1L], paste0("X", seq_len(12L)))

  # 0-row valid alias table leaves all rows unresolved cleanly
  empty_al <- al_none[0L, ]
  out_empty_al <- whep::resolve_admin_units(
    unit_rows(c("19", "27"), c(2000L, 2001L)),
    "usda-nass-fips",
    aliases = empty_al
  )
  expect_true(all(is.na(out_empty_al$rows$level_polity_code)))
  expect_identical(out_empty_al$diagnostics$n_unresolved, 2L)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      out_many$rows,
      c(
        "source",
        "source_native_unit_id",
        "year",
        "alias_source",
        "level_polity_code"
      )
    )
    pointblank::expect_col_exists(
      diag_m,
      c("source", "alias_source", "n_rows", "n_unresolved", "example_ids")
    )
    pointblank::expect_col_vals_gte(diag_m, "n_rows", 1L)
    pointblank::expect_col_vals_gte(diag_m, "n_unresolved", 0L)
  }
})

test_that("resolve_admin_units validates malformed inputs, dt aliases, and attr-only access", {
  rows <- unit_rows(c("19", "27"), c(2020L, 2020L))
  al <- alias_rows("19", "usda-nass-fips", "FIX-IA")

  # Non-data.frame x, invalid year_col, missing source
  expect_error(whep::resolve_admin_units(list(a = 1), "ibge-uf"), "data frame")
  expect_error(
    whep::resolve_admin_units(rows, "ibge-uf", year_col = 1L),
    "year_col"
  )
  expect_error(
    whep::resolve_admin_units(rows, "ibge-uf", year_col = c("year", "y")),
    "year_col"
  )
  expect_error(
    whep::resolve_admin_units(rows, "ibge-uf", year_col = NA_character_),
    "year_col"
  )
  expect_error(
    whep::resolve_admin_units(rows, "ibge-uf", year_col = "missing_yr"),
    "missing_yr"
  )
  expect_error(
    whep::resolve_admin_units(dplyr::select(rows, -"source"), "ibge-uf"),
    "source"
  )

  # Invalid code_system values (non-character, empty, NA, invalid element in vector)
  expect_error(whep::resolve_admin_units(rows, 1L), "code_system")
  expect_error(whep::resolve_admin_units(rows, character(0L)), "code_system")
  expect_error(whep::resolve_admin_units(rows, NA_character_), "code_system")
  expect_error(
    whep::resolve_admin_units(rows, c("ibge-uf", NA_character_)),
    "code_system"
  )
  expect_error(
    whep::resolve_admin_units(rows, c("ibge-uf", "unknown-slug")),
    "code_system"
  )

  # Per-row code_system with versioned entry lacking nuts_version aborts
  expect_error(
    whep::resolve_admin_units(
      dplyr::select(rows, -"nuts_version"),
      c("ibge-uf", "jrc-nuts")
    ),
    "nuts_version"
  )

  # Invalid aliases argument (non-data.frame and missing each schema column)
  expect_error(
    whep::resolve_admin_units(rows, "ibge-uf", aliases = list()),
    "data frame"
  )
  for (col in c(
    "source_label",
    "source",
    "year_start",
    "year_end",
    "polity_code"
  )) {
    expect_error(
      whep::resolve_admin_units(
        rows,
        "usda-nass-fips",
        aliases = dplyr::select(al, -dplyr::all_of(col))
      ),
      col
    )
  }

  # 0-row data.table input + data.table aliases without mutation or selfref leak
  dt_empty <- data.table::as.data.table(rows[0L, ])
  dt_al <- data.table::as.data.table(al)
  snap_al <- serialize(dt_al, NULL)
  out_e <- whep::resolve_admin_units(
    dt_empty,
    "usda-nass-fips",
    aliases = dt_al
  )
  expect_identical(nrow(out_e$rows), 0L)
  expect_identical(nrow(out_e$diagnostics), 0L)
  expect_null(attr(out_e$rows, ".internal.selfref"))
  expect_null(attr(out_e$diagnostics, ".internal.selfref"))
  expect_identical(serialize(dt_al, NULL), snap_al)

  # Attribute-only restricted provenance (no data_access column) on data.table
  dt_r <- data.table::as.data.table(rows)
  dt_r <- whep::whep_carry_access(
    dt_r,
    tibble::tibble(data_access = "restricted")
  )
  out_r <- whep::resolve_admin_units(dt_r, "usda-nass-fips", aliases = dt_al)
  expect_false("data_access" %in% names(out_r$rows))
  expect_s3_class(out_r$rows, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(out_r$rows), "restricted")
  expect_s3_class(out_r$diagnostics, "whep_restricted_tbl")
  expect_identical(whep::whep_data_access(out_r$diagnostics), "restricted")
})

test_that("ASP-1: blank or whitespace nuts_version yields NA slug and stays unresolved", {
  al_bare <- dplyr::bind_rows(
    alias_rows("FR21", "eurostat-nuts", "FIX-BARE-EU"),
    alias_rows("FR21", "jrc-nuts", "FIX-BARE-JRC"),
    alias_rows("FR21", "eurostat-nuts2013", "FIX-EU-2013")
  )
  x_blank <- tibble::tibble(
    source = "S",
    source_native_unit_id = c("FR21", "FR21", "FR21"),
    nuts_version = c("", "   ", "2013"),
    year = c(1995L, 1995L, 1995L)
  )

  # Scalar versioned code_system (.admin_alias_slug_fast)
  out_eu <- whep::resolve_admin_units(
    x_blank,
    "eurostat-nuts",
    aliases = al_bare
  )
  expect_identical(
    out_eu$rows$alias_source,
    c(NA_character_, NA_character_, "eurostat-nuts2013")
  )
  expect_identical(
    out_eu$rows$level_polity_code,
    c(NA_character_, NA_character_, "FIX-EU-2013")
  )

  # Per-row vector code_system (.admin_alias_slug)
  out_vec <- whep::resolve_admin_units(
    x_blank,
    c("eurostat-nuts", "jrc-nuts", "eurostat-nuts"),
    aliases = al_bare
  )
  expect_identical(
    out_vec$rows$alias_source,
    c(NA_character_, NA_character_, "eurostat-nuts2013")
  )
  expect_identical(
    out_vec$rows$level_polity_code,
    c(NA_character_, NA_character_, "FIX-EU-2013")
  )
})

test_that("ASP-2: non-finite, out-of-range, or fractional years abort cleanly", {
  al <- alias_rows("19", "usda-nass-fips", "FIX-BASE")
  bad_years <- list(Inf, -Inf, NaN, 1e12, -1e12, 2000.5)
  for (bad_y in bad_years) {
    x_bad <- tibble::tibble(
      source = "S",
      source_native_unit_id = "19",
      year = bad_y
    )
    expect_no_warning(
      expect_error(
        whep::resolve_admin_units(x_bad, "usda-nass-fips", aliases = al),
        "year"
      )
    )
  }

  # Genuine NA_integer_ and NA_real_ remain valid
  x_na <- tibble::tibble(
    source = "S",
    source_native_unit_id = c("19", "19"),
    year = c(NA_real_, 2000)
  )
  out_na <- whep::resolve_admin_units(x_na, "usda-nass-fips", aliases = al)
  expect_identical(out_na$rows$level_polity_code, c("FIX-BASE", "FIX-BASE"))
})

test_that("ASP-3: missing nuts_version stays unresolved even with unscoped aliases", {
  al_unscoped <- dplyr::bind_rows(
    alias_rows("FR21", NA_character_, "FIX-UNSCOPED-NA"),
    alias_rows("FR22", "", "FIX-UNSCOPED-EMPTY"),
    alias_rows("FR21", "eurostat-nuts2013", "FIX-SCOPED")
  )
  x_miss <- tibble::tibble(
    source = "S",
    source_native_unit_id = c("FR21", "FR22", "FR21"),
    nuts_version = c(NA_character_, NA_character_, "2013"),
    year = c(1995L, 1995L, 1995L)
  )
  out <- whep::resolve_admin_units(
    x_miss,
    "eurostat-nuts",
    aliases = al_unscoped
  )
  expect_identical(
    out$rows$alias_source,
    c(NA_character_, NA_character_, "eurostat-nuts2013")
  )
  expect_identical(
    out$rows$level_polity_code,
    c(NA_character_, NA_character_, "FIX-SCOPED")
  )
})

test_that("ASP-4: 0-row versioned input enforces nuts_version schema check", {
  x_zero_no_ver <- tibble::tibble(
    source = character(),
    source_native_unit_id = character(),
    year = integer()
  )
  for (sys in c("eurostat-nuts", "jrc-nuts")) {
    expect_error(
      whep::resolve_admin_units(x_zero_no_ver, sys),
      "nuts_version"
    )
  }

  # 0-row versioned input with nuts_version present succeeds cleanly
  x_zero_ok <- dplyr::mutate(x_zero_no_ver, nuts_version = character())
  out_ok <- whep::resolve_admin_units(x_zero_ok, "eurostat-nuts")
  expect_identical(nrow(out_ok$rows), 0L)
  expect_identical(nrow(out_ok$diagnostics), 0L)
})
