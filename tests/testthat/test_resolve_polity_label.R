# resolve_polity_label() is the label-keyed counterpart of add_polity_code().
# Before it existed there was no supported path in this package from a country
# LABEL to a polity, only from a numeric FAOSTAT area code, so every dataset that
# names its territories in words carried an identifier resolving to nothing
# (whep#389). These tests pin the resolution rules AND the measured coverage the
# primitive buys, because a resolver that quietly answers less than it should is
# indistinguishable from one that works.

test_that("FAO-style legacy codes resolve where plain lookups cannot", {
  # mueller_synthetic_n$iso3c is NOT ISO3 despite its name. Ten values are
  # FAO-style legacy codes with no match in polities$iso3_code, which is what
  # made 328 of its 5,043 rows unresolvable. The alias map published by
  # whep-polities carries all ten, so they must resolve here.
  legacy <- c(
    "BZE",
    "COS",
    "ELS",
    "GUA",
    "HAI",
    "HON",
    "ROM",
    "SRM",
    "TRI",
    "ZAR"
  )
  resolved <- resolve_polity_label(
    legacy,
    source = "mueller-synthetic-n",
    year = 2000L
  )

  expect_false(any(is.na(resolved)))
  # ZAR is Zaire, renamed 1997; the alias must land on the Congo polity rather
  # than on a ZAR prefix that no longer exists.
  expect_equal(resolved[legacy == "ZAR"], "COD-1960-2025")
  expect_equal(resolved[legacy == "ROM"], "ROU-1947-2025")
  expect_equal(resolved[legacy == "BZE"], "BLZ-1981-2025")

  # None of the ten is reachable through the polity ISO3 index, so the alias map
  # is doing the work and not the fallback below.
  iso3 <- stats::na.omit(whep::polities$iso3_code)
  expect_equal(intersect(legacy, iso3), character(0))
})

test_that("resolution is year-aware, so a label reaches the right period", {
  # "Cape Verde" in 1970 is the Portuguese colony and in 1990 the republic. A
  # label whose referent changes is precisely why the alias map is year-scoped;
  # a spelling-only fix would collapse both onto one polity.
  resolved <- resolve_polity_label(
    c("Cape Verde", "Cape Verde"),
    source = "lassaletta-grassland-share",
    year = c(1970L, 1990L)
  )
  expect_equal(resolved, c("CPV-1886-1975", "CPV-1975-2025"))
})

test_that("the six GBD country spellings resolve under ihme-gbd (#1306)", {
  # IHME GBD spells these six the UN way. They used to resolve only under
  # `faostat`; whep-polities#709 publishes them as `ihme-gbd` aliases for
  # 1990-2023, Moldova's 1990 as a back-cast onto the 1991 state.
  gbd <- tibble::tribble(
    ~label,                                  ~polity,
    "Democratic People's Republic of Korea", "PRK-1948-2025",
    "Lao People's Democratic Republic",      "LAO-1954-2025",
    "Republic of Moldova",                   "MDA-1991-2025",
    "Republic of Korea",                     "KOR-1948-2025",
    "Oman",                                  "OMN-1856-2025",
    "United Republic of Tanzania",           "TZA-1964-2025"
  )
  purrr::walk(c(1990L, 2020L, 2023L), function(year) {
    expect_equal(
      resolve_polity_label(gbd$label, source = "ihme-gbd", year = year),
      gbd$polity
    )
  })
})

test_that("a source-scoped alias never applies to another source", {
  # The IIA aliases for "burundi" route 1919-1921 to the Belgian occupation of
  # Ruanda-Urundi, because that is the entity IIA reported under the label;
  # FAOSTAT means the modern state. Reading the IIA rule while processing
  # FAOSTAT would misattribute the data.
  #
  # The 1922-1961 alias used to be the example here and no longer contradicts
  # anything: the 2026-08-25 whep-polities re-sync re-pointed it from
  # `RWB-1922-1962`, the joint territory, to `BDI-1922-1962`, "Burundi (within
  # Ruanda-Urundi)" -- a deliberate upstream refinement, and the same one it
  # made for `rwanda | mitchell` (`RWB-1922-1962` -> `RWA-1922-1962`). It is a
  # more precise answer, and it agrees with the name route, so it can no longer
  # show that the scoping does anything. `RWB-1919-1922` still can.
  expect_equal(
    resolve_polity_label("burundi", source = "iia", year = 1920L),
    "RWB-1919-1922"
  )
  # And the whep-polities d45990a3 re-sync (#1306) pointed it back at the joint
  # territory, so the 1930 IIA answer is the scoped one again.
  expect_equal(
    resolve_polity_label("burundi", source = "iia", year = 1930L),
    "RWB-1922-1962"
  )
  expect_equal(
    resolve_polity_label("burundi", source = "faostat", year = 2000L),
    "BDI-1962-2025"
  )
  # With no source given, only unscoped aliases apply. Every "burundi" alias is
  # source-scoped, so the name route gets its turn. It reaches BOTH BDI periods
  # -- `.norm_polity_label()` normalises "Burundi (within Ruanda-Urundi)" to
  # "burundi" as well -- and neither contains 1920, so there is no answer. THAT
  # IS THE POINT: had the IIA rule leaked across sources this would read
  # `RWB-1919-1922`. For 1930 the name route reaches `BDI-1922-1962` by year and
  # the IIA rule that speaks about 1930 now names the same family, so the
  # agreement check lets it through; before the re-sync that rule named RWB,
  # disagreed with the name, and sent the label back to NA.
  # With the IIA rule naming RWB again since d45990a3, 1930 is back to that
  # disagreement, and so to NA.
  expect_true(is.na(resolve_polity_label("burundi", year = 1920L)))
  expect_true(is.na(resolve_polity_label("burundi", year = 1930L)))
})

test_that("a missing year bound is unbounded on that side, not unscoped", {
  # One published alias is `italy | iia | (blank) | 1860 -> SAR-1800-1860`.
  # Requiring both bounds before honouring either made the 1860 bound do nothing,
  # so IIA data labelled "italy" resolved to Sardinia in the year 2000.
  expect_equal(
    resolve_polity_label("italy", source = "iia", year = 1850L),
    "SAR-1800-1860"
  )
  expect_equal(
    resolve_polity_label("italy", source = "iia", year = 2000L),
    "ITA-1947-2025"
  )
})

test_that("a year-scoped alias is silent outside its span, not contradicted", {
  # The only "natal" alias covers 1910-1957 and routes to South Africa, which is
  # right from Union onwards. In 1900 no rule speaks, so the name route may
  # answer the colony that actually held the territory.
  expect_equal(resolve_polity_label("natal", year = 1900L), "NAT-1895-1910")
})

test_that("ambiguous identifiers return NA instead of picking by row order", {
  # Malaysia in 1950 is a live non-nested ambiguity: `BNB-1881-1963` (North
  # Borneo), `BSW-1841-1963` (Sarawak), and `MASG-1946-1963` (Malaya &
  # Singapore) all carry ISO3 `MYS` and are territorially disjoint. Resolving
  # by row order would invent an answer; NA says the label needs an alias.
  expect_true(is.na(resolve_polity_label("MYS", year = 1950L)))
  expect_equal(resolve_polity_label("MYS", year = 1970L), "MYS-1965-2025")

  # Panama in 1970 used to be ambiguous before whep-polities@3c8f9007 declared
  # `CZN-1903-1979` (Panama Canal Zone) contained inside `PAN-1903-1979`. With
  # that edge shipped, `.drop_contained_candidates()` drops the contained Zone
  # and resolves `"PAN"` cleanly to Panama in both eras.
  expect_equal(resolve_polity_label("PAN", year = 1970L), "PAN-1903-1979")
  expect_equal(resolve_polity_label("PAN", year = 2000L), "PAN-1979-2025")

  # Montenegro USED to be this test's case, on `MNE-1913-1915` overlapping
  # `MNE-1913-1918` while both were draft upstream. That was a data defect, filed
  # as whep-polities#62, and upstream has retired `MNE-1913-1915`. So 1914 now has
  # one live answer, and the guard needed a case that is not a bug waiting to be
  # fixed -- hence Panama above.
  expect_equal(
    resolve_polity_label("Montenegro", year = 1914L),
    "MNE-1913-1918"
  )
  expect_equal(
    resolve_polity_label("Montenegro", year = 2010L),
    "MNE-2006-2025"
  )

  # "SDN" motivated the guard on the ISO3 route, and upstream has since answered
  # it properly rather than leaving it to be refused. When this was written the
  # only polity carrying that ISO3 started in 2011, so a pre-secession year had
  # no answer and NA was the honest one. `SUD-1956-2011` now carries `SDN` as its
  # ISO3 too, so a 2000 row resolves to the unified Sudan that actually existed
  # then -- which is the outcome #387 wanted, reached upstream instead of here.
  expect_equal(resolve_polity_label("SDN", year = 2000L), "SUD-1956-2011")
  expect_equal(resolve_polity_label("SDN", year = 2015L), "SDN-2011-2025")
})

test_that("a label naming a deliberately unmapped area is refused", {
  # FAOSTAT area 351 "China" is the aggregate of mainland (41), Hong Kong (96),
  # Macao (128) and Taiwan (214), each reporting separately, and the crosswalk
  # leaves it unmapped for that reason. The name route would resolve it anyway,
  # because normalisation drops parenthesised qualifiers and so folds
  # CHN-1950-2025 "China (PRC)" onto "china" -- which double-counts the aggregate
  # against its four components.
  expect_true(is.na(resolve_polity_label("China", year = 2000L)))
  expect_true(is.na(resolve_polity_label("China", source = "faostat", 2000L)))

  # The alias route is untouched: a curator who states what a given source means
  # by "China" still wins, and that is where the decision belongs.
  expect_equal(
    resolve_polity_label("China", source = "trade-sources", year = 1900L),
    "CHN-1895-1913"
  )
})

test_that("an aggregate label stays NA after its territory stopped existing", {
  # Sources keep reporting dissolved aggregates for decades. lassaletta's "FSU"
  # runs to 2009 though nothing has held that territory since 1991. Routing the
  # later years to a successor would fabricate coverage; NA is a real answer.
  expect_equal(
    resolve_polity_label("FSU", source = "lassaletta-grassland-share", 1980L),
    "F228-1945-1991"
  )
  expect_true(is.na(
    resolve_polity_label("FSU", source = "lassaletta-grassland-share", 2000L)
  ))
})

test_that("resolve_polity_label recovers the coverage whep#389 measured", {
  # These are the row counts that make the primitive worth having, measured on
  # the datasets the issue named. They are asserted as lower bounds so a polity
  # refresh that resolves MORE labels does not fail the test, while a regression
  # that resolves fewer does.
  #
  # mueller_synthetic_n$iso3c: 328 rows carried a legacy code matching no polity,
  # and the other 4,715 carried an ISO3 the package had no label route for at all.
  # All 5,043 now resolve.
  #
  # This bound has moved twice and the history is worth keeping, because both
  # moves were the guard working rather than the resolver regressing. It was 4,999
  # when written. The #530 re-sync then dropped it to 4,809, because a corrected
  # polity period and the row it superseded both stayed in the published `polities`
  # table and both covered 2000, so the ambiguity guard refused to choose --
  # `CAN-1948-2025` beside `CAN-1949-2025`, and the same shape for BRA, ARG, AGO,
  # GRC and IRQ. That exposed a real defect: the inference routes were reading
  # every row of `polities`, including retired and superseded ones, where the
  # crosswalk build has always filtered them. With that fixed, every one of the
  # 234 rows resolves, because each had exactly one LIVE candidate all along.
  #
  # Asserted as a lower bound, so a future vintage that resolves more still passes.
  mueller <- resolve_polity_label(
    whep::mueller_synthetic_n$iso3c,
    source = "mueller-synthetic-n",
    year = 2000L
  )
  expect_gte(sum(!is.na(mueller)), 5043)

  # lassaletta_grassland_share$Country was matched by exact string against
  # regions$area_name, which covered 6,370 of 6,909 rows (92.2%). Resolution
  # reaches 6,781 (98.1%), recovering Ethiopia PDR, Occupied Palestinian
  # Territory, Swaziland and the other name variants. The 128 rows still NA are
  # dissolved aggregates reported past their end (Belgium-Luxemburg,
  # Czechoslovakia, Ethiopia PDR, FSU, Yugoslav SFR) plus South Sudan reported
  # before 2011, all of which are honestly unresolvable.
  lassaletta <- resolve_polity_label(
    whep::lassaletta_grassland_share$Country,
    source = "lassaletta-grassland-share",
    year = as.integer(whep::lassaletta_grassland_share$year)
  )
  expect_gte(sum(!is.na(lassaletta)), 6781)

  # crops_manure_n's "RoW" rows (172 of 31,648) were dropped unconditionally.
  # Upstream answers the routing question with a curated alias, so they resolve
  # to the Rest of World polity rather than needing a policy call here.
  #
  # THE BUCKET'S OWN CODE MOVED, 2023 -> 2025. Rest of World is a statistical
  # reporting bucket, not a historical state, and it stopped three years before
  # FAOSTAT stopped reporting it -- so whep-polities extended all seven buckets
  # (RLAM, RAFR, RASI, REUR, RNAM, ROCE, ROW) to 2025 and retired the old codes.
  # `ROW-1850-2023` is `wiki_status: retired` upstream, so the value asserted here
  # is the live successor, not a renamed alias of the same row.
  expect_equal(
    resolve_polity_label("RoW", source = "crops-manure-n", year = 2000L),
    "ROW-1850-2025"
  )

  # human_n_reference is FIXED ON MAIN and no longer needs this route at all.
  # This asserted that resolving its `area_code` rescued all 10 rows, because that
  # column held the string "ESP" in a slot that means the numeric FAOSTAT area
  # everywhere else in the package, so a consumer joining on it got zero rows. The
  # dataset now ships `area_code = 203` and carries `polity_code` directly, so the
  # defect is gone at source and a label lookup on a numeric code correctly
  # resolves nothing. Pinned in its fixed shape so the regression would be caught.
  expect_type(whep::human_n_reference$area_code, "integer")
  expect_equal(unique(whep::human_n_reference$area_code), 203L)
  expect_equal(unique(whep::human_n_reference$polity_code), "ESP-1800-2025")
})

test_that("source and year must be scalar or the same length as label", {
  expect_error(
    resolve_polity_label(c("Spain", "France"), year = c(1961L, 1962L, 1963L)),
    "same length"
  )
})

test_that("expand_trade_sources attaches the reporter's polity for each year", {
  # expand_trade_sources() output was the last area-naming table in the package
  # with no polity column at all: trade_sources.csv's Reporter holds bare country
  # names and nothing resolved them. Its rows are already one-year-per-row, so
  # the reporter and the Year settle the polity with no interpolation.
  trade_sources <- readr::read_csv(
    system.file("extdata", "trade_sources.csv", package = "whep"),
    show_col_types = FALSE
  )
  expanded <- trade_sources |>
    expand_trade_sources() |>
    dplyr::ungroup()

  expect_true("reporting_polity_code" %in% names(expanded))
  # All 1,133 expanded rows resolve. China is the one that could not have gone
  # through an area code: FAOSTAT 351 is the unmapped aggregate, so the aliases
  # target the CHN chain directly.
  expect_equal(sum(is.na(expanded$reporting_polity_code)), 0L)
  expect_equal(
    unique(expanded$reporting_polity_code[
      expanded$Reporter == "China" & expanded$Year == 1900
    ]),
    "CHN-1895-1913"
  )
  # The reporter spelled with a trailing "(the)" differs from the canonical area
  # name by nothing else, which is exactly what the alias table is for.
  expect_equal(
    unique(expanded$reporting_polity_code[
      startsWith(expanded$Reporter, "United Kingdom") & expanded$Year == 1950
    ]),
    "GBR-1921-2025"
  )
})

test_that("expand_trade_sources still works without a Reporter column", {
  # The exported example in expand_trade_sources() has no Reporter and no real
  # years, so a missing reporter must yield NA rather than an error.
  toy <- tibble::tibble(
    Name = c("a", "b", "c"),
    Trade = c("t1", "t2", "t3"),
    Info_Format = c("year", "partial_series", "year"),
    Timeline_Start = c(1, 1, 2),
    Timeline_End = c(3, 4, 5),
    Timeline_Freq = c(1, 1, 2),
    `Imp/Exp` = "Imp",
    SACO_link = NA,
  )
  expanded <- expand_trade_sources(toy)

  expect_equal(nrow(expanded), 9L)
  expect_true(all(is.na(expanded$reporting_polity_code)))
})

test_that("the published alias map keeps the contract this package reads", {
  # data-raw/table_mappings.R declares an exhaustive col_types list, so an
  # upstream column that is not named there is a column the build cannot see.
  # This pins the shape rather than the content: the map is authored upstream and
  # its rows change, but a renamed or dropped column would silently disable
  # resolution instead of failing.
  aliases <- whep::polity_label_aliases

  expect_equal(
    names(aliases),
    c(
      "source_label",
      "source",
      "year_start",
      "year_end",
      "polity_code",
      "common_name",
      "confidence",
      "observed_rows",
      "disposition",
      # The indicator scope from whep-polities 703. The mapping builder
      # declares it and fills it with NA for an older map, so every rebuild
      # carries it; the snapshot this test was written against was older.
      "indicator"
    )
  )
  # whep-polities #667's vocabulary: observed (empty) or a reconstruction.
  expect_true(all(
    is.na(aliases$disposition) | aliases$disposition == "back_cast"
  ))
  expect_false(any(is.na(aliases$source_label)))
  expect_false(any(is.na(aliases$polity_code)))
  # Every alias must name a real WHEP polity code, prefix included.
  expect_true(all(grepl("^[A-Z0-9-]+-[0-9]{4}-[0-9]{4}$", aliases$polity_code)))

  # #768: the roxygen states as an INVARIANT, not as a snapshot count, that
  # every code this function can return is one `get_polity_geometries()` can
  # return a row for. `data-raw/table_mappings.R` aborts the build when an alias
  # names a polity the shipped table lacks, because both artifacts come from one
  # upstream revision; this is that guard read from the shipped data, so the
  # documented claim cannot quietly stop being true.
  expect_equal(
    setdiff(aliases$polity_code, whep::polities$polity_code),
    character(0)
  )
})

test_that("a still-open period covers the open-period sentinel year", {
  # #712: the year filter read `end_year` STRICTLY exclusively, so every polity
  # whose interval ends at the open-period sentinel stopped covering its own
  # terminal year and the label route answered NA for essentially every country
  # that exists -- 1 of the 204 `gleam_geographic_hierarchy` ISO3 codes resolved
  # at 2025 against 204 at 2024 -- while `add_polity_code()`, which goes through
  # `.polity_join_end_year()`, resolved them normally. The convention is
  # exclusive at a succession, INCLUSIVE AT AN OPEN END (#577).
  #
  # The sentinel is read from the snapshot rather than written down: it has moved
  # twice in this epic (#530, #551), and a literal would stop testing anything.
  sentinel <- max(whep::polities$end_year, na.rm = TRUE)
  expect_equal(
    resolve_polity_label("ESP", year = sentinel),
    paste0("ESP-1800-", sentinel)
  )
  expect_equal(
    resolve_polity_label("Netherlands", year = sentinel),
    paste0("NLD-1830-", sentinel)
  )

  # The coverage claim itself, as an invariant rather than a hand-picked row: the
  # sentinel year must resolve as many present-day countries as the year before
  # it. Nothing succeeds those polities, so no country can drop out.
  iso3 <- unique(whep::gleam_geographic_hierarchy$iso3)
  expect_equal(
    sum(!is.na(resolve_polity_label(iso3, year = sentinel))),
    sum(!is.na(resolve_polity_label(iso3, year = sentinel - 1L)))
  )

  # Past the sentinel there is nothing to cover: the widening adds ONE year, it
  # does not make an open period unbounded.
  expect_true(is.na(resolve_polity_label("ESP", year = sentinel + 1L)))
})

test_that("a period nothing succeeds covers its own last year", {
  # The same rule away from the sentinel, and the example is read off the
  # snapshot rather than named, because the last one stopped being an example.
  # `ANT-1961-2010` was it: the Netherlands Antilles, dissolved in 2010 with no
  # successor recorded. The 2026-08-25 whep-polities re-sync published its three
  # successors, so it is succeeded now, the widening correctly stops applying to
  # it, and `resolve_polity_label("ANT", 2010)` is `NA` -- a right answer to a
  # question this test was no longer asking. Openness is what the rule turns on,
  # so the periods it applies to are derived from `successor` itself.
  sentinel <- max(whep::polities$end_year, na.rm = TRUE)
  unsucceeded <- intersect(
    whep:::.open_polity_codes(),
    whep::polities$polity_code[whep::polities$end_year < sentinel]
  )
  expect_gt(length(unsucceeded), 0L)

  # `AOI-1936-1941` is Italian East Africa, dissolved in 1941, and upstream
  # records no successor for it. If THIS assertion is what fails, upstream gave
  # it one: pick another code out of `unsucceeded` whose ISO3 names it alone,
  # rather than deleting the two below.
  expect_true("AOI-1936-1941" %in% unsucceeded)
  expect_equal(resolve_polity_label("AOI", year = 1941L), "AOI-1936-1941")
  expect_true(is.na(resolve_polity_label("AOI", year = 1942L)))
})

test_that("a succession year still resolves to exactly one polity", {
  # THE FAILURE MODE THE WIDENING MUST NOT INTRODUCE (#720): widen every open
  # period unconditionally and a boundary year gets two candidates, because a
  # terminated aggregate records no successor and is therefore "open" by the
  # successor test. Measured on the shipped snapshot, three collide --
  # `EGYSUD-1934-1956` beside `EGY-1925-1967` at 1956, `CODRU-1922-1960` beside
  # `COD-1960-2025` at 1960, `MASG-1946-1963` beside `MYS-1963-1965` at 1963 --
  # and the ambiguity guard would answer NA for a year that used to resolve.
  # `.polity_year_candidates()` consults the widened bound only when nothing
  # claims the year outright, so declared containment keeps winning.
  expect_equal(resolve_polity_label("EGY", year = 1956L), "EGY-1925-1967")
  expect_equal(resolve_polity_label("COD", year = 1960L), "COD-1960-2025")
  expect_equal(resolve_polity_label("MYS", year = 1963L), "MYS-1963-1965")

  # And the plain succession boundaries: the year belongs to the SUCCESSOR, which
  # is the half of the convention the exclusive reading buys.
  expect_equal(resolve_polity_label("SDN", year = 2011L), "SDN-2011-2025")
  expect_equal(resolve_polity_label("PAN", year = 1979L), "PAN-1979-2025")
  expect_equal(resolve_polity_label("EGY", year = 1967L), "EGY-1967-1979")
  expect_equal(resolve_polity_label("MYS", year = 1965L), "MYS-1965-2025")
})


# ---- Members never claim their container's identity (whep#1000) -------------

testthat::test_that("an ISO3 shared by a state and its provinces resolves to the state", {
  # After the 2026-09 re-sync every Japanese prefecture carries iso3_code
  # `JPN` beside the national periods; the containment edge makes them step
  # aside. Ryukyu 1937-1945 sits inside the Japanese Empire the same way.
  testthat::expect_equal(
    whep::resolve_polity_label("JPN", year = 2010L),
    "JPN-1952-2025"
  )
  testthat::expect_equal(
    whep::resolve_polity_label("JPN", year = 1940L),
    "JPN-1895-1945"
  )
  testthat::expect_equal(
    whep::resolve_polity_label("JPN", year = 1880L),
    "JPN-1800-1895"
  )
})

testthat::test_that(".drop_contained_candidates() only drops members of a present container", {
  cand <- data.frame(
    polity_code = c("JPN-1952-2025", "JPN-23-1871-2025"),
    stringsAsFactors = FALSE
  )
  out <- whep:::.drop_contained_candidates(cand, 2010L)
  testthat::expect_equal(out$polity_code, "JPN-1952-2025")
  # The container absent: the member keeps its claim.
  alone <- data.frame(
    polity_code = "JPN-23-1871-2025",
    stringsAsFactors = FALSE
  )
  testthat::expect_equal(
    whep:::.drop_contained_candidates(alone, 2010L)$polity_code,
    "JPN-23-1871-2025"
  )
  # Outside the edge's years the member is not contained by that container.
  out_early <- whep:::.drop_contained_candidates(cand, 1900L)
  testthat::expect_equal(sort(out_early$polity_code), sort(cand$polity_code))
})

testthat::test_that(".drop_contained_candidates() walks multi-hop containment transitively", {
  # FRA-67/68 -> FRA-ALS-1919-2025 (iso3 NA) -> FRA-1919-2025: without
  # transitive traversal, FRA-67 and FRA-68 survive beside FRA-1919-2025 when
  # the intermediate union is absent from `cand`.
  fra_cand <- tibble::tibble(
    polity_code = c(
      "FRA-1919-2025",
      "FRA-67-1919-2025",
      "FRA-68-1919-2025"
    )
  )
  testthat::expect_equal(
    whep:::.drop_contained_candidates(fra_cand, 2000L)$polity_code,
    "FRA-1919-2025"
  )
  testthat::expect_equal(
    whep::resolve_polity_label("FRA", year = 2000L),
    "FRA-1919-2025"
  )

  # Chile 2-hop union: CHL-BI-1976-2025 -> CHL-BINB-1976-2025 -> CHL-1902-2025.
  chl_cand <- tibble::tibble(
    polity_code = c("CHL-1902-2025", "CHL-BI-1976-2025")
  )
  testthat::expect_equal(
    whep:::.drop_contained_candidates(chl_cand, 2000L)$polity_code,
    "CHL-1902-2025"
  )
  testthat::expect_equal(
    whep::resolve_polity_label("CHL", year = 2000L),
    "CHL-1902-2025"
  )

  # Libya 2-hop union: CYR-1951-1963 -> LBY-CT-1934-1963 -> LBY-1951-2025.
  lby_cand <- tibble::tibble(
    polity_code = c("LBY-1951-2025", "CYR-1951-1963")
  )
  testthat::expect_equal(
    whep:::.drop_contained_candidates(lby_cand, 1955L)$polity_code,
    "LBY-1951-2025"
  )
  # Outside the 2-hop edge interval (1970 > 1963), neither is dropped.
  lby_late <- whep:::.drop_contained_candidates(lby_cand, 1970L)
  testthat::expect_equal(
    sort(lby_late$polity_code),
    sort(lby_cand$polity_code)
  )
})

testthat::test_that("vectorized label normalisation and resolution match scalar calls", {
  raw_vec <- rep(
    c("The Netherlands", "Côte d'Ivoire", "Réunion", "ZAR", "Cape Verde", NA),
    times = 12L
  )
  testthat::expect_identical(
    whep:::.norm_polity_label(raw_vec),
    vapply(raw_vec, whep:::.norm_polity_label, character(1L), USE.NAMES = FALSE)
  )
  testthat::expect_identical(
    whep:::.norm_polity_name(raw_vec),
    vapply(raw_vec, whep:::.norm_polity_name, character(1L), USE.NAMES = FALSE)
  )

  labels <- c(
    "Cape Verde",
    "Cape Verde",
    "ZAR",
    "Netherlands",
    "PAN",
    "PAN",
    "CHL"
  )
  srcs <- c(
    "lassaletta-grassland-share",
    "lassaletta-grassland-share",
    "mueller-synthetic-n",
    NA_character_,
    NA_character_,
    NA_character_,
    NA_character_
  )
  yrs <- c(1970L, 1990L, 2000L, 2000L, 1970L, 2000L, 2000L)
  rep_idx <- rep(seq_along(labels), times = 10L)
  vec_out <- whep::resolve_polity_label(
    labels[rep_idx],
    source = srcs[rep_idx],
    year = yrs[rep_idx]
  )
  scalar_out <- vapply(
    seq_along(labels),
    function(i) {
      whep::resolve_polity_label(
        labels[i],
        source = if (is.na(srcs[i])) NULL else srcs[i],
        year = yrs[i]
      )
    },
    character(1L)
  )
  testthat::expect_identical(vec_out, scalar_out[rep_idx])
})
