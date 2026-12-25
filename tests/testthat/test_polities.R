test_that("add_polity_code maps area codes by year", {
  mapped <- tibble::tibble(
    area_code = c(2L, 4L, 51L, 228L, 248L, 15L, 901L, 999L),
    year = c(1961L, 1850L, 1961L, 1970L, 1980L, 1961L, 2020L, 2020L)
  ) |>
    add_polity_code()

  expect_equal(mapped$polity_code[1], "AFG-1919-2025")
  # area 4 (Algeria) year 1850 is pre-anchor back-cast data -> floored to the
  # 1961 anchor territory (French Algeria), not the 1831-1886 historical period.
  expect_equal(mapped$polity_code[2], "DZA-1919-1962")
  expect_equal(mapped$polity_code[3], "F51-1947-1993")
  expect_equal(mapped$polity_code[4], "F228-1945-1991")
  # `F248-1920-1991` is RETIRED upstream, superseded by `F248-1920-1947` and
  # `F248-1947-1991`, so it must never be what an area resolves to. The published
  # upstream map names `F248-1947-1991` for area 248 over 1961-1990.
  expect_equal(mapped$polity_code[5], "F248-1947-1991")
  # And NOT `BLX-1921-1999`, which prefix `BLX` also reached: the map names
  # `BLX-1850-1999` for area 15 over 1961-1999. Upstream has since retired
  # `BLX-1921-1999` outright (whep-polities#117), so the dead-polity filter now
  # removes it as well -- two independent reasons for the same answer.
  expect_equal(mapped$polity_code[6], "BLX-1850-1999")
  # The regional "Other" buckets and Rest of World were extended to 2025
  # upstream (whep-polities#127) because they used to stop before FAOSTAT did.
  expect_equal(mapped$polity_code[7], "RAFR-1850-2025")
  expect_equal(mapped$polity_code[8], "ROW-1850-2025")
})

test_that("add_polity_code extends out-of-period rows to their nearest period", {
  # The aggregate years are DERIVED from the crosswalk rather than written in, so
  # this test says "one year past whatever period this vintage declares" instead
  # of naming a literal. Areas 15, 151 and 904 all had their bucket end year moved
  # by an upstream re-sync while this branch was open (#530 extends RLAM-1850-2013
  # to RLAM-1850-2025), and a hardcoded year silently starts asking the opposite
  # question when that happens -- 2021 is outside the old bucket and inside the
  # new one.
  aggregate_areas <- c(15L, 151L, 904L)
  cw <- as.data.frame(whep::polity_area_crosswalk)
  past_period_end <- vapply(
    aggregate_areas,
    function(area) max(cw$polity_end_year[which(cw$area_code == area)]) + 1L,
    integer(1L)
  )

  mapped <- tibble::tibble(
    area_code = c(2L, aggregate_areas),
    # main's version of this hunk hardcoded `2026`, with a comment saying "this
    # year has to track the bucket's end". Deriving it does exactly that, so the
    # derived form is kept and the literal dropped -- same intent, one fewer thing
    # to remember on the next re-sync.
    year = c(1790L, past_period_end)
  ) |>
    # disable the back-cast anchor floor here to exercise the raw out-of-range
    # behaviour: rows whose year no period covers fall back to their nearest
    # period.
    add_polity_code(backcast_anchor = -Inf)

  # Area 2 Afghanistan is a national polity, so it extends to its nearest
  # upstream reporting-era period (no prefix-inferred pre-1961 period exists).
  expect_equal(mapped$polity_code[1], "AFG-1919-2025")

  # The other three are AGGREGATE reporting buckets -- 15 Belgium-Luxembourg,
  # 151 Netherlands Antilles and 904 Latin America Other are all typed
  # `aggregate` -- and aggregates are deliberately NOT extended past their period,
  # so these rows have no polity. See the test below for why that is the right
  # answer rather than a gap to paper over.
  expect_true(all(is.na(mapped$polity_code[2:4])))
})

test_that("aggregate area 904 loses post-2013 years, and upstream owns that", {
  # This test asserted the opposite until the branch was brought up to date with
  # main: that 904 should be EXTENDED to `RLAM-1850-2013` for 2014-2023 so its
  # FABIO data stopped being dropped. The symptom is real -- area 904 "Latin
  # America Other" carries only `RLAM-1850-2013` in the polities vintage this
  # package embeds, so every post-2013 row resolves to NA -- but the fix does not
  # belong here, on two counts that are both measured rather than argued.
  #
  # 1. It is an upstream data defect and upstream has already fixed it. All seven
  #    reporting buckets now run to 2025: `RLAM-1850-2013` -> `RLAM-1850-2025`,
  #    and `RAFR`/`RASI`/`REUR`/`RNAM`/`ROCE-1850-2021` and `ROW-1850-2023`
  #    likewise. The embedded vintage still has the short spans, which is what
  #    makes this visible; the re-sync tracked in #530 removes the cause. Under
  #    the epic's rule (#458) a territorial validity span is upstream's fact.
  #
  # 2. The downstream workaround was not safely asymmetric. Extending on nearest
  #    distance back-fills years BEFORE an aggregate's start exactly as readily as
  #    after its end, booking an 1830 Guadeloupe figure to `ROW-1850-2023` -- a
  #    bucket that did not exist. That is 64 rows / 1,722,000 t of the historical
  #    trade feed, and `test_build_cbs.R` pins dropping them as deliberate.
  #
  # So this asserts the RULE rather than the vintage: inside the bucket's declared
  # period area 904 resolves to it, and one year past the end it resolves to
  # nothing. Both years are read off the crosswalk, so #530 extending
  # `RLAM-1850-2013` to `RLAM-1850-2025` moves which calendar years are tested
  # without changing what is being tested -- and after it lands the years that
  # used to be NA resolve through the ordinary period join, which is the point.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  rlam <- cw[which(cw$area_code == 904L), ]
  bucket_end <- max(rlam$polity_end_year)
  bucket_code <- rlam$polity_code[which.max(rlam$polity_end_year)]

  mapped <- tibble::tibble(
    area_code = 904L,
    year = c(bucket_end - 1L, bucket_end + 1L)
  ) |>
    add_polity_code()

  expect_equal(mapped$polity_code[1], bucket_code)
  expect_true(is.na(mapped$polity_code[2]))
})

test_that("add_polity_code reports nearest-period stand-ins as out_of_span", {
  # When no mapped period covers a row's year the row is not dropped: it falls
  # back to the nearest period of the same area. That stand-in attributes the
  # figure to a polity which did not exist in that year, and it used to inherit
  # the crosswalk's own "matched"/"manual" status, so the misattribution was
  # invisible rather than merely uncertain -- the failure mode reported in #387.
  #
  # The stand-ins run in BOTH directions and both are exercised here. Two cases
  # that used to be listed here are gone, because they were prefix-inference
  # artefacts rather than coverage gaps and the upstream FAOSTAT map resolves
  # them: area 206 "Sudan (former)" for 1961-2011 now reaches `SUD-1956-2011`
  # instead of standing in on post-secession `SDN-2011-2025`, and area 181 for
  # 1961-1963 now reaches `SRH-1953-1964` instead of standing in on
  # `ZWE-1964-1980`. Both are asserted as genuine hits below.
  mapped <- tibble::tibble(
    area_code = c(52L, 51L, 2L, 206L, 181L),
    year = c(1970L, 2000L, 1961L, 1970L, 1962L)
  ) |>
    add_polity_code()

  # Backward: FAOSTAT reports area 52 only from 1992, so the map's earliest span
  # for it starts there and a 1970 row can only be a stand-in.
  expect_equal(mapped$polity_code[1], "AZE-1991-2025")
  expect_equal(mapped$mapping_status[1], "out_of_span")
  # Forward: a manually mapped dissolved-state area outliving its own polity.
  expect_equal(mapped$polity_code[2], "F51-1947-1993")
  expect_equal(mapped$mapping_status[2], "out_of_span")
  # A genuine period hit keeps the status the crosswalk assigned it.
  expect_equal(mapped$polity_code[3], "AFG-1919-2025")
  expect_equal(mapped$mapping_status[3], "matched")
  # The two former stand-ins, now real period hits.
  expect_equal(mapped$polity_code[4], "SUD-1956-2011")
  expect_equal(mapped$mapping_status[4], "manual")
  expect_equal(mapped$polity_code[5], "SRH-1953-1964")
  expect_equal(mapped$mapping_status[5], "matched")

  # The flag must be exactly the out-of-span set: no stand-in unflagged, and no
  # real period hit falsely flagged. Asserted as an invariant rather than as a
  # stand-in count, because the count moves whenever the polities snapshot or the
  # upstream map is refreshed while the invariant must not. Restricted to 1961
  # onwards so the back-cast anchor floor is inert and the row's own year is the
  # year that was resolved; pre-anchor rows are deliberately matched to the anchor
  # territory, where the row year lying outside the period is correct, not a
  # stand-in.
  #
  # `polity_end_year` is EXCLUSIVE, so a period covers
  # `polity_start_year:(polity_end_year - 1)` and a row AT `polity_end_year` is
  # already a stand-in -- unless the upstream map declares that reported year
  # for the pair, which is the one thing allowed to reach past the territorial
  # span (#550).
  crosswalk <- whep::polity_area_crosswalk
  grid <- expand.grid(
    area_code = sort(unique(stats::na.omit(crosswalk$area_code))),
    year = 1961:2023
  )
  resolved <- add_polity_code(grid, "area_code", "year") |>
    dplyr::left_join(
      crosswalk |>
        dplyr::distinct(
          area_code = .data$area_code,
          polity_code = .data$polity_code,
          map_year_end = .data$map_year_end
        ),
      by = c("area_code", "polity_code")
    )
  # An OPEN period covers its own `polity_end_year`, which is the third arm of
  # `.polity_join_end_year()` and the one this model used to omit. It had no
  # effect while every area it applies to was folded into Rest of World;
  # promoting them (whep#717) exposed it on FAOSTAT area 187 Saint Helena, whose
  # `SHN-1834-1967` upstream records no successor for, so the resolver reads
  # 1967 as a period hit while a strictly exclusive end would call it a stand-in.
  # Read from `.open_polity_codes()` rather than re-derived, because openness is
  # upstream's `successor`/`predecessor` record and a second reading of it here
  # would be a second authority, not a check.
  covered_to <- pmax(
    resolved$polity_end_year -
      1L +
      (resolved$polity_code %in%
        whep:::.open_polity_codes()),
    dplyr::coalesce(resolved$map_year_end, -Inf)
  )
  stand_in <- !is.na(resolved$polity_code) &
    ((!is.na(resolved$polity_start_year) &
      resolved$year < resolved$polity_start_year) |
      (!is.na(resolved$polity_end_year) & resolved$year > covered_to))
  flagged <- !is.na(resolved$mapping_status) &
    resolved$mapping_status == "out_of_span"

  expect_gt(sum(stand_in), 0L)
  expect_equal(which(flagged), which(stand_in))
})

test_that("a period does not answer for its exclusive end year", {
  # `polity_end_year` is exclusive everywhere else in the package -- the
  # crosswalk build, `.area_year_polity_conflicts()`, `resolve_polity_label()`
  # -- but the resolver used to join on `>= year`, so a period answered for one
  # year past its end and the row still read "matched"/"manual" (#550). Three
  # FAOSTAT areas landed that way in a state that had already dissolved.
  #
  # Serbia and Montenegro (186) left this list with the whep-polities d45990a3
  # re-sync (#1306): from 1999 it maps to `SCG-XK-1999-2006`, which upstream
  # publishes with no successor, so it reads as open and covers its end year.
  # FAOSTAT reports nothing under 186 after 2005, so no value rests on it.
  dissolved <- tibble::tibble(
    area_code = c(51L, 248L),
    year = c(1993L, 1992L)
  ) |>
    add_polity_code()

  expect_equal(dissolved$year, dissolved$polity_end_year)
  expect_equal(
    dissolved$mapping_status,
    rep("out_of_span", 2L)
  )

  # The successor owns the hand-over year: 1993 is Czechia's and Slovakia's,
  # not Czechoslovakia's.
  successors <- tibble::tibble(
    area_code = c(167L, 199L),
    year = 1993L
  ) |>
    add_polity_code()
  expect_equal(
    successors$polity_code,
    c("CZE-1993-2025", "SVK-1993-2025")
  )
  expect_equal(successors$mapping_status, c("matched", "matched"))
})

test_that("a reported year past a polity's end is kept, not dropped", {
  # The upstream map is the authority on which years an area REPORTS under a
  # period, and its `map_year_end` is inclusive. Four areas report a final year
  # equal to their polity's exclusive `polity_end_year`, so the exclusive join
  # alone would have cost them that year -- two of them (15, 151) to `NA`,
  # because the nearest-period fallback deliberately skips aggregates.
  reported <- tibble::tibble(
    area_code = c(15L, 151L, 206L, 228L),
    year = c(1999L, 2010L, 2011L, 1991L)
  ) |>
    add_polity_code()

  expect_equal(reported$year, reported$polity_end_year)
  expect_equal(
    reported$polity_code,
    c("BLX-1850-1999", "ANT-1961-2010", "SUD-1956-2011", "F228-1945-1991")
  )
  expect_false(any(reported$mapping_status == "out_of_span"))
})

test_that(".polity_join_end_year widens only to a later reported year", {
  # NA `polity_end_year` is an open period; NA `map_year_end` is a row the
  # upstream map does not cover, which must not drag the bound down.
  expect_equal(
    whep:::.polity_join_end_year(
      c(1993L, 1999L, 2025L, NA, 1993L),
      c(1992L, 1999L, 2023L, 2000L, NA),
      is_open = FALSE
    ),
    c(1993, 2000, 2025, Inf, 1993)
  )
})

test_that(".polity_join_start_year narrows only to a later declared year", {
  # The mirror of the end bound, and deliberately NOT symmetric with it: the end
  # bound WIDENS to a reported year past the territorial span, while this one
  # NARROWS to a year the row itself declares. `NA` is the normal case -- an
  # area row is bounded by the polity's own start -- and an `applies_from_year`
  # earlier than the polity's start can never move the bound.
  expect_equal(
    whep:::.polity_join_start_year(
      c(1956L, 2011L, 2011L, NA, 2011L),
      c(NA, 2012L, NA, 1900L, 1990L)
    ),
    c(1956, 2012, 2011, 1900, 2011)
  )
})

test_that("a still-open period covers its terminal year, a succeeded one does not", {
  # EXCLUSIVE AT A SUCCESSION, INCLUSIVE AT THE OPEN END.
  #
  # A strictly exclusive reading deletes the current year: all 227 live polities
  # that end at 2025 stop covering 2025, so every present-day row degrades from
  # `matched` to `out_of_span` and is resolved by the nearest-period fallback
  # instead of by a real period. A succeeded period must still yield its terminal
  # year to its successor, which is the whole point of the exclusive bound.
  expect_equal(
    whep:::.polity_join_end_year(2025L, NA_integer_, is_open = TRUE),
    2026
  )
  expect_equal(
    whep:::.polity_join_end_year(1993L, NA_integer_, is_open = FALSE),
    1993
  )

  # Openness is ABSENCE OF A SUCCESSOR, not `end_year == max(end_year)`. The year
  # test breaks for any polity whose last interval ends at the maximum and has a
  # successor, and the maximum moves with every upstream re-sync. Measured on the
  # shipped snapshot: no live polity ending at 2025 carries a successor, so the
  # two agree today -- this pins the reason they will keep agreeing.
  p <- as.data.frame(whep::polities)
  live <- is.na(p$wiki_status) | !p$wiki_status %in% c("retired", "superseded")
  ends_at_max <- live &
    !is.na(p$end_year) &
    p$end_year == max(p$end_year, na.rm = TRUE)
  has_successor <- !is.na(p$successor) & nzchar(trimws(p$successor))
  expect_equal(sum(ends_at_max & has_successor), 0L)
  expect_true(all(p$polity_code[ends_at_max] %in% whep:::.open_polity_codes()))

  # End to end: the current year resolves as a real period hit, while a
  # succession boundary belongs to the successor.
  now <- tibble::tibble(area_code = c(203L, 229L), year = 2025L) |>
    add_polity_code()
  expect_true(all(now$mapping_status == "matched"))

  # Serbia and Montenegro is out for the reason given in the test above.
  handover <- tibble::tibble(
    area_code = c(51L, 248L),
    year = c(1993L, 1992L)
  ) |>
    add_polity_code()
  expect_true(all(handover$mapping_status == "out_of_span"))
})

test_that("human_n_reference is stamped with the polity live in that year", {
  # The shipped end of the same fix: every benchmark row of the one dataset the
  # builder stamps must name a polity whose span really covers its year, under
  # the exclusive-at-a-succession / inclusive-at-an-open-end reading.
  spans <- whep::polity_area_crosswalk |>
    dplyr::filter(!is.na(polity_code)) |>
    dplyr::distinct(polity_code, polity_start_year, polity_end_year)
  covered_to <- spans$polity_end_year +
    (spans$polity_code %in% whep:::.open_polity_codes())

  urban <- whep::human_n_reference
  idx <- match(urban$polity_code, spans$polity_code)
  expect_false(anyNA(idx))
  expect_true(all(spans$polity_start_year[idx] <= urban$year))
  expect_true(all(covered_to[idx] > urban$year))
})

test_that("add_polity_code floors pre-1961 back-cast years to the anchor territory", {
  # WHEP's pre-1962 series are back-cast onto ~1961 borders, so a 1900 figure
  # represents 1961 territory and must map to the entity active in 1961, not a
  # larger historical-extent period.
  aut <- tibble::tibble(area_code = 11L, year = c(1900L, 2000L)) |>
    add_polity_code()
  expect_equal(aut$polity_code, c("AUT-1919-2025", "AUT-1919-2025"))

  # disabling the floor marks pre-1919 years out_of_span on the upstream
  # reporting-era polity instead of inventing a prefix-inferred pre-1961 row.
  aut_raw <- tibble::tibble(area_code = 11L, year = 1900L) |>
    add_polity_code(backcast_anchor = -Inf)
  expect_equal(aut_raw$polity_code, "AUT-1919-2025")
  expect_equal(aut_raw$mapping_status, "out_of_span")

  # entities that dissolved AFTER 1961 resolve pre-anchor data to the 1961
  # entity (USSR), not a present-day successor.
  ussr <- tibble::tibble(area_code = 228L, year = 1930L) |>
    add_polity_code()
  expect_equal(ussr$polity_code, "F228-1945-1991")
})

test_that("China aggregate area 351 is unmapped so it cannot double-count", {
  # FAOSTAT reports area 351 "China" (mainland + Hong Kong + Macao + Taiwan) for
  # every year ALONGSIDE its components (41, 96, 128, 214), which carry their own
  # polities. Mapping 351 to a polity too summed China twice across every FAOSTAT
  # domain, so 351 must stay unmapped (dropped as a statistical aggregate) while
  # each component keeps its own polity.
  mapped <- tibble::tibble(
    area_code = c(351L, 41L, 96L, 128L, 214L),
    year = 2020L
  ) |>
    add_polity_code()

  expect_true(is.na(mapped$polity_code[mapped$area_code == 351L]))
  expect_equal(mapped$polity_code[mapped$area_code == 41L], "CHN-1950-2025")
  expect_equal(mapped$polity_code[mapped$area_code == 96L], "HKG-1898-2025")
  expect_equal(mapped$polity_code[mapped$area_code == 128L], "MAC-1800-2025")
  expect_equal(mapped$polity_code[mapped$area_code == 214L], "TWN-1945-2025")

  # 351 carries no reporting polity in the crosswalk (its iso3c is also NA).
  cw <- whep::polity_area_crosswalk
  agg <- cw[which(cw$area_code == 351L), ]
  expect_equal(nrow(agg), 1L)
  expect_true(all(is.na(agg$polity_code)))
  expect_true(all(is.na(agg$area_iso3c)))
  rep_351 <- whep:::.add_reporting_polity_columns(
    tibble::tibble(area_code = 351L, year = 2020L)
  )
  expect_true(all(is.na(rep_351$reporting_polity_code)))
})

test_that("partner polity mapping emits partner_polity_area_code", {
  # the partner path must canonicalize partners symmetrically with the
  # reporting side (which promotes reporting_polity_area_code -> polity_area_code).
  mapped <- tibble::tibble(
    area_code_partner = c(2L, 41L),
    year = c(2000L, 2020L)
  ) |>
    whep:::.add_partner_polity_columns()

  expect_true("partner_polity_area_code" %in% names(mapped))
  expect_equal(mapped$partner_polity_area_code, c(2L, 41L))
  expect_equal(mapped$partner_polity_code, c("AFG-1919-2025", "CHN-1950-2025"))
})

test_that("current mapping picks the open (latest-ending) period", {
  # the open-period sentinel is derived from the crosswalk's latest end year,
  # not a hardcoded literal, so the current mapping selects the still-open
  # period over Afghanistan's earlier closed periods.
  cw <- whep::polity_area_crosswalk
  afg <- cw[cw$area_code == 2L & !is.na(cw$polity_code), ]
  latest <- afg$polity_code[which.max(afg$polity_end_year)]

  mapped <- tibble::tibble(area_code = 2L) |>
    add_polity_code(year_column = NULL)

  expect_equal(mapped$polity_code, latest)
  expect_equal(mapped$polity_code, "AFG-1919-2025")
})

test_that("get_polity_geometries returns requested polygon rows", {
  skip_if_not_installed("sf")
  geoms <- get_polity_geometries(c(
    "AFG-1919-2025",
    "NCL-1800-2025",
    "ROW-1850-2025"
  ))

  expect_equal(
    sort(geoms$polity_code),
    c("AFG-1919-2025", "NCL-1800-2025", "ROW-1850-2025")
  )
  expect_true(all(geoms$has_geometry))
  # class(geoms) and attr(, "sf_column") both survive a plain `[.data.frame`,
  # so the column they point at is what has to be checked (whep#620).
  expect_s3_class(geoms[[attr(geoms, "sf_column")]], "sfc")
  expect_s3_class(sf::st_geometry(geoms), "sfc")
})

test_that("get_polity_geometries subsets in a session that never loaded sf", {
  # The geometry column only survives a row subset through `[.sf` (whep#620),
  # and that method is registered when the sf namespace loads. sf is suggested
  # rather than imported, so the broken state is a session that never loaded
  # it -- which cannot be recreated in this one. Earlier test files call
  # `sf::`, and `unloadNamespace("sf")` does NOT undo the S3 registration, so
  # `[.sf` keeps dispatching after an unload and an in-process test passes on
  # the unfixed code. A fresh process is the only faithful reproduction.
  skip_if_not_installed("sf")
  skip_if_not_installed("callr")
  installed <- tryCatch(
    file.exists(file.path(find.package("whep"), "Meta", "package.rds")),
    error = function(cnd) FALSE
  )
  skip_if_not(installed, "whep is not installed in a library")

  probe <- callr::r(
    function() {
      library(whep)
      loaded_before <- "sf" %in% loadedNamespaces()
      geoms <- get_polity_geometries(c("AFG-1919-2025", "NCL-1800-2025"))
      list(
        loaded_before = loaded_before,
        rows = nrow(geoms),
        geometry_class = class(geoms[[attr(geoms, "sf_column")]])
      )
    },
    libpath = .libPaths()
  )

  expect_false(probe$loaded_before)
  expect_equal(probe$rows, 2L)
  expect_true("sfc" %in% probe$geometry_class)
})

test_that("get_polity_geometries says why it cannot subset without sf", {
  local_mocked_bindings(
    .sf_namespace_available = function() FALSE,
    .package = "whep"
  )

  expect_error(
    whep::get_polity_geometries("AFG-1919-2025"),
    class = "whep_sf_required"
  )
  # the whole-table path never subsets, so it must keep working without sf
  expect_equal(nrow(whep::get_polity_geometries()), nrow(whep::polities))
})

# ---- Dissolved-federation successor closure ---------------------------------

test_that(".successor_iso3_map resolves the dissolved federations", {
  # LUH2 land use is keyed on present-day ISO3, so a federation that no longer
  # exists is unreachable by ISO3 alone (whep#408). The polities `successor`
  # relation recovers it, but only transitively: the Yugoslav SFR reaches Serbia
  # and Montenegro through the 1992-2006 Serbia-and-Montenegro union.
  available <- c(
    "ARM",
    "AZE",
    "BLR",
    "EST",
    "GEO",
    "KAZ",
    "KGZ",
    "LTU",
    "LVA",
    "MDA",
    "RUS",
    "TJK",
    "TKM",
    "UKR",
    "UZB",
    "CZE",
    "SVK",
    "BIH",
    "HRV",
    "MKD",
    "MNE",
    "SRB",
    "SVN",
    "BEL",
    "LUX",
    "ESP"
  )
  res <- whep:::.successor_iso3_map(
    c("F228-1945-1991", "F51-1947-1993", "F248-1991-1992"),
    available
  )

  expect_equal(res[["F51-1947-1993"]], c("CZE", "SVK"))
  expect_equal(
    res[["F248-1991-1992"]],
    c("BIH", "HRV", "MKD", "MNE", "SRB", "SVN")
  )
  expect_equal(length(res[["F228-1945-1991"]]), 15L)
  expect_true(all(c("RUS", "UKR", "UZB") %in% res[["F228-1945-1991"]]))
})

test_that(".successor_iso3_map stops at the first reachable ISO3", {
  # RUS-1991-2014 is itself succeeded by RUS-2014-2025; a branch must not be
  # expanded once it has landed inside the caller's vocabulary, or a later
  # boundary change would silently widen the union.
  res <- whep:::.successor_iso3_map("F51-1947-1993", c("CZE", "SVK", "ESP"))
  expect_equal(res[["F51-1947-1993"]], c("CZE", "SVK"))

  # A polity already in the vocabulary resolves to itself, not to its successor.
  self <- whep:::.successor_iso3_map("BEL-1831-2025", c("BEL", "LUX"))
  expect_equal(self[["BEL-1831-2025"]], "BEL")
})

test_that(".successor_iso3_map returns nothing when no successor is published", {
  # A polity with no published `successor` stays unreachable and the caller must
  # keep warning rather than invent an attribution. `BLX-1850-1999` used to be
  # the example here; the #835 upstream re-sync gave it
  # `BEL-1831-2025; LUX-1839-2025`, so it now resolves (asserted below) and the
  # no-successor property needs a row that still has none. `CEM-1800-2025`
  # (Ceuta and Melilla) is one, and it is a terminal enclave rather than a
  # federation, so it is not a candidate for gaining one.
  res <- whep:::.successor_iso3_map("CEM-1800-2025", c("ESP", "MAR"))
  expect_equal(res[["CEM-1800-2025"]], character(0))
})

test_that("Belgium-Luxembourg reaches its successors after the #835 re-sync", {
  # The upstream re-sync published `BLX-1850-1999`'s successors, so FAOSTAT area
  # 15 now bridges to BEL+LUX in `.federation_land_bridge()`. That is only
  # reached under `federation_land = "successor_union"` (the default is
  # `"none"`), but it is the one attribution this data change adds, so it is
  # pinned rather than left to a caller to discover.
  res <- whep:::.successor_iso3_map("BLX-1850-1999", c("BEL", "LUX"))
  expect_equal(res[["BLX-1850-1999"]], c("BEL", "LUX"))
})

# ---- ISO3 -> numeric area_code lookup --------------------------------------

testthat::test_that("the iso3c lookup is unique per code", {
  lut <- whep:::.iso3c_area_code_lookup()
  testthat::expect_equal(sum(duplicated(lut$iso3c)), 0L)
  testthat::expect_equal(
    whep:::.iso3c_to_area_code(c("ESP", "DEU", "ETH", "SDN", "SSD")),
    c(203L, 79L, 238L, 276L, 277L)
  )
  testthat::expect_true(is.na(whep:::.iso3c_to_area_code("ZZZ")))
})

testthat::test_that("the iso3c lookup is one-to-one across unfolded areas", {
  lut <- whep:::.iso3c_area_code_lookup()
  testthat::expect_equal(nrow(lut), 257L)
  testthat::expect_equal(dplyr::n_distinct(lut$area_code), 257L)
  testthat::expect_equal(sum(duplicated(lut$area_code)), 0L)
  testthat::expect_equal(
    whep:::.iso3c_to_area_code(c("SYR", "MKD", "PSE", "SWZ", "GNQ", "GUF")),
    c(212L, 154L, 299L, 209L, 61L, 69L)
  )
  testthat::expect_equal(whep:::.iso3c_to_area_code("SSD"), 277L)
  testthat::expect_equal(whep:::.iso3c_to_area_code("SDN"), 276L)
})

# ---- out-of-span stand-ins on published output (whep#545) -------------------

testthat::test_that("the published reporting columns hide the stand-in", {
  # THE DEFECT, PINNED AS THE DEFAULT. `add_polity_code()` documents that a row
  # no mapped period covers is attributed to the NEAREST period and reported as
  # `out_of_span`, "a coverage gap". The reporting-column boundary every
  # area-keyed build output crosses deletes that column, so the two rows below
  # are indistinguishable in published data even though one is a stand-in.
  #
  # FAOSTAT area 51 "Czechoslovakia" is the live case: it keeps being asked for
  # after `F51-1947-1993` ends, so 2015 lands on a polity that ended in 1993.
  # It replaces bucket 206, which used to be this example and stopped being one
  # when whep#860 gave the bucket `F206-2011-2025` for 2012 onward -- the class
  # is unchanged, only its exemplar.
  rows <- tibble::tibble(
    area_code = 51L,
    year = c(1990L, 2015L),
    value = 1
  )

  resolved <- whep::add_polity_code(rows)
  testthat::expect_equal(resolved$polity_code, rep("F51-1947-1993", 2L))
  testthat::expect_equal(resolved$mapping_status, c("manual", "out_of_span"))

  published <- whep:::.add_reporting_polity_columns(rows)
  testthat::expect_setequal(
    setdiff(names(published), c("year", "area_code", "value")),
    c(
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    )
  )
  # Same polity, same name, nothing saying one of them did not exist yet.
  testthat::expect_equal(
    published$reporting_polity_code,
    rep("F51-1947-1993", 2L)
  )
})

testthat::test_that("polity_coverage_gaps finds what the columns hide", {
  gaps <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = 51L, year = c(1990L, 2015L, 2015L), value = 1)
  )

  testthat::expect_equal(nrow(gaps), 1L)
  testthat::expect_equal(gaps$year, 2015L)
  testthat::expect_equal(gaps$area_code, 51L)
  testthat::expect_equal(gaps$polity_code, "F51-1947-1993")
  testthat::expect_equal(gaps$polity_end_year, 1993L)
  # Row COUNTS, not distinct area-years: the caller wants to know how much of
  # its table is affected.
  testthat::expect_equal(gaps$n_rows, 2L)

  # A table with no stand-in gets zero rows and the same columns, so a caller
  # can bind or assert on the result without a special case.
  clean <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = 2L, year = 2000L)
  )
  testthat::expect_equal(nrow(clean), 0L)
  testthat::expect_equal(names(clean), names(gaps))
})

testthat::test_that("polity_coverage_gaps agrees with the resolver", {
  # An invariant rather than a count: the gap set must be EXACTLY the
  # `out_of_span` set `add_polity_code()` reports, or the two answers to "did
  # this polity exist that year" disagree. The count itself moves with every
  # upstream re-sync; the agreement must not. Restricted to 1961 onwards so the
  # back-cast anchor floor is inert, as in the resolver's own test above.
  crosswalk <- whep::polity_area_crosswalk
  grid <- expand.grid(
    area_code = sort(unique(stats::na.omit(crosswalk$area_code))),
    year = 1961:2023
  )
  resolved <- whep::add_polity_code(grid)
  expected <- resolved[
    !is.na(resolved$mapping_status) &
      resolved$mapping_status == "out_of_span",
    c("area_code", "year")
  ]
  gaps <- whep::polity_coverage_gaps(grid)

  testthat::expect_gt(nrow(expected), 0L)
  testthat::expect_equal(nrow(gaps), nrow(expected))
  testthat::expect_setequal(
    paste(gaps$area_code, gaps$year),
    paste(expected$area_code, expected$year)
  )
  # Every reported gap really is outside its polity's period, in one direction
  # or the other.
  #
  # `>=` on the upper bound, not `>`: `polity_end_year` is EXCLUSIVE (#550, and
  # the resolver was made to read it that way in #577), so a row AT the end year
  # is already outside the period and is correctly reported as a gap. Written
  # with `>` this assertion silently encodes the old inclusive convention and
  # fails on exactly those rows -- which is the same convention mismatch #550 is
  # about, reappearing in a test rather than in the resolver.
  testthat::expect_true(all(
    gaps$year < gaps$polity_start_year | gaps$year >= gaps$polity_end_year
  ))
})

testthat::test_that("polity_coverage_gaps names the direction of the gap", {
  # The two directions are different defects and #414 is only one of them, so
  # a consumer counting "rows attributed to a polity that did not exist" needs
  # to be able to separate them. FAOSTAT area 51 after the dissolution is the
  # `"ended"` case: `F51-1947-1993` stopped in 1993 and nothing later is mapped
  # to that area. Area 1 Armenia before 1991 is the `"not_started"` case, which
  # is WHEP's documented back-cast convention.
  gaps <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = c(51L, 1L), year = c(2015L, 1900L))
  )

  testthat::expect_equal(
    gaps$gap_kind[gaps$area_code == 51L],
    "polity_ended"
  )
  testthat::expect_equal(
    gaps$gap_kind[gaps$area_code == 1L],
    "polity_not_started"
  )
  testthat::expect_true(all(
    gaps$gap_kind %in% c("polity_ended", "polity_not_started")
  ))
})

testthat::test_that("the gap direction is read at the back-cast anchor", {
  # The load-bearing half: `gap_kind` is NOT `year < polity_start_year`, and
  # cannot be, because `.add_polity_columns_dt()` floors the lookup year at
  # `backcast_anchor`. FAOSTAT area 273 Montenegro in 1850 is matched as 1961
  # and lands on `MNE-1913-1918`, a polity that had ENDED by the year the
  # resolver used -- so the raw-year comparison would mislabel it. On a real
  # `get_primary_production()` that was 165 rows, areas 178 and 273.
  #
  # The stand-in rule that produced it is now opt-in: whep#705 made the
  # fallback prefer a not-yet-started period, which is why 273 no longer lands
  # there by default. Pinned under `"nearest"` because the divergence the
  # anchored comparison exists for is a property of the resolution, not of one
  # crosswalk vintage, and a later vintage can bring it back to the default.
  # Exercise the anchored-vs-raw gap direction split on a two-period fixture
  # (one ended before 1961, one starting after 1961) because the shipped
  # crosswalk no longer manufactures pre-1961 prefix rows.
  fake_cw <- data.table::data.table(
    area_code = c(273L, 273L),
    area_name = c("Montenegro", "Montenegro"),
    area_iso3c = c("MNE", "MNE"),
    polity_area_code = c(273L, 273L),
    polity_code = c("MNE-1913-1918", "MNE-2006-2025"),
    polity_name = c("Kingdom of Montenegro", "Montenegro"),
    polity_start_year = c(1913L, 2006L),
    polity_end_year = c(1918L, 2025L),
    polity_type = c("national", "national"),
    map_year_end = c(NA_integer_, 2024L),
    mapping_status = c("matched", "matched"),
    has_geometry = c(TRUE, TRUE)
  )
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(fake_cw)
    },
    .package = "whep"
  )
  withr::local_options(whep.polity_stand_in = "nearest")
  anchored <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = 273L, year = 1850L)
  )
  testthat::expect_equal(anchored$polity_code, "MNE-1913-1918")
  testthat::expect_lt(anchored$polity_end_year, 1961L)
  testthat::expect_equal(anchored$gap_kind, "polity_ended")
  # And the raw-year reading is what the same row gives once the anchor is
  # switched off, which is the pair of answers the column exists to keep apart.
  raw <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = 273L, year = 1850L),
    backcast_anchor = -Inf
  )
  testthat::expect_gt(raw$polity_start_year, 1850L)
  testthat::expect_equal(raw$gap_kind, "polity_not_started")
})

testthat::test_that("gap_kind agrees with the anchored comparison", {
  # An invariant over the whole shipped crosswalk rather than two hand-picked
  # areas: whatever upstream re-syncs do to the polity set, `gap_kind` must
  # stay the answer to "was the matched year before this polity started?" --
  # for the STAND-INS. The back-cast class is deliberately not derivable that
  # way (whep#763): it matched a real period at the anchor, so it is read off
  # the resolution and asserted separately below.
  crosswalk <- whep::polity_area_crosswalk
  grid <- expand.grid(
    area_code = sort(unique(stats::na.omit(crosswalk$area_code))),
    year = c(1850L, 1900L, 1961L, 1990L, 2015L, 2025L)
  )
  gaps <- whep::polity_coverage_gaps(grid)
  stand_ins <- gaps[gaps$gap_kind != "backcast_anchor", ]
  expected <- ifelse(
    !is.na(stand_ins$polity_start_year) &
      pmax(stand_ins$year, 1961L) < stand_ins$polity_start_year,
    "polity_not_started",
    "polity_ended"
  )

  testthat::expect_gt(nrow(stand_ins), 0L)
  testthat::expect_equal(stand_ins$gap_kind, expected)
  # All three classes really occur, so no branch is untested by accident.
  testthat::expect_setequal(
    unique(gaps$gap_kind),
    c("polity_ended", "polity_not_started", "backcast_anchor")
  )
  # And the back-cast rows are exactly the pre-anchor ones whose polity was
  # resolved at the anchor: none of them sits at or after 1961.
  anchored <- gaps[gaps$gap_kind == "backcast_anchor", ]
  testthat::expect_gt(nrow(anchored), 0L)
  testthat::expect_true(all(anchored$year < 1961L))
  testthat::expect_true(all(anchored$polity_start_year > anchored$year))
})

# ---- the back-cast anchor is not a match (whep#763) --------------------------

# Every reporting area the crosswalk resolves, over the whole back-cast block.
# The invariants below are stated on this rather than on hand-picked areas
# because the population is the point: 12,208 of these 29,415 cells sit outside
# the lifetime of the polity they are labelled with.
.backcast_grid <- function() {
  crosswalk <- whep::polity_area_crosswalk
  expand.grid(
    area_code = sort(unique(stats::na.omit(crosswalk$area_code))),
    year = 1850:1960
  )
}

testthat::test_that("a matched row really was inside its polity's period", {
  # THE GUARD. `"matched"` is a claim about the YEAR -- the year fell inside
  # this polity's period -- and `.add_polity_columns_dt()` floors the lookup
  # year at `backcast_anchor` BEFORE the span check, so a pre-anchor row used to
  # come back `"matched"` for a polity that did not exist for another century.
  # FAOSTAT area 238's 1850 row read `ETH-1952-1993`, `matched`. This is the
  # restatement of the claim, over every area and every back-cast year, so it
  # fails on any resolution that makes the assertion without checking it.
  resolved <- whep::add_polity_code(.backcast_grid())
  claimed <- resolved[
    !is.na(resolved$mapping_status) &
      resolved$mapping_status %in% c("matched", "manual"),
  ]

  testthat::expect_gt(nrow(claimed), 0L)
  testthat::expect_true(all(claimed$year >= claimed$polity_start_year))
  # And the class the floored rows go to instead is really populated, so the
  # invariant above cannot be satisfied by nothing ever being matched.
  testthat::expect_true(any(resolved$mapping_status %in% "backcast_anchor"))
})

testthat::test_that("backcast_anchor is exactly the rows the anchor moved", {
  # The definition, pinned both ways: a row is `"backcast_anchor"` if and only
  # if it is pre-anchor AND its polity had not started in its own year AND a
  # period was found (a row no period covers at all stays `"out_of_span"`,
  # which is the stronger statement). An area whose anchor polity DOES cover
  # its own year keeps `"matched"` -- 125 of the 265 resolving areas are in
  # that position for all 111 back-cast years, and for them the floor changed
  # nothing.
  resolved <- whep::add_polity_code(.backcast_grid())
  anchored <- !is.na(resolved$mapping_status) &
    resolved$mapping_status == "backcast_anchor"
  expected <- !is.na(resolved$polity_code) &
    !is.na(resolved$polity_start_year) &
    resolved$year < resolved$polity_start_year &
    !is.na(resolved$mapping_status) &
    resolved$mapping_status != "out_of_span"

  testthat::expect_equal(anchored, expected)
  testthat::expect_true(any(anchored))
  testthat::expect_true(any(
    !is.na(resolved$mapping_status) & resolved$mapping_status == "matched"
  ))
})

testthat::test_that("the anchor status is inert from the anchor year on", {
  # The floor only fires below `backcast_anchor`, so nothing at or after it can
  # carry the status -- which is what makes this a labelling change with no
  # reach into the FAOSTAT era.
  crosswalk <- whep::polity_area_crosswalk
  grid <- expand.grid(
    area_code = sort(unique(stats::na.omit(crosswalk$area_code))),
    year = 1961:2025
  )

  testthat::expect_false(any(
    whep::add_polity_code(grid)$mapping_status %in% "backcast_anchor"
  ))
  # Switching the anchor off removes `backcast_anchor` entirely: without the
  # floor, pre-period years of an upstream reporting area are honestly
  # `out_of_span` rather than matching a manufactured pre-1961 prefix row.
  eth_1850 <- tibble::tibble(area_code = 62L, year = 1850L)
  raw <- whep::add_polity_code(eth_1850, backcast_anchor = -Inf)
  testthat::expect_equal(raw$polity_code, "ETH-1952-1993")
  testthat::expect_equal(raw$mapping_status, "out_of_span")
  testthat::expect_false(any(
    whep::add_polity_code(
      .backcast_grid(),
      backcast_anchor = -Inf
    )$mapping_status %in%
      "backcast_anchor"
  ))

  anchored <- whep::add_polity_code(eth_1850)
  testthat::expect_equal(anchored$polity_code, "ETH-1952-1993")
  testthat::expect_equal(anchored$mapping_status, "backcast_anchor")
})

testthat::test_that("polity_coverage_gaps sees what the floor used to hide", {
  # The defect was not only the label: the floor is applied BEFORE the span
  # check, so the instrument built to audit exactly this resolved an 1850 row as
  # 1961 and came back clean. Over the back-cast block the diagnostic saw 2,664
  # of the 12,208 misattributed cells; it must now see all of them.
  grid <- .backcast_grid()
  resolved <- whep::add_polity_code(grid)
  # OUTSIDE IN EITHER DIRECTION, AND IN EITHER YEAR. This used to test only
  # "the row's own year is before the polity started", because on the shipped
  # crosswalk the back-cast block held no other kind: an area whose periods had
  # all ENDED resolved to `ROW-1850-2025`, which covers 1850-2025 and is
  # therefore never outside anything. Promoting the Rest-of-World members
  # (whep#717) makes that class real -- FAOSTAT area 42 Christmas Island now
  # resolves to `CXR-1946-1958`, an upstream period that ends before FAOSTAT
  # starts reporting -- so restricting the expectation to one direction would
  # assert that the diagnostic MISSES it.
  #
  # The two years are the two gap classes, restated without reading the status
  # the diagnostic is being checked on: the resolver matches on the ANCHORED
  # year, so a period the anchored year misses is the stand-in (`out_of_span`),
  # and a period the anchored year hits but the row's OWN year does not is the
  # back-cast (`backcast_anchor`). `polity_end_year` is exclusive.
  in_span <- function(year, start, end) {
    !is.na(start) & !is.na(end) & year >= start & year < end
  }
  anchored <- pmax(resolved$year, 1961L)
  outside <- resolved[
    !is.na(resolved$polity_code) &
      (!in_span(
        anchored,
        resolved$polity_start_year,
        resolved$polity_end_year
      ) |
        !in_span(
          resolved$year,
          resolved$polity_start_year,
          resolved$polity_end_year
        )),
  ]
  gaps <- whep::polity_coverage_gaps(grid)

  testthat::expect_gt(nrow(outside), 0L)
  testthat::expect_setequal(
    paste(gaps$area_code, gaps$year),
    paste(outside$area_code, outside$year)
  )
  # With whep-polities@428ce0d4 Christmas Island gained CXR-1958-2025, so no
  # back-cast-grid area ends before 1961; polity_ended is still exercised
  # explicitly by the next test on Czechoslovakia (51).
  testthat::expect_setequal(
    unique(gaps$gap_kind),
    c("backcast_anchor", "polity_not_started")
  )
  testthat::expect_gt(
    sum(gaps$gap_kind == "backcast_anchor"),
    sum(gaps$gap_kind != "backcast_anchor")
  )
})

testthat::test_that("gap_kind separates a back-cast row from a hole", {
  gaps <- whep::polity_coverage_gaps(
    tibble::tibble(
      area_code = c(62L, 1L, 51L),
      year = c(1850L, 1900L, 2015L)
    )
  )

  testthat::expect_equal(
    gaps$gap_kind[gaps$area_code == 62L],
    "backcast_anchor"
  )
  testthat::expect_equal(
    gaps$gap_kind[gaps$area_code == 1L],
    "polity_not_started"
  )
  testthat::expect_equal(gaps$gap_kind[gaps$area_code == 51L], "polity_ended")
  testthat::expect_equal(
    gaps$polity_code[gaps$area_code == 62L],
    "ETH-1952-1993"
  )
  testthat::expect_gt(gaps$polity_start_year[gaps$area_code == 62L], 1850L)
})

testthat::test_that("a stand-in never splits one area between two entities", {
  # whep#705. The fallback used to rank candidate periods by distance in years
  # alone, so a reporting area with no period at the back-cast anchor was
  # attributed to whichever of its periods happened to be nearer -- and that
  # flipped mid-series, with nothing in the data marking the break. FAOSTAT
  # area 178 Eritrea read `ERI-1889-1952`, the Italian colonial administration,
  # through 1972 and `ERI-1993-2025` from 1973; area 273 Montenegro flipped at
  # 1961 on a margin of ONE year (1961 - 1918 + 1 = 44 against 2006 - 1961 =
  # 45). Preferring the not-yet-started period keeps each area on one entity.
  span <- expand.grid(area_code = c(178L, 273L), year = 1850:2023)
  resolved <- whep::add_polity_code(span)
  per_area <- tapply(
    resolved$polity_code,
    resolved$area_code,
    function(x) length(unique(x))
  )

  testthat::expect_equal(as.vector(per_area), c(1L, 1L))
  testthat::expect_equal(
    unique(resolved$polity_code[resolved$area_code == 178L]),
    "ERI-1993-2025"
  )
  testthat::expect_equal(
    unique(resolved$polity_code[resolved$area_code == 273L]),
    "MNE-2006-2025"
  )

  # `"nearest"` is the pre-#705 ranking; exercise both rankings on a fixture
  # with an ended pre-1961 period and a post-1961 period (since the shipped
  # crosswalk no longer manufactures pre-1961 prefix rows).
  fake_cw <- data.table::data.table(
    area_code = c(178L, 178L, 273L, 273L),
    area_name = c("Eritrea", "Eritrea", "Montenegro", "Montenegro"),
    area_iso3c = c("ERI", "ERI", "MNE", "MNE"),
    polity_area_code = c(178L, 178L, 273L, 273L),
    polity_code = c(
      "ERI-1889-1952",
      "ERI-1993-2025",
      "MNE-1913-1918",
      "MNE-2006-2025"
    ),
    polity_name = c(
      "Italian Eritrea",
      "Eritrea",
      "Kingdom of Montenegro",
      "Montenegro"
    ),
    polity_start_year = c(1889L, 1993L, 1913L, 2006L),
    polity_end_year = c(1952L, 2025L, 1918L, 2025L),
    polity_type = rep("national", 4L),
    map_year_end = c(NA_integer_, 2024L, NA_integer_, 2024L),
    mapping_status = rep("matched", 4L),
    has_geometry = rep(TRUE, 4L)
  )
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(fake_cw)
    },
    .package = "whep"
  )
  withr::local_options(whep.polity_stand_in = "nearest")
  split <- whep::add_polity_code(span)
  testthat::expect_setequal(
    unique(split$polity_code[split$area_code == 178L]),
    c("ERI-1889-1952", "ERI-1993-2025")
  )
  testthat::expect_equal(
    max(split$year[split$polity_code == "ERI-1889-1952"]),
    1972L
  )
  testthat::expect_setequal(
    unique(split$polity_code[split$area_code == 273L]),
    c("MNE-1913-1918", "MNE-2006-2025")
  )
})

testthat::test_that("no area ends on a dead polity and revives on a later one", {
  # The invariant behind the two areas above, asserted over the whole shipped
  # crosswalk so an upstream re-sync that reintroduces the shape at some other
  # area fails here rather than shipping. Once a reporting area is standing in
  # on a polity that had ENDED, it cannot go back to standing in on one that
  # has NOT STARTED in a later year: that ordering can only come from a
  # distance metric flipping, never from succession.
  crosswalk <- whep::polity_area_crosswalk
  grid <- expand.grid(
    area_code = sort(unique(stats::na.omit(crosswalk$area_code))),
    year = 1850:2025
  )
  revived <- function(tbl = grid) {
    gaps <- whep::polity_coverage_gaps(tbl)
    ended <- gaps |>
      dplyr::filter(.data$gap_kind == "polity_ended") |>
      dplyr::summarise(last_ended = max(.data$year), .by = "area_code")
    not_started <- gaps |>
      dplyr::filter(.data$gap_kind == "polity_not_started") |>
      dplyr::summarise(first_not_started = min(.data$year), .by = "area_code")
    ended |>
      dplyr::inner_join(not_started, by = "area_code") |>
      dplyr::filter(.data$first_not_started > .data$last_ended) |>
      dplyr::pull("area_code")
  }

  testthat::expect_equal(revived(), integer(0))

  # Without manufactured pre-1961 prefix rows, even `"nearest"` revives zero
  # areas on the shipped crosswalk.
  withr::local_options(whep.polity_stand_in = "nearest")
  testthat::expect_equal(revived(), integer(0))
})

testthat::test_that("the stand-in option rejects a value it cannot honour", {
  withr::local_options(whep.polity_stand_in = "closest")
  testthat::expect_error(
    whep::add_polity_code(tibble::tibble(area_code = 178L, year = 1900L)),
    "whep.polity_stand_in"
  )
})

# ---- which territory a back-cast row is labelled with (whep#748) ------------

testthat::test_that("present_day labels a back-cast row with today's polity", {
  # Area 4 Algeria: 1961 anchor is DZA-1919-1962, present-day is DZA-1962-2025.
  dza <- tibble::tibble(
    area_code = 4L,
    year = c(1850L, 1960L, 1961L, 2000L)
  )
  anchored <- whep::add_polity_code(dza)
  present <- whep::add_polity_code(dza, backcast_polity = "present_day")

  testthat::expect_equal(
    anchored$polity_code,
    c("DZA-1919-1962", "DZA-1919-1962", "DZA-1919-1962", "DZA-1962-2025")
  )
  testthat::expect_equal(
    present$polity_code,
    c("DZA-1962-2025", "DZA-1962-2025", "DZA-1919-1962", "DZA-1962-2025")
  )
  testthat::expect_equal(
    present$mapping_status[1:2],
    c("backcast_anchor", "backcast_anchor")
  )
  testthat::expect_identical(present[3:4, ], anchored[3:4, ])
})

testthat::test_that("the anchor stays the default back-cast polity", {
  grid <- .backcast_grid()
  default <- whep::add_polity_code(grid)

  testthat::expect_identical(
    whep::add_polity_code(grid, backcast_polity = "anchor"),
    default
  )
  withr::local_options(whep.backcast_polity = "anchor")
  testthat::expect_identical(whep::add_polity_code(grid), default)
})

testthat::test_that("present_day moves exactly the pairs anchor drift reports", {
  # One question asked twice: `polity_anchor_drift()` says which back-cast
  # labels describe a different territory from their growth proxy, and
  # `"present_day"` is the convention that relabels them. A pair moves if and
  # only if it drifts onto a reference polity that is live at the reference
  # year, and it moves onto exactly the polity the diagnostic names.
  grid <- .backcast_grid()
  anchored <- whep::add_polity_code(grid)
  present <- whep::add_polity_code(grid, backcast_polity = "present_day")
  moved <- dplyr::coalesce(
    anchored$polity_code != present$polity_code,
    is.na(anchored$polity_code) != is.na(present$polity_code)
  )

  drift <- whep::polity_anchor_drift(grid)
  reference <- whep::add_polity_code(
    tibble::tibble(area_code = drift$area_code, year = 2023L),
    backcast_anchor = -Inf
  )
  live <- reference$mapping_status %in% c("matched", "manual")
  expected <- drift[live, ]

  testthat::expect_gt(nrow(expected), 0L)
  testthat::expect_equal(sum(moved), nrow(expected))
  relabelled <- tibble::tibble(
    area_code = present$area_code[moved],
    year = present$year[moved],
    polity_code = present$polity_code[moved]
  ) |>
    dplyr::arrange(.data$area_code, .data$year)
  testthat::expect_equal(relabelled$area_code, expected$area_code)
  testthat::expect_equal(relabelled$year, expected$year)
  testthat::expect_equal(
    relabelled$polity_code,
    expected$reference_polity_code
  )
  # No row moves bucket: the label changes, the aggregation key does not.
  testthat::expect_identical(
    present$polity_area_code,
    anchored$polity_area_code
  )
})

testthat::test_that("present_day keeps the anchor where today has no polity", {
  # Area 15 Belgium-Luxembourg resolves to nothing in 2023 and area 248
  # Yugoslav SFR only to an out-of-span stand-in. There is no single
  # present-day polity to name, so the anchor is kept rather than a stand-in
  # being published as though it were the territory the row was grown on.
  dissolved <- tibble::tibble(area_code = c(15L, 248L), year = 1900L)
  testthat::expect_identical(
    whep::add_polity_code(dissolved, backcast_polity = "present_day"),
    whep::add_polity_code(dissolved)
  )
  testthat::expect_equal(
    whep::add_polity_code(dissolved)$polity_code,
    c("BLX-1850-1999", "F248-1947-1991")
  )
})

testthat::test_that("whep.backcast_polity switches the published labels", {
  row <- tibble::tibble(area_code = 4L, year = 1850L, value = 1)
  partner <- tibble::tibble(area_code_partner = 4L, year = 1850L, value = 1)
  testthat::expect_equal(
    whep:::.add_reporting_polity_columns(row)$reporting_polity_code,
    "DZA-1919-1962"
  )

  withr::local_options(whep.backcast_polity = "present_day")
  testthat::expect_equal(
    whep:::.add_reporting_polity_columns(row)$reporting_polity_code,
    "DZA-1962-2025"
  )
  testthat::expect_equal(
    whep:::.add_partner_polity_columns(partner)$partner_polity_code,
    "DZA-1962-2025"
  )
  testthat::expect_equal(
    whep::add_polity_code(row)$polity_code,
    "DZA-1962-2025"
  )
  gaps <- whep::polity_coverage_gaps(row)
  testthat::expect_equal(gaps$polity_code, "DZA-1962-2025")
  testthat::expect_equal(gaps$gap_kind, "backcast_anchor")
})

testthat::test_that("a carried anchor label is re-resolved under present_day", {
  carried <- whep:::.add_reporting_polity_columns(
    tibble::tibble(area_code = 4L, year = 1850L, value = 1)
  )
  withr::local_options(whep.backcast_polity = "present_day")
  testthat::expect_no_warning(
    relabelled <- whep:::.add_reporting_polity_columns(carried)
  )
  testthat::expect_equal(relabelled$reporting_polity_code, "DZA-1962-2025")
})

testthat::test_that("polity_anchor_drift measures against the anchor always", {
  table <- tibble::tibble(area_code = c(4L, 181L), year = 1900L)
  default <- whep::polity_anchor_drift(table)
  withr::local_options(whep.backcast_polity = "present_day")
  testthat::expect_identical(whep::polity_anchor_drift(table), default)
  testthat::expect_equal(nrow(default), 2L)
})

testthat::test_that("the back-cast polity rejects a value it cannot honour", {
  row <- tibble::tibble(area_code = 238L, year = 1850L)
  testthat::expect_error(
    whep::add_polity_code(row, backcast_polity = "today"),
    class = "rlang_error"
  )
  withr::local_options(whep.backcast_polity = "today")
  testthat::expect_error(
    whep::add_polity_code(row),
    "whep.backcast_polity"
  )
})

testthat::test_that("polity_coverage_gaps needs the area column", {
  testthat::expect_error(
    whep::polity_coverage_gaps(tibble::tibble(year = 2015L)),
    "area_code"
  )
  # A non-default code column is honoured, and a table with no year column
  # falls back to the current mapping, which has no stand-ins by construction.
  renamed <- tibble::tibble(bucket = 51L, year = 2015L)
  testthat::expect_equal(
    nrow(whep::polity_coverage_gaps(renamed, code_column = "bucket")),
    1L
  )
  testthat::expect_equal(
    nrow(whep::polity_coverage_gaps(tibble::tibble(area_code = 51L))),
    0L
  )
})

testthat::test_that("the mapping-status switch carries the signal, opt-in", {
  # Carrying it by default would change the schema of ~100 exported outputs at
  # once, which is an owner decision (#545), so both repairs are selectable and
  # neither is imposed. What is asserted here is that each mode adds EXACTLY the
  # column it promises and changes nothing else.
  rows <- tibble::tibble(
    area_code = 51L,
    year = c(1990L, 2015L),
    value = 1
  )
  base <- whep:::.add_reporting_polity_columns(rows)

  withr::local_options(whep.polity_mapping_status = "flag")
  flagged <- whep:::.add_reporting_polity_columns(rows)
  testthat::expect_equal(
    setdiff(names(flagged), names(base)),
    "reporting_polity_out_of_span"
  )
  testthat::expect_equal(
    flagged$reporting_polity_out_of_span,
    c(FALSE, TRUE)
  )
  testthat::expect_equal(
    as.data.frame(flagged[names(base)]),
    as.data.frame(base)
  )

  withr::local_options(whep.polity_mapping_status = "status")
  status <- whep:::.add_reporting_polity_columns(rows)
  testthat::expect_equal(
    setdiff(names(status), names(base)),
    "reporting_mapping_status"
  )
  testthat::expect_equal(
    status$reporting_mapping_status,
    c("manual", "out_of_span")
  )
  testthat::expect_equal(
    as.data.frame(status[names(base)]),
    as.data.frame(base)
  )
})

testthat::test_that("the switch reaches the partner columns too", {
  trade <- tibble::tibble(
    area_code = 2L,
    area_code_partner = 51L,
    year = c(1990L, 2015L)
  )
  base <- whep:::.add_partner_polity_columns(trade)

  withr::local_options(whep.polity_mapping_status = "flag")
  flagged <- whep:::.add_partner_polity_columns(trade)
  testthat::expect_equal(
    setdiff(names(flagged), names(base)),
    "partner_polity_out_of_span"
  )
  testthat::expect_equal(flagged$partner_polity_out_of_span, c(FALSE, TRUE))
})

testthat::test_that("re-running under the switch adds no duplicate column", {
  # Several builds attach the reporting columns to a frame that already has
  # them, so a mode's own column has to be dropped and rebuilt like the others
  # rather than appended a second time.
  rows <- tibble::tibble(area_code = 51L, year = c(1990L, 2015L))

  withr::local_options(whep.polity_mapping_status = "flag")
  once <- whep:::.add_reporting_polity_columns(rows)
  twice <- whep:::.add_reporting_polity_columns(once)
  testthat::expect_equal(names(twice), names(once))
  testthat::expect_equal(as.data.frame(twice), as.data.frame(once))

  # And switching the mode off again removes it, instead of leaving a stale
  # column behind that no longer tracks the resolution.
  withr::local_options(whep.polity_mapping_status = "none")
  back <- whep:::.add_reporting_polity_columns(once)
  testthat::expect_false("reporting_polity_out_of_span" %in% names(back))
})

testthat::test_that("a mistyped mapping-status option aborts", {
  withr::local_options(whep.polity_mapping_status = "out_of_span")
  testthat::expect_error(
    whep:::.add_reporting_polity_columns(
      tibble::tibble(area_code = 2L, year = 2000L)
    ),
    "whep.polity_mapping_status"
  )
  testthat::expect_error(
    whep:::.polity_status_mode("yes"),
    class = "rlang_error"
  )
})

# Re-resolving stale or partial reporting polity columns ----------------------

.carried_frame <- function(n_rows = 500L) {
  # 40 is a plain area, 206 is the fold, and 51 is an area whose only polity has
  # ended -- so the frame carries a `matched`, a bucket-aggregate and an
  # `out_of_span` identity, which is what the status test below needs.
  keys <- tibble::tibble(
    area_code = c(40L, 206L, 51L),
    year = c(2015L, 2015L, 2015L)
  )
  base <- whep:::.add_reporting_polity_columns(keys)
  base[rep(seq_len(nrow(base)), length.out = n_rows), ] |>
    dplyr::mutate(value = seq_len(n_rows))
}

testthat::test_that("a re-keyed frame is resolved again, not kept", {
  # Bucket codes are fixed points, so an identity that no longer matches the
  # key it sits next to is one someone re-keyed: 40 (Chile) relabelled 231.
  carried <- .carried_frame(4L)
  carried$area_code <- 231L

  out <- whep:::.add_reporting_polity_columns(carried)
  testthat::expect_equal(unique(out$reporting_polity_code), "USA-1959-2025")
  testthat::expect_equal(unique(out$polity_area_code), 231L)
})

testthat::test_that("stale reporting polity columns are overwritten cleanly", {
  carried <- .carried_frame(4L)
  carried$reporting_polity_code <- "XXX-1900-2000"

  out <- whep:::.add_reporting_polity_columns(carried)
  testthat::expect_equal(
    sort(unique(out$reporting_polity_code)),
    c("CHL-1902-2025", "F51-1947-1993", "SUD-1956-2011")
  )
})

testthat::test_that("an incomplete carry re-resolves without warning", {
  # `bind_rows()` with rows the fold never saw leaves NA in the carried columns.
  # That is a gap, not a contradiction, so it is filled silently.
  carried <- .carried_frame(4L)
  carried$reporting_polity_code[2:3] <- NA_character_

  out <- testthat::expect_no_warning(
    whep:::.add_reporting_polity_columns(carried)
  )
  testthat::expect_false(any(is.na(out$reporting_polity_code)))
})

testthat::test_that("the status switch always re-resolves", {
  # `reporting_mapping_status` is not part of the carried set, so a run that
  # asks for it has to resolve rather than keep.
  withr::local_options(whep.polity_mapping_status = "status")
  out <- whep:::.add_reporting_polity_columns(.carried_frame(4L))
  testthat::expect_true("reporting_mapping_status" %in% names(out))
  testthat::expect_equal(
    unique(out$reporting_mapping_status[out$area_code == 51L]),
    "out_of_span"
  )
  # Area 206 ("Sudan (former)") ended in 2011 once unfolded, so 2015 is out_of_span.
  testthat::expect_equal(
    unique(out$reporting_mapping_status[out$area_code == 206L]),
    "out_of_span"
  )
})

# ---- Where the stop rule under-reaches (whep#863) ---------------------------

# The stop rule assumes a polity's `iso3_code` is COEXTENSIVE with its
# territory. Upstream publishes ten partitions where it is not: the parent keeps
# the ISO3 of one part, so the walk stops on the parent and never sees the other
# parts. `SRB-2006-2008` "Serbia (including Kosovo)" is the case whep#863 is
# named for; the largest by population is `SUD-1956-2011`, whose `SDN` excludes
# South Sudan.
#
# ASSERTED AGAINST THE PUBLISHED RELATION, not against a list: the expectation
# below is a census of the shipped snapshot, so a new partition of this shape
# arriving upstream becomes a test failure rather than a silent under-reach.
testthat::test_that(".successor_code_reuse censuses the lossy partitions", {
  census <- whep:::.successor_code_reuse()
  testthat::expect_setequal(
    census$polity_code,
    c(
      "BCM-1916-1961",
      # Updated for whep-polities@428ce0d4 (issue #1671): dead F248-1920-1991
      # is excluded from shipped polities; CHN-1800-1860, PAP-1800-1860, and
      # SAU-1924-2000 arrived with the split historical periods.
      "CHN-1800-1860",
      "CHN-1914-1921",
      "COL-1800-1830",
      "COL-1830-1903",
      "DEU-1871-1919",
      "F248-1947-1991",
      "KOR-1945-1948",
      # `MAN-1945-1950` "Manchuria (region, 1945-1950)": a subnational polity
      # keyed `MAN` whose container is China, so the walk from `CHN` never
      # reaches it (whep-polities#648, synced by the #1000 re-sync).
      "MAN-1945-1950",
      "NLD-1800-1830",
      "PAK-1949-1971",
      "PAP-1800-1860",
      "SAU-1924-2000",
      "SGP-1946-1963",
      "SRB-2006-2008",
      "SUD-1956-2011",
      "ZWE-1900-1953"
    )
  )
  serbia <- dplyr::filter(census, .data$polity_code == "SRB-2006-2008")
  testthat::expect_identical(serbia$iso3_code, "SRB")
  testthat::expect_identical(serbia$iso3_not_reached, "KOS")
  sudan <- dplyr::filter(census, .data$polity_code == "SUD-1956-2011")
  testthat::expect_identical(sudan$iso3_not_reached, "SSD")

  # Every row must really be a partition whose parent reuses a part's code, and
  # a temporal continuation (successors all carrying the parent's own ISO3) must
  # NOT be one.
  iso3 <- whep:::.polity_iso3_lookup()
  edges <- whep:::.polity_successor_edges()
  parts <- unname(iso3[edges[["SRB-2006-2008"]]])
  testthat::expect_true(all(c("SRB", "KOS") %in% parts))
  testthat::expect_false("SWE-1814-1905" %in% census$polity_code)
})

# THE LOSS IS SILENT AND IT IS NOT A MISSING EDGE. `SRB-2006-2008` publishes
# both parts, and the walk still returns only `SRB` -- even when the vocabulary
# carries `KOS` too. No warning, no `NA`, no abort: the caller gets a shorter
# non-empty answer and cannot tell.
testthat::test_that("the walk stops at Serbia-including-Kosovo either way", {
  vocab <- c("SRB", "MNE", "KOS")
  testthat::expect_identical(
    whep:::.polity_successor_edges()[["SRB-2006-2008"]],
    c("SRB-2008-2025", "KOS-2008-2025")
  )
  res <- whep:::.successor_iso3_map(c("SRB-2006-2008", "SCG-1992-2006"), vocab)
  testthat::expect_identical(res[["SRB-2006-2008"]], "SRB")
  testthat::expect_identical(res[["SCG-1992-2006"]], c("MNE", "SRB"))
})

# `.successor_stop_map()` is where the ISO3 codes come from, so a caller can ask
# WHICH polities a branch stopped on and cross them against the census above.
testthat::test_that(".successor_stop_map names the polities walked to", {
  stops <- whep:::.successor_stop_map(
    c("SCG-1992-2006", "BEL-1831-2025", "CEM-1800-2025"),
    c("SRB", "MNE", "BEL")
  )
  testthat::expect_setequal(
    stops[["SCG-1992-2006"]],
    c("MNE-2006-2025", "SRB-2006-2008")
  )
  # A polity already in the vocabulary stops on itself.
  testthat::expect_identical(stops[["BEL-1831-2025"]], "BEL-1831-2025")
  testthat::expect_identical(stops[["CEM-1800-2025"]], character(0))

  # and it must agree with the ISO3 map it backs
  iso3 <- whep:::.polity_iso3_lookup()
  testthat::expect_identical(
    sort(unique(unname(iso3[stops[["SCG-1992-2006"]]]))),
    whep:::.successor_iso3_map("SCG-1992-2006", c("SRB", "MNE", "BEL"))[[1]]
  )
})

testthat::test_that("shipped polities excludes dead rows and ships renames", {
  testthat::skip_if_not_installed("sf")
  p <- sf::st_drop_geometry(whep::polities)
  testthat::expect_false(any(p$wiki_status %in% c("retired", "superseded")))
  testthat::expect_equal(nrow(p), 1487L)
  testthat::expect_identical(
    attr(whep::polities, "upstream_identity_sha256"),
    "7be8375b8d5f87e93c89853dc28a271603084222119dff3fd6b6d6bdc155c327"
  )
  # Schema v3 geodesic WGS84 polygon area contract (whep-polities #600 / #755).
  has_geom <- p$has_geometry
  testthat::expect_true(all(
    p$polygon_area_source[has_geom] == "geodesic_wgs84"
  ))
  testthat::expect_true(all(is.na(p$polygon_area_source[!has_geom])))
  testthat::expect_false(anyNA(p$polygon_area_km2[has_geom]))
  testthat::expect_false(anyNA(p$computed_polygon_area_km2[has_geom]))
  testthat::expect_true(all(is.na(p$polygon_area_km2[!has_geom])))
  testthat::expect_true(all(is.na(p$computed_polygon_area_km2[!has_geom])))
  testthat::expect_equal(
    as.numeric(p$polygon_area_km2[has_geom]),
    p$computed_polygon_area_km2[has_geom]
  )

  unmapped <- attr(whep::polities, "faostat_unmapped_areas")
  testthat::expect_identical(unmapped$group_code_min, 5000L)
  testthat::expect_identical(unmapped$deliberate_area_codes, 351L)
  testthat::expect_identical(
    unmapped$subthreshold_group_codes,
    c(261L, 265L, 266L, 268L, 269L, 420L)
  )

  ren <- whep::polity_code_renames
  testthat::expect_s3_class(ren, "tbl_df")
  testthat::expect_equal(nrow(ren), 309L)
  testthat::expect_true(all(c("old_code", "new_code") %in% names(ren)))
  testthat::expect_false(anyNA(ren$old_code))
  testthat::expect_false(anyNA(ren$new_code))
})

testthat::test_that("shipped polities carries de76436a small-territory repairs", {
  testthat::skip_if_not_installed("sf")
  expected <- tibble::tribble(
    ~polity_code,     ~polygon_source,            ~polygon_feature_id, ~area_km2,
    "BMU-1684-1968",  "geoboundaries-6.0-adm0",   "BMU",               51.68,
    "BMU-1968-2025",  "geoboundaries-6.0-adm0",   "BMU",               51.68,
    "LIE-1800-2025",  "eurostat-gisco-countries", "LIE",               161.04,
    "NRU-1888-2025",  "eurostat-gisco-countries", "NRU",               20.93,
    "SYC-1903-2025",  "eurostat-gisco-countries", "SYC",               463.05,
    "VGB-1800-2025",  "eurostat-gisco-countries", "VGB",               153.75,
    "GIB-1800-2025",  "gadm-4.1-adm0",            "GIB",               7.15
  )
  got <- whep::polities |>
    sf::st_drop_geometry() |>
    dplyr::filter(.data$polity_code %in% expected$polity_code) |>
    dplyr::select(
      "polity_code",
      "polygon_source",
      "polygon_feature_id",
      "polygon_area_km2",
      "computed_polygon_area_km2"
    )
  joined <- dplyr::left_join(expected, got, by = "polity_code")

  testthat::expect_equal(nrow(got), nrow(expected))
  testthat::expect_identical(joined$polygon_source.y, joined$polygon_source.x)
  testthat::expect_identical(
    joined$polygon_feature_id.y,
    joined$polygon_feature_id.x
  )
  testthat::expect_equal(
    as.numeric(joined$polygon_area_km2),
    joined$area_km2,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    joined$computed_polygon_area_km2,
    joined$area_km2,
    tolerance = 1e-6
  )
})

testthat::test_that("shipped polities carries e106d404 enclaves, topology fixes, and edges", {
  testthat::skip_if_not_installed("sf")
  expected <- tibble::tribble(
    ~polity_code,         ~area_km2,
    "IND-XFP-1949-1954",  3147555.55,
    "IND-XPT-1954-1961",  3148075.78,
    "F77-1949-1990",       109254.59,
    "F78-1949-1990",       247662.71,
    "ITA-1947-2025",       300310.28,
    "PAP-1800-1860",        39211.92
  )
  got <- whep::polities |>
    sf::st_drop_geometry() |>
    dplyr::filter(.data$polity_code %in% expected$polity_code) |>
    dplyr::select(
      "polity_code",
      "has_geometry",
      "polygon_area_km2",
      "computed_polygon_area_km2"
    )
  joined <- dplyr::left_join(expected, got, by = "polity_code")

  testthat::expect_equal(nrow(got), nrow(expected))
  testthat::expect_true(all(joined$has_geometry))
  testthat::expect_equal(
    as.numeric(joined$polygon_area_km2),
    joined$area_km2,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    joined$computed_polygon_area_km2,
    joined$area_km2,
    tolerance = 1e-6
  )

  edges <- whep::polity_containment
  edge_keys <- paste(edges$member_code, edges$container_code, sep = "->")
  testthat::expect_true(all(
    c(
      "IND-XFP-1949-1954->IND-1949-2025",
      "IND-XPT-1954-1961->IND-1949-2025",
      "ESP-35-1927-2025->ICN-1800-2025",
      "ESP-38-1927-2025->ICN-1800-2025"
    ) %in%
      edge_keys
  ))
})

testthat::test_that("shipped polities carries 0d8dbab7 batch-4 polities, edges, and aliases", {
  testthat::skip_if_not_installed("sf")
  expected <- tibble::tribble(
    ~polity_code,          ~area_km2,
    "BCM-AB-1916-1961",       41452.50,
    "EBL-1949-1990",            407.79,
    "F228-XFTT-1921-1926", 16036124.60,
    "FAOF-1960-1961",       4623222.56,
    "FIU-1920-1924",             26.54,
    "IND-BRP-1886-1937",    3052930.88,
    "IND-BRP-1937-1947",    2386237.64,
    "IND-PST-1886-1947",    1836950.20,
    "MAR-E-1912-1925",        52342.84,
    "MAR-W-1912-1925",       297920.23,
    "NGA-LA-1954-1967",          72.96,
    "SOM-IS-1960-1961",      464316.24,
    "WEH-1898-1930",            752.32,
    "YEM-SHS-1913-1938",       1526.28
  )
  got <- whep::polities |>
    sf::st_drop_geometry() |>
    dplyr::filter(.data$polity_code %in% expected$polity_code) |>
    dplyr::select(
      "polity_code",
      "has_geometry",
      "polygon_area_km2",
      "computed_polygon_area_km2"
    )
  joined <- dplyr::left_join(expected, got, by = "polity_code")

  testthat::expect_equal(nrow(got), nrow(expected))
  testthat::expect_true(all(joined$has_geometry))
  testthat::expect_equal(
    as.numeric(joined$polygon_area_km2),
    joined$area_km2,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    joined$computed_polygon_area_km2,
    joined$area_km2,
    tolerance = 1e-6
  )

  edges <- whep::polity_containment
  edge_keys <- paste(edges$member_code, edges$container_code, sep = "->")
  testthat::expect_true(all(
    c(
      "IND-BRP-1886-1937->IND-1886-1893",
      "IND-BRP-1937-1947->IND-1937-1947",
      "IND-PST-1886-1947->IND-1937-1947",
      "HYD-1724-1948->IND-PST-1886-1947",
      "MMR-1885-2025->IND-BRP-1886-1937",
      "EBL-1949-1990->BRL-1949-1990",
      "F228-XFTT-1921-1926->F228-1921-1940",
      "SOM-IS-1960-1961->SOM-1960-2025",
      "SEN-1960-2025->FAOF-1960-1961",
      "MAR-W-1912-1925->MAR-1911-1956",
      "MAR-E-1912-1925->MAR-1911-1956",
      "NGA-LA-1954-1967->NGA-S-1914-1967",
      "BCM-AB-1916-1961->BCM-N-1916-1961",
      "WEH-1898-1930->CHN-1895-1913",
      "YEM-SHS-1913-1938->MKY-1918-1962"
    ) %in%
      edge_keys
  ))
  testthat::expect_false(any(
    c(
      "HYD-1724-1948->IND-1914-1937",
      "MMR-1885-2025->IND-1914-1937",
      "IND-JK-1846-1947->IND-1937-1947"
    ) %in%
      edge_keys
  ))

  aliases <- whep::polity_label_aliases
  alias_keys <- paste(
    aliases$source,
    aliases$source_label,
    aliases$polity_code,
    sep = "|"
  )
  testthat::expect_true(all(
    c(
      "whep-normalize|british india: princely states|IND-PST-1886-1947",
      "whep-normalize|germany: berlin east|EBL-1949-1990",
      "whep-normalize|french west africa (former)|FAOF-1960-1961",
      "whep-normalize|italian somaliland (former)|SOM-IS-1960-1961",
      paste0(
        "whep-normalize|ussr (excl far east, transcaucasia, turkestan)|",
        "F228-XFTT-1921-1926"
      )
    ) %in%
      alias_keys
  ))
})

testthat::test_that("shipped polities carries 91448e13 Saint Helena scope, edges, and corrections", {
  testthat::skip_if_not_installed("sf")
  shn_asc <- whep::polities |>
    sf::st_drop_geometry() |>
    dplyr::filter(.data$polity_code == "SHN-ASC-1922-2025")
  testthat::expect_equal(nrow(shn_asc), 1L)
  testthat::expect_true(shn_asc$has_geometry)
  testthat::expect_identical(shn_asc$polity_type, "territory")
  testthat::expect_equal(
    as.numeric(shn_asc$polygon_area_km2),
    222.32,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    shn_asc$computed_polygon_area_km2,
    222.32,
    tolerance = 1e-6
  )

  edges <- whep::polity_containment
  testthat::expect_equal(nrow(edges), 1804L)
  edge_keys <- paste(
    edges$member_code,
    edges$container_code,
    edges$start_year,
    edges$end_year,
    sep = "|"
  )
  testthat::expect_true(all(
    c(
      "SHN-1834-2025|SHN-ASC-1922-2025|1922|2025",
      "ASC-1815-2025|SHN-ASC-1922-2025|1922|2025",
      "SHN-ASC-1922-2025|SHN-RA-1938-2025|1938|2025"
    ) %in%
      edge_keys
  ))
  pair_keys <- paste(edges$member_code, edges$container_code, sep = "->")
  testthat::expect_false(any(
    c(
      "SHN-1834-2025->SHN-RA-1938-2025",
      "ASC-1815-2025->SHN-RA-1938-2025"
    ) %in%
      pair_keys
  ))

  aliases <- whep::polity_label_aliases
  alias_keys <- paste(
    aliases$source,
    aliases$source_label,
    aliases$polity_code,
    sep = "|"
  )
  testthat::expect_true(all(
    c(
      "fao1952|St Helena & Dependencies|SHN-ASC-1922-2025",
      "fao1952|St Helena, Ascension, Tristan da Cunha|SHN-RA-1938-2025",
      "fao1952|st helena|SHN-1834-2025"
    ) %in%
      alias_keys
  ))
  testthat::expect_false(
    "fao1952|St Helena & Dependencies|SHN-1834-2025" %in% alias_keys
  )

  corr <- whep::polity_label_item_corrections
  testthat::expect_equal(nrow(corr), 142L)
  shn_items <- c(
    "use total",
    "use land",
    "use agricultural area arable land orchards",
    "use builton wasteland"
  )
  shn_corr <- corr |>
    dplyr::filter(
      .data$source == "fao1952",
      .data$source_label == "St Helena",
      .data$year_start == 1946L,
      .data$year_end == 1946L
    )
  testthat::expect_setequal(shn_corr$item, shn_items)
  testthat::expect_true(all(shn_corr$polity_code == "SHN-RA-1938-2025"))

  testthat::expect_identical(
    whep::resolve_polity_label(
      c("St Helena & Dependencies", "St Helena & Dependencies"),
      source = "fao1952",
      year = c(1937L, 1951L)
    ),
    c("SHN-ASC-1922-2025", "SHN-ASC-1922-2025")
  )
  testthat::expect_identical(
    whep::resolve_polity_label(
      rep("St Helena", length(shn_items)),
      source = "fao1952",
      year = rep(1946L, length(shn_items)),
      item = shn_items
    ),
    rep("SHN-RA-1938-2025", length(shn_items))
  )
  testthat::expect_identical(
    whep::resolve_polity_label(
      "St Helena",
      source = "fao1952",
      year = 1946L,
      item = "cattle"
    ),
    "SHN-1834-2025"
  )
})

testthat::test_that("shipped polities carries b1506fa5 CShapes 2.0 rebinds and dependents", {
  testthat::skip_if_not_installed("sf")
  expected <- tibble::tribble(
    ~polity_code,         ~polygon_source, ~polygon_feature_id, ~area_km2,
    "MMR-1885-2025",      "cshapes-2.0",   "775",                666681.42,
    "NPL-1816-2025",      "cshapes-2.0",   "790",                147251.71,
    "NLD-1830-2025",      "cshapes-2.0",   "210",                 34869.28,
    "OMN-1856-2025",      "cshapes-2.0",   "698",                308702.32,
    "MMR-LWR-1885-1890",  "constructed",   "MMR-LWR-1885-1890",  222891.20,
    "BURIC-1934-1954",    "constructed",   "BURIC-1934-1954",   1402532.87,
    "HIM4-1913-2025",     "constructed",   "HIM4-1913-2025",    1318460.24
  )
  got_sf <- whep::polities |>
    dplyr::filter(.data$polity_code %in% expected$polity_code)
  got <- got_sf |>
    sf::st_drop_geometry() |>
    dplyr::select(
      "polity_code",
      "has_geometry",
      "polygon_source",
      "polygon_feature_id",
      "polygon_area_km2",
      "computed_polygon_area_km2"
    )
  joined <- dplyr::left_join(expected, got, by = "polity_code")

  testthat::expect_equal(nrow(got), nrow(expected))
  testthat::expect_true(all(joined$has_geometry))
  testthat::expect_true(all(sf::st_is_valid(got_sf)))
  testthat::expect_identical(joined$polygon_source.y, joined$polygon_source.x)
  testthat::expect_identical(
    joined$polygon_feature_id.y,
    joined$polygon_feature_id.x
  )
  testthat::expect_equal(
    as.numeric(joined$polygon_area_km2),
    joined$area_km2,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    joined$computed_polygon_area_km2,
    joined$area_km2,
    tolerance = 1e-6
  )
})

testthat::test_that("shipped polity_label_aliases carries 8b0e3247 fishstat colonial aliases", {
  aliases <- whep::polity_label_aliases
  testthat::expect_equal(nrow(aliases), 3527L)
  testthat::expect_identical(
    attr(aliases, "label_key", exact = TRUE),
    "qualifiers_kept"
  )

  expected <- tibble::tribble(
    ~source_label,                      ~year_start, ~year_end, ~polity_code,
    "Democratic Republic of the Congo", 1950L,       1959L,     "COD-1910-1960",
    "Lao People's Democratic Republic", 1950L,       1953L,     "LAO-1893-1954",
    "Libya",                            1950L,       1950L,     "LBY-1949-1951",
    "Malawi",                           1950L,       1952L,     "MWI-1891-1953",
    "Mali",                             1950L,       1959L,     "MLI-1944-1960",
    "Mauritania",                       1950L,       1959L,     "MRT-1944-1960",
    "Micronesia (Federated States of)", 1950L,       1977L,     "CAR-1945-1978",
    "Netherlands Antilles [former]",    1950L,       1960L,     "ANT-1816-1961",
    "Northern Mariana Islands",         1950L,       1985L,     "MNP-1899-1986",
    "Palau",                            1950L,       1952L,     "PLW-1914-1953",
    "Sudan [former]",                   1950L,       1955L,     "SUD-1934-1956",
    "Suriname",                         1950L,       1953L,     "SUR-1886-1954",
    "Togo",                             1950L,       1959L,     "FTO-1920-1960",
    "United Republic of Tanzania",      1950L,       1960L,     "TAN-1922-1964",
    "Western Sahara",                   1950L,       1957L,     "SWA-1912-1958",
    "Zambia",                           1950L,       1952L,     "NRH-1911-1953"
  )

  got <- aliases |>
    dplyr::filter(.data$source == "fishstat") |>
    dplyr::select("source_label", "year_start", "year_end", "polity_code") |>
    dplyr::arrange(.data$source_label, .data$year_start)

  testthat::expect_equal(got, expected, ignore_attr = "label_key")

  probes <- tibble::tribble(
    ~label,                                   ~year, ~expected_polity,
    "Democratic Republic of the Congo",       1955L, "COD-1910-1960",
    "United Republic of Tanzania",            1955L, "TAN-1922-1964",
    "Mali",                                   1955L, "MLI-1944-1960",
    "Sudan [former]",                         1953L, "SUD-1934-1956",
    "Micronesia (Federated States of)",       1977L, "CAR-1945-1978",
    "Northern Mariana Islands",               1985L, "MNP-1899-1986",
    "Malaysia",                               1955L, NA_character_,
    "Morocco",                                1953L, NA_character_,
    "Cameroon",                               1959L, NA_character_,
    "Somalia",                                1959L, NA_character_,
    "Ethiopia PDR [former]",                  1951L, NA_character_,
    "British Indian Ocean Territory [former]", 1960L, NA_character_,
    "Other NEI",                              1960L, NA_character_
  )
  resolved <- whep::resolve_polity_label(
    probes$label,
    source = "fishstat",
    year = probes$year,
    back_cast = FALSE
  )
  testthat::expect_identical(resolved, probes$expected_polity)
})

# Canonical region-attribute lookup parity (whep#1674) -----------------------

testthat::test_that(".area_region_attributes maps every crosswalk reporting area via polity_regions", {
  actual <- whep:::.area_region_attributes()
  expected_cols <- c(
    "area_code",
    "iso3c",
    "continent",
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "adb_region",
    "eu27",
    "food_loss_region",
    "gleam_region",
    "emep_core"
  )

  testthat::expect_s3_class(actual, "tbl_df")
  testthat::expect_identical(names(actual), expected_cols)
  testthat::expect_false(anyDuplicated(actual$area_code) > 0L)
  testthat::expect_false(anyNA(actual$area_code))
  testthat::expect_type(actual$eu27, "logical")
  testthat::expect_type(actual$emep_core, "logical")

  latest <- whep:::.current_area_lookup(include_unmapped = FALSE)
  testthat::expect_setequal(
    actual$area_code,
    c(as.integer(latest$area_code), 351L)
  )

  # China aggregate (351) inherits China's regional groupings with NA iso3c and
  # NA region_un_sub.
  chn_agg <- actual[actual$area_code == 351L, ]
  chn_row <- actual[actual$area_code == 41L, ]
  testthat::expect_true(is.na(chn_agg$iso3c))
  testthat::expect_true(is.na(chn_agg$region_un_sub))
  testthat::expect_identical(chn_agg$region, chn_row$region)
  testthat::expect_identical(chn_agg$region_hanpp, chn_row$region_hanpp)
})

testthat::test_that(".polity_region_attributes reads polity_regions directly with full parity", {
  by_reporting <- whep:::.polity_region_attributes()
  by_polity <- whep:::.polity_region_attributes(key = "polity_code")

  testthat::expect_s3_class(by_reporting, "tbl_df")
  testthat::expect_true("reporting_polity_code" %in% names(by_reporting))
  testthat::expect_true("polity_code" %in% names(by_polity))
  testthat::expect_identical(
    by_reporting$reporting_polity_code,
    by_polity$polity_code
  )
  testthat::expect_identical(
    by_polity$polity_code,
    whep::polity_regions$polity_code
  )
  testthat::expect_false(anyDuplicated(by_reporting$reporting_polity_code) > 0L)
  testthat::expect_false(anyNA(by_reporting$reporting_polity_code))

  # ROW-1850-2025 retains the canonical area_code == 999L attributes.
  row_pol <- by_reporting[
    by_reporting$reporting_polity_code == "ROW-1850-2025",
  ]
  row_area <- whep:::.area_region_attributes()
  row_area <- row_area[row_area$area_code == 999L, ]
  testthat::expect_identical(nrow(row_pol), 1L)
  testthat::expect_identical(row_pol$region_hanpp, row_area$region_hanpp)
  testthat::expect_identical(row_pol$region_un_sub, row_area$region_un_sub)
})

testthat::test_that("migrated region consumers match .area_region_attributes", {
  area_attrs <- whep:::.area_region_attributes()

  destiny <- whep:::.residue_destiny_regions()
  testthat::expect_identical(
    destiny,
    area_attrs[, c("area_code", "region_krausmann", "region_un_sub")]
  )

  ryr <- whep:::.ryr_region_map()
  testthat::expect_identical(
    ryr,
    area_attrs[, c("area_code", "region")]
  )

  sci <- whep:::.sci_crop_regions()
  testthat::expect_identical(
    sci,
    area_attrs[, c(
      "area_code",
      "region_krausmann",
      "region_hanpp",
      "region_un_sub"
    )]
  )

  eu_pr <- sort(unique(whep::polity_regions$iso3c[
    whep::polity_regions$eu27 %in% TRUE & !is.na(whep::polity_regions$iso3c)
  ]))
  testthat::expect_true(all(eu_pr %in% whep:::.eu27_flagged_iso3()))

  rk_vals <- sort(unique(stats::na.omit(whep::polity_regions$region_krausmann)))
  expected_hanpp <- whep::polity_regions$region_hanpp[
    match(rk_vals, whep::polity_regions$region_krausmann)
  ]
  testthat::expect_identical(
    whep:::.residue_recovery_region(rk_vals),
    expected_hanpp
  )
})

testthat::test_that("region attribute helpers validate cols argument", {
  testthat::expect_error(
    whep:::.area_region_attributes(cols = "not_a_region"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.area_region_attributes(cols = character(0)),
    "at least one"
  )
  testthat::expect_error(
    whep:::.polity_region_attributes(cols = "not_a_region"),
    class = "rlang_error"
  )
})

testthat::test_that("polity conflict helpers return tibbles", {
  testthat::expect_s3_class(.empty_conflict_frame(), "tbl_df")
  overlapping <- tibble::tibble(
    area_code = c(15L, 15L),
    polity_code = c("XXX-1900-1950", "XXX-1925-1950"),
    polity_start_year = c(1900L, 1925L),
    polity_end_year = c(1950L, 1950L)
  )
  testthat::expect_s3_class(
    .area_year_polity_conflicts(overlapping),
    "tbl_df"
  )
})


# ---- Unified year-aware ISO3 bridge (whep#680) ------------------------------

testthat::test_that(".iso3_year_area_bridge resolves SDN and ETH year-aware without aborting", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  # Raw FAOSTAT area_code space: SDN 2011->206, 2012->276; ETH 1992->62, 1993->238
  raw_br <- suppressWarnings(whep:::.iso3_year_area_bridge(
    years = c(1992L, 1993L, 2011L, 2012L),
    code_col = "area_code",
    collapse_pre_split = TRUE
  ))
  pick <- function(df, iso, yr) {
    df$area_code[df$iso3c == iso & df$year == yr]
  }
  testthat::expect_equal(pick(raw_br, "SDN", 2011L), 206L)
  testthat::expect_equal(pick(raw_br, "SDN", 2012L), 276L)
  testthat::expect_equal(pick(raw_br, "SSD", 2011L), 206L)
  testthat::expect_equal(pick(raw_br, "SSD", 2012L), 277L)
  testthat::expect_equal(pick(raw_br, "ETH", 1992L), 62L)
  testthat::expect_equal(pick(raw_br, "ETH", 1993L), 238L)
  testthat::expect_equal(pick(raw_br, "ERI", 1992L), 62L)
  testthat::expect_equal(pick(raw_br, "ERI", 1993L), 178L)

  # polity_area_code space under whep.unfold_predecessor_bucket = "all"
  pol_br <- suppressWarnings(whep:::.iso3_year_area_bridge(
    years = c(2011L, 2012L),
    code_col = "polity_area_code",
    collapse_pre_split = TRUE
  ))
  testthat::expect_equal(pick(pol_br, "SDN", 2011L), 206L)
  testthat::expect_equal(pick(pol_br, "SDN", 2012L), 276L)
  testthat::expect_equal(pick(pol_br, "SSD", 2011L), 206L)
  testthat::expect_equal(pick(pol_br, "SSD", 2012L), 277L)

  # Live (years = NULL) mode resolves to the current successor without aborting
  live_br <- suppressWarnings(whep:::.iso3_year_area_bridge(
    years = NULL,
    code_col = "polity_area_code"
  ))
  testthat::expect_equal(live_br$area_code[live_br$iso3c == "SDN"], 276L)
  testthat::expect_equal(live_br$area_code[live_br$iso3c == "SSD"], 277L)
  testthat::expect_equal(live_br$area_code[live_br$iso3c == "ETH"], 238L)
  testthat::expect_false(anyDuplicated(live_br$iso3c) > 0L)
})

testthat::test_that(".iso3_year_area_bridge aborts when two areas tie on last_year", {
  tied_cw <- tibble::tribble(
    ~area_code, ~area_iso3c, ~polity_area_code, ~polity_code,     ~map_year_end,
    900L,       "XXX",       900L,              "XXX-2000-2025",  2024L,
    901L,       "XXX",       901L,              "YYY-2000-2025",  2024L
  )
  testthat::expect_error(
    whep:::.iso3_year_area_bridge(years = NULL, crosswalk = tied_cw),
    class = "whep_ambiguous_iso3_area"
  )
  testthat::expect_error(
    whep:::.iso3_year_area_bridge(years = 2020L, crosswalk = tied_cw),
    class = "whep_ambiguous_iso3_area"
  )
})

testthat::test_that("polity_coverage_gaps preserves restricted provenance without selfref leak", {
  tbl <- tibble::tibble(
    area_code = c(51L, 51L, 51L, 238L, 238L),
    year = c(1990L, 2015L, 2015L, 1850L, 1850L),
    value = seq_len(5L),
    data_access = "restricted"
  ) |>
    whep::whep_carry_access()

  gaps <- whep::polity_coverage_gaps(tbl)
  testthat::expect_identical(whep::whep_data_access(gaps), "restricted")
  testthat::expect_null(attr(gaps, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(gaps$area_code, c(51L, 238L))
  testthat::expect_equal(gaps$n_rows, c(2L, 2L))
  testthat::expect_equal(
    gaps$gap_kind,
    c("polity_ended", "polity_not_started")
  )

  # Multi-row handover matches exact next-window start year.
  ho <- whep:::.polity_map_handover(
    area_code = c(50L, 50L, 203L, NA_integer_),
    map_year_start = c(1961L, 1975L, 1961L, 1961L),
    map_year_end = c(1974L, 2023L, 2023L, 2023L)
  )
  testthat::expect_equal(ho, c(1975, Inf, Inf, Inf))
})

# ---- Invariant audit and mechanical regression tests -----------------------

testthat::test_that("polity_coverage_gaps resolves polity_area_code and colliding names", {
  # Bug 1: code_column = "polity_area_code" (documented in @description) used
  # to crash inside `.add_polity_columns_dt()` because `polity_area_code` is
  # one of the mapped output columns dropped before resolution.
  pub <- tibble::tibble(
    polity_area_code = c(51L, 51L, 62L, 238L, 2L),
    year = c(1990L, 2015L, 1850L, 1850L, 2000L),
    value = seq_len(5L)
  )
  gaps_pub <- whep::polity_coverage_gaps(pub, code_column = "polity_area_code")
  testthat::expect_equal(gaps_pub$area_code, c(51L, 62L, 238L))
  testthat::expect_equal(gaps_pub$year, c(2015L, 1850L, 1850L))
  testthat::expect_equal(
    gaps_pub$gap_kind,
    c("polity_ended", "backcast_anchor", "polity_not_started")
  )
  testthat::expect_equal(gaps_pub$n_rows, c(1L, 1L, 1L))

  # Also works when both `area_code` and `polity_area_code` exist.
  both <- tibble::tibble(
    area_code = 2L,
    polity_area_code = 51L,
    year = 2015L
  )
  gaps_both <- whep::polity_coverage_gaps(
    both,
    code_column = "polity_area_code"
  )
  testthat::expect_equal(gaps_both$area_code, 51L)
  testthat::expect_equal(gaps_both$year, 2015L)

  # Swapped column names must never swap `area_code` and `year` values.
  swapped_a <- tibble::tibble(yr = 51L, area_code = 2015L)
  gaps_sa <- testthat::expect_no_warning(
    whep::polity_coverage_gaps(
      swapped_a,
      code_column = "yr",
      year_column = "area_code"
    )
  )
  testthat::expect_equal(gaps_sa$area_code, 51L)
  testthat::expect_equal(gaps_sa$year, 2015L)

  swapped_b <- tibble::tibble(year = 51L, area_code = 2015L)
  gaps_sb <- testthat::expect_no_warning(
    whep::polity_coverage_gaps(
      swapped_b,
      code_column = "year",
      year_column = "area_code"
    )
  )
  testthat::expect_equal(gaps_sb$area_code, 51L)
  testthat::expect_equal(gaps_sb$year, 2015L)

  # Collisions with internal columns (`n_rows`, `polity_code`,
  # `mapping_status`) must resolve cleanly.
  gaps_nc <- whep::polity_coverage_gaps(
    tibble::tibble(n_rows = c(51L, 51L), year = c(2015L, 2015L)),
    code_column = "n_rows"
  )
  testthat::expect_equal(gaps_nc$area_code, 51L)
  testthat::expect_equal(gaps_nc$n_rows, 2L)

  gaps_ny <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = 51L, n_rows = 2015L),
    year_column = "n_rows"
  )
  testthat::expect_equal(gaps_ny$area_code, 51L)
  testthat::expect_equal(gaps_ny$year, 2015L)

  gaps_pc <- whep::polity_coverage_gaps(
    tibble::tibble(polity_code = 51L, year = 2015L),
    code_column = "polity_code"
  )
  testthat::expect_equal(gaps_pc$area_code, 51L)
  testthat::expect_equal(gaps_pc$polity_code, "F51-1947-1993")

  gaps_ms <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = 51L, mapping_status = 2015L),
    year_column = "mapping_status"
  )
  testthat::expect_equal(gaps_ms$year, 2015L)

  # Identical code_column and year_column must abort cleanly.
  testthat::expect_error(
    whep::polity_coverage_gaps(
      tibble::tibble(x = 51L),
      code_column = "x",
      year_column = "x"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("polity_coverage_gaps validates arguments cleanly", {
  # Bug 2: invalid scalar arguments used to crash with base R errors or
  # silently misclassify gap_kind on NA backcast_anchor.
  ok_tbl <- tibble::tibble(area_code = c(51L, 1L), year = c(2015L, 1900L))

  testthat::expect_error(
    whep::polity_coverage_gaps(seq_len(3L)),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(NULL),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, code_column = NULL),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, code_column = character(0)),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, code_column = c("area_code", "year")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, year_column = character(0)),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, year_column = c("year", "x")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, backcast_anchor = NULL),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, backcast_anchor = NA_real_),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, backcast_anchor = NaN),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, backcast_anchor = c(1961L, 1970L)),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::polity_coverage_gaps(ok_tbl, backcast_anchor = "1961"),
    class = "rlang_error"
  )
})

testthat::test_that("polity_coverage_gaps strips selfref and preserves invariants across input classes", {
  # Bug 3: the no-year branch leaked `.internal.selfref` on every input.
  expected_cols <- c(
    "area_code",
    "year",
    "polity_code",
    "polity_name",
    "polity_start_year",
    "polity_end_year",
    "gap_kind",
    "n_rows"
  )

  # 0-row inputs (with and without year).
  empty_yr <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = integer(0), year = integer(0))
  )
  testthat::expect_s3_class(empty_yr, "tbl_df")
  testthat::expect_equal(nrow(empty_yr), 0L)
  testthat::expect_identical(names(empty_yr), expected_cols)
  testthat::expect_null(attr(empty_yr, ".internal.selfref", exact = TRUE))

  empty_no_yr <- whep::polity_coverage_gaps(
    tibble::tibble(area_code = integer(0))
  )
  testthat::expect_s3_class(empty_no_yr, "tbl_df")
  testthat::expect_equal(nrow(empty_no_yr), 0L)
  testthat::expect_identical(names(empty_no_yr), expected_cols)
  testthat::expect_null(attr(empty_no_yr, ".internal.selfref", exact = TRUE))

  # Restricted no-year input preserves provenance without selfref leak.
  rest_no_yr <- whep::whep_carry_access(
    tibble::tibble(area_code = c(51L, 2L), data_access = "restricted")
  )
  gaps_rny <- whep::polity_coverage_gaps(rest_no_yr)
  testthat::expect_identical(whep::whep_data_access(gaps_rny), "restricted")
  testthat::expect_null(attr(gaps_rny, ".internal.selfref", exact = TRUE))

  # data.table caller is never mutated and output has no selfref leak.
  dt_in <- data.table::data.table(
    area_code = c(51L, 51L, 2L),
    year = c(2015L, 2015L, 2000L)
  )
  dt_snap <- data.table::copy(dt_in)
  gaps_dt <- whep::polity_coverage_gaps(dt_in)
  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_null(attr(gaps_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(gaps_dt$n_rows, 2L)

  dt_noyr <- data.table::data.table(area_code = c(51L, 2L))
  dt_noyr_snap <- data.table::copy(dt_noyr)
  gaps_dt_ny <- whep::polity_coverage_gaps(dt_noyr)
  testthat::expect_identical(dt_noyr, dt_noyr_snap)
  testthat::expect_null(attr(gaps_dt_ny, ".internal.selfref", exact = TRUE))

  # grouped_df input returns ungrouped tibble with accurate row counts.
  grp_in <- dplyr::group_by(
    tibble::tibble(area_code = c(51L, 51L), year = c(2015L, 2015L)),
    .data$area_code
  )
  gaps_grp <- whep::polity_coverage_gaps(grp_in)
  testthat::expect_false(dplyr::is_grouped_df(gaps_grp))
  testthat::expect_equal(gaps_grp$n_rows, 2L)

  # sf input works with and without year without selfref leak.
  if (requireNamespace("sf", quietly = TRUE)) {
    sf_yr <- sf::st_sf(
      area_code = 51L,
      year = 2015L,
      geometry = sf::st_sfc(sf::st_point(c(0, 0)))
    )
    gaps_sf <- whep::polity_coverage_gaps(sf_yr)
    testthat::expect_equal(gaps_sf$area_code, 51L)
    testthat::expect_null(attr(gaps_sf, ".internal.selfref", exact = TRUE))

    sf_ny <- sf::st_sf(
      area_code = 51L,
      geometry = sf::st_sfc(sf::st_point(c(0, 0)))
    )
    gaps_sf_ny <- whep::polity_coverage_gaps(sf_ny)
    testthat::expect_equal(nrow(gaps_sf_ny), 0L)
    testthat::expect_null(attr(gaps_sf_ny, ".internal.selfref", exact = TRUE))
  }
})

testthat::test_that(".polity_crosswalk and .current_area_lookup guard flags and empty spans", {
  # Bug 4: NA include_unmapped crashed with base error; empty or all-NA
  # polity_end_year emitted a `max()` warning.
  testthat::expect_error(
    whep:::.polity_crosswalk(include_unmapped = NA),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_crosswalk(include_unmapped = c(TRUE, FALSE)),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.current_area_lookup(include_unmapped = NA),
    class = "rlang_error"
  )

  empty_cw <- data.table::as.data.table(whep::polity_area_crosswalk[0L, ])
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(empty_cw)
    },
    .package = "whep"
  )
  out_empty <- testthat::expect_no_warning(whep:::.current_area_lookup())
  testthat::expect_equal(nrow(out_empty), 0L)

  na_end_cw <- data.table::as.data.table(
    whep::polity_area_crosswalk[seq_len(2L), ]
  )
  na_end_cw[, polity_end_year := NA_integer_]
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(na_end_cw)
    },
    .package = "whep"
  )
  out_na_end <- testthat::expect_no_warning(whep:::.current_area_lookup())
  testthat::expect_equal(nrow(out_na_end), 2L)
})

testthat::test_that("dependency sovereign helpers accept tibbles, exclude NAs, and handle empty input", {
  # Bug 5: `.sovereign_by_polity()` and `.sovereign_by_prefix()` crashed on
  # tibble inputs and `.sovereign_by_polity()` leaked NA `polity_code` rows.
  b_tbl <- tibble::tibble(
    polity_code = c("A", NA_character_, "B"),
    legacy_polity_prefix = c("AAA", "BBB", NA_character_),
    area_iso3c = c("AAA", "BBB", NA_character_),
    area_code = c(1L, 2L, 3L)
  )
  sp <- whep:::.sovereign_by_polity(b_tbl)
  testthat::expect_equal(nrow(sp), 1L)
  testthat::expect_identical(sp$polity_code, "A")
  testthat::expect_identical(sp$sovereign_iso3c, "AAA")

  sx <- whep:::.sovereign_by_prefix(b_tbl)
  testthat::expect_equal(nrow(sx), 2L)
  testthat::expect_false(anyNA(sx$legacy_polity_prefix))
  testthat::expect_false(anyNA(sx$prefix_iso3c))

  # Caller data.table is never mutated.
  b_dt <- data.table::as.data.table(b_tbl)
  b_snap <- data.table::copy(b_dt)
  whep:::.sovereign_by_polity(b_dt)
  whep:::.sovereign_by_prefix(b_dt)
  testthat::expect_identical(b_dt, b_snap)

  # Shipped invariants: unique iso3c, no NAs, no self-maps.
  dep <- whep:::.dependency_sovereign_iso3()
  testthat::expect_gt(nrow(dep), 0L)
  testthat::expect_false(anyDuplicated(dep$iso3c) > 0L)
  testthat::expect_false(anyNA(dep$iso3c))
  testthat::expect_false(anyNA(dep$sovereign_iso3c))
  testthat::expect_true(all(dep$iso3c != dep$sovereign_iso3c))

  # Empty crosswalk produces 0 rows with zero warnings.
  empty_cw <- data.table::as.data.table(whep::polity_area_crosswalk[0L, ])
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(empty_cw)
    },
    .package = "whep"
  )
  dep_empty <- testthat::expect_no_warning(whep:::.dependency_sovereign_iso3())
  testthat::expect_equal(nrow(dep_empty), 0L)
})

testthat::test_that(".polity_join_end_year and .polity_join_start_year handle NA openness and length mismatches", {
  # Bug 6: NA `is_open` poisoned end bound to NA; mismatched lengths silently
  # recycled; empty `is_open` poisoned non-empty vectors to NA.
  testthat::expect_equal(
    whep:::.polity_join_end_year(
      c(1993L, 2025L),
      c(1992L, NA_integer_),
      c(FALSE, NA)
    ),
    c(1993, 2025)
  )
  testthat::expect_equal(
    whep:::.polity_join_end_year(integer(0), NA_integer_, logical(0)),
    numeric(0)
  )
  testthat::expect_equal(
    whep:::.polity_join_start_year(integer(0), NA_integer_),
    numeric(0)
  )

  testthat::expect_error(
    whep:::.polity_join_end_year(
      c(1993L, 2025L),
      c(1992L, 2024L),
      logical(0)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_join_end_year(
      c(1993L, 2000L, 2025L),
      c(1992L, 1999L, 2024L),
      c(TRUE, FALSE)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_join_end_year(
      c(1993L, 2000L, 2025L),
      c(1992L, 1999L),
      FALSE
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_join_start_year(
      c(1956L, 2011L, 2012L),
      c(NA_integer_, 2012L)
    ),
    class = "rlang_error"
  )
})

testthat::test_that(".polity_map_handover validates lengths and prevents self-handover or Inf grouping", {
  # Bug 7: mismatched lengths silently indexed out-of-bounds; inverted row
  # handed over to itself; Inf area codes grouped together.
  testthat::expect_error(
    whep:::.polity_map_handover(
      c(50L, 50L),
      c(1961L),
      c(1974L, 2023L)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_map_handover(
      c(50L, 50L),
      c(1961L, 1975L),
      c(1974L)
    ),
    class = "rlang_error"
  )

  # Inverted row (start 1980 > end 1970) must not hand over to itself; the
  # other row (1961..1965) still hands over to 1980.
  testthat::expect_equal(
    whep:::.polity_map_handover(
      c(50L, 50L),
      c(1980L, 1961L),
      c(1970L, 1965L)
    ),
    c(Inf, 1980)
  )

  # Non-finite numeric area codes are ignored, not grouped.
  testthat::expect_equal(
    whep:::.polity_map_handover(
      c(Inf, Inf, -Inf, -Inf),
      c(1961L, 1975L, 1961L, 1975L),
      c(1974L, 2023L, 1974L, 2023L)
    ),
    rep(Inf, 4L)
  )

  # 0-length and 3-window chain invariant.
  testthat::expect_equal(
    whep:::.polity_map_handover(integer(0), integer(0), integer(0)),
    numeric(0)
  )
  testthat::expect_equal(
    whep:::.polity_map_handover(
      c(50L, 50L, 50L),
      c(1991L, 1961L, 1975L),
      c(2023L, 1974L, 1990L)
    ),
    c(Inf, 1975, 1991)
  )
})

testthat::test_that(".open_polity_codes and .handed_over_polity_codes guard NAs, factors, and columns", {
  # Bug 8: NA polity_code leaked into `.open_polity_codes()`, factor
  # predecessor crashed `nzchar()`, and missing columns failed obscurely.
  p_na <- tibble::tibble(
    polity_code = c("A", NA_character_),
    start_year = c(1900L, 1900L),
    end_year = c(2025L, 2025L),
    successor = c(NA_character_, NA_character_),
    predecessor = c(NA_character_, NA_character_)
  )
  open_na <- whep:::.open_polity_codes(p_na)
  testthat::expect_identical(open_na, "A")
  testthat::expect_false(anyNA(open_na))

  p_fac <- tibble::tibble(
    polity_code = factor(c("A", "B")),
    start_year = c(1900L, 1950L),
    end_year = c(1950L, 2025L),
    successor = factor(c(NA, NA)),
    predecessor = factor(c(NA, "A"))
  )
  testthat::expect_identical(whep:::.handed_over_polity_codes(p_fac), "A")
  testthat::expect_identical(whep:::.open_polity_codes(p_fac), "B")

  # Missing required columns abort cleanly with rlang_error and no warnings.
  testthat::expect_error(
    testthat::expect_no_warning(
      whep:::.open_polity_codes(tibble::tibble(polity_code = "A"))
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    testthat::expect_no_warning(
      whep:::.handed_over_polity_codes(tibble::tibble(polity_code = "A"))
    ),
    class = "rlang_error"
  )

  # 0-row and all-NA logical periods return empty character vector cleanly.
  p_empty <- tibble::tibble(
    polity_code = character(0),
    start_year = integer(0),
    end_year = integer(0),
    successor = logical(0),
    predecessor = logical(0)
  )
  testthat::expect_identical(whep:::.open_polity_codes(p_empty), character(0))
})

testthat::test_that(".polity_gap_kind validates anchor and vector lengths", {
  # Bug 9: NULL/NA anchor silently corrupted output; mismatched lengths
  # recycled without aborting.
  testthat::expect_identical(
    whep:::.polity_gap_kind(integer(0), integer(0), 1961L, character(0)),
    character(0)
  )
  testthat::expect_identical(
    whep:::.polity_gap_kind(integer(0), integer(0), 1961L),
    character(0)
  )
  testthat::expect_error(
    whep:::.polity_gap_kind(c(1990L, 2000L), c(1995L, 1995L), NULL),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_gap_kind(c(1900L, 2000L), c(1995L, 1995L), NA_real_),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_gap_kind(
      c(1990L, 2000L, 2010L),
      c(1995L, 1995L),
      1961L
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_gap_kind(
      c(1950L, 1955L, 2000L),
      c(1960L, 1960L, 1995L),
      1961L,
      c("backcast_anchor", "out_of_span")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.polity_gap_kind(
      c(1990L, 2000L),
      c(1995L, 1995L),
      1961L,
      character(0)
    ),
    class = "rlang_error"
  )
})

testthat::test_that(".iso3_year_area_bridge preserves restricted provenance and handles edge inputs", {
  # Bug 10: restricted crosswalk lost provenance across all return paths;
  # Inf/overflow warned; NA flags crashed; data.table/NA cand leaked selfref
  # or produced ghost rows.
  rest_cw <- whep::whep_carry_access(
    tibble::tibble(
      area_code = c(1L, 2L, 203L),
      area_iso3c = c("AAA", "AAA", "ESP"),
      polity_area_code = c(1L, 2L, 203L),
      polity_code = c("P1", "P2", "ESP-1975-2025"),
      map_year_end = c(2010L, 2024L, 2024L),
      data_access = "restricted"
    )
  )
  live_r <- whep:::.iso3_year_area_bridge(years = NULL, crosswalk = rest_cw)
  testthat::expect_identical(whep::whep_data_access(live_r), "restricted")
  testthat::expect_null(attr(live_r, ".internal.selfref", exact = TRUE))

  yr_r <- whep:::.iso3_year_area_bridge(years = 2020L, crosswalk = rest_cw)
  testthat::expect_identical(whep::whep_data_access(yr_r), "restricted")
  testthat::expect_null(attr(yr_r, ".internal.selfref", exact = TRUE))

  empty_r <- whep:::.iso3_year_area_bridge(
    years = integer(0),
    crosswalk = rest_cw
  )
  testthat::expect_identical(whep::whep_data_access(empty_r), "restricted")
  testthat::expect_equal(nrow(empty_r), 0L)

  # Invalid boolean flags abort cleanly with rlang_error.
  testthat::expect_error(
    whep:::.iso3_year_area_bridge(include_unmapped = NA),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.iso3_year_area_bridge(prefer_canonical = NA),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.iso3_year_area_bridge(collapse_pre_split = NA),
    class = "rlang_error"
  )

  # Inf / int32-overflow / NaN in years and crosswalk codes emit zero warnings.
  br_inf <- testthat::expect_no_warning(
    whep:::.iso3_year_area_bridge(years = c(2020, Inf, -Inf, 3e9, NaN, NA))
  )
  testthat::expect_identical(unique(br_inf$year), 2020L)

  cw_inf <- tibble::tibble(
    area_code = c(203, Inf, 3e9),
    area_iso3c = c("ESP", "AAA", "BBB"),
    polity_area_code = c(203, Inf, 3e9),
    polity_code = c("P1", "P2", "P3"),
    map_year_end = c(2024, 2024, 2024)
  )
  br_cw_inf <- testthat::expect_no_warning(
    whep:::.iso3_year_area_bridge(years = NULL, crosswalk = cw_inf)
  )
  testthat::expect_equal(nrow(br_cw_inf), 1L)
  testthat::expect_identical(br_cw_inf$iso3c, "ESP")

  # `.iso3_bridge_filter_canon()` must not generate NA ghost rows when
  # `is_canonical` contains NA.
  cand_na_canon <- tibble::tibble(
    iso3c = c("AAA", "AAA"),
    area_code = c(1L, 2L),
    is_canonical = c(FALSE, NA),
    last_year = c(2024, 2024)
  )
  fc <- whep:::.iso3_bridge_filter_canon(cand_na_canon)
  testthat::expect_false(anyNA(fc$iso3c))
  testthat::expect_equal(fc$area_code, c(1L, 2L))

  # `.iso3_bridge_resolve_live()` on data.table returns tibble without selfref,
  # and ignores NA iso3c rows instead of emitting duplicate NA rows.
  cand_dt <- data.table::data.table(
    iso3c = c("AAA", "AAA", "BBB"),
    area_code = c(1L, 2L, 3L),
    is_canonical = c(TRUE, TRUE, TRUE),
    last_year = c(2010, 2024, 2024)
  )
  rl_dt <- whep:::.iso3_bridge_resolve_live(cand_dt)
  testthat::expect_s3_class(rl_dt, "tbl_df")
  testthat::expect_null(attr(rl_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(rl_dt$area_code[rl_dt$iso3c == "AAA"], 2L)

  cand_na_iso <- tibble::tibble(
    iso3c = c(NA_character_, NA_character_, "AAA"),
    area_code = c(1L, 2L, 3L),
    is_canonical = c(TRUE, TRUE, TRUE),
    last_year = c(2020, 2024, 2024)
  )
  rl_na <- whep:::.iso3_bridge_resolve_live(cand_na_iso)
  testthat::expect_false(anyNA(rl_na$iso3c))
  testthat::expect_identical(rl_na$iso3c, "AAA")

  ry_na <- whep:::.iso3_bridge_resolve_years(
    tibble::tibble(
      iso3c = c(NA_character_, "AAA"),
      area_code = c(1L, 3L),
      is_canonical = c(TRUE, TRUE),
      last_year = c(2024, 2024)
    ),
    2020L
  )
  testthat::expect_false(anyNA(ry_na$iso3c))
  testthat::expect_identical(ry_na$iso3c, "AAA")
})

testthat::test_that(".apply_pre_split_collapse handles NA year, NA cand iso3c, and multi-era splits", {
  # Bug 11: NA year crashed `if (any(hit))`; NA in `cand$iso3c` caused false
  # positive collapse; multi-era splits only saw first match.
  out_na_yr <- tibble::tibble(
    iso3c = c("SSD", "SDN"),
    year = c(NA_integer_, 2011L),
    area_code = c(277L, 206L)
  )
  cand_sdn <- tibble::tibble(
    iso3c = c("SDN", "SDN", "SSD"),
    area_code = c(206L, 276L, 277L),
    is_canonical = c(TRUE, TRUE, TRUE),
    last_year = c(2011, 2024, 2024)
  )
  res_na_yr <- whep:::.apply_pre_split_collapse(out_na_yr, cand_sdn)
  testthat::expect_equal(res_na_yr$area_code, c(277L, 206L))

  # Single SDN candidate (206) plus an unrelated NA iso3c must NOT trigger
  # collapse for SSD.
  out_ssd <- tibble::tibble(iso3c = "SSD", year = 2010L, area_code = 277L)
  cand_with_na <- tibble::tibble(
    iso3c = c("SDN", NA_character_, "SSD"),
    area_code = c(206L, 999L, 277L),
    is_canonical = c(TRUE, TRUE, TRUE),
    last_year = c(2011, 2024, 2024)
  )
  res_no_fp <- whep:::.apply_pre_split_collapse(out_ssd, cand_with_na)
  testthat::expect_equal(res_no_fp$area_code, 277L)

  # Multi-era sibling split resolves each year to the earliest-ending active
  # predecessor deterministically.
  fake_splits <- tibble::tribble(
    ~pred_area, ~pred_iso3, ~pred_last, ~succ_area, ~succ_iso3, ~succ_first,
    100L,       "AAA",      1990L,      101L,       "AAA",      1991L,
    100L,       "AAA",      1990L,      200L,       "BBB",      1991L,
    101L,       "AAA",      2005L,      102L,       "AAA",      2006L,
    101L,       "AAA",      2005L,      200L,       "BBB",      2006L
  )
  testthat::local_mocked_bindings(
    .predecessor_successor_areas = function(...) fake_splits,
    .package = "whep"
  )
  cand_multi <- tibble::tibble(
    iso3c = c("AAA", "AAA", "AAA", "BBB"),
    area_code = c(100L, 101L, 102L, 200L),
    is_canonical = rep(TRUE, 4L),
    last_year = c(1990, 2005, 2024, 2024)
  )
  out_multi <- tibble::tibble(
    iso3c = rep("BBB", 3L),
    year = c(1985L, 2000L, 2010L),
    area_code = rep(200L, 3L)
  )
  res_multi <- whep:::.apply_pre_split_collapse(out_multi, cand_multi)
  testthat::expect_equal(res_multi$area_code, c(100L, 101L, 200L))
})

testthat::test_that(".predecessor_successor_areas trims delimiters, carries access, and handles Inf/missing cols", {
  # Bug 12: spaces before `;` dropped edges; restricted provenance was lost;
  # Inf/overflow crashed or emitted NA ghost rows; missing periods columns
  # emitted warnings.
  cw_ws <- tibble::tribble(
    ~area_code, ~area_iso3c, ~polity_code, ~map_year_start, ~map_year_end,
    10L,        "AAA",       "P1",         1961L,           1990L,
    11L,        "BBB",       "P2",         1991L,           2024L,
    12L,        "CCC",       "P3",         1991L,           2024L
  )
  per_ws <- tibble::tribble(
    ~polity_code, ~successor,    ~predecessor,
    "P1",         " P2 ; P3 ",   NA_character_,
    "P2",         NA_character_, " P1 ",
    "P3",         NA_character_, " P1 "
  )
  res_ws <- whep:::.predecessor_successor_areas(cw_ws, per_ws)
  testthat::expect_equal(nrow(res_ws), 2L)
  testthat::expect_setequal(res_ws$succ_area, c(11L, 12L))

  # Restricted provenance preserved from either crosswalk or periods.
  cw_rest <- whep::whep_carry_access(
    dplyr::mutate(cw_ws, data_access = "restricted")
  )
  res_r1 <- whep:::.predecessor_successor_areas(cw_rest, per_ws)
  testthat::expect_identical(whep::whep_data_access(res_r1), "restricted")

  per_rest <- whep::whep_carry_access(
    dplyr::mutate(per_ws, data_access = "restricted")
  )
  res_r2 <- whep:::.predecessor_successor_areas(cw_ws, per_rest)
  testthat::expect_identical(whep::whep_data_access(res_r2), "restricted")

  # Inf / overflow in crosswalk emits zero warnings, never crashes, and never
  # produces NA ghost rows.
  cw_inf_only <- tibble::tribble(
    ~area_code, ~area_iso3c, ~polity_code, ~map_year_start, ~map_year_end,
    10,         "AAA",       "P1",         1961,            Inf,
    11,         "BBB",       "P2",         1991,            2024
  )
  res_inf_only <- testthat::expect_no_warning(
    whep:::.predecessor_successor_areas(cw_inf_only, per_ws)
  )
  testthat::expect_equal(nrow(res_inf_only), 0L)

  cw_inf_mix <- tibble::tribble(
    ~area_code, ~area_iso3c, ~polity_code, ~map_year_start, ~map_year_end,
    10,         "AAA",       "P1",         1961,            1990,
    11,         "BBB",       "P2",         1991,            2024,
    12,         "CCC",       "P3",         1961,            Inf,
    13,         "DDD",       "P4",         1991,            2024
  )
  per_mix <- tibble::tribble(
    ~polity_code, ~successor,    ~predecessor,
    "P1",         "P2",          NA_character_,
    "P3",         "P4",          NA_character_
  )
  res_inf_mix <- testthat::expect_no_warning(
    whep:::.predecessor_successor_areas(cw_inf_mix, per_mix)
  )
  testthat::expect_equal(nrow(res_inf_mix), 1L)
  testthat::expect_false(anyNA(res_inf_mix$pred_area))

  # Missing required columns in periods return empty cleanly with no warnings.
  res_bad_per <- testthat::expect_no_warning(
    whep:::.predecessor_successor_areas(
      cw_ws,
      tibble::tibble(successor = "P2", predecessor = "P1")
    )
  )
  testthat::expect_equal(nrow(res_bad_per), 0L)
})

testthat::test_that(".iso3c_year_to_area_code enforces length recycling and avoids overflow warnings", {
  # Bug 13: length-1 iso3c with length-3 all-NA year returned length 1;
  # mismatched lengths silently recycled with warning; Inf/overflow warned.
  res_all_na <- whep:::.iso3c_year_to_area_code(
    "SDN",
    c(NA_integer_, NA_integer_, NA_integer_)
  )
  testthat::expect_identical(res_all_na, rep(NA_integer_, 3L))

  res_scalar_iso <- whep:::.iso3c_year_to_area_code(
    "SDN",
    c(2010L, 2011L, 2012L)
  )
  testthat::expect_equal(length(res_scalar_iso), 3L)

  res_empty_scalar <- whep:::.iso3c_year_to_area_code(character(0), 2020L)
  testthat::expect_identical(res_empty_scalar, integer(0))

  testthat::expect_error(
    whep:::.iso3c_year_to_area_code(c("SDN", "SSD", "ETH"), c(2011L, 2012L)),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.iso3c_year_to_area_code(c("SDN", "SSD"), integer(0)),
    class = "rlang_error"
  )

  res_inf <- testthat::expect_no_warning(
    whep:::.iso3c_year_to_area_code(
      c("ESP", "DEU", "FRA"),
      c(2020, Inf, 3e9)
    )
  )
  testthat::expect_identical(res_inf, c(203L, NA_integer_, NA_integer_))
})

testthat::test_that(".area_region_attributes keeps area_code 351 unique and handles empty crosswalk", {
  # Bug 14: area_code 351 was unconditionally appended even if already present
  # in `.current_area_lookup()`, creating duplicate keys.
  cw_351 <- data.table::as.data.table(whep::polity_area_crosswalk)
  cw_351[area_code == 351L, polity_code := "CHN-1950-2025"]
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(cw_351)
    },
    .package = "whep"
  )
  ar_351 <- whep:::.area_region_attributes()
  testthat::expect_equal(sum(ar_351$area_code == 351L), 1L)
  testthat::expect_false(anyDuplicated(ar_351$area_code) > 0L)

  # Empty crosswalk emits zero warnings.
  empty_cw <- data.table::as.data.table(whep::polity_area_crosswalk[0L, ])
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(empty_cw)
    },
    .package = "whep"
  )
  ar_empty <- testthat::expect_no_warning(whep:::.area_region_attributes())
  testthat::expect_equal(ar_empty$area_code, 351L)
})
