# The area-to-polity mapping comes from upstream, not from string surgery.
#
# `whep-polities` publishes `faostat_area_polity_map.csv` -- 281 rows over 228
# FAOSTAT area codes, each with the year span it applies to and a `match_route`
# recording how it was decided. This package used to ignore it and infer the same
# mapping from the polity code STRING via `sub("-.*", "", polity_code)`, which is
# a different question with different answers. These tests pin the properties that
# distinguish the two, so a regression to inference fails here rather than moving
# published numbers quietly.

testthat::test_that("only the expected areas fall back to prefix inference", {
  # PINNED so the list can only shrink deliberately. Every area here is one the
  # upstream map does not cover, so its polity is inferred rather than declared.
  # All seven are statistical constructs rather than territories: 351 is the
  # FAOSTAT "China" aggregate, deliberately left unmapped so it cannot
  # double-count its own components, and 901-906 are the regional "Other" buckets
  # that resolve to WHEP's own regional aggregate polities.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  fallback <- sort(unique(cw$area_code[
    cw$mapping_source == "prefix_fallback" & !is.na(cw$area_code)
  ]))

  testthat::expect_equal(
    fallback,
    c(
      24L,
      30L,
      31L,
      34L,
      43L,
      92L,
      111L,
      139L,
      152L,
      232L,
      242L,
      252L,
      254L,
      260L,
      351L,
      901L,
      902L,
      903L,
      904L,
      905L,
      906L,
      999L
    )
  )
})

testthat::test_that("mapping_source accounts for every crosswalk row", {
  cw <- as.data.frame(whep::polity_area_crosswalk)
  testthat::expect_setequal(
    unique(cw$mapping_source),
    c("upstream_map", "prefix_outside_map", "prefix_fallback")
  )
  # The map is the authority for the FAOSTAT era: all 244 mapped areas land
  # directly in `upstream_map` now that Rest-of-World folding is retired.
  mapped_areas <- unique(cw$area_code[cw$mapping_source == "upstream_map"])
  testthat::expect_gte(length(mapped_areas), 244L)

  from_map <- cw$mapping_source == "upstream_map"
  testthat::expect_true(all(!is.na(cw$map_match_route[from_map])))
  testthat::expect_true(all(is.na(cw$map_match_route[!from_map])))
  testthat::expect_setequal(
    unique(cw$map_match_route[from_map]),
    c(
      "iso-equal",
      "registry",
      "manual-route",
      "manual-replace",
      "manual-territory"
    )
  )
  # All 303 upstream map rows (248 + 55 former fabio_row_promoted) land in
  # `upstream_map` with whep-polities@428ce0d4.
  testthat::expect_equal(sum(cw$mapping_source == "upstream_map"), 303L)
})

testthat::test_that("every upstream map row reaches the crosswalk once", {
  cw <- as.data.frame(whep::polity_area_crosswalk)
  from_map <- cw[cw$mapping_source == "upstream_map", ]

  testthat::expect_equal(
    anyDuplicated(paste(from_map$area_code, from_map$polity_code)),
    0L
  )
  # Permanently unfolded: zero reporting areas fold into another code.
  coded <- cw[!is.na(cw$area_code), ]
  testthat::expect_equal(
    sum(coded$area_code != coded$polity_area_code),
    0L
  )
})

testthat::test_that("the map's spans partition each area's reporting years", {
  # The spans are INCLUSIVE on both ends, which is what makes an area's periods
  # contiguous rather than overlapping. Read as exclusive they would leave a
  # one-year hole at every transition, so this is the assertion that would fail if
  # the convention were ever mixed up.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  cw <- cw[cw$mapping_source == "upstream_map", ]
  cw <- cw[order(cw$area_code, cw$map_year_start), ]

  same_area <- c(FALSE, diff(cw$area_code) == 0L)
  previous_end <- c(NA_integer_, utils::head(cw$map_year_end, -1L))
  gap <- cw$map_year_start[same_area] - previous_end[same_area]

  testthat::expect_gt(length(gap), 40L)
  testthat::expect_equal(unique(gap), 1L)
  testthat::expect_true(all(cw$map_year_end >= cw$map_year_start))

  # And every span lies inside the validity of the polity it names, which is the
  # other half of the same check: `polity_end_year` is EXCLUSIVE while
  # `map_year_end` is inclusive, so a span may end on the polity's end year.
  testthat::expect_true(all(cw$map_year_start >= cw$polity_start_year))
  testthat::expect_true(all(cw$map_year_end <= cw$polity_end_year))
})

testthat::test_that("prefix inference cannot reach a non-canonical code", {
  # `sub("-.*", "")` turns `MMR-LWR-1852-1885` into `MMR`, which is not that
  # polity's family but the family of the entity it sat inside. Five polities
  # carry the four-part shape and every one of them used to enter the crosswalk
  # through that collapse. Inference must not reach them at all.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  codes <- unique(cw$polity_code[!is.na(cw$polity_code)])
  non_canonical <- codes[!grepl("^[^-]+-[0-9]{4}-[0-9]{4}$", codes)]

  # Seven with whep-polities@428ce0d4 (SHN-RA-1938-2025 added via
  # fabio_row_promoted), all named by the upstream map and never by prefix
  # inference.
  testthat::expect_setequal(
    non_canonical,
    c(
      "CYP-RA-1975-2025",
      "IDN-XTL-1976-2002",
      "ISR-RA-1967-2025",
      "PAK-WP-1949-1971",
      "SCG-XK-1999-2006",
      "SHN-RA-1938-2025",
      "SRB-XK-2006-2008"
    )
  )
  testthat::expect_true(all(
    cw$mapping_source[cw$polity_code %in% non_canonical] %in%
      c("upstream_map", "fabio_row_promoted")
  ))

  # Three of the five were typed `subnational`. The three that remain are named
  # explicitly by the upstream map, each covering the whole of what the FAOSTAT
  # area reported in those years: Burundi and Rwanda for 1961, while both were
  # part of Ruanda-Urundi, and Singapore for 1963-1964, inside Malaysia. They are
  # curated decisions, not prefix accidents, so they are pinned rather than
  # excluded -- and every one of them must come from the map.
  subnational <- cw[
    !is.na(cw$polity_type) & cw$polity_type == "subnational",
  ]
  testthat::expect_setequal(
    unique(subnational$polity_code),
    c(
      "BDI-1922-1962",
      "RWA-1922-1962",
      "SGP-1963-1965",
      "CYP-RA-1975-2025",
      "IDN-XTL-1976-2002",
      "ISR-RA-1967-2025",
      "PAK-WP-1949-1971",
      "SCG-XK-1999-2006",
      "SRB-XK-2006-2008"
    )
  )
  testthat::expect_true(all(subnational$mapping_source == "upstream_map"))
})

testthat::test_that("the map fixes the resolutions the prefix got wrong", {
  # Each of these is a measured before/after against the same polities vintage.
  mapped <- tibble::tibble(
    area_code = c(15L, 72L, 72L, 248L, 206L, 181L),
    year = c(1961L, 1970L, 1990L, 1980L, 1970L, 1962L)
  ) |>
    add_polity_code()

  # Belgium-Luxembourg: prefix `BLX` reached both `BLX-1850-1999` and
  # `BLX-1921-1999` and the tie-break picked the later start.
  testthat::expect_equal(mapped$polity_code[1], "BLX-1850-1999")
  # Djibouti resolved to NOTHING: no prefix derived from `DJI` reaches `FRS`.
  testthat::expect_equal(mapped$polity_code[2], "FRS-1884-1977")
  testthat::expect_equal(mapped$polity_code[3], "FRS-1977-2025")
  # Yugoslavia: `F248-1920-1991` is retired upstream.
  testthat::expect_equal(mapped$polity_code[4], "F248-1947-1991")
  # Sudan (former) stood in on post-secession Sudan; Southern Rhodesia was
  # unreachable because its period carries a different prefix from the area ISO3.
  testthat::expect_equal(mapped$polity_code[5], "SUD-1956-2011")
  testthat::expect_equal(mapped$polity_code[6], "SRH-1953-1964")
})

testthat::test_that("area 52 keeps pre-1991 coverage without a prefix collapse", {
  # `AZE-SSR-1920-1991` used to reach the crosswalk ONLY through the prefix
  # collapse, and it was the sole reason area 52 had any pre-1991 answer. It is
  # gone, and no row is dropped: a pre-1992 area-52 row still resolves, flagged
  # `out_of_span` because FAOSTAT reports area 52 only from 1992 (its own data
  # for earlier years is filed under area 228, the USSR). That is the honest
  # answer -- upstream would have to add a pre-1992 span for area 52 to make it a
  # period hit, and this package no longer invents one.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  testthat::expect_false("AZE-SSR-1920-1991" %in% cw$polity_code)

  mapped <- tibble::tibble(area_code = c(52L, 52L), year = c(1970L, 2000L)) |>
    add_polity_code()
  testthat::expect_false(any(is.na(mapped$polity_code)))
  testthat::expect_equal(mapped$mapping_status, c("out_of_span", "matched"))
})

testthat::test_that("no FABIO Rest-of-World fold rows survive in the crosswalk", {
  cw <- as.data.frame(whep::polity_area_crosswalk)
  testthat::expect_equal(sum(cw$mapping_source == "fabio_row_fold"), 0L)
  testthat::expect_equal(sum(cw$mapping_source == "fabio_row_promoted"), 0L)
  testthat::expect_equal(sum(cw$mapping_source == "whep_bucket_aggregate"), 0L)
  for (area in c(212L, 154L, 209L, 153L, 69L, 299L)) {
    rows <- cw[cw$area_code %in% area, ]
    testthat::expect_true(all(rows$polity_area_code == area))
    testthat::expect_true("upstream_map" %in% rows$mapping_source)
  }
})

testthat::test_that("mapping_status and mapping_source are read as a pair", {
  cw <- as.data.frame(whep::polity_area_crosswalk)
  testthat::expect_false(any(is.na(cw$mapping_source)))

  matched_sources <- unique(cw$mapping_source[cw$mapping_status == "matched"])
  testthat::expect_setequal(
    matched_sources,
    c("upstream_map", "prefix_outside_map", "prefix_fallback")
  )

  pair <- table(cw$mapping_status, cw$mapping_source)
  testthat::expect_equal(pair["matched", "upstream_map"], 283L)
  testthat::expect_equal(pair["matched", "prefix_outside_map"], 263L)
  testthat::expect_equal(pair["matched", "prefix_fallback"], 9L)
  testthat::expect_equal(sum(cw$mapping_status == "manual"), 35L)
  testthat::expect_equal(pair["manual", "upstream_map"], 20L)
  testthat::expect_setequal(
    cw$area_code[cw$mapping_status == "unmapped"],
    c(24L, 30L, 31L, 34L, 92L, 111L, 139L, 152L, 232L, 242L, 252L, 254L, 351L)
  )
})

testthat::test_that("a row with no reporting area is labelled as one", {
  # `not_a_reporting_area` used to be documented and ship on ZERO rows: it sat
  # BELOW `matched` in the build's `case_when`, so it could only fire for a row
  # with neither an `area_code` nor a `polity_code`, and no such row exists.
  # The rows it was written for -- Aland, Saint Barthelemy, Guernsey, Jersey,
  # the Isle of Man and Sint Maarten, which `regions_full` carries without a
  # FAOSTAT code, plus the six regional aggregate polities -- all match a polity
  # and so shipped as `matched`, indistinguishable from a real area mapping.
  #
  # The count is one row per territory-and-polity-PERIOD, not per territory:
  # Aland answers to three Finnish periods and Saint Barthelemy to three French
  # ones, Guernsey, Jersey and the Isle of Man to two British ones each, and
  # the six aggregates to one apiece. That is 18, and Sint Maarten brings the
  # nineteenth. It used to bring two: until the 2026-08-25 whep-polities
  # re-sync it had no polity of its own and fell back to BOTH Dutch periods
  # (`NLD-1800-1830` and `NLD-1830-2025`), where it now resolves to the single
  # `SXM-2010-2025` upstream minted for it. Six territories still, one row
  # fewer, and the `area_iso3c` set below is unchanged -- which is how to tell
  # this apart from a territory going missing.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  no_area <- cw[cw$mapping_status == "not_a_reporting_area", ]

  #
  # 17 -> 19 with whep-polities@428ce0d4 (issue #1671): Finland split into
  # five historical periods, giving Aland (ALA) two additional rows.
  testthat::expect_equal(nrow(no_area), 19L)
  # The label means exactly one thing, in both directions.
  testthat::expect_equal(
    which(cw$mapping_status == "not_a_reporting_area"),
    which(is.na(cw$area_code))
  )
  # And these rows are unjoinable, which is why the distinction is worth
  # publishing: no consumer keyed on either area column can reach them.
  testthat::expect_true(all(is.na(no_area$polity_area_code)))
  testthat::expect_true(all(is.na(no_area$fabio_code)))
  testthat::expect_true(all(!is.na(no_area$mapping_note)))
  testthat::expect_setequal(
    stats::na.omit(no_area$area_iso3c),
    c("ALA", "BLM", "GGY", "IMN", "JEY", "SXM")
  )
})

testthat::test_that("prefix inference never contradicts the upstream map", {
  # The second question #544 wanted answerable by filtering: is any area whose
  # two branches DISAGREE resolved by the weaker one? The build drops a
  # prefix-derived period whose years overlap any span the map declares for that
  # area, so the answer must be none -- and this asserts it on the shipped table
  # instead of trusting the build comment. 95 areas carry rows from both
  # branches, so the check has something to bite on.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  curated <- cw[cw$mapping_source == "upstream_map", ]
  inferred <- cw[
    cw$mapping_source %in%
      c("prefix_outside_map", "prefix_fallback") &
      !is.na(cw$area_code),
  ]

  testthat::expect_gte(
    length(intersect(curated$area_code, inferred$area_code)),
    95L
  )

  clash <- merge(
    inferred[, c(
      "area_code",
      "polity_code",
      "polity_start_year",
      "polity_end_year"
    )],
    curated[, c("area_code", "map_year_start", "map_year_end")],
    by = "area_code"
  )
  # `polity_end_year` is EXCLUSIVE, `map_year_end` INCLUSIVE.
  overlapping <- clash[
    clash$polity_start_year <= clash$map_year_end &
      clash$polity_end_year - 1L >= clash$map_year_start,
  ]

  testthat::expect_equal(nrow(overlapping), 0L)
})

testthat::test_that("no area is handed a polity owned outside its own fold", {
  # The test above asks the SAME-AREA question, and that is exactly the blind
  # spot #741 lived in: it joins the inferred rows to the curated ones
  # `by = "area_code"`, so a candidate is only ever tested against its own
  # area's map span. Nothing asked whether the map had already given that
  # polity somewhere else. `ETH-1993-2025` starts in 1993, which is not
  # `<= 1992`, so it was not shadowed for area 62; `ETH-1952-1993` ends
  # (exclusively) in 1993, so `1992 >= 1993` is false and it was not shadowed
  # for area 238. Each slipped past the other's test, so area 62 held the
  # polity 238 owns and area 238 held the polity 62 owns.
  #
  # THE ONE LEGITIMATE CROSS-AREA CLAIM IS THE BUCKET THE OWNER FOLDS INTO.
  # `.bucket_area_labels()` resolves `reporting_polity_code` from the
  # `polity_area_code`, so bucket 238 -- which sums Ethiopia PDR -- has to be
  # able to answer `ETH-1952-1993` for 1961-1992 or every pre-1993 Ethiopia row
  # becomes an out-of-span stand-in. So the invariant is "owned by an area
  # outside this one's fold", not "owned by a different area", and that
  # distinction is what makes the fix remove one row instead of two.
  cw <- as.data.frame(whep::polity_area_crosswalk)

  owners <- unique(cw[
    cw$mapping_source == "upstream_map" & !is.na(cw$polity_code),
    c("polity_code", "area_code", "polity_area_code")
  ])
  names(owners) <- c("polity_code", "owner_area_code", "owner_bucket")
  # Ownership is a function, not a relation: the published map is one row per
  # polity, so "owned elsewhere" is a statement about upstream rather than a
  # tie-break invented here.
  testthat::expect_equal(anyDuplicated(owners$polity_code), 0L)

  inferred <- cw[
    cw$mapping_source != "upstream_map" &
      !is.na(cw$polity_code) &
      !is.na(cw$area_code),
    c("area_code", "polity_code", "mapping_source")
  ]
  claimed <- merge(inferred, owners, by = "polity_code")
  stolen <- claimed[
    claimed$area_code != claimed$owner_area_code &
      claimed$area_code != claimed$owner_bucket,
  ]

  # Compared as labels rather than as a row count so a failure names the
  # offending pair instead of only counting it. The empty case is spelled out
  # because `paste0()` recycles a zero-length column against the literals and
  # would otherwise report one row of blanks.
  offenders <- if (nrow(stolen) == 0L) {
    character(0)
  } else {
    sort(paste0(
      "area ",
      stolen$area_code,
      " <- ",
      stolen$polity_code,
      " (owned by ",
      stolen$owner_area_code,
      ")"
    ))
  }
  testthat::expect_equal(offenders, character(0))
})

testthat::test_that("the split Ethiopia family keeps only what it is owed", {
  # The check above is only worth having if something can trip it, so this
  # pins the surface it watches. `ETH` is the ONE prefix family the upstream
  # map splits across two reporting areas -- 62 Ethiopia PDR for 1961-1992 and
  # 238 Ethiopia for 1993-2024 -- which is why it is the only place the defect
  # could appear, and 15 inferred rows sit inside it.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  curated <- cw[cw$mapping_source == "upstream_map" & !is.na(cw$polity_code), ]
  families <- tapply(
    curated$area_code,
    sub("-.*", "", curated$polity_code),
    function(codes) length(unique(codes))
  )
  testthat::expect_equal(names(families)[families > 1L], "ETH")

  eth <- cw[!is.na(cw$area_code) & cw$area_code %in% c(62L, 238L), ]
  testthat::expect_equal(sum(eth$mapping_source != "upstream_map"), 14L)

  own <- function(area) {
    sort(eth$polity_code[eth$area_code == area])
  }
  pre_map <- c(
    "ETH-1800-1889",
    "ETH-1889-1897",
    "ETH-1897-1902",
    "ETH-1902-1907",
    "ETH-1907-1936",
    "ETH-1936-1941",
    "ETH-1941-1952"
  )
  # Permanently unfolded (Policy 2, whep#680): area 62 owns `ETH-1952-1993`
  # and area 238 owns `ETH-1993-2025`; neither steals the other's mapped period.
  testthat::expect_equal(own(62L), sort(c(pre_map, "ETH-1952-1993")))
  testthat::expect_equal(own(238L), sort(c(pre_map, "ETH-1993-2025")))
  testthat::expect_false("ETH-1993-2025" %in% own(62L))
  testthat::expect_false("ETH-1952-1993" %in% own(238L))
})

testthat::test_that("Ethiopia PDR (62) and Ethiopia (238) resolve cleanly in their own eras", {
  pre_split <- whep::add_polity_code(
    tibble::tibble(
      area_code = rep(62L, 4L),
      year = c(1850L, 1961L, 1980L, 1992L)
    )
  )
  testthat::expect_equal(pre_split$polity_code, rep("ETH-1952-1993", 4L))
  testthat::expect_equal(
    pre_split$mapping_status,
    c("backcast_anchor", rep("matched", 3L))
  )
  testthat::expect_true(all(pre_split$polity_area_code == 62L))

  post_split <- whep::add_polity_code(
    tibble::tibble(area_code = rep(238L, 2L), year = c(1993L, 2020L))
  )
  testthat::expect_equal(post_split$polity_code, rep("ETH-1993-2025", 2L))
  testthat::expect_equal(post_split$mapping_status, rep("matched", 2L))
  testthat::expect_true(all(post_split$polity_area_code == 238L))
})

testthat::test_that("polity_area_code equals area_code for every reporting area", {
  cw <- whep:::.polity_crosswalk(include_unmapped = TRUE)
  buckets <- sort(unique(stats::na.omit(cw$polity_area_code)))
  areas <- sort(unique(stats::na.omit(cw$area_code)))
  testthat::expect_gt(length(buckets), 0L)
  testthat::expect_equal(buckets, areas)
})

testthat::test_that("historical trade routes ETH 1961 to area 62 (Ethiopia PDR)", {
  resolved <- whep:::.resolve_hist_trade_polities(
    data.table::data.table(iso3c = "ETH", year = 1961L, value = 1)
  )

  testthat::expect_equal(resolved$polity_code, "ETH-1952-1993")
  testthat::expect_equal(resolved$area_code, 62L)
  testthat::expect_equal(resolved$area, "Ethiopia (1952-1993)")

  unfloored <- whep::add_polity_code(
    tibble::tibble(area_code = 62L, year = 1961L),
    backcast_anchor = -Inf
  )
  testthat::expect_equal(unfloored$polity_code, "ETH-1952-1993")
  testthat::expect_equal(unfloored$mapping_status, "matched")
})

testthat::test_that("no bucket-aggregate row exists and Sudan splits cleanly at 2012", {
  cw <- as.data.frame(whep::polity_area_crosswalk)
  testthat::expect_equal(sum(cw$mapping_source == "whep_bucket_aggregate"), 0L)
  testthat::expect_false("F206-2011-2025" %in% cw$polity_code)

  pre <- whep::add_polity_code(
    tibble::tibble(area_code = 206L, year = c(1961L, 2010L, 2011L))
  )
  testthat::expect_equal(pre$polity_code, rep("SUD-1956-2011", 3L))
  testthat::expect_equal(pre$polity_area_code, rep(206L, 3L))

  members <- whep::add_polity_code(
    tibble::tibble(area_code = c(276L, 277L), year = 2015L)
  )
  testthat::expect_equal(
    members$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_equal(members$polity_area_code, c(276L, 277L))
})

testthat::test_that("one bucket key still resolves to one area label", {
  # whep#563: `area` is a join key, and a bucket under two labels in one year
  # stops summing. The bucket row takes `area_name` from area 206's OWN row so
  # it cannot differ -- inventing a name here is how a bucket acquires a second
  # label.
  cw <- as.data.frame(whep::polity_area_crosswalk)
  area_206 <- cw[cw$area_code %in% 206L, ]

  testthat::expect_equal(unique(area_206$area_name), "Sudan (former)")
  testthat::expect_equal(unique(area_206$area_iso3c), "SDN")
  testthat::expect_equal(unique(area_206$fabio_code), 206L)

  # And no crosswalk area carries two names, which is the invariant rather than
  # the instance.
  named <- cw[!is.na(cw$area_code) & !is.na(cw$area_name), ]
  per_area <- tapply(named$area_name, named$area_code, dplyr::n_distinct)
  testthat::expect_equal(unique(as.integer(per_area)), 1L)
})
