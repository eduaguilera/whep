# Tests for population_source_reach().
#
# The suite is fully offline, so the "present-day ISO3 vocabulary" a real
# population source publishes is stood in for by the ISO3 codes of the polities
# that are still live in the shipped snapshot. That is the right stand-in and
# not a convenience: the property under test is whether a source keyed on a
# CURRENT territory can reach a DISSOLVED one, and a live polity's ISO3 is
# exactly what such a source publishes. It is also a superset of UN WPP's
# `Country/Area` vocabulary in the direction that matters -- if an area is
# unreachable from every live polity's ISO3, no real source can reach it either.

# A small crosswalk in the shape `population_source_reach()` reads, with real
# polity codes so the successor walk has something to walk.
.reach_crosswalk <- function() {
  spans <- tibble::tribble(
    ~polity_area_code, ~polity_code,    ~map_year_start, ~map_year_end,
    51L,               "F51-1947-1993", 1961L,           1992L,
    167L,              "CZE-1993-2025", 1993L,           2024L,
    151L,              "ANT-1961-2010", 1961L,           2010L,
    150L,              "NLD-1830-2025", NA_integer_,     NA_integer_
  )
  names <- tibble::tribble(
    ~polity_code,    ~polity_name,           ~iso3_code,
    "F51-1947-1993", "Czechoslovakia",       "CSK",
    "CZE-1993-2025", "Czechia",              "CZE",
    "ANT-1961-2010", "Netherlands Antilles", "ANT",
    "NLD-1830-2025", "Netherlands",          "NLD"
  )
  dplyr::left_join(spans, names, by = "polity_code")
}

# The ISO3 codes of every polity still live in the shipped snapshot: the
# stand-in vocabulary described at the top of this file.
.live_polity_iso3 <- function() {
  polities <- whep::polities
  live <- polities$end_year >= max(polities$end_year, na.rm = TRUE)
  sort(unique(polities$iso3_code[live & !is.na(polities$iso3_code)]))
}

testthat::test_that("a period whose own ISO3 is published reads as direct", {
  out <- whep::population_source_reach(
    c("CZE", "SVK"),
    crosswalk = .reach_crosswalk()
  )
  czechia <- dplyr::filter(out, .data$polity_code == "CZE-1993-2025")
  testthat::expect_identical(czechia$reach, "direct")
  testthat::expect_identical(czechia$n_iso3, 1L)
  testthat::expect_identical(czechia$iso3_reached, "CZE")
})

testthat::test_that("a dissolved federation reads through its successors", {
  out <- whep::population_source_reach(
    c("CZE", "SVK"),
    crosswalk = .reach_crosswalk()
  )
  csk <- dplyr::filter(out, .data$polity_code == "F51-1947-1993")
  testthat::expect_identical(csk$reach, "successor")
  testthat::expect_identical(csk$n_iso3, 2L)
  testthat::expect_identical(csk$iso3_reached, "CZE, SVK")
})

testthat::test_that("a period with no declared reporting years is dropped", {
  out <- whep::population_source_reach(
    c("CZE", "SVK", "NLD"),
    crosswalk = .reach_crosswalk()
  )
  testthat::expect_false("NLD-1830-2025" %in% out$polity_code)
})

testthat::test_that("iso3_codes must be a non-empty character vector", {
  testthat::expect_error(
    whep::population_source_reach(character(0)),
    class = "whep_bad_iso3_vocabulary"
  )
  testthat::expect_error(
    whep::population_source_reach(151L),
    class = "whep_bad_iso3_vocabulary"
  )
})

# THE RATCHET (whep#787), AND WHAT TRIPPED IT.
#
# UN WPP 2024 has no `ANT` record in any year; it publishes the successor
# territories instead (CUW 156.879k, SXM 33.794k, BES 20.558k in 2010). So the
# only way a population source could supply area 151 is through the `successor`
# relation -- and when this file was written the polities database published
# none for `ANT-1961-2010`, while Sint Maarten and the BES islands had no polity
# row at all. These tests were that disproof, kept checked so it could not rot,
# and written to FAIL the day upstream closed the gap.
#
# IT FAILED, on the 2026-08-25 whep-polities re-sync, which publishes
# `ANT-1961-2010 -> CUW-2010-2025; SXM-2010-2025; BES-2010-2025` and mints
# `SXM-2010-2025` and `BES-2010-2025` as polities in their own right. That
# answers the question whep#787/#870 asked -- whether `polities$successor`
# already publishes the relation, because if it does, reconstructing area 151 is
# a LOOKUP rather than a hardcoded list in this package. It does.
#
# So the claims below are the same two as before, read the other way round: the
# reach classification is right, and the reconstruction comes from the published
# column rather than from anything written here.
#
# REACHABLE IS STILL NOT THE SAME AS SAFE TO SUM: read the note at the top of
# `R/population_reach.R` before turning any of this into a denominator.
testthat::test_that("area 151 reads through the successors upstream publishes", {
  vocabulary <- union(
    .live_polity_iso3(),
    c("CUW", "SXM", "BES", "ABW", "XKX")
  )
  out <- whep::population_source_reach(vocabulary)
  ant <- dplyr::filter(out, .data$polity_code == "ANT-1961-2010")
  testthat::expect_identical(nrow(ant), 1L)
  testthat::expect_identical(ant$area_code, 151L)
  testthat::expect_identical(ant$reach, "successor")
  testthat::expect_identical(ant$n_iso3, 3L)
  testthat::expect_identical(ant$iso3_reached, "BES, CUW, SXM")

  # BY LOOKUP, NOT BY LIST. `.polity_successor_edges()` splits
  # `polities$successor` and nothing else, so asserting the three codes against
  # it pins that the answer above is read from the published relation. Writing
  # the same three codes into the package would not satisfy this.
  testthat::expect_setequal(
    whep:::.polity_successor_edges()[["ANT-1961-2010"]],
    c("CUW-2010-2025", "SXM-2010-2025", "BES-2010-2025")
  )
})

testthat::test_that("no reporting area outside bucket 999 is stranded", {
  out <- whep::population_source_reach(
    union(.live_polity_iso3(), c("CUW", "SXM", "BES", "ABW", "XKX"))
  )
  stranded <- out |>
    dplyr::filter(.data$reach == "unreachable", .data$area_code != 999L)
  # Area 151 was the last one outside the Rest-of-World bucket, and closing it
  # emptied the set. A code appearing here is a reporting territory no
  # present-day-ISO3 population source can reach even through succession, which
  # is the whole subject of whep#787; it is a thing to go and fix upstream, not
  # a reason to widen the filter.
  #
  # whep-polities@58c198e9 (whep-polities#740) added successor/lineage edges
  # for `SCG-XK-1999-2006` and `F215-1961-1964`, emptying the stranded set.
  testthat::expect_identical(stranded$polity_code, character(0))
})

testthat::test_that("the other dissolved federations do read through successors", {
  out <- whep::population_source_reach(.live_polity_iso3())
  federations <- out |>
    dplyr::filter(
      .data$polity_code %in%
        c(
          "BLX-1850-1999",
          "F51-1947-1993",
          "SCG-1992-2006",
          "F228-1945-1991",
          "F248-1947-1991"
        )
    )
  testthat::expect_identical(nrow(federations), 5L)
  testthat::expect_true(all(federations$reach == "successor"))
  testthat::expect_true(all(federations$n_iso3 >= 2L))
})

# The walk must be reading the edges it is given, not the shipped snapshot by
# some other route. Substituting a NARROWER edge set than upstream now
# publishes -- Curacao and Sint Maarten, no BES -- must produce exactly those
# two, which the un-mocked test above cannot show because it agrees with the
# snapshot. Written when upstream published no edge at all and this had to
# inject one; kept because a controlled edge set is what makes the assertion
# above mean "the relation drove this" rather than "some list happened to
# match".
testthat::test_that("the walk reports exactly the successor edges it is given", {
  edges <- whep:::.polity_successor_edges()
  edges[["ANT-1961-2010"]] <- c("CUW-2010-2025", "SXM-2010-2025")
  iso3 <- whep:::.polity_iso3_lookup()
  iso3[["SXM-2010-2025"]] <- "SXM"
  testthat::local_mocked_bindings(
    .polity_successor_edges = function() edges,
    .polity_iso3_lookup = function() iso3
  )
  out <- whep::population_source_reach(
    union(.live_polity_iso3(), c("CUW", "SXM", "BES"))
  )
  ant <- dplyr::filter(out, .data$polity_code == "ANT-1961-2010")
  testthat::expect_identical(ant$reach, "successor")
  testthat::expect_identical(ant$iso3_reached, "CUW, SXM")
})

# The NEAR MISS. A successor edge that exists but leads nowhere the source
# publishes must still read `"unreachable"`, not `"successor"` with an empty
# code list -- the difference between "no denominator" and a denominator built
# from nothing. Sint Maarten stands in for it by being withheld from the
# vocabulary: a source that simply does not carry `SXM` leaves the ANT edge
# resolving to no population at all. Until the 2026-08-25 re-sync SXM had no
# polity of its own and the crosswalk filed it under the Netherlands', so the
# same edge drawn one step differently would have answered area 151 with the
# Netherlands' 17 million people.
testthat::test_that("a successor edge outside the vocabulary stays unreachable", {
  edges <- whep:::.polity_successor_edges()
  edges[["ANT-1961-2010"]] <- "SXM-2010-2025"
  iso3 <- whep:::.polity_iso3_lookup()
  iso3[["SXM-2010-2025"]] <- "SXM"
  testthat::local_mocked_bindings(
    .polity_successor_edges = function() edges,
    .polity_iso3_lookup = function() iso3
  )
  out <- whep::population_source_reach(setdiff(.live_polity_iso3(), "SXM"))
  ant <- dplyr::filter(out, .data$polity_code == "ANT-1961-2010")
  testthat::expect_identical(ant$reach, "unreachable")
  testthat::expect_identical(ant$n_iso3, 0L)
})

# REACHED IS NOT THE SAME EXTENT. `reach` says a code exists; it does not say
# the code covers the same ground as the period. For ten polities upstream
# publishes a partition in which the parent keeps one part's ISO3
# (`.successor_code_reuse()`), so the walk stops on the parent and the answer is
# a territory short -- and on the `"direct"` branch it looks certain.
# `extent_exceeds_iso3` is the flag, and the two worst cases are area 206
# Sudan (1956-2011), whose `SDN` excludes South Sudan, and area 272's 2006-2007
# period, whose `SRB` excludes Kosovo (whep#863). Both read `"direct"`.
testthat::test_that("the extent flag fires where the ISO3 is narrower", {
  out <- whep::population_source_reach(
    union(.live_polity_iso3(), c("CUW", "SXM", "BES", "XKX"))
  )
  flagged <- dplyr::filter(out, .data$extent_exceeds_iso3)
  # `SRB-2006-2008` left with the whep-polities d45990a3 re-sync (#1306):
  # area 272 now reports 2006-2007 under `SRB-XK-2006-2008`, Serbia without
  # Kosovo, whose `SRB` is coextensive with it, so there is nothing to flag.
  testthat::expect_true("SUD-1956-2011" %in% flagged$polity_code)
  testthat::expect_false("SRB-2006-2008" %in% out$polity_code)
  sudan <- dplyr::filter(out, .data$polity_code == "SUD-1956-2011")
  testthat::expect_identical(sudan$area_code, 206L)
  testthat::expect_identical(sudan$reach, "direct")
  testthat::expect_true(sudan$extent_exceeds_iso3)

  # Reached THROUGH such a stop counts too: area 186 Serbia and Montenegro
  # resolves to MNE + SRB, and the SRB it lands on is the Kosovo-inclusive one.
  scg <- dplyr::filter(out, .data$polity_code == "SCG-1992-2006")
  testthat::expect_identical(scg$iso3_reached, "MNE, SRB")
  testthat::expect_true(scg$extent_exceeds_iso3)

  # Czechoslovakia partitions into two codes neither of which it reuses, so its
  # successor sum really is the whole territory and the flag must stay FALSE.
  czs <- dplyr::filter(out, .data$polity_code == "F51-1947-1993")
  testthat::expect_identical(czs$iso3_reached, "CZE, SVK")
  testthat::expect_false(czs$extent_exceeds_iso3)

  # An unreachable period reaches nothing, so nothing can be short of it.
  unreachable <- dplyr::filter(out, .data$reach == "unreachable")
  testthat::expect_false(any(unreachable$extent_exceeds_iso3))
})

# Policy 11: pure polity_code-only execution and exact parity -----------------

testthat::test_that("population_source_reach runs on pure polity_code with exact parity", {
  vocab <- union(.live_polity_iso3(), c("CUW", "SXM", "BES", "ABW", "XKX"))
  legacy <- whep::population_source_reach(vocab)

  polity_only_cw <- whep::polity_area_crosswalk |>
    dplyr::select(-dplyr::any_of(c("area_code", "polity_area_code")))
  native <- whep::population_source_reach(vocab, crosswalk = polity_only_cw)

  testthat::expect_false("area_code" %in% names(native))
  testthat::expect_true("polity_code" %in% names(native))
  testthat::expect_identical(nrow(native), nrow(legacy))
  testthat::expect_identical(
    dplyr::arrange(native, .data$polity_code),
    legacy |>
      dplyr::select(-"area_code") |>
      dplyr::arrange(.data$polity_code)
  )
})

testthat::test_that("population_source_reach accepts whep::polities directly", {
  vocab <- union(.live_polity_iso3(), c("CUW", "SXM", "BES", "ABW", "XKX"))
  out <- whep::population_source_reach(vocab, crosswalk = whep::polities)

  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_true("polity_code" %in% names(out))
  testthat::expect_gt(nrow(out), 300L)
  csk <- dplyr::filter(out, .data$polity_code == "F51-1947-1993")
  testthat::expect_identical(csk$reach, "successor")
  testthat::expect_identical(csk$iso3_reached, "CZE, SVK")
})

testthat::test_that("population_source_reach handles empty, data.table, and restricted inputs", {
  vocab <- c("CZE", "SVK")
  empty_cw <- .reach_crosswalk()[0L, ]
  out_empty <- whep::population_source_reach(vocab, crosswalk = empty_cw)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_true(all(
    c("area_code", "polity_code", "reach", "n_iso3", "iso3_reached") %in%
      names(out_empty)
  ))
  testthat::expect_null(attr(out_empty, ".internal.selfref"))

  dt_in <- data.table::as.data.table(.reach_crosswalk())
  dt_snap <- data.table::copy(dt_in)
  out_dt <- whep::population_source_reach(
    vocab,
    crosswalk = dt_in,
    reused_iso3_policy = "descend_partition"
  )
  testthat::expect_identical(dt_in, dt_snap)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  restr_cw <- whep::whep_carry_access(
    .reach_crosswalk(),
    tibble::tibble(data_access = "restricted")
  )
  out_restr <- whep::population_source_reach(vocab, crosswalk = restr_cw)
  testthat::expect_identical(whep::whep_data_access(out_restr), "restricted")

  restr_sf <- whep::whep_carry_access(
    whep::polities[seq_len(5L), ],
    tibble::tibble(data_access = "restricted")
  )
  out_restr_sf <- whep::population_source_reach(vocab, crosswalk = restr_sf)
  testthat::expect_identical(whep::whep_data_access(out_restr_sf), "restricted")

  # Restricted data.table crosswalk preserves provenance without mutating caller.
  restr_dt <- whep::whep_carry_access(
    data.table::as.data.table(.reach_crosswalk()),
    tibble::tibble(data_access = "restricted")
  )
  dt_r_snap <- data.table::copy(restr_dt)
  out_restr_dt <- whep::population_source_reach(vocab, crosswalk = restr_dt)
  testthat::expect_identical(whep::whep_data_access(out_restr_dt), "restricted")
  testthat::expect_identical(restr_dt, dt_r_snap)
  testthat::expect_null(attr(out_restr_dt, ".internal.selfref"))
})

testthat::test_that("population_source_reach obeys completeness, bounds, and reach/n_iso3 invariants", {
  vocab <- union(.live_polity_iso3(), c("CUW", "SXM", "BES", "ABW", "XKX"))
  valid_reach <- c("direct", "successor", "unreachable")

  for (pol in c("stop_at_iso3", "descend_partition")) {
    out <- whep::population_source_reach(vocab, reused_iso3_policy = pol)

    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_null(attr(out, ".internal.selfref"))
    testthat::expect_gt(nrow(out), 0L)

    # Complete partition of reach categories, no NAs.
    testthat::expect_false(anyNA(out$reach))
    testthat::expect_true(all(out$reach %in% valid_reach))
    n_dir <- sum(out$reach == "direct")
    n_suc <- sum(out$reach == "successor")
    n_unr <- sum(out$reach == "unreachable")
    testthat::expect_identical(n_dir + n_suc + n_unr, nrow(out))

    # Coverage ratio bounded in [0, 1].
    cov_rate <- mean(out$reach != "unreachable")
    testthat::expect_gte(cov_rate, 0)
    testthat::expect_lte(cov_rate, 1)

    # Exact consistency between reach, n_iso3, iso3_reached, and extent flag.
    is_unr <- out$reach == "unreachable"
    testthat::expect_identical(is_unr, out$n_iso3 == 0L)
    testthat::expect_identical(is_unr, is.na(out$iso3_reached))
    testthat::expect_false(any(out$extent_exceeds_iso3[is_unr]))

    is_dir <- out$reach == "direct"
    testthat::expect_true(all(out$n_iso3[is_dir] == 1L))
    testthat::expect_identical(out$iso3_reached[is_dir], out$own_iso3[is_dir])

    # Every reached row's iso3_reached has exactly n_iso3 unique sorted tokens
    # all drawn from the supplied vocabulary.
    reached_idx <- which(!is_unr)
    tokens <- strsplit(out$iso3_reached[reached_idx], ", ", fixed = TRUE)
    testthat::expect_identical(
      as.integer(lengths(tokens)),
      out$n_iso3[reached_idx]
    )
    testthat::expect_true(all(vapply(
      tokens,
      function(tok) identical(tok, sort(unique(tok))) && all(tok %in% vocab),
      logical(1L)
    )))

    # Deterministic radix sort order and named extent flag.
    expected_ord <- order(
      out$area_code,
      out$map_year_start,
      out$polity_code,
      method = "radix"
    )
    testthat::expect_identical(expected_ord, seq_len(nrow(out)))
    testthat::expect_identical(
      names(out$extent_exceeds_iso3),
      out$polity_code
    )
  }
})

testthat::test_that("population_source_reach is monotone in vocabulary and invariant to duplicates/NAs", {
  v_small <- c("CZE", "SVK", "BEL", "SDN")
  v_large <- union(v_small, c("LUX", "CUW", "SXM", "BES", "SSD", "SRB", "MNE"))

  for (pol in c("stop_at_iso3", "descend_partition")) {
    r_small <- whep::population_source_reach(v_small, reused_iso3_policy = pol)
    r_large <- whep::population_source_reach(v_large, reused_iso3_policy = pol)
    testthat::expect_identical(r_small$polity_code, r_large$polity_code)

    # Expanding vocabulary never turns a reachable period unreachable.
    was_reached <- r_small$reach != "unreachable"
    testthat::expect_true(all(r_large$reach[was_reached] != "unreachable"))
    testthat::expect_gte(
      mean(r_large$reach != "unreachable"),
      mean(r_small$reach != "unreachable")
    )
    if (identical(pol, "stop_at_iso3")) {
      was_dir <- r_small$reach == "direct"
      testthat::expect_true(all(r_large$reach[was_dir] == "direct"))
    }
  }

  # Duplicate codes and NA entries in iso3_codes do not alter output.
  cw <- .reach_crosswalk()
  clean <- whep::population_source_reach(c("CZE", "SVK"), crosswalk = cw)
  noisy <- whep::population_source_reach(
    c("CZE", NA_character_, "SVK", "CZE", NA_character_),
    crosswalk = cw
  )
  testthat::expect_identical(noisy, clean)

  # All-NA or completely disjoint vocabulary leaves every period unreachable.
  for (empty_v in list(NA_character_, "ZZZ")) {
    unr <- whep::population_source_reach(empty_v, crosswalk = cw)
    testthat::expect_true(all(unr$reach == "unreachable"))
    testthat::expect_true(all(unr$n_iso3 == 0L))
    testthat::expect_true(all(is.na(unr$iso3_reached)))
    testthat::expect_false(any(unr$extent_exceeds_iso3))
  }
})

testthat::test_that("reused_iso3_policy = 'descend_partition' expands reused-ISO3 partitions accurately", {
  cw_sud <- tibble::tibble(
    polity_area_code = 206L,
    polity_code = "SUD-1956-2011",
    polity_name = "Sudan (former)",
    iso3_code = "SDN",
    map_year_start = 1961L,
    map_year_end = 2011L
  )

  # stop_at_iso3 stops on SDN and flags extent_exceeds_iso3 = TRUE.
  r_stop <- whep::population_source_reach(
    c("SDN", "SSD"),
    crosswalk = cw_sud,
    reused_iso3_policy = "stop_at_iso3"
  )
  testthat::expect_identical(r_stop$reach, "direct")
  testthat::expect_identical(r_stop$n_iso3, 1L)
  testthat::expect_identical(r_stop$iso3_reached, "SDN")
  testthat::expect_true(r_stop$extent_exceeds_iso3)

  # descend_partition with both SDN and SSD reaches both and clears extent flag.
  r_desc_full <- whep::population_source_reach(
    c("SDN", "SSD"),
    crosswalk = cw_sud,
    reused_iso3_policy = "descend_partition"
  )
  testthat::expect_identical(r_desc_full$reach, "successor")
  testthat::expect_identical(r_desc_full$n_iso3, 2L)
  testthat::expect_identical(r_desc_full$iso3_reached, "SDN, SSD")
  testthat::expect_false(r_desc_full$extent_exceeds_iso3)

  # descend_partition with only one part keeps extent_exceeds_iso3 = TRUE.
  for (single_iso in c("SDN", "SSD")) {
    r_part <- whep::population_source_reach(
      single_iso,
      crosswalk = cw_sud,
      reused_iso3_policy = "descend_partition"
    )
    testthat::expect_identical(r_part$reach, "successor")
    testthat::expect_identical(r_part$n_iso3, 1L)
    testthat::expect_identical(r_part$iso3_reached, single_iso)
    testthat::expect_true(r_part$extent_exceeds_iso3)
  }

  # Neither part in vocabulary yields unreachable with extent flag FALSE.
  r_none <- whep::population_source_reach(
    "ZZZ",
    crosswalk = cw_sud,
    reused_iso3_policy = "descend_partition"
  )
  testthat::expect_identical(r_none$reach, "unreachable")
  testthat::expect_identical(r_none$n_iso3, 0L)
  testthat::expect_true(is.na(r_none$iso3_reached))
  testthat::expect_false(r_none$extent_exceeds_iso3)

  # Across the full crosswalk, periods without extent_exceeds_iso3 under
  # stop_at_iso3 agree identically with descend_partition.
  vocab <- union(.live_polity_iso3(), c("CUW", "SXM", "BES", "ABW", "XKX"))
  all_stop <- whep::population_source_reach(
    vocab,
    reused_iso3_policy = "stop_at_iso3"
  )
  all_desc <- whep::population_source_reach(
    vocab,
    reused_iso3_policy = "descend_partition"
  )
  clean_idx <- which(!all_stop$extent_exceeds_iso3)
  testthat::expect_identical(
    all_desc$reach[clean_idx],
    all_stop$reach[clean_idx]
  )
  testthat::expect_identical(
    all_desc$n_iso3[clean_idx],
    all_stop$n_iso3[clean_idx]
  )
  testthat::expect_identical(
    all_desc$iso3_reached[clean_idx],
    all_stop$iso3_reached[clean_idx]
  )
})

testthat::test_that("population_source_reach handles cycles, multi-hop chains, diamond DAGs, and crosswalk shapes", {
  # Synthetic graph with a cycle (CYC1 and CYC2), a 3-hop chain (HOP1 through
  # HOP4 with iso H4), and a diamond DAG (DIA1 via DIA2 and DIA3 to DIA4).
  edges <- list(
    "CYC1" = "CYC2",
    "CYC2" = "CYC1",
    "HOP1" = "HOP2",
    "HOP2" = "HOP3",
    "HOP3" = "HOP4",
    "HOP4" = character(0L),
    "DIA1" = c("DIA2", "DIA3"),
    "DIA2" = "DIA4",
    "DIA3" = "DIA4",
    "DIA4" = character(0L)
  )
  iso3 <- c(
    "CYC1" = "C1",
    "CYC2" = "C2",
    "HOP1" = NA_character_,
    "HOP2" = "H2",
    "HOP3" = NA_character_,
    "HOP4" = "H4",
    "DIA1" = NA_character_,
    "DIA2" = NA_character_,
    "DIA3" = NA_character_,
    "DIA4" = "D4"
  )
  cw_graph <- tibble::tribble(
    ~polity_code, ~polity_name, ~iso3_code,    ~start_year, ~end_year,
    "CYC1",       "Cycle 1",    "C1",          1900L,       2000L,
    "HOP1",       "Hop 1",      NA_character_, 1900L,       2000L,
    "DIA1",       "Diamond 1",  NA_character_, 1900L,       2000L
  )
  testthat::local_mocked_bindings(
    .polity_successor_edges = function() edges,
    .polity_iso3_lookup = function() iso3,
    .package = "whep"
  )

  # Cycle terminates cleanly without hanging; multi-hop reaches H4; diamond
  # deduplicates D4 to n_iso3 = 1L.
  res <- whep::population_source_reach(c("H4", "D4"), crosswalk = cw_graph)
  by_code <- stats::setNames(seq_len(nrow(res)), res$polity_code)
  testthat::expect_identical(res$reach[[by_code[["CYC1"]]]], "unreachable")
  testthat::expect_identical(res$reach[[by_code[["HOP1"]]]], "successor")
  testthat::expect_identical(res$iso3_reached[[by_code[["HOP1"]]]], "H4")
  testthat::expect_identical(res$reach[[by_code[["DIA1"]]]], "successor")
  testthat::expect_identical(res$n_iso3[[by_code[["DIA1"]]]], 1L)
  testthat::expect_identical(res$iso3_reached[[by_code[["DIA1"]]]], "D4")

  # Intermediate H2 in vocabulary stops the chain early without expanding to H4.
  res_stop <- whep::population_source_reach(
    c("H2", "H4"),
    crosswalk = cw_graph[cw_graph$polity_code == "HOP1", ]
  )
  testthat::expect_identical(res_stop$n_iso3, 1L)
  testthat::expect_identical(res_stop$iso3_reached, "H2")
})

testthat::test_that("population_source_reach collapses duplicate periods, drops NA keys, and validates args", {
  # Duplicate polity_code under same area_code collapses to [min, max] years;
  # same polity_code under distinct area_codes stays distinct; NA polity_code
  # or NA area_code rows drop.
  cw_dup <- tibble::tribble(
    ~area_code, ~polity_code,    ~polity_name, ~iso3_code, ~map_year_start, ~map_year_end,
    167L,       "CZE-1993-2025", "Czechia",    "CZE",      1993L,           2005L,
    167L,       "CZE-1993-2025", "Czechia",    "CZE",      2006L,           2024L,
    999L,       "CZE-1993-2025", "Czechia",    "CZE",      2000L,           2010L,
    NA_integer_, "CZE-1993-2025", "Czechia",   "CZE",      2000L,           2010L,
    167L,       NA_character_,   "Missing",    "CZE",      2000L,           2010L
  )
  out_dup <- whep::population_source_reach("CZE", crosswalk = cw_dup)
  testthat::expect_identical(nrow(out_dup), 2L)
  testthat::expect_identical(out_dup$area_code, c(167L, 999L))
  r167 <- out_dup[out_dup$area_code == 167L, ]
  testthat::expect_identical(r167$map_year_start, 1993L)
  testthat::expect_identical(r167$map_year_end, 2024L)

  # Pure polity_code crosswalk (no area_code) with duplicates collapses cleanly.
  cw_pol_dup <- dplyr::select(cw_dup[seq_len(2L), ], -"area_code")
  out_pol_dup <- whep::population_source_reach("CZE", crosswalk = cw_pol_dup)
  testthat::expect_identical(nrow(out_pol_dup), 1L)
  testthat::expect_false("area_code" %in% names(out_pol_dup))
  testthat::expect_identical(out_pol_dup$map_year_start, 1993L)
  testthat::expect_identical(out_pol_dup$map_year_end, 2024L)

  # Invalid reused_iso3_policy and bad iso3_codes types abort cleanly.
  testthat::expect_error(
    whep::population_source_reach(
      "CZE",
      crosswalk = .reach_crosswalk(),
      reused_iso3_policy = "expand"
    ),
    class = "rlang_error"
  )
  for (bad_iso in list(NULL, logical(0L), list("CZE"))) {
    testthat::expect_error(
      whep::population_source_reach(bad_iso, crosswalk = .reach_crosswalk()),
      class = "whep_bad_iso3_vocabulary"
    )
  }
})

testthat::test_that("custom crosswalk polities preserve direct-reach invariants under both policies", {
  # P1a: custom polity absent from whep::polities with own_iso3 in vocabulary.
  cw_custom <- tibble::tibble(
    polity_area_code = 999L,
    polity_code = "ZZZ-1900-2025",
    polity_name = "FakeLand",
    iso3_code = "ZZZ",
    map_year_start = 1961L,
    map_year_end = 2024L
  )
  for (pol in c("stop_at_iso3", "descend_partition")) {
    out <- whep::population_source_reach(
      "ZZZ",
      crosswalk = cw_custom,
      reused_iso3_policy = pol
    )
    testthat::expect_identical(out$reach, "direct")
    testthat::expect_identical(out$n_iso3, 1L)
    testthat::expect_identical(out$iso3_reached, "ZZZ")
    testthat::expect_false(unname(out$extent_exceeds_iso3))
  }

  # P1b: custom crosswalk whose iso3_code disagrees with whep::polities stays
  # consistent between own_iso3, reach, n_iso3, and iso3_reached.
  cw_override <- tibble::tibble(
    polity_area_code = 167L,
    polity_code = "CZE-1993-2025",
    polity_name = "Czechia Override",
    iso3_code = "ZZZ",
    map_year_start = 1993L,
    map_year_end = 2024L
  )
  out_hit <- whep::population_source_reach("ZZZ", crosswalk = cw_override)
  testthat::expect_identical(out_hit$reach, "direct")
  testthat::expect_identical(out_hit$n_iso3, 1L)
  testthat::expect_identical(out_hit$iso3_reached, out_hit$own_iso3)

  out_miss <- whep::population_source_reach("CZE", crosswalk = cw_override)
  testthat::expect_identical(out_miss$reach, "unreachable")
  testthat::expect_identical(out_miss$n_iso3, 0L)
  testthat::expect_true(is.na(out_miss$iso3_reached))
})

testthat::test_that("sf crosswalk carrying a data_access column propagates restricted provenance", {
  # P2: sf crosswalk marked only via a `data_access = "restricted"` column.
  sf_cw <- whep::polities[seq_len(5L), ]
  sf_cw$data_access <- "restricted"
  testthat::expect_identical(whep::whep_data_access(sf_cw), "restricted")

  out_sf <- whep::population_source_reach("CZE", crosswalk = sf_cw)
  testthat::expect_identical(whep::whep_data_access(out_sf), "restricted")

  sf_empty <- sf_cw[0L, ]
  sf_empty_r <- whep::whep_carry_access(sf_empty, sf_cw)
  out_empty <- whep::population_source_reach("CZE", crosswalk = sf_empty_r)
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
})

testthat::test_that("missing crosswalk columns abort cleanly and partial NA map_year_end preserves known max", {
  # P3: missing required columns abort with rlang_error instead of warning.
  full_cw <- tibble::tibble(
    polity_code = "CZE-1993-2025",
    polity_name = "Czechia",
    iso3_code = "CZE",
    map_year_start = 1993L,
    map_year_end = 2024L
  )
  for (col in names(full_cw)) {
    bad_cw <- dplyr::select(full_cw, -dplyr::all_of(col))
    testthat::expect_error(
      whep::population_source_reach("CZE", crosswalk = bad_cw),
      class = "rlang_error"
    )
  }

  # P4: duplicate rows mixing a known map_year_end with NA preserve the known max;
  # all-NA duplicate rows return NA_integer_ without warning.
  cw_mix_end <- tibble::tribble(
    ~polity_area_code, ~polity_code,    ~polity_name, ~iso3_code, ~map_year_start, ~map_year_end,
    167L,              "CZE-1993-2025", "Czechia",    "CZE",      1993L,           2010L,
    167L,              "CZE-1993-2025", "Czechia",    "CZE",      2011L,           NA_integer_
  )
  out_mix <- whep::population_source_reach("CZE", crosswalk = cw_mix_end)
  testthat::expect_identical(out_mix$map_year_start, 1993L)
  testthat::expect_identical(out_mix$map_year_end, 2010L)

  cw_all_na <- cw_mix_end |> dplyr::mutate(map_year_end = NA_integer_)
  out_na <- testthat::expect_no_warning(
    whep::population_source_reach("CZE", crosswalk = cw_all_na)
  )
  testthat::expect_identical(out_na$map_year_end, NA_integer_)
})
