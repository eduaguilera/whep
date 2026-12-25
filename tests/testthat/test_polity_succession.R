.ps_toy_graph <- function() {
  # Synthetic succession graph covering:
  # - Multi-hop dissolution: FED -> {MID, SOLO}, MID -> {P1, Q1}
  # - Reused-ISO3 partition: P1 ("AAA") -> {P2 ("AAA"), R1 ("RRR")}
  # - Pure temporal continuation: SOLO ("SSS") -> SOLO2 ("SSS")
  # - Diamond DAG: DIA -> {L1, L2}, L1 -> SINK, L2 -> SINK
  # - Cycle: CYC1 -> CYC2 -> CYC1, plus self-loop SELF -> SELF
  # - Unreached dead-end branch: PARTIAL -> {SOLO, DEAD}
  edges <- list(
    FED = c("MID", "SOLO"),
    MID = c("P1", "Q1"),
    P1 = c("P2", "R1"),
    P2 = character(0),
    R1 = character(0),
    Q1 = character(0),
    SOLO = "SOLO2",
    SOLO2 = character(0),
    DIA = c("L1", "L2"),
    L1 = "SINK",
    L2 = "SINK",
    SINK = character(0),
    CYC1 = "CYC2",
    CYC2 = "CYC1",
    SELF = "SELF",
    PARTIAL = c("SOLO", "DEAD"),
    DEAD = character(0)
  )
  iso3 <- c(
    FED = NA_character_,
    MID = NA_character_,
    P1 = "AAA",
    P2 = "AAA",
    R1 = "RRR",
    Q1 = "QQQ",
    SOLO = "SSS",
    SOLO2 = "SSS",
    DIA = NA_character_,
    L1 = NA_character_,
    L2 = NA_character_,
    SINK = "SNK",
    CYC1 = NA_character_,
    CYC2 = NA_character_,
    SELF = NA_character_,
    PARTIAL = NA_character_,
    DEAD = "DDD"
  )
  list(edges = edges, iso3 = iso3)
}

testthat::test_that(".polity_successor_edges and .polity_iso3_lookup mirror shipped polities", {
  edges <- whep:::.polity_successor_edges()
  iso3 <- whep:::.polity_iso3_lookup()
  codes <- whep::polities$polity_code

  testthat::expect_identical(names(edges), codes)
  testthat::expect_identical(names(iso3), codes)
  testthat::expect_identical(unname(iso3), whep::polities$iso3_code)
  testthat::expect_false(anyNA(names(edges)))

  # Edge lists never retain empty strings or NAs after splitting on ';'.
  has_empty <- vapply(
    edges,
    function(x) anyNA(x) || any(!nzchar(trimws(x))),
    logical(1L)
  )
  testthat::expect_false(any(has_empty))
  testthat::expect_setequal(
    edges[["F51-1947-1993"]],
    c("CZE-1993-2025", "SVK-1993-2025")
  )
})

testthat::test_that(".ri3_walk_trace handles multi-hop chains, diamonds, cycles, depth, and leaves", {
  g <- .ps_toy_graph()
  vocab <- c("AAA", "QQQ", "RRR", "SSS", "SNK")

  # Multi-hop dissolution stops on P1 under default reused_nodes = character(0).
  tr_stop <- whep:::.ri3_walk_trace(
    "FED",
    g$edges,
    g$iso3,
    vocab,
    max_depth = 12L
  )
  testthat::expect_identical(tr_stop$found, c("P1", "Q1", "SOLO"))
  testthat::expect_identical(tr_stop$unreached_leaves, character(0))
  testthat::expect_identical(
    whep:::.walk_successor_nodes(
      "FED",
      g$edges,
      g$iso3,
      vocab,
      max_depth = 12L
    ),
    tr_stop$found
  )

  # Passing P1 in reused_nodes descends past P1 into P2 and R1.
  tr_desc <- whep:::.ri3_walk_trace(
    "FED",
    g$edges,
    g$iso3,
    vocab,
    max_depth = 12L,
    reused_nodes = "P1"
  )
  testthat::expect_identical(tr_desc$found, c("P2", "Q1", "R1", "SOLO"))
  testthat::expect_identical(tr_desc$unreached_leaves, character(0))

  # When RRR is absent from vocab, descending P1 resolves P2 and records R1 as
  # an unreached leaf.
  tr_part_miss <- whep:::.ri3_walk_trace(
    "P1",
    g$edges,
    g$iso3,
    c("AAA"),
    max_depth = 12L,
    reused_nodes = "P1"
  )
  testthat::expect_identical(tr_part_miss$found, "P2")
  testthat::expect_identical(tr_part_miss$unreached_leaves, "R1")

  # Diamond DAG deduplicates SINK reached through both L1 and L2.
  tr_dia <- whep:::.ri3_walk_trace(
    "DIA",
    g$edges,
    g$iso3,
    vocab,
    max_depth = 12L
  )
  testthat::expect_identical(tr_dia$found, "SINK")
  testthat::expect_identical(tr_dia$unreached_leaves, character(0))

  # Cycles and self-loops terminate cleanly without hanging.
  tr_cyc <- whep:::.ri3_walk_trace(
    "CYC1",
    g$edges,
    g$iso3,
    vocab,
    max_depth = 12L
  )
  testthat::expect_identical(tr_cyc$found, character(0))
  testthat::expect_identical(tr_cyc$unreached_leaves, character(0))

  tr_self <- whep:::.ri3_walk_trace(
    "SELF",
    g$edges,
    g$iso3,
    vocab,
    max_depth = 12L
  )
  testthat::expect_identical(tr_self$found, character(0))
  testthat::expect_identical(tr_self$unreached_leaves, character(0))

  # Depth bounds truncate traversal cleanly.
  tr_d0 <- whep:::.ri3_walk_trace("FED", g$edges, g$iso3, vocab, max_depth = 0L)
  testthat::expect_identical(tr_d0$found, character(0))
  testthat::expect_identical(tr_d0$unreached_leaves, character(0))

  tr_d2 <- whep:::.ri3_walk_trace("FED", g$edges, g$iso3, vocab, max_depth = 2L)
  testthat::expect_identical(tr_d2$found, "SOLO")

  # Unreached terminal branch and unknown starting polity are tracked as leaves.
  tr_partial <- whep:::.ri3_walk_trace(
    "PARTIAL",
    g$edges,
    g$iso3,
    c("SSS"),
    max_depth = 12L
  )
  testthat::expect_identical(tr_partial$found, "SOLO")
  testthat::expect_identical(tr_partial$unreached_leaves, "DEAD")

  tr_unknown <- whep:::.ri3_walk_trace(
    "NO_SUCH_POLITY",
    g$edges,
    g$iso3,
    vocab,
    max_depth = 12L
  )
  testthat::expect_identical(tr_unknown$found, character(0))
  testthat::expect_identical(tr_unknown$unreached_leaves, "NO_SUCH_POLITY")
})

testthat::test_that(".ri3_code_reuse_table distinguishes lossy partitions from continuations", {
  g <- .ps_toy_graph()
  tbl <- whep:::.ri3_code_reuse_table(g$edges, g$iso3)

  testthat::expect_s3_class(tbl, "tbl_df")
  testthat::expect_named(tbl, c("polity_code", "iso3_code", "iso3_not_reached"))
  # Only P1 reuses its own ISO3 while also splitting off a distinct ISO3 (RRR).
  # SOLO -> SOLO2 is a pure temporal continuation and must be excluded.
  testthat::expect_identical(tbl$polity_code, "P1")
  testthat::expect_identical(tbl$iso3_code, "AAA")
  testthat::expect_identical(tbl$iso3_not_reached, "RRR")
  testthat::expect_identical(whep:::.ri3_reused_nodes(g$edges, g$iso3), "P1")

  # Multiple distinct missed ISO3s are sorted and joined with '; '.
  multi_edges <- list(
    PAR = c("P_KEEP", "Z_PART", "B_PART", "NA_PART"),
    P_KEEP = character(0),
    Z_PART = character(0),
    B_PART = character(0),
    NA_PART = character(0)
  )
  multi_iso3 <- c(
    PAR = "PPP",
    P_KEEP = "PPP",
    Z_PART = "ZZZ",
    B_PART = "BBB",
    NA_PART = NA_character_
  )
  multi_tbl <- whep:::.ri3_code_reuse_table(multi_edges, multi_iso3)
  testthat::expect_identical(multi_tbl$iso3_not_reached, "BBB; ZZZ")

  # Empty graph returns a 0-row tibble with the expected schema.
  empty_tbl <- whep:::.ri3_code_reuse_table(
    stats::setNames(list(), character(0)),
    stats::setNames(character(0), character(0))
  )
  testthat::expect_identical(nrow(empty_tbl), 0L)
  testthat::expect_named(
    empty_tbl,
    c("polity_code", "iso3_code", "iso3_not_reached")
  )
})

testthat::test_that(".successor_stop_map and .successor_iso3_map honor both reused_iso3_policy modes", {
  vocab <- c("SRB", "KOS", "MNE", "SDN", "SSD", "PAK", "BGD")
  targets <- c("SRB-2006-2008", "SUD-1956-2011", "PAK-1949-1971")

  stop_iso3 <- whep:::.successor_iso3_map(
    targets,
    vocab,
    reused_iso3_policy = "stop_at_iso3"
  )
  testthat::expect_identical(stop_iso3[["SRB-2006-2008"]], "SRB")
  testthat::expect_identical(stop_iso3[["SUD-1956-2011"]], "SDN")
  testthat::expect_identical(stop_iso3[["PAK-1949-1971"]], "PAK")

  desc_iso3 <- whep:::.successor_iso3_map(
    targets,
    vocab,
    reused_iso3_policy = "descend_partition"
  )
  desc_stops <- whep:::.successor_stop_map(
    targets,
    vocab,
    reused_iso3_policy = "descend_partition"
  )
  testthat::expect_identical(desc_iso3[["SRB-2006-2008"]], c("KOS", "SRB"))
  testthat::expect_identical(desc_iso3[["SUD-1956-2011"]], c("SDN", "SSD"))
  testthat::expect_identical(desc_iso3[["PAK-1949-1971"]], c("BGD", "PAK"))
  testthat::expect_identical(
    desc_stops[["SRB-2006-2008"]],
    c("KOS-2008-2025", "SRB-2008-2025")
  )
  testthat::expect_identical(
    desc_stops[["SUD-1956-2011"]],
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_identical(
    desc_stops[["PAK-1949-1971"]],
    c("BGD-1971-2025", "PAK-1971-2025")
  )

  # Input hygiene: NAs dropped, duplicates deduplicated, empty input -> empty.
  cleaned <- whep:::.successor_stop_map(
    c("SRB-2006-2008", NA_character_, "SRB-2006-2008"),
    vocab,
    reused_iso3_policy = "descend_partition"
  )
  testthat::expect_identical(names(cleaned), "SRB-2006-2008")
  testthat::expect_identical(
    whep:::.successor_iso3_map(character(0), vocab),
    stats::setNames(list(), character(0))
  )

  # Invalid policy fails arg_match.
  testthat::expect_error(
    whep:::.successor_iso3_map(
      "SRB-2006-2008",
      vocab,
      reused_iso3_policy = "all"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.successor_stop_map(
      "SRB-2006-2008",
      vocab,
      reused_iso3_policy = "all"
    ),
    class = "rlang_error"
  )
})

testthat::test_that(".polity_descendant_map computes full transitive closure and terminates on cycles", {
  desc <- whep:::.polity_descendant_map(
    c(
      "F248-1991-1992",
      "F51-1947-1993",
      "CEM-1800-2025",
      NA_character_,
      "F51-1947-1993"
    )
  )
  testthat::expect_identical(
    names(desc),
    c("F248-1991-1992", "F51-1947-1993", "CEM-1800-2025")
  )
  # Includes intermediate unions (SCG-1992-2006, SRB-2006-2008) as well as leaves.
  testthat::expect_true(all(
    c(
      "SCG-1992-2006",
      "SRB-2006-2008",
      "SRB-2008-2025",
      "KOS-2008-2025",
      "MNE-2006-2025",
      "HRV-1992-2025"
    ) %in%
      desc[["F248-1991-1992"]]
  ))
  testthat::expect_identical(
    desc[["F51-1947-1993"]],
    c("CZE-1993-2025", "SVK-1993-2025")
  )
  testthat::expect_identical(desc[["CEM-1800-2025"]], character(0))

  # Acyclicity invariant: no polity is its own descendant in the shipped snapshot.
  all_codes <- whep::polities$polity_code
  all_desc <- whep:::.polity_descendant_map(all_codes)
  self_hits <- purrr::imap_lgl(all_desc, function(d, code) code %in% d)
  testthat::expect_false(any(self_hits))

  # Synthetic cycle terminates cleanly and excludes the starting node itself.
  testthat::local_mocked_bindings(
    .polity_successor_edges = function() {
      list(A = "B", B = "C", C = "A")
    },
    .package = "whep"
  )
  cyc_desc <- whep:::.polity_descendant_map("A", max_depth = 10L)
  testthat::expect_identical(cyc_desc[["A"]], c("B", "C"))

  # max_depth = 1L stops after direct children; max_depth = 0L returns empty.
  testthat::expect_identical(
    whep:::.polity_descendant_map("A", max_depth = 1L)[["A"]],
    "B"
  )
  testthat::expect_identical(
    whep:::.polity_descendant_map("A", max_depth = 0L)[["A"]],
    character(0)
  )
})

testthat::test_that(".routed_part_edges and .routed_part_container resolve manual-territory parts", {
  edges <- whep:::.routed_part_edges()
  testthat::expect_s3_class(edges, "tbl_df")
  testthat::expect_named(
    edges,
    c("member_code", "container_code", "start_year", "end_year")
  )
  testthat::expect_gt(nrow(edges), 0L)

  routed_cw <- whep::polity_area_crosswalk$polity_code[
    whep::polity_area_crosswalk$map_match_route %in% "manual-territory"
  ]
  testthat::expect_true(all(edges$member_code %in% routed_cw))

  # Real half-open transition, back-cast nearest period, passthrough, and NA.
  codes <- c(
    "ISR-RA-1967-2025",
    "ISR-RA-1967-2025",
    "ISR-RA-1967-2025",
    "ISR-RA-1967-2025",
    "SRB-XK-2006-2008",
    "ESP-1846-1914",
    NA_character_
  )
  years <- c(1950L, 1978L, 1979L, 2030L, 1970L, 1970L, 1970L)
  resolved <- whep:::.routed_part_container(codes, years)
  testthat::expect_identical(
    resolved,
    c(
      "ISR-1967-1979",
      "ISR-1967-1979",
      "ISR-1979-2025",
      "ISR-1979-2025",
      "SRB-2006-2008",
      "ESP-1846-1914",
      NA_character_
    )
  )

  # Empty input returns empty character vector.
  testthat::expect_identical(
    whep:::.routed_part_container(character(0), integer(0)),
    character(0)
  )

  # Exact distance tie between two disjoint edges picks the earlier start_year.
  testthat::local_mocked_bindings(
    .routed_part_edges = function() {
      tibble::tribble(
        ~member_code, ~container_code, ~start_year, ~end_year,
        "PART-1",     "EARLY",         1900L,       1910L,
        "PART-1",     "LATE",          1912L,       1920L
      )
    },
    .package = "whep"
  )
  # Year 1910 is distance 1 from [1900, 1910) (end_year - 1 = 1909) and
  # distance 2 from [1912, 1920); year 1911 is distance 2 from EARLY and
  # distance 1 from LATE; let's also check an exact tie at gap of 1 year.
  testthat::expect_identical(
    whep:::.routed_part_container(c("PART-1", "PART-1"), c(1910L, 1911L)),
    c("EARLY", "LATE")
  )

  testthat::local_mocked_bindings(
    .routed_part_edges = function() {
      tibble::tribble(
        ~member_code, ~container_code, ~start_year, ~end_year,
        "PART-1",     "LATE",          1911L,       1920L,
        "PART-1",     "EARLY",         1900L,       1910L
      )
    },
    .package = "whep"
  )
  # Year 1910 is distance 1 from both [1900, 1910) and [1911, 1920): tie breaks
  # to smaller start_year (EARLY), regardless of edge row order.
  testthat::expect_identical(
    whep:::.routed_part_container("PART-1", 1910L),
    "EARLY"
  )
})
