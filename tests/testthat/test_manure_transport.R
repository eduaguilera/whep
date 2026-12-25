.toy_sources <- function(surplus = 10) {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~surplus_n,
    ~surplus_c,
    ~surplus_vs,
    2020L,
    "ESP",
    "1.5_40",
    surplus,
    surplus * 9,
    surplus * 0.6
  )
}

.toy_sinks <- function(r1 = 4, r2 = 6, terr2 = "ESP") {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~room_n,
    2020L,
    "ESP",
    "1_40",
    r1,
    2020L,
    terr2,
    "2_40",
    r2
  )
}

test_that(".ring_offsets(1) reproduces the king-move stencil", {
  ring <- whep:::.ring_offsets(1)
  king <- whep:::.king_move_offsets()
  key <- function(d) sort(paste(d$dlon, d$dlat))
  expect_equal(key(ring), key(king))
  expect_equal(nrow(ring), 8L)
})

test_that("transport conserves N, C and VS (transported + residual = surplus)", {
  res <- whep::allocate_manure_transport(.toy_sources(10), .toy_sinks())
  expect_equal(sum(res$applied_n), 10, tolerance = 1e-8)
  expect_equal(sum(res$applied_c), 90, tolerance = 1e-8)
  expect_equal(sum(res$applied_vs), 6, tolerance = 1e-8)
})

test_that("room-weighted split fills neighbours in proportion to room", {
  res <- whep::allocate_manure_transport(.toy_sources(10), .toy_sinks(4, 6))
  tr <- res[res$kind == "transported", ]
  expect_equal(tr$applied_n[tr$sub_territory == "1_40"], 4, tolerance = 1e-6)
  expect_equal(tr$applied_n[tr$sub_territory == "2_40"], 6, tolerance = 1e-6)
  expect_false("residual" %in% res$kind) # all 10 placed
})

test_that("a sink never receives more than its room; rest is residual", {
  # Total room 5 < surplus 10 -> 5 transported, 5 residual at the source cell.
  res <- whep::allocate_manure_transport(.toy_sources(10), .toy_sinks(2, 3))
  expect_equal(sum(res$applied_n), 10, tolerance = 1e-8)
  tr <- res[res$kind == "transported", ]
  expect_equal(tr$applied_n[tr$sub_territory == "1_40"], 2, tolerance = 1e-6)
  expect_equal(tr$applied_n[tr$sub_territory == "2_40"], 3, tolerance = 1e-6)
  resid <- res[res$kind == "residual", ]
  expect_equal(resid$sub_territory, "1.5_40")
  expect_equal(resid$applied_n, 5, tolerance = 1e-6)
})

test_that("transport stays within the polity (cross_polity = FALSE)", {
  # "2_40" is in FRA: it must not receive; only the ESP sink "1_40" (room 4) can.
  res <- whep::allocate_manure_transport(
    .toy_sources(10),
    .toy_sinks(4, 6, terr2 = "FRA")
  )
  tr <- res[res$kind == "transported", ]
  expect_equal(nrow(tr), 1L)
  expect_equal(tr$sub_territory, "1_40")
  expect_equal(tr$applied_n, 4, tolerance = 1e-6) # capped at the ESP sink's room
  expect_equal(sum(res$applied_n), 10, tolerance = 1e-8) # 4 + 6 residual
})

test_that("over-subscribed sink is shared and capped under contention", {
  # Two sources flank a single sink with room 8; each offers 6 -> demand 12,
  # scaled to room 8 (4 each); 2 each left as residual.
  sources <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~surplus_n,
    ~surplus_c,
    ~surplus_vs,
    2020L,
    "ESP",
    "1_40",
    6,
    54,
    3.6,
    2020L,
    "ESP",
    "2_40",
    6,
    54,
    3.6
  )
  sink <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~room_n,
    2020L,
    "ESP",
    "1.5_40",
    8
  )
  res <- whep::allocate_manure_transport(sources, sink)
  tr <- res[res$kind == "transported", ]
  expect_equal(sum(tr$applied_n), 8, tolerance = 1e-6) # sink filled to room
  expect_equal(tr$applied_n[tr$sub_territory == "1.5_40"], 8, tolerance = 1e-6)
  resid <- res[res$kind == "residual", ]
  expect_equal(sum(resid$applied_n), 4, tolerance = 1e-6) # two each unsent
  expect_equal(sum(res$applied_n), 12, tolerance = 1e-8)
})

test_that("a source with no reachable sink keeps its whole surplus as residual", {
  far <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~room_n,
    2020L,
    "ESP",
    "50_10",
    100
  )
  res <- whep::allocate_manure_transport(.toy_sources(10), far)
  expect_false("transported" %in% res$kind)
  expect_equal(res$applied_n, 10, tolerance = 1e-8)
  expect_equal(res$kind, "residual")
})

test_that("repeated rows for a cell are summed, not partially dropped", {
  # Two rows for the same source cell (4 + 6) and a roomy sink: all 10 t must
  # transport, none lost (regression: duplicate keys once leaked mass).
  src <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~surplus_n,
    ~surplus_c,
    ~surplus_vs,
    2020L,
    "ESP",
    "1.5_40",
    4,
    36,
    2.4,
    2020L,
    "ESP",
    "1.5_40",
    6,
    54,
    3.6
  )
  sink <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~room_n,
    2020L,
    "ESP",
    "1_40",
    100
  )
  res <- whep::allocate_manure_transport(src, sink)
  expect_equal(sum(res$applied_n), 10, tolerance = 1e-8)
  expect_equal(sum(res$applied_c), 90, tolerance = 1e-8)
  expect_equal(sum(res$applied_vs), 6, tolerance = 1e-8)
  tr <- res[res$kind == "transported", ]
  expect_equal(tr$applied_n, 10, tolerance = 1e-6)
})

test_that("allocate_manure_transport guards bad input", {
  expect_error(
    whep::allocate_manure_transport(
      .toy_sources(),
      .toy_sinks(),
      options = list(n_rings = 0)
    ),
    "n_rings"
  )
  bad_src <- dplyr::select(.toy_sources(), -"surplus_c")
  expect_error(
    whep::allocate_manure_transport(bad_src, .toy_sinks()),
    "source_cells"
  )
  bad_snk <- dplyr::select(.toy_sinks(), -"room_n")
  expect_error(
    whep::allocate_manure_transport(.toy_sources(), bad_snk),
    "sink_cells"
  )
})

# ---- Audit regression tests (MT1-MT7) ----

.mk_mt_restricted <- function(df) {
  marker <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  whep::whep_carry_access(df, marker)
}

test_that("allocate_manure_transport preserves restricted provenance", {
  r_src <- .mk_mt_restricted(.toy_sources(10))
  r_snk <- .mk_mt_restricted(.toy_sinks())

  out_src <- whep::allocate_manure_transport(r_src, .toy_sinks())
  out_snk <- whep::allocate_manure_transport(.toy_sources(10), r_snk)
  out_empty <- whep::allocate_manure_transport(r_src[0L, ], .toy_sinks())
  out_dt <- whep::allocate_manure_transport(
    .mk_mt_restricted(data.table::as.data.table(.toy_sources(10))),
    .toy_sinks()
  )

  expect_identical(whep::whep_data_access(out_src), "restricted")
  expect_identical(whep::whep_data_access(out_snk), "restricted")
  expect_identical(whep::whep_data_access(out_empty), "restricted")
  expect_identical(whep::whep_data_access(out_dt), "restricted")
  expect_null(attr(out_dt, ".internal.selfref"))
})

test_that(".transport_options and .ring_offsets reject bad n_rings", {
  bad_rings <- list(
    NA_integer_,
    NA_real_,
    NaN,
    Inf,
    -Inf,
    -1,
    0,
    1.5,
    "1",
    c(1L, 2L)
  )
  for (r in bad_rings) {
    expect_error(
      whep::allocate_manure_transport(
        .toy_sources(),
        .toy_sinks(),
        options = list(n_rings = r)
      ),
      "n_rings"
    )
    expect_error(whep:::.ring_offsets(r), "n_rings")
  }
  expect_error(
    whep::allocate_manure_transport(
      .toy_sources(),
      .toy_sinks(),
      options = NULL
    ),
    "options"
  )
  expect_error(
    whep::allocate_manure_transport(
      .toy_sources(),
      .toy_sinks(),
      options = "bad"
    ),
    "options"
  )
})

test_that("allocate_manure_transport rejects non-finite or negative masses", {
  src_dup_na <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~surplus_n, ~surplus_c, ~surplus_vs,
    2020L, "ESP",      "1.5_40",       10,         90,         6,
    2020L, "ESP",      "1.5_40",       NA_real_,   0,          0
  )
  expect_error(
    whep::allocate_manure_transport(src_dup_na, .toy_sinks()),
    "surplus_n"
  )
  for (col in c("surplus_n", "surplus_c", "surplus_vs")) {
    for (bad_val in list(NA_real_, NaN, Inf, -Inf, -1)) {
      s <- .toy_sources(10)
      s[[col]] <- bad_val
      expect_error(whep::allocate_manure_transport(s, .toy_sinks()), col)
    }
  }
  for (bad_val in list(NA_real_, NaN, Inf, -Inf, -1)) {
    k <- .toy_sinks()
    k$room_n[1L] <- bad_val
    expect_error(whep::allocate_manure_transport(.toy_sources(), k), "room_n")
  }
  s_chr <- dplyr::mutate(.toy_sources(), surplus_n = "10")
  expect_error(
    whep::allocate_manure_transport(s_chr, .toy_sinks()),
    "surplus_n"
  )
  k_chr <- dplyr::mutate(.toy_sinks(), room_n = "4")
  expect_error(
    whep::allocate_manure_transport(.toy_sources(), k_chr),
    "room_n"
  )
  expect_error(
    whep::allocate_manure_transport(list(a = 1), .toy_sinks()),
    "source_cells"
  )
  expect_error(
    whep::allocate_manure_transport(.toy_sources(), list(a = 1)),
    "sink_cells"
  )
})

test_that("allocate_manure_transport rejects NA keys and bad cell ids", {
  bad_src_cell <- dplyr::mutate(.toy_sources(), sub_territory = NA_character_)
  bad_snk_cell <- dplyr::mutate(.toy_sinks(), sub_territory = NA_character_)
  expect_error(
    whep::allocate_manure_transport(bad_src_cell, bad_snk_cell),
    "sub_territory"
  )
  for (cid in c("bad_cell", "1.5", "1.5_40_extra", "Inf_40", "NaN_40")) {
    s <- dplyr::mutate(.toy_sources(), sub_territory = cid)
    expect_no_warning(
      expect_error(
        whep::allocate_manure_transport(s, .toy_sinks()),
        "sub_territory"
      )
    )
    k <- dplyr::mutate(.toy_sinks(), sub_territory = cid)
    expect_no_warning(
      expect_error(
        whep::allocate_manure_transport(.toy_sources(), k),
        "sub_territory"
      )
    )
  }

  # cli glue metacharacters in bad cell id must not evaluate
  s_glue <- dplyr::mutate(.toy_sources(), sub_territory = "{1+1}")
  err <- tryCatch(
    whep::allocate_manure_transport(s_glue, .toy_sinks()),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "\\{1\\+1\\}")

  # NA territory and NA year must not match NA == NA
  s_na_t <- dplyr::mutate(.toy_sources(), territory = NA_character_)
  k_na_t <- dplyr::mutate(.toy_sinks(), territory = NA_character_)
  expect_error(
    whep::allocate_manure_transport(s_na_t, k_na_t),
    "territory"
  )
  s_na_y <- dplyr::mutate(.toy_sources(), year = NA_integer_)
  k_na_y <- dplyr::mutate(.toy_sinks(), year = NA_integer_)
  expect_error(whep::allocate_manure_transport(s_na_y, k_na_y), "year")

  # Direct internal .transport_flows() also never phantom-matches NA == NA.
  src_na_i <- whep:::.transport_sources(bad_src_cell)
  snk_na_i <- whep:::.transport_sinks(bad_snk_cell)
  fl_na <- whep:::.transport_flows(src_na_i, snk_na_i, list(n_rings = 1))
  expect_identical(nrow(fl_na), 0L)
})

test_that("allocate_manure_transport handles key types, DT, grouped_df", {
  src_int <- dplyr::mutate(.toy_sources(10), territory = 203L)
  snk_empty <- .toy_sinks()[0L, ]
  out_empty <- whep::allocate_manure_transport(src_int, snk_empty)
  expect_identical(out_empty$territory, "203")
  expect_equal(out_empty$applied_n, 10)
  expect_identical(out_empty$kind, "residual")

  snk_chr <- dplyr::mutate(.toy_sinks(4, 6), territory = "203")
  out_mix <- whep::allocate_manure_transport(src_int, snk_chr)
  expect_equal(sum(out_mix$applied_n), 10, tolerance = 1e-8)
  expect_true(all(out_mix$kind == "transported"))

  ref <- whep::allocate_manure_transport(.toy_sources(10), .toy_sinks())
  dt_src <- data.table::as.data.table(
    dplyr::mutate(.toy_sources(10), extra_col = "keep_out")
  )
  dt_snk <- data.table::as.data.table(
    dplyr::mutate(.toy_sinks(), extra_col = "keep_out")
  )
  out_dt <- whep::allocate_manure_transport(dt_src, dt_snk)
  expect_identical(out_dt, ref)
  expect_null(attr(out_dt, ".internal.selfref"))
  expect_true(data.table::is.data.table(dt_src))
  expect_true("extra_col" %in% names(dt_src))

  out_grp <- whep::allocate_manure_transport(
    dplyr::group_by(.toy_sources(10), territory),
    dplyr::group_by(.toy_sinks(), territory)
  )
  expect_identical(out_grp, ref)
  expect_false(dplyr::is_grouped_df(out_grp))
})

test_that(".transport_flows keeps consistent column schema when empty", {
  s1 <- whep:::.transport_sources(.toy_sources(10))
  k1 <- whep:::.transport_sinks(.toy_sinks())
  s0 <- whep:::.transport_sources(.toy_sources(10)[0L, ])
  k0 <- whep:::.transport_sinks(.toy_sinks()[0L, ])
  k_far <- whep:::.transport_sinks(
    tibble::tibble(
      year = 2020L,
      territory = "ESP",
      sub_territory = "50_10",
      room_n = 10
    )
  )
  opt <- list(n_rings = 1)
  f_match <- whep:::.transport_flows(s1, k1, opt)
  f_nomatch <- whep:::.transport_flows(s1, k_far, opt)
  f_s0 <- whep:::.transport_flows(s0, k1, opt)
  f_k0 <- whep:::.transport_flows(s1, k0, opt)

  expect_identical(names(f_s0), names(f_match))
  expect_identical(names(f_k0), names(f_match))
  expect_identical(names(f_nomatch), names(f_match))
  expect_null(attr(f_match, ".internal.selfref"))
  expect_null(attr(f_nomatch, ".internal.selfref"))
})

test_that("n_rings = 2 reaches second-ring sinks and conserves mass", {
  far2 <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~room_n,
    2020L, "ESP",      "2.5_40",       4,
    2020L, "ESP",      "0.5_41",       6
  )
  out1 <- whep::allocate_manure_transport(.toy_sources(10), far2)
  expect_true(all(out1$kind == "residual"))

  out2 <- whep::allocate_manure_transport(
    .toy_sources(10),
    far2,
    options = list(n_rings = 2)
  )
  expect_true(all(out2$kind == "transported"))
  expect_equal(sum(out2$applied_n), 10, tolerance = 1e-8)
  expect_equal(sum(out2$applied_c), 90, tolerance = 1e-8)
  expect_equal(sum(out2$applied_vs), 6, tolerance = 1e-8)
  expect_identical(nrow(whep:::.ring_offsets(2)), 24L)
})
