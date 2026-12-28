.toy_excretion <- function() {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~n_excretion,
    ~c_excretion,
    ~vs_excretion,
    2020L,
    "ES",
    NA,
    "Cattle_milk",
    100,
    1900,
    60,
    2020L,
    "ES",
    NA,
    "Pigs",
    30,
    270,
    20
  )
}

test_that("split_manure_management conserves N, C and VS across MMS", {
  res <- whep::split_manure_management(.toy_excretion())
  agg <- res |>
    dplyr::summarise(
      n = sum(n_stream),
      c = sum(c_stream),
      vs = sum(vs_stream),
      .by = livestock_category
    )
  cm <- agg[agg$livestock_category == "Cattle_milk", ]
  expect_equal(cm$n, 100)
  expect_equal(cm$c, 1900)
  expect_equal(cm$vs, 60)
  expect_equal(agg$n[agg$livestock_category == "Pigs"], 30)
})

test_that("the grazing (PRP) stream is large for cattle, small for pigs", {
  # Before whep#958 the placeholder gave swine no pasture row at all. GLEAM
  # 2.0 Tab. 4.8 gives backyard pigs 5 percent pasture in every one of its ten
  # regions, so pigs now carry a small grazing stream; cattle keep a large
  # one. Both halves of the table are checked, because the loss stage treats
  # grazing and collected manure differently and the two must stay apart.
  res <- whep::split_manure_management(.toy_excretion())
  cattle <- res[res$livestock_category == "Cattle_milk", ]
  pigs <- res[res$livestock_category == "Pigs", ]
  expect_true("grazing" %in% cattle$stream)
  expect_true("Pasture/Range/Paddock" %in% cattle$mms_type)
  expect_gt(sum(cattle$n_stream[cattle$stream == "grazing"]) / 100, 0.4)
  expect_lt(sum(pigs$n_stream[pigs$stream == "grazing"]) / 30, 0.05)
  expect_true(all(res$method_mms == "gleam_2_0/regional_default"))

  old <- whep::split_manure_management(
    .toy_excretion(),
    options = list(mms_shares = "placeholder")
  )
  old_pigs <- old[old$livestock_category == "Pigs", ]
  expect_false("grazing" %in% old_pigs$stream)
  expect_true(all(old$method_mms == "placeholder/regional_default"))
})

test_that("split_manure_management guards bad input", {
  expect_error(
    whep::split_manure_management(
      .toy_excretion(),
      options = list(mms_source = "x")
    ),
    "mms_source"
  )
  bad <- .toy_excretion()
  bad$n_excretion <- NULL
  expect_error(whep::split_manure_management(bad), "missing")
})

# Regional MMS shares (#466) -------------------------------------------------

# One cattle row per territory, so the MMS fractions read straight off n_stream.
.cattle_in <- function(territory) {
  tibble::tibble(
    year = 2020L,
    territory = territory,
    sub_territory = NA,
    livestock_category = "Cattle_milk",
    n_excretion = 100,
    c_excretion = 1900,
    vs_excretion = 60
  )
}

.mms_fracs <- function(res) {
  stats::setNames(res$n_stream / 100, res$mms_type)[
    sort(res$mms_type)
  ]
}

test_that("region_specific reaches the North America and Latin America mixes", {
  # Regression for #466: .mms_shares() filtered regional_mms_distribution to
  # region == "Global" unconditionally, so the region-specific rows were
  # unreachable and every territory got the Global split. USA-1959-2025 is the
  # USA (GLEAM "North America"), BRA-1909-2025 Brazil (GLEAM "Central & South
  # America", IPCC "Latin America"). The values are the GLEAM 2.0 ingest
  # (whep#958): the mean of Tab. 4.2 (dairy) and Tab. 4.3 (beef) for each
  # region, with drylot folded into solid storage.
  opt <- list(mms_source = "region_specific")
  usa <- whep::split_manure_management(
    .cattle_in("USA-1959-2025"),
    options = opt
  )
  bra <- whep::split_manure_management(
    .cattle_in("BRA-1909-2025"),
    options = opt
  )

  expect_equal(
    .mms_fracs(usa),
    c(
      "Anaerobic Lagoon" = 0.135,
      "Daily Spread" = 0.05,
      "Liquid/Slurry" = 0.135,
      "Pasture/Range/Paddock" = 0.275,
      "Solid Storage" = 0.405
    )
  )
  expect_equal(
    .mms_fracs(bra),
    c(
      "Pasture/Range/Paddock" = 0.73,
      "Solid Storage" = 0.27
    )
  )
  # The Global cattle split is 0.4435 grazing; neither region may collapse to
  # it, which is what #466 broke.
  global_prp <- 0.443522579379146
  expect_false(isTRUE(all.equal(
    unname(.mms_fracs(usa)[["Pasture/Range/Paddock"]]),
    global_prp
  )))
  expect_false(isTRUE(all.equal(
    unname(.mms_fracs(bra)[["Pasture/Range/Paddock"]]),
    global_prp
  )))
})

test_that("mms_shares selects the table half, and rejects anything else", {
  # whep#958 replaced the unsourced placeholder with the GLEAM 2.0 ingest and
  # kept the placeholder selectable. The default must be the sourced half, the
  # placeholder must still reproduce the exact pre-whep#958 split, and an
  # unknown name must abort rather than silently pick one.
  gleam <- whep::split_manure_management(.cattle_in("USA-1959-2025"))
  old <- whep::split_manure_management(
    .cattle_in("USA-1959-2025"),
    options = list(mms_shares = "placeholder")
  )
  expect_equal(
    .mms_fracs(old),
    c(
      "Daily Spread" = 0.05,
      "Liquid/Slurry" = 0.15,
      "Pasture/Range/Paddock" = 0.50,
      "Solid Storage" = 0.30
    )
  )
  expect_equal(
    .mms_fracs(gleam),
    c(
      "Anaerobic Lagoon" = 0.016,
      "Daily Spread" = 0.009,
      "Liquid/Slurry" = 0.084530612244898,
      "Pasture/Range/Paddock" = 0.443522579379146,
      "Solid Storage" = 0.446946808375956
    )
  )
  expect_false(isTRUE(all.equal(.mms_fracs(gleam), .mms_fracs(old))))
  # Mass is conserved under either half.
  expect_equal(sum(gleam$n_stream), 100)
  expect_equal(sum(old$n_stream), 100)
  expect_error(
    whep::split_manure_management(
      .cattle_in("USA-1959-2025"),
      options = list(mms_shares = "gleam_3_0")
    ),
    "mms_shares"
  )
})

test_that("region_specific leaves the default split untouched", {
  # The default is the status quo: every territory keeps the Global rows even
  # where a region-specific row exists.
  usa <- whep::split_manure_management(.cattle_in("USA-1959-2025"))
  expect_equal(
    .mms_fracs(usa),
    c(
      "Anaerobic Lagoon" = 0.016,
      "Daily Spread" = 0.009,
      "Liquid/Slurry" = 0.084530612244898,
      "Pasture/Range/Paddock" = 0.443522579379146,
      "Solid Storage" = 0.446946808375956
    )
  )
  expect_true(all(usa$method_mms == "gleam_2_0/regional_default"))
})

test_that("region_specific falls back to Global and conserves mass", {
  opt <- list(mms_source = "region_specific")
  # USA-1959-2025 and KEN-1963-2025 (IPCC "Africa") both resolve to a region the
  # GLEAM 2.0 ingest has rows for. "ES" is neither a polity_code nor an ISO3:
  # it must resolve to no region instead of aborting, and fall back to the
  # Global rows, which is the branch under test.
  excretion <- dplyr::bind_rows(
    .cattle_in("KEN-1963-2025"),
    dplyr::mutate(.cattle_in("USA-1959-2025"), livestock_category = "Sheep"),
    dplyr::mutate(.cattle_in("ES"), livestock_category = "Cattle_milk")
  )
  res <- whep::split_manure_management(excretion, options = opt)

  global <- whep::split_manure_management(excretion)
  unresolved <- function(d) {
    dplyr::arrange(d[d$territory == "ES", ], mms_type)$n_stream
  }
  expect_equal(unresolved(res), unresolved(global))
  # The two territories that DO resolve must not have fallen back with it.
  expect_false(isTRUE(all.equal(
    dplyr::arrange(res, territory, mms_type)$n_stream,
    dplyr::arrange(global, territory, mms_type)$n_stream
  )))
  expect_true(all(res$method_mms == "gleam_2_0/region_specific"))
  # Mass is conserved per input row under either source.
  totals <- res |>
    dplyr::summarise(
      n = sum(n_stream),
      c = sum(c_stream),
      vs = sum(vs_stream),
      .by = c(territory, livestock_category)
    )
  expect_true(all(abs(totals$n - 100) < 1e-9))
  expect_true(all(abs(totals$c - 1900) < 1e-9))
  expect_true(all(abs(totals$vs - 60) < 1e-9))
})

test_that("region_specific adds and drops no rows", {
  opt <- list(mms_source = "region_specific")
  excretion <- dplyr::bind_rows(
    .cattle_in("USA-1959-2025"),
    .cattle_in("BRA-1909-2025"),
    .cattle_in("KEN-1963-2025"),
    dplyr::mutate(.cattle_in("USA-1959-2025"), livestock_category = "Pigs")
  )
  a <- whep::split_manure_management(excretion)
  b <- whep::split_manure_management(excretion, options = opt)
  key <- function(d) {
    d |>
      dplyr::distinct(year, territory, sub_territory, livestock_category) |>
      nrow()
  }
  expect_equal(key(a), key(b))
  expect_equal(sum(a$n_stream), sum(b$n_stream))
  # North American swine swap Daily Spread for an Anaerobic Lagoon, so the MMS
  # vocabulary the split emits is allowed to differ; the territories are not.
  expect_setequal(unique(a$territory), unique(b$territory))
})

test_that("the loss stage handles the lagoon MMS under either half", {
  # Under the placeholder "Anaerobic Lagoon" appeared only for North American
  # swine, so the Global split could never emit it and the downstream loss
  # tables were never exercised on it. The GLEAM 2.0 ingest puts it in the
  # Global swine split too, so both paths now reach it.
  # apply_management_losses() aborts on a missing EF3, loss fraction or
  # post-storage C:N, so reaching it at all is the assertion.
  swine <- dplyr::mutate(
    .cattle_in("USA-1959-2025"),
    livestock_category = "Pigs"
  )
  split <- whep::split_manure_management(
    swine,
    options = list(mms_source = "region_specific")
  )
  expect_true("Anaerobic Lagoon" %in% split$mms_type)
  expect_true(
    "Anaerobic Lagoon" %in% whep::split_manure_management(swine)$mms_type
  )
  expect_false(
    "Anaerobic Lagoon" %in%
      whep::split_manure_management(
        swine,
        options = list(mms_shares = "placeholder")
      )$mms_type
  )

  res <- whep::apply_management_losses(split)
  lagoon <- res[res$mms_type == "Anaerobic Lagoon", ]
  expect_equal(nrow(lagoon), 1L)
  expect_true(all(!is.na(lagoon$applied_n) & lagoon$applied_n > 0))
  expect_equal(
    sum(
      res$applied_n +
        res$n_volatilized +
        res$n_leached +
        res$n2o_direct_n +
        res$n2_n
    ),
    100,
    tolerance = 1e-8
  )
})

test_that(".mms_region_of resolves polity_code territories to IPCC regions", {
  expect_equal(
    whep:::.mms_region_of(c(
      "USA-1959-2025",
      "BRA-1909-2025",
      "DEU-1990-2025",
      "KEN-1963-2025",
      "ES",
      NA
    )),
    c(
      "North America",
      "Latin America",
      "Western Europe",
      "Africa",
      NA,
      NA
    )
  )
  # An ISO3 literal is also resolved via polity_regions.
  expect_equal(whep:::.mms_region_of("ESP"), "Western Europe")
})

test_that("apply_management_losses conserves N (applied + losses = excreted)", {
  res <- whep::apply_management_losses(
    whep::split_manure_management(.toy_excretion())
  )
  bal <- res |>
    dplyr::mutate(
      total_out = applied_n + n_volatilized + n_leached + n2o_direct_n + n2_n
    ) |>
    dplyr::summarise(out = sum(total_out), .by = livestock_category)
  expect_equal(
    bal$out[bal$livestock_category == "Cattle_milk"],
    100,
    tolerance = 1e-8
  )
  expect_equal(bal$out[bal$livestock_category == "Pigs"], 30, tolerance = 1e-8)
})

test_that("grazing keeps full N, collected loses N, N2 = 3x N2O-N", {
  res <- whep::apply_management_losses(
    whep::split_manure_management(.toy_excretion())
  )
  graz <- res[res$stream == "grazing", ]
  coll <- res[res$stream == "collected", ]
  expect_true(all(
    graz$n_volatilized == 0 &
      graz$n_leached == 0 &
      graz$n2o_direct_n == 0 &
      graz$n2_n == 0
  ))
  expect_true(all(graz$applied_n > 0))
  expect_true(all(coll$n_volatilized > 0))
  expect_true(all(coll$applied_n > 0))
  expect_equal(res$n2_n, 3 * res$n2o_direct_n)
  expect_equal(
    res$n2o_indirect_n,
    res$n_volatilized * 0.010 + res$n_leached * 0.011
  )
  expect_true(all(res$method_losses == "ipcc_2019_tier2"))
})

test_that("apply_management_losses conserves C and VS, applied C:N post-storage", {
  res <- whep::apply_management_losses(
    whep::split_manure_management(.toy_excretion())
  )
  bal <- res |>
    dplyr::summarise(
      c_tot = sum(applied_c + c_lost),
      vs_tot = sum(applied_vs + vs_destroyed),
      .by = livestock_category
    )
  expect_equal(
    bal$c_tot[bal$livestock_category == "Cattle_milk"],
    1900,
    tolerance = 1e-8
  )
  expect_equal(
    bal$vs_tot[bal$livestock_category == "Cattle_milk"],
    60,
    tolerance = 1e-8
  )
  # Grazing deposition loses no carbon in storage (fresh excreta).
  graz <- res[res$stream == "grazing", ]
  expect_true(all(abs(graz$c_lost) < 1e-6))
  # Collected streams shift to the post-storage C:N: solid storage retains C
  # (N volatilizes faster, C:N rises, c_lost = 0), liquid/slurry loses C.
  coll <- res[res$stream == "collected" & res$applied_n > 0, ]
  expect_true(all(coll$c_lost >= -1e-9))
  expect_true(any(coll$c_lost > 0))
  expect_true(all(res$applied_vs >= 0 & res$vs_destroyed >= -1e-9))
  # Applied C:N differs from fresh-excreta C:N for collected streams.
  excreta_cn <- res$applied_c[res$stream == "grazing"] /
    res$applied_n[res$stream == "grazing"]
  coll_cn <- coll$applied_c / coll$applied_n
  expect_false(isTRUE(all.equal(coll_cn, rep(excreta_cn[1], length(coll_cn)))))
})

test_that("grazing retains full C and VS even above storage C:N cap", {
  # Sheep Excreta C:N is 12.4; feed a high-C:N excretion (C:N = 25) so the
  # storage cap would bite the grazing stream if it were applied. It must not:
  # the in-situ stream undergoes no storage and keeps its full C and VS.
  high_cn <- tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~n_excretion,
    ~c_excretion,
    ~vs_excretion,
    2020L,
    "ES",
    NA,
    "Sheep",
    100,
    2500,
    200
  )
  res <- whep::apply_management_losses(
    whep::split_manure_management(high_cn)
  )
  graz <- res[res$stream == "grazing", ]
  frac <- graz$applied_n / 100
  expect_true(all(abs(graz$applied_c - 2500 * frac) < 1e-8))
  expect_true(all(abs(graz$applied_vs - 200 * frac) < 1e-8))
  expect_true(all(abs(graz$c_lost) < 1e-8))
  expect_true(all(abs(graz$vs_destroyed) < 1e-8))
})

test_that("apply_management_losses guards bad input", {
  ok <- whep::split_manure_management(.toy_excretion())
  expect_error(
    whep::apply_management_losses(ok, options = list(method = "x")),
    "method"
  )
  bad <- ok
  bad$mms_type <- NULL
  expect_error(whep::apply_management_losses(bad), "missing")
})

# The shared MMS-share resolver (#679) ---------------------------------------

test_that(".resolve_mms_shares serves both engines' region columns", {
  # #679: the Tier-2 methane engine and the manure split used to carry two
  # implementations of one rule. The resolver is now shared, and the only
  # thing that differs between the two call sites is the name of the column
  # holding the region -- "region" for the methane engine, "mms_region" for the
  # split. Both must resolve to the same region-specific mix.
  methane_shape <- tibble::tibble(
    species_gen = "Cattle",
    region = "Latin America"
  ) |>
    whep:::.resolve_mms_shares("region")
  split_shape <- tibble::tibble(
    species_gen = "Cattle",
    mms_region = "Latin America"
  ) |>
    whep:::.resolve_mms_shares("mms_region")

  expect_equal(
    dplyr::arrange(methane_shape, mms_type)$fraction,
    dplyr::arrange(split_shape, mms_type)$fraction
  )
  expect_equal(sum(methane_shape$fraction), 1)
  expect_setequal(
    methane_shape$mms_type,
    c("Pasture/Range/Paddock", "Solid Storage")
  )
})

test_that(".resolve_mms_shares falls back to the Global mix", {
  # The fallback branch: an unmatched region, an NA region, and no region
  # column at all must all give the Global split for that species -- never a
  # dropped row and never a missing fraction (#201).
  global <- tibble::tibble(species_gen = "Cattle") |>
    whep:::.resolve_mms_shares() |>
    dplyr::arrange(mms_type)

  purrr::walk(list("not a region", NA_character_), function(case) {
    got <- tibble::tibble(species_gen = "Cattle", region = case) |>
      whep:::.resolve_mms_shares("region") |>
      dplyr::arrange(mms_type)
    expect_equal(got$mms_type, global$mms_type)
    expect_equal(got$fraction, global$fraction)
  })

  # A real region label the table has no rows for takes the same branch. The
  # GLEAM 2.0 ingest covers all nine labels for cattle, so the case is only
  # reachable through a species the source leaves a gap for: Tab. 4.5 and 4.6
  # publish no Oceania column for either buffalo herd.
  buffalo_global <- tibble::tibble(species_gen = "Buffalo") |>
    whep:::.resolve_mms_shares() |>
    dplyr::arrange(mms_type)
  buffalo_oce <- tibble::tibble(
    species_gen = "Buffalo",
    region = "Oceania"
  ) |>
    whep:::.resolve_mms_shares("region") |>
    dplyr::arrange(mms_type)
  expect_equal(buffalo_oce$mms_type, buffalo_global$mms_type)
  expect_equal(buffalo_oce$fraction, buffalo_global$fraction)

  # A named region column the rows do not carry also takes the Global branch.
  absent <- tibble::tibble(species_gen = "Cattle") |>
    whep:::.resolve_mms_shares("region") |>
    dplyr::arrange(mms_type)
  expect_equal(absent$fraction, global$fraction)
  expect_equal(sum(global$fraction), 1)
})

test_that(".resolve_mms_shares keeps every input row, matched or not", {
  rows <- tidyr::expand_grid(
    species_gen = unique(whep::regional_mms_distribution$species),
    region = c(unique(whep::regional_mms_distribution$region), "Africa", NA)
  ) |>
    dplyr::mutate(row_id = dplyr::row_number())

  res <- whep:::.resolve_mms_shares(rows, "region")

  expect_setequal(res$row_id, rows$row_id)
  expect_false(anyNA(res$fraction))
  expect_false(anyNA(res$mms_type))
  # Mass conservation: each input row's shares sum to one.
  sums <- res |>
    dplyr::summarise(total = sum(fraction), .by = row_id)
  expect_true(all(abs(sums$total - 1) < 1e-12))
})

test_that("both engines see the same MMS mix for one territory", {
  # Cross-engine agreement, the point of the dedup: Brazil (BRA-1909-2025,
  # IPCC "Latin America") must get the same MMS fractions through the methane
  # engine's region column as through split_manure_management().
  split <- whep::split_manure_management(
    .cattle_in("BRA-1909-2025"),
    options = list(mms_source = "region_specific")
  )
  engine <- tibble::tibble(
    species_gen = "Cattle",
    region = whep:::.mms_region_of("BRA-1909-2025")
  ) |>
    whep:::.resolve_mms_shares("region")

  expect_equal(
    stats::setNames(split$n_stream / 100, split$mms_type)[
      sort(split$mms_type)
    ],
    stats::setNames(engine$fraction, engine$mms_type)[sort(engine$mms_type)]
  )
})

testthat::test_that("storage carbon loss comes from the sourced table, per system", {
  # whep#1006: the loss used to be a side effect of a C:N cap, so it moved
  # whenever the excreted composition moved, with no coefficient changing.
  # It is now its own coefficient and must depend on the SYSTEM alone.
  coefs <- whep:::.storage_c_loss_coefs()
  testthat::expect_true(all(
    c("mms_type", "species", "c_loss_fraction", "basis", "source", "note") %in%
      names(coefs)
  ))
  # Every row carries a source. A coefficient without one is the thing the
  # package forbids.
  testthat::expect_true(all(nzchar(coefs$source)))
  testthat::expect_true(all(coefs$c_loss_fraction >= 0))
  testthat::expect_true(all(coefs$c_loss_fraction < 1))

  # The systems with no storage stage lose nothing, by definition.
  no_storage <- coefs[
    coefs$mms_type %in% c("Pasture/Range/Paddock", "Daily Spread"),
  ]
  testthat::expect_true(all(no_storage$c_loss_fraction == 0))

  # Solid systems lose far more than slurry: heaps are aerobic and warm.
  solid <- coefs$c_loss_fraction[
    coefs$mms_type == "Solid Storage" & coefs$species == "All_species"
  ]
  liquid <- coefs$c_loss_fraction[
    coefs$mms_type == "Liquid/Slurry" & coefs$species == "Cattle"
  ]
  testthat::expect_gt(solid, liquid)
  testthat::expect_equal(solid, 0.420)
  testthat::expect_equal(liquid, 0.110)
})

testthat::test_that("the loss no longer depends on the excreted C:N", {
  # The regression test for the defect itself. Two excretion frames identical
  # except in carbon: the FRACTION lost must be the same, because storage
  # mineralises a share of what it is given. Under the old cap the low-carbon
  # frame lost proportionally far less, which is how a coefficient change
  # nobody made moved a published loss.
  base <- .toy_excretion()
  rich <- dplyr::mutate(base, c_excretion = .data$c_excretion * 2)
  frac <- function(exc) {
    l <- whep::apply_management_losses(whep::split_manure_management(exc))
    keep <- l$stream != "grazing"
    sum(l$c_lost[keep]) / sum(l$c_lost[keep] + l$applied_c[keep])
  }
  testthat::expect_equal(frac(base), frac(rich), tolerance = 1e-9)
})

testthat::test_that("an MMS with no loss coefficient aborts", {
  # A system missing from the table must not silently lose nothing.
  out <- tibble::tibble(
    mms_type = "Some New System",
    cn_species = "Cattle",
    c_stream = 100
  )
  testthat::expect_error(
    whep:::.attach_storage_c_loss(out),
    "storage carbon-loss fraction"
  )
})

testthat::test_that("a species with no published value takes the table's fallback row", {
  # The fallback is a row in the CSV, not a default in the code, so it is
  # visible in the data. Sheep have no Kupper value; they take All_species.
  out <- tibble::tibble(
    mms_type = c("Liquid/Slurry", "Liquid/Slurry", "Liquid/Slurry"),
    cn_species = c("Cattle", "Pigs", "Sheep"),
    c_stream = 100
  )
  got <- whep:::.attach_storage_c_loss(out)
  testthat::expect_equal(got$c_loss_fraction, c(0.110, 0.128, 0.110))
})

test_that("apply_management_losses reads the selected Table 11.3 edition", {
  # whep#1245: EF5 is 0.011 in the 2019 Refinement (Table 11.3 (Updated),
  # p. 11.26) and 0.0075 in the 2006 Guidelines (Table 11.3, p. 11.24); EF4 is
  # 0.010 in both. Only the indirect N2O moves; applied N is untouched because
  # indirect N2O is a sub-flux of the volatilised and leached N.
  split <- whep::split_manure_management(.toy_excretion())
  ref2019 <- whep::apply_management_losses(split)
  gl2006 <- whep::apply_management_losses(
    split,
    options = list(indirect_n2o_source = "ipcc_2006")
  )
  expect_equal(
    gl2006$n2o_indirect_n,
    gl2006$n_volatilized * 0.010 + gl2006$n_leached * 0.0075
  )
  expect_equal(gl2006$applied_n, ref2019$applied_n)
  expect_true(all(ref2019$method_indirect_n2o == "ipcc_2019"))
  expect_true(all(gl2006$method_indirect_n2o == "ipcc_2006"))
  expect_error(
    whep::apply_management_losses(
      split,
      options = list(indirect_n2o_source = "ipcc_1996")
    ),
    "indirect_n2o_source"
  )
})

test_that("apply_management_losses reads the 2019 EF3 unless told not to", {
  # whep#601: the loss stage shares the engine's EF3, so it reads the 2019
  # Refinement Table 10.21 (Updated) by default -- solid storage 0.010 where
  # the as-shipped table held 0.005 -- and records which in
  # `method_direct_n2o`. The grazing stream carries no management N2O either
  # way, and the N balance still closes.
  split <- whep::split_manure_management(.cattle_in("ESP-1800-2025"))
  new <- whep::apply_management_losses(split)
  old <- whep::apply_management_losses(
    split,
    options = list(ef3_source = "as_shipped")
  )
  solid_new <- new[new$mms_type == "Solid Storage", ]
  solid_old <- old[old$mms_type == "Solid Storage", ]
  stream <- split$n_stream[split$mms_type == "Solid Storage"]

  expect_equal(solid_new$n2o_direct_n, stream * 0.010)
  expect_equal(solid_old$n2o_direct_n, stream * 0.005)
  expect_equal(unique(new$method_direct_n2o), "ipcc_2019; slurry_crust_half")
  expect_equal(unique(old$method_direct_n2o), "as_shipped")
  expect_true(all(new$n2o_direct_n[new$stream == "grazing"] == 0))
  expect_equal(
    sum(
      new$applied_n +
        new$n_volatilized +
        new$n_leached +
        new$n2o_direct_n +
        new$n2_n
    ),
    sum(split$n_stream),
    tolerance = 1e-8
  )
  expect_error(
    whep::apply_management_losses(split, list(ef3_source = "x")),
    class = "rlang_error"
  )
  # The liquid-slurry stream takes the crust share selected.
  slurry <- function(crust) {
    out <- whep::apply_management_losses(
      split,
      options = list(slurry_crust = crust)
    )
    out$n2o_direct_n[out$mms_type == "Liquid/Slurry"]
  }
  stream_liquid <- split$n_stream[split$mms_type == "Liquid/Slurry"]
  expect_equal(slurry("half"), stream_liquid * 0.0025)
  expect_equal(slurry("none"), stream_liquid * 0)
  expect_equal(slurry("all"), stream_liquid * 0.005)
})

test_that("zero-row split and losses preserve exact character/numeric column types", {
  ex0 <- .toy_excretion()[0L, ]
  sp0 <- whep::split_manure_management(ex0)
  lo0 <- whep::apply_management_losses(sp0)
  expect_identical(nrow(sp0), 0L)
  expect_identical(nrow(lo0), 0L)
  expect_type(sp0$stream, "character")
  expect_type(lo0$stream, "character")
  expect_type(lo0$applied_n, "double")
  expect_type(lo0$applied_vs, "double")
  expect_type(lo0$n_volatilized, "double")
  expect_type(lo0$n_leached, "double")
  expect_type(lo0$n2o_direct_n, "double")
  # Must bind cleanly with a non-empty table without vctrs type mismatch.
  lo1 <- whep::apply_management_losses(
    whep::split_manure_management(.toy_excretion())
  )
  expect_no_error(dplyr::bind_rows(lo0, lo1))
})

# Policy 11: pure polity_code operation and parity (#1674) -------------------

test_that(".mms_region_of resolves native polity_code strings and dissolved polities", {
  polity_codes <- c(
    "USA-1959-2025",
    "BRA-1909-2025",
    "DEU-1990-2025",
    "KEN-1963-2025",
    "F228-1922-1991"
  )
  expect_identical(
    whep:::.mms_region_of(polity_codes),
    c(
      "North America",
      "Latin America",
      "Western Europe",
      "Africa",
      "Eastern Europe"
    )
  )
  expect_identical(
    whep:::.mms_region_of(c("USA-1959-2025", "ESP", "ES", NA)),
    c("North America", "Western Europe", NA, NA)
  )
})

test_that("split_manure_management and losses run on pure polity_code", {
  opt <- list(mms_source = "region_specific")
  ex_pol_terr <- dplyr::bind_rows(
    .cattle_in("USA-1959-2025"),
    .cattle_in("BRA-1909-2025")
  )
  ex_pol_col <- ex_pol_terr |>
    dplyr::rename(polity_code = "territory")
  ex_rep_col <- ex_pol_terr |>
    dplyr::rename(reporting_polity_code = "territory")

  sp_terr <- whep::split_manure_management(ex_pol_terr, options = opt)
  sp_col <- whep::split_manure_management(ex_pol_col, options = opt)
  sp_rep <- whep::split_manure_management(ex_rep_col, options = opt)

  expect_false("area_code" %in% names(sp_terr))
  expect_identical(sp_col, sp_terr)
  expect_identical(sp_rep, sp_terr)

  lo_pol <- whep::apply_management_losses(sp_terr)
  expect_false("area_code" %in% names(lo_pol))
  expect_equal(
    sum(
      lo_pol$applied_n +
        lo_pol$n_volatilized +
        lo_pol$n_leached +
        lo_pol$n2o_direct_n +
        lo_pol$n2_n
    ),
    sum(ex_pol_terr$n_excretion),
    tolerance = 1e-8
  )
})

test_that("apply_management_losses matches pasture_n2o = 'exclude' on Ch. 10", {
  # Both engines price managed manure N2O under IPCC 2019 Vol 4 Ch 10
  # (Table 10.21 EF3 and Table 10.22 FracGasMS/FracLeachMS) and zero the
  # grazing (Pasture/Range/Paddock) stream when pasture_n2o = "exclude" is set.
  ex <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "USA-1959-2025", NA, "Cattle_milk", 5000, 95000, 3000,
    2020L, "BRA-1909-2025", NA, "Cattle_meat", 4000, 76000, 2400,
    2020L, "DEU-1990-2025", NA, "Pigs",        1500, 13500, 1000
  )
  split <- whep::split_manure_management(
    ex,
    options = list(mms_source = "region_specific")
  )
  losses <- whep::apply_management_losses(split)

  grazing_in <- dplyr::filter(split, .data$stream == "grazing")
  grazing <- dplyr::filter(losses, .data$stream == "grazing")
  expect_true(all(grazing$n2o_direct_n == 0))
  expect_true(all(grazing$n2o_indirect_n == 0))
  expect_equal(grazing$applied_n, grazing_in$n_stream)

  mgmt_sum <- losses |>
    dplyr::summarise(
      dir_n2o_kg = sum(.data$n2o_direct_n) * 44 / 28,
      ind_n2o_kg = sum(.data$n2o_indirect_n) * 44 / 28,
      .by = c("territory", "livestock_category")
    ) |>
    dplyr::arrange(.data$territory, .data$livestock_category)

  lvst_in <- tibble::tribble(
    ~year, ~polity_code,    ~species,            ~species_gen, ~heads, ~n_excretion,
    2020L, "USA-1959-2025", "Cattle, dairy",     "Cattle",     1,      5000,
    2020L, "BRA-1909-2025", "Cattle, non-dairy", "Cattle",     1,      4000,
    2020L, "DEU-1990-2025", "Pigs",              "Swine",      1,      1500
  )
  lvst_excl <- lvst_in |>
    whep:::.calc_direct_n2o(
      options = list(mms_region = "resolve", pasture_n2o = "exclude")
    ) |>
    whep:::.calc_indirect_n2o(
      options = list(mms_region = "resolve", pasture_n2o = "exclude")
    ) |>
    dplyr::arrange(.data$polity_code, .data$species)

  expect_equal(
    lvst_excl$manure_n2o_direct,
    mgmt_sum$dir_n2o_kg,
    tolerance = 1e-10
  )
  expect_equal(
    lvst_excl$manure_n2o_indirect,
    mgmt_sum$ind_n2o_kg,
    tolerance = 1e-10
  )
})

test_that("split_manure_management and apply_management_losses preserve restricted provenance", {
  ex <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category, ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",       100,          1200,         2500,
    2020L, "UNKNOWN-POL",   NA_character_,  "Pigs",              30,           300,          600
  )
  ex_r <- whep::whep_carry_access(
    dplyr::mutate(ex, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  sp_reg <- whep::split_manure_management(
    ex_r,
    options = list(mms_source = "region_specific")
  )
  expect_identical(whep::whep_data_access(sp_reg), "restricted")
  expect_null(attr(sp_reg, ".internal.selfref"))
  expect_equal(sum(sp_reg$n_stream), sum(ex$n_excretion), tolerance = 1e-12)

  sp_empty <- whep::split_manure_management(ex_r[0L, ])
  expect_identical(whep::whep_data_access(sp_empty), "restricted")
  expect_equal(nrow(sp_empty), 0L)

  ls_out <- whep::apply_management_losses(sp_reg)
  expect_identical(whep::whep_data_access(ls_out), "restricted")
  expect_null(attr(ls_out, ".internal.selfref"))

  ls_empty <- whep::apply_management_losses(sp_empty)
  expect_identical(whep::whep_data_access(ls_empty), "restricted")
  expect_equal(nrow(ls_empty), 0L)
})

# ---- Offline mathematical invariants, edge cases & provenance ---------------

testthat::test_that("all taxonomy categories conserve MMS fractions, N, C, and VS across options and regions", {
  bridge <- whep:::.species_taxonomy_bridge()
  polities <- c(
    "USA-1959-2025",
    "BRA-1909-2025",
    "DEU-1990-2025",
    "KEN-1963-2025",
    "IND-1947-2025",
    "CHN-1950-2025",
    "AUS-1901-2025",
    "RUS-1992-2025",
    "UNKNOWN-POL"
  )
  ex_all <- tidyr::expand_grid(
    year = c(2015L, 2020L),
    territory = polities,
    livestock_category = bridge$livestock_category
  ) |>
    dplyr::mutate(
      sub_territory = dplyr::if_else(
        .data$year == 2015L,
        "sub_a",
        NA_character_
      ),
      n_excretion = 120,
      c_excretion = 1800,
      vs_excretion = 90
    )

  for (ms in c("gleam_2_0", "placeholder")) {
    for (src in c("regional_default", "region_specific")) {
      sp <- whep::split_manure_management(
        ex_all,
        options = list(mms_shares = ms, mms_source = src)
      )
      lo <- whep::apply_management_losses(sp)

      # Per-input-row MMS fractions are strictly in (0, 1] and sum to 1.
      sp_fracs <- sp$n_stream / 120
      testthat::expect_true(all(sp_fracs > 0 & sp_fracs <= 1 + 1e-12))
      sp_sums <- sp |>
        dplyr::summarise(
          n_tot = sum(.data$n_stream),
          c_tot = sum(.data$c_stream),
          vs_tot = sum(.data$vs_stream),
          .by = c("year", "territory", "sub_territory", "livestock_category")
        )
      testthat::expect_equal(nrow(sp_sums), nrow(ex_all))
      testthat::expect_true(all(abs(sp_sums$n_tot - 120) < 1e-10))
      testthat::expect_true(all(abs(sp_sums$c_tot - 1800) < 1e-9))
      testthat::expect_true(all(abs(sp_sums$vs_tot - 90) < 1e-10))

      # Row-wise N, C, VS conservation and non-negativity in loss stage.
      n_out <- lo$applied_n +
        lo$n_volatilized +
        lo$n_leached +
        lo$n2o_direct_n +
        lo$n2_n
      testthat::expect_equal(n_out, sp$n_stream, tolerance = 1e-10)
      testthat::expect_equal(
        lo$applied_c + lo$c_lost,
        sp$c_stream,
        tolerance = 1e-9
      )
      testthat::expect_equal(
        lo$applied_vs + lo$vs_destroyed,
        sp$vs_stream,
        tolerance = 1e-10
      )
      testthat::expect_true(all(
        lo$applied_n >= 0 & lo$applied_c >= 0 & lo$applied_vs >= 0
      ))
      testthat::expect_true(all(
        lo$n_volatilized >= 0 &
          lo$n_leached >= 0 &
          lo$n2o_direct_n >= 0 &
          lo$n2_n >= 0 &
          lo$n2o_indirect_n >= 0 &
          lo$c_lost >= -1e-12 &
          lo$vs_destroyed >= -1e-12
      ))

      # Grazing stream always maps to Excreta and incurs zero storage losses.
      graz <- lo[lo$stream == "grazing", ]
      testthat::expect_true(all(graz$manure_type == "Excreta"))
      testthat::expect_true(all(graz$n_volatilized == 0 & graz$n_leached == 0))
      testthat::expect_true(all(graz$n2o_direct_n == 0 & graz$n2_n == 0))
      testthat::expect_true(all(
        graz$c_lost == 0 & abs(graz$vs_destroyed) < 1e-12
      ))
    }
  }
})

testthat::test_that("split and losses are linear, row-order invariant, and idempotent", {
  ex <- dplyr::bind_rows(
    .cattle_in("USA-1959-2025"),
    dplyr::mutate(.cattle_in("BRA-1909-2025"), livestock_category = "Sheep"),
    dplyr::mutate(.cattle_in("ES"), livestock_category = "Pigs")
  )
  opt <- list(mms_source = "region_specific")
  ord_cols <- c("year", "territory", "livestock_category", "mms_type")
  sort_tbl <- function(d) {
    dplyr::arrange(d, dplyr::across(dplyr::all_of(ord_cols)))
  }

  sp1 <- whep::split_manure_management(ex, options = opt)
  lo1 <- whep::apply_management_losses(sp1)

  # Homogeneity of degree 1 under positive scaling k = 3.7.
  k <- 3.7
  ex_k <- dplyr::mutate(
    ex,
    n_excretion = .data$n_excretion * k,
    c_excretion = .data$c_excretion * k,
    vs_excretion = .data$vs_excretion * k
  )
  sp_k <- whep::split_manure_management(ex_k, options = opt)
  lo_k <- whep::apply_management_losses(sp_k)
  testthat::expect_equal(sp_k$n_stream, sp1$n_stream * k, tolerance = 1e-10)
  testthat::expect_equal(lo_k$applied_n, lo1$applied_n * k, tolerance = 1e-10)
  testthat::expect_equal(lo_k$applied_c, lo1$applied_c * k, tolerance = 1e-10)
  testthat::expect_equal(lo_k$applied_vs, lo1$applied_vs * k, tolerance = 1e-10)

  # Row-order invariance and deterministic idempotency.
  ex_rev <- ex[rev(seq_len(nrow(ex))), ]
  sp_rev <- whep::split_manure_management(ex_rev, options = opt)
  lo_rev <- whep::apply_management_losses(sp_rev)
  testthat::expect_equal(sort_tbl(sp_rev), sort_tbl(sp1))
  testthat::expect_equal(sort_tbl(lo_rev), sort_tbl(lo1))
  testthat::expect_identical(
    whep::split_manure_management(ex, options = opt),
    sp1
  )
  testthat::expect_identical(whep::apply_management_losses(sp1), lo1)
})

testthat::test_that("apply_management_losses obeys IPCC Eq. 10.34 bedding N and bedding_c_loss options", {
  sp <- whep::split_manure_management(.cattle_in("ESP-1800-2025"))
  sp_bed <- sp |>
    dplyr::mutate(
      n_bedding = dplyr::if_else(
        .data$mms_type == "Solid Storage",
        12,
        NA_real_
      ),
      c_bedding = dplyr::if_else(
        .data$mms_type == "Solid Storage",
        500,
        NA_real_
      )
    )

  lo_base <- whep::apply_management_losses(sp)
  lo_same <- whep::apply_management_losses(
    sp_bed,
    options = list(bedding_c_loss = "same_as_excreta")
  )
  lo_none <- whep::apply_management_losses(
    sp_bed,
    options = list(bedding_c_loss = "none")
  )

  sol_b <- lo_base[lo_base$mms_type == "Solid Storage", ]
  sol_s <- lo_same[lo_same$mms_type == "Solid Storage", ]
  sol_n <- lo_none[lo_none$mms_type == "Solid Storage", ]

  # IPCC 2019 Eq. 10.34: bedding N adds 1:1 to applied_n with zero effect on
  # storage volatilization, leaching, direct N2O, N2, or indirect N2O.
  testthat::expect_equal(sol_s$applied_n - sol_b$applied_n, 12)
  testthat::expect_equal(sol_n$applied_n - sol_b$applied_n, 12)
  testthat::expect_equal(sol_s$n_volatilized, sol_b$n_volatilized)
  testthat::expect_equal(sol_s$n_leached, sol_b$n_leached)
  testthat::expect_equal(sol_s$n2o_direct_n, sol_b$n2o_direct_n)
  testthat::expect_equal(sol_s$n2_n, sol_b$n2_n)
  testthat::expect_equal(sol_s$n2o_indirect_n, sol_b$n2o_indirect_n)

  # Bedding C: 42% lost under same_as_excreta, 0% lost under none; C conserved
  # under both; VS stays strictly excreta-only.
  testthat::expect_equal(sol_s$applied_c - sol_b$applied_c, 500 * (1 - 0.420))
  testthat::expect_equal(sol_s$c_lost - sol_b$c_lost, 500 * 0.420)
  testthat::expect_equal(sol_n$applied_c - sol_b$applied_c, 500)
  testthat::expect_equal(sol_n$c_lost, sol_b$c_lost)
  testthat::expect_equal(lo_same$applied_vs, lo_base$applied_vs)
  testthat::expect_equal(lo_none$applied_vs, lo_base$applied_vs)
  testthat::expect_equal(
    lo_same$applied_c + lo_same$c_lost,
    sp_bed$c_stream + dplyr::coalesce(sp_bed$c_bedding, 0),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    lo_none$applied_c + lo_none$c_lost,
    sp_bed$c_stream + dplyr::coalesce(sp_bed$c_bedding, 0),
    tolerance = 1e-10
  )

  # NA bedding values coerce to 0 on non-bedded streams and method tag records option.
  testthat::expect_equal(
    lo_same$n_bedding[lo_same$mms_type != "Solid Storage"],
    rep(0, nrow(lo_same) - 1L)
  )
  testthat::expect_true(all(lo_same$method_bedding_c == "same_as_excreta"))
  testthat::expect_true(all(lo_none$method_bedding_c == "none"))

  testthat::expect_error(
    whep::apply_management_losses(
      sp_bed,
      options = list(bedding_c_loss = "half")
    ),
    class = "rlang_error"
  )
})

testthat::test_that("ipcc_2019_refinement EF3 source and slurry_crust variants match and conserve N", {
  sp <- whep::split_manure_management(.cattle_in("ESP-1800-2025"))
  liquid_n <- sp$n_stream[sp$mms_type == "Liquid/Slurry"]

  expected_ef <- c(half = 0.0025, none = 0, all = 0.005)
  for (crust in names(expected_ef)) {
    lo_ref <- whep::apply_management_losses(
      sp,
      options = list(ef3_source = "ipcc_2019_refinement", slurry_crust = crust)
    )
    lo_std <- whep::apply_management_losses(
      sp,
      options = list(ef3_source = "ipcc_2019", slurry_crust = crust)
    )
    testthat::expect_equal(
      unique(lo_ref$method_direct_n2o),
      paste0("ipcc_2019_refinement; slurry_crust_", crust)
    )
    testthat::expect_equal(
      lo_ref$n2o_direct_n[lo_ref$mms_type == "Liquid/Slurry"],
      liquid_n * unname(expected_ef[[crust]]),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      lo_ref$n2o_direct_n,
      lo_std$n2o_direct_n,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      sum(
        lo_ref$applied_n +
          lo_ref$n_volatilized +
          lo_ref$n_leached +
          lo_ref$n2o_direct_n +
          lo_ref$n2_n
      ),
      sum(sp$n_stream),
      tolerance = 1e-10
    )
  }

  testthat::expect_error(
    whep::apply_management_losses(sp, options = list(slurry_crust = "quarter")),
    class = "rlang_error"
  )
  testthat::expect_identical(
    whep:::.ef3_animal_class(c(
      "Cattle",
      "Buffalo",
      "Poultry",
      "Swine",
      "Sheep",
      "Goats",
      "Horses"
    )),
    c(
      "cattle_poultry_pigs",
      "cattle_poultry_pigs",
      "cattle_poultry_pigs",
      "cattle_poultry_pigs",
      "sheep_other",
      "sheep_other",
      "sheep_other"
    )
  )
  testthat::expect_identical(
    whep:::.ef3_method_tag("as_shipped", "all"),
    "as_shipped"
  )
  testthat::expect_identical(
    whep:::.ef3_method_tag("ipcc_2019", "none"),
    "ipcc_2019; slurry_crust_none"
  )
})

testthat::test_that("manure management handles zero/NA excretion, bad columns/labels, data.table, and block helpers", {
  # Zero excretion yields exact zero outputs with no NaN.
  ex_zero <- dplyr::mutate(
    .cattle_in("ESP-1800-2025"),
    n_excretion = 0,
    c_excretion = 0,
    vs_excretion = 0
  )
  lo_zero <- whep::apply_management_losses(whep::split_manure_management(
    ex_zero
  ))
  testthat::expect_true(all(
    lo_zero$applied_n == 0 & !is.nan(lo_zero$applied_n)
  ))
  testthat::expect_true(all(
    lo_zero$applied_c == 0 & !is.nan(lo_zero$applied_c)
  ))
  testthat::expect_true(all(
    lo_zero$applied_vs == 0 & !is.nan(lo_zero$applied_vs)
  ))

  # NA excretion stays isolated to the NA row and does not taint sibling rows.
  ex_na <- dplyr::bind_rows(
    .cattle_in("ESP-1800-2025"),
    dplyr::mutate(
      .cattle_in("USA-1959-2025"),
      n_excretion = NA_real_,
      c_excretion = NA_real_,
      vs_excretion = NA_real_
    )
  )
  lo_na <- whep::apply_management_losses(whep::split_manure_management(ex_na))
  es_rows <- lo_na[lo_na$territory == "ESP-1800-2025", ]
  us_rows <- lo_na[lo_na$territory == "USA-1959-2025", ]
  testthat::expect_false(anyNA(es_rows$applied_n))
  testthat::expect_true(all(is.na(us_rows$applied_n)))

  # Unknown and NA livestock_category abort cleanly.
  for (bad_cat in c("Unicorns", NA_character_)) {
    ex_bad <- dplyr::mutate(
      .cattle_in("ESP-1800-2025"),
      livestock_category = bad_cat
    )
    testthat::expect_error(
      whep::split_manure_management(ex_bad),
      "No MMS distribution"
    )
  }

  # Unknown mms_type or loss_category abort cleanly in apply_management_losses().
  sp_ok <- whep::split_manure_management(.cattle_in("ESP-1800-2025"))
  testthat::expect_error(
    whep::apply_management_losses(
      dplyr::mutate(sp_ok, mms_type = "Unknown_MMS")
    ),
    "Missing loss fraction or EF3"
  )
  testthat::expect_error(
    whep::apply_management_losses(
      dplyr::mutate(sp_ok, loss_category = "Unknown_Cat")
    ),
    "Missing loss fraction or EF3"
  )

  # Every checked required column triggers a clear missing-column abort.
  for (col in c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "n_excretion",
    "c_excretion",
    "vs_excretion"
  )) {
    bad_ex <- .cattle_in("ESP-1800-2025")
    bad_ex[[col]] <- NULL
    testthat::expect_error(whep::split_manure_management(bad_ex), col)
  }
  for (col in c(
    "species_gen",
    "mms_type",
    "loss_category",
    "cn_species",
    "stream",
    "n_stream",
    "c_stream",
    "vs_stream"
  )) {
    bad_sp <- sp_ok
    bad_sp[[col]] <- NULL
    testthat::expect_error(whep::apply_management_losses(bad_sp), col)
  }

  # 0-row excretion with polity_code / reporting_polity_code works cleanly.
  ex0_pol <- .cattle_in("ESP-1800-2025")[0L, ] |>
    dplyr::rename(polity_code = "territory")
  sp0_pol <- whep::split_manure_management(ex0_pol)
  testthat::expect_identical(nrow(sp0_pol), 0L)
  testthat::expect_true("territory" %in% names(sp0_pol))
  testthat::expect_identical(nrow(whep::apply_management_losses(sp0_pol)), 0L)

  # data.table inputs: immutable, tibble output, no selfref, provenance kept.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  ex_dt <- whep::whep_carry_access(
    data.table::as.data.table(.cattle_in("ESP-1800-2025")),
    tag
  )
  snap_ex <- serialize(ex_dt, NULL)
  sp_dt <- whep::split_manure_management(
    ex_dt,
    options = list(mms_source = "region_specific")
  )
  testthat::expect_identical(serialize(ex_dt, NULL), snap_ex)
  testthat::expect_s3_class(sp_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(sp_dt))
  testthat::expect_null(attr(sp_dt, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(sp_dt), "restricted")

  sp_dt_in <- whep::whep_carry_access(data.table::as.data.table(sp_dt), tag)
  snap_sp <- serialize(sp_dt_in, NULL)
  lo_dt <- whep::apply_management_losses(sp_dt_in)
  testthat::expect_identical(serialize(sp_dt_in, NULL), snap_sp)
  testthat::expect_s3_class(lo_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(lo_dt))
  testthat::expect_null(attr(lo_dt, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(lo_dt), "restricted")

  # Private block-expansion, region-resolution, and 0-row share-resolver branches.
  testthat::expect_identical(whep:::.mms_region_of(character()), character())
  testthat::expect_identical(
    whep:::.mms_region_of(c("esp", "")),
    c("Western Europe", NA_character_)
  )

  eb0 <- whep:::.expand_share_blocks(character(), "a", "M1", 1)
  testthat::expect_length(eb0$row_idx, 0L)
  eb_empty_s <- whep:::.expand_share_blocks(
    c("a", "b"),
    character(),
    character(),
    numeric()
  )
  testthat::expect_identical(eb_empty_s$row_idx, c(1L, 2L))
  testthat::expect_true(all(is.na(eb_empty_s$mms_type)))
  eb_na_s <- whep:::.expand_share_blocks("a", NA_character_, "M1", 1)
  testthat::expect_true(is.na(eb_na_s$mms_type))
  eb_one <- whep:::.expand_share_blocks(
    "a",
    c("a", "a"),
    c("M1", "M2"),
    c(0.4, 0.6)
  )
  testthat::expect_identical(eb_one$row_idx, c(1L, 1L))
  testthat::expect_equal(eb_one$fraction, c(0.4, 0.6))

  # .resolve_mms_shares 0-row tibble + restricted provenance + placeholder mode.
  r0 <- whep::whep_carry_access(
    tibble::tibble(species_gen = character(), region = character()),
    tag
  )
  res_r0 <- whep:::.resolve_mms_shares(r0, "region", shares = "placeholder")
  testthat::expect_identical(nrow(res_r0), 0L)
  testthat::expect_identical(whep::whep_data_access(res_r0), "restricted")
  testthat::expect_true(all(c("mms_type", "fraction") %in% names(res_r0)))
})

# ---- Regression tests for verified mechanical bugs (W669) -----------------

testthat::test_that("apply_management_losses aborts cleanly when key identifier columns are missing", {
  # Bug 9: .check_split_cols() omitted year, territory, sub_territory, and
  # livestock_category, allowing new_tibble() to embed NULL columns that
  # crashed vctrs at C level (slice.c:188).
  sp_ok <- whep::split_manure_management(.cattle_in("ESP-1800-2025"))
  for (col in c("year", "territory", "sub_territory", "livestock_category")) {
    bad_sp <- sp_ok
    bad_sp[[col]] <- NULL
    testthat::expect_error(whep::apply_management_losses(bad_sp), col)
  }
})

testthat::test_that("applied_vs tracks keep_frac when c_stream == 0 and has zero drift on grazing rows", {
  # Bug 10: vs_st * app_c_ex / c_st gave 0% VS destruction when c_stream == 0
  # and 1-ULP (7.11e-15) non-zero vs_destroyed on grazing rows.
  ex_c0 <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",
    100,          0,            60
  )
  sp_c0 <- whep::split_manure_management(ex_c0)
  lo_c0 <- whep::apply_management_losses(sp_c0)
  coll <- lo_c0$stream == "collected"
  testthat::expect_gt(sum(lo_c0$vs_destroyed[coll]), 0)
  testthat::expect_equal(
    lo_c0$applied_vs + lo_c0$vs_destroyed,
    sp_c0$vs_stream,
    tolerance = 1e-12
  )
  # Matches positive-C VS destruction exactly for identical vs_excretion.
  ex_pos <- dplyr::mutate(ex_c0, c_excretion = 1900)
  lo_pos <- whep::apply_management_losses(
    whep::split_manure_management(ex_pos)
  )
  testthat::expect_equal(lo_c0$applied_vs, lo_pos$applied_vs, tolerance = 1e-12)
  testthat::expect_equal(
    lo_c0$vs_destroyed,
    lo_pos$vs_destroyed,
    tolerance = 1e-12
  )

  # Grazing rows incur exact 0.0 VS destruction (no 7.11e-15 floating drift).
  ex_all <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk", 100, 1900, 60,
    2020L, "ESP-1800-2025", NA_character_,  "Sheep",       120, 1800, 90,
    2020L, "ESP-1800-2025", NA_character_,  "Goats",       120, 1800, 90,
    2020L, "ESP-1800-2025", NA_character_,  "Poultry",     120, 1800, 90
  )
  lo_all <- whep::apply_management_losses(
    whep::split_manure_management(ex_all)
  )
  graz <- lo_all[lo_all$stream == "grazing", ]
  testthat::expect_true(nrow(graz) > 0L)
  testthat::expect_true(all(graz$vs_destroyed == 0))
})

testthat::test_that("negative or non-finite n_stream aborts cleanly in apply_management_losses", {
  # Bug 11: negative n_stream clamped applied_n to 0 while keeping negative
  # loss streams, breaking N conservation.
  ex_neg <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~livestock_category,
    ~n_excretion, ~c_excretion, ~vs_excretion,
    2020L, "ESP-1800-2025", NA_character_,  "Cattle_milk",
    -100,         1900,         60
  )
  sp_neg <- whep::split_manure_management(ex_neg)
  testthat::expect_error(
    whep::apply_management_losses(sp_neg),
    class = "whep_manure_invalid_stream"
  )

  sp_ok <- whep::split_manure_management(.cattle_in("ESP-1800-2025"))
  sp_inf <- dplyr::mutate(sp_ok, n_stream = Inf)
  testthat::expect_error(
    whep::apply_management_losses(sp_inf),
    class = "whep_manure_invalid_stream"
  )
})

testthat::test_that(".resolve_mms_shares strips data.table selfref on 0-row data.table input", {
  # Bug 12: 0-row data.table leaked .internal.selfref via tibble::as_tibble().
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  dt0 <- data.table::data.table(species_gen = character(), region = character())
  out0 <- whep:::.resolve_mms_shares(dt0, "region")
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_s3_class(out0, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out0))
  testthat::expect_null(attr(out0, ".internal.selfref"))

  dt0_r <- whep::whep_carry_access(
    data.table::data.table(species_gen = character(), region = character()),
    tag
  )
  out0_r <- whep:::.resolve_mms_shares(dt0_r, "region")
  testthat::expect_identical(whep::whep_data_access(out0_r), "restricted")
  testthat::expect_null(attr(out0_r, ".internal.selfref"))
})

testthat::test_that("apply_management_losses rejects NaN n_stream and storage C-loss aborts on NA MMS", {
  # BUG-11: is.na(NaN) bypassed whep_manure_applied_non_finite, and
  # sort(unique(NA)) silently dropped NA in storage C-loss lookups.
  sp_nan <- tibble::tibble(
    year = 2010L,
    territory = "ESP-1978-2025",
    sub_territory = NA_character_,
    livestock_category = "Cattle_Dairy",
    species_gen = "Cattle",
    loss_category = "Dairy Cattle",
    cn_species = "Cattle",
    mms_type = "Solid Storage",
    stream = "managed",
    n_stream = NaN,
    c_stream = 100,
    vs_stream = 50
  )
  testthat::expect_error(
    whep::apply_management_losses(sp_nan),
    class = "whep_manure_applied_non_finite"
  )

  testthat::expect_error(
    whep:::.attach_storage_c_loss(tibble::tibble(
      mms_type = NA_character_,
      cn_species = "Cattle"
    )),
    "No storage carbon-loss fraction"
  )

  testthat::expect_error(
    whep:::.lookup_storage_c_loss_tbl(
      m_idx = NA_integer_,
      m_vocab = "Solid Storage",
      mms_v = NA_character_,
      cn_species = "Cattle"
    ),
    "No storage carbon-loss fraction"
  )
})
