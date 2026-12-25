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
