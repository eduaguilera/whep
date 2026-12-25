# Field-available manure (output shape of apply_management_losses), two streams.
.toy_applied <- function() {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~stream,
    ~applied_n,
    ~applied_c,
    ~applied_vs,
    2020L,
    "ESP",
    NA,
    "Cattle_milk",
    "collected",
    80,
    800,
    40,
    2020L,
    "ESP",
    NA,
    "Cattle_milk",
    "grazing",
    20,
    380,
    12,
    2020L,
    "ESP",
    NA,
    "Pigs",
    "collected",
    30,
    270,
    18
  )
}

# Cropland layer: two crops with West-2014 receptivity weights and tight caps
# (sum cap 108 t N < collected 110 t N) to force a grassland spill.
.toy_crops <- function() {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~crop,
    ~crop_area_ha,
    ~manure_n_receptivity,
    ~crop_n_cap,
    2020L,
    "ESP",
    NA,
    "barley",
    1000,
    359005,
    50,
    2020L,
    "ESP",
    NA,
    "wheat",
    800,
    257384,
    40
  )
}

.toy_grass <- function(cap = 5) {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~grass_area_ha,
    ~grass_n_cap,
    2020L,
    "ESP",
    NA,
    3000,
    cap
  )
}

.toy_gridded <- function(grass_cap = 5) {
  list(crops = .toy_crops(), grass = .toy_grass(grass_cap))
}

test_that("allocate_manure_to_land conserves N, C and VS", {
  res <- whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-8) # collected plus grazed
  expect_equal(sum(res$applied_c), 1450, tolerance = 1e-8) # collected plus grazed
  expect_equal(sum(res$applied_vs), 70, tolerance = 1e-8) # collected plus grazed
})

test_that("grazing excreta is deposited in situ on grassland, uncapped", {
  res <- whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())
  graz <- res[res$source_stream == "grazing", ]
  expect_equal(nrow(graz), 1L)
  expect_equal(graz$land_use, "Grassland")
  expect_true(is.na(graz$crop))
  expect_equal(graz$applied_n, 20)
  expect_equal(graz$applied_c, 380)
  expect_equal(graz$applied_vs, 12)
})

test_that("cropland fills to cap, surplus spills to grassland (cap-and-spill)", {
  res <- whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())
  crop <- res[res$land_use == "Cropland" & res$source_stream == "collected", ]
  # Worked: barley fills to cap 60 (50*1.2), wheat to cap 48 (40*1.2), sum 108.
  expect_equal(crop$applied_n[crop$crop == "barley"], 60, tolerance = 1e-6)
  expect_equal(crop$applied_n[crop$crop == "wheat"], 48, tolerance = 1e-6)
  # No cropland crop row exceeds its cap.
  expect_true(all(crop$applied_n <= c(60, 48) + 1e-6))
  # Leftover 2 t N spills onto grassland (collected stream), within grass cap 5.
  spill <- res[
    res$land_use == "Grassland" & res$source_stream == "collected",
  ]
  expect_equal(spill$applied_n, 2, tolerance = 1e-6)
})

test_that("collected streams carry C and VS at the post-storage bundle ratio", {
  res <- whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())
  coll <- res[res$source_stream == "collected", ]
  # collected bundle: C:N = 1070/110, VS:N = 58/110, applied to every coll row.
  expect_equal(coll$applied_c / coll$applied_n, rep(1070 / 110, nrow(coll)))
  expect_equal(coll$applied_vs / coll$applied_n, rep(58 / 110, nrow(coll)))
})

test_that("over_apply_local routes residual above cap on the source cell", {
  # No grassland sink and tight caps => residual disposed over the local cap.
  g <- list(crops = .toy_crops()) # grass omitted -> grass cap 0
  res <- whep::allocate_manure_to_land(.toy_applied(), g)
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-8)
  over <- res[isTRUE(res$over_cap) | res$over_cap, ]
  over <- res[res$over_cap, ]
  expect_equal(sum(over$applied_n), 2, tolerance = 1e-6) # 110 - 108 cap
  expect_true(all(over$land_use == "Cropland"))
  expect_true(all(res$disposal_method == "over_apply_local"))
})

test_that("disposal warns when a polity disposes more than 5% of collected N", {
  tiny <- .toy_crops()
  tiny$crop_n_cap <- c(10, 10) # *1.2 -> 24 t cap, collected 110 -> ~78% disposed
  expect_warning(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = tiny)
    ),
    "dispos"
  )
})

test_that("unmanaged_disposal and retain_unallocated keep mass in labelled rows", {
  tiny <- .toy_crops()
  tiny$crop_n_cap <- c(10, 10)
  res_u <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = tiny),
    options = list(disposal_method = "unmanaged_disposal")
  ))
  expect_equal(sum(res_u$applied_n), 130, tolerance = 1e-8)
  expect_true("Disposal" %in% res_u$land_use)
  res_r <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = tiny),
    options = list(disposal_method = "retain_unallocated")
  ))
  expect_equal(sum(res_r$applied_n), 130, tolerance = 1e-8)
  expect_true("Unallocated" %in% res_r$land_use)
})

test_that("fixed_ceiling cap uses crop area and the EU Nitrates rate", {
  # 170 kg N/ha * area: barley 1000 ha -> 170 t, wheat 800 ha -> 136 t; both
  # well above collected, so the whole collected pool lands on cropland.
  res <- whep::allocate_manure_to_land(
    .toy_applied(),
    .toy_gridded(),
    options = list(cap_method = "fixed_ceiling")
  )
  crop <- res[res$land_use == "Cropland" & res$source_stream == "collected", ]
  expect_equal(sum(crop$applied_n), 110, tolerance = 1e-6)
  expect_false(any(res$over_cap))
  expect_true(all(res$method_cap == "fixed_ceiling"))
})

test_that("a negative supplied grass_n_cap is floored at 0, not passed through", {
  res <- whep::allocate_manure_to_land(
    .toy_applied(),
    .toy_gridded(grass_cap = -5)
  )
  graz <- res[res$land_use == "Grassland" & res$source_stream == "collected", ]
  expect_true(all(graz$applied_n >= 0))
})

test_that("a negative supplied crop_n_cap is floored at 0, not passed through", {
  crops <- .toy_crops()
  crops$crop_n_cap <- c(-50, 200)
  res <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = crops, grass = .toy_grass())
  )
  crop <- res[res$land_use == "Cropland", ]
  expect_true(all(crop$applied_n >= 0))
  expect_equal(crop$applied_n[crop$crop == "barley"], 0, tolerance = 1e-8)
})

test_that("crop_n_demand allocation uses the demand weight", {
  crops <- .toy_crops()
  crops$crop_n_demand <- c(1, 9) # reverse the receptivity ordering
  crops$crop_n_cap <- c(200, 200) # loose caps: pure proportional split
  res <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = crops, grass = .toy_grass()),
    options = list(method = "crop_n_demand")
  )
  crop <- res[res$land_use == "Cropland", ]
  expect_equal(crop$applied_n[crop$crop == "barley"], 11, tolerance = 1e-6)
  expect_equal(crop$applied_n[crop$crop == "wheat"], 99, tolerance = 1e-6)
  expect_true(all(res$method_allocation == "crop_n_demand"))
})

test_that("allocate_manure_to_land guards bad options and missing layers", {
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(method = "x")
    ),
    "method"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(cap_method = "x")
    ),
    "cap_method"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(disposal_method = "x")
    ),
    "disposal"
  )
  # potential_uptake needs a precomputed crop_n_cap; absence aborts.
  bare <- dplyr::select(.toy_crops(), -"crop_n_cap")
  expect_error(
    whep::allocate_manure_to_land(.toy_applied(), list(crops = bare)),
    "crop_n_cap"
  )
  # missing the crops layer entirely aborts.
  expect_error(whep::allocate_manure_to_land(.toy_applied()), "crops")
})

test_that("an unexpected stream label aborts rather than dropping mass", {
  bad <- .toy_applied()
  bad$stream[1] <- "deposited"
  expect_error(
    whep::allocate_manure_to_land(bad, .toy_gridded()),
    "stream"
  )
})

# Two manure_type collected streams (Solid, Liquid) plus grazing (Excreta),
# same cell/year/territory as .toy_applied() but split across manure_type.
.toy_applied_multitype <- function() {
  tibble::tribble(
    ~year,
    ~territory,
    ~sub_territory,
    ~livestock_category,
    ~stream,
    ~manure_type,
    ~applied_n,
    ~applied_c,
    ~applied_vs,
    2020L,
    "ESP",
    NA,
    "Cattle_milk",
    "collected",
    "Solid",
    80,
    800,
    40,
    2020L,
    "ESP",
    NA,
    "Cattle_milk",
    "grazing",
    "Excreta",
    20,
    380,
    12,
    2020L,
    "ESP",
    NA,
    "Pigs",
    "collected",
    "Liquid",
    30,
    270,
    18
  )
}

test_that("allocate_manure_to_land carries manure_type through the output", {
  res <- whep::allocate_manure_to_land(
    .toy_applied_multitype(),
    .toy_gridded()
  )
  expect_true(rlang::has_name(res, "manure_type"))
  expect_true(all(c("Solid", "Liquid", "Excreta") %in% res$manure_type))
})

test_that("manure_type mass is conserved per type, not just in aggregate", {
  res <- whep::allocate_manure_to_land(
    .toy_applied_multitype(),
    .toy_gridded()
  )
  by_type <- dplyr::summarise(
    res,
    applied_n = sum(.data$applied_n),
    .by = "manure_type"
  )
  expect_equal(
    by_type$applied_n[by_type$manure_type == "Solid"],
    80,
    tolerance = 1e-6
  )
  expect_equal(
    by_type$applied_n[by_type$manure_type == "Liquid"],
    30,
    tolerance = 1e-6
  )
  expect_equal(
    by_type$applied_n[by_type$manure_type == "Excreta"],
    20,
    tolerance = 1e-6
  )
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-8)
})

test_that("grazing rows carry manure_type Excreta, matching .mms_manure_type", {
  res <- whep::allocate_manure_to_land(
    .toy_applied_multitype(),
    .toy_gridded()
  )
  graz <- res[res$source_stream == "grazing", ]
  expect_true(all(graz$manure_type == "Excreta"))
})

test_that("allocate_manure_to_land without a manure_type column keeps its old aggregate totals", {
  # .toy_applied() has no manure_type column: this is the pre-existing input
  # shape every earlier test in this file uses. Totals must be byte-identical
  # to before manure_type was threaded through.
  res <- whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-8)
  expect_equal(sum(res$applied_c), 1450, tolerance = 1e-8)
  expect_equal(sum(res$applied_vs), 70, tolerance = 1e-8)
  # No manure_type supplied: every row falls back to a single implicit type.
  expect_true(rlang::has_name(res, "manure_type"))
  expect_true(all(res$manure_type == "Excreta"))
})

test_that("a present but missing manure_type aborts instead of duplicating mass", {
  applied <- .toy_applied_multitype()
  applied$manure_type[1] <- NA_character_

  expect_error(
    whep::allocate_manure_to_land(applied, .toy_gridded()),
    "manure_type"
  )
})

# whep#226: the internal per-stream and per-manure_type aggregations both
# sum applied N, C and volatile solids without na.rm, so an NA silently
# poisons the whole (year, territory, sub_territory) aggregate instead of
# being caught.
# Real data (whep#972's rule) never puts an NA there -- the internal driver
# guarantees it -- but allocate_manure_to_land() is exported, so a caller can.
# The entry point must abort loudly rather than let the NA propagate or
# (worse) silently zero the group with na.rm = TRUE.
test_that("a non-finite applied_n/applied_c/applied_vs aborts up front", {
  na_n <- .toy_applied()
  na_n$applied_n[1] <- NA_real_
  expect_error(
    whep::allocate_manure_to_land(na_n, .toy_gridded()),
    class = "whep_manure_applied_non_finite"
  )

  na_c <- .toy_applied()
  na_c$applied_c[2] <- NA_real_
  expect_error(
    whep::allocate_manure_to_land(na_c, .toy_gridded()),
    class = "whep_manure_applied_non_finite"
  )

  inf_vs <- .toy_applied()
  inf_vs$applied_vs[3] <- Inf
  expect_error(
    whep::allocate_manure_to_land(inf_vs, .toy_gridded()),
    class = "whep_manure_applied_non_finite"
  )
})

# whep#1043: the allocation weight is the one caller-supplied column the entry
# point never checked, and `.fill_cropland()`'s `sum_w > 0` guard is only safe
# while every weight is non-negative -- an IEEE sum of non-negative terms is
# exactly zero iff every term is zero, but a signed sum cancels down to a
# residue that still passes `> 0`.
# Measured on the unguarded code, from a single 100 t N collection with caps
# that bind on nothing:
#   weights c(6, -4)         -> 300 t N on one crop, -200 t N on the other
#   weights c(0.1, -0.3, 0.2) -> sum_w = 2.78e-17, shares of order 1e16, and
#                                1200 / -2304 / 1200 t N plus 4 t of disposal
# Both conserve N exactly, carry `over_cap = FALSE` and emit no warning, so
# every downstream mass-balance check passes on a negative application.
.weighted_crops <- function(w, col = "manure_n_receptivity") {
  out <- tibble::tibble(
    year = 2020L,
    territory = "ESP",
    sub_territory = NA_character_,
    crop = as.character(seq_along(w)),
    crop_area_ha = 1000,
    crop_n_cap = 1000
  )
  out[[col]] <- w
  out
}

test_that("a negative allocation weight aborts up front", {
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .weighted_crops(c(6, -4)))
    ),
    class = "whep_manure_weight_invalid"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .weighted_crops(c(0.1, -0.3, 0.2)))
    ),
    class = "whep_manure_weight_invalid"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .weighted_crops(c(3, -7), col = "crop_n_demand")),
      options = list(method = "crop_n_demand")
    ),
    class = "whep_manure_weight_invalid"
  )
})

test_that("a non-finite allocation weight aborts up front", {
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .weighted_crops(c(6, NA_real_)))
    ),
    class = "whep_manure_weight_invalid"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .weighted_crops(c(6, Inf)))
    ),
    class = "whep_manure_weight_invalid"
  )
})

test_that("the weight abort names the column and the offending value", {
  err <- rlang::catch_cnd(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .weighted_crops(c(6, -4)))
    ),
    classes = "error"
  )
  msg <- cli::ansi_strip(paste(conditionMessage(err), collapse = " "))
  expect_match(msg, "manure_n_receptivity")
  expect_match(msg, "-4")
})

# The guard must not fire on the boundary it protects. An all-zero weight
# column is legitimate (a cell with no cropland pattern): `sum_w > 0` takes
# its else-branch, every share is 0, and the room-weighted second pass then
# spreads the collected N evenly over the two equal caps. That is the
# behaviour a zero sum is meant to produce, and it is what a signed sum
# cancelling to zero would have produced too -- which is exactly why a
# residue slipping past `> 0` is a defect rather than a rounding nuisance.
test_that("an all-zero weight column falls back to the even split", {
  res <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = .weighted_crops(c(0, 0)))
  ))
  crops <- dplyr::filter(res, .data$land_use == "Cropland")
  expect_equal(nrow(crops), 2L)
  expect_equal(crops$applied_n, c(55, 55), tolerance = 1e-8)
  expect_false(any(crops$over_cap))
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-8)
})

# ---- whep#1034: a crop or grassland layer that joins nothing ----------------

# The applied manure is keyed on the stringified area_code that
# estimate_n_excretion() writes; the toy layers say "ESP" for the same country,
# so they join nothing.
.recoded_applied <- function() {
  dplyr::mutate(.toy_applied(), territory = "203")
}

test_that("a crop layer that joins no stream cannot leave cropland bare", {
  # Unguarded, every tonne of collected N spills onto a roomy grassland: N is
  # conserved exactly, nothing is over cap, and no crop receives any manure.
  unguarded <- testthat::with_mocked_bindings(
    whep::allocate_manure_to_land(
      .recoded_applied(),
      list(
        crops = .toy_crops(),
        grass = dplyr::mutate(.toy_grass(1000), territory = "203")
      )
    ),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = isTRUE(all.equal(sum(unguarded$applied_n), 130)) &&
      !any(unguarded$over_cap) &&
      !any(unguarded$land_use == "Cropland"),
    guard = whep::allocate_manure_to_land(
      .recoded_applied(),
      list(crops = .toy_crops())
    )
  )
})

test_that("a grassland layer that joins no stream cannot read as no sink", {
  # Unguarded, the grassland cap reads as zero and the spill that had room on
  # grassland is over-applied on cropland instead; N is still conserved.
  gridded <- list(
    crops = dplyr::mutate(.toy_crops(), territory = "203"),
    grass = .toy_grass(1000)
  )
  unguarded <- testthat::with_mocked_bindings(
    suppressWarnings(
      whep::allocate_manure_to_land(.recoded_applied(), gridded)
    ),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  spilled <- unguarded$land_use == "Grassland" &
    unguarded$source_stream == "collected"
  expect_supplied_guard(
    identity = isTRUE(all.equal(sum(unguarded$applied_n), 130)) &&
      !any(spilled),
    guard = whep::allocate_manure_to_land(.recoded_applied(), gridded)
  )
})

test_that("the join guards leave a keyed layer, no layer and zero caps alone", {
  expect_no_error(
    whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())
  )
  expect_no_error(suppressWarnings(
    whep::allocate_manure_to_land(.toy_applied(), list(crops = .toy_crops()))
  ))
  # A cap floored to zero did join its stream: a real answer, not an absence.
  expect_no_error(suppressWarnings(
    whep::allocate_manure_to_land(.toy_applied(), .toy_gridded(grass_cap = 0))
  ))
  # No collected manure at all: the crop layer has nothing to join and is
  # not judged.
  grazing_only <- dplyr::filter(.toy_applied(), .data$stream == "grazing")
  expect_no_error(
    whep::allocate_manure_to_land(grazing_only, list(crops = .toy_crops()))
  )
})

# ---- whep#391: split_fates explicit multi-fate residual allocation ----------

test_that("split_fates partitions residual across all 4 fates and conserves mass", {
  tiny <- .toy_crops()
  tiny$crop_n_cap <- c(10, 10) # *1.2 -> 24 t crop cap; collected 110 -> 86 t residual
  shares <- c(
    cropland = 0.25,
    grassland = 0.20,
    forest_natural = 0.35,
    disposal = 0.20
  )

  res <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied_multitype(),
    list(crops = tiny),
    options = list(
      disposal_method = "split_fates",
      residual_fate_shares = shares
    )
  ))

  expect_true(all(res$disposal_method == "split_fates"))
  expect_setequal(
    unique(res$land_use),
    c("Cropland", "Grassland", "Forest_Natural", "Disposal")
  )

  # Exact conservation of N, C, VS overall and per manure_type (< 1e-12).
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-12)
  expect_equal(sum(res$applied_c), 1450, tolerance = 1e-12)
  expect_equal(sum(res$applied_vs), 70, tolerance = 1e-12)
  by_mt <- dplyr::summarise(
    res,
    n = sum(.data$applied_n),
    .by = "manure_type"
  )
  expect_equal(by_mt$n[by_mt$manure_type == "Solid"], 80, tolerance = 1e-12)
  expect_equal(by_mt$n[by_mt$manure_type == "Liquid"], 30, tolerance = 1e-12)
  expect_equal(by_mt$n[by_mt$manure_type == "Excreta"], 20, tolerance = 1e-12)

  # Over-cap rows carry exact shares of the 86 t residual, with over_cap = TRUE.
  over <- dplyr::filter(res, .data$over_cap)
  expect_true(all(over$source_stream == "collected"))
  expect_true(all(is.na(over$crop)))
  over_by_lu <- dplyr::summarise(
    over,
    n = sum(.data$applied_n),
    .by = "land_use"
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Cropland"],
    86 * 0.25,
    tolerance = 1e-12
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Grassland"],
    86 * 0.20,
    tolerance = 1e-12
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Forest_Natural"],
    86 * 0.35,
    tolerance = 1e-12
  )
  expect_equal(
    over_by_lu$n[over_by_lu$land_use == "Disposal"],
    86 * 0.20,
    tolerance = 1e-12
  )

  # Mass reconciliation ledger separates agricultural from non-agricultural fates.
  ledger <- whep::summarize_manure_fates(
    res,
    field_available = .toy_applied_multitype()
  )
  expect_equal(ledger$cropland_n, 24 + 86 * 0.25, tolerance = 1e-12)
  expect_equal(ledger$grassland_n, 20 + 86 * 0.20, tolerance = 1e-12)
  expect_equal(ledger$forest_natural_n, 86 * 0.35, tolerance = 1e-12)
  expect_equal(ledger$disposal_n, 86 * 0.20, tolerance = 1e-12)
  expect_equal(ledger$unallocated_n, 0, tolerance = 1e-12)
  expect_equal(ledger$ag_n, 24 + 20 + 86 * 0.45, tolerance = 1e-12)
  expect_equal(ledger$non_ag_n, 86 * 0.55, tolerance = 1e-12)
  expect_equal(
    ledger$ag_n + ledger$non_ag_n,
    ledger$field_available_n,
    tolerance = 1e-12
  )
  expect_equal(ledger$reconciliation_diff_n, 0, tolerance = 1e-12)
  expect_equal(ledger$field_available_diff_n, 0, tolerance = 1e-12)
  expect_true(ledger$balanced)
  expect_equal(ledger$over_cap_n, 86, tolerance = 1e-12)
  expect_equal(ledger$ag_c + ledger$non_ag_c, 1450, tolerance = 1e-12)
  expect_equal(ledger$ag_vs + ledger$non_ag_vs, 70, tolerance = 1e-12)
})

test_that("split_fates with cropland = 1 matches over_apply_local exactly", {
  tiny <- .toy_crops()
  tiny$crop_n_cap <- c(10, 10)
  ref <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied_multitype(),
    list(crops = tiny),
    options = list(disposal_method = "over_apply_local")
  ))
  split <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied_multitype(),
    list(crops = tiny),
    options = list(
      disposal_method = "split_fates",
      residual_fate_shares = c(cropland = 1)
    )
  ))
  expect_identical(
    dplyr::select(ref, -"disposal_method"),
    dplyr::select(split, -"disposal_method")
  )
})

test_that("split_fates omits zero-share fates and is invariant to key order", {
  tiny <- .toy_crops()
  tiny$crop_n_cap <- c(10, 10)
  a <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = tiny),
    options = list(
      disposal_method = "split_fates",
      residual_fate_shares = c(
        forest_natural = 0.6,
        disposal = 0.4,
        cropland = 0,
        grassland = 0
      )
    )
  ))
  b <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = tiny),
    options = list(
      disposal_method = "split_fates",
      residual_fate_shares = c(disposal = 0.4, forest_natural = 0.6)
    )
  ))
  expect_identical(a, b)
  over <- dplyr::filter(a, .data$over_cap)
  expect_setequal(unique(over$land_use), c("Forest_Natural", "Disposal"))
  expect_equal(sum(a$applied_n), 130, tolerance = 1e-12)
})

test_that("split_fates with zero residual emits no over_cap rows", {
  loose <- .toy_crops()
  loose$crop_n_cap <- c(500, 500)
  res <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = loose),
    options = list(
      disposal_method = "split_fates",
      residual_fate_shares = c(forest_natural = 0.5, disposal = 0.5)
    )
  )
  expect_false(any(res$over_cap))
  expect_false(any(res$land_use %in% c("Forest_Natural", "Disposal")))
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-12)
})

test_that("split_fates validation guards abort with typed condition classes", {
  # Missing residual_fate_shares (no silent default forest share).
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(disposal_method = "split_fates")
    ),
    class = "whep_manure_fate_shares_missing"
  )
  # Negative, NA, Inf, or non-numeric values.
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 1.2, forest_natural = -0.2)
      )
    ),
    class = "whep_manure_fate_shares_values"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, forest_natural = NA_real_)
      )
    ),
    class = "whep_manure_fate_shares_values"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = numeric()
      )
    ),
    class = "whep_manure_fate_shares_values"
  )
  # Sum != 1 beyond 1e-9.
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, forest_natural = 0.4)
      )
    ),
    class = "whep_manure_fate_shares_sum"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, forest_natural = 0.5 + 1e-8)
      )
    ),
    class = "whep_manure_fate_shares_sum"
  )
  # Unknown, unnamed, blank, or duplicate fate names.
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, forest = 0.5)
      )
    ),
    class = "whep_manure_fate_shares_names"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(0.5, 0.5)
      )
    ),
    class = "whep_manure_fate_shares_names"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "split_fates",
        residual_fate_shares = c(cropland = 0.5, cropland = 0.5)
      )
    ),
    class = "whep_manure_fate_shares_names"
  )
  # Supplying residual_fate_shares under another disposal_method aborts.
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(
        disposal_method = "over_apply_local",
        residual_fate_shares = c(cropland = 0.5, forest_natural = 0.5)
      )
    ),
    class = "whep_manure_fate_shares_unused"
  )
})

test_that("summarize_manure_fates detects dropped mass and guards invalid inputs", {
  tiny <- .toy_crops()
  tiny$crop_n_cap <- c(10, 10)
  res <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = tiny),
    options = list(
      disposal_method = "split_fates",
      residual_fate_shares = c(forest_natural = 0.6, disposal = 0.4)
    )
  ))

  # Dropping non-ag rows breaks reconciliation against field_available.
  dropped <- dplyr::filter(res, .data$land_use != "Forest_Natural")
  chk <- whep::summarize_manure_fates(
    dropped,
    group_by = NULL,
    field_available = .toy_applied()
  )
  expect_false(chk$balanced)
  expect_equal(chk$field_available_diff_n, -86 * 0.6, tolerance = 1e-12)

  # Unknown land_use aborts with typed class.
  rogue <- dplyr::mutate(res, land_use = "Wetland")
  expect_error(
    whep::summarize_manure_fates(rogue),
    class = "whep_manure_fate_unknown_land_use"
  )
  expect_error(
    whep::summarize_manure_fates(res, group_by = "nonexistent"),
    "group_by"
  )
  expect_error(
    whep::summarize_manure_fates(res, tol = -1),
    "tol"
  )
})

test_that("manure allocation preserves data.table immutability, provenance, and edges", {
  app_dt <- data.table::as.data.table(.toy_applied())
  crop_dt <- data.table::as.data.table(.toy_crops())
  grass_dt <- data.table::data.table(
    year = 2020L,
    territory = "ESP",
    sub_territory = NA_character_,
    grass_n_cap = 25
  )

  alloc <- whep::allocate_manure_to_land(
    app_dt,
    list(crops = crop_dt, grass = grass_dt)
  )
  alloc_snap <- data.table::copy(alloc)
  alloc_dt <- data.table::as.data.table(alloc)
  fates <- whep::summarize_manure_fates(
    alloc_dt,
    group_by = c("year", "territory"),
    field_available = app_dt
  )
  fates_snap <- data.table::copy(fates)

  data.table::setorderv(app_dt, "applied_n", order = -1L)
  data.table::setorderv(crop_dt, "crop_n_cap", order = -1L)
  data.table::setorderv(alloc_dt, "applied_n", order = -1L)

  expect_identical(alloc, alloc_snap)
  expect_identical(fates, fates_snap)
  expect_null(attr(alloc, ".internal.selfref", exact = TRUE))
  expect_null(attr(fates, ".internal.selfref", exact = TRUE))

  # Restricted provenance propagates from applied, crops, grass, and field_available.
  app_res <- whep::whep_carry_access(
    dplyr::mutate(.toy_applied(), data_access = "restricted")
  )
  alloc_res <- whep::allocate_manure_to_land(app_res, .toy_gridded())
  expect_identical(whep::whep_data_access(alloc_res), "restricted")
  expect_identical(
    whep:::.strip_restricted_class(alloc_res),
    whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())
  )

  fates_res <- whep::summarize_manure_fates(
    alloc,
    group_by = c("year", "territory"),
    field_available = app_res
  )
  expect_identical(whep::whep_data_access(fates_res), "restricted")

  # Empty applied with non-empty crops and grass returns clean 0-row schema.
  empty_app <- .toy_applied()[0L, ]
  empty_alloc <- whep::allocate_manure_to_land(
    empty_app,
    list(crops = .toy_crops(), grass = grass_dt)
  )
  expect_identical(nrow(empty_alloc), 0L)
  expect_null(attr(empty_alloc, ".internal.selfref", exact = TRUE))

  # Unmatched field_available row and absent over_cap/C/VS columns in summary.
  slim_alloc <- dplyr::select(
    alloc,
    "year",
    "territory",
    "land_use",
    "applied_n"
  )
  extra_fa <- dplyr::bind_rows(
    .toy_applied(),
    tibble::tibble(
      year = 2021L,
      territory = "999",
      sub_territory = NA_character_,
      stream = "collected",
      manure_type = "Solid",
      applied_n = 15,
      applied_c = 150,
      applied_vs = 75
    )
  )
  slim_sum <- whep::summarize_manure_fates(
    slim_alloc,
    group_by = c("year", "territory"),
    field_available = extra_fa
  )
  expect_identical(nrow(slim_sum), 2L)
  expect_true(all(is.na(slim_sum$over_cap_n)))
  expect_equal(slim_sum$field_available_n, c(130, 15))
  expect_equal(slim_sum$balanced, c(TRUE, FALSE))
})
