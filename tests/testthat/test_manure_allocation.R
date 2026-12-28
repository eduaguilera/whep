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

test_that("subnational allocation redistributes clamped excess by room and harmonizes keys", {
  # Two years, two territories, non-NA integer sub_territory, and double year in
  # crops/grass to exercise .ma_norm_sub(), .ma_harmonize_key_pair(), and
  # second-pass room-weighted crop redistribution.
  app_sub <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~stream,     ~manure_type, ~applied_n, ~applied_c, ~applied_vs,
    2019L, "ESP",      1L,             "collected", "Solid",      60,         600,        30,
    2019L, "ESP",      1L,             "collected", "Liquid",     40,         300,        20,
    2019L, "ESP",      1L,             "grazing",   "Excreta",    15,         225,        9,
    2019L, "ESP",      2L,             "collected", "Solid",      50,         500,        25,
    2020L, "FRA",      1L,             "collected", "Liquid",     30,         240,        15
  )
  # Cell (2019, ESP, 1): collected = 100, weights 50:30:20, caps (f=1):
  #   barley cap 20 -> pass 1 gives 50 clamped to 20 (excess = 30, room = 0)
  #   wheat  cap 60 -> pass 1 gives 30 (room = 30)
  #   maize  cap 80 -> pass 1 gives 20 (room = 60)
  #   pass 2 splits 30 by room 30:60 -> +10 to wheat (40), +20 to maize (40).
  crops_sub <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~crop,    ~manure_n_receptivity, ~crop_n_cap,
    2019,  "ESP",      1L,             "barley", 50,                    20,
    2019,  "ESP",      1L,             "wheat",  30,                    60,
    2019,  "ESP",      1L,             "maize",  20,                    80,
    2019,  "ESP",      2L,             "barley", 10,                    30,
    2020,  "FRA",      1L,             "wheat",  10,                    50
  )
  grass_sub <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_n_cap,
    2019,  "ESP",      1L,             10,
    2019,  "ESP",      2L,             12,
    2020,  "FRA",      1L,             5
  )

  res <- suppressWarnings(whep::allocate_manure_to_land(
    app_sub,
    list(crops = crops_sub, grass = grass_sub),
    options = list(
      cap_method = "realised_removal",
      f_n_tolerance = 1.0,
      disposal_method = "polity_room"
    )
  ))

  expect_true(all(res$method_cap == "realised_removal"))
  expect_true(all(res$disposal_method == "polity_room"))
  expect_type(res$sub_territory, "character")

  c1_crop <- res |>
    dplyr::filter(
      .data$year == 2019L,
      .data$territory == "ESP",
      .data$sub_territory == "1",
      .data$land_use == "Cropland"
    ) |>
    dplyr::summarise(n = sum(.data$applied_n), .by = "crop")
  expect_equal(c1_crop$n[c1_crop$crop == "barley"], 20, tolerance = 1e-12)
  expect_equal(c1_crop$n[c1_crop$crop == "wheat"], 40, tolerance = 1e-12)
  expect_equal(c1_crop$n[c1_crop$crop == "maize"], 40, tolerance = 1e-12)

  # Cell (2019, ESP, 2): 50 collected -> 30 crop, 12 grass spill, 8 over_cap.
  c2_rows <- dplyr::filter(
    res,
    .data$year == 2019L,
    .data$territory == "ESP",
    .data$sub_territory == "2"
  )
  expect_equal(
    sum(c2_rows$applied_n[c2_rows$land_use == "Grassland"]),
    12,
    tolerance = 1e-12
  )
  expect_equal(
    sum(c2_rows$applied_n[c2_rows$over_cap]),
    8,
    tolerance = 1e-12
  )
  expect_true(all(c2_rows$land_use[c2_rows$over_cap] == "Cropland"))

  # Mass conservation per (year, territory, sub_territory) and per manure_type.
  ledger <- whep::summarize_manure_fates(
    res,
    group_by = c("year", "territory", "sub_territory"),
    field_available = app_sub
  )
  expect_true(all(ledger$balanced))
  expect_equal(sum(res$applied_n), sum(app_sub$applied_n), tolerance = 1e-12)
  expect_equal(sum(res$applied_c), sum(app_sub$applied_c), tolerance = 1e-12)
  expect_equal(sum(res$applied_vs), sum(app_sub$applied_vs), tolerance = 1e-12)

  # data.table subnational inputs with integer sub_territory remain immutable.
  app_dt <- data.table::as.data.table(app_sub)
  crop_dt <- data.table::as.data.table(crops_sub)
  grass_dt <- data.table::as.data.table(grass_sub)
  snap_a <- serialize(app_dt, NULL)
  snap_c <- serialize(crop_dt, NULL)
  snap_g <- serialize(grass_dt, NULL)
  res_dt <- suppressWarnings(whep::allocate_manure_to_land(
    app_dt,
    list(crops = crop_dt, grass = grass_dt),
    options = list(
      cap_method = "realised_removal",
      f_n_tolerance = 1.0,
      disposal_method = "polity_room"
    )
  ))
  expect_identical(serialize(app_dt, NULL), snap_a)
  expect_identical(serialize(crop_dt, NULL), snap_c)
  expect_identical(serialize(grass_dt, NULL), snap_g)
  expect_equal(res_dt, res, tolerance = 1e-12)
})

test_that("fixed_ceiling custom rate applies to crops and grass without f_n_tolerance", {
  crops <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~crop,    ~crop_area_ha, ~manure_n_receptivity,
    2020L, "ESP",      NA_character_,  "barley", 500,           6,
    2020L, "ESP",      NA_character_,  "wheat",  400,           4
  )
  grass <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_area_ha,
    2020L, "ESP",      NA_character_,  100
  )
  # 100 kg N/ha -> barley 50 t, wheat 40 t (sum 90 t), grass 10 t, residual 10 t.
  # Setting f_n_tolerance = 5 must NOT alter fixed_ceiling caps.
  res <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = crops, grass = grass),
    options = list(
      cap_method = "fixed_ceiling",
      fixed_ceiling_kg_ha = 100,
      f_n_tolerance = 5
    )
  ))
  crop_rows <- dplyr::filter(
    res,
    .data$land_use == "Cropland",
    !.data$over_cap
  )
  expect_equal(crop_rows$applied_n[crop_rows$crop == "barley"], 50)
  expect_equal(crop_rows$applied_n[crop_rows$crop == "wheat"], 40)
  spill <- dplyr::filter(
    res,
    .data$land_use == "Grassland",
    .data$source_stream == "collected"
  )
  expect_equal(spill$applied_n, 10)
  expect_equal(sum(res$applied_n[res$over_cap]), 10)
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-12)
})

test_that("factor and multi-type grazing streams conserve mass per manure_type", {
  app_mt <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~stream,     ~manure_type, ~applied_n, ~applied_c, ~applied_vs,
    2020L, "ESP",      NA_character_,  "collected", "Solid",      80,         800,        40,
    2020L, "ESP",      NA_character_,  "collected", "Liquid",     30,         270,        18,
    2020L, "ESP",      NA_character_,  "grazing",   "Excreta",    15,         285,        9,
    2020L, "ESP",      NA_character_,  "grazing",   "Solid",      5,          95,         3
  )
  app_mt$manure_type <- factor(
    app_mt$manure_type,
    levels = c("Excreta", "Solid", "Liquid")
  )
  res <- whep::allocate_manure_to_land(app_mt, .toy_gridded())
  by_mt <- dplyr::summarise(
    res,
    applied_n = sum(.data$applied_n),
    .by = "manure_type"
  )
  expect_equal(
    by_mt$applied_n[by_mt$manure_type == "Solid"],
    85,
    tolerance = 1e-12
  )
  expect_equal(
    by_mt$applied_n[by_mt$manure_type == "Liquid"],
    30,
    tolerance = 1e-12
  )
  expect_equal(
    by_mt$applied_n[by_mt$manure_type == "Excreta"],
    15,
    tolerance = 1e-12
  )
  graz <- dplyr::filter(res, .data$source_stream == "grazing")
  expect_setequal(graz$manure_type, c("Excreta", "Solid"))
  expect_equal(sum(res$applied_n), 130, tolerance = 1e-12)
  expect_equal(sum(res$applied_c), 1450, tolerance = 1e-12)
  expect_equal(sum(res$applied_vs), 70, tolerance = 1e-12)
})

test_that("allocate_manure_to_land handles zero-row layers, NA grass cap, zero mass, and 5% warn boundary", {
  # 0-row crops with positive collected manure routes through grass/disposal.
  res_zc <- suppressWarnings(whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = .toy_crops()[0L, ], grass = .toy_grass(cap = 50))
  ))
  expect_equal(sum(res_zc$applied_n), 130, tolerance = 1e-12)
  expect_equal(
    sum(res_zc$applied_n[
      res_zc$land_use == "Grassland" & res_zc$source_stream == "collected"
    ]),
    60,
    tolerance = 1e-12
  )
  expect_equal(sum(res_zc$applied_n[res_zc$over_cap]), 50, tolerance = 1e-12)

  # 0-row grass behaves like grass = NULL (does not trigger join guard).
  res_zg <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = .toy_crops(), grass = .toy_grass()[0L, ])
  )
  res_ng <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = .toy_crops())
  )
  expect_identical(res_zg, res_ng)

  # NA grass_n_cap joins cleanly and coalesces to 0 capacity without dropping N.
  res_nag <- whep::allocate_manure_to_land(
    .toy_applied(),
    .toy_gridded(grass_cap = NA_real_)
  )
  expect_identical(res_nag, res_ng)

  # All-zero applied_n produces clean 0-row output schema.
  zero_app <- dplyr::mutate(
    .toy_applied(),
    applied_n = 0,
    applied_c = 0,
    applied_vs = 0
  )
  res_zero <- whep::allocate_manure_to_land(zero_app, .toy_gridded())
  expect_identical(nrow(res_zero), 0L)
  expect_true(all(
    c("land_use", "manure_type", "applied_n", "over_cap") %in% names(res_zero)
  ))

  # 5% disposal warning boundary: 5.0% stays silent, 5.1% warns.
  app_100 <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~stream,     ~applied_n, ~applied_c, ~applied_vs,
    2020L, "ESP",      NA_character_,  "collected", 100,        1000,       50
  )
  crop_at_5 <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~crop,    ~manure_n_receptivity, ~crop_n_cap,
    2020L, "ESP",      NA_character_,  "barley", 1,                     95
  )
  expect_no_warning(whep::allocate_manure_to_land(
    app_100,
    list(crops = crop_at_5),
    options = list(f_n_tolerance = 1.0)
  ))
  crop_over_5 <- dplyr::mutate(crop_at_5, crop_n_cap = 94.9)
  expect_warning(
    whep::allocate_manure_to_land(
      app_100,
      list(crops = crop_over_5),
      options = list(f_n_tolerance = 1.0)
    ),
    "ESP"
  )
})

test_that("allocate_manure_to_land aborts on missing cols, NA stream, invalid manure_type, and layer cols", {
  expect_error(
    whep::allocate_manure_to_land(
      dplyr::select(.toy_applied(), -"applied_vs"),
      .toy_gridded()
    ),
    "applied_vs"
  )
  na_stream <- .toy_applied()
  na_stream$stream[1L] <- NA_character_
  expect_error(
    whep::allocate_manure_to_land(na_stream, .toy_gridded()),
    "stream"
  )
  bad_mt <- .toy_applied_multitype()
  bad_mt$manure_type[1L] <- "Slurry"
  expect_error(
    whep::allocate_manure_to_land(bad_mt, .toy_gridded()),
    "manure_type"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(method = "crop_n_demand")
    ),
    "crop_n_demand"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = dplyr::select(.toy_crops(), -"crop_area_ha")),
      options = list(cap_method = "fixed_ceiling")
    ),
    "crop_area_ha"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(
        crops = .toy_crops(),
        grass = dplyr::select(.toy_grass(), -"grass_area_ha")
      ),
      options = list(cap_method = "fixed_ceiling")
    ),
    "grass_area_ha"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(
        crops = .toy_crops(),
        grass = dplyr::select(.toy_grass(), -"grass_n_cap")
      ),
      options = list(cap_method = "realised_removal")
    ),
    "grass_n_cap"
  )
})

test_that("restricted provenance propagates from crops, grass, and list-wrapped applied", {
  r_crops <- whep::whep_carry_access(
    dplyr::mutate(.toy_crops(), data_access = "restricted")
  )
  r_grass <- whep::whep_carry_access(
    dplyr::mutate(.toy_grass(), data_access = "restricted")
  )
  out_c <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = r_crops, grass = .toy_grass())
  )
  out_g <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = .toy_crops(), grass = r_grass)
  )
  expect_identical(whep::whep_data_access(out_c), "restricted")
  expect_identical(whep::whep_data_access(out_g), "restricted")

  sum_list <- whep::summarize_manure_fates(
    list(applied = out_c),
    field_available = .toy_applied()
  )
  expect_identical(whep::whep_data_access(sum_list), "restricted")
  expect_true(sum_list$balanced)
})

test_that("summarize_manure_fates covers list input, 0-row, key types, and validation aborts", {
  alloc <- whep::allocate_manure_to_land(.toy_applied(), .toy_gridded())

  # List extraction matches direct tibble input.
  expect_identical(
    whep::summarize_manure_fates(list(applied = alloc)),
    whep::summarize_manure_fates(alloc)
  )

  # group_by = character(0) matches group_by = NULL; absent C/VS/over_cap work.
  slim <- dplyr::select(alloc, "year", "territory", "land_use", "applied_n")
  s_null <- whep::summarize_manure_fates(slim, group_by = NULL)
  s_chr0 <- whep::summarize_manure_fates(slim, group_by = character(0L))
  expect_identical(s_null, s_chr0)
  expect_true(is.na(s_null$over_cap_n))
  expect_false("total_c" %in% names(s_null))
  expect_false("total_vs" %in% names(s_null))

  # 0-row applied under both NULL and grouped modes (with/without C/VS).
  z_alloc <- alloc[0L, ]
  z_null <- whep::summarize_manure_fates(
    z_alloc,
    group_by = NULL,
    field_available = .toy_applied()[0L, ]
  )
  expect_identical(nrow(z_null), 1L)
  expect_equal(z_null$total_n, 0)
  expect_true(z_null$balanced)

  z_grp <- whep::summarize_manure_fates(
    z_alloc,
    group_by = c("year", "territory"),
    field_available = .toy_applied()[0L, ]
  )
  expect_identical(nrow(z_grp), 0L)
  expect_true(all(c("ag_c", "ag_vs", "balanced") %in% names(z_grp)))

  # Double year in field_available harmonizes against integer year in applied.
  fa_dbl <- dplyr::mutate(.toy_applied(), year = as.double(.data$year))
  s_dbl <- whep::summarize_manure_fates(
    alloc,
    group_by = c("year", "territory"),
    field_available = fa_dbl
  )
  expect_true(s_dbl$balanced)

  # Factor land_use works when valid and aborts when invalid.
  fac_ok <- dplyr::mutate(alloc, land_use = factor(.data$land_use))
  expect_equal(
    whep::summarize_manure_fates(fac_ok)$total_n,
    130,
    tolerance = 1e-12
  )
  fac_bad <- dplyr::mutate(alloc, land_use = factor("Bogus"))
  expect_error(
    whep::summarize_manure_fates(fac_bad),
    class = "whep_manure_fate_unknown_land_use"
  )

  # Validation failure branches.
  expect_error(whep::summarize_manure_fates("not_a_df"), "tibble")
  expect_error(
    whep::summarize_manure_fates(dplyr::select(alloc, -"land_use")),
    "land_use"
  )
  expect_error(whep::summarize_manure_fates(alloc, group_by = 1L), "group_by")
  expect_error(
    whep::summarize_manure_fates(alloc, group_by = c("year", NA_character_)),
    "group_by"
  )
  expect_error(whep::summarize_manure_fates(alloc, tol = NA_real_), "tol")
  expect_error(whep::summarize_manure_fates(alloc, tol = Inf), "tol")
  expect_error(whep::summarize_manure_fates(alloc, tol = TRUE), "tol")
  expect_error(
    whep::summarize_manure_fates(alloc, field_available = "not_a_df"),
    "field_available"
  )
  expect_error(
    whep::summarize_manure_fates(
      alloc,
      field_available = dplyr::select(.toy_applied(), -"applied_n")
    ),
    "applied_n"
  )
})

test_that("duplicate grass keys aggregate capacity and strictly conserve mass", {
  # Two identical (year, territory, sub_territory) grass rows previously
  # triggered a cartesian join in .grass_leftover_fast(), duplicating the 2 t N
  # leftover into 4 t N (132 vs 130 t N total).
  grass_dup <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_area_ha, ~grass_n_cap,
    2020L, "ESP",      NA_character_,  1500,           5,
    2020L, "ESP",      NA_character_,  1500,           5
  )
  res_dup <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = .toy_crops(), grass = grass_dup)
  )
  expect_equal(sum(res_dup$applied_n), 130, tolerance = 1e-12)
  expect_equal(sum(res_dup$applied_c), 1450, tolerance = 1e-12)
  expect_equal(sum(res_dup$applied_vs), 70, tolerance = 1e-12)
  spill <- dplyr::filter(
    res_dup,
    .data$land_use == "Grassland",
    .data$source_stream == "collected"
  )
  expect_identical(nrow(spill), 1L)
  expect_equal(spill$applied_n, 2, tolerance = 1e-12)

  # Duplicate caps sum cleanly (0.5 + 0.5 = 1 t N at f = 1 -> 1 spill, 1 over_cap).
  crops_108 <- dplyr::mutate(.toy_crops(), crop_n_cap = c(60, 48))
  grass_split <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_n_cap,
    2020L, "ESP",      NA_character_,  0.5,
    2020L, "ESP",      NA_character_,  0.5
  )
  res_sum <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = crops_108, grass = grass_split),
    options = list(f_n_tolerance = 1.0)
  )
  expect_equal(sum(res_sum$applied_n), 130, tolerance = 1e-12)
  expect_equal(
    sum(res_sum$applied_n[
      res_sum$land_use == "Grassland" & res_sum$source_stream == "collected"
    ]),
    1,
    tolerance = 1e-12
  )
  expect_equal(sum(res_sum$applied_n[res_sum$over_cap]), 1, tolerance = 1e-12)

  # Duplicate rows with partial NA and all-NA caps conserve mass without NA loss.
  grass_mix <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_n_cap,
    2020L, "ESP",      NA_character_,  NA_real_,
    2020L, "ESP",      NA_character_,  1.0
  )
  res_mix <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = crops_108, grass = grass_mix),
    options = list(f_n_tolerance = 1.0)
  )
  expect_equal(sum(res_mix$applied_n), 130, tolerance = 1e-12)
  expect_equal(
    sum(res_mix$applied_n[
      res_mix$land_use == "Grassland" & res_mix$source_stream == "collected"
    ]),
    1,
    tolerance = 1e-12
  )

  grass_na2 <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~grass_n_cap,
    2020L, "ESP",      NA_character_,  NA_real_,
    2020L, "ESP",      NA_character_,  NA_real_
  )
  res_na2 <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = .toy_crops(), grass = grass_na2)
  )
  expect_equal(sum(res_na2$applied_n), 130, tolerance = 1e-12)
  expect_equal(sum(res_na2$applied_n[res_na2$over_cap]), 2, tolerance = 1e-12)

  # Duplicate grass keys that match no stream still trigger the join guard.
  grass_unm <- dplyr::mutate(grass_dup, territory = "999")
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .toy_crops(), grass = grass_unm)
    ),
    class = "whep_absent_input"
  )
})

test_that("fixed_ceiling rejects negative or non-finite crop and grass areas", {
  crops_neg <- .toy_crops()
  crops_neg$crop_area_ha <- c(-100, 800)
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = crops_neg),
      options = list(cap_method = "fixed_ceiling")
    ),
    class = "whep_manure_cap_invalid"
  )

  crops_na <- .toy_crops()
  crops_na$crop_area_ha <- c(NA_real_, 800)
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = crops_na),
      options = list(cap_method = "fixed_ceiling")
    ),
    class = "whep_manure_cap_invalid"
  )

  crops_inf <- .toy_crops()
  crops_inf$crop_area_ha <- c(Inf, 800)
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = crops_inf),
      options = list(cap_method = "fixed_ceiling")
    ),
    class = "whep_manure_cap_invalid"
  )

  grass_neg <- .toy_grass()
  grass_neg$grass_area_ha <- -100
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .toy_crops(), grass = grass_neg),
      options = list(cap_method = "fixed_ceiling")
    ),
    class = "whep_manure_cap_invalid"
  )

  grass_inf <- .toy_grass()
  grass_inf$grass_area_ha <- Inf
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = .toy_crops(), grass = grass_inf),
      options = list(cap_method = "fixed_ceiling")
    ),
    class = "whep_manure_cap_invalid"
  )

  # Zero area remains valid and receives zero cropland allocation cleanly.
  crops_z <- .toy_crops()
  crops_z$crop_area_ha <- c(0, 800)
  res_z <- whep::allocate_manure_to_land(
    .toy_applied(),
    list(crops = crops_z),
    options = list(cap_method = "fixed_ceiling")
  )
  expect_equal(sum(res_z$applied_n), 130, tolerance = 1e-12)
  expect_equal(
    res_z$applied_n[res_z$land_use == "Cropland" & res_z$crop == "barley"],
    0,
    tolerance = 1e-12
  )

  # Invalid option scalars (negative / non-finite) also abort cleanly.
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(cap_method = "fixed_ceiling", fixed_ceiling_kg_ha = -170)
    ),
    "fixed_ceiling_kg_ha"
  )
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      .toy_gridded(),
      options = list(f_n_tolerance = -1)
    ),
    "f_n_tolerance"
  )
})

test_that("non-finite crop_n_cap or grass_n_cap aborts instead of destroying cell mass", {
  for (bad_val in c(NA_real_, NaN, Inf, -Inf)) {
    crops_bad <- .toy_crops()
    crops_bad$crop_n_cap <- c(50, bad_val)
    expect_error(
      whep::allocate_manure_to_land(
        .toy_applied(),
        list(crops = crops_bad)
      ),
      class = "whep_manure_cap_invalid"
    )
  }

  # Overflow after multiplying finite cap by f_n_tolerance is also caught.
  crops_ovf <- .toy_crops()
  crops_ovf$crop_n_cap <- c(50, 1.6e308)
  expect_error(
    whep::allocate_manure_to_land(
      .toy_applied(),
      list(crops = crops_ovf),
      options = list(f_n_tolerance = 1.2)
    ),
    class = "whep_manure_cap_invalid"
  )

  # Non-NA non-finite grass_n_cap (NaN, Inf, -Inf) aborts while NA_real_ stays 0.
  for (bad_g in c(NaN, Inf, -Inf)) {
    expect_error(
      whep::allocate_manure_to_land(
        .toy_applied(),
        .toy_gridded(grass_cap = bad_g)
      ),
      class = "whep_manure_cap_invalid"
    )
  }
})

test_that("negative applied_n, applied_c, or applied_vs aborts instead of silent drop", {
  neg_coll <- .toy_applied()
  neg_coll$applied_n[1L] <- -10
  expect_error(
    whep::allocate_manure_to_land(neg_coll, .toy_gridded()),
    class = "whep_manure_applied_negative"
  )

  neg_graz <- .toy_applied()
  neg_graz$applied_n[2L] <- -5
  expect_error(
    whep::allocate_manure_to_land(neg_graz, .toy_gridded()),
    class = "whep_manure_applied_negative"
  )

  neg_c <- .toy_applied()
  neg_c$applied_c[1L] <- -1
  expect_error(
    whep::allocate_manure_to_land(neg_c, .toy_gridded()),
    class = "whep_manure_applied_negative"
  )

  neg_vs <- .toy_applied()
  neg_vs$applied_vs[3L] <- -0.5
  expect_error(
    whep::allocate_manure_to_land(neg_vs, .toy_gridded()),
    class = "whep_manure_applied_negative"
  )
})

test_that("summarize_manure_fates preserves genuine NAs when reconciling field_available by group", {
  # BUG-05: outer-join zero-filling must apply only to keys absent from one
  # side, never masking genuine NA applied_n or field_available values as 0.
  alloc <- tibble::tribble(
    ~year, ~territory,      ~land_use,  ~source_stream, ~applied_n,
    2010L, "ESP-1978-2025", "Cropland", "managed",      NA_real_,
    2010L, "FRA-1958-2025", "Cropland", "managed",      NA_real_,
    2010L, "DEU-1990-2025", "Cropland", "managed",      10,
    2010L, "ITA-1946-2025", "Cropland", "managed",      12
  )
  fa <- tibble::tribble(
    ~year, ~territory,      ~applied_n,
    2010L, "ESP-1978-2025", NA_real_,
    2010L, "FRA-1958-2025", 10,
    2010L, "DEU-1990-2025", NA_real_,
    2010L, "PRT-1976-2025", 8
  )

  res <- whep::summarize_manure_fates(
    alloc,
    group_by = c("year", "territory"),
    field_available = fa
  )

  # ESP: both sides NA -> must stay NA, never total_n = 0 / balanced = TRUE.
  esp <- res[res$territory == "ESP-1978-2025", ]
  expect_true(is.na(esp$total_n))
  expect_true(is.na(esp$field_available_n))
  expect_true(is.na(esp$field_available_diff_n))
  expect_true(is.na(esp$balanced))

  # FRA: alloc NA, fa finite -> total_n stays NA, diff/balanced NA.
  fra <- res[res$territory == "FRA-1958-2025", ]
  expect_true(is.na(fra$total_n))
  expect_equal(fra$field_available_n, 10)
  expect_true(is.na(fra$balanced))

  # DEU: alloc finite, fa NA -> field_available_n stays NA, balanced NA.
  deu <- res[res$territory == "DEU-1990-2025", ]
  expect_equal(deu$total_n, 10)
  expect_true(is.na(deu$field_available_n))
  expect_true(is.na(deu$balanced))

  # ITA: present in alloc only -> field_available_n legitimately zero-filled.
  ita <- res[res$territory == "ITA-1946-2025", ]
  expect_equal(ita$total_n, 12)
  expect_equal(ita$field_available_n, 0)
  expect_equal(ita$field_available_diff_n, 12)
  expect_false(ita$balanced)

  # PRT: present in fa only -> alloc totals legitimately zero-filled.
  prt <- res[res$territory == "PRT-1976-2025", ]
  expect_equal(prt$total_n, 0)
  expect_equal(prt$field_available_n, 8)
  expect_equal(prt$field_available_diff_n, -8)
  expect_false(prt$balanced)
})
