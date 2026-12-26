## Bedding straw traced into the managed manure carbon and nitrogen (whep#1005)
##
## The defect: WHEP derives excreted carbon from volatile solids, which is
## right for excreta, and then stores solid manure at a carbon loss and no
## carbon gain. So the applied C:N of a solid-storage stream comes out BELOW
## the excreted C:N, for every species and every diet:
##
##   applied C:N (Solid Storage) = excreted C:N x (1 - 0.420) / (applied_n /
##                                 n_stream) = excreted C:N x 0.879
##
## while `bio_coefs` puts cattle `Solid` -- a bedded farmyard manure -- at
## 20.163 ABOVE `Excreta` 19.065. Bedding carbon is the missing term.

.bedding_intake <- function() {
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category,
    ~item_cbs_code, ~feed_quality, ~intake_dm_t,
    2020L, "203", NA, "Cattle_milk", 2513L, "high_quality", 100,
    2020L, "203", NA, "Cattle_milk", NA, "grass", 500
  )
}

.bedding_supply <- function(dm = 1000, c_t = 440, n_t = 5) {
  tibble::tibble(
    year = 2020L,
    territory = "203",
    bedding_dm_t = dm,
    bedding_c_t = c_t,
    bedding_n_t = n_t
  )
}

.bedding_applied_cn <- function(split) {
  applied <- whep::apply_management_losses(split)
  dplyr::transmute(
    applied,
    mms_type = .data$mms_type,
    cn = .data$applied_c / .data$applied_n
  )
}

testthat::test_that("bedding lifts stored solid manure above excreta C:N", {
  excretion <- whep::estimate_n_excretion(.bedding_intake())
  excreted_cn <- excretion$c_excretion / excretion$n_excretion
  split <- whep::split_manure_management(excretion)

  bare <- .bedding_applied_cn(split)
  solid_bare <- bare$cn[bare$mms_type == "Solid Storage"]
  # The defect, pinned: without bedding, storing solid manure LOWERS its C:N.
  testthat::expect_lt(solid_bare, excreted_cn)

  bedded <- split |>
    whep::add_manure_bedding(.bedding_supply()) |>
    .bedding_applied_cn()
  solid_bedded <- bedded$cn[bedded$mms_type == "Solid Storage"]
  testthat::expect_gt(solid_bedded, excreted_cn)
})

testthat::test_that("grazing manure keeps its excreta-only composition", {
  excretion <- whep::estimate_n_excretion(.bedding_intake())
  split <- whep::split_manure_management(excretion)
  bare <- .bedding_applied_cn(split)
  bedded <- split |>
    whep::add_manure_bedding(.bedding_supply()) |>
    .bedding_applied_cn()
  grazing <- function(x) x$cn[x$mms_type == "Pasture/Range/Paddock"]
  testthat::expect_equal(grazing(bedded), grazing(bare))

  # Liquid systems cannot be bedded either.
  liquid <- function(x) x$cn[x$mms_type == "Liquid/Slurry"]
  testthat::expect_equal(liquid(bedded), liquid(bare))
})

testthat::test_that("all the bedding lands, and only on litter systems", {
  # Cattle and poultry together, so both IPCC litter systems are reachable:
  # "Poultry Manure" is WHEP's deep-litter system.
  mixed <- dplyr::bind_rows(
    .bedding_intake(),
    tibble::tibble(
      year = 2020L,
      territory = "203",
      sub_territory = NA,
      livestock_category = "Poultry",
      item_cbs_code = 2513L,
      feed_quality = "high_quality",
      intake_dm_t = 80
    )
  )
  out <- mixed |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management() |>
    whep::add_manure_bedding(.bedding_supply())

  testthat::expect_equal(sum(out$n_bedding), 5)
  testthat::expect_equal(sum(out$c_bedding), 440)
  testthat::expect_equal(sum(out$dm_bedding), 1000)
  placed <- unique(out$mms_type[out$n_bedding > 0])
  testthat::expect_setequal(placed, c("Solid Storage", "Poultry Manure"))
})

testthat::test_that("with_daily_spread moves bedding but not its total", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  ipcc <- whep::add_manure_bedding(split, .bedding_supply())
  wide <- whep::add_manure_bedding(
    split,
    .bedding_supply(),
    options = list(mms_bedding = "with_daily_spread")
  )
  testthat::expect_equal(sum(wide$n_bedding), sum(ipcc$n_bedding))
  solid <- function(x) sum(x$n_bedding[x$mms_type == "Solid Storage"])
  testthat::expect_lt(solid(wide), solid(ipcc))
  testthat::expect_gt(
    sum(wide$n_bedding[wide$mms_type == "Daily Spread"]),
    0
  )
  testthat::expect_true(all(wide$method_bedding_mms == "with_daily_spread"))
})

testthat::test_that("bedding N escapes the management losses (IPCC Eq 10.34)", {
  # IPCC 2019 Vol. 4 Ch. 10 Eq. 10.34 puts NbeddingMS outside (1 - FracLossMS),
  # so bedding nitrogen raises applied_n one-for-one and raises no loss term.
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  bare <- whep::apply_management_losses(split)
  bedded <- whep::apply_management_losses(
    whep::add_manure_bedding(split, .bedding_supply())
  )
  testthat::expect_equal(sum(bedded$applied_n) - sum(bare$applied_n), 5)
  for (loss in c("n_volatilized", "n_leached", "n2o_direct_n", "n2_n")) {
    testthat::expect_equal(sum(bedded[[loss]]), sum(bare[[loss]]))
  }
})

testthat::test_that("bedding C:N choice moves applied carbon, not nitrogen", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management() |>
    whep::add_manure_bedding(.bedding_supply())
  same <- whep::apply_management_losses(split)
  none <- whep::apply_management_losses(
    split,
    options = list(bedding_c_loss = "none")
  )
  testthat::expect_equal(sum(none$applied_n), sum(same$applied_n))
  testthat::expect_gt(sum(none$applied_c), sum(same$applied_c))
  testthat::expect_true(all(same$method_bedding_c == "same_as_excreta"))
  testthat::expect_true(all(none$method_bedding_c == "none"))

  # Carbon is conserved either way: applied + lost = excreted + bedded.
  supplied <- sum(split$c_stream) + sum(split$c_bedding)
  testthat::expect_equal(sum(same$applied_c) + sum(same$c_lost), supplied)
  testthat::expect_equal(sum(none$applied_c) + sum(none$c_lost), supplied)
})

testthat::test_that("volatile solids stay excreta-only when manure is bedded", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  bare <- whep::apply_management_losses(split)
  bedded <- whep::apply_management_losses(
    whep::add_manure_bedding(split, .bedding_supply())
  )
  testthat::expect_equal(sum(bedded$applied_vs), sum(bare$applied_vs))
  testthat::expect_equal(sum(bedded$vs_destroyed), sum(bare$vs_destroyed))
})

testthat::test_that("a split with no bedding columns is numerically untouched", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  zero <- whep::add_manure_bedding(split, .bedding_supply(0, 0, 0))
  bare <- whep::apply_management_losses(split)
  filled <- whep::apply_management_losses(zero)
  cols <- c("applied_n", "applied_c", "applied_vs", "c_lost", "vs_destroyed")
  for (col in cols) {
    testthat::expect_equal(filled[[col]], bare[[col]])
  }
})

testthat::test_that("bedding with nowhere to land is reported, not dropped", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management() |>
    dplyr::filter(.data$mms_type == "Pasture/Range/Paddock")
  testthat::expect_warning(
    out <- whep::add_manure_bedding(split, .bedding_supply()),
    "no litter-using manure stream"
  )
  testthat::expect_equal(sum(out$n_bedding), 0)
})

testthat::test_that("add_manure_bedding refuses a malformed supply", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  bad <- dplyr::select(.bedding_supply(), -"bedding_c_t")
  testthat::expect_error(
    whep::add_manure_bedding(split, bad),
    "bedding_c_t"
  )
  testthat::expect_error(
    whep::add_manure_bedding(split, .bedding_supply(), list(mms_bedding = "x")),
    class = "rlang_error"
  )
})

## ---- build_residue_bedding_supply ----------------------------------------

.bedding_destiny <- function(bedding_fraction = 0.2, dm = 1000) {
  tibble::tibble(
    item_prod_code = "15",
    residue_dm_t = dm,
    region_krausmann = "Western Europe",
    region_un_sub = "Southern Europe",
    year = 2020L,
    territory = "203"
  ) |>
    whep::calculate_residue_destinies(
      bedding = "fraction",
      bedding_fraction = bedding_fraction
    )
}

testthat::test_that("the bedding supply uses the bio_coefs residue coefs", {
  coefs <- whep::whep_coef_table("bio_coefs")
  wheat <- coefs[as.character(coefs$item_prod_code) == "15", ]
  out <- whep::build_residue_bedding_supply(.bedding_destiny())
  dm <- .bedding_destiny()$residue_bedding_dm_t

  testthat::expect_identical(nrow(out), 1L)
  testthat::expect_equal(out$bedding_dm_t, dm)
  testthat::expect_equal(out$bedding_c_t, dm * wheat$residue_c_kgdm[1])
  testthat::expect_equal(out$bedding_n_t, dm * wheat$residue_n_kgdm[1])
})

testthat::test_that("a supply built from no bedding at all is refused", {
  # The identity a reconciliation would check -- the three destinies still sum
  # to the residue -- holds perfectly with bedding switched off, because zero
  # satisfies a sum. Only a supplied-check can see the absence (whep#1034).
  none <- .bedding_destiny(bedding_fraction = 0)
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      none$residue_feed_dm_t +
        none$residue_bedding_dm_t +
        none$residue_burn_dm_t +
        none$residue_soil_dm_t,
      none$residue_dm_t
    )),
    guard = whep::build_residue_bedding_supply(none)
  )
})

testthat::test_that("bedding straw with no known composition is named", {
  unknown <- .bedding_destiny()
  unknown$item_prod_code <- "999999"
  testthat::expect_warning(
    out <- whep::build_residue_bedding_supply(unknown),
    "999999"
  )
  testthat::expect_identical(nrow(out), 0L)
})

testthat::test_that("build_residue_bedding_supply needs its key columns", {
  testthat::expect_error(
    whep::build_residue_bedding_supply(
      dplyr::select(.bedding_destiny(), -"territory")
    ),
    "territory"
  )
})

testthat::test_that("the supply keeps sub_territory when the input has one", {
  gridded <- dplyr::mutate(.bedding_destiny(), sub_territory = "0.25_51.75")
  out <- whep::build_residue_bedding_supply(gridded)
  testthat::expect_true(rlang::has_name(out, "sub_territory"))
  testthat::expect_identical(out$sub_territory, "0.25_51.75")
})

# ---- Audit regression tests (RB1-RB9) ----

.mk_rb_restricted <- function(df) {
  marker <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  whep::whep_carry_access(df, marker)
}

testthat::test_that("build_residue_bedding_supply handles grouped_df and DT", {
  base_in <- .bedding_destiny()
  ref <- whep::build_residue_bedding_supply(base_in)

  grp_out <- whep::build_residue_bedding_supply(
    dplyr::group_by(base_in, .data$territory)
  )
  testthat::expect_identical(grp_out, ref)
  testthat::expect_false(dplyr::is_grouped_df(grp_out))

  dt_in <- data.table::as.data.table(base_in)
  dt_out <- whep::build_residue_bedding_supply(dt_in)
  testthat::expect_true(tibble::is_tibble(dt_out))
  testthat::expect_null(attr(dt_out, ".internal.selfref"))
  testthat::expect_identical(dt_out, ref)
})

testthat::test_that("bedding functions preserve restricted provenance", {
  r_in <- .mk_rb_restricted(.bedding_destiny())
  out_sup <- whep::build_residue_bedding_supply(r_in)
  out_sup0 <- whep::build_residue_bedding_supply(r_in[0L, ])
  out_sup_dt <- whep::build_residue_bedding_supply(
    .mk_rb_restricted(data.table::as.data.table(.bedding_destiny()))
  )
  testthat::expect_identical(whep::whep_data_access(out_sup), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_sup0), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_sup_dt), "restricted")
  testthat::expect_null(attr(out_sup_dt, ".internal.selfref"))

  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  bed <- .bedding_supply()

  out_r_sp <- whep::add_manure_bedding(.mk_rb_restricted(split), bed)
  out_r_bed <- whep::add_manure_bedding(split, .mk_rb_restricted(bed))
  out_r_bed0 <- whep::add_manure_bedding(split, .mk_rb_restricted(bed[0L, ]))
  out_dt_sp <- whep::add_manure_bedding(
    .mk_rb_restricted(data.table::as.data.table(split)),
    bed
  )
  testthat::expect_identical(whep::whep_data_access(out_r_sp), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_r_bed), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_r_bed0), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_dt_sp), "restricted")
  testthat::expect_null(attr(out_dt_sp, ".internal.selfref"))
})

testthat::test_that("build_residue_bedding_supply guards collisions", {
  base_in <- .bedding_destiny()
  ref <- whep::build_residue_bedding_supply(base_in)
  with_cols <- dplyr::mutate(
    base_in,
    residue_c_kgdm = 99,
    residue_n_kgdm = 99
  )
  testthat::expect_identical(
    whep::build_residue_bedding_supply(with_cols),
    ref
  )

  na_item <- dplyr::mutate(base_in, item_prod_code = NA_character_)
  testthat::expect_warning(
    out_na <- whep::build_residue_bedding_supply(na_item),
    "NA"
  )
  testthat::expect_identical(nrow(out_na), 0L)

  glue_item <- dplyr::mutate(base_in, item_prod_code = "{1+1}")
  testthat::expect_warning(
    whep::build_residue_bedding_supply(glue_item),
    "\\{1\\+1\\}"
  )

  # NA item_prod_code in bio_coefs must never join NA == NA, and duplicate
  # item_prod_code in bio_coefs must not double supply mass.
  fake_coefs <- tibble::tribble(
    ~item_prod_code, ~residue_c_kgdm, ~residue_n_kgdm,
    NA_character_,   0.50,            0.05,
    "15",            0.44,            0.005,
    "15",            0.44,            0.005
  )
  testthat::local_mocked_bindings(
    whep_coef_table = function(name) fake_coefs,
    .package = "whep"
  )
  out_dedup <- whep::build_residue_bedding_supply(base_in)
  testthat::expect_equal(out_dedup$bedding_dm_t, base_in$residue_bedding_dm_t)
  testthat::expect_warning(
    out_no_na <- whep::build_residue_bedding_supply(na_item),
    "NA"
  )
  testthat::expect_identical(nrow(out_no_na), 0L)
})

testthat::test_that("build_residue_bedding_supply rejects bad mass values", {
  base_in <- .bedding_destiny()
  neg_in <- dplyr::bind_rows(
    base_in,
    dplyr::mutate(base_in, residue_bedding_dm_t = -10)
  )
  testthat::expect_error(
    whep::build_residue_bedding_supply(neg_in),
    "residue_bedding_dm_t"
  )
  for (bad_val in list(Inf, -Inf, NaN)) {
    bad_in <- dplyr::bind_rows(
      base_in,
      dplyr::mutate(base_in, residue_bedding_dm_t = bad_val)
    )
    testthat::expect_error(
      whep::build_residue_bedding_supply(bad_in),
      "residue_bedding_dm_t"
    )
  }
  chr_in <- dplyr::mutate(base_in, residue_bedding_dm_t = "100")
  testthat::expect_error(
    whep::build_residue_bedding_supply(chr_in),
    "residue_bedding_dm_t"
  )
  testthat::expect_error(
    whep::build_residue_bedding_supply(list(a = 1)),
    "x"
  )

  # Plain NA_real_ alongside positive rows stays allowed (sparse crops)
  sparse_in <- dplyr::bind_rows(
    base_in,
    dplyr::mutate(base_in, residue_bedding_dm_t = NA_real_)
  )
  testthat::expect_identical(
    whep::build_residue_bedding_supply(sparse_in),
    whep::build_residue_bedding_supply(base_in)
  )
})

testthat::test_that("add_manure_bedding rejects duplicate bedding keys", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  bed_dup <- dplyr::bind_rows(.bedding_supply(), .bedding_supply())
  testthat::expect_error(
    whep::add_manure_bedding(split, bed_dup),
    class = "whep_bedding_duplicate_keys"
  )
})

testthat::test_that("add_manure_bedding avoids col collisions", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  ref <- whep::add_manure_bedding(split, .bedding_supply())

  bed_extra <- dplyr::mutate(
    .bedding_supply(),
    stream = "collide",
    extra_note = "drop_me"
  )
  out_extra <- whep::add_manure_bedding(split, bed_extra)
  testthat::expect_identical(out_extra, ref)
  testthat::expect_false("extra_note" %in% names(out_extra))
  testthat::expect_false("stream.x" %in% names(out_extra))

  split_col <- dplyr::mutate(split, bedding_dm_t = 999, .bedding_weight = 123)
  out_col <- whep::add_manure_bedding(split_col, .bedding_supply())
  testthat::expect_identical(out_col$bedding_dm_t, split_col$bedding_dm_t)
  testthat::expect_identical(out_col$.bedding_weight, split_col$.bedding_weight)
  testthat::expect_equal(sum(out_col$dm_bedding), 1000)
})

testthat::test_that("add_manure_bedding handles DT, grouped, keys", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  bed <- .bedding_supply()
  ref <- whep::add_manure_bedding(split, bed)

  out_dt <- whep::add_manure_bedding(
    data.table::as.data.table(split),
    data.table::as.data.table(bed)
  )
  testthat::expect_identical(out_dt, ref)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  out_grp <- whep::add_manure_bedding(
    dplyr::group_by(split, .data$territory),
    dplyr::group_by(bed, .data$territory)
  )
  testthat::expect_identical(out_grp, ref)
  testthat::expect_false(dplyr::is_grouped_df(out_grp))

  bed_int <- dplyr::mutate(bed, territory = 203L)
  testthat::expect_identical(whep::add_manure_bedding(split, bed_int), ref)

  bed_sub <- dplyr::mutate(bed, sub_territory = NA_character_)
  testthat::expect_identical(whep::add_manure_bedding(split, bed_sub), ref)

  testthat::expect_error(
    whep::add_manure_bedding(
      split,
      dplyr::mutate(bed, territory = NA_character_)
    ),
    "territory"
  )
  testthat::expect_error(
    whep::add_manure_bedding(
      split,
      dplyr::mutate(bed, year = NA_integer_)
    ),
    "year"
  )
})

testthat::test_that("add_manure_bedding rejects bad numeric values", {
  split <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management()
  bed <- .bedding_supply()

  for (bad_val in list(NA_real_, NaN, Inf, -Inf, -5)) {
    sp_bad <- split
    sp_bad$n_stream[1L] <- bad_val
    testthat::expect_error(
      whep::add_manure_bedding(sp_bad, bed),
      "n_stream"
    )
    for (col in c("bedding_dm_t", "bedding_c_t", "bedding_n_t")) {
      b_bad <- bed
      b_bad[[col]] <- bad_val
      testthat::expect_error(
        whep::add_manure_bedding(split, b_bad),
        col
      )
    }
  }
  testthat::expect_error(
    whep::add_manure_bedding(split, bed, options = NULL),
    "options"
  )
  testthat::expect_error(
    whep::add_manure_bedding(split, bed, options = "ipcc_2019"),
    "options"
  )
})

testthat::test_that("zero-mass stranded bedding does not falsely warn", {
  split_past <- .bedding_intake() |>
    whep::estimate_n_excretion() |>
    whep::split_manure_management() |>
    dplyr::filter(.data$mms_type == "Pasture/Range/Paddock")
  zero_bed <- .bedding_supply(0, 0, 0)
  testthat::expect_no_warning(
    out <- whep::add_manure_bedding(split_past, zero_bed)
  )
  testthat::expect_equal(sum(out$dm_bedding), 0)

  # Positive N stranded even with 0 DM still warns
  n_only <- .bedding_supply(0, 0, 1)
  testthat::expect_warning(
    whep::add_manure_bedding(split_past, n_only),
    "no litter-using manure stream"
  )
})
