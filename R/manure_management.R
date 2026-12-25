#' Split livestock excretion across manure-management systems.
#'
#' @description
#' Splits the excreted nitrogen, carbon and volatile solids from
#' [estimate_n_excretion()] across manure-management systems (MMS), separating
#' the in-situ grazing stream (pasture/range/paddock, deposited where it falls)
#' from the collected/housed streams routed to storage. The split conserves mass:
#' the per-species MMS shares sum to one.
#'
#' @param excretion A tibble from [estimate_n_excretion()] with `year`,
#'   `territory` (a `polity_code` string, or `polity_code` /
#'   `reporting_polity_code`), `sub_territory`,
#'   `livestock_category`, `n_excretion`, `c_excretion` and `vs_excretion`.
#' @param options A named list. `mms_source` selects how the MMS shares in
#'   [regional_mms_distribution] are read:
#'   * `"regional_default"` (default): every territory takes the table's
#'     `region == "Global"` rows.
#'   * `"region_specific"`: each territory takes the rows of the region it
#'     resolves to, and the Global rows when its region has none.
#'
#'   `mms_shares` selects which half of [regional_mms_distribution] is read:
#'   `"gleam_2_0"` (default), the GLEAM 2.0 Supplement S1 Tab. 4.2-4.11
#'   ingest, or `"placeholder"`, the unsourced table it replaced (whep#958).
#'
#' @return A tibble with one row per
#'   `year x territory x sub_territory x livestock_category x mms_type`, plus
#'   `species_gen`, `loss_category`, `stream` (`"grazing"` or `"collected"`),
#'   `n_stream`, `c_stream`, `vs_stream` and `method_mms`.
#' @export
#' @examples
#' excretion <- tibble::tribble(
#'   ~year, ~territory,      ~sub_territory, ~livestock_category,
#'   ~n_excretion, ~c_excretion, ~vs_excretion,
#'   2020L, "ESP-1800-2025", NA, "Cattle_milk", 100, 1900, 60,
#'   2020L, "ESP-1800-2025", NA, "Pigs", 30, 270, 20
#' )
#' split_manure_management(excretion)
split_manure_management <- function(excretion, options = list()) {
  defaults <- list(mms_source = "regional_default", mms_shares = "gleam_2_0")
  opt <- utils::modifyList(defaults, options)
  mms_source <- opt$mms_source
  mms_shares <- opt$mms_shares
  opt$mms_source <- rlang::arg_match(
    mms_source,
    c("regional_default", "region_specific")
  )
  opt$mms_shares <- .mms_shares_arg(mms_shares)
  ex_in <- .ensure_excretion_territory(excretion)
  .check_excretion_cols(ex_in)
  n_in <- nrow(ex_in)
  if (n_in == 0L) {
    out <- tibble::new_tibble(
      list(
        year = ex_in$year[0L],
        territory = ex_in$territory[0L],
        sub_territory = ex_in$sub_territory[0L],
        livestock_category = ex_in$livestock_category[0L],
        species_gen = character(),
        loss_category = character(),
        cn_species = character(),
        mms_type = character(),
        stream = character(),
        n_stream = numeric(),
        c_stream = numeric(),
        vs_stream = numeric(),
        method_mms = character()
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, excretion))
  }

  bridge <- .species_taxonomy_bridge()
  b_idx <- match(ex_in$livestock_category, bridge$livestock_category)
  sp_gen <- bridge$species_gen[b_idx]
  loss_cat <- bridge$loss_category[b_idx]
  cn_sp <- bridge$cn_species[b_idx]

  reg_vec <- if (identical(opt$mms_source, "region_specific")) {
    .mms_region_of(ex_in$territory)
  } else {
    NULL
  }
  plan <- .mms_expand_plan(sp_gen, reg_vec, shares = opt$mms_shares)
  mms_t <- plan$mms_type
  if (anyNA(mms_t)) {
    bad <- unique(sp_gen[plan$row_idx[is.na(mms_t)]])
    cli::cli_abort("No MMS distribution for species {.val {bad}}.")
  }

  r_idx <- plan$row_idx
  frac <- plan$fraction
  n_out <- length(r_idx)
  stream <- rep("collected", n_out)
  stream[mms_t == "Pasture/Range/Paddock"] <- "grazing"

  out <- tibble::new_tibble(
    list(
      year = ex_in$year[r_idx],
      territory = ex_in$territory[r_idx],
      sub_territory = ex_in$sub_territory[r_idx],
      livestock_category = ex_in$livestock_category[r_idx],
      species_gen = sp_gen[r_idx],
      loss_category = loss_cat[r_idx],
      cn_species = cn_sp[r_idx],
      mms_type = mms_t,
      stream = stream,
      n_stream = ex_in$n_excretion[r_idx] * frac,
      c_stream = ex_in$c_excretion[r_idx] * frac,
      vs_stream = ex_in$vs_excretion[r_idx] * frac,
      method_mms = rep(paste0(opt$mms_shares, "/", opt$mms_source), n_out)
    ),
    nrow = n_out
  )
  whep_carry_access(out, excretion)
}

# Private helpers ----

.manure_mgmt_cache <- new.env(parent = emptyenv())

.check_excretion_cols <- function(excretion) {
  req <- c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "n_excretion",
    "c_excretion",
    "vs_excretion"
  )
  miss <- req[!rlang::has_name(excretion, req)]
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg excretion} is missing column{?s}: {.val {miss}}.")
  }
  invisible(NULL)
}

# Attach the MMS shares to the excretion rows, one row per (input row, MMS).
# "regional_default" gives every territory the Global rows. "region_specific"
# resolves each territory's region and hands it to the shared resolver below.
.attach_mms_shares <- function(rows, source, shares = "gleam_2_0") {
  if (identical(source, "regional_default")) {
    return(.resolve_mms_shares(rows, shares = shares))
  }
  rows$mms_region <- .mms_region_of(rows$territory)
  .resolve_mms_shares(rows, "mms_region", shares = shares)
}

# The `mms_shares` option, validated against the `source` column of the
# shipped table rather than a hardcoded list, so a variant added to the data
# becomes selectable without a second edit here.
.mms_shares_arg <- function(mms_shares) {
  rlang::arg_match(mms_shares, unique(whep::regional_mms_distribution$source))
}

# Expand an integer group-key vector against a small shares table into
# `(row_idx, mms_type, fraction)` via contiguous block indexing (zero
# data.table Cartesian join or hash/sort on large inputs). Preserves exact
# left-join order and emits one NA row for unmatched keys.
.expand_share_blocks <- function(row_key, s_key, s_mms, s_frac) {
  m <- length(row_key)
  if (m == 0L) {
    return(list(
      row_idx = integer(),
      mms_type = character(),
      fraction = numeric()
    ))
  }
  if (length(s_key) == 0L) {
    return(list(
      row_idx = seq_len(m),
      mms_type = rep(NA_character_, m),
      fraction = rep(NA_real_, m)
    ))
  }
  u_key <- unique(s_key[!is.na(s_key)])
  n_u <- length(u_key)
  if (n_u == 0L) {
    return(list(
      row_idx = seq_len(m),
      mms_type = rep(NA_character_, m),
      fraction = rep(NA_real_, m)
    ))
  }
  sk_i <- match(s_key, u_key)
  ok_s <- !is.na(sk_i)
  sk_i <- sk_i[ok_s]
  k_ord <- order(sk_i, method = "radix")
  s_mms_ord <- s_mms[ok_s][k_ord]
  s_frac_ord <- s_frac[ok_s][k_ord]
  counts <- tabulate(sk_i, nbins = n_u)
  starts <- if (n_u == 1L) 1L else c(1L, cumsum(counts)[-n_u] + 1L)

  rk_i <- match(row_key, u_key)
  ok <- !is.na(rk_i)
  row_cnt <- rep(1L, m)
  if (any(ok)) {
    row_cnt[ok] <- counts[rk_i[ok]]
  }
  n_out <- sum(row_cnt)
  row_idx <- rep.int(seq_len(m), row_cnt)
  row_start <- if (m == 1L) 1L else c(1L, cumsum(row_cnt)[-m] + 1L)
  s_start_row <- rep(NA_integer_, m)
  if (any(ok)) {
    s_start_row[ok] <- starts[rk_i[ok]]
  }
  s_pos <- rep.int(s_start_row - row_start, row_cnt) + seq_len(n_out)
  list(
    row_idx = row_idx,
    mms_type = s_mms_ord[s_pos],
    fraction = s_frac_ord[s_pos]
  )
}

# Compute `(row_idx, mms_type, fraction)` expansion plan for `species_gen`
# and optional `reg_vec`, matching `.resolve_mms_shares()` order exactly
# (regional hits first in original order, then global fallbacks).
.mms_expand_plan <- function(
  species_gen,
  reg_vec = NULL,
  shares = "gleam_2_0"
) {
  global <- .mms_global_shares(shares)
  if (is.null(reg_vec)) {
    return(.expand_share_blocks(
      species_gen,
      global$species,
      global$mms_type,
      global$fraction
    ))
  }
  regional <- .mms_regional_shares(shares)
  sp_vocab <- unique(c(species_gen, regional$species))
  rg_vocab <- unique(c(reg_vec, regional$region))
  n_sp <- length(sp_vocab)
  r_sp <- match(regional$species, sp_vocab)
  r_rg <- match(regional$region, rg_vocab)
  r_pair <- (r_rg - 1L) * n_sp + r_sp
  has_pair <- logical(n_sp * length(rg_vocab))
  has_pair[r_pair] <- TRUE

  row_sp <- match(species_gen, sp_vocab)
  row_rg <- match(reg_vec, rg_vocab)
  row_pair <- (row_rg - 1L) * n_sp + row_sp
  is_hit <- !is.na(reg_vec) & !is.na(species_gen) & has_pair[row_pair]

  n_hit <- sum(is_hit)
  n_all <- length(species_gen)
  if (n_hit == n_all) {
    return(.expand_share_blocks(
      row_pair,
      r_pair,
      regional$mms_type,
      regional$fraction
    ))
  }
  if (n_hit == 0L) {
    return(.expand_share_blocks(
      species_gen,
      global$species,
      global$mms_type,
      global$fraction
    ))
  }
  hit_pos <- which(is_hit)
  miss_pos <- which(!is_hit)
  p_hit <- .expand_share_blocks(
    row_pair[hit_pos],
    r_pair,
    regional$mms_type,
    regional$fraction
  )
  p_miss <- .expand_share_blocks(
    species_gen[miss_pos],
    global$species,
    global$mms_type,
    global$fraction
  )
  list(
    row_idx = c(hit_pos[p_hit$row_idx], miss_pos[p_miss$row_idx]),
    mms_type = c(p_hit$mms_type, p_miss$mms_type),
    fraction = c(p_hit$fraction, p_miss$fraction)
  )
}

# The one MMS-share resolver, shared by both manure engines (#679): this
# function and the Tier-2 methane / direct-N2O engine in R/livestock_manure.R,
# which calls it with region_col = "region".
#
# Rows are expanded to one row per (input row, MMS type) by joining
# `regional_mms_distribution` on `species_gen`. With no region column, or with
# `region_col` absent from `rows`, every row takes the `region == "Global"`
# distribution. With a region column, a row takes its own region's rows when
# the table has any for that (region, species), and the Global rows for that
# species otherwise. The fallback is a left_join on species only, so a row
# whose region is unknown or unmatched keeps the Global split rather than
# losing its rows or collapsing to a flat default (#201).
#
# `shares` picks the half of the table to read: the GLEAM 2.0 ingest or the
# unsourced placeholder it replaced (whep#958).
.resolve_mms_shares <- function(
  rows,
  region_col = NULL,
  shares = "gleam_2_0"
) {
  if (nrow(rows) == 0L) {
    out <- tibble::as_tibble(rows)
    out$mms_type <- character()
    out$fraction <- numeric()
    return(whep_carry_access(out, rows))
  }
  reg_vec <- if (!is.null(region_col) && rlang::has_name(rows, region_col)) {
    rows[[region_col]]
  } else {
    NULL
  }
  plan <- .mms_expand_plan(rows$species_gen, reg_vec, shares = shares)
  r_idx <- plan$row_idx
  cols <- lapply(unclass(rows), `[`, r_idx)
  cols$mms_type <- plan$mms_type
  cols$fraction <- plan$fraction
  out <- tibble::new_tibble(cols, nrow = length(r_idx))
  whep_carry_access(out, rows)
}

# The shares are renormalised to sum to one within each (region, species), so
# the split conserves mass whatever the table holds. On the shipped
# `regional_mms_distribution` every group already sums to one to within
# floating-point, in both halves of the table.
.mms_global_shares <- function(shares = "gleam_2_0") {
  tbl <- whep::regional_mms_distribution
  keep <- tbl$source == shares & tbl$region == "Global"
  sp <- tbl$species[keep]
  mms <- tbl$mms_type[keep]
  frac <- tbl$fraction[keep]
  if (length(frac) > 0L) {
    u_sp <- unique(sp)
    sp_i <- match(sp, u_sp)
    sums <- rowsum(frac, sp_i, reorder = FALSE)
    s_by <- numeric(length(u_sp))
    s_by[as.integer(rownames(sums))] <- sums[, 1L]
    frac <- frac / s_by[sp_i]
  }
  tibble::new_tibble(
    list(species = sp, mms_type = mms, fraction = frac),
    nrow = length(frac)
  )
}

.mms_regional_shares <- function(shares = "gleam_2_0") {
  tbl <- whep::regional_mms_distribution
  keep <- tbl$source == shares & tbl$region != "Global"
  reg <- tbl$region[keep]
  sp <- tbl$species[keep]
  mms <- tbl$mms_type[keep]
  frac <- tbl$fraction[keep]
  if (length(frac) > 0L) {
    grp <- paste(reg, sp, sep = "\r")
    u_g <- unique(grp)
    g_i <- match(grp, u_g)
    sums <- rowsum(frac, g_i, reorder = FALSE)
    s_by <- numeric(length(u_g))
    s_by[as.integer(rownames(sums))] <- sums[, 1L]
    frac <- frac / s_by[g_i]
  }
  tibble::new_tibble(
    list(region = reg, species = sp, mms_type = mms, fraction = frac),
    nrow = length(frac)
  )
}

# `regional_mms_distribution`'s non-Global regions are IPCC region labels --
# the vocabulary .add_ipcc_region() emits -- so the territory is resolved
# through the same GLEAM-region lookup whep#465 built for the emission-factor
# tables, rather than through a second crosswalk.
#
# Native `territory` values carry `polity_code` (e.g. `"USA-1959-2025"`),
# with explicit ISO3 literals also resolved via `whep::polity_regions`.
# Anything that matches none resolves to NA and takes Global rows.
.mms_region_of <- function(territory, year = NULL) {
  if (length(territory) == 0L) {
    return(character())
  }
  terr <- as.character(territory)
  u <- unique(terr)
  reg_u <- .mms_resolve_region_vec(u)
  reg_u[match(terr, u)]
}

.mms_resolve_region_vec <- function(territory) {
  out <- rep(NA_character_, length(territory))
  is_pol <- !is.na(territory) &
    (grepl("-", territory, fixed = TRUE) |
      territory %in% whep::polity_regions$polity_code)
  is_iso <- !is.na(territory) & !is_pol
  if (any(is_pol)) {
    out[is_pol] <- .add_ipcc_region(
      tibble::tibble(polity_code = territory[is_pol])
    )$region
  }
  if (any(is_iso)) {
    out[is_iso] <- .add_ipcc_region(
      tibble::tibble(iso3 = toupper(territory[is_iso]))
    )$region
  }
  out
}

#' Apply IPCC manure-management losses to the collected manure streams.
#'
#' @description
#' Nets the nitrogen surviving manure management onto the field, applying the
#' IPCC 2019 management-loss fractions to the collected/housed streams from
#' [split_manure_management()]: `applied_n = n_stream * (1 - FracLossMS)` where
#' `FracLossMS = FracGasMS + FracLeachMS + EF3 + FracN2MS`. The grazing
#' (pasture/range/paddock) stream is deposited in situ and keeps its full
#' nitrogen (its in-situ soil losses belong to the soil stage under IPCC Vol. 4
#' Ch. 11 `3C4`/`3C5`, UNFCCC CRF `3.D`, rather than Ch. 10 `3A2`/`3C6`, CRF
#' `3.B.2`). When combining [calculate_livestock_emissions()] or
#' [calculate_manure_emissions()] with managed-soil N2O from
#' [build_nitrogen_balance()] / [calculate_soil_n2o()], pass
#' `options = list(pasture_n2o = "exclude")` on the livestock chain so grazing
#' N2O is not counted twice (whep#1524). Indirect N2O is
#' reported as a labelled sub-flux of the already-removed volatilized and leached
#' nitrogen (the same N is not removed twice). Carbon applied to the field is
#' `c_stream * (1 - c_loss_fraction)`, the stream's carbon less what its
#' management system mineralises in storage, and the volatile solids are scaled
#' by the same ratio. The applied C:N is therefore a RESULT of that loss rather
#' than an imposed cap. Loss fractions and their sources are in
#' `inst/extdata/manure/manure_storage_c_loss.csv`: nothing for grazing or daily
#' spread, which have no storage stage; 0.420 of initial carbon for solid
#' storage and 0.424 for poultry litter (Pardo et al. 2015,
#' \doi{10.1111/gcb.12806}); 0.110 (cattle) and 0.128 (pigs) for slurry,
#' derived from Kupper et al. 2020 (\doi{10.1016/j.agee.2020.106963}) using
#' this package's own 0.47 kg C per kg volatile solids.
#'
#' Until whep#1006 this was a cap, `pmin(c_stream, applied_n * post-storage
#' C:N)`, which produced a loss only as a side effect of holding the applied
#' C:N down. That made the loss depend on the excreted composition rather than
#' on the storage system: when excreted carbon moved, the reported loss for
#' cattle solid storage fell from 40.3% to 6.9% with no coefficient changing.
#'
#' @section Bedding:
#' When the rows carry `n_bedding` and `c_bedding` (from
#' [add_manure_bedding()]), the straw bedded under housed animals is part of
#' the manure that reaches the field, and the applied C:N is the C:N of the
#' bedded farmyard manure rather than of the excreta alone. Without those
#' columns nothing changes: they default to zero and every number is the
#' excreta-only one.
#'
#' Nitrogen follows IPCC 2019 Refinement Vol. 4 Ch. 10 Eq. 10.34 (p. 10.94)
#' exactly: `NbeddingMS` sits **outside** the `(1 - FracLossMS)` term, because
#' "mineralization of nitrogen compounds in beddings occurs more slowly
#' compared to manure and the concentration of ammonia fraction in organic
#' beddings is negligible", so "both volatilization and leaching losses during
#' storage of bedding are assumed to be zero" (p. 10.93). Bedding nitrogen
#' therefore raises `applied_n` one-for-one and raises none of the loss
#' side-streams.
#'
#' Carbon has no IPCC rule at all -- manure CO2 is out of scope there -- so
#' `bedding_c_loss` selects it. `"same_as_excreta"` (default) applies the
#' stream's own storage carbon-loss fraction to the bedding carbon too: the
#' 0.420 for solid storage comes from Pardo et al. 2015
#' (\doi{10.1111/gcb.12806}, Table 2), a systematic review of whole manure
#' heaps, and a heap in solid storage in practice already contains its litter,
#' so the measured loss is a whole-heap loss. `"none"` keeps every gram of
#' bedding carbon, mirroring the zero storage loss IPCC gives bedding nitrogen;
#' it is the upper bound on applied carbon and raises the applied carbon of a
#' bedded solid-storage stream by `0.420 / (1 - 0.420) = 72%` of the bedding
#' carbon relative to the default.
#'
#' Volatile solids stay excreta-only under both, so the Tier 2 methane engine
#' in [build_livestock_ghg_extension()] is untouched. IPCC 2019 Ch. 10 does ask
#' for bedding to be combined with volatile solids when estimating manure
#' methane; that is a separate change to a separate engine and is not made
#' here.
#'
#' @param split A tibble from [split_manure_management()], optionally with the
#'   `n_bedding` and `c_bedding` columns [add_manure_bedding()] adds.
#' @param options A named list. `method` selects the loss method
#'   (`"ipcc_2019_tier2"`). `bedding_c_loss` selects how bedding carbon is
#'   treated in storage: `"same_as_excreta"` (default) or `"none"`; see the
#'   Bedding section. `indirect_n2o_source` selects the edition of
#'   [indirect_n2o_ef] the EF4 and EF5 of the indirect N2O are read from:
#'   `"ipcc_2019"` (default; EF5 0.011, Vol 4, Ch 11, Table 11.3 (Updated),
#'   p. 11.26 of the 2019 Refinement) or `"ipcc_2006"` (EF5 0.0075, Table 11.3,
#'   p. 11.24 of the 2006 Guidelines, the value shipped before whep#1245). EF4
#'   is 0.010 in both, so only the leached share of `n2o_indirect_n` moves,
#'   by a factor of 1.467; `applied_n` does not. `ef3_source` selects the
#'   edition of [ipcc_manure_ef3] the direct N2O of each stored stream is read
#'   from: `"ipcc_2019"` (default; Vol 4, Ch 10, Table 10.21 (Updated) of the
#'   2019 Refinement), `"ipcc_2019_refinement"` (reading the verified CSV
#'   `get_ipcc_2019_refinement_coefs("n2o_ef3")`), or `"as_shipped"` (the
#'   mixed table read before whep#601). It moves `n2o_direct_n` and `n2_n`,
#'   and so `applied_n`, of the collected streams; the grazing stream carries
#'   no management N2O either way. `slurry_crust` sets the liquid-slurry crust
#'   share under the 2019 edition: `"half"` (default, EF3 0.0025), `"none"` (0)
#'   or `"all"` (0.005); see [ipcc_manure_ef3]. `method_direct_n2o` records the
#'   choice (e.g. `"ipcc_2019; slurry_crust_half"`).
#'
#' @return The input rows with `manure_type`, `applied_n`, `applied_c`,
#'   `applied_vs`, `n_volatilized`, `n_leached`, `n2o_direct_n`, `n2_n`,
#'   `n2o_indirect_n`, `c_lost`, `vs_destroyed`, `n_bedding`, `c_bedding`,
#'   `method_losses`, `method_bedding_c`, `method_indirect_n2o` and
#'   `method_direct_n2o`.
#' @export
#' @examples
#' excretion <- tibble::tribble(
#'   ~year, ~territory,      ~sub_territory, ~livestock_category,
#'   ~n_excretion, ~c_excretion, ~vs_excretion,
#'   2020L, "ESP-1800-2025", NA, "Cattle_milk", 100, 1900, 60
#' )
#' apply_management_losses(split_manure_management(excretion))
apply_management_losses <- function(split, options = list()) {
  opt <- utils::modifyList(
    list(
      method = "ipcc_2019_tier2",
      bedding_c_loss = "same_as_excreta",
      indirect_n2o_source = "ipcc_2019",
      ef3_source = "ipcc_2019",
      slurry_crust = "half"
    ),
    options
  )
  if (!identical(opt$method, "ipcc_2019_tier2")) {
    cli::cli_abort("Unknown {.arg method} {.val {opt$method}}.")
  }
  bedding_c_loss <- opt$bedding_c_loss
  opt$bedding_c_loss <- rlang::arg_match(
    bedding_c_loss,
    c("same_as_excreta", "none")
  )
  indirect_n2o_source <- opt$indirect_n2o_source
  opt$indirect_n2o_source <- rlang::arg_match(
    indirect_n2o_source,
    c("ipcc_2019", "ipcc_2006")
  )
  opt$ef3_source <- .ef3_source_arg(opt$ef3_source)
  opt$slurry_crust <- .slurry_crust_arg(opt$slurry_crust)
  sp_in <- .ensure_excretion_territory(split)
  .check_split_cols(sp_in)

  n_rows <- nrow(sp_in)
  if (n_rows == 0L) {
    out <- tibble::new_tibble(
      list(
        year = sp_in$year[0L],
        territory = sp_in$territory[0L],
        sub_territory = sp_in$sub_territory[0L],
        livestock_category = sp_in$livestock_category[0L],
        species_gen = sp_in$species_gen[0L],
        mms_type = sp_in$mms_type[0L],
        manure_type = character(),
        stream = sp_in$stream[0L],
        applied_n = numeric(),
        applied_c = numeric(),
        applied_vs = numeric(),
        n_volatilized = numeric(),
        n_leached = numeric(),
        n2o_direct_n = numeric(),
        n2_n = numeric(),
        n2o_indirect_n = numeric(),
        c_lost = numeric(),
        vs_destroyed = numeric(),
        n_bedding = numeric(),
        c_bedding = numeric(),
        method_losses = character(),
        method_bedding_c = character(),
        method_indirect_n2o = character(),
        method_direct_n2o = character()
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, split))
  }

  ef4 <- .get_indirect_param("ef4_volatilization", opt$indirect_n2o_source)
  ef5 <- .get_indirect_param("ef5_leaching", opt$indirect_n2o_source)
  n2_ratio <- .n2_to_n2o_ratio()

  has_bed_n <- rlang::has_name(sp_in, "n_bedding")
  has_bed_c <- rlang::has_name(sp_in, "c_bedding")
  n_bed <- if (has_bed_n) {
    v <- as.numeric(sp_in$n_bedding)
    v[is.na(v)] <- 0
    v
  } else {
    rep(0, n_rows)
  }
  c_bed <- if (has_bed_c) {
    v <- as.numeric(sp_in$c_bedding)
    v[is.na(v)] <- 0
    v
  } else {
    rep(0, n_rows)
  }

  # Encode against compact static vocabularies directly (no unique() scan over
  # all input rows).
  mms_v <- sp_in$mms_type
  loss_tbl <- .manure_loss_fractions()
  m_vocab <- unique(loss_tbl$mms_type)
  m_idx <- match(mms_v, m_vocab)

  loss_vals <- .lookup_mms_loss_tbl(
    m_idx,
    m_vocab,
    loss_tbl,
    sp_in$loss_category
  )
  ef3_val <- .lookup_mms_ef3_tbl(
    m_idx,
    m_vocab,
    sp_in$species_gen,
    opt$ef3_source,
    opt$slurry_crust
  )
  if (anyNA(loss_vals$gas) || anyNA(ef3_val)) {
    cli::cli_abort("Missing loss fraction or EF3 for some MMS.")
  }

  is_graze <- !is.na(sp_in$stream) & sp_in$stream == "grazing"
  n_st <- as.numeric(sp_in$n_stream)
  n_st_col <- n_st
  if (any(is_graze)) {
    n_st_col[is_graze] <- 0
  }
  n_vol <- n_st_col * loss_vals$gas
  n_leach <- n_st_col * loss_vals$leach
  n2o_dir <- n_st_col * ef3_val
  n2_n <- n2o_dir * n2_ratio
  n2o_ind <- n_vol * ef4 + n_leach * ef5
  # IPCC 2019 Eq. 10.34: bedding N is added OUTSIDE the (1 - FracLossMS)
  # term, because storage volatilization and leaching of bedding N are
  # assumed zero (Ch. 10 p. 10.93). It is zero on every stream that took no
  # bedding, so the grazing branch needs no separate treatment.
  app_n <- n_st - n_vol - n_leach - n2o_dir - n2_n
  neg_n <- !is_graze & !is.na(app_n) & app_n < 0
  if (any(neg_n)) {
    app_n[neg_n] <- 0
  }
  if (has_bed_n) {
    app_n <- app_n + n_bed
  }

  mt_tbl <- .mms_manure_type()
  m_type <- mt_tbl$manure_type[match(m_vocab, mt_tbl$mms_type)][m_idx]
  c_loss_frac <- .lookup_storage_c_loss_tbl(
    m_idx,
    m_vocab,
    mms_v,
    sp_in$cn_species
  )

  # 1 applies the stream's own storage loss to the bedding carbon as well,
  # 0 exempts it; see the Bedding section.
  bedding_loss_share <- .bedding_c_loss_share(opt$bedding_c_loss)
  c_st <- as.numeric(sp_in$c_stream)
  vs_st <- as.numeric(sp_in$vs_stream)
  keep_frac <- 1 - c_loss_frac
  app_c_ex <- c_st * keep_frac
  app_c <- if (has_bed_c) {
    app_c_ex + c_bed * (1 - c_loss_frac * bedding_loss_share)
  } else {
    app_c_ex
  }
  c_lost <- if (has_bed_c) c_st + c_bed - app_c else c_st - app_c
  # Volatile solids track the EXCRETA carbon only. Bedding is organic
  # matter too, but vs_stream feeds the Tier 2 methane potential, and
  # scaling it by a carbon ratio that now includes straw would move manure
  # methane as a side effect of a soil-carbon change.
  app_vs <- vs_st * app_c_ex / c_st
  non_pos_c <- is.na(c_st) | c_st <= 0
  if (any(non_pos_c)) {
    app_vs[non_pos_c] <- vs_st[non_pos_c]
  }
  vs_dest <- vs_st - app_vs

  out <- tibble::new_tibble(
    list(
      year = sp_in$year,
      territory = sp_in$territory,
      sub_territory = sp_in$sub_territory,
      livestock_category = sp_in$livestock_category,
      species_gen = sp_in$species_gen,
      mms_type = mms_v,
      manure_type = m_type,
      stream = sp_in$stream,
      applied_n = app_n,
      applied_c = app_c,
      applied_vs = app_vs,
      n_volatilized = n_vol,
      n_leached = n_leach,
      n2o_direct_n = n2o_dir,
      n2_n = n2_n,
      n2o_indirect_n = n2o_ind,
      c_lost = c_lost,
      vs_destroyed = vs_dest,
      n_bedding = n_bed,
      c_bedding = c_bed,
      method_losses = rep(opt$method, n_rows),
      method_bedding_c = rep(opt$bedding_c_loss, n_rows),
      method_indirect_n2o = rep(opt$indirect_n2o_source, n_rows),
      method_direct_n2o = rep(
        .ef3_method_tag(opt$ef3_source, opt$slurry_crust),
        n_rows
      )
    ),
    nrow = n_rows
  )
  whep_carry_access(out, split)
}

.lookup_mms_loss_tbl <- function(m_idx, m_vocab, tbl, loss_category) {
  c_vocab <- unique(tbl$animal_category)
  n_m <- length(m_vocab)
  n_c <- length(c_vocab)
  gas_mat <- rep(NA_real_, n_m * n_c)
  leach_mat <- rep(NA_real_, n_m * n_c)
  t_idx <- (match(tbl$animal_category, c_vocab) - 1L) *
    n_m +
    match(tbl$mms_type, m_vocab)
  gas_mat[t_idx] <- tbl$frac_gas_ms
  leach_mat[t_idx] <- tbl$frac_leach_ms
  c_idx <- match(loss_category, c_vocab)
  r_idx <- (c_idx - 1L) * n_m + m_idx
  list(gas = gas_mat[r_idx], leach = leach_mat[r_idx])
}

.lookup_mms_ef3_tbl <- function(
  m_idx,
  m_vocab,
  species_gen,
  ef3_source,
  slurry_crust
) {
  tbl <- .manure_ef3_cached(ef3_source, slurry_crust)
  n_m <- length(m_vocab)
  cls_u <- c("cattle_poultry_pigs", "sheep_other")
  cls_mat <- rep(NA_real_, n_m * 2L)
  t_m <- match(tbl$mms_type, m_vocab)
  t_c <- match(tbl$ef3_class, cls_u)
  ok <- !is.na(t_m) & !is.na(t_c)
  if (any(ok)) {
    cls_mat[(t_c[ok] - 1L) * n_m + t_m[ok]] <- tbl$ef3[ok]
  }
  is_cpp <- species_gen %in% c("Cattle", "Buffalo", "Poultry", "Swine")
  r_idx <- m_idx + as.integer(!is_cpp) * n_m
  cls_mat[r_idx]
}

.lookup_storage_c_loss_tbl <- function(m_idx, m_vocab, mms_v, cn_species) {
  coefs <- .storage_c_loss_coefs()
  by_sp <- coefs[coefs$species != "All_species", , drop = FALSE]
  by_mms <- coefs[coefs$species == "All_species", , drop = FALSE]
  n_m <- length(m_vocab)
  fb_by_m <- by_mms$c_loss_fraction[match(m_vocab, by_mms$mms_type)]
  val <- fb_by_m[m_idx]
  if (nrow(by_sp) > 0L) {
    s_vocab <- unique(by_sp$species)
    s_idx <- match(cn_species, s_vocab)
    has_sp <- !is.na(s_idx)
    if (any(has_sp)) {
      sp_mat <- rep(NA_real_, n_m * length(s_vocab))
      t_m <- match(by_sp$mms_type, m_vocab)
      t_s <- match(by_sp$species, s_vocab)
      ok_t <- !is.na(t_m) & !is.na(t_s)
      if (any(ok_t)) {
        sp_mat[(t_s[ok_t] - 1L) * n_m + t_m[ok_t]] <-
          by_sp$c_loss_fraction[ok_t]
      }
      hi <- which(has_sp)
      sp_val <- sp_mat[(s_idx[hi] - 1L) * n_m + m_idx[hi]]
      use_sp <- !is.na(sp_val)
      if (any(use_sp)) {
        val[hi[use_sp]] <- sp_val[use_sp]
      }
    }
  }
  if (anyNA(val)) {
    missing <- sort(unique(mms_v[is.na(val)]))
    if (length(missing) > 0L) {
      cli::cli_abort(c(
        "No storage carbon-loss fraction for MMS {.val {missing}}.",
        i = "Add a row to
             {.file inst/extdata/manure/manure_storage_c_loss.csv} with its
             source. A missing system must not silently lose nothing."
      ))
    }
  }
  val
}

# Bedding carbon and nitrogen are optional: a split that never met
# add_manure_bedding() carries neither column and must come out of this
# function with exactly the numbers it had before bedding existed. Zero is the
# right fill here and only here -- it is a declared absence, stamped on every
# row by method_bedding_c, not a measurement that went missing.
.attach_bedding_streams <- function(split) {
  split |>
    ensure_columns(
      tibble::tibble(n_bedding = numeric(), c_bedding = numeric()),
      defaults = list(n_bedding = 0, c_bedding = 0)
    ) |>
    dplyr::mutate(
      n_bedding = tidyr::replace_na(.data$n_bedding, 0),
      c_bedding = tidyr::replace_na(.data$c_bedding, 0)
    )
}

# How much of the stream's excreta carbon-loss fraction the bedding carbon
# also suffers. See the Bedding section of apply_management_losses() for why
# "same_as_excreta" is the default.
.bedding_c_loss_share <- function(bedding_c_loss) {
  switch(bedding_c_loss, same_as_excreta = 1, none = 0)
}

.check_split_cols <- function(split) {
  req <- c(
    "species_gen",
    "mms_type",
    "loss_category",
    "cn_species",
    "stream",
    "n_stream",
    "c_stream",
    "vs_stream"
  )
  miss <- req[!rlang::has_name(split, req)]
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg split} is missing column{?s}: {.val {miss}}.")
  }
  invisible(NULL)
}

.manure_ef3_cached <- function(
  ef3_source = "ipcc_2019",
  slurry_crust = "half"
) {
  key <- paste("ef3", ef3_source, slurry_crust, sep = "|")
  cached <- .manure_mgmt_cache[[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  tbl <- .manure_ef3(ef3_source, slurry_crust)
  .manure_mgmt_cache[[key]] <- tbl
  tbl
}

# EF3 (direct-N2O from management) per engine MMS type and pasture animal
# class, read from one `edition` of `ipcc_manure_ef3`. Rows published for
# every animal (`animal_class == "all"`) are repeated for each class, so the
# join on `(mms_type, ef3_class)` is one-to-one whichever class a row is.
.manure_ef3 <- function(ef3_source = "ipcc_2019", slurry_crust = "half") {
  ef_raw <- if (identical(ef3_source, "ipcc_2019_refinement")) {
    get_ipcc_2019_refinement_coefs("n2o_ef3") |>
      dplyr::filter(
        !is.na(.data$engine_mms_type),
        .data$climate_disaggregation %in% c("all", "aggregated")
      ) |>
      dplyr::transmute(
        mms_type = .data$engine_mms_type,
        animal_class = .data$animal_class,
        ef3 = .data$ef3_kg_n2o_n_per_kg_n
      )
  } else {
    whep::ipcc_manure_ef3 |>
      dplyr::filter(.data$edition == ef3_source)
  }
  ef <- .mix_slurry_crust(ef_raw, slurry_crust)
  classes <- c("cattle_poultry_pigs", "sheep_other")
  dplyr::bind_rows(
    dplyr::filter(ef, .data$animal_class != "all"),
    ef |>
      dplyr::filter(.data$animal_class == "all") |>
      dplyr::select(-"animal_class") |>
      tidyr::crossing(animal_class = classes)
  ) |>
    dplyr::select("mms_type", ef3_class = "animal_class", "ef3")
}

# The engine carries one "Liquid/Slurry" label, but the 2019 Table 10.21
# (Updated) prices slurry with a natural crust at 0.005 and without one at 0.
# The label takes their mix at the `slurry_crust` share: "half" (default) is
# GLEAM 2.0's stated assumption for its pig and chicken slurry (Supplement S1,
# Tab. 4.8-4.11 footnote: "50% of this manure management system is assumed
# to present natural crust"), extended to the other species, whose GLEAM
# tables state no share; "none" and "all" are the two published rows. An
# edition with a single slurry row (`"as_shipped"`) is returned unchanged.
.mix_slurry_crust <- function(ef, slurry_crust = "half") {
  parts <- c("Liquid/Slurry - With Crust", "Liquid/Slurry - No Crust")
  crust <- ef$ef3[ef$mms_type == parts[1]]
  bare <- ef$ef3[ef$mms_type == parts[2]]
  if (length(crust) == 0L) {
    return(ef)
  }
  share <- .slurry_crust_share(slurry_crust)
  dplyr::bind_rows(
    dplyr::filter(ef, !.data$mms_type %in% parts),
    tibble::tibble(
      mms_type = "Liquid/Slurry",
      animal_class = "all",
      ef3 = share * crust + (1 - share) * bare
    )
  )
}

.slurry_crust_share <- function(slurry_crust) {
  switch(slurry_crust, half = 0.5, none = 0, all = 1)
}

# The EF3 choice as recorded in `method_direct_n2o` / `method_manure_n2o`: the
# crust share only where the edition mixes one.
.ef3_method_tag <- function(ef3_source, slurry_crust) {
  if (identical(ef3_source, "as_shipped")) {
    return(ef3_source)
  }
  paste0(ef3_source, "; slurry_crust_", slurry_crust)
}

# The pasture EF3 class of IPCC 2019 Vol 4, Ch 11, Table 11.1 (Updated):
# EF3PRP,CPP for "cattle (dairy, non-dairy and buffalo), poultry and pigs",
# EF3PRP,SO for "sheep and 'other animals'", which the same chapter lists as
# goats, horses, mules, donkeys, camels, reindeer and camelids. Any species
# outside the first group is therefore in the second.
.ef3_animal_class <- function(species_gen) {
  out <- rep("sheep_other", length(species_gen))
  out[species_gen %in% c("Cattle", "Buffalo", "Poultry", "Swine")] <-
    "cattle_poultry_pigs"
  out
}

# Storage carbon loss, per management system, from a sourced table.
#
# This REPLACED a C:N cap (`applied_c = pmin(c_stream, applied_n * cn_post)`),
# which produced a storage loss only as a side effect of the applied C:N being
# held below a tabulated post-storage value. That coupling failed the moment
# excreted carbon changed: when whep#1006 took excreted C from the volatile
# solids instead of a dung C:N, the cap stopped binding for cattle solid
# storage and the reported loss collapsed from 40.3% (beef) and 26.7% (dairy)
# to 6.9% and 8.1%, with no coefficient having changed. A loss term that moves
# because something else moved is not a modelled quantity.
#
# So storage loss is now its own coefficient with its own source, and the
# post-storage C:N falls out as a RESULT rather than being imposed. The
# `bio_coefs` Solid/Liquid C:N values are no longer read here.
#
# Values and provenance live in inst/extdata/manure/manure_storage_c_loss.csv.
# In summary: grazing and daily spread lose nothing because neither has a
# storage stage (IPCC 2019 Table 10.18, definitional); solid storage loses
# 0.420 of initial carbon and poultry litter 0.424 (Pardo et al. 2015,
# doi:10.1111/gcb.12806, Table 2 -- a systematic review, on a carbon basis);
# slurry loses 0.110 (cattle) and 0.128 (pigs), DERIVED from Kupper et al.
# 2020 (doi:10.1016/j.agee.2020.106963) gas-per-VS figures using this
# package's own 0.47 kg C per kg VS, so one carbon fraction is used
# throughout. IPCC publishes no carbon-loss fraction for any system and puts
# manure CO2 out of scope, which is why none of this is cited to it.
.storage_c_loss_coefs <- function() {
  cached <- .manure_mgmt_cache[["storage_c_loss"]]
  if (!is.null(cached)) {
    return(cached)
  }
  out <- system.file(
    "extdata",
    "manure",
    "manure_storage_c_loss.csv",
    package = "whep"
  ) |>
    utils::read.csv(stringsAsFactors = FALSE) |>
    tibble::as_tibble()
  .manure_mgmt_cache[["storage_c_loss"]] <- out
  out
}

# Join the loss fraction on (mms_type, species), falling back to the table's
# own `All_species` row. The fallback is a row in the table, not a default in
# the code, so a species with no published value is visible in the data rather
# than being silently absorbed here.
.attach_storage_c_loss <- function(out) {
  coefs <- .storage_c_loss_coefs()
  by_sp <- coefs[coefs$species != "All_species", , drop = FALSE]
  by_mms <- coefs[coefs$species == "All_species", , drop = FALSE]
  m_vocab <- unique(coefs$mms_type)
  s_vocab <- unique(by_sp$species)
  n_m <- length(m_vocab)
  sp_mat <- rep(NA_real_, n_m * max(1L, length(s_vocab)))
  if (nrow(by_sp) > 0L) {
    sp_idx <- (match(by_sp$species, s_vocab) - 1L) *
      n_m +
      match(by_sp$mms_type, m_vocab)
    sp_mat[sp_idx] <- by_sp$c_loss_fraction
  }
  r_m <- match(out$mms_type, m_vocab)
  r_s <- match(out$cn_species, s_vocab)
  val <- sp_mat[(r_s - 1L) * n_m + r_m]
  fallback <- by_mms$c_loss_fraction[match(out$mms_type, by_mms$mms_type)]
  miss_sp <- is.na(val)
  if (any(miss_sp)) {
    val[miss_sp] <- fallback[miss_sp]
  }
  missing <- sort(unique(out$mms_type[is.na(val)]))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "No storage carbon-loss fraction for MMS {.val {missing}}.",
      i = "Add a row to
           {.file inst/extdata/manure/manure_storage_c_loss.csv} with its
           source. A missing system must not silently lose nothing."
    ))
  }
  out$c_loss_fraction <- val
  out
}

# Map each engine MMS to the bio_coefs manure_type whose post-storage C:N applies:
# grazing deposition is fresh excreta; solid systems use the solid C:N; slurry
# and lagoon use the liquid C:N. The applied C:N is therefore the post-storage
# value, not the fresh-excreta value.
.mms_manure_type <- function() {
  tibble::tribble(
    ~mms_type,
    ~manure_type,
    "Pasture/Range/Paddock",
    "Excreta",
    "Daily Spread",
    "Solid",
    "Solid Storage",
    "Solid",
    "Liquid/Slurry",
    "Liquid",
    "Anaerobic Lagoon",
    "Liquid",
    "Poultry Manure",
    "Solid"
  )
}
