# FAOSTAT as an opt-in source for the nitrogen balance's manure terms
# (whep#1197).
#
# build_n_inputs() takes its three manure terms from the WHEP manure engine
# (build_livestock_nutrient_flows() over the realised feed intake). This file is
# the selectable alternative, `manure_method = "faostat"`: the same three terms
# read from the FAOSTAT livestock-emissions domain (the
# `faostat-emissions-livestock` pin) and spread to crops and cells with the
# spreaders WHEP already uses for national totals. It is a cross-check on the
# engine, never the default and never a fallback.
#
#   * manure_solid + manure_liquid <- "Manure applied to soils (N content)",
#     Item "All Animals". Read by .manure_applied_n_polity()
#     (R/crop_soil_n2o_extension.R), which keeps the "FAO TIER 1" source,
#     converts kg to t and resolves raw FAOSTAT codes onto `(year, polity_code)`
#     at Boundary 1, dropping aggregate reporting codes. Split into solid and
#     liquid with the ENGINE's own post-storage solid share per polity-year, so
#     the loss cascade's Solid/Liquid factors still apply; spread to crops by
#     harvested-area share and to cells by spatialize_country_n_to_crops(), the
#     spreader the synthetic term already uses.
#   * excreta <- "Manure left on pasture (N content)", read PER SPECIES, mapped
#     to a species group through inst/extdata/livestock_mapping.csv and spread
#     to cells by build_gridded_livestock() with that mapping's spatial proxies
#     -- the livestock spreader the local feed-intake grain already uses.
#     The species groups are summed away per row, but their IPCC 2019 CPP
#     share is kept as `excreta_cpp_share` (R/excreta_species_mix.R).

# ---- Method vocabulary -------------------------------------------------------

.ni_manure_methods <- function() {
  c("livestock_intake", "faostat")
}

# Read off `data` so build_nitrogen_balance(), which forwards its whole `data`
# list, can select the source without an argument of its own. The default is the
# engine, so an unset value moves no published number.
.ni_manure_method <- function(data) {
  rlang::arg_match0(
    data$manure_method %||% "livestock_intake",
    .ni_manure_methods(),
    "manure_method"
  )
}

# The `data` entries whose presence asks for the manure stream. Under
# "faostat" the engine intake is still needed, for the solid:liquid split.
.ni_manure_stream_inputs <- function(method) {
  if (method == "faostat") {
    return(c("manure", "livestock_intake"))
  }
  "livestock_intake"
}

# The extra inputs a driver has to build for the chosen source, and only for
# it: under the default nothing here is built, so nothing here can fail.
.ni_manure_stages <- function(method) {
  if (method == "faostat") {
    return(c("manure", "livestock_spatial"))
  }
  character()
}

# ---- The FAOSTAT manure stream -----------------------------------------------

# Choosing the source is itself the request for these terms, so a missing input
# aborts rather than returning no manure. `data` is read with `[[` throughout:
# `data$manure` partial-matches `data$manure_method`.
.n_inputs_manure_faostat <- function(data) {
  .ni_check_faostat_inputs(data)
  applied <- .ni_faostat_applied(data)
  pasture <- .ni_faostat_pasture(data)
  out <- whep_carry_access(
    dplyr::bind_rows(applied, pasture),
    applied,
    pasture
  )
  if (identical(data$.geo_key, "area_code")) {
    map <- .ni_faostat_exit_map(data, out)
    out <- whep_carry_access(
      .nb_exit_polity(out, list(legacy = TRUE, map = map)),
      out
    )
  }
  out
}

.ni_check_faostat_inputs <- function(data) {
  needed <- c("manure", "livestock_intake", "primary_prod")
  if (!is.null(data[["cell_polity"]])) {
    needed <- c(needed, "livestock_spatial")
  }
  missing <- needed[purrr::map_lgl(needed, \(nm) is.null(data[[nm]]))]
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.code manure_method = \"faostat\"} needs {.field data${missing}}.",
      i = "{.field manure} is the {.val faostat-emissions-livestock} pin,
           {.field livestock_intake} supplies the manure engine's solid:liquid
           split, {.field primary_prod} the crop area shares and
           {.field livestock_spatial} the surfaces
           {.fn build_gridded_livestock} spreads pasture manure over."
    ),
    class = "whep_manure_faostat_input"
  )
}

# ---- Applied manure (cropland, solid + liquid) -------------------------------

.ni_faostat_applied <- function(data) {
  manure <- data[["manure"]]
  keep_src <- if (rlang::has_name(manure, "Source")) {
    src <- manure[["Source"]]
    !is.na(src) & src == "FAO TIER 1"
  } else {
    rep(TRUE, nrow(manure))
  }
  if (rlang::has_name(manure, "Element")) {
    el <- manure[["Element"]]
    keep_src <- keep_src &
      !is.na(el) &
      el == "Manure applied to soils (N content)"
  }
  .ni_check_faostat_unit_vec(manure, keep_src, "kg")
  split <- .manure_applied_n_polity(manure) |>
    .ni_split_applied(.ni_engine_solid_share(data))
  if (nrow(split) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        lon = numeric(),
        lat = numeric(),
        polity_code = character(),
        item_cbs_code = integer(),
        year = integer(),
        n_input_t = numeric(),
        fert_type = character(),
        method_manure = character()
      ),
      manure,
      data$primary_prod,
      data$livestock_intake
    ))
  }
  shares <- .ni_faostat_crop_shares_polity(data$primary_prod)
  shares_pol <- .nb_enter_polity(shares, legacy = FALSE)$data

  alloc_data <- NULL
  grid_pol <- NULL
  if (!is.null(data$cell_polity)) {
    alloc_data <- .ni_allocation_data(data)
    if (
      !is.null(alloc_data$crop_allocation) &&
        !.crop_alloc_has_identity(alloc_data$crop_allocation$weights)
    ) {
      alloc_data$crop_allocation <- .n_allocation_to_polity(
        alloc_data$crop_allocation
      )
    }
    grid_pol <- .ni_faostat_grid_polity(
      data$cell_polity,
      unique(split[["year"]])
    )
  }

  ft <- split[["fert_type"]]
  mm <- split[["method_manure"]]
  pair_k <- paste(ft, mm, sep = "\r")
  u_idx <- which(!duplicated(pair_k))
  parts <- lapply(u_idx, function(k) {
    ft_k <- ft[[k]]
    mm_k <- mm[[k]]
    sub <- split[
      ft == ft_k & mm == mm_k,
      c("year", "polity_code", "n_t"),
      drop = FALSE
    ]
    sp_out <- .ni_spread_country_to_crops(
      sub,
      shares_pol,
      data,
      alloc_data = alloc_data,
      grid_pol = grid_pol,
      shares_entered = TRUE
    )
    sp_out[["fert_type"]] <- rep(ft_k, nrow(sp_out))
    sp_out[["method_manure"]] <- rep(mm_k, nrow(sp_out))
    sp_out
  })
  out <- dplyr::bind_rows(parts)
  whep_carry_access(out, manure, data$primary_prod, data$livestock_intake)
}

.ni_faostat_crop_shares_polity <- function(primary_prod) {
  if (rlang::has_name(primary_prod, "area_share")) {
    return(.ni_synthetic_shares_polity(primary_prod, "area_share"))
  }
  .crop_area_shares_polity(.ensure_polity_key(primary_prod))
}

# The engine's post-storage solid share of collected manure N per
# polity-year, over every land use it reached. The same engine run the
# default manure term uses, so the split is the default's own.
.ni_engine_solid_share <- function(data) {
  data$livestock_intake <- .nb_grazed_territory(data$livestock_intake)
  if (
    is.list(data[["gridded"]]) &&
      is.data.frame(data[["gridded"]]$crops) &&
      !rlang::has_name(data[["gridded"]]$crops, "territory")
  ) {
    data$gridded$crops <- .nb_grazed_territory(data$gridded$crops)
  }
  app <- .ni_manure_flows(data)$applied
  if (nrow(app) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      solid_share = numeric()
    ))
  }
  mt <- app[["manure_type"]]
  an <- as.double(app[["applied_n"]])
  sol_v <- numeric(nrow(app))
  liq_v <- numeric(nrow(app))
  is_sol <- !is.na(mt) & mt == "Solid"
  is_liq <- !is.na(mt) & mt == "Liquid"
  sol_v[is_sol] <- an[is_sol]
  liq_v[is_liq] <- an[is_liq]
  agg <- .nmf_sum_by_2(
    as.integer(app[["year"]]),
    as.character(app[["territory"]]),
    cbind(sol_v, liq_v)
  )
  pol <- .nb_territory_to_polity(agg$k2, agg$k1)
  sol_s <- agg$sums[, 1L]
  liq_s <- agg$sums[, 2L]
  share <- sol_s / (sol_s + liq_s)
  keep <- !is.na(pol) & is.finite(share)
  tibble::new_tibble(
    list(
      year = agg$k1[keep],
      polity_code = pol[keep],
      solid_share = share[keep]
    ),
    nrow = sum(keep)
  )
}

# Split each national applied total by the engine's solid share. A polity-year
# the engine gives no share for (no collected manure there at all) is booked
# wholly as solid and stamped "faostat_all_solid", and the warning names every
# such polity-year with its tonnage: the mass stays, and the assumption is
# visible on the row that carries it.
.ni_split_applied <- function(totals, shares) {
  pos <- !is.na(totals[["manure_applied_n_t"]]) &
    totals[["manure_applied_n_t"]] > 0
  if (!any(pos)) {
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        fert_type = character(),
        n_t = numeric(),
        method_manure = character()
      ),
      totals,
      shares
    ))
  }
  yr <- totals[["year"]][pos]
  pol <- totals[["polity_code"]][pos]
  tot_n <- totals[["manure_applied_n_t"]][pos]

  if (nrow(shares) > 0L) {
    m <- .nmf_match_2(yr, pol, shares[["year"]], shares[["polity_code"]])
    s_share <- shares[["solid_share"]][m]
  } else {
    s_share <- rep(NA_real_, length(yr))
  }

  na_s <- is.na(s_share)
  if (any(na_s)) {
    .ni_warn_all_solid(tibble::new_tibble(
      list(
        year = yr[na_s],
        polity_code = pol[na_s],
        manure_applied_n_t = tot_n[na_s]
      ),
      nrow = sum(na_s)
    ))
  }

  s_eff <- s_share
  s_eff[na_s] <- 1
  has_s <- !na_s
  n_sol <- length(yr)
  n_liq <- sum(has_s)

  out <- tibble::new_tibble(
    list(
      year = c(yr, yr[has_s]),
      polity_code = c(pol, pol[has_s]),
      fert_type = c(rep("manure_solid", n_sol), rep("manure_liquid", n_liq)),
      n_t = c(tot_n * s_eff, tot_n[has_s] * (1 - s_share[has_s])),
      method_manure = c(
        ifelse(na_s, "faostat_all_solid", "faostat"),
        rep("faostat", n_liq)
      )
    ),
    nrow = n_sol + n_liq
  )
  whep_carry_access(out, totals, shares)
}

.ni_warn_all_solid <- function(unsplit) {
  if (nrow(unsplit) == 0L) {
    return(invisible(NULL))
  }
  labels <- paste0(
    unsplit$polity_code,
    "/",
    unsplit$year,
    ": ",
    signif(unsplit$manure_applied_n_t, 6),
    " t N"
  )
  cli::cli_warn(
    c(
      "Booking FAOSTAT applied manure as solid for {nrow(unsplit)}
       country-year{?s} the manure engine gives no solid:liquid split for.",
      i = "{.field polity_code}/{.field year}: {.val {labels}}.",
      i = "Stamped {.val faostat_all_solid} in {.field method_manure}."
    ),
    class = "whep_manure_faostat_all_solid"
  )
}

# spatialize_country_n_to_crops(), called exactly as the synthetic term calls
# it: to crops only when there are no cells, to cells when there are.
.ni_spread_country_to_crops <- function(
  totals,
  shares,
  data,
  alloc_data = NULL,
  grid_pol = NULL,
  shares_entered = FALSE
) {
  tot_in <- .nb_enter_polity(totals)
  shares_pol <- if (isTRUE(shares_entered)) {
    shares
  } else {
    .nb_enter_polity(shares, legacy = FALSE)$data
  }
  if (is.null(data$cell_polity)) {
    return(
      spatialize_country_n_to_crops(
        tot_in$data,
        shares_pol,
        cell_polity = NULL,
        resolution = "polity_crop",
        polity_validity = .ni_polity_validity(data)
      ) |>
        dplyr::transmute(
          lon = NA_real_,
          lat = NA_real_,
          .data$polity_code,
          .data$item_cbs_code,
          .data$year,
          n_input_t = .data$n_t
        ) |>
        .nb_exit_polity(tot_in)
    )
  }
  if (is.null(alloc_data)) {
    alloc_data <- .ni_allocation_data(data)
    if (
      !is.null(alloc_data$crop_allocation) &&
        !.crop_alloc_has_identity(alloc_data$crop_allocation$weights)
    ) {
      alloc_data$crop_allocation <- .n_allocation_to_polity(
        alloc_data$crop_allocation
      )
    }
  }
  if (is.null(grid_pol)) {
    grid_pol <- .ni_faostat_grid_polity(
      data$cell_polity,
      unique(tot_in$data$year)
    )
  }
  spatialize_country_n_to_crops(
    tot_in$data,
    shares_pol,
    cell_polity = grid_pol,
    resolution = "grid",
    polity_validity = .ni_polity_validity(data),
    data = alloc_data
  ) |>
    dplyr::transmute(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_cbs_code,
      .data$year,
      n_input_t = .data$n_t,
      method_crop_components = .data$method_crop_components
    ) |>
    .nb_exit_polity(tot_in)
}

# ---- Pasture manure (grassland, excreta) -------------------------------------

.ni_faostat_pasture <- function(data) {
  mapping <- .ni_livestock_mapping(data)
  species <- .ni_pasture_by_species(data[["manure"]]) |>
    .ni_pasture_species_groups(mapping)
  rows <- if (is.null(data$cell_polity)) {
    .ni_pasture_polity(species)
  } else {
    .ni_pasture_grid(species, data, mapping = mapping)
  }
  n_r <- nrow(rows)
  rows[["item_cbs_code"]] <- rep(3000L, n_r)
  rows[["fert_type"]] <- rep("excreta", n_r)
  rows[["method_manure"]] <- rep("faostat", n_r)
  whep_carry_access(rows, data[["manure"]])
}

# The FAOSTAT aggregate items of the livestock-emissions domain, each the sum of
# leaf items also in the pin: All Animals, Cattle, Chickens, Poultry Birds,
# Sheep and Goats, Swine, Mules and Asses, Camels and Llamas. Reading a leaf
# and its aggregate would count the same manure twice, so these are excluded
# by code and the leaves are then checked to sum to "All Animals".
.ni_faostat_aggregate_items <- function() {
  c(1755L, 1757L, 1054L, 2029L, 1749L, 1048L, 1759L, 1760L)
}

.nmf_sum_by_2 <- function(k1, k2, val_mat) {
  n <- length(k1)
  if (n == 0L) {
    return(list(
      k1 = k1[0L],
      k2 = k2[0L],
      sums = matrix(numeric(0L), nrow = 0L, ncol = ncol(val_mat))
    ))
  }
  u1 <- unique(k1)
  u2 <- unique(k2)
  n2 <- length(u2)
  i1 <- match(k1, u1)
  i2 <- match(k2, u2)
  if (as.double(length(u1)) * as.double(n2) <= .Machine$integer.max) {
    key <- (i1 - 1L) * n2 + i2
    if (anyDuplicated(key) == 0L) {
      return(list(k1 = k1, k2 = k2, sums = val_mat))
    }
    u_key <- unique(key)
    g <- match(key, u_key)
    first <- !duplicated(g)
    agg <- rowsum(val_mat, g, reorder = FALSE)
    return(list(k1 = k1[first], k2 = k2[first], sums = unname(agg)))
  }
  dt <- data.table::data.table(k1 = k1, k2 = k2)
  vcols <- paste0("v", seq_len(ncol(val_mat)))
  for (j in seq_along(vcols)) {
    data.table::set(dt, j = vcols[[j]], value = val_mat[, j])
  }
  res <- dt[, lapply(.SD, sum), by = c("k1", "k2"), .SDcols = vcols]
  s_mat <- matrix(0, nrow = nrow(res), ncol = ncol(val_mat))
  for (j in seq_along(vcols)) {
    s_mat[, j] <- res[[vcols[[j]]]]
  }
  list(k1 = res[["k1"]], k2 = res[["k2"]], sums = s_mat)
}

.nmf_match_2 <- function(a1, a2, b1, b2) {
  if (length(a1) == 0L || length(b1) == 0L) {
    return(rep(NA_integer_, length(a1)))
  }
  u1 <- unique(c(a1, b1))
  u2 <- unique(c(a2, b2))
  n2 <- as.double(length(u2))
  if (as.double(length(u1)) * n2 <= 2^52) {
    ka <- (as.double(match(a1, u1)) - 1) * n2 + as.double(match(a2, u2))
    kb <- (as.double(match(b1, u1)) - 1) * n2 + as.double(match(b2, u2))
    return(match(ka, kb))
  }
  match(paste(a1, a2, sep = "\r"), paste(b1, b2, sep = "\r"))
}

.nmf_sum_by_3 <- function(k1, k2, k3, vals) {
  n <- length(k1)
  if (n == 0L) {
    return(list(k1 = k1[0L], k2 = k2[0L], k3 = k3[0L], sum = numeric(0L)))
  }
  u1 <- unique(k1)
  u2 <- unique(k2)
  u3 <- unique(k3)
  n2 <- as.double(length(u2))
  n3 <- as.double(length(u3))
  if (as.double(length(u1)) * n2 * n3 <= 2^52) {
    key <- ((as.double(match(k1, u1)) - 1) *
      n2 +
      (as.double(match(k2, u2)) - 1)) *
      n3 +
      as.double(match(k3, u3))
    if (anyDuplicated(key) == 0L) {
      return(list(k1 = k1, k2 = k2, k3 = k3, sum = vals))
    }
    u_key <- unique(key)
    g <- match(key, u_key)
    first <- !duplicated(g)
    agg <- as.numeric(rowsum(vals, g, reorder = FALSE))
    return(list(k1 = k1[first], k2 = k2[first], k3 = k3[first], sum = agg))
  }
  dt <- data.table::data.table(k1 = k1, k2 = k2, k3 = k3, v = vals)
  res <- dt[, lapply(.SD, sum), by = c("k1", "k2", "k3"), .SDcols = "v"]
  list(k1 = res[["k1"]], k2 = res[["k2"]], k3 = res[["k3"]], sum = res[["v"]])
}

# Per-species "Manure left on pasture (N content)" in tonnes N, one reporting
# source, resolved once at Boundary 1 onto `(year, polity_code)` so FAOSTAT's
# non-territory rollups (5000 "World", 5xxx regions, 420 "Sub-Saharan Africa",
# 351 "China") resolve to NA and are dropped without entering internal joins.
.ni_pasture_by_species <- function(manure) {
  element <- "Manure left on pasture (N content)"
  check_labels_supplied(
    manure,
    "Element",
    element,
    details = c(i = "Source: the {.val faostat-emissions-livestock} pin.")
  )
  keep <- rep(TRUE, nrow(manure))
  if (rlang::has_name(manure, "Source")) {
    src <- manure[["Source"]]
    keep <- keep & !is.na(src) & src == "FAO TIER 1"
  }
  el <- manure[["Element"]]
  keep <- keep & !is.na(el) & el == element
  .ni_check_faostat_unit_vec(manure, keep, "kg")

  if (!any(keep)) {
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_code = integer(),
        item = character(),
        n_t = numeric()
      ),
      manure
    ))
  }

  yr_col <- if (rlang::has_name(manure, "Year")) "Year" else "year"
  code_col <- if (rlang::has_name(manure, "Item Code")) {
    "Item Code"
  } else {
    "item_code"
  }
  item_col <- if (rlang::has_name(manure, "Item")) "Item" else "item"

  yr_v <- as.integer(manure[[yr_col]][keep])
  code_v <- as.integer(manure[[code_col]][keep])
  item_v <- manure[[item_col]][keep]
  nt_v <- as.numeric(manure[["Value"]][keep]) / 1000

  if (
    rlang::has_name(manure, "polity_code") &&
      !rlang::has_name(manure, "Area Code")
  ) {
    sub_df <- .ensure_polity_key(
      manure[keep, , drop = FALSE],
      year_col = yr_col
    )
    pol_v <- as.character(sub_df[["polity_code"]])
  } else {
    area_v <- as.integer(manure[["Area Code"]][keep])
    # Resolve unique (area_code, year) pairs once instead of every species row.
    u_yr <- unique(yr_v)
    u_ar <- unique(area_v)
    n_ar <- length(u_ar)
    if (as.double(length(u_yr)) * as.double(n_ar) <= .Machine$integer.max) {
      pk <- (match(yr_v, u_yr) - 1L) * n_ar + match(area_v, u_ar)
      u_pos <- which(!duplicated(pk))
      pairs <- tibble::new_tibble(
        list(year = yr_v[u_pos], .raw_area = area_v[u_pos]),
        nrow = length(u_pos)
      ) |>
        add_polity_code(code_column = ".raw_area", year_column = "year")
      pol_v <- as.character(pairs[["polity_code"]])[match(pk, pk[u_pos])]
    } else {
      pairs_dt <- unique(data.table::data.table(
        year = yr_v,
        .raw_area = area_v
      ))
      resolved <- add_polity_code(
        tibble::as_tibble(pairs_dt),
        code_column = ".raw_area",
        year_column = "year"
      )
      pol_v <- as.character(resolved[["polity_code"]])[.nmf_match_2(
        yr_v,
        area_v,
        resolved[["year"]],
        resolved[[".raw_area"]]
      )]
    }
  }

  ok <- !is.na(nt_v) & nt_v >= 0 & !is.na(pol_v)
  parsed <- tibble::new_tibble(
    list(
      year = yr_v[ok],
      polity_code = pol_v[ok],
      item_code = code_v[ok],
      item = item_v[ok],
      n_t = nt_v[ok]
    ),
    nrow = sum(ok)
  )
  whep_carry_access(.ni_check_pasture_leaves(parsed), manure)
}

.ni_check_faostat_unit_vec <- function(manure, keep, unit) {
  if (!rlang::has_name(manure, "Unit") || !any(keep)) {
    return(invisible(NULL))
  }
  found <- setdiff(unique(manure[["Unit"]][keep]), unit)
  if (length(found) > 0L) {
    cli::cli_abort(c(
      "FAOSTAT manure N is not in {.val {unit}}.",
      i = "Found unit{?s}: {.val {found}}."
    ))
  }
  invisible(NULL)
}

# The leaves (every item except the aggregates) must add back to "All
# Animals" in every polity-year that reports it; a new aggregate or a lost
# leaf would otherwise double count or drop manure without a trace.
.ni_check_pasture_leaves <- function(rows) {
  if (nrow(rows) == 0L) {
    return(rows)
  }
  aggregates <- .ni_faostat_aggregate_items()
  ic <- rows[["item_code"]]
  yr <- rows[["year"]]
  pol <- rows[["polity_code"]]
  nt <- rows[["n_t"]]

  is_tot <- !is.na(ic) & ic == 1755L
  is_leaf <- !(ic %in% aggregates)
  if (any(is_tot)) {
    tot_agg <- .nmf_sum_by_2(
      yr[is_tot],
      pol[is_tot],
      matrix(nt[is_tot], ncol = 1L)
    )
    lsum <- numeric(length(tot_agg$k1))
    if (any(is_leaf)) {
      leaf_agg <- .nmf_sum_by_2(
        yr[is_leaf],
        pol[is_leaf],
        matrix(nt[is_leaf], ncol = 1L)
      )
      m <- .nmf_match_2(tot_agg$k1, tot_agg$k2, leaf_agg$k1, leaf_agg$k2)
      hit <- !is.na(m)
      lsum[hit] <- leaf_agg$sums[m[hit], 1L]
    }
    asum <- tot_agg$sums[, 1L]
    diffs <- abs(lsum - asum)
    bad <- diffs > 1e-6 * pmax(asum, 1)
    if (any(bad)) {
      n_bad <- sum(bad)
      cli::cli_abort(
        c(
          "FAOSTAT per-species pasture manure N does not add up to
           {.val All Animals} in {n_bad} country-year{?s}.",
          i = "Largest gap: {signif(max(diffs[bad]), 6)} t N. The pin may
               have gained an aggregate item or lost a species."
        ),
        class = "whep_manure_faostat_leaves"
      )
    }
  }
  rows[is_leaf, , drop = FALSE]
}

.nmf_mapping_cache <- new.env(parent = emptyenv())

# FAOSTAT live-animal item code -> species group and spatial proxy, the table
# build_gridded_livestock()'s production callers pass (run_spatialize(), the
# local feed-intake grain). `data$livestock_spatial$species_proxy` overrides
# only the proxy of each group.
.ni_livestock_mapping <- function(data) {
  path <- system.file("extdata", "livestock_mapping.csv", package = "whep")
  if (
    !identical(.nmf_mapping_cache$path, path) ||
      is.null(.nmf_mapping_cache$base)
  ) {
    raw <- readr::read_csv(path, show_col_types = FALSE)
    .nmf_mapping_cache$path <- path
    .nmf_mapping_cache$base <- tibble::new_tibble(
      list(
        item_code = as.integer(raw$item_code),
        species_group = as.character(raw$species_group),
        spatial_proxy = as.character(raw$spatial_proxy)
      ),
      nrow = nrow(raw)
    )
  }
  mapping <- .nmf_mapping_cache$base
  proxy <- data$livestock_spatial$species_proxy
  if (is.null(proxy)) {
    return(mapping)
  }
  p_sg <- as.character(proxy$species_group)
  p_sp <- as.character(proxy$spatial_proxy)
  keep_u <- !duplicated(paste(p_sg, p_sp, sep = "\r"))
  p_sg <- p_sg[keep_u]
  p_sp <- p_sp[keep_u]
  if (anyDuplicated(p_sg) > 0L) {
    dup_sg <- unique(p_sg[duplicated(p_sg)])
    cli::cli_abort(
      c(
        "Conflicting {.field spatial_proxy} assignments in
         {.field data$livestock_spatial$species_proxy} for species
         group{?s} {.val {dup_sg}}.",
        i = "Each {.field species_group} must map to a single
             {.field spatial_proxy}."
      ),
      class = "whep_manure_faostat_proxy"
    )
  }
  tibble::new_tibble(
    list(
      item_code = mapping$item_code,
      species_group = mapping$species_group,
      spatial_proxy = p_sp[match(mapping$species_group, p_sg)]
    ),
    nrow = nrow(mapping)
  )
}

# Map each leaf item to its species group. An item the mapping does not name
# is excluded with a warning that carries its tonnage, never dropped silently;
# a group with no spatial proxy aborts, because build_gridded_livestock() would
# otherwise place it on pasture by its own silent fallback.
.ni_pasture_species_groups <- function(species, mapping) {
  if (nrow(species) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        species_group = character(),
        pasture_n_t = numeric()
      ),
      species
    ))
  }
  if (anyDuplicated(mapping$item_code) > 0L) {
    dedup_k <- paste(
      mapping$item_code,
      mapping$species_group,
      mapping$spatial_proxy,
      sep = "\r"
    )
    mapping <- mapping[!duplicated(dedup_k), , drop = FALSE]
    if (anyDuplicated(mapping$item_code) > 0L) {
      dup_ic <- unique(mapping$item_code[duplicated(mapping$item_code)])
      cli::cli_abort(
        c(
          "Conflicting livestock mapping entries for item
           code{?s} {.val {dup_ic}}.",
          i = "Each {.field item_code} must map to a single
               {.field species_group} and {.field spatial_proxy}."
        ),
        class = "whep_manure_faostat_proxy"
      )
    }
  }
  idx <- match(species$item_code, mapping$item_code)
  sg <- mapping$species_group[idx]
  sp <- mapping$spatial_proxy[idx]
  unmapped_m <- is.na(sg)
  if (any(unmapped_m)) {
    .ni_warn_unmapped_species(species[unmapped_m, , drop = FALSE])
  }
  ok <- !unmapped_m
  if (!any(ok)) {
    return(whep_carry_access(
      tibble::tibble(
        year = integer(),
        polity_code = character(),
        species_group = character(),
        pasture_n_t = numeric()
      ),
      species
    ))
  }
  sg_ok <- sg[ok]
  sp_ok <- sp[ok]
  no_proxy <- unique(sg_ok[is.na(sp_ok)])
  if (length(no_proxy) > 0L) {
    cli::cli_abort(c(
      "No spatial proxy for species group{?s} {.val {no_proxy}}.",
      i = "Every group needs a {.field spatial_proxy} in
           {.file livestock_mapping.csv} or
           {.field data$livestock_spatial$species_proxy}."
    ))
  }
  agg <- .nmf_sum_by_3(
    species$year[ok],
    species$polity_code[ok],
    sg_ok,
    species$n_t[ok]
  )
  whep_carry_access(
    tibble::new_tibble(
      list(
        year = agg$k1,
        polity_code = agg$k2,
        species_group = agg$k3,
        pasture_n_t = agg$sum
      ),
      nrow = length(agg$sum)
    ),
    species
  )
}

.ni_warn_unmapped_species <- function(unmapped) {
  if (nrow(unmapped) == 0L) {
    return(invisible(NULL))
  }
  agg <- .nmf_sum_by_2(
    unmapped$item_code,
    unmapped$item,
    matrix(unmapped$n_t, ncol = 1L)
  )
  labels <- paste0(
    agg$k2,
    " (",
    agg$k1,
    "): ",
    signif(agg$sums[, 1L], 6),
    " t N"
  )
  cli::cli_warn(
    c(
      "Excluding FAOSTAT pasture manure N of {length(labels)} item{?s} that
       {.file livestock_mapping.csv} maps to no species group.",
      i = "{.val {labels}}.",
      i = "Add the item to the mapping to spread it."
    ),
    class = "whep_manure_faostat_unmapped"
  )
}

# The species groups are summed away here, so their CPP part (the IPCC 2019
# EF3PRP,CPP animals, R/excreta_species_mix.R) is summed alongside and kept as
# the row's share.
.ni_pasture_polity <- function(species) {
  entered <- .nb_enter_polity(species)
  cpp_df <- .ni_faostat_cpp_n(entered$data, "pasture_n_t")
  agg <- .nmf_sum_by_2(
    cpp_df$year,
    cpp_df$polity_code,
    cbind(cpp_df$pasture_n_t, cpp_df$cpp_n_t)
  )
  n_out <- length(agg$k1)
  out <- tibble::new_tibble(
    list(
      lon = rep(NA_real_, n_out),
      lat = rep(NA_real_, n_out),
      polity_code = agg$k2,
      year = agg$k1,
      n_input_t = agg$sums[, 1L],
      cpp_n_t = agg$sums[, 2L]
    ),
    nrow = n_out
  ) |>
    .ni_faostat_species_mix() |>
    .nb_exit_polity(entered)
  whep_carry_access(out, species)
}

# build_gridded_livestock() over the balance's own cell partition
# (`cell_polity`), running natively on `(polity_code, year)`.
.ni_pasture_grid <- function(species, data, mapping = NULL) {
  spatial <- data$livestock_spatial
  if (is.null(mapping)) {
    mapping <- .ni_livestock_mapping(data)
  }
  u_sg <- unique(species$species_group)
  m_u <- !duplicated(paste(
    mapping$species_group,
    mapping$spatial_proxy,
    sep = "\r"
  ))
  m_sg <- mapping$species_group[m_u]
  m_sp <- mapping$spatial_proxy[m_u]
  proxy <- tibble::new_tibble(
    list(species_group = u_sg, spatial_proxy = m_sp[match(u_sg, m_sg)]),
    nrow = length(u_sg)
  )
  grid_pol <- .ni_faostat_grid_polity(data$cell_polity, unique(species$year))
  supported_species <- .ni_pasture_grid_supported(species, grid_pol)
  gridded <- if (nrow(supported_species) == 0L) {
    tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      polity_code = character(),
      year = integer(),
      species_group = character(),
      pasture_n_t = numeric()
    )
  } else {
    build_gridded_livestock(
      livestock_data = supported_species,
      gridded_pasture = spatial$gridded_pasture,
      gridded_cropland = spatial$gridded_cropland,
      country_grid = grid_pol,
      species_proxy = proxy,
      manure_pattern = spatial$manure_pattern,
      area_key = "grid"
    )
  }
  .ni_warn_pasture_unplaced(species, gridded)
  # Each cell's species groups are summed away here, so their CPP part is
  # summed alongside, as in .ni_pasture_polity().
  if (nrow(gridded) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        lon = numeric(),
        lat = numeric(),
        polity_code = character(),
        year = integer(),
        n_input_t = numeric(),
        excreta_cpp_share = numeric()
      ),
      species,
      gridded,
      spatial$gridded_pasture,
      spatial$gridded_cropland,
      spatial$manure_pattern,
      data$cell_polity
    ))
  }
  cpp_g <- .ni_faostat_cpp_n(gridded, "pasture_n_t")
  dt <- data.table::data.table(
    lon = cpp_g$lon,
    lat = cpp_g$lat,
    polity_code = cpp_g$polity_code,
    year = cpp_g$year,
    n_input_t = as.double(cpp_g$pasture_n_t),
    cpp_n_t = as.double(cpp_g$cpp_n_t)
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "polity_code", "year"),
    .SDcols = c("n_input_t", "cpp_n_t")
  ]
  out <- tibble::new_tibble(
    list(
      lon = agg[["lon"]],
      lat = agg[["lat"]],
      polity_code = agg[["polity_code"]],
      year = agg[["year"]],
      n_input_t = agg[["n_input_t"]],
      cpp_n_t = agg[["cpp_n_t"]]
    ),
    nrow = nrow(agg)
  ) |>
    .ni_faostat_species_mix()
  whep_carry_access(
    out,
    species,
    gridded,
    spatial$gridded_pasture,
    spatial$gridded_cropland,
    spatial$manure_pattern,
    data$cell_polity
  )
}

.ni_faostat_grid_polity <- function(cell_polity, years) {
  if (rlang::has_name(cell_polity, "polity_code")) {
    return(.nb_enter_polity(cell_polity, legacy = FALSE)$data)
  }
  with_yr <- if (rlang::has_name(cell_polity, "year")) {
    cell_polity
  } else {
    tidyr::crossing(cell_polity, year = as.integer(years))
  }
  out <- .nb_enter_polity(with_yr, legacy = FALSE)$data
  pol <- out[["polity_code"]]
  keep <- !is.na(pol) & !startsWith(pol, ".whep_unmapped_area_")
  out[keep, , drop = FALSE]
}

.ni_pasture_grid_supported <- function(species, grid_pol) {
  if (nrow(species) == 0L || nrow(grid_pol) == 0L) {
    return(species[0L, , drop = FALSE])
  }
  if (rlang::has_name(grid_pol, "year")) {
    m <- .nmf_match_2(
      species[["year"]],
      species[["polity_code"]],
      grid_pol[["year"]],
      grid_pol[["polity_code"]]
    )
    return(species[!is.na(m), , drop = FALSE])
  }
  species[
    species[["polity_code"]] %in% unique(grid_pol[["polity_code"]]),
    ,
    drop = FALSE
  ]
}

# build_gridded_livestock() warns about countries it could not place but counts
# heads, not nitrogen; this says how much pasture N that cost.
.ni_warn_pasture_unplaced <- function(species, gridded) {
  if (nrow(species) == 0L) {
    return(invisible(NULL))
  }
  sp_val <- ifelse(is.na(species$pasture_n_t), 0, species$pasture_n_t)
  national <- sum(sp_val)
  sp_agg <- .nmf_sum_by_3(
    species$year,
    species$polity_code,
    species$species_group,
    sp_val
  )
  sp_k <- paste(sp_agg$k1, sp_agg$k2, sp_agg$k3, sep = "\r")
  placed_k <- numeric(length(sp_k))
  in_placed <- rep(FALSE, length(sp_k))
  if (nrow(gridded) > 0L) {
    gr_val <- ifelse(is.na(gridded$pasture_n_t), 0, gridded$pasture_n_t)
    gr_agg <- .nmf_sum_by_3(
      gridded$year,
      gridded$polity_code,
      gridded$species_group,
      gr_val
    )
    gr_k <- paste(gr_agg$k1, gr_agg$k2, gr_agg$k3, sep = "\r")
    m <- match(sp_k, gr_k)
    in_placed <- !is.na(m)
    placed_k[in_placed] <- gr_agg$sum[m[in_placed]]
  }
  shortfall <- sp_agg$sum - placed_k
  lost_mask <- (!in_placed & sp_agg$sum != 0) |
    (in_placed & shortfall > 1e-9 * pmax(sp_agg$sum, 1))
  if (!any(lost_mask)) {
    return(invisible(NULL))
  }
  unplaced_mass <- sum(shortfall[lost_mask])
  codes <- sort(unique(sp_agg$k2[lost_mask]))
  cli::cli_warn(
    c(
      "{signif(unplaced_mass, 6)} t of {signif(national, 6)} t FAOSTAT
       pasture manure N found no proxy cell and is not in the balance.",
      i = "{cli::qty(length(codes))}Unplaced {.field polity_code}{?s}:
           {.val {codes}}."
    ),
    class = "whep_manure_faostat_unplaced"
  )
}

# Boundary-1 mapper for raw FAOSTAT `"Area Code"` tables (#1674), with reverse
# derivation via `whep::polity_area_crosswalk` when `manure` uses `polity_code`.
.ni_faostat_raw_polity_map <- function(manure) {
  yr_col <- if (rlang::has_name(manure, "Year")) {
    "Year"
  } else if (rlang::has_name(manure, "year")) {
    "year"
  } else {
    return(NULL)
  }
  yr_v <- as.integer(manure[[yr_col]])
  area_col <- if (rlang::has_name(manure, "Area Code")) {
    "Area Code"
  } else if (rlang::has_name(manure, "area_code")) {
    "area_code"
  } else {
    NULL
  }
  if (!is.null(area_col)) {
    ar_v <- as.integer(manure[[area_col]])
    u_yr <- unique(yr_v)
    u_ar <- unique(ar_v)
    if (
      as.double(length(u_yr)) * as.double(length(u_ar)) <= .Machine$integer.max
    ) {
      pk <- (match(yr_v, u_yr) - 1L) * length(u_ar) + match(ar_v, u_ar)
      u_pos <- which(!duplicated(pk))
      raw <- tibble::new_tibble(
        list(year = yr_v[u_pos], area_code = ar_v[u_pos]),
        nrow = length(u_pos)
      )
    } else {
      raw <- tibble::as_tibble(unique(data.table::data.table(
        year = yr_v,
        area_code = ar_v
      )))
    }
    return(.nb_enter_polity(raw, legacy = TRUE)$map)
  }
  if (!rlang::has_name(manure, "polity_code")) {
    return(NULL)
  }
  pol_v <- as.character(manure[["polity_code"]])
  ok <- !is.na(yr_v) & !is.na(pol_v)
  if (!any(ok)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      area_code = integer()
    ))
  }
  pairs <- dplyr::distinct(tibble::new_tibble(
    list(year = yr_v[ok], polity_code = pol_v[ok]),
    nrow = sum(ok)
  ))
  cw <- whep::polity_area_crosswalk
  cw_ok <- !is.na(cw[["polity_code"]]) & !is.na(cw[["area_code"]])
  cw_pol <- as.character(cw[["polity_code"]][cw_ok])
  cw_ar <- as.integer(cw[["area_code"]][cw_ok])
  pairs[["area_code"]] <- cw_ar[match(pairs[["polity_code"]], cw_pol)]
  pairs[!is.na(pairs[["area_code"]]), , drop = FALSE]
}

.ni_faostat_exit_map <- function(data, out) {
  maps <- list(.ni_faostat_raw_polity_map(data[["manure"]]))
  for (slot in c("primary_prod", "cell_polity")) {
    tbl <- data[[slot]]
    if (
      is.data.frame(tbl) &&
        rlang::has_name(tbl, "area_code") &&
        rlang::has_name(tbl, "year")
    ) {
      maps[[length(maps) + 1L]] <- .nb_enter_polity(tbl, legacy = TRUE)$map
    }
  }
  map <- do.call(.nb_merge_polity_maps, maps)
  if (is.null(map)) {
    map <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      area_code = integer()
    )
  }
  if (nrow(out) > 0L) {
    pol_out <- out[["polity_code"]]
    idx <- match(
      paste(out[["year"]], pol_out, sep = "\r"),
      paste(map[["year"]], map[["polity_code"]], sep = "\r")
    )
    unmapped <- unique(pol_out[
      !is.na(pol_out) & (is.na(idx) | is.na(map[["area_code"]][idx]))
    ])
    if (length(unmapped) > 0L) {
      cli::cli_abort(
        c(
          "Cannot convert FAOSTAT manure output to legacy {.field area_code}:
           no reverse map for {.field polity_code}{?s} {.val {unmapped}}.",
          i = "Supply {.field Area Code} in {.field data$manure} or use
               native {.field polity_code} output."
        ),
        class = "whep_manure_faostat_geo_map"
      )
    }
  }
  map
}

# The surfaces .ni_pasture_grid() spreads over, read from the same pins
# build_gridded_livestock()'s production callers read (run_spatialize()'s
# .load_livestock_inputs()), scoped to `years`. The manure-intensity pattern is
# required here, where production treats it as optional, so the weights cannot
# change silently with a failed read.
.ni_read_livestock_spatial <- function(years) {
  aliases <- .spatial_input_aliases()
  list(
    gridded_pasture = .read_spatial_input(
      NULL,
      "gridded_pasture.parquet",
      aliases[["gridded_pasture"]]
    ) |>
      dplyr::filter(.data$year %in% years),
    gridded_cropland = .read_spatial_input(
      NULL,
      "gridded_cropland.parquet",
      aliases[["gridded_cropland"]]
    ) |>
      dplyr::filter(.data$year %in% years),
    manure_pattern = .read_spatial_input(
      NULL,
      "manure_pattern.parquet",
      aliases[["manure_pattern"]]
    )
  )
}

# ---- Applied manure with nowhere to go --------------------------------------

# FAOSTAT applied manure of polity-years with no crop share or no cropland cell,
# which spatialize_country_n_to_crops() refuses to spread (it aborts rather
# than lose nitrogen). The same gap, and the same answer, as the synthetic
# fertiliser's .n_drop_uncelled_fertilizer(): "drop" removes the raw FAOSTAT
# applied rows of those polities and RETURNS what it removed, per year and
# polity_code with its share of that year's global applied manure N; "abort"
# refuses. Measured on the pin: 2010, 23 polities and 0.52% of global applied
# manure N (0.126 Mt of it the Sudan bucket 206); 1990, 30 polities and 25.2%
# (5.84 Mt of it the USSR, 228), because the cell-polity map is year-invariant
# (whep#458). Only the applied element is touched; pasture manure is spread by
# build_gridded_livestock(), which reports what it cannot place.
.n_drop_uncelled_manure <- function(
  manure,
  supported,
  action = c("drop", "abort")
) {
  action <- rlang::arg_match(action)
  element <- "Manure applied to soils (N content)"
  sup <- .nb_enter_polity(supported)
  applied <- .manure_applied_n_polity(manure)
  if (nrow(applied) == 0L) {
    removed_pol <- tibble::tibble(
      year = integer(),
      polity_code = character(),
      manure_applied_n_t = numeric(),
      global_applied_n_t = numeric(),
      share_of_global = numeric(),
      method_unsupported_manure = character()
    )
  } else {
    yr_a <- applied[["year"]]
    pol_a <- applied[["polity_code"]]
    val_a <- applied[["manure_applied_n_t"]]
    u_yr <- unique(yr_a)
    y_i <- match(yr_a, u_yr)
    glob_by_yr <- as.numeric(rowsum(val_a, y_i, reorder = FALSE))
    glob_a <- glob_by_yr[y_i]

    pos <- !is.na(val_a) & val_a > 0
    sup_m <- .nmf_match_2(
      yr_a[pos],
      pol_a[pos],
      sup$data[["year"]],
      sup$data[["polity_code"]]
    )
    rem_idx <- which(pos)[is.na(sup_m)]
    if (length(rem_idx) == 0L) {
      removed_pol <- tibble::tibble(
        year = integer(),
        polity_code = character(),
        manure_applied_n_t = numeric(),
        global_applied_n_t = numeric(),
        share_of_global = numeric(),
        method_unsupported_manure = character()
      )
    } else {
      r_yr <- yr_a[rem_idx]
      r_pol <- pol_a[rem_idx]
      r_val <- val_a[rem_idx]
      r_glob <- glob_a[rem_idx]
      ord <- order(r_yr, -r_val)
      removed_pol <- tibble::new_tibble(
        list(
          year = r_yr[ord],
          polity_code = r_pol[ord],
          manure_applied_n_t = r_val[ord],
          global_applied_n_t = r_glob[ord],
          share_of_global = r_val[ord] / r_glob[ord],
          method_unsupported_manure = rep(action, length(ord))
        ),
        nrow = length(ord)
      )
    }
  }
  removed_pol <- whep_carry_access(removed_pol, manure, supported)
  removed_out <- if (sup$legacy) {
    raw_map <- if (rlang::has_name(manure, "Area Code")) {
      .ni_faostat_raw_polity_map(manure)
    } else {
      NULL
    }
    .nb_exit_polity(
      removed_pol,
      list(legacy = TRUE, map = .nb_merge_polity_maps(sup$map, raw_map))
    )
  } else {
    removed_pol
  }
  if (nrow(removed_pol) == 0L) {
    return(list(manure = manure, removed = removed_out))
  }
  if (action == "abort") {
    cli::cli_abort(
      c(
        "{nrow(removed_pol)} polity-year{?s} report FAOSTAT applied manure N
         but ha{?s/ve} no crop share or cropland cell to spread it on.",
        i = "{signif(sum(removed_pol$manure_applied_n_t), 4)} t N; polities:
             {unique(removed_pol$polity_code)}.",
        i = "Choose {.val drop} to remove it and record the removal."
      ),
      class = "whep_uncelled_manure"
    )
  }
  keep <- .ni_drop_manure_rows(
    manure,
    element,
    removed_pol[["year"]],
    removed_pol[["polity_code"]]
  )
  list(manure = keep, removed = removed_out)
}

.ni_drop_manure_rows <- function(manure, element, drop_yr, drop_pol) {
  if (nrow(manure) == 0L || length(drop_yr) == 0L) {
    return(manure)
  }
  yr_col <- if (rlang::has_name(manure, "Year")) "Year" else "year"
  app_idx <- if (rlang::has_name(manure, "Element")) {
    el <- manure[["Element"]]
    which(!is.na(el) & el == element)
  } else {
    seq_len(nrow(manure))
  }
  if (length(app_idx) == 0L) {
    return(manure)
  }
  yr_a <- as.integer(manure[[yr_col]][app_idx])
  if (
    rlang::has_name(manure, "polity_code") &&
      !rlang::has_name(manure, "Area Code")
  ) {
    pol_a <- as.character(manure[["polity_code"]][app_idx])
  } else {
    ar_a <- as.integer(manure[["Area Code"]][app_idx])
    u_yr <- unique(yr_a)
    u_ar <- unique(ar_a)
    if (
      as.double(length(u_yr)) * as.double(length(u_ar)) <= .Machine$integer.max
    ) {
      pk <- (match(yr_a, u_yr) - 1L) * length(u_ar) + match(ar_a, u_ar)
      u_pos <- which(!duplicated(pk))
      resolved <- tibble::new_tibble(
        list(year = yr_a[u_pos], .raw_area = ar_a[u_pos]),
        nrow = length(u_pos)
      ) |>
        add_polity_code(code_column = ".raw_area", year_column = "year")
      pol_a <- as.character(resolved[["polity_code"]])[match(pk, pk[u_pos])]
    } else {
      pairs_dt <- unique(data.table::data.table(year = yr_a, .raw_area = ar_a))
      resolved <- add_polity_code(
        tibble::as_tibble(pairs_dt),
        code_column = ".raw_area",
        year_column = "year"
      )
      pol_a <- as.character(resolved[["polity_code"]])[.nmf_match_2(
        yr_a,
        ar_a,
        resolved[["year"]],
        resolved[[".raw_area"]]
      )]
    }
  }
  m <- .nmf_match_2(yr_a, pol_a, drop_yr, drop_pol)
  hit <- !is.na(m)
  if (!any(hit)) {
    return(manure)
  }
  keep_mask <- rep(TRUE, nrow(manure))
  keep_mask[app_idx[hit]] <- FALSE
  manure[keep_mask, , drop = FALSE]
}
