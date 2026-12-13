.normalise_feed_cbs <- function(cbs) {
  cbs <- tibble::as_tibble(cbs)
  nms <- names(cbs)
  low <- tolower(nms)
  if (!identical(nms, low)) {
    names(cbs) <- low
  }
  cbs <- .feed_ensure_polity(cbs)
  if (
    !rlang::has_name(cbs, "item_cbs_code") &&
      rlang::has_name(cbs, "item_code")
  ) {
    cbs <- dplyr::rename(cbs, item_cbs_code = "item_code")
  }
  if (
    !rlang::has_name(cbs, "feed") &&
      all(rlang::has_name(cbs, c("element", "value")))
  ) {
    el_raw <- cbs$element
    u_el <- unique(el_raw)
    u_clean <- stringr::str_replace_all(
      stringr::str_replace_all(
        stringr::str_to_lower(u_el),
        "[^a-z0-9]+",
        "_"
      ),
      "_$",
      ""
    )
    is_feed <- which(u_clean[match(el_raw, u_el)] == "feed")
    if (length(is_feed) == 0L) {
      return(tibble::tibble(
        year = cbs$year[0L],
        polity_code = character(),
        item_cbs_code = cbs$item_cbs_code[0L],
        feed = numeric()
      ))
    }
    dt <- data.table::data.table(
      year = cbs$year[is_feed],
      polity_code = as.character(cbs$polity_code[is_feed]),
      item_cbs_code = cbs$item_cbs_code[is_feed],
      .fi_x = as.numeric(cbs$value[is_feed])
    )
    agg <- dt[,
      .(feed = sum(.fi_x, na.rm = TRUE)),
      by = c("year", "polity_code", "item_cbs_code")
    ]
    return(tibble::as_tibble(as.list(agg)))
  }

  .abort_if_feed_not_tonnes(cbs)
  req <- c("year", "polity_code", "item_cbs_code", "feed")
  if (!all(rlang::has_name(cbs, req))) {
    out <- dplyr::select(cbs, dplyr::all_of(req))
    out$polity_code <- as.character(out$polity_code)
    return(out)
  }
  tibble::new_tibble(
    list(
      year = cbs$year,
      polity_code = as.character(cbs$polity_code),
      item_cbs_code = cbs$item_cbs_code,
      feed = cbs$feed
    ),
    nrow = nrow(cbs)
  )
}

# The wide CBS mixes tonnes with head counts (get_livestock_cbs()), and the
# feed column is summed over items downstream in dry-matter tonnes. A head row
# carrying feed would be added to tonnes (whep#865, whep#962 shape), and the
# `unit` column is dropped by the select above, so refuse here. Rows with a
# missing unit are tolerated (tonnes by construction, see
# `.abort_if_units_mixed()`); a frame with no `unit` column is the raw long
# CBS pin, which is mass-only.
.abort_if_feed_not_tonnes <- function(cbs) {
  if (!rlang::has_name(cbs, "unit")) {
    return(invisible(cbs))
  }
  unit_v <- cbs$unit
  feed_v <- cbs$feed
  bad_idx <- which(
    !is.na(unit_v) &
      unit_v != "tonnes" &
      !is.na(feed_v) &
      feed_v != 0
  )
  if (length(bad_idx) > 0L) {
    bad_units <- unique(unit_v[bad_idx])
    cli::cli_abort(
      c(
        "{length(bad_idx)} commodity-balance row{?s} not in tonnes carr{?ies/y} feed.",
        "i" = "Feed in other units ({.val {bad_units}}) cannot be \
               added to tonnes."
      ),
      class = "whep_feed_cbs_units"
    )
  }
  invisible(cbs)
}

.normalise_feed_primary <- function(primary_prod) {
  primary_prod <- tibble::as_tibble(primary_prod)
  nms <- names(primary_prod)
  low <- tolower(nms)
  if (!identical(nms, low)) {
    names(primary_prod) <- low
  }
  primary_prod <- .feed_ensure_polity(primary_prod)
  if (
    !rlang::has_name(primary_prod, "item_prod_code") &&
      rlang::has_name(primary_prod, "item_code")
  ) {
    primary_prod <- dplyr::rename(
      primary_prod,
      item_prod_code = "item_code"
    )
  }
  if (
    !rlang::has_name(primary_prod, "item_cbs_code") &&
      rlang::has_name(primary_prod, "item_code_cbs")
  ) {
    primary_prod <- dplyr::rename(
      primary_prod,
      item_cbs_code = "item_code_cbs"
    )
  }
  req <- c("year", "polity_code", "item_prod_code", "unit", "value")
  if (!all(rlang::has_name(primary_prod, req))) {
    out <- primary_prod |>
      dplyr::select(
        "year",
        "polity_code",
        "item_prod_code",
        dplyr::any_of("item_cbs_code"),
        dplyr::any_of("live_anim_code"),
        "unit",
        "value"
      ) |>
      dplyr::mutate(
        year = as.integer(.data$year),
        polity_code = as.character(.data$polity_code)
      )
    return(out)
  }
  cols <- list(
    year = as.integer(primary_prod$year),
    polity_code = as.character(primary_prod$polity_code),
    item_prod_code = primary_prod$item_prod_code
  )
  if (rlang::has_name(primary_prod, "item_cbs_code")) {
    cols$item_cbs_code <- primary_prod$item_cbs_code
  }
  if (rlang::has_name(primary_prod, "live_anim_code")) {
    cols$live_anim_code <- primary_prod$live_anim_code
  }
  cols$unit <- primary_prod$unit
  cols$value <- primary_prod$value
  tibble::new_tibble(cols, nrow = nrow(primary_prod))
}

.feed_ensure_polity <- function(df) {
  if (!is.data.frame(df)) {
    return(df)
  }
  if (rlang::has_name(df, "polity_code") && !rlang::has_name(df, "area_code")) {
    x <- df$polity_code
    .validate_polity_key_vec(
      if (is.character(x)) unique(x) else x,
      "polity_code"
    )
    return(df)
  }
  out <- .ensure_polity_key(df)
  if (rlang::has_name(out, "area_code")) {
    out$area_code <- NULL
  }
  out$polity_code <- as.character(out$polity_code)
  out
}

.build_bouwman_fcr <- function(conv_bouwman, years) {
  years <- sort(unique(as.integer(years)))
  if (length(years) == 0) {
    return(.empty_bouwman_fcr())
  }

  conv <- tibble::as_tibble(conv_bouwman) |>
    dplyr::rename(feed_type = dplyr::any_of("feedtype")) |>
    dplyr::rename(region_bouwman = dplyr::any_of("region")) |>
    dplyr::mutate(year = as.integer(.data$year))
  all_years <- seq(
    min(c(years, 1950L, conv$year), na.rm = TRUE),
    max(c(years, conv$year), na.rm = TRUE)
  )

  conv |>
    dplyr::mutate(
      conversion_tot = sum(.data$conversion, na.rm = TRUE),
      dm_share = .data$conversion / .data$conversion_tot,
      .by = c("item_bouwman", "year", "region_bouwman")
    ) |>
    (\(df) {
      df |>
        dplyr::left_join(
          df |>
            dplyr::filter(
              .data$item_bouwman %in%
                c("Dairy cattle", "Beef cattle", "Sheep and goats")
            ) |>
            dplyr::summarise(
              dm_share_scav_grazers = mean(.data$dm_share, na.rm = TRUE),
              .by = c("year", "region_bouwman", "feed_type")
            ) |>
            dplyr::filter(.data$feed_type == "scavenging") |>
            dplyr::select(-"feed_type"),
          by = c("year", "region_bouwman")
        )
    })() |>
    (\(df) {
      df |>
        dplyr::left_join(
          df |>
            dplyr::filter(.data$feed_type == "scavenging") |>
            dplyr::rename(dm_share_scav = "dm_share") |>
            dplyr::select(
              year,
              region_bouwman,
              item_bouwman,
              dm_share_scav
            ),
          by = c("year", "region_bouwman", "item_bouwman")
        )
    })() |>
    dplyr::mutate(dm_share_scav = tidyr::replace_na(.data$dm_share_scav, 0)) |>
    (\(df) {
      dplyr::bind_rows(
        df,
        df |>
          dplyr::filter(
            .data$item_bouwman %in% c("Pigs", "Poultry"),
            .data$feed_type == "crops"
          ) |>
          dplyr::mutate(feed_type = "scavenging")
      )
    })() |>
    (\(df) {
      dplyr::bind_rows(
        df,
        df |>
          dplyr::filter(.data$year == 1970L) |>
          dplyr::mutate(
            year = 1950L,
            dm_share_scav_grazers = dplyr::if_else(
              .data$dm_share_scav_grazers < 0.1,
              0.1,
              .data$dm_share_scav_grazers
            )
          )
      )
    })() |>
    dplyr::mutate(
      fcr = dplyr::case_when(
        .data$dm_share_scav != 0 ~ .data$conversion,
        .data$feed_type == "scavenging" ~
          .data$conversion_tot * .data$dm_share_scav_grazers,
        TRUE ~ .data$conversion * (1 - .data$dm_share_scav_grazers)
      )
    ) |>
    dplyr::right_join(tibble::tibble(year = all_years), by = "year") |>
    tidyr::complete(
      year,
      tidyr::nesting(feed_type, region_bouwman, item_bouwman)
    ) |>
    dplyr::arrange(
      .data$year,
      .data$feed_type,
      .data$region_bouwman,
      .data$item_bouwman
    ) |>
    fill_linear(
      fcr,
      time_col = year,
      .by = c("feed_type", "region_bouwman", "item_bouwman")
    ) |>
    dplyr::filter(.data$year %in% years) |>
    dplyr::select(year, region_bouwman, item_bouwman, feed_type, fcr)
}

.build_feed_demand <- function(
  primary_prod,
  items_prod_full,
  animals_codes,
  conv_krausmann,
  regs_codes,
  fcr
) {
  primary_prod <- .feed_ensure_polity(primary_prod)
  demand_fcr <- .build_feed_demand_fcr(
    primary_prod,
    items_prod_full,
    animals_codes,
    regs_codes,
    fcr
  )
  demand_head <- .build_feed_demand_head(
    primary_prod,
    conv_krausmann,
    regs_codes,
    fcr
  )

  out <- dplyr::bind_rows(demand_fcr, demand_head)
  keep <- !is.na(out$polity_code) & !is.na(out$feed_type)
  if (all(keep)) {
    return(out)
  }
  out[keep, , drop = FALSE]
}

.empty_feed_demand_aft <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    live_anim = character(),
    live_anim_code = integer(),
    feed_type = character(),
    demand_aft = numeric()
  )
}

.build_feed_demand_fcr <- function(
  primary_prod,
  items_prod_full,
  animals_codes,
  regs_codes,
  fcr
) {
  primary_prod <- .feed_ensure_polity(primary_prod)
  prod_lookup <- .feed_prod_lookup(items_prod_full)
  liv_idx <- which(
    prod_lookup$group == "Livestock products" &
      !is.na(prod_lookup$live_anim_code)
  )
  if (length(liv_idx) == 0L || nrow(primary_prod) == 0L || nrow(fcr) == 0L) {
    return(.empty_feed_demand_aft())
  }
  prod_lookup <- prod_lookup[liv_idx, , drop = FALSE]
  prod_lookup$item_bouwman <- .lookup_bouwman_feed_class(
    prod_lookup$live_anim,
    prod_lookup$live_anim_code,
    prod_lookup$item_prod_code,
    animals_codes
  )

  idx_t <- which(primary_prod$unit == "tonnes")
  if (length(idx_t) == 0L) {
    return(.empty_feed_demand_aft())
  }
  keep <- idx_t[!is.na(primary_prod$value[idx_t])]
  if (length(keep) == 0L) {
    return(.empty_feed_demand_aft())
  }
  ipc <- as.character(primary_prod$item_prod_code[keep])
  m <- data.table::chmatch(ipc, prod_lookup$item_prod_code)
  hit <- which(!is.na(m))
  if (length(hit) == 0L) {
    return(.empty_feed_demand_aft())
  }
  src_idx <- keep[hit]
  m_hit <- m[hit]
  dt <- data.table::data.table(
    year = as.integer(primary_prod$year[src_idx]),
    polity_code = as.character(primary_prod$polity_code[src_idx]),
    live_anim = as.character(prod_lookup$live_anim[m_hit]),
    live_anim_code = as.integer(prod_lookup$live_anim_code[m_hit]),
    item_bouwman = as.character(prod_lookup$item_bouwman[m_hit]),
    value = as.numeric(primary_prod$value[src_idx])
  )
  base_dt <- dt[,
    .(value = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "live_anim", "live_anim_code", "item_bouwman")
  ]
  with_reg <- .attach_polity_feed_region(
    tibble::as_tibble(as.list(base_dt)),
    regs_codes
  )
  if (nrow(with_reg) == 0L) {
    return(.empty_feed_demand_aft())
  }
  fcr_ok <- which(!is.na(fcr$fcr))
  if (length(fcr_ok) == 0L) {
    return(.empty_feed_demand_aft())
  }
  fcr_dt <- data.table::data.table(
    year = as.integer(fcr$year[fcr_ok]),
    region_bouwman = as.character(fcr$region_bouwman[fcr_ok]),
    item_bouwman = as.character(fcr$item_bouwman[fcr_ok]),
    feed_type = as.character(fcr$feed_type[fcr_ok]),
    fcr = as.numeric(fcr$fcr[fcr_ok])
  )
  wr_dt <- data.table::data.table(
    year = as.integer(with_reg$year),
    polity_code = as.character(with_reg$polity_code),
    live_anim = as.character(with_reg$live_anim),
    live_anim_code = as.integer(with_reg$live_anim_code),
    region_bouwman = as.character(with_reg$region_bouwman),
    item_bouwman = as.character(with_reg$item_bouwman),
    value = as.numeric(with_reg$value),
    .fi_tot = as.numeric(with_reg$region_weight)
  )
  joined <- fcr_dt[
    wr_dt,
    on = c("year", "region_bouwman", "item_bouwman"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(joined) == 0L) {
    return(.empty_feed_demand_aft())
  }
  joined[, .fi_x := value * fcr * .fi_tot]
  agg <- joined[,
    .(.fi_x = sum(.fi_x, na.rm = TRUE)),
    by = c("year", "polity_code", "live_anim", "live_anim_code", "feed_type")
  ]
  data.table::setnames(agg, ".fi_x", "demand_aft")
  tibble::as_tibble(as.list(agg))
}

.build_feed_demand_head <- function(
  primary_prod,
  conv_krausmann,
  regs_codes,
  fcr
) {
  primary_prod <- .feed_ensure_polity(primary_prod)
  if (nrow(primary_prod) == 0L) {
    return(.empty_feed_demand_aft())
  }
  idx_h <- which(primary_prod$unit == "heads")
  if (length(idx_h) == 0L) {
    return(.empty_feed_demand_aft())
  }
  keep <- idx_h[!is.na(primary_prod$value[idx_h])]
  if (length(keep) == 0L) {
    return(.empty_feed_demand_aft())
  }

  kraus <- tibble::as_tibble(conv_krausmann)
  k_code <- as.integer(kraus$item_cbs_code)
  k_anim <- as.character(kraus$species)
  k_cf <- as.numeric(kraus$conversion)
  lac <- as.integer(primary_prod$item_prod_code[keep])

  if (anyDuplicated(k_code) == 0L) {
    m <- match(lac, k_code)
    hit <- which(!is.na(m))
    if (length(hit) == 0L) {
      return(.empty_feed_demand_aft())
    }
    src_idx <- keep[hit]
    m_hit <- m[hit]
    base <- tibble::new_tibble(
      list(
        year = as.integer(primary_prod$year[src_idx]),
        polity_code = as.character(primary_prod$polity_code[src_idx]),
        live_anim_code = lac[hit],
        live_anim = k_anim[m_hit],
        value = as.numeric(primary_prod$value[src_idx]) * k_cf[m_hit]
      ),
      nrow = length(hit)
    )
  } else {
    base <- tibble::tibble(
      year = as.integer(primary_prod$year[keep]),
      polity_code = as.character(primary_prod$polity_code[keep]),
      live_anim_code = lac,
      value = as.numeric(primary_prod$value[keep])
    ) |>
      dplyr::inner_join(
        tibble::tibble(
          live_anim_code = k_code,
          live_anim = k_anim,
          .fi_x = k_cf
        ),
        by = "live_anim_code"
      )
    if (nrow(base) == 0L) {
      return(.empty_feed_demand_aft())
    }
    base$value <- base$value * base$.fi_x
    base$.fi_x <- NULL
  }

  grazers <- c("Dairy cattle", "Beef cattle", "Sheep and goats")
  fcr_g <- which(fcr$item_bouwman %in% grazers)
  dsg_dt <- if (length(fcr_g) == 0L) {
    data.table::data.table(
      year = integer(),
      region_bouwman = character(),
      feed_type = character(),
      dm_share = numeric()
    )
  } else {
    g_dt <- data.table::data.table(
      year = as.integer(fcr$year[fcr_g]),
      region_bouwman = as.character(fcr$region_bouwman[fcr_g]),
      item_bouwman = as.character(fcr$item_bouwman[fcr_g]),
      feed_type = as.character(fcr$feed_type[fcr_g]),
      fcr = as.numeric(fcr$fcr[fcr_g])
    )
    g_dt[,
      .fi_tot := sum(fcr, na.rm = TRUE),
      by = c("item_bouwman", "year", "region_bouwman")
    ]
    g_dt[, dm_share := fcr / .fi_tot]
    g_dt[,
      .(dm_share = mean(dm_share, na.rm = TRUE)),
      by = c("year", "region_bouwman", "feed_type")
    ]
  }

  with_reg <- .attach_polity_feed_region(base, regs_codes)
  wr_dt <- data.table::data.table(
    year = as.integer(with_reg$year),
    polity_code = as.character(with_reg$polity_code),
    live_anim = as.character(with_reg$live_anim),
    live_anim_code = as.integer(with_reg$live_anim_code),
    region_bouwman = as.character(with_reg$region_bouwman),
    value = as.numeric(with_reg$value),
    .fi_tot = as.numeric(with_reg$region_weight)
  )
  joined <- dsg_dt[
    wr_dt,
    on = c("year", "region_bouwman"),
    allow.cartesian = TRUE
  ]
  joined[, .fi_x := value * dm_share * .fi_tot]
  agg <- joined[,
    .(.fi_x = sum(.fi_x, na.rm = TRUE)),
    by = c("year", "polity_code", "live_anim", "live_anim_code", "feed_type")
  ]
  data.table::setnames(agg, ".fi_x", "demand_aft")
  tibble::as_tibble(as.list(agg))
}

.feed_items_lookup <- function(items_full) {
  tibble::as_tibble(items_full) |>
    dplyr::transmute(
      item_cbs = .data$item_cbs,
      item_cbs_code = as.integer(.data$item_cbs_code),
      feedtype_graniv = .data$feedtype_graniv,
      feedtype_grazers = .data$feedtype_grazers,
      Name_biomass = .data$Name_biomass
    ) |>
    dplyr::distinct(.data$item_cbs_code, .keep_all = TRUE)
}

.feed_prod_lookup <- function(items_prod_full) {
  tibble::as_tibble(items_prod_full) |>
    dplyr::transmute(
      item_prod_code = as.character(.data$item_prod_code),
      group = .data$group,
      live_anim = .data$live_anim,
      live_anim_code = as.integer(.data$live_anim_code)
    ) |>
    dplyr::filter(!is.na(.data$item_prod_code)) |>
    dplyr::distinct(.data$item_prod_code, .keep_all = TRUE)
}

.feed_biomass_lookup <- function(biomass_coefs) {
  tibble::as_tibble(biomass_coefs) |>
    dplyr::transmute(
      Name_biomass = .data$Name_biomass,
      product_kgdm_kgfm = .data$Product_kgDM_kgFM
    ) |>
    dplyr::distinct(.data$Name_biomass, .keep_all = TRUE)
}

# Bouwman feed region per polity, as a WEIGHTED lookup: one row per
# (polity_code, region_bouwman). Every polity resolved directly gets a single
# row at weight 1, so the join and every product downstream is unchanged for it.
#
# `fallback` fills only the buckets the lookup leaves empty (whep#467):
# - "member_mix": Rest of World (ROW-1850-2025) is split across its members'
#   own regions.
# - "none": the status quo, where such a bucket has no region and its feed
#   demand is dropped by `.warn_dropped_mix()` and the share joins.
.feed_region_lookup <- function(
  crosswalk = whep::polity_regions,
  fallback = c("member_mix", "none")
) {
  fallback <- rlang::arg_match(fallback)
  .polity_feed_region_lookup(tibble::as_tibble(crosswalk), fallback)
}

.polity_feed_region_lookup <- function(cw, fallback) {
  reg_col <- if (rlang::has_name(cw, "region_bouwman")) {
    "region_bouwman"
  } else {
    "region"
  }
  has_wt <- rlang::has_name(cw, "region_weight")
  has_area <- rlang::has_name(cw, "area_code")
  pol <- as.character(cw$polity_code)
  reg <- as.character(cw[[reg_col]])
  wt <- if (has_wt) as.numeric(cw$region_weight) else rep(1, nrow(cw))
  keep <- !is.na(pol) & !is.na(reg)
  if (!has_wt) {
    keep[keep] <- !duplicated(pol[keep])
  }
  cols <- list(
    polity_code = pol[keep],
    region_bouwman = reg[keep],
    region_weight = wt[keep]
  )
  if (has_area) {
    cols$area_code <- as.integer(cw$area_code[keep])
  }
  direct <- tibble::as_tibble(cols)
  if (fallback == "none" || "ROW-1850-2025" %in% direct$polity_code) {
    return(direct)
  }
  fb <- .feed_region_fallbacks_polity()
  if (has_area) {
    fb$area_code <- rep(999L, nrow(fb))
  }
  dplyr::bind_rows(direct, fb)
}

# The Rest-of-World bucket's Bouwman regions, weighted by the herd its members
# actually carry.
#
# Bucket 999 (ROW-1850-2025) folds 62 FAOSTAT reporting areas
# (`folded_reporting_areas()`), 58 of which have a Bouwman region of their own;
# the fold discards all 58 and leaves the bucket with none. Only 13 of the 62
# carry any livestock at all, so the bucket's mix is measurable rather than
# assumed: the weights below are the members' livestock units summed over
# 1850-2023, from a full `get_primary_production()` run with
# `options(whep.unfold_rest_of_world = TRUE)` (see `folded_reporting_areas()`),
# which promotes each member to its own polity. Livestock units are used rather
# than the feed demand itself because the IPCC Tier-2 demand model is
# region-dependent, which would make the weights circular; the two bases agree
# on the ranking and on the dominant region (Middle East 0.69 by livestock
# units, 0.82 by Tier-2 demand).
#
# Cross-checked against a source that touches neither the fold nor the unfold
# switch (which is itself unreliable for stocks, whep#589): raw FAOSTAT
# `Stocks` from the `faostat-production` pin converted with `liv_lu_coefs`
# gives the same 13 members and region shares within 0.019 of these (Middle
# East 0.688 there against 0.693 here).
#
# Regenerate with `inst/scripts/row_feed_region_weights.R` after a polities
# re-sync, since a re-sync can move members in or out of the bucket.
.feed_region_fallbacks_polity <- function() {
  .row_member_herds() |>
    dplyr::summarise(
      herd = sum(.data$livestock_units),
      .by = "region_bouwman"
    ) |>
    dplyr::transmute(
      polity_code = "ROW-1850-2025",
      region_bouwman = .data$region_bouwman,
      region_weight = .data$herd / sum(.data$herd)
    )
}

.row_member_herds <- function() {
  tibble::tribble(
    ~member_area_code, ~member_area_name,      ~region_bouwman,   ~livestock_units,
    212L,              "Syrian Arab Republic", "Middle East",     20797998,
    209L,              "Eswatini",             "Southern Africa",  5429610,
    154L,              "North Macedonia",      "Eastern Europe",   1380710,
    153L,              "New Caledonia",        "Oceania",          1329304,
    299L,              "Palestine",            "Middle East",       683313,
    182L,              "Reunion",              "Eastern Africa",    525447,
    87L,               "Guadeloupe",           "Central America",   352357,
    135L,              "Martinique",           "Central America",   230170,
    61L,               "Equatorial Guinea",    "Western Africa",    127212,
    64L,               "Faroe Islands",        "OECD Europe",        53551,
    47L,               "Cook Islands",         "Oceania",            48958,
    69L,               "French Guiana",        "South America",      42417,
    160L,              "Niue",                 "Oceania",             5668
  )
}

# Territories joined to a weighted region lookup keep their weight; a caller
# passing a plain (polity_code, region_bouwman) lookup gets weight 1, so
# fixtures and the "none" fallback behave identically.
.with_region_weight <- function(df) {
  if (rlang::has_name(df, "region_weight")) {
    return(df)
  }
  dplyr::mutate(df, region_weight = 1)
}

# Attach Bouwman `region_bouwman` and `region_weight` to a `polity_code`-keyed
# frame. Uses `regs_codes` natively when it carries `(polity_code,
# region_bouwman)`, else resolves via `whep::polity_regions$region` (using
# `chmatch()` to stay free of new year-free territorial joins) and expands
# `ROW-1850-2025` across `.feed_region_fallbacks_polity()` when `regs_codes`
# carries the Rest-of-World mix.
.attach_polity_feed_region <- function(df, regs_codes = NULL) {
  if (nrow(df) == 0L) {
    return(dplyr::mutate(
      df,
      region_bouwman = character(),
      region_weight = numeric()
    ))
  }
  if (
    !is.null(regs_codes) &&
      rlang::has_name(regs_codes, "polity_code") &&
      rlang::has_name(regs_codes, "region_bouwman")
  ) {
    return(.match_polity_feed_region(df, regs_codes))
  }
  codes <- as.character(df$polity_code)
  pr <- whep::polity_regions
  reg <- as.character(pr$region[data.table::chmatch(codes, pr$polity_code)])
  has_row_mix <- !is.null(regs_codes) &&
    rlang::has_name(regs_codes, "polity_code") &&
    any(
      as.character(regs_codes$polity_code) == "ROW-1850-2025",
      na.rm = TRUE
    )
  is_row <- is.na(reg) & codes == "ROW-1850-2025" & has_row_mix
  if (!any(is_row)) {
    out <- df
    out$region_bouwman <- reg
    out$region_weight <- rep(1, nrow(df))
    return(out)
  }
  fb <- .feed_region_fallbacks_polity()
  direct <- df[!is_row, , drop = FALSE]
  direct$region_bouwman <- reg[!is_row]
  direct$region_weight <- rep(1, nrow(direct))
  row_df <- df[is_row, , drop = FALSE]
  n_fb <- nrow(fb)
  expanded <- row_df[rep(seq_len(nrow(row_df)), each = n_fb), , drop = FALSE]
  expanded$region_bouwman <- rep(fb$region_bouwman, times = nrow(row_df))
  expanded$region_weight <- rep(fb$region_weight, times = nrow(row_df))
  dplyr::bind_rows(direct, expanded)
}

.match_polity_feed_region <- function(df, regs_codes) {
  regs <- .with_region_weight(tibble::as_tibble(regs_codes))
  codes <- as.character(df$polity_code)
  reg_pol <- as.character(regs$polity_code)
  reg_nm <- as.character(regs$region_bouwman)
  reg_wt <- as.numeric(regs$region_weight)
  dup_pols <- unique(reg_pol[duplicated(reg_pol)])
  if (length(dup_pols) == 0L) {
    idx <- data.table::chmatch(codes, reg_pol)
    out <- df
    out$region_bouwman <- reg_nm[idx]
    out$region_weight <- data.table::fcoalesce(reg_wt[idx], 1)
    return(out)
  }
  is_dup <- codes %in% dup_pols
  if (!any(is_dup)) {
    idx <- data.table::chmatch(codes, reg_pol)
    out <- df
    out$region_bouwman <- reg_nm[idx]
    out$region_weight <- data.table::fcoalesce(reg_wt[idx], 1)
    return(out)
  }
  single_pos <- which(!is_dup)
  dup_pos <- which(is_dup)
  idx_single <- data.table::chmatch(codes[single_pos], reg_pol)

  dup_reg_idx <- which(reg_pol %in% dup_pols)
  by_code <- split(dup_reg_idx, reg_pol[dup_reg_idx])
  hit_list <- by_code[codes[dup_pos]]
  counts <- lengths(hit_list)
  dup_row_pos <- rep(dup_pos, counts)
  dup_reg_pos <- unlist(hit_list, use.names = FALSE)

  all_rows <- c(single_pos, dup_row_pos)
  all_regs <- c(idx_single, dup_reg_pos)
  cols <- lapply(as.list(df), `[`, all_rows)
  cols$region_bouwman <- reg_nm[all_regs]
  cols$region_weight <- data.table::fcoalesce(reg_wt[all_regs], 1)
  tibble::new_tibble(cols, nrow = length(all_rows))
}

.empty_bouwman_fcr <- function() {
  tibble::tibble(
    year = integer(),
    region_bouwman = character(),
    item_bouwman = character(),
    feed_type = character(),
    fcr = numeric()
  )
}

.empty_feed_intake <- function(local = FALSE) {
  out <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    live_anim_code = integer(),
    item_cbs_code = integer(),
    feed_type = character(),
    supply = numeric(),
    intake = numeric(),
    intake_dry_matter = numeric(),
    loss = numeric(),
    loss_share = numeric()
  )
  if (local) {
    out <- tibble::add_column(
      out,
      sub_territory = character(),
      .after = "polity_code"
    )
  }
  out
}

.assign_bouwman_feed_class <- function(
  feed_demand,
  animals_codes = whep::animals_codes
) {
  demand <- tibble::as_tibble(feed_demand)
  live_anim_col <- .find_feed_class_col(
    demand,
    c("live_anim", "Live_anim"),
    "feed_demand"
  )
  live_anim_code_col <- .find_feed_class_col(
    demand,
    c("live_anim_code", "Live_anim_code"),
    "feed_demand"
  )
  item_prod_code_col <- .find_feed_class_col(
    demand,
    c("item_prod_code", "item_code_prod"),
    "feed_demand"
  )

  demand$item_bouwman <- .lookup_bouwman_feed_class(
    demand[[live_anim_col]],
    demand[[live_anim_code_col]],
    demand[[item_prod_code_col]],
    animals_codes
  )
  demand
}

.lookup_bouwman_feed_class <- function(
  live_anim,
  live_anim_code,
  item_prod_code,
  animals_codes
) {
  if (length(live_anim) == 0L) {
    return(character())
  }
  anim <- tibble::as_tibble(animals_codes)
  if (nrow(anim) == 0L) {
    return(rep(NA_character_, length(live_anim)))
  }
  a_la <- as.character(anim$item_cbs)
  a_lac <- .normalise_feed_class_code(anim$item_cbs_code)
  a_key <- paste0(a_la, "\r", a_lac)
  keep <- !duplicated(a_key)
  a_key <- a_key[keep]
  a_bouw <- as.character(anim$item_bouwman[keep])

  d_la <- as.character(live_anim)
  d_lac <- .normalise_feed_class_code(live_anim_code)
  d_ipc <- .normalise_feed_class_code(item_prod_code)
  idx <- data.table::chmatch(paste0(d_la, "\r", d_lac), a_key)
  out <- a_bouw[idx]
  is_buf_dairy <- !is.na(d_lac) &
    d_lac == "946" &
    d_ipc %in% .buffalo_dairy_product_codes()
  out[is_buf_dairy] <- "Dairy cattle"
  out
}

.find_feed_class_col <- function(data, candidates, data_name) {
  matches <- candidates[rlang::has_name(data, candidates)]
  if (length(matches) == 0) {
    cli::cli_abort(
      "{.arg {data_name}} is missing column{?s}: {.val {candidates}}."
    )
  }
  matches[[1L]]
}

.normalise_feed_class_code <- function(x) {
  if (is.integer(x)) {
    return(as.character(x))
  }
  chr <- as.character(x)
  if (length(chr) > 1000L) {
    u <- unique(chr)
    u_clean <- stringr::str_remove(u, "\\.0+$")
    return(u_clean[data.table::chmatch(chr, u)])
  }
  stringr::str_remove(chr, "\\.0+$")
}

.buffalo_dairy_product_codes <- function() {
  c("951", "952", "953")
}
