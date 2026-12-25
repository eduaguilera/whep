#' Diagnose per-polity cellular grass shortage and beyond-estimate grazing
#'
#' @description
#' Summarises local-grain livestock feed intake per polity and year to quantify
#' how much grass demand was met on the animals' own cells, via immediate
#' neighbour border grazing, from spare grass elsewhere in the same polity
#' (`grass_shortage = "polity_room"`), or booked beyond the LPJmL grass
#' estimate (`grass_shortage = "polity_room_and_beyond"`), alongside any
#' dropped grass shortage, remaining spare grass, and total intake gap against
#' a national-grain run (whep#1864).
#'
#' @param local_intake A tibble or data frame of local (per-cell) feed intake,
#'   either in canonical `redistribute` schema (from
#'   `build_feed_intake_local(format = "redistribute")`,
#'   `.run_redistribute_local()$result`, or [redistribute_feed()]) or in
#'   reshaped `cbs` schema (from `build_feed_intake_local(format = "cbs")`).
#'   Level-specific grass columns (`grass_cell_dm_t`, `grass_border_dm_t`,
#'   `grass_polity_room_dm_t`, `grass_beyond_estimate_dm_t`,
#'   `grass_dropped_dm_t`) and demand columns are populated for `redistribute`
#'   inputs and `NA` for `cbs` inputs.
#' @param national_intake Optional tibble or data frame of national-grain feed
#'   intake (from [get_feed_intake()] in either `"redistribute"` or `"cbs"`
#'   format). When supplied, attaches `national_intake_dm_t` and
#'   `shortage_vs_national_dm_t`. Default is `NULL`.
#' @param grass_availability Optional tibble or data frame of per-cell (or
#'   per-polity) LPJmL grass availability with `year`, `grass_avail_dm_t`, and
#'   a polity key (`polity_code`, `reporting_polity_code`, `territory`, or
#'   `area_code`). When supplied, attaches `grass_avail_dm_t` and
#'   `spare_grass_remaining_dm_t`. Default is `NULL`.
#'
#' @return A tibble ordered by `(year, polity_code)` with columns:
#' - `year`: Integer calendar year.
#' - `polity_code`: Character polity key (from `polity_code`,
#'   `reporting_polity_code`, `territory`, or resolved `area_code`).
#' - `total_demand_dm_t`: Total dry-matter feed demand across all feed types
#'   without double-counting multi-item demand splits (`NA` for `cbs` input).
#' - `total_intake_dm_t`: Total realised local dry-matter feed intake.
#' - `grass_demand_dm_t`: Dry-matter demand on `6_grassland_unlimited` grass
#'   sink rows (`NA` for `cbs` input).
#' - `grass_cell_dm_t`: Grass met on the animals' own cells
#'   (`6_grassland_unlimited`, `NA` for `cbs` input).
#' - `grass_border_dm_t`: Grass met from immediate neighbour cells
#'   (`8_grass_border_grazing`, `NA` for `cbs` input).
#' - `grass_polity_room_dm_t`: Grass met from spare grass in other cells of the
#'   same polity (`9_grass_polity_room`, `NA` for `cbs` input).
#' - `grass_beyond_estimate_dm_t`: Still-unmet grass demand booked on the
#'   animals' own cells beyond the grass estimate (`10_grass_beyond_estimate`,
#'   `NA` for `cbs` input).
#' - `grass_dropped_dm_t`: Unmet grass demand remaining dropped (`0` under
#'   `"polity_room_and_beyond"`, `NA` for `cbs` input).
#' - `total_grass_intake_dm_t`: Total realised grass dry-matter intake across
#'   all grass levels.
#' - `grass_avail_dm_t`: Total LPJmL grass availability in the polity (`NA`
#'   when `grass_availability` is `NULL`).
#' - `spare_grass_remaining_dm_t`: Unused LPJmL grass still remaining after
#'   within-estimate grazing (`NA` when `grass_availability` is `NULL`).
#' - `national_intake_dm_t`: Total national-grain dry-matter intake (`NA` when
#'   `national_intake` is `NULL`).
#' - `shortage_vs_national_dm_t`: `national_intake_dm_t - total_intake_dm_t`
#'   (`NA` when `national_intake` is `NULL`).
#' - `method_grass_shortage`: Grass shortage policy recorded on `local_intake`
#'   (`NA` if absent).
#'
#' @export
#'
#' @examples
#' local_ex <- tibble::tribble(
#'   ~year, ~territory,      ~sub_territory, ~livestock_category, ~item_cbs_code,
#'   ~feed_group, ~feed_quality, ~demand_dm_t, ~intake_dm_t, ~scaling_factor,
#'   ~hierarchy_level,            ~method_grass_shortage,
#'   2010L, "IND-1949-2025", "77.25_28.75",  "Cattle_meat",       NA_integer_,
#'   "grass",     "grass",       100,          30,           0.3,
#'   "6_grassland_unlimited",     "polity_room_and_beyond",
#'   2010L, "IND-1949-2025", "78.25_28.75",  "Cattle_meat",       NA_integer_,
#'   "grass",     "grass",       0,            20,           NA_real_,
#'   "9_grass_polity_room",       "polity_room_and_beyond",
#'   2010L, "IND-1949-2025", "77.25_28.75",  "Cattle_meat",       NA_integer_,
#'   "grass",     "grass",       0,            50,           NA_real_,
#'   "10_grass_beyond_estimate",  "polity_room_and_beyond"
#' )
#' grass_ex <- tibble::tribble(
#'   ~year, ~territory,      ~sub_territory, ~grass_avail_dm_t,
#'   2010L, "IND-1949-2025", "77.25_28.75",  30,
#'   2010L, "IND-1949-2025", "78.25_28.75",  20
#' )
#' diagnose_grass_shortage(local_ex, grass_availability = grass_ex)
diagnose_grass_shortage <- function(
  local_intake,
  national_intake = NULL,
  grass_availability = NULL
) {
  if (!is.data.frame(local_intake)) {
    cli::cli_abort(
      "{.arg local_intake} must be a data frame or tibble.",
      class = "whep_grass_shortage_schema"
    )
  }
  schema <- .detect_intake_schema(local_intake, "local_intake")
  if (!is.null(national_intake)) {
    .validate_national_intake(national_intake)
  }
  if (!is.null(grass_availability)) {
    .validate_grass_avail_diag(grass_availability)
  }
  if (
    nrow(local_intake) == 0L &&
      (is.null(national_intake) || nrow(national_intake) == 0L)
  ) {
    return(.empty_grass_shortage_diag())
  }
  out <- if (schema == "redistribute") {
    .diag_local_redistribute(local_intake)
  } else {
    .diag_local_cbs(local_intake)
  }
  out <- .diag_join_national(out, national_intake)
  out <- .diag_join_grass_avail(out, grass_availability)
  out <- dplyr::arrange(out, .data$year, .data$polity_code)
  dplyr::select(out, dplyr::all_of(names(.empty_grass_shortage_diag())))
}

# ---- Grass shortage policy engine (whep#1864) -------------------------------

.grass_shortage_methods <- function() {
  c("drop", "polity_room", "polity_room_and_beyond")
}

.stamp_grass_shortage <- function(result, grass_shortage) {
  grass_shortage <- rlang::arg_match(
    grass_shortage,
    .grass_shortage_methods()
  )
  result$method_grass_shortage <- rep(grass_shortage, nrow(result))
  result
}

# Resolve unmet cellular grass demand after cell capping and border grazing:
# - "drop": leave unmet demand dropped (legacy default, Policy 18).
# - "polity_room": draw from remaining spare grass in other cells of the same
#   polity, weighted proportionally to each cell's spare grass (booked on the
#   donor cell as `9_grass_polity_room`, strictly conserving polity grass).
# - "polity_room_and_beyond": run "polity_room" first, then book any demand
#   still unmet on the animals' own cells as `10_grass_beyond_estimate`.
.apply_grass_shortage <- function(
  result,
  grass_availability,
  method = .grass_shortage_methods(),
  border_donated = NULL
) {
  method <- rlang::arg_match(method, .grass_shortage_methods())
  if (method == "drop" || nrow(result) == 0L) {
    return(result)
  }
  unmet <- .shortage_remaining_unmet(result)
  if (nrow(unmet) == 0L) {
    return(result)
  }
  spare <- .shortage_cell_spare(result, grass_availability, border_donated)
  room <- .shortage_polity_room_rows(unmet, spare, result)
  parts <- list(result)
  if (nrow(room$rows) > 0L) {
    parts[[length(parts) + 1L]] <- room$rows
  }
  if (method == "polity_room_and_beyond") {
    beyond <- .shortage_beyond_rows(unmet, room$fill_ratios, result)
    if (nrow(beyond) > 0L) {
      parts[[length(parts) + 1L]] <- beyond
    }
  }
  if (length(parts) == 1L) {
    return(result)
  }
  dplyr::bind_rows(parts)
}

# Unmet grass demand remaining per (year, territory, sub_territory,
# livestock_category) after cell capping, non-grass substitutes, and border
# grazing.
.shortage_remaining_unmet <- function(result) {
  is_sink <- result$feed_quality == "grass" &
    is.na(result$item_cbs_code) &
    result$hierarchy_level == "6_grassland_unlimited"
  if (!any(is_sink)) {
    return(.empty_shortage_unmet())
  }
  s_idx <- which(is_sink)
  s_dt <- data.table::data.table(
    year = as.integer(result$year[s_idx]),
    territory = as.character(result$territory[s_idx]),
    sub_territory = as.character(result$sub_territory[s_idx]),
    livestock_category = as.character(result$livestock_category[s_idx]),
    .gs_unmet = .grass_row_unmet(
      result$demand_dm_t[s_idx],
      result$scaling_factor[s_idx]
    )
  )
  keys <- c("year", "territory", "sub_territory", "livestock_category")
  unmet_dt <- s_dt[, .(.gs_unmet = sum(.gs_unmet, na.rm = TRUE)), by = keys]

  is_border <- result$hierarchy_level == "8_grass_border_grazing"
  if (any(is_border)) {
    b_idx <- which(is_border)
    b_dt <- data.table::data.table(
      year = as.integer(result$year[b_idx]),
      territory = as.character(result$territory[b_idx]),
      sub_territory = as.character(result$sub_territory[b_idx]),
      livestock_category = as.character(result$livestock_category[b_idx]),
      .gs_border = as.numeric(result$intake_dm_t[b_idx])
    )[, .(.gs_border = sum(.gs_border, na.rm = TRUE)), by = keys]
    unmet_dt <- b_dt[unmet_dt, on = keys]
    unmet_dt[,
      .gs_unmet := pmax(0, .gs_unmet - data.table::fcoalesce(.gs_border, 0))
    ]
    unmet_dt[, .gs_border := NULL]
  }
  unmet_dt <- unmet_dt[.gs_unmet > 1e-9]
  if (nrow(unmet_dt) == 0L) {
    return(.empty_shortage_unmet())
  }
  tibble::as_tibble(as.list(unmet_dt))
}

.empty_shortage_unmet <- function() {
  tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    livestock_category = character(),
    .gs_unmet = numeric()
  )
}

# Remaining spare grass per (year, territory, sub_territory) across all cells
# in `grass_availability`, net of own-cell grazing (`6_grassland_unlimited`)
# and neighbour donations (`8_grass_border_grazing`). Starting from
# `grass_availability` includes animal-free grassland cells in the same polity.
.shortage_cell_spare <- function(result, grass_availability, border_donated) {
  if (is.null(grass_availability) || nrow(grass_availability) == 0L) {
    return(.empty_shortage_spare())
  }
  ga <- .normalise_shortage_grass(grass_availability)
  if (nrow(ga) == 0L) {
    return(.empty_shortage_spare())
  }
  cell_keys <- c("year", "territory", "sub_territory")
  ga_dt <- data.table::data.table(
    year = as.integer(ga$year),
    territory = as.character(ga$territory),
    sub_territory = as.character(ga$sub_territory),
    .gs_ceil = as.numeric(ga$grass_avail_dm_t)
  )[, .(.gs_ceil = sum(.gs_ceil, na.rm = TRUE)), by = cell_keys]

  is_sink <- result$feed_quality == "grass" &
    is.na(result$item_cbs_code) &
    result$hierarchy_level == "6_grassland_unlimited"
  if (any(is_sink)) {
    s_idx <- which(is_sink)
    used_dt <- data.table::data.table(
      year = as.integer(result$year[s_idx]),
      territory = as.character(result$territory[s_idx]),
      sub_territory = as.character(result$sub_territory[s_idx]),
      .gs_used = as.numeric(result$intake_dm_t[s_idx])
    )[, .(.gs_used = sum(.gs_used, na.rm = TRUE)), by = cell_keys]
    ga_dt <- used_dt[ga_dt, on = cell_keys]
    ga_dt[, .gs_used := data.table::fcoalesce(.gs_used, 0)]
  } else {
    ga_dt[, .gs_used := 0]
  }

  ga_dt <- .deduct_border_from_spare(ga_dt, result, border_donated, cell_keys)
  ga_dt <- ga_dt[.gs_spare > 1e-9, .(year, territory, sub_territory, .gs_spare)]
  if (nrow(ga_dt) == 0L) {
    return(.empty_shortage_spare())
  }
  tibble::as_tibble(as.list(ga_dt))
}

.deduct_border_from_spare <- function(
  ga_dt,
  result,
  border_donated,
  cell_keys
) {
  if (!is.null(border_donated)) {
    if (nrow(border_donated) > 0L) {
      d_dt <- data.table::data.table(
        year = as.integer(border_donated$year),
        territory = as.character(border_donated$territory),
        sub_territory = as.character(border_donated$sub_territory),
        .gs_don = as.numeric(border_donated$donated)
      )[, .(.gs_don = sum(.gs_don, na.rm = TRUE)), by = cell_keys]
      ga_dt <- d_dt[ga_dt, on = cell_keys]
      ga_dt[, .gs_don := data.table::fcoalesce(.gs_don, 0)]
    } else {
      ga_dt[, .gs_don := 0]
    }
    ga_dt[, .gs_spare := pmax(0, .gs_ceil - .gs_used - .gs_don)]
    return(ga_dt)
  }
  ga_dt[, .gs_spare := pmax(0, .gs_ceil - .gs_used)]
  is_border <- result$hierarchy_level == "8_grass_border_grazing"
  if (!any(is_border)) {
    return(ga_dt)
  }
  b_idx <- which(is_border)
  pol_keys <- c("year", "territory")
  b_pol <- data.table::data.table(
    year = as.integer(result$year[b_idx]),
    territory = as.character(result$territory[b_idx]),
    .gs_border = as.numeric(result$intake_dm_t[b_idx])
  )[, .(.gs_border = sum(.gs_border, na.rm = TRUE)), by = pol_keys]
  ga_dt[, .gs_pol_sp := sum(.gs_spare, na.rm = TRUE), by = pol_keys]
  ga_dt <- b_pol[ga_dt, on = pol_keys]
  ga_dt[,
    .gs_spare := data.table::fifelse(
      !is.na(.gs_border) & .gs_border > 0 & .gs_pol_sp > 0,
      .gs_spare * pmax(0, 1 - .gs_border / .gs_pol_sp),
      .gs_spare
    )
  ]
  ga_dt[, c(".gs_pol_sp", ".gs_border") := NULL]
  ga_dt
}

.normalise_shortage_grass <- function(grass_availability) {
  ga <- tibble::as_tibble(grass_availability)
  if (!rlang::has_name(ga, "sub_territory")) {
    cli::cli_abort(
      "{.arg grass_availability} must carry {.field sub_territory} for cellular grass shortage pooling.",
      class = "whep_grass_shortage_schema"
    )
  }
  if (!all(rlang::has_name(ga, c("year", "grass_avail_dm_t")))) {
    cli::cli_abort(
      "{.arg grass_availability} must carry {.field year} and {.field grass_avail_dm_t}.",
      class = "whep_grass_shortage_schema"
    )
  }
  ga$territory <- .shortage_polity_key(ga, "grass_availability")
  ga[!is.na(ga$sub_territory) & !is.na(ga$territory), , drop = FALSE]
}

.empty_shortage_spare <- function() {
  tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    .gs_spare = numeric()
  )
}

# Meet unmet demand from spare grass in other cells of the same polity,
# weighted proportionally to each spare cell's remaining grass and split across
# the polity's unmet livestock categories. Row count is O(N_spare_cells x
# N_unmet_categories), avoiding a deficit-cell x donor-cell Cartesian product.
.shortage_polity_room_rows <- function(unmet, spare, result) {
  pol_keys <- c("year", "territory")
  u_dt <- data.table::as.data.table(unmet)
  pol_unmet <- u_dt[, .(.gs_pol_un = sum(.gs_unmet)), by = pol_keys]
  if (nrow(spare) == 0L) {
    pol_unmet[, .gs_fill_r := 0]
    return(list(
      rows = result[0L, , drop = FALSE],
      fill_ratios = tibble::as_tibble(as.list(
        pol_unmet[, .(year, territory, .gs_fill_r)]
      ))
    ))
  }
  s_dt <- data.table::as.data.table(spare)
  pol_spare <- s_dt[, .(.gs_pol_sp = sum(.gs_spare)), by = pol_keys]
  pol <- pol_spare[pol_unmet, on = pol_keys]
  pol[, .gs_pol_sp := data.table::fcoalesce(.gs_pol_sp, 0)]
  pol[, .gs_fill := pmin(.gs_pol_un, .gs_pol_sp)]
  pol[,
    .gs_fill_r := data.table::fifelse(
      .gs_pol_un > 0,
      pmin(1, pmax(0, .gs_fill / .gs_pol_un)),
      0
    )
  ]
  fill_ratios <- tibble::as_tibble(as.list(
    pol[, .(year, territory, .gs_fill_r)]
  ))

  active_pol <- pol[.gs_fill > 1e-9]
  if (nrow(active_pol) == 0L) {
    return(list(rows = result[0L, , drop = FALSE], fill_ratios = fill_ratios))
  }
  cat_dt <- u_dt[,
    .(.gs_cat_un = sum(.gs_unmet)),
    by = c("year", "territory", "livestock_category")
  ]
  cat_dt <- active_pol[cat_dt, on = pol_keys, nomatch = NULL]
  cat_dt[, .gs_cat_sh := .gs_cat_un / .gs_pol_un]

  cell_dt <- active_pol[s_dt, on = pol_keys, nomatch = NULL]
  cell_dt[, .gs_take := .gs_spare * (.gs_fill / .gs_pol_sp)]

  joined <- cell_dt[, .(year, territory, sub_territory, .gs_take)][
    cat_dt[, .(year, territory, livestock_category, .gs_cat_sh)],
    on = pol_keys,
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  joined[, intake_dm_t := .gs_take * .gs_cat_sh]
  joined <- joined[intake_dm_t > 1e-9]
  if (nrow(joined) == 0L) {
    return(list(rows = result[0L, , drop = FALSE], fill_ratios = fill_ratios))
  }
  rows <- .shortage_make_grass_rows(
    tibble::as_tibble(as.list(joined[, .(
      year,
      territory,
      sub_territory,
      livestock_category,
      intake_dm_t
    )])),
    "9_grass_polity_room",
    result
  )
  list(rows = rows, fill_ratios = fill_ratios)
}

# Book demand still unmet after "polity_room" onto the animals' own cells as
# separate `10_grass_beyond_estimate` rows.
.shortage_beyond_rows <- function(unmet, fill_ratios, result) {
  pol_keys <- c("year", "territory")
  u_dt <- data.table::as.data.table(unmet)
  f_dt <- data.table::as.data.table(fill_ratios)
  joined <- f_dt[u_dt, on = pol_keys]
  joined[, .gs_fill_r := data.table::fcoalesce(.gs_fill_r, 0)]
  joined[, intake_dm_t := .gs_unmet * (1 - .gs_fill_r)]
  joined <- joined[intake_dm_t > 1e-9]
  if (nrow(joined) == 0L) {
    return(result[0L, , drop = FALSE])
  }
  .shortage_make_grass_rows(
    tibble::as_tibble(as.list(joined[, .(
      year,
      territory,
      sub_territory,
      livestock_category,
      intake_dm_t
    )])),
    "10_grass_beyond_estimate",
    result
  )
}

.shortage_make_grass_rows <- function(tbl, level, result) {
  n <- nrow(tbl)
  yr <- if (is.double(result$year)) {
    as.numeric(tbl$year)
  } else {
    as.integer(tbl$year)
  }
  out <- tibble::tibble(
    year = yr,
    territory = as.character(tbl$territory),
    sub_territory = as.character(tbl$sub_territory),
    livestock_category = as.character(tbl$livestock_category),
    item_cbs_code = rep(NA_integer_, n),
    feed_group = rep("grass", n),
    feed_quality = rep("grass", n),
    demand_dm_t = rep(0, n),
    intake_dm_t = as.numeric(tbl$intake_dm_t),
    scaling_factor = rep(NA_real_, n),
    hierarchy_level = rep(level, n),
    requested_item = rep(NA_integer_, n),
    source_compartment = as.character(tbl$sub_territory),
    fixed_demand = rep(TRUE, n)
  )
  if (rlang::has_name(result, "method_feed_eligibility")) {
    elig <- result$method_feed_eligibility[
      !is.na(result$method_feed_eligibility)
    ]
    val <- if (length(elig) > 0L) as.character(elig[[1L]]) else NA_character_
    out$method_feed_eligibility <- rep(val, n)
  }
  out
}

# ---- Diagnostic helpers -----------------------------------------------------

.detect_intake_schema <- function(df, arg_name) {
  redist_req <- c(
    "year",
    "hierarchy_level",
    "feed_quality",
    "demand_dm_t",
    "intake_dm_t",
    "scaling_factor",
    "item_cbs_code"
  )
  cbs_req <- c("year", "feed_type", "intake_dry_matter")
  if (all(rlang::has_name(df, redist_req))) {
    .shortage_polity_key(df, arg_name)
    return("redistribute")
  }
  if (all(rlang::has_name(df, cbs_req))) {
    .shortage_polity_key(df, arg_name)
    return("cbs")
  }
  cli::cli_abort(
    c(
      "{.arg {arg_name}} does not match a recognised feed-intake schema.",
      i = "Supply canonical {.val redistribute} output ({.field {redist_req}}) or
        reshaped {.val cbs} output ({.field {cbs_req}})."
    ),
    class = "whep_grass_shortage_schema"
  )
}

.validate_national_intake <- function(df) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg national_intake} must be a data frame or tibble.",
      class = "whep_grass_shortage_schema"
    )
  }
  has_redist <- all(rlang::has_name(df, c("year", "intake_dm_t")))
  has_cbs <- all(rlang::has_name(df, c("year", "intake_dry_matter")))
  if (!has_redist && !has_cbs) {
    cli::cli_abort(
      "{.arg national_intake} must carry {.field year} and either {.field intake_dm_t} or {.field intake_dry_matter}.",
      class = "whep_grass_shortage_schema"
    )
  }
  .shortage_polity_key(df, "national_intake")
  invisible(df)
}

.validate_grass_avail_diag <- function(df) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg grass_availability} must be a data frame or tibble.",
      class = "whep_grass_shortage_schema"
    )
  }
  if (!all(rlang::has_name(df, c("year", "grass_avail_dm_t")))) {
    cli::cli_abort(
      "{.arg grass_availability} must carry {.field year} and {.field grass_avail_dm_t}.",
      class = "whep_grass_shortage_schema"
    )
  }
  .shortage_polity_key(df, "grass_availability")
  invisible(df)
}

.shortage_polity_key <- function(df, arg_name) {
  if (nrow(df) == 0L) {
    cands <- c("polity_code", "reporting_polity_code", "territory", "area_code")
    if (any(rlang::has_name(df, cands))) {
      return(character(0L))
    }
    cli::cli_abort(
      "{.arg {arg_name}} must carry a polity or territory key ({.field {cands}}).",
      class = "whep_grass_shortage_schema"
    )
  }
  for (col in c("polity_code", "reporting_polity_code", "territory")) {
    if (rlang::has_name(df, col) && any(!is.na(df[[col]]))) {
      return(as.character(df[[col]]))
    }
  }
  if (rlang::has_name(df, "area_code") && rlang::has_name(df, "year")) {
    return(as.character(.ensure_polity_key(df)$polity_code))
  }
  cli::cli_abort(
    "{.arg {arg_name}} must carry a populated polity or territory key ({.field polity_code}, {.field reporting_polity_code}, {.field territory}, or {.field area_code}).",
    class = "whep_grass_shortage_schema"
  )
}

.diag_local_redistribute <- function(local_intake) {
  pol <- .shortage_polity_key(local_intake, "local_intake")
  lvl <- as.character(local_intake$hierarchy_level)
  fq <- as.character(local_intake$feed_quality)
  ic <- local_intake$item_cbs_code
  dm <- as.numeric(local_intake$demand_dm_t)
  inc <- as.numeric(local_intake$intake_dm_t)
  sf <- as.numeric(local_intake$scaling_factor)

  is_sink <- !is.na(fq) &
    fq == "grass" &
    is.na(ic) &
    !is.na(lvl) &
    lvl == "6_grassland_unlimited"
  is_border <- !is.na(lvl) & lvl == "8_grass_border_grazing"
  is_room <- !is.na(lvl) & lvl == "9_grass_polity_room"
  is_beyond <- !is.na(lvl) & lvl == "10_grass_beyond_estimate"
  is_post <- is_border | is_room | is_beyond

  row_dem <- dplyr::case_when(
    is_post ~ 0,
    !is.na(sf) & sf > 0 ~ inc / sf,
    !is.na(inc) & inc == 0 & !is.na(dm) ~ dm,
    .default = 0
  )
  pre_unmet <- dplyr::if_else(is_sink, .grass_row_unmet(dm, sf), 0)
  meth <- if (rlang::has_name(local_intake, "method_grass_shortage")) {
    as.character(local_intake$method_grass_shortage)
  } else {
    rep(NA_character_, nrow(local_intake))
  }

  dt <- data.table::data.table(
    year = as.integer(local_intake$year),
    polity_code = pol,
    .gs_dem = row_dem,
    .gs_inc = inc,
    .gs_gdem = dplyr::if_else(is_sink, dm, 0),
    .gs_cell = dplyr::if_else(is_sink, inc, 0),
    .gs_bord = dplyr::if_else(is_border, inc, 0),
    .gs_room = dplyr::if_else(is_room, inc, 0),
    .gs_bey = dplyr::if_else(is_beyond, inc, 0),
    .gs_pre = pre_unmet,
    .gs_ginc = dplyr::if_else(!is.na(fq) & fq == "grass", inc, 0),
    .gs_meth = meth
  )
  agg <- dt[,
    .(
      total_demand_dm_t = sum(.gs_dem, na.rm = TRUE),
      total_intake_dm_t = sum(.gs_inc, na.rm = TRUE),
      grass_demand_dm_t = sum(.gs_gdem, na.rm = TRUE),
      grass_cell_dm_t = sum(.gs_cell, na.rm = TRUE),
      grass_border_dm_t = sum(.gs_bord, na.rm = TRUE),
      grass_polity_room_dm_t = sum(.gs_room, na.rm = TRUE),
      grass_beyond_estimate_dm_t = sum(.gs_bey, na.rm = TRUE),
      .gs_pre = sum(.gs_pre, na.rm = TRUE),
      total_grass_intake_dm_t = sum(.gs_ginc, na.rm = TRUE),
      method_grass_shortage = .collapse_shortage_method(.gs_meth)
    ),
    by = c("year", "polity_code")
  ]
  agg[,
    grass_dropped_dm_t := pmax(
      0,
      .gs_pre -
        grass_border_dm_t -
        grass_polity_room_dm_t -
        grass_beyond_estimate_dm_t
    )
  ]
  agg[grass_dropped_dm_t < 1e-9, grass_dropped_dm_t := 0]
  agg[,
    .gs_within := grass_cell_dm_t + grass_border_dm_t + grass_polity_room_dm_t
  ]
  agg[, .gs_pre := NULL]
  tibble::as_tibble(as.list(agg))
}

.diag_local_cbs <- function(local_intake) {
  pol <- .shortage_polity_key(local_intake, "local_intake")
  ft <- as.character(local_intake$feed_type)
  inc <- as.numeric(local_intake$intake_dry_matter)
  meth <- if (rlang::has_name(local_intake, "method_grass_shortage")) {
    as.character(local_intake$method_grass_shortage)
  } else {
    rep(NA_character_, nrow(local_intake))
  }
  dt <- data.table::data.table(
    year = as.integer(local_intake$year),
    polity_code = pol,
    .gs_inc = inc,
    .gs_ginc = dplyr::if_else(!is.na(ft) & ft == "grass", inc, 0),
    .gs_meth = meth
  )
  agg <- dt[,
    .(
      total_intake_dm_t = sum(.gs_inc, na.rm = TRUE),
      total_grass_intake_dm_t = sum(.gs_ginc, na.rm = TRUE),
      method_grass_shortage = .collapse_shortage_method(.gs_meth)
    ),
    by = c("year", "polity_code")
  ]
  n <- nrow(agg)
  tibble::tibble(
    year = agg$year,
    polity_code = agg$polity_code,
    total_demand_dm_t = rep(NA_real_, n),
    total_intake_dm_t = agg$total_intake_dm_t,
    grass_demand_dm_t = rep(NA_real_, n),
    grass_cell_dm_t = rep(NA_real_, n),
    grass_border_dm_t = rep(NA_real_, n),
    grass_polity_room_dm_t = rep(NA_real_, n),
    grass_beyond_estimate_dm_t = rep(NA_real_, n),
    grass_dropped_dm_t = rep(NA_real_, n),
    total_grass_intake_dm_t = agg$total_grass_intake_dm_t,
    method_grass_shortage = agg$method_grass_shortage,
    .gs_within = agg$total_grass_intake_dm_t
  )
}

.collapse_shortage_method <- function(x) {
  vals <- sort(unique(x[!is.na(x)]))
  if (length(vals) == 0L) {
    return(NA_character_)
  }
  paste(vals, collapse = "+")
}

.diag_join_national <- function(out, national_intake) {
  if (is.null(national_intake)) {
    out$national_intake_dm_t <- rep(NA_real_, nrow(out))
    out$shortage_vs_national_dm_t <- rep(NA_real_, nrow(out))
    return(out)
  }
  inc_col <- if (rlang::has_name(national_intake, "intake_dm_t")) {
    "intake_dm_t"
  } else {
    "intake_dry_matter"
  }
  nat <- data.table::data.table(
    year = as.integer(national_intake$year),
    polity_code = .shortage_polity_key(national_intake, "national_intake"),
    .gs_inc = as.numeric(national_intake[[inc_col]])
  )[,
    .(national_intake_dm_t = sum(.gs_inc, na.rm = TRUE)),
    by = c("year", "polity_code")
  ]
  out <- dplyr::full_join(
    out,
    tibble::as_tibble(as.list(nat)),
    by = c("year", "polity_code")
  )
  out$total_intake_dm_t <- dplyr::coalesce(out$total_intake_dm_t, 0)
  out$total_grass_intake_dm_t <- dplyr::coalesce(out$total_grass_intake_dm_t, 0)
  out$.gs_within <- dplyr::coalesce(out$.gs_within, 0)
  out$shortage_vs_national_dm_t <- out$national_intake_dm_t -
    out$total_intake_dm_t
  out
}

.diag_join_grass_avail <- function(out, grass_availability) {
  if (is.null(grass_availability)) {
    out$grass_avail_dm_t <- rep(NA_real_, nrow(out))
    out$spare_grass_remaining_dm_t <- rep(NA_real_, nrow(out))
    out$.gs_within <- NULL
    return(out)
  }
  ga <- data.table::data.table(
    year = as.integer(grass_availability$year),
    polity_code = .shortage_polity_key(
      grass_availability,
      "grass_availability"
    ),
    .gs_ceil = as.numeric(grass_availability$grass_avail_dm_t)
  )[,
    .(grass_avail_dm_t = sum(.gs_ceil, na.rm = TRUE)),
    by = c("year", "polity_code")
  ]
  out <- dplyr::left_join(
    out,
    tibble::as_tibble(as.list(ga)),
    by = c("year", "polity_code")
  )
  if (nrow(ga) > 0L && nrow(out) > 0L && all(is.na(out$grass_avail_dm_t))) {
    cli::cli_warn(
      c(
        "No {.field (year, polity_code)} in {.arg grass_availability} matched {.arg local_intake}.",
        i = "Check that both tables use the same polity key and year range."
      ),
      class = "whep_grass_shortage_unmatched_avail"
    )
  }
  spare <- dplyr::if_else(
    is.na(out$grass_avail_dm_t),
    NA_real_,
    pmax(0, out$grass_avail_dm_t - out$.gs_within)
  )
  spare[!is.na(spare) & spare < 1e-9] <- 0
  out$spare_grass_remaining_dm_t <- spare
  out$.gs_within <- NULL
  out
}

.empty_grass_shortage_diag <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    total_demand_dm_t = numeric(),
    total_intake_dm_t = numeric(),
    grass_demand_dm_t = numeric(),
    grass_cell_dm_t = numeric(),
    grass_border_dm_t = numeric(),
    grass_polity_room_dm_t = numeric(),
    grass_beyond_estimate_dm_t = numeric(),
    grass_dropped_dm_t = numeric(),
    total_grass_intake_dm_t = numeric(),
    grass_avail_dm_t = numeric(),
    spare_grass_remaining_dm_t = numeric(),
    national_intake_dm_t = numeric(),
    shortage_vs_national_dm_t = numeric(),
    method_grass_shortage = character()
  )
}
