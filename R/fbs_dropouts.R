# FAOSTAT Food Balance Sheet vintage dropout diagnostic (whep#1666).
#
# Compares `faostat-fbs-old` (overlap window, default 2010-2013) against
# `faostat-fbs-new` (post-handoff window, default 2014+) to surface reporting
# areas that disappear completely, stop mid-series (tail dropouts), start late,
# or lose fish coverage relative to non-fish items. Optionally compares a
# candidate replacement `fbs_new` release against the pinned one to catch
# coverage regressions (such as Seychelles in FAOSTAT's 2026-12-15 bulk) before
# uploading a new pin. Purely diagnostic: changes no CBS or production values.

.fbs_fish_item_codes <- function() {
  c(
    2761L,
    2762L,
    2763L,
    2764L,
    2765L,
    2766L,
    2767L,
    2769L,
    2775L,
    2781L,
    2782L,
    2790L
  )
}

# Diagnose area and fish-item dropouts across FAOSTAT FBS vintages.
.diagnose_fbs_vintage_dropouts <- function(
  fbs_old,
  fbs_new,
  overlap_years = 2010L:2013L,
  target_years = NULL,
  candidate_new = NULL,
  crosswalk = whep::polity_area_crosswalk
) {
  .fbs_drop_validate_frame(fbs_old, "fbs_old")
  .fbs_drop_validate_frame(fbs_new, "fbs_new")
  .fbs_drop_validate_crosswalk(crosswalk)
  overlap_years <- .fbs_drop_validate_years(overlap_years, "overlap_years")
  target_years <- .fbs_drop_resolve_target(
    fbs_new,
    overlap_years,
    target_years
  )
  if (!is.null(candidate_new)) {
    .fbs_drop_validate_frame(candidate_new, "candidate_new")
  }

  fish_codes <- .fbs_fish_item_codes()
  old_norm <- .fbs_drop_prepare(fbs_old, overlap_years)
  new_norm <- .fbs_drop_prepare(fbs_new, target_years)
  old_sum <- .fbs_drop_summarise_old(old_norm, fish_codes)
  new_sum <- .fbs_drop_summarise_new(new_norm, fish_codes)

  dropouts <- .fbs_drop_classify(
    old_sum,
    new_sum,
    target_years,
    crosswalk
  )
  late_starts <- .fbs_drop_late_starts(
    old_sum,
    new_sum,
    target_years,
    crosswalk
  )
  vintage_diff <- .fbs_drop_vintage_diff(
    new_sum,
    candidate_new,
    target_years,
    fish_codes,
    crosswalk
  )
  summary_tbl <- .fbs_drop_summary(
    old_sum,
    new_sum,
    dropouts,
    late_starts,
    vintage_diff
  )
  active_drops <- sum(dropouts$dropout_kind != "dissolved_polity")
  cand_removed <- sum(vintage_diff$change_kind == "removed_in_candidate")

  list(
    ok = active_drops == 0L && cand_removed == 0L,
    dropouts = whep_carry_access(
      dropouts,
      fbs_old,
      fbs_new,
      candidate_new,
      crosswalk
    ),
    late_starts = whep_carry_access(
      late_starts,
      fbs_old,
      fbs_new,
      candidate_new,
      crosswalk
    ),
    vintage_diff = whep_carry_access(
      vintage_diff,
      fbs_old,
      fbs_new,
      candidate_new,
      crosswalk
    ),
    summary = whep_carry_access(
      summary_tbl,
      fbs_old,
      fbs_new,
      candidate_new,
      crosswalk
    )
  )
}

.fbs_drop_validate_crosswalk <- function(crosswalk) {
  if (is.null(crosswalk)) {
    return(invisible(NULL))
  }
  if (!is.data.frame(crosswalk)) {
    cli::cli_abort(
      "{.arg crosswalk} must be a data frame or {.val NULL}.",
      class = "whep_fbs_dropouts_schema"
    )
  }
  needed <- c("area_code", "polity_code")
  missing <- setdiff(needed, names(crosswalk))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg crosswalk} is missing required column{?s}: {.val {missing}}.",
      class = "whep_fbs_dropouts_schema"
    )
  }
  invisible(crosswalk)
}

.fbs_drop_validate_frame <- function(df, arg) {
  if (!is.data.frame(df)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame.",
      class = "whep_fbs_dropouts_schema"
    )
  }
  needed <- c("Area Code", "Item Code", "Year")
  missing <- setdiff(needed, names(df))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} is missing required column{?s}: {.val {missing}}.",
      class = "whep_fbs_dropouts_schema"
    )
  }
  invisible(df)
}

.fbs_drop_validate_years <- function(years, arg) {
  if (
    !is.numeric(years) ||
      length(years) == 0L ||
      any(!is.finite(years)) ||
      any(abs(years) > .Machine$integer.max) ||
      any(years != floor(years))
  ) {
    cli::cli_abort(
      "{.arg {arg}} must be a non-empty vector of whole years in integer range.",
      class = "whep_fbs_dropouts_invalid_years"
    )
  }
  sort(unique(as.integer(years)))
}

.fbs_drop_resolve_target <- function(fbs_new, overlap_years, target_years) {
  if (!is.null(target_years)) {
    return(.fbs_drop_validate_years(target_years, "target_years"))
  }
  max_ov <- max(overlap_years)
  if (max_ov >= .Machine$integer.max) {
    cli::cli_abort(
      "Cannot infer {.arg target_years} after {.val {max_ov}}.",
      class = "whep_fbs_dropouts_invalid_years"
    )
  }
  area_code <- suppressWarnings(as.integer(fbs_new[["Area Code"]]))
  item_code <- suppressWarnings(as.integer(fbs_new[["Item Code"]]))
  new_yrs <- suppressWarnings(as.integer(fbs_new[["Year"]]))
  valid_row <- !is.na(area_code) &
    !is.na(item_code) &
    !is.na(new_yrs) &
    area_code < 5000L &
    area_code != 351L &
    .fbs_drop_is_commodity(item_code)
  new_yrs <- new_yrs[valid_row]
  start_yr <- max_ov + 1L
  post_yrs <- new_yrs[new_yrs >= start_yr]
  if (length(post_yrs) == 0L) {
    cli::cli_abort(
      c(
        "Cannot infer {.arg target_years} after {.val {max_ov}}.",
        "i" = "Supply {.arg target_years} explicitly when {.arg fbs_new} has
               no post-overlap rows."
      ),
      class = "whep_fbs_dropouts_invalid_years"
    )
  }
  seq.int(start_yr, max(post_yrs))
}

# Filter to reporting areas (<5000, excluding China aggregate 351), commodity
# items (excluding Population 2501 and >=2900 macro subtotals), and years.
.fbs_drop_prepare <- function(df, years) {
  area_code <- as.integer(df[["Area Code"]])
  item_code <- as.integer(df[["Item Code"]])
  year <- as.integer(df[["Year"]])
  area_name <- if ("Area" %in% names(df)) {
    as.character(df[["Area"]])
  } else {
    rep(NA_character_, nrow(df))
  }
  el_code <- if ("Element Code" %in% names(df)) {
    as.integer(df[["Element Code"]])
  } else {
    rep(NA_integer_, nrow(df))
  }
  value <- if ("Value" %in% names(df)) {
    as.numeric(df[["Value"]])
  } else {
    rep(NA_real_, nrow(df))
  }
  keep <- !is.na(area_code) &
    !is.na(item_code) &
    !is.na(year) &
    area_code < 5000L &
    area_code != 351L &
    .fbs_drop_is_commodity(item_code) &
    year %in% years
  tibble::tibble(
    area_code = area_code[keep],
    area_name = area_name[keep],
    item_code = item_code[keep],
    element_code = el_code[keep],
    year = year[keep],
    value = value[keep]
  )
}

.fbs_drop_is_commodity <- function(item_code) {
  item_code < 2900L & item_code != 2501L
}

.fbs_drop_is_nonfish <- function(item_code, fish_codes) {
  .fbs_drop_is_commodity(item_code) & !(item_code %in% fish_codes)
}

# Uses base split() so cross-year diagnostic reporting does not add a year-free
# territorial grouping to `join_audit`.
.fbs_drop_summarise_old <- function(df, fish_codes) {
  if (nrow(df) == 0L) {
    return(.fbs_drop_empty_old())
  }
  groups <- split(df, df$area_code)
  codes <- as.integer(names(groups))
  tibble::tibble(
    area_code = codes,
    area_name = unname(vapply(groups, .fbs_drop_first_name, character(1L))),
    old_years = unname(vapply(groups, .fbs_drop_n_years, integer(1L))),
    old_max_year = unname(vapply(groups, .fbs_drop_max_year, integer(1L))),
    old_fish_years = unname(vapply(
      groups,
      .fbs_drop_n_fish_years,
      integer(1L),
      fish_codes = fish_codes
    )),
    old_nonfish_years = unname(vapply(
      groups,
      .fbs_drop_n_nf_years,
      integer(1L),
      fish_codes = fish_codes
    )),
    old_fish_prod_kt_yr = unname(vapply(
      groups,
      .fbs_drop_mean_kt,
      numeric(1L),
      fish_codes = fish_codes,
      is_fish = TRUE,
      target_el = 5511L
    )),
    old_fish_food_kt_yr = unname(vapply(
      groups,
      .fbs_drop_mean_kt,
      numeric(1L),
      fish_codes = fish_codes,
      is_fish = TRUE,
      target_el = 5142L
    )),
    old_nonfish_food_kt_yr = unname(vapply(
      groups,
      .fbs_drop_mean_kt,
      numeric(1L),
      fish_codes = fish_codes,
      is_fish = FALSE,
      target_el = 5142L
    ))
  )
}

.fbs_drop_summarise_new <- function(df, fish_codes) {
  if (nrow(df) == 0L) {
    return(.fbs_drop_empty_new())
  }
  groups <- split(df, df$area_code)
  codes <- as.integer(names(groups))
  tibble::tibble(
    area_code = codes,
    area_name = unname(vapply(groups, .fbs_drop_first_name, character(1L))),
    new_target_years = unname(vapply(groups, .fbs_drop_n_years, integer(1L))),
    new_min_year = unname(vapply(groups, .fbs_drop_min_year, integer(1L))),
    new_max_year = unname(vapply(groups, .fbs_drop_max_year, integer(1L))),
    new_fish_years = unname(vapply(
      groups,
      .fbs_drop_n_fish_years,
      integer(1L),
      fish_codes = fish_codes
    )),
    new_nonfish_years = unname(vapply(
      groups,
      .fbs_drop_n_nf_years,
      integer(1L),
      fish_codes = fish_codes
    ))
  )
}

.fbs_drop_first_name <- function(g) {
  vals <- g$area_name[!is.na(g$area_name) & nzchar(g$area_name)]
  if (length(vals) == 0L) NA_character_ else vals[[1L]]
}

.fbs_drop_n_years <- function(g) {
  length(unique(g$year))
}

.fbs_drop_min_year <- function(g) {
  min(g$year)
}

.fbs_drop_max_year <- function(g) {
  max(g$year)
}

.fbs_drop_n_fish_years <- function(g, fish_codes) {
  length(unique(g$year[g$item_code %in% fish_codes]))
}

.fbs_drop_n_nf_years <- function(g, fish_codes) {
  length(unique(g$year[.fbs_drop_is_nonfish(g$item_code, fish_codes)]))
}

.fbs_drop_mean_kt <- function(g, fish_codes, is_fish, target_el) {
  if (all(is.na(g$element_code)) || all(is.na(g$value))) {
    return(NA_real_)
  }
  item_mask <- if (is_fish) {
    g$item_code %in% fish_codes
  } else {
    .fbs_drop_is_nonfish(g$item_code, fish_codes)
  }
  sub <- g[item_mask & !is.na(g$element_code) & g$element_code == target_el, ]
  n_yrs <- length(unique(g$year))
  if (nrow(sub) == 0L || n_yrs == 0L) {
    return(0)
  }
  sum(sub$value, na.rm = TRUE) / n_yrs
}

.fbs_drop_polity_lookup <- function(
  area_codes,
  ref_years,
  target_start,
  crosswalk
) {
  .fbs_drop_validate_crosswalk(crosswalk)
  n <- length(area_codes)
  if (n == 0L || is.null(crosswalk) || nrow(crosswalk) == 0L) {
    return(tibble::tibble(
      polity_code = rep(NA_character_, n),
      crosswalk_name = rep(NA_character_, n),
      polity_active_in_target = rep(TRUE, n)
    ))
  }
  cw_by_code <- split(crosswalk, crosswalk$area_code)
  purrr::map2(
    area_codes,
    ref_years,
    .fbs_drop_lookup_one,
    cw_by_code = cw_by_code,
    target_start = target_start
  ) |>
    dplyr::bind_rows()
}

.fbs_drop_lookup_one <- function(code, ref_year, cw_by_code, target_start) {
  rows <- cw_by_code[[as.character(code)]]
  if (is.null(rows) || nrow(rows) == 0L) {
    return(tibble::tibble(
      polity_code = NA_character_,
      crosswalk_name = NA_character_,
      polity_active_in_target = TRUE
    ))
  }
  picked <- .fbs_drop_pick_cw_row(rows, ref_year)
  cw_name <- if ("area_name" %in% names(picked)) {
    as.character(picked$area_name[[1L]])
  } else {
    NA_character_
  }
  active <- if ("polity_end_year" %in% names(rows)) {
    any(is.na(rows$polity_end_year) | rows$polity_end_year >= target_start)
  } else {
    TRUE
  }
  tibble::tibble(
    polity_code = as.character(picked$polity_code[[1L]]),
    crosswalk_name = cw_name,
    polity_active_in_target = active
  )
}

.fbs_drop_pick_cw_row <- function(rows, ref_year) {
  has_span <- all(c("map_year_start", "map_year_end") %in% names(rows))
  if (!has_span || is.na(ref_year)) {
    return(rows[nrow(rows), , drop = FALSE])
  }
  in_span <- (is.na(rows$map_year_start) | rows$map_year_start <= ref_year) &
    (is.na(rows$map_year_end) | rows$map_year_end >= ref_year)
  if (any(in_span)) {
    return(rows[which(in_span)[[1L]], , drop = FALSE])
  }
  ord <- order(rows$map_year_end, decreasing = TRUE, na.last = TRUE)
  rows[ord[[1L]], , drop = FALSE]
}

.fbs_drop_classify <- function(old_sum, new_sum, target_years, crosswalk) {
  if (nrow(old_sum) == 0L) {
    return(.fbs_drop_empty_dropouts())
  }
  n_target <- length(target_years)
  idx <- match(old_sum$area_code, new_sum$area_code)
  new_ny <- dplyr::coalesce(new_sum$new_target_years[idx], 0L)
  new_fish_ny <- dplyr::coalesce(new_sum$new_fish_years[idx], 0L)
  new_nf_ny <- dplyr::coalesce(new_sum$new_nonfish_years[idx], 0L)
  new_min <- new_sum$new_min_year[idx]
  new_max <- new_sum$new_max_year[idx]

  cw <- .fbs_drop_polity_lookup(
    old_sum$area_code,
    old_sum$old_max_year,
    min(target_years),
    crosswalk
  )
  kind <- rep(NA_character_, nrow(old_sum))
  kind[old_sum$old_nonfish_years > 0L & new_nf_ny < new_ny] <-
    "nonfish_only_dropout"
  kind[old_sum$old_fish_years > 0L & new_fish_ny < new_ny] <-
    "fish_only_dropout"
  kind[new_ny > 0L & new_ny < n_target] <- "tail_dropout"
  kind[new_ny == 0L & cw$polity_active_in_target] <- "complete_dropout"
  kind[new_ny == 0L & !cw$polity_active_in_target] <- "dissolved_polity"
  keep <- !is.na(kind)
  if (!any(keep)) {
    return(.fbs_drop_empty_dropouts())
  }
  out <- tibble::tibble(
    area_code = old_sum$area_code[keep],
    area_name = dplyr::coalesce(
      old_sum$area_name[keep],
      new_sum$area_name[idx[keep]],
      cw$crosswalk_name[keep]
    ),
    polity_code = cw$polity_code[keep],
    polity_active_in_target = cw$polity_active_in_target[keep],
    dropout_kind = kind[keep],
    old_years = old_sum$old_years[keep],
    old_max_year = old_sum$old_max_year[keep],
    old_fish_years = old_sum$old_fish_years[keep],
    new_target_years = new_ny[keep],
    new_fish_years = new_fish_ny[keep],
    new_min_year = new_min[keep],
    new_max_year = new_max[keep],
    missing_target_years = as.integer(n_target - new_ny[keep]),
    old_fish_prod_kt_yr = old_sum$old_fish_prod_kt_yr[keep],
    old_fish_food_kt_yr = old_sum$old_fish_food_kt_yr[keep],
    old_nonfish_food_kt_yr = old_sum$old_nonfish_food_kt_yr[keep]
  )
  dplyr::arrange(out, .data$dropout_kind, .data$area_code)
}

.fbs_drop_late_starts <- function(old_sum, new_sum, target_years, crosswalk) {
  n_target <- length(target_years)
  keep <- !(new_sum$area_code %in% old_sum$area_code) &
    new_sum$new_target_years > 0L &
    new_sum$new_target_years < n_target
  if (!any(keep)) {
    return(.fbs_drop_empty_late())
  }
  sub <- new_sum[keep, , drop = FALSE]
  cw <- .fbs_drop_polity_lookup(
    sub$area_code,
    sub$new_max_year,
    min(target_years),
    crosswalk
  )
  tibble::tibble(
    area_code = sub$area_code,
    area_name = dplyr::coalesce(sub$area_name, cw$crosswalk_name),
    polity_code = cw$polity_code,
    new_min_year = sub$new_min_year,
    new_max_year = sub$new_max_year,
    new_target_years = sub$new_target_years,
    missing_target_years = as.integer(n_target - sub$new_target_years),
    new_fish_years = sub$new_fish_years
  ) |>
    dplyr::arrange(.data$new_min_year, .data$area_code)
}

.fbs_drop_vintage_diff <- function(
  new_sum,
  candidate_new,
  target_years,
  fish_codes,
  crosswalk
) {
  if (is.null(candidate_new)) {
    return(.fbs_drop_empty_vdiff())
  }
  cand_norm <- .fbs_drop_prepare(candidate_new, target_years)
  cand_sum <- .fbs_drop_summarise_new(cand_norm, fish_codes)
  codes <- sort(unique(c(new_sum$area_code, cand_sum$area_code)))
  if (length(codes) == 0L) {
    return(.fbs_drop_empty_vdiff())
  }
  b_idx <- match(codes, new_sum$area_code)
  c_idx <- match(codes, cand_sum$area_code)
  b_ny <- dplyr::coalesce(new_sum$new_target_years[b_idx], 0L)
  c_ny <- dplyr::coalesce(cand_sum$new_target_years[c_idx], 0L)
  change <- rep(NA_character_, length(codes))
  change[b_ny == 0L & c_ny > 0L] <- "added_in_candidate"
  change[b_ny > 0L & c_ny == 0L] <- "removed_in_candidate"
  keep <- !is.na(change)
  if (!any(keep)) {
    return(.fbs_drop_empty_vdiff())
  }
  ref_yr <- dplyr::coalesce(
    cand_sum$new_max_year[c_idx[keep]],
    new_sum$new_max_year[b_idx[keep]]
  )
  cw <- .fbs_drop_polity_lookup(
    codes[keep],
    ref_yr,
    min(target_years),
    crosswalk
  )
  tibble::tibble(
    area_code = codes[keep],
    area_name = dplyr::coalesce(
      cand_sum$area_name[c_idx[keep]],
      new_sum$area_name[b_idx[keep]],
      cw$crosswalk_name
    ),
    polity_code = cw$polity_code,
    change_kind = change[keep],
    base_target_years = b_ny[keep],
    candidate_target_years = c_ny[keep],
    base_fish_years = dplyr::coalesce(new_sum$new_fish_years[b_idx[keep]], 0L),
    candidate_fish_years = dplyr::coalesce(
      cand_sum$new_fish_years[c_idx[keep]],
      0L
    )
  ) |>
    dplyr::arrange(.data$change_kind, .data$area_code)
}

.fbs_drop_summary <- function(
  old_sum,
  new_sum,
  dropouts,
  late_starts,
  vintage_diff
) {
  tibble::tibble(
    n_old_overlap_areas = nrow(old_sum),
    n_new_target_areas = nrow(new_sum),
    n_complete_dropouts = sum(dropouts$dropout_kind == "complete_dropout"),
    n_dissolved_polities = sum(dropouts$dropout_kind == "dissolved_polity"),
    n_tail_dropouts = sum(dropouts$dropout_kind == "tail_dropout"),
    n_fish_only_dropouts = sum(dropouts$dropout_kind == "fish_only_dropout"),
    n_nonfish_only_dropouts = sum(
      dropouts$dropout_kind == "nonfish_only_dropout"
    ),
    n_late_starts = nrow(late_starts),
    n_candidate_added = sum(vintage_diff$change_kind == "added_in_candidate"),
    n_candidate_removed = sum(
      vintage_diff$change_kind == "removed_in_candidate"
    )
  )
}

.fbs_drop_empty_old <- function() {
  tibble::tibble(
    area_code = integer(),
    area_name = character(),
    old_years = integer(),
    old_max_year = integer(),
    old_fish_years = integer(),
    old_nonfish_years = integer(),
    old_fish_prod_kt_yr = numeric(),
    old_fish_food_kt_yr = numeric(),
    old_nonfish_food_kt_yr = numeric()
  )
}

.fbs_drop_empty_new <- function() {
  tibble::tibble(
    area_code = integer(),
    area_name = character(),
    new_target_years = integer(),
    new_min_year = integer(),
    new_max_year = integer(),
    new_fish_years = integer(),
    new_nonfish_years = integer()
  )
}

.fbs_drop_empty_dropouts <- function() {
  tibble::tibble(
    area_code = integer(),
    area_name = character(),
    polity_code = character(),
    polity_active_in_target = logical(),
    dropout_kind = character(),
    old_years = integer(),
    old_max_year = integer(),
    old_fish_years = integer(),
    new_target_years = integer(),
    new_fish_years = integer(),
    new_min_year = integer(),
    new_max_year = integer(),
    missing_target_years = integer(),
    old_fish_prod_kt_yr = numeric(),
    old_fish_food_kt_yr = numeric(),
    old_nonfish_food_kt_yr = numeric()
  )
}

.fbs_drop_empty_late <- function() {
  tibble::tibble(
    area_code = integer(),
    area_name = character(),
    polity_code = character(),
    new_min_year = integer(),
    new_max_year = integer(),
    new_target_years = integer(),
    missing_target_years = integer(),
    new_fish_years = integer()
  )
}

.fbs_drop_empty_vdiff <- function() {
  tibble::tibble(
    area_code = integer(),
    area_name = character(),
    polity_code = character(),
    change_kind = character(),
    base_target_years = integer(),
    candidate_target_years = integer(),
    base_fish_years = integer(),
    candidate_fish_years = integer()
  )
}
