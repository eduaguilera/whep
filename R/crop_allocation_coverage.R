# Source crop targets and spatial support are different contracts. A CBS group
# with one supported crop does not prove that all its components are supported
# (#599/#1002). Keep the supplied source/flag columns in the coverage report;
# an imputed area must not be relabelled as an observed one.
.crop_component_audit <- function(allocation, primary, mapping, groups = NULL) {
  required <- c("year", "item_prod_code", "unit", "value")
  if (is.null(primary) || !all(rlang::has_name(primary, required))) {
    return(tibble::tibble())
  }
  targets <- .crop_component_targets(primary, mapping)
  if (!is.null(groups)) {
    targets <- .crop_component_domain(targets, groups)
    if (nrow(targets) == 0L) {
      return(tibble::tibble())
    }
    scoped <- .crop_alloc_pair(targets, groups)
    geo_year <- c(.crop_alloc_key(scoped$table), "year")
    targets <- .nbrp_scope_targets_groups(
      scoped$table,
      scoped$reference,
      geo_year
    )
  }
  if (nrow(targets) == 0L) {
    return(tibble::tibble())
  }
  weights <- .crop_component_domain(allocation$weights, targets)
  paired <- .crop_alloc_pair(targets, weights)
  targets <- paired$table
  geo <- .crop_alloc_key(targets)
  keys <- c(geo, "year", "item_prod_code")
  ref <- paired$reference
  pos <- !is.na(ref$area_weight) & ref$area_weight > 0
  sup_dt <- unique(
    data.table::setDT(lapply(ref[keys], `[`, pos)),
    by = keys
  )
  t_dt <- data.table::setDT(as.list(targets[keys]))
  present <- !is.na(sup_dt[t_dt, on = keys, which = TRUE])
  grp_keys <- c(geo, "year", "item_cbs_code")
  g_dt <- data.table::setDT(c(
    as.list(targets[grp_keys]),
    list(.pres = as.integer(present))
  ))
  g_dt[, (".any_pres") := lapply(.SD, sum), by = grp_keys, .SDcols = ".pres"]
  has_any <- g_dt[[".any_pres"]] > 0L
  ms <- targets$mapping_status
  th <- targets$target_area_ha
  targets$component_present <- present
  targets$coverage_status <- data.table::fifelse(
    ms != "mapped",
    ms,
    data.table::fifelse(
      is.na(th),
      "missing_target",
      data.table::fifelse(
        !is.finite(th) | th < 0,
        "invalid_target",
        data.table::fifelse(
          present,
          "placed",
          data.table::fifelse(
            has_any,
            "missing_component",
            "whole_cbs_fallback"
          )
        )
      )
    )
  )
  targets
}

.nbrp_scope_targets_groups <- function(targets, groups, geo_year) {
  if (nrow(targets) == 0L || nrow(groups) == 0L) {
    return(targets[integer(0L), , drop = FALSE])
  }
  gy_ref <- unique(data.table::setDT(as.list(groups[geo_year])), by = geo_year)
  gy_tab <- data.table::setDT(as.list(targets[geo_year]))
  in_gy <- !is.na(gy_ref[gy_tab, on = geo_year, which = TRUE])
  if (!any(in_gy)) {
    return(targets[integer(0L), , drop = FALSE])
  }
  sub <- targets[in_gy, , drop = FALSE]
  req_cols <- c(geo_year, "item_cbs_code")
  req_ref <- unique(data.table::setDT(as.list(groups[req_cols])), by = req_cols)
  req_tab <- data.table::setDT(as.list(sub[req_cols]))
  is_req <- is.na(sub$item_cbs_code) |
    !is.na(req_ref[req_tab, on = req_cols, which = TRUE])
  sub[is_req, , drop = FALSE]
}

.crop_component_policies <- function() {
  c("error", "pool_missing", "legacy_pool")
}

.crop_component_structural <- function() {
  c(
    "missing_target",
    "invalid_target",
    "missing_mapping",
    "conflicting_mapping"
  )
}

.crop_component_check <- function(audit, policy) {
  policy <- rlang::arg_match(policy, .crop_component_policies())
  if (nrow(audit) == 0) {
    return("targets_unavailable")
  }
  structural <- .crop_component_structural()
  missing <- dplyr::filter(
    audit,
    .data$coverage_status %in% c("missing_component", structural)
  )
  if (nrow(missing) > 0) {
    if (policy == "pool_missing") {
      return(.crop_component_pool_missing(audit, missing, structural))
    }
    text <- c(
      "{nrow(missing)} crop component{?s} lack a consistent mapping, target or
       spatial support in the requested CBS inputs.",
      i = "Inspect {.field missing_components}; source flags and imputed
           targets are preserved. A conserved CBS total is not complete
           crop coverage.",
      i = "Resolve the crop support, use
           {.code data$component_policy = 'pool_missing'} to pool only
           {.val missing_component} gaps while still aborting on mapping and
           target faults, or explicitly request
           {.code data$component_policy = 'legacy_pool'} to retain the
           legacy mixture with this diagnostic."
    )
    if (policy == "error") {
      cli::cli_abort(
        text,
        class = "whep_crop_component_coverage",
        missing_components = missing,
        component_coverage = audit
      )
    }
    cli::cli_warn(
      text,
      class = "whep_crop_component_coverage",
      missing_components = missing,
      component_coverage = audit
    )
    return("legacy_pool")
  }
  if (any(audit$coverage_status == "whole_cbs_fallback")) {
    return("checked_with_fallback")
  }
  "supplied_targets_covered"
}

.crop_component_pool_missing <- function(audit, missing, structural) {
  faults <- dplyr::filter(missing, .data$coverage_status %in% structural)
  if (nrow(faults) > 0L) {
    n_faults <- nrow(faults)
    cli::cli_abort(
      c(
        "{cli::qty(n_faults)}{n_faults} crop component{?s} ha{?s/ve} a
         structural mapping or target fault that {.val pool_missing} refuses
         to pool.",
        i = "Inspect {.field missing_components}; {.val pool_missing} pools
             only {.val missing_component} spatial-support gaps and still
             aborts on missing/conflicting mappings and missing/invalid
             targets."
      ),
      class = "whep_crop_component_coverage",
      missing_components = faults,
      component_coverage = audit
    )
  }
  n_missing <- nrow(missing)
  missing_ha <- sum(missing$target_area_ha, na.rm = TRUE)
  valid_ha <- audit$target_area_ha[
    is.finite(audit$target_area_ha) & audit$target_area_ha > 0
  ]
  total_ha <- sum(valid_ha, na.rm = TRUE)
  share_pct <- if (is.finite(total_ha) && total_ha > 0) {
    signif(100 * missing_ha / total_ha, 3)
  } else {
    NA_real_
  }
  cli::cli_warn(
    c(
      "{cli::qty(n_missing)}{n_missing} crop component{?s} lack spatial
       support in partly represented CBS groups ({signif(missing_ha, 4)} ha,
       {share_pct}% of audited harvested area); pooling onto placed components
       of the same CBS group.",
      i = "Inspect {.field missing_components}; source flags and imputed
           targets are preserved. Structural mapping and target faults still
           abort under {.val pool_missing}."
    ),
    class = "whep_crop_component_coverage",
    missing_components = missing,
    component_coverage = audit
  )
  "pool_missing"
}


.crop_component_targets <- function(primary, mapping) {
  .crop_alloc_table_years(primary)
  primary |>
    ensure_columns(tibble::tibble(item_cbs_code = integer())) |>
    dplyr::filter(.data$unit == "ha", is.na(.data$value) | .data$value != 0) |>
    dplyr::rename(source_item_cbs_code = "item_cbs_code") |>
    dplyr::mutate(item_prod_code = as.integer(.data$item_prod_code)) |>
    dplyr::left_join(mapping, by = "item_prod_code") |>
    dplyr::mutate(
      mapping_status = dplyr::case_when(
        is.na(.data$item_cbs_code) ~ "missing_mapping",
        !is.na(.data$source_item_cbs_code) &
          .data$item_cbs_code != .data$source_item_cbs_code ~
          "conflicting_mapping",
        TRUE ~ "mapped"
      ),
      # The supplied CBS key scopes the diagnostic when its production key
      # is unknown. It does not invent a production-item mapping.
      item_cbs_code = dplyr::coalesce(
        .data$source_item_cbs_code,
        .data$item_cbs_code
      )
    ) |>
    dplyr::rename(target_area_ha = "value")
}

# Narrow candidate rows on polity identity and year before identity validation.
# Missing identities within this candidate domain remain errors.
.crop_component_domain <- function(table, reference) {
  .crop_alloc_table_years(table)
  .crop_alloc_table_years(reference)
  if (.crop_alloc_has_identity(table) && .crop_alloc_has_identity(reference)) {
    return(.crop_domain_match(
      table,
      reference,
      .crop_domain_polity_col(table),
      .crop_domain_polity_col(reference)
    ))
  }
  dplyr::semi_join(table, reference, by = "year")
}

.crop_domain_polity_col <- function(df) {
  if (rlang::has_name(df, "polity_code")) {
    return("polity_code")
  }
  "reporting_polity_code"
}

.crop_domain_match <- function(table, reference, table_col, ref_col) {
  if (nrow(table) == 0L || nrow(reference) == 0L) {
    return(table[integer(0L), , drop = FALSE])
  }
  t_year <- as.integer(table$year)
  r_year <- as.integer(reference$year)
  in_yr_idx <- which(t_year %in% unique(r_year))
  if (length(in_yr_idx) == 0L) {
    return(table[integer(0L), , drop = FALSE])
  }
  t_geo <- as.character(table[[table_col]][in_yr_idx])
  u_geo <- unique(t_geo)
  bad_u <- is.na(u_geo) | trimws(u_geo) == ""
  is_missing <- if (!any(bad_u)) {
    rep(FALSE, length(t_geo))
  } else {
    is.na(t_geo) | t_geo %in% u_geo[bad_u]
  }
  non_miss_pos <- which(!is_missing)
  matched_idx <- if (length(non_miss_pos) > 0L) {
    ref_dt <- unique(
      data.table::setDT(list(
        .k_geo = as.character(reference[[ref_col]]),
        .k_year = r_year
      )),
      by = c(".k_geo", ".k_year")
    )
    tab_dt <- data.table::setDT(list(
      .k_geo = t_geo[non_miss_pos],
      .k_year = t_year[in_yr_idx[non_miss_pos]]
    ))
    hit <- !is.na(ref_dt[tab_dt, on = c(".k_geo", ".k_year"), which = TRUE])
    in_yr_idx[non_miss_pos[hit]]
  } else {
    integer(0L)
  }
  # Retain missing/blank polity identities inside requested years so
  # `.crop_alloc_identity()` refuses them loudly rather than narrowing to zero.
  missing_idx <- in_yr_idx[is_missing]
  table[c(matched_idx, missing_idx), , drop = FALSE]
}
