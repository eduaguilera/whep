# The palm-kernel estimator uses the last available old-vintage observations,
# followed by the new vintage's annual oil-production growth (whep#1624).
# A production build's incidental year margin cannot define that support.
# The 2013/2014 boundary below is the existing `.fix_palm_kernels()`
# vintage boundary; it does not truncate the earlier old-vintage anchors.
.cbs_palm_support <- function(inputs, years) {
  if (max(years) <= 2013L) {
    return(NULL)
  }
  list(
    fbs_old = .cbs_palm_source(inputs$fbs_old, "faostat-fbs-old", NULL),
    fbs_new = .cbs_palm_source(
      inputs$fbs_new,
      "faostat-fbs-new",
      2014L:max(years)
    )
  )
}

.cbs_palm_source <- function(data, pin_alias, years) {
  query <- attr(data, "cbs_extract_query")
  covered <- !is.null(query) &&
    identical(query$pin_alias, pin_alias) &&
    is.null(query$elements) &&
    (isTRUE(query$all_years) ||
      (!is.null(years) && all(years %in% query$years)))
  if (!covered) {
    data <- .extract_cb(pin_alias, years = years)
  }
  # Retain a private copy: filtering or filling must not mutate the caller's
  # cached production object. Query provenance records even an empty read.
  .filter_years(data.table::copy(data), years) |>
    tibble::as_tibble()
}

.cbs_palm_coverage <- function(inputs) {
  support <- inputs$palm_support
  if (is.null(support)) {
    return(inputs)
  }
  queries <- purrr::map(support, \(data) {
    list(query = attr(data, "cbs_extract_query"), rows_read = nrow(data))
  })
  attr(inputs, "palm_kernel_support") <- list(
    sources = queries,
    rows_used = purrr::map_int(support, nrow)
  )
  inputs
}

.fix_palm_kernels <- function(inputs) {
  inputs <- inputs$palm_support %||% inputs
  boundary <- .pk_boundary_enter(inputs$fbs_old, inputs$fbs_new)
  pk <- dplyr::bind_rows(
    boundary$fbs_old |>
      dplyr::mutate(source = "FAOSTAT_FBS_Old"),
    boundary$fbs_new |>
      dplyr::mutate(source = "FAOSTAT_FBS_New") |>
      dplyr::filter(year > 2013)
  ) |>
    dplyr::filter(
      (item_cbs == "Palm kernels" &
        element == "processing" &
        source == "FAOSTAT_FBS_Old") |
        (item_cbs == "Palmkernel Oil" & element == "production")
    ) |>
    dplyr::select(-item_cbs_code, -element) |>
    tidyr::pivot_wider(
      names_from = item_cbs,
      values_from = value,
      values_fill = NA
    ) |>
    dplyr::rename_with(~ stringr::str_replace(., " ", "_"))

  if (!"Palm_kernels" %in% names(pk)) {
    pk$Palm_kernels <- NA_real_
  }
  if (!"Palmkernel_Oil" %in% names(pk)) {
    pk$Palmkernel_Oil <- NA_real_
  }

  pk |>
    fill_proxy_growth(
      value_col = Palm_kernels,
      proxy_col = "Palmkernel_Oil",
      time_col = year,
      .by = "polity_code",
      verbose = FALSE
    ) |>
    dplyr::rename(processing = Palm_kernels) |>
    dplyr::select(year, polity_code, processing) |>
    dplyr::mutate(
      item_cbs = "Palm kernels",
      item_cbs_code = 2562,
      unit = "tonnes"
    ) |>
    .fill_palm_kernel_destinies(boundary$fbs_old) |>
    dplyr::filter(year > 2013, !is.na(value)) |>
    .add_palm_kernel_ds() |>
    .pk_boundary_exit(boundary)
}

.fill_palm_kernel_destinies <- function(pk, fbs_old) {
  destinies <- fbs_old |>
    dplyr::filter(
      item_cbs == "Palm kernels",
      element %in% c("food", "other_uses")
    ) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value"
    )
  if (!"food" %in% names(destinies)) {
    destinies$food <- NA_real_
  }
  if (!"other_uses" %in% names(destinies)) {
    destinies$other_uses <- NA_real_
  }

  pk |>
    dplyr::left_join(
      destinies,
      by = c("year", "polity_code", "item_cbs", "item_cbs_code", "unit")
    ) |>
    fill_proxy_growth(
      value_col = food,
      proxy_col = "processing",
      time_col = year,
      .by = "polity_code",
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = other_uses,
      proxy_col = "processing",
      time_col = year,
      .by = "polity_code",
      verbose = FALSE
    ) |>
    dplyr::select(
      year,
      polity_code,
      item_cbs,
      item_cbs_code,
      unit,
      food,
      processing,
      other_uses
    ) |>
    tidyr::pivot_longer(
      food:other_uses,
      names_to = "element",
      values_to = "value"
    )
}

.add_palm_kernel_ds <- function(df) {
  dplyr::bind_rows(
    df,
    df |>
      dplyr::summarise(
        value = sum(value, na.rm = TRUE),
        .by = c(
          year,
          polity_code,
          item_cbs,
          item_cbs_code,
          unit
        )
      ) |>
      dplyr::mutate(element = "domestic_supply")
  )
}

.pk_is_legacy <- function(df) {
  is.data.frame(df) &&
    rlang::has_name(df, "area_code") &&
    !rlang::has_name(df, "polity_code")
}

.pk_resolve_polity <- function(df) {
  if (.pk_is_legacy(df)) {
    clean <- dplyr::select(df, -dplyr::any_of("reporting_polity_code"))
    out <- .ensure_polity_key(clean)
    missing <- is.na(out$polity_code) & !is.na(out$area_code)
    if (any(missing)) {
      out$polity_code[missing] <- paste0(
        "UNMAPPED_AREA_",
        as.integer(out$area_code[missing])
      )
    }
    return(out)
  }
  .ensure_polity_key(df)
}

.pk_boundary_enter <- function(fbs_old, fbs_new) {
  legacy <- .pk_is_legacy(fbs_old) || .pk_is_legacy(fbs_new)
  has_area <- rlang::has_name(fbs_old, "area") ||
    rlang::has_name(fbs_new, "area")
  old_pol <- .pk_resolve_polity(fbs_old)
  new_pol <- .pk_resolve_polity(fbs_new)
  drop_cols <- c(
    "area",
    "area_code",
    "polity_area_code",
    "reporting_polity_code",
    "reporting_polity_name",
    "reporting_polity_has_geometry"
  )
  map_cols <- c(
    "year",
    "polity_code",
    if (has_area) "area",
    if (legacy) "area_code"
  )
  area_map <- if (legacy || has_area) {
    dplyr::bind_rows(
      dplyr::select(new_pol, dplyr::any_of(map_cols)),
      dplyr::select(old_pol, dplyr::any_of(map_cols))
    ) |>
      dplyr::distinct(.data$year, .data$polity_code, .keep_all = TRUE)
  } else {
    NULL
  }
  list(
    fbs_old = dplyr::select(old_pol, -dplyr::any_of(drop_cols)),
    fbs_new = dplyr::select(new_pol, -dplyr::any_of(drop_cols)),
    legacy = legacy,
    has_area = has_area,
    map = area_map
  )
}

.pk_boundary_exit <- function(out, boundary) {
  if (!boundary$legacy && !boundary$has_area) {
    return(out)
  }
  joined <- dplyr::left_join(
    out,
    boundary$map,
    by = c("year", "polity_code"),
    relationship = "many-to-one"
  )
  geo_cols <- c(
    if (boundary$has_area) "area",
    if (boundary$legacy) "area_code" else "polity_code"
  )
  dplyr::select(
    joined,
    "year",
    dplyr::all_of(geo_cols),
    "item_cbs",
    "item_cbs_code",
    "unit",
    "element",
    "value"
  )
}
