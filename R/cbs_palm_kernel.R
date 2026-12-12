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
    data <- .extract_cb(pin_alias, years = years, keep_members = TRUE)
  }
  # Retain a private copy: filtering or filling must not mutate the caller's
  # cached production object. Query provenance records even an empty read.
  .filter_years(data.table::copy(data), years) |>
    tibble::as_tibble()
}

.cbs_palm_coverage <- function(inputs, method) {
  support <- inputs$palm_support
  if (is.null(support)) {
    return(inputs)
  }
  queries <- purrr::map(support, \(data) {
    list(query = attr(data, "cbs_extract_query"), rows_read = nrow(data))
  })
  support <- .cbs_coverage_inputs(support, method)
  inputs$palm_support <- support
  attr(inputs, "palm_kernel_support") <- list(
    sources = queries,
    rows_used = purrr::map_int(support, nrow),
    coverage_log = attr(support, "coverage_log")
  )
  inputs
}

.fix_palm_kernels <- function(inputs) {
  inputs <- inputs$palm_support %||% inputs
  pk <- dplyr::bind_rows(
    inputs$fbs_old |>
      dplyr::mutate(source = "FAOSTAT_FBS_Old"),
    inputs$fbs_new |>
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
      .by = c("area", "area_code"),
      verbose = FALSE
    ) |>
    dplyr::rename(processing = Palm_kernels) |>
    dplyr::select(year, area, area_code, processing) |>
    dplyr::mutate(
      item_cbs = "Palm kernels",
      item_cbs_code = 2562,
      unit = "tonnes"
    ) |>
    .fill_palm_kernel_destinies(inputs$fbs_old) |>
    dplyr::filter(year > 2013, !is.na(value)) |>
    .add_palm_kernel_ds()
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
      by = c("year", "area", "area_code", "item_cbs", "item_cbs_code", "unit")
    ) |>
    fill_proxy_growth(
      value_col = food,
      proxy_col = "processing",
      time_col = year,
      .by = c("area", "area_code"),
      verbose = FALSE
    ) |>
    fill_proxy_growth(
      value_col = other_uses,
      proxy_col = "processing",
      time_col = year,
      .by = c("area", "area_code"),
      verbose = FALSE
    ) |>
    dplyr::select(
      year,
      area,
      area_code,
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
          area,
          area_code,
          item_cbs,
          item_cbs_code,
          unit
        )
      ) |>
      dplyr::mutate(element = "domestic_supply")
  )
}
