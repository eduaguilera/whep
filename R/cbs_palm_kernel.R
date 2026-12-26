# The palm-kernel estimator uses the last available old-vintage observations,
# followed by the new vintage's annual oil-production growth (whep#1624).
# A production build's incidental year margin cannot define that support.
# The 2013/2014 boundary below is the existing `.fix_palm_kernels()`
# vintage boundary; it does not truncate the earlier old-vintage anchors.
.cbs_palm_support <- function(inputs, years) {
  yrs <- years[!is.na(years)]
  if (length(yrs) == 0L || max(yrs) <= 2013L) {
    return(NULL)
  }
  max_yr <- as.integer(max(yrs))
  list(
    fbs_old = .cbs_palm_source(inputs$fbs_old, "faostat-fbs-old", NULL),
    fbs_new = .cbs_palm_source(
      inputs$fbs_new,
      "faostat-fbs-new",
      seq.int(2014L, max_yr)
    )
  )
}

.cbs_palm_item_codes <- function() {
  c(2562L, 2576L)
}

.cbs_palm_item_names <- function() {
  c("Palm kernels", "Palmkernel Oil")
}

.cbs_palm_source <- function(data, pin_alias, years) {
  query <- attr(data, "cbs_extract_query")
  full_old_span <- identical(pin_alias, "faostat-fbs-old") &&
    is.null(years) &&
    !is.null(query$years) &&
    all(1961L:2013L %in% query$years)
  covered <- !is.null(query) &&
    identical(query$pin_alias, pin_alias) &&
    is.null(query$elements) &&
    (isTRUE(query$all_years) ||
      full_old_span ||
      (!is.null(years) && all(years %in% query$years)))
  if (!covered) {
    data <- .extract_cb(
      pin_alias,
      years = years,
      item_codes = .cbs_palm_item_codes()
    )
  }
  # Subset palm items without mutating or deep-copying the caller's full
  # extract. Query provenance records even an empty read.
  q_attr <- attr(data, "cbs_extract_query")
  dt <- if (data.table::is.data.table(data)) {
    data
  } else {
    data.table::as.data.table(data)
  }
  n_rows <- nrow(dt)
  keep <- rep.int(TRUE, n_rows)
  if (n_rows > 0L) {
    if ("item_cbs_code" %in% names(dt)) {
      keep <- keep &
        (suppressWarnings(as.integer(dt[["item_cbs_code"]])) %in%
          .cbs_palm_item_codes())
    } else if ("item_cbs" %in% names(dt)) {
      keep <- keep & (dt[["item_cbs"]] %in% .cbs_palm_item_names())
    }
    if (!is.null(years) && "year" %in% names(dt)) {
      keep <- keep & (dt[["year"]] %in% years)
    }
  }
  sub <- dt[keep]
  out <- tibble::new_tibble(.subset(sub, seq_along(sub)), nrow = nrow(sub))
  attr(out, "cbs_extract_query") <- q_attr
  whep_carry_access(out, data)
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
  keep <- c(
    "year",
    "polity_code",
    "item_cbs",
    "item_cbs_code",
    "element",
    "value",
    "unit"
  )
  fbs_old <- .ensure_polity_key(inputs$fbs_old) |>
    dplyr::select(dplyr::any_of(keep)) |>
    dplyr::filter(year <= 2013L)
  fbs_new <- .ensure_polity_key(inputs$fbs_new) |>
    dplyr::select(dplyr::any_of(keep)) |>
    dplyr::filter(year > 2013L)
  pk <- dplyr::bind_rows(
    fbs_old |>
      dplyr::filter(
        (item_cbs == "Palm kernels" & element == "processing") |
          (item_cbs == "Palmkernel Oil" & element == "production")
      ),
    fbs_new |>
      dplyr::filter(
        item_cbs == "Palmkernel Oil" & element == "production"
      )
  ) |>
    dplyr::select(-dplyr::any_of(c("item_cbs_code", "element", "unit"))) |>
    dplyr::summarise(
      value = if (all(is.na(value))) NA_real_ else sum(value, na.rm = TRUE),
      .by = c(year, polity_code, item_cbs)
    ) |>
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

  out <- pk |>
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
    .fill_palm_kernel_destinies(fbs_old) |>
    dplyr::filter(year > 2013, !is.na(value)) |>
    .add_palm_kernel_ds()
  whep_carry_access(out, inputs$fbs_old, inputs$fbs_new)
}

.fill_palm_kernel_destinies <- function(pk, fbs_old) {
  destinies <- fbs_old |>
    dplyr::filter(
      item_cbs == "Palm kernels",
      element %in% c("food", "other_uses")
    ) |>
    dplyr::summarise(
      value = if (all(is.na(value))) NA_real_ else sum(value, na.rm = TRUE),
      .by = c(year, polity_code, element)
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
      by = c("year", "polity_code")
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
