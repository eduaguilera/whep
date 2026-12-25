#' Get area names from area codes
#'
#' @description
#' Add a new column to an existing tibble with the corresponding name
#' for each code. The codes are assumed to be from those defined by
#' the `FABIO` model, which them themselves come from `FAOSTAT` internal
#' codes. Equivalences with ISO 3166-1 numeric can be found in the
#' _Area Codes_ CSV from the zip file that can be downloaded from
#' [FAOSTAT](https://www.fao.org/faostat/en/#data/FBS). For year-scoped
#' territorial identities, see [add_polity_code()].
#'
#' @param table The table that will be modified with a new column.
#' @param code_column The name of the column in `table` containing the codes.
#' @param name_column The name of the output column containing the names.
#'
#' @returns A tibble with all the contents of `table` and an extra column
#' named `name_column`, which contains the names. If there is no name match,
#' an `NA` is included.
#'
#' @export
#'
#' @examples
#' table <- tibble::tibble(area_code = c(1, 2, 4444, 3))
#'
#' add_area_name(table)
#'
#' table |>
#'   dplyr::rename(my_area_code = area_code) |>
#'   add_area_name(code_column = "my_area_code")
#'
#' add_area_name(table, name_column = "my_custom_name")
add_area_name <- function(
  table,
  code_column = "area_code",
  name_column = "area_name"
) {
  key_col <- .resolve_polity_key(table, code_column)
  lkp <- .cached_polities_lookup(key_col, by_name = FALSE)
  out <- .try_attach_code_lookup(
    table,
    code_column,
    name_column,
    lkp$keys,
    lkp$vals,
    lkp$keys_unique
  )
  if (!is.null(out)) {
    return(out)
  }
  polities <- .get_polities(
    name_column,
    code_column,
    join_column = code_column,
    table = table
  )
  dplyr::left_join(table, polities, {{ code_column }})
}

#' Get area codes from area names
#'
#' @description
#' Add a new column to an existing tibble with the corresponding code
#' for each name. The codes are assumed to be from those defined by
#' the `FABIO` model.
#'
#' @param table The table that will be modified with a new column.
#' @param code_column The name of the output column containing the codes.
#' @param name_column The name of the column in `table` containing the names.
#'
#' @returns A tibble with all the contents of `table` and an extra column
#' named `code_column`, which contains the codes. If there is no code match,
#' an `NA` is included.
#'
#' @export
#'
#' @examples
#' table <- tibble::tibble(
#'   area_name = c("Armenia", "Afghanistan", "Dummy Country", "Albania")
#' )
#'
#' add_area_code(table)
#'
#' table |>
#'   dplyr::rename(my_area_name = area_name) |>
#'   add_area_code(name_column = "my_area_name")
#'
#' add_area_code(table, code_column = "my_custom_code")
add_area_code <- function(
  table,
  name_column = "area_name",
  code_column = "area_code"
) {
  lkp <- .cached_polities_lookup("area_code", by_name = TRUE)
  out <- .try_attach_code_lookup(
    table,
    name_column,
    code_column,
    lkp$keys,
    lkp$vals,
    lkp$keys_unique
  )
  if (!is.null(out)) {
    return(out)
  }
  polities <- .get_polities(
    name_column,
    code_column,
    join_column = name_column
  )
  dplyr::left_join(table, polities, {{ name_column }})
}

#' Get commodity balance sheet item names from item codes
#'
#' @description
#' Add a new column to an existing tibble with the corresponding name
#' for each commodity balance sheet item code. The codes are assumed to be
#' from those defined by FAOSTAT.
#'
#' @param table The table that will be modified with a new column.
#' @param code_column The name of the column in `table` containing the codes.
#' @param name_column The name of the output column containing the names.
#'
#' @returns A tibble with all the contents of `table` and an extra column
#' named `name_column`, which contains the names. If there is no name match,
#' an `NA` is included.
#'
#' @export
#'
#' @examples
#' table <- tibble::tibble(item_cbs_code = c(2559, 2744, 9876))
#' add_item_cbs_name(table)
#'
#' table |>
#'   dplyr::rename(my_item_cbs_code = item_cbs_code) |>
#'   add_item_cbs_name(code_column = "my_item_cbs_code")
#'
#' add_item_cbs_name(table, name_column = "my_custom_name")
add_item_cbs_name <- function(
  table,
  code_column = "item_cbs_code",
  name_column = "item_cbs_name"
) {
  lkp <- .cached_cbs_lookup()
  out <- .try_attach_code_lookup(
    table,
    code_column,
    name_column,
    lkp$code,
    lkp$name,
    TRUE
  )
  if (!is.null(out)) {
    return(out)
  }
  items <- .get_cbs_items(name_column, code_column)
  dplyr::left_join(table, items, {{ code_column }})
}

#' Get commodity balance sheet item codes from item names
#'
#' @description
#' Add a new column to an existing tibble with the corresponding code
#' for each commodity balance sheet item name. The codes are assumed to be
#' from those defined by FAOSTAT.
#'
#' @param table The table that will be modified with a new column.
#' @param code_column The name of the output column containing the codes.
#' @param name_column The name of the column in `table` containing the names.
#'
#' @returns A tibble with all the contents of `table` and an extra column
#' named `code_column`, which contains the codes. If there is no code match,
#' an `NA` is included.
#'
#' @export
#'
#' @examples
#' table <- tibble::tibble(
#'   item_cbs_name = c("Cottonseed", "Eggs", "Dummy Item")
#' )
#' add_item_cbs_code(table)
#'
#' table |>
#'   dplyr::rename(my_item_cbs_name = item_cbs_name) |>
#'   add_item_cbs_code(name_column = "my_item_cbs_name")
#'
#' add_item_cbs_code(table, code_column = "my_custom_code")
add_item_cbs_code <- function(
  table,
  name_column = "item_cbs_name",
  code_column = "item_cbs_code"
) {
  lkp <- .cached_cbs_lookup()
  out <- .try_attach_code_lookup(
    table,
    name_column,
    code_column,
    lkp$name,
    lkp$code,
    lkp$name_unique
  )
  if (!is.null(out)) {
    return(out)
  }
  items <- .get_cbs_items(name_column, code_column)
  dplyr::left_join(table, items, {{ name_column }})
}

#' Get production item names from item codes
#'
#' @description
#' Add a new column to an existing tibble with the corresponding name
#' for each production item code. The codes are assumed to be from those
#' defined by FAOSTAT.
#'
#' @param table The table that will be modified with a new column.
#' @param code_column The name of the column in `table` containing the codes.
#' @param name_column The name of the output column containing the names.
#'
#' @returns A tibble with all the contents of `table` and an extra column
#' named `name_column`, which contains the names. If there is no name match,
#' an `NA` is included.
#'
#' @export
#'
#' @examples
#' table <- tibble::tibble(item_prod_code = c(27, 358, 12345))
#' add_item_prod_name(table)
#'
#' table |>
#'   dplyr::rename(my_item_prod_code = item_prod_code) |>
#'   add_item_prod_name(code_column = "my_item_prod_code")
#'
#' add_item_prod_name(table, name_column = "my_custom_name")
add_item_prod_name <- function(
  table,
  code_column = "item_prod_code",
  name_column = "item_prod_name"
) {
  lkp <- .cached_prod_lookup()
  out <- .try_attach_code_lookup(
    table,
    code_column,
    name_column,
    lkp$code,
    lkp$name,
    TRUE
  )
  if (!is.null(out)) {
    return(out)
  }
  items <- .get_prod_items(name_column, code_column)
  dplyr::left_join(table, items, {{ code_column }})
}

#' Get production item codes from item names
#'
#' @description
#' Add a new column to an existing tibble with the corresponding code
#' for each production item name. The codes are assumed to be from those
#' defined by FAOSTAT.
#'
#' @param table The table that will be modified with a new column.
#' @param code_column The name of the output column containing the codes.
#' @param name_column The name of the column in `table` containing the names.
#'
#' @returns A tibble with all the contents of `table` and an extra column
#' named `code_column`, which contains the codes. If there is no code match,
#' an `NA` is included.
#'
#' @export
#'
#' @examples
#' table <- tibble::tibble(
#'   item_prod_name = c("Rice", "Cabbages", "Dummy Item")
#' )
#' add_item_prod_code(table)
#'
#' table |>
#'   dplyr::rename(my_item_prod_name = item_prod_name) |>
#'   add_item_prod_code(name_column = "my_item_prod_name")
#'
#' add_item_prod_code(table, code_column = "my_custom_code")
add_item_prod_code <- function(
  table,
  name_column = "item_prod_name",
  code_column = "item_prod_code"
) {
  lkp <- .cached_prod_lookup()
  out <- .try_attach_code_lookup(
    table,
    name_column,
    code_column,
    lkp$name,
    lkp$code,
    lkp$name_unique
  )
  if (!is.null(out)) {
    return(out)
  }
  items <- .get_prod_items(name_column, code_column)
  dplyr::left_join(table, items, {{ name_column }})
}

#' Get polity names from polity codes
#'
#' @description
#' Attach the canonical WHEP polity name from [polities] to a tibble keyed on
#' `polity_code` (or a custom polity-code column such as
#' `reporting_polity_code`). Unmatched codes receive `NA_character_`.
#'
#' @param df A data frame carrying a polity-code column.
#' @param polity_col Unquoted (or quoted) name of the column in `df` containing
#'   WHEP polity codes. Defaults to `polity_code`.
#' @param name_col Character string giving the name of the output column for
#'   polity names. Defaults to `"polity_name"`.
#'
#' @returns `df` with an additional column named `name_col` carrying polity
#'   names from [polities].
#'
#' @seealso [polities], [add_polity_region()], [add_polity_code()].
#' @export
#'
#' @examples
#' df <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "FRA-1919-2025", "UNKNOWN-1900-2000")
#' )
#' add_polity_name(df)
#'
#' df |>
#'   dplyr::rename(reporting_polity_code = polity_code) |>
#'   add_polity_name(
#'     polity_col = reporting_polity_code,
#'     name_col = "reporting_polity_name"
#'   )
add_polity_name <- function(
  df,
  polity_col = polity_code,
  name_col = "polity_name"
) {
  polity_col_name <- .resolve_polity_col_name(df, {{ polity_col }})
  if (!rlang::is_string(name_col) || !nzchar(name_col)) {
    cli::cli_abort(
      "{.arg name_col} must be a non-empty single character string."
    )
  }

  codes <- .subset2(whep::polities, "polity_code")
  names_vec <- .subset2(whep::polities, "polity_name")
  key_vec <- df[[polity_col_name]]
  if (!is.character(key_vec)) {
    key_vec <- as.character(key_vec)
  }
  idx <- match(key_vec, codes, incomparables = NA_character_)
  if (data.table::is.data.table(df)) {
    df <- data.table::copy(df)
  }
  df[[name_col]] <- names_vec[idx]
  df
}

#' Get regional and supranational groupings from polity codes
#'
#' @description
#' Attach selected regional and supranational grouping columns from
#' [polity_regions] to a tibble keyed on `polity_code` (or a custom polity-code
#' column such as `reporting_polity_code`). Unmatched codes receive `NA`.
#'
#' @param df A data frame carrying a polity-code column.
#' @param cols Character vector of regional grouping columns to attach from
#'   [polity_regions]. Allowed values are `"continent"`, `"region"`,
#'   `"region_krausmann"`, `"region_hanpp"`, `"region_un_sub"`, `"adb_region"`,
#'   `"eu27"`, `"food_loss_region"`, `"gleam_region"`, and `"emep_core"`.
#'   Defaults to
#'   `c("region", "region_krausmann", "region_hanpp", "region_un_sub", "eu27")`.
#' @param polity_col Unquoted (or quoted) name of the column in `df` containing
#'   WHEP polity codes. Defaults to `polity_code`.
#'
#' @returns `df` with the requested grouping columns from [polity_regions]
#'   joined on `polity_col`.
#'
#' @seealso [polity_regions], [add_polity_name()], [add_polity_code()].
#' @export
#'
#' @examples
#' df <- tibble::tibble(
#'   polity_code = c("ESP-1800-2025", "BRA-1909-2025", "UNKNOWN-1900-2000")
#' )
#' add_polity_region(df)
#' add_polity_region(df, cols = c("region", "food_loss_region", "emep_core"))
add_polity_region <- function(
  df,
  cols = c(
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "eu27"
  ),
  polity_col = polity_code
) {
  cols <- rlang::arg_match(
    cols,
    values = .polity_region_cols(),
    multiple = TRUE
  )
  polity_col_name <- .resolve_polity_col_name(df, {{ polity_col }})

  pr <- whep::polity_regions
  key_vec <- df[[polity_col_name]]
  if (!is.character(key_vec)) {
    key_vec <- as.character(key_vec)
  }
  idx <- match(
    key_vec,
    .subset2(pr, "polity_code"),
    incomparables = NA_character_
  )
  if (data.table::is.data.table(df)) {
    df <- data.table::copy(df)
  }
  for (col in cols) {
    df[[col]] <- .subset2(pr, col)[idx]
  }
  df
}

.code_names_cache <- new.env(parent = emptyenv())

.try_attach_code_lookup <- function(
  table,
  key_col,
  out_col,
  lkp_keys,
  lkp_vals,
  keys_unique
) {
  if (
    !is.data.frame(table) ||
      !rlang::is_string(key_col) ||
      !rlang::is_string(out_col) ||
      !keys_unique ||
      !(key_col %in% names(table)) ||
      (out_col %in% names(table))
  ) {
    return(NULL)
  }
  x_key <- table[[key_col]]
  both_char <- is.character(x_key) && is.character(lkp_keys)
  both_num <- (is.integer(x_key) || is.double(x_key)) &&
    (is.integer(lkp_keys) || is.double(lkp_keys))
  if (!both_char && !both_num) {
    return(NULL)
  }
  promote_dbl <- both_num && is.integer(x_key) && is.double(lkp_keys)
  idx <- if (anyNA(lkp_keys)) {
    match(x_key, lkp_keys)
  } else {
    match(x_key, lkp_keys, incomparables = NA)
  }
  vals <- lkp_vals[idx]
  if (data.table::is.data.table(table)) {
    out <- data.table::copy(table)
    if (promote_dbl) {
      data.table::set(out, j = key_col, value = as.double(x_key))
    }
    data.table::set(out, j = out_col, value = vals)
    return(out)
  }
  if (promote_dbl) {
    table[[key_col]] <- as.double(x_key)
  }
  table[[out_col]] <- vals
  table
}

.cached_polities_lookup <- function(key_column, by_name) {
  cw <- whep::polity_area_crosswalk
  cur_fn <- .current_area_lookup
  if (
    !identical(.code_names_cache$cw, cw) ||
      !identical(.code_names_cache$cur_fn, cur_fn)
  ) {
    base <- cur_fn(include_unmapped = TRUE)
    data.table::setorderv(
      base,
      c("polity_end_year", "polity_start_year", "area_code"),
      order = c(-1L, -1L, -1L),
      na.last = TRUE
    )
    nm_all <- base[["area_name"]]
    ac_all <- base[["area_code"]]
    iso_all <- base[["area_iso3c"]]

    ok_ac <- !is.na(ac_all)
    ac_v <- ac_all[ok_ac]
    nm_ac <- nm_all[ok_ac]
    u_ac <- !duplicated(ac_v)
    u_nm <- !duplicated(nm_ac)

    ok_iso <- !is.na(iso_all)
    iso_v <- iso_all[ok_iso]
    nm_iso <- nm_all[ok_iso]
    u_iso <- !duplicated(iso_v)

    .code_names_cache$cw <- cw
    .code_names_cache$cur_fn <- cur_fn
    .code_names_cache$pol_by_code <- list(
      keys = ac_v[u_ac],
      vals = nm_ac[u_ac],
      keys_unique = TRUE
    )
    .code_names_cache$pol_by_code_chr <- list(
      keys = as.character(ac_v[u_ac]),
      vals = nm_ac[u_ac],
      keys_unique = TRUE
    )
    .code_names_cache$pol_by_iso <- list(
      keys = iso_v[u_iso],
      vals = nm_iso[u_iso],
      keys_unique = TRUE
    )
    .code_names_cache$pol_by_name <- list(
      keys = nm_ac[u_nm],
      vals = ac_v[u_nm],
      keys_unique = TRUE
    )
  }
  if (by_name) {
    return(.code_names_cache$pol_by_name)
  }
  if (identical(key_column, "area_iso3c")) {
    return(.code_names_cache$pol_by_iso)
  }
  if (identical(key_column, "area_code_chr")) {
    return(.code_names_cache$pol_by_code_chr)
  }
  .code_names_cache$pol_by_code
}

.cached_cbs_lookup <- function() {
  src <- whep::items_cbs
  if (!identical(.code_names_cache$cbs, src)) {
    codes <- src[["item_cbs_code"]]
    nms <- src[["item_cbs_name"]]
    keep <- !duplicated(codes)
    codes_u <- codes[keep]
    nms_u <- nms[keep]
    .code_names_cache$cbs <- src
    .code_names_cache$cbs_lkp <- list(
      code = codes_u,
      name = nms_u,
      name_unique = !anyDuplicated(nms_u)
    )
  }
  .code_names_cache$cbs_lkp
}

.cached_prod_lookup <- function() {
  src <- whep::items_prod
  if (!identical(.code_names_cache$prod, src)) {
    codes <- src[["item_prod_code"]]
    nms <- src[["item_prod_name"]]
    keep <- !duplicated(codes)
    codes_u <- codes[keep]
    nms_u <- nms[keep]
    .code_names_cache$prod <- src
    .code_names_cache$prod_lkp <- list(
      code = codes_u,
      name = nms_u,
      name_unique = !anyDuplicated(nms_u)
    )
  }
  .code_names_cache$prod_lkp
}

.get_polities <- function(name_column, code_column, join_column, table = NULL) {
  key_column <- .resolve_polity_key(table, code_column)
  by_name <- identical(join_column, name_column) &&
    !identical(join_column, code_column)
  lkp <- .cached_polities_lookup(key_column, by_name = by_name)
  cols <- if (by_name) {
    stats::setNames(list(lkp$keys, lkp$vals), c(name_column, code_column))
  } else {
    stats::setNames(list(lkp$vals, lkp$keys), c(name_column, code_column))
  }
  tibble::new_tibble(cols, nrow = length(lkp$keys))
}

.resolve_polity_key <- function(table, code_column) {
  if (is.null(table) || !rlang::has_name(table, code_column)) {
    return("area_code")
  }

  codes <- table[[code_column]]

  if (!is.character(codes)) {
    return("area_code")
  }

  n <- length(codes)
  if (n == 0L) {
    return("area_iso3c")
  }

  # Fast check on a small prefix before scanning the full column: ISO3 vectors
  # fail the numeric regex on the very first non-NA entry.
  head_vals <- codes[seq_len(min(n, 64L))]
  head_vals <- head_vals[!is.na(head_vals)]
  if (length(head_vals) > 0L && !all(grepl("^[0-9]+$", head_vals))) {
    return("area_iso3c")
  }

  u <- unique(codes)
  u <- u[!is.na(u)]

  if (length(u) == 0L) {
    return("area_iso3c")
  }

  if (all(grepl("^[0-9]+$", u))) {
    return("area_code_chr")
  }

  "area_iso3c"
}

.get_cbs_items <- function(name_column, code_column) {
  lkp <- .cached_cbs_lookup()
  tibble::new_tibble(
    stats::setNames(list(lkp$name, lkp$code), c(name_column, code_column)),
    nrow = length(lkp$code)
  )
}

.get_prod_items <- function(name_column, code_column) {
  lkp <- .cached_prod_lookup()
  tibble::new_tibble(
    stats::setNames(list(lkp$name, lkp$code), c(name_column, code_column)),
    nrow = length(lkp$code)
  )
}

.polity_region_cols <- function() {
  c(
    "continent",
    "region",
    "region_krausmann",
    "region_hanpp",
    "region_un_sub",
    "adb_region",
    "eu27",
    "food_loss_region",
    "gleam_region",
    "emep_core"
  )
}

.resolve_polity_col_name <- function(df, polity_col) {
  if (!is.data.frame(df)) {
    cli::cli_abort("{.arg df} must be a data frame.")
  }
  quo <- rlang::enquo(polity_col)
  col_name <- tryCatch(
    rlang::as_name(quo),
    error = function(cnd) {
      cli::cli_abort(
        "{.arg polity_col} must be a column name (unquoted or string)."
      )
    }
  )
  if (!rlang::has_name(df, col_name)) {
    cli::cli_abort(
      "Column {.field {col_name}} not found in {.arg df}.",
      class = "whep_missing_column"
    )
  }
  col_name
}
