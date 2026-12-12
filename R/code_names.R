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
  polities <- .get_polities(
    name_column,
    code_column,
    join_column = code_column,
    table = table
  )

  table |>
    dplyr::left_join(polities, {{ code_column }})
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
  polities <- .get_polities(
    name_column,
    code_column,
    join_column = name_column
  )

  table |>
    dplyr::left_join(polities, {{ name_column }})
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
  items <- .get_cbs_items(name_column, code_column)

  table |>
    dplyr::left_join(items, {{ code_column }})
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
  items <- .get_cbs_items(name_column, code_column)

  table |>
    dplyr::left_join(items, {{ name_column }})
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
  items <- .get_prod_items(name_column, code_column)

  table |>
    dplyr::left_join(items, {{ code_column }})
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
  items <- .get_prod_items(name_column, code_column)

  table |>
    dplyr::left_join(items, {{ name_column }})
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

  lookup <- tibble::tibble(
    polity_code = .subset2(whep::polities, "polity_code"),
    polity_name = .subset2(whep::polities, "polity_name")
  ) |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::distinct(.data$polity_code, .keep_all = TRUE)
  names(lookup)[2L] <- name_col

  dplyr::left_join(
    df,
    lookup,
    by = stats::setNames("polity_code", polity_col_name)
  )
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

  lookup <- whep::polity_regions |>
    dplyr::select(dplyr::all_of(c("polity_code", cols))) |>
    dplyr::distinct(.data$polity_code, .keep_all = TRUE)

  dplyr::left_join(
    df,
    lookup,
    by = stats::setNames("polity_code", polity_col_name)
  )
}

.get_polities <- function(name_column, code_column, join_column, table = NULL) {
  key_column <- .resolve_polity_key(table, code_column)

  .current_area_lookup(include_unmapped = TRUE) |>
    tibble::as_tibble() |>
    dplyr::arrange(
      dplyr::desc(polity_end_year),
      dplyr::desc(polity_start_year),
      dplyr::desc(area_code)
    ) |>
    dplyr::select(
      !!name_column := area_name,
      !!code_column := dplyr::all_of(key_column)
    ) |>
    dplyr::filter(!is.na(.data[[code_column]])) |>
    dplyr::distinct(
      dplyr::across(dplyr::all_of(join_column)),
      .keep_all = TRUE
    )
}

.resolve_polity_key <- function(table, code_column) {
  if (is.null(table) || !rlang::has_name(table, code_column)) {
    return("area_code")
  }

  codes <- table[[code_column]]

  if (!is.character(codes)) {
    return("area_code")
  }

  codes <- unique(stats::na.omit(codes))

  if (length(codes) == 0L) {
    return("area_code")
  }

  looks_numeric <- stringr::str_detect(codes, "^[0-9]+$")

  if (all(looks_numeric)) {
    return("area_code")
  }

  "area_iso3c"
}

.get_cbs_items <- function(name_column, code_column) {
  whep::items_cbs |>
    dplyr::select(
      !!name_column := item_cbs_name,
      !!code_column := item_cbs_code
    ) |>
    dplyr::distinct(
      dplyr::across(dplyr::all_of(code_column)),
      .keep_all = TRUE
    )
}

.get_prod_items <- function(name_column, code_column) {
  whep::items_prod |>
    dplyr::select(
      !!name_column := item_prod_name,
      !!code_column := item_prod_code
    ) |>
    dplyr::distinct(
      dplyr::across(dplyr::all_of(code_column)),
      .keep_all = TRUE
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
