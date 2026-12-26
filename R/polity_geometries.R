#' Get WHEP polity geometries
#'
#' @description
#' Returns the periodized polity database, including geometry. Pass
#' `polity_codes` to retrieve a subset that can be joined to outputs from
#' [add_polity_code()].
#'
#' @param polity_codes Optional character vector of WHEP polity codes.
#'   Subsetting by code needs the suggested package `sf` to be installed; the
#'   whole table is returned without it.
#'
#' @returns An sf data frame.
#' @export
#'
#' @examples
#' # sf is only suggested, and its methods are what make the geometry column
#' # printable, so guard the example on it.
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   codes <- add_polity_code(
#'     tibble::tibble(area_code = c(203L, 68L), year = c(2000L, 2000L))
#'   )$polity_code
#'   geometries <- get_polity_geometries(codes)
#'   print(geometries[, c("polity_code", "polity_name", "polygon_source")])
#' }
get_polity_geometries <- function(polity_codes = NULL) {
  if (is.null(polity_codes)) {
    return(polities)
  }
  if (!is.character(polity_codes)) {
    cli::cli_abort(
      "{.arg polity_codes} must be a character vector or {.code NULL}.",
      class = "whep_invalid_polity_codes"
    )
  }
  # Row-subsetting an sf data frame only keeps its geometry column an `sfc`
  # through `[.sf`, registered when the suggested sf namespace is loaded
  # (whep#620). Without it `[.data.frame` returns a bare list under class `sf`.
  if (!.sf_namespace_available()) {
    cli::cli_abort(
      c(
        "Package {.pkg sf} is required to subset polity geometries by code.",
        i = "Install {.pkg sf}, or call {.fn get_polity_geometries} without
             {.arg polity_codes} to get the whole table."
      ),
      class = "whep_sf_required"
    )
  }
  codes <- polity_codes[!is.na(polity_codes)]
  polities[polities$polity_code %in% codes, ]
}

.sf_namespace_available <- function() {
  requireNamespace("sf", quietly = TRUE)
}
