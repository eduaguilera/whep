#' Read a WHEP coefficient table.
#'
#' Reads one of the coefficient tables shipped as CSV under
#' `inst/extdata/coefs`. These tables are small and versioned inside the
#' package (read at runtime, not stored remotely), so no download is needed.
#' The long `bnf_provenance` sidecar records cell-level evidence for every
#' non-missing numeric value in `bnf`; it documents the runtime table but does
#' not replace it as a coefficient input.
#'
#' @param name Coefficient table name (the file stem), for example
#'   `"bio_coefs"`, `"bnf"` or `"bnf_provenance"`.
#' @return A tibble with the coefficient table.
#' @export
#' @examples
#' whep_coef_table("residue_feed_fraction")
whep_coef_table <- function(name) {
  .validate_coef_name(name)
  available <- .coef_table_names()
  if (!name %in% available) {
    cli::cli_abort(c(
      "Unknown coefficient table {.val {name}}.",
      i = "Available tables: {.val {available}}."
    ))
  }
  .read_coef(name)
}

.coef_data_cache <- new.env(parent = emptyenv())
.coef_meta_cache <- new.env(parent = emptyenv())

.validate_coef_name <- function(name) {
  if (!rlang::is_string(name) || !nzchar(name)) {
    cli::cli_abort(
      "{.arg name} must be a single non-empty character string."
    )
  }
  invisible(name)
}

.coef_detach_tibble <- function(x) {
  tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
}

.read_coef <- function(name) {
  .validate_coef_name(name)
  if (grepl("[/\\\\]|\\.\\.", name)) {
    cli::cli_abort("Invalid coefficient table name {.val {name}}.")
  }
  cached <- .coef_data_cache[[name]]
  if (!is.null(cached)) {
    return(.coef_detach_tibble(cached))
  }
  path <- system.file(
    "extdata",
    "coefs",
    paste0(name, ".csv"),
    package = "whep"
  )
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort("Coefficient table {.val {name}} not found.")
  }
  dt <- data.table::fread(file = path, na.strings = "")
  out <- .coef_detach_tibble(dt)
  if (rlang::has_name(out, "item_prod_code")) {
    out$item_prod_code <- as.character(out$item_prod_code)
  }
  .coef_data_cache[[name]] <- out
  .coef_detach_tibble(out)
}

.coef_table_names <- function() {
  cached <- .coef_meta_cache[["names"]]
  if (!is.null(cached)) {
    return(cached)
  }
  coef_dir <- system.file("extdata", "coefs", package = "whep")
  if (!nzchar(coef_dir)) {
    return(character(0L))
  }
  nms <- list.files(coef_dir, pattern = "\\.csv$") |>
    stringr::str_remove("\\.csv$")
  .coef_meta_cache[["names"]] <- nms
  nms
}
