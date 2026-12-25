# Curated GRAFS crop-category table reader, validator and pin-builder helpers
# (whep#1620).
#
# The curated source CSV (`inst/extdata/grafs_crop_categories.csv`) carries all
# 136 entries from the legacy `grafs_crop_categories` pin
# (`20260127T114257Z-afabb`, nitrogen_spain board) unchanged, plus the
# evidenced `Chicory roots` -> `non_permanent` classification:
#   EC DG AGRI FADN Farm Return Data Definitions 2014 (March 2015, RI/CC 1680
#   v1.3), Table I printed p. 53 (code 10690 industrial crops includes chicory)
#   and printed p. 57 (industrial plants excluded from permanent crops even
#   when botanically perennial). This is an agricultural reporting category,
#   not a botanical annual claim (archive/checker card
#   `ec-fadn-2015-chicory-industrial-crop`).
#
# Keeping these helpers inside R/ ensures the schema, provenance, coverage and
# non-remapping contracts are tested in built tarballs as well as source
# checkouts (whep#1823).

.grafs_crop_types <- function() {
  c("permanent", "horticulture", "non_permanent")
}

.grafs_crop_legacy_provenance <- function() {
  "legacy_pin_20260127T114257Z-afabb"
}

.grafs_crop_categories_path <- function() {
  path <- system.file(
    "extdata",
    "grafs_crop_categories.csv",
    package = "whep"
  )
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort(
      "Curated {.file grafs_crop_categories.csv} was not found in {.pkg whep}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  path
}

.read_grafs_crop_categories <- function(path = .grafs_crop_categories_path()) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    cli::cli_abort(
      "Curated crop-category file {.path {path}} does not exist.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  raw <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = "",
    progress = FALSE
  )
  expected <- c("Name_biomass", "crop_type", "provenance", "citation")
  if (!identical(names(raw), expected)) {
    cli::cli_abort(
      c(
        "Unexpected header in {.path {path}}.",
        "i" = "Expected columns: {.val {expected}}.",
        "x" = "Got columns: {.val {names(raw)}}."
      ),
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  tibble::as_tibble(lapply(raw, identity))
}

.check_grafs_crop_categories <- function(table) {
  .check_grafs_crop_cols(table)
  .check_grafs_crop_values(table)
  .check_grafs_crop_provenance(table)
  invisible(table)
}

.check_grafs_crop_cols <- function(table) {
  required <- c("Name_biomass", "crop_type", "provenance", "citation")
  missing_cols <- setdiff(required, names(table))
  if (!is.data.frame(table) || length(missing_cols) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(missing_cols))}Curated crop categories missing \\
       required column{?s}: {.val {missing_cols}}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  if (nrow(table) == 0L) {
    cli::cli_abort(
      "Curated crop-category table is empty.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  invisible(table)
}

.check_grafs_crop_values <- function(table) {
  names_col <- table[["Name_biomass"]]
  types_col <- table[["crop_type"]]
  valid_types <- .grafs_crop_types()

  if (any(is.na(names_col) | !nzchar(trimws(names_col)))) {
    cli::cli_abort(
      "Curated crop categories contain missing or blank {.field Name_biomass}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  if (any(trimws(names_col) != names_col)) {
    bad <- unique(names_col[trimws(names_col) != names_col])
    cli::cli_abort(
      "{cli::qty(length(bad))}Untrimmed {.field Name_biomass} value{?s}: \\
       {.val {bad}}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  dup_names <- unique(names_col[duplicated(names_col)])
  if (length(dup_names) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(dup_names))}Duplicate {.field Name_biomass} \\
       value{?s}: {.val {dup_names}}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  bad_types <- unique(types_col[is.na(types_col) | !types_col %in% valid_types])
  if (length(bad_types) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(bad_types))}Invalid {.field crop_type} value{?s} in \\
         curated crop categories.",
        "i" = "Allowed categories: {.val {valid_types}}.",
        "x" = "Got: {.val {bad_types}}."
      ),
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  invisible(table)
}

.check_grafs_crop_provenance <- function(table) {
  prov <- table[["provenance"]]
  cit <- table[["citation"]]
  legacy_tag <- .grafs_crop_legacy_provenance()

  if (any(is.na(prov) | !nzchar(trimws(prov)))) {
    cli::cli_abort(
      "Curated crop categories contain missing or blank {.field provenance}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  needs_citation <- prov != legacy_tag
  missing_cit <- table[["Name_biomass"]][
    needs_citation & (is.na(cit) | !nzchar(trimws(cit)))
  ]
  if (length(missing_cit) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(missing_cit))}Non-legacy crop-category entr{?y/ies} \\
       missing {.field citation}: {.val {missing_cit}}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  invisible(table)
}

.build_grafs_crop_categories <- function(path = .grafs_crop_categories_path()) {
  curated <- .read_grafs_crop_categories(path) |>
    .check_grafs_crop_categories()

  dplyr::select(curated, "Name_biomass", "crop_type")
}

.positive_crop_parents <- function(
  data,
  value_cols,
  land_use_col = NULL,
  cropland_value = "Cropland",
  source_name = "source"
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "Source {.val {source_name}} must be a data frame.",
      class = "whep_grafs_crop_coverage_error"
    )
  }
  if (!is.character(value_cols) || length(value_cols) == 0L) {
    cli::cli_abort(
      "{.arg value_cols} must name at least one numeric column.",
      class = "whep_grafs_crop_coverage_error"
    )
  }

  required <- c("Name_biomass", value_cols, land_use_col)
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(missing_cols))}Source {.val {source_name}} is missing \\
       column{?s}: {.val {missing_cols}}.",
      class = "whep_grafs_crop_coverage_error"
    )
  }

  scoped <- data
  if (!is.null(land_use_col)) {
    scoped <- scoped[
      !is.na(scoped[[land_use_col]]) & scoped[[land_use_col]] == cropland_value,
      ,
      drop = FALSE
    ]
  }

  is_pos <- purrr::map(value_cols, function(col) {
    vals <- scoped[[col]]
    is.finite(vals) & vals > 0
  }) |>
    purrr::reduce(`|`, .init = rep(FALSE, nrow(scoped)))

  pos_names <- scoped[["Name_biomass"]][is_pos]
  if (any(is.na(pos_names) | !nzchar(trimws(pos_names)))) {
    cli::cli_abort(
      "Positive rows in {.val {source_name}} contain missing or blank \\
       {.field Name_biomass}.",
      class = "whep_grafs_crop_coverage_error"
    )
  }

  sort(unique(as.character(pos_names)))
}

.check_one_crop_source <- function(parents, source_name, known) {
  if (!is.character(parents)) {
    cli::cli_abort(
      "Source {.val {source_name}} parents must be a character vector.",
      class = "whep_grafs_crop_coverage_error"
    )
  }
  if (any(is.na(parents) | !nzchar(trimws(parents)))) {
    cli::cli_abort(
      "Source {.val {source_name}} contains missing or blank parent names.",
      class = "whep_grafs_crop_coverage_error"
    )
  }

  uniq <- sort(unique(parents))
  missing <- setdiff(uniq, known)
  list(
    summary = tibble::tibble(
      source = source_name,
      n_parents = length(uniq),
      n_covered = length(uniq) - length(missing),
      n_missing = length(missing)
    ),
    missing = tibble::tibble(
      source = rep(source_name, length(missing)),
      Name_biomass = missing
    )
  )
}

.check_grafs_crop_coverage <- function(
  crop_categories,
  sources,
  legacy_pin = NULL
) {
  if (
    !is.data.frame(crop_categories) ||
      !all(rlang::has_name(crop_categories, c("Name_biomass", "crop_type")))
  ) {
    cli::cli_abort(
      "{.arg crop_categories} must carry {.field Name_biomass} and \\
       {.field crop_type}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  if (!is.list(sources) || length(sources) == 0L || !rlang::is_named(sources)) {
    cli::cli_abort(
      "{.arg sources} must be a non-empty named list of parent vectors.",
      class = "whep_grafs_crop_coverage_error"
    )
  }

  checked <- purrr::imap(
    sources,
    .check_one_crop_source,
    known = crop_categories[["Name_biomass"]]
  )
  summary_tbl <- purrr::map(checked, "summary") |>
    dplyr::bind_rows()
  if (sum(summary_tbl[["n_parents"]]) == 0L) {
    cli::cli_abort(
      "No positive source parents were supplied to validate coverage.",
      class = "whep_grafs_crop_coverage_error"
    )
  }

  missing_tbl <- purrr::map(checked, "missing") |>
    dplyr::bind_rows()
  if (nrow(missing_tbl) > 0L) {
    labels <- paste0(
      missing_tbl[["source"]],
      ": ",
      missing_tbl[["Name_biomass"]]
    )
    cli::cli_abort(
      c(
        "{cli::qty(nrow(missing_tbl))}Positive source parent{?s} missing \\
         from curated crop categories.",
        "x" = "Missing: {.val {labels}}."
      ),
      class = "whep_grafs_crop_coverage_error",
      missing = missing_tbl
    )
  }

  if (!is.null(legacy_pin)) {
    .check_grafs_crop_legacy(crop_categories, legacy_pin)
  }

  invisible(summary_tbl)
}

.check_grafs_crop_legacy <- function(crop_categories, legacy_pin) {
  if (
    !is.data.frame(legacy_pin) ||
      !all(rlang::has_name(legacy_pin, c("Name_biomass", "crop_type"))) ||
      nrow(legacy_pin) == 0L
  ) {
    cli::cli_abort(
      "{.arg legacy_pin} must be a non-empty table with {.field Name_biomass} \\
       and {.field crop_type}.",
      class = "whep_grafs_crop_remap_error"
    )
  }

  dropped <- setdiff(
    legacy_pin[["Name_biomass"]],
    crop_categories[["Name_biomass"]]
  )
  if (length(dropped) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(dropped))}Curated crop categories dropped legacy \\
       entr{?y/ies}: {.val {dropped}}.",
      class = "whep_grafs_crop_remap_error",
      dropped = dropped
    )
  }

  idx <- match(legacy_pin[["Name_biomass"]], crop_categories[["Name_biomass"]])
  old_types <- legacy_pin[["crop_type"]]
  new_types <- crop_categories[["crop_type"]][idx]
  changed <- is.na(old_types) | is.na(new_types) | old_types != new_types
  if (any(changed)) {
    remapped <- tibble::tibble(
      Name_biomass = legacy_pin[["Name_biomass"]][changed],
      legacy_type = old_types[changed],
      new_type = new_types[changed]
    )
    changes <- paste0(
      remapped[["Name_biomass"]],
      " (",
      remapped[["legacy_type"]],
      " -> ",
      remapped[["new_type"]],
      ")"
    )
    cli::cli_abort(
      c(
        "{cli::qty(nrow(remapped))}Curated crop categories remapped existing \\
         explicit entr{?y/ies}.",
        "x" = "Changed: {.val {changes}}."
      ),
      class = "whep_grafs_crop_remap_error",
      remapped = remapped
    )
  }

  invisible(crop_categories)
}
