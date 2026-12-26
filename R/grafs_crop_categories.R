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
  if (!rlang::is_string(path) || !nzchar(path)) {
    cli::cli_abort(
      "{.arg path} must be a single non-empty file path.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  if (!file.exists(path) || dir.exists(path)) {
    cli::cli_abort(
      "Curated crop-category file {.path {path}} does not exist.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }

  raw <- withCallingHandlers(
    readr::read_csv(
      path,
      col_types = readr::cols(.default = readr::col_character()),
      na = "",
      progress = FALSE
    ),
    vroom_parse_issue = function(w) invokeRestart("muffleWarning")
  )
  probs <- readr::problems(raw)
  if (nrow(probs) > 0L) {
    cli::cli_abort(
      "{cli::qty(nrow(probs))}Curated crop-category file {.path {path}} has \\
       {nrow(probs)} CSV parsing issue{?s}.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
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

  out <- tibble::new_tibble(.subset(raw, seq_along(raw)), nrow = nrow(raw))
  whep_carry_access(out, path)
}

.check_grafs_crop_categories <- function(table) {
  .check_grafs_crop_cols(table)
  .check_grafs_crop_values(table)
  .check_grafs_crop_provenance(table)
  invisible(table)
}

.check_grafs_crop_cols <- function(table) {
  if (!is.data.frame(table)) {
    cli::cli_abort(
      "{.arg table} must be a data frame.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  if (anyDuplicated(names(table)) > 0L) {
    cli::cli_abort(
      "Curated crop categories must not have duplicate column names.",
      class = "whep_grafs_crop_categories_invalid"
    )
  }
  required <- c("Name_biomass", "crop_type", "provenance", "citation")
  missing_cols <- setdiff(required, names(table))
  if (length(missing_cols) > 0L) {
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

.check_grafs_chr_col <- function(table, col, class) {
  vals <- table[[col]]
  if (!is.character(vals) || !is.null(dim(vals))) {
    cli::cli_abort(
      "Column {.field {col}} must be a character vector.",
      class = class
    )
  }
  vals
}

.check_grafs_crop_values <- function(table) {
  cls <- "whep_grafs_crop_categories_invalid"
  names_col <- .check_grafs_chr_col(table, "Name_biomass", cls)
  types_col <- .check_grafs_chr_col(table, "crop_type", cls)
  valid_types <- .grafs_crop_types()

  if (any(is.na(names_col) | !nzchar(trimws(names_col)))) {
    cli::cli_abort(
      "Curated crop categories contain missing or blank {.field Name_biomass}.",
      class = cls
    )
  }
  bad <- unique(names_col[trimws(names_col) != names_col])
  if (length(bad) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(bad))}Untrimmed {.field Name_biomass} value{?s}: \\
       {.val {bad}}.",
      class = cls
    )
  }

  dup_names <- unique(names_col[duplicated(names_col)])
  if (length(dup_names) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(dup_names))}Duplicate {.field Name_biomass} \\
       value{?s}: {.val {dup_names}}.",
      class = cls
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
      class = cls
    )
  }

  invisible(table)
}

.check_grafs_crop_provenance <- function(table) {
  cls <- "whep_grafs_crop_categories_invalid"
  prov <- .check_grafs_chr_col(table, "provenance", cls)
  cit <- .check_grafs_chr_col(table, "citation", cls)
  legacy_tag <- .grafs_crop_legacy_provenance()

  if (any(is.na(prov) | !nzchar(trimws(prov)))) {
    cli::cli_abort(
      "Curated crop categories contain missing or blank {.field provenance}.",
      class = cls
    )
  }
  bad_prov <- unique(prov[trimws(prov) != prov])
  if (length(bad_prov) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(bad_prov))}Untrimmed {.field provenance} value{?s}: \\
       {.val {bad_prov}}.",
      class = cls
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
      class = cls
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
  cls <- "whep_grafs_crop_coverage_error"
  if (!rlang::is_string(source_name) || !nzchar(source_name)) {
    cli::cli_abort(
      "{.arg source_name} must be a non-empty string.",
      class = cls
    )
  }
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "Source {.val {source_name}} must be a data frame.",
      class = cls
    )
  }
  if (anyDuplicated(names(data)) > 0L) {
    cli::cli_abort(
      "Source {.val {source_name}} must not have duplicate column names.",
      class = cls
    )
  }
  if (
    !is.character(value_cols) ||
      !is.null(dim(value_cols)) ||
      length(value_cols) == 0L ||
      anyNA(value_cols) ||
      any(!nzchar(trimws(value_cols)))
  ) {
    cli::cli_abort(
      "{.arg value_cols} must name at least one numeric column.",
      class = cls
    )
  }
  if (!is.null(land_use_col)) {
    if (!rlang::is_string(land_use_col) || !nzchar(land_use_col)) {
      cli::cli_abort(
        "{.arg land_use_col} must be NULL or a single column name.",
        class = cls
      )
    }
    if (!rlang::is_string(cropland_value) || !nzchar(cropland_value)) {
      cli::cli_abort(
        "{.arg cropland_value} must be a single non-empty string.",
        class = cls
      )
    }
  }

  required <- c("Name_biomass", value_cols, land_use_col)
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(missing_cols))}Source {.val {source_name}} is missing \\
       column{?s}: {.val {missing_cols}}.",
      class = cls
    )
  }

  .check_grafs_src_chr(data[["Name_biomass"]], "Name_biomass", source_name)
  keep <- rep(TRUE, nrow(data))
  if (!is.null(land_use_col)) {
    lu_raw <- data[[land_use_col]]
    .check_grafs_src_chr(lu_raw, land_use_col, source_name)
    lu <- as.character(lu_raw)
    keep <- !is.na(lu) & lu == cropland_value
  }

  is_pos <- rep(FALSE, sum(keep))
  for (col in value_cols) {
    col_vals <- data[[col]]
    if (!is.numeric(col_vals) || !is.null(dim(col_vals))) {
      cli::cli_abort(
        "Column {.field {col}} in source {.val {source_name}} must be numeric.",
        class = cls
      )
    }
    vals <- col_vals[keep]
    if (any(is.infinite(vals) | is.nan(vals))) {
      cli::cli_abort(
        "Column {.field {col}} in source {.val {source_name}} contains \\
         non-finite values.",
        class = cls
      )
    }
    is_pos <- is_pos | (!is.na(vals) & vals > 0)
  }

  pos_names <- as.character(data[["Name_biomass"]][keep][is_pos])
  if (any(is.na(pos_names) | !nzchar(trimws(pos_names)))) {
    cli::cli_abort(
      "Positive rows in {.val {source_name}} contain missing or blank \\
       {.field Name_biomass}.",
      class = cls
    )
  }

  whep_carry_access(sort(unique(pos_names)), data)
}

.check_grafs_src_chr <- function(vals, col, source_name) {
  ok <- is.null(dim(vals)) &&
    (is.character(vals) ||
      is.factor(vals) ||
      (is.logical(vals) && all(is.na(vals))))
  if (!ok) {
    cli::cli_abort(
      "Column {.field {col}} in source {.val {source_name}} must be character.",
      class = "whep_grafs_crop_coverage_error"
    )
  }
  invisible(vals)
}

.check_one_crop_source <- function(parents, source_name, known) {
  if (!is.character(parents) || !is.null(dim(parents))) {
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

.check_grafs_cat_tbl <- function(crop_categories) {
  cls <- "whep_grafs_crop_categories_invalid"
  if (
    !is.data.frame(crop_categories) ||
      anyDuplicated(names(crop_categories)) > 0L ||
      !all(rlang::has_name(crop_categories, c("Name_biomass", "crop_type"))) ||
      nrow(crop_categories) == 0L
  ) {
    cli::cli_abort(
      "{.arg crop_categories} must be a non-empty table carrying unique \\
       {.field Name_biomass} and {.field crop_type} columns.",
      class = cls
    )
  }
  .check_grafs_crop_values(crop_categories)
}

.check_grafs_crop_coverage <- function(
  crop_categories,
  sources,
  legacy_pin = NULL
) {
  .check_grafs_cat_tbl(crop_categories)
  if (
    !is.list(sources) ||
      is.data.frame(sources) ||
      length(sources) == 0L ||
      !rlang::is_named(sources) ||
      anyDuplicated(names(sources)) > 0L ||
      any(!nzchar(trimws(names(sources))))
  ) {
    cli::cli_abort(
      "{.arg sources} must be a non-empty uniquely named list of parent \\
       vectors.",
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
  labels <- paste0(
    missing_tbl[["source"]],
    ": ",
    missing_tbl[["Name_biomass"]],
    recycle0 = TRUE
  )
  if (length(labels) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(length(labels))}Positive source parent{?s} missing \\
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

  invisible(whep_carry_access(
    summary_tbl,
    crop_categories,
    sources,
    legacy_pin
  ))
}

.check_grafs_crop_legacy <- function(crop_categories, legacy_pin) {
  .check_grafs_cat_tbl(crop_categories)
  cls <- "whep_grafs_crop_remap_error"
  if (
    !is.data.frame(legacy_pin) ||
      anyDuplicated(names(legacy_pin)) > 0L ||
      !all(rlang::has_name(legacy_pin, c("Name_biomass", "crop_type"))) ||
      nrow(legacy_pin) == 0L
  ) {
    cli::cli_abort(
      "{.arg legacy_pin} must be a non-empty table with {.field Name_biomass} \\
       and {.field crop_type}.",
      class = cls
    )
  }
  leg_names <- .check_grafs_chr_col(legacy_pin, "Name_biomass", cls)
  old_types <- .check_grafs_chr_col(legacy_pin, "crop_type", cls)
  if (any(is.na(leg_names) | !nzchar(trimws(leg_names)))) {
    cli::cli_abort(
      "{.arg legacy_pin} contains missing or blank {.field Name_biomass}.",
      class = cls
    )
  }
  dup_leg <- unique(leg_names[duplicated(leg_names)])
  if (length(dup_leg) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(dup_leg))}{.arg legacy_pin} contains duplicate \\
       {.field Name_biomass} value{?s}: {.val {dup_leg}}.",
      class = cls
    )
  }

  dropped <- setdiff(leg_names, crop_categories[["Name_biomass"]])
  if (length(dropped) > 0L) {
    cli::cli_abort(
      "{cli::qty(length(dropped))}Curated crop categories dropped legacy \\
       entr{?y/ies}: {.val {dropped}}.",
      class = cls,
      dropped = dropped
    )
  }

  idx <- match(leg_names, crop_categories[["Name_biomass"]])
  new_types <- crop_categories[["crop_type"]][idx]
  changed <- is.na(old_types) | is.na(new_types) | old_types != new_types
  changes <- paste0(
    leg_names[changed],
    " (",
    old_types[changed],
    " -> ",
    new_types[changed],
    ")",
    recycle0 = TRUE
  )
  if (length(changes) > 0L) {
    remapped <- tibble::tibble(
      Name_biomass = leg_names[changed],
      legacy_type = old_types[changed],
      new_type = new_types[changed]
    )
    cli::cli_abort(
      c(
        "{cli::qty(nrow(remapped))}Curated crop categories remapped existing \\
         explicit entr{?y/ies}.",
        "x" = "Changed: {.val {changes}}."
      ),
      class = cls,
      remapped = remapped
    )
  }

  invisible(whep_carry_access(crop_categories, legacy_pin))
}
