# Classified raw product-weight input for whep#1616/#1617, not a CBS pin.
# Source: FI_Trade_2025.1.0, FSJ_UNIT.csv: Q_tpw is tonnes net product weight.
# https://www.fao.org/fishery/static/Data/FI_Trade_2025.1.0.zip
# Species classification is not standardization to live-weight accounts.
# The historical FAO workflow treats commodity form, extraction trees and
# country/period links separately; no universal conversion is assumed here
# (Taglioni, C., 2020, "Migration of Fishery SUA and FBS compilation into the
# SWS", FAO ESSD; SWS-Methodology GitHub Pages site retired, HTTP 404).

# No current standardized-candidate schema has been established. Reject even
# partial metadata rather than letting a missing marker make raw tonnes look
# like legacy CBS inputs. Future adoption needs an explicitly tested contract.
.check_fishstat_cbs_basis <- function(dt) {
  markers <- c("Artifact Type", "Weight Basis", "Source Measure")
  if (any(rlang::has_name(dt, markers))) {
    cli::cli_abort(
      c(
        "FishStat raw or weight-labelled candidates are not CBS trade inputs.",
        "i" = paste(
          "Product-weight standardization and account scope must be",
          "validated first (whep#1617)."
        )
      ),
      class = "whep_fishstat_unconverted"
    )
  }
  invisible(NULL)
}


.prepare_fishstat_candidate <- function(trade, commodities, countries, bridge) {
  rows <- .fishstat_candidate_items(trade, commodities, bridge)
  rows <- .fishstat_resolve_reporters(rows, countries)
  .fishstat_candidate_rows(rows) |>
    whep_carry_access(trade, commodities, countries, bridge)
}

# One row per original observation: never aggregate away the conversion key
# or silently turn an unknown quantity into zero by summing with na.rm = TRUE.
.fishstat_candidate_rows <- function(rows) {
  tbl <- .validate_candidate_rows(rows)
  n <- nrow(tbl)
  out <- list(
    `Artifact Type` = rep("fishstat_classified_raw_v1", n),
    `Weight Basis` = rep("net_product_weight", n),
    Year = tbl$year,
    `Reporter Code` = tbl$reporter_code,
    `Area Code` = tbl$area_code,
    `Polity Code` = tbl$polity_code,
    `Coverage Status` = tbl$coverage_status,
    `Source Commodity Code` = tbl$fao_code,
    `Source ISSCAAP Group` = tbl$isscaap_group,
    `Source Measure` = tbl$source_measure,
    `Source Flag` = tbl$source_flag,
    `Product Form` = tbl$product_form,
    `Species Item Code` = tbl$species_item_cbs_code,
    `Item Code` = tbl$item_cbs_code,
    `Classification Status` = tbl$classification_status,
    Element = dplyr::if_else(
      tbl$flow == "I",
      "Import quantity",
      "Export quantity"
    ),
    Value = tbl$value,
    Unit = rep("tonnes", n)
  )
  # fread inputs can carry a process-local data.table self-reference.
  # Build a fresh tibble container and preserve each column and access mark.
  tibble::new_tibble(out, nrow = n) |>
    whep_carry_access(rows)
}

.validate_candidate_rows <- function(rows) {
  required <- c(
    "year",
    "reporter_code",
    "area_code",
    "polity_code",
    "coverage_status",
    "fao_code",
    "isscaap_group",
    "source_measure",
    "source_flag",
    "product_form",
    "species_item_cbs_code",
    "item_cbs_code",
    "classification_status",
    "flow",
    "value"
  )
  if (!is.data.frame(rows) || !all(rlang::has_name(rows, required))) {
    cli::cli_abort(
      "FishStat candidate rows require a data frame with all resolved columns.",
      class = "whep_fishstat_source_schema"
    )
  }
  tbl <- tibble::new_tibble(.subset(rows, seq_along(rows)), nrow = nrow(rows))
  flow <- tbl$flow
  if (!is.character(flow) || anyNA(flow) || any(!flow %in% c("I", "E"))) {
    cli::cli_abort(
      "FishStat candidate rows require {.field flow} in {.val {c('I', 'E')}}.",
      class = "whep_fishstat_invalid_flow"
    )
  }
  tbl
}

# Fingerprint the objects actually resolved in this loaded namespace. Ambient
# WHEP_POLITIES_* files are build references, not runtime identity evidence.
.fishstat_runtime_provenance <- function() {
  tables <- list(
    polities = polities,
    polity_area_crosswalk = polity_area_crosswalk,
    polity_containment = polity_containment,
    polity_regions = polity_regions,
    resolved_crosswalk = .polity_crosswalk()
  )
  namespace <- asNamespace("whep")
  objects <- mget(ls(namespace, all.names = TRUE), envir = namespace)
  functions <- Filter(is.function, objects)
  list(
    table_rows = lapply(tables, nrow),
    table_column_hash = lapply(tables, .fishstat_table_hash),
    package_data_files = as.list(.whep_data_digests()),
    runtime_code_hash = rlang::hash(lapply(
      functions,
      .fishstat_code_signature
    ))
  )
}

.fishstat_table_hash <- function(table) {
  if (!is.data.frame(table)) {
    cli::cli_abort("{.arg table} must be a data frame.")
  }
  # All named columns and their attributes; no process-local container pointer.
  rlang::hash(lapply(table, identity))
}

.fishstat_code_signature <- function(fun) {
  if (!is.function(fun)) {
    cli::cli_abort("{.arg fun} must be a function.")
  }
  list(
    formals = formals(fun),
    body = paste(deparse(body(fun)), collapse = "\n")
  )
}
