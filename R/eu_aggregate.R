# The EU aggregate that `inst/scripts/compare_fabio_footprints.R` reports on
# used to be a 28-element ISO3 literal in the script. It is not one list, it is
# two independent choices, and only one of them is this project's to make.
#
# `whep::polity_regions$eu27` marks 312 polities inside EU27 territory: 295
# carrying one of 29 ISO3 codes plus 17 `NA`-`iso3c` draft sub-polities and
# regional aggregates. Twenty-seven ISO3 codes are the member states that still
# exist. The other two are dissolved: `BLX` (Belgium-Luxembourg, polities to
# 1999) and `CSK` (Czechoslovakia, polities to 1993). That is coherent rather
# than stale -- the flag means "territory now inside the EU27", which is what a
# long time series needs -- and it is the part the published data can supply, so
# it is derived here instead of retyped.
#
# Whether an aggregate wants those predecessors is not cosmetic, and both
# models the FABIO comparison lines up agree on that. FABIO books Belgium and
# Luxembourg under `BLX` and Czechia and Slovakia under `CSK` for the years
# before those successions, and so does WHEP's own CBS: in 1986 codes 15 and 51
# carry 118 and 106 rows while 255, 256, 167 and 199 carry exactly zero, and in
# 2000 and 2013 it is the other way round. So an aggregate built from member
# states alone reads all four of them as zero in the 1986 benchmark year on
# BOTH sides and normally in 2000 and 2013. That is a year-dependent
# membership, not a method, which is why the territory bases are the defaults.
#
# `GBR` is the one code no published table here supplies. `polity_regions`
# carries an `eu27` flag and no EU28 flag, so "the member states before the
# United Kingdom left" is a membership fact stated by hand, on purpose, in one
# place (`.eu_withdrawn_member_iso3()`), and selected through `basis` rather
# than assumed. Whether the FABIO comparison should report EU28 or EU27 is an
# open question for the project, not a defect to be fixed here (whep#421).
#
# Extancy is read from `whep::polities` rather than listed: an ISO3 is a current
# state when the database still has it open at the last year the database
# covers. `polity_end_year` is exclusive at a succession and inclusive at an
# open end (#577), so the last year a code carries is the right test and
# `BLX` (1999) and `CSK` (1993) fall out of it on their own.

.eu_aggregate_iso3 <- function(
  basis = c("eu28_territory", "eu27_territory", "eu28_states", "eu27_states")
) {
  basis <- rlang::arg_match(basis)
  flagged <- .eu27_flagged_iso3()
  codes <- if (stringr::str_ends(basis, "territory")) {
    flagged
  } else {
    .extant_iso3(flagged)
  }
  if (stringr::str_starts(basis, "eu28")) {
    codes <- union(codes, .eu_withdrawn_member_iso3())
  }
  sort(codes)
}

# Polity codes belonging to the requested EU aggregate, derived directly from
# `whep::polity_regions`.
.eu_aggregate_polities <- function(
  basis = c("eu28_territory", "eu27_territory", "eu28_states", "eu27_states")
) {
  basis <- rlang::arg_match(basis)
  pr <- whep::polity_regions
  if (identical(basis, "eu27_territory")) {
    return(sort(.eu27_flagged_polities()))
  }
  iso_keep <- .eu_aggregate_iso3(basis)
  pols <- pr$polity_code[
    !is.na(pr$iso3c) &
      pr$iso3c %in% iso_keep &
      (pr$eu27 %in% TRUE | pr$iso3c %in% .eu_withdrawn_member_iso3())
  ]
  sort(unique(pols))
}

# Filter a tibble keyed on `polity_code`, `reporting_polity_code`, or `iso3c`
# to members of the requested EU aggregate.
.eu_aggregate_filter <- function(
  data,
  basis = c("eu28_territory", "eu27_territory", "eu28_states", "eu27_states")
) {
  basis <- rlang::arg_match(basis)
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  col <- if (rlang::has_name(data, "polity_code")) {
    "polity_code"
  } else if (rlang::has_name(data, "reporting_polity_code")) {
    "reporting_polity_code"
  } else if (rlang::has_name(data, "iso3c")) {
    "iso3c"
  } else {
    cli::cli_abort(
      "{.arg data} must carry {.field polity_code},
       {.field reporting_polity_code}, or {.field iso3c} to filter
       to an EU aggregate.",
      class = "whep_missing_column"
    )
  }
  keep <- if (col == "iso3c") {
    .eu_aggregate_iso3(basis)
  } else {
    .eu_aggregate_polities(basis)
  }
  idx <- which(.subset2(data, col) %in% keep)
  if (data.table::is.data.table(data)) {
    out <- data.table::copy(vctrs::vec_slice(data, idx))
    return(whep_carry_access(out, data))
  }
  whep_carry_access(data[idx, , drop = FALSE], data)
}

# The polity codes the published `polity_regions$eu27` flag marks.
.eu27_flagged_polities <- function() {
  pr <- whep::polity_regions
  flagged <- unique(pr$polity_code[pr$eu27 %in% TRUE & !is.na(pr$polity_code)])
  if (length(flagged) == 0L) {
    cli::cli_abort(
      "{.field eu27} in {.code whep::polity_regions} marks no polity code;
       the EU aggregate cannot be derived."
    )
  }
  flagged
}

# The ISO3 codes the published `polity_regions$eu27` flag marks, predecessors
# included.
.eu27_flagged_iso3 <- function() {
  pr <- whep::polity_regions
  flagged <- unique(pr$iso3c[pr$eu27 %in% TRUE & !is.na(pr$iso3c)])
  if (length(flagged) == 0L) {
    cli::cli_abort(
      "{.field eu27} in {.code whep::polity_regions} marks no ISO3 code;
       the EU aggregate cannot be derived."
    )
  }
  flagged
}

# Members of `iso3c` that the polities database still has open at its last year.
.extant_iso3 <- function(iso3c) {
  if (!is.character(iso3c)) {
    cli::cli_abort("{.arg iso3c} must be a character vector.")
  }
  if (length(iso3c) == 0L) {
    return(character())
  }
  last_open <- .iso3_last_polity_year()
  unknown <- setdiff(iso3c, last_open$iso3_code)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "{.val {unknown}} {?is/are} not {?an ISO3 code/ISO3 codes} the polities
       database knows."
    )
  }
  open_at <- max(last_open$last_year)
  iso3c[iso3c %in% last_open$iso3_code[last_open$last_year >= open_at]]
}

# `whep::polities` is an sf object, so its geometry column has to be dropped
# before dplyr will group it. Filter out dead (retired/superseded) polities so
# a retired row carrying an open end_year cannot mark a dissolved ISO3 extant.
.iso3_last_polity_year <- function(polities_tbl = whep::polities) {
  if (!is.data.frame(polities_tbl)) {
    cli::cli_abort("{.arg polities_tbl} must be a data frame.")
  }
  missing_cols <- setdiff(c("iso3_code", "end_year"), names(polities_tbl))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg polities_tbl} is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_missing_column"
    )
  }
  end_yr <- .subset2(polities_tbl, "end_year")
  if (!is.numeric(end_yr)) {
    cli::cli_abort(
      "{.field end_year} in {.arg polities_tbl} must be numeric."
    )
  }
  wiki_st <- if (rlang::has_name(polities_tbl, "wiki_status")) {
    .subset2(polities_tbl, "wiki_status")
  } else {
    rep(NA_character_, nrow(polities_tbl))
  }
  live <- tibble::tibble(
    iso3_code = .subset2(polities_tbl, "iso3_code"),
    end_year = end_yr,
    wiki_status = wiki_st
  ) |>
    dplyr::filter(
      .polity_is_live(.data$wiki_status),
      !is.na(.data$iso3_code),
      is.finite(.data$end_year)
    )
  if (nrow(live) == 0L) {
    empty <- tibble::tibble(
      iso3_code = character(),
      last_year = end_yr[0L]
    )
    return(whep_carry_access(empty, polities_tbl))
  }
  out <- dplyr::summarise(
    live,
    last_year = max(.data$end_year),
    .by = "iso3_code"
  )
  whep_carry_access(out, polities_tbl)
}

# The single membership fact no published table in this package states: the
# United Kingdom was the 28th member state and withdrew on 31 January 2020.
.eu_withdrawn_member_iso3 <- function() {
  "GBR"
}
