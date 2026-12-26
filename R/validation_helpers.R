# Internal helpers backing the inst/scripts validation figures. Kept as
# pure, stateless functions so the conservation-scoring and join logic can
# be unit-tested independently of the plotting scripts (which need large
# gridded parquet inputs to run).

# Relative error (%) of a gridded total against a reference total, with
# correct handling of the zero-reference case. A country the reference
# says has no animals/area but that carries spurious gridded mass is a
# genuine conservation failure, not a perfect match, so it scores `Inf`.
# Only a true zero-against-zero pair scores `0`.
.conservation_rel_error <- function(gridded, reference) {
  gridded <- .vh_check_numeric(gridded, "gridded")
  reference <- .vh_check_numeric(reference, "reference")
  dplyr::case_when(
    is.na(gridded) | is.na(reference) ~ NA_real_,
    reference != 0 ~ abs(gridded - reference) / abs(reference) * 100,
    gridded != 0 ~ Inf,
    .default = 0
  )
}

# Join gridded totals to their country reference keeping *every* country
# from both sides (`full_join`), so a reference country with no gridded
# output -- a total mass leak, the most severe conservation failure -- is
# retained and flagged instead of silently dropped by an inner join.
# Numeric columns named in `fill` have their post-join `NA`s (the absent
# side) set to `0` so downstream error scoring treats them as leaks.
.join_conservation <- function(gridded, reference, by, fill = NULL) {
  .vh_check_df(gridded, "gridded")
  .vh_check_df(reference, "reference")
  if (!is.null(fill) && (!rlang::is_character(fill) || anyNA(fill))) {
    cli::cli_abort("{.arg fill} must be a non-missing character vector.")
  }
  joined <- dplyr::full_join(
    .vh_as_tibble(gridded),
    .vh_as_tibble(reference),
    by = by
  )
  if (!is.null(fill) && length(fill) > 0L) {
    joined <- joined |>
      dplyr::mutate(
        dplyr::across(dplyr::all_of(fill), .vh_replace_na_only)
      )
  }
  whep_carry_access(joined, gridded, reference)
}

# Bridge FABIO's published region space onto WHEP's `polity_area_code`
# buckets, so `inst/scripts/compare_fabio.R` compares like with like.
#
# FABIO's `regions.csv`/`io_codes.csv` `code` column IS a FAOSTAT-style area
# code -- code 1 is Armenia, 999 is Rest of World -- not the sequential
# 1..192 matrix row index the block layout suggests (whep#264). So the two
# spaces look directly joinable, and 185 of the 192 codes are. What a raw
# join gets wrong is the minority where the two *bucketings* disagree, and it
# gets it wrong silently: an `inner_join()` drops a non-matching code without
# a word while still printing "Matched N sectors".
#
# - FABIO enumerates 276 Sudan and 277 South Sudan; WHEP folds both into
#   bucket 206 Sudan (former) (see `folded_reporting_areas()`). All three
#   codes drop out, taking real tonnage with them.
# - WHEP publishes every reporting Rest-of-World member under its own code
#   (whep#459), while FABIO keeps them inside its single 999 row. Those WHEP
#   codes drop out, and the two 999 rows -- which no longer cover the same
#   territories -- match each other and are compared as if they did.
# - FABIO carries composite historical regions (BLX, CSK, SCG, SUN, YUG)
#   under codes of their own, which a modern WHEP year has no counterpart for.
#
# The bridge keys both sides in WHEP bucket space by ISO3 identity and pools
# whatever FABIO does not enumerate into its Rest-of-World code. That is the
# only assignment leaving BOTH sides' totals intact: every matrix row keeps a
# key, so nothing leaves the comparison without being named.
#
# `fabio_regions` is FABIO's `regions.csv` (columns `code`, `iso3c`);
# `whep_area_codes` are the `area_code` values the WHEP io-model labels carry;
# `crosswalk` defaults to the run's polity crosswalk.
#
# Returns one row per (side, area_code):
# - `side`: `"fabio"` or `"whep"`.
# - `area_code`: that side's own code.
# - `compare_area_code`: the shared key to group and join on.
# - `bridge_kind`: `"direct"` (same code both sides), `"fabio_fold"` (several
#   FABIO regions into one WHEP bucket), `"pooled_into_row"` (a WHEP code
#   FABIO keeps inside Rest of World), `"whep_fold"` (a WHEP reporting area
#   summed into another bucket) or `"unmatched"` (a FABIO region with no
#   WHEP counterpart at all -- the only kind that still leaves the join, and
#   now named instead of vanishing). Every WHEP area always keeps a key.
.fabio_area_bridge <- function(
  fabio_regions,
  whep_area_codes,
  crosswalk = NULL
) {
  regions <- .fabio_check_regions(fabio_regions)
  if (!is.null(crosswalk)) {
    .vh_check_df(crosswalk, "crosswalk")
  }
  parsed_areas <- .vh_parse_int_codes(
    whep_area_codes,
    "whep_area_codes",
    allow_na = TRUE
  )
  areas <- sort(unique(parsed_areas[!is.na(parsed_areas)]))
  if (length(areas) == 0L) {
    cli::cli_abort("{.arg whep_area_codes} must name at least one area.")
  }

  row_code <- .fabio_row_code(regions)
  cw <- .vh_as_tibble(crosswalk %||% .polity_crosswalk())
  keyed <- .fabio_bridge_fabio_side(regions, cw)

  # Both sides resolve through the SAME crosswalk, or the two halves of a fold
  # part company: a WHEP frame can still carry reporting area 276 alongside the
  # bucket 206 it is summed into, and keying 276 on itself would pool Sudan
  # into Rest of World while FABIO's own 276 went to 206.
  bucket <- .fabio_bridge_whep_buckets(cw, areas)
  pooled <- !bucket %in% keyed$compare_area_code
  matched <- c(bucket, if (any(pooled)) row_code)

  whep_side <- tibble::tibble(
    side = "whep",
    area_code = areas,
    compare_area_code = dplyr::if_else(pooled, row_code, bucket),
    bridge_kind = dplyr::case_when(
      pooled ~ "pooled_into_row",
      bucket != areas ~ "whep_fold",
      .default = "direct"
    )
  )

  out <- keyed |>
    dplyr::mutate(
      bridge_kind = dplyr::case_when(
        !.data$compare_area_code %in% matched ~ "unmatched",
        .data$compare_area_code != .data$area_code ~ "fabio_fold",
        .default = "direct"
      )
    ) |>
    dplyr::bind_rows(whep_side) |>
    dplyr::arrange(.data$side, .data$area_code)
  whep_carry_access(out, fabio_regions, crosswalk)
}

# FABIO's own Rest-of-World code, the pool every territory its region list
# does not enumerate lands in. Identified by its published `iso3c` `"ROW"`
# rather than by hardcoding 999, and required: without it there is nowhere to
# put a WHEP area FABIO does not name, and pooling would invent a code.
.fabio_row_code <- function(fabio_regions) {
  .vh_check_df(fabio_regions, "fabio_regions")
  is_row <- !is.na(fabio_regions$iso3c) &
    as.character(fabio_regions$iso3c) == "ROW"
  raw_codes <- fabio_regions$code[is_row]
  parsed <- .vh_parse_int_codes(
    raw_codes,
    "fabio_regions$code",
    allow_na = TRUE
  )
  row_code <- unique(parsed[!is.na(parsed)])
  if (length(row_code) != 1L) {
    cli::cli_abort(c(
      "{.arg fabio_regions} must hold exactly one {.val ROW} region.",
      "x" = "Found {length(row_code)}."
    ))
  }
  row_code
}

# The FABIO half of `.fabio_area_bridge()`: resolve each FABIO region to the
# WHEP bucket that carries its ISO3, falling back to its own code when WHEP
# has no area for that ISO3 at all.
.fabio_bridge_fabio_side <- function(fabio_regions, crosswalk) {
  iso_bucket <- .iso3_year_area_bridge(
    years = NULL,
    crosswalk = crosswalk,
    code_col = "polity_area_code",
    include_unmapped = TRUE
  ) |>
    dplyr::rename(whep_bucket = "area_code")

  regions <- .fabio_check_regions(fabio_regions)
  codes <- .vh_parse_int_codes(
    regions$code,
    "fabio_regions$code",
    allow_na = FALSE
  )
  distinct_reg <- tibble::tibble(
    code = codes,
    iso3c = as.character(regions$iso3c)
  ) |>
    dplyr::distinct(area_code = as.integer(.data$code), iso3c = .data$iso3c)
  .fabio_check_unique_iso(distinct_reg$area_code)

  distinct_reg |>
    dplyr::left_join(
      iso_bucket,
      by = "iso3c",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    dplyr::transmute(
      side = "fabio",
      area_code = .data$area_code,
      compare_area_code = dplyr::coalesce(
        .data$whep_bucket,
        .data$area_code
      )
    )
}

# The bucket each WHEP area's rows are summed into, for `.fabio_area_bridge()`.
# A frame can carry a reporting area and the bucket that folds it side by side
# (206 Sudan (former) beside 276 Sudan), so an area's OWN code is not always
# the key its values belong under. An area the crosswalk does not know keeps
# its own code, which then either matches a FABIO region or gets pooled.
.fabio_bridge_whep_buckets <- function(crosswalk, areas) {
  .vh_check_df(crosswalk, "crosswalk")
  req <- c("area_code", "polity_area_code")
  miss <- req[!rlang::has_name(crosswalk, req)]
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg crosswalk} is missing {.field {miss}}.")
  }
  lookup <- .vh_as_tibble(crosswalk) |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$polity_area_code)) |>
    dplyr::distinct(
      area_code = as.integer(.data$area_code),
      bucket = as.integer(.data$polity_area_code)
    )
  clashes <- lookup |>
    dplyr::count(.data$area_code) |>
    dplyr::filter(.data$n > 1L)
  if (nrow(clashes) > 0L) {
    bad <- clashes$area_code
    # qty() pinned: `bad` is an integer vector, so with the marker ahead of it
    # and nothing numeric before, cli reads the quantity off the code vector
    # and dies on "length(object) == 1 is not TRUE" -- the abort that should
    # name the clashing codes reports a cli internal instead (#621). One code
    # does not crash but pluralises off the code's value ("areas 41"), so
    # pinning fixes the wording too.
    cli::cli_abort(
      "{.arg crosswalk} folds {cli::qty(length(bad))}area{?s} {.val {bad}} \\
       into more than one bucket."
    )
  }
  dplyr::coalesce(lookup$bucket[match(areas, lookup$area_code)], areas)
}

# Boundary-2 FABIO comparison bridge for native `polity_code`-keyed WHEP
# outputs (Policy 11, whep#1674). Maps WHEP `polity_code` identities onto
# FABIO's published numeric region space via ISO3 identity, pooling every
# polity FABIO does not enumerate into FABIO's Rest-of-World code so zero mass
# is silently dropped and no `area_code` column is needed.
.fabio_polity_bridge <- function(
  fabio_regions,
  whep_polity_codes,
  crosswalk = NULL
) {
  regions <- .fabio_check_regions(fabio_regions)
  if (!is.null(crosswalk)) {
    .vh_check_df(crosswalk, "crosswalk")
  }
  .validate_polity_key_vec(whep_polity_codes, "whep_polity_codes")
  polities <- sort(unique(whep_polity_codes[!is.na(whep_polity_codes)]))
  if (length(polities) == 0L) {
    cli::cli_abort(
      "{.arg whep_polity_codes} must name at least one polity."
    )
  }

  row_code <- .fabio_row_code(regions)
  fab <- .fabio_distinct_regions(regions)
  cw <- crosswalk %||% whep::polity_area_crosswalk
  pol_iso <- .fabio_polity_iso3(polities, cw)

  matched_code <- fab$fabio_code[
    match(pol_iso, fab$iso3c, incomparables = NA_character_)
  ]
  pooled <- is.na(matched_code)
  target <- dplyr::if_else(pooled, row_code, matched_code)
  non_row_counts <- table(target[!pooled & target != row_code])
  folded_targets <- as.integer(names(non_row_counts)[non_row_counts > 1L])

  whep_side <- tibble::tibble(
    side = "whep",
    polity_code = polities,
    fabio_code = NA_integer_,
    compare_fabio_code = as.integer(target),
    bridge_kind = dplyr::case_when(
      pooled ~ "pooled_into_row",
      target %in% folded_targets ~ "whep_fold",
      .default = "direct"
    )
  )
  matched_all <- unique(whep_side$compare_fabio_code)
  fabio_side <- tibble::tibble(
    side = "fabio",
    polity_code = NA_character_,
    fabio_code = fab$fabio_code,
    compare_fabio_code = fab$fabio_code,
    bridge_kind = dplyr::if_else(
      fab$fabio_code %in% matched_all,
      "direct",
      "unmatched"
    )
  )
  out <- dplyr::bind_rows(fabio_side, whep_side)
  whep_carry_access(out, fabio_regions, crosswalk)
}

.fabio_distinct_regions <- function(fabio_regions) {
  regions <- .fabio_check_regions(fabio_regions)
  codes <- .vh_parse_int_codes(
    regions$code,
    "fabio_regions$code",
    allow_na = FALSE
  )
  isos <- as.character(regions$iso3c)
  tbl <- tibble::tibble(fabio_code = codes, iso3c = isos)
  tbl <- tbl[!vctrs::vec_duplicate_detect(tbl), , drop = FALSE]
  .fabio_check_unique_iso(tbl$fabio_code)
  ord <- order(tbl$fabio_code, tbl$iso3c, na.last = TRUE)
  tbl[ord, , drop = FALSE]
}

.fabio_polity_iso3 <- function(polities, crosswalk) {
  .vh_check_df(crosswalk, "crosswalk")
  cw <- .vh_as_tibble(crosswalk)
  iso <- rep(NA_character_, length(polities))
  if (rlang::has_name(cw, "polity_code")) {
    if (rlang::has_name(cw, "iso3_code")) {
      iso <- dplyr::coalesce(
        iso,
        .fabio_match_non_na_iso(polities, cw$polity_code, cw$iso3_code)
      )
    }
    if (rlang::has_name(cw, "area_iso3c")) {
      iso <- dplyr::coalesce(
        iso,
        .fabio_match_non_na_iso(polities, cw$polity_code, cw$area_iso3c)
      )
    }
  }
  if (anyNA(iso)) {
    pol_tbl <- whep::polities
    iso <- dplyr::coalesce(
      iso,
      .fabio_match_non_na_iso(
        polities,
        pol_tbl$polity_code,
        pol_tbl$iso3_code
      )
    )
  }
  iso
}

.vh_as_tibble <- function(x) {
  cols <- .subset(x, seq_along(x))
  if (length(cols) == 0L) {
    names(cols) <- character(0)
  }
  tibble::new_tibble(cols, nrow = nrow(x))
}

.vh_check_df <- function(x, arg) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg {arg}} must be a data frame.")
  }
}

.vh_check_numeric <- function(x, arg) {
  if (is.logical(x) && length(x) > 0L && all(is.na(x))) {
    return(as.numeric(x))
  }
  if (!is.numeric(x)) {
    cli::cli_abort("{.arg {arg}} must be a numeric vector.")
  }
  x
}

.vh_replace_na_only <- function(x) {
  zero <- vctrs::vec_cast(0, vctrs::vec_ptype(x))
  dplyr::if_else(is.na(x) & !is.nan(x), zero, x)
}

.vh_parse_int_codes <- function(x, arg, allow_na = TRUE) {
  if (is.logical(x) && length(x) > 0L && all(is.na(x))) {
    if (!allow_na) {
      cli::cli_abort("{.arg {arg}} must not contain missing values.")
    }
    return(rep(NA_integer_, length(x)))
  }
  if (!is.numeric(x)) {
    cli::cli_abort("{.arg {arg}} must contain whole integer codes.")
  }
  if (any(is.nan(x))) {
    cli::cli_abort("{.arg {arg}} must contain whole integer codes.")
  }
  if (!allow_na && anyNA(x)) {
    cli::cli_abort("{.arg {arg}} must not contain missing values.")
  }
  non_na <- x[!is.na(x)]
  if (
    length(non_na) > 0L &&
      any(
        !is.finite(non_na) |
          non_na != trunc(non_na) |
          abs(non_na) > .Machine$integer.max
      )
  ) {
    cli::cli_abort("{.arg {arg}} must contain whole integer codes.")
  }
  as.integer(x)
}

.fabio_check_regions <- function(fabio_regions) {
  .vh_check_df(fabio_regions, "fabio_regions")
  required <- c("code", "iso3c")
  missing <- required[!rlang::has_name(fabio_regions, required)]
  if (length(missing) > 0L) {
    cli::cli_abort("{.arg fabio_regions} is missing {.field {missing}}.")
  }
  .vh_as_tibble(fabio_regions)
}

.fabio_check_unique_iso <- function(codes) {
  bad <- unique(codes[duplicated(codes)])
  if (length(bad) > 0L) {
    cli::cli_abort(
      "{.arg fabio_regions} maps {cli::qty(length(bad))}code{?s} {.val {bad}}
       to more than one {.field iso3c}."
    )
  }
}

.fabio_match_non_na_iso <- function(polities, key_col, iso_col) {
  keys <- as.character(key_col)
  isos <- as.character(iso_col)
  valid <- !is.na(keys) & !is.na(isos) & nzchar(isos)
  if (!any(valid)) {
    return(rep(NA_character_, length(polities)))
  }
  idx <- match(polities, keys[valid], incomparables = NA_character_)
  isos[valid][idx]
}
