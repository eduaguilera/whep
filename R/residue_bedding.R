#' Build the bedding straw supply reaching the managed manure chain.
#'
#' @description
#' Converts the bedding destiny of crop residues
#' ([calculate_residue_destinies()]'s `residue_bedding_dm_t`) into the dry
#' matter, carbon and nitrogen that [add_manure_bedding()] adds to the housed
#' manure streams. Composition comes from the same `bio_coefs` residue
#' coefficients [calculate_npp_carbon_nitrogen()] uses for the residue that
#' stays on the field (`residue_c_kgdm`, `residue_n_kgdm`, joined on
#' `item_prod_code`), so the straw that goes through the yard and the straw
#' that does not are described by one table.
#'
#' The supply is aggregated over crops, because bedding is not traceable to the
#' crop it came from once it is in the heap: the manure chain keys on
#' `year x territory` (and `sub_territory` when the input carries one).
#'
#' @param x A tibble from [calculate_residue_destinies()] with
#'   `item_prod_code`, `residue_bedding_dm_t`, `year` and `territory`, and
#'   optionally `sub_territory`.
#' @return A tibble with one row per `year x territory` (x `sub_territory`) and
#'   columns `bedding_dm_t`, `bedding_c_t` and `bedding_n_t`.
#' @export
#' @examples
#' tibble::tibble(
#'   year = 2020L, territory = "203", item_prod_code = "15",
#'   residue_bedding_dm_t = 1000
#' ) |>
#'   build_residue_bedding_supply()
build_residue_bedding_supply <- function(x) {
  .check_rb_supply_input(x)
  x_tbl <- .rb_as_tibble(x)
  # A bedding supply built from an identically-zero bedding column is
  # indistinguishable downstream from a build with no bedding at all, and it is
  # exactly what a caller gets under `bedding = "fraction"` with the fraction
  # left at zero, or from residue with no cereal straw. So the
  # absence is refused here, where it is still visible, rather than travelling
  # on as a zero (see "Absent inputs must not become zeros" in AGENTS.md).
  check_inputs_supplied(
    x_tbl,
    "residue_bedding_dm_t",
    details = c(
      i = "{.fun calculate_residue_destinies} beds only cereal straw under
           its default {.code bedding = \"wirsenius\"}, and nothing under
           {.code bedding = \"fraction\"} with {.arg bedding_fraction} at
           zero (whep#1005)."
    )
  )
  keys <- intersect(c("year", "territory", "sub_territory"), names(x_tbl))
  out <- x_tbl |>
    .bedding_attach_composition() |>
    dplyr::summarise(
      bedding_dm_t = sum(.data$residue_bedding_dm_t, na.rm = TRUE),
      bedding_c_t = sum(
        .data$residue_bedding_dm_t * .data$residue_c_kgdm,
        na.rm = TRUE
      ),
      bedding_n_t = sum(
        .data$residue_bedding_dm_t * .data$residue_n_kgdm,
        na.rm = TRUE
      ),
      .by = dplyr::all_of(keys)
    )
  whep_carry_access(out, x)
}

#' Add bedding carbon and nitrogen to the housed manure streams.
#'
#' @description
#' Places the bedding supply from [build_residue_bedding_supply()] onto the
#' litter-using, non-grazing streams of a [split_manure_management()] result, in
#' proportion to the nitrogen each of those streams already carries. Grazing
#' deposition (`Pasture/Range/Paddock`) never receives bedding, which is what
#' keeps its manure the fresh excreta it is.
#'
#' The result is the input rows plus `dm_bedding`, `n_bedding` and `c_bedding`,
#' which [apply_management_losses()] then adds to the manure applied to land.
#'
#' @section Which systems use litter:
#' IPCC 2019 Refinement Vol. 4 Ch. 10 p. 10.94 defines `NbeddingMS` as the
#' bedding nitrogen "to be applied for solid storage and deep bedding MMS if
#' known organic bedding usage". WHEP's `"Poultry Manure"` is the deep-litter
#' system (it takes its EF3 from the IPCC `"Poultry Manure - Deep Litter"`
#' row), so the IPCC pair is `"Solid Storage"` and `"Poultry Manure"` and that
#' is the default. `"with_daily_spread"` additionally beds `"Daily Spread"`,
#' the manure scraped from a barn and spread the same day, which is bedded in
#' practice but which IPCC does not name; it is selectable rather than default
#' for that reason. Liquid and lagoon systems are excluded under both, since
#' straw cannot be pumped.
#'
#' Moving bedding onto `"Daily Spread"` as well spreads the same mass over more
#' nitrogen, so it lowers the bedding placed per tonne of solid-storage manure
#' and raises the applied C:N of the daily-spread stream instead; it moves no
#' total.
#'
#' @param split A tibble from [split_manure_management()].
#' @param bedding A tibble from [build_residue_bedding_supply()], keyed on the
#'   `year x territory` (x `sub_territory`) columns it shares with `split`.
#' @param options A named list. `mms_bedding` selects the litter-using systems:
#'   `"ipcc_2019"` (default) or `"with_daily_spread"`; see the section above.
#' @return The `split` rows with `dm_bedding`, `n_bedding`, `c_bedding` and
#'   `method_bedding_mms`.
#' @export
#' @examples
#' excretion <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~livestock_category,
#'   ~n_excretion, ~c_excretion, ~vs_excretion,
#'   2020L, "203", NA, "Cattle_milk", 100, 1000, 210
#' )
#' bedding <- tibble::tibble(
#'   year = 2020L, territory = "203",
#'   bedding_dm_t = 50, bedding_c_t = 22, bedding_n_t = 0.3
#' )
#' add_manure_bedding(split_manure_management(excretion), bedding)
add_manure_bedding <- function(split, bedding, options = list()) {
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a list.")
  }
  opt <- utils::modifyList(list(mms_bedding = "ipcc_2019"), options)
  mms_bedding <- opt$mms_bedding
  opt$mms_bedding <- rlang::arg_match(
    mms_bedding,
    c("ipcc_2019", "with_daily_spread")
  )
  .check_bedding_cols(split, bedding)
  split_tbl <- .rb_as_tibble(split)
  bed_tbl <- .rb_as_tibble(bedding)
  .check_bedding_values(split_tbl, bed_tbl)
  keys <- intersect(names(bed_tbl), c("year", "territory", "sub_territory"))
  key_pair <- .bedding_key_frames(split_tbl, bed_tbl, keys)
  if (vctrs::vec_duplicate_any(key_pair$bed)) {
    cli::cli_abort(
      "Duplicate key rows in {.arg bedding} on {.val {keys}}.",
      class = "whep_bedding_duplicate_keys"
    )
  }

  litter <- .bedding_litter_mms(opt$mms_bedding)
  weight <- dplyr::if_else(
    split_tbl$mms_type %in% litter,
    as.numeric(split_tbl$n_stream),
    0
  )
  total <- .bedding_key_totals(weight, key_pair$split)
  .warn_stranded_bedding(key_pair$split, total, key_pair$bed, bed_tbl)

  idx <- vctrs::vec_match(key_pair$split, key_pair$bed)
  share <- dplyr::if_else(total > 0, weight / total, 0)
  out <- split_tbl
  out$dm_bedding <- share *
    tidyr::replace_na(as.numeric(bed_tbl$bedding_dm_t)[idx], 0)
  out$c_bedding <- share *
    tidyr::replace_na(as.numeric(bed_tbl$bedding_c_t)[idx], 0)
  out$n_bedding <- share *
    tidyr::replace_na(as.numeric(bed_tbl$bedding_n_t)[idx], 0)
  out$method_bedding_mms <- rep(opt$mms_bedding, nrow(out))
  whep_carry_access(out, split, bedding)
}

# Private helpers ----

.rb_as_tibble <- function(x) {
  out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
  whep_carry_access(out, x)
}

.check_rb_supply_input <- function(x) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be a data frame.")
  }
  req <- c("item_prod_code", "residue_bedding_dm_t", "year", "territory")
  miss <- req[!purrr::map_lgl(req, ~ rlang::has_name(x, .x))]
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg x} is missing column{?s}: {.val {miss}}.")
  }
  dm <- x[["residue_bedding_dm_t"]]
  if (!is.numeric(dm) || is.logical(dm)) {
    cli::cli_abort(
      "{.arg x} column {.field residue_bedding_dm_t} must be numeric."
    )
  }
  if (any(is.nan(dm) | is.infinite(dm))) {
    cli::cli_abort(
      "{.arg x} has non-finite values in {.field residue_bedding_dm_t}."
    )
  }
  if (any(!is.na(dm) & dm < 0)) {
    cli::cli_abort(
      "{.arg x} has negative values in {.field residue_bedding_dm_t}."
    )
  }
  invisible(NULL)
}

.bedding_litter_mms <- function(mms_bedding) {
  ipcc <- c("Solid Storage", "Poultry Manure")
  switch(
    mms_bedding,
    ipcc_2019 = ipcc,
    with_daily_spread = c(ipcc, "Daily Spread")
  )
}

# The bedding composition coefficients, from the same bio_coefs residue columns
# the on-field residue uses. A crop the table does not cover has no known straw
# carbon or nitrogen; booking it as zero would understate the supply silently,
# so it is dropped WITH its dry matter named, the way unrecovered residue is
# reported in build_cbs.R.
.bedding_attach_composition <- function(x) {
  coefs <- .rb_as_tibble(whep::whep_coef_table("bio_coefs")) |>
    dplyr::transmute(
      item_prod_code = as.character(.data$item_prod_code),
      residue_c_kgdm = .data$residue_c_kgdm,
      residue_n_kgdm = .data$residue_n_kgdm
    ) |>
    dplyr::filter(
      !is.na(.data$item_prod_code),
      !is.na(.data$residue_c_kgdm),
      !is.na(.data$residue_n_kgdm)
    ) |>
    dplyr::distinct(.data$item_prod_code, .keep_all = TRUE)
  joined <- .rb_as_tibble(x) |>
    dplyr::select(-dplyr::any_of(c("residue_c_kgdm", "residue_n_kgdm"))) |>
    dplyr::mutate(item_prod_code = as.character(.data$item_prod_code)) |>
    dplyr::left_join(coefs, by = "item_prod_code", na_matches = "never")
  .warn_bedding_no_composition(joined)
  dplyr::filter(joined, !is.na(.data$residue_c_kgdm)) |>
    whep_carry_access(x)
}

.warn_bedding_no_composition <- function(joined) {
  dropped <- is.na(joined$residue_c_kgdm) &
    !is.na(joined$residue_bedding_dm_t) &
    joined$residue_bedding_dm_t > 0
  if (!any(dropped)) {
    return(invisible(NULL))
  }
  codes <- sort(
    unique(as.character(joined$item_prod_code[dropped])),
    na.last = TRUE
  )
  mass <- sum(joined$residue_bedding_dm_t[dropped])
  cli::cli_warn(c(
    "No {.field bio_coefs} residue composition for production
     item{?s} {.val {codes}}.",
    i = "Bedding dry matter dropped: {.val {mass}} t, rather than booked with
         an invented carbon and nitrogen content."
  ))
  invisible(NULL)
}

# Bedding whose territory has no litter-using stream at all cannot be placed.
# That is mass leaving the model, so it is said out loud instead of quietly
# evaporating in the join.
.warn_stranded_bedding <- function(split_keys, total, bed_keys, bed_tbl) {
  if (nrow(bed_tbl) == 0L) {
    return(invisible(NULL))
  }
  placeable <- split_keys[total > 0, , drop = FALSE]
  in_placeable <- vctrs::vec_in(bed_keys, placeable)
  has_mass <- bed_tbl$bedding_dm_t > 0 |
    bed_tbl$bedding_c_t > 0 |
    bed_tbl$bedding_n_t > 0
  stranded <- bed_tbl[!in_placeable & has_mass, , drop = FALSE]
  if (nrow(stranded) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "Bedding that reaches no litter-using manure stream is dropped.",
    i = "Bedding rows dropped: {.val {nrow(stranded)}}.",
    i = "Bedding dry matter dropped: {.val {sum(stranded$bedding_dm_t)}} t.",
    i = "Those keys carry no housed excretion in a litter-using system."
  ))
  invisible(NULL)
}

.check_bedding_cols <- function(split, bedding) {
  if (!is.data.frame(split)) {
    cli::cli_abort("{.arg split} must be a data frame.")
  }
  if (!is.data.frame(bedding)) {
    cli::cli_abort("{.arg bedding} must be a data frame.")
  }
  .check_split_cols(split)
  req <- c("year", "territory", "bedding_dm_t", "bedding_c_t", "bedding_n_t")
  miss <- req[!purrr::map_lgl(req, ~ rlang::has_name(bedding, .x))]
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg bedding} is missing column{?s}: {.val {miss}}.")
  }
  keys <- intersect(names(bedding), c("year", "territory", "sub_territory"))
  gone <- keys[!purrr::map_lgl(keys, ~ rlang::has_name(split, .x))]
  if (length(gone) > 0L) {
    cli::cli_abort("{.arg split} is missing key column{?s}: {.val {gone}}.")
  }
  invisible(NULL)
}

.check_bedding_values <- function(split_tbl, bed_tbl) {
  .check_rb_num_cols(split_tbl, "n_stream", "split")
  .check_rb_num_cols(
    bed_tbl,
    c("bedding_dm_t", "bedding_c_t", "bedding_n_t"),
    "bedding"
  )
  b_yr <- bed_tbl[["year"]]
  if (anyNA(b_yr) || (is.numeric(b_yr) && any(!is.finite(b_yr)))) {
    cli::cli_abort(
      "{.arg bedding} has missing or non-finite values in {.field year}."
    )
  }
  if (anyNA(bed_tbl[["territory"]])) {
    cli::cli_abort("{.arg bedding} has missing values in {.field territory}.")
  }
  invisible(NULL)
}

.check_rb_num_cols <- function(df, cols, arg) {
  for (col in cols) {
    v <- df[[col]]
    if (!is.numeric(v) || is.logical(v)) {
      cli::cli_abort("{.arg {arg}} column {.field {col}} must be numeric.")
    }
    if (any(!is.finite(v))) {
      cli::cli_abort("{.arg {arg}} has non-finite values in {.field {col}}.")
    }
    if (any(v < 0)) {
      cli::cli_abort("{.arg {arg}} has negative values in {.field {col}}.")
    }
  }
  invisible(NULL)
}

.bedding_key_frames <- function(split_tbl, bed_tbl, keys) {
  s_yr <- split_tbl[["year"]]
  b_yr <- bed_tbl[["year"]]
  if (is.numeric(s_yr) && is.numeric(b_yr)) {
    s_yr <- as.numeric(s_yr)
    b_yr <- as.numeric(b_yr)
  } else {
    s_yr <- as.character(s_yr)
    b_yr <- as.character(b_yr)
  }
  s_list <- list(
    year = s_yr,
    territory = as.character(split_tbl[["territory"]])
  )
  b_list <- list(
    year = b_yr,
    territory = as.character(bed_tbl[["territory"]])
  )
  if ("sub_territory" %in% keys) {
    s_list[["sub_territory"]] <- as.character(split_tbl[["sub_territory"]])
    b_list[["sub_territory"]] <- as.character(bed_tbl[["sub_territory"]])
  }
  list(
    split = tibble::new_tibble(s_list, nrow = nrow(split_tbl)),
    bed = tibble::new_tibble(b_list, nrow = nrow(bed_tbl))
  )
}

.bedding_key_totals <- function(weight, split_keys) {
  if (length(weight) == 0L) {
    return(numeric(0L))
  }
  grp <- vctrs::vec_group_id(split_keys)
  grp_sum <- rowsum(weight, grp, reorder = TRUE)[, 1L]
  unname(grp_sum[grp])
}
