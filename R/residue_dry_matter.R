# Dry-matter content of the residue the commodity balance feeds (whep#1215).
#
# The CBS residue items are composites. "Other crop residues" (2106) is the
# haulm, vines and pods of vegetables, melons, roots and pulses, whose residue
# dry-matter contents in `biomass_coefs` run from 0.13 (tomato) to 0.93
# (lentil). The feed allocator used to convert the whole item with the one
# `Product_kgDM_kgFM` of the `Name_biomass` "Other crop residues", 0.90, so a
# tonne of fresh tomato haulm was booked as 0.9 t of feed dry matter where its
# own coefficient gives 0.13. Measured on the pin at 2010, the crops behind
# 2106 average 0.50 weighted by residue mass and 0.46 weighted by the mass that
# is actually fed, so 2106 feed dry matter was overstated 1.94x; straw (2105)
# averages 0.885 against the 0.876 applied, so it barely moves.
#
# The crop behind each tonne is known where the CBS residue rows are made, and
# lost once they are summed into the item, so the content is computed here from
# the same split: each crop's feed share of its recovered residue
# (`.residue_recovered_split()`, the function `.read_crop_residues()` builds the
# CBS `feed` element with), converted with that crop's `Residue_kgDM_kgFM` and
# summed onto the CBS polity bucket exactly as `.read_crop_residues()` sums it.
# The result is the identity DM(feed) / FM(feed) for each CBS row, not a new
# coefficient.

# Per `(year, polity_code, item_cbs_code)` dry-matter content of the residue
# feed element. `residues` is the output of `get_primary_residues()`, carrying
# both the fresh `value` and its `value_dm`. Legacy `(area_code, year)` frames
# are resolved once at Boundary 1 via `.ensure_polity_key()`.
.residue_feed_kgdm <- function(residues, feed_items = c(2105L, 2106L)) {
  if (!rlang::has_name(residues, "value_dm")) {
    cli::cli_abort(
      c(
        "The crop residues carry no {.field value_dm} column.",
        i = "Pass the output of {.fn get_primary_residues}."
      ),
      class = "whep_residue_no_dry_matter"
    )
  }
  residues <- .ensure_residue_dm_polity(residues)
  feed <- residues |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "value",
      "value_dm"
    ) |>
    dplyr::filter(
      as.integer(.data$item_cbs_code_residue) %in% feed_items,
      !is.na(.data$polity_code)
    )
  if (nrow(feed) == 0L) {
    return(.empty_residue_kgdm())
  }
  split_feed <- feed |>
    .residue_recovered_split(warn = FALSE) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code_residue),
      # `feed_dm_t` is named for dry matter but carries the pin's fresh mass:
      # the destiny rates are unitless, so the split keeps the input's unit.
      feed_fm_t = .data$feed_dm_t,
      feed_true_dm_t = .data$feed_dm_t * .data$value_dm / .data$value
    ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "feed_fm_t",
      "feed_true_dm_t"
    ) |>
    dplyr::filter(.data$feed_fm_t > 0)
  if (nrow(split_feed) == 0L) {
    return(.empty_residue_kgdm())
  }
  dt <- data.table::as.data.table(split_feed)
  agg <- dt[,
    .(
      feed_fm_t = sum(feed_fm_t),
      feed_true_dm_t = sum(feed_true_dm_t)
    ),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  agg |>
    tibble::as_tibble() |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      residue_kgdm_kgfm = .data$feed_true_dm_t / .data$feed_fm_t
    ) |>
    dplyr::filter(!is.na(.data$residue_kgdm_kgfm))
}

# Boundary-1 territorial key normaliser for residue dry-matter tables: trusts
# populated `polity_code` / `reporting_polity_code`, resolves legacy
# `(area_code, year)` once via `.ensure_polity_key()`, and allows all-NA
# unresolved `polity_code` frames through so missing keys filter out cleanly.
.ensure_residue_dm_polity <- function(df) {
  tryCatch(
    .ensure_polity_key(df),
    whep_missing_polity_key = function(e) {
      if (is.data.frame(df) && rlang::has_name(df, "polity_code")) {
        .validate_polity_key_vec(df$polity_code, "polity_code")
        return(df)
      }
      if (is.data.frame(df) && rlang::has_name(df, "reporting_polity_code")) {
        .validate_polity_key_vec(
          df$reporting_polity_code,
          "reporting_polity_code"
        )
        out <- tibble::as_tibble(df)
        out$polity_code <- out$reporting_polity_code
        return(out)
      }
      rlang::cnd_signal(e)
    }
  )
}

.empty_residue_kgdm <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    residue_kgdm_kgfm = numeric()
  )
}

# Replace the item-level dry-matter content of the residue rows with their own
# crop-mix content, where one is supplied. `x` carries `year`, `polity_code`
# (or a Boundary-1 resolvable key), `item_cbs_code` and `product_kgdm_kgfm`.
# `residue_kgdm = NULL` leaves `x` untouched: a caller that supplies no residue
# table has no residue crop mix to apply, which is the case only for hand-built
# fixtures.
#
# A residue row the table does not cover keeps the item coefficient and is
# named, with its mass, when `mass_col` is given. It should not happen on the
# build path, where the table and the CBS rows come from the same residues.
.apply_residue_kgdm <- function(x, residue_kgdm, mass_col = NULL) {
  if (is.null(residue_kgdm)) {
    return(x)
  }
  x_pol <- .ensure_residue_dm_polity(x)$polity_code
  kgdm_keyed <- .ensure_residue_dm_polity(residue_kgdm)
  out <- x |>
    dplyr::mutate(
      .year = as.integer(.data$year),
      .polity_key = as.character(x_pol),
      .item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    dplyr::left_join(
      kgdm_keyed |>
        dplyr::transmute(
          .year = as.integer(.data$year),
          .polity_key = as.character(.data$polity_code),
          .item_cbs_code = as.integer(.data$item_cbs_code),
          residue_kgdm_kgfm = .data$residue_kgdm_kgfm
        ),
      by = c(".year", ".polity_key", ".item_cbs_code"),
      relationship = "many-to-one",
      na_matches = "never"
    )
  if (!is.null(mass_col)) {
    .warn_residue_kgdm_gap(out, mass_col)
  }
  out |>
    dplyr::mutate(
      product_kgdm_kgfm = dplyr::coalesce(
        .data$residue_kgdm_kgfm,
        .data$product_kgdm_kgfm
      )
    ) |>
    dplyr::select(
      -".year",
      -".polity_key",
      -".item_cbs_code",
      -"residue_kgdm_kgfm"
    )
}

# Residue feed the crop-mix table did not cover keeps the item coefficient;
# name how much, so a desync between the table and the CBS is visible.
.warn_residue_kgdm_gap <- function(
  out,
  mass_col,
  feed_items = c(2105L, 2106L)
) {
  gap <- out$.item_cbs_code %in% feed_items & is.na(out$residue_kgdm_kgfm)
  if (!any(gap)) {
    return(invisible(NULL))
  }
  mass_t <- round(sum(out[[mass_col]][gap], na.rm = TRUE))
  n_rows <- sum(gap)
  cli::cli_warn(c(
    "!" = "{n_rows} residue feed rows ({mass_t} t fresh) have no crop-mix
       dry-matter content, so they keep the item's single coefficient.",
    "i" = "That coefficient is the one whep#1215 replaced; for
       {.val Other crop residues} it overstates dry matter about 1.9x."
  ))
  invisible(NULL)
}
