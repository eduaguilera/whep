# The embodied-nitrogen trade footprint (SJOS-N Module 4, Task 4.3). Traces one
# per-crop nitrogen category (exceedance / within-boundary / total surplus)
# through WHEP's FABIO footprint framework and splits the consumption-side
# embodied nitrogen into domestic vs traded, mirroring Global's FP_all_N /
# FP_food_all_N (Global/R/sjos_n.r). The per-item_cbs granularity that
# build_n_exceedance_extension() preserves (locked plan decision 14) is what
# makes the trace possible: the footprint attributes each crop's nitrogen to the
# final consumer, so origin_area == target_area is domestic and the rest traded.
# Origin area/item and final-demand identity are retained, and optional producer
# SJOS/nourishment classes are joined rather than collapsed away. An optional
# consumer-side country-year table joins on target_area and year, so exceedance
# can be cross-tabulated by the consuming country's nourishment class; consumer
# country-years with no class stay NA and are counted, never dropped.

#' Build the embodied-nitrogen trade footprint.
#'
#' @description
#' Trace a per-crop nitrogen category through the FABIO footprint framework and
#' return the consumption-side embodied nitrogen split into domestic and traded
#' flows. The `category` selects which nitrogen mass is carried as the footprint
#' intensity (see [build_n_exceedance_extension()]): `"exceedance"` (default),
#' `"within_boundary"`, or `"production"` (the crop's harvest removal:
#' harvested product plus used residue plus grazed forage).
#'
#' The pipeline is [build_n_exceedance_extension()] to assemble the extension,
#' [build_footprint()] to trace it through the multi-regional input-output model,
#' then a domestic-versus-traded relabelling of the tidy flows: a flow is
#' `"Domestic consumption"` when the nitrogen is emitted and consumed in the same
#' area (`origin_area == target_area`) and `"Traded"` otherwise. Two outputs are
#' returned, mirroring Global's `FP_all_N` and `FP_food_all_N`: `fp_all` is the
#' embodied nitrogen across all final-demand categories, `fp_food` is the subset
#' consumed as food (`target_fd == "food"`).
#' Signed crop attributions are traced as separate positive and negative linear
#' extensions and recombined. Explicit undefined-attribution residuals are
#' rejected by [build_n_exceedance_extension()] before tracing.
#'
#' @param exceedance A [build_n_boundary_exceedance()] country-resolution output
#'   passed straight to [build_n_exceedance_extension()]. Not needed when
#'   `example = TRUE`.
#' @param io Optional pre-built [build_io_model()] result reused across
#'   extensions. When `NULL` (default), [build_footprint()] builds it for `years`
#'   from the package inputs (the real-data path, an integration wiring step).
#' @param category Which per-crop nitrogen mass to trace: `"exceedance"`
#'   (default), `"within_boundary"`, or `"production"`. Validated with
#'   [rlang::arg_match()].
#' @param years Years to trace. Defaults to the years present in the extension;
#'   ignored when `io` is supplied.
#' @param data Optional named list of injected inputs. `data$fp_flows` supplies
#'   pre-traced tidy footprint flows (as from [build_footprint()]) directly,
#'   bypassing the model build, for testing the split logic in isolation.
#'   `data$origin_classes` may supply producer classifications keyed by `year`,
#'   `polity_code` (or legacy `area_code`), `item_cbs_code` (for example
#'   [classify_sjos_n()] output). `data$target_classes` may supply consumer
#'   classifications, one row per country-year keyed by `year` and
#'   `polity_code` (or legacy `area_code`), carrying `nourish` (for example
#'   [normalize_nourishment()] output) and optionally a country-year
#'   `boundary_side` and `sjos_class`. They join on `target_polity_code` and
#'   `year` as `target_nourish`, `target_boundary_side` and
#'   `target_sjos_class`. A consumer polity with no row in the table is
#'   reported as unclassified. This function classifies nothing: a country-year
#'   boundary class is the caller's to classify after aggregation, and a table
#'   with more than one class per country-year (a crop-level [classify_sjos_n()]
#'   output, for instance) aborts rather than duplicating flows.
#' @param example If `TRUE`, return a small hardcoded fixture instead of running
#'   the pipeline. Defaults to `FALSE`.
#'
#' @return A named list with two tibbles:
#'   - `fp_all`: embodied nitrogen by `year`, producer `origin_area` /
#'     `origin_item`, consumer `target_area` / `target_item`, `target_fd`,
#'     `origin` (`"Domestic consumption"` or `"Traded"`), `item_cbs_code`
#'     (an alias of `target_item`) and `impact_u` (tonnes N), stamped with the
#'     traced `category`, optional producer classes and, when
#'     `data$target_classes` is supplied, the `target_*` consumer classes.
#'   - `fp_food`: `fp_all` restricted to food consumption (`target_fd ==
#'     "food"`).
#'   - `target_class_diag`: only when `data$target_classes` is supplied. One row
#'     per output table (`table`, `"fp_all"` or `"fp_food"`) and every `year`
#'     in `fp_all`, zero-filled where `fp_food` has no flows that year: the
#'     flow and consumer-area counts, `impact_u` (tonnes N), and how many flows,
#'     consumer areas and tonnes N went to a country-year with no `nourish`
#'     class (`n_flows_unclassified`, `n_target_areas_unclassified`,
#'     `impact_u_unclassified`). Those flows keep `NA` in `target_nourish` and
#'     stay in the tables; a warning of class
#'     `whep_sjos_fp_unclassified_target` names the consumer areas.
#'
#' @export
#' @examples
#' build_sjos_n_footprint(example = TRUE)
build_sjos_n_footprint <- function(
  exceedance = NULL,
  io = NULL,
  category = c("exceedance", "within_boundary", "production"),
  years = NULL,
  data = list(),
  example = FALSE
) {
  if (example) {
    return(.ex_build_sjos_n_footprint())
  }
  category <- rlang::arg_match(category)
  flows <- .sjos_fp_flows(exceedance, io, category, years, data)
  entered <- .sjos_fp_enter_flows(flows)
  target_classes <- .sjos_fp_target_class_table(data[["target_classes"]])
  fp_all <- .sjos_fp_consumption(
    entered$data,
    category,
    data$origin_classes,
    target_classes
  ) |>
    .sjos_fp_exit_flows(entered) |>
    whep_carry_access(
      exceedance,
      io,
      flows,
      data$origin_classes,
      data$target_classes
    )
  is_food <- !is.na(fp_all[["target_fd"]]) & fp_all[["target_fd"]] == "food"
  fp_food <- vctrs::vec_slice(fp_all, is_food) |>
    whep_carry_access(fp_all)
  out <- list(
    fp_all = fp_all,
    fp_food = fp_food
  )
  if (is.null(target_classes)) {
    return(out)
  }
  out$target_class_diag <- .sjos_fp_target_class_diag(out) |>
    whep_carry_access(fp_all)
  .sjos_fp_warn_unclassified(out$fp_all)
  out
}

# ---- Private helpers -------------------------------------------------------

# Trace the chosen nitrogen category to tidy footprint flows, or take pre-traced
# flows injected via data$fp_flows (the isolated split-logic test seam).
.sjos_fp_flows <- function(exceedance, io, category, years, data) {
  if (rlang::has_name(data, "fp_flows")) {
    return(tibble::as_tibble(data$fp_flows))
  }
  extension <- build_n_exceedance_extension(exceedance, category)
  if (all(extension$impact_u >= 0)) {
    return(build_footprint(
      extension,
      years = years,
      io = io,
      value_col = "impact_u"
    ))
  }
  .sjos_fp_trace_signed(extension, io, years)
}

# The generic footprint engine intentionally publishes positive flows only.
# A signed crop attribution is therefore traced as two non-negative linear
# extensions and recombined afterwards. This preserves Eduardo's signed-share
# rule without changing the generic engine's contract or dropping negative
# crop contributions.
.sjos_fp_trace_signed <- function(extension, io, years) {
  flows <- dplyr::bind_rows(
    .sjos_fp_trace_part(extension, io, years, 1),
    .sjos_fp_trace_part(extension, io, years, -1)
  )
  if (nrow(flows) == 0L) {
    return(flows)
  }
  key <- setdiff(names(flows), "value")
  dt <- data.table::as.data.table(flows)
  agg <- dt[, .(value = sum(value)), by = key]
  agg <- agg[value != 0]
  tibble::new_tibble(as.list(agg), nrow = nrow(agg))
}

.sjos_fp_trace_part <- function(extension, io, years, sign) {
  part <- dplyr::mutate(
    extension,
    impact_u = pmax(sign * .data$impact_u, 0)
  ) |>
    dplyr::filter(.data$impact_u > 0)
  if (nrow(part) == 0L) {
    return(NULL)
  }
  build_footprint(
    part,
    years = years,
    io = io,
    value_col = "impact_u"
  ) |>
    dplyr::mutate(value = sign * .data$value)
}

# Boundary-1 territorial key normaliser for footprint flows: native IO/flow
# tables carry `origin_polity_code` and `target_polity_code` untouched; legacy
# `origin_area`/`target_area` flows resolve once here and restore only at exit.
.sjos_fp_enter_flows <- function(flows) {
  .check_columns(
    flows,
    c("year", "origin_item", "target_item", "target_fd", "value"),
    "footprint flows"
  )
  is_legacy <- rlang::has_name(flows, "origin_area") ||
    rlang::has_name(flows, "target_area")
  orig <- .nb_enter_polity(
    flows,
    polity_col = "origin_polity_code",
    area_col = "origin_area",
    legacy = is_legacy
  )
  targ <- .nb_enter_polity(
    orig$data,
    polity_col = "target_polity_code",
    area_col = "target_area",
    legacy = is_legacy
  )
  list(
    data = targ$data,
    legacy = is_legacy,
    origin_map = orig$map,
    target_map = targ$map
  )
}

.sjos_fp_exit_flows <- function(df, entered) {
  if (!isTRUE(entered$legacy)) {
    return(df)
  }
  df |>
    .nb_exit_polity(
      list(legacy = TRUE, map = entered$origin_map),
      polity_col = "origin_polity_code",
      area_col = "origin_area"
    ) |>
    .nb_exit_polity(
      list(legacy = TRUE, map = entered$target_map),
      polity_col = "target_polity_code",
      area_col = "target_area"
    )
}

# Relabel each flow domestic vs traded and aggregate the consumption-side
# embodied nitrogen by consuming polity, origin split, and consumed crop.
.sjos_fp_consumption <- function(
  flows,
  category,
  origin_classes = NULL,
  target_classes = NULL
) {
  orig_pol <- flows[["origin_polity_code"]]
  targ_pol <- flows[["target_polity_code"]]
  val_vec <- flows[["value"]]
  origin_vec <- data.table::fifelse(
    orig_pol == targ_pol,
    "Domestic consumption",
    "Traded"
  )
  dt <- data.table::data.table(
    year = flows[["year"]],
    origin_polity_code = orig_pol,
    origin_item = flows[["origin_item"]],
    target_polity_code = targ_pol,
    target_item = flows[["target_item"]],
    target_fd = flows[["target_fd"]],
    origin = origin_vec,
    value = val_vec
  )
  if (!anyNA(val_vec)) {
    agg <- dt[,
      .(impact_u = sum(value)),
      by = c(
        "year",
        "origin_polity_code",
        "origin_item",
        "target_polity_code",
        "target_item",
        "target_fd",
        "origin"
      )
    ]
  } else {
    data.table::set(dt, j = "fep_ok", value = as.integer(!is.na(val_vec)))
    agg <- dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c(
        "year",
        "origin_polity_code",
        "origin_item",
        "target_polity_code",
        "target_item",
        "target_fd",
        "origin"
      ),
      .SDcols = c("value", "fep_ok")
    ]
    all_na <- agg[["fep_ok"]] == 0L
    if (any(all_na)) {
      agg[["value"]][all_na] <- NA_real_
    }
    data.table::set(agg, j = "fep_ok", value = NULL)
    data.table::setnames(agg, "value", "impact_u")
  }
  n_out <- nrow(agg)
  out_cols <- c(
    as.list(agg),
    list(
      item_cbs_code = agg[["target_item"]],
      category = rep.int(category, n_out)
    )
  )
  out <- tibble::new_tibble(out_cols, nrow = n_out)
  out |>
    .sjos_fp_join_origin_classes(origin_classes) |>
    .sjos_fp_join_target_classes(target_classes)
}

.sjos_fp_join_origin_classes <- function(flows, origin_classes) {
  if (is.null(origin_classes)) {
    return(flows)
  }
  .check_columns(
    origin_classes,
    c("year", "item_cbs_code"),
    "origin_classes"
  )
  origin_classes <- .nb_enter_polity(origin_classes, legacy = FALSE)$data
  class_cols <- intersect(
    c("nourish", "boundary_side", "sjos_class"),
    names(origin_classes)
  )
  classes <- origin_classes |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      dplyr::all_of(class_cols)
    ) |>
    dplyr::rename(
      origin_polity_code = "polity_code",
      origin_item = "item_cbs_code"
    ) |>
    dplyr::distinct()
  key_cols <- c("year", "origin_polity_code", "origin_item")
  if (length(class_cols) == 0L) {
    return(flows)
  }
  if (
    vctrs::vec_duplicate_any(classes[key_cols]) ||
      any(class_cols %in% names(flows))
  ) {
    return(dplyr::left_join(
      flows,
      classes,
      by = key_cols,
      relationship = "many-to-one"
    ))
  }
  .fep_attach_lookup_cols(flows, classes, key_cols, class_cols)
}

.fep_attach_lookup_cols <- function(flows, lookup, key_cols, val_cols) {
  idx <- vctrs::vec_match(flows[key_cols], lookup[key_cols])
  out_cols <- as.list(flows)
  for (cc in val_cols) {
    out_cols[[cc]] <- vctrs::vec_slice(lookup[[cc]], idx)
  }
  tibble::new_tibble(out_cols, nrow = nrow(flows))
}

# The consumer-side class table, reduced to one row per country-year and renamed
# onto the flow keys (target_polity_code, target_*). Returns NULL when none is
# given, so the producer-side output is untouched.
.sjos_fp_target_class_table <- function(target_classes) {
  if (is.null(target_classes)) {
    return(NULL)
  }
  .check_columns(
    target_classes,
    c("year", "nourish"),
    "target_classes"
  )
  target_classes <- .nb_enter_polity(target_classes, legacy = FALSE)$data
  class_cols <- intersect(
    c("nourish", "boundary_side", "sjos_class"),
    names(target_classes)
  )
  classes <- target_classes |>
    dplyr::select("year", "polity_code", dplyr::all_of(class_cols)) |>
    dplyr::distinct()
  .sjos_fp_check_country_year(classes)
  classes |>
    dplyr::rename(target_polity_code = "polity_code") |>
    dplyr::rename_with(\(x) paste0("target_", x), dplyr::all_of(class_cols))
}

# A consumer class is a country-year property. Two classes for one country-year
# would duplicate every flow into it, so the table is refused instead. The usual
# cause is a crop-level table, whose boundary side differs between crops: the
# consumer's boundary class is classified after aggregation, by the caller.
.sjos_fp_check_country_year <- function(classes) {
  dup <- classes |>
    dplyr::count(.data$year, .data$polity_code) |>
    dplyr::filter(.data$n > 1L)
  if (nrow(dup) == 0L) {
    return(invisible())
  }
  cli::cli_abort(c(
    "{.arg target_classes} must hold one class per country-year.",
    "x" = "{nrow(dup)} country-year{?s} carr{?ies/y} more than one class, for
           example polity {.val {dup$polity_code[[1]]}} in
           {.val {dup$year[[1]]}}.",
    "i" = "A crop-level table such as {.fn classify_sjos_n} output has a
           boundary side per crop. Classify the consumer country-year after
           aggregation and supply that table, or supply {.field nourish}
           alone."
  ))
}

# Left join, so a consumer country-year missing from the table keeps its flows
# with NA classes. The diagnostic and warning below count those flows.
.sjos_fp_join_target_classes <- function(flows, target_classes) {
  if (is.null(target_classes)) {
    return(flows)
  }
  key_cols <- c("year", "target_polity_code")
  val_cols <- setdiff(names(target_classes), key_cols)
  .fep_attach_lookup_cols(flows, target_classes, key_cols, val_cols)
}

# Coverage of the consumer join per output table and year. A flow is
# unclassified when its consumer country-year has no nourish class, whether the
# country-year is absent from the table or present with NA. Every table gets a
# row for every year fp_all covers: fp_food can have no flows in a year, and a
# missing row would read as a gap in the diagnostic rather than as zero flows.
.sjos_fp_target_class_diag <- function(out) {
  years <- sort(unique(out$fp_all$year))
  target_col <- .sjos_fp_target_col(out$fp_all)
  tbl_names <- c("fp_all", "fp_food")
  parts <- lapply(tbl_names, function(nm) {
    .fep_target_diag_one(out[[nm]], nm, target_col, years)
  })
  dplyr::bind_rows(parts)
}

.fep_target_diag_one <- function(fp, nm, target_col, years) {
  n_yr <- length(years)
  if (n_yr == 0L) {
    return(tibble::tibble(
      table = character(),
      year = fp[["year"]],
      n_flows = integer(),
      n_flows_unclassified = integer(),
      n_target_areas = integer(),
      n_target_areas_unclassified = integer(),
      impact_u = numeric(),
      impact_u_unclassified = numeric()
    ))
  }
  n_flows <- integer(n_yr)
  n_flows_u <- integer(n_yr)
  n_areas <- integer(n_yr)
  n_areas_u <- integer(n_yr)
  imp <- numeric(n_yr)
  imp_u <- numeric(n_yr)
  if (nrow(fp) > 0L) {
    yr_idx <- match(fp[["year"]], years)
    uncl <- is.na(fp[["target_nourish"]])
    targs <- fp[[target_col]]
    vals <- fp[["impact_u"]]
    by_yr <- split(seq_len(nrow(fp)), yr_idx)
    for (k_str in names(by_yr)) {
      k <- as.integer(k_str)
      rows <- by_yr[[k_str]]
      u_rows <- rows[uncl[rows]]
      n_flows[k] <- length(rows)
      n_flows_u[k] <- length(u_rows)
      n_areas[k] <- data.table::uniqueN(targs[rows])
      n_areas_u[k] <- if (length(u_rows) == 0L) {
        0L
      } else {
        data.table::uniqueN(targs[u_rows])
      }
      imp[k] <- sum(vals[rows])
      imp_u[k] <- if (length(u_rows) == 0L) 0 else sum(vals[u_rows])
    }
  }
  tibble::new_tibble(
    list(
      table = rep.int(nm, n_yr),
      year = years,
      n_flows = n_flows,
      n_flows_unclassified = n_flows_u,
      n_target_areas = n_areas,
      n_target_areas_unclassified = n_areas_u,
      impact_u = imp,
      impact_u_unclassified = imp_u
    ),
    nrow = n_yr
  )
}

.sjos_fp_target_col <- function(fp) {
  if (rlang::has_name(fp, "target_polity_code")) {
    "target_polity_code"
  } else {
    "target_area"
  }
}

# fp_food is a subset of fp_all, so warning on fp_all covers both tables.
.sjos_fp_warn_unclassified <- function(fp_all) {
  miss <- is.na(fp_all[["target_nourish"]])
  n_missing <- sum(miss)
  if (n_missing == 0L) {
    return(invisible())
  }
  # cli takes the quantity for {?} from the last value before it, and a numeric
  # vector longer than one is not a valid quantity (it aborts). Every plural
  # below is therefore pinned with cli::qty() to a scalar count.
  n_flows <- nrow(fp_all)
  target_col <- .sjos_fp_target_col(fp_all)
  areas <- as.character(sort(unique(fp_all[[target_col]][miss])))
  miss_impact <- sum(fp_all[["impact_u"]][miss])
  tot_impact <- sum(fp_all[["impact_u"]])
  cli::cli_warn(
    c(
      "!" = "{cli::qty(n_missing)}{n_missing} footprint flow{?s} (of {n_flows})
             {cli::qty(n_missing)}{?goes/go} to a consumer country-year with no
             {.field nourish} class; {.field target_nourish} is NA on
             {cli::qty(n_missing)}{?it/them}.",
      "i" = "They carry {signif(miss_impact, 4)} of
             {signif(tot_impact, 4)} t N and stay in the output.",
      "i" = "{cli::qty(length(areas))}Consumer area{?s}: {.val {areas}}."
    ),
    class = "whep_sjos_fp_unclassified_target"
  )
}
