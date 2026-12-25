#' Estimate livestock nitrogen, carbon and volatile-solids excretion.
#'
#' @description
#' Converts realised feed intake (the output of [redistribute_feed()]) into
#' excreted nitrogen, carbon and volatile solids per
#' `year x territory x sub_territory x livestock_category`. All excretion methods
#' share one canonical nitrogen intake,
#' `n_intake = sum(intake_dm_t * feed_n_content)`, so the methods are directly
#' comparable.
#'
#' Carbon is the carbon of the excreted organic matter,
#' `vs_excretion * c_vs_fraction`, so it inherits the intake-and-digestibility
#' mass balance of the volatile solids. Urine carbon is not part of the
#' volatile solids under `method_vs = "intake_digestibility"` and is not
#' counted: at a C:N near 0.9 it is under a tenth of a dairy cow's excreted
#' carbon (Dijkstra et al. 2018, Table 5) and is respired within days of
#' deposition, so it never reaches the soil carbon this feeds.
#'
#' @details
#' The default `c_vs_fraction` of 0.47 kg C per kg of volatile solids is the
#' carbon content of the components that make up faecal organic matter in
#' Dijkstra et al. (2018, Front. Sustain. Food Syst. 2:63,
#' \doi{10.3389/fsufs.2018.00063}, Table 1): fibre 0.44, microbial organic
#' matter 0.47, protein 0.52 and lipids 0.75 g C per g dry matter, weighted
#' towards the fibre and microbial debris that dominate faeces. Measured
#' manures bracket it: 0.52 for fresh bedded dairy manure (Choi et al. 2022,
#' PeerJ 10:e14134, \doi{10.7717/peerj.14134}, Table 1: 43.3% C and 83.3% VS
#' of dry matter) and 0.39-0.46 for stored cattle and pig manure (Baek et al.
#' 2020, Int. J. Environ. Res. Public Health 17:4737,
#' \doi{10.3390/ijerph17134737}, Table 1).
#'
#' ## Digestibility
#'
#' Digestibility here is the digestible share of the feed's gross energy
#' (DE), which is what IPCC (2019) Eq. 10.24 uses for volatile solids. The
#' per-feed-quality values are a scaffold anchored on the GLEAM 3.0
#' ruminant feed table ([gleam_feed_digestibility]: fresh grass 66 and hay
#' 58, straws 44-47) and are applied to every species under
#' `"feed_quality"`. Under `"species_feed_quality"` three of them are
#' replaced by the representative values of the IPCC 2019 Refinement,
#' Vol. 4, Ch. 10, Table 10.2 (Updated), taking the mid-point of each range:
#'
#' * pigs, `high_quality`: 0.85, growing swine in confinement (80-90).
#'   Market swine are the chain's representative pig category; mature
#'   confined swine are 70-80. The GLEAM 3.0 pig feed table ([gleam_feed_conversion_ratios], Table
#'   S.3.4) agrees: maize 88, wheat 83, barley 76, soybean meal 80.
#' * pigs, `scavenging`: 0.60, free-range swine (50-70).
#' * poultry, `high_quality`: 0.89, broilers in confinement (85-93).
#'   Broilers are the representative poultry category of the whole manure
#'   chain; layers in confinement are 70-80.
#'
#' Every other livestock category and feed quality keeps the scaffold value
#' (rabbits too, although they borrow the swine coefficients elsewhere), and
#' so does crop-residue feed for pigs and poultry: the GLEAM pig table gives
#' straw 49 and crop tops 52, the same as the ruminant straws.
#'
#' @param intake A tibble of realised feed intake with at least `year`,
#'   `territory` (or `polity_code` / `reporting_polity_code`), `sub_territory`,
#'   `livestock_category`, `item_cbs_code`, `feed_quality` and `intake_dm_t`
#'   (the default `format = "redistribute"` output of [get_feed_intake()] or
#'   [redistribute_feed()]). The reshaped CBS view
#'   (`get_feed_intake(format = "cbs")`) does not fit: it carries
#'   `live_anim_code` and `intake_dry_matter` instead of `intake_dm_t`, and is
#'   refused with a pointer to [get_feed_intake()] / [redistribute_feed()].
#'   `territory` carries the row's `polity_code` (e.g. `"ESP-1800-2025"`),
#'   populated automatically when `intake` supplies `polity_code` or
#'   `reporting_polity_code` without a `territory` column.
#' @param options A named list of method options:
#'   * `method`: `"intake_minus_retention"` (default,
#'     `n_intake * (1 - n_retention_frac)`) or `"intake_minus_product_n"`
#'     (`n_intake - product_n`).
#'   * `method_vs`: `"intake_digestibility"` (default,
#'     `intake_dm_t * (1 - digestibility) * (1 - ash)`).
#'   * `method_digestibility`: where `digestibility` comes from.
#'     `"species_feed_quality"` (default) looks it up per species and feed
#'     quality: pigs and poultry fed concentrates digest far more of them
#'     than a ruminant does, so they take the IPCC (2019) Table 10.2
#'     (Updated) values for confined monogastrics; see Details.
#'     `"feed_quality"` is the earlier species-blind lookup, one value per
#'     feed quality for every species, kept for comparison (whep#1007).
#'   * `method_c`: `"volatile_solids"` (the only method,
#'     `vs_excretion * c_vs_fraction`). The route it replaced,
#'     `n_excretion` times the `bio_coefs` `Excreta` C:N, is deliberately not
#'     offered as an alternative: it applied a fresh-dung C:N to
#'     whole-excreta nitrogen, some 60% of which is urinary and carries almost
#'     no carbon, and returned 0.73 kg C per kg of volatile solids -- above
#'     pure protein, so not a composition organic matter can have (whep#1006).
#'     A route that cannot be right is not a sensitivity case, so this option
#'     names the algebra behind `c_excretion` rather than a choice, and
#'     `method_c_excretion` has one value until a second defensible method
#'     exists (whep#1100).
#'   * `c_vs_fraction`: carbon per unit of volatile solids, kg C / kg VS.
#'     Default 0.47; see Details.
#'   * `forage_n`: nitrogen content of the grazed forage that intake rows with
#'     no `item_cbs_code` take. `"assumed_midrange"` (default, 0.02 kg N/kg DM,
#'     an assumed unverified value), `"gleam_grass_fresh"` (0.022),
#'     `"gleam_grass_hay"` (0.017) and `"gleam_grass_mean"` from GLEAM 3.0
#'     Supplement S1 Tab. S.3.3, or `"biomass_coefs_grass"` (0.0174) from the
#'     `bio_coefs` `Grass` row.
#'   * `product_n`: a tibble (`year`, `territory`, `sub_territory`,
#'     `livestock_category`, `product_n`) required by `"intake_minus_product_n"`.
#'
#' @return A tibble with one row per
#'   `year x territory x sub_territory x livestock_category` and columns
#'   `n_intake`, `n_excretion`, `c_excretion`, `vs_excretion`,
#'   `method_n_excretion`, `method_vs`, `method_digestibility`,
#'   `method_c_excretion` and `method_forage_n`.
#' @export
#' @examples
#' intake <- tibble::tribble(
#'   ~year, ~territory,      ~sub_territory, ~livestock_category,
#'   ~item_cbs_code, ~feed_quality,  ~intake_dm_t,
#'   2020L, "ESP-1800-2025", NA,             "Cattle_milk",
#'   2513L,          "high_quality", 100,
#'   2020L, "ESP-1800-2025", NA,             "Cattle_milk",
#'   NA,             "grass",        500
#' )
#' estimate_n_excretion(intake)
estimate_n_excretion <- function(intake, options = list()) {
  opt <- .excretion_options(options)
  .check_cbs_shaped_intake(intake)
  intake_in <- .ensure_excretion_territory(intake)
  .check_intake_cols(intake_in)

  agg <- .excretion_aggregate(intake_in, opt)
  agg <- .calc_excretion_n(agg, opt)
  n_out <- nrow(agg)
  out <- tibble::new_tibble(
    list(
      year = agg$year,
      territory = agg$territory,
      sub_territory = agg$sub_territory,
      livestock_category = agg$livestock_category,
      n_intake = agg$n_intake,
      n_excretion = agg$n_excretion,
      c_excretion = agg$vs_excretion * opt$c_vs_fraction,
      vs_excretion = agg$vs_excretion,
      method_n_excretion = rep(opt$method, n_out),
      method_vs = rep(opt$method_vs, n_out),
      method_digestibility = rep(opt$method_digestibility, n_out),
      method_c_excretion = rep(opt$method_c, n_out),
      method_forage_n = rep(opt$forage_n, n_out)
    ),
    nrow = n_out
  )
  whep_carry_access(out, intake, opt$product_n)
}

# Private helpers ----

.excretion_cache <- new.env(parent = emptyenv())

.excretion_options <- function(options) {
  opt <- utils::modifyList(
    list(
      method = "intake_minus_retention",
      method_vs = "intake_digestibility",
      method_digestibility = "species_feed_quality",
      method_c = "volatile_solids",
      c_vs_fraction = .excreta_c_vs_fraction(),
      forage_n = "assumed_midrange",
      product_n = NULL
    ),
    options
  )
  methods <- c("intake_minus_retention", "intake_minus_product_n")
  if (!opt$method %in% methods) {
    cli::cli_abort(
      "Unknown {.arg method} {.val {opt$method}}. Use one of {.val {methods}}."
    )
  }
  # Single-valued, but validated the same way as every other selector, so the
  # error names what IS accepted and an absent or non-string option cannot
  # slip through a zero-length `%in%` test.
  opt$method_vs <- rlang::arg_match0(
    opt$method_vs,
    "intake_digestibility",
    arg_nm = "method_vs"
  )
  opt$method_digestibility <- rlang::arg_match0(
    opt$method_digestibility,
    c("species_feed_quality", "feed_quality"),
    arg_nm = "method_digestibility"
  )
  opt$method_c <- rlang::arg_match0(
    opt$method_c,
    "volatile_solids",
    arg_nm = "method_c"
  )
  .check_c_vs_fraction(opt$c_vs_fraction)
  opt$forage_n <- rlang::arg_match0(
    opt$forage_n,
    .forage_n_methods(),
    arg_nm = "forage_n"
  )
  if (opt$method == "intake_minus_product_n" && is.null(opt$product_n)) {
    cli::cli_abort(
      "{.val intake_minus_product_n} needs {.arg product_n} in {.arg options}."
    )
  }
  opt
}

.excretion_required_cols <- function() {
  c(
    "year",
    "territory",
    "sub_territory",
    "livestock_category",
    "item_cbs_code",
    "feed_quality",
    "intake_dm_t"
  )
}

# Promote `polity_code` or `reporting_polity_code` to `territory` when absent.
.ensure_excretion_territory <- function(df) {
  if (!is.data.frame(df) || rlang::has_name(df, "territory")) {
    return(df)
  }
  has_key <- .has_populated_polity_key(df, "polity_code") ||
    .has_populated_polity_key(df, "reporting_polity_code")
  if (!has_key) {
    return(df)
  }
  resolved <- .ensure_polity_key(df)
  resolved$territory <- as.character(resolved$polity_code)
  resolved
}

.check_cbs_shaped_intake <- function(intake) {
  if (!is.data.frame(intake)) {
    return(invisible(NULL))
  }
  req <- .excretion_required_cols()
  # `get_feed_intake(format = "cbs")` returns the reshaped CBS allocation
  # (`live_anim_code`, `supply`, `intake_dry_matter`), not the canonical
  # `redistribute_feed()` rows read here. The two vocabularies share only `year`
  # and `item_cbs_code`, and no mapping between them is lossless (whep#181), so
  # name the right source instead of only listing columns.
  cbs_shaped <- c("live_anim_code", "intake_dry_matter")
  has_terr <- rlang::has_name(intake, "territory") ||
    .has_populated_polity_key(intake, "polity_code") ||
    .has_populated_polity_key(intake, "reporting_polity_code")
  has_canonical <- has_terr &&
    all(rlang::has_name(intake, setdiff(req, "territory")))
  if (!has_canonical && all(rlang::has_name(intake, cbs_shaped))) {
    cli::cli_abort(
      c(
        "{.arg intake} looks like {.code get_feed_intake(format = \"cbs\")}
         output, which {.fn estimate_n_excretion} cannot read.",
        i = "Pass {.fn get_feed_intake} (default {.code format = \"redistribute\"})
             or {.fn redistribute_feed} output, with columns {.field {req}}."
      ),
      class = c("whep_error_schema_violation", "whep_error_table_schema")
    )
  }
  invisible(NULL)
}

.check_intake_cols <- function(intake) {
  req <- .excretion_required_cols()
  assert_table_schema(intake, .seam_schema(intake, req), "intake")
  invisible(NULL)
}

# Vectorised lookup + aggregation of feed N intake and volatile-solids dry
# matter directly on the intake columns (no full-table copies via left_join).
.excretion_aggregate <- function(intake, opt) {
  n_rows <- nrow(intake)
  if (n_rows == 0L) {
    return(tibble::new_tibble(
      list(
        year = intake$year[0L],
        territory = intake$territory[0L],
        sub_territory = intake$sub_territory[0L],
        livestock_category = intake$livestock_category[0L],
        bo_category = character(),
        n_intake = numeric(),
        vs_excretion = numeric()
      ),
      nrow = 0L
    ))
  }
  bridge <- .species_taxonomy_bridge()
  lc_vocab <- bridge$livestock_category
  lc_idx <- match(intake$livestock_category, lc_vocab)
  if (anyNA(lc_idx)) {
    bad <- unique(intake$livestock_category[is.na(lc_idx)])
    cli::cli_abort(
      "No taxonomy bridge row for livestock_category {.val {bad}}."
    )
  }

  forage <- .forage_n_kgn_kgdm(opt$forage_n)
  feed_n <- .lookup_feed_n(intake$item_cbs_code, forage)
  ash_by_lc <- .lookup_ash_by_lc(bridge$species_gen)
  vs_fac <- .lookup_vs_factor(
    lc_idx,
    intake$feed_quality,
    lc_vocab,
    ash_by_lc,
    opt$method_digestibility
  )

  dm <- as.numeric(intake$intake_dm_t)
  sub_t <- intake$sub_territory
  all_na_sub <- all(is.na(sub_t))
  if (all_na_sub) {
    dt <- data.table::setDT(list(
      year = intake$year,
      territory = intake$territory,
      .lc_idx = lc_idx,
      .n_in = dm * feed_n,
      .vs_dm = dm * vs_fac
    ))
    out <- dt[,
      .(
        n_intake = sum(.n_in, na.rm = TRUE),
        vs_excretion = sum(.vs_dm, na.rm = TRUE)
      ),
      by = c("year", "territory", ".lc_idx")
    ]
    n_out <- nrow(out)
    out_lc <- out[[".lc_idx"]]
    return(tibble::new_tibble(
      list(
        year = out$year,
        territory = out$territory,
        sub_territory = rep(sub_t[1L], n_out),
        livestock_category = lc_vocab[out_lc],
        bo_category = bridge$bo_category[out_lc],
        n_intake = out$n_intake,
        vs_excretion = out$vs_excretion
      ),
      nrow = n_out
    ))
  }

  dt <- data.table::setDT(list(
    year = intake$year,
    territory = intake$territory,
    sub_territory = sub_t,
    .lc_idx = lc_idx,
    .n_in = dm * feed_n,
    .vs_dm = dm * vs_fac
  ))
  out <- dt[,
    .(
      n_intake = sum(.n_in, na.rm = TRUE),
      vs_excretion = sum(.vs_dm, na.rm = TRUE)
    ),
    by = c("year", "territory", "sub_territory", ".lc_idx")
  ]
  n_out <- nrow(out)
  out_lc <- out[[".lc_idx"]]
  tibble::new_tibble(
    list(
      year = out$year,
      territory = out$territory,
      sub_territory = out$sub_territory,
      livestock_category = lc_vocab[out_lc],
      bo_category = bridge$bo_category[out_lc],
      n_intake = out$n_intake,
      vs_excretion = out$vs_excretion
    ),
    nrow = n_out
  )
}

.excretion_feed_n_tbl <- function() {
  cached <- .excretion_cache[["feed_n"]]
  if (!is.null(cached)) {
    return(cached)
  }
  tbl <- .feed_n_content_lookup()
  .excretion_cache[["feed_n"]] <- tbl
  tbl
}

.lookup_feed_n <- function(item_cbs_code, forage) {
  tbl <- .excretion_feed_n_tbl()
  idx <- match(item_cbs_code, tbl$item_cbs_code)
  val <- tbl$feed_n_kgn_kgdm[idx]
  val[is.na(item_cbs_code) | is.na(val)] <- forage
  val
}

.lookup_ash_by_lc <- function(species_gen_vocab) {
  ash <- whep::ipcc_tier2_manure_ash
  by_lc <- ash$ash_percent[match(species_gen_vocab, ash$category)]
  if (anyNA(by_lc)) {
    cli::cli_abort("No ash content for some species.")
  }
  by_lc
}

.lookup_vs_factor <- function(
  lc_idx,
  feed_quality,
  lc_vocab,
  ash_by_lc,
  method
) {
  tbl <- .digestibility_table(method)
  fq_vocab <- unique(tbl$feed_quality)
  fq_idx <- match(feed_quality, fq_vocab)
  if (anyNA(fq_idx)) {
    bad <- unique(feed_quality[is.na(fq_idx)])
    cli::cli_abort("No digestibility for feed_quality {.val {bad}}.")
  }
  n_lc <- length(lc_vocab)
  n_fq <- length(fq_vocab)
  mat <- rep(NA_real_, n_lc * n_fq)
  t_lc <- match(tbl$livestock_category, lc_vocab)
  t_fq <- match(tbl$feed_quality, fq_vocab)
  mat[(t_fq - 1L) * n_lc + t_lc] <- (1 - tbl$digestibility) *
    (1 - ash_by_lc[t_lc] / 100)
  fac <- mat[(fq_idx - 1L) * n_lc + lc_idx]
  if (anyNA(fac)) {
    bad <- unique(feed_quality[is.na(fac)])
    cli::cli_abort("No digestibility for feed_quality {.val {bad}}.")
  }
  fac
}

# One digestibility per livestock_category x feed_quality. "feed_quality" gives
# every category the species-blind scaffold; "species_feed_quality" overwrites
# the rows .species_digestibility() has a source for. Keyed on
# livestock_category, not species_gen, because Rabbits borrow the Swine
# species_gen as a placeholder proxy and a pig digestibility is not a rabbit's.
.digestibility_table <- function(method) {
  lc <- sort(unique(.species_taxonomy_bridge()$livestock_category))
  fq_tbl <- .feed_quality_digestibility()
  ord_fq <- order(fq_tbl$feed_quality, method = "radix")
  fq <- fq_tbl$feed_quality[ord_fq]
  dig_base <- fq_tbl$digestibility[ord_fq]
  n_lc <- length(lc)
  n_fq <- length(fq)
  out_lc <- rep(lc, each = n_fq)
  out_fq <- rep(fq, times = n_lc)
  out_dig <- rep(dig_base, times = n_lc)
  if (method != "feed_quality") {
    over <- .species_digestibility()
    o_lc <- match(over$livestock_category, lc)
    o_fq <- match(over$feed_quality, fq)
    if (anyNA(o_lc) || anyNA(o_fq)) {
      cli::cli_abort(
        "Species digestibility override references an unknown category or feed quality."
      )
    }
    out_dig[(o_lc - 1L) * n_fq + o_fq] <- over$digestibility
  }
  tibble::new_tibble(
    list(
      livestock_category = out_lc,
      feed_quality = out_fq,
      digestibility = out_dig
    ),
    nrow = n_lc * n_fq
  )
}

# Species-specific digestible energy (DE, fraction of gross energy) where a
# representative value is published: IPCC 2019 Refinement, Vol. 4, Ch. 10,
# Table 10.2 (Updated), "Representative feed digestibility for various
# livestock categories", mid-point of each range, read from the chapter PDF
# (p. 10.22):
#   Pigs     high_quality  growing swine, confinement     80-90 -> 0.85
#   Pigs     scavenging    swine, free range              50-70 -> 0.60
#   Poultry  high_quality  broiler chickens, confinement  85-93 -> 0.89
# Growing rather than mature swine (70-80), and broilers rather than layers
# (70-80), because market swine and broilers are the representative
# categories the rest of this chain already uses for Pigs and Poultry
# (excretion_category in .species_taxonomy_bridge()). Cross-check for pigs:
# GLEAM 3.0 Supplement S1 Table S.3.4 (gleam_feed_conversion_ratios) gives
# maize 88.4, wheat 83.0, barley 75.5, soybean meal 80.4 and soybeans 82.2.
.species_digestibility <- function() {
  tibble::tribble(
    ~livestock_category, ~feed_quality,  ~digestibility,
    "Pigs",              "high_quality", 0.85,
    "Pigs",              "scavenging",   0.60,
    "Poultry",           "high_quality", 0.89
  )
}

.feed_quality_digestibility <- function() {
  tibble::tribble(
    ~feed_quality,
    ~digestibility,
    "lactation",
    0.72,
    "high_quality",
    0.72,
    "low_quality",
    0.62,
    "residues",
    0.47,
    "grass",
    0.62,
    "substitute",
    0.62,
    "zoot_fixed",
    0.68,
    "scavenging",
    0.55
  )
}

.calc_excretion_n <- function(agg, opt) {
  ret <- whep::ipcc_tier2_n_retention
  ret_frac <- ret$n_retention_frac[match(agg$bo_category, ret$category)]
  if (anyNA(ret_frac)) {
    cli::cli_abort("Missing N retention fraction for some bo_category.")
  }
  out <- agg
  out$n_retention_frac <- ret_frac
  if (opt$method == "intake_minus_retention") {
    out$n_excretion <- out$n_intake * (1 - ret_frac)
    return(out)
  }
  if (nrow(out) == 0L) {
    out$product_n <- numeric()
    out$n_excretion <- numeric()
    return(out)
  }
  product_n <- .ensure_excretion_territory(tibble::as_tibble(opt$product_n))
  key_cols <- c("year", "territory", "sub_territory", "livestock_category")
  p_sub <- product_n$sub_territory
  o_sub <- out$sub_territory
  if (!identical(typeof(o_sub), typeof(p_sub))) {
    if (is.logical(o_sub) && all(is.na(o_sub))) {
      o_sub <- as.character(o_sub)
      out$sub_territory <- o_sub
    }
    if (is.logical(p_sub) && all(is.na(p_sub))) {
      p_sub <- as.character(p_sub)
    }
  }
  p_dt <- data.table::setDT(list(
    year = product_n$year,
    territory = product_n$territory,
    sub_territory = p_sub,
    livestock_category = product_n$livestock_category,
    product_n = product_n$product_n
  ))
  if (identical(typeof(o_sub), typeof(p_sub))) {
    data.table::setkeyv(p_dt, key_cols)
    if (anyDuplicated(p_dt, by = key_cols) == 0L) {
      o_dt <- data.table::setDT(list(
        year = out$year,
        territory = out$territory,
        sub_territory = o_sub,
        livestock_category = out$livestock_category
      ))
      pn_vec <- p_dt[o_dt, on = key_cols][["product_n"]]
      out$product_n <- pn_vec
      .check_product_n_supplied(out)
      pn_fill <- pn_vec
      pn_fill[is.na(pn_fill)] <- 0
      out$n_excretion <- pmax.int(0, out$n_intake - pn_fill)
      return(out)
    }
  }
  product_n <- product_n[c(key_cols, "product_n")]
  joined <- dplyr::left_join(out, product_n, by = key_cols)
  .check_product_n_supplied(joined)
  pn_fill <- joined$product_n
  pn_fill[is.na(pn_fill)] <- 0
  joined$n_excretion <- pmax.int(0, joined$n_intake - pn_fill)
  joined
}

# Under `method = "intake_minus_product_n"`, a `product_n` table that joins no
# row (e.g. territory or livestock_category mismatch) or is zero everywhere
# coalesces to 0 on every row, inflating `n_excretion` to `n_intake` while
# every row still carries `method_n_excretion == "intake_minus_product_n"` and
# `0 <= n_excretion <= n_intake` holds identically (whep#1034). One unmatched
# category keeps a structural zero; none matching anywhere is an absent input.
.check_product_n_supplied <- function(joined) {
  check_inputs_supplied(
    joined,
    c(product_n = "product_n"),
    details = c(
      i = "No {.arg product_n} row matched {.arg intake} with non-zero
           product nitrogen, so {.val intake_minus_product_n} would treat
           every animal as retaining zero nitrogen.",
      i = "Key {.arg product_n} on the same {.field year},
           {.field territory}, {.field sub_territory} and
           {.field livestock_category} as {.arg intake}."
    )
  )
}

# Excreted carbon is the carbon of the excreted organic matter: the volatile
# solids times their carbon fraction. It used to be n_excretion times the
# bio_coefs "Excreta" C:N, but that table's cattle value (19.07) is a fresh-dung
# composition (C 0.44 and N 0.023 kg/kg DM) applied to the WHOLE excreted N,
# of which some 60% is urinary and carries almost no carbon (Chadwick et al.
# 2018, doi:10.1016/j.scitotenv.2018.04.152; Dijkstra et al. 2018,
# doi:10.3389/fsufs.2018.00063, Table 5: dairy faeces C:N 13.4, urine 0.9,
# whole excreta 6.6). Carbon then came out at 0.73 kg per kg of volatile
# solids, more than organic matter can hold, so about 1.5x too high for the
# global herd. Deriving it from the volatile solids makes it inherit the same
# intake-and-digestibility mass balance as the feed it came from.
.calc_excretion_c <- function(out, opt) {
  dplyr::mutate(out, c_excretion = .data$vs_excretion * opt$c_vs_fraction)
}

# Default carbon fraction of excreted volatile solids (kg C / kg VS); the
# sources are in estimate_n_excretion()'s Details.
.excreta_c_vs_fraction <- function() {
  0.47
}

.check_c_vs_fraction <- function(x) {
  ok <- is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0 && x < 1
  if (!ok) {
    cli::cli_abort(
      "{.arg c_vs_fraction} must be a single number in (0, 1), not {.val {x}}."
    )
  }
  invisible(NULL)
}
