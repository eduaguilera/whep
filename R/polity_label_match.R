#' Resolve a source's country label to a polity
#'
#' @description
#' Maps a country or area **label**, as a source writes it, to a WHEP polity
#' code. This complements [add_polity_code()], which resolves numeric
#' FAOSTAT/FABIO area codes: before this existed there was no supported path
#' from a label to a polity, so datasets carrying labels went unresolved.
#' [mueller_synthetic_n]'s `iso3c` column holds FAO-style legacy codes (`"BZE"`
#' for Belize, `"ROM"` for Romania, `"ZAR"` for Zaire) and
#' [lassaletta_grassland_share]'s `Country` holds name variants (`"Cape Verde"`,
#' `"Swaziland"`), none of which resolve against [polities] directly.
#'
#' @details
#' The mapping is [polity_label_aliases], a copy of the map published by
#' `whep-polities`. It is deliberately NOT computed here: a label's meaning is a
#' fact about the source, upstream already decides it, and a second lookup in
#' this package would be a second authority for the same question.
#'
#' Resolution is **source- and year-aware**, and both matter:
#'
#' - An alias may be scoped to one `source`, because the same label can mean
#'   different things in different sources. A scoped alias never applies to
#'   another source; an unscoped one applies to any.
#' - An alias may be scoped to a year range, because a label's referent changes.
#'   `"Cape Verde"` in 1970 is the Portuguese colony `CPV-1886-1975`; in 1990 it
#'   is `CPV-1975-2025`.
#'
#' Where several aliases match, the most specific wins: year-scoped over
#' unscoped, then source-scoped, then the narrower year range. That ordering
#' mirrors `matchlib.Matcher.match_alias` upstream, so both sides agree.
#'
#' Where no alias applies, a second route tries the polity's own `polity_name`
#' and then, for a three-letter label, its `iso3_code`. That mirrors upstream's
#' "alias, then ISO/name family + year containment", and both halves are needed.
#' Without the name half a caller passing the database's own name for a polity
#' got `NA`: `resolve_polity_label("Netherlands")` found nothing while [polities]
#' carried a polity named exactly that. Without the ISO3 half the map answers
#' only for labels a curator had to decide about, which is 380 of
#' [mueller_synthetic_n]'s 5,043 rows -- the 11 legacy codes -- against all
#' 5,043 with it, asked at `year = 2000`. Asking without a year resolves only
#' 1,255, because the guard below then refuses every identifier more than one
#' live polity has ever carried. Two guards bound both halves.
#'
#' - An identifier resolves only when **exactly one** polity carries it in the
#'   year asked about, because otherwise row order would decide and `NA` is the
#'   honest answer. Sharing an identifier is common in the shipped [polities]
#'   snapshot: of its 726 live rows, 110 normalised names and 133 ISO3 codes are
#'   carried by more than one polity. A year separates nearly all of them -- no
#'   two live polities sharing a normalised name cover a common year -- but not
#'   the ISO3 index, where 69 pairs still do, 62 of them naming different
#'   territories rather than successive periods of one. `"PAN"` in 1970 is the
#'   case that matters: `PAN-1903-1979` and the Canal Zone `CZN-1903-1979` both
#'   carry that ISO3 then -- a real territorial overlap no re-sync removes --
#'   so the answer is `NA`, while `"PAN"` in 2000 resolves to `PAN-1979-2025`.
#' - An alias covering that year outranks both, whatever its source, and a label
#'   naming an area the crosswalk leaves unmapped is refused outright.
#'
#' **A label's bracketed qualifier is part of the label.** `"british india
#' (excl burma)"` and `"australia (excl victoria)"` are not spellings of
#' `"british india"` and `"australia"`: no alias written for the bare label
#' applies to them, and the name route matches them only to a polity name that
#' carries the same qualifier, so a part or a remainder is never resolved to its
#' whole. Such a label resolves through an alias written for it, or not at all.
#' A polity name's own qualifier is still dropped for an unqualified label, so
#' `"zimbabwe"` reaches `"Zimbabwe (1900-1953)"`. This is the key
#' `whep-polities` builds (`matchlib.label_key`), and its manifest states it
#' (`label_alias_map$label_key_why`). It applies to an alias map published
#' under that key, which the build records on [polity_label_aliases]; a
#' snapshot built from an earlier revision keeps the stripped key its rules
#' were written against.
#'
#' Returns `NA` when neither route resolves, which is a real answer rather than a
#' failure. Some labels are aggregates a source keeps reporting after the
#' territory stopped existing -- `"FSU"` runs to 2009 though nothing has held
#' that territory since 1991 -- and those years are deliberately unmapped rather
#' than routed to a polity that had ended.
#'
#' Every resolved code is one [get_polity_geometries()] can return a row for,
#' and that is an invariant rather than a happy accident: [polity_label_aliases]
#' and [polities] are regenerated together from a single upstream revision, and
#' `data-raw/table_mappings.R` aborts the build if any alias names a polity the
#' shipped table does not carry. A dangling resolution therefore cannot ship.
#'
#' Three more inputs follow contracts `whep-polities` publishes beside the
#' alias map:
#'
#' - **`item`: rows a source files under another territory's label for one
#'   item.** An alias has no item dimension, so it cannot say that Mitchell's
#'   pre-1910 `"south africa"` sugar cane is Natal's while every other
#'   `"south africa"` item of those years is the Cape's.
#'   [polity_label_item_corrections] states those cases. When `source`, the
#'   label, `item` and a year inside the rule's inclusive range all match, the
#'   label is replaced by the rule's `correct_label` BEFORE any route below
#'   runs, so the usual alias and year rules then place it. Rules do not chain:
#'   each is tested against the label the caller passed. A row without a year
#'   is never corrected. A corrected row ignores `country`, which named the
#'   territory it was misfiled under, and its new label is not read as an ISO3
#'   code, so only the corrected label decides. A rule whose `polity_code` is
#'   `"UNROUTED"` marks rows that belong to no polity (a wrong territory with
#'   no right one to land on), and those resolve to `NA`. A rule may also be
#'   scoped on `unit` or `indicator`, where only that separates the rows:
#'   Mitchell's 1955-1960 `"viet nam"` rice output in tonnes is North plus
#'   South Vietnam, its area in hectares South only. A scoped rule applies only
#'   when the caller's `unit` / `indicator` equals it; a row it would
#'   otherwise match but whose scoped value is missing is an error of class
#'   `whep_error_unscoped_label_item_correction`, not a silent miss.
#' - **`country`: the reporting country, as an ISO3 code.** The name route
#'   compares normalised names, and a polity name's own parenthesised
#'   qualifier is dropped, so a bare subnational name meets another country's
#'   unit:
#'   `"Santa Cruz (department of Bolivia)"` normalises to `"santa cruz"`, and so
#'   does Argentina's province. Given `country`, the name and ISO3 routes only
#'   consider polities whose `iso3_code` (its code prefix where that is
#'   missing) is that country. Without it, a name that live polities of two or
#'   more countries carry at the same time -- counting a subnational
#'   polity's parenthesised qualifier as a name, so
#'   Mexico's `"Ciudad de México (Distrito Federal)"` shares
#'   `"distrito federal"` with Brazil's -- is refused with a warning of class
#'   `whep_warn_ambiguous_polity_name` rather than guessed. The refusal holds in
#'   every year, not only in years two such polities overlap, because a source
#'   can report a unit before its own polity begins: the subnational panel
#'   reports Argentina's Santa Cruz from 1900, and with no Argentine polity
#'   until 1955 the year alone sent it to Bolivia. The alias route is not
#'   restricted: an alias names its polity explicitly.
#' - **`back_cast`: whether to accept reconstructions.** An alias whose
#'   `disposition` is `"back_cast"` routes years a source reconstructs onto a
#'   boundary that did not exist yet to the modern polity, which may begin
#'   after those years by design (`BRA-TO-1988-2025` receives the
#'   panel's 1900-1987 Tocantins series). `back_cast = FALSE` drops those
#'   aliases, for a caller that wants observation only.
#' - **`indicator`: aliases split per indicator.** One panel unit id can name
#'   two territories: whep-polities #703 found `CHL-LL`'s crops reported for
#'   Los Lagos plus Los Ríos in every year, while its landuse and livestock are
#'   Los Lagos alone. The alias map's optional `indicator` column scopes a rule
#'   to rows carrying that indicator (`NA` means any). Where a label, source
#'   and year carry scoped rules, only the rule for the row's `indicator`
#'   applies; an indicator the split leaves out resolves to `NA`, never to the
#'   name route, which would put the rows back on the post-split polity; and a
#'   row that gives no `indicator` is an error of class
#'   `whep_error_unscoped_indicator_alias`. Upstream allows the scope only on
#'   the subnational panel's slugs (`"juan-subnational"`, `"whep-lab-*"`), so
#'   callers resolving that panel must pass its `indicator` column verbatim.
#'
#' @param label Character vector of source labels.
#' @param source Optional source slug (e.g. `"lassaletta-grassland-share"`).
#'   Length 1, or the same length as `label`. On the alias route `NULL` matches
#'   unscoped aliases only -- 188 of 1,003 -- so a `NULL` source narrows that
#'   route sharply; the identity routes then get their turn, subject to the
#'   guards above.
#' @param year Optional integer vector of years. Length 1, or the same length as
#'   `label`. On the alias route `NULL` matches aliases with no year scope only,
#'   which is the 14 of 1,003 published aliases carrying NEITHER bound. The name
#'   and ISO3 routes can still answer without a year, but only for an identifier
#'   exactly one polity has ever carried, so supplying a year remains much the
#'   stronger question: it is what lets a label resolve to the right *period*
#'   rather than to nothing.
#' @param item Optional item names as the source writes them. Length 1, or the
#'   same length as `label`. Only used to apply
#'   [polity_label_item_corrections], which needs `source` and `year` too.
#' @param country Optional ISO3 code of the country each label belongs to.
#'   Length 1, or the same length as `label`. Restricts the name and ISO3
#'   routes to that country's polities.
#' @param back_cast Logical. `TRUE` (the default) keeps aliases upstream marks
#'   as reconstructions (`disposition == "back_cast"`); `FALSE` drops them.
#' @param unit,indicator Optional unit and indicator of each row, as the source
#'   writes them (e.g. `"tonnes"`, `"ha"`). Length 1, or the same length as
#'   `label`. Used to match [polity_label_item_corrections] rules scoped
#'   on them, and `indicator` also to choose between [polity_label_aliases]
#'   rules scoped on it; required for the rows such a rule would otherwise
#'   match.
#'
#' @returns A character vector of polity codes, `NA` where nothing matched.
#'   On the identity routes a subnational polity contained in another
#'   candidate (per [polity_containment]) never competes with its container,
#'   so an ISO3 shared by a state and its provinces resolves to the state.
#'
#' @examples
#' resolve_polity_label("ZAR", source = "mueller-synthetic-n", year = 2000)
#' resolve_polity_label(
#'   c("Cape Verde", "Cape Verde"),
#'   source = "lassaletta-grassland-share",
#'   year = c(1970L, 1990L)
#' )
#'
#' @seealso [add_polity_code()] for numeric area codes.
#' @export
resolve_polity_label <- function(
  label,
  source = NULL,
  year = NULL,
  item = NULL,
  country = NULL,
  back_cast = TRUE,
  unit = NULL,
  indicator = NULL
) {
  .resolve_polity_label(
    label,
    query = list(
      source = source,
      year = year,
      item = item,
      country = country,
      unit = unit,
      indicator = indicator
    ),
    back_cast = back_cast,
    tables = list(
      aliases = polity_label_aliases,
      polities = polities,
      corrections = polity_label_item_corrections
    )
  )
}

# Normalisation of a SOURCE label, mirroring `matchlib.label_key` in
# whep-polities. It must match EXACTLY or the two sides resolve the same input
# differently: case, accents, punctuation and a leading "the" fold away, and
# BRACKETED QUALIFIERS ARE KEPT (their brackets become spaces).
#
# A label's qualifier is part of the territory it names. Until whep-polities'
# label-qualifier fix both sides dropped it, so "australia (excl victoria)"
# shared every rule and name of "australia", and "british india (excl burma)"
# landed on the whole of British India. The alias route, the item corrections
# and the admin-share alias route key labels on this for every alias map
# published under that key (see `.alias_label_key()`).
.norm_polity_label_unique <- function(x) {
  x <- tolower(trimws(x))
  # NFKD + drop non-ASCII: "Reunion" and "Turkiye" lose their diacritics.
  # Pure-ASCII strings are invariant under Latin-ASCII transliteration.
  non_ascii <- !is.na(x) & !stringi::stri_enc_isascii(x)
  if (any(non_ascii)) {
    x[non_ascii] <- stringi::stri_trans_general(x[non_ascii], "Latin-ASCII")
  }
  x <- sub("^the\\s+", "", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  trimws(gsub("\\s+", " ", x))
}

.norm_polity_label <- function(x) {
  x <- as.character(x)
  n <- length(x)
  if (n <= 32L) {
    return(.norm_polity_label_unique(x))
  }
  u <- unique(x)
  if (length(u) * 2L >= n) {
    return(.norm_polity_label_unique(x))
  }
  .norm_polity_label_unique(u)[match(x, u)]
}

# Normalisation of a POLITY NAME, mirroring `matchlib.norm`: the label key with
# parenthesised qualifiers DROPPED. A polity's name carries its own
# disambiguation -- "Zimbabwe (1900-1953)", "Santa Cruz (department of
# Bolivia)" -- and an unqualified label must still reach it. Never applied to
# a source label.
.norm_polity_name_unique <- function(x) {
  x <- tolower(trimws(x))
  non_ascii <- !is.na(x) & !stringi::stri_enc_isascii(x)
  if (any(non_ascii)) {
    x[non_ascii] <- stringi::stri_trans_general(x[non_ascii], "Latin-ASCII")
  }
  x <- trimws(gsub("\\s*\\(.*?\\)\\s*", " ", x))
  x <- sub("^the\\s+", "", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  trimws(gsub("\\s+", " ", x))
}

.norm_polity_name <- function(x) {
  x <- as.character(x)
  n <- length(x)
  if (n <= 32L) {
    return(.norm_polity_name_unique(x))
  }
  u <- unique(x)
  if (length(u) * 2L >= n) {
    return(.norm_polity_name_unique(x))
  }
  .norm_polity_name_unique(u)[match(x, u)]
}

# The label key an alias snapshot was PUBLISHED under, as a function. A map
# from a whep-polities revision whose manifest states `label_key_why` was
# written against labels that keep their qualifiers, and
# data-raw/table_mappings.R records that on the table as the `label_key`
# attribute. A snapshot built before that carries no attribute: its rules were
# written against the stripped key -- some name the qualified label of a
# relabel, others rely on a qualified label sharing its base label's rules --
# so it is read with the key it was written for, and nothing it resolves moves
# until the next re-sync brings the rules written for full labels.
.alias_keeps_qualifiers <- function(aliases) {
  identical(attr(aliases, "label_key", exact = TRUE), "qualifiers_kept")
}

.alias_label_key <- function(aliases) {
  if (.alias_keeps_qualifiers(aliases)) {
    .norm_polity_label
  } else {
    .norm_polity_name
  }
}

.recycle_label_arg <- function(x, n, nm) {
  if (is.null(x)) {
    return(rep(NA, n))
  }
  if (length(x) == 1L) {
    return(rep(x, n))
  }
  if (length(x) != n) {
    cli::cli_abort(
      "{.arg {nm}} must be length 1 or the same length as {.arg label}."
    )
  }
  x
}

# Build a fast O(1) key -> integer-indices lookup via `match()` against `u`.
.build_key_groups <- function(keys) {
  valid <- which(!is.na(keys))
  if (length(valid) == 0L) {
    return(list(u = character(0L), grp = list()))
  }
  vk <- keys[valid]
  u <- unique(vk)
  grp <- unname(split(valid, factor(match(vk, u), levels = seq_along(u))))
  list(u = u, grp = grp)
}

.norm_country_vec <- function(x, n) {
  if (is.null(x)) {
    return(rep(NA_character_, n))
  }
  if (length(x) == 1L) {
    val <- toupper(trimws(as.character(x)))
    return(rep(val, n))
  }
  if (length(x) != n) {
    cli::cli_abort(
      "{.arg country} must be length 1 or the same length as {.arg label}."
    )
  }
  xc <- as.character(x)
  if (n <= 32L) {
    return(toupper(trimws(xc)))
  }
  u <- unique(xc)
  if (length(u) * 2L >= n) {
    return(toupper(trimws(xc)))
  }
  toupper(trimws(u))[match(xc, u)]
}

.build_label_match_ctx <- function(
  aliases,
  periods,
  label_key_of,
  keeps_qualifiers
) {
  # Pre-sort aliases once by specificity (year-scoped > source-scoped > narrow
  # span) so the first matching candidate in index order is always the winner.
  n_al <- nrow(aliases)
  al_lo <- ifelse(
    is.na(aliases$year_start),
    -Inf,
    as.numeric(aliases$year_start)
  )
  al_hi <- ifelse(is.na(aliases$year_end), Inf, as.numeric(aliases$year_end))
  al_scoped <- !is.na(aliases$year_start) | !is.na(aliases$year_end)
  al_src_raw <- as.character(aliases$source)
  al_src_scoped <- !is.na(al_src_raw) & nzchar(al_src_raw)
  al_ord <- if (n_al > 0L) {
    order(
      -(2L * as.integer(al_scoped) + as.integer(al_src_scoped)),
      al_hi - al_lo
    )
  } else {
    integer(0L)
  }
  al_key <- label_key_of(aliases$source_label)[al_ord]
  al_code <- as.character(aliases$polity_code)[al_ord]
  has_ind <- "indicator" %in% names(aliases)
  al_ind <- if (has_ind) as.character(aliases$indicator)[al_ord] else NULL
  al_ind_scoped <- if (has_ind) !is.na(al_ind) & nzchar(al_ind) else NULL

  # Only live polities are candidates on inference routes (alias rules name a
  # polity explicitly). Attribute columns are taken by name so sf stays
  # optional.
  alive <- .polity_is_live(periods$wiki_status)
  live_iso <- toupper(trimws(periods$iso3_code[alive]))
  live_codes <- as.character(periods$polity_code[alive])
  live_names <- periods$polity_name[alive]
  live_types <- periods$polity_type[alive]
  pol_country <- ifelse(
    is.na(live_iso) | live_iso == "",
    sub("-.*", "", live_codes),
    live_iso
  )
  pol_start <- periods$start_year[alive]
  pol_end <- periods$end_year[alive]
  # Exclusive at a succession, inclusive at an open end (#577, #712).
  pol_jend <- .polity_join_end_year(
    pol_end,
    NA_integer_,
    live_codes %in% .open_polity_codes(periods)
  )
  pol <- tibble::tibble(
    polity_code = live_codes,
    start_year = pol_start,
    end_year = pol_end,
    country = pol_country,
    join_end_year = pol_jend
  )
  unmapped <- polity_area_crosswalk[
    !is.na(polity_area_crosswalk$mapping_status) &
      polity_area_crosswalk$mapping_status == "unmapped",
  ]
  refused_raw <- c(unmapped$area_name, unmapped$legacy_polity_name)
  refuse_names <- unique(stats::na.omit(c(
    .norm_polity_label(refused_raw),
    .norm_polity_name(refused_raw)
  )))
  nm_key <- .norm_polity_name(live_names)
  nmf_key <- .norm_polity_label(live_names)
  shared_names <- .cross_country_polity_names(
    pol,
    live_names,
    live_types,
    nm_strip = nm_key,
    nm_full = nmf_key
  )

  al_idx <- .build_key_groups(al_key)
  nm_idx <- .build_key_groups(nm_key)
  nmf_idx <- .build_key_groups(nmf_key)
  iso_idx <- .build_key_groups(live_iso)

  # Pre-index containment edges by container_code for fast candidate pruning.
  ce <- polity_containment
  ce_idx <- .build_key_groups(as.character(ce$container_code))

  list(
    keeps_qualifiers = keeps_qualifiers,
    al_u = al_idx$u,
    al_grp = al_idx$grp,
    al_ord = al_ord,
    al_src = al_src_raw[al_ord],
    al_src_unscoped = !al_src_scoped[al_ord],
    al_lo = al_lo[al_ord],
    al_hi = al_hi[al_ord],
    al_scoped = al_scoped[al_ord],
    al_code = al_code,
    al_fam = sub("-.*", "", al_code),
    has_ind = has_ind,
    al_ind = al_ind,
    al_ind_scoped = al_ind_scoped,
    nm_u = nm_idx$u,
    nm_grp = nm_idx$grp,
    nmf_u = nmf_idx$u,
    nmf_grp = nmf_idx$grp,
    iso_u = iso_idx$u,
    iso_grp = iso_idx$grp,
    pol_code = live_codes,
    pol_fam = sub("-.*", "", live_codes),
    pol_start = pol_start,
    pol_end = pol_end,
    pol_jend = pol_jend,
    pol_country = pol_country,
    refuse_names = refuse_names,
    shared_names = shared_names,
    ce_u = ce_idx$u,
    ce_grp = ce_idx$grp,
    ce_mem = as.character(ce$member_code),
    ce_start = ce$start_year,
    ce_end = ce$end_year
  )
}

# The resolver over explicit tables, so the rules can be exercised on fixtures
# shaped like a later upstream revision than the shipped snapshot (#680's
# cross-country names need subnational polities the snapshot does not carry).
.resolve_polity_label <- function(label, query, back_cast, tables) {
  n <- length(label)
  source <- .recycle_label_arg(query$source, n, "source")
  year <- .recycle_label_arg(query$year, n, "year")
  item <- .recycle_label_arg(query$item, n, "item")
  unit <- .recycle_label_arg(query$unit, n, "unit")
  indicator <- .recycle_label_arg(query$indicator, n, "indicator")
  country <- .norm_country_vec(query$country, n)
  if (n == 0L) {
    .alias_rules_by_disposition(tables$aliases, back_cast)
    return(character(0L))
  }

  # Read before any subsetting, which would drop the attribute.
  label_key_of <- .alias_label_key(tables$aliases)
  keeps_qualifiers <- .alias_keeps_qualifiers(tables$aliases)
  corrected <- .apply_label_item_corrections(
    label,
    source,
    item,
    year,
    tables$corrections,
    unit = unit,
    indicator = indicator,
    key = label_key_of
  )
  label <- corrected$label
  # The caller's `country` came WITH the misfiled label -- the reporter the
  # source filed the row under -- so keeping it would restrict the name and
  # ISO3 routes to the territory the row was just taken away from. Upstream
  # clears the row's iso code for the same reason (whep-polities #692): the
  # corrected label alone decides.
  if (any(corrected$relabelled)) {
    country[corrected$relabelled] <- NA_character_
  }
  aliases <- .alias_rules_by_disposition(tables$aliases, back_cast)
  ctx <- .build_label_match_ctx(
    aliases,
    tables$polities,
    label_key_of,
    keeps_qualifiers
  )

  # Run routes once per distinct query tuple and map back (whep#1349).
  row_key <- vctrs::data_frame(
    label = label,
    source = source,
    year = year,
    indicator = indicator,
    country = country,
    relabelled = corrected$relabelled,
    unrouted = corrected$unrouted
  )
  row_group <- vctrs::vec_group_id(row_key)
  u_loc <- vctrs::vec_unique_loc(row_key)

  u_label <- label[u_loc]
  u_source <- source[u_loc]
  u_year <- year[u_loc]
  u_ind <- indicator[u_loc]
  u_country <- country[u_loc]
  u_relabelled <- corrected$relabelled[u_loc]
  u_unrouted <- corrected$unrouted[u_loc]
  u_key <- label_key_of(u_label)

  # Vectorized O(1) hash lookups once across all distinct tuples.
  u_al_id <- match(u_key, ctx$al_u)
  u_nm_id <- match(u_key, ctx$nm_u)
  u_nmf_id <- match(u_key, ctx$nmf_u)
  u_is_iso3 <- !is.na(u_key) & grepl("^[a-z]{3}$", u_key)
  u_iso_id <- rep(NA_integer_, length(u_loc))
  if (any(u_is_iso3)) {
    u_iso_id[u_is_iso3] <- match(toupper(u_key[u_is_iso3]), ctx$iso_u)
  }
  u_qualified <- if (keeps_qualifiers) {
    !is.na(u_label) & grepl("[([]", u_label)
  } else {
    rep(FALSE, length(u_loc))
  }
  u_refused <- u_key %in% ctx$refuse_names
  u_shared <- u_key %in% ctx$shared_names

  u_resolved <- rep(NA_character_, length(u_loc))
  ind_blocked <- rep(FALSE, length(u_loc))

  # 1. Vectorized alias route over all distinct tuples with alias candidates.
  al_res <- .resolve_alias_tuples(
    u_unrouted,
    u_al_id,
    u_source,
    u_year,
    u_ind,
    u_label,
    ctx
  )
  if (length(al_res$k) > 0L) {
    u_resolved[al_res$k] <- al_res$code
  }
  if (length(al_res$blocked) > 0L) {
    ind_blocked[al_res$blocked] <- TRUE
  }

  # 2. Vectorized name + ISO3 route over remaining eligible tuples.
  rem_k <- which(
    !u_unrouted &
      is.na(u_resolved) &
      !ind_blocked &
      !u_refused &
      !(is.na(u_country) & u_shared)
  )
  if (length(rem_k) > 0L) {
    nm_res <- .resolve_name_tuples(
      rem_k,
      ctx,
      u_al_id,
      u_nm_id,
      u_nmf_id,
      u_iso_id,
      u_qualified,
      u_country,
      u_year,
      u_relabelled
    )
    if (length(nm_res$k) > 0L) {
      u_resolved[nm_res$k] <- nm_res$code
    }
  }

  resolved <- u_resolved[row_group]
  ambig_u <- is.na(u_resolved) &
    !u_unrouted &
    is.na(u_country) &
    u_shared
  if (any(ambig_u)) {
    .warn_ambiguous_polity_names(u_label[ambig_u])
  }
  resolved
}

.resolve_alias_tuples <- function(
  u_unrouted,
  u_al_id,
  u_source,
  u_year,
  u_ind,
  u_label,
  ctx
) {
  empty <- list(k = integer(0L), code = character(0L), blocked = integer(0L))
  cand_k <- which(!u_unrouted & !is.na(u_al_id))
  if (length(cand_k) == 0L) {
    return(empty)
  }
  grps <- ctx$al_grp[u_al_id[cand_k]]
  lens <- lengths(grps)
  k_exp <- rep(cand_k, lens)
  a_exp <- unlist(grps, use.names = FALSE)

  src_k <- u_source[k_exp]
  ok <- ctx$al_src_unscoped[a_exp] |
    (!is.na(src_k) & ctx$al_src[a_exp] == src_k)
  if (!any(ok)) {
    return(empty)
  }
  k_exp <- k_exp[ok]
  a_exp <- a_exp[ok]

  yr_k <- u_year[k_exp]
  ok <- !ctx$al_scoped[a_exp] |
    (!is.na(yr_k) & yr_k >= ctx$al_lo[a_exp] & yr_k <= ctx$al_hi[a_exp])
  if (!any(ok)) {
    return(empty)
  }
  k_exp <- k_exp[ok]
  a_exp <- a_exp[ok]

  blocked <- integer(0L)
  if (ctx$has_ind) {
    sc_mask <- ctx$al_ind_scoped[a_exp]
    if (any(sc_mask)) {
      sc_k <- unique(k_exp[sc_mask])
      miss_k <- sc_k[is.na(u_ind[sc_k])]
      if (length(miss_k) > 0L) {
        fk <- miss_k[1L]
        .filter_alias_idx_indicator(
          a_exp[k_exp == fk],
          u_ind[fk],
          ctx,
          c(label = u_label[fk], source = u_source[fk], year = u_year[fk])
        )
      }
      ind_k <- as.character(u_ind[k_exp])
      keep_ind <- !sc_mask | ctx$al_ind[a_exp] == ind_k
      k_exp <- k_exp[keep_ind]
      a_exp <- a_exp[keep_ind]
      blocked <- setdiff(sc_k, unique(k_exp))
    }
  }
  if (length(k_exp) == 0L) {
    return(list(k = integer(0L), code = character(0L), blocked = blocked))
  }
  # Within each k, a_exp preserves al_ord (winning priority first).
  first <- !duplicated(k_exp)
  list(k = k_exp[first], code = ctx$al_code[a_exp[first]], blocked = blocked)
}

.resolve_name_tuples <- function(
  rem_k,
  ctx,
  u_al_id,
  u_nm_id,
  u_nmf_id,
  u_iso_id,
  u_qualified,
  u_country,
  u_year,
  u_relabelled
) {
  empty <- list(k = integer(0L), code = character(0L))
  n_rem <- length(rem_k)
  qual <- u_qualified[rem_k]
  grps <- vector("list", n_rem)

  q_pos <- which(qual)
  if (length(q_pos) > 0L) {
    ids <- u_nmf_id[rem_k[q_pos]]
    hit <- !is.na(ids)
    if (any(hit)) {
      grps[q_pos[hit]] <- ctx$nmf_grp[ids[hit]]
    }
  }
  nq_pos <- which(!qual)
  if (length(nq_pos) > 0L) {
    ids <- u_nm_id[rem_k[nq_pos]]
    hit <- !is.na(ids)
    if (any(hit)) {
      grps[nq_pos[hit]] <- ctx$nm_grp[ids[hit]]
    }
  }

  # ISO3 fallback only where name matched zero polities and row was not
  # relabelled by an item correction.
  iso_try <- which(lengths(grps) == 0L & !u_relabelled[rem_k])
  if (length(iso_try) > 0L) {
    ids <- u_iso_id[rem_k[iso_try]]
    hit <- !is.na(ids)
    if (any(hit)) {
      grps[iso_try[hit]] <- ctx$iso_grp[ids[hit]]
    }
  }

  lens <- lengths(grps)
  if (!any(lens > 0L)) {
    return(empty)
  }
  pos_exp <- rep(seq_len(n_rem), lens)
  p_exp <- unlist(grps, use.names = FALSE)

  # Country filter.
  ctry_rem <- u_country[rem_k]
  ctry_exp <- ctry_rem[pos_exp]
  ok <- is.na(ctry_exp) | ctx$pol_country[p_exp] == ctry_exp
  if (!any(ok)) {
    return(empty)
  }
  pos_exp <- pos_exp[ok]
  p_exp <- p_exp[ok]

  # Year filter: strict declared span outranks widened open-end span.
  yr_rem <- u_year[rem_k]
  yr_exp <- yr_rem[pos_exp]
  has_yr <- !is.na(yr_exp)
  if (any(has_yr)) {
    starts <- !is.na(ctx$pol_start[p_exp]) & yr_exp >= ctx$pol_start[p_exp]
    declared <- has_yr &
      starts &
      !is.na(ctx$pol_end[p_exp]) &
      yr_exp < ctx$pol_end[p_exp]
    widened <- has_yr &
      starts &
      !is.na(ctx$pol_jend[p_exp]) &
      yr_exp < ctx$pol_jend[p_exp]
    has_decl <- logical(n_rem)
    if (any(declared)) {
      has_decl[unique(pos_exp[declared])] <- TRUE
    }
    yr_ok <- !has_yr | ifelse(has_decl[pos_exp], declared, widened)
    if (!any(yr_ok)) {
      return(empty)
    }
    pos_exp <- pos_exp[yr_ok]
    p_exp <- p_exp[yr_ok]
  }

  cnt <- tabulate(pos_exp, nbins = n_rem)
  win_p <- rep(NA_integer_, n_rem)

  # Single-candidate tuples resolve directly.
  one_mask <- cnt[pos_exp] == 1L
  if (any(one_mask)) {
    win_p[pos_exp[one_mask]] <- p_exp[one_mask]
  }

  # Multi-candidate tuples prune contained members via polity_containment.
  multi_pos <- which(cnt > 1L)
  if (length(multi_pos) > 0L) {
    m_mask <- cnt[pos_exp] > 1L
    m_grps <- split(p_exp[m_mask], pos_exp[m_mask])
    m_keys <- as.integer(names(m_grps))
    for (j in seq_along(m_keys)) {
      mp <- m_keys[j]
      pruned <- .drop_contained_idx(m_grps[[j]], yr_rem[mp], ctx)
      if (length(pruned) == 1L) {
        win_p[mp] <- pruned
      }
    }
  }

  done_pos <- which(!is.na(win_p))
  if (length(done_pos) == 0L) {
    return(empty)
  }
  fin_k <- rem_k[done_pos]
  fin_p <- win_p[done_pos]

  # A curated rule speaking about this year outranks the name unless it agrees
  # on the polity family.
  has_al <- which(!is.na(u_al_id[fin_k]))
  if (length(has_al) > 0L) {
    al_grps <- ctx$al_grp[u_al_id[fin_k[has_al]]]
    al_lens <- lengths(al_grps)
    m_exp <- rep(has_al, al_lens)
    a_exp <- unlist(al_grps, use.names = FALSE)
    yr_m <- u_year[fin_k[m_exp]]
    cov <- !ctx$al_scoped[a_exp] |
      is.na(yr_m) |
      (yr_m >= ctx$al_lo[a_exp] & yr_m <= ctx$al_hi[a_exp])
    if (any(cov)) {
      m_cov <- m_exp[cov]
      a_cov <- a_exp[cov]
      has_cov <- logical(length(fin_k))
      has_cov[unique(m_cov)] <- TRUE
      fam_ok <- ctx$pol_fam[fin_p[m_cov]] == ctx$al_fam[a_cov]
      has_fam <- logical(length(fin_k))
      if (any(fam_ok)) {
        has_fam[unique(m_cov[fam_ok])] <- TRUE
      }
      outranked <- has_cov & !has_fam
      if (any(outranked)) {
        fin_k <- fin_k[!outranked]
        fin_p <- fin_p[!outranked]
      }
    }
  }
  list(k = fin_k, code = ctx$pol_code[fin_p])
}

.filter_alias_idx_indicator <- function(hit, indicator, ctx, where) {
  scoped <- ctx$al_ind_scoped[hit]
  if (!any(scoped)) {
    return(hit)
  }
  if (is.na(indicator)) {
    # Preserve original alias-table scope order in the error message.
    hit_sc <- hit[scoped]
    scopes <- unique(ctx$al_ind[hit_sc[order(ctx$al_ord[hit_sc])]])
    cli::cli_abort(
      c(
        "{.val {where[['label']]}} ({where[['source']]}, {where[['year']]}) is
        routed per indicator.",
        x = "Its alias rules are scoped on indicator {.val {scopes}}, and the
        caller gave none.",
        i = "Pass {.arg indicator} to {.fn resolve_polity_label} for these rows."
      ),
      class = "whep_error_unscoped_indicator_alias"
    )
  }
  hit[!scoped | ctx$al_ind[hit] == as.character(indicator)]
}

.drop_contained_idx <- function(hit, year, ctx) {
  codes <- ctx$pol_code[hit]
  has_yr <- !is.na(year)
  contained <- character(0L)
  frontier <- unique(codes)
  while (length(frontier) > 0L) {
    f_id <- match(frontier, ctx$ce_u)
    f_id <- f_id[!is.na(f_id)]
    if (length(f_id) == 0L) {
      break
    }
    e_idx <- unlist(ctx$ce_grp[f_id], use.names = FALSE)
    if (has_yr) {
      e_idx <- e_idx[ctx$ce_start[e_idx] <= year & year <= ctx$ce_end[e_idx]]
    }
    if (length(e_idx) == 0L) {
      break
    }
    next_members <- unique(ctx$ce_mem[e_idx])
    if (length(contained) > 0L) {
      next_members <- next_members[!(next_members %in% contained)]
    }
    if (length(next_members) == 0L) {
      break
    }
    contained <- c(contained, next_members)
    frontier <- next_members
  }
  if (length(contained) == 0L) {
    return(hit)
  }
  hit[!(codes %in% contained)]
}

# Relabel the rows a source files under another territory's label for one item
# (whep-polities #677), before any route runs. The manifest's reading of the
# table, followed exactly: source, normalised label and item must all match,
# the year must lie inside the INCLUSIVE range, a row with no year is never
# corrected, and every rule is tested against the ORIGINAL label, so one
# correction cannot feed another.
#
# `unit` and `indicator` (whep-polities #700) scope a rule: `NA` on the rule
# means any, a value must equal the row's own exactly. A row that matches a
# scoped rule on everything else but carries no value for the scoped column
# aborts, as upstream's `matchlib.label_item_correction()` raises: without the
# value the rule can be neither applied nor ruled out, and skipping it would
# silently return the routing the rule exists to fix. A rules table without
# the columns (a snapshot before #700) has no scoped rule.
#
# Returns a list: `label`, the corrected labels; `relabelled`, which rows a
# rule hit; and `unrouted`, which of those a rule whose `polity_code` is the
# `UNROUTED` sentinel hit (whep-polities #692). Those rows are relabelled too,
# as upstream does, but the resolver must leave them unassigned.
.apply_label_item_corrections <- function(
  label,
  source,
  item,
  year,
  rules,
  unit = NULL,
  indicator = NULL,
  key = .norm_polity_label
) {
  n <- length(label)
  none <- rep(FALSE, n)
  unchanged <- list(label = label, relabelled = none, unrouted = none)
  if (n == 0L || is.null(rules) || nrow(rules) == 0L || all(is.na(item))) {
    return(unchanged)
  }
  r_src <- as.character(rules$source)
  r_item <- as.character(rules$item)
  r_valid <- !is.na(r_src) & !is.na(r_item)
  if (!any(r_valid)) {
    return(unchanged)
  }
  src_vec <- rep_len(as.character(source %||% NA_character_), n)
  item_vec <- rep_len(as.character(item %||% NA_character_), n)
  yr_int <- rep_len(suppressWarnings(as.integer(year %||% NA_integer_)), n)
  cand_mask <- !is.na(src_vec) &
    !is.na(item_vec) &
    !is.na(yr_int) &
    src_vec %in% unique(r_src[r_valid]) &
    item_vec %in% unique(r_item[r_valid])
  cand_rows <- which(cand_mask)
  if (length(cand_rows) == 0L) {
    return(unchanged)
  }

  r_key <- key(rules$source_label)
  r_combo <- paste(r_src, r_item, r_key, sep = "\r")
  r_combo[!r_valid | is.na(r_key)] <- NA_character_
  r_idx <- .build_key_groups(r_combo)

  c_orig <- key(label[cand_rows])
  c_combo <- paste(
    src_vec[cand_rows],
    item_vec[cand_rows],
    c_orig,
    sep = "\r"
  )
  c_grp_id <- match(c_combo, r_idx$u)
  matched_c <- which(!is.na(c_grp_id))
  if (length(matched_c) == 0L) {
    return(unchanged)
  }

  unit_vec <- rep_len(as.character(unit %||% NA_character_), n)
  ind_vec <- rep_len(as.character(indicator %||% NA_character_), n)
  rule_unit <- if ("unit" %in% names(rules)) {
    as.character(rules$unit)
  } else {
    rep(NA_character_, nrow(rules))
  }
  rule_indicator <- if ("indicator" %in% names(rules)) {
    as.character(rules$indicator)
  } else {
    rep(NA_character_, nrow(rules))
  }

  # Bucket matched candidate rows by rule-key group, then evaluate rules in
  # rule-table order so scoped-rule errors preserve exact deterministic order.
  rows_by_gid <- split(cand_rows[matched_c], c_grp_id[matched_c])
  active_gids <- as.integer(names(rows_by_gid))
  active_rules <- sort(unique(unlist(
    r_idx$grp[active_gids],
    use.names = FALSE
  )))
  gid_of_rule <- match(r_combo[active_rules], r_idx$u)

  hits <- vector("list", length(active_rules))
  for (j in seq_along(active_rules)) {
    r <- active_rules[j]
    sub_rows <- rows_by_gid[[as.character(gid_of_rule[j])]]
    sub_yr <- yr_int[sub_rows]
    keyed <- sub_yr >= rules$year_start[r] & sub_yr <= rules$year_end[r]
    if (!any(keyed)) {
      hits[[j]] <- integer(0L)
      next
    }
    k_rows <- sub_rows[keyed]
    ru <- rule_unit[r]
    ri <- rule_indicator[r]
    unscoped <- (!is.na(ru) & is.na(unit_vec[k_rows])) |
      (!is.na(ri) & is.na(ind_vec[k_rows]))
    if (any(unscoped)) {
      .abort_unscoped_correction(
        rules[r, ],
        k_rows[unscoped],
        c(unit = ru, indicator = ri)
      )
    }
    ok <- (is.na(ru) | (!is.na(unit_vec[k_rows]) & unit_vec[k_rows] == ru)) &
      (is.na(ri) | (!is.na(ind_vec[k_rows]) & ind_vec[k_rows] == ri))
    hits[[j]] <- k_rows[ok]
  }
  rows <- unlist(hits, use.names = FALSE)
  if (length(rows) == 0L) {
    return(unchanged)
  }
  # Upstream's gate forbids overlapping rules, so a row matching two would
  # mean the table and its gate disagree; say so rather than pick one.
  if (anyDuplicated(rows) > 0L) {
    cli::cli_abort(
      "Two label-item correction rules match the same row.",
      class = "whep_error_overlapping_label_item_corrections"
    )
  }
  hit_lens <- lengths(hits)
  label[rows] <- rep(rules$correct_label[active_rules], hit_lens)
  relabelled <- none
  relabelled[rows] <- TRUE
  unrouted <- none
  # `UNROUTED` sentinel marks rows belonging to no polity (whep-polities #692).
  unrouted[rows] <- rep(
    rules$polity_code[active_rules] %in% "UNROUTED",
    hit_lens
  )
  list(label = label, relabelled = relabelled, unrouted = unrouted)
}

.abort_unscoped_correction <- function(rule, rows, scope) {
  scope <- scope[!is.na(scope)]
  cli::cli_abort(
    c(
      "A label-item correction is scoped on {.field {names(scope)}}, which
      the caller did not give.",
      x = "Rule {.val {rule$source}} / {.val {rule$source_label}} /
      {.val {rule$item}} {rule$year_start}-{rule$year_end} applies only
      where {.field {names(scope)}} is {.val {scope}}, and
      {length(rows)} row{?s} it would otherwise match give{?s/} no value.",
      i = "Pass {.arg {names(scope)}} to {.fn resolve_polity_label} for these
      rows."
    ),
    class = "whep_error_unscoped_label_item_correction"
  )
}

# The alias rules a caller asked for. `disposition` arrived with whep-polities
# #667: empty for an observed territory, `"back_cast"` where the source
# reconstructs years onto a boundary that did not exist yet. A snapshot taken
# before that revision has no such column, and every one of its rules is an
# observation.
.alias_rules_by_disposition <- function(aliases, back_cast) {
  if (!isTRUE(back_cast) && !isFALSE(back_cast)) {
    cli::cli_abort("{.arg back_cast} must be {.code TRUE} or {.code FALSE}.")
  }
  if (back_cast || !"disposition" %in% names(aliases)) {
    return(aliases)
  }
  aliases[is.na(aliases$disposition) | aliases$disposition != "back_cast", ]
}

# Normalised names that live polities of two different countries carry AT THE
# SAME TIME. A subnational polity's parenthesised qualifier counts as a name
# here, because it is often the other name a source uses: Mexico City's polity
# is "Ciudad de México (Distrito Federal)", and the subnational panel reports it
# as "Distrito Federal", which is also Brazil's. Only refusal reads the
# qualifiers; matching does not. Other polities' qualifiers describe the
# container instead -- `VNM-1887-1954` is "Vietnam (French Indochina)" -- and
# counting them refused "French Indochina" itself for its 67 years.
#
# COEXISTENCE IS WHAT MAKES TWO COUNTRIES' NAMES DIFFERENT TERRITORIES. Without
# it, one territory's own lineage counts as a collision whenever its ISO3 code
# changes: `NSW-1800-1901` then `AUS-NSW-1901-2025`, `MOR-1904-1911` then
# `MAR-1911-1958`, `PAL-1920-1948` then `PSE-1948-2025`. Refusing those undid
# 5,165 of the resolutions the name route makes on whep-polities 4bce63d4's
# tables, every one of them the right period of the right territory. Spans
# are compared on the exclusive bound the year test uses, so a succession year
# is not an overlap.
.cross_country_polity_names <- function(
  pol,
  polity_name,
  polity_type,
  nm_strip = NULL,
  nm_full = NULL
) {
  n_pol <- length(polity_name)
  qualifier <- rep(NA_character_, n_pol)
  sub_idx <- which(
    !is.na(polity_type) &
      polity_type == "subnational" &
      !is.na(polity_name) &
      grepl("(", polity_name, fixed = TRUE)
  )
  if (length(sub_idx) > 0L) {
    qualifier[sub_idx] <- stringr::str_match(
      polity_name[sub_idx],
      "\\(([^)]*)\\)"
    )[, 2L]
  }
  # The names an unqualified label meets (stripped, and the subnational
  # qualifier on its own) and the full names a qualified label meets.
  nm_strip <- nm_strip %||% .norm_polity_name(polity_name)
  nm_full <- nm_full %||% .norm_polity_label(polity_name)
  qual_strip <- rep(NA_character_, n_pol)
  q_ok <- !is.na(qualifier)
  if (any(q_ok)) {
    qual_strip[q_ok] <- .norm_polity_name(qualifier[q_ok])
  }
  keys <- c(nm_strip, qual_strip, nm_full)
  ctry <- rep(pol$country, 3L)
  st <- rep(pol$start_year, 3L)
  en <- rep(pol$join_end_year, 3L)
  ok <- !is.na(keys) & nzchar(keys) & !is.na(ctry)
  if (!any(ok)) {
    return(character(0L))
  }
  keys <- keys[ok]
  ctry <- ctry[ok]
  st <- st[ok]
  en <- en[ok]
  dup <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
  if (!any(dup)) {
    return(character(0L))
  }
  grps <- split(which(dup), keys[dup])
  shared <- vapply(
    grps,
    function(idx) {
      gc <- ctry[idx]
      if (length(unique(gc)) <= 1L) {
        return(FALSE)
      }
      gs <- st[idx]
      ge <- en[idx]
      any(
        outer(gc, gc, `!=`) &
          outer(gs, ge, `<`) &
          outer(ge, gs, `>`)
      )
    },
    logical(1L)
  )
  names(shared)[shared]
}

.warn_ambiguous_polity_names <- function(labels) {
  labels <- sort(unique(as.character(labels)))
  if (length(labels) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    c(
      "{length(labels)} label{?s} name{?s/} polities in several countries and
       {cli::qty(length(labels))}{?was/were} left unresolved: {.val {labels}}.",
      i = "Pass {.arg country} (ISO3) to choose between them."
    ),
    class = "whep_warn_ambiguous_polity_name"
  )
}

#' Drop resolution candidates contained in another candidate.
#'
#' `cand` holds the live polities a label matched; `year` is the year asked
#' for, or `NA`. A candidate that the published containment edge places inside
#' another candidate (directly or transitively through intermediate union
#' polities) -- over edges whose intervals cover `year`, or any edge when no
#' year was given -- is removed, so the container answers for the identity the
#' members merely share. Edge intervals follow the polity convention: start
#' inclusive, end exclusive at a succession, inclusive at the open end; a
#' member on its succession year steps aside either way, which can only hand
#' the answer to its container.
#' @noRd
.drop_contained_candidates <- function(cand, year) {
  edge <- polity_containment
  if (!is.na(year)) {
    edge <- edge[
      edge$start_year <= year & year <= edge$end_year,
      ,
      drop = FALSE
    ]
  }
  contained <- character(0)
  frontier <- unique(cand$polity_code)
  while (length(frontier) > 0L) {
    next_members <- unique(edge$member_code[edge$container_code %in% frontier])
    next_members <- setdiff(next_members, contained)
    if (length(next_members) == 0L) {
      break
    }
    contained <- c(contained, next_members)
    frontier <- next_members
  }
  cand[!cand$polity_code %in% contained, , drop = FALSE]
}
