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
.norm_polity_label <- function(x) {
  x <- tolower(trimws(x))
  # NFKD + drop non-ASCII: "Reunion" and "Turkiye" lose their diacritics.
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- sub("^the\\s+", "", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  trimws(gsub("\\s+", " ", x))
}

# Normalisation of a POLITY NAME, mirroring `matchlib.norm`: the label key with
# parenthesised qualifiers DROPPED. A polity's name carries its own
# disambiguation -- "Zimbabwe (1900-1953)", "Santa Cruz (department of
# Bolivia)" -- and an unqualified label must still reach it. Never applied to
# a source label.
.norm_polity_name <- function(x) {
  x <- tolower(trimws(x))
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  .norm_polity_label(gsub("\\s*\\(.*?\\)\\s*", " ", x))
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

# Whether a source label carries a bracketed qualifier (a truncated one too).
# Such a label may match a polity NAME only when the name carries the same
# qualifier: "(excl ...)", "(incl ...)" and "(former)" name a different
# territory from the bare name.
.has_label_qualifier <- function(x) {
  grepl("[([]", x)
}

# Labels the canonical-name route must refuse, derived from the crosswalk rather
# than listed here.
#
# An area the crosswalk leaves `unmapped` has no polity to attribute to, and
# letting a name lookup supply one behind its back is the second-authority
# problem again. Today that is exactly one area: FAOSTAT 351 "China", the
# aggregate of mainland (41), Hong Kong (96), Macao (128) and Taiwan (214), each
# of which reports separately. The name route resolved it anyway, because
# polity-name normalisation drops a NAME's parenthesised qualifier -- the rule
# that lets
# "Zimbabwe (1900-1953)" answer to "zimbabwe" also folds CHN-1950-2025
# "China (PRC)" onto "china" -- which attributes aggregate rows to the mainland
# polity and double-counts them against 41 + 96 + 128 + 214.
#
# The ALIAS route is untouched. A curator who decides what a given source means
# by "China" still wins, and that is where such a decision belongs.
.refused_polity_label_names <- function() {
  cw <- polity_area_crosswalk
  unmapped <- cw[!is.na(cw$mapping_status) & cw$mapping_status == "unmapped", ]
  names <- c(unmapped$area_name, unmapped$legacy_polity_name)
  # Both keys: the label key refuses the area's own label verbatim, the name
  # key the bare form an unqualified label meets on the name route.
  unique(stats::na.omit(c(.norm_polity_label(names), .norm_polity_name(names))))
}

# The resolver over explicit tables, so the rules can be exercised on fixtures
# shaped like a later upstream revision than the shipped snapshot (#680's
# cross-country names need subnational polities the snapshot does not carry).
.resolve_polity_label <- function(label, query, back_cast, tables) {
  n <- length(label)

  recycle <- function(x, nm) {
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
  source <- recycle(query$source, "source")
  year <- recycle(query$year, "year")
  item <- recycle(query$item, "item")
  unit <- recycle(query$unit, "unit")
  indicator <- recycle(query$indicator, "indicator")
  country <- toupper(trimws(as.character(recycle(query$country, "country"))))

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
  country[corrected$relabelled] <- NA_character_
  aliases <- .alias_rules_by_disposition(tables$aliases, back_cast)
  periods <- tables$polities

  # Normalise both sides once: each route below needs the same key for a label.
  alias_key <- label_key_of(aliases$source_label)
  label_key <- label_key_of(label)

  # Identity fallbacks, tried only after the alias route misses.
  #
  # A DEAD POLITY MUST NOT BE A RESOLUTION CANDIDATE, for the same reason
  # `data-raw/table_mappings.R` filters them out of the crosswalk build: upstream
  # retires a polity when a finer or corrected split supersedes it, and both rows
  # stay in the published `polities` table because looking up a code you already
  # hold is legitimate. What must not happen is resolving TO one.
  #
  # Only the INFERENCE routes below are filtered. The alias route is not: an alias
  # names a code explicitly, and a curator who decided a label means a particular
  # polity has made that decision whatever its status.
  #
  # Unfiltered, a corrected period and the row it corrected both cover the same
  # year, the ambiguity guard cannot separate them, and the label resolves to
  # nothing. Measured after the #530 re-sync: `CAN-1948-2025` (retired) sat beside
  # `CAN-1949-2025`, and the same shape held for BRA, ARG, AGO, GRC and IRQ --
  # 234 of `mueller_synthetic_n`'s 5,043 rows unresolvable, every one of them with
  # exactly one LIVE candidate.
  #
  # `polities` is an sf data frame and sf is only suggested, so the attribute
  # columns are taken by name rather than through `sf::st_drop_geometry()`.
  # `.polity_is_live()` is the package's one reading of which rows are dead.
  alive <- .polity_is_live(periods$wiki_status)
  pol <- data.frame(
    polity_code = periods$polity_code[alive],
    start_year = periods$start_year[alive],
    end_year = periods$end_year[alive],
    country = .polity_country(
      periods$polity_code[alive],
      periods$iso3_code[alive]
    ),
    stringsAsFactors = FALSE
  )
  # The exclusive upper bound the year test below compares against: EXCLUSIVE AT
  # A SUCCESSION, INCLUSIVE AT AN OPEN END, the same reading
  # `.polity_join_end_year()` gives `add_polity_code()` (#577). Read strictly
  # exclusively, the label route answered `NA` for every polity whose interval
  # ends at the open-period sentinel -- 203 of the 204 present-day countries in
  # `gleam_geographic_hierarchy` at 2025 -- while the numeric route resolved them
  # normally (#712).
  #
  # Openness is ABSENCE OF A SUCCESSOR, not `end_year == max(end_year)`. The year
  # test would widen a period that ends at the maximum AND is succeeded, and that
  # is what puts two candidates on a succession year; `.open_polity_codes()`
  # already excludes the handed-over periods, so the widening can only add years
  # nothing else claims.
  pol$join_end_year <- .polity_join_end_year(
    pol$end_year,
    NA_integer_,
    pol$polity_code %in% .open_polity_codes(periods)
  )
  # Two keys per polity name: without its own qualifier, for an unqualified
  # label, and with it, for a label that carries one (`by_name()` below).
  name_key <- .norm_polity_name(periods$polity_name[alive])
  name_full_key <- .norm_polity_label(periods$polity_name[alive])
  qualified <- keeps_qualifiers & .has_label_qualifier(label)
  # The ISO3 index is what makes this usable for the datasets that motivated it.
  # The alias map is keyed on the labels curators had to decide about, so a label
  # that is simply a current ISO3 code is not in it: without this route,
  # `mueller_synthetic_n`'s `iso3c` column resolved 380 of 5,043 rows -- only the
  # 11 FAO-style legacy codes the map does carry -- and `crops_manure_n`'s `ISO`
  # 860 of 31,648. Upstream's matcher resolves "by alias, then ISO/name family +
  # year containment", so this is the second half of that rule, not a new one.
  iso_key <- toupper(trimws(periods$iso3_code[alive]))
  refuse_names <- .refused_polity_label_names()
  # Names coexisting polities of more than one country carry (#680). Refused
  # below when the caller gives no country to choose between them.
  shared_names <- .cross_country_polity_names(
    pol,
    periods$polity_name[alive],
    periods$polity_type[alive]
  )

  family <- function(code) sub("-.*", "", code)

  by_name <- function(i) {
    if (label_key[i] %in% refuse_names) {
      return(NA_character_)
    }
    if (is.na(country[i]) && label_key[i] %in% shared_names) {
      return(NA_character_)
    }
    # A QUALIFIED LABEL NEVER FALLS BACK TO ITS BARE NAME. "australia (excl
    # victoria)" is not Australia: it may match a polity name only when the
    # name carries the same qualifier, and otherwise needs an alias of its own.
    hit <- if (qualified[i]) {
      which(name_full_key == label_key[i])
    } else {
      which(name_key == label_key[i])
    }
    # An ISO3 code is only ever three letters, so trying the ISO3 index for
    # anything longer cannot match and would only widen the failure surface.
    # Not for a relabelled row: its corrected label is a territory's NAME, and
    # reading it as an ISO3 code would reopen the code route the correction
    # exists to bypass.
    if (
      length(hit) == 0L &&
        !corrected$relabelled[i] &&
        grepl("^[a-z]{3}$", label_key[i])
    ) {
      hit <- which(!is.na(iso_key) & iso_key == toupper(label_key[i]))
    }
    if (!is.na(country[i])) {
      hit <- hit[pol$country[hit] %in% country[i]]
    }
    if (length(hit) == 0L) {
      return(NA_character_)
    }
    cand <- pol[hit, , drop = FALSE]
    if (!is.na(year[i])) {
      cand <- .polity_year_candidates(cand, year[i])
    }
    # A MEMBER NEVER CLAIMS ITS CONTAINER'S IDENTITY (whep#1000). Subnational
    # polities carry their container's ISO3 -- Japan's 46 prefectures all say
    # `JPN` -- so an ISO3 or name hit can return the container and its members
    # together, and the guard below would then answer NA for Japan itself.
    # The containment edge decides which is which: a candidate that is a
    # member of another candidate, over an edge covering the year, steps
    # aside. Only the edge decides, never `polity_type`, so a subnational
    # polity whose container is not among the candidates keeps its own claim.
    if (nrow(cand) > 1L) {
      cand <- .drop_contained_candidates(cand, year[i])
    }
    # THE AMBIGUITY GUARD IS THE DESIGN. Nested periodisations and known
    # duplicates make several polities share a normalised name, so resolving by
    # row order would invent an answer -- which is precisely what the alias map
    # exists to state explicitly. With no year given, several periods of one
    # territory are as ambiguous as two different territories.
    if (nrow(cand) != 1L) {
      return(NA_character_)
    }

    # A CURATED RULE THAT SPEAKS ABOUT THIS YEAR OUTRANKS THE NAME, whatever its
    # source. Falling through on any alias miss lets the name contradict every
    # rule written for the label; refusing to fall through at all sends labels
    # that merely carry a source-scoped alias back to NA. What separates the two
    # is not source but AGREEMENT, so the name answers only where no rule speaks
    # about that year, or where the rules that do speak agree on the family.
    # Year-scoped rules are silent outside their span.
    speaks <- which(alias_key == label_key[i])
    if (length(speaks) > 0L) {
      rules <- aliases[speaks, ]
      # Same half-open rule as the year filter below: a rule bounded on one side
      # speaks about the years inside that bound, not about every year.
      rlo <- ifelse(is.na(rules$year_start), -Inf, rules$year_start)
      rhi <- ifelse(is.na(rules$year_end), Inf, rules$year_end)
      scoped <- !is.na(rules$year_start) | !is.na(rules$year_end)
      covering <- !scoped |
        is.na(year[i]) |
        (year[i] >= rlo & year[i] <= rhi)
      fams <- unique(family(rules$polity_code[covering]))
      if (length(fams) > 0L && !family(cand$polity_code[1]) %in% fams) {
        return(NA_character_)
      }
    }
    cand$polity_code[1]
  }

  # Each element's answer depends on nothing but these per-element values and
  # the tables above, so the routes run once per DISTINCT combination and the
  # answer is mapped back to every row carrying it. A panel repeats each
  # label-year many times over -- `crops_manure_n`'s 31,648 rows hold far
  # fewer distinct ones -- and the per-row loop below is the resolver's cost
  # (whep#1349). First occurrences are visited in row order, so an abort
  # names the same first offending row it always did.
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
  resolved <- vapply(
    vctrs::vec_unique_loc(row_key),
    function(i) {
      # An UNROUTED rule's rows belong to no polity: a wrong territory with no
      # right one to land on. Upstream says to drop them rather than resolve
      # `correct_label`, so no route gets a turn.
      if (corrected$unrouted[i]) {
        return(NA_character_)
      }
      hit <- which(alias_key == label_key[i])
      if (length(hit) == 0L) {
        return(by_name(i))
      }
      cand <- aliases[hit, ]

      # A source-scoped alias applies only to that source.
      keep <- is.na(cand$source) |
        cand$source == "" |
        (!is.na(source[i]) & cand$source == source[i])
      cand <- cand[keep, ]
      # No applicable rule for this source -- the name route gets its turn, and
      # its own agreement check decides whether answering would contradict the
      # rules that do exist.
      if (nrow(cand) == 0L) {
        return(by_name(i))
      }

      # A year-scoped alias applies only inside its range. With no year given,
      # only unscoped aliases can match -- guessing a year would invent an
      # answer.
      #
      # A MISSING BOUND IS UNBOUNDED ON THAT SIDE, not unscoped on both.
      # Requiring both bounds before honouring either makes a half-open range
      # do nothing at all: one published alias is `italy | iia | (blank) | 1860
      # -> SAR-1800-1860`, and with `year_start` empty the 1860 bound would be
      # ignored, so IIA data labelled "italy" would resolve to Sardinia in the
      # year 2000. Upstream's validate_alias_chain_overlaps.py applies the same
      # rule for the same reason.
      lo <- ifelse(is.na(cand$year_start), -Inf, cand$year_start)
      hi <- ifelse(is.na(cand$year_end), Inf, cand$year_end)
      scoped <- !is.na(cand$year_start) | !is.na(cand$year_end)
      in_range <- !scoped |
        (!is.na(year[i]) & year[i] >= lo & year[i] <= hi)
      cand <- cand[in_range, ]
      # A YEAR mismatch does fall through, unlike the source mismatch above: for
      # years no alias speaks about, the name route answers correct history
      # rather than overriding curation. A source-scoped alias claims a label's
      # meaning for a reporter; a year-scoped one claims it for a span, and
      # outside that span it is silent, not contradicted.
      if (nrow(cand) == 0L) {
        return(by_name(i))
      }
      # An indicator-scoped alias applies only to rows carrying that indicator
      # (whep-polities #703). Upstream never lets a blank and a scoped rule, or
      # two rules with one scope, claim the same label, source and year, so at
      # most one candidate survives. A split that leaves this row's indicator
      # out answers `NA` and does NOT fall through to the name route: the
      # unit's name would send crop rows back onto the post-split polygon.
      cand <- .alias_rules_for_indicator(
        cand,
        indicator[i],
        c(label = label[i], source = source[i], year = year[i])
      )
      if (nrow(cand) == 0L) {
        return(NA_character_)
      }

      # Most specific first: year-scoped, then source-scoped, then narrower
      # span. A half-open range counts as scoped and gets an infinite span, so
      # it outranks a rule with no bounds at all and loses to any rule bounded
      # on both sides.
      lo <- ifelse(is.na(cand$year_start), -Inf, cand$year_start)
      hi <- ifelse(is.na(cand$year_end), Inf, cand$year_end)
      scoped <- !is.na(cand$year_start) | !is.na(cand$year_end)
      span <- hi - lo
      ord <- order(
        -(2L *
          as.integer(scoped) +
          as.integer(!is.na(cand$source) & cand$source != "")),
        span
      )
      cand$polity_code[ord[1]]
    },
    character(1)
  )[row_group]
  .warn_ambiguous_polity_names(
    label[
      is.na(resolved) &
        !corrected$unrouted &
        is.na(country) &
        label_key %in% shared_names
    ]
  )
  resolved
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
  if (is.null(rules) || nrow(rules) == 0L || all(is.na(item))) {
    return(unchanged)
  }
  original <- key(label)
  rule_key <- key(rules$source_label)
  year <- suppressWarnings(as.integer(year))
  scope <- function(x) {
    if (is.null(x)) rep(NA_character_, n) else rep_len(as.character(x), n)
  }
  rule_scope <- function(column) {
    if (column %in% names(rules)) {
      as.character(rules[[column]])
    } else {
      rep(NA_character_, nrow(rules))
    }
  }
  unit <- scope(unit)
  indicator <- scope(indicator)
  rule_unit <- rule_scope("unit")
  rule_indicator <- rule_scope("indicator")
  # `lapply()`, not `purrr::map()`: map would wrap the classed abort below in
  # its own indexed error class.
  hits <- lapply(seq_len(nrow(rules)), function(r) {
    keyed <- !is.na(source) &
      source == rules$source[r] &
      original == rule_key[r] &
      !is.na(item) &
      item == rules$item[r] &
      !is.na(year) &
      year >= rules$year_start[r] &
      year <= rules$year_end[r]
    unscoped <- keyed &
      ((!is.na(rule_unit[r]) & is.na(unit)) |
        (!is.na(rule_indicator[r]) & is.na(indicator)))
    if (any(unscoped)) {
      .abort_unscoped_correction(
        rules[r, ],
        which(unscoped),
        c(unit = rule_unit[r], indicator = rule_indicator[r])
      )
    }
    which(
      keyed &
        (is.na(rule_unit[r]) | (!is.na(unit) & unit == rule_unit[r])) &
        (is.na(rule_indicator[r]) |
          (!is.na(indicator) & indicator == rule_indicator[r]))
    )
  })
  rows <- unlist(hits)
  # Upstream's gate forbids overlapping rules, so a row matching two would
  # mean the table and its gate disagree; say so rather than pick one.
  if (anyDuplicated(rows) > 0L) {
    cli::cli_abort(
      "Two label-item correction rules match the same row.",
      class = "whep_error_overlapping_label_item_corrections"
    )
  }
  label[rows] <- rep(rules$correct_label, lengths(hits))
  relabelled <- none
  relabelled[rows] <- TRUE
  unrouted <- none
  unrouted[rows] <- rep(
    rules$polity_code %in% .label_item_unrouted,
    lengths(hits)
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

# The `polity_code` whep-polities writes on a label-item rule whose rows belong
# to no polity (#692, `matchlib.LABEL_ITEM_UNROUTED`).
.label_item_unrouted <- "UNROUTED"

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

# The alias rules of `cand` that apply to a row carrying `indicator`.
# `indicator` (whep-polities #703) is the alias map's optional last column:
# blank or `NA` means any indicator, a value (one of the panel's own
# `indicator` strings, e.g. `"area"`, `"landuse"`) limits the rule to rows
# carrying exactly it. A map without the column -- every snapshot before #703 --
# has no scoped rule, so `cand` is returned unchanged.
#
# Where any candidate is scoped, the label is split per indicator for this
# source and year, and a row with no indicator can be neither placed nor ruled
# out: that aborts with class `whep_error_unscoped_indicator_alias` rather than
# letting file order pick one side of the split. The result may be empty, which
# the caller reads as "the split routes this indicator nowhere".
.alias_rules_for_indicator <- function(cand, indicator, where) {
  if (!"indicator" %in% names(cand)) {
    return(cand)
  }
  scope <- as.character(cand$indicator)
  scoped <- !is.na(scope) & scope != ""
  if (!any(scoped)) {
    return(cand)
  }
  if (is.na(indicator)) {
    .abort_unscoped_alias(where, unique(scope[scoped]))
  }
  cand[!scoped | scope == as.character(indicator), , drop = FALSE]
}

.abort_unscoped_alias <- function(where, scopes) {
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

# The country a polity belongs to, for restricting the name route: its ISO3
# code, and its code prefix where upstream records none.
.polity_country <- function(polity_code, iso3_code) {
  iso <- toupper(trimws(iso3_code))
  dplyr::if_else(is.na(iso) | iso == "", sub("-.*", "", polity_code), iso)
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
.cross_country_polity_names <- function(pol, polity_name, polity_type) {
  qualifier <- stringr::str_match(polity_name, "\\(([^)]*)\\)")[, 2]
  qualifier[is.na(polity_type) | polity_type != "subnational"] <- NA
  # The names an unqualified label meets (stripped, and the subnational
  # qualifier on its own) and the full names a qualified label meets.
  named <- tibble::tibble(
    key = c(
      .norm_polity_name(c(polity_name, qualifier)),
      .norm_polity_label(polity_name)
    ),
    country = rep(pol$country, 3L),
    start = rep(pol$start_year, 3L),
    end = rep(pol$join_end_year, 3L)
  ) |>
    dplyr::filter(!is.na(.data$key), .data$key != "", !is.na(.data$country)) |>
    dplyr::filter(dplyr::n_distinct(.data$country) > 1L, .by = "key")
  shared <- purrr::map_lgl(
    split(named, named$key),
    function(g) {
      any(
        outer(g$country, g$country, `!=`) &
          outer(g$start, g$end, `<`) &
          outer(g$end, g$start, `>`)
      )
    }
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
#' another candidate -- over an edge whose interval covers `year`, or any edge
#' when no year was given -- is removed, so the container answers for the
#' identity the members merely share. Edge intervals follow the polity
#' convention: start inclusive, end exclusive at a succession, inclusive at
#' the open end; a member on its succession year steps aside either way,
#' which can only hand the answer to its container.
#' @noRd
.drop_contained_candidates <- function(cand, year) {
  edge <- polity_containment
  edge <- edge[edge$container_code %in% cand$polity_code, , drop = FALSE]
  if (!is.na(year)) {
    edge <- edge[
      edge$start_year <= year & year <= edge$end_year,
      ,
      drop = FALSE
    ]
  }
  contained <- unique(edge$member_code)
  cand[!cand$polity_code %in% contained, , drop = FALSE]
}

# The candidate periods of one identifier that cover `year`, read the way
# `add_polity_code()` reads a span: EXCLUSIVE AT A SUCCESSION, INCLUSIVE AT AN
# OPEN END (#577).
#
# STRICT CONTAINMENT OUTRANKS THE WIDENING, and that precedence is the whole
# reason this is a helper rather than one predicate. Widening every open period
# unconditionally is what puts two candidates on a boundary year -- the failure
# mode of #720 -- because a terminated aggregate records no successor and is
# therefore open by the successor test: `EGYSUD-1934-1956` reaches 1956 beside
# `EGY-1925-1967`, `CODRU-1922-1960` reaches 1960 beside `COD-1960-2025`, and
# `MASG-1946-1963` reaches 1963 beside `MYS-1963-1965`. The ambiguity guard in
# the caller then answers `NA` for a year that used to resolve. A period whose
# declared span really contains the year is the better answer than one that only
# reaches it by the open-end rule, so the widened bound is consulted only when
# nothing claims the year outright. Measured on the shipped snapshot: over 1,020
# identifiers x 1850:2026 this adds 700 resolutions (680 at the 2025 sentinel,
# 20 in the last year of a terminated period upstream records no successor for,
# `ANT-1961-2010` in 2010 among them) and moves NONE.
.polity_year_candidates <- function(cand, year) {
  starts <- !is.na(cand$start_year) & year >= cand$start_year
  declared <- starts & !is.na(cand$end_year) & year < cand$end_year
  widened <- starts & !is.na(cand$join_end_year) & year < cand$join_end_year
  cand[if (any(declared)) declared else widened, , drop = FALSE]
}
