whep_polities_gpkg <- Sys.getenv(
  "WHEP_POLITIES_GPKG",
  unset = path.expand("~/whep-polities/data/final/polities_database.gpkg")
)

polities <- sf::st_read(whep_polities_gpkg, quiet = TRUE)
polities$iso3c <- polities$iso3_code
polities$has_geometry <- !sf::st_is_empty(polities)

# Exclude retired/superseded polities from the shipped `polities` table itself
# (maintainer decision on epic #1670 / issue #1671). A dead row has no valid
# geometry or resolution role once superseded; callers resolving historical
# codes after a rename read `polity_code_renames` instead of keeping dead rows
# live in the default table.
dead_polity_mask <- !is.na(polities$wiki_status) &
  polities$wiki_status %in% c("retired", "superseded")
dropped_dead <- sum(dead_polity_mask)
if (dropped_dead > 0L) {
  polities <- polities[!dead_polity_mask, , drop = FALSE]
  cli::cli_inform(
    "Excluded {dropped_dead} retired/superseded polities from shipped polities;
     {nrow(polities)} live rows remain."
  )
}

polity_attrs <- polities |>
  sf::st_drop_geometry() |>
  dplyr::mutate(polity_prefix = sub("-.*", "", .data$polity_code)) |>
  dplyr::select(
    polity_prefix,
    polity_code,
    polity_name,
    polity_start_year = start_year,
    polity_end_year = end_year,
    polity_type,
    iso3_code,
    cow_code,
    continent,
    wiki_status,
    polygon_status,
    has_geometry
  )
known_polity_prefixes <- unique(polity_attrs$polity_prefix)
live_polity_attrs <- polity_attrs

excel_na <- c("", "NA", "#N/A", "#DIV/0!", "#REF!")

# repair_table_labels(): cleans vendored regions_full.csv labels before
# building the crosswalk and polity_regions.
source("data-raw/_labels.R")
# The source-label -> polity map published by whep-polities
# (data/final/label_alias_map.csv, gated there by write_label_alias_map.py
# --check). Embedded rather than resolved at runtime, for the same reason
# `polities` is: a package function cannot depend on a sibling checkout existing.
#
# This exists because `add_polity_code()` resolves NUMERIC area codes and nothing
# resolved a country LABEL. Datasets carrying labels therefore had no supported
# path to a polity: mueller_synthetic_n's `iso3c` column holds FAO-style legacy
# codes (BZE, ROM, ZAR) and lassaletta_grassland_share's `Country` holds name
# variants (Cape Verde, Swaziland), and both simply went unresolved. Building a
# lookup here instead of consuming the published one would make this package a
# second authority for label -> polity, which is exactly what misattributed
# FAOSTAT data in #387.
whep_label_alias_map <- Sys.getenv(
  "WHEP_POLITIES_LABEL_ALIAS_MAP",
  unset = path.expand("~/whep-polities/data/final/label_alias_map.csv")
)

# Fail with an explanation rather than readr's bare "does not exist". This file
# is published by whep-polities and arrives with lbm364dl/whep-polities#39,
# whereas polities_database.gpkg is already on that repo's main -- so this is the
# one upstream artifact a regeneration can be missing, and the raw error names a
# path without saying what provides it.
if (!file.exists(whep_label_alias_map)) {
  cli::cli_abort(c(
    "The published label alias map is missing.",
    x = "Looked for {.path {whep_label_alias_map}}.",
    i = paste(
      "It is published by whep-polities as",
      "{.path data/final/label_alias_map.csv} and gated there by",
      "{.code scripts/write_label_alias_map.py --check}."
    ),
    i = paste(
      "If that repository is checked out elsewhere, point",
      "{.envvar WHEP_POLITIES_LABEL_ALIAS_MAP} at the file."
    ),
    i = paste(
      "The committed data/polity_label_aliases.rda already carries the",
      "aliases, so only regeneration is affected, not use."
    )
  ))
}

# Exhaustive by intent, and in upstream's column order: the header check below
# compares against these names.
alias_map_types <- readr::cols(
  source_label = readr::col_character(),
  source = readr::col_character(),
  year_start = readr::col_integer(),
  year_end = readr::col_integer(),
  polity_code = readr::col_character(),
  common_name = readr::col_character(),
  confidence = readr::col_character(),
  # How many source rows were actually observed for this label, 0 when the
  # label is merely mappable.
  observed_rows = readr::col_double(),
  # whep-polities #667: '' when the source observed the territory,
  # 'back_cast' when its years are a reconstruction onto a boundary that did
  # not exist yet -- such an alias may begin before its target polity does, by
  # design.
  disposition = readr::col_character(),
  # whep-polities #703: '' when the alias applies to every indicator, else the
  # one panel indicator it routes. A key column: `resolve_polity_label()`
  # filters candidate rules on it.
  indicator = readr::col_character()
)

# Reads the map and returns it with exactly the declared columns. A revision
# older than #667 / #703 lacks the trailing `disposition` / `indicator`, and
# every one of its rules is an observation for any indicator, so the missing
# columns are added as `NA`, which is exact. Any other header aborts: readr
# would read an undeclared column with a guessed type and nothing downstream
# would use it, so a new key column -- as `indicator` is -- would be ignored
# and its rules applied to every row.
read_label_alias_map <- function(path) {
  expected <- names(alias_map_types$cols)
  header <- names(readr::read_csv(
    path,
    n_max = 0L,
    show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  ))
  legacy <- list(
    utils::head(expected, -1L),
    utils::head(expected, -2L)
  )
  known <- identical(header, expected) ||
    any(vapply(legacy, identical, logical(1), header))
  if (!known) {
    cli::cli_abort(c(
      "The published label alias map has an unexpected header.",
      x = "Got {.val {header}}.",
      i = "Teach {.fn resolve_polity_label} every key column before shipping it."
    ))
  }
  types <- alias_map_types
  types$cols <- types$cols[header]
  aliases <- readr::read_csv(
    path,
    show_col_types = FALSE,
    na = excel_na,
    col_types = types
  )
  for (column in setdiff(expected, header)) {
    aliases[[column]] <- NA_character_
  }
  aliases
}
polity_label_aliases <- read_label_alias_map(whep_label_alias_map)

# BUILD GUARD FOR INDICATOR-SCOPED ALIASES (whep-polities #703). A scoped rule
# is only honoured by a resolver that filters on it; an older one would rank
# the rules of a split as ties and send every indicator wherever file order
# points. So the build stops unless (a) every scope is a value this package's
# resolver was written for, on a slug upstream allows it on, (b) the resolver
# carries the filter, and (c) the count matches what the manifest of the same
# revision publishes, so a map and manifest from different revisions cannot
# ship a split unnoticed.
alias_indicator_scopes <- c(
  "area",
  "production",
  "yield",
  "livestock_stock",
  "landuse"
)
alias_scoped <- !is.na(polity_label_aliases$indicator)
bad_scope <- alias_scoped &
  (!polity_label_aliases$indicator %in% alias_indicator_scopes |
    !grepl("^(juan-subnational|whep-lab-.+)$", polity_label_aliases$source))
if (any(bad_scope)) {
  cli::cli_abort(c(
    "The published label alias map carries an indicator scope this package
     does not know.",
    x = "{sum(bad_scope)} rule{?s}, e.g.
     {.val {utils::head(polity_label_aliases$source_label[bad_scope], 5)}}.",
    i = "Teach {.fn resolve_polity_label} what it means before shipping it."
  ))
}
resolver_filters_indicator <- any(grepl(
  "whep_error_unscoped_indicator_alias",
  readLines(here::here("R", "polity_label_match.R")),
  fixed = TRUE
))
if (any(alias_scoped) && !resolver_filters_indicator) {
  cli::cli_abort(c(
    "The label alias map is split per indicator, but
     {.fn resolve_polity_label} does not filter aliases on it.",
    x = "Its {sum(alias_scoped)} scoped rule{?s} would be ranked as ties.",
    i = "Restore the indicator filter in {.path R/polity_label_match.R} before shipping."
  ))
}
whep_polities_manifest <- Sys.getenv(
  "WHEP_POLITIES_MANIFEST",
  unset = file.path(dirname(whep_label_alias_map), "polities_manifest.json")
)
manifest_scoped <- NULL
if (file.exists(whep_polities_manifest)) {
  alias_manifest <- jsonlite::read_json(whep_polities_manifest)$label_alias_map
  # A manifest older than #703 publishes no count, and its map no scoped rule.
  manifest_scoped <- alias_manifest$indicator_scoped_aliases %||% 0L
}
if (is.null(manifest_scoped) && any(alias_scoped)) {
  cli::cli_abort(c(
    "The label alias map is split per indicator, but no manifest says how
     many rules are.",
    x = "Looked for {.path {whep_polities_manifest}}.",
    i = "Point {.envvar WHEP_POLITIES_MANIFEST} at the same revision's
     {.path data/final/polities_manifest.json}."
  ))
}
if (!is.null(manifest_scoped) && sum(alias_scoped) != manifest_scoped) {
  cli::cli_abort(c(
    "The label alias map and the manifest disagree on indicator-scoped rules.",
    x = "The map has {sum(alias_scoped)}; the manifest publishes
     {manifest_scoped}.",
    i = "Rebuild from the same whep-polities revision that produced the map."
  ))
}

# THE LABEL KEY (whep-polities' label-qualifier fix). A revision whose manifest
# publishes `label_alias_map$label_key_why` keys every source label WITH its
# bracketed qualifier, and its rules were written for that key; an earlier one
# dropped qualifiers and its rules lean on it. The resolver reads the key off
# this attribute, so the snapshot and the key always come from one revision.
alias_label_key <- if (
  file.exists(whep_polities_manifest) &&
    !is.null(alias_manifest$label_key_why)
) {
  "qualifiers_kept"
} else {
  "qualifiers_dropped"
}
resolver_keeps_qualifiers <- any(grepl(
  ".alias_keeps_qualifiers",
  readLines(here::here("R", "polity_label_match.R")),
  fixed = TRUE
))
if (alias_label_key == "qualifiers_kept" && !resolver_keeps_qualifiers) {
  cli::cli_abort(c(
    "The label alias map keeps bracketed qualifiers in its labels, but
     {.fn resolve_polity_label} cannot read that key.",
    i = "Restore the label key in {.path R/polity_label_match.R} before shipping."
  ))
}
attr(polity_label_aliases, "label_key") <- alias_label_key

unknown_dispositions <- setdiff(
  stats::na.omit(polity_label_aliases$disposition),
  "back_cast"
)
if (length(unknown_dispositions) > 0L) {
  cli::cli_abort(c(
    "The published label alias map carries a disposition this package does not
     know.",
    x = "Unknown: {.val {unknown_dispositions}}.",
    i = "Teach {.fn resolve_polity_label} what it means before shipping it."
  ))
}

# Every published alias must name a polity the upstream database carries.
# Upstream gates the same invariant, so a failure here means the alias map and
# the GeoPackage were taken from different revisions rather than that the map is
# wrong. Checked against the freshly read `polities`, not against the committed
# data/polities.rda, because the two are regenerated together from this script.
unknown_alias_targets <- setdiff(
  polity_label_aliases$polity_code,
  polities$polity_code
)
if (length(unknown_alias_targets) > 0L) {
  cli::cli_abort(c(
    "The published label alias map targets polities this package cannot carry.",
    x = "Unknown: {.val {utils::head(unknown_alias_targets, 5)}}.",
    i = "Rebuild from the same whep-polities revision that produced the map."
  ))
}

# Rows a source files under another territory's label for one item
# (whep-polities #677, `label_item_corrections` in the manifest). Applied by
# `resolve_polity_label()` before any route when the caller passes `item`.
# Taken from the SAME upstream revision as the alias map, because a rule's
# `correct_label` is resolved through that map and `polity_code` records where
# it lands there. A revision older than #677 publishes no table; point
# WHEP_POLITIES_LABEL_ITEM_CORRECTIONS at a header-only copy to build from one,
# which says in the data that the revision had no rules, rather than letting a
# missing file pass silently.
whep_label_item_corrections <- Sys.getenv(
  "WHEP_POLITIES_LABEL_ITEM_CORRECTIONS",
  unset = path.expand(
    "~/whep-polities/data/final/source_label_item_corrections.csv"
  )
)
if (!file.exists(whep_label_item_corrections)) {
  cli::cli_abort(c(
    "The published label-item corrections table is missing.",
    x = "Looked for {.path {whep_label_item_corrections}}.",
    i = paste(
      "It is published by whep-polities as",
      "{.path data/final/source_label_item_corrections.csv}; point",
      "{.envvar WHEP_POLITIES_LABEL_ITEM_CORRECTIONS} at it."
    )
  ))
}
# Exhaustive by intent, like the alias map's list above, and in upstream's
# column order: the header check below compares against these names.
# `unit` and `indicator` (whep-polities #700) are key columns: blank means any
# unit / indicator, a value limits the rule to rows carrying exactly it.
label_item_correction_types <- readr::cols(
  source = readr::col_character(),
  source_label = readr::col_character(),
  item = readr::col_character(),
  year_start = readr::col_integer(),
  year_end = readr::col_integer(),
  unit = readr::col_character(),
  indicator = readr::col_character(),
  correct_label = readr::col_character(),
  polity_code = readr::col_character(),
  observed_rows = readr::col_double(),
  issue = readr::col_character(),
  evidence = readr::col_character()
)
label_item_scope_columns <- c("unit", "indicator")

# Reads the table and returns it with exactly the declared columns. A revision
# older than #700 has no scope columns and therefore no scoped rule, so both
# are added as `NA` (the same handling `disposition` gets), which is exact. Any
# other header aborts: readr would read an undeclared column with a guessed
# type and nothing downstream would use it, so a new key column -- as `unit`
# was -- would be ignored and its rules applied to every row.
read_label_item_corrections <- function(path) {
  expected <- names(label_item_correction_types$cols)
  legacy <- setdiff(expected, label_item_scope_columns)
  header <- names(readr::read_csv(
    path,
    n_max = 0L,
    show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  ))
  types <- label_item_correction_types
  if (identical(header, legacy)) {
    types$cols <- types$cols[legacy]
  }
  corrections <- readr::read_csv(
    path,
    show_col_types = FALSE,
    na = excel_na,
    col_types = types
  )
  if (identical(header, legacy)) {
    corrections$unit <- NA_character_
    corrections$indicator <- NA_character_
    corrections <- dplyr::relocate(
      corrections,
      dplyr::all_of(label_item_scope_columns),
      .after = "year_end"
    )
  }
  if (!identical(names(corrections), expected)) {
    cli::cli_abort(c(
      "The label-item corrections table has an unexpected header.",
      x = "Got {.val {header}}.",
      i = "Teach {.fn resolve_polity_label} every key column before shipping it."
    ))
  }
  corrections
}
polity_label_item_corrections <- read_label_item_corrections(
  whep_label_item_corrections
)
# `UNROUTED` (whep-polities #692) is a sentinel, not a polity: its rows belong
# to none, and `resolve_polity_label()` leaves them unassigned.
unknown_correction_targets <- setdiff(
  polity_label_item_corrections$polity_code,
  c(polities$polity_code, "UNROUTED")
)
if (length(unknown_correction_targets) > 0L) {
  cli::cli_abort(c(
    "The label-item corrections target polities this package cannot carry.",
    x = "Unknown: {.val {utils::head(unknown_correction_targets, 5)}}.",
    i = "Rebuild from the same whep-polities revision that produced the map."
  ))
}

cli::cli_inform(paste0(
  "Loaded {nrow(polity_label_aliases)} published label aliases over ",
  "{length(unique(polity_label_aliases$source_label))} labels."
))

# The member-container containment edge published by whep-polities
# (data/final/polity_containment.csv, whep-polities#649, closing whep#51).
# Any WHEP admin unit (a province, a prefecture, ...) is already a
# `polity_type == "subnational"` row of `polities`; this edge is the piece
# that was missing -- which member polity sits inside which container
# polity, and for what years. Embedded here for the same reason
# `polity_label_aliases` is: a package function cannot depend on a sibling
# checkout existing.
whep_polity_containment_csv <- Sys.getenv(
  "WHEP_POLITY_CONTAINMENT_CSV",
  unset = path.expand("~/whep-polities/data/final/polity_containment.csv")
)

if (!file.exists(whep_polity_containment_csv)) {
  cli::cli_abort(c(
    "The published polity containment edge set is missing.",
    x = "Looked for {.path {whep_polity_containment_csv}}.",
    i = paste(
      "It is published by whep-polities as",
      "{.path data/final/polity_containment.csv} (#649)."
    ),
    i = paste(
      "If that repository is checked out elsewhere, point",
      "{.envvar WHEP_POLITY_CONTAINMENT_CSV} at the file."
    ),
    i = paste(
      "The committed data/polity_containment.rda already carries the edge",
      "set, so only regeneration is affected, not use."
    )
  ))
}

polity_containment <- readr::read_csv(
  whep_polity_containment_csv,
  show_col_types = FALSE,
  na = excel_na,
  col_types = readr::cols(
    member_code = readr::col_character(),
    container_code = readr::col_character(),
    start_year = readr::col_integer(),
    end_year = readr::col_integer(),
    basis = readr::col_character()
  )
)

# Every edge endpoint must name a polity the upstream database carries.
# Checked against the freshly read `polities`, not against the committed
# data/polities.rda, because the two are regenerated together from this
# script.
unknown_containment_codes <- setdiff(
  c(polity_containment$member_code, polity_containment$container_code),
  polities$polity_code
)
if (length(unknown_containment_codes) > 0L) {
  cli::cli_abort(c(
    "The published containment edge set names polities this package cannot
     carry.",
    x = "Unknown: {.val {utils::head(unknown_containment_codes, 5)}}.",
    i = "Rebuild from the same whep-polities revision that produced the
         edge set."
  ))
}

cli::cli_inform(paste0(
  "Loaded {nrow(polity_containment)} published containment edges over ",
  "{dplyr::n_distinct(polity_containment$container_code)} containers."
))

regions_full_raw <- here::here(
  "inst",
  "extdata",
  "harmonization",
  "regions_full.csv"
) |>
  readr::read_csv(show_col_types = FALSE, na = excel_na) |>
  repair_table_labels()

regional_residual_areas <- tibble::tribble(
  ~legacy_polity_prefix, ~polity_name,          ~code, ~iso3c, ~FAOSTAT_name,         ~name,                 ~cbs,  ~fabio_code, ~region,
  "RAFR",                "Africa Other",        901L,  "RAFR", "Africa Other",        "Africa Other",        FALSE, 901L,        NA_character_,
  "RASI",                "Asia Other",          902L,  "RASI", "Asia Other",          "Asia Other",          FALSE, 902L,        NA_character_,
  "REUR",                "Europe Other",        903L,  "REUR", "Europe Other",        "Europe Other",        FALSE, 903L,        NA_character_,
  "RLAM",                "Latin America Other", 904L,  "RLAM", "Latin America Other", "Latin America Other", FALSE, 904L,        NA_character_,
  "RNAM",                "North America Other", 905L,  "RNAM", "North America Other", "North America Other", FALSE, 905L,        NA_character_,
  "ROCE",                "Oceania Other",       906L,  "ROCE", "Oceania Other",       "Oceania Other",       FALSE, 906L,        "Oceania"
)

regions_for_crosswalk <- dplyr::bind_rows(
  regions_full_raw,
  regional_residual_areas
)

# UPSTREAM PUBLISHES THE AREA-TO-POLITY MAP. WE USED TO RE-DERIVE IT.
#
# `whep-polities` ships `faostat_area_polity_map.csv` as part of its consumer
# contract: 281 rows, 228 distinct FAOSTAT area codes, every row `high`
# confidence, each carrying the year span it applies to and a `match_route`
# recording how it was decided (`iso-equal` 249, `registry` 18, `manual-route` 8,
# `manual-replace` 5, `manual-span` 1). This package referenced it nowhere and
# instead inferred the same mapping from the polity code STRING, deriving a
# prefix with `sub("-.*", "", polity_code)` and joining areas to that.
#
# A prefix answers a different question than a curated map, and the answers
# differ in ways that are all wrong in the same direction -- silently:
#
#   * FAOSTAT area 72 Djibouti resolved to NOTHING. Its live polities are
#     `FRS-1884-1977` and `FRS-1977-2025`, which the map names, but no prefix
#     derived from `DJI` reaches `FRS`. The mapping had been travelling through
#     `DJI-1886-2025`, which upstream marks dead, so filtering dead polities
#     exposed a mapping the prefix could never have reached.
#   * FAOSTAT area 15 resolved to `BLX-1921-1999` because prefix `BLX` reaches
#     both that and `BLX-1850-1999` and the tie-break picked the later start.
#     The map names `BLX-1850-1999` for 1961-1999.
#   * FAOSTAT area 181 could not reach `SRH-1953-1964` for 1961-1963, and area
#     206 "Sudan (former)" could not reach `SUD-1956-2011` at all, because those
#     periods carry a different prefix from the area's ISO3. Both fell back to a
#     nearest-period stand-in of a state that did not exist in those years.
#   * `sub("-.*", "")` collapses `MMR-LWR-1852-1885` to `MMR`, so a unit that sat
#     INSIDE Myanmar joined as though it were a period of Myanmar itself. Five
#     polities carry that four-part shape, three of them typed `subnational`, and
#     all five entered the crosswalk this way.
#
# So the map is the authority now, joined on `area_code` and year. Prefix
# inference survives in two places, both narrowed and both labelled in
# `mapping_source`: for an area the map does not cover at all, which is reported
# below because the fallback firing is the signal that upstream needs a mapping;
# and for a period of a mapped area lying outside every span the map declares,
# which is what keeps pre-FAOSTAT history resolvable.
#
# All upstream-mapped areas (including areas FABIO folds into Rest of World,
# Sudan/South Sudan, and Ethiopia PDR) resolve directly to their real polities
# with `polity_area_code = area_code` (Policies 2 & 4, whep#680). FABIO's
# `fabio_code` column is retained strictly for Boundary-2 export projection
# via `.project_to_fabio_regions()`.
whep_polities_faostat_map <- Sys.getenv(
  "WHEP_POLITIES_FAOSTAT_MAP",
  unset = path.expand("~/whep-polities/data/final/faostat_area_polity_map.csv")
)
if (!file.exists(whep_polities_faostat_map)) {
  cli::cli_abort(c(
    "Upstream FAOSTAT area map not found at
     {.path {whep_polities_faostat_map}}.",
    "i" = "Point {.envvar WHEP_POLITIES_FAOSTAT_MAP} at the published
           {.file data/final/faostat_area_polity_map.csv}.",
    "x" = "This aborts rather than falling back to prefix matching, because a
           silent fallback is the defect being removed."
  ))
}

# THE MAP'S YEAR SPANS ARE INCLUSIVE ON BOTH ENDS, and that is checked against
# the file rather than assumed: polity codes use an EXCLUSIVE `end_year`, so
# reading one as the other loses a year at every transition. Two independent
# reads of the same file agree. Five rows have `year_start == year_end` (areas 4,
# 29, 184 and 226 for 1961, area 248 for 1991) and each carries observed data, so
# an exclusive end would make them empty. And all 53 consecutive-span transitions
# satisfy `year_start == previous year_end + 1`, which an exclusive reading would
# turn into a one-year hole every time. Two used to break it -- areas 205 and 240
# repeated the boundary year because their `registry` rows copied the polity's own
# inclusive start and end -- and upstream fixed both in whep-polities PR 204, which
# corrected 16 `registry` spans in all (13 of them a `year_end` of 2025 pulled back
# to the last year FAOSTAT reports). Every one of the 15 areas they cover is
# Rest-of-World folded, so none of it reaches the join below and no crosswalk row
# changed.
faostat_area_map <- readr::read_csv(
  whep_polities_faostat_map,
  show_col_types = FALSE
) |>
  dplyr::transmute(
    area_code = as.integer(.data$area_code),
    map_year_start = as.integer(.data$year_start),
    map_year_end = as.integer(.data$year_end),
    polity_code = as.character(.data$polity_code),
    map_match_route = as.character(.data$match_route)
  )

backwards_spans <- faostat_area_map |>
  dplyr::filter(.data$map_year_end < .data$map_year_start)
if (nrow(backwards_spans) > 0L) {
  cli::cli_abort(c(
    "The upstream FAOSTAT map carries spans that end before they start.",
    "x" = "Offending area codes: {.val {backwards_spans$area_code}}.",
    "i" = "The spans are read as inclusive on both ends."
  ))
}

# NO AREA MAY SILENTLY LOSE ITS MAPPING -- that is exactly how Djibouti went
# missing. A map row naming a polity this package cannot resolve is a contract
# break, so it stops the build instead of quietly dropping the row.
unresolvable_map_codes <- setdiff(
  faostat_area_map$polity_code,
  live_polity_attrs$polity_code
)
if (length(unresolvable_map_codes) > 0L) {
  cli::cli_abort(c(
    "The upstream FAOSTAT map names polity codes that are not live polities.",
    "x" = "Unresolvable: {.val {unresolvable_map_codes}}.",
    "i" = "Either the polities snapshot predates the map, or upstream retired a
           polity the map still points at."
  ))
}

# Only dissolved-state aggregates whose FAOSTAT reporting does NOT overlap their
# successor states in time belong here (Czechoslovakia -> Czechia/Slovakia in
# 1993, USSR -> successors in 1992, Yugoslav SFR -> successors in 1992): the
# aggregate is the sole China-style overlap, so mapping it is lossless. All three
# are now covered by the upstream map, which decided them by `manual-replace`,
# so these prefixes only matter if upstream ever drops one.
#
# FAOSTAT area 351 "China" is deliberately NOT mapped: it is an aggregate of
# 41 (mainland) + 96 (Hong Kong) + 128 (Macao) + 214 (Taiwan) reported ALONGSIDE
# those components for every year (1961-2024, full overlap). Those components
# already map to their own polities (CHN/HKG/MAC/TWN), so mapping 351 to CHN as
# well double-counted China across every FAOSTAT domain. Left unmapped, 351 is
# dropped as a statistical aggregate (its iso3c and polity_code are NA).
manual_area_prefixes <- tibble::tribble(
  ~area_code, ~manual_polity_prefix, ~manual_note,
  51L, "F51", "FAOSTAT Czechoslovakia reporting area maps to WHEP Czechoslovakia polities.",
  228L, "F228", "FAOSTAT USSR reporting area maps to WHEP Russian Empire/USSR polities.",
  248L, "F248", "FAOSTAT Yugoslav SFR reporting area maps to WHEP Yugoslavia polities."
)

reporting_areas <- regions_for_crosswalk |>
  dplyr::transmute(
    area_code = as.integer(.data$code),
    area_name = dplyr::coalesce(
      .data$FAOSTAT_name,
      .data$name,
      .data$polity_name
    ),
    area_iso3c = .data$iso3c,
    # NOT a polity code and NOT a polity name. This is the vendored ISO3-LIKE
    # STEM from regions_full.csv (`legacy_polity_prefix` since #687) and the
    # legacy label that ships beside it, used a few lines below only as a
    # candidate PREFIX for polity inference. Every real answer this script
    # emits is `polity_code`/`polity_name`, resolved from the upstream map.
    # Until whep#711 the pair was published as `reporting_polity_code` and
    # `reporting_polity_name` -- the package's own names for a real periodized
    # polity -- so the crosswalk answered the identity question with a stem.
    legacy_polity_prefix = .data$legacy_polity_prefix,
    legacy_polity_name = .data$polity_name,
    cbs = .data$cbs,
    fabio_code = as.integer(.data$fabio_code),
    region = .data$region
  ) |>
  dplyr::left_join(manual_area_prefixes, by = "area_code") |>
  dplyr::mutate(
    area_iso3c_prefix = dplyr::if_else(
      .data$area_iso3c %in% known_polity_prefixes,
      .data$area_iso3c,
      NA_character_
    ),
    reporting_prefix = dplyr::if_else(
      is.na(.data$area_code) &
        .data$legacy_polity_prefix %in% known_polity_prefixes,
      .data$legacy_polity_prefix,
      NA_character_
    ),
    mapping_prefix = dplyr::coalesce(
      .data$manual_polity_prefix,
      .data$area_iso3c_prefix,
      .data$reporting_prefix,
      # Keep these last so unmatched reporting buckets remain visible.
      .data$area_iso3c,
      .data$legacy_polity_prefix
    ),
    area_in_map = .data$area_code %in% faostat_area_map$area_code
  )

# THE PREFIX MAY ONLY REACH A CANONICAL `PREFIX-start-end` CODE. This is the
# subnational leak, fixed at its root rather than by listing the offenders:
# `sub("-.*", "")` on `MMR-LWR-1852-1885` yields `MMR`, which is not that
# polity's family -- it is the family of the entity the unit sat inside. Five
# polities carry the four-part shape (`AZE-SSR-1920-1991`, `IDN-BLB-1949-1951`,
# `IDN-JVM-1949-1951`, `IDN-OTH-1949-1951`, `MMR-LWR-1852-1885`), three of them
# typed `subnational`, and all five entered the crosswalk this way. A prefix
# carries no information about them, so inference must not reach them; only an
# explicit upstream map row may.
canonical_polity_attrs <- live_polity_attrs |>
  dplyr::filter(grepl("^[^-]+-[0-9]{4}-[0-9]{4}$", .data$polity_code))
dropped_noncanonical <- nrow(live_polity_attrs) -
  nrow(canonical_polity_attrs)
if (dropped_noncanonical > 0L) {
  cli::cli_inform(
    "Excluded {dropped_noncanonical} polities whose code is not
     {.code PREFIX-start-end} from prefix inference; the upstream map is the only
     route to them."
  )
}

mapped_areas <- reporting_areas |>
  dplyr::filter(.data$area_in_map) |>
  dplyr::inner_join(
    faostat_area_map,
    by = "area_code",
    relationship = "many-to-many"
  ) |>
  dplyr::left_join(
    live_polity_attrs |> dplyr::select(!"polity_prefix"),
    by = "polity_code"
  ) |>
  dplyr::mutate(mapping_source = "upstream_map")

# The prefix branch for everything the map does not decide: the six regional
# "Other" buckets, Rest of World (999), areas with a live ISO3 polity outside
# the FAOSTAT map (43 CCK, 260 SJM), unmapped placeholders (351 China,
# uninhabited islands/adjustments), and non-reporting territories.
prefix_areas <- reporting_areas |>
  dplyr::filter(!.data$area_in_map) |>
  dplyr::left_join(
    canonical_polity_attrs,
    by = c("mapping_prefix" = "polity_prefix"),
    relationship = "many-to-many"
  ) |>
  dplyr::mutate(mapping_source = "prefix_fallback")

# PERIODS OUTSIDE THE MAP'S REACH STAY REACHABLE. The map spans the years FAOSTAT
# actually reports, which begin in 1961, so taking it as the ONLY route would
# delete every pre-1961 period from the crosswalk -- and those are load-bearing:
# `.resolve_hist_trade_polities()` resolves genuine historical trade sources with
# the back-cast floor switched OFF precisely because they are reported under
# their own year's borders. Dropping them would not drop the rows, it would
# re-attribute an 1890 Austria figure to `AUT-1919-2025` as an out-of-span
# stand-in. So a prefix-derived period of a mapped area is kept when it overlaps
# NO span the map declares for that area, and dropped when it does -- which is
# what kept `BLX-1921-1999` (1921-1999, overlapping the map's 1961-1999 span for
# area 15) out while keeping `AFG-1800-1893` in. Since the #530 re-sync upstream
# has retired `BLX-1921-1999` outright, so that particular row is now excluded one
# step earlier by the dead-polity filter; the rule still governs every live period
# of a mapped area, which is where it earns its place.
#
# The comparison is deliberately mixed-convention: `polity_end_year` is EXCLUSIVE
# so a period covers `start:(end - 1)`, while the map's `map_year_end` is
# INCLUSIVE. Treating them alike would drop a period that merely abuts a span.
#
# AND NOT FOR A STATISTICAL COMPOSITE. Where every polity the map names for an
# area is typed `aggregate`, the area is a composite reporting unit rather than a
# territory -- FAOSTAT area 15 Belgium-Luxembourg and area 151 Netherlands
# Antilles are the two -- and the constituent history that shares its prefix is
# not the same territory. Inferring a period outside its mapped span would let a
# 2023 area-151 figure land on `ANT-1816-1960`, a colonial entity that ended 63
# years earlier. `.add_polity_columns_dt()` already refuses to extend aggregate
# reporting areas; this keeps the crosswalk from handing it a way around that.
composite_areas <- faostat_area_map |>
  dplyr::left_join(
    live_polity_attrs |> dplyr::select("polity_code", "polity_type"),
    by = "polity_code"
  ) |>
  dplyr::summarise(
    all_aggregate = all(.data$polity_type == "aggregate"),
    .by = "area_code"
  ) |>
  dplyr::filter(.data$all_aggregate) |>
  dplyr::pull(.data$area_code)

prefix_candidates <- reporting_areas |>
  dplyr::filter(
    .data$area_in_map,
    !.data$area_code %in% composite_areas
  ) |>
  dplyr::left_join(
    canonical_polity_attrs,
    by = c("mapping_prefix" = "polity_prefix"),
    relationship = "many-to-many"
  ) |>
  dplyr::filter(!is.na(.data$polity_code))

# Subsumes the codes the map itself names for the area: a mapped period always
# overlaps its own span, every map span having been checked to lie inside its
# polity's validity.
shadowed_by_map <- prefix_candidates |>
  dplyr::distinct(
    .data$area_code,
    .data$polity_code,
    .data$polity_start_year,
    .data$polity_end_year
  ) |>
  dplyr::inner_join(
    faostat_area_map |>
      dplyr::select("area_code", "map_year_start", "map_year_end"),
    by = "area_code",
    relationship = "many-to-many"
  ) |>
  dplyr::filter(
    .data$polity_start_year <= .data$map_year_end,
    .data$polity_end_year - 1L >= .data$map_year_start
  ) |>
  dplyr::distinct(.data$area_code, .data$polity_code)

# AND A POLITY THE MAP AWARDED TO ANOTHER AREA IS NOT AVAILABLE.
# `shadowed_by_map` joins `by = "area_code"`, so it only tests whether a
# candidate overlaps a span of its own area. Because buckets 206, 238 and 999
# are permanently unfolded (Policy 2, whep#680), every reporting area answers
# strictly for its own polities: area 62 owns `ETH-1952-1993` (1961-1992) and
# area 238 owns `ETH-1993-2025` (1993-2024), so neither steals the other's
# mapped period. Pre-map historical periods (`ETH-1800-1889`..`ETH-1941-1952`)
# are owned by no map row and stay reachable via `prefix_outside_map`.
map_owners <- faostat_area_map |>
  dplyr::distinct(.data$polity_code, owner_area = .data$area_code)

owned_elsewhere <- prefix_candidates |>
  dplyr::distinct(.data$area_code, .data$polity_code) |>
  dplyr::inner_join(
    map_owners,
    by = "polity_code",
    relationship = "many-to-many"
  ) |>
  dplyr::filter(.data$area_code != .data$owner_area) |>
  dplyr::distinct(.data$area_code, .data$polity_code)

outside_map_areas <- prefix_candidates |>
  dplyr::anti_join(shadowed_by_map, by = c("area_code", "polity_code")) |>
  dplyr::anti_join(owned_elsewhere, by = c("area_code", "polity_code")) |>
  dplyr::mutate(mapping_source = "prefix_outside_map")

polity_area_crosswalk <- dplyr::bind_rows(
  mapped_areas,
  prefix_areas,
  outside_map_areas
) |>
  dplyr::mutate(
    # Permanently unfolded: every reporting area keeps its own code
    # (Policy 2, whep#680). `fabio_code` is preserved solely for Boundary-2
    # FABIO projection in `.project_to_fabio_regions()`.
    polity_area_code = .data$area_code,
    # A curatorial decision stays labelled as one whether upstream made it (a
    # `manual-*` route in the published map) or this package did.
    decided_by_hand = !is.na(.data$manual_polity_prefix) |
      (!is.na(.data$map_match_route) &
        startsWith(.data$map_match_route, "manual")),
    mapping_status = dplyr::case_when(
      is.na(.data$area_code) ~ "not_a_reporting_area",
      .data$decided_by_hand & !is.na(.data$polity_code) ~ "manual",
      !is.na(.data$polity_code) ~ "matched",
      TRUE ~ "unmapped"
    ),
    mapping_note = dplyr::case_when(
      !is.na(.data$manual_note) ~ .data$manual_note,
      .data$mapping_status == "not_a_reporting_area" ~
        "No FAOSTAT/FABIO reporting area exists for this territory, so nothing can be joined to this row; it records which polity the territory belongs to.",
      .data$mapping_status == "unmapped" ~
        "No real WHEP polity is available yet; treat this as a statistical reporting area without a polygon.",
      .data$mapping_status == "manual" ~ paste0(
        "Upstream FAOSTAT area map decided this period by hand, route ",
        .data$map_match_route,
        "."
      ),
      TRUE ~ NA_character_
    )
  ) |>
  dplyr::select(
    area_code,
    area_name,
    area_iso3c,
    legacy_polity_prefix,
    legacy_polity_name,
    cbs,
    fabio_code,
    region,
    polity_area_code,
    polity_code,
    polity_name,
    polity_start_year,
    polity_end_year,
    polity_type,
    iso3_code,
    cow_code,
    continent,
    wiki_status,
    polygon_status,
    has_geometry,
    mapping_source,
    map_year_start,
    map_year_end,
    map_match_route,
    mapping_status,
    mapping_note
  ) |>
  dplyr::arrange(.data$area_code, .data$polity_start_year, .data$polity_code)

# Every reporting area must stay unfolded (`polity_area_code == area_code`).
folded_rows <- polity_area_crosswalk |>
  dplyr::filter(
    !is.na(.data$area_code),
    .data$area_code != .data$polity_area_code
  )
if (nrow(folded_rows) > 0L) {
  cli::cli_abort(
    "{nrow(folded_rows)} crosswalk row{?s} fold {.field area_code} into a
     different {.field polity_area_code}."
  )
}

# THE FALLBACK FIRING IS A FINDING, NOT A DETAIL. Every area named here is one
# upstream has not mapped, so it is resolved by inference; the list should only
# ever shrink, and test_polity_faostat_map.R pins it so it cannot grow unnoticed.
fallback_areas <- polity_area_crosswalk |>
  dplyr::filter(
    .data$mapping_source == "prefix_fallback",
    !is.na(.data$area_code)
  ) |>
  dplyr::distinct(.data$area_code) |>
  dplyr::pull(.data$area_code) |>
  sort()
if (length(fallback_areas) > 0L) {
  cli::cli_inform(c(
    "!" = "{length(fallback_areas)} reporting area codes are absent from the
           upstream FAOSTAT map and fell back to prefix matching.",
    "i" = "Areas: {.val {fallback_areas}}."
  ))
}

# EVERY MAP ROW MUST REACH THE CROSSWALK ONCE. Asserted here as well as in the
# tests, because this is the one place that holds the map and the crosswalk at
# the same time.
consumed_map_rows <- polity_area_crosswalk |>
  dplyr::filter(.data$mapping_source == "upstream_map") |>
  nrow()
if (consumed_map_rows != nrow(faostat_area_map)) {
  cli::cli_abort(c(
    "The crosswalk consumes {consumed_map_rows} of the upstream map's
     {nrow(faostat_area_map)} rows.",
    "x" = "A map row reaching no crosswalk row is an upstream statement this
           package silently discards, which is #717.",
    "i" = "Every map row must land in {.val upstream_map}, exactly once."
  ))
}

source_counts <- table(polity_area_crosswalk$mapping_source)
# `mapping_status` alone does not say how confident a row is -- `matched` covers
# a curated upstream hit and a prefix guess alike -- so the build reports the
# PAIR. It is `mapping_status` x `mapping_source` that identifies the branch,
# and printing it here is what makes a drift in either one visible at build time.
status_source <- polity_area_crosswalk |>
  dplyr::count(.data$mapping_status, .data$mapping_source) |>
  dplyr::mutate(
    cell = paste0(.data$mapping_status, "/", .data$mapping_source, " ", .data$n)
  )
cli::cli_inform(c(
  "Built {nrow(polity_area_crosswalk)} crosswalk rows from
   {nrow(faostat_area_map)} upstream map rows covering
   {dplyr::n_distinct(faostat_area_map$area_code)} areas.",
  "i" = "Rows by mapping source:
         {paste0(names(source_counts), ' ', as.integer(source_counts),
         collapse = ', ')}.",
  "i" = "Rows by status/source: {paste0(status_source$cell, collapse = ', ')}."
))

whep_polity_renames_csv <- Sys.getenv(
  "WHEP_POLITIES_RENAMES_CSV",
  unset = path.expand("~/whep-polities/data/final/polity_code_renames.csv")
)
if (!file.exists(whep_polity_renames_csv)) {
  cli::cli_abort(c(
    "The published polity code renames table is missing.",
    x = "Looked for {.path {whep_polity_renames_csv}}.",
    i = "Point {.envvar WHEP_POLITIES_RENAMES_CSV} at {.path polity_code_renames.csv}."
  ))
}
polity_code_renames <- readr::read_csv(
  whep_polity_renames_csv,
  show_col_types = FALSE,
  na = excel_na,
  col_types = readr::cols(
    old_code = readr::col_character(),
    new_code = readr::col_character(),
    renamed_on = readr::col_character(),
    change_ref = readr::col_character(),
    rule_applied = readr::col_character(),
    iso3166_2 = readr::col_character(),
    reason = readr::col_character()
  )
)
cli::cli_inform(
  "Loaded {nrow(polity_code_renames)} published polity code rename{?s}."
)

# ISO3-to-polity historical successor map published by whep-polities
# (data/final/iso3_successor_map.csv). Maps modern ISO3 codes and historical
# years onto the predecessor polity covering that territory in that year.
whep_iso3_successor_csv <- Sys.getenv(
  "WHEP_POLITIES_ISO3_SUCCESSOR_MAP",
  unset = path.expand("~/whep-polities/data/final/iso3_successor_map.csv")
)
if (!file.exists(whep_iso3_successor_csv)) {
  cli::cli_abort(c(
    "The published ISO3 successor map is missing.",
    x = "Looked for {.path {whep_iso3_successor_csv}}.",
    i = paste(
      "Point {.envvar WHEP_POLITIES_ISO3_SUCCESSOR_MAP} at",
      "{.path iso3_successor_map.csv}."
    )
  ))
}
iso3_successor_map <- readr::read_csv(
  whep_iso3_successor_csv,
  show_col_types = FALSE,
  na = excel_na,
  col_types = readr::cols(
    modern_iso3 = readr::col_character(),
    year = readr::col_integer(),
    polity_code = readr::col_character(),
    polity_iso3 = readr::col_character(),
    polity_name = readr::col_character(),
    hop_depth = readr::col_integer()
  )
)
unknown_successor_targets <- setdiff(
  iso3_successor_map$polity_code,
  polities$polity_code
)
if (length(unknown_successor_targets) > 0L) {
  cli::cli_abort(c(
    "The published ISO3 successor map targets polities this package cannot
     carry.",
    x = "Unknown: {.val {utils::head(unknown_successor_targets, 5)}}.",
    i = "Rebuild from the same whep-polities revision that produced the map."
  ))
}
cli::cli_inform(paste0(
  "Loaded {nrow(iso3_successor_map)} published ISO3 successor map rows over ",
  "{dplyr::n_distinct(iso3_successor_map$modern_iso3)} modern ISO3 codes."
))

# Polity-keyed regional and supranational groupings (whep#1674).
# Exactly one row per live polity in `polities`, in the same row order, so
# regional groupings live on `polity_code` rather than FAOSTAT `area_code` or
# `iso3c`.
clean_region_chr <- function(x) {
  x <- as.character(x)
  x[x %in% c("", "NA", "N/A", "#N/A", "#DIV/0!", "#REF!")] <- NA_character_
  x
}

unique_region_val <- function(x) {
  vals <- unique(stats::na.omit(x))
  if (length(vals) == 1L) vals else x[NA_integer_]
}

current_polity_by_area <- polity_area_crosswalk |>
  dplyr::filter(
    !is.na(.data$area_code),
    !is.na(.data$polity_code)
  ) |>
  dplyr::mutate(
    current_or_latest = !is.na(.data$polity_end_year) &
      .data$polity_end_year >= 2025L
  ) |>
  dplyr::arrange(
    .data$area_code,
    dplyr::desc(.data$current_or_latest),
    dplyr::desc(.data$polity_end_year),
    dplyr::desc(.data$polity_start_year)
  ) |>
  dplyr::distinct(.data$area_code, .keep_all = TRUE) |>
  dplyr::transmute(
    code = as.integer(.data$area_code),
    reporting_polity_code = .data$polity_code
  )

rf_region_cols <- c(
  "region",
  "region_krausmann",
  "region_hanpp",
  "region_un_sub",
  "adb_region",
  "eu27"
)

rf_for_polities <- regions_full_raw |>
  dplyr::select(-dplyr::any_of("reporting_polity_code")) |>
  dplyr::mutate(code = as.integer(.data$code)) |>
  dplyr::left_join(current_polity_by_area, by = "code") |>
  dplyr::transmute(
    code = .data$code,
    iso3c = clean_region_chr(.data$iso3c),
    reporting_polity_code = clean_region_chr(.data$reporting_polity_code),
    region = clean_region_chr(.data$region),
    region_krausmann = clean_region_chr(.data$region_krausmann),
    region_hanpp = clean_region_chr(.data$region_HANPP),
    region_un_sub = clean_region_chr(.data$region_UN_sub),
    adb_region = clean_region_chr(.data$ADB_Region),
    eu27 = as.logical(.data$EU27)
  )

rf_direct <- rf_for_polities |>
  dplyr::filter(
    !is.na(.data$reporting_polity_code),
    .data$reporting_polity_code != "ROW-1850-2025" | .data$code == 999L
  ) |>
  dplyr::select(
    polity_code = "reporting_polity_code",
    dplyr::all_of(rf_region_cols)
  )

rf_via_xwalk <- polity_area_crosswalk |>
  dplyr::filter(
    !is.na(.data$polity_code),
    !is.na(.data$area_code),
    .data$polity_code != "ROW-1850-2025"
  ) |>
  dplyr::distinct(.data$polity_code, code = as.integer(.data$area_code)) |>
  dplyr::inner_join(
    rf_for_polities |> dplyr::select("code", dplyr::all_of(rf_region_cols)),
    by = "code"
  ) |>
  dplyr::summarise(
    dplyr::across(dplyr::all_of(rf_region_cols), unique_region_val),
    .by = "polity_code"
  )

rf_via_iso <- rf_for_polities |>
  dplyr::filter(!is.na(.data$iso3c)) |>
  dplyr::summarise(
    dplyr::across(dplyr::all_of(rf_region_cols), unique_region_val),
    .by = "iso3c"
  )

polity_base <- polities |>
  sf::st_drop_geometry() |>
  tibble::as_tibble() |>
  dplyr::transmute(
    polity_code = clean_region_chr(.data$polity_code),
    polity_name = clean_region_chr(.data$polity_name),
    iso3c = clean_region_chr(.data$iso3c),
    continent = clean_region_chr(.data$continent)
  )

rf_join_a <- dplyr::left_join(polity_base, rf_direct, by = "polity_code")
rf_join_b <- dplyr::left_join(polity_base, rf_via_xwalk, by = "polity_code")
rf_join_c <- dplyr::left_join(polity_base, rf_via_iso, by = "iso3c")
has_direct_rf <- polity_base$polity_code %in% rf_direct$polity_code
has_xwalk_rf <- !has_direct_rf &
  (polity_base$polity_code %in% rf_via_xwalk$polity_code)

polity_regions <- polity_base
for (col in rf_region_cols) {
  polity_regions[[col]] <- dplyr::case_when(
    has_direct_rf ~ rf_join_a[[col]],
    has_xwalk_rf ~ rf_join_b[[col]],
    TRUE ~ rf_join_c[[col]]
  )
}

# FAO 2011 food-loss region (inst/extdata/coefs/food_loss_regions.csv).
flr_raw <- here::here("inst", "extdata", "coefs", "food_loss_regions.csv") |>
  readr::read_csv(show_col_types = FALSE, na = excel_na)

flr_by_area <- polity_area_crosswalk |>
  dplyr::filter(
    !is.na(.data$polity_code),
    !is.na(.data$area_code),
    .data$polity_code != "ROW-1850-2025"
  ) |>
  dplyr::distinct(.data$polity_code, area_code = as.integer(.data$area_code)) |>
  dplyr::inner_join(
    flr_raw |>
      dplyr::filter(!is.na(.data$area_code)) |>
      dplyr::transmute(
        area_code = as.integer(.data$area_code),
        food_loss_region = clean_region_chr(.data$region)
      ),
    by = "area_code"
  ) |>
  dplyr::summarise(
    food_loss_region = unique_region_val(.data$food_loss_region),
    .by = "polity_code"
  )

flr_by_xwalk_iso <- polity_area_crosswalk |>
  dplyr::filter(
    !is.na(.data$polity_code),
    !is.na(.data$area_iso3c),
    .data$polity_code != "ROW-1850-2025"
  ) |>
  dplyr::distinct(
    .data$polity_code,
    iso3c = clean_region_chr(.data$area_iso3c)
  ) |>
  dplyr::inner_join(
    flr_raw |>
      dplyr::filter(!is.na(.data$iso3c)) |>
      dplyr::transmute(
        iso3c = clean_region_chr(.data$iso3c),
        food_loss_region = clean_region_chr(.data$region)
      ),
    by = "iso3c"
  ) |>
  dplyr::summarise(
    food_loss_region = unique_region_val(.data$food_loss_region),
    .by = "polity_code"
  )

flr_by_iso <- flr_raw |>
  dplyr::filter(!is.na(.data$iso3c)) |>
  dplyr::transmute(
    iso3c = clean_region_chr(.data$iso3c),
    food_loss_region = clean_region_chr(.data$region)
  ) |>
  dplyr::summarise(
    food_loss_region = unique_region_val(.data$food_loss_region),
    .by = "iso3c"
  )

polity_regions$food_loss_region <- dplyr::coalesce(
  dplyr::left_join(
    polity_base,
    flr_by_area,
    by = "polity_code"
  )$food_loss_region,
  dplyr::left_join(
    polity_base,
    flr_by_xwalk_iso,
    by = "polity_code"
  )$food_loss_region,
  dplyr::left_join(polity_base, flr_by_iso, by = "iso3c")$food_loss_region
)

# GLEAM geographic region (data/livestock_coefs.rda: gleam_geographic_hierarchy).
lc_env <- new.env(parent = emptyenv())
load(here::here("data", "livestock_coefs.rda"), envir = lc_env)
gleam_geo <- lc_env$gleam_geographic_hierarchy

gleam_by_polity <- gleam_geo |>
  dplyr::filter(!is.na(.data$reporting_polity_code)) |>
  dplyr::transmute(
    polity_code = clean_region_chr(.data$reporting_polity_code),
    gleam_region = clean_region_chr(.data$gleam_region)
  ) |>
  dplyr::summarise(
    gleam_region = unique_region_val(.data$gleam_region),
    .by = "polity_code"
  )

gleam_by_xwalk_iso <- polity_area_crosswalk |>
  dplyr::filter(
    !is.na(.data$polity_code),
    !is.na(.data$area_iso3c),
    .data$polity_code != "ROW-1850-2025"
  ) |>
  dplyr::distinct(
    .data$polity_code,
    iso3 = clean_region_chr(.data$area_iso3c)
  ) |>
  dplyr::inner_join(
    gleam_geo |>
      dplyr::transmute(
        iso3 = clean_region_chr(.data$iso3),
        gleam_region = clean_region_chr(.data$gleam_region)
      ),
    by = "iso3"
  ) |>
  dplyr::summarise(
    gleam_region = unique_region_val(.data$gleam_region),
    .by = "polity_code"
  )

gleam_by_iso <- gleam_geo |>
  dplyr::filter(!is.na(.data$iso3)) |>
  dplyr::transmute(
    iso3c = clean_region_chr(.data$iso3),
    gleam_region = clean_region_chr(.data$gleam_region)
  ) |>
  dplyr::summarise(
    gleam_region = unique_region_val(.data$gleam_region),
    .by = "iso3c"
  )

polity_regions$gleam_region <- dplyr::coalesce(
  dplyr::left_join(
    polity_base,
    gleam_by_polity,
    by = "polity_code"
  )$gleam_region,
  dplyr::left_join(
    polity_base,
    gleam_by_xwalk_iso,
    by = "polity_code"
  )$gleam_region,
  dplyr::left_join(polity_base, gleam_by_iso, by = "iso3c")$gleam_region
)

# EMEP MSC-W core European countries (same 39-ISO3 list as
# `.emep_core_iso3()` in R/n_deposition_emep.R; pinned in test_polity_regions.R).
emep_core_iso3 <- c(
  "ALB",
  "AUT",
  "BEL",
  "BGR",
  "BIH",
  "BLR",
  "CHE",
  "CYP",
  "CZE",
  "DEU",
  "DNK",
  "ESP",
  "EST",
  "FIN",
  "FRA",
  "GBR",
  "GRC",
  "HRV",
  "HUN",
  "IRL",
  "ISL",
  "ITA",
  "LTU",
  "LUX",
  "LVA",
  "MDA",
  "MKD",
  "MLT",
  "MNE",
  "NLD",
  "NOR",
  "POL",
  "PRT",
  "ROU",
  "SRB",
  "SVK",
  "SVN",
  "SWE",
  "UKR"
)
xwalk_emep_polities <- polity_area_crosswalk |>
  dplyr::filter(
    !is.na(.data$polity_code),
    .data$polity_code != "ROW-1850-2025",
    .data$area_iso3c %in% emep_core_iso3
  ) |>
  dplyr::pull(.data$polity_code) |>
  unique()
polity_regions$emep_core <- (!is.na(polity_regions$iso3c) &
  polity_regions$iso3c %in% emep_core_iso3) |
  (polity_regions$polity_code %in% xwalk_emep_polities)

if (
  !identical(polity_regions$polity_code, polities$polity_code) ||
    anyNA(polity_regions$polity_code) ||
    anyDuplicated(polity_regions$polity_code) > 0L
) {
  cli::cli_abort(
    "{.code polity_regions} must have an exact 1:1 non-NA key with
     {.code polities$polity_code}."
  )
}
cli::cli_inform(paste0(
  "Built polity_regions ({nrow(polity_regions)} rows): ",
  "{sum(!is.na(polity_regions$region))} region, ",
  "{sum(!is.na(polity_regions$food_loss_region))} food_loss_region, ",
  "{sum(!is.na(polity_regions$gleam_region))} gleam_region, ",
  "{sum(polity_regions$emep_core)} emep_core."
))

if (file.exists(whep_polities_manifest)) {
  full_manifest <- jsonlite::read_json(whep_polities_manifest)
  if (!is.null(full_manifest$identity_sha256)) {
    attr(polities, "upstream_identity_sha256") <- full_manifest$identity_sha256
  }
  if (!is.null(full_manifest$faostat_unmapped_areas)) {
    unmapped <- full_manifest$faostat_unmapped_areas
    attr(polities, "faostat_unmapped_areas") <- list(
      group_code_min = as.integer(unmapped$group_code_min),
      deliberate_area_codes = as.integer(
        unlist(unmapped$deliberate_area_codes)
      ),
      subthreshold_group_codes = as.integer(
        unlist(unmapped$subthreshold_group_codes)
      )
    )
  }
}
usethis::use_data(polities, overwrite = TRUE, compress = "xz")
usethis::use_data(polity_area_crosswalk, overwrite = TRUE)
usethis::use_data(polity_label_aliases, overwrite = TRUE)
usethis::use_data(polity_containment, overwrite = TRUE)
usethis::use_data(polity_label_item_corrections, overwrite = TRUE)
usethis::use_data(polity_code_renames, overwrite = TRUE)
usethis::use_data(iso3_successor_map, overwrite = TRUE, compress = "xz")
usethis::use_data(polity_regions, overwrite = TRUE, compress = "xz")
