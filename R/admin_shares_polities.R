# NSE globals for admin_shares_polities.R (#1000): the two symbols this
# file adds are alias_source and n_unresolved. ("source",
# "source_native_unit_id" and "level_polity_code" are already declared in
# R/utils.R.)
#
# Resolution at load (#1000, T34).
#
# The admin-statistics readers emit SOURCE-NATIVE identifiers -- a state
# FIPS code, a NUTS code plus its nomenclature version, an IBGE UF code,
# the in-house compilation's own unit id -- and never a WHEP polity code.
# This file is the single place where those identifiers become polity
# codes, and it does so at load time rather than at pin-build time. That
# is what keeps the `admin-shares` pin from ageing against a polities
# snapshot (the plan's whep#905 trap): the pin stores what the source
# said, so a whep-polities re-sync changes the answer on the next read
# instead of leaving a frozen code inside the artifact.
#
# TWO RULES, BOTH LOAD-BEARING:
#
# - Resolution goes through `resolve_polity_label()` on the identifier,
#   under a source slug naming the CODE SYSTEM the identifier belongs to.
#   Never on `source_native_unit_name`, which stays diagnostic: names are
#   what the alias map exists to decide about, and matching them here
#   would be a second authority for the same question
#   (`R/polities.R:1820-1823`). `.add_reporter_polity()`
#   (`R/sources.R:44`) is the precedent -- it asks upstream for
#   source-scoped alias rows rather than name-matching locally.
# - A code system's identifiers mean nothing outside it. "21" is a NUTS
#   code, an IBGE UF and a NASS FIPS code at once, so the slug carries the
#   code system, and for the NUTS systems the nomenclature version too:
#   FR21 is Champagne-Ardenne under NUTS 2013 and, in the tables that
#   recode it, nothing at all under NUTS 2016. A row whose version is
#   missing gets no slug and stays unresolved, rather than borrowing
#   another vintage's meaning.
#
# `aliases` exists because the alias rows these slugs need have not been
# published yet: the shipped `polity_label_aliases` carries 1,007 rows
# over 15 source slugs (checked 2026-09-03), none of them a code system
# named here. Injecting a table lets the fixture tests exercise the exact
# routing the published rows will take. The injected route mirrors
# `resolve_polity_label()`'s ALIAS route only -- no name route, no ISO3
# route -- so a fixture cannot resolve through a path the production call
# would not use.

#' Resolve source-native admin identifiers to polity codes
#'
#' @description
#' Attach `level_polity_code` to administrative-statistics rows by
#' resolving each row's **source-native identifier** -- not its name --
#' through [resolve_polity_label()], under a source slug naming the code
#' system the identifier belongs to and, for NUTS geographies, its
#' nomenclature version. Rows that resolve to nothing keep `NA` and are
#' counted in the returned diagnostics table rather than being dropped.
#'
#' This is the load-time step the admin-shares design puts between the
#' readers, which emit source-native keys only, and every consumer that
#' needs a polity. Resolving here rather than at pin-build time is why the
#' `admin-shares` pin does not need a staleness warning; see below.
#'
#' @section Alias source slugs:
#' `code_system` names the identifier's code system; the slug passed to
#' [resolve_polity_label()] is built per row from it:
#'
#' - `"usda-nass-fips"`: the state FIPS code
#'   [read_admin_stats_nass()] emits. Slug as given.
#' - `"eurostat-nuts"`: the NUTS code [read_admin_stats_eurostat()]
#'   emits. Slug `"eurostat-nuts<nuts_version>"`, e.g.
#'   `"eurostat-nuts2016"`.
#' - `"jrc-nuts"`: the NUTS code of the JRC subnational release
#'   (`inst/extdata/jrc_subnational_source_manifest.csv`), coded on NUTS
#'   2016. Slug `"jrc-nuts<nuts_version>"`.
#' - `"ibge-uf"`: the UF code [read_admin_stats_sidra()] emits. Slug as
#'   given.
#' - `"whep-lab-<family>"`: the compilation's own `admin_unit_id`, as
#'   [read_admin_family()] emits it. Slug as given.
#'
#' The five `"whep-lab-"` slugs are the five tier-2/3 families
#' [read_admin_family()] reads, with the `"admin-stats-"` prefix replaced:
#' `"whep-lab-japan"`, `"whep-lab-spain-provinces"`,
#' `"whep-lab-australia"`, `"whep-lab-france-livestock"` and
#' `"whep-lab-latam"`. Their identifiers are the compilation's own
#' (`"JPN-AICHI"`, `"ESP-ES111"`, `"FRA-FR102"`), which is why each family
#' is its own code system rather than a shared one.
#'
#' Identifiers are normalised exactly as [resolve_polity_label()]
#' normalises a label, on both sides of the comparison, so the injected
#' and published routes agree on what a key is.
#'
#' @section Alias rows this needs from whep-polities:
#' The alias rows are a whep-polities deliverable and are **not published
#' yet**: on the 2026-09-03 snapshot, [polity_label_aliases] holds 1,007
#' rows scoped to 15 sources (`crops-manure-n`, `fao`, `fao1952`,
#' `faostat`, `federico_tena`, `iia`, `iia-cotton`, `iia-tea`, `juan`,
#' `lassaletta-grassland-share`, `mitchell`, `mueller-synthetic-n`,
#' `sa_colonial`, `trade-sources`, `whep-split-2026-06-29`) and none of
#' the code systems above. Until they land, `aliases = NULL` resolves
#' every administrative unit to `NA` -- visibly, and counted -- which is
#' the honest state, and the tests inject the rows they need.
#'
#' One example row per slug, for the fixture countries, in the
#' [polity_label_aliases] schema (`source_label`, `source`, `year_start`,
#' `year_end`, `polity_code`): `"19"` under `"usda-nass-fips"` for the
#' Iowa state polity; `"FR21"` under `"eurostat-nuts2013"` and `"FRF2"`
#' under `"eurostat-nuts2016"`, both for the one Champagne-Ardenne polity
#' the recoding renames; `"FRF2"` under `"jrc-nuts2016"` for the same one;
#' `"35"` under `"ibge-uf"` for the Sao Paulo state polity; `"ESP-ES111"`
#' under `"whep-lab-spain-provinces"` for the NUTS-3 province `ES111`; and
#' `"JPN-AICHI"` under `"whep-lab-japan"` for `JPN-23-1871-2025`, the
#' one target polity that already exists in the shipped [polities].
#'
#' @section Why there is no staleness warning:
#' The `admin-shares` pin is keyed on source-native identifiers and
#' carries no resolved polity code, so nothing in it can disagree with a
#' newer [polities] snapshot: the resolution is redone here on every load.
#' A pin that froze resolved codes would need a
#' `.warn_stale_admin_shares()` guard to say which snapshot it was
#' resolved against; this one has nothing to warn about, which is why the
#' plan chose source-native pinning.
#'
#' @param x Administrative-statistics rows, in the shape the readers emit:
#'   a data frame carrying `source`, `source_native_unit_id`, the year
#'   column named by `year_col`, and `nuts_version` where `code_system`
#'   is a NUTS system. `source_native_unit_name` is never read. The
#'   admin-shares contract ([admin_shares_schema()]) calls the same
#'   identifier `source_native_id`, so a caller resolving that table
#'   renames the column first. An existing `level_polity_code` is
#'   overwritten: this function is the authority on it.
#' @param code_system Code system the identifiers belong to, one of the
#'   slugs in the table above. Length 1, or one value per row of `x`.
#' @param year_col Name of the year column in `x`. Defaults to `"year"`.
#' @param aliases Optional alias table in the [polity_label_aliases]
#'   schema, used **instead of** the package data. `NULL`, the default and
#'   what production calls use, resolves against the published
#'   [polity_label_aliases] through the ALIAS ROUTE ONLY -- never
#'   [resolve_polity_label()] itself, whose name and ISO3 identity routes
#'   would let an administrative identifier that happens to collide with a
#'   polity name or ISO3 code resolve to the wrong thing (usually the
#'   container). An injected table takes the same alias-only route, with
#'   the same source and year scoping, so the two paths agree on
#'   everything but which table they read.
#'
#' @return A list of two tibbles:
#'
#' - `rows`: `x` with `alias_source` (the slug each row was resolved
#'   under, `NA` where none could be built) and `level_polity_code` (the
#'   resolved polity, `NA` where nothing matched).
#' - `diagnostics`: one row per `(source, alias_source)` with `n_rows`,
#'   `n_unresolved` and `example_ids` -- up to five distinct unresolved
#'   identifiers, `"|"`-joined in the C locale, `NA` when the group
#'   resolved fully. Ordered by `n_unresolved`, descending. A row with no
#'   native identifier at all -- a derived residual, in
#'   [admin_shares_schema()]'s terms -- cannot resolve and is counted
#'   here like any other unresolved row, contributing no example id.
#'
#' @export
#'
#' @examples
#' # Two NUTS vintages of one code, resolved under their own slugs. The
#' # alias rows are injected, and their polity code is illustrative: the
#' # real rows are the whep-polities deliverable described above.
#' rows <- tibble::tibble(
#'   source = "Eurostat_apro_cpnhr_h",
#'   source_native_unit_id = c("FR21", "FRF2", "FR83"),
#'   source_native_unit_name = c("Champagne-Ardenne", "idem", "Corse"),
#'   nuts_version = c("2013", "2016", "2013"),
#'   year = c(1995L, 1995L, 1995L)
#' )
#' aliases <- tibble::tibble(
#'   source_label = c("FR21", "FRF2"),
#'   source = c("eurostat-nuts2013", "eurostat-nuts2016"),
#'   year_start = NA_integer_,
#'   year_end = NA_integer_,
#'   polity_code = "FR-CHAMPAGNE-ARDENNE",
#'   common_name = "Champagne-Ardenne",
#'   confidence = "high",
#'   observed_rows = NA_integer_
#' )
#' resolved <- resolve_admin_units(rows, "eurostat-nuts", aliases = aliases)
#' resolved$rows[, c("alias_source", "level_polity_code")]
#' resolved$diagnostics
resolve_admin_units <- function(
  x,
  code_system,
  year_col = "year",
  aliases = NULL
) {
  x_in <- x
  x <- .admin_check_unit_input(x, year_col)
  n <- nrow(x)
  cs_checked <- .admin_check_code_system(code_system, n)
  slug <- .admin_alias_slug_fast(cs_checked, x, n)
  resolved_codes <- .resolve_with_aliases(
    x[["source_native_unit_id"]],
    slug,
    x[[year_col]],
    aliases
  )
  rows <- x
  rows[["alias_source"]] <- slug
  rows[["level_polity_code"]] <- resolved_codes
  rows <- whep_carry_access(rows, x_in)
  diagnostics <- .admin_unresolved_report(rows) |>
    whep_carry_access(x_in)
  list(rows = rows, diagnostics = diagnostics)
}

# Code systems and slugs -------------------------------------------------

# The closed vocabulary of code systems. The in-house families are read
# off `read_admin_family()`'s own alias list rather than restated, so a
# family added there cannot be missing here.
.admin_code_systems <- function() {
  families <- sub("^admin-stats-", "", .admin_family_aliases())
  c(
    "usda-nass-fips",
    "eurostat-nuts",
    "jrc-nuts",
    "ibge-uf",
    paste0("whep-lab-", families)
  )
}

# The code systems whose identifiers only mean something together with a
# nomenclature version. Eurostat serves several NUTS vintages inside one
# response and JRC's release is coded on NUTS 2016, so the version is part
# of the key rather than a property of the row.
.admin_versioned_systems <- function() {
  c("eurostat-nuts", "jrc-nuts")
}

.admin_check_code_system <- function(code_system, n) {
  if (!is.character(code_system) || length(code_system) == 0) {
    cli::cli_abort(
      "{.arg code_system} must be a character vector of code-system slugs."
    )
  }
  if (length(code_system) != 1L && length(code_system) != n) {
    cli::cli_abort(
      "{.arg code_system} must be length 1 or {n}, not
       {length(code_system)}."
    )
  }
  valid_systems <- .admin_code_systems()
  if (length(code_system) == 1L) {
    return(rlang::arg_match(
      code_system,
      valid_systems,
      error_arg = "code_system"
    ))
  }
  u_sys <- unique(code_system)
  rlang::arg_match(
    u_sys,
    valid_systems,
    multiple = TRUE,
    error_arg = "code_system"
  )
  code_system
}

.admin_code_system_arg <- function(code_system, n) {
  cs <- .admin_check_code_system(code_system, n)
  if (length(cs) == 1L) rep(cs, n) else cs
}

.admin_alias_slug_fast <- function(code_system, x, n) {
  if (length(code_system) != 1L) {
    return(.admin_alias_slug(code_system, x))
  }
  if (!(code_system %in% .admin_versioned_systems())) {
    return(rep(code_system, n))
  }
  if (n == 0L) {
    return(character(0L))
  }
  if (!rlang::has_name(x, "nuts_version")) {
    cli::cli_abort(c(
      "{.arg x} must carry {.field nuts_version} for code system{?s}
       {.val {code_system}}.",
      i = "A NUTS identifier means nothing without its nomenclature
           version."
    ))
  }
  version <- x[["nuts_version"]]
  if (!is.character(version)) {
    version <- as.character(version)
  }
  u_ver <- unique(version)
  u_slug <- rep(NA_character_, length(u_ver))
  ok <- !is.na(u_ver)
  if (any(ok)) {
    u_slug[ok] <- paste0(code_system, u_ver[ok])
  }
  u_slug[match(version, u_ver)]
}

# The per-row slug. A versioned system with no version on the row yields
# `NA`, never the bare system: resolving FR21 under "eurostat-nuts" would
# silently pick whichever vintage upstream happened to scope its alias to.
.admin_alias_slug <- function(code_system, x) {
  versioned <- code_system %in% .admin_versioned_systems()
  if (!any(versioned)) {
    return(code_system)
  }
  if (!rlang::has_name(x, "nuts_version")) {
    cli::cli_abort(c(
      "{.arg x} must carry {.field nuts_version} for code system{?s}
       {.val {unique(code_system[versioned])}}.",
      i = "A NUTS identifier means nothing without its nomenclature
           version."
    ))
  }
  version <- as.character(x[["nuts_version"]])
  out <- code_system
  out[versioned] <- NA_character_
  ok <- which(versioned & !is.na(version))
  if (length(ok) == 0L) {
    return(out)
  }
  cs_ok <- code_system[ok]
  ver_ok <- version[ok]
  if (length(ok) > 1024L) {
    u_cs <- unique(cs_ok)
    u_ver <- unique(ver_ok)
    n_ver <- length(u_ver)
    if (length(u_cs) * n_ver <= 1024L) {
      combos <- paste0(
        rep(u_cs, each = n_ver),
        rep(u_ver, times = length(u_cs))
      )
      idx <- (match(cs_ok, u_cs) - 1L) * n_ver + match(ver_ok, u_ver)
      out[ok] <- combos[idx]
      return(out)
    }
  }
  out[ok] <- paste0(cs_ok, ver_ok)
  out
}

.admin_check_unit_input <- function(x, year_col) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be a data frame.")
  }
  if (!rlang::is_string(year_col)) {
    cli::cli_abort("{.arg year_col} must be a single column name.")
  }
  required <- c("source", "source_native_unit_id", year_col)
  missing <- setdiff(required, names(x))
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg x} is missing column{?s} {.field {missing}}."
    )
  }
  if (!is.numeric(x[[year_col]])) {
    cli::cli_abort(
      "{.arg x}'s {.field {year_col}} must be numeric, not
       {.cls {class(x[[year_col]])}}."
    )
  }
  if (data.table::is.data.table(x)) {
    return(tibble::new_tibble(
      as.list(data.table::copy(x)),
      nrow = nrow(x)
    ))
  }
  tibble::as_tibble(x)
}

# Resolution -------------------------------------------------------------

# Resolve identifiers under their slugs, either through the published
# alias map (`aliases = NULL`, the production path) or through an injected
# table. Pre-indexes matching alias rows in specificity order so each
# distinct `(label_key, source)` pair resolves in O(candidates) instead of
# scanning the entire alias table per `(label, source, year)` triple.
.resolve_with_aliases <- function(label, source, year, aliases) {
  aliases <- .assert_alias_table(aliases %||% polity_label_aliases)
  n <- length(label)
  if (n == 0L) {
    return(character(0L))
  }
  label_c <- as.character(label)
  u_lbl <- unique(label_c)
  label_key_of <- .alias_label_key(aliases)
  u_lkey <- label_key_of(u_lbl)
  idx <- .prepare_alias_index(aliases, label_key_of, u_lkey)
  if (is.null(idx)) {
    return(rep(NA_character_, n))
  }
  u_grp <- match(u_lkey, idx$groups$u)
  row_grp <- u_grp[match(label_c, u_lbl)]
  .resolve_alias_pairs(
    row_grp,
    as.character(source),
    as.integer(year),
    idx,
    n
  )
}

.prepare_alias_index <- function(aliases, label_key_of, u_lkey) {
  alias_key <- label_key_of(aliases[["source_label"]])
  keep_a <- which(!is.na(alias_key) & alias_key %in% u_lkey)
  if (length(keep_a) == 0L) {
    return(NULL)
  }
  a_src <- as.character(aliases[["source"]][keep_a])
  a_src_scoped <- !is.na(a_src) & nzchar(a_src)
  a_ys <- as.numeric(aliases[["year_start"]][keep_a])
  a_ye <- as.numeric(aliases[["year_end"]][keep_a])
  a_yr_scoped <- !is.na(a_ys) | !is.na(a_ye)
  a_lo <- a_ys
  a_lo[is.na(a_lo)] <- -Inf
  a_hi <- a_ye
  a_hi[is.na(a_hi)] <- Inf
  a_spec <- -(2L * as.integer(a_yr_scoped) + as.integer(a_src_scoped))
  ord <- order(a_spec, a_hi - a_lo)
  list(
    groups = .build_key_groups(alias_key[keep_a][ord]),
    src = a_src[ord],
    src_scoped = a_src_scoped[ord],
    yr_scoped = a_yr_scoped[ord],
    lo = a_lo[ord],
    hi = a_hi[ord],
    code = as.character(aliases[["polity_code"]][keep_a][ord])
  )
}

.resolve_alias_pairs <- function(row_grp, source_c, year_i, idx, n) {
  out <- rep(NA_character_, n)
  hit <- which(!is.na(row_grp))
  if (length(hit) == 0L) {
    return(out)
  }
  src_hit <- source_c[hit]
  u_src <- unique(src_hit)
  n_src <- length(u_src)
  n_grp <- length(idx$groups$u)
  pair_id <- if (n_src <= 1024L && as.double(n_grp) * n_src < 2e9) {
    (row_grp[hit] - 1L) * n_src + match(src_hit, u_src)
  } else {
    vctrs::vec_group_id(
      tibble::new_tibble(
        list(g = row_grp[hit], s = src_hit),
        nrow = length(hit)
      )
    )
  }
  pair_rows <- split(hit, pair_id)
  grp_list <- idx$groups$grp
  a_src <- idx$src
  a_src_scoped <- idx$src_scoped
  a_yr_scoped <- idx$yr_scoped
  a_lo <- idx$lo
  a_hi <- idx$hi
  a_code <- idx$code

  for (r_idx in pair_rows) {
    first_r <- r_idx[[1L]]
    src <- source_c[[first_r]]
    ci <- grp_list[[row_grp[[first_r]]]]
    keep_s <- !a_src_scoped[ci] | (!is.na(src) & a_src[ci] == src)
    ci <- ci[keep_s]
    if (length(ci) == 0L) {
      next
    }
    if (!any(a_yr_scoped[ci])) {
      out[r_idx] <- a_code[[ci[[1L]]]]
      next
    }
    yrs <- year_i[r_idx]
    u_yrs <- unique(yrs)
    ans <- .resolve_year_candidates(
      u_yrs,
      ci,
      a_yr_scoped,
      a_lo,
      a_hi,
      a_code
    )
    out[r_idx] <- ans[match(yrs, u_yrs)]
  }
  out
}

.resolve_year_candidates <- function(
  u_yrs,
  ci,
  a_yr_scoped,
  a_lo,
  a_hi,
  a_code
) {
  ans <- rep(NA_character_, length(u_yrs))
  todo <- seq_along(u_yrs)
  for (c_idx in ci) {
    if (!a_yr_scoped[[c_idx]]) {
      ans[todo] <- a_code[[c_idx]]
      break
    }
    y_todo <- u_yrs[todo]
    ok <- !is.na(y_todo) &
      y_todo >= a_lo[[c_idx]] &
      y_todo <= a_hi[[c_idx]]
    if (any(ok)) {
      ans[todo[ok]] <- a_code[[c_idx]]
      todo <- todo[!ok]
      if (length(todo) == 0L) {
        break
      }
    }
  }
  ans
}

.assert_alias_table <- function(aliases) {
  if (!is.data.frame(aliases)) {
    cli::cli_abort(
      "{.arg aliases} must be a data frame in the
       {.code polity_label_aliases} schema, or {.code NULL}."
    )
  }
  required <- c(
    "source_label",
    "source",
    "year_start",
    "year_end",
    "polity_code"
  )
  missing <- setdiff(required, names(aliases))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg aliases} is missing column{?s} {.field {missing}}.",
      i = "See {.code polity_label_aliases} for the schema."
    ))
  }
  aliases
}

# Diagnostics ------------------------------------------------------------

.admin_unresolved_report <- function(rows) {
  n <- nrow(rows)
  if (n == 0L) {
    out <- tibble::new_tibble(
      list(
        source = rows[["source"]][0L],
        alias_source = rows[["alias_source"]][0L],
        n_rows = integer(),
        n_unresolved = integer(),
        example_ids = character()
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, rows))
  }
  src_v <- rows[["source"]]
  asrc_v <- rows[["alias_source"]]
  is_unres <- is.na(rows[["level_polity_code"]])
  dt <- data.table::data.table(
    source = src_v,
    alias_source = asrc_v,
    n_rows = rep.int(1L, n),
    n_unresolved = as.integer(is_unres)
  )
  agg <- dt[,
    lapply(.SD, sum),
    by = c("source", "alias_source"),
    .SDcols = c("n_rows", "n_unresolved")
  ]
  ex <- .admin_group_example_ids(
    agg[["source"]],
    agg[["alias_source"]],
    src_v,
    asrc_v,
    rows[["source_native_unit_id"]],
    is_unres
  )
  data.table::set(agg, j = "example_ids", value = ex)
  data.table::setorderv(
    agg,
    c("n_unresolved", "source", "alias_source"),
    order = c(-1L, 1L, 1L),
    na.last = TRUE
  )
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, rows)
}

.admin_group_example_ids <- function(
  agg_src,
  agg_asrc,
  src_v,
  asrc_v,
  unit_ids,
  is_unres,
  max_ids = 5L
) {
  ex <- rep(NA_character_, length(agg_src))
  u_idx <- which(is_unres)
  if (length(u_idx) == 0L) {
    return(ex)
  }
  uid <- as.character(unit_ids[u_idx])
  keep <- which(!is.na(uid))
  if (length(keep) == 0L) {
    return(ex)
  }
  u_keep <- u_idx[keep]
  udt <- unique(data.table::data.table(
    source = src_v[u_keep],
    alias_source = asrc_v[u_keep],
    id = uid[keep]
  ))
  data.table::setorderv(udt, c("source", "alias_source", "id"), na.last = TRUE)
  rid <- data.table::rowidv(udt, cols = c("source", "alias_source"))
  udt <- udt[rid <= max_ids]
  g_id <- vctrs::vec_group_id(
    tibble::new_tibble(
      list(source = udt[["source"]], alias_source = udt[["alias_source"]]),
      nrow = nrow(udt)
    )
  )
  g_first <- !duplicated(g_id)
  pasted <- vapply(
    split(udt[["id"]], g_id),
    paste,
    character(1L),
    collapse = "|"
  )
  hit <- vctrs::vec_match(
    tibble::new_tibble(
      list(
        source = udt[["source"]][g_first],
        alias_source = udt[["alias_source"]][g_first]
      ),
      nrow = sum(g_first)
    ),
    tibble::new_tibble(
      list(source = agg_src, alias_source = agg_asrc),
      nrow = length(agg_src)
    )
  )
  ex[hit] <- unname(pasted)
  ex
}

# Up to `max_ids` distinct identifiers, "|"-joined in the C locale, the
# convention `.admin_join_unique()` uses in `R/admin_shares_resolve.R` so
# the table writes to parquet and CSV unchanged.
.admin_example_ids <- function(ids, max_ids = 5L) {
  present <- sort(unique(as.character(ids[!is.na(ids)])), method = "radix")
  if (length(present) == 0L) {
    return(NA_character_)
  }
  paste(present[seq_len(min(length(present), max_ids))], collapse = "|")
}
