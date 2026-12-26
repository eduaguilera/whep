# FishStat trade preparation (whep#1618) ----------------------------------------
#
# `inst/scripts/prepare_fishstat_trade.R` turns FAO's `FI_Trade` release into
# the `fishstat-trade` pin. Its geography used to be a merge on ISO3 against
# whether `whep::polities` carried an `area_code`, followed by
# `[!is.na(area_code)]`. The pin of 2026-03-30 was built against the 192-row
# table of commit 71ead2ad, which had no row for Bhutan, Comoros, Equatorial
# Guinea, French Guiana, the Marshall Islands, Micronesia, Nauru, Palestine,
# Seychelles, Tonga or Tuvalu; those 11 were added two days later in cf8559be.
# Replaying the script with the older table reproduces all 99,031 pin rows
# exactly, so the 2,946 rows the pin lacks were a missing mapping, not a scope
# decision. The same filter also dropped every reporter with a blank ISO3
# (`Sudan [former]`, `Ethiopia PDR [former]`), and every territory outside that
# table (the Faroe Islands, Greenland, Palau, ...), without a word.
#
# The helpers here keep every source reporter. Each row is resolved to a FAOSTAT
# area code and then to the polity live in its own year, and carries one of
# three `coverage_status` values:
#
# * `adopted`: the polity covers the row's year. Only these reach the CBS.
# * `polity_not_live`: the area resolves, but no polity covers the year.
#   After `whep-polities#744` added `FSM-1978-2025`, `PLW-1953-2025`, and
#   `SHN-RA-1938-2025`, all 11 territories from `whep#1618` and all 36
#   omitted territories adopt cleanly; the sole remaining `polity_not_live`
#   case in `FI_Trade_2025.1.0` is Ethiopia (UN `231`, FAOSTAT area `238`) in
#   1992 (4 raw observations, 27 t), because `ETH-1993-2025` begins in 1993
#   while `Ethiopia PDR [former]` (UN `230`, area `62`) covers `ETH-1952-1993`
#   through 1992. Held rows stay visible and named rather than being handed to
#   another polity.
# * `area_unresolved`: no FAOSTAT area code (nor canonical label when the
#   identifier is absent) represents the reporter.
#
# Source: FAO (2025), FishStat `FI_Trade_2025.1.0.zip`, files
# `CL_FI_COUNTRY_GROUPS.csv` and `Trade_countries_notes.pdf` ("Notes on
# individual countries or areas", pp. 251-254),
# https://www.fao.org/fishery/static/Data/FI_Trade_2025.1.0.zip.

# Reproduce the legacy geography-only aggregate for regression comparisons.
#
# `trade` is `TRADE_QUANTITY.csv`, `commodities` is `CL_FI_COMMODITY_ISSCFC.csv`
# (`Code`, `ISSCAAP`), `countries` is `CL_FI_COUNTRY_GROUPS.csv` and `bridge` is
# `fishstat_cbs_bridge.csv`. This legacy adapter does not standardize product
# weight. New preparation uses `.prepare_fishstat_candidate()` and is not a
# replacement CBS pin (whep#1616/#1617).
#
# Returns a tibble with the legacy pin columns (`Year`, `Area Code`,
# `Item Code`, `Element`, `Value`, `Unit`) plus `Reporter Code` (FishStat's UN
# code), `Polity Code` and `Coverage Status`.
.prepare_fishstat_trade <- function(
  trade,
  commodities,
  countries,
  bridge,
  warn_unresolved = TRUE
) {
  rows <- .fishstat_trade_items(trade, commodities, bridge)
  rows <- .fishstat_resolve_reporters(
    rows,
    countries,
    warn_unresolved = warn_unresolved
  )
  .fishstat_trade_pin_rows(rows)
}

.fishstat_resolve_reporters <- function(
  rows,
  countries,
  warn_unresolved = FALSE
) {
  u_rep <- unique(rows$reporter_code)
  reporters <- .fishstat_reporter_areas(countries, u_rep)
  missing <- setdiff(u_rep, reporters$reporter_code)
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "FishStat trade names reporters the country list does not carry.",
      "x" = "Reporter code{cli::qty(length(missing))}{?s}: {.val {missing}}."
    ))
  }
  add_cols <- setdiff(names(reporters), "reporter_code")
  orig_rows <- rows
  if (
    !anyDuplicated(reporters$reporter_code) &&
      !any(add_cols %in% names(rows))
  ) {
    idx <- data.table::chmatch(rows$reporter_code, reporters$reporter_code)
    out <- tibble::as_tibble(rows)
    for (col in add_cols) {
      out[[col]] <- reporters[[col]][idx]
    }
    rows <- out
  } else {
    rows <- dplyr::left_join(
      rows,
      reporters,
      by = "reporter_code",
      relationship = "many-to-one"
    )
  }
  rows <- whep_carry_access(rows, orig_rows, countries)
  rows <- .fishstat_resolve_polities(rows)
  .check_fishstat_inclusions(rows)
  .check_fishstat_polity_overlap(rows)
  .check_fishstat_containment(rows)
  if (isTRUE(warn_unresolved)) {
    .warn_fishstat_unresolved(rows)
  }
  rows
}

# Keep the pin rows whose polity covers their year, and name the rest.
#
# A pin prepared by `.prepare_fishstat_trade()` keeps every source reporter and
# says in `Coverage Status` which rows have a polity. The others stay in the
# pin so they are not lost, and are refused here, by name, on every read: they
# must not reach the CBS until the territory they report has a polity
# (whep#1618). A pin from before that column existed passes through unchanged.
.fishstat_adopted_rows <- function(dt) {
  .check_fishstat_cbs_basis(dt)
  if (!rlang::has_name(dt, "Coverage Status")) {
    return(dt)
  }
  .validate_fishstat_coverage(dt)
  orig <- dt
  dt <- data.table::as.data.table(dt)
  is_adopted <- dt[["Coverage Status"]] == "adopted"
  if (any(!is_adopted)) {
    .warn_fishstat_held_rows(dt[!is_adopted])
  }
  extra <- intersect(
    c(
      "Reporter Code",
      if (rlang::has_name(dt, "Area Code")) "Polity Code",
      "Coverage Status"
    ),
    names(dt)
  )
  out <- dt[is_adopted]
  out[, (extra) := NULL]
  whep_carry_access(out, orig)
}

.validate_fishstat_coverage <- function(dt) {
  required <- c("Reporter Code", "Polity Code", "Coverage Status")
  if (!all(rlang::has_name(dt, required))) {
    cli::cli_abort(
      "FishStat coverage requires reporter, polity and status columns.",
      class = "whep_fishstat_invalid_coverage"
    )
  }
  status <- dt[["Coverage Status"]]
  known <- c("adopted", "polity_not_live", "area_unresolved")
  if (anyNA(status) || anyNA(data.table::chmatch(status, known))) {
    cli::cli_abort(
      "FishStat coverage status is missing or unrecognised.",
      class = "whep_fishstat_invalid_coverage"
    )
  }
  u_pol <- unique(dt[["Polity Code"]][status == "adopted"])
  if (anyNA(u_pol) || any(!nzchar(trimws(u_pol)))) {
    cli::cli_abort(
      "Adopted FishStat rows must record their polity identity.",
      class = "whep_fishstat_invalid_coverage"
    )
  }
  invisible(NULL)
}

.warn_fishstat_held_rows <- function(held) {
  by_reporter <- held[,
    .(
      first = min(get("Year")),
      last = max(get("Year")),
      tonnes = sum(get("Value"), na.rm = TRUE)
    ),
    by = c("Reporter Code", "Coverage Status")
  ]
  labels <- paste0(
    "reporter ",
    by_reporter[["Reporter Code"]],
    " ",
    by_reporter$first,
    "-",
    by_reporter$last,
    " (",
    by_reporter[["Coverage Status"]],
    ", ",
    format(round(by_reporter$tonnes), big.mark = ","),
    " t)"
  )
  cli::cli_warn(
    c(
      "FishStat trade rows with no polity in their year are left out.",
      "x" = "{labels}.",
      "i" = "They stay in the pin until the territory has a polity."
    ),
    class = "whep_fishstat_unadopted"
  )
}

# Loud preparation-time diagnostic for reporters that fail to resolve to a live
# canonical polity (`area_unresolved` or `polity_not_live`), accepting either
# internal prepared rows or finished pin/candidate tables.
.warn_fishstat_unresolved <- function(rows) {
  tbl <- tibble::as_tibble(rows)
  stat_col <- if (rlang::has_name(tbl, "coverage_status")) {
    "coverage_status"
  } else {
    "Coverage Status"
  }
  held <- tbl[tbl[[stat_col]] != "adopted", , drop = FALSE]
  if (nrow(held) == 0L) {
    return(invisible(NULL))
  }
  labels <- .fishstat_held_labels(held)
  cli::cli_warn(
    c(
      "FishStat preparation found territories with no live canonical polity.",
      "x" = "{labels}.",
      "i" = paste(
        "Rows stay labelled in the artifact and are withheld from CBS until",
        "resolved upstream in whep-polities."
      )
    ),
    class = "whep_fishstat_unresolved"
  )
  invisible(NULL)
}

.fishstat_held_labels <- function(held) {
  dt <- data.table::as.data.table(held)
  rep_col <- if (rlang::has_name(dt, "reporter_code")) {
    "reporter_code"
  } else {
    "Reporter Code"
  }
  stat_col <- if (rlang::has_name(dt, "coverage_status")) {
    "coverage_status"
  } else {
    "Coverage Status"
  }
  yr_col <- if (rlang::has_name(dt, "year")) "year" else "Year"
  val_col <- if (rlang::has_name(dt, "value")) "value" else "Value"
  by_rep <- dt[,
    .(
      first = min(get(yr_col), na.rm = TRUE),
      last = max(get(yr_col), na.rm = TRUE),
      rows = .N,
      tonnes = sum(get(val_col), na.rm = TRUE)
    ),
    by = c(rep_col, stat_col)
  ]
  paste0(
    "reporter ",
    by_rep[[rep_col]],
    " ",
    by_rep$first,
    "-",
    by_rep$last,
    " (",
    by_rep[[stat_col]],
    ", ",
    by_rep$rows,
    " row",
    ifelse(by_rep$rows == 1L, "", "s"),
    ", ",
    format(round(by_rep$tonnes), big.mark = ","),
    " t)"
  )
}

# Summarise a prepared pin by reporter and coverage status, for the script's
# report and for tests: one row per (reporter, polity, status) with its year
# span, row count and tonnes.
.fishstat_trade_coverage <- function(pin) {
  grp_cols <- intersect(
    c("Reporter Code", "Area Code", "Polity Code", "Coverage Status"),
    names(pin)
  )
  if (nrow(pin) == 0L) {
    empty_cols <- c(
      lapply(as.list(pin)[grp_cols], `[`, 0L),
      list(
        first_year = pin[["Year"]][0L],
        last_year = pin[["Year"]][0L],
        rows = integer(),
        tonnes = numeric()
      )
    )
    return(whep_carry_access(
      tibble::new_tibble(empty_cols, nrow = 0L),
      pin
    ))
  }
  dt_cols <- c(
    as.list(pin)[grp_cols],
    list(yr_v = pin[["Year"]], val_v = as.numeric(pin[["Value"]]))
  )
  dt <- data.table::setDT(dt_cols)
  yr_v <- NULL
  val_v <- NULL
  agg <- dt[,
    list(
      first_year = min(yr_v),
      last_year = max(yr_v),
      rows = .N,
      tonnes = sum(val_v)
    ),
    by = grp_cols
  ]
  ord_cols <- intersect(c("Coverage Status", "tonnes"), names(agg))
  ord_dirs <- dplyr::if_else(ord_cols == "tonnes", -1L, 1L)
  data.table::setorderv(
    agg,
    ord_cols,
    ord_dirs,
    na.last = TRUE
  )
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, pin)
}

# Map each FishStat reporter to a FAOSTAT area code.
#
# The codelist calls `Identifier` only an identifier; that it is the FAOSTAT
# area code is measured, not stated. Of the 225 reporters with trade in
# `FI_Trade_2025.1.0`, 220 carry an ISO3 equal to the ISO3 of the FAOSTAT area
# with the same code, 2 have a blank ISO3 and a FAOSTAT area of the same name
# (`Sudan [former]` 206, `Ethiopia PDR [former]` 62), and 3 carry an identifier
# that is no FAOSTAT area at all (`.fishstat_area_overrides()`). Matching on
# the identifier rather than on ISO3 is what keeps those two former entities.
# Where FishStat gives an ISO3 and the FAOSTAT area carries one too, they must
# agree: a disagreement means the two code spaces diverged on that reporter,
# and the row would be booked to the wrong country without changing a single
# total. Only the reporters that trade are checked: the country list also
# carries entries numbered a third way (Zanzibar, 836, holds identifier 276,
# FAOSTAT's Sudan) that report nothing.
.fishstat_format_un_code <- function(x) {
  code <- as.integer(x)
  dplyr::if_else(is.na(code), NA_character_, sprintf("%03d", code))
}

.fishstat_reporter_areas <- function(countries, reporter_codes) {
  overrides <- .fishstat_area_overrides()
  countries_tbl <- tibble::as_tibble(countries)
  has_name_en <- rlang::has_name(countries_tbl, "Name_En")
  areas <- countries_tbl |>
    dplyr::transmute(
      reporter_code = .fishstat_format_un_code(.data$UN_Code),
      reporter_iso3c = dplyr::na_if(
        stringr::str_trim(as.character(.data$ISO3_Code)),
        ""
      ),
      area_code = as.integer(.data$Identifier),
      reporter_name = if (has_name_en) {
        dplyr::na_if(stringr::str_trim(as.character(.data$Name_En)), "")
      } else {
        NA_character_
      }
    ) |>
    dplyr::left_join(
      overrides,
      by = c(area_code = "fishstat_identifier"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      area_code = dplyr::coalesce(.data$faostat_area_code, .data$area_code)
    ) |>
    dplyr::filter(
      !is.na(.data$reporter_code),
      .data$reporter_code %in% reporter_codes
    ) |>
    dplyr::select(
      "reporter_code",
      "reporter_iso3c",
      "area_code",
      "reporter_name"
    )
  .check_fishstat_area_iso3(areas)
}

# FishStat identifiers that are not the FAOSTAT area code of the same country,
# each verified by FishStat's own ISO3 against the FAOSTAT area's ISO3 in
# `.polity_crosswalk()`: FishStat 286/290/298 carry ISO3 CUW/SSD/SDN, which
# FAOSTAT codes 279/277/276. None of 286, 290 or 298 is a FAOSTAT area.
.fishstat_area_overrides <- function() {
  tibble::tribble(
    ~fishstat_identifier, ~faostat_area_code,
    286L,                 279L,
    290L,                 277L,
    298L,                 276L
  )
}

# Abort when a reporter's ISO3 disagrees with the ISO3 of the FAOSTAT area it
# was mapped to. A code the FAOSTAT vocabulary does not know is left in place:
# it resolves to no polity and is reported as `area_unresolved` downstream.
.check_fishstat_area_iso3 <- function(areas) {
  vocabulary <- .polity_crosswalk(include_unmapped = TRUE) |>
    tibble::as_tibble() |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$area_iso3c)) |>
    dplyr::distinct(area_code = as.integer(.data$area_code), .data$area_iso3c)
  clash <- areas |>
    dplyr::inner_join(
      vocabulary,
      by = "area_code",
      relationship = "many-to-many"
    )
  clash <- clash |>
    dplyr::filter(
      !is.na(.data$reporter_iso3c),
      .data$reporter_iso3c != .data$area_iso3c
    )
  if (nrow(clash) > 0L) {
    labels <- paste0(
      clash$reporter_code,
      " (",
      clash$reporter_iso3c,
      ") -> area ",
      clash$area_code,
      " (",
      clash$area_iso3c,
      ")"
    )
    cli::cli_abort(
      c(
        "FishStat reporters map to a FAOSTAT area of another country.",
        "x" = "{labels}.",
        "i" = "Add the pair to {.fn .fishstat_area_overrides} once verified."
      ),
      class = "whep_fishstat_area_mismatch"
    )
  }
  areas
}

# Filter to tonnes of imports and exports and attach the CBS item, as the
# original script did. Rows whose commodity has no ISSCAAP group or no bridge
# row are dropped here; that is whep#1616's classification, not geography.
.fishstat_trade_items <- function(trade, commodities, bridge) {
  g_fao <- commodities[["Code"]]
  g_iss <- as.integer(commodities[["ISSCAAP"]])

  b_iss <- bridge[["isscaap_group"]]
  b_item <- bridge[["item_cbs_code"]]
  b_keep <- !is.na(b_item)
  if (rlang::has_name(bridge, "classification_status")) {
    cs <- bridge[["classification_status"]]
    b_keep <- b_keep & !is.na(cs) & cs == "classified"
  }
  b_dt <- unique(data.table::setDT(list(
    isscaap_group = b_iss[b_keep],
    item_cbs_code = b_item[b_keep]
  )))

  m_col <- trade[["MEASURE"]]
  f_col <- trade[["TRADE_FLOW.ALPHA_CODE"]]
  keep <- !is.na(m_col) &
    m_col == "Q_tpw" &
    !is.na(f_col) &
    !is.na(data.table::chmatch(f_col, c("I", "E")))
  idx <- which(keep)

  raw_un <- as.integer(trade[["COUNTRY_REPORTER.UN_CODE"]][idx])
  u_un <- unique(raw_un)
  u_fmt <- .fishstat_format_un_code(u_un)
  rep_code <- u_fmt[match(raw_un, u_un)]
  fao_code <- trade[["COMMODITY.FAO_CODE"]][idx]
  yr <- as.integer(trade[["PERIOD"]][idx])
  fl <- f_col[idx]
  val <- trade[["VALUE"]][idx]

  if (anyDuplicated(g_fao) || anyDuplicated(b_dt$isscaap_group)) {
    groups <- tibble::new_tibble(
      list(fao_code = g_fao, isscaap_group = g_iss),
      nrow = length(g_fao)
    )
    bridge_tbl <- tibble::new_tibble(as.list(b_dt), nrow = nrow(b_dt))
    out <- tibble::new_tibble(
      list(
        reporter_code = rep_code,
        fao_code = fao_code,
        year = yr,
        flow = fl,
        value = val
      ),
      nrow = length(idx)
    ) |>
      dplyr::inner_join(
        groups,
        by = "fao_code",
        relationship = "many-to-one"
      ) |>
      dplyr::inner_join(
        bridge_tbl,
        by = "isscaap_group",
        relationship = "many-to-one"
      )
    return(whep_carry_access(out, trade, commodities, bridge))
  }

  g_idx <- if (is.character(fao_code) && is.character(g_fao)) {
    data.table::chmatch(fao_code, g_fao)
  } else {
    match(fao_code, g_fao)
  }
  iss <- g_iss[g_idx]
  b_idx <- match(iss, b_dt$isscaap_group)
  ok <- which(!is.na(g_idx) & !is.na(b_idx))

  out <- tibble::new_tibble(
    list(
      reporter_code = rep_code[ok],
      fao_code = fao_code[ok],
      year = yr[ok],
      flow = fl[ok],
      value = val[ok],
      isscaap_group = iss[ok],
      item_cbs_code = b_dt$item_cbs_code[b_idx[ok]]
    ),
    nrow = length(ok)
  )
  whep_carry_access(out, trade, commodities, bridge)
}

# Resolve every (area code, year) to the polity live in that year, strictly:
# FishStat trade starts in 1976, so no back-cast anchor applies, and a polity
# that has not begun or has ended is reported rather than substituted.
.fishstat_resolve_polities <- function(rows) {
  if (
    rlang::has_name(rows, "polity_code") ||
      rlang::has_name(rows, "reporting_polity_code")
  ) {
    return(.fishstat_polity_status(rows))
  }
  ac <- rows$area_code
  yr <- rows$year
  ok_ac <- which(!is.na(ac))
  keys_dt <- unique(data.table::setDT(list(
    area_code = ac[ok_ac],
    year = yr[ok_ac]
  )))
  keys <- tibble::new_tibble(as.list(keys_dt), nrow = nrow(keys_dt))
  res_raw <- add_polity_code(keys, backcast_anchor = -Inf)
  res_pol <- res_raw$polity_code
  res_ms <- res_raw$mapping_status
  res_cov <- ifelse(
    is.na(res_pol),
    "area_unresolved",
    ifelse(
      !is.na(res_ms) &
        !is.na(data.table::chmatch(res_ms, c("matched", "manual"))),
      "adopted",
      "polity_not_live"
    )
  )
  res_pol <- ifelse(res_cov == "adopted", res_pol, NA_character_)

  hit <- .match_year_item(yr, ac, res_raw$year, res_raw$area_code)
  n_rows <- nrow(rows)
  pol_out <- rep.int(NA_character_, n_rows)
  cov_out <- rep.int("area_unresolved", n_rows)
  matched <- !is.na(hit)
  if (any(matched)) {
    pol_out[matched] <- res_pol[hit[matched]]
    cov_out[matched] <- res_cov[hit[matched]]
  }

  out <- tibble::as_tibble(rows)
  out$polity_code <- pol_out
  out$coverage_status <- cov_out
  out <- .fishstat_label_fallback(out)
  whep_carry_access(out, rows)
}

# For rows arriving without a FAOSTAT `area_code` (`is.na(area_code)`), resolve
# via `resolve_polity_label(back_cast = FALSE)` against upstream `whep::polities`
# and `whep::polity_label_aliases` when `Name_En` is available. Rows with a
# known `area_code` outside its live span (`polity_not_live`) are never
# overridden here.
.fishstat_label_fallback <- function(rows) {
  if (!rlang::has_name(rows, "reporter_name")) {
    return(rows)
  }
  idx <- which(
    is.na(rows$area_code) &
      rows$coverage_status == "area_unresolved" &
      !is.na(rows$reporter_name)
  )
  if (length(idx) == 0L) {
    return(rows)
  }
  hits <- resolve_polity_label(
    rows$reporter_name[idx],
    year = rows$year[idx],
    back_cast = FALSE
  )
  matched <- !is.na(hits)
  if (any(matched)) {
    rows$polity_code[idx[matched]] <- hits[matched]
    rows$coverage_status[idx[matched]] <- "adopted"
  }
  rows
}

# Resolve coverage status natively on `(polity_code, year)` when rows arrive
# already keyed on polity without a Boundary-1 FAOSTAT `area_code`.
.fishstat_polity_status <- function(rows) {
  out <- tibble::as_tibble(rows)
  if (!(rlang::has_name(out, "polity_code") && all(is.na(out$polity_code)))) {
    out <- .ensure_polity_key(out)
  }
  pol <- whep::polities
  pol_codes <- .subset2(pol, "polity_code")
  pol_starts <- .subset2(pol, "start_year")
  pol_ends <- .subset2(pol, "end_year")
  codes <- as.character(out$polity_code)
  idx <- match(
    codes,
    pol_codes,
    incomparables = NA_character_
  )
  live <- rep(FALSE, nrow(out))
  check <- which(!is.na(idx) & !is.na(out$year))
  if (length(check) > 0L) {
    pol_open <- .open_ended_intervals(
      pol_starts,
      pol_ends,
      .polity_family(pol_codes)
    )
    c_idx <- idx[check]
    starts <- dplyr::coalesce(as.numeric(pol_starts[c_idx]), -Inf)
    ends <- dplyr::coalesce(as.numeric(pol_ends[c_idx]), Inf)
    open_ended <- dplyr::coalesce(pol_open[c_idx], FALSE)
    yrs <- out$year[check]
    u_yrs <- unique(yrs)
    groups <- split(seq_along(check), match(yrs, u_yrs))
    covered <- lapply(seq_along(u_yrs), function(i) {
      pos <- groups[[i]]
      .covers_year(
        starts[pos],
        ends[pos],
        group = NULL,
        yr = u_yrs[[i]],
        open_ended = open_ended[pos]
      )
    })
    live[check[unlist(groups, use.names = FALSE)]] <- unlist(
      covered,
      use.names = FALSE
    )
  }
  status <- dplyr::case_when(
    is.na(codes) | is.na(idx) ~ "area_unresolved",
    live ~ "adopted",
    .default = "polity_not_live"
  )
  dplyr::mutate(
    out,
    coverage_status = status,
    polity_code = dplyr::if_else(status == "adopted", codes, NA_character_)
  ) |>
    whep_carry_access(rows)
}

# Territories FAO's country notes book inside another reporter, with the years
# they are included. A row from the included reporter in those years would be
# counted twice. Source: FAO, `FI_Trade_2025.1.0`, `Trade_countries_notes.pdf`,
# pp. 251-254 ("Trade data for Anguilla are included with those of Saint Kitts
# and Nevis"; France "includes Monaco and ... French Guiana, Guadeloupe,
# Martinique and Réunion from 1996, and Mayotte from 2011"; Luxembourg "Until
# 1999 ... included with those of Belgium"; Curaçao "Until 2010 ... included
# with those of Netherlands Antilles"; Italy "Includes the Republic of San
# Marino"; Switzerland "Includes data for Liechtenstein"; United States
# "Includes data for Puerto Rico"; Sudan and South Sudan "Until 2011 ...
# reported under Sudan (former)"). Reporter codes are FishStat's UN codes;
# `NA` years are open-ended.
.fishstat_included_reporters <- function() {
  tibble::tribble(
    ~included_code, ~container_code, ~from_year, ~to_year,
    "660",          "659",           NA,         NA,
    "492",          "250",           NA,         NA,
    "254",          "250",           1996L,      NA,
    "312",          "250",           1996L,      NA,
    "474",          "250",           1996L,      NA,
    "638",          "250",           1996L,      NA,
    "175",          "250",           2011L,      NA,
    "442",          "056",           NA,         1999L,
    "531",          "530",           NA,         2010L,
    "674",          "380",           NA,         NA,
    "438",          "756",           NA,         NA,
    "630",          "840",           NA,         NA,
    "728",          "736",           NA,         2011L,
    "729",          "736",           NA,         2011L
  )
}

# Abort when a territory reports in a year FAO books it inside another
# reporter. Only rows holding a value count: an empty row adds nothing.
.check_fishstat_inclusions <- function(rows) {
  val <- rows$value
  nz <- which(!is.na(val) & val != 0)
  if (length(nz) == 0L) {
    return(invisible(rows))
  }
  u_dt <- unique(data.table::setDT(list(
    reporter_code = rows$reporter_code[nz],
    year = rows$year[nz]
  )))
  u_tbl <- tibble::new_tibble(as.list(u_dt), nrow = nrow(u_dt))
  overlap <- u_tbl |>
    dplyr::inner_join(
      .fishstat_included_reporters(),
      by = c(reporter_code = "included_code"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      is.na(.data$from_year) | .data$year >= .data$from_year,
      is.na(.data$to_year) | .data$year <= .data$to_year
    )
  if (nrow(overlap) > 0L) {
    labels <- unique(paste0(
      overlap$reporter_code,
      " in ",
      overlap$container_code,
      " (",
      overlap$year,
      ")"
    ))
    cli::cli_abort(
      c(
        "FishStat reports a territory in a year FAO includes it elsewhere.",
        "x" = "{labels}.",
        "i" = "Booking both would count the territory's trade twice."
      ),
      class = "whep_fishstat_double_count"
    )
  }
  invisible(rows)
}

# Abort when two FishStat reporters resolve to one polity in one year. The pin
# keys rows by area code, so the two would be summed into one value. As above,
# only rows holding a value count: a closing zero row (such as `Ethiopia PDR
# [former]` in 1992) adds nothing and does not trigger a false double count.
.check_fishstat_polity_overlap <- function(rows) {
  val <- rows$value
  cs <- rows$coverage_status
  nz <- which(!is.na(cs) & cs == "adopted" & !is.na(val) & val != 0)
  if (length(nz) == 0L) {
    return(invisible(rows))
  }
  u_dt <- unique(data.table::setDT(list(
    polity_code = rows$polity_code[nz],
    year = rows$year[nz],
    reporter_code = rows$reporter_code[nz]
  )))
  counts <- u_dt[, list(n_rep = .N), by = c("polity_code", "year")]
  shared <- counts[counts$n_rep > 1L]
  if (nrow(shared) > 0L) {
    labels <- unique(paste0(shared$polity_code, " (", shared$year, ")"))
    cli::cli_abort(
      c(
        "Several FishStat reporters resolve to one polity in one year.",
        "x" = "{labels}."
      ),
      class = "whep_fishstat_double_count"
    )
  }
  invisible(rows)
}

# Reporters whose figures FAO's country notes say EXCLUDE a territory that
# `polity_containment` places inside them: "For statistical purposes, data for
# China do not include Hong Kong Special Administrative Region (Hong Kong SAR),
# Taiwan Province of China and Macao Special Administrative Region (Macao
# SAR)" (`Trade_countries_notes.pdf`, p. 251). FishStat UN codes.
.fishstat_excluded_members <- function() {
  tibble::tribble(
    ~member_code, ~container_code,
    "344",        "156",
    "446",        "156",
    "158",        "156"
  )
}

# Abort when a reporter and a reporter whose polity contains it both carry
# values in one year, unless FAO documents that the container excludes it. The
# CBS sums neither, but the container's polity would then describe ground the
# member's row also reports, which is the double count the polity table exists
# to prevent. Measured on `FI_Trade_2025.1.0`, the only such pairs are Hong Kong
# and Macao inside China (`.fishstat_excluded_members()`).
.check_fishstat_containment <- function(
  rows,
  containment = polity_containment
) {
  val <- rows$value
  cs <- rows$coverage_status
  nz <- which(!is.na(cs) & cs == "adopted" & !is.na(val) & val != 0)
  if (length(nz) == 0L) {
    return(invisible(rows))
  }
  live_dt <- unique(data.table::setDT(list(
    reporter_code = rows$reporter_code[nz],
    polity_code = rows$polity_code[nz],
    year = rows$year[nz]
  )))
  live <- tibble::new_tibble(as.list(live_dt), nrow = nrow(live_dt))
  edges <- tibble::as_tibble(containment) |>
    dplyr::select(
      member_polity = "member_code",
      container_polity = "container_code",
      "start_year",
      "end_year"
    ) |>
    .fishstat_transitive_edges()
  nested <- live |>
    dplyr::inner_join(
      edges,
      by = c(polity_code = "member_polity"),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      .data$year >= .data$start_year,
      .data$year < .data$end_year
    ) |>
    dplyr::inner_join(
      dplyr::rename(
        live,
        container_reporter = "reporter_code",
        container_polity = "polity_code"
      ),
      by = c("container_polity", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::anti_join(
      .fishstat_excluded_members(),
      by = c(
        reporter_code = "member_code",
        container_reporter = "container_code"
      )
    )
  if (nrow(nested) > 0L) {
    labels <- unique(paste0(
      nested$polity_code,
      " in ",
      nested$container_polity,
      " (",
      nested$year,
      ")"
    ))
    cli::cli_abort(
      c(
        "A FishStat reporter and its container both report in one year.",
        "x" = "{labels}.",
        "i" = "Check FAO's country notes for whether the container includes it."
      ),
      class = "whep_fishstat_double_count"
    )
  }
  invisible(rows)
}

# Expand direct half-open [start_year, end_year) containment edges to their
# transitive closure so multi-hop container-descendant overlaps are caught too
# (Policies 12 & 13).
.fishstat_transitive_edges <- function(edges) {
  cur <- dplyr::distinct(
    edges,
    .data$member_polity,
    .data$container_polity,
    .data$start_year,
    .data$end_year
  )
  if (nrow(cur) == 0L) {
    return(cur)
  }
  repeat {
    hops <- dplyr::inner_join(
      cur,
      dplyr::rename(
        cur,
        mid_polity = "member_polity",
        outer_polity = "container_polity",
        outer_start = "start_year",
        outer_end = "end_year"
      ),
      by = c(container_polity = "mid_polity"),
      relationship = "many-to-many"
    ) |>
      dplyr::transmute(
        member_polity = .data$member_polity,
        container_polity = .data$outer_polity,
        start_year = pmax(.data$start_year, .data$outer_start),
        end_year = pmin(.data$end_year, .data$outer_end)
      ) |>
      dplyr::filter(
        .data$member_polity != .data$container_polity,
        .data$start_year < .data$end_year
      )
    nxt <- dplyr::distinct(dplyr::bind_rows(cur, hops))
    if (nrow(nxt) == nrow(cur)) {
      return(cur)
    }
    cur <- nxt
  }
}

.fishstat_trade_pin_rows <- function(rows) {
  rename_map <- c(
    year = "Year",
    reporter_code = "Reporter Code",
    area_code = "Area Code",
    polity_code = "Polity Code",
    coverage_status = "Coverage Status",
    item_cbs_code = "Item Code"
  )
  present <- intersect(names(rename_map), names(rows))
  grp_cols <- c(present, "Element")

  if (nrow(rows) == 0L) {
    out_cols <- c(
      lapply(as.list(rows)[present], `[`, 0L),
      list(Element = character(), Value = numeric(), Unit = character())
    )
    names(out_cols)[seq_along(present)] <- unname(rename_map[present])
    return(whep_carry_access(
      tibble::new_tibble(out_cols, nrow = 0L),
      rows
    ))
  }

  fl <- rows$flow
  el <- ifelse(
    is.na(fl),
    NA_character_,
    ifelse(fl == "I", "Import quantity", "Export quantity")
  )
  dt_cols <- c(
    as.list(rows)[present],
    list(Element = el, val_v = as.numeric(rows$value))
  )
  dt <- data.table::setDT(dt_cols)
  val_v <- NULL
  agg <- dt[, list(Value = sum(val_v, na.rm = TRUE)), by = grp_cols]
  data.table::setnames(agg, present, unname(rename_map[present]))
  agg[, ("Unit") := "tonnes"]
  data.table::setorderv(
    agg,
    c("Year", "Reporter Code", "Item Code", "Element"),
    na.last = TRUE
  )
  out <- tibble::new_tibble(as.list(agg), nrow = nrow(agg))
  whep_carry_access(out, rows)
}
