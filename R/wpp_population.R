# UN World Population Prospects population, by age and sex.
#
# Two consumers, one reader. build_protein_requirement() needs population BY AGE
# AND SEX, which the `gdp-population` pin does not carry at all. And that pin
# covers 190 of the 256 area codes the crosswalk resolves, so 16 areas with
# commodity-balance food have no denominator and vanish from every per-capita
# output (#644); WPP covers 14 of them individually.
#
# Mechanism. AGENTS.md prefers a verified on-demand download over a pin for
# third-party data, because a pin adds an uncheckable second copy (#457). WPP
# fits that shape except in one respect: UN DESA publishes no checksum and no
# DOI for these CSVs, unlike the Zenodo records read_critical_n() and
# read_luh2_landuse() verify against. So the manifest below is WHEP-RECORDED,
# not publisher-published. It detects a silent upstream revision; it does not
# verify the file against the publisher. That is weaker than the rule intends
# and is stated here rather than glossed.

#' Read UN World Population Prospects population.
#'
#' @description
#' Reads the UN WPP 2024 medium-variant population by five-year age group and
#' sex, resolved to WHEP area codes. `by = "total"` sums to one row per country
#' and year; `by = "age_sex"` keeps the age and sex detail that
#' [build_protein_requirement()] needs.
#'
#' The file is resolved in order: the `dir` argument, then the `WHEP_WPP_DIR`
#' environment variable, then a cache under `rappdirs::user_cache_dir("whep")`,
#' downloading it on first use. Population is converted from the thousands WPP
#' publishes to persons.
#'
#' Only `Country/Area` locations with an ISO3 code are kept, so WPP's regional
#' and income-group aggregates cannot leak into a per-country denominator.
#'
#' @param years Optional integer vector of years to keep. `NULL` (default)
#'   keeps every year in the file.
#' @param by Output grain: `"total"` (default, one row per `year`,
#'   `polity_code`, and `iso3c`) or `"age_sex"` (adds `age_start`, `age_span`
#'   and `sex`).
#' @param data Optional pre-read WPP table, bypassing the file entirely. Used by
#'   the tests so the whole path stays offline.
#' @param dir Optional directory holding the WPP CSV,
#'   `WPP2024_PopulationByAge5GroupSex_Medium.csv.gz`.
#' @param polity_resolution How WPP `(iso3c, year)` rows resolve to
#'   `polity_code` (#933): `"crosswalk"` (default, legacy behavior routing
#'   through [polity_area_crosswalk], which drops non-FAOSTAT territories such
#'   as Kosovo `XKX`) or `"polities"` (falls back to [polities] by `iso3_code`
#'   for crosswalk-unmapped codes, translating UN WPP `XKX` to `KOS` so Kosovo
#'   resolves to `KOS-2008-2025` while preserving crosswalk pre-split mappings).
#' @return A tibble with `year`, `polity_code`, `iso3c`, `population` (persons)
#'   and, for `by = "age_sex"`, `age_start`, `age_span` and `sex` (`"m"` /
#'   `"f"`). ISO3 codes that still resolve to no polity are dropped and named.
#' @export
#' @examples
#' read_wpp_population(
#'   by = "age_sex",
#'   data = tibble::tribble(
#'     ~ISO3_code, ~LocTypeName,   ~Time, ~AgeGrpStart, ~AgeGrpSpan,
#'     ~PopMale, ~PopFemale,
#'     "ESP",      "Country/Area", 2010L, 0L,           5L,
#'     1170.5,    1103.2
#'   )
#' )
read_wpp_population <- function(
  years = NULL,
  by = c("total", "age_sex"),
  data = NULL,
  dir = NULL,
  polity_resolution = c("crosswalk", "polities")
) {
  by <- rlang::arg_match(by)
  polity_resolution <- rlang::arg_match(polity_resolution)
  raw <- data %||% .wpp_read_file(dir)
  if (by == "total") {
    return(.wpp_parse_total(raw, years, polity_resolution = polity_resolution))
  }
  .wpp_parse(raw, years, polity_resolution = polity_resolution)
}

# ---- Private helpers -------------------------------------------------------

.wpp_file_name <- function() {
  "WPP2024_PopulationByAge5GroupSex_Medium.csv.gz"
}

.wpp_url <- function() {
  paste0(
    "https://population.un.org/wpp/assets/Excel%20Files/",
    "1_Indicator%20(Standard)/CSV_FILES/",
    .wpp_file_name()
  )
}

# WHEP-recorded, not publisher-published. See the file header.
.wpp_bytes <- function() 29948947
.wpp_md5 <- function() "17913a00b69876fce197e2d0cea90447"

.wpp_cache_dir <- function() {
  file.path(rappdirs::user_cache_dir("whep"), "wpp")
}

.resolve_wpp_dir <- function(dir = NULL) {
  .resolve_whep_path(dir, "WHEP_WPP_DIR", required = FALSE) %||%
    .wpp_cache_dir()
}

# Read the CSV, downloading it on first use. `download` is injected so the
# cache-hit and failure paths test without touching the network.
.wpp_read_file <- function(dir = NULL, download = .wpp_download) {
  resolved <- .resolve_wpp_dir(dir)
  path <- file.path(resolved, .wpp_file_name())
  if (!.wpp_manifest_ok(path)) {
    path <- download(resolved)
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

.wpp_manifest_ok <- function(path) {
  file.exists(path) &&
    identical(
      as.numeric(unname(file.info(path)$size)),
      as.numeric(.wpp_bytes())
    ) &&
    identical(unname(tools::md5sum(path)), .wpp_md5())
}

.wpp_download <- function(dir, fetch = .wpp_fetch) {
  path <- file.path(dir, .wpp_file_name())
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  cli::cli_alert_info("Downloading UN WPP 2024 population (29 MB)...")
  fetch(.wpp_url(), path)
  if (!.wpp_manifest_ok(path)) {
    unlink(path)
    # Bind before interpolating: a `{}` expression starting with a dot is read
    # as a cli style, not as an expression, in cli >= 3.4.0 (#621).
    expected_bytes <- .wpp_bytes()
    expected_md5 <- .wpp_md5()
    cli::cli_abort(c(
      "The downloaded WPP file does not match WHEP's recorded manifest.",
      i = "Expected {.val {expected_bytes}} bytes, MD5 {.val {expected_md5}}.",
      i = "UN DESA publishes no checksum, so this manifest is WHEP's own: a
           mismatch means the upstream file was revised, not necessarily that
           the download failed.",
      i = "Set {.envvar WHEP_WPP_DIR} to a directory holding a known-good copy
           to bypass the download."
    ))
  }
  path
}

.wpp_fetch <- function(url, path) {
  old <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  utils::download.file(url, path, mode = "wb", quiet = TRUE)
  invisible(path)
}

.wpp_empty_age_sex <- function() {
  tibble::new_tibble(
    list(
      year = integer(0L),
      polity_code = character(0L),
      iso3c = character(0L),
      age_start = integer(0L),
      age_span = integer(0L),
      sex = character(0L),
      population = numeric(0L)
    ),
    nrow = 0L
  )
}

.wpp_empty_total <- function() {
  tibble::new_tibble(
    list(
      year = integer(0L),
      polity_code = character(0L),
      iso3c = character(0L),
      population = numeric(0L)
    ),
    nrow = 0L
  )
}

.wpp_extract_raw <- function(raw, years, polity_resolution) {
  needed <- c(
    "ISO3_code",
    "LocTypeName",
    "Time",
    "AgeGrpStart",
    "AgeGrpSpan",
    "PopMale",
    "PopFemale"
  )
  .check_columns(raw, needed, "the WPP table")
  loc <- raw[["LocTypeName"]]
  iso <- raw[["ISO3_code"]]
  idx <- which(!is.na(loc) & loc == "Country/Area" & !is.na(iso) & iso != "")
  if (length(idx) == 0L) {
    return(NULL)
  }
  yr <- as.integer(raw[["Time"]][idx])
  if (!is.null(years)) {
    keep_y <- yr %in% years
    if (!any(keep_y)) {
      return(NULL)
    }
    idx <- idx[keep_y]
    yr <- yr[keep_y]
  }
  scale <- .persons_per_thousand()
  male <- as.numeric(raw[["PopMale"]][idx]) * scale
  female <- as.numeric(raw[["PopFemale"]][idx]) * scale
  ok_m <- is.finite(male) & male > 0
  ok_f <- is.finite(female) & female > 0
  has_any <- ok_m | ok_f
  if (!any(has_any)) {
    return(NULL)
  }
  if (!all(has_any)) {
    idx <- idx[has_any]
    yr <- yr[has_any]
    male <- male[has_any]
    female <- female[has_any]
    ok_m <- ok_m[has_any]
    ok_f <- ok_f[has_any]
  }
  iso_v <- as.character(raw[["ISO3_code"]][idx])
  pol <- .wpp_resolve_polity_vec(iso_v, yr, polity_resolution)

  unmapped <- is.na(pol)
  if (any(unmapped)) {
    codes <- sort(unique(iso_v[unmapped]))
    n_cur <- length(yr)
    m_clean <- numeric(n_cur)
    m_clean[ok_m] <- male[ok_m]
    f_clean <- numeric(n_cur)
    f_clean[ok_f] <- female[ok_f]
    tot_unmapped <- sum(m_clean[unmapped]) + sum(f_clean[unmapped])
    tot_all <- sum(m_clean) + sum(f_clean)
    share <- tot_unmapped / tot_all
    cli::cli_inform(c(
      i = "Dropped {length(codes)} WPP ISO3 code{?s} with no
           {.field polity_code}: {.val {codes}}.",
      i = "{round(100 * share, 2)}% of the population in range."
    ))
    keep_m <- !unmapped
    if (!any(keep_m)) {
      return(NULL)
    }
    idx <- idx[keep_m]
    yr <- yr[keep_m]
    iso_v <- iso_v[keep_m]
    pol <- pol[keep_m]
    male <- male[keep_m]
    female <- female[keep_m]
    ok_m <- ok_m[keep_m]
    ok_f <- ok_f[keep_m]
  }
  list(
    idx = idx,
    year = yr,
    polity_code = pol,
    iso3c = iso_v,
    male = male,
    female = female,
    ok_m = ok_m,
    ok_f = ok_f
  )
}

# WPP publishes population in thousands, male and female in separate columns,
# and mixes country rows with regional and income-group aggregates. Keep only
# Country/Area rows carrying an ISO3 code, then pivot the two sex columns long.
.wpp_parse <- function(
  raw,
  years,
  polity_resolution = c("crosswalk", "polities")
) {
  polity_resolution <- rlang::arg_match(polity_resolution)
  ext <- .wpp_extract_raw(raw, years, polity_resolution)
  if (is.null(ext)) {
    return(whep_carry_access(.wpp_empty_age_sex(), raw))
  }
  idx <- ext$idx
  age_start <- as.integer(raw[["AgeGrpStart"]][idx])
  # The open-ended top group carries a negative or missing span; it is one
  # year of age for weighting purposes, and the requirement is flat across
  # adult ages anyway.
  age_span <- as.integer(raw[["AgeGrpSpan"]][idx])
  bad_span <- is.na(age_span) | age_span < 1L
  if (any(bad_span)) {
    age_span[bad_span] <- 1L
  }

  n <- length(idx)
  odd <- seq.int(1L, 2L * n, by = 2L)
  pop_all <- numeric(2L * n)
  pop_all[odd] <- ext$male
  pop_all[odd + 1L] <- ext$female
  if (all(ext$ok_m) && all(ext$ok_f)) {
    rep_i <- rep(seq_len(n), each = 2L)
    out <- tibble::new_tibble(
      list(
        year = ext$year[rep_i],
        polity_code = ext$polity_code[rep_i],
        iso3c = ext$iso3c[rep_i],
        age_start = age_start[rep_i],
        age_span = age_span[rep_i],
        sex = rep(c("m", "f"), times = n),
        population = pop_all
      ),
      nrow = 2L * n
    )
    return(whep_carry_access(out, raw))
  }
  keep_i <- logical(2L * n)
  keep_i[odd] <- ext$ok_m
  keep_i[odd + 1L] <- ext$ok_f
  pos <- which(keep_i)
  src <- (pos + 1L) %/% 2L
  sex <- ifelse(pos %% 2L == 1L, "m", "f")
  out <- tibble::new_tibble(
    list(
      year = ext$year[src],
      polity_code = ext$polity_code[src],
      iso3c = ext$iso3c[src],
      age_start = age_start[src],
      age_span = age_span[src],
      sex = sex,
      population = pop_all[pos]
    ),
    nrow = length(pos)
  )
  whep_carry_access(out, raw)
}

.wpp_parse_total <- function(raw, years, polity_resolution) {
  ext <- .wpp_extract_raw(raw, years, polity_resolution)
  if (is.null(ext)) {
    return(whep_carry_access(.wpp_empty_total(), raw))
  }
  n <- length(ext$year)
  pop_row <- if (all(ext$ok_m) && all(ext$ok_f)) {
    ext$male + ext$female
  } else {
    m_v <- numeric(n)
    m_v[ext$ok_m] <- ext$male[ext$ok_m]
    f_v <- numeric(n)
    f_v[ext$ok_f] <- ext$female[ext$ok_f]
    m_v + f_v
  }
  agg <- data.table::setDT(list(
    year = ext$year,
    polity_code = ext$polity_code,
    iso3c = ext$iso3c,
    population = pop_row
  ))[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "iso3c"),
    .SDcols = "population"
  ]
  out <- tibble::new_tibble(
    list(
      year = agg$year,
      polity_code = agg$polity_code,
      iso3c = agg$iso3c,
      population = agg$population
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, raw)
}

# Boundary-1 WPP `(iso3c, year)` -> `polity_code` resolution (#1674, #933).
# Resolves once per unique `(iso3c, year)` pair via the pre-split bridge and
# `.ensure_polity_key()`. Under `polity_resolution = "polities"`, any ISO3
# still unmapped by `polity_area_crosswalk` (such as `XKX`, `BES`, `SXM`,
# `GGY`, `IMN`, `JEY`) falls back directly to `whep::polities` by `iso3_code`.
.wpp_resolve_polity_vec <- function(iso3c, year, polity_resolution) {
  u_iso <- unique(iso3c)
  u_yr <- unique(year)
  n_yr <- length(u_yr)
  n_grid <- as.double(length(u_iso)) * as.double(n_yr)
  use_int <- n_grid <= 2e9
  key <- if (use_int) {
    (data.table::chmatch(iso3c, u_iso) - 1L) * n_yr + match(year, u_yr)
  } else {
    paste(iso3c, year, sep = "\r")
  }
  u_key <- unique(key)
  first_pos <- match(u_key, key)
  p_iso <- iso3c[first_pos]
  p_yr <- year[first_pos]
  pairs <- tibble::new_tibble(
    list(
      iso3c = p_iso,
      year = p_yr,
      area_code = .iso3c_year_to_area_code(
        p_iso,
        p_yr,
        collapse_pre_split = TRUE
      )
    ),
    nrow = length(u_key)
  ) |>
    .ensure_polity_key()
  pol_u <- pairs$polity_code
  if (polity_resolution == "polities") {
    miss <- is.na(pol_u)
    if (any(miss)) {
      pol_u[miss] <- .ri3_resolve_iso3_year_polity(p_iso[miss], p_yr[miss])
    }
  }
  if (use_int && n_grid <= 5e6) {
    lut <- rep(NA_character_, as.integer(n_grid))
    lut[u_key] <- pol_u
    return(lut[key])
  }
  pol_u[match(key, u_key)]
}

.wpp_resolve_polity <- function(
  parsed,
  polity_resolution = c("crosswalk", "polities")
) {
  polity_resolution <- rlang::arg_match(polity_resolution)
  if (nrow(parsed) == 0L) {
    return(dplyr::mutate(
      parsed,
      polity_code = character()
    ))
  }
  base <- if (data.table::is.data.table(parsed)) {
    data.table::copy(parsed)
  } else {
    parsed
  }
  cols <- as.list(base)
  cols$polity_code <- .wpp_resolve_polity_vec(
    cols$iso3c,
    cols$year,
    polity_resolution
  )
  out <- tibble::new_tibble(cols, nrow = nrow(parsed))
  whep_carry_access(out, parsed)
}

# An ISO3 code the crosswalk does not resolve to a polity keeps a row with a
# missing `polity_code`, which is worse than no row: downstream builders would
# group it onto NA and join nothing. Drop it, and name what went, the same way
# read_population() names its own unresolved codes.
.wpp_drop_unmapped <- function(parsed) {
  unmapped <- is.na(parsed$polity_code)
  if (!any(unmapped)) {
    return(parsed)
  }
  codes <- sort(unique(parsed$iso3c[unmapped]))
  share <- sum(parsed$population[unmapped]) / sum(parsed$population)
  cli::cli_inform(c(
    i = "Dropped {length(codes)} WPP ISO3 code{?s} with no
         {.field polity_code}: {.val {codes}}.",
    i = "{round(100 * share, 2)}% of the population in range."
  ))
  keep <- which(!unmapped)
  base <- if (data.table::is.data.table(parsed)) {
    data.table::copy(parsed)
  } else {
    parsed
  }
  cols <- lapply(as.list(base), `[`, keep)
  out <- tibble::new_tibble(cols, nrow = length(keep))
  whep_carry_access(out, parsed)
}

.wpp_totals <- function(parsed) {
  keyed <- .ensure_polity_key(parsed)
  if (nrow(keyed) == 0L) {
    return(whep_carry_access(.wpp_empty_total(), parsed))
  }
  agg <- data.table::setDT(list(
    year = keyed$year,
    polity_code = keyed$polity_code,
    iso3c = keyed$iso3c,
    population = as.double(keyed$population)
  ))[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "iso3c"),
    .SDcols = "population"
  ]
  out <- tibble::new_tibble(
    list(
      year = agg$year,
      polity_code = agg$polity_code,
      iso3c = agg$iso3c,
      population = agg$population
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, parsed)
}
