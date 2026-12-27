# One-shot multi-variable scorecard. Runs every variable's deterministic check
# against its pinned ground truth + the cached WHEP production, and prints a
# combined per-variable summary. This is the "sweep all variables" entry point;
# growing ground truth (subnational research, new GT) is done separately by the
# workflows.
#
# Usage: Rscript validation/validate_all.R   (respects VAL_YEAR_MIN/MAX)

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".")
    library(dplyr)
  })
  source("validation/validate.R")
  source("validation/variables.R")
}

# Scorecard arithmetic for the seam-gate row (#1000/T34-6). `n_gate_failures`
# is the tier A/B/C pass-rate; `n_moved` is `admin_seam_gate.R`'s OWN baseline
# tripwire (validation/admin_seam_gate.R, ~line 527: it `cli_abort()`s the
# whole script when a recorded row moved, whatever the tier gates say). A run
# whose baseline moved has therefore already failed the script that produced
# these numbers, so folding only `n_gate_failures` into the scorecard's `flag`
# column let it read green while `admin_seam_gate.R` exited non-zero -- the
# moved baseline was demoted to free text nobody scans. `flag` is the union of
# both signals so a moved baseline always shows up as a flag, not a footnote.
.asg_scorecard_flag <- function(n_gate_failures, n_moved) {
  vals <- c(as.numeric(n_gate_failures), as.numeric(n_moved))
  if (all(is.na(vals))) {
    return(NA_real_)
  }
  sum(vals, na.rm = TRUE)
}

.asg_ok_count <- function(n_gates, flag) {
  if (is.na(n_gates) || is.na(flag)) {
    return(NA_real_)
  }
  pmax(0, as.numeric(n_gates) - as.numeric(flag))
}

.format_asg_note <- function(n_seams, n_seam_kinds, n_gate_failures, n_moved) {
  sprintf(
    paste0(
      "seam continuity over %.0f seam(s) of %.0f kind(s); ",
      "%.0f gate failure(s), %.0f recorded row(s) moved"
    ),
    as.numeric(n_seams),
    as.numeric(n_seam_kinds),
    as.numeric(n_gate_failures),
    as.numeric(n_moved)
  )
}

# `flag` is the union of three signals, for the reason the seam-gate row
# above states: the pilot exits non-zero on a moved anchor and on a moved
# recorded row, and neither would show in a gate-failure count alone. The
# anchor is the load-bearing one -- it is the hand-computed Hokkaido number
# the whole leg exists to reproduce -- so `anchor_ok = 0` must flag even when
# every recorded row still matches.
.jp_scorecard_flag <- function(n_gate_failures, n_failed, anchor_ok) {
  anchor_fail <- if (is.na(anchor_ok)) NA_real_ else 1 - as.numeric(anchor_ok)
  vals <- c(as.numeric(n_gate_failures), as.numeric(n_failed), anchor_fail)
  if (all(is.na(vals))) {
    return(NA_real_)
  }
  sum(vals, na.rm = TRUE)
}

# Runs on every `source()` of this file, cache or no cache: a moved baseline
# or moved anchor must inflate the scorecard flag even when every tier gate
# passed, so the invariants stay pinned outside env-var-gated blocks.
stopifnot(
  "a moved seam-gate baseline must inflate the scorecard flag, not just the
   free-text note" = .asg_scorecard_flag(n_gate_failures = 0, n_moved = 3) > 0,
  "a moved Japan anchor must inflate the scorecard flag, not just the
   free-text note" = .jp_scorecard_flag(0, 0, 0L) > 0
)

# Anchored METRIC key=value parser: matches only at start or after whitespace so
# `n_groups` never matches inside `n_prescan_groups`, supports scientific
# notation and signed numbers, and returns NA_real_ quietly when absent or "NA".
.parse_metric_num <- function(metric_line, key) {
  if (length(metric_line) != 1L || is.na(metric_line) || !nzchar(metric_line)) {
    return(NA_real_)
  }
  esc <- gsub("([][{}()+*^$.|?\\\\])", "\\\\\\1", key)
  pat <- paste0("(?:^|[[:space:]])", esc, "=([^[:space:]]+)")
  m <- regexec(pat, metric_line, perl = TRUE)
  hit <- regmatches(metric_line, m)[[1L]]
  if (length(hit) < 2L) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(hit[[2L]]))
}

.read_json_tibble <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }
  parsed <- jsonlite::fromJSON(path)
  if (length(parsed) == 0L) {
    return(NULL)
  }
  tibble::as_tibble(parsed)
}

.score_occ_range <- function(df) {
  m2 <- as.numeric(df$whep_value) * 10
  lo <- as.numeric(df$lo)
  hi <- as.numeric(df$hi)
  in_range <- is.finite(m2) &
    is.finite(lo) &
    is.finite(hi) &
    m2 >= lo &
    m2 <= hi
  list(n = nrow(df), ok = sum(in_range), flag = sum(!in_range))
}

.score_bound_ceiling <- function(df, mult = 1.2) {
  w <- as.numeric(df$whep_value)
  ceil <- as.numeric(df$ceiling)
  within <- is.finite(w) & is.finite(ceil) & ceil > 0 & w <= ceil * mult
  list(n = nrow(df), ok = sum(within), flag = sum(!within))
}

.score_ratio_tol <- function(df, tol) {
  w <- as.numeric(df$whep_value)
  gt <- as.numeric(df$gt)
  ok <- is.finite(w) &
    is.finite(gt) &
    ((w == 0 & gt == 0) | (gt != 0 & abs(w / gt - 1) <= tol))
  list(n = nrow(df), ok = sum(ok), flag = sum(!ok))
}

.run_val_script <- function(args) {
  suppressWarnings(tryCatch(
    system2("Rscript", args, stdout = TRUE, stderr = FALSE),
    error = function(e) {
      out <- character(0)
      attr(out, "status") <- 1L
      out
    }
  ))
}

# Scorecard arithmetic for `temp_grassland_6633.R`: `n_failed` counts failed
# modelled concepts (default 3: `cbs_3002`, `green_fodder`, `green_on_3002`),
# NOT individual country-year pairs (`n_official_3002`). Keep `n_checked`, `ok`
# and `flag` in the same concept unit and carry the official pair count in the
# free-text note.
.score_temp_grassland <- function(tg_metric, n_concepts = 3L) {
  if (length(tg_metric) != 1L) {
    return(list(
      n = NA_real_,
      ok = NA_real_,
      flag = NA_real_,
      note = "no METRIC line reported"
    ))
  }
  tg_num <- function(key) .parse_metric_num(tg_metric, key)
  parsed_concepts <- tg_num("n_concepts")
  n_checked <- if (is.finite(parsed_concepts)) {
    parsed_concepts
  } else {
    as.numeric(n_concepts)
  }
  n_failed <- tg_num("n_failed")
  ok <- if (is.finite(n_checked) && is.finite(n_failed)) {
    pmax(0, n_checked - n_failed)
  } else {
    NA_real_
  }
  list(
    n = n_checked,
    ok = ok,
    flag = n_failed,
    note = sprintf(
      paste0(
        "%.0f official CBS 3002 pairs; CBS 3002 / FAO 6633 = %.2f, ",
        "whole green-fodder group = %.2f"
      ),
      tg_num("n_official_3002"),
      tg_num("sum_ratio_3002"),
      tg_num("sum_ratio_green_on_3002")
    )
  )
}

# Scorecard reporting for `spatialize_grid_vintage.R`. Distinguish the four
# actual outcomes so a crash / non-zero exit when the cache exists is flagged
# explicitly as an error rather than misreported as "not run: no cached
# year-aware grid".
.score_grid_vintage <- function(cache_exists, gv_out = character(0)) {
  if (!isTRUE(cache_exists)) {
    return(list(
      n = NA_real_,
      ok = NA_real_,
      flag = NA_real_,
      note = paste0(
        "not run: no cached year-aware grid ",
        "(run `Rscript validation/spatialize_grid_vintage.R` once)"
      )
    ))
  }
  status <- attr(gv_out, "status")
  gv_metric <- grep("^METRIC", gv_out, value = TRUE)
  failed_exit <- !is.null(status) && !identical(as.integer(status), 0L)
  if (failed_exit) {
    suffix <- if (length(gv_metric) == 0L) " (no METRIC line)" else ""
    return(list(
      n = NA_real_,
      ok = 0,
      flag = 1,
      note = sprintf(
        "error: spatialize_grid_vintage.R exited with status %d%s",
        as.integer(status),
        suffix
      )
    ))
  }
  if (length(gv_metric) != 1L) {
    msg <- if (length(gv_metric) == 0L) {
      "error: spatialize_grid_vintage.R produced no METRIC line"
    } else {
      sprintf(
        "error: spatialize_grid_vintage.R produced %d METRIC lines",
        length(gv_metric)
      )
    }
    return(list(n = NA_real_, ok = 0, flag = 1, note = msg))
  }
  if (
    grepl(
      "(?:^|[[:space:]])status=skipped(?:$|[[:space:]])",
      gv_metric,
      perl = TRUE
    )
  ) {
    m_reason <- regexec(
      "(?:^|[[:space:]])reason=([^[:space:]]+)",
      gv_metric,
      perl = TRUE
    )
    hit <- regmatches(gv_metric, m_reason)[[1L]]
    reason <- if (length(hit) >= 2L) hit[[2L]] else "unknown"
    return(list(
      n = NA_real_,
      ok = NA_real_,
      flag = NA_real_,
      note = sprintf("skipped: spatialize_grid_vintage.R (%s)", reason)
    ))
  }
  gv_num <- function(key) .parse_metric_num(gv_metric, key)
  list(
    n = gv_num("n_years"),
    ok = NA_real_,
    flag = NA_real_,
    note = sprintf(
      paste0(
        "measurement, not a gate: %.0f cell(s) of the 2015 snapshot absent ",
        "from the year-aware grid in 1851; worst cropland loss %.2f%% at ",
        "%.0f; %.0f engine year(s)"
      ),
      gv_num("n_cells_absent_1851"),
      gv_num("cropland_loss_pct_max"),
      gv_num("at_year"),
      gv_num("n_engine_years")
    )
  )
}

main <- function() {
  year_min <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MIN", "1970")))
  year_max <- suppressWarnings(as.integer(Sys.getenv("VAL_YEAR_MAX", "2010")))
  if (is.na(year_min) || is.na(year_max) || year_min > year_max) {
    cli::cli_abort("Invalid VAL_YEAR_MIN / VAL_YEAR_MAX window.")
  }
  bench_years <- c(1990L, 2000L, 2010L)

  # The scorecard accumulates across ~15 independent checks, so `add()` has to
  # reach outside itself. It writes into a named environment rather than using
  # `<<-`: the target is then stated at the call site instead of resolved by
  # whichever frame happens to hold a `scorecard` binding, and it is what
  # `assignment_linter` asks for.
  scores <- new.env(parent = emptyenv())
  scores$rows <- list()
  add <- function(variable, archetype, n, ok, flag, note) {
    scores$rows[[length(scores$rows) + 1L]] <- tibble::tibble(
      variable = as.character(variable),
      archetype = as.character(archetype),
      n_checked = as.numeric(n),
      ok = as.numeric(ok),
      flag = as.numeric(flag),
      note = as.character(note)
    )
    invisible()
  }
  print_scorecard <- function() {
    cat("\n=== WHEP validation scorecard ===\n")
    tbl <- if (length(scores$rows) == 0L) {
      tibble::tibble(
        variable = character(),
        archetype = character(),
        n_checked = numeric(),
        ok = numeric(),
        flag = numeric(),
        note = character()
      )
    } else {
      dplyr::bind_rows(scores$rows)
    }
    print(tbl, n = Inf, width = Inf)
  }

  # 0. LPJmL-derived input pins (contract + invariant + baseline) -------------
  # First, and above the production-cache abort below, on purpose. Every other
  # check in this sweep scores WHEP against an external statistic -- FAOSTAT,
  # GAEZ, MapSPAM, USDA PSD -- and none of them reads an LPJmL pin, so a pin
  # swap that moves every downstream SOC number passes the whole scorecard
  # silently. That is #559, and the check is needed loudest exactly when the
  # pins have just been repointed: the moment a checkout is most likely to be
  # fresh and to hold no production cache at all. Placed after the abort below,
  # it would never run then.
  pins_out <- .run_val_script("validation/lpjml_pins.R")
  pins_metric <- grep("^METRIC", pins_out, value = TRUE)
  if (length(pins_metric) == 1L) {
    pin_num <- function(key) .parse_metric_num(pins_metric, key)
    # Echoed, not merely scored: the per-pin detail says WHICH pin moved and by
    # how much, and the abort below can end the run before the scorecard prints.
    cat(grep("^METRIC", pins_out, value = TRUE, invert = TRUE), sep = "\n")
    add(
      "lpjml_pins",
      "contract",
      pin_num("pins_checked"),
      pin_num("pins_ok"),
      pin_num("pins_checked") - pin_num("pins_ok"),
      "LPJmL-derived input pins vs recorded contract and baseline (#559)"
    )
  } else {
    add(
      "lpjml_pins",
      "contract",
      NA,
      NA,
      NA,
      "no METRIC line; needs the pins board (validation/lpjml_pins.R)"
    )
  }

  # 0b. Packaged coefficients vs their upstream workbooks --------------------
  # Also above the abort, and for the same reason as section 0: this reads an
  # artifact outside the repository, so it is the one check a fresh checkout
  # most needs and the one the test suite is forbidden to make (#490).
  #
  # `test_data_raw_freshness.R` proves each data/*.rda matches its builder from
  # the inputs IN the repo. It cannot see a CSV and an .rda that agree with
  # each other and are both stale against a workbook in another repository,
  # which is what #524 found: 92 changed cells sat unreported for four months.
  coef_out <- .run_val_script("validation/upstream_coefs.R")
  coef_metric <- grep("^METRIC", coef_out, value = TRUE)
  if (length(coef_metric) == 1L) {
    coef_num <- function(key) .parse_metric_num(coef_metric, key)
    cat(grep("^METRIC", coef_out, value = TRUE, invert = TRUE), sep = "\n")
    add(
      "upstream_coefs",
      "contract",
      coef_num("sources_checked"),
      coef_num("sources_ok"),
      coef_num("drifted") + coef_num("unavailable"),
      "packaged coefficient tables vs their upstream workbooks (#524)"
    )
  } else {
    add(
      "upstream_coefs",
      "contract",
      NA,
      NA,
      NA,
      "no METRIC line; see validation/upstream_coefs.R"
    )
  }

  # The production build is NOT triggered here on purpose: it takes minutes to
  # hours and reads pins, which is not something a validation sweep should
  # start without being asked. But a bare readRDS() on a missing cache dies
  # inside gzfile() naming only a path, which reads as corruption rather than
  # as setup not done -- so say which it is.
  production_cache <- sprintf(
    ".whep_cache/primary_prod_%d_%d.rds",
    year_min,
    year_max
  )
  if (!file.exists(production_cache)) {
    print_scorecard()
    cli::cli_abort(c(
      "No cached WHEP production at {.path {production_cache}}.",
      i = "{.path .whep_cache/} is gitignored, so a fresh checkout has none.",
      i = "Build it once with {.code Rscript validation/rank_countries.R}, or
           set {.envvar VAL_YEAR_MIN}/{.envvar VAL_YEAR_MAX} to a window you
           have."
    ))
  }
  production <- readRDS(production_cache)
  lookups <- whep_validation_lookups()

  # 1. stability (internal) --------------------------------------------------
  stab <- .run_val_script("validation/stability.R")
  stab_metric <- grep("^METRIC", stab, value = TRUE)
  if (length(stab_metric) == 1L) {
    n_disc <- .parse_metric_num(stab_metric, "n_discontinuities")
    add(
      "stability",
      "internal",
      NA,
      NA,
      n_disc,
      "year-over-year discontinuities (candidates)"
    )
  } else {
    add("stability", "internal", NA, NA, NA, "no METRIC line reported")
  }

  # 1b. year scoping (internal) ----------------------------------------------
  # `build_x(years = Y)` must equal the full-range build filtered to Y. Three
  # violations shipped green on CI (#623, #625, #570) because no automated
  # check compared the two; this is that check (#631). It shells out once per
  # layer so the session build cache never holds the full production AND the
  # full CBS at once.
  #
  # Each layer needs the full build, which is the very thing this sweep refuses
  # to start unasked (see the note above). So a layer runs only when its cached
  # full build is already on disk, or when VAL_SCOPING_LAYERS names it.
  scoping_caches <- c(
    production = ".whep_cache/scoping_full_production.rds",
    wide_cbs = ".whep_cache/scoping_full_wide_cbs.rds"
  )
  scoping_forced <- trimws(strsplit(
    Sys.getenv("VAL_SCOPING_LAYERS", ""),
    ","
  )[[1L]])
  scoping_forced <- scoping_forced[nzchar(scoping_forced)]
  score_scoping <- function(layer) {
    variable <- paste0("year_scoping_", layer)
    if (!layer %in% scoping_forced && !file.exists(scoping_caches[[layer]])) {
      return(add(
        variable,
        "internal",
        NA,
        NA,
        NA,
        sprintf(
          "not run: no %s, and not in VAL_SCOPING_LAYERS",
          scoping_caches[[layer]]
        )
      ))
    }
    out <- .run_val_script(c(
      "validation/year_scoping.R",
      layer,
      Sys.getenv("VAL_SCOPING_YEAR", "2010")
    ))
    metric <- grep("^METRIC", out, value = TRUE)
    if (length(metric) != 1L) {
      return(add(variable, "internal", NA, NA, NA, "no METRIC line reported"))
    }
    num <- function(key) .parse_metric_num(metric, key)
    add(
      variable,
      "internal",
      num("units"),
      num("units") - num("failing"),
      num("failing"),
      sprintf(
        "scoped vs full-range: %.0f keys only in full, max rel total %.2e",
        num("keys_only_full"),
        num("max_rel_total")
      )
    )
  }
  purrr::walk(names(scoping_caches), score_scoping)

  # 1c. temporary grassland vs FAO 6633 (external) ---------------------------
  # Modelled CBS 3002 against FAOSTAT RL item 6633, official (flag "A") rows
  # only. Like the scoping layers it needs a production build, so it runs only
  # when its cache already exists or VAL_TG_FORCE is set -- the sweep does not
  # start a multi-minute build unasked.
  tg_cache <- sprintf(
    ".whep_cache/temp_grassland_ha_%s_%s.rds",
    Sys.getenv("VAL_TG_YEAR_MIN", "2001"),
    Sys.getenv("VAL_TG_YEAR_MAX", "2023")
  )
  if (!nzchar(Sys.getenv("VAL_TG_FORCE")) && !file.exists(tg_cache)) {
    add(
      "temp_grassland_6633",
      "external",
      NA,
      NA,
      NA,
      sprintf("not run: no %s, and VAL_TG_FORCE unset", tg_cache)
    )
  } else {
    tg_out <- .run_val_script("validation/temp_grassland_6633.R")
    tg_metric <- grep("^METRIC", tg_out, value = TRUE)
    tg_s <- .score_temp_grassland(tg_metric)
    add(
      "temp_grassland_6633",
      "external",
      tg_s$n,
      tg_s$ok,
      tg_s$flag,
      tg_s$note
    )
  }

  # 2. production (external, vs pinned subnational findings) -----------------
  fin_files <- list.files(
    "validation/cache/findings",
    pattern = "\\.json$",
    full.names = TRUE
  )
  if (length(fin_files) > 0L) {
    fin_list <- purrr::compact(purrr::map(fin_files, .read_json_tibble))
    if (length(fin_list) > 0L) {
      fin <- dplyr::bind_rows(fin_list)
      for (col in c("source", "url", "basis")) {
        if (!rlang::has_name(fin, col)) {
          fin[[col]] <- rep(NA_character_, nrow(fin))
        }
      }
      probe_ids <- .make_unique_probe_ids(sprintf(
        "sub-%s-%s-%d",
        fin$country_iso3,
        tolower(fin$crop),
        suppressWarnings(as.integer(fin$year))
      ))
      probes <- fin |>
        dplyr::transmute(
          probe_id = probe_ids,
          pool = "subnational",
          layer = "production",
          area_iso3 = .data$country_iso3,
          item_name = .data$crop,
          year = suppressWarnings(as.integer(.data$year)),
          element = NA_character_,
          unit = "tonnes"
        )
      corpus <- fin |>
        dplyr::transmute(
          probe_id = probe_ids,
          gt_value = suppressWarnings(as.numeric(.data$value)),
          gt_unit = .data$unit,
          source = as.character(.data$source),
          url = as.character(.data$url),
          definition = as.character(.data$basis),
          tolerance_pct = 10,
          confidence = "medium"
        )
      v <- run_validation(
        probes,
        list(production = production),
        corpus,
        lookups
      )
      add(
        "production",
        "external",
        nrow(v),
        sum(v$verdict == "pass", na.rm = TRUE),
        sum(v$verdict %in% c("flag_high", "flag_low")),
        "subnational-summed national totals (NASS/IBGE/BPS/SEDAC)"
      )
    }
  }

  # 2b. production vs USDA FAS PSD (external, independent of FAOSTAT) --------
  psd_path <- "validation/cache/ground_truth/production_psd.json"
  psd <- .read_json_tibble(psd_path)
  if (!is.null(psd)) {
    for (col in c("source", "url", "basis")) {
      if (!rlang::has_name(psd, col)) {
        psd[[col]] <- rep(NA_character_, nrow(psd))
      }
    }
    p2_ids <- .make_unique_probe_ids(sprintf(
      "psd-%s-%s-%d",
      psd$area_iso3,
      tolower(psd$crop),
      suppressWarnings(as.integer(psd$year))
    ))
    p2 <- psd |>
      dplyr::transmute(
        probe_id = p2_ids,
        pool = "psd",
        layer = "production",
        area_iso3 = .data$area_iso3,
        item_name = .data$crop,
        year = suppressWarnings(as.integer(.data$year)),
        element = NA_character_,
        unit = "tonnes"
      )
    c2 <- psd |>
      dplyr::transmute(
        probe_id = p2_ids,
        gt_value = suppressWarnings(as.numeric(.data$gt_value)),
        gt_unit = .data$gt_unit,
        source = as.character(.data$source),
        url = as.character(.data$url),
        definition = as.character(.data$basis),
        tolerance_pct = 8,
        confidence = "high"
      )
    vp <- run_validation(p2, list(production = production), c2, lookups)
    add(
      "production_psd",
      "external",
      nrow(vp),
      sum(vp$verdict == "pass", na.rm = TRUE),
      sum(vp$verdict %in% c("flag_high", "flag_low")),
      "WHEP vs USDA FAS PSD (independent of FAOSTAT)"
    )
  }

  # 3. occupation + land_per_tonne (external, vs LCA literature) -------------
  occ_path <- "validation/cache/ground_truth/occupation.json"
  occ_raw <- .read_json_tibble(occ_path)
  if (is.null(occ_raw)) {
    cli::cli_warn(c(
      "Skipping occupation and land_per_tonne: no ground truth at
       {.path {occ_path}}.",
      i = "{.path validation/cache/} is gitignored, so a fresh clone has none;
           see {.file validation/README.md}."
    ))
  } else {
    occ_gt <- occ_raw |>
      dplyr::transmute(
        item_cbs_code = suppressWarnings(as.integer(.data$item_cbs_code)),
        lit = as.numeric(.data$gt_value),
        lo = as.numeric(.data$gt_low),
        hi = as.numeric(.data$gt_high)
      )
    score_occ <- function(extractor, label) {
      w <- extractor(production, bench_years) |>
        dplyr::inner_join(occ_gt, by = "item_cbs_code", na_matches = "never")
      s <- .score_occ_range(w)
      add(
        label,
        "external",
        s$n,
        s$ok,
        s$flag,
        "ha-yr/t vs Poore & Nemecek 2018 range (m2*yr/kg)"
      )
    }
    score_occ(extract_occupation_intensity, "occupation")
    score_occ(extract_land_per_tonne, "land_per_tonne")
  }

  # 4. cropping_intensity (bound, vs GAEZ potential) -------------------------
  gaez_path <- "validation/cache/ground_truth/cropping_intensity.json"
  gz_raw <- .read_json_tibble(gaez_path)
  if (!is.null(gz_raw)) {
    gz <- gz_raw |>
      dplyr::transmute(
        area_code = suppressWarnings(as.integer(.data$area_code)),
        ceiling = as.numeric(.data$gt_value)
      )
    ci <- extract_cropping_intensity(production, bench_years) |>
      dplyr::inner_join(gz, by = "area_code", na_matches = "never")
    s_ci <- .score_bound_ceiling(ci, mult = 1.2)
    add(
      "cropping_intensity",
      "bound",
      s_ci$n,
      s_ci$ok,
      s_ci$flag,
      "observed harvested/physical <= GAEZ potential ceiling"
    )
  }

  # 4b. cropping_intensity OBSERVED (vs MapSPAM, if the GT has been built) ---
  spam_path <- "validation/cache/ground_truth/cropping_intensity_spam.json"
  sp_raw <- .read_json_tibble(spam_path)
  if (!is.null(sp_raw)) {
    sp <- sp_raw |>
      dplyr::transmute(
        area_code = suppressWarnings(as.integer(.data$area_code)),
        item_cbs_code = suppressWarnings(as.integer(.data$item_cbs_code)),
        gt = as.numeric(.data$gt_value)
      )
    co <- extract_cropping_intensity(production, 2010L) |>
      dplyr::inner_join(
        sp,
        by = c("area_code", "item_cbs_code"),
        na_matches = "never"
      )
    s_co <- .score_ratio_tol(co, tol = 0.25)
    add(
      "cropping_intensity_obs",
      "external",
      s_co$n,
      s_co$ok,
      s_co$flag,
      "WHEP observed intensity vs MapSPAM observed (harvested/physical)"
    )
  }

  # 5. cycle_length (parameter, vs GGCMI growing-season length) --------------
  cyc_path <- "validation/cache/ground_truth/cycle_length.json"
  cg_raw <- .read_json_tibble(cyc_path)
  if (!is.null(cg_raw)) {
    cg <- cg_raw |>
      dplyr::transmute(
        item_cbs_code = suppressWarnings(as.integer(.data$item_cbs_code)),
        gt = as.numeric(.data$gt_value)
      )
    cc <- extract_cycle_length() |>
      dplyr::inner_join(cg, by = "item_cbs_code", na_matches = "never")
    s_cc <- .score_ratio_tol(cc, tol = 0.30)
    add(
      "cycle_length",
      "parameter",
      s_cc$n,
      s_cc$ok,
      s_cc$flag,
      "WHEP MIRCA cycle vs GGCMI growing-season length (months)"
    )
  } else {
    add(
      "cycle_length",
      "parameter",
      nrow(extract_cycle_length()),
      NA,
      NA,
      "GT not pinned"
    )
  }

  # N. nourishment axis, per item (external, vs FAOSTAT FBS protein) ---------
  # Scored on the PER-ITEM disagreement, not the Grand Total: the axis's net
  # excess is small because item errors cancel, so a net-only check reads as
  # accurate while individual items are tens of percent out (#500).
  nour <- .run_val_script(c(
    "validation/nourishment_axis.R",
    Sys.getenv("VAL_YEAR", "2010")
  ))
  nour_metric <- grep("^METRIC", nour, value = TRUE)
  if (length(nour_metric) == 1L) {
    num <- function(key) .parse_metric_num(nour_metric, key)
    add(
      "nourishment_axis",
      "per_item",
      num("items_compared"),
      num("items_compared") - num("items_off_10pct"),
      num("items_off_10pct"),
      sprintf(
        "items within 10%% of FBS protein; net ratio %.3f hides a %.0fx
         cancellation",
        num("net_ratio"),
        num("cancellation")
      )
    )
  } else {
    add(
      "nourishment_axis",
      "per_item",
      NA,
      NA,
      NA,
      "needs the CBS build and the faostat-fbs-new pin"
    )
  }

  # D. atmospheric N deposition vs EMEP MSC-W (external) ---------------------
  # HaNi against the European chemical transport model, per country and per
  # year. Like the scoping and temporary-grassland layers it is opt-in: its
  # first run downloads ~2.3 GB of EMEP NetCDF and reads the whole global HaNi
  # grid, which is not something a sweep should start unasked. It runs when
  # the HaNi aggregate is already cached, or when VAL_ND_FORCE is set.
  nd_years <- c(
    Sys.getenv("VAL_ND_YEAR_MIN", "1990"),
    Sys.getenv("VAL_ND_YEAR_MAX", "2019")
  )
  nd_cache <- sprintf(
    "validation/cache/hani_deposition_%s_%s.rds",
    nd_years[[1L]],
    nd_years[[2L]]
  )
  if (!nzchar(Sys.getenv("VAL_ND_FORCE")) && !file.exists(nd_cache)) {
    add(
      "n_deposition_emep",
      "external",
      NA,
      NA,
      NA,
      sprintf("not run: no %s, and VAL_ND_FORCE unset", nd_cache)
    )
  } else {
    nd_out <- .run_val_script(c("validation/n_deposition_emep.R", nd_years))
    nd_metric <- grep("^METRIC", nd_out, value = TRUE)
    if (length(nd_metric) != 1L) {
      add(
        "n_deposition_emep",
        "external",
        NA,
        NA,
        NA,
        "no METRIC line reported"
      )
    } else {
      nd_num <- function(key) .parse_metric_num(nd_metric, key)
      add(
        "n_deposition_emep",
        "external",
        nd_num("n_cells"),
        NA,
        nd_num("cum_gap_tg"),
        sprintf(
          "HaNi/EMEP %.3f at %s -> %.3f at %s; HaNi %+.0f%% vs EMEP %+.0f%%",
          nd_num("ratio_first"),
          nd_years[[1L]],
          nd_num("ratio_last"),
          nd_years[[2L]],
          nd_num("hani_change_pct"),
          nd_num("emep_change_pct")
        )
      )
    }
  }

  # S1. admin-unit drift (external, vs the compiled subnational panel) -------
  # T18a (#1000): how much within-country geography a spatialization pattern
  # frozen at one reference year cannot represent. The panel is an internal
  # compilation that is not redistributed, so the sweep reports "not run"
  # rather than starting anything when WHEP_SUBNATIONAL is unset.
  adt_out <- if (nzchar(Sys.getenv("WHEP_SUBNATIONAL"))) {
    .run_val_script("validation/admin_drift_tvd.R")
  } else {
    character(0)
  }
  adt_metric <- grep("^METRIC", adt_out, value = TRUE)
  if (length(adt_metric) != 1L || grepl("status=skipped", adt_metric)) {
    add(
      "admin_drift",
      "external",
      NA,
      NA,
      NA,
      "not run: WHEP_SUBNATIONAL unset (the panel is not redistributed)"
    )
  } else {
    adt_num <- function(key) .parse_metric_num(adt_metric, key)
    add(
      "admin_drift",
      "external",
      adt_num("n_tvd_rows"),
      adt_num("n_tvd_rows") - adt_num("n_failed"),
      adt_num("n_failed"),
      sprintf(
        "share-vector TVD vs the frozen reference year; Spain harvested area
         1961 = %.1f%% of the national total in a different province",
        adt_num("spain_area_1961")
      )
    )
  }

  # S2. seam gate (internal, on a spatialization run) ------------------------
  # T29 (#1000): whether a back-cast admin-share table and the cells it
  # produced are continuous across every seam the resolver found. It reads one
  # existing run_spatialize() output directory and nothing else, so the sweep
  # reports "not run" rather than starting a build when
  # WHEP_SPATIALIZE_OUT_DIR is unset.
  asg_out <- if (nzchar(Sys.getenv("WHEP_SPATIALIZE_OUT_DIR"))) {
    .run_val_script("validation/admin_seam_gate.R")
  } else {
    character(0)
  }
  asg_metric <- grep("^METRIC", asg_out, value = TRUE)
  if (length(asg_metric) != 1L || grepl("status=skipped", asg_metric)) {
    add(
      "admin_seam_gate",
      "internal",
      NA,
      NA,
      NA,
      "not run: WHEP_SPATIALIZE_OUT_DIR unset (needs a spatialization run)"
    )
  } else {
    asg_num <- function(key) .parse_metric_num(asg_metric, key)
    asg_flag <- .asg_scorecard_flag(
      asg_num("n_gate_failures"),
      asg_num("n_moved")
    )
    add(
      "admin_seam_gate",
      "internal",
      asg_num("n_tier_c_gates"),
      .asg_ok_count(asg_num("n_tier_c_gates"), asg_flag),
      asg_flag,
      .format_asg_note(
        asg_num("n_seams"),
        asg_num("n_seam_kinds"),
        asg_num("n_gate_failures"),
        asg_num("n_moved")
      )
    )
  }

  # S3. level-0 grid vintage (internal, on the polycell support) -------------
  # T39 (#1000): what changes when level 0 stops being the 2015 snapshot and
  # becomes year-aware. This is a MEASUREMENT behind an open decision, not a
  # gate: which vintage is right is the question the measurement exists to
  # inform, so there is no pass criterion to score and `ok`/`flag` stay NA
  # while the note carries the magnitudes. Building the year-aware grid costs
  # minutes and reads the polycell pin, and this sweep does not start a build
  # without being asked (the rule stated for the production cache above), so
  # the row reports "not run" until the script has been run once and left its
  # cache.
  gv_cache_rds <- "validation/cache/grid_vintage_year_aware.rds"
  gv_has_cache <- file.exists(gv_cache_rds)
  gv_out <- if (gv_has_cache) {
    .run_val_script("validation/spatialize_grid_vintage.R")
  } else {
    character(0)
  }
  gv_s <- .score_grid_vintage(gv_has_cache, gv_out)
  add(
    "grid_vintage",
    "internal",
    gv_s$n,
    gv_s$ok,
    gv_s$flag,
    gv_s$note
  )

  # S4. Japan depth-1 pilot (internal, one constrained spatialization) -------
  # whep#1000: the first level-1 `run_spatialize` call, on real administrative
  # statistics. It runs an allocation, so it is never started unasked: it needs
  # a Japan-only polycell support (`WHEP_POLYCELL_SUPPORT_PATH`) and a
  # directory of prepared spatialization parquets (`VAL_JP_INPUT_DIR`), and
  # reports "not run" when either is absent.
  jp_ready <- nzchar(Sys.getenv("WHEP_POLYCELL_SUPPORT_PATH")) &&
    nzchar(Sys.getenv("VAL_JP_INPUT_DIR"))
  jp_out <- if (jp_ready) {
    .run_val_script("validation/japan_pilot.R")
  } else {
    character(0)
  }
  jp_metric <- grep("^METRIC", jp_out, value = TRUE)
  if (length(jp_metric) != 1L || grepl("status=skipped", jp_metric)) {
    add(
      "japan_pilot",
      "internal",
      NA,
      NA,
      NA,
      "not run: needs WHEP_POLYCELL_SUPPORT_PATH (the Japan pilot support) and
       VAL_JP_INPUT_DIR"
    )
  } else {
    jp_num <- function(key) .parse_metric_num(jp_metric, key)
    jp_flag <- .jp_scorecard_flag(
      jp_num("n_gate_failures"),
      jp_num("n_failed"),
      suppressWarnings(as.integer(jp_num("anchor_ok")))
    )
    add(
      "japan_pilot",
      "internal",
      jp_num("n_groups"),
      jp_num("n_groups") - jp_num("n_beyond_tolerance"),
      jp_flag,
      sprintf(
        "Hokkaido paddy rice 2000 = %.2f ha (rel %.1e); %.0f of %.0f pre-scan
         group(s) refused by T31(d), worst %.1f%% short; %.0f group(s) beyond
         tolerance; %.0f of %.0f unit-item series gapped, longest %.0f yr;
         %.0f of %.0f seam gate(s) failing",
        jp_num("anchor_ha"),
        jp_num("anchor_rel"),
        jp_num("n_refused"),
        jp_num("n_prescan_groups"),
        100 * jp_num("worst_disc_frac"),
        jp_num("n_beyond_tolerance"),
        jp_num("n_gap_series"),
        jp_num("n_series"),
        jp_num("max_gap_run"),
        jp_num("n_gate_failures"),
        jp_num("n_gates")
      )
    )
  }

  print_scorecard()
}

if (sys.nframe() == 0L) {
  main()
}
