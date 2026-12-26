# HaNi atmospheric N deposition vs the EMEP MSC-W model (external archetype).
#
# ## What this measures
#
# WHEP's deposition input is HaNi (Tian et al. 2022), read by
# `read_n_deposition()` and turned into a rate by `build_n_deposition()`. HaNi
# is a global reconstruction; over Europe the EMEP MSC-W chemical transport
# model is the stronger constraint, because it is driven by the emissions
# European countries report under the Gothenburg Protocol and evaluated against
# the EMEP measurement network. This script puts the two on WHEP's own
# 0.5-degree grid and reports the ratio per country and per year, which is the
# shape any correction between them would have to be parameterised on (#1097).
#
# ## The finding, measured 2026-09-14 with EMEP rv5.6 rep2025
#
# HaNi is not uniformly low over Europe. It is too FLAT: it largely misses both
# the European deposition peak around 1990 and the fall that emission controls
# drove afterwards. Over the 3193 0.5-degree cells assigned to an EMEP core
# country, area-weighted kg N/ha/yr:
#
#   1990   HaNi 9.81   EMEP 14.08   ratio 0.696   gap 2.49 Tg N/yr
#   2000   HaNi 9.65   EMEP 11.28   ratio 0.856   gap 0.94 Tg N/yr
#   2010   HaNi 9.04   EMEP  9.56   ratio 0.946   gap 0.30 Tg N/yr
#   2019   HaNi 8.00   EMEP  8.07   ratio 0.992   gap 0.04 Tg N/yr
#
# Across 1990-2019 HaNi falls 18.4% while EMEP falls 42.7%. Summed over those
# cells and years HaNi is 22.6 Tg N of deposition short, all of it accumulated
# before 2010. The ratio is not monotone -- 2011-2013 sit just above 1 -- so
# the two products genuinely cross rather than converging from one side.
#
# At 1990 the ratio is below 1 in every core country with meaningful coverage.
# Worst are the Netherlands 0.313 (17 cells), Italy 0.386 (130), Denmark 0.429
# (28), Ireland 0.570 (37), Belgium 0.581 (17), Germany 0.585 (189), Croatia
# 0.588 (27), Portugal 0.589 (40) and Poland 0.603 (166). The extremes at two
# and ten cells (Cyprus, Slovenia) are noise in a 0.5-degree comparison and
# should not be read as country estimates; Italy, Germany and Poland carry the
# mass.
#
# So the error is a FUNCTION OF TIME, largest exactly where and when European
# deposition was largest, and it compounds backwards into the pre-1990 period
# where EMEP offers no check at all.
#
# ## Coastal cells exaggerate the level gap, not the trend (whep#1121)
#
# HaNi's mass is deposition to LAND within the cell; EMEP is a density over the
# WHOLE cell, sea included. Dividing HaNi by whole-cell area therefore reads
# low in every coastal cell: in 1990 the ratio is 0.35 over core cells under
# half land, 0.47 at 50-90%, 0.56 at 90-98% and 0.73 at 98% or more. The same
# table restricted to the 2605 cells at least 98% land (territory over cell
# area in `read_polycell_support()`, polities valid in 2000), measured
# 2026-10-07:
#
#   1990   HaNi 10.6   EMEP 14.6   ratio 0.727
#   2000   HaNi 10.4   EMEP 11.5   ratio 0.901
#   2010   HaNi 9.71   EMEP 9.88   ratio 0.982
#   2019   HaNi 8.61   EMEP 8.28   ratio 1.04
#
# HaNi falls 18.8% and EMEP 43.3%: the trend finding is unchanged, only the
# level gap shrinks. That is why `correct_n_deposition()` corrects the trend
# (a ratio of ratios, in which a fixed land fraction cancels) and never
# imposes EMEP's level. The script prints both tables.
#
# ## Two limits that are part of the finding, not caveats to it
#
# 1. EMEP's domain (lon -30..90, lat 30..82) is much wider than the region EMEP
#    is built to represent. Matching is done per country and the ratio outside
#    Europe is reported but must not be read as a bias estimate: China comes
#    out at 4.75 and Saudi Arabia at 2.78 in 1990, which says the two models
#    disagree at the EMEP domain edge, not that HaNi is four times too high
#    there. `emep_core_iso3` below is the judged subset.
# 2. Neither product is a measurement. EMEP is the stronger constraint FOR
#    EUROPE OVER THIS PERIOD; that is a judgement, and correcting HaNi toward
#    EMEP is a science decision for the maintainer, not something this script
#    or any green CI settles.
#
# ## Method
#
# - HaNi through WHEP's own `read_n_deposition()`, which SUMS the 6x6 native
#   5-arcmin cells into each 0.5-degree block because the source quantity is an
#   extensive mass, divided by the true latitude-dependent cell area to give a
#   density. Averaging instead, or dividing by one fixed area constant, would
#   mis-weight by cos(lat) and would itself look like a latitude-dependent
#   bias -- which is why the comparison goes through the package reader rather
#   than a second implementation of it.
# - EMEP rv5.6 yearly at 0.1 degrees, `DDEP_RDN_m2Grid + DDEP_OXN_m2Grid +
#   WDEP_RDN + WDEP_OXN`, mgN/m2 -> kgN/ha (x 0.01), aggregated to 0.5 degrees
#   by plain mean: a density aggregates by mean, the 0.1-degree grid nests
#   exactly 5x5 inside the 0.5-degree one, and cos(lat) varies by under 0.2 per
#   mille inside a block.
# - Cells with zero in either product dropped, which is also what restricts the
#   comparison to land (HaNi is zero outside its land mask).
# - Cells assigned to a country by `build_cell_polity()`, winner-take-all on
#   `polity_frac`, so a border cell is counted once. That grid, not a bounding
#   box, is what makes the per-country series meaningful; `n_cells` in the
#   output is how many of them the comparison actually matched.
#
# ## Data
#
# EMEP MSC-W model results, EMEP01 rv5.6, 2025 reporting round, from the
# Norwegian Meteorological Institute THREDDS server. Downloaded on demand into
# `validation/cache/emep/` (gitignored, ~78 MB per year). See
# <https://www.emep.int/mscw/mscw_moddata.html>.
#
#   Simpson, D., Benedictow, A., Berge, H., Bergstrom, R., Emberson, L. D.,
#   Fagerli, H., Flechard, C. R., Hayman, G. D., Gauss, M., Jonson, J. E.,
#   Jenkin, M. E., Nyiri, A., Richter, C., Semeena, V. S., Tsyro, S.,
#   Tuovinen, J.-P., Valdebenito, A. and Wind, P. (2012). The EMEP MSC-W
#   chemical transport model - technical description. Atmospheric Chemistry
#   and Physics 12(16), 7825-7865. doi:10.5194/acp-12-7825-2012
#   (verified against the Crossref record, 2026-09-14)
#
# HaNi needs `WHEP_HANI_DIR`; without it the script says so and stops.
#
# ## Usage
#
#   Rscript validation/n_deposition_emep.R [year_min] [year_max]
#
# Defaults to 1990-2019, the overlap of EMEP rv5.6 (1990-) and HaNi (-2019).
# The HaNi aggregate is cached, because reading it is the slow half.

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    devtools::load_all(".")
    library(dplyr)
  })
}

.vd_parse_years <- function(args) {
  min_raw <- if (length(args) >= 1L) args[[1L]] else "1990"
  max_raw <- if (length(args) >= 2L) args[[2L]] else "2019"
  year_min <- suppressWarnings(as.integer(min_raw))
  year_max <- suppressWarnings(as.integer(max_raw))
  num_min <- suppressWarnings(as.numeric(min_raw))
  num_max <- suppressWarnings(as.numeric(max_raw))
  if (
    is.na(year_min) ||
      is.na(year_max) ||
      !is.finite(num_min) ||
      !is.finite(num_max) ||
      num_min != year_min ||
      num_max != year_max ||
      year_min > year_max
  ) {
    cli::cli_abort(
      "Invalid year range: year_min={.val {min_raw}}, year_max={.val {max_raw}}."
    )
  }
  list(
    year_min = year_min,
    year_max = year_max,
    years = seq(year_min, year_max)
  )
}

emep_dir <- "validation/cache/emep"
emep_base <- paste0(
  "https://thredds.met.no/thredds/fileServer/data/EMEP/2025_Reporting"
)
# The four components of total reactive nitrogen deposition: dry and wet,
# reduced (NHx) and oxidised (NOy). Summing fewer of them is the obvious way to
# manufacture a spurious low bias in EMEP, so they are named once here.
emep_vars <- c(
  "DDEP_RDN_m2Grid",
  "DDEP_OXN_m2Grid",
  "WDEP_RDN",
  "WDEP_OXN"
)

# The countries EMEP is built to represent. The model domain reaches Xinjiang
# and the Arabian peninsula, where the two products disagree by factors of 3-5
# in BOTH directions; reporting that as a HaNi bias would be reading the domain
# edge as a measurement. Judged rows are these; the rest are still written to
# the per-country CSV, flagged.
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

.vd_emep_url <- function(year) {
  # 2023 onwards is a different naming round; this script's window predates it.
  sprintf(
    "%s/EMEP01_rv5.6_year.%dmet_%demis_rep2025.nc",
    emep_base,
    year,
    year
  )
}

.vd_emep_fetch <- function(year) {
  dir.create(emep_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(emep_dir, sprintf("emep_%d.nc", year))
  if (file.exists(path) && file.size(path) > 1e7) {
    return(path)
  }
  cli::cli_alert("Downloading EMEP {year} (~78 MB)...")
  tmp <- paste0(path, ".tmp")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  status <- utils::download.file(
    .vd_emep_url(year),
    tmp,
    mode = "wb",
    quiet = TRUE
  )
  if (
    !identical(as.integer(status), 0L) ||
      !file.exists(tmp) ||
      isTRUE(file.size(tmp) <= 1e7)
  ) {
    cli::cli_abort("Failed to download EMEP {year} NetCDF from met.no.")
  }
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Failed to move downloaded EMEP file to {.path {path}}.")
  }
  path
}

# 0.1-degree centres sit at x.x5, so flooring onto the 0.5-degree lattice is
# exact and each 0.5-degree block collects exactly 25 of them.
.vd_block_centre <- function(coord) {
  floor(coord / 0.5) * 0.5 + 0.25
}

.vd_emep_year <- function(year) {
  nc <- ncdf4::nc_open(.vd_emep_fetch(year))
  on.exit(ncdf4::nc_close(nc))
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  total <- Reduce(`+`, lapply(emep_vars, function(v) ncdf4::ncvar_get(nc, v)))
  # Precomputed, because inside `tibble()` a later expression sees the `lon`
  # column just created, not the coordinate vector, and `length(lon)` would
  # then be the cell count rather than the axis length.
  lon_block <- rep(.vd_block_centre(lon), times = length(lat))
  lat_block <- rep(.vd_block_centre(lat), each = length(lon))
  tibble::tibble(
    lon = lon_block,
    lat = lat_block,
    emep_kgn_ha = as.vector(total) * 0.01
  ) |>
    dplyr::filter(!is.na(.data$emep_kgn_ha)) |>
    dplyr::summarise(
      emep_kgn_ha = mean(.data$emep_kgn_ha),
      .by = c("lon", "lat")
    ) |>
    dplyr::mutate(year = year)
}

.vd_hani <- function(years) {
  cache <- sprintf(
    "validation/cache/hani_deposition_%d_%d.rds",
    min(years),
    max(years)
  )
  if (file.exists(cache)) {
    return(readRDS(cache))
  }
  if (!nzchar(Sys.getenv("WHEP_HANI_DIR"))) {
    cli::cli_abort(c(
      "No HaNi deposition data and no cached aggregate.",
      i = "Set {.envvar WHEP_HANI_DIR}; see
           {.file inst/scripts/download/download_nitrogen.R}."
    ))
  }
  cli::cli_alert("Reading HaNi for {length(years)} year{?s} (slow)...")
  nhx <- read_n_deposition("nhx", years = years)
  noy <- read_n_deposition("noy", years = years)
  out <- dplyr::full_join(
    nhx,
    noy,
    by = c("lon", "lat", "year"),
    suffix = c("_nhx", "_noy")
  ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      year = .data$year,
      hani_g = dplyr::coalesce(.data$value_g_nhx, 0) +
        dplyr::coalesce(.data$value_g_noy, 0)
    )
  dir.create("validation/cache", recursive = TRUE, showWarnings = FALSE)
  saveRDS(out, cache)
  out
}

# Winner-take-all on `polity_frac`, so a border cell is counted once and the
# per-country means are not double-weighted. The cell area comes from
# `build_cell_polity()`, i.e. the same latitude-dependent area the deposition
# rate was formed with.
.vd_cells <- function() {
  build_cell_polity() |>
    dplyr::slice_max(.data$polity_frac, n = 1, by = c("lon", "lat")) |>
    dplyr::distinct(.data$lon, .data$lat, .keep_all = TRUE) |>
    dplyr::select("lon", "lat", "area_code", "cell_area_ha") |>
    dplyr::left_join(.vd_land_share(), by = c("lon", "lat"))
}

# The share of each cell that is territory (land + inland water + ice), from
# the polities valid in 2000 so a cell is not counted once per period. A cell
# under ~98% territory is coastal, where a land-referenced HaNi mass and a
# whole-cell EMEP density cannot be compared on level.
.vd_land_share_from <- function(support) {
  support |>
    dplyr::filter(.data$start_year <= 2000, .data$end_year > 2000) |>
    dplyr::summarise(
      territory_share = sum(.data$polity_area_ha) /
        dplyr::first(.data$cell_area_ha),
      .by = c("lon", "lat")
    )
}

.vd_land_share <- function() {
  .vd_land_share_from(read_polycell_support())
}

.vd_weighted <- function(x, by) {
  dplyr::summarise(
    x,
    n_cells = dplyr::n(),
    hani_kgn_ha = sum(.data$hani_kgn_ha * .data$cell_area_ha) /
      sum(.data$cell_area_ha),
    emep_kgn_ha = sum(.data$emep_kgn_ha * .data$cell_area_ha) /
      sum(.data$cell_area_ha),
    hani_tg = sum(.data$hani_kgn_ha * .data$cell_area_ha) / 1e9,
    emep_tg = sum(.data$emep_kgn_ha * .data$cell_area_ha) / 1e9,
    .by = dplyr::all_of(by)
  ) |>
    dplyr::mutate(
      ratio = .data$hani_kgn_ha / .data$emep_kgn_ha,
      gap_tg = .data$emep_tg - .data$hani_tg
    )
}

.vd_fmt_num <- function(x, fmt) {
  if (length(x) == 1L && is.finite(x)) sprintf(fmt, x) else "NA"
}

.vd_format_metric <- function(core, by_country, year_min, year_max) {
  first <- core[core$year == year_min, ]
  last <- core[core$year == year_max, ]
  n_cells <- if (nrow(first) == 1L) first$n_cells[[1L]] else NA_integer_
  r_first <- if (nrow(first) == 1L) first$ratio[[1L]] else NA_real_
  r_last <- if (nrow(last) == 1L) last$ratio[[1L]] else NA_real_
  hani_chg <- if (
    nrow(first) == 1L &&
      nrow(last) == 1L &&
      is.finite(first$hani_kgn_ha[[1L]]) &&
      first$hani_kgn_ha[[1L]] > 0
  ) {
    100 * (last$hani_kgn_ha[[1L]] / first$hani_kgn_ha[[1L]] - 1)
  } else {
    NA_real_
  }
  emep_chg <- if (
    nrow(first) == 1L &&
      nrow(last) == 1L &&
      is.finite(first$emep_kgn_ha[[1L]]) &&
      first$emep_kgn_ha[[1L]] > 0
  ) {
    100 * (last$emep_kgn_ha[[1L]] / first$emep_kgn_ha[[1L]] - 1)
  } else {
    NA_real_
  }
  paste0(
    sprintf("METRIC n_cells=%s ", .vd_fmt_num(n_cells, "%.0f")),
    sprintf(
      "n_countries=%d ",
      dplyr::n_distinct(by_country$area_code[by_country$emep_core])
    ),
    sprintf(
      "ratio_first=%s ratio_last=%s ",
      .vd_fmt_num(r_first, "%.3f"),
      .vd_fmt_num(r_last, "%.3f")
    ),
    sprintf("hani_change_pct=%s ", .vd_fmt_num(hani_chg, "%.1f")),
    sprintf("emep_change_pct=%s ", .vd_fmt_num(emep_chg, "%.1f")),
    sprintf("cum_gap_tg=%s\n", .vd_fmt_num(sum(core$gap_tg), "%.1f"))
  )
}

.vd_main <- function() {
  parsed <- .vd_parse_years(commandArgs(trailingOnly = TRUE))
  year_min <- parsed$year_min
  year_max <- parsed$year_max
  years <- parsed$years

  emep <- purrr::map_dfr(years, .vd_emep_year)
  cells <- .vd_cells()
  matched <- .vd_hani(years) |>
    dplyr::inner_join(cells, by = c("lon", "lat")) |>
    dplyr::mutate(hani_kgn_ha = .data$hani_g / 1000 / .data$cell_area_ha) |>
    dplyr::inner_join(emep, by = c("lon", "lat", "year")) |>
    # A zero in either product is an out-of-domain cell, not a measurement of no
    # deposition: HaNi is zero outside its land mask and EMEP outside its grid.
    dplyr::filter(.data$hani_kgn_ha > 0, .data$emep_kgn_ha > 0) |>
    add_area_name()

  by_country <- matched |>
    .vd_weighted(c("area_code", "area_name", "year")) |>
    dplyr::left_join(
      whep:::.area_region_attributes("iso3c"),
      by = "area_code"
    ) |>
    dplyr::mutate(emep_core = .data$iso3c %in% emep_core_iso3) |>
    dplyr::arrange(.data$area_name, .data$year)

  core <- dplyr::semi_join(
    matched,
    dplyr::filter(by_country, .data$emep_core),
    by = c("area_code", "year")
  ) |>
    .vd_weighted("year") |>
    dplyr::arrange(.data$year)

  out_csv <- "validation/cache/hani_emep_by_country.csv"
  dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(by_country, out_csv, row.names = FALSE)

  cat("\n=== HaNi vs EMEP MSC-W rv5.6, EMEP core countries ===\n")
  print(
    dplyr::select(
      core,
      "year",
      "n_cells",
      "hani_kgn_ha",
      "emep_kgn_ha",
      "ratio",
      "gap_tg"
    ),
    n = Inf
  )

  core_interior <- dplyr::semi_join(
    dplyr::filter(matched, .data$territory_share >= 0.98),
    dplyr::filter(by_country, .data$emep_core),
    by = c("area_code", "year")
  ) |>
    .vd_weighted("year") |>
    dplyr::arrange(.data$year)

  cat("\n=== Same, cells at least 98% territory (no coastal artifact) ===\n")
  print(
    dplyr::select(
      core_interior,
      "year",
      "n_cells",
      "hani_kgn_ha",
      "emep_kgn_ha",
      "ratio"
    ),
    n = Inf
  )

  cat("\n--- worst-biased core countries at", year_min, "---\n")
  by_country |>
    dplyr::filter(
      .data$emep_core,
      .data$year == year_min,
      .data$n_cells >= 20
    ) |>
    dplyr::arrange(.data$ratio) |>
    dplyr::select(
      "area_name",
      "n_cells",
      "hani_kgn_ha",
      "emep_kgn_ha",
      "ratio"
    ) |>
    utils::head(10) |>
    print()

  cat("\nPer-country ratios written to", out_csv, "\n")
  cat(.vd_format_metric(core, by_country, year_min, year_max))
  invisible(list(core = core, by_country = by_country))
}

if (sys.nframe() == 0L) {
  .vd_main()
}
