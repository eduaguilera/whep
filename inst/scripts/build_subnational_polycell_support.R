# -----------------------------------------------------------------------
# build_subnational_polycell_support.R
#
# Build the `polycell_support_subnational` pin: the province rows a granted
# depth reads beside the world `polycell_support` pin (see
# `.level_default_support()` in R/spatialize_levels.R).
#
# Why a separate pin. The world pin must stay a partition of NATIONAL
# polities: a container beside its own members is refused by
# `.level_check_no_double_claim()`, and every level-0 consumer would count the
# same ground twice. So the provinces live here, and a depth read swaps each
# container out of the world pin and its members in.
#
# Why the neighbours are built too. `build_polycell_support()` apportions a
# cell's inland water over the partition's territory in that cell. Built on
# the provinces alone, a border cell's whole water would land on the province.
# So the build takes the provinces plus every live national polity touching
# their containers (with the containers themselves left out), and only the
# province rows are kept.
#
# Published 2026-10-08 as 20261008T145201Z-dd61a: 338 provinces, 16,625 rows,
# 88 neighbour polities, 23 min (whep-polities d45990a3).
#
# Run (from the WHEP repository root):
#   Rscript inst/scripts/build_subnational_polycell_support.R
#
# Environment variables (never hardcode the path):
#   WHEP_LPJML_INPUT_DIR   parent of GLWD/ (download_hydrology.R). REQUIRED.
#   WHEP_NATURALEARTH_DIR  ne_10m_glaciated_areas/ (download_naturalearth.R).
#                          REQUIRED.
#   WHEP_SUBNATIONAL_OUT   output parquet path. REQUIRED.
#   WHEP_SUBNATIONAL_ISO3  optional comma-separated ISO3 list; defaults to the
#                          thirteen countries below (10 pilot + ITA, PRT, USA).
#
# Upload with `upload_files(<parquet>, "polycell_support_subnational")` from
# ~/whep_inputs, then freeze the version in inst/extdata/whep_inputs.csv and
# run data-raw/whep_inputs.R.
# -----------------------------------------------------------------------

.sps_env <- function(name) {
  value <- trimws(Sys.getenv(name, ""))
  if (!nzchar(value)) {
    cli::cli_abort(
      "{.envvar {name}} is unset. A support built without its water or ice
       layer books lakes and glaciers as land (whep#885)."
    )
  }
  value
}

.sps_iso3 <- function() {
  given <- trimws(Sys.getenv("WHEP_SUBNATIONAL_ISO3", ""))
  if (nzchar(given)) {
    codes <- stringr::str_trim(stringr::str_split_1(given, ","))
    codes <- unique(codes[nzchar(codes)])
    if (length(codes) == 0L) {
      cli::cli_abort(
        "{.envvar WHEP_SUBNATIONAL_ISO3} contains no non-empty ISO3 codes."
      )
    }
    return(codes)
  }
  c(
    "ARG",
    "AUS",
    "BOL",
    "BRA",
    "CHL",
    "COL",
    "ESP",
    "FRA",
    "ITA",
    "JPN",
    "MEX",
    "PRT",
    "USA"
  )
}

# Select depth-1 live subnational polities with geometry inside the target
# national containers via `whep::polity_containment`. Keying on containment
# rather than `attrs$iso3_code %in% iso3` both includes provinces whose
# `iso3_code` is NA (e.g. `FRA-ALS-1919-2025`) and excludes depth-2 units
# nested under subnational union containers (`CHL-BINB`, `CHL-LLLR`, `CHL-OTR`,
# `FRA-20R`, `FRA-ALS`, `FRA-SSO`, `ITA-32`, `ITA-ABM`, `ITA-PVA`, `PRT-AZM`,
# `PRT-PT11..PT18`).
# RYU-1937-1945 (Okinawa, 1937-1945) is left out: no admin source has a unit
# for it, and it splits every Japanese interval it touches.
.sps_provinces <- function(
  attrs,
  live,
  iso3,
  edges = whep::polity_containment
) {
  national_containers <- attrs$polity_code[
    live &
      attrs$iso3_code %in% iso3 &
      attrs$polity_type %in% "national"
  ]
  subnational <- attrs$polity_code[
    live & attrs$polity_type %in% "subnational"
  ]
  direct <- edges$member_code[edges$container_code %in% national_containers]
  depth2 <- edges$member_code[edges$container_code %in% subnational]
  sort(setdiff(intersect(direct, subnational), c(depth2, "RYU-1937-1945")))
}

# Live national containers swapped out for the selected provinces; excludes
# aggregate reporting unions such as `USA-FLLA-1845-2025`.
.sps_containers <- function(
  attrs,
  live,
  provinces,
  edges = whep::polity_containment
) {
  national <- attrs$polity_code[live & attrs$polity_type %in% "national"]
  sort(intersect(
    unique(edges$container_code[edges$member_code %in% provinces]),
    national
  ))
}

.sps_neighbours <- function(polities, attrs, live, excluded, containers) {
  old <- sf::sf_use_s2(FALSE)
  on.exit(sf::sf_use_s2(old), add = TRUE)
  geoms <- sf::st_make_valid(sf::st_geometry(polities))
  footprint <- sf::st_union(geoms[attrs$polity_code %in% containers])
  candidate <- live &
    !(attrs$polity_code %in% excluded) &
    attrs$polity_type %in% "national"
  touches <- lengths(sf::st_intersects(geoms[candidate], footprint)) > 0
  attrs$polity_code[candidate][touches]
}

.sps_write_parquet <- function(data, out) {
  out_dir <- dirname(out)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".sps.", tmpdir = out_dir, fileext = ".parquet")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  nanoparquet::write_parquet(data, tmp)
  if (!file.rename(tmp, out)) {
    cli::cli_abort("Failed to write {.file {out}}.")
  }
  invisible(out)
}

.sps_main <- function() {
  input_dir <- .sps_env("WHEP_LPJML_INPUT_DIR")
  ne_dir <- .sps_env("WHEP_NATURALEARTH_DIR")
  out <- .sps_env("WHEP_SUBNATIONAL_OUT")
  polities <- whep::polities
  attrs <- sf::st_drop_geometry(polities)
  live <- whep:::.polity_is_live(attrs$wiki_status) &
    !(attrs$polity_type %in% "aggregate") &
    !is.na(attrs$has_geometry) &
    attrs$has_geometry
  edges <- whep::polity_containment
  provinces <- .sps_provinces(attrs, live, .sps_iso3(), edges)
  containers <- .sps_containers(attrs, live, provinces, edges)
  neighbours <- .sps_neighbours(
    polities,
    attrs,
    live,
    c(containers, provinces),
    containers
  )
  cli::cli_alert_info(
    "{length(provinces)} provinces, {length(containers)} containers swapped
     out, {length(neighbours)} neighbour polities."
  )
  support <- whep::build_polycell_support(
    geometries = polities[attrs$polity_code %in% c(provinces, neighbours), ],
    water = whep::read_glwd_water(input_dir),
    ice = whep::read_glaciated_areas(ne_dir)
  )
  kept <- sf::st_drop_geometry(support)
  kept <- tibble::as_tibble(kept[kept$polity_code %in% provinces, ])
  missing <- setdiff(provinces, kept$polity_code)
  if (length(missing) > 0L) {
    cli::cli_abort("No support rows for {.val {missing}}.")
  }
  .sps_write_parquet(kept, out)
  cli::cli_alert_success(
    "{nrow(kept)} rows, {dplyr::n_distinct(kept$polity_code)} provinces,
     written to {.file {out}}."
  )
}

if (sys.nframe() == 0L) {
  .sps_main()
}
