#' Spill surplus manure to neighbouring cells with spare capacity.
#'
#' @description
#' Moves the manure nitrogen that a cell could not place locally (its surplus
#' above the local cropland and grassland caps) to nearby same-polity cells that
#' still have room, on the 0.5-degree grid. Each source offers its surplus to its
#' single-ring (king-move) neighbours in proportion to their remaining room; a
#' sink that is over-subscribed by several sources is filled only to its room and
#' the rejected manure returns to the sources as residual. This is the
#' resolution-robust, mass-conserving analogue of the room-weighted first-ring
#' redistribution of an earlier regional historical reconstruction; cross-polity
#' transport is not allowed. Carbon and volatile solids ride along with each
#' nitrogen flow at the source cell's bundle ratio.
#'
#' @param source_cells A tibble of cells exporting manure, keyed by `year`,
#'   `territory` (a stringified `area_code`, see [estimate_n_excretion()]) and
#'   `sub_territory` (a `"lon_lat"` cell id), with `surplus_n`, `surplus_c` and
#'   `surplus_vs` (t).
#' @param sink_cells A tibble of cells with spare capacity, keyed by `year`,
#'   `territory` and `sub_territory`, with `room_n` (remaining cropland plus
#'   grassland N capacity, t).
#' @param options A named list. `n_rings` (default 1) is the neighbourhood radius
#'   in grid steps; only the single-ring kernel is shipped.
#'
#' @return A tibble with one row per landing site: `year`, `territory`,
#'   `sub_territory` (the sink cell for transported manure, the source cell for
#'   residual), `applied_n`, `applied_c`, `applied_vs`, `kind`
#'   (`"transported"` or `"residual"`) and `method_transport`. The `"residual"`
#'   rows are the un-transportable surplus handed back for local disposal.
#' @export
#' @examples
#' source_cells <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~surplus_n, ~surplus_c, ~surplus_vs,
#'   2020L, "203", "1.5_40", 10, 90, 6
#' )
#' sink_cells <- tibble::tribble(
#'   ~year, ~territory, ~sub_territory, ~room_n,
#'   2020L, "203", "1_40", 4,
#'   2020L, "203", "2_40", 6
#' )
#' allocate_manure_transport(source_cells, sink_cells)
allocate_manure_transport <- function(
  source_cells,
  sink_cells,
  options = list()
) {
  opt <- .transport_options(options)
  .check_transport_cols(source_cells, sink_cells)
  .check_mt_key_cols(source_cells, "source_cells")
  .check_mt_key_cols(sink_cells, "sink_cells")
  .parse_transport_coords(source_cells[["sub_territory"]], "source_cells")
  .parse_transport_coords(sink_cells[["sub_territory"]], "sink_cells")
  sources <- .transport_sources(source_cells)
  sinks <- .transport_sinks(sink_cells)
  flows <- .transport_flows(sources, sinks, opt)
  .assemble_transport(sources, flows) |>
    whep_carry_access(source_cells, sink_cells)
}

# Private helpers ----

.transport_options <- function(options) {
  if (!is.list(options)) {
    cli::cli_abort("{.arg options} must be a list.")
  }
  opt <- utils::modifyList(list(n_rings = 1), options)
  .check_n_rings(opt$n_rings)
  opt
}

.check_n_rings <- function(n_rings) {
  if (
    !rlang::is_scalar_integerish(n_rings, finite = TRUE) ||
      n_rings < 1
  ) {
    cli::cli_abort("{.arg n_rings} must be a positive integer.")
  }
  invisible(NULL)
}

.check_transport_cols <- function(source_cells, sink_cells) {
  if (!is.data.frame(source_cells)) {
    cli::cli_abort("{.arg source_cells} must be a data frame.")
  }
  if (!is.data.frame(sink_cells)) {
    cli::cli_abort("{.arg sink_cells} must be a data frame.")
  }
  src_req <- c(
    "year",
    "territory",
    "sub_territory",
    "surplus_n",
    "surplus_c",
    "surplus_vs"
  )
  snk_req <- c("year", "territory", "sub_territory", "room_n")
  src_miss <- src_req[
    !purrr::map_lgl(src_req, ~ rlang::has_name(source_cells, .x))
  ]
  snk_miss <- snk_req[
    !purrr::map_lgl(snk_req, ~ rlang::has_name(sink_cells, .x))
  ]
  if (length(src_miss) > 0L) {
    cli::cli_abort(
      "{.arg source_cells} is missing column{?s}: {.val {src_miss}}."
    )
  }
  if (length(snk_miss) > 0L) {
    cli::cli_abort(
      "{.arg sink_cells} is missing column{?s}: {.val {snk_miss}}."
    )
  }
  invisible(NULL)
}

.check_mt_num_cols <- function(df, cols, arg) {
  for (col in cols) {
    v <- df[[col]]
    if (!is.numeric(v) || is.logical(v)) {
      cli::cli_abort(
        "{.arg {arg}} column {.field {col}} must be numeric."
      )
    }
    if (any(!is.finite(v))) {
      cli::cli_abort(
        "{.arg {arg}} has non-finite values in {.field {col}}."
      )
    }
    if (any(v < 0)) {
      cli::cli_abort(
        "{.arg {arg}} has negative values in {.field {col}}."
      )
    }
  }
  invisible(NULL)
}

.check_mt_key_cols <- function(df, arg) {
  yr <- df[["year"]]
  if (anyNA(yr) || (is.numeric(yr) && any(!is.finite(yr)))) {
    cli::cli_abort(
      "{.arg {arg}} has missing or non-finite values in {.field year}."
    )
  }
  if (anyNA(df[["territory"]])) {
    cli::cli_abort(
      "{.arg {arg}} has missing values in {.field territory}."
    )
  }
  if (anyNA(df[["sub_territory"]])) {
    cli::cli_abort(
      "{.arg {arg}} has missing values in {.field sub_territory}."
    )
  }
  invisible(NULL)
}

.parse_transport_coords <- function(cell_ids, arg) {
  if (length(cell_ids) == 0L) {
    return(list(lon = numeric(), lat = numeric()))
  }
  ids <- as.character(cell_ids)
  coords <- suppressWarnings(.parse_cell_id(ids))
  bad <- is.na(ids) | !is.finite(coords$lon) | !is.finite(coords$lat)
  if (any(bad)) {
    bad_vals <- unique(ids[bad])
    cli::cli_abort(
      "{.arg {arg}} has invalid {.field sub_territory} cell id{?s}:
       {.val {bad_vals}}."
    )
  }
  coords
}

.mt_dt_to_tibble <- function(dt) {
  tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt))
}

# Sum each cell's mass by key first, so repeated rows for a cell are the cell's
# total surplus (never a partial double-count that would leak mass downstream).
.transport_sources <- function(source_cells) {
  .check_mt_num_cols(
    source_cells,
    c("surplus_n", "surplus_c", "surplus_vs"),
    "source_cells"
  )
  dt <- data.table::setDT(list(
    year = source_cells[["year"]],
    territory = as.character(source_cells[["territory"]]),
    sub_territory = as.character(source_cells[["sub_territory"]]),
    surplus_n = as.numeric(source_cells[["surplus_n"]]),
    surplus_c = as.numeric(source_cells[["surplus_c"]]),
    surplus_vs = as.numeric(source_cells[["surplus_vs"]])
  ))
  src <- dt[,
    .(
      surplus_n = sum(surplus_n),
      surplus_c = sum(surplus_c),
      surplus_vs = sum(surplus_vs)
    ),
    by = c("year", "territory", "sub_territory")
  ][surplus_n > 1e-12]
  if (
    any(!is.finite(src$surplus_n)) ||
      any(!is.finite(src$surplus_c)) ||
      any(!is.finite(src$surplus_vs))
  ) {
    cli::cli_abort("{.arg source_cells} sums overflowed to non-finite.")
  }
  coords <- suppressWarnings(.parse_cell_id(src$sub_territory))
  tibble::tibble(
    year = src$year,
    territory = src$territory,
    source_cell = src$sub_territory,
    slon = round(coords$lon, 2),
    slat = round(coords$lat, 2),
    surplus_n = src$surplus_n,
    c_per_n = src$surplus_c / src$surplus_n,
    vs_per_n = src$surplus_vs / src$surplus_n
  ) |>
    whep_carry_access(source_cells)
}

.transport_sinks <- function(sink_cells) {
  .check_mt_num_cols(sink_cells, "room_n", "sink_cells")
  dt <- data.table::setDT(list(
    year = sink_cells[["year"]],
    territory = as.character(sink_cells[["territory"]]),
    sub_territory = as.character(sink_cells[["sub_territory"]]),
    room_n = as.numeric(sink_cells[["room_n"]])
  ))
  snk <- dt[,
    .(room_n = sum(room_n)),
    by = c("year", "territory", "sub_territory")
  ][room_n > 1e-12]
  if (any(!is.finite(snk$room_n))) {
    cli::cli_abort("{.arg sink_cells} sums overflowed to non-finite.")
  }
  coords <- suppressWarnings(.parse_cell_id(snk$sub_territory))
  tibble::tibble(
    year = snk$year,
    territory = snk$territory,
    sink_cell = snk$sub_territory,
    lon = round(coords$lon, 2),
    lat = round(coords$lat, 2),
    room_n = snk$room_n
  ) |>
    whep_carry_access(sink_cells)
}

.transport_flows <- function(sources, sinks, opt) {
  src_ok <- !is.na(sources$year) &
    !is.na(sources$territory) &
    is.finite(sources$slon) &
    is.finite(sources$slat)
  snk_ok <- !is.na(sinks$year) &
    !is.na(sinks$territory) &
    is.finite(sinks$lon) &
    is.finite(sinks$lat)
  src_v <- sources[src_ok, , drop = FALSE]
  snk_v <- sinks[snk_ok, , drop = FALSE]
  if (nrow(src_v) == 0L || nrow(snk_v) == 0L) {
    return(
      tibble::tibble(
        year = sources$year[0L],
        territory = character(),
        sink_cell = character(),
        lon = numeric(),
        lat = numeric(),
        room_n = numeric(),
        source_cell = character(),
        slon = numeric(),
        slat = numeric(),
        surplus_n = numeric(),
        c_per_n = numeric(),
        vs_per_n = numeric(),
        dlon = numeric(),
        dlat = numeric(),
        nbr_room = numeric(),
        flow0 = numeric(),
        sink_demand = numeric(),
        flow_n = numeric()
      ) |>
        whep_carry_access(sources, sinks)
    )
  }
  offs <- .ring_offsets(opt$n_rings)
  n_src <- nrow(src_v)
  n_off <- nrow(offs)
  idx <- rep(seq_len(n_src), each = n_off)
  o_idx <- rep.int(seq_len(n_off), n_src)
  cand <- data.table::data.table(
    year = src_v$year[idx],
    territory = as.character(src_v$territory[idx]),
    source_cell = as.character(src_v$source_cell[idx]),
    slon = src_v$slon[idx],
    slat = src_v$slat[idx],
    surplus_n = src_v$surplus_n[idx],
    c_per_n = src_v$c_per_n[idx],
    vs_per_n = src_v$vs_per_n[idx],
    dlon = offs$dlon[o_idx],
    dlat = offs$dlat[o_idx]
  )
  cand[, `:=`(lon = round(slon + dlon, 2), lat = round(slat + dlat, 2))]
  snk_dt <- data.table::setDT(list(
    year = snk_v$year,
    territory = as.character(snk_v$territory),
    sink_cell = as.character(snk_v$sink_cell),
    lon = snk_v$lon,
    lat = snk_v$lat,
    room_n = snk_v$room_n
  ))
  fl <- snk_dt[
    cand,
    on = c("year", "territory", "lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (nrow(fl) == 0L) {
    fl[, `:=`(
      nbr_room = numeric(),
      flow0 = numeric(),
      sink_demand = numeric(),
      flow_n = numeric()
    )]
    return(.mt_dt_to_tibble(fl) |> whep_carry_access(sources, sinks))
  }
  fl[, nbr_room := sum(room_n), by = c("year", "territory", "source_cell")]
  fl[, flow0 := surplus_n * room_n / nbr_room]
  fl[, sink_demand := sum(flow0), by = c("year", "territory", "sink_cell")]
  fl[, flow_n := flow0 * pmin(1, room_n / sink_demand)]
  .mt_dt_to_tibble(fl) |>
    whep_carry_access(sources, sinks)
}

.assemble_transport <- function(sources, flows) {
  if (nrow(flows) == 0L) {
    transported <- tibble::tibble(
      year = sources$year[0L],
      territory = character(),
      sub_territory = character(),
      applied_n = numeric(),
      applied_c = numeric(),
      applied_vs = numeric(),
      kind = character()
    )
  } else {
    f_dt <- data.table::setDT(list(
      year = flows$year,
      territory = as.character(flows$territory),
      sink_cell = as.character(flows$sink_cell),
      flow_n = flows$flow_n,
      c_per_n = flows$c_per_n,
      vs_per_n = flows$vs_per_n
    ))
    f_dt[, `:=`(flow_c = flow_n * c_per_n, flow_vs = flow_n * vs_per_n)]
    tr <- f_dt[,
      .(
        applied_n = sum(flow_n),
        applied_c = sum(flow_c),
        applied_vs = sum(flow_vs)
      ),
      by = c("year", "territory", "sink_cell")
    ]
    data.table::setnames(tr, "sink_cell", "sub_territory")
    tr[, kind := "transported"]
    transported <- .mt_dt_to_tibble(tr)
  }
  residual <- .transport_residual(sources, flows)
  out <- dplyr::bind_rows(transported, residual)
  out$method_transport <- rep("room_weighted", nrow(out))
  whep_carry_access(out, sources, flows)
}

.transport_residual <- function(sources, flows) {
  if (nrow(sources) == 0L) {
    return(tibble::tibble(
      year = sources$year[0L],
      territory = character(),
      sub_territory = character(),
      applied_n = numeric(),
      applied_c = numeric(),
      applied_vs = numeric(),
      kind = character()
    ))
  }
  s_dt <- data.table::setDT(list(
    year = sources$year,
    territory = as.character(sources$territory),
    source_cell = as.character(sources$source_cell),
    surplus_n = sources$surplus_n,
    c_per_n = sources$c_per_n,
    vs_per_n = sources$vs_per_n
  ))
  if (nrow(flows) > 0L) {
    f_dt <- data.table::setDT(list(
      year = flows$year,
      territory = as.character(flows$territory),
      source_cell = as.character(flows$source_cell),
      flow_n = flows$flow_n
    ))
    sent <- f_dt[,
      .(sent_n = sum(flow_n)),
      by = c("year", "territory", "source_cell")
    ]
    s_dt[sent, sent_n := i.sent_n, on = c("year", "territory", "source_cell")]
    s_dt[, sent_n := data.table::fcoalesce(sent_n, 0)]
  } else {
    s_dt[, sent_n := 0]
  }
  s_dt[, residual_n := surplus_n - sent_n]
  rem <- s_dt[residual_n > 1e-12]
  tibble::tibble(
    year = rem$year,
    territory = rem$territory,
    sub_territory = rem$source_cell,
    applied_n = rem$residual_n,
    applied_c = rem$residual_n * rem$c_per_n,
    applied_vs = rem$residual_n * rem$vs_per_n,
    kind = rep("residual", nrow(rem))
  )
}

# Filled Chebyshev disk of radius `n_rings` on the 0.5-degree grid, excluding the
# centre. n_rings = 1 reproduces the eight king-move offsets, so the existing
# grass-border stencil is unchanged; this is a separate generalised helper that
# does not touch `.king_move_offsets`.
.ring_offsets <- function(n_rings = 1) {
  .check_n_rings(n_rings)
  vals <- seq(-n_rings, n_rings) * 0.5
  g <- tidyr::crossing(dlon = vals, dlat = vals)
  g[!(g$dlon == 0 & g$dlat == 0), , drop = FALSE]
}
