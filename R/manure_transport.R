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
  sources <- .transport_sources(source_cells)
  sinks <- .transport_sinks(sink_cells)
  flows <- .transport_flows(sources, sinks, opt)
  .assemble_transport(sources, flows)
}

# Private helpers ----

.transport_options <- function(options) {
  opt <- utils::modifyList(list(n_rings = 1), options)
  if (
    !rlang::is_scalar_integerish(opt$n_rings) ||
      opt$n_rings < 1
  ) {
    cli::cli_abort("{.arg n_rings} must be a positive integer.")
  }
  opt
}

.check_transport_cols <- function(source_cells, sink_cells) {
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
  if (length(src_miss) > 0) {
    cli::cli_abort(
      "{.arg source_cells} is missing column{?s}: {.val {src_miss}}."
    )
  }
  if (length(snk_miss) > 0) {
    cli::cli_abort(
      "{.arg sink_cells} is missing column{?s}: {.val {snk_miss}}."
    )
  }
  invisible(NULL)
}

# Sum each cell's mass by key first, so repeated rows for a cell are the cell's
# total surplus (never a partial double-count that would leak mass downstream).
.transport_sources <- function(source_cells) {
  dt <- data.table::setDT(as.list(source_cells))
  src <- dt[,
    .(
      surplus_n = sum(surplus_n),
      surplus_c = sum(surplus_c),
      surplus_vs = sum(surplus_vs)
    ),
    by = c("year", "territory", "sub_territory")
  ][surplus_n > 1e-12]
  coords <- .parse_cell_id(src$sub_territory)
  tibble::tibble(
    year = src$year,
    territory = src$territory,
    source_cell = src$sub_territory,
    slon = round(coords$lon, 2),
    slat = round(coords$lat, 2),
    surplus_n = src$surplus_n,
    c_per_n = src$surplus_c / src$surplus_n,
    vs_per_n = src$surplus_vs / src$surplus_n
  )
}

.transport_sinks <- function(sink_cells) {
  dt <- data.table::setDT(as.list(sink_cells))
  snk <- dt[,
    .(room_n = sum(room_n)),
    by = c("year", "territory", "sub_territory")
  ][room_n > 1e-12]
  coords <- .parse_cell_id(snk$sub_territory)
  tibble::tibble(
    year = snk$year,
    territory = snk$territory,
    sink_cell = snk$sub_territory,
    lon = round(coords$lon, 2),
    lat = round(coords$lat, 2),
    room_n = snk$room_n
  )
}

.transport_flows <- function(sources, sinks, opt) {
  if (nrow(sources) == 0L || nrow(sinks) == 0L) {
    return(tibble::tibble(
      year = sources$year[0L],
      territory = character(),
      source_cell = character(),
      slon = numeric(),
      slat = numeric(),
      surplus_n = numeric(),
      c_per_n = numeric(),
      vs_per_n = numeric(),
      dlon = numeric(),
      dlat = numeric(),
      lon = numeric(),
      lat = numeric(),
      sink_cell = character(),
      room_n = numeric(),
      nbr_room = numeric(),
      flow0 = numeric(),
      sink_demand = numeric(),
      flow_n = numeric()
    ))
  }
  offs <- .ring_offsets(opt$n_rings)
  n_src <- nrow(sources)
  n_off <- nrow(offs)
  idx <- rep(seq_len(n_src), each = n_off)
  o_idx <- rep.int(seq_len(n_off), n_src)
  cand <- data.table::data.table(
    year = sources$year[idx],
    territory = sources$territory[idx],
    source_cell = sources$source_cell[idx],
    slon = sources$slon[idx],
    slat = sources$slat[idx],
    surplus_n = sources$surplus_n[idx],
    c_per_n = sources$c_per_n[idx],
    vs_per_n = sources$vs_per_n[idx],
    dlon = offs$dlon[o_idx],
    dlat = offs$dlat[o_idx]
  )
  cand[, `:=`(lon = round(slon + dlon, 2), lat = round(slat + dlat, 2))]
  snk_dt <- data.table::setDT(as.list(sinks))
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
    return(.ma_dt_to_tibble(fl))
  }
  fl[, nbr_room := sum(room_n), by = c("year", "territory", "source_cell")]
  fl[, flow0 := surplus_n * room_n / nbr_room]
  fl[, sink_demand := sum(flow0), by = c("year", "territory", "sink_cell")]
  fl[, flow_n := flow0 * pmin(1, room_n / sink_demand)]
  .ma_dt_to_tibble(fl)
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
    f_dt <- data.table::setDT(as.list(flows))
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
    transported <- .ma_dt_to_tibble(tr)
  }
  residual <- .transport_residual(sources, flows)
  out <- dplyr::bind_rows(transported, residual)
  out$method_transport <- rep("room_weighted", nrow(out))
  out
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
  s_dt <- data.table::setDT(as.list(sources))
  if (nrow(flows) > 0L) {
    f_dt <- data.table::setDT(as.list(flows))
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
  vals <- seq(-n_rings, n_rings) * 0.5
  g <- tidyr::crossing(dlon = vals, dlat = vals)
  g[!(g$dlon == 0 & g$dlat == 0), , drop = FALSE]
}
