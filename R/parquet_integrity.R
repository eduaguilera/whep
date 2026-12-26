#' Check the structural integrity of a Parquet file.
#'
#' @description
#' Detect Parquet files whose footer describes a layout the file
#' itself does not have. The motivating failure is `nanoparquet`
#' before 0.5.0, which stored column-chunk file offsets and sizes as
#' 32-bit integers: past 4 GiB (2^32 bytes) they wrapped around, so a
#' multi-gigabyte cube received a footer that still declared every row
#' group and row but pointed at the wrong bytes for most of them. A
#' reader then returns the first ~4 GiB and throws thrift
#' `"Deserializing page header failed"` on everything after it, which a
#' consumer that does not read row group by row group never sees: it
#' silently gets truncated data (whep#531).
#'
#' The default check is metadata-only and therefore costs milliseconds
#' even on a 15 GB file. Column chunks are written contiguously in
#' `(row_group, column)` order by every mainstream writer, so their
#' byte ranges must not overlap and must stay inside the file. An
#' offset that jumps backwards is the signature of the 32-bit
#' wraparound. The upper bound is the start of the footer rather than
#' the end of the file, so a chunk that runs into the metadata is
#' caught too.
#'
#' `deep = TRUE` additionally decodes every row group with `arrow`,
#' which is exact rather than structural but reads the whole file.
#'
#' @param path Path to a Parquet file.
#' @param deep Whether to also read every row group and report the
#'   ones that fail to decode. Exact, but reads the entire file.
#'
#' @return A tibble with one row per anomaly, empty when the file is
#'   sound:
#'   - `row_group`: Zero-based row group index.
#'   - `column`: Zero-based column index, `NA` for whole-row-group
#'     problems found by `deep = TRUE`.
#'   - `issue`: One of `"offset_overlap"` (a chunk starts before the
#'     previous chunk ends, i.e. offsets are not monotonic),
#'     `"offset_past_data"` (a chunk ends beyond the last byte the
#'     data section can hold)
#'     or `"row_group_unreadable"` (`deep = TRUE` only).
#'   - `chunk_start`, `chunk_end`: Byte range the footer claims for
#'     the chunk.
#'   - `detail`: Human-readable context, e.g. the reader's error.
#'
#' @export
#'
#' @examples
#' path <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(data.frame(x = 1:10), path)
#' check_parquet_integrity(path)
#' unlink(path)
check_parquet_integrity <- function(path, deep = FALSE) {
  path <- .parquet_check_path(path, must_exist = TRUE)
  deep <- .parquet_check_deep(deep)
  data_end <- .parquet_data_end(path)
  chunks <- nanoparquet::read_parquet_metadata(path)$column_chunks
  anomalies <- .parquet_offset_anomalies(chunks, data_end)
  if (deep) {
    anomalies <- dplyr::bind_rows(anomalies, .parquet_read_anomalies(path))
  }
  anomalies
}

#' Assert that a Parquet file is structurally sound.
#'
#' @description
#' Build-time gate over a Parquet artifact. Aborts when
#' [check_parquet_integrity()] reports any anomaly, so a corrupt
#' multi-gigabyte cube fails loudly at the moment it is written
#' instead of being read back truncated for months (whep#531).
#'
#' @inheritParams check_parquet_integrity
#'
#' @return Invisibly, `path`. Called for its side effect of aborting
#'   on violation.
#'
#' @export
#'
#' @examples
#' path <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(data.frame(x = 1:10), path)
#' assert_parquet_integrity(path)
#' unlink(path)
assert_parquet_integrity <- function(path, deep = FALSE) {
  anomalies <- check_parquet_integrity(path, deep = deep)
  if (nrow(anomalies) == 0) {
    return(invisible(path))
  }
  size_gib <- round(file.size(path) / 1024^3, 2)
  n_bad <- nrow(anomalies)
  kinds <- unique(anomalies$issue)
  first_group <- anomalies$row_group[[1]]
  first_detail <- anomalies$detail[[1]]
  first_msg <- if (is.na(first_group)) {
    "File unreadable: {first_detail}."
  } else {
    "First at row group {first_group}: {first_detail}."
  }
  cli::cli_abort(c(
    "Parquet file {.path {path}} ({size_gib} GiB) is corrupt.",
    "x" = "{cli::qty(n_bad)}{n_bad} anomal{?y/ies}: {.val {kinds}}.",
    "i" = first_msg,
    "i" = "Offsets that jump backwards past 4 GiB are the 32-bit \\
           overflow fixed in nanoparquet 0.5.0."
  ))
}

#' Write a Parquet file and verify it before returning.
#'
#' @description
#' Wrapper around `nanoparquet::write_parquet()` that reopens the file
#' it just wrote and runs [assert_parquet_integrity()] on it. Use it
#' for pipeline artifacts large enough that a silent write failure
#' would go unnoticed; the verification is metadata-only, so it costs
#' milliseconds regardless of file size.
#'
#' @param data Data frame to write.
#' @param path Destination path.
#' @param deep Whether to verify by decoding every row group as well
#'   as by checking the layout. Reads the whole file back.
#' @param ... Passed to `nanoparquet::write_parquet()`.
#'
#' @return Invisibly, `path`.
#'
#' @export
#'
#' @examples
#' path <- tempfile(fileext = ".parquet")
#' write_parquet_checked(data.frame(x = 1:10), path)
#' unlink(path)
write_parquet_checked <- function(data, path, deep = FALSE, ...) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  path <- .parquet_check_path(path, must_exist = FALSE)
  deep <- .parquet_check_deep(deep)
  parent <- dirname(path)
  if (!dir.exists(parent)) {
    cli::cli_abort("Parent directory does not exist: {.path {parent}}.")
  }
  nanoparquet::write_parquet(data, path, ...)
  assert_parquet_integrity(path, deep = deep)
}

.parquet_check_path <- function(path, must_exist = TRUE) {
  ok <- is.character(path) &&
    length(path) == 1L &&
    !is.na(path) &&
    nzchar(path)
  if (!ok) {
    cli::cli_abort("{.arg path} must be a single non-empty character string.")
  }
  if (dir.exists(path)) {
    cli::cli_abort("{.path {path}} is a directory, not a Parquet file.")
  }
  if (must_exist && !file.exists(path)) {
    cli::cli_abort("Parquet file not found: {.path {path}}.")
  }
  path
}

.parquet_check_deep <- function(deep) {
  if (!is.logical(deep) || length(deep) != 1L || is.na(deep)) {
    cli::cli_abort("{.arg deep} must be {.code TRUE} or {.code FALSE}.")
  }
  deep
}

.parquet_empty_anomalies <- function() {
  tibble::tibble(
    row_group = integer(),
    column = integer(),
    issue = character(),
    chunk_start = numeric(),
    chunk_end = numeric(),
    detail = character()
  )
}

.parquet_data_end <- function(path) {
  path <- .parquet_check_path(path, must_exist = TRUE)
  size <- file.size(path)
  if (is.na(size) || size < 12) {
    cli::cli_abort("{.path {path}} is too short to be a Parquet file.")
  }
  # Seek, never read: this must stay O(1) on a 15 GB file.
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  head <- readBin(con, "raw", n = 4)
  if (!identical(head, charToRaw("PAR1"))) {
    cli::cli_abort("{.path {path}} does not start with the Parquet magic.")
  }
  seek(con, size - 8)
  tail <- readBin(con, "raw", n = 8)
  # Compare raws, not strings: rawToChar() can abort on arbitrary bytes.
  if (!identical(tail[5:8], charToRaw("PAR1"))) {
    cli::cli_abort("{.path {path}} does not end with the Parquet magic.")
  }
  # Decode uint32 in double precision to avoid signed 32-bit NA/negative wrap.
  b <- as.numeric(tail[1:4])
  footer_len <- b[1] + b[2] * 256 + b[3] * 65536 + b[4] * 16777216
  if (!is.finite(footer_len) || footer_len > size - 12) {
    cli::cli_abort(
      "{.path {path}} has an invalid footer length ({footer_len} bytes)."
    )
  }
  size - 8 - footer_len
}

.parquet_offset_anomalies <- function(chunks, data_end) {
  if (!is.data.frame(chunks)) {
    cli::cli_abort("{.arg chunks} must be a data frame.")
  }
  ok_end <- is.numeric(data_end) &&
    length(data_end) == 1L &&
    is.finite(data_end) &&
    data_end >= 4
  if (!ok_end) {
    cli::cli_abort("{.arg data_end} must be a single finite number >= 4.")
  }
  empty <- .parquet_empty_anomalies()
  needed <- c(
    "row_group",
    "column",
    "data_page_offset",
    "dictionary_page_offset",
    "total_compressed_size"
  )
  missing <- setdiff(needed, names(chunks))
  if (length(missing) > 0) {
    cli::cli_abort(
      "Parquet metadata is missing column{?s} {.field {missing}}."
    )
  }
  if (nrow(chunks) == 0) {
    return(empty)
  }
  tbl <- tibble::as_tibble(chunks)
  rg <- tbl$row_group
  col <- tbl$column
  if (anyNA(rg) || any(!is.finite(rg)) || anyNA(col) || any(!is.finite(col))) {
    cli::cli_abort(
      "Parquet metadata has missing or non-finite {.field row_group} or
       {.field column} indices."
    )
  }
  c_start <- dplyr::coalesce(
    as.numeric(tbl$dictionary_page_offset),
    as.numeric(tbl$data_page_offset)
  )
  c_size <- as.numeric(tbl$total_compressed_size)
  if (anyNA(c_start) || any(!is.finite(c_start))) {
    cli::cli_abort(
      "Parquet metadata has missing or non-finite chunk offsets."
    )
  }
  if (anyNA(c_size) || any(!is.finite(c_size))) {
    cli::cli_abort(
      "Parquet metadata has missing or non-finite chunk sizes."
    )
  }
  if (any(c_size < 0)) {
    cli::cli_abort(
      "Parquet metadata has negative {.field total_compressed_size}."
    )
  }
  tbl |>
    dplyr::mutate(
      chunk_start = c_start,
      chunk_end = chunk_start + c_size
    ) |>
    dplyr::arrange(row_group, column) |>
    # The 4-byte "PAR1" magic precedes the first chunk.
    dplyr::mutate(prev_end = dplyr::lag(chunk_end, default = 4)) |>
    dplyr::mutate(
      issue = dplyr::case_when(
        chunk_start < prev_end ~ "offset_overlap",
        chunk_end > data_end ~ "offset_past_data",
        .default = NA_character_
      ),
      detail = dplyr::case_when(
        issue == "offset_overlap" ~ paste0(
          "column ",
          column,
          " starts at ",
          chunk_start,
          " but the previous chunk ends at ",
          prev_end
        ),
        issue == "offset_past_data" ~ paste0(
          "column ",
          column,
          " ends at ",
          chunk_end,
          " past the ",
          data_end,
          "-byte data section"
        ),
        .default = NA_character_
      )
    ) |>
    dplyr::filter(!is.na(issue)) |>
    dplyr::select(
      row_group,
      column,
      issue,
      chunk_start,
      chunk_end,
      detail
    ) |>
    vctrs::vec_cast(empty)
}

.parquet_read_anomalies <- function(path) {
  reader <- tryCatch(
    arrow::ParquetFileReader$create(path),
    error = function(cnd) cnd
  )
  if (inherits(reader, "error")) {
    return(tibble::tibble(
      row_group = NA_integer_,
      column = NA_integer_,
      issue = "row_group_unreadable",
      chunk_start = NA_real_,
      chunk_end = NA_real_,
      detail = conditionMessage(reader)
    ))
  }
  groups <- seq_len(reader$num_row_groups) - 1L
  out <- purrr::map(groups, function(group) {
    tryCatch(
      {
        reader$ReadRowGroup(group)
        NULL
      },
      error = function(cnd) {
        tibble::tibble(
          row_group = group,
          column = NA_integer_,
          issue = "row_group_unreadable",
          chunk_start = NA_real_,
          chunk_end = NA_real_,
          detail = conditionMessage(cnd)
        )
      }
    )
  }) |>
    purrr::list_rbind()
  if (nrow(out) == 0L) {
    return(.parquet_empty_anomalies())
  }
  out
}
