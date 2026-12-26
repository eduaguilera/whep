#' Resolve how many parallel workers a forked call may use.
#'
#' @description
#' Every forked-parallel call site in the package has to satisfy the same
#' two constraints, so they are resolved here once instead of being
#' re-derived per site.
#'
#' `parallel::mclapply()` forks, which is unavailable on Windows, so it
#' degenerates to a serial run there and the worker count must be one.
#'
#' `parallel:::.check_ncores()` aborts as soon as more than two processes
#' are requested while the environment variable `_R_CHECK_LIMIT_CORES_`
#' holds any value other than `"false"`. `R CMD check --as-cran` sets it,
#' and so do CRAN's own machines, whose policy caps a package at two
#' cores. A call site that ignores it turns an ordinary check run into a
#' hard error on any host with more than four cores.
#'
#' @param requested Number of workers asked for, or `NULL` to derive a
#'   default from `parallel::detectCores()`.
#' @return A single positive integer: `1` on Windows, at most `2` while
#'   the check core limit is in force, and otherwise `requested` (or half
#'   the detected cores when `requested` is `NULL`).
#' @noRd
.parallel_workers <- function(requested = NULL) {
  if (.is_windows()) {
    return(1L)
  }
  raw <- if (is.null(requested)) {
    .detect_half_cores()
  } else {
    .parse_worker_count(requested)
  }
  n <- if (!is.finite(raw) || raw < 1) 1 else floor(raw)
  if (.core_limit_in_force()) {
    n <- min(n, 2)
  }
  as.integer(min(n, .Machine$integer.max))
}

.detect_half_cores <- function() {
  detected <- parallel::detectCores()
  if (!is.numeric(detected) || length(detected) != 1L || !is.finite(detected)) {
    return(1)
  }
  floor(detected / 2)
}

.parse_worker_count <- function(requested) {
  if (is.factor(requested)) {
    requested <- as.character(requested)
  }
  if (
    !is.atomic(requested) || is.logical(requested) || length(requested) != 1L
  ) {
    return(1)
  }
  val <- suppressWarnings(as.numeric(requested))
  if (length(val) != 1L || !is.finite(val)) {
    return(1)
  }
  val
}

# TRUE while a core limit applies. Same test as parallel's own private
# guard: the variable counts as set unless it is empty or reads "false",
# case-insensitively.
.core_limit_in_force <- function() {
  chk <- tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_", ""))
  nzchar(chk) && chk != "false"
}

# Wrapped so the no-fork branch stays reachable from a test on Linux.
.is_windows <- function() {
  .Platform$OS.type == "windows"
}
