# Package-wide structural guard for CRAN `_R_CHECK_DEPENDS_ONLY_=true` (#190).
#
# Every package listed in DESCRIPTION `Suggests` (other than `testthat` itself)
# is optional at check time. A `test_that()` block, helper, or top-level setup
# expression that calls into a `Suggests` package without first guarding it via
# `testthat::skip_if_not_installed()` or `requireNamespace()` fails CRAN's
# no-Suggests check. This file audits every test and helper script by AST so
# unguarded `Suggests` references cannot slip in unnoticed.

.sg_find_description <- function() {
  src <- file.path("..", "..", "DESCRIPTION")
  if (file.exists(src)) {
    return(src)
  }
  installed <- system.file("DESCRIPTION", package = "whep")
  if (nzchar(installed) && file.exists(installed)) {
    return(installed)
  }
  testthat::skip("DESCRIPTION is not available")
}

.sg_suggests_packages <- function(desc_path) {
  raw <- read.dcf(desc_path, fields = "Suggests")[1L, "Suggests"]
  if (is.na(raw) || !nzchar(raw)) {
    return(character())
  }
  pkgs <- trimws(unlist(strsplit(raw, ",", fixed = TRUE), use.names = FALSE))
  pkgs <- sub("\\s*\\(.*\\)$", "", pkgs)
  sort(unique(setdiff(pkgs[nzchar(pkgs)], "testthat")))
}

.sg_call_head <- function(expr) {
  if (!is.call(expr)) {
    return(NA_character_)
  }
  head <- expr[[1L]]
  if (is.symbol(head)) {
    return(as.character(head))
  }
  if (
    is.call(head) &&
      is.symbol(head[[1L]]) &&
      as.character(head[[1L]]) %in% c("::", ":::")
  ) {
    return(as.character(head[[3L]]))
  }
  NA_character_
}

.sg_is_fun_def <- function(expr) {
  is.call(expr) &&
    is.symbol(expr[[1L]]) &&
    as.character(expr[[1L]]) %in% c("<-", "=") &&
    is.symbol(expr[[2L]]) &&
    is.call(expr[[3L]]) &&
    is.symbol(expr[[3L]][[1L]]) &&
    identical(as.character(expr[[3L]][[1L]]), "function")
}

.sg_call_children <- function(expr) {
  if (!is.call(expr) && !is.pairlist(expr)) {
    return(list())
  }
  els <- as.list(expr)
  keep <- vapply(
    els,
    function(el) !missing(el) && (is.call(el) || is.pairlist(el)),
    logical(1L)
  )
  els[keep]
}

.sg_char_arg <- function(arg) {
  if (is.character(arg)) {
    return(arg)
  }
  if (
    is.call(arg) &&
      is.symbol(arg[[1L]]) &&
      identical(as.character(arg[[1L]]), "c")
  ) {
    els <- as.list(arg)[-1L]
    return(unlist(purrr::keep(els, is.character), use.names = FALSE))
  }
  character()
}

.sg_named_or_pos_arg <- function(expr, names, pos = 1L) {
  args <- as.list(expr)[-1L]
  arg_names <- names(args)
  if (!is.null(arg_names)) {
    hit <- intersect(names, arg_names)
    if (length(hit) > 0L) {
      return(args[[hit[[1L]]]])
    }
  }
  if (length(args) >= pos) {
    return(args[[pos]])
  }
  NULL
}

.sg_guarded_in_cond <- function(cond) {
  if (!is.call(cond)) {
    return(character())
  }
  head_nm <- .sg_call_head(cond)
  if (is.na(head_nm)) {
    return(character())
  }
  if (head_nm %in% c("requireNamespace", "is_installed")) {
    arg <- .sg_named_or_pos_arg(cond, c("package", "pkg"))
    return(.sg_char_arg(arg))
  }
  if (identical(head_nm, "(") && length(cond) >= 2L) {
    return(.sg_guarded_in_cond(cond[[2L]]))
  }
  if (head_nm %in% c("&&", "&") && length(cond) >= 3L) {
    return(union(
      .sg_guarded_in_cond(cond[[2L]]),
      .sg_guarded_in_cond(cond[[3L]])
    ))
  }
  character()
}

.sg_negated_guard_cond <- function(cond) {
  if (!is.call(cond)) {
    return(character())
  }
  head_nm <- .sg_call_head(cond)
  if (identical(head_nm, "(") && length(cond) >= 2L) {
    return(.sg_negated_guard_cond(cond[[2L]]))
  }
  if (identical(head_nm, "!") && length(cond) >= 2L) {
    return(.sg_guarded_in_cond(cond[[2L]]))
  }
  character()
}

.sg_expr_has_exit <- function(expr) {
  if (!is.call(expr)) {
    return(FALSE)
  }
  exits <- c(
    "skip",
    "skip_if",
    "skip_if_not",
    "return",
    "stop",
    "cli_abort",
    "abort"
  )
  if (.sg_call_head(expr) %in% exits) {
    return(TRUE)
  }
  any(vapply(.sg_call_children(expr), .sg_expr_has_exit, logical(1L)))
}

.sg_stmt_guards <- function(stmt) {
  if (!is.call(stmt)) {
    return(character())
  }
  head_nm <- .sg_call_head(stmt)
  if (is.na(head_nm)) {
    return(character())
  }
  if (head_nm %in% c("skip_if_not_installed", "check_installed")) {
    return(.sg_char_arg(.sg_named_or_pos_arg(stmt, c("pkg", "package"))))
  }
  if (identical(head_nm, "skip_if_not") && length(stmt) >= 2L) {
    return(.sg_guarded_in_cond(stmt[[2L]]))
  }
  if (identical(head_nm, "skip_if") && length(stmt) >= 2L) {
    return(.sg_negated_guard_cond(stmt[[2L]]))
  }
  if (
    identical(head_nm, "if") &&
      length(stmt) == 3L &&
      .sg_expr_has_exit(stmt[[3L]])
  ) {
    return(.sg_negated_guard_cond(stmt[[2L]]))
  }
  character()
}

.sg_direct_pkg_ref <- function(expr, suggests) {
  if (!is.call(expr)) {
    return(character())
  }
  head <- expr[[1L]]
  if (is.symbol(head) && as.character(head) %in% c("::", ":::")) {
    return(intersect(as.character(expr[[2L]]), suggests))
  }
  head_nm <- .sg_call_head(expr)
  if (is.na(head_nm)) {
    return(character())
  }
  if (head_nm %in% c("library", "require")) {
    arg <- .sg_named_or_pos_arg(expr, "package")
    pkg <- if (is.symbol(arg)) as.character(arg) else .sg_char_arg(arg)
    return(intersect(pkg, suggests))
  }
  if (head_nm %in% c("loadNamespace", "attachNamespace", "getExportedValue")) {
    arg <- .sg_named_or_pos_arg(expr, c("package", "ns"))
    return(intersect(.sg_char_arg(arg), suggests))
  }
  if (identical(head_nm, "getFromNamespace")) {
    arg <- .sg_named_or_pos_arg(expr, "ns", pos = 2L)
    return(intersect(.sg_char_arg(arg), suggests))
  }
  if (head_nm %in% c("local_mocked_bindings", "with_mocked_bindings")) {
    args <- as.list(expr)[-1L]
    if (!is.null(names(args)) && ".package" %in% names(args)) {
      return(intersect(.sg_char_arg(args[[".package"]]), suggests))
    }
  }
  character()
}

.sg_trigger_names <- function(suggests, helper_reqs) {
  non_empty <- names(helper_reqs)[lengths(helper_reqs) > 0L]
  c(
    suggests,
    non_empty,
    "library",
    "require",
    "loadNamespace",
    "attachNamespace",
    "getFromNamespace",
    "getExportedValue",
    "local_mocked_bindings",
    "with_mocked_bindings"
  )
}

.sg_may_ref_suggests <- function(expr, triggers) {
  any(all.names(expr, unique = TRUE) %in% triggers)
}

.sg_unguarded_in_block <- function(stmts, suggests, guarded, helper_reqs) {
  triggers <- .sg_trigger_names(suggests, helper_reqs)
  state <- purrr::reduce(
    stmts,
    function(acc, stmt) {
      missed <- if (.sg_may_ref_suggests(stmt, triggers)) {
        .sg_unguarded_in_expr(stmt, suggests, acc$guarded, helper_reqs)
      } else {
        character()
      }
      list(
        guarded = union(acc$guarded, .sg_stmt_guards(stmt)),
        unguarded = union(acc$unguarded, missed)
      )
    },
    .init = list(guarded = guarded, unguarded = character())
  )
  state$unguarded
}

.sg_unguarded_in_if <- function(expr, suggests, guarded, helper_reqs) {
  cond <- expr[[2L]]
  in_cond <- .sg_unguarded_in_expr(cond, suggests, guarded, helper_reqs)
  then_guarded <- union(guarded, .sg_guarded_in_cond(cond))
  in_then <- .sg_unguarded_in_expr(
    expr[[3L]],
    suggests,
    then_guarded,
    helper_reqs
  )
  in_else <- if (length(expr) >= 4L) {
    else_guarded <- union(guarded, .sg_negated_guard_cond(cond))
    .sg_unguarded_in_expr(expr[[4L]], suggests, else_guarded, helper_reqs)
  } else {
    character()
  }
  unique(c(in_cond, in_then, in_else))
}

.sg_unguarded_in_expr <- function(
  expr,
  suggests,
  guarded = character(),
  helper_reqs = list(),
  skip_test_blocks = FALSE
) {
  if (!is.call(expr) && !is.pairlist(expr)) {
    return(character())
  }
  if (!.sg_may_ref_suggests(expr, .sg_trigger_names(suggests, helper_reqs))) {
    return(character())
  }
  if (is.pairlist(expr)) {
    kids <- lapply(
      .sg_call_children(expr),
      .sg_unguarded_in_expr,
      suggests = suggests,
      guarded = guarded,
      helper_reqs = helper_reqs,
      skip_test_blocks = skip_test_blocks
    )
    return(unique(unlist(kids, use.names = FALSE)))
  }
  head <- expr[[1L]]
  if (is.symbol(head) && as.character(head) %in% c("::", ":::")) {
    return(setdiff(.sg_direct_pkg_ref(expr, suggests), guarded))
  }
  head_nm <- .sg_call_head(expr)
  if (skip_test_blocks && head_nm %in% c("test_that", "describe")) {
    return(character())
  }
  if (identical(head_nm, "{")) {
    return(.sg_unguarded_in_block(
      as.list(expr)[-1L],
      suggests,
      guarded,
      helper_reqs
    ))
  }
  if (identical(head_nm, "if") && length(expr) >= 3L) {
    return(.sg_unguarded_in_if(expr, suggests, guarded, helper_reqs))
  }
  direct <- setdiff(.sg_direct_pkg_ref(expr, suggests), guarded)
  via_helper <- if (
    is.symbol(head) && as.character(head) %in% names(helper_reqs)
  ) {
    setdiff(helper_reqs[[as.character(head)]], guarded)
  } else {
    character()
  }
  kids <- lapply(
    .sg_call_children(expr),
    .sg_unguarded_in_expr,
    suggests = suggests,
    guarded = guarded,
    helper_reqs = helper_reqs,
    skip_test_blocks = skip_test_blocks
  )
  unique(c(direct, via_helper, unlist(kids, use.names = FALSE)))
}

.sg_extract_funs <- function(exprs) {
  defs <- purrr::keep(as.list(exprs), .sg_is_fun_def)
  stats::setNames(
    purrr::map(defs, function(e) e[[3L]]),
    vapply(defs, function(e) as.character(e[[2L]]), character(1L))
  )
}

.sg_resolve_helper_step <- function(reqs, funs, suggests) {
  updated <- purrr::map(funs, function(fn_expr) {
    body_expr <- if (length(fn_expr) >= 3L) fn_expr[[3L]] else fn_expr
    .sg_unguarded_in_expr(body_expr, suggests, character(), reqs)
  })
  next_reqs <- utils::modifyList(reqs, updated)
  if (identical(next_reqs, reqs)) {
    next_reqs
  } else {
    .sg_resolve_helper_step(next_reqs, funs, suggests)
  }
}

.sg_resolve_helper_reqs <- function(funs, suggests, base_reqs = list()) {
  if (length(funs) == 0L) {
    return(base_reqs)
  }
  init <- utils::modifyList(
    base_reqs,
    stats::setNames(rep(list(character()), length(funs)), names(funs))
  )
  .sg_resolve_helper_step(init, funs, suggests)
}

.sg_find_test_blocks <- function(expr) {
  if (!is.call(expr) && !is.pairlist(expr)) {
    return(list())
  }
  if (.sg_is_fun_def(expr)) {
    return(list())
  }
  if (!any(all.names(expr, unique = TRUE) %in% c("test_that", "describe"))) {
    return(list())
  }
  if (.sg_call_head(expr) %in% c("test_that", "describe")) {
    return(list(expr))
  }
  unlist(
    lapply(.sg_call_children(expr), .sg_find_test_blocks),
    recursive = FALSE
  )
}

.sg_audit_exprs <- function(exprs, file_label, suggests, base_reqs = list()) {
  funs <- .sg_extract_funs(exprs)
  reqs <- .sg_resolve_helper_reqs(funs, suggests, base_reqs)
  non_defs <- purrr::discard(as.list(exprs), .sg_is_fun_def)

  top_state <- purrr::reduce(
    non_defs,
    function(acc, expr) {
      missed <- .sg_unguarded_in_expr(
        expr,
        suggests,
        acc$guarded,
        reqs,
        skip_test_blocks = TRUE
      )
      list(
        guarded = union(acc$guarded, .sg_stmt_guards(expr)),
        unguarded = union(acc$unguarded, missed)
      )
    },
    .init = list(guarded = character(), unguarded = character())
  )

  top_hits <- if (length(top_state$unguarded) > 0L) {
    sprintf(
      "%s [top-level]: %s",
      file_label,
      paste(sort(top_state$unguarded), collapse = ", ")
    )
  } else {
    character()
  }

  blocks <- unlist(
    purrr::map(non_defs, .sg_find_test_blocks),
    recursive = FALSE
  )
  block_hits <- purrr::map_chr(blocks, function(blk) {
    desc <- if (length(blk) >= 2L && is.character(blk[[2L]])) {
      blk[[2L]]
    } else {
      "<test_that>"
    }
    body_expr <- if (length(blk) >= 3L) blk[[3L]] else blk
    missed <- .sg_unguarded_in_expr(body_expr, suggests, character(), reqs)
    if (length(missed) == 0L) {
      return(NA_character_)
    }
    sprintf(
      "%s [%s]: %s",
      file_label,
      desc,
      paste(sort(missed), collapse = ", ")
    )
  })
  c(top_hits, stats::na.omit(block_hits))
}

.sg_audit_directory <- function(test_dir, suggests) {
  helper_files <- sort(list.files(
    test_dir,
    pattern = "^(helper_|setup).*\\.R$",
    full.names = TRUE
  ))
  helper_exprs <- purrr::map(helper_files, parse, keep.source = FALSE)
  all_helper_funs <- unlist(
    purrr::map(helper_exprs, .sg_extract_funs),
    recursive = FALSE
  )
  helper_reqs <- .sg_resolve_helper_reqs(all_helper_funs, suggests)

  helper_hits <- purrr::map2(
    helper_exprs,
    basename(helper_files),
    function(ex, lbl) .sg_audit_exprs(ex, lbl, suggests, helper_reqs)
  )

  test_files <- sort(list.files(
    test_dir,
    pattern = "^test_.*\\.R$",
    full.names = TRUE
  ))
  test_hits <- purrr::map(test_files, function(path) {
    ex <- parse(path, keep.source = FALSE)
    .sg_audit_exprs(ex, basename(path), suggests, helper_reqs)
  })

  unlist(c(helper_hits, test_hits), use.names = FALSE)
}

# Tests ------------------------------------------------------------------

testthat::test_that("Suggests audit parses DESCRIPTION and sees the test suite", {
  suggests <- .sg_suggests_packages(.sg_find_description())
  test_files <- list.files(
    testthat::test_path(),
    pattern = "^test_.*\\.R$",
    full.names = TRUE
  )

  testthat::expect_gt(length(suggests), 10L)
  testthat::expect_false("testthat" %in% suggests)
  testthat::expect_gt(length(test_files), 100L)
})

testthat::test_that("Suggests audit catches unguarded calls and accepts valid guards", {
  suggests <- c("pointblank", "sf", "ncdf4")

  unguarded_direct <- .sg_audit_exprs(
    parse(
      text = '
      testthat::test_that("unguarded direct", {
        pointblank::expect_col_exists(tibble::tibble(x = 1), "x")
      })
    '
    ),
    "probe.R",
    suggests
  )
  testthat::expect_length(unguarded_direct, 1L)
  testthat::expect_match(unguarded_direct, "pointblank", fixed = TRUE)

  late_guard <- .sg_audit_exprs(
    parse(
      text = '
      testthat::test_that("guard after call", {
        sf::st_point(c(0, 0))
        testthat::skip_if_not_installed("sf")
      })
    '
    ),
    "probe.R",
    suggests
  )
  testthat::expect_length(late_guard, 1L)
  testthat::expect_match(late_guard, "sf", fixed = TRUE)

  via_helper <- .sg_audit_exprs(
    parse(
      text = '
      .make_nc <- function() ncdf4::nc_open("x.nc")
      testthat::test_that("unguarded helper call", {
        .make_nc()
      })
      testthat::test_that("guarded helper call", {
        testthat::skip_if_not_installed("ncdf4")
        .make_nc()
      })
    '
    ),
    "probe.R",
    suggests
  )
  testthat::expect_length(via_helper, 1L)
  testthat::expect_match(via_helper, "unguarded helper call", fixed = TRUE)

  unguarded_top <- .sg_audit_exprs(
    parse(
      text = '
      x <- sf::st_point(c(0, 0))
      testthat::test_that("clean", {
        testthat::expect_true(TRUE)
      })
    '
    ),
    "probe.R",
    suggests
  )
  testthat::expect_length(unguarded_top, 1L)
  testthat::expect_match(unguarded_top, "top-level", fixed = TRUE)

  unguarded_loaders <- .sg_audit_exprs(
    parse(
      text = '
      testthat::test_that("library call", {
        library(sf)
      })
      testthat::test_that("loadNamespace call", {
        loadNamespace("ncdf4")
      })
      testthat::test_that("mocked package call", {
        testthat::local_mocked_bindings(foo = function() 1, .package = "sf")
      })
    '
    ),
    "probe.R",
    suggests
  )
  testthat::expect_length(unguarded_loaders, 3L)
  testthat::expect_match(unguarded_loaders[[1L]], "sf", fixed = TRUE)
  testthat::expect_match(unguarded_loaders[[2L]], "ncdf4", fixed = TRUE)
  testthat::expect_match(unguarded_loaders[[3L]], "sf", fixed = TRUE)

  guarded_clean <- .sg_audit_exprs(
    parse(
      text = '
      .self_guarded <- function() {
        testthat::skip_if_not_installed("ncdf4")
        ncdf4::nc_open("x.nc")
      }
      testthat::test_that("skip_if_not_installed before call", {
        testthat::skip_if_not_installed("pointblank")
        pointblank::expect_col_exists(tibble::tibble(x = 1), "x")
      })
      testthat::test_that("requireNamespace branch", {
        if (requireNamespace("pointblank", quietly = TRUE)) {
          pointblank::expect_col_exists(tibble::tibble(x = 1), "x")
        }
      })
      testthat::test_that("self-guarded helper", {
        .self_guarded()
      })
      testthat::test_that("imports package needs no guard", {
        dplyr::tibble(x = 1)
      })
    '
    ),
    "probe.R",
    suggests
  )
  testthat::expect_identical(guarded_clean, character(0L))
})

testthat::test_that("every Suggests call in tests/testthat/ is guarded per test block", {
  suggests <- .sg_suggests_packages(.sg_find_description())
  offenders <- .sg_audit_directory(testthat::test_path(), suggests)

  testthat::expect_identical(
    offenders,
    character(0L),
    info = paste(
      c(
        "Unguarded Suggests calls in tests/testthat/:",
        offenders
      ),
      collapse = "\n"
    )
  )
})

# R/ and Rd examples Suggests guard regressions (#190) -------------------

.sg_read_rd <- function(topic) {
  src <- file.path("..", "..", "man", paste0(topic, ".Rd"))
  if (file.exists(src)) {
    return(tools::parse_Rd(src))
  }
  db <- tools::Rd_db("whep")
  key <- paste0(topic, ".Rd")
  if (key %in% names(db)) {
    return(db[[key]])
  }
  testthat::skip(paste("Rd topic", topic, "is not available"))
}

.sg_rd_example_exprs <- function(topic) {
  rd <- .sg_read_rd(topic)
  tmp <- withr::local_tempfile(fileext = ".R")
  tools::Rd2ex(
    rd,
    out = tmp,
    commentDontrun = FALSE,
    commentDonttest = FALSE
  )
  parse(tmp, keep.source = FALSE)
}

.sg_expect_guard <- function(
  expr,
  expected_pkgs,
  forbidden_pkgs = character()
) {
  seen <- new.env(parent = emptyenv())
  seen$pkg <- character()
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      seen$pkg <- c(seen$pkg, pkg)
      cli::cli_abort("Stubbed missing Suggests.", class = "whep_sg_stub")
    },
    .package = "rlang"
  )
  testthat::expect_error(expr, class = "whep_sg_stub")
  testthat::expect_true(
    all(expected_pkgs %in% seen$pkg),
    info = sprintf(
      "Expected check_installed(%s); saw (%s)",
      paste(expected_pkgs, collapse = ", "),
      paste(seen$pkg, collapse = ", ")
    )
  )
  if (length(forbidden_pkgs) > 0L) {
    testthat::expect_false(
      any(forbidden_pkgs %in% seen$pkg),
      info = sprintf(
        "Unexpected check_installed(%s)",
        paste(intersect(forbidden_pkgs, seen$pkg), collapse = ", ")
      )
    )
  }
}

testthat::test_that("plot_input_output Rd examples guard ggplot2 and patchwork", {
  reqs <- list(
    plot_input_output = "ggplot2",
    plot_input_output_livestock = "ggplot2",
    plot_input_output_system = "ggplot2",
    plot_input_output_land_panel = c("ggplot2", "patchwork"),
    plot_input_output_total_panel = c("ggplot2", "patchwork"),
    plot_input_output_four_panel = c("ggplot2", "patchwork")
  )
  suggests <- c("ggplot2", "patchwork")

  for (topic in names(reqs)) {
    exprs <- .sg_rd_example_exprs(topic)
    missed <- .sg_unguarded_in_block(
      as.list(exprs),
      suggests = suggests,
      guarded = character(),
      helper_reqs = reqs
    )
    testthat::expect_identical(
      missed,
      character(0L),
      info = sprintf(
        "%s.Rd \\examples{} has unguarded Suggests: %s",
        topic,
        paste(missed, collapse = ", ")
      )
    )
  }
})

testthat::test_that("input_output_plots functions guard ggplot2 and patchwork", {
  .sg_expect_guard(whep::plot_input_output(example = TRUE), "ggplot2")
  .sg_expect_guard(
    whep::plot_input_output_livestock(example = TRUE),
    "ggplot2"
  )
  .sg_expect_guard(whep::plot_input_output_system(example = TRUE), "ggplot2")

  plot_df <- tibble::tibble(Year = c(2000, 2001), MgN = c(1, 2), Type = "A")
  .sg_expect_guard(
    whep:::.stacked_area_plot(plot_df, fill_values = c(A = "red")),
    "ggplot2"
  )
  .sg_expect_guard(whep:::.input_output_divider(), "ggplot2")
  .sg_expect_guard(
    whep:::.input_output_two_panel(
      list(labels = list(y = "Gg N")),
      list(labels = list(y = "Gg N")),
      c("a", "b"),
      "cap"
    ),
    "patchwork"
  )
  .sg_expect_guard(
    whep:::.input_output_four_panel_cross(NULL, NULL, NULL, NULL),
    "patchwork"
  )
})

testthat::test_that("luh2_landuse NetCDF paths guard ncdf4 while example stays light", {
  testthat::local_mocked_bindings(
    .luh2_zenodo_states = function(...) {
      cli::cli_abort("Must not download before check_installed.")
    },
    .luh2_local_states_nc = function() NULL,
    .package = "whep"
  )
  .sg_expect_guard(whep::read_luh2_landuse(years = 2000L), "ncdf4")
  .sg_expect_guard(
    whep:::.luh2_read_states_nc("nonexistent.nc", years = 2000L),
    "ncdf4"
  )
  .sg_expect_guard(
    whep:::.luh2_read_states_nc_year("nonexistent.nc", 2000L),
    "ncdf4"
  )
  .sg_expect_guard(whep:::.luh2_nc_source_id("nonexistent.nc"), "ncdf4")
  .sg_expect_guard(whep:::.luh2_time_len_nc("nonexistent.nc"), "ncdf4")

  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      cli::cli_abort("Unexpected check_installed.", class = "whep_sg_stub")
    },
    .package = "rlang"
  )
  testthat::expect_s3_class(whep::read_luh2_landuse(example = TRUE), "tbl_df")
})

testthat::test_that("feed_lpjml NetCDF paths guard ncdf4 while examples stay light", {
  .sg_expect_guard(
    whep::build_grass_availability_lpjml(
      run_dir = "/nonexistent",
      years = 2000L
    ),
    "ncdf4"
  )
  .sg_expect_guard(
    whep::read_lpjml_grass_productivity(
      run_dir = "/nonexistent",
      years = 2000L
    ),
    "ncdf4"
  )
  .sg_expect_guard(
    whep:::.read_lpjml_grass_npp("/nonexistent", 2000L, 1901L),
    "ncdf4"
  )
  .sg_expect_guard(
    whep:::.read_lpjml_grass_prod_nc(
      "/nonexistent.nc",
      "Tropical C4 grass",
      2000L,
      1901L
    ),
    "ncdf4"
  )
  .sg_expect_guard(
    whep:::.read_lpjml_bands(
      "/nonexistent.nc",
      "NPP",
      "rainfed grassland",
      2000L,
      1901L
    ),
    "ncdf4"
  )

  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      cli::cli_abort("Unexpected check_installed.", class = "whep_sg_stub")
    },
    .package = "rlang"
  )
  testthat::expect_s3_class(
    whep::build_grass_availability_lpjml(example = TRUE),
    "tbl_df"
  )
  testthat::expect_s3_class(
    whep::read_lpjml_grass_productivity(example = TRUE),
    "tbl_df"
  )
})

testthat::test_that("polity_containment_diag geometry paths guard sf and s2", {
  fake_sf <- structure(
    tibble::tibble(polity_code = c("CHN-1950-2025", "HKG-1898-2025")),
    class = c("sf", "tbl_df", "tbl", "data.frame")
  )
  testthat::local_mocked_bindings(
    .sf_namespace_available = function() TRUE,
    .package = "whep"
  )
  .sg_expect_guard(
    whep::diagnose_containment_overlap(
      c("CHN-1950-2025", "HKG-1898-2025"),
      years = 1997L,
      polities = fake_sf
    ),
    "sf"
  )
  .sg_expect_guard(
    whep:::.pcd_pair_geodesic("CHN-1950-2025", "HKG-1898-2025", fake_sf),
    "sf"
  )
  .sg_expect_guard(whep:::.pcd_pair_sf(NULL, NULL, FALSE, FALSE), "sf")
  .sg_expect_guard(whep:::.pcd_area_km2(list()), "sf")
  .sg_expect_guard(whep:::.pcd_pair_s2(NULL, NULL, FALSE, FALSE), "s2")
  .sg_expect_guard(whep:::.pcd_to_s2(list()), c("sf", "s2"))

  # Graph-only mode (polities = NULL) must not require sf or s2.
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      cli::cli_abort("Unexpected check_installed.", class = "whep_sg_stub")
    },
    .package = "rlang"
  )
  res <- whep::diagnose_containment_overlap(
    c("CHN-1950-2025", "HKG-1898-2025"),
    years = 1997L
  )
  testthat::expect_identical(nrow(res), 1L)
})

testthat::test_that("Spanish typology modules guard plotting packages on map/plot branches", {
  testthat::local_mocked_bindings(
    .provinces_shapefile = function(...) {
      cli::cli_abort("Must not download shapefile before check_installed.")
    },
    .package = "whep"
  )

  # Typologies_Julia.R
  .sg_expect_guard(
    whep::create_typologies_grafs_spain(make_map = TRUE, example = FALSE),
    c("sf", "ggplot2")
  )
  .sg_expect_guard(whep:::.read_spain_provinces("fake.shp"), "sf")

  ind_j <- tibble::tibble(
    Year = 1980,
    Province_name = "Lugo",
    Livestock_density = 0.1,
    Productivity_kgN_ha = 90,
    Semi_nat_share = 0.2,
    Imported_feed_share = 0.1
  )
  .sg_expect_guard(
    whep:::.assign_decision_tree(
      ind_j[, c("Year", "Province_name", "Livestock_density")],
      ind_j[, c("Year", "Province_name", "Productivity_kgN_ha")],
      ind_j[, c("Year", "Province_name", "Semi_nat_share")],
      ind_j[, c("Year", "Province_name", "Imported_feed_share")],
      sf_provinces = tibble::tibble(name = "Lugo"),
      year = 1980
    ),
    c("ggplot2", "sf")
  )

  # Typologies_Josette.R
  .sg_expect_guard(
    whep::create_typologies_of_josette(make_map = TRUE, example = FALSE),
    c("sf", "ggplot2")
  )
  .sg_expect_guard(
    whep::create_typologies_of_josette(make_map = FALSE, example = FALSE),
    expected_pkgs = "ggplot2",
    forbidden_pkgs = "sf"
  )
  .sg_expect_guard(
    whep:::.create_typologies_map_josette(tibble::tibble(), "fake.shp", 1980),
    c("sf", "ggplot2")
  )
  .sg_expect_guard(
    whep:::.create_bar_plots_inputs(
      tibble::tibble(),
      tibble::tibble(),
      tibble::tibble()
    ),
    "ggplot2"
  )

  # typologies_spain.R
  .sg_expect_guard(
    whep:::create_typologies_spain(
      n_prov_destiny = tibble::tibble(),
      make_map = TRUE
    ),
    c("sf", "ggplot2", "ggpattern")
  )

  # typologies_spain_plot.R (both NULL and existing shapefile paths)
  .sg_expect_guard(
    whep:::create_typo_ts_plot(
      n_prov_destiny = tibble::tibble(),
      shapefile_path = NULL,
      benchmark_years = 2000
    ),
    c("sf", "ggplot2", "ggpattern", "patchwork")
  )

  # Lightweight example / make_map = FALSE paths need no Suggests guards.
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      cli::cli_abort("Unexpected check_installed.", class = "whep_sg_stub")
    },
    .package = "rlang"
  )
  testthat::expect_s3_class(
    whep::create_typologies_grafs_spain(example = TRUE),
    "tbl_df"
  )
  testthat::expect_type(
    whep::create_typologies_of_josette(example = TRUE),
    "list"
  )
  no_map <- whep:::.assign_decision_tree(
    ind_j[, c("Year", "Province_name", "Livestock_density")],
    ind_j[, c("Year", "Province_name", "Productivity_kgN_ha")],
    ind_j[, c("Year", "Province_name", "Semi_nat_share")],
    ind_j[, c("Year", "Province_name", "Imported_feed_share")],
    sf_provinces = NULL,
    year = 1980
  )
  testthat::expect_null(no_map$Typologies_map)
  testthat::expect_identical(
    no_map$Typologies$Typologie,
    "Specialized cropping system"
  )

  flows <- tibble::tibble(
    year = 2000,
    province_name = "Lugo",
    origin = "Cropland",
    destiny = "population_food",
    box = "Cropland",
    mg_n = 50
  )
  stock_df <- tibble::tibble(
    Year = 2000,
    Province_name = "Lugo",
    Livestock_cat = "Pigs",
    Stock_Number = 100
  )
  npp_df <- tibble::tibble(
    Year = 2000,
    Province_name = "Lugo",
    LandUse = "Cropland",
    Prod_MgN = 10,
    Area_ygpit_ha = 100
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) stock_df else npp_df
    },
    .package = "whep"
  )
  res_nomap <- whep:::create_typologies_spain(
    n_prov_destiny = flows,
    make_map = FALSE
  )
  testthat::expect_identical(nrow(res_nomap), 1L)
})

testthat::test_that("create_typo_ts_plot guards Suggests for existing shapefile path", {
  tmp_shp <- withr::local_tempfile(fileext = ".shp")
  file.create(tmp_shp)
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      cli::cli_abort("Must not read pins before check_installed.")
    },
    .package = "whep"
  )
  .sg_expect_guard(
    whep:::create_typo_ts_plot(
      n_prov_destiny = tibble::tibble(),
      shapefile_path = tmp_shp,
      benchmark_years = 2000
    ),
    c("sf", "ggplot2", "ggpattern", "patchwork")
  )
})
