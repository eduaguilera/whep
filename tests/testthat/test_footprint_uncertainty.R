# run_fn that maps an extension vector to a single output cell
# whose value is the total extension.
.linear_run_fn <- function() {
  function(ext) {
    tibble::tibble(target_area = 1L, target_item = 10L, value = sum(ext))
  }
}

.rng_state <- function() {
  if (!exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    return(NULL)
  }
  get(".Random.seed", envir = globalenv(), inherits = FALSE)
}

# Runs `code` as a session that has never drawn a random number. Putting the
# suite's own RNG state back is `with_preserve_seed()`'s job here; only the
# assertion inside `code` is under test.
.with_no_rng_state <- function(code) {
  withr::with_preserve_seed({
    suppressWarnings(rm(list = ".Random.seed", envir = globalenv()))
    force(code)
  })
}

.spread_run <- function(seed = NULL) {
  whep::propagate_fp_uncertainty(
    .linear_run_fn(),
    extensions = c(60, 40),
    cov = 0.2,
    options = list(n = 20, seed = seed)
  )
}

testthat::test_that("zero CoV gives a degenerate (zero-spread) interval", {
  testthat::skip_if_not_installed("pointblank")
  res <- whep::propagate_fp_uncertainty(
    .linear_run_fn(),
    extensions = c(60, 40),
    cov = 0,
    options = list(n = 50, seed = 1)
  )

  res |>
    pointblank::expect_col_exists(
      c("mean", "sd", "cv", "q_low", "q_med", "q_high")
    )
  testthat::expect_equal(res$mean, 100)
  testthat::expect_equal(res$sd, 0)
  testthat::expect_equal(res$q_med, 100)
})

testthat::test_that("positive CoV produces a spread around the base", {
  res <- whep::propagate_fp_uncertainty(
    .linear_run_fn(),
    extensions = c(60, 40),
    cov = 0.2,
    options = list(n = 500, seed = 42)
  )

  testthat::expect_true(res$sd > 0)
  testthat::expect_true(res$q_low < res$q_high)
  # Lognormal factors are mean-one, so the MC mean tracks the base.
  testthat::expect_equal(res$mean, 100, tolerance = 0.05)
})

testthat::test_that("propagation is reproducible under a fixed seed", {
  run <- function() {
    whep::propagate_fp_uncertainty(
      .linear_run_fn(),
      extensions = c(60, 40),
      cov = 0.2,
      options = list(n = 100, seed = 7)
    )
  }
  testthat::expect_equal(run()$sd, run()$sd)
})

testthat::test_that("combine_cov adds components in quadrature", {
  testthat::expect_equal(whep::combine_cov(0.3, 0.4), 0.5)
  testthat::expect_equal(
    whep::combine_cov(c(0.3, 0.0), c(0.4, 0.5)),
    c(0.5, 0.5)
  )
  testthat::expect_error(whep::combine_cov(-0.1, 0.2), "non-negative")
})

testthat::test_that("sensitivity elasticity equals the contribution share", {
  testthat::skip_if_not_installed("pointblank")
  sens <- whep::footprint_sensitivity(
    .linear_run_fn(),
    extensions = c(60, 40)
  )

  sens |> pointblank::expect_col_exists(c("sector", "elasticity"))
  by_sector <- sens |> dplyr::arrange(sector)
  # For a linear total, elasticity to sector i is its share.
  testthat::expect_equal(by_sector$elasticity, c(0.6, 0.4), tolerance = 1e-6)
})

testthat::test_that("a seeded run leaves the caller's RNG state untouched", {
  set.seed(999)
  before <- .rng_state()

  invisible(.spread_run(seed = 1))

  testthat::expect_identical(.rng_state(), before)
})

testthat::test_that("a seeded run does not create .Random.seed from nothing", {
  .with_no_rng_state({
    invisible(.spread_run(seed = 3))
    testthat::expect_null(.rng_state())
  })
})

testthat::test_that("a seeded run ignores the surrounding RNG state", {
  set.seed(1)
  first <- .spread_run(seed = 7)
  set.seed(2)
  second <- .spread_run(seed = 7)

  testthat::expect_equal(first, second)
})

testthat::test_that("an unseeded run keeps consuming the caller's stream", {
  # The seed is restored only when one was asked for. Restoring unconditionally
  # would make consecutive unseeded runs repeat one draw instead of taking
  # independent ones.
  set.seed(11)
  first <- .spread_run()
  second <- .spread_run()

  testthat::expect_false(isTRUE(all.equal(first$sd, second$sd)))
})

testthat::test_that("uncertainty rejects unknown options and non-functions", {
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      .linear_run_fn(),
      c(1, 2),
      options = list(bogus = 1)
    ),
    "Unknown option"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty("not a function", c(1, 2)),
    "must be a function"
  )
})

.probs_run <- function(probs) {
  whep::propagate_fp_uncertainty(
    .linear_run_fn(),
    extensions = c(60, 40),
    cov = 0.2,
    options = list(n = 5, seed = 1, probs = probs)
  )
}

testthat::test_that("malformed probs abort before any draw is computed", {
  # A wrong length used to surface only as an NA q_high, after all n runs.
  testthat::expect_error(.probs_run(c(0.05, 0.95)), "three numbers")
  testthat::expect_error(.probs_run(c(0.025, NA, 0.975)), "three numbers")
  testthat::expect_error(.probs_run("a"), "three numbers")
  testthat::expect_error(.probs_run(c(-0.1, 0.5, 0.975)), "within")
  testthat::expect_error(.probs_run(c(0.025, 0.5, 1.5)), "within")
  # Descending probs used to yield q_low > q_high silently.
  testthat::expect_error(.probs_run(c(0.975, 0.5, 0.025)), "ascending")
})

testthat::test_that("valid custom probs are honoured", {
  res <- .probs_run(c(0.05, 0.5, 0.95))

  testthat::expect_false(is.na(res$q_high))
  testthat::expect_true(res$q_low <= res$q_med)
  testthat::expect_true(res$q_med <= res$q_high)
})

testthat::test_that("propagate_fp_uncertainty aggregates duplicates and zero-fills absent cells", {
  # Cell (2, 20) appears only when ext[2] exceeds threshold; cell (1, 10)
  # receives two flow rows per draw that must sum before draw summarisation.
  run_fn <- function(ext) {
    rows <- tibble::tibble(
      target_area = c(1L, 1L),
      target_item = c(10L, 10L),
      value = c(ext[1] * 0.6, ext[1] * 0.4)
    )
    if (ext[2] > 42) {
      rows <- dplyr::bind_rows(
        rows,
        tibble::tibble(target_area = 2L, target_item = 20L, value = ext[2])
      )
    }
    rows
  }
  probs <- c(0.1, 0.5, 0.9)
  res <- whep::propagate_fp_uncertainty(
    run_fn,
    extensions = c(60, 40),
    cov = c(0.15, 0.25),
    options = list(n = 40L, seed = 99L, probs = probs)
  )

  # Recompute draws explicitly to verify exact mean, sd, cv, and type-7 quantiles.
  fac <- withr::with_preserve_seed({
    set.seed(99L)
    whep:::.lognormal_factors(c(0.15, 0.25), 2L, 40L)
  })
  c1 <- 60 * fac[1L, ]
  raw2 <- 40 * fac[2L, ]
  c2 <- ifelse(raw2 > 42, raw2, 0)
  testthat::expect_equal(res$target_area, c(1L, 2L))
  testthat::expect_equal(res$target_item, c(10L, 20L))
  testthat::expect_equal(res$mean, c(mean(c1), mean(c2)), tolerance = 1e-12)
  testthat::expect_equal(
    res$sd,
    c(stats::sd(c1), stats::sd(c2)),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$q_low,
    c(
      stats::quantile(c1, probs[1L], names = FALSE),
      stats::quantile(c2, probs[1L], names = FALSE)
    ),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$q_med,
    c(
      stats::quantile(c1, probs[2L], names = FALSE),
      stats::quantile(c2, probs[2L], names = FALSE)
    ),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    res$q_high,
    c(
      stats::quantile(c1, probs[3L], names = FALSE),
      stats::quantile(c2, probs[3L], names = FALSE)
    ),
    tolerance = 1e-12
  )
})

testthat::test_that("propagate_fp_uncertainty handles single draw, empty draws, and NA values", {
  one <- whep::propagate_fp_uncertainty(
    .linear_run_fn(),
    extensions = c(60, 40),
    cov = 0.2,
    options = list(n = 1L, seed = 5L)
  )
  testthat::expect_equal(nrow(one), 1L)
  testthat::expect_true(is.na(one$sd))
  testthat::expect_true(is.na(one$cv))
  testthat::expect_equal(one$q_low, one$mean)
  testthat::expect_equal(one$q_med, one$mean)
  testthat::expect_equal(one$q_high, one$mean)

  empty_fn <- function(ext) {
    tibble::tibble(
      target_area = integer(),
      target_item = integer(),
      value = numeric()
    )
  }
  empty_res <- whep::propagate_fp_uncertainty(
    empty_fn,
    extensions = c(60, 40),
    cov = 0.2,
    options = list(n = 5L, seed = 1L)
  )
  testthat::expect_equal(nrow(empty_res), 0L)
  testthat::expect_named(
    empty_res,
    c(
      "target_area",
      "target_item",
      "mean",
      "sd",
      "cv",
      "q_low",
      "q_med",
      "q_high"
    )
  )

  na_fn <- function(ext) {
    tibble::tibble(target_area = 1L, target_item = 10L, value = NA_real_)
  }
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      na_fn,
      extensions = c(60, 40),
      cov = 0.1,
      options = list(n = 3L, seed = 1L)
    ),
    "missing values"
  )
})

testthat::test_that("combine_cov vector fast path matches matrix path and sensitivity handles zero base", {
  v1 <- c(0.1, 0.2, NA_real_, 0.3)
  v2 <- c(0.4, 0.0, 0.2, 0.4)
  v3 <- c(0.2, 0.3, 0.1, 0.0)
  mat_res <- whep::combine_cov(cbind(v1, v2, v3))
  vec_res <- whep::combine_cov(v1, v2, v3)
  testthat::expect_equal(vec_res, mat_res, tolerance = 1e-15)

  zero_fn <- function(ext) tibble::tibble(value = 0)
  sens <- whep::footprint_sensitivity(zero_fn, extensions = c(10, 20))
  testthat::expect_equal(sens$sector, c(1L, 2L))
  testthat::expect_true(all(is.na(sens$elasticity)))
})

testthat::test_that("propagate_fp_uncertainty preserves restricted provenance from run_fn output", {
  restricted_fn <- function(ext) {
    whep::whep_carry_access(
      tibble::tibble(
        target_area = 1L,
        target_item = 10L,
        value = sum(ext),
        data_access = "restricted"
      )
    )
  }
  res <- whep::propagate_fp_uncertainty(
    restricted_fn,
    extensions = c(60, 40),
    cov = 0.1,
    options = list(n = 5L, seed = 1L)
  )
  testthat::expect_identical(whep::whep_data_access(res), "restricted")
})

testthat::test_that("uncertainty satisfies quantile monotonicity, cv identity, zero collapse, and bit-exact seed reproducibility", {
  multi_fn <- function(ext) {
    tibble::tibble(
      target_area = c(1L, 1L, 2L),
      target_item = c(10L, 20L, 10L),
      value = c(ext[1L] * 0.7, ext[1L] * 0.3 + ext[2L] * 0.5, ext[2L] * 0.5)
    )
  }

  for (probs in list(
    c(0.025, 0.5, 0.975),
    c(0, 0.5, 1),
    c(0.5, 0.5, 0.5)
  )) {
    res <- whep::propagate_fp_uncertainty(
      multi_fn,
      extensions = c(60, 40),
      cov = c(0.15, 0.25),
      options = list(n = 60L, seed = 123L, probs = probs)
    )
    testthat::expect_true(all(res$q_low <= res$q_med))
    testthat::expect_true(all(res$q_med <= res$q_high))
    testthat::expect_equal(res$cv, res$sd / res$mean, tolerance = 1e-12)
    if (identical(probs, c(0, 0.5, 1))) {
      testthat::expect_true(all(res$q_low <= res$mean))
      testthat::expect_true(all(res$mean <= res$q_high))
    }
    if (identical(probs, c(0.5, 0.5, 0.5))) {
      testthat::expect_equal(res$q_low, res$q_med, tolerance = 0)
      testthat::expect_equal(res$q_med, res$q_high, tolerance = 0)
    }
  }

  # Full-tibble bit-exact reproducibility under a fixed seed.
  r1 <- whep::propagate_fp_uncertainty(
    multi_fn,
    extensions = c(60, 40),
    cov = c(0.15, 0.25),
    options = list(n = 40L, seed = 77L)
  )
  r2 <- whep::propagate_fp_uncertainty(
    multi_fn,
    extensions = c(60, 40),
    cov = c(0.15, 0.25),
    options = list(n = 40L, seed = 77L)
  )
  testthat::expect_identical(r1, r2)
  testthat::expect_null(attr(r1, ".internal.selfref", exact = TRUE))

  # Zero-variance collapse: vector cov = c(0, 0) collapses every cell to base.
  z_res <- whep::propagate_fp_uncertainty(
    multi_fn,
    extensions = c(60, 40),
    cov = c(0, 0),
    options = list(n = 25L, seed = 9L)
  )
  base_vals <- multi_fn(c(60, 40))$value
  testthat::expect_equal(z_res$mean, base_vals, tolerance = 0)
  testthat::expect_equal(z_res$sd, rep(0, 3L), tolerance = 0)
  testthat::expect_equal(z_res$cv, rep(0, 3L), tolerance = 0)
  testthat::expect_equal(z_res$q_low, base_vals, tolerance = 0)
  testthat::expect_equal(z_res$q_med, base_vals, tolerance = 0)
  testthat::expect_equal(z_res$q_high, base_vals, tolerance = 0)

  # Zero-mean cell has sd = 0 and cv = NA_real_.
  zero_ext <- whep::propagate_fp_uncertainty(
    .linear_run_fn(),
    extensions = c(0, 0),
    cov = 0.2,
    options = list(n = 20L, seed = 3L)
  )
  testthat::expect_equal(zero_ext$mean, 0)
  testthat::expect_equal(zero_ext$sd, 0)
  testthat::expect_true(is.na(zero_ext$cv))
  testthat::expect_equal(zero_ext$q_low, 0)
  testthat::expect_equal(zero_ext$q_high, 0)
})

testthat::test_that("propagation handles permuted keys, dynamic key growth >16, and single-column by", {
  # Permuting row order across draws yields identical summaries under same seed.
  state <- new.env(parent = emptyenv())
  state$k <- 0L
  perm_fn <- function(ext) {
    state$k <- state$k + 1L
    if (state$k %% 2L == 1L) {
      tibble::tibble(
        target_polity = c("ESP-1800-2025", "FRA-1919-2025"),
        value = c(ext[1L], ext[2L])
      )
    } else {
      tibble::tibble(
        target_polity = c("FRA-1919-2025", "ESP-1800-2025"),
        value = c(ext[2L], ext[1L])
      )
    }
  }
  fixed_fn <- function(ext) {
    tibble::tibble(
      target_polity = c("ESP-1800-2025", "FRA-1919-2025"),
      value = c(ext[1L], ext[2L])
    )
  }
  res_perm <- whep::propagate_fp_uncertainty(
    perm_fn,
    extensions = c(60, 40),
    cov = 0.15,
    options = list(n = 20L, seed = 17L, by = "target_polity")
  )
  res_fix <- whep::propagate_fp_uncertainty(
    fixed_fn,
    extensions = c(60, 40),
    cov = 0.15,
    options = list(n = 20L, seed = 17L, by = "target_polity")
  )
  testthat::expect_identical(res_perm, res_fix)
  testthat::expect_identical(
    res_perm$target_polity,
    c("ESP-1800-2025", "FRA-1919-2025")
  )

  # Dynamic key growth beyond initial matrix capacity (25 new keys on draw 2)
  # triggers capacity expansion cleanly and zero-fills earlier draws.
  grow_state <- new.env(parent = emptyenv())
  grow_state$k <- 0L
  grow_fn <- function(ext) {
    grow_state$k <- grow_state$k + 1L
    if (grow_state$k == 1L) {
      tibble::tibble(target_area = 1L, target_item = 1L, value = ext[1L])
    } else {
      ids <- seq_len(25L)
      tibble::tibble(
        target_area = ids,
        target_item = rep(1L, 25L),
        value = rep(ext[1L], 25L)
      )
    }
  }
  res_grow <- whep::propagate_fp_uncertainty(
    grow_fn,
    extensions = 100,
    cov = 0,
    options = list(n = 4L, seed = 1L)
  )
  testthat::expect_identical(nrow(res_grow), 25L)
  testthat::expect_identical(res_grow$target_area, seq_len(25L))
  # Key 1 appeared in all 4 draws (mean 100); keys 2..25 in 3 of 4 (mean 75).
  testthat::expect_equal(res_grow$mean[1L], 100)
  testthat::expect_equal(res_grow$mean[-1L], rep(75, 24L))
})

testthat::test_that("restricted provenance propagates from extensions vector and late draws", {
  ext_restr <- c(60, 40)
  attr(ext_restr, "whep_access") <- "restricted"

  res_nonempty <- whep::propagate_fp_uncertainty(
    .linear_run_fn(),
    extensions = ext_restr,
    cov = 0.1,
    options = list(n = 5L, seed = 1L)
  )
  testthat::expect_s3_class(res_nonempty, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(res_nonempty), "restricted")

  empty_fn <- function(ext) {
    tibble::tibble(
      target_area = integer(),
      target_item = integer(),
      value = numeric()
    )
  }
  res_empty <- whep::propagate_fp_uncertainty(
    empty_fn,
    extensions = ext_restr,
    cov = 0.1,
    options = list(n = 3L, seed = 1L)
  )
  testthat::expect_identical(nrow(res_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(res_empty), "restricted")

  # Restricted provenance appearing only on draw 3 still marks final output.
  draw_env <- new.env(parent = emptyenv())
  draw_env$k <- 0L
  late_fn <- function(ext) {
    draw_env$k <- draw_env$k + 1L
    out <- tibble::tibble(
      target_area = 1L,
      target_item = 10L,
      value = sum(ext)
    )
    if (draw_env$k == 3L) {
      out <- whep::whep_carry_access(
        out,
        tibble::tibble(data_access = "restricted")
      )
    }
    out
  }
  res_late <- whep::propagate_fp_uncertainty(
    late_fn,
    extensions = c(60, 40),
    cov = 0.1,
    options = list(n = 4L, seed = 2L)
  )
  testthat::expect_identical(whep::whep_data_access(res_late), "restricted")
})

testthat::test_that("uncertainty and sensitivity validate cov, options, and run_fn outputs", {
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      .linear_run_fn(),
      extensions = c(60, 40),
      cov = -0.1,
      options = list(n = 5L, seed = 1L)
    ),
    "non-negative"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      .linear_run_fn(),
      extensions = c(60, 40),
      cov = c(0.1, 0.2, 0.3),
      options = list(n = 5L, seed = 1L)
    ),
    "non-negative"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      .linear_run_fn(),
      extensions = c(60, 40),
      options = "not-a-list"
    ),
    "named list"
  )
  testthat::expect_error(
    whep::propagate_fp_uncertainty(
      function(ext) tibble::tibble(target_area = 1L, target_item = 10L),
      extensions = c(60, 40),
      options = list(n = 2L, seed = 1L)
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::footprint_sensitivity("not-a-fn", c(60, 40)),
    "must be a function"
  )
  testthat::expect_error(
    whep::footprint_sensitivity(
      .linear_run_fn(),
      c(60, 40),
      options = list(bogus = 1)
    ),
    "Unknown option"
  )
  testthat::expect_error(
    whep::footprint_sensitivity(
      function(ext) tibble::tibble(other = sum(ext)),
      c(60, 40)
    ),
    "missing column"
  )
})

testthat::test_that("footprint_sensitivity obeys Euler sum, sorting, subsetting, and data.table returns", {
  ext <- c(10, 50, 40)
  sens_small <- whep::footprint_sensitivity(
    .linear_run_fn(),
    extensions = ext,
    options = list(delta = 0.01)
  )
  sens_large <- whep::footprint_sensitivity(
    .linear_run_fn(),
    extensions = ext,
    options = list(delta = 0.2)
  )
  # Degree-1 linear homogeneity: elasticities sum to 1 for any delta > 0.
  testthat::expect_equal(sum(sens_small$elasticity), 1, tolerance = 1e-12)
  testthat::expect_equal(
    sens_small$elasticity,
    sens_large$elasticity,
    tolerance = 1e-12
  )
  # Ordered by descending absolute elasticity.
  testthat::expect_identical(sens_small$sector, c(2L, 3L, 1L))

  # All-zero extensions return an empty tibble; explicit `which` subsets cleanly.
  sens_zero <- whep::footprint_sensitivity(.linear_run_fn(), c(0, 0))
  testthat::expect_identical(nrow(sens_zero), 0L)
  testthat::expect_named(sens_zero, c("sector", "elasticity"))

  sens_sub <- whep::footprint_sensitivity(
    .linear_run_fn(),
    extensions = c(0, 50, 50),
    options = list(which = c(1L, 3L))
  )
  testthat::expect_identical(sens_sub$sector, c(3L, 1L))
  testthat::expect_equal(sens_sub$elasticity, c(0.5, 0), tolerance = 1e-12)

  # Signed negative extensions sort by descending abs(elasticity).
  sens_neg <- whep::footprint_sensitivity(
    .linear_run_fn(),
    extensions = c(100, -30)
  )
  testthat::expect_identical(sens_neg$sector, c(1L, 2L))
  testthat::expect_equal(
    sens_neg$elasticity,
    c(100 / 70, -30 / 70),
    tolerance = 1e-12
  )

  # data.table return from run_fn works cleanly with no selfref leakage.
  dt_fn <- function(e) data.table::data.table(value = sum(e))
  sens_dt <- whep::footprint_sensitivity(dt_fn, extensions = c(60, 40))
  testthat::expect_equal(sens_dt$elasticity, c(0.6, 0.4), tolerance = 1e-12)
  testthat::expect_null(attr(sens_dt, ".internal.selfref", exact = TRUE))
})

testthat::test_that("combine_cov satisfies quadrature invariants, data.table input, and error guards", {
  a <- c(0.1, 0.3, 0.0, 0.5)
  b <- c(0.2, 0.4, 0.0, 0.12)

  # Symmetry, dominance over max component, triangle bound, and scaling.
  ab <- whep::combine_cov(a, b)
  testthat::expect_equal(ab, whep::combine_cov(b, a), tolerance = 1e-15)
  testthat::expect_true(all(ab >= pmax(a, b)))
  testthat::expect_true(all(ab <= a + b + 1e-15))
  testthat::expect_equal(
    whep::combine_cov(3 * a, 3 * b),
    3 * ab,
    tolerance = 1e-15
  )

  # Single scalar, tibble, data.table, 0-length, NA, and Inf propagation.
  testthat::expect_equal(whep::combine_cov(0.3), 0.3)
  testthat::expect_equal(
    whep::combine_cov(tibble::tibble(x = a, y = b)),
    ab,
    tolerance = 1e-15
  )
  testthat::expect_equal(
    whep::combine_cov(data.table::data.table(x = a, y = b)),
    ab,
    tolerance = 1e-15
  )
  testthat::expect_identical(
    whep::combine_cov(numeric(0L), numeric(0L)),
    numeric(0L)
  )
  testthat::expect_equal(
    whep::combine_cov(c(0.3, NA_real_, Inf), c(0.4, 0.2, 0.1)),
    c(0.5, NA_real_, Inf)
  )

  # Abort guards on invalid inputs.
  testthat::expect_error(whep::combine_cov(), "non-negative")
  testthat::expect_error(whep::combine_cov("a", "b"), "non-negative")
  testthat::expect_error(whep::combine_cov(tibble::tibble()), "non-negative")
  testthat::expect_error(
    whep::combine_cov(tibble::tibble(a = c(0.1, -0.2), b = c(0.3, 0.4))),
    "non-negative"
  )
})

testthat::test_that("propagate_fp_uncertainty accepts data.table returns without mutating caller", {
  # Non-empty data.table (including dynamic keys and duplicates) matches tibble.
  dt_holder <- new.env(parent = emptyenv())
  dt_holder$last <- NULL
  dt_fn <- function(ext) {
    dt <- data.table::data.table(
      target_area = c(1L, 1L),
      target_item = c(10L, 10L),
      value = c(ext[1L] * 0.6, ext[1L] * 0.4)
    )
    if (ext[2L] > 42) {
      dt <- data.table::rbindlist(list(
        dt,
        data.table::data.table(
          target_area = 2L,
          target_item = 20L,
          value = ext[2L]
        )
      ))
    }
    dt_holder$last <- dt
    dt_holder$snap <- data.table::copy(dt)
    dt
  }
  tb_fn <- function(ext) {
    rows <- tibble::tibble(
      target_area = c(1L, 1L),
      target_item = c(10L, 10L),
      value = c(ext[1L] * 0.6, ext[1L] * 0.4)
    )
    if (ext[2L] > 42) {
      rows <- dplyr::bind_rows(
        rows,
        tibble::tibble(target_area = 2L, target_item = 20L, value = ext[2L])
      )
    }
    rows
  }
  res_dt <- whep::propagate_fp_uncertainty(
    dt_fn,
    extensions = c(60, 40),
    cov = c(0.15, 0.25),
    options = list(n = 15L, seed = 11L)
  )
  res_tb <- whep::propagate_fp_uncertainty(
    tb_fn,
    extensions = c(60, 40),
    cov = c(0.15, 0.25),
    options = list(n = 15L, seed = 11L)
  )
  testthat::expect_identical(res_dt, res_tb)
  testthat::expect_identical(dt_holder$last, dt_holder$snap)
  testthat::expect_null(attr(res_dt, ".internal.selfref", exact = TRUE))

  # 0-row data.table return with restricted provenance also works cleanly.
  dt0_fn <- function(ext) {
    dt0 <- data.table::data.table(
      target_area = integer(),
      target_item = integer(),
      value = numeric()
    )
    attr(dt0, "whep_access") <- "restricted"
    dt0
  }
  res_dt0 <- whep::propagate_fp_uncertainty(
    dt0_fn,
    extensions = c(60, 40),
    cov = 0.1,
    options = list(n = 3L, seed = 1L)
  )
  testthat::expect_identical(nrow(res_dt0), 0L)
  testthat::expect_identical(whep::whep_data_access(res_dt0), "restricted")
  testthat::expect_null(attr(res_dt0, ".internal.selfref", exact = TRUE))
})

testthat::test_that("propagate_fp_uncertainty rejects non-finite, NA, and non-numeric cov cleanly", {
  for (bad_cov in list(
    NA,
    NA_real_,
    c(0.1, NA_real_),
    NaN,
    "0.1",
    Inf,
    -Inf,
    c(0.1, Inf),
    NULL
  )) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::propagate_fp_uncertainty(
          .linear_run_fn(),
          extensions = c(60, 40),
          cov = bad_cov,
          options = list(n = 3L, seed = 1L)
        ),
        "finite non-negative"
      )
    )
  }
})

testthat::test_that("propagate_fp_uncertainty handles 0-length extensions cleanly", {
  for (cov_val in list(0.1, numeric(0))) {
    res0 <- whep::propagate_fp_uncertainty(
      .linear_run_fn(),
      extensions = numeric(0),
      cov = cov_val,
      options = list(n = 4L, seed = 1L)
    )
    testthat::expect_identical(nrow(res0), 1L)
    testthat::expect_equal(res0$mean, 0)
    testthat::expect_equal(res0$sd, 0)
    testthat::expect_true(is.na(res0$cv))
    testthat::expect_equal(res0$q_low, 0)
    testthat::expect_equal(res0$q_med, 0)
    testthat::expect_equal(res0$q_high, 0)
  }
})

testthat::test_that("Inf and -Inf draws preserve mean and quantile parity with stats::quantile", {
  probs <- c(0, 0.5, 1)
  cases <- list(
    c(1, 2, 3, Inf),
    c(Inf, Inf, Inf, Inf),
    c(-Inf, 1, 2, 3),
    c(1, 2, Inf, Inf)
  )
  mat <- do.call(rbind, cases)
  qs <- whep:::.fep_mat_quantiles(mat, probs)
  for (i in seq_along(cases)) {
    ref <- stats::quantile(cases[[i]], probs, names = FALSE)
    testthat::expect_identical(
      c(qs$q_low[i], qs$q_med[i], qs$q_high[i]),
      ref
    )
  }

  # Mixed finite + Inf rows through public propagate_fp_uncertainty().
  mix_fn <- function(ext) {
    tibble::tibble(
      target_area = c(1L, 2L),
      target_item = c(10L, 20L),
      value = c(sum(ext), Inf)
    )
  }
  res <- whep::propagate_fp_uncertainty(
    mix_fn,
    extensions = c(60, 40),
    cov = 0.2,
    options = list(n = 5L, seed = 1L, probs = c(0, 0.5, 1))
  )
  testthat::expect_true(is.finite(res$mean[1L]))
  testthat::expect_identical(res$mean[2L], Inf)
  testthat::expect_identical(res$q_low[2L], Inf)
  testthat::expect_identical(res$q_med[2L], Inf)
  testthat::expect_identical(res$q_high[2L], Inf)
})

testthat::test_that("footprint_sensitivity carries restricted provenance and handles NA base output", {
  r_tag <- tibble::tibble(data_access = "restricted")

  # Restricted provenance from base run_fn output.
  r_base_fn <- function(ext) {
    whep::whep_carry_access(tibble::tibble(value = sum(ext)), r_tag)
  }
  s_base <- whep::footprint_sensitivity(r_base_fn, extensions = c(60, 40))
  testthat::expect_s3_class(s_base, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(s_base), "restricted")

  # Restricted provenance from extensions vector (including 0-row result).
  ext_r <- c(60, 40)
  attr(ext_r, "whep_access") <- "restricted"
  s_ext <- whep::footprint_sensitivity(.linear_run_fn(), extensions = ext_r)
  testthat::expect_s3_class(s_ext, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(s_ext), "restricted")

  ext_z <- c(0, 0)
  attr(ext_z, "whep_access") <- "restricted"
  s_z <- whep::footprint_sensitivity(.linear_run_fn(), extensions = ext_z)
  testthat::expect_identical(nrow(s_z), 0L)
  testthat::expect_s3_class(s_z, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(s_z), "restricted")

  # Restricted provenance appearing only on a perturbed run_fn call.
  calls <- new.env(parent = emptyenv())
  calls$k <- 0L
  r_bump_fn <- function(ext) {
    calls$k <- calls$k + 1L
    out <- tibble::tibble(value = sum(ext))
    if (calls$k == 2L) {
      out <- whep::whep_carry_access(out, r_tag)
    }
    out
  }
  s_bump <- whep::footprint_sensitivity(r_bump_fn, extensions = c(60, 40))
  testthat::expect_s3_class(s_bump, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(s_bump), "restricted")

  # NA and NaN base outputs return NA_real_ elasticities instead of crashing.
  for (na_val in list(NA_real_, NaN)) {
    na_fn <- function(ext) tibble::tibble(value = na_val)
    s_na <- whep::footprint_sensitivity(na_fn, extensions = c(60, 40))
    testthat::expect_identical(s_na$sector, c(1L, 2L))
    testthat::expect_true(all(is.na(s_na$elasticity)))
  }
})

testthat::test_that("uncertainty and sensitivity validate unnamed options, n, and delta upfront", {
  # Unnamed and partially unnamed options abort on both functions.
  for (bad_opt in list(list(10), list(n = 5L, 10))) {
    testthat::expect_error(
      whep::propagate_fp_uncertainty(
        .linear_run_fn(),
        extensions = c(60, 40),
        options = bad_opt
      ),
      "named list"
    )
  }
  for (bad_opt in list(list(0.05), list(delta = 0.05, 1L))) {
    testthat::expect_error(
      whep::footprint_sensitivity(
        .linear_run_fn(),
        extensions = c(60, 40),
        options = bad_opt
      ),
      "named list"
    )
  }

  # Invalid n aborts cleanly without base rlnorm errors or warnings.
  for (bad_n in list(0L, -5L, NA, NA_real_, Inf, 2.5, "10", NULL, c(2L, 3L))) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::propagate_fp_uncertainty(
          .linear_run_fn(),
          extensions = c(60, 40),
          options = list(n = bad_n, seed = 1L)
        ),
        "positive whole"
      )
    )
  }

  # Invalid delta aborts cleanly; negative finite delta remains valid.
  for (bad_d in list(
    0,
    NA,
    NA_real_,
    NaN,
    Inf,
    -Inf,
    "0.05",
    NULL,
    c(0.05, 0.1)
  )) {
    testthat::expect_error(
      whep::footprint_sensitivity(
        .linear_run_fn(),
        extensions = c(60, 40),
        options = list(delta = bad_d)
      ),
      "non-zero finite"
    )
  }
  sens_neg_d <- whep::footprint_sensitivity(
    .linear_run_fn(),
    extensions = c(60, 40),
    options = list(delta = -0.05)
  )
  testthat::expect_equal(sens_neg_d$elasticity, c(0.6, 0.4), tolerance = 1e-12)
})
