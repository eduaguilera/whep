ratio_decomp_fixture <- function() {
  tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 400, 40,
    2000, "b", 1200, 60,
    2020, "a", 600, 50,
    2020, "b", 900, 50
  )
}

ratio_summary_rows <- function(result, method = NULL) {
  summary <- result |>
    dplyr::filter(.data$component_type == "summary")
  if (!is.null(method)) {
    summary <- summary |>
      dplyr::filter(.data$method == .env$method)
  }
  summary
}

ratio_group_rows <- function(result, method = NULL) {
  groups <- result |>
    dplyr::filter(.data$component_type == "group")
  if (!is.null(method)) {
    groups <- groups |>
      dplyr::filter(.data$method == .env$method)
  }
  groups
}

test_that("weighted-ratio methods reproduce the analytic fixture", {
  result <- whep::decompose_weighted_ratio(
    ratio_decomp_fixture(),
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  summary <- ratio_summary_rows(result)

  expect_true(tibble::is_tibble(result))
  expect_equal(nrow(result), 12L)
  expect_identical(
    summary$method,
    c("kitagawa", "lmdi", "weights_first", "ratios_first")
  )
  expect_equal(summary$global_ratio_start, rep(16, 4))
  expect_equal(summary$global_ratio_end, rep(15, 4))
  expect_equal(summary$total_change, rep(-1, 4))
  expect_equal(
    summary$between_contribution,
    c(-0.8, -0.80060231045881, -1, -0.6),
    tolerance = 1e-12
  )
  expect_equal(
    summary$within_contribution,
    c(-0.2, -0.19939768954119, 0, -0.4),
    tolerance = 1e-12
  )
  expect_lt(max(abs(summary$closure_residual)), 1e-12)
  expect_equal(summary$group_count, rep(2L, 4))
  expect_true(all(summary$status == "ok"))
})

test_that("output schema separates group and summary grain", {
  result <- whep::decompose_weighted_ratio(
    ratio_decomp_fixture(),
    year,
    taxon,
    numerator / denominator
  )
  expected_names <- c(
    "method",
    "component_type",
    "taxon",
    "period_start",
    "period_end",
    "ratio_expression",
    "numerator_start",
    "numerator_end",
    "denominator_start",
    "denominator_end",
    "weight_start",
    "weight_end",
    "within_ratio_start",
    "within_ratio_end",
    "ratio_contribution_start",
    "ratio_contribution_end",
    "group_change",
    "between_contribution",
    "within_contribution",
    "group_closure_residual",
    "global_ratio_start",
    "global_ratio_end",
    "total_change",
    "between_share_pct",
    "within_share_pct",
    "closure_residual",
    "closure_tolerance",
    "max_group_closure_residual",
    "gross_effect_contribution",
    "cancellation_index",
    "effect_opposition",
    "group_count",
    "net_change_near_zero",
    "support_policy",
    "zero_policy",
    "status"
  )

  expect_identical(names(result), expected_names)
  expect_identical(result$component_type, c("group", "group", "summary"))
  expect_identical(result$taxon, c("a", "b", NA_character_))
  expect_true(all(is.na(ratio_group_rows(result)$global_ratio_start)))
  expect_true(all(is.na(ratio_summary_rows(result)$weight_start)))
  expect_identical(unique(result$ratio_expression), "numerator / denominator")
  expect_identical(
    unique(result$support_policy),
    "identical_positive_denominator"
  )
})

test_that("Kitagawa gives exact group effects and polar averages", {
  result <- whep::decompose_weighted_ratio(
    ratio_decomp_fixture(),
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  kitagawa <- ratio_group_rows(result, "kitagawa")
  lmdi <- ratio_group_rows(result, "lmdi")
  weights_first <- ratio_group_rows(result, "weights_first")
  ratios_first <- ratio_group_rows(result, "ratios_first")

  expect_equal(kitagawa$between_contribution, c(1.1, -1.9))
  expect_equal(kitagawa$within_contribution, c(0.9, -1.1))
  expect_equal(kitagawa$group_change, c(2, -3))
  expect_lt(max(abs(kitagawa$group_closure_residual)), 1e-12)
  expect_equal(
    lmdi$between_contribution,
    c(1.1006794264264168, -1.9012817368852277),
    tolerance = 1e-12
  )
  expect_equal(
    lmdi$within_contribution,
    c(0.8993205735735822, -1.0987182631147736),
    tolerance = 1e-12
  )
  expect_equal(
    kitagawa$between_contribution,
    (weights_first$between_contribution +
      ratios_first$between_contribution) /
      2
  )
  expect_equal(
    kitagawa$within_contribution,
    (weights_first$within_contribution +
      ratios_first$within_contribution) /
      2
  )
})

test_that("symmetric methods reverse and polar paths cross-reverse", {
  forward <- whep::decompose_weighted_ratio(
    ratio_decomp_fixture(),
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  reversed_data <- ratio_decomp_fixture() |>
    dplyr::mutate(year = dplyr::if_else(.data$year == 2000, 2020, 2000))
  reversed <- whep::decompose_weighted_ratio(
    reversed_data,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )

  purrr::walk(c("kitagawa", "lmdi"), function(method) {
    x <- ratio_group_rows(forward, method)
    y <- ratio_group_rows(reversed, method)
    expect_equal(y$between_contribution, -x$between_contribution)
    expect_equal(y$within_contribution, -x$within_contribution)
  })
  expect_equal(
    ratio_group_rows(reversed, "weights_first")$between_contribution,
    -ratio_group_rows(forward, "ratios_first")$between_contribution
  )
  expect_equal(
    ratio_group_rows(reversed, "weights_first")$within_contribution,
    -ratio_group_rows(forward, "ratios_first")$within_contribution
  )
})

test_that("unchanged factors receive zero contributions", {
  same_weights <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 400, 40,
    2000, "b", 1200, 60,
    2020, "a", 480, 40,
    2020, "b", 1080, 60
  )
  weight_result <- whep::decompose_weighted_ratio(
    same_weights,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  expect_equal(
    ratio_summary_rows(weight_result)$between_contribution,
    rep(0, 4),
    tolerance = 1e-12
  )

  same_ratios <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 400, 40,
    2000, "b", 1200, 60,
    2020, "a", 500, 50,
    2020, "b", 1000, 50
  )
  ratio_result <- whep::decompose_weighted_ratio(
    same_ratios,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  expect_equal(
    ratio_summary_rows(ratio_result)$within_contribution,
    rep(0, 4),
    tolerance = 1e-12
  )
})

test_that("a single group has only a within-group effect", {
  single_group <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 10, 2,
    2020, "a", 18, 3
  )
  result <- whep::decompose_weighted_ratio(
    single_group,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  summary <- ratio_summary_rows(result)

  expect_equal(summary$global_ratio_start, rep(5, 4))
  expect_equal(summary$global_ratio_end, rep(6, 4))
  expect_equal(summary$between_contribution, rep(0, 4), tolerance = 1e-12)
  expect_equal(summary$within_contribution, rep(1, 4), tolerance = 1e-12)
  expect_equal(summary$between_share_pct, rep(0, 4), tolerance = 1e-12)
  expect_equal(summary$within_share_pct, rep(100, 4), tolerance = 1e-12)
})

test_that("identical endpoints have zero effects and missing shares", {
  start <- ratio_decomp_fixture() |>
    dplyr::filter(.data$year == 2000)
  identical_data <- dplyr::bind_rows(
    start,
    dplyr::mutate(start, year = 2020)
  )
  result <- whep::decompose_weighted_ratio(
    identical_data,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  summary <- ratio_summary_rows(result)

  expect_equal(summary$total_change, rep(0, 4))
  expect_equal(summary$between_contribution, rep(0, 4))
  expect_equal(summary$within_contribution, rep(0, 4))
  expect_true(all(is.na(summary$between_share_pct)))
  expect_true(all(is.na(summary$within_share_pct)))
  expect_true(all(summary$net_change_near_zero))
  expect_equal(summary$cancellation_index, rep(0, 4))
  expect_false(any(summary$effect_opposition))
})

test_that("results are invariant to rows and equivariant to ratio scale", {
  original <- ratio_decomp_fixture()
  shuffled <- original[c(4, 1, 3, 2), ]
  reference <- whep::decompose_weighted_ratio(
    original,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  reordered <- whep::decompose_weighted_ratio(
    shuffled,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  expect_equal(reordered, reference)
  expect_identical(original, ratio_decomp_fixture())

  scaled <- original |>
    dplyr::mutate(numerator = .data$numerator * 7)
  scaled_result <- whep::decompose_weighted_ratio(
    scaled,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  absolute_columns <- c(
    "between_contribution",
    "within_contribution",
    "total_change",
    "global_ratio_start",
    "global_ratio_end"
  )
  expect_equal(
    unname(as.matrix(ratio_summary_rows(scaled_result)[absolute_columns])),
    unname(as.matrix(ratio_summary_rows(reference)[absolute_columns])) * 7,
    tolerance = 1e-10
  )
  expect_equal(
    ratio_summary_rows(scaled_result)$between_share_pct,
    ratio_summary_rows(reference)$between_share_pct
  )

  small_scaled <- original |>
    dplyr::mutate(numerator = .data$numerator * 1e-12)
  small_summary <- whep::decompose_weighted_ratio(
    small_scaled,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  ) |>
    ratio_summary_rows()
  reference_summary <- ratio_summary_rows(reference)
  expect_equal(
    small_summary$between_share_pct,
    reference_summary$between_share_pct,
    tolerance = 1e-10
  )
  expect_equal(
    small_summary$within_share_pct,
    reference_summary$within_share_pct,
    tolerance = 1e-10
  )
  expect_false(any(small_summary$net_change_near_zero))
})

test_that("opposing effects remain signed and cancellation is diagnosed", {
  opposing <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 500, 50,
    2000, "b", 1000, 50,
    2020, "a", 630, 60,
    2020, "b", 820, 40
  )
  result <- whep::decompose_weighted_ratio(
    opposing,
    year,
    taxon,
    numerator / denominator
  )
  summary <- ratio_summary_rows(result)

  expect_equal(summary$total_change, -0.5)
  expect_equal(summary$between_contribution, -1)
  expect_equal(summary$within_contribution, 0.5)
  expect_equal(summary$between_share_pct, 200)
  expect_equal(summary$within_share_pct, -100)
  expect_true(summary$effect_opposition)
  expect_equal(summary$cancellation_index, 2 / 3)

  zero_net <- opposing |>
    dplyr::mutate(
      numerator = dplyr::case_when(
        .data$year == 2020 & .data$taxon == "a" ~ 660,
        .data$year == 2020 & .data$taxon == "b" ~ 840,
        TRUE ~ .data$numerator
      )
    )
  zero_summary <- whep::decompose_weighted_ratio(
    zero_net,
    year,
    taxon,
    numerator / denominator
  ) |>
    ratio_summary_rows()
  expect_true(zero_summary$net_change_near_zero)
  expect_true(is.na(zero_summary$between_share_pct))
  expect_true(is.na(zero_summary$within_share_pct))
  expect_equal(zero_summary$cancellation_index, 1)
})

test_that("proportional group splitting preserves aggregate effects", {
  base <- ratio_decomp_fixture()
  split_a <- base |>
    dplyr::filter(.data$taxon == "a") |>
    tidyr::crossing(part = c("1", "2")) |>
    dplyr::mutate(
      share = dplyr::if_else(.data$part == "1", 0.3, 0.7),
      taxon = stringr::str_c(.data$taxon, .data$part),
      numerator = .data$numerator * .data$share,
      denominator = .data$denominator * .data$share
    ) |>
    dplyr::select(-"part", -"share")
  split_data <- base |>
    dplyr::filter(.data$taxon == "b") |>
    dplyr::bind_rows(split_a)
  base_summary <- whep::decompose_weighted_ratio(
    base,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  ) |>
    ratio_summary_rows()
  split_summary <- whep::decompose_weighted_ratio(
    split_data,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  ) |>
    ratio_summary_rows()
  fields <- c(
    "global_ratio_start",
    "global_ratio_end",
    "total_change",
    "between_contribution",
    "within_contribution"
  )

  expect_equal(split_summary[fields], base_summary[fields], tolerance = 1e-12)
})

test_that("zero numerator policy is method-specific and explicit", {
  zero_numerator <- ratio_decomp_fixture()
  zero_numerator$numerator[1] <- 0

  purrr::walk(
    c("kitagawa", "weights_first", "ratios_first"),
    function(method) {
      result <- whep::decompose_weighted_ratio(
        zero_numerator,
        year,
        taxon,
        numerator / denominator,
        method = method
      )
      expect_identical(unique(result$zero_policy), "zero_numerator_allowed")
      expect_lt(
        abs(ratio_summary_rows(result)$closure_residual),
        1e-12
      )
    }
  )
  expect_error(
    whep::decompose_weighted_ratio(
      zero_numerator,
      year,
      taxon,
      numerator / denominator,
      method = "lmdi"
    ),
    class = "whep_ratio_zero"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      zero_numerator,
      year,
      taxon,
      numerator / denominator,
      method = "all"
    ),
    class = "whep_ratio_zero"
  )

  zero_at_end <- ratio_decomp_fixture()
  zero_at_end$numerator[3] <- 0
  end_result <- whep::decompose_weighted_ratio(
    zero_at_end,
    year,
    taxon,
    numerator / denominator
  )
  expect_lt(abs(ratio_summary_rows(end_result)$closure_residual), 1e-12)
  expect_error(
    whep::decompose_weighted_ratio(
      zero_at_end,
      year,
      taxon,
      numerator / denominator,
      method = "lmdi"
    ),
    class = "whep_ratio_zero"
  )
})

test_that("invalid values fail closed", {
  denominator_zero <- ratio_decomp_fixture()
  denominator_zero$denominator[1] <- 0
  expect_error(
    whep::decompose_weighted_ratio(
      denominator_zero,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_domain"
  )

  negative <- ratio_decomp_fixture()
  negative$numerator[1] <- -1
  expect_error(
    whep::decompose_weighted_ratio(
      negative,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_domain"
  )

  purrr::walk(c(NA_real_, Inf), function(value) {
    invalid <- ratio_decomp_fixture()
    invalid$numerator[1] <- value
    expect_error(
      whep::decompose_weighted_ratio(
        invalid,
        year,
        taxon,
        numerator / denominator
      ),
      class = "whep_ratio_input"
    )
  })

  nonnumeric <- ratio_decomp_fixture() |>
    dplyr::mutate(numerator = as.character(.data$numerator))
  expect_error(
    whep::decompose_weighted_ratio(
      nonnumeric,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
})

test_that("duplicate and changing support fail closed", {
  fixture <- ratio_decomp_fixture()
  duplicated <- dplyr::bind_rows(fixture, fixture[1, ])
  expect_error(
    whep::decompose_weighted_ratio(
      duplicated,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_keys"
  )

  changed_support <- fixture[-4, ]
  expect_error(
    whep::decompose_weighted_ratio(
      changed_support,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_support"
  )

  missing_group <- fixture
  missing_group$taxon[1] <- NA_character_
  expect_error(
    whep::decompose_weighted_ratio(
      missing_group,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
})

test_that("period validation is explicit and ordering is deterministic", {
  one_period <- ratio_decomp_fixture() |>
    dplyr::filter(.data$year == 2000)
  expect_error(
    whep::decompose_weighted_ratio(
      one_period,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_periods"
  )

  three_periods <- dplyr::bind_rows(
    ratio_decomp_fixture(),
    ratio_decomp_fixture() |>
      dplyr::filter(.data$year == 2000) |>
      dplyr::mutate(year = 2040)
  )
  expect_error(
    whep::decompose_weighted_ratio(
      three_periods,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_periods"
  )

  character_time <- ratio_decomp_fixture() |>
    dplyr::mutate(year = as.character(.data$year))
  expect_error(
    whep::decompose_weighted_ratio(
      character_time,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_periods"
  )

  ordered_time <- ratio_decomp_fixture() |>
    dplyr::mutate(
      year = factor(
        dplyr::if_else(.data$year == 2000, "before", "after"),
        levels = c("before", "after"),
        ordered = TRUE
      )
    )
  ordered_result <- whep::decompose_weighted_ratio(
    ordered_time,
    year,
    taxon,
    numerator / denominator
  )
  expect_identical(as.character(ordered_result$period_start), rep("before", 3))
  expect_identical(as.character(ordered_result$period_end), rep("after", 3))

  date_time <- ratio_decomp_fixture() |>
    dplyr::mutate(
      year = as.Date(dplyr::if_else(
        .data$year == 2000,
        "2000-01-01",
        "2020-01-01"
      ))
    )
  date_result <- whep::decompose_weighted_ratio(
    date_time,
    year,
    taxon,
    numerator / denominator
  )
  expect_s3_class(date_result$period_start, "Date")

  posix_time <- date_time |>
    dplyr::mutate(year = as.POSIXct(.data$year, tz = "UTC"))
  posix_result <- whep::decompose_weighted_ratio(
    posix_time,
    year,
    taxon,
    numerator / denominator
  )
  expect_s3_class(posix_result$period_start, "POSIXct")
})

test_that("column and identity validation reject ambiguous calls", {
  fixture <- ratio_decomp_fixture()
  expect_error(
    whep::decompose_weighted_ratio(
      as.data.frame(fixture),
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      fixture,
      year + 0,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      fixture,
      year,
      taxon,
      numerator
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      fixture,
      year,
      taxon,
      numerator / (denominator * 1)
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      fixture,
      year,
      taxon,
      missing_numerator / denominator
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      fixture,
      year,
      taxon,
      numerator / numerator
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      fixture,
      year,
      taxon,
      numerator / denominator,
      method = "unknown"
    )
  )
})

test_that("large opposing terms still satisfy scaled closure", {
  extreme <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 1e12, 1,
    2000, "b", 1, 1e12,
    2020, "a", 1, 1e12,
    2020, "b", 1e12, 1
  )
  result <- whep::decompose_weighted_ratio(
    extreme,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  summary <- ratio_summary_rows(result)

  expect_true(all(abs(summary$closure_residual) <= summary$closure_tolerance))
  expect_true(all(
    summary$max_group_closure_residual <= summary$closure_tolerance
  ))
  expect_true(all(is.na(summary$between_share_pct)))
})

test_that("near-overflow Kitagawa means remain finite", {
  near_limit <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 1e308, 1,
    2000, "b", 1e308, 1,
    2020, "a", 1.2e308, 1.2,
    2020, "b", 0.8e308, 0.8
  )
  result <- whep::decompose_weighted_ratio(
    near_limit,
    year,
    taxon,
    numerator / denominator
  )
  numeric_result <- result[vapply(result, is.numeric, logical(1))]

  expect_true(all(vapply(
    numeric_result,
    function(x) {
      all(is.finite(x) | is.na(x))
    },
    logical(1)
  )))
  expect_identical(unique(result$status), "ok")
})

test_that("large finite effects yield finite percentage shares", {
  large_effects <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 3.6e307, 0.4,
    2000, "b", 4.8e307, 0.6,
    2020, "a", 5.0e307, 0.5,
    2020, "b", 3.5e307, 0.5
  )
  summary <- whep::decompose_weighted_ratio(
    large_effects,
    year,
    taxon,
    numerator / denominator
  ) |>
    ratio_summary_rows()

  expect_equal(summary$between_share_pct, 200, tolerance = 1e-12)
  expect_equal(summary$within_share_pct, -100, tolerance = 1e-12)
})

test_that("LMDI handles subnormal weight ratios without quotient overflow", {
  subnormal <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 1e-310, 1e-310,
    2000, "b", 1, 1,
    2020, "a", 1, 1,
    2020, "b", 1, 1
  )
  result <- whep::decompose_weighted_ratio(
    subnormal,
    year,
    taxon,
    numerator / denominator,
    method = "lmdi"
  )

  expect_true(all(is.finite(result$between_contribution)))
  expect_true(all(is.finite(result$within_contribution)))
  expect_identical(unique(result$status), "ok")
})

test_that("non-finite computed diagnostics fail closed", {
  overflowing_gross <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 0.017, 1e-310,
    2000, "b", 1.7e308, 1,
    2020, "a", 1.7e308, 1,
    2020, "b", 0.017, 1e-310
  )

  expect_error(
    whep::decompose_weighted_ratio(
      overflowing_gross,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_numerical"
  )
})

test_that(".ratio_log_mean is correct to rounding at the switch point", {
  pair <- log_mean_switch_pairs()
  expected <- log_mean_series_reference(pair$a, pair$b)

  # log(a) - log(b) keeps only ~8 significant digits here (#1089).
  expect_lte(
    max(abs(whep:::.ratio_log_mean(pair$a, pair$b) / expected - 1)),
    4 * .Machine$double.eps
  )
  expect_lte(
    max(abs(whep:::.ratio_log_mean(pair$b, pair$a) / expected - 1)),
    4 * .Machine$double.eps
  )
})

test_that(".ratio_log_mean keeps equal pairs and extreme ratios", {
  k <- c(1, 10, 60)
  expect_equal(
    whep:::.ratio_log_mean(2^k, rep(1, 3)),
    (2^k - 1) / (k * log(2)),
    tolerance = 4 * 2^-52
  )
  expect_identical(whep:::.ratio_log_mean(c(3, 5), c(3, 5)), c(3, 5))
  expect_equal(
    whep:::.ratio_log_mean(1e300, 1e-300),
    (1e300 - 1e-300) / (log(1e300) - log(1e-300)),
    tolerance = 4 * 2^-52
  )
})

test_that("decompose_weighted_ratio preserves restricted provenance, factor/Date types, and consistent LMDI zero_policy", {
  dat <- tibble::tribble(
    ~dt,                   ~grp, ~num, ~den,
    as.Date("2020-01-01"), "b",  900,  50,
    as.Date("2000-01-01"), "b",  1200, 60,
    as.Date("2020-01-01"), "a",  600,  50,
    as.Date("2000-01-01"), "a",  400,  40
  )
  dat$grp <- factor(dat$grp, levels = c("b", "a"))
  dat_r <- dat
  dat_r$data_access <- "restricted"
  dat_r <- whep::whep_carry_access(dat_r)
  dat_r$data_access <- NULL

  res <- whep::decompose_weighted_ratio(
    dat_r,
    dt,
    grp,
    num / den,
    method = "all"
  )
  expect_identical(whep::whep_data_access(res), "restricted")
  expect_null(attr(res, ".internal.selfref"))
  expect_s3_class(res$period_start, "Date")
  expect_s3_class(res$grp, "factor")
  expect_identical(levels(res$grp), c("b", "a"))
  lmdi_rows <- res[res$method == "lmdi", ]
  expect_identical(unique(lmdi_rows$zero_policy), "strictly_positive")
  other_rows <- res[res$method != "lmdi", ]
  expect_identical(unique(other_rows$zero_policy), "zero_numerator_allowed")
})

test_that("multi-group panel satisfies exact weighted-ratio invariants", {
  n_grp <- 40L
  idx <- seq_len(n_grp)
  panel <- tibble::tibble(
    year = rep(c(1990L, 2020L), each = n_grp),
    grp = rep(sprintf("g_%02d", idx), 2L),
    num = c(
      10 + idx * 7 + (idx %% 5) * 13,
      15 + idx * 6 + ((idx + 2L) %% 7) * 11
    ),
    den = c(
      2 + (idx %% 9) * 3 + idx * 0.5,
      3 + ((idx + 3L) %% 8) * 2.5 + idx * 0.4
    )
  )
  perm <- c(seq(n_grp + 1L, 2L * n_grp), rev(seq_len(n_grp)))
  res <- whep::decompose_weighted_ratio(
    panel[perm, ],
    year,
    grp,
    num / den,
    method = "all"
  )
  expect_identical(
    res,
    whep::decompose_weighted_ratio(panel, year, grp, num / den, method = "all")
  )

  methods <- c("kitagawa", "lmdi", "weights_first", "ratios_first")
  purrr::walk(methods, function(m) {
    grp_rows <- ratio_group_rows(res, m)
    sum_row <- ratio_summary_rows(res, m)

    expect_equal(sum(grp_rows$weight_start), 1, tolerance = 1e-12)
    expect_equal(sum(grp_rows$weight_end), 1, tolerance = 1e-12)
    expect_equal(
      sum_row$global_ratio_start,
      sum(grp_rows$numerator_start) / sum(grp_rows$denominator_start),
      tolerance = 1e-12
    )
    expect_equal(
      sum_row$global_ratio_end,
      sum(grp_rows$numerator_end) / sum(grp_rows$denominator_end),
      tolerance = 1e-12
    )
    expect_equal(
      sum(grp_rows$between_contribution),
      sum_row$between_contribution,
      tolerance = 1e-12
    )
    expect_equal(
      sum(grp_rows$within_contribution),
      sum_row$within_contribution,
      tolerance = 1e-12
    )
    expect_equal(
      grp_rows$between_contribution + grp_rows$within_contribution,
      grp_rows$group_change,
      tolerance = 1e-12
    )
    expect_equal(
      sum(grp_rows$group_change),
      sum_row$total_change,
      tolerance = 1e-12
    )
    expect_equal(
      sum_row$between_contribution + sum_row$within_contribution,
      sum_row$total_change,
      tolerance = 1e-12
    )
    expect_equal(
      sum_row$between_share_pct + sum_row$within_share_pct,
      100,
      tolerance = 1e-11
    )
    expect_gte(sum_row$cancellation_index, 0)
    expect_lte(sum_row$cancellation_index, 1)
  })

  kit_g <- ratio_group_rows(res, "kitagawa")
  wf_g <- ratio_group_rows(res, "weights_first")
  rf_g <- ratio_group_rows(res, "ratios_first")
  expect_equal(
    kit_g$between_contribution,
    (wf_g$between_contribution + rf_g$between_contribution) / 2,
    tolerance = 1e-12
  )
  expect_equal(
    kit_g$within_contribution,
    (wf_g$within_contribution + rf_g$within_contribution) / 2,
    tolerance = 1e-12
  )

  rev_panel <- dplyr::mutate(
    panel,
    year = dplyr::if_else(.data$year == 1990L, 2020L, 1990L)
  )
  rev_res <- whep::decompose_weighted_ratio(
    rev_panel,
    year,
    grp,
    num / den,
    method = "all"
  )
  purrr::walk(c("kitagawa", "lmdi"), function(m) {
    expect_equal(
      ratio_group_rows(rev_res, m)$between_contribution,
      -ratio_group_rows(res, m)$between_contribution,
      tolerance = 1e-12
    )
    expect_equal(
      ratio_group_rows(rev_res, m)$within_contribution,
      -ratio_group_rows(res, m)$within_contribution,
      tolerance = 1e-12
    )
  })
  expect_equal(
    ratio_group_rows(rev_res, "weights_first")$between_contribution,
    -ratio_group_rows(res, "ratios_first")$between_contribution,
    tolerance = 1e-12
  )
  expect_equal(
    ratio_group_rows(rev_res, "weights_first")$within_contribution,
    -ratio_group_rows(res, "ratios_first")$within_contribution,
    tolerance = 1e-12
  )
})

test_that("joint period scaling and denominator inverse scaling hold", {
  base <- ratio_decomp_fixture()
  ref <- whep::decompose_weighted_ratio(
    base,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )

  joint_scaled <- base |>
    dplyr::mutate(
      factor = dplyr::if_else(.data$year == 2000, 13, 0.07),
      numerator = .data$numerator * .data$factor,
      denominator = .data$denominator * .data$factor
    ) |>
    dplyr::select(-"factor")
  joint_res <- whep::decompose_weighted_ratio(
    joint_scaled,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  inv_cols <- c(
    "between_contribution",
    "within_contribution",
    "total_change",
    "global_ratio_start",
    "global_ratio_end",
    "between_share_pct",
    "within_share_pct",
    "cancellation_index"
  )
  expect_equal(
    ratio_summary_rows(joint_res)[inv_cols],
    ratio_summary_rows(ref)[inv_cols],
    tolerance = 1e-12
  )

  den_scaled <- dplyr::mutate(base, denominator = .data$denominator * 5)
  den_res <- whep::decompose_weighted_ratio(
    den_scaled,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  rate_cols <- c(
    "between_contribution",
    "within_contribution",
    "total_change",
    "global_ratio_start",
    "global_ratio_end"
  )
  expect_equal(
    unname(as.matrix(ratio_summary_rows(den_res)[rate_cols])),
    unname(as.matrix(ratio_summary_rows(ref)[rate_cols])) / 5,
    tolerance = 1e-12
  )
  expect_equal(
    ratio_summary_rows(den_res)$between_share_pct,
    ratio_summary_rows(ref)$between_share_pct,
    tolerance = 1e-12
  )
})

test_that("grouped, rowwise, restricted, integer, and zero-row contracts hold", {
  base <- ratio_decomp_fixture()
  ref <- whep::decompose_weighted_ratio(
    base,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )

  expect_identical(
    whep::decompose_weighted_ratio(
      dplyr::group_by(base, .data$taxon),
      year,
      taxon,
      numerator / denominator,
      method = "all"
    ),
    ref
  )
  expect_identical(
    whep::decompose_weighted_ratio(
      dplyr::rowwise(base),
      year,
      taxon,
      numerator / denominator,
      method = "all"
    ),
    ref
  )

  dt <- data.table::as.data.table(base)
  dt_copy <- data.table::copy(dt)
  expect_error(
    whep::decompose_weighted_ratio(
      dt,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
  expect_identical(dt, dt_copy)

  expect_error(
    whep::decompose_weighted_ratio(
      base[0L, ],
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )

  big_int <- tibble::tibble(
    year = c(2000L, 2000L, 2020L, 2020L),
    taxon = c("a", "b", "a", "b"),
    numerator = c(2000000000L, 2000000000L, 2100000000L, 1900000000L),
    denominator = c(2000000000L, 2000000000L, 1500000000L, 2000000000L)
  )
  int_res <- whep::decompose_weighted_ratio(
    big_int,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  expect_equal(
    ratio_summary_rows(int_res)$global_ratio_start,
    rep(1, 4),
    tolerance = 1e-12
  )
  expect_equal(
    ratio_summary_rows(int_res)$global_ratio_end,
    rep(40 / 35, 4),
    tolerance = 1e-12
  )

  all_zero <- dplyr::mutate(base, numerator = 0)
  purrr::walk(c("kitagawa", "weights_first", "ratios_first"), function(m) {
    z_sum <- whep::decompose_weighted_ratio(
      all_zero,
      year,
      taxon,
      numerator / denominator,
      method = m
    ) |>
      ratio_summary_rows()
    expect_equal(z_sum$total_change, 0)
    expect_equal(z_sum$between_contribution, 0)
    expect_equal(z_sum$within_contribution, 0)
    expect_true(z_sum$net_change_near_zero)
    expect_equal(z_sum$cancellation_index, 0)
    expect_false(z_sum$effect_opposition)
  })

  r_col <- dplyr::mutate(base, data_access = "restricted")
  r_res <- whep::decompose_weighted_ratio(
    r_col,
    year,
    taxon,
    numerator / denominator
  )
  expect_identical(whep::whep_data_access(r_res), "restricted")
  expect_null(attr(r_res, ".internal.selfref"))

  r_grp <- r_col |>
    whep::whep_carry_access() |>
    dplyr::select(-"data_access") |>
    dplyr::group_by(.data$taxon)
  r_grp_res <- whep::decompose_weighted_ratio(
    r_grp,
    year,
    taxon,
    numerator / denominator
  )
  expect_identical(whep::whep_data_access(r_grp_res), "restricted")
  expect_null(attr(r_grp_res, ".internal.selfref"))

  grp_named <- dplyr::rename(base, group = "taxon")
  grp_res <- whep::decompose_weighted_ratio(
    grp_named,
    year,
    group,
    numerator / denominator
  )
  expect_identical(anyDuplicated(names(grp_res)), 0L)
  expect_identical(names(grp_res)[[3L]], "group")
})

test_that("reserved output column names in .by fail closed instead of duplicating", {
  base <- ratio_decomp_fixture()
  reserved <- c(
    "method",
    "component_type",
    "period_start",
    "total_change",
    "status"
  )
  for (nm in reserved) {
    d <- base
    names(d)[[2L]] <- nm
    expect_error(
      rlang::inject(whep::decompose_weighted_ratio(
        d,
        year,
        !!rlang::sym(nm),
        numerator / denominator
      )),
      class = "whep_ratio_input"
    )
  }
})

test_that("fractional Date groups align bijectively without silent double-counting", {
  fd1 <- structure(1000.1, class = "Date")
  fd2 <- structure(1000.6, class = "Date")
  dat <- ratio_decomp_fixture()
  dat$taxon <- c(fd1, fd2, fd2, fd1)

  res <- whep::decompose_weighted_ratio(
    dat,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  kit_g <- ratio_group_rows(res, "kitagawa")
  kit_s <- ratio_summary_rows(res, "kitagawa")

  expect_equal(kit_g$numerator_start, c(400, 1200))
  expect_equal(kit_g$numerator_end, c(900, 600))
  expect_equal(kit_s$global_ratio_start, 16, tolerance = 1e-12)
  expect_equal(kit_s$global_ratio_end, 15, tolerance = 1e-12)
})

test_that("near-stationary tiny-shift groups pass closure across all methods", {
  tiny_shift <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 100, 3,
    2000, "b", 200, 7,
    2020, "a", 100 * (1 + 1e-15), 3 * (1 + 1e-15),
    2020, "b", 200 * (1 - 1e-15), 7 * (1 + 1e-15)
  )
  res_tiny <- whep::decompose_weighted_ratio(
    tiny_shift,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  expect_identical(unique(res_tiny$status), "ok")
  expect_lt(
    max(abs(ratio_summary_rows(res_tiny)$closure_residual)),
    1e-12
  )
})

test_that("small-weight and zero-change tiny shifts pass closure across all methods", {
  small_weight_shift <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 1, 1e-10,
    2000, "b", 1e10, 1,
    2020, "a", 1, 1e-10 * (1 + 1e-12),
    2020, "b", 1e10, 1
  )
  res_sw <- whep::decompose_weighted_ratio(
    small_weight_shift,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  expect_identical(unique(res_sw$status), "ok")

  zero_change_shift <- tibble::tribble(
    ~year, ~taxon, ~numerator, ~denominator,
    2000, "a", 300, 3,
    2000, "b", 700, 7,
    2020, "a", 300, 3 * (1 + 1e-15),
    2020, "b", 700, 7 * (1 - 3 / 7 * 1e-15)
  )
  res_zc <- whep::decompose_weighted_ratio(
    zero_change_shift,
    year,
    taxon,
    numerator / denominator,
    method = "all"
  )
  expect_identical(unique(res_zc$status), "ok")
})

test_that("Inf - Inf intermediate overflows fail closed with whep_ratio_numerical", {
  # d = 0.3 repeated 3 times sums below 0.9 in both 64-bit and 80-bit IEEE-754,
  # so w = d / sum(d) > 1/3 and sum(w * xmax) overflows to Inf across CPUs.
  k <- 3L
  overflow_both <- tibble::tibble(
    year = rep(c(2000, 2020), each = k),
    taxon = rep(paste0("g", seq_len(k)), 2L),
    numerator = rep(0.3 * .Machine$double.xmax, 2L * k),
    denominator = rep(0.3, 2L * k)
  )
  for (m in c("kitagawa", "lmdi", "weights_first", "ratios_first")) {
    expect_error(
      whep::decompose_weighted_ratio(
        overflow_both,
        year,
        taxon,
        numerator / denominator,
        method = m
      ),
      class = "whep_ratio_numerical"
    )
  }
})

test_that(".ratio_decomp_summary handles NaN between/within without crashing", {
  nan_summary <- whep:::.ratio_decomp_summary(
    c(1, 1),
    c(1, 1),
    c(Inf, -Inf),
    c(0, 0),
    c(0, 0),
    "kitagawa"
  )
  expect_true(is.na(nan_summary$cancellation_index))
  expect_true(is.na(nan_summary$effect_opposition))
})

test_that("used NA factor levels in .by and ordered time fail closed", {
  na_group_lvl <- ratio_decomp_fixture()
  na_group_lvl$taxon <- factor(c("a", NA, "a", NA), exclude = NULL)
  expect_error(
    whep::decompose_weighted_ratio(
      na_group_lvl,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )

  na_time_used <- ratio_decomp_fixture()
  na_time_used$year <- factor(
    c("t1", "t1", NA, NA),
    levels = c("t1", NA),
    ordered = TRUE,
    exclude = NULL
  )
  expect_error(
    whep::decompose_weighted_ratio(
      na_time_used,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
})

test_that("ordered time with unused NA level decomposes cleanly", {
  na_time_unused <- ratio_decomp_fixture()[c(3, 4, 1, 2), ]
  na_time_unused$year <- factor(
    dplyr::if_else(na_time_unused$year == 2000, "t1", "t2"),
    levels = c("t1", "t2", NA),
    ordered = TRUE,
    exclude = NULL
  )
  res_unused <- whep::decompose_weighted_ratio(
    na_time_unused,
    year,
    taxon,
    numerator / denominator
  )
  expect_identical(as.character(res_unused$period_start), rep("t1", 3L))
  expect_identical(as.character(res_unused$period_end), rep("t2", 3L))
  expect_equal(ratio_summary_rows(res_unused)$total_change, -1)
})

test_that("non-finite Date, POSIXct, and POSIXlt periods fail closed", {
  base <- ratio_decomp_fixture()

  date_inf <- base
  date_inf$year <- as.Date(
    dplyr::if_else(base$year == 2000, 0, Inf),
    origin = "1970-01-01"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      date_inf,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_periods"
  )

  date_neginf <- base
  date_neginf$year <- as.Date(
    dplyr::if_else(base$year == 2000, -Inf, 0),
    origin = "1970-01-01"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      date_neginf,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_periods"
  )

  ct_inf <- base
  ct_inf$year <- as.POSIXct(
    dplyr::if_else(base$year == 2000, 0, Inf),
    origin = "1970-01-01",
    tz = "UTC"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      ct_inf,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_periods"
  )

  lt_inf <- base
  lt_inf$year <- as.POSIXlt(ct_inf$year)
  expect_error(
    whep::decompose_weighted_ratio(
      lt_inf,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_periods"
  )
})

test_that("raw .by columns and matrix columns fail closed", {
  raw_grp <- ratio_decomp_fixture()
  raw_grp$taxon <- as.raw(c(1L, 2L, 1L, 2L))
  expect_error(
    whep::decompose_weighted_ratio(
      raw_grp,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )

  mat_num <- ratio_decomp_fixture()
  mat_num$numerator <- matrix(
    c(400, 1200, 600, 900, 1, 2, 3, 4),
    nrow = 4L,
    ncol = 2L
  )
  expect_error(
    whep::decompose_weighted_ratio(
      mat_num,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )

  mat_by <- ratio_decomp_fixture()
  mat_by$taxon <- matrix(
    c("a", "b", "a", "b", "x", "y", "x", "y"),
    nrow = 4L,
    ncol = 2L
  )
  expect_error(
    whep::decompose_weighted_ratio(
      mat_by,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )

  mat_time <- ratio_decomp_fixture()
  mat_time$year <- matrix(c(2000, 2000, 2020, 2020), nrow = 4L, ncol = 1L)
  expect_error(
    whep::decompose_weighted_ratio(
      mat_time,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
})

test_that("missing ratio, time, or .by arguments fail closed cleanly", {
  base <- ratio_decomp_fixture()

  expect_error(
    whep::decompose_weighted_ratio(base, year, taxon),
    class = "whep_ratio_input"
  )

  with_blank_col <- tibble::new_tibble(
    stats::setNames(
      list(
        base$year,
        base$taxon,
        base$numerator,
        base$denominator,
        c(2000, 2000, 2020, 2020)
      ),
      c("year", "taxon", "numerator", "denominator", "")
    ),
    nrow = 4L
  )
  expect_error(
    whep::decompose_weighted_ratio(
      with_blank_col,
      ,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      with_blank_col,
      year,
      ,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
})

test_that("namespaced or named ratio calls and duplicate input columns fail closed", {
  base <- ratio_decomp_fixture()

  expect_error(
    whep::decompose_weighted_ratio(
      base,
      year,
      taxon,
      foo::`/`(numerator, denominator)
    ),
    class = "whep_ratio_input"
  )
  expect_error(
    whep::decompose_weighted_ratio(
      base,
      year,
      taxon,
      `/`(e2 = numerator, e1 = denominator)
    ),
    class = "whep_ratio_input"
  )

  dup_input <- tibble::new_tibble(
    list(
      year = base$year,
      taxon = base$taxon,
      numerator = base$numerator,
      denominator = base$denominator,
      numerator = c(-1, -1, -1, -1)
    ),
    nrow = 4L
  )
  expect_error(
    whep::decompose_weighted_ratio(
      dup_input,
      year,
      taxon,
      numerator / denominator
    ),
    class = "whep_ratio_input"
  )
})
