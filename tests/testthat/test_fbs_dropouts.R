.fbs_drop_fixture_row <- function(
  area_code,
  area,
  item_code,
  element_code,
  year,
  value
) {
  tibble::tibble(
    `Area Code` = as.integer(area_code),
    Area = as.character(area),
    `Item Code` = as.integer(item_code),
    `Element Code` = as.integer(element_code),
    Year = as.integer(year),
    Value = as.numeric(value)
  )
}

.fbs_drop_fixture_crosswalk <- function() {
  tibble::tribble(
    ~area_code, ~area_name,                      ~polity_code,     ~map_year_start, ~map_year_end, ~polity_end_year,
    110L,       "Japan",                         "JPN-1952-2025",  1961L,           2024L,         2025L,
    151L,       "Netherlands Antilles (former)", "ANT-1961-2010",  1961L,           2010L,         2010L,
    206L,       "Sudan (former)",                "SUD-1956-2011",  1961L,           2011L,         2011L,
    116L,       "DPR Korea",                     "PRK-1948-2025",  1961L,           2024L,         2025L,
    13L,        "Bahrain",                       "BHR-1800-2025",  1961L,           2024L,         2025L,
    196L,       "Seychelles",                    "SYC-1903-2025",  1961L,           2024L,         2025L,
    203L,       "Spain",                         "ESP-1975-2025",  1975L,           2024L,         2025L
  )
}

test_that("continuous coverage with only dissolved polities returns ok = TRUE", {
  fbs_old <- dplyr::bind_rows(
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2012:2013, c(900, 920)),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2012:2013,
      c(3000, 3100)
    ),
    .fbs_drop_fixture_row(151L, "Neth Antilles", 2763L, 5511L, 2010L, 19),
    .fbs_drop_fixture_row(
      206L,
      "Sudan (former)",
      2761L,
      5511L,
      2010:2011,
      c(73, 73)
    ),
    # Aggregates must be ignored
    .fbs_drop_fixture_row(
      5000L,
      "World",
      2762L,
      5511L,
      2010:2013,
      rep(1000, 4)
    ),
    .fbs_drop_fixture_row(351L, "China", 2762L, 5511L, 2010:2013, rep(500, 4))
  )
  fbs_new <- dplyr::bind_rows(
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2762L,
      5511L,
      2014:2016,
      c(910, 915, 920)
    ),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2014:2016,
      c(3050, 3060, 3070)
    )
  )

  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = 2010L:2013L,
    target_years = 2014L:2016L,
    crosswalk = .fbs_drop_fixture_crosswalk()
  )

  expect_true(res$ok)
  expect_equal(res$summary$n_old_overlap_areas, 3L)
  expect_equal(res$summary$n_complete_dropouts, 0L)
  expect_equal(res$summary$n_dissolved_polities, 2L)
  expect_equal(res$dropouts$area_code, c(151L, 206L))
  expect_equal(
    res$dropouts$dropout_kind,
    c("dissolved_polity", "dissolved_polity")
  )
  expect_false(any(res$dropouts$polity_active_in_target))
  expect_equal(nrow(res$late_starts), 0L)
  expect_equal(nrow(res$vintage_diff), 0L)
})

test_that("complete dropouts, tail dropouts, and late starts are classified", {
  fbs_old <- dplyr::bind_rows(
    # Spain: continuous
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2012:2013, c(900, 920)),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2012:2013,
      c(3000, 3100)
    ),
    # Japan: complete post-2013 dropout with fish prod/food and non-fish food
    .fbs_drop_fixture_row(
      110L,
      "Japan",
      2763L,
      5511L,
      2012:2013,
      c(4800, 5000)
    ),
    .fbs_drop_fixture_row(
      110L,
      "Japan",
      2763L,
      5142L,
      2012:2013,
      c(6600, 6800)
    ),
    .fbs_drop_fixture_row(
      110L,
      "Japan",
      2807L,
      5142L,
      2012:2013,
      c(7000, 7200)
    ),
    # DPRK: present 2014-2015, drops in 2016 (tail dropout)
    .fbs_drop_fixture_row(
      116L,
      "DPR Korea",
      2762L,
      5511L,
      2012:2013,
      c(700, 720)
    ),
    .fbs_drop_fixture_row(
      116L,
      "DPR Korea",
      2511L,
      5142L,
      2012:2013,
      c(2000, 2100)
    )
  )
  fbs_new <- dplyr::bind_rows(
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2762L,
      5511L,
      2014:2016,
      c(910, 915, 920)
    ),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2014:2016,
      c(3050, 3060, 3070)
    ),
    .fbs_drop_fixture_row(
      116L,
      "DPR Korea",
      2762L,
      5511L,
      2014:2015,
      c(800, 810)
    ),
    .fbs_drop_fixture_row(
      116L,
      "DPR Korea",
      2511L,
      5142L,
      2014:2015,
      c(2100, 2150)
    ),
    # Bahrain: absent from fbs_old, enters only in 2016
    .fbs_drop_fixture_row(13L, "Bahrain", 2762L, 5142L, 2016L, 28)
  )

  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = 2010L:2013L,
    crosswalk = .fbs_drop_fixture_crosswalk()
  )

  expect_false(res$ok)
  expect_equal(res$summary$n_complete_dropouts, 1L)
  expect_equal(res$summary$n_tail_dropouts, 1L)
  expect_equal(res$summary$n_late_starts, 1L)

  jp <- dplyr::filter(res$dropouts, .data$area_code == 110L)
  expect_equal(jp$dropout_kind, "complete_dropout")
  expect_equal(jp$polity_code, "JPN-1952-2025")
  expect_true(jp$polity_active_in_target)
  expect_equal(jp$missing_target_years, 3L)
  expect_equal(jp$old_fish_prod_kt_yr, 4900)
  expect_equal(jp$old_fish_food_kt_yr, 6700)
  expect_equal(jp$old_nonfish_food_kt_yr, 7100)

  prk <- dplyr::filter(res$dropouts, .data$area_code == 116L)
  expect_equal(prk$dropout_kind, "tail_dropout")
  expect_equal(prk$new_target_years, 2L)
  expect_equal(prk$missing_target_years, 1L)
  expect_equal(prk$new_max_year, 2015L)

  expect_equal(res$late_starts$area_code, 13L)
  expect_equal(res$late_starts$new_min_year, 2016L)
  expect_equal(res$late_starts$missing_target_years, 2L)
})

test_that("fish-only and non-fish-only item-group dropouts are detected", {
  fbs_old <- dplyr::bind_rows(
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2013L, 900),
    .fbs_drop_fixture_row(203L, "Spain", 2511L, 5142L, 2013L, 3000),
    .fbs_drop_fixture_row(196L, "Seychelles", 2763L, 5511L, 2013L, 120),
    .fbs_drop_fixture_row(196L, "Seychelles", 2511L, 5142L, 2013L, 10)
  )
  fbs_new <- dplyr::bind_rows(
    # Spain keeps non-fish for 2014-2015 but loses fish completely
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2014:2015,
      c(3050, 3100)
    ),
    # Seychelles keeps fish for 2014-2015 but loses non-fish in 2015
    .fbs_drop_fixture_row(
      196L,
      "Seychelles",
      2763L,
      5511L,
      2014:2015,
      c(125, 130)
    ),
    .fbs_drop_fixture_row(196L, "Seychelles", 2511L, 5142L, 2014L, 11)
  )

  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = 2013L,
    target_years = 2014L:2015L,
    crosswalk = .fbs_drop_fixture_crosswalk()
  )

  expect_false(res$ok)
  expect_equal(res$summary$n_fish_only_dropouts, 1L)
  expect_equal(res$summary$n_nonfish_only_dropouts, 1L)
  expect_equal(
    res$dropouts$dropout_kind[match(c(203L, 196L), res$dropouts$area_code)],
    c("fish_only_dropout", "nonfish_only_dropout")
  )
})

test_that("candidate_new vintage diff catches both restored and dropped areas", {
  fbs_old <- dplyr::bind_rows(
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2013L, 900),
    .fbs_drop_fixture_row(203L, "Spain", 2511L, 5142L, 2013L, 3000)
  )
  fbs_new <- dplyr::bind_rows(
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2014:2015, c(910, 920)),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2014:2015,
      c(3050, 3060)
    ),
    .fbs_drop_fixture_row(
      196L,
      "Seychelles",
      2763L,
      5511L,
      2014:2015,
      c(125, 130)
    )
  )
  # Candidate restores Japan (110) but drops Seychelles (196)
  cand_new <- dplyr::bind_rows(
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2014:2015, c(910, 920)),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2014:2015,
      c(3050, 3060)
    ),
    .fbs_drop_fixture_row(110L, "Japan", 2763L, 5511L, 2014:2015, c(4400, 4350))
  )

  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = 2013L,
    target_years = 2014L:2015L,
    candidate_new = cand_new,
    crosswalk = .fbs_drop_fixture_crosswalk()
  )

  # Even with zero old->new dropouts, removing Seychelles in candidate fails ok
  expect_false(res$ok)
  expect_equal(res$summary$n_candidate_added, 1L)
  expect_equal(res$summary$n_candidate_removed, 1L)
  expect_equal(res$vintage_diff$area_code, c(110L, 196L))
  expect_equal(
    res$vintage_diff$change_kind,
    c("added_in_candidate", "removed_in_candidate")
  )
})

test_that("packaged polity_area_crosswalk distinguishes active vs dissolved areas", {
  fbs_old <- dplyr::bind_rows(
    .fbs_drop_fixture_row(110L, "Japan", 2763L, 5511L, 2013L, 4800),
    .fbs_drop_fixture_row(17L, "Bermuda", 2763L, 5142L, 2013L, 2.5),
    .fbs_drop_fixture_row(276L, "Sudan", 2761L, 5511L, 2013L, 36),
    .fbs_drop_fixture_row(
      151L,
      "Netherlands Antilles",
      2763L,
      5511L,
      2010L,
      19
    ),
    .fbs_drop_fixture_row(206L, "Sudan (former)", 2761L, 5511L, 2011L, 73)
  )
  fbs_new <- .fbs_drop_fixture_row(
    203L,
    "Spain",
    2762L,
    5511L,
    2014:2015,
    c(900, 910)
  )

  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = 2010L:2013L,
    target_years = 2014L:2015L
  )

  got <- stats::setNames(res$dropouts$dropout_kind, res$dropouts$area_code)
  expect_equal(unname(got["110"]), "complete_dropout")
  expect_equal(unname(got["17"]), "complete_dropout")
  expect_equal(unname(got["276"]), "complete_dropout")
  expect_equal(unname(got["151"]), "dissolved_polity")
  expect_equal(unname(got["206"]), "dissolved_polity")
})

test_that("minimal schema without Element Code/Value and empty frames work", {
  fbs_old <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year,
    110L,         2763L,        2013L
  )
  fbs_new <- tibble::tibble(
    `Area Code` = integer(),
    `Item Code` = integer(),
    Year = integer()
  )

  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = 2010L:2013L,
    target_years = 2014L:2015L,
    crosswalk = NULL
  )

  expect_false(res$ok)
  expect_equal(res$dropouts$area_code, 110L)
  expect_true(is.na(res$dropouts$old_fish_prod_kt_yr))
  expect_true(is.na(res$dropouts$polity_code))
  expect_true(res$dropouts$polity_active_in_target)
})

test_that("invalid inputs abort with structured condition classes", {
  valid <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Year,
    203L,         2762L,        2014L
  )

  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(list(), valid),
    class = "whep_fbs_dropouts_schema"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      tibble::tibble(`Area Code` = 1L, Year = 2013L),
      valid
    ),
    class = "whep_fbs_dropouts_schema"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = integer()
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      tibble::tribble(~`Area Code`, ~`Item Code`, ~Year, 203L, 2762L, 2013L),
      overlap_years = 2010L:2013L
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = 2013L,
      target_years = 2014L,
      candidate_new = tibble::tibble(x = 1L)
    ),
    class = "whep_fbs_dropouts_schema"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(valid, list()),
    class = "whep_fbs_dropouts_schema"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = 2013L,
      target_years = 2014L,
      candidate_new = list()
    ),
    class = "whep_fbs_dropouts_schema"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = c(2012L, NA_integer_)
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = 2012.5,
      target_years = 2014L
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = Inf,
      target_years = 2014L
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = 2013L,
      target_years = integer()
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      valid,
      valid,
      overlap_years = 2013L,
      target_years = c(2014.5)
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )
})

test_that("summary partition, disjointness, ok flag, order invariance, and idempotency hold", {
  cw_full <- dplyr::bind_rows(
    .fbs_drop_fixture_crosswalk(),
    tibble::tribble(
      ~area_code, ~area_name, ~polity_code,     ~map_year_start, ~map_year_end, ~polity_end_year,
      68L,        "France",   "FRA-1958-2025",  1961L,           2024L,         2025L,
      79L,        "Germany",  "DEU-1990-2025",  1990L,           2024L,         2025L,
      106L,       "Italy",    "ITA-1946-2025",  1961L,           2024L,         2025L
    )
  )

  fbs_old <- dplyr::bind_rows(
    # 203 Spain: continuous
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2012:2013, c(900, 920)),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2012:2013,
      c(3000, 3100)
    ),
    # 151 Neth Antilles: dissolved polity (end 2010)
    .fbs_drop_fixture_row(151L, "Neth Antilles", 2763L, 5511L, 2010L, 19),
    # 110 Japan: complete dropout
    .fbs_drop_fixture_row(
      110L,
      "Japan",
      2763L,
      5511L,
      2012:2013,
      c(4800, 5000)
    ),
    # 116 DPR Korea: tail dropout
    .fbs_drop_fixture_row(
      116L,
      "DPR Korea",
      2762L,
      5511L,
      2012:2013,
      c(700, 720)
    ),
    # 68 France: fish-only dropout
    .fbs_drop_fixture_row(68L, "France", 2762L, 5511L, 2013L, 400),
    .fbs_drop_fixture_row(68L, "France", 2511L, 5142L, 2013L, 2000),
    # 196 Seychelles: nonfish-only dropout
    .fbs_drop_fixture_row(196L, "Seychelles", 2763L, 5511L, 2013L, 120),
    .fbs_drop_fixture_row(196L, "Seychelles", 2511L, 5142L, 2013L, 10)
  )
  fbs_new <- dplyr::bind_rows(
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2762L,
      5511L,
      2014:2016,
      c(910, 915, 920)
    ),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2014:2016,
      c(3050, 3060, 3070)
    ),
    .fbs_drop_fixture_row(
      116L,
      "DPR Korea",
      2762L,
      5511L,
      2014:2015,
      c(800, 810)
    ),
    .fbs_drop_fixture_row(
      68L,
      "France",
      2511L,
      5142L,
      2014:2016,
      c(2010, 2020, 2030)
    ),
    .fbs_drop_fixture_row(
      196L,
      "Seychelles",
      2763L,
      5511L,
      2014:2016,
      c(125, 130, 135)
    ),
    .fbs_drop_fixture_row(196L, "Seychelles", 2511L, 5142L, 2014L, 11),
    # 13 Bahrain: late start (enters 2016)
    .fbs_drop_fixture_row(13L, "Bahrain", 2762L, 5142L, 2016L, 28),
    # 79 Germany: on-time new entrant (all target years -> NOT late start)
    .fbs_drop_fixture_row(
      79L,
      "Germany",
      2762L,
      5142L,
      2014:2016,
      c(500, 510, 520)
    )
  )
  cand_new <- dplyr::bind_rows(
    dplyr::filter(fbs_new, .data$`Area Code` != 196L),
    .fbs_drop_fixture_row(
      106L,
      "Italy",
      2762L,
      5511L,
      2014:2016,
      c(300, 310, 320)
    )
  )

  res <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old,
    fbs_new = fbs_new,
    overlap_years = 2010L:2013L,
    target_years = 2014L:2016L,
    candidate_new = cand_new,
    crosswalk = cw_full
  )

  sm <- res$summary
  dr <- res$dropouts
  ls <- res$late_starts
  vd <- res$vintage_diff

  # Exact accounting & partition identities
  expect_equal(
    nrow(dr),
    sm$n_complete_dropouts +
      sm$n_dissolved_polities +
      sm$n_tail_dropouts +
      sm$n_fish_only_dropouts +
      sm$n_nonfish_only_dropouts
  )
  expect_equal(nrow(ls), sm$n_late_starts)
  expect_equal(nrow(vd), sm$n_candidate_added + sm$n_candidate_removed)
  expect_equal(dr$missing_target_years, 3L - dr$new_target_years)
  expect_equal(ls$missing_target_years, 3L - ls$new_target_years)
  expect_true(all(ls$new_target_years >= 1L & ls$new_target_years < 3L))
  expect_length(intersect(dr$area_code, ls$area_code), 0L)
  expect_false(79L %in% ls$area_code)
  expect_equal(ls$area_code, 13L)
  expect_false(res$ok)

  # Only late starts + dissolved + candidate_added -> ok remains TRUE
  ok_old <- dplyr::bind_rows(
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2013L, 900),
    .fbs_drop_fixture_row(151L, "Neth Antilles", 2763L, 5511L, 2010L, 19)
  )
  ok_new <- dplyr::bind_rows(
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2762L,
      5511L,
      2014:2016,
      c(910, 915, 920)
    ),
    .fbs_drop_fixture_row(13L, "Bahrain", 2762L, 5142L, 2016L, 28)
  )
  ok_cand <- dplyr::bind_rows(
    ok_new,
    .fbs_drop_fixture_row(
      106L,
      "Italy",
      2762L,
      5511L,
      2014:2016,
      c(300, 310, 320)
    )
  )
  res_ok <- whep:::.diagnose_fbs_vintage_dropouts(
    ok_old,
    ok_new,
    overlap_years = 2010L:2013L,
    target_years = 2014L:2016L,
    candidate_new = ok_cand,
    crosswalk = cw_full
  )
  expect_true(res_ok$ok)
  expect_equal(res_ok$summary$n_late_starts, 1L)
  expect_equal(res_ok$summary$n_candidate_added, 1L)
  expect_equal(res_ok$summary$n_candidate_removed, 0L)

  # Identical candidate produces 0-row vintage_diff
  res_same <- whep:::.diagnose_fbs_vintage_dropouts(
    ok_old,
    ok_new,
    overlap_years = 2010L:2013L,
    target_years = 2014L:2016L,
    candidate_new = ok_new,
    crosswalk = cw_full
  )
  expect_equal(nrow(res_same$vintage_diff), 0L)
  expect_true(res_same$ok)

  # Row-order invariance and idempotency
  res_rev <- whep:::.diagnose_fbs_vintage_dropouts(
    fbs_old = fbs_old[rev(seq_len(nrow(fbs_old))), ],
    fbs_new = fbs_new[rev(seq_len(nrow(fbs_new))), ],
    overlap_years = c(2013L, 2011L, 2012L, 2010L, 2013L),
    target_years = c(2016L, 2014L, 2015L, 2016L),
    candidate_new = cand_new[rev(seq_len(nrow(cand_new))), ],
    crosswalk = cw_full[rev(seq_len(nrow(cw_full))), ]
  )
  expect_identical(res_rev, res)
  expect_identical(
    whep:::.diagnose_fbs_vintage_dropouts(
      fbs_old = fbs_old,
      fbs_new = fbs_new,
      overlap_years = 2010L:2013L,
      target_years = 2014L:2016L,
      candidate_new = cand_new,
      crosswalk = cw_full
    ),
    res
  )
})

test_that("contiguous vs non-contiguous series, boundaries, duplicates, and dt work cleanly", {
  # Contiguous inferred target_years flags gap at 2015; explicit c(2014,2016) passes
  old_sp <- .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2013L, 900)
  new_gap <- .fbs_drop_fixture_row(
    203L,
    "Spain",
    2762L,
    5511L,
    c(2014L, 2016L),
    c(910, 920)
  )
  res_contig <- whep:::.diagnose_fbs_vintage_dropouts(
    old_sp,
    new_gap,
    overlap_years = 2013L,
    crosswalk = .fbs_drop_fixture_crosswalk()
  )
  res_noncontig <- whep:::.diagnose_fbs_vintage_dropouts(
    old_sp,
    new_gap,
    overlap_years = 2013L,
    target_years = c(2014L, 2016L),
    crosswalk = .fbs_drop_fixture_crosswalk()
  )
  expect_false(res_contig$ok)
  expect_equal(res_contig$dropouts$dropout_kind, "tail_dropout")
  expect_equal(res_contig$dropouts$missing_target_years, 1L)
  expect_true(res_noncontig$ok)
  expect_equal(nrow(res_noncontig$dropouts), 0L)

  # polity_end_year boundary: == min(target) is active, == min(target) - 1 is dissolved
  cw_edge <- tibble::tribble(
    ~area_code, ~area_name,  ~polity_code,    ~map_year_start, ~map_year_end, ~polity_end_year,
    10L,        "EdgeEnd",   "EDG-1900-2014", 1961L,           2014L,         2014L,
    11L,        "EdgePrev",  "PRV-1900-2013", 1961L,           2013L,         2013L,
    12L,        "OpenEnded", "OPN-1900-2025", 1961L,           2000L,         NA_integer_,
    12L,        "OpenEnded", "OPN-2001-2025", 2001L,           2024L,         NA_integer_
  )
  old_edge <- dplyr::bind_rows(
    .fbs_drop_fixture_row(10L, "", 2762L, 5511L, 2013L, 100),
    .fbs_drop_fixture_row(11L, NA_character_, 2762L, 5511L, 2013L, 100),
    .fbs_drop_fixture_row(12L, "", 2762L, 5511L, 2013L, 100)
  )
  new_edge <- .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2014L, 900)
  res_edge <- whep:::.diagnose_fbs_vintage_dropouts(
    old_edge,
    new_edge,
    overlap_years = 2013L,
    target_years = 2014L,
    crosswalk = cw_edge
  )
  kind_of <- stats::setNames(
    res_edge$dropouts$dropout_kind,
    res_edge$dropouts$area_code
  )
  pol_of <- stats::setNames(
    res_edge$dropouts$polity_code,
    res_edge$dropouts$area_code
  )
  nm_of <- stats::setNames(
    res_edge$dropouts$area_name,
    res_edge$dropouts$area_code
  )
  expect_identical(unname(kind_of["10"]), "complete_dropout")
  expect_identical(unname(kind_of["11"]), "dissolved_polity")
  expect_identical(unname(kind_of["12"]), "complete_dropout")
  expect_identical(unname(pol_of["12"]), "OPN-2001-2025")
  # Empty string / NA area_name falls back to crosswalk area_name
  expect_identical(unname(nm_of["10"]), "EdgeEnd")
  expect_identical(unname(nm_of["11"]), "EdgePrev")

  # All 12 fish item codes are recognised; 2501 & >=2900 excluded from non-fish
  fish_all <- whep:::.fbs_fish_item_codes()
  expect_length(fish_all, 12L)
  expect_false(whep:::.fbs_drop_is_nonfish(2501L, fish_all))
  expect_false(whep:::.fbs_drop_is_nonfish(2901L, fish_all))
  expect_true(all(!whep:::.fbs_drop_is_nonfish(fish_all, fish_all)))
  expect_true(whep:::.fbs_drop_is_nonfish(2511L, fish_all))

  # Duplicate rows per year do not inflate year counts; NA keys & >=5000 dropped
  old_dup <- dplyr::bind_rows(
    .fbs_drop_fixture_row(110L, "Japan", 2763L, 5511L, 2013L, 1000),
    .fbs_drop_fixture_row(110L, "Japan", 2763L, 5511L, 2013L, 2000),
    .fbs_drop_fixture_row(4999L, "MaxValid", 2511L, 5142L, 2013L, 50),
    .fbs_drop_fixture_row(NA_integer_, "Missing", 2763L, 5511L, 2013L, 99),
    .fbs_drop_fixture_row(110L, "Japan", NA_integer_, 5511L, 2013L, 99),
    .fbs_drop_fixture_row(110L, "Japan", 2763L, 5511L, NA_integer_, 99)
  )
  res_dup <- whep:::.diagnose_fbs_vintage_dropouts(
    old_dup,
    new_edge,
    overlap_years = 2013L,
    target_years = 2014L,
    crosswalk = .fbs_drop_fixture_crosswalk()
  )
  jp_dup <- dplyr::filter(res_dup$dropouts, .data$area_code == 110L)
  expect_equal(jp_dup$old_years, 1L)
  expect_equal(jp_dup$old_fish_years, 1L)
  expect_equal(jp_dup$old_fish_prod_kt_yr, 3000)
  expect_equal(jp_dup$old_nonfish_food_kt_yr, 0)
  expect_true(4999L %in% res_dup$dropouts$area_code)

  # Empty fbs_old still returns ok = TRUE and detects late_starts / vintage_diff
  empty_fbs <- old_sp[0L, ]
  res_no_old <- whep:::.diagnose_fbs_vintage_dropouts(
    empty_fbs,
    new_gap,
    overlap_years = 2013L,
    target_years = 2014L:2016L,
    candidate_new = empty_fbs,
    crosswalk = .fbs_drop_fixture_crosswalk()
  )
  expect_false(res_no_old$ok)
  expect_equal(nrow(res_no_old$dropouts), 0L)
  expect_equal(nrow(res_no_old$late_starts), 1L)
  expect_equal(res_no_old$vintage_diff$change_kind, "removed_in_candidate")

  # data.table inputs remain immutable and emit clean tibbles without selfref
  dt_old <- data.table::as.data.table(old_sp)
  dt_new <- data.table::as.data.table(new_gap)
  dt_cw <- data.table::as.data.table(.fbs_drop_fixture_crosswalk())
  snap_old <- serialize(dt_old, NULL)
  snap_new <- serialize(dt_new, NULL)
  snap_cw <- serialize(dt_cw, NULL)
  res_dt <- whep:::.diagnose_fbs_vintage_dropouts(
    dt_old,
    dt_new,
    overlap_years = 2013L,
    target_years = 2014L:2016L,
    candidate_new = dt_new,
    crosswalk = dt_cw
  )
  expect_identical(serialize(dt_old, NULL), snap_old)
  expect_identical(serialize(dt_new, NULL), snap_new)
  expect_identical(serialize(dt_cw, NULL), snap_cw)
  expect_null(attr(res_dt$dropouts, ".internal.selfref"))
  expect_null(attr(res_dt$late_starts, ".internal.selfref"))
  expect_null(attr(res_dt$vintage_diff, ".internal.selfref"))
  expect_null(attr(res_dt$summary, ".internal.selfref"))
})

test_that("fbs_dropouts fixes provenance, aggregate target_years, year overflow, crosswalk schema, and macro items", {
  r_tag <- tibble::tibble(data_access = "restricted")
  f_old <- .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2013L, 900)
  f_new <- .fbs_drop_fixture_row(
    203L,
    "Spain",
    2762L,
    5511L,
    2014L:2015L,
    c(910, 920)
  )
  cw <- .fbs_drop_fixture_crosswalk()

  # Bug 14: restricted provenance propagates from every input onto all 4 tables
  cases_r <- list(
    whep:::.diagnose_fbs_vintage_dropouts(
      whep::whep_carry_access(f_old, r_tag),
      f_new,
      overlap_years = 2013L,
      target_years = 2014L:2015L,
      crosswalk = cw
    ),
    whep:::.diagnose_fbs_vintage_dropouts(
      f_old,
      whep::whep_carry_access(f_new, r_tag),
      overlap_years = 2013L,
      target_years = 2014L:2015L,
      crosswalk = cw
    ),
    whep:::.diagnose_fbs_vintage_dropouts(
      f_old,
      f_new,
      overlap_years = 2013L,
      target_years = 2014L:2015L,
      candidate_new = whep::whep_carry_access(f_new, r_tag),
      crosswalk = cw
    ),
    whep:::.diagnose_fbs_vintage_dropouts(
      f_old,
      f_new,
      overlap_years = 2013L,
      target_years = 2014L:2015L,
      crosswalk = whep::whep_carry_access(cw, r_tag)
    )
  )
  for (res_r in cases_r) {
    expect_identical(whep::whep_data_access(res_r$dropouts), "restricted")
    expect_identical(whep::whep_data_access(res_r$late_starts), "restricted")
    expect_identical(whep::whep_data_access(res_r$vintage_diff), "restricted")
    expect_identical(whep::whep_data_access(res_r$summary), "restricted")
  }

  # Bug 15: aggregate-only rows (>= 5000 / 351) do not contaminate inferred target_years
  f_new_agg <- dplyr::bind_rows(
    f_new,
    .fbs_drop_fixture_row(5000L, "World", 2762L, 5511L, 2016L, 50000),
    .fbs_drop_fixture_row(351L, "China", 2762L, 5511L, 2017L, 20000)
  )
  res_agg <- whep:::.diagnose_fbs_vintage_dropouts(
    f_old,
    f_new_agg,
    overlap_years = 2013L,
    crosswalk = cw
  )
  expect_true(res_agg$ok)
  expect_identical(nrow(res_agg$dropouts), 0L)

  agg_only_new <- .fbs_drop_fixture_row(
    5000L,
    "World",
    2762L,
    5511L,
    2014L,
    50000
  )
  expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      f_old,
      agg_only_new,
      overlap_years = 2013L,
      crosswalk = cw
    ),
    class = "whep_fbs_dropouts_invalid_years"
  )

  # Bug 16: overlap_years / target_years integer overflow aborts cleanly
  expect_no_warning(expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      f_old,
      f_new,
      overlap_years = 1e12,
      crosswalk = cw
    ),
    class = "whep_fbs_dropouts_invalid_years"
  ))
  expect_no_warning(expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      f_old,
      f_new,
      overlap_years = 2013L,
      target_years = 1e12,
      crosswalk = cw
    ),
    class = "whep_fbs_dropouts_invalid_years"
  ))
  expect_no_warning(expect_error(
    whep:::.diagnose_fbs_vintage_dropouts(
      f_old,
      f_new,
      overlap_years = .Machine$integer.max,
      crosswalk = cw
    ),
    class = "whep_fbs_dropouts_invalid_years"
  ))

  # Bug 17: invalid crosswalk missing area_code / polity_code aborts with schema class
  for (bad_cw in list(
    "not_a_df",
    tibble::tibble(area_code = 203L),
    tibble::tibble(polity_code = "ESP-1975-2025")
  )) {
    expect_no_warning(expect_error(
      whep:::.diagnose_fbs_vintage_dropouts(
        f_old,
        f_new,
        overlap_years = 2013L,
        target_years = 2014L:2015L,
        crosswalk = bad_cw
      ),
      class = "whep_fbs_dropouts_schema"
    ))
  }

  # Bug 18: macro-only rows (2501 / >= 2900) do not mask complete or tail dropouts
  old_macro <- dplyr::bind_rows(
    .fbs_drop_fixture_row(203L, "Spain", 2762L, 5511L, 2013L, 900),
    .fbs_drop_fixture_row(203L, "Spain", 2511L, 5142L, 2013L, 3000),
    .fbs_drop_fixture_row(110L, "Japan", 2763L, 5511L, 2013L, 4800),
    .fbs_drop_fixture_row(110L, "Japan", 2511L, 5142L, 2013L, 7000),
    .fbs_drop_fixture_row(116L, "DPR Korea", 2762L, 5511L, 2013L, 700),
    .fbs_drop_fixture_row(116L, "DPR Korea", 2511L, 5142L, 2013L, 2000)
  )
  new_macro <- dplyr::bind_rows(
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2762L,
      5511L,
      2014L:2015L,
      c(910, 920)
    ),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2511L,
      5142L,
      2014L:2015L,
      c(3050, 3100)
    ),
    .fbs_drop_fixture_row(
      203L,
      "Spain",
      2501L,
      511L,
      2014L:2016L,
      c(46, 46, 46)
    ),
    # Japan has ONLY population (2501) and Grand Total (2901) -> complete_dropout
    .fbs_drop_fixture_row(110L, "Japan", 2501L, 511L, 2014L:2015L, c(127, 127)),
    .fbs_drop_fixture_row(
      110L,
      "Japan",
      2901L,
      664L,
      2014L:2015L,
      c(2700, 2700)
    ),
    # DPR Korea has commodities in 2014 and ONLY population (2501) in 2015 -> tail_dropout
    .fbs_drop_fixture_row(116L, "DPR Korea", 2762L, 5511L, 2014L, 710),
    .fbs_drop_fixture_row(116L, "DPR Korea", 2511L, 5142L, 2014L, 2050),
    .fbs_drop_fixture_row(116L, "DPR Korea", 2501L, 511L, 2015L, 25)
  )
  res_macro <- whep:::.diagnose_fbs_vintage_dropouts(
    old_macro,
    new_macro,
    overlap_years = 2013L,
    crosswalk = cw
  )
  kind_m <- stats::setNames(
    res_macro$dropouts$dropout_kind,
    res_macro$dropouts$area_code
  )
  expect_identical(unname(kind_m["110"]), "complete_dropout")
  expect_identical(unname(kind_m["116"]), "tail_dropout")
  expect_false("203" %in% names(kind_m))
  expect_identical(res_macro$summary$n_fish_only_dropouts, 0L)
})
