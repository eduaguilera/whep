.fixed_time <- function() {
  as.POSIXct("2026-01-01", tz = "UTC")
}

.inputs_fixture <- function() {
  tibble::tribble(
    ~alias, ~board_url, ~version,
    "trade", "url-a", "v1",
    "production", "url-b", "v2"
  )
}

testthat::test_that("record_provenance records all inputs by default", {
  testthat::skip_if_not_installed("pointblank")
  prov <- whep::record_provenance(
    inputs = .inputs_fixture(),
    recorded_at = .fixed_time()
  )

  prov |>
    pointblank::expect_col_exists(
      c(
        "recorded_at",
        "whep_version",
        "r_version",
        "input_alias",
        "input_version"
      )
    )
  testthat::expect_equal(nrow(prov), 2)
  testthat::expect_setequal(prov$input_alias, c("trade", "production"))
  testthat::expect_true(all(prov$recorded_at == .fixed_time()))
})

testthat::test_that("record_provenance filters to requested aliases", {
  prov <- whep::record_provenance(
    aliases = "production",
    inputs = .inputs_fixture(),
    recorded_at = .fixed_time()
  )

  testthat::expect_equal(prov$input_alias, "production")
  testthat::expect_equal(prov$input_version, "v2")
})

testthat::test_that("record_provenance aborts on unknown alias", {
  testthat::expect_error(
    whep::record_provenance(
      aliases = "nope",
      inputs = .inputs_fixture()
    ),
    "Unknown input alias"
  )
})

testthat::test_that("attach/get provenance round-trips", {
  prov <- whep::record_provenance(
    inputs = .inputs_fixture(),
    recorded_at = .fixed_time()
  )
  result <- whep::attach_provenance(tibble::tibble(value = 1), prov)

  testthat::expect_equal(whep::get_provenance(result), prov)
  testthat::expect_equal(nrow(result), 1)
})

testthat::test_that("get_provenance returns NULL when absent", {
  testthat::expect_null(whep::get_provenance(tibble::tibble(value = 1)))
})

testthat::test_that("get_provenance uses exact attribute matching", {
  obj <- structure(
    tibble::tibble(value = 1),
    whep_provenance_extra = "wrong_attr"
  )
  testthat::expect_null(whep::get_provenance(obj))
})

testthat::test_that("record_provenance validates inputs, aliases, and recorded_at", {
  testthat::expect_error(
    whep::record_provenance(
      aliases = "trade",
      inputs = .inputs_fixture(),
      recorded_at = NULL
    ),
    class = "whep_provenance_input_error"
  )
  testthat::expect_error(
    whep::record_provenance(
      aliases = "trade",
      inputs = .inputs_fixture(),
      recorded_at = .fixed_time() + c(0, 1)
    ),
    class = "whep_provenance_input_error"
  )
  testthat::expect_error(
    whep::record_provenance(
      inputs = list(alias = "trade", version = "v1"),
      recorded_at = .fixed_time()
    ),
    class = "whep_provenance_input_error"
  )
  testthat::expect_error(
    whep::record_provenance(
      aliases = 1,
      inputs = tibble::tibble(alias = c("1", "2"), version = c("v1", "v2")),
      recorded_at = .fixed_time()
    ),
    class = "whep_provenance_input_error"
  )
  testthat::expect_error(
    whep::record_provenance(
      aliases = NA_character_,
      inputs = tibble::tibble(
        alias = c("trade", NA_character_),
        version = c("v1", "v2")
      ),
      recorded_at = .fixed_time()
    ),
    class = "whep_provenance_input_error"
  )
  testthat::expect_error(
    whep::record_provenance(
      aliases = "trade",
      inputs = tibble::tibble(
        alias = c("trade", "trade"),
        version = c("v1", "v2")
      ),
      recorded_at = .fixed_time()
    ),
    class = "whep_provenance_input_error"
  )

  # Duplicate requested aliases collapse to one row per recorded input
  dedup <- whep::record_provenance(
    aliases = c("trade", "trade"),
    inputs = .inputs_fixture(),
    recorded_at = .fixed_time()
  )
  testthat::expect_identical(nrow(dedup), 1L)
  testthat::expect_identical(dedup$input_alias, "trade")

  # Empty aliases returns a typed 0-row provenance tibble
  zero <- whep::record_provenance(
    aliases = character(),
    inputs = .inputs_fixture(),
    recorded_at = .fixed_time()
  )
  testthat::expect_identical(nrow(zero), 0L)
  testthat::expect_identical(
    names(zero),
    c(
      "recorded_at",
      "whep_version",
      "r_version",
      "input_alias",
      "input_version"
    )
  )
})

testthat::test_that("record_provenance and attach_provenance carry restricted access and reject bad inputs", {
  inp_r <- whep::whep_carry_access(
    dplyr::mutate(.inputs_fixture(), data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  prov_r <- whep::record_provenance(
    aliases = "trade",
    inputs = inp_r,
    recorded_at = .fixed_time()
  )
  testthat::expect_identical(whep::whep_data_access(prov_r), "restricted")

  attached <- whep::attach_provenance(tibble::tibble(value = 1), prov_r)
  testthat::expect_identical(whep::whep_data_access(attached), "restricted")

  # data.table provenance stored cleanly without .internal.selfref
  prov_dt <- data.table::as.data.table(whep::record_provenance(
    aliases = "trade",
    inputs = .inputs_fixture(),
    recorded_at = .fixed_time()
  ))
  res_dt <- whep::attach_provenance(tibble::tibble(value = 1), prov_dt)
  got <- whep::get_provenance(res_dt)
  testthat::expect_s3_class(got, "tbl_df")
  testthat::expect_null(attr(got, ".internal.selfref", exact = TRUE))

  testthat::expect_error(
    whep::attach_provenance(NULL, prov_r),
    class = "whep_provenance_input_error"
  )
  testthat::expect_error(
    whep::attach_provenance(tibble::tibble(value = 1), "not_a_df"),
    class = "whep_provenance_input_error"
  )
})
