# whep#740 and whep-polities#200: `polity_area_crosswalk` carries ONLY the
# upstream FAOSTAT-to-polity map (`upstream_map`) plus synthetic regional/ROW
# buckets (`prefix_fallback`). Zero real countries resolve through a WHEP
# prefix guess, whether anchored or unfloored.
#
# Everything here runs on package data alone -- no pin, no network, no
# `WHEP_*` path.

test_that("provenance is read off the row the resolver picked", {
  keys <- tibble::tibble(
    area_code = c(238L, 212L, 231L),
    year = c(1900L, 1975L, 2000L)
  )

  provenance <- whep::polity_mapping_provenance(keys)
  resolved <- whep::add_polity_code(keys)

  expect_equal(
    dplyr::arrange(provenance, area_code)$polity_code,
    dplyr::arrange(resolved, area_code)$polity_code
  )
})

test_that("a caller's rows are counted, not its distinct area-years", {
  keys <- tibble::tibble(
    area_code = c(238L, 238L, 238L, 212L),
    year = c(1900L, 1900L, 2000L, 2000L),
    value = 1
  )

  provenance <- whep::polity_mapping_provenance(keys)

  expect_equal(sum(provenance$n_rows), nrow(keys))
  expect_equal(
    provenance |>
      dplyr::filter(area_code == 238L, year == 1900L) |>
      dplyr::pull(n_rows),
    2L
  )
})

test_that("a missing area-code column aborts instead of resolving nothing", {
  expect_error(
    whep::polity_mapping_provenance(tibble::tibble(country = 238L)),
    "area_code"
  )
})

test_that("without a year column the current mapping is reported", {
  provenance <- whep::polity_mapping_provenance(
    tibble::tibble(area_code = c(212L, 238L))
  )

  expect_true(all(is.na(provenance$year)))
  expect_equal(
    provenance |> dplyr::filter(area_code == 238L) |> dplyr::pull(polity_code),
    "ETH-1993-2025"
  )
})

test_that("every mapping_source the crosswalk ships is classified", {
  sources <- unique(whep::polity_area_crosswalk$mapping_source)

  expect_false(any(is.na(whep:::.mapping_authority(sources))))
  expect_setequal(
    whep:::.mapping_source_authority()$mapping_source,
    sources[!is.na(sources)]
  )
})

test_that("an unclassified mapping_source aborts rather than being bucketed", {
  # The whole point of the column is to say who decided the territory, so a new
  # class of manufactured row must not arrive already looking legitimate.
  expect_error(
    whep:::.mapping_authority(c("upstream_map", "prefix_by_continent")),
    "prefix_by_continent"
  )
})

test_that("no authority beyond the three documented ones is reported", {
  provenance <- whep::polity_mapping_provenance()

  expect_setequal(
    unique(provenance$authority),
    c("upstream", "whep_prefix", "unresolved")
  )

  expect_equal(
    sort(unique(provenance$area_code[provenance$authority == "unresolved"])),
    c(
      15L,
      24L,
      30L,
      31L,
      34L,
      92L,
      111L,
      139L,
      151L,
      152L,
      232L,
      242L,
      252L,
      254L,
      351L
    )
  )
})

# The guard whep#740 asks for. It does not forbid a manufactured row; it pins
# WHICH reporting areas' identity one decides, so a change that puts a WHEP
# guess under a territory upstream does answer for has to say so here.
test_that("only the recorded areas resolve through a WHEP prefix guess", {
  provenance <- whep::polity_mapping_provenance()

  guessed <- provenance |>
    dplyr::filter(authority == "whep_prefix") |>
    dplyr::pull(area_code) |>
    unique() |>
    sort()

  # Only the seven synthetic regional/ROW buckets (`901-906`, `999`) resolve
  # through `whep_prefix`; zero real reporting countries do.
  expect_equal(
    guessed,
    c(901L, 902L, 903L, 904L, 905L, 906L, 999L)
  )

  # `prefix_outside_map` is retired outright (whep-polities#200, whep#740).
  expect_equal(
    sum(whep::polity_area_crosswalk$mapping_source == "prefix_outside_map"),
    0L
  )
})

test_that("removing the back-cast floor introduces zero prefix-inferred polities", {
  # With `prefix_outside_map` retired, switching off `backcast_anchor` never
  # activates any manufactured pre-1961 polity on FAOSTAT `area_code`: only
  # the seven synthetic buckets (`901-906`, `999`) use `whep_prefix`.
  by_year <- whep::polity_mapping_provenance(backcast_anchor = -Inf)

  expect_equal(
    sum(by_year$mapping_source == "prefix_outside_map", na.rm = TRUE),
    0L
  )
  expect_equal(
    sort(unique(by_year$area_code[by_year$authority == "whep_prefix"])),
    c(901L, 902L, 903L, 904L, 905L, 906L, 999L)
  )
})
