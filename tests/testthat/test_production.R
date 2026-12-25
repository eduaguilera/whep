testthat::test_that(".warn_residues_no_area names rows that resolved to no polity", {
  dt <- tibble::tribble(
    ~year, ~area,         ~polity_code,
    1961L, "Nowhereland", NA_character_,
    1962L, "Nowhereland", NA_character_,
    1961L, "Spain",       "ESP-1800-2025"
  )

  testthat::expect_warning(
    result <- .warn_residues_no_area(dt),
    "crop-residue"
  )
  # Reports rather than drops: whether an unattributable residue row should be
  # removed is a modelling question, so the frame comes back untouched.
  testthat::expect_identical(result, dt)
})

testthat::test_that(".warn_residues_no_area stays quiet when every row resolved", {
  dt <- tibble::tribble(
    ~year, ~area,   ~polity_code,
    1961L, "Spain", "ESP-1800-2025"
  )

  testthat::expect_no_warning(.warn_residues_no_area(dt))
})

# get_primary_production / get_primary_residues --------------------------------

testthat::test_that("get_primary_production(example = TRUE) needs no remote", {
  out <- whep::get_primary_production(example = TRUE)

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_true(nrow(out) > 0)
  testthat::expect_true(
    all(
      c("year", "polity_code", "item_prod_code", "unit", "value") %in%
        names(out)
    )
  )
})

# The `crop_residues` pin, in the mixed-case schema the builder lowercases.
# "Nowhereland" is deliberately a label NEITHER route holds -- no canonical area
# name and no polity alias -- which is how the unresolved-area branch is reached.
# "Tanzania" is the opposite case and the one the pin really carries: no
# canonical area name, but a polity alias, so it exercises the recovery route.
# The crop is a pulse, not a cereal: cereal residue is recomputed from
# production (whep#1448). So are pulses by default (whep#1518), so these tests
# select `non_cereal_residue = "pin"`, the path every crop with no IPCC line
# takes.
residues_pin_fixture <- function() {
  tibble::tribble(
    ~Area,         ~Product_residue, ~Item_cbs,             ~Prod_ygpit_Mg,
    "Spain",       "Residue",        "Straw",               100,
    "Spain",       "Residue",        "Straw",               50,
    "Spain",       "Product",        "Straw",               999,
    "Spain",       "Residue",        "Other crop residues", 0,
    "Tanzania",    "Residue",        "Straw",               11,
    "Nowhereland", "Residue",        "Straw",               7
  ) |>
    dplyr::mutate(
      Year = 2000L,
      Item_prod = "Peas, dry",
      Item_cbs_crop = "Peas",
      Name_biomass = "Pea"
    )
}

# The legacy recovery rate the predecessor pipeline multiplied into the pin's
# residue rows, looked up the way `get_primary_residues()` undoes it (whep#1195).
pin_recovery_rate <- function(cat, region) {
  rates <- whep::whep_coef_table("residue_recovery")
  rates$recovery_rates[
    rates$cat_krausmann == cat & rates$region_krausmann == region
  ]
}

testthat::test_that("get_primary_residues aggregates residues on codes", {
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residues_pin_fixture()
  })

  testthat::expect_warning(
    out <- suppressMessages(whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "pin"
    )),
    "resolved to no area"
  )

  spain <- out |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  # The two Spanish straw rows are summed, the "Product" row (999) is not a
  # residue and the zero-tonne residue row is dropped.
  testthat::expect_equal(nrow(spain), 1)
  testthat::expect_equal(
    spain$value,
    150 / pin_recovery_rate("Pulses", "West Europe")
  )
  testthat::expect_equal(spain$item_cbs_code_crop, 2547)
  testthat::expect_equal(spain$method_residue, "pin")
  testthat::expect_equal(spain$item_cbs_code_residue, 2105)
  testthat::expect_false(any(out$value == 999))
})

testthat::test_that("get_primary_residues ignores NA rows within a group", {
  # whep#167: `prod_ygpit_mg` carries real NAs in the source pin (2,898 of
  # 475,688 rows measured on the current pin). Without `na.rm = TRUE`, one NA
  # sibling turns the whole `(year, area_code, item_cbs_code_crop,
  # item_cbs_code_residue)` sum into NA, and `filter(value > 0)` then silently
  # drops the group -- erasing the real, non-NA rows summed into it, not just
  # the missing one.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    tibble::tribble(
      ~Area,   ~Product_residue, ~Item_cbs, ~Prod_ygpit_Mg,
      "Spain", "Residue",        "Straw",   100,
      "Spain", "Residue",        "Straw",   NA_real_
    ) |>
      dplyr::mutate(
        Year = 2000L,
        Item_prod = "Peas, dry",
        Item_cbs_crop = "Peas",
        Name_biomass = "Pea"
      )
  })

  out <- whep::get_primary_residues(
    source = "pin",
    non_cereal_residue = "pin"
  )

  spain <- out |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  # The valid 100-tonne row must survive; only the NA sibling is ignored.
  testthat::expect_equal(nrow(spain), 1)
  testthat::expect_equal(
    spain$value,
    100 / pin_recovery_rate("Pulses", "West Europe")
  )
})

testthat::test_that("get_primary_residues converts each crop's residue to DM", {
  # whep#1215: the pin's residue tonnes are fresh matter. `value` stays fresh,
  # like every CBS quantity, and `value_dm` converts each pin row with the
  # residue dry-matter content of its own crop.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    tibble::tribble(
      ~Area,   ~Product_residue, ~Item_cbs,             ~Prod_ygpit_Mg,
      ~Item_prod,            ~Item_cbs_crop,          ~Name_biomass,
      "Spain", "Residue",        "Straw",               100,
      "Peas, dry",           "Peas",                  "Pea",
      "Spain", "Residue",        "Straw",               NA_real_,
      "Peas, dry",           "Peas",                  "Pea",
      "Spain", "Residue",        "Other crop residues", 200,
      "Tomatoes",            "Tomatoes and products", "Tomato",
      "Spain", "Residue",        "Other crop residues", 50,
      "Lettuce and chicory", "Tomatoes and products", "Lettuce"
    ) |>
      dplyr::mutate(Year = 2000L)
  })
  kgdm <- function(nm) {
    coefs <- whep::biomass_coefs
    coefs$Residue_kgDM_kgFM[coefs$Name_biomass == nm]
  }
  straw_rate <- pin_recovery_rate("Pulses", "West Europe")
  other_rate <- pin_recovery_rate("Permanent crops", "West Europe")

  out <- whep::get_primary_residues(
    source = "pin",
    non_cereal_residue = "pin"
  )

  straw <- out[out$item_cbs_code_residue == 2105, ]
  testthat::expect_equal(straw$value, 100 / straw_rate)
  testthat::expect_equal(straw$value_dm, 100 / straw_rate * kgdm("Pea"))
  other <- out[out$item_cbs_code_residue == 2106, ]
  testthat::expect_equal(other$value, 250 / other_rate)
  testthat::expect_equal(
    other$value_dm,
    (200 * kgdm("Tomato") + 50 * kgdm("Lettuce")) / other_rate
  )
  # Fresh tomato haulm is mostly water: nowhere near 0.9 kg DM per kg.
  testthat::expect_lt(other$value_dm / other$value, 0.25)
})

testthat::test_that("get_primary_residues keeps a missing DM content visible", {
  local_mocked_bindings(whep_read_file = function(name, ...) {
    tibble::tribble(
      ~Area,   ~Product_residue, ~Item_cbs, ~Prod_ygpit_Mg, ~Name_biomass,
      "Spain", "Residue",        "Straw",   100,            "Pea",
      "Spain", "Residue",        "Straw",   40,             "Mushrooms"
    ) |>
      dplyr::mutate(
        Year = 2000L,
        Item_prod = "Peas, dry",
        Item_cbs_crop = "Peas"
      )
  })

  testthat::expect_warning(
    out <- whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "pin"
    ),
    "no residue dry-matter content"
  )
  # The fresh mass is kept whole; the dry matter is NA, not a silent partial
  # sum that would read as a real, smaller number.
  testthat::expect_equal(
    out$value,
    140 / pin_recovery_rate("Pulses", "West Europe")
  )
  testthat::expect_true(is.na(out$value_dm))
})

testthat::test_that("get_primary_residues aborts without name_biomass", {
  local_mocked_bindings(whep_read_file = function(name, ...) {
    dplyr::select(residues_pin_fixture(), -"Name_biomass")
  })
  testthat::expect_error(
    suppressMessages(suppressWarnings(whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "pin"
    ))),
    "name_biomass"
  )
})

testthat::test_that("get_primary_residues keeps unresolved areas visible", {
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residues_pin_fixture()
  })

  out <- suppressMessages(suppressWarnings(whep::get_primary_residues(
    source = "pin",
    non_cereal_residue = "pin"
  )))

  # The row whose area label did not resolve is reported, not dropped, so the
  # gap stays visible downstream instead of silently shrinking the totals.
  # It reaches no region either, so the pin's recovery cannot be undone for it
  # and it keeps the pin's own figure.
  unresolved <- out |> dplyr::filter(is.na(.data$polity_code))
  testthat::expect_equal(unresolved$value, 7)
  testthat::expect_true(is.na(unresolved$reporting_polity_code))
  testthat::expect_equal(
    sum(out$value),
    150 /
      pin_recovery_rate("Pulses", "West Europe") +
      11 / pin_recovery_rate("Pulses", "Sub-saharan Africa") +
      7
  )
})

testthat::test_that("get_primary_residues resolves a short-form area label", {
  # whep#1175, whep#684. The pin spells 14 of its 185 labels short, "Tanzania"
  # where the crosswalk holds "United Republic of Tanzania", and `add_area_code`
  # matches the canonical name exactly, so those 44,985 rows carried no area code
  # at all: 16.65 Gt, 5.08 percent of the pin's residue dry matter. Downstream
  # that is not a gap but a wrong answer, because the row reaches no polity and
  # no region label, its recovery rate is read as zero, and the whole residue is
  # booked to soil.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    residues_pin_fixture()
  })

  out <- suppressMessages(suppressWarnings(whep::get_primary_residues(
    source = "pin",
    non_cereal_residue = "pin"
  )))

  tanzania <- out |> dplyr::filter(.data$polity_code == "TZA-1964-2025")
  testthat::expect_equal(nrow(tanzania), 1)
  testthat::expect_equal(
    tanzania$value,
    11 / pin_recovery_rate("Pulses", "Sub-saharan Africa")
  )
  testthat::expect_equal(tanzania$reporting_polity_code, "TZA-1964-2025")
})

testthat::test_that(".residue_polity_from_label resolves each label in its own year", {
  # whep#1613: "Tanzania" in the frozen FAOSTAT-derived pin carries FAOSTAT
  # area 215 (Tanganyika + Zanzibar, verified 50/50 crops to 0.0 t in
  # 1961-1963), so it resolves via FAOSTAT canonical mapping to F215-1961-1964
  # in 1961-1963 and TZA-1964-2025 from 1964 on; 1960 (outside FAOSTAT) and an
  # unknown label stay NA.
  dt <- tibble::tribble(
    ~year, ~area,         ~polity_code,
    1960L, "Tanzania",    NA_character_,
    1961L, "Tanzania",    NA_character_,
    1963L, "Tanzania",    NA_character_,
    1964L, "Tanzania",    NA_character_,
    2000L, "Tanzania",    NA_character_,
    1961L, "Tanganyika",  NA_character_,
    2000L, "Nowhereland", NA_character_,
    2000L, "Spain",       "ESP-1800-2025"
  )

  out <- suppressMessages(.residue_polity_from_label(dt))

  testthat::expect_equal(
    out$polity_code,
    c(
      NA_character_,
      "F215-1961-1964",
      "F215-1961-1964",
      "TZA-1964-2025",
      "TZA-1964-2025",
      "TZA-1961-1964",
      NA_character_,
      "ESP-1800-2025"
    )
  )
  # Source `area` strings stay untouched as provenance.
  testthat::expect_identical(out$area, dt$area)
  testthat::expect_identical(names(out), names(dt))
})

testthat::test_that(".residue_polity_from_label leaves a resolved table alone", {
  dt <- tibble::tribble(
    ~year, ~area,   ~polity_code,
    2000L, "Spain", "ESP-1800-2025"
  )

  testthat::expect_identical(.residue_polity_from_label(dt), dt)
})

testthat::test_that("get_primary_residues undoes the recovery the pin carries", {
  # whep#1195. The pin's residue rows are not the residue a crop produces but
  # the share of it the predecessor pipeline RECOVERED: `afsetools::
  # residue_use()` multiplied each one by the legacy recovery rate of its
  # region and Krausmann category before the pin was written. Every consumer
  # reads `value` as the whole residue -- `calculate_residue_destinies()`
  # multiplies it by a recovery rate, the soil-N2O path takes the unremoved
  # share -- so the rate was applied twice. Reproduced on the real pin: the
  # pin divided by this rate equals the predecessor's gross residue on all
  # 427,584 comparable rows at 1e-6.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    tibble::tribble(
      ~Area,      ~Item_prod, ~Item_cbs,             ~Prod_ygpit_Mg,
      ~Item_cbs_crop,          ~Name_biomass,
      "Spain",    "Peas, dry", "Straw",              70,
      "Peas",                  "Pea",
      "Tanzania", "Peas, dry", "Straw",              9,
      "Peas",                  "Pea",
      # West European roots and tubers carry a legacy rate of 0, so the pin
      # holds 0 for them and their whole residue is beyond recovery here.
      "Spain",    "Potatoes", "Other crop residues", 0,
      "Potatoes and products", "Potato"
    ) |>
      dplyr::mutate(Year = 2000L, Product_residue = "Residue")
  })

  out <- suppressMessages(whep::get_primary_residues(
    source = "pin",
    non_cereal_residue = "pin"
  ))

  spain <- out[out$polity_code == "ESP-1800-2025", ]
  tanzania <- out[out$polity_code == "TZA-1964-2025", ]
  spain_rate <- pin_recovery_rate("Pulses", "West Europe")
  tanzania_rate <- pin_recovery_rate("Pulses", "Sub-saharan Africa")
  testthat::expect_equal(spain$value, 70 / spain_rate)
  testthat::expect_equal(tanzania$value, 9 / tanzania_rate)
  # The invariant: re-applying the rate gives back exactly what was pinned.
  testthat::expect_equal(spain$value * spain_rate, 70)
  testthat::expect_equal(tanzania$value * tanzania_rate, 9)
  testthat::expect_false(any(out$item_cbs_code_residue == 2106))
})

testthat::test_that("get_primary_residues refuses a pin row it cannot undo", {
  pin <- function(item_prod, value) {
    tibble::tibble(
      Area = "Spain",
      Product_residue = "Residue",
      Item_cbs = "Straw",
      Prod_ygpit_Mg = value,
      Item_prod = item_prod,
      Item_cbs_crop = "Wheat and products",
      Name_biomass = "Wheat",
      Year = 2000L
    )
  }
  # A crop with no recovery category: the rate the pin carries is unknown, so
  # passing the row through would book recovered residue as gross.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    pin("Unobtainium", 10)
  })
  testthat::expect_error(
    whep::get_primary_residues(source = "pin", non_cereal_residue = "pin"),
    class = "whep_residue_pin_recovery"
  )
  # A positive residue where the predecessor's rate is 0: the pin cannot have
  # been written by the rule this reader inverts.
  local_mocked_bindings(whep_read_file = function(name, ...) {
    pin("Potatoes", 10)
  })
  testthat::expect_error(
    whep::get_primary_residues(source = "pin", non_cereal_residue = "pin"),
    class = "whep_residue_pin_recovery"
  )
  local_mocked_bindings(whep_read_file = function(name, ...) {
    dplyr::select(pin("Wheat", 10), -"Item_prod")
  })
  testthat::expect_error(
    whep::get_primary_residues(source = "pin", non_cereal_residue = "pin"),
    class = "whep_residue_pin_recovery"
  )
})

testthat::test_that("get_primary_residues(example = TRUE) needs no remote", {
  out <- whep::get_primary_residues(example = TRUE)

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_true(
    all(
      c(
        "year",
        "polity_code",
        "item_cbs_code_crop",
        "item_cbs_code_residue",
        "value",
        "value_dm",
        "residue_kgdm_kgfm",
        "method_residue"
      ) %in%
        names(out)
    )
  )
  testthat::expect_equal(out$value_dm, out$value * out$residue_kgdm_kgfm)
})

# Default live production source (Policy 5, whep#1676) -------------------------

.live_prod_fixture <- function(geo = c("area_code", "polity_code")) {
  geo <- rlang::arg_match(geo)
  rows <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value,
    2010L, 203L,       "ESP-1800-2025", 15L,             2511L,          "tonnes", 1000,
    2010L, 203L,       "ESP-1800-2025", 15L,             2511L,          "ha",     400,
    2010L, 203L,       "ESP-1800-2025", 27L,             2807L,          "tonnes", 67,
    2010L, 203L,       "ESP-1800-2025", 27L,             2807L,          "ha",     20,
    2010L, 203L,       "ESP-1800-2025", 236L,            2555L,          "tonnes", 500,
    2010L, 203L,       "ESP-1800-2025", 236L,            2555L,          "ha",     200,
    2010L, 203L,       "ESP-1800-2025", 270L,            2558L,          "tonnes", 300,
    2010L, 203L,       "ESP-1800-2025", 270L,            2558L,          "ha",     100,
    2010L, 131L,       "MYS-1965-2025", 254L,            254L,           "tonnes", 83090935,
    2010L, 131L,       "MYS-1965-2025", 254L,            254L,           "ha",     4850000,
    2010L, 21L,        "BRA-1909-2025", 156L,            2536L,          "tonnes", 10000,
    2010L, 21L,        "BRA-1909-2025", 156L,            2536L,          "ha",     120,
    # Processed co-product with zero area must not double-count oil palm residue
    2010L, 131L,       "MYS-1965-2025", 256L,            2562L,          "tonnes", 1000000,
    # Grassland row must be excluded
    2010L, 203L,       "ESP-1800-2025", 3001L,           3000L,          "ha",     5000
  ) |>
    dplyr::mutate(live_anim_code = NA_integer_)
  if (identical(geo, "area_code")) {
    return(dplyr::select(rows, -"polity_code"))
  }
  dplyr::select(rows, -"area_code")
}

testthat::test_that("get_primary_residues defaults to live production with zero name joins", {
  prod_area <- .live_prod_fixture("area_code")
  prod_pol <- .live_prod_fixture("polity_code")

  testthat::local_mocked_bindings(
    add_area_code = function(...) {
      cli::cli_abort("name-keyed add_area_code() must not run on live path")
    },
    whep_read_file = function(...) {
      cli::cli_abort("frozen pin must not be read on default production path")
    }
  )

  out_area <- whep::get_primary_residues(production = prod_area)
  out_pol <- whep::get_primary_residues(production = prod_pol)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_area))
  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "item_cbs_code_crop",
      "item_cbs_code_residue",
      "value",
      "value_dm",
      "residue_kgdm_kgfm",
      "method_residue"
    ) %in%
      names(out_area)
  ))
  # Dry-matter identity holds on every row for both schemas
  testthat::expect_equal(
    out_area$value_dm,
    out_area$value * out_area$residue_kgdm_kgfm
  )
  testthat::expect_equal(
    out_pol$value_dm,
    out_pol$value * out_pol$residue_kgdm_kgfm
  )
  # Native polity_code run matches Boundary-1 area_code run identically
  a_ord <- dplyr::arrange(
    out_area,
    .data$polity_code,
    .data$item_cbs_code_crop
  )
  p_ord <- dplyr::arrange(
    out_pol,
    .data$polity_code,
    .data$item_cbs_code_crop
  )
  testthat::expect_equal(p_ord, a_ord)
  # Zero-area co-product (2562 Palm kernels) and grassland (3000) excluded
  testthat::expect_false(any(out_area$item_cbs_code_crop %in% c(2562L, 3000L)))
  # CBS destiny split conserves production == feed + other_uses
  cbs_el <- whep:::.residue_cbs_elements(out_area) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    )
  testthat::expect_equal(
    cbs_el$production,
    cbs_el$feed + cbs_el$other_uses
  )
  cbs_el_pol <- whep:::.residue_cbs_elements(out_pol) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    )
  testthat::expect_equal(
    cbs_el_pol$production,
    cbs_el_pol$feed + cbs_el_pol$other_uses
  )
})

testthat::test_that("get_primary_residues rejects invalid source and conflicting args", {
  testthat::expect_error(
    whep::get_primary_residues(source = "legacy"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::get_primary_residues(
      source = "pin",
      production = .live_prod_fixture("area_code")
    ),
    class = "whep_residue_unused_production"
  )
  testthat::expect_error(
    whep::get_primary_residues(
      source = "production",
      non_cereal_residue = "pin"
    ),
    class = "whep_residue_source_conflict"
  )
  testthat::expect_error(
    whep::get_primary_residues(
      source = "production",
      oil_palm_residue = "pin"
    ),
    class = "whep_residue_source_conflict"
  )
  testthat::expect_error(
    whep::get_primary_residues(
      source = "production",
      sugar_cane_residue = "pin"
    ),
    class = "whep_residue_source_conflict"
  )
})

testthat::test_that("pin recovery and no-area warning run natively on polity_code", {
  pol_dt <- tibble::tribble(
    ~year, ~area,         ~polity_code,    ~item_prod,  ~prod_ygpit_mg,
    2000L, "Spain",       "ESP-1800-2025", "Peas, dry", 70,
    2000L, "Tanzania",    "TZA-1964-2025", "Peas, dry", 9,
    2000L, "Russia",      "RUS-1991-2014", "Peas, dry", 90,
    2000L, "Nowhereland", NA_character_,   "Peas, dry", 7
  )

  testthat::expect_warning(
    warned <- whep:::.warn_residues_no_area(pol_dt),
    "resolved to no area"
  )
  testthat::expect_identical(warned, pol_dt)
  testthat::expect_no_warning(
    whep:::.warn_residues_no_area(pol_dt[!is.na(pol_dt$polity_code), ])
  )

  out_pol <- whep:::.residue_gross_from_recovered(pol_dt)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_equal(
    out_pol$prod_ygpit_mg,
    c(
      70 / pin_recovery_rate("Pulses", "West Europe"),
      9 / pin_recovery_rate("Pulses", "Sub-saharan Africa"),
      90 / pin_recovery_rate("Pulses", "South and Central Asia"),
      7
    )
  )

  bad_crop <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_prod = "Unobtainium",
    prod_ygpit_mg = 10
  )
  testthat::expect_error(
    whep:::.residue_gross_from_recovered(bad_crop),
    class = "whep_residue_pin_recovery"
  )
  zero_rate <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    item_prod = "Potatoes",
    prod_ygpit_mg = 10
  )
  testthat::expect_error(
    whep:::.residue_gross_from_recovered(zero_rate),
    class = "whep_residue_pin_recovery"
  )
})

testthat::test_that("Tanzania 1961-1964 pin resolves to F215-1961-1964 then TZA-1964-2025 (#1613)", {
  pin_fixture <- tibble::tribble(
    ~Year, ~Area,      ~Item_prod,       ~Item_cbs,             ~Item_cbs_crop,     ~Name_biomass, ~Product_residue, ~Prod_ygpit_Mg, ~Area_ygpit_ha,
    1961L, "Tanzania", "Sugar cane",     "Sugar cane",          "Sugar cane",       "Sugarcane",   "Product",        387370,         15000,
    1961L, "Tanzania", "Sugar cane",     "Other crop residues", "Sugar cane",       "Sugarcane",   "Residue",        156885,         NA_real_,
    1961L, "Tanzania", "Oil palm fruit", "Oil, palm fruit",     "Oil, palm fruit",  "Oil palm",    "Product",        9000,           1100,
    1961L, "Tanzania", "Oil palm fruit", "Firewood",            "Oil, palm fruit",  "Oil palm",    "Residue",        36258,          NA_real_,
    1961L, "Tanzania", "Peas, dry",      "Straw",               "Peas",             "Pea",         "Residue",        90,             NA_real_,
    1963L, "Tanzania", "Sugar cane",     "Sugar cane",          "Sugar cane",       "Sugarcane",   "Product",        631092,         20200,
    1963L, "Tanzania", "Sugar cane",     "Other crop residues", "Sugar cane",       "Sugarcane",   "Residue",        255592,         NA_real_,
    1964L, "Tanzania", "Sugar cane",     "Sugar cane",          "Sugar cane",       "Sugarcane",   "Product",        770322,         25780,
    1964L, "Tanzania", "Sugar cane",     "Other crop residues", "Sugar cane",       "Sugarcane",   "Residue",        311980,         NA_real_
  )
  local_mocked_bindings(whep_read_file = function(name, ...) pin_fixture)

  testthat::expect_no_warning(
    out <- suppressMessages(whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "pin"
    ))
  )

  testthat::expect_false(anyNA(out$polity_code))
  testthat::expect_false(anyNA(out$reporting_polity_code))
  testthat::expect_false(anyNA(out$area_code))
  testthat::expect_true(all(out$area_code == 215L))

  pre_union <- dplyr::filter(out, .data$year %in% c(1961L, 1963L))
  post_union <- dplyr::filter(out, .data$year == 1964L)
  testthat::expect_true(all(pre_union$polity_code == "F215-1961-1964"))
  testthat::expect_true(
    all(pre_union$reporting_polity_code == "F215-1961-1964")
  )
  testthat::expect_true(all(post_union$polity_code == "TZA-1964-2025"))
  testthat::expect_true(
    all(post_union$reporting_polity_code == "TZA-1964-2025")
  )

  cane_61 <- dplyr::filter(
    out,
    .data$year == 1961L,
    .data$item_cbs_code_crop == 2536L
  )
  testthat::expect_equal(cane_61$value_dm, 387370 * 0.14)
  testthat::expect_equal(cane_61$method_residue, "hassuani_2005_provisional")

  palm_61 <- dplyr::filter(
    out,
    .data$year == 1961L,
    .data$item_cbs_code_crop == 254L
  )
  testthat::expect_equal(palm_61$method_residue, "malaysia_nbs_per_product")
  testthat::expect_gt(palm_61$value_dm, 0)

  # CBS destiny split conserves production == feed + other_uses on F215.
  cbs_el <- whep:::.residue_cbs_elements(pre_union) |>
    tidyr::pivot_wider(
      names_from = "element",
      values_from = "value",
      values_fill = 0
    )
  testthat::expect_true(all(cbs_el$polity_code == "F215-1961-1964"))
  testthat::expect_equal(cbs_el$production, cbs_el$feed + cbs_el$other_uses)
})

testthat::test_that("pin alias resolution refuses duplicate Tanzania labels in the same year (#1613)", {
  both_labels <- tibble::tribble(
    ~year, ~area,                         ~item_prod,  ~prod_ygpit_mg,
    1961L, "United Republic of Tanzania", "Peas, dry", 50,
    1961L, "Tanzania",                    "Peas, dry", 50
  )

  testthat::expect_error(
    whep:::.resolve_pin_polity(both_labels),
    class = "whep_residue_pin_duplicate_polity"
  )

  # Distinct years or repeated rows of the same label do not collide.
  distinct_years <- tibble::tribble(
    ~year, ~area,                         ~item_prod,  ~prod_ygpit_mg,
    1961L, "Tanzania",                    "Peas, dry", 50,
    1961L, "Tanzania",                    "Maize",     80,
    1964L, "United Republic of Tanzania", "Peas, dry", 60
  )
  resolved <- suppressMessages(whep:::.resolve_pin_polity(distinct_years))
  testthat::expect_equal(
    resolved$polity_code,
    c("F215-1961-1964", "F215-1961-1964", "TZA-1964-2025")
  )
})

testthat::test_that("Tanzania pin handles out-of-window year and missing anchor product (#1613)", {
  pre_fao <- tibble::tribble(
    ~Year, ~Area,      ~Item_prod,  ~Item_cbs, ~Item_cbs_crop, ~Name_biomass, ~Product_residue, ~Prod_ygpit_Mg,
    1960L, "Tanzania", "Peas, dry", "Straw",   "Peas",         "Pea",         "Residue",        10
  )
  local_mocked_bindings(whep_read_file = function(name, ...) pre_fao)

  testthat::expect_warning(
    out <- suppressMessages(whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "pin"
    )),
    "resolved to no area"
  )
  testthat::expect_true(is.na(out$polity_code))
  testthat::expect_true(is.na(out$reporting_polity_code))
  testthat::expect_true(is.na(out$area_code))

  orphan_cane <- tibble::tribble(
    ~Year, ~Area,      ~Item_prod,   ~Item_cbs,             ~Item_cbs_crop, ~Name_biomass, ~Product_residue, ~Prod_ygpit_Mg,
    1961L, "Tanzania", "Sugar cane", "Other crop residues", "Sugar cane",   "Sugarcane",   "Residue",        156885
  )
  local_mocked_bindings(whep_read_file = function(name, ...) orphan_cane)

  testthat::expect_error(
    suppressMessages(whep::get_primary_residues(
      source = "pin",
      non_cereal_residue = "pin"
    )),
    class = "whep_residue_anchor_no_product"
  )
})

testthat::test_that(".add_residue_dm_content preserves many-to-one error class, caller DT immutability, and access", {
  dt <- data.table::data.table(
    name_biomass = c("Wheat", "Maize"),
    value = c(100, 200)
  )
  attr(dt, "whep_access") <- "restricted"
  orig <- data.table::copy(dt)

  bio_ok <- tibble::tibble(
    Name_biomass = c("Wheat", "Maize"),
    Residue_kgDM_kgFM = c(0.86, 0.85)
  )
  out <- whep:::.add_residue_dm_content(dt, biomass_coefs = bio_ok)
  testthat::expect_identical(dt, orig)
  testthat::expect_true(data.table::is.data.table(dt))
  testthat::expect_equal(out$residue_kgdm_kgfm, c(0.86, 0.85))
  testthat::expect_identical(attr(out, "whep_access"), "restricted")

  bio_dup <- tibble::tibble(
    Name_biomass = c("Wheat", "Wheat"),
    Residue_kgDM_kgFM = c(0.86, 0.87)
  )
  testthat::expect_error(
    whep:::.add_residue_dm_content(dt, biomass_coefs = bio_dup),
    class = "dplyr_error_join_relationship_many_to_one"
  )
  testthat::expect_error(
    whep:::.add_residue_dm_content(dt, biomass_coefs = bio_dup),
    class = "whep_error_residue_dm_duplicate"
  )
})

testthat::test_that("pin residue helpers preserve caller data.table immutability and restricted access", {
  dt_pol <- data.table::data.table(
    area = c("Spain", "Spain"),
    year = c(2010L, 2011L),
    item_prod = c("Peas, dry", "Peas, dry"),
    item_cbs = c("Straw", "Straw"),
    value = c(10, 20)
  )
  attr(dt_pol, "whep_access") <- "restricted"
  orig_pol <- data.table::copy(dt_pol)

  res_pol <- suppressMessages(whep:::.resolve_pin_polity(dt_pol))
  testthat::expect_identical(dt_pol, orig_pol)
  testthat::expect_true(data.table::is.data.table(dt_pol))
  testthat::expect_identical(attr(res_pol, "whep_access"), "restricted")

  res_cbs <- whep:::.pin_add_cbs_code_fast(
    res_pol,
    name_column = "item_cbs",
    code_column = "item_cbs_code"
  )
  testthat::expect_identical(attr(res_cbs, "whep_access"), "restricted")

  res_leg <- whep:::.pin_attach_legacy_code(res_pol)
  testthat::expect_identical(attr(res_leg, "whep_access"), "restricted")

  res_gross <- whep:::.residue_gross_from_recovered(res_pol)
  testthat::expect_identical(attr(res_gross, "whep_access"), "restricted")
})
