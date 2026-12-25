.tm_polities_attrs <- function() {
  raw <- unclass(whep::polities)
  geom_col <- attr(whep::polities, "sf_column")
  tibble::as_tibble(raw[setdiff(names(raw), geom_col)])
}

testthat::test_that("items_cbs and items_prod satisfy schema and uniqueness contracts", {
  cbs <- whep::items_cbs
  prod <- whep::items_prod

  testthat::expect_s3_class(cbs, "tbl_df")
  testthat::expect_gt(nrow(cbs), 0L)
  testthat::expect_named(cbs, c("item_cbs_code", "item_cbs_name", "item_type"))
  testthat::expect_false(anyNA(cbs))
  testthat::expect_true(is.numeric(cbs$item_cbs_code))
  testthat::expect_true(all(cbs$item_cbs_code > 0))
  testthat::expect_identical(anyDuplicated(cbs$item_cbs_code), 0L)
  testthat::expect_identical(anyDuplicated(cbs$item_cbs_name), 0L)
  testthat::expect_true(all(nzchar(trimws(cbs$item_cbs_name))))
  testthat::expect_true(all(
    cbs$item_type %in%
      c(
        "livestock",
        "livestock_draft",
        "livestock_meat",
        "other",
        "slaughter_product"
      )
  ))

  testthat::expect_s3_class(prod, "tbl_df")
  testthat::expect_gt(nrow(prod), 0L)
  testthat::expect_named(
    prod,
    c("item_prod_code", "item_prod_name", "item_type")
  )
  testthat::expect_false(anyNA(prod))
  testthat::expect_true(is.numeric(prod$item_prod_code))
  testthat::expect_true(all(prod$item_prod_code > 0))
  testthat::expect_identical(anyDuplicated(prod$item_prod_code), 0L)
  testthat::expect_identical(anyDuplicated(prod$item_prod_name), 0L)
  testthat::expect_true(all(nzchar(trimws(prod$item_prod_name))))
  testthat::expect_true(all(prod$item_type %in% c("crop_product", "other")))
})

testthat::test_that("item lookup helpers round-trip items_cbs and items_prod", {
  cbs_sample <- whep::items_cbs[seq_len(5L), ]
  cbs_roundtrip <- cbs_sample |>
    dplyr::select("item_cbs_code") |>
    whep::add_item_cbs_name() |>
    dplyr::select("item_cbs_name") |>
    whep::add_item_cbs_code()
  testthat::expect_equal(cbs_roundtrip$item_cbs_code, cbs_sample$item_cbs_code)
  testthat::expect_identical(
    cbs_roundtrip$item_cbs_name,
    cbs_sample$item_cbs_name
  )

  prod_sample <- whep::items_prod[seq_len(5L), ]
  prod_roundtrip <- prod_sample |>
    dplyr::select("item_prod_code") |>
    whep::add_item_prod_name() |>
    dplyr::select("item_prod_name") |>
    whep::add_item_prod_code()
  testthat::expect_equal(
    prod_roundtrip$item_prod_code,
    prod_sample$item_prod_code
  )
  testthat::expect_identical(
    prod_roundtrip$item_prod_name,
    prod_sample$item_prod_name
  )
})

testthat::test_that("polities satisfies live-row, interval, and geodesic area contracts", {
  pol <- .tm_polities_attrs()

  required <- c(
    "polity_code",
    "polity_name",
    "start_year",
    "end_year",
    "polity_type",
    "iso3_code",
    "iso3c",
    "wiki_status",
    "polygon_status",
    "polygon_area_km2",
    "computed_polygon_area_km2",
    "polygon_area_source",
    "stated_area_km2",
    "has_geometry"
  )
  testthat::expect_true(all(required %in% names(pol)))
  testthat::expect_gt(nrow(pol), 0L)
  testthat::expect_false(anyNA(pol$polity_code))
  testthat::expect_true(all(nzchar(trimws(pol$polity_code))))
  testthat::expect_identical(anyDuplicated(pol$polity_code), 0L)
  testthat::expect_false(anyNA(pol$start_year))
  testthat::expect_false(anyNA(pol$end_year))
  testthat::expect_true(all(pol$start_year < pol$end_year))
  testthat::expect_identical(pol$iso3c, pol$iso3_code)
  testthat::expect_false(any(pol$wiki_status %in% c("retired", "superseded")))
  testthat::expect_true(all(
    pol$polygon_status %in%
      c(
        "assigned",
        "proxy",
        "estimate",
        "polygon_vintage_drift",
        "unassigned"
      )
  ))

  testthat::expect_type(pol$has_geometry, "logical")
  testthat::expect_false(anyNA(pol$has_geometry))
  has_geom <- pol$has_geometry
  testthat::expect_true(any(has_geom))
  testthat::expect_true(all(
    pol$polygon_area_source[has_geom] == "geodesic_wgs84"
  ))
  testthat::expect_true(all(is.na(pol$polygon_area_source[!has_geom])))
  testthat::expect_false(anyNA(pol$polygon_area_km2[has_geom]))
  testthat::expect_false(anyNA(pol$computed_polygon_area_km2[has_geom]))
  testthat::expect_true(all(pol$computed_polygon_area_km2[has_geom] > 0))
  testthat::expect_equal(
    as.numeric(pol$polygon_area_km2[has_geom]),
    pol$computed_polygon_area_km2[has_geom],
    tolerance = 0.01
  )
  testthat::expect_true(all(is.na(pol$polygon_area_km2[!has_geom])))
  testthat::expect_true(all(is.na(pol$computed_polygon_area_km2[!has_geom])))
})

testthat::test_that("polities sf geometries agree with has_geometry flag", {
  testthat::skip_if_not_installed("sf")

  testthat::expect_s3_class(whep::polities, "sf")
  testthat::expect_identical(
    !sf::st_is_empty(whep::polities),
    whep::polities$has_geometry
  )
})

testthat::test_that("polity_area_crosswalk preserves unfolded codes and referential integrity", {
  cw <- whep::polity_area_crosswalk
  pol <- .tm_polities_attrs()

  required <- c(
    "area_code",
    "area_name",
    "area_iso3c",
    "legacy_polity_prefix",
    "legacy_polity_name",
    "polity_area_code",
    "polity_code",
    "polity_name",
    "polity_start_year",
    "polity_end_year",
    "mapping_source",
    "map_year_start",
    "map_year_end",
    "map_match_route",
    "mapping_status",
    "mapping_note"
  )
  testthat::expect_s3_class(cw, "tbl_df")
  testthat::expect_true(all(required %in% names(cw)))
  testthat::expect_false(anyNA(cw$mapping_source))
  testthat::expect_true(all(
    cw$mapping_source %in% c("upstream_map", "prefix_fallback")
  ))
  testthat::expect_false(anyNA(cw$mapping_status))
  testthat::expect_true(all(
    cw$mapping_status %in%
      c("matched", "manual", "unmapped", "not_a_reporting_area")
  ))

  # Policy 2: every reporting area remains unfolded (polity_area_code == area_code).
  has_area <- !is.na(cw$area_code)
  testthat::expect_identical(
    cw$polity_area_code[has_area],
    cw$area_code[has_area]
  )
  testthat::expect_true(all(is.na(cw$polity_area_code[!has_area])))
  testthat::expect_true(all(
    cw$mapping_status[!has_area] == "not_a_reporting_area"
  ))
  testthat::expect_true(all(
    cw$mapping_status[has_area] != "not_a_reporting_area"
  ))

  # Legacy stems are never periodized polity codes.
  stems <- stats::na.omit(cw$legacy_polity_prefix)
  testthat::expect_false(any(stems %in% pol$polity_code))

  # Matched rows point at live polities with consistent validity intervals.
  matched <- cw[!is.na(cw$polity_code), ]
  testthat::expect_true(all(matched$polity_code %in% pol$polity_code))
  joined <- dplyr::left_join(
    matched[, c("polity_code", "polity_start_year", "polity_end_year")],
    pol[, c("polity_code", "start_year", "end_year")],
    by = "polity_code"
  )
  testthat::expect_identical(joined$polity_start_year, joined$start_year)
  testthat::expect_identical(joined$polity_end_year, joined$end_year)

  # Upstream-mapped spans are complete, ordered, and non-overlapping per area.
  up <- cw[cw$mapping_source == "upstream_map", ]
  fb <- cw[cw$mapping_source == "prefix_fallback", ]
  testthat::expect_false(anyNA(up[, c(
    "map_year_start",
    "map_year_end",
    "map_match_route"
  )]))
  testthat::expect_true(all(up$map_year_start <= up$map_year_end))
  testthat::expect_true(all(
    up$map_match_route %in%
      c(
        "iso-equal",
        "registry",
        "manual-route",
        "manual-replace",
        "manual-territory"
      )
  ))
  testthat::expect_true(all(is.na(fb$map_year_start)))
  testthat::expect_true(all(is.na(fb$map_year_end)))
  testthat::expect_true(all(is.na(fb$map_match_route)))

  overlaps <- up |>
    dplyr::arrange(.data$area_code, .data$map_year_start, .data$map_year_end) |>
    dplyr::mutate(
      prev_end = dplyr::lag(.data$map_year_end),
      .by = "area_code"
    ) |>
    dplyr::filter(
      !is.na(.data$prev_end) & .data$map_year_start <= .data$prev_end
    )
  testthat::expect_identical(nrow(overlaps), 0L)

  # FAOSTAT 351 ("China" aggregate) stays unmapped to prevent double-counting.
  china_agg <- cw[!is.na(cw$area_code) & cw$area_code == 351L, ]
  testthat::expect_gt(nrow(china_agg), 0L)
  testthat::expect_true(all(china_agg$mapping_status == "unmapped"))
  testthat::expect_true(all(is.na(china_agg$polity_code)))
})

testthat::test_that("polity_label_aliases satisfies scoping, target, and label_key invariants", {
  aliases <- whep::polity_label_aliases
  pol <- .tm_polities_attrs()

  testthat::expect_s3_class(aliases, "tbl_df")
  testthat::expect_gt(nrow(aliases), 0L)
  testthat::expect_named(
    aliases,
    c(
      "source_label",
      "source",
      "year_start",
      "year_end",
      "polity_code",
      "common_name",
      "confidence",
      "observed_rows",
      "disposition",
      "indicator"
    )
  )
  testthat::expect_identical(attr(aliases, "label_key"), "qualifiers_kept")
  testthat::expect_false(anyNA(aliases$source_label))
  testthat::expect_true(all(nzchar(trimws(aliases$source_label))))
  testthat::expect_false(anyNA(aliases$polity_code))
  testthat::expect_true(all(aliases$polity_code %in% pol$polity_code))

  disp <- stats::na.omit(aliases$disposition)
  testthat::expect_true(all(disp == "back_cast"))

  scoped <- !is.na(aliases$indicator)
  testthat::expect_true(all(
    aliases$indicator[scoped] %in%
      c("area", "production", "yield", "livestock_stock", "landuse")
  ))
  testthat::expect_true(all(grepl(
    "^(juan-subnational|whep-lab-.+)$",
    aliases$source[scoped]
  )))

  both_years <- !is.na(aliases$year_start) & !is.na(aliases$year_end)
  testthat::expect_true(all(
    aliases$year_start[both_years] <= aliases$year_end[both_years]
  ))
})

testthat::test_that("polity_containment is a valid, loop-free, live-endpoint edge set", {
  edges <- whep::polity_containment
  pol <- .tm_polities_attrs()

  testthat::expect_s3_class(edges, "tbl_df")
  testthat::expect_gt(nrow(edges), 0L)
  testthat::expect_named(
    edges,
    c("member_code", "container_code", "start_year", "end_year", "basis")
  )
  testthat::expect_false(anyNA(edges[, c(
    "member_code",
    "container_code",
    "start_year",
    "end_year"
  )]))
  testthat::expect_true(all(edges$member_code %in% pol$polity_code))
  testthat::expect_true(all(edges$container_code %in% pol$polity_code))
  testthat::expect_false(any(edges$member_code == edges$container_code))
  testthat::expect_true(all(edges$start_year < edges$end_year))
  testthat::expect_identical(
    anyDuplicated(edges[, c(
      "member_code",
      "container_code",
      "start_year",
      "end_year"
    )]),
    0L
  )

  # No overlapping 2-cycles (A contains B while B contains A).
  two_cycles <- dplyr::inner_join(
    edges,
    edges,
    by = c("member_code" = "container_code", "container_code" = "member_code"),
    relationship = "many-to-many"
  ) |>
    dplyr::filter(
      .data$start_year.x < .data$end_year.y &
        .data$start_year.y < .data$end_year.x
    )
  testthat::expect_identical(nrow(two_cycles), 0L)
})

testthat::test_that("polity_label_item_corrections and polity_code_renames are internally consistent", {
  pol <- .tm_polities_attrs()

  corr <- whep::polity_label_item_corrections
  testthat::expect_s3_class(corr, "tbl_df")
  testthat::expect_named(
    corr,
    c(
      "source",
      "source_label",
      "item",
      "year_start",
      "year_end",
      "unit",
      "indicator",
      "correct_label",
      "polity_code",
      "observed_rows",
      "issue",
      "evidence"
    )
  )
  testthat::expect_false(anyNA(corr[, c(
    "source",
    "source_label",
    "item",
    "year_start",
    "year_end",
    "correct_label",
    "polity_code"
  )]))
  testthat::expect_true(all(corr$year_start <= corr$year_end))
  testthat::expect_true(all(
    corr$polity_code %in% c(pol$polity_code, "UNROUTED")
  ))

  ren <- whep::polity_code_renames
  testthat::expect_s3_class(ren, "tbl_df")
  testthat::expect_gt(nrow(ren), 0L)
  testthat::expect_named(
    ren,
    c(
      "old_code",
      "new_code",
      "renamed_on",
      "change_ref",
      "rule_applied",
      "iso3166_2",
      "reason"
    )
  )
  testthat::expect_false(anyNA(ren[, c("old_code", "new_code", "renamed_on")]))
  testthat::expect_identical(anyDuplicated(ren$old_code), 0L)
  testthat::expect_true(all(ren$old_code != ren$new_code))
  testthat::expect_false(any(ren$old_code %in% pol$polity_code))
  testthat::expect_true(all(ren$new_code %in% pol$polity_code))
  testthat::expect_true(all(grepl(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}$",
    ren$renamed_on
  )))
})

testthat::test_that("table_mappings datasets pass pointblank column expectations", {
  testthat::skip_if_not_installed("pointblank")

  pointblank::expect_col_exists(
    whep::items_cbs,
    c("item_cbs_code", "item_cbs_name", "item_type")
  )
  pointblank::expect_col_vals_not_null(
    whep::items_cbs,
    c("item_cbs_code", "item_cbs_name", "item_type")
  )
  pointblank::expect_col_exists(
    whep::items_prod,
    c("item_prod_code", "item_prod_name", "item_type")
  )
  pointblank::expect_col_vals_in_set(
    whep::items_prod,
    "item_type",
    c("crop_product", "other")
  )
  pointblank::expect_col_vals_not_null(
    whep::polity_containment,
    c("member_code", "container_code", "start_year", "end_year")
  )
  pointblank::expect_col_vals_not_null(
    whep::polity_code_renames,
    c("old_code", "new_code", "renamed_on")
  )
})
