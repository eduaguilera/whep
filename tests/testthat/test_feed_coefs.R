test_that("conv_bouwman has the expected schema and feed types", {
  d <- whep::conv_bouwman
  expect_true(all(
    c("item_bouwman", "feed_type", "year", "region_bouwman", "conversion") %in%
      names(d)
  ))
  expect_setequal(
    unique(d$feed_type),
    c("animals", "crops", "residues", "grass", "scavenging")
  )
  expect_true(all(d$conversion >= 0))
})

test_that("conv_krausmann gives positive per head intake", {
  d <- whep::conv_krausmann
  expect_true(all(c("item_cbs_code", "species", "conversion") %in% names(d)))
  expect_true(all(d$conversion >= 0))
})

test_that("feed_taxonomy maps items to codes without row explosion", {
  d <- whep::feed_taxonomy
  expect_equal(anyDuplicated(d$item_cbs), 0L) # one row per item, no join explosion
  # every item has a CBS code except non-CBS feed items (e.g. ethanol)
  expect_true(all(!is.na(d$item_cbs_code) | d$feed_quality == "non_feed"))
  expect_true(all(
    c(
      "item_cbs_code",
      "item_cbs",
      "feed_group",
      "feed_quality",
      "feed_quality_rank",
      "granivore_feedtype",
      "grazer_feedtype",
      "zoot_fixed"
    ) %in%
      names(d)
  ))
})

test_that("feed_taxonomy quality classes are snake_case and ranked", {
  d <- whep::feed_taxonomy
  expect_true(all(d$feed_quality == tolower(d$feed_quality)))
  ranks <- d |>
    dplyr::filter(feed_quality == "grass") |>
    dplyr::pull(feed_quality_rank) |>
    unique()
  expect_equal(ranks, 4L)
  expect_true(all(d$zoot_fixed == (d$feed_quality == "zoot_fixed")))
})

test_that("max_intake_share caps are in [0, 1]", {
  d <- whep::max_intake_share
  expect_true(all(
    c("livestock_category", "var", "var_value", "max_intake_share") %in%
      names(d)
  ))
  expect_true(all(d$max_intake_share >= 0 & d$max_intake_share <= 1))
})

test_that("buffalo dairy products use the dairy Bouwman feed class", {
  demand <- tibble::tibble(
    live_anim = c(
      rep("Buffalo", 6),
      "Cattle, dairy",
      "Cattle, non-dairy"
    ),
    live_anim_code = c(rep(946, 6), 960, 961),
    item_prod_code = c(947, 948, 949, 951, 952, 953, 882, 867)
  )

  out <- whep:::.assign_bouwman_feed_class(demand)

  expect_equal(nrow(out), nrow(demand))
  expect_equal(
    out$item_bouwman,
    c(
      "Beef cattle",
      "Beef cattle",
      "Beef cattle",
      "Dairy cattle",
      "Dairy cattle",
      "Dairy cattle",
      "Dairy cattle",
      "Beef cattle"
    )
  )
})

test_that("Bouwman feed class assignment supports Global-style column names", {
  demand <- tibble::tibble(
    Live_anim = c("Buffalo", "Buffalo"),
    Live_anim_code = c("946.0", "946.0"),
    item_code_prod = c("951.0", "947.0")
  )

  out <- whep:::.assign_bouwman_feed_class(demand)

  expect_equal(out$item_bouwman, c("Dairy cattle", "Beef cattle"))
})

# whep#1151 -------------------------------------------------------------------
#
# `conversion` is tonnes DM per head per year. `.build_feed_demand_head()`
# multiplies head counts straight by it and books the product next to the
# tonnes-of-product path, so a kilogram reading would make draft animals eat
# 1000x too little. The bounds below are loose plausibility ranges for daily
# dry-matter intake (assumed, not sourced), wide enough to hold any sensible
# coefficient and far too narrow to hold a kg-for-t mix-up.

test_that("conv_krausmann conversion is tonnes DM per head per year", {
  daily <- whep::conv_krausmann |>
    dplyr::mutate(kg_dm_day = .data$conversion * 1000 / 365)

  large <- daily |>
    dplyr::filter(.data$species %in% c("Horses", "Asses", "Mules", "Camels")) |>
    dplyr::pull(kg_dm_day)
  small <- daily |>
    dplyr::filter(
      .data$species %in% c("Rabbits and hares", "Rodents, other")
    ) |>
    dplyr::pull(kg_dm_day)

  expect_length(large, 4L)
  expect_length(small, 2L)
  expect_true(all(large >= 1 & large <= 25))
  expect_true(all(small >= 0.01 & small <= 1))
})

test_that("feed coefficient tables satisfy key uniqueness, finiteness, and cross-table invariants", {
  cb <- whep::conv_bouwman
  expect_null(attr(cb, ".internal.selfref"))
  expect_false(anyNA(cb))
  expect_true(all(is.finite(cb$conversion)))
  expect_identical(
    anyDuplicated(cb[, c(
      "item_bouwman",
      "feed_type",
      "year",
      "region_bouwman"
    )]),
    0L
  )
  expect_setequal(unique(cb$year), c(1970, 1995, 2030))
  expect_identical(length(unique(cb$region_bouwman)), 17L)
  cb_totals <- cb |>
    dplyr::summarise(
      total = sum(.data$conversion),
      .by = c("item_bouwman", "year", "region_bouwman")
    )
  expect_true(all(cb_totals$total > 0))

  ck <- whep::conv_krausmann
  expect_null(attr(ck, ".internal.selfref"))
  expect_false(anyNA(ck))
  expect_true(all(is.finite(ck$conversion)))
  expect_identical(anyDuplicated(ck$item_cbs_code), 0L)
  expect_identical(anyDuplicated(ck$species), 0L)

  ft <- whep::feed_taxonomy
  expect_null(attr(ft, ".internal.selfref"))
  expect_identical(anyDuplicated(stats::na.omit(ft$item_cbs_code)), 0L)
  rank_expected <- c(
    lactation = 1L,
    high_quality = 1L,
    low_quality = 2L,
    residues = 3L,
    grass = 4L
  )
  for (q in names(rank_expected)) {
    got_ranks <- unique(ft$feed_quality_rank[ft$feed_quality == q])
    expect_identical(got_ranks, unname(rank_expected[q]))
  }

  mis <- whep::max_intake_share
  expect_null(attr(mis, ".internal.selfref"))
  expect_false(anyNA(mis))
  expect_true(all(is.finite(mis$max_intake_share)))
  expect_identical(
    anyDuplicated(mis[, c("livestock_category", "var", "var_value")]),
    0L
  )
  expect_true(all(mis$var %in% c("item_cbs", "Cat_feed")))
  item_caps <- mis$var_value[mis$var == "item_cbs"]
  expect_true(all(item_caps %in% ft$item_cbs))
})
