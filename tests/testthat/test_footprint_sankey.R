testthat::test_that("plot_footprint_sankey writes browser viewer", {
  testthat::skip_if_not_installed("htmltools")
  testthat::skip_if_not_installed("jsonlite")

  footprints <- tibble::tribble(
    ~origin_area, ~origin_item, ~target_item, ~target_area, ~value,
    "Brazil", "Soybeans", "Pigmeat", "China", 10,
    "Brazil", "Soybeans", "Milk", "China", 4,
    "Brazil", "Soybeans", "Soybean Oil", "France", 3
  )
  file <- tempfile(fileext = ".html")

  result <- plot_footprint_sankey(
    footprints,
    file = file,
    title = "Test Sankey",
    value_label = "ha"
  )

  testthat::expect_equal(result, file)
  testthat::expect_true(file.exists(file))

  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  testthat::expect_match(html, "whep-sankey", fixed = TRUE)
  testthat::expect_match(html, "Test Sankey", fixed = TRUE)
  testthat::expect_match(html, "Hide paths smaller than", fixed = TRUE)
  testthat::expect_match(
    html,
    "Max ' + esc(stage.label) + ' nodes",
    fixed = TRUE
  )
  testthat::expect_match(html, "data-max-stage", fixed = TRUE)
  testthat::expect_match(html, "Hidden by threshold", fixed = TRUE)
  testthat::expect_match(html, "Soybeans", fixed = TRUE)
})

testthat::test_that("plot_footprint_sankey uses labels and groups small nodes", {
  testthat::skip_if_not_installed("htmltools")
  testthat::skip_if_not_installed("jsonlite")

  footprints <- tibble::tribble(
    ~origin_area, ~origin_area_name, ~origin_item, ~target_item, ~target_area, ~value,
    1L, "Brazil", "Soybeans", "Pigmeat", "China", 10,
    1L, "Brazil", "Maize", "Milk", "China", 4,
    2L, "France", "Wheat", "Bread", "Brazil", 3
  )
  file <- tempfile(fileext = ".html")

  plot_footprint_sankey(
    footprints,
    max_nodes = 1,
    file = file
  )

  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  testthat::expect_match(html, "Brazil", fixed = TRUE)
  testthat::expect_match(html, "France", fixed = TRUE)
  testthat::expect_match(html, "Other", fixed = TRUE)
})

testthat::test_that("plot_footprint_sankey supports stage-specific grouping", {
  testthat::skip_if_not_installed("htmltools")
  testthat::skip_if_not_installed("jsonlite")

  footprints <- tibble::tribble(
    ~origin_area, ~origin_item, ~product, ~target_area, ~value,
    "Brazil", "Soybeans", "Pigmeat (China)", "China", 10,
    "Brazil", "Soybeans", "Milk (China)", "China", 8,
    "Brazil", "Soybeans", "Eggs (China)", "China", 6
  )
  file <- tempfile(fileext = ".html")

  plot_footprint_sankey(
    footprints,
    stages = c("origin_area", "origin_item", "product", "target_area"),
    stage_max_nodes = c(product = 1),
    stage_other_labels = c(product = "Other products"),
    file = file
  )

  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  testthat::expect_match(html, "Other products", fixed = TRUE)
  testthat::expect_match(html, "\"max_nodes\":1", fixed = TRUE)
})

testthat::test_that("plot_footprint_sankey hard-limits embedded nodes", {
  testthat::skip_if_not_installed("htmltools")
  testthat::skip_if_not_installed("jsonlite")

  footprints <- tibble::tribble(
    ~origin_area, ~origin_item, ~target_item, ~target_area, ~value,
    "Alpha", "Soybeans", "Pigmeat", "China", 10,
    "Beta", "Soybeans", "Pigmeat", "China", 8,
    "Gamma", "Soybeans", "Pigmeat", "China", 1
  )
  file <- tempfile(fileext = ".html")

  plot_footprint_sankey(
    footprints,
    max_nodes = 1,
    embed_max_nodes = 2,
    stage_other_labels = c(origin_area = "Other origins"),
    file = file
  )

  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  testthat::expect_match(html, "Other origins", fixed = TRUE)
  testthat::expect_no_match(html, "Gamma", fixed = TRUE)
  testthat::expect_match(html, "\"max_nodes\":1", fixed = TRUE)
  testthat::expect_match(html, "\"embed_max_nodes\":2", fixed = TRUE)
  testthat::expect_match(html, "input.max = String(hard)", fixed = TRUE)
})

testthat::test_that(".sankey_group_small_nodes keeps a real 'Other' node", {
  # A genuine category literally named "Other" (e.g. "Meat, Other" in
  # FAO-style nomenclatures) must compete for the top-N slots on its own
  # value, not be forced into the synthetic small-node bucket just because
  # its label collides with the bucket's display label.
  paths <- tibble::tribble(
    ~stage_1, ~value,
    "Other", 100,
    "A", 5,
    "B", 3
  )

  result <- whep:::.sankey_group_small_nodes(paths, "stage_1", 1, "Other")

  testthat::expect_equal(nrow(result), 1)
  testthat::expect_equal(result$stage_1, "Other")
  testthat::expect_equal(result$value, 108)
})

testthat::test_that("plot_footprint_sankey rejects invalid NA options", {
  testthat::skip_if_not_installed("htmltools")
  testthat::skip_if_not_installed("jsonlite")

  footprints <- tibble::tribble(
    ~origin_area, ~origin_item, ~target_item, ~target_area, ~value,
    "Brazil", "Soybeans", "Pigmeat", "China", 10
  )

  testthat::expect_error(
    plot_footprint_sankey(footprints, max_nodes = NA_real_),
    "max_nodes"
  )
  testthat::expect_error(
    plot_footprint_sankey(footprints, min_share = NA_real_),
    "min_share"
  )
  testthat::expect_error(
    plot_footprint_sankey(footprints, embed_max_nodes = NA_real_),
    "embed_max_nodes"
  )
  testthat::expect_error(
    plot_footprint_sankey(
      footprints,
      stage_embed_max_nodes = c(origin_area = NA_real_)
    ),
    "stage_embed_max_nodes"
  )
  testthat::expect_error(
    plot_footprint_sankey(
      footprints,
      stage_other_labels = c(origin_area = NA_character_)
    ),
    "stage_other_labels"
  )
  testthat::expect_error(
    plot_footprint_sankey(footprints, file = NA_character_),
    "file"
  )
})

testthat::test_that("plot_footprint_sankey rejects invalid other_label at input validation", {
  testthat::skip_if_not_installed("htmltools")
  testthat::skip_if_not_installed("jsonlite")

  footprints <- tibble::tribble(
    ~origin_area, ~origin_item, ~target_item, ~target_area, ~value,
    "Brazil",     "Soybeans",   "Pigmeat",    "China",      10,
    "France",     "Wheat",      "Bread",      "Spain",      2
  )

  for (bad in list(
    NA_character_,
    NA,
    c("X", "Y"),
    "",
    123,
    NULL,
    character()
  )) {
    testthat::expect_error(
      plot_footprint_sankey(
        footprints,
        max_nodes = 1,
        embed_max_nodes = 1,
        other_label = bad
      ),
      "other_label.*non-empty"
    )
  }

  # Validation fires before flow filtering (so invalid other_label aborts on
  # other_label rather than "No positive footprint flows" or a vctrs crash).
  fp_zero <- dplyr::mutate(footprints, value = 0)
  testthat::expect_error(
    plot_footprint_sankey(fp_zero, other_label = c("X", "Y")),
    "other_label.*non-empty"
  )

  # Valid custom other_label still works and appears in rendered HTML.
  viewer <- plot_footprint_sankey(
    footprints,
    max_nodes = 1,
    embed_max_nodes = 1,
    other_label = "Rest"
  )
  rendered <- as.character(htmltools::renderTags(viewer)$html)
  testthat::expect_match(rendered, "Rest", fixed = TRUE)
})

testthat::test_that("fast sankey aggregation handles label fallbacks, ties, and restricted provenance", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  fp <- tibble::tribble(
    ~origin_area, ~origin_area_name, ~target_area, ~value,
    "A",          "",                "X",          10,
    "A",          NA_character_,     "X",          5,
    "",           "",                "Y",          15,
    "B",          "Beta",            "Z",          0,
    "C",          "Gamma",           "W",          Inf
  )
  r_fp <- whep::whep_carry_access(fp, tag)

  prepared <- whep:::.sankey_prepare_paths(
    r_fp,
    stages = c("origin_area", "target_area"),
    value_col = "value",
    label_cols = NULL,
    max_nodes = 10,
    other_label = "Other"
  )
  testthat::expect_true(inherits(prepared, "whep_restricted_tbl"))
  testthat::expect_null(attr(prepared, ".internal.selfref"))
  testthat::expect_equal(nrow(prepared), 2L)
  testthat::expect_equal(prepared$stage_1, c("(missing)", "A"))
  testthat::expect_equal(prepared$value, c(15, 15))

  grouped <- whep:::.sankey_group_small_nodes(
    prepared,
    c("stage_1", "stage_2"),
    c(1, Inf),
    c("Other", "Other")
  )
  testthat::expect_true(inherits(grouped, "whep_restricted_tbl"))
  testthat::expect_null(attr(grouped, ".internal.selfref"))
  testthat::expect_equal(sum(grouped$value), 30)
  testthat::expect_equal(grouped$stage_1, c("(missing)", "Other"))
})

testthat::test_that(".sankey_default_stages, .sankey_stage_cols, and .sankey_pretty_stage resolve stage metadata", {
  fp_base <- tibble::tribble(
    ~origin_area, ~origin_item, ~target_item, ~target_area, ~value,
    "Brazil",     "Soybeans",   "Pigmeat",    "China",      10
  )
  fp_fd <- dplyr::mutate(fp_base, target_fd = "Food")

  testthat::expect_identical(
    whep:::.sankey_default_stages(fp_base, NULL),
    c("origin_area", "origin_item", "target_item", "target_area")
  )
  testthat::expect_identical(
    whep:::.sankey_default_stages(fp_fd, NULL),
    c("origin_area", "origin_item", "target_item", "target_area", "target_fd")
  )
  testthat::expect_identical(
    whep:::.sankey_default_stages(fp_fd, c("origin_area", "target_area")),
    c("origin_area", "target_area")
  )
  testthat::expect_identical(
    whep:::.sankey_stage_cols(c("origin_area", "target_item", "target_area")),
    c("stage_1", "stage_2", "stage_3")
  )
  testthat::expect_identical(
    whep:::.sankey_pretty_stage(c("origin_area", "target_fd", "raw_crop_id")),
    c("Origin Area", "Target Fd", "Raw Crop Id")
  )
})

testthat::test_that(".validate_sankey_inputs enforces contracts for every parameter", {
  fp <- tibble::tribble(
    ~origin_area, ~origin_area_name, ~target_area, ~value, ~bad_val,
    "BRA",        "Brazil",          "CHN",        10,     "ten"
  )
  stages <- c("origin_area", "target_area")

  validate <- function(
    footprints = fp,
    st = stages,
    value_col = "value",
    label_cols = NULL,
    max_nodes = 10,
    other_label = "Other",
    stage_max_nodes = NULL,
    stage_other_labels = NULL,
    embed_max_nodes = Inf,
    stage_embed_max_nodes = NULL,
    min_share = 0,
    width = "100%",
    height = 680,
    file = NULL,
    open = FALSE
  ) {
    whep:::.validate_sankey_inputs(
      footprints,
      st,
      value_col,
      label_cols,
      max_nodes,
      other_label,
      stage_max_nodes,
      stage_other_labels,
      embed_max_nodes,
      stage_embed_max_nodes,
      min_share,
      width,
      height,
      file,
      open
    )
  }

  # Valid baseline and boundary values pass cleanly.
  testthat::expect_no_error(validate())
  testthat::expect_no_error(validate(
    label_cols = c(origin_area = "origin_area_name"),
    max_nodes = Inf,
    other_label = "Rest",
    stage_max_nodes = c(origin_area = 1, target_area = Inf),
    stage_other_labels = c(origin_area = "Rest"),
    embed_max_nodes = 1,
    stage_embed_max_nodes = c(target_area = Inf),
    min_share = 0,
    width = "900px",
    height = 240,
    file = "out.html",
    open = TRUE
  ))

  # footprints
  testthat::expect_error(validate(footprints = list(a = 1)), "data frame")
  testthat::expect_error(validate(footprints = NULL), "data frame")

  # stages
  testthat::expect_error(validate(st = "origin_area"), "at least two")
  testthat::expect_error(validate(st = character()), "at least two")
  testthat::expect_error(validate(st = c(1, 2)), "at least two")
  testthat::expect_error(validate(st = c("origin_area", NA)), "at least two")
  testthat::expect_error(validate(st = c("origin_area", "")), "at least two")
  testthat::expect_error(
    validate(st = c("origin_area", "missing_stage")),
    "missing stage column"
  )

  # value_col
  testthat::expect_error(validate(value_col = 1L), "one column name")
  testthat::expect_error(
    validate(value_col = c("value", "bad_val")),
    "one column name"
  )
  testthat::expect_error(
    validate(value_col = "no_such_col"),
    "missing value column"
  )
  testthat::expect_error(validate(value_col = "bad_val"), "numeric column")

  # label_cols
  testthat::expect_error(
    validate(label_cols = "origin_area_name"),
    "named character vector"
  )
  testthat::expect_error(
    validate(label_cols = c(origin_area = 1L)),
    "named character vector"
  )
  testthat::expect_error(
    validate(label_cols = stats::setNames("origin_area_name", "")),
    "named character vector"
  )
  testthat::expect_error(
    validate(label_cols = c(origin_area = NA_character_)),
    "named character vector"
  )
  testthat::expect_error(
    validate(label_cols = c(origin_area = "")),
    "named character vector"
  )
  testthat::expect_error(
    validate(label_cols = c(origin_area = "missing_label")),
    "missing label column"
  )

  # max_nodes and embed_max_nodes
  testthat::expect_error(validate(max_nodes = "5"), "max_nodes")
  testthat::expect_error(validate(max_nodes = c(2, 3)), "max_nodes")
  testthat::expect_error(validate(max_nodes = 0), "max_nodes")
  testthat::expect_error(validate(max_nodes = -1), "max_nodes")
  testthat::expect_error(validate(embed_max_nodes = 0), "embed_max_nodes")
  testthat::expect_error(validate(embed_max_nodes = c(1, 2)), "embed_max_nodes")

  # stage_max_nodes and stage_embed_max_nodes
  testthat::expect_error(validate(stage_max_nodes = c(2)), "stage_max_nodes")
  testthat::expect_error(
    validate(stage_max_nodes = c(origin_area = 0)),
    "stage_max_nodes"
  )
  testthat::expect_error(
    validate(stage_max_nodes = stats::setNames(2, "")),
    "stage_max_nodes"
  )
  testthat::expect_error(
    validate(stage_max_nodes = c(unknown_stage = 2)),
    "unknown stage"
  )
  testthat::expect_error(
    validate(stage_embed_max_nodes = c(origin_area = 0)),
    "stage_embed_max_nodes"
  )
  testthat::expect_error(
    validate(stage_embed_max_nodes = c(unknown_stage = 2)),
    "unknown stage"
  )

  # other_label
  testthat::expect_error(
    validate(other_label = NA_character_),
    "other_label.*non-empty"
  )
  testthat::expect_error(
    validate(other_label = c("X", "Y")),
    "other_label.*non-empty"
  )
  testthat::expect_error(validate(other_label = ""), "other_label.*non-empty")
  testthat::expect_error(validate(other_label = 123), "other_label.*non-empty")
  testthat::expect_error(
    validate(other_label = character()),
    "other_label.*non-empty"
  )

  # stage_other_labels
  testthat::expect_error(
    validate(stage_other_labels = "Rest"),
    "stage_other_labels"
  )
  testthat::expect_error(
    validate(stage_other_labels = c(origin_area = "")),
    "stage_other_labels"
  )
  testthat::expect_error(
    validate(stage_other_labels = stats::setNames("Rest", "")),
    "stage_other_labels"
  )
  testthat::expect_error(
    validate(stage_other_labels = c(unknown_stage = "Rest")),
    "unknown stage"
  )

  # min_share, width, height, file, open
  testthat::expect_error(validate(min_share = -0.1), "min_share")
  testthat::expect_error(validate(min_share = Inf), "min_share")
  testthat::expect_error(validate(min_share = c(0, 1)), "min_share")
  testthat::expect_error(validate(min_share = "0"), "min_share")
  testthat::expect_error(validate(width = ""), "width")
  testthat::expect_error(validate(width = NA_character_), "width")
  testthat::expect_error(validate(width = 100), "width")
  testthat::expect_error(validate(height = 239), "height")
  testthat::expect_error(validate(height = Inf), "height")
  testthat::expect_error(validate(height = NA_real_), "height")
  testthat::expect_error(validate(height = "680"), "height")
  testthat::expect_error(validate(file = ""), "file")
  testthat::expect_error(validate(file = c("a.html", "b.html")), "file")
  testthat::expect_error(validate(file = 123), "file")
  testthat::expect_error(validate(open = NA), "open")
  testthat::expect_error(validate(open = "TRUE"), "open")
  testthat::expect_error(validate(open = c(TRUE, FALSE)), "open")
})

testthat::test_that(".sankey_prepare_paths sums duplicates, filters invalid flows, and resolves explicit and fallback labels", {
  fp <- tibble::tribble(
    ~origin_area, ~origin_area_name, ~custom_lbl, ~target_area, ~flow,
    10L,          "Auto Brazil",     "BR Custom", factor("CN"), 12.5,
    10L,          "Auto Brazil",     "BR Custom", factor("CN"), 7.5,
    20L,          "Auto France",     "",          factor("DE"), 20.0,
    30L,          "Auto Spain",      NA_character_, factor("US"), 5.0,
    NA_integer_,  NA_character_,     "",          factor(""),   5.0,
    40L,          "Zero",            "Zero",      factor("JP"), 0,
    50L,          "Neg",             "Neg",       factor("JP"), -3.0,
    60L,          "MissingVal",      "Missing",   factor("JP"), NA_real_,
    70L,          "Infinite",        "Inf",       factor("JP"), Inf,
    80L,          "NaNVal",          "NaN",       factor("JP"), NaN
  )

  # Explicit label_cols overrides auto `{stage}_name`; missing/empty falls back
  # to raw stage code, then "(missing)".
  paths <- whep:::.sankey_prepare_paths(
    fp,
    stages = c("origin_area", "target_area"),
    value_col = "flow",
    label_cols = c(origin_area = "custom_lbl"),
    max_nodes = 10,
    other_label = "Other"
  )

  testthat::expect_identical(names(paths), c("stage_1", "stage_2", "value"))
  testthat::expect_equal(nrow(paths), 4L)
  # Conservation of strictly positive finite flow: 12.5 + 7.5 + 20 + 5 + 5 = 50.
  testthat::expect_equal(sum(paths$value), 50)
  # Sorted descending by value, then ascending lexicographically on ties.
  testthat::expect_equal(paths$value, c(20, 20, 5, 5))
  testthat::expect_identical(
    paths$stage_1,
    c("20", "BR Custom", "(missing)", "30")
  )
  testthat::expect_identical(
    paths$stage_2,
    c("DE", "CN", "(missing)", "US")
  )

  # Without label_cols, auto `{stage}_name` is selected.
  paths_auto <- whep:::.sankey_prepare_paths(
    fp,
    stages = c("origin_area", "target_area"),
    value_col = "flow",
    label_cols = NULL,
    max_nodes = 10,
    other_label = "Other"
  )
  testthat::expect_equal(sum(paths_auto$value), 50)
  testthat::expect_true(all(
    c("Auto Brazil", "Auto France", "Auto Spain", "(missing)") %in%
      paths_auto$stage_1
  ))
})

testthat::test_that(".sankey_prepare_paths returns empty schema when no positive finite flows exist", {
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  fp_zero <- whep::whep_carry_access(
    tibble::tribble(
      ~origin_area, ~target_area, ~value,
      "BRA",        "CHN",        0,
      "FRA",        "DEU",        -4,
      "ESP",        "ITA",        NA_real_,
      "USA",        "JPN",        Inf
    ),
    tag
  )
  empty_paths <- whep:::.sankey_prepare_paths(
    fp_zero,
    stages = c("origin_area", "target_area"),
    value_col = "value",
    label_cols = NULL,
    max_nodes = 10,
    other_label = "Other"
  )
  testthat::expect_equal(nrow(empty_paths), 0L)
  testthat::expect_setequal(
    names(empty_paths),
    c("stage_1", "stage_2", "value")
  )
  testthat::expect_true(inherits(empty_paths, "whep_restricted_tbl"))

  # Zero-row input also returns zero rows cleanly.
  fp_0 <- fp_zero[0, ]
  res_0 <- whep:::.sankey_prepare_paths(
    fp_0,
    stages = c("origin_area", "target_area"),
    value_col = "value",
    label_cols = NULL,
    max_nodes = 5,
    other_label = "Other"
  )
  testthat::expect_equal(nrow(res_0), 0L)
})

testthat::test_that(".sankey_group_small_nodes conserves flow across multi-stage limits, ties, and edge cases", {
  paths <- tibble::tribble(
    ~stage_1, ~stage_2, ~stage_3, ~value,
    "Alpha",  "Soy",    "Feed",   10,
    "Beta",   "Soy",    "Food",   10,
    "Gamma",  "Wheat",  "Food",   6,
    "Delta",  "Maize",  "Fuel",   4,
    "Eps",    "Barley", "Feed",   2
  )
  total_in <- sum(paths$value)

  # All Inf/NA limits return input unchanged (fast path).
  unchanged <- whep:::.sankey_group_small_nodes(
    paths,
    c("stage_1", "stage_2", "stage_3"),
    c(Inf, NA_real_, Inf),
    c("Other 1", "Other 2", "Other 3")
  )
  testthat::expect_identical(unchanged, paths)

  # Empty input returns empty unchanged.
  empty_in <- paths[0, ]
  testthat::expect_identical(
    whep:::.sankey_group_small_nodes(
      empty_in,
      c("stage_1", "stage_2", "stage_3"),
      c(1, 1, 1),
      c("Other", "Other", "Other")
    ),
    empty_in
  )

  # Equal totals (Alpha = 10, Beta = 10) tie-break alphabetically: Alpha kept.
  # Stage 2 unlimited (NA_real_); Stage 3 truncated from 1.9 -> 1L (Food = 16).
  grouped <- whep:::.sankey_group_small_nodes(
    paths,
    c("stage_1", "stage_2", "stage_3"),
    c(1, NA_real_, 1.9),
    c("Other origin", "Other item", "Other use")
  )
  testthat::expect_equal(sum(grouped$value), total_in)
  testthat::expect_setequal(unique(grouped$stage_1), c("Alpha", "Other origin"))
  testthat::expect_setequal(
    unique(grouped$stage_2),
    c("Soy", "Wheat", "Maize", "Barley")
  )
  testthat::expect_setequal(unique(grouped$stage_3), c("Food", "Other use"))
  # Descending value ordering holds after aggregation.
  testthat::expect_equal(grouped$value, sort(grouped$value, decreasing = TRUE))

  # Single-flow input with limit = 1 never creates an "Other" bucket.
  single <- tibble::tribble(
    ~stage_1, ~stage_2, ~value,
    "Brazil", "China",  42
  )
  single_out <- whep:::.sankey_group_small_nodes(
    single,
    c("stage_1", "stage_2"),
    c(1, 1),
    c("Other", "Other")
  )
  testthat::expect_equal(nrow(single_out), 1L)
  testthat::expect_identical(single_out$stage_1, "Brazil")
  testthat::expect_identical(single_out$stage_2, "China")
  testthat::expect_equal(single_out$value, 42)
})

testthat::test_that(".sankey_stage_max_nodes and .sankey_stage_other_labels resolve defaults and overrides", {
  stages <- c("origin_area", "origin_item", "target_area")

  lims_inf <- whep:::.sankey_stage_max_nodes(stages, Inf, c(origin_item = 5))
  testthat::expect_equal(lims_inf, c(NA_real_, 5, NA_real_))

  lims_fin <- whep:::.sankey_stage_max_nodes(stages, 10, c(target_area = Inf))
  testthat::expect_equal(lims_fin, c(10, 10, NA_real_))

  lbls <- whep:::.sankey_stage_other_labels(
    stages,
    "Other",
    c(origin_area = "Other origins", target_area = "Rest of world")
  )
  testthat::expect_identical(
    lbls,
    c("Other origins", "Other", "Rest of world")
  )
})

testthat::test_that(".sankey_model, .sankey_json, .sankey_css, and .sankey_js build valid output and escape closing tags", {
  paths <- tibble::tribble(
    ~stage_1,   ~stage_2,           ~value,
    "Brazil",   "</script>Soybeans", 12.5,
    "France",   "Wheat",             7.5
  )
  stages <- c("origin_area", "origin_item")

  model <- whep:::.sankey_model(
    paths = paths,
    stages = stages,
    max_nodes = 5,
    other_label = "Other",
    stage_max_nodes = c(origin_item = Inf),
    stage_other_labels = c(origin_area = "Rest"),
    embed_max_nodes = Inf,
    stage_embed_max_nodes = c(origin_area = 2),
    min_share = 1.5,
    title = "Title </script>",
    subtitle = "Sub",
    value_label = "ha",
    height = 500
  )

  testthat::expect_equal(nrow(model$stages), 2L)
  testthat::expect_identical(model$stages$id, stages)
  testthat::expect_identical(model$stages$key, c("stage_1", "stage_2"))
  testthat::expect_identical(
    model$stages$label,
    c("Origin Area", "Origin Item")
  )
  testthat::expect_equal(model$stages$max_nodes, c(5, NA_real_))
  testthat::expect_equal(model$stages$embed_max_nodes, c(2, NA_real_))
  testthat::expect_identical(model$stages$other_label, c("Rest", "Other"))
  testthat::expect_equal(model$options$total, 20)
  testthat::expect_equal(model$options$min_share, 1.5)
  testthat::expect_equal(model$options$height, 500)

  json <- whep:::.sankey_json(model)
  # Closing tag sequences must be escaped so embedded <script> cannot break.
  testthat::expect_no_match(json, "</script>", fixed = TRUE)
  testthat::expect_match(json, "<\\/script>", fixed = TRUE)
  # Escaped JSON still parses cleanly back to exact values.
  parsed <- jsonlite::fromJSON(json)
  testthat::expect_equal(parsed$options$total, 20)
  testthat::expect_identical(parsed$options$title, "Title </script>")
  testthat::expect_identical(parsed$paths$stage_2[[1L]], "</script>Soybeans")

  css <- whep:::.sankey_css()
  js <- whep:::.sankey_js()
  testthat::expect_type(css, "character")
  testthat::expect_length(css, 1L)
  testthat::expect_match(css, ".whep-sankey__svg", fixed = TRUE)
  testthat::expect_type(js, "character")
  testthat::expect_length(js, 1L)
  testthat::expect_match(js, "function makeLayout", fixed = TRUE)
  testthat::expect_match(js, "function ribbonPath", fixed = TRUE)
})

testthat::test_that("plot_footprint_sankey returns browsable HTML with subtitle, target_fd, and Inf limits", {
  testthat::skip_if_not_installed("htmltools")

  fp <- tibble::tribble(
    ~origin_area, ~origin_item, ~target_item, ~target_area, ~target_fd, ~value,
    "Brazil",     "Soybeans",   "Pigmeat",    "China",      "Food",     10,
    "Brazil",     "Soybeans",   "Pigmeat",    "China",      "Food",     5,
    "France",     "Wheat",      "Bread",      "Germany",    "Other",    3
  )

  browsable <- whep::plot_footprint_sankey(
    fp,
    max_nodes = Inf,
    min_share = 2,
    title = "Land Footprint",
    subtitle = "2015 flows",
    value_label = "kha",
    width = "920px",
    height = 520,
    file = NULL,
    open = FALSE
  )

  testthat::expect_true(inherits(browsable, "shiny.tag.list"))
  testthat::expect_true(isTRUE(attr(browsable, "browsable_html")))

  rendered <- as.character(htmltools::renderTags(browsable)$html)
  testthat::expect_match(rendered, "id=\"whep-sankey-[a-z0-9]{10}\"")
  testthat::expect_match(rendered, "width:920px;", fixed = TRUE)
  testthat::expect_match(rendered, "<h2>Land Footprint</h2>", fixed = TRUE)
  testthat::expect_match(rendered, "<p>2015 flows</p>", fixed = TRUE)
  testthat::expect_match(rendered, "\"id\":\"target_fd\"", fixed = TRUE)
  testthat::expect_match(rendered, "\"label\":\"Target Fd\"", fixed = TRUE)
  testthat::expect_match(rendered, "\"total\":18", fixed = TRUE)
  testthat::expect_match(rendered, "\"min_share\":2", fixed = TRUE)

  # When subtitle is NULL, no <p> element is emitted inside the header.
  no_sub <- whep::plot_footprint_sankey(fp, subtitle = NULL)
  rendered_no_sub <- as.character(htmltools::renderTags(no_sub)$html)
  testthat::expect_no_match(rendered_no_sub, "<p>", fixed = TRUE)
})

testthat::test_that("plot_footprint_sankey handles open = TRUE and aborts when no positive flows remain", {
  testthat::skip_if_not_installed("htmltools")

  fp <- tibble::tribble(
    ~origin_area, ~origin_item, ~target_item, ~target_area, ~value,
    "Brazil",     "Soybeans",   "Pigmeat",    "China",      10
  )

  # Abort when all values are zero/negative/NA.
  fp_empty <- dplyr::mutate(fp, value = 0)
  testthat::expect_error(
    whep::plot_footprint_sankey(fp_empty),
    "No positive footprint flows to plot"
  )

  # open = TRUE with file = NULL writes a temporary HTML file and calls browseURL.
  st <- new.env(parent = emptyenv())
  st$urls <- character()
  testthat::local_mocked_bindings(
    browseURL = function(url, ...) st$urls <- c(st$urls, url),
    .package = "utils"
  )

  tmp_path <- whep::plot_footprint_sankey(fp, file = NULL, open = TRUE)
  withr::defer(unlink(tmp_path))
  testthat::expect_true(file.exists(tmp_path))
  testthat::expect_match(tmp_path, "\\.html$")
  testthat::expect_length(st$urls, 1L)
  testthat::expect_identical(
    st$urls[[1L]],
    normalizePath(tmp_path, mustWork = TRUE)
  )

  # open = TRUE with an explicit file writes there and passes normalized path.
  dir <- withr::local_tempdir()
  explicit <- file.path(dir, "sankey.html")
  ret <- whep::plot_footprint_sankey(fp, file = explicit, open = TRUE)
  testthat::expect_identical(ret, explicit)
  testthat::expect_true(file.exists(explicit))
  testthat::expect_length(st$urls, 2L)
  testthat::expect_identical(
    st$urls[[2L]],
    normalizePath(explicit, mustWork = TRUE)
  )
})

testthat::test_that(".require_sankey_pkgs aborts clearly when required packages are missing", {
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) package != "htmltools",
    .package = "base"
  )
  testthat::expect_error(
    whep:::.require_sankey_pkgs(),
    "htmltools"
  )

  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) package != "jsonlite",
    .package = "base"
  )
  testthat::expect_error(
    whep:::.require_sankey_pkgs(),
    "jsonlite"
  )

  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) {
      !(package %in% c("htmltools", "jsonlite"))
    },
    .package = "base"
  )
  testthat::expect_error(
    whep:::.require_sankey_pkgs(),
    "htmltools.*jsonlite"
  )
})
