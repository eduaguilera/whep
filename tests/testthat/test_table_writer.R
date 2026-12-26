# Escaped rather than literal so the file stays ASCII: R CMD check NOTEs
# non-ASCII bytes in package sources. The strings are still non-ASCII.
sample_table <- function() {
  tibble::tribble(
    ~area_code, ~area_name,           ~year, ~value, ~flag,
    724L,       "Espa\u00f1a",        2020L, 1.5,    TRUE,
    384L,       "C\u00f4te d'Ivoire", 2020L, 2.5,    FALSE
  )
}

test_that("a parquet round trip preserves names, order, types and values", {
  path <- withr::local_tempfile(fileext = ".parquet")
  manifest <- whep::write_table_checked(sample_table(), path)
  back <- tibble::as_tibble(nanoparquet::read_parquet(path))

  expect_identical(names(back), names(sample_table()))
  expect_identical(back, sample_table())
  expect_identical(manifest$n_rows, 2L)
  expect_identical(manifest$format, "parquet")
})

test_that("non-ASCII text survives a csv round trip as UTF-8", {
  path <- withr::local_tempfile(fileext = ".csv")
  whep::write_table_checked(sample_table(), path)
  back <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE)

  expect_identical(back$area_name, sample_table()$area_name)
  expect_true(all(validUTF8(readLines(path, warn = FALSE))))
})

test_that("a zero-row table keeps its schema in both formats", {
  empty <- sample_table()[0, ]
  parquet_path <- withr::local_tempfile(fileext = ".parquet")
  csv_path <- withr::local_tempfile(fileext = ".csv")

  whep::write_table_checked(empty, parquet_path)
  whep::write_table_checked(empty, csv_path)

  back <- tibble::as_tibble(nanoparquet::read_parquet(parquet_path))
  expect_identical(back, empty)
  expect_identical(
    names(readr::read_csv(csv_path, show_col_types = FALSE, progress = FALSE)),
    names(empty)
  )
})

test_that("a missing parent directory is created instead of silently dropped", {
  root <- withr::local_tempdir()
  path <- file.path(root, "deep", "nested", "out.parquet")

  whep::write_table_checked(sample_table(), path)

  expect_true(file.exists(path))
  expect_identical(nrow(nanoparquet::read_parquet(path)), 2L)
})

test_that("an unwritable parent aborts actionably", {
  root <- withr::local_tempdir()
  blocker <- file.path(root, "blocker")
  writeLines("not a directory", blocker)

  expect_error(
    whep::write_table_checked(sample_table(), file.path(blocker, "x.parquet")),
    class = "whep_table_write_parent_error"
  )
})

test_that("overwrite = FALSE refuses an existing target and keeps it", {
  path <- withr::local_tempfile(fileext = ".parquet")
  whep::write_table_checked(sample_table(), path)
  before <- tools::md5sum(path)

  expect_error(
    whep::write_table_checked(sample_table()[1, ], path, overwrite = FALSE),
    class = "whep_table_write_exists_error"
  )
  expect_identical(tools::md5sum(path), before)
})

test_that("an unknown extension aborts rather than guessing a format", {
  path <- withr::local_tempfile(fileext = ".dat")
  expect_error(
    whep::write_table_checked(sample_table(), path),
    class = "whep_table_write_format_error"
  )
  expect_false(file.exists(path))
})

test_that("a failed write leaves the previous artifact intact", {
  path <- withr::local_tempfile(fileext = ".parquet")
  whep::write_table_checked(sample_table(), path)
  before <- tools::md5sum(path)

  # A writer that dies part-way through, as an interrupted write would.
  testthat::local_mocked_bindings(
    .write_table_body = function(data, path, format, ...) {
      writeBin(charToRaw("PAR1truncated"), path)
      cli::cli_abort("simulated interruption")
    }
  )

  expect_error(whep::write_table_checked(sample_table()[1, ], path))
  expect_identical(tools::md5sum(path), before)
  expect_identical(nrow(nanoparquet::read_parquet(path)), 2L)
})

test_that("a corrupt write is detected and does not replace the target", {
  path <- withr::local_tempfile(fileext = ".parquet")
  whep::write_table_checked(sample_table(), path)
  before <- tools::md5sum(path)

  # Writes a file that exists but is not readable Parquet.
  testthat::local_mocked_bindings(
    .write_table_body = function(data, path, format, ...) {
      writeBin(charToRaw("PAR1nonsense"), path)
      invisible(path)
    }
  )

  expect_error(whep::write_table_checked(sample_table(), path))
  expect_identical(tools::md5sum(path), before)
})

test_that("no temporary files survive a successful or a failed write", {
  root <- withr::local_tempdir()
  path <- file.path(root, "out.parquet")
  whep::write_table_checked(sample_table(), path)
  expect_identical(list.files(root), "out.parquet")

  testthat::local_mocked_bindings(
    .write_table_body = function(data, path, format, ...) {
      writeBin(charToRaw("PAR1nonsense"), path)
      invisible(path)
    }
  )
  expect_error(whep::write_table_checked(sample_table(), path))
  expect_identical(list.files(root), "out.parquet")
})

test_that("sidecars are opt-in and describe the schema and the artifact", {
  path <- withr::local_tempfile(fileext = ".parquet")

  manifest <- whep::write_table_checked(sample_table(), path)
  expect_true(all(is.na(c(manifest$schema_path, manifest$provenance_path))))

  manifest <- whep::write_table_checked(
    sample_table(),
    path,
    sidecars = c("schema", "provenance")
  )
  schema <- yaml::read_yaml(manifest$schema_path)
  provenance <- yaml::read_yaml(manifest$provenance_path)

  expect_identical(
    purrr::map_chr(schema$columns, "name"),
    names(sample_table())
  )
  expect_identical(
    purrr::map_chr(schema$columns, "type"),
    c("integer", "character", "integer", "double", "logical")
  )
  expect_identical(provenance$n_rows, 2L)
  expect_identical(provenance$md5, unname(tools::md5sum(path)))
  expect_identical(provenance$writer, "whep::write_table_checked")
})

test_that("the schema sidecar names atomic types `vector()` accepts", {
  path <- withr::local_tempfile(fileext = ".parquet")
  manifest <- whep::write_table_checked(
    sample_table(),
    path,
    sidecars = "schema"
  )
  schema <- yaml::read_yaml(manifest$schema_path)
  types <- purrr::map_chr(schema$columns, "type")

  # The point of the vocabulary: a consumer rebuilds the prototype with
  # no WHEP-specific lookup, and it matches the table it came from.
  rebuilt <- purrr::map(types, \(type) vector(type, 0L)) |>
    rlang::set_names(purrr::map_chr(schema$columns, "name")) |>
    tibble::as_tibble()
  expect_identical(rebuilt, sample_table()[0, ])
})

test_that("classed columns report their class in the schema sidecar", {
  path <- withr::local_tempfile(fileext = ".parquet")
  rich <- tibble::tibble(
    day = as.Date("2020-01-01"),
    stamp = as.POSIXct("2020-01-01 12:00:00", tz = "UTC"),
    label = factor("a", levels = c("a", "b"))
  )
  manifest <- whep::write_table_checked(rich, path, sidecars = "schema")

  expect_identical(
    purrr::map_chr(yaml::read_yaml(manifest$schema_path)$columns, "type"),
    c("Date", "POSIXct", "factor")
  )
})

test_that("a zero-column table is written and described", {
  path <- withr::local_tempfile(fileext = ".parquet")
  manifest <- whep::write_table_checked(
    tibble::tibble(),
    path,
    sidecars = "schema"
  )

  expect_identical(manifest$n_cols, 0L)
  expect_identical(yaml::read_yaml(manifest$schema_path)$columns, list())
})

test_that("an unsupported input is rejected before anything is written", {
  path <- withr::local_tempfile(fileext = ".parquet")
  expect_error(
    whep::write_table_checked(1:10, path),
    class = "whep_table_write_input_error"
  )
  expect_false(file.exists(path))
})

test_that("a zero-column csv is refused rather than written empty", {
  path <- withr::local_tempfile(fileext = ".csv")
  expect_error(
    whep::write_table_checked(tibble::tibble(), path),
    class = "whep_table_write_input_error"
  )
  expect_false(file.exists(path))
})

test_that("duplicated column names are refused", {
  path <- withr::local_tempfile(fileext = ".parquet")
  clashing <- as.data.frame(matrix(1:4, nrow = 2))
  names(clashing) <- c("x", "x")
  expect_error(
    whep::write_table_checked(clashing, path),
    class = "whep_table_write_input_error"
  )
  expect_false(file.exists(path))
})

test_that("an unknown sidecar name aborts", {
  path <- withr::local_tempfile(fileext = ".parquet")
  expect_error(whep::write_table_checked(sample_table(), path, sidecars = "x"))
  expect_false(file.exists(path))
})

test_that("round trip preserves NA, Inf, NaN, quoted CSV characters, and exotic inputs", {
  root <- withr::local_tempdir()

  # NA across atomic types + Inf / -Inf / NaN + commas / quotes / newlines.
  tricky <- tibble::tibble(
    i = c(1L, NA_integer_, 3L, 4L, 5L),
    d = c(1.5, Inf, -Inf, NaN, NA_real_),
    l = c(TRUE, FALSE, NA, TRUE, FALSE),
    s = c("a,b", "say \"hi\"", "line1\nline2", "", NA_character_)
  )
  pq_path <- file.path(root, "tricky.parquet")
  csv_path <- file.path(root, "tricky.csv")

  m_pq <- whep::write_table_checked(tricky, pq_path)
  m_csv <- whep::write_table_checked(tricky, csv_path)
  expect_identical(m_pq$n_rows, 5L)
  expect_identical(m_csv$n_rows, 5L)

  back_pq <- tibble::as_tibble(nanoparquet::read_parquet(pq_path))
  expect_identical(back_pq$i, tricky$i)
  expect_identical(back_pq$l, tricky$l)
  expect_identical(back_pq$s, tricky$s)
  expect_identical(is.infinite(back_pq$d), is.infinite(tricky$d))
  expect_identical(is.nan(back_pq$d), is.nan(tricky$d))
  expect_identical(
    is.na(back_pq$d) & !is.nan(back_pq$d),
    is.na(tricky$d) & !is.nan(tricky$d)
  )
  expect_equal(back_pq$d[c(1L, 2L, 3L)], c(1.5, Inf, -Inf))

  back_csv <- readr::read_csv(
    csv_path,
    col_types = readr::cols(
      i = readr::col_integer(),
      d = readr::col_double(),
      l = readr::col_logical(),
      s = readr::col_character()
    ),
    na = "NA",
    progress = FALSE
  )
  expect_identical(back_csv$i, tricky$i)
  expect_identical(back_csv$l, tricky$l)
  expect_identical(back_csv$s[c(1L, 2L, 3L, 5L)], tricky$s[c(1L, 2L, 3L, 5L)])

  # Single-row, single-column tables in both formats + 0-col multi-row Parquet.
  one_cell <- tibble::tibble(x = 42L)
  m_1pq <- whep::write_table_checked(one_cell, file.path(root, "one.parquet"))
  m_1csv <- whep::write_table_checked(one_cell, file.path(root, "one.csv"))
  expect_identical(m_1pq$n_rows, 1L)
  expect_identical(m_1pq$n_cols, 1L)
  expect_identical(m_1csv$n_rows, 1L)

  zc_3r <- tibble::new_tibble(list(), nrow = 3L)
  m_zc <- whep::write_table_checked(zc_3r, file.path(root, "zc3.parquet"))
  expect_identical(m_zc$n_rows, 3L)
  expect_identical(m_zc$n_cols, 0L)

  # data.table, base data.frame, and restricted tibble inputs work without mutation.
  dt_in <- data.table::as.data.table(sample_table())
  dt_snap <- data.table::copy(dt_in)
  m_dt <- whep::write_table_checked(dt_in, file.path(root, "dt.parquet"))
  expect_identical(dt_in, dt_snap)
  expect_identical(m_dt$n_rows, 2L)

  df_in <- as.data.frame(sample_table())
  rownames(df_in) <- c("r1", "r2")
  m_df <- whep::write_table_checked(df_in, file.path(root, "df.parquet"))
  expect_identical(m_df$n_rows, 2L)

  r_in <- whep::whep_carry_access(
    sample_table(),
    tibble::tibble(data_access = "restricted")
  )
  m_r <- whep::write_table_checked(
    r_in,
    file.path(root, "restr.parquet"),
    sidecars = c("schema", "provenance")
  )
  expect_identical(m_r$n_rows, 2L)
  expect_true(file.exists(m_r$schema_path))
  expect_true(file.exists(m_r$provenance_path))
})

test_that("format resolution supports uppercase extensions, explicit overrides, and writer ellipsis", {
  root <- withr::local_tempdir()

  m_up_pq <- whep::write_table_checked(
    sample_table(),
    file.path(root, "UPPER.PARQUET")
  )
  expect_identical(m_up_pq$format, "parquet")

  m_up_csv <- whep::write_table_checked(
    sample_table(),
    file.path(root, "UPPER.CSV")
  )
  expect_identical(m_up_csv$format, "csv")

  # Explicit format overrides unknown or missing extension.
  no_ext <- file.path(root, "artifact_no_ext")
  m_exp <- whep::write_table_checked(
    sample_table(),
    no_ext,
    format = "parquet",
    compression = "gzip"
  )
  expect_identical(m_exp$format, "parquet")
  expect_identical(
    tibble::as_tibble(nanoparquet::read_parquet(no_ext)),
    sample_table()
  )

  dat_csv <- file.path(root, "artifact.dat")
  m_dat <- whep::write_table_checked(
    sample_table(),
    dat_csv,
    format = "csv",
    quote = "all"
  )
  expect_identical(m_dat$format, "csv")
  expect_match(readLines(dat_csv, n = 1L), '^"area_code"')

  # Invalid format aborts before creating missing parent directories.
  ghost_dir <- file.path(root, "never_created")
  expect_error(
    whep::write_table_checked(
      sample_table(),
      file.path(ghost_dir, "out.xlsx"),
      format = "xlsx"
    ),
    "must be one of"
  )
  expect_false(dir.exists(ghost_dir))
})

test_that("verification aborts on missing, empty, truncated, and schema-mismatched writes in both formats", {
  root <- withr::local_tempdir()

  # Seed valid Parquet and CSV targets to verify atomic preservation on failure.
  pq_path <- file.path(root, "target.parquet")
  csv_path <- file.path(root, "target.csv")
  whep::write_table_checked(sample_table(), pq_path)
  whep::write_table_checked(sample_table(), csv_path)
  pq_md5 <- unname(tools::md5sum(pq_path))
  csv_md5 <- unname(tools::md5sum(csv_path))

  # 1. Writer produces no file at all.
  testthat::with_mocked_bindings(
    .write_table_body = function(data, path, format, ...) invisible(path),
    {
      expect_error(
        whep::write_table_checked(sample_table(), pq_path),
        class = "whep_table_write_verify_error"
      )
      expect_error(
        whep::write_table_checked(sample_table(), csv_path),
        class = "whep_table_write_verify_error"
      )
    }
  )

  # 2. Writer produces a 0-byte file.
  testthat::with_mocked_bindings(
    .write_table_body = function(data, path, format, ...) {
      file.create(path)
      invisible(path)
    },
    {
      expect_error(
        whep::write_table_checked(sample_table(), pq_path),
        class = "whep_table_write_verify_error"
      )
      expect_error(
        whep::write_table_checked(sample_table(), csv_path),
        class = "whep_table_write_verify_error"
      )
    }
  )

  # 3. Writer produces a truncated table (1 row instead of 2) in Parquet and CSV.
  testthat::with_mocked_bindings(
    .write_table_body = function(data, path, format, ...) {
      trunc_df <- data[1L, , drop = FALSE]
      if (identical(format, "parquet")) {
        nanoparquet::write_parquet(trunc_df, path)
      } else {
        readr::write_csv(trunc_df, path)
      }
      invisible(path)
    },
    {
      expect_error(
        whep::write_table_checked(sample_table(), pq_path),
        class = "whep_table_write_verify_error"
      )
      expect_error(
        whep::write_table_checked(sample_table(), csv_path),
        class = "whep_table_write_verify_error"
      )
    }
  )

  # 4. Writer produces wrong column names in Parquet and CSV.
  testthat::with_mocked_bindings(
    .write_table_body = function(data, path, format, ...) {
      bad_cols <- dplyr::rename(data, wrong_col = "area_code")
      if (identical(format, "parquet")) {
        nanoparquet::write_parquet(bad_cols, path)
      } else {
        readr::write_csv(bad_cols, path)
      }
      invisible(path)
    },
    {
      expect_error(
        whep::write_table_checked(sample_table(), pq_path),
        class = "whep_table_write_verify_error"
      )
      expect_error(
        whep::write_table_checked(sample_table(), csv_path),
        class = "whep_table_write_verify_error"
      )
    }
  )

  # Previous artifacts remain byte-identical and zero temp files survive.
  expect_identical(unname(tools::md5sum(pq_path)), pq_md5)
  expect_identical(unname(tools::md5sum(csv_path)), csv_md5)
  expect_setequal(list.files(root), c("target.parquet", "target.csv"))

  # overwrite = FALSE also protects existing CSV files.
  expect_error(
    whep::write_table_checked(
      sample_table()[1L, ],
      csv_path,
      overwrite = FALSE
    ),
    class = "whep_table_write_exists_error"
  )
  expect_identical(unname(tools::md5sum(csv_path)), csv_md5)

  # Existing directory at target path aborts with replace_error and cleans temp.
  dir_target <- file.path(root, "occupied.parquet")
  dir.create(dir_target)
  expect_error(
    suppressWarnings(
      whep::write_table_checked(sample_table(), dir_target, overwrite = TRUE)
    ),
    class = "whep_table_write_replace_error"
  )
  expect_true(dir.exists(dir_target))
  expect_length(grep("whep-tmp", list.files(root), value = TRUE), 0L)
})

test_that("manifest and sidecars enforce determinism, schema vocabulary, and permissions", {
  root_a <- withr::local_tempdir()
  root_b <- withr::local_tempdir()
  path_a <- file.path(root_a, "same.parquet")
  path_b <- file.path(root_b, "same.parquet")

  # Manifest is returned invisibly and reconciles with on-disk bytes and MD5.
  man_a <- expect_invisible(
    whep::write_table_checked(
      sample_table(),
      path_a,
      sidecars = c("schema", "provenance")
    )
  )
  man_b <- whep::write_table_checked(
    sample_table(),
    path_b,
    sidecars = c("schema", "provenance")
  )
  expect_identical(
    names(man_a),
    c(
      "path",
      "format",
      "n_rows",
      "n_cols",
      "bytes",
      "md5",
      "schema_path",
      "provenance_path"
    )
  )
  expect_equal(man_a$bytes, as.numeric(file.size(path_a)))
  expect_identical(man_a$md5, unname(tools::md5sum(path_a)))

  # Provenance sidecar determinism: every field except written_at is identical.
  prov_a <- yaml::read_yaml(man_a$provenance_path)
  prov_b <- yaml::read_yaml(man_b$provenance_path)
  expect_identical(prov_a$format, "whep-table-provenance/1")
  expect_match(
    prov_a$written_at,
    "^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}Z$"
  )
  det_fields <- setdiff(names(prov_a), "written_at")
  expect_identical(prov_a[det_fields], prov_b[det_fields])

  # Schema sidecar format tag and ordered factor class handling.
  rich <- tibble::tibble(
    ord = ordered(c("low", "high"), levels = c("low", "high")),
    num = c(1, 2)
  )
  man_sc <- whep::write_table_checked(
    rich,
    file.path(root_a, "ord.parquet"),
    sidecars = c("schema", "schema")
  )
  expect_true(file.exists(man_sc$schema_path))
  expect_true(is.na(man_sc$provenance_path))
  sc <- yaml::read_yaml(man_sc$schema_path)
  expect_identical(sc$format, "whep-table-schema/1")
  expect_identical(sc$n_rows, 2L)
  expect_identical(purrr::map_chr(sc$columns, "type"), c("ordered", "double"))

  # Provenance-only sidecar leaves schema_path NA.
  man_pr <- whep::write_table_checked(
    sample_table(),
    file.path(root_a, "prov_only.csv"),
    sidecars = "provenance"
  )
  expect_true(is.na(man_pr$schema_path))
  expect_true(file.exists(man_pr$provenance_path))
  expect_identical(
    yaml::read_yaml(man_pr$provenance_path)$table_format,
    "csv"
  )

  # NULL sidecars aborts cleanly.
  expect_error(
    whep::write_table_checked(
      sample_table(),
      file.path(root_a, "null_sc.parquet"),
      sidecars = NULL
    )
  )

  # Read-only parent directory triggers whep_table_write_parent_error when OS enforces mode.
  ro_dir <- file.path(root_a, "readonly_dir")
  dir.create(ro_dir)
  Sys.chmod(ro_dir, mode = "0555")
  withr::defer(Sys.chmod(ro_dir, mode = "0755"))
  if (file.access(ro_dir, mode = 2) != 0) {
    expect_error(
      whep::write_table_checked(
        sample_table(),
        file.path(ro_dir, "blocked.parquet")
      ),
      class = "whep_table_write_parent_error"
    )
  }
})

test_that("parquet verification supports list columns", {
  root <- withr::local_tempdir()

  # T1: Parquet with list columns has nested schema nodes (list, element).
  nested <- tibble::tibble(
    id = 1:2,
    nums = list(c(1L, 2L), c(3L, 4L, 5L)),
    tags = list(c("a", "b"), "c")
  )
  pq_path <- file.path(root, "list_cols.parquet")
  man_pq <- whep::write_table_checked(nested, pq_path)
  expect_identical(man_pq$n_rows, 2L)
  expect_identical(man_pq$n_cols, 3L)
  back_pq <- tibble::as_tibble(nanoparquet::read_parquet(pq_path))
  expect_identical(names(back_pq), names(nested))
  expect_identical(nrow(back_pq), 2L)
})

test_that("csv verification preserves 1-column empty and whitespace rows", {
  root <- withr::local_tempdir()

  # T2: 1-column CSV with empty and whitespace-only strings must keep all rows.
  one_ws <- tibble::tibble(s = c("", "   ", "a", NA_character_))
  csv_path <- file.path(root, "empty_ws.csv")
  man_csv <- whep::write_table_checked(one_ws, csv_path)
  expect_identical(man_csv$n_rows, 4L)
  expect_identical(man_csv$n_cols, 1L)

  only_empty <- tibble::tibble(s = c("", "   "))
  csv_empty <- file.path(root, "only_empty.csv")
  man_empty <- whep::write_table_checked(only_empty, csv_empty)
  expect_identical(man_empty$n_rows, 2L)
})

test_that("write_table_checked validates scalar non-empty string path", {
  root <- withr::local_tempdir()

  # T3: Invalid path inputs abort with whep_table_write_input_error.
  bad_paths <- list(
    c(file.path(root, "a.parquet"), file.path(root, "b.parquet")),
    character(0),
    "",
    NA_character_,
    NULL,
    123
  )
  for (bp in bad_paths) {
    expect_error(
      whep::write_table_checked(sample_table(), bp),
      class = "whep_table_write_input_error"
    )
    expect_error(
      whep::write_table_checked(sample_table(), bp, format = "parquet"),
      class = "whep_table_write_input_error"
    )
  }
})

test_that("failed atomic replace removes temp file and reports truthfully", {
  root <- withr::local_tempdir()

  # T4: Failed replace must not falsely claim the deleted temp file still exists.
  dir_target <- file.path(root, "dir_target.parquet")
  dir.create(dir_target)
  cnd <- expect_error(
    suppressWarnings(
      whep::write_table_checked(sample_table(), dir_target, overwrite = TRUE)
    ),
    class = "whep_table_write_replace_error"
  )
  expect_length(grep("whep-tmp", list.files(root), value = TRUE), 0L)
  expect_false(grepl("still at", conditionMessage(cnd), fixed = TRUE))
})
