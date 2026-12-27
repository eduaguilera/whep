# Offline consistency tests for inst/extdata/download_sources_manifest.csv
# and inst/scripts/download/download_*.R (Refs #344).
#
# `^inst/scripts$` is in .Rbuildignore, so the source-tree parity checks skip
# cleanly when running against a built tarball, while the manifest schema,
# field-integrity, and credential-hygiene checks run in every layout.

.dl_manifest_path <- function() {
  p <- system.file(
    "extdata",
    "download_sources_manifest.csv",
    package = "whep"
  )
  if (!nzchar(p) || !file.exists(p)) {
    p <- testthat::test_path(
      "..",
      "..",
      "inst",
      "extdata",
      "download_sources_manifest.csv"
    )
  }
  p
}

.read_dl_manifest <- function(path = .dl_manifest_path()) {
  readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = c("", "NA"),
    progress = FALSE,
    show_col_types = FALSE
  )
}

.secret_patterns <- function() {
  c(
    "https?://[^/\\s:@]+:[^/\\s@]+@",
    "gh[pousr]_[A-Za-z0-9]{20,}",
    "github_pat_[A-Za-z0-9_]{20,}",
    "AKIA[0-9A-Z]{16}",
    "AIza[0-9A-Za-z_-]{35}",
    "sk-[A-Za-z0-9]{20,}",
    "Bearer\\s+[A-Za-z0-9._-]{10,}",
    "BEGIN (RSA |EC |OPENSSH )?PRIVATE KEY",
    "(?i)[?&](api_key|access_token|secret|password|token)=[^&\\s]+"
  )
}

.has_secret_string <- function(text) {
  purrr::some(.secret_patterns(), \(pat) any(stringr::str_detect(text, pat)))
}

.dl_scripts_dir <- function() {
  testthat::test_path("..", "..", "inst", "scripts", "download")
}

.dl_repo_root <- function() {
  testthat::test_path("..", "..")
}

testthat::test_that("download_sources_manifest.csv schema and fields hold", {
  path <- .dl_manifest_path()
  testthat::expect_true(file.exists(path))

  manifest <- .read_dl_manifest(path)
  expected_cols <- c(
    "script",
    "dataset",
    "env_var",
    "source_url",
    "doi",
    "license",
    "license_url",
    "checksum_type",
    "checksum_value"
  )
  testthat::expect_identical(names(manifest), expected_cols)
  testthat::expect_gte(nrow(manifest), 22L)

  # Every (script, dataset) pair must be unique
  keys <- paste(manifest$script, manifest$dataset, sep = " :: ")
  testthat::expect_identical(anyDuplicated(keys), 0L)

  # Required non-empty fields
  for (col in c("script", "dataset", "source_url", "license")) {
    vals <- manifest[[col]]
    testthat::expect_false(
      anyNA(vals),
      info = paste("Unexpected NA in", col)
    )
    testthat::expect_true(
      all(nzchar(trimws(vals))),
      info = paste("Blank value in", col)
    )
  }

  # Script naming, URL, DOI, and env_var syntax invariants
  testthat::expect_true(all(stringr::str_detect(
    manifest$script,
    "^download_[a-z0-9_]+\\.R$"
  )))
  testthat::expect_true(all(stringr::str_detect(
    manifest$source_url,
    "^https?://\\S+$"
  )))

  non_na_env <- manifest$env_var[!is.na(manifest$env_var)]
  testthat::expect_true(all(stringr::str_detect(
    non_na_env,
    "^WHEP_[A-Z0-9_]+$"
  )))

  non_na_doi <- manifest$doi[!is.na(manifest$doi)]
  testthat::expect_true(all(stringr::str_detect(
    non_na_doi,
    "^10\\.[0-9]{4,9}/\\S+$"
  )))

  # Verified licences must carry an HTTP(S) URL; unverified ones must be NA
  is_unverified <- manifest$license == "unverified"
  verified_urls <- manifest$license_url[!is_unverified]
  testthat::expect_false(anyNA(verified_urls))
  testthat::expect_true(all(stringr::str_detect(
    verified_urls,
    "^https?://\\S+$"
  )))
  testthat::expect_true(all(is.na(manifest$license_url[is_unverified])))

  # Checksum columns must be paired and well-formed lowercase hex
  testthat::expect_identical(
    is.na(manifest$checksum_type),
    is.na(manifest$checksum_value)
  )
  has_cs <- !is.na(manifest$checksum_type)
  testthat::expect_true(any(has_cs))
  testthat::expect_true(all(
    manifest$checksum_type[has_cs] %in% c("md5", "sha256")
  ))

  md5_vals <- manifest$checksum_value[has_cs & manifest$checksum_type == "md5"]
  sha_vals <- manifest$checksum_value[
    has_cs & manifest$checksum_type == "sha256"
  ]
  testthat::expect_true(all(stringr::str_detect(md5_vals, "^[0-9a-f]{32}$")))
  testthat::expect_true(all(stringr::str_detect(sha_vals, "^[0-9a-f]{64}$")))
})

testthat::test_that("manifest passes pointblank column expectations", {
  testthat::skip_if_not_installed("pointblank")

  manifest <- .read_dl_manifest()
  pointblank::expect_col_exists(
    manifest,
    columns = c(
      "script",
      "dataset",
      "env_var",
      "source_url",
      "doi",
      "license",
      "license_url",
      "checksum_type",
      "checksum_value"
    )
  )
  pointblank::expect_col_vals_not_null(
    manifest,
    columns = c("script", "dataset", "source_url", "license")
  )
  pointblank::expect_col_vals_in_set(
    manifest,
    columns = "checksum_type",
    set = c("md5", "sha256", NA_character_)
  )
})

testthat::test_that("manifest contains no secret or credential strings", {
  raw_lines <- readLines(.dl_manifest_path(), warn = FALSE, encoding = "UTF-8")
  testthat::expect_false(.has_secret_string(raw_lines))

  # Exercise the negative detection branch on synthetic credential strings
  testthat::expect_true(.has_secret_string("https://user:pass@example.org/a"))
  testthat::expect_true(.has_secret_string("https://example.org/?api_key=abc"))
  testthat::expect_true(.has_secret_string("Authorization: Bearer abcdef12345"))
  testthat::expect_false(.has_secret_string("https://zenodo.org/records/1"))
})

testthat::test_that("manifest matches inst/scripts/download/ scripts 1-to-1", {
  dl_dir <- .dl_scripts_dir()
  testthat::skip_if_not(
    dir.exists(dl_dir),
    "inst/scripts/download/ is excluded from built package"
  )

  manifest <- .read_dl_manifest()
  scripts <- sort(list.files(dl_dir, pattern = "^download_.*\\.R$"))
  testthat::expect_gte(length(scripts), 22L)
  testthat::expect_identical(sort(unique(manifest$script)), scripts)

  # Every download script must carry a # Licence: header block <= 80 chars
  for (sc in scripts) {
    lines <- readLines(
      file.path(dl_dir, sc),
      warn = FALSE,
      encoding = "UTF-8"
    )
    lic_idx <- which(stringr::str_detect(lines, "^# Licence:"))
    testthat::expect_gte(
      length(lic_idx),
      1L,
      label = paste("Missing '# Licence:' header in", sc)
    )
    end_idx <- lic_idx[[1L]]
    while (
      end_idx < length(lines) &&
        stringr::str_detect(lines[[end_idx + 1L]], "^#\\s+\\S")
    ) {
      end_idx <- end_idx + 1L
    }
    block_lines <- lines[seq.int(lic_idx[[1L]], end_idx)]
    testthat::expect_true(
      all(nchar(block_lines) <= 80L),
      info = paste("Licence comment exceeds 80 chars in", sc)
    )
  }

  # Every recorded checksum and DOI must appear verbatim in its script
  # (download_image_gnm.R delegates checksum verification to R/image_gnm_runoff.R)
  gnm_reader <- file.path(.dl_repo_root(), "R", "image_gnm_runoff.R")
  gnm_txt <- if (file.exists(gnm_reader)) {
    paste(
      readLines(gnm_reader, warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
  } else {
    ""
  }

  for (i in seq_len(nrow(manifest))) {
    sc <- manifest$script[[i]]
    sc_txt <- paste(
      readLines(file.path(dl_dir, sc), warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
    haystack <- if (identical(sc, "download_image_gnm.R")) {
      paste(sc_txt, gnm_txt, sep = "\n")
    } else {
      sc_txt
    }

    cs <- manifest$checksum_value[[i]]
    if (!is.na(cs)) {
      testthat::expect_true(
        stringr::str_detect(haystack, stringr::fixed(cs)),
        info = paste("Checksum not found in", sc, ":", cs)
      )
    }

    doi <- manifest$doi[[i]]
    if (!is.na(doi)) {
      testthat::expect_true(
        stringr::str_detect(haystack, stringr::fixed(doi)),
        info = paste("DOI not found in", sc, ":", doi)
      )
    }
  }
})
