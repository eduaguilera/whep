# The code in this file is copied from https://github.com/rstudio/pins-r,
# mainly from file https://github.com/rstudio/pins-r/blob/main/R/board_url.R,
# as a temp workaround because of https://github.com/rstudio/pins-r/issues/873.
# Original copyright 2023, Posit, PBC
# Licensed under the Apache License, Version 2.0

# Upstream pins-r treated only status 200 exactly as a successful download
# (`status_code(req) <= 200`), so a server answering 201 (Created) or 206
# (Partial Content) — both real 2xx successes, e.g. a range-resumed
# download — fell through to the failure branch and raised
# `httr::stop_for_status()` on a request that had actually succeeded
# (whep#172).
.pins_is_success_status <- function(status) {
  if (is.null(status)) {
    return(FALSE)
  }
  if (!is.numeric(status)) {
    return(rep(FALSE, length(status)))
  }
  !is.na(status) & is.finite(status) & status >= 200L & status < 300L
}

.pins_valid_cache_entry <- function(cache) {
  if (!is.list(cache)) {
    return(NULL)
  }
  p <- cache$path
  ok_path <- is.character(p) &&
    length(p) == 1L &&
    !is.na(p) &&
    nzchar(p) &&
    fs::file_exists(p) &&
    !fs::is_dir(p)
  if (!ok_path) {
    return(NULL)
  }
  cache
}

.pins_http_download <- function(
  url,
  path_dir,
  path_file,
  ...,
  use_cache_on_failure = FALSE,
  headers = NULL,
  on_failure = NULL
) {
  cache_path <- fs::path(path_dir, "download-cache.yaml")
  cache <- .pins_valid_cache_entry(.pins_read_cache(cache_path)[[url]])

  if (!is.null(cache)) {
    if (!.pins_has_expired(cache$expires)) {
      rlang::signal("", "pins_cache_cached")
      return(cache$path)
    }

    headers <- c(
      headers,
      `If-Modified-Since` = .pins_http_date(cache$modified),
      `If-None-Match` = cache$etag
    )
  }

  path <- fs::path(path_dir, path_file)
  # only want to replace existing cache path if request is successful
  tmp_path <- tempfile()
  on.exit(unlink(tmp_path), add = TRUE)
  write_out <- httr::write_disk(tmp_path)

  req <- tryCatch(
    httr::GET(url, httr::add_headers(headers), ..., write_out),
    error = function(e) {
      if (!is.null(cache) && isTRUE(use_cache_on_failure)) {
        NULL
      } else {
        stop(e)
      }
    }
  )

  status <- if (is.null(req)) NA_integer_ else httr::status_code(req)

  if (is.null(req)) {
    cli::cli_warn(
      "Downloading '{path_file}' failed; falling back to cached version"
    )
    cache$path
  } else if (.pins_is_success_status(status)) {
    rlang::signal("", "pins_cache_downloaded")
    fs::dir_create(fs::path_dir(path))
    if (fs::file_exists(path)) {
      fs::file_chmod(path, "u+w")
    }
    fs::file_copy(tmp_path, path, overwrite = TRUE)
    fs::file_chmod(path, "u=r")

    info <- httr::cache_info(req)
    if (isTRUE(info$cacheable)) {
      .pins_update_cache(
        cache_path,
        url,
        list(
          expires = info$expires,
          etag = info$etag,
          modified = unclass(info$modified),
          path = path
        )
      )
    } else {
      cli::cli_alert("{.url {url}} is not cacheable")
    }

    path
  } else if (isTRUE(status == 304L) && !is.null(cache)) {
    rlang::signal("", "pins_cache_not_modified")
    cache$path
  } else {
    if (!is.null(cache) && isTRUE(use_cache_on_failure)) {
      cli::cli_warn(
        "Downloading '{path_file}' failed; falling back to cached version"
      )
      httr::warn_for_status(req)
      cache$path
    } else {
      if (is.null(on_failure)) {
        httr::stop_for_status(req)
      } else {
        on_failure(req)
      }
    }
  }
}

.pins_read_cache <- function(path) {
  if (dir.exists(path)) {
    cli::cli_abort("{.path {path}} is a directory, not a cache file.")
  }
  if (!file.exists(path)) {
    return(list())
  }
  res <- tryCatch(
    yaml::read_yaml(path, eval.expr = FALSE),
    error = function(e) {
      cli::cli_warn(
        "Ignoring unreadable pins cache {.path {path}}: {conditionMessage(e)}."
      )
      list()
    }
  )
  if (is.null(res)) {
    return(list())
  }
  if (!is.list(res)) {
    cli::cli_warn("Ignoring malformed pins cache {.path {path}}.")
    return(list())
  }
  res
}

.pins_update_cache <- function(path, key, value) {
  cache <- .pins_read_cache(path)
  cache[[key]] <- value
  .pins_write_yaml(cache, path)

  value
}

.pins_write_yaml <- function(x, path) {
  x <- .pins_to_utf8(x)
  fs::dir_create(fs::path_dir(path))
  tmp <- paste0(path, ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  yaml::write_yaml(x, tmp)
  if (file.rename(tmp, path)) {
    return(invisible(path))
  }
  if (file.exists(path)) {
    unlink(path)
  }
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Could not write cache file {.path {path}}.")
  }
  invisible(path)
}

# On Windows, yaml::write_yaml() crashes with Latin1 data
# https://github.com/viking/r-yaml/issues/90
.pins_to_utf8 <- function(x) {
  if (is.list(x)) {
    if (!is.null(names(x))) {
      names(x) <- enc2utf8(names(x))
    }
    lapply(x, .pins_to_utf8)
  } else if (is.character(x)) {
    enc2utf8(x)
  } else {
    x
  }
}

.pins_has_expired <- function(x) {
  if (
    is.null(x) ||
      length(x) != 1L ||
      (!is.numeric(x) && !inherits(x, "POSIXt")) ||
      is.na(x)
  ) {
    TRUE
  } else {
    unclass(Sys.time()) > as.numeric(x)
  }
}

.pins_http_date <- function(x = Sys.time(), tz = "UTC") {
  if (
    is.null(x) ||
      length(x) == 0L ||
      (!is.numeric(x) && !inherits(x, "POSIXt")) ||
      anyNA(x) ||
      any(!is.finite(as.numeric(x)))
  ) {
    return(NULL)
  }

  withr::local_locale(LC_TIME = "C")
  strftime(.POSIXct(x), "%a, %d %b %Y %H:%M:%S", tz = tz, usetz = TRUE)
}

.pins_cache_touch <- function(board, meta, time = Sys.time()) {
  dir <- if (is.list(meta) && is.list(meta$local)) meta$local$dir else NULL
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !nzchar(dir)) {
    cli::cli_abort("{.arg meta$local$dir} must be a single non-empty path.")
  }
  fs::dir_create(dir)
  path <- fs::path(dir, "data.txt")
  if (fs::file_exists(path)) {
    fs::file_chmod(path, "u+w")
    on.exit(fs::file_chmod(path, "u=r"), add = TRUE)
    fs::file_touch(path, access_time = time)
  } else {
    fs::file_create(path)
    fs::file_touch(path, access_time = time)
  }
}

.pins_http_utils_progress <- function(type = "down", size = 0) {
  if (.pins_show_progress(size = size)) {
    httr::progress(type = type)
  } else {
    NULL
  }
}

.pins_is_interactive <- function() {
  interactive()
}

.pins_show_progress <- function(size = 0) {
  if (is.character(size)) {
    size <- suppressWarnings(as.numeric(size))
  }

  large_file <- getOption("pins.progress.size", 10^7)
  is_large <- is.numeric(size) &&
    length(size) == 1L &&
    is.finite(size) &&
    is.numeric(large_file) &&
    length(large_file) == 1L &&
    is.finite(large_file) &&
    size > large_file
  identical(getOption("pins.progress", is_large), TRUE) &&
    .pins_is_interactive()
}
