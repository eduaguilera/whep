#' Check access to restricted input datasets
#'
#' @description
#' Most inputs in [`whep_inputs`] are read from a public board. Some cannot be
#' public: licensed or confidential data, or data shared with the project
#' under an agreement. Those rows have `access == "restricted"` and are read
#' from a private board that each authorised person reaches with their own
#' credentials, so nobody shares a common secret (#1386).
#'
#' This function lists the restricted inputs registered in [`whep_inputs`]
#' and whether each is usable on this machine. It never returns or prints the
#' secret, the login or the full board address.
#'
#' @section Restricted access:
#' WHEP uses public data unless the caller explicitly chooses a restricted
#' option, and it never switches between the two on its own. A restricted
#' option is chosen in one of two ways:
#'
#' - by reading a restricted alias of [`whep_inputs`] with
#'   [whep_read_file()];
#' - by picking a `method =` or `source =` value that is labelled
#'   **restricted access** in the function's documentation. The default of
#'   such an argument is always a public option.
#'
#' Choosing a restricted option without working access aborts with an error
#' of class `whep_restricted_unavailable` (fields `input` and `reason`). It
#' says why access failed (`not_configured`, `unauthorised`, `unreachable` or
#' `missing`, when the board holds no such pin), how to set access up, and
#' which public input the registry's `public_alternative` column suggests
#' instead. That suggestion is advice only: nothing is read in its place.
#'
#' Data read from the restricted board carries a `data_access` column equal
#' to `"restricted"` (or, for a file path, a `data_access` attribute), so its
#' provenance stays visible downstream. Public inputs are returned unchanged.
#'
#' ## Configuring access
#'
#' Set these environment variables in `~/.Renviron` (not in a project
#' `.Renviron`, which would hide every other `WHEP_*` path):
#'
#' - `WHEP_RESTRICTED_BOARD`: the address of your copy of the restricted
#'   folder. Either your own WebDAV path,
#'   `https://saco.csic.es/remote.php/dav/files/<login>/<folder>/` (saco >
#'   Files > Settings shows the WebDAV address), or the share link you were
#'   sent, `https://saco.csic.es/s/<token>`, which is converted to its WebDAV
#'   form `https://saco.csic.es/public.php/dav/files/<token>/`.
#' - `WHEP_RESTRICTED_SECRET`: for your own path, an app password (saco >
#'   Personal settings > Security > Create new app password); for a share
#'   link, the share's password.
#' - `WHEP_RESTRICTED_USER` (optional): your login. It is taken from the
#'   WebDAV path when unset, and is `anonymous` for a share link.
#'
#' Requests carry `Authorization: Basic` and `X-Requested-With:
#' XMLHttpRequest`; Nextcloud refuses share-link WebDAV without the latter.
#' Credentials are read from the environment for each read or access check
#' and never
#' stored in any returned object or message.
#'
#' ## Republishing restricted data
#'
#' Data read from the restricted board carries the attribute
#' `whep_access = "restricted"` and, for tables, the S3 class
#' `whep_restricted_tbl` (or `whep_restricted_dt` for `data.table`) alongside
#' the `data_access = "restricted"` column. Pin upload code calls
#' [whep_assert_publishable()] before writing, which refuses any object
#' carrying restricted provenance.
#'
#' Restricted provenance propagates automatically through supported derived-data
#' operations, even when `data_access` is dropped:
#'
#' - `dplyr` row/column verbs (`filter`, `mutate`, `transmute`, `select`,
#'   `rename`, `rename_with`, `relocate`, `arrange`, `slice*`, `distinct`,
#'   `count`, `tally`), grouping (`group_by`, `ungroup`, `rowwise`) and
#'   aggregations (`summarise` / `summarize`, `reframe`);
#' - `dplyr` joins and set operations when the restricted table is on the
#'   left-hand side, or on the right-hand side while its `data_access` column
#'   is retained;
#' - `dplyr::bind_rows()` / `dplyr::bind_cols()` when the restricted table is
#'   first or retains `data_access`, and `vctrs::vec_rbind()` in any order;
#' - `tidyr` reshaping verbs (`pivot_wider`, `pivot_longer`, `complete`,
#'   `expand`, `nest`, `unnest`, `drop_na`, `fill`, `replace_na`, `separate`,
#'   `unite`);
#' - base subsetting and renaming (`[`, `[<-`, `[[<-`, `$<-`, `names<-`),
#'   `as.data.frame()`, `tibble::as_tibble()`, `data.table::as.data.table()`,
#'   `data.table` subsetting/aggregation and RDS round-trips (`saveRDS()` /
#'   `readRDS()`, including through `inst/scripts/prepare_upload.R`).
#'
#' For operations where R's single-argument S3 dispatch cannot inspect a
#' right-hand-side restricted input whose `data_access` column was already
#' dropped (such as `dplyr::left_join(public, restricted_summary)`,
#' `dplyr::bind_rows(public, restricted_summary)`, `dplyr::semi_join(public,
#' restricted)`, `data.table` right-joins, non-generic transforms, or reading
#' back plain CSV/Parquet files without a `data_access` column), call
#' [whep_carry_access()] to carry provenance from the inputs onto the result.
#'
#' Public inputs are returned unmarked for zero overhead, so absence of a
#' restricted mark means provenance is `"unknown"` (see [whep_data_access()]),
#' not verified public provenance.
#'
#' ## Offering a restricted option (for package authors)
#'
#' A function argument that offers a restricted option must:
#'
#' - keep a public option as its default;
#' - label the restricted value in its `@param` with the phrase from
#'   `.restricted_label()`, written as an inline roxygen R expression, which
#'   renders as "(**restricted access**, see [whep_data_access_status()])";
#' - inherit this section with
#'   `@inheritSection whep_data_access_status Restricted access`;
#' - validate the argument with `.arg_match_access()`, whose error names the
#'   restricted values as such;
#' - read the data through [whep_read_file()], which aborts when access fails
#'   and records `data_access`;
#' - record the chosen method in a `method_<quantity>` column, as for any
#'   other method choice.
#'
#' @param check If `TRUE`, the default, contact the board to verify that it
#'   answers, accepts the credentials and holds each input. If `FALSE`, only
#'   report whether the environment variables are set.
#'
#' @returns A tibble with one row per restricted input in [`whep_inputs`],
#'   or one row with `input = NA` describing the board itself when none is
#'   registered. Columns:
#'   - `input`: the restricted alias.
#'   - `public_alternative`: the public alias suggested instead, or `NA`.
#'   - `configured`: whether `WHEP_RESTRICTED_BOARD` and
#'     `WHEP_RESTRICTED_SECRET` are set.
#'   - `credential_type`: `"account"` (own WebDAV path), `"share_link"`, or
#'     `NA` when not configured.
#'   - `host`: the board's host name, or `NA`.
#'   - `status`: `"available"`, `"not_configured"`, `"not_checked"`,
#'     `"unauthorised"`, `"unreachable"` or `"missing"`.
#'
#' @export
#'
#' @examples
#' whep_data_access_status(check = FALSE)
whep_data_access_status <- function(check = TRUE) {
  creds <- .restricted_credentials()
  restricted <- .whep_registry() |>
    dplyr::filter(.data$access == "restricted")

  inputs <- if (nrow(restricted) == 0L) {
    tibble::tibble(input = NA_character_, public_alternative = NA_character_)
  } else {
    tibble::tibble(
      input = restricted$alias,
      public_alternative = restricted$public_alternative
    )
  }

  inputs |>
    dplyr::mutate(
      configured = !is.null(creds),
      credential_type = creds$type %||% NA_character_,
      host = .url_host(creds$base),
      status = purrr::map_chr(
        .data$input,
        \(alias) .access_status(alias, restricted, creds, check)
      )
    )
}

#' Refuse to publish restricted data
#'
#' @description
#' Abort if `data` carries restricted-input provenance, so it cannot be
#' uploaded as a public pin. Data counts as restricted when it carries a
#' restricted table class (`whep_restricted_tbl` / `whep_restricted_dt`), a
#' `whep_access` or `data_access` attribute equal to `"restricted"`, a
#' `data_access` (or join-suffixed `data_access.*`) column holding
#' `"restricted"`, or a nested/listed element carrying any of those marks.
#' Pin upload scripts (`inst/scripts/prepare_upload.R`) call it before writing.
#'
#' Passing this guard means no restricted provenance was detected; it does not
#' certify unmarked data as verified public provenance (see
#' [whep_data_access()]).
#'
#' @inheritSection whep_data_access_status Restricted access
#'
#' @param data The object about to be published.
#'
#' @returns `data`, invisibly, when it carries no restricted mark. Otherwise
#'   an error of class `whep_restricted_publish`.
#'
#' @export
#'
#' @examples
#' public <- tibble::tibble(x = 1:3)
#' whep_assert_publishable(public)
#'
#' restricted <- tibble::tibble(x = 1:3, data_access = "restricted")
#' try(whep_assert_publishable(restricted))
whep_assert_publishable <- function(data) {
  if (.has_restricted_access(data)) {
    cli::cli_abort(
      c(
        "Refusing to publish data derived from restricted input.",
        x = "Restricted inputs are licensed or confidential and must not be
             republished as a public pin.",
        i = "Publish only data that no restricted input fed."
      ),
      class = "whep_restricted_publish"
    )
  }

  invisible(data)
}

#' Report the recorded access provenance of an object
#'
#' @description
#' Inspects `data` for restricted-input provenance. Returns `"restricted"` when
#' any restricted class, attribute, `data_access` column or nested restricted
#' element is present, and `"unknown"` otherwise.
#'
#' Public inputs from [whep_read_file()] are returned unmarked so public
#' pipelines incur zero overhead; accordingly, an unmarked object is reported
#' as `"unknown"` rather than silently claimed to be verified `"public"`
#' provenance.
#'
#' @param data Any R object, typically a tibble, `data.table`, list or file
#'   path.
#'
#' @returns A length-one character vector: `"restricted"` or `"unknown"`.
#'
#' @export
#'
#' @examples
#' whep_data_access(tibble::tibble(x = 1:3))
#' whep_data_access(tibble::tibble(x = 1:3, data_access = "restricted"))
whep_data_access <- function(data) {
  if (.has_restricted_access(data)) "restricted" else "unknown"
}

#' Carry restricted-input provenance onto a derived object
#'
#' @description
#' Propagates restricted provenance from `data` and any upstream inputs in
#' `...` onto `data`. If none of the objects carries restricted provenance,
#' `data` is returned completely unchanged.
#'
#' Use this at multi-input or non-generic boundaries where R's single-argument
#' S3 dispatch cannot inspect a right-hand-side restricted table whose
#' `data_access` column was already dropped (for example
#' `dplyr::left_join(public, restricted_summary) |> whep_carry_access(public, restricted_summary)`
#' or `dplyr::bind_rows(public, restricted_summary) |> whep_carry_access(public, restricted_summary)`),
#' or to upgrade a manually marked tibble so downstream aggregations preserve
#' its provenance.
#'
#' @param data The derived object to return.
#' @param ... Optional upstream objects that contributed to `data`.
#'
#' @returns `data`, marked as restricted (class `whep_restricted_tbl` /
#'   `whep_restricted_dt` and attribute `whep_access = "restricted"`, without
#'   adding columns) if `data` or any object in `...` is restricted; otherwise
#'   `data` unchanged.
#'
#' @export
#'
#' @examples
#' public <- tibble::tibble(year = 2001:2002, k = c(10, 20))
#' restricted <- whep_carry_access(
#'   tibble::tibble(year = 2001:2002, value = c(1, 2), data_access = "restricted")
#' )
#' agg <- dplyr::summarise(restricted, value = sum(value), .by = year)
#' joined <- dplyr::left_join(public, agg, by = "year") |>
#'   whep_carry_access(public, agg)
#' whep_data_access(joined)
whep_carry_access <- function(data, ...) {
  if (.is_marked_restricted_df(data)) {
    return(data)
  }
  if (.has_restricted_access(data)) {
    return(.mark_restricted_derived(data))
  }
  n_dots <- ...length()
  if (n_dots > 0L) {
    for (i in seq_len(n_dots)) {
      if (.has_restricted_access(...elt(i))) {
        return(.mark_restricted_derived(data))
      }
    }
  }
  data
}

# -- Labelling restricted options ----------------------------------------------

# The phrase every restricted argument value or method carries in its docs.
# Use it inline in roxygen, so the wording cannot drift between functions.
.restricted_label <- function() {
  "(**restricted access**, see [whep_data_access_status()])"
}

# `rlang::arg_match()` for an argument offering restricted options. A wrong
# value aborts listing which of the valid values need restricted access, so
# the error tells the caller what each choice implies.
.arg_match_access <- function(
  arg,
  values,
  restricted,
  error_arg = rlang::caller_arg(arg),
  error_call = rlang::caller_env()
) {
  rlang::try_fetch(
    rlang::arg_match(
      arg,
      values,
      error_arg = error_arg,
      error_call = error_call
    ),
    error = function(e) {
      cli::cli_abort(
        c(
          "Invalid {.arg {error_arg}}.",
          i = "Restricted access: {.val {intersect(values, restricted)}}.
               Public: {.val {setdiff(values, restricted)}}."
        ),
        parent = e,
        call = error_call
      )
    }
  )
}

# -- Credentials ---------------------------------------------------------------

# NULL when restricted access is not configured. The secret lives only in the
# returned list, which never leaves this file's helpers.
.restricted_credentials <- function() {
  base <- Sys.getenv("WHEP_RESTRICTED_BOARD")
  secret <- Sys.getenv("WHEP_RESTRICTED_SECRET")
  if (!nzchar(base) || !nzchar(secret)) {
    return(NULL)
  }

  share <- .share_link_dav(base)
  type <- if (is.null(share)) "account" else "share_link"
  base <- .with_trailing_slash(share %||% base)
  user <- Sys.getenv("WHEP_RESTRICTED_USER")
  if (!nzchar(user)) {
    user <- if (type == "share_link") "anonymous" else .dav_login(base)
  }
  if (is.na(user)) {
    return(NULL)
  }

  list(base = base, user = user, secret = secret, type = type)
}

# A share link `https://host/s/<token>` (or `/index.php/s/<token>`) becomes its
# public WebDAV root; a link already in that form is kept as such. NULL for an
# account's own WebDAV path.
.share_link_dav <- function(base) {
  link <- stringr::str_match(
    base,
    "^(https?://[^/]+)/(?:index\\.php/)?s/([A-Za-z0-9]+)/?$"
  )
  if (!is.na(link[1, 1])) {
    return(paste0(link[1, 2], "/public.php/dav/files/", link[1, 3], "/"))
  }
  if (stringr::str_detect(base, "/public\\.php/dav/files/")) {
    return(base)
  }
  NULL
}

.dav_login <- function(base) {
  login <- stringr::str_match(base, "/remote\\.php/dav/files/([^/]+)/")[1, 2]
  if (is.na(login)) NA_character_ else utils::URLdecode(login)
}

.with_trailing_slash <- function(url) {
  if (stringr::str_ends(url, "/")) url else paste0(url, "/")
}

.url_host <- function(url) {
  if (is.null(url)) NA_character_ else httr::parse_url(url)$hostname
}

.restricted_headers <- function(creds) {
  token <- paste0(creds$user, ":", creds$secret) |>
    charToRaw() |>
    jsonlite::base64_enc() |>
    stringr::str_remove_all("\\s")

  c(
    Authorization = paste("Basic", token),
    `X-Requested-With` = "XMLHttpRequest"
  )
}

# -- Resolving a restricted row ------------------------------------------------

.is_restricted <- function(file_info) {
  isTRUE(file_info$access == "restricted")
}

# Where a registry row is read from: list(file_info, board, data_access).
# A public row keeps `board = NULL` and `data_access = NULL`, so its output is
# unchanged. A restricted row was chosen explicitly, so failing access aborts:
# there is no fallback.
.resolve_access <- function(file_info) {
  file_info <- c(.validate_registry(tibble::as_tibble(file_info)))
  if (!.is_restricted(file_info)) {
    return(list(file_info = file_info, board = NULL, data_access = NULL))
  }

  opened <- .open_restricted_board(file_info, .restricted_credentials())
  if (is.null(opened$board)) {
    .abort_restricted_unavailable(file_info, opened$reason)
  }

  list(file_info = file_info, board = opened$board, data_access = "restricted")
}

# list(board, reason): the board when it can be used, otherwise why not.
.open_restricted_board <- function(file_info, creds) {
  if (is.null(creds)) {
    return(list(board = NULL, reason = "not_configured"))
  }

  url <- .restricted_board_url(file_info$board_url, creds$base)
  headers <- .restricted_headers(creds)
  status <- .probe_restricted(url, headers, "GET")
  if (status != "available") {
    return(list(board = NULL, reason = status))
  }

  tryCatch(
    {
      board <- .build_board_with_progress(url, headers)
      if (!file_info$alias %in% pins::pin_list(board)) {
        list(board = NULL, reason = "missing")
      } else {
        list(board = board, reason = NULL)
      }
    },
    error = function(e) {
      list(board = NULL, reason = .restricted_error_reason(e))
    }
  )
}

# One row of `whep_data_access_status()`. `alias` is NA for the board-level
# row reported when no restricted input is registered.
.access_status <- function(alias, restricted, creds, check) {
  if (is.null(creds)) {
    return("not_configured")
  }
  if (!check) {
    return("not_checked")
  }
  if (is.na(alias)) {
    return(.probe_restricted(
      creds$base,
      .restricted_headers(creds),
      "PROPFIND"
    ))
  }

  file_info <- .fetch_file_info(alias, restricted)
  opened <- .open_restricted_board(file_info, creds)
  if (is.null(opened$board)) opened$reason else "available"
}

# Restricted rows store a path relative to the restricted board root, so no
# personal address ever enters the registry.
.restricted_board_url <- function(board_url, base) {
  if (
    length(board_url) != 1L ||
      is.na(board_url) ||
      !.valid_restricted_path(board_url)
  ) {
    cli::cli_abort(
      c(
        "A restricted registry row must store a {.val restricted:} path.",
        i = "Got {.val {board_url}}; expected e.g.
             {.val restricted:<folder>/_pins.yaml}."
      ),
      class = "whep_registry_error"
    )
  }

  path <- board_url |>
    stringr::str_remove("^restricted:") |>
    stringr::str_remove("^/+")
  paste0(base, path)
}

.probe_restricted <- function(url, headers, verb) {
  if (verb == "PROPFIND") {
    headers <- c(headers, Depth = "0")
  }
  # A fresh handle, so no session cookie from an earlier request to the host
  # can stand in for these credentials: httr pools one handle per host, and
  # Nextcloud answers a valid session cookie even when the password is wrong.
  response <- tryCatch(
    httr::VERB(
      verb,
      url,
      httr::add_headers(.headers = headers),
      httr::timeout(10),
      handle = httr::handle(url)
    ),
    error = function(e) NULL
  )
  if (is.null(response)) {
    return("unreachable")
  }
  .status_from_code(httr::status_code(response))
}

.status_from_code <- function(code) {
  if (code < 300) {
    "available"
  } else if (code %in% c(401L, 403L)) {
    "unauthorised"
  } else if (code == 404L) {
    "missing"
  } else {
    "unreachable"
  }
}

.abort_restricted_unavailable <- function(file_info, reason) {
  alias <- file_info$alias
  alternative <- file_info$public_alternative %||% NA_character_

  cli::cli_abort(
    c(
      "{.val {alias}} needs restricted access, which is not available here.",
      x = .restricted_reason(reason),
      .restricted_setup_help(),
      .alternative_hint(alternative)
    ),
    class = "whep_restricted_unavailable",
    input = alias,
    reason = reason,
    public_alternative = alternative
  )
}

.alternative_hint <- function(alternative) {
  if (is.na(alternative)) {
    return(c(i = "No public alternative is registered for this input."))
  }
  c(
    i = paste0(
      "Public alternative you can use instead: ",
      "{.val {alternative}} (read it explicitly using the same registry). ",
      "It is a different dataset, so results can differ."
    )
  )
}

.restricted_reason <- function(reason) {
  switch(
    reason,
    not_configured = "Restricted access is not configured:
      {.envvar WHEP_RESTRICTED_BOARD} or {.envvar WHEP_RESTRICTED_SECRET} is
      unset, or no login could be derived for the board.",
    unauthorised = "The restricted board refused the credentials (wrong
      secret, expired app password, or no access to the folder).",
    unreachable = "The restricted board or input could not be read.",
    missing = "The restricted board does not hold this input, or the folder
      address is wrong.",
    "Unknown reason {.val {reason}}."
  )
}

.restricted_setup_help <- function() {
  c(
    i = "Ask the project for access to the restricted-datasets folder, then
         set in {.file ~/.Renviron}:",
    " " = "{.envvar WHEP_RESTRICTED_BOARD}: your WebDAV path to it
           ({.code https://saco.csic.es/remote.php/dav/files/<login>/<folder>/})
           or the share link you were sent
           ({.code https://saco.csic.es/s/<token>}).",
    " " = "{.envvar WHEP_RESTRICTED_SECRET}: an app password, or the share's
           password.",
    " " = "{.envvar WHEP_RESTRICTED_USER} (optional): your login.",
    i = "Check with {.run whep::whep_data_access_status()}."
  )
}

# Mark data read from the restricted board: a `data_access` column on tables
# (an attribute on a returned path), a `whep_access` attribute, and a
# restricted S3 class on tables so derived operations preserve provenance
# (#1615). Public inputs are left untouched.
.mark_access <- function(x, data_access) {
  if (is.null(data_access)) {
    return(x)
  }

  is_restricted <- .attr_has_restricted(data_access)
  if (data.table::is.data.table(x)) {
    data.table::set(x, j = "data_access", value = rep(data_access, nrow(x)))
    data.table::setattr(x, "whep_access", data_access)
    if (is_restricted) {
      data.table::setattr(
        x,
        "class",
        unique(c("whep_restricted_dt", class(x)))
      )
    }
  } else if (is.data.frame(x)) {
    x$data_access <- rep(data_access, nrow(x))
    attr(x, "whep_access") <- data_access
    if (is_restricted) {
      class(x) <- unique(c("whep_restricted_tbl", class(x)))
    }
  } else {
    attr(x, "data_access") <- data_access
    attr(x, "whep_access") <- data_access
  }
  x
}

.is_marked_restricted_df <- function(x) {
  if (!is.data.frame(x)) {
    return(FALSE)
  }
  if (!identical(attr(x, "whep_access", exact = TRUE), "restricted")) {
    return(FALSE)
  }
  cls <- class(x)
  if (data.table::is.data.table(x)) {
    identical(cls[[1L]], "whep_restricted_dt")
  } else {
    identical(cls[[1L]], "whep_restricted_tbl")
  }
}

.has_restricted_access <- function(x) {
  if (is.null(x)) {
    return(FALSE)
  }
  if (
    is.object(x) && inherits(x, c("whep_restricted_tbl", "whep_restricted_dt"))
  ) {
    return(TRUE)
  }
  wa <- attr(x, "whep_access", exact = TRUE)
  if (!is.null(wa) && .attr_has_restricted(wa)) {
    return(TRUE)
  }
  da <- attr(x, "data_access", exact = TRUE)
  if (!is.null(da) && .attr_has_restricted(da)) {
    return(TRUE)
  }
  if (is.data.frame(x)) {
    return(.df_has_restricted_col(x) || .df_has_restricted_list(x))
  }
  if (is.list(x)) {
    if (is.object(x) && inherits(x, c("sfc", "sfg", "POSIXlt"))) {
      return(FALSE)
    }
    for (i in seq_along(x)) {
      el <- .subset2(x, i)
      if (!is.null(el) && (is.list(el) || !is.null(attributes(el)))) {
        if (.has_restricted_access(el)) {
          return(TRUE)
        }
      }
    }
  }
  FALSE
}

.attr_has_restricted <- function(val) {
  if (is.null(val)) {
    return(FALSE)
  }
  if (is.character(val)) {
    if (is.object(val)) {
      val <- as.character(val)
    }
    n <- length(val)
    if (n == 0L) {
      return(FALSE)
    }
    v1 <- val[[1L]]
    if (!is.na(v1) && v1 == "restricted") {
      return(TRUE)
    }
    if (n == 1L) {
      return(FALSE)
    }
    return(data.table::chmatch("restricted", val, nomatch = 0L) > 0L)
  }
  if (is.factor(val)) {
    lvl <- match("restricted", levels(val))
    if (is.na(lvl)) {
      return(FALSE)
    }
    return(!is.na(match(lvl, unclass(val))))
  }
  if (is.list(val)) {
    for (i in seq_along(val)) {
      if (.attr_has_restricted(.subset2(val, i))) {
        return(TRUE)
      }
    }
    return(FALSE)
  }
  if (!is.atomic(val)) {
    return(FALSE)
  }
  if (
    !is.object(val) &&
      (is.numeric(val) || is.logical(val) || is.raw(val) || is.complex(val))
  ) {
    return(FALSE)
  }
  any(as.character(val) == "restricted", na.rm = TRUE)
}

.df_has_restricted_col <- function(df) {
  nms <- names(df)
  if (length(nms) == 0L || !any(startsWith(nms, "data_access"), na.rm = TRUE)) {
    return(FALSE)
  }
  for (i in seq_along(nms)) {
    nm <- nms[[i]]
    if (!is.na(nm) && (nm == "data_access" || startsWith(nm, "data_access."))) {
      if (.attr_has_restricted(.subset2(df, i))) {
        return(TRUE)
      }
    }
  }
  FALSE
}

.df_has_restricted_list <- function(df) {
  for (i in seq_along(df)) {
    col <- .subset2(df, i)
    if (is.list(col) && .has_restricted_access(col)) {
      return(TRUE)
    }
  }
  FALSE
}

.mark_restricted_derived <- function(x) {
  if (data.table::is.data.table(x)) {
    if (
      identical(class(x)[[1L]], "whep_restricted_dt") &&
        identical(attr(x, "whep_access", exact = TRUE), "restricted")
    ) {
      return(x)
    }
    out <- data.table::copy(x)
    data.table::setattr(out, "whep_access", "restricted")
    data.table::setattr(
      out,
      "class",
      unique(c("whep_restricted_dt", class(out)))
    )
    return(out)
  }
  if (is.data.frame(x)) {
    return(.wrap_restricted_df(x))
  }
  attr(x, "data_access") <- "restricted"
  attr(x, "whep_access") <- "restricted"
  x
}

.wrap_restricted_df <- function(x) {
  if (!is.data.frame(x)) {
    return(x)
  }
  if (data.table::is.data.table(x)) {
    data.table::setattr(x, "whep_access", "restricted")
    data.table::setattr(x, "class", unique(c("whep_restricted_dt", class(x))))
    return(x)
  }
  if (
    identical(class(x)[[1L]], "whep_restricted_tbl") &&
      identical(attr(x, "whep_access", exact = TRUE), "restricted")
  ) {
    return(x)
  }
  attr(x, "whep_access") <- "restricted"
  class(x) <- unique(c("whep_restricted_tbl", class(x)))
  x
}

.strip_restricted_class <- function(x) {
  if (data.table::is.data.table(x)) {
    out <- data.table::copy(x)
    data.table::setattr(
      out,
      "class",
      setdiff(class(out), c("whep_restricted_dt", "whep_restricted_tbl"))
    )
    data.table::setattr(out, "whep_access", NULL)
    return(out)
  }
  class(x) <- setdiff(class(x), c("whep_restricted_tbl", "whep_restricted_dt"))
  attr(x, "whep_access") <- NULL
  x
}

.check_registry_access <- function(registry, source) {
  if (rlang::has_name(registry, "access")) {
    access <- registry$access
    if (
      !is.character(access) ||
        anyNA(access) ||
        any(!access %in% c("public", "restricted"))
    ) {
      .abort_registry(
        "The registry {.field access} must be {.val public} or {.val restricted}.",
        source
      )
    }
  }
  if (rlang::has_name(registry, "public_alternative")) {
    alternative <- registry$public_alternative
    if (!is.character(alternative) && !all(is.na(alternative))) {
      .abort_registry(
        "The registry {.field public_alternative} must be text.",
        source
      )
    }
  }
}

.valid_restricted_path <- function(board_url) {
  path <- board_url |>
    stringr::str_remove("^restricted:") |>
    utils::URLdecode()
  stringr::str_detect(
    board_url,
    "^restricted:(?:[^/?#\\s]+/)*_pins\\.yaml$"
  ) &
    !stringr::str_detect(path, "(^|/)\\.{1,2}(/|$)|\\\\|[?#]")
}


# Preserve useful HTTP classifications without exposing private URLs or the
# transport error's message. The initial fresh probe handles ordinary auth
# rejection; metadata and data requests can fail independently afterwards.
.restricted_error_reason <- function(error) {
  if (
    inherits(
      error,
      c("http_401", "http_403", "httr2_http_401", "httr2_http_403")
    )
  ) {
    "unauthorised"
  } else if (inherits(error, c("http_404", "httr2_http_404"))) {
    "missing"
  } else {
    "unreachable"
  }
}

# -- Restricted provenance S3 methods (#1615) ----------------------------------
# nolint start: object_length_linter, object_name_linter.

#' @export
#' @noRd
`[.whep_restricted_tbl` <- function(x, ...) {
  out <- NextMethod()
  if (is.data.frame(out)) .wrap_restricted_df(out) else out
}

#' @export
#' @noRd
`[<-.whep_restricted_tbl` <- function(x, ..., value) {
  .wrap_restricted_df(NextMethod())
}

#' @export
#' @noRd
`[[<-.whep_restricted_tbl` <- function(x, ..., value) {
  .wrap_restricted_df(NextMethod())
}

#' @export
#' @noRd
`$<-.whep_restricted_tbl` <- function(x, name, value) {
  .wrap_restricted_df(NextMethod())
}

#' @export
#' @noRd
`names<-.whep_restricted_tbl` <- function(x, value) {
  .wrap_restricted_df(NextMethod())
}

#' @export
#' @noRd
as.data.frame.whep_restricted_tbl <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  out <- as.data.frame(
    .strip_restricted_class(x),
    row.names = row.names,
    optional = optional,
    ...
  )
  attr(out, "whep_access") <- "restricted"
  out
}

#' @export
#' @noRd
as.data.frame.whep_restricted_dt <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  out <- as.data.frame(
    .strip_restricted_class(x),
    row.names = row.names,
    optional = optional,
    ...
  )
  attr(out, "whep_access") <- "restricted"
  out
}

#' @exportS3Method tibble::as_tibble
#' @noRd
as_tibble.whep_restricted_tbl <- function(x, ...) {
  .wrap_restricted_df(tibble::as_tibble(.strip_restricted_class(x), ...))
}

#' @exportS3Method tibble::as_tibble
#' @noRd
as_tibble.whep_restricted_dt <- function(x, ...) {
  .wrap_restricted_df(tibble::as_tibble(.strip_restricted_class(x), ...))
}

#' @exportS3Method data.table::as.data.table
#' @noRd
as.data.table.whep_restricted_tbl <- function(x, keep.rownames = FALSE, ...) {
  .wrap_restricted_df(
    data.table::as.data.table(
      .strip_restricted_class(x),
      keep.rownames = keep.rownames,
      ...
    )
  )
}

#' @exportS3Method dplyr::dplyr_reconstruct
#' @noRd
dplyr_reconstruct.whep_restricted_tbl <- function(data, template) {
  .wrap_restricted_df(
    dplyr::dplyr_reconstruct(data, .strip_restricted_class(template))
  )
}

#' @exportS3Method dplyr::dplyr_row_slice
#' @noRd
dplyr_row_slice.whep_restricted_tbl <- function(data, i, ...) {
  .wrap_restricted_df(
    dplyr::dplyr_row_slice(.strip_restricted_class(data), i, ...)
  )
}

#' @exportS3Method dplyr::dplyr_col_modify
#' @noRd
dplyr_col_modify.whep_restricted_tbl <- function(data, cols) {
  .wrap_restricted_df(
    dplyr::dplyr_col_modify(.strip_restricted_class(data), cols)
  )
}

#' @exportS3Method dplyr::summarise
#' @noRd
summarise.whep_restricted_tbl <- function(
  .data,
  ...,
  .by = NULL,
  .groups = NULL
) {
  .wrap_restricted_df(
    dplyr::summarise(
      .strip_restricted_class(.data),
      ...,
      .by = {{ .by }},
      .groups = .groups
    )
  )
}

#' @exportS3Method dplyr::reframe
#' @noRd
reframe.whep_restricted_tbl <- function(.data, ..., .by = NULL) {
  .wrap_restricted_df(
    dplyr::reframe(.strip_restricted_class(.data), ..., .by = {{ .by }})
  )
}

#' @exportS3Method dplyr::group_by
#' @noRd
group_by.whep_restricted_tbl <- function(
  .data,
  ...,
  .add = FALSE,
  .drop = dplyr::group_by_drop_default(.data)
) {
  .wrap_restricted_df(
    dplyr::group_by(
      .strip_restricted_class(.data),
      ...,
      .add = .add,
      .drop = .drop
    )
  )
}

#' @exportS3Method dplyr::ungroup
#' @noRd
ungroup.whep_restricted_tbl <- function(x, ...) {
  .wrap_restricted_df(dplyr::ungroup(.strip_restricted_class(x), ...))
}

#' @exportS3Method dplyr::rowwise
#' @noRd
rowwise.whep_restricted_tbl <- function(data, ...) {
  .wrap_restricted_df(dplyr::rowwise(.strip_restricted_class(data), ...))
}

#' @exportS3Method dplyr::dplyr_reconstruct
#' @noRd
dplyr_reconstruct.whep_restricted_dt <- function(data, template) {
  .wrap_restricted_df(
    dplyr::dplyr_reconstruct(data, .strip_restricted_class(template))
  )
}

#' @exportS3Method dplyr::dplyr_row_slice
#' @noRd
dplyr_row_slice.whep_restricted_dt <- function(data, i, ...) {
  .wrap_restricted_df(
    dplyr::dplyr_row_slice(.strip_restricted_class(data), i, ...)
  )
}

#' @exportS3Method dplyr::dplyr_col_modify
#' @noRd
dplyr_col_modify.whep_restricted_dt <- function(data, cols) {
  .wrap_restricted_df(
    dplyr::dplyr_col_modify(.strip_restricted_class(data), cols)
  )
}

#' @exportS3Method dplyr::summarise
#' @noRd
summarise.whep_restricted_dt <- function(
  .data,
  ...,
  .by = NULL,
  .groups = NULL
) {
  .wrap_restricted_df(
    dplyr::summarise(
      .strip_restricted_class(.data),
      ...,
      .by = {{ .by }},
      .groups = .groups
    )
  )
}

#' @exportS3Method dplyr::reframe
#' @noRd
reframe.whep_restricted_dt <- function(.data, ..., .by = NULL) {
  .wrap_restricted_df(
    dplyr::reframe(.strip_restricted_class(.data), ..., .by = {{ .by }})
  )
}

#' @exportS3Method dplyr::group_by
#' @noRd
group_by.whep_restricted_dt <- function(
  .data,
  ...,
  .add = FALSE,
  .drop = dplyr::group_by_drop_default(.data)
) {
  .wrap_restricted_df(
    dplyr::group_by(
      .strip_restricted_class(.data),
      ...,
      .add = .add,
      .drop = .drop
    )
  )
}

#' @exportS3Method tidyr::pivot_wider
#' @noRd
pivot_wider.whep_restricted_tbl <- function(data, ...) {
  .wrap_restricted_df(tidyr::pivot_wider(.strip_restricted_class(data), ...))
}

#' @exportS3Method tidyr::pivot_longer
#' @noRd
pivot_longer.whep_restricted_tbl <- function(data, cols, ...) {
  .wrap_restricted_df(
    tidyr::pivot_longer(.strip_restricted_class(data), cols = {{ cols }}, ...)
  )
}

#' @exportS3Method tidyr::complete
#' @noRd
complete.whep_restricted_tbl <- function(
  data,
  ...,
  fill = list(),
  explicit = TRUE
) {
  .wrap_restricted_df(
    tidyr::complete(
      .strip_restricted_class(data),
      ...,
      fill = fill,
      explicit = explicit
    )
  )
}

#' @exportS3Method tidyr::expand
#' @noRd
expand.whep_restricted_tbl <- function(
  data,
  ...,
  .name_repair = "check_unique"
) {
  .wrap_restricted_df(
    tidyr::expand(
      .strip_restricted_class(data),
      ...,
      .name_repair = .name_repair
    )
  )
}

#' @exportS3Method tidyr::nest
#' @noRd
nest.whep_restricted_tbl <- function(
  .data,
  ...,
  .by = NULL,
  .key = NULL,
  .names_sep = NULL
) {
  .wrap_restricted_df(
    tidyr::nest(
      .strip_restricted_class(.data),
      ...,
      .by = {{ .by }},
      .key = .key,
      .names_sep = .names_sep
    )
  )
}

#' @exportS3Method tidyr::unnest
#' @noRd
unnest.whep_restricted_tbl <- function(data, cols, ...) {
  plain <- .strip_restricted_class(data)
  out <- if (missing(cols)) {
    tidyr::unnest(plain, ...)
  } else {
    tidyr::unnest(plain, cols = {{ cols }}, ...)
  }
  .wrap_restricted_df(out)
}

#' @exportS3Method tidyr::drop_na
#' @noRd
drop_na.whep_restricted_tbl <- function(data, ...) {
  .wrap_restricted_df(tidyr::drop_na(.strip_restricted_class(data), ...))
}

#' @exportS3Method tidyr::fill
#' @noRd
fill.whep_restricted_tbl <- function(
  data,
  ...,
  .direction = c("down", "up", "downup", "updown")
) {
  .wrap_restricted_df(
    tidyr::fill(.strip_restricted_class(data), ..., .direction = .direction)
  )
}

#' @exportS3Method tidyr::replace_na
#' @noRd
replace_na.whep_restricted_tbl <- function(data, replace, ...) {
  .wrap_restricted_df(
    tidyr::replace_na(.strip_restricted_class(data), replace = replace, ...)
  )
}

#' @exportS3Method tidyr::separate
#' @noRd
separate.whep_restricted_tbl <- function(
  data,
  col,
  into,
  sep = "[^[:alnum:]]+",
  remove = TRUE,
  convert = FALSE,
  extra = "warn",
  fill = "warn",
  ...
) {
  .wrap_restricted_df(
    tidyr::separate(
      .strip_restricted_class(data),
      col = {{ col }},
      into = into,
      sep = sep,
      remove = remove,
      convert = convert,
      extra = extra,
      fill = fill,
      ...
    )
  )
}

#' @exportS3Method tidyr::unite
#' @noRd
unite.whep_restricted_tbl <- function(
  data,
  col,
  ...,
  sep = "_",
  remove = TRUE,
  na.rm = FALSE
) {
  .wrap_restricted_df(
    tidyr::unite(
      .strip_restricted_class(data),
      col = {{ col }},
      ...,
      sep = sep,
      remove = remove,
      na.rm = na.rm
    )
  )
}

#' @exportS3Method vctrs::vec_restore
#' @noRd
vec_restore.whep_restricted_tbl <- function(x, to, ...) {
  .wrap_restricted_df(vctrs::vec_restore(x, .strip_restricted_class(to)))
}

#' @exportS3Method vctrs::vec_ptype2 whep_restricted_tbl.whep_restricted_tbl
#' @noRd
vec_ptype2.whep_restricted_tbl.whep_restricted_tbl <- function(x, y, ...) {
  .wrap_restricted_df(
    vctrs::vec_ptype2(
      .strip_restricted_class(x),
      .strip_restricted_class(y),
      ...
    )
  )
}

#' @exportS3Method vctrs::vec_ptype2 whep_restricted_tbl.tbl_df
#' @noRd
vec_ptype2.whep_restricted_tbl.tbl_df <- function(x, y, ...) {
  .wrap_restricted_df(vctrs::vec_ptype2(.strip_restricted_class(x), y, ...))
}

#' @exportS3Method vctrs::vec_ptype2 tbl_df.whep_restricted_tbl
#' @noRd
vec_ptype2.tbl_df.whep_restricted_tbl <- function(x, y, ...) {
  .wrap_restricted_df(vctrs::vec_ptype2(x, .strip_restricted_class(y), ...))
}

#' @exportS3Method vctrs::vec_ptype2 whep_restricted_tbl.data.frame
#' @noRd
vec_ptype2.whep_restricted_tbl.data.frame <- function(x, y, ...) {
  .wrap_restricted_df(vctrs::vec_ptype2(.strip_restricted_class(x), y, ...))
}

#' @exportS3Method vctrs::vec_ptype2 data.frame.whep_restricted_tbl
#' @noRd
vec_ptype2.data.frame.whep_restricted_tbl <- function(x, y, ...) {
  .wrap_restricted_df(vctrs::vec_ptype2(x, .strip_restricted_class(y), ...))
}

#' @exportS3Method vctrs::vec_cast whep_restricted_tbl.whep_restricted_tbl
#' @noRd
vec_cast.whep_restricted_tbl.whep_restricted_tbl <- function(x, to, ...) {
  .wrap_restricted_df(
    vctrs::vec_cast(
      .strip_restricted_class(x),
      .strip_restricted_class(to),
      ...
    )
  )
}

#' @exportS3Method vctrs::vec_cast whep_restricted_tbl.tbl_df
#' @noRd
vec_cast.whep_restricted_tbl.tbl_df <- function(x, to, ...) {
  .wrap_restricted_df(vctrs::vec_cast(x, .strip_restricted_class(to), ...))
}

#' @exportS3Method vctrs::vec_cast tbl_df.whep_restricted_tbl
#' @noRd
vec_cast.tbl_df.whep_restricted_tbl <- function(x, to, ...) {
  vctrs::vec_cast(.strip_restricted_class(x), to, ...)
}

#' @exportS3Method vctrs::vec_cast whep_restricted_tbl.data.frame
#' @noRd
vec_cast.whep_restricted_tbl.data.frame <- function(x, to, ...) {
  .wrap_restricted_df(vctrs::vec_cast(x, .strip_restricted_class(to), ...))
}

#' @exportS3Method vctrs::vec_cast data.frame.whep_restricted_tbl
#' @noRd
vec_cast.data.frame.whep_restricted_tbl <- function(x, to, ...) {
  vctrs::vec_cast(.strip_restricted_class(x), to, ...)
}

# nolint end
