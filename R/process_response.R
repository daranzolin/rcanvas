#' Process a Canvas API response
#'
#' Wrapper function for common tasks in going from Canvas URL to data.frame. Most
#' of the heavy lifting is done in \code{paginate}, which finds which pages to
#' download. This function adds necessary arguments to those pages (e.g. the
#' authentication token), downloads the content, converts from JSON into
#' data.frame format, and if there are multiple pages/data.frames, converts it
#' into one final data.frame if able.
#'
#' @param url url to query
#' @param args query arguments to be passed to \code{httr}, e.g. auth token
#'
#' @return processed dataframe or list if unable to simplify
#' @importFrom magrittr `%>%`
process_response <- function(url, args) {

  resp <- canvas_query(url, args, "GET")

  d <- paginate(resp) %>%
    purrr::map(httr::content, "text") %>%
    purrr::map(jsonlite::fromJSON, flatten = TRUE)

  # flatten to data.frame if able, otherwise return as is
  #d <- tryCatch(purrr::map_df(d, purrr::flatten_df),
  #              error = function(e) d)
  dplyr::bind_rows(d)
}

#' Get responses from Canvas API pages
#'
#' @description The Canvas headers include a link object (usually), in form:
#' \code{Link:
#' <https://canvas.url/api/v1/[...]?page=1&per_page=10>; rel="current",
#' <https://canvas.url/api/v1/[...]?page=2&per_page=10>; rel="next",
#' <https://canvas.url/api/v1/[...]?page=1&per_page=10>; rel="first",
#' <https://canvas.url/api/v1/[...]?page=15&per_page=10>; rel="last"}
#'
#' Follow each next link as returned by Canvas. Page values can be opaque
#' bookmarks, and a last link is not always available.
#'
#' @param x a httr response object
#' @param showProgress if TRUE (default), report each additional page
#'
#' @return unparsed responses
#'
paginate <- function(x, showProgress = TRUE) {
  check_page <- function(response) {
    httr::stop_for_status(response)
    if (httr::status_code(response) != 200L) {
      stop("Unexpected status while paginating Canvas.", call. = FALSE)
    }
  }
  check_page(x)
  responses <- list(x)
  visited <- x$url %||% character()
  origin <- NULL
  repeat {
    next_url <- get_page(x, "next")
    if (!length(next_url)) break
    if (length(next_url) != 1L) stop("Multiple Canvas next-page links.", call. = FALSE)
    if (is.null(origin)) origin <- canvas_origin(x$url %||% canvas_url())
    if (!identical(canvas_origin(next_url), origin)) {
      stop("Canvas next-page link points to a different origin.", call. = FALSE)
    }
    if (next_url %in% visited) stop("Canvas pagination repeated a next-page link.", call. = FALSE)
    visited <- c(visited, next_url)
    x <- canvas_query(next_url, type = "GET", retry_429 = 3)
    check_page(x)
    responses[[length(responses) + 1L]] <- x
    if (isTRUE(showProgress)) message("Canvas page ", length(responses), " downloaded")
  }
  responses
}

canvas_origin <- function(url) {
  parts <- httr::parse_url(url)
  scheme <- tolower(parts$scheme %||% "")
  host <- tolower(parts$hostname %||% "")
  if (!scheme %in% c("http", "https") || !nzchar(host) ||
      !is.null(parts$username) || !is.null(parts$password)) {
    stop("Invalid Canvas URL origin.", call. = FALSE)
  }
  c(scheme, host, parts$port %||% if (scheme == "https") "443" else "80")
}

has_rel <- function(x, rel) {
  stopifnot(!is.null(rel))
  any(grepl(paste0("rel=\"", rel, "\""), x))
}

get_page <- function(resp, page) {
  header <- paste(httr::headers(resp)$link, collapse = ",")
  entries <- regmatches(header, gregexpr("<[^<>]+>[^<]*", header))[[1]]
  params <- sub("^<[^<>]+>", "", entries)
  relation <- paste0(';\\s*rel\\s*=\\s*(?:"', page, '"|', page, ')\\s*(?:[,;]|$)')
  sub("^<([^<>]+)>.*$", "\\1", entries[grepl(relation, params, perl = TRUE)])
}
