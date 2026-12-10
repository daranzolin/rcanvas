#' Get various user items
#'
#' @param user_id A valid canvas user id
#' @param item One of "missing_submissions", "details", "profile", "page_views", "colors", or "avatars"
#'
#' @return data frame
#' @export
#'
#' @examples
#'
#' get_user_items(365, "details")
get_user_items <- function(user_id, item) {
  if (item == "page_views") warning("Not all page views will be returned.")

  if (item == "details") {
    url <- make_canvas_url("users", user_id)
  } else {
    url <- make_canvas_url("users", user_id, item)
  }

  args <- list(access_token = check_token(),
               per_page = 100)

  dat <- process_response(url, args)
  return(dat)
}

#' Get a user's page views
#'
#' Retrieves a user's page-view history from
#' \code{GET /users/:user_id/page_views}, following Canvas pagination.
#'
#' Canvas restricts this endpoint to account administrators (users with the
#' "View usage reports" account permission). Instructor and TA tokens get
#' HTTP 403 even for students in their own courses; this function turns that
#' into an informative error. Instructors can use course analytics or access
#' reports instead.
#'
#' @param user_id A valid Canvas user id, or \code{"self"}.
#' @param start_time Optional start of the window, as an ISO 8601 string,
#' \code{Date}, or \code{POSIXct} (converted to UTC).
#' @param end_time Optional end of the window, in the same forms.
#'
#' @return A data frame with one row per page view. The columns
#' \code{created_at}, \code{url}, \code{context_type}, \code{asset_type},
#' \code{remote_ip}, \code{user_agent}, \code{interaction_seconds},
#' \code{participated}, and the flattened \code{links} ids
#' (\code{links.user}, \code{links.context}, \code{links.asset},
#' \code{links.real_user}, \code{links.account}) are always present; values
#' Canvas returns as \code{null} are \code{NA}. Other fields are kept.
#' @export
#'
#' @examples
#' \dontrun{
#' get_user_page_views(17, start_time = "2026-12-01T00:00:00Z",
#'                     end_time = "2026-12-08T00:00:00Z")
#' }
get_user_page_views <- function(user_id, start_time = NULL, end_time = NULL) {
  stopifnot(length(user_id) == 1)

  url <- make_canvas_url("users", user_id, "page_views")
  args <- list(
    per_page = 100,
    start_time = canvas_time(start_time, "start_time"),
    end_time = canvas_time(end_time, "end_time")
  )

  views <- tryCatch(
    process_response(url, args),
    http_403 = function(e) {
      stop(stringr::str_c(
        "Canvas refused page views for user ", user_id, " (HTTP 403). ",
        "This endpoint is restricted to account administrators with the ",
        "'View usage reports' permission; instructor tokens are not allowed."
      ), call. = FALSE)
    }
  )
  ensure_columns(views, page_view_columns)
}

page_view_columns <- c("created_at", "url", "context_type", "asset_type",
                       "remote_ip", "user_agent", "interaction_seconds",
                       "participated", "links.user", "links.context",
                       "links.asset", "links.real_user", "links.account")

canvas_time <- function(x, arg) {
  if (is.null(x)) return(NULL)
  if (length(x) != 1) {
    stop("`", arg, "` must be NULL or a single time.", call. = FALSE)
  }
  if (inherits(x, "POSIXt")) {
    return(format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  }
  as.character(x)
}
