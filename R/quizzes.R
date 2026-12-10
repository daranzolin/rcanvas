#' List classic quizzes in a course
#'
#' Retrieves every classic quiz in a course, following Canvas pagination.
#' New Quizzes are assignments and are not returned by this endpoint.
#'
#' @param course_id A valid course id.
#' @param search_term Optional partial title to match.
#'
#' @return A data frame with one row per quiz. The columns `id`, `title`,
#' `published`, `unlock_at`, `lock_at`, `due_at`, `ip_filter`, `access_code`,
#' `assignment_id`, `time_limit`, and `allowed_attempts` are always present;
#' values Canvas returns as `null` are `NA`. Other quiz fields Canvas returns
#' are kept.
#' @md
#' @export
#'
#' @examples
#' \dontrun{
#' get_course_quizzes(20)
#' get_course_quizzes(20, search_term = "Exam")
#' }
get_course_quizzes <- function(course_id, search_term = NULL) {
  stopifnot(length(course_id) == 1)
  if (!is.null(search_term) && length(search_term) != 1) {
    stop("`search_term` must be NULL or a single value.", call. = FALSE)
  }

  url <- make_canvas_url("courses", course_id, "quizzes")
  args <- list(per_page = 100, search_term = search_term)
  quizzes <- process_response(url, args)
  ensure_columns(quizzes, quiz_columns)
}

#' Get one classic quiz
#'
#' @inheritParams get_course_quizzes
#' @param quiz_id A valid classic quiz id.
#'
#' @return A named list holding the quiz as Canvas returns it, with JSON
#' `null` values kept as `NULL`.
#' @md
#' @export
#'
#' @examples
#' \dontrun{get_quiz(20, 123)}
get_quiz <- function(course_id, quiz_id) {
  stopifnot(length(course_id) == 1, length(quiz_id) == 1)
  response <- canvas_query(
    make_canvas_url("courses", course_id, "quizzes", quiz_id),
    type = "GET"
  )
  parse_canvas_json(response)
}

quiz_columns <- c("id", "title", "published", "unlock_at", "lock_at",
                  "due_at", "ip_filter", "access_code", "assignment_id",
                  "time_limit", "allowed_attempts")

# A course with no quizzes, or a field absent from every record, would
# otherwise drop columns that callers rely on; add them, filled with NA.
ensure_columns <- function(df, columns) {
  if (!is.data.frame(df)) df <- as.data.frame(df)
  for (column in setdiff(columns, names(df))) {
    df[[column]] <- rep(NA, nrow(df))
  }
  df
}
