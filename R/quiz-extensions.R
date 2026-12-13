#' Set quiz extensions for students
#'
#' Give students extra attempts, extra time or a later end time on a classic
#' quiz, or unlock it for them, with one request to Canvas's Quiz Extensions
#' API.
#'
#' `extra_attempts` is added to the quiz's `allowed_attempts` for that
#' student: on a one-attempt quiz, `extra_attempts = 1` lets the student take
#' it a second time. `extra_time` is extra minutes for each attempt of a timed
#' quiz.
#'
#' Canvas *replaces* a student's extension with the values sent: a setting
#' given here overwrites the student's earlier value for it (it is not added
#' to it), and `extra_attempts = 0` removes the student's extra attempts.
#'
#' Each of `extra_attempts`, `extra_time`, `manually_unlocked`,
#' `extend_from_now` and `extend_from_end_at` is either one value, used for
#' every student, or one value per student, in the order of `user_ids`. At
#' least one must be given.
#'
#' With `verify = TRUE` the result is checked twice. First, Canvas's answer
#' must list every student, with the `extra_attempts`, `extra_time` and
#' `manually_unlocked` that were sent. Then the quiz's submissions are read
#' back and, for each student who has a quiz submission record,
#' `extra_attempts` and `extra_time` must match what was sent. Canvas creates
#' a student's submission record lazily (for example when the student starts
#' the quiz), so a student without one cannot be read back; such students are
#' reported in a message and marked `read_back = FALSE` in the result, but are
#' not an error. Any difference is an error naming the students and fields.
#'
#' @param course_id A Canvas course id.
#' @param quiz_id A Canvas classic quiz id (not its `assignment_id`).
#' @param user_ids Canvas user ids of the students. No duplicates.
#' @param extra_attempts Number of attempts to add to the quiz's allowed
#' attempts for each student (a non-negative whole number).
#' @param extra_time Extra minutes per attempt (a non-negative whole number).
#' @param manually_unlocked `TRUE` to let the students take the quiz even
#' though it is locked.
#' @param extend_from_now Minutes from now to extend the students' current
#' attempt of a timed quiz (a non-negative whole number). Cannot be given with
#' `extend_from_end_at`.
#' @param extend_from_end_at Minutes to add to the end time of the students'
#' current attempt of a timed quiz (a non-negative whole number).
#' @param verify If `TRUE` (the default), check what Canvas stored; see
#' Details.
#'
#' @return A data frame with one row per student, invisibly: `user_id`,
#' `quiz_id`, `extra_attempts`, `extra_time`, `manually_unlocked` and `end_at`
#' as returned by Canvas, and `read_back` (`TRUE` if the student's quiz
#' submission was read back and matched, `FALSE` if the student has no
#' submission record yet, `NA` with `verify = FALSE`).
#' @export
#' @md
#'
#' @examples
#' \dontrun{
#' # One more attempt for a student who submitted by accident:
#' set_quiz_extensions(20, 5001, user_ids = 111, extra_attempts = 1)
#' # 30 extra minutes per attempt for two students:
#' set_quiz_extensions(20, 5001, user_ids = c(111, 222), extra_time = 30)
#' # Different extra time for each:
#' set_quiz_extensions(20, 5001, user_ids = c(111, 222), extra_time = c(15, 30))
#' }
set_quiz_extensions <- function(course_id, quiz_id, user_ids,
                                extra_attempts = NULL, extra_time = NULL,
                                manually_unlocked = NULL,
                                extend_from_now = NULL,
                                extend_from_end_at = NULL,
                                verify = TRUE) {
  course_id <- .rcanvas_check_id(course_id, "course_id")
  quiz_id <- .rcanvas_check_id(quiz_id, "quiz_id")
  user_ids <- .rcanvas_check_ids(user_ids, "user_ids")
  if (anyDuplicated(user_ids)) {
    stop("`user_ids` contains duplicates: ",
         stringr::str_c(unique(user_ids[duplicated(user_ids)]), collapse = ", "),
         ".", call. = FALSE)
  }
  if (!is.logical(verify) || length(verify) != 1 || is.na(verify)) {
    stop("`verify` must be TRUE or FALSE.", call. = FALSE)
  }
  n <- length(user_ids)
  settings <- list(
    extra_attempts = .rcanvas_extension_count(extra_attempts, "extra_attempts", n),
    extra_time = .rcanvas_extension_count(extra_time, "extra_time", n),
    manually_unlocked = .rcanvas_extension_flag(manually_unlocked, n),
    extend_from_now = .rcanvas_extension_count(extend_from_now, "extend_from_now", n),
    extend_from_end_at = .rcanvas_extension_count(extend_from_end_at,
                                                  "extend_from_end_at", n)
  )
  settings <- sc(settings)
  if (length(settings) == 0) {
    stop("Give at least one of `extra_attempts`, `extra_time`, ",
         "`manually_unlocked`, `extend_from_now` and `extend_from_end_at`.",
         call. = FALSE)
  }
  if (!is.null(settings$extend_from_now) && !is.null(settings$extend_from_end_at)) {
    stop("Give at most one of `extend_from_now` and `extend_from_end_at`.",
         call. = FALSE)
  }

  args <- .rcanvas_extension_args(user_ids, settings)
  url <- make_canvas_url("courses", course_id, "quizzes", quiz_id, "extensions")
  response <- canvas_query(url, args, "POST", check = FALSE)
  .rcanvas_upload_stop_unless(
    response, "Canvas rejected the extensions for quiz ", quiz_id,
    " in course ", course_id)
  returned <- parse_canvas_json(response)$quiz_extensions %||% list()
  result <- .rcanvas_extension_table(returned)
  result <- result[match(user_ids, result$user_id), , drop = FALSE]
  result$user_id <- user_ids
  result$read_back <- NA

  if (!verify) return(invisible(result))

  context <- stringr::str_c(" for quiz ", quiz_id, " in course ", course_id)
  missing <- user_ids[is.na(result$quiz_id)]
  if (length(missing) > 0) {
    stop("Canvas's answer", context, " does not include users ",
         stringr::str_c(missing, collapse = ", "), ".", call. = FALSE)
  }
  checked <- intersect(names(settings),
                       c("extra_attempts", "extra_time", "manually_unlocked"))
  .rcanvas_extension_compare(result, settings, checked, stringr::str_c(
    "Canvas's answer", context, " does not match what was sent"))

  stored <- .rcanvas_quiz_submission_extensions(course_id, quiz_id)
  readable <- user_ids %in% stored$user_id
  result$read_back <- readable
  checked <- intersect(names(settings), c("extra_attempts", "extra_time"))
  if (any(readable) && length(checked) > 0) {
    stored <- stored[match(user_ids[readable], stored$user_id), , drop = FALSE]
    .rcanvas_extension_compare(
      stored, purrr::map(settings, function(x) x[readable]), checked,
      stringr::str_c("The quiz submissions", context,
                     " do not store the extensions sent"))
  }
  message("Extensions set", context, " for ", n,
          if (n == 1) " user" else " users", " and verified.")
  if (any(!readable)) {
    message("Not read back (no quiz submission yet): users ",
            stringr::str_c(user_ids[!readable], collapse = ", "), ".")
  }
  invisible(result)
}

# NULL, or `n` non-negative whole numbers (a single value is recycled).
.rcanvas_extension_count <- function(x, arg, n) {
  if (is.null(x)) return(NULL)
  if (!is.numeric(x) || length(x) == 0 || any(!is.finite(x)) ||
      any(x < 0) || any(x != round(x))) {
    stop("`", arg, "` must be non-negative whole numbers.", call. = FALSE)
  }
  .rcanvas_extension_recycle(x, arg, n)
}

.rcanvas_extension_flag <- function(x, n) {
  if (is.null(x)) return(NULL)
  if (!is.logical(x) || length(x) == 0 || anyNA(x)) {
    stop("`manually_unlocked` must be TRUE or FALSE.", call. = FALSE)
  }
  .rcanvas_extension_recycle(x, "manually_unlocked", n)
}

.rcanvas_extension_recycle <- function(x, arg, n) {
  if (length(x) == 1) return(rep(x, n))
  if (length(x) != n) {
    stop("`", arg, "` must have length 1 or the length of `user_ids` (", n,
         "), not ", length(x), ".", call. = FALSE)
  }
  x
}

# Form arguments with the `quiz_extensions[][...]` keys repeated, one group
# per user in order, each starting with user_id so Canvas starts a new
# extension at each user.
.rcanvas_extension_args <- function(user_ids, settings) {
  args <- list()
  for (i in seq_along(user_ids)) {
    one <- c(list(user_id = user_ids[[i]]), purrr::map(settings, function(x) {
      v <- x[[i]]
      if (is.logical(v)) tolower(as.character(v)) else
        format(v, scientific = FALSE, trim = TRUE)
    }))
    names(one) <- stringr::str_c("quiz_extensions[][", names(one), "]")
    args <- c(args, one)
  }
  args
}

.rcanvas_extension_table <- function(extensions) {
  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  dplyr::tibble(
    user_id = purrr::map_chr(extensions, function(e) .rcanvas_id_chr(e$user_id %||% NA)),
    quiz_id = purrr::map_dbl(extensions, function(e) num(e$quiz_id)),
    extra_attempts = purrr::map_dbl(extensions, function(e) num(e$extra_attempts)),
    extra_time = purrr::map_dbl(extensions, function(e) num(e$extra_time)),
    manually_unlocked = purrr::map_lgl(extensions, function(e) {
      if (is.null(e$manually_unlocked)) NA else as.logical(e$manually_unlocked)
    }),
    end_at = purrr::map_chr(extensions, function(e) chr(e$end_at))
  )
}

# Each user's extra_attempts and extra_time from the quiz's submissions,
# following every page.
.rcanvas_quiz_submission_extensions <- function(course_id, quiz_id) {
  response <- canvas_query(
    make_canvas_url("courses", course_id, "quizzes", quiz_id, "submissions"),
    list(per_page = 100), "GET", check = FALSE)
  .rcanvas_upload_stop_unless(
    response, "Could not read back the quiz submissions for quiz ", quiz_id,
    " in course ", course_id)
  submissions <- paginate(response, showProgress = FALSE) %>%
    purrr::map(function(r) parse_canvas_json(r)$quiz_submissions) %>%
    unlist(recursive = FALSE)
  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  dplyr::tibble(
    user_id = purrr::map_chr(submissions, function(s) .rcanvas_id_chr(s$user_id %||% NA)),
    extra_attempts = purrr::map_dbl(submissions, function(s) num(s$extra_attempts)),
    extra_time = purrr::map_dbl(submissions, function(s) num(s$extra_time))
  )
}

# Compare stored values with what was sent, row by row (rows in the order of
# `sent`). Canvas reports an unset count as null, which matches 0.
.rcanvas_extension_compare <- function(stored, sent, fields, prefix) {
  problems <- character()
  for (field in fields) {
    have <- stored[[field]]
    want <- sent[[field]]
    if (is.numeric(want)) {
      have[is.na(have)] <- 0
      bad <- have != want
    } else {
      bad <- is.na(have) | have != want
    }
    for (i in which(bad)) {
      problems <- c(problems, stringr::str_c(
        "user ", stored$user_id[[i]], " ", field, ": sent ",
        tolower(as.character(want[[i]])), ", stored ",
        if (is.na(stored[[field]][[i]])) "none" else
          tolower(as.character(stored[[field]][[i]]))))
    }
  }
  if (length(problems) > 0) {
    stop(prefix, ":\n  ", stringr::str_c(problems, collapse = "\n  "),
         call. = FALSE)
  }
  invisible(TRUE)
}
