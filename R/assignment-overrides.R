#' Assignment overrides
#'
#' Get, create, update and delete the overrides of an assignment: due,
#' unlock and lock dates for a set of students or a course section that
#' differ from the assignment's own dates. A classic quiz's dates are
#' controlled through the overrides of its assignment: pass the quiz's
#' `assignment_id`.
#'
#' Dates are ISO 8601 strings with a time and a time zone (such as
#' `"2026-12-14T05:59:00Z"` or `"2026-12-13T23:59:00-06:00"`) or `POSIXct`
#' values. They are sent to Canvas in UTC. A string without a time zone, or a
#' `Date`, is an error, since Canvas would read it in the user's Canvas time
#' zone. `NULL` leaves a date alone: on create, the override does not change
#' that date (students get the assignment's date); on update, the current
#' value is kept. `NA` or `""` sets the date explicitly to none: for example
#' `lock_at = NA` means the assignment never locks for these students, even if
#' it locks for everyone else.
#'
#' Every create and update is checked: the override is read back from Canvas
#' and its students (or section) and each date, compared as instants, must
#' match what was sent. Canvas can answer 200 without storing what it was
#' sent, so a difference is an error that shows the intended and stored
#' values. One known case: Canvas stores a `due_at` at exactly midnight, in
#' the Canvas time zone of the user making the change, as 23:59:59 that day,
#' which the check reports. A validation error from Canvas (HTTP 400), such
#' as a student who is already in another override of the same assignment,
#' is reported with Canvas's message.
#'
#' Only the override named (or created) is changed; no other override is
#' read for changes, modified or deleted.
#'
#' @param course_id A Canvas course id.
#' @param assignment_id A Canvas assignment id. For a classic quiz, the quiz's
#' `assignment_id`.
#' @param override_id A Canvas assignment override id.
#' @param student_ids Canvas user ids of the students for an ad hoc override.
#' Each must have an active student enrollment and not already be in another
#' override of the assignment.
#' @param course_section_id A Canvas course section id for a section override.
#' Give exactly one of `student_ids` and `course_section_id`.
#' @param title The title of an ad hoc (student) override. Canvas requires one;
#' it defaults to `"1 student"` or `"<n> students"`. A section override takes
#' the section's name, so `title` cannot be given with `course_section_id`.
#' @param due_at,unlock_at,lock_at Due date, the date the assignment becomes
#' available, and the date it locks, for the override's students. See
#' Details.
#'
#' @name assignment_overrides
#' @md
NULL

#' @describeIn assignment_overrides All overrides of an assignment, following
#' every page, as a data frame with one row per override: `id`,
#' `assignment_id`, `title`, `student_ids` (a list column, `NULL` for a
#' section or group override), `course_section_id`, `group_id`, `due_at`,
#' `unlock_at`, `lock_at`, and `due_at_overridden`, `unlock_at_overridden`,
#' `lock_at_overridden`. A date is `NA` when the override does not change it
#' (`*_overridden` is `FALSE`) and also when it sets that date to none
#' (`*_overridden` is `TRUE`).
#' @export
#'
#' @examples
#' \dontrun{
#' get_assignment_overrides(20, 12345)
#' }
get_assignment_overrides <- function(course_id, assignment_id) {
  course_id <- .rcanvas_check_id(course_id, "course_id")
  assignment_id <- .rcanvas_check_id(assignment_id, "assignment_id")
  response <- canvas_query(
    make_canvas_url("courses", course_id, "assignments", assignment_id, "overrides"),
    list(per_page = 100), "GET"
  )
  overrides <- paginate(response, showProgress = FALSE) %>%
    purrr::map(parse_canvas_json) %>%
    unlist(recursive = FALSE)

  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  dplyr::tibble(
    id = purrr::map_dbl(overrides, function(o) num(o$id)),
    assignment_id = purrr::map_dbl(overrides, function(o) num(o$assignment_id)),
    title = purrr::map_chr(overrides, function(o) chr(o$title)),
    student_ids = purrr::map(overrides, function(o) {
      if (is.null(o$student_ids)) NULL else as.numeric(unlist(o$student_ids))
    }),
    course_section_id = purrr::map_dbl(overrides, function(o) num(o$course_section_id)),
    group_id = purrr::map_dbl(overrides, function(o) num(o$group_id)),
    due_at = purrr::map_chr(overrides, function(o) chr(o$due_at)),
    unlock_at = purrr::map_chr(overrides, function(o) chr(o$unlock_at)),
    lock_at = purrr::map_chr(overrides, function(o) chr(o$lock_at)),
    due_at_overridden = purrr::map_lgl(overrides, function(o) "due_at" %in% names(o)),
    unlock_at_overridden = purrr::map_lgl(overrides, function(o) "unlock_at" %in% names(o)),
    lock_at_overridden = purrr::map_lgl(overrides, function(o) "lock_at" %in% names(o))
  )
}

#' @describeIn assignment_overrides Create an override for some students or a
#' section. Returns the stored override, as read back from Canvas, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' # Extra time for two students, and no lock date for them:
#' create_assignment_override(20, 12345, student_ids = c(111, 222),
#'                            due_at = "2026-12-14T05:59:00Z", lock_at = NA)
#' create_assignment_override(20, 12345, course_section_id = 30,
#'                            unlock_at = as.POSIXct("2026-12-07 08:00",
#'                                                   tz = "America/Chicago"))
#' }
create_assignment_override <- function(course_id, assignment_id,
                                       student_ids = NULL,
                                       course_section_id = NULL, title = NULL,
                                       due_at = NULL, unlock_at = NULL,
                                       lock_at = NULL) {
  course_id <- .rcanvas_check_id(course_id, "course_id")
  assignment_id <- .rcanvas_check_id(assignment_id, "assignment_id")
  if (is.null(student_ids) == is.null(course_section_id)) {
    stop("Give exactly one of `student_ids` and `course_section_id`.",
         call. = FALSE)
  }
  intended <- list(
    dates = list(due_at = .rcanvas_override_date(due_at, "due_at"),
                 unlock_at = .rcanvas_override_date(unlock_at, "unlock_at"),
                 lock_at = .rcanvas_override_date(lock_at, "lock_at"))
  )
  if (!is.null(student_ids)) {
    intended$student_ids <- .rcanvas_check_student_ids(student_ids)
    n <- length(intended$student_ids)
    intended$title <- .rcanvas_check_title(
      title %||% stringr::str_c(n, if (n == 1) " student" else " students"))
  } else {
    intended$course_section_id <- .rcanvas_check_id(course_section_id, "course_section_id")
    if (!is.null(title)) {
      stop("A section override takes the section's name as its title; ",
           "`title` can only be given with `student_ids`.", call. = FALSE)
    }
  }

  url <- make_canvas_url("courses", course_id, "assignments", assignment_id,
                         "overrides")
  response <- canvas_query(url, .rcanvas_override_args(intended), "POST",
                           check = FALSE)
  .rcanvas_upload_stop_unless(
    response, "Canvas rejected the new override for assignment ",
    assignment_id, " in course ", course_id)
  created <- parse_canvas_json(response)
  override_id <- .rcanvas_id_chr(created$id)
  if (length(override_id) != 1 || is.na(override_id)) {
    stop("Canvas did not return the id of the new override for assignment ",
         assignment_id, " in course ", course_id, ".", call. = FALSE)
  }

  stored <- .rcanvas_get_override(course_id, assignment_id, override_id)
  .rcanvas_verify_override(stored, intended, stringr::str_c(
    "Canvas created override ", override_id, " for assignment ", assignment_id,
    " in course ", course_id, ", but it does not store what was sent. ",
    "The override exists; fix or delete it."))
  message("Override ", override_id, " created for assignment ", assignment_id,
          " in course ", course_id, " and verified.")
  invisible(stored)
}

#' @describeIn assignment_overrides Change an override's students, title or
#' dates. On update Canvas replaces the whole override: the `student_ids`
#' sent become the full set, and a date that is not sent stops being
#' overridden. So the current override is read first and the full intended
#' state is sent, the current values merged with the changes, and nothing is
#' silently cleared. The students and title of a section or group override
#' cannot be changed. Returns the stored override, as read back from Canvas,
#' invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' # Move one override's due date; its students and other dates are kept:
#' update_assignment_override(20, 12345, 678, due_at = "2026-12-15T05:59:00Z")
#' # Replace its students:
#' update_assignment_override(20, 12345, 678, student_ids = c(111, 333))
#' }
update_assignment_override <- function(course_id, assignment_id, override_id,
                                       student_ids = NULL, title = NULL,
                                       due_at = NULL, unlock_at = NULL,
                                       lock_at = NULL) {
  course_id <- .rcanvas_check_id(course_id, "course_id")
  assignment_id <- .rcanvas_check_id(assignment_id, "assignment_id")
  override_id <- .rcanvas_check_id(override_id, "override_id")
  changes <- list(due_at = .rcanvas_override_date(due_at, "due_at"),
                  unlock_at = .rcanvas_override_date(unlock_at, "unlock_at"),
                  lock_at = .rcanvas_override_date(lock_at, "lock_at"))
  if (!is.null(student_ids)) student_ids <- .rcanvas_check_student_ids(student_ids)
  if (!is.null(title)) title <- .rcanvas_check_title(title)
  if (is.null(student_ids) && is.null(title) && all(purrr::map_lgl(changes, is.null))) {
    stop("Provide at least one override field to update.", call. = FALSE)
  }

  current <- .rcanvas_get_override(course_id, assignment_id, override_id)
  adhoc <- !is.null(current$student_ids)
  if (!adhoc && (!is.null(student_ids) || !is.null(title))) {
    stop("Override ", override_id, " is a section or group override; ",
         "only its dates can be changed.", call. = FALSE)
  }
  current_state <- .rcanvas_override_state(current)
  intended <- list(dates = purrr::imap(changes, function(value, field) {
    if (is.null(value)) current_state$dates[[field]] else value
  }))
  if (adhoc) {
    intended$student_ids <- student_ids %||% current_state$student_ids
    if (length(intended$student_ids) == 0) {
      stop("Override ", override_id, " has no students; give `student_ids`.",
           call. = FALSE)
    }
    intended$title <- title %||% current_state$title
  } else {
    intended$course_section_id <- current_state$course_section_id
    intended$group_id <- current_state$group_id
  }

  url <- make_canvas_url("courses", course_id, "assignments", assignment_id,
                         "overrides", override_id)
  args <- .rcanvas_override_args(intended[c("dates", "student_ids", "title")])
  response <- canvas_query(url, args, "PUT", check = FALSE)
  .rcanvas_upload_stop_unless(
    response, "Canvas rejected the update to override ", override_id,
    " of assignment ", assignment_id, " in course ", course_id)

  stored <- .rcanvas_get_override(course_id, assignment_id, override_id)
  .rcanvas_verify_override(stored, intended, stringr::str_c(
    "Canvas accepted the update to override ", override_id, " of assignment ",
    assignment_id, " in course ", course_id,
    ", but it does not store what was sent."))
  message("Override ", override_id, " of assignment ", assignment_id,
          " in course ", course_id, " updated and verified.")
  invisible(stored)
}

#' @describeIn assignment_overrides Delete one override. Returns Canvas's
#' copy of the deleted override invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' delete_assignment_override(20, 12345, 678)
#' }
delete_assignment_override <- function(course_id, assignment_id, override_id) {
  course_id <- .rcanvas_check_id(course_id, "course_id")
  assignment_id <- .rcanvas_check_id(assignment_id, "assignment_id")
  override_id <- .rcanvas_check_id(override_id, "override_id")
  url <- make_canvas_url("courses", course_id, "assignments", assignment_id,
                         "overrides", override_id)
  response <- canvas_query(url, NULL, "DELETE", check = FALSE)
  .rcanvas_upload_stop_unless(
    response, "Canvas did not delete override ", override_id,
    " of assignment ", assignment_id, " in course ", course_id)
  message("Override ", override_id, " of assignment ", assignment_id,
          " in course ", course_id, " deleted.")
  invisible(parse_canvas_json(response))
}

.rcanvas_get_override <- function(course_id, assignment_id, override_id) {
  response <- canvas_query(
    make_canvas_url("courses", course_id, "assignments", assignment_id,
                    "overrides", override_id),
    NULL, "GET", check = FALSE)
  .rcanvas_upload_stop_unless(
    response, "Canvas did not return override ", override_id,
    " of assignment ", assignment_id, " in course ", course_id)
  parse_canvas_json(response)
}

# A single Canvas id (a whole number, or a string of digits) as a string.
.rcanvas_check_id <- function(x, arg) {
  ids <- .rcanvas_check_ids(x, arg)
  if (length(ids) != 1) stop("`", arg, "` must be a single Canvas id.", call. = FALSE)
  ids
}

.rcanvas_check_ids <- function(x, arg) {
  ok <- (is.numeric(x) && all(is.finite(x) & x == round(x) & x > 0)) ||
    (is.character(x) && all(!is.na(x) & grepl("^[0-9]+$", x)))
  if (!ok || length(x) == 0) {
    stop("`", arg, "` must be Canvas ids (whole numbers).", call. = FALSE)
  }
  .rcanvas_id_chr(x)
}

.rcanvas_check_student_ids <- function(x) {
  ids <- .rcanvas_check_ids(x, "student_ids")
  unique(ids)
}

.rcanvas_check_title <- function(title) {
  if (!is.character(title) || length(title) != 1 || is.na(title) ||
      !nzchar(trimws(title))) {
    stop("`title` must be a single non-empty string.", call. = FALSE)
  }
  title
}

# NULL (leave the date alone), "" (explicitly no date), or an ISO 8601 UTC
# string with whole seconds.
.rcanvas_override_date <- function(x, arg) {
  if (is.null(x)) return(NULL)
  if (length(x) != 1) stop("`", arg, "` must be a single date.", call. = FALSE)
  if (is.na(x)) return("")
  if (inherits(x, "POSIXt")) return(.rcanvas_utc_string(as.POSIXct(x)))
  if (is.character(x)) {
    if (!nzchar(x)) return("")
    instant <- .rcanvas_parse_iso8601(x)
    if (is.na(instant)) {
      stop("`", arg, "` must be an ISO 8601 date-time with a time zone, ",
           "such as \"2026-12-14T05:59:00Z\", or a POSIXct; got \"", x, "\".",
           call. = FALSE)
    }
    return(.rcanvas_utc_string(instant))
  }
  stop("`", arg, "` must be an ISO 8601 string, a POSIXct, NA or \"\".",
       call. = FALSE)
}

.rcanvas_utc_string <- function(x) {
  format(as.POSIXct(floor(as.numeric(x)), origin = "1970-01-01", tz = "UTC"),
         "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

# An ISO 8601 date-time with an explicit offset as POSIXct (UTC), or NA.
.rcanvas_parse_iso8601 <- function(x) {
  pattern <- stringr::str_c(
    "^(\\d{4}-\\d{2}-\\d{2})[T ](\\d{2}:\\d{2})(?::(\\d{2})(?:[.,]\\d+)?)?",
    "\\s*(Z|[+-]\\d{2}(?::?\\d{2})?)$")
  m <- regmatches(x, regexec(pattern, x, perl = TRUE))[[1]]
  if (length(m) == 0) return(as.POSIXct(NA))
  seconds <- if (nzchar(m[4])) m[4] else "00"
  local <- as.POSIXct(stringr::str_c(m[2], " ", m[3], ":", seconds),
                      format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  if (is.na(local) || format(local, "%Y-%m-%d %H:%M:%S", tz = "UTC") !=
      stringr::str_c(m[2], " ", m[3], ":", seconds)) {
    return(as.POSIXct(NA))
  }
  offset <- 0
  if (m[5] != "Z") {
    digits <- gsub("[^0-9]", "", m[5])
    offset <- as.numeric(substr(digits, 1, 2)) * 3600 +
      (if (nchar(digits) == 4) as.numeric(substr(digits, 3, 4)) * 60 else 0)
    if (startsWith(m[5], "-")) offset <- -offset
  }
  local - offset
}

# The form fields for an intended override state.
.rcanvas_override_args <- function(intended) {
  args <- c(
    iter_args_list(intended$student_ids, "assignment_override[student_ids][]"),
    sc(list(title = intended$title,
            course_section_id = intended$course_section_id)),
    sc(intended$dates)
  )
  named <- names(args) != "assignment_override[student_ids][]"
  names(args)[named] <- stringr::str_c("assignment_override[", names(args)[named], "]")
  args
}

# A stored override as the same kind of state: dates NULL (not overridden),
# "" (overridden to no date) or an ISO UTC string.
.rcanvas_override_state <- function(override) {
  dates <- purrr::map(c(due_at = "due_at", unlock_at = "unlock_at", lock_at = "lock_at"),
                      function(field) {
    if (!field %in% names(override)) return(NULL)
    value <- override[[field]]
    if (is.null(value) || identical(value, "")) return("")
    instant <- .rcanvas_parse_iso8601(as.character(value))
    if (is.na(instant)) as.character(value) else .rcanvas_utc_string(instant)
  })
  list(
    dates = dates,
    student_ids = if (is.null(override$student_ids)) NULL else
      .rcanvas_id_chr(unlist(override$student_ids)),
    title = override$title,
    course_section_id = if (is.null(override$course_section_id)) NULL else
      .rcanvas_id_chr(override$course_section_id),
    group_id = if (is.null(override$group_id)) NULL else .rcanvas_id_chr(override$group_id)
  )
}

.rcanvas_verify_override <- function(stored, intended, context) {
  state <- .rcanvas_override_state(stored)
  show_date <- function(x) {
    if (is.null(x)) "not overridden" else if (identical(x, "")) "no date" else x
  }
  show_ids <- function(x) {
    if (length(x) == 0) "none" else stringr::str_c(sort(x), collapse = ", ")
  }
  problems <- character()

  if (!is.null(intended$student_ids) &&
      !setequal(intended$student_ids, state$student_ids %||% character())) {
    problems <- c(problems, stringr::str_c(
      "student_ids: intended ", show_ids(intended$student_ids),
      "; stored ", show_ids(state$student_ids)))
  }
  for (field in c("course_section_id", "group_id")) {
    if (!is.null(intended[[field]]) && !identical(intended[[field]], state[[field]])) {
      problems <- c(problems, stringr::str_c(
        field, ": intended ", intended[[field]], "; stored ",
        state[[field]] %||% "none"))
    }
  }
  for (field in c("due_at", "unlock_at", "lock_at")) {
    want <- intended$dates[[field]]
    have <- state$dates[[field]]
    same <- if (is.null(want) || is.null(have) || identical(want, "") ||
                identical(have, "")) {
      identical(want, have)
    } else {
      a <- .rcanvas_parse_iso8601(want)
      b <- .rcanvas_parse_iso8601(have)
      !is.na(a) && !is.na(b) && abs(as.numeric(a) - as.numeric(b)) < 1
    }
    if (!same) {
      problems <- c(problems, stringr::str_c(
        field, ": intended ", show_date(want), "; stored ", show_date(have)))
    }
  }

  if (length(problems) > 0) {
    stop(context, "\n", stringr::str_c("  ", problems, collapse = "\n"),
         call. = FALSE)
  }
  invisible(TRUE)
}
