#' Create a course content migration
#'
#' @param course_id a valid course id (the course to copy content into)
#' @param migration_type Migration type. Default allowed values: canvas_cartridge_importer, common_cartridge_importer,
#' course_copy_importer, zip_file_importer, qti_converter, moodle_converter
#' @param name Required if uploading a file. This is the first step in uploading a file to the content migration.
#' @param file_url A URL to download the file from. Must not require authentication.
#' @param source_course_id a valid course id (the course to copy content from)
#' @param folder_id The folder to unzip the .zip file into for a zip_file_import.
#' @param overwrite_quizzes boolean, Whether to overwrite quizzes with the same identifiers between content packages.
#' @param question_bank_id The existing question bank ID to import questions into if not specified in the content package.
#' @param question_bank_name The question bank to import questions into if not specified in the content package, if both bank id and name are set, id will take precedence.
#' @param shift_dates boolean, Whether to shift dates in the copied course
#' @param old_start_date The original start date of the source content/course
#' @param old_end_date The original end date of the source content/course
#' @param new_start_date The new start date for the content/course
#' @param new_end_date The new end date for the content/course
#' @param day_substitutions Move anything scheduled for day 'X' to the specified day. (0-Sunday, 1-Monday, 2-Tuesday, 3-Wednesday, 4-Thursday, 5-Friday, 6-Saturday)
#' @param remove_dates boolean, Whether to remove dates in the copied course. Cannot be used in conjunction with shift_dates.
#'
#' @return invisible
#' @export
#'
#' @examples
#' \dontrun{create_course_content_migration(course_id = 1532751, source_course_id = 1532594)}
create_course_content_migration <- function(course_id,
                                            migration_type = "course_copy_importer",
                                            name = NULL,
                                            file_url = NULL,
                                            source_course_id = NULL,
                                            folder_id = NULL,
                                            overwrite_quizzes = NULL,
                                            question_bank_id = NULL,
                                            question_bank_name = NULL,
                                            shift_dates = NULL,
                                            old_start_date = NULL,
                                            old_end_date = NULL,
                                            new_start_date = NULL,
                                            new_end_date = NULL,
                                            day_substitutions = NULL,
                                            remove_dates = NULL) {
  message(sprintf("Copying course content from %s to %s...", source_course_id, course_id))
  url <- paste0(canvas_url(), "courses/", course_id, "/content_migrations")

  pre_attachment_args <- sc(list(name = name))
  names(pre_attachment_args) <- sprintf("pre_attachment[%s]", names(pre_attachment_args))

  settings_args <- sc(list(
    file_url = file_url,
    source_course_id = source_course_id,
    folder_id = folder_id,
    overwrite_quizzes = overwrite_quizzes,
    question_bank_id = question_bank_id,
    question_bank_name = question_bank_name
  ))
  names(settings_args) <- sprintf("settings[%s]", names(settings_args))

  date_shift_options_args <- sc(list(
    shift_dates = shift_dates,
    old_start_date = old_start_date,
    old_end_date = old_end_date,
    new_start_date = new_start_date,
    new_end_date = new_end_date,
    day_substitutions = day_substitutions,
    remove_dates = remove_dates
  ))
  names(date_shift_options_args)  <- sprintf("date_shift_options[%s]", names(date_shift_options_args))

  args <- list(pre_attachment_args, settings_args, date_shift_options_args) %>%
    purrr::discard(is_empty) %>%
    purrr::flatten() %>%
    append(list(migration_type = migration_type))
  invisible(canvas_query(url, args, "POST"))
  message("Success!")
}

#' Import a local QTI zip file into a course
#'
#' Creates a `qti_converter` content migration, uploads the zip file to it,
#' and (by default) waits for Canvas to finish the import. See the Canvas
#' [content migrations API](https://canvas.instructure.com/doc/api/content_migrations.html).
#'
#' The new quiz or question bank is not identified by guessing (for example
#' from the newest quiz or a title match, which races with other changes to
#' the course). Use the returned migration and its issues, or list the
#' course's quizzes yourself.
#'
#' @param course_id A Canvas course id.
#' @param file_name Path to a local QTI `.zip` file.
#' @param question_bank_name Optional question bank to import questions into
#' if the package does not name one.
#' @param question_bank_id Optional id of an existing question bank to import
#' questions into if the package does not name one. Canvas uses it over
#' `question_bank_name` when both are given.
#' @param overwrite_quizzes Optional logical: whether to overwrite quizzes with
#' the same identifiers as quizzes in the package.
#' @param wait Whether to wait for the migration to finish. With `FALSE`, the
#' function returns after the upload, while Canvas is still importing.
#' @param poll_interval Seconds between status checks while waiting.
#' @param timeout Seconds to wait before giving up with an error. The import
#' may still finish in Canvas afterwards.
#'
#' @return Invisibly, a list with `migration` (the Canvas ContentMigration,
#' as last read), `workflow_state` (its state, `"completed"` when waited for),
#' and `issues` (a list of Canvas migration issues, or `NULL` when
#' `wait = FALSE`). If the migration fails, an error lists its issues.
#' @md
#' @export
#'
#' @examples
#' \dontrun{
#' result <- import_qti_file(20, "exam1_bank.zip",
#'                           question_bank_name = "Exam 1")
#' result$issues
#' }
import_qti_file <- function(course_id, file_name,
                            question_bank_name = NULL,
                            question_bank_id = NULL,
                            overwrite_quizzes = NULL,
                            wait = TRUE,
                            poll_interval = 5,
                            timeout = 600) {
  stopifnot(length(course_id) == 1)
  .rcanvas_check_upload_file(file_name)
  if (!grepl("\\.zip$", file_name, ignore.case = TRUE)) {
    stop("`file_name` must be a .zip file: ", file_name, call. = FALSE)
  }
  if (!is.null(overwrite_quizzes) &&
      (!is.logical(overwrite_quizzes) || length(overwrite_quizzes) != 1 ||
       is.na(overwrite_quizzes))) {
    stop("`overwrite_quizzes` must be NULL, TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(poll_interval) || length(poll_interval) != 1 ||
      is.na(poll_interval) || poll_interval < 0) {
    stop("`poll_interval` must be a single non-negative number of seconds.",
         call. = FALSE)
  }
  if (!is.numeric(timeout) || length(timeout) != 1 || is.na(timeout) ||
      timeout < 0) {
    stop("`timeout` must be a single non-negative number of seconds.",
         call. = FALSE)
  }

  settings <- sc(list(
    question_bank_name = question_bank_name,
    question_bank_id = question_bank_id,
    overwrite_quizzes = if (is.null(overwrite_quizzes)) NULL else
      tolower(as.character(overwrite_quizzes))
  ))
  if (length(settings) > 0) {
    names(settings) <- stringr::str_c("settings[", names(settings), "]")
  }
  args <- c(
    list(migration_type = "qti_converter",
         `pre_attachment[name]` = basename(file_name),
         `pre_attachment[size]` = file.info(file_name)$size),
    settings
  )

  url <- make_canvas_url("courses", course_id, "content_migrations")
  response <- canvas_query(url, args, "POST", check = FALSE)
  .rcanvas_upload_stop_unless(response, "Canvas refused to create a QTI import for ",
                              file_name)
  migration <- parse_canvas_json(response)
  if (is.null(migration$id) || is.null(migration$pre_attachment)) {
    stop("Canvas did not return a content migration with an upload for ",
         file_name, ".", call. = FALSE)
  }
  if (!is.null(migration$pre_attachment$message)) {
    stop("Canvas refused the upload for ", file_name, ": ",
         migration$pre_attachment$message, call. = FALSE)
  }
  canvas_upload_to(migration$pre_attachment, file_name)

  if (!isTRUE(wait)) {
    return(invisible(list(migration = migration,
                          workflow_state = migration$workflow_state,
                          issues = NULL)))
  }

  migration_url <- make_canvas_url("courses", course_id, "content_migrations",
                                   migration$id)
  started <- .rcanvas_now()
  repeat {
    .rcanvas_sleep(poll_interval)
    migration <- .rcanvas_json(canvas_query(migration_url, NULL, "GET"))
    state <- migration$workflow_state
    if (state %in% c("completed", "failed", "waiting_for_select")) break
    if (as.numeric(difftime(.rcanvas_now(), started, units = "secs")) >= timeout) {
      stop("Canvas QTI import (content migration ", migration$id, ") was still ",
           state, " after ", timeout, " seconds. It may still finish; check it ",
           "in the course's Import Course Content page.", call. = FALSE)
    }
  }

  issues <- .rcanvas_migration_issues(course_id, migration$id)
  if (!identical(state, "completed")) {
    stop("Canvas QTI import (content migration ", migration$id, ") ",
         if (identical(state, "failed")) "failed" else
           "is waiting for content to be selected in Canvas",
         if (length(issues) > 0) stringr::str_c(
           ". Issues:\n", stringr::str_c("- ", .rcanvas_issue_text(issues),
                                          collapse = "\n"))
         else ", with no migration issues reported.",
         call. = FALSE)
  }
  invisible(list(migration = migration, workflow_state = state,
                 issues = issues))
}

.rcanvas_migration_issues <- function(course_id, migration_id) {
  url <- make_canvas_url("courses", course_id, "content_migrations",
                         migration_id, "migration_issues")
  args <- list(per_page = 100)
  issues <- list()
  repeat {
    response <- canvas_query(url, args, "GET")
    issues <- c(issues, .rcanvas_json(response))
    url <- .rcanvas_next_link(response)
    if (is.null(url)) break
    args <- NULL
  }
  issues
}

.rcanvas_issue_text <- function(issues) {
  purrr::map_chr(issues, function(issue) {
    text <- issue$description %||% "(no description)"
    if (!is.null(issue$error_message) && nzchar(issue$error_message)) {
      text <- stringr::str_c(text, " (", issue$error_message, ")")
    }
    if (!is.null(issue$issue_type)) text <- stringr::str_c(issue$issue_type, ": ", text)
    text
  })
}
