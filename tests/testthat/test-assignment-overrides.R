# Assignment overrides, fully mocked: every request goes through
# canvas_query(), which records it and answers from a queue of responses.
override_base <- "https://canvas.example.edu/api/v1/courses/20/assignments/300/overrides"

json_response <- function(body, status = 200L, url = override_base, link = NULL) {
  headers <- list(`content-type` = "application/json")
  if (!is.null(link)) headers$link <- link
  httr:::response(
    url = url, status_code = status, headers = headers,
    content = charToRaw(if (is.character(body)) body else
      as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")))
  )
}

# `responses` are returned in order, one per request.
mock_override_api <- function(request, responses) {
  request$calls <- list()
  list(
    make_canvas_url = function(...) {
      stringr::str_c(c("https://canvas.example.edu/api/v1", ...), collapse = "/")
    },
    canvas_query = function(urlx, args = NULL, type = "GET", ...) {
      request$calls[[length(request$calls) + 1]] <-
        list(url = urlx, args = args, type = type, dots = list(...))
      i <- length(request$calls)
      if (i > length(responses)) stop("unexpected request ", type, " ", urlx)
      responses[[i]]
    }
  )
}

use_override_api <- function(request, responses, env = parent.frame()) {
  do.call(local_mocked_bindings,
          c(mock_override_api(request, responses), .package = "rcanvas", .env = env))
}

adhoc_override <- function(id = 900, student_ids = list(111, 222),
                           title = "2 students", ...) {
  c(list(id = id, assignment_id = 300, title = title,
         student_ids = student_ids), list(...))
}

test_that("create_assignment_override sends repeated student_ids keys and UTC dates", {
  request <- new.env(parent = emptyenv())
  stored <- adhoc_override(due_at = "2026-12-14T05:59:00Z",
                           lock_at = "2026-12-15T06:00:00Z")
  use_override_api(request, list(json_response(list(id = 900)),
                                 json_response(stored)))

  expect_message(
    result <- create_assignment_override(
      20, 300, student_ids = c(111, 222),
      due_at = "2026-12-13T23:59:00-06:00",
      lock_at = as.POSIXct("2026-12-15 00:00:00", tz = "America/Chicago")),
    "Override 900 created for assignment 300 in course 20 and verified")

  post <- request$calls[[1]]
  expect_identical(post$type, "POST")
  expect_identical(post$url, override_base)
  expect_identical(post$dots$check, FALSE)
  expect_identical(names(post$args), c(
    "assignment_override[student_ids][]", "assignment_override[student_ids][]",
    "assignment_override[title]", "assignment_override[due_at]",
    "assignment_override[lock_at]"))
  expect_identical(unname(unlist(post$args[names(post$args) ==
                                             "assignment_override[student_ids][]"])),
                   c("111", "222"))
  expect_identical(post$args[["assignment_override[due_at]"]], "2026-12-14T05:59:00Z")
  expect_identical(post$args[["assignment_override[lock_at]"]], "2026-12-15T06:00:00Z")
  expect_false("assignment_override[unlock_at]" %in% names(post$args))
  # Verified with a GET of the new override.
  expect_identical(request$calls[[2]]$type, "GET")
  expect_identical(request$calls[[2]]$url, stringr::str_c(override_base, "/900"))
  expect_identical(result$id, 900L)
})

test_that("the repeated student_ids keys survive httr's form encoding", {
  args <- .rcanvas_override_args(list(student_ids = c("1", "2", "3"), title = "t",
                                      dates = list(due_at = "2026-12-14T05:59:00Z")))
  multipart <- httr:::body_config(args, "multipart")
  expect_identical(sum(names(multipart$fields) == "assignment_override[student_ids][]"), 3L)
  form <- rawToChar(httr:::body_config(args, "form")$options$postfields)
  expect_identical(lengths(regmatches(form, gregexpr("student_ids%5D%5B%5D=", form))), 3L)
})

test_that("create_assignment_override defaults the title to the student count", {
  for (case in list(list(ids = 111, title = "1 student"),
                    list(ids = c(111, 222, 333, 111), title = "3 students"))) {
    request <- new.env(parent = emptyenv())
    stored <- adhoc_override(student_ids = as.list(unique(case$ids)))
    use_override_api(request, list(json_response(list(id = 900)), json_response(stored)))
    suppressMessages(create_assignment_override(20, 300, student_ids = case$ids))
    args <- request$calls[[1]]$args
    expect_identical(args[["assignment_override[title]"]], case$title)
    expect_identical(sum(names(args) == "assignment_override[student_ids][]"),
                     length(unique(case$ids)))
  }

  request <- new.env(parent = emptyenv())
  use_override_api(request, list(json_response(list(id = 900)),
                                 json_response(adhoc_override())))
  suppressMessages(create_assignment_override(20, 300, c(111, 222), title = "Extra time"))
  expect_identical(request$calls[[1]]$args[["assignment_override[title]"]], "Extra time")
})

test_that("NA and empty strings send an explicit empty date", {
  request <- new.env(parent = emptyenv())
  stored <- adhoc_override(unlock_at = NULL, lock_at = NULL)
  use_override_api(request, list(json_response(list(id = 900)), json_response(stored)))
  suppressMessages(create_assignment_override(20, 300, c(111, 222),
                                              unlock_at = "", lock_at = NA))
  args <- request$calls[[1]]$args
  expect_identical(args[["assignment_override[unlock_at]"]], "")
  expect_identical(args[["assignment_override[lock_at]"]], "")
})

test_that("the section variant sends course_section_id and no title", {
  request <- new.env(parent = emptyenv())
  stored <- list(id = 901, assignment_id = 300, title = "Section 2",
                 course_section_id = 40, unlock_at = "2026-12-07T14:00:00Z")
  use_override_api(request, list(json_response(list(id = 901)), json_response(stored)))

  suppressMessages(create_assignment_override(
    20, 300, course_section_id = 40, unlock_at = "2026-12-07T14:00:00Z"))

  args <- request$calls[[1]]$args
  expect_identical(names(args), c("assignment_override[course_section_id]",
                                  "assignment_override[unlock_at]"))
  expect_identical(args[["assignment_override[course_section_id]"]], "40")

  expect_error(create_assignment_override(20, 300, course_section_id = 40, title = "x"),
               "section's name")
})

test_that("inputs are validated before any request", {
  request <- new.env(parent = emptyenv())
  use_override_api(request, list())
  expect_error(create_assignment_override(20, 300), "exactly one")
  expect_error(create_assignment_override(20, 300, 111, 40), "exactly one")
  expect_error(create_assignment_override(20.5, 300, 111), "course_id")
  expect_error(create_assignment_override("abc", 300, 111), "course_id")
  expect_error(create_assignment_override(20, c(300, 301), 111), "assignment_id")
  expect_error(create_assignment_override(20, 300, c(111, 2.5)), "student_ids")
  expect_error(create_assignment_override(20, 300, numeric()), "student_ids")
  expect_error(create_assignment_override(20, 300, 111, due_at = "2026-12-14"), "time zone")
  expect_error(create_assignment_override(20, 300, 111, due_at = "2026-12-14T05:59:00"),
               "time zone")
  expect_error(create_assignment_override(20, 300, 111, due_at = "2026-02-30T05:59:00Z"),
               "ISO 8601")
  expect_error(create_assignment_override(20, 300, 111, due_at = "next Tuesday"), "ISO 8601")
  expect_error(create_assignment_override(20, 300, 111, due_at = as.Date("2026-12-14")),
               "POSIXct")
  expect_error(create_assignment_override(20, 300, 111, due_at = c("", "")), "single")
  expect_error(create_assignment_override(20, 300, 111, title = ""), "title")
  expect_error(update_assignment_override(20, 300, 900), "at least one")
  expect_error(update_assignment_override(20, 300, "x", due_at = ""), "override_id")
  expect_error(delete_assignment_override(20, 300, -1), "override_id")
  expect_length(request$calls, 0)
})

test_that("dates are parsed as instants with their offsets", {
  expect_identical(.rcanvas_override_date("2026-12-13T23:59:00-06:00", "d"),
                   "2026-12-14T05:59:00Z")
  expect_identical(.rcanvas_override_date("2026-12-14T11:29+0530", "d"),
                   "2026-12-14T05:59:00Z")
  expect_identical(.rcanvas_override_date("2026-12-14 05:59:30.75Z", "d"),
                   "2026-12-14T05:59:30Z")
  expect_identical(.rcanvas_override_date(
    as.POSIXct("2026-12-13 23:59:00", tz = "America/Chicago"), "d"),
    "2026-12-14T05:59:00Z")
  expect_identical(.rcanvas_override_date(as.POSIXct(NA), "d"), "")
  expect_null(.rcanvas_override_date(NULL, "d"))
})

test_that("a 400 validation message from Canvas is surfaced", {
  request <- new.env(parent = emptyenv())
  body <- '{"errors":{"assignment_override_students":[{"attribute":"assignment_override_students","type":"taken","message":"already belongs to an assignment override"}]}}'
  use_override_api(request, list(json_response(body, status = 400L)))
  expect_error(create_assignment_override(20, 300, c(111, 222)),
               "rejected the new override for assignment 300 in course 20 \\(HTTP 400\\): .*already belongs to an assignment override")
  expect_length(request$calls, 1)

  request <- new.env(parent = emptyenv())
  use_override_api(request, list(json_response('{"errors":["unknown student ids: [\\"999\\"]"]}',
                                               status = 400L)))
  expect_error(create_assignment_override(20, 300, 999), "unknown student ids")
})

test_that("a create that Canvas stores differently is an error showing both", {
  request <- new.env(parent = emptyenv())
  stored <- adhoc_override(student_ids = list(111),
                           due_at = "2026-12-14T05:59:59Z")
  use_override_api(request, list(json_response(list(id = 900)), json_response(stored)))
  err <- tryCatch(create_assignment_override(20, 300, c(111, 222),
                                             due_at = "2026-12-14T06:00:00Z",
                                             lock_at = NA),
                  error = conditionMessage)
  expect_match(err, "created override 900")
  expect_match(err, "student_ids: intended 111, 222; stored 111", fixed = TRUE)
  expect_match(err, "due_at: intended 2026-12-14T06:00:00Z; stored 2026-12-14T05:59:59Z",
               fixed = TRUE)
  expect_match(err, "lock_at: intended no date; stored not overridden", fixed = TRUE)
  expect_false(grepl("unlock_at", err))
})

test_that("verification compares dates as instants, not strings", {
  request <- new.env(parent = emptyenv())
  stored <- adhoc_override(due_at = "2026-12-13T23:59:00-06:00")
  use_override_api(request, list(json_response(list(id = 900)), json_response(stored)))
  expect_message(create_assignment_override(20, 300, c(111, 222),
                                            due_at = "2026-12-14T05:59:00Z"),
                 "verified")
})

test_that("update_assignment_override sends the current state merged with the changes", {
  request <- new.env(parent = emptyenv())
  current <- adhoc_override(title = "Extra time", unlock_at = "2026-12-07T14:00:00Z",
                            lock_at = NULL)
  current$student_ids <- list(111, 222)
  stored <- current
  stored$due_at <- "2026-12-15T05:59:00Z"
  use_override_api(request, list(json_response(current), json_response(stored),
                                 json_response(stored)))

  expect_message(
    update_assignment_override(20, 300, 900, due_at = "2026-12-15T05:59:00Z"),
    "Override 900 of assignment 300 in course 20 updated and verified")

  expect_identical(purrr::map_chr(request$calls, "type"), c("GET", "PUT", "GET"))
  put <- request$calls[[2]]
  expect_identical(put$url, stringr::str_c(override_base, "/900"))
  expect_identical(put$dots$check, FALSE)
  args <- put$args
  # The full set of students and the title are kept...
  expect_identical(unname(unlist(args[names(args) == "assignment_override[student_ids][]"])),
                   c("111", "222"))
  expect_identical(args[["assignment_override[title]"]], "Extra time")
  # ... the unchanged dates are re-sent, an overridden "no date" as "" ...
  expect_identical(args[["assignment_override[unlock_at]"]], "2026-12-07T14:00:00Z")
  expect_identical(args[["assignment_override[lock_at]"]], "")
  # ... and only the change is new.
  expect_identical(args[["assignment_override[due_at]"]], "2026-12-15T05:59:00Z")
})

test_that("update_assignment_override does not start overriding dates it was not given", {
  request <- new.env(parent = emptyenv())
  current <- adhoc_override()
  stored <- adhoc_override(student_ids = list(111, 333))
  use_override_api(request, list(json_response(current), json_response(stored),
                                 json_response(stored)))
  suppressMessages(update_assignment_override(20, 300, 900, student_ids = c(111, 333)))
  args <- request$calls[[2]]$args
  expect_identical(names(args), c("assignment_override[student_ids][]",
                                  "assignment_override[student_ids][]",
                                  "assignment_override[title]"))
  expect_identical(unname(unlist(args[1:2])), c("111", "333"))
})

test_that("an update that Canvas does not store is an error", {
  request <- new.env(parent = emptyenv())
  current <- adhoc_override(due_at = "2026-12-14T05:59:00Z")
  use_override_api(request, list(json_response(current), json_response(current),
                                 json_response(current)))
  expect_error(update_assignment_override(20, 300, 900, due_at = "2026-12-16T05:59:00Z"),
               "due_at: intended 2026-12-16T05:59:00Z; stored 2026-12-14T05:59:00Z")
})

test_that("a section override's dates can be updated, but not its students", {
  request <- new.env(parent = emptyenv())
  current <- list(id = 901, assignment_id = 300, title = "Section 2",
                  course_section_id = 40, due_at = "2026-12-14T05:59:00Z")
  stored <- current
  stored$lock_at <- "2026-12-20T05:59:00Z"
  use_override_api(request, list(json_response(current), json_response(stored),
                                 json_response(stored)))
  suppressMessages(update_assignment_override(20, 300, 901, lock_at = "2026-12-20T05:59:00Z"))
  expect_identical(names(request$calls[[2]]$args),
                   c("assignment_override[due_at]", "assignment_override[lock_at]"))

  request <- new.env(parent = emptyenv())
  use_override_api(request, list(json_response(current)))
  expect_error(update_assignment_override(20, 300, 901, student_ids = 111),
               "section or group override")
  expect_length(request$calls, 1)
})

test_that("a 400 on update is surfaced", {
  request <- new.env(parent = emptyenv())
  use_override_api(request, list(
    json_response(adhoc_override()),
    json_response('{"errors":{"due_at":[{"attribute":"due_at","message":"must be before lock date"}]}}',
                  status = 400L)))
  expect_error(update_assignment_override(20, 300, 900, due_at = "2026-12-30T05:59:00Z"),
               "rejected the update to override 900.*HTTP 400.*due_at: must be before lock date")
  expect_length(request$calls, 2)
})

test_that("delete_assignment_override deletes only the override named", {
  request <- new.env(parent = emptyenv())
  use_override_api(request, list(json_response(adhoc_override())))
  expect_message(result <- delete_assignment_override(20, 300, 900),
                 "Override 900 of assignment 300 in course 20 deleted")
  expect_length(request$calls, 1)
  expect_identical(request$calls[[1]]$type, "DELETE")
  expect_identical(request$calls[[1]]$url, stringr::str_c(override_base, "/900"))
  expect_identical(result$id, 900L)

  request <- new.env(parent = emptyenv())
  use_override_api(request, list(json_response('{"errors":[{"message":"The specified resource does not exist."}]}',
                                               status = 404L)))
  expect_error(delete_assignment_override(20, 300, 901), "HTTP 404.*does not exist")
})

test_that("get_assignment_overrides follows every page", {
  page2 <- stringr::str_c(override_base, "?page=bookmark:abc&per_page=100")
  first <- json_response(
    list(adhoc_override(due_at = "2026-12-14T05:59:00Z", lock_at = NULL)),
    url = stringr::str_c(override_base, "?per_page=100"),
    link = stringr::str_c("<", page2, '>; rel="next"'))
  second <- json_response(
    list(list(id = 901, assignment_id = 300, title = "Section 2",
              course_section_id = 40, unlock_at = "2026-12-07T14:00:00Z")),
    url = page2)
  request <- new.env(parent = emptyenv())
  use_override_api(request, list(first, second))

  result <- get_assignment_overrides(20, 300)

  expect_identical(request$calls[[1]]$url, override_base)
  expect_identical(request$calls[[1]]$args, list(per_page = 100))
  expect_identical(request$calls[[2]]$url, page2)
  expect_s3_class(result, "data.frame")
  expect_identical(result$id, c(900, 901))
  expect_identical(result$title, c("2 students", "Section 2"))
  expect_identical(result$student_ids, list(c(111, 222), NULL))
  expect_identical(result$course_section_id, c(NA, 40))
  expect_identical(result$due_at, c("2026-12-14T05:59:00Z", NA))
  expect_identical(result$unlock_at, c(NA, "2026-12-07T14:00:00Z"))
  expect_identical(result$lock_at, c(NA_character_, NA_character_))
  expect_identical(result$due_at_overridden, c(TRUE, FALSE))
  expect_identical(result$lock_at_overridden, c(TRUE, FALSE))
})

test_that("get_assignment_overrides returns an empty data frame with all columns", {
  request <- new.env(parent = emptyenv())
  use_override_api(request, list(json_response("[]")))
  result <- get_assignment_overrides(20, 300)
  expect_identical(nrow(result), 0L)
  expect_true(all(c("id", "title", "student_ids", "due_at", "unlock_at", "lock_at")
                  %in% names(result)))
})
