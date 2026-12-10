quiz_json <- '[
  {"id": 101, "title": "Exam 1", "published": true,
   "unlock_at": "2026-09-28T13:00:00Z", "lock_at": "2026-10-02T04:59:00Z",
   "due_at": null, "ip_filter": "129.7.0.0/16", "access_code": null,
   "assignment_id": 9001, "time_limit": 60, "allowed_attempts": 1},
  {"id": 102, "title": "Syllabus Quiz", "published": false,
   "unlock_at": null, "lock_at": null, "due_at": "2026-09-01T04:59:00Z",
   "ip_filter": null, "access_code": "abc", "assignment_id": null,
   "time_limit": null, "allowed_attempts": -1}
]'

test_that("get_course_quizzes pages through quizzes with an optional search", {
  request <- new.env(parent = emptyenv())
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/courses/20/quizzes"
    },
    process_response = function(url, args) {
      request$url <- url
      request$args <- args
      jsonlite::fromJSON(quiz_json, flatten = TRUE)
    },
    .package = "rcanvas"
  )

  result <- get_course_quizzes(20, search_term = "Exam")

  expect_equal(request$url_parts, list("courses", 20, "quizzes"))
  expect_identical(request$args$per_page, 100)
  expect_identical(request$args$search_term, "Exam")
  expect_s3_class(result, "data.frame")
  expect_true(all(rcanvas:::quiz_columns %in% names(result)))
  expect_equal(result$id, c(101, 102))
  expect_equal(result$published, c(TRUE, FALSE))
  expect_equal(result$ip_filter, c("129.7.0.0/16", NA))
  expect_equal(result$access_code, c(NA, "abc"))
  expect_equal(result$assignment_id, c(9001, NA))
  expect_equal(result$time_limit, c(60, NA))
  expect_equal(result$due_at, c(NA, "2026-09-01T04:59:00Z"))
})

test_that("get_course_quizzes omits search_term by default", {
  request <- new.env(parent = emptyenv())
  local_mocked_bindings(
    make_canvas_url = function(...) "https://canvas.example.edu/api/v1/courses/20/quizzes",
    process_response = function(url, args) {
      request$args <- args
      jsonlite::fromJSON(quiz_json, flatten = TRUE)
    },
    .package = "rcanvas"
  )

  get_course_quizzes(20)

  expect_null(request$args$search_term)
  expect_error(get_course_quizzes(20, search_term = c("a", "b")),
               "search_term")
})

test_that("get_course_quizzes keeps the expected columns when Canvas omits them", {
  local_mocked_bindings(
    make_canvas_url = function(...) "https://canvas.example.edu/api/v1/courses/20/quizzes",
    process_response = function(url, args) {
      data.frame(id = 101, title = "Exam 1")
    },
    .package = "rcanvas"
  )

  result <- get_course_quizzes(20)
  expect_true(all(rcanvas:::quiz_columns %in% names(result)))
  expect_true(is.na(result$ip_filter))
  expect_true(is.na(result$allowed_attempts))

  local_mocked_bindings(
    process_response = function(url, args) dplyr::bind_rows(list()),
    .package = "rcanvas"
  )
  empty <- get_course_quizzes(20)
  expect_equal(nrow(empty), 0)
  expect_true(all(rcanvas:::quiz_columns %in% names(empty)))
})

test_that("get_quiz returns one quiz as a list", {
  request <- new.env(parent = emptyenv())
  response <- structure(list(status_code = 200), class = "response")
  parsed <- list(id = 101, title = "Exam 1", due_at = NULL)
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/courses/20/quizzes/101"
    },
    canvas_query = function(url, args = NULL, type = "GET") {
      request$url <- url
      request$type <- type
      response
    },
    parse_canvas_json = function(x) parsed,
    .package = "rcanvas"
  )

  result <- get_quiz(20, 101)

  expect_identical(result, parsed)
  expect_equal(request$url_parts, list("courses", 20, "quizzes", 101))
  expect_identical(request$type, "GET")
})
