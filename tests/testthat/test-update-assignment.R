mock_assignment_put <- function(request, status, body) {
  list(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      stringr::str_c(c("https://canvas.example.edu/api/v1", ...),
                     collapse = "/")
    },
    canvas_query = function(url, args = NULL, type = "GET", ...) {
      request$url <- url
      request$args <- args
      request$type <- type
      request$extra <- list(...)
      httr:::response(
        url = url, status_code = status,
        headers = list(`content-type` = "application/json"),
        content = charToRaw(body)
      )
    }
  )
}

test_that("update_assignment sends only requested assignment fields", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_assignment_put(request, 200,
                                '{"id": 12345, "lock_at": null, "published": false}'),
            .package = "rcanvas"))

  expect_message(
    result <- update_assignment(20, 12345, due_at = "2026-12-14T05:59:00Z",
                                lock_at = "", published = FALSE,
                                omit_from_final_grade = TRUE),
    "Assignment 12345 updated in course 20"
  )

  expect_equal(request$url_parts, list("courses", 20, "assignments", 12345))
  expect_identical(request$type, "PUT")
  expect_identical(request$extra$check, FALSE)
  expect_named(request$args, c("assignment[due_at]", "assignment[lock_at]",
                               "assignment[published]",
                               "assignment[omit_from_final_grade]"))
  expect_identical(request$args[["assignment[due_at]"]], "2026-12-14T05:59:00Z")
  expect_identical(request$args[["assignment[lock_at]"]], "")
  expect_identical(request$args[["assignment[published]"]], FALSE)
  expect_identical(result$id, 12345L)
  expect_null(result$lock_at)
})

test_that("update_assignment surfaces Canvas validation errors", {
  request <- new.env(parent = emptyenv())
  body <- '{"errors": {"due_at": [{"attribute": "due_at",
    "type": "must be between availability dates",
    "message": "must be between availability dates"}]}}'
  do.call(local_mocked_bindings,
          c(mock_assignment_put(request, 400, body), .package = "rcanvas"))

  expect_error(
    update_assignment(20, 12345, unlock_at = "2026-12-15T06:00:00Z",
                      lock_at = "2026-12-16T06:00:00Z"),
    "assignment 12345 in course 20 \\(HTTP 400\\): due_at: must be between availability dates"
  )
})

test_that("update_assignment reports list-style errors and bare statuses", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_assignment_put(request, 401,
                                '{"errors": [{"message": "user not authorized to perform that action"}]}'),
            .package = "rcanvas"))
  expect_error(update_assignment(20, 12345, name = "Exam 3"),
               "HTTP 401\\): user not authorized")

  do.call(local_mocked_bindings,
          c(mock_assignment_put(request, 500, "<html>oops</html>"),
            .package = "rcanvas"))
  expect_error(update_assignment(20, 12345, name = "Exam 3"),
               "\\(HTTP 500\\)$")
})

test_that("update_assignment validates its arguments", {
  expect_error(update_assignment(20, 12345), "at least one assignment field")
  expect_error(update_assignment(20, 12345, name = c("a", "b")),
               "single value")
})

test_that("canvas_query can return an error response unchecked", {
  local_mocked_bindings(
    check_token = function() "token",
    .package = "rcanvas"
  )
  # canvas_query dispatches to the imported httr verb by name.
  local_mocked_bindings(
    PUT = function(...) httr:::response(status_code = 400L,
                                        content = charToRaw("{}")),
    .package = "rcanvas"
  )
  resp <- canvas_query("https://canvas.example.edu/api/v1/x", list(a = 1),
                       "PUT", check = FALSE)
  expect_identical(httr::status_code(resp), 400L)
  expect_error(canvas_query("https://canvas.example.edu/api/v1/x",
                            list(a = 1), "PUT"), "400")
})
