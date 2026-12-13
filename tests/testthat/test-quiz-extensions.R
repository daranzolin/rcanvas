# Quiz extensions, fully mocked: every request goes through canvas_query(),
# which records it and answers from a queue of responses.
extensions_url <- "https://canvas.example.edu/api/v1/courses/20/quizzes/5001/extensions"
quiz_submissions_url <- "https://canvas.example.edu/api/v1/courses/20/quizzes/5001/submissions"

ext_json_response <- function(body, status = 200L, url = extensions_url) {
  httr:::response(
    url = url, status_code = status,
    headers = list(`content-type` = "application/json"),
    content = charToRaw(if (is.character(body)) body else
      as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")))
  )
}

use_extension_api <- function(request, responses, env = parent.frame()) {
  request$calls <- list()
  local_mocked_bindings(
    make_canvas_url = function(...) {
      stringr::str_c(c("https://canvas.example.edu/api/v1", ...), collapse = "/")
    },
    canvas_query = function(urlx, args = NULL, type = "GET", ...) {
      request$calls[[length(request$calls) + 1]] <-
        list(url = urlx, args = args, type = type, dots = list(...))
      i <- length(request$calls)
      if (i > length(responses)) stop("unexpected request ", type, " ", urlx)
      responses[[i]]
    },
    .package = "rcanvas", .env = env
  )
}

extension <- function(user_id, extra_attempts = NULL, extra_time = NULL,
                      manually_unlocked = FALSE) {
  list(user_id = user_id, quiz_id = 5001, extra_attempts = extra_attempts,
       extra_time = extra_time, manually_unlocked = manually_unlocked,
       end_at = NULL)
}

extensions_response <- function(...) {
  ext_json_response(list(quiz_extensions = list(...)))
}

submissions_response <- function(...) {
  ext_json_response(list(quiz_submissions = list(...)), url = quiz_submissions_url)
}

quiz_submission <- function(user_id, extra_attempts = NULL, extra_time = NULL) {
  list(id = 70000 + user_id, quiz_id = 5001, user_id = user_id,
       extra_attempts = extra_attempts, extra_time = extra_time)
}

test_that("set_quiz_extensions sends repeated keys per user in order, recycling scalars", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(
    extensions_response(extension(222, 1, 15), extension(111, 1, 30)),
    submissions_response(quiz_submission(111, 1, 30), quiz_submission(222, 1, 15))))

  expect_message(
    result <- set_quiz_extensions(20, 5001, user_ids = c(111, 222),
                                  extra_attempts = 1, extra_time = c(30, 15)),
    "Extensions set for quiz 5001 in course 20 for 2 users and verified")

  post <- request$calls[[1]]
  expect_identical(post$type, "POST")
  expect_identical(post$url, extensions_url)
  expect_identical(post$dots$check, FALSE)
  expect_identical(names(post$args), rep(c(
    "quiz_extensions[][user_id]", "quiz_extensions[][extra_attempts]",
    "quiz_extensions[][extra_time]"), 2))
  expect_identical(unname(unlist(post$args)),
                   c("111", "1", "30", "222", "1", "15"))

  get <- request$calls[[2]]
  expect_identical(get$type, "GET")
  expect_identical(get$url, quiz_submissions_url)

  # Rows follow user_ids, not Canvas's order.
  expect_identical(result$user_id, c("111", "222"))
  expect_identical(result$extra_time, c(30, 15))
  expect_identical(result$read_back, c(TRUE, TRUE))
})

test_that("the repeated quiz_extensions keys survive httr's form encoding", {
  args <- .rcanvas_extension_args(c("1", "2", "3"),
                                  list(extra_attempts = c(1, 1, 2),
                                       manually_unlocked = c(TRUE, FALSE, TRUE)))
  form <- rawToChar(httr:::body_config(args, "form")$options$postfields)
  expect_identical(lengths(regmatches(form, gregexpr("%5Buser_id%5D=", form))), 3L)
  expect_match(form, paste0(
    "quiz_extensions%5B%5D%5Buser_id%5D=1&quiz_extensions%5B%5D%5Bextra_attempts%5D=1&",
    "quiz_extensions%5B%5D%5Bmanually_unlocked%5D=true&",
    "quiz_extensions%5B%5D%5Buser_id%5D=2"), fixed = TRUE)
})

test_that("set_quiz_extensions validates its arguments before any request", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list())
  expect_error(set_quiz_extensions(20, 5001, 111), "at least one of")
  expect_error(set_quiz_extensions(20, 5001, 111, extra_attempts = -1),
               "non-negative whole numbers")
  expect_error(set_quiz_extensions(20, 5001, 111, extra_time = 1.5),
               "non-negative whole numbers")
  expect_error(set_quiz_extensions(20, 5001, 111, extra_time = NA_real_),
               "non-negative whole numbers")
  expect_error(set_quiz_extensions(20, 5001, 111, extra_attempts = "1"),
               "non-negative whole numbers")
  expect_error(set_quiz_extensions(20, 5001, c(111, 222, 333),
                                   extra_time = c(10, 20)),
               "length 1 or the length of `user_ids` \\(3\\), not 2")
  expect_error(set_quiz_extensions(20, 5001, c(111, 111), extra_attempts = 1),
               "duplicates: 111")
  expect_error(set_quiz_extensions(20, 5001, 111, manually_unlocked = NA),
               "TRUE or FALSE")
  expect_error(set_quiz_extensions(20, 5001, 111, extend_from_now = 10,
                                   extend_from_end_at = 10), "at most one")
  expect_error(set_quiz_extensions(20, 5001, "abc", extra_attempts = 1),
               "Canvas ids")
  expect_length(request$calls, 0)
})

test_that("users without a quiz submission are tolerated and reported", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(
    extensions_response(extension(111, 1), extension(222, 1)),
    submissions_response(quiz_submission(111, 1))))

  messages <- character()
  result <- withCallingHandlers(
    set_quiz_extensions(20, 5001, c(111, 222), extra_attempts = 1),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_match(messages[[2]], "no quiz submission yet\\): users 222")
  expect_identical(result$read_back, c(TRUE, FALSE))
})

test_that("extra_attempts = 0 matches Canvas's null", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(
    extensions_response(extension(111, NULL)),
    submissions_response(quiz_submission(111, NULL))))
  expect_message(set_quiz_extensions(20, 5001, 111, extra_attempts = 0),
                 "verified")
})

test_that("a mismatch in Canvas's answer is an error naming user and field", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(
    extensions_response(extension(111, 1), extension(222, 0))))
  expect_error(set_quiz_extensions(20, 5001, c(111, 222), extra_attempts = 1),
               "answer for quiz 5001 in course 20 does not match.*user 222 extra_attempts: sent 1, stored 0")
  expect_length(request$calls, 1)
})

test_that("a user missing from Canvas's answer is an error", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(extensions_response(extension(111, 1))))
  expect_error(set_quiz_extensions(20, 5001, c(111, 222), extra_attempts = 1),
               "does not include users 222")
})

test_that("a mismatch on read-back is an error naming user and field", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(
    extensions_response(extension(111, 1, 30), extension(222, 1, 30)),
    submissions_response(quiz_submission(111, 1, 30), quiz_submission(222, 1, NULL))))
  expect_error(
    set_quiz_extensions(20, 5001, c(111, 222), extra_attempts = 1, extra_time = 30),
    "submissions for quiz 5001 in course 20 do not store.*user 222 extra_time: sent 30, stored none")
})

test_that("Canvas's 400 is reported with its message", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(ext_json_response(
    list(errors = list(list(message = "invalid extension"))), status = 400L)))
  expect_error(set_quiz_extensions(20, 5001, 111, extra_attempts = 1),
               "Canvas rejected the extensions for quiz 5001 in course 20 \\(HTTP 400\\): invalid extension")
})

test_that("verify = FALSE skips the checks and the read-back", {
  request <- new.env(parent = emptyenv())
  use_extension_api(request, list(extensions_response(extension(111, 0))))
  result <- set_quiz_extensions(20, 5001, 111, extra_attempts = 1, verify = FALSE)
  expect_length(request$calls, 1)
  expect_identical(result$read_back, NA)
  expect_identical(result$extra_attempts, 0)
})
