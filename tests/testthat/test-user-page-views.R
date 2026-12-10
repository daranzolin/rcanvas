page_view_json <- '[
  {"id": "a1", "created_at": "2026-12-09T15:00:00Z",
   "url": "https://canvas.example.edu/courses/20/quizzes/101",
   "context_type": "Course", "asset_type": "Quizzes::Quiz",
   "remote_ip": "129.7.1.1", "user_agent": "Mozilla/5.0",
   "interaction_seconds": 12.5, "participated": true,
   "links": {"user": 17, "context": 20, "asset": 101,
             "real_user": null, "account": 1}},
  {"id": "a2", "created_at": "2026-12-09T15:01:00Z",
   "url": "https://canvas.example.edu/courses/20",
   "context_type": "Course", "asset_type": null,
   "remote_ip": "129.7.1.1", "user_agent": "Mozilla/5.0",
   "interaction_seconds": null, "participated": false,
   "links": {"user": 17, "context": 20, "asset": null,
             "real_user": null, "account": 1}}
]'

test_that("get_user_page_views pages through views in a time window", {
  request <- new.env(parent = emptyenv())
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/users/17/page_views"
    },
    process_response = function(url, args) {
      request$args <- args
      jsonlite::fromJSON(page_view_json, flatten = TRUE)
    },
    .package = "rcanvas"
  )

  result <- get_user_page_views(
    17, start_time = "2026-12-09T00:00:00Z",
    end_time = as.POSIXct("2026-12-09 18:00:00", tz = "America/Chicago")
  )

  expect_equal(request$url_parts, list("users", 17, "page_views"))
  expect_identical(request$args$per_page, 100)
  expect_identical(request$args$start_time, "2026-12-09T00:00:00Z")
  expect_identical(request$args$end_time, "2026-12-10T00:00:00Z")
  expect_true(all(rcanvas:::page_view_columns %in% names(result)))
  expect_equal(result$links.context, c(20, 20))
  expect_equal(result$links.asset, c(101, NA))
  expect_equal(result$asset_type, c("Quizzes::Quiz", NA))
  expect_equal(result$interaction_seconds, c(12.5, NA))
  expect_equal(result$participated, c(TRUE, FALSE))
  expect_true(all(is.na(result$links.real_user)))
})

test_that("get_user_page_views omits unset times and keeps columns when empty", {
  request <- new.env(parent = emptyenv())
  local_mocked_bindings(
    make_canvas_url = function(...) "https://canvas.example.edu/api/v1/users/17/page_views",
    process_response = function(url, args) {
      request$args <- args
      dplyr::bind_rows(list())
    },
    .package = "rcanvas"
  )

  result <- get_user_page_views(17)

  expect_null(request$args$start_time)
  expect_null(request$args$end_time)
  expect_equal(nrow(result), 0)
  expect_true(all(rcanvas:::page_view_columns %in% names(result)))
  expect_error(get_user_page_views(17, start_time = c("a", "b")),
               "start_time")
})

test_that("get_user_page_views explains a 403 for non-admin tokens", {
  local_mocked_bindings(
    make_canvas_url = function(...) "https://canvas.example.edu/api/v1/users/17/page_views",
    canvas_query = function(url, args = NULL, type = "GET", ...) {
      httr::stop_for_status(httr:::response(
        url = url, status_code = 403L, content = charToRaw("{}")
      ))
    },
    .package = "rcanvas"
  )

  expect_error(get_user_page_views(17),
               "user 17 \\(HTTP 403\\).*account administrators")
})

test_that("get_user_page_views leaves other HTTP errors alone", {
  local_mocked_bindings(
    make_canvas_url = function(...) "https://canvas.example.edu/api/v1/users/17/page_views",
    canvas_query = function(url, args = NULL, type = "GET", ...) {
      httr::stop_for_status(httr:::response(
        url = url, status_code = 404L, content = charToRaw("{}")
      ))
    },
    .package = "rcanvas"
  )

  expect_error(get_user_page_views(17), class = "http_404")
})
