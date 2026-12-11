pagination_response <- function(url, link = NULL, status = 200L) {
  structure(list(url = url, headers = list(link = link), status_code = status),
            class = "response")
}

test_that("paginate keeps a single page with or without a Link header", {
  url <- "https://canvas.example.edu/api/v1/courses?page=1"
  local_mocked_bindings(canvas_query = function(...) stop("Unexpected request"),
                        .package = "rcanvas")
  for (header in list(NULL, paste0("<", url, '>; rel="current"'))) {
    first <- pagination_response(url, header)
    expect_identical(paginate(first, FALSE), list(first))
  }
})

test_that("paginate GETs each exact next link once, whether or not there is a last link", {
  first_url <- "https://canvas.example.edu/api/v1/courses?page=1"
  cursor <- "https://canvas.example.edu/api/v1/courses?foo%5B%5D=a,b&page=bookmark%3Axy_%2F"
  numbered <- "https://canvas.example.edu/api/v1/courses?per_page=20&page=5"
  final <- "https://canvas.example.edu/api/v1/courses?page=99"
  first <- pagination_response(first_url, paste0("<", cursor, '>; rel="next", <', final, '>; rel="last"'))
  second <- pagination_response(cursor, paste0("<", numbered, '>; rel="next"'))
  third <- pagination_response(numbered)
  calls <- character()
  local_mocked_bindings(canvas_query = function(url, args = NULL, type, retry_429) {
    expect_identical(type, "GET")
    expect_null(args)
    expect_identical(retry_429, 3)
    calls <<- c(calls, url)
    list(second, third)[[length(calls)]]
  }, .package = "rcanvas")
  expect_identical(paginate(first, FALSE), list(first, second, third))
  expect_identical(calls, c(cursor, numbered))
})

test_that("paginate fails instead of returning a partial list", {
  first_url <- "https://canvas.example.edu/api/v1/courses?page=1"
  next_url <- "https://canvas.example.edu/api/v1/courses?page=2"
  first <- pagination_response(first_url, paste0("<", next_url, '>; rel="next"'))
  local_mocked_bindings(canvas_query = function(...) pagination_response(next_url, status = 503L),
                        .package = "rcanvas")
  expect_error(paginate(first, FALSE), "503")
})

test_that("paginate refuses a repeated link and never fetches a different origin", {
  url <- "https://canvas.example.edu/api/v1/courses"
  local_mocked_bindings(canvas_query = function(...) stop("Unexpected request"),
                        .package = "rcanvas")
  expect_error(paginate(pagination_response(url, paste0("<", url, '>; rel="next"')), FALSE), "repeated")
  wrong_origin <- '<https://other.example.edu/api/v1/courses?page=2>; rel="next"'
  expect_error(paginate(pagination_response(url, wrong_origin), FALSE), "different origin")
})
