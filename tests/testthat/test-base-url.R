# canvas_url() has no trailing slash, so every URL must be joined with one.
# Several functions once pasted the path straight onto it, producing
# ".../api/v1courses/..." and a 404 from Canvas.
local_url_capture <- function(request, env = parent.frame()) {
  request$urls <- character()
  local_mocked_bindings(
    canvas_url = function() "https://canvas.example.edu/api/v1",
    process_response = function(url, args) {
      request$urls <- c(request$urls, url)
      data.frame(id = 1)
    },
    canvas_query = function(url, args = NULL, type = "GET") {
      request$urls <- c(request$urls, url)
      structure(list(status_code = 200, url = url), class = "response")
    },
    .package = "rcanvas", .env = env
  )
  local_mocked_bindings(stop_for_status = function(...) invisible(NULL),
                        .package = "httr", .env = env)
}

test_that("do_query joins the base URL and endpoint with a slash", {
  request <- new.env(parent = emptyenv())
  local_url_capture(request)

  do_query(c("courses", 20, "assignments"))
  do_query("/courses/20/assignments")
  do_query("announcements", process_response = FALSE)
  do_query("https://other.example.edu/api/v1/x")

  expect_identical(request$urls, c(
    "https://canvas.example.edu/api/v1/courses/20/assignments",
    "https://canvas.example.edu/api/v1/courses/20/assignments",
    "https://canvas.example.edu/api/v1/announcements",
    "https://other.example.edu/api/v1/x"
  ))
})

test_that("page, course-list and outcome functions build well-formed URLs", {
  request <- new.env(parent = emptyenv())
  local_url_capture(request)

  show_wpage_front(20)
  get_wpages_list(20)
  get_wpage(20, "syllabus")
  suppressMessages(create_wpage(20, "Guide", "<p>x</p>"))
  get_term_course_list(term_id = 5, acc_id = 1)
  get_term_course_list(acc_id = 1)
  get_outcome_results(20)

  expect_identical(request$urls, c(
    "https://canvas.example.edu/api/v1/courses/20/front_page",
    "https://canvas.example.edu/api/v1/courses/20/pages",
    "https://canvas.example.edu/api/v1/courses/20/pages/syllabus",
    "https://canvas.example.edu/api/v1/courses/20/pages",
    "https://canvas.example.edu/api/v1/accounts/1/courses?enrollment_term_id=5",
    "https://canvas.example.edu/api/v1/accounts/1/courses",
    "https://canvas.example.edu/api/v1/courses/20/outcome_results"
  ))
})

test_that("no function pastes a path straight onto canvas_url()", {
  files <- list.files(test_path("..", "..", "R"), full.names = TRUE)
  skip_if(length(files) == 0, "package sources not available")
  code <- unlist(lapply(files, readLines))
  expect_false(any(grepl("paste0\\(canvas_url\\(\\), *(\"[^/]|[a-z])", code)))
})
