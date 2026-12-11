# import_qti_file(), fully mocked. canvas_query() records every Canvas call;
# parse_canvas_json() answers the POST that creates the migration;
# .rcanvas_json() answers the GETs from `states` (successive migration
# reads, the last one repeating) and the issues list. Sleeps are recorded and
# the clock advances by each sleep, so timeouts need no real waiting.
mock_qti_api <- function(request, states = "completed", issues = list(),
                         created = NULL, upload = TRUE) {
  request$calls <- list()
  request$sleeps <- numeric()
  request$uploads <- list()
  request$reads <- 0
  request$clock <- 0
  if (is.null(created)) {
    created <- list(
      id = 41, workflow_state = "pre_processing",
      progress_url = "https://canvas.example.edu/api/v1/progress/9",
      pre_attachment = list(
        upload_url = "https://inst-fs.example.com/upload/xyz",
        upload_params = list(filename = "bank.zip", content_type = "application/zip")
      )
    )
  }
  mocks <- list(
    check_token = function() stop("the Canvas token must not be read in the upload step"),
    canvas_url = function() "https://canvas.example.edu/api/v1",
    make_canvas_url = function(...) {
      stringr::str_c(c("https://canvas.example.edu/api/v1", ...), collapse = "/")
    },
    canvas_query = function(urlx, args = NULL, type = "GET", ...) {
      request$calls[[length(request$calls) + 1]] <-
        list(url = urlx, args = args, type = type)
      structure(list(status_code = if (identical(type, "POST")) 200 else 200,
                     url = urlx, headers = list()),
                class = "response")
    },
    parse_canvas_json = function(x) created,
    .rcanvas_json = function(x) {
      if (grepl("migration_issues$", x$url)) return(issues)
      request$reads <- request$reads + 1
      list(id = 41, workflow_state = states[[min(request$reads, length(states))]])
    },
    .rcanvas_next_link = function(response) NULL,
    .rcanvas_sleep = function(seconds) {
      request$sleeps <- c(request$sleeps, seconds)
      request$clock <- request$clock + seconds
    },
    .rcanvas_now = function() as.POSIXct(request$clock, origin = "1970-01-01", tz = "UTC")
  )
  if (upload) {
    mocks$canvas_upload_to <- function(pre, file_name) {
      request$uploads[[length(request$uploads) + 1]] <-
        list(pre = pre, file_name = file_name)
      list(id = 500)
    }
  }
  mocks
}

local_qti_zip <- function(env = parent.frame(), ext = ".zip") {
  path <- tempfile("bank", fileext = ext)
  writeLines("PK", path)
  withr::defer(unlink(path), envir = env)
  path
}

test_that("import_qti_file posts a qti_converter migration with wrapped settings", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  do.call(local_mocked_bindings, c(mock_qti_api(request), .package = "rcanvas"))

  result <- import_qti_file(20, path, question_bank_name = "Exam 1",
                            question_bank_id = 77, overwrite_quizzes = TRUE)

  post <- request$calls[[1]]
  expect_identical(post$type, "POST")
  expect_identical(post$url,
                   "https://canvas.example.edu/api/v1/courses/20/content_migrations")
  expect_identical(post$args$migration_type, "qti_converter")
  expect_identical(post$args[["pre_attachment[name]"]], basename(path))
  expect_equal(post$args[["pre_attachment[size]"]], file.info(path)$size)
  expect_identical(post$args[["settings[question_bank_name]"]], "Exam 1")
  expect_equal(post$args[["settings[question_bank_id]"]], 77)
  expect_identical(post$args[["settings[overwrite_quizzes]"]], "true")
  expect_false(any(c("question_bank_name", "question_bank_id", "overwrite_quizzes",
                     "settings") %in% names(post$args)))

  expect_identical(result$workflow_state, "completed")
  expect_identical(result$migration$id, 41)
})

test_that("import_qti_file omits settings that are not given", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  do.call(local_mocked_bindings, c(mock_qti_api(request), .package = "rcanvas"))

  import_qti_file(20, path, overwrite_quizzes = FALSE)

  post <- request$calls[[1]]
  expect_setequal(names(post$args),
                  c("migration_type", "pre_attachment[name]",
                    "pre_attachment[size]", "settings[overwrite_quizzes]"))
  expect_identical(post$args[["settings[overwrite_quizzes]"]], "false")
})

test_that("import_qti_file uploads to the pre_attachment with the shared upload step", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  do.call(local_mocked_bindings,
          c(mock_qti_api(request, upload = FALSE),
            .rcanvas_http_post = function(url, body, config) {
              request$post <- list(url = url, body = body, config = config)
              structure(list(status_code = 201, headers = list(), kind = "file"),
                        class = "response")
            },
            .package = "rcanvas"))
  # parse_canvas_json answers both the migration POST and the upload's JSON.
  local_mocked_bindings(
    parse_canvas_json = function(x) {
      if (identical(x$kind, "file")) return(list(id = 500))
      list(id = 41, workflow_state = "pre_processing",
           pre_attachment = list(upload_url = "https://inst-fs.example.com/upload/xyz",
                                 upload_params = list(filename = "bank.zip",
                                                      content_type = "application/zip")))
    },
    .package = "rcanvas"
  )

  import_qti_file(20, path)

  expect_identical(request$post$url, "https://inst-fs.example.com/upload/xyz")
  expect_identical(names(request$post$body), c("filename", "content_type", "file"))
  expect_s3_class(request$post$body$file, "form_file")
  expect_false("Authorization" %in% names(request$post$config$headers))
  expect_identical(request$post$config$options$followlocation, 0L)
})

test_that("import_qti_file polls the migration until completed and returns its issues", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  issues <- list(list(id = 1, issue_type = "warning",
                      description = "Missing image", workflow_state = "active"))
  do.call(local_mocked_bindings,
          c(mock_qti_api(request, states = c("queued", "running", "completed"),
                         issues = issues),
            .package = "rcanvas"))

  result <- import_qti_file(20, path, poll_interval = 2)

  expect_length(request$uploads, 1)
  expect_identical(request$uploads[[1]]$file_name, path)
  expect_identical(request$uploads[[1]]$pre$upload_url,
                   "https://inst-fs.example.com/upload/xyz")
  expect_identical(request$sleeps, c(2, 2, 2))
  reads <- purrr::keep(request$calls, function(call) identical(call$type, "GET"))
  urls <- purrr::map_chr(reads, "url")
  expect_identical(urls[1:3], rep(
    "https://canvas.example.edu/api/v1/courses/20/content_migrations/41", 3))
  expect_identical(urls[4],
                   "https://canvas.example.edu/api/v1/courses/20/content_migrations/41/migration_issues")
  expect_identical(result$workflow_state, "completed")
  expect_identical(result$issues, issues)
  expect_identical(result$migration, list(id = 41, workflow_state = "completed"))
})

test_that("import_qti_file stops on a failed migration and lists its issues", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  issues <- list(list(issue_type = "error", description = "Import failed",
                      error_message = "Invalid QTI manifest"))
  do.call(local_mocked_bindings,
          c(mock_qti_api(request, states = c("running", "failed"), issues = issues),
            .package = "rcanvas"))

  expect_error(import_qti_file(20, path, poll_interval = 0),
               "content migration 41\\) failed\\. Issues:\n- error: Import failed \\(Invalid QTI manifest\\)")

  request2 <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_qti_api(request2, states = "failed"), .package = "rcanvas"))
  expect_error(import_qti_file(20, path), "failed, with no migration issues")
})

test_that("import_qti_file times out", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  do.call(local_mocked_bindings,
          c(mock_qti_api(request, states = "running"), .package = "rcanvas"))

  expect_error(import_qti_file(20, path, poll_interval = 5, timeout = 12),
               "still running after 12 seconds")
  expect_identical(request$sleeps, c(5, 5, 5))
  expect_false(any(grepl("migration_issues", purrr::map_chr(request$calls, "url"))))
})

test_that("import_qti_file returns after the upload when wait = FALSE", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  do.call(local_mocked_bindings, c(mock_qti_api(request), .package = "rcanvas"))

  result <- import_qti_file(20, path, wait = FALSE)

  expect_length(request$calls, 1)
  expect_length(request$uploads, 1)
  expect_length(request$sleeps, 0)
  expect_identical(result$workflow_state, "pre_processing")
  expect_null(result$issues)
})

test_that("import_qti_file validates its input before contacting Canvas", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings, c(mock_qti_api(request), .package = "rcanvas"))

  expect_error(import_qti_file(20, file.path(tempdir(), "missing.zip")), "File not found")
  expect_error(import_qti_file(20, local_qti_zip(ext = ".xml")), "must be a .zip")
  expect_error(import_qti_file(20, local_qti_zip(), overwrite_quizzes = "yes"),
               "overwrite_quizzes")
  expect_error(import_qti_file(20, local_qti_zip(), poll_interval = -1), "poll_interval")
  expect_error(import_qti_file(20, local_qti_zip(), timeout = NA), "timeout")
  expect_length(request$calls, 0)
})

test_that("import_qti_file stops when Canvas does not offer an upload", {
  request <- new.env(parent = emptyenv())
  path <- local_qti_zip()
  do.call(local_mocked_bindings,
          c(mock_qti_api(request, created = list(id = 41, pre_attachment = list(
            message = "file size exceeds quota"))),
            .package = "rcanvas"))
  expect_error(import_qti_file(20, path), "file size exceeds quota")
  expect_length(request$uploads, 0)

  request2 <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_qti_api(request2, created = list(errors = list())),
            .package = "rcanvas"))
  expect_error(import_qti_file(20, path), "did not return a content migration")
})
