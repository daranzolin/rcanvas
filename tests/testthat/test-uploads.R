# Canvas's three-step file upload, fully mocked: step 1 and step 3 go through
# canvas_query() (Canvas token), step 2 through .rcanvas_http_post() (no
# token). Fake responses carry a `kind` that parse_canvas_json() dispatches on.
fake_response <- function(status, kind = NULL, location = NULL) {
  structure(list(status_code = status, kind = kind,
                 headers = if (is.null(location)) list() else
                   list(location = location)),
            class = "response")
}

mock_upload_api <- function(request, step2, step1 = fake_response(200, "init"),
                            step3 = fake_response(200, "confirmed"),
                            init = list(upload_url = "https://inst-fs.example.com/upload/abc",
                                        upload_params = list(key = "k/1", policy = "p",
                                                             `x-amz-signature` = "sig",
                                                             filename = "notes.txt"))) {
  request$queries <- list()
  request$posts <- list()
  list(
    check_token = function() stop("the Canvas token must not be read in step 2"),
    canvas_url = function() "https://canvas.example.edu/api/v1",
    make_canvas_url = function(...) {
      stringr::str_c(c("https://canvas.example.edu/api/v1", ...), collapse = "/")
    },
    canvas_query = function(urlx, args = NULL, type = "GET", ...) {
      request$queries[[length(request$queries) + 1]] <-
        list(url = urlx, args = args, type = type, dots = list(...))
      if (identical(type, "POST")) step1 else step3
    },
    .rcanvas_http_post = function(url, body, config) {
      request$posts[[length(request$posts) + 1]] <-
        list(url = url, body = body, config = config)
      step2
    },
    parse_canvas_json = function(x) {
      switch(x$kind,
             init = init,
             uploaded = list(id = 777, display_name = "notes.txt"),
             confirmed = list(id = 778, display_name = "notes.txt"),
             noid = list(display_name = "notes.txt"),
             stop("unexpected parse"))
    }
  )
}

local_upload_file <- function(env = parent.frame()) {
  path <- tempfile("notes", fileext = ".txt")
  writeLines("hello", path)
  withr::defer(unlink(path), envir = env)
  path
}

test_that("canvas_upload posts upload_params as form fields, file last, without auth", {
  request <- new.env(parent = emptyenv())
  path <- local_upload_file()
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(201, "uploaded")),
            .package = "rcanvas"))

  file <- canvas_upload("https://canvas.example.edu/api/v1/users/self/files",
                        path, list(parent_folder_path = "x", on_duplicate = NULL))

  expect_identical(file$id, 777)
  # Step 1: Canvas, with the token (canvas_query), name and size.
  expect_length(request$queries, 1)
  step1 <- request$queries[[1]]
  expect_identical(step1$type, "POST")
  expect_identical(step1$url, "https://canvas.example.edu/api/v1/users/self/files")
  expect_identical(step1$args$name, basename(path))
  expect_equal(step1$args$size, file.info(path)$size)
  expect_identical(step1$args$parent_folder_path, "x")
  expect_false("on_duplicate" %in% names(step1$args))
  # Step 2: the upload URL, upload_params in the multipart body, file last.
  expect_length(request$posts, 1)
  step2 <- request$posts[[1]]
  expect_identical(step2$url, "https://inst-fs.example.com/upload/abc")
  expect_identical(names(step2$body),
                   c("key", "policy", "x-amz-signature", "filename", "file"))
  expect_identical(step2$body$key, "k/1")
  expect_identical(step2$body$`x-amz-signature`, "sig")
  expect_s3_class(step2$body$file, "form_file")
  expect_identical(normalizePath(step2$body$file$path), normalizePath(path))
  # No Authorization header, and redirects are not followed.
  expect_false("Authorization" %in% names(step2$config$headers))
  expect_identical(step2$config$options$followlocation, 0L)
})

test_that("canvas_upload confirms a redirect on the Canvas origin with auth", {
  request <- new.env(parent = emptyenv())
  path <- local_upload_file()
  location <- "https://canvas.example.edu/api/v1/files/778/create_success?uuid=u"
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(302, location = location)),
            .package = "rcanvas"))

  file <- canvas_upload("https://canvas.example.edu/api/v1/users/self/files", path)

  expect_identical(file$id, 778)
  expect_length(request$queries, 2)
  expect_identical(request$queries[[2]]$type, "GET")
  expect_identical(request$queries[[2]]$url, location)
})

test_that("canvas_upload resolves a relative confirmation path on the Canvas host", {
  request <- new.env(parent = emptyenv())
  path <- local_upload_file()
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(303, location = "/api/v1/files/778/create_success")),
            .package = "rcanvas"))

  canvas_upload("https://canvas.example.edu/api/v1/users/self/files", path)

  expect_identical(request$queries[[2]]$url,
                   "https://canvas.example.edu/api/v1/files/778/create_success")
})

test_that("canvas_upload refuses to confirm a redirect to another origin", {
  path <- local_upload_file()
  for (location in c("https://evil.example.com/api/v1/files/1/create_success",
                     "http://canvas.example.edu/api/v1/files/1/create_success",
                     "https://canvas.example.edu:8443/api/v1/files/1",
                     "//evil.example.com/files/1")) {
    request <- new.env(parent = emptyenv())
    do.call(local_mocked_bindings,
            c(mock_upload_api(request, fake_response(302, location = location)),
              .package = "rcanvas"))
    expect_error(
      canvas_upload("https://canvas.example.edu/api/v1/users/self/files", path),
      "not the Canvas origin"
    )
    expect_length(request$queries, 1)
  }
})

test_that("canvas_upload stops with a clear error at each failing step", {
  path <- local_upload_file()
  url <- "https://canvas.example.edu/api/v1/users/self/files"

  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(201, "uploaded"),
                            step1 = fake_response(403, "init")),
            .package = "rcanvas"))
  expect_error(canvas_upload(url, path), "refused the upload request.*HTTP 403")
  expect_length(request$posts, 0)

  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(201, "uploaded"),
                            init = list(upload_params = list())),
            .package = "rcanvas"))
  expect_error(canvas_upload(url, path), "did not return an upload URL")
  expect_length(request$posts, 0)

  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(400)), .package = "rcanvas"))
  expect_error(canvas_upload(url, path), "failed \\(HTTP 400\\)")

  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(302)), .package = "rcanvas"))
  expect_error(canvas_upload(url, path), "without a Location")

  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_upload_api(request,
                            fake_response(302, location = "https://canvas.example.edu/api/v1/files/1"),
                            step3 = fake_response(404)),
            .package = "rcanvas"))
  expect_error(canvas_upload(url, path), "did not confirm the upload.*HTTP 404")

  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(201, "noid")), .package = "rcanvas"))
  expect_error(canvas_upload(url, path), "File object with an id")
})

test_that("canvas_upload checks the file before contacting Canvas", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(201, "uploaded")),
            .package = "rcanvas"))
  expect_error(canvas_upload("https://canvas.example.edu/api/v1/users/self/files",
                             file.path(tempdir(), "does-not-exist.pdf")),
               "File not found")
  expect_error(canvas_upload("u", tempdir()), "File not found")
  expect_error(canvas_upload("u", c("a", "b")), "single file path")
  expect_length(request$queries, 0)
})

test_that("upload_conversation_attachment uploads to the conversation attachments folder", {
  request <- new.env(parent = emptyenv())
  path <- local_upload_file()
  do.call(local_mocked_bindings,
          c(mock_upload_api(request, fake_response(201, "uploaded")),
            .package = "rcanvas"))

  expect_invisible(file <- upload_conversation_attachment(path))
  expect_identical(file$id, 777)
  step1 <- request$queries[[1]]
  expect_identical(step1$url, "https://canvas.example.edu/api/v1/users/self/files")
  expect_identical(step1$args$parent_folder_path, "conversation attachments")
  expect_identical(step1$args$on_duplicate, "rename")
})
