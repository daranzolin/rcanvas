# download_file(), fully mocked: file metadata through canvas_query(), each
# download request through .rcanvas_http_get(), which writes the body to the
# temporary path the way httr::write_disk() does.
canvas_root <- "https://canvas.example.edu"

download_response <- function(url, status = 200L, headers = list()) {
  httr:::response(url = url, status_code = status, headers = headers,
                  content = raw())
}

# `routes` maps a URL to list(status, headers, body); requests are recorded in
# `request$gets`.
mock_download_api <- function(request, routes, metadata = NULL) {
  request$gets <- list()
  request$queries <- list()
  list(
    check_token = function() "SECRET-TOKEN",
    canvas_url = function() stringr::str_c(canvas_root, "/api/v1"),
    make_canvas_url = function(...) {
      stringr::str_c(c(stringr::str_c(canvas_root, "/api/v1"), ...), collapse = "/")
    },
    canvas_query = function(urlx, args = NULL, type = "GET", ...) {
      request$queries[[length(request$queries) + 1]] <-
        list(url = urlx, type = type, dots = list(...))
      httr:::response(url = urlx, status_code = 200L,
                      headers = list(`content-type` = "application/json"),
                      content = charToRaw(jsonlite::toJSON(metadata, auto_unbox = TRUE)))
    },
    .rcanvas_http_get = function(url, config, path) {
      request$gets[[length(request$gets) + 1]] <-
        list(url = url, config = config, path = path)
      route <- routes[[url]]
      if (is.null(route)) stop("unexpected download URL ", url)
      writeBin(charToRaw(route$body %||% ""), path)
      download_response(url, route$status %||% 200L, route$headers %||% list())
    }
  )
}

pdf_body <- "%PDF-1.4 fake pdf"

attachment <- function(url = "https://canvas.example.edu/files/101/download?verifier=v1",
                       name = "Doctor note.pdf", size = nchar(pdf_body), id = 101) {
  list(id = id, display_name = name, filename = "doctor_note.pdf",
       `content-type` = "application/pdf", url = url, size = size)
}

auth_header <- function(get) unname(get$config$headers["Authorization"])

test_that("download_file saves a File object by its url and display_name", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment()
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(
      body = pdf_body, headers = list(`content-type` = "application/pdf"))), file$url)),
    .package = "rcanvas"))

  path <- download_file(file, dest_dir = dir)

  expect_identical(path, file.path(normalizePath(dir), "Doctor note.pdf"))
  expect_identical(readChar(path, 100), pdf_body)
  expect_length(request$queries, 0)
  expect_length(request$gets, 1)
  expect_identical(request$gets[[1]]$url, file$url)
  expect_identical(auth_header(request$gets[[1]]), "Bearer SECRET-TOKEN")
  expect_identical(request$gets[[1]]$config$options$followlocation, 0L)
  # Only the saved file is left: the temporary file was renamed.
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "Doctor note.pdf")
})

test_that("download_file looks up an id with GET files/:id first", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  meta <- attachment(url = "https://canvas.example.edu/files/55/download?download_frd=1",
                     name = "syllabus.pdf", id = 55)
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(body = pdf_body)), meta$url),
                      metadata = meta),
    .package = "rcanvas"))

  for (id in list(55, "55")) {
    path <- download_file(id, dest_dir = dir, overwrite = TRUE)
    expect_identical(basename(path), "syllabus.pdf")
  }
  expect_identical(request$queries[[1]]$url, "https://canvas.example.edu/api/v1/files/55")
  expect_identical(request$queries[[1]]$type, "GET")
  expect_identical(request$queries[[1]]$dots$check, FALSE)
  expect_identical(request$queries[[2]]$url, "https://canvas.example.edu/api/v1/files/55")
})

test_that("download_file rejects input that is neither an id nor a File object", {
  for (bad in list(c(1, 2), "abc", NA, list(display_name = "x.pdf"))) {
    expect_error(download_file(bad, withr::local_tempdir()),
                 "file id|neither")
  }
})

test_that("download_file sanitizes names and never leaves dest_dir", {
  expect_identical(.rcanvas_safe_file_name("../../etc/passwd"), "_.._etc_passwd")
  expect_identical(.rcanvas_safe_file_name("..\\..\\boot.ini"), "_.._boot.ini")
  expect_identical(.rcanvas_safe_file_name("/abs/path.pdf"), "_abs_path.pdf")
  expect_identical(.rcanvas_safe_file_name("a\nb\tc\001.pdf"), "abc.pdf")
  expect_identical(.rcanvas_safe_file_name("C:note?.pdf"), "C_note_.pdf")
  expect_identical(.rcanvas_safe_file_name(".."), "download")
  expect_identical(.rcanvas_safe_file_name(" .hidden "), "hidden")
  expect_identical(.rcanvas_safe_file_name(NA, "file-9"), "file-9")

  for (name in c("../../escape.pdf", "/tmp/escape.pdf", "sub/../../escape.pdf")) {
    request <- new.env(parent = emptyenv())
    parent <- withr::local_tempdir()
    dir <- file.path(parent, "dest")
    file <- attachment(name = name)
    do.call(local_mocked_bindings, c(
      mock_download_api(request, setNames(list(list(body = pdf_body)), file$url)),
      .package = "rcanvas"))
    path <- download_file(file, dest_dir = dir)
    expect_identical(normalizePath(dirname(path)), normalizePath(dir))
    expect_identical(list.files(parent), "dest")
    expect_length(list.files(dir), 1)
  }
})

test_that("download_file uses file_name, sanitized, instead of display_name", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment()
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(body = pdf_body)), file$url)),
    .package = "rcanvas"))
  path <- download_file(file, dir, file_name = "../renamed.pdf")
  expect_identical(basename(path), "_renamed.pdf")
})

test_that("download_file refuses to overwrite unless asked", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment()
  writeLines("keep me", file.path(dir, "Doctor note.pdf"))
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(body = pdf_body)), file$url)),
    .package = "rcanvas"))

  expect_error(download_file(file, dir), "already exists")
  expect_length(request$gets, 0)
  expect_identical(readLines(file.path(dir, "Doctor note.pdf")), "keep me")

  download_file(file, dir, overwrite = TRUE)
  expect_identical(readChar(file.path(dir, "Doctor note.pdf"), 100), pdf_body)
})

test_that("download_file follows an off-origin redirect without the token", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment()
  s3 <- "https://instructure-uploads.s3.amazonaws.com/account/101/note.pdf?X-Amz-Signature=s"
  routes <- list()
  routes[[file$url]] <- list(status = 302L, headers = list(location = "/files/101/download_frd"))
  routes[["https://canvas.example.edu/files/101/download_frd"]] <-
    list(status = 302L, headers = list(location = s3))
  routes[[s3]] <- list(body = pdf_body, headers = list(`content-type` = "application/pdf"))
  do.call(local_mocked_bindings, c(mock_download_api(request, routes),
                                   .package = "rcanvas"))

  download_file(file, dir)

  urls <- purrr::map_chr(request$gets, "url")
  expect_identical(urls, c(file$url, "https://canvas.example.edu/files/101/download_frd", s3))
  # The relative redirect stays on Canvas and keeps the token; S3 gets none.
  expect_identical(auth_header(request$gets[[1]]), "Bearer SECRET-TOKEN")
  expect_identical(auth_header(request$gets[[2]]), "Bearer SECRET-TOKEN")
  expect_false("Authorization" %in% names(request$gets[[3]]$config$headers))
  expect_false(any(grepl("SECRET", unlist(request$gets[[3]]$config))))
})

test_that("download_file sends no token to look-alike origins", {
  for (target in c("http://canvas.example.edu/files/1/x",
                   "https://canvas.example.edu:8443/files/1/x",
                   "https://canvas.example.edu.evil.com/files/1/x",
                   "https://evil.example.com/files/1/x")) {
    request <- new.env(parent = emptyenv())
    dir <- withr::local_tempdir()
    file <- attachment()
    routes <- list()
    routes[[file$url]] <- list(status = 301L, headers = list(location = target))
    routes[[target]] <- list(body = pdf_body)
    do.call(local_mocked_bindings, c(mock_download_api(request, routes),
                                     .package = "rcanvas"))
    download_file(file, dir)
    expect_false("Authorization" %in% names(request$gets[[2]]$config$headers))
  }
})

test_that("a File object url off the Canvas origin gets no token", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment(url = "https://inst-fs.example.com/files/blob?token=t")
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(body = pdf_body)), file$url)),
    .package = "rcanvas"))
  download_file(file, dir)
  expect_false("Authorization" %in% names(request$gets[[1]]$config$headers))
})

test_that("download_file stops after five redirects and leaves no file", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment(url = "https://canvas.example.edu/r/0")
  routes <- list()
  for (i in 0:10) {
    routes[[stringr::str_c("https://canvas.example.edu/r/", i)]] <-
      list(status = 302L, headers = list(location = stringr::str_c("/r/", i + 1)))
  }
  do.call(local_mocked_bindings, c(mock_download_api(request, routes),
                                   .package = "rcanvas"))

  expect_error(download_file(file, dir), "more than 5 redirects")
  expect_length(request$gets, 6)
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0)
})

test_that("download_file needs a Location on a redirect", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment()
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(status = 302L)), file$url)),
    .package = "rcanvas"))
  expect_error(download_file(file, dir), "without a Location")
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0)
})

test_that("download_file rejects an HTML page instead of the expected file", {
  html <- "<!DOCTYPE html><html><body>Log in to Canvas</body></html>"
  # By content type, and by content when the type is missing.
  for (headers in list(list(`content-type` = "text/html; charset=utf-8"), list())) {
    request <- new.env(parent = emptyenv())
    dir <- withr::local_tempdir()
    file <- attachment(size = NULL)
    do.call(local_mocked_bindings, c(
      mock_download_api(request, setNames(list(list(body = html, headers = headers)), file$url)),
      .package = "rcanvas"))
    expect_error(download_file(file, dir), "HTML page")
    expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0)
  }
})

test_that("download_file accepts HTML when an HTML file was expected", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  html <- "<html><body>saved page</body></html>"
  file <- attachment(name = "page.html", size = nchar(html))
  file$`content-type` <- "text/html"
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(
      body = html, headers = list(`content-type` = "text/html"))), file$url)),
    .package = "rcanvas"))
  expect_identical(basename(download_file(file, dir)), "page.html")
})

test_that("download_file rejects a size mismatch and HTTP errors, leaving no file", {
  cases <- list(
    list(route = list(body = "%PDF-1.4 trunc"), error = "received 14 bytes.*17 bytes"),
    list(route = list(status = 403L, body = "denied"), error = "HTTP 403"),
    list(route = list(status = 404L), error = "HTTP 404")
  )
  for (case in cases) {
    request <- new.env(parent = emptyenv())
    dir <- withr::local_tempdir()
    file <- attachment()
    do.call(local_mocked_bindings, c(
      mock_download_api(request, setNames(list(case$route), file$url)),
      .package = "rcanvas"))
    expect_error(download_file(file, dir), case$error)
    expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0)
  }
})

test_that("download_file removes the temporary file when the request fails", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment()
  local_mocked_bindings(
    check_token = function() "SECRET-TOKEN",
    canvas_url = function() "https://canvas.example.edu/api/v1",
    .rcanvas_http_get = function(url, config, path) {
      writeBin(charToRaw("partial"), path)
      request$path <- path
      stop("connection reset")
    },
    .package = "rcanvas")
  expect_error(download_file(file, dir), "connection reset")
  expect_false(file.exists(request$path))
  expect_identical(dirname(request$path), normalizePath(dir))
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0)
})

test_that("error messages do not show the verifier", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  file <- attachment()
  do.call(local_mocked_bindings, c(
    mock_download_api(request, setNames(list(list(status = 500L)), file$url)),
    .package = "rcanvas"))
  err <- tryCatch(download_file(file, dir), error = conditionMessage)
  expect_false(grepl("verifier|v1", err))
})

test_that("download_conversation_attachments saves each attachment once with unique names", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  a1 <- attachment(url = "https://canvas.example.edu/files/101/download?verifier=a", id = 101,
                   name = "note.pdf")
  a2 <- attachment(url = "https://canvas.example.edu/files/102/download?verifier=b", id = 102,
                   name = "NOTE.pdf")
  a3 <- attachment(url = "https://canvas.example.edu/files/103/download?verifier=c", id = 103,
                   name = "schedule.pdf")
  conversation <- list(id = 9, messages = list(
    list(id = 3, author_id = 7, created_at = "2026-12-09T10:00:00Z", generated = FALSE,
         attachments = list(a2, a1)),
    list(id = 2, author_id = 1, created_at = "2026-12-08T10:00:00Z", generated = TRUE,
         attachments = list(a3)),
    list(id = 1, author_id = 7, created_at = "2026-12-07T10:00:00Z", generated = FALSE,
         attachments = list(a1, a3)),
    list(id = 0, author_id = 7, created_at = "2026-12-06T10:00:00Z", generated = FALSE,
         attachments = list())
  ))
  routes <- list()
  for (a in list(a1, a2, a3)) routes[[a$url]] <- list(body = pdf_body)
  do.call(local_mocked_bindings, c(
    mock_download_api(request, routes),
    list(get_conversation = function(conversation_id, auto_mark_as_read = TRUE, ...) {
      request$conversation <- list(id = conversation_id, mark = auto_mark_as_read)
      conversation
    }),
    .package = "rcanvas"))

  result <- download_conversation_attachments(9, dir)

  expect_identical(request$conversation, list(id = 9, mark = FALSE))
  expect_s3_class(result, "data.frame")
  expect_named(result, c("message_id", "author_id", "created_at", "file_id",
                         "display_name", "path"))
  expect_identical(result$file_id, c("102", "101", "103"))
  expect_identical(result$message_id, c("3", "3", "1"))
  expect_identical(result$author_id, c("7", "7", "7"))
  expect_identical(result$display_name, c("NOTE.pdf", "note.pdf", "schedule.pdf"))
  expect_identical(basename(result$path), c("NOTE-102.pdf", "note-101.pdf", "schedule.pdf"))
  expect_true(all(file.exists(result$path)))
  expect_length(request$gets, 3)
})

test_that("download_conversation_attachments checks every target before downloading", {
  request <- new.env(parent = emptyenv())
  dir <- withr::local_tempdir()
  a1 <- attachment(id = 101, name = "a.pdf")
  a2 <- attachment(url = "https://canvas.example.edu/files/102/download", id = 102,
                   name = "b.pdf")
  writeLines("existing", file.path(dir, "b.pdf"))
  conversation <- list(messages = list(list(id = 1, author_id = 7, attachments = list(a1, a2))))
  do.call(local_mocked_bindings, c(
    mock_download_api(request, list()),
    list(get_conversation = function(...) conversation),
    .package = "rcanvas"))
  expect_error(download_conversation_attachments(5, dir), "already exist.*b.pdf")
  expect_length(request$gets, 0)
})

test_that("download_conversation_attachments returns no rows without attachments", {
  local_mocked_bindings(
    get_conversation = function(...) list(messages = list(list(id = 1, attachments = list()))),
    .package = "rcanvas")
  expect_message(result <- download_conversation_attachments(5, withr::local_tempdir()),
                 "no attachments")
  expect_identical(nrow(result), 0L)
  expect_named(result, c("message_id", "author_id", "created_at", "file_id",
                         "display_name", "path"))
})
