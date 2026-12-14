test_that("get_conversations filters the Canvas Inbox by course", {
  request <- new.env(parent = emptyenv())
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/conversations"
    },
    process_response = function(url, args) {
      request$url <- url
      request$args <- args
      data.frame(id = 1)
    },
    .package = "rcanvas"
  )

  result <- get_conversations(course_id = c(20, "course_21"))

  expect_s3_class(result, "data.frame")
  expect_equal(request$url_parts, list("conversations"))
  expect_equal(request$url, "https://canvas.example.edu/api/v1/conversations")
  expect_null(request$args$scope)
  filters <- request$args[names(request$args) == "filter[]"] %>%
    unlist(use.names = FALSE)
  expect_equal(filters, c("course_20", "course_21"))
  expect_identical(request$args$filter_mode, "and")
})

test_that("get_conversations passes unread scope and include values", {
  request <- new.env(parent = emptyenv())
  local_mocked_bindings(
    make_canvas_url = function(...) "https://canvas.example.edu/api/v1/conversations",
    process_response = function(url, args) {
      request$args <- args
      data.frame(id = 1)
    },
    .package = "rcanvas"
  )

  get_conversations(scope = "unread", include = "uuid")

  expect_identical(request$args$scope, "unread")
  expect_null(request$args$filter_mode)
  expect_identical(request$args[["include[]"]], "uuid")
})

test_that("get_conversation does not mark messages read by default", {
  request <- new.env(parent = emptyenv())
  response <- structure(list(status_code = 200), class = "response")
  parsed <- list(id = 123, subject = "Question")
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/conversations/123"
    },
    canvas_query = function(url, args = NULL, type = "GET") {
      request$url <- url
      request$args <- args
      request$type <- type
      response
    },
    parse_canvas_json = function(x) parsed,
    .package = "rcanvas"
  )

  result <- get_conversation(123)

  expect_identical(result, parsed)
  expect_equal(request$url_parts, list("conversations", 123))
  expect_identical(request$type, "GET")
  expect_identical(request$args$auto_mark_as_read, FALSE)
})

test_that("update_conversation sends only requested fields", {
  request <- new.env(parent = emptyenv())
  response <- structure(list(status_code = 200), class = "response")
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/conversations/123"
    },
    canvas_query = function(url, args = NULL, type = "GET") {
      request$url <- url
      request$args <- args
      request$type <- type
      response
    },
    .package = "rcanvas"
  )

  result <- update_conversation(123, workflow_state = "unread", starred = TRUE)

  expect_identical(result, response)
  expect_equal(request$url_parts, list("conversations", 123))
  expect_identical(request$type, "PUT")
  expect_named(request$args,
               c("conversation[workflow_state]", "conversation[starred]"))
  expect_identical(request$args[["conversation[workflow_state]"]], "unread")
  expect_identical(request$args[["conversation[starred]"]], TRUE)
})

test_that("update_conversation validates changes", {
  expect_error(update_conversation(123), "at least one")
  expect_error(update_conversation(123, workflow_state = "inbox"),
               "workflow_state")
})

test_that("create_conversation repeats recipient parameters", {
  request <- new.env(parent = emptyenv())
  response <- structure(list(status_code = 201), class = "response")
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/conversations"
    },
    canvas_query = function(url, args = NULL, type = "GET") {
      request$url <- url
      request$args <- args
      request$type <- type
      response
    },
    parse_canvas_json = function(x) list(list(id = 5, audience = list(17, 18))),
    .package = "rcanvas"
  )

  result <- create_conversation(
    c(17, 18), "Welcome", "Hello", course_id = 20,
    group_conversation = TRUE, verify = FALSE
  )

  expect_identical(result, list(list(id = 5, audience = list(17, 18))))
  expect_equal(request$url_parts, list("conversations"))
  expect_identical(request$type, "POST")
  recipients <- request$args[names(request$args) == "recipients[]"] %>%
    unlist(use.names = FALSE)
  expect_equal(recipients, c("17", "18"))
  expect_identical(request$args$subject, "Welcome")
  expect_identical(request$args$body, "Hello")
  expect_identical(request$args$group_conversation, TRUE)
  expect_identical(request$args$context_code, "course_20")
})

test_that("reply_conversation replies to all recipients by default", {
  request <- new.env(parent = emptyenv())
  response <- structure(list(status_code = 200), class = "response")
  local_mocked_bindings(
    make_canvas_url = function(...) {
      request$url_parts <- list(...)
      "https://canvas.example.edu/api/v1/conversations/123/add_message"
    },
    canvas_query = function(url, args = NULL, type = "GET") {
      request$url <- url
      request$args <- args
      request$type <- type
      response
    },
    .package = "rcanvas"
  )

  result <- reply_conversation(123, "Thanks")

  expect_identical(result, response)
  expect_equal(request$url_parts, list("conversations", 123, "add_message"))
  expect_identical(request$type, "POST")
  expect_named(request$args, "body")
  expect_identical(request$args$body, "Thanks")
})

test_that("conversation helpers validate arguments", {
  expect_error(get_conversations(scope = "all"), "scope")
  expect_error(create_conversation(character(), body = "Hello"), "recipient")
  expect_error(create_conversation(1, body = "Hello", mode = "later"), "mode")
})

# Canvas can answer 201 yet leave a recipient out of the conversation
# (observed 2026-09-27 with an actively enrolled, messageable student), and
# the POST body can even list a recipient that the stored conversation lacks
# (observed 2026-12-10). Verification therefore re-reads the conversation.
# Canvas can also drop a participant moments after a read showed everyone
# (observed 2026-12-10), so verification waits and reads several times.
# `stored` is a list of successive GET conversation results; the last one
# repeats. Sleeps are recorded in `request$sleeps`, never taken.
mock_conversation_api <- function(request, created, stored = list(),
                                   added = NULL) {
  request$calls <- list()
  request$reads <- 0
  request$sleeps <- numeric()
  list(
    .rcanvas_sleep = function(seconds) {
      request$sleeps <- c(request$sleeps, seconds)
    },
    make_canvas_url = function(...) {
      stringr::str_c(c("https://canvas.example.edu/api/v1", ...),
                     collapse = "/")
    },
    canvas_query = function(url, args = NULL, type = "GET") {
      request$calls[[length(request$calls) + 1]] <-
        list(url = url, args = args, type = type)
      structure(list(url = url), class = "response")
    },
    parse_canvas_json = function(x) {
      if (grepl("add_recipients$", x$url)) return(added)
      if (grepl("users/self$", x$url)) return(list(id = 60912))
      if (grepl("conversations/[0-9]+$", x$url)) {
        request$reads <- request$reads + 1
        return(stored[[min(request$reads, length(stored))]])
      }
      created
    }
  )
}

stored_conversation <- function(participants, message_ids = participants,
                                 id = 5) {
  list(
    id = id,
    participants = purrr::map(participants, function(p) list(id = p)),
    messages = list(list(id = 900, author_id = 60912, generated = FALSE,
                         participating_user_ids = as.list(message_ids)))
  )
}

test_that("create_conversation verifies the stored conversation without repair when complete", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18)))
  stored <- stored_conversation(c(60912, 17, 18))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, list(stored)),
            .package = "rcanvas"))

  result <- create_conversation(c(17, 18), "Hi", "Hello",
                                group_conversation = TRUE)

  expect_identical(result, list(stored))
  expect_length(request$calls, 5)
  for (read in request$calls[2:5]) {
    expect_identical(read$type, "GET")
    expect_match(read$url, "conversations/5$")
    expect_identical(read$args$auto_mark_as_read, FALSE)
  }
  # A group conversation is read 4 times, each wait doubling: 75 seconds.
  expect_identical(request$sleeps, c(5, 10, 20, 40))
  expect_false(any(grepl("add_recipients",
                         purrr::map_chr(request$calls, "url"))))
})

test_that("create_conversation repairs a recipient the POST response listed but Canvas did not store", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18),
                       participants = list(list(id = 60912), list(id = 17),
                                           list(id = 18))))
  before <- stored_conversation(c(60912, 18))
  after <- stored_conversation(c(60912, 18, 17))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, list(before, after)),
            .package = "rcanvas"))

  expect_message(
    result <- create_conversation(c(17, 18), "Hi", "Hello", course_id = 20,
                                  group_conversation = TRUE),
    "left recipient\\(s\\) 17 out of conversation 5"
  )

  expect_identical(result, list(after))
  expect_length(request$calls, 7)
  expect_identical(request$calls[[1]]$type, "POST")
  expect_match(request$calls[[2]]$url, "conversations/5$")
  repair <- request$calls[[3]]
  expect_identical(repair$type, "POST")
  expect_match(repair$url, "conversations/5/add_recipients$")
  expect_equal(unlist(repair$args[names(repair$args) == "recipients[]"],
                      use.names = FALSE), "17")
  for (read in request$calls[4:7]) {
    expect_match(read$url, "conversations/5$")
    expect_identical(read$type, "GET")
  }
  # One delayed read found the gap; the repair was re-verified with 4 more.
  expect_identical(request$sleeps, c(5, 5, 10, 20, 40))
})

test_that("create_conversation requires recipients on the original message", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18)))
  before <- stored_conversation(c(60912, 17, 18), message_ids = c(60912, 18))
  after <- stored_conversation(c(60912, 17, 18))
  after$messages <- c(
    list(list(id = 901, generated = TRUE, participating_user_ids = list())),
    after$messages
  )
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, list(before, after)),
            .package = "rcanvas"))

  expect_message(
    result <- create_conversation(c(17, 18), "Hi", "Hello",
                                  group_conversation = TRUE),
    "left recipient\\(s\\) 17"
  )
  expect_identical(result, list(after))
  expect_length(request$calls, 7)
})

test_that("create_conversation errors when a repair does not take", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18)))
  stored <- stored_conversation(c(60912, 18))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, list(stored)),
            .package = "rcanvas"))

  expect_error(
    suppressMessages(create_conversation(c(17, 18), "Hi", "Hello",
                                         group_conversation = TRUE)),
    "Recipient\\(s\\) 17 are still missing from conversation 5"
  )
  expect_length(request$calls, 4)
})

test_that("create_conversation warns instead of repairing private conversations", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(18)))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(stored_conversation(c(60912, 18)))),
            .package = "rcanvas"))

  expect_warning(create_conversation(c(17, 18), "Hi", "Hello"),
                 "did not include recipient\\(s\\) 17 in conversation\\(s\\) 5")
  expect_length(request$calls, 2)
})

test_that("create_conversation warns without repairing when repair = FALSE", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18)))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(stored_conversation(c(60912, 18)))),
            .package = "rcanvas"))

  expect_warning(create_conversation(c(17, 18), "Hi", "Hello",
                                     group_conversation = TRUE,
                                     repair = FALSE),
                 "did not include recipient\\(s\\) 17")
  expect_length(request$calls, 2)
})

test_that("create_conversation verifies each private conversation", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5), list(id = 6))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, rep(list(
            stored_conversation(c(60912, 17), id = 5),
            stored_conversation(c(60912, 18), id = 6)
          ), 3)), .package = "rcanvas"))

  expect_silent(create_conversation(c(17, 18), "Hi", "Hello",
                                    verify_delay = 0))
  # Private conversations are read twice each by default.
  expect_length(request$calls, 5)
  expect_length(request$sleeps, 0)
  expect_match(request$calls[[2]]$url, "conversations/5$")
  expect_match(request$calls[[3]]$url, "conversations/6$")
})

test_that("create_conversation skips verification when asked or async", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list()), .package = "rcanvas"))

  expect_silent(create_conversation(c(17, 18), "Hi", "Hello", mode = "async"))
  expect_silent(create_conversation(c(17, 18), "Hi", "Hello",
                                    group_conversation = TRUE, verify = FALSE))
  expect_length(request$calls, 2)
})

test_that("create_conversation only verifies numeric user ids", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(18)))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(stored_conversation(c(60912, 18)))),
            .package = "rcanvas"))

  expect_silent(create_conversation(c("course_20_students", 18), "Hi",
                                    "Hello", group_conversation = TRUE))
  expect_length(request$calls, 5)

  request2 <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request2, created), .package = "rcanvas"))
  expect_silent(create_conversation("course_20_students", "Hi", "Hello"))
  expect_length(request2$calls, 1)
})

test_that("add_conversation_recipients posts repeated recipient parameters", {
  request <- new.env(parent = emptyenv())
  refreshed <- list(id = 5, audience = list(17, 18, 19))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, NULL, added = refreshed),
            .package = "rcanvas"))

  result <- add_conversation_recipients(5, c(17, 19))

  expect_identical(result, refreshed)
  call <- request$calls[[1]]
  expect_identical(call$type, "POST")
  expect_match(call$url, "conversations/5/add_recipients$")
  expect_equal(unlist(call$args[names(call$args) == "recipients[]"],
                      use.names = FALSE), c("17", "19"))
  expect_error(add_conversation_recipients(5, integer()), "recipient")
})

test_that("create_conversation counts the sender, whom Canvas omits from audience", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(),
                       participants = list(list(id = 60912, name = "Me"))))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(stored_conversation(60912))),
            .package = "rcanvas"))

  expect_silent(create_conversation(60912, "Hi", "Hello",
                                    group_conversation = TRUE))
  expect_length(request$calls, 5)
})

test_that("create_conversation repairs a recipient dropped after a read that showed everyone", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(99491, 111481)))
  everyone <- stored_conversation(c(60912, 99491, 111481))
  dropped <- stored_conversation(c(60912, 99491))
  repaired <- stored_conversation(c(60912, 99491, 111481))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(everyone, dropped, repaired)),
            .package = "rcanvas"))

  expect_message(
    result <- create_conversation(c(99491, 111481), "Hi", "Hello",
                                  course_id = 36408,
                                  group_conversation = TRUE),
    "left recipient\\(s\\) 111481 out of conversation 5"
  )

  expect_identical(result, list(repaired))
  types <- purrr::map_chr(request$calls, "type")
  urls <- purrr::map_chr(request$calls, "url")
  # POST, read (everyone), read (TA dropped), repair, then 4 verifying reads.
  expect_identical(types, c("POST", "GET", "GET", "POST", "GET", "GET", "GET", "GET"))
  expect_match(urls[[4]], "conversations/5/add_recipients$")
  expect_equal(unlist(request$calls[[4]]$args, use.names = FALSE), "111481")
  expect_identical(request$sleeps, c(5, 10, 5, 10, 20, 40))
})

test_that("create_conversation errors when a recipient drops after the repair", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18)))
  full <- stored_conversation(c(60912, 17, 18))
  dropped <- stored_conversation(c(60912, 17))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(dropped, full, dropped)),
            .package = "rcanvas"))

  expect_error(
    suppressMessages(create_conversation(c(17, 18), "Hi", "Hello",
                                         group_conversation = TRUE,
                                         verify_delay = 0)),
    "Recipient\\(s\\) 18 are still missing from conversation 5"
  )
  expect_length(request$sleeps, 0)
})

test_that("create_conversation warns when a private recipient drops on a later read", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17)))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, list(
            stored_conversation(c(60912, 17)),
            stored_conversation(60912)
          )), .package = "rcanvas"))

  expect_warning(create_conversation(17, "Hi", "Hello", verify_delay = 2,
                                     verify_reads = 2),
                 "did not include recipient\\(s\\) 17")
  expect_length(request$calls, 3)
  expect_identical(request$sleeps, c(2, 4))
})

test_that("create_conversation honours verify_reads and validates the polling arguments", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(stored_conversation(c(60912, 17)))),
            .package = "rcanvas"))

  expect_silent(create_conversation(17, "Hi", "Hello", verify_delay = 0,
                                    verify_reads = 1))
  expect_length(request$calls, 2)

  expect_error(create_conversation(17, body = "Hi", verify_delay = -1),
               "verify_delay")
  expect_error(create_conversation(17, body = "Hi", verify_delay = c(1, 2)),
               "verify_delay")
  expect_error(create_conversation(17, body = "Hi", verify_reads = 0),
               "verify_reads")
  expect_error(create_conversation(17, body = "Hi", verify_reads = 1.5),
               "verify_reads")
})

test_that("create_conversation returns a list of conversations, not one conversation", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(stored_conversation(c(60912, 17, 18)))),
            .package = "rcanvas"))

  result <- create_conversation(c(17, 18), "Hi", "Hello",
                                group_conversation = TRUE, verify_delay = 0)
  expect_null(result$id)
  expect_identical(result[[1]]$id, 5)
})

# ---- attachments -------------------------------------------------------------

with_attachments <- function(conversation, ids, which = "original") {
  n <- length(conversation$messages)
  i <- if (identical(which, "original")) n else 1
  conversation$messages[[i]]$attachments <-
    purrr::map(ids, function(id) list(id = id, display_name = "f.pdf"))
  conversation
}

local_attachment_file <- function(env = parent.frame()) {
  path <- tempfile("syllabus", fileext = ".pdf")
  writeLines("pdf", path)
  withr::defer(unlink(path), envir = env)
  path
}

test_that("create_conversation uploads attachments and sends repeated attachment_ids[]", {
  request <- new.env(parent = emptyenv())
  path <- local_attachment_file()
  stored <- with_attachments(stored_conversation(c(60912, 17)), c(301, 302))
  uploads <- character()
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list(list(id = 5)), list(stored)),
            upload_conversation_attachment = function(file_name) {
              uploads <<- c(uploads, file_name)
              list(id = 301)
            },
            .package = "rcanvas"))

  result <- create_conversation(17, "Hi", "Hello", attachments = path,
                                attachment_ids = 302, verify_delay = 0)

  expect_identical(result, list(stored))
  expect_identical(uploads, path)
  post <- request$calls[[1]]
  expect_identical(post$type, "POST")
  expect_equal(unlist(post$args[names(post$args) == "attachment_ids[]"],
                      use.names = FALSE), c("301", "302"))
  expect_equal(unlist(post$args[names(post$args) == "recipients[]"],
                      use.names = FALSE), "17")
})

test_that("create_conversation errors when Canvas drops an attachment", {
  request <- new.env(parent = emptyenv())
  stored <- with_attachments(stored_conversation(c(60912, 17)), 301)
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list(list(id = 5)), list(stored)),
            .package = "rcanvas"))

  expect_error(
    create_conversation(17, "Hi", "Hello", attachment_ids = c(301, 302),
                        verify_delay = 0),
    "did not attach file id\\(s\\) 302 to the message sent in conversation\\(s\\) 5"
  )
  # The check used the stored conversation, not the POST response.
  expect_match(request$calls[[2]]$url, "conversations/5$")
})

test_that("create_conversation checks the POST response when verify = FALSE", {
  request <- new.env(parent = emptyenv())
  created <- list(with_attachments(stored_conversation(c(60912, 17)), 301))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created), .package = "rcanvas"))

  expect_silent(create_conversation(17, "Hi", "Hello", attachment_ids = 301,
                                    verify = FALSE))
  expect_error(create_conversation(17, "Hi", "Hello", attachment_ids = 999,
                                   verify = FALSE),
               "did not attach file id\\(s\\) 999")
  expect_length(request$calls, 2)

  # A batch response has no messages, so the stored conversations are read
  # once, and the sent message is the sender's newest.
  request2 <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request2, list(list(id = 5), list(id = 6)),
                                  list(created[[1]], created[[1]])),
            .package = "rcanvas"))
  expect_silent(create_conversation(c(17, 18), "Hi", "Hello",
                                    attachment_ids = 301, verify = FALSE))
  urls <- purrr::map_chr(request2$calls, "url")
  expect_match(urls[2], "conversations/5$")
  expect_match(urls[3], "conversations/6$")
  expect_match(urls[4], "users/self$")
})

test_that("create_conversation checks attachments without numeric recipients", {
  request <- new.env(parent = emptyenv())
  stored <- with_attachments(stored_conversation(c(60912, 17)), 301)
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list(list(id = 5)), list(stored)),
            .package = "rcanvas"))

  expect_silent(create_conversation("course_20_students", "Hi", "Hello",
                                    attachment_ids = 301))
  expect_length(request$calls, 3)
  expect_match(request$calls[[2]]$url, "conversations/5$")
})

test_that("create_conversation warns that async attachments cannot be checked", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list()), .package = "rcanvas"))
  expect_warning(create_conversation(c(17, 18), "Hi", "Hello", mode = "async",
                                     attachment_ids = 301),
                 "could not be checked")
})

test_that("a failed upload sends no message", {
  request <- new.env(parent = emptyenv())
  path <- local_attachment_file()
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list(list(id = 5))),
            upload_conversation_attachment = function(file_name) {
              stop("Uploading failed (HTTP 500).", call. = FALSE)
            },
            .package = "rcanvas"))

  expect_error(create_conversation(17, "Hi", "Hello", attachments = path),
               "HTTP 500")
  expect_error(reply_conversation(5, "Hi", attachments = path), "HTTP 500")
  expect_length(request$calls, 0)

  # A missing file is caught before any upload.
  uploaded <- FALSE
  do.call(local_mocked_bindings,
          c(upload_conversation_attachment = function(file_name) {
              uploaded <<- TRUE
              list(id = 1)
            },
            .package = "rcanvas"))
  expect_error(create_conversation(17, "Hi", "Hello",
                                   attachments = c(path, "no-such-file.pdf")),
               "File not found: no-such-file.pdf")
  expect_false(uploaded)
  expect_length(request$calls, 0)
  expect_error(create_conversation(17, "Hi", "Hello", attachment_ids = "abc"),
               "Canvas file ids")
})

test_that("recipient repair still works with attachments", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18)))
  before <- with_attachments(stored_conversation(c(60912, 18)), 301)
  after <- stored_conversation(c(60912, 18, 17))
  after$messages <- c(
    list(list(id = 901, generated = TRUE, participating_user_ids = list())),
    after$messages
  )
  after <- with_attachments(after, 301)
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, list(before, after)),
            .package = "rcanvas"))

  expect_message(
    result <- create_conversation(c(17, 18), "Hi", "Hello",
                                  group_conversation = TRUE,
                                  attachment_ids = 301),
    "left recipient\\(s\\) 17"
  )
  expect_identical(result, list(after))
  expect_match(request$calls[[3]]$url, "conversations/5/add_recipients$")
  # 7 recipient calls, then users/self to find the sender's message.
  expect_length(request$calls, 8)
})

test_that("reply_conversation sends attachment_ids[] and checks the reply", {
  request <- new.env(parent = emptyenv())
  path <- local_attachment_file()
  reply <- list(id = 5, messages = list(
    list(id = 902, author_id = 60912, attachments = list(list(id = 301),
                                                          list(id = 302)))
  ))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, reply),
            upload_conversation_attachment = function(file_name) list(id = 301),
            .package = "rcanvas"))

  result <- reply_conversation(5, "Attached", attachments = path,
                               attachment_ids = "302")
  expect_s3_class(result, "response")
  post <- request$calls[[1]]
  expect_match(post$url, "conversations/5/add_message$")
  expect_equal(unlist(post$args[names(post$args) == "attachment_ids[]"],
                      use.names = FALSE), c("301", "302"))

  expect_error(reply_conversation(5, "Attached", attachment_ids = c(301, 303)),
               "did not attach file id\\(s\\) 303 to the message sent in conversation\\(s\\) 5")
})

test_that("attachment ids keep their digits", {
  expect_identical(.rcanvas_id_chr(c(100000, 123456789)),
                   c("100000", "123456789"))
  expect_identical(.rcanvas_id_chr(list(1e6, "7")), c("1000000", "7"))
})

# Canvas appends a private message to an existing private conversation with
# the same recipient (force_new = FALSE), so the sent message is not the
# conversation's oldest.
reused_conversation <- function(new_attachments, new_id = 950) {
  list(
    id = 5,
    participants = list(list(id = 60912), list(id = 17)),
    messages = list(
      list(id = new_id, author_id = 60912, generated = FALSE,
           participating_user_ids = list(60912, 17),
           attachments = purrr::map(new_attachments, function(id) list(id = id))),
      list(id = 900, author_id = 60912, generated = FALSE,
           participating_user_ids = list(60912, 17), attachments = list())
    )
  )
}

test_that("attachments are checked on the sent message of a reused private conversation", {
  request <- new.env(parent = emptyenv())
  posted <- list(list(id = 5, messages = list(
    list(id = 950, author_id = 60912, attachments = list(list(id = 301))))))
  stored <- reused_conversation(301)
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, posted, list(stored)),
            .package = "rcanvas"))

  expect_identical(create_conversation(17, "Hi", "Hello", attachment_ids = 301,
                                       verify_delay = 0),
                   list(stored))
  # Found by message id: no users/self lookup.
  expect_false(any(grepl("users/self", purrr::map_chr(request$calls, "url"))))

  # verify = FALSE checks the message in the POST response.
  request2 <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request2, posted), .package = "rcanvas"))
  expect_silent(create_conversation(17, "Hi", "Hello", attachment_ids = 301,
                                    verify = FALSE))
  expect_length(request2$calls, 1)
})

test_that("a dropped attachment on the sent message of a reused conversation is an error", {
  request <- new.env(parent = emptyenv())
  posted <- list(list(id = 5, messages = list(
    list(id = 950, author_id = 60912, attachments = list(list(id = 301))))))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, posted,
                                  list(reused_conversation(301))),
            .package = "rcanvas"))

  expect_error(
    create_conversation(17, "Hi", "Hello", attachment_ids = c(301, 302),
                        verify_delay = 0),
    "did not attach file id\\(s\\) 302 to the message sent in conversation\\(s\\) 5\\. The message WAS sent"
  )
})

test_that("without the sent message id, the sender's newest message is checked", {
  request <- new.env(parent = emptyenv())
  # The POST names message 949, which the stored read does not have; the
  # recipient has replied since, so the newest message is not the sender's.
  posted <- list(list(id = 5, messages = list(list(id = 949, author_id = 60912))))
  stored <- reused_conversation(301)
  stored$messages <- c(list(list(id = 960, author_id = 17, generated = FALSE,
                                 attachments = list())),
                       stored$messages)
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, posted, list(stored)),
            .package = "rcanvas"))

  expect_silent(create_conversation(17, "Hi", "Hello", attachment_ids = 301,
                                    verify_delay = 0))
  # The sender came from the POST message's author_id.
  expect_false(any(grepl("users/self", purrr::map_chr(request$calls, "url"))))

  # With no message in the POST response, the sender is users/self.
  request2 <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request2, list(list(id = 5)), list(stored)),
            .package = "rcanvas"))
  expect_silent(create_conversation(17, "Hi", "Hello", attachment_ids = 301,
                                    verify_delay = 0))
  expect_match(request2$calls[[length(request2$calls)]]$url, "users/self$")

  # If no message by the sender can be found, the error says it was sent.
  request3 <- new.env(parent = emptyenv())
  orphan <- stored_conversation(c(60912, 17))
  orphan$messages[[1]]$author_id <- 17
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request3, list(list(id = 5)), list(orphan)),
            .package = "rcanvas"))
  expect_error(
    create_conversation(17, "Hi", "Hello", attachment_ids = 301, verify_delay = 0),
    "The message WAS sent, but its attachments could not be checked in conversation\\(s\\) 5"
  )
})

test_that("reply_conversation reports an unchecked reply as sent", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list()), .package = "rcanvas"))
  expect_error(reply_conversation(5, "Attached", attachment_ids = 301),
               "WAS sent, but its attachments could not be checked in conversation\\(s\\) 5")
})

test_that("create_conversation catches a group recipient dropped after the first 15 seconds", {
  # 2026-12-13: three reads over 15 seconds all showed everyone, and the
  # student was gone by the next read. The fourth read, at 75 seconds, finds it.
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, audience = list(17, 18)))
  full <- stored_conversation(c(60912, 17, 18))
  dropped <- stored_conversation(c(60912, 18))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(full, full, full, dropped, full)),
            .package = "rcanvas"))

  expect_message(
    create_conversation(c(17, 18), "Hi", "Hello", group_conversation = TRUE),
    "left recipient\\(s\\) 17 out of conversation 5"
  )
  expect_true(any(grepl("add_recipients$", purrr::map_chr(request$calls, "url"))))
  expect_identical(request$sleeps[1:4], c(5, 10, 20, 40))
})

test_that("create_conversation reads private conversations twice by default", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created,
                                  list(stored_conversation(c(60912, 17)))),
            .package = "rcanvas"))

  expect_silent(create_conversation(17, "Hi", "Hello"))
  expect_length(request$calls, 3)
  expect_identical(request$sleeps, c(5, 10))
})


test_that("create_conversation refuses force_new for a group conversation before sending", {
  request <- new.env(parent = emptyenv())
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, list(), list()),
            .package = "rcanvas"))
  expect_error(
    create_conversation(c(17, 18), "Hi", "Hello", course_id = 20,
                        group_conversation = TRUE, force_new = TRUE),
    "cannot be combined with `group_conversation = TRUE`"
  )
  expect_length(request$calls, 0)
})

test_that("create_conversation still allows force_new for private conversations", {
  request <- new.env(parent = emptyenv())
  created <- list(list(id = 5, participants = list(list(id = 60912),
                                                     list(id = 17))))
  do.call(local_mocked_bindings,
          c(mock_conversation_api(request, created, list()),
            .package = "rcanvas"))
  create_conversation(17, "Hi", "Hello", force_new = TRUE, verify = FALSE)
  expect_identical(request$calls[[1]]$type, "POST")
  expect_true("force_new" %in% names(request$calls[[1]]$args))
})
