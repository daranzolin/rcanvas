#' Canvas Inbox conversations
#'
#' Helpers for listing, reading, creating, and replying to Canvas Inbox
#' conversations.
#'
#' @param scope Conversation mailbox to return. One of `"inbox"`,
#' `"unread"`, `"starred"`, `"archived"`, or `"sent"`.
#' `"inbox"` is the default Canvas view of read and unread,
#' non-archived conversations.
#' @param course_id Optional course id or vector of course ids used to filter
#' conversations.
#' @param filter Optional Canvas context filters such as `"group_42"` or
#' `"user_17"`. Course filters supplied here or through `course_id`
#' are combined.
#' @param filter_mode How multiple filters are combined. One of `"and"`,
#' `"or"`, or `"default or"`.
#' @param include Optional Canvas response expansions, such as `"uuid"`.
#'
#' @return `get_conversations()` returns a data frame.
#' @md
#' @export
#'
#' @examples
#' \dontrun{
#' get_conversations(course_id = 20)
#' get_conversations(scope = "unread", course_id = 20)
#' }
get_conversations <- function(scope = "inbox", course_id = NULL,
                              filter = NULL, filter_mode = "and",
                              include = NULL) {
  valid_scopes <- c("inbox", "unread", "starred", "archived", "sent")
  if (length(scope) != 1 || !scope %in% valid_scopes) {
    stop("`scope` must be one of: ",
         stringr::str_c(valid_scopes, collapse = ", "), call. = FALSE)
  }
  valid_filter_modes <- c("and", "or", "default or")
  if (length(filter_mode) != 1 || !filter_mode %in% valid_filter_modes) {
    stop("`filter_mode` must be one of: ",
         stringr::str_c(valid_filter_modes, collapse = ", "), call. = FALSE)
  }

  course_filters <- canvas_context_code(course_id, "course")
  filters <- c(course_filters, as.character(filter))
  filters <- filters[!is.na(filters) & nzchar(filters)]

  args <- list(
    per_page = 100,
    scope = if (identical(scope, "inbox")) NULL else scope,
    filter_mode = if (length(filters) > 0) filter_mode else NULL
  )
  args <- c(
    args,
    iter_args_list(filters, "filter[]"),
    iter_args_list(include, "include[]")
  )

  process_response(make_canvas_url("conversations"), args)
}

#' Get one Canvas Inbox conversation
#'
#' Unlike the Canvas API default, this function does not mark an unread
#' conversation as read unless explicitly requested.
#'
#' @param conversation_id A Canvas conversation id.
#' @param auto_mark_as_read Whether reading the conversation should mark it as
#' read. Defaults to `FALSE`.
#' @param scope Optional mailbox scope used to calculate the response's
#' `visible` field.
#' @param filter Optional Canvas context filters.
#' @param filter_mode How multiple filters are combined.
#'
#' @return A named list containing the conversation, its participants, and all
#' messages.
#' @md
#' @export
#'
#' @examples
#' \dontrun{get_conversation(12345)}
get_conversation <- function(conversation_id, auto_mark_as_read = FALSE,
                             scope = NULL, filter = NULL,
                             filter_mode = "and") {
  stopifnot(length(conversation_id) == 1)
  valid_filter_modes <- c("and", "or", "default or")
  if (length(filter_mode) != 1 || !filter_mode %in% valid_filter_modes) {
    stop("`filter_mode` must be one of: ",
         stringr::str_c(valid_filter_modes, collapse = ", "), call. = FALSE)
  }

  filters <- as.character(filter)
  filters <- filters[!is.na(filters) & nzchar(filters)]
  args <- list(
    auto_mark_as_read = auto_mark_as_read,
    scope = scope,
    filter_mode = if (length(filters) > 0) filter_mode else NULL
  )
  args <- c(args, iter_args_list(filters, "filter[]"))

  response <- canvas_query(
    make_canvas_url("conversations", conversation_id),
    args,
    "GET"
  )
  parse_canvas_json(response)
}

#' Update a Canvas Inbox conversation
#'
#' Change the read/archive state, subscription, or starred status of a
#' conversation. Only non-`NULL` fields are sent.
#'
#' @param conversation_id A Canvas conversation id.
#' @param workflow_state Optional state: `"read"`, `"unread"`, or
#' `"archived"`.
#' @param subscribed Optional logical subscription status.
#' @param starred Optional logical starred status.
#'
#' @return The Canvas API response, invisibly.
#' @md
#' @export
#'
#' @examples
#' \dontrun{update_conversation(12345, workflow_state = "unread")}
update_conversation <- function(conversation_id, workflow_state = NULL,
                                subscribed = NULL, starred = NULL) {
  stopifnot(length(conversation_id) == 1)
  if (!is.null(workflow_state) &&
      (length(workflow_state) != 1 ||
       !workflow_state %in% c("read", "unread", "archived"))) {
    stop("`workflow_state` must be one of: read, unread, archived.",
         call. = FALSE)
  }

  values <- list(
    workflow_state = workflow_state,
    subscribed = subscribed,
    starred = starred
  ) %>%
    purrr::discard(is.null)
  if (length(values) == 0) {
    stop("Provide at least one conversation field to update.", call. = FALSE)
  }
  names(values) <- stringr::str_c("conversation[", names(values), "]")

  response <- canvas_query(
    make_canvas_url("conversations", conversation_id),
    values,
    "PUT"
  )
  invisible(response)
}

#' Create a Canvas Inbox conversation
#'
#' @param recipient_ids One or more Canvas user ids, UUIDs prefixed with
#' `"uuid:"`, or course/group context codes.
#' @param subject Optional subject line. Canvas limits subjects to 255
#' characters.
#' @param body Message body.
#' @param course_id Optional course id used as the conversation context.
#' @param group_conversation Whether recipients share one group conversation.
#' The safer default, `FALSE`, creates separate private conversations when
#' there is more than one recipient. Use `TRUE` to keep everyone in a single
#' thread, for example a reply to a student that copies a teaching assistant.
#' @param force_new Whether to create a new private conversation even when a
#' conversation with the same recipients already exists. Not allowed with
#' `group_conversation = TRUE`: Canvas then also creates a separate private
#' conversation for a recipient with the same message, and later removes that
#' recipient from the group conversation, after verification has passed.
#' Observed in December 2026 on every such send; group sends without
#' `force_new` were unaffected.
#' @param mode Whether Canvas sends a bulk private message synchronously or
#' asynchronously.
#' @param verify Whether to confirm that every numeric user id in
#' `recipient_ids` is in the conversation Canvas actually stored. Canvas can
#' return a successful response, even one whose body lists every recipient,
#' while silently leaving a recipient out. Verification therefore re-reads
#' each created conversation with [get_conversation()] (without marking it
#' read), after a delay and more than once (see `verify_delay` and
#' `verify_reads`), and on every read requires every expected id in its `participants` and, when
#' messages are returned, in the original message's `participating_user_ids`.
#' The POST response is not trusted. Verification is skipped for
#' `mode = "async"`, which returns no conversation, and does not apply to UUID
#' or context-code recipients.
#' @param repair Whether a group conversation that is missing recipients should
#' have them added to the same conversation with
#' [add_conversation_recipients()], rather than leaving them out. The
#' conversation is then verified again, with the same delay and number of
#' reads; if anyone is still missing, an error names the missing ids and the
#' conversation id. Private conversations cannot be repaired this way; missing
#' recipients, or any when `repair = FALSE`, produce a warning.
#' @param verify_delay Seconds to wait before the first verification read;
#' each later read waits twice as long as the one before. Canvas can finalize
#' participants after the POST returns, so a read made at once may still list
#' a recipient who is dropped later: about a minute after sending on
#' 2026-12-10, and after three reads over 15 seconds had all shown everyone on
#' 2026-12-13. Defaults to 5. Use 0 to read without waiting.
#' @param verify_reads How many times to re-read the stored conversation. A
#' recipient missing on any read counts as missing. Defaults to 4 for a group
#' conversation, whose reads then span `5 + 10 + 20 + 40 = 75` seconds, and 2
#' for private conversations (15 seconds), so bulk private messages stay quick.
#' A repair is verified again with the same schedule. No number of reads can
#' rule out a later change, so check important conversations again later.
#' @param attachments Optional paths to local files to attach. Each is uploaded
#' with [upload_conversation_attachment()] before anything is sent, so a failed
#' upload sends no message.
#' @param attachment_ids Optional ids of files already uploaded to your
#' `"conversation attachments"` folder, for example with
#' [upload_conversation_attachment()]. Canvas silently drops any other file id
#' and still sends the message.
#'
#' @section Attachments:
#' Canvas silently drops attachments it will not accept, so every
#' attachment id (uploaded from `attachments` or given in `attachment_ids`) is
#' checked on the message just sent: in the stored conversation read during
#' verification when `verify = TRUE`, otherwise in the POST response (or, when
#' Canvas returns no message, as for several private conversations, one read
#' of the stored conversation). Canvas can add the message to an existing
#' private conversation, so the message is found by the id Canvas returned
#' for it, or else as the newest message from the sender. If any attachment is
#' missing, `create_conversation()` stops with an error naming the missing
#' ids; if the message cannot be found, the error says the attachments could
#' not be checked. Either way the message has already been sent, and
#' attachments cannot be added to it afterwards. With `mode = "async"` Canvas returns no
#' conversation, so attachments cannot be checked and a warning says so.
#'
#' @return Invisibly, a **list of conversations**, one element per
#' conversation Canvas created, even when there is only one (a group
#' conversation, or a single recipient). Use `result[[1]]$id` for the id of a
#' single conversation; `result$id` is `NULL`. With verification, the elements
#' are the stored conversations from the last [get_conversation()] read (after
#' any repair); otherwise they are parsed from the Canvas POST response. With
#' `mode = "async"`, Canvas returns no conversations.
#' @md
#' @export
#'
#' @examples
#' \dontrun{
#' create_conversation(17, "Welcome", "Welcome to the course", course_id = 20)
#' # One thread shared by a student (17) and their teaching assistant (18)
#' create_conversation(
#'   c(17, 18), "Welcome", "Welcome to the course", course_id = 20,
#'   group_conversation = TRUE
#' )
#' # With a file attached
#' create_conversation(17, "Syllabus", "The syllabus is attached.",
#'                     course_id = 20, attachments = "syllabus.pdf")
#' }
create_conversation <- function(recipient_ids, subject = NULL, body,
                                course_id = NULL,
                                group_conversation = FALSE,
                                force_new = FALSE,
                                mode = "sync",
                                verify = TRUE,
                                repair = TRUE,
                                verify_delay = 5,
                                verify_reads = NULL,
                                attachments = NULL,
                                attachment_ids = NULL) {
  if (length(recipient_ids) == 0) {
    stop("Provide at least one recipient id.", call. = FALSE)
  }
  stopifnot(length(body) == 1, length(course_id) <= 1,
            length(group_conversation) == 1, length(force_new) == 1)
  if (isTRUE(group_conversation) && isTRUE(force_new)) {
    stop("`force_new = TRUE` cannot be combined with ",
         "`group_conversation = TRUE`: Canvas then also creates a separate ",
         "private copy for a recipient and later drops that recipient from ",
         "the group conversation. Send the group message without `force_new`.",
         call. = FALSE)
  }
  if (!is.null(subject) && length(subject) != 1) {
    stop("`subject` must be NULL or a single value.", call. = FALSE)
  }
  if (!mode %in% c("sync", "async")) {
    stop("`mode` must be either 'sync' or 'async'.", call. = FALSE)
  }
  if (!is.numeric(verify_delay) || length(verify_delay) != 1 ||
      is.na(verify_delay) || verify_delay < 0) {
    stop("`verify_delay` must be a single non-negative number of seconds.",
         call. = FALSE)
  }
  if (is.null(verify_reads)) {
    verify_reads <- if (isTRUE(group_conversation)) 4 else 2
  }
  if (!is.numeric(verify_reads) || length(verify_reads) != 1 ||
      is.na(verify_reads) || verify_reads < 1 ||
      verify_reads != round(verify_reads)) {
    stop("`verify_reads` must be a single whole number of at least 1.",
         call. = FALSE)
  }
  # Upload before sending, so that a failed upload sends nothing.
  attachment_ids <- conversation_attachment_ids(attachments, attachment_ids)

  args <- c(
    iter_args_list(as.character(recipient_ids), "recipients[]"),
    list(
      subject = subject,
      body = body,
      force_new = force_new,
      group_conversation = group_conversation,
      mode = mode,
      context_code = canvas_context_code(course_id, "course")
    )
  )
  args <- c(args, iter_args_list(attachment_ids, "attachment_ids[]"))
  response <- canvas_query(make_canvas_url("conversations"), args, "POST")
  conversations <- parse_canvas_json(response)
  # The POST response, kept to identify the message just sent.
  posted <- conversations
  if (identical(mode, "async")) {
    if (length(attachment_ids) > 0) {
      warning("Canvas returns no conversation for `mode = \"async\"`, so ",
              "the attachments could not be checked.", call. = FALSE)
    }
    return(invisible(conversations))
  }
  conversation_ids <- purrr::map(conversations, "id") %>%
    unlist(use.names = FALSE)
  if (!isTRUE(verify)) {
    if (length(attachment_ids) > 0) {
      # Canvas includes the sent message only for a single conversation; for
      # a batch (several private conversations, or force_new) it does not, so
      # read the stored conversations once.
      has_message <- purrr::map_lgl(posted, function(c) length(c$messages) > 0)
      stored <- if (length(posted) > 0 && all(has_message)) posted else
        purrr::map(conversation_ids, get_conversation, auto_mark_as_read = FALSE)
      check_message_attachments(stored, attachment_ids, posted)
    }
    return(invisible(conversations))
  }

  expected <- as.character(recipient_ids)
  expected <- unique(expected[stringr::str_detect(expected, "^[0-9]+$")])
  if (length(expected) == 0) {
    if (length(attachment_ids) > 0) {
      conversations <- purrr::map(conversation_ids, get_conversation,
                                  auto_mark_as_read = FALSE)
      check_message_attachments(conversations, attachment_ids, posted)
    }
    return(invisible(conversations))
  }

  # The POST response can list recipients that Canvas did not store, and the
  # stored participants can change shortly after the POST (both observed
  # 2026-12-10), so verify against several delayed reads of each conversation.
  # Read `verify_reads` times, waiting `verify_delay` seconds and doubling the
  # wait each time, stopping at the first read that is missing anyone. A drop
  # was seen after three reads over 15 seconds showed everyone (2026-12-13),
  # so the reads must cover a longer window, not just more of the same one.
  verify_stored <- function() {
    for (i in seq_len(verify_reads)) {
      if (verify_delay > 0) .rcanvas_sleep(verify_delay * 2^(i - 1))
      conversations <- purrr::map(conversation_ids, get_conversation,
                                  auto_mark_as_read = FALSE)
      missing <- missing_recipients(conversations, expected)
      if (length(missing) > 0) break
    }
    list(conversations = conversations, missing = missing)
  }
  verified <- verify_stored()
  conversations <- verified$conversations
  missing <- verified$missing
  if (length(missing) == 0) {
    check_message_attachments(conversations, attachment_ids, posted)
    return(invisible(conversations))
  }

  if (isTRUE(group_conversation) && isTRUE(repair) &&
      length(conversation_ids) == 1) {
    conversation_id <- conversation_ids[[1]]
    message(stringr::str_c(
      "Canvas left recipient(s) ", stringr::str_c(missing, collapse = ", "),
      " out of conversation ", conversation_id, "; adding them to it."
    ))
    add_conversation_recipients(conversation_id, missing)
    verified <- verify_stored()
    conversations <- verified$conversations
    missing <- verified$missing
    if (length(missing) > 0) {
      stop(stringr::str_c(
        "Recipient(s) ", stringr::str_c(missing, collapse = ", "),
        " are still missing from conversation ", conversation_id,
        " after adding them with add_conversation_recipients()."
      ), call. = FALSE)
    }
    check_message_attachments(conversations, attachment_ids, posted)
    return(invisible(conversations))
  }

  warning(stringr::str_c(
    "Canvas did not include recipient(s) ",
    stringr::str_c(missing, collapse = ", "),
    " in conversation(s) ",
    stringr::str_c(conversation_ids, collapse = ", "), "."
  ), call. = FALSE)
  check_message_attachments(conversations, attachment_ids, posted)
  invisible(conversations)
}

#' Add recipients to a Canvas Inbox conversation
#'
#' Adds people to an existing group conversation, keeping the exchange in one
#' thread. Canvas shows them the conversation's earlier messages.
#'
#' @param conversation_id A Canvas conversation id.
#' @param recipient_ids One or more Canvas user ids, UUIDs prefixed with
#' `"uuid:"`, or course/group context codes.
#'
#' @return The updated conversation, parsed from the Canvas JSON response,
#' invisibly.
#' @md
#' @export
#'
#' @examples
#' \dontrun{add_conversation_recipients(12345, 17)}
add_conversation_recipients <- function(conversation_id, recipient_ids) {
  stopifnot(length(conversation_id) == 1)
  if (length(recipient_ids) == 0) {
    stop("Provide at least one recipient id.", call. = FALSE)
  }

  response <- canvas_query(
    make_canvas_url("conversations", conversation_id, "add_recipients"),
    iter_args_list(as.character(recipient_ids), "recipients[]"),
    "POST"
  )
  invisible(parse_canvas_json(response))
}

# A recipient counts as present only if a stored conversation lists them in
# `participants` (which, unlike `audience`, includes the sender) and, when
# messages are returned, in the original message's `participating_user_ids`.
# Canvas lists messages newest first and adds generated messages when people
# are added, so the original is the last non-generated message.
missing_recipients <- function(conversations, expected) {
  present <- conversations %>%
    purrr::map(function(conversation) {
      participants <- purrr::map(conversation$participants, "id") %>%
        unlist(use.names = FALSE) %>%
        as.character()
      original <- conversation_message(conversation, "original")
      if (is.null(original)) return(participants)
      in_message <- c(original$author_id,
                      unlist(original$participating_user_ids)) %>%
        as.character()
      intersect(participants, in_message)
    }) %>%
    unlist(use.names = FALSE) %>%
    as.character()
  setdiff(expected, present)
}

# The original (oldest) or newest message of a conversation, ignoring
# messages Canvas generates, for example when people are added. Canvas lists
# messages newest first.
conversation_message <- function(conversation, which = c("original", "newest")) {
  which <- match.arg(which)
  messages <- purrr::discard(conversation$messages,
                             function(m) isTRUE(m$generated))
  if (length(messages) == 0) return(NULL)
  if (identical(which, "original")) messages[[length(messages)]] else messages[[1]]
}

# Validate attachment arguments, upload local files, and return the combined,
# de-duplicated file ids as character. Every path is checked before the first
# upload.
conversation_attachment_ids <- function(attachments, attachment_ids) {
  if (!is.null(attachments)) {
    if (!is.character(attachments) || anyNA(attachments)) {
      stop("`attachments` must be a character vector of file paths.",
           call. = FALSE)
    }
    purrr::walk(attachments, .rcanvas_check_upload_file)
  }
  ids <- .rcanvas_id_chr(attachment_ids)
  if (anyNA(ids) || !all(stringr::str_detect(ids, "^[0-9]+$"))) {
    stop("`attachment_ids` must be Canvas file ids.", call. = FALSE)
  }
  uploaded <- purrr::map_chr(attachments, function(path) {
    .rcanvas_id_chr(upload_conversation_attachment(path)$id)
  })
  unique(c(uploaded, ids))
}

# Ids as character, without scientific notation (as.character(1e5) is
# "1e+05").
.rcanvas_id_chr <- function(x) {
  if (is.null(x) || length(x) == 0) return(character())
  vapply(as.list(x), function(v) {
    v <- unlist(v, use.names = FALSE)
    if (length(v) != 1 || is.na(v)) return(NA_character_)
    if (is.numeric(v)) format(v, scientific = FALSE, trim = TRUE) else as.character(v)
  }, character(1), USE.NAMES = FALSE)
}

# Canvas keeps only attachment ids found in the sender's "conversation
# attachments" folder and silently drops the rest, still sending the message
# (ConversationMessage#attachment_ids=). Check that every expected id is on
# the message just sent, and stop otherwise: an attachment cannot be added
# later.
#
# `conversations` are the conversations to check (stored reads or the
# response); `posted` is the send response. Canvas appends a private message
# to an existing private conversation when there is one, so the sent message
# is not necessarily the oldest. It is found by the id of the message in
# `posted` (Canvas returns it for a single conversation and for add_message).
# Otherwise (a batch send returns no messages, and each batch conversation
# gets its own copy of the message) it is the newest non-generated message by
# the sender: the author of a posted message, or else users/self. If no
# message can be found, the error says the attachments could not be checked,
# not that sending failed.
check_message_attachments <- function(conversations, expected,
                                      posted = conversations) {
  if (length(expected) == 0) return(invisible(TRUE))

  sent_ids <- list()
  sender <- NULL
  for (conversation in posted) {
    message <- conversation_message(conversation, "newest")
    if (is.null(message)) next
    key <- .rcanvas_id_chr(conversation$id)
    if (length(key) == 1 && !is.na(key)) sent_ids[[key]] <- .rcanvas_id_chr(message$id)
    if (is.null(sender) && !is.null(message$author_id)) {
      sender <- .rcanvas_id_chr(message$author_id)
    }
  }
  sender_looked_up <- !is.null(sender)

  problems <- list()
  unchecked <- character()
  for (conversation in conversations) {
    key <- .rcanvas_id_chr(conversation$id)
    if (length(key) != 1) key <- NA_character_
    messages <- purrr::discard(conversation$messages,
                               function(m) isTRUE(m$generated))
    message <- NULL
    if (!is.na(key) && !is.null(sent_ids[[key]])) {
      message <- purrr::detect(messages, function(m) {
        identical(.rcanvas_id_chr(m$id), sent_ids[[key]])
      })
    }
    if (is.null(message)) {
      if (!sender_looked_up) {
        sender <- tryCatch(.rcanvas_self_id(), error = function(e) NULL)
        sender_looked_up <- TRUE
      }
      if (!is.null(sender)) {
        # Messages are newest first.
        message <- purrr::detect(messages, function(m) {
          identical(.rcanvas_id_chr(m$author_id), sender)
        })
      }
    }
    if (is.null(message)) {
      unchecked <- c(unchecked, key)
      next
    }
    present <- .rcanvas_id_chr(purrr::map(message$attachments, "id"))
    missing <- setdiff(expected, present)
    if (length(missing) > 0) {
      problems[[length(problems) + 1]] <- list(id = key, missing = missing)
    }
  }

  if (length(problems) > 0) {
    missing <- unique(unlist(purrr::map(problems, "missing")))
    ids <- purrr::map_chr(problems, "id")
    stop(stringr::str_c(
      "Canvas did not attach file id(s) ", stringr::str_c(missing, collapse = ", "),
      " to the message sent in conversation(s) ", stringr::str_c(ids, collapse = ", "),
      ". The message WAS sent, without them, and attachments cannot be added ",
      "to it afterwards. Canvas only ",
      "attaches files in the sender's \"conversation attachments\" folder (see ",
      "upload_conversation_attachment())."
    ), call. = FALSE)
  }
  if (length(unchecked) > 0) {
    stop(stringr::str_c(
      "The message WAS sent, but its attachments could not be checked in ",
      "conversation(s) ", stringr::str_c(unchecked, collapse = ", "),
      ": Canvas did not return the sent message. Check the conversation in ",
      "Canvas before sending again."
    ), call. = FALSE)
  }
  invisible(TRUE)
}

.rcanvas_self_id <- function() {
  self <- parse_canvas_json(canvas_query(make_canvas_url("users", "self"), NULL, "GET"))
  id <- .rcanvas_id_chr(self$id)
  if (length(id) != 1 || is.na(id)) NULL else id
}

#' Reply to a Canvas Inbox conversation
#'
#' By default Canvas sends the reply to all current conversation recipients.
#'
#' @param conversation_id A Canvas conversation id.
#' @param body Message body.
#' @param recipient_ids Optional recipient ids. Leave `NULL` to reply to
#' all current recipients.
#' @param included_message_ids Optional message ids from the conversation to
#' include for newly added recipients.
#' @param attachments Optional paths to local files to attach, uploaded with
#' [upload_conversation_attachment()] before the reply is sent.
#' @param attachment_ids Optional ids of files already in your
#' `"conversation attachments"` folder.
#'
#' @details When there are attachments, the reply in the Canvas response is
#' checked for every attachment id, and an error names any that Canvas
#' dropped (see [create_conversation()]). The reply has been sent by then.
#'
#' @return The Canvas API response, invisibly.
#' @md
#' @export
#'
#' @examples
#' \dontrun{reply_conversation(12345, "Thank you for the update.")}
reply_conversation <- function(conversation_id, body, recipient_ids = NULL,
                               included_message_ids = NULL,
                               attachments = NULL, attachment_ids = NULL) {
  stopifnot(length(conversation_id) == 1, length(body) == 1)
  # Upload before sending, so that a failed upload sends nothing.
  attachment_ids <- conversation_attachment_ids(attachments, attachment_ids)

  args <- c(
    list(body = body),
    iter_args_list(recipient_ids, "recipients[]"),
    iter_args_list(included_message_ids, "included_messages[]"),
    iter_args_list(attachment_ids, "attachment_ids[]")
  )
  response <- canvas_query(
    make_canvas_url("conversations", conversation_id, "add_message"),
    args,
    "POST"
  )
  if (length(attachment_ids) > 0) {
    reply <- parse_canvas_json(response)
    # Canvas returns the conversation with the new message, or [] if none.
    reply <- if (length(reply) > 0 && !is.null(names(reply))) list(reply) else
      list(list(id = conversation_id))
    check_message_attachments(reply, attachment_ids)
  }
  invisible(response)
}

canvas_context_code <- function(id, type) {
  if (is.null(id) || length(id) == 0) return(NULL)
  id <- as.character(id)
  dplyr::if_else(
    stringr::str_detect(id, stringr::str_c("^", type, "_")),
    id,
    stringr::str_c(type, "_", id)
  )
}

parse_canvas_json <- function(response) {
  response %>%
    httr::content(as = "text", encoding = "UTF-8") %>%
    jsonlite::fromJSON(simplifyVector = FALSE)
}
