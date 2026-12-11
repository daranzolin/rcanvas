#' Download a Canvas file
#'
#' Saves a Canvas file to a local folder: for example a file a student sent as
#' a Canvas Inbox attachment, or a submission attachment.
#'
#' `file` can be a Canvas file id, or a Canvas File object (a list) that has a
#' `url` and a `display_name` (or `filename`), such as an entry of a
#' conversation message's `attachments` or of a submission's `attachments`.
#' Pass the object when you have it: its `url` carries a verifier, and a file a
#' student attached to an Inbox message may not be readable by id
#' (`GET /files/:id`) with an instructor's token. An id is looked up with
#' `GET /files/:id` first.
#'
#' The Canvas API token is sent only to the Canvas origin set with
#' [set_canvas_domain()]. Canvas usually redirects a download to file storage
#' on another host (such as S3 or inst-fs); redirects are followed by hand, at
#' most five, and never with the token once they leave the Canvas origin.
#'
#' The file is written to a temporary file in `dest_dir` and renamed only
#' after the download succeeds, so a failed download leaves no partial file.
#' The download fails if Canvas answers with an HTTP error, with an HTML page
#' (such as a login or error page) when a non-HTML file was expected, or with
#' a different number of bytes than the file's `size`.
#'
#' @param file A Canvas file id, or a Canvas File object (list) with `url` and
#' `display_name` or `filename`, and ideally `id` and `size`.
#' @param dest_dir Folder to save the file in. Created if it does not exist.
#' @param file_name Name to save the file as. Defaults to the file's
#' `display_name`. Either way the name is reduced to a safe base name: path
#' separators and control characters are replaced, so the file is always
#' saved directly in `dest_dir`.
#' @param overwrite Whether to replace an existing file. Defaults to `FALSE`,
#' which stops with an error before downloading.
#'
#' @return The path of the saved file, invisibly.
#' @md
#' @export
#'
#' @examples
#' \dontrun{
#' download_file(12345, dest_dir = "excuses")
#' conversation <- get_conversation(678)
#' download_file(conversation$messages[[1]]$attachments[[1]], "excuses")
#' }
download_file <- function(file, dest_dir = ".", file_name = NULL,
                          overwrite = FALSE) {
  if (!is.character(dest_dir) || length(dest_dir) != 1 || is.na(dest_dir) ||
      !nzchar(dest_dir)) {
    stop("`dest_dir` must be a single folder path.", call. = FALSE)
  }
  if (!is.logical(overwrite) || length(overwrite) != 1 || is.na(overwrite)) {
    stop("`overwrite` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(file_name) &&
      (!is.character(file_name) || length(file_name) != 1 || is.na(file_name))) {
    stop("`file_name` must be a single string.", call. = FALSE)
  }

  meta <- .rcanvas_file_metadata(file)
  label <- if (is.na(meta$id)) "the file" else stringr::str_c("file ", meta$id)
  name <- .rcanvas_safe_file_name(file_name %||% meta$name,
                                  fallback = if (is.na(meta$id)) "download" else
                                    stringr::str_c("file-", meta$id))
  path <- .rcanvas_download_path(dest_dir, name)
  if (file.exists(path) && !overwrite) {
    stop("Not downloading ", label, ": ", path, " already exists. ",
         "Use `overwrite = TRUE` to replace it.", call. = FALSE)
  }

  tmp <- tempfile(".rcanvas-download-", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  response <- .rcanvas_download_to(meta$url, tmp, label)
  .rcanvas_check_download(response, tmp, meta, name, label)

  if (file.exists(path) && !overwrite) {
    stop("Not saving ", label, ": ", path, " already exists. ",
         "Use `overwrite = TRUE` to replace it.", call. = FALSE)
  }
  if (!file.rename(tmp, path)) {
    stop("Downloaded ", label, " but could not save it as ", path, ".",
         call. = FALSE)
  }
  invisible(path)
}

#' Download all attachments of a Canvas Inbox conversation
#'
#' Reads a conversation without marking it as read and saves the attachments
#' of every message (except Canvas's generated messages, such as "X was added
#' to the conversation") with [download_file()]. A file attached to more than
#' one message is saved once, for the first message that has it.
#'
#' Files are named by their `display_name`. If two attachments would get the
#' same name (ignoring case), each of them gets its file id appended, as in
#' `note-101.pdf` and `note-102.pdf`. Every target name is checked before
#' anything is downloaded, so with `overwrite = FALSE` an existing file stops
#' the call before any download.
#'
#' @param conversation_id A Canvas conversation id.
#' @param dest_dir Folder to save the files in. Created if it does not exist.
#' @param overwrite Whether to replace existing files. Defaults to `FALSE`.
#'
#' @return A data frame with one row per saved file and the columns
#' `message_id`, `author_id`, `created_at`, `file_id`, `display_name` and
#' `path`, invisibly when it has no rows.
#' @md
#' @export
#'
#' @examples
#' \dontrun{
#' download_conversation_attachments(12345, dest_dir = "excuses/12345")
#' }
download_conversation_attachments <- function(conversation_id, dest_dir = ".",
                                              overwrite = FALSE) {
  if (length(conversation_id) != 1 || is.na(.rcanvas_id_chr(conversation_id))) {
    stop("`conversation_id` must be a single conversation id.", call. = FALSE)
  }
  conversation <- get_conversation(conversation_id, auto_mark_as_read = FALSE)

  rows <- list()
  seen <- character()
  for (message in conversation$messages %||% list()) {
    if (isTRUE(message$generated)) next
    for (attachment in message$attachments %||% list()) {
      file_id <- .rcanvas_id_chr(attachment$id)
      if (length(file_id) == 1 && !is.na(file_id)) {
        if (file_id %in% seen) next
        seen <- c(seen, file_id)
      }
      rows[[length(rows) + 1]] <- list(
        message_id = .rcanvas_id_chr(message$id) %|0|% NA_character_,
        author_id = .rcanvas_id_chr(message$author_id) %|0|% NA_character_,
        created_at = as.character(message$created_at %||% NA_character_),
        file_id = file_id %|0|% NA_character_,
        display_name = as.character(
          attachment$display_name %||% attachment$filename %||% NA_character_),
        attachment = attachment
      )
    }
  }

  result <- data.frame(
    message_id = purrr::map_chr(rows, "message_id"),
    author_id = purrr::map_chr(rows, "author_id"),
    created_at = purrr::map_chr(rows, "created_at"),
    file_id = purrr::map_chr(rows, "file_id"),
    display_name = purrr::map_chr(rows, "display_name"),
    path = character(length(rows)),
    stringsAsFactors = FALSE
  )
  if (length(rows) == 0) {
    message("Conversation ", conversation_id, " has no attachments.")
    return(invisible(result))
  }

  names <- .rcanvas_unique_file_names(
    purrr::map_chr(seq_along(rows), function(i) {
      fallback <- if (is.na(result$file_id[i])) stringr::str_c("attachment-", i) else
        stringr::str_c("file-", result$file_id[i])
      .rcanvas_safe_file_name(result$display_name[i], fallback)
    }),
    ifelse(is.na(result$file_id), as.character(seq_along(rows)), result$file_id)
  )
  paths <- purrr::map_chr(names, function(name) .rcanvas_download_path(dest_dir, name))
  if (!overwrite && any(file.exists(paths))) {
    stop("Not downloading: these files already exist: ",
         stringr::str_c(paths[file.exists(paths)], collapse = ", "),
         ". Use `overwrite = TRUE` to replace them.", call. = FALSE)
  }

  for (i in seq_along(rows)) {
    result$path[i] <- download_file(rows[[i]]$attachment, dest_dir = dest_dir,
                                    file_name = names[i], overwrite = overwrite)
  }
  result
}

`%|0|%` <- function(x, y) if (length(x) == 0) y else x

# The URL, name, size, id and expected content type of a Canvas file, from a
# File object when it has a url, otherwise from GET /files/:id.
.rcanvas_file_metadata <- function(file) {
  if (is.data.frame(file)) {
    if (nrow(file) != 1) stop("`file` must be one Canvas file.", call. = FALSE)
    file <- as.list(file)
  }
  if (is.list(file)) {
    url <- file$url
    if (!(is.character(url) && length(url) == 1 && !is.na(url) && nzchar(url))) {
      id <- .rcanvas_id_chr(file$id)
      if (length(id) != 1 || is.na(id)) {
        stop("`file` has neither a download `url` nor an `id`.", call. = FALSE)
      }
      return(.rcanvas_file_metadata(id))
    }
  } else {
    id <- .rcanvas_id_chr(file)
    if (length(file) != 1 || is.na(id) || !grepl("^[0-9]+$", id)) {
      stop("`file` must be a Canvas file id or a Canvas File object (list).",
           call. = FALSE)
    }
    response <- canvas_query(make_canvas_url("files", id), NULL, "GET",
                             check = FALSE)
    .rcanvas_upload_stop_unless(response, "Canvas did not return file ", id)
    file <- parse_canvas_json(response)
    url <- file$url
    if (!(is.character(url) && length(url) == 1 && !is.na(url) && nzchar(url))) {
      stop("Canvas returned no download URL for file ", id,
           if (isTRUE(file$locked_for_user)) " (the file is locked for you)",
           ".", call. = FALSE)
    }
  }

  size <- suppressWarnings(as.numeric(file$size %||% NA))
  id <- .rcanvas_id_chr(file$id) %|0|% NA_character_
  list(
    url = url,
    name = as.character(file$display_name %||% file$filename %||% NA_character_),
    size = if (length(size) == 1 && is.finite(size) && size >= 0) size else NA_real_,
    id = if (length(id) == 1) id else NA_character_,
    content_type = as.character(file$`content-type` %||% file$content_type %||%
                                  NA_character_)[1]
  )
}

# A base name that cannot leave its folder: control characters removed,
# path separators and characters that are invalid on Windows replaced with
# "_", and leading dots and surrounding spaces removed.
.rcanvas_safe_file_name <- function(name, fallback = "download") {
  name <- if (length(name) == 1 && !is.na(name)) enc2utf8(as.character(name)) else ""
  name <- gsub("[[:cntrl:]]", "", name)
  name <- gsub("[/\\\\:*?\"<>|]", "_", name)
  name <- gsub("^[. ]+|[. ]+$", "", name)
  if (!nzchar(name)) name <- fallback
  name
}

.rcanvas_download_path <- function(dest_dir, name) {
  if (!dir.exists(dest_dir)) {
    if (file.exists(dest_dir)) {
      stop("`dest_dir` is not a folder: ", dest_dir, call. = FALSE)
    }
    dir.create(dest_dir, recursive = TRUE)
  }
  dest_dir <- normalizePath(dest_dir, mustWork = TRUE)
  path <- file.path(dest_dir, name)
  if (!identical(basename(path), name) ||
      !identical(normalizePath(dirname(path), mustWork = TRUE), dest_dir)) {
    stop("Refusing to save outside `dest_dir`: ", name, call. = FALSE)
  }
  path
}

# Names made unique (ignoring case, as macOS and Windows do) by appending a
# key, normally the file id, before the extension of every clashing name.
.rcanvas_unique_file_names <- function(names, keys) {
  clash <- duplicated(tolower(names)) | duplicated(tolower(names), fromLast = TRUE)
  ext <- ifelse(grepl("[^.]\\.[^.]+$", names), sub("^.*(\\.[^.]+)$", "\\1", names), "")
  stem <- substr(names, 1, nchar(names) - nchar(ext))
  names[clash] <- stringr::str_c(stem[clash], "-", keys[clash], ext[clash])
  names
}

# GET `url` into `path`, following at most `max_redirects` redirects by hand.
# The Canvas token goes only to the Canvas origin; any other host gets no
# Authorization header.
.rcanvas_download_to <- function(url, path, label, max_redirects = 5) {
  canvas <- canvas_origin(canvas_url())
  current <- .rcanvas_absolute_canvas_url(url)
  for (hop in 0:max_redirects) {
    origin <- tryCatch(canvas_origin(current), error = function(e) NULL)
    if (is.null(origin)) {
      stop("Downloading ", label, " failed: invalid URL ",
           .rcanvas_url_without_query(current), ".", call. = FALSE)
    }
    config <- c(httr::config(followlocation = 0L),
                httr::user_agent("rcanvas - https://github.com/daranzolin/rcanvas"))
    if (identical(origin, canvas)) {
      config <- c(config, httr::add_headers(Authorization = paste("Bearer", check_token())))
    }
    response <- .rcanvas_http_get(current, config, path)
    status <- httr::status_code(response)
    if (status < 300 || status >= 400) return(response)

    location <- httr::headers(response)[["location"]]
    if (is.null(location) || !nzchar(location)) {
      stop("Downloading ", label, " returned HTTP ", status,
           " without a Location to follow.", call. = FALSE)
    }
    current <- .rcanvas_resolve_location(location, current)
  }
  stop("Downloading ", label, " failed: more than ", max_redirects,
       " redirects.", call. = FALSE)
}

# The download itself, kept separate so tests can inspect it.
.rcanvas_http_get <- function(url, config, path) {
  httr::GET(url, config, httr::write_disk(path, overwrite = TRUE))
}

# Resolve a redirect Location against the URL that returned it.
.rcanvas_resolve_location <- function(location, base) {
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*:", location)) return(location)
  parts <- httr::parse_url(base)
  if (grepl("^//", location)) return(stringr::str_c(parts$scheme, ":", location))
  port <- if (!is.null(parts$port) && nzchar(parts$port)) stringr::str_c(":", parts$port) else ""
  root <- stringr::str_c(parts$scheme, "://", parts$hostname, port)
  if (grepl("^/", location)) return(stringr::str_c(root, location))
  dir <- sub("[^/]*$", "", parts$path %||% "")
  stringr::str_c(root, "/", dir, location)
}

# For messages: a URL without its query, which may hold a verifier or a
# signature.
.rcanvas_url_without_query <- function(url) sub("[?#].*$", "", url)

.rcanvas_check_download <- function(response, path, meta, name, label) {
  status <- httr::status_code(response)
  if (status < 200 || status >= 300) {
    stop("Downloading ", label, " failed (HTTP ", status, ").", call. = FALSE)
  }
  received <- tolower(httr::headers(response)[["content-type"]] %||% "")
  expected <- tolower(meta$content_type %||% NA_character_)
  html_expected <- grepl("\\.html?$", tolower(name)) ||
    (!is.na(expected) && grepl("^text/html", expected))
  if (!html_expected) {
    if (grepl("^\\s*text/html", received)) {
      stop("Downloading ", label, " returned an HTML page (", received,
           "), probably a Canvas login or error page, instead of ", name,
           ". Nothing was saved.", call. = FALSE)
    }
    text_expected <- !is.na(expected) && grepl("^text/", expected)
    if (!text_expected && .rcanvas_looks_like_html(path)) {
      stop("Downloading ", label, " returned what looks like an HTML page ",
           "instead of ", name, ". Nothing was saved.", call. = FALSE)
    }
  }
  size <- file.info(path)$size
  if (!is.na(meta$size) && !identical(as.numeric(size), meta$size)) {
    stop("Downloading ", label, " received ", size, " bytes, but Canvas ",
         "lists its size as ", format(meta$size, scientific = FALSE),
         " bytes. Nothing was saved.", call. = FALSE)
  }
  invisible(TRUE)
}

.rcanvas_looks_like_html <- function(path) {
  if (!file.exists(path)) return(FALSE)
  con <- file(path, "rb")
  on.exit(close(con))
  start <- readBin(con, "raw", 512)
  start <- start[start != as.raw(0)]
  if (length(start) >= 3 && identical(start[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    start <- start[-(1:3)]
  }
  grepl("^\\s*<(!doctype\\s+html|html[\\s>])", rawToChar(start),
        perl = TRUE, ignore.case = TRUE, useBytes = TRUE)
}
