# rcanvas 0.9.3

* `get_course_gradebook()` no longer returns an empty gradebook, without an
  error, once a course's end date has passed. Canvas's filter for active
  students then matches nobody; the function now asks again without it and
  keeps the students who are still enrolled. Incremental updates too.

* `create_announcement()` now stops, before sending anything, unless
  `published = TRUE`. Its default, `published = FALSE`, was documented as
  creating a draft, but Canvas has no draft announcements and rejects the
  request. `update_announcement(published = FALSE)` stops for the same reason.

* `create_conversation()` now refuses `force_new = TRUE` together with
  `group_conversation = TRUE`, before sending anything. On every such send in
  December 2026, Canvas also created a separate private conversation for the
  student with the same message, then removed the student from the group
  conversation after verification had already passed. Group sends without
  `force_new` had neither problem.

* Add `set_quiz_extensions()` for a classic quiz's per-student extensions:
  extra attempts, extra minutes per attempt, manual unlock, and a later end
  for a current timed attempt. One request covers many students; each
  setting is one value for everyone or one per student. Canvas replaces a
  student's existing extension values (`extra_attempts = 0` removes extra
  attempts). By default Canvas's answer is checked against what was sent,
  and the quiz's submissions are read back to confirm `extra_attempts` and
  `extra_time` for every student who has a submission record; students
  without one are reported, not an error.

* `create_conversation()` now spreads its verification reads out, doubling the
  wait each time, instead of reading at fixed 5-second intervals. Canvas has
  dropped a recipient from a group conversation after three reads over 15
  seconds all showed everyone (2026-12-13), and about a minute after sending
  (2026-12-10). Group conversations are now read 4 times by default
  (5 + 10 + 20 + 40 = 75 seconds); private conversations twice (15 seconds),
  so bulk private messages stay quick. `verify_reads` defaults to `NULL`,
  meaning 4 for a group conversation and 2 otherwise.
* Fix URLs built without a slash after `/api/v1` (for example
  `.../api/v1courses/...`), which Canvas answers with 404. Affected:
  `do_query()` with a relative endpoint, `show_wpage_front()`,
  `duplicate_wpage()`, `get_wpages_list()`, `get_wpage()`, `create_wpage()`,
  `update_wpage()`, `get_term_course_list()`, `search_courses()`,
  `get_outcome_results()`, `create_canvas_course()` and
  `create_course_content_migration()`. They now use `make_canvas_url()`.

* Add `get_assignment_overrides()`, `create_assignment_override()`,
  `update_assignment_override()` and `delete_assignment_override()` for an
  assignment's (or a classic quiz's assignment's) student and section
  overrides. Dates are ISO 8601 strings with a time zone or `POSIXct`, sent in
  UTC; `NA` or `""` sets a date explicitly to none. A new ad hoc override is
  titled `"<n> students"` unless given a title. Because Canvas replaces the
  whole override on update (the student list becomes the full set, and dates
  not sent stop being overridden), `update_assignment_override()` reads the
  override first and sends the current values merged with the changes. After
  every create and update the override is read back, and students, section
  and dates (compared as instants) that differ from what was sent are an
  error showing intended and stored values. Canvas's 400 validation messages,
  such as a student already in another override, are reported.

* `canvas_error_messages()` now reads Canvas errors of the form
  `{"errors": ["message"]}` when parsed without simplification, instead of
  returning no message.

* Add `download_file()` to save a Canvas file, given its id or a Canvas File
  object such as an Inbox message or submission attachment (whose `url`
  carries a verifier, so it is used when present). The file is named by its
  `display_name`, reduced to a safe base name that cannot leave `dest_dir`;
  an existing file is not replaced unless `overwrite = TRUE`; and the
  download goes to a temporary file that is renamed only on success.
  Redirects are followed by hand (at most five), with the Canvas token sent
  only to the Canvas origin, never to file storage such as S3 or inst-fs. An
  HTTP error, an HTML page where another file type was expected (such as a
  login page), or a size different from the file's `size` is an error. New
  `download_conversation_attachments()` saves every attachment of a
  conversation, without marking it read, and returns a data frame of what was
  saved; clashing names get the file id appended.

* Add `import_qti_file()` to import a local QTI `.zip` into a course: it
  creates a `qti_converter` content migration (with optional
  `settings[question_bank_name]`, `settings[question_bank_id]` and
  `settings[overwrite_quizzes]`), uploads the file to the migration's
  `pre_attachment` with the same upload steps as
  `upload_conversation_attachment()`, and by default polls the migration until
  it completes, fails, or times out. It returns the migration, its final state
  and its migration issues, and a failure's error lists the issues. It does
  not guess the id of the imported quiz.

* `create_conversation()` and `reply_conversation()` can attach files:
  `attachments` takes local file paths, which are uploaded before anything is
  sent (a failed upload sends nothing), and `attachment_ids` takes ids of
  files already uploaded. Canvas silently drops any attachment that is not in
  the sender's "conversation attachments" folder and still sends the message,
  so every id is checked on the message just sent (found by its id, or as the
  sender's newest message, since Canvas can add it to an existing private
  conversation; read from the stored conversation when `verify = TRUE`), and
  a missing one is an error that says the message was sent. New
  `upload_conversation_attachment()` uploads a file to that folder. Uploads
  use Canvas's three-step upload with the upload parameters as form fields,
  no token sent to the storage URL, and a confirmation redirect followed only
  on the Canvas origin.

* Pagination follows Canvas's next-page links as returned, including opaque
  cursors. Single-page responses are preserved and later-page failures stop
  the request instead of returning incomplete results.

* `create_conversation()` verification now waits `verify_delay` seconds
  (default 5) before re-reading the stored conversation, and re-reads it
  `verify_reads` times (default 3). Canvas can finalize participants after
  the POST returns, so an immediate read could list everyone while a
  recipient was dropped moments later. A recipient missing on any read is
  repaired (group conversations) or warned about, and a repair is re-verified
  the same way. Verification now takes about 15 seconds by default; pass
  `verify_delay = 0` to read without waiting. The documentation now states
  that the return value is always a list of conversations
  (`result[[1]]$id`, not `result$id`).

* Add `get_course_submissions()` with course-wide paging, assignment/student
  filters, and submitted/graded-since timestamps. `get_course_gradebook()` now
  supports incremental refresh from a saved snapshot, with separate submission
  and regrade queries, overlap, and cached enrollment metadata. Full imports
  use grouped course-wide requests. **Behavior change:** unpublished assignments
  are excluded by default; set `include_unpublished = TRUE` to include them.
  Assignment publishing changes are checked on every refresh. API errors now
  fail rather than silently producing a partial gradebook.

* Added helpers to list, create, update, delete, and reorder content in classic quizzes.
* Add helpers to list, read, create, reply to, and update Canvas Inbox
  conversations, and `add_conversation_recipients()` to add people to an
  existing thread. `create_conversation()` verifies that every recipient
  was included, since Canvas can return success while silently leaving one
  out; group conversations are repaired in place (closes #66).

* Added the following functions:
  * `create_canvas_module()`
  * `create_canvas_module_item()`
  * `get_module_list()`
* Fixed bug in `create_course_assignment()` and `create_course_folder()`

# rcanvas 0.9.2

* Added two function, `get_term_course_list()` and `get_account_course_list()`.
* `get_term_course_list()` gathers a list of all courses in a specific term.
* `get_account_course_list()` gathers a list of all courses for an account or sub-account

# rcanvas 0.9.1

* Added a `NEWS.md` file to track changes to the package.
* Uses [`pkgdown`](https://hadley.github.io/pkgdown/index.html) to generate documentation.
* Many changes to consolidate and update documentation.
* Changed "if" to "it" in the documentation of the 'add_enrollments' function

# rcanvas 0.9.0

* Initial release
