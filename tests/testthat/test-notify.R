library(testthat)

# =============================================================================
# Notification history ("Messages" link): notify() shows a notification as
# shiny::showNotification() does and records it for the browser session, so a
# box that timed out or was closed can be read again (R/notify.R).
# =============================================================================

skip_if_not_installed("shiny")

entry <- function(ui, type = "message", id = ui, time = as.POSIXct("2026-12-10 10:00:00")) {
  list(id = id, time = time, type = type, ui = ui, count = 1L)
}
texts <- function(entries) vapply(entries, `[[`, "", "ui")
counts <- function(entries) vapply(entries, `[[`, 1L, "count")

# Entries of a mock browser session, oldest first
recorded <- function(session) shiny::isolate(puzzleapp:::message_history(session)())

test_that("add_message appends, and counts a repeat of the newest entry on it", {
  add <- puzzleapp:::add_message
  h <- add(add(list(), entry("a")), entry("b"))
  expect_identical(texts(h), c("a", "b"))

  # the same text again (e.g. "Saved" after each cell edit): one entry, counted, latest time
  later <- as.POSIXct("2026-12-10 10:05:00")
  h <- add(add(h, entry("b", id = "x2")), entry("b", id = "x3", time = later))
  expect_identical(texts(h), c("a", "b"))
  expect_identical(counts(h), c(1L, 3L))
  expect_identical(h[[2]]$time, later)

  # not a repeat: another type, or other messages in between
  h <- add(h, entry("b", type = "warning"))
  h <- add(h, entry("a"))
  expect_identical(texts(h), c("a", "b", "b", "a"))
  expect_identical(vapply(h, `[[`, "", "type"), c("message", "message", "warning", "message"))
})

test_that("add_message with update replaces the newest entry of the same box and moves it to the end", {
  add <- puzzleapp:::add_message
  box <- "puzzleapp_session_load"
  h <- add(list(), entry("A loaded, applying", id = box))
  h <- add(h, entry("Filtered SNV: 3 / 10"))
  h <- add(h, entry("A loaded, applied: same", type = "warning", id = box), update = TRUE)
  expect_identical(texts(h), c("Filtered SNV: 3 / 10", "A loaded, applied: same"))
  expect_identical(h[[2]]$type, "warning")

  # a new load with the same id is a new entry; its update leaves the first load's entry alone
  h <- add(h, entry("B loaded, applying", id = box))
  h <- add(h, entry("B loaded, applied: differs", id = box), update = TRUE)
  expect_identical(texts(h), c("Filtered SNV: 3 / 10", "A loaded, applied: same", "B loaded, applied: differs"))

  # nothing to update (e.g. after Clear): appended
  expect_identical(texts(add(list(), entry("C applied", id = box), update = TRUE)), "C applied")
})

test_that("add_message keeps at most `limit` entries, dropping the oldest", {
  h <- list()
  for (i in 1:5) h <- puzzleapp:::add_message(h, entry(as.character(i)), limit = 3L)
  expect_identical(texts(h), c("3", "4", "5"))
  expect_true(puzzleapp:::MESSAGE_HISTORY_MAX >= 100L)
})

test_that("notify shows the notification, records it and returns its id", {
  session <- shiny::MockShinySession$new()
  expect_null(puzzleapp:::message_history(NULL))  # no Shiny session: no history

  id <- puzzleapp:::notify("Session 's1' saved.", type = "message", session = session)
  id2 <- puzzleapp:::notify("Check the flags", type = "warn", duration = NULL, id = "box", session = session)
  h <- recorded(session)
  expect_identical(texts(h), c("Session 's1' saved.", "Check the flags"))
  expect_identical(vapply(h, `[[`, "", "id"), c(id, "box"))
  expect_identical(id2, "box")
  expect_identical(h[[2]]$type, "warning")  # partial type names as showNotification() takes them
  expect_s3_class(h[[1]]$time, "POSIXct")

  # helpers outside the modules find the session themselves
  shiny::withReactiveDomain(session, puzzleapp:::notify("from a helper"))
  expect_identical(texts(recorded(session))[3], "from a helper")
  expect_identical(recorded(session)[[3]]$type, "default")

  # one history per browser session, also for its modules
  expect_identical(puzzleapp:::message_history(session), puzzleapp:::message_history(session$makeScope("mod")))
  expect_error(puzzleapp:::notify("x", type = "bogus", session = session))
  expect_length(recorded(session), 3)
})

test_that("try_notify and show_session_note record what they show", {
  session <- shiny::MockShinySession$new()
  shiny::withReactiveDomain(session, {
    expect_null(puzzleapp:::try_notify(stop("PanelApp list not found")))
    expect_identical(puzzleapp:::try_notify(42), 42)
  })
  h <- recorded(session)
  expect_identical(texts(h), "PanelApp list not found")
  expect_identical(h[[1]]$type, "error")

  # a session load's box, then its result: one entry per load, with the last text
  shiny::withReactiveDomain(session, {
    puzzleapp:::show_session_note("Session 'A' loaded. Applying its filters.", warning = FALSE)
    puzzleapp:::show_session_note("Session 'A' loaded. Applied: reproduces the saved result.", warning = FALSE, update = TRUE)
    puzzleapp:::show_session_note("Session 'A' flags: 2 placed.", warning = FALSE, id = puzzleapp:::SESSION_FLAGS_NOTE_ID)
    puzzleapp:::show_session_note("Session 'B' loaded: differs now. Applying its filters.", warning = TRUE)
    puzzleapp:::show_session_note("Session 'B' loaded: differs now. Applied: differs.", warning = TRUE, update = TRUE)
  })
  h <- recorded(session)[-1]
  expect_identical(texts(h), c("Session 'A' loaded. Applied: reproduces the saved result.",
                               "Session 'A' flags: 2 placed.",
                               "Session 'B' loaded: differs now. Applied: differs."))
  expect_identical(vapply(h, `[[`, "", "type"), c("message", "message", "warning"))
})

test_that("the Messages list shows entries newest first, with time, type word and count", {
  html <- function(entries) as.character(puzzleapp:::messages_list_ui(entries))
  expect_match(html(list()), "No messages.", fixed = TRUE)

  h <- list(entry("Data loaded!\nSwitch tabs.", time = as.POSIXct("2026-12-10 09:01:02")),
            entry("Column 'X' is read-only.", type = "warning"),
            entry("Saved", type = "default"))
  h[[3]]$count <- 4L
  out <- html(h)
  expect_true(regexpr("Saved", out) < regexpr("read-only", out))
  expect_true(regexpr("read-only", out) < regexpr("Data loaded", out))
  expect_match(out, "09:01:02", fixed = TRUE)
  # the cell is shown with pre-wrap: its line breaks are the message's, and no
  # whitespace is added around the text or before the count
  expect_match(out, ">Saved<span> (×4)</span></td>", fixed = TRUE)
  expect_match(out, ">Data loaded!\nSwitch tabs.</td>", fixed = TRUE)
  expect_match(out, '<tr class="warning">\\s*<td[^>]*>[0-9:]+</td>\\s*<td[^>]*>Warning</td>')
  expect_match(out, '<tr class="info">\\s*<td[^>]*>09:01:02</td>\\s*<td[^>]*>Info</td>')
  expect_match(out, "<tr>\\s*<td[^>]*>[0-9:]+</td>\\s*<td[^>]*>Note</td>")  # default: no row colour
})

test_that("the Messages link counts the entries, opens the list and clears it", {
  dialogs <- list()
  local_mocked_bindings(showModal = function(ui, session = NULL) dialogs[[length(dialogs) + 1]] <<- ui,
                        .package = "shiny")
  shiny::testServer(puzzleapp:::messages_server, {
    expect_identical(output$label, "Messages (0)")
    puzzleapp:::notify("first", type = "message")
    puzzleapp:::notify("second", type = "error")
    session$flushReact()
    expect_identical(output$label, "Messages (2)")
    expect_true(regexpr("second", output$list$html) < regexpr("first", output$list$html))

    session$setInputs(open = 1)
    expect_length(dialogs, 1)
    dialog <- as.character(dialogs[[1]])
    expect_match(dialog, sprintf('id="%s"', session$ns("list")), fixed = TRUE)
    expect_match(dialog, sprintf('id="%s"', session$ns("clear")), fixed = TRUE)

    session$setInputs(clear = 1)
    expect_identical(output$label, "Messages (0)")
    expect_match(output$list$html, "No messages.", fixed = TRUE)
  })
})
