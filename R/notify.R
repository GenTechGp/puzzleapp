# Notification history. Notifications close after a few seconds or when the
# user closes them, and some carry results needed later (a session load's
# result, its flags report). notify() shows a notification exactly as
# shiny::showNotification() does and also records it; the "Messages (N)" link
# at the right of the tab bar (messages_ui()/messages_server()) lists the
# records, newest first. The history belongs to the browser session and is kept in
# memory only (session$userData); a page reload starts a new one.
#
# Progress boxes that are removed again with removeNotification() (the IGV
# "Loading ..." boxes) call showNotification() directly and are not recorded.

# Most entries kept; the oldest are dropped first.
MESSAGE_HISTORY_MAX <- 200L

# Notification types (as in shiny::showNotification()), with the word and the
# Bootstrap table-row class each is listed with.
MESSAGE_TYPE_STYLE <- list(
  default = c(label = "Note",    class = ""),
  message = c(label = "Info",    class = "info"),
  warning = c(label = "Warning", class = "warning"),
  error   = c(label = "Error",   class = "danger")
)

# The history of a browser session: a reactiveVal with a list of entries,
# oldest first. Created on first use, so notifications shown before
# messages_server() starts are kept too. Module sessions share the userData of
# their browser session. NULL outside a Shiny session.
message_history <- function(session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session)) return(NULL)
  if (is.null(session$userData$puzzleapp_messages)) {
    session$userData$puzzleapp_messages <- shiny::reactiveVal(list())
  }
  session$userData$puzzleapp_messages
}

# Add entry, list(id, time, type, ui, count), to entries (oldest first):
# - update = TRUE: the box with entry$id was shown again with new text (e.g. a
#   session load's box with the result of its Apply). The entry replaces the
#   newest one with that id and moves to the end; it is appended if there is
#   none (e.g. after Clear).
# - otherwise the same type and text as the newest entry add to its count.
# - at most `limit` entries; the oldest are dropped.
add_message <- function(entries, entry, update = FALSE, limit = MESSAGE_HISTORY_MAX) {
  n <- length(entries)
  if (update && !is.null(entry$id)) {
    same_id <- which(vapply(entries, function(e) identical(e$id, entry$id), logical(1)))
    if (length(same_id) > 0) {
      i <- max(same_id)
      entry$count <- entries[[i]]$count
      entries <- entries[-i]
    }
  } else if (n > 0 && identical(entries[[n]]$type, entry$type) && identical(entries[[n]]$ui, entry$ui)) {
    entry$count <- entries[[n]]$count + 1L
    entries <- entries[-n]
  }
  entries <- c(entries, list(entry))
  if (length(entries) > limit) entries <- utils::tail(entries, limit)
  entries
}

# shiny::showNotification() that also records the notification in the
# Messages list. Takes its arguments (action, duration, closeButton via ...)
# and returns the notification id. update = TRUE replaces the list entry of
# the box with the same id instead of adding one (see add_message()).
notify <- function(ui, ..., id = NULL, type = "default", update = FALSE,
                   session = shiny::getDefaultReactiveDomain()) {
  type <- match.arg(type, names(MESSAGE_TYPE_STYLE))
  id <- shiny::showNotification(ui, ..., id = id, type = type, session = session)
  history <- message_history(session)
  if (!is.null(history)) {
    entry <- list(id = id, time = Sys.time(), type = type, ui = ui, count = 1L)
    history(add_message(shiny::isolate(history()), entry, update = update))
  }
  invisible(id)
}

# The list in the Messages dialog, newest first.
messages_list_ui <- function(entries) {
  if (length(entries) == 0) return(shiny::tags$p("No messages."))
  rows <- lapply(rev(entries), function(e) {
    style <- MESSAGE_TYPE_STYLE[[e$type]]
    shiny::tags$tr(
      class = if (nzchar(style[["class"]])) style[["class"]],
      shiny::tags$td(class = "puzzleapp-message-meta", format(e$time, "%H:%M:%S")),
      shiny::tags$td(class = "puzzleapp-message-meta", style[["label"]]),
      # .noWS: no line breaks or indentation in the HTML, which pre-wrap would show
      shiny::tags$td(class = "puzzleapp-message-text", .noWS = "inside", e$ui,
                     if (e$count > 1) shiny::tags$span(.noWS = "before", sprintf(" (×%d)", e$count)))
    )
  })
  shiny::tags$table(
    class = "table table-condensed",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Time"), shiny::tags$th("Type"), shiny::tags$th("Message"))),
    shiny::tags$tbody(rows)
  )
}

#' Messages link UI
#'
#' A "Messages (N)" link that opens the notifications shown in this browser
#' session, newest first. The app places it on the tab bar, left of the
#' version label.
#'
#' @param id Module ID
#' @return Shiny UI object
#' @export
messages_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$head(shiny::tags$style(shiny::HTML("
    .puzzleapp-message-meta {
        white-space: nowrap;
    }
    .puzzleapp-message-text {
        white-space: pre-wrap;
    }
    "))),
    shiny::actionLink(ns("open"), shiny::textOutput(ns("label"), inline = TRUE))
  )
}

#' Messages link server
#'
#' Keeps the link's count up to date and opens the list, with a Clear button.
#'
#' @param id Module ID
#' @export
messages_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    history <- message_history(session)
    output$label <- shiny::renderText(sprintf("Messages (%d)", length(history())))
    # Updates while the dialog is open (e.g. a session load's result)
    output$list <- shiny::renderUI(messages_list_ui(history()))

    shiny::observeEvent(input$open, {
      shiny::showModal(shiny::modalDialog(
        title = "Messages (newest first)",
        shiny::uiOutput(session$ns("list")),
        footer = shiny::tagList(shiny::actionButton(session$ns("clear"), "Clear"), shiny::modalButton("Close")),
        size = "l", easyClose = TRUE
      ))
    })
    shiny::observeEvent(input$clear, history(list()))
  })
}
