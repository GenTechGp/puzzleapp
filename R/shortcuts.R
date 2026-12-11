# Shortcuts to tabs inside other tabs (e.g. Help > Logs). A "+" menu ("Add a
# shortcut") on the main tab row, right of Help, lists those tabs; picking one
# adds a link to the row, right of the "+", that opens the tab, and the × on
# the link removes it. The links belong to the browser session and are kept
# in memory only; a page reload starts without any.
#
# The list is read from the main tabs as the app builds them
# (shortcut_targets()), so a tab added to a tabset that has an id is listed
# without further change.

# The words of a tag's class attribute
tag_classes <- function(x) {
  strsplit(htmltools::tagGetAttribute(x, "class") %||% "", "\\s+")[[1]]
}

is_tab_pane <- function(x) {
  inherits(x, "shiny.tag") && "tab-pane" %in% tag_classes(x) &&
    !is.null(htmltools::tagGetAttribute(x, "data-value"))
}

# The tabsets (tabsetPanel()s) in x, a tag, tag list or list of them, without
# looking inside the tabsets found.
find_tabsets <- function(x) {
  if (inherits(x, "shiny.tag")) {
    if ("tabbable" %in% tag_classes(x)) return(list(x))
    return(find_tabsets(x$children))
  }
  if (is.list(x)) return(do.call(c, lapply(x, find_tabsets)))
  list()
}

# A tabsetPanel()'s id (NULL when it has none) and its tabs (tab panes)
tabset_parts <- function(tabset) {
  kids <- Filter(function(k) inherits(k, "shiny.tag"), tabset$children)
  nav <- Find(function(k) identical(k$name, "ul"), kids)
  content <- Find(function(k) "tab-content" %in% tag_classes(k), kids)
  list(
    id = if (!is.null(nav)) htmltools::tagGetAttribute(nav, "id"),
    panes = if (!is.null(content)) Filter(is_tab_pane, content$children) else list()
  )
}

#' Tabs a shortcut can open
#'
#' Every tab of a tabset with an id that sits inside one of the main tabs, at
#' any depth (e.g. Help > Logs, Help > About > SNV TSV). The main tabs
#' themselves are on the tab row already and are not listed. Tabsets without
#' an id cannot be switched to and are skipped, with the tabs inside them.
#'
#' @param tabs The main tabs: the `tabPanel()`s given to the main
#'   `tabsetPanel()`.
#' @param tabset_id The main `tabsetPanel()`'s id.
#' @return A list of targets, each `list(label, group, path)`: `label` is the
#'   tab's name; `path` names the tabsets from the main one down, each with
#'   the tab to open in it (e.g. `c(main_tabs = "Help", help_tabs = "Logs")`);
#'   `group` is the names of the tabs it sits in, joined with " › " (e.g.
#'   "Help"). The tabs of one tabset are listed together, in tab order,
#'   before the tabs of tabsets inside them.
#' @export
shortcut_targets <- function(tabs, tabset_id) {
  targets <- list()
  walk <- function(id, panes, path, labels) {
    values <- vapply(panes, htmltools::tagGetAttribute, "", "data-value")
    if (length(labels) > 0) {  # not the main tabs
      for (v in values) {
        targets[[length(targets) + 1]] <<- list(
          label = v,
          group = paste(labels, collapse = " › "),
          path = c(path, stats::setNames(v, id))
        )
      }
    }
    for (i in seq_along(panes)) {
      for (tabset in find_tabsets(panes[[i]]$children)) {
        parts <- tabset_parts(tabset)
        if (is.null(parts$id)) next
        walk(parts$id, parts$panes, c(path, stats::setNames(values[i], id)), c(labels, values[i]))
      }
    }
  }
  walk(tabset_id, Filter(is_tab_pane, tabs), character(0), character(0))
  targets
}

#' Shortcuts UI
#'
#' The "+" (Add a shortcut) menu, which lists `targets` under the names of the tabs
#' they sit in, and the place for the shortcut links. Both go on the main tab
#' row: pass the result to the main `tabsetPanel()` after its tabs, spliced
#' with `!!!`. Nothing when there are no targets.
#'
#' @param id Module ID
#' @param targets Tabs a shortcut can open, from [shortcut_targets()].
#' @return A list of `bslib` nav items.
#' @export
shortcuts_ui <- function(id, targets) {
  if (length(targets) == 0) return(list())
  ns <- shiny::NS(id)
  items <- list()
  for (i in seq_along(targets)) {
    group <- targets[[i]]$group
    # a string in a nav_menu() is a heading
    if (i == 1 || group != targets[[i - 1]]$group) items <- c(items, list(group))
    items <- c(items, list(bslib::nav_item(shiny::actionLink(ns(paste0("add_", i)), targets[[i]]$label))))
  }
  # A "+" to keep the tab row short. nav_menu() takes no attributes for its
  # toggle, so the tooltip is on the label, which also draws the caret (see
  # the CSS below); screen readers get the words.
  label <- shiny::tags$span(
    class = "puzzleapp-shortcut-add", title = "Add a shortcut",
    shiny::tags$span("+", `aria-hidden` = "true"),
    shiny::tags$span(class = "sr-only", "Add a shortcut"),
    shiny::tags$b(class = "caret")
  )
  list(
    bslib::nav_menu(label, !!!items, value = ns("menu")),
    bslib::nav_item(
      shiny::tags$head(shiny::tags$style(shiny::HTML("
      /* The \"+\" label covers its whole toggle, padding (.nav > li > a:
         10px 15px) and caret included, so its tooltip shows anywhere on it.
         nav_menu()'s own caret, after the label, is hidden. */
      .puzzleapp-shortcut-add {
          display: inline-block;
          margin: -10px -15px;
          padding: 10px 15px;
      }
      .puzzleapp-shortcut-add + .caret {
          display: none;
      }
      /* A tab's size (.nav-tabs > li > a), with a dashed outline so a
         shortcut does not pass for a tab of its own */
      .puzzleapp-shortcut {
          display: inline-block;
          margin-right: 2px;
          padding: 10px 10px 10px 15px;
          line-height: 1.42857143;
          border: 1px dashed #b0b8c0;
          border-bottom-color: transparent;
          border-radius: 4px 4px 0 0;
      }
      .puzzleapp-shortcut-remove,
      .puzzleapp-shortcut-remove:focus {
          margin-left: 8px;
          color: #6c757d;
          text-decoration: none;
      }
      .puzzleapp-shortcut-remove:hover {
          color: #333;
          text-decoration: none;
      }
      "))),
      shiny::uiOutput(ns("links"), inline = TRUE)
    )
  )
}

#' Shortcuts server
#'
#' Adds a shortcut link when its tab is picked in the "+" menu (once
#' each, in the order picked), opens the tab when the link is clicked and
#' removes the link on its ×.
#'
#' @param id Module ID
#' @param targets The `targets` given to [shortcuts_ui()].
#' @export
shortcuts_server <- function(id, targets) {
  shiny::moduleServer(id, function(input, output, session) {
    added <- shiny::reactiveVal(integer(0))  # indices into targets, in the order added

    lapply(seq_along(targets), function(i) {
      shiny::observeEvent(input[[paste0("add_", i)]], {
        if (!i %in% added()) added(c(added(), i))
      })
      shiny::observeEvent(input[[paste0("remove_", i)]], added(setdiff(added(), i)))
      shiny::observeEvent(input[[paste0("go_", i)]], {
        path <- targets[[i]]$path
        # The tabsets' ids are the app's (root) ids, not this module's
        for (tabset in names(path)) {
          shiny::updateTabsetPanel(session$rootScope(), tabset, selected = path[[tabset]])
        }
      })
    })

    output$links <- shiny::renderUI({
      lapply(added(), function(i) {
        t <- targets[[i]]
        # .noWS: no line break between links, which would show as a space
        # on top of the margin, making the gap wider than between tabs
        shiny::tags$span(
          class = "puzzleapp-shortcut", .noWS = "outside",
          shiny::actionLink(session$ns(paste0("go_", i)), t$label,
                            title = paste(unname(t$path), collapse = " › ")),
          shiny::actionLink(session$ns(paste0("remove_", i)), "×",
                            class = "puzzleapp-shortcut-remove",
                            title = "Remove shortcut",
                            `aria-label` = paste("Remove the", t$label, "shortcut"))
        )
      })
    })
  })
}
