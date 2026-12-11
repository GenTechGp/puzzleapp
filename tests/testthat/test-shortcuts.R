library(testthat)

# =============================================================================
# Shortcuts ("+" menu, "Add a shortcut", on the main tab row): links to tabs inside other tabs
# (e.g. Help > Logs) that open those tabs (R/shortcuts.R).
# =============================================================================

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")

# Main tabs shaped like the app's: Help holds a tabset, its About tab another
# one after other content, and Raw holds a tabset without an id.
example_tabs <- function() {
  list(
    shiny::tabPanel("Home", "home"),
    shiny::tabPanel("SV", "sv"),
    shiny::tabPanel(
      "Help",
      shiny::tabsetPanel(
        id = "help_tabs",
        shiny::tabPanel("Logs", "logs"),
        shiny::tabPanel("About", shiny::tagList(
          shiny::p("text"),
          shiny::tabsetPanel(id = "doc_tabs", shiny::tabPanel("SNV TSV", "s"), shiny::tabPanel("SV TSV", "v"))
        )),
        shiny::tabPanel("Raw", shiny::tabsetPanel(shiny::tabPanel("No id", "x")))
      )
    )
  )
}

labels <- function(targets) vapply(targets, `[[`, "", "label")
groups <- function(targets) vapply(targets, `[[`, "", "group")

test_that("shortcut_targets lists the tabs inside the main tabs, a tabset at a time", {
  targets <- puzzleapp::shortcut_targets(example_tabs(), "main_tabs")

  # main tabs are not listed; the tabset without an id is skipped
  expect_identical(labels(targets), c("Logs", "About", "Raw", "SNV TSV", "SV TSV"))
  expect_identical(groups(targets), c(rep("Help", 3), rep("Help › About", 2)))

  # the tab to open in each tabset, from the main one down
  expect_identical(targets[[1]]$path, c(main_tabs = "Help", help_tabs = "Logs"))
  expect_identical(targets[[4]]$path, c(main_tabs = "Help", help_tabs = "About", doc_tabs = "SNV TSV"))

  expect_identical(puzzleapp::shortcut_targets(list(shiny::tabPanel("Home", "home")), "main_tabs"), list())
})

test_that("shortcut_targets finds the About tab's documentation tables", {
  tabs <- list(shiny::tabPanel("Help", shiny::tabsetPanel(id = "help_tabs", shiny::tabPanel("About", puzzleapp::aboutUI("about")))))
  targets <- puzzleapp::shortcut_targets(tabs, "main_tabs")
  doc <- Filter(function(t) "doc_tabs" %in% names(t$path), targets)
  expect_gt(length(doc), 0)
  expect_identical(unique(groups(doc)), "Help › About")
})

test_that("shortcuts_ui puts the menu, with a heading per group, and the links on the tab row", {
  targets <- puzzleapp::shortcut_targets(example_tabs(), "main_tabs")
  html <- as.character(shiny::tabsetPanel(id = "main_tabs", !!!example_tabs(), !!!puzzleapp::shortcuts_ui("shortcuts", targets)))

  menu <- regexpr('title="Add a shortcut"', html, fixed = TRUE)
  # a "+" to see, words for screen readers
  expect_match(html, '<span aria-hidden="true">+</span>', fixed = TRUE)
  expect_match(html, '<span class="sr-only">Add a shortcut</span>', fixed = TRUE)
  expect_gt(menu, regexpr('data-value="Help"', html, fixed = TRUE))  # right of Help
  expect_gt(regexpr('id="shortcuts-links"', html, fixed = TRUE), menu)  # links right of the menu
  expect_match(html, '<li class="dropdown-header">Help</li>', fixed = TRUE)
  expect_match(html, '<li class="dropdown-header">Help › About</li>', fixed = TRUE)
  expect_match(html, 'id="shortcuts-add_4"[^>]*>.*SNV TSV')
  # the main tabs stay a tab input; the menu's links are not tabs
  expect_match(html, 'id="main_tabs"', fixed = TRUE)

  expect_identical(puzzleapp::shortcuts_ui("shortcuts", list()), list())
})

test_that("shortcuts_server adds each link once, opens its tab and removes it", {
  targets <- puzzleapp::shortcut_targets(example_tabs(), "main_tabs")
  opened <- list()
  local_mocked_bindings(
    updateTabsetPanel = function(session, inputId, selected = NULL) {
      opened[[length(opened) + 1]] <<- c(session$ns(inputId), selected)
    },
    .package = "shiny"
  )

  shiny::testServer(puzzleapp::shortcuts_server, args = list(targets = targets), {
    session$setInputs(add_4 = 1)  # SNV TSV
    session$setInputs(add_1 = 1)  # Logs
    session$setInputs(add_4 = 2)  # SNV TSV again: no second link
    expect_identical(added(), c(4L, 1L))
    links <- output$links$html
    expect_match(links, "SNV TSV.*Logs")
    # no whitespace between the links: it would widen the gap beyond the margin
    expect_match(links, '</span><span class="puzzleapp-shortcut">', fixed = TRUE)
    expect_match(links, 'title="Help › About › SNV TSV"', fixed = TRUE)
    expect_match(links, 'aria-label="Remove the Logs shortcut"', fixed = TRUE)

    # each tabset on the way, by the app's ids, not namespaced to the module.
    # (The mock's root session has an id prefix of its own; the app's has none.)
    session$setInputs(go_4 = 1)
    app_id <- session$rootScope()$ns
    expect_identical(opened, list(c(app_id("main_tabs"), "Help"), c(app_id("help_tabs"), "About"),
                                  c(app_id("doc_tabs"), "SNV TSV")))
    expect_false(identical(app_id("main_tabs"), session$ns("main_tabs")))

    session$setInputs(remove_4 = 1)
    expect_identical(added(), 1L)
    expect_no_match(output$links$html, "SNV TSV", fixed = TRUE)
  })
})
