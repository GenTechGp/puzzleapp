library(testthat)

# =============================================================================
# One rule for filter names (FEAT-02 step 1): a name starts with a letter or
# digit, then uses only letters, digits, "_" and "." (FILTER_NAME_PATTERN,
# valid_filter_name(), FILTER_NAME_RULE in R/filter_utility_legacy.R). The
# Filter tab's Save filter (save_filters() and its observer in R/filterServer.R)
# refuses any other name and writes nothing; it says "Filters saved as ..." only
# after the file is written, and refreshes the dropdowns only then.
# =============================================================================

skip_if_not_installed("shiny")

# Every path under root, hidden ones included
tree <- function(root) sort(list.files(root, recursive = TRUE, all.files = TRUE, include.dirs = TRUE, no.. = TRUE))

# The logger reads session$request, which the mock session only stubs, with a warning
quiet_mock_request <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("session$request", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
  })
}

# Calls save_filters() with the Filter tab's name input set to name, in a mock
# browser session. Returns its result and the messages it showed ("type: text").
save_as <- function(name, dir) {
  session <- shiny::MockShinySession$new()
  input <- list(filters_save_name = name, inher = "Dominant/De Novo", save_panelapp_hpo = TRUE)
  result <- quiet_mock_request(shiny::withReactiveDomain(session,
    puzzleapp:::save_filters(input, character(0), dir, samples = list(), sticky = FALSE)))
  list(result = result, messages = shown(session))
}

shown <- function(session) {
  entries <- shiny::isolate(puzzleapp:::message_history(session)())
  vapply(entries, function(e) paste0(e$type, ": ", as.character(e$ui)), "")
}

rule_error <- function(what) paste0("error: Filters not saved: ", what, " ", puzzleapp:::FILTER_NAME_RULE)

# ---- The rule ----------------------------------------------------------------

test_that("valid_filter_name accepts letters, digits, '_' and '.' after a leading letter or digit", {
  for (name in c("AD_v2", "2024.dyst", "a.b_c", "X", "AD_mendeliome_SV2")) {
    expect_true(puzzleapp:::valid_filter_name(name), info = name)
  }
})

test_that("valid_filter_name refuses everything else, without trimming or rewriting", {
  refused <- list("", " ", " AD", "AD ", ".hidden", "_x", "a/b", "../x", "a\\b", "a b", "a-b", "a|b", "a&b",
                  "(a)", "a!", "\u00fc", "a\n", "a\tb", NA_character_, NULL, c("a", "b"), 1)
  for (name in refused) {
    expect_false(puzzleapp:::valid_filter_name(name), info = paste(deparse(name), collapse = ""))
  }
})

test_that("every bundled pre-saved filter has a valid name", {
  files <- list.files(system.file("extdata", "pre_saved_filters", package = "puzzleapp"), all.files = TRUE, no.. = TRUE)
  expect_gte(length(files), 5)
  expect_true(all(tools::file_ext(files) == "tsv"))
  for (file in files) expect_true(puzzleapp:::valid_filter_name(tools::file_path_sans_ext(file)), info = file)
})

# ---- save_filters() ------------------------------------------------------------

test_that("save_filters refuses an empty or invalid name: one error naming the rule, nothing written", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "work", ".puzzleapp"), recursive = TRUE)
  dir <- file.path(root, "work", ".puzzleapp", "saved_filters")  # missing: must not be created either
  before <- tree(root)

  for (name in c("../x", ".x", "a/b", " AD")) {
    out <- save_as(name, dir)
    expect_false(out$result, info = name)
    expect_identical(out$messages, rule_error(sprintf("'%s' is not a valid name.", name)), info = name)
    expect_identical(tree(root), before, info = name)
  }
  for (name in list("", NULL)) {
    out <- save_as(name, dir)
    expect_false(out$result)
    expect_identical(out$messages, rule_error("type a name."))
  }
  expect_identical(tree(root), before)

  # a subfolder that exists: "a/b" would be written into it today
  dir.create(file.path(dir, "a"), recursive = TRUE)
  before <- tree(root)
  expect_false(save_as("a/b", dir)$result)
  expect_identical(tree(root), before)
})

test_that("save_filters writes <name>.tsv, creating the folder, and returns TRUE", {
  root <- withr::local_tempdir()
  dir <- file.path(root, "work", ".puzzleapp", "saved_filters")
  out <- save_as("AD_v2", dir)
  expect_true(out$result)
  expect_identical(out$messages, character(0))  # the observer says "saved"
  expect_identical(tree(root), c("work", "work/.puzzleapp", "work/.puzzleapp/saved_filters",
                                 "work/.puzzleapp/saved_filters/AD_v2.tsv"))
  expect_identical(puzzleapp:::read_filter_file(file.path(dir, "AD_v2.tsv"))$Inheritance, "Dominant/De Novo")
})

test_that("save_filters returns FALSE after its error when the folder or the file cannot be written", {
  root <- withr::local_tempdir()
  puzzleapp_dir <- file.path(root, "work", ".puzzleapp")
  dir <- file.path(puzzleapp_dir, "saved_filters")
  dir.create(dir, recursive = TRUE)
  withr::defer(Sys.chmod(c(dir, puzzleapp_dir), "0755"))  # before the temp dir is removed
  Sys.chmod(dir, "0555")
  skip_if(file.access(dir, 2) == 0, "read-only folders are still writable (running as root?)")

  # the file
  out <- save_as("AD_v2", dir)
  expect_false(out$result)
  expect_length(out$messages, 1)
  expect_match(out$messages, "^error: Filters not saved: .*AD_v2\\.tsv")
  expect_false(file.exists(file.path(dir, "AD_v2.tsv")))

  # the folder (create_safe_dir() fails)
  unlink(dir, recursive = TRUE)
  Sys.chmod(puzzleapp_dir, "0555")
  out <- save_as("AD_v2", dir)
  expect_false(out$result)
  expect_identical(out$messages, sprintf("error: Filters not saved: cannot create the folder %s.", dir))
  expect_false(dir.exists(dir))
})

# ---- The Filter tab's save button ------------------------------------------------

test_that("Save filter refuses a bad name, and says 'saved' and lists the filter only after a write", {
  root <- withr::local_tempdir()
  work_dir <- file.path(root, "work")
  dir <- file.path(work_dir, ".puzzleapp", "saved_filters")
  dir.create(dir, recursive = TRUE)  # as create_work_dir() does when the app starts
  store <- preset_load_store(work_dir, preset_load_vep())

  updates <- list()  # updateSelectizeInput() calls: list(id, choices)
  local_mocked_bindings(
    updateSelectizeInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) {
      updates[[length(updates) + 1]] <<- list(id = inputId, choices = choices)
    },
    .package = "puzzleapp"
  )
  dropdowns <- function() { out <- updates; updates <<- list(); out }
  dropdown_choices <- function(calls, id) {
    calls <- Filter(function(u) identical(u$id, id) && !is.null(u$choices), calls)
    if (length(calls) == 0) NULL else calls[[length(calls)]]$choices
  }

  quiet_mock_request(shiny::testServer(puzzleapp::selectFiltersServer,
                                       args = list(shared_store = store, shared_rx = preset_load_rx()), {
    session$flushReact()  # the startup run, as when the app opens
    session$setInputs(inher = "Dominant/De Novo", save_panelapp_hpo = TRUE)
    history <- puzzleapp:::message_history(session)
    click_save <- function(name) {
      history(list())
      dropdowns()
      session$setInputs(filters_save_name = name)
      session$setInputs(btn_save_filters = (input$btn_save_filters %||% 0) + 1)
      shown(session)
    }

    before <- tree(root)
    expect_identical(click_save("../x"), rule_error("'../x' is not a valid name."))
    expect_identical(tree(root), before)
    expect_null(dropdown_choices(dropdowns(), "pre_saved_filters"))  # not refreshed

    expect_identical(click_save(""), rule_error("type a name."))
    expect_identical(tree(root), before)

    expect_identical(click_save("AD_v2"), "message: Filters saved as 'AD_v2'.")
    expect_true(file.exists(file.path(dir, "AD_v2.tsv")))
    calls <- dropdowns()
    expect_true("AD_v2" %in% dropdown_choices(calls, "pre_saved_filters"))
    expect_true("AD_v2" %in% dropdown_choices(calls, "delete_pre_saved_filters"))
  }))
})
