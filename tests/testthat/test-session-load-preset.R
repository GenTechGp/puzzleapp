library(testthat)

# =============================================================================
# Restoring the Filter tab's inputs from a session or a pre-saved filter
# (R/filterServer.R). The browser reports each restored value back at no fixed
# time; those reports must not trigger the inputs' own handlers:
# - the pre-saved filter dropdown: a load shows the session's preset name, and
#   that report must not apply the plain preset over the session's values;
# - the impact level dropdown: a restored level must not re-tick the consequence
#   checkboxes from its terms, which drops terms ticked outside it.
# Any change by the user still acts as before. Custom allele counts are drawn
# with the restored values selected, so they need no report and no wait.
# =============================================================================

skip_if_not_installed("shiny")

preset_load_vep <- function() {
  data.table::fread(system.file("extdata", "db", "vep_consequences", "October_2025",
                                "vep_annotations.tsv", package = "puzzleapp"))
}

preset_load_store <- function(work_dir, vep) {
  shiny::reactiveValues(
    work_dir = work_dir,
    pedigree = data.table::data.table(sample_id = "P1", kinship = "proband"),
    samples = lapply(c("P1", "M1", "F1"), function(id) list(sample_id = id)),
    original_data = list(SNV = data.table::data.table(ID = 1L), SV = data.table::data.table(ID = 1L)),
    vep_consequences = vep,
    last_applied = NULL, loaded_session = NULL, unplaced_flags = NULL
  )
}

preset_load_rx <- function() {
  list(data_version = shiny::reactiveVal(1L), panelapp_version = shiny::reactiveVal(0L),
       applied_version = shiny::reactiveVal(0L))
}

bundled_presets <- function(vep) puzzleapp:::read_search_files(NULL, flag_all = TRUE, vep_consequences = vep)

# Runs `steps(session, h)` against the filter module. update_filters_params()
# records what it was asked to restore, named "session" (a session's values over
# Reset_all) or by preset (its values over Reset_SNV_SV); updateCheckboxGroupInput()
# records the checkboxes the module ticks itself; radioButtons() records the Custom
# allele counts the table is drawn with. h$load(name) loads session_filters, or
# other_sessions[[name]]; h$applied(), h$ticked() and h$drawn() return what was
# recorded since their last call (h$drawn(): the last count drawn per sample).
# saved_presets: pre-saved filters (lists of key = value) in the working dir.
with_preset_module <- function(session_filters, steps, other_sessions = list(), saved_presets = list()) {
  work_dir <- withr::local_tempdir()
  preset_dir <- file.path(work_dir, ".puzzleapp", "saved_filters")
  dir.create(preset_dir, recursive = TRUE)
  for (name in names(saved_presets)) {
    p <- saved_presets[[name]]
    writeLines(paste(names(p), unlist(p), sep = "\t"), file.path(preset_dir, paste0(name, ".tsv")))
  }
  vep <- preset_load_vep()
  presets <- bundled_presets(vep)
  applied <- character()
  ticked <- list()
  drawn <- character()
  label <- function(params) {
    for (f in c(list(session_filters), other_sessions)) {
      if (identical(params, modifyList(presets$Reset_all, f))) return("session")
    }
    hit <- names(presets)[vapply(presets, function(p) identical(params, modifyList(presets$Reset_SNV_SV, p)), TRUE)]
    if (length(hit) > 0) hit[1] else "other"
  }
  local_mocked_bindings(
    update_filters_params = function(search_params, session) applied <<- c(applied, label(search_params)),
    updateCheckboxGroupInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) {
      ticked[[length(ticked) + 1]] <<- list(id = inputId, selected = as.character(selected))
    },
    radioButtons = function(inputId, label, choices = NULL, selected = NULL, ...) {
      drawn[[sub("^.*allele_", "", inputId)]] <<- as.character(selected)
      shiny::radioButtons(inputId, label, choices = choices, selected = selected, ...)
    },
    load_session_data = function(input, session_name, ...) {
      list(filters = other_sessions[[session_name]] %||% session_filters, flags = list(SNV = NULL, SV = NULL))
    },
    notify_session_provenance = function(...) invisible(),
    notify_session_flags = function(...) invisible(),
    .package = "puzzleapp"
  )
  # the logger reads session$request, which the mock session only stubs, with a warning
  withCallingHandlers(
    shiny::testServer(puzzleapp::selectFiltersServer,
                      args = list(shared_store = preset_load_store(work_dir, vep), shared_rx = preset_load_rx()), {
      h <- list(
        load = function(name = "s1") {
          session$setInputs(available_sessions = name)
          session$setInputs(btn_load_session = (input$btn_load_session %||% 0) + 1)
        },
        applied = function() { out <- applied; applied <<- character(); out },
        ticked = function() { out <- ticked; ticked <<- list(); out },
        drawn = function() { output$allele_ui; out <- drawn; drawn <<- character(); out }
      )
      session$flushReact()  # the startup run, as when the app opens
      steps(session, h)
    }),
    warning = function(w) {
      if (grepl("session$request", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    }
  )
}

session_with_preset <- list(PreSaved_Filter = "Dominant_DeNovo_Permissive",
                            Inheritance = "Dominant/De Novo", SNV_REVEL = "0.5")

# ---- Pre-saved filter dropdown ----------------------------------------------

test_that("the dropdown change a session load causes does not apply the preset over the session", {
  with_preset_module(session_with_preset, function(session, h) {
    session$setInputs(pre_saved_filters = "")
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Restrictive")
    expect_identical(h$applied(), "Dominant_DeNovo_Restrictive")

    h$load()
    expect_identical(h$applied(), "session")
    # the browser reports the name the load put in the dropdown: shown, not applied
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(h$applied(), character())

    # later picks by the user apply, the session's preset included
    session$setInputs(pre_saved_filters = "Recessive_Restrictive")
    expect_identical(h$applied(), "Recessive_Restrictive")
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(h$applied(), "Dominant_DeNovo_Permissive")
  })
})

test_that("loading a session whose preset is already shown changes nothing in the dropdown", {
  with_preset_module(session_with_preset, function(session, h) {
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    h$applied()
    h$load()
    expect_identical(h$applied(), "session")
    # no note was left: a later pick of another preset and back applies both
    session$setInputs(pre_saved_filters = "Recessive_Restrictive")
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(h$applied(), c("Recessive_Restrictive", "Dominant_DeNovo_Permissive"))
  })
})

test_that("a session without a preset clears the dropdown and nothing is applied over it", {
  no_preset <- list(Inheritance = "Dominant/De Novo", SNV_REVEL = "0.5")
  with_preset_module(no_preset, function(session, h) {
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Restrictive")
    h$applied()
    h$load()
    expect_identical(h$applied(), "session")
    session$setInputs(pre_saved_filters = "")
    expect_identical(h$applied(), character())
  })
})

test_that("a pick by the user before the load's change arrives clears the note", {
  with_preset_module(session_with_preset, function(session, h) {
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Restrictive")
    h$applied()
    h$load()
    h$applied()
    # the load's change never comes; the user's own picks all apply
    session$setInputs(pre_saved_filters = "Recessive_Restrictive")
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(h$applied(), c("Recessive_Restrictive", "Dominant_DeNovo_Permissive"))
  })
})

# ---- Impact level and consequence ticks ---------------------------------------

high <- c("frameshift_variant", "transcript_ablation", "transcript_amplification", "feature_elongation",
          "feature_truncation", "splice_acceptor_variant", "splice_donor_variant", "start_lost",
          "stop_gained", "stop_lost")
moderate <- c("inframe_insertion", "inframe_deletion", "missense_variant", "protein_altering_variant")

# HIGH with stop_lost unticked by hand and missense_variant (MODERATE) ticked by hand
session_ticks <- c(setdiff(high, "stop_lost"), "missense_variant")
session_with_ticks <- list(Inheritance = "Dominant/De Novo", SNV_Consequence = "HIGH",
                           SNV_Annotation = paste(session_ticks, collapse = ";"))

test_that("a session's impact level, reported back late and in any order, keeps its ticks", {
  with_preset_module(session_with_ticks, function(session, h) {
    # before the load the user shows MODERATE; the module ticks its terms
    session$setInputs(consequence = "MODERATE")
    session$setInputs(conseq_checkboxes = moderate)
    h$ticked()

    h$load()
    expect_identical(h$applied(), "session")
    # ticks reported before the impact level: not read against the old level
    session$setInputs(conseq_checkboxes = session_ticks)
    session$setInputs(consequence = "HIGH")
    expect_identical(h$ticked(), list())

    # the user adds MODERATE: its terms are ticked, stop_lost stays unticked
    session$setInputs(consequence = c("HIGH", "MODERATE"))
    t <- h$ticked()
    expect_length(t, 1)
    expect_identical(t[[1]]$id, "conseq_checkboxes")
    expect_setequal(t[[1]]$selected, setdiff(c(high, moderate), "stop_lost"))
  })
})

test_that("a pre-saved filter that clears the impact level keeps its own ticks", {
  vep <- preset_load_vep()
  presets <- bundled_presets(vep)
  preset_ticks <- strsplit(modifyList(presets$Reset_SNV_SV, presets$Dominant_DeNovo_Permissive)$SNV_Annotation, ";")[[1]]
  expect_gt(length(preset_ticks), 0)
  with_preset_module(session_with_preset, function(session, h) {
    session$setInputs(consequence = "HIGH")
    session$setInputs(conseq_checkboxes = high)
    h$ticked()

    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(h$applied(), "Dominant_DeNovo_Permissive")
    # the cleared impact level is reported back: it must not untick everything
    session$setInputs(consequence = NULL)
    session$setInputs(conseq_checkboxes = preset_ticks)
    expect_identical(h$ticked(), list())

    # a level the user picks afterwards re-ticks as before
    session$setInputs(consequence = "MODERATE")
    t <- h$ticked()
    expect_length(t, 1)
    expect_setequal(t[[1]]$selected, moderate)
  })
})

test_that("a restored impact level the input already shows leaves no note behind", {
  with_preset_module(session_with_ticks, function(session, h) {
    session$setInputs(consequence = "HIGH")
    session$setInputs(conseq_checkboxes = session_ticks)
    h$ticked()
    h$load()
    # nothing changes in the browser, so nothing is reported; the user's next change acts
    session$setInputs(consequence = character(0))
    t <- h$ticked()
    expect_length(t, 1)
    expect_identical(t[[1]]$selected, character(0))
  })
})

# ---- Terms unticked by hand ---------------------------------------------------
# The module remembers the terms of the selected impact levels the user unticked,
# so adding a level keeps them unticked. Reset all forgets them, and unticking the
# last box counts like any other untick.

test_that("Reset all forgets the terms unticked by hand, whatever order the browser reports in", {
  with_preset_module(session_with_ticks, function(session, h) {
    session$setInputs(consequence = "HIGH")
    session$setInputs(conseq_checkboxes = high)
    session$setInputs(conseq_checkboxes = setdiff(high, "stop_lost"))
    h$ticked()

    session$setInputs(btn_reset = 1)
    # the cleared boxes reported before the cleared level: not read against HIGH
    session$setInputs(conseq_checkboxes = NULL)
    session$setInputs(consequence = NULL)
    expect_identical(h$ticked(), list())

    session$setInputs(consequence = "HIGH")
    t <- h$ticked()
    expect_length(t, 1)
    expect_setequal(t[[1]]$selected, high)
  })
})

test_that("unticking the last box is remembered", {
  with_preset_module(session_with_ticks, function(session, h) {
    session$setInputs(consequence = "HIGH")
    for (n in rev(seq_along(high))) session$setInputs(conseq_checkboxes = high[seq_len(n)])
    session$setInputs(conseq_checkboxes = NULL)
    h$ticked()

    session$setInputs(consequence = c("HIGH", "MODERATE"))
    t <- h$ticked()
    expect_length(t, 1)
    expect_setequal(t[[1]]$selected, moderate)
  })
})

test_that("clearing the impact level forgets its unticks, as switching to another level does", {
  with_preset_module(session_with_ticks, function(session, h) {
    session$setInputs(consequence = "HIGH")
    session$setInputs(conseq_checkboxes = setdiff(high, "stop_lost"))
    h$ticked()

    session$setInputs(consequence = character(0))
    expect_identical(h$ticked()[[1]]$selected, character(0))
    session$setInputs(conseq_checkboxes = NULL)  # the browser reports the cleared boxes
    session$setInputs(consequence = "HIGH")
    expect_setequal(h$ticked()[[1]]$selected, high)
  })
})

# ---- Custom allele counts ------------------------------------------------------

test_that("filter_custom_allele_counts reads Custom_Allele_Counts of a Custom filter only", {
  f <- puzzleapp:::filter_custom_allele_counts
  expect_identical(f(list(Inheritance = "Custom", Custom_Allele_Counts = "P1:0-1;M1:0; F1 : ")),
                   list(P1 = "0-1", M1 = "0", F1 = ""))
  expect_identical(f(list(Inheritance = "Custom", Custom_Allele_Counts = "P1;;M1:1")), list(P1 = "", M1 = "1"))
  expect_identical(f(list(Inheritance = "Custom", Custom_Allele_Counts = "")), list())
  expect_identical(f(list(Inheritance = "Custom")), list())
  expect_null(f(list(Inheritance = "Dominant/De Novo", Custom_Allele_Counts = "P1:1")))
  expect_null(f(list()))
})

custom_session <- list(Inheritance = "Custom", Custom_Allele_Counts = "P1:0-1;M1:0;F1:")
trio_drawn <- c(P1 = "0-1", M1 = "0", F1 = "")

test_that("a Custom session's allele counts are drawn selected once its inheritance shows", {
  with_preset_module(custom_session, function(session, h) {
    session$setInputs(inher = "Dominant/De Novo")
    h$drawn()
    h$load()
    expect_identical(h$drawn(), character())  # the browser still shows Dominant
    session$setInputs(inher = "Custom")       # ... until it reports the restored inheritance
    expect_identical(h$drawn(), trio_drawn)
  })
})

test_that("loading a Custom session again redraws its counts over picks made by hand", {
  with_preset_module(custom_session, function(session, h) {
    h$load()
    session$setInputs(inher = "Custom")
    h$drawn()
    session$setInputs(allele_P1 = "2")  # picked by hand
    h$load()                            # the same counts again; Custom already shown
    expect_identical(h$drawn(), trio_drawn)
  })
})

test_that("another Custom session's counts replace the table shown", {
  other <- list(s2 = list(Inheritance = "Custom", Custom_Allele_Counts = "P1:1;M1:0-1;F1:2"))
  with_preset_module(custom_session, other_sessions = other, function(session, h) {
    h$load()
    session$setInputs(inher = "Custom")
    h$drawn()
    h$load("s2")
    expect_identical(h$drawn(), c(P1 = "1", M1 = "0-1", F1 = "2"))
  })
})

test_that("Reset all clears the counts: Custom picked by hand afterwards starts at None", {
  with_preset_module(custom_session, function(session, h) {
    h$load()
    session$setInputs(inher = "Custom")
    h$drawn()
    session$setInputs(btn_reset = 1)
    session$setInputs(inher = "")
    session$setInputs(inher = "Custom")
    expect_identical(h$drawn(), c(P1 = "", M1 = "", F1 = ""))
  })
})

test_that("a Custom pre-saved filter's allele counts are drawn selected", {
  custom_preset <- list(Custom_trio = list(Inheritance = "Custom", Custom_Allele_Counts = "P1:1;M1:0;F1:0"))
  with_preset_module(session_with_preset, saved_presets = custom_preset, function(session, h) {
    session$setInputs(pre_saved_filters = "Custom_trio")
    session$setInputs(inher = "Custom")
    expect_identical(h$drawn(), c(P1 = "1", M1 = "0", F1 = "0"))
  })
})
