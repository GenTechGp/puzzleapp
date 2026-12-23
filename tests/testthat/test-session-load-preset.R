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
# with the restored values selected, so they need no report and no wait. A load
# applies the session's own filters.tsv at once, without waiting for the inputs.
# =============================================================================

skip_if_not_installed("shiny")

bundled_presets <- function(vep) puzzleapp:::read_search_files(NULL, flag_all = TRUE, vep_consequences = vep)

# Runs `steps(session, h)` against the filter module. update_filters_params()
# records what it was asked to restore, named "session" (a session's values over
# Reset_all) or by preset (its values over Reset_SNV_SV); updateCheckboxGroupInput()
# records the checkboxes the module ticks itself; radioButtons() records the Custom
# allele counts the table is drawn with; puzzlecore_variant_filter() records the
# filters and allele table each Apply filters with (and keeps every row); notify()
# records each message's text and type.
# h$load(name) loads session_filters ("s1") or other_sessions[[name]], each also
# written as the session's filters.tsv; h$applied(), h$ticked(), h$drawn(),
# h$filtered() and h$messages() return what was recorded since their last call
# (h$drawn(): the last count drawn per sample); h$restored() the values last put
# in the inputs; h$provenance() what the last load passed to
# notify_session_provenance(); h$status() the status line next to Apply;
# h$store is the shared store, h$session_dir(name) a session's directory.
# saved_presets: pre-saved filters in the working dir.
with_preset_module <- function(session_filters, steps, other_sessions = list(), saved_presets = list()) {
  work_dir <- withr::local_tempdir()
  for (name in names(saved_presets)) {
    write_filter_file(saved_presets[[name]], file.path(work_dir, ".puzzleapp", "saved_filters", paste0(name, ".tsv")))
  }
  dir.create(file.path(work_dir, ".puzzleapp", "saved_filters"), recursive = TRUE, showWarnings = FALSE)
  session_dir <- function(name) file.path(work_dir, ".puzzleapp", "saved_sessions", "P1", name)
  for (name in c("s1", names(other_sessions))) {
    write_filter_file(if (name == "s1") session_filters else other_sessions[[name]], file.path(session_dir(name), "filters.tsv"))
  }
  vep <- preset_load_vep()
  presets <- bundled_presets(vep)
  applied <- character()
  ticked <- list()
  drawn <- character()
  filtered <- list()
  provenance <- list()
  messages <- list()
  restored <- NULL
  label <- function(params) {
    for (f in c(list(session_filters), other_sessions)) {
      if (identical(params, modifyList(presets$Reset_all, f))) return("session")
    }
    hit <- names(presets)[vapply(presets, function(p) identical(params, modifyList(presets$Reset_SNV_SV, p)), TRUE)]
    if (length(hit) > 0) hit[1] else "other"
  }
  local_mocked_bindings(
    update_filters_params = function(search_params, session) {
      applied <<- c(applied, label(search_params))
      restored <<- search_params
    },
    updateCheckboxGroupInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) {
      ticked[[length(ticked) + 1]] <<- list(id = inputId, selected = as.character(selected))
    },
    radioButtons = function(inputId, label, choices = NULL, selected = NULL, ...) {
      drawn[[sub("^.*allele_", "", inputId)]] <<- as.character(selected)
      shiny::radioButtons(inputId, label, choices = choices, selected = selected, ...)
    },
    puzzlecore_variant_filter = function(snv_data, sv_data, snv_filters, sv_filters, allele_tab, ...) {
      filtered[[length(filtered) + 1]] <<- list(snv_filters = snv_filters, sv_filters = sv_filters, allele_tab = allele_tab)
      list(snv = snv_data, sv = sv_data)
    },
    notify = function(ui, ..., type = "default") {
      messages[[length(messages) + 1]] <<- list(text = as.character(ui), type = type)
    },
    load_session_data = function(input, session_name, ...) {
      list(filters = other_sessions[[session_name]] %||% session_filters, flags = list(SNV = NULL, SV = NULL))
    },
    notify_session_provenance = function(name, session_dir, shared_store, applied_hash = NULL, note = "") {
      provenance <<- list(applied_hash = applied_hash, note = note)
    },
    notify_session_flags = function(...) invisible(),
    .package = "puzzleapp"
  )
  # the logger reads session$request, which the mock session only stubs, with a warning
  store <- preset_load_store(work_dir, vep)
  withCallingHandlers(
    shiny::testServer(puzzleapp::selectFiltersServer,
                      args = list(shared_store = store, shared_rx = preset_load_rx()), {
      h <- list(
        load = function(name = "s1") {
          session$setInputs(available_sessions = name)
          session$setInputs(btn_load_session = (input$btn_load_session %||% 0) + 1)
        },
        applied = function() { out <- applied; applied <<- character(); out },
        ticked = function() { out <- ticked; ticked <<- list(); out },
        drawn = function() { output$allele_ui; out <- drawn; drawn <<- character(); out },
        filtered = function() { out <- filtered; filtered <<- list(); out },
        messages = function() { out <- messages; messages <<- list(); out },
        restored = function() restored,
        provenance = function() provenance,
        status = function() output$num_variants_after_filtering,
        store = store,
        session_dir = session_dir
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

# ---- The load's Apply ------------------------------------------------------------

test_that("filter_table_of leaves out PanelApp lists missing from the snapshot, and nothing else", {
  pa <- data.table::data.table(Level4 = c("Epilepsy", "Ataxia"))
  params <- list(Inheritance = "Dominant/De Novo", PanelApp_Genes = "Epilepsy;Gone list;Ataxia",
                 Substract_PanelApp_Gene_Lists = "Old list", SNV_REVEL = "0.5", SNV_N_Cohort_max = NA)
  dt <- puzzleapp:::filter_table_of(params, pa)
  expect_identical(dt[[1]], names(params))
  expect_identical(dt[[2]], c("Dominant/De Novo", "Epilepsy;Ataxia", "", "0.5", NA))
  known <- list(PanelApp_Genes = "Epilepsy; Ataxia")
  expect_identical(puzzleapp:::filter_table_of(known, pa)[[2]], "Epilepsy; Ataxia")  # unchanged
})

test_that("a GUI-saved session: the load applies it at once, and its provenance check reads the same filter", {
  complete <- modifyList(bundled_presets(preset_load_vep())$Reset_all, session_with_preset)
  with_preset_module(complete, function(session, h) {
    h$load()  # no Apply click, and nothing reported back by the browser
    f <- h$filtered()
    expect_length(f, 1)
    expect_identical(f[[1]]$snv_filters$revel_value, 0.5)
    last <- shiny::isolate(h$store$last_applied)
    expect_identical(last$source, "session_load")
    file_filter <- puzzleapp:::session_filter_fingerprint(file.path(h$session_dir("s1"), "filters.tsv"),
                                                         shiny::isolate(shiny::reactiveValuesToList(h$store)))
    expect_identical(last$filter$resolved_hash, file_filter$resolved_hash)
    expect_identical(h$provenance(), list(applied_hash = last$filter$resolved_hash, note = ""))
  })
})

test_that("a partial filters.tsv: the load applies what it shows, and the load box names the filled settings", {
  presets <- bundled_presets(preset_load_vep())
  with_preset_module(session_with_preset, function(session, h) {
    h$load()
    last <- shiny::isolate(h$store$last_applied)
    shown <- puzzleapp:::puzzlecore_parse_filter_table(
      puzzleapp:::filter_table_of(modifyList(presets$Reset_all, session_with_preset), NULL))
    expect_identical(last$filter$resolved_hash, puzzleapp:::resolved_filter_hash(shown))
    expect_identical(h$provenance()$applied_hash, last$filter$resolved_hash)
    # every Reset all setting with a value that changes the filter, except the REVEL the session sets
    filled <- c("SNV_SpliceAI_score", "SNV_gnomADv4_AF", "SNV_Genotype_quality", "SNV_Allele_balance",
                "SNV_AlphaMissense", "SV_SVlog_gnomAD_AF", "SV_Genotype_quality", "SV_Allele_balance",
                "SV_SVlog_min_recip_overlap")
    expect_identical(h$provenance()$note, puzzleapp:::filled_settings_note(filled))
  })
})

test_that("the load's Apply uses the session's Custom allele counts, drawn or not", {
  with_preset_module(custom_session, function(session, h) {
    h$load()
    f <- h$filtered()
    expect_length(f, 1)
    tab <- f[[1]]$allele_tab
    expect_identical(stats::setNames(tab$allele_count, tab$sample_id), c(P1 = "0-1", M1 = "0", F1 = ""))
  })
})

test_that("the load's Apply leaves out PanelApp lists the snapshot lacks, as the restored dropdowns do", {
  gone <- list(Inheritance = "Dominant/De Novo", PanelApp_Genes = "Gone list")
  with_preset_module(gone, function(session, h) {
    h$load()
    f <- h$filtered()
    expect_length(f, 1)
    expect_length(f[[1]]$snv_filters$panelapp_filter, 0)
  })
})

test_that("Apply after a load filters with the inputs on screen", {
  # the table of the inputs on screen; the real one needs every Filter tab input
  local_mocked_bindings(capture_filters = function(input, ...) {
    data.table::data.table(Variable = c("Inheritance", "SNV_REVEL"), Value = c(input$inher, as.character(input$revel)))
  }, .package = "puzzleapp")
  with_preset_module(session_with_preset, function(session, h) {
    h$load()
    h$filtered()
    session$setInputs(inher = "Dominant/De Novo", revel = 0.7, btn_apply_filters = 1)
    f <- h$filtered()
    expect_length(f, 1)
    expect_identical(f[[1]]$snv_filters$revel_value, 0.7)
    expect_identical(shiny::isolate(h$store$last_applied$source), "filter_tab")
    expect_identical(h$status(), "Filtered SNV: 1 / 1; SV: 1 / 1")
  })
})

# ---- Filter-key warnings -------------------------------------------------------
# A session load and a saved-filter pick check the file's own keys: unknown,
# renamed and retired keys are each shown once as a warning that stays, prefixed
# with where they came from. A renamed key keeps its value: it replaces Reset's
# value of its current key, on screen and in the load's Apply.

key_problems <- list(Inheritance = "Dominant/De Novo", SNV_Revel = "0.5", SV_Inheritance = "Homozygous Recessive",
                     SV_gnomADv4_AF = "0.001")
key_problem_texts <- function(source) sort(paste0(source, ": ", c(
  "Filter key 'SV_Inheritance' has no effect and was ignored; SVs use the shared 'Inheritance' key.",
  "Filter key 'SV_gnomADv4_AF' is deprecated; rename it to 'SV_SVlog_gnomAD_AF'.",
  "Filter key(s) not recognised and ignored: 'SNV_Revel'.")))
texts_of <- function(messages, type) {
  sort(vapply(Filter(function(m) identical(m$type, type), messages), `[[`, "", "text"))
}

test_that("a session load shows its file's key problems once each, and a renamed key keeps its value", {
  with_preset_module(key_problems, function(session, h) {
    h$messages()
    h$load()
    expect_identical(texts_of(h$messages(), "warning"), key_problem_texts("Session 's1'"))
    f <- h$filtered()
    expect_length(f, 1)
    expect_identical(f[[1]]$sv_filters$svlog_gnomad_af, 0.001)
    # the gnomAD-SV AF box gets the file's value, once
    expect_identical(h$restored()$SV_SVlog_gnomAD_AF, "0.001")
    expect_false("SV_gnomADv4_AF" %in% names(h$restored()))
    # the load box does not call the renamed key unset
    expect_false(grepl("SV_SVlog_gnomAD_AF", h$provenance()$note, fixed = TRUE))
  })
})

test_that("a GUI-saved session with the renamed key: the load applies the file's own filter", {
  complete <- modifyList(bundled_presets(preset_load_vep())$Reset_all, session_with_preset)
  names(complete)[names(complete) == "SV_SVlog_gnomAD_AF"] <- "SV_gnomADv4_AF"
  complete$SV_gnomADv4_AF <- "0.001"
  with_preset_module(complete, function(session, h) {
    h$load()
    last <- shiny::isolate(h$store$last_applied)
    file_filter <- puzzleapp:::session_filter_fingerprint(file.path(h$session_dir("s1"), "filters.tsv"),
                                                         shiny::isolate(shiny::reactiveValuesToList(h$store)))
    expect_identical(last$filter$resolved_hash, file_filter$resolved_hash)
    expect_identical(h$provenance(), list(applied_hash = last$filter$resolved_hash, note = ""))
    expect_identical(texts_of(h$messages(), "warning"),
                     "Session 's1': Filter key 'SV_gnomADv4_AF' is deprecated; rename it to 'SV_SVlog_gnomAD_AF'.")
  })
})

test_that("a session whose filter cannot be read shows the error once, from the load's Apply", {
  with_preset_module(list(Inheritance = "Dominant/De Novo", SNV_N_Cohort_max = "abc"), function(session, h) {
    h$messages()
    h$load()
    expect_identical(texts_of(h$messages(), "error"),
                     "Filter key 'SNV_N_Cohort_max' must be a whole number >= 0 (got 'abc').")
    expect_length(h$filtered(), 0)
  })
})

test_that("picking a saved filter shows its key problems once each, and a renamed key fills its box", {
  with_preset_module(session_with_preset, saved_presets = list(key_problems = key_problems), function(session, h) {
    h$messages()
    session$setInputs(pre_saved_filters = "key_problems")
    expect_identical(texts_of(h$messages(), "warning"), key_problem_texts("Filter 'key_problems'"))
    expect_identical(h$restored()$SV_SVlog_gnomAD_AF, "0.001")
    expect_false("SV_gnomADv4_AF" %in% names(h$restored()))
  })
})

test_that("picking a saved filter that cannot be read says so, as nothing else will", {
  with_preset_module(session_with_preset, saved_presets = list(bad_count = list(SNV_N_Cohort_max = "abc")),
                     function(session, h) {
    h$messages()
    session$setInputs(pre_saved_filters = "bad_count")
    expect_identical(texts_of(h$messages(), "error"),
                     "Filter 'bad_count': Filter key 'SNV_N_Cohort_max' must be a whole number >= 0 (got 'abc').")
  })
})

test_that("clean files show no key pop-ups: a GUI-saved session and the bundled pre-saved filters", {
  presets <- bundled_presets(preset_load_vep())
  with_preset_module(modifyList(presets$Reset_all, session_with_preset), function(session, h) {
    h$load()
    for (name in names(presets)) {
      session$setInputs(pre_saved_filters = "")
      session$setInputs(pre_saved_filters = name)
    }
    m <- h$messages()
    expect_length(texts_of(m, "error"), 0)
    expect_false(any(grepl("Filter key", texts_of(m, "warning"), fixed = TRUE)))
  })
})

test_that("Apply on the Filter tab, whose table comes from the inputs, gives no key warnings", {
  with_preset_module(session_with_preset, function(session, h) {
    h$messages()
    expect_no_warning(session$setInputs(inher = "Dominant/De Novo", save_panelapp_hpo = FALSE, btn_apply_filters = 1),
                      message = "Filter key")
    expect_length(h$filtered(), 1)
    expect_false(any(grepl("Filter key", vapply(h$messages(), `[[`, "", "text"), fixed = TRUE)))
  })
})
