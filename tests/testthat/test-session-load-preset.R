library(testthat)

# =============================================================================
# Loading a session that names a pre-saved filter (R/filterServer.R). The load
# restores the session's own values and shows the preset's name in the dropdown.
# The dropdown's change event for that name must not apply the plain preset over
# the restored values, however late it arrives; any other pick still applies.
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
    original_data = list(SNV = data.table::data.table(ID = 1L), SV = data.table::data.table(ID = 1L)),
    vep_consequences = vep,
    last_applied = NULL, loaded_session = NULL, unplaced_flags = NULL
  )
}

preset_load_rx <- function() {
  list(data_version = shiny::reactiveVal(1L), panelapp_version = shiny::reactiveVal(0L),
       applied_version = shiny::reactiveVal(0L))
}

# Runs `steps` against the filter module with update_filters_params() recording
# what it was asked to apply, named by preset ("Reset_all", ...) or "session".
with_preset_module <- function(session_filters, steps) {
  work_dir <- withr::local_tempdir()
  vep <- preset_load_vep()
  presets <- puzzleapp:::read_search_files(NULL, flag_all = TRUE, vep_consequences = vep)
  applied <- character()
  label <- function(params) {
    hit <- names(presets)[vapply(presets, identical, TRUE, params)]
    if (length(hit) > 0) hit[1] else if (identical(params, session_filters)) "session" else "other"
  }
  local_mocked_bindings(
    update_filters_params = function(search_params, session) applied <<- c(applied, label(search_params)),
    load_session_data = function(...) list(filters = session_filters, flags = list(SNV = NULL, SV = NULL)),
    notify_session_provenance = function(...) invisible(),
    notify_session_flags = function(...) invisible(),
    .package = "puzzleapp"
  )
  # the logger reads session$request, which the mock session only stubs, with a warning
  withCallingHandlers(
    shiny::testServer(puzzleapp::selectFiltersServer,
                      args = list(shared_store = preset_load_store(work_dir, vep), shared_rx = preset_load_rx()), {
      applied_since <- function() { out <- applied; applied <<- character(); out }
      load <- function() {
        session$setInputs(available_sessions = "s1")
        session$setInputs(btn_load_session = (input$btn_load_session %||% 0) + 1)
      }
      steps(session, load, applied_since)
    }),
    warning = function(w) {
      if (grepl("session$request", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    }
  )
}

session_with_preset <- list(PreSaved_Filter = "Dominant_DeNovo_Permissive",
                            Inheritance = "Dominant/De Novo", SNV_REVEL = "0.5")

test_that("the dropdown change a session load causes does not apply the preset over the session", {
  with_preset_module(session_with_preset, function(session, load, applied_since) {
    session$setInputs(pre_saved_filters = "")
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Restrictive")
    expect_identical(applied_since(), c("Reset_SNV_SV", "Dominant_DeNovo_Restrictive"))

    load()
    expect_identical(applied_since(), c("Reset_all", "session"))
    # the browser reports the name the load put in the dropdown: shown, not applied
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(applied_since(), character())

    # later picks by the user apply, the session's preset included
    session$setInputs(pre_saved_filters = "Recessive_Restrictive")
    expect_identical(applied_since(), c("Reset_SNV_SV", "Recessive_Restrictive"))
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(applied_since(), c("Reset_SNV_SV", "Dominant_DeNovo_Permissive"))
  })
})

test_that("loading a session whose preset is already shown changes nothing in the dropdown", {
  with_preset_module(session_with_preset, function(session, load, applied_since) {
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    applied_since()
    load()
    expect_identical(applied_since(), c("Reset_all", "session"))
    # no note was left: a later pick of another preset and back applies both
    session$setInputs(pre_saved_filters = "Recessive_Restrictive")
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(applied_since(), c("Reset_SNV_SV", "Recessive_Restrictive",
                                        "Reset_SNV_SV", "Dominant_DeNovo_Permissive"))
  })
})

test_that("a session without a preset clears the dropdown and nothing is applied over it", {
  no_preset <- list(Inheritance = "Dominant/De Novo", SNV_REVEL = "0.5")
  with_preset_module(no_preset, function(session, load, applied_since) {
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Restrictive")
    applied_since()
    load()
    expect_identical(applied_since(), c("Reset_all", "session"))
    session$setInputs(pre_saved_filters = "")
    expect_identical(applied_since(), character())
  })
})

test_that("a pick by the user before the load's change arrives clears the note", {
  with_preset_module(session_with_preset, function(session, load, applied_since) {
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Restrictive")
    applied_since()
    load()
    applied_since()
    # the load's change never comes; the user's own picks all apply
    session$setInputs(pre_saved_filters = "Recessive_Restrictive")
    session$setInputs(pre_saved_filters = "Dominant_DeNovo_Permissive")
    expect_identical(applied_since(), c("Reset_SNV_SV", "Recessive_Restrictive",
                                        "Reset_SNV_SV", "Dominant_DeNovo_Permissive"))
  })
})
