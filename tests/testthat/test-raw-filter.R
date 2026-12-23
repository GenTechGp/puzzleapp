library(testthat)

# =============================================================================
# The Raw Filter tab (R/rawFilterServer.R) applies a filters.tsv, as edited in
# its table, through the same code as the Filter tab's Apply
# (apply_filter_table(), R/filter_apply.R): the same messages and typed gene
# checks, provenance recorded as source "raw_filter_tab".
# =============================================================================

skip_if_not_installed("shiny")

# Runs `steps(session, h)` against the Raw Filter module, with params written as
# the file it loads (h$load()). puzzlecore_variant_filter() records the filters
# and allele table each Apply filters with (and keeps every row); notify()
# records each message's text and type. h$filtered() and h$messages() return
# what was recorded since their last call. original_data: the store's, NULL for
# none loaded.
with_raw_filter_module <- function(params, steps, original_data = NULL) {
  path <- withr::local_tempfile(fileext = ".tsv")
  write_filter_file(params, path)
  filtered <- list()
  messages <- list()
  local_mocked_bindings(
    puzzlecore_variant_filter = function(snv_data, sv_data, snv_filters, sv_filters, allele_tab, ...) {
      filtered[[length(filtered) + 1]] <<- list(snv_filters = snv_filters, sv_filters = sv_filters, allele_tab = allele_tab)
      list(snv = snv_data, sv = sv_data)
    },
    notify = function(ui, ..., type = "default") {
      messages[[length(messages) + 1]] <<- list(text = as.character(ui), type = type)
    },
    .package = "puzzleapp"
  )
  store <- preset_load_store(withr::local_tempdir(), preset_load_vep())
  if (!is.null(original_data)) store$original_data <- original_data
  withCallingHandlers(
    shiny::testServer(puzzleapp::rawFilterServer,
                      args = list(shared_store = store, shared_rx = preset_load_rx()), {
      h <- list(
        load = function() session$setInputs(load_from_file = path, btn_load_raw_filters = 1),
        apply = function() session$setInputs(btn_apply_raw_filters = (input$btn_apply_raw_filters %||% 0) + 1),
        filtered = function() { out <- filtered; filtered <<- list(); out },
        messages = function() { out <- messages; messages <<- list(); out },
        store = store
      )
      steps(session, h)
    }),
    warning = function(w) {
      if (grepl("session$request", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    }
  )
}

texts <- function(messages, type) {
  vapply(Filter(function(m) identical(m$type, type), messages), `[[`, "", "text")
}

test_that("Apply on the Raw Filter tab shows the Filter tab's messages and records its own source", {
  with_raw_filter_module(list(Inheritance = "Dominant/De Novo", Custom_Genes = "SCN1A;NOTAGENE"), function(session, h) {
    h$load()
    h$apply()
    f <- h$filtered()
    expect_length(f, 1)
    expect_identical(f[[1]]$snv_filters$custom_genes, c("SCN1A", "NOTAGENE"))
    # the allele table is the one the file's inheritance gives the trio
    expect_setequal(f[[1]]$allele_tab$sample_id, c("P1", "M1", "F1"))
    m <- h$messages()
    expect_true(all(c("Filtered SNV: 1 / 1", "SV: 1 / 1") %in% texts(m, "message")))
    expect_true("Custom genes not recognised (typo or outdated name?): NOTAGENE" %in% texts(m, "warning"))
    expect_identical(shiny::isolate(h$store$last_applied$source), "raw_filter_tab")
  })
})

test_that("Apply on the Raw Filter tab filters with the table as edited", {
  with_raw_filter_module(list(Inheritance = "Dominant/De Novo", SNV_REVEL = "0.5"), function(session, h) {
    h$load()
    # DT reports the edited cell with a 0-based column: 1 is Value
    session$setInputs(filter_table_cell_edit = list(row = 2, col = 1, value = "0.7"))
    h$apply()
    f <- h$filtered()
    expect_length(f, 1)
    expect_identical(f[[1]]$snv_filters$revel_value, 0.7)
  })
})

test_that("Apply on the Raw Filter tab with no data loaded says so and filters nothing", {
  with_raw_filter_module(list(Inheritance = "Dominant/De Novo"), function(session, h) {
    h$load()
    h$apply()
    expect_length(h$filtered(), 0)
    expect_identical(texts(h$messages(), "error"), "No data available to filter. Please load datasets in the Home tab.")
  }, original_data = list(SNV = NULL, SV = NULL))
})

# The table's own keys are checked as it is parsed for Apply: unknown, renamed
# and retired keys are each shown once as a warning that stays, and Apply still
# filters, as run_pipeline() does.
test_that("Apply on the Raw Filter tab shows the table's key problems and still filters", {
  params <- list(Inheritance = "Dominant/De Novo", SNV_Revel = "0.5", SNV_REVEL = "0.7",
                 SV_Inheritance = "Homozygous Recessive", SV_gnomADv4_AF = "0.001")
  with_raw_filter_module(params, function(session, h) {
    h$load()
    h$apply()
    f <- h$filtered()
    expect_length(f, 1)
    expect_identical(f[[1]]$snv_filters$revel_value, 0.7)
    expect_identical(f[[1]]$sv_filters$svlog_gnomad_af, 0.001)
    expect_setequal(texts(h$messages(), "warning"), paste0("Raw Filter tab: ", c(
      "Filter key 'SV_Inheritance' has no effect and was ignored; SVs use the shared 'Inheritance' key.",
      "Filter key 'SV_gnomADv4_AF' is deprecated; rename it to 'SV_SVlog_gnomAD_AF'.",
      "Filter key(s) not recognised and ignored: 'SNV_Revel'.")))
    expect_identical(shiny::isolate(h$store$last_applied$source), "raw_filter_tab")
  })
})

test_that("a Raw Filter table that cannot be read shows the error and the key warnings found before it", {
  params <- list(Inheritance = "Dominant/De Novo", SV_Inheritance = "Homozygous Recessive", SNV_N_Cohort_max = "abc")
  with_raw_filter_module(params, function(session, h) {
    h$load()
    h$apply()
    expect_length(h$filtered(), 0)
    m <- h$messages()
    expect_identical(texts(m, "error"), "Filter key 'SNV_N_Cohort_max' must be a whole number >= 0 (got 'abc').")
    expect_identical(texts(m, "warning"),
                     "Raw Filter tab: Filter key 'SV_Inheritance' has no effect and was ignored; SVs use the shared 'Inheritance' key.")
  })
})
