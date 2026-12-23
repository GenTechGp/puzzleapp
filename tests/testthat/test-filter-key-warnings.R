library(testthat)

# =============================================================================
# Filter-key warnings in the GUI. The parser warns about renamed, retired and
# unknown keys (resolve_filter_keys(), warn_unread_filter_keys()); the GUI shows
# those warnings as pop-ups (parse_filter_notify_keys()) and quiets the repeats
# of its own extra parses. A GUI load puts renamed keys under their current
# names (rename_deprecated_filter_keys()) before Reset's values are merged in,
# so the file's value wins. The Filter tab and Raw Filter tab paths are tested
# in test-session-load-preset.R and test-raw-filter.R.
# =============================================================================

kv_table <- function(...) {
  p <- list(...)
  data.table::data.table(V1 = names(p), V2 = unlist(p, use.names = FALSE))
}

test_that("the parser's key warnings carry the class filter_key_warning", {
  parse <- puzzleapp::puzzlecore_parse_filter_table
  expect_warning(parse(kv_table(SV_gnomADv4_AF = "0.01")), "deprecated", class = "filter_key_warning")
  expect_warning(parse(kv_table(SV_gnomADv4_AF = "0.01", SV_SVlog_gnomAD_AF = "0.1")), "already set",
                 class = "filter_key_warning")
  expect_warning(parse(kv_table(SV_Inheritance = "Dominant/De Novo")), "no effect", class = "filter_key_warning")
  expect_warning(parse(kv_table(SNV_Revel = "0.5")), "not recognised", class = "filter_key_warning")
})

# ---- rename_deprecated_filter_keys() --------------------------------------------

test_that("rename_deprecated_filter_keys puts an old key under its current name, in its place", {
  rename <- puzzleapp:::rename_deprecated_filter_keys
  expect_identical(rename(list(Inheritance = "", SV_gnomADv4_AF = "0.01", SNV_REVEL = "0.5")),
                   list(Inheritance = "", SV_SVlog_gnomAD_AF = "0.01", SNV_REVEL = "0.5"))
  expect_identical(rename(list(`SV_gnomADv4 AF` = "0.01")), list(SV_SVlog_gnomAD_AF = "0.01"))
  expect_no_warning(rename(list(SV_gnomADv4_AF = "0.01")))
})

test_that("rename_deprecated_filter_keys: the current key wins over an old one, as in the parser", {
  rename <- puzzleapp:::rename_deprecated_filter_keys
  expect_identical(rename(list(SV_gnomADv4_AF = "0.05", SV_SVlog_gnomAD_AF = "0.001")),
                   list(SV_SVlog_gnomAD_AF = "0.001"))
  expect_identical(rename(list(SV_SVlog_gnomAD_AF = "0.001", `SV_gnomADv4 AF` = "0.05")),
                   list(SV_SVlog_gnomAD_AF = "0.001"))
  # two old spellings: the same one wins as in the parser
  both_old <- list(`SV_gnomADv4 AF` = "0.02", SV_gnomADv4_AF = "0.05")
  parse <- function(p) suppressWarnings(puzzleapp::puzzlecore_parse_filter_table(puzzleapp:::filter_table_of(p, NULL)))
  for (p in list(both_old, list(SV_gnomADv4_AF = "0.05", SV_SVlog_gnomAD_AF = "0.001"))) {
    expect_identical(parse(rename(p))$sv_filters, parse(p)$sv_filters)
  }
})

test_that("rename_deprecated_filter_keys leaves current, unknown and retired keys alone", {
  rename <- puzzleapp:::rename_deprecated_filter_keys
  p <- list(SV_SVlog_gnomAD_AF = "0.01", SNV_gnomADv4_AF = "0.1", SV_Inheritance = "Dominant/De Novo", SNV_Revel = "1")
  expect_identical(rename(p), p)
  expect_identical(rename(list()), list())
  # the Reset filters use current keys only
  dir <- system.file("extdata", "pre_saved_filters", package = "puzzleapp")
  for (f in c("Reset_all.tsv", "Reset_SNV_SV.tsv")) {
    reset <- puzzleapp:::read_filter_file(file.path(dir, f))
    expect_identical(rename(reset), reset, info = f)
  }
})

# ---- parse_filter_notify_keys() and quiet_filter_key_warnings() ------------------

# Runs expr with notify() and log_warn() recorded; list(value, error, notes, log)
with_recorded_notes <- function(expr) {
  notes <- list()
  logged <- character(0)
  local_mocked_bindings(
    notify = function(ui, ..., type = "default", duration = 5) {
      notes[[length(notes) + 1]] <<- list(text = as.character(ui), type = type, duration = duration)
    },
    log_warn = function(msg, ...) logged <<- c(logged, msg),
    .package = "puzzleapp"
  )
  out <- tryCatch(list(value = expr, error = NULL), error = function(e) list(value = NULL, error = conditionMessage(e)))
  c(out, list(notes = notes, log = logged))
}

test_that("parse_filter_notify_keys shows each key warning once, prefixed, until closed, and returns the filter", {
  params <- list(Inheritance = "Dominant/De Novo", SNV_Revel = "0.5", SV_Inheritance = "Homozygous Recessive",
                 SV_gnomADv4_AF = "0.001")
  expected <- paste0("Session 'S': ", c(
    "Filter key 'SV_Inheritance' has no effect and was ignored; SVs use the shared 'Inheritance' key.",
    "Filter key 'SV_gnomADv4_AF' is deprecated; rename it to 'SV_SVlog_gnomAD_AF'.",
    "Filter key(s) not recognised and ignored: 'SNV_Revel'."))
  for (filter in list(params, puzzleapp:::filter_table_of(params, NULL))) {  # key = value list or filter table
    r <- expect_no_warning(with_recorded_notes(puzzleapp:::parse_filter_notify_keys(filter, "Session 'S'")))
    expect_null(r$error)
    expect_identical(r$value$sv_filters$svlog_gnomad_af, 0.001)
    expect_identical(vapply(r$notes, `[[`, "", "text"), expected)
    expect_true(all(vapply(r$notes, function(n) identical(n$type, "warning") && is.null(n$duration), TRUE)))
    expect_identical(r$log, paste("[filter keys]", expected))
  }
})

test_that("parse_filter_notify_keys: a clean filter shows nothing", {
  r <- with_recorded_notes(puzzleapp:::parse_filter_notify_keys(list(Inheritance = "", SV_SVlog_gnomAD_AF = "0.01",
                                                                     Label = "x", SNV_Consequence = "HIGH"), "Filter 'F'"))
  expect_null(r$error)
  expect_length(r$notes, 0)
})

test_that("parse_filter_notify_keys: a parse error stops, after the warnings raised before it are shown", {
  r <- with_recorded_notes(puzzleapp:::parse_filter_notify_keys(list(SV_Inheritance = "Dominant/De Novo",
                                                                     SNV_N_Cohort_max = "abc"), "Filter 'F'"))
  expect_identical(r$error, "Filter key 'SNV_N_Cohort_max' must be a whole number >= 0 (got 'abc').")
  expect_identical(vapply(r$notes, `[[`, "", "text"),
                   "Filter 'F': Filter key 'SV_Inheritance' has no effect and was ignored; SVs use the shared 'Inheritance' key.")
})

test_that("quiet_filter_key_warnings silences key warnings only", {
  quiet <- puzzleapp:::quiet_filter_key_warnings
  expect_no_warning(f <- quiet(puzzleapp::puzzlecore_parse_filter_table(kv_table(SNV_Revel = "1", SV_gnomADv4_AF = "0.01"))))
  expect_identical(f$sv_filters$svlog_gnomad_af, 0.01)
  expect_warning(quiet(warning("something else")), "something else")
})
