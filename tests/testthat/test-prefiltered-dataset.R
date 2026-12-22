library(testthat)
library(data.table)

# =============================================================================
# Prefiltered datasets: a run_pipeline() output folder (filtered_snv.tsv,
# filtered_sv.tsv) loaded in place of the config's TSVs. Load Data reads them
# with the same reader as a run_preprocess() TSV, so reading one back must give
# its rows exactly as they are in the full table, types included, and the same
# filter on it must keep the same rows.
#
# Fixtures: the 3-record public HG002 trio VCFs (see test-preprocess-sample-order.R),
# as TSVs written the way run_preprocess() writes them.
# =============================================================================

quiet <- function(expr) { invisible(capture.output(res <- suppressMessages(expr))); res }

# A trio case in a temp dir: the fixture VCFs as TSVs, a one-gene PanelApp
# and HPO table, and a writer for a config YAML pointing at any two TSVs
local_case <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  ped <- data.table(sample_id = c("PRB", "DAD", "MUM"), kinship = c("proband", "father", "mother"), code = 1:3)
  snv <- quiet(process_snv_data(test_path("fixtures", "trio_snv.vcf.gz"), ped))
  sv  <- quiet(process_sv_data(test_path("fixtures", "trio_sv.vcf.gz"), ped))
  fwrite(snv, file.path(dir, "snv.tsv"), sep = "\t", quote = FALSE, na = "NA")
  fwrite(sv,  file.path(dir, "sv.tsv"),  sep = "\t", quote = FALSE, na = "NA")
  fwrite(data.table(Entity_Name = "DDX11L2", Sources = "Expert Review Green", Level4 = "Test panel",
                    Model_Of_Inheritance = "MONOALLELIC", GEL_Status = 3L),
         file.path(dir, "panels.tsv"), sep = "\t")
  fwrite(data.table(hpo_id = "HP:0001250", hpo_name = "Seizure", ncbi_gene_id = 1L,
                    gene_symbol = "DDX11L2", disease_id = "OMIM:1"),
         file.path(dir, "hpo.tsv"), sep = "\t")
  write_yaml <- function(name, snvs_tsv, svs_tsv) {
    path <- file.path(dir, name)
    yaml::write_yaml(list(
      samples = list(
        list(sample_id = "PRB", kinship = "proband", status = "affected",   sex = "male",   code = 1L),
        list(sample_id = "DAD", kinship = "father",  status = "unaffected", sex = "male",   code = 2L),
        list(sample_id = "MUM", kinship = "mother",  status = "unaffected", sex = "female", code = 3L)),
      paths = list(snvs_tsv = snvs_tsv, svs_tsv = svs_tsv),
      dependencies = list(
        panel_app = file.path(dir, "panels.tsv"), phenotype_data = file.path(dir, "hpo.tsv"),
        vep_consequences = system.file("extdata", "db", "vep_consequences", "October_2025",
                                       "vep_annotations.tsv", package = "puzzleapp"))), path)
    path
  }
  list(dir = dir, snvs_tsv = file.path(dir, "snv.tsv"), svs_tsv = file.path(dir, "sv.tsv"), write_yaml = write_yaml)
}

preset <- function(name) system.file("extdata", "pre_saved_filters", paste0(name, ".tsv"), package = "puzzleapp")
read_tsv <- function(path, snv) quiet(puzzlecore_read_variant_tsv(path, nthreads = 1L, snv = snv))
pipeline <- function(yaml, out) quiet(run_pipeline(yaml, preset("Reset_all"), output_dir = out, nthreads = 1L, verbose = FALSE))

test_that("a run_pipeline output reads back as the same rows of the full table, types included", {
  case <- local_case()
  set1 <- file.path(case$dir, "prefiltered", "set1")
  pipeline(case$write_yaml("case.yaml", case$snvs_tsv, case$svs_tsv), set1)
  # the scan finds run_pipeline's folder, with both files
  found <- scan_prefiltered_datasets(file.path(case$dir, "prefiltered"))
  expect_identical(found$name, "set1")
  expect_identical(c(found$snvs_tsv, found$svs_tsv),
                   file.path(set1, c("filtered_snv.tsv", "filtered_sv.tsv")))

  for (snv in c(TRUE, FALSE)) {
    full <- read_tsv(if (snv) case$snvs_tsv else case$svs_tsv, snv)
    back <- read_tsv(file.path(set1, if (snv) "filtered_snv.tsv" else "filtered_sv.tsv"), snv)
    expect_gt(nrow(back), 0)
    # factor levels follow the values present, so compare factors as text
    as_text <- function(dt) dt[, lapply(.SD, function(x) if (is.factor(x)) as.character(x) else x)]
    expect_identical(as_text(back), as_text(full[match(back$ID, full$ID)]), label = if (snv) "SNV" else "SV")
    expect_identical(lapply(back, class), lapply(full, class), label = if (snv) "SNV classes" else "SV classes")
  }
})

test_that("the same filter on a prefiltered dataset writes the same output", {
  case <- local_case()
  set1 <- file.path(case$dir, "prefiltered", "set1")
  set2 <- file.path(case$dir, "refiltered")
  pipeline(case$write_yaml("case.yaml", case$snvs_tsv, case$svs_tsv), set1)
  pipeline(case$write_yaml("prefiltered.yaml", file.path(set1, "filtered_snv.tsv"), file.path(set1, "filtered_sv.tsv")), set2)

  for (f in c("filtered_snv.tsv", "filtered_sv.tsv")) {
    expect_identical(readLines(file.path(set2, f)), readLines(file.path(set1, f)), label = f)
  }
})

# =============================================================================
# scan_prefiltered_datasets(): the folders the Home tab's dropdown lists
# =============================================================================

# A dataset folder under root holding the given files (name = content), all
# dated `time`
make_set <- function(root, name, files, time) {
  dir <- if (is.null(name)) root else file.path(root, name)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (f in names(files)) {
    writeLines(files[[f]], file.path(dir, f), sep = "")
    Sys.setFileTime(file.path(dir, f), time)
  }
  dir
}
table_text <- "ID\tPOS\na\t1\n"
at <- function(day) as.POSIXct(sprintf("2026-12-%02d 10:00:00", day))

test_that("a scan lists each folder holding a run_pipeline output file, newest first", {
  root <- withr::local_tempdir()
  make_set(root, "both_old", list(filtered_snv.tsv = table_text, filtered_sv.tsv = table_text), at(1))
  make_set(root, "snv_newest", list(filtered_snv.tsv = table_text), at(9))
  make_set(root, "sv_middle", list(filtered_sv.tsv = table_text), at(5))
  make_set(root, "other_files", list(snv.tsv = table_text, filtered_snv.tsv.gz = table_text), at(10))
  dir.create(file.path(root, "empty"))
  writeLines(table_text, file.path(root, "loose_file.tsv"))

  res <- scan_prefiltered_datasets(root)
  expect_identical(res$name, c("snv_newest", "sv_middle", "both_old"))
  expect_identical(res$dir, file.path(root, res$name))
  expect_identical(res$snvs_tsv, c(file.path(root, "snv_newest", "filtered_snv.tsv"), NA,
                                   file.path(root, "both_old", "filtered_snv.tsv")))
  expect_identical(res$svs_tsv, c(NA, file.path(root, "sv_middle", "filtered_sv.tsv"),
                                  file.path(root, "both_old", "filtered_sv.tsv")))
  expect_equal(res$snv_bytes, c(nchar(table_text), NA, nchar(table_text)))
  expect_equal(as.numeric(res$modified), as.numeric(c(at(9), at(5), at(1))))
  expect_match(res$label[2], "^sv_middle \u00b7 no SNV \u00b7 SV under 1 MB \u00b7 2026-12-05 10:00$")
})

test_that("a dataset's time is its newer file's, and equal times order by name", {
  root <- withr::local_tempdir()
  make_set(root, "b", list(filtered_snv.tsv = table_text), at(3))
  make_set(root, "a", list(filtered_snv.tsv = table_text), at(3))
  dir_c <- make_set(root, "c", list(filtered_snv.tsv = table_text, filtered_sv.tsv = table_text), at(1))
  Sys.setFileTime(file.path(dir_c, "filtered_sv.tsv"), at(7))
  res <- scan_prefiltered_datasets(root)
  expect_identical(res$name, c("c", "a", "b"))
  expect_equal(as.numeric(res$modified[1]), as.numeric(at(7)))
})

test_that("a file of 1 byte or less counts as absent (run_pipeline writes a newline for no table)", {
  root <- withr::local_tempdir()
  make_set(root, "sv_newline", list(filtered_snv.tsv = table_text, filtered_sv.tsv = "\n"), at(2))
  make_set(root, "nothing_real", list(filtered_snv.tsv = "", filtered_sv.tsv = "\n"), at(3))
  res <- scan_prefiltered_datasets(root)
  expect_identical(res$name, "sv_newline")
  expect_true(is.na(res$svs_tsv))
  expect_match(res$label, "no SV")
})

test_that("the folder itself is listed when it holds the files", {
  root <- withr::local_tempdir()
  make_set(root, NULL, list(filtered_snv.tsv = table_text), at(4))
  make_set(root, "sub", list(filtered_sv.tsv = table_text), at(2))
  res <- scan_prefiltered_datasets(root)
  expect_identical(res$dir, c(root, file.path(root, "sub")))
  expect_identical(res$name[1], basename(root))
})

test_that("a trailing slash or surrounding spaces in the folder are ignored", {
  root <- withr::local_tempdir()
  make_set(root, "a", list(filtered_snv.tsv = table_text), at(1))
  expect_identical(scan_prefiltered_datasets(paste0(" ", root, "/ "))$dir, file.path(root, "a"))
})

test_that("a missing folder stops; an empty one gives no rows", {
  root <- withr::local_tempdir()
  expect_error(scan_prefiltered_datasets(file.path(root, "nope")), "Folder not found: .*nope")
  expect_error(scan_prefiltered_datasets("  "), "No folder given")
  expect_error(scan_prefiltered_datasets(NULL), "No folder given")
  expect_error(scan_prefiltered_datasets(NA_character_), "No folder given")
  res <- scan_prefiltered_datasets(root)
  expect_identical(nrow(res), 0L)
  expect_identical(names(res), c("name", "dir", "snvs_tsv", "svs_tsv", "snv_bytes", "sv_bytes", "modified", "label"))
})

test_that("the label gives each file's size or its absence, and the time", {
  expect_identical(
    prefiltered_dataset_label(c("x", "y"), c(2.1e8, NA), c(NA, 1.8e9), as.POSIXct(c("2026-12-10 14:32", "2026-01-02 03:04"))),
    c("x \u00b7 SNV 210 MB \u00b7 no SV \u00b7 2026-12-10 14:32", "y \u00b7 no SNV \u00b7 SV 1.8 GB \u00b7 2026-01-02 03:04"))
})

# =============================================================================
# The dropdown: its choices, and what picking one puts in the TSV fields
# =============================================================================

# Two scanned datasets: "both" with both files, "snv_only" without filtered_sv.tsv
picks_datasets <- function() {
  data.table(name = c("both", "snv_only"), dir = c("/p/both", "/p/snv_only"),
             snvs_tsv = c("/p/both/filtered_snv.tsv", "/p/snv_only/filtered_snv.tsv"),
             svs_tsv = c("/p/both/filtered_sv.tsv", NA),
             label = c("both \u00b7 SNV 1 MB", "snv_only \u00b7 SNV 2 MB"))
}
config_fields <- function() list(snvs_tsv = "/cfg/snv.tsv", svs_tsv = "/cfg/sv.tsv")

test_that("the choices are a blank, the config entry, then each dataset's label with its folder as value", {
  ch <- prefiltered_dataset_choices(picks_datasets())
  expect_identical(unname(ch), c("", PREFILTERED_CONFIG_CHOICE, "/p/both", "/p/snv_only"))
  expect_identical(names(ch), c("", "(TSVs from the config file)", "both \u00b7 SNV 1 MB", "snv_only \u00b7 SNV 2 MB"))
  expect_identical(unname(prefiltered_dataset_choices(picks_datasets()[0])), c("", PREFILTERED_CONFIG_CHOICE))
})

test_that("picking a dataset fills both fields and keeps the paths it replaced", {
  p <- prefiltered_pick("/p/both", picks_datasets(), config_fields())
  expect_identical(p$fields, list(snvs_tsv = "/p/both/filtered_snv.tsv", svs_tsv = "/p/both/filtered_sv.tsv"))
  expect_identical(p$base, config_fields())
  expect_identical(p$note, "")
})

test_that("a dataset without one file puts that field back to its path from before, and says so", {
  d <- picks_datasets()
  p1 <- prefiltered_pick("/p/both", d, config_fields())
  # from another dataset's SV path, not left mixed with it
  p2 <- prefiltered_pick("/p/snv_only", d, p1$fields, p1$base, p1$filled)
  expect_identical(p2$fields, list(snvs_tsv = "/p/snv_only/filtered_snv.tsv", svs_tsv = "/cfg/sv.tsv"))
  expect_identical(p2$note, "'snv_only' has no filtered_sv.tsv, so SVs TSV is back to /cfg/sv.tsv.")
  # no path from before: the field is emptied
  p3 <- prefiltered_pick("/p/snv_only", d, list(snvs_tsv = "", svs_tsv = ""))
  expect_identical(p3$fields$svs_tsv, "")
  expect_identical(p3$note, "'snv_only' has no filtered_sv.tsv, so SVs TSV is empty.")
})

test_that("the config entry puts back the paths from before any pick", {
  d <- picks_datasets()
  p1 <- prefiltered_pick("/p/both", d, config_fields())
  p2 <- prefiltered_pick("/p/snv_only", d, p1$fields, p1$base, p1$filled)
  back <- prefiltered_pick(PREFILTERED_CONFIG_CHOICE, d, p2$fields, p2$base, p2$filled)
  expect_identical(back$fields, config_fields())
  expect_identical(back$note, "")
})

test_that("a path typed or loaded from a YAML after a pick becomes the new path from before", {
  d <- picks_datasets()
  p1 <- prefiltered_pick("/p/both", d, config_fields())
  # Load yml (or typing) replaced the SNV field; the SV field still holds the pick's path
  now <- list(snvs_tsv = "/other/snv.tsv", svs_tsv = p1$fields$svs_tsv)
  back <- prefiltered_pick(PREFILTERED_CONFIG_CHOICE, d, now, p1$base, p1$filled)
  expect_identical(back$fields, list(snvs_tsv = "/other/snv.tsv", svs_tsv = "/cfg/sv.tsv"))
})

test_that("a choice that is not a scanned dataset stops", {
  expect_error(prefiltered_pick("/p/gone", picks_datasets(), config_fields()), "Not a scanned prefiltered dataset: /p/gone")
})

# =============================================================================
# The Home tab (home_server): Scan fills the dropdown, a pick fills the fields
# =============================================================================

# Runs `steps(session, h)` against the Home module. The mock session drops what
# update*Input() send the browser, so they are recorded instead: h$sent(id)
# returns the last value sent to input id (value for a text field, list(choices,
# selected, placeholder) for the dropdown) and h$browser() sets the TSV fields
# to the values sent, as the browser would. h$notes() returns the
# notifications ("type: text") and h$toggles() the shinyjs enable/disable
# calls ("on:id" / "off:id") since their last call; h$modal() the HTML of the
# last dialog shown.
with_home_module <- function(steps) {
  sent <- list()
  notes <- character()
  toggles <- character()
  modal <- NULL
  local_mocked_bindings(
    enable = function(id, ...) toggles <<- c(toggles, paste0("on:", id)),
    disable = function(id, ...) toggles <<- c(toggles, paste0("off:", id)),
    .package = "shinyjs"
  )
  local_mocked_bindings(
    updateTextInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
      sent[[inputId]] <<- value
    },
    updateSelectizeInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL,
                                    options = list(), server = FALSE) {
      sent[[inputId]] <<- list(choices = choices, selected = selected, placeholder = options$placeholder)
    },
    showModal = function(ui, session = NULL) modal <<- as.character(ui),
    .package = "shiny"
  )
  local_mocked_bindings(
    notify = function(ui, ..., type = "default") notes <<- c(notes, paste0(type, ": ", ui)),
    .package = "puzzleapp"
  )
  rx <- list(data_version = shiny::reactiveVal(0L), panelapp_version = shiny::reactiveVal(0L),
             applied_version = shiny::reactiveVal(0L))
  quiet(withCallingHandlers(
    shiny::testServer(puzzleapp::home_server, args = list(shared_store = shiny::reactiveValues(), shared_rx = rx), {
      h <- list(
        sent = function(id) sent[[id]],
        browser = function() session$setInputs(snvs_tsv = sent$snvs_tsv, svs_tsv = sent$svs_tsv),
        notes = function() { out <- notes; notes <<- character(); out },
        toggles = function() { out <- toggles; toggles <<- character(); out },
        modal = function() modal
      )
      session$flushReact()
      steps(session, h)
    }),
    warning = function(w) {
      if (grepl("session$request", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    }
  ))
}

# Under root: "both" (older) with both files, "snv_only" (newer) without filtered_sv.tsv
home_datasets <- function(root) {
  make_set(root, "both", list(filtered_snv.tsv = table_text, filtered_sv.tsv = table_text), at(1))
  make_set(root, "snv_only", list(filtered_snv.tsv = table_text), at(2))
  root
}

test_that("Scan lists the folder's datasets; a pick fills both fields; the config entry puts them back", {
  root <- home_datasets(withr::local_tempdir())
  with_home_module(function(session, h) {
    session$setInputs(snvs_tsv = "/cfg/snv.tsv", svs_tsv = "/cfg/sv.tsv", prefiltered_dir = root)
    session$setInputs(scan_prefiltered = 1)
    dd <- h$sent("prefiltered_dataset")
    expect_identical(dd$choices, prefiltered_dataset_choices(scan_prefiltered_datasets(root)))
    expect_identical(dd$selected, "")
    expect_identical(dd$placeholder, "Pick one to fill the TSV fields below")

    session$setInputs(prefiltered_dataset = file.path(root, "both"))
    expect_identical(h$sent("snvs_tsv"), file.path(root, "both", "filtered_snv.tsv"))
    expect_identical(h$sent("svs_tsv"), file.path(root, "both", "filtered_sv.tsv"))
    h$browser()
    session$setInputs(prefiltered_dataset = PREFILTERED_CONFIG_CHOICE)
    expect_identical(c(h$sent("snvs_tsv"), h$sent("svs_tsv")), c("/cfg/snv.tsv", "/cfg/sv.tsv"))
    expect_identical(h$notes(), character())
  })
})

test_that("a dataset without filtered_sv.tsv puts the SVs field back to the config's path and says so", {
  root <- home_datasets(withr::local_tempdir())
  with_home_module(function(session, h) {
    session$setInputs(snvs_tsv = "/cfg/snv.tsv", svs_tsv = "/cfg/sv.tsv", prefiltered_dir = root)
    session$setInputs(scan_prefiltered = 1)
    session$setInputs(prefiltered_dataset = file.path(root, "both"))
    h$browser()
    session$setInputs(prefiltered_dataset = file.path(root, "snv_only"))
    expect_identical(h$sent("snvs_tsv"), file.path(root, "snv_only", "filtered_snv.tsv"))
    expect_identical(h$sent("svs_tsv"), "/cfg/sv.tsv")
    expect_identical(h$notes(), "warning: 'snv_only' has no filtered_sv.tsv, so SVs TSV is back to /cfg/sv.tsv.")
  })
})

test_that("Scan says when the folder is missing or holds no dataset", {
  root <- withr::local_tempdir()
  with_home_module(function(session, h) {
    session$setInputs(prefiltered_dir = file.path(root, "nope"))
    session$setInputs(scan_prefiltered = 1)
    notes <- h$notes()  # once: expect_match() evaluates its object twice
    expect_match(notes, "^error: Folder not found: .*nope$")
    expect_null(h$sent("prefiltered_dataset"))

    session$setInputs(prefiltered_dir = root)
    session$setInputs(scan_prefiltered = 2)
    expect_identical(h$notes(), sprintf("warning: No prefiltered datasets in %s: no folder there holds filtered_snv.tsv or filtered_sv.tsv.", root))
    expect_identical(h$sent("prefiltered_dataset")$choices, prefiltered_dataset_choices(scan_prefiltered_datasets(root)))
    expect_identical(h$sent("prefiltered_dataset")$placeholder, "None found")
  })
})

test_that("Scan and the dropdown are off while Load Data runs, and back on when it stops early", {
  with_home_module(function(session, h) {
    h$toggles()
    session$setInputs(snvs_tsv = "", svs_tsv = "", load_data = 1)
    expect_identical(h$toggles(), c(paste0("off:", c("load_data", "scan_prefiltered", "prefiltered_dataset")),
                                    paste0("on:", c("load_data", "scan_prefiltered", "prefiltered_dataset"))))
    expect_identical(h$notes(), "error: No data files specified to load.")
  })
})

# =============================================================================
# The config: paths$prefiltered_dir, read by Load yml and written by Save to yml
# =============================================================================

# A singleton config YAML in dir, with paths$prefiltered_dir when given
write_home_yaml <- function(dir, prefiltered_dir = NULL) {
  path <- file.path(dir, "case.yaml")
  yaml::write_yaml(list(
    samples = list(list(sample_id = "P1", kinship = "proband", status = "affected", sex = "male", code = 1L)),
    paths = c(list(snvs_tsv = "/cfg/snv.tsv", svs_tsv = "/cfg/sv.tsv"),
              if (!is.null(prefiltered_dir)) list(prefiltered_dir = prefiltered_dir))), path)
  path
}
load_yml <- function(session, path) {
  session$setInputs(load_local_db = FALSE, yml_path = path)
  session$setInputs(load_yml = (session$input$load_yml %||% 0) + 1)
}

test_that("Load yml fills the folder box from paths$prefiltered_dir and scans it", {
  root <- home_datasets(withr::local_tempdir())
  yml <- write_home_yaml(withr::local_tempdir(), prefiltered_dir = root)
  with_home_module(function(session, h) {
    load_yml(session, yml)
    expect_identical(h$sent("prefiltered_dir"), root)
    expect_identical(h$sent("prefiltered_dataset")$choices, prefiltered_dataset_choices(scan_prefiltered_datasets(root)))
    expect_identical(h$notes(), character())
  })
})

test_that("Load yml without paths$prefiltered_dir leaves the folder box and dropdown alone", {
  yml <- write_home_yaml(withr::local_tempdir())
  with_home_module(function(session, h) {
    load_yml(session, yml)
    expect_identical(h$sent("snvs_tsv"), "/cfg/snv.tsv")
    expect_null(h$sent("prefiltered_dir"))
    expect_null(h$sent("prefiltered_dataset"))
  })
})

test_that("Load yml with a missing paths$prefiltered_dir fills the box and says the folder is not found", {
  missing <- file.path(withr::local_tempdir(), "gone")
  yml <- write_home_yaml(withr::local_tempdir(), prefiltered_dir = missing)
  with_home_module(function(session, h) {
    load_yml(session, yml)
    expect_identical(h$sent("prefiltered_dir"), missing)
    expect_identical(h$notes(), paste("error: Folder not found:", missing))
  })
})

# Save to yml as the dialog does it: Save to yml (the dialog), then its Save
# button with path. The pedigree is a singleton; tsvs: the TSV fields (NULL:
# leave them as they are)
save_yml <- function(session, path, folder, tsvs = list(snvs_tsv = "/cfg/snv.tsv", svs_tsv = "/cfg/sv.tsv")) {
  session$setInputs(num_individuals = 1, sample_id_1 = "P1", kinship_1 = "proband", status_1 = "affected",
                    sex_1 = "male", code_1 = 1, bam_1 = "", coverage_1 = "", snvs_vcf = "", svs_vcf = "",
                    panel_app = "", phenotype_data = "", prefiltered_dir = folder)
  if (!is.null(tsvs)) session$setInputs(snvs_tsv = tsvs$snvs_tsv, svs_tsv = tsvs$svs_tsv)
  session$setInputs(save_yml = (session$input$save_yml %||% 0) + 1)
  session$setInputs(yml_save_path = path)
  session$setInputs(confirm_save_yml = (session$input$confirm_save_yml %||% 0) + 1)
}

test_that("Save to yml writes paths$prefiltered_dir when set, leaves it out when blank, and Load yml reads it back", {
  root <- home_datasets(withr::local_tempdir())
  out <- withr::local_tempdir()
  with_home_module(function(session, h) {
    save_yml(session, file.path(out, "with.yaml"), paste0(" ", root, " "))
    save_yml(session, file.path(out, "without.yaml"), "  ")
    expect_identical(yaml::read_yaml(file.path(out, "with.yaml"))$paths$prefiltered_dir, root)
    expect_false("prefiltered_dir" %in% names(yaml::read_yaml(file.path(out, "without.yaml"))$paths))
    h$notes()
    load_yml(session, file.path(out, "with.yaml"))
    expect_identical(h$sent("prefiltered_dir"), root)
    expect_identical(h$sent("prefiltered_dataset")$choices, prefiltered_dataset_choices(scan_prefiltered_datasets(root)))
  })
})

test_that("with a dataset picked, Save to yml writes the full-data TSVs and its dialog says so", {
  root <- home_datasets(withr::local_tempdir())
  out <- withr::local_tempdir()
  with_home_module(function(session, h) {
    save_yml(session, file.path(out, "plain.yaml"), root)
    expect_false(grepl("prefiltered dataset is picked", h$modal(), fixed = TRUE))

    session$setInputs(scan_prefiltered = 1)
    session$setInputs(prefiltered_dataset = file.path(root, "both"))
    h$browser()
    save_yml(session, file.path(out, "picked.yaml"), root, tsvs = NULL)
    expect_true(grepl(paste("A prefiltered dataset is picked: the YAML gets the full-data paths from before it was picked",
                            "(SNVs &amp; Indels TSV: /cfg/snv.tsv; SVs TSV: /cfg/sv.tsv). Its folder is saved as prefiltered_dir"),
                      h$modal(), fixed = TRUE))
    saved <- yaml::read_yaml(file.path(out, "picked.yaml"))$paths
    expect_identical(c(saved$snvs_tsv, saved$svs_tsv, saved$prefiltered_dir), c("/cfg/snv.tsv", "/cfg/sv.tsv", root))
  })
})

test_that("the full-data paths: a field a pick filled gives its path from before, any other its own", {
  fields <- list(snvs_tsv = "/p/a/filtered_snv.tsv", svs_tsv = "/typed/sv.tsv")
  filled <- c("/p/a/filtered_snv.tsv", "/p/a/filtered_sv.tsv")
  base <- list(snvs_tsv = "/cfg/snv.tsv", svs_tsv = "/cfg/sv.tsv")
  expect_identical(prefiltered_full_paths(fields, base, filled), list(snvs_tsv = "/cfg/snv.tsv", svs_tsv = "/typed/sv.tsv"))
  expect_identical(prefiltered_full_paths(fields), fields)
  expect_identical(prefiltered_full_paths(fields, NULL, filled)$snvs_tsv, "")
})

test_that("the save note names only the fields swapped for full-data paths, and the folder when set", {
  filled <- c("/p/a/filtered_snv.tsv")
  base <- list(snvs_tsv = "", svs_tsv = "/cfg/sv.tsv")
  fields <- list(snvs_tsv = "/p/a/filtered_snv.tsv", svs_tsv = "/cfg/sv.tsv")
  expect_identical(prefiltered_save_note(fields, base, filled),
                   "A prefiltered dataset is picked: the YAML gets the full-data paths from before it was picked (SNVs & Indels TSV: (empty)).")
  expect_match(prefiltered_save_note(fields, base, filled, folder = "/p"), "Its folder is saved as prefiltered_dir, to pick it again after Load yml\\.$")
  expect_identical(prefiltered_save_note(list(snvs_tsv = "/x", svs_tsv = "/y"), base, filled, folder = "/p"), "")
})
