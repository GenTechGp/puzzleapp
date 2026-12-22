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
