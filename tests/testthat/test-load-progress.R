# Load Data progress box: collect_inputs() calls progress(detail, value) before
# reading each file; value is the share of the input bytes read before it.

test_that("file sizes are written in decimal units", {
  expect_identical(format_file_size(1760365370), "1.8 GB")
  expect_identical(format_file_size(23925333), "24 MB")
  expect_identical(format_file_size(5e5), "under 1 MB")
  expect_identical(input_file_bytes(""), 0)
  expect_identical(input_file_bytes(NULL), 0)
  expect_identical(input_file_bytes(tempfile()), 0)
})

load_progress_input <- function(dir) {
  # the per-sample columns both schemas require, for sample code 1
  sample_cols <- function() list(AD_1 = "5,5", DP_1 = 10L, VAF_1 = 0.5, GT_1 = "0/1", GQ_1 = 30L,
                                 PS_1 = NA_integer_, alt_allele_count_1 = 1L)
  write <- function(dt, name) {
    path <- file.path(dir, name)
    data.table::fwrite(dt, path, sep = "\t")
    path
  }
  list(
    num_individuals = 1, sample_id_1 = "S1", kinship_1 = "proband", status_1 = "affected",
    sex_1 = "male", code_1 = 1L, bam_1 = "", coverage_1 = "",
    snvs_tsv = write(data.table::as.data.table(c(list(CHROM = c("chr1", "chr2"), POS = c(100L, 200L), REF = "A", ALT = "G",
                                                      AF = c(0.01, 0.2)), sample_cols())), "snv.tsv"),
    svs_tsv = write(data.table::as.data.table(c(list(CHROM = "chr1", POS = 1000L, END = 2000L, SVTYPE = "DEL"),
                                                sample_cols())), "sv.tsv"),
    panel_app = write(data.table::data.table(Entity_Name = "SCN1A", Sources = "Expert Review Green", Level4 = "Epilepsy",
                                             Model_Of_Inheritance = "MONOALLELIC", GEL_Status = 3L), "panel_app.tsv"),
    phenotype_data = write(data.table::data.table(hpo_id = "HP:0001250", gene_symbol = "SCN1A"), "phenotype.tsv")
  )
}

test_that("each file is reported before it is read, SNV/Indel last, with the share of bytes read so far", {
  dir <- tempfile("load_progress_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  input <- load_progress_input(dir)
  calls <- list()
  invisible(capture.output(res <- collect_inputs(input, progress = function(detail, value, done) {
    calls[[length(calls) + 1L]] <<- list(detail = detail, value = value, done = done)
  })))
  expect_length(res$messages, 0)
  expect_identical(nrow(res$snvs_data), 2L)

  details <- vapply(calls, `[[`, "", "detail")
  expect_identical(details, c(
    "Reading SV table (under 1 MB)",
    "Reading PanelApp gene lists (under 1 MB)",
    "Reading HPO phenotypes (under 1 MB)",
    "Reading SNV/Indel table (under 1 MB). Slowest step: time grows with file size."
  ))
  expect_identical(vapply(calls, `[[`, "", "done"), c(
    "SV table (under 1 MB)", "PanelApp gene lists (under 1 MB)", "HPO phenotypes (under 1 MB)",
    "SNV/Indel table (under 1 MB)"
  ))
  b <- file.size(c(input$svs_tsv, input$panel_app, input$phenotype_data, input$snvs_tsv))
  expect_equal(vapply(calls, `[[`, 0, "value"), cumsum(c(0, b[1:3])) / sum(b))
})

test_that("the box lists the steps done, ticked, above the current one", {
  steps <- progress_steps()
  expect_identical(steps("Reading SV table (24 MB)", "SV table (24 MB)"), "Reading SV table (24 MB)")
  expect_identical(steps("Reading SNV/Indel table (1.8 GB). Slowest step.", "SNV/Indel table (1.8 GB)"),
                   "\u2713 SV table (24 MB)\nReading SNV/Indel table (1.8 GB). Slowest step.")
  expect_identical(steps("Preparing tables"),
                   "\u2713 SV table (24 MB)\n\u2713 SNV/Indel table (1.8 GB)\nPreparing tables")
})

test_that("a missing PanelApp file stops the load before the SNV/Indel table is read", {
  dir <- tempfile("load_progress_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  input <- load_progress_input(dir)
  input$panel_app <- file.path(dir, "missing.tsv")
  details <- character()
  invisible(capture.output(res <- collect_inputs(input, progress = function(detail, value, done) {
    details[length(details) + 1L] <<- detail
  })))
  expect_identical(res$messages, list("PanelApp TSV file not found."))
  expect_identical(details, "Reading SV table (under 1 MB)")
})

test_that("without a progress function nothing is reported and loading is unchanged", {
  dir <- tempfile("load_progress_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  invisible(capture.output(res <- collect_inputs(load_progress_input(dir))))
  expect_length(res$messages, 0)
  expect_identical(nrow(res$svs_data), 1L)
})
