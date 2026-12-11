library(testthat)
library(data.table)

# =============================================================================
# BUG-13: preprocessing carries the FORMAT phase set (PS) into PS_<code> for
# SNVs and SVs, and tables preprocessed before that still load without it.
#
# Fixtures: 3 public HG002 records per table, the sample column copied as
# PRB, DAD and MUM (see test-preprocess-sample-order.R). The helpers below
# rewrite each sample's PS so a column's value shows which sample landed in it.
# =============================================================================

sv_vcf  <- test_path("fixtures", "trio_sv.vcf.gz")
snv_vcf <- test_path("fixtures", "trio_snv.vcf.gz")

# DAD listed first and coded 2: PS must follow the code, not the YAML order
ped <- data.table(sample_id = c("DAD", "PRB", "MUM"),
                  kinship   = c("father", "proband", "mother"),
                  code      = c(2L, 1L, 3L))

quiet <- function(expr) { invisible(capture.output(res <- expr)); res }

# Copy a fixture VCF; edit_record() gets each record split on tabs and returns
# it changed, edit_header() gets the header lines.
rewrite_vcf <- function(vcf, edit_record, edit_header = identity) {
  lines <- readLines(gzfile(vcf))
  is_data <- !startsWith(lines, "#")
  records <- vapply(strsplit(lines[is_data], "\t", fixed = TRUE),
                    function(f) paste(edit_record(f), collapse = "\t"), character(1))
  lines <- c(edit_header(lines[!is_data]), records)
  out <- tempfile(fileext = ".vcf.gz")
  con <- gzfile(out, "w"); writeLines(lines, con); close(con)
  out
}

# Set PS per sample, in VCF column order: PRB, DAD, MUM (columns 10-12)
with_ps <- function(vcf, ps) {
  rewrite_vcf(vcf, function(f) {
    ps_at <- match("PS", strsplit(f[9], ":", fixed = TRUE)[[1]])
    for (k in 1:3) {
      v <- strsplit(f[9 + k], ":", fixed = TRUE)[[1]]
      v[ps_at] <- ps[k]
      f[9 + k] <- paste(v, collapse = ":")
    }
    f
  })
}

# Drop PS from FORMAT, the samples and the header: an unphased VCF
without_ps <- function(vcf) {
  rewrite_vcf(vcf, function(f) {
    keep <- strsplit(f[9], ":", fixed = TRUE)[[1]] != "PS"
    for (k in 9:12) f[k] <- paste(strsplit(f[k], ":", fixed = TRUE)[[1]][keep], collapse = ":")
    f
  }, edit_header = function(h) h[!startsWith(h, "##FORMAT=<ID=PS,")])
}

test_that("SNV PS is written per sample, follows the code, and '.' is NA", {
  snv <- quiet(process_snv_data(with_ps(snv_vcf, c("111", "222", ".")), ped))
  expect_type(snv$PS_1, "integer")
  expect_true(all(snv$PS_1 == 111L))   # PRB, code 1
  expect_true(all(snv$PS_2 == 222L))   # DAD, code 2
  expect_true(all(is.na(snv$PS_3)))    # MUM, unphased
})

test_that("SV PS is written per sample, follows the code, and '.' is NA", {
  sv <- quiet(process_sv_data(with_ps(sv_vcf, c("111", "222", ".")), ped))
  expect_type(sv$PS_1, "integer")
  expect_true(all(sv$PS_1 == 111L))
  expect_true(all(sv$PS_2 == 222L))
  expect_true(all(is.na(sv$PS_3)))
})

test_that("an SV PS of 0 (Sniffles: not phased) is kept as written", {
  sv <- quiet(process_sv_data(with_ps(sv_vcf, c("0", "5", "5")), ped))
  expect_true(all(sv$PS_1 == 0L))
})

test_that("a VCF without PS gets NA PS columns and a warning naming them", {
  expect_warning(snv <- quiet(process_snv_data(without_ps(snv_vcf), ped)), "PS_1")
  expect_true(all(c("PS_1", "PS_2", "PS_3") %in% names(snv)))
  expect_true(all(is.na(snv$PS_1)))
  expect_warning(sv <- quiet(process_sv_data(without_ps(sv_vcf), ped)), "PS_1")
  expect_true(all(is.na(sv$PS_1)))
})

test_that("PS columns survive the TSV round trip into the app tables", {
  for (snv in c(TRUE, FALSE)) {
    dt <- quiet(if (snv) process_snv_data(snv_vcf, ped) else process_sv_data(sv_vcf, ped))
    tsv <- tempfile(fileext = ".tsv")
    fwrite(dt, tsv, sep = "\t")
    back <- quiet(puzzlecore_read_variant_tsv(tsv, nthreads = 1, snv = snv))
    expect_true(all(c("PS_1", "PS_2", "PS_3") %in% names(back)), info = paste("snv =", snv))
    expect_type(back$PS_1, "integer")
    expect_identical(back$PS_1, dt$PS_1[match(back$ID, dt$ID)])
  }
})

test_that("a TSV preprocessed before PS was added still loads, without PS", {
  for (snv in c(TRUE, FALSE)) {
    dt <- quiet(if (snv) process_snv_data(snv_vcf, ped) else process_sv_data(sv_vcf, ped))
    dt[, c("PS_1", "PS_2", "PS_3") := NULL]
    tsv <- tempfile(fileext = ".tsv")
    fwrite(dt, tsv, sep = "\t")
    out <- capture.output(back <- puzzlecore_read_variant_tsv(tsv, nthreads = 1, snv = snv))
    expect_false(any(startsWith(names(back), "PS_")), info = paste("snv =", snv))
    expect_true(any(grepl("Optional per-sample columns absent: PS", out)), info = paste("snv =", snv))
    expect_identical(nrow(back), nrow(dt))
  }
})
