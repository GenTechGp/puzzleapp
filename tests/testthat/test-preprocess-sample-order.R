library(testthat)
library(data.table)

# =============================================================================
# BUG-08: per-sample column suffixes (GT_<n>, VAF_<n>, alt_allele_count_<n>)
# follow the mandatory YAML 'code', whatever order the samples are listed in,
# and SNV and SV agree.
#
# Fixtures: 3 public HG002 records (SV: Sniffles2, SNV: Clair3), with the
# sample column copied as PRB (1/1), DAD (0/1) and MUM (0/0), so a column's
# alt allele count shows which sample landed in it.
# =============================================================================

sv_vcf  <- test_path("fixtures", "trio_sv.vcf.gz")
snv_vcf <- test_path("fixtures", "trio_snv.vcf.gz")

who_by_code <- function(dt) {
  label <- c(`2` = "PRB", `1` = "DAD", `0` = "MUM")
  vapply(1:3, function(i) unname(label[as.character(dt[[paste0("alt_allele_count_", i)]][1])]),
         character(1))
}

# DAD listed first, proband second: the BUG-08 layout
ped_dad_first <- function(code = c(2L, 1L, 3L)) {
  data.table(sample_id = c("DAD", "PRB", "MUM"),
             kinship   = c("father", "proband", "mother"),
             code      = code)
}

quiet <- function(expr) { invisible(capture.output(res <- expr)); res }

test_that("SV columns follow code, not YAML order (relative listed before proband)", {
  sv <- quiet(process_sv_data(sv_vcf, ped_dad_first()))
  expect_equal(who_by_code(sv), c("PRB", "DAD", "MUM"))
  expect_true(all(sv$GT_1 == "1/1"))
})

test_that("SNV and SV give each sample the same suffix", {
  ped <- ped_dad_first()
  snv <- quiet(process_snv_data(snv_vcf, ped))
  sv  <- quiet(process_sv_data(sv_vcf, ped))
  expect_equal(who_by_code(snv), c("PRB", "DAD", "MUM"))
  expect_equal(who_by_code(snv), who_by_code(sv))
})

test_that("father coded 2 and mother 3 stay 2 and 3 (no kinship re-sort)", {
  ped <- data.table(sample_id = c("PRB", "DAD", "MUM"),
                    kinship   = c("proband", "father", "mother"),
                    code      = 1:3)
  expect_equal(who_by_code(quiet(process_snv_data(snv_vcf, ped))), c("PRB", "DAD", "MUM"))
  expect_equal(who_by_code(quiet(process_sv_data(sv_vcf, ped))), c("PRB", "DAD", "MUM"))
})

test_that("the caller's pedigree table is not modified", {
  ped    <- ped_dad_first()
  before <- copy(ped)
  quiet(process_snv_data(snv_vcf, ped))
  quiet(process_sv_data(sv_vcf, ped))
  expect_identical(ped, before)
})

test_that("order_pedigree_by_code rejects missing or invalid codes", {
  no_col <- ped_dad_first()[, code := NULL]
  expect_error(order_pedigree_by_code(no_col), "Missing or not a number for: DAD, PRB, MUM")
  expect_error(order_pedigree_by_code(ped_dad_first(c(2L, 1L, NA))), "Missing or not a number for: MUM")
  expect_error(order_pedigree_by_code(ped_dad_first(c(2, 1, 3.5))), "whole numbers")
  expect_error(order_pedigree_by_code(ped_dad_first(c(2L, 1L, 2L))), "1..3 with each used once")
  expect_error(order_pedigree_by_code(ped_dad_first(c(2L, 1L, 4L))), "1..3 with each used once")
  expect_error(order_pedigree_by_code(ped_dad_first(c(1L, 2L, 3L))), "proband must have code 1, PRB has 2")
})

test_that("order_pedigree_by_code sorts a copy by code and accepts codes read as text", {
  ped <- ped_dad_first(c("2", "1", "3"))
  out <- order_pedigree_by_code(ped)
  expect_equal(out$sample_id, c("PRB", "DAD", "MUM"))
  expect_identical(out$code, 1:3)
  expect_equal(ped$sample_id, c("DAD", "PRB", "MUM"))
})

test_that("process_sv_data stops when a code is missing", {
  expect_error(quiet(process_sv_data(sv_vcf, ped_dad_first(c(2L, NA, 3L)))), "Invalid sample 'code'")
})

test_that("run_preprocess stops on a missing code before reading any VCF", {
  yaml_path <- tempfile(fileext = ".yaml")
  on.exit(unlink(yaml_path))
  yaml::write_yaml(list(
    samples = list(
      list(sample_id = "DAD", kinship = "father",  code = 2L),
      list(sample_id = "PRB", kinship = "proband"),
      list(sample_id = "MUM", kinship = "mother",  code = 3L)
    ),
    paths = list(svs_vcf = "/nonexistent/sv.vcf.gz", svs_tsv = tempfile(fileext = ".tsv"))
  ), yaml_path)
  expect_error(run_preprocess(yaml_path, verbose = FALSE), "Missing or not a number for: PRB")
})

test_that("inheritance filter applies each sample's allele count to its own code column", {
  # YAML rows out of code order: the constraint must follow code, not row
  pedigree <- data.table(sample_id = c("DAD", "PRB", "MUM"),
                         kinship   = c("father", "proband", "mother"),
                         code      = c(2L, 1L, 3L))
  allele_tab <- data.table(sample_id = c("DAD", "PRB", "MUM"), allele_count = c("0", "1-2", "0-1"))
  expr <- inheritance_filter(list(inheritance_filter = "X-Linked Recessive"), pedigree, allele_tab)
  expect_match(expr, "get('alt_allele_count_1'), '1-2'", fixed = TRUE)
  expect_match(expr, "get('alt_allele_count_2'), '0'", fixed = TRUE)
  expect_match(expr, "get('alt_allele_count_3'), '0-1'", fixed = TRUE)
})

test_that("QC pedigree takes codes from the YAML and requires them", {
  cfg <- list(samples = list(list(sample_id = "DAD", kinship = "father",  code = 2L),
                             list(sample_id = "PRB", kinship = "proband", code = 1L)))
  expect_equal(build_pedigree_from_config(cfg),
               data.table(code = 1:2, sample_id = c("PRB", "DAD")))
  cfg$samples[[1]]$code <- NULL
  expect_error(build_pedigree_from_config(cfg), "Invalid sample 'code'")
})
