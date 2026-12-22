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
