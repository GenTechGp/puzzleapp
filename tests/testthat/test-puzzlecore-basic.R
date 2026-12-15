library(testthat)
library(data.table)

# =============================================================================
# Tests for puzzlecore_check_pedigree_sanity()
# =============================================================================

test_that("pedigree sanity: valid trio returns no issues", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male",   code = 1),
    list(sample_id = "S2", kinship = "father",  status = "unaffected", sex = "male",   code = 2),
    list(sample_id = "S3", kinship = "mother",  status = "unaffected", sex = "female", code = 3)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_length(issues, 0)
})

test_that("pedigree sanity: missing proband raises issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "father",  status = "unaffected", sex = "male",   code = 1),
    list(sample_id = "S2", kinship = "mother",  status = "unaffected", sex = "female", code = 2)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("proband", issues, ignore.case = TRUE)))
})

test_that("pedigree sanity: two probands raises issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected", sex = "male",   code = 1),
    list(sample_id = "S2", kinship = "proband", status = "affected", sex = "female", code = 2)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("proband", issues, ignore.case = TRUE)))
})

test_that("pedigree sanity: proband code != 1 raises issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected", sex = "male", code = 2)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("code", issues, ignore.case = TRUE)))
})

test_that("pedigree sanity: GUI default of code 1 on every row raises issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male",   code = 1),
    list(sample_id = "S2", kinship = "father",  status = "unaffected", sex = "male",   code = 1),
    list(sample_id = "S3", kinship = "mother",  status = "unaffected", sex = "female", code = 1)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("codes must be 1..3 with each used once", issues, fixed = TRUE)))
})

test_that("pedigree sanity: gap in codes raises issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male", code = 1),
    list(sample_id = "S2", kinship = "father",  status = "unaffected", sex = "male", code = 3)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("codes must be 1..2", issues, fixed = TRUE)))
})

test_that("pedigree sanity: missing or empty code is reported, not an R error", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male"),
    list(sample_id = "S2", kinship = "father",  status = "unaffected", sex = "male", code = NA)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("Missing or not a number for: S1, S2", issues, fixed = TRUE)))
})

test_that("pedigree sanity: trio listed out of code order is valid", {
  pedigree <- list(
    list(sample_id = "S2", kinship = "father",  status = "unaffected", sex = "male",   code = 2),
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male",   code = 1),
    list(sample_id = "S3", kinship = "mother",  status = "unaffected", sex = "female", code = 3)
  )
  expect_length(puzzlecore_check_pedigree_sanity(pedigree), 0)
})

test_that("pedigree sanity: duplicate sample_ids raise issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male", code = 1),
    list(sample_id = "S1", kinship = "father",  status = "unaffected", sex = "male", code = 2)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("duplicate", issues, ignore.case = TRUE)))
})

test_that("pedigree sanity: two fathers raises issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male",   code = 1),
    list(sample_id = "S2", kinship = "father",  status = "unaffected", sex = "male",   code = 2),
    list(sample_id = "S3", kinship = "father",  status = "unaffected", sex = "male",   code = 3)
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("father", issues, ignore.case = TRUE)))
})

test_that("pedigree sanity: missing required field raises issue", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected", code = 1)  # sex missing
  )
  issues <- puzzlecore_check_pedigree_sanity(pedigree)
  expect_true(any(grepl("sex", issues, ignore.case = TRUE)))
})

# =============================================================================
# Tests for puzzlecore_allele_count()
# =============================================================================

test_that("allele_count: Homozygous Recessive affected returns '2'", {
  expect_equal(puzzlecore_allele_count("Homozygous Recessive", "affected", "male"), "2")
})

test_that("allele_count: Homozygous Recessive unaffected returns '0-1'", {
  expect_equal(puzzlecore_allele_count("Homozygous Recessive", "unaffected", "male"), "0-1")
})

test_that("allele_count: Dominant/De Novo affected returns '1-2'", {
  expect_equal(puzzlecore_allele_count("Dominant/De Novo", "affected", "male"), "1-2")
})

test_that("allele_count: Dominant/De Novo unaffected returns '0'", {
  expect_equal(puzzlecore_allele_count("Dominant/De Novo", "unaffected", "female"), "0")
})

test_that("allele_count: Compound Heterozygous affected returns '1'", {
  expect_equal(puzzlecore_allele_count("Compound Heterozygous", "affected", "male"), "1")
})

test_that("allele_count: X-Linked Recessive affected male returns '1-2' (BUG-03)", {
  # hemizygous non-PAR chrX is called 1/1 (count 2) by DeepVariant/Clair3
  expect_equal(puzzlecore_allele_count("X-Linked Recessive", "affected", "male"), "1-2")
})

test_that("allele_count: X-Linked Recessive unaffected female returns '0-1'", {
  expect_equal(puzzlecore_allele_count("X-Linked Recessive", "unaffected", "female"), "0-1")
})

test_that("allele_count: XL affected sample with missing sex stops (BUG-11)", {
  for (sex in list("na", "NA", "unknown", "", NA, NULL, "other")) {
    expect_error(
      puzzlecore_allele_count("X-Linked Recessive", "affected", sex, "S1"),
      "X-Linked Recessive needs the sex of affected sample S1"
    )
  }
})

test_that("allele_count: XL sex is case-insensitive", {
  expect_equal(puzzlecore_allele_count("X-Linked Recessive", "affected", "Male"), "1-2")
  expect_equal(puzzlecore_allele_count("X-Linked Recessive", "affected", " FEMALE "), "2")
})

test_that("allele_count: XL unaffected sample with missing sex returns '0-1'", {
  expect_equal(puzzlecore_allele_count("X-Linked Recessive", "unaffected", "na"), "0-1")
})

test_that("allele_count: missing sex only matters for XL", {
  expect_equal(puzzlecore_allele_count("Homozygous Recessive", "affected", "na"), "2")
})

test_that("allele_count: unknown/missing status is unconstrained (BUG-10)", {
  models <- c("Homozygous Recessive", "Dominant/De Novo", "Compound Heterozygous", "X-Linked Recessive")
  for (inher in models) {
    for (status in list("unknown", "NA", "na", "", NA, NULL)) {
      expect_equal(puzzlecore_allele_count(inher, status, "male"), "")
      # no sex error for an unknown-status sample in XL
      expect_equal(puzzlecore_allele_count(inher, status, "na"), "")
    }
  }
})

test_that("compute_allele_table: unknown-status relative unconstrained, error names sample", {
  ped <- list(
    list(sample_id = "P", kinship = "proband", status = "affected", sex = "male"),
    list(sample_id = "M", kinship = "mother", status = "unknown", sex = "female")
  )
  expect_equal(puzzlecore_compute_allele_table(ped, "X-Linked Recessive"), list(P = "1-2", M = ""))
  ped[[1]]$sex <- "unknown"
  expect_error(puzzlecore_compute_allele_table(ped, "X-Linked Recessive"), "sample P")
})

test_that("normalise_pedigree_value maps missing/unrecognised values to unknown", {
  expect_equal(normalise_pedigree_value("Male", v_sexes), "male")
  expect_equal(normalise_pedigree_value(" affected ", v_statuses), "affected")
  for (x in list("na", "NA", "", NA, NULL, "other", c("male", "female"))) {
    expect_equal(normalise_pedigree_value(x, v_sexes), "unknown")
  }
})

test_that("sanitise_samples normalises case and missing values", {
  s <- sanitise_samples(list(list(sample_id = "S1", kinship = "Proband", status = "NA", sex = "na")))
  expect_equal(s[[1]]$kinship, "proband")
  expect_equal(s[[1]]$status, "unknown")
  expect_equal(s[[1]]$sex, "unknown")
})

test_that("affected_samples_missing_sex lists only affected samples without sex", {
  samples <- list(
    list(sample_id = "P", status = "affected", sex = "na"),
    list(sample_id = "M", status = "unaffected", sex = "unknown"),
    list(sample_id = "B", status = "affected", sex = "male")
  )
  expect_equal(affected_samples_missing_sex(samples), "P")
})

test_that("PanelApp XL gate: male >= 1, female == 2, missing sex stops", {
  genes <- data.table::data.table(GENE_SYMBOL = "ABCD1", INHERITANCE = "X-LINKED: hemizygous mutation in males")
  filters <- list(inheritance_panelapp_gene = TRUE, inheritance_filter = "X-Linked Recessive")
  ped <- data.table::data.table(sample_id = "P", kinship = "proband", status = "affected", sex = "Male")
  expect_match(apply_inheritance_panelapp_gene(filters, genes, ped), "alt_allele_count_1 >= 1", fixed = TRUE)
  ped$sex <- "female"
  expect_match(apply_inheritance_panelapp_gene(filters, genes, ped), "alt_allele_count_1 == 2", fixed = TRUE)
  ped$sex <- "na"
  expect_error(apply_inheritance_panelapp_gene(filters, genes, ped), "sample P")
})

test_that("allele_count: X-Linked Recessive affected female returns '2'", {
  expect_equal(puzzlecore_allele_count("X-Linked Recessive", "affected", "female"), "2")
})

test_that("allele_count: X-Linked Recessive unaffected male returns '0'", {
  expect_equal(puzzlecore_allele_count("X-Linked Recessive", "unaffected", "male"), "0")
})

test_that("allele_count: unknown inheritance returns empty string", {
  expect_equal(puzzlecore_allele_count("Unknown Model", "affected", "male"), "")
})

# =============================================================================
# Tests for puzzlecore_compute_allele_table()
# =============================================================================

test_that("compute_allele_table: Homozygous Recessive trio", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected",   sex = "male",   code = 1),
    list(sample_id = "S2", kinship = "father",  status = "unaffected", sex = "male",   code = 2),
    list(sample_id = "S3", kinship = "mother",  status = "unaffected", sex = "female", code = 3)
  )
  result <- puzzlecore_compute_allele_table(pedigree, "Homozygous Recessive")
  expect_equal(result[["S1"]], "2")
  expect_equal(result[["S2"]], "0-1")
  expect_equal(result[["S3"]], "0-1")
})

test_that("compute_allele_table: empty pedigree returns empty list", {
  result <- puzzlecore_compute_allele_table(list(), "Dominant/De Novo")
  expect_length(result, 0)
})

test_that("compute_allele_table: empty inheritance returns empty list", {
  pedigree <- list(
    list(sample_id = "S1", kinship = "proband", status = "affected", sex = "male", code = 1)
  )
  result <- puzzlecore_compute_allele_table(pedigree, "")
  expect_length(result, 0)
})

# =============================================================================
# Tests for puzzlecore_parse_filter_table() using real filter files
# =============================================================================

test_that("parse_filter_table: f1.tsv parses SNV annotations correctly", {
  f1_path <- testthat::test_path("../filters/f1.tsv")
  skip_if_not(file.exists(f1_path), "f1.tsv not found")

  # f1.tsv uses the deprecated "SV_gnomADv4 AF" key
  expect_warning(result <- puzzlecore_parse_filter_table(f1_path), "deprecated")

  expect_named(result, c("snv_filters", "sv_filters"))

  snv <- result$snv_filters
  expect_true("Stop gained" %in% snv$annotation_filter)
  expect_true("Missense variant" %in% snv$annotation_filter)
  expect_true("Pathogenic" %in% snv$clinvar_filter)
  expect_equal(snv$af_value, 0.001)
  expect_equal(snv$spliceai_filter, 0.1)
  expect_equal(snv$revel_value, 0)
  expect_true(snv$affected_only)
  expect_equal(snv$genotype_quality_value, 20)
  expect_equal(snv$inheritance_filter, "Dominant/De Novo")
  expect_true("HP:0001257" %in% snv$hpo_terms_list)
})

test_that("parse_filter_table: f1.tsv parses SV filters correctly", {
  f1_path <- testthat::test_path("../filters/f1.tsv")
  skip_if_not(file.exists(f1_path), "f1.tsv not found")

  # f1.tsv uses the deprecated "SV_gnomADv4 AF" key
  expect_warning(result <- puzzlecore_parse_filter_table(f1_path), "deprecated")
  sv <- result$sv_filters

  expect_true(sv$affected_only)
  expect_null(sv$af_value)
  expect_equal(sv$svlog_gnomad_af, 0.001)
  expect_equal(sv$genotype_quality_value, 20)
  expect_equal(sv$inheritance_filter, "Dominant/De Novo")
  expect_true("Mendeliome" %in% sv$panelapp_filter)
})

test_that("parse_filter_table: SV gnomAD key only sets svlog_gnomad_af (BUG-02)", {
  dt <- data.table::data.table(
    V1 = c("SV_SVlog_gnomAD_AF", "SNV_gnomADv4_AF"),
    V2 = c("0.001", "0.01")
  )
  result <- puzzlecore_parse_filter_table(dt)
  sv <- result$sv_filters

  expect_null(sv$af_value)
  expect_equal(sv$svlog_gnomad_af, 0.001)
  expect_equal(result$snv_filters$af_value, 0.01)

  # SV tables have no AF column; quality_filters() must not reference one
  sv_data <- data.table::data.table(CHROM = "chr1", POS = 1L, GQ_1 = 30, VAF_1 = 0.5)
  cond <- puzzleapp:::quality_filters(sv, sv_data, pedigree = NULL)
  expect_false(grepl("\\bAF\\b", cond))
})

test_that("parse_filter_table: deprecated SV gnomAD keys are read with a warning (BUG-05)", {
  for (old in c("SV_gnomADv4_AF", "SV_gnomADv4 AF")) {
    dt <- data.table::data.table(V1 = old, V2 = "0.01")
    expect_warning(
      result <- puzzlecore_parse_filter_table(dt),
      sprintf("'%s' is deprecated; rename it to 'SV_SVlog_gnomAD_AF'", old),
      fixed = TRUE
    )
    expect_equal(result$sv_filters$svlog_gnomad_af, 0.01)
  }

  # current key: no warning
  dt <- data.table::data.table(V1 = "SV_SVlog_gnomAD_AF", V2 = "0.01")
  expect_no_warning(result <- puzzlecore_parse_filter_table(dt))
  expect_equal(result$sv_filters$svlog_gnomad_af, 0.01)

  # current key wins over a deprecated one
  dt <- data.table::data.table(V1 = c("SV_gnomADv4_AF", "SV_SVlog_gnomAD_AF"), V2 = c("0.05", "0.001"))
  expect_warning(result <- puzzlecore_parse_filter_table(dt), "ignored", fixed = TRUE)
  expect_equal(result$sv_filters$svlog_gnomad_af, 0.001)
})

test_that("parse_filter_table: SNV_AlphaMissense and SNV_Use_AF are parsed (BUG-09)", {
  dt <- data.table::data.table(V1 = c("SNV_AlphaMissense", "SNV_Use_AF"), V2 = c("0.5", "TRUE"))
  snv <- puzzlecore_parse_filter_table(dt)$snv_filters
  expect_equal(snv$alpha_missense_value, 0.5)
  expect_true(snv$use_af)

  snv <- puzzlecore_parse_filter_table(data.table::data.table(V1 = "SNV_REVEL", V2 = "0"))$snv_filters
  expect_null(snv$alpha_missense_value)
  expect_false(snv$use_af)
})

test_that("parse_filter_table: SNV_N_Cohort_max is a whole number >= 0, blank = no filter (FEAT-07)", {
  cap <- function(v) {
    puzzlecore_parse_filter_table(data.table::data.table(V1 = "SNV_N_Cohort_max", V2 = v))$snv_filters$n_cohort_max
  }
  expect_identical(cap("3"), 3L)
  expect_identical(cap("0"), 0L)
  expect_identical(cap("3.0"), 3L)
  expect_null(cap(""))
  expect_null(cap(NA_character_))  # a blank GUI number box
  expect_null(cap("NA"))
  expect_null(puzzlecore_parse_filter_table(data.table::data.table(V1 = "SNV_REVEL", V2 = "0"))$snv_filters$n_cohort_max)
  for (bad in c("-1", "2.5", "abc", "Inf")) {
    expect_error(cap(bad), sprintf("Filter key 'SNV_N_Cohort_max' must be a whole number >= 0 (got '%s').", bad),
                 fixed = TRUE)
  }
})

test_that("SNV_N_Cohort_max is cleared by both Reset filters and documented (FEAT-07)", {
  dir <- system.file("extdata", "pre_saved_filters", package = "puzzleapp")
  for (f in c("Reset_all.tsv", "Reset_SNV_SV.tsv")) {
    expect_identical(puzzleapp:::read_filter_file(file.path(dir, f))[["SNV_N_Cohort_max"]], "", info = f)
  }
  doc <- data.table::fread(system.file("extdata", "db", "table_schema", "documentation", "filter_tsv_format.tsv",
                                       package = "puzzleapp"))
  expect_true("SNV_N_Cohort_max" %in% doc$name)
})

test_that("parse_filter_table: retired keys are dropped with a warning (BUG-09)", {
  dt <- data.table::data.table(V1 = c("Inheritance", "SV_Inheritance"), V2 = c("Dominant/De Novo", "Homozygous Recessive"))
  expect_warning(result <- puzzlecore_parse_filter_table(dt), "'SV_Inheritance' has no effect", fixed = TRUE)
  expect_equal(result$sv_filters$inheritance_filter, "Dominant/De Novo")
})

test_that("parse_filter_table: unknown keys warn, non-filter keys do not (BUG-09)", {
  dt <- data.table::data.table(V1 = c("SNV_Revel", "SV_Foo", "SNV_REVEL"), V2 = c("0.5", "1", "0.2"))
  expect_warning(result <- puzzlecore_parse_filter_table(dt),
                 "not recognised and ignored: 'SNV_Revel', 'SV_Foo'", fixed = TRUE)
  expect_equal(result$snv_filters$revel_value, 0.2)

  dt <- data.table::data.table(
    V1 = c("Label", "PreSaved_Filter", "SNV_Consequence", "SV_Consequence", "SNV_gnomADv4 AF"),
    V2 = c("My filter", "Reset_all", "HIGH", "HIGH", "0.01")
  )
  expect_no_warning(puzzlecore_parse_filter_table(dt))
})

test_that("shipped pre-saved filters parse without key warnings", {
  files <- list.files(system.file("extdata", "pre_saved_filters", package = "puzzleapp"),
                      pattern = "\\.tsv$", full.names = TRUE)
  expect_gt(length(files), 0)
  for (f in files) {
    expect_no_warning(puzzlecore_parse_filter_table(f))
  }
})

test_that("parse_filter_table: f2.tsv - blank numerics return NULL", {
  f2_path <- testthat::test_path("../filters/f2.tsv")
  skip_if_not(file.exists(f2_path), "f2.tsv not found")

  # f2.tsv uses the deprecated "SV_gnomADv4 AF" key
  expect_warning(result <- puzzlecore_parse_filter_table(f2_path), "deprecated")
  snv <- result$snv_filters

  # f2 has blank SpliceAI, REVEL, AlphaMissense, gnomADv4 AF
  expect_null(snv$spliceai_filter)
  expect_null(snv$revel_value)
  expect_null(snv$af_value)
})

test_that("parse_filter_table: data.table input works (no file needed)", {
  dt <- data.table::data.table(
    V1 = c("SNV_Annotation", "SNV_Pathogenicity", "Inheritance", "Treat_Negative"),
    V2 = c("Missense variant;Stop gained", "Pathogenic", "Homozygous Recessive", "TRUE")
  )
  result <- puzzlecore_parse_filter_table(dt)
  expect_equal(result$snv_filters$annotation_filter, c("Missense variant", "Stop gained"))
  expect_equal(result$snv_filters$clinvar_filter, "Pathogenic")
  expect_equal(result$snv_filters$inheritance_filter, "Homozygous Recessive")
  expect_true(result$snv_filters$treat_negative)
})

test_that("parse_filter_table: missing key returns safe defaults", {
  dt <- data.table::data.table(
    V1 = c("SNV_Annotation"),
    V2 = c("Missense variant")
  )
  result <- puzzlecore_parse_filter_table(dt)
  # Keys not present in file should yield empty/NULL/FALSE defaults
  expect_length(result$snv_filters$clinvar_filter, 0)
  expect_null(result$snv_filters$af_value)
  expect_false(result$snv_filters$treat_negative)
  expect_false(result$snv_filters$affected_only)
})

# =============================================================================
# Tests for compare_allele_count() (internal helper)
# =============================================================================

test_that("compare_allele_count: exact match", {
  result <- puzzleapp:::compare_allele_count(c(0, 1, 2), "2")
  expect_equal(result, c(FALSE, FALSE, TRUE))
})

test_that("compare_allele_count: range match", {
  result <- puzzleapp:::compare_allele_count(c(0, 1, 2), "1-2")
  expect_equal(result, c(FALSE, TRUE, TRUE))
})

test_that("compare_allele_count: range 0-1", {
  result <- puzzleapp:::compare_allele_count(c(0, 1, 2), "0-1")
  expect_equal(result, c(TRUE, TRUE, FALSE))
})
test_that("gene_symbol_overlap splits symbols into the seven regions, case-insensitively", {
  r <- puzzleapp:::gene_symbol_overlap(
    data_symbols      = c("ABC", "C19orf12", "DATAONLY", "BOTHAB", NA, ""),
    panelapp_symbols  = c("ABC", "C19ORF12", "BOTHAB", "PAONLY", "PAPH"),
    phenotype_symbols = c("ABC", "c19orf12", "PAPH", "PHONLY")
  )
  expect_identical(names(r), c("data+PanelApp+phenotype", "data+PanelApp only", "data+phenotype only",
                               "PanelApp+phenotype only", "data only", "PanelApp only", "phenotype only"))
  expect_identical(r[["data+PanelApp+phenotype"]], c("ABC", "C19orf12"))  # data's spelling wins
  expect_identical(r[["data+PanelApp only"]], "BOTHAB")
  expect_identical(r[["data+phenotype only"]], character(0))
  expect_identical(r[["PanelApp+phenotype only"]], "PAPH")
  expect_identical(r[["data only"]], "DATAONLY")
  expect_identical(r[["PanelApp only"]], "PAONLY")
  expect_identical(r[["phenotype only"]], "PHONLY")
})

test_that("gene_symbol_overlap with query restricts to the query and reports 'none'", {
  r <- puzzleapp:::gene_symbol_overlap(
    data_symbols      = c("ABC", "C19orf12", "OTHER"),
    panelapp_symbols  = c("ABC", "PAONLY"),
    phenotype_symbols = c("ABC", "PAONLY"),
    query             = c("abc", "c19orf12", "PAONLY", "BRAC1")
  )
  expect_identical(r[["data+PanelApp+phenotype"]], "ABC")
  expect_identical(r[["data only"]], "C19orf12")             # OTHER is not in the query
  expect_identical(r[["PanelApp+phenotype only"]], "PAONLY")
  expect_identical(r[["none"]], "BRAC1")
})

test_that("check_typed_genes: custom genes are checked against the data", {
  snv <- data.table(GENE_SYMBOL = c("BRCA1", "C19orf12", NA))
  sv  <- data.table(GENE_SYMBOL = c("DMD"))
  pa  <- data.table(Entity_Name = c("BRCA1", "TTN", "SEPT9", "ATXN1_SCA1_CAG"), Entity_type = c("gene", "gene", "gene", "str"),
                    Level4 = "Panel A")
  ph  <- data.table(gene_symbol = c("BRCA1", "TTN", "MECP2"))
  out <- puzzleapp:::check_typed_genes(
    custom_genes = c("brca1", "c19orf12", "DMD", "TTN", "MECP2", "SEPT9", "BRAC1", "BRCA1"),
    subtract_genes = character(0), selected_panels = character(0),
    snv_data = snv, sv_data = sv, panel_app_genes = pa, phenotype_data = ph
  )
  expect_null(out$subtract)                                    # empty box is skipped
  expect_identical(out$custom$no_variant, c("MECP2", "TTN"))
  expect_identical(out$custom$possibly_outdated, "SEPT9")      # only PanelApp uses the name
  expect_identical(out$custom$unknown, "BRAC1")
})

test_that("check_typed_genes: subtract genes are checked against the selected panels", {
  snv <- data.table(GENE_SYMBOL = c("BRCA1", "DMD"))
  pa  <- data.table(Entity_Name = c("BRCA1", "TTN", "DMD"), Entity_type = "gene",
                    Level4 = c("Panel A", "Panel A", "Panel B"))
  ph  <- data.table(gene_symbol = "MECP2")
  out <- puzzleapp:::check_typed_genes(
    custom_genes = character(0), subtract_genes = c("ttn", "DMD", "MECP2", "TITIN"), selected_panels = "Panel A",
    snv_data = snv, sv_data = NULL, panel_app_genes = pa, phenotype_data = ph
  )
  expect_null(out$custom)
  expect_false(out$subtract$no_panel)
  expect_identical(out$subtract$no_effect, c("DMD", "MECP2"))  # real genes, not in Panel A
  expect_identical(out$subtract$unknown, "TITIN")

  none <- puzzleapp:::check_typed_genes(character(0), "TTN", character(0), snv, NULL, pa, ph)
  expect_true(none$subtract$no_panel)
})
