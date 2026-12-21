library(testthat)
library(data.table)

# =============================================================================
# escape_expr_value() — filter predicates are assembled as R source and
# eval(parse())'d, so any apostrophe in a value must not close the literal.
# =============================================================================

test_that("escape_expr_value leaves ordinary values untouched", {
  expect_identical(puzzleapp:::escape_expr_value("missense_variant"), "missense_variant")
  expect_identical(puzzleapp:::escape_expr_value(c("a", "b")), c("a", "b"))
})

test_that("escape_expr_value escapes apostrophes", {
  expect_identical(puzzleapp:::escape_expr_value("5'UTR variant"), "5\\'UTR variant")
})

test_that("escape_expr_value escapes backslashes before apostrophes", {
  # a lone backslash must be doubled so the literal survives parsing
  expect_identical(puzzleapp:::escape_expr_value("a\\b"), "a\\\\b")
})

test_that("escaped values produce a parseable expression", {
  vals <- c("5'UTR variant", "3'UTR variant", "Intron variant")
  expr <- sprintf("grepl('%s', X, ignore.case = TRUE)",
                  paste(puzzleapp:::escape_expr_value(vals), collapse = "|"))
  expect_silent(parse(text = expr))
})

test_that("escaping does not change what the pattern matches", {
  vals <- c("5'UTR variant", "3'UTR variant")
  expr <- sprintf("grepl('%s', X, ignore.case = TRUE)",
                  paste(puzzleapp:::escape_expr_value(vals), collapse = "|"))
  X <- c("5'UTR variant", "intron_variant")
  expect_identical(eval(parse(text = expr)), c(TRUE, FALSE))
})

# =============================================================================
# text_filter()
# =============================================================================

test_that("text_filter returns NULL for an empty value set", {
  expect_null(puzzleapp:::text_filter("VEP_CONSEQUENCE", character(0)))
})

test_that("text_filter output parses when values contain apostrophes", {
  # regression: the shipped Dominant_DeNovo_Permissive preset carries
  # "5'UTR variant", which used to abort filtering with a syntax error
  expr <- puzzleapp:::text_filter("VEP_CONSEQUENCE", c("5'UTR variant", "3'UTR variant"))
  expect_silent(parse(text = expr))
})

test_that("text_filter output evaluates against data", {
  expr <- puzzleapp:::text_filter("VEP_CONSEQUENCE", c("stop_gained", "5'UTR variant"))
  d <- data.table(VEP_CONSEQUENCE = c("stop_gained", "5'UTR variant", "intron_variant"))
  expect_identical(d[, eval(parse(text = expr))], c(TRUE, TRUE, FALSE))
})

# =============================================================================
# puzzlecore_parse_filter_table() — consequence label -> VEP term mapping.
# The Shiny path maps when reading filter files; headless callers must pass
# vep_consequences or annotation filters silently match nothing.
# =============================================================================

vep_path <- function() {
  system.file("extdata", "db", "vep_consequences", "October_2025",
              "vep_annotations.tsv", package = "puzzleapp")
}
preset_path <- function() {
  system.file("extdata", "pre_saved_filters", "Dominant_DeNovo_Permissive.tsv",
              package = "puzzleapp")
}

test_that("filter table keeps human labels when no vep_consequences is supplied", {
  skip_if_not(nzchar(preset_path()), "preset not found")
  f <- puzzlecore_parse_filter_table(preset_path())
  expect_true(any(grepl("Stop gained", f$snv_filters$annotation_filter, fixed = TRUE)))
})

test_that("filter table maps labels to VEP terms when vep_consequences is supplied", {
  skip_if_not(nzchar(preset_path()) && nzchar(vep_path()), "fixtures not found")
  vc <- puzzlecore_load_vep_consequences(vep_path())
  f <- puzzlecore_parse_filter_table(preset_path(), vep_consequences = vc)
  expect_true("stop_gained" %in% f$snv_filters$annotation_filter)
  expect_true("5_prime_UTR_variant" %in% f$snv_filters$annotation_filter)
  # the mapped terms carry no apostrophes
  expect_false(any(grepl("'", f$snv_filters$annotation_filter, fixed = TRUE)))
})

test_that("consequence mapping is idempotent", {
  skip_if_not(nzchar(preset_path()) && nzchar(vep_path()), "fixtures not found")
  vc <- puzzlecore_load_vep_consequences(vep_path())
  once  <- puzzlecore_parse_filter_table(preset_path(), vep_consequences = vc)
  # feed the already-mapped values back through the mapper
  dt <- data.table(V1 = "SNV_Annotation",
                   V2 = paste(once$snv_filters$annotation_filter, collapse = ";"))
  twice <- puzzlecore_parse_filter_table(dt, vep_consequences = vc)
  expect_identical(twice$snv_filters$annotation_filter, once$snv_filters$annotation_filter)
})

test_that("a filter table without annotation keys is unaffected by mapping", {
  skip_if_not(nzchar(vep_path()), "vep table not found")
  vc <- puzzlecore_load_vep_consequences(vep_path())
  dt <- data.table(V1 = "SNV_Genotype quality", V2 = "20")
  expect_identical(
    puzzlecore_parse_filter_table(copy(dt), vep_consequences = vc),
    puzzlecore_parse_filter_table(copy(dt))
  )
})

# =============================================================================
# shiny.error hook — Shiny invokes it with NO arguments, so a function(e)
# signature throws and masks every real error in the app.
# =============================================================================

test_that("the shiny.error hook takes no arguments", {
  skip_if_not_installed("shiny")
  old <- getOption("shiny.error")
  on.exit(options(shiny.error = old), add = TRUE)
  invisible(capture.output(suppressMessages(
    setup_app_logging(logs_dir = file.path(tempdir(), "puzzleapp-test-logs"), console = FALSE)
  )))
  h <- getOption("shiny.error")
  expect_true(is.function(h))
  expect_length(formals(h), 0L)
})

test_that("the shiny.error hook never throws, so it cannot mask the real error", {
  skip_if_not_installed("shiny")
  old <- getOption("shiny.error")
  on.exit(options(shiny.error = old), add = TRUE)
  invisible(capture.output(suppressMessages(
    setup_app_logging(logs_dir = file.path(tempdir(), "puzzleapp-test-logs"), console = FALSE)
  )))
  # called bare, exactly as shiny does, with no error in flight
  expect_no_error(getOption("shiny.error")())
})

# =============================================================================
# match_data_gene_case() — PanelApp/custom symbols are upper-cased for
# matching; they must be mapped back to the data's casing (e.g. C19orf12).
# =============================================================================

test_that("match_data_gene_case restores the data's casing", {
  genes <- data.table(GENE_SYMBOL = c("C19ORF12", "BRCA1", "NOTINDATA"), PANEL_APP = "p")
  out <- puzzleapp:::match_data_gene_case(genes, c("C19orf12", "BRCA1", NA, "C19orf12"))
  expect_identical(out$GENE_SYMBOL, c("C19orf12", "BRCA1", "NOTINDATA"))
})

test_that("mixed-case PanelApp and custom genes select their variants", {
  pa <- data.table(Entity_Name = c("C19orf12", "BRCA1"), Sources = "Green",
                   Level4 = "Panel A", Model_Of_Inheritance = "")
  data <- data.table(GENE_SYMBOL = c("C19orf12", "BRCA1", "C17orf80", "TP53"))
  filters <- list(panelapp_filter = "Panel A", custom_genes = c("c17orf80"))
  res <- puzzleapp:::panelapp_filter(filters, pa)
  genes <- puzzleapp:::match_data_gene_case(res[[3]], data$GENE_SYMBOL)
  genes_search <- unique(genes$GENE_SYMBOL)
  kept <- data[eval(parse(text = res[[1]]))]
  expect_setequal(kept$GENE_SYMBOL, c("C19orf12", "BRCA1", "C17orf80"))
  kept[genes, on = "GENE_SYMBOL", PANEL_APP := i.PANEL_APP]
  expect_identical(kept[GENE_SYMBOL == "C17orf80", PANEL_APP], "CUSTOM")
})

# =============================================================================
# Unknown PanelApp list names (BUG-07)
# =============================================================================

bug07_pa <- function() {
  data.table(Entity_Name = c("ZIC3", "NODAL", "TOR1A"), Sources = "Green",
             Level4 = c("Heterotaxy", "Heterotaxy", "Dystonia Superpanel"),
             Model_Of_Inheritance = "")
}

test_that("check_panel_lists reports unknown lists and suggests near matches only", {
  chk <- puzzleapp:::check_panel_lists(c("Heterotaxy", "Dystonia_Superpanel", "Fake list", ""),
                                       "heterotaxy", bug07_pa())
  expect_identical(chk$panelapp, c("Dystonia_Superpanel", "Fake list"))
  expect_identical(chk$subtract, "heterotaxy")                 # case differs: not matched
  expect_identical(chk$suggestions[["Dystonia_Superpanel"]], "'Dystonia Superpanel'")
  expect_identical(chk$suggestions[["heterotaxy"]], "'Heterotaxy'")
  expect_false("Fake list" %in% names(chk$suggestions))
  expect_false(chk$no_db)

  msgs <- puzzleapp:::panel_lists_messages(chk)
  expect_length(msgs, 2)
  expect_match(msgs[1], "'Dystonia_Superpanel' (did you mean 'Dystonia Superpanel'?), 'Fake list'.", fixed = TRUE)
  expect_match(msgs[2], "^Subtract PanelApp list")
})

test_that("check_panel_lists is silent for known or empty lists, and flags a missing database", {
  ok <- puzzleapp:::check_panel_lists("Heterotaxy", NULL, bug07_pa())
  expect_length(puzzleapp:::panel_lists_messages(ok), 0)
  expect_length(puzzleapp:::panel_lists_messages(puzzleapp:::check_panel_lists(NULL, NULL, NULL)), 0)

  no_db <- puzzleapp:::check_panel_lists("Heterotaxy", NULL, NULL)
  expect_true(no_db$no_db)
  expect_match(puzzleapp:::panel_lists_messages(no_db), "no PanelApp database is loaded")
})

test_that("panelapp_filter refuses unknown positive or subtract lists", {
  pa <- bug07_pa()
  expect_error(puzzleapp:::panelapp_filter(list(panelapp_filter = c("Heterotaxy", "Fake")), pa),
               "PanelApp list\\(s\\) not found.*'Fake'")
  # Unknown subtract list errors even with custom genes only
  expect_error(puzzleapp:::panelapp_filter(list(custom_genes = "ZIC3", substract_panelapp_gene_lists_filter = "Fake"), pa),
               "Subtract PanelApp list")
  res <- puzzleapp:::panelapp_filter(list(panelapp_filter = "Heterotaxy"), pa)
  expect_setequal(res[[2]], c("ZIC3", "NODAL"))
})

# =============================================================================
# SNV_AlphaMissense and SNV_Use_AF reach filter_dataset() (BUG-09)
# =============================================================================

bug09_snvs <- function() {
  data.table(
    ID = paste0("v", 1:4), CHROM = "chr1", POS = 1:4, GENE_SYMBOL = "G",
    VEP_CONSEQUENCE = "missense_variant",
    AF = c(0.001, 0.02, NA, 0.5),
    am_pathogenicity = c(0.9, 0.1, NA, 0.9),
    CLINVAR = c("", "Pathogenic", "", ""),
    Donor_Loss = 0, Donor_Gain = 0, Acceptor_Loss = 0, Acceptor_Gain = 0,
    REVEL = NA_real_, SIFT = "", PolyPhen = ""
  )
}

bug09_filter <- function(keys, values) {
  f <- puzzlecore_parse_filter_table(data.table(V1 = keys, V2 = values))$snv_filters
  puzzleapp:::filter_dataset(bug09_snvs(), f, pedigree = list(), allele_tab = NULL,
                             panel_app_genes = NULL, vep_consequences = NULL,
                             phenotype_data = NULL)$ID
}

test_that("SNV_AlphaMissense drops low scores and keeps unscored variants", {
  expect_identical(bug09_filter("SNV_AlphaMissense", "0.5"), c("v1", "v3", "v4"))
  expect_identical(bug09_filter("SNV_AlphaMissense", "0"), paste0("v", 1:4))
})

test_that("SNV_Use_AF sets the ClinVar override AF limit", {
  keys <- c("SNV_gnomADv4_AF", "SNV_Pathogenicity", "SNV_Use_AF")
  # v2 (Pathogenic, AF 0.02) fails the 0.01 AF limit but the override keeps it
  # up to AF 0.05 by default; with Use_AF the override limit is 0.01
  expect_identical(bug09_filter(keys, c("0.01", "Pathogenic", "FALSE")), "v2")
  expect_identical(bug09_filter(keys, c("0.01", "Pathogenic", "TRUE")), character(0))
  # Use_AF without an AF limit falls back to 0.05
  expect_identical(bug09_filter(c("SNV_Pathogenicity", "SNV_Use_AF"), c("Pathogenic", "TRUE")), "v2")
})

# =============================================================================
# SNV_N_Cohort_max: cohort carrier cap on every SNV, overrides included (FEAT-07)
# =============================================================================

# v*: missense, rare; p*: ClinVar Pathogenic at AF 0.02 (only an override keeps
# them under an AF limit of 0.01); s*: intronic with a SpliceAI score (only the
# SpliceAI override keeps them under a missense-only annotation filter)
feat07_snvs <- function() {
  data.table(
    ID = c("v1", "v2", "v3", "v4", "p1", "p2", "s1", "s2"), CHROM = "chr1", POS = 1:8, GENE_SYMBOL = "G",
    VEP_CONSEQUENCE = c(rep("missense_variant", 6), "intron_variant", "intron_variant"),
    AF = c(rep(0.001, 4), 0.02, 0.02, NA, NA),
    N_Cohort = c(1L, 3L, 4L, NA, 10L, 2L, 10L, NA),
    CLINVAR = c(rep("", 4), "Pathogenic", "Pathogenic", "", ""),
    Donor_Loss = c(rep(0, 6), 0.9, 0.9), Donor_Gain = 0, Acceptor_Loss = 0, Acceptor_Gain = 0,
    REVEL = NA_real_, am_pathogenicity = NA_real_, SIFT = "", PolyPhen = ""
  )
}

feat07_filter <- function(kv, data = feat07_snvs()) {
  f <- puzzlecore_parse_filter_table(data.table(V1 = names(kv), V2 = unname(kv)))$snv_filters
  puzzleapp:::filter_dataset(data, f, pedigree = list(), allele_tab = NULL,
                             panel_app_genes = NULL, vep_consequences = NULL,
                             phenotype_data = NULL)$ID
}

test_that("SNV_N_Cohort_max keeps alleles with at most that many carriers, and alleles not in the cohort", {
  expect_identical(feat07_filter(c(SNV_N_Cohort_max = "3")), c("v1", "v2", "v4", "p2", "s2"))
  expect_identical(feat07_filter(c(SNV_N_Cohort_max = "0")), c("v4", "s2"))
  expect_identical(feat07_filter(c(SNV_N_Cohort_max = "")), feat07_snvs()$ID)
})

test_that("SNV_N_Cohort_max also applies to variants the ClinVar and SpliceAI overrides keep", {
  clinvar <- c(SNV_gnomADv4_AF = "0.01", SNV_Pathogenicity = "Pathogenic")
  expect_identical(feat07_filter(clinvar), c("p1", "p2"))
  expect_identical(feat07_filter(c(clinvar, SNV_N_Cohort_max = "3")), "p2")

  splice <- c(SNV_Annotation = "missense_variant", SNV_SpliceAI_score = "0.5")
  expect_identical(feat07_filter(splice), feat07_snvs()$ID)
  expect_identical(feat07_filter(c(splice, SNV_N_Cohort_max = "3")), c("v1", "v2", "v4", "p2", "s2"))
  # SNV_Use_AF is about AF only: it does not change the cap
  expect_identical(feat07_filter(c(splice, SNV_N_Cohort_max = "3", SNV_Use_AF = "TRUE")),
                   c("v1", "v2", "v4", "p2", "s2"))
})

test_that("SNV_N_Cohort_max warns when N_Cohort is empty or absent, and then every SNV passes", {
  empty <- feat07_snvs()[, N_Cohort := NA]   # fread reads an all-NA column as logical
  expect_warning(kept <- feat07_filter(c(SNV_N_Cohort_max = "3"), empty),
                 "SNV_N_Cohort_max (3) has no effect: N_Cohort is empty", fixed = TRUE)
  expect_identical(kept, empty$ID)
  absent <- feat07_snvs()[, N_Cohort := NULL]
  expect_warning(kept <- feat07_filter(c(SNV_N_Cohort_max = "3"), absent), "has no effect", fixed = TRUE)
  expect_identical(kept, absent$ID)
  # no warning without the key, or when there are counts
  expect_no_warning(feat07_filter(c(SNV_REVEL = "0"), empty))
  expect_null(puzzleapp:::n_cohort_filter_note(feat07_snvs(), list(n_cohort_max = 3L)))
  expect_null(puzzleapp:::n_cohort_filter_note(empty, list(n_cohort_max = NULL)))
})

test_that("compound het pairs form after the cap: a gene whose partner is over it drops out whole", {
  d <- data.table(ID = c("a1", "a2", "b1", "b2"), CHROM = "chr1", POS = 1:4, GENE_SYMBOL = c("A", "A", "B", "B"),
                  VEP_CONSEQUENCE = "missense_variant", AF = NA_real_, N_Cohort = c(1L, 10L, 1L, NA),
                  alt_allele_count_1 = 1L, GT_1 = c("1|0", "0|1", "1|0", "0|1"))
  f <- puzzlecore_parse_filter_table(data.table(V1 = "SNV_N_Cohort_max", V2 = "3"))$snv_filters
  capped <- puzzleapp:::filter_dataset(d, f, pedigree = list(), allele_tab = NULL, panel_app_genes = NULL,
                                       vep_consequences = NULL, phenotype_data = NULL)
  ch <- puzzleapp:::apply_compound_het(capped, data.frame(kinship = "proband"),
                                       list(inheritance_filter = "Compound Heterozygous"))
  expect_identical(ch$ID, c("b1", "b2"))
})

# =============================================================================
# load_session_data() maps consequence labels like the other loaders (BUG-04)
# =============================================================================

write_session <- function(rows) {
  dir <- tempfile("sessions")
  dir.create(file.path(dir, "s1"), recursive = TRUE)
  writeLines(paste(names(rows), rows, sep = "\t"), file.path(dir, "s1", "filters.tsv"))
  dir
}

test_that("load_session_data maps annotation labels to VEP terms", {
  skip_if_not(nzchar(vep_path()), "vep table not found")
  vc <- puzzlecore_load_vep_consequences(vep_path())
  dir <- write_session(c(Inheritance = "Dominant/De Novo",
                         SNV_Annotation = "Stop gained;Splice variant",
                         SV_Annotation = "Stop gained"))
  loaded <- puzzleapp:::load_session_data(NULL, "s1", dir, NULL, NULL, vep_consequences = vc)

  snv_terms <- strsplit(loaded$filters$SNV_Annotation, ";")[[1]]
  expect_setequal(snv_terms, vc[consequence %in% c("Stop gained", "Splice variant"), term])
  expect_true(all(c("stop_gained", "splice_donor_variant") %in% snv_terms))
  expect_identical(loaded$filters$SV_Annotation, paste(vc[consequence == "Stop gained", term], collapse = ";"))
  expect_identical(loaded$filters$Inheritance, "Dominant/De Novo")
})

test_that("load_session_data leaves sessions that store VEP terms unchanged", {
  skip_if_not(nzchar(vep_path()), "vep table not found")
  vc <- puzzlecore_load_vep_consequences(vep_path())
  dir <- write_session(c(SNV_Annotation = "stop_gained;missense_variant"))
  loaded <- puzzleapp:::load_session_data(NULL, "s1", dir, NULL, NULL, vep_consequences = vc)
  expect_identical(loaded$filters$SNV_Annotation, "stop_gained;missense_variant")
})

# =============================================================================
# PanelApp inheritance gating (Inheritance_PanelApp_Gene) keeps genes with no
# known inheritance: custom genes, Unknown/Other/blank (BUG-12)
# =============================================================================

test_that("inheritance_gate_drops drops only recognised inheritance that does not fit", {
  v <- c(MONO = "MONOALLELIC", BI = "BIALLELIC", BOTH = "BOTH monoallelic and biallelic",
         BOTHSEV = "BOTH monoallelic and biallelic (but BIALLELIC mutations cause a more SEVERE disease form)",
         XL = "X-LINKED: hemizygous mutation in males", MITO = "MITOCHONDRIAL",
         UNK = "Unknown", OTHER = "Other", BLANK = "", NAV = NA,
         BI_MONO = "BIALLELIC;MONOALLELIC", BI_UNK = "BIALLELIC;Unknown")
  dropped <- function(model) names(v)[puzzleapp:::inheritance_gate_drops(unname(v), model)]
  expect_setequal(dropped("Dominant/De Novo"), c("BI", "XL", "MITO", "BI_UNK"))
  expect_setequal(dropped("Homozygous Recessive"), c("MONO", "XL", "MITO"))
  expect_setequal(dropped("Compound Heterozygous"), c("MONO", "XL", "MITO"))
  expect_setequal(dropped("X-Linked Recessive"), c("MONO", "BI", "BOTH", "BOTHSEV", "MITO", "BI_MONO", "BI_UNK"))
  for (m in list("Custom", "", NULL)) expect_length(dropped(m), 0)
})

bug12_pa <- function() {
  data.table(
    Entity_Name = c("DOM1", "REC1", "BOTH1", "XL1", "UNK1", "OTH1", "BLANK1", "MITO1", "REC2", "REC3"),
    Sources = "Green", Level4 = c(rep("Panel A", 9), "Panel B"),
    Model_Of_Inheritance = c("MONOALLELIC", "BIALLELIC", "BOTH monoallelic and biallelic",
                             "X-LINKED: hemizygous mutation in males", "Unknown", "Other", NA,
                             "MITOCHONDRIAL", "BIALLELIC", "BIALLELIC")
  )
}

# a het (/1) and a hom (/2) proband variant per gene; CUST1 is on no list,
# OFF1 is neither listed nor typed
bug12_snvs <- function() {
  g <- c(bug12_pa()$Entity_Name, "CUST1", "OFF1")
  data.table(ID = paste0(rep(g, each = 2), "/", 1:2), CHROM = "chrX", POS = seq_len(2 * length(g)),
             GENE_SYMBOL = rep(g, each = 2), alt_allele_count_1 = rep(1:2, length(g)),
             AF = NA_real_, VEP_CONSEQUENCE = "missense_variant")
}

# kept IDs; the allele table sets no genotype rule, so only the gene list and
# gating (with its proband allele rule) filter
bug12_filter <- function(inheritance, gating, panels = "Panel A", custom = "CUST1;REC2", negative = FALSE, sex = "male") {
  kv <- c(Inheritance = inheritance, PanelApp_Genes = panels, Custom_Genes = custom,
          Treat_Negative = toupper(negative), Inheritance_PanelApp_Gene = toupper(gating))
  kv <- kv[nzchar(kv)]
  f <- puzzlecore_parse_filter_table(data.table(V1 = names(kv), V2 = unname(kv)))$snv_filters
  ped <- data.frame(sample_id = "P", kinship = "proband", status = "affected", sex = sex, code = 1)
  puzzleapp:::filter_dataset(bug12_snvs(), f, pedigree = ped,
                             allele_tab = data.frame(sample_id = "P", allele_count = ""),
                             panel_app_genes = bug12_pa(), vep_consequences = NULL, phenotype_data = NULL)$ID
}
ids <- function(genes, alleles = 1:2) as.vector(outer(genes, alleles, paste, sep = "/"))

test_that("gating keeps custom and no-inheritance genes, drops genes that do not fit", {
  listed <- c("DOM1", "REC1", "BOTH1", "XL1", "UNK1", "OTH1", "BLANK1", "MITO1", "REC2")
  passing <- c("UNK1", "OTH1", "BLANK1", "CUST1")
  expect_setequal(bug12_filter("Dominant/De Novo", FALSE), ids(c(listed, "CUST1")))
  # REC2 is also typed as a custom gene: its list inheritance (BIALLELIC) applies
  expect_setequal(bug12_filter("Dominant/De Novo", TRUE), ids(c("DOM1", "BOTH1", passing)))
  expect_setequal(bug12_filter("Homozygous Recessive", TRUE), ids(c("REC1", "BOTH1", "REC2", passing), 2))
  expect_setequal(bug12_filter("X-Linked Recessive", TRUE), ids(c("XL1", passing)))
  expect_setequal(bug12_filter("X-Linked Recessive", TRUE, sex = "female"), ids(c("XL1", passing), 2))
})

test_that("gating without PanelApp lists keeps custom genes", {
  expect_setequal(bug12_filter("Dominant/De Novo", TRUE, panels = ""), ids(c("CUST1", "REC2")))
})

test_that("gating still applies when no listed gene fits the model", {
  # Panel B has only BIALLELIC REC3: gone under Dominant, with or without a custom gene
  expect_setequal(bug12_filter("Dominant/De Novo", TRUE, panels = "Panel B", custom = "CUST1"), ids("CUST1"))
  expect_length(bug12_filter("Dominant/De Novo", TRUE, panels = "Panel B", custom = ""), 0)
})

test_that("gating has no effect with Treat_Negative", {
  off <- bug12_filter("Dominant/De Novo", FALSE, negative = TRUE)
  expect_setequal(off, ids(c("REC3", "OFF1")))
  expect_setequal(bug12_filter("Dominant/De Novo", TRUE, negative = TRUE), off)
})

test_that("Compound Heterozygous gating keeps genes with no list inheritance", {
  dt <- data.table(GENE_SYMBOL = rep(c("BI", "MONO", "CUST", "NOLIST"), each = 2),
                   INHERITANCE = rep(c("BIALLELIC", "MONOALLELIC", "", NA), each = 2),
                   alt_allele_count_1 = 1L, GT_1 = c("1|0", "0|1"))
  ped <- data.frame(kinship = "proband")
  ch <- function(gating) unique(puzzleapp:::apply_compound_het(
    copy(dt), ped, list(inheritance_filter = "Compound Heterozygous", inheritance_panelapp_gene = gating))$GENE_SYMBOL)
  expect_setequal(ch(FALSE), c("BI", "MONO", "CUST", "NOLIST"))
  expect_setequal(ch(TRUE), c("BI", "CUST", "NOLIST"))
})

# =============================================================================
# A filter with no condition must not write into the loaded table. Its
# expression is "(TRUE)", data[TRUE] returns a table that shares its columns
# with data, and filter_dataset() annotates its result by reference (HPO_ID,
# HPO_COUNT): the HPO terms of a Reset Apply leaked into original_data and
# showed on every later Apply.
# =============================================================================

hpo_leak_data <- function() {
  data.table(ID = paste0("v", 1:3), CHROM = "chr1", POS = 1:3, GENE_SYMBOL = c("SCN1A", "TP53", "SCN1A"),
             HPO_ID = NA_character_, HPO_COUNT = 0L, clinvar_override = FALSE)
}

hpo_leak_filter <- function(data, hpo, is_snv) {
  f <- puzzlecore_parse_filter_table(data.table(V1 = "HPO_Terms", V2 = hpo))
  puzzleapp:::filter_dataset(data, if (is_snv) f$snv_filters else f$sv_filters, pedigree = list(),
                             allele_tab = NULL, panel_app_genes = NULL, vep_consequences = NULL,
                             phenotype_data = data.table(hpo_id = "HP:0001250", gene_symbol = "SCN1A"),
                             is_snv = is_snv)
}

for (is_snv in c(TRUE, FALSE)) {
  type <- if (is_snv) "SNV" else "SV"

  test_that(sprintf("%s: a filter with no condition annotates HPO terms on its result only", type), {
    data <- hpo_leak_data()
    out <- hpo_leak_filter(data, "HP:0001250", is_snv)
    expect_identical(out$HPO_ID, c("HP:0001250", NA, "HP:0001250"))
    expect_identical(data$HPO_ID, rep(NA_character_, 3))
    expect_identical(data$HPO_COUNT, rep(0L, 3))
    shared <- vapply(names(data), function(col) identical(address(data[[col]]), address(out[[col]])), logical(1))
    expect_false(any(shared))
  })

  test_that(sprintf("%s: HPO terms of an earlier no-condition filter do not carry over", type), {
    data <- hpo_leak_data()
    hpo_leak_filter(data, "HP:0001250", is_snv)
    out <- hpo_leak_filter(data, "", is_snv)
    expect_true(all(is.na(out$HPO_ID)))
    expect_identical(out$HPO_COUNT, rep(0L, 3))
  })
}
