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
