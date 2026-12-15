library(data.table)

prov_vep_path <- function() {
  system.file("extdata", "db", "vep_consequences", "October_2025",
              "vep_annotations.tsv", package = "puzzleapp")
}

prov_pa <- function() {
  data.table(Entity_Name = c("ZIC3", "NODAL", "TOR1A"), Sources = "Green",
             Level4 = c("Heterotaxy", "Heterotaxy", "Dystonia Superpanel"),
             Model_Of_Inheritance = c("X-LINKED", "", "MONOALLELIC"))
}

# A temp directory removed when the calling test ends.
local_dir <- function(env = parent.frame()) {
  d <- tempfile("prov_")
  dir.create(d)
  do.call(on.exit, list(substitute(unlink(d, recursive = TRUE), list(d = d)), add = TRUE), envir = env)
  d
}

parse_kv <- function(...) {
  kv <- c(...)
  puzzleapp:::puzzlecore_parse_filter_table(data.table(V1 = names(kv), V2 = unname(kv)))
}

# =============================================================================
# Hashing
# =============================================================================

test_that("md5_text matches md5sum of the same lines", {
  expect_identical(puzzleapp:::md5_text("abc"), "0bee89b07a248e27c83fc3d5951213c1")  # md5 of "abc\n"
})

test_that("hash_value ignores name order, element order and repeats, not values", {
  h <- puzzleapp:::hash_value
  expect_identical(h(list(a = c("x", "y"), b = 1)), h(list(b = 1, a = c("y", "x", "x"))))
  expect_false(identical(h(list(a = "x", b = 1)), h(list(a = "x", b = 2))))
  expect_false(identical(h(list(a = "x")), h(list(a = c("x", "y")))))
})

test_that("hash_value leaves out unset entries of named lists, at any depth", {
  h <- puzzleapp:::hash_value
  base <- list(snv = list(a = "x", n = 1), sv = list(b = "y"))
  unset <- list(snv = list(a = "x", n = 1, k = NULL, v = character(0), s = "", e = c("", NA)),
                sv = list(b = "y", k = NULL), extra = list(k = NULL))
  expect_identical(h(base), h(unset))
  # values still count, including FALSE and 0
  expect_false(identical(h(base), h(modifyList(base, list(snv = list(k = 3))))))
  expect_false(identical(h(list(a = "x")), h(list(a = "x", f = FALSE))))
  expect_false(identical(h(list(a = "x")), h(list(a = "x", z = 0))))
  # unnamed lists keep every element: position matters there
  expect_false(identical(h(list("x", NULL)), h(list("x"))))
})

test_that("adding a filter key does not change the resolved hash of filters that do not set it", {
  f <- parse_kv(Inheritance = "Dominant", SNV_REVEL = "0.5", PanelApp_Genes = "Heterotaxy")
  with_key <- function(value) {
    g <- f
    g$snv_filters["new_key"] <- list(value)
    g
  }
  h <- puzzleapp:::resolved_filter_hash
  expect_identical(h(with_key(NULL)), h(f))
  expect_identical(h(with_key(character(0))), h(f))
  expect_false(identical(h(with_key(3L)), h(f)))
})

test_that("rows_key keeps rows together and ignores row and column order", {
  a <- data.frame(s = c("p", "m"), n = c("1", "2"))
  b <- data.frame(n = c("2", "1"), s = c("m", "p"))
  swapped <- data.frame(s = c("p", "m"), n = c("2", "1"))
  expect_identical(puzzleapp:::rows_key(a), puzzleapp:::rows_key(b))
  expect_false(identical(puzzleapp:::rows_key(a), puzzleapp:::rows_key(swapped)))
})

test_that("equivalent filter tables give the same resolved hash", {
  skip_if_not(nzchar(prov_vep_path()), "VEP table not found")
  vc <- puzzlecore_load_vep_consequences(prov_vep_path())
  pa <- prov_pa()
  hash_of <- function(f) puzzleapp:::provenance_filter(f, pa, NULL)$resolved_hash

  # labels, and the deprecated SV gnomAD key
  a <- suppressWarnings(puzzlecore_parse_filter_table(
    data.table(V1 = c("Inheritance", "SNV_Annotation", "PanelApp_Genes", "SV_gnomADv4_AF"),
               V2 = c("Dominant", "Stop gained;Missense variant", "Heterotaxy", "0.01")),
    vep_consequences = vc))
  # VEP terms in another order, keys reordered, current key name
  b <- puzzlecore_parse_filter_table(
    data.table(V1 = c("SV_SVlog_gnomAD_AF", "PanelApp_Genes", "SNV_Annotation", "Inheritance"),
               V2 = c("0.01", "Heterotaxy", paste(rev(a$snv_filters$annotation_filter), collapse = ";"), "Dominant")),
    vep_consequences = vc)
  expect_identical(hash_of(a), hash_of(b))

  c2 <- parse_kv(Inheritance = "Dominant", SNV_Annotation = paste(a$snv_filters$annotation_filter, collapse = ";"),
                 PanelApp_Genes = "Heterotaxy", SV_SVlog_gnomAD_AF = "0.02")
  expect_false(identical(hash_of(a), hash_of(c2)))
})

# =============================================================================
# md5 sidecars and file fingerprints
# =============================================================================

test_that("md5 sidecar round trip, and ignored when stale, foreign or malformed", {
  d <- local_dir()
  f <- file.path(d, "snvs.tsv.gz")
  writeLines("data", f)
  md5 <- puzzleapp:::write_md5_sidecar(f)
  expect_identical(readLines(paste0(f, ".md5")), paste0(md5, "  snvs.tsv.gz"))
  expect_identical(puzzleapp:::read_md5_sidecar(f), list(md5 = md5, source = "sidecar"))

  # file changed after the sidecar was written
  Sys.setFileTime(paste0(f, ".md5"), Sys.time() - 60)
  Sys.setFileTime(f, Sys.time())
  expect_match(puzzleapp:::read_md5_sidecar(f)$source, "older than the file")
  expect_true(is.na(puzzleapp:::read_md5_sidecar(f)$md5))

  writeLines(paste0(md5, "  other.tsv.gz"), paste0(f, ".md5"))
  expect_match(puzzleapp:::read_md5_sidecar(f)$source, "different file")
  writeLines("not an md5", paste0(f, ".md5"))
  expect_match(puzzleapp:::read_md5_sidecar(f)$source, "md5sum format")
  writeLines(toupper(md5), paste0(f, ".md5"))                  # bare hash, any case
  expect_identical(puzzleapp:::read_md5_sidecar(f)$md5, md5)
  unlink(paste0(f, ".md5"))
  expect_identical(puzzleapp:::read_md5_sidecar(f)$source, "none")
})

test_that("file_fingerprint computes md5 or reads the sidecar only", {
  d <- local_dir()
  f <- file.path(d, "x.tsv")
  writeLines("data", f)
  comp <- puzzleapp:::file_fingerprint(f, "compute")
  expect_identical(comp$md5_source, "computed")
  expect_identical(comp$md5, unname(tools::md5sum(f)))
  expect_identical(comp$size, file.size(f))

  side <- puzzleapp:::file_fingerprint(f, "sidecar")
  expect_identical(side$md5_source, "none")                   # never hashes the file itself
  expect_true(is.na(side$md5))
  puzzleapp:::write_md5_sidecar(f)
  expect_identical(puzzleapp:::file_fingerprint(f, "sidecar")$md5, comp$md5)

  expect_null(puzzleapp:::file_fingerprint(NULL))
  expect_null(puzzleapp:::file_fingerprint(""))
  expect_false(puzzleapp:::file_fingerprint(file.path(d, "missing.tsv"))$exists)
})

# =============================================================================
# Inputs, filter and output fingerprints
# =============================================================================

test_that("pedigree_record gives the same table from a list or a data.table", {
  lst <- list(list(sample_id = "B", kinship = "father", status = "unaffected", sex = "male", code = 2, bam = "x.bam"),
              list(sample_id = "A", kinship = "proband", status = "affected", sex = "female", code = 1))
  dt <- data.table(sample_id = c("A", "B"), kinship = c("proband", "father"), status = c("affected", "unaffected"),
                   sex = c("female", "male"), code = c(1, 2), coverage = "")
  a <- puzzleapp:::pedigree_record(lst)
  expect_identical(a, puzzleapp:::pedigree_record(dt))
  expect_identical(a$sample_id, c("A", "B"))
  expect_identical(names(a), puzzleapp:::PEDIGREE_FIELDS)    # bam/coverage are not part of it
})

test_that("provenance_inputs records reference, case data and pedigree", {
  d <- local_dir()
  pa <- file.path(d, "April_2026", "all_panels.tsv"); dir.create(dirname(pa))
  snv <- file.path(d, "snvs.tsv.gz")
  writeLines("pa", pa); writeLines("snv", snv)
  inp <- puzzleapp:::provenance_inputs(
    reference_paths = list(panel_app = pa, vep_consequences = NULL),
    case_paths = list(snvs_tsv = snv, svs_tsv = NULL),
    pedigree = list(list(sample_id = "A", kinship = "proband", status = "affected", sex = "male", code = 1)))
  expect_identical(inp$puzzleapp_version, as.character(utils::packageVersion("puzzleapp")))
  expect_identical(inp$reference$panel_app$md5_source, "computed")
  expect_null(inp$reference$vep_consequences)
  expect_identical(inp$case$snvs_tsv$md5_source, "none")
  expect_null(inp$config)

  line <- puzzleapp:::provenance_inputs_line(inp)
  expect_match(line, "PanelApp April_2026/all_panels.tsv [0-9a-f]{8}")
  expect_match(line, "VEP not loaded", fixed = TRUE)
  expect_match(line, "SNV data [^|]*/snvs.tsv.gz \\(no md5;")
  expect_match(line, "pedigree 1 sample(s)", fixed = TRUE)
})

test_that("provenance_filter records the gene set and allele counts", {
  pa <- prov_pa()
  al <- data.table(sample_id = c("B", "A"), allele_count = c(0, 1))
  f <- parse_kv(Inheritance = "Dominant", PanelApp_Genes = "Heterotaxy", Custom_Genes = "TP53")
  fp <- puzzleapp:::provenance_filter(f, pa, al)
  expect_identical(fp$genes$GENE_SYMBOL, c("NODAL", "TP53", "ZIC3"))
  expect_identical(fp$genes$PANEL_APP[fp$genes$GENE_SYMBOL == "TP53"], "CUSTOM")
  expect_identical(fp$alleles$sample_id, c("A", "B"))

  # the same filter on a snapshot where the list gained a gene
  pa2 <- rbind(pa, data.table(Entity_Name = "CFC1", Sources = "Green", Level4 = "Heterotaxy", Model_Of_Inheritance = ""))
  fp2 <- puzzleapp:::provenance_filter(f, pa2, al)
  expect_identical(fp2$resolved_hash, fp$resolved_hash)
  expect_false(identical(fp2$genes_hash, fp$genes_hash))

  none <- puzzleapp:::provenance_filter(parse_kv(Inheritance = "Dominant"), pa, NULL)
  expect_null(none$genes)
  expect_true(is.na(none$genes_hash))
  expect_null(none$alleles)
  expect_error(puzzleapp:::provenance_filter(parse_kv(PanelApp_Genes = "Fake"), pa, NULL), "'Fake'")
})

test_that("provenance_output hashes IDs regardless of row order", {
  a <- data.table(ID = c("v1", "v2", "v3"))
  b <- data.table(ID = c("v3", "v1", "v2"))
  oa <- puzzleapp:::provenance_output(a, NULL)
  expect_identical(oa$snv, puzzleapp:::provenance_output(b, NULL)$snv)
  expect_identical(oa$snv$n, 3L)
  expect_null(oa$sv)
  expect_false(identical(oa$snv$ids_hash, puzzleapp:::provenance_output(a[1:2], NULL)$snv$ids_hash))

  fp <- puzzleapp:::provenance_filter(parse_kv(PanelApp_Genes = "Heterotaxy"), prov_pa(), NULL)
  line <- puzzleapp:::provenance_result_line(fp, oa)
  expect_match(line, "^\\[provenance\\] filter [0-9a-f]{8} \\| genes 2 [0-9a-f]{8} \\| alleles none \\| output SNV 3 [0-9a-f]{8}, SV none$")
})

# =============================================================================
# run_preprocess() md5 sidecars
# =============================================================================

test_that("update_md5_sidecar replaces or keeps existing sidecars with a warning, and survives failures", {
  d <- local_dir()
  f <- file.path(d, "snvs.tsv.gz")
  sc <- paste0(f, ".md5")
  writeLines("data", f)

  md5 <- expect_silent(puzzleapp:::update_md5_sidecar(f, verbose = FALSE))
  expect_identical(md5, unname(tools::md5sum(f)))
  expect_identical(puzzleapp:::read_md5_sidecar(f)$source, "sidecar")

  # a rerun rewrites the TSV; write = FALSE keeps the old sidecar, which is then ignored
  Sys.setFileTime(sc, Sys.time() - 60)
  writeLines("new data", f)
  expect_message(out <- puzzleapp:::update_md5_sidecar(f, write = FALSE, verbose = FALSE),
                 "Warning: existing md5 sidecar left in place")
  expect_true(is.na(out))
  expect_true(file.exists(sc))
  expect_match(puzzleapp:::read_md5_sidecar(f)$source, "older than the file")
  expect_silent(puzzleapp:::update_md5_sidecar(file.path(d, "no_sidecar.tsv"), write = FALSE))

  # writing replaces it, with a warning even when not verbose
  expect_message(md5 <- puzzleapp:::update_md5_sidecar(f, verbose = FALSE),
                 "Warning: removing existing md5 sidecar")
  expect_identical(puzzleapp:::read_md5_sidecar(f)$md5, unname(tools::md5sum(f)))

  # a directory in the sidecar's place cannot be removed or written over
  unlink(sc)
  dir.create(sc)
  msgs <- capture_messages(out <- puzzleapp:::update_md5_sidecar(f, verbose = FALSE))
  expect_match(msgs, "Wrote .*snvs.tsv.gz, but not its md5 sidecar", all = FALSE)
  expect_true(is.na(out))
  expect_identical(expect_silent(puzzleapp:::file_fingerprint(f, "sidecar"))$md5_source,
                   "ignored sidecar: not a regular file")
})

test_that("run_preprocess writes md5 sidecars next to the TSVs unless write_md5 = FALSE", {
  d <- local_dir()
  cfg <- file.path(d, "config.yaml")
  yaml::write_yaml(list(
    samples = list(
      list(sample_id = "PRB", kinship = "proband", status = "affected", sex = "male", code = 1L),
      list(sample_id = "DAD", kinship = "father", status = "unaffected", sex = "male", code = 2L),
      list(sample_id = "MUM", kinship = "mother", status = "unaffected", sex = "female", code = 3L)
    ),
    paths = list(snvs_vcf = normalizePath(test_path("fixtures", "trio_snv.vcf.gz")),
                 snvs_tsv = file.path(d, "out", "snvs.tsv.gz"),
                 svs_vcf  = normalizePath(test_path("fixtures", "trio_sv.vcf.gz")),
                 svs_tsv  = file.path(d, "out", "svs.tsv"))
  ), cfg)
  quietly <- function(expr) { invisible(capture.output(res <- expr)); res }   # printed output only

  res <- suppressMessages(quietly(run_preprocess(cfg, verbose = FALSE)))
  for (tsv in c(res$snv_path, res$sv_path)) {
    expect_identical(readLines(paste0(tsv, ".md5")), paste0(tools::md5sum(tsv), "  ", basename(tsv)))
  }
  expect_identical(res$snv_md5, unname(tools::md5sum(res$snv_path)))
  expect_identical(puzzleapp:::file_fingerprint(res$sv_path, "sidecar")$md5, res$sv_md5)

  # write_md5 = FALSE: the old sidecars stay, with a warning, and are ignored
  msgs <- capture_messages(res2 <- quietly(run_preprocess(cfg, verbose = FALSE, write_md5 = FALSE)))
  expect_length(grep("existing md5 sidecar left in place", msgs), 2)
  expect_true(all(file.exists(paste0(c(res2$snv_path, res2$sv_path), ".md5"))))
  expect_true(is.na(res2$snv_md5))
  expect_match(puzzleapp:::file_fingerprint(res2$snv_path, "sidecar")$md5_source, "older than the file")

  # writing again replaces both, with a warning each
  msgs <- capture_messages(res3 <- quietly(run_preprocess(cfg, verbose = FALSE)))
  expect_length(grep("removing existing md5 sidecar", msgs), 2)
  expect_identical(puzzleapp:::file_fingerprint(res3$snv_path, "sidecar")$md5, res3$snv_md5)
})

# =============================================================================
# Call-site helpers: log the line, never block loading or filtering
# =============================================================================

test_that("provenance_after_filter returns the record, with the error when fingerprinting fails", {
  f <- parse_kv(PanelApp_Genes = "Heterotaxy")
  out <- data.table(ID = c("v1", "v2"))
  rec <- puzzleapp:::provenance_after_filter("tbl", f, prov_pa(), NULL, out, NULL, source = "filter_tab")
  expect_identical(rec$filter_table, "tbl")
  expect_identical(rec$source, "filter_tab")
  expect_identical(rec$output$snv$n, 2L)
  expect_identical(nrow(rec$filter$genes), 2L)
  expect_null(rec$error)

  # unknown list: provenance_filter() stops, the helper must not
  bad <- expect_no_error(puzzleapp:::provenance_after_filter(NULL, parse_kv(PanelApp_Genes = "Fake"),
                                                             prov_pa(), NULL, out, NULL, source = "filter_tab"))
  expect_null(bad$filter)
  expect_null(bad$output)
  expect_match(bad$error, "'Fake'")
  expect_identical(bad$source, "filter_tab")
})

test_that("provenance_after_load returns the inputs, or NULL when fingerprinting fails", {
  inp <- puzzleapp:::provenance_after_load(list(panel_app = NULL), list(snvs_tsv = NULL), NULL)
  expect_identical(inp$puzzleapp_version, as.character(utils::packageVersion("puzzleapp")))
  expect_null(expect_no_error(puzzleapp:::provenance_after_load(list(panel_app = NULL), list(), pedigree = 42)))
})

# =============================================================================
# Saved sessions: provenance.json
# =============================================================================

# Inputs + filter + output records for a small "case" in directory d, with the
# PanelApp file at <d>/<snapshot>/all_panels.tsv.
session_records <- function(d, pa = prov_pa(), snapshot = "April_2026", alleles = c(PRB = "1")) {
  pa_path <- file.path(d, snapshot, "all_panels.tsv")
  dir.create(dirname(pa_path), showWarnings = FALSE)
  data.table::fwrite(pa, pa_path, sep = "\t")
  snv <- file.path(d, "snvs.tsv")
  if (!file.exists(snv)) writeLines("ID\nv1\nv2", snv)
  inputs <- puzzleapp:::provenance_inputs(
    list(panel_app = pa_path, vep_consequences = NULL, phenotype_data = NULL, svlog_db = NULL),
    list(snvs_tsv = snv, svs_tsv = NULL),
    list(list(sample_id = "PRB", kinship = "proband", status = "affected", sex = "male", code = 1)))
  al <- data.table(sample_id = names(alleles), allele_count = unname(alleles))
  filter <- puzzleapp:::provenance_filter(parse_kv(Inheritance = "Dominant", PanelApp_Genes = "Heterotaxy"), pa, al)
  list(inputs = inputs, filter = filter,
       last_applied = list(source = "filter_tab", filter = filter,
                           output = puzzleapp:::provenance_output(data.table(ID = c("v1", "v2")), NULL)))
}

test_that("session_provenance takes the filter and output from the last Apply", {
  r <- session_records(local_dir())
  p <- puzzleapp:::session_provenance(r$inputs, r$last_applied)
  expect_identical(p$schema_version, 1L)
  expect_identical(p$filter, r$filter)
  expect_identical(p$output$snv$n, 2L)
})

test_that("unapplied_state explains why the table on screen does not belong to the filter, and what to do", {
  r <- session_records(local_dir())
  last <- r$last_applied
  h <- last$filter$resolved_hash
  st <- function(hash, last) puzzleapp:::unapplied_state(hash, last)
  expect_null(st(h, last))
  expect_identical(st(h, NULL), list(
    indicator = "Not applied: the filters have not been applied since the data was loaded.",
    save = "Session not saved: the filters have not been applied since the data was loaded. Click Apply filters, then save."))
  expect_identical(st("other", last), list(
    indicator = "Not applied: the filter settings changed after the last Apply.",
    save = "Session not saved: the filter settings changed after the last Apply. Click Apply filters (or undo the changes), then save."))
  last$source <- "raw_filter_tab"
  expect_identical(st("other", last), list(
    indicator = "Not applied: the variant tables were filtered on the Raw Filter tab, not with these settings.",
    save = "Session not saved: the variant tables were filtered on the Raw Filter tab, and a session saves this tab's settings. Click Apply filters, then save."))
  expect_null(st(h, last))                                         # raw-tab filter the Filter tab can show
  last$source <- "session_load"
  expect_identical(st("other", last), list(
    indicator = "Not applied: the filter settings on screen differ from the loaded session's filter, which was applied.",
    save = paste("Session not saved: the filter settings on screen differ from the loaded session's filter, which was applied.",
                 "Click Apply filters (or load the session again), then save.")))
  expect_null(st(h, last))                                         # restored inputs match the session's filter
  expect_identical(st(h, list(filter = NULL, error = "boom"))$save,
                   "Session not saved: the provenance of the last Apply could not be recorded (boom).")
})

test_that("prepare_session_save declines unless the filter on screen is the last applied one", {
  r <- session_records(local_dir())
  table_on_screen <- data.table(k = c("Inheritance", "PanelApp_Genes"), v = c("Dominant", "Heterotaxy"))
  local_mocked_bindings(capture_filters = function(...) table_on_screen)   # needs a live Shiny session
  store <- new.env()
  store$provenance_inputs <- r$inputs

  store$last_applied <- NULL
  expect_identical(puzzleapp:::prepare_session_save(NULL, NULL, store),
                   list(ok = FALSE, message = "Session not saved: the filters have not been applied since the data was loaded. Click Apply filters, then save."))

  store$last_applied <- r$last_applied
  ok <- puzzleapp:::prepare_session_save(NULL, NULL, store)
  expect_true(ok$ok)
  expect_identical(ok$provenance$output, r$last_applied$output)

  table_on_screen <- data.table(k = c("Inheritance", "PanelApp_Genes"), v = c("Dominant", "Heterotaxy;Dystonia Superpanel"))
  changed <- puzzleapp:::prepare_session_save(NULL, NULL, store)
  expect_identical(changed$message,
                   "Session not saved: the filter settings changed after the last Apply. Click Apply filters (or undo the changes), then save.")

  store$provenance_inputs <- NULL
  table_on_screen <- data.table(k = c("Inheritance", "PanelApp_Genes"), v = c("Dominant", "Heterotaxy"))
  expect_match(puzzleapp:::prepare_session_save(NULL, NULL, store)$message, "provenance of the loaded data")
})

test_that("provenance.json round trip compares as unchanged", {
  d <- local_dir()
  r <- session_records(d)
  sess <- file.path(d, "session"); dir.create(sess)
  puzzleapp:::write_session_provenance(sess, puzzleapp:::session_provenance(r$inputs, r$last_applied))
  saved <- puzzleapp:::read_session_provenance(sess)
  expect_identical(saved$schema_version, 1L)

  cmp <- puzzleapp:::compare_session_provenance(saved, r$inputs, r$filter)
  expect_length(cmp$differences, 0)
  expect_identical(cmp$unchanged, c("software", "reference data", "case data", "pedigree",
                                    "filter settings", "gene set", "allele counts"))
  msg <- puzzleapp:::session_provenance_message("s1", saved, cmp)
  expect_match(msg, "^Session 's1' loaded \\(saved [0-9-]+ [0-9:]+ UTC, puzzleapp [0-9.]+\\): matches the current")
  expect_match(msg, "Applying its filters to compare the result with the saved one.", fixed = TRUE)

  # re-saving without a record removes the old file; old sessions read as NULL
  puzzleapp:::write_session_provenance(sess, NULL)
  expect_null(puzzleapp:::read_session_provenance(sess))
})

test_that("compare_session_provenance names what changed: snapshot, gene set, alleles, version, data", {
  d <- local_dir()
  r <- session_records(d)
  sess <- file.path(d, "session"); dir.create(sess)
  puzzleapp:::write_session_provenance(sess, puzzleapp:::session_provenance(r$inputs, r$last_applied))
  saved <- puzzleapp:::read_session_provenance(sess)
  saved$inputs$puzzleapp_version <- "0.2.4"

  # August: ZIC3 dropped from Heterotaxy, CFC1 added; proband now needs 2 alleles; SNV file rewritten
  pa2 <- rbind(prov_pa()[Entity_Name != "ZIC3"],
               data.table(Entity_Name = "CFC1", Sources = "Green", Level4 = "Heterotaxy", Model_Of_Inheritance = ""))
  Sys.sleep(1.1)
  writeLines("ID\nv1\nv2\nv3", file.path(d, "snvs.tsv"))
  now <- session_records(d, pa = pa2, snapshot = "August_2026", alleles = c(PRB = "2"))
  cmp <- puzzleapp:::compare_session_provenance(saved, now$inputs, now$filter)

  expect_true(paste("puzzleapp 0.2.4 ->", utils::packageVersion("puzzleapp")) %in% cmp$differences)
  expect_true("PanelApp April_2026/all_panels.tsv -> August_2026/all_panels.tsv" %in% cmp$differences)
  expect_true(any(grepl("^SNV data .*/snvs.tsv changed$", cmp$differences)))
  expect_true("gene set: 2 genes -> 2 genes (added CFC1 [Heterotaxy]; removed ZIC3 [Heterotaxy])" %in% cmp$differences)
  expect_true("allele counts: PRB 1 -> 2" %in% cmp$differences)
  expect_identical(cmp$unchanged, c("pedigree", "filter settings"))

  # the filter cannot be evaluated now (e.g. a list missing from the snapshot)
  cmp2 <- puzzleapp:::compare_session_provenance(saved, now$inputs, NULL, "PanelApp list(s) not found")
  expect_true("filter could not be evaluated now (PanelApp list(s) not found)" %in% cmp2$differences)
  msg <- puzzleapp:::session_provenance_message("s1", saved, cmp)
  expect_match(msg, ": differs now: puzzleapp 0.2.4 -> ")
  expect_match(msg, "Unchanged: pedigree, filter settings.", fixed = TRUE)
})

test_that("compare_session_output tells same, different counts and different variants apart", {
  out <- function(ids) puzzleapp:::provenance_output(data.table(ID = ids), data.table(ID = "s1"))
  saved <- out(c("v1", "v2"))
  expect_identical(puzzleapp:::compare_session_output(saved, out(c("v2", "v1"))),
                   list(same = TRUE, message = "reproduces the saved result exactly (2 SNVs, 1 SVs)."))
  expect_identical(puzzleapp:::compare_session_output(saved, out("v1"))$message,
                   "differs from the saved result: SNVs 2 -> 1; 1 SVs.")
  expect_identical(puzzleapp:::compare_session_output(saved, out(c("v1", "v3")))$message,
                   "differs from the saved result: SNVs 2 -> 2 (different variants); 1 SVs.")
})

# =============================================================================
# The session-load box: one notification, completed by the load's own Apply
# =============================================================================

# Shiny is not running: record what each show_session_note() call would show
local_session_notes <- function(r, fingerprint_error = function() NULL, env = parent.frame()) {
  notes <- new.env()
  notes$all <- list()
  local_mocked_bindings(
    show_session_note = function(msg, warning, id = puzzleapp:::SESSION_LOAD_NOTE_ID, duration = 15, update = FALSE) {
      notes$all[[length(notes$all) + 1]] <- list(msg = msg, warning = warning, id = id, update = update)
      invisible(NULL)
    },
    session_filter_fingerprint = function(...) {
      if (!is.null(fingerprint_error())) stop(fingerprint_error())
      r$filter
    },
    .env = env)
  notes
}

save_test_session <- function(d, name, r, version = NULL) {
  dir <- file.path(d, name); dir.create(dir)
  p <- puzzleapp:::session_provenance(r$inputs, r$last_applied)
  if (!is.null(version)) p$inputs$puzzleapp_version <- version
  puzzleapp:::write_session_provenance(dir, p)
  dir
}

test_that("a session load shows one box, which the next Apply of its filters completes", {
  d <- local_dir()
  r <- session_records(d)
  notes <- local_session_notes(r)
  store <- new.env()
  store$provenance_inputs <- r$inputs

  puzzleapp:::notify_session_provenance("s1", save_test_session(d, "s1", r), store)
  expect_length(notes$all, 1)
  expect_match(notes$all[[1]]$msg, paste0("^Session 's1' loaded \\(saved .*\\): matches the current software, databases, data and filter\\.",
                                          " Applying its filters to compare the result with the saved one\\.$"))
  expect_false(notes$all[[1]]$warning)

  # the load's Apply used other settings (custom allele counts not restored yet): said once
  store$last_applied <- utils::modifyList(r$last_applied, list(filter = list(resolved_hash = "other")))
  puzzleapp:::notify_session_output(store)
  puzzleapp:::notify_session_output(store)
  expect_length(notes$all, 2)
  expect_match(notes$all[[2]]$msg, "Not compared with the saved result yet: the last Apply used other filter settings.", fixed = TRUE)
  expect_true(notes$all[[2]]$warning)

  # an Apply of the session's filters: the same box gets the result
  store$last_applied <- r$last_applied
  puzzleapp:::notify_session_output(store)
  expect_length(notes$all, 3)
  expect_match(notes$all[[3]]$msg, "^Session 's1' loaded .* Applied: reproduces the saved result exactly \\(2 SNVs\\)\\.$")
  expect_false(notes$all[[3]]$warning)
  expect_identical(unique(vapply(notes$all, `[[`, "", "id")), puzzleapp:::SESSION_LOAD_NOTE_ID)
  # the Messages list keeps one entry per load: the load adds it, the later stages update it
  expect_identical(vapply(notes$all, `[[`, TRUE, "update"), c(FALSE, TRUE, TRUE))
  expect_null(store$session_check)
  puzzleapp:::notify_session_output(store)  # compared once
  expect_length(notes$all, 3)
})

test_that("the load box stays open when anything differs, and says when there is nothing to compare", {
  d <- local_dir()
  r <- session_records(d)
  err <- NULL
  notes <- local_session_notes(r, fingerprint_error = function() err)
  store <- new.env()
  store$provenance_inputs <- r$inputs

  # the software differs, the result is the same: open until closed, with the result
  puzzleapp:::notify_session_provenance("s1", save_test_session(d, "s1", r, version = "0.2.4"), store)
  expect_match(notes$all[[1]]$msg, "differs now: puzzleapp 0.2.4 -> ", fixed = TRUE)
  expect_true(notes$all[[1]]$warning)
  store$last_applied <- r$last_applied
  puzzleapp:::notify_session_output(store)
  expect_match(notes$all[[2]]$msg, "Applied: reproduces the saved result exactly", fixed = TRUE)
  expect_true(notes$all[[2]]$warning)

  # the session's filter cannot be evaluated now: no comparison is promised or armed
  err <- "PanelApp list(s) not found"
  puzzleapp:::notify_session_provenance("s2", save_test_session(d, "s2", r), store)
  expect_match(notes$all[[3]]$msg, "filter could not be evaluated now (PanelApp list(s) not found)", fixed = TRUE)
  expect_match(notes$all[[3]]$msg, "The result cannot be compared with the saved one.$")
  expect_null(store$session_check)

  # saved before provenance
  dir.create(file.path(d, "old"))
  puzzleapp:::notify_session_provenance("old", file.path(d, "old"), store)
  expect_identical(notes$all[[4]]$msg, "Session 'old' loaded. No provenance recorded.")
  expect_false(notes$all[[4]]$warning)
})

test_that("session_filled_settings names the left-out settings whose Reset all value changes the filter", {
  # a toy parser: only a and b are filter settings; c reads the same set or unset
  parse <- function(p) list(snv_filters = list(a = p$a, b = p$b), sv_filters = list())
  reset <- list(Label = "Reset", a = "", b = "0", c = "FALSE", d = "")
  applied <- function(file) puzzleapp:::resolved_filter_hash(parse(utils::modifyList(reset, file)))
  f <- function(file) puzzleapp:::session_filled_settings(file, reset, parse, applied(file))
  expect_identical(f(list(a = "1")), "b")
  expect_identical(f(list(a = "1", b = "0.5")), character(0))   # sets every setting that matters
  expect_identical(f(reset), character(0))                       # a complete file
  expect_identical(puzzleapp:::filled_settings_note(character(0)), "")
  expect_identical(puzzleapp:::filled_settings_note(c("SNV_REVEL", "SNV_gnomADv4_AF")),
                   paste(" Its filters.tsv does not set SNV_REVEL, SNV_gnomADv4_AF: the screen and this load's Apply",
                         "use Reset all's values for them, where run_pipeline() would leave them unset."))
})

test_that("the load box names a partial filters.tsv, and compares the result of the filter the load applied", {
  d <- local_dir()
  r <- session_records(d)
  notes <- local_session_notes(r)
  store <- new.env()
  store$provenance_inputs <- r$inputs
  note <- puzzleapp:::filled_settings_note(c("SNV_gnomADv4_AF", "SNV_REVEL"))

  puzzleapp:::notify_session_provenance("s1", save_test_session(d, "s1", r), store, applied_hash = "applied", note = note)
  expect_match(notes$all[[1]]$msg, paste0("data and filter.", note, " Applying its filters"), fixed = TRUE)
  expect_true(notes$all[[1]]$warning)
  expect_identical(store$session_check$resolved_hash, "applied")

  # the load's Apply of that filter completes the check; the note stays in the box
  store$last_applied <- utils::modifyList(r$last_applied, list(filter = list(resolved_hash = "applied")))
  puzzleapp:::notify_session_output(store)
  expect_match(notes$all[[2]]$msg, paste0(note, " Applied: reproduces the saved result exactly"), fixed = TRUE)
  expect_true(notes$all[[2]]$warning)

  # without provenance the note still shows
  dir.create(file.path(d, "old"))
  puzzleapp:::notify_session_provenance("old", file.path(d, "old"), store, note = note)
  expect_identical(notes$all[[3]]$msg, paste0("Session 'old' loaded. No provenance recorded.", note))
  expect_true(notes$all[[3]]$warning)
})

# =============================================================================
# save_session_data(): a session is exactly SESSION_FILES, saved all or nothing
# =============================================================================

test_that("save_session_data writes all four files, replaces a session whole, and keeps it on failure", {
  # capture_filters() and notify() need a live Shiny session
  local_mocked_bindings(capture_filters = function(...) data.table(k = "Inheritance", v = ""))
  notified <- character(0)
  local_mocked_bindings(notify = function(ui, ...) { notified <<- c(notified, ui); invisible(NULL) })
  d <- local_dir()
  flagged <- data.table(ID = c("v1", "v2"), PRIORITY = c(1, 0), NOTES = c("", "check"))
  save <- function(name, snv = flagged, provenance = list(schema_version = 1L)) {
    capture.output(res <- puzzleapp:::save_session_data(NULL, name, d, snv, NULL, character(0), NULL, FALSE,
                                                        provenance = provenance))
    res
  }
  read_flags <- function(name) data.table::fread(file.path(d, name, "flagged_rows_snvs_data.tsv"))

  expect_true(save("s1"))
  expect_setequal(list.files(file.path(d, "s1")), puzzleapp:::SESSION_FILES)
  expect_identical(read_flags("s1")$ID, c("v1", "v2"))
  expect_identical(readLines(file.path(d, "s1", "flagged_rows_svs_data.tsv")), "ID\tCHROM\tPOS\tREF\tALT\tPRIORITY\tNOTES")  # no SV data: header only

  # re-saving without flags replaces them: no stale flags from the first save
  expect_true(save("s1", snv = flagged[0]))
  expect_identical(nrow(read_flags("s1")), 0L)

  # a failed write leaves the previous version whole and no temporary folders
  expect_true(save("s1"))
  local_mocked_bindings(write_session_provenance = function(...) stop("disk full"))
  expect_false(save("s1"))
  expect_true(any(grepl("^Session not saved: disk full", notified)))
  expect_setequal(list.files(file.path(d, "s1")), puzzleapp:::SESSION_FILES)
  expect_identical(read_flags("s1")$ID, c("v1", "v2"))
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "s1")

  # never saved without provenance, or under a name that is not a plain folder name
  expect_false(save("s2", provenance = NULL))
  for (bad in c("", " ", ".", "..", ".hidden", "a/b", "a\\b")) expect_false(save(bad))
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "s1")
})
