library(testthat)
library(data.table)

# =============================================================================
# BUG-14: saved flags (PRIORITY / NOTES) land on the wrong rows, or on none,
# after a sample is re-preprocessed. An SNV ID is CHROM_POS_<row in the VCF>,
# so when records are added, removed or reordered (re-calling) a variant gets
# another ID, and an ID can now name a different variant at the same position.
# Flags are now saved with CHROM/POS/REF/ALT and put back by the variant; the
# ID only breaks a tie between rows with the same variant. Files from older
# versions (ID only) are still placed by ID.
# =============================================================================

quiet <- function(expr) { invisible(capture.output(res <- expr)); res }

local_dir <- function(env = parent.frame()) {
  d <- tempfile("flags_")
  dir.create(d)
  do.call(on.exit, list(substitute(unlink(d, recursive = TRUE), list(d = d)), add = TRUE), envir = env)
  d
}

write_tsv <- function(dt, path) {
  fwrite(dt, path, sep = "\t", quote = FALSE)
  path
}

# Variant table as the app holds it: no flags yet
variants <- function(ID, CHROM, POS, REF, ALT) {
  data.table(ID = ID, CHROM = CHROM, POS = as.integer(POS), REF = REF, ALT = ALT,
             PRIORITY = 0L, NOTES = NA_character_, PRIORITYFlag = NA)
}

flag_rows <- function(...) {
  rbindlist(list(...), use.names = TRUE, fill = TRUE)[, puzzleapp:::FLAG_FILE_COLS, with = FALSE]
}
flag <- function(ID, CHROM = NA_character_, POS = NA_integer_, REF = NA_character_, ALT = NA_character_,
                 PRIORITY = 1, NOTES = "") {
  data.table(ID = ID, CHROM = CHROM, POS = as.integer(POS), REF = REF, ALT = ALT,
             PRIORITY = PRIORITY, NOTES = NOTES)
}

# =============================================================================
# Saving: each flag with its variant, then the flags kept from the loaded session
# =============================================================================

test_that("flagged_rows_table saves each flag with its variant, then the carried flags", {
  dt <- variants(c("chr1_100_1", "chr1_200_2", "chr1_300_3"), "chr1", c(100, 200, 300),
                 c("C", "T", "A"), c("CA", "TG", "G"))
  dt[2, `:=`(PRIORITY = 3L, NOTES = "check")]
  dt[3, NOTES := "artefact?"]
  out <- puzzleapp:::flagged_rows_table(dt)
  expect_identical(names(out), c("ID", "CHROM", "POS", "REF", "ALT", "PRIORITY", "NOTES"))
  expect_identical(out$ID, c("chr1_200_2", "chr1_300_3"))
  expect_identical(out$ALT, c("TG", "G"))
  expect_identical(out$POS, c(200L, 300L))

  carried <- flag_rows(flag("old_id", NOTES = "from an older version"),
                       flag("chr1_900_9", "chr1", 900, "G", "A", PRIORITY = 2))
  out <- puzzleapp:::flagged_rows_table(dt, carried)
  expect_identical(out$ID, c("chr1_200_2", "chr1_300_3", "old_id", "chr1_900_9"))
  expect_true(is.na(out$CHROM[3]))

  # no data, or data without flags: header only, same columns
  expect_identical(names(puzzleapp:::flagged_rows_table(NULL)), names(out))
  expect_identical(nrow(puzzleapp:::flagged_rows_table(dt[1])), 0L)
})

test_that("read_flagged_rows reads files from older versions and keeps CHROM and alleles as text", {
  d <- local_dir()
  old <- file.path(d, "old.tsv")
  writeLines(c("ID\tPRIORITY\tNOTES", "chr1_200_2\t3\tcheck", "chr1_300_3\t0\t"), old)
  f <- puzzleapp:::read_flagged_rows(old)
  expect_identical(names(f), puzzleapp:::FLAG_FILE_COLS)
  expect_true(all(is.na(f$CHROM)) && all(is.na(f$POS)))
  expect_identical(f$PRIORITY, c(3, 0))
  expect_identical(f$NOTES, c("check", ""))

  new <- write_tsv(data.table(ID = c("1_100_1", "x"), CHROM = c("1", ""), POS = c(100L, NA),
                              REF = c("T", ""), ALT = c("F", ""), PRIORITY = c(1, 2), NOTES = c("", "kept")),
                   file.path(d, "new.tsv"))
  f <- puzzleapp:::read_flagged_rows(new)
  expect_identical(f$CHROM, c("1", NA))   # not read as a number
  expect_identical(f$REF, c("T", NA))     # not read as TRUE
  expect_identical(f$ALT, c("F", NA))
  expect_identical(f$POS, c(100L, NA))

  expect_null(puzzleapp:::read_flagged_rows(file.path(d, "missing.tsv")))
  writeLines("ID\tCHROM\tPOS\tREF\tALT\tPRIORITY\tNOTES", file.path(d, "empty.tsv"))
  expect_identical(nrow(puzzleapp:::read_flagged_rows(file.path(d, "empty.tsv"))), 0L)
})

# =============================================================================
# Placing: by variant; ID only breaks ties; legacy rows by ID; never guessed
# =============================================================================

test_that("place_flags places by variant, breaks ties by ID, and reports what it cannot place", {
  dt <- variants(c("chr1_100_1", "chr1_100_2", "chr1_200_3", "chr1_200_4", "chr1_300_5"), "chr1",
                 c(100, 100, 200, 200, 300), c("C", "C", "T", "T", "A"), c("CA", "CAAAA", "TG", "TG", "G"))
  flags <- flag_rows(
    flag("chr1_100_1", "chr1", 100, "C", "CAAAA"),  # stale ID: the variant decides (row 2)
    flag("chr1_200_4", "chr1", 200, "T", "TG"),     # two rows with the variant: the ID picks row 4
    flag("chr1_200_9", "chr1", 200, "T", "TG"),     # two rows, neither has the ID
    flag("chr1_400_6", "chr1", 400, "A", "T"),      # variant gone
    flag("chr1_300_5"),                             # legacy row: by ID
    flag("chr1_999_9"),                             # legacy row, ID gone
    flag("chr1_300_5", "chr1", 300, "A", "G")       # row 5 already has a flag
  )
  p <- puzzleapp:::place_flags(dt, flags)
  expect_identical(p$data_row, c(2L, 4L, NA, NA, 5L, NA, NA))
  expect_identical(p$how, c("variant", "variant+ID", "ambiguous", "not found", "ID", "not found", "same row"))
  expect_identical(p$candidates[3], "chr1_200_3, chr1_200_4")
  expect_identical(p$candidates[2], "chr1_200_3, chr1_200_4")
  expect_identical(puzzleapp:::unplaced_flags(p)$ID, c("chr1_200_9", "chr1_400_6", "chr1_999_9", "chr1_300_5"))

  # a flag whose variant is gone never falls back to its ID, even if the ID now exists
  p <- puzzleapp:::place_flags(dt, flag_rows(flag("chr1_100_1", "chr1", 100, "C", "CT")))
  expect_identical(p$how, "not found")

  expect_identical(nrow(puzzleapp:::place_flags(dt, puzzleapp:::empty_flag_table())), 0L)
})

test_that("a flag saved with a missing allele is placed by its variant, never by ID", {
  # an SV whose ALT was missing ("." in the TSV): the flag file has CHROM and POS, ALT empty
  dt <- variants(c("s1", "s2"), "chr1", c(10, 20), c("N", "N"), c(NA, "<DEL>"))
  dt[1, NOTES := "x"]
  path <- write_tsv(puzzleapp:::flagged_rows_table(dt), file.path(local_dir(), "f.tsv"))
  flags <- puzzleapp:::read_flagged_rows(path)
  expect_identical(flags$ALT, NA_character_)

  dt2 <- variants(c("t1", "s1"), "chr1", c(10, 20), c("N", "N"), c(NA, "<DEL>"))  # s1 now names the other SV
  p <- puzzleapp:::place_flags(dt2, flags)
  expect_identical(p$data_row, 1L)
  expect_identical(p$how, "variant")
  dt3 <- variants(c("s1", "s2"), "chr1", c(10, 20), c("N", "N"), c("<INS>", "<DEL>"))  # the allele is known now
  expect_identical(puzzleapp:::place_flags(dt3, flags)$how, "not found")
})

test_that("place_flags matches CHROM written as a number, and missing IDs never match", {
  dt <- variants(c("1_100_1", NA), c("1", "2"), c(100, 200), c("T", "A"), c("C", "G"))
  dt[, CHROM := c(1L, 2L)]  # fread reads b37-style chromosome names as integers
  p <- puzzleapp:::place_flags(dt, flag_rows(flag("1_100_1", "1", 100, "T", "C"), flag(NA_character_)))
  expect_identical(p$data_row, c(1L, NA))
  expect_identical(p$how, c("variant", "not found"))
})

test_that("update_flagged_rows clears old flags and puts the saved ones back, by reference", {
  d <- local_dir()
  dt <- variants(c("chr1_100_1", "chr1_200_2"), "chr1", c(100, 200), c("C", "T"), c("CA", "TG"))
  dt[1, `:=`(PRIORITY = 5L, NOTES = "stale")]
  path <- write_tsv(flag_rows(flag("chr1_200_2", "chr1", 200, "T", "TG", PRIORITY = -1, NOTES = "artefact")),
                    file.path(d, "f.tsv"))
  p <- puzzleapp:::update_flagged_rows(dt, path)
  expect_identical(dt$PRIORITY, c(0L, -1L))
  expect_identical(dt$NOTES, c(NA, "artefact"))
  expect_identical(dt$PRIORITYFlag, c(NA, FALSE))
  expect_identical(p$how, "variant")
})

# =============================================================================
# The failure in the card, end to end: preprocess, load, flag, save,
# re-preprocess a VCF with records added, removed and reordered, load again
# =============================================================================

snv_fixture <- test_path("fixtures", "trio_snv.vcf.gz")
fixture_lines <- readLines(gzfile(snv_fixture))
vcf_header <- fixture_lines[startsWith(fixture_lines, "#")]
template <- strsplit(fixture_lines[!startsWith(fixture_lines, "#")][1], "\t", fixed = TRUE)[[1]]
trio <- data.table(sample_id = c("PRB", "DAD", "MUM"), kinship = c("proband", "father", "mother"), code = 1:3)

record <- function(pos, ref, alt, qual = "10") {
  r <- template
  r[c(2, 4, 5, 6)] <- c(pos, ref, alt, qual)
  paste(r, collapse = "\t")
}

# VCF -> TSV -> the table the app holds (puzzlecore_read_variant_tsv())
preprocess_and_load <- function(records, dir, name) {
  vcf <- file.path(dir, paste0(name, ".vcf.gz"))
  con <- gzfile(vcf, "w"); writeLines(c(vcf_header, records), con); close(con)
  tsv <- write_tsv(quiet(puzzleapp::process_snv_data(vcf, trio)), file.path(dir, paste0(name, ".tsv")))
  quiet(puzzleapp:::puzzlecore_read_variant_tsv(tsv, nthreads = 1, snv = TRUE))
}

row_of <- function(dt, pos, alt, qual = NULL) {
  hit <- dt$POS == pos & dt$ALT == alt
  if (!is.null(qual)) hit <- hit & dt$QUAL == qual
  which(hit)
}

test_that("BUG-14: flags follow their variants when the VCF records change between preprocessing runs", {
  d <- local_dir()
  first <- c(record(1000, "G", "A"),            # removed by the re-call
             record(2000, "C", "CA"),
             record(2000, "C", "CAAAA"),
             record(3000, "T", "TG", "5"),       # the same allele twice (cf. HG002 chr1:3825053)
             record(3000, "T", "TG", "9"),
             record(4000, "A", "T"))
  a <- preprocess_and_load(first, d, "first")
  expect_identical(a$ID[row_of(a, 2000, "CA")], "chr1_2000_2")

  a[row_of(a, 1000, "A"), `:=`(PRIORITY = 1L, NOTES = "gone after the re-call")]
  a[row_of(a, 2000, "CA"), `:=`(PRIORITY = 3L, NOTES = "het C>CA, check")]
  a[row_of(a, 3000, "TG", 9), `:=`(PRIORITY = 2L, NOTES = "second copy")]
  a[row_of(a, 4000, "T"), `:=`(PRIORITY = -1L, NOTES = "artefact")]
  saved <- write_tsv(puzzleapp:::flagged_rows_table(a), file.path(d, "flags.tsv"))
  legacy <- write_tsv(puzzleapp:::flagged_rows_table(a)[, .(ID, PRIORITY, NOTES)], file.path(d, "flags_legacy.tsv"))

  # re-call: one record added upstream, one removed, the two alleles at 2000 swapped
  second <- c(record(500, "A", "G"), first[3], first[2], first[4:6])
  b <- preprocess_and_load(second, d, "second")
  expect_identical(b$ID[row_of(b, 2000, "CAAAA")], "chr1_2000_2")  # the old ID of C>CA now names C>CAAAA

  p <- puzzleapp:::update_flagged_rows(b, saved)
  expect_identical(b$NOTES[row_of(b, 2000, "CA")], "het C>CA, check")
  expect_identical(b$PRIORITY[row_of(b, 2000, "CA")], 3L)
  expect_true(is.na(b$NOTES[row_of(b, 2000, "CAAAA")]))
  expect_identical(b$NOTES[row_of(b, 3000, "TG", 9)], "second copy")
  expect_true(is.na(b$NOTES[row_of(b, 3000, "TG", 5)]))
  expect_identical(b$NOTES[row_of(b, 4000, "T")], "artefact")
  expect_identical(sort(p$how), sort(c("not found", "variant", "variant+ID", "variant")))
  expect_identical(puzzleapp:::unplaced_flags(p)$NOTES, "gone after the re-call")

  # the same flags in an old ID-only file: placed by ID, the C>CA note lands on
  # C>CAAAA (what users saw); the load report warns about exactly this
  p_old <- puzzleapp:::update_flagged_rows(b, legacy)
  expect_identical(b$NOTES[row_of(b, 2000, "CAAAA")], "het C>CA, check")
  expect_true(all(p_old$how %in% c("ID", "not found")))
  report <- puzzleapp:::flag_placement_report("s1", list(SNV = p_old), list(SNV = "changed"))
  expect_match(report$message, "may be on the wrong rows", fixed = TRUE)
})

# =============================================================================
# Load report
# =============================================================================

test_that("flag_placement_report counts outcomes and cautions only about ID placement on changed data", {
  placed <- function(how) data.table(ID = paste0("id", seq_along(how)), CHROM = ifelse(how == "ID", NA, "chr1"),
                                     POS = 100L, REF = "C", ALT = "CA", PRIORITY = 1, NOTES = "n",
                                     data_row = ifelse(how %in% c("variant", "variant+ID", "ID"), 1L, NA_integer_),
                                     how = how, candidates = ifelse(how %in% c("ambiguous", "variant+ID"), "a, b", NA_character_))
  r <- puzzleapp:::flag_placement_report("s1", list(SNV = placed("variant"), SV = placed(c("variant", "variant"))))
  expect_identical(r$message, "Session 's1' flags: SNVs 1 placed; SVs 2 placed.")
  expect_false(r$warning)
  expect_length(r$details, 0)

  # a variant on several rows, the saved ID picked one: exact only on the data it was saved with
  ties <- list(SNV = placed(c("variant", "variant+ID")))
  r <- puzzleapp:::flag_placement_report("s1", ties, list(SNV = "unchanged"))
  expect_identical(r$message, "Session 's1' flags: SNVs 2 placed (1 by ID among rows with the same variant).")
  expect_false(r$warning)
  expect_identical(r$details, "[filtServer] Session 's1': SNV flag placed on id2 by its ID; rows with the variant: a, b")
  r <- puzzleapp:::flag_placement_report("s1", ties, list(SNV = "changed"))
  expect_match(r$message, "may be on the wrong rows if the variants were re-called (the SNV data changed since it was saved): check them.", fixed = TRUE)
  expect_no_match(r$message, "Saving the session records", fixed = TRUE)  # already saved with their variants
  expect_true(r$warning)

  r <- puzzleapp:::flag_placement_report("s1", list(SNV = placed(c("variant", "not found", "ambiguous"))))
  expect_true(r$warning)
  expect_match(r$message, "SNVs 1 placed, 1 not found, 1 ambiguous (several rows have the variant).", fixed = TRUE)
  expect_match(r$message, "The 2 flag(s) that could not be placed are listed in the log and kept: saving the session writes them back.", fixed = TRUE)
  expect_length(r$details, 2)
  expect_match(r$details[1], "ID id2, chr1:100 C>CA, PRIORITY 1, with notes$")
  expect_match(r$details[2], "rows with the variant: a, b", fixed = TRUE)
  expect_no_match(r$details, "'n'", fixed = TRUE)  # the notes text stays out of the log

  # legacy rows placed by ID: no caution when the data file is the one the session was saved with
  r <- puzzleapp:::flag_placement_report("s1", list(SNV = placed(c("ID", "ID"))), list(SNV = "unchanged"))
  expect_identical(r$message, "Session 's1' flags: SNVs 2 placed (2 by ID: saved by an older version).")
  expect_false(r$warning)
  r <- puzzleapp:::flag_placement_report("s1", list(SNV = placed("ID")), list(SNV = "changed"))
  expect_match(r$message, "(the SNV data changed since it was saved): check them. Saving the session records each flag's variant.", fixed = TRUE)
  expect_true(r$warning)
  r <- puzzleapp:::flag_placement_report("s1", list(SV = placed("ID")))
  expect_match(r$message, "(the SV data could not be compared with the one the session was saved with)", fixed = TRUE)

  expect_null(puzzleapp:::flag_placement_report("s1", list(SNV = placed(character(0)), SV = NULL)))
})

test_that("case_file_status compares the case file recorded in the session's provenance", {
  fp <- function(size) list(path = "/x/sub.tsv", exists = TRUE, size = size, mtime = "2026-12-01 10:00:00", md5 = NA)
  saved <- list(inputs = list(case = list(snvs_tsv = fp(10))))
  expect_identical(puzzleapp:::case_file_status(saved, list(case = list(snvs_tsv = fp(10))), "snvs_tsv"), "unchanged")
  expect_identical(puzzleapp:::case_file_status(saved, list(case = list(snvs_tsv = fp(11))), "snvs_tsv"), "changed")
  expect_identical(puzzleapp:::case_file_status(NULL, list(case = list(snvs_tsv = fp(10))), "snvs_tsv"), "unknown")
  expect_identical(puzzleapp:::case_file_status(saved, NULL, "snvs_tsv"), "unknown")
  expect_identical(puzzleapp:::case_file_status(saved, list(case = list(snvs_tsv = fp(10))), "svs_tsv"), "unknown")
})

# =============================================================================
# Sessions: overwrite warning count, write-back of flags that could not be placed
# =============================================================================

test_that("legacy_flag_count counts flags only in files saved without the variant columns", {
  d <- local_dir()
  expect_identical(puzzleapp:::legacy_flag_count(file.path(d, "none")), 0L)
  writeLines(c("ID\tPRIORITY\tNOTES", "a\t1\t", "b\t0\tx"), file.path(d, "flagged_rows_snvs_data.tsv"))
  writeLines("ID\tPRIORITY\tNOTES", file.path(d, "flagged_rows_svs_data.tsv"))
  expect_identical(puzzleapp:::legacy_flag_count(d), 2L)
  writeLines("ID\tPRIORITY\tNOTES", file.path(d, "flagged_rows_snvs_data.tsv"))
  expect_identical(puzzleapp:::legacy_flag_count(d), 0L)  # an old session without flags: nothing to warn about
  write_tsv(flag_rows(flag("old_id")), file.path(d, "flagged_rows_snvs_data.tsv"))
  expect_identical(puzzleapp:::legacy_flag_count(d), 0L)  # new format, even with a legacy row written back
})

test_that("overwrite_session_prompt says what replaces the old session's flags", {
  prompt <- puzzleapp:::overwrite_session_prompt
  head <- "Session 'old' was saved by an older version of puzzleapp, which recorded its 3 flag(s) by row ID only."
  keep <- "Cancel and save under a new name to keep 'old'."

  # another session loaded, saved under the old session's name
  expect_identical(prompt("old", 3L, "new", n_on_rows = 2L, n_kept = 2L), c(
    paste(head, "Saving replaces it with what is on screen now (loaded from session 'new'): 2 flag(s) on rows,",
          "each saved with its variant (CHROM, POS, REF, ALT), and 2 kept that could not be placed."),
    keep))
  expect_match(prompt("old", 3L, "new", n_on_rows = 0L, n_kept = 1L)[1], "\\(loaded from session 'new'\\): 1 kept that could not be placed\\.$")

  # the session itself: the caution about its flags placed by ID
  same <- prompt("old", 3L, "old", n_on_rows = 3L)
  expect_identical(same[1], paste(head, "Saving replaces them with the 3 flag(s) on the rows now, each saved with its variant (CHROM, POS, REF, ALT)."))
  expect_match(same[2], "^If the variants were re-called since that session was saved, flags placed by ID may be on the wrong rows\\.")
  expect_match(prompt("old", 3L, "old", n_on_rows = 0L)[1], "Saving replaces them with no flags\\.$")

  # no session loaded since Load Data
  expect_identical(prompt("old", 3L, NULL, n_on_rows = 1L), c(
    paste(head, "Saving replaces it with what is on screen now: the filters and 1 flag(s) on rows,",
          "each saved with its variant (CHROM, POS, REF, ALT)."),
    keep))
  expect_match(prompt("old", 3L)[1], "the filters and no flags\\.$")
  expect_false(any(grepl("re-called", c(prompt("old", 3L, "new"), prompt("old", 3L)))))
})

test_that("notify_session_flags shows the report in its own box and removes a stale one", {
  shown <- list(); removed <- character(0)
  local_mocked_bindings(
    show_session_note = function(msg, warning = FALSE, id = NULL, duration = 15) shown[[length(shown) + 1]] <<- list(msg = msg, warning = warning, id = id),
    removeNotification = function(id, ...) removed <<- c(removed, id))
  d <- local_dir()  # no provenance.json: the SNV data cannot be compared
  dt <- variants("chr1_100_1", "chr1", 100, "C", "CA")
  placed <- list(SNV = puzzleapp:::place_flags(dt, flag_rows(flag("chr1_100_1"))), SV = NULL)

  quiet(puzzleapp:::notify_session_flags("s1", d, placed, list(provenance_inputs = NULL)))
  expect_length(shown, 1)
  expect_identical(shown[[1]]$id, puzzleapp:::SESSION_FLAGS_NOTE_ID)
  expect_false(identical(shown[[1]]$id, puzzleapp:::SESSION_LOAD_NOTE_ID))  # not over the load box
  expect_true(shown[[1]]$warning)
  expect_match(shown[[1]]$msg, "SNVs 1 placed (1 by ID: saved by an older version)", fixed = TRUE)
  expect_length(removed, 0)

  # a session without flags: the box of an earlier load goes
  quiet(puzzleapp:::notify_session_flags("s2", d, list(SNV = NULL, SV = NULL), list(provenance_inputs = NULL)))
  expect_length(shown, 1)
  expect_identical(removed, puzzleapp:::SESSION_FLAGS_NOTE_ID)
})

test_that("flags that could not be placed are written back on save and stay unplaced on the next load", {
  local_mocked_bindings(capture_filters = function(...) data.table(k = "Inheritance", v = ""))
  local_mocked_bindings(showNotification = function(...) invisible(NULL))
  d <- local_dir()
  dt <- variants(c("chr1_100_1", "chr1_200_2"), "chr1", c(100, 200), c("C", "T"), c("CA", "TG"))
  sv <- variants(character(0), character(0), integer(0), character(0), character(0))
  dir.create(file.path(d, "s1"))
  writeLines("Inheritance\t", file.path(d, "s1", "filters.tsv"))
  write_tsv(flag_rows(flag("chr1_200_9", "chr1", 200, "T", "TG", NOTES = "placed"),
                      flag("chr1_900_9", "chr1", 900, "G", "A", NOTES = "gone"),
                      flag("legacy_id", NOTES = "older version")),
            file.path(d, "s1", "flagged_rows_snvs_data.tsv"))

  loaded <- puzzleapp:::load_session_data(NULL, "s1", d, dt, sv)
  expect_identical(dt$NOTES, c(NA, "placed"))  # applied to the table passed in
  expect_null(loaded$flags$SV)
  carried <- lapply(loaded$flags, puzzleapp:::unplaced_flags)
  expect_identical(carried$SNV$ID, c("chr1_900_9", "legacy_id"))

  dt[1, NOTES := "new flag"]
  expect_true(quiet(puzzleapp:::save_session_data(NULL, "s1", d, dt, sv, character(0), NULL, FALSE,
                                                  provenance = list(schema_version = 1L), carried = carried)))
  f <- puzzleapp:::read_flagged_rows(file.path(d, "s1", "flagged_rows_snvs_data.tsv"))
  expect_identical(f$NOTES, c("new flag", "placed", "gone", "older version"))
  expect_identical(f$ID[1:2], c("chr1_100_1", "chr1_200_2"))  # placed flags are saved with their current ID

  reloaded <- puzzleapp:::load_session_data(NULL, "s1", d, dt, sv)
  expect_identical(reloaded$flags$SNV$how, c("variant", "variant", "not found", "not found"))
})
