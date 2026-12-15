# Provenance fingerprints: what a filtering result depended on, at several
# levels (software, reference data, case data, pedigree, filter settings, the
# gene set and allele counts they expand to, and the output). Used for the
# [provenance] log lines and for provenance.json in saved sessions.
# Everything here is plain R (no Shiny) so run_pipeline(), the GUI and the
# tests share it.

PROVENANCE_SCHEMA_VERSION <- 1L

# Labels for the log lines and messages, in display order.
PROVENANCE_REFERENCE_LABELS <- c(panel_app = "PanelApp", vep_consequences = "VEP",
                                 phenotype_data = "phenotype", svlog_db = "SVlog")
PROVENANCE_CASE_LABELS <- c(snvs_tsv = "SNV data", svs_tsv = "SV data")

# ---------------------------------------------------------------------------
# Hashing
# ---------------------------------------------------------------------------

# md5 of a character vector, one element per line. tools::md5sum() only hashes
# files on R < 4.5 (the sif runs 4.4), so go through a temp file.
md5_text <- function(text) {
  f <- tempfile("puzzleapp_md5_")
  on.exit(unlink(f), add = TRUE)
  writeLines(enc2utf8(as.character(text)), f, useBytes = TRUE)
  unname(tools::md5sum(f))
}

# Locale-independent sort, so a hash is the same in the sif and on a laptop.
sort_c <- function(x) sort(as.character(x), method = "radix")

# One string per row ("col=value;col=value", columns in name order), sorted,
# so tables compare by content regardless of row or column order.
rows_key <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  cols <- sort_c(names(df))
  sort_c(do.call(paste, c(lapply(cols, function(k) paste0(k, "=", df[[k]])), sep = ";")))
}

# Canonical form for hashing a parsed filter: list names sorted, character
# vectors sorted and de-duplicated (order and repeats never change a filter's
# meaning), tables reduced to rows_key(). Named-list entries that end up empty
# (NULL, no values, or only "") are left out: a key that is not set hashes as
# if it did not exist, so adding a filter key leaves the hash of every filter
# that does not set it unchanged. FALSE and 0 are values and still count.
# Unnamed lists keep every element, since there position matters.
canonical_value <- function(x) {
  if (is.data.frame(x)) return(rows_key(x))
  if (is.list(x)) {
    if (is.null(names(x))) return(lapply(x, canonical_value))
    x <- lapply(x[order(names(x), method = "radix")], canonical_value)
    return(x[lengths(x) > 0])
  }
  if (is.character(x)) return(unique(sort_c(x[!is.na(x) & nzchar(x)])))
  x
}

hash_value <- function(x) {
  md5_text(jsonlite::toJSON(canonical_value(x), auto_unbox = TRUE, digits = NA,
                            null = "null", na = "null"))
}

# ---------------------------------------------------------------------------
# md5 sidecar files (<file>.md5, `md5sum` format), written by run_preprocess()
# next to the case TSVs so the GUI and run_pipeline() need not hash large files.
# ---------------------------------------------------------------------------

md5_sidecar_path <- function(path) paste0(path, ".md5")

write_md5_sidecar <- function(path) {
  md5 <- unname(tools::md5sum(path))
  if (is.na(md5)) stop(sprintf("cannot compute md5 of %s", path), call. = FALSE)
  writeLines(sprintf("%s  %s", md5, basename(path)), md5_sidecar_path(path))
  invisible(md5)
}

# Refresh <path>.md5 after run_preprocess() has written <path>. An existing
# sidecar is reported either way: replaced when write = TRUE, left in place
# when write = FALSE (it is older than the new file, so read_md5_sidecar()
# ignores it). Never stops: the TSV is already written and the sidecar is
# optional, so a failure is reported and provenance falls back to size and
# modification time. Warnings print even when verbose = FALSE.
# Returns the md5, or NA when none was written.
update_md5_sidecar <- function(path, write = TRUE, verbose = TRUE) {
  sc <- md5_sidecar_path(path)
  if (!write) {
    if (file.exists(sc)) {
      message(sprintf(paste0("[preprocess] Warning: existing md5 sidecar left in place: %s. ",
                             "It is older than the new TSV, so provenance will ignore it."), sc))
    }
    return(invisible(NA_character_))
  }
  if (file.exists(sc)) {
    message(sprintf("[preprocess] Warning: removing existing md5 sidecar before writing a new one: %s", sc))
    unlink(sc)
  }
  fail <- function(e) {
    unlink(sc)
    message(sprintf(paste0("[preprocess] Wrote %s, but not its md5 sidecar %s (%s). ",
                           "Provenance will record its size and modification time only."),
                    path, sc, conditionMessage(e)))
    NA_character_
  }
  md5 <- tryCatch(write_md5_sidecar(path), error = fail, warning = fail)
  if (verbose && !is.na(md5)) message("[preprocess] Wrote md5 sidecar: ", sc)
  invisible(md5)
}

# Returns list(md5, source). The sidecar is ignored when it is older than the
# file (the file was changed after the md5 was taken), unreadable, or names a
# different file.
read_md5_sidecar <- function(path) {
  none <- function(source) list(md5 = NA_character_, source = source)
  sc <- md5_sidecar_path(path)
  if (!file.exists(sc)) return(none("none"))
  if (!utils::file_test("-f", sc)) return(none("ignored sidecar: not a regular file"))
  if (file.mtime(sc) < file.mtime(path)) return(none("ignored sidecar: older than the file"))
  line <- tryCatch(suppressWarnings(readLines(sc, n = 1L, warn = FALSE)), error = function(e) character(0))
  m <- regmatches(line, regexec("^([0-9a-fA-F]{32})(?:[ \t]+\\*?(.*))?$", line, perl = TRUE))
  m <- if (length(m) == 1) m[[1]] else character(0)
  if (length(m) == 0) return(none("ignored sidecar: not in md5sum format"))
  named <- trimws(m[3])
  if (!is.na(named) && nzchar(named) && basename(named) != basename(path)) {
    return(none("ignored sidecar: names a different file"))
  }
  list(md5 = tolower(m[2]), source = "sidecar")
}

# ---------------------------------------------------------------------------
# Fingerprints
# ---------------------------------------------------------------------------

# Size, modification time and md5 of a file. md5 = "compute" hashes the file
# (reference data and config: small); "sidecar" only reads <path>.md5 (case
# data: can be large). NULL when no path is given.
file_fingerprint <- function(path, md5 = c("compute", "sidecar")) {
  md5 <- match.arg(md5)
  if (is.null(path) || length(path) == 0 || is.na(path) || !nzchar(path)) return(NULL)
  if (!file.exists(path)) return(list(path = path, exists = FALSE))
  info <- file.info(path)
  out <- list(path = normalizePath(path), exists = TRUE, size = info$size,
              mtime = format(info$mtime, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
              md5 = NA_character_, md5_source = "none")
  if (md5 == "compute") {
    out$md5 <- unname(tools::md5sum(path))
    out$md5_source <- "computed"
  } else {
    sc <- read_md5_sidecar(path)
    out$md5 <- sc$md5
    out$md5_source <- sc$source
  }
  out
}

PEDIGREE_FIELDS <- c("sample_id", "kinship", "status", "sex", "code")

# Pedigree as a data.frame of PEDIGREE_FIELDS (character), from either a
# data.table/data.frame or a list of sample lists.
pedigree_record <- function(pedigree) {
  if (is.null(pedigree) || length(pedigree) == 0) return(NULL)
  rows <- if (is.data.frame(pedigree)) {
    as.data.frame(pedigree, stringsAsFactors = FALSE)
  } else {
    data.table::rbindlist(lapply(pedigree, function(s) {
      lapply(s[intersect(names(s), PEDIGREE_FIELDS)], function(v) if (is.null(v)) NA_character_ else as.character(v))
    }), fill = TRUE)
  }
  rows <- as.data.frame(rows, stringsAsFactors = FALSE)[, intersect(PEDIGREE_FIELDS, names(rows)), drop = FALSE]
  rows[] <- lapply(rows, as.character)
  rows <- rows[order(rows$sample_id, method = "radix"), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

# What the data side of a result depended on.
# reference_paths: named list (names from PROVENANCE_REFERENCE_LABELS); case_paths:
# named list (names from PROVENANCE_CASE_LABELS); NULL entries mean "not loaded".
provenance_inputs <- function(reference_paths, case_paths, pedigree, config_path = NULL) {
  ped <- pedigree_record(pedigree)
  list(
    puzzleapp_version = as.character(utils::packageVersion("puzzleapp")),
    config = file_fingerprint(config_path, "compute"),
    reference = lapply(reference_paths, function(p) file_fingerprint(p, "compute")),
    case = lapply(case_paths, function(p) file_fingerprint(p, "sidecar")),
    pedigree = ped,
    pedigree_hash = md5_text(rows_key(ped))
  )
}

# Hash of a parsed filter (puzzlecore_parse_filter_table()): equal for filters
# that mean the same, whatever their key order or label spelling.
resolved_filter_hash <- function(filters) {
  hash_value(list(snv = filters$snv_filters, sv = filters$sv_filters))
}

# What the filter side of a result depended on: the parsed filter (from
# puzzlecore_parse_filter_table()), the gene set it expands to on the loaded
# PanelApp, and the allele-count table actually used (sample_id, allele_count).
# genes is NULL when the filter has no gene restriction. Calls panelapp_filter(),
# so it stops on unknown PanelApp lists, as filtering does.
provenance_filter <- function(filters, panel_app_genes, allele_tab) {
  genes <- NULL
  pa <- panelapp_filter(filters$snv_filters, panel_app_genes)
  if (!is.null(pa)) {
    genes <- as.data.frame(pa[[3]], stringsAsFactors = FALSE)[, c("GENE_SYMBOL", "PANEL_APP", "INHERITANCE")]
    genes <- genes[order(genes$GENE_SYMBOL, method = "radix"), , drop = FALSE]
    rownames(genes) <- NULL
  }
  alleles <- NULL
  if (!is.null(allele_tab) && nrow(allele_tab) > 0) {
    alleles <- data.frame(sample_id = as.character(allele_tab$sample_id),
                          allele_count = as.character(allele_tab$allele_count),
                          stringsAsFactors = FALSE)
    alleles <- alleles[order(alleles$sample_id, method = "radix"), , drop = FALSE]
    rownames(alleles) <- NULL
  }
  list(
    resolved_hash = resolved_filter_hash(filters),
    genes = genes,
    genes_hash = if (is.null(genes)) NA_character_ else md5_text(rows_key(genes)),
    alleles = alleles,
    alleles_hash = if (is.null(alleles)) NA_character_ else md5_text(rows_key(alleles))
  )
}

# Which variants came out: count and md5 of the sorted IDs, per table.
provenance_output <- function(snv_data, sv_data) {
  one <- function(d) {
    if (is.null(d)) return(NULL)
    ids_hash <- if ("ID" %in% names(d)) md5_text(sort_c(d$ID)) else NA_character_
    list(n = nrow(d), ids_hash = ids_hash)
  }
  list(snv = one(snv_data), sv = one(sv_data))
}

# ---------------------------------------------------------------------------
# Log lines
# ---------------------------------------------------------------------------

short_md5 <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) NA_character_ else substr(x, 1, 8)

# "parent_dir/file" is enough to tell snapshots apart (April_2026/all_panels.tsv).
display_path <- function(path) file.path(basename(dirname(path)), basename(path))

format_file_fingerprint <- function(fp) {
  if (is.null(fp)) return("not loaded")
  if (!isTRUE(fp$exists)) return(sprintf("%s (missing)", display_path(fp$path)))
  h <- short_md5(fp$md5)
  if (is.na(h)) sprintf("%s (no md5; %s bytes, %s)", display_path(fp$path), fp$size, fp$mtime)
  else sprintf("%s %s", display_path(fp$path), h)
}

# e.g. "[provenance] puzzleapp 0.2.5 | PanelApp April_2026/all_panels.tsv 3f9a1c2e | ... | pedigree 1 sample(s) 9b1d0c4e"
provenance_inputs_line <- function(inputs) {
  part <- function(fps, labels) {
    keys <- intersect(names(labels), names(fps))
    vapply(keys, function(k) paste(labels[[k]], format_file_fingerprint(fps[[k]])), character(1))
  }
  n_samples <- if (is.null(inputs$pedigree)) 0L else nrow(inputs$pedigree)
  paste(c(
    sprintf("[provenance] puzzleapp %s", inputs$puzzleapp_version),
    part(inputs$reference, PROVENANCE_REFERENCE_LABELS),
    part(inputs$case, PROVENANCE_CASE_LABELS),
    sprintf("pedigree %d sample(s) %s", n_samples, short_md5(inputs$pedigree_hash))
  ), collapse = " | ")
}

# e.g. "[provenance] filter 7d0e1a2b | genes 214 a41b2c3d | alleles c9f3e4f5 | output SNV 413 52aa0b1c, SV 47 1e07d2e3"
provenance_result_line <- function(filter_fp, output_fp) {
  genes <- if (is.null(filter_fp$genes)) "no gene restriction"
           else sprintf("%d %s", nrow(filter_fp$genes), short_md5(filter_fp$genes_hash))
  alleles <- if (is.null(filter_fp$alleles)) "none" else short_md5(filter_fp$alleles_hash)
  out <- function(label, o) if (is.null(o)) sprintf("%s none", label) else sprintf("%s %d %s", label, o$n, short_md5(o$ids_hash))
  sprintf("[provenance] filter %s | genes %s | alleles %s | output %s, %s",
          short_md5(filter_fp$resolved_hash), genes, alleles,
          out("SNV", output_fp$snv), out("SV", output_fp$sv))
}

# ---------------------------------------------------------------------------
# Saved sessions: provenance.json
# ---------------------------------------------------------------------------

SESSION_PROVENANCE_FILE <- "provenance.json"

# Record for a session being saved. A session is one consistent snapshot, so
# it is only saved when the filter on screen is the last applied one
# (prepare_session_save()); its filter and output come from that Apply.
session_provenance <- function(inputs, last_applied) {
  list(
    schema_version = PROVENANCE_SCHEMA_VERSION,
    saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    inputs = inputs,
    filter = last_applied$filter,
    output = last_applied$output
  )
}

# Replace <session_dir>/provenance.json; with provenance = NULL only remove an
# old one, so a re-saved session never keeps a stale record.
write_session_provenance <- function(session_dir, provenance) {
  path <- file.path(session_dir, SESSION_PROVENANCE_FILE)
  if (file.exists(path)) unlink(path)
  if (is.null(provenance)) return(invisible(NULL))
  jsonlite::write_json(provenance, path, auto_unbox = TRUE, pretty = TRUE, digits = NA,
                       null = "null", na = "null")
  invisible(path)
}

# NULL when the session has no provenance.json (saved before provenance).
read_session_provenance <- function(session_dir) {
  path <- file.path(session_dir, SESSION_PROVENANCE_FILE)
  if (!file.exists(path)) return(NULL)
  jsonlite::read_json(path, simplifyVector = TRUE)
}

# NULL, empty and NA (JSON null) all mean "no value".
no_value <- function(x) is.null(x) || length(x) == 0 || all(is.na(x))

# Same file? md5 when both sides have one, else size and modification time.
# Returns NULL when the same, else a short description of the change.
compare_file_record <- function(label, saved, current) {
  fmt <- function(fp) if (no_value(fp)) "not loaded" else display_path(fp$path)
  if (no_value(saved) && no_value(current)) return(NULL)
  if (no_value(saved) || no_value(current)) return(sprintf("%s %s -> %s", label, fmt(saved), fmt(current)))
  same <- if (!no_value(saved$md5) && !no_value(current$md5)) {
    identical(saved$md5, current$md5)
  } else {
    isTRUE(saved$exists) && isTRUE(current$exists) &&
      identical(as.numeric(saved$size), as.numeric(current$size)) && identical(saved$mtime, current$mtime)
  }
  if (same) return(NULL)
  if (fmt(saved) != fmt(current)) sprintf("%s %s -> %s", label, fmt(saved), fmt(current))
  else sprintf("%s %s changed", label, fmt(current))
}

# Is a case file (key from PROVENANCE_CASE_LABELS) the one a session was saved
# with? "unchanged", "changed", or "unknown" when the session has no provenance
# or either side has no record of the file. saved: read_session_provenance();
# inputs: the current provenance_inputs().
case_file_status <- function(saved, inputs, key) {
  s <- if (no_value(saved) || no_value(saved$inputs)) NULL else saved$inputs$case[[key]]
  cur <- if (no_value(inputs)) NULL else inputs$case[[key]]
  if (no_value(s) || no_value(cur)) return("unknown")
  if (is.null(compare_file_record(key, s, cur))) "unchanged" else "changed"
}

# Up to `max` names, then "and N more".
name_list <- function(x, max = 10) {
  if (length(x) <= max) return(paste(x, collapse = ", "))
  sprintf("%s and %d more", paste(x[seq_len(max)], collapse = ", "), length(x) - max)
}

compare_gene_sets <- function(saved, current, saved_hash, current_hash) {
  if (identical(no_value(saved_hash), no_value(current_hash)) &&
      (no_value(saved_hash) || identical(saved_hash, current_hash))) return(NULL)
  n <- function(g) if (no_value(g)) "no gene restriction" else sprintf("%d genes", nrow(g))
  if (no_value(saved) || no_value(current)) return(sprintf("gene set: %s -> %s", n(saved), n(current)))
  with_lists <- function(genes, table) {
    lists <- table$PANEL_APP[match(genes, table$GENE_SYMBOL)]
    name_list(paste0(genes, " [", lists, "]"))
  }
  added <- setdiff(current$GENE_SYMBOL, saved$GENE_SYMBOL)
  removed <- setdiff(saved$GENE_SYMBOL, current$GENE_SYMBOL)
  if (length(added) + length(removed) == 0) {
    return("gene set: same genes, but list membership or mode of inheritance changed")
  }
  parts <- c(if (length(added)) sprintf("added %s", with_lists(added, current)),
             if (length(removed)) sprintf("removed %s", with_lists(removed, saved)))
  sprintf("gene set: %s -> %s (%s)", n(saved), n(current), paste(parts, collapse = "; "))
}

compare_allele_tables <- function(saved, current, saved_hash, current_hash) {
  if (identical(no_value(saved_hash), no_value(current_hash)) &&
      (no_value(saved_hash) || identical(saved_hash, current_hash))) return(NULL)
  if (no_value(saved) || no_value(current)) return("allele counts changed")
  ids <- union(saved$sample_id, current$sample_id)
  val <- function(t, id) { v <- t$allele_count[t$sample_id == id]; if (length(v) == 0) "none" else v }
  changed <- Filter(function(id) !identical(val(saved, id), val(current, id)), ids)
  sprintf("allele counts: %s", paste(vapply(changed, function(id)
    sprintf("%s %s -> %s", id, val(saved, id), val(current, id)), character(1)), collapse = ", "))
}

# Compare a session's saved provenance with the current inputs and with the
# session's filter evaluated now (provenance_filter(), or NULL plus
# filter_error when that failed). Returns list(differences, unchanged): short
# descriptions of what differs, and the names of the levels that do not.
compare_session_provenance <- function(saved, inputs, filter, filter_error = NULL) {
  differences <- character(0)
  unchanged <- character(0)
  level <- function(name, diffs) {
    diffs <- unlist(diffs)
    if (length(diffs)) differences <<- c(differences, diffs) else unchanged <<- c(unchanged, name)
  }
  si <- saved$inputs
  if (no_value(inputs) || no_value(si)) {
    differences <- c(differences, "inputs could not be compared (not fingerprinted; see the log)")
  } else {
    level("software", if (!identical(si$puzzleapp_version, inputs$puzzleapp_version))
      sprintf("puzzleapp %s -> %s", si$puzzleapp_version, inputs$puzzleapp_version))
    level("reference data", lapply(names(PROVENANCE_REFERENCE_LABELS), function(k)
      compare_file_record(PROVENANCE_REFERENCE_LABELS[[k]], si$reference[[k]], inputs$reference[[k]])))
    level("case data", lapply(names(PROVENANCE_CASE_LABELS), function(k)
      compare_file_record(PROVENANCE_CASE_LABELS[[k]], si$case[[k]], inputs$case[[k]])))
    level("pedigree", if (!identical(si$pedigree_hash, inputs$pedigree_hash)) "pedigree changed")
  }
  sf <- saved$filter
  if (is.null(filter)) {
    differences <- c(differences, sprintf("filter could not be evaluated now (%s)", filter_error %||% "unknown error"))
  } else if (no_value(sf)) {
    differences <- c(differences, "filter was not recorded when the session was saved")
  } else {
    level("filter settings", if (!identical(sf$resolved_hash, filter$resolved_hash))
      "filter settings: the saved filter is read differently now (parser or VEP terms changed)")
    level("gene set", compare_gene_sets(sf$genes, filter$genes, sf$genes_hash, filter$genes_hash))
    level("allele counts", compare_allele_tables(sf$alleles, filter$alleles, sf$alleles_hash, filter$alleles_hash))
  }
  list(differences = differences, unchanged = unchanged)
}

# The load notification, e.g. "Session 'x' loaded (saved 2026-12-03 02:14 UTC,
# puzzleapp 0.2.5): differs now: gene set: 67 genes -> 66 genes (...).
# Unchanged: software, case data, pedigree, ... Applying its filters to compare
# the result with the saved one." The notification is shown again as the
# result check moves on, and the last sentence follows state:
#   "pending"       the load applies the session's filters next
#   "waiting"       an Apply used other filter settings (e.g. before restored
#                   custom allele counts landed): apply the session's filters
#   "done"          result: compare_session_output()$message
#   "uncomparable"  the session's filter could not be evaluated now
# A session saved without a result says so whatever the state. note (e.g.
# filled_settings_note()) goes between the comparison and the result.
session_provenance_message <- function(name, saved, cmp, state = "pending", result = NULL, note = "") {
  when <- format(as.POSIXct(saved$saved_at, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "%Y-%m-%d %H:%M UTC")
  head <- sprintf("Session '%s' loaded (saved %s, puzzleapp %s)", name, when, saved$inputs$puzzleapp_version)
  body <- if (length(cmp$differences) == 0) {
    ": matches the current software, databases, data and filter."
  } else {
    sprintf(": differs now: %s. Unchanged: %s.", paste(cmp$differences, collapse = "; "),
            if (length(cmp$unchanged)) paste(cmp$unchanged, collapse = ", ") else "nothing")
  }
  tail <- if (no_value(saved$output)) {
    sprintf(" No result was recorded (%s).", saved$output_note %||% "unknown reason")
  } else switch(state,
    pending = " Applying its filters to compare the result with the saved one.",
    waiting = paste(" Not compared with the saved result yet: the last Apply used other filter settings.",
                    "Apply the session's filters to compare."),
    done = paste0(" Applied: ", result),
    uncomparable = " The result cannot be compared with the saved one.",
    stop("unknown state: ", state))
  paste0(head, body, note, tail)
}

# Compare an Apply's output with a session's saved output.
# Returns list(same, message).
compare_session_output <- function(saved, current) {
  parts <- character(0)
  same <- TRUE
  for (k in c("snv", "sv")) {
    label <- c(snv = "SNVs", sv = "SVs")[[k]]
    a <- saved[[k]]; b <- current[[k]]
    if (no_value(a) && no_value(b)) next
    if (no_value(a) || no_value(b)) {
      same <- FALSE
      parts <- c(parts, sprintf("%s %s -> %s", label, if (no_value(a)) "none" else a$n, if (no_value(b)) "none" else b$n))
    } else if (identical(as.integer(a$n), as.integer(b$n)) && identical(a$ids_hash, b$ids_hash)) {
      parts <- c(parts, sprintf("%d %s", as.integer(b$n), label))
    } else {
      same <- FALSE
      parts <- c(parts, if (identical(as.integer(a$n), as.integer(b$n)))
        sprintf("%s %d -> %d (different variants)", label, as.integer(a$n), as.integer(b$n))
        else sprintf("%s %d -> %d", label, as.integer(a$n), as.integer(b$n)))
    }
  }
  list(same = same,
       message = if (same) sprintf("reproduces the saved result exactly (%s).", paste(parts, collapse = ", "))
                 else sprintf("differs from the saved result: %s.", paste(parts, collapse = "; ")))
}

# ---------------------------------------------------------------------------
# Call sites (run_pipeline(), GUI Load Data, GUI Apply, raw filter tab).
# Provenance must never block loading or filtering: a failure is logged and
# NULL returned.
# ---------------------------------------------------------------------------

# After data is loaded: fingerprint the inputs and log the inputs line.
provenance_after_load <- function(reference_paths, case_paths, pedigree, config_path = NULL,
                                  context = "provenance") {
  tryCatch({
    inputs <- provenance_inputs(reference_paths, case_paths, pedigree, config_path)
    log_info(provenance_inputs_line(inputs))
    inputs
  }, error = function(e) {
    log_warn(sprintf("[%s] provenance of inputs failed: %s", context, conditionMessage(e)))
    NULL
  })
}

# After a successful filtering run: fingerprint the filter and output, and log
# the result line. filter_table is the table that was applied (may be NULL);
# source says which tab applied it ("filter_tab", "raw_filter_tab").
# Returns list(filter_table, source, filter, output, error). On failure filter
# and output are NULL and error holds the message, so a later session save can
# say why it is declined.
provenance_after_filter <- function(filter_table, filters, panel_app_genes, allele_tab,
                                    snv_result, sv_result, context = "provenance", source = NULL) {
  rec <- list(filter_table = filter_table, source = source, filter = NULL, output = NULL, error = NULL)
  tryCatch({
    rec$filter <- provenance_filter(filters, panel_app_genes, allele_tab)
    rec$output <- provenance_output(snv_result, sv_result)
    log_info(provenance_result_line(rec$filter, rec$output))
  }, error = function(e) {
    log_warn(sprintf("[%s] provenance of filter/output failed: %s", context, conditionMessage(e)))
    rec$error <<- conditionMessage(e)
    rec$filter <<- NULL
    rec$output <<- NULL
  })
  rec
}
