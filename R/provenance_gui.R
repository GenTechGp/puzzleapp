# Shiny glue for session provenance; the logic is in R/provenance.R. Shared by
# the Filter tab (filterServer) and the raw filter tab (rawFilterServer).
# Provenance never blocks saving, loading or filtering: failures are logged.

# provenance_filter() of a filter table (path or key/value table) on the loaded
# data, with the allele table worked out as headless runs do.
session_filter_fingerprint <- function(filter_table, shared_store) {
  filters <- puzzlecore_parse_filter_table(filter_table, vep_consequences = shared_store$vep_consequences)
  sf <- filters$snv_filters
  allele_tab <- puzzlecore_allele_counts_table(shared_store$samples, sf$inheritance_filter, sf$custom_allele_counts)
  provenance_filter(filters, shared_store$panel_app_genes, allele_tab)
}

# Resolved-filter hash of the Filter tab's current inputs.
current_filter_hash <- function(input, phenos, shared_store) {
  filter_table <- capture_filters(input, phenos, shared_store$samples, flag_save_samples = TRUE,
                                  flag_save_hpo_panelapp = TRUE, flag_save_presaved_filter = FALSE)
  resolved_filter_hash(puzzlecore_parse_filter_table(filter_table))
}

# NULL when the table on screen belongs to the filter on screen; otherwise
# list(indicator, save): the line shown next to Apply, and the message when a
# session save is declined (with what to do next).
# current_hash: current_filter_hash(); last: shared_store$last_applied.
unapplied_state <- function(current_hash, last) {
  state <- function(indicator, save) list(indicator = indicator, save = save)
  if (is.null(last)) {
    why <- "the filters have not been applied since the data was loaded"
    return(state(sprintf("Not applied: %s.", why),
                 sprintf("Session not saved: %s. Click Apply filters, then save.", why)))
  }
  if (is.null(last$filter)) {
    why <- sprintf("the provenance of the last Apply could not be recorded (%s)", last$error %||% "see the log")
    return(state(sprintf("Sessions cannot be saved: %s.", why), sprintf("Session not saved: %s.", why)))
  }
  if (identical(current_hash, last$filter$resolved_hash)) return(NULL)
  if (identical(last$source, "raw_filter_tab")) {
    return(state("Not applied: the table on screen comes from the Raw Filter tab; apply from the Filter tab.",
                 "Session not saved: the table on screen comes from the Raw Filter tab. Apply from the Filter tab, then save."))
  }
  why <- "the filter settings changed after the last Apply"
  state(sprintf("Not applied: %s.", why),
        sprintf("Session not saved: %s. Click Apply filters (or undo the changes), then save.", why))
}

# A session is one consistent snapshot (filters.tsv, both flagged-row files and
# provenance.json), so it is only saved when the filter on screen produced the
# table on screen. Returns list(ok = TRUE, provenance) or list(ok = FALSE, message).
prepare_session_save <- function(input, phenos, shared_store) {
  decline <- function(why) list(ok = FALSE, message = sprintf("Session not saved: %s.", why))
  current <- tryCatch(current_filter_hash(input, phenos, shared_store), error = function(e) e)
  if (inherits(current, "error")) {
    return(decline(sprintf("the current filter could not be read (%s)", conditionMessage(current))))
  }
  state <- unapplied_state(current, shared_store$last_applied)
  if (!is.null(state)) return(list(ok = FALSE, message = state$save))
  if (is.null(shared_store$provenance_inputs)) {
    return(decline("the provenance of the loaded data could not be recorded (see the log)"))
  }
  list(ok = TRUE, provenance = session_provenance(shared_store$provenance_inputs, shared_store$last_applied))
}

# On session load: compare its provenance.json with what is loaded now and
# show one notification. If a result was recorded, arm the check that the next
# Apply of the same filter runs (notify_session_output()).
notify_session_provenance <- function(name, session_dir, shared_store) {
  shared_store$session_check <- NULL
  saved <- tryCatch(read_session_provenance(session_dir), error = function(e) e)
  if (inherits(saved, "error")) {
    msg <- sprintf("Provenance of session '%s' could not be read: %s", name, conditionMessage(saved))
    log_warn(sprintf("[provenance] %s", msg))
    shiny::showNotification(msg, type = "warning", duration = NULL)
    return(invisible())
  }
  if (is.null(saved)) {
    msg <- sprintf("No provenance recorded for session '%s'.", name)
    log_info(sprintf("[provenance] %s", msg))
    shiny::showNotification(msg, type = "message", duration = 10)
    return(invisible())
  }
  filter_error <- NULL
  filter <- tryCatch(session_filter_fingerprint(file.path(session_dir, "filters.tsv"), shared_store),
                     error = function(e) { filter_error <<- conditionMessage(e); NULL })
  cmp <- compare_session_provenance(saved, shared_store$provenance_inputs, filter, filter_error)
  msg <- session_provenance_message(name, saved, cmp)
  log_info(sprintf("[provenance] %s", msg))
  differs <- length(cmp$differences) > 0
  shiny::showNotification(msg, type = if (differs) "warning" else "message", duration = if (differs) NULL else 15)
  # Compare against the session's filter as read now, which is what the
  # restored inputs produce, even if this version reads it differently.
  if (!no_value(saved$output) && !is.null(filter)) {
    shared_store$session_check <- list(name = name, resolved_hash = filter$resolved_hash, output = saved$output)
  }
}

# After an Apply: if a loaded session's result is waiting to be checked and
# this Apply used the session's filter, compare the outputs once. An Apply of
# another filter (e.g. before restored custom allele counts land) leaves the
# check waiting.
notify_session_output <- function(shared_store) {
  chk <- shared_store$session_check
  last <- shared_store$last_applied
  if (is.null(chk) || is.null(last) || !identical(last$filter$resolved_hash, chk$resolved_hash)) return(invisible())
  res <- compare_session_output(chk$output, last$output)
  msg <- sprintf("Session '%s': this Apply %s", chk$name, res$message)
  log_info(sprintf("[provenance] %s", msg))
  shiny::showNotification(msg, type = if (res$same) "message" else "warning", duration = if (res$same) 15 else NULL)
  shared_store$session_check <- NULL
}
