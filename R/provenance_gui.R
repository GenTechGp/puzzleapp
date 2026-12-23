# Shiny glue for session provenance; the logic is in R/provenance.R. Shared by
# the Filter tab (filterServer) and the raw filter tab (rawFilterServer).
# Provenance never blocks saving, loading or filtering: failures are logged.

# provenance_filter() of a filter table (path or key/value table) on the loaded
# data, with the allele table worked out as headless runs do. Quiet about the
# file's keys: the session load reports them (parse_filter_notify_keys()).
session_filter_fingerprint <- function(filter_table, shared_store) {
  filters <- quiet_filter_key_warnings(
    puzzlecore_parse_filter_table(filter_table, vep_consequences = shared_store$vep_consequences))
  sf <- filters$snv_filters
  allele_tab <- puzzlecore_allele_counts_table(shared_store$samples, sf$inheritance_filter, sf$custom_allele_counts)
  provenance_filter(filters, shared_store$panel_app_genes, allele_tab)
}

# A load shows and applies Reset all's values, then the session's (with_reset()).
# The settings a partial filters.tsv leaves out whose Reset all value changes
# the filter (e.g. SNV_gnomADv4_AF 1 instead of no AF filter); character(0)
# when the file's own filter is the applied one. run_pipeline() leaves those
# settings unset. file_params/reset_params: key = value lists; parse: such a
# list -> parsed filter; applied_hash: resolved_filter_hash() of what was applied.
# A deprecated key in file_params counts as setting its current key.
session_filled_settings <- function(file_params, reset_params, parse, applied_hash) {
  file_params <- rename_deprecated_filter_keys(file_params)
  base <- resolved_filter_hash(parse(file_params))
  if (identical(base, applied_hash)) return(character(0))
  set <- function(v) length(v) > 0 && !is.na(v[1]) && nzchar(v[1])
  missing <- setdiff(names(reset_params), names(file_params))
  missing <- missing[vapply(reset_params[missing], set, TRUE)]
  changes <- function(k) !identical(resolved_filter_hash(parse(c(file_params, reset_params[k]))), base)
  missing[vapply(missing, changes, TRUE)]
}

# The load message's sentence on those settings ("" for none)
filled_settings_note <- function(filled) {
  if (length(filled) == 0) return("")
  sprintf(paste(" Its filters.tsv does not set %s: the screen and this load's Apply use Reset all's values",
                "for them, where run_pipeline() would leave them unset."), paste(filled, collapse = ", "))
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
    return(state("Not applied: the variant tables were filtered on the Raw Filter tab, not with these settings.",
                 "Session not saved: the variant tables were filtered on the Raw Filter tab, and a session saves this tab's settings. Click Apply filters, then save."))
  }
  if (identical(last$source, "session_load")) {
    why <- "the filter settings on screen differ from the loaded session's filter, which was applied"
    return(state(sprintf("Not applied: %s.", why),
                 sprintf("Session not saved: %s. Click Apply filters (or load the session again), then save.", why)))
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

# Notification IDs for a session load. Showing a notification again with the
# same ID replaces it, so a load has one box that updates as its result check
# moves on, and loading another session (or other data) replaces it.
SESSION_LOAD_NOTE_ID <- "puzzleapp_session_load"
SESSION_FLAGS_NOTE_ID <- "puzzleapp_session_flags"

# A session-load box: a warning stays until closed, a message for `duration` s.
# update = TRUE when the box is shown again for the same load (its result):
# the Messages list then keeps one entry per load (see notify()).
show_session_note <- function(msg, warning, id = SESSION_LOAD_NOTE_ID, duration = 15, update = FALSE) {
  notify(msg, id = id, type = if (warning) "warning" else "message",
         duration = if (warning) NULL else duration, update = update)
}

# Close the boxes of a previous session load (e.g. when other data is loaded).
remove_session_notes <- function() {
  shiny::removeNotification(SESSION_LOAD_NOTE_ID)
  shiny::removeNotification(SESSION_FLAGS_NOTE_ID)
}

# On session load: say it was loaded and compare its provenance.json with what
# is loaded now, in one box. If a result was recorded, arm the check that the
# next Apply of the same filter runs (notify_session_output()); the load applies
# the session's filters itself, and the box then shows the result.
# applied_hash: resolved_filter_hash() of the filter the load applies, which the
# result is compared for (default: the session's filters.tsv as read now);
# note: a sentence added to the message (filled_settings_note()).
notify_session_provenance <- function(name, session_dir, shared_store, applied_hash = NULL, note = "") {
  shared_store$session_check <- NULL
  saved <- tryCatch(read_session_provenance(session_dir), error = function(e) e)
  if (inherits(saved, "error")) {
    msg <- sprintf("Session '%s' loaded. Its provenance could not be read: %s%s", name, conditionMessage(saved), note)
    log_warn(sprintf("[provenance] %s", msg))
    show_session_note(msg, warning = TRUE)
    return(invisible())
  }
  if (is.null(saved)) {
    msg <- sprintf("Session '%s' loaded. No provenance recorded.%s", name, note)
    log_info(sprintf("[provenance] %s", msg))
    show_session_note(msg, warning = nzchar(note), duration = 10)
    return(invisible())
  }
  filter_error <- NULL
  filter <- tryCatch(session_filter_fingerprint(file.path(session_dir, "filters.tsv"), shared_store),
                     error = function(e) { filter_error <<- conditionMessage(e); NULL })
  cmp <- compare_session_provenance(saved, shared_store$provenance_inputs, filter, filter_error)
  msg <- session_provenance_message(name, saved, cmp, state = if (is.null(filter)) "uncomparable" else "pending",
                                    note = note)
  log_info(sprintf("[provenance] %s", msg))
  show_session_note(msg, warning = length(cmp$differences) > 0 || nzchar(note))
  # Compare the result of the filter the load applies, which is what the
  # restored inputs produce, even if this version reads the file differently.
  if (!no_value(saved$output) && !is.null(filter)) {
    shared_store$session_check <- list(name = name, resolved_hash = applied_hash %||% filter$resolved_hash,
                                       output = saved$output, saved = saved, cmp = cmp, waiting = FALSE, note = note)
  }
}

# After an Apply: if a loaded session's result is waiting to be checked and
# this Apply used the session's filter, compare the outputs once and show the
# result in the load box. An Apply of other filter settings (e.g. before
# restored custom allele counts land) leaves the check waiting; the box says so
# the first time, so closing it is not undone by every later Apply.
notify_session_output <- function(shared_store) {
  chk <- shared_store$session_check
  last <- shared_store$last_applied
  if (is.null(chk) || is.null(last)) return(invisible())
  load_differs <- length(chk$cmp$differences) > 0
  if (!identical(last$filter$resolved_hash, chk$resolved_hash)) {
    if (!isTRUE(chk$waiting)) {
      msg <- session_provenance_message(chk$name, chk$saved, chk$cmp, state = "waiting", note = chk$note %||% "")
      log_info(sprintf("[provenance] %s", msg))
      show_session_note(msg, warning = TRUE, update = TRUE)
      chk$waiting <- TRUE
      shared_store$session_check <- chk
    }
    return(invisible())
  }
  res <- compare_session_output(chk$output, last$output)
  log_info(sprintf("[provenance] Session '%s': this Apply %s", chk$name, res$message))
  note <- chk$note %||% ""
  show_session_note(session_provenance_message(chk$name, chk$saved, chk$cmp, state = "done", result = res$message,
                                               note = note),
                    warning = load_differs || !res$same || nzchar(note), update = TRUE)
  shared_store$session_check <- NULL
}
