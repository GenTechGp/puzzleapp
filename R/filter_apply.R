# Applying a filter in the GUI: the Filter tab (its Apply button and a session
# load) and the Raw Filter tab all filter the loaded data through
# apply_filter_table(), so they show the same messages and record provenance
# the same way. A filter read from a file or table (Raw Filter tab, session
# load, saved-filter pick) also has its keys checked (parse_filter_notify_keys()).

# Parses filter, a filter table or a filter as key = value (read_filter_file()),
# with puzzlecore_parse_filter_table(), and shows each filter-key warning it
# gives (unknown, renamed or retired keys) once as a warning that stays until
# closed, prefixed with source ("Raw Filter tab", "Session 'X'", "Filter 'X'"),
# and in the log. Returns the parsed filter. A parse error stops as usual,
# after the warnings raised before it are shown; the caller shows the error.
parse_filter_notify_keys <- function(filter, source) {
  table <- if (is.data.frame(filter)) data.table::as.data.table(filter) else filter_table_of(filter, NULL)
  found <- character(0)
  on.exit({
    for (msg in unique(found)) {
      text <- sprintf("%s: %s", source, msg)
      log_warn(sprintf("[filter keys] %s", text))
      notify(text, type = "warning", duration = NULL)
    }
  })
  withCallingHandlers(
    puzzlecore_parse_filter_table(table),
    filter_key_warning = function(w) {
      found <<- c(found, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
}

# Evaluates expr without the filter-key warnings it gives: for the GUI's
# further parses of a filter whose warnings parse_filter_notify_keys() showed.
quiet_filter_key_warnings <- function(expr) {
  withCallingHandlers(expr, filter_key_warning = function(w) invokeRestart("muffleWarning"))
}

# FALSE, with a message, until all the data an Apply needs is loaded
filter_data_loaded <- function(shared_store) {
  needed <- list(shared_store$original_data[["SNV"]], shared_store$original_data[["SV"]], shared_store$pedigree,
                 shared_store$panel_app_genes, shared_store$vep_consequences, shared_store$phenotype_data)
  if (any(vapply(needed, is.null, TRUE))) {
    notify("No data available to filter. Please load datasets in the Home tab.", type = "error")
    return(FALSE)
  }
  TRUE
}

# Filters the loaded data with filters (parsed from filter_table) and shows the
# result. allele_counts_dt: the allele count table to filter with; NULL takes it
# from filters' inheritance and Custom allele counts. source: "filter_tab",
# "session_load" or "raw_filter_tab" (provenance_after_filter()); context: the
# log label. Returns the status line ("Filtered SNV: x / y; SV: x / y"), or
# NULL, with a message, if the filter failed.
apply_filter_table <- function(filter_table, filters, source, context, shared_store, shared_rx,
                               allele_counts_dt = NULL) {
  snvs_data <- shared_store$original_data[["SNV"]]
  svs_data <- shared_store$original_data[["SV"]]
  panel_app_genes <- shared_store$panel_app_genes
  phenotype_data <- shared_store$phenotype_data
  snv_filters <- filters$snv_filters
  sv_filters <- filters$sv_filters
  if (is.null(allele_counts_dt)) {
    allele_counts_dt <- try_notify(puzzlecore_allele_counts_table(shared_store$samples, snv_filters$inheritance_filter,
                                                                  snv_filters$custom_allele_counts))
    if (is.null(allele_counts_dt)) return(NULL)
  }
  filtered_data <- try_notify(puzzlecore_variant_filter(snv_data=snvs_data, sv_data=svs_data, snv_filters=snv_filters, sv_filters=sv_filters, pedigree=shared_store$pedigree, allele_tab=allele_counts_dt, panel_app_genes=panel_app_genes, vep_consequences=shared_store$vep_consequences, phenotype_data=phenotype_data, svlog_db=shared_store$svlog_db))
  if (is.null(filtered_data)) return(NULL)
  shared_store$data_for_data[["SNV"]] <- filtered_data$snv
  shared_store$data_for_data[["SV"]] <- filtered_data$sv

  # add a check if columns order is same as before error out
  col_order <- colnames(shared_store$original_data[["SNV"]])
  col_order_filtered <- colnames(shared_store$data_for_data[["SNV"]])
  if (!identical(col_order, col_order_filtered)) {
    cat("original:", paste(col_order, collapse = ", "), "\n")
    cat("filtered:", paste(col_order_filtered, collapse = ", "), "\n")
    stop("Column order changed after filtering!")
  }
  shared_store$last_applied <- provenance_after_filter(filter_table, filters, panel_app_genes, allele_counts_dt,
                                                       filtered_data$snv, filtered_data$sv, context = context,
                                                       source = source)
  bump_version(version_type = "applied", shared_rx = shared_rx)
  notify_session_output(shared_store)

  snv_status <- sprintf("Filtered SNV: %s / %s", nrow(shared_store$data_for_data[["SNV"]]), nrow(shared_store$original_data[["SNV"]]))
  sv_status <- sprintf("SV: %s / %s", nrow(shared_store$data_for_data[["SV"]]), nrow(shared_store$original_data[["SV"]]))
  notify(snv_status, type = "message")
  notify(sv_status, type = "message")
  n_cohort_note <- n_cohort_filter_note(snvs_data, snv_filters)
  if (!is.null(n_cohort_note)) notify(n_cohort_note, type = "warning", duration = NULL)

  # Report typed genes that match no variant; must never block filtering
  tryCatch({
    chk <- check_typed_genes(
      snv_filters$custom_genes, snv_filters$substract_panelapp_genes_filter, snv_filters$panelapp_filter,
      snvs_data, svs_data, panel_app_genes, phenotype_data
    )
    notify_genes <- function(text, genes, type = "warning", duration = NULL) {
      if (length(genes) > 0) notify(paste0(text, ": ", paste(genes, collapse = "; ")), type = type, duration = duration)
    }
    notify_genes("Custom genes not recognised (typo or outdated name?)", chk$custom$unknown)
    notify_genes("Custom genes with no variants, found only in PanelApp (possibly an outdated name?)", chk$custom$possibly_outdated)
    notify_genes("Custom genes with no variants in SNV/SV data", chk$custom$no_variant, type = "message", duration = 20)
    if (isTRUE(chk$subtract$no_panel)) {
      notify("Subtract genes have no effect: no PanelApp panel selected", type = "warning", duration = NULL)
    } else {
      notify_genes("Subtract genes not in the selected PanelApp panels (no effect)", chk$subtract$no_effect)
    }
    notify_genes("Subtract genes not recognised (typo or outdated name?)", chk$subtract$unknown)
  }, error = function(e) log_warn(sprintf("[%s] typed gene check failed: %s", context, conditionMessage(e))))

  # add spliceai_filter to value_for_data
  shared_store$value_for_data[["SNV"]] <- list(splice_numeric_threshold = snv_filters$spliceai_filter)
  shared_store$value_for_data[["SV"]] <- list(splice_numeric_threshold = sv_filters$spliceai_filter)

  bump_version(version_type = "data", shared_rx = shared_rx)
  paste(snv_status, sv_status, sep = "; ")
}
