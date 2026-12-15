# Choices for the PanelApp list dropdowns, in file order. The value is the list
# name (Level4), which filters, sessions and YAML store; the label adds the
# number of genes in the list, each counted once, e.g. "Epilepsy (412)".
panel_list_choices <- function(panel_app_genes) {
  counts <- panel_app_genes[, .(n = data.table::uniqueN(Entity_Name)), by = Level4]
  c("", stats::setNames(counts$Level4, sprintf("%s (%d)", counts$Level4, counts$n)))
}

#' Filter Tab Server
#' @param id Module ID
#' @param shared_store A reactiveValues object to share data across modules
#' @param shared_rx A list of reactive values for cross-module communication
#' @export
#' @import shiny

selectFiltersServer <- function(id, shared_store, shared_rx) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    phenos <- reactiveVal()
    green_genes <- reactiveVal()
    red_genes <- reactiveVal()
    amber_genes <- reactiveVal()
    unclassified_genes <- reactiveVal()
    # Custom allele counts (sample_id -> count) of the last session or pre-saved
    # filter restored. The Custom table is drawn with them already selected, so
    # nothing waits for the browser to show the table. `restored` redraws it on
    # every restore, also of the same counts, replacing picks made by hand since.
    custom_alleles <- reactiveValues(counts = NULL, restored = 0L)

    # Values the server put in an input itself (session load, pre-saved filter),
    # waiting for the browser to report them back. That report arrives at no fixed
    # time, so an observer asks own_update() whether a change is the server's own
    # update or the user's, instead of relying on a timer. Any report of the input
    # clears its note, so a note whose report never came cannot hide a later change.
    pending_updates <- list()
    as_values <- function(x) as.character(x %||% character(0))
    note_update <- function(id, value) {
      value <- as_values(value)
      # no report comes for a value the input already has
      pending_updates[[id]] <<- if (setequal(value, as_values(isolate(input[[id]])))) NULL else value
    }
    own_update <- function(id, value) {
      noted <- pending_updates[[id]]
      if (is.null(noted)) return(FALSE)
      pending_updates[[id]] <<- NULL
      setequal(as_values(value), noted)
    }

    # Sessions
    sessions_dir <- reactive({
      req(shared_rx$data_version())
      if(is.null(shared_store$work_dir)) {
        return(NULL)
      }
      if(is.null(shared_store$pedigree)) {
        return(NULL)
      }
      pedigree <- shared_store$pedigree
      sample <- pedigree[kinship == "proband", sample_id]
      sprintf("%s/.puzzleapp/saved_sessions/%s", shared_store$work_dir, sample)
    })
    sessions <- reactiveVal(character())
    observe({
      sessions(list_files(sessions_dir()))
    })

    # Update UI dropdown with available sessions
    observe({
      updateSelectizeInput(session, "available_sessions", choices = c("", sessions()), selected = "")
      cat("[filtServer] Updated UI dropdowns for available sessions\n")
      updateSelectizeInput(session, "delete_sessions", choices = c("", sessions()), selected = "")
    })

    # Save (after the check below, or after the user confirms overwriting a
    # session from an older version). Flags of the loaded session that could not
    # be placed are written back with the rest.
    kept_flag_count <- function() sum(vapply(shared_store$unplaced_flags, NROW, integer(1)))
    save_session <- function(name, provenance) {
      carried <- shared_store$unplaced_flags
      if (save_session_data(input, name, sessions_dir(), shared_store$original_data[["SNV"]], shared_store$original_data[["SV"]],
                            phenos(), shared_store$samples, shared_store$sticky_work_dir,
                            provenance = provenance, carried = carried)) {
        sessions(list_files(sessions_dir()))
        message("Session saved. It will appear in the list automatically.")
        n_kept <- kept_flag_count()
        notify(if (n_kept > 0)
          sprintf("Session '%s' saved, with the %d flag(s) from the loaded session that could not be placed.", name, n_kept)
          else sprintf("Session '%s' saved.", name), type = "message")
      }
    }
    pending_save <- reactiveVal(NULL)

    observeEvent(input$btn_save_session, {
      snvs_data <- shared_store$original_data[["SNV"]]
      svs_data <- shared_store$original_data[["SV"]]
      if (is.null(snvs_data) || is.null(svs_data)) {
        notify("No data available to save. Please load datasets in the Home tab.", type = "error")
        return()
      }
      # Only a consistent snapshot is saved: the filter on screen must be the last applied one
      prep <- prepare_session_save(input, phenos(), shared_store)
      if (!prep$ok) {
        log_info(sprintf("[filtServer] %s", prep$message))
        notify(prep$message, type = "error", duration = NULL)
        return()
      }
      # Overwriting a session whose flags were saved by ID only: ask first
      name <- input$session_name
      n_legacy <- if (valid_session_name(name) && !is.null(sessions_dir())) legacy_flag_count(file.path(sessions_dir(), name)) else 0L
      if (n_legacy > 0) {
        pending_save(list(name = name, provenance = prep$provenance))
        n_on_rows <- sum(vapply(shared_store$original_data[c("SNV", "SV")], function(d) nrow(flagged_rows_table(d)), integer(1)))
        text <- overwrite_session_prompt(name, n_legacy, shared_store$loaded_session, n_on_rows, kept_flag_count())
        showModal(modalDialog(
          title = "Overwrite a session saved by an older version?",
          tagList(lapply(text, p)),
          footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_overwrite_session"), "OK, overwrite", class = "btn-warning")),
          easyClose = FALSE
        ))
        return()
      }
      save_session(name, prep$provenance)
    })

    observeEvent(input$confirm_overwrite_session, {
      removeModal()
      pending <- pending_save()
      pending_save(NULL)
      if (!is.null(pending)) save_session(pending$name, pending$provenance)
    })

    # Shown next to Apply when the table on screen does not belong to the
    # filter on screen (also the reason Save would be declined).
    filter_state_hash <- debounce(reactive({
      shared_rx$data_version()
      tryCatch(current_filter_hash(input, phenos(), shared_store), error = function(e) NA_character_)
    }), 500)
    output$apply_state <- renderUI({
      shared_rx$applied_version()
      current <- filter_state_hash()
      if (is.null(shared_store$original_data[["SNV"]]) || is.na(current)) return(NULL)
      state <- unapplied_state(current, shared_store$last_applied)
      if (is.null(state)) return(NULL)
      tags$span(class = "text-warning", style = "font-weight: bold;", state$indicator)
    })

    observeEvent(input$btn_load_session, {
      snvs_data <- shared_store$original_data[["SNV"]]
      svs_data <- shared_store$original_data[["SV"]]
      if (is.null(snvs_data) || is.null(svs_data)) {
        notify("No data available to load. Please load datasets in the Home tab.", type = "error")
        return()
      }
      if (is.null(input$available_sessions) || input$available_sessions == "") {
        notify("Please select a session to load.", type = "error")
        return()
      }
      loaded <- load_session_data(input, input$available_sessions, sessions_dir(), snvs_data, svs_data, vep_consequences = shared_store$vep_consequences)
      if (!is.null(loaded)) {
        # Shown and applied: Reset all's values, then the session's
        params <- with_reset("Reset_all", loaded$filters)
        restore_filter_inputs(params)
        notify_unknown_panel_lists(loaded$filters, sprintf("Session '%s'", input$available_sessions))
        plan <- session_apply_plan(loaded$filters, params)
        notify_session_provenance(input$available_sessions, file.path(sessions_dir(), input$available_sessions), shared_store,
                                  applied_hash = plan$hash, note = filled_settings_note(plan$filled))
        notify_session_flags(input$available_sessions, file.path(sessions_dir(), input$available_sessions), loaded$flags, shared_store)
        shared_store$unplaced_flags <- lapply(loaded$flags, unplaced_flags)
        shared_store$loaded_session <- input$available_sessions
        phenos(c(loaded$filters[["HPO_Terms"]]))

        # Show the session's pre-saved filter name (or none) without applying it:
        # the restored values above already include it. Choosing "" applies nothing.
        choice <- loaded$filters[["PreSaved_Filter"]]
        target <- if (isTRUE(choice %in% names(filters_state$all))) choice else ""
        note_update("pre_saved_filters", target)
        updateSelectizeInput(session, "pre_saved_filters", selected = target)

        # "loaded" is in the box notify_session_provenance() showed; it gets this Apply's result
        apply_session_filters(plan)
      }
    })

    observeEvent(input$btn_delete_session, {
      if (is.null(input$delete_sessions) || input$delete_sessions == "") {
        notify("Please select a session to delete.", type = "error")
        return()
      }
      if (delete_session_data(input$delete_sessions, sessions_dir())) {
        sessions(list_files(sessions_dir()))
        message("Session deleted. It will be removed from the list automatically.")
        notify(sprintf("Session '%s' deleted.", input$delete_sessions), type = "message")
      }
    })

    # counts: sample_id -> count to select (missing: None)
    alleleCustomTable <- function(ns, pedigree, counts = NULL) {
      tagList(
        tags$table(
          tags$thead(tags$tr(tags$th(style = "padding: 0.5em 1em; min-width: 120px;", "Sample ID"),tags$th(style = "padding: 0.5em 1em; min-width: 120px;", "Allele Count"))),
          tags$tbody(
            lapply(pedigree, function(sample) {
              sid <- sample$sample_id
              radio_id <- ns(paste0("allele_", sid))
              tags$tr(
                tags$td(style = "vertical-align: baseline; padding-right: 1em;", sid),
                tags$td(radioButtons(inputId = radio_id,label = NULL,choices = c("None" = "", "0", "0-1", "1", "1-2", "2"),inline = TRUE,selected = counts[[sid]] %||% "")))}))))
    }

    output$allele_ui <- renderUI({
      req(input$inher)
      if(is.null(shared_store$samples)) return(NULL)
      # ped <- convert_samples_to_pedigree(shared_store$samples)
      ped <- shared_store$samples
      if (input$inher == "") return(NULL)
      if (input$inher == "Custom") {
        custom_alleles$restored  # redraw on every restore
        return(alleleCustomTable(ns, ped, custom_alleles$counts))
      } else {
        # Compute allele counts (named list) and convert to data.frame for display
        counts <- tryCatch(puzzlecore_compute_allele_table(ped, input$inher), error = function(e) e)
        if (inherits(counts, "error")) {
          notify(conditionMessage(counts), type = "error", duration = NULL)
          return(tags$p(class = "text-danger", conditionMessage(counts)))
        }
        if (length(counts) == 0) return(NULL)
        tbl <- data.frame(
          Sample_ID = names(counts),
          Allele_Count = unlist(counts, use.names = FALSE),
          stringsAsFactors = FALSE
        )
        return(DT::datatable(tbl, rownames = FALSE, options = list(dom = 't', paging = FALSE)))
      }
    })

    outputOptions(output, "allele_ui", suspendWhenHidden = FALSE)

    # FALSE, with a message, until all the data an Apply needs is loaded
    filter_data_loaded <- function() {
      needed <- list(shared_store$original_data[["SNV"]], shared_store$original_data[["SV"]], shared_store$pedigree,
                     shared_store$panel_app_genes, shared_store$vep_consequences, shared_store$phenotype_data)
      if (any(vapply(needed, is.null, TRUE))) {
        notify("No data available to filter. Please load datasets in the Home tab.", type = "error")
        return(FALSE)
      }
      TRUE
    }

    observeEvent(input$btn_apply_filters, {
      cat("[filterServer] Apply filters clicked\n")
      if (!filter_data_loaded()) return()
      ped <- shared_store$samples
      allele_counts <- try_notify(getAlleleCounts(ped, input))
      if (is.null(allele_counts)) return()
      cat("Allele counts:\n")
      print(allele_counts)
      filter_table <- capture_filters(input, phenos(), ped, flag_save_samples=TRUE, flag_save_hpo_panelapp=TRUE, flag_save_presaved_filter=FALSE)
      filters       <- try_notify(puzzlecore_parse_filter_table(filter_table))
      if (is.null(filters)) return()
      allele_counts_dt <- data.table(
        sample_id = names(allele_counts),
        allele_count = unlist(allele_counts, use.names = FALSE)
      )
      apply_filter_table(filter_table, filters, allele_counts_dt, source = "filter_tab")
    })

    # The filter a session load applies: params, the values it puts on screen
    # (Reset all's, then the session's), with PanelApp lists this snapshot lacks
    # left out as on screen. list(table, filters, hash, filled), filled: the
    # settings the session's filters.tsv (file_params) leaves out that change
    # the filter (session_filled_settings()). NULL, with a message, if unreadable.
    session_apply_plan <- function(file_params, params) {
      parse <- function(p) puzzlecore_parse_filter_table(filter_table_of(p, shared_store$panel_app_genes),
                                                         vep_consequences = shared_store$vep_consequences)
      try_notify({
        filters <- parse(params)
        hash <- resolved_filter_hash(filters)
        list(table = filter_table_of(params, shared_store$panel_app_genes), filters = filters, hash = hash,
             filled = session_filled_settings(file_params, filters_state$all[["Reset_all"]], parse, hash))
      })
    }

    # Applies a session load's plan on the server, not the restored inputs: the
    # browser reports those at no fixed time, and Custom allele counts only once
    # their table is drawn. They carry the same values, so the "Not applied"
    # line next to Apply only shows if the screen could not show one of them.
    apply_session_filters <- function(plan) {
      if (is.null(plan) || !filter_data_loaded()) return()
      sf <- plan$filters$snv_filters
      allele_counts_dt <- try_notify(puzzlecore_allele_counts_table(shared_store$samples, sf$inheritance_filter, sf$custom_allele_counts))
      if (is.null(allele_counts_dt)) return()
      apply_filter_table(plan$table, plan$filters, allele_counts_dt, source = "session_load")
    }

    # Filters the loaded data and shows the result. source: "filter_tab" (Apply)
    # or "session_load" (provenance_after_filter()).
    apply_filter_table <- function(filter_table, filters, allele_counts_dt, source) {
      snvs_data <- shared_store$original_data[["SNV"]]
      svs_data <- shared_store$original_data[["SV"]]
      panel_app_genes <- shared_store$panel_app_genes
      vep_consequences <- shared_store$vep_consequences
      phenotype_data <- shared_store$phenotype_data
      pedigree <- shared_store$pedigree
      snv_filters   <- filters$snv_filters
      sv_filters    <- filters$sv_filters
      svlog_db <- shared_store$svlog_db
      filtered_data <- try_notify(puzzlecore_variant_filter(snv_data=snvs_data, sv_data=svs_data, snv_filters=snv_filters, sv_filters=sv_filters, pedigree=pedigree, allele_tab=allele_counts_dt, panel_app_genes=panel_app_genes, vep_consequences=vep_consequences, phenotype_data=phenotype_data, svlog_db=svlog_db))
      if (is.null(filtered_data)) return()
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
                                                           filtered_data$snv, filtered_data$sv, context = "filtServer",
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
      }, error = function(e) log_warn(sprintf("[filtServer] typed gene check failed: %s", conditionMessage(e))))

      # show snv_status and sv_status
      output$num_variants_after_filtering <- renderText({
        paste(snv_status, sv_status, sep = "; ")
      })

      # add spliceai_filter to value_for_data
      shared_store$value_for_data[["SNV"]] <- list(splice_numeric_threshold = snv_filters$spliceai_filter)
      shared_store$value_for_data[["SV"]] <- list(splice_numeric_threshold = sv_filters$spliceai_filter)

      bump_version(version_type = "data", shared_rx = shared_rx)
    }

    # updateAnnotationSelection <- function(selected_option, checkbox_id, session) {
    #   # annotation_map <- list(
    #   #   "High impact" = c("Stop gained", "Start lost", "Stop lost", "Splice variant", "Frameshift variant"),
    #   #   "Moderate to high impact" = c("Stop gained", "Start lost", "Stop lost", "Splice variant",
    #   #                                 "Frameshift variant", "Missense variant", "In-frame variant")
    #   # )

    #   annotation_map <- list(
    #     "HIGH" = c("transcript_ablation","splice_acceptor_variant","splice_donor_variant","stop_gained","frameshift_variant","stop_lost","start_lost","transcript_amplification","feature_elongation","feature_truncation"),
    #     "MODERATE" = c("inframe_insertion","inframe_deletion","missense_variant","protein_altering_variant")
    #   )
    #   select <- annotation_map[[selected_option]]
    #   if (is.null(select)) select <- character(0)
    #   cat(sprintf("Updating checkboxes '%s' with selected annotations: %s\n", checkbox_id, paste(select, collapse = ", ")))
    #   updateCheckboxGroupInput(session, checkbox_id, selected = select)
    #   cat(sprintf("Available annotation options: %s\n", paste(names(annotation_map), collapse = ", ")))
    #   cat(sprintf("Checkboxes '%s' updated.\n", checkbox_id))
    # }

    annotation_map <- list(
      "None" = character(0),
      "HIGH" = c("frameshift_variant", "transcript_ablation", "transcript_amplification", "feature_elongation", "feature_truncation", "splice_acceptor_variant", "splice_donor_variant", "start_lost", "stop_gained", "stop_lost"),
      "MODERATE" = c("inframe_insertion", "inframe_deletion", "missense_variant", "protein_altering_variant"),
      "LOW" = c("incomplete_terminal_codon_variant", "start_retained_variant", "stop_retained_variant", "splice_donor_5th_base_variant", "splice_region_variant", "splice_donor_region_variant", "splice_polypyrimidine_tract_variant", "synonymous_variant"),
      "MODIFIER" = c("3_prime_UTR_variant", "5_prime_UTR_variant", "intergenic_variant", "intron_variant", "coding_sequence_variant", "mature_miRNA_variant", "non_coding_transcript_exon_variant", "NMD_transcript_variant", "non_coding_transcript_variant", "coding_transcript_variant", "upstream_gene_variant", "downstream_gene_variant", "TFBS_ablation", "TFBS_amplification", "TF_binding_site_variant", "regulatory_region_ablation", "sequence_variant", "regulatory_region_amplification", "regulatory_region_variant")
    )

    # Consequence terms of the selected impact levels (NULL or empty: none)
    impact_terms <- function(levels) {
      as.character(unique(unlist(annotation_map[intersect(levels, names(annotation_map))])))
    }

    # Terms of the selected impact levels the user unticked by hand
    user_unchecked_conseq <- reactiveVal(character(0))
    user_unchecked_sv <- reactiveVal(character(0))

    # Impact levels (dropdown) and consequence ticks (checkboxes) of each type
    consequence_inputs <- list(
      SNV = list(levels = "consequence", ticks = "conseq_checkboxes", unchecked = user_unchecked_conseq),
      SV  = list(levels = "sv_consequence", ticks = "sv_conseq_checkboxes", unchecked = user_unchecked_sv)
    )

    # A filter's values over a Reset filter's, so each input is updated once
    with_reset <- function(reset_name, params) {
      modifyList(filters_state$all[[reset_name]] %||% list(), params %||% list())
    }

    # Puts the values of a session or pre-saved filter in the inputs. Its impact
    # levels and ticks are set together, so their reports back from the browser must
    # not reach the observers below: a new impact level would re-tick the checkboxes
    # from its terms, dropping terms ticked outside it. The terms unticked by hand
    # are worked out here from the values, not from whichever report comes first.
    restore_filter_inputs <- function(params) {
      split_values <- function(v) if (length(v) == 0 || is.na(v[1])) character(0) else unlist(strsplit(as.character(v), ";"))
      for (type in names(consequence_inputs)) {
        ids <- consequence_inputs[[type]]
        levels <- params[[paste0(type, "_Consequence")]]
        ticks <- params[[paste0(type, "_Annotation")]]
        if (!is.null(levels)) note_update(ids$levels, split_values(levels))
        if (!is.null(ticks)) note_update(ids$ticks, split_values(ticks))
        if (!is.null(levels) && !is.null(ticks)) {
          ids$unchecked(setdiff(impact_terms(split_values(levels)), split_values(ticks)))
        }
      }
      restore_custom_alleles(params)
      update_filters_params(params, session)
    }

    # The Custom allele counts of a restored filter (none unless it is Custom)
    restore_custom_alleles <- function(params) {
      counts <- filter_custom_allele_counts(params)
      if (!is.null(counts)) {
        samples <- vapply(isolate(shared_store$samples), function(x) as.character(x$sample_id), "")
        unknown <- setdiff(names(counts), samples)
        if (length(unknown) > 0) {
          log_warn(sprintf("[filtServer] Custom allele counts for samples not in this case, not shown: %s",
                           paste(unknown, collapse = ", ")))
        }
      }
      custom_alleles$counts <- counts
      custom_alleles$restored <- isolate(custom_alleles$restored) + 1L
    }

    # A tick or untick by the user. No box ticked is reported as NULL, which must
    # count too: otherwise the last box unticked is not remembered.
    observeEvent(input$conseq_checkboxes, {
      if (own_update("conseq_checkboxes", input$conseq_checkboxes)) return()
      current <- input$conseq_checkboxes %||% character(0)
      user_unchecked_conseq(setdiff(impact_terms(input$consequence), current))
    }, ignoreNULL = FALSE)

    observeEvent(input$sv_conseq_checkboxes, {
      if (own_update("sv_conseq_checkboxes", input$sv_conseq_checkboxes)) return()
      current <- input$sv_conseq_checkboxes %||% character(0)
      user_unchecked_sv(setdiff(impact_terms(input$sv_consequence), current))
    }, ignoreNULL = FALSE)

    updateAnnotationSelection <- function(selected_option, checkbox_id, session, user_unchecked) {
      cat(sprintf("Annotation selection changed: %s\n", selected_option))
      selected_annotations <- setdiff(impact_terms(selected_option), user_unchecked())
      cat(sprintf("Mapped annotation selection: %s -> %s\n", selected_option, paste(selected_annotations, collapse = ", ")))
      updateCheckboxGroupInput(session, checkbox_id, selected = selected_annotations)
    }

    observeEvent(input$consequence, {
      if (own_update("consequence", input$consequence)) return()
      selected <- input$consequence %||% character(0)
      tryCatch({
        updateAnnotationSelection(selected, "conseq_checkboxes", session, user_unchecked_conseq)
      }, error = function(e) {
        cat("Error:", e$message, "\n")
      })
    }, ignoreNULL = FALSE)

    observeEvent(input$sv_consequence, {
      if (own_update("sv_consequence", input$sv_consequence)) return()
      selected <- input$sv_consequence %||% character(0)
      tryCatch({
        updateAnnotationSelection(selected, "sv_conseq_checkboxes", session, user_unchecked_sv)
      }, error = function(e) {
        cat("Error:", e$message, "\n")
      })
    }, ignoreNULL = FALSE)

    updatePathogenicitySelection <- function(selected_option, checkbox_id, session) {
      cat(sprintf("Pathogenicity selection changed: %s\n", selected_option))
      pathogenicity_map <- list(
        "Pathogenic/Likely pathogenic" = c("Pathogenic", "Likely pathogenic"),
        "Not benign" = c("Pathogenic", "Likely pathogenic", "VUS", "Conflicting")
      )
      select <- pathogenicity_map[[selected_option]]
      if (is.null(select)) select <- character(0)
      updateCheckboxGroupInput(session, checkbox_id, selected = select)
    }

    observeEvent(input$pathogenicity, {
      updatePathogenicitySelection(input$pathogenicity, "clinvar_checkboxes", session)
    })

    observeEvent(input$sv_pathogenicity, {
      updatePathogenicitySelection(input$sv_pathogenicity, "sv_clinvar_checkboxes", session)
    })

    ##################### PanelApp
    observeEvent(shared_rx$panelapp_version(), {
      panel_app_genes <- shared_store$panel_app_genes
      if(is.null(panel_app_genes)) return(NULL)
      cat("[filtServer] Observing panel_app_genes for updates\n")
      locs <- panel_list_choices(panel_app_genes)
      updateSelectizeInput(session, "panelapp", choices = locs, selected = NULL)
      updateSelectizeInput(session, "substract_panelapp_gene_lists", choices = locs, selected = NULL)
      cat("[filtServer] Updated PanelApp selection options\n")
    })

    # update_filters_params() restores the PanelApp list selectizes, which drop
    # names missing from the loaded snapshot without a word (BUG-07). Report
    # them; the split mirrors update_filters_params() so it matches what was dropped.
    notify_unknown_panel_lists <- function(params, source) {
      split_names <- function(v) if (is.null(v)) character(0) else unlist(strsplit(as.character(v), ";"))
      chk <- check_panel_lists(split_names(params[["PanelApp_Genes"]]),
                               split_names(params[["Substract_PanelApp_Gene_Lists"]]),
                               shared_store$panel_app_genes)
      msgs <- panel_lists_messages(chk)
      if (length(msgs) == 0) return(invisible())
      text <- paste(c(paste0(source, ":"), msgs, "They were not selected, so Apply will run without them."), collapse = " ")
      log_warn(sprintf("[filtServer] %s", text))
      notify(text, type = "warning", duration = NULL)
    }

    # Helper: case-insensitive setdiff for gene symbols (preserves original casing of x)
    setdiff_ci <- function(x, y) {
      if (length(y) == 0) return(x)
      x[!(toupper(x) %in% toupper(y))]
    }

    # Recompute gene boxes when either positive list, subtract list, or subtract free-text genes change
    observeEvent(
      list(input$panelapp, input$substract_panelapp_gene_lists, input$substract_panelapp_genes),
      {
        panel_app_genes <- shared_store$panel_app_genes
        if (is.null(panel_app_genes)) return(NULL)
        cat("[filtServer] PanelApp filter or subtract options updated\n")

        # Positive selection: genes to include by Level4
        pos_tmp <- panel_app_genes[Level4 %in% input$panelapp]

        # Prepare initial category lists
        greens <- sort(unique(pos_tmp[Sources == "Green", Entity_Name]))
        reds <- sort(unique(pos_tmp[Sources == "Red", Entity_Name]))
        ambers <- sort(unique(pos_tmp[Sources == "Amber", Entity_Name]))
        unclassified <- sort(unique(pos_tmp[!(Sources %in% c("Green", "Red", "Amber")), Entity_Name]))

        # Subtract selections (by panel lists)
        sub_tmp <- panel_app_genes[Level4 %in% input$substract_panelapp_gene_lists]
        subtract_from_panelapp <- sort(unique(toupper(sub_tmp$Entity_Name)))

        # Parse free-text subtract genes using helper (NOT "custom" anymore)
        subtract_from_text <- parse_gene_list(input$substract_panelapp_genes)  # already uppercased

        # Union of all genes to remove (uppercased)
        remove_set <- unique(c(subtract_from_panelapp, subtract_from_text))

        # Apply subtraction across all categories (case-insensitive)
        if (length(remove_set) > 0) {
          greens <- setdiff_ci(greens, remove_set)
          reds <- setdiff_ci(reds, remove_set)
          ambers <- setdiff_ci(ambers, remove_set)
          unclassified <- setdiff_ci(unclassified, remove_set)
        }

        # Update reactive values used by UI boxes
        green_genes(greens)
        red_genes(reds)
        amber_genes(ambers)
        unclassified_genes(unclassified)
      },
      ignoreInit = FALSE
    )

    # Render UI outputs for each gene category
    output$green_genes <- renderText({
      val <- green_genes()
      # cat("[debug] renderText green_genes():", paste(val, collapse=", "), "\n")
      paste(val, collapse="; ")
    })
    output$red_genes <- renderText({ paste(red_genes(), collapse = "; ") })
    output$amber_genes <- renderText({ paste(amber_genes(), collapse = "; ") })
    output$unclassified_genes <- renderText({ paste(unclassified_genes(), collapse = "; ") })

    # Counts shown after a label, e.g. "Green genes: (12)"
    count_text <- function(x) sprintf("(%d)", length(x))
    output$green_genes_count <- renderText({ count_text(green_genes()) })
    output$red_genes_count <- renderText({ count_text(red_genes()) })
    output$amber_genes_count <- renderText({ count_text(amber_genes()) })
    output$unclassified_genes_count <- renderText({ count_text(unclassified_genes()) })
    # Shows the Unclassified box; computed even while the PanelApp options are collapsed
    output$has_unclassified <- reactive({ length(unclassified_genes()) > 0 })
    outputOptions(output, "has_unclassified", suspendWhenHidden = FALSE)
    # Names typed so far, split as at Apply; not checked against the data until then
    output$custom_genes_count <- renderText({ count_text(parse_gene_list(input$custom_genes)) })
    output$substract_panelapp_genes_count <- renderText({ count_text(parse_gene_list(input$substract_panelapp_genes)) })

    ##################### Phenotype
    # Add multiple IDs to the phenotype list
    observeEvent(input$phenotype_add, {
      cat("[filtServer] Adding phenotype terms\n")
      phenotype_data <- shared_store$phenotype_data
      if(is.null(phenotype_data)) return(NULL)
      # cat("[filtServer] Available HPO IDs:", paste(head(phenotype_data$hpo_id, 10), collapse = ", "), "\n")
      new_ids <- unlist(strsplit(input$phenotype_var, split = "\\s+|,|;"))
      new_ids <- trimws(new_ids)
      #print(new_ids)
      if (length(new_ids) > 0) {
        current_ids <- phenos()
        valid_new_ids <- new_ids[new_ids %in% phenotype_data$hpo_id & !(new_ids %in% current_ids)]
        if (length(valid_new_ids) > 0) {
          phenos(c(current_ids, valid_new_ids))
        }
      }
    })

    observeEvent(input$phenotype_remove, {
      cat("[filtServer] Removing phenotype terms\n")
      current_ids <- phenos()
      ids_to_remove <- unlist(strsplit(input$phenotype_var, split = "\\s+|,|;"))  # Split by spaces, commas, or semicolons
      ids_to_remove <- ids_to_remove[ids_to_remove %in% current_ids]
      if (length(ids_to_remove) > 0) {
        ids_to_remove <- trimws(ids_to_remove)  # Remove leading/trailing spaces
        ids_to_remove <- ids_to_remove[ids_to_remove != ""]  # Remove empty strings
        # Remove the terms that are in the current list
        updated_ids <- setdiff(current_ids, ids_to_remove)
        # Update the current phenotype terms list
        phenos(updated_ids)
      }
    })
    # Display the list of HPO terms
    output$phenotype <- renderText({
      paste(phenos(), collapse="; ")
    })
    output$phenotype_count <- renderText({ count_text(phenos()) })

    ##################### Pre-saved searches
    saved_filters <- ".puzzleapp/saved_filters"
    filters_state <- reactiveValues(
      all = NULL,
      work_dir = NULL
    )

    update_filters_dropdowns <- function(session, shared_store, saved_filters) {
      filters_state$all <- read_search_files(file.path(shared_store$work_dir, saved_filters), flag_all = TRUE, vep_consequences = shared_store$vep_consequences)
      filters_state$work_dir <- read_search_files(file.path(shared_store$work_dir, saved_filters), flag_all = FALSE, vep_consequences = shared_store$vep_consequences)
      choices <- c("", names(filters_state$all))
      cat("[filtServer] Updating pre_saved_filters choices:", paste(choices, collapse = ", "), "\n")
      updateSelectizeInput(session, "pre_saved_filters", choices = choices, selected = isolate(input$pre_saved_filters))
      choices_delete <- c("", names(filters_state$work_dir))
      cat("[filtServer] Updating delete_pre_saved_filters choices:", paste(choices_delete, collapse = ", "), "\n")
      updateSelectizeInput(session, "delete_pre_saved_filters", choices = choices_delete, selected = "")
      # updateSelectizeInput(session, "delete_pre_saved_filters", choices = choices_delete, selected = isolate(input$delete_pre_saved_filters))
    }

    observe({
      req(shared_rx$data_version())
      update_filters_dropdowns(session, shared_store, saved_filters)
    })

    observeEvent(input$btn_save_filters, {
      req(input$filters_save_name)
      file_path <- shared_store$work_dir
      if (is.null(file_path) || file_path == "") {
        notify("Work directory not set. Cannot save filters.", type = "error")
        return()
      }
      file_path <- file.path(file_path, saved_filters)
      save_filters(input, phenos(), file_path, shared_store$samples, shared_store$sticky_work_dir)
      update_filters_dropdowns(session, shared_store, saved_filters)
      notify(sprintf("Filters saved as '%s'.", input$filters_save_name), type = "message")
    })

    observeEvent(input$btn_delete_pre_saved_filters, {
      req(input$delete_pre_saved_filters)
      if (!is.null(input$pre_saved_filters) && input$pre_saved_filters == input$delete_pre_saved_filters) {
        notify("Can't delete a filter that is currently selected. Error.", type = "error")
        return()
      }
      file_path <- shared_store$work_dir
      if (is.null(file_path) || file_path == "") {
        notify("Work directory not set. Cannot delete filters.", type = "error")
        return()
      }
      file_path <- file.path(file_path, saved_filters)
      delete_filters(input$delete_pre_saved_filters, file_path)
      update_filters_dropdowns(session, shared_store, saved_filters)
      notify(sprintf("Filters '%s' deleted.", input$delete_pre_saved_filters), type = "message")
    })

    observeEvent(input$pre_saved_filters, {
      selected_filter <- input$pre_saved_filters
      set_by_load <- own_update("pre_saved_filters", selected_filter)  # clears the note either way
      if (!isTRUE(nzchar(selected_filter))) return()  # cleared: nothing to apply
      if (set_by_load) {
        log_info(sprintf("[filtServer] Pre-saved filter '%s' shown for the loaded session, not applied", selected_filter))
        return()
      }
      log_info(sprintf("[filtServer] Applying pre-saved filter '%s'", selected_filter))
      filter_params <- filters_state$all[[selected_filter]]
      restore_filter_inputs(with_reset("Reset_SNV_SV", filter_params))
      notify_unknown_panel_lists(filter_params, sprintf("Filter '%s'", selected_filter))
      if (length(filter_params[["HPO_Terms"]]) > 0) {
        phenos(c(filter_params[["HPO_Terms"]]))
      }
    }, ignoreInit = TRUE)

    observeEvent(input$btn_reset, {
      clear_input_fields(session)
      # also forgets the consequence terms unticked by hand
      restore_filter_inputs(filters_state$all[["Reset_all"]])
      phenos(character(0))
    })


    # Helper to normalize HPO IDs
    clean_hpo_ids <- function(x) {
      if (is.null(x) || !length(x)) return(character(0))
      x <- gsub("\u00A0", " ", as.character(x), fixed = TRUE)      # normalize NBSP
      hits <- regmatches(x, gregexpr("\\bHP:\\d{7}\\b", x, perl = TRUE))
      ids <- unlist(hits, use.names = FALSE)
      if (!length(ids)) return(character(0))
      ids <- ids[!duplicated(ids)]                                 # preserve first order
      ids
    }

    # Sanitize phenos() in place whenever it changes (and once on startup)
    observe({
      ids <- phenos()
      cleaned <- clean_hpo_ids(ids)
      if (!identical(ids, cleaned)) {
        isolate(phenos(cleaned))
      }
    })

  })


}
