check_for_vep_consequences <- function(file, df, vep_consequences) {
  if (is.null(vep_consequences)) return(df)
  if (!any(df$Key %in% c("SNV_Annotation", "SV_Annotation"))) {
    return(df)
  }
  vep_general_terms <- vep_consequences$consequence
  if ("SNV_Annotation" %in% df$Key) {
    snv_annots <- unlist(strsplit(df$Value[df$Key == "SNV_Annotation"], ";"))
    # if snv_annots is not empty and all values are in vep_general_terms then we can map them to the more user-friendly terms
    if (all(snv_annots %in% vep_general_terms)) {
      mapped_terms <- vep_consequences[consequence %in% snv_annots, term]
      df$Value[df$Key == "SNV_Annotation"] <- paste(mapped_terms, collapse = ";")
      log_info(sprintf("Mapped SNV_Annotation values in file %s from '%s' to '%s'", file, paste(snv_annots, collapse = ";"), paste(mapped_terms, collapse = ";")))
    }
  }
  if ("SV_Annotation" %in% df$Key) {
    sv_annots <- unlist(strsplit(df$Value[df$Key == "SV_Annotation"], ";"))
    if (all(sv_annots %in% vep_general_terms)) {
      mapped_terms <- vep_consequences[consequence %in% sv_annots, term]
      df$Value[df$Key == "SV_Annotation"] <- paste(mapped_terms, collapse = ";")
      log_info(sprintf("Mapped SV_Annotation values in file %s from '%s' to '%s'", file, paste(sv_annots, collapse = ";"), paste(mapped_terms, collapse = ";")))
    }
  }
  return(df)
}

read_search_files <- function(directory, flag_all=TRUE, vep_consequences = NULL) {
  file_pattern <- ".*\\.tsv$"
  files_defaults <- character(0)
  files_work_dir <- character(0)
  if (flag_all) {
    directory_default <- system.file("extdata", "pre_saved_filters", package = "puzzleapp")
    files_defaults <- list.files(directory_default, pattern = file_pattern, full.names = TRUE)
  }
  if (!is.null(directory)) {
    files_work_dir <- list.files(directory, pattern = file_pattern, full.names = TRUE)
  }
  files <- unique(c(files_work_dir, files_defaults))  # Combine and remove duplicates
  # Initialize an empty list to store results
  search_data <- list()
  # Iterate over each file
  for (file in files) {
    # Extract the name of the file without extension to use as label
    label <- tools::file_path_sans_ext(basename(file))
    search_data[[label]] <- read_filter_file(file, vep_consequences)
  }
  return(search_data)
}

# Read a Key<TAB>Value filter file (pre-saved filter or session filters.tsv)
# into a named list, mapping SNV/SV_Annotation labels to VEP terms so they
# match the GUI's consequence checkboxes.
read_filter_file <- function(path, vep_consequences = NULL) {
  df <- read.delim(path, header = FALSE, col.names = c("Key", "Value"), sep = "\t", quote = "", stringsAsFactors = FALSE)
  df <- check_for_vep_consequences(path, df, vep_consequences)
  setNames(as.list(df$Value), df$Key)
}

list_files <- function(dir) {
  if(is.null(dir)) return(character(0))
  log_info(sprintf("[filtServer] Listing files in directory: %s", dir))
  if (dir.exists(dir)) {
    list.files(dir, full.names = FALSE)
  } else {
    character(0)
  }
}

extractCustomAllelCount <- function(pedigree, input) {
  res <- lapply(pedigree, function(sample) input[[paste0("allele_", sample$sample_id)]])
  names(res) <- sapply(pedigree, `[[`, "sample_id")
  res
}

getAlleleCounts <- function(pedigree, input) {
  counts <- list()
  if (length(pedigree) > 0) {
    if (input$inher == "Custom") {
      counts <- extractCustomAllelCount(pedigree, input)  # named list
      # cat("Custom allele counts:\n")
      # for (sid in names(counts)) {
      #   cat(sprintf("  %s: %s\n", sid, counts[[sid]] %||% ""))
      # }
    } else if (input$inher != "") {
      counts <- puzzlecore_compute_allele_table(pedigree, input$inher)  # named list
      # cat("Allele table counts:\n")
      # for (sid in names(counts)) {
      #   cat(sprintf("  %s: %s\n", sid, counts[[sid]]))
      # }
    }
  }
  counts
}

capture_filters <- function(input, phenos, samples, flag_save_samples=FALSE, flag_save_hpo_panelapp=FALSE, flag_save_presaved_filter=FALSE) {
  # SNV filters (excluding shared)
  snv_filters <- list(
    "Annotation" = if (!is.null(input$conseq_checkboxes)) paste(input$conseq_checkboxes, collapse = ";") else "",
    "Pathogenicity" = if (!is.null(input$clinvar_checkboxes)) paste(input$clinvar_checkboxes, collapse = ";") else "",
    "SpliceAI_score" = input$spliceai_score,
    "REVEL" = input$revel,
    "AlphaMissense" = input$alpha_missense,
    "SIFT" = input$sift,
    "PolyPhen" = input$polyphen,
    "gnomADv4_AF" = input$af,
    "Affected_only" = input$affected_switch,
    "Allele_balance" = input$allele_balance,
    "Genotype_quality" = input$genotype_quality,
    "Min_read_depth" = input$min_read_depth,
    "Use_AF" = input$use_af,
    "Consequence" = if (!is.null(input$consequence)) paste(input$consequence, collapse = ";") else ""
  )

  # SV filters (excluding shared)
  sv_filters <- list(
    "Annotation" = if (!is.null(input$sv_conseq_checkboxes)) paste(input$sv_conseq_checkboxes, collapse = ";") else "",
    "Pathogenicity" = if (!is.null(input$sv_clinvar_checkboxes)) paste(input$sv_clinvar_checkboxes, collapse = ";") else "",
    "SV_type" = if (!is.null(input$sv_features_checkboxes)) paste(input$sv_features_checkboxes, collapse = ";") else "",
    "Min_SV_Length" = input$min_svlen,
    "Max_SV_Length" = input$max_svlen,
    "SVlog_gnomAD_AF" = input$sv_af,
    "Affected_only" = input$sv_affected_switch,
    "Allele_balance" = input$sv_allele_balance,
    "Genotype_quality" = input$sv_genotype_quality,
    "Min_read_depth" = input$sv_min_read_depth,
    "SVlog_Annotation" = if (!is.null(input$svlog_conseq_checkboxes)) paste(input$svlog_conseq_checkboxes, collapse = ";") else "",
    "SVlog_min_recip_overlap" = input$sv_reciprocal_overlap_fraction,
    "SVlog_max_break_distance" = input$sv_max_breakpoint_distance,
    "SVlog_max_abs_dlen" = input$sv_max_delta_length,
    "SVlog_internal_max_carriers" = input$sv_max_carriers_internal,
    "SVlog_internal_max_families" = input$sv_max_families,
    "SVlog_1000G_max_carriers" = input$sv_max_carriers_1000,
    "SVlog_Advanced_Keeping" = if (!is.null(input$svlog_keeping_checkboxes)) paste(input$svlog_keeping_checkboxes, collapse = ";") else "",
    "SVlog_Advanced_Filtering_out" = if (!is.null(input$svlog_filtering_checkboxes)) paste(input$svlog_filtering_checkboxes, collapse = ";") else "",
    "Keeping" = if(!is.null(input$svlog_keeping)) paste(input$svlog_keeping, collapse = ";") else "",
    "Filtering_out" = if(!is.null(input$svlog_filtering)) paste(input$svlog_filtering, collapse = ";") else "",
    "intronic_splice_max_dist" = input$sv_max_distance_to_splice_site,
    "intronic_min_len_intron_ratio" = input$sv_min_ratio_sv_length_intron_length,
    "tad_max_dist" = input$sv_max_distance_to_nearest_tad_boundary,
    "enhancer_max_dist" = input$sv_max_distance_to_nearest_enhancer,
    "intra_tad_only" = input$sv_intra_tad_boundary,
    "inter_tad_only" = input$sv_inter_tad_boundary,
    "SVscanner_classification" = if(!is.null(input$svscanner_class)) paste(input$svscanner_class, collapse = ";") else "",
    "SVscanner_reciprocal" = if(!is.null(input$svscanner_reciprocal)) paste(input$svscanner_reciprocal, collapse = ";") else "",
    "Consequence" = if (!is.null(input$sv_consequence)) paste(input$sv_consequence, collapse = ";") else ""
  )
  # Shared filters
  shared_filters <- list(
    "Inheritance" = input$inher
  )

  # if Inheritace is Custom then we need to save the Allele counts for each sample
  if (input$inher == "Custom") {
    # ped <- convert_samples_to_pedigree(samples)
    ped <- samples
    allele_counts <- getAlleleCounts(ped, input)
    # paste allele counts into a single string with sample_id:count;sample_id:count;...
    allele_counts_str <- paste(sapply(names(allele_counts), function(sid) {
      count <- allele_counts[[sid]]
      if (is.null(count)) count <- ""
      paste0(sid, ":", count)
    }), collapse = ";")
    if (flag_save_samples) {
      shared_filters[["Custom_Allele_Counts"]] <- allele_counts_str
    }
  }

  if (input$save_panelapp_hpo || flag_save_hpo_panelapp) {
    shared_filters[["PanelApp_Genes"]] <- if (!is.null(input$panelapp)) paste(input$panelapp, collapse = ";") else ""
    shared_filters[["Substract_PanelApp_Gene_Lists"]] <- if (!is.null(input$substract_panelapp_gene_lists)) paste(input$substract_panelapp_gene_lists, collapse = ";") else ""
    shared_filters[["Substract_PanelApp_Genes"]] <- input$substract_panelapp_genes
    shared_filters[["Custom_Genes"]] <- input$custom_genes
    shared_filters[["Treat_Negative"]] <- input$treat_negative
    shared_filters[["Inheritance_PanelApp_Gene"]] <- input$inheritance_panelapp_gene
    shared_filters[["HPO_Terms"]] <- paste(phenos, collapse = "; ")
  }

  if (flag_save_presaved_filter) {
    if (input$pre_saved_filters != "") {
      shared_filters[["PreSaved_Filter"]] <- input$pre_saved_filters
    }
  }

  # Prefix SNV and SV keys
  snv_prefixed <- setNames(snv_filters, paste0("SNV_", names(snv_filters)))
  sv_prefixed <- setNames(sv_filters, paste0("SV_", names(sv_filters)))

  # Combine all into one named list (order: SNV, SV, shared)
  all_filters <- c(snv_prefixed, sv_prefixed, shared_filters)

  # Return as a data.table
  data.table(
    Variable = names(all_filters),
    Value = vapply(all_filters, function(x) if (is.null(x)) "" else as.character(x), FUN.VALUE = character(1))
  )
}

update_filters_params <- function(search_params, session) {
  # print(search_params)
  # Mapping table: for each base param, SNV and SV update info, and shared update info for 3 params
  param_mapping <- list(
    "Consequence" = list(
      snv = list(func = updateSelectInput, id = "consequence", selected = TRUE, split = TRUE),
      sv = list(func = updateSelectInput, id = "sv_consequence", selected = TRUE, split = TRUE)
    ),
    "Annotation" = list(
      snv = list(func = updateCheckboxGroupInput, id = "conseq_checkboxes", selected = TRUE, split = TRUE),
      sv  = list(func = updateCheckboxGroupInput, id = "sv_conseq_checkboxes", selected = TRUE, split = TRUE)
    ),
    "Pathogenicity" = list(
      snv = list(func = updateCheckboxGroupInput, id = "clinvar_checkboxes", selected = TRUE, split = TRUE),
      sv = list(func = updateCheckboxGroupInput, id = "sv_clinvar_checkboxes", selected = TRUE, split = TRUE)
    ),
    "SpliceAI score" = list(
      snv = list(func = updateNumericInput, id = "spliceai_score", value = TRUE, as_numeric = TRUE)
    ),
    "SpliceAI_score" = list(
      snv = list(func = updateNumericInput, id = "spliceai_score", value = TRUE, as_numeric = TRUE)
    ),
    "REVEL" = list(
      snv = list(func = updateNumericInput, id = "revel", value = TRUE, as_numeric = TRUE)
    ),
    "AlphaMissense" = list(
      snv = list(func = updateNumericInput, id = "alpha_missense", value = TRUE, as_numeric = TRUE)
    ),
    "SIFT" = list(
      snv = list(func = updateSelectInput, id = "sift", selected = TRUE)
    ),
    "PolyPhen" = list(
      snv = list(func = updateSelectInput, id = "polyphen", selected = TRUE)
    ),
    "gnomADv4 AF" = list(
      snv = list(func = updateSelectInput, id = "af", selected = TRUE, as_numeric = FALSE),
      sv  = list(func = updateSelectInput, id = "sv_af", selected = TRUE, as_numeric = FALSE)
    ),
    "gnomADv4_AF" = list(
      snv = list(func = updateSelectInput, id = "af", selected = TRUE, as_numeric = FALSE),
      sv  = list(func = updateSelectInput, id = "sv_af", selected = TRUE, as_numeric = FALSE)  # deprecated SV key
    ),
    "SVlog_gnomAD_AF" = list(
      sv  = list(func = updateSelectInput, id = "sv_af", selected = TRUE, as_numeric = FALSE)
    ),
    "Use_AF" = list(
      snv = list(func = updateCheckboxInput, id = "use_af", value = TRUE, as_logical = TRUE)
    ),
    "SV type" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "sv_features_checkboxes", selected = TRUE, split = TRUE)
    ),
    "SV_type" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "sv_features_checkboxes", selected = TRUE, split = TRUE)
    ),
    "Min SV Length" = list(
      sv  = list(func = updateNumericInput, id = "min_svlen", value = TRUE, as_numeric = TRUE)
    ),
    "Min_SV_Length" = list(
      sv  = list(func = updateNumericInput, id = "min_svlen", value = TRUE, as_numeric = TRUE)
    ),
    "Max SV Length" = list(
      sv  = list(func = updateNumericInput, id = "max_svlen", value = TRUE, as_numeric = TRUE)
    ),
    "Max_SV_Length" = list(
      sv  = list(func = updateNumericInput, id = "max_svlen", value = TRUE, as_numeric = TRUE)
    ),
    "Affected only" = list(
      snv = list(func = updateCheckboxInput, id = "affected_switch", value = TRUE, as_logical = TRUE),
      sv  = list(func = updateCheckboxInput, id = "sv_affected_switch", value = TRUE, as_logical = TRUE)
    ),
    "Affected_only" = list(
      snv = list(func = updateCheckboxInput, id = "affected_switch", value = TRUE, as_logical = TRUE),
      sv  = list(func = updateCheckboxInput, id = "sv_affected_switch", value = TRUE, as_logical = TRUE)
    ),
    "Allele balance" = list(
      snv = list(func = updateSliderInput, id = "allele_balance", value = TRUE, as_numeric = TRUE),
      sv  = list(func = updateSliderInput, id = "sv_allele_balance", value = TRUE, as_numeric = TRUE)
    ),
    "Allele_balance" = list(
      snv = list(func = updateSliderInput, id = "allele_balance", value = TRUE, as_numeric = TRUE),
      sv  = list(func = updateSliderInput, id = "sv_allele_balance", value = TRUE, as_numeric = TRUE)
    ),
    "Genotype quality" = list(
      snv = list(func = updateSliderInput, id = "genotype_quality", value = TRUE, as_numeric = TRUE),
      sv  = list(func = updateSliderInput, id = "sv_genotype_quality", value = TRUE, as_numeric = TRUE)
    ),
    "Genotype_quality" = list(
      snv = list(func = updateSliderInput, id = "genotype_quality", value = TRUE, as_numeric = TRUE),
      sv  = list(func = updateSliderInput, id = "sv_genotype_quality", value = TRUE, as_numeric = TRUE)
    ),
    "Min_read_depth" = list(
      snv = list(func = updateNumericInput, id = "min_read_depth", value = TRUE, as_numeric = TRUE),
      sv  = list(func = updateNumericInput, id = "sv_min_read_depth", value = TRUE, as_numeric = TRUE)
    ),
    "Inheritance" = list(
      shared = list(func = updateRadioButtons, id = "inher", selected = TRUE)
    ),
    "PanelApp_Genes" = list(
      shared = list(func = updateSelectInput, id = "panelapp", selected = TRUE, split = TRUE)
    ),
    # "HPO_Terms" = list(
    #   shared = list(func = updateCheckboxGroupInput, id = "phenotype", selected = TRUE, split = TRUE)
    # ),
    "Custom_Genes" = list(
      shared = list(func = updateTextInput, id = "custom_genes", value = TRUE)
    ),
    "Treat_Negative" = list(
      shared = list(func = updateCheckboxInput, id = "treat_negative", value = TRUE, as_logical = TRUE)
    ),
    "Substract_PanelApp_Gene_Lists" = list(
      shared = list(func = updateSelectInput, id = "substract_panelapp_gene_lists", selected = TRUE, split = TRUE)
    ),
    "Substract_PanelApp_Genes" = list(
      shared = list(func = updateTextInput, id = "substract_panelapp_genes", value = TRUE)
    ),
    "Inheritance_PanelApp_Gene" = list(
      shared = list(func = updateCheckboxInput, id = "inheritance_panelapp_gene", value = TRUE, as_logical = TRUE)
    ),
    "SVlog_Annotation" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "svlog_conseq_checkboxes", selected = TRUE, split = TRUE)
    ),
    "SVlog_min_recip_overlap" = list(
      sv  = list(func = updateSliderInput, id = "sv_reciprocal_overlap_fraction", value = TRUE, as_numeric = TRUE)
    ),
    "SVlog_max_break_distance" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_breakpoint_distance", value = TRUE, as_numeric = FALSE)
    ),
    "SVlog_max_abs_dlen" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_delta_length", value = TRUE, as_numeric = FALSE)
    ),
    "SVlog_internal_max_carriers" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_carriers_internal", value = TRUE, as_numeric = FALSE)
    ),
    "SVlog_internal_max_families" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_families", value = TRUE, as_numeric = FALSE)
    ),
    "SVlog_1000G_max_carriers" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_carriers_1000", value = TRUE, as_numeric = FALSE)
    ),
    "SVlog_Advanced_Keeping" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "svlog_keeping_checkboxes", selected = TRUE, split = TRUE)
    ),
    "SVlog_Advanced_Filtering_out" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "svlog_filtering_checkboxes", selected = TRUE, split = TRUE)
    ),
    "Keeping" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "svlog_keeping", selected = TRUE, split = TRUE)
    ),
    "Filtering_out" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "svlog_filtering", selected = TRUE, split = TRUE)
    ),
    "intronic_splice_max_dist" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_distance_to_splice_site", value = TRUE, as_numeric = FALSE)
    ),
    "intronic_min_len_intron_ratio" = list(
      sv  = list(func = updateNumericInput, id = "sv_min_ratio_sv_length_intron_length", value = TRUE, as_numeric = FALSE)
    ),
    "tad_max_dist" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_distance_to_nearest_tad_boundary", value = TRUE, as_numeric = FALSE)
    ),
    "enhancer_max_dist" = list(
      sv  = list(func = updateNumericInput, id = "sv_max_distance_to_nearest_enhancer", value = TRUE, as_numeric = FALSE)
    ),
    "intra_tad_only" = list(
      sv  = list(func = updateCheckboxInput, id = "sv_intra_tad_boundary", value = TRUE, as_logical = TRUE)
    ),
    "inter_tad_only" = list(
      sv  = list(func = updateCheckboxInput, id = "sv_inter_tad_boundary", value = TRUE, as_logical = TRUE)
    ),
    "SVscanner_classification" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "svscanner_class", selected = TRUE, split = TRUE)
    ),
    "SVscanner_reciprocal" = list(
      sv  = list(func = updateCheckboxGroupInput, id = "svscanner_reciprocal", selected = TRUE, split = TRUE)
    )
  )

  # If search_params is NULL or empty, do nothing
  if (is.null(search_params) || length(search_params) == 0) return(invisible())

  for (param in names(search_params)) {
    value <- search_params[[param]]
    # Determine type by prefix
    if (startsWith(param, "SNV_")) {
      base_param <- substring(param, 5)
      mapping_entry <- param_mapping[[base_param]]
      if (is.null(mapping_entry) || is.null(mapping_entry$snv)) next
      update_info <- mapping_entry$snv
    } else if (startsWith(param, "SV_")) {
      base_param <- substring(param, 4)
      mapping_entry <- param_mapping[[base_param]]
      if (is.null(mapping_entry) || is.null(mapping_entry$sv)) next
      update_info <- mapping_entry$sv
    } else {
      # Shared params: extend allowlist to include the new three
      if (!param %in% c("Inheritance", "PanelApp_Genes", "Custom_Genes", "Treat_Negative", "Substract_PanelApp_Gene_Lists", "Substract_PanelApp_Genes", "Inheritance_PanelApp_Gene")) next
      mapping_entry <- param_mapping[[param]]
      if (is.null(mapping_entry) || is.null(mapping_entry$shared)) next
      update_info <- mapping_entry$shared
    }

    # Conversion logic
    if (!is.null(update_info$as_numeric)) value <- as.numeric(value)
    if (!is.null(update_info$as_logical)) value <- as.logical(value)
    if (!is.null(update_info$split)) value <- unlist(strsplit(value, ";"))

    # Apply updates explicitly based on argument type
    if (!is.null(update_info$selected)) {
      update_info$func(session, update_info$id, selected = value)
    } else if (!is.null(update_info$value)) {
      update_info$func(session, update_info$id, value = value)
    }
  }
}

update_custom_alleles <- function(search_params, session) {
  # --- Handle Custom inheritance allele counts ---
  if (!is.null(search_params[["Inheritance"]]) && search_params[["Inheritance"]] == "Custom" && !is.null(search_params[["Custom_Allele_Counts"]])) {
    # Example string:
    # "LRS00112-00-RF-01:0-1;LRS00112-01-RF-01:0-1;LRS00112-03-RF-01:0;LRS00112-04-RF-01:1"
    allele_str <- search_params[["Custom_Allele_Counts"]]
    # Split into per-sample pairs
    allele_pairs <- unlist(strsplit(allele_str, ";"))
    # Loop through each and update the corresponding radio input
    for (pair in allele_pairs) {
      kv <- unlist(strsplit(pair, ":", fixed = TRUE))
      if (length(kv) >= 1) {
        sid <- kv[1]
        val <- if (length(kv) == 2) kv[2] else ""
        # log_info(sprintf("[update_filters_params] Updating custom allele count for sample %s to %s", sid, val))
        input_id <- paste0("allele_", sid)
        if (!is.null(session$input[[input_id]])) {
          updateRadioButtons(session, inputId = input_id, selected = val)
        } else {
          log_error(sprintf("[update_filters_params] Skipped %s - not yet rendered or sample IDs are different\n", input_id))
        }
      }
    }
    log_info(sprintf("[update_filters_params] Updated custom allele counts for %d samples", length(allele_pairs)))
  }
}

# A saved session is exactly these files, always written together.
SESSION_FILES <- c("filters.tsv", "flagged_rows_snvs_data.tsv", "flagged_rows_svs_data.tsv", "provenance.json")

# Session names become folder names. A leading "." is reserved for the hidden
# folders used while saving (the session list does not show them).
valid_session_name <- function(name) {
  is.character(name) && length(name) == 1 && !is.na(name) && nzchar(trimws(name)) &&
    !grepl("[/\\\\]", name) && !startsWith(name, ".")
}

# Rows the user flagged (PRIORITY or NOTES set); an empty table with the same
# columns when there are none, so the file is always written.
flagged_rows_table <- function(data) {
  if (is.null(data) || !all(c("ID", "PRIORITY", "NOTES") %in% names(data))) {
    return(data.table(ID = character(0), PRIORITY = numeric(0), NOTES = character(0)))
  }
  data[PRIORITY != 0 | NOTES != "", .(ID, PRIORITY, NOTES)]
}

# Write all SESSION_FILES into dir; stops if any is missing afterwards.
write_session_files <- function(dir, filters_dt, snvs_data, svs_data, provenance) {
  fwrite(filters_dt, file.path(dir, "filters.tsv"), sep = "\t", quote = FALSE, col.names = FALSE)
  fwrite(flagged_rows_table(snvs_data), file.path(dir, "flagged_rows_snvs_data.tsv"), sep = "\t", quote = FALSE, col.names = TRUE)
  fwrite(flagged_rows_table(svs_data), file.path(dir, "flagged_rows_svs_data.tsv"), sep = "\t", quote = FALSE, col.names = TRUE)
  write_session_provenance(dir, provenance)
  missing <- SESSION_FILES[!file.exists(file.path(dir, SESSION_FILES))]
  if (length(missing) > 0) stop("not written: ", paste(missing, collapse = ", "))
  invisible(dir)
}

# Save a session as one consistent snapshot: the current filter (which
# prepare_session_save() has checked is the last applied one), both flagged-row
# tables and provenance (from prepare_session_save()). All files are written to
# a hidden folder next to the session and then swapped in, so a failed save
# leaves no partial session and keeps the previous version of a re-saved one.
# Returns TRUE when saved; otherwise shows an error and returns FALSE.
save_session_data <- function(input, session_name, sessions_dir, snvs_data, svs_data, phenos, samples, sticky,
                              provenance) {
  fail <- function(why) {
    log_error(sprintf("[filtServer] Session '%s' not saved: %s", session_name, why))
    showNotification(sprintf("Session not saved: %s.", why), type = "error", duration = NULL)
    FALSE
  }
  if (!valid_session_name(session_name)) {
    return(fail("give it a name that does not start with '.' and contains no '/' or '\\'"))
  }
  if (is.null(provenance)) return(fail("its provenance is missing"))
  create_safe_dir(sessions_dir, sticky = sticky)
  session_dir <- file.path(sessions_dir, session_name)
  log_info(sprintf("[filtServer] Saving session: %s", session_name))

  filters_dt <- capture_filters(input, phenos, samples, flag_save_samples=TRUE, flag_save_hpo_panelapp=TRUE, flag_save_presaved_filter=TRUE)

  tag <- sprintf("%s-%s", Sys.getpid(), format(Sys.time(), "%Y%m%d%H%M%OS3"))
  tmp <- file.path(sessions_dir, sprintf(".%s.saving-%s", session_name, tag))
  old <- file.path(sessions_dir, sprintf(".%s.old-%s", session_name, tag))
  # Remove the temporary folders; the previous version only once a session is in place
  on.exit({
    unlink(tmp, recursive = TRUE)
    if (dir.exists(session_dir)) unlink(old, recursive = TRUE)
  }, add = TRUE)

  written <- tryCatch({
    if (!dir.create(tmp)) stop("cannot create ", tmp)
    write_session_files(tmp, filters_dt, snvs_data, svs_data, provenance)
    TRUE
  }, error = function(e) conditionMessage(e))
  if (!isTRUE(written)) return(fail(written))

  if (dir.exists(session_dir) && !file.rename(session_dir, old)) {
    return(fail(sprintf("cannot replace the existing session folder %s", session_dir)))
  }
  if (!file.rename(tmp, session_dir)) {
    if (dir.exists(old)) file.rename(old, session_dir)  # put the previous version back
    return(fail(sprintf("cannot move the new session into place at %s", session_dir)))
  }
  TRUE
}

save_filters <- function(input, phenos, file_path, samples, sticky) {
  filter_save_name <- input$filters_save_name
  filters_dt <- capture_filters(input, phenos, samples, flag_save_samples=TRUE, flag_save_hpo_panelapp=TRUE, flag_save_presaved_filter=FALSE)

  file_path <- create_safe_dir(file_path, sticky = sticky)

  # file_name = file_path + filter_save_name + .tsv
  file_name <- file.path(file_path, paste0(filter_save_name, ".tsv"))
  # add Label as the first row
  # try fwrite and catch errors
  tryCatch({
    fwrite(filters_dt, file = file_name, sep = "\t", quote = FALSE, col.names = FALSE)
  }, error = function(e) {
    log_error(sprintf("[filtServer] Failed to save filters: %s", e$message))
    showNotification(sprintf("Failed to save filters: %s", e$message), type = "error")
    return(NULL)
  })

}

delete_filters <- function(filter_name, file_path) {
  file_name <- file.path(file_path, paste0(filter_name, ".tsv"))
  if (file.exists(file_name)) {
    file.remove(file_name)
    message(sprintf("Deleted filter file: %s", file_name))
    return(TRUE)
  } else {
    message(sprintf("Filter file does not exist: %s", file_name))
    return(FALSE)
  }
}

update_flagged_rows <- function(original_dt, flagged_rows_file) {
  stopifnot(is.data.table(original_dt))  # must be data.table
  # Check required columns
  required_cols <- c("ID", "PRIORITY", "NOTES")
  missing_cols <- setdiff(required_cols, names(original_dt))
  if (length(missing_cols) > 0) {
    stop(sprintf("Original data is missing required columns: %s", paste(missing_cols, collapse = ", ")))
  }

  # Reset PRIORITY and NOTES in the original data.table
  original_dt[, PRIORITY := 0L]
  original_dt[, NOTES := NA_character_]
  original_dt[, PRIORITYFlag := as.logical(NA)]
  
  # Return early if no file
  if (!file.exists(flagged_rows_file)) {
    message("Flagged rows file does not exist. Returning original data.")
    return(copy(original_dt))
  }
  
  # Read flagged rows as data.table
  flagged_rows_dt <- fread(flagged_rows_file, sep = "\t", header = TRUE, na.strings = NULL, nThread = 8)
  flagged_rows_dt <- setDT(flagged_rows_dt)
  if (nrow(flagged_rows_dt) == 0) {
    message("Flagged rows file is empty. Returning original data.")
    return(copy(original_dt))
  }
  log_info(sprintf("Read %d flagged rows from file: %s", nrow(flagged_rows_dt), flagged_rows_file))
  
  # Type consistency
  if (!is.numeric(flagged_rows_dt$PRIORITY)) {
    flagged_rows_dt[, PRIORITY := as.numeric(PRIORITY)]
  }
  if (!is.character(flagged_rows_dt$NOTES)) {
    flagged_rows_dt[, NOTES := as.character(NOTES)]
    flagged_rows_dt[is.na(NOTES), NOTES := ""]
  }
  
  # Update only overlapping IDs and merge to retain only the original_dts rows
  # original_dt <- merge(
  #   original_dt[, !c("PRIORITY", "NOTES"), with = FALSE],
  #   flagged_rows_dt[, .(ID, PRIORITY, NOTES)],
  #   by = "ID",
  #   all.x = TRUE
  # )
  # Update only overlapping IDs and keep PRIORITY/NOTES for others
  original_dt[flagged_rows_dt, 
              `:=`(PRIORITY = i.PRIORITY, NOTES = i.NOTES), 
              on = "ID"]
  
  original_dt[, PRIORITYFlag := fifelse(
    is.na(PRIORITY) | PRIORITY == 0, NA,
    fifelse(PRIORITY > 0, TRUE, FALSE)
  )]

  log_info(sprintf("Updated flagged rows from file: %s", flagged_rows_file))
  return(original_dt)
}

load_session_data <- function(input, session_name, sessions_dir, snvs_data, svs_data, vep_consequences = NULL) {
  session_to_load <- sprintf("%s/%s", sessions_dir, session_name)
  log_info(sprintf("[filtServer] Loading session: %s", session_to_load))
  if (! dir.exists(session_to_load)) {
    showNotification("Session directory does not exist", type = "error")
    return(NULL)
  }
  filters_file <- file.path(session_to_load, "filters.tsv")
  if (!file.exists(filters_file)) {
    showNotification("filters.tsv file does not exist in session directory", type = "error")
    return(NULL)
  }
  filters_df <- read_filter_file(filters_file, vep_consequences)

  snv_flagged_rows_file <- file.path(session_to_load, "flagged_rows_snvs_data.tsv")
  if (file.exists(snv_flagged_rows_file)) {
    log_info("[filtServer][filter_dataset] Updating flagged rows for SNV data")
    snvs_data <- update_flagged_rows(snvs_data, snv_flagged_rows_file)
  }

  sv_flagged_rows_file <- file.path(session_to_load, "flagged_rows_svs_data.tsv")
  if (file.exists(sv_flagged_rows_file)) {
    log_info("[filtServer][filter_dataset] Updating flagged rows for SV data")
    svs_data <- update_flagged_rows(svs_data, sv_flagged_rows_file)
  }
  return(list(filters=filters_df, snvs_data=snvs_data, svs_data=svs_data))

}

delete_session_data <- function(session_name, sessions_dir) {
  session_to_delete <- sprintf("%s/%s", sessions_dir, session_name)
  log_info(sprintf("[filtServer] Deleting session: %s", session_to_delete))
  if (dir.exists(session_to_delete)) {
    unlink(session_to_delete, recursive = TRUE)
    log_info(sprintf("Deleted session directory: %s", session_to_delete))
    return(TRUE)
  } else {
    log_info(sprintf("Session directory does not exist: %s", session_to_delete))
    return(FALSE)
  }
}

clear_input_fields <- function(session) {
  updateSelectizeInput(session, "pre_saved_filters", selected = character(0))
  updateTextInput(session, "filters_save_name", value = "")
  updateSelectizeInput(session, "delete_pre_saved_filters", selected = character(0))
  updateSelectizeInput(session, "available_sessions", selected = character(0))
  updateTextInput(session, "session_name", value = "")
  updateSelectizeInput(session, "delete_sessions", selected = character(0))
}