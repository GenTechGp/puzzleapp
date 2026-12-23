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
    "N_Cohort_max" = input$n_cohort_max,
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
    # The old SV spellings of these keys (DEPRECATED_FILTER_KEYS) arrive renamed (with_reset())
    "gnomADv4 AF" = list(
      snv = list(func = updateSelectInput, id = "af", selected = TRUE, as_numeric = FALSE)
    ),
    "gnomADv4_AF" = list(
      snv = list(func = updateSelectInput, id = "af", selected = TRUE, as_numeric = FALSE)
    ),
    "SVlog_gnomAD_AF" = list(
      sv  = list(func = updateSelectInput, id = "sv_af", selected = TRUE, as_numeric = FALSE)
    ),
    "Use_AF" = list(
      snv = list(func = updateCheckboxInput, id = "use_af", value = TRUE, as_logical = TRUE)
    ),
    "N_Cohort_max" = list(
      snv = list(func = updateNumericInput, id = "n_cohort_max", value = TRUE, as_numeric = TRUE)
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

# Custom allele counts of a filter or session: its Custom_Allele_Counts
# ("sample_id:count;...", e.g. "S1:0-1;S2:0;S3:") as a named list sample_id ->
# count, "" for none. NULL unless its Inheritance is Custom. Split at the first
# ":" as puzzlecore_allele_counts_table() does.
filter_custom_allele_counts <- function(params) {
  if (!identical(params[["Inheritance"]], "Custom")) return(NULL)
  value <- params[["Custom_Allele_Counts"]]
  if (length(value) == 0 || is.na(value[1]) || !nzchar(value[1])) return(list())
  pairs <- trimws(strsplit(value[1], ";", fixed = TRUE)[[1]])
  pairs <- pairs[nzchar(pairs)]
  colon <- regexpr(":", pairs, fixed = TRUE)
  ids <- trimws(ifelse(colon > 0, substr(pairs, 1, colon - 1), pairs))
  counts <- trimws(ifelse(colon > 0, substr(pairs, colon + 1, nchar(pairs)), ""))
  stats::setNames(as.list(counts), ids)
}

# A saved session is exactly these files, always written together.
SESSION_FILES <- c("filters.tsv", "flagged_rows_snvs_data.tsv", "flagged_rows_svs_data.tsv", "provenance.json")

# Session names become folder names. A leading "." is reserved for the hidden
# folders used while saving (the session list does not show them).
valid_session_name <- function(name) {
  is.character(name) && length(name) == 1 && !is.na(name) && nzchar(trimws(name)) &&
    !grepl("[/\\\\]", name) && !startsWith(name, ".")
}

# Filter names (FEAT-02): the name typed for "Save filter" on the Filter tab,
# which becomes <name>.tsv in saved_filters, and the stem of a Combined Filter
# row (<stem>.tsv). Both are checked with valid_filter_name() and refused with
# FILTER_NAME_RULE, never rewritten. A letter or digit first rules out hidden
# files; no "/" or "\" keeps the file in its folder; no spaces or & | - ( ) !
# keeps the name an operand of a Combined Filter expression. Case-sensitive.
FILTER_NAME_PATTERN <- "^[A-Za-z0-9][A-Za-z0-9_.]*$"
FILTER_NAME_RULE <- "A filter name starts with a letter or digit and then uses only letters, digits, '_' and '.' (letters A-Z or a-z, no spaces)."

# TRUE when stem is one string that follows FILTER_NAME_RULE. useBytes: A-Z and
# a-z are the ASCII letters in every locale.
valid_filter_name <- function(stem) {
  is.character(stem) && length(stem) == 1 && !is.na(stem) &&
    grepl(FILTER_NAME_PATTERN, stem, useBytes = TRUE)
}

# ---------------------------------------------------------------------------
# Flagged rows (PRIORITY / NOTES) in saved sessions
# ---------------------------------------------------------------------------
# A flag is saved with its variant (CHROM, POS, REF, ALT) as well as its ID, and
# put back by the variant on load (BUG-14): an SNV ID carries the record's row
# number in the VCF, so it changes when records are added, removed or reordered
# (re-calling). The ID only breaks a tie between rows with the same variant.
# Rows from files saved before this ("legacy" rows, no variant) are placed by
# ID, as they always were. A flag that cannot be placed is kept and written
# back when the session is saved again (shared_store$unplaced_flags).

FLAG_KEY_COLS <- c("CHROM", "POS", "REF", "ALT")
FLAG_FILE_COLS <- c("ID", FLAG_KEY_COLS, "PRIORITY", "NOTES")

empty_flag_table <- function() {
  data.table(ID = character(0), CHROM = character(0), POS = integer(0), REF = character(0),
             ALT = character(0), PRIORITY = numeric(0), NOTES = character(0))
}

# Rows the user flagged (PRIORITY or NOTES set), as FLAG_FILE_COLS, followed by
# carried: flags of the loaded session that could not be placed. An empty table
# with the same columns when there are none, so the file is always written.
flagged_rows_table <- function(data, carried = NULL) {
  out <- empty_flag_table()
  if (!is.null(data) && all(c("ID", "PRIORITY", "NOTES") %in% names(data))) {
    flagged <- data[PRIORITY != 0 | NOTES != ""]
    col <- function(name, as) as(if (name %in% names(flagged)) flagged[[name]] else rep(NA, nrow(flagged)))
    out <- data.table(ID = as.character(flagged$ID), CHROM = col("CHROM", as.character), POS = col("POS", as.integer),
                      REF = col("REF", as.character), ALT = col("ALT", as.character),
                      PRIORITY = flagged$PRIORITY, NOTES = flagged$NOTES)
  }
  if (!is.null(carried) && nrow(carried) > 0) {
    out <- rbind(out, carried[, FLAG_FILE_COLS, with = FALSE])
  }
  out
}

# A saved flagged-rows file as FLAG_FILE_COLS; NULL when there is no file.
# Everything is read as text (CHROM "1" must stay "1"), then POS and PRIORITY
# become numbers. A missing column or an empty value is NA: a row without
# CHROM or POS (files from older versions, legacy rows written back) is placed
# by ID; an empty allele only matches an empty allele in the data.
read_flagged_rows <- function(path) {
  if (!file.exists(path)) return(NULL)
  dt <- fread(path, sep = "\t", header = TRUE, colClasses = "character", na.strings = NULL)
  for (col in setdiff(FLAG_FILE_COLS, names(dt))) set(dt, j = col, value = rep(NA_character_, nrow(dt)))
  dt <- dt[, FLAG_FILE_COLS, with = FALSE]
  for (col in c(FLAG_KEY_COLS, "ID")) set(dt, i = which(dt[[col]] == ""), j = col, value = NA_character_)
  set(dt, j = "POS", value = suppressWarnings(as.integer(dt$POS)))
  set(dt, j = "PRIORITY", value = suppressWarnings(as.numeric(dt$PRIORITY)))
  dt[]
}

# Where each saved flag goes in data. Returns flags with data_row (NA when not
# placed), how and candidates (IDs of the rows with the variant, when several).
# how: "variant"; "variant+ID" (several rows with the variant, the saved ID
# picked one); "ID" (legacy row); "ambiguous" (several rows with the variant,
# none with the saved ID); "not found"; "same row" (an earlier flag in the file
# is already on that row).
place_flags <- function(data, flags) {
  flags <- copy(flags)
  flags[, `:=`(flag_no = .I, data_row = NA_integer_, how = NA_character_, candidates = NA_character_)]
  if (nrow(flags) == 0) return(flags)
  rows <- data.table(ID = as.character(data$ID), data_row = seq_len(nrow(data)))
  for (col in FLAG_KEY_COLS) {
    v <- if (col %in% names(data)) data[[col]] else rep(NA, nrow(data))
    set(rows, j = col, value = if (col == "POS") as.integer(v) else as.character(v))
  }
  # a missing allele (REF/ALT empty in the data when it was saved) matches a missing allele: joins match NA to NA
  keyed <- flags[, !is.na(CHROM) & !is.na(POS)]

  if (any(keyed)) {
    hits <- rows[flags[keyed, .(flag_no, flag_id = ID, CHROM, POS, REF, ALT)],
                 on = FLAG_KEY_COLS, nomatch = NULL, allow.cartesian = TRUE]
    res <- hits[, {
      if (.N == 1L) list(row = data_row, how = "variant", cand = NA_character_)
      else {
        pick <- data_row[which(ID == flag_id[1])]
        cand <- paste(ID, collapse = ", ")
        if (length(pick) == 1L) list(row = pick, how = "variant+ID", cand = cand)
        else list(row = NA_integer_, how = "ambiguous", cand = cand)
      }
    }, by = flag_no]
    flags[res, on = "flag_no", `:=`(data_row = i.row, how = i.how, candidates = i.cand)]
    flags[keyed & is.na(how), how := "not found"]
  }
  if (any(!keyed)) {
    flags[!keyed, data_row := rows$data_row[match(ID, rows$ID, incomparables = NA)]]
    flags[!keyed, how := fifelse(is.na(data_row), "not found", "ID")]
  }
  taken <- !is.na(flags$data_row) & duplicated(flags$data_row)
  flags[taken, `:=`(data_row = NA_integer_, how = "same row")]
  flags[]
}

# Flags place_flags() could not place, as FLAG_FILE_COLS (to write back on save).
unplaced_flags <- function(placed) {
  if (is.null(placed)) return(NULL)
  placed[is.na(data_row), FLAG_FILE_COLS, with = FALSE]
}

# Count the flags in a saved session whose flagged-rows files come from a version
# before flags were saved with their variant (no CHROM/POS/REF/ALT columns).
# 0 when the session has none, or does not exist.
legacy_flag_count <- function(session_dir) {
  n <- 0L
  for (f in file.path(session_dir, c("flagged_rows_snvs_data.tsv", "flagged_rows_svs_data.tsv"))) {
    if (!file.exists(f)) next
    dt <- fread(f, sep = "\t", header = TRUE, colClasses = "character", na.strings = NULL)
    if (!all(FLAG_KEY_COLS %in% names(dt))) n <- n + nrow(dt)
  }
  n
}

# Paragraphs of the pop-up before saving over session `name`, which has
# n_legacy flags saved by row ID only (legacy_flag_count()). It says what
# replaces them: the session on screen, loaded from session `loaded` (NULL when
# none was loaded since Load Data), with n_on_rows flags on rows and n_kept kept
# from the loaded session that could not be placed. The caution about flags
# placed by ID only concerns the session's own flags, so only when loaded is name.
overwrite_session_prompt <- function(name, n_legacy, loaded = NULL, n_on_rows = 0L, n_kept = 0L) {
  head <- sprintf("Session '%s' was saved by an older version of puzzleapp, which recorded its %d flag(s) by row ID only.", name, n_legacy)
  flags <- function(where) {
    bits <- c(if (n_on_rows > 0) sprintf("%d flag(s) on %s, each saved with its variant (CHROM, POS, REF, ALT)", n_on_rows, where),
              if (n_kept > 0) sprintf("%d kept that could not be placed", n_kept))
    if (length(bits) == 0) "no flags" else paste(bits, collapse = ", and ")
  }
  keep <- sprintf("Cancel and save under a new name to keep '%s'.", name)
  if (identical(loaded, name)) {
    c(sprintf("%s Saving replaces them with %s.", head, if (n_on_rows > 0) paste("the", flags("the rows now")) else flags("")),
      paste("If the variants were re-called since that session was saved, flags placed by ID may be on the wrong rows.",
            "Check them first, or Cancel and save under a new name to keep the original."))
  } else if (!is.null(loaded)) {
    c(sprintf("%s Saving replaces it with what is on screen now (loaded from session '%s'): %s.", head, loaded, flags("rows")), keep)
  } else {
    c(sprintf("%s Saving replaces it with what is on screen now: the filters and %s.", head, flags("rows")), keep)
  }
}

# Write all SESSION_FILES into dir; stops if any is missing afterwards.
# carried: list(SNV, SV) of flags kept from the loaded session (unplaced_flags()).
write_session_files <- function(dir, filters_dt, snvs_data, svs_data, provenance, carried = NULL) {
  fwrite(filters_dt, file.path(dir, "filters.tsv"), sep = "\t", quote = FALSE, col.names = FALSE)
  fwrite(flagged_rows_table(snvs_data, carried$SNV), file.path(dir, "flagged_rows_snvs_data.tsv"), sep = "\t", quote = FALSE, col.names = TRUE)
  fwrite(flagged_rows_table(svs_data, carried$SV), file.path(dir, "flagged_rows_svs_data.tsv"), sep = "\t", quote = FALSE, col.names = TRUE)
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
# carried: list(SNV, SV) of flags kept from the loaded session because they
# could not be placed (shared_store$unplaced_flags); written back with the rest.
# Returns TRUE when saved; otherwise shows an error and returns FALSE.
save_session_data <- function(input, session_name, sessions_dir, snvs_data, svs_data, phenos, samples, sticky,
                              provenance, carried = NULL) {
  fail <- function(why) {
    log_error(sprintf("[filtServer] Session '%s' not saved: %s", session_name, why))
    notify(sprintf("Session not saved: %s.", why), type = "error", duration = NULL)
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
    write_session_files(tmp, filters_dt, snvs_data, svs_data, provenance, carried)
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

# Save the Filter tab's values as <input$filters_save_name>.tsv in file_path
# (the work dir's saved_filters folder, created if missing). A name that breaks
# FILTER_NAME_RULE is refused before anything is created or written.
# Returns TRUE when saved; otherwise shows an error and returns FALSE.
save_filters <- function(input, phenos, file_path, samples, sticky) {
  name <- input$filters_save_name
  fail <- function(why) {
    log_error(sprintf("[filtServer] Filters not saved: %s", why))
    notify(sprintf("Filters not saved: %s", why), type = "error", duration = NULL)
    FALSE
  }
  if (!valid_filter_name(name)) {
    given <- is.character(name) && length(name) == 1 && !is.na(name) && nzchar(name)
    return(fail(paste(if (given) sprintf("'%s' is not a valid name.", name) else "type a name.", FILTER_NAME_RULE)))
  }
  filters_dt <- capture_filters(input, phenos, samples, flag_save_samples=TRUE, flag_save_hpo_panelapp=TRUE, flag_save_presaved_filter=FALSE)

  create_safe_dir(file_path, sticky = sticky)
  if (!dir.exists(file_path)) return(fail(sprintf("cannot create the folder %s.", file_path)))

  file_name <- file.path(file_path, paste0(name, ".tsv"))
  written <- tryCatch({
    fwrite(filters_dt, file = file_name, sep = "\t", quote = FALSE, col.names = FALSE)
    TRUE
  }, error = function(e) conditionMessage(e))
  if (!isTRUE(written)) return(fail(written))
  log_info(sprintf("[filtServer] Filters saved: %s", file_name))
  TRUE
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

# Clear PRIORITY/NOTES in original_dt (by reference) and put the flags from a
# saved flagged-rows file back on their rows (place_flags()). Returns the
# placement: one row per saved flag, with data_row and how.
update_flagged_rows <- function(original_dt, flagged_rows_file) {
  stopifnot(is.data.table(original_dt))  # must be data.table
  # Check required columns
  required_cols <- c("ID", "PRIORITY", "NOTES")
  missing_cols <- setdiff(required_cols, names(original_dt))
  if (length(missing_cols) > 0) {
    stop(sprintf("Original data is missing required columns: %s", paste(missing_cols, collapse = ", ")))
  }

  original_dt[, PRIORITY := 0L]
  original_dt[, NOTES := NA_character_]
  original_dt[, PRIORITYFlag := as.logical(NA)]

  flags <- read_flagged_rows(flagged_rows_file)
  if (is.null(flags)) flags <- empty_flag_table()
  log_info(sprintf("Read %d flagged rows from file: %s", nrow(flags), flagged_rows_file))
  placed <- place_flags(original_dt, flags)

  on_row <- placed[!is.na(data_row)]
  if (nrow(on_row) > 0) {
    set(original_dt, i = on_row$data_row, j = "PRIORITY", value = as.integer(on_row$PRIORITY))
    set(original_dt, i = on_row$data_row, j = "NOTES", value = on_row$NOTES)
  }
  original_dt[, PRIORITYFlag := fifelse(
    is.na(PRIORITY) | PRIORITY == 0, NA,
    fifelse(PRIORITY > 0, TRUE, FALSE)
  )]
  placed
}

# A loaded session's flags: counts per outcome, a caution when flags were placed
# by ID on data that may have changed, and log lines for flags placed by ID
# among rows with the same variant and for flags not placed.
# placed: list(SNV, SV) of place_flags() results (NULL when not loaded).
# case_status: list(SNV, SV) of case_file_status() values. A flag placed by ID
# (legacy row, or a variant on several rows) is only sure to be on its row when
# the data file is the one the session was saved with ("unchanged").
# Returns list(message, warning, details), or NULL when the session has no flags.
flag_placement_report <- function(name, placed, case_status = list()) {
  labels <- c(SNV = "SNVs", SV = "SVs")
  data_label <- c(SNV = "SNV data", SV = "SV data")
  outcome <- c(`not found` = "not found", ambiguous = "ambiguous (several rows have the variant)",
               `same row` = "on a row another flag already has")
  parts <- character(0); reasons <- character(0); details <- character(0); n_kept <- 0L; n_legacy <- 0L
  short <- function(x) ifelse(is.na(x), "?", ifelse(nchar(x) > 20, paste0(substr(x, 1, 20), "..."), x))
  for (k in names(labels)) {
    p <- placed[[k]]
    if (is.null(p) || nrow(p) == 0) next
    n <- function(h) sum(p$how %in% h)
    by_id <- c(if (n("ID") > 0) sprintf("%d by ID: saved by an older version", n("ID")),
               if (n("variant+ID") > 0) sprintf("%d by ID among rows with the same variant", n("variant+ID")))
    bits <- sprintf("%d placed%s", n(c("variant", "variant+ID", "ID")),
                    if (length(by_id)) sprintf(" (%s)", paste(by_id, collapse = "; ")) else "")
    for (h in names(outcome)) if (n(h) > 0) bits <- c(bits, sprintf("%d %s", n(h), outcome[[h]]))
    parts <- c(parts, sprintf("%s %s", labels[[k]], paste(bits, collapse = ", ")))
    n_legacy <- n_legacy + n("ID")
    if (length(by_id) > 0) {
      status <- case_status[[k]] %||% "unknown"
      if (identical(status, "changed")) reasons <- c(reasons, sprintf("the %s changed since it was saved", data_label[[k]]))
      if (identical(status, "unknown")) reasons <- c(reasons, sprintf("the %s could not be compared with the one the session was saved with", data_label[[k]]))
    }
    # the same variant more than once: the saved ID picked the row (exact while
    # the records are unchanged; after a re-call possibly the other copy)
    tie <- p[how == "variant+ID"]
    if (nrow(tie) > 0) {
      details <- c(details, sprintf("[filtServer] Session '%s': %s flag placed on %s by its ID; rows with the variant: %s",
                                    name, k, tie$ID, tie$candidates))
    }
    lost <- p[is.na(data_row)]
    n_kept <- n_kept + nrow(lost)
    if (nrow(lost) > 0) {
      details <- c(details, sprintf(
        "[filtServer] Session '%s': %s flag not placed (%s): ID %s, %s, PRIORITY %s%s%s",
        name, k, lost$how, lost$ID,
        ifelse(is.na(lost$CHROM), "variant not recorded (older version)",
               sprintf("%s:%s %s>%s", lost$CHROM, lost$POS, short(lost$REF), short(lost$ALT))),
        lost$PRIORITY,
        ifelse(!is.na(lost$NOTES) & lost$NOTES != "", ", with notes", ""),  # the text stays out of the log (clinical notes)
        ifelse(is.na(lost$candidates), "", sprintf("; rows with the variant: %s", lost$candidates))))
    }
  }
  if (length(parts) == 0) return(NULL)
  msg <- sprintf("Session '%s' flags: %s.", name, paste(parts, collapse = "; "))
  if (length(reasons) > 0) {
    msg <- paste(msg, sprintf("Flags placed by ID may be on the wrong rows if the variants were re-called (%s): check them.%s",
                              paste(reasons, collapse = "; "),
                              if (n_legacy > 0) " Saving the session records each flag's variant." else ""))
  }
  if (n_kept > 0) {
    msg <- paste(msg, sprintf("The %d flag(s) that could not be placed are listed in the log and kept: saving the session writes them back.", n_kept))
  }
  list(message = msg, warning = length(reasons) > 0 || n_kept > 0, details = details)
}

# Show flag_placement_report() for a loaded session and log its details. The
# caution about flags placed by ID uses the case-data comparison of the
# session's provenance.json.
notify_session_flags <- function(name, session_dir, placed, shared_store) {
  saved <- tryCatch(read_session_provenance(session_dir), error = function(e) NULL)
  report <- tryCatch({
    status <- lapply(c(SNV = "snvs_tsv", SV = "svs_tsv"), function(key)
      case_file_status(saved, shared_store$provenance_inputs, key))
    flag_placement_report(name, placed, status)
  }, error = function(e) {
    log_error(sprintf("[filtServer] Session '%s': flag report failed: %s", name, conditionMessage(e)))
    NULL
  })
  if (is.null(report)) {
    removeNotification(SESSION_FLAGS_NOTE_ID)  # no flags: not the box of a previous load either
    return(invisible(NULL))
  }
  log_info(report$message)
  for (line in report$details) log_info(line)
  show_session_note(report$message, warning = report$warning, id = SESSION_FLAGS_NOTE_ID)
  invisible(report)
}

# Puts the session's flags on snvs_data and svs_data (by reference) and returns
# list(filters, flags), where flags is list(SNV, SV) of update_flagged_rows()
# placements (NULL for a table without a flags file); or NULL when the session
# cannot be read.
load_session_data <- function(input, session_name, sessions_dir, snvs_data, svs_data, vep_consequences = NULL) {
  session_to_load <- sprintf("%s/%s", sessions_dir, session_name)
  log_info(sprintf("[filtServer] Loading session: %s", session_to_load))
  if (! dir.exists(session_to_load)) {
    notify("Session directory does not exist", type = "error")
    return(NULL)
  }
  filters_file <- file.path(session_to_load, "filters.tsv")
  if (!file.exists(filters_file)) {
    notify("filters.tsv file does not exist in session directory", type = "error")
    return(NULL)
  }
  filters_df <- read_filter_file(filters_file, vep_consequences)

  flags <- list(SNV = NULL, SV = NULL)
  snv_flagged_rows_file <- file.path(session_to_load, "flagged_rows_snvs_data.tsv")
  if (file.exists(snv_flagged_rows_file)) {
    log_info("[filtServer][filter_dataset] Updating flagged rows for SNV data")
    flags$SNV <- update_flagged_rows(snvs_data, snv_flagged_rows_file)
  }

  sv_flagged_rows_file <- file.path(session_to_load, "flagged_rows_svs_data.tsv")
  if (file.exists(sv_flagged_rows_file)) {
    log_info("[filtServer][filter_dataset] Updating flagged rows for SV data")
    flags$SV <- update_flagged_rows(svs_data, sv_flagged_rows_file)
  }
  return(list(filters=filters_df, flags=flags))

}

# A filter as key = value (read_filter_file(), with_reset()) as a filter table
# for puzzlecore_parse_filter_table(). PanelApp list names missing from
# panel_app_genes are left out, as the restored dropdowns leave them out (the
# load says so); the rest is unchanged.
filter_table_of <- function(params, panel_app_genes) {
  values <- vapply(params, function(v) if (length(v) == 0) NA_character_ else as.character(v[1]), "")
  known <- if (!is.null(panel_app_genes) && "Level4" %in% names(panel_app_genes)) unique(panel_app_genes$Level4)
  for (i in which(names(values) %in% c("PanelApp_Genes", "Substract_PanelApp_Gene_Lists"))) {
    if (is.null(known) || is.na(values[i])) next
    lists <- trimws(unlist(strsplit(values[i], "[;]+")))
    lists <- lists[nzchar(lists)]
    if (!all(lists %in% known)) values[i] <- paste(lists[lists %in% known], collapse = ";")
  }
  data.table::data.table(V1 = names(values), V2 = unname(values))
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