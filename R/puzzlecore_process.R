add_extra_columns <- function(dt, snv = TRUE) {
  # Return NULL immediately if input is NULL
  if (is.null(dt)) return(NULL)

  # Define extra columns with their default types
  extra_columns <- list(
    NOTES = NA_character_,
    PRIORITY = 0L,            # integer
    HPO_COUNT = 0L,        # numeric
    HPO_ID = NA_character_,
    INHERITANCE = NA_character_,
    PANEL_APP = NA_character_,
    PRIORITYFlag = as.logical(NA),           # logical later
    clinvar_override = FALSE,       # logical
    spliceai_override = FALSE      # logical
  )
  # The SpliceAI delta scores this flag derives from are SNV-only, so on the SV
  # table it could never be anything but FALSE.
  if (!snv) extra_columns$spliceai_override <- NULL
  # Add any missing columns
  for (col in names(extra_columns)) {
    if (!(col %in% names(dt))) {
      dt[[col]] <- rep(extra_columns[[col]], nrow(dt))
    }
  }
  dt
}

# Per-sample bases a table may lack because preprocessing only started writing
# them later: PS (phase set, BUG-13). A TSV made before that still loads,
# without the columns; re-running run_preprocess() adds them.
OPTIONAL_SUFFIX_BASES <- c("PS")

# The NA of a table_schema default_type (integer, float, string)
schema_na <- function(dtype) {
  if (dtype == "integer") NA_integer_ else if (dtype == "float") NA_real_ else NA_character_
}

check_data <- function(label, data, table_schema) {
  table_schema[, has_suffix := as.integer(has_suffix)]
  orig_names <- names(data)

  # 1) Add missing non-suffix columns (fixed)
  fixed_names <- table_schema[has_suffix == 0, name]
  missing_fixed <- setdiff(fixed_names, orig_names)
  if (length(missing_fixed)) {
    for (nm in missing_fixed) {
      # An invented column holds no data, so use a typed NA rather than 0: for a
      # distance or a coordinate 0 is a real value and would be read as one.
      # Matches the NA_* placeholders treat_svlog() uses for its own columns.
      data[, (nm) := schema_na(table_schema[name == nm, default_type][1])]
    }
  }

  # 2) Check suffix columns exist (error if any base missing)
  # has_suffix == 1 rows hold the base name; the real columns are <base>_<code>.
  suffix_bases <- unique(table_schema[has_suffix == 1, name])

  prefixes <- if (length(suffix_bases)) paste0(suffix_bases, "_") else character(0)
  base_has_cols <- function(base) any(startsWith(orig_names, paste0(base, "_")))
  missing_bases <- suffix_bases[!vapply(suffix_bases, base_has_cols, logical(1))]
  absent_optional <- intersect(missing_bases, OPTIONAL_SUFFIX_BASES)
  missing_bases <- setdiff(missing_bases, OPTIONAL_SUFFIX_BASES)
  if (length(missing_bases)) {
    stop("Missing required suffix columns for base(s): ", paste(missing_bases, collapse = ", "))
  }

  # 3) Drop any other columns
  starts_with_any <- function(x, prefs) {
    if (!length(prefs)) return(rep(FALSE, length(x)))
    out <- rep(FALSE, length(x))
    for (p in prefs) out <- out | startsWith(x, p)
    out
  }
  allowed_existing <- unique(c(intersect(fixed_names, orig_names), orig_names[starts_with_any(orig_names, prefixes)]))
  dropped_cols <- setdiff(orig_names, allowed_existing)

  # Final columns: allowed existing + the newly added fixed columns, in that
  # order. Dropped and reordered in place: data[, ..keep_final] copied every
  # column on every load (FEAT-09), though a preprocessed TSV drops nothing.
  # As that subset did, the first of a repeated name is kept.
  keep_final <- unique(c(allowed_existing, missing_fixed))
  drop_at <- which(!names(data) %in% keep_final | duplicated(names(data)))
  if (length(drop_at)) data[, (drop_at) := NULL]
  data.table::setcolorder(data, keep_final)

  cat(sprintf("Data check for %s:\n", label))
  cat(sprintf("Missing columns added: %d\n", length(missing_fixed)))
  # print missing columns added
  if (length(missing_fixed) > 0) {
    cat("Added missing columns:\n")
    for (col in missing_fixed) {
      cat(" - ", col, "\n")
    }
  }
  cat(sprintf("Columns dropped: %d\n", length(dropped_cols)))
  if (length(dropped_cols) > 0) {
    cat("Dropped columns:\n")
    for (col in dropped_cols) {
      cat(" - ", col, "\n")
    }
  }
  if (length(absent_optional)) {
    cat(sprintf("Optional per-sample columns absent: %s (TSV preprocessed before they were added; re-run run_preprocess() to get them)\n",
                paste(absent_optional, collapse = ", ")))
  }

  # Report columns whose type does not match the schema (no conversion), and
  # give a column with no values the schema's type: fread reads an all-missing
  # column as logical, so a prefiltered dataset (a run_pipeline() output, where
  # a column can be empty in the rows kept) would otherwise hold another type
  # than the full table, and a 0-row table would have no character GENE_SYMBOL.
  empty_cols <- character(0)
  type_msgs  <- character(0)
  for (nm in names(data)) {
    # per-sample columns are <base>_<code>; look their type up under the base
    schema_name <- if (nm %in% fixed_names) nm else sub("_[0-9]+$", "", nm)
    expected_type <- table_schema[name == schema_name, default_type]
    if (length(expected_type) == 0) next  # skip columns not in schema
    # A whole-length value, as := with a single NA keeps the column logical
    if (is.logical(data[[nm]]) && all(is.na(data[[nm]]))) {
      data.table::set(data, j = nm, value = rep(schema_na(expected_type[1]), nrow(data)))
    }
    # An all-missing column is absent data, not a type error, so report it
    # separately. Placeholders added above are empty by construction and
    # already reported.
    if (nrow(data) > 0 && !nm %in% missing_fixed && all(is.na(data[[nm]]))) {
      empty_cols <- c(empty_cols, nm)
      next
    }
    actual_type <- class(data[[nm]])[1]
    type_match <- FALSE
    if (expected_type == "integer" && actual_type %in% c("integer", "integer64")) {
      type_match <- TRUE
    } else if (expected_type == "float" &&
               actual_type %in% c("numeric", "double", "integer", "integer64")) {
      # float is the wider declaration: whole-numbered data still satisfies it
      type_match <- TRUE
    } else if (expected_type == "string" && actual_type %in% c("character", "factor")) {
      type_match <- TRUE
    }
    if (!type_match) {
      type_msgs <- c(type_msgs, sprintf("Column '%s' has type '%s' but expected '%s'",
                                        nm, actual_type, expected_type))
    }
  }
  cat(sprintf("Columns empty (all values missing): %d\n", length(empty_cols)))
  if (length(empty_cols) > 0) {
    cat("Empty columns:\n")
    for (col in empty_cols) {
      cat(" - ", col, "\n")
    }
  }
  for (msg in type_msgs) {
    cat("Warning: ", msg, "\n", sep = "")
  }

  return(data)
}


treat_svlog <- function(data, svlog_db) {
  # add dummy rows for ClinVar, InternalCohort, ONT1000G, gnomAD, gnomAD_AF_max, ONT1000G_carriers_max, Internal_carriers_max, Internal_families_max, ClinVar_CLASS
  sv_extra_cols <- list(
    ClinVar = NA_character_,
    ClinVar_CLASS = NA_character_,
    gnomAD = NA_character_,
    gnomAD_AF_max = NA_real_,
    InternalCohort = NA_character_,
    Internal_carriers_max = NA_integer_,
    Internal_families_max = NA_integer_,
    ONT1000G = NA_character_,
    ONT1000G_carriers_max = NA_integer_
  )
  for (col in names(sv_extra_cols)) {
    if (!(col %in% names(data))) {
      data[[col]] <- rep(sv_extra_cols[[col]], nrow(data))
    }
  }
  data_before_svlog <- data
  dt <- data.table::as.data.table(svlog_db)
  dt[, carriers := {
    h <- ifelse(is.na(HET), 0L, as.integer(HET))
    m <- ifelse(is.na(HOM), 0L, as.integer(HOM))
    out <- h + m
    both_na <- is.na(HET) & is.na(HOM)
    out[both_na] <- NA_integer_
    out
  }]
  agg_min <- dt[
    ,
    .(
      gnomAD_AF_max = safe_max_num(AF[SRC == "gnomAD"]),
      ont1000g_max_carriers = safe_max_int(carriers[SRC %in% c("ONT1000G","1000g")]),
      internal_max_carriers = safe_max_int(carriers[SRC %in% c("InternalCohort","internal")]),
      internal_max_families = safe_max_int(NUM_FAMS[SRC %in% c("InternalCohort","internal")]),
      clinvar_labels = paste(unique(CLNSIG[SRC == "ClinVar"]), collapse = ";"),
      pass_svlog = TRUE
    ),
    by = svlog_id
  ]

  svlog_summary <- make_svlog_wide_summary(dt, agg_min)
  data.table::setDT(svlog_summary)
  data <- data[svlog_summary[, .(ID)], on = "ID", nomatch = 0L]
  cols <- setdiff(intersect(names(data), names(svlog_summary)), "ID")
  data[svlog_summary, on = "ID", (cols) := mget(paste0("i.", cols))]

  ids_no_svlog <- setdiff(
    unique(data_before_svlog$ID),
    unique(svlog_db$ID)
  )
  if (length(ids_no_svlog) > 0) {
    rescued <- data_before_svlog[ID %in% ids_no_svlog]
    # bind them back; they will have NA in the SVlog columns
    data <- data.table::rbindlist(
      list(data, rescued),
      use.names = TRUE,
      fill = TRUE
    )
  }
  return(data)
}

# export the functino in roxygen
#' Read Variant TSV with Extra Columns
#' This function reads a variant TSV file and adds extra columns if they are missing.
#' @param file_path The path to the variant TSV file.
#' @param nthreads The number of threads to use for reading the file.
#' @param snv Logical indicating if the file is for SNVs (TRUE) or SVs (FALSE).
#' @param add_svlog_columns Logical indicating whether to add SVlog-specific columns (only for SVs).
#' @param svlog_db Optional path to the SVlog database.
#' @return A data.table containing the variant data with extra columns added.
#' @examples
#' # variant_data <- puzzlecore_read_variant_tsv("path/to/variant_file.tsv", nthreads = 4)
#' @export
puzzlecore_read_variant_tsv <- function(file_path, nthreads, snv=TRUE, add_svlog_columns = FALSE, svlog_db = NULL) {
    # data <- data.table::fread(file_path, nThread = nthreads, na.strings = c("", ".", "NA"), nrows = 2000)
    data <- data.table::fread(file_path, nThread = nthreads, na.strings = c("", ".", "NA"))
    if (is.null(data)) {
      data <- data.table::data.table()
      return(data)
    }
    # rename columns VEP_CONSEQUENCE to CONSEQUENCE if available
    if ("CONSEQUENCE" %in% names(data)) {
      setnames(data, "CONSEQUENCE", "VEP_CONSEQUENCE")
    }
    if (snv){
      table_schema <- fread(system.file("extdata", "db", "table_schema", "snv_colnames.tsv", package = "puzzleapp"), nThread = nthreads)
      data <- check_data("snv", data, table_schema)
    } else {
      table_schema <- fread(system.file("extdata", "db", "table_schema", "sv_colnames.tsv", package = "puzzleapp"), nThread = nthreads)
      data <- check_data("sv", data, table_schema)
    }

    data <- add_extra_columns(data, snv = snv)

    # CONSEQUENCE column has & symbol. replace with ;
    if ("VEP_CONSEQUENCE" %in% names(data)) {
      data[, VEP_CONSEQUENCE := gsub("&", ";", VEP_CONSEQUENCE)]
    }

    # Fix CLINVAR empty values
    if ("CLINVAR" %in% names(data)) {
      # Step 1: convert to character first (safe replacement)
      data[, CLINVAR := as.character(CLINVAR)]
      
      # Step 2: replace NA or empty
      data[is.na(CLINVAR) | CLINVAR == "", CLINVAR := "Not_available"]
    }

    factor_cols <- c("VAR_TYPE", "CHROM", "VEP_CONSEQUENCE", "CLINVAR")
    # factor_cols <- c("VAR_TYPE", "CHROM", "CONSEQUENCE", "CLINVAR","GENE_ID", "GENE_SYMBOL")
    for (col in factor_cols) {
      if (col %in% names(data)) data[, (col) := as.factor(get(col))]
    }
    # and any column that starts with GT_
    gt_cols <- grep("^GT_", names(data), value = TRUE)
    for (col in gt_cols) {
      data[, (col) := as.factor(get(col))]
    }

    # if INTRON_LENGTH exists, ensure it's numeric; allow NA coercion
    if ("INTRON_LENGTH" %in% names(data)) {
      data[, INTRON_LENGTH := suppressWarnings(as.numeric(INTRON_LENGTH))]
    }

    if (add_svlog_columns) {
      data <- treat_svlog(data, svlog_db)
      
    }
    return(data)
}

# export the function in roxygen
#' Load and Process PanelApp Data
#' This function loads PanelApp data from a specified file and processes it to extract relevant information.
#' @param file The path to the PanelApp data file.
#' @return A data.table containing the processed PanelApp gene data.
#' @examples
#' # panel_app_genes <- puzzlecore_load_panel_app_data("path/to/panelapp_file.tsv")
#' # Sources is replaced by the rating in GEL_Status:
#' # GEL_Status  -> Sources
#' # ----------------------
#' # 3           -> "Green"
#' # 2           -> "Amber"
#' # 1           -> "Red"
#' # other       -> NA (Unclassified)
#' @export
puzzlecore_load_panel_app_data <- function(file) {
  stopifnot(file.exists(file))
  # read as data.table and ensure it's data.table-aware
  panel_app <- data.table::fread(file, header = TRUE, data.table = TRUE, nThread = nthreads)
  # required columns
  required_cols <- c("Entity_Name", "Sources", "Level4", "Model_Of_Inheritance", "GEL_Status")
  missing <- setdiff(required_cols, names(panel_app))
  if (length(missing) > 0) {
    warning("Missing required columns in PanelApp file: ", paste(missing, collapse = ", "))
    return(NULL)
  }
  # keep all the columns (not only the required ones)
  panel_app_genes <- data.table::copy(panel_app)
  # The rating is GEL_Status, PanelApp's current rating of the entity in the
  # panel (3 = Green, 2 = Amber, 1 = Red), the colour PanelApp itself shows.
  # Sources lists every evidence name, alphabetically, so it can hold several
  # "Expert Review <colour>" entries and is not used for the rating. Sources
  # is replaced by the colour, which the Filter tab's gene boxes match on.
  gel_colours <- c("3" = "Green", "2" = "Amber", "1" = "Red")
  panel_app_genes[, Sources := unname(gel_colours[as.character(GEL_Status)])]
  panel_app_genes[, Model_Of_Inheritance := tstrsplit(panel_app$Model_Of_Inheritance, ",")[[1]]]
  panel_app_genes <- as.data.table(panel_app_genes)
  panel_app_genes
}

# Gene symbol overlap between variant data (A), PanelApp genes (B) and
# phenotype genes (C). Matching is case-insensitive; each symbol is reported as
# spelled in the first of A, B, C that contains it. Returns a named list of the
# seven Venn regions, each a sorted character vector.
# If `query` is given (e.g. user-typed genes), all sets are restricted to it and
# an eighth region "none" holds query symbols found in none of A, B, C.
gene_symbol_overlap <- function(data_symbols, panelapp_symbols, phenotype_symbols, query = NULL) {
  clean <- function(s) {
    s <- unique(as.character(s))
    s[!is.na(s) & nzchar(s)]
  }
  a <- clean(data_symbols)
  b <- clean(panelapp_symbols)
  c <- clean(phenotype_symbols)
  q <- character(0)
  if (!is.null(query)) {
    q <- clean(query)
    a <- a[toupper(a) %in% toupper(q)]
    b <- b[toupper(b) %in% toupper(q)]
    c <- c[toupper(c) %in% toupper(q)]
  }
  all <- c(a, b, c, q)
  all <- all[!duplicated(toupper(all))]
  key <- toupper(all)
  in_a <- key %in% toupper(a)
  in_b <- key %in% toupper(b)
  in_c <- key %in% toupper(c)
  region <- function(sel) sort(all[sel])
  regions <- list(
    "data+PanelApp+phenotype" = region(in_a & in_b & in_c),
    "data+PanelApp only"      = region(in_a & in_b & !in_c),
    "data+phenotype only"     = region(in_a & !in_b & in_c),
    "PanelApp+phenotype only" = region(!in_a & in_b & in_c),
    "data only"               = region(in_a & !in_b & !in_c),
    "PanelApp only"           = region(!in_a & in_b & !in_c),
    "phenotype only"          = region(!in_a & !in_b & in_c)
  )
  if (!is.null(query)) regions[["none"]] <- region(!in_a & !in_b & !in_c)
  regions
}

# Gene symbols of the reference tables used by the overlap reports.
reference_gene_symbols <- function(panel_app_genes, phenotype_data) {
  panelapp_symbols <- character(0)
  if (!is.null(panel_app_genes) && "Entity_Name" %in% names(panel_app_genes)) {
    # STR/region entities are named e.g. ATXN1_SCA1_CAG, not by gene symbol
    panelapp_symbols <- if ("Entity_type" %in% names(panel_app_genes)) {
      panel_app_genes[Entity_type == "gene", Entity_Name]
    } else {
      panel_app_genes$Entity_Name
    }
  }
  phenotype_symbols <- if (!is.null(phenotype_data) && "gene_symbol" %in% names(phenotype_data)) phenotype_data$gene_symbol else character(0)
  list(panelapp = panelapp_symbols, phenotype = phenotype_symbols)
}

# Check the user-typed gene boxes and log the outcome. Matching is case-insensitive;
# a name counts as recognised if it is in the SNV/SV data, PanelApp or phenotype genes.
# - Custom genes are matched against the variant data, so report those without
#   variants. One found only in PanelApp is flagged as possibly an outdated name
#   (neither the data nor the phenotype table uses it).
# - Subtract genes only remove genes from the selected PanelApp panels, so report
#   those not in the selected panels (no effect).
# Returns list(custom = list(no_variant, possibly_outdated, unknown),
#              subtract = list(no_panel, no_effect, unknown)); an entry is NULL
# when its box is empty.
check_typed_genes <- function(custom_genes, subtract_genes, selected_panels,
                              snv_data, sv_data, panel_app_genes, phenotype_data) {
  dedupe <- function(g) {
    g <- as.character(g)
    g <- g[!is.na(g) & nzchar(g)]
    g[!duplicated(toupper(g))]
  }
  custom_genes <- dedupe(custom_genes)
  subtract_genes <- dedupe(subtract_genes)
  out <- list(custom = NULL, subtract = NULL)
  if (length(custom_genes) == 0 && length(subtract_genes) == 0) return(out)

  ref <- reference_gene_symbols(panel_app_genes, phenotype_data)
  data_symbols <- function(d) {
    if (is.null(d) || nrow(d) == 0 || !"GENE_SYMBOL" %in% names(d)) return(character(0))
    unique(d$GENE_SYMBOL)
  }
  snv_symbols <- data_symbols(snv_data)
  sv_symbols <- data_symbols(sv_data)
  overlap <- function(genes) gene_symbol_overlap(c(snv_symbols, sv_symbols), ref$panelapp, ref$phenotype, query = genes)
  log_report <- function(label, report) {
    for (k in names(report)) {
      if (length(report[[k]]) == 0) next
      log_info(sprintf("[typed_genes][%s] %s (%d): %s", label, k, length(report[[k]]),
                       paste(report[[k]], collapse = ";")))
    }
  }

  if (length(custom_genes) > 0) {
    r <- overlap(custom_genes)
    key <- toupper(custom_genes)
    out$custom <- list(
      no_variant        = sort(c(r[["PanelApp+phenotype only"]], r[["phenotype only"]])),
      possibly_outdated = r[["PanelApp only"]],
      unknown           = r[["none"]]
    )
    log_report("Custom genes", list(
      "in SNV data" = sort(custom_genes[key %in% toupper(snv_symbols)]),
      "in SV data"  = sort(custom_genes[key %in% toupper(sv_symbols)]),
      "no variants" = out$custom$no_variant,
      "no variants, found only in PanelApp (possibly an outdated name?)" = out$custom$possibly_outdated,
      "not recognised (typo or outdated name?)" = out$custom$unknown
    ))
  }

  if (length(subtract_genes) > 0) {
    panel_entities <- character(0)
    if (length(selected_panels) > 0 && !is.null(panel_app_genes)) {
      panel_entities <- panel_app_genes[Level4 %in% selected_panels, Entity_Name]
    }
    in_panels <- toupper(subtract_genes) %in% toupper(panel_entities)
    unknown <- overlap(subtract_genes[!in_panels])[["none"]]
    out$subtract <- list(
      no_panel  = length(selected_panels) == 0,
      no_effect = sort(setdiff(subtract_genes[!in_panels], unknown)),
      unknown   = unknown
    )
    if (out$subtract$no_panel) log_info("[typed_genes][Subtract genes] no PanelApp panel selected; subtract genes have no effect")
    log_report("Subtract genes", list(
      "in selected PanelApp panels" = sort(subtract_genes[in_panels]),
      "not in selected PanelApp panels (no effect)" = out$subtract$no_effect,
      "not recognised (typo or outdated name?)" = out$subtract$unknown
    ))
  }
  out
}

# PanelApp list names (Level4) named by a filter but missing from the loaded
# PanelApp snapshot. A near match (same name ignoring case and "_"/"-"/space)
# is only suggested, never used: snapshots hold both spellings, so matching it
# could swap in a different list unnoticed.
# Returns list(panelapp, subtract, suggestions, no_db); suggestions is named by
# the unknown name. no_db is TRUE when lists were named but no PanelApp is loaded.
check_panel_lists <- function(panelapp, subtract_lists, panel_app_genes) {
  clean <- function(x) {
    x <- as.character(unlist(x))
    unique(x[!is.na(x) & nzchar(x)])
  }
  panelapp <- clean(panelapp)
  subtract_lists <- clean(subtract_lists)
  has_db <- !is.null(panel_app_genes) && "Level4" %in% names(panel_app_genes)
  known <- if (has_db) unique(panel_app_genes$Level4) else character(0)
  out <- list(
    panelapp = setdiff(panelapp, known),
    subtract = setdiff(subtract_lists, known),
    suggestions = character(0),
    no_db = !has_db && length(c(panelapp, subtract_lists)) > 0
  )
  norm <- function(x) gsub("[_ -]+", " ", tolower(trimws(x)))
  for (u in unique(c(out$panelapp, out$subtract))) {
    near <- known[norm(known) == norm(u)]
    if (length(near) > 0) out$suggestions[[u]] <- paste0("'", near, "'", collapse = " or ")
  }
  out
}

# One message per non-empty part of a check_panel_lists() result, e.g.
# "PanelApp list(s) not found in the loaded PanelApp snapshot: 'X' (did you mean 'Y'?)."
panel_lists_messages <- function(chk) {
  where <- if (isTRUE(chk$no_db)) "named, but no PanelApp database is loaded" else "not found in the loaded PanelApp snapshot"
  fmt <- function(x) {
    hint <- ifelse(x %in% names(chk$suggestions),
                   paste0(" (did you mean ", chk$suggestions[x], "?)"), "")
    paste0("'", x, "'", hint, collapse = ", ")
  }
  msgs <- character(0)
  if (length(chk$panelapp) > 0) msgs <- c(msgs, sprintf("PanelApp list(s) %s: %s.", where, fmt(chk$panelapp)))
  if (length(chk$subtract) > 0) msgs <- c(msgs, sprintf("Subtract PanelApp list(s) %s: %s.", where, fmt(chk$subtract)))
  msgs
}

# Log gene_symbol_overlap() counts and lists, separately for SNV and SV data.
# Informational only: nothing is changed in the data or the reference tables.
log_gene_symbol_overlap <- function(snv_data, sv_data, panel_app_genes, phenotype_data) {
  ref <- reference_gene_symbols(panel_app_genes, phenotype_data)
  panelapp_symbols <- ref$panelapp
  phenotype_symbols <- ref$phenotype

  # info shows the first n_show symbols per region; the full lists go to debug
  n_show <- 10L
  log_regions <- function(label, regions) {
    counts <- vapply(regions, length, integer(1))
    log_info(sprintf("[gene_symbol_overlap][%s] %s", label,
                     paste(sprintf("%s: %d", names(counts), counts), collapse = "; ")))
    for (r in names(regions)) {
      genes <- regions[[r]]
      if (length(genes) == 0) next
      more <- if (length(genes) > n_show) sprintf(" ... (+%d more)", length(genes) - n_show) else ""
      log_info(sprintf("[gene_symbol_overlap][%s] %s (%d): %s%s", label, r, length(genes),
                       paste(head(genes, n_show), collapse = ";"), more))
      log_debug(sprintf("[gene_symbol_overlap][%s] %s full list: %s", label, r,
                        paste(genes, collapse = ";")))
    }
  }

  # PanelApp vs phenotype does not depend on the variant data, so report it once.
  # With no data symbols the overlap reduces to these three regions.
  ref <- gene_symbol_overlap(character(0), panelapp_symbols, phenotype_symbols)
  log_regions("PanelApp vs phenotype", list(
    "PanelApp+phenotype"        = ref[["PanelApp+phenotype only"]],
    "PanelApp not in phenotype" = ref[["PanelApp only"]],
    "phenotype not in PanelApp" = ref[["phenotype only"]]
  ))

  for (label in c("SNV", "SV")) {
    data <- if (label == "SNV") snv_data else sv_data
    if (is.null(data) || nrow(data) == 0 || !"GENE_SYMBOL" %in% names(data)) next
    log_regions(label, gene_symbol_overlap(data$GENE_SYMBOL, panelapp_symbols, phenotype_symbols))
  }
  invisible(NULL)
}

# export the function in roxygen
#' Load Phenotype Data
#' This function loads phenotype-to-genes data from a TSV file.
#' @param file Path to the phenotype TSV file.
#' @return A data frame containing phenotype-to-gene mappings.
#' @examples
#' # phenotype_data <- puzzlecore_load_phenotype_data("path/to/phenotype_file.tsv")
#' @export
puzzlecore_load_phenotype_data <- function(file) {
  stopifnot(file.exists(file))
  # Read the file
  dt <- fread(file, header = TRUE, nThread = nthreads)
  return(dt)
}

# export the function in roxygen
#' Load VEP Consequences Data
#' This function loads VEP consequences data from a TSV file.
#' @param file Path to the VEP consequences TSV file.
#' @return A data frame containing VEP consequences information.
#' @examples
#' # vep_consequences <- puzzlecore_load_vep_consequences("path/to/vep_consequences_file.tsv")
#' @export
puzzlecore_load_vep_consequences <- function(file) {
  stopifnot(file.exists(file))
  # Read the file
  dt <- data.table::fread(file = file, header = TRUE, nThread = nthreads)
  # Debug print removed for production use
  return(dt)
}

#' Check Pedigree Sanity
#' This function checks the sanity of a pedigree list.
#' It verifies that there is exactly one proband, that every sample has a code, that the codes are 1..N with the proband as 1,
#' that there is at most one father and one mother, and that there are no duplicate sample IDs.
#' @param pedigree A list of pedigree entries, each containing sample_id, kinship, status, sex, and code.
#' @return A list of issues found in the pedigree. If no issues are found, the list will be empty.
#' @examples
#' pedigree <- list(
#'   list(sample_id = "S1", kinship = "proband", status = "affected", sex = "male", code = 1),
#'   list(sample_id = "S2", kinship = "father", status = "unaffected", sex = "male", code = 2),
#'   list(sample_id = "S3", kinship = "mother", status = "unaffected", sex = "female", code = 3)
#' )
#' issues <- puzzlecore_check_pedigree_sanity(pedigree)
#' if (length(issues) == 0) {
#'   print("Pedigree is sane.")
#' } else {
#'   print(issues)
#' }
#' @export
puzzlecore_check_pedigree_sanity <- function(pedigree) {
  issues <- list()
  # check required fields exist for all entries
  required_fields <- c("sample_id", "kinship", "status", "sex", "code")
  for (i in seq_along(pedigree)) {
    missing_fields <- setdiff(required_fields, names(pedigree[[i]]))
    if (length(missing_fields) > 0) {
      issues <- c(issues, paste0("Sample ", i, " missing fields: ", paste(missing_fields, collapse = ", ")))
    }
  }
  # collect kinship info
  kinships <- vapply(pedigree, function(x) x$kinship, character(1))
  sample_ids <- vapply(pedigree, function(x) x$sample_id, character(1))
  # proband count
  if (sum(kinships == "proband") != 1) {
    issues <- c(issues, paste("Expected exactly 1 proband, found", sum(kinships == "proband")))
  }
  # codes: mandatory, 1..N each used once, proband = 1 (same rules as
  # preprocessing, which uses the code as the per-sample column suffix)
  codes <- vapply(pedigree, function(x) {
    v <- x$code
    if (length(v) != 1) NA_real_ else suppressWarnings(as.numeric(v))
  }, numeric(1))
  issues <- c(issues, as.list(pedigree_code_issues(sample_ids, kinships, codes)))
  # father/mother uniqueness
  if (sum(kinships == "father") > 1) {
    issues <- c(issues, paste("More than one father found (", sum(kinships == "father"), ")", sep=""))
  }
  if (sum(kinships == "mother") > 1) {
    issues <- c(issues, paste("More than one mother found (", sum(kinships == "mother"), ")", sep=""))
  }
  # duplicate sample_id
  if (anyDuplicated(sample_ids)) {
    issues <- c(issues, "Duplicate sample_id values found")
  }
  return(issues)
}


#' Compute Allele Count for a Sample
#' This function computes the allele count for a given sample based on the inheritance model,
#' status, and sex.
#' @param inher The inheritance model (e.g., "Homozygous Recessive", "Dominant/ De Novo", "Compound Heterozygous", "X-Linked Recessive").
#' @param status The status of the sample ("affected" or "unaffected"). Any other
#'   value (unknown, NA, blank) leaves the sample unconstrained ("").
#' @param sex The sex of the sample ("male" or "female"). X-Linked Recessive
#'   stops with an error if an affected sample has any other sex.
#' @param sample_id Optional sample ID, used in error messages.
#' @return A string representing the allele count for the sample.
#' @examples
#' puzzlecore_allele_count("Homozygous Recessive", "affected", "male") # returns "2"
#' puzzlecore_allele_count("Dominant/ De Novo", "unaffected", "female") # returns "0"
#' @export
puzzlecore_allele_count <- function(inher, status, sex, sample_id = NULL) {
  status <- normalise_pedigree_value(status, v_statuses)
  if (status == "unknown") return("")  # unknown status: no constraint
  affected <- status == "affected"

  if (inher == "Homozygous Recessive") {
    if (affected) "2" else "0-1"
  } else if (inher == "Dominant/De Novo") {
    if (affected) "1-2" else "0"
  } else if (inher == "Compound Heterozygous") {
    if (affected) "1" else "0-1"
  } else if (inher == "X-Linked Recessive") {
    sex_clean <- normalise_pedigree_value(sex, v_sexes)
    if (sex_clean == "male") {
      # hemizygous non-PAR chrX is usually called 1/1, so allow 1 or 2
      if (affected) "1-2" else "0"
    } else if (sex_clean == "female") {
      if (affected) "2" else "0-1"
    } else if (affected) {
      stop(xl_missing_sex_message(sample_id, sex))
    } else {
      "0-1"
    }
  } else {
    ""
  }
}

# Error text for X-Linked Recessive when an affected sample has no usable sex.
xl_missing_sex_message <- function(sample_id, sex) {
  sprintf(
    "X-Linked Recessive needs the sex of affected sample %s (sex is '%s'). Set sex to male or female.",
    if (is.null(sample_id)) "<unnamed>" else sample_id,
    if (is.null(sex) || length(sex) != 1) "" else as.character(sex)
  )
}


#' Compute Allele Table for Pedigree
#' This function computes the allele count table for a given pedigree and inheritance model.
#' @param pedigree A list of pedigree entries, each containing sample_id, kinship, status, sex, and code.
#' @param inher The inheritance model as a string.
#' @return A named list where each name is a sample_id and the value is the corresponding allele count.
#' @examples
#' pedigree <- list(
#'   list(sample_id = "S1", kinship = "proband", status = "affected", sex = "male", code = 1),
#'   list(sample_id = "S2", kinship = "father", status = "unaffected", sex = "male", code = 2),
#'   list(sample_id = "S3", kinship = "mother", status = "unaffected", sex = "female", code = 3)
#' )
#' allele_table <- puzzlecore_compute_allele_table(pedigree, "Homozygous Recessive")
#' print(allele_table)
#' @export
puzzlecore_compute_allele_table <- function(pedigree, inher) {
  if (length(pedigree) == 0 || inher == "") return(list())
  res <- list()
  for (sample in pedigree) {
    sid <- sample$sample_id
    res[[sid]] <- puzzlecore_allele_count(inher, sample$status, sample$sex, sid)
    # cat("Sample:", sid, "Allele Count:", res[[sid]], "status:", sample$status, "sex:", sample$sex, "\n")
  }
  res
}

# Renamed filter-table keys: current key -> old keys that are still accepted.
# Add a row here when a key is renamed; the parser only ever reads current keys.
DEPRECATED_FILTER_KEYS <- list(
  SV_SVlog_gnomAD_AF = c("SV_gnomADv4_AF", "SV_gnomADv4 AF")
)

# Retired filter-table keys: key -> why it has no effect. Dropped with a warning.
RETIRED_FILTER_KEYS <- c(
  SV_Inheritance = "SVs use the shared 'Inheritance' key"
)

# Keys that may appear in filter tables but are not filters: file metadata and
# GUI-only shortcuts (*_Consequence ticks the *_Annotation boxes, which hold
# the actual selection). The parser skips them without warning.
NON_FILTER_KEYS <- c("Label", "PreSaved_Filter", "SNV_Consequence", "SV_Consequence")

# The parser's warnings about filter-table keys (renamed, retired, unknown)
# carry the class "filter_key_warning", so the GUI can show them as pop-ups
# (parse_filter_notify_keys()) and quiet their repeats without touching other
# warnings. Headless runs print them like any warning.
filter_key_warning <- function(message) {
  warning(warningCondition(message, class = "filter_key_warning"))
}

# Rewrite deprecated keys in a filter table (columns key/value) to their
# current names and drop retired keys, warning once per key found. If the
# current key is also present, it wins and the old row is dropped.
resolve_filter_keys <- function(dt, deprecated = DEPRECATED_FILTER_KEYS, retired = RETIRED_FILTER_KEYS) {
  for (old in intersect(names(retired), dt$key)) {
    filter_key_warning(sprintf("Filter key '%s' has no effect and was ignored; %s.", old, retired[[old]]))
    dt <- dt[key != old]
  }
  for (current in names(deprecated)) {
    for (old in deprecated[[current]]) {
      old_rows <- which(dt$key == old)
      if (length(old_rows) == 0) next
      if (current %in% dt$key) {
        filter_key_warning(sprintf("Filter key '%s' is deprecated and was ignored; '%s' is already set.", old, current))
        dt <- dt[-old_rows]
      } else {
        filter_key_warning(sprintf("Filter key '%s' is deprecated; rename it to '%s'.", old, current))
        dt[old_rows, key := current]
      }
    }
  }
  dt
}

# A filter as key = value (read_filter_file()) with its deprecated keys under
# their current names, each in its place. If the current key is also set, it
# wins and the old entry is dropped, as in resolve_filter_keys(). Silent: a GUI
# load renames before merging in Reset's values (so the file's value wins) and
# reports the file's own keys separately (parse_filter_notify_keys()).
rename_deprecated_filter_keys <- function(params, deprecated = DEPRECATED_FILTER_KEYS) {
  for (current in names(deprecated)) {
    for (old in deprecated[[current]]) {
      old_entries <- which(names(params) == old)
      if (length(old_entries) == 0) next
      if (current %in% names(params)) {
        params <- params[-old_entries]
      } else {
        names(params)[old_entries] <- current
      }
    }
  }
  params
}

# Warn about filter-table keys the parser never looked up (typos, unsupported
# keys), so they are not silently ignored.
warn_unread_filter_keys <- function(keys, read_keys, non_filter = NON_FILTER_KEYS) {
  unread <- setdiff(unique(keys[!is.na(keys) & nzchar(keys)]), c(read_keys, non_filter))
  if (length(unread) > 0) {
    filter_key_warning(sprintf("Filter key(s) not recognised and ignored: %s.",
                               paste0("'", unread, "'", collapse = ", ")))
  }
  invisible(unread)
}

#' Parse Filter Table
#' This function parses a filter table from a given file path and extracts SNV and SV filters.
#' @param path The path to the filter table file or a data.table object.
#' @param vep_consequences Optional VEP consequences table. When supplied, the
#'   human-readable SNV_Annotation / SV_Annotation labels stored in filter files
#'   (e.g. "Stop gained") are mapped to the VEP terms the data actually holds
#'   (e.g. "stop_gained"). The Shiny app applies this when it reads filter files;
#'   headless callers must pass it here or annotation filters match nothing.
#' @return A list containing two elements: snv_filters and sv_filters, each being a list of filter parameters.
#' @examples
#' # filters <- puzzlecore_parse_filter_table("path/to/filter_table.tsv")
#' @export
puzzlecore_parse_filter_table <- function(path, vep_consequences = NULL) {
  # if path is a data.table already, use it directly
  if (is.data.table(path)) {
    dt <- path
  } else {
    dt <- data.table::fread(path, header = FALSE, sep = "\t", data.table = TRUE)
  }
  if (ncol(dt) < 2) stop("Filter file must have two columns: Key<TAB>Value")
  data.table::setnames(dt, c("key", "value"))
  dt[, key := trimws(key)]
  dt[, value := trimws(value)]
  dt <- resolve_filter_keys(dt)

  # Map consequence labels to VEP terms, reusing the same helper the Shiny path
  # uses. It no-ops unless every label is recognised, so already-mapped tables
  # and tables without annotation keys pass through untouched.
  if (!is.null(vep_consequences)) {
    label <- if (is.character(path) && length(path) == 1) path else "<filter table>"
    mapped <- check_for_vep_consequences(
      label, data.frame(Key = dt$key, Value = dt$value, stringsAsFactors = FALSE),
      vep_consequences
    )
    dt[, value := mapped$Value]
  }
  # helpers; every key looked up is recorded so unread keys can be reported
  read_keys <- character(0)
  mark_read <- function(keys) read_keys <<- union(read_keys, keys)
  get_first <- function(k) {
    mark_read(k)
    v <- dt[key == k, value]
    if (length(v) == 0) return(NULL)
    v[1]
  }
  as_vec <- function(k) {
    v <- get_first(k)
    if (is.null(v) || !nzchar(v)) return(character(0))
    y <- unlist(strsplit(v, "[;]+"))
    y <- trimws(y)
    y[nzchar(y)]
  }
  as_scalar_str <- function(k) {
    v <- get_first(k)
    if (is.null(v) || !nzchar(v)) return("")
    v
  }
  as_bool <- function(k, default = FALSE) {
    v <- get_first(k)
    if (is.null(v) || !nzchar(v)) return(default)
    tolower(v) %in% c("true", "1", "yes", "y")
  }
  as_num <- function(k) {
    v <- get_first(k)
    if (is.null(v) || !nzchar(v)) return(NULL)
    suppressWarnings({
      out <- as.numeric(v)
    })
    if (is.na(out)) return(NULL)
    out
  }
  # A count limit. Blank means no filter (a blank GUI number box arrives as NA,
  # and a saved one as ""); otherwise it must be a whole number >= 0. Anything
  # else stops, so a typo cannot switch the filter off unnoticed.
  as_count <- function(k) {
    v <- get_first(k)
    if (is.null(v) || is.na(v) || !nzchar(v) || toupper(v) == "NA") return(NULL)
    out <- suppressWarnings(as.numeric(v))
    if (!is.finite(out) || out < 0 || out != round(out) || out > .Machine$integer.max) {
      stop(sprintf("Filter key '%s' must be a whole number >= 0 (got '%s').", k, v), call. = FALSE)
    }
    as.integer(out)
  }

  as_num_any <- function(keys) {
    mark_read(keys)
    for (k in keys) {
      v <- as_num(k)
      if (!is.null(v)) return(v)
    }
    NULL
  }

  as_vec_any <- function(keys) {
    mark_read(keys)
    for (k in keys) {
      v <- as_vec(k)
      if (length(v) > 0) return(v)
    }
    character(0)
  }

  as_scalar_str_any <- function(keys) {
    mark_read(keys)
    for (k in keys) {
      v <- as_scalar_str(k)
      if (nzchar(v)) return(v)
    }
    ""
  }

  as_bool_any <- function(keys, default = FALSE) {
    mark_read(keys)
    for (k in keys) {
      v <- get_first(k)
      if (!is.null(v) && nzchar(v)) {
        return(tolower(v) %in% c("true", "1", "yes", "y"))
      }
    }
    default
  }


  snv_filters <- list(
    # Vectors -> character(0) when blank
    clinvar_filter                         = as_vec("SNV_Pathogenicity"),
    annotation_filter                      = as_vec("SNV_Annotation"),
    panelapp_filter                        = as_vec("PanelApp_Genes"),
    custom_genes                           = as_vec("Custom_Genes"),
    substract_panelapp_gene_lists_filter   = as_vec("Substract_PanelApp_Gene_Lists"),
    substract_panelapp_genes_filter        = as_vec("Substract_PanelApp_Genes"),
    hpo_terms_list                         = as_vec("HPO_Terms"),

    # todo: support both legacy (non_underscore) and new (with_underscore) keys and document the filter table format
    # Numerics -> NULL when blank
    af_value               = as_num_any(c("SNV_gnomADv4 AF", "SNV_gnomADv4_AF")),
    revel_value            = as_num("SNV_REVEL"),
    alpha_missense_value   = as_num("SNV_AlphaMissense"),
    spliceai_filter        = as_num_any(c("SNV_SpliceAI score", "SNV_SpliceAI_score")),
    genotype_quality_value = as_num_any(c("SNV_Genotype quality", "SNV_Genotype_quality")),
    allele_balance_value   = as_num_any(c("SNV_Allele balance", "SNV_Allele_balance")),
    min_read_depth         = as_num("SNV_Min_read_depth"),
    # Most cohort carriers (N_Cohort) allowed; integer, NULL when blank
    n_cohort_max           = as_count("SNV_N_Cohort_max"),

    # Scalars (strings) guarded by nzchar() downstream
    sift_filter           = as_scalar_str("SNV_SIFT"),
    polyphen_filter       = as_scalar_str("SNV_PolyPhen"),
    inheritance_filter    = as_scalar_str("Inheritance"),
    custom_allele_counts    = as_vec("Custom_Allele_Counts"),

    # Booleans
    treat_negative              = as_bool("Treat_Negative", FALSE),
    use_af                     = as_bool("SNV_Use_AF", FALSE),
    affected_only              = as_bool_any(c("SNV_Affected only", "SNV_Affected_only"), FALSE),
    inheritance_panelapp_gene  = as_bool("Inheritance_PanelApp_Gene", FALSE)
  )

  sv_filters <- list(
    # ------------------------------------------------------------------
    # Common / shared filters
    # ------------------------------------------------------------------
    inheritance_filter       = as_scalar_str("Inheritance"),
    custom_allele_counts     = as_vec("Custom_Allele_Counts"),
    panelapp_filter          = as_vec("PanelApp_Genes"),
    custom_genes             = as_vec("Custom_Genes"),
    substract_panelapp_gene_lists_filter = as_vec("Substract_PanelApp_Gene_Lists"),
    substract_panelapp_genes_filter      = as_vec("Substract_PanelApp_Genes"),
    hpo_terms_list           = as_vec("HPO_Terms"),
    
    annotation_filter        = as_vec("SV_Annotation"),
    
    genotype_quality_value   = as_num_any(c("SV_Genotype quality", "SV_Genotype_quality")),
    allele_balance_value     = as_num_any(c("SV_Allele balance", "SV_Allele_balance")),
    # No af_value for SVs: SV tables have no AF column, so SV gnomAD frequency
    # is filtered only via svlog_gnomad_af (SVlog) below.
    min_read_depth           = as_num("SV_Min_read_depth"),
    
    # ------------------------------------------------------------------
    # SV type/size + labels
    # ------------------------------------------------------------------
    sv_features              = as_vec_any(c("SV_SV type", "SV_SV_type")),
    min_svlen                = as_num_any(c("SV_Min SV Length", "SV_Min_SV_Length")),
    max_svlen                = as_num_any(c("SV_Max SV Length", "SV_Max_SV_Length")),
    
    clinvar_filter           = as_vec("SV_Pathogenicity"),
    svscanner_classification_filter    = as_vec("SV_SVscanner_classification"),
    svscanner_reciprocal_filter = as_vec("SV_SVscanner_reciprocal"),
    
    # ------------------------------------------------------------------
    # Tier prioritisation
    # ------------------------------------------------------------------
    keeping_tiers            = as_vec("SV_Keeping"),
    filtering_out_tiers      = as_vec("SV_Filtering_out"),
    
    # ------------------------------------------------------------------
    # Genomic context
    # ------------------------------------------------------------------
    intronic_splice_max_dist      = as_num("SV_intronic_splice_max_dist"),
    intronic_min_len_intron_ratio = as_num("SV_intronic_min_len_intron_ratio"),
    tad_max_dist                  = as_num("SV_tad_max_dist"),
    enhancer_max_dist             = as_num("SV_enhancer_max_dist"),
    intra_tad_only                = as_bool("SV_intra_tad_only",  FALSE),
    inter_tad_only                = as_bool("SV_inter_tad_only", FALSE),
    
    # ------------------------------------------------------------------
    # SVlog matching + thresholds
    # ------------------------------------------------------------------
    svlog_annotation_filter  = as_vec("SV_SVlog_Annotation"),
    svlog_advanced_keeping  = as_vec("SV_SVlog_Advanced_Keeping"),
    svlog_advanced_filtering_out  = as_vec("SV_SVlog_Advanced_Filtering_out"),
    svlog_matching_mode      = as_scalar_str("SV_SVlog_matching_mode"),
    svlog_min_recip_overlap  = as_num("SV_SVlog_min_recip_overlap"),
    svlog_max_break_distance = as_num("SV_SVlog_max_break_distance"),
    svlog_max_abs_dlen       = as_num("SV_SVlog_max_abs_dlen"),
    svlog_gnomad_af          = as_num("SV_SVlog_gnomAD_AF"),
    svlog_1000g_max_carriers = as_num("SV_SVlog_1000G_max_carriers"),
    svlog_internal_max_carriers = as_num("SV_SVlog_internal_max_carriers"),
    svlog_internal_max_families = as_num("SV_SVlog_internal_max_families"),
    
    # ------------------------------------------------------------------
    # Flags
    # ------------------------------------------------------------------
    treat_negative            = as_bool("Treat_Negative", FALSE),
    affected_only             = as_bool_any(c("SV_Affected only", "SV_Affected_only"), FALSE),
    inheritance_panelapp_gene = as_bool("Inheritance_PanelApp_Gene", FALSE)
  )
  
  warn_unread_filter_keys(dt$key, read_keys)

  # Debug print (optional)
  # print(snv_filters)
  # print(sv_filters)

  list(
    snv_filters = snv_filters,
    sv_filters  = sv_filters
  )
}


#' Generate Allele Counts Table
#' This function generates a data.table of allele counts for samples based on the specified inheritance filter
#' and custom allele counts.
#' @param samples_list A list of pedigree entries, each containing sample_id, kinship, status, sex, and code.
#' @param inheritance_filter The inheritance filter to use (e.g., "Homozygous Recessive", "Dominant/ De Novo", "Custom").
#' @param custom_allele_counts A vector of custom allele counts in the format "sample_id:count".
#' @return A data.table with columns sample_id and allele_count.
#' @export 
puzzlecore_allele_counts_table <- function(samples_list, inheritance_filter, custom_allele_counts) {
  allele_counts_dt <- NULL
  if (inheritance_filter == "Custom") {
    if (is.null(custom_allele_counts) || length(custom_allele_counts) == 0) {
      stop("SNV Inheritance filter is set to 'Custom' but no Custom_Allele_Counts provided.")
    }

    allele_counts_dt <- data.table::rbindlist(lapply(custom_allele_counts, function(x) {
      x <- trimws(x)
      pos <- regexpr(":", x, fixed = TRUE)
      if (pos < 1) {
        stop("Invalid format for Custom_Allele_Counts: ", x, ". Expected format: sample_id:count")
      }

      sample_id   <- trimws(substr(x, 1, pos - 1))
      allele_count <- trimws(substr(x, pos + 1, nchar(x)))

      # allow NA counts
      # na_tokens <- c("", ".", "NA")
      # allele_count <- if (toupper(count_token) %in% toupper(na_tokens)) NA_character_ else count_token

      data.table(sample_id = sample_id, allele_count = allele_count)
    }))
  } else {
    allele_counts <- puzzlecore_compute_allele_table(
      samples_list,
      inheritance_filter
    ) # named list
    cat("Allele counts:\n")
    print(allele_counts)
    allele_counts_dt <- data.table(
      sample_id    = names(allele_counts),
      allele_count = unlist(allele_counts, use.names = FALSE)
    )
  }
  allele_counts_dt
}