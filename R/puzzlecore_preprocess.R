# VCF processing helpers — mapping-driven, tolerant of missing fields.
# Canonical field mappings live in inst/extdata/preprocess/{snv,sv}_field_mapping.tsv.
# Users can supply optional override TSVs via snv_field_mapping / sv_field_mapping config keys.

# -------------------------------------------------------------------------
# Mapping loader
# -------------------------------------------------------------------------

#' Load and merge canonical + user field mappings
#'
#' @param variant_type "snv" or "sv"
#' @param user_mapping_path Optional path to a user override TSV (same schema).
#' @return data.table with columns:
#'   vcf_field, output_column, field_type, required, note
#' @keywords internal
load_field_mapping <- function(variant_type, user_mapping_path = NULL) {
  fname <- paste0(variant_type, "_field_mapping.tsv")
  canonical_file <- system.file("extdata", "preprocess", fname, package = "puzzleapp")
  if (canonical_file == "") {
    stop("Canonical field mapping not found: ", fname)
  }

  mapping <- data.table::fread(canonical_file, sep = "\t", header = TRUE,
                                colClasses = "character", na.strings = "")

  if (!is.null(user_mapping_path) && !is.na(user_mapping_path) &&
      nzchar(user_mapping_path)) {
    if (!file.exists(user_mapping_path)) {
      warning("User field mapping file not found (ignored): ", user_mapping_path)
    } else {
      user_map <- data.table::fread(user_mapping_path, sep = "\t", header = TRUE,
                                     colClasses = "character", na.strings = "")
      # User rows override canonical rows matched on output_column
      mapping <- mapping[!output_column %in% user_map$output_column]
      mapping <- data.table::rbindlist(list(mapping, user_map),
                                        use.names = TRUE, fill = TRUE)
    }
  }

  mapping[is.na(required), required := "FALSE"]
  mapping
}

# -------------------------------------------------------------------------
# Annotation (CSQ / INFO_SUB) extraction helper
# -------------------------------------------------------------------------

#' Extract CSQ- and INFO_SUB-mapped columns from a data.table, with graceful NA fill.
#'
#' An output column may be mapped from more than one source. Sources are tried
#' by field_type, INFO_SUB before CSQ (mapping row order breaks ties within a
#' type), and the first one declared in the VCF header is used for every
#' record; a source the header does not declare never overwrites one it does.
#' The column is filled with NA only when none of its sources is declared.
#'
#' @param dt        data.table containing all CSQ subfields, and any INFO_SUB
#'                  subfields added by add_info_sub_columns(), as columns.
#' @param mapping   Mapping data.table (from load_field_mapping).
#' @return Character vector of output columns filled with NA (invisibly).
#' @keywords internal
extract_annotation_columns <- function(dt, mapping) {
  ann_rows <- mapping[field_type %in% c("INFO_SUB", "CSQ")]
  ann_rows <- ann_rows[order(field_type != "INFO_SUB")]
  missing_out <- character(0)

  for (out_col in unique(ann_rows$output_column)) {
    rows    <- ann_rows[output_column == out_col]
    present <- rows$vcf_field[rows$vcf_field %in% names(dt)]

    if (length(present)) {
      if (present[1] != out_col) dt[, (out_col) := get(present[1])]
      next
    }
    if (any(as.logical(rows$required), na.rm = TRUE)) {
      stop("Required annotation field missing from VCF: ",
           paste(rows$vcf_field, collapse = " / "))
    }
    warning("Annotation field(s) '", paste(rows$vcf_field, collapse = "', '"),
            "' not found; '", out_col, "' will be NA.")
    dt[, (out_col) := NA_character_]
    missing_out <- c(missing_out, out_col)
  }

  invisible(missing_out)
}

# -------------------------------------------------------------------------
# INFO_SUB extraction helper
# -------------------------------------------------------------------------

#' Pick one entry from a multi-entry INFO_SUB value.
#'
#' A tag such as SpliceAI holds one comma-separated entry per overlapping gene.
#' When the tag has DS_* subfields the entry with the highest delta score is
#' kept (ties keep the first); otherwise the first entry is kept. The whole
#' entry is kept so its subfields all describe the same gene.
#'
#' @param value     One INFO value containing comma-separated entries.
#' @param subfields Subfield names from the tag's header Format.
#' @return The chosen entry.
#' @keywords internal
pick_info_sub_entry <- function(value, subfields) {
  entries <- strsplit(value, ",", fixed = TRUE)[[1]]
  ds_idx  <- grep("^DS_", subfields)
  if (!length(ds_idx) || length(entries) < 2L) return(entries[1])

  scores <- vapply(entries, function(e) {
    ds <- suppressWarnings(as.numeric(strsplit(e, "|", fixed = TRUE)[[1]][ds_idx]))
    if (all(is.na(ds))) -Inf else max(ds, na.rm = TRUE)
  }, numeric(1), USE.NAMES = FALSE)
  entries[which.max(scores)]
}

#' Add columns for INFO_SUB mapping rows (subfields of a pipe-delimited INFO tag).
#'
#' An INFO_SUB vcf_field is written TAG|SUBFIELD, e.g. SpliceAI|DS_AG, for an
#' INFO tag whose header declares "Format: A|B|..." (as bcftools annotate does
#' for INFO/SpliceAI). For each tag declared in the VCF header, one column per
#' mapped subfield is added, named after the vcf_field. Tags absent from the
#' header add nothing, so extract_annotation_columns() falls back to the next
#' source. Records without the tag, or with ".", get NA.
#'
#' @param dt         data.table with an INFO column.
#' @param mapping    Mapping data.table (from load_field_mapping).
#' @param vcf_header data.table of header lines (column V1).
#' @return The table, with any INFO_SUB columns added.
#' @keywords internal
add_info_sub_columns <- function(dt, mapping, vcf_header) {
  sub_rows <- mapping[field_type == "INFO_SUB"]
  if (!nrow(sub_rows)) return(dt)

  bad <- !grepl("^[^|]+\\|[^|]+$", sub_rows$vcf_field)
  if (any(bad)) {
    stop("INFO_SUB vcf_field must be written TAG|SUBFIELD: ",
         paste(sub_rows$vcf_field[bad], collapse = ", "))
  }
  tags <- sub("\\|.*", "", sub_rows$vcf_field)

  for (tag in unique(tags)) {
    hdr <- vcf_header$V1[startsWith(vcf_header$V1, paste0("##INFO=<ID=", tag, ","))]
    if (!length(hdr)) next
    if (!grepl("Format:", hdr[1], fixed = TRUE)) {
      warning("INFO/", tag, " header has no 'Format:'; its INFO_SUB fields are ignored.")
      next
    }
    subfields <- trimws(strsplit(sub('.*Format: *([^">]*).*', "\\1", hdr[1]),
                                 "|", fixed = TRUE)[[1]])
    cat("Reading INFO/", tag, " subfields from INFO (overrides CSQ for mapped columns)\n", sep = "")

    raw <- stringr::str_match(dt$INFO, paste0("(?:^|;)", tag, "=([^;]*)"))[, 2]
    raw[raw %in% c("", ".")] <- NA_character_
    multi <- which(grepl(",", raw, fixed = TRUE))
    if (length(multi)) {
      raw[multi] <- vapply(raw[multi], pick_info_sub_entry, character(1),
                           subfields = subfields, USE.NAMES = FALSE)
    }
    vals <- data.table::tstrsplit(raw, "|", fixed = TRUE)

    for (vcf_field in unique(sub_rows$vcf_field[tags == tag])) {
      k <- match(sub("^[^|]+\\|", "", vcf_field), subfields)
      if (is.na(k)) {
        warning("Subfield of '", vcf_field, "' not declared in INFO/", tag, " header Format.")
        next
      }
      value <- if (k <= length(vals)) vals[[k]] else rep(NA_character_, nrow(dt))
      data.table::set(dt, j = vcf_field, value = value)
    }
  }

  dt
}

# -------------------------------------------------------------------------
# FORMAT field resolver for SNV (GT/GQ/AD/DP)
# -------------------------------------------------------------------------

#' Resolve FORMAT fields for SNV from the mapping, return selected field names.
#' @keywords internal
snv_format_fields <- function(mapping) {
  fmt <- mapping[field_type == "FORMAT" & !grepl(",", vcf_field, fixed = TRUE)]
  unique(fmt$vcf_field)
}

# -------------------------------------------------------------------------
# FORMAT field resolver for SV (GT/GQ/DV/DR)
# -------------------------------------------------------------------------

#' Resolve FORMAT fields for SV from the mapping, return selected field names.
#' @keywords internal
sv_format_fields <- function(mapping) {
  fmt <- mapping[field_type == "FORMAT_SV"]
  fields <- unlist(strsplit(fmt$vcf_field, ",", fixed = TRUE))
  unique(trimws(fields))
}

# -------------------------------------------------------------------------
# Per-sample output column guarantee
# -------------------------------------------------------------------------

#' Fill absent per-sample output columns with NA.
#'
#' A FORMAT field declared required = FALSE may be missing from the VCF, in
#' which case the wide cast never produces its <base>_<code> columns and the
#' output assembly fails on a name that is not there. Fill them so the output
#' keeps the same shape whatever the caller emitted, matching the graceful
#' degradation extract_annotation_columns() already applies to CSQ fields. Dropping
#' them instead is not an option: check_data() rejects a table that has no
#' column at all for a has_suffix base.
#'
#' By this point the table may have lost its data.table self-reference, so the
#' filled table is returned rather than relying on modification in place, and
#' set() is used in preference to := to avoid a shallow-copy warning.
#'
#' @param dt    data.table to add columns to.
#' @param cols  Expected per-sample column names.
#' @param value Typed NA to fill absent columns with.
#' @return The table, with any absent columns added.
#' @keywords internal
ensure_sample_columns <- function(dt, cols, value) {
  absent <- setdiff(cols, names(dt))
  if (length(absent)) {
    for (col in absent) data.table::set(dt, j = col, value = value)
    warning("FORMAT field absent from VCF; column(s) filled with NA: ",
            paste(absent, collapse = ", "))
  }
  dt
}

# -------------------------------------------------------------------------
# Cohort carrier counts
# -------------------------------------------------------------------------

#' Read a cohort carrier-count table
#'
#' Reads the table given as \code{paths$snvs_cohort_counts}: tab-separated, with
#' a header holding at least CHROM, POS, REF, ALT and N_Cohort (other columns
#' are ignored). Plain or gzip/bgzip-compressed. N_Cohort is the number of
#' cohort samples carrying the allele. Build it with
#' \code{system.file("scripts", "make_cohort_counts.sh", package = "puzzleapp")}.
#'
#' @param path Path to the table (.tsv or .tsv.gz)
#' @return data.table with columns CHROM, POS, REF, ALT, N_Cohort (integer)
#' @keywords internal
read_cohort_counts <- function(path) {
  if (!file.exists(path)) stop("snvs_cohort_counts file not found: ", path)

  required <- c("CHROM", "POS", "REF", "ALT", "N_Cohort")
  src <- if (grepl("\\.gz$", path)) list(cmd = decompress_cmd(path)) else list(file = path)
  read <- function(...) do.call(data.table::fread, c(src, list(sep = "\t", header = TRUE, ...)))

  missing_cols <- setdiff(required, names(read(nrows = 0)))
  if (length(missing_cols)) {
    stop("snvs_cohort_counts is missing column(s) ", paste(missing_cols, collapse = ", "),
         ": ", path, ". Expected a tab-separated header with ",
         paste(required, collapse = ", "), ".")
  }

  counts <- read(select = required,
                 colClasses = list(character = c("CHROM", "REF", "ALT")))

  for (col in c("POS", "N_Cohort")) {
    v <- counts[[col]]
    bad <- if (is.numeric(v)) is.na(v) | v < 0 | v != round(v) else rep(TRUE, length(v))
    if (any(bad)) {
      stop("snvs_cohort_counts column ", col, " must hold whole numbers >= 0 (",
           sum(bad), " row(s) do not, first: ", v[which(bad)[1]], "): ", path)
    }
    data.table::set(counts, j = col, value = as.integer(v))
  }

  # A repeated allele would duplicate the sample's rows in the join
  dup <- anyDuplicated(counts, by = c("CHROM", "POS", "REF", "ALT"))
  if (dup) {
    stop("snvs_cohort_counts has more than one row for ",
         paste(counts[dup, c(CHROM, POS, REF, ALT)], collapse = " "),
         ": ", path, ". Expected one row per allele: rebuild the table with ",
         "make_cohort_counts.sh (see paths$snvs_cohort_counts in ?run_preprocess), ",
         "which merges alleles found in more than one record.")
  }
  counts
}

#' Add N_Cohort to SNV records from a cohort carrier-count table
#'
#' Joins on exact CHROM, POS, REF and ALT, so both the sample VCF and the
#' cohort table must be split per allele and normalised the same way. A
#' record with no row in the table gets N_Cohort = NA.
#'
#' @param dt    SNV data.table with CHROM, POS, REF, ALT; modified in place
#' @param path  Path to the carrier-count table, or NA for none
#' @return dt, invisibly
#' @keywords internal
add_cohort_counts <- function(dt, path) {
  dt[, N_Cohort := NA_integer_]
  if (is.na(path)) return(invisible(dt))

  cat("Reading cohort carrier counts:", path, "\n")
  counts <- read_cohort_counts(path)
  dt[counts, on = c("CHROM", "POS", "REF", "ALT"), N_Cohort := i.N_Cohort]

  n_hit <- sum(!is.na(dt$N_Cohort))
  cat(sprintf("N_Cohort matched for %d/%d records (%.1f%%)\n",
              n_hit, nrow(dt), 100 * n_hit / max(nrow(dt), 1)))
  if (!n_hit && nrow(dt)) {
    warning("No SNV records matched snvs_cohort_counts (", path, "). Check that CHROM ",
            "names match (chr1 vs 1) and that both were split and normalised the same way.",
            call. = FALSE)
  }
  invisible(dt)
}

# -------------------------------------------------------------------------
# Pedigree codes
# -------------------------------------------------------------------------

# The sample code is the suffix of every per-sample column (GT_<code>,
# VAF_<code>, alt_allele_count_<code>, ...) and the filters look samples up by
# it, so it is mandatory: every sample needs one, the codes are exactly 1..N
# and the proband is 1. Returns the problems found (empty when valid). Shared
# by preprocessing (order_pedigree_by_code) and the GUI/pipeline pedigree check
# (puzzlecore_check_pedigree_sanity), so both apply the same rules.
pedigree_code_issues <- function(sample_id, kinship, code) {
  ids  <- as.character(sample_id)
  code <- suppressWarnings(as.numeric(code))
  if (anyNA(code)) {
    return(paste0("every sample needs a numeric code (proband = 1). Missing or not a number for: ",
                  paste(ids[is.na(code)], collapse = ", ")))
  }
  issues <- character(0)
  if (any(code != round(code))) {
    issues <- c(issues, paste0("codes must be whole numbers, got ", paste(code, collapse = ", ")))
  }
  if (!identical(sort(as.integer(code)), seq_along(code))) {
    issues <- c(issues, paste0("codes must be 1..", length(code), " with each used once, got ",
                               paste(code, collapse = ", ")))
  }
  is_proband <- tolower(trimws(as.character(kinship))) %in% "proband"
  if (any(is_proband & code != 1)) {
    issues <- c(issues, paste0("the proband must have code 1, ", ids[is_proband][1],
                               " has ", code[is_proband][1]))
  }
  issues
}

# Validate the YAML sample codes and return a copy of pedigree_data sorted by
# code, so the caller's table is not reordered.
order_pedigree_by_code <- function(pedigree_data) {
  ped  <- data.table::copy(data.table::as.data.table(pedigree_data))
  code <- if ("code" %in% names(ped)) ped$code else rep(NA_real_, nrow(ped))
  kin  <- if ("kinship" %in% names(ped)) ped$kinship else rep(NA_character_, nrow(ped))
  issues <- pedigree_code_issues(ped$sample_id, kin, code)
  if (length(issues)) {
    stop("Invalid sample 'code' in YAML: ", paste(issues, collapse = "; "), call. = FALSE)
  }

  ped[, code := as.integer(suppressWarnings(as.numeric(code)))]
  data.table::setorder(ped, code)
  ped
}

# -------------------------------------------------------------------------
# process_snv_data
# -------------------------------------------------------------------------

#' Process SNV VCF to wide annotated table (v2 — mapping-driven)
#'
#' @param snvs_vcf          Path to gzipped SNV/indel VCF (.vcf.gz)
#' @param pedigree_data     data.table with columns sample_id, kinship, code.
#'   code (1..N, proband = 1) is the per-sample column suffix (GT_<code>, ...)
#' @param snvs_cohort_counts Optional cohort carrier-count table (.tsv or
#'   .tsv.gz) for N_Cohort (default NA); see \code{read_cohort_counts()}
#' @param snv_field_mapping Optional path to user SNV field-mapping override TSV
#' @return data.table
#' @export
process_snv_data <- function(snvs_vcf, pedigree_data,
                                 snvs_cohort_counts = NA,
                                 snv_field_mapping  = NULL) {
  cat("Processing SNV VCF:", snvs_vcf, "\n")
  if (!file.exists(snvs_vcf)) stop("SNV VCF file not found: ", snvs_vcf)

  mapping <- load_field_mapping("snv", snv_field_mapping)

  out        <- read_and_normalise_vcf(snvs_vcf)
  snvs_data  <- out$vcf_data
  vcf_header <- out$vcf_header
  rm(out)  # so unique() below can release the raw table

  csq_format <- vcf_header[grepl("##INFO=<ID=CSQ", V1)]
  if (!nrow(csq_format)) stop("CSQ format not found in VCF header.")
  csq_columns <- stringr::str_match(csq_format$V1, "Format: (.*)>")[, 2]
  csq_columns <- gsub('"$', '', csq_columns)
  csq_columns <- unlist(strsplit(csq_columns, "\\|"))
  if (!length(csq_columns)) stop("Failed to parse CSQ columns list.")

  snvs_data <- unique(snvs_data)

  # --- pedigree ordering ---------------------------------------------------
  # sorted by YAML code, so position in trio is the column suffix
  pedigree_data <- order_pedigree_by_code(pedigree_data)
  trio <- pedigree_data$sample_id
  missing_samp <- setdiff(trio, names(snvs_data))
  if (length(missing_samp)) stop("Missing samples in VCF: ", paste(missing_samp, collapse = ", "))

  data.table::setnames(snvs_data, names(snvs_data), gsub("#", "", names(snvs_data)))
  snvs_data[, VariantID := paste(CHROM, POS, REF, ALT, sep = "_")]
  snvs_data[, ID := paste0(CHROM, "_", POS, "_", .I)]

  # --- melt to long, expand FORMAT fields ----------------------------------
  # Only ID, FORMAT and the sample columns go through melt/dcast; the
  # per-variant columns (INFO in particular) are joined back on ID afterwards
  if (!"FORMAT" %in% names(snvs_data)) stop("FORMAT column missing.")
  fmt_long <- data.table::melt(
    snvs_data[, c("ID", "FORMAT", trio), with = FALSE],
    id.vars = c("ID", "FORMAT"), variable.name = "Sample", value.name = "Value"
  )

  fmt_long[, num_fields := lengths(strsplit(FORMAT, ":"))]
  max_fields <- max(fmt_long$num_fields)
  fmt_long[, FORMAT := ifelse(max_fields - num_fields > 0,
                              paste0(FORMAT, strrep(":NA", max_fields - num_fields)),
                              FORMAT)]
  fmt_long[, Value := ifelse(max_fields - num_fields > 0,
                             paste0(Value, strrep(":NA", max_fields - num_fields)),
                             Value)]

  # FORMAT and Value split into the same positions, so their melts line up
  format_split <- data.table::melt(
    cbind(fmt_long[, .(ID, Sample)], fmt_long[, tstrsplit(FORMAT, ":", fixed = TRUE)]),
    id.vars = c("ID", "Sample")
  )
  value_split <- data.table::melt(
    cbind(fmt_long[, .(ID, Sample)], fmt_long[, tstrsplit(Value, ":", fixed = TRUE)]),
    id.vars = c("ID", "Sample")
  )
  fmt_long <- format_split[, .(ID, Sample, FORMAT = value, Value = value_split$value)]
  rm(format_split, value_split)
  fmt_long <- fmt_long[FORMAT != "NA"]
  fmt_long[, Code := match(Sample, trio)]

  # --- FORMAT field selection driven by mapping ----------------------------
  fmt_direct <- mapping[field_type == "FORMAT" & !grepl(",", vcf_field, fixed = TRUE), vcf_field]
  fmt_long <- fmt_long[FORMAT %in% fmt_direct]

  # AD: keep only the alt allele count (second element)
  if ("AD" %in% fmt_direct) {
    fmt_long[FORMAT == "AD", Value := tstrsplit(Value, ",", fixed = TRUE)[2]]
  }

  fmt_long[, FORMAT := paste0(FORMAT, "_", Code)]
  fmt_wide <- data.table::dcast(fmt_long, ID ~ FORMAT, value.var = "Value")
  rm(fmt_long)

  # Join the per-variant columns back in fmt_wide's (sorted ID) row order. A
  # record left with no FORMAT values is not in fmt_wide and drops out.
  # match() rather than merge() avoids sorting the IDs a second time.
  variant_cols   <- setdiff(names(snvs_data), c("ID", "FORMAT", trio))
  snvs_data_melt <- cbind(
    fmt_wide[, .(ID)],
    snvs_data[match(fmt_wide$ID, snvs_data$ID), variant_cols, with = FALSE],
    fmt_wide[, setdiff(names(fmt_wide), "ID"), with = FALSE]
  )
  rm(snvs_data, fmt_wide)

  # --- VAF computation -----------------------------------------------------
  num_samples <- nrow(pedigree_data)
  ad_cols  <- paste0("AD_", seq_len(num_samples))
  dp_cols  <- paste0("DP_", seq_len(num_samples))
  vaf_cols <- paste0("VAF_", seq_len(num_samples))
  gt_cols  <- paste0("GT_", seq_len(num_samples))
  gq_cols  <- paste0("GQ_", seq_len(num_samples))
  ps_cols  <- paste0("PS_", seq_len(num_samples))

  # GQ and PS: the VCF writes "." for a no-call or an unphased call, which is
  # NA here (mirrors the SV path)
  for (int_col in intersect(c(gq_cols, ps_cols), names(snvs_data_melt))) {
    snvs_data_melt[, (int_col) := suppressWarnings(as.integer(snvs_data_melt[[int_col]]))]
  }

  if ("VAF_n" %in% mapping$output_column) {
    for (i in seq_along(ad_cols)) {
      if (ad_cols[i] %in% names(snvs_data_melt) && dp_cols[i] %in% names(snvs_data_melt)) {
        ad <- suppressWarnings(as.integer(snvs_data_melt[[ad_cols[i]]]))
        dp <- suppressWarnings(as.integer(snvs_data_melt[[dp_cols[i]]]))
        # a zero or missing depth gives NaN/Inf, neither of which is a fraction
        vaf <- round(ad / dp, 2)
        vaf[!is.finite(vaf)] <- NA_real_
        snvs_data_melt[, (vaf_cols[i]) := vaf]
      } else {
        snvs_data_melt[, (vaf_cols[i]) := NA_real_]
      }
    }
  }

  # --- CSQ parsing ---------------------------------------------------------
  csq <- stringi::stri_match_first_regex(snvs_data_melt$INFO, "(?:^|;)CSQ=([^;]+)")[, 2]

  # A trailing empty field is dropped when splitting (it reads as NA), so a
  # record can have one piece fewer than the header declares
  n_seps     <- stringi::stri_count_fixed(csq, "|")
  trailing   <- endsWith(csq, "|")
  n_pieces   <- n_seps + 1L - trailing
  n_actual   <- if (any(!is.na(n_pieces))) max(n_pieces, na.rm = TRUE) else 1L
  n_expected <- length(csq_columns)
  if (n_actual != n_expected && n_actual != n_expected - 1L) {
    stop("CSQ column count mismatch. Expected ", n_expected, ", got ", n_actual, ".")
  }

  # Split out only the CSQ fields the mapping uses; a field past the last piece
  # of every record (the dropped trailing empty field) is filled with ""
  csq_used  <- intersect(csq_columns, mapping[field_type == "CSQ", vcf_field])
  csq_idx   <- match(csq_used, csq_columns)
  split_idx <- csq_idx[csq_idx <= n_actual]
  csq_split <- list()
  if (length(split_idx)) {
    pieces <- stringi::stri_split_fixed(csq, "|", simplify = NA)
    for (k in split_idx) {
      value <- pieces[, k]
      value[which(trailing & n_seps + 1L == k)] <- NA_character_
      csq_split[[csq_columns[k]]] <- value
    }
    rm(pieces)
  }
  for (col in csq_columns[setdiff(csq_idx, split_idx)]) {
    csq_split[[col]] <- rep("", nrow(snvs_data_melt))
  }
  rm(csq)
  if (length(csq_split)) snvs_data_melt <- cbind(snvs_data_melt, data.table::as.data.table(csq_split))

  # --- Apply CSQ / INFO_SUB field mapping (rename + graceful NA fill) ------
  snvs_data_melt <- add_info_sub_columns(snvs_data_melt, mapping, vcf_header)
  extract_annotation_columns(snvs_data_melt, mapping)
  snvs_data_melt[, INFO := NULL]  # parsed; the largest string per record

  # --- SpliceAI compound string --------------------------------------------
  sym_col  <- "_spliceai_symbol"
  has_spliceai <- all(c(sym_col, "Acceptor_Gain", "Acceptor_Loss",
                        "Donor_Gain", "Donor_Loss") %in% names(snvs_data_melt))
  if (has_spliceai) {
    dp_ag <- if ("_spliceai_dp_ag" %in% names(snvs_data_melt)) snvs_data_melt$`_spliceai_dp_ag` else ""
    dp_al <- if ("_spliceai_dp_al" %in% names(snvs_data_melt)) snvs_data_melt$`_spliceai_dp_al` else ""
    dp_dg <- if ("_spliceai_dp_dg" %in% names(snvs_data_melt)) snvs_data_melt$`_spliceai_dp_dg` else ""
    dp_dl <- if ("_spliceai_dp_dl" %in% names(snvs_data_melt)) snvs_data_melt$`_spliceai_dp_dl` else ""

    snvs_data_melt[, SpliceAI_pred := ifelse(
      get(sym_col) == "" | is.na(get(sym_col)),
      NA_character_,
      paste(ALT, get(sym_col),
            Acceptor_Gain, Acceptor_Loss, Donor_Gain, Donor_Loss,
            dp_ag, dp_al, dp_dg, dp_dl,
            sep = "|")
    )]
  } else {
    snvs_data_melt[, SpliceAI_pred := NA_character_]
    if (!all(c("Donor_Loss", "Donor_Gain", "Acceptor_Loss", "Acceptor_Gain") %in% names(snvs_data_melt))) {
      for (col in c("Donor_Loss", "Donor_Gain", "Acceptor_Loss", "Acceptor_Gain")) {
        if (!col %in% names(snvs_data_melt)) snvs_data_melt[, (col) := NA_real_]
      }
    }
  }

  # --- gnomAD / ClinVar links ----------------------------------------------
  snvs_data_melt[, GNOMADv4 := sprintf(
    "https://gnomad.broadinstitute.org/variant/%s-%s-%s-%s?dataset=gnomad_r4",
    CHROM, POS, REF, ALT
  )]

  if ("AF" %in% names(snvs_data_melt)) {
    snvs_data_melt[, AF := suppressWarnings(as.numeric(AF))]
    snvs_data_melt[AF > 0, gnomAD_ID :=
      paste0(stringr::str_remove(CHROM, "chr"), "-", POS, "-", REF, "-", ALT)]
    snvs_data_melt[AF > 0 & !is.na(gnomAD_ID), gnomAD_ID := sprintf(
      '<a href="https://gnomad.broadinstitute.org/variant/%s?dataset=gnomad_r4" target="_blank">%s</a>',
      gnomAD_ID, gnomAD_ID
    )]
  } else {
    snvs_data_melt[, AF := NA_real_]
    snvs_data_melt[, gnomAD_ID := NA_character_]
  }

  if ("N_HOM_ALT" %in% names(snvs_data_melt)) {
    snvs_data_melt[, N_HOM_ALT := suppressWarnings(as.numeric(N_HOM_ALT))]
  } else {
    snvs_data_melt[, N_HOM_ALT := NA_real_]
  }

  # Per-callset gnomAD columns. GRCh38 carries a joint release plus both
  # components; CHM13 has no joint, so AF/N_HOM_ALT fall back to genomes there
  # and these keep each callset visible on either reference.
  for (col in c("genomes_AF", "exomes_AF", "genomes_N_HOM_ALT", "exomes_N_HOM_ALT")) {
    if (col %in% names(snvs_data_melt)) {
      snvs_data_melt[, (col) := suppressWarnings(as.numeric(get(col)))]
    } else {
      snvs_data_melt[, (col) := NA_real_]
    }
  }

  if ("CLINVAR_ID" %in% names(snvs_data_melt)) {
    snvs_data_melt[!is.na(CLINVAR_ID) & CLINVAR_ID != "", CLINVAR_ID := sprintf(
      '<a href="https://www.ncbi.nlm.nih.gov/clinvar/variation/%s/" target="_blank">%s</a>',
      CLINVAR_ID, CLINVAR_ID
    )]
    snvs_data_melt[CLINVAR_ID == "", CLINVAR_ID := NA_character_]
  } else {
    snvs_data_melt[, CLINVAR_ID := NA_character_]
  }

  # --- Cohort counts -------------------------------------------------------
  add_cohort_counts(snvs_data_melt, snvs_cohort_counts)

  # --- Ensure all expected output columns exist ----------------------------
  required_csq_out <- c("GENE_ID", "GENE_SYMBOL", "TRANSCRIPT", "HGVSg", "HGVSc", "HGVSp",
                         "VEP_CONSEQUENCE", "CLINVAR", "SIFT", "PolyPhen", "REVEL",
                         "am_class", "am_pathogenicity", "CADD_PHRED", "CADD_RAW")
  for (col in required_csq_out) {
    if (!col %in% names(snvs_data_melt)) snvs_data_melt[, (col) := NA_character_]
  }

  # --- Build core output table ---------------------------------------------
  core <- snvs_data_melt[, .(
    ID,
    CATEGORY   = "SNV & Indel",
    VAR_TYPE   = ifelse(nchar(REF) == nchar(ALT), "SNV",
                        ifelse(nchar(REF) > nchar(ALT), "Deletion", "Insertion")),
    CHROM, POS,
    VAR_LENGTH = ifelse(nchar(REF) == nchar(ALT), 1L, abs(nchar(REF) - nchar(ALT))),
    REF, ALT, QUAL, FILTER,
    GENE_ID, GENE_SYMBOL, TRANSCRIPT,
    HGVSg, HGVSc, HGVSp,
    VEP_CONSEQUENCE,
    CLINVAR,
    CLINVAR_ID,
    gnomAD_ID,
    AF,
    genomes_AF,
    exomes_AF,
    N_HOM_ALT,
    genomes_N_HOM_ALT,
    exomes_N_HOM_ALT,
    N_Cohort,
    SIFT, PolyPhen, REVEL,
    am_class, am_pathogenicity,
    CADD_PHRED, CADD_RAW,
    SpliceAI_pred,
    Donor_Loss     = suppressWarnings(as.numeric(Donor_Loss)),
    Donor_Gain     = suppressWarnings(as.numeric(Donor_Gain)),
    Acceptor_Loss  = suppressWarnings(as.numeric(Acceptor_Loss)),
    Acceptor_Gain  = suppressWarnings(as.numeric(Acceptor_Gain))
  )]

  # AD/DP/GQ/PS come straight from the FORMAT cast and VAF_n may be unmapped,
  # so any of them can be absent (PS when the VCF is not phased). GT is
  # required = TRUE and is left to fail.
  snvs_data_melt <- ensure_sample_columns(snvs_data_melt, c(ad_cols, dp_cols, gq_cols, ps_cols), NA_integer_)
  snvs_data_melt <- ensure_sample_columns(snvs_data_melt, vaf_cols, NA_real_)

  full <- cbind(core,
                snvs_data_melt[, c(ad_cols, dp_cols, vaf_cols, gt_cols, gq_cols, ps_cols), with = FALSE])

  full[, CLINVAR := stringr::str_replace_all(CLINVAR, "&", ",")]
  full[CLINVAR == "", CLINVAR := NA]

  for (col_name in grep("^GT_", names(full), value = TRUE)) {
    idx     <- tstrsplit(col_name, "_", fixed = TRUE)[[2]]
    new_col <- paste0("alt_allele_count_", idx)
    full[, (new_col) :=
      2L - (stringr::str_count(get(col_name), "0") +
            stringr::str_count(get(col_name), "\\."))
    ]
  }

  # No unique() here: ID carries the row number, so every row is already distinct
  cat("SNV data processed.\n")
  return(full)
}

# -------------------------------------------------------------------------
# process_sv_data
# -------------------------------------------------------------------------

#' Process SV VCF to wide annotated table (v2 — mapping-driven)
#'
#' @param svs_vcf          Path to gzipped SV VCF (.vcf.gz)
#' @param pedigree_data    data.table with columns sample_id, kinship, code.
#'   code (1..N, proband = 1) is the per-sample column suffix (GT_<code>, ...)
#' @param svs_vcf_cohort   Optional cohort VCF (currently unused; reserved)
#' @param svlog_static     Optional SVlog static TSV for annotation
#' @param svlog_db         Optional SVlog database TSV (reserved)
#' @param sv_field_mapping Optional path to user SV field-mapping override TSV
#' @return data.table
#' @export
process_sv_data <- function(svs_vcf, pedigree_data,
                                svs_vcf_cohort  = NA,
                                svlog_static    = NULL,
                                svlog_db        = NULL,
                                sv_field_mapping = NULL) {
  cat("Processing SV VCF:", svs_vcf, "\n")
  if (!file.exists(svs_vcf)) stop("SV VCF file not found: ", svs_vcf)

  mapping <- load_field_mapping("sv", sv_field_mapping)

  # --- SVlog ---------------------------------------------------------------
  svlog_dt <- NULL
  if (!is.null(svlog_static)) {
    if (!file.exists(svlog_static)) stop("SVlog file not found: ", svlog_static)
    cat("Using SVlog table:", svlog_static, "\n")
    svlog_dt <- data.table::fread(svlog_static, sep = "\t", header = TRUE)

    if ("variant_id" %in% names(svlog_dt)) {
      data.table::setnames(svlog_dt, "variant_id", "ID")
    }
    data.table::setnames(svlog_dt, names(svlog_dt), toupper(names(svlog_dt)))

    cols_to_drop <- intersect(c("CHROM", "START", "END"), names(svlog_dt))
    if (length(cols_to_drop)) svlog_dt[, (cols_to_drop) := NULL]

    if ("CONSEQUENCE" %in% names(svlog_dt)) {
      data.table::setnames(svlog_dt, "CONSEQUENCE", "SVLOG_CONSEQUENCE")
    }
  }

  # --- Read + normalise VCF ------------------------------------------------
  out        <- read_and_normalise_vcf(svs_vcf)
  svs_data   <- out$vcf_data
  vcf_header <- out$vcf_header

  svs_data[, ID := make.unique(as.character(ID), sep = ".")]

  csq_format <- vcf_header[grepl("##INFO=<ID=CSQ", V1)]
  if (!nrow(csq_format)) stop("CSQ format not found in VCF header.")
  csq_columns <- stringr::str_match(csq_format$V1, "Format: (.*)>")[, 2]
  csq_columns <- gsub('"$', '', csq_columns)
  csq_columns <- unlist(strsplit(csq_columns, "\\|"))
  if (!length(csq_columns)) stop("Failed to parse CSQ columns list.")

  svs_data <- unique(svs_data)

  # --- Pedigree ordering ---------------------------------------------------
  # sorted by YAML code, so position in trio is the column suffix
  pedigree_data <- order_pedigree_by_code(pedigree_data)
  trio <- pedigree_data$sample_id
  missing_samp <- setdiff(trio, names(svs_data))
  if (length(missing_samp)) stop("Missing samples in VCF: ", paste(missing_samp, collapse = ", "))

  data.table::setnames(svs_data, names(svs_data), gsub("#", "", names(svs_data)))
  svs_data[, VariantID := ID]

  # --- Melt to long, expand FORMAT fields ----------------------------------
  id_vars <- setdiff(names(svs_data), trio)
  svs_data_melt <- data.table::melt(
    svs_data, id.vars = id_vars, variable.name = "Sample", value.name = "Value"
  )
  if (!"FORMAT" %in% names(svs_data_melt)) stop("FORMAT column missing.")

  svs_data_melt[, num_fields := lengths(strsplit(FORMAT, ":"))]
  max_fields <- max(svs_data_melt$num_fields)
  svs_data_melt[, FORMAT := ifelse(max_fields - num_fields > 0,
                                   paste0(FORMAT, strrep(":NA", max_fields - num_fields)),
                                   FORMAT)]
  svs_data_melt[, Value := ifelse(max_fields - num_fields > 0,
                                  paste0(Value, strrep(":NA", max_fields - num_fields)),
                                  Value)]

  format_split <- svs_data_melt[, tstrsplit(FORMAT, ":", fixed = TRUE)]
  format_split <- data.table::melt(
    cbind(svs_data_melt[, .(ID, Sample)], format_split),
    id.vars = c("ID", "Sample")
  )[, .(ID, Sample, FORMAT = value)]
  value_split <- svs_data_melt[, tstrsplit(Value, ":", fixed = TRUE)]
  value_split <- data.table::melt(
    cbind(svs_data_melt[, .(ID, Sample)], value_split),
    id.vars = c("ID", "Sample")
  )[, .(ID, Sample, Value = value)]

  svs_data_melt <- merge(
    svs_data_melt[, setdiff(names(svs_data_melt), c("FORMAT", "Value")), with = FALSE],
    cbind(format_split, value_split[, .(Value)]),
    by = c("ID", "Sample")
  )
  svs_data_melt <- svs_data_melt[FORMAT != "NA"]
  svs_data_melt[, num_fields := NULL]

  trio_dt <- data.table::data.table(Sample = trio, Code = pedigree_data$code)
  svs_data_melt <- merge(svs_data_melt, trio_dt, by = "Sample")

  # --- FORMAT field selection driven by mapping ----------------------------
  sv_fmt_fields <- sv_format_fields(mapping)
  svs_data_melt <- svs_data_melt[FORMAT %in% sv_fmt_fields]
  svs_data_melt[, FORMAT := paste0(FORMAT, "_", Code)]

  wide_formula <- paste(
    names(svs_data_melt)[!names(svs_data_melt) %in% c("FORMAT", "Value", "Sample", "Code")],
    collapse = " + "
  )
  wide_formula <- sprintf("%s ~ FORMAT", wide_formula)
  svs_data_melt <- data.table::dcast(svs_data_melt, wide_formula, value.var = "Value")

  # --- Computed per-sample columns from mapping ----------------------------
  num_samples <- nrow(pedigree_data)
  ad_cols  <- paste0("AD_", seq_len(num_samples))
  dp_cols  <- paste0("DP_", seq_len(num_samples))
  vaf_cols <- paste0("VAF_", seq_len(num_samples))
  gt_cols  <- paste0("GT_", seq_len(num_samples))
  gq_cols  <- paste0("GQ_", seq_len(num_samples))
  ps_cols  <- paste0("PS_", seq_len(num_samples))

  dv_row <- mapping[field_type == "FORMAT_SV" & output_column == "AD_n"]
  dp_row <- mapping[field_type == "FORMAT_SV" & output_column == "DP_n"]

  dv_field <- if (nrow(dv_row)) paste0(trimws(strsplit(dv_row$vcf_field[1], ",", fixed = TRUE)[[1]][1]), "_") else "DV_"
  dr_field <- if (nrow(dp_row)) paste0(trimws(strsplit(dp_row$vcf_field[1], ",", fixed = TRUE)[[1]][2]), "_") else "DR_"

  for (i in seq_len(num_samples)) {
    dv_col <- paste0(dv_field, i)
    dr_col <- paste0(dr_field, i)
    gq_col <- gq_cols[i]
    ps_col <- ps_cols[i]

    # A sample with no support for a merged call carries "." in every FORMAT
    # subfield, which is legitimately NA here, so the coercion warning is
    # muffled. Coerce once per sample rather than once per use.
    dv <- if (dv_col %in% names(svs_data_melt))
      suppressWarnings(as.integer(svs_data_melt[[dv_col]]))
    dr <- if (dr_col %in% names(svs_data_melt))
      suppressWarnings(as.integer(svs_data_melt[[dr_col]]))

    if (!is.null(dv)) {
      svs_data_melt[, (ad_cols[i]) := dv]
    } else {
      svs_data_melt[, (ad_cols[i]) := NA_integer_]
    }
    if (gq_col %in% names(svs_data_melt)) {
      svs_data_melt[, (gq_col) := suppressWarnings(as.integer(svs_data_melt[[gq_col]]))]
    }
    # PS is kept as written: "." (NA) or, per the Sniffles header, 0 when the
    # call is not phased
    if (ps_col %in% names(svs_data_melt)) {
      svs_data_melt[, (ps_col) := suppressWarnings(as.integer(svs_data_melt[[ps_col]]))]
    }
    if (!is.null(dv) && !is.null(dr)) {
      depth <- dv + dr
      # a zero or missing depth gives NaN/Inf, neither of which is a fraction
      vaf <- round(dv / depth, 2)
      vaf[!is.finite(vaf)] <- NA_real_
      svs_data_melt[, (dp_cols[i])  := depth]
      svs_data_melt[, (vaf_cols[i]) := vaf]
    } else {
      svs_data_melt[, (dp_cols[i])  := NA_integer_]
      svs_data_melt[, (vaf_cols[i]) := NA_real_]
    }
  }

  # --- CSQ parsing ---------------------------------------------------------
  svs_data_melt[, CSQ := stringr::str_extract(INFO, "CSQ=[^;]+")]
  svs_data_melt[, CSQ := sub("^CSQ=", "", CSQ)]
  csq_split <- svs_data_melt[, tstrsplit(CSQ, "|", fixed = TRUE)]
  if (ncol(csq_split) < length(csq_columns)) {
    missing_n <- length(csq_columns) - ncol(csq_split)
    for (k in seq_len(missing_n)) {
      csq_split[, paste0("V", ncol(csq_split) + 1) :=
        ifelse(is.na(V1), NA_character_, "")]
    }
  }
  data.table::setnames(csq_split, csq_columns)
  svs_data_melt <- cbind(svs_data_melt, csq_split)

  # --- Apply CSQ / INFO_SUB field mapping ----------------------------------
  svs_data_melt <- add_info_sub_columns(svs_data_melt, mapping, vcf_header)
  extract_annotation_columns(svs_data_melt, mapping)

  # --- INFO field extraction via mapping -----------------------------------
  info_rows <- mapping[field_type == "INFO"]
  for (i in seq_len(nrow(info_rows))) {
    tag      <- info_rows$vcf_field[i]
    out_col  <- info_rows$output_column[i]
    pattern  <- paste0(".*", tag, "=([^;]*).*")

    raw_val <- ifelse(
      grepl(paste0("(^|;)", tag, "="), svs_data_melt$INFO),
      sub(pattern, "\\1", svs_data_melt$INFO),
      NA_character_
    )

    if (identical(tag, "SVLEN")) {
      svs_data_melt[, (out_col) := suppressWarnings(abs(as.numeric(raw_val)))]
    } else {
      svs_data_melt[, (out_col) := raw_val]
    }
  }

  # Fallback for VAR_TYPE / VAR_LENGTH if INFO extraction gave nothing
  if (!"VAR_TYPE"   %in% names(svs_data_melt)) svs_data_melt[, VAR_TYPE   := NA_character_]
  if (!"VAR_LENGTH" %in% names(svs_data_melt)) svs_data_melt[, VAR_LENGTH := NA_real_]

  # --- SVscanner tags (generic INFO loop, unchanged from v1) ---------------
  svscanner_tags <- c(
    "RM_CLASSIFICATION", "RM_RECIPROCAL", "RM_TOTAL_SV_COVERAGE",
    "TRF_CLASSIFICATION", "TRF_SV_COVERAGE", "TRF_PERIOD_SIZE",
    "TRF_COPY_NUMBER", "TRF_TOTAL_SV_COVERAGE",
    "CONSENSUS_REPEAT", "FINAL_CLASSIFICATION"
  )
  for (tag in svscanner_tags) {
    if (!tag %in% names(svs_data_melt)) {
      svs_data_melt[, (tag) := ifelse(
        grepl(paste0("(^|;)", tag, "="), INFO),
        sub(paste0(".*", tag, "=([^;]*).*"), "\\1", INFO),
        NA_character_
      )]
    }
  }

  required_cols <- c("CLIN_SIG", "CLINVAR_ID", "gnomAD_sv_N_HOMALT")
  for (col in required_cols) if (!col %in% names(svs_data_melt)) svs_data_melt[[col]] <- NA

  if (!is.na(svs_vcf_cohort)) {
    cat("SV cohort VCF not used. TODO: decide\n")
  }

  # --- Ensure CSQ output columns exist -------------------------------------
  sv_csq_out <- c("GENE_ID", "GENE_SYMBOL", "TRANSCRIPT",
                  "HGVSg", "HGVSc", "HGVSp", "VEP_CONSEQUENCE")
  for (col in sv_csq_out) {
    if (!col %in% names(svs_data_melt)) svs_data_melt[, (col) := NA_character_]
  }

  # --- Build core output table ---------------------------------------------
  core <- svs_data_melt[, .(
    ID,
    CATEGORY   = "SV",
    VAR_TYPE,
    CHROM, POS,
    VAR_LENGTH = abs(suppressWarnings(as.numeric(VAR_LENGTH))),
    REF, ALT, QUAL, FILTER,
    GENE_ID, GENE_SYMBOL, TRANSCRIPT,
    HGVSg, HGVSc, HGVSp,
    VEP_CONSEQUENCE,
    RM_CLASSIFICATION, RM_RECIPROCAL, RM_TOTAL_SV_COVERAGE,
    TRF_CLASSIFICATION, TRF_SV_COVERAGE, TRF_PERIOD_SIZE,
    TRF_COPY_NUMBER, TRF_TOTAL_SV_COVERAGE,
    CONSENSUS_REPEAT, FINAL_CLASSIFICATION
  )]

  # GQ and PS come straight from the FORMAT cast, so they can be absent (PS
  # when the calls are not phased); AD/DP/VAF are created above either way.
  # GT is required = TRUE and is left to fail.
  svs_data_melt <- ensure_sample_columns(svs_data_melt, c(ad_cols, dp_cols, gq_cols, ps_cols), NA_integer_)
  svs_data_melt <- ensure_sample_columns(svs_data_melt, vaf_cols, NA_real_)

  full <- cbind(core,
                svs_data_melt[, c(ad_cols, dp_cols, vaf_cols, gt_cols, gq_cols, ps_cols), with = FALSE])

  # --- SVlog merge ---------------------------------------------------------
  if (!is.null(svlog_dt)) {
    overlap <- setdiff(intersect(names(svlog_dt), names(full)), "ID")
    if (length(overlap)) {
      data.table::setnames(svlog_dt, old = overlap, new = paste0("SVLOG_", overlap))
    }
    full <- merge(full, svlog_dt, by = "ID", all = TRUE)
  }

  for (col_name in grep("^GT_", names(full), value = TRUE)) {
    idx     <- tstrsplit(col_name, "_", fixed = TRUE)[[2]]
    new_col <- paste0("alt_allele_count_", idx)
    full[, (new_col) :=
      2L - (stringr::str_count(get(col_name), "0") +
            stringr::str_count(get(col_name), "\\."))
    ]
  }

  cat("SV data processed.\n")
  return(unique(full))
}

# -------------------------------------------------------------------------
# VCF reader + CSQ normaliser (shared by SNV and SV paths)
# -------------------------------------------------------------------------

#' Shell command that decompresses a gzipped file to stdout
#'
#' bgzip decompresses plain gzip as well as BGZF, and multithreaded; several
#' times faster than gunzip on a whole-genome VCF. Falls back to gunzip.
#'
#' @param path Path to a .gz file
#' @return Command string for \code{data.table::fread(cmd = )}
#' @keywords internal
decompress_cmd <- function(path) {
  tool <- if (nzchar(Sys.which("bgzip"))) "bgzip -dc -@ 4" else "gunzip -c"
  paste(tool, shQuote(path))
}

#' Read the ## meta-information lines of a gzipped VCF.
#'
#' Stops at the first line that does not start with "##" (the #CHROM line), so
#' only the header is decompressed rather than the whole file.
#'
#' @param vcf_path Path to gzipped VCF (.vcf.gz)
#' @return Character vector of ## lines.
#' @keywords internal
read_vcf_meta_lines <- function(vcf_path) {
  con <- gzfile(vcf_path, "r")
  on.exit(close(con))
  meta <- character(0)
  repeat {
    chunk <- readLines(con, n = 1000L, warn = FALSE)
    if (!length(chunk)) break
    is_meta <- startsWith(chunk, "##")
    if (!all(is_meta)) {
      meta <- c(meta, chunk[seq_len(which.min(is_meta) - 1L)])
      break
    }
    meta <- c(meta, chunk)
  }
  meta
}

#' Read VCF and normalise functional annotations to CSQ
#'
#' Returns data unchanged if CSQ is already present. Otherwise converts ANN
#' (SnpEff) or BCSQ (BCFtools) to a pseudo-CSQ field using the mapping tables
#' in inst/extdata/preprocess/.
#'
#' @param vcf_path Path to gzipped VCF (.vcf.gz)
#' @return list(vcf_data, vcf_header)
#' @keywords internal
read_and_normalise_vcf <- function(vcf_path) {
  if (!file.exists(vcf_path)) {
    stop("VCF file not found: ", vcf_path)
  }

  vcf_data <- data.table::fread(
    cmd    = decompress_cmd(vcf_path),
    sep    = "\t",
    skip   = "#CHROM",
    header = TRUE
  )

  vcf_header <- data.table::data.table(V1 = read_vcf_meta_lines(vcf_path))

  has_csq  <- any(grepl("^##INFO=<ID=CSQ\\b",  vcf_header$V1))
  has_ann  <- any(grepl("^##INFO=<ID=ANN\\b",  vcf_header$V1))
  has_bcsq <- any(grepl("^##INFO=<ID=BCSQ\\b", vcf_header$V1))

  if (has_csq) {
    return(list(vcf_data = vcf_data, vcf_header = vcf_header))
  }

  header_file <- system.file("extdata", "preprocess", "CSQ_ANN_BSQ_header.txt", package = "puzzleapp")
  if (header_file == "") stop("Resource file 'CSQ_ANN_BSQ_header.txt' not found in extdata.")
  hdr_lines <- readLines(header_file, warn = FALSE)

  csq_header_line <- hdr_lines[grepl("^##INFO=<ID=CSQ\\b", hdr_lines)]
  if (!length(csq_header_line)) stop("Canonical CSQ header line not found in CSQ_ANN_BSQ_header.txt.")

  csq_format_str <- sub('.*Format: *([^"]*)".*', "\\1", csq_header_line)
  csq_columns    <- trimws(strsplit(csq_format_str, "\\|")[[1]])
  if (!length(csq_columns)) stop("Failed to parse canonical CSQ columns from CSQ_ANN_BSQ_header.txt.")

  mapping_file <- system.file("extdata", "preprocess", "CSQ_mapping.tsv", package = "puzzleapp")
  if (mapping_file == "") stop("Resource file 'CSQ_mapping.tsv' not found in extdata.")

  csq_map <- data.table::fread(mapping_file, sep = "\t", header = TRUE)
  required_map_cols <- c("VEP_CSQ_field", "SnpEff_ANN_field", "BCFtools_BCSQ_field")
  missing_map_cols  <- setdiff(required_map_cols, names(csq_map))
  if (length(missing_map_cols)) {
    stop("CSQ_mapping.tsv missing column(s): ", paste(missing_map_cols, collapse = ", "))
  }

  if (!"INFO" %in% names(vcf_data)) stop("VCF data does not contain an INFO column.")

  if (has_ann) {
    tag            <- "ANN"
    mapping_col    <- "SnpEff_ANN_field"
    tag_header_idx <- which(grepl("^##INFO=<ID=ANN\\b", vcf_header$V1))[1]
  } else if (has_bcsq) {
    tag            <- "BCSQ"
    mapping_col    <- "BCFtools_BCSQ_field"
    tag_header_idx <- which(grepl("^##INFO=<ID=BCSQ\\b", vcf_header$V1))[1]
  } else {
    stop("Neither CSQ, ANN nor BCSQ INFO header found in VCF: ", vcf_path)
  }

  tag_header_raw <- vcf_header$V1[tag_header_idx]

  if (tag == "ANN") {
    if (!grepl("Functional annotations:", tag_header_raw)) {
      stop("ANN INFO header does not contain 'Functional annotations:' text.")
    }
    tag_format_str <- sub(".*Functional annotations: *'([^']*)'.*", "\\1", tag_header_raw)
  } else {
    if (!grepl("Format:", tag_header_raw)) {
      stop("BCSQ INFO header does not contain 'Format:' text.")
    }
    tag_format_str <- sub('.*Format: *([^"]*)".*', "\\1", tag_header_raw)
  }
  tag_columns <- trimws(strsplit(tag_format_str, "\\|")[[1]])
  if (!length(tag_columns)) stop("Failed to parse ", tag, " columns from INFO header.")

  cat("Normalising ", tag, " to CSQ for VCF: ", vcf_path, "\n", sep = "")
  csq_vec <- build_csq_from_tag(
    info_vec    = vcf_data$INFO,
    tag         = tag,
    tag_columns = tag_columns,
    csq_columns = csq_columns,
    csq_map     = csq_map,
    mapping_col = mapping_col
  )
  cat("CSQ normalisation complete.\n")

  empty_info <- is.na(vcf_data$INFO) | vcf_data$INFO == ""
  vcf_data[empty_info & !is.na(csq_vec) & csq_vec != "",
           INFO := paste0("CSQ=", csq_vec[empty_info & !is.na(csq_vec) & csq_vec != ""])]
  vcf_data[!empty_info & !is.na(csq_vec) & csq_vec != "",
           INFO := paste0(INFO, ";CSQ=", csq_vec[!empty_info & !is.na(csq_vec) & csq_vec != ""])]

  cat("Ensuring CSQ INFO header is present in VCF header.\n")
  if (!any(grepl("^##INFO=<ID=CSQ\\b", vcf_header$V1))) {
    info_idx <- grep("^##INFO=", vcf_header$V1)
    if (length(info_idx)) {
      insert_pos <- max(info_idx) + 1L
      vcf_header <- data.table::rbindlist(list(
        vcf_header[seq_len(insert_pos - 1L)],
        data.table::data.table(V1 = csq_header_line),
        vcf_header[seq(insert_pos, nrow(vcf_header))]
      ), use.names = TRUE, fill = TRUE)
    } else {
      vcf_header <- data.table::rbindlist(
        list(vcf_header, data.table::data.table(V1 = csq_header_line)),
        use.names = TRUE, fill = TRUE
      )
    }
  }

  list(vcf_data = vcf_data, vcf_header = vcf_header)
}

# -------------------------------------------------------------------------
# Generic tag -> CSQ normaliser
# -------------------------------------------------------------------------

#' Build CSQ strings from an annotation tag (ANN or BCSQ)
#'
#' @param info_vec    Character vector of INFO column values.
#' @param tag         Tag name in INFO ("ANN" or "BCSQ").
#' @param tag_columns Character vector: field order for the tag (from header).
#' @param csq_columns Canonical CSQ schema (from CSQ header).
#' @param csq_map     Mapping table with VEP_CSQ_field + mapping cols.
#' @param mapping_col Column name in csq_map to use.
#' @return Character vector of CSQ strings, one per element of info_vec.
#' @keywords internal
build_csq_from_tag <- function(info_vec, tag, tag_columns,
                                csq_columns, csq_map, mapping_col) {
  tag_pattern <- paste0(tag, "=[^;]+")
  tag_raw <- stringr::str_extract(info_vec, tag_pattern)
  tag_val <- sub(paste0("^", tag, "="), "", tag_raw)
  tag_val[is.na(tag_raw)] <- NA_character_

  if (!mapping_col %in% names(csq_map)) {
    stop("Mapping column ", mapping_col, " not found in csq_map.")
  }
  map_subset <- csq_map[!is.na(get(mapping_col)) & get(mapping_col) != ""]

  build_one <- function(one_val) {
    if (is.na(one_val) || one_val == "") return(NA_character_)

    entry  <- strsplit(one_val, ",", fixed = TRUE)[[1]][1]
    fields <- strsplit(entry, "\\|")[[1]]
    if (length(fields) < length(tag_columns)) {
      fields <- c(fields, rep("", length(tag_columns) - length(fields)))
    }
    names(fields) <- tag_columns

    csq_vals <- character(length(csq_columns))
    for (j in seq_along(csq_columns)) {
      val     <- ""
      map_row <- map_subset[VEP_CSQ_field == csq_columns[j]]
      if (nrow(map_row) == 1L) {
        tag_name <- map_row[[mapping_col]]
        if (!is.null(tag_name) && !is.na(tag_name) &&
            nzchar(tag_name) && tag_name %in% names(fields)) {
          val <- fields[[tag_name]]
        }
      }
      csq_vals[j] <- ifelse(is.na(val), "", val)
    }
    paste(csq_vals, collapse = "|")
  }

  vapply(tag_val, build_one, character(1L))
}
