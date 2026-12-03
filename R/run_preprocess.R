# NOTE: Despite the .py extension this is R code. Rename to preprocess_vcf.R if appropriate.
#' Preprocess SNV/SV VCFs using a YAML config that already defines output TSV paths
#'
#' This function:
#'   1. Reads a pipeline YAML file.
#'   2. If paths$snvs_vcf and paths$snvs_tsv are present, runs SNV preprocessing and writes to paths$snvs_tsv.
#'   3. If paths$svs_vcf and paths$svs_tsv are present, runs SV preprocessing and writes to paths$svs_tsv.
#'   4. Optionally adds N_Cohort from paths$snvs_cohort_counts, a precomputed
#'      cohort carrier-count table (passed to process_snv_data).
#'   5. Does NOT modify or rewrite the YAML file.
#'
#' Expected YAML structure (minimum):
#' paths:
#'   snvs_vcf: /abs/path/to/input.snvs.vcf.gz            # optional (for SNV)
#'   snvs_tsv: /abs/path/to/output_snv.tsv               # required if snvs_vcf given
#'   snvs_cohort_counts: /abs/path/to/cohort_counts.tsv.gz  # optional (enables N_Cohort)
#'   svs_vcf:  /abs/path/to/input.svs.vcf.gz             # optional (for SV)
#'   svs_tsv:  /abs/path/to/output_sv.tsv                # required if svs_vcf given
#'   svlog_static: /abs/path/to/svlog_static.tsv         # optional (SVlog static)
#'   svlog_db:     /abs/path/to/svlog_db.tsv             # optional (SVlog database)
#'
#' snvs_tsv and svs_tsv may instead end in .tsv.gz; fwrite() will compress the
#' output and fread() will decompress it transparently on read, saving disk space.
#'
#' Each written TSV gets an md5 sidecar next to it (the TSV path plus `.md5`,
#' in `md5sum` format), so the app and run_pipeline() can record the data's md5 in their
#' provenance without hashing a large file. An existing sidecar is replaced,
#' with a warning; with write_md5 = FALSE it is left in place, with a warning
#' (it predates the new TSV, so provenance ignores it). If the sidecar cannot
#' be written, a message says so and preprocessing carries on.
#'
#' snvs_cohort_counts is a tab-separated table (.tsv or .tsv.gz) with a header
#' holding CHROM, POS, REF, ALT and N_Cohort, one row per allele. Build it from a
#' cohort VCF with the script at
#' system.file("scripts", "make_cohort_counts.sh", package = "puzzleapp").
#' The former key snvs_vcf_cohort is no longer supported and stops with an error.
#'
#' samples:
#'   - sample_id: SAMPLE1
#'     kinship: proband
#'   - sample_id: SAMPLE2
#'     kinship: mother
#'
#' @param config_yaml Path to the YAML configuration file.
#' @param validate Logical; if TRUE (default) perform strict key checks.
#' @param verbose Logical; print progress messages (default TRUE).
#' @param write_md5 Logical; write an md5 sidecar next to each TSV (default TRUE).
#' @return Invisibly returns a list with elements:
#'   $snv_path (written SNV TSV or NULL),
#'   $sv_path (written SV TSV or NULL),
#'   $snv_md5, $sv_md5 (md5 written to the sidecar, or NA),
#'   $snv_dt (data.table or NULL),
#'   $sv_dt (data.table or NULL),
#'   $snvs_cohort_counts (cohort carrier-count table path or NA)
#' @export
run_preprocess <- function(config_yaml,
                       validate = TRUE,
                       verbose  = TRUE,
                       write_md5 = TRUE) {
  yaml_path <- config_yaml
  if (!requireNamespace("yaml", quietly = TRUE)) {
    stop("Package 'yaml' is required.")
  }
  if (!file.exists(yaml_path)) {
    stop("YAML file not found: ", yaml_path)
  }
  cfg <- yaml::read_yaml(yaml_path)

  if (validate) {
    if (is.null(cfg$samples) || !length(cfg$samples)) {
      stop("YAML must contain a non-empty 'samples' list.")
    }
    if (is.null(cfg$paths)) {
      stop("YAML must contain a 'paths' block.")
    }
  }

  # Build pedigree (sample_id, kinship, code). code sets the per-sample column
  # suffix, so it is validated here, before any VCF is read.
  ped <- data.table::rbindlist(lapply(cfg$samples, data.table::as.data.table), fill = TRUE)
  if (!all(c("sample_id", "kinship") %in% names(ped))) {
    stop("Each sample must include 'sample_id' and 'kinship'.")
  }
  pedigree_data <- order_pedigree_by_code(
    ped[, intersect(c("sample_id", "kinship", "code"), names(ped)), with = FALSE]
  )

  paths <- cfg$paths %||% list()
  if (verbose) {
    cat("Paths keys:\n")
    print(names(paths))
  }

  # Extract paths (scalar expected)
  snvs_vcf          <- paths$snvs_vcf          %||% NULL
  snvs_tsv          <- paths$snvs_tsv          %||% NULL
  snvs_cohort_counts <- paths$snvs_cohort_counts %||% NA
  svs_vcf         <- paths$svs_vcf           %||% NULL
  svs_tsv           <- paths$svs_tsv           %||% NULL
  svlog_static      <- paths$svlog_static      %||% NULL
  svlog_db          <- paths$svlog_db          %||% NULL
  snv_field_mapping <- paths$snv_field_mapping %||% NULL
  sv_field_mapping  <- paths$sv_field_mapping  %||% NULL

  if (verbose && !is.null(snv_field_mapping))
    message("[preprocess] SNV field mapping override: ", snv_field_mapping)
  if (verbose && !is.null(sv_field_mapping))
    message("[preprocess] SV field mapping override: ", sv_field_mapping)

  # Validation rules
  if (!is.null(snvs_vcf) && is.null(snvs_tsv)) {
    stop("paths$snvs_tsv must be specified when paths$snvs_vcf is present.")
  }
  if (!is.null(svs_vcf) && is.null(svs_tsv)) {
    stop("paths$svs_tsv must be specified when paths$svs_vcf is present.")
  }
  if (is.null(snvs_vcf) && is.null(svs_vcf)) {
    stop("At least one of paths$snvs_vcf or paths$svs_vcf must be defined.")
  }
  # Counting carriers from a cohort VCF in R does not scale (a 326-sample
  # cohort ran out of memory), so only a precomputed count table is accepted.
  # An empty value is unset and passes, as for every other key.
  if (!is.null(paths$snvs_vcf_cohort %||% NULL)) {
    stop("paths$snvs_vcf_cohort is no longer supported. Build a cohort carrier-count ",
         "table with the script at\n  ",
         system.file("scripts", "make_cohort_counts.sh", package = "puzzleapp"),
         "\nand set paths$snvs_cohort_counts to it instead.", call. = FALSE)
  }
  if (!is.na(snvs_cohort_counts) && !file.exists(snvs_cohort_counts)) {
    stop("snvs_cohort_counts specified but file not found: ", snvs_cohort_counts)
  }

  result <- list(
    snv_path = NULL,
    sv_path = NULL,
    snv_md5 = NA_character_,
    sv_md5 = NA_character_,
    snv_dt = NULL,
    sv_dt = NULL,
    snvs_cohort_counts = snvs_cohort_counts,
    svlog_static = svlog_static,
    svlog_db = svlog_db
  )

  # Ensure output directory for each TSV exists (if paths provided)
  ensure_parent_dir <- function(p) {
    dirp <- dirname(p)
    if (!dir.exists(dirp)) {
      dir.create(dirp, recursive = TRUE, showWarnings = FALSE)
    }
  }

  # SNV preprocessing
  if (!is.null(snvs_vcf)) {
    if (!file.exists(snvs_vcf)) {
      stop("SNV VCF not found: ", snvs_vcf)
    }
    if (verbose) message("[preprocess] SNV: ", snvs_vcf, " -> ", snvs_tsv)
    if (verbose && !is.na(snvs_cohort_counts)) {
      message("[preprocess] SNV cohort counts: ", snvs_cohort_counts)
    }
    ensure_parent_dir(snvs_tsv)
    snv_dt <- process_snv_data(
      snvs_vcf           = snvs_vcf,
      pedigree_data      = pedigree_data,
      snvs_cohort_counts = snvs_cohort_counts,
      snv_field_mapping  = snv_field_mapping
    )

    # snv_dt <- snv_dt[1:10000, ]
    data.table::fwrite(snv_dt, snvs_tsv, sep = "\t", quote = FALSE, na = "NA")
    result$snv_path <- snvs_tsv
    result$snv_dt <- snv_dt
    if (verbose) message("[preprocess] Wrote SNV TSV: ", snvs_tsv)
    result$snv_md5 <- update_md5_sidecar(snvs_tsv, write = write_md5, verbose = verbose)
  }

  # SV preprocessing (only if both VCF and TSV path provided)
  if (!is.null(svs_vcf)) {
    if (!file.exists(svs_vcf)) {
      stop("SV VCF not found: ", svs_vcf)
    }
    if (verbose) message("[preprocess] SV: ", svs_vcf, " -> ", svs_tsv)
    ensure_parent_dir(svs_tsv)
    sv_dt <- process_sv_data(
      svs_vcf          = svs_vcf,
      pedigree_data    = pedigree_data,
      svlog_static     = svlog_static,
      svlog_db         = svlog_db,
      sv_field_mapping = sv_field_mapping
    )
    data.table::fwrite(sv_dt, svs_tsv, sep = "\t", quote = FALSE, na = "NA")
    result$sv_path <- svs_tsv
    result$sv_dt <- sv_dt
    if (verbose) message("[preprocess] Wrote SV TSV: ", svs_tsv)
    result$sv_md5 <- update_md5_sidecar(svs_tsv, write = write_md5, verbose = verbose)
  }

  # generate coverage and vaf qc plots html paths
  generate_qc_htmls_from_config(yaml_path)

  invisible(result)
}

# Robust null-coalescing helper (vector-safe)
`%||%` <- function(x, y) {
  if (is.null(x)) return(y)
  if (length(x) == 0) return(y)
  if (all(is.na(x))) return(y)
  if (is.character(x)) {
    tx <- trimws(x)
    if (all(!nzchar(tx))) return(y)
  }
  x
}