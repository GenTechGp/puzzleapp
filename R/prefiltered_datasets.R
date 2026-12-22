# Prefiltered datasets: run_pipeline() output folders (perhaps post-filtered
# further by hand) that Load Data reads in place of the config's TSVs, to load
# a smaller table than the full one.

# The files run_pipeline() writes into its output_dir. A folder holding either
# is a prefiltered dataset.
PIPELINE_OUTPUT_FILES <- c(snv = "filtered_snv.tsv", sv = "filtered_sv.tsv")

# The prefiltered datasets in folder: the folder itself and each folder
# directly in it that holds a run_pipeline() output file. A file of 1 byte or
# less counts as absent: run_pipeline() writes a bare newline for a table it
# had no input for. One row per dataset, newest first: name, dir, snvs_tsv and
# svs_tsv (NA when absent), snv_bytes and sv_bytes, modified (the newer file's
# time) and label (for the dropdown). Stops when folder is not a directory.
scan_prefiltered_datasets <- function(folder) {
  if (!is.character(folder) || length(folder) != 1 || is.na(folder) || !nzchar(trimws(folder))) {
    stop("No folder given.")
  }
  folder <- path.expand(trimws(folder))
  if (!dir.exists(folder)) stop("Folder not found: ", folder)
  if (folder != "/") folder <- sub("/+$", "", folder)

  dirs <- c(folder, list.dirs(folder, full.names = TRUE, recursive = FALSE))
  file_of <- function(which) file.path(dirs, PIPELINE_OUTPUT_FILES[[which]])
  info_of <- function(paths) file.info(paths, extra_cols = FALSE)
  snv <- info_of(file_of("snv"))
  sv  <- info_of(file_of("sv"))
  has_snv <- !is.na(snv$size) & !snv$isdir & snv$size > 1
  has_sv  <- !is.na(sv$size)  & !sv$isdir  & sv$size > 1

  snvs_tsv  <- ifelse(has_snv, file_of("snv"), NA_character_)
  svs_tsv   <- ifelse(has_sv, file_of("sv"), NA_character_)
  snv_bytes <- ifelse(has_snv, snv$size, NA_real_)
  sv_bytes  <- ifelse(has_sv, sv$size, NA_real_)
  modified  <- pmax(ifelse(has_snv, as.numeric(snv$mtime), NA_real_),
                    ifelse(has_sv, as.numeric(sv$mtime), NA_real_), na.rm = TRUE)
  keep <- which(has_snv | has_sv)
  keep <- keep[order(-modified[keep], basename(dirs)[keep])]
  modified <- as.POSIXct(modified[keep], origin = "1970-01-01")
  data.table::data.table(
    name = basename(dirs)[keep], dir = dirs[keep],
    snvs_tsv = snvs_tsv[keep], svs_tsv = svs_tsv[keep],
    snv_bytes = snv_bytes[keep], sv_bytes = sv_bytes[keep],
    modified = modified,
    label = prefiltered_dataset_label(basename(dirs)[keep], snv_bytes[keep], sv_bytes[keep], modified)
  )
}

# "dom_permissive · SNV 210 MB · SV under 1 MB · 2026-12-10 14:32"; "no SNV" /
# "no SV" for a file the dataset lacks
prefiltered_dataset_label <- function(name, snv_bytes, sv_bytes, modified) {
  size_of <- function(what, bytes) {
    vapply(bytes, function(b) if (is.na(b)) paste("no", what) else paste(what, format_file_size(b)), character(1))
  }
  sprintf("%s \u00b7 %s \u00b7 %s \u00b7 %s", name, size_of("SNV", snv_bytes), size_of("SV", sv_bytes),
          format(modified, "%Y-%m-%d %H:%M"))
}
