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

# The dropdown's value for "back to the TSVs from before any dataset was picked"
PREFILTERED_CONFIG_CHOICE <- "<config>"

# The dropdown's choices for scanned datasets (scan_prefiltered_datasets()):
# a blank (shows the placeholder), the config entry, then each dataset's label
# with its folder as the value
prefiltered_dataset_choices <- function(datasets) {
  c(stats::setNames("", ""),
    stats::setNames(PREFILTERED_CONFIG_CHOICE, "(TSVs from the config file)"),
    stats::setNames(datasets$dir, datasets$label))
}

# What the SNV and SV TSV fields hold after picking choice in the dropdown.
# fields: list(snvs_tsv, svs_tsv) as they are now; filled: the paths picks put
# in them so far; base: each field's path from before (from the config file or
# typed), NULL until the first pick. A field holding a path no pick put there
# is its new base. A dataset fills its files; for a file it lacks, the field
# goes back to its base. The config entry puts both bases back.
# Returns list(fields, base, filled, note), note "" or the text for the user.
prefiltered_pick <- function(choice, datasets, fields, base = NULL, filled = character()) {
  base <- prefiltered_full_paths(fields, base, filled)
  if (identical(choice, PREFILTERED_CONFIG_CHOICE)) {
    return(list(fields = base, base = base, filled = filled, note = ""))
  }
  ds <- datasets[datasets$dir == choice, ]
  if (nrow(ds) != 1) stop("Not a scanned prefiltered dataset: ", choice)
  field_label <- c(snvs_tsv = "SNVs & Indels TSV", svs_tsv = "SVs TSV")
  notes <- character()
  for (f in c("snvs_tsv", "svs_tsv")) {
    if (!is.na(ds[[f]][1])) {
      fields[[f]] <- ds[[f]][1]
      filled <- union(filled, fields[[f]])
    } else {
      fields[[f]] <- base[[f]]
      file <- PIPELINE_OUTPUT_FILES[[if (f == "snvs_tsv") "snv" else "sv"]]
      notes <- c(notes, if (nzchar(base[[f]])) {
        sprintf("'%s' has no %s, so %s is back to %s.", ds$name[1], file, field_label[[f]], base[[f]])
      } else {
        sprintf("'%s' has no %s, so %s is empty.", ds$name[1], file, field_label[[f]])
      })
    }
  }
  list(fields = fields, base = base, filled = filled, note = paste(notes, collapse = " "))
}

# The SNV and SV TSV fields' full-data paths: a field holding a path a pick put
# there (filled) gives its path from before (base; "" when none), any other
# value is its own. What Save to yml writes for them.
prefiltered_full_paths <- function(fields, base = NULL, filled = character()) {
  out <- list(snvs_tsv = "", svs_tsv = "")
  for (f in names(out)) {
    out[[f]] <- if (fields[[f]] %in% filled) base[[f]] %||% "" else fields[[f]]
  }
  out
}

# For the Save to yml dialog: "" when the fields hold no prefiltered dataset's
# file, else which full-data paths the YAML gets in their place (and that the
# folder box, when set, is saved as prefiltered_dir)
prefiltered_save_note <- function(fields, base = NULL, filled = character(), folder = "") {
  full <- prefiltered_full_paths(fields, base, filled)
  field_label <- c(snvs_tsv = "SNVs & Indels TSV", svs_tsv = "SVs TSV")
  swapped <- names(full)[vapply(names(full), function(f) !identical(full[[f]], fields[[f]]), logical(1))]
  if (length(swapped) == 0) return("")
  paths <- vapply(swapped, function(f) {
    sprintf("%s: %s", field_label[[f]], if (nzchar(full[[f]])) full[[f]] else "(empty)")
  }, character(1))
  paste0(sprintf("A prefiltered dataset is picked: the YAML gets the full-data paths from before it was picked (%s).",
                 paste(paths, collapse = "; ")),
         if (nzchar(trimws(folder %||% ""))) " Its folder is saved as prefiltered_dir, to pick it again after Load yml." else "")
}
