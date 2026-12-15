# The Filter tab's (selectFiltersServer) and Raw Filter tab's (rawFilterServer)
# test data: a trio with one SNV (in SCN1A) and one SV, and the bundled VEP terms.

preset_load_vep <- function() {
  data.table::fread(system.file("extdata", "db", "vep_consequences", "October_2025",
                                "vep_annotations.tsv", package = "puzzleapp"))
}

preset_load_store <- function(work_dir, vep) {
  shiny::reactiveValues(
    work_dir = work_dir,
    pedigree = data.table::data.table(sample_id = "P1", kinship = "proband"),
    samples = list(
      list(sample_id = "P1", kinship = "proband", status = "affected", sex = "male", code = "P"),
      list(sample_id = "M1", kinship = "mother", status = "unaffected", sex = "female", code = "M"),
      list(sample_id = "F1", kinship = "father", status = "unaffected", sex = "male", code = "F")
    ),
    original_data = list(SNV = data.table::data.table(ID = 1L, GENE_SYMBOL = "SCN1A"), SV = data.table::data.table(ID = 1L)),
    vep_consequences = vep,
    panel_app_genes = data.table::data.table(Level4 = "Epilepsy", Entity_Name = "SCN1A", Sources = "Green",
                                             Model_Of_Inheritance = "MONOALLELIC"),
    phenotype_data = data.table::data.table(HPO_ID = "HP:0001250"),
    last_applied = NULL, loaded_session = NULL, unplaced_flags = NULL
  )
}

preset_load_rx <- function() {
  list(data_version = shiny::reactiveVal(1L), panelapp_version = shiny::reactiveVal(0L),
       applied_version = shiny::reactiveVal(0L))
}

# Writes a filters.tsv (Name<TAB>Value lines) of params
write_filter_file <- function(params, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(paste(names(params), unlist(params), sep = "\t"), path)
}
