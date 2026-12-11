utils::globalVariables(c(
  # Existing
  ".", ".I", ".N", ".SD", ".row_id",
  "Entity_Name", "Entity_type", "GEL_Status", "GENE_SYMBOL", "GT_1", "GT_2", "GT_3",
  "HPO_COUNT", "HPO_ID", "ID", "INHERITANCE", "Level4",
  "Model_Of_Inheritance", "NOTES", "PANEL_APP", "PRIORITY",
  "PRIORITYFlag", "Sources", "VAR_COUNT", "VAR_COUNT_1",
  "VAR_COUNT_2", "alt_allele_count_1", "clinvar_override",
  "consequence", "gene_symbol", "hpo_id", "i.HPO_COUNT",
  "i.HPO_ID", "i.INHERITANCE", "i.NOTES", "i.PANEL_APP",
  "i.PRIORITY", "kinship", "sample_id", "spliceai_override",
  "term", "value",

  # New (from R CMD check NOTE)
  "V1", "VariantID", "CHROM", "POS", "REF", "ALT",
  "data_row", "how", "flag_no", "flag_id", "candidates", "i.row", "i.how", "i.cand",
  "num_fields", "FORMAT", "Value", "Sample", "Code", "CSQ", "INFO",
  "SpliceAI_pred", "SpliceAI_pred_SYMBOL", "SpliceAI_pred_DS_DL",
  "SpliceAI_pred_DS_DG", "SpliceAI_pred_DS_AL", "SpliceAI_pred_DS_AG",
  "SpliceAI_pred_DP_AG", "SpliceAI_pred_DP_AL", "SpliceAI_pred_DP_DG",
  "SpliceAI_pred_DP_DL", "GNOMADv4", "AF", "gnomAD_AF_joint",
  "gnomAD_ID", "ClinVar", "CLINVAR_ID", "N_Cohort", "i.N_Cohort", "fam", "QUAL",
  "FILTER", "Gene", "SYMBOL", "Feature", "HGVSg", "HGVSc", "HGVSp",
  "Consequence", "CLIN_SIG", "gnomAD_nhomalt_joint", "SIFT",
  "PolyPhen", "REVEL", "am_class", "am_pathogenicity", "CADD_PHRED",
  "CADD_RAW", "CLINVAR", "GT",
  "SVTYPE", "SVLEN", "gnomAD_sv_AF", "gnomAD_sv",
  "gnomAD_sv_N_HOMALT", "IDLIST", "IDLIST_VEC", "VEP_CONSEQUENCE", "VAR_TYPE", "CATEGORY",


  "has_suffix", "default_type", "HET", "HOM", "svlog_id", "SRC", "gnomAD_pass",
  "gnomAD_AF_max", "ont1000g_pass", "ont1000g_max_carriers", "NUM_FAMS",
  "internal_pass", "CLNSIG", "clinvar_pass", "clinvar_labels", "pass_svlog",
  "internal_max_carriers", "internal_max_families", "RM_CLASSIFICATION",
  "RM_RECIPROCAL", "RM_TOTAL_SV_COVERAGE", "TRF_CLASSIFICATION", "TRF_SV_COVERAGE",
  "TRF_PERIOD_SIZE", "TRF_COPY_NUMBER", "TRF_TOTAL_SV_COVERAGE", "CONSENSUS_REPEAT", "FINAL_CLASSIFICATION",
  "..keep_final", "name", "STRING", "carriers", "INTRON_LENGTH", "..snv_colnames", "..sv_colnames",

  "SAMPLE",
  "AVERAGE_COVERAGE",
  "avg_auto",
  "variable",
  "width",

  "VEP_CSQ_field",

  # field_mapping columns (used in dplyr/data.table NSE)
  "field_type", "output_column", "computation", "required", "vcf_field",

  # splice / genotype columns
  "Acceptor_Gain", "Acceptor_Loss", "Donor_Gain", "Donor_Loss",
  "N_HOM_ALT", "GENE_ID", "TRANSCRIPT", "VAR_LENGTH",
  # per-callset gnomAD columns (genomes/exomes reported alongside AF/N_HOM_ALT)
  "genomes_AF", "exomes_AF", "genomes_N_HOM_ALT", "exomes_N_HOM_ALT"
))
