
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 03A_Diagnostic_Mutation_Review.R
#
# PURPOSE:
# Inspect diagnostic IDH, H3 and TERT mutations before
# integrating patient-level molecular evidence.
#
# No final WHO CNS5 classification is performed.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(stringr)
library(openxlsx)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

ceccarelli_file <- paste0(
  "02_Processed_Data/Ceccarelli_Inspection/",
  "Ceccarelli_TCGA_Discovery_Raw_Extract.rds"
)

cbio_file <- paste0(
  "02_Processed_Data/cBioPortal_Inspection/",
  "cBioPortal_Processed_Data.rds"
)

output_dir <- "03_Molecular_Evidence/Diagnostic_Mutations"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(file.exists(ceccarelli_file))
stopifnot(file.exists(cbio_file))

ceccarelli <- readRDS(ceccarelli_file)

cbio <- readRDS(cbio_file)

mutations <- cbio$Target_Gene_Mutations

sequenced <- cbio$Sequenced_Samples

clinical_samples <- cbio$Clinical_Samples

# ============================================================
# 2. VERIFY REQUIRED COLUMNS
# ============================================================

required_ceccarelli <- c(
  "Patient_ID",
  "Study",
  "IDH status",
  "TERT promoter status",
  "Histology",
  "Grade"
)

required_mutations <- c(
  "Patient_ID",
  "TCGA_Project",
  "Hugo_Symbol",
  "Tumor_Sample_Barcode",
  "HGVSp_Short",
  "HGVSp",
  "HGVSc",
  "Variant_Classification"
)

stopifnot(
  all(required_ceccarelli %in% names(ceccarelli))
)

stopifnot(
  all(required_mutations %in% names(mutations))
)

stopifnot(
  all(c("Patient_ID", "Sample_ID") %in%
        names(sequenced))
)

stopifnot(
  all(c("Patient_ID", "SAMPLE_ID", "TCGA_Project") %in%
        names(clinical_samples))
)

stopifnot(
  !anyDuplicated(ceccarelli$Patient_ID)
)

# ============================================================
# 3. DEFINE DIAGNOSTIC GENE GROUPS
# ============================================================

idh_genes <- c(
  "IDH1",
  "IDH2"
)

h3_genes <- unique(c(
  "H3F3A",
  "H3F3B",
  "H3F3C",
  "H3-3A",
  "H3-3B",
  "H3-3C",
  grep(
    "^HIST[1-4]H3|^H3C[0-9]+$",
    mutations$Hugo_Symbol,
    value = TRUE
  )
))

# ============================================================
# 4. SELECT DIAGNOSTIC MUTATIONS
# ============================================================

diagnostic_mutations <- mutations %>%
  filter(
    Hugo_Symbol %in% c(
      idh_genes,
      h3_genes,
      "TERT"
    )
  ) %>%
  mutate(
    Sample_Type_Code = substr(
      Tumor_Sample_Barcode,
      14,
      15
    ),
    Sample_Category = case_when(
      Sample_Type_Code == "01" ~ "Primary",
      Sample_Type_Code == "02" ~ "Recurrent",
      TRUE ~ "Other_or_Unknown"
    ),
    Gene_Group = case_when(
      Hugo_Symbol %in% idh_genes ~ "IDH",
      Hugo_Symbol %in% h3_genes ~ "Histone_H3",
      Hugo_Symbol == "TERT" ~ "TERT",
      TRUE ~ "Other"
    )
  )

# ============================================================
# 5. STANDARDIZE PROTEIN CHANGE NOTATION
# ============================================================

# Retain the original annotations.
# Use the short protein notation for hotspot screening.

diagnostic_mutations <- diagnostic_mutations %>%
  mutate(
    Protein_Change = toupper(
      trimws(as.character(HGVSp_Short))
    ),
    Protein_Change = str_remove(
      Protein_Change,
      "^P\\."
    ),
    Protein_Change = str_replace_all(
      Protein_Change,
      "[()]",
      ""
    )
  )

# ============================================================
# 6. IDENTIFY CANDIDATE DIAGNOSTIC HOTSPOTS
# ============================================================

# Candidate screening only.
# All unusual or ambiguous variants remain reviewable.
#
# H3 protein numbering may include the initiating
# methionine, resulting in K28/G35 annotations.

diagnostic_mutations <- diagnostic_mutations %>%
  mutate(
    Candidate_Diagnostic_Effect = case_when(

      Hugo_Symbol == "IDH1" &
        str_detect(
          Protein_Change,
          "^(R132|ARG132)[A-Z]+$"
        ) ~ "IDH1_R132_candidate",

      Hugo_Symbol == "IDH2" &
        str_detect(
          Protein_Change,
          "^(R172|ARG172)[A-Z]+$"
        ) ~ "IDH2_R172_candidate",

      Hugo_Symbol %in% idh_genes ~
        "Other_IDH_variant_review",

      Hugo_Symbol %in% h3_genes &
        str_detect(
          Protein_Change,
          "^(K27|K28)(M|MET)$"
        ) ~ "H3_K27M_candidate",

      Hugo_Symbol %in% h3_genes &
        str_detect(
          Protein_Change,
          "^(K27|K28)(I|ILE)$"
        ) ~ "H3_K27I_candidate",

      Hugo_Symbol %in% c("H3F3A", "H3-3A") &
        str_detect(
          Protein_Change,
          "^(G34|G35)(R|V|ARG|VAL)$"
        ) ~ "H3_G34_candidate",

      Hugo_Symbol %in% h3_genes ~
        "Other_H3_variant_review",

      Hugo_Symbol == "TERT" ~
        "TERT_variant_requires_promoter_review",

      TRUE ~ "Unresolved_variant"
    )
  )

# ============================================================
# 7. LINK CECCARELLI ANNOTATIONS
# ============================================================

ceccarelli_review <- ceccarelli %>%
  transmute(
    Patient_ID,
    Ceccarelli_Study = Study,
    Ceccarelli_IDH = `IDH status`,
    Ceccarelli_TERT = `TERT promoter status`,
    Ceccarelli_Histology = Histology,
    Ceccarelli_Grade = Grade
  )

diagnostic_mutations <- diagnostic_mutations %>%
  left_join(
    ceccarelli_review,
    by = "Patient_ID"
  )

# ============================================================
# 8. SEPARATE PRIMARY AND NONPRIMARY MUTATIONS
# ============================================================

primary_mutations <- diagnostic_mutations %>%
  filter(Sample_Category == "Primary")

nonprimary_mutations <- diagnostic_mutations %>%
  filter(Sample_Category != "Primary")

# ============================================================
# 9. CREATE UNIQUE VARIANT SUMMARY
# ============================================================

variant_summary <- primary_mutations %>%
  group_by(
    Gene_Group,
    Hugo_Symbol,
    Protein_Change,
    Candidate_Diagnostic_Effect
  ) %>%
  summarise(
    Mutation_Records = n(),
    Unique_Patients = n_distinct(
      Patient_ID,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  arrange(
    Gene_Group,
    Hugo_Symbol,
    desc(Unique_Patients)
  )

# ============================================================
# 10. IDH MUTATION REVIEW
# ============================================================

idh_review <- primary_mutations %>%
  filter(Gene_Group == "IDH") %>%
  select(
    Patient_ID,
    TCGA_Project,
    Tumor_Sample_Barcode,
    Hugo_Symbol,
    HGVSp_Short,
    HGVSp,
    HGVSc,
    Variant_Classification,
    Candidate_Diagnostic_Effect,
    Ceccarelli_IDH,
    Ceccarelli_Histology,
    Ceccarelli_Grade
  ) %>%
  mutate(
    Review_Status = "Pending"
  )

# ============================================================
# 11. HISTONE H3 MUTATION REVIEW
# ============================================================

h3_review <- primary_mutations %>%
  filter(Gene_Group == "Histone_H3") %>%
  select(
    Patient_ID,
    TCGA_Project,
    Tumor_Sample_Barcode,
    Hugo_Symbol,
    HGVSp_Short,
    HGVSp,
    HGVSc,
    Variant_Classification,
    Candidate_Diagnostic_Effect,
    Ceccarelli_IDH,
    Ceccarelli_Histology,
    Ceccarelli_Grade
  ) %>%
  mutate(
    Review_Status = "Pending"
  )

# ============================================================
# 12. TERT MUTATION REVIEW
# ============================================================

tert_review <- primary_mutations %>%
  filter(Gene_Group == "TERT") %>%
  select(
    any_of(c(
      "Patient_ID",
      "TCGA_Project",
      "Tumor_Sample_Barcode",
      "Hugo_Symbol",
      "NCBI_Build",
      "Chromosome",
      "Start_Position",
      "End_Position",
      "Reference_Allele",
      "Tumor_Seq_Allele2",
      "HGVSc",
      "HGVSp",
      "HGVSp_Short",
      "Variant_Classification",
      "Ceccarelli_TERT",
      "Ceccarelli_Histology"
    ))
  ) %>%
  mutate(
    Review_Status = "Pending"
  )

# ============================================================
# 13. IDENTIFY PATIENTS WITH IDH HOTSPOT CANDIDATES
# ============================================================

idh_candidates <- idh_review %>%
  filter(
    Candidate_Diagnostic_Effect %in% c(
      "IDH1_R132_candidate",
      "IDH2_R172_candidate"
    )
  )

idh_candidate_patients <- idh_candidates %>%
  group_by(Patient_ID) %>%
  summarise(
    Candidate_Variants = paste(
      unique(
        paste(Hugo_Symbol, HGVSp_Short)
      ),
      collapse = "; "
    ),
    .groups = "drop"
  )

# ============================================================
# 14. ESTABLISH PRIMARY SEQUENCING PARTICIPATION
# ============================================================

primary_sequenced <- sequenced %>%
  filter(
    substr(Sample_ID, 14, 15) == "01",
    !is.na(Patient_ID)
  )

primary_sequenced_ids <- unique(
  primary_sequenced$Patient_ID
)

# ============================================================
# 15. BUILD IDH EVIDENCE COMPARISON
# ============================================================

idh_comparison <- ceccarelli_review %>%
  mutate(
    Ceccarelli_IDH_Standard = case_when(
      toupper(trimws(Ceccarelli_IDH)) ==
        "MUTANT" ~ "Mutant",
      toupper(trimws(Ceccarelli_IDH)) ==
        "WT" ~ "Wildtype",
      TRUE ~ "Unknown"
    ),
    Primary_Sequencing_Available =
      Patient_ID %in% primary_sequenced_ids,
    Any_IDH_Variant_Reported =
      Patient_ID %in% idh_review$Patient_ID
  ) %>%
  left_join(
    idh_candidate_patients,
    by = "Patient_ID"
  ) %>%
  mutate(
    IDH_Hotspot_Candidate =
      !is.na(Candidate_Variants),

    cBioPortal_IDH_Evidence = case_when(
      IDH_Hotspot_Candidate ~
        "Hotspot_candidate_detected",

      Any_IDH_Variant_Reported ~
        "Other_IDH_variant_reported",

      Primary_Sequencing_Available ~
        "Sequenced_no_IDH_variant_reported",

      TRUE ~ "Sequencing_evidence_unavailable"
    ),

    Comparison_Status = case_when(

      Ceccarelli_IDH_Standard == "Mutant" &
        IDH_Hotspot_Candidate ~
        "Concordant_mutant_candidate",

      Ceccarelli_IDH_Standard == "Wildtype" &
        IDH_Hotspot_Candidate ~
        "Potential_discordance_review",

      Ceccarelli_IDH_Standard == "Unknown" &
        IDH_Hotspot_Candidate ~
        "Potential_mutant_resolution",

      Ceccarelli_IDH_Standard == "Unknown" &
        Any_IDH_Variant_Reported ~
        "Unknown_IDH_other_variant_review",

      Ceccarelli_IDH_Standard == "Unknown" &
        Primary_Sequencing_Available ~
        "Unknown_IDH_sequenced_no_variant",

      Ceccarelli_IDH_Standard == "Unknown" ~
        "Unknown_IDH_no_sequencing_evidence",

      TRUE ~ "Curated_IDH_status_retained_for_review"
    )
  )

# ============================================================
# 16. IDENTIFY PREVIOUSLY UNKNOWN IDH PATIENTS
# ============================================================

unknown_idh_review <- idh_comparison %>%
  filter(
    Ceccarelli_IDH_Standard == "Unknown"
  )

potential_discordance <- idh_comparison %>%
  filter(
    Comparison_Status ==
      "Potential_discordance_review"
  )

idh_comparison_summary <- idh_comparison %>%
  count(
    Ceccarelli_IDH_Standard,
    cBioPortal_IDH_Evidence,
    name = "Patients"
  )

unknown_idh_summary <- unknown_idh_review %>%
  count(
    Comparison_Status,
    name = "Patients"
  )

# ============================================================
# 17. CREATE PATIENT-LEVEL H3 EVIDENCE
# ============================================================

h3_candidate_patients <- h3_review %>%
  filter(
    Candidate_Diagnostic_Effect %in% c(
      "H3_K27M_candidate",
      "H3_K27I_candidate",
      "H3_G34_candidate"
    )
  ) %>%
  group_by(Patient_ID) %>%
  summarise(
    H3_Candidate_Variants = paste(
      unique(
        paste(Hugo_Symbol, HGVSp_Short)
      ),
      collapse = "; "
    ),
    .groups = "drop"
  )

h3_evidence <- ceccarelli_review %>%
  mutate(
    Primary_Sequencing_Available =
      Patient_ID %in% primary_sequenced_ids,

    Any_H3_Variant_Reported =
      Patient_ID %in% h3_review$Patient_ID
  ) %>%
  left_join(
    h3_candidate_patients,
    by = "Patient_ID"
  ) %>%
  mutate(
    H3_Evidence = case_when(

      !is.na(H3_Candidate_Variants) ~
        "Diagnostic_hotspot_candidate",

      Any_H3_Variant_Reported ~
        "Other_H3_variant_reported",

      Primary_Sequencing_Available ~
        "Sequenced_no_H3_variant_reported",

      TRUE ~ "H3_sequencing_evidence_unavailable"
    )
  )

h3_evidence_summary <- h3_evidence %>%
  count(
    H3_Evidence,
    name = "Patients"
  )

# ============================================================
# 18. QUALITY CONTROL
# ============================================================

stopifnot(
  nrow(idh_comparison) == nrow(ceccarelli)
)

stopifnot(
  nrow(h3_evidence) == nrow(ceccarelli)
)

stopifnot(
  !anyDuplicated(idh_comparison$Patient_ID)
)

stopifnot(
  !anyDuplicated(h3_evidence$Patient_ID)
)

qc_summary <- data.frame(
  Metric = c(
    "Master_patient_population",
    "Diagnostic_mutation_records",
    "Primary_diagnostic_mutation_records",
    "Nonprimary_diagnostic_mutation_records",
    "Primary_sequenced_unique_patients",
    "IDH_primary_mutation_records",
    "IDH_hotspot_candidate_patients",
    "Unknown_Ceccarelli_IDH_patients",
    "Unknown_IDH_with_hotspot_candidate",
    "Potential_IDH_discordant_patients",
    "H3_primary_mutation_records",
    "H3_hotspot_candidate_patients",
    "TERT_primary_mutation_records"
  ),
  Count = c(
    nrow(ceccarelli),
    nrow(diagnostic_mutations),
    nrow(primary_mutations),
    nrow(nonprimary_mutations),
    length(primary_sequenced_ids),
    nrow(idh_review),
    nrow(idh_candidate_patients),
    nrow(unknown_idh_review),
    sum(unknown_idh_review$IDH_Hotspot_Candidate),
    nrow(potential_discordance),
    nrow(h3_review),
    nrow(h3_candidate_patients),
    nrow(tert_review)
  )
)

# ============================================================
# 19. EXPORT RESULTS
# ============================================================

review_tables <- list(
  QC_Summary = qc_summary,
  Variant_Summary = variant_summary,
  IDH_Review = idh_review,
  H3_Review = h3_review,
  TERT_Review = tert_review,
  IDH_Comparison = idh_comparison,
  IDH_Comparison_Summary = idh_comparison_summary,
  Unknown_IDH_Review = unknown_idh_review,
  Unknown_IDH_Summary = unknown_idh_summary,
  IDH_Discordance = potential_discordance,
  H3_Evidence = h3_evidence,
  H3_Evidence_Summary = h3_evidence_summary,
  Nonprimary_Mutations = nonprimary_mutations
)

for (table_name in names(review_tables)) {

  write.csv(
    review_tables[[table_name]],
    file.path(
      output_dir,
      paste0(table_name, ".csv")
    ),
    row.names = FALSE,
    na = ""
  )
}

saveRDS(
  review_tables,
  file.path(
    output_dir,
    "Diagnostic_Mutation_Review.rds"
  )
)

# ============================================================
# 20. GENERATE EXCEL REVIEW WORKBOOK
# ============================================================

output_workbook <- file.path(
  output_dir,
  "03A_Diagnostic_Mutation_Review.xlsx"
)

wb <- createWorkbook()

header_style <- createStyle(
  fontColour = "#FFFFFF",
  fgFill = "#203864",
  textDecoration = "bold",
  wrapText = TRUE,
  valign = "center"
)

for (table_name in names(review_tables)) {

  addWorksheet(wb, table_name)

  tab <- review_tables[[table_name]]

  writeData(
    wb,
    table_name,
    tab,
    headerStyle = header_style,
    withFilter = nrow(tab) > 0
  )

  freezePane(
    wb,
    table_name,
    firstRow = TRUE
  )

  setColWidths(
    wb,
    table_name,
    cols = seq_len(ncol(tab)),
    widths = 25
  )

  setRowHeights(
    wb,
    table_name,
    rows = 1,
    heights = 35
  )
}

saveWorkbook(
  wb,
  output_workbook,
  overwrite = TRUE
)

# ============================================================
# 21. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")
cat("     DIAGNOSTIC MUTATION REVIEW REPORT\n")
cat("============================================\n")

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nUNKNOWN IDH PATIENTS\n\n")

print(
  as.data.frame(unknown_idh_summary),
  row.names = FALSE
)

cat("\nHISTONE H3 EVIDENCE\n\n")

print(
  as.data.frame(h3_evidence_summary),
  row.names = FALSE
)

cat("\nHISTONE H3 HOTSPOT CANDIDATES\n\n")

print(
  as.data.frame(h3_candidate_patients),
  row.names = FALSE
)

cat("\nOUTPUT WORKBOOK:\n")
cat(output_workbook, "\n")

cat("\nIMPORTANT:\n")

cat(
  "Hotspot candidates require diagnostic review.\n"
)

cat(
  "Absence of a mutation record has not been",
  "interpreted as confirmed wildtype status.\n"
)

cat(
  "No final WHO CNS5 classification performed.\n"
)

cat("\nMUTATION REVIEW COMPLETED SUCCESSFULLY\n")

cat("============================================\n")
