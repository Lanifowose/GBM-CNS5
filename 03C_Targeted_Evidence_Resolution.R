
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 03C_Targeted_Evidence_Resolution.R
#
# PURPOSE:
# Integrate additional published IDH annotations and
# identify remaining diagnostic evidence gaps.
#
# IMPORTANT:
# - No inference of IDH status from G-CIMP
# - No inference from transcriptional subtypes
# - No inference from historical GBM diagnosis
# - No inference from TERT, EGFR or chromosome 7/10
# - No final WHO CNS5 classification
# - Original Step 3B results are preserved
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(stringr)
library(openxlsx)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT FILES
# ============================================================

master_file <- paste0(
  "03_Molecular_Evidence/Master_Evidence/",
  "GBM_CNS5_Master_Molecular_Evidence.rds"
)

mutation_file <- paste0(
  "03_Molecular_Evidence/Diagnostic_Mutations/",
  "Diagnostic_Mutation_Review.rds"
)

additional_idh_file <- paste0(
  "01_Raw_Data/Additional_IDH/",
  "IDHstatus-TCGA-case_study.csv"
)

output_dir <- paste0(
  "03_Molecular_Evidence/",
  "Targeted_Evidence_Resolution"
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

input_files <- c(
  master_file,
  mutation_file,
  additional_idh_file
)

if (!all(file.exists(input_files))) {

  stop(
    "Missing input files: ",
    paste(
      input_files[!file.exists(input_files)],
      collapse = "; "
    )
  )
}

master_original <- readRDS(master_file)

mutation_review <- readRDS(mutation_file)

additional_idh <- read.csv(
  additional_idh_file,
  check.names = FALSE,
  colClasses = "character",
  na.strings = c("", "NA", "N/A")
)

# ============================================================
# 2. HELPER FUNCTIONS
# ============================================================

clean_text <- function(x) {

  x <- trimws(as.character(x))

  missing_values <- c(
    "", "NA", "N/A", "NULL",
    "UNKNOWN", "NOT AVAILABLE",
    "NOT REPORTED", "--", "-"
  )

  x[
    !is.na(x) &
      toupper(x) %in% missing_values
  ] <- NA_character_

  x
}

extract_patient_id <- function(x) {

  str_extract(
    toupper(trimws(as.character(x))),
    "TCGA-[A-Z0-9]{2}-[A-Z0-9]{4}"
  )
}

collapse_unique <- function(x) {

  x <- unique(clean_text(x))

  x <- x[!is.na(x)]

  if (length(x) == 0) {
    return(NA_character_)
  }

  paste(sort(x), collapse = "; ")
}

# ============================================================
# 3. VERIFY MASTER DATA
# ============================================================

required_master_columns <- c(
  "Patient_ID",
  "TCGA_Project",
  "Curated_IDH_Status",
  "IDH_Evidence_Status",
  "IDH_Hotspot_Candidate",
  "Any_IDH_Variant_Reported",
  "H3_Diagnostic_Status",
  "H3_Callability_Confirmed",
  "Primary_Sequencing_Available",
  "Histological_GBM",
  "Any_Historical_or_Molecular_Feature",
  "Any_Molecular_GBM_Feature",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status"
)

missing_columns <- setdiff(
  required_master_columns,
  names(master_original)
)

if (length(missing_columns) > 0) {

  stop(
    "Missing master columns: ",
    paste(missing_columns, collapse = "; ")
  )
}

stopifnot(
  !anyNA(master_original$Patient_ID),
  !anyDuplicated(master_original$Patient_ID)
)

# ============================================================
# 4. INSPECT ADDITIONAL IDH DATA
# ============================================================

required_idh_columns <- c(
  "Case ID",
  "Project",
  "IDH status",
  "IDH Mutation"
)

stopifnot(
  all(
    required_idh_columns %in%
      names(additional_idh)
  )
)

additional_idh_clean <- additional_idh %>%
  transmute(

    Patient_ID = extract_patient_id(
      `Case ID`
    ),

    Additional_IDH_Project = clean_text(
      Project
    ),

    Additional_IDH_Raw = clean_text(
      `IDH status`
    ),

    Additional_IDH_Mutation = clean_text(
      `IDH Mutation`
    ),

    Additional_IDH_Status = case_when(

      toupper(Additional_IDH_Raw) == "WT" ~
        "Wildtype",

      toupper(Additional_IDH_Raw) %in% c(
        "IDH1-MUT",
        "IDH2-MUT",
        "MUTANT"
      ) ~ "Mutant",

      TRUE ~ "Unknown"
    ),

    Additional_IDH_Source =
      "de Mendonca et al. 2025",

    Additional_IDH_Source_File =
      basename(additional_idh_file),

    Additional_IDH_Verification =
      "Published_secondary_annotation"
  )

stopifnot(
  !anyNA(additional_idh_clean$Patient_ID),
  !anyDuplicated(additional_idh_clean$Patient_ID)
)

unmatched_additional_idh <- additional_idh_clean %>%
  filter(
    !Patient_ID %in%
      master_original$Patient_ID
  )

# ============================================================
# 5. INTEGRATE ADDITIONAL IDH ANNOTATIONS
# ============================================================

master <- master_original %>%
  left_join(
    additional_idh_clean,
    by = "Patient_ID"
  ) %>%
  mutate(

    Additional_IDH_Available =
      !is.na(Additional_IDH_Status) &
      Additional_IDH_Status != "Unknown",

    Additional_IDH_Status = coalesce(
      Additional_IDH_Status,
      "Unknown"
    ),

    Additional_IDH_Verification = coalesce(
      Additional_IDH_Verification,
      "Not_available"
    ),

    Additional_IDH_Project_Mismatch =

      !is.na(Additional_IDH_Project) &

      Additional_IDH_Project !=
      paste0("TCGA-", TCGA_Project),

    Additional_IDH_Conflict =

      Additional_IDH_Available &

      Curated_IDH_Status %in%
      c("Wildtype", "Mutant") &

      Curated_IDH_Status !=
      Additional_IDH_Status,

    Additional_IDH_Hotspot_Conflict =

      Additional_IDH_Status == "Wildtype" &

      coalesce(
        IDH_Hotspot_Candidate,
        FALSE
      ),

    Additional_IDH_New_Annotation =

      Curated_IDH_Status == "Unknown" &

      Additional_IDH_Available &

      !Additional_IDH_Conflict &

      !Additional_IDH_Project_Mismatch &

      !Additional_IDH_Hotspot_Conflict,

    Additional_IDH_Comparison = case_when(

      Additional_IDH_Conflict |
        Additional_IDH_Hotspot_Conflict ~
        "Discordant_review",

      Additional_IDH_Project_Mismatch ~
        "Project_mismatch_review",

      Additional_IDH_New_Annotation ~
        "New_published_annotation",

      Additional_IDH_Available &
        Curated_IDH_Status ==
        Additional_IDH_Status ~
        "Concordant_annotation",

      TRUE ~ "No_additional_annotation"
    )
  )

# ============================================================
# 6. CREATE UPDATED REPORTED IDH STATUS
# ============================================================

# Reported_IDH_Status includes additional published
# annotations.
#
# Resolved_IDH_Status remains conservative.
# New secondary annotations are not automatically
# considered verified direct molecular evidence.

master <- master %>%
  mutate(

    Reported_IDH_Status = case_when(

      Additional_IDH_Conflict |
        Additional_IDH_Hotspot_Conflict |
        Additional_IDH_Project_Mismatch |
        IDH_Evidence_Status ==
        "Discordant_review" ~
        "Review_required",

      Curated_IDH_Status %in%
        c("Wildtype", "Mutant") ~
        Curated_IDH_Status,

      Additional_IDH_New_Annotation ~
        Additional_IDH_Status,

      TRUE ~ "Unknown"
    ),

    Reported_IDH_Source = case_when(

      Reported_IDH_Status ==
        "Review_required" ~
        "Conflicting_evidence",

      Curated_IDH_Status %in%
        c("Wildtype", "Mutant") &
        Additional_IDH_Comparison ==
        "Concordant_annotation" ~
        "Ceccarelli_and_de_Mendonca",

      Curated_IDH_Status %in%
        c("Wildtype", "Mutant") ~
        "Ceccarelli",

      Additional_IDH_New_Annotation ~
        "de_Mendonca_2025",

      TRUE ~ "Insufficient_evidence"
    ),

    Resolved_IDH_Status = case_when(

      Reported_IDH_Status ==
        "Review_required" ~
        "Review_required",

      Curated_IDH_Status == "Mutant" ~
        "Mutant",

      IDH_Evidence_Status %in% c(
        "Wildtype_other_variant_review",
        "Mutant_hotspot_candidate"
      ) ~ "Review_required",

      Curated_IDH_Status == "Wildtype" ~
        "Wildtype",

      Additional_IDH_New_Annotation ~
        "Pending_source_verification",

      TRUE ~ "Unknown"
    ),

    New_IDH_Verification_Required =
      Additional_IDH_New_Annotation
  )

# ============================================================
# 7. REVIEW NONCANONICAL IDH VARIANTS
# ============================================================

idh_variant_review <- mutation_review$IDH_Review %>%
  filter(
    Candidate_Diagnostic_Effect ==
      "Other_IDH_variant_review"
  ) %>%
  left_join(

    master %>%
      select(
        Patient_ID,
        Curated_IDH_Status,
        Reported_IDH_Status,
        Resolved_IDH_Status,
        Additional_IDH_Status,
        Any_Historical_or_Molecular_Feature
      ),

    by = "Patient_ID"

  ) %>%
  mutate(

    Preliminary_Interpretation = case_when(

      Variant_Classification == "Silent" ~
        "Synonymous_variant_not_canonical_hotspot",

      TRUE ~
        "Noncanonical_variant_requires_review"
    ),

    Final_Variant_Assessment =
      "Pending",

    Evidence_Reference = NA_character_,

    Reviewer_Notes = NA_character_,

    Review_Priority = case_when(

      Reported_IDH_Status != "Mutant" &

        Any_Historical_or_Molecular_Feature ~
        "High",

      TRUE ~ "Low"
    )
  )

idh_variant_patient <- idh_variant_review %>%
  group_by(Patient_ID) %>%
  summarise(

    Noncanonical_IDH_Variant_Count = n(),

    Noncanonical_IDH_Variants =
      collapse_unique(
        paste(
          Hugo_Symbol,
          HGVSp_Short
        )
      ),

    .groups = "drop"
  )

master <- master %>%
  left_join(
    idh_variant_patient,
    by = "Patient_ID"
  ) %>%
  mutate(

    Noncanonical_IDH_Variant_Count =
      coalesce(
        Noncanonical_IDH_Variant_Count,
        0L
      ),

    Noncanonical_IDH_Review_Flag =
      Noncanonical_IDH_Variant_Count > 0
  )

# ============================================================
# 8. REVIEW HISTONE H3 VARIANTS
# ============================================================

h3_review <- mutation_review$H3_Review %>%
  left_join(

    master %>%
      select(
        Patient_ID,
        Reported_IDH_Status,
        Resolved_IDH_Status,
        Any_Historical_or_Molecular_Feature
      ),

    by = "Patient_ID"

  ) %>%
  mutate(

    H3_Hotspot_Flag =
      Candidate_Diagnostic_Effect %in% c(
        "H3_K27M_candidate",
        "H3_K27I_candidate",
        "H3_G34_candidate"
      ),

    Preliminary_H3_Interpretation =
      case_when(

        H3_Hotspot_Flag ~
          "Glioma_defining_hotspot_candidate",

        Variant_Classification == "Silent" ~
          "Synonymous_non_hotspot_variant",

        Variant_Classification == "5'Flank" ~
          "Noncoding_flanking_variant",

        !is.na(HGVSp_Short) ~
          "Other_protein_altering_variant",

        TRUE ~
          "Insufficient_variant_annotation"
      ),

    Final_H3_Variant_Assessment =
      "Pending",

    Evidence_Reference = NA_character_,

    Reviewer_Notes = NA_character_,

    Review_Priority = case_when(

      H3_Hotspot_Flag ~ "High",

      Reported_IDH_Status != "Mutant" &

        Any_Historical_or_Molecular_Feature ~
        "High",

      TRUE ~ "Low"
    )
  )

h3_hotspot_review <- h3_review %>%
  filter(H3_Hotspot_Flag)

h3_nonhotspot_review <- h3_review %>%
  filter(!H3_Hotspot_Flag)

h3_priority_review <- h3_review %>%
  filter(Review_Priority == "High")

# No variant is declared benign or nonpathogenic
# merely because it is outside a canonical hotspot.

# ============================================================
# 9. RETAIN H3 EVIDENCE CONFIDENCE
# ============================================================

master <- master %>%
  mutate(

    H3_Evidence_Confidence = case_when(

      H3_Diagnostic_Status ==
        "Diagnostic_hotspot_detected" ~
        "Hotspot_positive_requires_confirmation",

      H3_Diagnostic_Status ==
        "Other_variant_review" ~
        "Variant_specific_review_required",

      H3_Diagnostic_Status ==
        "Sequenced_no_hotspot_reported" &

        coalesce(
          H3_Callability_Confirmed,
          FALSE
        ) ~
        "No_hotspot_with_confirmed_callability",

      H3_Diagnostic_Status ==
        "Sequenced_no_hotspot_reported" ~
        "Sequencing_supported_no_reported_hotspot",

      TRUE ~
        "Insufficient_H3_evidence"
    )
  )

# ============================================================
# 10. CHROMOSOME 7/10 EVIDENCE
# ============================================================

# Preserve the original curated annotation.
# Do not claim that the whole-chromosome
# methodology has already been verified.

master <- master %>%
  mutate(

    Chr7_10_Method_Verified = FALSE,

    Chr7_10_Evidence_Source =
      "Ceccarelli et al. 2016",

    Chr7_10_Evidence_Confidence =
      case_when(

        Chr7_10_Curated_Status ==
          "Positive" ~
          "Curated_positive_method_pending",

        Chr7_10_Curated_Status ==
          "Negative" ~
          "Curated_negative_method_pending",

        TRUE ~ "Unknown"
      )
  )

# ============================================================
# 11. PRELIMINARY GBM CANDIDATE SCREEN
# ============================================================

# These are candidate screens, not final diagnoses.

master <- master %>%
  mutate(

    Candidate_GBM_Using_Curated_IDH =

      Curated_IDH_Status == "Wildtype" &

      Any_Historical_or_Molecular_Feature,

    Candidate_GBM_Using_Reported_IDH =

      Reported_IDH_Status == "Wildtype" &

      Any_Historical_or_Molecular_Feature,

    Candidate_GBM_Using_Resolved_IDH =

      Resolved_IDH_Status == "Wildtype" &

      Any_Historical_or_Molecular_Feature,

    Candidate_New_Published_IDH =

      Additional_IDH_New_Annotation &

      Additional_IDH_Status == "Wildtype" &

      Any_Historical_or_Molecular_Feature,

    Unresolved_IDH_With_GBM_Feature =

      Reported_IDH_Status %in% c(
        "Unknown",
        "Review_required"
      ) &

      Any_Historical_or_Molecular_Feature
  )

# ============================================================
# 12. ALTERNATIVE DIAGNOSTIC EVIDENCE
# ============================================================

# Existing methylation-based alternative diagnosis
# flags are retained for review only.
#
# They are NOT used to assign IDH status.

master <- master %>%
  mutate(

    Targeted_Alternative_Diagnosis_Flag =

      Reported_IDH_Status != "Mutant" &

      (

        coalesce(
          Codeletion_Review_Flag,
          FALSE
        ) |

          coalesce(
            PA_Like_Methylation_Flag,
            FALSE
          ) |

          coalesce(
            IDH_Methylation_Review_Flag,
            FALSE
          )

      ),

    Targeted_IDH_Variant_Flag =

      Noncanonical_IDH_Review_Flag &

      Reported_IDH_Status != "Mutant" &

      Any_Historical_or_Molecular_Feature
  )

# ============================================================
# 13. CREATE TARGETED REVIEW FLAGS
# ============================================================

master <- master %>%
  mutate(

    Priority_IDH_Source_Verification =

      New_IDH_Verification_Required &

      Any_Historical_or_Molecular_Feature,

    Priority_Unknown_IDH =

      Unresolved_IDH_With_GBM_Feature,

    Priority_H3_Hotspot =

      H3_Diagnostic_Status ==
      "Diagnostic_hotspot_detected",

    Priority_H3_Other_Variant =

      Reported_IDH_Status != "Mutant" &

      Any_Historical_or_Molecular_Feature &

      H3_Diagnostic_Status ==
      "Other_variant_review",

    Priority_H3_Missing =

      Reported_IDH_Status != "Mutant" &

      Any_Historical_or_Molecular_Feature &

      H3_Diagnostic_Status == "Unknown",

    Priority_Chr7_10_Method =

      Reported_IDH_Status != "Mutant" &

      Chr7_10_Curated_Status == "Positive" &

      Histological_GBM != "Yes" &

      TERT_Promoter_Status != "Mutant" &

      EGFR_Amplification_Status != "Amplified",

    Priority_Missing_Histology =

      Reported_IDH_Status != "Mutant" &

      Histological_GBM == "Unknown" &

      Any_Molecular_GBM_Feature
  )

# ============================================================
# 14. PATIENT-LEVEL QUALITY CONTROL
# ============================================================

stopifnot(

  nrow(master) == nrow(master_original),

  !anyDuplicated(master$Patient_ID),

  !anyNA(master$Patient_ID),

  identical(
    master$Patient_ID,
    master_original$Patient_ID
  )
)

# Verify that every original column remains unchanged.

original_columns_preserved <- all(

  vapply(

    names(master_original),

    function(column) {

      identical(
        master[[column]],
        master_original[[column]]
      )
    },

    logical(1)
  )
)

stopifnot(original_columns_preserved)

# ============================================================
# 15. IDH STATUS COMPARISON
# ============================================================

idh_status_comparison <- bind_rows(

  master %>%
    count(
      Status = Curated_IDH_Status,
      name = "Patients"
    ) %>%
    mutate(
      Evidence_Stage = "Step_3B_Curated"
    ),

  master %>%
    count(
      Status = Reported_IDH_Status,
      name = "Patients"
    ) %>%
    mutate(
      Evidence_Stage = "Step_3C_Reported"
    ),

  master %>%
    count(
      Status = Resolved_IDH_Status,
      name = "Patients"
    ) %>%
    mutate(
      Evidence_Stage = "Step_3C_Conservative"
    )

) %>%
  select(
    Evidence_Stage,
    Status,
    Patients
  )

additional_idh_comparison <- master %>%
  filter(Additional_IDH_Available) %>%
  count(
    Curated_IDH_Status,
    Additional_IDH_Status,
    Additional_IDH_Comparison,
    name = "Patients"
  )

# ============================================================
# 16. CANDIDATE POPULATION SUMMARY
# ============================================================

candidate_summary <- master %>%
  group_by(TCGA_Project) %>%
  summarise(

    Total_Patients = n(),

    Step3B_Candidates = sum(
      Candidate_GBM_Using_Curated_IDH
    ),

    Step3C_Reported_Candidates = sum(
      Candidate_GBM_Using_Reported_IDH
    ),

    Step3C_Conservative_Candidates = sum(
      Candidate_GBM_Using_Resolved_IDH
    ),

    New_Published_IDH_Candidates = sum(
      Candidate_New_Published_IDH
    ),

    Remaining_Unresolved_IDH_Candidates = sum(
      Unresolved_IDH_With_GBM_Feature
    ),

    .groups = "drop"
  )

# ============================================================
# 17. TARGETED REVIEW SUMMARY
# ============================================================

review_summary <- data.frame(

  Review_Category = c(

    "New_published_IDH_annotations",

    "New_IDH_source_verification_priority",

    "Additional_IDH_conflicts",

    "Unresolved_IDH_with_GBM_features",

    "Noncanonical_IDH_variant_priority",

    "H3_diagnostic_hotspot",

    "H3_other_variant_priority",

    "H3_missing_evidence_priority",

    "Alternative_diagnosis_review",

    "Chr7_10_potentially_decisive",

    "Missing_histology_with_molecular_features"
  ),

  Patients = c(

    sum(master$Additional_IDH_New_Annotation),

    sum(master$Priority_IDH_Source_Verification),

    sum(
      master$Additional_IDH_Conflict |
        master$Additional_IDH_Hotspot_Conflict
    ),

    sum(master$Priority_Unknown_IDH),

    sum(master$Targeted_IDH_Variant_Flag),

    sum(master$Priority_H3_Hotspot),

    sum(master$Priority_H3_Other_Variant),

    sum(master$Priority_H3_Missing),

    sum(master$Targeted_Alternative_Diagnosis_Flag),

    sum(master$Priority_Chr7_10_Method),

    sum(master$Priority_Missing_Histology)
  )
)

# ============================================================
# 18. DEFINE COMPACT PATIENT REVIEW TABLES
# ============================================================

review_columns <- c(

  "Patient_ID",
  "TCGA_Project",
  "Age_at_Diagnosis",
  "Ceccarelli_Histology",
  "Ceccarelli_Grade",
  "Curated_IDH_Status",
  "Additional_IDH_Raw",
  "Additional_IDH_Status",
  "Additional_IDH_Mutation",
  "Additional_IDH_Source",
  "Additional_IDH_Verification",
  "Additional_IDH_Comparison",
  "Reported_IDH_Status",
  "Resolved_IDH_Status",
  "Noncanonical_IDH_Variants",
  "cBioPortal_IDH_Evidence",
  "H3_Diagnostic_Status",
  "H3_Evidence_Confidence",
  "H3_Candidate_Variants",
  "All_H3_Reported_Variants",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Chr7_10_Method_Verified",
  "Codeletion_1p19q_Status",
  "Histological_GBM",
  "Any_Historical_or_Molecular_Feature"
)

compact_review <- function(x) {

  x %>%
    select(any_of(review_columns))
}

new_idh_review <- master %>%
  filter(Additional_IDH_New_Annotation) %>%
  compact_review() %>%
  mutate(

    Underlying_Evidence_Reference =
      NA_character_,

    Verification_Decision =
      "Pending",

    Reviewer_Notes =
      NA_character_
  )

remaining_idh_review <- master %>%
  filter(Priority_Unknown_IDH) %>%
  compact_review()

idh_conflicts <- master %>%
  filter(

    Additional_IDH_Conflict |

      Additional_IDH_Hotspot_Conflict |

      Additional_IDH_Project_Mismatch |

      IDH_Evidence_Status ==
      "Discordant_review"

  ) %>%
  compact_review()

h3_missing_review <- master %>%
  filter(Priority_H3_Missing) %>%
  compact_review()

chr7_10_review <- master %>%
  filter(Priority_Chr7_10_Method) %>%
  compact_review()

alternative_review <- master %>%
  filter(Targeted_Alternative_Diagnosis_Flag) %>%
  compact_review()

histology_review <- master %>%
  filter(Priority_Missing_Histology) %>%
  compact_review()

potential_molecular_gbm <- master %>%
  filter(

    TCGA_Project == "LGG",

    Reported_IDH_Status == "Wildtype",

    Any_Molecular_GBM_Feature

  ) %>%
  compact_review()

# ============================================================
# 19. DOCUMENT EVIDENCE POLICY
# ============================================================

evidence_policy <- data.frame(

  Evidence = c(

    "Ceccarelli curated IDH status",

    "cBioPortal IDH hotspot records",

    "de Mendonca IDH annotations",

    "Noncanonical IDH variants",

    "Histone H3 hotspots",

    "Other Histone H3 variants",

    "Absence of reported H3 mutation",

    "Combined chromosome 7/10",

    "G-CIMP",

    "Transcriptional subtype",

    "Historical GBM diagnosis",

    "TERT and EGFR"
  ),

  Policy = c(

    "Retain documented curated status",

    "Review exact diagnostic variants",

    "Integrate as published secondary annotations",

    "Variant-specific assessment required",

    "Review diagnostic hotspot evidence",

    "Do not automatically exclude or declare benign",

    "Does not establish definitive H3 wildtype",

    "Retain curated call; verify methodology",

    "Not used to infer IDH status",

    "Not used to infer IDH status",

    "Not used to infer IDH status",

    "GBM supporting features; not IDH surrogates"
  )
)

# ============================================================
# 20. OVERALL QUALITY CONTROL SUMMARY
# ============================================================

qc_summary <- data.frame(

  Metric = c(

    "Original_master_patients",

    "Updated_master_patients",

    "Unique_patient_IDs",

    "Duplicate_patient_IDs",

    "Original_columns_preserved",

    "Additional_IDH_records",

    "Unmatched_additional_IDH_records",

    "Additional_WT_annotations",

    "Additional_mutant_annotations",

    "New_published_WT_annotations",

    "New_published_mutant_annotations",

    "Additional_annotation_conflicts",

    "Additional_project_mismatches",

    "Step3B_GBM_candidates",

    "Step3C_reported_GBM_candidates",

    "Step3C_conservative_GBM_candidates",

    "H3_hotspot_patients",

    "H3_nonhotspot_variant_patients",

    "Chr7_10_method_verified_patients"
  ),

  Count = c(

    nrow(master_original),

    nrow(master),

    n_distinct(master$Patient_ID),

    sum(duplicated(master$Patient_ID)),

    as.integer(original_columns_preserved),

    nrow(additional_idh_clean),

    nrow(unmatched_additional_idh),

    sum(
      additional_idh_clean$Additional_IDH_Status ==
        "Wildtype"
    ),

    sum(
      additional_idh_clean$Additional_IDH_Status ==
        "Mutant"
    ),

    sum(
      master$Additional_IDH_New_Annotation &
        master$Additional_IDH_Status == "Wildtype"
    ),

    sum(
      master$Additional_IDH_New_Annotation &
        master$Additional_IDH_Status == "Mutant"
    ),

    sum(
      master$Additional_IDH_Conflict |
        master$Additional_IDH_Hotspot_Conflict
    ),

    sum(master$Additional_IDH_Project_Mismatch),

    sum(master$Candidate_GBM_Using_Curated_IDH),

    sum(master$Candidate_GBM_Using_Reported_IDH),

    sum(master$Candidate_GBM_Using_Resolved_IDH),

    n_distinct(h3_hotspot_review$Patient_ID),

    n_distinct(h3_nonhotspot_review$Patient_ID),

    sum(master$Chr7_10_Method_Verified)
  )
)

# ============================================================
# 21. EXPORT UPDATED MASTER DATASET
# ============================================================

write.csv(

  master,

  file.path(
    output_dir,
    "GBM_CNS5_Updated_Molecular_Evidence.csv"
  ),

  row.names = FALSE,

  na = ""
)

saveRDS(

  master,

  file.path(
    output_dir,
    "GBM_CNS5_Updated_Molecular_Evidence.rds"
  )
)

# ============================================================
# 22. PREPARE REPORT TABLES
# ============================================================

report_tables <- list(

  QC_Summary =
    qc_summary,

  IDH_Status_Comparison =
    idh_status_comparison,

  Additional_IDH_Comparison =
    additional_idh_comparison,

  Candidate_Summary =
    candidate_summary,

  Review_Summary =
    review_summary,

  New_IDH_Annotations =
    new_idh_review,

  Remaining_IDH_Review =
    remaining_idh_review,

  IDH_Conflicts =
    idh_conflicts,

  Noncanonical_IDH =
    idh_variant_review,

  H3_Hotspot_Review =
    h3_hotspot_review,

  H3_Nonhotspot_Review =
    h3_nonhotspot_review,

  H3_Priority_Review =
    h3_priority_review,

  H3_Missing_Evidence =
    h3_missing_review,

  Chr7_10_Review =
    chr7_10_review,

  Alternative_Diagnosis =
    alternative_review,

  Histology_Review =
    histology_review,

  Potential_Molecular_GBM =
    potential_molecular_gbm,

  Unmatched_IDH_Records =
    unmatched_additional_idh,

  Evidence_Policy =
    evidence_policy,

  Master_Evidence =
    master
)

# ============================================================
# 23. EXPORT CSV REVIEW TABLES
# ============================================================

for (table_name in names(report_tables)) {

  write.csv(

    report_tables[[table_name]],

    file.path(
      output_dir,
      paste0(table_name, ".csv")
    ),

    row.names = FALSE,

    na = ""
  )
}

saveRDS(

  report_tables,

  file.path(
    output_dir,
    "Targeted_Evidence_Review_Tables.rds"
  )
)

# ============================================================
# 24. GENERATE EXCEL REVIEW WORKBOOK
# ============================================================

output_workbook <- file.path(

  output_dir,

  "03C_Targeted_Evidence_Resolution.xlsx"
)

wb <- createWorkbook()

header_style <- createStyle(

  fontColour = "#FFFFFF",

  fgFill = "#203864",

  textDecoration = "bold",

  wrapText = TRUE,

  valign = "center"
)

for (table_name in names(report_tables)) {

  addWorksheet(
    wb,
    table_name
  )

  tab <- report_tables[[table_name]]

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
# 25. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")

cat("    TARGETED EVIDENCE RESOLUTION REPORT\n")

cat("============================================\n")

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nIDH STATUS COMPARISON\n\n")

print(
  as.data.frame(idh_status_comparison),
  row.names = FALSE
)

cat("\nADDITIONAL IDH ANNOTATIONS\n\n")

print(
  as.data.frame(additional_idh_comparison),
  row.names = FALSE
)

cat("\nPRELIMINARY GBM CANDIDATE SUMMARY\n\n")

print(
  as.data.frame(candidate_summary),
  row.names = FALSE
)

cat("\nTARGETED REVIEW SUMMARY\n\n")

print(
  review_summary,
  row.names = FALSE
)

cat("\nNEW PUBLISHED IDH ANNOTATIONS\n\n")

print(

  as.data.frame(

    master %>%
      filter(Additional_IDH_New_Annotation) %>%
      select(
        Patient_ID,
        Curated_IDH_Status,
        Additional_IDH_Status,
        Reported_IDH_Status,
        Resolved_IDH_Status,
        H3_Diagnostic_Status
      )
  ),

  row.names = FALSE
)

cat("\nOUTPUT WORKBOOK:\n")

cat(output_workbook, "\n")

cat("\nIMPORTANT:\n")

cat(
  "G-CIMP was not used to infer IDH status.\n"
)

cat(
  "Transcriptional subtype was not used",
  "to infer IDH status.\n"
)

cat(
  "Brennan supplementary files",
  "were not integrated.\n"
)

cat(
  "Original Step 3B data remain unchanged.\n"
)

cat(
  "New secondary IDH annotations",
  "require source verification.\n"
)

cat(
  "Chromosome 7/10 methodology",
  "verification remains pending.\n"
)

cat(
  "No final WHO CNS5 classification performed.\n"
)

cat(
  "\nTARGETED EVIDENCE RESOLUTION",
  "COMPLETED SUCCESSFULLY\n"
)

cat("============================================\n")
