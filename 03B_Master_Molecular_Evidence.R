
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 03B_Master_Molecular_Evidence.R
#
# PURPOSE:
# Integrate Ceccarelli and cBioPortal diagnostic evidence
# into a single patient-level molecular evidence matrix.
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

mutation_file <- paste0(
  "03_Molecular_Evidence/Diagnostic_Mutations/",
  "Diagnostic_Mutation_Review.rds"
)

output_dir <- "03_Molecular_Evidence/Master_Evidence"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(file.exists(ceccarelli_file))
stopifnot(file.exists(cbio_file))
stopifnot(file.exists(mutation_file))

ceccarelli <- readRDS(ceccarelli_file)
cbio <- readRDS(cbio_file)
mutation_review <- readRDS(mutation_file)

# ============================================================
# 2. HELPER FUNCTIONS
# ============================================================

clean_text <- function(x) {

  x <- trimws(as.character(x))

  missing_tokens <- c(
    "", "NA", "N/A", "NAN", "NULL",
    "UNKNOWN", "NOT AVAILABLE",
    "NOT REPORTED", "NOT EVALUATED",
    "NOT TESTED", "--", "-"
  )

  x[
    !is.na(x) &
      toupper(x) %in% missing_tokens
  ] <- NA_character_

  x
}

clean_numeric <- function(x) {

  suppressWarnings(
    as.numeric(clean_text(x))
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

single_numeric <- function(x) {

  x <- unique(clean_numeric(x))

  x <- x[!is.na(x)]

  if (length(x) != 1) {
    return(NA_real_)
  }

  x[1]
}

single_text <- function(x) {

  x <- unique(clean_text(x))

  x <- x[!is.na(x)]

  if (length(x) != 1) {
    return(NA_character_)
  }

  x[1]
}

# ============================================================
# 3. VERIFY CECCARELLI INPUT
# ============================================================

required_columns <- c(
  "Patient_ID",
  "Study",
  "Histology",
  "Grade",
  "Age (years at diagnosis)",
  "Gender",
  "IDH status",
  "TERT promoter status",
  "1p/19q codeletion",
  "Chr 7 gain/Chr 10 loss",
  "MGMT promoter status",
  "ATRX status",
  "DAXX status",
  "BRAF V600E status",
  "BRAF-KIAA1549 fusion",
  "Supervised DNA Methylation Cluster",
  "Transcriptome Subtype",
  "Survival (months)",
  "Vital status (1=dead)"
)

missing_columns <- setdiff(
  required_columns,
  names(ceccarelli)
)

if (length(missing_columns) > 0) {

  stop(
    "Missing Ceccarelli columns: ",
    paste(missing_columns, collapse = "; ")
  )
}

stopifnot(
  !anyNA(ceccarelli$Patient_ID),
  !anyDuplicated(ceccarelli$Patient_ID)
)

# ============================================================
# 4. STANDARDIZE CECCARELLI ANNOTATIONS
# ============================================================

master <- ceccarelli %>%
  transmute(

    Patient_ID,

    TCGA_Project = case_when(
      Study == "Glioblastoma multiforme" ~ "GBM",
      Study == "Brain Lower Grade Glioma" ~ "LGG",
      TRUE ~ "Unknown"
    ),

    Original_Study = Study,

    Ceccarelli_Histology = clean_text(Histology),

    Ceccarelli_Grade = clean_text(Grade),

    Ceccarelli_Age = clean_numeric(
      `Age (years at diagnosis)`
    ),

    Ceccarelli_Sex = clean_text(Gender),

    Ceccarelli_IDH_Raw = clean_text(
      `IDH status`
    ),

    Ceccarelli_TERT_Raw = clean_text(
      `TERT promoter status`
    ),

    Ceccarelli_1p19q_Raw = clean_text(
      `1p/19q codeletion`
    ),

    Ceccarelli_Chr7_10_Raw = clean_text(
      `Chr 7 gain/Chr 10 loss`
    ),

    MGMT_Status_Raw = clean_text(
      `MGMT promoter status`
    ),

    ATRX_Status_Raw = clean_text(
      `ATRX status`
    ),

    DAXX_Status_Raw = clean_text(
      `DAXX status`
    ),

    BRAF_V600E_Raw = clean_text(
      `BRAF V600E status`
    ),

    BRAF_Fusion_Raw = clean_text(
      `BRAF-KIAA1549 fusion`
    ),

    Methylation_Cluster = clean_text(
      `Supervised DNA Methylation Cluster`
    ),

    Transcriptome_Subtype = clean_text(
      `Transcriptome Subtype`
    ),

    Ceccarelli_OS_Months = clean_numeric(
      `Survival (months)`
    ),

    Ceccarelli_OS_Event = clean_numeric(
      `Vital status (1=dead)`
    )
  ) %>%
  mutate(

    Curated_IDH_Status = case_when(
      toupper(Ceccarelli_IDH_Raw) == "MUTANT" ~
        "Mutant",

      toupper(Ceccarelli_IDH_Raw) == "WT" ~
        "Wildtype",

      TRUE ~ "Unknown"
    ),

    TERT_Promoter_Status = case_when(
      toupper(Ceccarelli_TERT_Raw) == "MUTANT" ~
        "Mutant",

      toupper(Ceccarelli_TERT_Raw) == "WT" ~
        "Wildtype",

      TRUE ~ "Unknown"
    ),

    Codeletion_1p19q_Status = case_when(
      Ceccarelli_1p19q_Raw == "codel" ~
        "Codeleted",

      Ceccarelli_1p19q_Raw == "non-codel" ~
        "Non_codeleted",

      TRUE ~ "Unknown"
    ),

    Chr7_10_Curated_Status = case_when(
      Ceccarelli_Chr7_10_Raw ==
        "Gain chr 7 & loss chr 10" ~ "Positive",

      Ceccarelli_Chr7_10_Raw ==
        "No combined CNA" ~ "Negative",

      TRUE ~ "Unknown"
    ),

    Histological_GBM = case_when(
      tolower(Ceccarelli_Histology) ==
        "glioblastoma" ~ "Yes",

      !is.na(Ceccarelli_Histology) ~ "No",

      TRUE ~ "Unknown"
    ),

    Original_Histological_Grade = case_when(
      Ceccarelli_Grade == "G2" ~ 2L,
      Ceccarelli_Grade == "G3" ~ 3L,
      Ceccarelli_Grade == "G4" ~ 4L,
      TRUE ~ NA_integer_
    )
  )

# ============================================================
# 5. INTEGRATE IDH MUTATION EVIDENCE
# ============================================================

idh_evidence <- mutation_review$IDH_Comparison %>%
  select(
    Patient_ID,
    Primary_Sequencing_Available,
    Any_IDH_Variant_Reported,
    Candidate_Variants,
    IDH_Hotspot_Candidate,
    cBioPortal_IDH_Evidence,
    Comparison_Status
  )

stopifnot(
  !anyDuplicated(idh_evidence$Patient_ID)
)

master <- master %>%
  left_join(
    idh_evidence,
    by = "Patient_ID"
  ) %>%
  mutate(

    IDH_Evidence_Status = case_when(

      Curated_IDH_Status == "Wildtype" &
        IDH_Hotspot_Candidate ~
        "Discordant_review",

      Curated_IDH_Status == "Mutant" ~
        "Mutant",

      IDH_Hotspot_Candidate ~
        "Mutant_hotspot_candidate",

      Curated_IDH_Status == "Wildtype" &
        Any_IDH_Variant_Reported ~
        "Wildtype_other_variant_review",

      Curated_IDH_Status == "Wildtype" ~
        "Wildtype",

      TRUE ~ "Unknown"
    ),

    IDH_Evidence_Source = case_when(

      Curated_IDH_Status == "Mutant" &
        IDH_Hotspot_Candidate ~
        "Ceccarelli_and_cBioPortal",

      Curated_IDH_Status %in%
        c("Mutant", "Wildtype") ~
        "Ceccarelli",

      IDH_Hotspot_Candidate ~
        "cBioPortal_hotspot_candidate",

      TRUE ~ "Insufficient_evidence"
    )
  )

# ============================================================
# 6. INTEGRATE HISTONE H3 EVIDENCE
# ============================================================

h3_evidence <- mutation_review$H3_Evidence %>%
  select(
    Patient_ID,
    Any_H3_Variant_Reported,
    H3_Candidate_Variants,
    H3_Evidence
  )

stopifnot(
  !anyDuplicated(h3_evidence$Patient_ID)
)

h3_other_variants <- mutation_review$H3_Review %>%
  group_by(Patient_ID) %>%
  summarise(

    All_H3_Reported_Variants = collapse_unique(
      paste(
        Hugo_Symbol,
        ifelse(
          is.na(HGVSp_Short),
          Variant_Classification,
          HGVSp_Short
        )
      )
    ),

    .groups = "drop"
  )

master <- master %>%
  left_join(
    h3_evidence,
    by = "Patient_ID"
  ) %>%
  left_join(
    h3_other_variants,
    by = "Patient_ID"
  ) %>%
  mutate(

    H3_Diagnostic_Status = case_when(

      H3_Evidence ==
        "Diagnostic_hotspot_candidate" ~
        "Diagnostic_hotspot_detected",

      H3_Evidence ==
        "Other_H3_variant_reported" ~
        "Other_variant_review",

      H3_Evidence ==
        "Sequenced_no_H3_variant_reported" ~
        "Sequenced_no_hotspot_reported",

      TRUE ~ "Unknown"
    ),

    # Sequencing participation does not establish
    # definitive locus-specific wildtype status.

    H3_Callability_Confirmed = FALSE
  )

# ============================================================
# 7. INTEGRATE EGFR COPY-NUMBER EVIDENCE
# ============================================================

egfr <- cbio$EGFR_Copy_Number %>%
  mutate(

    Sample_Type_Code = substr(
      Sample_ID,
      14,
      15
    ),

    EGFR_GISTIC_Numeric = clean_numeric(
      EGFR_GISTIC
    )
  )

# Only primary tumour samples are used.

egfr_primary <- egfr %>%
  filter(Sample_Type_Code == "01")

egfr_nonprimary <- egfr %>%
  filter(
    is.na(Sample_Type_Code) |
      Sample_Type_Code != "01"
  )

egfr_patient <- egfr_primary %>%
  group_by(Patient_ID) %>%
  summarise(

    EGFR_Primary_Samples = n_distinct(
      Sample_ID
    ),

    EGFR_Sample_IDs = collapse_unique(
      Sample_ID
    ),

    EGFR_GISTIC_Values = collapse_unique(
      EGFR_GISTIC
    ),

    EGFR_Any_Amplified = any(
      EGFR_GISTIC_Numeric == 2,
      na.rm = TRUE
    ),

    EGFR_Any_Not_Amplified = any(
      EGFR_GISTIC_Numeric %in% c(-2, -1, 0, 1),
      na.rm = TRUE
    ),

    EGFR_Invalid_Value = any(
      !is.na(clean_text(EGFR_GISTIC)) &
        !(EGFR_GISTIC_Numeric %in%
            c(-2, -1, 0, 1, 2))
    ),

    EGFR_Available_Calls = sum(
      EGFR_GISTIC_Numeric %in%
        c(-2, -1, 0, 1, 2)
    ),

    .groups = "drop"
  ) %>%
  mutate(

    EGFR_Amplification_Status = case_when(

      EGFR_Invalid_Value ~
        "Invalid_value_review",

      EGFR_Any_Amplified &
        EGFR_Any_Not_Amplified ~
        "Discordant_review",

      EGFR_Any_Amplified ~
        "Amplified",

      EGFR_Any_Not_Amplified ~
        "Not_amplified",

      TRUE ~ "Unknown"
    )
  )

master <- master %>%
  left_join(
    egfr_patient,
    by = "Patient_ID"
  ) %>%
  mutate(

    EGFR_Amplification_Status = coalesce(
      EGFR_Amplification_Status,
      "Unknown"
    )
  )

# ============================================================
# 8. INTEGRATE COMPLEMENTARY CLINICAL DATA
# ============================================================

clinical <- cbio$Clinical_Patients

required_clinical_columns <- c(
  "Patient_ID",
  "AGE",
  "SEX",
  "OS_MONTHS",
  "OS_STATUS",
  "ICD_O_3_HISTOLOGY",
  "ICD_O_3_SITE",
  "PFS_MONTHS",
  "PFS_STATUS"
)

stopifnot(
  all(
    required_clinical_columns %in%
      names(clinical)
  )
)

clinical_patient <- clinical %>%
  group_by(Patient_ID) %>%
  summarise(

    cBioPortal_Clinical_Records = n(),

    cBioPortal_Age = single_numeric(AGE),

    cBioPortal_Sex = single_text(SEX),

    cBioPortal_OS_Months = single_numeric(
      OS_MONTHS
    ),

    cBioPortal_OS_Status_Raw = single_text(
      OS_STATUS
    ),

    cBioPortal_PFS_Months = single_numeric(
      PFS_MONTHS
    ),

    cBioPortal_PFS_Status_Raw = single_text(
      PFS_STATUS
    ),

    cBioPortal_ICDO_Histology = single_text(
      ICD_O_3_HISTOLOGY
    ),

    cBioPortal_ICDO_Site = single_text(
      ICD_O_3_SITE
    ),

    .groups = "drop"
  )

master <- master %>%
  left_join(
    clinical_patient,
    by = "Patient_ID"
  ) %>%
  mutate(

    Age_Discordance = !is.na(Ceccarelli_Age) &
      !is.na(cBioPortal_Age) &
      Ceccarelli_Age != cBioPortal_Age,

    Age_at_Diagnosis = case_when(
      Age_Discordance ~ NA_real_,
      TRUE ~ coalesce(
        Ceccarelli_Age,
        cBioPortal_Age
      )
    ),

    Age_Source = case_when(
      Age_Discordance ~ "Discordant_review",

      !is.na(Ceccarelli_Age) ~
        "Ceccarelli",

      !is.na(cBioPortal_Age) ~
        "cBioPortal",

      TRUE ~ "Unknown"
    )
  )

# ============================================================
# 9. INTEGRATE PRIMARY SAMPLE HISTOLOGY
# ============================================================

clinical_samples <- cbio$Clinical_Samples

primary_samples <- clinical_samples %>%
  filter(
    substr(SAMPLE_ID, 14, 15) == "01"
  )

sample_histology <- primary_samples %>%
  group_by(Patient_ID) %>%
  summarise(

    Primary_Sample_Count = n_distinct(
      SAMPLE_ID
    ),

    Primary_Sample_IDs = collapse_unique(
      SAMPLE_ID
    ),

    cBioPortal_OncoTree = collapse_unique(
      ONCOTREE_CODE
    ),

    cBioPortal_Cancer_Type = collapse_unique(
      CANCER_TYPE_DETAILED
    ),

    cBioPortal_Tumour_Type = collapse_unique(
      TUMOR_TYPE
    ),

    cBioPortal_Grade = collapse_unique(
      GRADE
    ),

    cBioPortal_Tissue_Site = collapse_unique(
      TUMOR_TISSUE_SITE
    ),

    .groups = "drop"
  )

master <- master %>%
  left_join(
    sample_histology,
    by = "Patient_ID"
  )

# Original and complementary histological data
# remain separate until diagnostic review.

# ============================================================
# 10. RETAIN ALTERNATIVE DIAGNOSIS INDICATORS
# ============================================================

master <- master %>%
  mutate(

    Codeletion_Review_Flag =
      Codeletion_1p19q_Status == "Codeleted" &
      Curated_IDH_Status != "Mutant",

    PA_Like_Methylation_Flag =
      coalesce(
        Methylation_Cluster == "PA-like",
        FALSE
      ),

    IDH_Associated_Methylation_Flag =
      coalesce(
        Methylation_Cluster %in% c(
          "G-CIMP-high",
          "G-CIMP-low",
          "Codel"
        ),
        FALSE
      ),

    IDH_Methylation_Review_Flag =
      Curated_IDH_Status == "Wildtype" &
      IDH_Associated_Methylation_Flag
  )

# These flags identify review candidates.
# They do not establish alternative diagnoses.

# ============================================================
# 11. SUMMARIZE AVAILABLE QUALIFYING EVIDENCE
# ============================================================

master <- master %>%
  mutate(

    Histological_GBM_Evidence =
      Histological_GBM == "Yes",

    TERT_Positive_Evidence =
      TERT_Promoter_Status == "Mutant",

    EGFR_Positive_Evidence =
      EGFR_Amplification_Status == "Amplified",

    Chr7_10_Positive_Evidence =
      Chr7_10_Curated_Status == "Positive",

    Molecular_Features_Positive =

      as.integer(TERT_Positive_Evidence) +

      as.integer(EGFR_Positive_Evidence) +

      as.integer(Chr7_10_Positive_Evidence),

    Molecular_Features_Unknown =

      as.integer(
        TERT_Promoter_Status == "Unknown"
      ) +

      as.integer(
        !(EGFR_Amplification_Status %in%
            c("Amplified", "Not_amplified"))
      ) +

      as.integer(
        Chr7_10_Curated_Status == "Unknown"
      ),

    Any_Molecular_GBM_Feature =
      Molecular_Features_Positive >= 1,

    Any_Historical_or_Molecular_Feature =

      Histological_GBM_Evidence |
      Any_Molecular_GBM_Feature
  )

# Note:
# Legacy GBM histology is a retrospective proxy.
# The curated +7/-10 methodology still requires
# confirmation before final diagnostic use.

# ============================================================
# 12. CREATE TARGETED REVIEW FLAGS
# ============================================================

master <- master %>%
  mutate(

    Review_Unknown_IDH =
      IDH_Evidence_Status == "Unknown",

    Review_IDH_Variant =
      IDH_Evidence_Status %in% c(
        "Discordant_review",
        "Wildtype_other_variant_review",
        "Mutant_hotspot_candidate"
      ),

    Review_H3_Hotspot =
      H3_Diagnostic_Status ==
      "Diagnostic_hotspot_detected",

    Review_H3_Other_Variant =
      H3_Diagnostic_Status ==
      "Other_variant_review",

    Review_H3_Missing =
      H3_Diagnostic_Status == "Unknown",

    Review_Histology_Missing =
      Histological_GBM == "Unknown",

    Review_EGFR_Discordance =
      EGFR_Amplification_Status %in% c(
        "Discordant_review",
        "Invalid_value_review"
      ),

    Review_Missing_Molecular_Evidence =

      Curated_IDH_Status != "Mutant" &

      !Any_Historical_or_Molecular_Feature &

      Molecular_Features_Unknown > 0
  )

# ============================================================
# 13. PRELIMINARY UPDATE 11 SCREENING
# ============================================================

# These are review indicators only.
# Formal Update 11 assessment will be performed
# during the final classification stage.

master <- master %>%
  mutate(

    Under40_Flag = case_when(

      is.na(Age_at_Diagnosis) ~ NA,

      Age_at_Diagnosis < 40 ~ TRUE,

      TRUE ~ FALSE
    ),

    Possible_TERT_Only_Low_Grade =

      Curated_IDH_Status != "Mutant" &

      coalesce(
        Original_Histological_Grade %in% c(2, 3),
        FALSE
      ) &

      !Histological_GBM_Evidence &

      TERT_Positive_Evidence &

      !EGFR_Positive_Evidence &

      !Chr7_10_Positive_Evidence,

    Possible_EGFR_Only_Under40 =

      Curated_IDH_Status != "Mutant" &

      coalesce(Under40_Flag, FALSE) &

      Histological_GBM == "No" &

      EGFR_Positive_Evidence &

      !TERT_Positive_Evidence &

      !Chr7_10_Positive_Evidence,

    Possible_Chr7_10_Only_Under40 =

      Curated_IDH_Status != "Mutant" &

      coalesce(Under40_Flag, FALSE) &

      Histological_GBM == "No" &

      Chr7_10_Positive_Evidence &

      !TERT_Positive_Evidence &

      !EGFR_Positive_Evidence,

    Update11_Age_Unknown =
      is.na(Age_at_Diagnosis),

    Possible_Sole_Marker_Incomplete =

      Histological_GBM != "Yes" &

      Molecular_Features_Positive == 1 &

      Molecular_Features_Unknown > 0
  )

# ============================================================
# 14. MASTER PATIENT QUALITY CONTROL
# ============================================================

stopifnot(

  nrow(master) == nrow(ceccarelli),

  !anyDuplicated(master$Patient_ID),

  !anyNA(master$Patient_ID),

  setequal(
    master$Patient_ID,
    ceccarelli$Patient_ID
  )
)

qc_summary <- data.frame(

  Metric = c(
    "Master_patient_rows",
    "Unique_patient_IDs",
    "Duplicate_patient_IDs",
    "Legacy_GBM_patients",
    "Legacy_LGG_patients",
    "Curated_IDH_mutant",
    "Curated_IDH_wildtype",
    "Curated_IDH_unknown",
    "H3_hotspot_detected",
    "H3_other_variant_review",
    "H3_evidence_unknown",
    "EGFR_amplified",
    "EGFR_not_amplified",
    "EGFR_unknown",
    "EGFR_discordant_or_invalid",
    "TERT_promoter_mutant",
    "Chr7_10_positive",
    "Historical_GBM",
    "Historical_GBM_unknown",
    "Age_discordance"
  ),

  Count = c(
    nrow(master),

    n_distinct(master$Patient_ID),

    sum(duplicated(master$Patient_ID)),

    sum(master$TCGA_Project == "GBM"),

    sum(master$TCGA_Project == "LGG"),

    sum(master$Curated_IDH_Status == "Mutant"),

    sum(master$Curated_IDH_Status == "Wildtype"),

    sum(master$Curated_IDH_Status == "Unknown"),

    sum(master$Review_H3_Hotspot),

    sum(master$Review_H3_Other_Variant),

    sum(master$Review_H3_Missing),

    sum(
      master$EGFR_Amplification_Status ==
        "Amplified"
    ),

    sum(
      master$EGFR_Amplification_Status ==
        "Not_amplified"
    ),

    sum(
      master$EGFR_Amplification_Status ==
        "Unknown"
    ),

    sum(master$Review_EGFR_Discordance),

    sum(master$TERT_Positive_Evidence),

    sum(master$Chr7_10_Positive_Evidence),

    sum(master$Histological_GBM == "Yes"),

    sum(master$Histological_GBM == "Unknown"),

    sum(master$Age_Discordance)
  )
)

# ============================================================
# 15. DIAGNOSTIC MARKER DISTRIBUTIONS
# ============================================================

markers <- c(
  "Curated_IDH_Status",
  "IDH_Evidence_Status",
  "H3_Diagnostic_Status",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Histological_GBM",
  "Codeletion_1p19q_Status"
)

marker_summary <- bind_rows(

  lapply(
    markers,
    function(marker) {

      master %>%
        group_by(
          TCGA_Project,
          Status = .data[[marker]]
        ) %>%
        summarise(
          Patients = n(),
          .groups = "drop"
        ) %>%
        mutate(
          Marker = marker
        ) %>%
        select(
          Marker,
          TCGA_Project,
          Status,
          Patients
        )
    }
  )
)

# ============================================================
# 16. IDH-WILDTYPE MOLECULAR EVIDENCE
# ============================================================

idh_wildtype <- master %>%
  filter(
    Curated_IDH_Status == "Wildtype"
  )

wt_evidence_summary <- idh_wildtype %>%
  group_by(TCGA_Project) %>%
  summarise(

    IDH_Wildtype_Patients = n(),

    Historical_GBM = sum(
      Histological_GBM_Evidence
    ),

    H3_Hotspot = sum(
      Review_H3_Hotspot
    ),

    H3_Other_Variant = sum(
      Review_H3_Other_Variant
    ),

    H3_Unknown = sum(
      Review_H3_Missing
    ),

    TERT_Mutant = sum(
      TERT_Positive_Evidence
    ),

    EGFR_Amplified = sum(
      EGFR_Positive_Evidence
    ),

    Chr7_10_Positive = sum(
      Chr7_10_Positive_Evidence
    ),

    At_Least_One_Molecular_Feature = sum(
      Any_Molecular_GBM_Feature
    ),

    At_Least_One_Historical_or_Molecular = sum(
      Any_Historical_or_Molecular_Feature
    ),

    .groups = "drop"
  )

# ============================================================
# 17. MOLECULAR FEATURE OVERLAP
# ============================================================

# The status columns preserve Unknown separately.
# Patients are not assumed negative simply because
# a positive feature was not observed.

molecular_overlap <- idh_wildtype %>%
  count(
    TCGA_Project,
    TERT_Promoter_Status,
    EGFR_Amplification_Status,
    Chr7_10_Curated_Status,
    name = "Patients"
  ) %>%
  arrange(
    TCGA_Project,
    desc(Patients)
  )

# ============================================================
# 18. IDENTIFY PATIENTS FOR TARGETED REVIEW
# ============================================================

unknown_idh <- master %>%
  filter(
    Review_Unknown_IDH
  ) %>%
  arrange(
    desc(Any_Historical_or_Molecular_Feature),
    TCGA_Project
  )

h3_hotspot <- master %>%
  filter(
    Review_H3_Hotspot
  )

h3_review_priority <- master %>%
  filter(

    Curated_IDH_Status != "Mutant",

    Review_H3_Missing |
      Review_H3_Other_Variant,

    Any_Historical_or_Molecular_Feature
  )

potential_molecular_gbm <- master %>%
  filter(

    TCGA_Project == "LGG",

    Curated_IDH_Status == "Wildtype",

    Any_Molecular_GBM_Feature
  )

missing_histology <- master %>%
  filter(

    Curated_IDH_Status != "Mutant",

    Review_Histology_Missing
  )

molecular_gap <- master %>%
  filter(
    Review_Missing_Molecular_Evidence
  )

alternative_diagnosis_review <- master %>%
  filter(

    Curated_IDH_Status != "Mutant",

    Codeletion_Review_Flag |
      PA_Like_Methylation_Flag |
      IDH_Methylation_Review_Flag
  )

update11_review <- master %>%
  filter(

    Curated_IDH_Status != "Mutant",

    Any_Historical_or_Molecular_Feature,

    Possible_TERT_Only_Low_Grade |
      Possible_EGFR_Only_Under40 |
      Possible_Chr7_10_Only_Under40 |
      coalesce(Under40_Flag, FALSE) |
      Update11_Age_Unknown |
      Possible_Sole_Marker_Incomplete
  )

# ============================================================
# 19. TARGETED REVIEW SUMMARY
# ============================================================

review_summary <- data.frame(

  Review_Category = c(
    "Unknown_IDH",
    "H3_diagnostic_hotspot",
    "H3_missing_or_other_variant_with_GBM_features",
    "LGG_IDH_wildtype_with_molecular_features",
    "Missing_histology_non_IDH_mutant",
    "Missing_potentially_decisive_molecular_evidence",
    "Alternative_diagnosis_review",
    "Preliminary_Update11_review"
  ),

  Patients = c(
    nrow(unknown_idh),
    nrow(h3_hotspot),
    nrow(h3_review_priority),
    nrow(potential_molecular_gbm),
    nrow(missing_histology),
    nrow(molecular_gap),
    nrow(alternative_diagnosis_review),
    nrow(update11_review)
  )
)

# ============================================================
# 20. RECORD EVIDENCE PROVENANCE
# ============================================================

evidence_sources <- data.frame(

  Evidence = c(
    "Patient population",
    "Curated IDH status",
    "IDH mutation evidence",
    "Histone H3 evidence",
    "TERT promoter",
    "EGFR amplification",
    "Combined chromosome 7/10",
    "Historical histology",
    "Complementary histology",
    "Age",
    "Alternative diagnosis indicators",
    "Survival endpoints"
  ),

  Source = c(
    "Ceccarelli 2016",
    "Ceccarelli 2016",
    "cBioPortal PanCancer Atlas",
    "cBioPortal PanCancer Atlas",
    "Ceccarelli 2016",
    "cBioPortal PanCancer Atlas",
    "Ceccarelli 2016",
    "Ceccarelli 2016",
    "cBioPortal PanCancer Atlas",
    "Ceccarelli and cBioPortal",
    "Ceccarelli 2016",
    "Ceccarelli and cBioPortal"
  ),

  Limitation = c(
    "Current GDC population comparison pending",
    "Retain original curated calls",
    "Mutation absence is not confirmed wildtype",
    "Locus-specific callability unavailable",
    "Missing values remain unknown",
    "Primary tumour GISTIC calls only",
    "Whole-chromosome methodology verification pending",
    "Legacy diagnosis is not direct pathology review",
    "Original clinical coding retained",
    "Discordant ages flagged",
    "Supporting evidence only",
    "Endpoint harmonization deferred"
  )
)

# ============================================================
# 21. EXPORT MASTER EVIDENCE MATRIX
# ============================================================

write.csv(
  master,
  file.path(
    output_dir,
    "GBM_CNS5_Master_Molecular_Evidence.csv"
  ),
  row.names = FALSE,
  na = ""
)

saveRDS(
  master,
  file.path(
    output_dir,
    "GBM_CNS5_Master_Molecular_Evidence.rds"
  )
)

# ============================================================
# 22. EXPORT PRIMARY SAMPLE MAPPING
# ============================================================

write.csv(
  primary_samples,
  file.path(
    output_dir,
    "Primary_Sample_Map.csv"
  ),
  row.names = FALSE,
  na = ""
)

write.csv(
  egfr_nonprimary,
  file.path(
    output_dir,
    "Excluded_Nonprimary_EGFR_Records.csv"
  ),
  row.names = FALSE,
  na = ""
)

# ============================================================
# 23. PREPARE REVIEW TABLES
# ============================================================

review_columns <- c(

  "Patient_ID",
  "TCGA_Project",
  "Age_at_Diagnosis",
  "Ceccarelli_Histology",
  "Ceccarelli_Grade",
  "cBioPortal_Cancer_Type",
  "cBioPortal_Grade",
  "cBioPortal_Tissue_Site",
  "Curated_IDH_Status",
  "IDH_Evidence_Status",
  "cBioPortal_IDH_Evidence",
  "Candidate_Variants",
  "H3_Diagnostic_Status",
  "H3_Candidate_Variants",
  "All_H3_Reported_Variants",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Codeletion_1p19q_Status",
  "Methylation_Cluster",
  "Histological_GBM",
  "Molecular_Features_Positive",
  "Molecular_Features_Unknown",
  "Any_Historical_or_Molecular_Feature",
  "BRAF_V600E_Raw",
  "BRAF_Fusion_Raw",
  "Possible_TERT_Only_Low_Grade",
  "Possible_EGFR_Only_Under40",
  "Possible_Chr7_10_Only_Under40",
  "Possible_Sole_Marker_Incomplete"
)

compact_review <- function(x) {

  x %>%
    select(any_of(review_columns))
}

report_tables <- list(

  QC_Summary = qc_summary,

  Marker_Summary = marker_summary,

  IDH_WT_Evidence = wt_evidence_summary,

  Molecular_Overlap = molecular_overlap,

  Review_Summary = review_summary,

  Unknown_IDH = compact_review(
    unknown_idh
  ),

  H3_Hotspot = compact_review(
    h3_hotspot
  ),

  H3_Priority_Review = compact_review(
    h3_review_priority
  ),

  Potential_Molecular_GBM = compact_review(
    potential_molecular_gbm
  ),

  Missing_Histology = compact_review(
    missing_histology
  ),

  Molecular_Gaps = compact_review(
    molecular_gap
  ),

  Alternative_Diagnosis = compact_review(
    alternative_diagnosis_review
  ),

  Update11_Review = compact_review(
    update11_review
  ),

  Evidence_Sources = evidence_sources,

  Master_Evidence = master
)

# ============================================================
# 24. EXPORT REVIEW CSV FILES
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

# ============================================================
# 25. GENERATE EXCEL REVIEW WORKBOOK
# ============================================================

output_workbook <- file.path(
  output_dir,
  "03B_Master_Molecular_Evidence.xlsx"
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
    widths = 24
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
# 26. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")
cat("       MASTER MOLECULAR EVIDENCE REPORT\n")
cat("============================================\n")

cat("\nPATIENT QUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nIDH-WILDTYPE PATIENT EVIDENCE\n\n")

print(
  as.data.frame(wt_evidence_summary),
  row.names = FALSE
)

cat("\nTARGETED REVIEW SUMMARY\n\n")

print(
  review_summary,
  row.names = FALSE
)

cat("\nH3 HOTSPOT PATIENTS\n\n")

print(

  as.data.frame(

    h3_hotspot %>%
      select(
        Patient_ID,
        TCGA_Project,
        Curated_IDH_Status,
        H3_Candidate_Variants
      )
  ),

  row.names = FALSE
)

cat("\nOUTPUT WORKBOOK:\n")

cat(output_workbook, "\n")

cat("\nIMPORTANT:\n")

cat(
  "Missing evidence has not been converted",
  "to negative or wildtype.\n"
)

cat(
  "Molecular GBM candidates are not",
  "final WHO CNS5 assignments.\n"
)

cat(
  "No final WHO CNS5 classification performed.\n"
)

cat("\nMASTER EVIDENCE COMPLETED SUCCESSFULLY\n")

cat("============================================\n")
