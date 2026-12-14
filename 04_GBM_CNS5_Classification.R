
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 04_GBM_CNS5_Classification.R
#
# PURPOSE:
# Generate a retrospective WHO CNS5-aligned GBM
# classification using integrated diagnostic evidence.
#
# CLASSIFICATION CATEGORIES:
# 1. CNS5_GBM_Supported
# 2. CNS5_GBM_Provisional
# 3. Non_GBM
# 4. Unresolved
#
# IMPORTANT:
# - No IDH inference from G-CIMP or transcriptional subtype
# - Missing molecular evidence remains unknown
# - Unverified chromosome 7/10 evidence is not sufficient
#   on its own for supported classification
# - Historical GBM histology is a retrospective proxy
# - cIMPACT-NOW Update 11 is assessed separately
# - Original Step 3C evidence remains unchanged
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(stringr)
library(openxlsx)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

input_file <- paste0(
  "03_Molecular_Evidence/",
  "Targeted_Evidence_Resolution/",
  "GBM_CNS5_Updated_Molecular_Evidence.rds"
)

output_dir <- "04_Classification"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!file.exists(input_file)) {
  stop("Step 3C molecular evidence file not found.")
}

master_original <- readRDS(input_file)

master <- master_original

# ============================================================
# 2. HELPER FUNCTIONS
# ============================================================

is_true <- function(x) {
  !is.na(x) & x == TRUE
}

clean_text <- function(x) {

  x <- trimws(as.character(x))

  x[
    !is.na(x) &
      toupper(x) %in% c(
        "", "NA", "N/A", "UNKNOWN",
        "NULL", "NOT AVAILABLE"
      )
  ] <- NA_character_

  x
}

join_labels <- function(...) {

  x <- unlist(list(...))

  x <- x[!is.na(x) & nzchar(x)]

  if (length(x) == 0) {
    return("None")
  }

  paste(unique(x), collapse = "; ")
}

# ============================================================
# 3. VERIFY REQUIRED COLUMNS
# ============================================================

required_columns <- c(

  "Patient_ID",
  "TCGA_Project",
  "Curated_IDH_Status",
  "Reported_IDH_Status",
  "Resolved_IDH_Status",
  "Additional_IDH_Status",
  "Additional_IDH_Conflict",
  "Additional_IDH_Hotspot_Conflict",
  "Additional_IDH_Project_Mismatch",
  "IDH_Hotspot_Candidate",
  "Noncanonical_IDH_Review_Flag",
  "H3_Diagnostic_Status",
  "H3_Candidate_Variants",
  "All_H3_Reported_Variants",
  "H3_Callability_Confirmed",
  "Primary_Sequencing_Available",
  "Histological_GBM",
  "Ceccarelli_Histology",
  "Original_Histological_Grade",
  "cBioPortal_Cancer_Type",
  "Age_at_Diagnosis",
  "Age_Discordance",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Chr7_10_Method_Verified",
  "Codeletion_1p19q_Status",
  "BRAF_V600E_Raw",
  "BRAF_Fusion_Raw",
  "PA_Like_Methylation_Flag",
  "IDH_Methylation_Review_Flag"
)

missing_columns <- setdiff(
  required_columns,
  names(master)
)

if (length(missing_columns) > 0) {

  stop(
    "Missing required columns: ",
    paste(missing_columns, collapse = "; ")
  )
}

stopifnot(

  nrow(master) == 1122,

  !anyDuplicated(master$Patient_ID),

  !anyNA(master$Patient_ID),

  all(master$TCGA_Project %in% c("GBM", "LGG"))
)

# ============================================================
# 4. IDH EVIDENCE ADJUDICATION
# ============================================================

# Retain the conservative Step 3C IDH assignment.
#
# Secondary WT annotations remain provisional.
#
# Noncanonical IDH variants are not automatically
# interpreted as defining IDH mutations.

master <- master %>%
  mutate(

    Classification_IDH_Status = case_when(

      is_true(Additional_IDH_Conflict) |
        is_true(Additional_IDH_Hotspot_Conflict) |
        is_true(Additional_IDH_Project_Mismatch) |
        Resolved_IDH_Status == "Review_required" ~
        "Review_required",

      Resolved_IDH_Status == "Mutant" ~
        "Mutant",

      Resolved_IDH_Status == "Wildtype" ~
        "Wildtype",

      Resolved_IDH_Status ==
        "Pending_source_verification" &
        Reported_IDH_Status == "Wildtype" ~
        "Published_WT_pending_verification",

      TRUE ~ "Unknown"
    ),

    IDH_WT_Supported =
      Classification_IDH_Status == "Wildtype",

    IDH_WT_Provisional =
      Classification_IDH_Status ==
      "Published_WT_pending_verification",

    IDH_Defining_Mutation =
      Classification_IDH_Status == "Mutant",

    IDH_Conflict_or_Variant_Review =
      Classification_IDH_Status == "Review_required",

    IDH_Unresolved =
      Classification_IDH_Status == "Unknown"
  )

# ============================================================
# 5. H3 DIAGNOSTIC HOTSPOT ADJUDICATION
# ============================================================

# Five hotspot-positive patients identified in Step 3A
# and inspected again in Step 3C.
#
# H3F3A G35R/V and K28M correspond to conventional
# H3.3 G34R/V and K27M notation.

reviewed_h3_hotspots <- data.frame(

  Patient_ID = c(
    "TCGA-06-A5U0",
    "TCGA-12-0773",
    "TCGA-19-1388",
    "TCGA-HT-7469",
    "TCGA-TM-A84C"
  ),

  Reviewed_H3_Alteration = c(
    "H3.3 G34R",
    "H3.3 G34V",
    "H3.3 G34R",
    "H3.3 G34R",
    "H3.3 K27M"
  ),

  Expected_H3_Record = c(
    "H3F3A p.G35R",
    "H3F3A p.G35V",
    "H3F3A p.G35R",
    "H3F3A p.G35R",
    "H3F3A p.K28M"
  ),

  H3_Review_Source =
    "Step 3A and Step 3C mutation evidence"
)

# Verify the reviewed hotspot records against the
# actual patient-level mutation annotations.

hotspot_qc <- reviewed_h3_hotspots %>%
  left_join(

    master %>%
      select(
        Patient_ID,
        H3_Diagnostic_Status,
        H3_Candidate_Variants
      ),

    by = "Patient_ID"
  ) %>%
  mutate(

    Hotspot_Record_Matches = mapply(

      function(observed, expected) {

        if (is.na(observed)) {
          return(FALSE)
        }

        grepl(
          expected,
          observed,
          fixed = TRUE
        )
      },

      H3_Candidate_Variants,
      Expected_H3_Record
    )
  )

stopifnot(

  all(hotspot_qc$Hotspot_Record_Matches),

  all(
    hotspot_qc$H3_Diagnostic_Status ==
      "Diagnostic_hotspot_detected"
  )
)

master <- master %>%
  left_join(
    reviewed_h3_hotspots,
    by = "Patient_ID"
  )

# ============================================================
# 6. H3 NON-HOTSPOT EVIDENCE
# ============================================================

# Other H3 variants are not automatic diagnostic
# exclusions. Their functional pathogenicity is
# not being classified in this project.
#
# Their presence alone does not establish
# complete H3 locus callability.

master <- master %>%
  mutate(

    H3_Defining_Hotspot =
      !is.na(Reviewed_H3_Alteration),

    H3_Unreviewed_Hotspot =

      H3_Diagnostic_Status ==
      "Diagnostic_hotspot_detected" &

      !H3_Defining_Hotspot,

    H3_Other_Variant =
      H3_Diagnostic_Status ==
      "Other_variant_review",

    H3_No_Hotspot_Reported =

      H3_Diagnostic_Status ==
      "Sequenced_no_hotspot_reported" &

      is_true(Primary_Sequencing_Available),

    H3_Missing_Evidence =
      H3_Diagnostic_Status == "Unknown",

    Classification_H3_Status = case_when(

      H3_Defining_Hotspot ~
        "Defining_hotspot_detected",

      H3_Unreviewed_Hotspot ~
        "Hotspot_review_required",

      H3_No_Hotspot_Reported &
        is_true(H3_Callability_Confirmed) ~
        "No_hotspot_confirmed_callability",

      H3_No_Hotspot_Reported ~
        "Sequencing_supported_no_hotspot",

      H3_Other_Variant ~
        "Nonhotspot_variant_reported",

      TRUE ~ "Unknown"
    ),

    H3_Retrospectively_Supported =
      Classification_H3_Status %in% c(

        "No_hotspot_confirmed_callability",

        "Sequencing_supported_no_hotspot"
      )
  )

# ============================================================
# 7. HISTOLOGICAL EVIDENCE
# ============================================================

# A historical GBM diagnosis is accepted as a
# retrospective proxy for grade 4 histology.
#
# It is NOT treated as direct confirmation of
# necrosis or microvascular proliferation.

master <- master %>%
  mutate(

    Histology_Normalized = tolower(
      clean_text(Ceccarelli_Histology)
    ),

    Complementary_Histology_Normalized = tolower(
      clean_text(cBioPortal_Cancer_Type)
    ),

    Historical_GBM_Proxy =
      Histological_GBM == "Yes",

    Complementary_GBM_Proxy =

      !is.na(Complementary_Histology_Normalized) &

      Complementary_Histology_Normalized ==
      "glioblastoma multiforme",

    Histology_Conflict =

      (

        Historical_GBM_Proxy &

          !is.na(
            Complementary_Histology_Normalized
          ) &

          !Complementary_GBM_Proxy

      ) |

      (

        Histological_GBM == "No" &

          Complementary_GBM_Proxy

      ),

    Compatible_Astrocytic_Histology =

      Historical_GBM_Proxy |

      Histology_Normalized %in% c(
        "astrocytoma",
        "oligoastrocytoma"
      ) |

      (

        is.na(Histology_Normalized) &

          Complementary_Histology_Normalized %in% c(
            "glioblastoma multiforme",
            "astrocytoma",
            "oligoastrocytoma"
          )

      ),

    Historical_Oligodendroglioma_Review =

      Histology_Normalized %in%
      "oligodendroglioma" |

      Complementary_Histology_Normalized %in%
      "oligodendroglioma",

    Histology_Supports_GBM_Proxy =

      (

        Historical_GBM_Proxy |

          Complementary_GBM_Proxy

      ) &

      !Histology_Conflict,

    Classification_Histology_Evidence =
      case_when(

        Histology_Conflict ~
          "Conflicting_histological_annotations",

        Historical_GBM_Proxy ~
          "Ceccarelli_historical_GBM_proxy",

        Complementary_GBM_Proxy ~
          "cBioPortal_historical_GBM_proxy",

        Historical_Oligodendroglioma_Review ~
          "Historical_oligodendroglial_review",

        Compatible_Astrocytic_Histology ~
          "Compatible_astrocytic_histology",

        TRUE ~ "Unresolved_histology"
      )
  )

# ============================================================
# 8. MOLECULAR GBM FEATURES
# ============================================================

master <- master %>%
  mutate(

    Criterion_TERT =
      TERT_Promoter_Status == "Mutant",

    Criterion_EGFR =
      EGFR_Amplification_Status == "Amplified",

    Criterion_Chr7_10_Curated =
      Chr7_10_Curated_Status == "Positive",

    Criterion_Chr7_10_Verified =

      Criterion_Chr7_10_Curated &

      is_true(Chr7_10_Method_Verified),

    Criterion_Chr7_10_Unverified =

      Criterion_Chr7_10_Curated &

      !is_true(Chr7_10_Method_Verified),

    Molecular_Feature_Count_Observed =

      as.integer(Criterion_TERT) +

      as.integer(Criterion_EGFR) +

      as.integer(Criterion_Chr7_10_Curated),

    Molecular_Feature_Count_Supported =

      as.integer(Criterion_TERT) +

      as.integer(Criterion_EGFR) +

      as.integer(Criterion_Chr7_10_Verified),

    Any_Observed_Molecular_Criterion =
      Molecular_Feature_Count_Observed >= 1,

    Any_Supported_Molecular_Criterion =
      Molecular_Feature_Count_Supported >= 1,

    Any_Observed_GBM_Feature =

      Historical_GBM_Proxy |

      Complementary_GBM_Proxy |

      Any_Observed_Molecular_Criterion,

    Any_Supported_GBM_Feature =

      Histology_Supports_GBM_Proxy |

      Any_Supported_Molecular_Criterion,

    Chr7_10_Only_Unverified =

      Criterion_Chr7_10_Unverified &

      !Criterion_TERT &

      !Criterion_EGFR &

      !Histology_Supports_GBM_Proxy
  )

# ============================================================
# 9. ALTERNATIVE DIAGNOSIS AND AGE REVIEW
# ============================================================

master <- master %>%
  mutate(

    Adult_Age_Supported =

      !is.na(Age_at_Diagnosis) &

      Age_at_Diagnosis >= 18,

    Age_Under18 =

      !is.na(Age_at_Diagnosis) &

      Age_at_Diagnosis < 18,

    Age_Unknown =
      is.na(Age_at_Diagnosis),

    Age_Under40 =

      !is.na(Age_at_Diagnosis) &

      Age_at_Diagnosis < 40,

    Codeletion_Conflict =

      Codeletion_1p19q_Status ==
      "Codeleted" &

      !IDH_Defining_Mutation,

    BRAF_V600E_Review =

      toupper(
        clean_text(BRAF_V600E_Raw)
      ) %in% "MUTANT",

    BRAF_Fusion_Review =

      toupper(
        clean_text(BRAF_Fusion_Raw)
      ) %in% "FUSION",

    Material_Diagnostic_Review =

      Histology_Conflict |

      Historical_Oligodendroglioma_Review |

      Codeletion_Conflict |

      BRAF_V600E_Review |

      BRAF_Fusion_Review |

      Age_Under18 |

      is_true(Age_Discordance),

    Methylation_Review_Only =

      is_true(PA_Like_Methylation_Flag) |

      is_true(IDH_Methylation_Review_Flag)
  )

# Methylation_Review_Only is retained as a separate
# diagnostic review flag.
#
# It does not infer IDH status and is not used
# to determine the primary classification.
#
# Transcriptional subtype is not used.

# ============================================================
# 10. IDENTIFY CLASSIFICATION ROUTE
# ============================================================

master <- master %>%
  mutate(

    Observed_Classification_Route = case_when(

      Histology_Supports_GBM_Proxy &
        Any_Observed_Molecular_Criterion ~
        "Combined",

      Histology_Supports_GBM_Proxy ~
        "Histological",

      Any_Observed_Molecular_Criterion ~
        "Molecular",

      TRUE ~ "Unresolved"
    ),

    Supported_Classification_Route = case_when(

      Histology_Supports_GBM_Proxy &
        Any_Supported_Molecular_Criterion ~
        "Combined",

      Histology_Supports_GBM_Proxy ~
        "Histological",

      Any_Supported_Molecular_Criterion ~
        "Molecular",

      TRUE ~ "Unresolved"
    )
  )

# ============================================================
# 11. PRIMARY WHO CNS5-ALIGNED CLASSIFICATION
# ============================================================

# Classification order:
#
# A. Defining exclusion evidence
# B. Conflicting or unresolved IDH evidence
# C. Supported GBM
# D. Provisional GBM
# E. Insufficient evidence
#
# A lack of observed GBM markers does not establish
# a definitive alternative diagnosis.

master <- master %>%
  mutate(

    GBM_CNS5_Classification = case_when(

      # A. Established exclusion evidence

      IDH_Defining_Mutation |
        H3_Defining_Hotspot ~
        "Non_GBM",

      # B. Unresolved defining IDH evidence

      IDH_Unresolved |
        IDH_Conflict_or_Variant_Review ~
        "Unresolved",

      # C. Supported retrospective GBM

      IDH_WT_Supported &

        H3_Retrospectively_Supported &

        Any_Supported_GBM_Feature &

        Compatible_Astrocytic_Histology &

        Adult_Age_Supported &

        !Material_Diagnostic_Review ~
        "CNS5_GBM_Supported",

      # D. Provisional GBM

      (

        IDH_WT_Supported |

          IDH_WT_Provisional

      ) &

        Any_Observed_GBM_Feature ~
        "CNS5_GBM_Provisional",

      # E. Insufficient evidence

      TRUE ~ "Unresolved"
    )
  )

# ============================================================
# 12. GENERATE EXPLICIT CLASSIFICATION REASONS
# ============================================================

master <- master %>%
  mutate(

    Primary_Classification_Reason = case_when(

      IDH_Defining_Mutation &
        H3_Defining_Hotspot ~
        "Defining IDH and H3 alterations",

      IDH_Defining_Mutation ~
        "Documented IDH-mutant status",

      H3_Defining_Hotspot ~
        "Defining H3 hotspot detected",

      IDH_Conflict_or_Variant_Review ~
        "IDH variant or discordant evidence requires review",

      IDH_Unresolved ~
        "Insufficient IDH evidence",

      GBM_CNS5_Classification ==
        "CNS5_GBM_Supported" ~
        "Retrospective diagnostic evidence supports GBM",

      IDH_WT_Provisional &
        Any_Observed_GBM_Feature ~
        "Published IDH wildtype annotation pending verification",

      H3_Unreviewed_Hotspot ~
        "H3 hotspot requires adjudication",

      GBM_CNS5_Classification ==
        "CNS5_GBM_Provisional" &
        H3_Missing_Evidence ~
        "Missing H3 diagnostic evidence",

      GBM_CNS5_Classification ==
        "CNS5_GBM_Provisional" &
        H3_Other_Variant ~
        "Nonhotspot H3 variant requires review",

      Chr7_10_Only_Unverified ~
        "Potentially decisive chromosome 7/10 methodology unverified",

      GBM_CNS5_Classification ==
        "CNS5_GBM_Provisional" &
        Material_Diagnostic_Review ~
        "Alternative diagnosis or clinical conflict requires review",

      GBM_CNS5_Classification ==
        "CNS5_GBM_Provisional" &
        !Compatible_Astrocytic_Histology ~
        "Insufficient compatible astrocytic histology",

      GBM_CNS5_Classification ==
        "CNS5_GBM_Provisional" &
        !Adult_Age_Supported ~
        "Adult clinical context not established",

      !Any_Observed_GBM_Feature ~
        "No qualifying GBM feature observed",

      TRUE ~
        "Incomplete diagnostic evidence"
    )
  )

# ============================================================
# 13. RECORD ALL PATIENT-LEVEL EVIDENCE AND GAPS
# ============================================================

master <- master %>%
  rowwise() %>%
  mutate(

    Positive_GBM_Evidence = join_labels(

      ifelse(
        Histology_Supports_GBM_Proxy,
        "Historical GBM histology proxy",
        NA_character_
      ),

      ifelse(
        Criterion_TERT,
        "TERT promoter mutation",
        NA_character_
      ),

      ifelse(
        Criterion_EGFR,
        "EGFR amplification",
        NA_character_
      ),

      ifelse(
        Criterion_Chr7_10_Verified,
        "Verified whole chromosome +7/-10",
        NA_character_
      ),

      ifelse(
        Criterion_Chr7_10_Unverified,
        "Curated +7/-10; methodology unverified",
        NA_character_
      )
    ),

    Diagnostic_Evidence_Gaps = join_labels(

      ifelse(
        IDH_Unresolved,
        "Unknown IDH status",
        NA_character_
      ),

      ifelse(
        IDH_WT_Provisional,
        "IDH source verification pending",
        NA_character_
      ),

      ifelse(
        IDH_Conflict_or_Variant_Review,
        "IDH variant or conflict review",
        NA_character_
      ),

      ifelse(
        H3_Missing_Evidence,
        "Missing H3 evidence",
        NA_character_
      ),

      ifelse(
        H3_Other_Variant,
        "Other H3 variant reported",
        NA_character_
      ),

      ifelse(
        H3_No_Hotspot_Reported &
          !is_true(H3_Callability_Confirmed),
        "H3 locus-specific callability unavailable",
        NA_character_
      ),

      ifelse(
        H3_Unreviewed_Hotspot,
        "Unreviewed H3 hotspot",
        NA_character_
      ),

      ifelse(
        Chr7_10_Only_Unverified,
        "Decisive +7/-10 methodology pending",
        NA_character_
      ),

      ifelse(
        Histology_Conflict,
        "Conflicting histology",
        NA_character_
      ),

      ifelse(
        Historical_Oligodendroglioma_Review,
        "Historical oligodendroglial diagnosis",
        NA_character_
      ),

      ifelse(
        Codeletion_Conflict,
        "1p/19q codeletion inconsistency",
        NA_character_
      ),

      ifelse(
        BRAF_V600E_Review |
          BRAF_Fusion_Review,
        "Alternative BRAF-associated diagnosis review",
        NA_character_
      ),

      ifelse(
        Age_Unknown,
        "Age unavailable",
        NA_character_
      ),

      ifelse(
        Age_Under18,
        "Paediatric clinical context",
        NA_character_
      ),

      ifelse(
        is_true(Age_Discordance),
        "Discordant age annotations",
        NA_character_
      ),

      ifelse(
        !Compatible_Astrocytic_Histology,
        "Astrocytic histology not established",
        NA_character_
      )
    )
  ) %>%
  ungroup()

# ============================================================
# 14. cIMPACT-NOW UPDATE 11 REVIEW FLAGS
# ============================================================

# Update 11 is retained as a separate sensitivity
# assessment rather than replacing WHO CNS5.
#
# "Only" below means only OBSERVED positive feature.
# Missing markers remain explicitly unknown.

master <- master %>%
  mutate(

    Update11_Molecular_Route =
      !Histology_Supports_GBM_Proxy &
      Any_Observed_Molecular_Criterion,

    Update11_Low_Grade_TERT_Only =

      Update11_Molecular_Route &

      Original_Histological_Grade %in% c(2, 3) &

      Criterion_TERT &

      !Criterion_EGFR &

      !Criterion_Chr7_10_Verified,

    Update11_EGFR_Only_Under40 =

      Update11_Molecular_Route &

      Age_Under40 &

      Criterion_EGFR &

      !Criterion_TERT &

      !Criterion_Chr7_10_Verified,

    Update11_Chr7_10_Only_Under40 =

      Update11_Molecular_Route &

      Age_Under40 &

      Criterion_Chr7_10_Curated &

      !Criterion_TERT &

      !Criterion_EGFR,

    Update11_Young_Adult_Differential =

      Age_Under40 &

      Any_Observed_GBM_Feature &

      !IDH_Defining_Mutation &

      !H3_Defining_Hotspot,

    Update11_TERT_Grade_Unknown =

      Update11_Molecular_Route &

      Criterion_TERT &

      !Criterion_EGFR &

      !Criterion_Chr7_10_Verified &

      is.na(Original_Histological_Grade),

    Update11_Age_Unavailable =
      Age_Unknown & Any_Observed_GBM_Feature,

    Update11_Sole_Marker_Incomplete =

      Update11_Molecular_Route &

      Molecular_Feature_Count_Supported <= 1 &

      (

        TERT_Promoter_Status == "Unknown" |

          !EGFR_Amplification_Status %in% c(
            "Amplified",
            "Not_amplified"
          ) |

          Chr7_10_Curated_Status == "Unknown" |

          !is_true(Chr7_10_Method_Verified)

      ),

    Update11_Specific_Caution =

      Update11_Low_Grade_TERT_Only |

      Update11_EGFR_Only_Under40 |

      Update11_Chr7_10_Only_Under40,

    Update11_Review_Required =

      Update11_Specific_Caution |

      Update11_Young_Adult_Differential |

      Update11_TERT_Grade_Unknown |

      Update11_Age_Unavailable
  )

# ============================================================
# 15. UPDATE 11 REASON
# ============================================================

master <- master %>%
  rowwise() %>%
  mutate(

    Update11_Review_Reason = join_labels(

      ifelse(
        Update11_Low_Grade_TERT_Only,
        "Histologically low-grade TERT-only evidence",
        NA_character_
      ),

      ifelse(
        Update11_EGFR_Only_Under40,
        "EGFR-only evidence in patient under 40",
        NA_character_
      ),

      ifelse(
        Update11_Chr7_10_Only_Under40,
        "+7/-10-only evidence in patient under 40",
        NA_character_
      ),

      ifelse(
        Update11_Young_Adult_Differential,
        "Young adult alternative glioma differential",
        NA_character_
      ),

      ifelse(
        Update11_TERT_Grade_Unknown,
        "TERT-only evidence with unknown histological grade",
        NA_character_
      ),

      ifelse(
        Update11_Age_Unavailable,
        "Age unavailable",
        NA_character_
      ),

      ifelse(
        Update11_Sole_Marker_Incomplete,
        "Other molecular criteria incompletely assessed",
        NA_character_
      )
    )
  ) %>%
  ungroup()

# ============================================================
# 16. DEFINE COMPARISON COHORTS
# ============================================================

master <- master %>%
  mutate(

    # Cohort 1:
    # Original TCGA-GBM population.

    Cohort_Legacy_TCGA_GBM =
      TCGA_Project == "GBM",

    # Cohort 2:
    # Conventional curated IDH-WT legacy GBM.

    Cohort_IDH_WT_Legacy_GBM =

      TCGA_Project == "GBM" &

      Curated_IDH_Status == "Wildtype",

    # Cohort 3:
    # Primary retrospective CNS5 GBM cohort.

    Cohort_CNS5_GBM_Supported =

      GBM_CNS5_Classification ==
      "CNS5_GBM_Supported",

    # Cohort 4:
    # Conservative Update 11-informed subset.
    #
    # This deliberately withholds all supported
    # cases with unresolved Update 11 clinical
    # caution flags, including age under 40.
    #
    # It is a study-specific sensitivity cohort.

    Cohort_CNS5_Update11_Conservative =

      Cohort_CNS5_GBM_Supported &

      !Update11_Review_Required,

    # Additional exploratory cohort:
    # Supported plus provisional cases.

    Cohort_CNS5_Expanded =

      GBM_CNS5_Classification %in% c(

        "CNS5_GBM_Supported",

        "CNS5_GBM_Provisional"
      ),

    # Cases recovered from TCGA-LGG.

    Recovered_LGG_Supported =

      TCGA_Project == "LGG" &

      Cohort_CNS5_GBM_Supported,

    Recovered_LGG_Provisional =

      TCGA_Project == "LGG" &

      GBM_CNS5_Classification ==
      "CNS5_GBM_Provisional",

    # Legacy GBM cases with exclusion evidence.

    Legacy_GBM_Excluded =

      TCGA_Project == "GBM" &

      GBM_CNS5_Classification ==
      "Non_GBM",

    # Legacy cases withheld due to uncertainty.

    Legacy_GBM_Unresolved =

      TCGA_Project == "GBM" &

      GBM_CNS5_Classification ==
      "Unresolved"
  )

# ============================================================
# 17. EVIDENCE CONFIDENCE LEVEL
# ============================================================

master <- master %>%
  mutate(

    Classification_Evidence_Level = case_when(

      GBM_CNS5_Classification ==
        "Non_GBM" ~
        "Exclusion_evidence",

      Cohort_CNS5_GBM_Supported &
        is_true(H3_Callability_Confirmed) &
        Any_Supported_Molecular_Criterion ~
        "Molecularly_supported_retrospective",

      Cohort_CNS5_GBM_Supported ~
        "Supported_retrospective_with_limitations",

      GBM_CNS5_Classification ==
        "CNS5_GBM_Provisional" ~
        "Provisional",

      TRUE ~
        "Unresolved"
    )
  )

# ============================================================
# 18. QUALITY CONTROL
# ============================================================

allowed_categories <- c(

  "CNS5_GBM_Supported",

  "CNS5_GBM_Provisional",

  "Non_GBM",

  "Unresolved"
)

stopifnot(

  nrow(master) == nrow(master_original),

  !anyDuplicated(master$Patient_ID),

  !anyNA(master$Patient_ID),

  !anyNA(master$GBM_CNS5_Classification),

  all(
    master$GBM_CNS5_Classification %in%
      allowed_categories
  ),

  identical(
    master$Patient_ID,
    master_original$Patient_ID
  )
)

# Confirm original columns have not changed.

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

# Confirm no defining IDH/H3 mutation is present
# in either supported or expanded GBM cohorts.

stopifnot(

  !any(

    master$Cohort_CNS5_Expanded &

      master$IDH_Defining_Mutation

  ),

  !any(

    master$Cohort_CNS5_Expanded &

      master$H3_Defining_Hotspot

  ),

  !any(

    master$Cohort_CNS5_GBM_Supported &

      master$IDH_Unresolved

  ),

  !any(

    master$Cohort_CNS5_GBM_Supported &

      master$IDH_WT_Provisional

  ),

  !any(

    master$Cohort_CNS5_GBM_Supported &

      master$Chr7_10_Only_Unverified

  ),

  !any(

    master$Cohort_CNS5_Update11_Conservative &

      !master$Cohort_CNS5_GBM_Supported

  )
)

# ============================================================
# 19. CLASSIFICATION SUMMARY
# ============================================================

classification_summary <- master %>%
  count(

    TCGA_Project,

    GBM_CNS5_Classification,

    name = "Patients"

  ) %>%
  group_by(TCGA_Project) %>%
  mutate(

    Percentage = round(

      100 * Patients / sum(Patients),

      2
    )
  ) %>%
  ungroup()

classification_total <- master %>%
  count(

    GBM_CNS5_Classification,

    name = "Patients"

  ) %>%
  mutate(

    Percentage = round(

      100 * Patients / sum(Patients),

      2
    )
  )

stopifnot(

  sum(classification_total$Patients) ==
    nrow(master)
)

# ============================================================
# 20. COHORT COMPARISON
# ============================================================

cohort_columns <- c(

  "Cohort_Legacy_TCGA_GBM",

  "Cohort_IDH_WT_Legacy_GBM",

  "Cohort_CNS5_GBM_Supported",

  "Cohort_CNS5_Update11_Conservative",

  "Cohort_CNS5_Expanded"
)

cohort_names <- c(

  "Legacy TCGA-GBM",

  "IDH-WT legacy GBM",

  "CNS5 GBM supported",

  "CNS5 Update 11 conservative",

  "CNS5 expanded"
)

cohort_summary <- bind_rows(

  lapply(

    seq_along(cohort_columns),

    function(i) {

      selected <- master[
        master[[cohort_columns[i]]],
        ,
        drop = FALSE
      ]

      data.frame(

        Cohort = cohort_names[i],

        Total_Patients = nrow(selected),

        TCGA_GBM = sum(
          selected$TCGA_Project == "GBM"
        ),

        TCGA_LGG = sum(
          selected$TCGA_Project == "LGG"
        )
      )
    }
  )
)

# ============================================================
# 21. CLASSIFICATION ROUTE SUMMARY
# ============================================================

route_summary <- master %>%
  filter(

    GBM_CNS5_Classification %in% c(

      "CNS5_GBM_Supported",

      "CNS5_GBM_Provisional"
    )

  ) %>%
  mutate(

    Classification_Route = ifelse(

      GBM_CNS5_Classification ==
        "CNS5_GBM_Supported",

      Supported_Classification_Route,

      Observed_Classification_Route
    )
  ) %>%
  count(

    TCGA_Project,

    GBM_CNS5_Classification,

    Classification_Route,

    name = "Patients"
  )

# ============================================================
# 22. EXCLUSION AND UNRESOLVED REASONS
# ============================================================

reason_summary <- master %>%
  count(

    TCGA_Project,

    GBM_CNS5_Classification,

    Primary_Classification_Reason,

    name = "Patients"

  ) %>%
  arrange(

    GBM_CNS5_Classification,

    desc(Patients)
  )

# ============================================================
# 23. MOLECULAR CRITERION CONTRIBUTIONS
# ============================================================

feature_summary <- master %>%
  filter(
    Cohort_CNS5_Expanded
  ) %>%
  group_by(

    TCGA_Project,

    GBM_CNS5_Classification

  ) %>%
  summarise(

    Patients = n(),

    Historical_GBM_Proxy = sum(
      Histology_Supports_GBM_Proxy
    ),

    TERT_Promoter_Mutation = sum(
      Criterion_TERT
    ),

    EGFR_Amplification = sum(
      Criterion_EGFR
    ),

    Curated_Chr7_10_Positive = sum(
      Criterion_Chr7_10_Curated
    ),

    Verified_Chr7_10_Positive = sum(
      Criterion_Chr7_10_Verified
    ),

    Any_Supported_Molecular_Feature = sum(
      Any_Supported_Molecular_Criterion
    ),

    .groups = "drop"
  )

# ============================================================
# 24. MOLECULAR FEATURE OVERLAP
# ============================================================

molecular_overlap <- master %>%
  filter(
    Cohort_CNS5_Expanded
  ) %>%
  count(

    TCGA_Project,

    GBM_CNS5_Classification,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    name = "Patients"
  )

# ============================================================
# 25. UPDATE 11 SENSITIVITY SUMMARY
# ============================================================

update11_summary <- master %>%
  filter(
    Cohort_CNS5_GBM_Supported
  ) %>%
  group_by(TCGA_Project) %>%
  summarise(

    Supported_GBM = n(),

    Low_Grade_TERT_Only = sum(
      Update11_Low_Grade_TERT_Only
    ),

    EGFR_Only_Under40 = sum(
      Update11_EGFR_Only_Under40
    ),

    Chr7_10_Only_Under40 = sum(
      Update11_Chr7_10_Only_Under40
    ),

    Young_Adult_Differential = sum(
      Update11_Young_Adult_Differential
    ),

    Update11_Review_Required = sum(
      Update11_Review_Required
    ),

    Conservative_Cohort = sum(
      Cohort_CNS5_Update11_Conservative
    ),

    .groups = "drop"
  )

# ============================================================
# 26. LEGACY GBM RECLASSIFICATION SUMMARY
# ============================================================

legacy_reclassification <- master %>%
  filter(
    TCGA_Project == "GBM"
  ) %>%
  count(

    Curated_IDH_Status,

    GBM_CNS5_Classification,

    name = "Patients"
  )

# ============================================================
# 27. PREPARE COMPACT PATIENT-LEVEL TABLES
# ============================================================

patient_columns <- c(

  "Patient_ID",
  "TCGA_Project",
  "Age_at_Diagnosis",
  "Ceccarelli_Histology",
  "Original_Histological_Grade",
  "cBioPortal_Cancer_Type",

  "Curated_IDH_Status",
  "Reported_IDH_Status",
  "Resolved_IDH_Status",
  "Classification_IDH_Status",
  "Noncanonical_IDH_Variants",

  "Classification_H3_Status",
  "Reviewed_H3_Alteration",
  "All_H3_Reported_Variants",
  "H3_Callability_Confirmed",

  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Chr7_10_Method_Verified",

  "Codeletion_1p19q_Status",

  "Classification_Histology_Evidence",
  "Observed_Classification_Route",
  "Supported_Classification_Route",

  "Positive_GBM_Evidence",
  "Diagnostic_Evidence_Gaps",

  "GBM_CNS5_Classification",
  "Primary_Classification_Reason",
  "Classification_Evidence_Level",

  "Material_Diagnostic_Review",
  "Methylation_Review_Only",

  "Update11_Review_Required",
  "Update11_Review_Reason",

  "Cohort_Legacy_TCGA_GBM",
  "Cohort_IDH_WT_Legacy_GBM",
  "Cohort_CNS5_GBM_Supported",
  "Cohort_CNS5_Update11_Conservative",
  "Cohort_CNS5_Expanded"
)

patient_classification <- master %>%
  select(
    any_of(patient_columns)
  )

supported_cohort <- patient_classification %>%
  filter(
    GBM_CNS5_Classification ==
      "CNS5_GBM_Supported"
  )

provisional_cohort <- patient_classification %>%
  filter(
    GBM_CNS5_Classification ==
      "CNS5_GBM_Provisional"
  )

non_gbm_cohort <- patient_classification %>%
  filter(
    GBM_CNS5_Classification ==
      "Non_GBM"
  )

unresolved_cohort <- patient_classification %>%
  filter(
    GBM_CNS5_Classification ==
      "Unresolved"
  )

conservative_cohort <- patient_classification %>%
  filter(
    Cohort_CNS5_Update11_Conservative
  )

expanded_cohort <- patient_classification %>%
  filter(
    Cohort_CNS5_Expanded
  )

# ============================================================
# 28. TARGETED PATIENT REVIEW TABLES
# ============================================================

recovered_lgg <- patient_classification %>%
  filter(

    TCGA_Project == "LGG",

    Cohort_CNS5_Expanded
  )

legacy_excluded <- patient_classification %>%
  filter(

    TCGA_Project == "GBM",

    GBM_CNS5_Classification == "Non_GBM"
  )

legacy_withheld <- patient_classification %>%
  filter(

    TCGA_Project == "GBM",

    GBM_CNS5_Classification %in% c(

      "Unresolved",

      "CNS5_GBM_Provisional"
    )
  )

update11_review <- patient_classification %>%
  filter(

    Cohort_CNS5_Expanded,

    Update11_Review_Required
  )

methylation_review <- patient_classification %>%
  filter(

    Cohort_CNS5_Expanded,

    Methylation_Review_Only
  )

chr7_10_review <- master %>%
  filter(

    Chr7_10_Only_Unverified,

    !IDH_Defining_Mutation,

    !H3_Defining_Hotspot

  ) %>%
  select(
    any_of(patient_columns)
  )

# ============================================================
# 29. CLASSIFICATION RULE DOCUMENTATION
# ============================================================

classification_rules <- data.frame(

  Rule = c(

    "R01",
    "R02",
    "R03",
    "R04",
    "R05",
    "R06",
    "R07",
    "R08",
    "R09",
    "R10",
    "R11",
    "R12",
    "R13",
    "R14"
  ),

  Evidence = c(

    "Documented IDH mutation",

    "Reviewed defining H3 hotspot",

    "Unknown or conflicting IDH evidence",

    "Secondary IDH wildtype annotation",

    "H3 sequencing without reported hotspot",

    "Missing H3 evidence",

    "Other H3 variant",

    "Historical GBM histology",

    "TERT promoter mutation",

    "EGFR amplification",

    "Unverified combined chromosome 7/10",

    "Alternative diagnosis indicators",

    "G-CIMP and transcriptional subtype",

    "cIMPACT-NOW Update 11"
  ),

  Decision = c(

    "Exclude from GBM",

    "Exclude from GBM",

    "Retain as unresolved",

    "Provisional pending source verification",

    "Supports retrospective inclusion; not confirmed wildtype",

    "Provisional if other GBM evidence exists",

    "Not automatic exclusion; retain review flag",

    "Retrospective histological proxy",

    "Qualifying molecular evidence",

    "Qualifying high-level copy number evidence",

    "Cannot alone establish supported GBM",

    "Review rather than automatic alternative diagnosis",

    "Not used to infer IDH or determine primary eligibility",

    "Separate conservative sensitivity subset"
  )
)

# ============================================================
# 30. QUALITY CONTROL SUMMARY
# ============================================================

qc_summary <- data.frame(

  Metric = c(

    "Total_patients",

    "Unique_patient_IDs",

    "Duplicate_patient_IDs",

    "Original_columns_preserved",

    "Patients_classified",

    "CNS5_GBM_supported",

    "CNS5_GBM_provisional",

    "Non_GBM",

    "Unresolved",

    "CNS5_expanded",

    "Update11_conservative",

    "Supported_LGG_recovered",

    "Provisional_LGG_recovered",

    "Legacy_GBM_excluded",

    "Legacy_GBM_unresolved",

    "Defining_H3_hotspot_patients",

    "Supported_cases_with_IDH_mutation",

    "Supported_cases_with_H3_hotspot",

    "Supported_cases_with_pending_IDH",

    "Supported_cases_with_unverified_Chr7_10_only",

    "Supported_cases_with_confirmed_H3_callability"
  ),

  Count = c(

    nrow(master),

    n_distinct(master$Patient_ID),

    sum(duplicated(master$Patient_ID)),

    as.integer(original_columns_preserved),

    sum(!is.na(master$GBM_CNS5_Classification)),

    nrow(supported_cohort),

    nrow(provisional_cohort),

    nrow(non_gbm_cohort),

    nrow(unresolved_cohort),

    nrow(expanded_cohort),

    nrow(conservative_cohort),

    sum(master$Recovered_LGG_Supported),

    sum(master$Recovered_LGG_Provisional),

    sum(master$Legacy_GBM_Excluded),

    sum(master$Legacy_GBM_Unresolved),

    sum(master$H3_Defining_Hotspot),

    sum(
      master$Cohort_CNS5_GBM_Supported &
        master$IDH_Defining_Mutation
    ),

    sum(
      master$Cohort_CNS5_GBM_Supported &
        master$H3_Defining_Hotspot
    ),

    sum(
      master$Cohort_CNS5_GBM_Supported &
        master$IDH_WT_Provisional
    ),

    sum(
      master$Cohort_CNS5_GBM_Supported &
        master$Chr7_10_Only_Unverified
    ),

    sum(
      master$Cohort_CNS5_GBM_Supported &
        is_true(master$H3_Callability_Confirmed)
    )
  )
)

# ============================================================
# 31. EXPORT COMPLETE CLASSIFIED MASTER DATASET
# ============================================================

write.csv(

  master,

  file.path(
    output_dir,
    "GBM_CNS5_Classified_Master.csv"
  ),

  row.names = FALSE,

  na = ""
)

saveRDS(

  master,

  file.path(
    output_dir,
    "GBM_CNS5_Classified_Master.rds"
  )
)

# ============================================================
# 32. EXPORT COHORT PATIENT LISTS
# ============================================================

cohort_tables <- list(

  GBM_CNS5_Supported =
    supported_cohort,

  GBM_CNS5_Provisional =
    provisional_cohort,

  Non_GBM_Patients =
    non_gbm_cohort,

  Unresolved_Patients =
    unresolved_cohort,

  GBM_CNS5_Update11_Conservative =
    conservative_cohort,

  GBM_CNS5_Expanded =
    expanded_cohort
)

for (table_name in names(cohort_tables)) {

  write.csv(

    cohort_tables[[table_name]],

    file.path(
      output_dir,
      paste0(table_name, ".csv")
    ),

    row.names = FALSE,

    na = ""
  )
}

# Export simple patient identifier lists for
# subsequent RNA-seq and other omics analyses.

for (table_name in names(cohort_tables)) {

  patient_ids <- cohort_tables[[table_name]] %>%
    select(Patient_ID)

  write.csv(

    patient_ids,

    file.path(

      output_dir,

      paste0(
        table_name,
        "_Patient_IDs.csv"
      )
    ),

    row.names = FALSE
  )
}

# ============================================================
# 33. EXPORT ALL FOUR COMPARISON COHORTS
# ============================================================

for (i in seq_along(cohort_columns)) {

  selected <- master[
    master[[cohort_columns[i]]],
    ,
    drop = FALSE
  ]

  write.csv(

    selected,

    file.path(

      output_dir,

      paste0(
        cohort_columns[i],
        "_Full_Data.csv"
      )
    ),

    row.names = FALSE,

    na = ""
  )

  write.csv(

    selected %>%
      select(Patient_ID),

    file.path(

      output_dir,

      paste0(
        cohort_columns[i],
        "_Patient_IDs.csv"
      )
    ),

    row.names = FALSE
  )
}

# ============================================================
# 34. PREPARE CONSOLIDATED REPORT
# ============================================================

report_tables <- list(

  QC_Summary =
    qc_summary,

  Classification_Total =
    classification_total,

  Classification_By_Project =
    classification_summary,

  Cohort_Comparison =
    cohort_summary,

  Classification_Routes =
    route_summary,

  Classification_Reasons =
    reason_summary,

  Molecular_Features =
    feature_summary,

  Molecular_Overlap =
    molecular_overlap,

  Update11_Summary =
    update11_summary,

  Legacy_Reclassification =
    legacy_reclassification,

  Supported_GBM =
    supported_cohort,

  Provisional_GBM =
    provisional_cohort,

  Non_GBM =
    non_gbm_cohort,

  Unresolved =
    unresolved_cohort,

  Update11_Conservative =
    conservative_cohort,

  Recovered_LGG =
    recovered_lgg,

  Legacy_GBM_Excluded =
    legacy_excluded,

  Legacy_GBM_Withheld =
    legacy_withheld,

  H3_Hotspot_Adjudication =
    hotspot_qc,

  Chr7_10_Review =
    chr7_10_review,

  Update11_Review =
    update11_review,

  Methylation_Review_Only =
    methylation_review,

  Classification_Rules =
    classification_rules,

  Patient_Classification =
    patient_classification
)

# ============================================================
# 35. EXPORT SUMMARY CSV FILES
# ============================================================

for (table_name in names(report_tables)) {

  write.csv(

    report_tables[[table_name]],

    file.path(

      output_dir,

      paste0(
        table_name,
        ".csv"
      )
    ),

    row.names = FALSE,

    na = ""
  )
}

saveRDS(

  report_tables,

  file.path(

    output_dir,

    "GBM_CNS5_Classification_Tables.rds"
  )
)

# ============================================================
# 36. GENERATE EXCEL CLASSIFICATION WORKBOOK
# ============================================================

output_workbook <- file.path(

  output_dir,

  "04_GBM_CNS5_Classification.xlsx"
)

wb <- createWorkbook()

header_style <- createStyle(

  fontColour = "#FFFFFF",

  fgFill = "#203864",

  textDecoration = "bold",

  wrapText = TRUE,

  valign = "center"
)

supported_style <- createStyle(
  fgFill = "#E2F0D9"
)

provisional_style <- createStyle(
  fgFill = "#FFF2CC"
)

excluded_style <- createStyle(
  fgFill = "#FCE4D6"
)

unresolved_style <- createStyle(
  fgFill = "#E7E6E6"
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

  # Colour the final classification cells.

  classification_column <- which(

    names(tab) ==
      "GBM_CNS5_Classification"
  )

  if (

    length(classification_column) == 1 &&

    nrow(tab) > 0

  ) {

    styles <- list(

      CNS5_GBM_Supported =
        supported_style,

      CNS5_GBM_Provisional =
        provisional_style,

      Non_GBM =
        excluded_style,

      Unresolved =
        unresolved_style
    )

    for (category in names(styles)) {

      matching_rows <- which(

        tab$GBM_CNS5_Classification ==
          category

      ) + 1

      if (length(matching_rows) > 0) {

        addStyle(

          wb,

          table_name,

          style = styles[[category]],

          rows = matching_rows,

          cols = classification_column,

          gridExpand = TRUE,

          stack = TRUE
        )
      }
    }
  }
}

saveWorkbook(

  wb,

  output_workbook,

  overwrite = TRUE
)

# ============================================================
# 37. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")

cat("       GBM-CNS5 CLASSIFICATION REPORT\n")

cat("============================================\n")

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nOVERALL CLASSIFICATION\n\n")

print(
  as.data.frame(classification_total),
  row.names = FALSE
)

cat("\nCLASSIFICATION BY TCGA PROJECT\n\n")

print(
  as.data.frame(classification_summary),
  row.names = FALSE
)

cat("\nCOMPARISON COHORTS\n\n")

print(
  cohort_summary,
  row.names = FALSE
)

cat("\nCLASSIFICATION ROUTES\n\n")

print(
  as.data.frame(route_summary),
  row.names = FALSE
)

cat("\nUPDATE 11 SENSITIVITY SUMMARY\n\n")

print(
  as.data.frame(update11_summary),
  row.names = FALSE
)

cat("\nOUTPUT WORKBOOK:\n")

cat(output_workbook, "\n")

cat("\nIMPORTANT:\n")

cat(
  "Classification is a retrospective research",
  "assignment, not a new clinical diagnosis.\n"
)

cat(
  "No G-CIMP or transcriptional subtype",
  "inference of IDH status.\n"
)

cat(
  "Missing evidence has not been converted",
  "to negative or wildtype.\n"
)

cat(
  "Historical GBM diagnosis is retained",
  "as a histological proxy.\n"
)

cat(
  "H3 sequencing participation does not",
  "establish complete locus-specific callability.\n"
)

cat(
  "Unverified chromosome 7/10 evidence",
  "cannot alone establish supported GBM.\n"
)

cat(
  "Update 11 sensitivity assessment",
  "is separate from the primary classification.\n"
)

cat(
  "Original Step 3C data remain unchanged.\n"
)

cat(
  "\nGBM-CNS5 CLASSIFICATION",
  "COMPLETED SUCCESSFULLY\n"
)

cat("============================================\n")
