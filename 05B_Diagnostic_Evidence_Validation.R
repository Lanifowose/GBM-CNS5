
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 05B_Diagnostic_Evidence_Validation.R
#
# PURPOSE:
# Independently audit the supported GBM cohort against
# our operational WHO CNS5 (2021) classification criteria.
#
# SCOPE:
# - 387 supported GBM patients
# - 357 conservative GBM patients
# - Historical histological evidence
# - Molecular diagnostic evidence
# - GDC population membership
# - Update 11 sensitivity rules
#
# NO NEW PATIENT CLASSIFICATION
# NO PROVISIONAL PATIENT PROMOTION
# NO ADDITIONAL H3 CALLABILITY INVESTIGATION
# NO ADDITIONAL GDC CASE INVESTIGATION
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(tidyr)
library(openxlsx)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

evidence_file <- paste0(
  "03_Molecular_Evidence/",
  "Targeted_Evidence_Resolution/",
  "GBM_CNS5_Updated_Molecular_Evidence.rds"
)

classification_file <- paste0(
  "04_Classification/",
  "GBM_CNS5_Classified_Master.rds"
)

gdc_file <- paste0(
  "01_Raw_Data/GDC_Case_Inventory/",
  "GDC_TCGA_GBM_LGG_Case_Inventory.rds"
)

output_dir <- "05_Validation/Diagnostic_Evidence"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(
  file.exists(evidence_file),
  file.exists(classification_file),
  file.exists(gdc_file)
)

evidence <- readRDS(evidence_file)

classified <- readRDS(classification_file)

gdc <- readRDS(gdc_file)

# ============================================================
# 2. HELPER FUNCTIONS
# ============================================================

yes <- function(x) {
  !is.na(x) & x == TRUE
}

clean_text <- function(x) {

  x <- tolower(
    trimws(as.character(x))
  )

  x[
    x %in% c(
      "", "na", "n/a", "unknown",
      "null", "not available"
    )
  ] <- NA_character_

  x
}

equal_to <- function(x, value) {
  !is.na(x) & x == value
}

# ============================================================
# 3. INITIAL QUALITY CONTROL
# ============================================================

stopifnot(

  nrow(evidence) == 1122,

  nrow(classified) == 1122,

  !anyDuplicated(evidence$Patient_ID),

  !anyDuplicated(classified$Patient_ID),

  !anyDuplicated(gdc$Patient_ID),

  setequal(
    evidence$Patient_ID,
    classified$Patient_ID
  )
)

# Confirm Step 3C evidence was preserved during
# Step 4 classification.

original_columns_preserved <- all(

  vapply(

    names(evidence),

    function(column) {

      if (!column %in% names(classified)) {
        return(FALSE)
      }

      index <- match(
        evidence$Patient_ID,
        classified$Patient_ID
      )

      identical(
        evidence[[column]],
        classified[[column]][index]
      )
    },

    logical(1)
  )
)

stopifnot(original_columns_preserved)

# ============================================================
# 4. EXTRACT EXISTING SUPPORTED GBM COHORT
# ============================================================

supported_ids <- classified %>%
  filter(
    yes(Cohort_CNS5_GBM_Supported)
  ) %>%
  pull(Patient_ID)

conservative_ids <- classified %>%
  filter(
    yes(Cohort_CNS5_Update11_Conservative)
  ) %>%
  pull(Patient_ID)

stopifnot(

  length(supported_ids) == 387,

  length(conservative_ids) == 357,

  all(
    conservative_ids %in% supported_ids
  )
)

# Use underlying Step 3C evidence rather than
# Step 4 derived diagnostic eligibility variables.

audit <- evidence %>%
  filter(
    Patient_ID %in% supported_ids
  )

stopifnot(nrow(audit) == 387)

# Retain selected Step 4 assignments for comparison.

original_assignments <- classified %>%
  filter(
    Patient_ID %in% supported_ids
  ) %>%
  select(

    Patient_ID,

    GBM_CNS5_Classification,

    Supported_Classification_Route,

    Cohort_CNS5_GBM_Supported,

    Cohort_CNS5_Update11_Conservative,

    Update11_Review_Required,

    Update11_Review_Reason,

    Update11_Sole_Marker_Incomplete
  )

audit <- audit %>%
  left_join(
    original_assignments,
    by = "Patient_ID"
  )

# ============================================================
# 5. INDEPENDENT IDH EVIDENCE AUDIT
# ============================================================

audit <- audit %>%
  mutate(

    Audit_IDH_Curated_WT =
      equal_to(
        Curated_IDH_Status,
        "Wildtype"
      ),

    Audit_IDH_Resolved_WT =
      equal_to(
        Resolved_IDH_Status,
        "Wildtype"
      ),

    Audit_IDH_Hotspot_Detected =
      yes(IDH_Hotspot_Candidate),

    Audit_IDH_Conflict =

      yes(Additional_IDH_Conflict) |

      yes(Additional_IDH_Hotspot_Conflict) |

      yes(Additional_IDH_Project_Mismatch),

    Audit_IDH_Variant_Review =
      yes(Noncanonical_IDH_Review_Flag),

    Audit_IDH_Pending_Verification =
      yes(New_IDH_Verification_Required),

    Audit_IDH_Pass =

      Audit_IDH_Curated_WT &

      Audit_IDH_Resolved_WT &

      !Audit_IDH_Hotspot_Detected &

      !Audit_IDH_Conflict &

      !Audit_IDH_Variant_Review &

      !Audit_IDH_Pending_Verification
  )

# ============================================================
# 6. INDEPENDENT H3 EVIDENCE AUDIT
# ============================================================

# Operational requirement:
# Available primary tumour sequencing with no reported
# defining H3 hotspot mutation.
#
# No additional locus-specific callability requirement
# is introduced.
#
# Sequencing-supported absence of reported hotspots
# is not described as laboratory-confirmed wildtype.

audit <- audit %>%
  mutate(

    Audit_H3_Sequencing_Available =
      yes(Primary_Sequencing_Available),

    Audit_H3_Defining_Hotspot =
      equal_to(

        H3_Diagnostic_Status,

        "Diagnostic_hotspot_detected"
      ),

    Audit_H3_No_Hotspot_Reported =
      equal_to(

        H3_Diagnostic_Status,

        "Sequenced_no_hotspot_reported"
      ),

    Audit_H3_Pass =

      Audit_H3_Sequencing_Available &

      Audit_H3_No_Hotspot_Reported &

      !Audit_H3_Defining_Hotspot,

    Audit_H3_Callability_Documented =
      yes(H3_Callability_Confirmed)
  )

# ============================================================
# 7. HISTOLOGICAL EVIDENCE AUDIT
# ============================================================

audit <- audit %>%
  mutate(

    Audit_Ceccarelli_Histology =
      clean_text(Ceccarelli_Histology),

    Audit_cBioPortal_Histology =
      clean_text(cBioPortal_Cancer_Type),

    Audit_Ceccarelli_GBM =

      Audit_Ceccarelli_Histology %in% c(

        "glioblastoma",

        "glioblastoma multiforme"
      ),

    Audit_cBioPortal_GBM =

      Audit_cBioPortal_Histology %in% c(

        "glioblastoma",

        "glioblastoma multiforme"
      ),

    Audit_Histology_Conflict =

      (

        Audit_Ceccarelli_GBM &

          !is.na(Audit_cBioPortal_Histology) &

          !Audit_cBioPortal_GBM

      ) |

      (

        equal_to(Histological_GBM, "No") &

          Audit_cBioPortal_GBM

      ),

    Audit_Historical_GBM_Proxy =

      (

        Audit_Ceccarelli_GBM |

          Audit_cBioPortal_GBM

      ) &

      !Audit_Histology_Conflict,

    Audit_Astrocytic_Context =

      Audit_Ceccarelli_GBM |

      Audit_Ceccarelli_Histology %in% c(

        "astrocytoma",

        "oligoastrocytoma"
      ) |

      (

        is.na(Audit_Ceccarelli_Histology) &

          Audit_cBioPortal_Histology %in% c(

            "glioblastoma",

            "glioblastoma multiforme",

            "astrocytoma",

            "oligoastrocytoma"
          )
      ),

    Audit_Historical_Oligodendroglioma =

      Audit_Ceccarelli_Histology %in%
      "oligodendroglioma" |

      Audit_cBioPortal_Histology %in%
      "oligodendroglioma",

    Audit_Histology_Source = case_when(

      Audit_Ceccarelli_GBM &
        Audit_cBioPortal_GBM ~
        "Ceccarelli_and_cBioPortal",

      Audit_Ceccarelli_GBM ~
        "Ceccarelli",

      Audit_cBioPortal_GBM ~
        "cBioPortal",

      TRUE ~
        "No_historical_GBM_proxy"
    )
  )

# ============================================================
# 8. MOLECULAR GBM EVIDENCE AUDIT
# ============================================================

audit <- audit %>%
  mutate(

    Audit_TERT_Positive =
      equal_to(
        TERT_Promoter_Status,
        "Mutant"
      ),

    Audit_EGFR_Positive =
      equal_to(
        EGFR_Amplification_Status,
        "Amplified"
      ),

    Audit_Chr7_10_Curated_Positive =
      equal_to(
        Chr7_10_Curated_Status,
        "Positive"
      ),

    Audit_Chr7_10_Verified_Positive =

      Audit_Chr7_10_Curated_Positive &

      yes(Chr7_10_Method_Verified),

    Audit_Accepted_Molecular_Count =

      as.integer(Audit_TERT_Positive) +

      as.integer(Audit_EGFR_Positive) +

      as.integer(Audit_Chr7_10_Verified_Positive),

    Audit_Observed_Molecular_Count =

      as.integer(Audit_TERT_Positive) +

      as.integer(Audit_EGFR_Positive) +

      as.integer(Audit_Chr7_10_Curated_Positive),

    Audit_Molecular_Criterion_Pass =

      Audit_Accepted_Molecular_Count >= 1,

    Audit_GBM_Defining_Feature_Pass =

      Audit_Historical_GBM_Proxy |

      Audit_Molecular_Criterion_Pass
  )

# ============================================================
# 9. ADULT CLINICAL CONTEXT AND CONFLICT AUDIT
# ============================================================

audit <- audit %>%
  mutate(

    Audit_Adult_Context =

      !is.na(Age_at_Diagnosis) &

      Age_at_Diagnosis >= 18,

    Audit_Age_Conflict =
      yes(Age_Discordance),

    Audit_Codeletion_Conflict =
      equal_to(
        Codeletion_1p19q_Status,
        "Codeleted"
      ),

    Audit_BRAF_V600E_Review =
      clean_text(BRAF_V600E_Raw) %in%
      "mutant",

    Audit_BRAF_Fusion_Review =
      clean_text(BRAF_Fusion_Raw) %in%
      "fusion",

    Audit_Material_Conflict =

      Audit_Histology_Conflict |

      Audit_Historical_Oligodendroglioma |

      Audit_Codeletion_Conflict |

      Audit_BRAF_V600E_Review |

      Audit_BRAF_Fusion_Review |

      Audit_Age_Conflict,

    Audit_Alternative_Methylation_Flag =

      yes(PA_Like_Methylation_Flag) |

      yes(IDH_Methylation_Review_Flag)
  )

# Alternative methylation flags are reported separately.
# They are NOT used to infer IDH status.
# They do not automatically establish another diagnosis.

# ============================================================
# 10. INDEPENDENT RECONSTRUCTION OF DIAGNOSTIC ROUTE
# ============================================================

audit <- audit %>%
  mutate(

    Audit_Diagnostic_Route = case_when(

      Audit_Historical_GBM_Proxy &
        Audit_Molecular_Criterion_Pass ~
        "Combined",

      Audit_Historical_GBM_Proxy ~
        "Histological",

      Audit_Molecular_Criterion_Pass ~
        "Molecular",

      TRUE ~
        "Unresolved"
    ),

    Audit_Route_Agreement =

      Audit_Diagnostic_Route ==
      Supported_Classification_Route
  )

# ============================================================
# 11. OVERALL WHO CNS5 OPERATIONAL VALIDATION
# ============================================================

audit <- audit %>%
  mutate(

    Audit_WHO_CNS5_Pass =

      Audit_IDH_Pass &

      Audit_H3_Pass &

      Audit_Astrocytic_Context &

      Audit_Adult_Context &

      Audit_GBM_Defining_Feature_Pass &

      !Audit_Material_Conflict,

    Audit_Validation_Status = case_when(

      !Audit_WHO_CNS5_Pass ~
        "Operational_criteria_failure",

      !Audit_Route_Agreement ~
        "Diagnostic_route_disagreement",

      Audit_Alternative_Methylation_Flag ~
        "Operational_pass_with_alternative_review_flag",

      TRUE ~
        "Operational_criteria_pass"
    )
  )

# ============================================================
# 12. GDC PATIENT MEMBERSHIP VALIDATION
# ============================================================

gdc_membership <- gdc %>%
  select(

    Patient_ID,

    GDC_Case_ID,

    GDC_Project,

    GDC_Disease_Type
  )

audit <- audit %>%
  left_join(

    gdc_membership,

    by = "Patient_ID"

  ) %>%
  mutate(

    Audit_GDC_Present =
      !is.na(GDC_Case_ID),

    Audit_GDC_Project_Agreement =

      equal_to(

        GDC_Project,

        paste0("TCGA-", TCGA_Project)
      ),

    Audit_GDC_Glioma_Disease_Type =
      clean_text(GDC_Disease_Type) %in%
      "gliomas",

    Audit_GDC_Pass =

      Audit_GDC_Present &

      Audit_GDC_Project_Agreement
  )

# ============================================================
# 13. AUDIT EXISTING UPDATE 11 SENSITIVITY RULES
# ============================================================

# Reconstruct the original Step 4 conservative rules.
#
# The original sensitivity subset is retained.
# It is not an independent WHO CNS5 classification.
#
# Age under 40 is a study-specific conservative caution,
# not an absolute diagnostic exclusion.

audit <- audit %>%
  mutate(

    Audit_Update11_Molecular_Route =

      !Audit_Historical_GBM_Proxy &

      Audit_Observed_Molecular_Count >= 1,

    Audit_Update11_Under40 =

      !is.na(Age_at_Diagnosis) &

      Age_at_Diagnosis < 40,

    Audit_Update11_TERT_Only =

      Audit_Update11_Molecular_Route &

      Original_Histological_Grade %in% c(2, 3) &

      Audit_TERT_Positive &

      !Audit_EGFR_Positive &

      !Audit_Chr7_10_Verified_Positive,

    Audit_Update11_EGFR_Only =

      Audit_Update11_Molecular_Route &

      Audit_Update11_Under40 &

      Audit_EGFR_Positive &

      !Audit_TERT_Positive &

      !Audit_Chr7_10_Verified_Positive,

    Audit_Update11_Chr7_10_Only =

      Audit_Update11_Molecular_Route &

      Audit_Update11_Under40 &

      Audit_Chr7_10_Curated_Positive &

      !Audit_TERT_Positive &

      !Audit_EGFR_Positive,

    Audit_Update11_Young_Adult_Differential =

      Audit_Update11_Under40 &

      Audit_GBM_Defining_Feature_Pass,

    Audit_Update11_TERT_Grade_Unknown =

      Audit_Update11_Molecular_Route &

      Audit_TERT_Positive &

      !Audit_EGFR_Positive &

      !Audit_Chr7_10_Verified_Positive &

      is.na(Original_Histological_Grade),

    Audit_Update11_Age_Unknown =
      is.na(Age_at_Diagnosis),

    Audit_Update11_Caution =

      Audit_Update11_TERT_Only |

      Audit_Update11_EGFR_Only |

      Audit_Update11_Chr7_10_Only |

      Audit_Update11_Young_Adult_Differential |

      Audit_Update11_TERT_Grade_Unknown |

      Audit_Update11_Age_Unknown,

    Audit_Conservative_Membership =

      Audit_WHO_CNS5_Pass &

      !Audit_Update11_Caution,

    Audit_Conservative_Agreement =

      Audit_Conservative_Membership ==
      Cohort_CNS5_Update11_Conservative
  )

# ============================================================
# 14. DISTINGUISH SOLE VERIFIED AND SOLE OBSERVED MARKERS
# ============================================================

# This is an audit of evidence interpretation.
# It does not alter existing conservative membership.
#
# Absence of another reported positive marker does
# not establish that the marker is biologically absent.

audit <- audit %>%
  mutate(

    Audit_TERT_Unknown =
      !TERT_Promoter_Status %in% c(

        "Mutant",

        "Wildtype"
      ),

    Audit_EGFR_Unknown =
      !EGFR_Amplification_Status %in% c(

        "Amplified",

        "Not_amplified"
      ),

    Audit_Chr7_10_Unknown =
      !Chr7_10_Curated_Status %in% c(

        "Positive",

        "Negative"
      ),

    Audit_Sole_Accepted_Molecular_Marker =

      Audit_Update11_Molecular_Route &

      Audit_Accepted_Molecular_Count == 1,

    Audit_Sole_Observed_Molecular_Marker =

      Audit_Update11_Molecular_Route &

      Audit_Observed_Molecular_Count == 1,

    Audit_Additional_Markers_Incomplete =

      Audit_Update11_Molecular_Route &

      (

        Audit_TERT_Unknown |

          Audit_EGFR_Unknown |

          Audit_Chr7_10_Unknown |

          !yes(Chr7_10_Method_Verified)

      ),

    Audit_Sole_Marker_Interpretation =
      case_when(

        Audit_Historical_GBM_Proxy ~
          "Historical_GBM_evidence_available",

        Audit_Observed_Molecular_Count > 1 ~
          "Multiple_observed_positive_markers",

        Audit_Sole_Observed_Molecular_Marker &
          Audit_Additional_Markers_Incomplete ~
          "One_observed_marker_other_evidence_incomplete",

        Audit_Sole_Observed_Molecular_Marker ~
          "One_observed_marker_complete_assessment",

        TRUE ~
          "Other"
      )
  )

# ============================================================
# 15. CONSERVATIVE RULE INTERPRETATION
# ============================================================

# Incomplete assessment of additional molecular
# markers is retained as an informational limitation.
#
# WHO CNS5 requires at least one qualifying feature.
# Missing additional markers do not invalidate an
# otherwise accepted defining molecular feature.
#
# This flag does not automatically exclude patients
# from the existing conservative sensitivity cohort.

audit <- audit %>%
  mutate(

    Audit_Incomplete_Markers_Only =

      Audit_Sole_Accepted_Molecular_Marker &

      Audit_Additional_Markers_Incomplete &

      !Audit_Update11_Caution
  )

# ============================================================
# 16. CORE DIAGNOSTIC VALIDATION SUMMARY
# ============================================================

criteria_summary <- data.frame(

  Criterion = c(

    "Documented curated IDH wildtype",

    "Resolved IDH wildtype",

    "No defining IDH hotspot reported",

    "No unresolved IDH conflict",

    "IDH operational requirement",

    "Primary tumour sequencing available",

    "No defining H3 hotspot reported",

    "H3 operational requirement",

    "Compatible astrocytic histology",

    "Adult clinical context",

    "At least one accepted GBM defining feature",

    "No material diagnostic conflict under existing rules",

    "Overall WHO CNS5 operational requirements",

    "Diagnostic route agreement",

    "GDC membership and project agreement"
  ),

  Passed = c(

    sum(audit$Audit_IDH_Curated_WT),

    sum(audit$Audit_IDH_Resolved_WT),

    sum(!audit$Audit_IDH_Hotspot_Detected),

    sum(!audit$Audit_IDH_Conflict),

    sum(audit$Audit_IDH_Pass),

    sum(audit$Audit_H3_Sequencing_Available),

    sum(audit$Audit_H3_No_Hotspot_Reported),

    sum(audit$Audit_H3_Pass),

    sum(audit$Audit_Astrocytic_Context),

    sum(audit$Audit_Adult_Context),

    sum(audit$Audit_GBM_Defining_Feature_Pass),

    sum(!audit$Audit_Material_Conflict),

    sum(audit$Audit_WHO_CNS5_Pass),

    sum(audit$Audit_Route_Agreement),

    sum(audit$Audit_GDC_Pass)
  )
) %>%
  mutate(

    Total = nrow(audit),

    Failed = Total - Passed,

    Pass_Percentage = round(

      100 * Passed / Total,

      2
    ),

    Result = ifelse(

      Failed == 0,

      "PASS",

      "REVIEW_REQUIRED"
    )
  )

# ============================================================
# 17. DIAGNOSTIC ROUTE SUMMARY
# ============================================================

route_summary <- audit %>%
  group_by(

    TCGA_Project,

    Audit_Diagnostic_Route

  ) %>%
  summarise(

    Patients = n(),

    IDH_Passed = sum(
      Audit_IDH_Pass
    ),

    H3_Passed = sum(
      Audit_H3_Pass
    ),

    Overall_Passed = sum(
      Audit_WHO_CNS5_Pass
    ),

    .groups = "drop"
  )

route_totals <- audit %>%
  group_by(
    Audit_Diagnostic_Route
  ) %>%
  summarise(

    Patients = n(),

    Percentage = round(

      100 * n() / nrow(audit),

      2
    ),

    IDH_Passed = sum(
      Audit_IDH_Pass
    ),

    H3_Passed = sum(
      Audit_H3_Pass
    ),

    Overall_Passed = sum(
      Audit_WHO_CNS5_Pass
    ),

    .groups = "drop"
  )

# ============================================================
# 18. HISTOLOGICAL PROXY VALIDATION
# ============================================================

histology_summary <- audit %>%
  filter(
    Audit_Historical_GBM_Proxy
  ) %>%
  count(

    Audit_Diagnostic_Route,

    Audit_Histology_Source,

    name = "Patients"
  )

historical_route_patients <- audit %>%
  filter(

    Audit_Diagnostic_Route ==
      "Histological"
  ) %>%
  select(

    Patient_ID,

    TCGA_Project,

    Curated_IDH_Status,

    H3_Diagnostic_Status,

    Ceccarelli_Histology,

    Original_Histological_Grade,

    cBioPortal_Cancer_Type,

    Audit_Histology_Source,

    Audit_IDH_Pass,

    Audit_H3_Pass,

    Audit_Historical_GBM_Proxy,

    Audit_WHO_CNS5_Pass
  )

# ============================================================
# 19. MOLECULAR EVIDENCE AVAILABILITY
# ============================================================

# Missing annotations are kept separate from
# observed negative results.

molecular_summary <- bind_rows(

  data.frame(

    Marker = "TERT promoter",

    Positive = sum(
      audit$Audit_TERT_Positive
    ),

    Negative = sum(
      audit$TERT_Promoter_Status %in%
        "Wildtype"
    ),

    Unknown = sum(
      audit$Audit_TERT_Unknown
    )
  ),

  data.frame(

    Marker = "EGFR amplification",

    Positive = sum(
      audit$Audit_EGFR_Positive
    ),

    Negative = sum(
      audit$EGFR_Amplification_Status %in%
        "Not_amplified"
    ),

    Unknown = sum(
      audit$Audit_EGFR_Unknown
    )
  ),

  data.frame(

    Marker = "Curated chromosome +7/-10",

    Positive = sum(
      audit$Audit_Chr7_10_Curated_Positive
    ),

    Negative = sum(
      audit$Chr7_10_Curated_Status %in%
        "Negative"
    ),

    Unknown = sum(
      audit$Audit_Chr7_10_Unknown
    )
  )

) %>%
  mutate(

    Total = Positive + Negative + Unknown,

    Available = Positive + Negative,

    Positive_Among_Available_Percent =
      ifelse(

        Available > 0,

        round(
          100 * Positive / Available,
          2
        ),

        NA_real_
      )
  )

stopifnot(
  all(molecular_summary$Total == nrow(audit))
)

# ============================================================
# 20. VALIDATE MOLECULARLY DEFINED LGG RECOVERIES
# ============================================================

recovered_lgg <- audit %>%
  filter(
    TCGA_Project == "LGG"
  )

lgg_summary <- recovered_lgg %>%
  summarise(

    Patients = n(),

    IDH_Pass = sum(
      Audit_IDH_Pass
    ),

    H3_Pass = sum(
      Audit_H3_Pass
    ),

    TERT_Positive = sum(
      Audit_TERT_Positive
    ),

    EGFR_Positive = sum(
      Audit_EGFR_Positive
    ),

    Curated_Chr7_10_Positive = sum(
      Audit_Chr7_10_Curated_Positive
    ),

    Accepted_Molecular_Feature = sum(
      Audit_Molecular_Criterion_Pass
    ),

    Overall_Passed = sum(
      Audit_WHO_CNS5_Pass
    )
  )

lgg_molecular_overlap <- recovered_lgg %>%
  count(

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    name = "Patients"
  )

# ============================================================
# 21. CONSERVATIVE COHORT VALIDATION SUMMARY
# ============================================================

conservative_summary <- audit %>%
  group_by(
    TCGA_Project
  ) %>%
  summarise(

    Supported_GBM = n(),

    Original_Conservative = sum(
      Cohort_CNS5_Update11_Conservative
    ),

    Reconstructed_Conservative = sum(
      Audit_Conservative_Membership
    ),

    Membership_Agreement = sum(
      Audit_Conservative_Agreement
    ),

    Membership_Disagreement = sum(
      !Audit_Conservative_Agreement
    ),

    TERT_Only_Low_Grade_Caution = sum(
      Audit_Update11_TERT_Only
    ),

    EGFR_Only_Under40_Caution = sum(
      Audit_Update11_EGFR_Only
    ),

    Chr7_10_Only_Under40_Caution = sum(
      Audit_Update11_Chr7_10_Only
    ),

    Young_Adult_Differential_Caution = sum(
      Audit_Update11_Young_Adult_Differential
    ),

    Incomplete_Markers_Informational = sum(
      Audit_Incomplete_Markers_Only
    ),

    Unique_Withheld = sum(
      !Audit_Conservative_Membership
    ),

    .groups = "drop"
  )

# ============================================================
# 22. WITHHELD CONSERVATIVE PATIENTS
# ============================================================

conservative_withheld <- audit %>%
  filter(
    !Cohort_CNS5_Update11_Conservative
  ) %>%
  select(

    Patient_ID,

    TCGA_Project,

    Age_at_Diagnosis,

    Original_Histological_Grade,

    Audit_Diagnostic_Route,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    Audit_Accepted_Molecular_Count,

    Audit_Observed_Molecular_Count,

    Audit_Sole_Marker_Interpretation,

    Audit_Update11_TERT_Only,

    Audit_Update11_EGFR_Only,

    Audit_Update11_Chr7_10_Only,

    Audit_Update11_Young_Adult_Differential,

    Audit_Alternative_Methylation_Flag,

    Update11_Review_Reason
  )

# ============================================================
# 23. CONSERVATIVE MEMBERSHIP DISAGREEMENTS
# ============================================================

conservative_disagreements <- audit %>%
  filter(
    !Audit_Conservative_Agreement
  ) %>%
  select(

    Patient_ID,

    TCGA_Project,

    Age_at_Diagnosis,

    Cohort_CNS5_Update11_Conservative,

    Audit_Conservative_Membership,

    Audit_Update11_Caution,

    Update11_Review_Reason,

    Audit_WHO_CNS5_Pass
  )

# ============================================================
# 24. ALTERNATIVE DIAGNOSTIC FLAG REVIEW
# ============================================================

# These patients are retained in the original primary
# cohort pending interpretation.
#
# No new methylation-based diagnostic assignment
# or IDH inference is performed.

alternative_review <- audit %>%
  filter(
    Audit_Alternative_Methylation_Flag
  ) %>%
  select(

    Patient_ID,

    TCGA_Project,

    Age_at_Diagnosis,

    Ceccarelli_Histology,

    Original_Histological_Grade,

    Methylation_Cluster,

    PA_Like_Methylation_Flag,

    IDH_Methylation_Review_Flag,

    Curated_IDH_Status,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    Audit_Diagnostic_Route,

    Audit_WHO_CNS5_Pass,

    Cohort_CNS5_Update11_Conservative,

    Update11_Review_Reason
  )

# ============================================================
# 25. FLAG ANY PRIMARY VALIDATION FAILURES
# ============================================================

validation_failures <- audit %>%
  filter(

    !Audit_WHO_CNS5_Pass |

      !Audit_Route_Agreement |

      !Audit_GDC_Pass

  ) %>%
  select(

    Patient_ID,

    TCGA_Project,

    Audit_IDH_Pass,

    Audit_H3_Pass,

    Audit_Astrocytic_Context,

    Audit_Adult_Context,

    Audit_GBM_Defining_Feature_Pass,

    Audit_Material_Conflict,

    Audit_WHO_CNS5_Pass,

    Audit_Route_Agreement,

    Audit_GDC_Pass,

    Audit_Validation_Status
  )

# ============================================================
# 26. EVIDENCE LIMITATION SUMMARY
# ============================================================

limitations_summary <- data.frame(

  Evidence_Limitation = c(

    "H3 locus-specific callability not independently assessed",

    "Historical GBM diagnosis used as histological proxy",

    "Historical histological route without accepted molecular feature",

    "Curated chromosome 7/10 methodology unverified",

    "Alternative methylation diagnostic flags",

    "Incomplete additional molecular markers without other Update 11 caution"
  ),

  Patients = c(

    sum(
      !audit$Audit_H3_Callability_Documented
    ),

    sum(
      audit$Audit_Historical_GBM_Proxy
    ),

    sum(
      audit$Audit_Diagnostic_Route ==
        "Histological"
    ),

    sum(
      audit$Audit_Chr7_10_Curated_Positive &
        !yes(audit$Chr7_10_Method_Verified)
    ),

    sum(
      audit$Audit_Alternative_Methylation_Flag
    ),

    sum(
      audit$Audit_Incomplete_Markers_Only
    )
  ),

  Interpretation = c(

    "Retrospective H3 hotspot evidence accepted; no further investigation",

    "Supported by historical TCGA pathology-based ascertainment",

    "IDH and H3 operational requirements still satisfied",

    "Not used as a sole accepted molecular criterion",

    "Requires interpretation; not an automatic exclusion or IDH inference",

    "Informational limitation; does not automatically exclude"
  )
)

# ============================================================
# 27. SCIENTIFIC REFERENCE DOCUMENTATION
# ============================================================

references <- data.frame(

  Reference = c(

    "Louis et al. (2021)",

    "TCGA Research Network (2008)",

    "Ceccarelli et al. (2016)",

    "cIMPACT-NOW Update 11"
  ),

  Publication = c(

    paste(
      "The 2021 WHO Classification of Tumors",
      "of the Central Nervous System: a summary"
    ),

    paste(
      "Comprehensive genomic characterization",
      "defines human glioblastoma genes",
      "and core pathways"
    ),

    paste(
      "Molecular Profiling Reveals Biologically",
      "Discrete Subsets and Pathways",
      "of Progression in Diffuse Glioma"
    ),

    paste(
      "Proposal on adaptation of diagnostic",
      "criteria for IDH- and H3-wildtype",
      "diffuse high-grade gliomas",
      "and for posterior fossa ependymal tumors"
    )
  ),

  URL = c(

    "https://doi.org/10.1093/neuonc/noab106",

    "https://doi.org/10.1038/nature07385",

    "https://doi.org/10.1016/j.cell.2015.12.028",

    "https://pubmed.ncbi.nlm.nih.gov/40887057/"
  ),

  Application = c(

    "Principal WHO CNS5 diagnostic framework",

    "Study-level justification for historical pathology proxy",

    "Curated molecular and histological annotations",

    "Separate conservative sensitivity assessment"
  ),

  Limitation = c(

    "Retrospective operational implementation, not clinical rediagnosis",

    "Does not directly confirm individual necrosis or microvascular proliferation",

    "Incomplete molecular annotation availability",

    "Study-specific sensitivity rules are not equivalent to formal exclusion criteria"
  )
)

# ============================================================
# 28. VALIDATION DECISIONS
# ============================================================

validation_policy <- data.frame(

  Evidence = c(

    "IDH wildtype",

    "H3 evidence",

    "Historical GBM histology",

    "TERT promoter mutation",

    "EGFR amplification",

    "Curated chromosome 7/10",

    "Alternative methylation flags",

    "Age under 40",

    "Incomplete additional molecular markers",

    "Provisional patients",

    "Unassessed GDC patients",

    "Existing cohort assignments"
  ),

  Decision = c(

    "Require documented curated and resolved wildtype status",

    "Accept available sequencing with no reported defining hotspot",

    "Accept as retrospective histological proxy",

    "Accept documented positive promoter mutation",

    "Accept documented high-level amplification",

    "Unverified evidence cannot independently establish eligibility",

    "Retain for interpretation; do not infer IDH",

    "Apply only within separate conservative sensitivity assessment",

    "Retain as informational limitation",

    "No further evidence-seeking or promotion",

    "No further investigation",

    "Do not modify during validation"
  )
)

# ============================================================
# 29. OVERALL QUALITY CONTROL SUMMARY
# ============================================================

qc_summary <- data.frame(

  Metric = c(

    "Original_population",

    "Supported_GBM_audited",

    "Supported_TCGA_GBM",

    "Supported_TCGA_LGG",

    "IDH_operational_pass",

    "H3_operational_pass",

    "Compatible_astrocytic_histology",

    "Accepted_GBM_defining_feature",

    "Overall_WHO_CNS5_operational_pass",

    "Overall_WHO_CNS5_operational_fail",

    "Diagnostic_route_agreement",

    "GDC_membership_pass",

    "Original_conservative_cohort",

    "Reconstructed_conservative_cohort",

    "Conservative_membership_disagreements",

    "Historical_route_patients",

    "Molecular_route_patients",

    "Combined_route_patients",

    "Alternative_methylation_review_flags",

    "Original_evidence_preserved",

    "Existing_classifications_changed"
  ),

  Count = c(

    nrow(evidence),

    nrow(audit),

    sum(
      audit$TCGA_Project == "GBM"
    ),

    sum(
      audit$TCGA_Project == "LGG"
    ),

    sum(audit$Audit_IDH_Pass),

    sum(audit$Audit_H3_Pass),

    sum(audit$Audit_Astrocytic_Context),

    sum(audit$Audit_GBM_Defining_Feature_Pass),

    sum(audit$Audit_WHO_CNS5_Pass),

    sum(!audit$Audit_WHO_CNS5_Pass),

    sum(audit$Audit_Route_Agreement),

    sum(audit$Audit_GDC_Pass),

    length(conservative_ids),

    sum(audit$Audit_Conservative_Membership),

    nrow(conservative_disagreements),

    sum(
      audit$Audit_Diagnostic_Route ==
        "Histological"
    ),

    sum(
      audit$Audit_Diagnostic_Route ==
        "Molecular"
    ),

    sum(
      audit$Audit_Diagnostic_Route ==
        "Combined"
    ),

    nrow(alternative_review),

    as.integer(original_columns_preserved),

    0
  )
)

# ============================================================
# 30. COMPACT PATIENT-LEVEL VALIDATION TABLE
# ============================================================

patient_validation <- audit %>%
  select(

    Patient_ID,

    TCGA_Project,

    Age_at_Diagnosis,

    Curated_IDH_Status,

    Resolved_IDH_Status,

    H3_Diagnostic_Status,

    Primary_Sequencing_Available,

    Ceccarelli_Histology,

    Original_Histological_Grade,

    cBioPortal_Cancer_Type,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    Chr7_10_Method_Verified,

    Audit_IDH_Pass,

    Audit_H3_Pass,

    Audit_Astrocytic_Context,

    Audit_Adult_Context,

    Audit_Historical_GBM_Proxy,

    Audit_Molecular_Criterion_Pass,

    Audit_GBM_Defining_Feature_Pass,

    Audit_Material_Conflict,

    Audit_Diagnostic_Route,

    Supported_Classification_Route,

    Audit_Route_Agreement,

    Audit_WHO_CNS5_Pass,

    Audit_GDC_Pass,

    Audit_Alternative_Methylation_Flag,

    Audit_Validation_Status,

    Cohort_CNS5_Update11_Conservative,

    Audit_Conservative_Membership,

    Audit_Conservative_Agreement,

    Audit_Sole_Marker_Interpretation,

    Update11_Review_Reason
  )

# ============================================================
# 31. PREPARE CONSOLIDATED REPORT
# ============================================================

report_tables <- list(

  QC_Summary =
    qc_summary,

  Criteria_Validation =
    criteria_summary,

  Diagnostic_Route_Totals =
    route_totals,

  Diagnostic_Route_By_Project =
    route_summary,

  Histology_Proxy_Summary =
    histology_summary,

  Historical_Route_Patients =
    historical_route_patients,

  Molecular_Evidence =
    molecular_summary,

  LGG_Validation =
    lgg_summary,

  LGG_Molecular_Overlap =
    lgg_molecular_overlap,

  Conservative_Validation =
    conservative_summary,

  Conservative_Withheld =
    conservative_withheld,

  Conservative_Disagreements =
    conservative_disagreements,

  Alternative_Diagnosis_Review =
    alternative_review,

  Validation_Failures =
    validation_failures,

  Evidence_Limitations =
    limitations_summary,

  Validation_Policy =
    validation_policy,

  References =
    references,

  Patient_Validation =
    patient_validation
)

# ============================================================
# 32. EXPORT CSV AND RDS FILES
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

  audit,

  file.path(

    output_dir,

    "GBM_CNS5_Diagnostic_Validation_Master.rds"
  )
)

saveRDS(

  report_tables,

  file.path(

    output_dir,

    "GBM_CNS5_Diagnostic_Validation_Tables.rds"
  )
)

# ============================================================
# 33. GENERATE EXCEL REPORT
# ============================================================

output_workbook <- file.path(

  output_dir,

  "05B_Diagnostic_Evidence_Validation.xlsx"
)

wb <- createWorkbook()

header_style <- createStyle(

  fontColour = "#FFFFFF",

  fgFill = "#203864",

  textDecoration = "bold",

  wrapText = TRUE,

  valign = "center"
)

pass_style <- createStyle(
  fgFill = "#E2F0D9"
)

review_style <- createStyle(
  fgFill = "#FFF2CC"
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

    heights = 40
  )
}

# Highlight core validation results.

result_col <- which(
  names(criteria_summary) == "Result"
)

pass_rows <- which(
  criteria_summary$Result == "PASS"
) + 1

review_rows <- which(
  criteria_summary$Result == "REVIEW_REQUIRED"
) + 1

if (length(pass_rows) > 0) {

  addStyle(

    wb,

    "Criteria_Validation",

    style = pass_style,

    rows = pass_rows,

    cols = result_col,

    gridExpand = TRUE,

    stack = TRUE
  )
}

if (length(review_rows) > 0) {

  addStyle(

    wb,

    "Criteria_Validation",

    style = review_style,

    rows = review_rows,

    cols = result_col,

    gridExpand = TRUE,

    stack = TRUE
  )
}

# Wider columns for documentation worksheets.

setColWidths(
  wb,
  "References",
  cols = 2:5,
  widths = 65
)

setColWidths(
  wb,
  "Validation_Policy",
  cols = 2,
  widths = 85
)

setColWidths(
  wb,
  "Evidence_Limitations",
  cols = c(1, 3),
  widths = 75
)

saveWorkbook(

  wb,

  output_workbook,

  overwrite = TRUE
)

# ============================================================
# 34. FINAL VALIDATION REPORT
# ============================================================

cat("\n============================================\n")

cat("    GBM-CNS5 DIAGNOSTIC VALIDATION REPORT\n")

cat("============================================\n")

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nWHO CNS5 OPERATIONAL CRITERIA\n\n")

print(
  criteria_summary,
  row.names = FALSE
)

cat("\nDIAGNOSTIC ROUTES\n\n")

print(
  as.data.frame(route_totals),
  row.names = FALSE
)

cat("\nHISTORICAL GBM PROXY SUMMARY\n\n")

print(
  as.data.frame(histology_summary),
  row.names = FALSE
)

cat("\nMOLECULARLY DEFINED LGG VALIDATION\n\n")

print(
  as.data.frame(lgg_summary),
  row.names = FALSE
)

cat("\nCONSERVATIVE COHORT VALIDATION\n\n")

print(
  as.data.frame(conservative_summary),
  row.names = FALSE
)

cat("\nPRIMARY VALIDATION FAILURES:\n")

cat(
  nrow(validation_failures),
  "\n"
)

cat("\nCONSERVATIVE MEMBERSHIP DISAGREEMENTS:\n")

cat(
  nrow(conservative_disagreements),
  "\n"
)

cat("\nALTERNATIVE DIAGNOSTIC REVIEW FLAGS:\n")

cat(
  nrow(alternative_review),
  "\n"
)

if (nrow(alternative_review) > 0) {

  print(

    as.data.frame(

      alternative_review %>%
        select(

          Patient_ID,

          TCGA_Project,

          Age_at_Diagnosis,

          Audit_Diagnostic_Route,

          Cohort_CNS5_Update11_Conservative
        )
    ),

    row.names = FALSE
  )
}

cat("\nOVERALL VALIDATION DECISION:\n")

if (

  nrow(validation_failures) == 0 &&

  nrow(conservative_disagreements) == 0

) {

  cat(

    "All supported patients satisfy the existing",

    "operational diagnostic rules.\n"
  )

  cat(

    "Original conservative membership has",

    "been successfully reproduced.\n"
  )

} else {

  cat(

    "Validation discrepancies identified.",

    "Review before cohort freeze.\n"
  )
}

if (nrow(alternative_review) > 0) {

  cat(

    "Alternative diagnostic flags remain",

    "subject to interpretation.\n"
  )
}

cat("\nOUTPUT WORKBOOK:\n")

cat(output_workbook, "\n")

cat("\nIMPORTANT:\n")

cat(

  "This is internal evidence and rule validation,",

  "not independent clinical confirmation.\n"
)

cat(

  "No additional H3 callability investigation",

  "was performed.\n"
)

cat(

  "No provisional patients were investigated",

  "or promoted.\n"
)

cat(

  "Historical GBM diagnosis remains",

  "a retrospective histological proxy.\n"
)

cat(

  "The conservative cohort remains separate",

  "from the principal classification.\n"
)

cat(

  "Original classification assignments",

  "remain unchanged.\n"
)

cat(

  "\nGBM-CNS5 DIAGNOSTIC VALIDATION",

  "COMPLETED SUCCESSFULLY\n"
)

cat("============================================\n")
