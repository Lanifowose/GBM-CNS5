
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 05D_Final_Cohort_Freeze.R
#
# PURPOSE:
# Freeze the internally validated and cross-study
# corroborated WHO CNS5 (2021)-aligned GBM cohort.
#
# Principal cohort:       387
# Conservative cohort:    357
# Provisional:            127
# Non-GBM:                462
# Unresolved:             146
# Not assessed:            11
# Total GDC population:  1133
#
# No new classifications or molecular data acquisition.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(openxlsx)
library(digest)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

input_files <- c(

  Classification = paste0(
    "04_Classification/",
    "GBM_CNS5_Classified_Master.rds"
  ),

  GDC_Inventory = paste0(
    "01_Raw_Data/GDC_Case_Inventory/",
    "GDC_TCGA_GBM_LGG_Case_Inventory.rds"
  ),

  Diagnostic_Validation = paste0(
    "05_Validation/Diagnostic_Evidence/",
    "GBM_CNS5_Diagnostic_Validation_Master.rds"
  ),

  Benchmarking = paste0(
    "05_Validation/Previous_Study_Benchmarking/",
    "GBM_CNS5_Benchmarking_Master.rds"
  )
)

if (!all(file.exists(input_files))) {

  stop(
    "Missing input files:\n",
    paste(
      input_files[!file.exists(input_files)],
      collapse = "\n"
    )
  )
}

output_dir <- "09_Final_Resource"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

freeze_date <- as.character(Sys.Date())

classified <- readRDS(
  input_files[["Classification"]]
)

gdc <- readRDS(
  input_files[["GDC_Inventory"]]
)

validation <- readRDS(
  input_files[["Diagnostic_Validation"]]
)

benchmark <- readRDS(
  input_files[["Benchmarking"]]
)

# ============================================================
# 2. HELPER FUNCTIONS
# ============================================================

check_ids <- function(data, expected_n, label) {

  stopifnot(

    "Patient_ID" %in% names(data),

    nrow(data) == expected_n,

    !anyNA(data$Patient_ID),

    !anyDuplicated(data$Patient_ID),

    all(
      grepl(
        "^TCGA-[A-Z0-9]{2}-[A-Z0-9]{4}$",
        data$Patient_ID
      )
    )
  )

  cat(label, ": PASSED\n")
}

id_hash <- function(ids) {

  digest(

    paste(
      sort(unique(as.character(ids))),
      collapse = "\n"
    ),

    algo = "sha256",

    serialize = FALSE
  )
}

# ============================================================
# 3. VERIFY INPUT DATASETS
# ============================================================

check_ids(
  classified, 1122,
  "Step 4 classified population"
)

check_ids(
  gdc, 1133,
  "Official GDC population"
)

check_ids(
  validation, 387,
  "Diagnostic validation population"
)

check_ids(
  benchmark, 1122,
  "Benchmarking population"
)

stopifnot(

  setequal(
    classified$Patient_ID,
    benchmark$Patient_ID
  ),

  all(
    classified$Patient_ID %in%
      gdc$Patient_ID
  )
)

# ============================================================
# 4. CONFIRM ORIGINAL CLASSIFICATION IS UNCHANGED
# ============================================================

benchmark_index <- match(

  classified$Patient_ID,

  benchmark$Patient_ID
)

original_columns_preserved <- all(

  vapply(

    names(classified),

    function(column) {

      if (!column %in% names(benchmark)) {
        return(FALSE)
      }

      identical(

        classified[[column]],

        benchmark[[column]][benchmark_index]
      )
    },

    logical(1)
  )
)

stopifnot(original_columns_preserved)

# ============================================================
# 5. ESTABLISH ORIGINAL COHORT MEMBERSHIP
# ============================================================

supported_ids <- classified %>%
  filter(
    Cohort_CNS5_GBM_Supported
  ) %>%
  pull(Patient_ID) %>%
  sort()

conservative_ids <- classified %>%
  filter(
    Cohort_CNS5_Update11_Conservative
  ) %>%
  pull(Patient_ID) %>%
  sort()

provisional_ids <- classified %>%
  filter(
    GBM_CNS5_Classification ==
      "CNS5_GBM_Provisional"
  ) %>%
  pull(Patient_ID) %>%
  sort()

non_gbm_ids <- classified %>%
  filter(
    GBM_CNS5_Classification == "Non_GBM"
  ) %>%
  pull(Patient_ID) %>%
  sort()

unresolved_ids <- classified %>%
  filter(
    GBM_CNS5_Classification == "Unresolved"
  ) %>%
  pull(Patient_ID) %>%
  sort()

not_assessed_ids <- sort(

  setdiff(
    gdc$Patient_ID,
    classified$Patient_ID
  )
)

stopifnot(

  length(supported_ids) == 387,

  length(conservative_ids) == 357,

  length(provisional_ids) == 127,

  length(non_gbm_ids) == 462,

  length(unresolved_ids) == 146,

  length(not_assessed_ids) == 11,

  all(conservative_ids %in% supported_ids)
)

# Ensure mutually exclusive classification categories.

all_category_ids <- c(

  supported_ids,

  provisional_ids,

  non_gbm_ids,

  unresolved_ids,

  not_assessed_ids
)

stopifnot(

  length(all_category_ids) == 1133,

  !anyDuplicated(all_category_ids),

  setequal(
    all_category_ids,
    gdc$Patient_ID
  )
)

# ============================================================
# 6. VERIFY INTERNAL DIAGNOSTIC VALIDATION
# ============================================================

stopifnot(

  setequal(
    validation$Patient_ID,
    supported_ids
  ),

  all(validation$Audit_IDH_Pass),

  all(validation$Audit_H3_Pass),

  all(validation$Audit_Astrocytic_Context),

  all(validation$Audit_Adult_Context),

  all(validation$Audit_GBM_Defining_Feature_Pass),

  all(validation$Audit_WHO_CNS5_Pass),

  all(validation$Audit_Route_Agreement),

  all(validation$Audit_GDC_Pass),

  all(validation$Audit_Conservative_Agreement),

  !any(validation$Audit_Material_Conflict)
)

validated_conservative_ids <- validation %>%
  filter(
    Audit_Conservative_Membership
  ) %>%
  pull(Patient_ID)

stopifnot(

  setequal(

    validated_conservative_ids,

    conservative_ids
  )
)

# ============================================================
# 7. VERIFY PREVIOUS STUDY CORROBORATION
# ============================================================

supported_benchmark <- benchmark %>%
  filter(
    Patient_ID %in% supported_ids
  )

conservative_benchmark <- benchmark %>%
  filter(
    Patient_ID %in% conservative_ids
  )

stopifnot(

  nrow(supported_benchmark) == 387,

  nrow(conservative_benchmark) == 357,

  all(supported_benchmark$Zakharova_Present),

  all(supported_benchmark$Mendonca_Present),

  all(
    supported_benchmark$
      At_Least_One_Previous_GBM
  ),

  !any(
    supported_benchmark$
      Previous_Alternative_Diagnosis
  ),

  sum(supported_benchmark$Zakharova_GBM) == 382,

  sum(supported_benchmark$Mendonca_GBM) == 383,

  sum(
    supported_benchmark$Both_Previous_GBM
  ) == 378,

  sum(
    conservative_benchmark$Both_Previous_GBM
  ) == 349
)

# ============================================================
# 8. VERIFY DEFINING MUTATION EXCLUSIONS
# ============================================================

supported_check <- classified %>%
  filter(
    Patient_ID %in% supported_ids
  )

stopifnot(

  all(
    supported_check$Curated_IDH_Status ==
      "Wildtype"
  ),

  all(
    supported_check$Resolved_IDH_Status ==
      "Wildtype"
  ),

  !any(
    supported_check$IDH_Defining_Mutation
  ),

  !any(
    supported_check$H3_Defining_Hotspot
  ),

  !any(
    supported_check$Chr7_10_Only_Unverified
  ),

  sum(
    supported_check$TCGA_Project == "GBM"
  ) == 339,

  sum(
    supported_check$TCGA_Project == "LGG"
  ) == 48
)

# ============================================================
# 9. VERIFY DIAGNOSTIC ROUTES
# ============================================================

stopifnot(

  sum(

    supported_check$Supported_Classification_Route ==
      "Histological"

  ) == 155,

  sum(

    supported_check$Supported_Classification_Route ==
      "Molecular"

  ) == 48,

  sum(

    supported_check$Supported_Classification_Route ==
      "Combined"

  ) == 184
)

# ============================================================
# 10. VERIFY ALTERNATIVE DIAGNOSTIC FLAGS
# ============================================================

alternative_flag_ids <- validation %>%
  filter(
    Audit_Alternative_Methylation_Flag
  ) %>%
  pull(Patient_ID)

stopifnot(

  setequal(

    alternative_flag_ids,

    c(
      "TCGA-FG-5963",
      "TCGA-HT-7854"
    )
  ),

  !any(
    alternative_flag_ids %in%
      conservative_ids
  )
)

# Both patients remain in the principal cohort.
# Their alternative diagnostic flags are retained.
# Neither is included in the conservative cohort.

# ============================================================
# 11. INTEGRATE DIAGNOSTIC VALIDATION
# ============================================================

validation_columns <- validation %>%
  select(

    Patient_ID,

    starts_with("Audit_")
  ) %>%
  mutate(

    Internal_Validation_Performed = TRUE
  )

final_assessed <- benchmark %>%
  left_join(

    validation_columns,

    by = "Patient_ID"

  ) %>%
  mutate(

    Internal_Validation_Performed = coalesce(

      Internal_Validation_Performed,

      FALSE
    ),

    Final_Classification =
      GBM_CNS5_Classification,

    Assessment_Status =
      "Assessed"
  )

stopifnot(

  nrow(final_assessed) == 1122,

  !anyDuplicated(final_assessed$Patient_ID)
)

# ============================================================
# 12. CREATE COMPLETE GDC POPULATION MANIFEST
# ============================================================

# Start with all 1133 official GDC patients.
#
# The 11 absent patients are explicitly marked
# Not_Assessed and retain missing diagnostic evidence.

final_manifest <- gdc %>%
  left_join(

    final_assessed,

    by = "Patient_ID"

  ) %>%
  mutate(

    Present_in_Integrated_Dataset =
      !is.na(GBM_CNS5_Classification),

    Final_Classification = if_else(

      Present_in_Integrated_Dataset,

      Final_Classification,

      "Not_Assessed"
    ),

    Assessment_Status = if_else(

      Present_in_Integrated_Dataset,

      "Assessed",

      "Not_Assessed"
    ),

    Final_Classification_Reason = if_else(

      Present_in_Integrated_Dataset,

      Primary_Classification_Reason,

      paste(

        "Absent from integrated study population;",

        "GDC disease type not reported."
      )
    ),

    Frozen_Principal_GBM =
      Patient_ID %in% supported_ids,

    Frozen_Conservative_GBM =
      Patient_ID %in% conservative_ids,

    Frozen_Provisional_GBM =
      Patient_ID %in% provisional_ids,

    Frozen_Legacy_TCGA_GBM =
      coalesce(
        Cohort_Legacy_TCGA_GBM,
        FALSE
      ),

    Frozen_IDH_WT_Legacy_GBM =
      coalesce(
        Cohort_IDH_WT_Legacy_GBM,
        FALSE
      ),

    Frozen_Expanded_GBM =

      Frozen_Principal_GBM |

      Frozen_Provisional_GBM

  ) %>%
  arrange(
    GDC_Project,
    Patient_ID
  )

stopifnot(

  nrow(final_manifest) == 1133,

  !anyDuplicated(final_manifest$Patient_ID),

  !anyNA(final_manifest$Final_Classification),

  sum(final_manifest$Frozen_Principal_GBM) == 387,

  sum(final_manifest$Frozen_Conservative_GBM) == 357,

  sum(final_manifest$Frozen_Provisional_GBM) == 127,

  sum(final_manifest$Frozen_Legacy_TCGA_GBM) == 606,

  sum(final_manifest$Frozen_IDH_WT_Legacy_GBM) == 444,

  sum(final_manifest$Frozen_Expanded_GBM) == 514,

  all(

    final_manifest$GDC_Project[
      final_manifest$Present_in_Integrated_Dataset
    ] == paste0(

      "TCGA-",

      final_manifest$TCGA_Project[
        final_manifest$Present_in_Integrated_Dataset
      ]
    )
  )
)

# ============================================================
# 13. CREATE COMPACT PUBLIC RESOURCE TABLE
# ============================================================

resource_columns <- c(

  "Patient_ID",
  "GDC_Case_ID",
  "GDC_Project",
  "GDC_Disease_Type",
  "Retrieval_Date",

  "Assessment_Status",
  "Age_at_Diagnosis",
  "Ceccarelli_Histology",
  "Original_Histological_Grade",
  "cBioPortal_Cancer_Type",

  "Curated_IDH_Status",
  "Reported_IDH_Status",
  "Resolved_IDH_Status",

  "Classification_H3_Status",
  "Reviewed_H3_Alteration",
  "All_H3_Reported_Variants",
  "Primary_Sequencing_Available",
  "H3_Callability_Confirmed",

  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Chr7_10_Method_Verified",

  "Classification_Histology_Evidence",
  "Supported_Classification_Route",
  "Observed_Classification_Route",

  "Positive_GBM_Evidence",
  "Diagnostic_Evidence_Gaps",

  "Final_Classification",
  "Final_Classification_Reason",
  "Classification_Evidence_Level",

  "Material_Diagnostic_Review",
  "Methylation_Review_Only",

  "Internal_Validation_Performed",
  "Audit_WHO_CNS5_Pass",
  "Audit_Validation_Status",

  "Zakharova_Diagnosis",
  "Zakharova_Category",
  "Mendonca_Diagnosis",
  "Mendonca_Category",
  "Benchmark_Agreement",

  "Both_Previous_GBM",
  "At_Least_One_Previous_GBM",

  "Update11_Review_Required",
  "Update11_Review_Reason",

  "Frozen_Principal_GBM",
  "Frozen_Conservative_GBM",
  "Frozen_Provisional_GBM",
  "Frozen_Legacy_TCGA_GBM",
  "Frozen_IDH_WT_Legacy_GBM",
  "Frozen_Expanded_GBM"
)

resource <- final_manifest %>%
  select(
    all_of(resource_columns)
  )

# ============================================================
# 14. GENERATE INDIVIDUAL FINAL COHORT TABLES
# ============================================================

principal_cohort <- resource %>%
  filter(
    Frozen_Principal_GBM
  )

conservative_cohort <- resource %>%
  filter(
    Frozen_Conservative_GBM
  )

provisional_cohort <- resource %>%
  filter(
    Final_Classification ==
      "CNS5_GBM_Provisional"
  )

non_gbm_cohort <- resource %>%
  filter(
    Final_Classification == "Non_GBM"
  )

unresolved_cohort <- resource %>%
  filter(
    Final_Classification == "Unresolved"
  )

not_assessed <- resource %>%
  filter(
    Final_Classification == "Not_Assessed"
  )

legacy_gbm_cohort <- resource %>%
  filter(
    Frozen_Legacy_TCGA_GBM
  )

idh_wt_legacy_cohort <- resource %>%
  filter(
    Frozen_IDH_WT_Legacy_GBM
  )

expanded_cohort <- resource %>%
  filter(
    Frozen_Expanded_GBM
  )

recovered_lgg <- principal_cohort %>%
  filter(
    GDC_Project == "TCGA-LGG"
  )

conservative_withheld <- principal_cohort %>%
  filter(
    !Frozen_Conservative_GBM
  )

alternative_review <- principal_cohort %>%
  filter(
    Patient_ID %in% alternative_flag_ids
  )

# ============================================================
# 15. FINAL CLASSIFICATION SUMMARY
# ============================================================

classification_summary <- resource %>%
  count(

    GDC_Project,

    Final_Classification,

    name = "Patients"

  ) %>%
  group_by(GDC_Project) %>%
  mutate(

    Percentage = round(

      100 * Patients / sum(Patients),

      2
    )

  ) %>%
  ungroup()

classification_total <- resource %>%
  count(

    Final_Classification,

    name = "Patients"

  ) %>%
  mutate(

    Percentage_of_GDC = round(

      100 * Patients / nrow(resource),

      2
    )
  )

# ============================================================
# 16. FINAL COHORT MEMBERSHIP SUMMARY
# ============================================================

cohort_tables <- list(

  GBM_CNS5_Principal =
    principal_cohort,

  GBM_CNS5_Conservative =
    conservative_cohort,

  GBM_CNS5_Provisional =
    provisional_cohort,

  Non_GBM =
    non_gbm_cohort,

  Unresolved =
    unresolved_cohort,

  Not_Assessed =
    not_assessed,

  Legacy_TCGA_GBM =
    legacy_gbm_cohort,

  IDH_WT_Legacy_GBM =
    idh_wt_legacy_cohort,

  GBM_CNS5_Expanded =
    expanded_cohort,

  Recovered_LGG =
    recovered_lgg
)

cohort_summary <- bind_rows(

  lapply(

    names(cohort_tables),

    function(nm) {

      dat <- cohort_tables[[nm]]

      data.frame(

        Cohort = nm,

        Total = nrow(dat),

        TCGA_GBM = sum(

          dat$GDC_Project == "TCGA-GBM"
        ),

        TCGA_LGG = sum(

          dat$GDC_Project == "TCGA-LGG"
        )
      )
    }
  )
)

# ============================================================
# 17. FINAL DIAGNOSTIC ROUTE SUMMARY
# ============================================================

route_summary <- principal_cohort %>%
  count(

    GDC_Project,

    Supported_Classification_Route,

    name = "Patients"
  )

route_total <- principal_cohort %>%
  count(

    Supported_Classification_Route,

    name = "Patients"

  ) %>%
  mutate(

    Percentage = round(

      100 * Patients / nrow(principal_cohort),

      2
    )
  )

# ============================================================
# 18. FINAL BENCHMARKING SUMMARY
# ============================================================

benchmark_summary <- bind_rows(

  lapply(

    list(

      Principal = supported_benchmark,

      Conservative = conservative_benchmark

    ),

    function(dat) {

      data.frame(

        Total = nrow(dat),

        Zakharova_GBM = sum(
          dat$Zakharova_GBM
        ),

        Mendonca_GBM = sum(
          dat$Mendonca_GBM
        ),

        Both_Previous_Studies = sum(
          dat$Both_Previous_GBM
        ),

        At_Least_One_Previous_Study = sum(
          dat$At_Least_One_Previous_GBM
        ),

        Alternative_Diagnosis = sum(
          dat$Previous_Alternative_Diagnosis
        )
      )
    }
  ),

  .id = "Cohort"

) %>%
  mutate(

    Both_Studies_Percentage = round(

      100 * Both_Previous_Studies / Total,

      2
    ),

    Any_Study_Percentage = round(

      100 * At_Least_One_Previous_Study / Total,

      2
    )
  )

# ============================================================
# 19. FREEZE MEMBERSHIP FINGERPRINTS
# ============================================================

# SHA-256 fingerprints are calculated from sorted
# patient identifiers, not from physical files.
#
# This avoids file-path and network-drive problems.

membership_hashes <- bind_rows(

  lapply(

    names(cohort_tables),

    function(nm) {

      dat <- cohort_tables[[nm]]

      data.frame(

        Cohort = nm,

        Patients = nrow(dat),

        SHA256 = id_hash(
          dat$Patient_ID
        )
      )
    }
  )
)

# Also fingerprint the complete classification manifest.

classification_strings <- paste(

  resource$Patient_ID,

  resource$Final_Classification,

  resource$Frozen_Principal_GBM,

  resource$Frozen_Conservative_GBM,

  resource$Frozen_Legacy_TCGA_GBM,

  resource$Frozen_IDH_WT_Legacy_GBM,

  sep = "|"
)

classification_hash <- digest(

  paste(

    sort(classification_strings),

    collapse = "\n"
  ),

  algo = "sha256",

  serialize = FALSE
)

# ============================================================
# 20. PROTECT EXISTING FROZEN MEMBERSHIP
# ============================================================

freeze_file <- file.path(

  output_dir,

  "GBM_CNS5_Freeze_Record.rds"
)

freeze_record <- list(

  Freeze_Date = freeze_date,

  Principal_Patient_IDs = supported_ids,

  Conservative_Patient_IDs = conservative_ids,

  Membership_Hashes = membership_hashes,

  Classification_SHA256 = classification_hash
)

# If a previous freeze exists, stop if any patient
# membership or final classification has changed.
#
# The original freeze date is retained on reruns.

if (file.exists(freeze_file)) {

  previous_freeze <- readRDS(freeze_file)

  stopifnot(

    identical(

      previous_freeze$Classification_SHA256,

      classification_hash
    ),

    identical(

      previous_freeze$Membership_Hashes,

      membership_hashes
    ),

    identical(

      previous_freeze$Principal_Patient_IDs,

      supported_ids
    ),

    identical(

      previous_freeze$Conservative_Patient_IDs,

      conservative_ids
    )
  )

  freeze_record$Freeze_Date <-
    previous_freeze$Freeze_Date

  freeze_date <- previous_freeze$Freeze_Date

  cat(
    "\nExisting frozen membership reproduced.\n"
  )
}

# ============================================================
# 21. FINAL COHORT DEFINITIONS
# ============================================================

cohort_definitions <- data.frame(

  Cohort = c(

    "GBM_CNS5_Principal",

    "GBM_CNS5_Conservative",

    "GBM_CNS5_Provisional",

    "Non_GBM",

    "Unresolved",

    "Not_Assessed",

    "Legacy_TCGA_GBM",

    "IDH_WT_Legacy_GBM",

    "GBM_CNS5_Expanded"
  ),

  Patients = c(

    387, 357, 127, 462, 146,

    11, 606, 444, 514
  ),

  Definition = c(

    paste(

      "Documented IDH-wildtype, available sequencing",

      "with no reported defining H3 hotspot,",

      "compatible astrocytic histology and at least",

      "one accepted histological or molecular",

      "GBM-defining feature."
    ),

    paste(

      "Subset of the principal cohort satisfying",

      "additional study-specific Update 11-informed",

      "conservative sensitivity requirements."
    ),

    paste(

      "Potential GBM with insufficient or unverified",

      "evidence for principal cohort inclusion."
    ),

    paste(

      "Defining IDH mutation or defining H3 hotspot",

      "supports exclusion from GBM."
    ),

    paste(

      "Insufficient or conflicting diagnostic evidence",

      "prevents reliable assignment."
    ),

    paste(

      "GDC cases absent from the integrated dataset",

      "and lacking reported disease-type annotation."
    ),

    "Original assessed TCGA-GBM project population.",

    paste(

      "Assessed TCGA-GBM patients with curated",

      "IDH-wildtype status."
    ),

    "Principal plus provisional GBM patients."
  ),

  Intended_Use = c(

    "Primary analysis",

    "Sensitivity analysis",

    "Supplementary resource",

    "Exclusion documentation",

    "Uncertainty documentation",

    "Population coverage documentation",

    "Historical comparator",

    "Conventional IDH-WT comparator",

    "Supplementary resource only"
  )
)

# ============================================================
# 22. DOCUMENT METHODOLOGICAL LIMITATIONS
# ============================================================

limitations <- data.frame(

  Limitation = c(

    "Retrospective classification",

    "H3 locus-specific callability",

    "Historical GBM histology",

    "Chromosome +7/-10 methodology",

    "Incomplete molecular annotations",

    "Alternative diagnostic flags",

    "Previous study corroboration",

    "Conservative sensitivity rules",

    "Provisional patients",

    "Unassessed GDC patients"
  ),

  Description = c(

    paste(

      "WHO CNS5-aligned retrospective research",

      "classification rather than clinical rediagnosis."
    ),

    paste(

      "No reported defining H3 hotspot in available",

      "sequencing data; locus-specific callability",

      "was not independently established."
    ),

    paste(

      "Historical GBM diagnosis used as a proxy",

      "for necrosis or microvascular proliferation."
    ),

    paste(

      "Curated combined chromosome 7/10 annotation",

      "was not independently verified as a",

      "whole-chromosome event and was not used",

      "as the sole accepted defining criterion."
    ),

    paste(

      "Missing molecular annotations were not",

      "interpreted as negative or wildtype."
    ),

    paste(

      "TCGA-FG-5963 and TCGA-HT-7854 retain",

      "PA-like methylation review flags.",

      "Both are excluded from the conservative cohort."
    ),

    paste(

      "Previous study agreement is cross-study",

      "corroboration using overlapping TCGA data,",

      "not independent clinical validation."
    ),

    paste(

      "Under-40 caution and other conservative",

      "requirements are study-specific and do not",

      "constitute formal WHO CNS5 exclusion rules."
    ),

    paste(

      "No additional evidence-seeking was undertaken",

      "to promote provisional patients."
    ),

    paste(

      "Eleven registered GDC cases were not assessed.",

      "Their underlying diagnoses remain unknown."
    )
  )
)

# ============================================================
# 23. DOCUMENT REFERENCES
# ============================================================

references <- data.frame(

  Reference = c(

    "Louis et al. (2021)",

    "TCGA Research Network (2008)",

    "Ceccarelli et al. (2016)",

    "cIMPACT-NOW Update 11",

    "Zakharova et al. (2023)",

    "de Mendonca et al. (2025)",

    "NCI Genomic Data Commons",

    "cBioPortal PanCancer Atlas"
  ),

  URL = c(

    "https://doi.org/10.1093/neuonc/noab106",

    "https://doi.org/10.1038/nature07385",

    "https://doi.org/10.1016/j.cell.2015.12.028",

    "https://pubmed.ncbi.nlm.nih.gov/40887057/",

    "https://doi.org/10.3390/ijms24010157",

    "https://doi.org/10.1038/s41597-025-05117-2",

    "https://portal.gdc.cancer.gov/",

    "https://www.cbioportal.org/"
  ),

  Role = c(

    "WHO CNS5 diagnostic framework",

    "Historical pathology context",

    "Principal curated evidence source",

    "Additional diagnostic cautions",

    "Patient-level benchmarking",

    "Patient-level benchmarking",

    "Official case inventory",

    "Complementary clinical and molecular evidence"
  )
)

# ============================================================
# 24. FINAL QUALITY CONTROL
# ============================================================

qc_summary <- data.frame(

  Metric = c(

    "Official_GDC_population",

    "Total_assessed",

    "Not_assessed",

    "Principal_GBM",

    "Conservative_GBM",

    "Provisional_GBM",

    "Non_GBM",

    "Unresolved",

    "Principal_TCGA_GBM",

    "Principal_TCGA_LGG",

    "Principal_internal_validation_pass",

    "Principal_previous_study_corroboration",

    "Principal_GBM_in_both_previous_studies",

    "Principal_with_previous_alternative_diagnosis",

    "Principal_with_defining_IDH_mutation",

    "Principal_with_defining_H3_hotspot",

    "Principal_alternative_methylation_flags",

    "Conservative_membership_disagreements",

    "Duplicate_patient_IDs",

    "Original_classification_preserved",

    "Existing_classifications_changed"
  ),

  Count = c(

    nrow(resource),

    nrow(final_assessed),

    nrow(not_assessed),

    nrow(principal_cohort),

    nrow(conservative_cohort),

    nrow(provisional_cohort),

    nrow(non_gbm_cohort),

    nrow(unresolved_cohort),

    sum(

      principal_cohort$GDC_Project == "TCGA-GBM"
    ),

    nrow(recovered_lgg),

    sum(validation$Audit_WHO_CNS5_Pass),

    sum(

      supported_benchmark$At_Least_One_Previous_GBM
    ),

    sum(

      supported_benchmark$Both_Previous_GBM
    ),

    sum(

      supported_benchmark$Previous_Alternative_Diagnosis
    ),

    sum(supported_check$IDH_Defining_Mutation),

    sum(supported_check$H3_Defining_Hotspot),

    nrow(alternative_review),

    sum(!validation$Audit_Conservative_Agreement),

    sum(duplicated(resource$Patient_ID)),

    as.integer(original_columns_preserved),

    0
  )
)

freeze_information <- data.frame(

  Item = c(

    "Project",

    "Freeze_Date",

    "Classification_Framework",

    "Principal_Cohort",

    "Conservative_Cohort",

    "Classification_SHA256",

    "Freeze_Status"
  ),

  Value = c(

    "GBM-CNS5",

    freeze_date,

    "WHO CNS5 (2021)-aligned retrospective classification",

    "387",

    "357",

    classification_hash,

    "FROZEN"
  )
)

data_sources <- data.frame(

  Source = names(input_files),

  Input_File = unname(input_files)
)

# ============================================================
# 25. EXPORT FINAL PATIENT LISTS
# ============================================================

for (nm in names(cohort_tables)) {

  dat <- cohort_tables[[nm]]

  # Full patient-level evidence table.

  write.csv(

    dat,

    file.path(

      output_dir,

      paste0(nm, ".csv")
    ),

    row.names = FALSE,

    na = ""
  )

  # Simple patient ID list.

  write.csv(

    dat %>%
      select(Patient_ID) %>%
      arrange(Patient_ID),

    file.path(

      output_dir,

      paste0(nm, "_Patient_IDs.csv")
    ),

    row.names = FALSE
  )
}

# ============================================================
# 26. EXPORT COMPLETE FINAL RESOURCE
# ============================================================

write.csv(

  resource,

  file.path(

    output_dir,

    "GBM_CNS5_Final_Patient_Resource.csv"
  ),

  row.names = FALSE,

  na = ""
)

write.csv(

  final_manifest,

  file.path(

    output_dir,

    "GBM_CNS5_Final_Master_Evidence.csv"
  ),

  row.names = FALSE,

  na = ""
)

saveRDS(

  final_manifest,

  file.path(

    output_dir,

    "GBM_CNS5_Final_Master_Evidence.rds"
  )
)

saveRDS(

  principal_cohort,

  file.path(

    output_dir,

    "GBM_CNS5_Principal.rds"
  )
)

saveRDS(

  conservative_cohort,

  file.path(

    output_dir,

    "GBM_CNS5_Conservative.rds"
  )
)

# ============================================================
# 27. PREPARE FINAL REPORT TABLES
# ============================================================

report_tables <- list(

  Freeze_Information =
    freeze_information,

  QC_Summary =
    qc_summary,

  Classification_Total =
    classification_total,

  Classification_By_Project =
    classification_summary,

  Cohort_Summary =
    cohort_summary,

  Diagnostic_Routes =
    route_total,

  Routes_By_Project =
    route_summary,

  Benchmarking_Summary =
    benchmark_summary,

  Membership_SHA256 =
    membership_hashes,

  Cohort_Definitions =
    cohort_definitions,

  Limitations =
    limitations,

  References =
    references,

  Data_Sources =
    data_sources,

  Principal_GBM =
    principal_cohort,

  Conservative_GBM =
    conservative_cohort,

  Recovered_LGG =
    recovered_lgg,

  Conservative_Withheld =
    conservative_withheld,

  Alternative_Review =
    alternative_review,

  Provisional_GBM =
    provisional_cohort,

  Non_GBM =
    non_gbm_cohort,

  Unresolved =
    unresolved_cohort,

  Not_Assessed =
    not_assessed,

  Complete_Patient_Resource =
    resource
)

# Export summary and documentation tables.

for (nm in names(report_tables)[1:13]) {

  write.csv(

    report_tables[[nm]],

    file.path(

      output_dir,

      paste0(nm, ".csv")
    ),

    row.names = FALSE,

    na = ""
  )
}

# ============================================================
# 28. GENERATE FINAL EXCEL WORKBOOK
# ============================================================

wb <- createWorkbook()

header_style <- createStyle(

  fontColour = "#FFFFFF",

  fgFill = "#203864",

  textDecoration = "bold",

  wrapText = TRUE,

  valign = "center"
)

classification_styles <- list(

  CNS5_GBM_Supported =
    createStyle(fgFill = "#E2F0D9"),

  CNS5_GBM_Provisional =
    createStyle(fgFill = "#FFF2CC"),

  Non_GBM =
    createStyle(fgFill = "#FCE4D6"),

  Unresolved =
    createStyle(fgFill = "#E7E6E6"),

  Not_Assessed =
    createStyle(fgFill = "#D9E1F2")
)

for (nm in names(report_tables)) {

  tab <- report_tables[[nm]]

  addWorksheet(wb, nm)

  writeData(

    wb,

    nm,

    tab,

    headerStyle = header_style,

    withFilter = nrow(tab) > 0
  )

  freezePane(

    wb,

    nm,

    firstRow = TRUE
  )

  setColWidths(

    wb,

    nm,

    cols = seq_len(ncol(tab)),

    widths = 25
  )

  setRowHeights(

    wb,

    nm,

    rows = 1,

    heights = 40
  )

  classification_column <- which(

    names(tab) == "Final_Classification"
  )

  if (

    length(classification_column) == 1 &&

    nrow(tab) > 0

  ) {

    for (category in names(classification_styles)) {

      rows <- which(

        tab$Final_Classification == category

      ) + 1

      if (length(rows) > 0) {

        addStyle(

          wb,

          nm,

          style = classification_styles[[category]],

          rows = rows,

          cols = classification_column,

          gridExpand = TRUE,

          stack = TRUE
        )
      }
    }
  }
}

# Wider documentation columns.

setColWidths(

  wb,

  "Cohort_Definitions",

  cols = 3:4,

  widths = 75
)

setColWidths(

  wb,

  "Limitations",

  cols = 2,

  widths = 100
)

setColWidths(

  wb,

  "Membership_SHA256",

  cols = 3,

  widths = 75
)

setColWidths(

  wb,

  "Freeze_Information",

  cols = 2,

  widths = 85
)

output_workbook <- file.path(

  output_dir,

  "GBM_CNS5_Final_Resource.xlsx"
)

saveWorkbook(

  wb,

  output_workbook,

  overwrite = TRUE
)

# ============================================================
# 29. VERIFY EXPORTED PATIENT LISTS
# ============================================================

for (nm in names(cohort_tables)) {

  exported <- read.csv(

    file.path(

      output_dir,

      paste0(nm, "_Patient_IDs.csv")
    )
  )

  stopifnot(

    !anyDuplicated(exported$Patient_ID),

    identical(

      id_hash(exported$Patient_ID),

      id_hash(cohort_tables[[nm]]$Patient_ID)
    )
  )
}

# Save freeze record only after successful exports.

saveRDS(

  freeze_record,

  freeze_file
)

# ============================================================
# 30. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")

cat("          GBM-CNS5 FINAL COHORT FREEZE\n")

cat("============================================\n")

cat("\nFREEZE DATE:\n")

cat(freeze_date, "\n")

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nFINAL CLASSIFICATION\n\n")

print(

  as.data.frame(classification_total),

  row.names = FALSE
)

cat("\nFINAL RESEARCH COHORTS\n\n")

print(
  cohort_summary,
  row.names = FALSE
)

cat("\nDIAGNOSTIC ROUTES\n\n")

print(

  as.data.frame(route_total),

  row.names = FALSE
)

cat("\nPREVIOUS STUDY CORROBORATION\n\n")

print(

  benchmark_summary,

  row.names = FALSE
)

cat("\nMEMBERSHIP FINGERPRINTS\n\n")

print(

  membership_hashes,

  row.names = FALSE
)

cat("\nOUTPUT WORKBOOK:\n")

cat(output_workbook, "\n")

cat("\nFINAL CLASSIFICATION STATUS:\n")

cat("FROZEN\n")

cat("\nPrincipal GBM cohort: 387 patients\n")

cat("Conservative GBM cohort: 357 patients\n")

cat("Total population accounted for: 1133 cases\n")

cat("\nIMPORTANT:\n")

cat(

  "No existing patient classifications",

  "have been changed.\n"
)

cat(

  "No provisional patients have been promoted.\n"
)

cat(

  "The conservative cohort remains a separate",

  "sensitivity subset.\n"
)

cat(

  "Previous study agreement represents",

  "cross-study corroboration, not independent",

  "clinical validation.\n"
)

cat(

  "Use the frozen patient identifiers for all",

  "subsequent survival and biological analyses.\n"
)

cat(

  "\nGBM-CNS5 FINAL COHORT FREEZE",

  "COMPLETED SUCCESSFULLY\n"
)

cat("============================================\n")
