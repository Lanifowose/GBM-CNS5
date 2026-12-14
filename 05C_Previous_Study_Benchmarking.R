
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 05C_Previous_Study_Benchmarking.R
#
# PURPOSE:
# Patient-level benchmarking against:
# 1. Zakharova et al. (2023)
# 2. de Mendonca et al. (2025)
#
# Existing classification assignments remain unchanged.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(tidyr)
library(readxl)
library(openxlsx)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

input_dir <- "01_Raw_Data/Previous_Studies"

output_dir <- "05_Validation/Previous_Study_Benchmarking"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

classification_file <- paste0(
  "04_Classification/",
  "GBM_CNS5_Classified_Master.rds"
)

zakharova_file <- file.path(
  input_dir,
  "ijms-2057006_Table S2.xlsx"
)

mendonca_file <- file.path(
  input_dir,
  "Matrix_WHO2021.csv"
)

stopifnot(
  file.exists(classification_file),
  file.exists(zakharova_file),
  file.exists(mendonca_file)
)

master <- readRDS(classification_file)

zakharova_raw <- read_excel(
  zakharova_file,
  sheet = "Table S2"
)

mendonca_raw <- read.csv(
  mendonca_file,
  check.names = FALSE
)

# ============================================================
# 2. NORMALIZE PATIENT IDENTIFIERS
# ============================================================

normalize_id <- function(x) {
  toupper(trimws(as.character(x)))
}

zakharova_raw$Case_ID <- normalize_id(
  zakharova_raw$Case_ID
)

mendonca_raw$Patient_ID <- normalize_id(
  mendonca_raw$Patient_ID
)

stopifnot(
  nrow(master) == 1122,
  nrow(zakharova_raw) == 1122,
  nrow(mendonca_raw) == 1110,

  !anyDuplicated(master$Patient_ID),
  !anyDuplicated(zakharova_raw$Case_ID),
  !anyDuplicated(mendonca_raw$Patient_ID),

  !anyNA(master$Patient_ID),
  !anyNA(zakharova_raw$Case_ID),
  !anyNA(mendonca_raw$Patient_ID)
)

# ============================================================
# 3. MAP ZAKHAROVA CLASSIFICATION
# ============================================================

zakharova <- zakharova_raw %>%
  transmute(

    Patient_ID = Case_ID,

    Zakharova_Present = TRUE,

    Zakharova_Diagnosis = WHO_CNS5_diagnosis,

    Zakharova_Category = case_when(

      WHO_CNS5_diagnosis ==
        "Glioblastoma, IDH-wildtype. Grade 4." ~
        "GBM",

      WHO_CNS5_diagnosis == "NA. Grade NA." |
        is.na(WHO_CNS5_diagnosis) ~
        "Unclassified",

      TRUE ~ "Other_Glioma"
    )
  )

# ============================================================
# 4. MAP DE MENDONCA CLASSIFICATION
# ============================================================

mendonca <- mendonca_raw %>%
  transmute(

    Patient_ID,

    Mendonca_Present = TRUE,

    Mendonca_Diagnosis =
      classification.2021_complete.labels,

    Mendonca_Category = case_when(

      Mendonca_Diagnosis ==
        "glioblastoma_IDHwt" ~
        "GBM",

      Mendonca_Diagnosis == "unclassified" |
        is.na(Mendonca_Diagnosis) ~
        "Unclassified",

      TRUE ~ "Other_Glioma"
    )
  )

# Confirm all expected published GBM counts.

stopifnot(

  sum(zakharova$Zakharova_Category == "GBM") == 426,

  sum(mendonca$Mendonca_Category == "GBM") == 506
)

# ============================================================
# 5. CHECK POPULATION COVERAGE
# ============================================================

population_summary <- data.frame(

  Study = c(
    "Our study",
    "Zakharova 2023",
    "de Mendonca 2025"
  ),

  Total_Patients = c(
    nrow(master),
    nrow(zakharova),
    nrow(mendonca)
  ),

  GBM_Patients = c(
    sum(master$Cohort_CNS5_GBM_Supported),
    sum(zakharova$Zakharova_Category == "GBM"),
    sum(mendonca$Mendonca_Category == "GBM")
  ),

  Outside_Our_Population = c(
    0,
    sum(!zakharova$Patient_ID %in% master$Patient_ID),
    sum(!mendonca$Patient_ID %in% master$Patient_ID)
  )
)

stopifnot(
  all(population_summary$Outside_Our_Population == 0)
)

# ============================================================
# 6. INTEGRATE CLASSIFICATION DATA
# ============================================================

benchmark <- master %>%
  left_join(
    zakharova,
    by = "Patient_ID"
  ) %>%
  left_join(
    mendonca,
    by = "Patient_ID"
  ) %>%
  mutate(

    Zakharova_Present = coalesce(
      Zakharova_Present,
      FALSE
    ),

    Mendonca_Present = coalesce(
      Mendonca_Present,
      FALSE
    ),

    Zakharova_Category = if_else(
      Zakharova_Present,
      Zakharova_Category,
      "Absent"
    ),

    Mendonca_Category = if_else(
      Mendonca_Present,
      Mendonca_Category,
      "Absent"
    ),

    Zakharova_GBM =
      Zakharova_Category == "GBM",

    Mendonca_GBM =
      Mendonca_Category == "GBM",

    Both_Previous_GBM =
      Zakharova_GBM & Mendonca_GBM,

    At_Least_One_Previous_GBM =
      Zakharova_GBM | Mendonca_GBM,

    Previous_Alternative_Diagnosis =

      Zakharova_Category == "Other_Glioma" |

      Mendonca_Category == "Other_Glioma",

    Benchmark_Agreement = case_when(

      Both_Previous_GBM ~
        "Both_previous_studies",

      Zakharova_GBM ~
        "Zakharova_only",

      Mendonca_GBM ~
        "Mendonca_only",

      TRUE ~
        "Neither_previous_study"
    )
  )

stopifnot(
  nrow(benchmark) == nrow(master),
  !anyDuplicated(benchmark$Patient_ID)
)

# Confirm original data remain unchanged.

original_columns_preserved <- all(
  vapply(
    names(master),
    function(x) {
      identical(master[[x]], benchmark[[x]])
    },
    logical(1)
  )
)

stopifnot(original_columns_preserved)

# ============================================================
# 7. EXTRACT COMPARISON COHORTS
# ============================================================

supported <- benchmark %>%
  filter(Cohort_CNS5_GBM_Supported)

conservative <- benchmark %>%
  filter(Cohort_CNS5_Update11_Conservative)

supported_gbm <- supported %>%
  filter(TCGA_Project == "GBM")

supported_lgg <- supported %>%
  filter(TCGA_Project == "LGG")

stopifnot(

  nrow(supported) == 387,

  nrow(conservative) == 357,

  nrow(supported_gbm) == 339,

  nrow(supported_lgg) == 48,

  all(conservative$Patient_ID %in%
        supported$Patient_ID)
)

# ============================================================
# 8. CROSS-STUDY AGREEMENT SUMMARY
# ============================================================

summarize_agreement <- function(data, cohort_name) {

  n <- nrow(data)

  metrics <- c(
    "Zakharova GBM",
    "Mendonca GBM",
    "Both previous studies",
    "Zakharova only",
    "Mendonca only",
    "At least one previous study",
    "Neither previous study",
    "Previous alternative diagnosis",
    "Absent from Zakharova",
    "Absent from Mendonca"
  )

  counts <- c(

    sum(data$Zakharova_GBM),

    sum(data$Mendonca_GBM),

    sum(data$Both_Previous_GBM),

    sum(
      data$Zakharova_GBM &
        !data$Mendonca_GBM
    ),

    sum(
      data$Mendonca_GBM &
        !data$Zakharova_GBM
    ),

    sum(data$At_Least_One_Previous_GBM),

    sum(!data$At_Least_One_Previous_GBM),

    sum(data$Previous_Alternative_Diagnosis),

    sum(!data$Zakharova_Present),

    sum(!data$Mendonca_Present)
  )

  data.frame(

    Cohort = cohort_name,

    Metric = metrics,

    Patients = counts,

    Total = n,

    Percentage = round(
      100 * counts / n,
      2
    )
  )
}

agreement_summary <- bind_rows(

  summarize_agreement(
    supported,
    "Supported GBM"
  ),

  summarize_agreement(
    conservative,
    "Conservative GBM"
  ),

  summarize_agreement(
    supported_gbm,
    "Supported TCGA-GBM"
  ),

  summarize_agreement(
    supported_lgg,
    "Supported TCGA-LGG"
  )
)

# ============================================================
# 9. CLASSIFICATION CROSS-TABULATIONS
# ============================================================

zakharova_comparison <- benchmark %>%
  count(

    GBM_CNS5_Classification,

    Zakharova_Category,

    name = "Patients"

  ) %>%
  pivot_wider(

    names_from = Zakharova_Category,

    values_from = Patients,

    values_fill = 0
  )

mendonca_comparison <- benchmark %>%
  count(

    GBM_CNS5_Classification,

    Mendonca_Category,

    name = "Patients"

  ) %>%
  pivot_wider(

    names_from = Mendonca_Category,

    values_from = Patients,

    values_fill = 0
  )

# ============================================================
# 10. PATIENT-LEVEL OVERLAP
# ============================================================

overlap_summary <- supported %>%
  count(
    Benchmark_Agreement,
    name = "Patients"
  ) %>%
  mutate(
    Percentage = round(
      100 * Patients / nrow(supported),
      2
    )
  )

overlap_by_project <- supported %>%
  count(

    TCGA_Project,

    Benchmark_Agreement,

    name = "Patients"
  )

# ============================================================
# 11. COMPLETE GBM COHORT OVERLAP
# ============================================================

our_ids <- supported$Patient_ID

zakharova_ids <- zakharova$Patient_ID[
  zakharova$Zakharova_Category == "GBM"
]

mendonca_ids <- mendonca$Patient_ID[
  mendonca$Mendonca_Category == "GBM"
]

jaccard_comparison <- function(a, b, label) {

  shared <- length(intersect(a, b))

  combined <- length(union(a, b))

  data.frame(

    Comparison = label,

    Cohort_A = length(a),

    Cohort_B = length(b),

    Shared = shared,

    Union = combined,

    A_Only = length(setdiff(a, b)),

    B_Only = length(setdiff(b, a)),

    Jaccard_Index = shared / combined,

    Jaccard_Percentage = round(
      100 * shared / combined,
      2
    )
  )
}

jaccard_summary <- bind_rows(

  jaccard_comparison(
    our_ids,
    zakharova_ids,
    "Our study vs Zakharova"
  ),

  jaccard_comparison(
    our_ids,
    mendonca_ids,
    "Our study vs Mendonca"
  ),

  jaccard_comparison(
    zakharova_ids,
    mendonca_ids,
    "Zakharova vs Mendonca"
  )
)

# ============================================================
# 12. SEVEN MUTUALLY EXCLUSIVE OVERLAP REGIONS
# ============================================================

all_gbm_ids <- union(
  our_ids,
  union(zakharova_ids, mendonca_ids)
)

overlap_membership <- data.frame(

  Patient_ID = all_gbm_ids,

  Our_GBM =
    all_gbm_ids %in% our_ids,

  Zakharova_GBM =
    all_gbm_ids %in% zakharova_ids,

  Mendonca_GBM =
    all_gbm_ids %in% mendonca_ids

) %>%
  mutate(

    Overlap_Region = case_when(

      Our_GBM &
        Zakharova_GBM &
        Mendonca_GBM ~
        "All_three",

      Our_GBM &
        Zakharova_GBM ~
        "Our_and_Zakharova_only",

      Our_GBM &
        Mendonca_GBM ~
        "Our_and_Mendonca_only",

      Zakharova_GBM &
        Mendonca_GBM ~
        "Zakharova_and_Mendonca_only",

      Our_GBM ~
        "Our_only",

      Zakharova_GBM ~
        "Zakharova_only",

      TRUE ~
        "Mendonca_only"
    )
  )

three_study_overlap <- overlap_membership %>%
  count(
    Overlap_Region,
    name = "Patients"
  ) %>%
  complete(

    Overlap_Region = c(
      "All_three",
      "Our_and_Zakharova_only",
      "Our_and_Mendonca_only",
      "Zakharova_and_Mendonca_only",
      "Our_only",
      "Zakharova_only",
      "Mendonca_only"
    ),

    fill = list(Patients = 0)
  )

# ============================================================
# 13. REVERSE BENCHMARKING
# ============================================================

reverse_zakharova <- benchmark %>%
  filter(Zakharova_GBM) %>%
  count(
    GBM_CNS5_Classification,
    name = "Patients"
  ) %>%
  mutate(
    Previous_Study = "Zakharova 2023"
  )

reverse_mendonca <- benchmark %>%
  filter(Mendonca_GBM) %>%
  count(
    GBM_CNS5_Classification,
    name = "Patients"
  ) %>%
  mutate(
    Previous_Study = "de Mendonca 2025"
  )

reverse_summary <- bind_rows(

  reverse_zakharova,

  reverse_mendonca

) %>%
  group_by(Previous_Study) %>%
  mutate(

    Total_Previous_GBM = sum(Patients),

    Percentage = round(

      100 * Patients / Total_Previous_GBM,

      2
    )
  ) %>%
  ungroup()

# ============================================================
# 14. COMPACT PATIENT-LEVEL BENCHMARKING TABLE
# ============================================================

patient_columns <- c(

  "Patient_ID",
  "TCGA_Project",
  "Age_at_Diagnosis",
  "Ceccarelli_Histology",
  "Original_Histological_Grade",
  "Curated_IDH_Status",
  "Resolved_IDH_Status",
  "H3_Diagnostic_Status",
  "Reviewed_H3_Alteration",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Supported_Classification_Route",
  "GBM_CNS5_Classification",
  "Primary_Classification_Reason",
  "Diagnostic_Evidence_Gaps",
  "Cohort_CNS5_GBM_Supported",
  "Cohort_CNS5_Update11_Conservative",
  "Zakharova_Present",
  "Zakharova_Diagnosis",
  "Zakharova_Category",
  "Mendonca_Present",
  "Mendonca_Diagnosis",
  "Mendonca_Category",
  "Benchmark_Agreement",
  "Both_Previous_GBM",
  "At_Least_One_Previous_GBM",
  "Previous_Alternative_Diagnosis"
)

patient_benchmark <- benchmark %>%
  select(all_of(patient_columns))

supported_benchmark <- patient_benchmark %>%
  filter(Cohort_CNS5_GBM_Supported)

conservative_benchmark <- patient_benchmark %>%
  filter(Cohort_CNS5_Update11_Conservative)

# ============================================================
# 15. PARTIAL AGREEMENT AND DISCORDANCE
# ============================================================

partial_agreement <- supported_benchmark %>%
  filter(

    At_Least_One_Previous_GBM,

    !Both_Previous_GBM
  )

no_previous_support <- supported_benchmark %>%
  filter(!At_Least_One_Previous_GBM)

alternative_diagnoses <- supported_benchmark %>%
  filter(Previous_Alternative_Diagnosis)

previous_gbm_not_supported <- patient_benchmark %>%
  filter(

    At_Least_One_Previous_GBM,

    !Cohort_CNS5_GBM_Supported
  )

previous_gbm_exclusion <- previous_gbm_not_supported %>%
  filter(GBM_CNS5_Classification == "Non_GBM")

# ============================================================
# 16. SPECIFIC PATIENTS OF INTEREST
# ============================================================

priority_ids <- c(

  "TCGA-HT-7854",
  "TCGA-FG-5963",
  "TCGA-4W-AA9R",
  "TCGA-76-6283",
  "TCGA-RR-A6KB"
)

priority_patients <- patient_benchmark %>%
  filter(Patient_ID %in% priority_ids)

# ============================================================
# 17. DEFINING H3 HOTSPOT BENCHMARKING
# ============================================================

h3_hotspot_benchmark <- patient_benchmark %>%
  filter(
    !is.na(Reviewed_H3_Alteration)
  )

stopifnot(
  nrow(h3_hotspot_benchmark) == 5
)

h3_hotspot_summary <- data.frame(

  Study = c(

    "Our study",

    "Zakharova 2023",

    "de Mendonca 2025"
  ),

  H3_Hotspot_Patients = 5,

  Classified_as_GBM = c(

    sum(
      h3_hotspot_benchmark$
        Cohort_CNS5_GBM_Supported
    ),

    sum(
      h3_hotspot_benchmark$
        Zakharova_Category == "GBM"
    ),

    sum(
      h3_hotspot_benchmark$
        Mendonca_Category == "GBM"
    )
  )
)

# ============================================================
# 18. ORIGINAL STUDY EVIDENCE FOR H3 PATIENTS
# ============================================================

# Retain actual original Zakharova annotations,
# rather than relying exclusively on final diagnosis.

zakharova_h3_evidence <- zakharova_raw %>%
  filter(
    Case_ID %in%
      h3_hotspot_benchmark$Patient_ID
  )

mendonca_h3_evidence <- mendonca_raw %>%
  filter(
    Patient_ID %in%
      h3_hotspot_benchmark$Patient_ID
  )

# ============================================================
# 19. MISSING PATIENTS IN PREVIOUS DATASETS
# ============================================================

missing_previous <- patient_benchmark %>%
  filter(
    !Zakharova_Present |
      !Mendonca_Present
  )

# ============================================================
# 20. QUALITY CONTROL SUMMARY
# ============================================================

qc_summary <- data.frame(

  Metric = c(

    "Original_study_population",

    "Zakharova_population",

    "Mendonca_population",

    "Supported_GBM_population",

    "Conservative_GBM_population",

    "Supported_matched_to_Zakharova",

    "Supported_matched_to_Mendonca",

    "Supported_GBM_in_Zakharova",

    "Supported_GBM_in_Mendonca",

    "Supported_GBM_in_both",

    "Supported_GBM_in_at_least_one",

    "Supported_without_previous_GBM_assignment",

    "Supported_with_previous_alternative_diagnosis",

    "Conservative_GBM_in_both",

    "Conservative_GBM_in_at_least_one",

    "H3_hotspot_patients",

    "H3_hotspot_GBM_in_Zakharova",

    "H3_hotspot_GBM_in_Mendonca",

    "Original_columns_preserved",

    "Existing_classifications_changed"
  ),

  Count = c(

    nrow(master),

    nrow(zakharova),

    nrow(mendonca),

    nrow(supported),

    nrow(conservative),

    sum(supported$Zakharova_Present),

    sum(supported$Mendonca_Present),

    sum(supported$Zakharova_GBM),

    sum(supported$Mendonca_GBM),

    sum(supported$Both_Previous_GBM),

    sum(supported$At_Least_One_Previous_GBM),

    nrow(no_previous_support),

    nrow(alternative_diagnoses),

    sum(conservative$Both_Previous_GBM),

    sum(conservative$At_Least_One_Previous_GBM),

    nrow(h3_hotspot_benchmark),

    sum(h3_hotspot_benchmark$Zakharova_Category ==
          "GBM"),

    sum(h3_hotspot_benchmark$Mendonca_Category ==
          "GBM"),

    as.integer(original_columns_preserved),

    0
  )
)

# ============================================================
# 21. DATA SOURCE DOCUMENTATION
# ============================================================

references <- data.frame(

  Study = c(

    "Zakharova et al. (2023)",

    "de Mendonca et al. (2025)"
  ),

  DOI = c(

    "10.3390/ijms24010157",

    "10.1038/s41597-025-05117-2"
  ),

  Dataset = c(

    "ijms-2057006_Table S2.xlsx",

    "Matrix_WHO2021.csv"
  ),

  Identifier = c(

    "Case_ID",

    "Patient_ID"
  ),

  Classification_Column = c(

    "WHO_CNS5_diagnosis",

    "classification.2021_complete.labels"
  ),

  Interpretation = c(

    "Published WHO CNS5 patient-level classification",

    "Published WHO 2021 patient-level classification"
  )
)

benchmark_policy <- data.frame(

  Principle = c(

    "Primary comparison cohort",

    "Conservative comparison cohort",

    "Unclassified patients",

    "Absent patients",

    "Alternative diagnosis",

    "Cross-study agreement",

    "Reverse benchmarking",

    "Provisional patients",

    "Classification changes"
  ),

  Decision = c(

    "387 internally validated supported GBM patients",

    "357 patients assessed separately",

    "Not equivalent to non-GBM",

    "Not equivalent to unclassified or non-GBM",

    "Retain as explicit diagnostic discordance",

    "Corroboration using overlapping TCGA data",

    "Compare complete previous GBM lists against ours",

    "No additional evidence-seeking or promotion",

    "No classifications changed during benchmarking"
  )
)

# ============================================================
# 22. FINAL REPORT TABLES
# ============================================================

report_tables <- list(

  QC_Summary =
    qc_summary,

  Population_Summary =
    population_summary,

  Agreement_Summary =
    agreement_summary,

  Zakharova_Comparison =
    zakharova_comparison,

  Mendonca_Comparison =
    mendonca_comparison,

  Supported_Overlap =
    overlap_summary,

  Overlap_By_Project =
    overlap_by_project,

  Jaccard_Summary =
    jaccard_summary,

  Three_Study_Overlap =
    three_study_overlap,

  Overlap_Membership =
    overlap_membership,

  Reverse_Benchmarking =
    reverse_summary,

  Partial_Agreement =
    partial_agreement,

  No_Previous_Support =
    no_previous_support,

  Alternative_Diagnoses =
    alternative_diagnoses,

  Previous_GBM_Not_Supported =
    previous_gbm_not_supported,

  Previous_GBM_Exclusions =
    previous_gbm_exclusion,

  Priority_Patients =
    priority_patients,

  H3_Hotspot_Benchmark =
    h3_hotspot_benchmark,

  H3_Hotspot_Summary =
    h3_hotspot_summary,

  Zakharova_H3_Evidence =
    zakharova_h3_evidence,

  Mendonca_H3_Evidence =
    mendonca_h3_evidence,

  Missing_Previous_Records =
    missing_previous,

  Supported_Benchmark =
    supported_benchmark,

  Conservative_Benchmark =
    conservative_benchmark,

  Patient_Benchmark =
    patient_benchmark,

  References =
    references,

  Benchmark_Policy =
    benchmark_policy
)

# ============================================================
# 23. EXPORT CSV AND RDS FILES
# ============================================================

for (nm in names(report_tables)) {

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

saveRDS(

  benchmark,

  file.path(
    output_dir,
    "GBM_CNS5_Benchmarking_Master.rds"
  )
)

saveRDS(

  report_tables,

  file.path(
    output_dir,
    "GBM_CNS5_Benchmarking_Tables.rds"
  )
)

# ============================================================
# 24. GENERATE EXCEL WORKBOOK
# ============================================================

wb <- createWorkbook()

header_style <- createStyle(

  fontColour = "#FFFFFF",

  fgFill = "#203864",

  textDecoration = "bold",

  wrapText = TRUE,

  valign = "center"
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

    widths = 26
  )

  setRowHeights(

    wb,

    nm,

    rows = 1,

    heights = 40
  )
}

output_workbook <- file.path(

  output_dir,

  "05C_Previous_Study_Benchmarking.xlsx"
)

saveWorkbook(

  wb,

  output_workbook,

  overwrite = TRUE
)

# ============================================================
# 25. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")

cat("       GBM-CNS5 BENCHMARKING REPORT\n")

cat("============================================\n")

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nPRINCIPAL COHORT AGREEMENT\n\n")

print(

  as.data.frame(

    agreement_summary %>%
      filter(Cohort == "Supported GBM")
  ),

  row.names = FALSE
)

cat("\nCONSERVATIVE COHORT AGREEMENT\n\n")

print(

  as.data.frame(

    agreement_summary %>%
      filter(Cohort == "Conservative GBM")
  ),

  row.names = FALSE
)

cat("\nJACCARD SIMILARITY\n\n")

print(
  jaccard_summary,
  row.names = FALSE
)

cat("\nTHREE STUDY OVERLAP\n\n")

print(

  as.data.frame(three_study_overlap),

  row.names = FALSE
)

cat("\nH3 HOTSPOT BENCHMARKING\n\n")

print(

  h3_hotspot_summary,

  row.names = FALSE
)

cat("\nSUPPORTED PATIENTS WITHOUT PREVIOUS SUPPORT:\n")

cat(nrow(no_previous_support), "\n")

cat("\nSUPPORTED PATIENTS WITH ALTERNATIVE DIAGNOSIS:\n")

cat(nrow(alternative_diagnoses), "\n")

cat("\nOUTPUT WORKBOOK:\n")

cat(output_workbook, "\n")

cat("\nIMPORTANT:\n")

cat(
  "Previous study agreement represents",
  "cross-study corroboration, not independent",
  "clinical validation.\n"
)

cat(
  "Unclassified and absent patients",
  "are not treated as non-GBM.\n"
)

cat(
  "Provisional patients have not",
  "been investigated or promoted.\n"
)

cat(
  "Original classifications remain unchanged.\n"
)

cat(
  "\nGBM-CNS5 PREVIOUS STUDY BENCHMARKING",
  "COMPLETED SUCCESSFULLY\n"
)

cat("============================================\n")
