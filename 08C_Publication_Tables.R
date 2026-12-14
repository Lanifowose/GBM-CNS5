
# ============================================================
# GBM-CNS5 PROJECT
# SCRIPT: 08C_Publication_Tables.R
#
# PURPOSE:
# Generate publication-ready main and supplementary tables
# for the GBM-CNS5 Data Descriptor manuscript.
#
# No patient reclassification.
# No survival analysis.
# No downstream biological analysis.
# No modification of frozen resource files.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

# ============================================================
# 1. PACKAGES
# ============================================================

library(openxlsx)
library(dplyr)
library(tidyr)
library(stringr)

options(stringsAsFactors = FALSE)

# ============================================================
# 2. INPUT FILES
# ============================================================

input_files <- c(

  Audit = paste0(
    "05_Validation/Final_Resource_Audit/",
    "08A_Final_Data_Resource_Audit.xlsx"
  ),

  Resource = paste0(
    "09_Final_Resource/",
    "GBM_CNS5_Final_Resource.xlsx"
  ),

  Classification = paste0(
    "04_Classification/",
    "04_GBM_CNS5_Classification.xlsx"
  )
)

stopifnot(
  all(file.exists(input_files))
)

# ============================================================
# 3. OUTPUT DIRECTORIES
# ============================================================

output_dir <- "08_Tables/Data_Descriptor"

main_dir <- file.path(
  output_dir,
  "Main_Tables"
)

supp_dir <- file.path(
  output_dir,
  "Supplementary_Tables"
)

qc_dir <- file.path(
  output_dir,
  "Quality_Control"
)

for (p in c(
  output_dir,
  main_dir,
  supp_dir,
  qc_dir
)) {

  dir.create(
    p,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# ============================================================
# 4. LOCAL TEMPORARY INPUT COPIES
# ============================================================

local_dir <- tempfile(
  "GBM_CNS5_Publication_Tables_"
)

dir.create(local_dir)

local_files <- file.path(
  local_dir,
  basename(input_files)
)

names(local_files) <- names(input_files)

stopifnot(

  all(

    file.copy(

      input_files,

      local_files,

      overwrite = TRUE
    )
  )
)

read_audit <- function(sheet) {

  read.xlsx(
    local_files[["Audit"]],
    sheet = sheet
  )
}

read_resource <- function(sheet) {

  read.xlsx(
    local_files[["Resource"]],
    sheet = sheet
  )
}

read_classification <- function(sheet) {

  read.xlsx(
    local_files[["Classification"]],
    sheet = sheet
  )
}

# ============================================================
# 5. LOAD VALIDATED DATA
# ============================================================

resource <- read_resource(
  "Complete_Patient_Resource"
)

principal <- read_resource(
  "Principal_GBM"
)

conservative <- read_resource(
  "Conservative_GBM"
)

recovered <- read_resource(
  "Recovered_LGG"
)

rules <- read_classification(
  "Classification_Rules"
)

qc <- read_audit(
  "QC_Summary"
)

audit_checks <- read_audit(
  "All_Audit_Checks"
)

coverage <- read_audit(
  "Population_Coverage"
)

classification_total <- read_audit(
  "Classification_Total"
)

classification_project <- read_audit(
  "Classification_By_Project"
)

cohorts <- read_audit(
  "Cohort_Summary"
)

routes <- read_audit(
  "Diagnostic_Routes"
)

routes_project <- read_audit(
  "Routes_By_Project"
)

markers <- read_audit(
  "Diagnostic_Markers"
)

evidence_status <- read_audit(
  "Evidence_Status"
)

uncertainty <- read_audit(
  "Uncertainty_Summary"
)

benchmark <- read_audit(
  "Benchmark_Summary"
)

reverse_benchmark <- read_audit(
  "Reverse_Benchmarking"
)

overlap <- read_audit(
  "Three_Study_Overlap"
)

jaccard <- read_audit(
  "Jaccard_Summary"
)

membership_hashes <- read_audit(
  "Membership_SHA256"
)

withheld <- read_audit(
  "Conservative_Withheld"
)

withheld_reasons <- read_audit(
  "Withheld_Reasons"
)

h3_hotspots <- read_audit(
  "H3_Hotspot_Audit"
)

partial_agreement <- read_audit(
  "Partial_Agreement"
)

previous_not_supported <- read_audit(
  "Previous_GBM_Not_Supported"
)

dictionary_inventory <- read_audit(
  "Dictionary_Inventory"
)

limitations <- read_audit(
  "Limitations"
)

export_membership <- read_audit(
  "Export_Membership"
)

recovered_summary <- read_audit(
  "Recovered_LGG_Summary"
)

source_inventory <- read_audit(
  "Upstream_Source_Inventory"
)

cohort_definitions <- read_resource(
  "Cohort_Definitions"
)

# ============================================================
# 6. INITIAL QUALITY CONTROL
# ============================================================

get_qc <- function(metric) {

  result <- qc$Count[
    qc$Metric == metric
  ]

  stopifnot(
    length(result) == 1
  )

  as.numeric(result)
}

stopifnot(

  get_qc(
    "Final_resource_audit_passed"
  ) == 1,

  get_qc(
    "Failed_checks"
  ) == 0,

  nrow(resource) == 1133,

  ncol(resource) == 50,

  !anyDuplicated(resource$Patient_ID),

  nrow(principal) == 387,

  nrow(conservative) == 357,

  nrow(recovered) == 48,

  nrow(withheld) == 30,

  nrow(h3_hotspots) == 5,

  nrow(rules) == 14,

  nrow(audit_checks) == 121,

  all(audit_checks$Status == "PASS"),

  nrow(dictionary_inventory) == 50
)

cat(
  "All validated input tables loaded successfully.\n"
)

# ============================================================
# 7. HELPER FUNCTIONS
# ============================================================

fmt_n_pct <- function(n, denominator) {

  if (length(denominator) == 1L) {
    denominator <- rep(denominator, length(n))
  }

  stopifnot(length(n) == length(denominator))

  result <- rep(NA_character_, length(n))

  valid <- !is.na(n) &
    !is.na(denominator) &
    denominator > 0

  result[valid] <- sprintf(
    "%d (%.2f%%)",
    n[valid],
    100 * n[valid] / denominator[valid]
  )

  result
}

class_labels <- c(

  "CNS5_GBM_Supported" =
    "Supported GBM",

  "CNS5_GBM_Provisional" =
    "Provisional GBM",

  "Non_GBM" =
    "Non-GBM",

  "Unresolved" =
    "Unresolved",

  "Not_Assessed" =
    "Not assessed"
)

cohort_labels <- c(

  "GBM_CNS5_Principal" =
    "Principal GBM",

  "GBM_CNS5_Conservative" =
    "Conservative GBM",

  "GBM_CNS5_Expanded" =
    "Expanded GBM",

  "GBM_CNS5_Provisional" =
    "Provisional GBM",

  "Recovered_LGG" =
    "Recovered TCGA-LGG",

  "Legacy_TCGA_GBM" =
    "Legacy TCGA-GBM",

  "IDH_WT_Legacy_GBM" =
    "IDH-wildtype legacy TCGA-GBM",

  "Non_GBM" =
    "Non-GBM",

  "Unresolved" =
    "Unresolved",

  "Not_Assessed" =
    "Not assessed"
)

route_labels <- c(

  "Combined" =
    "Historical histological proxy and molecular evidence",

  "Histological" =
    "Historical histological proxy alone",

  "Molecular" =
    "Molecular evidence"
)

replace_labels <- function(x, mapping) {

  x <- as.character(x)

  replacement <- unname(mapping[x])

  ifelse(
    is.na(replacement),
    x,
    replacement
  )
}

class_order <- unname(
  class_labels
)

mendonca <- "de Mendon\u00e7a"

# ============================================================
# MAIN TABLE 1
# DATA SOURCES AND PROVENANCE
# ============================================================

# Source descriptions represent documented methodological
# roles. They are not newly inferred diagnostic evidence.
#
# Brennan et al. (2013) is excluded because preliminary
# inspection did not contribute to the final evidence matrix.

table1 <- data.frame(

  Source = c(

    "Genomic Data Commons (GDC)",

    "Ceccarelli et al. (2016)",

    "cBioPortal PanCancer Atlas",

    paste0(
      mendonca,
      " et al. (2025)"
    ),

    "Zakharova et al. (2023)",

    paste0(
      mendonca,
      " et al. (2025)"
    )
  ),

  Resource = c(

    "TCGA-GBM and TCGA-LGG case inventory",

    "TCGA diffuse glioma discovery dataset",

    "TCGA-GBM and TCGA-LGG PanCancer Atlas datasets",

    "Published patient-level IDH annotations",

    "Published WHO 2021-aligned classifications",

    "Published contemporary glioma classifications"
  ),

  Evidence_Extracted = c(

    paste(
      "TCGA patient identifier,",
      "GDC case identifier,",
      "project and disease type"
    ),

    paste(
      "Histology, grade,",
      "curated IDH and",
      "molecular diagnostic annotations"
    ),

    paste(
      "Clinical annotations,",
      "mutation records, sequencing participation",
      "and copy-number evidence"
    ),

    "Additional published IDH annotations",

    "Published patient-level diagnostic categories",

    "Published patient-level diagnostic categories"
  ),

  Workflow_Role = c(

    "Population inventory",

    "Primary curated diagnostic evidence",

    "Complementary diagnostic evidence",

    "Targeted secondary evidence review",

    "Previous study benchmarking",

    "Previous study benchmarking"
  ),

  Qualification = c(

    paste(
      "Eleven registered cases",
      "remained unassessed"
    ),

    paste(
      "Historical histology used as a proxy;",
      "curated molecular annotation limitations retained"
    ),

    paste(
      "Sequencing participation does not",
      "establish locus-specific callability"
    ),

    paste(
      "Unverified additional IDH annotations",
      "do not independently establish",
      "supported GBM eligibility"
    ),

    paste(
      "Cross-study comparison;",
      "not an independent clinical gold standard"
    ),

    paste(
      "Also contributed secondary IDH evidence;",
      "benchmarking is not fully independent"
    )
  )
)

# Supplementary provenance manifest:
# preserve actual upstream file records.

table1_provenance <- source_inventory

# ============================================================
# MAIN TABLE 2
# OPERATIONAL CLASSIFICATION RULES
# ============================================================

# Retain the original documented rules without
# silently changing their scientific meaning.

table2 <- rules %>%

  rename(

    Rule_ID = Rule,

    Diagnostic_Evidence = Evidence,

    Operational_Decision = Decision
  )

# Additional interpretation notes.

table2_notes <- data.frame(

  Topic = c(

    "Scope",

    "IDH evidence",

    "H3 evidence",

    "Historical histology",

    "TERT promoter",

    "EGFR amplification",

    "Chromosome 7/10",

    "Methylation and transcriptional annotations",

    "Conservative subset"
  ),

  Interpretation = c(

    paste(
      "Retrospective research classification,",
      "not a new clinical diagnosis."
    ),

    paste(
      "Documented IDH wildtype is required",
      "for principal cohort inclusion.",
      "G-CIMP and transcriptional subtype",
      "are not used to infer IDH status."
    ),

    paste(
      "Sequencing participation without a",
      "reported defining H3 hotspot supports",
      "operational inclusion but does not",
      "establish definitive H3 wildtype status."
    ),

    paste(
      "Historical GBM diagnosis is a proxy",
      "for qualifying grade 4 histological features."
    ),

    "Documented promoter mutation qualifies.",

    "Documented high-level amplification qualifies.",

    paste(
      "Unverified curated combined +7/-10",
      "cannot alone establish supported GBM."
    ),

    paste(
      "Alternative methylation indicators",
      "are retained for review;",
      "transcriptional subtype is not used",
      "to determine primary eligibility."
    ),

    paste(
      "Additional study-specific caution rules",
      "informed by cIMPACT-NOW Update 11.",
      "Not a separate formal WHO diagnosis."
    )
  )
)

# ============================================================
# MAIN TABLE 3
# PATIENT CLASSIFICATION AND COHORT COMPOSITION
# ============================================================

# ============================================================
# 8. TABLE 3A: POPULATION COVERAGE
# ============================================================

table3a <- coverage %>%

  transmute(

    Population = GDC_Project,

    Registered_Patients = Registered,

    Assessed_Patients = Assessed,

    Not_Assessed = Not_Assessed,

    Coverage_Percent = Coverage_Percent
  )

# ============================================================
# 9. TABLE 3B: FINAL CLASSIFICATION OUTCOMES
# ============================================================

classification_counts <- resource %>%

  transmute(

    Project = GDC_Project,

    Classification = replace_labels(

      Final_Classification,

      class_labels
    )
  ) %>%

  count(

    Project,

    Classification,

    name = "Patients"
  ) %>%

  complete(

    Project = c(
      "TCGA-GBM",
      "TCGA-LGG"
    ),

    Classification = class_order,

    fill = list(
      Patients = 0
    )
  )

classification_wide <- classification_counts %>%

  pivot_wider(

    names_from = Project,

    values_from = Patients,

    values_fill = 0
  ) %>%

  mutate(

    Total = `TCGA-GBM` +
      `TCGA-LGG`,

    Classification = factor(

      Classification,

      levels = class_order
    )
  ) %>%

  arrange(Classification)

n_gbm <- sum(
  classification_wide$`TCGA-GBM`
)

n_lgg <- sum(
  classification_wide$`TCGA-LGG`
)

n_total <- nrow(resource)

table3b <- classification_wide %>%

  transmute(

    Classification = as.character(
      Classification
    ),

    TCGA_GBM = fmt_n_pct(

      `TCGA-GBM`,

      n_gbm
    ),

    TCGA_LGG = fmt_n_pct(

      `TCGA-LGG`,

      n_lgg
    ),

    Combined = fmt_n_pct(

      Total,

      n_total
    )
  )

table3b <- bind_rows(

  table3b,

  data.frame(

    Classification = "Total",

    TCGA_GBM = fmt_n_pct(
      n_gbm, n_gbm
    ),

    TCGA_LGG = fmt_n_pct(
      n_lgg, n_lgg
    ),

    Combined = fmt_n_pct(
      n_total, n_total
    )
  )
)

# ============================================================
# 10. TABLE 3C: RESEARCH COHORT COMPOSITION
# ============================================================

table3c <- cohorts %>%

  transmute(

    Cohort = replace_labels(

      Cohort,

      cohort_labels
    ),

    Patients = Total,

    TCGA_GBM = TCGA_GBM,

    TCGA_LGG = TCGA_LGG,

    Percent_From_TCGA_LGG = round(

      100 * TCGA_LGG / Total,

      2
    )
  )

# ============================================================
# 11. TABLE 3D: CONSERVATIVE SUBSET
# ============================================================

table3d <- principal %>%

  group_by(GDC_Project) %>%

  summarise(

    Principal_Patients = n(),

    Conservative_Patients = sum(

      Frozen_Conservative_GBM == TRUE,

      na.rm = TRUE
    ),

    .groups = "drop"
  ) %>%

  mutate(

    Withheld_From_Subset =

      Principal_Patients -
      Conservative_Patients
  )

table3d <- bind_rows(

  table3d,

  data.frame(

    GDC_Project = "Total",

    Principal_Patients = sum(
      table3d$Principal_Patients
    ),

    Conservative_Patients = sum(
      table3d$Conservative_Patients
    ),

    Withheld_From_Subset = sum(
      table3d$Withheld_From_Subset
    )
  )
) %>%

  mutate(

    Retained_Percent = round(

      100 *
        Conservative_Patients /
        Principal_Patients,

      2
    ),

    Withheld_Percent = round(

      100 *
        Withheld_From_Subset /
        Principal_Patients,

      2
    )
  )

# ============================================================
# MAIN TABLE 4
# DIAGNOSTIC EVIDENCE AND UNCERTAINTY
# ============================================================

# ============================================================
# 12. TABLE 4A: SUPPORTED DIAGNOSTIC ROUTES
# ============================================================

table4a <- routes %>%

  transmute(

    Diagnostic_Route = replace_labels(

      Supported_Classification_Route,

      route_labels
    ),

    Patients,

    Percentage
  )

table4a <- bind_rows(

  table4a,

  data.frame(

    Diagnostic_Route = "Total",

    Patients = sum(table4a$Patients),

    Percentage = 100
  )
)

# ============================================================
# 13. TABLE 4B: MOLECULAR DIAGNOSTIC MARKERS
# ============================================================

table4b <- markers %>%

  transmute(

    Cohort = replace_labels(

      Cohort,

      cohort_labels
    ),

    Marker = Diagnostic_Marker,

    Total_Patients = Total,

    Positive_Annotation = Positive,

    Negative_Annotation = Negative,

    Unknown_or_Unverified =

      Unknown_or_Unverified,

    Evaluable_Annotations = Evaluable,

    Positive_Percent_All =

      Positive_Percent_All,

    Positive_Percent_Evaluable =

      Positive_Percent_Evaluable
  )

# ============================================================
# 14. TABLE 4C: IDH AND H3 EVIDENCE
# ============================================================

table4c <- evidence_status %>%

  filter(

    Variable %in% c(

      "Resolved_IDH_Status",

      "Classification_H3_Status"
    )
  ) %>%

  mutate(

    Cohort = replace_labels(

      Cohort,

      cohort_labels
    ),

    Variable = recode(

      Variable,

      "Resolved_IDH_Status" =
        "Resolved IDH status",

      "Classification_H3_Status" =
        "H3 diagnostic evidence"
    ),

    Status = recode(

      Status,

      "Sequencing_supported_no_hotspot" =
        "Sequencing supported; no reported defining hotspot",

      "Defining_hotspot_detected" =
        "Defining hotspot detected",

      "Nonhotspot_variant_reported" =
        "Non-hotspot variant reported",

      "Pending_source_verification" =
        "Pending source verification",

      "Review_required" =
        "Review required"
    )
  )

# ============================================================
# 15. TABLE 4D: CLASSIFICATION UNCERTAINTY
# ============================================================

table4d <- uncertainty %>%

  group_by(Final_Classification) %>%

  mutate(

    Category_Total = sum(Patients),

    Percent_Within_Category = round(

      100 * Patients / Category_Total,

      2
    )
  ) %>%

  ungroup() %>%

  transmute(

    Classification = replace_labels(

      Final_Classification,

      class_labels
    ),

    Classification_Reason =

      Final_Classification_Reason,

    Patients,

    Category_Total,

    Percent_Within_Category
  )

# ============================================================
# 16. TABLE 4E: RECOVERED LGG EVIDENCE
# ============================================================

# Calculate documented positive-evidence overlap
# directly from the frozen recovered cohort.

tert_positive <- recovered$TERT_Promoter_Status ==
  "Mutant"

egfr_positive <- recovered$EGFR_Amplification_Status ==
  "Amplified"

tert_positive[is.na(tert_positive)] <- FALSE

egfr_positive[is.na(egfr_positive)] <- FALSE

table4e <- data.frame(

  Diagnostic_Evidence = c(

    "TERT positive without documented EGFR amplification",

    "EGFR positive without documented TERT mutation",

    "Both TERT mutation and EGFR amplification",

    "At least one accepted molecular feature",

    "Curated +7/-10 positive annotation"
  ),

  Patients = c(

    sum(

      tert_positive &
        !egfr_positive
    ),

    sum(

      egfr_positive &
        !tert_positive
    ),

    sum(

      tert_positive &
        egfr_positive
    ),

    sum(

      tert_positive |
        egfr_positive
    ),

    sum(

      recovered$Chr7_10_Curated_Status ==
        "Positive",

      na.rm = TRUE
    )
  )
)

table4e <- table4e %>%

  mutate(

    Denominator = nrow(recovered),

    Percentage = round(

      100 * Patients / Denominator,

      2
    )
  )

# ============================================================
# 17. TABLE 4F: CONSERVATIVE REVIEW REASONS
# ============================================================

table4f <- withheld_reasons %>%

  transmute(

    Original_TCGA_Project = GDC_Project,

    Recorded_Review_Reason =

      Update11_Review_Reason,

    Patients,

    Percent_Of_Withheld = round(

      100 * Patients / nrow(withheld),

      2
    )
  )

# ============================================================
# MAIN TABLE 5
# TECHNICAL VALIDATION AND BENCHMARKING
# ============================================================

# ============================================================
# 18. TABLE 5A: TECHNICAL VALIDATION
# ============================================================

table5a <- data.frame(

  Validation_Parameter = c(

    "Technical audit checks passed",

    "Failed technical audit checks",

    "Critical failures",

    "Principal diagnostic evidence audit",

    "Frozen membership hashes verified",

    "Public resource field mismatches",

    "Master CSV field mismatches",

    "Existing classifications changed",

    "Principal patients corroborated by at least one previous study"
  ),

  Observed = c(

    get_qc("Passed_checks"),

    get_qc("Failed_checks"),

    get_qc("Critical_failures"),

    get_qc("Principal_diagnostic_audit_pass"),

    get_qc("Membership_hashes_passed"),

    get_qc("Resource_field_mismatches"),

    get_qc("Master_CSV_field_mismatches"),

    get_qc("Existing_classifications_changed_by_script"),

    get_qc("Principal_previous_study_corroboration")
  ),

  Expected = c(

    get_qc("Total_audit_checks"),

    0,

    0,

    nrow(principal),

    10,

    0,

    0,

    0,

    nrow(principal)
  )
)

table5a <- table5a %>%

  mutate(

    Status = ifelse(

      Observed == Expected,

      "PASS",

      "FAIL"
    )
  )

# ============================================================
# 19. TABLE 5B: PREVIOUS STUDY AGREEMENT
# ============================================================

table5b <- benchmark %>%

  transmute(

    Cohort = replace_labels(

      Cohort,

      cohort_labels
    ),

    Patients = Total,

    Zakharova_GBM = fmt_n_pct(

      Zakharova_GBM,

      Total
    ),

    Mendonca_GBM = fmt_n_pct(

      Mendonca_GBM,

      Total
    ),

    Both_Previous_Studies = fmt_n_pct(

      Both_Previous,

      Total
    ),

    At_Least_One_Previous_Study = fmt_n_pct(

      At_Least_One_Previous,

      Total
    ),

    Alternative_Diagnosis =

      Alternative_Diagnosis
  )

# ============================================================
# 20. TABLE 5C: REVERSE BENCHMARKING
# ============================================================

table5c_long <- reverse_benchmark %>%

  mutate(

    Classification = replace_labels(

      Final_Classification,

      class_labels
    )
  ) %>%

  select(

    Previous_Study,

    Classification,

    Patients
  ) %>%

  group_by(Previous_Study) %>%

  mutate(

    Study_Total = sum(Patients),

    Count_Percent = fmt_n_pct(

      Patients,

      Study_Total
    )
  ) %>%

  ungroup()

table5c <- table5c_long %>%

  select(

    Classification,

    Previous_Study,

    Count_Percent
  ) %>%

  pivot_wider(

    names_from = Previous_Study,

    values_from = Count_Percent
  ) %>%

  mutate(

    Classification = factor(

      Classification,

      levels = class_order
    )
  ) %>%

  arrange(Classification)

table5c$Classification <- as.character(

  table5c$Classification
)

# ============================================================
# 21. TABLE 5D: THREE-STUDY OVERLAP
# ============================================================

intersection_labels <- c(

  "All_three" =
    "All three studies",

  "Our_and_Zakharova_only" =
    "Principal cohort and Zakharova only",

  "Our_and_Mendonca_only" =
    "Principal cohort and de Mendonca only",

  "Zakharova_and_Mendonca_only" =
    "Zakharova and de Mendonca only",

  "Zakharova_only" =
    "Zakharova only",

  "Mendonca_only" =
    "de Mendonca only",

  "Our_only" =
    "Principal cohort only"
)

table5d <- overlap %>%

  transmute(

    Intersection = replace_labels(

      Region,

      intersection_labels
    ),

    Patients
  )

table5d <- bind_rows(

  table5d,

  data.frame(

    Intersection = "Total union",

    Patients = sum(table5d$Patients)
  )
)

# ============================================================
# 22. TABLE 5E: JACCARD AGREEMENT
# ============================================================

table5e <- jaccard

# ============================================================
# SUPPLEMENTARY TABLES
# ============================================================

# ============================================================
# 23. SUPPLEMENTARY TABLE S1
# COMPLETE CLASSIFICATION REASONS
# ============================================================

supp1 <- resource %>%

  count(

    GDC_Project,

    Final_Classification,

    Final_Classification_Reason,

    name = "Patients"
  ) %>%

  group_by(

    GDC_Project,

    Final_Classification
  ) %>%

  mutate(

    Category_Total = sum(Patients),

    Percent_Within_Category = round(

      100 * Patients / Category_Total,

      2
    )
  ) %>%

  ungroup() %>%

  arrange(

    GDC_Project,

    Final_Classification,

    desc(Patients)
  )

# ============================================================
# 24. SUPPLEMENTARY TABLE S2
# RECOVERED TCGA-LGG PATIENTS
# ============================================================

supp2 <- recovered %>%

  select(

    Patient_ID,

    GDC_Project,

    Age_at_Diagnosis,

    Ceccarelli_Histology,

    Original_Histological_Grade,

    Resolved_IDH_Status,

    Classification_H3_Status,

    Primary_Sequencing_Available,

    H3_Callability_Confirmed,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    Chr7_10_Method_Verified,

    Supported_Classification_Route,

    Positive_GBM_Evidence,

    Diagnostic_Evidence_Gaps,

    Final_Classification,

    Update11_Review_Required,

    Update11_Review_Reason,

    Methylation_Review_Only,

    Frozen_Principal_GBM,

    Frozen_Conservative_GBM
  ) %>%

  arrange(Patient_ID)

# ============================================================
# 25. SUPPLEMENTARY TABLE S3
# PATIENTS WITHHELD FROM CONSERVATIVE SUBSET
# ============================================================

supp3 <- withheld %>%

  arrange(

    GDC_Project,

    Patient_ID
  )

# ============================================================
# 26. SUPPLEMENTARY TABLE S4
# H3 HOTSPOT DISCREPANCIES
# ============================================================

supp4 <- h3_hotspots %>%

  arrange(Patient_ID)

# ============================================================
# 27. SUPPLEMENTARY TABLE S5A
# PRINCIPAL COHORT PARTIAL STUDY AGREEMENT
# ============================================================

supp5a <- partial_agreement %>%

  arrange(Patient_ID)

# ============================================================
# 28. SUPPLEMENTARY TABLE S5B
# PREVIOUS GBM PATIENTS NOT SUPPORTED
# ============================================================

supp5b <- previous_not_supported %>%

  arrange(

    Final_Classification,

    Patient_ID
  )

# ============================================================
# 29. SUPPLEMENTARY TABLE S6A
# COMPLETE TECHNICAL AUDIT
# ============================================================

supp6a <- audit_checks

# ============================================================
# 30. SUPPLEMENTARY TABLE S6B
# FROZEN MEMBERSHIP CHECKSUMS
# ============================================================

supp6b <- membership_hashes

# ============================================================
# 31. SUPPLEMENTARY TABLE S6C
# EXPORT MEMBERSHIP CONSISTENCY
# ============================================================

supp6c <- export_membership

# ============================================================
# 32. SUPPLEMENTARY TABLE S7
# PUBLIC RESOURCE VARIABLE INVENTORY
# ============================================================

# This is a structural inventory.
# Full variable definitions and permissible values
# will be developed in Step 09A.

supp7 <- dictionary_inventory

# ============================================================
# 33. TABLE INTERPRETATION NOTES
# ============================================================

table_notes <- data.frame(

  Table = c(

    "Table 1",

    "Table 2",

    "Table 3A",

    "Table 3B",

    "Table 3C",

    "Table 3D",

    "Table 4A",

    "Table 4B",

    "Table 4C",

    "Table 4D",

    "Table 4E",

    "Table 4F",

    "Table 5A",

    "Table 5B",

    "Table 5C",

    "Table 5D",

    "Table 5E",

    "Supplementary Table S2",

    "Supplementary Table S3",

    "Supplementary Table S4",

    "Supplementary Table S5",

    "Supplementary Table S6",

    "Supplementary Table S7"
  ),

  Interpretation = c(

    paste(
      "Only sources contributing to the final",
      "population inventory, diagnostic integration",
      "or benchmarking are included."
    ),

    paste(
      "Operational retrospective classification",
      "rules rather than independent clinical",
      "diagnostic adjudication."
    ),

    paste(
      "Coverage denominator is the registered",
      "GDC patient population."
    ),

    paste(
      "Percentages use the registered project",
      "population or combined GDC population.",
      "Includes the eleven unassessed cases."
    ),

    paste(
      "Cohorts overlap and are not mutually exclusive.",
      "Rows must not be added together."
    ),

    paste(
      "Withheld patients remain in the principal",
      "GBM cohort. The conservative cohort",
      "is a sensitivity subset."
    ),

    paste(
      "Denominator is the 387-patient principal cohort.",
      "Routes are mutually exclusive.",
      "Historical histology is a proxy."
    ),

    paste(
      "Unknown annotations are not negatives.",
      "Evaluable refers to available annotations.",
      "Curated +7/-10 methodology remains unverified."
    ),

    paste(
      "Sequencing supported with no reported hotspot",
      "does not establish definitive H3 wildtype",
      "or locus-specific callability."
    ),

    paste(
      "Percentages are calculated within each",
      "recorded classification category.",
      "Reasons are recorded primary reasons,",
      "not all coexisting diagnostic limitations."
    ),

    paste(
      "Denominator is 48 recovered LGG patients.",
      "Absence of documented positive evidence",
      "does not necessarily indicate a negative result.",
      "The first three rows are mutually exclusive;",
      "the remaining rows are overlapping summaries."
    ),

    paste(
      "Denominator is the 30 patients withheld",
      "from the conservative subset.",
      "Recorded review-reason combinations are preserved."
    ),

    paste(
      "Internal technical validation checks.",
      "Not independent clinical validation."
    ),

    paste(
      "Agreement denominators are the corresponding",
      "research cohort sizes.",
      "de Mendonca also contributed secondary IDH evidence."
    ),

    paste(
      "Denominators are patients classified as GBM",
      "in each previous study.",
      "Not supported does not necessarily mean",
      "incorrectly classified previously."
    ),

    paste(
      "Mutually exclusive patient intersections",
      "between three GBM classifications."
    ),

    paste(
      "Jaccard agreement uses intersection",
      "divided by union, not diagnostic accuracy."
    ),

    paste(
      "Patient-level evidence for supported",
      "GBM recovered from TCGA-LGG."
    ),

    paste(
      "Patients retained in the principal cohort",
      "but withheld from the conservative subset."
    ),

    paste(
      "Reviewed defining H3 hotspot evidence.",
      "Exclusion from the GBM reference cohort",
      "does not independently establish",
      "an alternative clinical diagnosis."
    ),

    paste(
      "Differences reflect operational evidence",
      "requirements and available annotations."
    ),

    paste(
      "Frozen resource consistency and integrity.",
      "A complete clean-environment reproduction",
      "has not yet been performed."
    ),

    paste(
      "Preliminary variable inventory only.",
      "Complete data dictionary follows in Step 09A."
    )
  )
)

# ============================================================
# 34. ASSEMBLE MAIN PUBLICATION TABLES
# ============================================================

main_tables <- list(

  T1_Data_Sources = table1,

  T1_Source_Manifest = table1_provenance,

  T2_Classification_Rules = table2,

  T2_Interpretation = table2_notes,

  T3A_Population_Coverage = table3a,

  T3B_Classification = table3b,

  T3C_Cohort_Composition = table3c,

  T3D_Conservative_Subset = table3d,

  T4A_Diagnostic_Routes = table4a,

  T4B_Molecular_Markers = table4b,

  T4C_IDH_H3_Evidence = table4c,

  T4D_Uncertainty = table4d,

  T4E_Recovered_LGG = table4e,

  T4F_Conservative_Reasons = table4f,

  T5A_Technical_Validation = table5a,

  T5B_Study_Agreement = table5b,

  T5C_Reverse_Benchmarking = table5c,

  T5D_Study_Overlap = table5d,

  T5E_Jaccard_Agreement = table5e,

  Table_Notes = table_notes,

  Limitations = limitations
)

# ============================================================
# 35. ASSEMBLE SUPPLEMENTARY TABLES
# ============================================================

supplementary_tables <- list(

  S1_Classification_Reasons = supp1,

  S2_Recovered_LGG = supp2,

  S3_Conservative_Withheld = supp3,

  S4_H3_Hotspots = supp4,

  S5A_Partial_Agreement = supp5a,

  S5B_Previous_Not_Supported = supp5b,

  S6A_Technical_Audit = supp6a,

  S6B_Membership_Hashes = supp6b,

  S6C_Export_Consistency = supp6c,

  S7_Variable_Inventory = supp7
)

# ============================================================
# 36. PUBLICATION TABLE QUALITY CONTROL
# ============================================================

table_qc <- data.frame(

  Check = character(),

  Observed = character(),

  Expected = character(),

  Status = character()
)

add_check <- function(
    check,
    observed,
    expected
) {

  status <- if (

    identical(

      as.character(observed),

      as.character(expected)
    )
  ) {

    "PASS"

  } else {

    "FAIL"
  }

  table_qc <<- bind_rows(

    table_qc,

    data.frame(

      Check = check,

      Observed = as.character(
        observed
      ),

      Expected = as.character(
        expected
      ),

      Status = status
    )
  )
}

add_check(

  "Source audit failed checks",

  get_qc("Failed_checks"),

  0
)

add_check(

  "Complete resource patient count",

  nrow(resource),

  1133
)

add_check(

  "Duplicate patient identifiers",

  anyDuplicated(
    resource$Patient_ID
  ),

  0
)

add_check(

  "Public resource variables",

  ncol(resource),

  50
)

add_check(

  "Principal cohort patients",

  nrow(principal),

  387
)

add_check(

  "Conservative cohort patients",

  nrow(conservative),

  357
)

add_check(

  "Conservative patients outside principal cohort",

  sum(

    !conservative$Patient_ID %in%
      principal$Patient_ID
  ),

  0
)

add_check(

  "Recovered LGG patients",

  nrow(recovered),

  48
)

add_check(

  "Recovered patients outside principal cohort",

  sum(

    !recovered$Patient_ID %in%
      principal$Patient_ID
  ),

  0
)

add_check(

  "Withheld patients",

  nrow(withheld),

  30
)

add_check(

  "Conservative and withheld overlap",

  length(

    intersect(

      conservative$Patient_ID,

      withheld$Patient_ID
    )
  ),

  0
)

add_check(

  "Conservative and withheld union",

  length(

    union(

      conservative$Patient_ID,

      withheld$Patient_ID
    )
  ),

  nrow(principal)
)

add_check(

  "Operational diagnostic rules",

  nrow(table2),

  14
)

add_check(

  "Classification outcomes total",

  sum(

    classification_wide$Total
  ),

  1133
)

add_check(

  "TCGA-GBM registered patients",

  n_gbm,

  617
)

add_check(

  "TCGA-LGG registered patients",

  n_lgg,

  516
)

add_check(

  "Diagnostic routes total",

  sum(routes$Patients),

  387
)

add_check(

  "Diagnostic marker rows with inconsistent totals",

  sum(

    markers$Positive +

      markers$Negative +

      markers$Unknown_or_Unverified !=

      markers$Total
  ),

  0
)

add_check(

  "Recovered LGG with qualifying molecular evidence",

  sum(

    tert_positive |
      egfr_positive
  ),

  48
)

add_check(

  "Recovered LGG exclusive evidence groups total",

  sum(

    table4e$Patients[1:3]
  ),

  48
)

add_check(

  "Withheld reason combinations total",

  sum(

    table4f$Patients
  ),

  30
)

add_check(

  "Principal cohort agreement with at least one previous study",

  sum(

    benchmark$At_Least_One_Previous[

      benchmark$Cohort ==
        "GBM_CNS5_Principal"
    ]
  ),

  387
)

add_check(

  "Principal patients agreed by both previous studies",

  sum(

    benchmark$Both_Previous[

      benchmark$Cohort ==
        "GBM_CNS5_Principal"
    ]
  ),

  378
)

add_check(

  "Three-study intersection union",

  sum(overlap$Patients),

  516
)

add_check(

  "Supplementary classification reasons total",

  sum(supp1$Patients),

  1133
)

add_check(

  "Defining H3 hotspot patients",

  nrow(supp4),

  5
)

add_check(

  "Partial agreement patients",

  nrow(supp5a),

  9
)

add_check(

  "Technical audit checks",

  nrow(supp6a),

  121
)

add_check(

  "Failed technical audit checks",

  sum(

    supp6a$Status != "PASS"
  ),

  0
)

add_check(

  "Variable inventory rows",

  nrow(supp7),

  50
)

add_check(

  "Failed publication technical summary checks",

  sum(

    table5a$Status != "PASS"
  ),

  0
)


# Verify actual formatted manuscript table values

add_check(
  "Table 3B TCGA-GBM formatted values",
  all(table3b$TCGA_GBM[1:5] ==
    sprintf("%d (%.2f%%)",
      classification_wide$`TCGA-GBM`,
      100 * classification_wide$`TCGA-GBM` / n_gbm)),
  TRUE
)

add_check(
  "Table 3B TCGA-LGG formatted values",
  all(table3b$TCGA_LGG[1:5] ==
    sprintf("%d (%.2f%%)",
      classification_wide$`TCGA-LGG`,
      100 * classification_wide$`TCGA-LGG` / n_lgg)),
  TRUE
)

add_check(
  "Table 3B combined formatted values",
  all(table3b$Combined[1:5] ==
    sprintf("%d (%.2f%%)",
      classification_wide$Total,
      100 * classification_wide$Total / n_total)),
  TRUE
)

# ============================================================
# 37. SAVE QUALITY CONTROL BEFORE TABLE EXPORT
# ============================================================

write.csv(

  table_qc,

  file.path(

    qc_dir,

    "08C_Publication_Table_QC.csv"
  ),

  row.names = FALSE
)

failed_checks <- table_qc %>%

  filter(Status != "PASS")

write.csv(

  failed_checks,

  file.path(

    qc_dir,

    "08C_Failed_Checks.csv"
  ),

  row.names = FALSE
)

print(table_qc)

if (nrow(failed_checks) > 0) {

  print(failed_checks)

  stop(

    paste(

      "Publication table QC failed.",

      "Review the QC output before proceeding."
    )
  )
}

cat(

  "\nAll publication table QC checks passed.\n"
)

# ============================================================
# 38. WORKBOOK FORMATTING
# ============================================================

title_style <- createStyle(

  fontName = "Arial",

  fontSize = 13,

  textDecoration = "bold",

  fontColour = "#203864",

  valign = "center"
)

header_style <- createStyle(

  fontName = "Arial",

  fontSize = 10,

  textDecoration = "bold",

  fgFill = "#203864",

  fontColour = "#FFFFFF",

  wrapText = TRUE,

  valign = "center",

  halign = "center"
)

body_style <- createStyle(

  fontName = "Arial",

  fontSize = 10,

  valign = "top",

  wrapText = TRUE
)

alternate_style <- createStyle(

  fgFill = "#F2F5F8"
)

total_style <- createStyle(

  textDecoration = "bold",

  fgFill = "#DCE8F6",

  border = "top",

  borderColour = "#53616E"
)

pass_style <- createStyle(

  fontColour = "#217A59",

  textDecoration = "bold"
)

percent_style <- createStyle(

  numFmt = "0.00"
)

# ============================================================
# 39. FORMATTED WORKBOOK EXPORT FUNCTION
# ============================================================

write_publication_workbook <- function(
    tables,
    filename
) {

  wb <- createWorkbook()

  for (nm in names(tables)) {

    tab <- as.data.frame(
      tables[[nm]]
    )

    stopifnot(

      nchar(nm) <= 31
    )

    addWorksheet(

      wb,

      nm,

      gridLines = FALSE
    )

    # Table heading.

    writeData(

      wb,

      nm,

      gsub("_", " ", nm),

      startRow = 1,

      startCol = 1
    )

    if (ncol(tab) > 1) {

      mergeCells(

        wb,

        nm,

        cols = seq_len(ncol(tab)),

        rows = 1
      )
    }

    addStyle(

      wb,

      nm,

      title_style,

      rows = 1,

      cols = 1,

      stack = TRUE
    )

    setRowHeights(

      wb,

      nm,

      rows = 1,

      heights = 27
    )

    # Write the data table.

    writeData(

      wb,

      nm,

      tab,

      startRow = 3,

      startCol = 1,

      headerStyle = header_style,

      withFilter = nrow(tab) > 0
    )

    setRowHeights(

      wb,

      nm,

      rows = 3,

      heights = 35
    )

    if (nrow(tab) > 0) {

      data_rows <- seq.int(

        4,

        nrow(tab) + 3
      )

      addStyle(

        wb,

        nm,

        body_style,

        rows = data_rows,

        cols = seq_len(ncol(tab)),

        gridExpand = TRUE,

        stack = TRUE
      )

      # Light alternate row shading.

      if (nrow(tab) >= 2) {

        alternate_rows <- seq.int(

          5,

          nrow(tab) + 3,

          by = 2
        )

        addStyle(

          wb,

          nm,

          alternate_style,

          rows = alternate_rows,

          cols = seq_len(ncol(tab)),

          gridExpand = TRUE,

          stack = TRUE
        )
      }

      # Highlight total rows when present.

      total_rows <- which(

        tolower(

          trimws(

            as.character(tab[[1]])
          )
        ) %in% c(

          "total",

          "total union"
        )
      )

      if (length(total_rows) > 0) {

        addStyle(

          wb,

          nm,

          total_style,

          rows = total_rows + 3,

          cols = seq_len(ncol(tab)),

          gridExpand = TRUE,

          stack = TRUE
        )
      }

      # Numeric percentage columns.

      percentage_cols <- which(

        grepl(

          "Percent|Percentage",

          names(tab),

          ignore.case = TRUE
        ) &

          vapply(

            tab,

            is.numeric,

            logical(1)
          )
      )

      if (length(percentage_cols) > 0) {

        addStyle(

          wb,

          nm,

          percent_style,

          rows = data_rows,

          cols = percentage_cols,

          gridExpand = TRUE,

          stack = TRUE
        )
      }

      if ("Status" %in% names(tab)) {

        pass_rows <- which(

          tab$Status == "PASS"
        )

        if (length(pass_rows) > 0) {

          addStyle(

            wb,

            nm,

            pass_style,

            rows = pass_rows + 3,

            cols = match(

              "Status",

              names(tab)
            ),

            stack = TRUE
          )
        }
      }
    }

    # Calculate reasonable column widths.
    # Long evidence descriptions are wrapped.

    column_widths <- vapply(

      seq_len(ncol(tab)),

      function(j) {

        values <- c(

          names(tab)[j],

          as.character(tab[[j]])
        )

        values <- values[
          !is.na(values)
        ]

        widest <- max(

          nchar(values),

          12
        )

        min(

          max(widest + 3, 14),

          65
        )
      },

      numeric(1)
    )

    setColWidths(

      wb,

      nm,

      cols = seq_len(ncol(tab)),

      widths = column_widths
    )

    # Estimate heights for wrapped text.

    if (nrow(tab) > 0) {

      estimated_lines <- vapply(

        seq_len(nrow(tab)),

        function(i) {

          values <- vapply(

            tab,

            function(x) {

              if (is.na(x[i])) {

                ""

              } else {

                as.character(x[i])
              }
            },

            character(1)
          )

          max(

            1,

            ceiling(

              nchar(values) /

                pmax(column_widths - 3, 8)
            ) +

              str_count(

                values,

                "\n"
              )
          )
        },

        numeric(1)
      )

      row_heights <- pmin(

        pmax(

          18,

          estimated_lines * 15 + 6
        ),

        240
      )

      setRowHeights(

        wb,

        nm,

        rows = seq.int(

          4,

          nrow(tab) + 3
        ),

        heights = row_heights
      )
    }

    freezePane(

      wb,

      nm,

      firstActiveRow = 4,

      firstActiveCol = 2
    )
  }

  saveWorkbook(

    wb,

    filename,

    overwrite = TRUE
  )
}

# ============================================================
# 40. EXPORT MAIN TABLES WORKBOOK
# ============================================================

main_workbook <- file.path(

  output_dir,

  "08C_Main_Publication_Tables.xlsx"
)

write_publication_workbook(

  main_tables,

  main_workbook
)

# ============================================================
# 41. EXPORT SUPPLEMENTARY TABLES WORKBOOK
# ============================================================

supp_workbook <- file.path(

  output_dir,

  "08C_Supplementary_Publication_Tables.xlsx"
)

write_publication_workbook(

  supplementary_tables,

  supp_workbook
)

# ============================================================
# 42. EXPORT QUALITY CONTROL WORKBOOK
# ============================================================

qc_workbook <- file.path(

  qc_dir,

  "08C_Publication_Table_QC.xlsx"
)

write_publication_workbook(

  list(

    Publication_Table_QC = table_qc,

    Failed_Checks = failed_checks
  ),

  qc_workbook
)

# ============================================================
# 43. EXPORT INDIVIDUAL CSV TABLES
# ============================================================

write_table_csvs <- function(
    tables,
    directory
) {

  for (nm in names(tables)) {

    write.csv(

      tables[[nm]],

      file.path(

        directory,

        paste0(nm, ".csv")
      ),

      row.names = FALSE,

      na = "",

      fileEncoding = "UTF-8"
    )
  }
}

write_table_csvs(

  main_tables,

  main_dir
)

write_table_csvs(

  supplementary_tables,

  supp_dir
)

# ============================================================
# 44. SAVE REPRODUCIBLE R OBJECTS
# ============================================================

saveRDS(

  main_tables,

  file.path(

    output_dir,

    "08C_Main_Publication_Tables.rds"
  )
)

saveRDS(

  supplementary_tables,

  file.path(

    output_dir,

    "08C_Supplementary_Publication_Tables.rds"
  )
)

# Save unformatted numerical classification counts.

write.csv(

  classification_wide,

  file.path(

    qc_dir,

    "Classification_Numeric_Source_Data.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 45. TABLE INVENTORY
# ============================================================

create_inventory <- function(
    tables,
    category,
    directory
) {

  data.frame(

    Category = category,

    Table = names(tables),

    Rows = vapply(

      tables,

      nrow,

      integer(1)
    ),

    Columns = vapply(

      tables,

      ncol,

      integer(1)
    ),

    CSV_Path = file.path(

      directory,

      paste0(

        names(tables),

        ".csv"
      )
    ),

    row.names = NULL
  )
}

table_inventory <- bind_rows(

  create_inventory(

    main_tables,

    "Main manuscript",

    main_dir
  ),

  create_inventory(

    supplementary_tables,

    "Supplementary",

    supp_dir
  )
)

table_inventory$Exists <- file.exists(

  table_inventory$CSV_Path
)

stopifnot(

  all(table_inventory$Exists),

  all(

    file.exists(

      c(

        main_workbook,

        supp_workbook,

        qc_workbook
      )
    )
  )
)

write.csv(

  table_inventory,

  file.path(

    output_dir,

    "08C_Publication_Table_Inventory.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 46. SESSION INFORMATION
# ============================================================

writeLines(

  capture.output(

    sessionInfo()
  ),

  file.path(

    qc_dir,

    "Session_Info.txt"
  )
)

# ============================================================
# 47. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat("      GBM-CNS5 PUBLICATION TABLES\n")

cat("============================================\n")

cat("\nSOURCE RESOURCE AUDIT: PASS\n")

cat("\nPUBLICATION TABLE QC\n")

cat(

  "Total checks:",

  nrow(table_qc),

  "\n"
)

cat(

  "Passed checks:",

  sum(table_qc$Status == "PASS"),

  "\n"
)

cat(

  "Failed checks:",

  nrow(failed_checks),

  "\n"
)

cat("\nFROZEN RESOURCE\n")

cat(

  "Complete GDC population:",

  nrow(resource),

  "\n"
)

cat(

  "Principal GBM:",

  nrow(principal),

  "\n"
)

cat(

  "Conservative GBM:",

  nrow(conservative),

  "\n"
)

cat(

  "Recovered LGG:",

  nrow(recovered),

  "\n"
)

cat("\nPUBLICATION TABLES\n")

cat("Main manuscript table groups: 5\n")

cat("Supplementary table groups: 7\n")

cat(

  "Main workbook worksheets:",

  length(main_tables),

  "\n"
)

cat(

  "Supplementary workbook worksheets:",

  length(supplementary_tables),

  "\n"
)

cat("\nOUTPUT WORKBOOKS\n")

cat(main_workbook, "\n")

cat(supp_workbook, "\n")

cat(qc_workbook, "\n")

cat("\nOUTPUT DIRECTORY\n")

cat(output_dir, "\n")

cat("\nPUBLICATION SCOPE\n")

cat(

  "Data Descriptor and reproducible GBM",

  "classification workflow.\n"
)

cat(

  "No survival or downstream biological",

  "analyses performed.\n"
)

cat(

  "Original patient resource and frozen",

  "classifications unchanged.\n"
)

cat("\nPUBLICATION TABLE GENERATION: COMPLETE\n")

cat("============================================\n")

# Open output folder on Windows.

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(output_dir)
  )
}
