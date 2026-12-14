
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 01_Project_Setup.R
#
# PURPOSE:
# Establish a reproducible WHO CNS5-aligned TCGA GBM
# reference cohort project.
# ============================================================


# ============================================================
# 1. WORKING DIRECTORY
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

options(stringsAsFactors = FALSE)
options(timeout = 1800)

set.seed(2026)

project_root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

cat("\nProject working directory:\n")
cat(project_root, "\n")


# ============================================================
# 2. CREATE PROJECT FOLDERS
# ============================================================

folders <- c(
  "00_Protocol",
  "01_Raw_Data",
  "01_Raw_Data/Ceccarelli",
  "01_Raw_Data/Clinical",
  "01_Raw_Data/Mutations",
  "01_Raw_Data/Copy_Number",
  "01_Raw_Data/Survival",
  "01_Raw_Data/Previous_Studies",
  "01_Raw_Data/RNAseq",
  "01_Raw_Data/Subtypes",
  "02_Processed_Data",
  "03_Molecular_Evidence",
  "04_Classification",
  "05_Validation",
  "06_Downstream_Analysis",
  "06_Downstream_Analysis/Survival",
  "06_Downstream_Analysis/Biomarkers",
  "06_Downstream_Analysis/Subtypes",
  "07_Figures",
  "08_Tables",
  "09_Final_Resource",
  "10_Documentation",
  "11_Logs"
)

for (folder in folders) {

  dir.create(
    file.path(project_root, folder),
    recursive = TRUE,
    showWarnings = FALSE
  )

}


# ============================================================
# 3. INSTALL ESSENTIAL PACKAGES
# ============================================================

packages <- c(
  "data.table",
  "dplyr",
  "tidyr",
  "stringr",
  "readxl",
  "openxlsx",
  "readr",
  "ggplot2",
  "survival",
  "jsonlite",
  "httr2",
  "digest"
)

missing_packages <- packages[
  !vapply(
    packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )
]

if (length(missing_packages) > 0) {

  cat("\nInstalling missing packages...\n")

  install.packages(
    missing_packages,
    repos = "https://cloud.r-project.org",
    dependencies = NA
  )

} else {

  cat("\nAll essential packages are available.\n")

}


# ============================================================
# 4. RECORD PACKAGE VERSIONS
# ============================================================

package_status <- data.frame(

  Package = packages,

  Installed = vapply(
    packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  ),

  Version = vapply(
    packages,
    function(pkg) {

      if (requireNamespace(pkg, quietly = TRUE)) {
        as.character(packageVersion(pkg))
      } else {
        NA_character_
      }

    },
    FUN.VALUE = character(1)
  )

)

write.csv(
  package_status,
  "11_Logs/Package_Versions.csv",
  row.names = FALSE
)


# ============================================================
# 5. DEFINE PROJECT OBJECTIVES
# ============================================================

objectives <- data.frame(

  Objective_ID = c("O1", "O2", "O3", "O4"),

  Objective = c(

    paste(
      "Identify TCGA patients meeting available",
      "WHO CNS5 diagnostic criteria for glioblastoma."
    ),

    paste(
      "Remove ineligible legacy TCGA-GBM patients",
      "and recover eligible molecular GBM patients",
      "from TCGA-LGG."
    ),

    paste(
      "Validate the reference cohort against",
      "published classifications and assess the",
      "impact of cohort selection on downstream",
      "clinical and biological analyses."
    ),

    paste(
      "Produce an analysis-ready, documented",
      "and reproducible GBM reference dataset",
      "for public release."
    )

  )

)

if (!file.exists("00_Protocol/Research_Objectives.csv")) {

  write.csv(
    objectives,
    "00_Protocol/Research_Objectives.csv",
    row.names = FALSE
  )

}


# ============================================================
# 6. DEFINE DIAGNOSTIC EVIDENCE REQUIREMENTS
# ============================================================

diagnostic_rules <- data.frame(

  Rule_ID = sprintf("R%02d", 1:10),

  Marker = c(
    "IDH1_IDH2",
    "Histone_H3",
    "Diffuse_Astrocytic_Glioma",
    "Necrosis",
    "Microvascular_Proliferation",
    "TERT_Promoter",
    "EGFR_Amplification",
    "Chr7_Gain_Chr10_Loss",
    "Alternative_Diagnosis",
    "Missing_or_Conflicting_Evidence"
  ),

  Evidence_Requirement = c(
    "Supported IDH-wildtype status",
    "Supported H3-wildtype status",
    "Compatible diffuse astrocytic histology",
    "Documented tumour necrosis",
    "Documented microvascular proliferation",
    "Qualifying TERT promoter mutation",
    "High-level EGFR amplification",
    "Combined whole-chromosome 7 gain and 10 loss",
    "No established incompatible tumour diagnosis",
    "Do not convert missing or discordant evidence to negative"
  ),

  Rule_Type = c(
    "Essential",
    "Essential",
    "Essential",
    "Qualifying_Feature",
    "Qualifying_Feature",
    "Qualifying_Feature",
    "Qualifying_Feature",
    "Qualifying_Feature",
    "Exclusion_Assessment",
    "Quality_Control"
  ),

  Missing_Data_Action = c(
    "Unresolved",
    "Provisional_or_Unresolved",
    "Provisional_or_Unresolved",
    "Unknown",
    "Unknown",
    "Unknown",
    "Unknown",
    "Unknown",
    "Review",
    "Review"
  )

)

if (!file.exists("00_Protocol/Diagnostic_Rules.csv")) {

  write.csv(
    diagnostic_rules,
    "00_Protocol/Diagnostic_Rules.csv",
    row.names = FALSE
  )

}


# ============================================================
# 7. DEFINE CLASSIFICATION CATEGORIES
# ============================================================

classification_categories <- data.frame(

  Category = c(
    "GBM_CNS5_Supported",
    "GBM_CNS5_Provisional",
    "Non_GBM",
    "Unresolved"
  ),

  Description = c(

    paste(
      "Available molecular and histological",
      "evidence supports WHO CNS5 GBM."
    ),

    paste(
      "Available evidence suggests GBM but",
      "additional essential evidence is required."
    ),

    paste(
      "Available evidence supports exclusion",
      "from the WHO CNS5 GBM cohort."
    ),

    paste(
      "Insufficient or conflicting evidence",
      "prevents a reliable classification."
    )

  ),

  Include_Primary_GBM_Cohort = c(
    TRUE,
    FALSE,
    FALSE,
    FALSE
  )

)

if (!file.exists(
  "00_Protocol/Classification_Categories.csv"
)) {

  write.csv(
    classification_categories,
    "00_Protocol/Classification_Categories.csv",
    row.names = FALSE
  )

}


# ============================================================
# 8. DEFINE DOWNSTREAM COMPARISON COHORTS
# ============================================================

comparison_cohorts <- data.frame(

  Cohort_ID = c("C1", "C2", "C3", "C4"),

  Cohort_Name = c(
    "Legacy_TCGA_GBM",
    "IDH_Wildtype_TCGA_GBM",
    "WHO_CNS5_GBM",
    "WHO_CNS5_GBM_Conservative"
  ),

  Description = c(

    "Eligible patients from the legacy TCGA-GBM project.",

    paste(
      "Eligible legacy TCGA-GBM patients",
      "with supported IDH-wildtype status."
    ),

    paste(
      "Evidence-supported CNS5 GBM patients",
      "from TCGA-GBM and TCGA-LGG."
    ),

    paste(
      "Evidence-supported CNS5 GBM patients",
      "without unresolved diagnostic caution flags."
    )

  ),

  Analysis_Type = c(
    "Primary",
    "Primary",
    "Primary",
    "Sensitivity"
  )

)

if (!file.exists("00_Protocol/Comparison_Cohorts.csv")) {

  write.csv(
    comparison_cohorts,
    "00_Protocol/Comparison_Cohorts.csv",
    row.names = FALSE
  )

}


# ============================================================
# 9. DEFINE cIMPACT-NOW UPDATE 11 CAUTION FLAGS
# ============================================================

update11_flags <- data.frame(

  Flag_ID = c("U11_01", "U11_02", "U11_03", "U11_04", "U11_05"),

  Flag_Name = c(
    "TERT_Only_Low_Grade",
    "EGFR_Only_Under40",
    "Chr7_10_Only_Under40",
    "Alternative_Glioma_Under40",
    "Update11_Assessment_Incomplete"
  ),

  Description = c(

    paste(
      "Histologically low-grade tumour",
      "with TERT promoter mutation as the",
      "sole qualifying feature."
    ),

    paste(
      "Patient younger than 40 years with",
      "EGFR amplification as the sole",
      "qualifying feature."
    ),

    paste(
      "Patient younger than 40 years with",
      "combined chromosome 7 gain and",
      "chromosome 10 loss as the sole feature."
    ),

    paste(
      "Consideration of alternative diffuse",
      "glioma entities in younger patients."
    ),

    paste(
      "Insufficient age, histological or",
      "molecular evidence to assess the",
      "applicable recommendations."
    )

  )

)

if (!file.exists("00_Protocol/Update11_Flags.csv")) {

  write.csv(
    update11_flags,
    "00_Protocol/Update11_Flags.csv",
    row.names = FALSE
  )

}


# ============================================================
# 10. CREATE DATA SOURCE MANIFEST
# ============================================================

source_manifest <- data.frame(
  Source_ID = character(),
  Dataset_Name = character(),
  Publication = character(),
  DOI = character(),
  Download_URL = character(),
  Download_Date = character(),
  Release_Version = character(),
  Local_File = character(),
  File_Size_Bytes = numeric(),
  SHA256 = character(),
  Notes = character()
)

if (!file.exists("10_Documentation/Data_Source_Manifest.csv")) {

  write.csv(
    source_manifest,
    "10_Documentation/Data_Source_Manifest.csv",
    row.names = FALSE
  )

}


# ============================================================
# 11. CREATE METHODOLOGICAL DECISION LOG
# ============================================================

decision_log <- data.frame(
  Decision_ID = character(),
  Date = character(),
  Analysis_Stage = character(),
  Decision = character(),
  Justification = character(),
  Reference = character()
)

if (!file.exists("00_Protocol/Decision_Log.csv")) {

  write.csv(
    decision_log,
    "00_Protocol/Decision_Log.csv",
    row.names = FALSE
  )

}


# ============================================================
# 12. SAVE PROJECT CONFIGURATION
# ============================================================

project_config <- list(

  project_name = "GBM-CNS5",

  project_root = project_root,

  project_scope = "Glioblastoma-specific reference cohort",

  input_projects = c(
    "TCGA-GBM",
    "TCGA-LGG"
  ),

  classification_system = "WHO CNS5 2021",

  additional_guidance = "cIMPACT-NOW Update 11",

  protocol_version = "Draft_0.1",

  primary_analysis_unit = "Patient",

  primary_sample_type = "Primary Solid Tumor",


  random_seed = 2026L,

  created_date = as.character(Sys.Date())

)

if (!file.exists("00_Protocol/Project_Config.rds")) {

  saveRDS(
    project_config,
    "00_Protocol/Project_Config.rds"
  )

}


# ============================================================
# 13. RECORD REFERENCES
# ============================================================

references <- data.frame(

  Reference_ID = c("REF01", "REF02", "REF03", "REF04", "REF05"),

  Reference = c(
    "Louis et al. 2021 - WHO CNS5 Summary",
    "Wesseling et al. - cIMPACT-NOW Update 11",
    "Ceccarelli et al. 2016 - TCGA Diffuse Glioma",
    "Zakharova et al. - WHO CNS5 Reclassification",
    "de Mendonca et al. 2025 - TCGA Reclassification"
  ),

  URL = c(
    "https://pmc.ncbi.nlm.nih.gov/articles/PMC8328013/",
    "https://doi.org/10.1111/bpa.70035",
    "https://doi.org/10.1016/j.cell.2015.12.028",
    "https://doi.org/10.3390/ijms24010157",
    "https://doi.org/10.1038/s41597-025-05117-2"
  )

)

if (!file.exists("00_Protocol/Key_References.csv")) {

  write.csv(
    references,
    "00_Protocol/Key_References.csv",
    row.names = FALSE
  )

}


# ============================================================
# 14. RECORD R SESSION INFORMATION
# ============================================================

writeLines(
  capture.output(sessionInfo()),
  "11_Logs/R_Session_Info.txt"
)


# ============================================================
# 15. VERIFY PROJECT SETUP
# ============================================================

folder_status <- data.frame(

  Folder = folders,

  Exists = dir.exists(
    file.path(project_root, folders)
  )

)

write.csv(
  folder_status,
  "11_Logs/Folder_Status.csv",
  row.names = FALSE
)

setup_success <- all(folder_status$Exists) &&
  all(package_status$Installed)

cat("\n")
cat("============================================\n")
cat("       GBM-CNS5 PROJECT SETUP REPORT         \n")
cat("============================================\n")

cat("\nProject:", project_config$project_name, "\n")

cat(
  "Folders available:",
  sum(folder_status$Exists),
  "/",
  nrow(folder_status),
  "\n"
)

cat(
  "Packages available:",
  sum(package_status$Installed),
  "/",
  nrow(package_status),
  "\n"
)

cat(
  "Research objectives:",
  nrow(objectives),
  "\n"
)

cat(
  "Diagnostic evidence rules:",
  nrow(diagnostic_rules),
  "\n"
)

cat(
  "Classification categories:",
  nrow(classification_categories),
  "\n"
)

cat(
  "Comparison cohorts:",
  nrow(comparison_cohorts),
  "\n"
)

cat(
  "Update 11 flags:",
  nrow(update11_flags),
  "\n"
)

cat(
  "Source manifest:",
  file.exists(
    "10_Documentation/Data_Source_Manifest.csv"
  ),
  "\n"
)

cat(
  "Project configuration:",
  file.exists(
    "00_Protocol/Project_Config.rds"
  ),
  "\n"
)

if (!setup_success) {

  stop(
    paste(
      "SETUP INCOMPLETE.",
      "Inspect Package_Versions.csv and Folder_Status.csv."
    )
  )

}

cat("\nSETUP COMPLETED SUCCESSFULLY\n")
cat("Next step: Molecular and clinical data acquisition.\n")
cat("============================================\n")
