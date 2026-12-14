
# ============================================================
# GBM-CNS5 PROJECT
# SCRIPT: 09C_Reproducibility_Documentation.R
#
# PURPOSE:
# 1. Final minor primary dictionary refinement
# 2. Workflow execution documentation
# 3. Software dependency documentation
# 4. Source data manifest
# 5. File SHA256 checksums
# 6. Script portability assessment
# 7. Isolated cohort-selection execution test
# 8. Frozen resource integrity verification
# 9. Reproducibility guide
#
# No patient reclassification.
# No survival or biological analysis.
# No modification of frozen patient datasets.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(openxlsx)
library(dplyr)
library(readr)
library(stringr)
library(digest)

options(stringsAsFactors = FALSE)

project_root <- normalizePath(
  getwd(),
  winslash = "/"
)

# ============================================================
# 1. OUTPUT DIRECTORIES
# ============================================================

output_dir <- file.path(
  "10_Documentation",
  "Reproducibility"
)

qc_dir <- file.path(
  output_dir,
  "Quality_Control"
)

for (p in c(output_dir, qc_dir)) {
  dir.create(
    p,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# ============================================================
# 2. INPUT FILES
# ============================================================

input_files <- c(

  Resource = paste0(
    "09_Final_Resource/",
    "GBM_CNS5_Final_Patient_Resource.csv"
  ),

  Resource_Workbook = paste0(
    "09_Final_Resource/",
    "GBM_CNS5_Final_Resource.xlsx"
  ),

  Dictionary_CSV = paste0(
    "10_Documentation/Data_Dictionary/",
    "GBM_CNS5_Primary_Data_Dictionary_Final.csv"
  ),

  Dictionary_XLSX = paste0(
    "10_Documentation/Data_Dictionary/",
    "GBM_CNS5_Primary_Data_Dictionary_Final.xlsx"
  ),

  Primary_Verification = paste0(
    "10_Documentation/Data_Dictionary/",
    "Primary_Verification/",
    "09A_Primary_Dictionary_Verification.xlsx"
  ),

  Documentation_QC = paste0(
    "10_Documentation/Documentation_QC/",
    "09B_Documentation_QC.xlsx"
  ),

  Final_Audit = paste0(
    "05_Validation/Final_Resource_Audit/",
    "08A_Final_Data_Resource_Audit.xlsx"
  ),

  Publication_QC = paste0(
    "08_Tables/Data_Descriptor/Quality_Control/",
    "08C_Publication_Table_QC.xlsx"
  ),

  README = "10_Documentation/README.md",

  Usage_Guide = paste0(
    "10_Documentation/",
    "Resource_Usage_Guide.md"
  ),

  Example_Script = paste0(
    "10_Documentation/",
    "Example_Cohort_Selection.R"
  ),

  Citation_Guidance = paste0(
    "10_Documentation/",
    "Citation_Guidance.md"
  )
)

if (!all(file.exists(input_files))) {

  print(
    input_files[!file.exists(input_files)]
  )

  stop("Required reproducibility inputs are missing.")
}

# ============================================================
# 3. NETWORK DRIVE STAGING
# ============================================================

local_dir <- tempfile("GBM_CNS5_Reproducibility_")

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

# ============================================================
# 4. FILE CHECKSUM FUNCTIONS
# ============================================================

file_sha256 <- function(path) {

  digest::digest(
    object = path,
    algo = "sha256",
    serialize = FALSE,
    file = TRUE
  )
}

# Stage one file at a time to avoid network-drive
# permission and readability issues.

network_sha256 <- function(path) {

  if (!file.exists(path)) {
    return(NA_character_)
  }

  staged <- tempfile()

  on.exit(
    unlink(staged),
    add = TRUE
  )

  copied <- file.copy(
    path,
    staged,
    overwrite = TRUE
  )

  if (!copied) {
    return(NA_character_)
  }

  tryCatch(
    file_sha256(staged),
    error = function(e) NA_character_
  )
}

membership_hash <- function(ids) {

  digest::digest(

    paste(
      sort(unique(as.character(ids))),
      collapse = "\n"
    ),

    algo = "sha256",

    serialize = FALSE
  )
}

relative_path <- function(path) {

  path <- normalizePath(
    path,
    winslash = "/",
    mustWork = FALSE
  )

  prefix <- paste0(project_root, "/")

  ifelse(
    startsWith(path, prefix),
    substring(path, nchar(prefix) + 1),
    path
  )
}

# ============================================================
# 5. LOAD FROZEN RESOURCE AND PREVIOUS DOCUMENTATION
# ============================================================

resource <- read_csv(

  local_files[["Resource"]],

  show_col_types = FALSE,

  guess_max = 1133,

  na = c("", "NA")
)

dictionary <- read_csv(

  local_files[["Dictionary_CSV"]],

  show_col_types = FALSE,

  guess_max = 100,

  na = c("", "NA")
)

membership_reference <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Membership_SHA256"
)

source_manifest <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Data_Sources"
)

cohort_definitions <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Cohort_Definitions"
)

limitations <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Limitations"
)

references <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "References"
)

previous_scripts <- read.xlsx(

  local_files[["Primary_Verification"]],

  sheet = "Script_Inventory"
)

previous_dictionary_qc <- read.xlsx(

  local_files[["Primary_Verification"]],

  sheet = "Verification_QC"
)

previous_documentation_qc <- read.xlsx(

  local_files[["Documentation_QC"]],

  sheet = "Documentation_QC"
)

previous_publication_qc <- read.xlsx(

  local_files[["Publication_QC"]],

  sheet = "Publication_Table_QC",

  startRow = 3
)

previous_audit_checks <- read.xlsx(

  local_files[["Final_Audit"]],

  sheet = "All_Audit_Checks"
)

# ============================================================
# 6. INITIAL VALIDATION
# ============================================================

stopifnot(

  nrow(resource) == 1133,

  ncol(resource) == 50,

  nrow(dictionary) == 50,

  !anyDuplicated(resource$Patient_ID),

  !anyNA(resource$Patient_ID),

  !anyDuplicated(dictionary$Variable),

  identical(
    dictionary$Variable,
    names(resource)
  ),

  nrow(previous_dictionary_qc) == 23,

  nrow(previous_documentation_qc) == 32,

  nrow(previous_publication_qc) == 34,

  nrow(previous_audit_checks) == 121,

  all(previous_dictionary_qc$Status == "PASS"),

  all(previous_documentation_qc$Status == "PASS"),

  all(previous_publication_qc$Status == "PASS"),

  all(previous_audit_checks$Status == "PASS")
)

resource_hash_before <- file_sha256(
  local_files[["Resource"]]
)

resource_workbook_hash_before <- file_sha256(
  local_files[["Resource_Workbook"]]
)

cat("Previous validation reports loaded successfully.\n")

# ============================================================
# 7. FINAL MINOR H3 DICTIONARY REFINEMENT
# ============================================================

# Refine the dictionary, not the patient dataset.
#
# Other reported H3 variants are stored separately
# in All_H3_Reported_Variants.

dictionary <- as.data.frame(dictionary)

h3_row <- match(

  "Reviewed_H3_Alteration",

  dictionary$Variable
)

stopifnot(!is.na(h3_row))

old_role <- dictionary$Diagnostic_Role[h3_row]

new_role <- paste(

  "Identification of reviewed defining H3 hotspot",

  "alterations supporting exclusion from the",

  "operational GBM category."
)

dictionary$Diagnostic_Role[h3_row] <- new_role

dictionary_correction <- data.frame(

  Variable = "Reviewed_H3_Alteration",

  Field = "Diagnostic_Role",

  Original_Value = old_role,

  Revised_Value = new_role,

  Reason = paste(

    "Distinguish reviewed defining hotspots",

    "from other reported H3 variants."
  ),

  Evidence = paste(

    "Step 04 diagnostic mutation review",

    "and Step 09B dictionary review."
  ),

  Changed = !identical(
    old_role,
    new_role
  )
)

# Preserve the Step 09B dictionary backup.
# Existing backups are not overwritten.

backup_dir <- file.path(

  output_dir,

  "Dictionary_Pre_09C_Backup"
)

dir.create(
  backup_dir,
  showWarnings = FALSE
)

for (nm in c("Dictionary_CSV", "Dictionary_XLSX")) {

  backup_file <- file.path(

    backup_dir,

    basename(input_files[[nm]])
  )

  if (!file.exists(backup_file)) {

    stopifnot(

      file.copy(

        local_files[[nm]],

        backup_file
      )
    )
  }
}

# Update the existing workbook locally while
# preserving its other worksheets.

dict_wb <- loadWorkbook(
  local_files[["Dictionary_XLSX"]]
)

dictionary_sheet <- read.xlsx(

  local_files[["Dictionary_XLSX"]],

  sheet = "Primary_Dictionary"
)

xlsx_h3_row <- match(

  "Reviewed_H3_Alteration",

  dictionary_sheet$Variable
)

xlsx_role_col <- match(

  "Diagnostic_Role",

  names(dictionary_sheet)
)

stopifnot(

  !is.na(xlsx_h3_row),

  !is.na(xlsx_role_col)
)

writeData(

  dict_wb,

  "Primary_Dictionary",

  new_role,

  startRow = xlsx_h3_row + 1,

  startCol = xlsx_role_col,

  colNames = FALSE
)

# Record this correction separately from
# the original Step 09B revision log.

if (!"09C_Dictionary_Correction" %in% names(dict_wb)) {

  addWorksheet(

    dict_wb,

    "09C_Dictionary_Correction"
  )
}

writeData(

  dict_wb,

  "09C_Dictionary_Correction",

  dictionary_correction
)

setColWidths(

  dict_wb,

  "09C_Dictionary_Correction",

  cols = seq_len(ncol(dictionary_correction)),

  widths = c(28, 23, 55, 55, 55, 55, 12)
)

corrected_xlsx <- tempfile(fileext = ".xlsx")

saveWorkbook(

  dict_wb,

  corrected_xlsx,

  overwrite = TRUE
)

corrected_csv <- tempfile(fileext = ".csv")

write.csv(

  dictionary,

  corrected_csv,

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

# Verify the corrected local copies before
# replacing the existing final dictionaries.

csv_check <- read_csv(

  corrected_csv,

  show_col_types = FALSE,

  guess_max = 100
)

xlsx_check <- read.xlsx(

  corrected_xlsx,

  sheet = "Primary_Dictionary"
)

stopifnot(

  nrow(csv_check) == 50,

  nrow(xlsx_check) == 50,

  identical(csv_check$Variable, names(resource)),

  identical(xlsx_check$Variable, names(resource)),

  csv_check$Diagnostic_Role[h3_row] == new_role,

  xlsx_check$Diagnostic_Role[xlsx_h3_row] == new_role
)

stopifnot(

  file.copy(

    corrected_csv,

    input_files[["Dictionary_CSV"]],

    overwrite = TRUE
  ),

  file.copy(

    corrected_xlsx,

    input_files[["Dictionary_XLSX"]],

    overwrite = TRUE
  )
)

write.csv(

  dictionary_correction,

  file.path(

    output_dir,

    "09C_Dictionary_Correction.csv"
  ),

  row.names = FALSE
)

cat("Final H3 dictionary wording verified.\n")

# ============================================================
# 8. WORKFLOW EXECUTION ORDER
# ============================================================

workflow <- data.frame(

  Order = 1:11,

  Stage = c(

    "01", "02A", "02B",

    "03A", "03B", "03C",

    "04", "05A", "05B",

    "05C", "05D"
  ),

  Script = c(

    "01_Project_Setup.R",

    "02A_Ceccarelli_Data_Inspection.R",

    "02B_Complementary_Data_Acquisition.R",

    "03A_Diagnostic_Mutation_Review.R",

    "03B_Master_Molecular_Evidence.R",

    "03C_Targeted_Evidence_Resolution.R",

    "04_GBM_CNS5_Classification.R",

    "05A_TCGA_Population_Coverage_Validation.R",

    "05B_Diagnostic_Evidence_Validation.R",

    "05C_Previous_Study_Benchmarking.R",

    "05D_Final_Cohort_Freeze.R"
  ),

  Purpose = c(

    "Initialize project configuration and directories.",

    "Inspect curated Ceccarelli discovery data.",

    "Inspect complementary cBioPortal datasets.",

    "Review diagnostic IDH and H3 mutation evidence.",

    "Construct integrated patient-level molecular evidence.",

    "Resolve targeted evidence and retain uncertainty.",

    "Apply predefined operational GBM classification rules.",

    "Validate coverage against the GDC inventory.",

    "Audit principal cohort diagnostic evidence.",

    "Compare classifications with previous studies.",

    "Generate and freeze final patient resources."
  ),

  Execution_Required = TRUE
)

all_r_scripts <- list.files(

  project_root,

  pattern = "\\.[Rr]$",

  recursive = TRUE,

  full.names = TRUE
)

# Match filenames, allowing a uniquely identifiable
# script location from the previous provenance audit.

locate_script <- function(filename) {

  previous <- previous_scripts$Relative_Path[

    previous_scripts$Script == filename
  ]

  previous <- previous[

    !is.na(previous) & file.exists(previous)
  ]

  if (length(previous) == 1) {

    return(

      normalizePath(

        previous,

        winslash = "/"
      )
    )
  }

  hits <- all_r_scripts[

    basename(all_r_scripts) == filename
  ]

  if (length(hits) != 1) {

    return(NA_character_)
  }

  normalizePath(
    hits,
    winslash = "/"
  )
}

workflow$Absolute_Path <- vapply(

  workflow$Script,

  locate_script,

  character(1)
)

workflow$Exists <- !is.na(workflow$Absolute_Path)

workflow$Relative_Path <- NA_character_

workflow$Relative_Path[workflow$Exists] <-

  relative_path(

    workflow$Absolute_Path[workflow$Exists]
  )

# ============================================================
# 9. DOCUMENTATION AND PUBLICATION SCRIPTS
# ============================================================

# These scripts operate on already constructed resources.
# They are not needed simply to select the patient cohorts.

documentation_workflow <- data.frame(

  Order = 12:19,

  Stage = c(

    "08A",

    "08B",

    "08B correction",

    "08B correction",

    "08B correction",

    "08C",

    "09A",

    "09A verification"
  ),

  Script = c(

    "08A_Final_Data_Resource_Audit.R",

    "08B_Publication_Figures.R",

    "08B_Figure_1_Correction.R",

    "08B_Figure_2_Correction.R",

    "08B_Figure_3_Correction.R",

    "08C_Publication_Tables.R",

    "09A_Data_Dictionary.R",

    "09A_Primary_Dictionary_Verification.R"
  ),

  Purpose = c(

    "Final frozen resource audit.",

    "Generate publication figures.",

    "Correct Figure 1 source attribution.",

    "Correct Figure 2 classification workflow.",

    "Correct Figure 3 classification panels.",

    "Generate publication tables.",

    "Generate structural data dictionaries.",

    "Verify primary dictionary and extract provenance."
  )
)

documentation_workflow <- bind_rows(

  documentation_workflow,

  data.frame(

    Order = 20:21,

    Stage = c("09B", "09C"),

    Script = c(

      "09B_README_and_Usage.R",

      "09C_Reproducibility_Documentation.R"
    ),

    Purpose = c(

      "Generate final dictionary, README and usage guide.",

      "Document reproducibility readiness."
    )
  )
)

documentation_workflow$Absolute_Path <- vapply(

  documentation_workflow$Script,

  locate_script,

  character(1)
)

documentation_workflow$Exists <-

  !is.na(documentation_workflow$Absolute_Path)

documentation_workflow$Relative_Path <- NA_character_

documentation_workflow$Relative_Path[

  documentation_workflow$Exists

] <- relative_path(

  documentation_workflow$Absolute_Path[

    documentation_workflow$Exists
  ]
)

# ============================================================
# 10. SCRIPT TEXT AND SYNTAX INSPECTION
# ============================================================

# Scripts are read and parsed, not executed.
# Parsing alone does not establish reproducibility.

script_paths <- unique(

  na.omit(

    c(

      workflow$Absolute_Path,

      documentation_workflow$Absolute_Path
    )
  )
)

script_text <- lapply(

  script_paths,

  function(path) {

    staged <- tempfile(fileext = ".R")

    on.exit(unlink(staged), add = TRUE)

    if (!file.copy(path, staged)) {

      return(NULL)
    }

    tryCatch(

      readLines(

        staged,

        warn = FALSE,

        encoding = "UTF-8"
      ),

      error = function(e) NULL
    )
  }
)

names(script_text) <- script_paths

script_inventory <- data.frame(

  Script = basename(script_paths),

  Relative_Path = relative_path(script_paths),

  Read_Success = vapply(

    script_text,

    function(x) !is.null(x),

    logical(1)
  ),

  Lines = vapply(

    script_text,

    length,

    integer(1)
  ),

  Syntax_Valid = vapply(

    script_text,

    function(x) {

      if (is.null(x)) return(FALSE)

      tryCatch(

        {

          parse(text = x)

          TRUE
        },

        error = function(e) FALSE
      )
    },

    logical(1)
  ),

  SHA256 = vapply(

    script_paths,

    network_sha256,

    character(1)
  )
)

# Compare current upstream script checksums with
# those recorded during Step 09A.

script_hash_comparison <- previous_scripts %>%

  select(

    Script,

    Previous_SHA256 = SHA256
  ) %>%

  left_join(

    script_inventory %>%

      select(

        Script,

        Current_SHA256 = SHA256
      ),

    by = "Script"
  ) %>%

  mutate(

    Status = case_when(

      is.na(Current_SHA256) ~

        "Missing",

      Previous_SHA256 == Current_SHA256 ~

        "Unchanged",

      TRUE ~

        "Changed since Step 09A"
    )
  )

# A changed script requires review.
# It does not automatically mean patient data changed.

# ============================================================
# 11. SCRIPT PORTABILITY REVIEW
# ============================================================

# Identify machine-specific paths, interactive commands
# and external data-access dependencies.
#
# This is a static review and is not exhaustive.

portability_patterns <- c(

  Hardcoded_Windows_Path =
    "[A-Za-z]:[/\\\\]",

  Working_Directory =
    "setwd\\s*\\(",

  Interactive_File_Selection =
    "file\\.choose\\s*\\(|choose\\.files\\s*\\(",

  Windows_Only_Command =
    "shell\\.exec\\s*\\(|shell\\s*\\(",

  External_Download =
    "download\\.file\\s*\\(|https?://",

  API_Request =
    "request\\s*\\(|req_perform\\s*\\(|GET\\s*\\(|POST\\s*\\(",

  Package_Installation =
    "install\\.packages\\s*\\(",

  External_Process =
    "system2?\\s*\\(",

  External_File_Reference =
    "read\\.xlsx\\s*\\(|read_excel\\s*\\(|read_csv\\s*\\(|readRDS\\s*\\(|fread\\s*\\("
)

portability_results <- list()

k <- 0L

for (path in names(script_text)) {

  lines <- script_text[[path]]

  if (is.null(lines)) next

  for (category in names(portability_patterns)) {

    hits <- grep(

      portability_patterns[[category]],

      lines,

      perl = TRUE
    )

    # Ignore full-line comments.

    hits <- hits[

      !grepl("^\\s*#", lines[hits])
    ]

    if (length(hits) == 0) next

    for (i in hits) {

      k <- k + 1L

      portability_results[[k]] <- data.frame(

        Script = basename(path),

        Relative_Path = relative_path(path),

        Line_Number = i,

        Finding = category,

        Code = trimws(lines[i]),

        Review_Status = "Review before release"
      )
    }
  }
}

portability_review <- bind_rows(

  portability_results
)

if (nrow(portability_review) == 0) {

  portability_review <- data.frame(

    Script = character(),

    Relative_Path = character(),

    Line_Number = integer(),

    Finding = character(),

    Code = character(),

    Review_Status = character()
  )
}

portability_summary <- portability_review %>%

  count(

    Finding,

    name = "Occurrences"
  ) %>%

  arrange(desc(Occurrences))

# ============================================================
# 12. SOFTWARE REQUIREMENTS
# ============================================================

# Identify explicit package dependencies from
# library(), require() and package::function calls.

extract_packages <- function(lines) {

  if (is.null(lines)) {

    return(character())
  }

  lines <- lines[

    !grepl("^\\s*#", lines)
  ]

  txt <- paste(lines, collapse = "\n")

  direct <- str_match_all(

    txt,

    "(?:library|require)\\s*\\(\\s*['\"]?([A-Za-z][A-Za-z0-9.]*)"
  )[[1]]

  qualified <- str_match_all(

    txt,

    "\\b([A-Za-z][A-Za-z0-9.]*)\\s*::"
  )[[1]]

  unique(

    c(

      direct[, 2],

      qualified[, 2]
    )
  )
}

package_references <- bind_rows(

  lapply(

    names(script_text),

    function(path) {

      pkgs <- extract_packages(

        script_text[[path]]
      )

      data.frame(

        Package = pkgs,

        Script = rep(

          basename(path),

          length(pkgs)
        )
      )
    }
  )
)

packages <- sort(

  unique(

    c(

      package_references$Package,

      "openxlsx",

      "dplyr",

      "readr",

      "stringr",

      "digest"
    )
  )
)

software_requirements <- data.frame(

  Package = packages,

  Installed = vapply(

    packages,

    requireNamespace,

    quietly = TRUE,

    FUN.VALUE = logical(1)
  ),

  Installed_Version = vapply(

    packages,

    function(pkg) {

      if (!requireNamespace(pkg, quietly = TRUE)) {

        return(NA_character_)
      }

      as.character(packageVersion(pkg))
    },

    character(1)
  )
)

software_requirements$Version_Interpretation <-

  "Version installed during Step 09C; not a verified minimum version"

software_environment <- data.frame(

  Item = c(

    "R version",

    "Operating system",

    "Platform",

    "Architecture",

    "Locale",

    "Documentation date"
  ),

  Value = c(

    R.version.string,

    Sys.info()[["sysname"]],

    R.version$platform,

    R.version$arch,

    Sys.getlocale(),

    as.character(Sys.Date())
  )
)

# ============================================================
# 13. RAW SOURCE FILE INVENTORY
# ============================================================

raw_files <- list.files(

  "01_Raw_Data",

  recursive = TRUE,

  full.names = TRUE,

  all.files = FALSE
)

raw_files <- raw_files[

  !file.info(raw_files)$isdir
]

raw_files <- sort(unique(raw_files))

# Raw data checksums may take time because the
# cBioPortal archives are large.

cat(

  "Raw source files discovered:",

  length(raw_files),

  "\n"
)

raw_inventory <- data.frame(

  File = basename(raw_files),

  Relative_Path = relative_path(raw_files),

  Bytes = file.info(raw_files)$size,

  Modified_Time = as.character(

    file.info(raw_files)$mtime
  ),

  SHA256 = rep(

    NA_character_,

    length(raw_files)
  )
)

for (i in seq_len(nrow(raw_inventory))) {

  cat(

    "Hashing raw source",

    i,

    "of",

    nrow(raw_inventory),

    ":",

    raw_inventory$File[i],

    "\n"
  )

  raw_inventory$SHA256[i] <- network_sha256(

    raw_files[i]
  )
}

raw_inventory$Release_Status <-

  "Internal source inventory; redistribution requires review"

# Includes inspected but unused files.
# File presence does not imply use in classification.

# ============================================================
# 14. SOURCE ACQUISITION DOCUMENTATION
# ============================================================

source_acquisition <- data.frame(

  Source = c(

    "Genomic Data Commons",

    "Ceccarelli et al. (2016)",

    "cBioPortal TCGA-GBM PanCancer Atlas",

    "cBioPortal TCGA-LGG PanCancer Atlas",

    "Zakharova et al. (2023)",

    "de Mendonca et al. (2025)"
  ),

  Source_Locator = c(

    "https://portal.gdc.cancer.gov/",

    "NIHMS746836-supplement-8.xlsx",

    "https://datahub.assets.cbioportal.org/gbm_tcga_pan_can_atlas_2018.tar.gz",

    "https://datahub.assets.cbioportal.org/lgg_tcga_pan_can_atlas_2018.tar.gz",

    "ijms-2057006_Table S2.xlsx",

    "Published supplementary classification and IDH files"
  ),

  Workflow_Role = c(

    "Population inventory and coverage",

    "Curated histological and molecular evidence",

    "Complementary clinical and molecular evidence",

    "Complementary clinical and molecular evidence",

    "Previous-study classification benchmarking",

    "Secondary IDH evidence and benchmarking"
  ),

  Acquisition_Status = c(

    "Previously acquired",

    "Previously acquired",

    "Previously acquired",

    "Previously acquired",

    "Previously acquired",

    "Previously acquired"
  ),

  Release_Review = paste(

    "Confirm exact source version, acquisition instructions",

    "and redistribution permissions before deposition."
  )
)

# Source_Locator contains established project locators.
# This script does not re-download data or certify that
# external URLs are currently available.

# ============================================================
# 15. CONSTRUCT ALL TEN FROZEN COHORTS
# ============================================================

membership_fields <- c(

  "Frozen_Principal_GBM",

  "Frozen_Conservative_GBM",

  "Frozen_Provisional_GBM",

  "Frozen_Expanded_GBM",

  "Frozen_Legacy_TCGA_GBM",

  "Frozen_IDH_WT_Legacy_GBM"
)

stopifnot(

  all(membership_fields %in% names(resource)),

  all(

    vapply(

      resource[membership_fields],

      is.logical,

      logical(1)
    )
  ),

  !anyNA(resource[membership_fields]),

  !anyNA(resource$Final_Classification)
)

principal <- subset(

  resource,

  Frozen_Principal_GBM
)

conservative <- subset(

  resource,

  Frozen_Conservative_GBM
)

provisional <- subset(

  resource,

  Frozen_Provisional_GBM
)

expanded <- subset(

  resource,

  Frozen_Expanded_GBM
)

legacy <- subset(

  resource,

  Frozen_Legacy_TCGA_GBM
)

idh_legacy <- subset(

  resource,

  Frozen_IDH_WT_Legacy_GBM
)

recovered <- subset(

  principal,

  GDC_Project == "TCGA-LGG"
)

cohort_ids <- list(

  GBM_CNS5_Principal = principal$Patient_ID,

  GBM_CNS5_Conservative = conservative$Patient_ID,

  GBM_CNS5_Provisional = provisional$Patient_ID,

  Non_GBM = resource$Patient_ID[

    resource$Final_Classification == "Non_GBM"
  ],

  Unresolved = resource$Patient_ID[

    resource$Final_Classification == "Unresolved"
  ],

  Not_Assessed = resource$Patient_ID[

    resource$Final_Classification == "Not_Assessed"
  ],

  Legacy_TCGA_GBM = legacy$Patient_ID,

  IDH_WT_Legacy_GBM = idh_legacy$Patient_ID,

  GBM_CNS5_Expanded = expanded$Patient_ID,

  Recovered_LGG = recovered$Patient_ID
)

# ============================================================
# 16. MEMBERSHIP HASH VERIFICATION
# ============================================================

observed_hashes <- data.frame(

  Cohort = names(cohort_ids),

  Observed_Patients = vapply(

    cohort_ids,

    length,

    integer(1)
  ),

  Observed_SHA256 = vapply(

    cohort_ids,

    membership_hash,

    character(1)
  )
)

membership_verification <- membership_reference %>%

  transmute(

    Cohort,

    Expected_Patients = Patients,

    Expected_SHA256 = SHA256
  ) %>%

  full_join(

    observed_hashes,

    by = "Cohort"
  ) %>%

  mutate(

    Status = ifelse(

      !is.na(Expected_SHA256) &

        !is.na(Observed_SHA256) &

        Expected_Patients == Observed_Patients &

        Expected_SHA256 == Observed_SHA256,

      "PASS",

      "FAIL"
    )
  )

# ============================================================
# 17. CLASSIFICATION CHECKSUM
# ============================================================

classification_string <- paste(

  resource$Patient_ID,

  resource$Final_Classification,

  resource$Frozen_Principal_GBM,

  resource$Frozen_Conservative_GBM,

  resource$Frozen_Legacy_TCGA_GBM,

  resource$Frozen_IDH_WT_Legacy_GBM,

  sep = "|"
)

observed_classification_hash <- digest::digest(

  paste(

    sort(classification_string),

    collapse = "\n"
  ),

  algo = "sha256",

  serialize = FALSE
)

expected_classification_hash <- paste0(

  "fe05b52e14e94316ad745794607ae28a",

  "4aa0e8cf836961e4ed2fb3e24201a0eb"
)

classification_verification <- data.frame(

  Expected_SHA256 = expected_classification_hash,

  Observed_SHA256 = observed_classification_hash,

  Status = ifelse(

    observed_classification_hash ==

      expected_classification_hash,

    "PASS",

    "FAIL"
  )
)

# ============================================================
# 18. ISOLATED EXAMPLE COHORT-SELECTION TEST
# ============================================================

# This is a genuine execution test using a new
# R process and a temporary working directory.
#
# It does not execute the complete upstream
# classification workflow.

test_dir <- tempfile(

  "GBM_CNS5_External_User_Test_"
)

dir.create(test_dir)

test_resource <- file.path(

  test_dir,

  "GBM_CNS5_Final_Patient_Resource.csv"
)

test_script <- file.path(

  test_dir,

  "Example_Cohort_Selection.R"
)

stopifnot(

  file.copy(

    local_files[["Resource"]],

    test_resource
  ),

  file.copy(

    local_files[["Example_Script"]],

    test_script
  )
)

rscript_executable <- file.path(

  R.home("bin"),

  if (.Platform$OS.type == "windows") {

    "Rscript.exe"

  } else {

    "Rscript"
  }
)

stopifnot(

  file.exists(rscript_executable)
)

run_example <- function() {

  original_wd <- getwd()

  on.exit(

    setwd(original_wd),

    add = TRUE
  )

  setwd(test_dir)

  result <- tryCatch(

    suppressWarnings(

      system2(

        command = rscript_executable,

        args = c(

          "--vanilla",

          shQuote("Example_Cohort_Selection.R")
        ),

        stdout = TRUE,

        stderr = TRUE
      )
    ),

    error = function(e) {

      x <- conditionMessage(e)

      attr(x, "status") <- 1L

      x
    }
  )

  exit_status <- attr(

    result,

    "status"
  )

  if (is.null(exit_status)) {

    exit_status <- 0L
  }

  list(

    Output = as.character(result),

    Exit_Status = exit_status
  )
}

cat("\nExecuting isolated cohort-selection example...\n")

example_result <- run_example()

writeLines(

  c(

    paste(

      "Exit status:",

      example_result$Exit_Status
    ),

    "",

    example_result$Output
  ),

  file.path(

    qc_dir,

    "Example_Execution_Log.txt"
  )
)

example_output_dir <- file.path(

  test_dir,

  "GBM_CNS5_Example_Outputs"
)

# ============================================================
# 19. VERIFY EXAMPLE OUTPUTS BY EXACT PATIENT ID
# ============================================================

# Correct counts alone are insufficient.
# Compare every exported patient identifier.

example_expected <- list(

  Principal_GBM = principal$Patient_ID,

  Conservative_GBM = conservative$Patient_ID,

  Provisional_GBM = provisional$Patient_ID,

  Expanded_GBM = expanded$Patient_ID,

  Legacy_TCGA_GBM = legacy$Patient_ID,

  IDH_WT_Legacy_GBM = idh_legacy$Patient_ID,

  Recovered_LGG = recovered$Patient_ID
)

example_verification <- bind_rows(

  lapply(

    names(example_expected),

    function(cohort) {

      expected_ids <- example_expected[[cohort]]

      output_file <- file.path(

        example_output_dir,

        paste0(cohort, "_Patient_IDs.csv")
      )

      exists <- file.exists(output_file)

      actual_ids <- character()

      valid_structure <- FALSE

      if (exists) {

        tab <- read_csv(

          output_file,

          show_col_types = FALSE,

          col_types = cols(

            .default = col_character()
          )
        )

        valid_structure <- identical(

          names(tab),

          "Patient_ID"
        )

        if (valid_structure) {

          actual_ids <- tab$Patient_ID
        }
      }

      exact_match <-

        exists &&

        valid_structure &&

        !anyNA(actual_ids) &&

        !anyDuplicated(actual_ids) &&

        length(expected_ids) == length(actual_ids) &&

        setequal(expected_ids, actual_ids)

      data.frame(

        Cohort = cohort,

        Expected_Patients = length(expected_ids),

        Observed_Patients = length(actual_ids),

        File_Exists = exists,

        Exact_Membership_Match = exact_match,

        Expected_SHA256 = membership_hash(

          expected_ids
        ),

        Observed_SHA256 = if (exists) {

          membership_hash(actual_ids)

        } else {

          NA_character_
        },

        Status = ifelse(

          exact_match,

          "PASS",

          "FAIL"
        )
      )
    }
  )
)

example_summary_file <- file.path(

  example_output_dir,

  "Cohort_Summary.csv"
)

example_summary_matches <- FALSE

if (file.exists(example_summary_file)) {

  example_summary <- read_csv(

    example_summary_file,

    show_col_types = FALSE
  )

  if (

    all(

      c("Cohort", "Patients") %in%

      names(example_summary)
    )
  ) {

    expected_counts <- vapply(

      example_expected,

      length,

      integer(1)
    )

    example_summary_matches <-

      nrow(example_summary) ==

      length(expected_counts) &&

      !anyDuplicated(example_summary$Cohort) &&

      setequal(

        example_summary$Cohort,

        names(expected_counts)
      ) &&

      all(

        example_summary$Patients ==

          unname(

            expected_counts[example_summary$Cohort]
          )
      )
  }
}

# Preserve the example outputs for review.

if (dir.exists(example_output_dir)) {

  preserved_example_dir <- file.path(

    output_dir,

    "Example_Execution_Outputs"
  )

  dir.create(

    preserved_example_dir,

    showWarnings = FALSE
  )

  file.copy(

    list.files(

      example_output_dir,

      full.names = TRUE
    ),

    preserved_example_dir,

    overwrite = TRUE
  )
}

example_resource_unchanged <- identical(

  file_sha256(test_resource),

  resource_hash_before
)

cat(

  "Example execution exit status:",

  example_result$Exit_Status,

  "\n"
)

print(example_verification)

# ============================================================
# 20. PUBLICATION FILE CHECKSUM MANIFEST
# ============================================================

# Explicitly exclude the 295-variable master resource.
# Candidate files still require release-scope review.

figure_dir <- "07_Figures/Data_Descriptor"

final_figure_stems <- c(

  "Figure_1_Data_Integration_Workflow_Corrected",

  "Figure_2_Classification_Workflow_Final",

  "Figure_3_Classification_and_Evidence_Revised",

  "Figure_4_Technical_Validation"
)

figure_files <- unlist(

  lapply(

    final_figure_stems,

    function(stem) {

      file.path(

        figure_dir,

        paste0(

          stem,

          c(".pdf", ".png", ".tiff")
        )
      )
    }
  ),

  use.names = FALSE
)

figure_inventory <- data.frame(

  File = basename(figure_files),

  Relative_Path = figure_files,

  Exists = file.exists(figure_files)
)

publication_files <- unique(

  c(

    unname(input_files),

    paste0(

      "09_Final_Resource/",

      "GBM_CNS5_Principal.csv"
    ),

    paste0(

      "09_Final_Resource/",

      "GBM_CNS5_Conservative.csv"
    ),

    list.files(

      "09_Final_Resource",

      pattern = "_Patient_IDs\\.csv$",

      full.names = TRUE
    ),

    paste0(

      "08_Tables/Data_Descriptor/",

      "08C_Main_Publication_Tables.xlsx"
    ),

    paste0(

      "08_Tables/Data_Descriptor/",

      "08C_Supplementary_Publication_Tables.xlsx"
    ),

    "10_Documentation/Resource_Inventory.csv",

    "10_Documentation/Publication_Scope.csv",

    figure_files,

    script_paths
  )
)

publication_files <- publication_files[

  file.exists(publication_files)
]

# Normalize paths before removing duplicates.

publication_files <- unique(

  normalizePath(

    publication_files,

    winslash = "/"
  )
)

file_manifest <- data.frame(

  File = basename(publication_files),

  Relative_Path = relative_path(publication_files),

  Bytes = file.info(publication_files)$size,

  SHA256 = vapply(

    publication_files,

    network_sha256,

    character(1)
  ),

  Release_Status = "Candidate; final review required"
)

# ============================================================
# 21. SCREEN COHORT EXPORTS FOR MASTER-ONLY VARIABLES
# ============================================================

# Prevent accidental distribution of unnecessary
# inherited variables.

cohort_export_paths <- c(

  paste0(

    "09_Final_Resource/",

    "GBM_CNS5_Principal.csv"
  ),

  paste0(

    "09_Final_Resource/",

    "GBM_CNS5_Conservative.csv"
  )
)

export_scope_review <- bind_rows(

  lapply(

    cohort_export_paths,

    function(path) {

      if (!file.exists(path)) {

        return(

          data.frame(

            File = basename(path),

            Exists = FALSE,

            Columns = NA_integer_,

            Master_Only_Columns = NA_integer_,

            Additional_Column_Names = "",

            Status = "Missing"
          )
        )
      }

      staged <- tempfile(fileext = ".csv")

      on.exit(unlink(staged), add = TRUE)

      stopifnot(file.copy(path, staged))

      headers <- names(

        read_csv(

          staged,

          n_max = 0,

          show_col_types = FALSE
        )
      )

      extra <- setdiff(

        headers,

        names(resource)
      )

      data.frame(

        File = basename(path),

        Exists = TRUE,

        Columns = length(headers),

        Master_Only_Columns = length(extra),

        Additional_Column_Names = paste(

          extra,

          collapse = " | "
        ),

        Status = ifelse(

          length(extra) == 0,

          "Within primary variable scope",

          "Create restricted public export"
        )
      )
    }
  )
)

# The full workbook also requires release-scope review.
# This inventories its worksheets without distributing it.

resource_workbook_sheets <- data.frame(

  Worksheet = getSheetNames(

    local_files[["Resource_Workbook"]]
  ),

  Release_Status = "Review worksheet before public release"
)

# ============================================================
# 22. GENERATE RESTRICTED PUBLIC COHORT EXPORTS
# ============================================================

# These outputs contain exactly the primary resource
# columns, regardless of the original cohort export scope.
#
# Existing frozen cohort files remain unchanged.

public_export_dir <- file.path(

  output_dir,

  "Public_Cohort_Exports"
)

dir.create(

  public_export_dir,

  showWarnings = FALSE
)

public_cohorts <- list(

  GBM_CNS5_Principal = principal,

  GBM_CNS5_Conservative = conservative
)

for (nm in names(public_cohorts)) {

  dat <- public_cohorts[[nm]][

    ,

    names(resource),

    drop = FALSE
  ]

  write.csv(

    dat,

    file.path(

      public_export_dir,

      paste0(nm, "_Public.csv")
    ),

    row.names = FALSE,

    na = "",

    fileEncoding = "UTF-8"
  )
}

public_export_verification <- bind_rows(

  lapply(

    names(public_cohorts),

    function(nm) {

      path <- file.path(

        public_export_dir,

        paste0(nm, "_Public.csv")
      )

      exported <- read_csv(

        path,

        show_col_types = FALSE,

        guess_max = 1133
      )

      expected <- public_cohorts[[nm]]

      # Compare all fields after consistent CSV loading.

      all_fields_match <- all(

        vapply(

          names(resource),

          function(variable) {

            isTRUE(

              all.equal(

                as.character(exported[[variable]]),

                as.character(expected[[variable]]),

                check.attributes = FALSE
              )
            )
          },

          logical(1)
        )
      )

      valid <- identical(

        names(exported),

        names(resource)
      ) &&

        nrow(exported) == nrow(expected) &&

        identical(

          exported$Patient_ID,

          expected$Patient_ID
        ) &&

        all_fields_match

      data.frame(

        File = basename(path),

        Patients = nrow(exported),

        Variables = ncol(exported),

        All_Fields_Match = all_fields_match,

        SHA256 = network_sha256(path),

        Status = ifelse(valid, "PASS", "FAIL")
      )
    }
  )
)

# ============================================================
# 23. CHECK FROZEN RESOURCE INTEGRITY
# ============================================================

resource_hash_after <- network_sha256(

  input_files[["Resource"]]
)

resource_workbook_hash_after <- network_sha256(

  input_files[["Resource_Workbook"]]
)

frozen_integrity <- data.frame(

  Resource = c(

    basename(input_files[["Resource"]]),

    basename(input_files[["Resource_Workbook"]])
  ),

  SHA256_Before = c(

    resource_hash_before,

    resource_workbook_hash_before
  ),

  SHA256_After = c(

    resource_hash_after,

    resource_workbook_hash_after
  )
)

frozen_integrity$Status <- ifelse(

  !is.na(frozen_integrity$SHA256_After) &

    frozen_integrity$SHA256_Before ==

    frozen_integrity$SHA256_After,

  "PASS",

  "FAIL"
)

# ============================================================
# 24. REPRODUCIBILITY READINESS ASSESSMENT
# ============================================================

# Do not confuse successful cohort selection with
# a complete end-to-end reconstruction.

readiness <- data.frame(

  Component = c(

    "Frozen patient resource integrity",

    "Frozen cohort membership integrity",

    "Primary variable documentation",

    "Core upstream script availability",

    "Script syntax validation",

    "Software dependency inventory",

    "Raw source inventory",

    "Example cohort-selection execution",

    "Exact exported cohort membership",

    "Restricted public cohort exports",

    "Portable upstream scripts",

    "Exact source reacquisition",

    "Source redistribution rights",

    "Clean-environment upstream reconstruction",

    "Repository DOI and final release metadata"
  ),

  Status = c(

    ifelse(

      all(frozen_integrity$Status == "PASS"),

      "Verified",

      "Failed"
    ),

    ifelse(

      all(membership_verification$Status == "PASS"),

      "Verified",

      "Failed"
    ),

    "Documented; targeted provenance review completed",

    ifelse(

      all(workflow$Exists),

      "Available",

      "Incomplete"
    ),

    ifelse(

      all(script_inventory$Syntax_Valid),

      "Passed",

      "Review required"
    ),

    "Recorded",

    "Recorded; source-role distinction retained",

    ifelse(

      example_result$Exit_Status == 0,

      "Passed",

      "Failed"
    ),

    ifelse(

      all(example_verification$Status == "PASS"),

      "Verified",

      "Failed"
    ),

    ifelse(

      all(public_export_verification$Status == "PASS"),

      "Verified",

      "Failed"
    ),

    "Pending portability corrections and review",

    "Not tested in this stage",

    "Pending rights review",

    "Not performed in this stage",

    "Pending deposition"
  )
)

# ============================================================
# 25. QUALITY CONTROL
# ============================================================

reproducibility_qc <- data.frame(

  Check = character(),

  Observed = character(),

  Expected = character(),

  Status = character()
)

add_check <- function(check, observed, expected) {

  passed <- identical(

    as.character(observed),

    as.character(expected)
  )

  reproducibility_qc <<- bind_rows(

    reproducibility_qc,

    data.frame(

      Check = check,

      Observed = as.character(observed),

      Expected = as.character(expected),

      Status = ifelse(

        passed,

        "PASS",

        "FAIL"
      )
    )
  )
}

add_check(

  "Primary resource records",

  nrow(resource),

  1133
)

add_check(

  "Primary resource variables",

  ncol(resource),

  50
)

add_check(

  "Final dictionary variables",

  nrow(dictionary),

  50
)

add_check(

  "Final dictionary variable order",

  identical(dictionary$Variable, names(resource)),

  TRUE
)

add_check(

  "Final H3 diagnostic role corrected",

  dictionary$Diagnostic_Role[h3_row] == new_role,

  TRUE
)

add_check(

  "Previous resource audit checks passed",

  sum(previous_audit_checks$Status == "PASS"),

  121
)

add_check(

  "Previous publication table checks passed",

  sum(previous_publication_qc$Status == "PASS"),

  34
)

add_check(

  "Previous dictionary verification checks passed",

  sum(previous_dictionary_qc$Status == "PASS"),

  23
)

add_check(

  "Previous documentation checks passed",

  sum(previous_documentation_qc$Status == "PASS"),

  32
)

add_check(

  "Core upstream scripts located",

  sum(workflow$Exists),

  11
)

add_check(

  "Unreadable scripts",

  sum(!script_inventory$Read_Success),

  0
)

add_check(

  "Script syntax failures",

  sum(!script_inventory$Syntax_Valid),

  0
)

add_check(

  "Script checksum failures",

  sum(is.na(script_inventory$SHA256)),

  0
)

add_check(

  "Upstream script checksum changes since Step 09A",

  sum(script_hash_comparison$Status != "Unchanged"),

  0
)

add_check(

  "Software dependencies not installed",

  sum(!software_requirements$Installed),

  0
)

add_check(

  "Raw source inventory populated",

  nrow(raw_inventory) > 0,

  TRUE
)

add_check(

  "Raw source checksum failures",

  sum(is.na(raw_inventory$SHA256)),

  0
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

  "Recovered LGG patients",

  nrow(recovered),

  48
)

add_check(

  "Provisional cohort patients",

  nrow(provisional),

  127
)

add_check(

  "Expanded cohort patients",

  nrow(expanded),

  514
)

add_check(

  "Frozen membership hashes verified",

  sum(membership_verification$Status == "PASS"),

  10
)

add_check(

  "Frozen membership hash discrepancies",

  sum(membership_verification$Status != "PASS"),

  0
)

add_check(

  "Complete classification checksum",

  classification_verification$Status,

  "PASS"
)

add_check(

  "Conservative membership outside principal cohort",

  sum(

    !conservative$Patient_ID %in%

      principal$Patient_ID
  ),

  0
)

add_check(

  "Isolated example R process exit status",

  example_result$Exit_Status,

  0
)

add_check(

  "Example cohort memberships verified",

  sum(example_verification$Status == "PASS"),

  7
)

add_check(

  "Example cohort summary matches expected counts",

  example_summary_matches,

  TRUE
)

add_check(

  "Example input dataset unchanged",

  example_resource_unchanged,

  TRUE
)

add_check(

  "Public cohort exports verified",

  sum(public_export_verification$Status == "PASS"),

  2
)

add_check(

  "Public cohort exports contain exactly 50 variables",

  all(public_export_verification$Variables == 50),

  TRUE
)

add_check(

  "Publication figure files present",

  sum(figure_inventory$Exists),

  12
)

add_check(

  "Publication candidate checksum failures",

  sum(is.na(file_manifest$SHA256)),

  0
)

add_check(

  "Frozen resource files modified",

  sum(frozen_integrity$Status != "PASS"),

  0
)

failed_checks <- reproducibility_qc %>%

  filter(Status != "PASS")

# ============================================================
# 26. REPRODUCIBILITY SUMMARY
# ============================================================

reproducibility_summary <- data.frame(

  Metric = c(

    "Registered patients",

    "Assessed patients",

    "Primary resource variables",

    "Principal GBM patients",

    "Conservative GBM patients",

    "Core upstream scripts located",

    "Documentation scripts located",

    "Scripts inspected",

    "Software dependencies identified",

    "Raw source files inventoried",

    "Publication candidate files hashed",

    "Portability findings",

    "Frozen membership hashes passed",

    "Example cohorts verified",

    "Restricted public exports verified",

    "QC checks",

    "QC checks passed",

    "QC checks failed",

    "Frozen resource files changed"
  ),

  Count = c(

    nrow(resource),

    sum(

      resource$Final_Classification !=

        "Not_Assessed"
    ),

    ncol(resource),

    nrow(principal),

    nrow(conservative),

    sum(workflow$Exists),

    sum(documentation_workflow$Exists),

    nrow(script_inventory),

    nrow(software_requirements),

    nrow(raw_inventory),

    nrow(file_manifest),

    nrow(portability_review),

    sum(membership_verification$Status == "PASS"),

    sum(example_verification$Status == "PASS"),

    sum(public_export_verification$Status == "PASS"),

    nrow(reproducibility_qc),

    sum(reproducibility_qc$Status == "PASS"),

    nrow(failed_checks),

    sum(frozen_integrity$Status != "PASS")
  )
)

# ============================================================
# 27. MARKDOWN TABLE HELPER
# ============================================================

markdown_table <- function(data) {

  data <- as.data.frame(data)

  clean <- function(x) {

    x <- as.character(x)

    x[is.na(x)] <- ""

    x <- gsub("[\r\n]+", " ", x)

    gsub("|", "&#124;", x, fixed = TRUE)
  }

  header <- paste0(

    "| ",

    paste(clean(names(data)), collapse = " | "),

    " |"
  )

  separator <- paste0(

    "| ",

    paste(rep("---", ncol(data)), collapse = " | "),

    " |"
  )

  rows <- if (nrow(data) > 0) {

    apply(

      data,

      1,

      function(x) {

        paste0(

          "| ",

          paste(clean(x), collapse = " | "),

          " |"
        )
      }
    )

  } else {

    character()
  }

  c(header, separator, rows)
}

# ============================================================
# 28. GENERATE REPRODUCIBILITY GUIDE
# ============================================================

guide <- c(

  "# GBM-CNS5 Reproducibility Guide",

  "",

  "## 1. Purpose",

  "",

  paste(

    "This guide documents the computational",

    "workflow used to construct the WHO CNS5-aligned",

    "GBM-CNS5 retrospective patient resource."
  ),

  "",

  "## 2. Resource scope",

  "",

  "- Registered GDC patients: 1,133.",

  "- Assessed patients: 1,122.",

  "- Primary resource variables: 50.",

  "- Principal GBM patients: 387.",

  "- Conservative GBM patients: 357.",

  "- Provisional GBM patients: 127.",

  "- Expanded GBM patients: 514.",

  "",

  paste(

    "The detailed 295-variable intermediate master",

    "evidence resource is retained internally.",

    "It is not required for routine cohort selection."
  ),

  "",

  "## 3. Two levels of reproducibility",

  "",

  "### Level 1: Published resource reuse",

  "",

  paste(

    "Researchers can select the frozen cohorts directly",

    "using the primary resource CSV and the example R script."
  ),

  "",

  paste(

    "The example script was tested using an isolated",

    "temporary working directory and a separate",

    "Rscript --vanilla process."
  ),

  "",

  paste(

    "Execution exit status:",

    example_result$Exit_Status
  ),

  "",

  markdown_table(

    example_verification[, c(

      "Cohort",

      "Expected_Patients",

      "Observed_Patients",

      "Status"
    )]
  ),

  "",

  paste(

    "Exact patient identifiers and membership checksums",

    "were compared, rather than cohort counts alone."
  ),

  "",

  "### Level 2: End-to-end workflow reconstruction",

  "",

  paste(

    "Researchers reconstructing the resource must obtain",

    "the original source inputs and execute the upstream",

    "scripts in their documented order."
  ),

  "",

  paste(

    "A complete clean-environment reconstruction",

    "was not performed during this documentation stage."
  ),

  "",

  "## 4. Software environment",

  "",

  markdown_table(software_environment),

  "",

  markdown_table(software_requirements[, c(

    "Package",

    "Installed_Version"
  )]),

  "",

  paste(

    "Package versions describe the environment used",

    "during this verification stage and are not",

    "independently established minimum versions."
  ),

  "",

  "## 5. Original source data",

  "",

  markdown_table(source_acquisition[, c(

    "Source",

    "Source_Locator",

    "Workflow_Role"
  )]),

  "",

  paste(

    "Consult the source manifest and raw file inventory",

    "for original filenames, provenance and checksums."
  ),

  "",

  paste(

    "Raw source files may include supplementary",

    "material inspected during exploratory preparation",

    "but not used in the final classification."
  ),

  "",

  paste(

    "Brennan et al. (2013) was not a contributing",

    "diagnostic integration source in the frozen resource."
  ),

  "",

  "## 6. Upstream execution order",

  "",

  markdown_table(workflow[, c(

    "Order",

    "Script",

    "Purpose"
  )]),

  "",

  paste(

    "The original scripts may contain local project paths.",

    "Consult Script_Portability_Review.csv before",

    "executing them on another computer."
  ),

  "",

  paste(

    "Do not execute the workflow over an existing",

    "frozen publication resource. Use a separate",

    "reconstruction directory."
  ),

  "",

  "## 7. Additional publication scripts",

  "",

  markdown_table(documentation_workflow[, c(

    "Order",

    "Script",

    "Purpose",

    "Exists"
  )]),

  "",

  paste(

    "These scripts generate the audit, figures, tables",

    "and documentation after the core resource is constructed."
  ),

  "",

  paste(

    "Survival and downstream biological analysis scripts",

    "are outside the Data Descriptor workflow."
  ),

  "",

  "## 8. Frozen membership verification",

  "",

  paste(

    "The following patient groups have version-specific",

    "SHA-256 membership hashes."
  ),

  "",

  markdown_table(membership_verification[, c(

    "Cohort",

    "Observed_Patients",

    "Observed_SHA256",

    "Status"
  )]),

  "",

  "Membership hashes are calculated in R as follows:",

  "",

  "```r",

  "library(digest)",

  "",

  "membership_hash <- function(ids) {",

  "  digest(",

  '    paste(sort(unique(as.character(ids))), collapse = "\\n"),',

  '    algo = "sha256",',

  "    serialize = FALSE",

  "  )",

  "}",

  "```",

  "",

  "## 9. File integrity verification",

  "",

  paste(

    "File_SHA256_Manifest.csv records candidate file",

    "checksums before final release packaging."
  ),

  "",

  paste(

    "Raw_Source_File_Inventory.csv records local",

    "source file checksums."
  ),

  "",

  paste(

    "A final repository manifest must be regenerated",

    "after assembling the exact public release."
  ),

  "",

  "## 10. Public cohort exports",

  "",

  paste(

    "Restricted principal and conservative exports",

    "contain exactly the 50 primary resource variables."
  ),

  "",

  paste(

    "These are preferred over any older exports",

    "that retain master-only intermediate fields."
  ),

  "",

  "## 11. Methodological qualifications",

  "",

  paste(

    "- Historical GBM histology is a proxy for",

    "qualifying grade 4 histological features."
  ),

  paste(

    "- Sequencing participation without a reported",

    "defining H3 hotspot does not establish",

    "locus-specific callability."
  ),

  paste(

    "- Unknown and unverified molecular evidence",

    "must not be treated as negative evidence."
  ),

  paste(

    "- Curated combined chromosome 7/10 evidence",

    "cannot independently establish principal",

    "eligibility when methodology is unverified."
  ),

  paste(

    "- Provisional cases are not equivalent",

    "to supported GBM."
  ),

  paste(

    "- Previous study agreement is not independent",

    "clinical diagnostic validation."
  ),

  "",

  "## 12. Reproducibility readiness",

  "",

  markdown_table(readiness),

  "",

  "## 13. Release requirements",

  "",

  paste(

    "Before public deposition, complete source-rights",

    "review, script portability corrections, source",

    "acquisition instructions and final package validation."
  ),

  "",

  paste(

    "Repository DOI, author metadata, release version",

    "and licensing remain pending."
  ),

  "",

  paste(

    "A successful documentation audit must not be",

    "described as a successful end-to-end reconstruction."
  )
)

guide_file <- file.path(

  output_dir,

  "Reproducibility_Guide.md"
)

writeLines(

  enc2utf8(guide),

  guide_file,

  useBytes = TRUE
)

# ============================================================
# 29. EXPORT MACHINE-READABLE DOCUMENTATION
# ============================================================

workflow_export <- workflow %>%

  select(-Absolute_Path)

documentation_export <- documentation_workflow %>%

  select(-Absolute_Path)

export_tables <- list(

  Reproducibility_Summary = reproducibility_summary,

  Workflow_Execution_Order = workflow_export,

  Documentation_Workflow = documentation_export,

  Script_Inventory = script_inventory,

  Script_Hash_Comparison = script_hash_comparison,

  Script_Portability_Review = portability_review,

  Script_Portability_Summary = portability_summary,

  Software_Requirements = software_requirements,

  Software_Environment = software_environment,

  Package_Script_References = package_references,

  Source_Data_Manifest = source_manifest,

  Source_Acquisition = source_acquisition,

  Raw_Source_File_Inventory = raw_inventory,

  File_SHA256_Manifest = file_manifest,

  Membership_Hashes = membership_verification,

  Classification_Checksum = classification_verification,

  Example_Cohort_Verification = example_verification,

  Figure_Inventory = figure_inventory,

  Cohort_Export_Scope = export_scope_review,

  Public_Export_Verification = public_export_verification,

  Resource_Workbook_Sheets = resource_workbook_sheets,

  Frozen_Resource_Integrity = frozen_integrity,

  Dictionary_Correction = dictionary_correction,

  Reproducibility_Readiness = readiness,

  Reproducibility_QC = reproducibility_qc,

  Failed_Checks = failed_checks,

  Cohort_Definitions = cohort_definitions,

  Limitations = limitations,

  References = references
)

for (nm in names(export_tables)) {

  write.csv(

    export_tables[[nm]],

    file.path(

      output_dir,

      paste0(nm, ".csv")
    ),

    row.names = FALSE,

    na = "",

    fileEncoding = "UTF-8"
  )
}

# ============================================================
# 30. FORMATTED EXCEL WORKBOOK
# ============================================================

write_reproducibility_workbook <- function(

  tables,

  filename

) {

  wb <- createWorkbook()

  header_style <- createStyle(

    fontName = "Arial",

    fontSize = 10,

    fontColour = "#FFFFFF",

    fgFill = "#203864",

    textDecoration = "bold",

    wrapText = TRUE,

    valign = "center"
  )

  body_style <- createStyle(

    fontName = "Arial",

    fontSize = 10,

    wrapText = TRUE,

    valign = "top"
  )

  pass_style <- createStyle(

    fgFill = "#E2F0D9",

    fontColour = "#375623"
  )

  fail_style <- createStyle(

    fgFill = "#FCE4D6",

    fontColour = "#9C0006"
  )

  for (nm in names(tables)) {

    tab <- as.data.frame(tables[[nm]])

    stopifnot(nchar(nm) <= 31)

    addWorksheet(

      wb,

      nm,

      gridLines = FALSE
    )

    writeData(

      wb,

      nm,

      tab,

      headerStyle = header_style,

      withFilter = nrow(tab) > 0
    )

    setRowHeights(

      wb,

      nm,

      rows = 1,

      heights = 36
    )

    if (nrow(tab) > 0) {

      addStyle(

        wb,

        nm,

        body_style,

        rows = seq.int(2, nrow(tab) + 1),

        cols = seq_len(ncol(tab)),

        gridExpand = TRUE,

        stack = TRUE
      )
    }

    widths <- vapply(

      seq_len(ncol(tab)),

      function(j) {

        values <- c(

          names(tab)[j],

          as.character(tab[[j]])
        )

        values <- values[!is.na(values)]

        min(

          70,

          max(15, nchar(values) + 3)
        )
      },

      numeric(1)
    )

    setColWidths(

      wb,

      nm,

      cols = seq_len(ncol(tab)),

      widths = widths
    )

    if ("Status" %in% names(tab)) {

      status_col <- match(

        "Status",

        names(tab)
      )

      pass_rows <- which(

        tab$Status %in% c(

          "PASS",

          "Verified",

          "Passed",

          "Unchanged"
        )
      )

      fail_rows <- which(

        tab$Status %in% c(

          "FAIL",

          "Failed",

          "Missing"
        )
      )

      if (length(pass_rows) > 0) {

        addStyle(

          wb,

          nm,

          pass_style,

          rows = pass_rows + 1,

          cols = status_col,

          stack = TRUE
        )
      }

      if (length(fail_rows) > 0) {

        addStyle(

          wb,

          nm,

          fail_style,

          rows = fail_rows + 1,

          cols = status_col,

          stack = TRUE
        )
      }
    }

    freezePane(

      wb,

      nm,

      firstActiveRow = 2,

      firstActiveCol = 2
    )
  }

  saveWorkbook(

    wb,

    filename,

    overwrite = TRUE
  )
}

reproducibility_workbook <- file.path(

  output_dir,

  "09C_Reproducibility_Documentation.xlsx"
)

write_reproducibility_workbook(

  export_tables,

  reproducibility_workbook
)

# ============================================================
# 31. FOCUSED QUALITY CONTROL WORKBOOK
# ============================================================

qc_workbook <- file.path(

  qc_dir,

  "09C_Reproducibility_QC.xlsx"
)

write_reproducibility_workbook(

  list(

    Summary = reproducibility_summary,

    Reproducibility_QC = reproducibility_qc,

    Failed_Checks = failed_checks,

    Readiness = readiness,

    Membership_Hashes = membership_verification,

    Classification_Checksum = classification_verification,

    Example_Cohort_Verification = example_verification,

    Public_Export_Verification = public_export_verification,

    Frozen_Resource_Integrity = frozen_integrity,

    Script_Portability_Summary = portability_summary,

    Script_Hash_Comparison = script_hash_comparison,

    Dictionary_Correction = dictionary_correction
  ),

  qc_workbook
)

write.csv(

  reproducibility_qc,

  file.path(

    qc_dir,

    "09C_Reproducibility_QC.csv"
  ),

  row.names = FALSE
)

write.csv(

  failed_checks,

  file.path(

    qc_dir,

    "09C_Failed_Checks.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 32. SAVE SESSION INFORMATION
# ============================================================

writeLines(

  capture.output(sessionInfo()),

  file.path(

    output_dir,

    "Session_Info.txt"
  )
)

saveRDS(

  export_tables,

  file.path(

    output_dir,

    "09C_Reproducibility_Objects.rds"
  )
)

# ============================================================
# 33. DOCUMENTATION OUTPUT CHECKSUMS
# ============================================================

generated_files <- list.files(

  output_dir,

  recursive = TRUE,

  full.names = TRUE
)

# Exclude the manifest itself and internal backups.

generated_files <- generated_files[

  basename(generated_files) !=

    "Documentation_SHA256_Manifest.csv" &

    !grepl(

      "Dictionary_Pre_09C_Backup",

      generated_files,

      fixed = TRUE
    )
]

generated_files <- generated_files[

  !file.info(generated_files)$isdir
]

generated_manifest <- data.frame(

  File = basename(generated_files),

  Relative_Path = relative_path(generated_files),

  Bytes = file.info(generated_files)$size,

  SHA256 = vapply(

    generated_files,

    network_sha256,

    character(1)
  )
)

write.csv(

  generated_manifest,

  file.path(

    output_dir,

    "Documentation_SHA256_Manifest.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 34. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat(" GBM-CNS5 REPRODUCIBILITY DOCUMENTATION\n")

cat("============================================\n")

cat("\nFROZEN RESOURCE\n")

cat("Registered patients:", nrow(resource), "\n")

cat("Primary variables:", ncol(resource), "\n")

cat("Principal GBM:", nrow(principal), "\n")

cat("Conservative GBM:", nrow(conservative), "\n")

cat("\nWORKFLOW DOCUMENTATION\n")

cat(

  "Core upstream scripts:",

  sum(workflow$Exists),

  "/ 11\n"
)

cat(

  "Software dependencies:",

  nrow(software_requirements),

  "\n"
)

cat(

  "Raw source files inventoried:",

  nrow(raw_inventory),

  "\n"
)

cat(

  "Publication candidate files hashed:",

  nrow(file_manifest),

  "\n"
)

cat("\nPORTABILITY REVIEW\n")

cat(

  "Potential portability findings:",

  nrow(portability_review),

  "\n"
)

print(portability_summary)

cat("\nISOLATED EXAMPLE EXECUTION\n")

cat(

  "Rscript exit status:",

  example_result$Exit_Status,

  "\n"
)

cat(

  "Exact cohort memberships verified:",

  sum(example_verification$Status == "PASS"),

  "/ 7\n"
)

cat(

  "Public cohort exports verified:",

  sum(public_export_verification$Status == "PASS"),

  "/ 2\n"
)

cat("\nFROZEN RESOURCE INTEGRITY\n")

cat(

  "Membership hashes passed:",

  sum(membership_verification$Status == "PASS"),

  "/ 10\n"
)

cat(

  "Classification checksum:",

  classification_verification$Status,

  "\n"
)

cat(

  "Frozen resource files modified:",

  sum(frozen_integrity$Status != "PASS"),

  "\n"
)

cat("\nQUALITY CONTROL\n")

cat(

  "Total checks:",

  nrow(reproducibility_qc),

  "\n"
)

cat(

  "Passed checks:",

  sum(reproducibility_qc$Status == "PASS"),

  "\n"
)

cat(

  "Failed checks:",

  nrow(failed_checks),

  "\n"
)

cat("\nOUTPUT DIRECTORY\n")

cat(output_dir, "\n")

cat("\nOUTPUT WORKBOOKS\n")

cat(reproducibility_workbook, "\n")

cat(qc_workbook, "\n")

if (nrow(failed_checks) == 0) {

  cat("\nSTEP 09C DOCUMENTATION QC: PASS\n")

} else {

  cat("\nSTEP 09C DOCUMENTATION QC: FAIL\n")

  print(failed_checks)
}

cat("\nREMAINING RELEASE REQUIREMENTS\n")

cat("- Final script portability review.\n")

cat("- Clean-environment upstream reconstruction.\n")

cat("- Source redistribution rights review.\n")

cat("- Final repository metadata and DOI.\n")

cat("\nNo patient reclassification performed.\n")

cat("No new scientific analyses performed.\n")

cat("Master evidence retained internally.\n")

cat("============================================\n")

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(output_dir)
  )
}

if (nrow(failed_checks) > 0) {

  stop(

    paste(

      "Step 09C generated documentation but detected",

      "failed checks. Inspect the exported QC workbook."
    )
  )
}
