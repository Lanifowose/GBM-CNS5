
# ============================================================
# GBM-CNS5 PROJECT
# SCRIPT: 09A_Primary_Dictionary_Verification.R
#
# PURPOSE:
# Verify the 50-variable primary resource dictionary.
# Extract upstream variable provenance.
# Confirm frozen cohort and classification integrity.
#
# No patient reclassification.
# No master-only variable documentation.
# No survival or biological analysis.
# No modification of original resource files.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

# ============================================================
# 1. PACKAGES
# ============================================================

library(openxlsx)
library(dplyr)
library(stringr)
library(readr)
library(digest)

options(stringsAsFactors = FALSE)

project_root <- getwd()

# ============================================================
# 2. INPUT FILES
# ============================================================

input_files <- c(

  Resource = file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Patient_Resource.csv"
  ),

  Dictionary = file.path(
    "10_Documentation",
    "Data_Dictionary",
    "GBM_CNS5_Primary_Data_Dictionary.csv"
  ),

  Resource_Workbook = file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Resource.xlsx"
  ),

  Classification_Workbook = file.path(
    "04_Classification",
    "04_GBM_CNS5_Classification.xlsx"
  ),

  Audit_Workbook = file.path(
    "05_Validation",
    "Final_Resource_Audit",
    "08A_Final_Data_Resource_Audit.xlsx"
  )
)

if (!all(file.exists(input_files))) {

  print(input_files[!file.exists(input_files)])

  stop("One or more required input files are missing.")
}

# ============================================================
# 3. OUTPUT DIRECTORY
# ============================================================

output_dir <- file.path(
  "10_Documentation",
  "Data_Dictionary",
  "Primary_Verification"
)

dir.create(

  output_dir,

  recursive = TRUE,

  showWarnings = FALSE
)

# ============================================================
# 4. LOCAL STAGING FOR NETWORK DRIVE
# ============================================================

local_dir <- tempfile("GBM_CNS5_Primary_Verification_")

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

file_sha256 <- function(path) {

  digest::digest(

    object = path,

    algo = "sha256",

    serialize = FALSE,

    file = TRUE
  )
}

hash_before <- vapply(

  local_files,

  file_sha256,

  character(1)
)

# ============================================================
# 5. LOAD PRIMARY RESOURCE AND DICTIONARY
# ============================================================

resource <- read_csv(

  local_files[["Resource"]],

  show_col_types = FALSE,

  guess_max = 1133,

  na = c("", "NA")
)

dictionary <- read_csv(

  local_files[["Dictionary"]],

  show_col_types = FALSE,

  guess_max = 100,

  na = c("", "NA")
)

rules <- read.xlsx(

  local_files[["Classification_Workbook"]],

  sheet = "Classification_Rules"
)

sources <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Data_Sources"
)

cohort_definitions <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Cohort_Definitions"
)

frozen_hashes <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Membership_SHA256"
)

audit_inventory <- read.xlsx(

  local_files[["Audit_Workbook"]],

  sheet = "Dictionary_Inventory"
)

stopifnot(

  nrow(resource) == 1133,

  ncol(resource) == 50,

  nrow(dictionary) == 50,

  !anyDuplicated(resource$Patient_ID),

  !anyDuplicated(dictionary$Variable),

  identical(

    as.character(dictionary$Variable),

    names(resource)
  )
)

cat("Primary resource and dictionary loaded.\n")

# ============================================================
# 6. DISCOVER UPSTREAM R SCRIPTS
# ============================================================

# Search for scripts from Steps 01 through 05.
# These stages contain data acquisition, integration,
# classification, validation and the final resource freeze.
#
# Scripts are inspected as text, not executed.

all_scripts <- list.files(

  path = project_root,

  pattern = "\\.[Rr]$",

  recursive = TRUE,

  full.names = TRUE
)

all_scripts <- normalizePath(

  all_scripts,

  winslash = "/",

  mustWork = FALSE
)

script_names <- basename(all_scripts)

upstream_scripts <- all_scripts[

  grepl(

    "^0[1-5]([A-Za-z]|_|-|\\.|$)",

    script_names,

    ignore.case = TRUE
  )
]

# Optional:
# If upstream scripts use different naming conventions,
# manually add their full file paths here.

additional_scripts <- character(0)

upstream_scripts <- sort(

  unique(

    c(

      upstream_scripts,

      additional_scripts
    )
  )
)

if (length(upstream_scripts) == 0) {

  stop(

    paste(

      "No upstream R scripts were discovered.",

      "Check script naming or populate additional_scripts."
    )
  )
}

relative_path <- function(path) {

  root <- normalizePath(

    project_root,

    winslash = "/",

    mustWork = TRUE
  )

  path <- normalizePath(

    path,

    winslash = "/",

    mustWork = FALSE
  )

  prefix <- paste0(root, "/")

  ifelse(

    startsWith(path, prefix),

    substring(path, nchar(prefix) + 1),

    path
  )
}

cat(

  "Upstream R scripts discovered:",

  length(upstream_scripts),

  "\n"
)

print(

  relative_path(upstream_scripts)
)

# ============================================================
# 7. READ SCRIPTS WITHOUT EXECUTING THEM
# ============================================================

script_text <- lapply(

  upstream_scripts,

  function(path) {

    tryCatch(

      readLines(

        path,

        warn = FALSE,

        encoding = "UTF-8"
      ),

      error = function(e) NULL
    )
  }
)

names(script_text) <- upstream_scripts

script_inventory <- data.frame(

  Script = basename(upstream_scripts),

  Relative_Path = relative_path(upstream_scripts),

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
  )
)

script_inventory$SHA256 <- vapply(

  upstream_scripts,

  function(path) {

    staged <- tempfile(fileext = ".R")

    if (!file.copy(path, staged)) {

      return(NA_character_)
    }

    result <- file_sha256(staged)

    unlink(staged)

    result
  },

  character(1)
)

# ============================================================
# 8. PROVENANCE SEARCH FUNCTIONS
# ============================================================

# Search exact variable names using token boundaries.
#
# Example:
# Searching Patient_ID will not automatically match
# Original_Patient_ID or Patient_ID_Count.

variable_pattern <- function(variable) {

  escaped <- str_replace_all(

    variable,

    "([.\\\\+*?\\[\\](){}^$|])",

    "\\\\\\1"
  )

  paste0(

    "(?<![A-Za-z0-9_])",

    escaped,

    "(?![A-Za-z0-9_])"
  )
}

reference_type <- function(line, variable) {

  pattern <- variable_pattern(variable)

  if (grepl("^\\s*#", line)) {

    return("Comment or documentation")
  }

  assignment_pattern <- paste0(

    pattern,

    "\\s*`?\\s*(<-|<<-|=(?!=)|:=)"
  )

  if (

    grepl(

      assignment_pattern,

      line,

      perl = TRUE
    )

  ) {

    return("Candidate assignment or derivation")
  }

  if (

    grepl(

      "rename\\s*\\(|mutate\\s*\\(|transmute\\s*\\(",

      line,

      perl = TRUE
    )

  ) {

    return("Candidate transformation")
  }

  if (

    grepl(

      "select\\s*\\(|write\\.csv|write_csv|writeData|saveRDS",

      line,

      perl = TRUE
    )

  ) {

    return("Selection or export reference")
  }

  if (

    grepl(

      "stopifnot|identical|setequal|all\\s*\\(|sum\\s*\\(",

      line,

      perl = TRUE
    )

  ) {

    return("Candidate validation reference")
  }

  "Other variable reference"
}

# ============================================================
# 9. EXTRACT VARIABLE-LEVEL PROVENANCE
# ============================================================

provenance_list <- list()

record_number <- 0L

for (variable in names(resource)) {

  pattern <- variable_pattern(variable)

  for (path in names(script_text)) {

    lines <- script_text[[path]]

    if (is.null(lines)) next

    matches <- grep(

      pattern,

      lines,

      perl = TRUE
    )

    if (length(matches) == 0) next

    for (line_number in matches) {

      context_start <- max(

        1,

        line_number - 4
      )

      context_end <- min(

        length(lines),

        line_number + 12
      )

      context_lines <- seq.int(

        context_start,

        context_end
      )

      context <- paste(

        sprintf(

          "%d: %s",

          context_lines,

          lines[context_lines]
        ),

        collapse = "\n"
      )

      record_number <- record_number + 1L

      provenance_list[[record_number]] <- data.frame(

        Variable = variable,

        Script = basename(path),

        Script_Path = relative_path(path),

        Line_Number = line_number,

        Reference_Type = reference_type(

          lines[line_number],

          variable
        ),

        Matched_Line = trimws(

          lines[line_number]
        ),

        Code_Context = context,

        stringsAsFactors = FALSE
      )
    }
  }
}

provenance <- bind_rows(provenance_list)

if (nrow(provenance) == 0) {

  provenance <- data.frame(

    Variable = character(),

    Script = character(),

    Script_Path = character(),

    Line_Number = integer(),

    Reference_Type = character(),

    Matched_Line = character(),

    Code_Context = character()
  )
}

cat(

  "Variable provenance references found:",

  nrow(provenance),

  "\n"
)

# ============================================================
# 10. PRIORITIZE CANDIDATE DERIVATION EXPRESSIONS
# ============================================================

derivation_candidates <- provenance %>%

  filter(

    Reference_Type %in% c(

      "Candidate assignment or derivation",

      "Candidate transformation"
    )
  ) %>%

  arrange(

    Variable,

    Script_Path,

    Line_Number
  )

# A candidate assignment is not automatically the
# original definition of a variable.
#
# References may also represent reassignment,
# renaming, harmonization or final export.

# ============================================================
# 11. SUMMARIZE PROVENANCE BY VARIABLE
# ============================================================

provenance_summary <- provenance %>%

  group_by(Variable) %>%

  summarise(

    Total_Code_References = n(),

    Scripts_With_References = n_distinct(

      Script_Path
    ),

    Candidate_Assignments = sum(

      Reference_Type %in% c(

        "Candidate assignment or derivation",

        "Candidate transformation"
      )
    ),

    Referenced_Scripts = paste(

      sort(unique(Script_Path)),

      collapse = " | "
    ),

    .groups = "drop"
  )

candidate_summary <- derivation_candidates %>%

  group_by(Variable) %>%

  summarise(

    Candidate_Code_Locations = paste(

      head(

        paste0(

          Script_Path,

          ":",

          Line_Number
        ),

        10
      ),

      collapse = " | "
    ),

    .groups = "drop"
  )

# ============================================================
# 12. VERIFY OBSERVED VARIABLE PROFILES
# ============================================================

observed_profile <- bind_rows(

  lapply(

    names(resource),

    function(variable) {

      x <- resource[[variable]]

      z <- as.character(x)

      missing <- is.na(z) |

        trimws(z) == ""

      distinct <- sort(

        unique(z[!missing])
      )

      data.frame(

        Variable = variable,

        Actual_Data_Type = paste(

          class(x),

          collapse = "; "
        ),

        Actual_Total_Records = length(z),

        Actual_Missing_Records = sum(missing),

        Actual_Nonmissing_Records = sum(!missing),

        Actual_Distinct_Values = length(distinct),

        Actual_Observed_Values = if (

          length(distinct) <= 30

        ) {

          paste(distinct, collapse = " | ")

        } else {

          paste0(

            length(distinct),

            " distinct values"
          )
        }
      )
    }
  )
)

# ============================================================
# 13. ASSEMBLE PRIMARY DICTIONARY VERIFICATION
# ============================================================

verified_dictionary <- dictionary %>%

  left_join(

    observed_profile,

    by = "Variable"
  ) %>%

  left_join(

    provenance_summary,

    by = "Variable"
  ) %>%

  left_join(

    candidate_summary,

    by = "Variable"
  ) %>%

  mutate(

    Total_Code_References = coalesce(

      Total_Code_References,

      0L
    ),

    Scripts_With_References = coalesce(

      Scripts_With_References,

      0L
    ),

    Candidate_Assignments = coalesce(

      Candidate_Assignments,

      0L
    ),

    Profile_Match =

      Stored_Data_Type == Actual_Data_Type &

      Total_Records == Actual_Total_Records &

      Missing_Records == Actual_Missing_Records &

      Nonmissing_Records == Actual_Nonmissing_Records &

      Distinct_Nonmissing_Values == Actual_Distinct_Values,

    Definition_Present =

      !is.na(Definition) &

      trimws(Definition) != "",

    Source_Description_Present =

      !is.na(Evidence_Source) &

      trimws(Evidence_Source) != "",

    Provenance_Status = case_when(

      Candidate_Assignments > 0 ~

        "Candidate derivation located",

      Total_Code_References > 0 ~

        "Referenced in upstream scripts",

      TRUE ~

        "No direct script reference located"
    ),

    Semantic_Verification_Status =

      "Pending scientific review"
  )

# ============================================================
# 14. EXACT CLASSIFICATION COUNTS
# ============================================================

expected_classification <- data.frame(

  Final_Classification = c(

    "CNS5_GBM_Supported",

    "CNS5_GBM_Provisional",

    "Non_GBM",

    "Unresolved",

    "Not_Assessed"
  ),

  Expected = c(

    387,

    127,

    462,

    146,

    11
  )
)

observed_classification <- resource %>%

  count(

    Final_Classification,

    name = "Observed"
  )

classification_verification <- full_join(

  expected_classification,

  observed_classification,

  by = "Final_Classification"
) %>%

  mutate(

    Status = ifelse(

      !is.na(Expected) &

        !is.na(Observed) &

        Expected == Observed,

      "PASS",

      "FAIL"
    )
  )

# ============================================================
# 15. CLASSIFICATION COUNTS BY ORIGINAL TCGA PROJECT
# ============================================================

expected_project <- data.frame(

  GDC_Project = rep(

    c("TCGA-GBM", "TCGA-LGG"),

    each = 5
  ),

  Final_Classification = rep(

    expected_classification$Final_Classification,

    times = 2
  ),

  Expected = c(

    339, 107, 41, 119, 11,

    48, 20, 421, 27, 0
  )
)

observed_project <- resource %>%

  count(

    GDC_Project,

    Final_Classification,

    name = "Observed"
  )

project_verification <- full_join(

  expected_project,

  observed_project,

  by = c(

    "GDC_Project",

    "Final_Classification"
  )
) %>%

  mutate(

    Observed = coalesce(Observed, 0L),

    Status = ifelse(

      !is.na(Expected) &

        Expected == Observed,

      "PASS",

      "FAIL"
    )
  )

# ============================================================
# 16. FROZEN COHORT MEMBERSHIP
# ============================================================

cohort_fields <- data.frame(

  Cohort = c(

    "GBM_CNS5_Principal",

    "GBM_CNS5_Conservative",

    "GBM_CNS5_Provisional",

    "Legacy_TCGA_GBM",

    "IDH_WT_Legacy_GBM",

    "GBM_CNS5_Expanded"
  ),

  Variable = c(

    "Frozen_Principal_GBM",

    "Frozen_Conservative_GBM",

    "Frozen_Provisional_GBM",

    "Frozen_Legacy_TCGA_GBM",

    "Frozen_IDH_WT_Legacy_GBM",

    "Frozen_Expanded_GBM"
  ),

  Expected = c(

    387,

    357,

    127,

    606,

    444,

    514
  )
)

stopifnot(

  all(cohort_fields$Variable %in% names(resource))
)

# Require explicit logical membership values.

for (variable in cohort_fields$Variable) {

  stopifnot(

    is.logical(resource[[variable]]),

    !anyNA(resource[[variable]])
  )
}

cohort_fields$Observed <- vapply(

  cohort_fields$Variable,

  function(variable) {

    sum(resource[[variable]])
  },

  integer(1)
)

cohort_fields$Status <- ifelse(

  cohort_fields$Observed == cohort_fields$Expected,

  "PASS",

  "FAIL"
)

# ============================================================
# 17. COHORT MEMBERSHIP HASH VERIFICATION
# ============================================================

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

cohort_ids <- setNames(

  lapply(

    cohort_fields$Variable,

    function(variable) {

      resource$Patient_ID[

        resource[[variable]]
      ]
    }
  ),

  cohort_fields$Cohort
)

# Add the four additional frozen membership groups.

cohort_ids[["Non_GBM"]] <- resource$Patient_ID[

  resource$Final_Classification == "Non_GBM"
]

cohort_ids[["Unresolved"]] <- resource$Patient_ID[

  resource$Final_Classification == "Unresolved"
]

cohort_ids[["Not_Assessed"]] <- resource$Patient_ID[

  resource$Final_Classification == "Not_Assessed"
]

cohort_ids[["Recovered_LGG"]] <- resource$Patient_ID[

  resource$Frozen_Principal_GBM &

    resource$GDC_Project == "TCGA-LGG"
]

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

stopifnot(

  all(

    c("Cohort", "Patients", "SHA256") %in%

      names(frozen_hashes)
  )
)

hash_verification <- frozen_hashes %>%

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
# 18. COMPLETE CLASSIFICATION CHECKSUM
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

classification_hash_verification <- data.frame(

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
# 19. COHORT RELATIONSHIP VERIFICATION
# ============================================================

principal <- resource$Frozen_Principal_GBM

conservative <- resource$Frozen_Conservative_GBM

provisional <- resource$Frozen_Provisional_GBM

expanded <- resource$Frozen_Expanded_GBM

legacy <- resource$Frozen_Legacy_TCGA_GBM

idh_legacy <- resource$Frozen_IDH_WT_Legacy_GBM

cohort_relationships <- data.frame(

  Check = c(

    "Principal membership matches supported classification",

    "Provisional membership matches provisional classification",

    "Conservative cohort is subset of principal cohort",

    "Principal and provisional cohorts do not overlap",

    "Expanded cohort equals principal plus provisional",

    "Legacy IDH-wildtype cohort is subset of legacy cohort",

    "Recovered LGG patients",

    "Principal patients withheld from conservative cohort"
  ),

  Observed = c(

    sum(

      principal !=

        (resource$Final_Classification ==

           "CNS5_GBM_Supported")
    ),

    sum(

      provisional !=

        (resource$Final_Classification ==

           "CNS5_GBM_Provisional")
    ),

    sum(conservative & !principal),

    sum(principal & provisional),

    sum(expanded != (principal | provisional)),

    sum(idh_legacy & !legacy),

    sum(

      principal &

        resource$GDC_Project == "TCGA-LGG"
    ),

    sum(principal & !conservative)
  ),

  Expected = c(

    0, 0, 0, 0, 0, 0, 48, 30
  )
)

cohort_relationships$Status <- ifelse(

  cohort_relationships$Observed ==

    cohort_relationships$Expected,

  "PASS",

  "FAIL"
)

# ============================================================
# 20. SEMANTIC REVIEW TABLE
# ============================================================

# The following fields remain editable in the review
# workbook. Code matching is not proof that the
# scientific definition is correct.

review_table <- verified_dictionary %>%

  select(

    Column_Position,

    Variable,

    Definition,

    Evidence_Source,

    Derivation,

    Diagnostic_Role,

    Missing_Value_Interpretation,

    Permissible_Values_Description,

    Actual_Observed_Values,

    Profile_Match,

    Total_Code_References,

    Candidate_Assignments,

    Candidate_Code_Locations,

    Provenance_Status,

    Semantic_Verification_Status
  ) %>%

  mutate(

    Reviewer_Notes = "",

    Required_Definition_Correction = "",

    Required_Source_Correction = "",

    Required_Derivation_Correction = "",

    Semantic_Review_Completed = FALSE
  )

# ============================================================
# 21. PRIORITIZE SCIENTIFICALLY IMPORTANT VARIABLES
# ============================================================

high_priority_variables <- c(

  "Age_at_Diagnosis",

  "Curated_IDH_Status",

  "Reported_IDH_Status",

  "Resolved_IDH_Status",

  "Classification_H3_Status",

  "Reviewed_H3_Alteration",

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

  "Audit_WHO_CNS5_Pass",

  "Update11_Review_Required",

  "Update11_Review_Reason"
)

review_table <- review_table %>%

  mutate(

    Review_Priority = ifelse(

      Variable %in% high_priority_variables |

        grepl("^Frozen_", Variable),

      "High",

      "Standard"
    )
  )

priority_review <- review_table %>%

  filter(Review_Priority == "High")

# ============================================================
# 22. CONFIRM ORIGINAL INPUT FILES ARE UNCHANGED
# ============================================================

verification_dir <- tempfile(

  "GBM_CNS5_Integrity_Verification_"
)

dir.create(verification_dir)

verification_files <- file.path(

  verification_dir,

  basename(input_files)
)

names(verification_files) <- names(input_files)

stopifnot(

  all(

    file.copy(

      input_files,

      verification_files,

      overwrite = TRUE
    )
  )
)

hash_after <- vapply(

  verification_files,

  file_sha256,

  character(1)
)

file_integrity <- data.frame(

  Resource = names(input_files),

  Original_Path = unname(input_files),

  SHA256_Before = unname(hash_before),

  SHA256_After = unname(hash_after),

  Status = ifelse(

    unname(hash_before) == unname(hash_after),

    "PASS",

    "FAIL"
  )
)

# ============================================================
# 23. QUALITY CONTROL
# ============================================================

qc <- data.frame(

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

  qc <<- bind_rows(

    qc,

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

  "Primary resource patients",

  nrow(resource),

  1133
)

add_check(

  "Primary resource variables",

  ncol(resource),

  50
)

add_check(

  "Dictionary variables",

  nrow(dictionary),

  50
)

add_check(

  "Dictionary variable order matches resource",

  identical(

    dictionary$Variable,

    names(resource)
  ),

  TRUE
)

add_check(

  "Duplicate patient identifiers",

  anyDuplicated(resource$Patient_ID),

  0
)

add_check(

  "Missing patient identifiers",

  sum(

    is.na(resource$Patient_ID) |

      resource$Patient_ID == ""
  ),

  0
)

add_check(

  "Duplicate dictionary variables",

  anyDuplicated(dictionary$Variable),

  0
)

add_check(

  "Variables without draft definitions",

  sum(!verified_dictionary$Definition_Present),

  0
)

add_check(

  "Variables without draft source descriptions",

  sum(!verified_dictionary$Source_Description_Present),

  0
)

add_check(

  "Variable profile mismatches",

  sum(

    is.na(verified_dictionary$Profile_Match) |

      !verified_dictionary$Profile_Match
  ),

  0
)

add_check(

  "Upstream R scripts discovered",

  length(upstream_scripts) > 0,

  TRUE
)

add_check(

  "Unreadable upstream scripts",

  sum(!script_inventory$Read_Success),

  0
)

add_check(

  "Upstream script syntax failures",

  sum(!script_inventory$Syntax_Valid),

  0
)

add_check(

  "Classification count discrepancies",

  sum(classification_verification$Status != "PASS"),

  0
)

add_check(

  "Project-specific classification discrepancies",

  sum(project_verification$Status != "PASS"),

  0
)

add_check(

  "Frozen cohort count discrepancies",

  sum(cohort_fields$Status != "PASS"),

  0
)

add_check(

  "Frozen membership hashes checked",

  nrow(hash_verification),

  10
)

add_check(

  "Frozen membership hash discrepancies",

  sum(hash_verification$Status != "PASS"),

  0
)

add_check(

  "Complete classification checksum",

  classification_hash_verification$Status,

  "PASS"
)

add_check(

  "Cohort relationship discrepancies",

  sum(cohort_relationships$Status != "PASS"),

  0
)

add_check(

  "Operational diagnostic rules",

  nrow(rules),

  14
)

add_check(

  "Primary variables included in review",

  nrow(review_table),

  50
)

add_check(

  "Original input files changed",

  sum(file_integrity$Status != "PASS"),

  0
)

failed_checks <- qc %>%

  filter(Status != "PASS")

# ============================================================
# 24. PROVENANCE DOCUMENTATION SUMMARY
# ============================================================

verification_summary <- data.frame(

  Metric = c(

    "Primary resource variables",

    "Variables with draft definitions",

    "Variables with matching structural profiles",

    "Variables with upstream script references",

    "Variables with candidate derivations",

    "Variables with references but no candidate assignment",

    "Variables without direct script references",

    "Variables requiring semantic review",

    "High-priority variables for scientific review",

    "Upstream scripts discovered",

    "Total extracted code references",

    "Quality-control checks",

    "Quality-control checks passed",

    "Quality-control checks failed"
  ),

  Count = c(

    nrow(verified_dictionary),

    sum(verified_dictionary$Definition_Present),

    sum(verified_dictionary$Profile_Match, na.rm = TRUE),

    sum(verified_dictionary$Total_Code_References > 0),

    sum(verified_dictionary$Candidate_Assignments > 0),

    sum(

      verified_dictionary$Total_Code_References > 0 &

        verified_dictionary$Candidate_Assignments == 0
    ),

    sum(verified_dictionary$Total_Code_References == 0),

    sum(!review_table$Semantic_Review_Completed),

    nrow(priority_review),

    nrow(script_inventory),

    nrow(provenance),

    nrow(qc),

    sum(qc$Status == "PASS"),

    nrow(failed_checks)
  )
)

# ============================================================
# 25. VERIFICATION INTERPRETATION NOTES
# ============================================================

interpretation_notes <- data.frame(

  Topic = c(

    "Structural verification",

    "Candidate derivation",

    "Script reference",

    "No direct reference",

    "Scientific verification",

    "Source provenance",

    "Script syntax",

    "Frozen cohort checks",

    "Master evidence resource",

    "Publication scope"
  ),

  Interpretation = c(

    "Dictionary variables and observed profiles are compared directly with the frozen primary resource.",

    "A matching assignment expression has been located. It requires contextual review before acceptance as the original derivation.",

    "The variable occurs in at least one upstream R script.",

    "No exact textual reference was found; the variable may originate from source files, dynamic code or inherited annotations.",

    "Scientific definitions are not automatically certified by code matching.",

    "Source descriptions must be interpreted alongside the documented upstream data sources and relevant derivation expressions.",

    "Successful parsing does not establish successful execution or end-to-end reproducibility.",

    "Counts, relationships and SHA256 hashes verify frozen membership consistency.",

    "The 295-variable master resource remains an internal evidence and traceability resource.",

    "Only the 50-variable primary dictionary is being prepared for public release."
  )
)

# ============================================================
# 26. ASSEMBLE OUTPUT TABLES
# ============================================================

verification_tables <- list(

  Summary = verification_summary,

  Primary_Dictionary_Verified = verified_dictionary,

  Semantic_Review = review_table,

  High_Priority_Review = priority_review,

  Provenance_References = provenance,

  Candidate_Derivations = derivation_candidates,

  Script_Inventory = script_inventory,

  Classification_Counts = classification_verification,

  Project_Classification = project_verification,

  Cohort_Counts = cohort_fields,

  Membership_Hashes = hash_verification,

  Classification_Checksum = classification_hash_verification,

  Cohort_Relationships = cohort_relationships,

  Original_File_Integrity = file_integrity,

  Classification_Rules = rules,

  Data_Sources = sources,

  Cohort_Definitions = cohort_definitions,

  Previous_Variable_Inventory = audit_inventory,

  Interpretation_Notes = interpretation_notes,

  Verification_QC = qc,

  Failed_Checks = failed_checks
)

# ============================================================
# 27. WORKBOOK FORMATTING
# ============================================================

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

review_style <- createStyle(

  fgFill = "#FFF2CC",

  fontColour = "#805600"
)

write_formatted_workbook <- function(

  tables,

  filename

) {

  wb <- createWorkbook()

  for (sheet in names(tables)) {

    tab <- as.data.frame(tables[[sheet]])

    stopifnot(nchar(sheet) <= 31)

    addWorksheet(

      wb,

      sheet,

      gridLines = FALSE
    )

    writeData(

      wb,

      sheet,

      tab,

      headerStyle = header_style,

      withFilter = nrow(tab) > 0
    )

    setRowHeights(

      wb,

      sheet,

      rows = 1,

      heights = 36
    )

    if (nrow(tab) > 0) {

      addStyle(

        wb,

        sheet,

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

      sheet,

      cols = seq_len(ncol(tab)),

      widths = widths
    )

    if (

      nrow(tab) > 0 &

      sheet %in% c(

        "Primary_Dictionary_Verified",

        "Semantic_Review",

        "High_Priority_Review",

        "Provenance_References",

        "Candidate_Derivations"
      )
    ) {

      setRowHeights(

        wb,

        sheet,

        rows = seq.int(2, nrow(tab) + 1),

        heights = ifelse(

          sheet %in% c(

            "Provenance_References",

            "Candidate_Derivations"
          ),

          150,

          90
        )
      )
    }

    if ("Status" %in% names(tab)) {

      column <- match("Status", names(tab))

      pass_rows <- which(tab$Status == "PASS")

      fail_rows <- which(tab$Status == "FAIL")

      if (length(pass_rows) > 0) {

        addStyle(

          wb,

          sheet,

          pass_style,

          rows = pass_rows + 1,

          cols = column,

          stack = TRUE
        )
      }

      if (length(fail_rows) > 0) {

        addStyle(

          wb,

          sheet,

          fail_style,

          rows = fail_rows + 1,

          cols = column,

          stack = TRUE
        )
      }
    }

    if (

      "Semantic_Verification_Status" %in%

      names(tab) && nrow(tab) > 0
    ) {

      addStyle(

        wb,

        sheet,

        review_style,

        rows = seq.int(2, nrow(tab) + 1),

        cols = match(

          "Semantic_Verification_Status",

          names(tab)
        ),

        stack = TRUE
      )
    }

    freezePane(

      wb,

      sheet,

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

# ============================================================
# 28. EXPORT VERIFICATION WORKBOOK
# ============================================================

verification_workbook <- file.path(

  output_dir,

  "09A_Primary_Dictionary_Verification.xlsx"
)

write_formatted_workbook(

  verification_tables,

  verification_workbook
)

# ============================================================
# 29. EXPORT FOCUSED SCIENTIFIC REVIEW WORKBOOK
# ============================================================

review_workbook <- file.path(

  output_dir,

  "09A_Primary_Dictionary_Scientific_Review.xlsx"
)

write_formatted_workbook(

  list(

    Summary = verification_summary,

    Semantic_Review = review_table,

    High_Priority_Review = priority_review,

    Candidate_Derivations = derivation_candidates,

    Interpretation_Notes = interpretation_notes
  ),

  review_workbook
)

# ============================================================
# 30. EXPORT CSV DOCUMENTATION
# ============================================================

for (sheet in names(verification_tables)) {

  write.csv(

    verification_tables[[sheet]],

    file.path(

      output_dir,

      paste0(sheet, ".csv")
    ),

    row.names = FALSE,

    na = "",

    fileEncoding = "UTF-8"
  )
}

saveRDS(

  verification_tables,

  file.path(

    output_dir,

    "09A_Primary_Verification_Objects.rds"
  )
)

writeLines(

  capture.output(sessionInfo()),

  file.path(

    output_dir,

    "Session_Info.txt"
  )
)

# ============================================================
# 31. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat(" GBM-CNS5 PRIMARY DICTIONARY VERIFICATION\n")

cat("============================================\n")

cat("\nPRIMARY RESOURCE\n")

cat("Patients:", nrow(resource), "\n")

cat("Variables:", ncol(resource), "\n")

cat(

  "Draft definitions:",

  sum(verified_dictionary$Definition_Present),

  "/ 50\n"
)

cat("\nPROVENANCE DOCUMENTATION\n")

cat(

  "Upstream scripts inspected:",

  nrow(script_inventory),

  "\n"
)

cat(

  "Variables with script references:",

  sum(verified_dictionary$Total_Code_References > 0),

  "/ 50\n"
)

cat(

  "Variables with candidate derivations:",

  sum(verified_dictionary$Candidate_Assignments > 0),

  "/ 50\n"
)

cat(

  "Variables without direct references:",

  sum(verified_dictionary$Total_Code_References == 0),

  "\n"
)

cat(

  "Total provenance references:",

  nrow(provenance),

  "\n"
)

cat("\nFROZEN RESOURCE INTEGRITY\n")

cat(

  "Membership hashes passed:",

  sum(hash_verification$Status == "PASS"),

  "/ 10\n"
)

cat(

  "Complete classification checksum:",

  classification_hash_verification$Status,

  "\n"
)

cat(

  "Original resource files unchanged:",

  sum(file_integrity$Status == "PASS"),

  "/",

  nrow(file_integrity),

  "\n"
)

cat("\nQUALITY CONTROL\n")

cat("Total checks:", nrow(qc), "\n")

cat(

  "Passed checks:",

  sum(qc$Status == "PASS"),

  "\n"
)

cat(

  "Failed checks:",

  nrow(failed_checks),

  "\n"
)

cat("\nSEMANTIC DOCUMENTATION\n")

cat(

  "Scientific definition reviews pending:",

  sum(!review_table$Semantic_Review_Completed),

  "\n"
)

cat("\nOUTPUT DIRECTORY\n")

cat(output_dir, "\n")

if (nrow(failed_checks) == 0) {

  cat("\nSTRUCTURAL VERIFICATION: PASS\n")

} else {

  cat("\nSTRUCTURAL VERIFICATION: FAIL\n")

  print(failed_checks)
}

cat(

  "Scientific definition verification:",

  "awaiting review.\n"
)

cat("\nNo patient reclassification performed.\n")

cat("No master-only dictionary expansion performed.\n")

cat("============================================\n")

# Open output folder on Windows.

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(output_dir)
  )
}

if (nrow(failed_checks) > 0) {

  stop(

    "Verification completed with failed checks. Review the exported workbook."
  )
}
