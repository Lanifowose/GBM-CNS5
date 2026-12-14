
# ============================================================
# GBM-CNS5 PROJECT
# SCRIPT: 09B_README_and_Usage.R
#
# PURPOSE:
# 1. Refine the primary data dictionary.
# 2. Preserve documentation history.
# 3. Generate README and resource usage instructions.
# 4. Generate example cohort-selection code.
# 5. Generate citation guidance and resource inventory.
# 6. Verify frozen resource integrity.
#
# PUBLICATION SCOPE:
# 1,133 registered patients
# 1,122 assessed patients
# 50 public resource variables
# 387 principal GBM patients
# 357 conservative GBM patients
#
# No patient reclassification.
# No modification of frozen resources.
# No survival or biological analysis.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(openxlsx)
library(dplyr)
library(readr)
library(digest)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT FILES
# ============================================================

dictionary_dir <- file.path(
  "10_Documentation",
  "Data_Dictionary"
)

verification_dir <- file.path(
  dictionary_dir,
  "Primary_Verification"
)

input_files <- c(

  Resource = file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Patient_Resource.csv"
  ),

  Dictionary = file.path(
    dictionary_dir,
    "GBM_CNS5_Primary_Data_Dictionary.csv"
  ),

  Dictionary_Verification = file.path(
    verification_dir,
    "09A_Primary_Dictionary_Verification.xlsx"
  ),

  Resource_Workbook = file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Resource.xlsx"
  ),

  Audit_Workbook = file.path(
    "05_Validation",
    "Final_Resource_Audit",
    "08A_Final_Data_Resource_Audit.xlsx"
  ),

  Classification_Workbook = file.path(
    "04_Classification",
    "04_GBM_CNS5_Classification.xlsx"
  )
)

if (!all(file.exists(input_files))) {

  print(input_files[!file.exists(input_files)])

  stop("Required documentation inputs are missing.")
}

# ============================================================
# 2. OUTPUT DIRECTORIES
# ============================================================

output_dir <- "10_Documentation"

qc_dir <- file.path(
  output_dir,
  "Documentation_QC"
)

for (p in c(output_dir, qc_dir)) {

  dir.create(
    p,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# ============================================================
# 3. LOCAL STAGING
# ============================================================

# Avoid network-drive readability problems.

local_dir <- tempfile("GBM_CNS5_README_")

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
# 4. LOAD VERIFIED RESOURCES
# ============================================================

resource <- read_csv(

  local_files[["Resource"]],

  show_col_types = FALSE,

  guess_max = 1133,

  na = c("", "NA")
)

original_dictionary <- read_csv(

  local_files[["Dictionary"]],

  show_col_types = FALSE,

  na = c("", "NA")
)

verification_qc <- read.xlsx(

  local_files[["Dictionary_Verification"]],

  sheet = "Verification_QC"
)

candidate_derivations <- read.xlsx(

  local_files[["Dictionary_Verification"]],

  sheet = "Candidate_Derivations"
)

cohort_definitions <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Cohort_Definitions"
)

membership_hashes <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Membership_SHA256"
)

source_manifest <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Data_Sources"
)

limitations <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Limitations"
)

rules <- read.xlsx(

  local_files[["Classification_Workbook"]],

  sheet = "Classification_Rules"
)

# ============================================================
# 5. INITIAL QUALITY CONTROL
# ============================================================

stopifnot(

  nrow(resource) == 1133,

  ncol(resource) == 50,

  nrow(original_dictionary) == 50,

  !anyDuplicated(resource$Patient_ID),

  !anyDuplicated(original_dictionary$Variable),

  identical(

    original_dictionary$Variable,

    names(resource)
  ),

  nrow(verification_qc) == 23,

  all(verification_qc$Status == "PASS"),

  nrow(rules) == 14
)

cat("Previously verified documentation loaded.\n")

# ============================================================
# 6. EXTRACT FROZEN POPULATION COUNTS
# ============================================================

principal <- resource %>%
  filter(Frozen_Principal_GBM == TRUE)

conservative <- resource %>%
  filter(Frozen_Conservative_GBM == TRUE)

provisional <- resource %>%
  filter(Frozen_Provisional_GBM == TRUE)

expanded <- resource %>%
  filter(Frozen_Expanded_GBM == TRUE)

legacy <- resource %>%
  filter(Frozen_Legacy_TCGA_GBM == TRUE)

idh_legacy <- resource %>%
  filter(Frozen_IDH_WT_Legacy_GBM == TRUE)

recovered <- principal %>%
  filter(GDC_Project == "TCGA-LGG")

withheld <- principal %>%
  filter(Frozen_Conservative_GBM == FALSE)

n_total <- nrow(resource)

n_assessed <- sum(

  resource$Final_Classification !=
    "Not_Assessed"
)

n_unassessed <- n_total - n_assessed

n_non_gbm <- sum(

  resource$Final_Classification ==
    "Non_GBM"
)

n_unresolved <- sum(

  resource$Final_Classification ==
    "Unresolved"
)

n_gbm_project <- sum(

  resource$GDC_Project == "TCGA-GBM"
)

n_lgg_project <- sum(

  resource$GDC_Project == "TCGA-LGG"
)

coverage <- 100 * n_assessed / n_total

stopifnot(

  n_total == 1133,

  n_assessed == 1122,

  n_unassessed == 11,

  nrow(principal) == 387,

  nrow(conservative) == 357,

  nrow(provisional) == 127,

  nrow(expanded) == 514,

  nrow(recovered) == 48,

  nrow(withheld) == 30,

  nrow(legacy) == 606,

  nrow(idh_legacy) == 444,

  n_non_gbm == 462,

  n_unresolved == 146
)

# ============================================================
# 7. CREATE REFINED PRIMARY DICTIONARY
# ============================================================

final_dictionary <- as.data.frame(
  original_dictionary
)

# Preserve every original dictionary field in a separate
# input file. Do not overwrite the original dictionary.

final_dictionary$Documentation_Revision <-
  "Original draft retained"

final_dictionary$Scientific_Review_Status <-
  "Project-based definition; full source review not certified"

change_log <- data.frame(

  Variable = character(),

  Field = character(),

  Original_Value = character(),

  Revised_Value = character(),

  Reason = character(),

  Evidence = character(),

  stringsAsFactors = FALSE
)

# ============================================================
# 8. DOCUMENTATION REVISION FUNCTION
# ============================================================

revise <- function(

  variable,

  field,

  value,

  reason,

  evidence

) {

  idx <- match(
    variable,
    final_dictionary$Variable
  )

  stopifnot(

    !is.na(idx),

    field %in% names(final_dictionary)
  )

  old_value <- as.character(

    final_dictionary[idx, field]
  )

  final_dictionary[idx, field] <<- value

  final_dictionary$Documentation_Revision[idx] <<-
    "Refined following provenance review"

  final_dictionary$Scientific_Review_Status[idx] <<-
    "Targeted documentation refinement"

  change_log <<- bind_rows(

    change_log,

    data.frame(

      Variable = variable,

      Field = field,

      Original_Value = old_value,

      Revised_Value = value,

      Reason = reason,

      Evidence = evidence,

      stringsAsFactors = FALSE
    )
  )
}

# ============================================================
# 9. AGE AT DIAGNOSIS
# ============================================================

revise(

  "Age_at_Diagnosis",

  "Definition",

  paste(
    "Age at diagnosis in years, preferentially",
    "obtained from Ceccarelli and supplemented",
    "by cBioPortal when unavailable.",
    "Discordant source ages are recorded as missing."
  ),

  "Specify source priority and discordance handling.",

  "03B_Master_Molecular_Evidence.R:611-627"
)

revise(

  "Age_at_Diagnosis",

  "Evidence_Source",

  "Ceccarelli et al. (2016); cBioPortal PanCancer Atlas.",

  "Identify actual clinical annotation sources.",

  "03B_Master_Molecular_Evidence.R:615-620"
)

revise(

  "Age_at_Diagnosis",

  "Derivation",

  paste(
    "If both source ages exist and disagree,",
    "assign NA. Otherwise, coalesce Ceccarelli_Age",
    "and cBioPortal_Age in that order."
  ),

  "Document the implemented harmonization rule.",

  "03B_Master_Molecular_Evidence.R:611-621"
)

revise(

  "Age_at_Diagnosis",

  "Missing_Value_Interpretation",

  paste(
    "Missing age indicates unavailable source age",
    "or discordance between source ages.",
    "Adult clinical context is not established",
    "by a missing age."
  ),

  "Distinguish unavailable and discordant age.",

  "03B_Master_Molecular_Evidence.R:611-621"
)

# ============================================================
# 10. ORIGINAL HISTOLOGICAL GRADE
# ============================================================

revise(

  "Original_Histological_Grade",

  "Definition",

  paste(
    "Historical histological grade derived from",
    "the Ceccarelli curated grade annotation."
  ),

  "Specify exact source of historical grade.",

  "03B_Master_Molecular_Evidence.R:299-304"
)

revise(

  "Original_Histological_Grade",

  "Evidence_Source",

  "Ceccarelli et al. (2016).",

  "Identify the actual grade source.",

  "03B_Master_Molecular_Evidence.R:299-304"
)

revise(

  "Original_Histological_Grade",

  "Derivation",

  "Map G2 to 2, G3 to 3, G4 to 4; otherwise assign NA.",

  "Document implemented grade mapping.",

  "03B_Master_Molecular_Evidence.R:299-304"
)

revise(

  "Original_Histological_Grade",

  "Permissible_Values_Description",

  "2; 3; 4; missing.",

  "Document the implemented numeric grade categories.",

  "03B_Master_Molecular_Evidence.R:299-304"
)

# ============================================================
# 11. TERT PROMOTER STATUS
# ============================================================

revise(

  "TERT_Promoter_Status",

  "Definition",

  paste(
    "Harmonized TERT promoter mutation status",
    "derived from the curated Ceccarelli annotation."
  ),

  "Specify the actual evidence source.",

  "03B_Master_Molecular_Evidence.R:260-268"
)

revise(

  "TERT_Promoter_Status",

  "Evidence_Source",

  "Ceccarelli et al. (2016).",

  "Replace general integrated evidence description.",

  "03B_Master_Molecular_Evidence.R:260-268"
)

revise(

  "TERT_Promoter_Status",

  "Derivation",

  paste(
    "Convert the raw annotation to uppercase.",
    "MUTANT becomes Mutant;",
    "WT becomes Wildtype;",
    "all other annotations become Unknown."
  ),

  "Document exact implemented mapping.",

  "03B_Master_Molecular_Evidence.R:260-268"
)

revise(

  "TERT_Promoter_Status",

  "Permissible_Values_Description",

  "Mutant; Wildtype; Unknown; missing for unassessed cases.",

  "Distinguish stored annotation categories.",

  "Primary dictionary observed values and Step 03B"
)

# ============================================================
# 12. EGFR AMPLIFICATION STATUS
# ============================================================

revise(

  "EGFR_Amplification_Status",

  "Evidence_Source",

  "cBioPortal PanCancer Atlas copy-number annotations.",

  "Specify the complementary copy-number source.",

  "03B_Master_Molecular_Evidence.R:444-539"
)

revise(

  "EGFR_Amplification_Status",

  "Derivation",

  paste(
    "Aggregate eligible sample-level EGFR copy-number",
    "annotations to the patient level.",
    "Invalid values and discordant amplification",
    "annotations receive separate review categories.",
    "Otherwise assign Amplified or Not_amplified",
    "according to the available evidence;",
    "unavailable status is represented as Unknown."
  ),

  "Document invalid and discordant evidence handling.",

  "03B_Master_Molecular_Evidence.R:510-539"
)

revise(

  "EGFR_Amplification_Status",

  "Permissible_Values_Description",

  paste(
    "Observed categories: Amplified;",
    "Not_amplified; Unknown.",
    "The upstream workflow also defines",
    "Invalid_value_review and Discordant_review."
  ),

  "Distinguish observed categories from possible review codes.",

  "Step 03B derivation and verified observed values"
)

# ============================================================
# 13. CHROMOSOME 7/10 ANNOTATION
# ============================================================

revise(

  "Chr7_10_Curated_Status",

  "Definition",

  paste(
    "Harmonized combined chromosome 7 gain",
    "and chromosome 10 loss annotation from",
    "the Ceccarelli curated dataset."
  ),

  "Specify the original combined CNA annotation.",

  "03B_Master_Molecular_Evidence.R:280-288"
)

revise(

  "Chr7_10_Curated_Status",

  "Evidence_Source",

  "Ceccarelli et al. (2016).",

  "Identify the source of curated chromosome evidence.",

  "03B_Master_Molecular_Evidence.R:280-288"
)

revise(

  "Chr7_10_Curated_Status",

  "Derivation",

  paste(
    "Gain chr 7 & loss chr 10 becomes Positive;",
    "No combined CNA becomes Negative;",
    "all other annotations become Unknown."
  ),

  "Document exact source annotation mapping.",

  "03B_Master_Molecular_Evidence.R:280-288"
)

revise(

  "Chr7_10_Curated_Status",

  "Diagnostic_Role",

  paste(
    "Provides supporting molecular evidence.",
    "The whole-chromosome methodology was not verified;",
    "therefore, this annotation cannot independently",
    "establish principal GBM eligibility."
  ),

  "Preserve the established evidence limitation.",

  "Operational classification rules"
)

# ============================================================
# 14. REVIEWED H3 ALTERATION
# ============================================================

revise(

  "Reviewed_H3_Alteration",

  "Definition",

  paste(
    "Reviewed defining H3 hotspot alteration",
    "assigned to one of the five identified",
    "hotspot-positive patients."
  ),

  "Distinguish defining hotspots from all reported H3 variants.",

  "04_GBM_CNS5_Classification.R:228-244"
)

revise(

  "Reviewed_H3_Alteration",

  "Derivation",

  paste(
    "Match the five reviewed patient identifiers",
    "to the corresponding defining H3 hotspot",
    "annotations."
  ),

  "Specify targeted patient-level review.",

  "04_GBM_CNS5_Classification.R:232-238"
)

revise(

  "Reviewed_H3_Alteration",

  "Permissible_Values_Description",

  "H3.3 G34R; H3.3 G34V; H3.3 K27M; missing.",

  "Document exact observed reviewed alteration categories.",

  "Verified primary dictionary observed values"
)

revise(

  "Reviewed_H3_Alteration",

  "Missing_Value_Interpretation",

  paste(
    "No defining hotspot annotation was assigned",
    "in this reviewed field.",
    "Missing does not establish absence of other",
    "reported H3 variants or confirmed H3 wildtype."
  ),

  "Prevent interpretation of missing as H3 wildtype.",

  "H3 diagnostic review policy"
)

# ============================================================
# 15. H3 CALLABILITY
# ============================================================

revise(

  "H3_Callability_Confirmed",

  "Definition",

  paste(
    "Indicator of confirmed locus-specific H3",
    "diagnostic sequencing callability.",
    "Such callability was not established",
    "in this retrospective resource."
  ),

  "Make the actual resource limitation explicit.",

  "03B_Master_Molecular_Evidence.R:434-437"
)

revise(

  "H3_Callability_Confirmed",

  "Derivation",

  paste(
    "Explicitly assigned FALSE for the integrated",
    "assessed population because sequencing",
    "participation does not establish",
    "locus-specific callability."
  ),

  "Document the actual implemented assignment.",

  "03B_Master_Molecular_Evidence.R:434-437"
)

revise(

  "H3_Callability_Confirmed",

  "Permissible_Values_Description",

  paste(
    "Logical indicator.",
    "Observed value: FALSE for assessed records;",
    "missing for unassessed records."
  ),

  "Distinguish the observed frozen-resource encoding.",

  "Verified primary dictionary observed values"
)

# ============================================================
# 16. SUPPORTED CLASSIFICATION ROUTE
# ============================================================

revise(

  "Supported_Classification_Route",

  "Definition",

  paste(
    "Pattern of qualifying histological and",
    "accepted molecular GBM evidence.",
    "The route does not independently establish",
    "final supported GBM eligibility."
  ),

  "Clarify that the route exists beyond principal patients.",

  "04_GBM_CNS5_Classification.R:664-676"
)

revise(

  "Supported_Classification_Route",

  "Derivation",

  paste(
    "Combined when both historical histological",
    "proxy and accepted molecular criteria are present;",
    "Histological when the histological proxy alone qualifies;",
    "Molecular when accepted molecular evidence alone qualifies;",
    "otherwise Unresolved."
  ),

  "Document the actual route assignment.",

  "04_GBM_CNS5_Classification.R:664-676"
)

revise(

  "Supported_Classification_Route",

  "Permissible_Values_Description",

  "Combined; Histological; Molecular; Unresolved; missing.",

  "Include the observed Unresolved category.",

  "Step 04 derivation and verified observed values"
)

revise(

  "Supported_Classification_Route",

  "Missing_Value_Interpretation",

  paste(
    "Missing indicates unavailable route annotation.",
    "Unresolved indicates that no supported",
    "histological or accepted molecular route was assigned."
  ),

  "Distinguish missing and unresolved routes.",

  "Step 04 classification workflow"
)

# ============================================================
# 17. OBSERVED CLASSIFICATION ROUTE
# ============================================================

revise(

  "Observed_Classification_Route",

  "Definition",

  paste(
    "Pattern of historical histological proxy",
    "and observed molecular GBM-associated evidence,",
    "including evidence not necessarily accepted",
    "for principal cohort qualification."
  ),

  "Distinguish observed from accepted diagnostic evidence.",

  "04_GBM_CNS5_Classification.R:649-662"
)

revise(

  "Observed_Classification_Route",

  "Derivation",

  paste(
    "Combined when both histological proxy",
    "and observed molecular evidence exist;",
    "Histological when the proxy alone exists;",
    "Molecular when observed molecular evidence",
    "alone exists; otherwise Unresolved."
  ),

  "Document actual observed-route assignment.",

  "04_GBM_CNS5_Classification.R:649-662"
)

revise(

  "Observed_Classification_Route",

  "Permissible_Values_Description",

  "Combined; Histological; Molecular; Unresolved; missing.",

  "Record actual route categories.",

  "Verified primary dictionary observed values"
)

# ============================================================
# 18. IDH-WILDTYPE LEGACY COHORT
# ============================================================

revise(

  "Frozen_IDH_WT_Legacy_GBM",

  "Definition",

  paste(
    "Frozen membership in the 444-patient",
    "historical comparator comprising assessed",
    "TCGA-GBM patients with curated",
    "IDH-wildtype status."
  ),

  "Distinguish curated IDH from resolved IDH.",

  "Final resource Cohort_Definitions worksheet"
)

revise(

  "Frozen_IDH_WT_Legacy_GBM",

  "Derivation",

  paste(
    "Select assessed legacy TCGA-GBM patients",
    "with curated IDH-wildtype status.",
    "Freeze the resulting historical comparator",
    "membership."
  ),

  "Document the actual historical comparator definition.",

  "Cohort_Definitions and Step 05D:614-618"
)

# ============================================================
# 19. ADDITIONAL MISSING-EVIDENCE CLARIFICATIONS
# ============================================================

revise(

  "Positive_GBM_Evidence",

  "Missing_Value_Interpretation",

  paste(
    "None indicates no positive GBM-associated",
    "evidence was recorded by the workflow.",
    "Missing indicates unavailable annotation.",
    "Neither establishes absence of GBM."
  ),

  "Distinguish None from a missing annotation.",

  "Verified primary dictionary observed values"
)

revise(

  "Diagnostic_Evidence_Gaps",

  "Missing_Value_Interpretation",

  paste(
    "None indicates no evidence gap was recorded",
    "by the applicable workflow rules.",
    "Missing indicates unavailable gap annotation.",
    "Neither establishes comprehensive clinical assessment."
  ),

  "Clarify the recorded None category.",

  "Verified primary dictionary observed values"
)

revise(

  "Update11_Review_Reason",

  "Missing_Value_Interpretation",

  paste(
    "None indicates no additional review reason",
    "was recorded by the implemented workflow.",
    "Missing indicates unavailable annotation.",
    "Informational flags do not necessarily require",
    "withholding from the conservative cohort."
  ),

  "Distinguish review reasons from mandatory withholding.",

  "Verified observed values and conservative review policy"
)

# ============================================================
# 20. RECORD DOCUMENTATION STATUS
# ============================================================

final_dictionary$Documentation_Status <-
  "Explicit publication definition"

# This is not a claim that every upstream source
# and derivation expression has been independently
# reviewed line by line.

final_dictionary <- final_dictionary[

  match(

    names(resource),

    final_dictionary$Variable
  ),

  ,
  drop = FALSE
]

stopifnot(

  nrow(final_dictionary) == 50,

  identical(

    final_dictionary$Variable,

    names(resource)
  ),

  all(!is.na(final_dictionary$Definition)),

  all(trimws(final_dictionary$Definition) != "")
)

# ============================================================
# 21. CLASSIFICATION CODEBOOK
# ============================================================

classification_codebook <- data.frame(

  Code = c(

    "CNS5_GBM_Supported",

    "CNS5_GBM_Provisional",

    "Non_GBM",

    "Unresolved",

    "Not_Assessed"
  ),

  Patients = c(

    nrow(principal),

    nrow(provisional),

    n_non_gbm,

    n_unresolved,

    n_unassessed
  ),

  Interpretation = c(

    paste(
      "Retrospectively supported GBM under",
      "the implemented operational criteria."
    ),

    paste(
      "Potential GBM requiring additional",
      "diagnostic evidence or verification."
    ),

    paste(
      "Excluded from the operational GBM category",
      "based on defining IDH or H3 evidence."
    ),

    paste(
      "Available diagnostic evidence is insufficient",
      "or conflicting."
    ),

    paste(
      "Registered GDC cases outside the integrated",
      "assessed population."
    )
  )
)

# ============================================================
# 22. COHORT USAGE TABLE
# ============================================================

cohort_usage <- data.frame(

  Cohort = c(

    "Principal GBM",

    "Conservative GBM",

    "Provisional GBM",

    "Expanded GBM",

    "Legacy TCGA-GBM",

    "IDH-wildtype legacy GBM",

    "Recovered TCGA-LGG"
  ),

  Patients = c(

    nrow(principal),

    nrow(conservative),

    nrow(provisional),

    nrow(expanded),

    nrow(legacy),

    nrow(idh_legacy),

    nrow(recovered)
  ),

  Selection = c(

    "Frozen_Principal_GBM == TRUE",

    "Frozen_Conservative_GBM == TRUE",

    "Frozen_Provisional_GBM == TRUE",

    "Frozen_Expanded_GBM == TRUE",

    "Frozen_Legacy_TCGA_GBM == TRUE",

    "Frozen_IDH_WT_Legacy_GBM == TRUE",

    paste(
      "Frozen_Principal_GBM == TRUE &",
      "GDC_Project == 'TCGA-LGG'"
    )
  ),

  Intended_Use = c(

    "Primary recommended GBM research cohort.",

    "Additional conservative sensitivity subset.",

    "Uncertain cases; supplementary investigations.",

    "Exploratory analyses with explicit uncertainty qualification.",

    "Historical project-based comparator.",

    "Historical curated IDH-wildtype comparator.",

    "Supported GBM patients recovered from the original LGG project."
  )
)

# ============================================================
# 23. EXPORT FINAL PRIMARY DICTIONARY
# ============================================================

final_dictionary_csv <- file.path(

  dictionary_dir,

  "GBM_CNS5_Primary_Data_Dictionary_Final.csv"
)

final_dictionary_xlsx <- file.path(

  dictionary_dir,

  "GBM_CNS5_Primary_Data_Dictionary_Final.xlsx"
)

write.csv(

  final_dictionary,

  final_dictionary_csv,

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  change_log,

  file.path(

    dictionary_dir,

    "09B_Dictionary_Revision_Log.csv"
  ),

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

# ============================================================
# 24. WORKBOOK EXPORT FUNCTION
# ============================================================

write_documentation_workbook <- function(

  tables,

  filename

) {

  wb <- createWorkbook()

  header_style <- createStyle(

    fontName = "Arial",

    fontSize = 10,

    fgFill = "#203864",

    fontColour = "#FFFFFF",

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

  for (nm in names(tables)) {

    tab <- as.data.frame(tables[[nm]])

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

      rows <- seq.int(2, nrow(tab) + 1)

      addStyle(

        wb,

        nm,

        body_style,

        rows = rows,

        cols = seq_len(ncol(tab)),

        gridExpand = TRUE,

        stack = TRUE
      )

      if (

        nm %in% c(

          "Primary_Dictionary",

          "Dictionary_Revision_Log",

          "Original_Dictionary"
        )

      ) {

        setRowHeights(

          wb,

          nm,

          rows = rows,

          heights = 85
        )
      }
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

          65,

          max(14, nchar(values) + 3)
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

write_documentation_workbook(

  list(

    Primary_Dictionary = final_dictionary,

    Classification_Codebook = classification_codebook,

    Cohort_Usage = cohort_usage,

    Cohort_Definitions = cohort_definitions,

    Classification_Rules = rules,

    Data_Sources = source_manifest,

    Limitations = limitations,

    Dictionary_Revision_Log = change_log,

    Original_Dictionary = original_dictionary
  ),

  final_dictionary_xlsx
)

# ============================================================
# 25. MARKDOWN TABLE HELPER
# ============================================================

markdown_table <- function(data) {

  data <- as.data.frame(data)

  clean_cell <- function(x) {

    x <- as.character(x)

    x[is.na(x)] <- ""

    x <- gsub("[\r\n]+", " ", x)

    x <- gsub("|", "&#124;", x, fixed = TRUE)

    x
  }

  header <- paste0(

    "| ",

    paste(

      clean_cell(names(data)),

      collapse = " | "
    ),

    " |"
  )

  separator <- paste0(

    "| ",

    paste(

      rep("---", ncol(data)),

      collapse = " | "
    ),

    " |"
  )

  rows <- if (nrow(data) > 0) {

    apply(

      data,

      1,

      function(row) {

        paste0(

          "| ",

          paste(

            clean_cell(row),

            collapse = " | "
          ),

          " |"
        )
      }
    )

  } else {

    character(0)
  }

  c(header, separator, rows)
}

# ============================================================
# 26. POPULATION AND CLASSIFICATION TABLES
# ============================================================

population_table <- data.frame(

  Population = c(

    "Registered GDC patients",

    "TCGA-GBM registered",

    "TCGA-LGG registered",

    "Assessed patients",

    "Not assessed"
  ),

  Patients = c(

    n_total,

    n_gbm_project,

    n_lgg_project,

    n_assessed,

    n_unassessed
  )
)

classification_table <- classification_codebook %>%

  transmute(

    Classification = Code,

    Patients,

    Registered_Population_Percent = sprintf(

      "%.2f%%",

      100 * Patients / n_total
    )
  )

# ============================================================
# 27. BENCHMARKING SUMMARY
# ============================================================

benchmark_table <- bind_rows(

  lapply(

    list(

      Principal = principal,

      Conservative = conservative,

      Recovered_LGG = recovered
    ),

    function(data) {

      data.frame(

        Patients = nrow(data),

        Zakharova_GBM = sum(

          data$Zakharova_Category == "GBM",

          na.rm = TRUE
        ),

        Mendonca_GBM = sum(

          data$Mendonca_Category == "GBM",

          na.rm = TRUE
        ),

        Both = sum(

          data$Both_Previous_GBM == TRUE,

          na.rm = TRUE
        ),

        At_Least_One = sum(

          data$At_Least_One_Previous_GBM == TRUE,

          na.rm = TRUE
        )
      )
    }
  ),

  .id = "Cohort"
)

# ============================================================
# 28. GENERATE README
# ============================================================

readme <- c(

  "# GBM-CNS5",

  "",

  paste(
    "An evidence-supported glioblastoma patient",
    "resource for The Cancer Genome Atlas aligned",
    "with the 2021 WHO CNS classification"
  ),

  "",

  "## Resource overview",

  "",

  paste(
    "GBM-CNS5 is a retrospective, GBM-focused",
    "patient classification resource constructed",
    "from publicly accessible TCGA-related evidence."
  ),

  "",

  paste(
    "The resource supports reproducible patient",
    "selection for glioblastoma research using",
    "predefined operational diagnostic criteria",
    "aligned with WHO CNS5."
  ),

  "",

  paste(
    "It is not a replacement for contemporary",
    "clinical neuropathological diagnosis."
  ),

  "",

  "## Population coverage",

  "",

  markdown_table(population_table),

  "",

  sprintf(

    "Population coverage: %.2f%%.",

    coverage
  ),

  "",

  paste(
    "Eleven registered TCGA-GBM cases were absent",
    "from the integrated assessed population and",
    "had no reported GDC disease-type annotation.",
    "These remain Not_Assessed."
  ),

  "",

  "## Final classification outcomes",

  "",

  markdown_table(classification_table),

  "",

  paste(
    "Percentages use all 1,133 registered",
    "GDC patients as the denominator."
  ),

  "",

  "## Available research cohorts",

  "",

  markdown_table(

    cohort_usage[, c(

      "Cohort",

      "Patients",

      "Intended_Use"
    )]
  ),

  "",

  paste(
    "The principal 387-patient cohort is the",
    "main recommended research population.",
    "The conservative 357-patient subset applies",
    "additional study-specific diagnostic caution."
  ),

  "",

  paste(
    "The provisional 127-patient category is not",
    "equivalent to supported GBM. The expanded",
    "514-patient population includes provisional cases."
  ),

  "",

  "## Data sources",

  "",

  "- Genomic Data Commons: TCGA population inventory.",

  paste(
    "- Ceccarelli et al. (2016): curated",
    "histological and molecular annotations."
  ),

  paste(
    "- cBioPortal PanCancer Atlas: complementary",
    "clinical, mutation, sequencing and copy-number evidence."
  ),

  paste(
    "- de Mendonca et al. (2025): additional",
    "published IDH annotations and benchmarking."
  ),

  paste(
    "- Zakharova et al. (2023): previous-study",
    "classification benchmarking."
  ),

  "",

  "## Operational classification",

  "",

  paste(
    "Principal GBM membership requires documented",
    "IDH-wildtype evidence, available sequencing",
    "with no reported defining H3 hotspot,",
    "compatible astrocytic histological evidence,",
    "adult clinical context and at least one",
    "accepted histological or molecular GBM feature."
  ),

  "",

  paste(
    "Historical GBM histology is used as a proxy",
    "for qualifying grade 4 histological features."
  ),

  "",

  paste(
    "Accepted molecular evidence includes",
    "documented TERT promoter mutation and",
    "qualifying EGFR amplification."
  ),

  "",

  paste(
    "Curated combined chromosome 7 gain and",
    "chromosome 10 loss is retained as supporting",
    "evidence but cannot independently establish",
    "principal eligibility because its whole-chromosome",
    "methodology was not verified."
  ),

  "",

  paste(
    "G-CIMP and transcriptional subtype are not",
    "used to infer IDH-wildtype status."
  ),

  "",

  "## Technical validation and benchmarking",

  "",

  paste(
    "The resource underwent population coverage",
    "validation, internal diagnostic evidence auditing,",
    "previous-study benchmarking and frozen",
    "membership integrity verification."
  ),

  "",

  markdown_table(benchmark_table),

  "",

  paste(
    "Previous-study agreement represents",
    "cross-study corroboration rather than",
    "independent clinical diagnostic validation."
  ),

  "",

  paste(
    "The de Mendonca study also contributed",
    "secondary IDH annotations; therefore,",
    "this comparison is not fully independent."
  ),

  "",

  "## Primary data resource",

  "",

  paste(
    "The primary patient resource contains",
    "1,133 patient records and 50 documented variables."
  ),

  "",

  paste(
    "The resource includes patient identifiers,",
    "historical clinical and histological annotations,",
    "diagnostic molecular evidence, classification",
    "outcomes, evidence limitations, benchmarking",
    "annotations and frozen cohort membership."
  ),

  "",

  paste(
    "The detailed 295-variable master evidence",
    "dataset is retained internally and is not",
    "part of the proposed primary public release."
  ),

  "",

  "## Important limitations",

  "",

  paste(
    "- Classification is retrospective and",
    "depends on available source annotations."
  ),

  paste(
    "- Historical GBM histology does not establish",
    "individual confirmation of necrosis or",
    "microvascular proliferation for every patient."
  ),

  paste(
    "- Sequencing participation does not establish",
    "H3 locus-specific callability."
  ),

  paste(
    "- Missing or unknown evidence must not",
    "be interpreted as a negative molecular result."
  ),

  paste(
    "- The conservative cohort is a study-specific",
    "sensitivity subset informed by additional",
    "diagnostic caution; it is not a separate WHO entity."
  ),

  paste(
    "- Provisional and unresolved patients require",
    "additional evidence before supported classification."
  ),

  paste(
    "- The resource does not comprehensively reclassify",
    "all non-GBM patients into alternative CNS5 entities."
  ),

  "",

  "## Quick start in R",

  "",

  "```r",

  'resource <- read.csv("GBM_CNS5_Final_Patient_Resource.csv")',

  "",

  "principal <- subset(",

  "  resource,",

  "  Frozen_Principal_GBM == TRUE",

  ")",

  "",

  "stopifnot(nrow(principal) == 387)",

  "```",

  "",

  "## Documentation",

  "",

  "- GBM_CNS5_Primary_Data_Dictionary_Final.xlsx",

  "- GBM_CNS5_Primary_Data_Dictionary_Final.csv",

  "- Resource_Usage_Guide.md",

  "- Example_Cohort_Selection.R",

  "- Citation_Guidance.md",

  "- Resource_Inventory.csv",

  "",

  paste(
    "Upstream acquisition and classification scripts,",
    "source manifests and reproducibility instructions",
    "will accompany the finalized public release."
  ),

  "",

  "## Scope",

  "",

  paste(
    "The resource is intended for reproducible",
    "patient classification and cohort selection.",
    "Survival, predictive biomarker and downstream",
    "biological analyses are outside the scope",
    "of this Data Descriptor."
  ),

  "",

  "## Citation and availability",

  "",

  paste(
    "The final manuscript citation, repository DOI,",
    "release version and applicable license will",
    "be added after repository deposition",
    "and publication arrangements are finalized."
  ),

  "",

  paste(
    "This README is a pre-deposition document;",
    "it does not imply that a public repository",
    "or manuscript DOI already exists."
  )
)

readme_file <- file.path(

  output_dir,

  "README.md"
)

writeLines(

  enc2utf8(readme),

  readme_file,

  useBytes = TRUE
)

# ============================================================
# 29. GENERATE RESOURCE USAGE GUIDE
# ============================================================

usage_guide <- c(

  "# GBM-CNS5 Resource Usage Guide",

  "",

  "## 1. Load the primary resource",

  "",

  "```r",

  "library(readr)",

  "",

  'resource <- read_csv(',

  '  "GBM_CNS5_Final_Patient_Resource.csv",',

  '  show_col_types = FALSE',

  ")",

  "",

  "stopifnot(",

  "  nrow(resource) == 1133,",

  "  ncol(resource) == 50,",

  "  !anyDuplicated(resource$Patient_ID)",

  ")",

  "```",

  "",

  "## 2. Select a research cohort",

  "",

  markdown_table(cohort_usage),

  "",

  "### Principal GBM cohort",

  "",

  "```r",

  "principal <- subset(",

  "  resource,",

  "  Frozen_Principal_GBM == TRUE",

  ")",

  "```",

  "",

  "### Conservative GBM subset",

  "",

  "```r",

  "conservative <- subset(",

  "  resource,",

  "  Frozen_Conservative_GBM == TRUE",

  ")",

  "```",

  "",

  "### Recovered TCGA-LGG patients",

  "",

  "```r",

  "recovered <- subset(",

  "  resource,",

  "  Frozen_Principal_GBM == TRUE &",

  '    GDC_Project == "TCGA-LGG"',

  ")",

  "```",

  "",

  "## 3. Extract diagnostic evidence",

  "",

  "```r",

  "evidence_columns <- c(",

  '  "Patient_ID",',

  '  "GDC_Project",',

  '  "Resolved_IDH_Status",',

  '  "Classification_H3_Status",',

  '  "TERT_Promoter_Status",',

  '  "EGFR_Amplification_Status",',

  '  "Chr7_10_Curated_Status",',

  '  "Classification_Histology_Evidence",',

  '  "Supported_Classification_Route",',

  '  "Diagnostic_Evidence_Gaps",',

  '  "Final_Classification"',

  ")",

  "",

  "principal_evidence <- principal[, evidence_columns]",

  "```",

  "",

  "## 4. Interpret the diagnostic routes",

  "",

  "- Combined: historical histological proxy and accepted molecular evidence.",

  "- Histological: qualifying historical histological proxy without an accepted positive molecular criterion.",

  "- Molecular: accepted molecular evidence without a qualifying historical GBM proxy.",

  "- Unresolved: no qualifying supported route assigned.",

  "",

  paste(
    "Diagnostic routes describe feature combinations.",
    "They must not be used alone to establish",
    "principal GBM membership."
  ),

  "",

  paste(
    "Use Frozen_Principal_GBM for final supported",
    "cohort selection."
  ),

  "",

  "## 5. Interpret unknown and missing values",

  "",

  paste(
    "A recorded Unknown status is different from",
    "a documented negative molecular annotation."
  ),

  "",

  paste(
    "An empty or NA field can represent unavailable",
    "information or structural non-applicability."
  ),

  "",

  paste(
    "FALSE indicates a negative logical indicator;",
    "its interpretation depends on the individual field."
  ),

  "",

  paste(
    "For example, FALSE in H3_Callability_Confirmed",
    "means locus-specific callability was not established.",
    "It does not establish an H3 mutation."
  ),

  "",

  "## 6. Integrate external datasets",

  "",

  paste(
    "Use Patient_ID as the participant-level",
    "integration key."
  ),

  "",

  paste(
    "Do not assume that every TCGA sample barcode",
    "corresponds to a unique patient."
  ),

  "",

  paste(
    "If an external dataset has multiple samples",
    "per patient, use an explicitly documented",
    "sample-selection or aggregation rule before merging."
  ),

  "",

  "```r",

  "# Example using a separately prepared patient-level dataset",

  "# external_data must contain one row per Patient_ID",

  "",

  "stopifnot(!anyDuplicated(external_data$Patient_ID))",

  "",

  "merged <- merge(",

  "  principal,",

  "  external_data,",

  '  by = "Patient_ID",',

  "  all.x = TRUE",

  ")",

  "",

  "stopifnot(nrow(merged) == nrow(principal))",

  "```",

  "",

  "## 7. Export patient identifiers",

  "",

  "```r",

  "write.csv(",

  '  principal["Patient_ID"],',

  '  "Principal_GBM_Patient_IDs.csv",',

  "  row.names = FALSE",

  ")",

  "```",

  "",

  "## 8. Report the selected cohort",

  "",

  paste(
    "Research reports should identify the",
    "GBM-CNS5 release version, cohort name,",
    "number of selected patients, any additional",
    "study-specific exclusions and the repository citation."
  ),

  "",

  paste(
    "Do not report all 514 expanded patients",
    "as evidence-supported GBM."
  ),

  "",

  paste(
    "Do not interpret previous-study agreement",
    "as a measure of clinical diagnostic accuracy."
  ),

  "",

  "## 9. Reproducibility",

  "",

  paste(
    "The resource contains frozen cohort indicators",
    "so users do not need to reconstruct diagnostic",
    "rules merely to select the published cohorts."
  ),

  "",

  paste(
    "Researchers reconstructing the classification",
    "workflow should use the accompanying upstream",
    "scripts and source acquisition instructions."
  ),

  "",

  paste(
    "The published data resource should be",
    "preserved unchanged. Additional exclusions",
    "should be implemented in a separate analysis file."
  )
)

usage_file <- file.path(

  output_dir,

  "Resource_Usage_Guide.md"
)

writeLines(

  enc2utf8(usage_guide),

  usage_file,

  useBytes = TRUE
)

# ============================================================
# 30. GENERATE STANDALONE EXAMPLE R SCRIPT
# ============================================================

# This example is intended for external researchers.
# It uses relative paths, not the internal L: drive.

example_code <- c(

  "# =====================================================",

  "# GBM-CNS5: Example cohort selection",

  "# No reclassification or downstream analyses",

  "# =====================================================",

  "",

  "library(readr)",

  "",

  'resource_file <- "GBM_CNS5_Final_Patient_Resource.csv"',

  "",

  "# Also support the current project directory.",

  "if (!file.exists(resource_file)) {",

  "",

  '  resource_file <- file.path(',

  '    "09_Final_Resource",',

  '    "GBM_CNS5_Final_Patient_Resource.csv"',

  "  )",

  "}",

  "",

  "stopifnot(file.exists(resource_file))",

  "",

  "resource <- read_csv(",

  "  resource_file,",

  "  show_col_types = FALSE,",

  "  guess_max = 1133",

  ")",

  "",

  "stopifnot(",

  "  nrow(resource) == 1133,",

  "  ncol(resource) == 50,",

  "  !anyDuplicated(resource$Patient_ID)",

  ")",

  "",

  "# Principal GBM",

  "principal <- subset(",

  "  resource, Frozen_Principal_GBM == TRUE",

  ")",

  "",

  "# Conservative GBM",

  "conservative <- subset(",

  "  resource, Frozen_Conservative_GBM == TRUE",

  ")",

  "",

  "# Provisional GBM",

  "provisional <- subset(",

  "  resource, Frozen_Provisional_GBM == TRUE",

  ")",

  "",

  "# Expanded cohort",

  "expanded <- subset(",

  "  resource, Frozen_Expanded_GBM == TRUE",

  ")",

  "",

  "# Historical comparators",

  "legacy <- subset(",

  "  resource, Frozen_Legacy_TCGA_GBM == TRUE",

  ")",

  "",

  "idh_legacy <- subset(",

  "  resource, Frozen_IDH_WT_Legacy_GBM == TRUE",

  ")",

  "",

  "# Recovered LGG patients",

  "recovered <- subset(",

  "  principal,",

  '  GDC_Project == "TCGA-LGG"',

  ")",

  "",

  "# Check published cohort sizes",

  "stopifnot(",

  "  nrow(principal) == 387,",

  "  nrow(conservative) == 357,",

  "  nrow(provisional) == 127,",

  "  nrow(expanded) == 514,",

  "  nrow(legacy) == 606,",

  "  nrow(idh_legacy) == 444,",

  "  nrow(recovered) == 48",

  ")",

  "",

  'output_dir <- "GBM_CNS5_Example_Outputs"',

  "",

  "dir.create(",

  "  output_dir,",

  "  showWarnings = FALSE",

  ")",

  "",

  "cohorts <- list(",

  "  Principal_GBM = principal,",

  "  Conservative_GBM = conservative,",

  "  Provisional_GBM = provisional,",

  "  Expanded_GBM = expanded,",

  "  Legacy_TCGA_GBM = legacy,",

  "  IDH_WT_Legacy_GBM = idh_legacy,",

  "  Recovered_LGG = recovered",

  ")",

  "",

  "for (nm in names(cohorts)) {",

  "",

  "  write.csv(",

  '    cohorts[[nm]]["Patient_ID"],',

  "    file.path(",

  "      output_dir,",

  '      paste0(nm, "_Patient_IDs.csv")',

  "    ),",

  "    row.names = FALSE",

  "  )",

  "}",

  "",

  "summary <- data.frame(",

  "  Cohort = names(cohorts),",

  "  Patients = vapply(cohorts, nrow, integer(1))",

  ")",

  "",

  "print(summary)",

  "",

  "write.csv(",

  "  summary,",

  '  file.path(output_dir, "Cohort_Summary.csv"),',

  "  row.names = FALSE",

  ")",

  "",

  'cat("GBM-CNS5 example cohort selection complete.\\n")'
)

example_file <- file.path(

  output_dir,

  "Example_Cohort_Selection.R"
)

writeLines(

  example_code,

  example_file
)

# Validate example script syntax without executing it.

invisible(

  parse(file = example_file)
)

# ============================================================
# 31. GENERATE CITATION GUIDANCE
# ============================================================

citation_guidance <- c(

  "# GBM-CNS5 Citation Guidance",

  "",

  "## Resource citation",

  "",

  paste(
    "Users should cite the final GBM-CNS5",
    "Data Descriptor manuscript and the",
    "version-specific public data repository record."
  ),

  "",

  "## Proposed manuscript title",

  "",

  paste(
    "An evidence-supported glioblastoma patient",
    "resource for The Cancer Genome Atlas aligned",
    "with the 2021 WHO CNS classification."
  ),

  "",

  "## Pending publication metadata",

  "",

  "- Final author list: to be confirmed.",

  "- Manuscript DOI: not yet assigned.",

  "- Repository DOI: not yet assigned.",

  "- Public release version: to be finalized.",

  "- License: to be finalized after source-rights review.",

  "",

  "## Upstream source acknowledgement",

  "",

  paste(
    "Users should also acknowledge TCGA,",
    "the Genomic Data Commons, the Ceccarelli",
    "glioma dataset, cBioPortal PanCancer Atlas",
    "and applicable previous classification studies."
  ),

  "",

  paste(
    "Complete bibliographic details will be",
    "provided in the manuscript and finalized",
    "repository documentation."
  ),

  "",

  "## Reporting cohort usage",

  "",

  "Suggested methods wording:",

  "",

  paste(
    "Patients were selected from the GBM-CNS5",
    "principal cohort using the frozen",
    "Frozen_Principal_GBM membership indicator."
  ),

  "",

  paste(
    "The resource comprises retrospectively",
    "supported glioblastoma cases under",
    "predefined operational diagnostic criteria",
    "aligned with WHO CNS5."
  ),

  "",

  paste(
    "The release version, repository DOI and",
    "any additional eligibility criteria should",
    "be stated in the final research report."
  )
)

citation_file <- file.path(

  output_dir,

  "Citation_Guidance.md"
)

writeLines(

  enc2utf8(citation_guidance),

  citation_file,

  useBytes = TRUE
)

# ============================================================
# 32. RESOURCE INVENTORY
# ============================================================

# Publication candidates are listed here.
# Actual release packaging occurs after Step 09C
# and source redistribution review.

inventory_paths <- c(

  "09_Final_Resource/GBM_CNS5_Final_Patient_Resource.csv",

  "09_Final_Resource/GBM_CNS5_Final_Resource.xlsx",

  "09_Final_Resource/GBM_CNS5_Principal.csv",

  "09_Final_Resource/GBM_CNS5_Conservative.csv",

  final_dictionary_csv,

  final_dictionary_xlsx,

  readme_file,

  usage_file,

  example_file,

  citation_file,

  paste0(

    "05_Validation/Final_Resource_Audit/",

    "08A_Final_Data_Resource_Audit.xlsx"
  ),

  paste0(

    "08_Tables/Data_Descriptor/",

    "08C_Main_Publication_Tables.xlsx"
  ),

  paste0(

    "08_Tables/Data_Descriptor/",

    "08C_Supplementary_Publication_Tables.xlsx"
  )
)

resource_inventory <- data.frame(

  Resource = basename(inventory_paths),

  Current_Path = inventory_paths,

  Proposed_Role = c(

    "Primary patient dataset",

    "Supporting resource workbook; inspect sheets before release",

    "Principal cohort dataset; inspect columns before release",

    "Conservative cohort dataset; inspect columns before release",

    "Machine-readable data dictionary",

    "Primary data dictionary workbook",

    "Resource overview",

    "Researcher usage instructions",

    "Example cohort-selection code",

    "Citation instructions",

    "Supporting technical validation",

    "Main manuscript tables",

    "Supplementary manuscript tables"
  ),

  Exists = file.exists(inventory_paths),

  Release_Status = "Pre-deposition candidate"
)

# Record final publication scope explicitly.

scope_inventory <- data.frame(

  Component = c(

    "Primary 50-variable patient dataset",

    "Primary data dictionary",

    "Frozen patient ID lists",

    "Classification and validation scripts",

    "Source manifests and acquisition instructions",

    "Publication figures and tables",

    "Complete master evidence dataset",

    "Master-only dictionary",

    "Survival and biological analysis scripts"
  ),

  Proposed_Release = c(

    "Include",

    "Include",

    "Include",

    "Include after portability review",

    "Include after source review",

    "Include appropriate final outputs",

    "Internal only",

    "Internal only",

    "Exclude from Data Descriptor release"
  )
)

inventory_file <- file.path(

  output_dir,

  "Resource_Inventory.csv"
)

write.csv(

  resource_inventory,

  inventory_file,

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  scope_inventory,

  file.path(

    output_dir,

    "Publication_Scope.csv"
  ),

  row.names = FALSE,

  fileEncoding = "UTF-8"
)

# ============================================================
# 33. VERIFY FROZEN MEMBERSHIP HASHES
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

hash_verification <- membership_hashes %>%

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
# 34. COMPLETE CLASSIFICATION CHECKSUM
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

# ============================================================
# 35. CHECK ORIGINAL INPUT FILE INTEGRITY
# ============================================================

verification_temp <- tempfile(

  "GBM_CNS5_Final_Documentation_Verify_"
)

dir.create(verification_temp)

verification_files <- file.path(

  verification_temp,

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

integrity_table <- data.frame(

  Resource = names(input_files),

  SHA256_Before = unname(hash_before),

  SHA256_After = unname(hash_after),

  Status = ifelse(

    unname(hash_before) == unname(hash_after),

    "PASS",

    "FAIL"
  )
)

# ============================================================
# 36. DOCUMENTATION QUALITY CONTROL
# ============================================================

documentation_qc <- data.frame(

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

  documentation_qc <<- bind_rows(

    documentation_qc,

    data.frame(

      Check = check,

      Observed = as.character(observed),

      Expected = as.character(expected),

      Status = ifelse(passed, "PASS", "FAIL")
    )
  )
}

add_check(

  "Primary patient records",

  nrow(resource),

  1133
)

add_check(

  "Primary resource variables",

  ncol(resource),

  50
)

add_check(

  "Final dictionary definitions",

  nrow(final_dictionary),

  50
)

add_check(

  "Dictionary variable order",

  identical(

    final_dictionary$Variable,

    names(resource)
  ),

  TRUE
)

add_check(

  "Duplicate dictionary variables",

  anyDuplicated(final_dictionary$Variable),

  0
)

add_check(

  "Missing final dictionary definitions",

  sum(

    is.na(final_dictionary$Definition) |

      trimws(final_dictionary$Definition) == ""
  ),

  0
)

add_check(

  "Primary dictionary verification checks",

  sum(verification_qc$Status == "PASS"),

  23
)

add_check(

  "Original ten targeted variables refined",

  all(

    c(

      "Age_at_Diagnosis",

      "Original_Histological_Grade",

      "TERT_Promoter_Status",

      "EGFR_Amplification_Status",

      "Chr7_10_Curated_Status",

      "Reviewed_H3_Alteration",

      "H3_Callability_Confirmed",

      "Supported_Classification_Route",

      "Observed_Classification_Route",

      "Frozen_IDH_WT_Legacy_GBM"

    ) %in% change_log$Variable
  ),

  TRUE
)

add_check(

  "Classification codebook total",

  sum(classification_codebook$Patients),

  1133
)

add_check(

  "Assessed patients",

  n_assessed,

  1122
)

add_check(

  "Principal GBM",

  nrow(principal),

  387
)

add_check(

  "Conservative GBM",

  nrow(conservative),

  357
)

add_check(

  "Recovered LGG",

  nrow(recovered),

  48
)

add_check(

  "Conservative subset relationship",

  all(

    conservative$Patient_ID %in%

      principal$Patient_ID
  ),

  TRUE
)

add_check(

  "Conservative withheld patients",

  nrow(withheld),

  30
)

add_check(

  "Provisional GBM",

  nrow(provisional),

  127
)

add_check(

  "Expanded GBM",

  nrow(expanded),

  514
)

add_check(

  "Frozen membership hashes verified",

  sum(hash_verification$Status == "PASS"),

  10
)

add_check(

  "Frozen membership hash discrepancies",

  sum(hash_verification$Status != "PASS"),

  0
)

add_check(

  "Complete classification checksum",

  observed_classification_hash ==

    expected_classification_hash,

  TRUE
)

add_check(

  "Original input files unchanged",

  sum(integrity_table$Status == "PASS"),

  length(input_files)
)

add_check(

  "README generated",

  file.exists(readme_file),

  TRUE
)

add_check(

  "Usage guide generated",

  file.exists(usage_file),

  TRUE
)

add_check(

  "Example R script generated",

  file.exists(example_file),

  TRUE
)

add_check(

  "Example R script syntax valid",

  tryCatch(

    {

      parse(file = example_file)

      TRUE
    },

    error = function(e) FALSE
  ),

  TRUE
)

add_check(

  "Citation guidance generated",

  file.exists(citation_file),

  TRUE
)

add_check(

  "Final dictionary CSV generated",

  file.exists(final_dictionary_csv),

  TRUE
)

add_check(

  "Final dictionary workbook generated",

  file.exists(final_dictionary_xlsx),

  TRUE
)

add_check(

  "Resource inventory generated",

  file.exists(inventory_file),

  TRUE
)

add_check(

  "Expected inventory files present",

  sum(!resource_inventory$Exists),

  0
)

add_check(

  "Principal corroborated by previous study",

  sum(principal$At_Least_One_Previous_GBM == TRUE),

  387
)

add_check(

  "Principal corroborated by both previous studies",

  sum(principal$Both_Previous_GBM == TRUE),

  378
)

# ============================================================
# 37. EXPORT QC AND DOCUMENTATION REVIEW
# ============================================================

failed_checks <- documentation_qc %>%

  filter(Status != "PASS")

write.csv(

  documentation_qc,

  file.path(

    qc_dir,

    "09B_Documentation_QC.csv"
  ),

  row.names = FALSE
)

write.csv(

  failed_checks,

  file.path(

    qc_dir,

    "09B_Failed_Checks.csv"
  ),

  row.names = FALSE
)

documentation_summary <- data.frame(

  Metric = c(

    "Primary dictionary variables",

    "Variables receiving targeted refinements",

    "Individual dictionary field revisions",

    "Previous verification checks passed",

    "Current documentation checks",

    "Current documentation checks passed",

    "Current documentation checks failed",

    "Frozen membership hashes verified",

    "Original input files unchanged",

    "Master-only variables added to public dictionary"
  ),

  Count = c(

    nrow(final_dictionary),

    n_distinct(change_log$Variable),

    nrow(change_log),

    sum(verification_qc$Status == "PASS"),

    nrow(documentation_qc),

    sum(documentation_qc$Status == "PASS"),

    nrow(failed_checks),

    sum(hash_verification$Status == "PASS"),

    sum(integrity_table$Status == "PASS"),

    0
  )
)

qc_workbook <- file.path(

  qc_dir,

  "09B_Documentation_QC.xlsx"
)

write_documentation_workbook(

  list(

    Summary = documentation_summary,

    Documentation_QC = documentation_qc,

    Failed_Checks = failed_checks,

    Dictionary_Revision_Log = change_log,

    Membership_Hashes = hash_verification,

    Input_File_Integrity = integrity_table,

    Cohort_Usage = cohort_usage,

    Benchmark_Summary = benchmark_table,

    Resource_Inventory = resource_inventory,

    Publication_Scope = scope_inventory
  ),

  qc_workbook
)

# ============================================================
# 38. SESSION INFORMATION
# ============================================================

writeLines(

  capture.output(sessionInfo()),

  file.path(

    qc_dir,

    "Session_Info.txt"
  )
)

# ============================================================
# 39. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat(" GBM-CNS5 DOCUMENTATION AND RESOURCE USAGE\n")

cat("============================================\n")

cat("\nPRIMARY DATA DICTIONARY\n")

cat(

  "Variables:",

  nrow(final_dictionary),

  "\n"
)

cat(

  "Variables refined:",

  n_distinct(change_log$Variable),

  "\n"
)

cat(

  "Individual documentation revisions:",

  nrow(change_log),

  "\n"
)

cat("\nRESOURCE DOCUMENTATION\n")

cat("README: Generated\n")

cat("Resource usage guide: Generated\n")

cat("Example cohort selection R script: Generated\n")

cat("Citation guidance: Generated\n")

cat("Resource inventory: Generated\n")

cat("\nFROZEN RESOURCE INTEGRITY\n")

cat(

  "Membership hashes passed:",

  sum(hash_verification$Status == "PASS"),

  "/ 10\n"
)

cat(

  "Classification checksum:",

  ifelse(

    observed_classification_hash ==

      expected_classification_hash,

    "PASS",

    "FAIL"
  ),

  "\n"
)

cat(

  "Original input files unchanged:",

  sum(integrity_table$Status == "PASS"),

  "/",

  length(input_files),

  "\n"
)

cat("\nQUALITY CONTROL\n")

cat(

  "Total checks:",

  nrow(documentation_qc),

  "\n"
)

cat(

  "Passed checks:",

  sum(documentation_qc$Status == "PASS"),

  "\n"
)

cat(

  "Failed checks:",

  nrow(failed_checks),

  "\n"
)

cat("\nPUBLICATION SCOPE\n")

cat("Primary resource: 1,133 patients, 50 variables.\n")

cat("Principal GBM: 387 patients.\n")

cat("Conservative GBM: 357 patients.\n")

cat("Detailed master evidence retained internally.\n")

cat("\nNo patient classifications modified.\n")

cat("No new scientific analyses performed.\n")

cat("\nOUTPUT DIRECTORY\n")

cat(output_dir, "\n")

if (nrow(failed_checks) == 0) {

  cat("\nSTEP 09B DOCUMENTATION QC: PASS\n")

} else {

  cat("\nSTEP 09B DOCUMENTATION QC: FAIL\n")

  print(failed_checks)
}

cat("\nRepository DOI and license remain pending.\n")

cat("Clean-environment reproduction remains pending.\n")

cat("============================================\n")

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(output_dir)
  )
}

if (nrow(failed_checks) > 0) {

  stop(

    "Documentation generated with failed checks. Review QC."
  )
}
