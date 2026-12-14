
# ============================================================
# GBM-CNS5 PROJECT
# SCRIPT: 09A_Data_Dictionary.R
#
# PURPOSE:
# Generate structured data dictionaries for:
#
# 1. Primary patient resource (50 variables)
# 2. Detailed master evidence resource (295 variables)
#
# No patient reclassification.
# No modification of frozen resource files.
# No downstream statistical analysis.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

# ============================================================
# 1. PACKAGES
# ============================================================

library(openxlsx)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(digest)

options(stringsAsFactors = FALSE)

# ============================================================
# 2. INPUT FILES
# ============================================================

input_files <- c(

  Patient_CSV = file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Patient_Resource.csv"
  ),

  Master_RDS = file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Master_Evidence.rds"
  ),

  Master_CSV = file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Master_Evidence.csv"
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

stopifnot(
  all(file.exists(input_files))
)

# ============================================================
# 3. OUTPUT DIRECTORIES
# ============================================================

output_dir <- "10_Documentation/Data_Dictionary"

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
# 4. COPY INPUTS TO LOCAL TEMPORARY DIRECTORY
# ============================================================

local_dir <- tempfile(
  "GBM_CNS5_Dictionary_"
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

# ============================================================
# 5. RECORD INPUT CHECKSUMS
# ============================================================

input_hashes_before <- vapply(

  local_files,

  function(path) {

    digest::digest(

      object = path,

      algo = "sha256",

      serialize = FALSE,

      file = TRUE
    )
  },

  character(1)
)

# ============================================================
# 6. LOAD FROZEN RESOURCES
# ============================================================

primary <- readr::read_csv(

  local_files[["Patient_CSV"]],

  show_col_types = FALSE,

  na = c("", "NA"),

  guess_max = 1133
)

master <- as.data.frame(

  readRDS(

    local_files[["Master_RDS"]]
  )
)

master_csv_header <- names(

  readr::read_csv(

    local_files[["Master_CSV"]],

    n_max = 0,

    show_col_types = FALSE
  )
)

resource_xlsx <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Complete_Patient_Resource"
)

rules <- read.xlsx(

  local_files[["Classification_Workbook"]],

  sheet = "Classification_Rules"
)

limitations <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Limitations"
)

source_manifest <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Data_Sources"
)

cohort_definitions <- read.xlsx(

  local_files[["Resource_Workbook"]],

  sheet = "Cohort_Definitions"
)

audit_inventory <- read.xlsx(

  local_files[["Audit_Workbook"]],

  sheet = "Dictionary_Inventory"
)

# ============================================================
# 7. INITIAL QUALITY CONTROL
# ============================================================

stopifnot(

  nrow(primary) == 1133,

  ncol(primary) == 50,

  nrow(master) == 1133,

  ncol(master) == 295,

  !anyDuplicated(primary$Patient_ID),

  !anyDuplicated(master$Patient_ID),

  !anyDuplicated(names(primary)),

  !anyDuplicated(names(master)),

  setequal(

    primary$Patient_ID,

    master$Patient_ID
  ),

  identical(

    names(primary),

    names(resource_xlsx)
  ),

  identical(

    names(master),

    master_csv_header
  ),

  all(names(primary) %in% names(master)),

  nrow(rules) == 14
)

cat(
  "Frozen resources loaded successfully.\n"
)

cat(
  "Primary resource:",
  nrow(primary),
  "patients;",
  ncol(primary),
  "variables.\n"
)

cat(
  "Master resource:",
  nrow(master),
  "patients;",
  ncol(master),
  "variables.\n"
)

# ============================================================
# 8. DOCUMENTATION HELPER
# ============================================================

definition <- function(

  variable,

  label,

  description,

  source,

  derivation,

  role,

  missing,

  allowed = "",

  status = "Defined"

) {

  data.frame(

    Variable = variable,

    Display_Label = label,

    Definition = description,

    Evidence_Source = source,

    Derivation = derivation,

    Diagnostic_Role = role,

    Missing_Value_Interpretation = missing,

    Permissible_Values_Description = allowed,

    Documentation_Status = status,

    stringsAsFactors = FALSE
  )
}

# ============================================================
# 9. EXPLICIT PRIMARY RESOURCE DEFINITIONS
# ============================================================

definitions <- bind_rows(

  # ----------------------------------------------------------
  # A. PATIENT IDENTIFICATION AND POPULATION
  # ----------------------------------------------------------

  definition(

    "Patient_ID",

    "TCGA patient identifier",

    "Unique participant-level TCGA identifier used to integrate evidence across datasets.",

    "TCGA source datasets and GDC",

    "Harmonized participant-level identifier.",

    "Patient matching and dataset integration.",

    "Missing identifiers are not permitted.",

    "Unique TCGA participant identifier."
  ),

  definition(

    "GDC_Case_ID",

    "GDC case identifier",

    "Unique case identifier recorded in the Genomic Data Commons inventory.",

    "GDC",

    "Matched using the TCGA participant identifier.",

    "Population linkage and provenance.",

    "Missing indicates unavailable GDC linkage.",

    "GDC case UUID."
  ),

  definition(

    "GDC_Project",

    "Original TCGA project",

    "Original TCGA project assignment recorded by GDC.",

    "GDC",

    "Retained original project annotation.",

    "Population stratification; not a contemporary diagnosis.",

    "Missing indicates unavailable project annotation.",

    "TCGA-GBM or TCGA-LGG."
  ),

  definition(

    "GDC_Disease_Type",

    "GDC disease type",

    "Disease-type annotation recorded in the GDC inventory.",

    "GDC",

    "Retained source annotation.",

    "Population inventory and coverage assessment.",

    "Not Reported or missing does not establish absence of glioma.",

    "Source-defined GDC disease-type categories."
  ),

  definition(

    "Retrieval_Date",

    "GDC retrieval date",

    "Date associated with retrieval of the GDC case inventory.",

    "GDC inventory retrieval workflow",

    "Retained retrieval metadata.",

    "Data provenance.",

    "Missing indicates unavailable retrieval metadata.",

    "Date; original encoding retained."
  ),

  definition(

    "Assessment_Status",

    "Assessment status",

    "Indicates whether the patient underwent the operational GBM classification assessment.",

    "Integrated resource workflow",

    "Derived from patient availability in the assessed population.",

    "Defines assessed and unassessed populations.",

    "Missing requires review; not equivalent to assessed.",

    "Workflow-defined assessment categories."
  ),

  # ----------------------------------------------------------
  # B. CLINICAL AND HISTOLOGICAL EVIDENCE
  # ----------------------------------------------------------

  definition(

    "Age_at_Diagnosis",

    "Age at diagnosis",

    "Patient age at diagnosis as retained in the integrated clinical evidence.",

    "Integrated TCGA clinical annotations",

    "Clinical annotation harmonization.",

    "Adult clinical context and age-related caution rules.",

    "Missing age does not establish adult eligibility.",

    "Numeric age in years."
  ),

  definition(

    "Ceccarelli_Histology",

    "Curated historical histology",

    "Historical histological diagnosis recorded in the Ceccarelli discovery dataset.",

    "Ceccarelli et al. (2016)",

    "Matched and retained curated annotation.",

    "Assessment of historical astrocytic and GBM histological evidence.",

    "Missing indicates no available annotation from this source.",

    "Original curated histological categories."
  ),

  definition(

    "Original_Histological_Grade",

    "Original histological grade",

    "Historical tumour grade retained from the integrated TCGA evidence.",

    "Integrated TCGA histological annotations",

    "Harmonized historical grade annotation.",

    "Histological context and additional diagnostic review.",

    "Missing does not indicate a low-grade tumour.",

    "Recorded historical grade categories."
  ),

  definition(

    "cBioPortal_Cancer_Type",

    "cBioPortal cancer type",

    "Historical cancer-type annotation obtained from cBioPortal.",

    "cBioPortal PanCancer Atlas",

    "Matched to TCGA participant identifier.",

    "Complementary historical diagnostic evidence.",

    "Missing indicates unavailable cBioPortal annotation.",

    "Original cBioPortal categories."
  ),

  # ----------------------------------------------------------
  # C. IDH EVIDENCE
  # ----------------------------------------------------------

  definition(

    "Curated_IDH_Status",

    "Curated IDH status",

    "IDH status recorded in the curated historical glioma dataset.",

    "Ceccarelli et al. (2016)",

    "Curated annotation retained or harmonized.",

    "Primary IDH diagnostic evidence.",

    "Unknown or missing does not establish IDH wildtype.",

    "Source-derived IDH categories."
  ),

  definition(

    "Reported_IDH_Status",

    "Reported IDH status",

    "IDH status represented by the integrated reported IDH evidence.",

    "Integrated molecular evidence workflow",

    "Reported annotations and mutation evidence reconciled.",

    "Complementary IDH evidence assessment.",

    "Missing or unknown does not establish IDH wildtype.",

    "Workflow-defined IDH evidence categories."
  ),

  definition(

    "Resolved_IDH_Status",

    "Resolved IDH status",

    "Final operational IDH evidence status used during GBM classification.",

    "Integrated IDH evidence and targeted review",

    "Reconciliation of curated, reported and secondary IDH evidence.",

    "Documented wildtype supports principal eligibility; defining mutant status supports exclusion.",

    "Unresolved, pending or unknown evidence is not interpreted as wildtype.",

    "Operational IDH status categories."
  ),

  # ----------------------------------------------------------
  # D. H3 EVIDENCE
  # ----------------------------------------------------------

  definition(

    "Classification_H3_Status",

    "Operational H3 evidence status",

    "Reviewed H3 evidence category used in the operational classification workflow.",

    "cBioPortal sequencing and reviewed H3 mutation evidence",

    "Evaluation of reported H3 variants and primary sequencing participation.",

    "Defining hotspot alterations support exclusion; sequencing-supported absence of reported hotspots supports operational eligibility.",

    "Unknown or insufficient evidence does not establish H3 wildtype.",

    "Workflow-defined H3 evidence categories."
  ),

  definition(

    "Reviewed_H3_Alteration",

    "Reviewed H3 alteration",

    "H3 alteration retained after targeted diagnostic variant review.",

    "Diagnostic H3 mutation review",

    "Review and annotation of reported H3 variants.",

    "Identification of defining H3 hotspots and other variants requiring review.",

    "Missing does not establish absence of all H3 alterations.",

    "Reviewed variant annotations."
  ),

  definition(

    "All_H3_Reported_Variants",

    "All reported H3 variants",

    "Combined representation of H3 variants reported for the patient.",

    "Integrated cBioPortal mutation evidence",

    "Patient-level aggregation of reported H3 variant annotations.",

    "Evidence traceability.",

    "Missing or empty does not demonstrate locus-specific callability.",

    "Text containing reported variant annotations."
  ),

  definition(

    "Primary_Sequencing_Available",

    "Primary sequencing available",

    "Indicator of documented participation in the primary sequencing resource.",

    "cBioPortal sequencing information",

    "Patient-level sequencing availability assessment.",

    "Supports interpretation of reported H3 mutation evidence.",

    "Missing means availability not established; FALSE is not a mutation-negative result.",

    "Logical indicator."
  ),

  definition(

    "H3_Callability_Confirmed",

    "H3 locus-specific callability confirmed",

    "Indicator of whether relevant H3 diagnostic loci have independently confirmed sequencing callability.",

    "Diagnostic evidence review",

    "Assessment of available locus-specific coverage or callability information.",

    "Documents a limitation of operational H3 evidence.",

    "Missing or FALSE does not indicate a defining H3 mutation.",

    "Logical indicator."
  ),

  # ----------------------------------------------------------
  # E. MOLECULAR GBM FEATURES
  # ----------------------------------------------------------

  definition(

    "TERT_Promoter_Status",

    "TERT promoter status",

    "Integrated annotation of TERT promoter mutation evidence.",

    "Integrated TCGA molecular annotations",

    "Reconciliation of available promoter mutation evidence.",

    "Documented qualifying mutation can support molecular GBM classification.",

    "Unknown is not equivalent to documented wildtype.",

    "Workflow-defined mutation evidence categories."
  ),

  definition(

    "EGFR_Amplification_Status",

    "EGFR amplification status",

    "Integrated annotation of qualifying EGFR amplification evidence.",

    "Integrated TCGA copy-number annotations",

    "Reconciliation of EGFR amplification evidence.",

    "Documented qualifying amplification can support molecular GBM classification.",

    "Unknown is not equivalent to documented non-amplification.",

    "Workflow-defined amplification categories."
  ),

  definition(

    "Chr7_10_Curated_Status",

    "Curated chromosome 7/10 status",

    "Curated combined chromosome 7 gain and chromosome 10 loss annotation.",

    "Integrated curated molecular evidence",

    "Retention and harmonization of the available chromosome 7/10 annotation.",

    "Supporting molecular context; unverified annotation alone cannot establish principal eligibility.",

    "Unknown is not a negative result.",

    "Positive, negative or unknown annotation categories."
  ),

  definition(

    "Chr7_10_Method_Verified",

    "Chromosome 7/10 methodology verified",

    "Indicator of whether the curated chromosome 7/10 annotation has verified whole-chromosome methodology.",

    "Targeted molecular evidence review",

    "Evaluation of available methodological provenance.",

    "Determines whether the annotation can be interpreted as independently verified combined whole-chromosome alteration.",

    "FALSE or missing indicates that verification has not been established.",

    "Logical indicator."
  ),

  # ----------------------------------------------------------
  # F. OPERATIONAL CLASSIFICATION
  # ----------------------------------------------------------

  definition(

    "Classification_Histology_Evidence",

    "Classification histological evidence",

    "Operational representation of histological evidence used for GBM classification.",

    "Ceccarelli and cBioPortal historical annotations",

    "Harmonization of compatible histology and historical GBM proxy evidence.",

    "Supports the histological qualification route.",

    "Missing or unresolved does not establish compatible histology.",

    "Workflow-defined histological evidence categories."
  ),

  definition(

    "Supported_Classification_Route",

    "Supported diagnostic route",

    "Evidence route assigned to patients in the supported GBM cohort.",

    "Operational classification workflow",

    "Derived from historical histological proxy and accepted molecular evidence.",

    "Distinguishes histological, molecular and combined qualification routes.",

    "Missing may be structurally expected outside the supported cohort.",

    "Histological, Molecular or Combined; exact codes retained."
  ),

  definition(

    "Observed_Classification_Route",

    "Observed diagnostic evidence route",

    "Observed evidence pattern before considering all supported-classification requirements.",

    "Operational classification workflow",

    "Derived from available histological and molecular diagnostic evidence.",

    "Describes observed evidence without independently establishing eligibility.",

    "Missing indicates no assigned observed route.",

    "Workflow-defined evidence routes."
  ),

  definition(

    "Positive_GBM_Evidence",

    "Positive GBM evidence",

    "Summary of available positive GBM-associated diagnostic evidence.",

    "Integrated diagnostic evidence matrix",

    "Patient-level aggregation of positive evidence annotations.",

    "Supports evidence traceability and classification review.",

    "Missing or empty does not establish absence of GBM.",

    "Text containing evidence annotations."
  ),

  definition(

    "Diagnostic_Evidence_Gaps",

    "Diagnostic evidence gaps",

    "Summary of missing, uncertain or unverified diagnostic evidence.",

    "Operational diagnostic evidence review",

    "Aggregation of recorded evidence limitations.",

    "Identifies uncertainty and interpretation limitations.",

    "An empty field is not independent proof of comprehensive clinical evaluation.",

    "Text describing recorded evidence gaps."
  ),

  definition(

    "Final_Classification",

    "Final operational classification",

    "Frozen GBM-focused classification assigned using the predefined operational rules.",

    "Step 04 classification and final resource freeze",

    "Rule-based classification of available diagnostic evidence.",

    "Primary classification outcome.",

    "Missing classification is not permitted in the final resource.",

    paste(
      "CNS5_GBM_Supported;",
      "CNS5_GBM_Provisional;",
      "Non_GBM;",
      "Unresolved;",
      "Not_Assessed"
    )
  ),

  definition(

    "Final_Classification_Reason",

    "Final classification reason",

    "Recorded primary reason for the assigned final classification.",

    "Operational classification workflow",

    "Derived from the applicable classification decision.",

    "Explains patient-level classification assignment.",

    "Missing requires review; the reason does not necessarily describe all coexisting evidence limitations.",

    "Workflow-defined primary decision reasons."
  ),

  definition(

    "Classification_Evidence_Level",

    "Classification evidence level",

    "Evidence-level annotation associated with the assigned operational classification.",

    "Operational classification workflow",

    "Derived from the implemented classification rules.",

    "Distinguishes levels of evidence supporting the recorded classification.",

    "Missing does not establish low or high confidence.",

    "Workflow-defined evidence levels."
  ),

  definition(

    "Material_Diagnostic_Review",

    "Material diagnostic review",

    "Indicator of a diagnostic issue requiring material review under the operational rules.",

    "Targeted diagnostic review",

    "Derived from relevant diagnostic conflicts or alternative evidence.",

    "Uncertainty assessment and classification review.",

    "Missing indicates that the review indicator is unavailable.",

    "Logical indicator."
  ),

  definition(

    "Methylation_Review_Only",

    "Methylation review flag",

    "Indicator of an alternative methylation-related annotation retained for review without independently changing the principal classification.",

    "Curated methylation annotations and targeted review",

    "Application of the methylation review policy.",

    "Additional diagnostic caution and conservative sensitivity selection.",

    "Missing does not establish absence of alternative methylation evidence.",

    "Logical indicator."
  ),

  # ----------------------------------------------------------
  # G. TECHNICAL VALIDATION
  # ----------------------------------------------------------

  definition(

    "Internal_Validation_Performed",

    "Internal diagnostic validation performed",

    "Indicator of whether the applicable internal diagnostic validation was performed.",

    "Technical validation workflow",

    "Derived from recorded audit participation.",

    "Technical audit traceability.",

    "FALSE or missing does not establish a failed clinical diagnosis.",

    "Logical indicator."
  ),

  definition(

    "Audit_WHO_CNS5_Pass",

    "Operational diagnostic audit pass",

    "Indicator of passing the implemented WHO CNS5-aligned operational evidence audit.",

    "Step 05 diagnostic evidence validation",

    "Patient-level consistency assessment against operational criteria.",

    "Internal diagnostic evidence validation.",

    "Missing may indicate that the audit was not applicable or not performed.",

    "Logical indicator."
  ),

  definition(

    "Audit_Validation_Status",

    "Diagnostic audit status",

    "Recorded result of the applicable internal diagnostic evidence audit.",

    "Step 05 diagnostic evidence validation",

    "Assigned from recorded patient-level audit results.",

    "Distinguishes audit outcomes and review flags.",

    "Missing does not establish audit failure.",

    "Workflow-defined audit categories."
  ),

  # ----------------------------------------------------------
  # H. PREVIOUS STUDY BENCHMARKING
  # ----------------------------------------------------------

  definition(

    "Zakharova_Diagnosis",

    "Zakharova published diagnosis",

    "Patient-level diagnosis as recorded in the Zakharova supplementary classification resource.",

    "Zakharova et al. (2023)",

    "Matched to the TCGA patient identifier.",

    "Cross-study classification comparison.",

    "Missing indicates no matched published diagnosis.",

    "Original published diagnostic categories."
  ),

  definition(

    "Zakharova_Category",

    "Zakharova harmonized category",

    "Harmonized diagnostic category derived from the Zakharova published diagnosis.",

    "Zakharova et al. (2023)",

    "Mapping of published diagnoses to benchmarking categories.",

    "Patient-level benchmarking.",

    "Missing or absent is distinct from a documented alternative diagnosis.",

    "Harmonized benchmarking categories."
  ),

  definition(

    "Mendonca_Diagnosis",

    "de Mendonca published diagnosis",

    "Patient-level diagnosis recorded in the de Mendonca supplementary classification resource.",

    "de Mendonca et al. (2025)",

    "Matched to the TCGA patient identifier.",

    "Cross-study classification comparison.",

    "Missing indicates no matched published diagnosis.",

    "Original published diagnostic categories."
  ),

  definition(

    "Mendonca_Category",

    "de Mendonca harmonized category",

    "Harmonized diagnostic category derived from the de Mendonca published diagnosis.",

    "de Mendonca et al. (2025)",

    "Mapping of published diagnoses to benchmarking categories.",

    "Patient-level benchmarking.",

    "Missing or absent is distinct from a documented alternative diagnosis.",

    "Harmonized benchmarking categories."
  ),

  definition(

    "Benchmark_Agreement",

    "Previous study agreement",

    "Recorded pattern of agreement with the previous classification studies.",

    "Step 05C benchmarking",

    "Comparison of harmonized patient-level classifications.",

    "Cross-study corroboration; not clinical diagnostic accuracy.",

    "Missing indicates that agreement was not assigned.",

    "Workflow-defined agreement categories."
  ),

  definition(

    "Both_Previous_GBM",

    "Both previous studies classified GBM",

    "Indicator that both previous studies assigned the harmonized GBM category.",

    "Zakharova and de Mendonca benchmarking",

    "Logical comparison of both harmonized categories.",

    "Cross-study corroboration.",

    "Missing does not establish disagreement.",

    "Logical indicator."
  ),

  definition(

    "At_Least_One_Previous_GBM",

    "At least one previous study classified GBM",

    "Indicator that at least one previous study assigned the harmonized GBM category.",

    "Zakharova and de Mendonca benchmarking",

    "Logical comparison of both harmonized categories.",

    "Cross-study corroboration.",

    "Missing does not establish that both studies assigned non-GBM.",

    "Logical indicator."
  ),

  # ----------------------------------------------------------
  # I. CONSERVATIVE REVIEW
  # ----------------------------------------------------------

  definition(

    "Update11_Review_Required",

    "Update 11-informed review required",

    "Indicator of additional study-specific diagnostic caution under the implemented Update 11-informed review policy.",

    "Operational sensitivity review",

    "Application of predefined additional review criteria.",

    "Conservative cohort selection.",

    "Missing does not establish that additional review was unnecessary.",

    "Logical indicator."
  ),

  definition(

    "Update11_Review_Reason",

    "Additional review reason",

    "Recorded reason or combination of reasons for additional diagnostic caution.",

    "Operational sensitivity review",

    "Aggregation of applicable study-specific caution flags.",

    "Explains conservative cohort withholding and additional review.",

    "Missing or empty may indicate no recorded review reason.",

    "Workflow-defined review-reason text."
  ),

  # ----------------------------------------------------------
  # J. FROZEN COHORT MEMBERSHIP
  # ----------------------------------------------------------

  definition(

    "Frozen_Principal_GBM",

    "Principal GBM membership",

    "Frozen membership indicator for the supported GBM cohort of 387 patients.",

    "Final resource freeze",

    "Derived from supported operational classification.",

    "Primary recommended GBM research population.",

    "Missing membership is not permitted.",

    "TRUE or FALSE."
  ),

  definition(

    "Frozen_Conservative_GBM",

    "Conservative GBM membership",

    "Frozen membership indicator for the 357-patient conservative subset of the principal GBM cohort.",

    "Final resource freeze",

    "Application of additional study-specific diagnostic caution rules.",

    "Sensitivity analysis and more restrictive patient selection.",

    "Missing membership is not permitted.",

    "TRUE or FALSE."
  ),

  definition(

    "Frozen_Provisional_GBM",

    "Provisional GBM membership",

    "Frozen membership indicator for the provisional GBM category of 127 patients.",

    "Final resource freeze",

    "Derived from provisional operational classification.",

    "Identifies patients requiring additional diagnostic evidence.",

    "Missing membership is not permitted.",

    "TRUE or FALSE."
  ),

  definition(

    "Frozen_Legacy_TCGA_GBM",

    "Legacy TCGA-GBM membership",

    "Frozen membership indicator for the assessed original TCGA-GBM population of 606 patients.",

    "GDC project membership and final resource freeze",

    "Selection of assessed patients from the original TCGA-GBM project.",

    "Historical reference population.",

    "Missing membership is not permitted.",

    "TRUE or FALSE."
  ),

  definition(

    "Frozen_IDH_WT_Legacy_GBM",

    "IDH-wildtype legacy GBM membership",

    "Frozen membership indicator for the 444-patient IDH-wildtype legacy GBM reference population.",

    "Final resource freeze",

    "Legacy cohort selection according to the recorded IDH definition.",

    "Historical reference population.",

    "Missing membership is not permitted.",

    "TRUE or FALSE."
  ),

  definition(

    "Frozen_Expanded_GBM",

    "Expanded GBM membership",

    "Frozen membership indicator for the combined supported and provisional GBM population of 514 patients.",

    "Final resource freeze",

    "Union of supported and provisional GBM memberships.",

    "Exploratory expanded population; not equivalent to supported GBM.",

    "Missing membership is not permitted.",

    "TRUE or FALSE."
  )
)

# ============================================================
# 10. VERIFY PRIMARY VARIABLE DEFINITIONS
# ============================================================

missing_definitions <- setdiff(

  names(primary),

  definitions$Variable
)

extra_definitions <- setdiff(

  definitions$Variable,

  names(primary)
)

print(missing_definitions)

print(extra_definitions)

stopifnot(

  nrow(definitions) == 50,

  !anyDuplicated(definitions$Variable),

  length(missing_definitions) == 0,

  length(extra_definitions) == 0
)

cat(
  "All 50 primary variable names matched.\n"
)

# ============================================================
# 11. PROFILE INDIVIDUAL VARIABLES
# ============================================================

# Unknown annotations are not converted to missing.
#
# Physical NA/blank values are counted separately from
# explicit uncertainty-related text annotations.
#
# Observed categories are not assumed to represent an
# exhaustive list of permissible values.

unknown_tokens <- c(

  "unknown",

  "not reported",

  "not available",

  "not assessed",

  "not_assessed",

  "unresolved",

  "unverified",

  "pending",

  "pending_source_verification",

  "review_required",

  "not applicable",

  "not_applicable"
)

profile_variable <- function(x, variable, dataset) {

  raw_type <- paste(
    class(x),
    collapse = "; "
  )

  if (is.list(x) && !is.data.frame(x)) {

    z <- vapply(

      x,

      function(v) {

        if (length(v) == 0 || all(is.na(v))) {

          NA_character_

        } else {

          paste(
            as.character(v),
            collapse = " | "
          )
        }
      },

      character(1)
    )

  } else {

    z <- as.character(x)
  }

  missing <- is.na(z) |
    trimws(z) == ""

  nonmissing <- z[!missing]

  explicit_uncertainty <- tolower(

    trimws(nonmissing)

  ) %in% unknown_tokens

  distinct_values <- sort(
    unique(nonmissing)
  )

  n_distinct <- length(
    distinct_values
  )

  if (n_distinct <= 30) {

    observed_values <- paste(

      distinct_values,

      collapse = " | "
    )

  } else {

    observed_values <- paste0(

      n_distinct,

      " distinct values; see value-frequency or numeric-summary tables where applicable."
    )
  }

  data.frame(

    Dataset = dataset,

    Variable = variable,

    Stored_Data_Type = raw_type,

    Total_Records = length(z),

    Nonmissing_Records = sum(!missing),

    Missing_Records = sum(missing),

    Missing_Percent = round(

      100 * mean(missing),

      2
    ),

    Explicit_Uncertainty_Token_Records = sum(

      explicit_uncertainty
    ),

    Distinct_Nonmissing_Values = n_distinct,

    Observed_Values = observed_values,

    stringsAsFactors = FALSE
  )
}

profile_dataset <- function(data, dataset) {

  bind_rows(

    lapply(

      names(data),

      function(nm) {

        profile_variable(

          data[[nm]],

          nm,

          dataset
        )
      }
    )
  )
}

# ============================================================
# 12. PROFILE BOTH RESOURCE DATASETS
# ============================================================

primary_profile <- profile_dataset(

  primary,

  "Primary_Patient_Resource"
)

master_profile <- profile_dataset(

  master,

  "Master_Evidence_Resource"
)

# ============================================================
# 13. PRIMARY RESOURCE DATA DICTIONARY
# ============================================================

primary_dictionary <- primary_profile %>%

  left_join(

    definitions,

    by = "Variable"
  ) %>%

  mutate(

    Column_Position = match(

      Variable,

      names(primary)
    ),

    Public_Resource_Field = TRUE
  ) %>%

  select(

    Column_Position,

    Variable,

    Display_Label,

    Definition,

    Stored_Data_Type,

    Evidence_Source,

    Derivation,

    Diagnostic_Role,

    Missing_Value_Interpretation,

    Permissible_Values_Description,

    Observed_Values,

    Total_Records,

    Nonmissing_Records,

    Missing_Records,

    Missing_Percent,

    Explicit_Uncertainty_Token_Records,

    Distinct_Nonmissing_Values,

    Public_Resource_Field,

    Documentation_Status,

    Dataset
  )

# ============================================================
# 14. MASTER VARIABLE GROUPING
# ============================================================

# Grouping is a navigation aid only.
# It is not treated as verified source provenance.

infer_group <- function(variable) {

  case_when(

    grepl(
      "survival|overall_survival|progression|censor|vital|death|follow.up|(^|_)OS(_|$)|(^|_)PFI(_|$)|(^|_)DSS(_|$)",
      variable,
      ignore.case = TRUE
    ) ~

      "Clinical outcome annotation",

    grepl(
      "frozen|cohort|legacy",
      variable,
      ignore.case = TRUE
    ) ~

      "Cohort membership",

    grepl(
      "zakharova|mendonca|benchmark|previous",
      variable,
      ignore.case = TRUE
    ) ~

      "Previous study benchmarking",

    grepl(
      "update11|methylation|review",
      variable,
      ignore.case = TRUE
    ) ~

      "Targeted diagnostic review",

    grepl(
      "audit|validation|qc",
      variable,
      ignore.case = TRUE
    ) ~

      "Technical validation",

    grepl(
      "idh",
      variable,
      ignore.case = TRUE
    ) ~

      "IDH evidence",

    grepl(
      "h3|histone",
      variable,
      ignore.case = TRUE
    ) ~

      "H3 evidence",

    grepl(
      "tert",
      variable,
      ignore.case = TRUE
    ) ~

      "TERT evidence",

    grepl(
      "egfr",
      variable,
      ignore.case = TRUE
    ) ~

      "EGFR evidence",

    grepl(
      "chr7|chr10|7_10|chromosome|copy.number",
      variable,
      ignore.case = TRUE
    ) ~

      "Chromosomal or copy-number evidence",

    grepl(
      "histology|histological|grade|cancer.type",
      variable,
      ignore.case = TRUE
    ) ~

      "Histological evidence",

    grepl(
      "classification|diagnostic|gbm.evidence",
      variable,
      ignore.case = TRUE
    ) ~

      "Operational classification",

    grepl(
      "patient.id|sample.id|case.id|barcode|gdc",
      variable,
      ignore.case = TRUE
    ) ~

      "Identifiers and population metadata",

    grepl(
      "age|gender|sex|clinical",
      variable,
      ignore.case = TRUE
    ) ~

      "Clinical annotation",

    grepl(
      "subtype|g.cimp|expression",
      variable,
      ignore.case = TRUE
    ) ~

      "Other molecular annotation",

    TRUE ~

      "Other evidence or metadata"
  )
}

# ============================================================
# 15. MASTER RESOURCE DATA DICTIONARY
# ============================================================

master_dictionary <- master_profile %>%

  left_join(

    definitions,

    by = "Variable"
  ) %>%

  mutate(

    Column_Position = match(

      Variable,

      names(master)
    ),

    Public_Resource_Field = Variable %in%

      names(primary),

    Suggested_Variable_Group = infer_group(

      Variable
    ),

    Display_Label = ifelse(

      is.na(Display_Label),

      gsub("_", " ", Variable),

      Display_Label
    ),

    Documentation_Status = ifelse(

      is.na(Documentation_Status),

      "Requires source verification",

      Documentation_Status
    ),

    Definition = ifelse(

      is.na(Definition),

      "Pending verification against upstream source or derivation script.",

      Definition
    ),

    Evidence_Source = ifelse(

      is.na(Evidence_Source),

      "Pending verification",

      Evidence_Source
    ),

    Derivation = ifelse(

      is.na(Derivation),

      "Pending verification",

      Derivation
    ),

    Diagnostic_Role = ifelse(

      is.na(Diagnostic_Role),

      "Not yet verified",

      Diagnostic_Role
    ),

    Missing_Value_Interpretation = ifelse(

      is.na(Missing_Value_Interpretation),

      "Missing-value semantics require verification; do not assume negative evidence.",

      Missing_Value_Interpretation
    ),

    Permissible_Values_Description = ifelse(

      is.na(Permissible_Values_Description),

      "Observed values are profiled; permitted-value definitions require verification.",

      Permissible_Values_Description
    )
  ) %>%

  select(

    Column_Position,

    Variable,

    Display_Label,

    Suggested_Variable_Group,

    Definition,

    Stored_Data_Type,

    Evidence_Source,

    Derivation,

    Diagnostic_Role,

    Missing_Value_Interpretation,

    Permissible_Values_Description,

    Observed_Values,

    Total_Records,

    Nonmissing_Records,

    Missing_Records,

    Missing_Percent,

    Explicit_Uncertainty_Token_Records,

    Distinct_Nonmissing_Values,

    Public_Resource_Field,

    Documentation_Status,

    Dataset
  )

# ============================================================
# 16. CATEGORICAL VALUE FREQUENCIES
# ============================================================

# Produce exact observed frequencies for variables
# containing no more than 50 distinct nonmissing values.

value_frequency <- function(

  data,

  dataset,

  max_distinct = 50

) {

  results <- lapply(

    names(data),

    function(nm) {

      x <- data[[nm]]

      if (is.list(x)) {

        return(NULL)
      }

      z <- as.character(x)

      missing <- is.na(z) |
        trimws(z) == ""

      distinct <- unique(

        z[!missing]
      )

      if (length(distinct) > max_distinct) {

        return(NULL)
      }

      # Keep missing values separate from recorded text.

      status <- ifelse(

        missing,

        "Missing_or_blank",

        "Recorded_value"
      )

      z[missing] <- NA_character_

      data.frame(

        Value = z,

        Value_Status = status

      ) %>%

        count(

          Value,

          Value_Status,

          name = "Records"
        ) %>%

        mutate(

          Dataset = dataset,

          Variable = nm,

          Denominator = nrow(data),

          Percentage = round(

            100 * Records / Denominator,

            2
          )
        ) %>%

        select(

          Dataset,

          Variable,

          Value,

          Value_Status,

          Records,

          Denominator,

          Percentage
        )
    }
  )

  bind_rows(results)
}

primary_frequencies <- value_frequency(

  primary,

  "Primary_Patient_Resource"
)

master_frequencies <- value_frequency(

  master,

  "Master_Evidence_Resource"
)

# ============================================================
# 17. NUMERIC VARIABLE SUMMARIES
# ============================================================

numeric_summary <- function(data, dataset) {

  numeric_fields <- names(data)[

    vapply(

      data,

      is.numeric,

      logical(1)
    )
  ]

  bind_rows(

    lapply(

      numeric_fields,

      function(nm) {

        x <- data[[nm]]

        valid <- x[

          !is.na(x) & is.finite(x)
        ]

        data.frame(

          Dataset = dataset,

          Variable = nm,

          Nonmissing_Finite = length(valid),

          Missing = sum(is.na(x)),

          Nonfinite = sum(

            !is.na(x) & !is.finite(x)
          ),

          Minimum = if (

            length(valid) > 0

          ) min(valid) else NA_real_,

          Maximum = if (

            length(valid) > 0

          ) max(valid) else NA_real_,

          Median = if (

            length(valid) > 0

          ) median(valid) else NA_real_,

          Q1 = if (

            length(valid) > 0

          ) unname(

            quantile(valid, 0.25)

          ) else NA_real_,

          Q3 = if (

            length(valid) > 0

          ) unname(

            quantile(valid, 0.75)

          ) else NA_real_
        )
      }
    )
  )
}

primary_numeric <- numeric_summary(

  primary,

  "Primary_Patient_Resource"
)

master_numeric <- numeric_summary(

  master,

  "Master_Evidence_Resource"
)

# ============================================================
# 18. MASTER VARIABLE REVIEW QUEUE
# ============================================================

# These entries have structural profiles but do not yet
# have verified definitions and provenance.

review_queue <- master_dictionary %>%

  filter(

    Documentation_Status ==
      "Requires source verification"
  ) %>%

  mutate(

    Review_Priority = case_when(

      Suggested_Variable_Group %in% c(

        "IDH evidence",

        "H3 evidence",

        "TERT evidence",

        "EGFR evidence",

        "Chromosomal or copy-number evidence",

        "Operational classification",

        "Cohort membership",

        "Targeted diagnostic review"

      ) ~

        "High",

      Suggested_Variable_Group ==
        "Clinical outcome annotation" ~

        "Scope and redistribution review",

      TRUE ~

        "Standard"
    ),

    Verified_Definition = "",

    Verified_Source = "",

    Verified_Derivation = "",

    Verified_Missing_Value_Meaning = "",

    Reviewer_Notes = "",

    Review_Completed = FALSE
  ) %>%

  select(

    Variable,

    Suggested_Variable_Group,

    Review_Priority,

    Stored_Data_Type,

    Observed_Values,

    Missing_Records,

    Missing_Percent,

    Verified_Definition,

    Verified_Source,

    Verified_Derivation,

    Verified_Missing_Value_Meaning,

    Reviewer_Notes,

    Review_Completed
  )

# ============================================================
# 19. DOCUMENTATION COMPLETENESS SUMMARY
# ============================================================

documentation_summary <- bind_rows(

  primary_dictionary,

  master_dictionary

) %>%

  group_by(

    Dataset,

    Documentation_Status
  ) %>%

  summarise(

    Variables = n(),

    .groups = "drop"
  ) %>%

  group_by(Dataset) %>%

  mutate(

    Dataset_Variables = sum(Variables),

    Percentage = round(

      100 * Variables / Dataset_Variables,

      2
    )
  ) %>%

  ungroup()

# ============================================================
# 20. MASTER VARIABLE GROUP SUMMARY
# ============================================================

group_summary <- master_dictionary %>%

  count(

    Suggested_Variable_Group,

    Documentation_Status,

    name = "Variables"
  ) %>%

  arrange(

    Suggested_Variable_Group,

    Documentation_Status
  )

# ============================================================
# 21. MISSINGNESS SUMMARY
# ============================================================

missingness_summary <- bind_rows(

  primary_profile,

  master_profile

) %>%

  mutate(

    Missingness_Category = case_when(

      Missing_Percent == 0 ~

        "Complete",

      Missing_Percent < 25 ~

        "Greater than 0% to less than 25%",

      Missing_Percent < 50 ~

        "25% to less than 50%",

      Missing_Percent < 75 ~

        "50% to less than 75%",

      Missing_Percent < 100 ~

        "75% to less than 100%",

      TRUE ~

        "Entirely missing"
    )
  ) %>%

  count(

    Dataset,

    Missingness_Category,

    name = "Variables"
  )

# ============================================================
# 22. CLASSIFICATION VALUE DEFINITIONS
# ============================================================

classification_codebook <- data.frame(

  Code = c(

    "CNS5_GBM_Supported",

    "CNS5_GBM_Provisional",

    "Non_GBM",

    "Unresolved",

    "Not_Assessed"
  ),

  Definition = c(

    paste(

      "Retrospectively supported GBM under",

      "the predefined operational criteria."
    ),

    paste(

      "Potential GBM requiring additional",

      "verification or diagnostic evidence."
    ),

    paste(

      "Patient excluded from the GBM category",

      "by the applicable operational rules."
    ),

    paste(

      "Available evidence insufficient or conflicting",

      "for reliable assignment to the supported or",

      "provisional GBM categories."
    ),

    paste(

      "Registered GDC patient outside the",

      "assessed population."
    )
  )
)

classification_codebook$Patients <- vapply(

  classification_codebook$Code,

  function(code) {

    sum(

      primary$Final_Classification == code,

      na.rm = TRUE
    )
  },

  integer(1)
)

# ============================================================
# 23. MISSING VALUE AND UNCERTAINTY CODEBOOK
# ============================================================

missing_codebook <- data.frame(

  Annotation = c(

    "NA or empty cell",

    "Unknown",

    "Not Reported",

    "Unverified",

    "Pending verification",

    "Review required",

    "Not assessed",

    "FALSE",

    "Documented negative annotation",

    "No reported defining H3 hotspot",

    "No documented positive evidence",

    "Not applicable"
  ),

  Interpretation = c(

    "No stored value or blank annotation; context determines whether the field is applicable.",

    "Evidence status is not established; not equivalent to negative.",

    "Information not reported by the applicable source.",

    "An annotation exists but its required provenance or methodology is not verified.",

    "Further source-level verification is required.",

    "A diagnostic or evidential concern remains flagged for review.",

    "Applicable classification or assessment was not performed.",

    "Boolean indicator is false; interpretation depends on the specific variable.",

    "Source or workflow documents a negative result; distinct from unknown evidence.",

    "No defining hotspot is recorded in the reviewed evidence; does not establish locus-specific callability.",

    "Positive evidence is not documented; may reflect negative, missing or incomplete evidence.",

    "The variable does not apply to the relevant patient or assessment."
  )
)

# ============================================================
# 24. RESOURCE USAGE NOTES
# ============================================================

usage_notes <- data.frame(

  Topic = c(

    "Primary research resource",

    "Detailed master evidence",

    "Principal GBM cohort",

    "Conservative GBM subset",

    "Provisional GBM",

    "Expanded GBM population",

    "Original TCGA project",

    "Historical histological proxy",

    "IDH evidence",

    "H3 evidence",

    "Chromosome 7/10 evidence",

    "Previous study agreement",

    "Clinical outcome fields",

    "Observed values",

    "Documentation status",

    "Redistribution review"
  ),

  Guidance = c(

    "Use the 50-variable primary resource for routine patient selection and classification interpretation.",

    "Use the 295-variable master resource for evidence traceability; additional source-level documentation is required before public release.",

    "The principal 387-patient cohort is the main supported GBM research population.",

    "The 357-patient conservative subset applies additional study-specific diagnostic caution rules.",

    "The 127 provisional patients are not equivalent to supported GBM.",

    "The expanded 514-patient population includes provisional cases and requires explicit qualification.",

    "Original project membership is retained for provenance and is not a contemporary diagnosis.",

    "Historical GBM histology is a proxy; individual necrosis and microvascular proliferation were not independently confirmed for all cases.",

    "G-CIMP and transcriptional subtype are not used to infer IDH wildtype.",

    "Sequencing participation does not establish H3 hotspot locus-specific callability.",

    "Unverified curated chromosome 7/10 annotation cannot independently qualify a supported GBM patient.",

    "Benchmarking measures classification overlap, not independent clinical diagnostic accuracy; de Mendonca also contributed secondary IDH evidence.",

    "Existing outcome fields are documented for provenance only; survival analysis is outside the Data Descriptor scope.",

    "Observed values describe this frozen dataset and are not necessarily an exhaustive list of valid future values.",

    "Defined indicates an explicit project-based definition; master-only fields requiring source verification are identified separately.",

    "Review source licenses, redistribution permissions and variable relevance before depositing the complete master evidence resource."
  )
)

# ============================================================
# 25. INPUT SOURCE MANIFEST
# ============================================================

input_manifest <- data.frame(

  Resource = names(input_files),

  Original_Path = unname(input_files),

  SHA256 = unname(
    input_hashes_before
  ),

  Bytes = file.info(

    local_files

  )$size
)

# ============================================================
# 26. DICTIONARY QUALITY CONTROL
# ============================================================

dictionary_qc <- data.frame(

  Check = character(),

  Observed = character(),

  Expected = character(),

  Status = character()
)

add_check <- function(check, observed, expected) {

  status <- if (

    identical(

      as.character(observed),

      as.character(expected)
    )

  ) "PASS" else "FAIL"

  dictionary_qc <<- bind_rows(

    dictionary_qc,

    data.frame(

      Check = check,

      Observed = as.character(observed),

      Expected = as.character(expected),

      Status = status
    )
  )
}

add_check(

  "Primary resource patient count",

  nrow(primary),

  1133
)

add_check(

  "Master resource patient count",

  nrow(master),

  1133
)

add_check(

  "Primary dictionary variable count",

  nrow(primary_dictionary),

  50
)

add_check(

  "Master dictionary variable count",

  nrow(master_dictionary),

  295
)

add_check(

  "Duplicate primary dictionary variables",

  anyDuplicated(primary_dictionary$Variable),

  0
)

add_check(

  "Duplicate master dictionary variables",

  anyDuplicated(master_dictionary$Variable),

  0
)

add_check(

  "Primary dictionary column order",

  identical(

    primary_dictionary$Variable,

    names(primary)
  ),

  TRUE
)

add_check(

  "Master dictionary column order",

  identical(

    master_dictionary$Variable,

    names(master)
  ),

  TRUE
)

add_check(

  "Primary fields without explicit definitions",

  sum(

    primary_dictionary$Documentation_Status !=

      "Defined"
  ),

  0
)

add_check(

  "Primary variables shared with master",

  sum(master_dictionary$Public_Resource_Field),

  50
)

add_check(

  "Primary missingness reconciliation failures",

  sum(

    primary_dictionary$Nonmissing_Records +

      primary_dictionary$Missing_Records !=

      primary_dictionary$Total_Records
  ),

  0
)

add_check(

  "Master missingness reconciliation failures",

  sum(

    master_dictionary$Nonmissing_Records +

      master_dictionary$Missing_Records !=

      master_dictionary$Total_Records
  ),

  0
)

add_check(

  "Classification codebook patient count",

  sum(classification_codebook$Patients),

  1133
)

add_check(

  "Supported GBM patients",

  sum(

    primary$Final_Classification ==
      "CNS5_GBM_Supported",

    na.rm = TRUE
  ),

  387
)

add_check(

  "Conservative GBM patients",

  sum(

    primary$Frozen_Conservative_GBM == TRUE,

    na.rm = TRUE
  ),

  357
)

add_check(

  "Provisional GBM patients",

  sum(

    primary$Final_Classification ==
      "CNS5_GBM_Provisional",

    na.rm = TRUE
  ),

  127
)

add_check(

  "Master review queue completeness",

  nrow(review_queue),

  sum(

    master_dictionary$Documentation_Status ==

      "Requires source verification"
  )
)

add_check(

  "Master variables with missing documentation status",

  sum(

    is.na(master_dictionary$Documentation_Status)
  ),

  0
)

# Verify categorical frequency totals.

frequency_qc <- bind_rows(

  primary_frequencies,

  master_frequencies

) %>%

  group_by(

    Dataset,

    Variable
  ) %>%

  summarise(

    Records = sum(Records),

    Expected = first(Denominator),

    .groups = "drop"
  )

add_check(

  "Categorical frequency reconciliation failures",

  sum(

    frequency_qc$Records !=

      frequency_qc$Expected
  ),

  0
)

# ============================================================
# 27. VERIFY ORIGINAL RESOURCE FILE INTEGRITY
# ============================================================

# Recopy original files after dictionary processing.
# Compare the new local copies with initial checksums.

verification_dir <- tempfile(

  "GBM_CNS5_Dictionary_Verify_"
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

input_hashes_after <- vapply(

  verification_files,

  function(path) {

    digest::digest(

      object = path,

      algo = "sha256",

      serialize = FALSE,

      file = TRUE
    )
  },

  character(1)
)

integrity_check <- data.frame(

  Resource = names(input_files),

  SHA256_Before = unname(
    input_hashes_before
  ),

  SHA256_After = unname(
    input_hashes_after
  ),

  Unchanged = unname(

    input_hashes_before ==

      input_hashes_after
  )
)

add_check(

  "Original input resources changed",

  sum(!integrity_check$Unchanged),

  0
)

# ============================================================
# 28. SAVE QC RESULTS
# ============================================================

failed_checks <- dictionary_qc %>%

  filter(Status != "PASS")

write.csv(

  dictionary_qc,

  file.path(

    qc_dir,

    "09A_Data_Dictionary_QC.csv"
  ),

  row.names = FALSE
)

write.csv(

  failed_checks,

  file.path(

    qc_dir,

    "09A_Failed_Checks.csv"
  ),

  row.names = FALSE
)

print(dictionary_qc)

if (nrow(failed_checks) > 0) {

  print(failed_checks)

  stop(

    "Data dictionary QC failed. Review the failed checks."
  )
}

# ============================================================
# 29. ASSEMBLE DOCUMENTATION TABLES
# ============================================================

dictionary_tables <- list(

  Documentation_Summary = documentation_summary,

  Primary_Dictionary = primary_dictionary,

  Master_Dictionary = master_dictionary,

  Master_Review_Queue = review_queue,

  Master_Variable_Groups = group_summary,

  Missingness_Summary = missingness_summary,

  Primary_Value_Frequencies = primary_frequencies,

  Master_Value_Frequencies = master_frequencies,

  Primary_Numeric_Summary = primary_numeric,

  Master_Numeric_Summary = master_numeric,

  Classification_Codebook = classification_codebook,

  Missing_Value_Codebook = missing_codebook,

  Cohort_Definitions = cohort_definitions,

  Classification_Rules = rules,

  Usage_Notes = usage_notes,

  Data_Sources = source_manifest,

  Input_File_Manifest = input_manifest,

  Original_File_Integrity = integrity_check,

  Previous_Variable_Inventory = audit_inventory,

  Limitations = limitations,

  Dictionary_QC = dictionary_qc,

  Failed_Checks = failed_checks
)

# ============================================================
# 30. EXCEL WORKBOOK STYLES
# ============================================================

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

review_style <- createStyle(

  fgFill = "#FFF2CC",

  fontColour = "#805600"
)

defined_style <- createStyle(

  fgFill = "#E2F0D9",

  fontColour = "#375623"
)

# ============================================================
# 31. WORKBOOK EXPORT HELPER
# ============================================================

write_dictionary_workbook <- function(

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

      heights = 35
    )

    if (nrow(tab) > 0) {

      addStyle(

        wb,

        nm,

        body_style,

        rows = seq.int(

          2,

          nrow(tab) + 1
        ),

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

        values <- values[

          !is.na(values)
        ]

        min(

          65,

          max(

            14,

            nchar(values) + 3
          )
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

    if (

      nm %in% c(

        "Primary_Dictionary",

        "Master_Dictionary",

        "Master_Review_Queue"
      )

    ) {

      if (nrow(tab) > 0) {

        setRowHeights(

          wb,

          nm,

          rows = seq.int(

            2,

            nrow(tab) + 1
          ),

          heights = 78
        )
      }
    }

    if (

      "Documentation_Status" %in%

      names(tab)

    ) {

      status_col <- match(

        "Documentation_Status",

        names(tab)
      )

      pending_rows <- which(

        tab$Documentation_Status ==

          "Requires source verification"
      )

      defined_rows <- which(

        tab$Documentation_Status ==

          "Defined"
      )

      if (length(pending_rows) > 0) {

        addStyle(

          wb,

          nm,

          review_style,

          rows = pending_rows + 1,

          cols = status_col,

          stack = TRUE
        )
      }

      if (length(defined_rows) > 0) {

        addStyle(

          wb,

          nm,

          defined_style,

          rows = defined_rows + 1,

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

# ============================================================
# 32. EXPORT COMPLETE DATA DICTIONARY WORKBOOK
# ============================================================

dictionary_workbook <- file.path(

  output_dir,

  "09A_GBM_CNS5_Data_Dictionary.xlsx"
)

write_dictionary_workbook(

  dictionary_tables,

  dictionary_workbook
)

# ============================================================
# 33. EXPORT SEPARATE PRIMARY DATA DICTIONARY
# ============================================================

primary_workbook <- file.path(

  output_dir,

  "GBM_CNS5_Primary_Data_Dictionary.xlsx"
)

write_dictionary_workbook(

  list(

    Primary_Dictionary = primary_dictionary,

    Classification_Codebook = classification_codebook,

    Missing_Value_Codebook = missing_codebook,

    Value_Frequencies = primary_frequencies,

    Numeric_Summary = primary_numeric,

    Cohort_Definitions = cohort_definitions,

    Usage_Notes = usage_notes,

    Limitations = limitations
  ),

  primary_workbook
)

# ============================================================
# 34. EXPORT MASTER REVIEW WORKBOOK
# ============================================================

review_workbook <- file.path(

  output_dir,

  "GBM_CNS5_Master_Dictionary_Review.xlsx"
)

write_dictionary_workbook(

  list(

    Documentation_Summary = documentation_summary,

    Master_Review_Queue = review_queue,

    Master_Variable_Groups = group_summary
  ),

  review_workbook
)

# ============================================================
# 35. EXPORT MACHINE-READABLE DICTIONARIES
# ============================================================

for (nm in names(dictionary_tables)) {

  write.csv(

    dictionary_tables[[nm]],

    file.path(

      output_dir,

      paste0(nm, ".csv")
    ),

    row.names = FALSE,

    na = "",

    fileEncoding = "UTF-8"
  )
}

write.csv(

  primary_dictionary,

  file.path(

    output_dir,

    "GBM_CNS5_Primary_Data_Dictionary.csv"
  ),

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

write.csv(

  master_dictionary,

  file.path(

    output_dir,

    "GBM_CNS5_Master_Data_Dictionary.csv"
  ),

  row.names = FALSE,

  na = "",

  fileEncoding = "UTF-8"
)

# ============================================================
# 36. SAVE RDS DOCUMENTATION OBJECTS
# ============================================================

saveRDS(

  dictionary_tables,

  file.path(

    output_dir,

    "09A_Data_Dictionary_Objects.rds"
  )
)

# ============================================================
# 37. SESSION INFORMATION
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
# 38. VERIFY DOCUMENTATION EXPORTS
# ============================================================

output_files <- c(

  dictionary_workbook,

  primary_workbook,

  review_workbook,

  file.path(

    output_dir,

    "GBM_CNS5_Primary_Data_Dictionary.csv"
  ),

  file.path(

    output_dir,

    "GBM_CNS5_Master_Data_Dictionary.csv"
  )
)

stopifnot(

  all(file.exists(output_files)),

  all(file.info(output_files)$size > 0)
)

# ============================================================
# 39. DOCUMENTATION STATUS
# ============================================================

primary_defined <- sum(

  primary_dictionary$Documentation_Status ==

    "Defined"
)

master_defined <- sum(

  master_dictionary$Documentation_Status ==

    "Defined"
)

master_pending <- sum(

  master_dictionary$Documentation_Status ==

    "Requires source verification"
)

# ============================================================
# 40. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat("      GBM-CNS5 DATA DICTIONARY\n")

cat("============================================\n")

cat("\nPRIMARY PATIENT RESOURCE\n")

cat(

  "Patients:",

  nrow(primary),

  "\n"
)

cat(

  "Variables:",

  ncol(primary),

  "\n"
)

cat(

  "Variables profiled:",

  nrow(primary_dictionary),

  "\n"
)

cat(

  "Variables with explicit definitions:",

  primary_defined,

  "\n"
)

cat("\nMASTER EVIDENCE RESOURCE\n")

cat(

  "Patients:",

  nrow(master),

  "\n"
)

cat(

  "Variables:",

  ncol(master),

  "\n"
)

cat(

  "Variables profiled:",

  nrow(master_dictionary),

  "\n"
)

cat(

  "Variables with explicit definitions:",

  master_defined,

  "\n"
)

cat(

  "Variables requiring source verification:",

  master_pending,

  "\n"
)

cat("\nQUALITY CONTROL\n")

cat(

  "Total checks:",

  nrow(dictionary_qc),

  "\n"
)

cat(

  "Passed checks:",

  sum(dictionary_qc$Status == "PASS"),

  "\n"
)

cat(

  "Failed checks:",

  nrow(failed_checks),

  "\n"
)

cat("\nORIGINAL RESOURCE INTEGRITY\n")

cat(

  "Original input files unchanged:",

  sum(integrity_check$Unchanged),

  "/",

  nrow(integrity_check),

  "\n"
)

cat("\nOUTPUT WORKBOOKS\n")

cat(dictionary_workbook, "\n")

cat(primary_workbook, "\n")

cat(review_workbook, "\n")

cat("\nDOCUMENTATION STATUS\n")

cat(

  "Primary resource: explicit draft definitions",

  "and structural profiling completed.\n"
)

if (master_pending > 0) {

  cat(

    "Master resource: structural profiling complete;",

    "source-level documentation review pending.\n"
  )

} else {

  cat(

    "Master resource: all variables have explicit",

    "definitions available for review.\n"
  )
}

cat("\nNo patient reclassification performed.\n")

cat("No survival analysis performed.\n")

cat("Original frozen resources unchanged.\n")

cat("\nDATA DICTIONARY GENERATION: COMPLETE\n")

cat("============================================\n")

# Open output folder.

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(output_dir)
  )
}
