
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 08A_Final_Data_Resource_Audit.R
#
# PURPOSE:
# Final technical validation of the WHO CNS5-aligned
# TCGA glioblastoma patient resource.
#
# PUBLICATION TYPE:
# Data Descriptor
#
# SCOPE:
# Population integrity
# Diagnostic evidence consistency
# Frozen cohort membership
# Previous study benchmarking
# Resource export integrity
# Missingness and data documentation
#
# No survival or biological analysis.
# No diagnostic classification changes.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(tidyr)
library(openxlsx)
library(digest)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

resource_dir <- "09_Final_Resource"

output_dir <- "05_Validation/Final_Resource_Audit"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

files <- c(

  Workbook = file.path(
    resource_dir,
    "GBM_CNS5_Final_Resource.xlsx"
  ),

  Patient_CSV = file.path(
    resource_dir,
    "GBM_CNS5_Final_Patient_Resource.csv"
  ),

  Master_CSV = file.path(
    resource_dir,
    "GBM_CNS5_Final_Master_Evidence.csv"
  ),

  Master_RDS = file.path(
    resource_dir,
    "GBM_CNS5_Final_Master_Evidence.rds"
  ),

  Freeze_Record = file.path(
    resource_dir,
    "GBM_CNS5_Freeze_Record.rds"
  ),

  Principal_CSV = file.path(
    resource_dir,
    "GBM_CNS5_Principal.csv"
  ),

  Principal_RDS = file.path(
    resource_dir,
    "GBM_CNS5_Principal.rds"
  ),

  Conservative_CSV = file.path(
    resource_dir,
    "GBM_CNS5_Conservative.csv"
  ),

  Conservative_RDS = file.path(
    resource_dir,
    "GBM_CNS5_Conservative.rds"
  )
)

file_inventory <- data.frame(
  Resource = names(files),
  Path = unname(files),
  Exists = file.exists(files),
  stringsAsFactors = FALSE
)

print(file_inventory)

if (!all(file_inventory$Exists)) {
  stop(
    "Missing required resource files. ",
    "Review the file inventory above."
  )
}

# ============================================================
# 2. LOAD FROZEN RESOURCE
# ============================================================

# Create local copies of all resource files
original_files <- files

local_resource_dir <- tempfile("GBM_CNS5_Audit_")
dir.create(local_resource_dir, recursive = TRUE)

local_files <- file.path(
  local_resource_dir,
  basename(original_files)
)

names(local_files) <- names(original_files)

copied <- file.copy(
  original_files,
  local_files,
  overwrite = TRUE
)

stopifnot(all(copied))
stopifnot(all(file.exists(local_files)))

files <- local_files

local_workbook <- files[["Workbook"]]

file_inventory$Original_Path <- file_inventory$Path
file_inventory$Path <- unname(local_files)

cat("All nine resource files copied locally.\n")

print(file_inventory)


local_workbook <- tempfile(fileext = ".xlsx")
stopifnot(file.copy(files[["Workbook"]],
  local_workbook, overwrite = TRUE))


master <- readRDS(
  files[["Master_RDS"]]
)

freeze <- readRDS(
  files[["Freeze_Record"]]
)

resource <- read.xlsx(
  local_workbook,
  sheet = "Complete_Patient_Resource"
)

read_resource_csv <- function(path) {

  read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = c("", "NA"),
    colClasses = "character"
  )
}

patient_csv <- read_resource_csv(
  files[["Patient_CSV"]]
)

master_csv <- read_resource_csv(
  files[["Master_CSV"]]
)

principal_csv <- read_resource_csv(
  files[["Principal_CSV"]]
)

conservative_csv <- read_resource_csv(
  files[["Conservative_CSV"]]
)

principal_rds <- readRDS(
  files[["Principal_RDS"]]
)

conservative_rds <- readRDS(
  files[["Conservative_RDS"]]
)

# ============================================================
# 3. AUDIT FUNCTIONS
# ============================================================

checks <- list()

add_check <- function(
    category,
    test,
    observed,
    expected,
    pass,
    severity = "Critical"
) {

  checks[[length(checks) + 1]] <<-
    data.frame(

      Category = category,

      Test = test,

      Observed = paste(
        observed,
        collapse = "; "
      ),

      Expected = paste(
        expected,
        collapse = "; "
      ),

      Status = if (
        isTRUE(pass)
      ) "PASS" else "FAIL",

      Severity = severity,

      stringsAsFactors = FALSE
    )
}

check_count <- function(
    category,
    test,
    observed,
    expected
) {

  add_check(
    category,
    test,
    observed,
    expected,
    identical(
      as.numeric(observed),
      as.numeric(expected)
    )
  )
}

check_true <- function(
    category,
    test,
    condition
) {

  add_check(
    category,
    test,
    isTRUE(condition),
    TRUE,
    isTRUE(condition)
  )
}

is_true <- function(x) {

  toupper(
    trimws(as.character(x))
  ) %in% c("TRUE", "T", "1")
}

is_false <- function(x) {

  toupper(
    trimws(as.character(x))
  ) %in% c("FALSE", "F", "0")
}

is_missing <- function(x) {

  is.na(x) |
    trimws(as.character(x)) == ""
}

hash_ids <- function(ids) {

  digest(

    paste(
      sort(unique(as.character(ids))),
      collapse = "\n"
    ),

    algo = "sha256",

    serialize = FALSE
  )
}

same_ids <- function(x, y) {

  !anyDuplicated(x) &&
    !anyDuplicated(y) &&
    !anyNA(x) &&
    !anyNA(y) &&
    setequal(x, y)
}

# ============================================================
# 4. REQUIRED RESOURCE VARIABLES
# ============================================================

required <- c(

  "Patient_ID",
  "GDC_Case_ID",
  "GDC_Project",
  "GDC_Disease_Type",
  "Assessment_Status",
  "Age_at_Diagnosis",
  "Curated_IDH_Status",
  "Resolved_IDH_Status",
  "Classification_H3_Status",
  "Primary_Sequencing_Available",
  "H3_Callability_Confirmed",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Chr7_10_Method_Verified",
  "Classification_Histology_Evidence",
  "Supported_Classification_Route",
  "Diagnostic_Evidence_Gaps",
  "Final_Classification",
  "Final_Classification_Reason",
  "Material_Diagnostic_Review",
  "Methylation_Review_Only",
  "Internal_Validation_Performed",
  "Audit_WHO_CNS5_Pass",
  "Zakharova_Category",
  "Mendonca_Category",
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

missing_master <- setdiff(
  required,
  names(master)
)

missing_resource <- setdiff(
  required,
  names(resource)
)

if (
  length(missing_master) > 0 ||
  length(missing_resource) > 0
) {

  print(missing_master)
  print(missing_resource)

  stop("Required diagnostic variables are missing.")
}

check_true(
  "Structure",
  "Required master variables present",
  length(missing_master) == 0
)

check_true(
  "Structure",
  "Required public resource variables present",
  length(missing_resource) == 0
)

check_count(
  "Structure",
  "Public resource variable count",
  ncol(resource),
  50
)

# ============================================================
# 5. PATIENT POPULATION INTEGRITY
# ============================================================

check_count(
  "Population",
  "Total patient records",
  nrow(master),
  1133
)

check_count(
  "Population",
  "Unique patient identifiers",
  length(unique(master$Patient_ID)),
  1133
)

check_count(
  "Population",
  "Duplicate patient identifiers",
  sum(duplicated(master$Patient_ID)),
  0
)

check_count(
  "Population",
  "Missing patient identifiers",
  sum(is_missing(master$Patient_ID)),
  0
)

check_count(
  "Population",
  "Invalid TCGA patient identifier format",
  sum(
    !grepl(
      "^TCGA-[A-Z0-9]{2}-[A-Z0-9]{4}$",
      master$Patient_ID
    )
  ),
  0
)

check_count(
  "Population",
  "Missing GDC case identifiers",
  sum(is_missing(master$GDC_Case_ID)),
  0
)

check_count(
  "Population",
  "Duplicate GDC case identifiers",
  sum(duplicated(master$GDC_Case_ID)),
  0
)

check_count(
  "Population",
  "TCGA-GBM inventory",
  sum(master$GDC_Project == "TCGA-GBM"),
  617
)

check_count(
  "Population",
  "TCGA-LGG inventory",
  sum(master$GDC_Project == "TCGA-LGG"),
  516
)

check_count(
  "Population",
  "Assessed patients",
  sum(master$Assessment_Status == "Assessed"),
  1122
)

check_count(
  "Population",
  "Unassessed patients",
  sum(master$Assessment_Status == "Not_Assessed"),
  11
)

check_true(
  "Population",
  "Assessed patients match reported glioma inventory",
  all(
    master$GDC_Disease_Type[
      master$Assessment_Status == "Assessed"
    ] == "Gliomas"
  )
)

population_coverage <- master %>%
  group_by(GDC_Project) %>%
  summarise(

    Registered = n(),

    Assessed = sum(
      Assessment_Status == "Assessed"
    ),

    Not_Assessed = sum(
      Assessment_Status == "Not_Assessed"
    ),

    Coverage_Percent = round(
      100 * Assessed / Registered,
      2
    ),

    .groups = "drop"
  )

population_coverage <- bind_rows(

  population_coverage,

  data.frame(
    GDC_Project = "Total",
    Registered = nrow(master),
    Assessed = sum(
      master$Assessment_Status == "Assessed"
    ),
    Not_Assessed = sum(
      master$Assessment_Status == "Not_Assessed"
    ),
    Coverage_Percent = round(
      100 * sum(
        master$Assessment_Status == "Assessed"
      ) / nrow(master),
      2
    )
  )
)

# ============================================================
# 6. CLASSIFICATION CATEGORY INTEGRITY
# ============================================================

expected_classes <- c(

  CNS5_GBM_Supported = 387,

  CNS5_GBM_Provisional = 127,

  Non_GBM = 462,

  Unresolved = 146,

  Not_Assessed = 11
)

check_count(
  "Classification",
  "Missing final classification",
  sum(is_missing(master$Final_Classification)),
  0
)

check_count(
  "Classification",
  "Unexpected classification categories",
  sum(
    !master$Final_Classification %in%
      names(expected_classes)
  ),
  0
)

for (nm in names(expected_classes)) {

  check_count(
    "Classification",
    nm,
    sum(
      master$Final_Classification == nm,
      na.rm = TRUE
    ),
    expected_classes[[nm]]
  )
}

classification_total <- master %>%
  count(
    Final_Classification,
    name = "Patients"
  ) %>%
  mutate(
    Percentage_of_GDC = round(
      100 * Patients / nrow(master),
      2
    )
  )

classification_by_project <- master %>%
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

# ============================================================
# 7. RECONSTRUCT ALL FROZEN COHORTS
# ============================================================

principal <- is_true(
  master$Frozen_Principal_GBM
)

conservative <- is_true(
  master$Frozen_Conservative_GBM
)

provisional <- is_true(
  master$Frozen_Provisional_GBM
)

legacy <- is_true(
  master$Frozen_Legacy_TCGA_GBM
)

idh_legacy <- is_true(
  master$Frozen_IDH_WT_Legacy_GBM
)

expanded <- is_true(
  master$Frozen_Expanded_GBM
)

non_gbm <- master$Final_Classification %in%
  "Non_GBM"

unresolved <- master$Final_Classification %in%
  "Unresolved"

not_assessed <- master$Final_Classification %in%
  "Not_Assessed"

recovered <- principal &
  master$GDC_Project == "TCGA-LGG"

cohort_flags <- list(

  GBM_CNS5_Principal = principal,

  GBM_CNS5_Conservative = conservative,

  GBM_CNS5_Provisional = provisional,

  Non_GBM = non_gbm,

  Unresolved = unresolved,

  Not_Assessed = not_assessed,

  Legacy_TCGA_GBM = legacy,

  IDH_WT_Legacy_GBM = idh_legacy,

  GBM_CNS5_Expanded = expanded,

  Recovered_LGG = recovered
)

expected_cohorts <- c(

  GBM_CNS5_Principal = 387,

  GBM_CNS5_Conservative = 357,

  GBM_CNS5_Provisional = 127,

  Non_GBM = 462,

  Unresolved = 146,

  Not_Assessed = 11,

  Legacy_TCGA_GBM = 606,

  IDH_WT_Legacy_GBM = 444,

  GBM_CNS5_Expanded = 514,

  Recovered_LGG = 48
)

check_true(
  "Membership",
  "Principal classification consistency",
  identical(
    principal,
    master$Final_Classification %in%
      "CNS5_GBM_Supported"
  )
)

check_true(
  "Membership",
  "Provisional classification consistency",
  identical(
    provisional,
    master$Final_Classification %in%
      "CNS5_GBM_Provisional"
  )
)

check_true(
  "Membership",
  "Expanded cohort is principal plus provisional",
  identical(
    expanded,
    principal | provisional
  )
)

check_true(
  "Membership",
  "Conservative cohort nested within principal",
  all(!conservative | principal)
)

check_true(
  "Membership",
  "Principal and provisional are mutually exclusive",
  !any(principal & provisional)
)

check_true(
  "Membership",
  "Legacy cohort matches assessed TCGA-GBM",
  identical(
    legacy,
    master$GDC_Project == "TCGA-GBM" &
      master$Assessment_Status == "Assessed"
  )
)

check_true(
  "Membership",
  "IDH-WT legacy comparator correctly defined",
  identical(
    idh_legacy,
    legacy &
      master$Curated_IDH_Status %in% "Wildtype"
  )
)

check_true(
  "Membership",
  "Unassessed cases excluded from GBM cohorts",
  !any(
    not_assessed &
      (principal | provisional | expanded)
  )
)

for (nm in names(cohort_flags)) {

  check_count(
    "Membership",
    nm,
    sum(cohort_flags[[nm]]),
    expected_cohorts[[nm]]
  )
}

cohort_summary <- bind_rows(

  lapply(

    names(cohort_flags),

    function(nm) {

      z <- master[
        cohort_flags[[nm]],
        ,
        drop = FALSE
      ]

      data.frame(
        Cohort = nm,
        Total = nrow(z),
        TCGA_GBM = sum(
          z$GDC_Project == "TCGA-GBM"
        ),
        TCGA_LGG = sum(
          z$GDC_Project == "TCGA-LGG"
        )
      )
    }
  )
)

# ============================================================
# 8. VERIFY ALL TEN MEMBERSHIP HASHES
# ============================================================

membership_hashes <- bind_rows(

  lapply(

    names(cohort_flags),

    function(nm) {

      ids <- master$Patient_ID[
        cohort_flags[[nm]]
      ]

      observed <- hash_ids(ids)

      recorded <- freeze$Membership_Hashes$SHA256[
        freeze$Membership_Hashes$Cohort == nm
      ]

      match_status <-
        length(recorded) == 1 &&
        identical(observed, recorded)

      data.frame(

        Cohort = nm,

        Patients = length(ids),

        Observed_SHA256 = observed,

        Frozen_SHA256 = if (
          length(recorded) == 1
        ) recorded else NA_character_,

        Status = if (
          match_status
        ) "PASS" else "FAIL"
      )
    }
  )
)

check_count(
  "Freeze",
  "Frozen cohort SHA256 checks passed",
  sum(membership_hashes$Status == "PASS"),
  10
)

# ============================================================
# 9. VERIFY CLASSIFICATION FREEZE HASH
# ============================================================

classification_hash <- function(data) {

  records <- paste(

    data$Patient_ID,

    data$Final_Classification,

    is_true(data$Frozen_Principal_GBM),

    is_true(data$Frozen_Conservative_GBM),

    is_true(data$Frozen_Legacy_TCGA_GBM),

    is_true(data$Frozen_IDH_WT_Legacy_GBM),

    sep = "|"
  )

  digest(

    paste(
      sort(records),
      collapse = "\n"
    ),

    algo = "sha256",

    serialize = FALSE
  )
}

observed_classification_hash <-
  classification_hash(master)

check_true(
  "Freeze",
  "Master classification freeze hash",
  identical(
    observed_classification_hash,
    freeze$Classification_SHA256
  )
)

check_true(
  "Freeze",
  "Excel classification freeze hash",
  identical(
    classification_hash(resource),
    freeze$Classification_SHA256
  )
)

check_true(
  "Freeze",
  "CSV classification freeze hash",
  identical(
    classification_hash(patient_csv),
    freeze$Classification_SHA256
  )
)

check_true(
  "Freeze",
  "Master CSV classification freeze hash",
  identical(
    classification_hash(master_csv),
    freeze$Classification_SHA256
  )
)

freeze_information <- data.frame(

  Item = c(
    "Freeze_Date",
    "Frozen_Classification_SHA256",
    "Observed_Classification_SHA256",
    "Classification_Changed"
  ),

  Value = c(
    as.character(freeze$Freeze_Date),
    freeze$Classification_SHA256,
    observed_classification_hash,
    if (
      identical(
        observed_classification_hash,
        freeze$Classification_SHA256
      )
    ) "No" else "Review required"
  )
)

# ============================================================
# 10. VALIDATE PRINCIPAL GBM DIAGNOSTIC EVIDENCE
# ============================================================

p <- master[
  principal,
  ,
  drop = FALSE
]

# Historical GBM histology is an operational proxy.
# It is not direct patient-level confirmation of
# necrosis or microvascular proliferation.

hist_proxy <- p$Classification_Histology_Evidence %in%
  c(
    "Ceccarelli_historical_GBM_proxy",
    "cBioPortal_historical_GBM_proxy"
  )

hist_compatible <- p$Classification_Histology_Evidence %in%
  c(
    "Ceccarelli_historical_GBM_proxy",
    "cBioPortal_historical_GBM_proxy",
    "Compatible_astrocytic_histology"
  )

tert_positive <- p$TERT_Promoter_Status %in%
  "Mutant"

egfr_positive <- p$EGFR_Amplification_Status %in%
  "Amplified"

chr_positive <- p$Chr7_10_Curated_Status %in%
  "Positive"

chr_verified <- is_true(
  p$Chr7_10_Method_Verified
)

# Curated +7/-10 is not accepted as an independent
# qualifying molecular criterion unless verified.
#
# For the frozen resource no such methodology
# verification was established.

accepted_molecular <- tert_positive |
  egfr_positive |
  (chr_positive & chr_verified)

accepted_feature <- hist_proxy |
  accepted_molecular

age <- suppressWarnings(
  as.numeric(
    as.character(p$Age_at_Diagnosis)
  )
)

expected_route <- case_when(

  hist_proxy &
    accepted_molecular ~ "Combined",

  hist_proxy &
    !accepted_molecular ~ "Histological",

  !hist_proxy &
    accepted_molecular ~ "Molecular",

  TRUE ~ "Unresolved"
)

diagnostic_audit <- data.frame(

  Patient_ID = p$Patient_ID,

  GDC_Project = p$GDC_Project,

  IDH_Wildtype = p$Resolved_IDH_Status %in%
    "Wildtype",

  Sequencing_Available = is_true(
    p$Primary_Sequencing_Available
  ),

  No_Reported_Defining_H3_Hotspot =
    p$Classification_H3_Status %in%
    "Sequencing_supported_no_hotspot",

  H3_Callability_Confirmed = is_true(
    p$H3_Callability_Confirmed
  ),

  Adult = !is.na(age) & age >= 18,

  Compatible_Histology = hist_compatible,

  Historical_GBM_Proxy = hist_proxy,

  TERT_Mutation = tert_positive,

  EGFR_Amplification = egfr_positive,

  Curated_Chr7_10_Positive = chr_positive,

  Chr7_10_Method_Verified = chr_verified,

  Accepted_Molecular_Evidence =
    accepted_molecular,

  Accepted_GBM_Feature =
    accepted_feature,

  Frozen_Route =
    p$Supported_Classification_Route,

  Reconstructed_Route =
    expected_route,

  Route_Matches =
    p$Supported_Classification_Route %in%
    c("Combined", "Histological", "Molecular") &
    p$Supported_Classification_Route ==
    expected_route,

  No_Material_Diagnostic_Conflict = is_false(
    p$Material_Diagnostic_Review
  ),

  Alternative_Methylation_Review = is_true(
    p$Methylation_Review_Only
  ),

  Previous_Internal_Audit_Passed = is_true(
    p$Audit_WHO_CNS5_Pass
  ),

  Conservative = is_true(
    p$Frozen_Conservative_GBM
  )
)

diagnostic_audit <- diagnostic_audit %>%
  mutate(

    Operational_Criteria_Pass =

      IDH_Wildtype &

      Sequencing_Available &

      No_Reported_Defining_H3_Hotspot &

      Adult &

      Compatible_Histology &

      Accepted_GBM_Feature &

      Route_Matches &

      No_Material_Diagnostic_Conflict,

    Audit_Status = case_when(

      !Operational_Criteria_Pass ~
        "FAIL",

      Alternative_Methylation_Review ~
        "PASS_WITH_ALTERNATIVE_REVIEW_FLAG",

      TRUE ~ "PASS"
    )
  )

check_count(
  "Diagnostic evidence",
  "Principal patients satisfying operational criteria",
  sum(
    diagnostic_audit$Operational_Criteria_Pass,
    na.rm = TRUE
  ),
  387
)

check_count(
  "Diagnostic evidence",
  "Documented IDH wildtype",
  sum(diagnostic_audit$IDH_Wildtype),
  387
)

check_count(
  "Diagnostic evidence",
  "Available primary sequencing",
  sum(diagnostic_audit$Sequencing_Available),
  387
)

check_count(
  "Diagnostic evidence",
  "No reported defining H3 hotspot",
  sum(
    diagnostic_audit$No_Reported_Defining_H3_Hotspot
  ),
  387
)

check_count(
  "Diagnostic evidence",
  "Accepted diagnostic GBM feature",
  sum(diagnostic_audit$Accepted_GBM_Feature),
  387
)

check_count(
  "Diagnostic evidence",
  "Reconstructed diagnostic routes agree",
  sum(diagnostic_audit$Route_Matches, na.rm = TRUE),
  387
)

check_count(
  "Diagnostic evidence",
  "Previously validated principal patients",
  sum(diagnostic_audit$Previous_Internal_Audit_Passed),
  387
)

check_count(
  "Diagnostic evidence",
  "H3 locus-specific callability verified",
  sum(diagnostic_audit$H3_Callability_Confirmed),
  0
)

check_count(
  "Diagnostic evidence",
  "Chromosome 7/10 methodology verified",
  sum(diagnostic_audit$Chr7_10_Method_Verified),
  0
)

check_count(
  "Diagnostic evidence",
  "Alternative methylation review flags",
  sum(diagnostic_audit$Alternative_Methylation_Review),
  2
)

# ============================================================
# 11. DIAGNOSTIC ROUTE DISTRIBUTION
# ============================================================

expected_routes <- c(

  Combined = 184,

  Histological = 155,

  Molecular = 48
)

for (nm in names(expected_routes)) {

  check_count(
    "Diagnostic routes",
    nm,
    sum(expected_route == nm),
    expected_routes[[nm]]
  )
}

route_summary <- p %>%
  count(
    Supported_Classification_Route,
    name = "Patients"
  ) %>%
  mutate(
    Percentage = round(
      100 * Patients / nrow(p),
      2
    )
  )

route_by_project <- p %>%
  count(
    GDC_Project,
    Supported_Classification_Route,
    name = "Patients"
  )

check_count(
  "Diagnostic routes",
  "Historical GBM supported cases",
  sum(p$GDC_Project == "TCGA-GBM"),
  339
)

check_count(
  "Diagnostic routes",
  "Recovered TCGA-LGG cases",
  sum(p$GDC_Project == "TCGA-LGG"),
  48
)

check_count(
  "Diagnostic routes",
  "Principal patients with accepted molecular evidence",
  sum(accepted_molecular),
  232
)

check_count(
  "Diagnostic routes",
  "Patients qualifying through historical histology alone",
  sum(
    hist_proxy &
      !accepted_molecular
  ),
  155
)

check_count(
  "Diagnostic routes",
  "Patients dependent solely on unverified chromosome 7/10",
  sum(
    !hist_proxy &
      !tert_positive &
      !egfr_positive &
      chr_positive &
      !chr_verified
  ),
  0
)

# ============================================================
# 12. DIAGNOSTIC MOLECULAR EVIDENCE SUMMARY
# ============================================================

# These are diagnostic evidence descriptions.
# They are not independent biological validation.

marker_summary <- function(
    data,
    variable,
    positive,
    negative,
    label,
    cohort
) {

  values <- as.character(
    data[[variable]]
  )

  pos <- sum(values %in% positive)

  neg <- sum(values %in% negative)

  unknown <- length(values) -
    pos -
    neg

  evaluable <- pos + neg

  data.frame(

    Cohort = cohort,

    Diagnostic_Marker = label,

    Total = nrow(data),

    Positive = pos,

    Negative = neg,

    Unknown_or_Unverified = unknown,

    Evaluable = evaluable,

    Positive_Percent_All = round(
      100 * pos / nrow(data),
      2
    ),

    Positive_Percent_Evaluable = if (
      evaluable > 0
    ) round(
      100 * pos / evaluable,
      2
    ) else NA_real_
  )
}

diagnostic_markers <- bind_rows(

  lapply(

    c(
      "GBM_CNS5_Principal",
      "GBM_CNS5_Conservative",
      "Recovered_LGG"
    ),

    function(nm) {

      z <- master[
        cohort_flags[[nm]],
        ,
        drop = FALSE
      ]

      bind_rows(

        marker_summary(
          z,
          "TERT_Promoter_Status",
          "Mutant",
          "Wildtype",
          "TERT promoter mutation",
          nm
        ),

        marker_summary(
          z,
          "EGFR_Amplification_Status",
          "Amplified",
          "Not_amplified",
          "EGFR amplification",
          nm
        ),

        marker_summary(
          z,
          "Chr7_10_Curated_Status",
          "Positive",
          "Negative",
          "Curated chromosome 7/10 annotation",
          nm
        )
      )
    }
  )
)

check_count(
  "Diagnostic markers",
  "Principal TERT promoter mutation",
  sum(tert_positive),
  59
)

check_count(
  "Diagnostic markers",
  "Principal EGFR amplification",
  sum(egfr_positive),
  206
)

check_count(
  "Diagnostic markers",
  "Principal curated chromosome 7/10 positive",
  sum(chr_positive),
  277
)

# ============================================================
# 13. MOLECULAR EVIDENCE OVERLAP
# ============================================================

molecular_overlap <- p %>%
  mutate(

    TERT_Positive =
      TERT_Promoter_Status %in% "Mutant",

    EGFR_Positive =
      EGFR_Amplification_Status %in% "Amplified",

    Curated_Chr7_10_Positive =
      Chr7_10_Curated_Status %in% "Positive"
  ) %>%
  count(

    GDC_Project,

    TERT_Positive,

    EGFR_Positive,

    Curated_Chr7_10_Positive,

    name = "Patients"
  )

# FALSE in this particular overlap table means
# not documented positive, not confirmed negative.
#
# Original marker statuses remain in the resource.

# ============================================================
# 14. RECOVERED TCGA-LGG DIAGNOSTIC EVIDENCE
# ============================================================

lgg <- master[
  recovered,
  ,
  drop = FALSE
]

lgg_tert <- lgg$TERT_Promoter_Status %in%
  "Mutant"

lgg_egfr <- lgg$EGFR_Amplification_Status %in%
  "Amplified"

recovered_summary <- data.frame(

  Evidence = c(

    "Recovered patients",

    "TERT promoter mutation",

    "EGFR amplification",

    "Both TERT and EGFR",

    "TERT positive without documented EGFR amplification",

    "EGFR positive without documented TERT mutation",

    "At least one accepted molecular criterion",

    "Curated chromosome 7/10 positive"
  ),

  Patients = c(

    nrow(lgg),

    sum(lgg_tert),

    sum(lgg_egfr),

    sum(lgg_tert & lgg_egfr),

    sum(lgg_tert & !lgg_egfr),

    sum(!lgg_tert & lgg_egfr),

    sum(lgg_tert | lgg_egfr),

    sum(lgg$Chr7_10_Curated_Status %in% "Positive")
  )
)

check_count(
  "Recovered LGG",
  "All recovered LGG have TERT or EGFR evidence",
  sum(lgg_tert | lgg_egfr),
  48
)

check_count(
  "Recovered LGG",
  "TERT promoter mutation",
  sum(lgg_tert),
  29
)

check_count(
  "Recovered LGG",
  "EGFR amplification",
  sum(lgg_egfr),
  32
)

check_count(
  "Recovered LGG",
  "Combined TERT and EGFR evidence",
  sum(lgg_tert & lgg_egfr),
  13
)

# ============================================================
# 15. NON-GBM EXCLUSION EVIDENCE
# ============================================================

excluded <- master[
  non_gbm,
  ,
  drop = FALSE
]

excluded_idh <- excluded$Resolved_IDH_Status %in%
  "Mutant"

excluded_h3 <- excluded$Classification_H3_Status %in%
  "Defining_hotspot_detected"

check_count(
  "Exclusion",
  "Non-GBM cases with defining exclusion evidence",
  sum(excluded_idh | excluded_h3),
  462
)

check_count(
  "Exclusion",
  "Non-GBM cases without defining exclusion evidence",
  sum(!excluded_idh & !excluded_h3),
  0
)

exclusion_summary <- excluded %>%
  mutate(

    IDH_Mutant =
      Resolved_IDH_Status %in% "Mutant",

    Defining_H3_Hotspot =
      Classification_H3_Status %in%
      "Defining_hotspot_detected"
  ) %>%
  count(

    GDC_Project,

    IDH_Mutant,

    Defining_H3_Hotspot,

    name = "Patients"
  )

# ============================================================
# 16. DEFINING H3 MUTATION AUDIT
# ============================================================

h3_cases <- master %>%
  filter(
    Classification_H3_Status ==
      "Defining_hotspot_detected"
  ) %>%
  select(

    Patient_ID,

    GDC_Project,

    Reviewed_H3_Alteration,

    All_H3_Reported_Variants,

    Resolved_IDH_Status,

    Final_Classification,

    Final_Classification_Reason,

    Zakharova_Diagnosis,

    Zakharova_Category,

    Mendonca_Diagnosis,

    Mendonca_Category,

    Frozen_Principal_GBM,

    Frozen_Conservative_GBM
  )

check_count(
  "H3 evidence",
  "Defining H3 hotspot cases",
  nrow(h3_cases),
  5
)

check_count(
  "H3 evidence",
  "Defining H3 hotspots included in principal cohort",
  sum(is_true(h3_cases$Frozen_Principal_GBM)),
  0
)

check_count(
  "H3 evidence",
  "Defining H3 hotspots included in conservative cohort",
  sum(is_true(h3_cases$Frozen_Conservative_GBM)),
  0
)

check_true(
  "H3 evidence",
  "All defining H3 hotspot cases classified Non_GBM",
  all(
    h3_cases$Final_Classification == "Non_GBM"
  )
)

# ============================================================
# 17. CONSERVATIVE COHORT AUDIT
# ============================================================

# Study-specific Update 11-informed sensitivity rules.
# These are not formal additional WHO CNS5 criteria.

withheld <- master[
  principal & !conservative,
  ,
  drop = FALSE
]

principal_age <- suppressWarnings(
  as.numeric(
    as.character(master$Age_at_Diagnosis)
  )
)

expected_conservative <-

  principal &

  is_false(
    master$Update11_Review_Required
  ) &

  is_false(
    master$Methylation_Review_Only
  ) &

  !is.na(principal_age) &

  principal_age >= 40

check_true(
  "Conservative cohort",
  "Conservative membership consistency",
  identical(
    conservative,
    expected_conservative
  )
)

check_count(
  "Conservative cohort",
  "Supported patients withheld",
  nrow(withheld),
  30
)

check_count(
  "Conservative cohort",
  "Withheld historical TCGA-GBM",
  sum(withheld$GDC_Project == "TCGA-GBM"),
  13
)

check_count(
  "Conservative cohort",
  "Withheld recovered TCGA-LGG",
  sum(withheld$GDC_Project == "TCGA-LGG"),
  17
)

withheld_summary <- withheld %>%
  count(

    GDC_Project,

    Update11_Review_Reason,

    name = "Patients"
  )

conservative_withheld <- withheld %>%
  select(

    Patient_ID,

    GDC_Project,

    Age_at_Diagnosis,

    Original_Histological_Grade,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    Supported_Classification_Route,

    Methylation_Review_Only,

    Update11_Review_Required,

    Update11_Review_Reason,

    Frozen_Principal_GBM,

    Frozen_Conservative_GBM
  )

# ============================================================
# 18. ALTERNATIVE METHYLATION REVIEW
# ============================================================

alternative_review <- p %>%
  filter(
    is_true(Methylation_Review_Only)
  )

check_true(
  "Alternative review",
  "Expected principal alternative review patients",
  setequal(
    alternative_review$Patient_ID,
    c(
      "TCGA-FG-5963",
      "TCGA-HT-7854"
    )
  )
)

check_count(
  "Alternative review",
  "Alternative review patients retained in conservative cohort",
  sum(
    is_true(
      alternative_review$Frozen_Conservative_GBM
    )
  ),
  0
)

alternative_review <- alternative_review %>%
  select(

    Patient_ID,

    Age_at_Diagnosis,

    GDC_Project,

    Original_Histological_Grade,

    Resolved_IDH_Status,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Chr7_10_Curated_Status,

    Supported_Classification_Route,

    Diagnostic_Evidence_Gaps,

    Final_Classification,

    Update11_Review_Reason,

    Frozen_Principal_GBM,

    Frozen_Conservative_GBM
  )

# ============================================================
# 19. UNASSESSED PATIENT AUDIT
# ============================================================

unassessed <- master[
  not_assessed,
  ,
  drop = FALSE
]

check_count(
  "Unassessed",
  "Unassessed TCGA-GBM cases",
  sum(unassessed$GDC_Project == "TCGA-GBM"),
  11
)

check_count(
  "Unassessed",
  "Unassessed cases with unreported disease type",
  sum(unassessed$GDC_Disease_Type == "Not Reported"),
  11
)

check_true(
  "Unassessed",
  "No diagnostic assignment for unassessed cases",
  all(
    unassessed$Assessment_Status ==
      "Not_Assessed"
  )
)

check_true(
  "Unassessed",
  "Unassessed cases have no inferred molecular status",
  all(
    is_missing(unassessed$Resolved_IDH_Status)
  ) &&
    all(
      is_missing(unassessed$TERT_Promoter_Status)
    ) &&
    all(
      is_missing(unassessed$EGFR_Amplification_Status)
    )
)

unassessed_records <- unassessed %>%
  select(

    Patient_ID,

    GDC_Case_ID,

    GDC_Project,

    GDC_Disease_Type,

    Assessment_Status,

    Final_Classification,

    Final_Classification_Reason
  )

# ============================================================
# 20. MISSING AND UNKNOWN EVIDENCE
# ============================================================

assessed <- master %>%
  filter(
    Assessment_Status == "Assessed"
  )

allowed_codes <- list(

  Curated_IDH_Status = c(
    "Wildtype",
    "Mutant",
    "Unknown"
  ),

  Resolved_IDH_Status = c(
    "Wildtype",
    "Mutant",
    "Unknown",
    "Pending_source_verification",
    "Review_required"
  ),

  Classification_H3_Status = c(
    "Sequencing_supported_no_hotspot",
    "Unknown",
    "Nonhotspot_variant_reported",
    "Defining_hotspot_detected"
  ),

  TERT_Promoter_Status = c(
    "Mutant",
    "Wildtype",
    "Unknown"
  ),

  EGFR_Amplification_Status = c(
    "Amplified",
    "Not_amplified",
    "Unknown"
  ),

  Chr7_10_Curated_Status = c(
    "Positive",
    "Negative",
    "Unknown"
  )
)

for (nm in names(allowed_codes)) {

  x <- assessed[[nm]]

  unexpected <- !is_missing(x) &
    !as.character(x) %in%
    allowed_codes[[nm]]

  check_count(
    "Evidence coding",
    paste(nm, "unexpected codes"),
    sum(unexpected),
    0
  )
}

unknown_evidence <- bind_rows(

  lapply(

    c(
      "All_assessed",
      "GBM_CNS5_Principal",
      "GBM_CNS5_Conservative",
      "GBM_CNS5_Provisional"
    ),

    function(nm) {

      z <- if (nm == "All_assessed") {

        assessed

      } else {

        master[
          cohort_flags[[nm]],
          ,
          drop = FALSE
        ]
      }

      bind_rows(

        lapply(

          names(allowed_codes),

          function(variable) {

            data.frame(

              Cohort = nm,

              Variable = variable,

              Status = ifelse(

                is_missing(z[[variable]]),

                "Missing",

                as.character(z[[variable]])
              )
            ) %>%
              count(
                Cohort,
                Variable,
                Status,
                name = "Patients"
              ) %>%
              mutate(
                Percentage = round(
                  100 * Patients / nrow(z),
                  2
                )
              )
          }
        )
      )
    }
  )
)

# ============================================================
# 21. PREVIOUS STUDY BENCHMARKING
# ============================================================

zak_gbm <- master$Zakharova_Category %in%
  "GBM"

men_gbm <- master$Mendonca_Category %in%
  "GBM"

both_previous <- zak_gbm & men_gbm

any_previous <- zak_gbm | men_gbm

check_count(
  "Benchmarking",
  "Zakharova GBM classifications",
  sum(zak_gbm),
  426
)

check_count(
  "Benchmarking",
  "Mendonca GBM classifications",
  sum(men_gbm),
  506
)

check_count(
  "Benchmarking",
  "Principal patients in Zakharova GBM",
  sum(principal & zak_gbm),
  382
)

check_count(
  "Benchmarking",
  "Principal patients in Mendonca GBM",
  sum(principal & men_gbm),
  383
)

check_count(
  "Benchmarking",
  "Principal patients supported by both previous studies",
  sum(principal & both_previous),
  378
)

check_count(
  "Benchmarking",
  "Principal patients supported by at least one study",
  sum(principal & any_previous),
  387
)

check_count(
  "Benchmarking",
  "Principal patients absent from both previous GBM sets",
  sum(principal & !any_previous),
  0
)

alternative_previous <-

  master$Zakharova_Category %in% "Other_Glioma" |

  master$Mendonca_Category %in% "Other_Glioma"

check_count(
  "Benchmarking",
  "Principal patients assigned other glioma by previous studies",
  sum(principal & alternative_previous),
  0
)

check_true(
  "Benchmarking",
  "Stored both-study flags agree",
  all(
    is_true(
      master$Both_Previous_GBM[!not_assessed]
    ) ==
      both_previous[!not_assessed]
  )
)

check_true(
  "Benchmarking",
  "Stored any-study flags agree",
  all(
    is_true(
      master$At_Least_One_Previous_GBM[
        !not_assessed
      ]
    ) ==
      any_previous[!not_assessed]
  )
)

benchmark_summary <- bind_rows(

  lapply(

    c(
      "GBM_CNS5_Principal",
      "GBM_CNS5_Conservative",
      "Recovered_LGG"
    ),

    function(nm) {

      flag <- cohort_flags[[nm]]

      data.frame(

        Cohort = nm,

        Total = sum(flag),

        Zakharova_GBM = sum(flag & zak_gbm),

        Mendonca_GBM = sum(flag & men_gbm),

        Both_Previous = sum(
          flag & both_previous
        ),

        At_Least_One_Previous = sum(
          flag & any_previous
        ),

        Alternative_Diagnosis = sum(
          flag & alternative_previous
        ),

        Both_Percent = round(
          100 * sum(flag & both_previous) /
            sum(flag),
          2
        ),

        Any_Percent = round(
          100 * sum(flag & any_previous) /
            sum(flag),
          2
        )
      )
    }
  )
)

# ============================================================
# 22. THREE-STUDY OVERLAP
# ============================================================

three_study_overlap <- data.frame(

  Region = c(

    "All_three",

    "Our_and_Zakharova_only",

    "Our_and_Mendonca_only",

    "Zakharova_and_Mendonca_only",

    "Zakharova_only",

    "Mendonca_only",

    "Our_only"
  ),

  Patients = c(

    sum(principal & zak_gbm & men_gbm),

    sum(principal & zak_gbm & !men_gbm),

    sum(principal & !zak_gbm & men_gbm),

    sum(!principal & zak_gbm & men_gbm),

    sum(!principal & zak_gbm & !men_gbm),

    sum(!principal & !zak_gbm & men_gbm),

    sum(principal & !zak_gbm & !men_gbm)
  )
)

expected_overlap <- c(
  378,
  4,
  5,
  38,
  6,
  85,
  0
)

check_true(
  "Benchmarking",
  "Three-study overlap reproduced",
  all(
    three_study_overlap$Patients ==
      expected_overlap
  )
)

jaccard <- function(a, b, name) {

  data.frame(

    Comparison = name,

    Intersection = sum(a & b),

    Union = sum(a | b),

    Jaccard_Index = sum(a & b) /
      sum(a | b)
  )
}

jaccard_summary <- bind_rows(

  jaccard(
    principal,
    zak_gbm,
    "Our principal vs Zakharova"
  ),

  jaccard(
    principal,
    men_gbm,
    "Our principal vs Mendonca"
  ),

  jaccard(
    zak_gbm,
    men_gbm,
    "Zakharova vs Mendonca"
  )
)

# ============================================================
# 23. PARTIAL AGREEMENT AND REVERSE BENCHMARKING
# ============================================================

partial_agreement <- master %>%

  filter(

    is_true(Frozen_Principal_GBM),

    xor(
      Zakharova_Category %in% "GBM",
      Mendonca_Category %in% "GBM"
    )
  ) %>%

  select(

    Patient_ID,

    GDC_Project,

    Resolved_IDH_Status,

    Classification_H3_Status,

    Supported_Classification_Route,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Zakharova_Diagnosis,

    Zakharova_Category,

    Mendonca_Diagnosis,

    Mendonca_Category,

    Final_Classification,

    Final_Classification_Reason,

    Frozen_Conservative_GBM
  )

check_count(
  "Benchmarking",
  "Principal patients with partial previous agreement",
  nrow(partial_agreement),
  9
)

reverse_benchmark <- bind_rows(

  master %>%
    filter(Zakharova_Category == "GBM") %>%
    count(
      Final_Classification,
      name = "Patients"
    ) %>%
    mutate(Previous_Study = "Zakharova_2023"),

  master %>%
    filter(Mendonca_Category == "GBM") %>%
    count(
      Final_Classification,
      name = "Patients"
    ) %>%
    mutate(Previous_Study = "Mendonca_2025")
)

previous_gbm_not_supported <- master %>%
  filter(

    !is_true(Frozen_Principal_GBM),

    Zakharova_Category %in% "GBM" |
      Mendonca_Category %in% "GBM"
  ) %>%
  select(

    Patient_ID,

    GDC_Project,

    Resolved_IDH_Status,

    Classification_H3_Status,

    TERT_Promoter_Status,

    EGFR_Amplification_Status,

    Diagnostic_Evidence_Gaps,

    Final_Classification,

    Final_Classification_Reason,

    Zakharova_Category,

    Mendonca_Category
  )

# ============================================================
# 24. RESOURCE FILE MEMBERSHIP CONSISTENCY
# ============================================================

export_objects <- list(

  Final_Workbook = resource,

  Final_Patient_CSV = patient_csv,

  Final_Master_CSV = master_csv,

  Final_Master_RDS = master,

  Principal_CSV = principal_csv,

  Principal_RDS = principal_rds,

  Conservative_CSV = conservative_csv,

  Conservative_RDS = conservative_rds
)

export_membership <- bind_rows(

  lapply(

    names(export_objects),

    function(nm) {

      z <- export_objects[[nm]]

      expected <- if (
        startsWith(nm, "Principal")
      ) {

        master$Patient_ID[principal]

      } else if (
        startsWith(nm, "Conservative")
      ) {

        master$Patient_ID[conservative]

      } else {

        master$Patient_ID
      }

      pass <- same_ids(
        z$Patient_ID,
        expected
      )

      data.frame(

        Resource = nm,

        Rows = nrow(z),

        Columns = ncol(z),

        Expected_Patients = length(expected),

        Unique_IDs = length(
          unique(z$Patient_ID)
        ),

        Patient_Membership = if (
          pass
        ) "PASS" else "FAIL"
      )
    }
  )
)

check_count(
  "Resource exports",
  "Patient membership checks passed",
  sum(
    export_membership$Patient_Membership ==
      "PASS"
  ),
  nrow(export_membership)
)

# ============================================================
# 25. PATIENT-LEVEL FIELD CONSISTENCY
# ============================================================

# Compare fields after normalizing export formatting.
# Missing values remain missing.
#
# Numerical values are compared with a small tolerance
# to allow ordinary Excel and CSV serialization.

normalize_value <- function(x) {

  out <- trimws(
    as.character(x)
  )

  out[
    is.na(x) |
      out %in% c("", "NA")
  ] <- NA_character_

  out
}

compare_column <- function(a, b, field) {

  if (
    startsWith(field, "Frozen_") ||
    is.logical(a)
  ) {

    norm_bool <- function(x) {

      out <- rep(
        NA_character_,
        length(x)
      )

      out[is_true(x)] <- "TRUE"

      out[is_false(x)] <- "FALSE"

      unknown <- !is_missing(x) &
        is.na(out)

      out[unknown] <- as.character(
        x[unknown]
      )

      out
    }

    a <- norm_bool(a)

    b <- norm_bool(b)

    return(
      (is.na(a) & is.na(b)) |
        (!is.na(a) & !is.na(b) & a == b)
    )
  }

  if (
    is.numeric(a) ||
    field %in% c(
      "Age_at_Diagnosis",
      "Original_Histological_Grade"
    )
  ) {

    aa <- suppressWarnings(
      as.numeric(as.character(a))
    )

    bb <- suppressWarnings(
      as.numeric(as.character(b))
    )

    both_missing <- is_missing(a) &
      is_missing(b)

    valid <- !is.na(aa) &
      !is.na(bb)

    equal <- rep(
      FALSE,
      length(a)
    )

    equal[both_missing] <- TRUE

    equal[valid] <-
      abs(aa[valid] - bb[valid]) <=
      1e-8 * pmax(
        1,
        abs(aa[valid]),
        abs(bb[valid])
      )

    return(equal)
  }

  aa <- normalize_value(a)

  bb <- normalize_value(b)

  (is.na(aa) & is.na(bb)) |
    (!is.na(aa) & !is.na(bb) & aa == bb)
}

field_results <- list()

field_mismatches <- list()

for (nm in names(export_objects)) {

  z <- export_objects[[nm]]

  ix <- match(
    z$Patient_ID,
    master$Patient_ID
  )

  if (anyNA(ix)) {

    add_check(
      "Field consistency",
      paste(nm, "patient alignment"),
      "Unknown patient IDs",
      "All matched",
      FALSE
    )

    next
  }

  fields <- intersect(
    names(resource),
    names(z)
  )

  expected_fields <- intersect(
    names(resource),
    names(master)
  )

  check_true(
    "Field consistency",
    paste(nm, "public resource fields present"),
    setequal(
      fields,
      expected_fields
    )
  )

  for (field in fields) {

    a <- master[[field]][ix]

    b <- z[[field]]

    equal <- compare_column(
      a,
      b,
      field
    )

    equal[is.na(equal)] <- FALSE

    mismatch <- which(!equal)

    field_results[[length(field_results) + 1]] <-
      data.frame(

        Resource = nm,

        Variable = field,

        Compared = length(equal),

        Matching = sum(equal),

        Mismatching = length(mismatch),

        Status = if (
          length(mismatch) == 0
        ) "PASS" else "FAIL"
      )

    if (length(mismatch) > 0) {

      field_mismatches[[
        length(field_mismatches) + 1
      ]] <- data.frame(

        Resource = nm,

        Patient_ID = z$Patient_ID[mismatch],

        Variable = field,

        Master_Value = as.character(
          a[mismatch]
        ),

        Export_Value = as.character(
          b[mismatch]
        )
      )
    }
  }
}

field_consistency <- bind_rows(
  field_results
)

field_discrepancies <- bind_rows(
  field_mismatches
)

check_count(
  "Field consistency",
  "Public resource field mismatches",
  sum(field_consistency$Mismatching),
  0
)

if (!nrow(field_discrepancies)) {

  field_discrepancies <- data.frame(

    Resource = character(),

    Patient_ID = character(),

    Variable = character(),

    Master_Value = character(),

    Export_Value = character()
  )
}

# ============================================================
# 26. VERIFY MASTER CSV CONTENT
# ============================================================

master_csv_alignment <- match(

  master_csv$Patient_ID,

  master$Patient_ID
)

master_fields <- intersect(

  names(master),

  names(master_csv)
)

check_true(
  "Master export",
  "Master CSV contains all RDS variables",
  setequal(
    names(master),
    names(master_csv)
  )
)

master_comparison <- list()

if (!anyNA(master_csv_alignment)) {

  for (field in master_fields) {

    equal <- compare_column(

      master[[field]][master_csv_alignment],

      master_csv[[field]],

      field
    )

    equal[is.na(equal)] <- FALSE

    master_comparison[[field]] <- data.frame(

      Variable = field,

      Compared = length(equal),

      Mismatching = sum(!equal),

      Status = if (
        all(equal)
      ) "PASS" else "FAIL"
    )
  }
}

master_comparison <- bind_rows(
  master_comparison
)

check_true(
  "Master export",
  "Master CSV fields were compared",
  nrow(master_comparison) > 0
)

check_count(
  "Master export",
  "Master CSV field mismatches",
  sum(master_comparison$Mismatching),
  0
)

# ============================================================
# 27. VERIFY WORKBOOK SUBSET SHEETS
# ============================================================

sheet_flags <- list(

  Principal_GBM = principal,

  Conservative_GBM = conservative,

  Recovered_LGG = recovered,

  Conservative_Withheld =
    principal & !conservative,

  Alternative_Review =
    principal &
    is_true(master$Methylation_Review_Only),

  Provisional_GBM = provisional,

  Non_GBM = non_gbm,

  Unresolved = unresolved,

  Not_Assessed = not_assessed
)

sheet_checks <- list()

available_sheets <- getSheetNames(
  local_workbook
)

for (nm in names(sheet_flags)) {

  expected <- master$Patient_ID[
    sheet_flags[[nm]]
  ]

  exists <- nm %in%
    available_sheets

  z <- if (exists) {

    read.xlsx(
      local_workbook,
      sheet = nm
    )

  } else {

    data.frame(
      Patient_ID = character()
    )
  }

  pass <- exists &&
    same_ids(
      z$Patient_ID,
      expected
    )

  sheet_checks[[nm]] <- data.frame(

    Worksheet = nm,

    Expected_Patients = length(expected),

    Observed_Patients = nrow(z),

    Exists = exists,

    Status = if (
      pass
    ) "PASS" else "FAIL"
  )
}

sheet_checks <- bind_rows(
  sheet_checks
)

check_count(
  "Workbook",
  "Subset worksheet membership checks passed",
  sum(sheet_checks$Status == "PASS"),
  length(sheet_flags)
)

# ============================================================
# 28. VERIFY WORKBOOK MEMBERSHIP HASH TABLE
# ============================================================

xlsx_hashes <- read.xlsx(

  local_workbook,

  sheet = "Membership_SHA256"
)

hash_alignment <- match(

  membership_hashes$Cohort,

  xlsx_hashes$Cohort
)

hash_table_pass <-

  !anyNA(hash_alignment) &&

  all(

    membership_hashes$Observed_SHA256 ==

      xlsx_hashes$SHA256[
        hash_alignment
      ]
  )

check_true(
  "Workbook",
  "Recorded workbook membership hashes agree",
  hash_table_pass
)

# ============================================================
# 29. DATA DICTIONARY INVENTORY
# ============================================================

# This is an observed-value inventory.
# Formal variable definitions will be completed
# in the documentation stage.

dictionary_inventory <- bind_rows(

  lapply(

    names(resource),

    function(nm) {

      x <- resource[[nm]]

      missing <- is_missing(x)

      observed <- unique(
        as.character(x[!missing])
      )

      unknown <- !missing &
        as.character(x) %in% c(
          "Unknown",
          "Pending_source_verification",
          "Review_required",
          "Unresolved",
          "Absent"
        )

      data.frame(

        Variable = nm,

        Storage_Type = paste(
          class(master[[nm]]),
          collapse = "; "
        ),

        Total_Records = length(x),

        Missing_Records = sum(missing),

        Missing_Percent = round(
          100 * sum(missing) / length(x),
          2
        ),

        Explicit_Uncertain_Records = sum(
          unknown
        ),

        Unique_Observed_Values = length(
          observed
        ),

        Example_Values = paste(
          head(sort(observed), 8),
          collapse = "; "
        )
      )
    }
  )
)

# ============================================================
# 30. RESOURCE FILE CHECKSUMS
# ============================================================

file_inventory$Bytes <- file.info(
  file_inventory$Path
)$size

file_inventory$SHA256 <- vapply(

  file_inventory$Path,

  function(path) {

    digest(
      object = path,
      algo = "sha256",
      serialize = FALSE,
      file = TRUE
    )
  },

  character(1)
)

# ============================================================
# 31. UPSTREAM SOURCE INVENTORY
# ============================================================

# Confirm that the source RDS files used during
# the final cohort freeze remain available.
#
# This is an availability check, not a complete
# rerun of the upstream workflow.

source_inventory <- read.xlsx(

  local_workbook,

  sheet = "Data_Sources"
)

source_inventory$Exists <- file.exists(
  source_inventory$Input_File
)

source_checksum <- function(path) {
  if (!file.exists(path)) {
    return(NA_character_)
  }
  local_copy <- tempfile()
  on.exit(unlink(local_copy), add = TRUE)
  copied <- file.copy(
    path,
    local_copy,
    overwrite = TRUE
  )
  if (!isTRUE(copied)) {
    warning(paste("Cannot copy:", path))
    return(NA_character_)
  }
  tryCatch(
    digest::digest(
      object = local_copy,
      algo = "sha256",
      serialize = FALSE,
      file = TRUE
    ),
    error = function(e) {
      warning(conditionMessage(e))
      NA_character_
    }
  )
}

source_inventory$SHA256 <- vapply(
  source_inventory$Input_File,
  source_checksum,
  character(1)
)

source_inventory$Checksum_Status <- ifelse(
  is.na(source_inventory$SHA256),
  "FAIL",
  "PASS"
)

check_true(
  "Reproducibility",
  "All upstream source checksums calculated",
  all(source_inventory$Checksum_Status == "PASS")
)

add_check(

  "Reproducibility",

  "Upstream source files available",

  sum(source_inventory$Exists),

  nrow(source_inventory),

  all(source_inventory$Exists),

  severity = "Critical"
)

# ============================================================
# 32. DOCUMENT CLASSIFICATION UNCERTAINTY
# ============================================================

uncertainty_summary <- master %>%

  filter(
    Final_Classification %in% c(
      "CNS5_GBM_Provisional",
      "Unresolved",
      "Not_Assessed"
    )
  ) %>%

  count(

    Final_Classification,

    Final_Classification_Reason,

    name = "Patients"
  )

uncertainty_by_project <- master %>%

  filter(
    Final_Classification %in% c(
      "CNS5_GBM_Provisional",
      "Unresolved",
      "Not_Assessed"
    )
  ) %>%

  count(

    GDC_Project,

    Final_Classification,

    Final_Classification_Reason,

    name = "Patients"
  )

# ============================================================
# 33. RECORD AUDIT LIMITATIONS
# ============================================================

limitations <- data.frame(

  Topic = c(

    "Retrospective classification",

    "Historical histological proxy",

    "H3 evidence",

    "Chromosome 7/10 annotation",

    "Missing molecular evidence",

    "Alternative methylation review",

    "Conservative cohort",

    "Previous study agreement",

    "Unassessed population",

    "Source reproducibility",

    "Audit scope",

    "Publication scope"
  ),

  Description = c(

    paste(
      "Research-oriented WHO CNS5-aligned",
      "classification; not independent clinical rediagnosis."
    ),

    paste(
      "Historical GBM diagnosis serves as a proxy",
      "for qualifying grade 4 histological features."
    ),

    paste(
      "Sequencing participation and absence of",
      "reported defining hotspots do not establish",
      "H3 locus-specific callability or definitive",
      "H3 wildtype status."
    ),

    paste(
      "Curated +7/-10 methodology was not",
      "independently verified as a whole-chromosome",
      "event and was not used as the sole accepted",
      "qualifying GBM criterion."
    ),

    paste(
      "Unknown and missing annotations remain",
      "distinct from documented negative evidence."
    ),

    paste(
      "Two principal patients retain alternative",
      "methylation review flags and are withheld",
      "from the conservative subset."
    ),

    paste(
      "Additional caution rules are study-specific",
      "and should not be interpreted as formal",
      "WHO CNS5 diagnostic exclusion criteria."
    ),

    paste(
      "Cross-study corroboration uses overlapping",
      "TCGA data and is not independent clinical",
      "validation or a diagnostic gold standard."
    ),

    paste(
      "Eleven GDC cases were not assessed.",
      "Their underlying diagnoses remain unknown."
    ),

    paste(
      "Source availability and file checksums",
      "are recorded; a complete clean-environment",
      "reproduction is not performed by this script."
    ),

    paste(
      "Checks use the frozen integrated evidence.",
      "Original pathology and sequencing records",
      "are not independently re-adjudicated."
    ),

    paste(
      "Data Descriptor focused on classification",
      "workflow, patient resource and technical",
      "validation. No survival or biological",
      "validation is included."
    )
  )
)

# ============================================================
# 34. FINAL QUALITY CONTROL
# ============================================================

audit_results <- bind_rows(
  checks
)

failed_checks <- audit_results %>%
  filter(
    Status == "FAIL"
  )

critical_failures <- failed_checks %>%
  filter(
    Severity == "Critical"
  )

diagnostic_failures <- diagnostic_audit %>%
  filter(
    is.na(Operational_Criteria_Pass) |
      !Operational_Criteria_Pass
  )

qc_summary <- data.frame(

  Metric = c(

    "Total_audit_checks",

    "Passed_checks",

    "Failed_checks",

    "Critical_failures",

    "Total_GDC_patients",

    "Assessed_patients",

    "Unassessed_patients",

    "Principal_GBM",

    "Conservative_GBM",

    "Provisional_GBM",

    "Non_GBM",

    "Unresolved",

    "Recovered_LGG",

    "Principal_diagnostic_audit_pass",

    "Principal_diagnostic_audit_fail",

    "Membership_hashes_passed",

    "Membership_hashes_failed",

    "Resource_field_mismatches",

    "Master_CSV_field_mismatches",

    "Principal_previous_study_corroboration",

    "Existing_classifications_changed_by_script",

    "Final_resource_audit_passed"
  ),

  Count = c(

    nrow(audit_results),

    sum(audit_results$Status == "PASS"),

    nrow(failed_checks),

    nrow(critical_failures),

    nrow(master),

    nrow(assessed),

    nrow(unassessed),

    sum(principal),

    sum(conservative),

    sum(provisional),

    sum(non_gbm),

    sum(unresolved),

    sum(recovered),

    sum(
      diagnostic_audit$Operational_Criteria_Pass,
      na.rm = TRUE
    ),

    nrow(diagnostic_failures),

    sum(membership_hashes$Status == "PASS"),

    sum(membership_hashes$Status == "FAIL"),

    sum(field_consistency$Mismatching),

    sum(master_comparison$Mismatching),

    sum(principal & any_previous),

    0,

    as.integer(
      nrow(critical_failures) == 0
    )
  )
)

# ============================================================
# 35. PREPARE AUDIT REPORT
# ============================================================

tables <- list(

  QC_Summary =
    qc_summary,

  All_Audit_Checks =
    audit_results,

  Failed_Checks =
    failed_checks,

  Freeze_Information =
    freeze_information,

  Population_Coverage =
    population_coverage,

  Classification_Total =
    classification_total,

  Classification_By_Project =
    classification_by_project,

  Cohort_Summary =
    cohort_summary,

  Membership_SHA256 =
    membership_hashes,

  Diagnostic_Patient_Audit =
    diagnostic_audit,

  Diagnostic_Failures =
    diagnostic_failures,

  Diagnostic_Routes =
    route_summary,

  Routes_By_Project =
    route_by_project,

  Diagnostic_Markers =
    diagnostic_markers,

  Molecular_Overlap =
    molecular_overlap,

  Recovered_LGG_Summary =
    recovered_summary,

  Exclusion_Summary =
    exclusion_summary,

  H3_Hotspot_Audit =
    h3_cases,

  Conservative_Withheld =
    conservative_withheld,

  Withheld_Reasons =
    withheld_summary,

  Alternative_Review =
    alternative_review,

  Unassessed_Records =
    unassessed_records,

  Evidence_Status =
    unknown_evidence,

  Benchmark_Summary =
    benchmark_summary,

  Three_Study_Overlap =
    three_study_overlap,

  Jaccard_Summary =
    jaccard_summary,

  Partial_Agreement =
    partial_agreement,

  Reverse_Benchmarking =
    reverse_benchmark,

  Previous_GBM_Not_Supported =
    previous_gbm_not_supported,

  Export_Membership =
    export_membership,

  Field_Consistency =
    field_consistency,

  Field_Discrepancies =
    field_discrepancies,

  Master_CSV_Consistency =
    master_comparison,

  Workbook_Subset_Checks =
    sheet_checks,

  Dictionary_Inventory =
    dictionary_inventory,

  Resource_File_Inventory =
    file_inventory,

  Upstream_Source_Inventory =
    source_inventory,

  Uncertainty_Summary =
    uncertainty_summary,

  Uncertainty_By_Project =
    uncertainty_by_project,

  Limitations =
    limitations
)

# ============================================================
# 36. EXPORT ALL AUDIT TABLES
# ============================================================

for (nm in names(tables)) {

  write.csv(

    tables[[nm]],

    file.path(
      output_dir,
      paste0(nm, ".csv")
    ),

    row.names = FALSE,

    na = ""
  )
}

saveRDS(

  tables,

  file.path(
    output_dir,
    "GBM_CNS5_Final_Audit_Tables.rds"
  )
)

# ============================================================
# 37. GENERATE AUDIT EXCEL WORKBOOK
# ============================================================

wb <- createWorkbook()

header_style <- createStyle(

  fgFill = "#203864",

  fontColour = "#FFFFFF",

  textDecoration = "bold",

  wrapText = TRUE,

  valign = "center"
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

  tab <- tables[[nm]]

  if (!ncol(tab)) {

    tab <- data.frame(
      Status = "No records"
    )
  }

  addWorksheet(
    wb,
    nm
  )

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

    heights = 35
  )

  if (
    "Status" %in% names(tab) &&
    nrow(tab) > 0
  ) {

    status_col <- match(
      "Status",
      names(tab)
    )

    pass_rows <- which(
      tab$Status == "PASS"
    ) + 1

    fail_rows <- which(
      tab$Status == "FAIL"
    ) + 1

    if (length(pass_rows)) {

      addStyle(

        wb,

        nm,

        pass_style,

        rows = pass_rows,

        cols = status_col,

        gridExpand = TRUE,

        stack = TRUE
      )
    }

    if (length(fail_rows)) {

      addStyle(

        wb,

        nm,

        fail_style,

        rows = fail_rows,

        cols = status_col,

        gridExpand = TRUE,

        stack = TRUE
      )
    }
  }
}

setColWidths(
  wb,
  "All_Audit_Checks",
  cols = 2,
  widths = 65
)

setColWidths(
  wb,
  "QC_Summary",
  cols = 1,
  widths = 65
)

setColWidths(
  wb,
  "Membership_SHA256",
  cols = 3:4,
  widths = 75
)

setColWidths(
  wb,
  "Limitations",
  cols = 2,
  widths = 110
)

setColWidths(
  wb,
  "Dictionary_Inventory",
  cols = ncol(dictionary_inventory),
  widths = 80
)

output_workbook <- file.path(

  output_dir,

  "08A_Final_Data_Resource_Audit.xlsx"
)

saveWorkbook(

  wb,

  output_workbook,

  overwrite = TRUE
)

# ============================================================
# 38. RECORD SESSION INFORMATION
# ============================================================

writeLines(

  capture.output(
    sessionInfo()
  ),

  file.path(
    output_dir,
    "Session_Info.txt"
  )
)

# ============================================================
# 39. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")

cat("      GBM-CNS5 FINAL DATA RESOURCE AUDIT\n")

cat("============================================\n")

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nPOPULATION COVERAGE\n\n")

print(
  population_coverage,
  row.names = FALSE
)

cat("\nFINAL CLASSIFICATION DISTRIBUTION\n\n")

print(
  classification_total,
  row.names = FALSE
)

cat("\nFROZEN COHORT SUMMARY\n\n")

print(
  cohort_summary,
  row.names = FALSE
)

cat("\nMEMBERSHIP HASH VALIDATION\n\n")

print(

  membership_hashes[, c(
    "Cohort",
    "Patients",
    "Status"
  )],

  row.names = FALSE
)

cat("\nDIAGNOSTIC EVIDENCE ROUTES\n\n")

print(
  route_summary,
  row.names = FALSE
)

cat("\nBENCHMARKING SUMMARY\n\n")

print(
  benchmark_summary,
  row.names = FALSE
)

cat("\nTHREE-STUDY OVERLAP\n\n")

print(
  three_study_overlap,
  row.names = FALSE
)

cat("\nRESOURCE EXPORT VALIDATION\n\n")

print(
  export_membership,
  row.names = FALSE
)

cat("\nFAILED CHECKS\n\n")

if (nrow(failed_checks)) {

  print(
    failed_checks,
    row.names = FALSE
  )

} else {

  cat("None\n")
}

cat("\nOUTPUT WORKBOOK:\n")

cat(
  output_workbook,
  "\n"
)

cat("\nPUBLICATION SCOPE:\n")

cat(
  "Data Descriptor and reproducible",
  "GBM classification workflow.\n"
)

cat(
  "No survival analysis or biological",
  "validation performed.\n"
)

cat(
  "Original frozen resource files",
  "remain unchanged.\n"
)

if (nrow(critical_failures) == 0) {

  cat("\nFINAL RESOURCE AUDIT: PASS\n")

  cat(
    "Proceed to publication figures",
    "and documentation.\n"
  )

} else {

  cat("\nFINAL RESOURCE AUDIT: REVIEW REQUIRED\n")

  cat(
    "Inspect failed checks before",
    "publication preparation.\n"
  )
}

cat("============================================\n")
