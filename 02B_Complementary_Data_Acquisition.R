
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 02B_Complementary_Data_Acquisition.R
#
# PURPOSE:
# Acquire complementary TCGA PanCancer Atlas data
# from cBioPortal for WHO CNS5 GBM classification.
#
# No patient classification is performed at this stage.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(data.table)
library(dplyr)
library(openxlsx)
library(stringr)

options(stringsAsFactors = FALSE)
options(timeout = 1800)

# ============================================================
# 1. INPUT AND OUTPUT DIRECTORIES
# ============================================================

raw_dir <- "01_Raw_Data/cBioPortal"

output_dir <- "02_Processed_Data/cBioPortal_Inspection"

dir.create(
  raw_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

ceccarelli_file <- paste0(
  "02_Processed_Data/Ceccarelli_Inspection/",
  "Ceccarelli_TCGA_Discovery_Raw_Extract.csv"
)

if (!file.exists(ceccarelli_file)) {
  stop("Ceccarelli extracted dataset not found.")
}

ceccarelli <- fread(
  ceccarelli_file,
  data.table = FALSE
)

if (!"Patient_ID" %in% names(ceccarelli)) {
  stop("Patient_ID column missing from Ceccarelli dataset.")
}

# ============================================================
# 2. DEFINE TCGA STUDIES
# ============================================================

studies <- c(
  GBM = "gbm_tcga_pan_can_atlas_2018",
  LGG = "lgg_tcga_pan_can_atlas_2018"
)

base_url <- "https://datahub.assets.cbioportal.org/"

# ============================================================
# 3. DOWNLOAD AND EXTRACT STUDY ARCHIVES
# ============================================================

# Use a local temporary directory for downloads
# and archive extraction.

local_work <- tempfile("GBMCNS5_")

dir.create(local_work)

study_directories <- list()

source_records <- list()

for (project in names(studies)) {

  study_id <- studies[[project]]

  archive_name <- paste0(
    study_id,
    ".tar.gz"
  )

  archive_path <- file.path(
    raw_dir,
    archive_name
  )

  download_url <- paste0(
    base_url,
    archive_name
  )

  cat("\n========================================\n")
  cat("Study:", study_id, "\n")
  cat("========================================\n")

  if (!file.exists(archive_path)) {

    local_archive <- file.path(
      local_work,
      archive_name
    )

    cat("Downloading study archive...\n")

    status <- download.file(
      url = download_url,
      destfile = local_archive,
      mode = "wb",
      method = "libcurl"
    )

    if (status != 0) {
      stop("Download failed: ", study_id)
    }

    copied <- file.copy(
      local_archive,
      archive_path,
      overwrite = FALSE
    )

    if (!copied) {
      stop("Unable to save archive: ", archive_path)
    }

  } else {

    cat("Existing archive found. Download skipped.\n")

  }

  study_dir <- file.path(
    raw_dir,
    study_id
  )

  dir.create(
    study_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  # Create a local copy for archive extraction

  local_archive <- file.path(
    local_work,
    paste0("extract_", archive_name)
  )

  copied <- file.copy(
    archive_path,
    local_archive,
    overwrite = TRUE
  )

  if (!copied) {
    stop("Unable to copy archive for extraction.")
  }

  archive_members <- untar(
    local_archive,
    list = TRUE
  )

  # Select only relevant study files.
  # Expression and methylation matrices are not required.

  selected_members <- archive_members[
    basename(archive_members) %in% c(
      "data_mutations.txt",
      "data_cna.txt",
      "data_CNA.txt",
      "data_clinical_patient.txt",
      "data_clinical_sample.txt",
      "meta_mutations.txt",
      "meta_cna.txt",
      "meta_CNA.txt",
      "meta_study.txt",
      "cases_sequenced.txt",
      "cases_cna.txt",
      "cases_all.txt",
      "LICENSE"
    )
  ]

  if (length(selected_members) == 0) {
    stop("No relevant files found in: ", archive_name)
  }

  cat("Extracting selected data files...\n")

  untar(
    local_archive,
    files = selected_members,
    exdir = study_dir
  )

  study_directories[[project]] <- study_dir

  source_records[[project]] <- data.frame(
    Project = project,
    Study_ID = study_id,
    Source_URL = download_url,
    Archive = archive_path,
    Inspection_Date = as.character(Sys.Date()),
    Source = "cBioPortal TCGA PanCancer Atlas"
  )
}

# ============================================================
# 4. HELPER FUNCTIONS
# ============================================================

find_study_file <- function(directory,
                            filename,
                            required = TRUE) {

  files <- list.files(
    directory,
    recursive = TRUE,
    full.names = TRUE
  )

  matches <- files[
    tolower(basename(files)) ==
      tolower(filename)
  ]

  if (length(matches) == 0) {

    if (required) {
      stop("Required file missing: ", filename)
    }

    return(NA_character_)
  }

  if (length(matches) > 1) {
    stop("Multiple matching files: ", filename)
  }

  matches[1]
}

extract_patient_id <- function(x) {

  str_extract(
    toupper(trimws(as.character(x))),
    "TCGA-[A-Z0-9]{2}-[A-Z0-9]{4}"
  )
}

read_cbio_file <- function(path, header_start) {

  # Read via a temporary local copy to avoid
  # potential network-drive reading problems.

  local_path <- tempfile(
    tmpdir = local_work,
    fileext = ".txt"
  )

  copied <- file.copy(
    path,
    local_path,
    overwrite = TRUE
  )

  if (!copied) {
    stop("Unable to copy input file: ", path)
  }

  fread(
    local_path,
    skip = header_start,
    sep = "\t",
    header = TRUE,
    fill = TRUE,
    quote = "",
    data.table = FALSE
  )
}

read_case_list <- function(path) {

  if (is.na(path)) {
    return(character())
  }

  lines <- readLines(
    path,
    warn = FALSE
  )

  sample_line <- grep(
    "^case_list_ids:",
    lines,
    value = TRUE
  )

  if (length(sample_line) != 1) {
    stop("Unexpected case list structure: ", path)
  }

  ids <- sub(
    "^case_list_ids:\\s*",
    "",
    sample_line
  )

  ids <- unlist(
    strsplit(ids, "[[:space:]]+")
  )

  unique(ids[nzchar(ids)])
}

# ============================================================
# 5. DEFINE GENES FOR DIAGNOSTIC MUTATION SCREENING
# ============================================================

# Include current and historical H3 gene symbols.

target_genes <- c(
  "IDH1",
  "IDH2",
  "H3F3A",
  "H3F3B",
  "H3F3C",
  "H3-3A",
  "H3-3B",
  "H3-3C",
  "HIST1H3A",
  "HIST1H3B",
  "HIST1H3C",
  "HIST1H3D",
  "HIST1H3E",
  "HIST1H3F",
  "HIST1H3G",
  "HIST1H3H",
  "HIST1H3I",
  "HIST1H3J",
  "HIST2H3A",
  "HIST2H3C",
  "HIST2H3D",
  "H3C1",
  "H3C2",
  "H3C3",
  "H3C4",
  "H3C6",
  "H3C7",
  "H3C8",
  "H3C10",
  "H3C11",
  "H3C12",
  "H3C13",
  "H3C14",
  "H3C15",
  "EGFR",
  "TERT",
  "BRAF"
)

# ============================================================
# 6. INITIALIZE RESULTS
# ============================================================

clinical_patient_results <- list()

clinical_sample_results <- list()

mutation_results <- list()

egfr_results <- list()

sequenced_results <- list()

cna_profiled_results <- list()

inventory_results <- list()

coverage_results <- list()

# ============================================================
# 7. READ AND INSPECT STUDY DATA
# ============================================================

for (project in names(study_directories)) {

  directory <- study_directories[[project]]

  cat("\n========================================\n")
  cat("Inspecting project:", project, "\n")
  cat("========================================\n")

  # ----------------------------------------------------------
  # 7A. Patient clinical data
  # ----------------------------------------------------------

  patient_file <- find_study_file(
    directory,
    "data_clinical_patient.txt"
  )

  clinical_patient <- read_cbio_file(
    patient_file,
    "PATIENT_ID"
  )

  stopifnot(
    "PATIENT_ID" %in% names(clinical_patient)
  )

  clinical_patient$Patient_ID <- extract_patient_id(
    clinical_patient$PATIENT_ID
  )

  clinical_patient$TCGA_Project <- project

  clinical_patient_results[[project]] <-
    clinical_patient

  # ----------------------------------------------------------
  # 7B. Sample clinical data
  # ----------------------------------------------------------

  sample_file <- find_study_file(
    directory,
    "data_clinical_sample.txt"
  )

  clinical_sample <- read_cbio_file(
    sample_file,
    "PATIENT_ID"
  )

  stopifnot(
    all(
      c("PATIENT_ID", "SAMPLE_ID") %in%
        names(clinical_sample)
    )
  )

  clinical_sample$Patient_ID <- extract_patient_id(
    clinical_sample$PATIENT_ID
  )

  clinical_sample$TCGA_Project <- project

  clinical_sample_results[[project]] <-
    clinical_sample

  # ----------------------------------------------------------
  # 7C. Somatic mutation data
  # ----------------------------------------------------------

  mutation_file <- find_study_file(
    directory,
    "data_mutations.txt"
  )

  mutations <- read_cbio_file(
    mutation_file,
    "Hugo_Symbol"
  )

  required_mutation_columns <- c(
    "Hugo_Symbol",
    "Tumor_Sample_Barcode"
  )

  stopifnot(
    all(
      required_mutation_columns %in%
        names(mutations)
    )
  )

  target_mutations <- mutations %>%
    filter(
      Hugo_Symbol %in% target_genes
    )

  target_mutations$Patient_ID <-
    extract_patient_id(
      target_mutations$Tumor_Sample_Barcode
    )

  target_mutations$TCGA_Project <- project

  mutation_results[[project]] <-
    target_mutations

  # ----------------------------------------------------------
  # 7D. Sequenced sample list
  # ----------------------------------------------------------

  sequenced_file <- find_study_file(
    directory,
    "cases_sequenced.txt",
    required = FALSE
  )

  sequenced_ids <- read_case_list(
    sequenced_file
  )

  sequenced_samples <- data.frame(
    Sample_ID = sequenced_ids,
    Patient_ID = extract_patient_id(sequenced_ids),
    TCGA_Project = rep(
      project,
      length(sequenced_ids)
    )
  )

  sequenced_results[[project]] <-
    sequenced_samples

  # ----------------------------------------------------------
  # 7E. Discrete copy-number data
  # ----------------------------------------------------------

  cna_file <- find_study_file(
    directory,
    "data_cna.txt"
  )

  cna <- read_cbio_file(
    cna_file,
    "Hugo_Symbol"
  )

  stopifnot(
    "Hugo_Symbol" %in% names(cna)
  )

  egfr <- cna[
    cna$Hugo_Symbol == "EGFR",
    ,
    drop = FALSE
  ]

  if (nrow(egfr) != 1) {
    stop(
      "Expected exactly one EGFR copy-number row: ",
      project
    )
  }

  sample_columns <- names(cna)[
    grepl("^TCGA-", names(cna))
  ]

  if (length(sample_columns) == 0) {
    stop("No TCGA copy-number sample columns found.")
  }

  egfr_long <- data.frame(
    Sample_ID = sample_columns,
    Patient_ID = extract_patient_id(sample_columns),
    EGFR_GISTIC = as.character(
      unlist(
        egfr[, sample_columns, drop = FALSE],
        use.names = FALSE
      )
    ),
    TCGA_Project = project
  )

  egfr_results[[project]] <- egfr_long

  # ----------------------------------------------------------
  # 7F. Copy-number profiled sample list
  # ----------------------------------------------------------

  cna_case_file <- find_study_file(
    directory,
    "cases_cna.txt",
    required = FALSE
  )

  cna_case_ids <- read_case_list(
    cna_case_file
  )

  cna_profiled <- data.frame(
    Sample_ID = cna_case_ids,
    Patient_ID = extract_patient_id(cna_case_ids),
    TCGA_Project = rep(
      project,
      length(cna_case_ids)
    )
  )

  cna_profiled_results[[project]] <-
    cna_profiled

  # ----------------------------------------------------------
  # 7G. Study inventory
  # ----------------------------------------------------------

  inventory_results[[project]] <- data.frame(
    TCGA_Project = project,
    Clinical_Patient_Rows = nrow(clinical_patient),
    Unique_Clinical_Patients = length(
      unique(
        na.omit(clinical_patient$Patient_ID)
      )
    ),
    Clinical_Sample_Rows = nrow(clinical_sample),
    Total_Mutation_Records = nrow(mutations),
    Target_Gene_Mutation_Records = nrow(
      target_mutations
    ),
    Sequenced_Samples = length(sequenced_ids),
    Sequenced_List_Available = !is.na(
      sequenced_file
    ),
    CNA_Samples = length(sample_columns),
    CNA_Case_List_Available = !is.na(
      cna_case_file
    )
  )

  # ----------------------------------------------------------
  # 7H. Compare patient coverage with Ceccarelli
  # ----------------------------------------------------------

  cbio_ids <- unique(
    na.omit(clinical_patient$Patient_ID)
  )

  coverage_results[[project]] <- data.frame(
    TCGA_Project = project,
    Patient_ID = cbio_ids,
    Present_in_Ceccarelli =
      cbio_ids %in% ceccarelli$Patient_ID
  )

  rm(mutations, cna)

  gc()

}

# ============================================================
# 8. COMBINE GBM AND LGG DATA
# ============================================================

clinical_patients <- bind_rows(
  clinical_patient_results
)

clinical_samples <- bind_rows(
  clinical_sample_results
)

target_mutations <- bind_rows(
  mutation_results
)

egfr_copy_number <- bind_rows(
  egfr_results
)

sequenced_samples <- bind_rows(
  sequenced_results
)

cna_profiled_samples <- bind_rows(
  cna_profiled_results
)

study_inventory <- bind_rows(
  inventory_results
)

patient_coverage <- bind_rows(
  coverage_results
)

data_sources <- bind_rows(
  source_records
)

# ============================================================
# 9. MUTATION RECORD SUMMARY
# ============================================================

mutation_summary <- target_mutations %>%
  group_by(TCGA_Project, Hugo_Symbol) %>%
  summarise(
    Mutation_Records = n(),
    Unique_Patients = n_distinct(
      Patient_ID,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# These are observed mutation records.
# Absence of a mutation is not interpreted
# as definitive wildtype status.

# ============================================================
# 10. EGFR COPY-NUMBER SUMMARY
# ============================================================

egfr_summary <- egfr_copy_number %>%
  group_by(
    TCGA_Project,
    EGFR_GISTIC
  ) %>%
  summarise(
    Samples = n(),
    Unique_Patients = n_distinct(
      Patient_ID,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# No final EGFR diagnostic status is assigned here.

# ============================================================
# 11. PATIENT COVERAGE COMPARISON
# ============================================================

ceccarelli_ids <- unique(
  na.omit(ceccarelli$Patient_ID)
)

cbio_ids <- unique(
  na.omit(clinical_patients$Patient_ID)
)

shared_ids <- intersect(
  ceccarelli_ids,
  cbio_ids
)

ceccarelli_only <- setdiff(
  ceccarelli_ids,
  cbio_ids
)

cbio_only <- setdiff(
  cbio_ids,
  ceccarelli_ids
)

all_ids <- union(
  ceccarelli_ids,
  cbio_ids
)

coverage_summary <- data.frame(
  Metric = c(
    "Ceccarelli_unique_patients",
    "cBioPortal_unique_patients",
    "Patients_present_in_both",
    "Ceccarelli_only",
    "cBioPortal_only",
    "Combined_unique_patients"
  ),
  Count = c(
    length(ceccarelli_ids),
    length(cbio_ids),
    length(shared_ids),
    length(ceccarelli_only),
    length(cbio_only),
    length(all_ids)
  )
)

patient_overlap <- data.frame(
  Patient_ID = sort(all_ids),
  Present_in_Ceccarelli =
    sort(all_ids) %in% ceccarelli_ids,
  Present_in_cBioPortal =
    sort(all_ids) %in% cbio_ids
)

# ============================================================
# 12. SAMPLE IDENTIFIER QUALITY CONTROL
# ============================================================

sample_qc <- data.frame(
  Metric = c(
    "Clinical_records_missing_patient_ID",
    "Sample_records_missing_patient_ID",
    "Mutation_records_missing_patient_ID",
    "EGFR_records_missing_patient_ID",
    "Primary_tumour_sample_records",
    "Recurrent_tumour_sample_records"
  ),
  Count = c(
    sum(is.na(clinical_patients$Patient_ID)),
    sum(is.na(clinical_samples$Patient_ID)),
    sum(is.na(target_mutations$Patient_ID)),
    sum(is.na(egfr_copy_number$Patient_ID)),
    sum(
      substr(
        clinical_samples$SAMPLE_ID,
        14,
        15
      ) == "01",
      na.rm = TRUE
    ),
    sum(
      substr(
        clinical_samples$SAMPLE_ID,
        14,
        15
      ) == "02",
      na.rm = TRUE
    )
  )
)

# ============================================================
# 13. EXPORT PROCESSED DATA
# ============================================================

processed_tables <- list(
  Clinical_Patients = clinical_patients,
  Clinical_Samples = clinical_samples,
  Target_Gene_Mutations = target_mutations,
  EGFR_Copy_Number = egfr_copy_number,
  Sequenced_Samples = sequenced_samples,
  CNA_Profiled_Samples = cna_profiled_samples,
  Patient_Overlap = patient_overlap
)

for (table_name in names(processed_tables)) {

  fwrite(
    processed_tables[[table_name]],
    file.path(
      output_dir,
      paste0(table_name, ".csv")
    ),
    na = ""
  )
}

saveRDS(
  processed_tables,
  file.path(
    output_dir,
    "cBioPortal_Processed_Data.rds"
  )
)

# ============================================================
# 14. PREPARE INSPECTION REPORT
# ============================================================

report_tables <- list(
  Data_Sources = data_sources,
  Study_Inventory = study_inventory,
  Patient_Coverage = coverage_summary,
  Sample_QC = sample_qc,
  Mutation_Summary = mutation_summary,
  EGFR_Summary = egfr_summary,
  Patient_Overlap = patient_overlap,
  Patient_Clinical_Columns = data.frame(
    Column_Name = names(clinical_patients)
  ),
  Sample_Clinical_Columns = data.frame(
    Column_Name = names(clinical_samples)
  ),
  Mutation_Columns = data.frame(
    Column_Name = names(target_mutations)
  )
)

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

# ============================================================
# 15. EXPORT CONSOLIDATED EXCEL REPORT
# ============================================================

output_workbook <- file.path(
  output_dir,
  "02B_cBioPortal_Inspection_Report.xlsx"
)

wb <- createWorkbook()

header_style <- createStyle(
  fontColour = "#FFFFFF",
  fgFill = "#203864",
  textDecoration = "bold",
  wrapText = TRUE,
  valign = "center"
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
}

saveWorkbook(
  wb,
  output_workbook,
  overwrite = TRUE
)

# ============================================================
# 16. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")
cat("     COMPLEMENTARY DATA ACQUISITION REPORT\n")
cat("============================================\n")

cat("\nSTUDY INVENTORY\n\n")

print(
  study_inventory,
  row.names = FALSE
)

cat("\nPATIENT COVERAGE\n\n")

print(
  coverage_summary,
  row.names = FALSE
)

cat("\nTARGET GENE MUTATIONS\n\n")

print(
  as.data.frame(mutation_summary),
  row.names = FALSE
)

cat("\nEGFR COPY-NUMBER SUMMARY\n\n")

print(
  as.data.frame(egfr_summary),
  row.names = FALSE
)

cat("\nSAMPLE IDENTIFIER QC\n\n")

print(
  sample_qc,
  row.names = FALSE
)

cat("\nOUTPUT WORKBOOK:\n")
cat(output_workbook, "\n")

cat("\nWHO CNS5 classification: Not performed\n")

cat("\nDATA ACQUISITION COMPLETED SUCCESSFULLY\n")
cat("============================================\n")

# Remove temporary working directory

unlink(
  local_work,
  recursive = TRUE
)
