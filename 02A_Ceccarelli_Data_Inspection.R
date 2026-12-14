
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 02A_Ceccarelli_Data_Inspection.R
#
# PURPOSE:
# Extract and inspect Ceccarelli TCGA molecular data.
#
# REFERENCE:
# Ceccarelli et al. (2016). Cell, 164(3), 550-563.
# DOI: 10.1016/j.cell.2015.12.028
#
# No WHO CNS5 classification is performed at this stage.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(readxl)
library(openxlsx)
library(dplyr)
library(stringr)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

input_file <- paste0(
  "01_Raw_Data/Ceccarelli/",
  "NIHMS746836-supplement-8.xlsx"
)

output_dir <- "02_Processed_Data/Ceccarelli_Inspection"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!file.exists(input_file)) {
  stop("Ceccarelli workbook not found.")
}

# ============================================================
# 2. READ TCGA DISCOVERY DATASET
# ============================================================

primary_sheet <- "S1A. TCGA discovery dataset"

tcga <- read_excel(
  input_file,
  sheet = primary_sheet,
  skip = 1,
  col_types = "text",
  .name_repair = "unique"
)

tcga <- as.data.frame(tcga)

original_rows <- nrow(tcga)
original_columns <- ncol(tcga)

cat("\nOriginal rows:", original_rows, "\n")
cat("Original columns:", original_columns, "\n")

cat("\nAvailable columns:\n")
print(names(tcga))

# ============================================================
# 3. IDENTIFY PATIENT BARCODE COLUMN
# ============================================================

barcode_pattern <- "TCGA-[A-Z0-9]{2}-[A-Z0-9]{4}"

barcode_counts <- vapply(
  tcga,
  function(x) {
    sum(
      grepl(
        barcode_pattern,
        toupper(trimws(as.character(x)))
      ),
      na.rm = TRUE
    )
  },
  numeric(1)
)

if (max(barcode_counts) == 0) {
  stop("No TCGA patient identifier column found.")
}

best_candidates <- names(barcode_counts)[
  barcode_counts == max(barcode_counts)
]

if (length(best_candidates) != 1) {
  stop(
    paste(
      "Multiple candidate barcode columns:",
      paste(best_candidates, collapse = "; ")
    )
  )
}

patient_id_column <- best_candidates[1]

cat("\nPatient identifier column:\n")
cat(patient_id_column, "\n")

patient_ids <- str_extract(
  toupper(
    trimws(
      as.character(tcga[[patient_id_column]])
    )
  ),
  barcode_pattern
)

valid_patient <- !is.na(patient_ids)

nonpatient_rows <- tcga[
  !valid_patient,
  ,
  drop = FALSE
]

tcga_patients <- tcga[
  valid_patient,
  ,
  drop = FALSE
]

tcga_patients$Patient_ID <- patient_ids[valid_patient]

tcga_patients <- tcga_patients %>%
  relocate(Patient_ID)

# ============================================================
# 4. PATIENT IDENTIFIER QUALITY CONTROL
# ============================================================

patient_frequency <- table(
  tcga_patients$Patient_ID
)

duplicate_ids <- names(
  patient_frequency[patient_frequency > 1]
)

duplicate_patients <- tcga_patients %>%
  filter(Patient_ID %in% duplicate_ids)

patient_qc <- data.frame(
  Metric = c(
    "Original_data_rows",
    "Original_data_columns",
    "Valid_TCGA_patient_rows",
    "Nonpatient_rows",
    "Unique_TCGA_patients",
    "Duplicate_patient_IDs",
    "Rows_with_duplicate_IDs"
  ),
  Value = c(
    original_rows,
    original_columns,
    nrow(tcga_patients),
    nrow(nonpatient_rows),
    length(unique(tcga_patients$Patient_ID)),
    length(duplicate_ids),
    nrow(duplicate_patients)
  )
)

cat("\nPATIENT IDENTIFIER QC\n\n")

print(
  patient_qc,
  row.names = FALSE
)

if (nrow(tcga_patients) == 0) {
  stop("No valid TCGA patient records.")
}

if (length(duplicate_ids) > 0) {
  stop("Duplicate patient IDs detected. Review required.")
}

# ============================================================
# 5. DEFINE MISSING VALUE TOKENS
# ============================================================

missing_tokens <- c(
  "",
  "NA",
  "N/A",
  "NAN",
  "NULL",
  "UNKNOWN",
  "NOT AVAILABLE",
  "NOT REPORTED",
  "NOT EVALUATED",
  "NOT TESTED",
  "NOT ASSESSED",
  "[NOT AVAILABLE]",
  "[NOT EVALUATED]",
  "--",
  "-"
)

clean_for_inspection <- function(x) {

  x <- trimws(as.character(x))

  missing_index <- !is.na(x) &
    toupper(x) %in% missing_tokens

  x[missing_index] <- NA_character_

  return(x)
}

# ============================================================
# 6. INSPECT DATA AVAILABILITY FOR ALL COLUMNS
# ============================================================

column_availability <- bind_rows(
  lapply(
    names(tcga_patients),
    function(column) {

      values <- clean_for_inspection(
        tcga_patients[[column]]
      )

      available <- sum(!is.na(values))
      missing <- sum(is.na(values))

      data.frame(
        Column_Name = column,
        Total_Patients = nrow(tcga_patients),
        Available_Rows = available,
        Missing_Rows = missing,
        Available_Percentage = round(
          100 * available / nrow(tcga_patients),
          2
        ),
        Unique_Nonmissing_Values = length(
          unique(values[!is.na(values)])
        )
      )
    }
  )
)

# ============================================================
# 7. IDENTIFY RELEVANT MOLECULAR AND CLINICAL COLUMNS
# ============================================================

marker_patterns <- c(
  IDH = "idh",
  TERT = "tert",
  Codeletion_1p19q = "1p.?19q|codel|codelet",
  EGFR = "egfr",
  Chromosome_7_10 =
    "chr.?7|chr.?10|chromosome.?7|chromosome.?10",
  Histone_H3 =
    "histone|h3f3a|hist1h3|h3-3a|h3c[0-9]",
  Histology = "histolog|diagnos",
  Grade = "grade",
  Age = "age",
  Sex = "gender|^sex$",
  Survival = "survival|vital|death|follow.up",
  Methylation = "methyl|g.cimp",
  MGMT = "mgmt",
  ATRX = "atrx",
  DAXX = "daxx",
  BRAF = "braf",
  Subtype = "subtype|transcriptome",
  Necrosis = "necrosis|necrotic",
  Microvascular_Proliferation =
    "microvascular|vascular.prolif",
  Tumour_Purity = "purity"
)

marker_results <- list()

for (marker in names(marker_patterns)) {

  matched_columns <- names(tcga_patients)[
    grepl(
      marker_patterns[[marker]],
      names(tcga_patients),
      ignore.case = TRUE
    )
  ]

  if (length(matched_columns) > 0) {

    marker_results[[marker]] <- data.frame(
      Marker = marker,
      Column_Name = matched_columns
    )
  }
}

candidate_markers <- bind_rows(marker_results)

if (nrow(candidate_markers) == 0) {
  stop("No candidate molecular columns found.")
}

candidate_markers <- candidate_markers %>%
  left_join(
    column_availability,
    by = "Column_Name"
  )

# ============================================================
# 8. INSPECT ORIGINAL MARKER VALUES
# ============================================================

marker_value_results <- list()

for (column in unique(candidate_markers$Column_Name)) {

  values <- as.character(
    tcga_patients[[column]]
  )

  unique_n <- length(
    unique(values[!is.na(values)])
  )

  if (unique_n <= 100) {

    values[is.na(values)] <- "<R_NA>"

    freq <- table(values)

    if (length(freq) > 0) {

      marker_value_results[[column]] <- data.frame(
        Column_Name = column,
        Original_Value = names(freq),
        Frequency = as.integer(freq),
        Percentage = round(
          100 * as.integer(freq) /
            nrow(tcga_patients),
          2
        )
      )
    }
  }
}

marker_values <- bind_rows(marker_value_results)

# ============================================================
# 9. BASIC DATA PROVENANCE
# ============================================================

# File checksum verification is deferred until final release.
# No file metadata or ownership queries are performed.

file_manifest <- data.frame(
  File_Name = basename(input_file),
  Local_File = input_file,
  Publication = "Ceccarelli et al. 2016",
  DOI = "10.1016/j.cell.2015.12.028",
  Supplementary_Table = "Table S1",
  Primary_Worksheet = primary_sheet,
  Inspection_Date = as.character(Sys.Date()),
  SHA256 = NA_character_,
  Notes = "Checksum verification deferred until final release."
)

# ============================================================
# 10. PREPARE PRIORITY DIAGNOSTIC MARKER SUMMARY
# ============================================================

priority_markers <- candidate_markers %>%
  filter(
    Marker %in% c(
      "IDH",
      "TERT",
      "Codeletion_1p19q",
      "EGFR",
      "Chromosome_7_10",
      "Histone_H3",
      "Histology",
      "Grade",
      "Age",
      "Necrosis",
      "Microvascular_Proliferation",
      "Methylation"
    )
  )

# ============================================================
# 11. EXPORT RAW PATIENT DATA
# ============================================================

write.csv(
  tcga_patients,
  file.path(
    output_dir,
    "Ceccarelli_TCGA_Discovery_Raw_Extract.csv"
  ),
  row.names = FALSE,
  na = ""
)

saveRDS(
  tcga_patients,
  file.path(
    output_dir,
    "Ceccarelli_TCGA_Discovery_Raw_Extract.rds"
  )
)

# ============================================================
# 12. PREPARE INSPECTION REPORTS
# ============================================================

inspection_tables <- list(
  File_Manifest = file_manifest,
  TCGA_Patient_QC = patient_qc,
  TCGA_Column_Availability = column_availability,
  TCGA_Candidate_Markers = candidate_markers,
  TCGA_Marker_Values = marker_values,
  Priority_Diagnostic_Markers = priority_markers,
  TCGA_Duplicate_Patients = duplicate_patients,
  TCGA_Nonpatient_Rows = nonpatient_rows
)

# ============================================================
# 13. EXPORT CSV REPORTS
# ============================================================

for (table_name in names(inspection_tables)) {

  write.csv(
    inspection_tables[[table_name]],
    file.path(
      output_dir,
      paste0(table_name, ".csv")
    ),
    row.names = FALSE,
    na = ""
  )
}

# ============================================================
# 14. EXPORT CONSOLIDATED EXCEL REPORT
# ============================================================

output_workbook <- file.path(
  output_dir,
  "02A_Ceccarelli_Inspection_Report.xlsx"
)

wb <- createWorkbook()

header_style <- createStyle(
  fontColour = "#FFFFFF",
  fgFill = "#203864",
  textDecoration = "bold",
  wrapText = TRUE,
  valign = "center"
)

for (table_name in names(inspection_tables)) {

  addWorksheet(wb, table_name)

  tab <- inspection_tables[[table_name]]

  if (ncol(tab) > 0) {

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

    setRowHeights(
      wb,
      table_name,
      rows = 1,
      heights = 32
    )

  } else {

    writeData(
      wb,
      table_name,
      "No records detected."
    )
  }
}

saveWorkbook(
  wb,
  output_workbook,
  overwrite = TRUE
)

# ============================================================
# 15. SAVE INSPECTION RESULTS
# ============================================================

saveRDS(
  inspection_tables,
  file.path(
    output_dir,
    "Ceccarelli_Inspection.rds"
  )
)

# ============================================================
# 16. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")
cat("    CECCARELLI DATA INSPECTION REPORT\n")
cat("============================================\n")

cat("\nProject: GBM-CNS5\n")

cat("Original patient rows:", original_rows, "\n")

cat("Original data columns:", original_columns, "\n")

cat(
  "Valid TCGA patients:",
  nrow(tcga_patients),
  "\n"
)

cat(
  "Unique patient IDs:",
  length(unique(tcga_patients$Patient_ID)),
  "\n"
)

cat(
  "Duplicate patient IDs:",
  length(duplicate_ids),
  "\n"
)

cat(
  "Nonpatient rows:",
  nrow(nonpatient_rows),
  "\n"
)

cat(
  "Candidate marker-column matches:",
  nrow(candidate_markers),
  "\n"
)

cat("\nPRIORITY DIAGNOSTIC MARKERS\n\n")

print(
  priority_markers[
    ,
    c(
      "Marker",
      "Column_Name",
      "Available_Rows",
      "Missing_Rows",
      "Available_Percentage"
    )
  ],
  row.names = FALSE
)

cat("\nOUTPUT WORKBOOK:\n")
cat(output_workbook, "\n")

cat("\nSHA256 verification: Deferred\n")

cat("WHO CNS5 classification: Not performed\n")

cat("\nINSPECTION COMPLETED SUCCESSFULLY\n")

cat("============================================\n")
