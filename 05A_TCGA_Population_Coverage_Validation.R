
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 05A_TCGA_Population_Coverage_Validation.R
#
# PURPOSE:
# Validate population coverage against the official
# GDC TCGA-GBM and TCGA-LGG case inventory.
#
# Existing GBM classifications remain unchanged.
# No genomic data downloads are required.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(dplyr)
library(httr2)
library(jsonlite)
library(openxlsx)

options(stringsAsFactors = FALSE)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

input_file <- paste0(
  "04_Classification/",
  "GBM_CNS5_Classified_Master.rds"
)

raw_dir <- "01_Raw_Data/GDC_Case_Inventory"

output_dir <- "05_Validation/Population_Coverage"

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

stopifnot(file.exists(input_file))

master <- readRDS(input_file)

stopifnot(
  !anyDuplicated(master$Patient_ID),
  !anyNA(master$Patient_ID)
)

# ============================================================
# 2. DEFINE GDC API
# ============================================================

gdc_endpoint <- "https://api.gdc.cancer.gov/cases"

projects <- c(
  "TCGA-GBM",
  "TCGA-LGG"
)

retrieval_date <- as.character(
  Sys.Date()
)

# ============================================================
# 3. FUNCTION TO RETRIEVE GDC CASE INVENTORY
# ============================================================

retrieve_gdc_cases <- function(project_id) {

  cat("\n========================================\n")
  cat("Retrieving:", project_id, "\n")
  cat("========================================\n")

  filters <- list(

    op = "in",

    content = list(

      field = "project.project_id",

      value = list(project_id)
    )
  )

  filter_json <- toJSON(
    filters,
    auto_unbox = TRUE
  )

  page_size <- 500L

  offset <- 0L

  pages <- list()

  expected_total <- NULL

  page_number <- 1L

  repeat {

    request_object <- request(
      gdc_endpoint
    ) %>%
      req_url_query(

        filters = filter_json,

        fields = paste(
          c(
            "case_id",
            "submitter_id",
            "project.project_id",
            "disease_type",
            "primary_site"
          ),
          collapse = ","
        ),

        format = "JSON",

        size = page_size,

        from = offset,

        sort = "submitter_id:asc"
      ) %>%
      req_timeout(120) %>%
      req_retry(max_tries = 3)

    response <- req_perform(
      request_object
    )

    raw_json <- resp_body_string(
      response
    )

    # Preserve the original GDC response.

    writeLines(

      raw_json,

      file.path(

        raw_dir,

        paste0(
          project_id,
          "_Page_",
          page_number,
          ".json"
        )
      )
    )

    result <- fromJSON(
      raw_json,
      flatten = TRUE
    )

    hits <- result$data$hits

    pagination <- result$data$pagination

    if (is.null(pagination$total)) {
      stop("GDC pagination total unavailable.")
    }

    if (is.null(expected_total)) {

      expected_total <- as.integer(
        pagination$total
      )

    } else {

      stopifnot(
        expected_total ==
          as.integer(pagination$total)
      )
    }

    if (
      is.null(hits) ||
      nrow(hits) == 0
    ) {

      if (offset < expected_total) {
        stop("Incomplete GDC case retrieval.")
      }

      break
    }

    pages[[page_number]] <- hits

    retrieved <- sum(
      vapply(
        pages,
        nrow,
        integer(1)
      )
    )

    cat(
      "Retrieved:",
      retrieved,
      "of",
      expected_total,
      "cases\n"
    )

    offset <- offset + nrow(hits)

    if (retrieved >= expected_total) {
      break
    }

    page_number <- page_number + 1L
  }

  cases <- bind_rows(pages)

  stopifnot(
    nrow(cases) == expected_total
  )

  required_fields <- c(
    "case_id",
    "submitter_id",
    "project.project_id"
  )

  stopifnot(
    all(required_fields %in% names(cases))
  )

  cases <- cases %>%
    transmute(

      Patient_ID = toupper(
        trimws(submitter_id)
      ),

      GDC_Case_ID = case_id,

      GDC_Project = project.project_id,

      GDC_Disease_Type = disease_type,

      GDC_Primary_Site = primary_site,

      Retrieval_Date = retrieval_date
    )

  stopifnot(

    !anyNA(cases$Patient_ID),

    !anyDuplicated(cases$GDC_Case_ID),

    !anyDuplicated(cases$Patient_ID),

    all(cases$GDC_Project == project_id),

    all(
      grepl(
        "^TCGA-[A-Z0-9]{2}-[A-Z0-9]{4}$",
        cases$Patient_ID
      )
    )
  )

  cat(
    "\nCompleted:",
    project_id,
    "-",
    nrow(cases),
    "unique patients\n"
  )

  return(cases)
}

# ============================================================
# 4. RETRIEVE GBM AND LGG CASE INVENTORIES
# ============================================================

gdc_results <- lapply(
  projects,
  retrieve_gdc_cases
)

names(gdc_results) <- projects

gdc_cases <- bind_rows(
  gdc_results
)

# ============================================================
# 5. GDC PATIENT QUALITY CONTROL
# ============================================================

stopifnot(

  !anyDuplicated(gdc_cases$Patient_ID),

  !anyDuplicated(gdc_cases$GDC_Case_ID),

  !anyNA(gdc_cases$Patient_ID)
)

write.csv(

  gdc_cases,

  file.path(
    raw_dir,
    "GDC_TCGA_GBM_LGG_Case_Inventory.csv"
  ),

  row.names = FALSE,

  na = ""
)

saveRDS(

  gdc_cases,

  file.path(
    raw_dir,
    "GDC_TCGA_GBM_LGG_Case_Inventory.rds"
  )
)

# ============================================================
# 6. PREPARE EXISTING STUDY POPULATION
# ============================================================

study_patients <- master %>%
  transmute(

    Patient_ID,

    Study_Project = paste0(
      "TCGA-",
      TCGA_Project
    ),

    GBM_CNS5_Classification,

    Cohort_CNS5_GBM_Supported,

    Cohort_CNS5_Update11_Conservative,

    Cohort_CNS5_Expanded
  )

stopifnot(

  !anyDuplicated(
    study_patients$Patient_ID
  ),

  all(
    study_patients$Study_Project %in%
      projects
  )
)

# ============================================================
# 7. COMPARE GDC AND STUDY POPULATIONS
# ============================================================

population_comparison <- full_join(

  gdc_cases,

  study_patients,

  by = "Patient_ID"

) %>%
  mutate(

    Present_in_GDC =
      !is.na(GDC_Case_ID),

    Present_in_Study =
      !is.na(Study_Project),

    Project_Mismatch =

      Present_in_GDC &

      Present_in_Study &

      GDC_Project != Study_Project,

    Coverage_Status = case_when(

      Project_Mismatch ~
        "Project_mismatch",

      Present_in_GDC &
        Present_in_Study ~
        "Present_in_both",

      Present_in_GDC &
        !Present_in_Study ~
        "GDC_only",

      !Present_in_GDC &
        Present_in_Study ~
        "Study_only",

      TRUE ~ "Review_required"
    )
  )

# ============================================================
# 8. IDENTIFY MISSING AND DISCORDANT PATIENTS
# ============================================================

gdc_only <- population_comparison %>%
  filter(
    Coverage_Status == "GDC_only"
  )

study_only <- population_comparison %>%
  filter(
    Coverage_Status == "Study_only"
  )

project_mismatches <- population_comparison %>%
  filter(
    Coverage_Status == "Project_mismatch"
  )

matched_patients <- population_comparison %>%
  filter(
    Coverage_Status == "Present_in_both"
  )

# ============================================================
# 9. POPULATION COVERAGE BY TCGA PROJECT
# ============================================================

coverage_summary <- bind_rows(

  lapply(

    projects,

    function(project) {

      gdc_ids <- gdc_cases$Patient_ID[
        gdc_cases$GDC_Project == project
      ]

      study_ids <- study_patients$Patient_ID[
        study_patients$Study_Project == project
      ]

      matched_ids <- intersect(
        gdc_ids,
        study_ids
      )

      missing_ids <- setdiff(
        gdc_ids,
        study_ids
      )

      extra_ids <- setdiff(
        study_ids,
        gdc_ids
      )

      data.frame(

        TCGA_Project = project,

        GDC_Total = length(gdc_ids),

        Study_Total = length(study_ids),

        Matched_Patients = length(
          matched_ids
        ),

        GDC_Not_Represented = length(
          missing_ids
        ),

        Study_Not_in_Project = length(
          extra_ids
        ),

        Coverage_Percent = if (
          length(gdc_ids) > 0
        ) {

          round(
            100 * length(matched_ids) /
              length(gdc_ids),
            2
          )

        } else {
          NA_real_
        }
      )
    }
  )
)

total_summary <- data.frame(

  TCGA_Project = "TOTAL",

  GDC_Total = nrow(gdc_cases),

  Study_Total = nrow(study_patients),

  Matched_Patients = nrow(matched_patients),

  GDC_Not_Represented = sum(
    coverage_summary$GDC_Not_Represented
  ),

  Study_Not_in_Project = sum(
    coverage_summary$Study_Not_in_Project
  ),

  Coverage_Percent = round(

    100 * nrow(matched_patients) /
      nrow(gdc_cases),

    2
  )
)

coverage_summary <- bind_rows(
  coverage_summary,
  total_summary
)

# ============================================================
# 10. VALIDATE EXISTING CLASSIFICATION COVERAGE
# ============================================================

classification_coverage <- population_comparison %>%
  filter(
    Present_in_Study
  ) %>%
  group_by(
    Study_Project,
    GBM_CNS5_Classification
  ) %>%
  summarise(

    Study_Patients = n(),

    Matched_to_GDC = sum(
      Coverage_Status == "Present_in_both"
    ),

    Not_Matched_to_GDC = sum(
      Coverage_Status != "Present_in_both"
    ),

    .groups = "drop"
  )

# ============================================================
# 11. VALIDATE PRINCIPAL SUPPORTED COHORT
# ============================================================

supported_coverage <- population_comparison %>%
  filter(
    Cohort_CNS5_GBM_Supported %in% TRUE
  )

supported_summary <- supported_coverage %>%
  group_by(Study_Project) %>%
  summarise(

    Supported_GBM = n(),

    Matched_to_GDC = sum(
      Coverage_Status == "Present_in_both"
    ),

    Unmatched_or_Discordant = sum(
      Coverage_Status != "Present_in_both"
    ),

    .groups = "drop"
  )

supported_unmatched <- supported_coverage %>%
  filter(
    Coverage_Status != "Present_in_both"
  )

# ============================================================
# 12. VALIDATE CONSERVATIVE COHORT
# ============================================================

conservative_coverage <- population_comparison %>%
  filter(
    Cohort_CNS5_Update11_Conservative %in% TRUE
  )

conservative_summary <- conservative_coverage %>%
  group_by(Study_Project) %>%
  summarise(

    Conservative_GBM = n(),

    Matched_to_GDC = sum(
      Coverage_Status == "Present_in_both"
    ),

    Unmatched_or_Discordant = sum(
      Coverage_Status != "Present_in_both"
    ),

    .groups = "drop"
  )

# ============================================================
# 13. DOCUMENT CASES NOT ASSESSED
# ============================================================

# Patients absent from our existing evidence matrix
# have not been classified.
#
# They must not be automatically assigned
# as provisional, unresolved or non-GBM.

not_assessed <- gdc_only %>%
  select(

    Patient_ID,

    GDC_Case_ID,

    GDC_Project,

    GDC_Disease_Type,

    GDC_Primary_Site

  ) %>%
  mutate(

    Assessment_Status =
      "Not_assessed_in_existing_dataset",

    Reason =
      "Absent from initial integrated evidence population"
  )

# ============================================================
# 14. OVERALL QUALITY CONTROL
# ============================================================

stopifnot(

  sum(
    population_comparison$Present_in_GDC
  ) == nrow(gdc_cases),

  sum(
    population_comparison$Present_in_Study
  ) == nrow(study_patients),

  nrow(supported_coverage) == sum(
    master$Cohort_CNS5_GBM_Supported
  ),

  nrow(conservative_coverage) == sum(
    master$Cohort_CNS5_Update11_Conservative
  )
)

qc_summary <- data.frame(

  Metric = c(

    "GDC_unique_patients",

    "Study_unique_patients",

    "Matched_patients",

    "GDC_only_patients",

    "Study_only_patients",

    "Project_mismatches",

    "Duplicate_GDC_patient_IDs",

    "Duplicate_study_patient_IDs",

    "Supported_GBM_patients",

    "Supported_GBM_matched_to_GDC",

    "Supported_GBM_unmatched_or_discordant",

    "Conservative_GBM_patients",

    "Conservative_GBM_matched_to_GDC",

    "Existing_classifications_changed"
  ),

  Count = c(

    nrow(gdc_cases),

    nrow(study_patients),

    nrow(matched_patients),

    nrow(gdc_only),

    nrow(study_only),

    nrow(project_mismatches),

    sum(
      duplicated(gdc_cases$Patient_ID)
    ),

    sum(
      duplicated(study_patients$Patient_ID)
    ),

    nrow(supported_coverage),

    sum(
      supported_coverage$Coverage_Status ==
        "Present_in_both"
    ),

    nrow(supported_unmatched),

    nrow(conservative_coverage),

    sum(
      conservative_coverage$Coverage_Status ==
        "Present_in_both"
    ),

    0
  )
)

# ============================================================
# 15. DOCUMENT DATA PROVENANCE
# ============================================================

data_sources <- data.frame(

  Source = c(

    "NCI Genomic Data Commons",

    "GBM-CNS5 Step 4 classification"
  ),

  Location = c(

    gdc_endpoint,

    input_file
  ),

  Retrieval_Date = c(

    retrieval_date,

    NA_character_
  ),

  Description = c(

    paste(
      "All publicly returned cases from",
      "TCGA-GBM and TCGA-LGG;",
      "no molecular availability filters"
    ),

    paste(
      "Existing classified patient population;",
      "original assignments unchanged"
    )
  )
)

# ============================================================
# 16. PREPARE REPORT TABLES
# ============================================================

report_tables <- list(

  QC_Summary =
    qc_summary,

  Population_Coverage =
    coverage_summary,

  Classification_Coverage =
    classification_coverage,

  Supported_GBM_Coverage =
    supported_summary,

  Conservative_Coverage =
    conservative_summary,

  GDC_Only =
    gdc_only,

  Study_Only =
    study_only,

  Project_Mismatches =
    project_mismatches,

  Supported_Unmatched =
    supported_unmatched,

  Not_Assessed =
    not_assessed,

  GDC_Case_Inventory =
    gdc_cases,

  Patient_Coverage =
    population_comparison,

  Supported_Patient_Coverage =
    supported_coverage,

  Data_Sources =
    data_sources
)

# ============================================================
# 17. EXPORT CSV FILES
# ============================================================

for (table_name in names(report_tables)) {

  write.csv(

    report_tables[[table_name]],

    file.path(

      output_dir,

      paste0(
        table_name,
        ".csv"
      )
    ),

    row.names = FALSE,

    na = ""
  )
}

saveRDS(

  report_tables,

  file.path(
    output_dir,
    "TCGA_Population_Coverage_Validation.rds"
  )
)

# ============================================================
# 18. GENERATE EXCEL REPORT
# ============================================================

output_workbook <- file.path(

  output_dir,

  "05A_TCGA_Population_Coverage_Validation.xlsx"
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

  setRowHeights(

    wb,

    table_name,

    rows = 1,

    heights = 35
  )
}

saveWorkbook(

  wb,

  output_workbook,

  overwrite = TRUE
)

# ============================================================
# 19. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")

cat("       TCGA POPULATION COVERAGE REPORT\n")

cat("============================================\n")

cat("\nGDC RETRIEVAL DATE:\n")

cat(retrieval_date, "\n")

cat("\nPOPULATION COVERAGE\n\n")

print(
  coverage_summary,
  row.names = FALSE
)

cat("\nQUALITY CONTROL\n\n")

print(
  qc_summary,
  row.names = FALSE
)

cat("\nSUPPORTED GBM COHORT COVERAGE\n\n")

print(

  as.data.frame(
    supported_summary
  ),

  row.names = FALSE
)

cat("\nCONSERVATIVE GBM COHORT COVERAGE\n\n")

print(

  as.data.frame(
    conservative_summary
  ),

  row.names = FALSE
)

cat("\nGDC PATIENTS NOT PREVIOUSLY ASSESSED\n\n")

if (nrow(not_assessed) == 0) {

  cat("None\n")

} else {

  print(

    as.data.frame(
      not_assessed
    ),

    row.names = FALSE
  )
}

cat("\nOVERALL COVERAGE DECISION:\n")

if (

  nrow(gdc_only) == 0 &&

  nrow(study_only) == 0 &&

  nrow(project_mismatches) == 0

) {

  cat(
    "Complete agreement with retrieved",
    "GDC case inventory.\n"
  )

} else {

  cat(
    "Population differences identified.",
    "Review required before claiming",
    "complete TCGA coverage.\n"
  )
}

cat("\nOUTPUT WORKBOOK:\n")

cat(output_workbook, "\n")

cat("\nIMPORTANT:\n")

cat(
  "Existing GBM classifications remain unchanged.\n"
)

cat(
  "No provisional patient has been",
  "promoted to supported GBM.\n"
)

cat(
  "No additional molecular evidence",
  "has been inferred.\n"
)

cat(
  "Population coverage is assessed",
  "against the retrieved GDC inventory.\n"
)

cat(
  "\nTCGA POPULATION COVERAGE VALIDATION",
  "COMPLETED SUCCESSFULLY\n"
)

cat("============================================\n")
