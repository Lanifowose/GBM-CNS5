# =====================================================
# GBM-CNS5: Example cohort selection
# No reclassification or downstream analyses
# =====================================================

library(readr)

resource_file <- "GBM_CNS5_Final_Patient_Resource.csv"

# Also support the current project directory.
if (!file.exists(resource_file)) {

  resource_file <- file.path(
    "09_Final_Resource",
    "GBM_CNS5_Final_Patient_Resource.csv"
  )
}

stopifnot(file.exists(resource_file))

resource <- read_csv(
  resource_file,
  show_col_types = FALSE,
  guess_max = 1133
)

stopifnot(
  nrow(resource) == 1133,
  ncol(resource) == 50,
  !anyDuplicated(resource$Patient_ID)
)

# Principal GBM
principal <- subset(
  resource, Frozen_Principal_GBM == TRUE
)

# Conservative GBM
conservative <- subset(
  resource, Frozen_Conservative_GBM == TRUE
)

# Provisional GBM
provisional <- subset(
  resource, Frozen_Provisional_GBM == TRUE
)

# Expanded cohort
expanded <- subset(
  resource, Frozen_Expanded_GBM == TRUE
)

# Historical comparators
legacy <- subset(
  resource, Frozen_Legacy_TCGA_GBM == TRUE
)

idh_legacy <- subset(
  resource, Frozen_IDH_WT_Legacy_GBM == TRUE
)

# Recovered LGG patients
recovered <- subset(
  principal,
  GDC_Project == "TCGA-LGG"
)

# Check published cohort sizes
stopifnot(
  nrow(principal) == 387,
  nrow(conservative) == 357,
  nrow(provisional) == 127,
  nrow(expanded) == 514,
  nrow(legacy) == 606,
  nrow(idh_legacy) == 444,
  nrow(recovered) == 48
)

output_dir <- "GBM_CNS5_Example_Outputs"

dir.create(
  output_dir,
  showWarnings = FALSE
)

cohorts <- list(
  Principal_GBM = principal,
  Conservative_GBM = conservative,
  Provisional_GBM = provisional,
  Expanded_GBM = expanded,
  Legacy_TCGA_GBM = legacy,
  IDH_WT_Legacy_GBM = idh_legacy,
  Recovered_LGG = recovered
)

for (nm in names(cohorts)) {

  write.csv(
    cohorts[[nm]]["Patient_ID"],
    file.path(
      output_dir,
      paste0(nm, "_Patient_IDs.csv")
    ),
    row.names = FALSE
  )
}

summary <- data.frame(
  Cohort = names(cohorts),
  Patients = vapply(cohorts, nrow, integer(1))
)

print(summary)

write.csv(
  summary,
  file.path(output_dir, "Cohort_Summary.csv"),
  row.names = FALSE
)

cat("GBM-CNS5 example cohort selection complete.\n")
