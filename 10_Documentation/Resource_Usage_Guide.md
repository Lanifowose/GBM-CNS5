# GBM-CNS5 Resource Usage Guide

## 1. Load the primary resource

```r
library(readr)

resource <- read_csv(
  "GBM_CNS5_Final_Patient_Resource.csv",
  show_col_types = FALSE
)

stopifnot(
  nrow(resource) == 1133,
  ncol(resource) == 50,
  !anyDuplicated(resource$Patient_ID)
)
```

## 2. Select a research cohort

| Cohort | Patients | Selection | Intended_Use |
| --- | --- | --- | --- |
| Principal GBM | 387 | Frozen_Principal_GBM == TRUE | Primary recommended GBM research cohort. |
| Conservative GBM | 357 | Frozen_Conservative_GBM == TRUE | Additional conservative sensitivity subset. |
| Provisional GBM | 127 | Frozen_Provisional_GBM == TRUE | Uncertain cases; supplementary investigations. |
| Expanded GBM | 514 | Frozen_Expanded_GBM == TRUE | Exploratory analyses with explicit uncertainty qualification. |
| Legacy TCGA-GBM | 606 | Frozen_Legacy_TCGA_GBM == TRUE | Historical project-based comparator. |
| IDH-wildtype legacy GBM | 444 | Frozen_IDH_WT_Legacy_GBM == TRUE | Historical curated IDH-wildtype comparator. |
| Recovered TCGA-LGG |  48 | Frozen_Principal_GBM == TRUE & GDC_Project == 'TCGA-LGG' | Supported GBM patients recovered from the original LGG project. |

### Principal GBM cohort

```r
principal <- subset(
  resource,
  Frozen_Principal_GBM == TRUE
)
```

### Conservative GBM subset

```r
conservative <- subset(
  resource,
  Frozen_Conservative_GBM == TRUE
)
```

### Recovered TCGA-LGG patients

```r
recovered <- subset(
  resource,
  Frozen_Principal_GBM == TRUE &
    GDC_Project == "TCGA-LGG"
)
```

## 3. Extract diagnostic evidence

```r
evidence_columns <- c(
  "Patient_ID",
  "GDC_Project",
  "Resolved_IDH_Status",
  "Classification_H3_Status",
  "TERT_Promoter_Status",
  "EGFR_Amplification_Status",
  "Chr7_10_Curated_Status",
  "Classification_Histology_Evidence",
  "Supported_Classification_Route",
  "Diagnostic_Evidence_Gaps",
  "Final_Classification"
)

principal_evidence <- principal[, evidence_columns]
```

## 4. Interpret the diagnostic routes

- Combined: historical histological proxy and accepted molecular evidence.
- Histological: qualifying historical histological proxy without an accepted positive molecular criterion.
- Molecular: accepted molecular evidence without a qualifying historical GBM proxy.
- Unresolved: no qualifying supported route assigned.

Diagnostic routes describe feature combinations. They must not be used alone to establish principal GBM membership.

Use Frozen_Principal_GBM for final supported cohort selection.

## 5. Interpret unknown and missing values

A recorded Unknown status is different from a documented negative molecular annotation.

An empty or NA field can represent unavailable information or structural non-applicability.

FALSE indicates a negative logical indicator; its interpretation depends on the individual field.

For example, FALSE in H3_Callability_Confirmed means locus-specific callability was not established. It does not establish an H3 mutation.

## 6. Integrate external datasets

Use Patient_ID as the participant-level integration key.

Do not assume that every TCGA sample barcode corresponds to a unique patient.

If an external dataset has multiple samples per patient, use an explicitly documented sample-selection or aggregation rule before merging.

```r
# Example using a separately prepared patient-level dataset
# external_data must contain one row per Patient_ID

stopifnot(!anyDuplicated(external_data$Patient_ID))

merged <- merge(
  principal,
  external_data,
  by = "Patient_ID",
  all.x = TRUE
)

stopifnot(nrow(merged) == nrow(principal))
```

## 7. Export patient identifiers

```r
write.csv(
  principal["Patient_ID"],
  "Principal_GBM_Patient_IDs.csv",
  row.names = FALSE
)
```

## 8. Report the selected cohort

Research reports should identify the GBM-CNS5 release version, cohort name, number of selected patients, any additional study-specific exclusions and the repository citation.

Do not report all 514 expanded patients as evidence-supported GBM.

Do not interpret previous-study agreement as a measure of clinical diagnostic accuracy.

## 9. Reproducibility

The resource contains frozen cohort indicators so users do not need to reconstruct diagnostic rules merely to select the published cohorts.

Researchers reconstructing the classification workflow should use the accompanying upstream scripts and source acquisition instructions.

The published data resource should be preserved unchanged. Additional exclusions should be implemented in a separate analysis file.
