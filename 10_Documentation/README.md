# GBM-CNS5

An evidence-supported glioblastoma patient resource for The Cancer Genome Atlas aligned with the 2021 WHO CNS classification

## Resource overview

GBM-CNS5 is a retrospective, GBM-focused patient classification resource constructed from publicly accessible TCGA-related evidence.

The resource supports reproducible patient selection for glioblastoma research using predefined operational diagnostic criteria aligned with WHO CNS5.

It is not a replacement for contemporary clinical neuropathological diagnosis.

## Population coverage

| Population | Patients |
| --- | --- |
| Registered GDC patients | 1133 |
| TCGA-GBM registered |  617 |
| TCGA-LGG registered |  516 |
| Assessed patients | 1122 |
| Not assessed |   11 |

Population coverage: 99.03%.

Eleven registered TCGA-GBM cases were absent from the integrated assessed population and had no reported GDC disease-type annotation. These remain Not_Assessed.

## Final classification outcomes

| Classification | Patients | Registered_Population_Percent |
| --- | --- | --- |
| CNS5_GBM_Supported | 387 | 34.16% |
| CNS5_GBM_Provisional | 127 | 11.21% |
| Non_GBM | 462 | 40.78% |
| Unresolved | 146 | 12.89% |
| Not_Assessed |  11 | 0.97% |

Percentages use all 1,133 registered GDC patients as the denominator.

## Available research cohorts

| Cohort | Patients | Intended_Use |
| --- | --- | --- |
| Principal GBM | 387 | Primary recommended GBM research cohort. |
| Conservative GBM | 357 | Additional conservative sensitivity subset. |
| Provisional GBM | 127 | Uncertain cases; supplementary investigations. |
| Expanded GBM | 514 | Exploratory analyses with explicit uncertainty qualification. |
| Legacy TCGA-GBM | 606 | Historical project-based comparator. |
| IDH-wildtype legacy GBM | 444 | Historical curated IDH-wildtype comparator. |
| Recovered TCGA-LGG |  48 | Supported GBM patients recovered from the original LGG project. |

The principal 387-patient cohort is the main recommended research population. The conservative 357-patient subset applies additional study-specific diagnostic caution.

The provisional 127-patient category is not equivalent to supported GBM. The expanded 514-patient population includes provisional cases.

## Data sources

- Genomic Data Commons: TCGA population inventory.
- Ceccarelli et al. (2016): curated histological and molecular annotations.
- cBioPortal PanCancer Atlas: complementary clinical, mutation, sequencing and copy-number evidence.
- de Mendonca et al. (2025): additional published IDH annotations and benchmarking.
- Zakharova et al. (2023): previous-study classification benchmarking.

## Operational classification

Principal GBM membership requires documented IDH-wildtype evidence, available sequencing with no reported defining H3 hotspot, compatible astrocytic histological evidence, adult clinical context and at least one accepted histological or molecular GBM feature.

Historical GBM histology is used as a proxy for qualifying grade 4 histological features.

Accepted molecular evidence includes documented TERT promoter mutation and qualifying EGFR amplification.

Curated combined chromosome 7 gain and chromosome 10 loss is retained as supporting evidence but cannot independently establish principal eligibility because its whole-chromosome methodology was not verified.

G-CIMP and transcriptional subtype are not used to infer IDH-wildtype status.

## Technical validation and benchmarking

The resource underwent population coverage validation, internal diagnostic evidence auditing, previous-study benchmarking and frozen membership integrity verification.

| Cohort | Patients | Zakharova_GBM | Mendonca_GBM | Both | At_Least_One |
| --- | --- | --- | --- | --- | --- |
| Principal | 387 | 382 | 383 | 378 | 387 |
| Conservative | 357 | 352 | 354 | 349 | 357 |
| Recovered_LGG |  48 |  46 |  44 |  42 |  48 |

Previous-study agreement represents cross-study corroboration rather than independent clinical diagnostic validation.

The de Mendonca study also contributed secondary IDH annotations; therefore, this comparison is not fully independent.

## Primary data resource

The primary patient resource contains 1,133 patient records and 50 documented variables.

The resource includes patient identifiers, historical clinical and histological annotations, diagnostic molecular evidence, classification outcomes, evidence limitations, benchmarking annotations and frozen cohort membership.

The detailed 295-variable master evidence dataset is retained internally and is not part of the proposed primary public release.

## Important limitations

- Classification is retrospective and depends on available source annotations.
- Historical GBM histology does not establish individual confirmation of necrosis or microvascular proliferation for every patient.
- Sequencing participation does not establish H3 locus-specific callability.
- Missing or unknown evidence must not be interpreted as a negative molecular result.
- The conservative cohort is a study-specific sensitivity subset informed by additional diagnostic caution; it is not a separate WHO entity.
- Provisional and unresolved patients require additional evidence before supported classification.
- The resource does not comprehensively reclassify all non-GBM patients into alternative CNS5 entities.

## Quick start in R

```r
resource <- read.csv("GBM_CNS5_Final_Patient_Resource.csv")

principal <- subset(
  resource,
  Frozen_Principal_GBM == TRUE
)

stopifnot(nrow(principal) == 387)
```

## Documentation

- GBM_CNS5_Primary_Data_Dictionary_Final.xlsx
- GBM_CNS5_Primary_Data_Dictionary_Final.csv
- Resource_Usage_Guide.md
- Example_Cohort_Selection.R
- Citation_Guidance.md
- Resource_Inventory.csv

Upstream acquisition and classification scripts, source manifests and reproducibility instructions will accompany the finalized public release.

## Scope

The resource is intended for reproducible patient classification and cohort selection. Survival, predictive biomarker and downstream biological analyses are outside the scope of this Data Descriptor.

## Citation and availability

The final manuscript citation, repository DOI, release version and applicable license will be added after repository deposition and publication arrangements are finalized.

This README is a pre-deposition document; it does not imply that a public repository or manuscript DOI already exists.
