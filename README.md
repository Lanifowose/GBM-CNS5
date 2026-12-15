# GBM-CNS5
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25238151.svg)](https://doi.org/10.5281/zenodo.25238151)

## A computational framework for evidence-supported
## reclassification of TCGA glioblastoma patients
## according to WHO CNS5

GBM-CNS5 is a retrospective, rule-based computational
framework for identifying glioblastoma (GBM) patients
within The Cancer Genome Atlas (TCGA) using operational
diagnostic criteria aligned with the 2021 WHO
Classification of Tumors of the Central Nervous System
(WHO CNS5).

The framework integrates clinical, histological and
molecular evidence from complementary publicly
accessible datasets while explicitly preserving
diagnostic uncertainty and evidence limitations.

## Project objectives

- Integrate patient-level diagnostic evidence.
- Implement transparent operational classification rules.
- Construct reproducible GBM research cohorts.
- Preserve incomplete and unverified diagnostic evidence.
- Evaluate classification consistency through internal
  auditing and previous-study benchmarking.
- Provide a documented and reusable patient resource.

## Study population

| Population | Patients |
| --- | ---: |
| Total registered TCGA patients | 1,133 |
| Assessed patients | 1,122 |
| TCGA-GBM registered patients | 617 |
| TCGA-LGG registered patients | 516 |
| Population coverage | 99.03% |

## Classification outcomes

| Classification | Patients |
| --- | ---: |
| Supported GBM | 387 |
| Provisional GBM | 127 |
| Non-GBM | 462 |
| Unresolved | 146 |
| Not assessed | 11 |
| **Total** | **1,133** |

## Research cohorts

| Cohort | Patients |
| --- | ---: |
| Principal GBM | 387 |
| Conservative GBM | 357 |
| Provisional GBM | 127 |
| Expanded GBM | 514 |
| Legacy TCGA-GBM | 606 |
| IDH-WT legacy GBM | 444 |
| Recovered TCGA-LGG | 48 |

The principal cohort is the primary recommended research
population. The conservative cohort provides a
study-specific sensitivity subset incorporating
additional diagnostic caution.

The expanded cohort combines supported and provisional
patients and should not be interpreted as a uniformly
supported GBM population.

## Computational workflow

![GBM-CNS5 data integration workflow](07_Figures/Data_Descriptor/Figure_1_Data_Integration_Workflow_Corrected.png)

The framework integrates curated diagnostic annotations,
complementary molecular evidence, clinical information
and historical TCGA project membership.

Primary data sources include:

- NCI Genomic Data Commons (GDC).
- Ceccarelli et al. (2016).
- cBioPortal TCGA PanCancer Atlas datasets.
- Zakharova et al. (2023).
- de Mendonca et al. (2025).

Previously published diagnostic classifications are used
for comparative benchmarking rather than as a clinical
diagnostic gold standard.

## Operational classification

Principal GBM membership requires:

1. Resolved IDH-wildtype evidence.
2. Sequencing-supported absence of reported defining
   H3 hotspot alterations and no unresolved H3 variant
   evidence.
3. Compatible astrocytic histological evidence.
4. Documented adult clinical context.
5. Absence of material diagnostic conflicts.
6. At least one accepted histological or molecular
   GBM feature.

Historical GBM histology is used as a retrospective
proxy for qualifying grade 4 histological features.

Accepted molecular evidence includes documented
TERT promoter mutation and qualifying high-level
EGFR amplification.

Curated combined chromosome 7 gain and chromosome
10 loss is retained as supporting evidence but cannot
independently establish principal eligibility because
its whole-chromosome methodology was not verified.

G-CIMP and transcriptional subtype are not used to
infer IDH-wildtype status.

![GBM-CNS5 classification framework](07_Figures/Data_Descriptor/Figure_2_Classification_Workflow_Final.png)

## Primary data resources

The primary patient resource contains 1,133 patient
records and 50 documented variables.

| Dataset | Patients | Variables |
| --- | ---: | ---: |
| [Complete patient resource](09_Final_Resource/GBM_CNS5_Final_Patient_Resource.csv) | 1,133 | 50 |
| [Principal GBM cohort](09_Final_Resource/GBM_CNS5_Principal_Public.csv) | 387 | 50 |
| [Conservative GBM cohort](09_Final_Resource/GBM_CNS5_Conservative_Public.csv) | 357 | 50 |

The resource includes historical clinical annotations,
histological information, diagnostic molecular evidence,
classification outcomes, evidence limitations,
benchmarking annotations and frozen cohort membership.

The complete 295-variable master evidence dataset is
retained internally and is not part of the public
patient resource.

### Frozen patient identifiers

- [Principal GBM](09_Final_Resource/GBM_CNS5_Principal_Patient_IDs.csv)
- [Conservative GBM](09_Final_Resource/GBM_CNS5_Conservative_Patient_IDs.csv)
- [Provisional GBM](09_Final_Resource/GBM_CNS5_Provisional_Patient_IDs.csv)
- [Expanded GBM](09_Final_Resource/GBM_CNS5_Expanded_Patient_IDs.csv)
- [Legacy TCGA-GBM](09_Final_Resource/Legacy_TCGA_GBM_Patient_IDs.csv)
- [IDH-WT legacy GBM](09_Final_Resource/IDH_WT_Legacy_GBM_Patient_IDs.csv)
- [Recovered TCGA-LGG](09_Final_Resource/Recovered_LGG_Patient_IDs.csv)
- [Non-GBM](09_Final_Resource/Non_GBM_Patient_IDs.csv)
- [Unresolved](09_Final_Resource/Unresolved_Patient_IDs.csv)
- [Not assessed](09_Final_Resource/Not_Assessed_Patient_IDs.csv)

## Quick start in R

Clone or download the repository and open R from
the repository root.

```r
resource <- read.csv(
  "09_Final_Resource/GBM_CNS5_Final_Patient_Resource.csv"
)

principal <- subset(
  resource,
  Frozen_Principal_GBM == TRUE
)

conservative <- subset(
  resource,
  Frozen_Conservative_GBM == TRUE
)

stopifnot(
  nrow(resource) == 1133,
  ncol(resource) == 50,
  nrow(principal) == 387,
  nrow(conservative) == 357,
  all(conservative$Patient_ID %in% principal$Patient_ID)
)
```

Researchers can also download the frozen patient
identifier lists directly without repeating the
original classification procedure.

See the [resource usage guide](10_Documentation/Resource_Usage_Guide.md)
for additional instructions.

## Classification results

![GBM-CNS5 classification results](07_Figures/Data_Descriptor/Figure_3_Classification_and_Evidence_Revised.png)

The supported GBM population consists of 339 patients
from the original TCGA-GBM project and 48 patients
from the original TCGA-LGG project.

The conservative subset retains 357 of the 387
supported patients.

## Technical validation and benchmarking

The resource underwent:

- Population coverage validation.
- Internal diagnostic evidence auditing.
- Previous-study benchmarking.
- Frozen membership integrity verification.
- Data dictionary verification.
- Public cohort export verification.
- Isolated cohort-selection example execution.

| Cohort | Patients | Zakharova GBM | de Mendonca GBM | Both | At least one |
| --- | ---: | ---: | ---: | ---: | ---: |
| Principal | 387 | 382 | 383 | 378 | 387 |
| Conservative | 357 | 352 | 354 | 349 | 357 |
| Recovered LGG | 48 | 46 | 44 | 42 | 48 |

Previous-study agreement represents cross-study
corroboration rather than independent clinical
diagnostic validation.

The de Mendonca study also contributed secondary IDH
annotations; therefore, this comparison is not
fully independent.

![GBM-CNS5 technical validation](07_Figures/Data_Descriptor/Figure_4_Technical_Validation.png)

## Data dictionary and documentation

- [Final data dictionary - Excel](10_Documentation/Data_Dictionary/GBM_CNS5_Primary_Data_Dictionary_Final.xlsx)
- [Final data dictionary - CSV](10_Documentation/Data_Dictionary/GBM_CNS5_Primary_Data_Dictionary_Final.csv)
- [Resource usage guide](10_Documentation/Resource_Usage_Guide.md)
- [Example cohort selection script](10_Documentation/Example_Cohort_Selection.R)
- [Reproducibility guide](10_Documentation/Reproducibility/Reproducibility_Guide.md)
- [Workflow execution order](10_Documentation/Reproducibility/Workflow_Execution_Order.csv)
- [Software requirements](10_Documentation/Reproducibility/Software_Requirements.csv)
- [Software environment](10_Documentation/Reproducibility/Software_Environment.csv)
- [Source acquisition information](10_Documentation/Reproducibility/Source_Acquisition.csv)
- [Frozen membership checksums](09_Final_Resource/Membership_SHA256.csv)
- [Classification checksum](10_Documentation/Reproducibility/Classification_Checksum.csv)

## Computational implementation

The original R implementation is organized into the
following research stages.

| Stage | Description |
| --- | --- |
| 01 | Project setup |
| 02A-02B | Data inspection and acquisition |
| 03A-03C | Molecular evidence assessment and integration |
| 04 | Computational classification |
| 05A-05D | Technical validation, benchmarking and cohort freeze |
| 08A-08C | Final audit, figures and publication tables |
| 09A-09C | Data dictionary, documentation and reproducibility |

The repository includes 21 original research and
documentation scripts, together with a separate
cohort-selection example.

Raw upstream datasets and internal intermediate
evidence matrices are not distributed here. Source
information and acquisition guidance are provided
in the documentation.

The original workflow passed its documented internal
quality-control checks. Cohort-selection reproducibility
was verified through isolated example execution.

Full upstream reconstruction in a newly configured
environment remains subject to the documented source
availability, dependency and portability requirements.

## Repository structure

```text
GBM-CNS5/
├── README.md
├── 00_Protocol/
├── 05_Validation/
├── 07_Figures/
├── 08_Tables/
├── 09_Final_Resource/
├── 10_Documentation/
└── Research R scripts
```

Intermediate processing folders and raw data directories
are not distributed with the primary resource.

## Publication figures and tables

- [Final publication figures](07_Figures/Data_Descriptor/)
- [Main publication tables](08_Tables/Data_Descriptor/08C_Main_Publication_Tables.xlsx)
- [Supplementary publication tables](08_Tables/Data_Descriptor/08C_Supplementary_Publication_Tables.xlsx)
- [Machine-readable main tables](08_Tables/Data_Descriptor/Main_Tables/)
- [Machine-readable supplementary tables](08_Tables/Data_Descriptor/Supplementary_Tables/)

## Important limitations

- Classification is retrospective and depends on
  available source annotations.
- Historical GBM histology does not establish individual
  confirmation of necrosis or microvascular proliferation.
- Sequencing participation does not establish H3
  locus-specific callability.
- Missing or unknown evidence must not be interpreted
  as a negative molecular result.
- Curated chromosome 7/10 evidence was not independently
  verified as the required whole-chromosome alteration.
- The conservative cohort is a study-specific sensitivity
  subset and not a separate WHO diagnostic entity.
- Provisional and unresolved patients require additional
  evidence before supported classification.
- The framework does not comprehensively reclassify
  non-GBM patients into alternative WHO CNS5 entities.
- The resource is intended for research use and does
  not constitute independent clinical diagnosis.

## Research scope

GBM-CNS5 supports reproducible computational
classification and patient cohort selection.

Survival analysis, predictive biomarker development
and downstream biological validation are outside the
scope of the present study.

## Citation and availability
**Permanent research archive (v1.0.0):**
https://doi.org/10.5281/zenodo.25238151


Citation guidance is available
[here](10_Documentation/Citation_Guidance.md).

GBM-CNS5 is an independently maintained computational
research framework and curated patient resource. Users
should cite the version-specific archived resource.

Citation metadata are provided in [CITATION.cff](CITATION.cff).
Software licensing and third-party data conditions are
documented in [LICENSE](LICENSE) and
[DATA_LICENSE.md](DATA_LICENSE.md).

Upstream data remain subject to their original access,
usage and redistribution conditions.

## Acknowledgements

We acknowledge The Cancer Genome Atlas Research
Network, the National Cancer Institute Genomic Data
Commons, cBioPortal and the research groups whose
published datasets and classification resources
supported this work.
