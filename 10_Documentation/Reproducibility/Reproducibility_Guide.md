# GBM-CNS5 Reproducibility Guide

## 1. Purpose

This guide documents the computational workflow used to construct the WHO CNS5-aligned GBM-CNS5 retrospective patient resource.

## 2. Resource scope

- Registered GDC patients: 1,133.
- Assessed patients: 1,122.
- Primary resource variables: 50.
- Principal GBM patients: 387.
- Conservative GBM patients: 357.
- Provisional GBM patients: 127.
- Expanded GBM patients: 514.

The detailed 295-variable intermediate master evidence resource is retained internally. It is not required for routine cohort selection.

## 3. Two levels of reproducibility

### Level 1: Published resource reuse

Researchers can select the frozen cohorts directly using the primary resource CSV and the example R script.

The example script was tested using an isolated temporary working directory and a separate Rscript --vanilla process.

Execution exit status: 0

| Cohort | Expected_Patients | Observed_Patients | Status |
| --- | --- | --- | --- |
| Principal_GBM | 387 | 387 | PASS |
| Conservative_GBM | 357 | 357 | PASS |
| Provisional_GBM | 127 | 127 | PASS |
| Expanded_GBM | 514 | 514 | PASS |
| Legacy_TCGA_GBM | 606 | 606 | PASS |
| IDH_WT_Legacy_GBM | 444 | 444 | PASS |
| Recovered_LGG |  48 |  48 | PASS |

Exact patient identifiers and membership checksums were compared, rather than cohort counts alone.

### Level 2: End-to-end workflow reconstruction

Researchers reconstructing the resource must obtain the original source inputs and execute the upstream scripts in their documented order.

A complete clean-environment reconstruction was not performed during this documentation stage.

## 4. Software environment

| Item | Value |
| --- | --- |
| R version | R version 4.5.1 (2025-06-13 ucrt) |
| Operating system | Windows |
| Platform | x86_64-w64-mingw32 |
| Architecture | x86_64 |
| Locale | LC_COLLATE=English_United States.utf8;LC_CTYPE=English_United States.utf8;LC_MONETARY=English_United States.utf8;LC_NUMERIC=C;LC_TIME=English_United States.utf8 |
| Documentation date | 2026-12-13 |

| Package | Installed_Version |
| --- | --- |
| data.table | 1.18.4 |
| digest | 0.6.39 |
| dplyr | 1.2.1 |
| ggplot2 | 4.0.3 |
| grDevices | 4.5.1 |
| grid | 4.5.1 |
| httr2 | 1.2.3 |
| jsonlite | 2.0.0 |
| openxlsx | 4.2.8.1 |
| patchwork | 1.3.2 |
| readr | 2.2.0 |
| readxl | 1.6.0 |
| stringr | 1.6.0 |
| tidyr | 1.3.2 |

Package versions describe the environment used during this verification stage and are not independently established minimum versions.

## 5. Original source data

| Source | Source_Locator | Workflow_Role |
| --- | --- | --- |
| Genomic Data Commons | https://portal.gdc.cancer.gov/ | Population inventory and coverage |
| Ceccarelli et al. (2016) | NIHMS746836-supplement-8.xlsx | Curated histological and molecular evidence |
| cBioPortal TCGA-GBM PanCancer Atlas | https://datahub.assets.cbioportal.org/gbm_tcga_pan_can_atlas_2018.tar.gz | Complementary clinical and molecular evidence |
| cBioPortal TCGA-LGG PanCancer Atlas | https://datahub.assets.cbioportal.org/lgg_tcga_pan_can_atlas_2018.tar.gz | Complementary clinical and molecular evidence |
| Zakharova et al. (2023) | ijms-2057006_Table S2.xlsx | Previous-study classification benchmarking |
| de Mendonca et al. (2025) | Published supplementary classification and IDH files | Secondary IDH evidence and benchmarking |

Consult the source manifest and raw file inventory for original filenames, provenance and checksums.

Raw source files may include supplementary material inspected during exploratory preparation but not used in the final classification.

Brennan et al. (2013) was not a contributing diagnostic integration source in the frozen resource.

## 6. Upstream execution order

| Order | Script | Purpose |
| --- | --- | --- |
|  1 | 01_Project_Setup.R | Initialize project configuration and directories. |
|  2 | 02A_Ceccarelli_Data_Inspection.R | Inspect curated Ceccarelli discovery data. |
|  3 | 02B_Complementary_Data_Acquisition.R | Inspect complementary cBioPortal datasets. |
|  4 | 03A_Diagnostic_Mutation_Review.R | Review diagnostic IDH and H3 mutation evidence. |
|  5 | 03B_Master_Molecular_Evidence.R | Construct integrated patient-level molecular evidence. |
|  6 | 03C_Targeted_Evidence_Resolution.R | Resolve targeted evidence and retain uncertainty. |
|  7 | 04_GBM_CNS5_Classification.R | Apply predefined operational GBM classification rules. |
|  8 | 05A_TCGA_Population_Coverage_Validation.R | Validate coverage against the GDC inventory. |
|  9 | 05B_Diagnostic_Evidence_Validation.R | Audit principal cohort diagnostic evidence. |
| 10 | 05C_Previous_Study_Benchmarking.R | Compare classifications with previous studies. |
| 11 | 05D_Final_Cohort_Freeze.R | Generate and freeze final patient resources. |

The original scripts may contain local project paths. Consult Script_Portability_Review.csv before executing them on another computer.

Do not execute the workflow over an existing frozen publication resource. Use a separate reconstruction directory.

## 7. Additional publication scripts

| Order | Script | Purpose | Exists |
| --- | --- | --- | --- |
| 12 | 08A_Final_Data_Resource_Audit.R | Final frozen resource audit. | TRUE |
| 13 | 08B_Publication_Figures.R | Generate publication figures. | TRUE |
| 14 | 08B_Figure_1_Correction.R | Correct Figure 1 source attribution. | TRUE |
| 15 | 08B_Figure_2_Correction.R | Correct Figure 2 classification workflow. | TRUE |
| 16 | 08B_Figure_3_Correction.R | Correct Figure 3 classification panels. | TRUE |
| 17 | 08C_Publication_Tables.R | Generate publication tables. | TRUE |
| 18 | 09A_Data_Dictionary.R | Generate structural data dictionaries. | TRUE |
| 19 | 09A_Primary_Dictionary_Verification.R | Verify primary dictionary and extract provenance. | TRUE |
| 20 | 09B_README_and_Usage.R | Generate final dictionary, README and usage guide. | TRUE |
| 21 | 09C_Reproducibility_Documentation.R | Document reproducibility readiness. | FALSE |

These scripts generate the audit, figures, tables and documentation after the core resource is constructed.

Survival and downstream biological analysis scripts are outside the Data Descriptor workflow.

## 8. Frozen membership verification

The following patient groups have version-specific SHA-256 membership hashes.

| Cohort | Observed_Patients | Observed_SHA256 | Status |
| --- | --- | --- | --- |
| GBM_CNS5_Principal | 387 | d6882f9b8360ec656e07ece606043e384ffe493bc2274118c2e983238d3a6e12 | PASS |
| GBM_CNS5_Conservative | 357 | 8a08260163dc1199d4c4130632af148fcc541b4ecb3186531abfc2d68903262c | PASS |
| GBM_CNS5_Provisional | 127 | 5537a010d6f376be0370537813813a1f411b56035b58b6a86cbd9487118ba557 | PASS |
| Non_GBM | 462 | 20ba3120fb5d3950f8a596d70de03eeb73bb0559db469c338dbf29c90f3a1e9b | PASS |
| Unresolved | 146 | 462470a25c110afb7a6df3a00d5d6e4d50e4000848839feda6e3cfcd8636eef5 | PASS |
| Not_Assessed |  11 | b6940f69cd18342feeee94f8f279307552042c15ffb5c49f2f687f6909f06aae | PASS |
| Legacy_TCGA_GBM | 606 | 69272de250dd715dd16ece94884dc47f7ec51428228a87d7f4c651387ee1d740 | PASS |
| IDH_WT_Legacy_GBM | 444 | 5326ba6b6463c878a19f9997edc93b0948f9b4d47d776679ffcca72661c74e8a | PASS |
| GBM_CNS5_Expanded | 514 | 6f0c826e9d644acd1dec6e43829e15e4c653698ef0aaa8148a2095b717772503 | PASS |
| Recovered_LGG |  48 | a631765f45a15350acc6165508e74d0881a85e6a7931764ea82eaca2b006a8cd | PASS |

Membership hashes are calculated in R as follows:

```r
library(digest)

membership_hash <- function(ids) {
  digest(
    paste(sort(unique(as.character(ids))), collapse = "\n"),
    algo = "sha256",
    serialize = FALSE
  )
}
```

## 9. File integrity verification

File_SHA256_Manifest.csv records candidate file checksums before final release packaging.

Raw_Source_File_Inventory.csv records local source file checksums.

A final repository manifest must be regenerated after assembling the exact public release.

## 10. Public cohort exports

Restricted principal and conservative exports contain exactly the 50 primary resource variables.

These are preferred over any older exports that retain master-only intermediate fields.

## 11. Methodological qualifications

- Historical GBM histology is a proxy for qualifying grade 4 histological features.
- Sequencing participation without a reported defining H3 hotspot does not establish locus-specific callability.
- Unknown and unverified molecular evidence must not be treated as negative evidence.
- Curated combined chromosome 7/10 evidence cannot independently establish principal eligibility when methodology is unverified.
- Provisional cases are not equivalent to supported GBM.
- Previous study agreement is not independent clinical diagnostic validation.

## 12. Reproducibility readiness

| Component | Status |
| --- | --- |
| Frozen patient resource integrity | Verified |
| Frozen cohort membership integrity | Verified |
| Primary variable documentation | Documented; targeted provenance review completed |
| Core upstream script availability | Available |
| Script syntax validation | Passed |
| Software dependency inventory | Recorded |
| Raw source inventory | Recorded; source-role distinction retained |
| Example cohort-selection execution | Passed |
| Exact exported cohort membership | Verified |
| Restricted public cohort exports | Verified |
| Portable upstream scripts | Pending portability corrections and review |
| Exact source reacquisition | Not tested in this stage |
| Source redistribution rights | Pending rights review |
| Clean-environment upstream reconstruction | Not performed in this stage |
| Repository DOI and final release metadata | Pending deposition |

## 13. Release requirements

Before public deposition, complete source-rights review, script portability corrections, source acquisition instructions and final package validation.

Repository DOI, author metadata, release version and licensing remain pending.

A successful documentation audit must not be described as a successful end-to-end reconstruction.
