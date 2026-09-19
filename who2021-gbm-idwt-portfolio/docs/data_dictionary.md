# Core data dictionary

The harmonised case table should have one row per patient/case and preserve the raw source fields separately.

## Required identifiers

| Field | Type | Meaning |
|---|---|---|
| `case_id` | string | internal/source-stable patient identifier |
| `sample_id` | string | specimen identifier used for molecular data |
| `source` | string | GDC, cBioPortal, CGGA, GLASS, etc. |

## WHO-2021 evidence fields

Values should be `True`, `False`, or missing/unknown unless otherwise stated.

| Field | Meaning |
|---|---|
| `age_at_diagnosis` | age in years |
| `adult_diffuse_astrocytic` | tumour is an adult diffuse astrocytic glioma |
| `idh1_mutant` | pathogenic/defining IDH1 mutation detected |
| `idh2_mutant` | pathogenic/defining IDH2 mutation detected |
| `h3_k27_altered` | defining H3 K27 alteration detected |
| `h3_g34_mutant` | defining H3 G34 mutation detected |
| `necrosis` | explicit pathology evidence |
| `microvascular_proliferation` | explicit pathology evidence |
| `historic_gbm_diagnosis` | historical source diagnosis says GBM |
| `tert_promoter_mutant` | TERT promoter mutation detected |
| `egfr_amplified` | focal EGFR amplification detected |
| `chr7_gain_chr10_loss` | combined whole chromosome +7/-10 detected or algorithmically inferred |
| `chr7_10_call_method` | assay/method used for +7/-10 call |

## Clinical outcome fields

| Field | Meaning |
|---|---|
| `OS_days` | time from diagnosis/index date to death/censoring |
| `OS_event` | 1 death, 0 censored |
| `PFS_days` | time to progression/death/censoring according to source definition |
| `PFS_event` | 1 event, 0 censored |
| `mgmt_methylated` | promoter methylation, not mRNA expression |
| `radiotherapy` | documented radiotherapy |
| `temozolomide` | documented TMZ exposure |
| `extent_of_resection` | source-normalised category |

## Classification output fields

| Field | Meaning |
|---|---|
| `who2021_class` | final evidence category |
| `who2021_include_primary` | strict primary-analysis inclusion flag |
| `who2021_include_sensitivity` | wider sensitivity-analysis inclusion flag |
| `who2021_evidence` | semicolon-delimited positive evidence |
| `who2021_exclusion_reason` | exclusion/uncertainty reasons |
