# Pre-specified analysis plan

## Primary cohort

Use `confirmed_who2021_gbm_idhwt` and `molecular_who2021_gbm_idhwt` only.

## Sensitivity cohort

Add `histology_supported_idhwt_gbm` and report results separately.

## Discovery

- TCGA/GDC RNA-seq, primary tumour only.
- One tumour sample per patient; selection rule documented before modelling.
- log2(TPM + 1) or another explicitly harmonised continuous expression scale.
- z-standardise each gene within cohort.
- Cox proportional hazards model per gene.
- Primary endpoint: overall survival.
- Secondary endpoint: PFS where consistently defined.
- Benjamini-Hochberg FDR across tested genes.

## Adjusted model

Use available pre-specified covariates rather than stepwise clinical selection:

- age at diagnosis
- sex
- MGMT promoter methylation
- radiotherapy
- temozolomide
- extent of resection

Report missingness and do not encode missing as 'No'.

## Replication

A candidate is considered externally replicated only if:

- effect direction matches discovery,
- external estimate is available with compatible endpoint,
- nominal p-value and FDR are reported rather than only a dichotomised label.

## Progression

For paired primary/recurrent expression:

- analyse within patient,
- log-scale expression before differences,
- Wilcoxon signed-rank as a robust screening statistic,
- report median paired change and FDR,
- distinguish progression biology from prognosis.

## DepMap

Use DepMap only as functional validation. Report:

- GBM IDH-wildtype models included,
- median Chronos gene effect,
- fraction below specified effect thresholds,
- comparison with other cancer models as an exploratory selectivity statistic.

Do not interpret dependency as evidence of improved/worse patient survival.
