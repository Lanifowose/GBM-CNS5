# Local data area

Downloaded datasets are intentionally excluded from Git.

Suggested placement:

- `raw/gdc/` — GDC clinical JSON and file manifests/downloads
- `raw/cbioportal/` — cBioPortal API exports
- `raw/cgga/` — CGGA clinical/expression downloads
- `raw/glass/` — GLASS/Synapse downloads
- `raw/cptac/` — CPTAC/PDC exports
- `raw/depmap/` — `Model.csv`, `CRISPRGeneEffect.csv`, expression files
- `raw/ivygap/` — Allen/Ivy GAP RNA-seq matrices and metadata
- `interim/` — harmonised but not final tables
- `processed/` — analysis-ready cohort/expression matrices

Do not commit controlled-access or restricted source data.
