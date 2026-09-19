# WHO 2021 GBM IDH-wildtype Portfolio

A reproducible research pipeline to assemble, harmonise, classify and analyse **adult-type glioblastoma, IDH-wildtype** cohorts using WHO CNS5 (2021) logic across GDC/TCGA, cBioPortal, CGGA, GLASS, CPTAC, DepMap and Ivy GAP.

> **Important:** This repository is designed to preserve an evidence trail, not to force every historical case into a modern diagnosis. Public legacy datasets often lack explicit H3 testing, TERT-promoter testing, or pathology fields for necrosis/microvascular proliferation. Each case therefore receives a classification label plus evidence and uncertainty fields.

## Scientific aims

1. Build a WHO-2021-compatible adult-type GBM, IDH-wildtype cohort.
2. Discover genes associated with overall survival and, where available, progression-free survival.
3. Validate survival signals in independent cohorts.
4. Identify genes altered between primary and recurrent disease.
5. Integrate proteomic/spatial evidence.
6. Test whether prognostic/progression genes show functional dependency in DepMap GBM IDH-wildtype models.
7. Produce a reproducible evidence table suitable for GitHub and Zenodo release.

## Cohort logic

The pipeline supports the following evidence fields:

- adult diffuse astrocytic tumour
- IDH1/IDH2 wildtype
- H3 K27 alteration absent, when tested
- H3 G34 mutation absent, when tested
- histological grade-4 evidence (necrosis or microvascular proliferation), when explicitly available
- historic GBM histology label (kept separately as a surrogate)
- TERT-promoter mutation
- EGFR amplification
- combined whole-chromosome 7 gain / chromosome 10 loss (+7/-10)

The output classifications are:

- `confirmed_who2021_gbm_idhwt`: IDH-wildtype, no contradictory H3 result, and explicit qualifying histological or molecular evidence.
- `molecular_who2021_gbm_idhwt`: qualification is molecular (TERTp, EGFR amplification, or +7/-10).
- `histology_supported_idhwt_gbm`: historical GBM diagnosis + IDH-wildtype, but modern qualifying pathology fields are unavailable.
- `excluded_non_gbm`: IDH-mutant, defining H3 alteration, non-adult, or another explicit exclusion.
- `insufficient_evidence`: not enough information for a defensible WHO-2021 assignment.

Do **not** merge the latter two positive categories without reporting the sensitivity analysis.

## Portfolio

| Resource | Role | Automated here? | Notes |
|---|---|---:|---|
| GDC TCGA-GBM + TCGA-LGG | discovery + reclassification | yes | open metadata/manifests; large files optional |
| cBioPortal TCGA GBM/LGG | mutations/CNA/clinical cross-check | yes | REST API |
| CGGA mRNAseq_693 + 325 | external survival validation | import | download under CGGA terms |
| GLASS | longitudinal progression | import | Synapse/GLASS access terms |
| CPTAC GBM | proteomic validation | partial/import | genomic data via GDC; proteomics via PDC |
| DepMap | functional dependency | import | current public release files |
| Ivy GAP | spatial/anatomic expression | API/import | Allen Brain Map RNA-seq/API |

## Repository layout

```text
config/                 cohort and source configuration
data/raw/                local downloads (ignored by git)
data/interim/            harmonised intermediate data (ignored)
data/processed/          analysis-ready matrices (ignored)
docs/                    protocol, data dictionary, release guidance
notebooks/               analysis entry points
results/tables/          curated derived tables
results/figures/         publication figures
scripts/                 orchestration/import helpers
src/gbm_portfolio/       reusable Python package
tests/                   unit tests
```

## Quick start

```bash
git clone https://github.com/YOUR_GITHUB_USERNAME/who2021-gbm-idwt-portfolio.git
cd who2021-gbm-idwt-portfolio
python -m venv .venv
# Windows PowerShell: .venv\Scripts\Activate.ps1
# macOS/Linux: source .venv/bin/activate
pip install -e ".[dev]"
pytest
```

Inspect available commands:

```bash
gbm-portfolio --help
```

### 1. Pull GDC metadata/manifests

```bash
gbm-portfolio gdc-manifest --config config/project.yaml
```

This queries **TCGA-GBM and TCGA-LGG** so molecularly defined GBM cases historically labelled lower grade are not automatically missed. To download the open RNA files and assemble a TPM matrix:

```bash
python scripts/download_gdc_manifest.py --manifest data/raw/gdc/gdc_expression_manifest.tsv
python scripts/build_gdc_expression.py --value-col tpm_unstranded
```

### 2. Export cBioPortal TCGA GBM/LGG data

```bash
gbm-portfolio cbio-export \
  --studies gbm_tcga_pan_can_atlas_2018 lgg_tcga_pan_can_atlas_2018 \
  --outdir data/raw/cbioportal

python scripts/build_cbio_case_features.py
```

The exporter discovers each study's mutation/CNA profiles and writes clinical, mutation and selected gene-level CNA tables. `build_cbio_case_features.py` then creates a harmonisable feature table. It **does not** infer whole-chromosome +7/-10 from gene-level CNA.

### 3. Build a WHO-2021 classification table

Prepare a case-feature CSV using the schema in `docs/data_dictionary.md`, then run:

```bash
gbm-portfolio classify \
  --input data/interim/case_features.csv \
  --output data/processed/who2021_gbm_idhwt_cohort.csv
```

### 4. Run gene-wise survival discovery

Expression matrix format: one row per sample, one column per gene. Clinical format: one row per sample with survival time/event.

```bash
gbm-portfolio survival \
  --expression data/processed/tcga_log2_tpm1.csv \
  --clinical data/processed/tcga_clinical.csv \
  --time OS_days --event OS_event \
  --covariates age_at_diagnosis sex mgmt_methylated \
  --output results/tables/tcga_os_gene_cox.csv
```

### 5. Analyse primary -> recurrent progression

```bash
gbm-portfolio progression \
  --expression data/processed/glass_expression.csv \
  --metadata data/processed/glass_samples.csv \
  --output results/tables/glass_primary_recurrent.csv
```

### 6. Functional validation in DepMap

Download the current public DepMap release files locally, including `Model.csv` and `CRISPRGeneEffect.csv`, then:

```bash
gbm-portfolio depmap \
  --model data/raw/depmap/Model.csv \
  --gene-effect data/raw/depmap/CRISPRGeneEffect.csv \
  --output results/tables/depmap_gbm_idhwt_dependency.csv
```

The filter is intentionally conservative and exports the models it used so they can be manually reviewed.

### 7. Integrate independent evidence

```bash
python scripts/integrate_evidence.py \
  --discovery results/tables/tcga_os_gene_cox.csv \
  --validation results/tables/cgga_os_gene_cox.csv \
  --progression results/tables/glass_primary_recurrent.csv \
  --depmap results/tables/depmap_gbm_idhwt_dependency.csv \
  --output results/tables/integrated_evidence.csv
```

This keeps the source-specific statistics and adds transparent evidence flags/counts rather than an opaque ranking score.

## Recommended analysis rules

- Use gene expression as a continuous predictor for discovery; do not optimize a high/low cut-point gene by gene.
- Standardise expression within each cohort before Cox modelling so HRs are interpretable per 1 SD.
- Correct genome-wide tests using Benjamini-Hochberg FDR.
- Report univariable and adjusted models separately.
- Pre-specify core covariates when available: age, sex, MGMT promoter methylation, radiotherapy, temozolomide, extent of resection.
- Treat missing treatment/MGMT data explicitly rather than coding missing as negative.
- Require same-direction external validation before calling a gene replicated.
- Analyse paired primary/recurrent specimens at the patient level.
- Keep DepMap as functional validation; do not treat cell-line dependency as patient survival evidence.

## Data governance

This repository should contain **code, manifests, metadata dictionaries and derived non-identifiable summaries**, not controlled-access patient data. Follow each source's terms of use and redistribution policy. See `docs/data_governance.md`.

## Zenodo release

1. Add your ORCID to `CITATION.cff`.
2. Replace `YOUR_GITHUB_USERNAME` in `README.md` and `CITATION.cff`.
3. Run `pytest` and the release checks.
4. Connect GitHub and ORCID to Zenodo.
5. Enable this repository in Zenodo's GitHub integration.
6. Create a GitHub release, e.g. `v0.1.0`.
7. Zenodo archives that release and assigns a DOI.
8. Add the DOI badge back to the README for the next release.

See `docs/zenodo_release.md` for the exact checklist.

## License

Code is MIT licensed. **Upstream datasets retain their own terms and licenses.**
