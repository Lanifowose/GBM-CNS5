# Source registry (checked 2026-09-19)

This file records the authoritative access points used by the project. Pin the exact release/study versions in `results/analysis_manifest.json` for any manuscript or Zenodo release.

| Resource | Access point | Project use |
|---|---|---|
| NCI GDC | https://portal.gdc.cancer.gov/ and https://api.gdc.cancer.gov/ | TCGA-GBM + TCGA-LGG RNA-seq, clinical, genomic/CN data |
| cBioPortal | https://www.cbioportal.org/ and REST API `/api` | TCGA mutation/CNA/clinical cross-check |
| CGGA | https://www.cgga.org.cn/download.jsp | mRNAseq_693 and mRNAseq_325 external validation |
| GLASS | https://glass-consortium.org/datasets/ and Synapse GLASS portal | paired/longitudinal progression |
| CPTAC / GDC | https://gdc.cancer.gov/about-gdc/contributed-genomic-data-cancer-research/clinical-proteomic-tumor-analysis-consortium-cptac | GBM genomic data |
| Proteomic Data Commons | https://proteomic.datacommons.cancer.gov/ | CPTAC protein/phosphoprotein validation |
| DepMap | https://depmap.org/portal/data_page/ | CRISPR Chronos dependency + model metadata |
| Ivy GAP | https://gbm.brain-map.org/ and Allen Brain Map API | anatomic/spatial RNA-seq validation |
| Zenodo | https://zenodo.org/ | archived software release and DOI |

## Version notes at repository creation

- GDC portal reported Data Release 46.0 (2026-08-10).
- DepMap portal exposed DepMap Public 26Q1 when checked.
- CGGA download page reported an update dated 2025-09-18 and lists mRNAseq_693 and mRNAseq_325.
- GLASS states that its current public Data Resource was released 2022-05-31 and is distributed through Synapse.

These are **retrieval-time observations**, not permanent defaults. Always record the actual version used in an analysis.
