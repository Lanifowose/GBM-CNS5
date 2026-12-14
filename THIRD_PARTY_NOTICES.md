# Third-Party Data Sources and Acknowledgements

## Acknowledgements

GBM-CNS5 integrates publicly accessible research data
from The Cancer Genome Atlas (TCGA), the National Cancer
Institute Genomic Data Commons (GDC), cBioPortal and
previously published glioma classification resources.

We acknowledge The Cancer Genome Atlas Research Network,
the National Cancer Institute, the cBioPortal development
team, the original investigators and the patients whose
contributions made these research resources possible.

## 1. National Cancer Institute Genomic Data Commons

Website:
https://portal.gdc.cancer.gov/

Data analysis policy:
https://gdc.cancer.gov/analyze-data/data-analysis-policies

The GDC open-access data policy permits research analysis
and publication, subject to its prohibition against
participant reidentification.

## 2. cBioPortal for Cancer Genomics

Website:
https://www.cbioportal.org/

Data repository:
https://github.com/cBioPortal/datahub

Citation and data-use guidance:
https://docs.cbioportal.org/user-guide/faq/

Recommended references:

- Cerami E, et al. (2012).
  The cBio Cancer Genomics Portal.
  Cancer Discovery.

- Gao J, et al. (2013).
  Integrative analysis of complex cancer genomics
  and clinical profiles using the cBioPortal.
  Science Signaling.

- de Bruijn I, et al. (2023).
  Analysis and visualization of longitudinal genomic
  and clinical data from the AACR Project GENIE
  Biopharma Collaborative in cBioPortal.
  Cancer Research.

Datasets incorporated into GBM-CNS5:

- TCGA Glioblastoma, PanCancer Atlas 2018.
  Study ID: gbm_tcga_pan_can_atlas_2018

- TCGA Lower Grade Glioma, PanCancer Atlas 2018.
  Study ID: lgg_tcga_pan_can_atlas_2018

Both downloaded study archives identify the Broad
Institute GDAC TCGA Analysis Pipeline License.

Applicable study-specific data-use terms are retained.

## 3. TCGA PanCancer Atlas

- Hoadley KA, et al. (2018).
  Cell-of-Origin Patterns Dominate the Molecular
  Classification of 10,000 Tumors from 33 Types of Cancer.
  Cell.
  https://doi.org/10.1016/j.cell.2018.03.022

- Liu J, et al. (2018).
  An Integrated TCGA Pan-Cancer Clinical Data Resource
  to Drive High-Quality Survival Outcome Analytics.
  Cell.
  https://doi.org/10.1016/j.cell.2018.02.052

## 4. Primary curated glioma evidence

- Ceccarelli M, et al. (2016).
  Molecular Profiling Reveals Biologically Discrete
  Subsets and Pathways of Progression in Diffuse Glioma.
  Cell.
  https://doi.org/10.1016/j.cell.2015.12.028

## 5. Previous glioma classification resources

- Zakharova G, et al. (2023).
  International Journal of Molecular Sciences.
  https://doi.org/10.3390/ijms24010157

- de Mendonca ML, et al. (2025).
  Updating TCGA glioma classification through integration
  of molecular data following the latest WHO guidelines.
  Scientific Data.
  https://doi.org/10.1038/s41597-025-05117-2

  GitHub:
  https://github.com/sysbiomed/MONET

  Classification dataset:
  https://doi.org/10.6084/m9.figshare.28173476

## 6. Related TCGA software references

The following references acknowledge related TCGA
data acquisition and integration software. Their
inclusion does not imply direct use in GBM-CNS5.

- Colaprico A, et al. (2016).
  TCGAbiolinks: an R/Bioconductor package for
  integrative analysis of TCGA data.
  Nucleic Acids Research.

- Mounir M, et al. (2019).
  New functionalities in the TCGAbiolinks package
  for the study and integration of cancer data
  from GDC and GTEx.
  PLOS Computational Biology.

## 7. Diagnostic classification framework

- Louis DN, et al. (2021).
  The 2021 WHO Classification of Tumors of the
  Central Nervous System: a summary.
  Neuro-Oncology.
  https://doi.org/10.1093/neuonc/noab106

Additional diagnostic considerations and references
are documented in 00_Protocol/Key_References.csv.

## 8. Scope of redistributed research outputs

GBM-CNS5 provides independently developed classification
rules, computational scripts, derived diagnostic
annotations, patient cohort memberships and technical
validation outputs.

Raw upstream data archives and controlled-access
sequencing files are not intended for distribution.

Original third-party annotations remain subject to
their applicable source-specific conditions.

See DATA_LICENSE.md for licensing scope.
