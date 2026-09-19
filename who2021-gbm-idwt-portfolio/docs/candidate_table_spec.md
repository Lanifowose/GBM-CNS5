# Integrated candidate-gene table

The final candidate table should remain auditable. Do not reduce the project to a single opaque machine-learning score.

Recommended columns:

- gene
- discovery HR, 95% CI, p, BH-FDR, n/events
- external validation HR, 95% CI, p, BH-FDR, n/events
- same-direction replication flag
- PFS statistics if available
- paired primary-to-recurrent median change, p, BH-FDR
- CPTAC RNA/protein effect and concordance
- Ivy GAP anatomic enrichment
- DepMap GBM IDH-wildtype model count
- DepMap median Chronos gene effect and fraction below pre-specified thresholds
- key mutation/CNA context if relevant
- biological pathway annotation
- evidence provenance and dataset release

`scripts/integrate_evidence.py` provides a transparent first-pass evidence count across survival, progression and dependency. It deliberately keeps all original statistics in the output.
