# Data governance and redistribution

This project should make the **analysis reproducible without republishing data you are not licensed to redistribute**.

## Commit to GitHub / archive on Zenodo

Safe defaults:

- source code
- configuration files
- data dictionaries
- GDC file manifests and public identifiers
- download instructions
- software environment metadata
- aggregate/derived statistics that are non-identifiable and permitted by the source
- figures and result tables after checking source-specific terms

## Keep local unless redistribution is explicitly permitted

- controlled-access GDC data
- raw sequencing files
- Synapse/GLASS files subject to access terms
- any dataset whose terms prohibit redistribution
- clinical data containing direct or potentially identifying information

## Reproducibility principle

For each input, record:

1. source/resource name
2. dataset/release version
3. retrieval date
4. stable accession/study ID
5. checksum where practical
6. local transformation script and parameters

The Zenodo release should archive the **software and reproducibility metadata**, while large/upstream datasets remain at their authoritative repositories.
