# GitHub -> Zenodo release checklist

## Before first release

- [ ] Replace `YOUR_GITHUB_USERNAME` in README and CITATION.cff.
- [ ] Add your ORCID URI to `CITATION.cff`.
- [ ] Confirm author name and affiliation.
- [ ] Run `pytest`.
- [ ] Run `python scripts/release_check.py`.
- [ ] Confirm no raw or controlled-access data are tracked by git.
- [ ] Confirm figures/tables intended for release satisfy source terms.
- [ ] Commit all changes to the default branch.

## Zenodo setup

1. Sign in to Zenodo and link **ORCID** and **GitHub** under linked accounts.
2. Open Zenodo's GitHub integration and enable the repository.
3. Back on GitHub, create a release such as `v0.1.0`.
4. Zenodo will ingest the enabled repository release and mint a DOI.
5. Check the Zenodo metadata and archival status.
6. Add the DOI badge/reference to the repository in the next commit/release.

## Versioning

Use semantic versioning for the software. Freeze the dataset/release identifiers used for any manuscript analysis in `results/analysis_manifest.json`.
