.PHONY: install test lint gdc release-check manifest

install:
	python -m pip install -e ".[dev]"

test:
	pytest

lint:
	ruff check src tests scripts

gdc:
	gbm-portfolio gdc-manifest --config config/project.yaml

release-check:
	python scripts/release_check.py

manifest:
	python scripts/make_analysis_manifest.py
