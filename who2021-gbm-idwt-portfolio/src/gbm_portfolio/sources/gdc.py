from __future__ import annotations

from pathlib import Path
import json
import requests


class GDCClient:
    def __init__(self, base_url: str = "https://api.gdc.cancer.gov", timeout: int = 120):
        self.base_url = base_url.rstrip("/")
        self.timeout = timeout

    def post(self, endpoint: str, payload: dict):
        r = requests.post(f"{self.base_url}/{endpoint.lstrip('/')}", json=payload, timeout=self.timeout)
        r.raise_for_status()
        return r

    def file_manifest(self, projects: list[str], data_category: str, data_type: str, workflow_type: str | None = None, size: int = 10000):
        content = [
            {"op": "in", "content": {"field": "cases.project.project_id", "value": projects}},
            {"op": "=", "content": {"field": "files.data_category", "value": data_category}},
            {"op": "=", "content": {"field": "files.data_type", "value": data_type}},
            {"op": "=", "content": {"field": "files.access", "value": "open"}},
        ]
        if workflow_type:
            content.append({"op": "=", "content": {"field": "files.analysis.workflow_type", "value": workflow_type}})
        payload = {
            "filters": {"op": "and", "content": content},
            "format": "TSV",
            "fields": ",".join([
                "file_id", "file_name", "md5sum", "file_size", "data_category", "data_type",
                "analysis.workflow_type", "cases.case_id", "cases.submitter_id", "cases.project.project_id",
                "cases.samples.sample_id", "cases.samples.submitter_id", "cases.samples.sample_type"
            ]),
            "size": str(size),
        }
        return self.post("files", payload).text

    def clinical_cases(self, projects: list[str], size: int = 5000) -> dict:
        payload = {
            "filters": {"op": "in", "content": {"field": "project.project_id", "value": projects}},
            "format": "JSON",
            "expand": "demographic,diagnoses,exposures,samples",
            "size": str(size),
        }
        return self.post("cases", payload).json()


def write_gdc_inputs(config: dict, outdir: str | Path) -> None:
    out = Path(outdir)
    out.mkdir(parents=True, exist_ok=True)
    cfg = config["gdc"]
    client = GDCClient(cfg.get("api", "https://api.gdc.cancer.gov"))
    projects = cfg["projects"]

    expr = cfg["expression"]
    tsv = client.file_manifest(projects, expr["data_category"], expr["data_type"], expr.get("workflow_type"))
    (out / "gdc_expression_manifest.tsv").write_text(tsv, encoding="utf-8")

    cn = cfg.get("copy_number_segments", {})
    if cn:
        tsv = client.file_manifest(projects, cn["data_category"], cn["data_type"], cn.get("workflow_type"))
        (out / "gdc_copy_number_manifest.tsv").write_text(tsv, encoding="utf-8")

    clinical = client.clinical_cases(projects)
    (out / "gdc_clinical_cases.json").write_text(json.dumps(clinical, indent=2), encoding="utf-8")
