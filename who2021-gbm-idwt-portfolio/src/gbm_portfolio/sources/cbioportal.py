from __future__ import annotations

from pathlib import Path
import json
import requests
import pandas as pd


class CBioPortalClient:
    """Small REST wrapper around the public cBioPortal API.

    Endpoint availability/profile IDs vary by study, so profile discovery is used
    rather than hard-coding molecular profile names.
    """

    def __init__(self, base_url: str = "https://www.cbioportal.org/api", timeout: int = 120):
        self.base_url = base_url.rstrip("/")
        self.timeout = timeout
        self.headers = {"Accept": "application/json"}

    def get(self, path: str, params: dict | None = None):
        r = requests.get(f"{self.base_url}/{path.lstrip('/')}", params=params, headers=self.headers, timeout=self.timeout)
        r.raise_for_status()
        return r.json()

    def post(self, path: str, payload, params: dict | None = None):
        headers = {**self.headers, "Content-Type": "application/json"}
        r = requests.post(f"{self.base_url}/{path.lstrip('/')}", json=payload, params=params, headers=headers, timeout=self.timeout)
        r.raise_for_status()
        return r.json()

    def study(self, study_id: str):
        return self.get(f"studies/{study_id}")

    def molecular_profiles(self, study_id: str):
        return self.get(f"studies/{study_id}/molecular-profiles")

    def sample_lists(self, study_id: str):
        return self.get(f"studies/{study_id}/sample-lists")

    def samples(self, study_id: str):
        return self.get(f"studies/{study_id}/samples", params={"projection": "DETAILED", "pageSize": 100000})

    def patients(self, study_id: str):
        return self.get(f"studies/{study_id}/patients", params={"projection": "DETAILED", "pageSize": 100000})

    def clinical_attributes(self, study_id: str):
        return self.get(f"studies/{study_id}/clinical-attributes")

    def clinical_data(self, study_id: str, clinical_data_type: str):
        return self.get(
            f"studies/{study_id}/clinical-data",
            params={"clinicalDataType": clinical_data_type, "projection": "DETAILED", "pageSize": 1000000},
        )

    def gene(self, symbol: str):
        return self.get(f"genes/{symbol}", params={"geneIdType": "HUGO_GENE_SYMBOL"})

    def mutations(self, molecular_profile_id: str, sample_list_id: str):
        return self.get(
            f"molecular-profiles/{molecular_profile_id}/mutations",
            params={"sampleListId": sample_list_id, "projection": "DETAILED", "pageSize": 1000000},
        )

    def discrete_cna(self, molecular_profile_id: str, sample_list_id: str, entrez_gene_ids: list[int]):
        payload = {"sampleListId": sample_list_id, "entrezGeneIds": entrez_gene_ids}
        return self.post(
            f"molecular-profiles/{molecular_profile_id}/discrete-copy-number/fetch",
            payload,
            params={"projection": "DETAILED"},
        )


def _profile_of_type(profiles: list[dict], alteration_type: str, datatype_hint: str | None = None) -> dict | None:
    candidates = [x for x in profiles if str(x.get("molecularAlterationType", "")).upper() == alteration_type.upper()]
    if datatype_hint:
        hinted = [x for x in candidates if datatype_hint.lower() in str(x.get("datatype", "")).lower()]
        if hinted:
            candidates = hinted
    return candidates[0] if candidates else None


def _best_sample_list(sample_lists: list[dict], keywords: tuple[str, ...]) -> dict | None:
    def score(x):
        text = " ".join(str(x.get(k, "")) for k in ("sampleListId", "name", "description", "category")).lower()
        return sum(1 for kw in keywords if kw.lower() in text)
    ranked = sorted(sample_lists, key=score, reverse=True)
    return ranked[0] if ranked and score(ranked[0]) > 0 else (sample_lists[0] if sample_lists else None)


def _clinical_wide(records: list[dict], entity_key: str) -> pd.DataFrame:
    if not records:
        return pd.DataFrame()
    df = pd.DataFrame(records)
    if entity_key not in df.columns or "clinicalAttributeId" not in df.columns:
        return df
    value_col = "value" if "value" in df.columns else "clinicalValue"
    wide = df.pivot_table(index=entity_key, columns="clinicalAttributeId", values=value_col, aggfunc="first")
    wide.columns.name = None
    return wide.reset_index()


def export_study_core(client: CBioPortalClient, study_id: str, outdir: str | Path) -> dict:
    """Export a reproducible core bundle for one cBioPortal study.

    Produces metadata, samples, patient/sample clinical data, mutation data and EGFR CNA
    when available. Whole-chromosome +7/-10 is intentionally NOT inferred here.
    """
    out = Path(outdir) / study_id
    out.mkdir(parents=True, exist_ok=True)

    study = client.study(study_id)
    profiles = client.molecular_profiles(study_id)
    lists = client.sample_lists(study_id)
    samples = client.samples(study_id)
    patients = client.patients(study_id)
    attrs = client.clinical_attributes(study_id)
    pat_clin = client.clinical_data(study_id, "PATIENT")
    sam_clin = client.clinical_data(study_id, "SAMPLE")

    meta = {"study": study, "molecular_profiles": profiles, "sample_lists": lists, "clinical_attributes": attrs}
    (out / "metadata.json").write_text(json.dumps(meta, indent=2), encoding="utf-8")
    pd.DataFrame(samples).to_csv(out / "samples.csv", index=False)
    pd.DataFrame(patients).to_csv(out / "patients.csv", index=False)
    _clinical_wide(pat_clin, "patientId").to_csv(out / "clinical_patient.csv", index=False)
    _clinical_wide(sam_clin, "sampleId").to_csv(out / "clinical_sample.csv", index=False)

    mut_profile = _profile_of_type(profiles, "MUTATION_EXTENDED")
    mut_list = _best_sample_list(lists, ("mutation", "sequenced", "all"))
    mutations = []
    if mut_profile and mut_list:
        mutations = client.mutations(mut_profile["molecularProfileId"], mut_list["sampleListId"])
        pd.DataFrame(mutations).to_csv(out / "mutations.csv", index=False)

    cna_profile = _profile_of_type(profiles, "COPY_NUMBER_ALTERATION", "DISCRETE")
    cna_list = _best_sample_list(lists, ("cna", "copy", "all"))
    cna = []
    if cna_profile and cna_list:
        genes = []
        for symbol in ("EGFR", "CDKN2A", "CDKN2B", "PTEN", "PDGFRA", "CDK4", "MDM2"):
            try:
                g = client.gene(symbol)
                if g.get("entrezGeneId") is not None:
                    genes.append(int(g["entrezGeneId"]))
            except requests.HTTPError:
                continue
        if genes:
            cna = client.discrete_cna(cna_profile["molecularProfileId"], cna_list["sampleListId"], genes)
            pd.DataFrame(cna).to_csv(out / "discrete_cna_selected_genes.csv", index=False)

    manifest = {
        "studyId": study_id,
        "mutation_profile": mut_profile.get("molecularProfileId") if mut_profile else None,
        "mutation_sample_list": mut_list.get("sampleListId") if mut_list else None,
        "cna_profile": cna_profile.get("molecularProfileId") if cna_profile else None,
        "cna_sample_list": cna_list.get("sampleListId") if cna_list else None,
        "n_samples": len(samples),
        "n_patients": len(patients),
        "n_mutations": len(mutations),
        "n_selected_gene_cna_records": len(cna),
        "warning": "Gene-level CNA is not used to infer whole-chromosome +7/-10.",
    }
    (out / "export_manifest.json").write_text(json.dumps(manifest, indent=2), encoding="utf-8")
    return manifest
