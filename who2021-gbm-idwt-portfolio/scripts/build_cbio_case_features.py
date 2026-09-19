from __future__ import annotations

import argparse
from pathlib import Path
import re
import numpy as np
import pandas as pd


def first_existing(row: pd.Series, names):
    for n in names:
        if n in row.index and pd.notna(row[n]) and str(row[n]).strip() != "":
            return row[n]
    return np.nan


def parse_status(value):
    if pd.isna(value): return np.nan
    s = str(value).strip().upper()
    if s.startswith("1:") or s in {"DECEASED", "DEAD", "PROGRESSED", "EVENT"}: return 1
    if s.startswith("0:") or s in {"LIVING", "ALIVE", "DISEASEFREE", "CENSORED"}: return 0
    return np.nan


def non_silent(df, gene):
    if df.empty: return set()
    gcol = "hugoGeneSymbol" if "hugoGeneSymbol" in df.columns else "geneSymbol" if "geneSymbol" in df.columns else None
    if not gcol: return set()
    sub = df[df[gcol].astype(str).str.upper() == gene.upper()].copy()
    if "mutationType" in sub.columns:
        sub = sub[~sub["mutationType"].astype(str).str.lower().isin({"silent", "synonymous"})]
    return set(sub.get("sampleId", pd.Series(dtype=str)).astype(str))


def h3_flags(muts):
    k27, g34 = set(), set()
    if muts.empty: return k27, g34
    gcol = "hugoGeneSymbol" if "hugoGeneSymbol" in muts.columns else "geneSymbol" if "geneSymbol" in muts.columns else None
    if not gcol: return k27, g34
    h3genes = {"H3F3A", "H3-3A", "H3C2", "H3C3", "HIST1H3B", "HIST1H3C"}
    for _, r in muts[muts[gcol].astype(str).str.upper().isin(h3genes)].iterrows():
        text = " ".join(str(r.get(c, "")) for c in ("proteinChange", "aminoAcidChange", "mutationType", "keyword"))
        sid = str(r.get("sampleId", ""))
        if re.search(r"K27", text, re.I): k27.add(sid)
        if re.search(r"G34", text, re.I): g34.add(sid)
    return k27, g34


def build(bundle: Path, study_id: str):
    samples = pd.read_csv(bundle / "samples.csv")
    pat = pd.read_csv(bundle / "clinical_patient.csv") if (bundle / "clinical_patient.csv").exists() else pd.DataFrame()
    sam = pd.read_csv(bundle / "clinical_sample.csv") if (bundle / "clinical_sample.csv").exists() else pd.DataFrame()
    muts = pd.read_csv(bundle / "mutations.csv", low_memory=False) if (bundle / "mutations.csv").exists() else pd.DataFrame()
    cna = pd.read_csv(bundle / "discrete_cna_selected_genes.csv", low_memory=False) if (bundle / "discrete_cna_selected_genes.csv").exists() else pd.DataFrame()

    df = samples[[c for c in ["sampleId", "patientId"] if c in samples.columns]].drop_duplicates()
    if not pat.empty: df = df.merge(pat, on="patientId", how="left")
    if not sam.empty: df = df.merge(sam, on="sampleId", how="left", suffixes=("", "_sample"))

    idh1 = non_silent(muts, "IDH1")
    idh2 = non_silent(muts, "IDH2")
    h3k27, h3g34 = h3_flags(muts)
    tert = non_silent(muts, "TERT")  # review promoter annotation manually; coding TERT calls are not equivalent to TERTp

    egfr_amp = set()
    if not cna.empty:
        gene_col = "gene" if "gene" in cna.columns else "hugoGeneSymbol" if "hugoGeneSymbol" in cna.columns else None
        value_col = "alteration" if "alteration" in cna.columns else "value" if "value" in cna.columns else None
        if gene_col and value_col and "sampleId" in cna.columns:
            eg = cna[cna[gene_col].astype(str).str.upper().eq("EGFR")]
            egfr_amp = set(eg[pd.to_numeric(eg[value_col], errors="coerce") == 2]["sampleId"].astype(str))

    rows=[]
    for _, r in df.iterrows():
        sid=str(r["sampleId"]); pid=str(r["patientId"])
        age = first_existing(r, ["AGE", "AGE_AT_DIAGNOSIS", "AGE_AT_INITIAL_PATHOLOGIC_DIAGNOSIS"])
        try:
            age=float(age)
            if age > 150: age=age/365.25
        except Exception: age=np.nan
        hist = str(first_existing(r, ["HISTOLOGICAL_DIAGNOSIS", "HISTOLOGY", "CANCER_TYPE_DETAILED"]))
        adult_diffuse = True if study_id.startswith("gbm_") or re.search(r"astrocyt|glioblast", hist, re.I) else np.nan
        os_months = first_existing(r, ["OS_MONTHS", "OVERALL_SURVIVAL_MONTHS"])
        pfs_months = first_existing(r, ["PFS_MONTHS", "DFS_MONTHS", "PROGRESSION_FREE_SURVIVAL_MONTHS"])
        try: os_days=float(os_months)*30.4375
        except Exception: os_days=np.nan
        try: pfs_days=float(pfs_months)*30.4375
        except Exception: pfs_days=np.nan
        rows.append({
            "case_id": pid, "sample_id": sid, "source": f"cBioPortal:{study_id}",
            "age_at_diagnosis": age,
            "adult_diffuse_astrocytic": adult_diffuse,
            "idh1_mutant": sid in idh1, "idh2_mutant": sid in idh2,
            "h3_k27_altered": sid in h3k27, "h3_g34_mutant": sid in h3g34,
            "necrosis": np.nan, "microvascular_proliferation": np.nan,
            "historic_gbm_diagnosis": study_id.startswith("gbm_"),
            "tert_promoter_mutant": np.nan,  # never infer TERT promoter status from generic TERT mutation presence
            "tert_any_mutation_for_review": sid in tert,
            "egfr_amplified": sid in egfr_amp,
            "chr7_gain_chr10_loss": np.nan,
            "chr7_10_call_method": np.nan,
            "OS_days": os_days,
            "OS_event": parse_status(first_existing(r, ["OS_STATUS", "VITAL_STATUS"])),
            "PFS_days": pfs_days,
            "PFS_event": parse_status(first_existing(r, ["PFS_STATUS", "DFS_STATUS"])),
            "mgmt_methylated": first_existing(r, ["MGMT_STATUS", "MGMT_PROMOTER_METHYLATION_STATUS", "MGMT_METHYLATION"]),
            "historic_histology_text": hist,
        })
    return pd.DataFrame(rows)


def main():
    ap=argparse.ArgumentParser()
    ap.add_argument("--bundle-root", default="data/raw/cbioportal")
    ap.add_argument("--studies", nargs="+", default=["gbm_tcga_pan_can_atlas_2018", "lgg_tcga_pan_can_atlas_2018"])
    ap.add_argument("--output", default="data/interim/cbio_tcga_case_features.csv")
    args=ap.parse_args()
    frames=[]
    for study in args.studies:
        frames.append(build(Path(args.bundle_root)/study, study))
    out=pd.concat(frames, ignore_index=True)
    Path(args.output).parent.mkdir(parents=True, exist_ok=True)
    out.to_csv(args.output, index=False)
    print(out.head().to_string(index=False))
    print(f"Wrote {len(out)} sample rows to {args.output}")

if __name__ == "__main__": main()
