from __future__ import annotations

import argparse
from pathlib import Path
import pandas as pd


def read_star_counts(path: Path, value_col: str):
    # GDC augmented STAR files can contain metadata/comment lines before the header.
    header_row = None
    with path.open("r", encoding="utf-8", errors="replace") as f:
        for i, line in enumerate(f):
            if line.startswith("gene_id\t") or "\tgene_name\t" in line:
                header_row = i
                break
    if header_row is None:
        raise ValueError(f"Could not locate gene header in {path}")
    df = pd.read_csv(path, sep="\t", skiprows=header_row)
    if value_col not in df.columns:
        raise ValueError(f"{value_col} not present in {path.name}; available: {list(df.columns)}")
    id_col = "gene_name" if "gene_name" in df.columns else "gene_id"
    x = df[[id_col, value_col]].dropna().copy()
    x = x[~x[id_col].astype(str).str.startswith("N_")]
    x = x.drop_duplicates(id_col).set_index(id_col)[value_col]
    return x


def main():
    ap=argparse.ArgumentParser()
    ap.add_argument("--manifest", default="data/raw/gdc/gdc_expression_manifest.tsv")
    ap.add_argument("--download-dir", default="data/raw/gdc/files")
    ap.add_argument("--value-col", default="tpm_unstranded")
    ap.add_argument("--output", default="data/interim/gdc_tpm_samples_by_genes.parquet")
    args=ap.parse_args()

    manifest=pd.read_csv(args.manifest, sep="\t")
    records=[]
    sample_cols=[c for c in manifest.columns if "samples.submitter_id" in c or c.endswith("sample_id")]
    for _, r in manifest.iterrows():
        file_id=str(r.get("file_id", "")); filename=str(r.get("file_name", ""))
        candidates=[Path(args.download_dir)/file_id/filename, Path(args.download_dir)/filename]
        path=next((x for x in candidates if x.exists()), None)
        if path is None: continue
        sample_id = next((str(r[c]) for c in sample_cols if c in r and pd.notna(r[c])), file_id)
        s=read_star_counts(path, args.value_col)
        s.name=sample_id
        records.append(s)
    if not records:
        raise SystemExit("No downloaded STAR-count files matched the manifest.")
    mat=pd.concat(records, axis=1).T
    mat.index.name="sample_id"
    Path(args.output).parent.mkdir(parents=True, exist_ok=True)
    mat.to_parquet(args.output)
    print(f"Wrote {mat.shape[0]} samples x {mat.shape[1]} genes to {args.output}")

if __name__ == "__main__": main()
