from __future__ import annotations

import argparse
from pathlib import Path
import requests
import pandas as pd


def main():
    ap=argparse.ArgumentParser(description="Download open GDC files listed in a manifest produced by this project.")
    ap.add_argument("--manifest", required=True)
    ap.add_argument("--outdir", default="data/raw/gdc/files")
    ap.add_argument("--base-url", default="https://api.gdc.cancer.gov/data")
    args=ap.parse_args()
    df=pd.read_csv(args.manifest, sep="\t")
    out=Path(args.outdir); out.mkdir(parents=True, exist_ok=True)
    for i, r in df.iterrows():
        fid=str(r["file_id"]); name=str(r["file_name"])
        dest=out/fid/name; dest.parent.mkdir(parents=True, exist_ok=True)
        if dest.exists() and dest.stat().st_size > 0:
            print(f"skip {i+1}/{len(df)} {name}"); continue
        print(f"download {i+1}/{len(df)} {name}")
        with requests.get(f"{args.base_url}/{fid}", stream=True, timeout=300) as resp:
            resp.raise_for_status()
            with dest.open("wb") as fh:
                for chunk in resp.iter_content(chunk_size=1024*1024):
                    if chunk: fh.write(chunk)

if __name__ == "__main__": main()
