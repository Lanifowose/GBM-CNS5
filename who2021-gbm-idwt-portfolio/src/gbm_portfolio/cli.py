from __future__ import annotations

import argparse
import json
from pathlib import Path
import pandas as pd

from .config import load_config
from .who2021 import classify_case
from .sources.gdc import write_gdc_inputs
from .sources.cbioportal import CBioPortalClient, export_study_core


def _read_matrix(path: str, index_col: str = "sample_id") -> pd.DataFrame:
    p = Path(path)
    if p.suffix.lower() == ".parquet":
        df = pd.read_parquet(p)
    else:
        df = pd.read_csv(p)
    if index_col in df.columns:
        df = df.set_index(index_col)
    return df


def cmd_classify(args):
    df = pd.read_csv(args.input)
    rows = []
    for _, r in df.iterrows():
        res = classify_case(r.to_dict(), adult_min_age=args.adult_min_age)
        rows.append({
            "who2021_class": res.who2021_class,
            "who2021_include_primary": res.include_primary,
            "who2021_include_sensitivity": res.include_sensitivity,
            "who2021_evidence": ";".join(res.evidence),
            "who2021_exclusion_reason": ";".join(res.reasons),
        })
    out = pd.concat([df.reset_index(drop=True), pd.DataFrame(rows)], axis=1)
    Path(args.output).parent.mkdir(parents=True, exist_ok=True)
    out.to_csv(args.output, index=False)
    print(out["who2021_class"].value_counts(dropna=False).to_string())


def cmd_survival(args):
    from .survival import gene_wise_cox
    expr = _read_matrix(args.expression)
    clin = _read_matrix(args.clinical)
    out = gene_wise_cox(expr, clin, args.time, args.event, args.covariates, args.min_events)
    Path(args.output).parent.mkdir(parents=True, exist_ok=True)
    out.to_csv(args.output, index=False)
    print(out.head(20).to_string(index=False))


def cmd_progression(args):
    from .progression import paired_primary_recurrent
    expr = _read_matrix(args.expression)
    meta = _read_matrix(args.metadata)
    out = paired_primary_recurrent(expr, meta, args.patient_col, args.timepoint_col, args.primary_label, args.recurrent_label)
    Path(args.output).parent.mkdir(parents=True, exist_ok=True)
    out.to_csv(args.output, index=False)
    print(out.head(20).to_string(index=False))


def cmd_depmap(args):
    from .sources.depmap import dependency_summary
    model = pd.read_csv(args.model, low_memory=False)
    ge = pd.read_csv(args.gene_effect, low_memory=False)
    out, selected = dependency_summary(model, ge, args.subtype_regex)
    Path(args.output).parent.mkdir(parents=True, exist_ok=True)
    out.to_csv(args.output, index=False)
    selected_path = str(Path(args.output).with_name(Path(args.output).stem + "_models_used.csv"))
    selected.to_csv(selected_path, index=False)
    print(f"Selected {len(selected)} explicitly annotated GBM IDH-wildtype models")
    print(out.head(20).to_string(index=False))


def cmd_gdc(args):
    cfg = load_config(args.config)
    write_gdc_inputs(cfg, args.outdir)
    print(f"Wrote GDC manifests/clinical metadata to {args.outdir}")


def cmd_cbio_export(args):
    client = CBioPortalClient(args.api)
    for study in args.studies:
        manifest = export_study_core(client, study, args.outdir)
        print(json.dumps(manifest, indent=2))


def cmd_cbio_study(args):
    client = CBioPortalClient(args.api)
    payload = {
        "study": client.study(args.study),
        "molecular_profiles": client.molecular_profiles(args.study),
        "sample_lists": client.sample_lists(args.study),
        "clinical_attributes": client.clinical_attributes(args.study),
    }
    Path(args.out).parent.mkdir(parents=True, exist_ok=True)
    Path(args.out).write_text(json.dumps(payload, indent=2), encoding="utf-8")
    print(f"Wrote {args.out}")


def build_parser():
    p = argparse.ArgumentParser(prog="gbm-portfolio")
    sub = p.add_subparsers(dest="command", required=True)

    c = sub.add_parser("classify", help="Apply auditable WHO-2021 GBM IDH-wildtype evidence logic")
    c.add_argument("--input", required=True)
    c.add_argument("--output", required=True)
    c.add_argument("--adult-min-age", type=int, default=18)
    c.set_defaults(func=cmd_classify)

    s = sub.add_parser("survival", help="Run gene-wise Cox survival analysis")
    s.add_argument("--expression", required=True)
    s.add_argument("--clinical", required=True)
    s.add_argument("--time", required=True)
    s.add_argument("--event", required=True)
    s.add_argument("--covariates", nargs="*", default=[])
    s.add_argument("--min-events", type=int, default=10)
    s.add_argument("--output", required=True)
    s.set_defaults(func=cmd_survival)

    pr = sub.add_parser("progression", help="Paired primary/recurrent expression screen")
    pr.add_argument("--expression", required=True)
    pr.add_argument("--metadata", required=True)
    pr.add_argument("--patient-col", default="patient_id")
    pr.add_argument("--timepoint-col", default="timepoint")
    pr.add_argument("--primary-label", default="primary")
    pr.add_argument("--recurrent-label", default="recurrent")
    pr.add_argument("--output", required=True)
    pr.set_defaults(func=cmd_progression)

    d = sub.add_parser("depmap", help="Summarise CRISPR dependency in GBM IDH-wildtype models")
    d.add_argument("--model", required=True)
    d.add_argument("--gene-effect", required=True)
    d.add_argument("--subtype-regex", default=r"(?i)glioblastoma.*IDH[- ]?wild|IDH[- ]?wild.*glioblastoma")
    d.add_argument("--output", required=True)
    d.set_defaults(func=cmd_depmap)

    g = sub.add_parser("gdc-manifest", help="Query GDC for open clinical metadata and file manifests")
    g.add_argument("--config", default="config/project.yaml")
    g.add_argument("--outdir", default="data/raw/gdc")
    g.set_defaults(func=cmd_gdc)

    bx = sub.add_parser("cbio-export", help="Export cBioPortal clinical, mutation and selected CNA data")
    bx.add_argument("--studies", nargs="+", default=["gbm_tcga_pan_can_atlas_2018", "lgg_tcga_pan_can_atlas_2018"])
    bx.add_argument("--api", default="https://www.cbioportal.org/api")
    bx.add_argument("--outdir", default="data/raw/cbioportal")
    bx.set_defaults(func=cmd_cbio_export)

    b = sub.add_parser("cbio-study", help="Retrieve cBioPortal study/profile metadata")
    b.add_argument("--study", required=True)
    b.add_argument("--api", default="https://www.cbioportal.org/api")
    b.add_argument("--out", required=True)
    b.set_defaults(func=cmd_cbio_study)

    return p


def main():
    args = build_parser().parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
