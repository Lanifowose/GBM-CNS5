from __future__ import annotations

import argparse
from pathlib import Path
import numpy as np
import pandas as pd


def load(path):
    if not path: return None
    p=Path(path)
    return pd.read_parquet(p) if p.suffix.lower()=='.parquet' else pd.read_csv(p)


def main():
    ap=argparse.ArgumentParser(description='Integrate independent GBM evidence without hiding source-specific statistics.')
    ap.add_argument('--discovery', required=True, help='TCGA gene-wise Cox table')
    ap.add_argument('--validation', help='External Cox table, e.g. CGGA')
    ap.add_argument('--progression', help='GLASS primary-recurrent table')
    ap.add_argument('--depmap', help='DepMap dependency summary')
    ap.add_argument('--output', default='results/tables/integrated_evidence.csv')
    args=ap.parse_args()

    d=load(args.discovery).copy()
    d=d.rename(columns={c:f'discovery_{c}' for c in d.columns if c!='gene'})
    out=d

    v=load(args.validation)
    if v is not None:
        v=v.rename(columns={c:f'validation_{c}' for c in v.columns if c!='gene'})
        out=out.merge(v,on='gene',how='outer')

    p=load(args.progression)
    if p is not None:
        p=p.rename(columns={c:f'progression_{c}' for c in p.columns if c!='gene'})
        out=out.merge(p,on='gene',how='outer')

    dm=load(args.depmap)
    if dm is not None:
        keep=[c for c in dm.columns if c in {'gene','n_gbm_models','median_gene_effect_gbm','fraction_lt_minus_0_5','fraction_lt_minus_1_0','median_gene_effect_other_models','selectivity_mannwhitney_p'}]
        dm=dm[keep].rename(columns={c:f'depmap_{c}' for c in keep if c!='gene'})
        out=out.merge(dm,on='gene',how='outer')

    out['evidence_survival_discovery']=pd.to_numeric(out.get('discovery_fdr_bh'),errors='coerce') < 0.05
    if 'validation_p' in out:
        dh=pd.to_numeric(out.get('discovery_hr'),errors='coerce')
        vh=pd.to_numeric(out.get('validation_hr'),errors='coerce')
        same=((dh>1)&(vh>1))|((dh<1)&(vh<1))
        out['evidence_survival_external']=same & (pd.to_numeric(out.get('validation_p'),errors='coerce') < 0.05)
    else:
        out['evidence_survival_external']=False
    if 'progression_fdr_bh' in out:
        out['evidence_progression']=pd.to_numeric(out['progression_fdr_bh'],errors='coerce') < 0.05
    else:
        out['evidence_progression']=False
    if 'depmap_median_gene_effect_gbm' in out:
        out['evidence_depmap_dependency']=pd.to_numeric(out['depmap_median_gene_effect_gbm'],errors='coerce') < -0.5
    else:
        out['evidence_depmap_dependency']=False

    flags=[c for c in out.columns if c.startswith('evidence_')]
    out['evidence_count']=out[flags].fillna(False).astype(bool).sum(axis=1)
    out=out.sort_values(['evidence_count','discovery_fdr_bh'],ascending=[False,True],na_position='last')
    Path(args.output).parent.mkdir(parents=True,exist_ok=True)
    out.to_csv(args.output,index=False)
    print(out.head(30).to_string(index=False))

if __name__=='__main__': main()
