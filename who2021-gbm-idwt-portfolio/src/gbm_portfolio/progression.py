from __future__ import annotations

import numpy as np
import pandas as pd
from scipy.stats import wilcoxon
from .multipletesting import benjamini_hochberg


def paired_primary_recurrent(
    expression: pd.DataFrame,
    metadata: pd.DataFrame,
    patient_col: str = "patient_id",
    timepoint_col: str = "timepoint",
    primary_label: str = "primary",
    recurrent_label: str = "recurrent",
) -> pd.DataFrame:
    """Screen paired within-patient expression changes (samples x genes)."""
    meta = metadata.loc[metadata.index.intersection(expression.index)].copy()
    expr = expression.loc[meta.index]
    prim = meta[meta[timepoint_col].str.lower() == primary_label.lower()]
    rec = meta[meta[timepoint_col].str.lower() == recurrent_label.lower()]
    pairs = prim.reset_index().merge(rec.reset_index(), on=patient_col, suffixes=("_primary", "_recurrent"))
    if pairs.empty:
        raise ValueError("No paired primary/recurrent patients found.")

    records = []
    for gene in expr.columns:
        a = pd.to_numeric(expr.loc[pairs["index_primary"], gene], errors="coerce").to_numpy()
        b = pd.to_numeric(expr.loc[pairs["index_recurrent"], gene], errors="coerce").to_numpy()
        mask = np.isfinite(a) & np.isfinite(b)
        delta = b[mask] - a[mask]
        recd = {"gene": gene, "n_pairs": int(mask.sum()), "median_recurrent_minus_primary": float(np.median(delta)) if len(delta) else np.nan}
        if len(delta) >= 6 and not np.allclose(delta, 0):
            try:
                recd["p"] = float(wilcoxon(delta, alternative="two-sided").pvalue)
            except ValueError:
                recd["p"] = np.nan
        else:
            recd["p"] = np.nan
        records.append(recd)
    out = pd.DataFrame(records)
    out["fdr_bh"] = benjamini_hochberg(out["p"])
    return out.sort_values(["fdr_bh", "p"], na_position="last").reset_index(drop=True)
