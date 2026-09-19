from __future__ import annotations

import re
import numpy as np
import pandas as pd
from scipy.stats import mannwhitneyu


def select_gbm_idhwt_models(model: pd.DataFrame, subtype_regex: str) -> pd.DataFrame:
    """Conservatively select models whose current metadata explicitly names GBM IDH-wildtype."""
    text_cols = [c for c in ["OncotreeSubtype", "OncotreePrimaryDisease", "OncotreeLineage", "DepmapModelType"] if c in model.columns]
    if not text_cols:
        raise ValueError("Model.csv lacks expected OncoTree/model annotation columns.")
    joined = model[text_cols].fillna("").astype(str).agg(" | ".join, axis=1)
    mask = joined.str.contains(subtype_regex, regex=True, na=False)
    out = model.loc[mask].copy()
    out["selection_text"] = joined.loc[mask]
    return out


def dependency_summary(model: pd.DataFrame, gene_effect: pd.DataFrame, subtype_regex: str) -> tuple[pd.DataFrame, pd.DataFrame]:
    selected = select_gbm_idhwt_models(model, subtype_regex)
    if "ModelID" not in selected.columns:
        raise ValueError("Model.csv must contain ModelID.")

    ge = gene_effect.copy()
    if "ModelID" in ge.columns:
        ge = ge.set_index("ModelID")
    gbm_ids = selected["ModelID"].astype(str)
    gbm_ids = [x for x in gbm_ids if x in ge.index]
    if not gbm_ids:
        raise ValueError("No selected GBM IDH-wildtype models overlap CRISPRGeneEffect.csv.")

    others = ge.index.difference(gbm_ids)
    rows = []
    for col in ge.columns:
        # Gene columns often look like 'EGFR (1956)'; preserve both raw and symbol.
        symbol = re.sub(r"\s+\(\d+\)$", "", str(col))
        x = pd.to_numeric(ge.loc[gbm_ids, col], errors="coerce").dropna()
        y = pd.to_numeric(ge.loc[others, col], errors="coerce").dropna()
        if x.empty:
            continue
        p = np.nan
        if len(x) >= 3 and len(y) >= 20:
            try:
                p = float(mannwhitneyu(x, y, alternative="two-sided").pvalue)
            except ValueError:
                pass
        rows.append({
            "gene": symbol,
            "depmap_column": col,
            "n_gbm_models": len(x),
            "median_gene_effect_gbm": float(x.median()),
            "mean_gene_effect_gbm": float(x.mean()),
            "fraction_lt_minus_0_5": float((x < -0.5).mean()),
            "fraction_lt_minus_1_0": float((x < -1.0).mean()),
            "median_gene_effect_other_models": float(y.median()) if len(y) else np.nan,
            "selectivity_mannwhitney_p": p,
        })
    return pd.DataFrame(rows).sort_values("median_gene_effect_gbm"), selected
