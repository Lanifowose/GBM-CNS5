from __future__ import annotations

import numpy as np
import pandas as pd
from lifelines import CoxPHFitter
from .multipletesting import benjamini_hochberg


def _zscore(series: pd.Series) -> pd.Series:
    s = pd.to_numeric(series, errors="coerce")
    sd = s.std(ddof=1)
    if pd.isna(sd) or sd == 0:
        return pd.Series(np.nan, index=series.index)
    return (s - s.mean()) / sd


def gene_wise_cox(
    expression: pd.DataFrame,
    clinical: pd.DataFrame,
    time_col: str,
    event_col: str,
    covariates: list[str] | None = None,
    min_events: int = 10,
) -> pd.DataFrame:
    """Run one Cox model per gene with expression standardized within cohort.

    Both frames must be indexed by the same sample IDs. Expression is samples x genes.
    """
    covariates = covariates or []
    common = expression.index.intersection(clinical.index)
    expr = expression.loc[common]
    clin = clinical.loc[common]
    records = []

    for gene in expr.columns:
        frame = pd.DataFrame(index=common)
        frame["time"] = pd.to_numeric(clin[time_col], errors="coerce")
        frame["event"] = pd.to_numeric(clin[event_col], errors="coerce")
        frame["expression_z"] = _zscore(expr[gene])
        for cov in covariates:
            frame[cov] = clin[cov]

        # categorical covariates become indicator columns; first level is reference.
        frame = pd.get_dummies(frame, columns=[c for c in covariates if frame[c].dtype == "object"], drop_first=True, dtype=float)
        for c in frame.columns:
            frame[c] = pd.to_numeric(frame[c], errors="coerce")
        frame = frame.replace([np.inf, -np.inf], np.nan).dropna()

        n_events = int(frame["event"].sum()) if not frame.empty else 0
        rec = {"gene": gene, "n": len(frame), "events": n_events}
        if len(frame) < 20 or n_events < min_events or frame["expression_z"].nunique() < 2:
            rec.update({"hr": np.nan, "ci_lower": np.nan, "ci_upper": np.nan, "p": np.nan})
            records.append(rec)
            continue

        try:
            cph = CoxPHFitter()
            cph.fit(frame, duration_col="time", event_col="event", show_progress=False)
            row = cph.summary.loc["expression_z"]
            rec.update({
                "hr": float(np.exp(row["coef"])),
                "ci_lower": float(np.exp(row["coef lower 95%"])),
                "ci_upper": float(np.exp(row["coef upper 95%"])),
                "p": float(row["p"]),
            })
        except Exception as exc:  # retain failure reason rather than abort genome-wide run
            rec.update({"hr": np.nan, "ci_lower": np.nan, "ci_upper": np.nan, "p": np.nan, "error": str(exc)[:300]})
        records.append(rec)

    out = pd.DataFrame.from_records(records)
    out["fdr_bh"] = benjamini_hochberg(out["p"].to_numpy())
    out["direction"] = np.where(out["hr"] > 1, "higher_expression_worse", np.where(out["hr"] < 1, "higher_expression_better", "neutral"))
    return out.sort_values(["fdr_bh", "p"], na_position="last").reset_index(drop=True)
