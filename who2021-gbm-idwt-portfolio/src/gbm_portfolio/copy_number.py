from __future__ import annotations

import numpy as np
import pandas as pd


def chromosome_coverage_call(
    segments: pd.DataFrame,
    chromosome: str,
    threshold: float,
    direction: str,
    min_fraction: float = 0.80,
    chrom_col: str = "Chromosome",
    start_col: str = "Start",
    end_col: str = "End",
    value_col: str = "Segment_Mean",
) -> tuple[bool | None, float]:
    """Operational whole-chromosome CN call from segment coverage.

    Returns (call, covered_fraction_meeting_threshold). This is an analytical
    approximation and must be documented/validated; it is not itself a WHO assay.
    """
    s = segments[segments[chrom_col].astype(str).str.replace("chr", "", regex=False) == str(chromosome)].copy()
    if s.empty:
        return None, np.nan
    s["length"] = pd.to_numeric(s[end_col], errors="coerce") - pd.to_numeric(s[start_col], errors="coerce") + 1
    s[value_col] = pd.to_numeric(s[value_col], errors="coerce")
    s = s.dropna(subset=["length", value_col])
    if s.empty or s["length"].sum() <= 0:
        return None, np.nan
    if direction == "gain":
        hit = s[value_col] >= threshold
    elif direction == "loss":
        hit = s[value_col] <= threshold
    else:
        raise ValueError("direction must be 'gain' or 'loss'")
    fraction = float(s.loc[hit, "length"].sum() / s["length"].sum())
    return fraction >= min_fraction, fraction


def call_plus7_minus10(segments: pd.DataFrame, gain_threshold: float = 0.20, loss_threshold: float = -0.20, min_fraction: float = 0.80):
    c7, f7 = chromosome_coverage_call(segments, "7", gain_threshold, "gain", min_fraction)
    c10, f10 = chromosome_coverage_call(segments, "10", loss_threshold, "loss", min_fraction)
    call = (c7 and c10) if c7 is not None and c10 is not None else None
    return {"chr7_gain": c7, "chr10_loss": c10, "chr7_gain_fraction": f7, "chr10_loss_fraction": f10, "chr7_gain_chr10_loss": call}
