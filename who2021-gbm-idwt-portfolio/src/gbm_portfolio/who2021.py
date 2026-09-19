from __future__ import annotations

from dataclasses import dataclass
from typing import Any
import math


def _is_missing(value: Any) -> bool:
    if value is None:
        return True
    if isinstance(value, float) and math.isnan(value):
        return True
    if isinstance(value, str) and value.strip().lower() in {"", "na", "nan", "none", "unknown", "not reported"}:
        return True
    return False


def _bool(value: Any) -> bool | None:
    if _is_missing(value):
        return None
    if isinstance(value, bool):
        return value
    if isinstance(value, (int, float)) and value in (0, 1):
        return bool(value)
    text = str(value).strip().lower()
    if text in {"true", "yes", "y", "positive", "mutant", "altered", "amplified", "1"}:
        return True
    if text in {"false", "no", "n", "negative", "wildtype", "wild-type", "wt", "0", "not amplified"}:
        return False
    return None


@dataclass(frozen=True)
class WHOResult:
    who2021_class: str
    include_primary: bool
    include_sensitivity: bool
    evidence: tuple[str, ...]
    reasons: tuple[str, ...]


def classify_case(row: dict[str, Any], adult_min_age: int = 18) -> WHOResult:
    """Classify one historical diffuse glioma case using auditable WHO-CNS5 evidence.

    Missing modern markers are not assumed negative. Historic GBM diagnosis is kept as
    supporting evidence, not silently converted into explicit necrosis/MVP evidence.
    """
    evidence: list[str] = []
    reasons: list[str] = []

    age = row.get("age_at_diagnosis")
    if not _is_missing(age):
        try:
            if float(age) < adult_min_age:
                return WHOResult("excluded_non_gbm", False, False, (), ("non_adult",))
            evidence.append("adult")
        except (TypeError, ValueError):
            reasons.append("age_unparseable")
    else:
        reasons.append("age_unknown")

    diffuse = _bool(row.get("adult_diffuse_astrocytic"))
    if diffuse is False:
        return WHOResult("excluded_non_gbm", False, False, tuple(evidence), ("not_diffuse_astrocytic",))
    if diffuse is True:
        evidence.append("adult_diffuse_astrocytic")
    else:
        reasons.append("diffuse_astrocytic_status_unknown")

    idh1 = _bool(row.get("idh1_mutant"))
    idh2 = _bool(row.get("idh2_mutant"))
    if idh1 is True or idh2 is True:
        return WHOResult("excluded_non_gbm", False, False, tuple(evidence), ("idh_mutant",))
    if idh1 is False and idh2 is False:
        evidence.append("IDH1_IDH2_wildtype")
    else:
        reasons.append("complete_IDH1_IDH2_status_not_demonstrated")

    h3k27 = _bool(row.get("h3_k27_altered"))
    h3g34 = _bool(row.get("h3_g34_mutant"))
    if h3k27 is True:
        return WHOResult("excluded_non_gbm", False, False, tuple(evidence), ("H3_K27_altered",))
    if h3g34 is True:
        return WHOResult("excluded_non_gbm", False, False, tuple(evidence), ("H3_G34_mutant",))
    if h3k27 is False and h3g34 is False:
        evidence.append("no_defining_H3_alteration_detected")
    else:
        reasons.append("H3_status_incomplete")

    necrosis = _bool(row.get("necrosis"))
    mvp = _bool(row.get("microvascular_proliferation"))
    tert = _bool(row.get("tert_promoter_mutant"))
    egfr = _bool(row.get("egfr_amplified"))
    chr710 = _bool(row.get("chr7_gain_chr10_loss"))
    historic = _bool(row.get("historic_gbm_diagnosis"))

    explicit_histology = necrosis is True or mvp is True
    molecular = tert is True or egfr is True or chr710 is True

    if necrosis is True:
        evidence.append("necrosis")
    if mvp is True:
        evidence.append("microvascular_proliferation")
    if tert is True:
        evidence.append("TERT_promoter_mutation")
    if egfr is True:
        evidence.append("EGFR_amplification")
    if chr710 is True:
        evidence.append("whole_chr7_gain_chr10_loss")
    if historic is True:
        evidence.append("historic_GBM_diagnosis")

    idh_complete_wt = idh1 is False and idh2 is False
    no_known_h3_contradiction = h3k27 is not True and h3g34 is not True

    if idh_complete_wt and no_known_h3_contradiction and molecular:
        return WHOResult("molecular_who2021_gbm_idhwt", True, True, tuple(evidence), tuple(reasons))
    if idh_complete_wt and no_known_h3_contradiction and explicit_histology:
        return WHOResult("confirmed_who2021_gbm_idhwt", True, True, tuple(evidence), tuple(reasons))
    if idh_complete_wt and no_known_h3_contradiction and historic is True:
        reasons.append("historic_GBM_used_as_support; explicit modern qualifying feature unavailable")
        return WHOResult("histology_supported_idhwt_gbm", False, True, tuple(evidence), tuple(reasons))

    reasons.append("no_defensible_WHO2021_qualifying_feature")
    return WHOResult("insufficient_evidence", False, False, tuple(evidence), tuple(reasons))
