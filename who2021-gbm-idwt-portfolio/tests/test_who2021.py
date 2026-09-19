from gbm_portfolio.who2021 import classify_case


def base():
    return {
        "age_at_diagnosis": 61,
        "adult_diffuse_astrocytic": True,
        "idh1_mutant": False,
        "idh2_mutant": False,
        "h3_k27_altered": False,
        "h3_g34_mutant": False,
        "necrosis": None,
        "microvascular_proliferation": None,
        "tert_promoter_mutant": None,
        "egfr_amplified": None,
        "chr7_gain_chr10_loss": None,
        "historic_gbm_diagnosis": False,
    }


def test_molecular_gbm():
    row = base(); row["egfr_amplified"] = True
    r = classify_case(row)
    assert r.who2021_class == "molecular_who2021_gbm_idhwt"
    assert r.include_primary


def test_histologic_gbm():
    row = base(); row["necrosis"] = True
    r = classify_case(row)
    assert r.who2021_class == "confirmed_who2021_gbm_idhwt"


def test_idh_mutant_excluded():
    row = base(); row["idh1_mutant"] = True; row["egfr_amplified"] = True
    r = classify_case(row)
    assert r.who2021_class == "excluded_non_gbm"
    assert "idh_mutant" in r.reasons


def test_h3_altered_excluded():
    row = base(); row["h3_k27_altered"] = True; row["egfr_amplified"] = True
    r = classify_case(row)
    assert r.who2021_class == "excluded_non_gbm"


def test_historic_only_is_sensitivity_not_primary():
    row = base(); row["historic_gbm_diagnosis"] = True
    r = classify_case(row)
    assert r.who2021_class == "histology_supported_idhwt_gbm"
    assert not r.include_primary and r.include_sensitivity
