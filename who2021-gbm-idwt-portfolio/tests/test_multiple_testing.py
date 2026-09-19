import numpy as np
from gbm_portfolio.multipletesting import benjamini_hochberg


def test_bh_monotonic_and_nan():
    q = benjamini_hochberg([0.01, 0.04, 0.03, np.nan])
    assert np.isnan(q[3])
    assert np.all((q[:3] >= 0) & (q[:3] <= 1))
    assert q[0] <= q[1]
