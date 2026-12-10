"""Refit the original ordinal model in statsmodels and check three covariance estimates.

Run from the replication directory with: uv run python review_cluster.py
"""
import numpy as np
from scipy.stats import norm
from statsmodels.miscmodels.ordinal_model import OrderedModel
from statsmodels.stats.multitest import multipletests
from statsmodels.stats.sandwich_covariance import cov_cluster, cov_cluster_2groups
from threadpoolctl import threadpool_limits

from data import TRAITS, load


def review():
    design, (creator, _, rater), outcome, _ = load()
    model = OrderedModel(outcome, design[creator], distr="logit")
    result = model.fit(method="bfgs", disp=False, gtol=4e-7, maxiter=300)
    if not result.mle_retvals["converged"]:
        raise RuntimeError("The statsmodels refit did not converge")

    # The model places the main effects first, then the 5 x 5 interactions,
    # followed by the category thresholds.
    n = len(TRAITS)
    interactions = slice(2 * n, 2 * n + n**2)
    beta = np.asarray(result.params)[interactions]
    covariance = {
        "Independent": result.cov_params(),
        "Creator": cov_cluster(result, creator),
        "Creator and rater": cov_cluster_2groups(result, creator, rater)[0],
    }
    for name, cov in covariance.items():
        se = np.sqrt(np.diag(cov)[interactions])
        p = 2 * norm.sf(np.abs(beta / se))
        passed, q, _, _ = multipletests(p, alpha=.05, method="fdr_bh")
        print(f"{name}: {passed.sum()}/{len(q)} pass BH at 5%; smallest adjusted p = {q.min():.7g}")


if __name__ == "__main__":
    with threadpool_limits(1):
        review()
