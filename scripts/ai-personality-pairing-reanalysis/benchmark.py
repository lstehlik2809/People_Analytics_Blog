"""Refit the authors' composite ad-quality logit and change only its covariance."""

import numpy as np
import pandas as pd
from scipy.optimize import minimize
from scipy.special import expit, logit
from scipy.stats import norm
from scipy.optimize._numdiff import approx_derivative
from statsmodels.stats.multitest import multipletests
from data import load, RESULTS, TRAITS
from threadpoolctl import threadpool_limits


def fit():
    x, ids, y, sd = load()
    n = len(y)
    creator = ids[0]
    k = x.shape[1]

    def evaluate(theta, rows=False):
        eta = (x @ theta[:k])[creator]
        cuts = np.r_[-np.inf, theta[k:], np.inf]
        lo, hi = cuts[y], cuts[y + 1]
        flo, fhi = expit(lo - eta), expit(hi - eta)
        prob = fhi - flo
        if np.any(prob <= 0):
            return 1e30, np.zeros_like(theta)
        slope = flo + fhi - 1
        upper = fhi * (1 - fhi) / prob
        lower = -flo * (1 - flo) / prob
        if rows:
            scores = np.zeros((n, k + 8))
            scores[:, :k] = x[creator] * slope[:, None]
            scores[np.arange(n), k + y] = lower
            scores[np.arange(n), k + y + 1] = upper
            return np.c_[scores[:, :k], scores[:, k + 1 : -1]]
        gradient = np.r_[
            x.T @ np.bincount(creator, weights=slope),
            np.bincount(y, weights=upper)[:-1] + np.bincount(y, weights=lower)[1:],
        ]
        return -np.log(prob).sum(), -gradient

    start = np.r_[np.zeros(k), logit(np.cumsum(np.bincount(y) / n)[:-1])]
    fit = minimize(evaluate, start, jac=True, method="BFGS", options={"gtol": 1e-5})
    if np.max(np.abs(fit.jac)) > 0.002:
        raise RuntimeError(f"Unconverged likelihood score: {fit.message}")
    hessian = approx_derivative(lambda t: evaluate(t)[1], fit.x)
    bread = np.linalg.inv(hessian)
    scores = evaluate(fit.x, rows=True)
    by_creator = np.zeros((len(x), len(fit.x)))
    np.add.at(by_creator, creator, scores)
    correction = len(x) / (len(x) - 1) * (n - 1) / (n - len(fit.x))
    sandwich = correction * bread @ (by_creator.T @ by_creator) @ bread.T
    result = pd.DataFrame(
        [(h, a) for h in TRAITS for a in TRAITS], columns=["human", "ai"]
    )
    result["human_sd"] = np.repeat(sd, 5)
    result["beta"] = fit.x[10:k]
    for name, cov in [("independent", bread), ("creator", sandwich)]:
        se = np.sqrt(np.diag(cov))[10:k]
        result[name + "_se"] = se
        result[name + "_q"] = multipletests(
            2 * norm.sf(abs(result.beta / se)), method="fdr_bh"
        )[1]
    result["original_scale"] = result.beta / result.human_sd
    result.to_csv(RESULTS / "benchmark.csv", index=False)
    targets = {
        ("Extraversion", "Conscientiousness"): -0.670,
        ("Conscientiousness", "Agreeableness"): -0.525,
        ("Neuroticism", "Conscientiousness"): -0.424,
    }
    for key, published in targets.items():
        actual = result.set_index(["human", "ai"]).loc[key, "original_scale"]
        if abs(actual - published) > 0.02:
            raise ValueError(f"{key} differs from published target: {actual}")
    print(result.loc[result.independent_q < 0.05].round(4).to_string(index=False))


if __name__ == "__main__":
    with threadpool_limits(1):
        fit()
