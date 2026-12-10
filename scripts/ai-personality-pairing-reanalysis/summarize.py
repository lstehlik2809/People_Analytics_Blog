"""Summarize posterior draws, convergence and conditional predictive checks."""

import argparse
from itertools import product

import arviz_stats as az
import numpy as np
import pandas as pd
from scipy.special import expit
from data import load, ROOT, RESULTS, TRAITS
from diagnostics import discrepancies


def probability_contrast(draws):
    """Pr(Y >= 5), averaging equally over other prompt assignments and new random effects."""
    nodes, weights = np.polynomial.hermite.hermgauss(20)
    weights /= np.sqrt(np.pi)
    # Fourth cutpoint separates categories 4 and 5.
    prob_low = draws["baseline"][:, :4].sum(axis=1)
    threshold = np.log(prob_low / (1 - prob_low))
    random_sd = np.sqrt(sum(draws[k + "_sd"] ** 2 for k in ("creator", "ad", "rater")))
    other = np.array(list(product([-0.5, 0.5], repeat=4)))
    main = draws["main"]
    cells = {}
    for h in [-0.5, 0.5]:
        for a in [-0.5, 0.5]:
            prompt = np.insert(other, 1, a, axis=1)
            mean = (main[:, 2] * h - threshold)[:, None] + (
                main[:, 5:] + h * draws["pair"][:, 10:15]
            ) @ prompt.T
            marginal = expit(
                mean[:, :, None] + np.sqrt(2) * random_sd[:, None, None] * nodes
            )
            cells[h, a] = (marginal @ weights).mean(axis=1)
    return (cells[0.5, 0.5] - cells[0.5, -0.5]) - (cells[-0.5, 0.5] - cells[-0.5, -0.5])


def summarize(scale):
    chains = [np.load(ROOT / ".cache" / f"model-{scale}-{i}.npz") for i in range(4)]
    blocks = {k: np.stack([c[k] for c in chains]) for k in chains[0]}
    draws = {k: v.reshape(-1, *v.shape[2:]) for k, v in blocks.items()}
    names = [(h, a) for h in TRAITS for a in TRAITS]
    pairs = pd.DataFrame(names, columns=["human", "ai"])
    pairs[["low", "median", "high"]] = np.quantile(
        draws["pair"], [0.025, 0.5, 0.975], axis=0
    ).T
    pairs["p_negative"] = (draws["pair"] < 0).mean(axis=0)
    pairs.to_csv(RESULTS / f"interactions-{scale}.csv", index=False)
    diagnostics = []
    for key in [
        k
        for k in ["baseline", "main", "pair", "tau", "creator_sd", "ad_sd", "rater_sd"]
        if k in blocks
    ]:
        group = blocks[key].reshape(4, blocks[key].shape[1], -1)
        for i in range(group.shape[-1]):
            z = group[:, :, i]
            diagnostics.append(
                (
                    key,
                    i,
                    float(az.rhat(z)),
                    float(az.ess(z)),
                    float(az.ess(z, method="tail", prob=(0.05, 0.95))),
                )
            )
    pd.DataFrame(
        diagnostics, columns=["parameter", "index", "rhat", "ess_bulk", "ess_tail"]
    ).to_csv(RESULTS / f"diagnostics-{scale}.csv", index=False)
    _, ids, y, _ = load()
    predictive = pd.DataFrame(
        {
            "statistic": [f"category_{i}_fraction" for i in range(1, 8)]
            + ["creator_mean_sd", "ad_mean_sd", "rater_mean_sd"],
            "observed": discrepancies(y, ids),
        }
    )
    predictive[["low", "median", "high"]] = np.quantile(
        draws["predictive"], [0.025, 0.5, 0.975], axis=0
    ).T
    predictive.to_csv(RESULTS / f"predictive-{scale}.csv", index=False)
    quantities = {
        k: draws[k] for k in ("tau", "creator_sd", "ad_sd", "rater_sd") if k in draws
    }
    quantities["E_by_C_difference_percentage_points"] = 100 * probability_contrast(
        draws
    )
    quantities = pd.DataFrame(
        {k: np.quantile(v, [0.025, 0.5, 0.975]) for k, v in quantities.items()},
        index=["low", "median", "high"],
    ).T
    quantities.to_csv(RESULTS / f"summary-{scale}.csv")
    pd.DataFrame(
        {
            "chain": np.arange(4),
            "draws": blocks["num_steps"].shape[1],
            "divergences": blocks["diverging"].sum(axis=1),
            "max_leapfrog_steps": blocks["num_steps"].max(axis=1),
        }
    ).to_csv(RESULTS / f"sampling-{scale}.csv", index=False)
    print(quantities.round(4))
    print(
        "divergences",
        draws["diverging"].sum(),
        "max leapfrog steps",
        draws["num_steps"].max(),
    )
    print(pairs.iloc[[11, 8, 21]].round(4))


if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("--scale", default="0.3", help="Saved fit label, e.g. fixed-0.3")
    summarize(p.parse_args().scale)
