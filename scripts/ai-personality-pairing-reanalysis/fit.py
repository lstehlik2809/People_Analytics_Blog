"""One NUTS chain of the cross-classified cumulative-logit model."""

import argparse
import os

# Pin each parallel chain before the numerical libraries create their thread pools.
if "PAIRING_CHAIN_CPU" in os.environ and hasattr(os, "sched_setaffinity"):
    os.sched_setaffinity(0, {int(os.environ["PAIRING_CHAIN_CPU"])})
os.environ["JAX_ENABLE_X64"] = "True"
import jax.numpy as jnp
from jax.nn import log_sigmoid
from jax.random import PRNGKey
import numpy as np
import numpyro
import numpyro.distributions as dist
from numpyro.infer import MCMC, NUTS
from data import load, ROOT


def model(x, ids, y, prior_scale, fixed_scale):
    # At average covariates and zero random effects, draw ordered cutpoints
    # from baseline probabilities on the seven observed categories.
    probs = numpyro.sample("baseline", dist.Dirichlet(jnp.full(7, 2.0)))
    cdf = jnp.cumsum(probs)[:-1]
    cuts = jnp.log(cdf) - jnp.log1p(-cdf)
    bounds = jnp.concatenate([jnp.array([-100.0]), cuts, jnp.array([100.0])])
    main = numpyro.sample("main", dist.Normal(0.0, 1.0).expand([10]).to_event(1))
    tau = (
        prior_scale
        if fixed_scale
        else numpyro.sample("tau", dist.HalfNormal(prior_scale))
    )
    z = numpyro.sample("z_pair", dist.Normal(0.0, 1.0).expand([25]).to_event(1))
    beta = numpyro.deterministic("pair", tau * z)
    eta = (x @ jnp.concatenate([main, beta]))[ids[0]]
    for name, ix in zip(["creator", "ad", "rater"], ids):
        scale = numpyro.sample(name + "_sd", dist.HalfNormal(1.5))
        n = int(ix.max()) + 1
        z_group = numpyro.sample(
            name + "_z", dist.Normal(0.0, 1.0).expand([n]).to_event(1)
        )
        eta = eta + scale * z_group[ix]
    lo, hi = bounds[y], bounds[y + 1]
    # Stable log of sigmoid(hi-eta) minus sigmoid(lo-eta).
    ll = log_sigmoid(hi - eta) + log_sigmoid(eta - lo) + jnp.log(-jnp.expm1(lo - hi))
    numpyro.factor("observed_rating", jnp.sum(ll))


if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("--chain", type=int, required=True)
    p.add_argument(
        "--fixed-scale",
        action="store_true",
        help="Fix interaction prior SD instead of learning it",
    )
    p.add_argument("--scale", type=float, default=0.30)
    p.add_argument("--warmup", type=int, default=650)
    p.add_argument("--draws", type=int, default=800)
    args = p.parse_args()
    x, ids, y, sd = load()
    kernel = NUTS(
        lambda: model(jnp.asarray(x), ids, y, args.scale, args.fixed_scale),
        target_accept_prob=0.85,
    )
    sampler = MCMC(
        kernel, num_warmup=args.warmup, num_samples=args.draws, progress_bar=False
    )
    sampler.run(PRNGKey(9400 + args.chain), extra_fields=("diverging", "num_steps"))
    samples = sampler.get_samples()
    output = {
        k: np.asarray(v)
        for k, v in samples.items()
        if not k.endswith("_z") and k != "z_pair"
    }
    output.update({k: np.asarray(v) for k, v in sampler.get_extra_fields().items()})
    # Conditional posterior predictive checks by category and by grouping unit.
    rng = np.random.default_rng(10800 + args.chain)
    checks = []
    for i in np.linspace(0, args.draws - 1, min(80, args.draws), dtype=int):
        eta = (x @ np.r_[output["main"][i], output["pair"][i]])[ids[0]]
        for name, ix in zip(["creator", "ad", "rater"], ids):
            eta += output[name + "_sd"][i] * np.asarray(samples[name + "_z"][i])[ix]
        cdf = np.cumsum(output["baseline"][i])[:-1]
        sim = np.searchsorted(np.log(cdf / (1 - cdf)), eta + rng.logistic(size=len(y)))
        from diagnostics import discrepancies

        checks.append(discrepancies(sim, ids))
    output["predictive"] = np.array(checks)
    spec = f"fixed-{args.scale}" if args.fixed_scale else str(args.scale)
    target = ROOT / ".cache" / f"model-{spec}-{args.chain}.npz"
    np.savez_compressed(target, **output)
    print(target.name, "mean leapfrog steps", output["num_steps"].mean(), flush=True)
