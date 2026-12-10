"""Independent unrounded-composite sensitivity checks.

Run from the project root: .venv/bin/python analysis/methods_check.py
This is deliberately independent of the Bayesian fitting code. Units are
original 1--7 score points per one creator-level SD of a measured human trait,
for the high-minus-low randomized AI-prompt contrast.
"""
from pathlib import Path
import json
import numpy as np
import pandas as pd
from scipy import stats
import statsmodels.api as sm
from statsmodels.stats.sandwich_covariance import cov_cluster, cov_cluster_2groups
from statsmodels.stats.multitest import multipletests

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / "research/osf/personality-pairing-osf"
OUT = ROOT / "analysis"
TRAITS = ["openness", "conscientiousness", "extraversion", "agreeableness", "neuroticism"]
H = [f"{t}_human" for t in TRAITS]
A = [f"{t}_model" for t in TRAITS]

p = pd.read_csv(DATA / "participants.csv")
r = pd.read_csv(DATA / "ad_ratings.csv")
s = pd.read_csv(DATA / "submissions.csv")
p[H] = p[H].replace(-1, np.nan)
assert not p.participant_id.duplicated().any()
assert not r.duplicated(["rater_id", "submission_id"]).any()
assert r.groupby("submission_id").participant_id.nunique().max() == 1
d = r.merge(p[["participant_id"] + H + A], on="participant_id", validate="many_to_one")
d["quality"] = d[["text", "image", "click"]].mean(axis=1)
d = d.dropna(subset=["quality"] + H + A).copy()
c = d.drop_duplicates("participant_id")
means, sds = c[H].mean(), c[H].std(ddof=1)
for h in H:
    d[h] = (d[h] - means[h]) / sds[h]
for a in A:
    d[a] -= .5
terms = H + A
for h in H:
    for a in A:
        term = f"{h}_x_{a}"
        d[term] = d[h] * d[a]
        terms.append(term)
X = sm.add_constant(d[terms])
y = d.quality
fit = sm.OLS(y, X).fit()
cid = pd.factorize(d.participant_id)[0]
rid = pd.factorize(d.rater_id)[0]
aid = pd.factorize(d.submission_id)[0]
twoway, creator_cov, rater_cov = cov_cluster_2groups(fit, cid, rid, use_correction=True)
covs = {
    "rating_ols_naive": fit.cov_params().to_numpy(),
    "rating_ols_hc1": fit.cov_HC1,
    "rating_ols_ad_cluster": cov_cluster(fit, aid, use_correction=True),
    "rating_ols_creator_cluster": creator_cov,
    "rating_ols_rater_cluster": rater_cov,
    "rating_ols_creator_rater_cluster": twoway,
}
rows = []
def collect(label, params, covariance, df):
    covariance = np.asarray(covariance)
    if np.min(np.diag(covariance)) < 0:
        raise ValueError(f"Negative variance in {label}")
    se = np.sqrt(np.diag(covariance))
    for j, term in enumerate(params.index):
        if "_x_" not in term:
            continue
        q = stats.t.ppf(.975, df)
        rows.append(dict(model=label,term=term,estimate=float(params.iloc[j]),
                         se=float(se[j]),lower=float(params.iloc[j]-q*se[j]),
                         upper=float(params.iloc[j]+q*se[j]),
                         p_value=float(2*stats.t.sf(abs(params.iloc[j]/se[j]),df)),
                         reference_df=float(df)))
for label, covariance in covs.items():
    # Conservative group reference df for inference, not model residual df.
    if label.endswith("creator_rater_cluster"):
        df = min(len(np.unique(cid)),len(np.unique(rid))) - 1
    elif label.endswith("creator_cluster"):
        df = len(np.unique(cid)) - 1
    elif label.endswith("rater_cluster"):
        df = len(np.unique(rid)) - 1
    elif label.endswith("ad_cluster"):
        df = len(np.unique(aid)) - 1
    else:
        df = fit.df_resid
    collect(label, fit.params, covariance, df)

# Each creator receives the same total weight while retaining rater-level rows.
# This changes the estimand/point estimates, unlike changing the covariance only.
weights = 1 / d.groupby("participant_id").quality.transform("size")
wfit = sm.WLS(y, X, weights=weights).fit()
wcov, _, _ = cov_cluster_2groups(wfit, cid, rid, use_correction=True)
collect("creator_equal_wls_creator_rater_cluster", wfit.params, wcov,
        min(len(np.unique(cid)),len(np.unique(rid))) - 1)

# Creator aggregate: equal ads within creator, then equal creators. Retains
# neither explicit rater dependence nor unequal reliability; reported only as
# a separate weighting check, not as the primary inference.
ads = d.groupby(["participant_id","submission_id"]).quality.mean()
cy = ads.groupby("participant_id").mean().rename("quality")
cx = d.drop_duplicates("participant_id").set_index("participant_id")[terms]
cx = sm.add_constant(cx.loc[cy.index])
cfit = sm.OLS(cy, cx).fit(cov_type="HC1")
collect("creator_equal_ad_equal_aggregate_hc1", cfit.params, cfit.cov_params(),
        cfit.df_resid)

result = pd.DataFrame(rows)
result["q_bh_25"] = result.groupby("model").p_value.transform(
    lambda v: multipletests(v.to_numpy(), method="fdr_bh")[1])
result.to_csv(OUT / "methods_check_interactions.csv", index=False)
target = ["extraversion_human_x_conscientiousness_model",
          "conscientiousness_human_x_agreeableness_model",
          "neuroticism_human_x_conscientiousness_model"]
brief = result[result.term.isin(target)].copy()
brief.to_csv(OUT / "methods_check_headlines.csv", index=False)
counts = {
    "participant_rows": len(p), "rated_rows_raw": len(r),
    "eligible_rating_rows":len(d),"eligible_creators":d.participant_id.nunique(),
    "eligible_ads": d.submission_id.nunique(),"eligible_raters":d.rater_id.nunique(),
    "submitted_ads": len(s), "raw_rated_ads":r.submission_id.nunique(),
    "unrated_submissions": int(len(set(s.submission_id)-set(r.submission_id))),
    "unrated_creators": int(len(set(p.participant_id)-set(r.participant_id))),
    "missing_trait_creators_with_rated_ads":int(len(set(r.participant_id)-set(d.participant_id))),
    "dimensional_missing_counts": r[["text","image","click"]].isna().sum().to_dict(),
    "ratings_per_ad_minimum":int(r.groupby("submission_id").size().min()),
    "rated_ads_with_less_than_three_ratings": int((r.groupby("submission_id").size()<3).sum()),
    "human_mean": means.to_dict(), "human_sd":sds.to_dict(),
    "notes": [
        "OLS outcomes are unrounded composite means of three 1--7 ratings.",
        "Two-way covariance clusters by creator and rater; creator subsumes ads.",
        "All rating-OLS rows have identical point estimates; only covariance changes.",
        "Creator-equal WLS inverse weights use eligible rating count per creator.",
        "Creator/ad equal aggregate is weighting sensitivity only, ignoring shared raters.",
        "All comparisons include all five human, five AI, and 25 interaction terms.",
        "q_bh_25 is BH over all 25 interactions separately per model; 95% confidence intervals are unadjusted."
    ]
}
(OUT / "methods_check_audit.json").write_text(json.dumps(counts,indent=2)+"\n")
print(json.dumps(counts,indent=2))
print(brief.to_string(index=False))
