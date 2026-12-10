"""Build the technical supplement directly from completed analysis outputs."""
from pathlib import Path
import json
import platform
import importlib
import pandas as pd

HERE = Path(__file__).resolve().parent
RESULTS = HERE / "results"

def load_json(name):
    return json.loads((RESULTS / name).read_text())

def table(headers, rows):
    return "\n".join(["| " + " | ".join(headers) + " |",
                       "| " + " | ".join(["---"] * len(headers)) + " |"] +
                      ["| " + " | ".join(map(str,row)) + " |" for row in rows])

def interval(row):
    return f"{row['median']:.4f} [{row['lower']:.4f}, {row['upper']:.4f}]"

def main():
    audit = load_json("data_audit.json")
    original = load_json("original_ordinal.json")
    names = ["primary", "diffuse", "hierarchical"]
    labels = {"primary":"Primary, shared shrinkage", "diffuse":"Independent interaction priors",
              "hierarchical":"Original broader nuisance priors"}
    diagnostics = {name:load_json(name+"_diagnostics.json") for name in names}
    summaries = {name:pd.read_csv(RESULTS/(name+"_diagnostics.csv")) for name in names}
    effects = {name:pd.read_csv(RESULTS/(name+"_interactions.csv")) for name in names}
    sensitivity = pd.read_csv(HERE / "methods_check_interactions.csv")
    ppc = pd.read_csv(RESULTS / "primary_ppc.csv")
    ppc_groups = load_json("primary_ppc_groups.json")
    hyper = pd.read_csv(RESULTS / "hyperprior_sensitivity.csv")
    hyper_diag = load_json("hyperprior_sensitivity_diagnostics.json")
    marginal = pd.read_csv(RESULTS / "marginal_score_contrasts.csv")
    main_diag = diagnostics["primary"]
    run_rows = [[labels[name], d['chains'],
                 f"{d['warmup_per_chain']:,} / {d['draws_per_chain']:,}",
                 d['seed'], f"{d['elapsed_seconds']/60:.1f}"]
                for name,d in diagnostics.items()]
    extension_note = ("The primary run was extended from 1,000 to "
                      f"{main_diag['draws_per_chain']:,} retained draws per chain "
                      "to resolve borderline initial threshold diagnostics "
                      "(maximum R-hat 1.0108; minimum bulk ESS 290).") if main_diag['draws_per_chain']>1000 else ""
    targets = [(x['human'],x['ai']) for x in original['checks']]
    def effect(name,h,a):
        return effects[name].query("human == @h and ai == @a").iloc[0]
    original_rows = [[f"{v['human'].capitalize()} × {v['ai'].capitalize()}",
                      f"{v['target']:.3f}",f"{v['actual']:.6f}",
                      f"{v['actual']*audit['human_sd'][v['human']]:.3f}"]
                     for v in original['checks']]
    marginal_rows=[]
    for h,a in targets:
        vv=[]
        for model in ['primary','diffuse']:
            v=marginal.query("model == @model and human == @h and ai == @a").iloc[0]
            vv.append(interval(v))
        marginal_rows.append([f"{h.capitalize()} × {a.capitalize()}"]+vv)
    bayes_rows = [[f"{h.capitalize()} × {a.capitalize()}",interval(effect('primary',h,a)),
                   f"{effect('primary',h,a)['prob_negative']:.1%}",
                   interval(effect('diffuse',h,a)),interval(effect('hierarchical',h,a))]
                  for h,a in targets]
    diag_rows=[]
    for name in names:
        d=diagnostics[name];g=d['global_parameters']
        rmax=max(v['max_rhat'] for v in d['random_effects'].values())
        diag_rows.append([labels[name],f"{max(g['max_rhat'],rmax):.4f}",
                          f"{g['min_ess_bulk']:.0f} / {g['min_ess_tail']:.0f}",
                          d['divergences'],d['tree_depth_limit_events'],
                          f"{min(d['energy_bfmi_by_chain']):.2f}–{max(d['energy_bfmi_by_chain']):.2f}"])
    ols_rows=[]
    for h,a in targets:
        term=f"{h}_human_x_{a}_model"
        same=sensitivity.query("model == 'rating_ols_creator_rater_cluster' and term == @term").iloc[0]
        equal=sensitivity.query("model == 'creator_equal_wls_creator_rater_cluster' and term == @term").iloc[0]
        ols_rows.append([f"{h.capitalize()} × {a.capitalize()}",
                        f"{same.estimate:.4f} [{same.lower:.4f}, {same.upper:.4f}]",
                        f"{equal.estimate:.4f} [{equal.lower:.4f}, {equal.upper:.4f}]"])
    group_rows=[[k.replace('_mean_sd','').capitalize(),f"{v['observed']:.3f}",
                 f"{v['predicted_median']:.3f} [{v['lower']:.3f}, {v['upper']:.3f}]"]
                for k,v in ppc_groups.items()]
    count_crossing=int(((effects['primary'].lower<=0)&(effects['primary'].upper>=0)).sum())
    tau=summaries['primary'].query("parameter == 'tau[0]'").iloc[0]
    diffuse_nonzero=effects['diffuse'].query("lower > 0 or upper < 0")
    diffuse_notes=[]
    for _,v in diffuse_nonzero.iterrows():
        diffuse_notes.append(f"human {v.human} × AI {v.ai}: {interval(v)}")
    diffuse_note = (f"The independent-prior comparison has {len(diffuse_nonzero)} "
                    "interaction interval excluding zero (" + "; ".join(diffuse_notes) +
                    "). This exploratory finding should be visible too; it is not "
                    "an independently validated pairing recommendation.") if len(diffuse_nonzero) else "All independent-prior interaction intervals also include zero."
    overlap_pct=min(v['importance_weight_ess']/v['draws'] for v in hyper_diag['scenarios'])*100
    hyper_cross=int(((hyper.lower<=0)&(hyper.upper>=0)).sum())
    median_spread=hyper.groupby(['human','ai'])['median'].agg(lambda s:s.max()-s.min()).max()
    category_covered=int(((ppc.observed>=ppc.lower)&(ppc.observed<=ppc.upper)).sum())
    min_q=sensitivity.query("model == 'rating_ols_creator_rater_cluster'").q_bh_25.min()
    versions=[f"Python {platform.python_version()}"]
    for package in ['numpy','pandas','scipy','statsmodels','jax','numpyro']:
        versions.append(f"{package} {importlib.import_module(package).__version__}")
    text=rf'''# Technical supplement: reanalysing personality pairing

*Analysis date: 10 December 2026. Exploratory analysis of existing public data.*

## Scope and provenance

This analysis asks how the human-personality × randomized-AI-prompt interactions
in **human-rated ad quality** change when ratings share creators, advertisements,
and raters, and the 25 interactions are regularized together. It does not
reanalyse real advertising clicks, costs, or teamwork outcomes. Reusing these
data is a computational reproduction and robustness check, not an independent
replication with new participants.

The source is Ju and Aral's [PNAS paper](https://doi.org/10.1073/pnas.2530627123),
checked against [arXiv v4](https://arxiv.org/html/2511.13979v4), its supplement,
and [OSF data](https://osf.io/qr5ae/). The [original replication-code commit](https://github.com/harangju/personality-pairing/tree/5031eea6ddb4aa5dc070a7e6b06c86b8bba82c23) is
`5031eea6ddb4aa5dc070a7e6b06c86b8bba82c23`. The downloadable archive is
[cyh46, version 1](https://osf.io/download/cyh46/), with SHA-256:

```
{audit['provenance']['archive_sha256']}
```

The public reproducibility package contains our code and aggregate outputs;
its downloader retrieves and verifies the original data. It does not republish
participant-level data. Analysis, drafting and checking were performed by AI
agents under Ludek's direction. No independent human methodological peer review
has been performed.

## Data and estimand

The archive contains {audit['all_participants']:,} participant records,
{audit['submitted_ads']:,} submissions and {audit['all_rating_rows']:,} ratings
covering {audit['rated_ads']:,} ads. After complete-case trait filtering, the
analysis uses **{audit['eligible_rating_rows']:,} ratings, {audit['eligible_ads']:,}
ads, {audit['eligible_creators']:,} creators and {audit['eligible_raters']:,}
raters**. There are 36 participants without rated output and seven additional
rated creators with incomplete trait data. No rating dimension is missing,
ad–rater pairs are unique, and every ad maps to one creator. Sentinels of −1 in
human traits are treated as missing. See [the audit](results/data_audit.json).

The outcome is each rater's mean text-quality, image-quality and stated-click-
likelihood rating, rounded to the nearest integer exactly as in the released
ordinal-model code. It ranges from 1 to 7. Stated click likelihood is not actual
clicking. Analysis is conditional on eligible rated output, not an intention-
to-treat outcome for every randomized creator.

Human traits are centred and divided by their sample SD across unique eligible
creators; AI assignments are coded −0.5/+0.5. An interaction coefficient is the
change in the high-versus-low AI prompt contrast per one human-trait SD.
Human personality was measured, not randomized. The causal intervention is the
prompt assignment, subject to the design and selection assumptions.

## Model and priors

For category k, the cumulative-logit model is

$$P(Y_{{car}}\leq k)=\operatorname{{logit}}^{{-1}}(\kappa_k-\eta_{{car}}).$$

The linear predictor contains all five human traits, five AI assignments, their
25 cross-products, and zero-centred normal intercepts for creator c, ad a, and
rater r. Ads nest within creators; raters cross ads. There is no separate fixed
intercept because the ordered thresholds already locate the latent scale.

Primary main-effect priors are Normal(0, 0.5). Interactions follow
Normal(0, τ), with τ ~ HalfNormal(0.3). Creator, ad and rater SDs each have
HalfNormal(0.75) priors. Ordered thresholds are logits of cumulative probabilities
drawn from Dirichlet(1,1,1,1,1,1,1). This does not centre thresholds on the observed
category frequencies.

An initial broader setup used main-effect SD 1 and group-SD HalfNormal(1).
Prior-predictive checking against the observed category proportions motivated
the narrower priors **before inspection of that run's posterior coefficients**.
This data-informed calibration is disclosed; it is not prespecified elicitation.
The original run is retained as `hierarchical`; the calibrated run is `primary`.
The `diffuse` comparison retains primary nuisance priors but gives each
interaction an independent Normal(0,1) prior. No result-based interaction selection
was used. The shared τ assumption is regularization, not guaranteed FDR control.

## Reproducing the published coefficients

The original unclustered ordinal model converged. These are its three highlighted
interactions, with human trait named first:

{table(['Human × AI trait','Published raw β','Reproduced raw β','Reproduced β per human SD'],original_rows)}

All three differ from their published targets by less than 0.001. Raw coefficients
use the authors' human-trait scale; SD-scaled coefficients permit comparison
with our parameterization. Even on that scale, conditional multilevel and
marginal/unclustered ordinal coefficients need not coincide because of
noncollapsibility. Changes cannot all be labelled bias correction.

## Bayesian results

Entries below are posterior medians and **95% equal-tailed credible intervals**
on the log-odds interaction scale. They are conditional on model and priors.
P(β < 0) is a posterior directional probability, not a p-value.

{table(['Human × AI trait','Primary median [95% CrI]','Primary P(β < 0)','Independent priors [95% CrI]','Broader nuisance priors [95% CrI]'],bayes_rows)}

In the primary model, {count_crossing} of 25 interaction intervals include zero.
The posterior median shared interaction SD is {tau['median']:.4f}, with 95% CrI
[{tau['lower']:.4f}, {tau['upper']:.4f}]. This pooling explains why primary intervals
can be narrower than those under independent priors. It does not prove that
all true interactions equal zero. [All 25 primary estimates](results/primary_interactions.csv)
and [the independent-prior comparison](results/diffuse_interactions.csv) are available.

{diffuse_note}

HalfNormal τ scales 0.15 and 0.6 were checked by importance-reweighting primary
posterior draws by the alternative/original prior-density ratio. The minimum
weight-overlap ESS is {overlap_pct:.2f}% of the retained draw count; this is **not**
MCMC ESS. {hyper_cross} of {len(hyper)} intervals across the three scales include zero,
and the largest interaction-median change across scales is {median_spread:.6f}.
This is a local hyperprior sensitivity check, not an independent refit or a
test of every possible regularization assumption. [Results and overlap checks](results/hyperprior_sensitivity_diagnostics.json)
are included with the [scenario estimates](results/hyperprior_sensitivity.csv).

For interpretation in 1–7 score points, we also compute a model-based
difference-in-differences: the high-minus-low AI contrast at human +1 SD, minus
that contrast at −1 SD, divided by two. Other human traits are held at their
means, the other four AI traits are averaged over all 16 assignments, and new
creator/ad/rater intercepts are integrated over their fitted normal distributions.
These are illustrative moderation contrasts, not the value of a personalization
policy. Entries are medians [95% CrI]:

{table(['Human × AI trait','Primary score contrast','Independent-prior score contrast'],marginal_rows)}

Gauss–Hermite quadrature uses 30 nodes; comparison with 50 nodes on a posterior
subsample is recorded in [the integration audit](results/marginal_contrast_audit.json).

## Computation and checks

The Bayesian fits used NUTS, target acceptance 0.9 and maximum tree depth 10.
The optimized observed-category likelihood and its gradient were numerically
checked against NumPyro's OrderedLogistic implementation. {extension_note}

{table(['Model','Chains','Warm-up / retained draws per chain','Seed','Fit minutes'],run_rows)}

{table(['Model','Maximum rank/folded R-hat¹','Minimum bulk / tail ESS²','Divergences','Tree-depth limit','E-BFMI range'],diag_rows)}

¹ Across checked global parameters and all standardized random effects.
² Across global parameters; per-group minima are also recorded in the JSON.

Posterior predictive checks use 200 posterior draws and condition on observed
group effects. Observed proportions for {category_covered} of seven outcome categories
fall inside their simulated 95% predictive ranges. Group-average dispersion is
also checked (values are SDs of average scores):

{table(['Grouping','Observed SD','Predicted median SD [95% predictive range]'],group_rows)}

These are in-sample adequacy checks, not held-out predictions for new creators,
ads or raters. Versions: {', '.join(versions)}.

## Unrounded-outcome and weighting sensitivities

An independent OLS analysis uses the unrounded composite and all 35 predictors.
Two-way creator/rater clustering allows dependence between different ads from
one creator and different ratings by one rater. Changing the covariance
estimator alone preserves point estimates while widening uncertainty. None of
the 25 creator/rater-clustered interactions passes BH at .05 (minimum q =
{min_q:.3f}); these p-value adjustments are distinct from Bayesian inference.

Giving each creator equal total weight further changes estimates. The table
shows **95% frequentist confidence intervals**, with two-way clustering in both
columns, in original 1–7 score points per human-trait SD. These intervals are
not multiplicity-adjusted; adjusted p-values are supplied separately:

{table(['Human × AI trait','Rating-weighted OLS [95% CI]','Creator-equal WLS [95% CI]'],ols_rows)}

The weighting change answers a different question; it is not a universally
superior correction. More productive creators contribute more observations to
the rating-level model. A separate creator-equal/ad-equal aggregate analysis has
a similar pattern, but does not explicitly account for shared raters. The
[complete sensitivity table](methods_check_interactions.csv) reports all variants.
These OLS checks address rounding and weighting jointly; they do not isolate
rounding alone within an otherwise identical Bayesian ordinal model. The
separate Gaussian multilevel fit considered in the plan was not run.

## Preregistration and remaining limits

The [lab preregistration](https://osf.io/jfzha/) predicted benefits of high human
openness with high AI conscientiousness or extraversion. SI S17, Table S39
(pp. S30–S31; [v4 source archive](https://arxiv.org/src/2511.13979v4)) describes
only partial preregistration coverage of the ad-quality interaction family,
marks diagonal same-trait comparisons as unregistered, and marks BH correction
families as unregistered. Its explicit map and original registration take
precedence over an inconsistent “confirmatory diagonal” label elsewhere in
the supplement/code. Our analysis is exploratory too.

Remaining assumptions include proportional odds, linear moderation, normal
random effects independent of modeled predictors, exchangeability of the 25
interactions, complete-case selection and the treatment of output volume.
Neither this model nor the OLS checks repair brief personality measurement,
establish that AI has latent human personality, validate a matching policy on
new people, or generalize beyond this task and model snapshot. The randomized
design, separate raters, field extension and openly released materials remain
strengths of the original study. Reproducing its estimates and finding model
sensitivity can both be true.
'''
    (HERE / 'technical-supplement.md').write_text(text)
    print('Wrote',HERE / 'technical-supplement.md','words',len(text.split()))

if __name__ == '__main__':
    main()
