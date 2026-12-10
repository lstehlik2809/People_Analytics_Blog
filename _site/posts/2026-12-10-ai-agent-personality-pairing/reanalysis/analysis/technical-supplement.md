# Technical supplement: reanalysing personality pairing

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
75c2928eca3781c2c99ff5eb6f62f1237f49436ed4cf56db63eb040f80447576
```

The public reproducibility package contains our code and aggregate outputs;
its downloader retrieves and verifies the original data. It does not republish
participant-level data. Analysis, drafting and checking were performed by AI
agents under Ludek's direction. No independent human methodological peer review
has been performed.

## Data and estimand

The archive contains 1,258 participant records,
7,537 submissions and 30,126 ratings
covering 7,266 ads. After complete-case trait filtering, the
analysis uses **29,925 ratings, 7,219
ads, 1,215 creators and 1,168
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

$$P(Y_{car}\leq k)=\operatorname{logit}^{-1}(\kappa_k-\eta_{car}).$$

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

| Human × AI trait | Published raw β | Reproduced raw β | Reproduced β per human SD |
| --- | --- | --- | --- |
| Extraversion × Conscientiousness | -0.670 | -0.670392 | -0.136 |
| Conscientiousness × Agreeableness | -0.525 | -0.524532 | -0.085 |
| Neuroticism × Conscientiousness | -0.424 | -0.423722 | -0.093 |

All three differ from their published targets by less than 0.001. Raw coefficients
use the authors' human-trait scale; SD-scaled coefficients permit comparison
with our parameterization. Even on that scale, conditional multilevel and
marginal/unclustered ordinal coefficients need not coincide because of
noncollapsibility. Changes cannot all be labelled bias correction.

## Bayesian results

Entries below are posterior medians and **95% equal-tailed credible intervals**
on the log-odds interaction scale. They are conditional on model and priors.
P(β < 0) is a posterior directional probability, not a p-value.

| Human × AI trait | Primary median [95% CrI] | Primary P(β < 0) | Independent priors [95% CrI] | Broader nuisance priors [95% CrI] |
| --- | --- | --- | --- | --- |
| Extraversion × Conscientiousness | -0.0013 [-0.0406, 0.0216] | 59.8% | -0.0706 [-0.1787, 0.0378] | -0.0013 [-0.0423, 0.0211] |
| Conscientiousness × Agreeableness | -0.0013 [-0.0418, 0.0222] | 59.7% | -0.0670 [-0.1755, 0.0401] | -0.0011 [-0.0427, 0.0223] |
| Neuroticism × Conscientiousness | -0.0004 [-0.0356, 0.0275] | 54.0% | -0.0577 [-0.1681, 0.0578] | -0.0003 [-0.0357, 0.0273] |

In the primary model, 25 of 25 interaction intervals include zero.
The posterior median shared interaction SD is 0.0104, with 95% CrI
[0.0005, 0.0363]. This pooling explains why primary intervals
can be narrower than those under independent priors. It does not prove that
all true interactions equal zero. [All 25 primary estimates](results/primary_interactions.csv)
and [the independent-prior comparison](results/diffuse_interactions.csv) are available.

The independent-prior comparison has 1 interaction interval excluding zero (human conscientiousness × AI openness: 0.1303 [0.0213, 0.2363]). This exploratory finding should be visible too; it is not an independently validated pairing recommendation.

HalfNormal τ scales 0.15 and 0.6 were checked by importance-reweighting primary
posterior draws by the alternative/original prior-density ratio. The minimum
weight-overlap ESS is 100.00% of the retained draw count; this is **not**
MCMC ESS. 75 of 75 intervals across the three scales include zero,
and the largest interaction-median change across scales is 0.000038.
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

| Human × AI trait | Primary score contrast | Independent-prior score contrast |
| --- | --- | --- |
| Extraversion × Conscientiousness | -0.0008 [-0.0228, 0.0120] | -0.0394 [-0.1002, 0.0211] |
| Conscientiousness × Agreeableness | -0.0007 [-0.0234, 0.0125] | -0.0375 [-0.0983, 0.0224] |
| Neuroticism × Conscientiousness | -0.0002 [-0.0199, 0.0155] | -0.0322 [-0.0940, 0.0325] |

Gauss–Hermite quadrature uses 30 nodes; comparison with 50 nodes on a posterior
subsample is recorded in [the integration audit](results/marginal_contrast_audit.json).

## Computation and checks

The Bayesian fits used NUTS, target acceptance 0.9 and maximum tree depth 10.
The optimized observed-category likelihood and its gradient were numerically
checked against NumPyro's OrderedLogistic implementation. The primary run was extended from 1,000 to 2,000 retained draws per chain to resolve borderline initial threshold diagnostics (maximum R-hat 1.0108; minimum bulk ESS 290).

| Model | Chains | Warm-up / retained draws per chain | Seed | Fit minutes |
| --- | --- | --- | --- | --- |
| Primary, shared shrinkage | 4 | 1,000 / 2,000 | 20261210 | 4.6 |
| Independent interaction priors | 4 | 1,000 / 1,000 | 20261212 | 5.7 |
| Original broader nuisance priors | 4 | 1,000 / 1,000 | 20261210 | 3.5 |

| Model | Maximum rank/folded R-hat¹ | Minimum bulk / tail ESS² | Divergences | Tree-depth limit | E-BFMI range |
| --- | --- | --- | --- | --- | --- |
| Primary, shared shrinkage | 1.0088 | 647 / 1243 | 0 | 0 | 0.60–0.67 |
| Independent interaction priors | 1.0083 | 421 / 964 | 0 | 0 | 0.58–0.69 |
| Original broader nuisance priors | 1.0082 | 485 / 1064 | 0 | 0 | 0.59–0.67 |

¹ Across checked global parameters and all standardized random effects.
² Across global parameters; per-group minima are also recorded in the JSON.

Posterior predictive checks use 200 posterior draws and condition on observed
group effects. Observed proportions for 7 of seven outcome categories
fall inside their simulated 95% predictive ranges. Group-average dispersion is
also checked (values are SDs of average scores):

| Grouping | Observed SD | Predicted median SD [95% predictive range] |
| --- | --- | --- |
| Creator | 0.565 | 0.574 [0.553, 0.600] |
| Rater | 0.918 | 0.925 [0.910, 0.941] |
| Ad | 0.913 | 0.906 [0.893, 0.921] |

These are in-sample adequacy checks, not held-out predictions for new creators,
ads or raters. Versions: Python 3.12.16, numpy 2.3.5, pandas 3.1.2, scipy 1.17.0, statsmodels 0.15.0, jax 0.12.1, numpyro 0.22.0.

## Unrounded-outcome and weighting sensitivities

An independent OLS analysis uses the unrounded composite and all 35 predictors.
Two-way creator/rater clustering allows dependence between different ads from
one creator and different ratings by one rater. Changing the covariance
estimator alone preserves point estimates while widening uncertainty. None of
the 25 creator/rater-clustered interactions passes BH at .05 (minimum q =
0.130); these p-value adjustments are distinct from Bayesian inference.

Giving each creator equal total weight further changes estimates. The table
shows **95% frequentist confidence intervals**, with two-way clustering in both
columns, in original 1–7 score points per human-trait SD. These intervals are
not multiplicity-adjusted; adjusted p-values are supplied separately:

| Human × AI trait | Rating-weighted OLS [95% CI] | Creator-equal WLS [95% CI] |
| --- | --- | --- |
| Extraversion × Conscientiousness | -0.1155 [-0.1965, -0.0345] | -0.0546 [-0.1277, 0.0186] |
| Conscientiousness × Agreeableness | -0.0691 [-0.1591, 0.0209] | -0.0090 [-0.0792, 0.0613] |
| Neuroticism × Conscientiousness | -0.0828 [-0.1586, -0.0070] | -0.0582 [-0.1301, 0.0136] |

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
