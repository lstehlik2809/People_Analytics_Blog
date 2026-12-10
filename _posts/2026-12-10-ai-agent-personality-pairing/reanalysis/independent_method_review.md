# Independent AI-agent method review

A separate AI agent conducted this review on 10 December 2026 against the
released data, the pinned replication code, arXiv v4 main paper and its bundled
supplementary PDF, and the original OSF registrations. This was AI checking AI,
not an independent human methodological peer review or independent data
collection. The data counts and analysis scope below were checked directly
against the released files.

## The primary model is defensible

The outcome is the authors' rating-level, rounded mean of text quality, image
quality and stated click likelihood. The proposed cumulative-logit likelihood
preserves that outcome definition, while creator, advertisement and rater
intercepts represent the repeated and crossed observations. The ads are nested
in creators; raters cross ads. Randomized AI assignments are constant within
creator, so creator-level AI random slopes would not be identified by within-
creator treatment variation. The implemented model appropriately does not add
them.

All 25 measured-human-trait by randomized-AI-prompt interactions are included,
rather than selecting the three reported winners. The shared zero-centred
interaction prior is a substantive exchangeability/regularization assumption,
not an automatic guarantee of false-discovery control. A diffuse-interaction
comparison separates this assumption from the random-intercept model. The
normal residual random-effect distributions, proportional odds, linear
moderation, selection into rated output, and absence of additional AI-by-AI
interactions remain assumptions.

The interaction scale is the change in the high-versus-low AI prompt contrast
for a one-SD increase in the measured human trait. Standardization gives each
eligible creator equal weight. Original raw-human-scale coefficients must be
multiplied by the corresponding creator SD before comparison. The high-minus-
low AI contrast spans one unit under -0.5/+0.5 coding. Conditional multilevel
ordinal-logit coefficients need not equal marginal/unclustered coefficients,
even without bias, because of noncollapsibility. Population predictions should
integrate over new random effects when presented as predictions for new teams.

A negative moderation coefficient does not imply that every highly extraverted
person working with a high-conscientiousness prompt will produce poor ads. It
means the high-versus-low prompt contrast becomes less favourable as the
measured human trait increases, within the fitted model.

## Data verification

The independent script `methods_check.py` found 29,925 complete rating rows,
7,219 ads, 1,215 creators, and 1,168 raters. There are no duplicate ad-rater
pairs, every ad maps to one creator, and none of the three rating dimensions is
missing. The released archive has 7,537 submissions and 7,266 rated ads. Of
1,258 participant rows, 36 have no rated output, and a further seven rated
creators lack complete personality covariates. Thus the fitted sample is
conditional on producing rated output with complete traits; it is not an
intention-to-treat outcome for every originally randomized participant.

The released ratings contain 317 ads with fewer than three ratings. The paper
describes a sampling design intended to guarantee three ratings; do not silently
convert that intended design into a claim about every row of the released
analysis file. This observation alone does not establish an error in the paper.

## Independent frequentist sensitivities

`methods_check_interactions.csv` contains all 25 interactions for each model;
`methods_check_headlines.csv` extracts the three paper-highlighted pairings.
Outcomes are the unrounded composite on the 1–7 scale. Every model includes
five human main effects, five AI main effects and all 25 interactions.

Changing only the OLS covariance estimator leaves the coefficients unchanged.
Two-way creator-and-rater clustering roughly doubles standard errors for the
three headline terms compared with naive rating-level errors. Clustering only
by ad does not absorb correlation between different ads made by one creator.
In this unrounded OLS sensitivity, none of the 25 interactions passes BH at .05
when clustering by creator and rater (minimum adjusted p = .130). This is an
additional robustness result, not a reinterpretation of Bayesian posterior
probabilities as p-values.

Giving each creator equal total weight further attenuates the three headline
point estimates. For human extraversion × AI conscientiousness the unrounded
OLS estimate changes from -0.1155 to -0.0546 points per human SD; for human
conscientiousness × AI agreeableness, from -0.0691 to -0.0090; for human
neuroticism × AI conscientiousness, from -0.0828 to -0.0582. All three creator-
equal, two-way-clustered 95% confidence intervals cross zero. The aggregate
equal-creator/equal-ad check has a similar pattern, but does not independently
account for common raters and is only a weighting sensitivity.

Weighting is consequential because the original rating-level likelihood gives
more productive creators more observations. Equal weighting answers a different
question. Neither weighting rule universally dominates; report which one the
analysis uses and avoid describing the whole change as a standard-error issue.

## Preregistration: important correction

The original lab registration was recorded on 14 October 2024 at
https://osf.io/jfzha/. Its H5a explicitly predicted benefits for high human
openness combined with high AI conscientiousness or extraversion. These are
off-diagonal predictions. It broadly planned interaction analyses using
OLS/ANOVA with heteroskedasticity-robust errors. The three paper-highlighted
directions (human E × AI C, human C × AI A, human N × AI C) were not separately
specified as directional hypotheses in that registration.

The arXiv v4 supplement S17, Table S39 (printed pages S30–S31) explicitly labels
human × AI interactions on the ad-quality index/facets as only **partially**
covered by preregistered off-diagonal predictions. It labels diagonal same-trait
comparisons as exploratory (N), and likewise marks the BH correction families
as not preregistered. The same supplement's Table S32 and the replication code
use the inconsistent phrase "confirmatory diagonal interactions". The actual
registration and dedicated mapping table should determine reporting, rather
than that other table label. Do not frame all diagonal terms as confirmatory
or all off-diagonal terms as wholly unanticipated.

Defensible article wording: the study was preregistered, with partial coverage
of the reported interaction analyses; it was not a set of 25 exact directional
predictions registered in advance. This reanalysis is exploratory.

## What this review cannot establish

The study's strengths include randomized factorial prompt assignments, a real
creative task, a separate rater sample, a field extension, and open data/code.
Reproducing the three original coefficients to within 0.001 is strong evidence
that the published composite results are reproducible from the released files.
The Bayesian model changes the dependence and regularization assumptions; it
does not make the original experiment disappear or prove personality pairing
has no effect. Nor does it fix short personality measurement, validate latent
personality in an AI model, generalize beyond this task and model snapshot, or
validate a personalized allocation policy on held-out people. It does not
reanalyse the field outcomes.

## Consulted primary sources

- Ju & Aral, *Personality pairing improves human–AI collaboration*:
  https://doi.org/10.1073/pnas.2530627123
- Main paper, arXiv v4: https://arxiv.org/html/2511.13979v4
- Supplement `anc/Pairing_SI.pdf` bundled in the v4 source archive:
  https://arxiv.org/src/2511.13979v4
- Released data: https://osf.io/qr5ae/, archive
  https://osf.io/download/cyh46/
- Replication code pinned at
  https://github.com/harangju/personality-pairing/tree/5031eea6ddb4aa5dc070a7e6b06c86b8bba82c23
- Lab preregistration: https://osf.io/jfzha/ (retrieved through
  https://api.osf.io/v2/registrations/jfzha/)
- Field preregistration: https://osf.io/95dhu/ (retrieved through
  https://api.osf.io/v2/registrations/95dhu/)
