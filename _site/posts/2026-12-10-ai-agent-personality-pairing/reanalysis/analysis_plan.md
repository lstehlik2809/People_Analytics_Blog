# Reanalysis plan: personality pairing and rated ad quality

Drafted 10 December 2026 after reading the published findings and replication code,
before fitting the new models. This is an exploratory, AI-assisted reanalysis,
not a preregistration or an independent replication with new participants.

## Question and scope

How robust are the reported human-trait × randomized AI-prompt interactions in
human-rated ad quality when repeated observations share creators, advertisements,
and raters, and the 25 interactions are regularized together?

The primary outcome is the authors' composite: the mean of each rater's text,
image, and stated click-likelihood scores, rounded to the nearest integer exactly
as in their ordinal-logit replication code. This is a perception-based 1–7
outcome, not observed advertising performance or general collaboration quality.
The rounding is retained to make the likelihood comparison interpretable; an
unrounded Gaussian-composite sensitivity analysis will assess this choice.

## Provenance and audit

- Paper: Ju & Aral, PNAS (2026), DOI 10.1073/pnas.2530627123; arXiv v4.
- Original code: https://github.com/harangju/personality-pairing (pin its commit).
- Data: OSF qr5ae, archive cyh46, version 1.
- Archive SHA-256: 75c2928eca3781c2c99ff5eb6f62f1237f49436ed4cf56db63eb040f80447576.
- Check uniqueness, joins, missingness, repeated ratings, trait coding, and counts.
- Convert human-trait -1 sentinels to missing and use the authors' complete-case
  trait sample. Show the difference between randomized participants and creators
  with rated output. Do not treat 30,000 ratings as 30,000 randomized people.
- Audit the difference between submitted and rated ads; do not silently conflate
  the two denominators.

## Estimand and models

Human traits are centered and standardized using unique eligible creators,
giving each creator equal weight in the scaling. AI prompt assignments are
coded -0.5/+0.5. A human × AI coefficient therefore describes the change in the
high-versus-low prompt contrast per one SD higher human trait, conditional on the
specified model. Human personality itself was not randomized.

1. Reproduce the authors' unclustered ordinal-logit composite model with all five
   human main effects, all five AI main effects, and all 25 interactions. Compare
   the three published headline coefficients with their published targets.
2. Fit a Bayesian cumulative-logit model with the same outcome, sample, and
   predictors, plus random intercepts for creator, ad (nested in creator), and
   rater (crossed with ads). Include all 25 interaction coefficients rather than
   selecting the three published winners.
3. Use a common zero-centered Normal prior for the 25 interactions, with its SD
   tau estimated from the data. Initial prior: tau ~ HalfNormal(0.3) on the
   log-odds / human-SD / high-versus-low prompt scale. Main effects:
   Normal(0, 0.5). Group SDs: HalfNormal(0.75). Thresholds: the ordered logits of
   cumulative Dirichlet(1,...,1) reference category probabilities; no additional
   unidentifiable fixed intercept.
4. Fit a same-likelihood hierarchical model with independent Normal(0,1)
   interaction priors to separate dependence modeling from joint shrinkage.
   Assess tau prior scales 0.15 and 0.6 as sensitivity checks where warranted.
5. Fit an unrounded Gaussian-composite multilevel sensitivity model on the same
   sample if ordinal results leave material uncertainty about rounding.

## Diagnostics and comparisons

Prior-predictive amendment: independent review found the initial broad setup
(main-effect SD 1 and group-SD HalfNormal(1)) put very little mass on the low
observed frequency of score 1. Before inspecting its posterior coefficients, we
selected the narrower, still symmetric priors above, which give plausible prior
predictive coverage of all seven category proportions. No thresholds were
centered on the observed frequencies. The original broader run is retained as a
sensitivity check. This data-informed calibration is disclosed; it is not a
prespecified prior elicitation. The original broader fit is named `hierarchical`
in the files; the calibrated main fit is named `primary`.

- Four NUTS chains; inspect convergence, rank/split R-hat, effective sample sizes,
  divergent transitions, energy diagnostics, and maximum-tree-depth events.
  Increase sampling only to address a concrete diagnostic problem.
- Prior predictive and posterior predictive checks on score distributions;
  inspect group-level variation as well as overall categories. Posterior
  predictive checks condition on observed group effects; they assess in-sample
  adequacy and do not establish prediction for new people, ads, or raters.
- Report posterior medians, 95% credible intervals, and directional posterior
  probabilities. These are not frequentist p-values or FDR guarantees.
- Show all 25 interactions and explicitly identify the three paper-highlighted
  cross-trait interactions. Independent review of the original OSF registration
  and SI S17 Table S39 corrected the initial chat/code-label interpretation:
  preregistration only partially covers this family, through some off-diagonal
  predictions; diagonal comparisons are marked unregistered in the explicit map.
  Do not label all diagonals confirmatory or all cross-trait terms exploratory.
- Compare coefficients on a common scale. Explain that marginal and conditional
  ordinal-logit coefficients are not generally identical, even without bias;
  include predicted-score contrasts where useful.
- A participant-clustered OLS check on the unrounded composite can isolate the
  change in standard errors without changing point estimates. Rater dependence
  needs separate treatment, so this is not a substitute for the crossed model.

## Interpretation limits

No assertion that the paper is wrong based on a coding concern alone. This is a
robustness check, not a proof of absence. Shared random-intercept normality,
proportional odds, independent random effects, linear moderation, missingness,
and the interaction prior remain assumptions. More productive creators have more
rated ads; output-volume selection and unequal contribution require discussion.
The analysis conditions on producing rated output with complete traits: 36 of
1,258 participants have no rated output and another seven rated creators have
incomplete trait data. This is not an ITT estimate for every randomized creator.
This analysis does not repair brief personality measurement, validate latent
personality in an AI, establish transfer to other tasks/models, estimate an
out-of-sample personalization policy, or reanalyse the field experiment.

## Reporting

Publish an English conversational post in Ludek's established style with a
prominent, natural disclosure: spontaneous end-to-end voice-initiated experiment,
AI-assisted analysis/drafting/checks, exploratory and provisional, not a new
default writing workflow. Include strengths and limitations before focusing on
the dependence issue. Use actual computed charts, a chart-derived preview,
auditable code, aggregate result tables, diagnostics, and primary-source links.
Do not publish the user's private planning sheet, unrelated data, or credentials.

## Dated implementation addendum — 10 December 2026

The original plan considered a separate unrounded Gaussian multilevel model
(the introductory wording said it would assess rounding; item 5 made the fit
conditional on remaining material uncertainty). That model was not run. The
completed sensitivity analysis instead uses the unrounded composite in OLS,
compares naive, ad-clustered, creator-clustered and two-way creator/rater
covariance estimates, and checks creator-equal weighting. These comparisons
address the concrete dependence and contribution-weighting concerns alongside
the primary Bayesian ordinal model and its prior sensitivities. They do not
isolate the effect of rounding within an otherwise identical Bayesian model.
This addendum records the change in implementation without rewriting the
original intention; the omitted Gaussian fit is also disclosed in the technical
supplement.
