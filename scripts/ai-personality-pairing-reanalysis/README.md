# Does an AI teammate’s prompt work differently for different people?

A reproducible reanalysis of the composite human-rated ad-quality outcome in Harang Ju and Sinan Aral’s 2026 personality-pairing experiment. GPT-6 in Codex produced the analysis and accompanying blog post. Additional same-model agents independently checked the sample, benchmark, implementation and source interpretation. The analysis has not undergone independent human statistical review.

[Read the article](https://blog-about-people-analytics.netlify.app/posts/2026-12-10-ai-agent-personality-pairing/) · [Journal paper](https://doi.org/10.1073/pnas.2530627123) · [OSF data](https://osf.io/qr5ae/) · [Original analysis code at the inspected revision](https://github.com/harangju/personality-pairing/blob/5031eea6ddb4aa5dc070a7e6b06c86b8bba82c23/replicate.py)

## Reproduce

Install [uv](https://docs.astral.sh/uv/) and run the following in **this directory**. Python 3.12 and the dependencies in the checked-in lockfile can be installed by uv. The first run downloads the public OSF archive, verifies its SHA-256 digest and caches it locally. No credentials or paid AI services are required.

```sh
uv sync --frozen --python 3.12
uv run --frozen python run.py --jobs 4
```

Use `--jobs 1` for one chain at a time on a smaller machine. Four concurrent CPU chains used about 7 GB in the original environment. The full command fits three specifications, rebuilds the summary CSVs and exports both PNGs. Seeds are fixed. Small numerical differences are possible across operating systems or numerical libraries. Plotting alone with the committed tables takes `uv run --frozen python figures.py`. The two-way clustered independent review check can also be run with `uv run --frozen python review_cluster.py`.

## Sample and target

The OSF archive SHA-256 is `75c2928eca3781c2c99ff5eb6f62f1237f49436ed4cf56db63eb040f80447576`. The script reads only participants.csv and ad_ratings.csv. The ratings table contains 30,126 evaluations of 7,266 ads from 1,222 distinct creators. Of the 1,258 enrolled human–AI creators, 36 contributed no rated ad. Missing human trait values (including the authors’ −1 sentinel convention) remove another 7 creators and 201 ratings. The analysis includes 1,215 creators, 7,219 ads, 1,168 raters and 29,925 ratings, with all 32 AI prompt combinations represented. No measured rating component is missing in this archive.

The outcome is the rounded average of the rater’s 1–7 text, image and click-likelihood scores. Call a combination an “interaction” when the high-minus-low effect of one randomized AI prompt dimension varies along one measured human trait, holding the other modeled predictors constant. Each human score is centered and scaled using the mean and sample SD of the unique included creators. Prompt indicators are −0.5 and +0.5. This recoding changes the units of the reported coefficients and preserves all fitted probabilities of the working model. The estimate concerns submitted, rated work on one task. It does not evaluate ad volume, field clicks, assignment to a personalization policy, or the causal effect of changing a human trait.

## Models and checks

1. **Benchmark.** Fit a seven-category proportional-odds logistic regression with six cutpoints, ten main effects and all 25 products. The likelihood matches the composite specification in the authors’ public script. The benchmark computes likelihood-based standard errors and, at the same coefficients, a creator-clustered sandwich covariance with the usual finite-sample correction. Both columns use two-sided normal-reference tests and Benjamini–Hochberg correction across the 25 composite-outcome interactions. The three headline estimates on the paper’s original scale are checked against the authors’ stated targets. Every pointwise confidence interval in the chart is separate from the multiple-testing decision. See [benchmark.csv](results/benchmark.csv).

2. **Bayesian reanalysis.** For each rating and cutpoint, logit Pr(Y ≤ k) equals cutpoint k minus the linear predictor. This predictor includes the ten main effects and 25 products plus independent normal random intercepts for creator, ad and rater. Each ad belongs to one creator, and raters cross ads. Main coefficients have Normal(0, 1) priors. Standardized interaction coefficients have a common Normal(0, τ) prior with τ ~ HalfNormal(0.30), estimated from all 25 combinations. Group SDs have HalfNormal(1.5) priors. The six baseline cutpoints derive from the cumulative sums of seven category probabilities with Dirichlet(2,…,2) prior. NumPyro uses a noncentered parameterization, 64-bit computation, four independently seeded NUTS chains, 650 warm-up steps and 800 retained draws per chain per specification. Output tables give medians and equal-tail 95% credible intervals on the log-odds scale. Exponentiating an interaction gives a ratio of high-versus-low prompt odds ratios per 1-SD difference in the human trait.

3. **Sensitivity.** The 0.1 specification uses HalfNormal(0.10) for τ. The fixed-0.3 specification instead gives each interaction an independent Normal(0, 0.30) prior with no learned shared scale. The latter lets individual interactions stand farther apart. Compare these within the same mixed model. Comparing the benchmark directly with the pooled fit also changes the dependence model and the distinction between marginal and conditional odds ratios.

4. **Probability example.** Estimate Pr(score ≥ 5) at human extraversion −0.5 and +0.5 SD, other human traits at their means, and the conscientiousness prompt at each of its two values. Average predictions equally over the 16 remaining prompt combinations and integrate over the new-creator, new-ad and new-rater intercept distributions with 20-node Gauss–Hermite quadrature. Compute the high-minus-low conscientiousness contrast at each extraversion level, then subtract the lower-extraversion contrast from the higher one, all within each posterior draw.

5. **Diagnostics.** For each model the diagnostics CSV reports rank-normalized split R-hat, bulk ESS and tail ESS for each monitored population parameter. The sampling CSV reports divergences and maximum leapfrog steps by chain. Predictive checks draw 80 replicated outcomes per chain for the observed design, conditional on the fitted creator, ad and rater effects. The predictive CSV compares observed category proportions and the dispersion (SD) of within-group mean ratings with the central 95% of the replicated summaries. These checks cover known groups. They do not measure performance on new people or deployment tasks.

## Reading the results

In the benchmark, 5 of 25 comparisons clear a 5% false-discovery threshold using the independence covariance and 0 of 25 clear it using the creator-clustered covariance. For all 25 pooled estimates the marginal 95% credible interval spans zero. In the primary fit, the interaction between human extraversion and the conscientiousness prompt changes the model-estimated probability contrast by −0.02 percentage points (95% credible interval −0.65 to +0.34). Zero divergences, interaction R-hat ≤ 1.006 and interaction bulk ESS above 2,160. The maximum R-hat across monitored population parameters is 1.016, for a baseline probability. All 10 observed summary statistics fall in their in-sample predictive intervals.

Linear moderation on the chosen trait scale, proportional odds, independent normal random intercepts and exchangeable interaction effects are modeling choices. Even perfect estimation of this model would not show whether assigning prompts using a questionnaire improves outcomes for a new group. A prospective policy comparison would address that question. The original paper also contains teamwork and field outcomes, which this reanalysis does not revisit.

[Full text](https://arxiv.org/html/2511.13979v4) · [Preregistration](https://osf.io/jfzha/) · [Supplement, including Table S39](https://arxiv.org/src/2511.13979v4/anc/Pairing_SI.pdf)

## Independent agent checks

A separate reviewer downloaded the archive and reconstructed all retained outcomes, the design matrix and the creator/ad/rater indices from the CSVs. A fresh locked environment on the same machine reproduced the benchmark CSV and one entire seeded primary chain, including its saved draws and predictive summaries. Another reviewer used statsmodels' OrderedModel with its own fitting and sandwich-covariance routines. All 25 refitted standardized coefficients agreed within 0.000003. Clustering by both creator and rater produced a smallest adjusted p-value of 0.128. The percentage-point example also agreed to within 0.0001 percentage points with a separately written 80-node quadrature calculation. A third reviewer checked the paper, its Table S39 and the preregistration. These checks were performed by additional GPT-6 agents.

With the tighter learned-scale prior, the probability contrast was −0.02 percentage points (−0.70 to +0.32). With independent Normal(0, 0.30) priors, it was −1.09 (−2.76 to +0.61). In that fixed-scale model the human-conscientiousness × AI-openness coefficient had a pointwise 95% credible interval of +0.016 to +0.229 log odds. The other 24 intervals spanned zero. None of the three published headline combinations had an interval wholly on one side of zero under either sensitivity specification. Read the model-specific diagnostics tables for convergence of individual parameters.

Some baseline probabilities mixed slowly: maximum population-parameter R-hat was 1.0354 across the three fits, while interaction R-hat remained ≤1.0077. Treat predictive contrasts as provisional; see the additional independently implemented robustness supplement linked from the article.
