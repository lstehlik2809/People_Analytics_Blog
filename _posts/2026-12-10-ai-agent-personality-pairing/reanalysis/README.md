# Reproducing the personality-pairing reanalysis

This bundle accompanies Luděk Stehlík's December 10, 2026 blog experiment with an AI-assisted research workflow. It contains the analysis code, the recorded analytical plan and independent methodological review, and small aggregate output files. It does **not** contain the source participant data, full posterior draws, private conversations, or execution logs.

The underlying study is *Personality Pairing Improves Human-AI Collaboration*, by Harang Ju and Sinan Aral. The [authors' public data](https://osf.io/qr5ae/) and [original replication code](https://github.com/harangju/personality-pairing/tree/5031eea6ddb4aa5dc070a7e6b06c86b8bba82c23) make this reanalysis possible. The analysis below focuses on the human-AI arm's rated advertising outputs and the personality interactions. It does not rerun every analysis in the original paper.

This is a secondary analysis of an existing dataset, with model choices made after seeing the paper and its headline results. The plan and AI-assisted methodological review make those choices inspectable; they are not a preregistration or an independent peer review.

## 1. Set up Python

The recorded environment is **Python 3.12.16 on Linux, using the CPU**. `requirements.txt` pins the direct numerical and plotting packages and their required runtime dependencies from the environment used for the article. It is not a dump of every package installed in the assistant's workspace. `environment.json` records those versions and the data provenance.

From this `reanalysis` directory:

```bash
python3.12 -m venv .venv
. .venv/bin/activate
python -m pip install -r requirements.txt
```

On Windows, activate the environment with `.venv\Scripts\Activate.ps1`. JAX installation and CPU availability depend on the platform. The pinned versions describe the environment actually used, rather than a promise that every operating system will produce bit-for-bit identical results.

## 2. Obtain the same data

```bash
python download_data.py
```

The downloader fetches `https://osf.io/download/cyh46/` and verifies this SHA-256 **before extracting anything**:

```text
75c2928eca3781c2c99ff5eb6f62f1237f49436ed4cf56db63eb040f80447576
```

The files are placed under:

```text
research/osf/personality-pairing-osf/
```

If the authors replace the archive, the checksum check will stop rather than silently analyze a different version. The downloader also refuses to overwrite an existing data file that differs from the verified archive. For a previously downloaded copy, use:

```bash
python download_data.py --archive /path/to/personality-pairing-osf.zip
```

The archive's own README describes the supplied de-identification and join keys. These scripts use `participants.csv`, `submissions.csv`, and `ad_ratings.csv`.

## 3. Reproduce the original composite model

```bash
python analysis/baseline.py
```

`common.py` verifies unique creator and submission keys, the rating-to-submission mapping, the absence of duplicate rater-ad pairs, and the 1–7 rating range. Missing human trait values coded as `-1` are treated as missing. It records counts, exclusions, standardization values, and data provenance in `analysis/results/data_audit.json`.

The baseline takes the average of text quality, image quality, and click-likelihood ratings, rounds that average using the authors' composite construction, and fits the original ordinal-logit specification with five human traits, five AI-prompt dimensions, and all 25 interactions. Its uncertainty calculation treats rating rows as independent. The baseline also checks the three headline raw coefficients against the paper's stated values and saves the fitted parameters and convergence status.

The interaction table additionally puts coefficients on a common scale: the change in the high-versus-low AI-prompt contrast associated with one creator-level standard deviation of a measured human trait, on the ordinal model's log-odds scale. The table includes Benjamini–Hochberg adjustments across the 25 interactions; the displayed 95% confidence intervals themselves are unadjusted.

## 4. Fit the Bayesian models

Each command uses four chains and 1,000 warm-up iterations per chain. The primary fit uses **2,000 retained draws per chain**; each sensitivity fit uses 1,000. The primary run was extended to meet the convergence diagnostic threshold. Runtime and memory use depend on the machine. Run the models sequentially. The sampler writes full posterior arrays locally; those arrays are deliberately omitted from the published ZIP.

### Primary model

```bash
python analysis/bayesian.py --name primary --draws 2000 --seed 20261210
```

The primary model uses an ordinal-logit likelihood, with varying intercepts for creator, advertisement and rater. Advertisements are nested within creators, while raters cross advertisements. Human traits are standardized at the creator level; AI-prompt indicators are centered at 0.5. All 25 human-trait × AI-prompt interactions remain in the model.

The priors are:

- Main-effect coefficients: Normal(0, 0.5).
- Interaction coefficients: Normal(0, tau), with tau ~ HalfNormal(0.3).
- The three varying-intercept standard deviations: HalfNormal(0.75).
- The reference category probabilities: Dirichlet(1, …, 1), converted to ordered logit cutpoints through their cumulative probabilities.

These are priors on the model's standardized predictor and log-odds scales. They are documented choices, not information learned from a separate validation dataset.

### Broader main-effect and group-scale priors

```bash
python analysis/bayesian.py --name hierarchical --main-scale 1 --group-scale 1 --seed 20261210
```

The historical output prefix `hierarchical` identifies this broader-prior sensitivity fit. The **primary model is hierarchical too**. This sensitivity keeps the interaction shrinkage prior and broadens the main-effect priors to Normal(0, 1) and the varying-intercept scale priors to HalfNormal(1).

### Diffuse interaction-prior sensitivity

```bash
python analysis/bayesian.py --name diffuse --diffuse --seed 20261212
```

This replaces the common interaction shrinkage prior with independent Normal(0, 1) priors for the 25 interactions. It retains the primary model's main-effect and varying-intercept scale priors. Comparing these fits shows how much the result depends on the specified interaction regularization.

### What to inspect

For each fit, the script saves:

- `*_interactions.csv`: all 25 interaction estimates, 95% equal-tailed credible intervals, and posterior sign probabilities.
- `*_diagnostics.csv` and `*_diagnostics.json`: rank-normalized and folded split R-hat, bulk/tail effective sample sizes, divergences, tree-depth limit events, acceptance probabilities, and per-chain energy diagnostics.
- `*_ppc.csv` and `*_ppc_groups.json`: posterior predictive checks for score-category frequencies and the variation in average scores across creators, advertisements and raters.
- `*_prior_predictive.json`: category-frequency prior predictive checks for the shrinkage fits.
- `*_draws.npz` and `*_extra.npz`: the locally generated posterior samples and sampler information needed for checks and summaries that operate on draws.

The optimized ordinal likelihood and its cutpoint gradient are checked numerically against NumPyro's `OrderedLogistic` implementation before sampling. The other diagnostics are computed from the resulting draws; inspect them rather than assuming that a completed sampler is sufficient evidence of a usable fit.

Posterior predictive checks here are in-sample checks on the observed grouping structure. They are not out-of-sample predictive validation. A credible interval crossing zero is also not a demonstration that an effect is exactly zero.

## 5. Check the dependence and weighting assumptions another way

```bash
python analysis/methods_check.py
```

This separate script uses the **unrounded** composite on its original 1–7 scale. It fits the same main effects and 25 interactions with ordinary least squares and compares naive, HC1, advertisement-clustered, creator-clustered, rater-clustered, and two-way creator/rater-clustered uncertainty. The ordinary rating-level point estimates stay fixed across those covariance choices.

It also fits creator-equal weighted least squares with two-way clustered covariance, plus a separate creator/ad-equal aggregate sensitivity. Those weighting changes can change the point estimates and their target population. The aggregate check does not model shared-rater dependence and is not the primary inference.

The outputs are `analysis/methods_check_interactions.csv`, `analysis/methods_check_headlines.csv`, and `analysis/methods_check_audit.json`. The interaction table includes the reference degrees of freedom and multiplicity adjustments. These OLS coefficients are in **rating points**, so do not compare their numerical magnitude directly with ordinal-logit coefficients.

## 6. Recreate the summaries and figures

After all three Bayesian fits and the baseline/OLS checks finish:

```bash
python analysis/summarize.py
python analysis/make_charts.py
python analysis/build_technical_supplement.py
```

The small aggregate output files included in the bundle preserve the results used in the article. The scripts provide the route to recompute them from the checksum-verified source data. Summary calculations that need posterior draws require the Bayesian models to be rerun first; the ZIP intentionally does not distribute those draws. Figures are written to `analysis/figures/`; the supplement builder writes `analysis/technical-supplement.md`. To render that document as a standalone HTML file, install Pandoc separately and run:

```bash
pandoc analysis/technical-supplement.md --standalone --mathjax=https://cdn.jsdelivr.net/npm/mathjax@3.2.2/es5/tex-mml-chtml.js -o analysis/technical-supplement.html
```

Pandoc is only needed for HTML presentation, not for the statistical analysis or the figures. MathJax is loaded from the specified CDN when the HTML page is opened; the Markdown source preserves the equation without it.

The recorded plan is in `analysis_plan.md`, and the independent methodological assessment is in `independent_method_review.md`. `manifest.json` lists the size and SHA-256 of every included file except the manifest itself. Source-study claims, computational reproduction, the sensitivity analyses and the blog's interpretation should be assessed separately.

## Interpretation limits

The AI-prompt assignments were randomized, whereas human personality traits were measured. An interaction can describe differences in the randomized prompt contrast across measured traits; it does not identify an effect of changing a person's personality. The analysis includes creators with complete trait measurements and eligible rated outputs, rather than every recruited participant. The task, the sampled people, the prompts, the outcomes, and this one dataset also limit generalization. The article and methodological review discuss the consequences in more detail.
